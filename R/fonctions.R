# =============================================================================
# R/fonctions.R
# Fonctions communes du projet ARDL « Clean Energy »
#
# Responsable : Jules (données, code et reproductibilité)
# Utilisé par : R/script_rapport.R (le rapport) et R/01 à 05 (tableau de bord)
#
# Pourquoi un fichier de fonctions ? Le rapport et le tableau de bord doivent
# donner EXACTEMENT les mêmes chiffres (partie 0.3). Si les deux
# appellent les mêmes fonctions, ils ne peuvent pas diverger.
#
# Sommaire
#   1. Outils généraux (cache)
#   2. Collecte et préparation des données           (4.5)
#   3. Statistiques descriptives
#   4. Style graphique commun et figures en niveau    (7.2)
#   5. Outils de modèle (formule, équilibre, prévision dynamique)
#   6. Tableau de robustesse
#   7. Effets de court terme sur fenêtre glissante
#   8. Ruptures de Bai-Perron
#   9. Prévision hors échantillon
# Les parties 7 à 9 portent sur le modèle retenu, en différences : sans
# relation de long terme, les θ et l'écart à l'« équilibre » du modèle en
# niveau ne s'interprètent pas.
# =============================================================================

# zoo est chargé ici car les dates mensuelles (« yearmon ») et leur
# conversion en Date (as.Date) en dépendent partout dans ce fichier.
suppressPackageStartupMessages(library(zoo))


# -----------------------------------------------------------------------------
# 1. OUTILS GÉNÉRAUX
# -----------------------------------------------------------------------------

# cache_rds() : calcule un objet une fois, l'enregistre en .rds, puis le relit.
# Intérêt : le rapport Quarto se compile en quelques secondes, et les calculs
# longs (bootstrap, robustesse) ne sont refaits que si on le demande.
# R évalue l'argument `expr` seulement quand on en a besoin (évaluation
# paresseuse) : s'il existe déjà un fichier, le calcul n'est jamais lancé.
cache_rds <- function(fichier, expr, recalculer = FALSE) {
  if (!recalculer && file.exists(fichier)) return(readRDS(fichier))
  res <- expr                      # ici seulement, le calcul est exécuté
  saveRDS(res, fichier)
  res
}

# ardl_vers_lm() : réestime EXACTEMENT le même modèle ARDL avec lm().
# Certaines fonctions de diagnostic (performance, lmtest) acceptent mal les
# objets « ardl/dynlm ». On reconstruit donc la régression à partir de la
# matrice des régresseurs du modèle : les coefficients sont identiques
# (le même modèle réestimé avec lm() donne exactement les mêmes coefficients).
ardl_vers_lm <- function(m) {
  X  <- model.matrix(m)                                # régresseurs du modèle
  yv <- as.numeric(fitted(m) + residuals(m))           # variable expliquée
  d  <- data.frame(y = yv, X[, colnames(X) != "(Intercept)", drop = FALSE],
                   check.names = FALSE)
  names(d) <- make.names(names(d))                     # noms valides pour lm()
  lm(y ~ ., data = d)
}


# -----------------------------------------------------------------------------
# 2. COLLECTE ET PRÉPARATION DES DONNÉES
# -----------------------------------------------------------------------------

# telecharger() : télécharge une série avec quantmod, avec 3 essais.
# Yahoo Finance refuse parfois une connexion : on réessaie après une pause.
# Renvoie NULL en cas d'échec définitif (géré par l'appelant).
telecharger <- function(code, src, from = "2008-06-01", essais = 3) {
  for (i in seq_len(essais)) {
    res <- tryCatch(
      suppressWarnings(quantmod::getSymbols(code, src = src, from = from,
                                            auto.assign = FALSE)),
      error = function(e) {
        message("  essai ", i, " échoué pour ", code, " : ", conditionMessage(e))
        NULL
      })
    if (!is.null(res)) return(res)
    Sys.sleep(5)
  }
  NULL
}

# mois_complets() : ne garde que les mois terminés.
# Le mois en cours est incomplet : sa moyenne serait fausse (4.1).
mois_complets <- function(x) {
  x[zoo::index(x) < zoo::as.yearmon(Sys.Date())]
}

# mensualiser_yahoo() : cours quotidiens -> moyenne mensuelle du cours AJUSTÉ.
# - Ad() prend la colonne « Adjusted » (corrigée des dividendes et divisions).
# - On prend la MOYENNE du mois, comme FRED pour le pétrole et le taux :
#   toutes les séries sont ainsi agrégées de la même façon.
mensualiser_yahoo <- function(x) {
  m <- xts::apply.monthly(quantmod::Ad(x), function(v) mean(v, na.rm = TRUE))
  m <- zoo::zoo(as.numeric(m), zoo::as.yearmon(zoo::index(m)))
  mois_complets(m)
}

# mensualiser_fred() : les séries FRED utilisées sont déjà mensuelles
# (moyennes mensuelles) ; on remplace seulement la date par un « année-mois ».
mensualiser_fred <- function(x) {
  m <- zoo::zoo(as.numeric(x[, 1]), zoo::as.yearmon(zoo::index(x)))
  mois_complets(m)
}

# Liste des séries du projet : nom interne, code, source, unité.
# C'est la SEULE définition des séries : tout le reste du code la lit.
SERIES_PROJET <- data.frame(
  nom    = c("clean", "nasdaq", "wti", "r10", "pbw", "acwi", "fedfunds"),
  code   = c("ICLN", "^IXIC", "MCOILWTICO", "GS10", "PBW", "ACWI", "FEDFUNDS"),
  src    = c("yahoo", "yahoo", "FRED", "FRED", "yahoo", "yahoo", "FRED"),
  role   = c("expliquee", "facteur", "facteur", "facteur",
             "robustesse", "robustesse", "stress test"),
  unite  = c("$ par part", "points", "$ par baril", "% par an",
             "$ par part", "$ par part", "% par an"),
  libelle = c("iShares Global Clean Energy ETF (ICLN), cours ajusté",
              "Nasdaq Composite (^IXIC)",
              "Pétrole brut WTI, Cushing (Oklahoma), prix spot",
              "Taux du Trésor américain à 10 ans, maturité constante",
              "Invesco WilderHill Clean Energy ETF (PBW), cours ajusté",
              "iShares MSCI ACWI ETF (ACWI), cours ajusté",
              "Taux effectif des fonds fédéraux (taux directeur de la Fed)"),
  source_txt = c("Yahoo Finance, ICLN (Adjusted)", "Yahoo Finance, ^IXIC (Adjusted)",
                 "FRED, MCOILWTICO (U.S. EIA)", "FRED, GS10 (Board of Governors)",
                 "Yahoo Finance, PBW (Adjusted)", "Yahoo Finance, ACWI (Adjusted)",
                 "FRED, FEDFUNDS (Board of Governors)"),
  # Producteur d'origine de la donnée (Yahoo et FRED ne font que la diffuser)
  producteur = c("BlackRock iShares (cours de bourse Nasdaq)", "Nasdaq, Inc.",
                 "U.S. Energy Information Administration (EIA)",
                 "Board of Governors of the Federal Reserve System (H.15)",
                 "Invesco (cours de bourse NYSE Arca)", "BlackRock iShares (cours de bourse Nasdaq)",
                 "Board of Governors of the Federal Reserve System (H.15)"),
  # Page où chacun peut vérifier la série
  url = c("https://finance.yahoo.com/quote/ICLN/history",
          "https://finance.yahoo.com/quote/%5EIXIC/history",
          "https://fred.stlouisfed.org/series/MCOILWTICO",
          "https://fred.stlouisfed.org/series/GS10",
          "https://finance.yahoo.com/quote/PBW/history",
          "https://finance.yahoo.com/quote/ACWI/history",
          "https://fred.stlouisfed.org/series/FEDFUNDS"),
  stringsAsFactors = FALSE)

# collecter_series() : télécharge toutes les séries et les met en mensuel.
# Les fichiers bruts (avant mise en forme) sont gardés dans data/brut/ :
# on peut ainsi prouver d'où vient chaque chiffre.
collecter_series <- function(from = "2008-06-01", dossier_brut = "data/brut") {
  dir.create(dossier_brut, showWarnings = FALSE, recursive = TRUE)
  out <- list()
  for (i in seq_len(nrow(SERIES_PROJET))) {
    s <- SERIES_PROJET[i, ]
    message("Téléchargement de ", s$code, " (", s$src, ")")
    brut <- telecharger(s$code, s$src, from = from)
    if (is.null(brut)) stop("Impossible de télécharger ", s$code,
                            ". Vérifiez la connexion internet puis relancez.")
    # Sauvegarde du brut (quotidien pour Yahoo, mensuel pour FRED)
    zoo::write.zoo(brut, file.path(dossier_brut, paste0(s$nom, ".csv")),
                   sep = ",")
    out[[s$nom]] <- if (s$src == "yahoo") mensualiser_yahoo(brut)
                    else mensualiser_fred(brut)
  }
  # On note la date du téléchargement (reproductibilité)
  writeLines(format(Sys.time(), "%Y-%m-%d %H:%M %Z"),
             file.path(dossier_brut, "date_telechargement.txt"))
  out
}

# construire_base() : fusionne les séries mensuelles sur les mêmes mois.
# - Début en juillet 2008 : premier mois complet d'ICLN (créé le 24 juin 2008).
# - Fin : dernier mois où les 4 séries du modèle sont toutes disponibles.
# - Arrêt avec un message clair s'il manque une valeur à l'intérieur de la
#   période (on ne bouche jamais un trou en silence).
construire_base <- function(series, debut = "2008-07") {
  noms <- SERIES_PROJET$nom
  base <- do.call(merge, series[noms])
  colnames(base) <- noms
  base <- base[zoo::index(base) >= zoo::as.yearmon(debut), ]
  modele <- c("clean", "nasdaq", "wti", "r10")
  complet <- stats::complete.cases(zoo::coredata(base[, modele]))
  fin <- max(zoo::index(base)[complet])           # dernier mois commun
  base <- base[zoo::index(base) <= fin, ]
  manquants <- colSums(is.na(zoo::coredata(base)))
  if (any(manquants > 0)) {
    print(manquants)
    stop("Valeurs manquantes à l'intérieur de la période : voir ci-dessus.")
  }
  base
}

# creer_indicatrices() : une indicatrice par mois, 1 ce mois-là, 0 sinon.
# On NE SUPPRIME JAMAIS de ligne (cela casserait les retards) :
# chaque indicatrice « met son mois entre parenthèses ».
# La comparaison se fait sur le texte « AAAA-MM » pour éviter les erreurs
# d'arrondi sur les dates décimales de zoo.
creer_indicatrices <- function(mois, debut = "2020-03", fin = "2020-12") {
  liste <- seq(zoo::as.yearmon(debut), zoo::as.yearmon(fin), by = 1/12)
  txt   <- format(mois, "%Y-%m")
  out   <- sapply(liste, function(k) as.numeric(txt == format(k, "%Y-%m")))
  out   <- as.data.frame(matrix(out, ncol = length(liste)))
  names(out) <- paste0("c", format(liste, "%Y"), "m", format(liste, "%m"))
  out
}

# preparer_donnees() : à partir de la base en niveau, construit tout ce dont
# le modèle a besoin. Renvoie une liste :
#   $dfull      data.frame : mois, niveaux, logs, indicatrices Covid courtes
#               (mars-déc. 2020) et longues (mars 2020-juin 2021)
#   $df         ts : lclean, lwti, r10, lnasdaq (les 4 variables du modèle)
#   $df_dum     ts : df + les 10 indicatrices Covid
#   $noms_covid, $noms_covid_long : noms des indicatrices
preparer_donnees <- function(base) {
  mois <- zoo::index(base)
  b    <- as.data.frame(zoo::coredata(base))
  dfull <- data.frame(
    mois    = mois,
    clean   = b$clean, nasdaq = b$nasdaq, wti = b$wti, r10 = b$r10,
    pbw     = b$pbw,   acwi   = b$acwi,   fedfunds = b$fedfunds,
    lclean  = log(b$clean),  lnasdaq = log(b$nasdaq), lwti = log(b$wti),
    lpbw    = log(b$pbw),    lacwi   = log(b$acwi))
  cov_c <- creer_indicatrices(mois, "2020-03", "2020-12")
  cov_l <- creer_indicatrices(mois, "2020-03", "2021-06")
  names(cov_l) <- paste0(names(cov_l), "_l")      # suffixe _l = « long »
  dfull <- cbind(dfull, cov_c, cov_l)
  debut <- c(as.integer(format(mois[1], "%Y")), as.integer(format(mois[1], "%m")))
  df <- stats::ts(dfull[, c("lclean", "lwti", "r10", "lnasdaq")],
                  start = debut, frequency = 12)
  df_dum <- stats::ts(dfull[, c("lclean", "lwti", "r10", "lnasdaq", names(cov_c))],
                      start = debut, frequency = 12)
  list(dfull = dfull, df = df, df_dum = df_dum, mois = mois,
       noms_covid = names(cov_c), noms_covid_long = names(cov_l))
}

# lire_base_excel() : LA SOURCE DE TOUT LE PROJET.
# Relit l'onglet « niveaux » du classeur data/base_projet.xlsx et le remet au
# format zoo, en niveau. Les logarithmes et les indicatrices sont ensuite
# recalculés par preparer_donnees() à partir de ces niveaux : un seul jeu de
# chiffres, celui du classeur, alimente le rapport, le site et le tableau de bord.
lire_base_excel <- function(fichier = "data/base_projet.xlsx") {
  d <- as.data.frame(readxl::read_excel(fichier, sheet = "niveaux"))
  manque <- setdiff(c("mois", SERIES_PROJET$nom), names(d))
  if (length(manque) > 0)
    stop("Colonnes absentes de l'onglet niveaux : ", paste(manque, collapse = ", "))
  zoo::zoo(as.matrix(d[, SERIES_PROJET$nom]), zoo::as.yearmon(d$mois))
}

# date_telechargement_excel() : date du téléchargement notée dans l'onglet
# « sources » du classeur (traçabilité des données).
date_telechargement_excel <- function(fichier = "data/base_projet.xlsx") {
  src <- as.data.frame(readxl::read_excel(fichier, sheet = "sources"))
  as.character(src$telecharge_le[1])
}

# lire_base_csv() : relit une base au format CSV (sert au tableau de bord, dont
# la base data/base.csv part du classeur Excel puis s'allonge chaque mois).
lire_base_csv <- function(fichier = "data/base_projet.csv") {
  d <- utils::read.csv(fichier, stringsAsFactors = FALSE)
  zoo::zoo(d[, SERIES_PROJET$nom], zoo::as.yearmon(d$mois))
}


# -----------------------------------------------------------------------------
# 3. STATISTIQUES DESCRIPTIVES (cours de finance chapitre 2)
# -----------------------------------------------------------------------------

# max_drawdown() : plus forte baisse entre un sommet et le creux qui suit.
# dd(t) = x(t) / max(x jusqu'en t) - 1. Le maximum drawdown est le minimum de dd.
max_drawdown <- function(x, mois) {
  pic  <- cummax(x)
  dd   <- x / pic - 1
  i_cr <- which.min(dd)                          # date du creux
  i_pi <- which.max(x[1:i_cr])                   # sommet qui précède le creux
  list(mdd = 100 * dd[i_cr], date_pic = mois[i_pi], date_creux = mois[i_cr])
}

# stats_desc() : tableau des statistiques descriptives, en niveau.
# Pour les prix (ICLN, Nasdaq, WTI) on ajoute les mesures du cours de finance :
# - rendement annualisé : taux de croissance annuel moyen entre le premier et
#   le dernier mois, (dernier / premier)^(12 / nombre de mois) - 1 ;
# - volatilité annualisée : écart-type des rendements mensuels × racine de 12 ;
# - maximum drawdown, avec ses dates.
# Remarque honnête à écrire : ces mesures sont calculées sur des MOYENNES
# mensuelles, qui lissent les extrêmes quotidiens ; le drawdown est donc
# un peu moins profond que sur les cours de clôture.
stats_desc <- function(dfull) {
  vars <- c(clean = "ICLN ($ par part)", nasdaq = "Nasdaq (points)",
            wti = "WTI ($ par baril)", r10 = "Taux à 10 ans (%)")
  mois <- dfull$mois
  out <- lapply(names(vars), function(v) {
    x <- dfull[[v]]; n <- length(x)
    ligne <- data.frame(
      variable = vars[[v]], moyenne = mean(x), ecart_type = sd(x),
      minimum = min(x), mois_min = format(mois[which.min(x)], "%Y-%m"),
      maximum = max(x), mois_max = format(mois[which.max(x)], "%Y-%m"),
      rdt_annualise_pct = NA_real_, vol_annualisee_pct = NA_real_,
      max_drawdown_pct = NA_real_, drawdown_du = NA_character_,
      drawdown_au = NA_character_, stringsAsFactors = FALSE)
    if (v != "r10") {                            # pas de rendement pour un taux
      r  <- x[-1] / x[-n] - 1                    # rendements mensuels simples
      dd <- max_drawdown(x, mois)
      ligne$rdt_annualise_pct  <- 100 * ((x[n] / x[1])^(12 / (n - 1)) - 1)
      ligne$vol_annualisee_pct <- 100 * sd(r) * sqrt(12)
      ligne$max_drawdown_pct   <- dd$mdd
      ligne$drawdown_du <- format(dd$date_pic, "%Y-%m")
      ligne$drawdown_au <- format(dd$date_creux, "%Y-%m")
    }
    ligne
  })
  do.call(rbind, out)
}

# tableau_variables() : tableau « définition, source, code, unité,
# transformation, signe attendu » pour la partie Données (livrable étape 1).
# `noms_dum` : les indicatrices Covid DU MODÈLE (16 mois, de c2020m03_l à
# c2021m06_l, avec la fenêtre longue). La ligne du tableau est construite à
# partir de ces noms : elle ne peut plus diverger du modèle.
MOIS_FR <- c("janvier", "février", "mars", "avril", "mai", "juin", "juillet",
             "août", "septembre", "octobre", "novembre", "décembre")
nom_indicatrice_vers_mois <- function(x)       # "c2021m06_l" -> "juin 2021"
  paste(MOIS_FR[as.integer(substr(x, 7, 8))], substr(x, 2, 5))
tableau_variables <- function(debut, fin, noms_dum = paste0("c2020m", sprintf("%02d", 3:12))) {
  k <- length(noms_dum)
  data.frame(
    variable = c("lclean", "lwti", "r10", "lnasdaq",
                 paste(noms_dum[1], "…", noms_dum[k])),
    definition = c("Log du cours ajusté moyen mensuel d'ICLN",
                   "Log du prix moyen mensuel du WTI",
                   "Rendement moyen mensuel du Trésor à 10 ans",
                   "Log du Nasdaq Composite moyen mensuel",
                   paste0("Indicatrices des ", k, " mois Covid (",
                          nom_indicatrice_vers_mois(noms_dum[1]), " à ",
                          nom_indicatrice_vers_mois(noms_dum[k]), ")")),
    source = c("Yahoo Finance (ICLN)", "FRED (MCOILWTICO)", "FRED (GS10)",
               "Yahoo Finance (^IXIC)", "Construites dans R"),
    unite_niveau = c("$ par part", "$ par baril", "% par an", "points", "0 ou 1"),
    transformation = c("log", "log", "aucune", "log", "aucune"),
    signe_attendu = c("Variable expliquée", "+", "−", "+", "Neutralisent"),
    periode = paste(debut, "à", fin),
    stringsAsFactors = FALSE)
}


# -----------------------------------------------------------------------------
# 4. STYLE GRAPHIQUE COMMUN ET FIGURES EN NIVEAU
# -----------------------------------------------------------------------------

# Palette Okabe-Ito : lisible par les daltoniens et distincte en noir et blanc.
COULEURS <- c(observe = "#000000", equilibre = "#D55E00", ajuste = "#0072B2",
              rw = "#999999", petrole = "#E69F00", taux = "#56B4E9",
              nasdaq = "#009E73")

# Thème commun : police, taille, légende en bas, titre en gras.
theme_projet <- ggplot2::theme_minimal(base_size = 10) +
  ggplot2::theme(legend.position = "bottom",
                 plot.title = ggplot2::element_text(face = "bold"),
                 panel.grid.minor = ggplot2::element_blank())

# Les chocs étudiés, retenus pour le projet (pétrole : 2008, 2014-2016,
# 2022 ; taux : 2013 « taper tantrum », 2022-2023).
CHOCS <- data.frame(
  debut = as.Date(c("2008-07-01", "2014-06-01", "2022-02-01",
                    "2013-05-01", "2022-03-01")),
  fin   = as.Date(c("2008-12-01", "2016-02-01", "2022-06-01",
                    "2013-09-01", "2023-10-01")),
  type  = rep(c("Choc pétrolier", "Choc de taux"), times = c(3, 2)))
COVID <- data.frame(debut = as.Date("2020-03-01"), fin = as.Date("2020-12-01"))
# fixer_fenetre_covid() : aligne la zone grise des figures sur les indicatrices
# du modèle ("courte" : mars-déc. 2020 ; "longue" : mars 2020-juin 2021).
fixer_fenetre_covid <- function(fenetre = "courte") {
  COVID$fin <<- as.Date(if (fenetre == "longue") "2021-06-01" else "2020-12-01")
  invisible(COVID)
}

# ajouter_reperes() : ajoute à n'importe quel graphique temporel (axe x en
# Date) les chocs annotés, la période Covid grisée et le thème commun.
ajouter_reperes <- function(g, chocs = TRUE) {
  if (chocs) g <- g + ggplot2::geom_rect(
    data = CHOCS, ggplot2::aes(xmin = debut, xmax = fin, ymin = -Inf, ymax = Inf,
                               fill = type),
    inherit.aes = FALSE, alpha = 0.15)
  g + ggplot2::geom_rect(data = COVID,
        ggplot2::aes(xmin = debut, xmax = fin, ymin = -Inf, ymax = Inf),
        inherit.aes = FALSE, fill = "grey70", alpha = 0.5) +
    ggplot2::annotate("text", x = COVID$debut + (COVID$fin - COVID$debut) / 2,
                      y = Inf, vjust = 1.5,
                      size = 2.6, label = "Covid (neutralisé)") +
    ggplot2::scale_fill_manual(name = NULL,
      values = c("Choc pétrolier" = COULEURS[["petrole"]],
                 "Choc de taux" = COULEURS[["taux"]])) +
    theme_projet
}

# graph_series_niveau() : figure 1 du rapport, les 4 séries dans leur unité
# réelle (en niveau, pas en log).
graph_series_niveau <- function(dfull) {
  lab <- c(clean = "ICLN ($ par part)", wti = "Pétrole WTI ($ par baril)",
           r10 = "Taux à 10 ans (%)", nasdaq = "Nasdaq Composite (points)")
  d <- do.call(rbind, lapply(names(lab), function(v)
    data.frame(date = as.Date(dfull$mois), valeur = dfull[[v]], serie = lab[[v]])))
  d$serie <- factor(d$serie, levels = lab)
  g <- ggplot2::ggplot(d, ggplot2::aes(date, valeur)) +
    ggplot2::geom_line(linewidth = 0.4) +
    ggplot2::facet_wrap(~ serie, ncol = 2, scales = "free_y")
  ajouter_reperes(g) +
    ggplot2::labs(title = "Les quatre séries du modèle, en niveau (moyennes mensuelles)",
                  x = NULL, y = NULL,
                  caption = "Sources : Yahoo Finance, FRED ; calculs propres.")
}

# graph_realite_modele() : LA figure clé, en dollars :
#  - la réalité : cours observé d'ICLN ;
#  - le modèle : valeur ajustée à un mois et, en option, la combinaison de long
#    terme exp(LT).
# `ajuste` : valeurs ajustées EN LOG DU NIVEAU, plus courtes que lclean (on perd
# les premiers mois à cause des retards) : on les aligne sur la fin.
# `LT = NULL` (corps du rapport) : deux courbes seulement. Sans cointégration,
# exp(LT) n'est pas un équilibre : on ne la montre qu'en annexe, avec
# l'étiquette « ajustement de long terme (descriptif) ».
graph_realite_modele <- function(mois, lclean, LT = NULL, ajuste,
                                 lab_aj = "Modèle : valeur ajustée à un mois",
                                 lab_lt = "Ajustement de long terme (descriptif, pas un équilibre)",
                                 titre = "ICLN : la réalité contre le modèle, en dollars",
                                 source = "modèle ARDL") {
  n <- length(lclean); k <- length(ajuste)
  aj <- rep(NA_real_, n); aj[(n - k + 1):n] <- ajuste
  avec_lt <- !is.null(LT)
  lv <- c("Réalité : cours observé", if (avec_lt) lab_lt, lab_aj)
  d <- data.frame(date = rep(as.Date(mois), length(lv)),
                  valeur = c(exp(lclean), if (avec_lt) exp(LT), exp(aj)),
                  serie = factor(rep(lv, each = n), levels = lv))
  coul <- unname(COULEURS[c("observe", if (avec_lt) "equilibre", "ajuste")])
  g <- ggplot2::ggplot(d, ggplot2::aes(date, valeur, colour = serie,
                                       linetype = serie)) +
    ggplot2::geom_line(linewidth = 0.5, na.rm = TRUE) +
    ggplot2::scale_colour_manual(name = NULL, values = coul) +
    ggplot2::scale_linetype_manual(name = NULL,
                                   values = c("solid", if (avec_lt) "solid", "dashed"))
  ajouter_reperes(g, chocs = FALSE) +
    ggplot2::labs(title = titre, x = NULL, y = "$ par part",
                  caption = paste0("Sources : Yahoo Finance, FRED ; ", source,
                                   ", calculs propres.")) +
    # Trois courbes : légende sur deux lignes, sinon elle sort du cadre.
    ggplot2::guides(fill = "none",
                    colour = ggplot2::guide_legend(nrow = if (avec_lt) 2 else 1),
                    linetype = ggplot2::guide_legend(nrow = if (avec_lt) 2 else 1))
}


# -----------------------------------------------------------------------------
# 5. OUTILS DE MODÈLE
# -----------------------------------------------------------------------------

# residus_hors_covid() : résidus du modèle SANS les mois neutralisés.
# Une indicatrice qui vaut 1 un seul mois rend le résidu de ce mois exactement
# nul (le modèle « recopie » ce mois). Avec 16 indicatrices, 16 résidus valent
# 0 : un test de normalité calculé sur tous les résidus serait faussé (trop de
# valeurs au centre). On teste donc la normalité sur les autres mois.
residus_hors_covid <- function(m) {
  e <- as.numeric(stats::residuals(m)); X <- stats::model.matrix(m)
  cv <- grep("^c20[0-9]{2}m[0-9]{2}", colnames(X))
  if (length(cv) == 0) return(e)
  e[rowSums(X[, cv, drop = FALSE]) == 0]
}

# residus_na_covid() : les résidus dans l'ordre du temps, avec NA pour les
# mois Covid. Sert au test ARCH, qui régresse le carré du résidu sur ses
# carrés passés : lm() écarte alors les mois Covid ET les mois dont un retard
# tombe sur un mois Covid, au lieu de compter 16 résidus nuls (une fausse
# période calme, qui fausserait le test).
residus_na_covid <- function(m) {
  e <- as.numeric(stats::residuals(m)); X <- stats::model.matrix(m)
  cv <- grep("^c20[0-9]{2}m[0-9]{2}", colnames(X))
  if (length(cv) > 0) e[rowSums(X[, cv, drop = FALSE]) != 0] <- NA
  e
}

# modele_hors_covid() : le MÊME modèle, réestimé par lm() sans les mois Covid
# ni leurs indicatrices. Une indicatrice qui vaut 1 un seul mois revient à
# retirer ce mois : les coefficients et les résidus des autres mois sont
# identiques. Sert au test de Breusch-Pagan : avec les indicatrices, ses 16
# résidus nuls seraient « expliqués » par les indicatrices, ce qui fausse le
# test (il devient trop indulgent).
modele_hors_covid <- function(m) {
  X  <- stats::model.matrix(m)
  yv <- as.numeric(stats::fitted(m) + stats::residuals(m))
  cv <- grep("^c20[0-9]{2}m[0-9]{2}", colnames(X))
  garde <- if (length(cv) == 0) rep(TRUE, nrow(X)) else rowSums(X[, cv, drop = FALSE]) == 0
  Xh <- X[garde, setdiff(seq_len(ncol(X)), cv), drop = FALSE]
  d  <- data.frame(y = yv[garde], Xh[, colnames(Xh) != "(Intercept)", drop = FALSE],
                   check.names = FALSE)
  names(d) <- make.names(names(d))
  stats::lm(y ~ ., data = d)
}

# formule_ardl() : construit « y ~ x1 + x2 + x3 | indicatrices ».
# Dans le package ARDL, ce qui suit la barre « | » est un régresseur FIXE :
# il entre dans le modèle sans retards (c'est le cas des indicatrices Covid).
formule_ardl <- function(y, fac, dummies = character(0)) {
  txt <- paste(y, "~", paste(fac, collapse = " + "))
  if (length(dummies) > 0) txt <- paste(txt, "|", paste(dummies, collapse = " + "))
  stats::as.formula(txt)
}

# theta_lt() : coefficients de long terme sous forme de vecteur nommé
# ((Intercept), lwti, r10, lnasdaq). On lit les noms au lieu des positions :
# c'est plus sûr si l'ordre des lignes change d'une version du package à l'autre.
theta_lt <- function(m) {
  lr <- ARDL::multipliers(m, type = "lr")
  stats::setNames(lr$Estimate, lr$Term)
}

# equilibre_lt() : équilibre de long terme en log, mois par mois :
# LT(t) = θ0 + θ1·lwti(t) + θ2·r10(t) + θ3·lnasdaq(t)
equilibre_lt <- function(th, data, fac = c("lwti", "r10", "lnasdaq")) {
  out <- rep(th[["(Intercept)"]], nrow(as.data.frame(data)))
  for (v in fac) out <- out + th[[v]] * as.numeric(as.data.frame(data)[[v]])
  out
}

# prevoir_ardl() : prévision DYNAMIQUE mois par mois avec le modèle ARDL
# complet (court terme et correction d'erreur). Elle sert aux scénarios,
# au stress test de taux et à la prévision hors échantillon.
#  - b_use  : coefficients du modèle (coef(m)) ou d'un tirage bootstrap ;
#  - f, ordre : formule et ordre des retards du modèle ;
#  - base   : data.frame historique (avec les colonnes du modèle) ;
#  - chemin : data.frame de H lignes, trajectoire future des facteurs ;
#  - e_fut  : surprises futures (0 par défaut : prévision centrale).
# Principe : on ajoute H mois à la base ; on y écrit la trajectoire des
# facteurs ; les indicatrices Covid valent 0 dans le futur ; puis, mois par
# mois, on calcule l'indice en réinjectant ses propres prévisions dans ses
# retards. Résultat en DOLLARS (exp du log), ou dans l'unité de y si
# en_log = TRUE (c'est ce qu'utilise prevoir_d() pour le modèle en
# différences : y y est la variation mensuelle du log).
prevoir_ardl <- function(b_use, f, ordre, base, chemin, y = "lclean",
                         e_fut = rep(0, nrow(chemin)), en_log = FALSE) {
  base <- as.data.frame(base)
  H <- nrow(chemin); fut <- nrow(base) + 1:H
  ext <- rbind(base, base[rep(nrow(base), H), , drop = FALSE])
  for (v in names(chemin)) ext[fut, v] <- chemin[[v]]
  dums <- grep("^c20[0-9]{2}m[0-9]{2}", names(ext), value = TRUE)
  if (length(dums) > 0) ext[fut, dums] <- 0              # plus de mois Covid
  Xe <- stats::model.matrix(ARDL::ardl(f, data = ext, order = ordre))
  stopifnot(identical(names(b_use), colnames(Xe)))       # mêmes régresseurs
  cy <- grep(paste0("^L\\(", y, ","), colnames(Xe))      # retards de l'indice
  lag_y <- as.integer(sub(".*,\\s*([0-9]+)\\)$", "\\1", colnames(Xe)[cy]))
  n0 <- nrow(ext) - nrow(Xe)                             # mois perdus (retards)
  yy <- ext[[y]]
  for (t in fut) {
    x_t <- Xe[t - n0, ]
    x_t[cy] <- yy[t - lag_y]                             # retards prévus
    yy[t] <- sum(x_t * b_use) + e_fut[t - nrow(base)]
  }
  if (en_log) yy[fut] else exp(yy[fut])
}

# decomposer_diff() : décompose, mois par mois, la variation d'ICLN expliquée
# par le modèle en différences, avec les coefficients `b` (noms de ARDL::ardl,
# par exemple coef(m_d), ou ceux de data/coefficients_rapport.json) :
#   variation expliquée = constante + passé d'ICLN + pétrole + taux + Nasdaq
#   surprise            = variation observée - variation expliquée.
# `d` : data.frame des variations mensuelles (dlclean, dlwti, dr10, dlnasdaq),
# dans l'ordre du temps. Les indicatrices Covid ne sont pas utilisées : la
# décomposition des mois Covid n'a pas de sens et ne doit pas être lue.
# Résultat en points de log × 100 (environ des %) ; NA pour les premiers mois,
# faute de retards. Sert au tableau de bord (R/05_signal.R) et peut servir à
# C pour expliquer, mois par mois, la variation d'ICLN en 2022.
decomposer_diff <- function(b, d, y = "dlclean", fac = c("dlwti", "dr10", "dlnasdaq")) {
  d <- as.data.frame(d); n <- nrow(d); nm <- names(b)
  var_de <- sub("^L\\(([^,]+),.*$", "\\1", nm)            # "L(dr10, 2)" -> "dr10"
  ret_de <- ifelse(grepl("^L\\(", nm),
                   suppressWarnings(as.integer(sub(".*,\\s*([0-9]+)\\)$", "\\1", nm))), 0L)
  decale <- function(x, l) if (l == 0) x else c(rep(NA, l), utils::head(x, -l))
  part <- function(v) {                                     # somme des termes de v
    k <- which(var_de == v)
    if (length(k) == 0) return(rep(0, n))
    Reduce(`+`, lapply(k, function(i) b[[i]] * decale(d[[v]], ret_de[i])))
  }
  out <- data.frame(constante = rep(unname(b[["(Intercept)"]]), n), passe_icln = part(y))
  for (v in fac) out[[v]] <- part(v)
  out$expliquee <- rowSums(out)
  out$observee  <- d[[y]]
  out$surprise  <- out$observee - out$expliquee
  100 * out
}


# -----------------------------------------------------------------------------
# 6. TABLEAU DE ROBUSTESSE
# -----------------------------------------------------------------------------

# resume_variante() : estime une variante du modèle et renvoie ses résultats
# clés sur une colonne du tableau de robustesse.
#  - fac : les 3 facteurs DANS L'ORDRE pétrole, taux, marché ;
#  - niveau = TRUE pour la variante sans logarithme (D n'a alors pas de sens :
#    on donne l'effet de +1 point de taux en % du dernier cours).
resume_variante <- function(f_v, data_v, y, fac, critere = "AIC",
                            niveau = FALSE, max_order = 6, cas = 3) {
  data_v <- as.data.frame(data_v)
  s   <- ARDL::auto_ardl(f_v, data = data_v, max_order = max_order,
                         selection = critere)
  m_v <- s$best_model
  th  <- theta_lt(m_v)
  phi <- unname(stats::coef(ARDL::recm(m_v, case = cas))["ect"])
  bt  <- ARDL::bounds_f_test(m_v, case = cas, alpha = 0.05)$tab
  F_v <- bt[1, "statistic"]; I0 <- bt[1, "Lower-bound I(0)"]
  I1  <- bt[1, "Upper-bound I(1)"]
  m_l <- ardl_vers_lm(m_v)                              # pour les diagnostics
  bg  <- lmtest::bgtest(m_l, order = 12)$p.value
  jb  <- tseries::jarque.bera.test(residus_hors_covid(m_v))$p.value   # hors mois Covid
  bp  <- lmtest::bptest(modele_hors_covid(m_v))$p.value               # hors mois Covid
  vif <- performance::check_collinearity(
           stats::lm(formule_ardl(y, fac), data = data_v))$VIF
  p0  <- utils::tail(data_v[[y]], 1)
  list(
    cas_retard_max = paste0("cas ", cas, ", ", max_order),
    ordre        = paste0("(", paste(s$best_order, collapse = ","), ")"),
    n_obs        = stats::nobs(m_v),
    theta_petrole = th[[fac[1]]],
    theta_taux    = th[[fac[2]]],
    D_ou_effet_1pt = if (niveau) 100 * th[[fac[2]]] / p0 else -100 * th[[fac[2]]],
    theta_marche  = th[[fac[3]]],
    phi          = phi,
    demi_vie_mois = log(0.5) / log(1 + phi),
    F_bounds     = F_v, borne_I0_5 = I0, borne_I1_5 = I1,
    cointegration = if (F_v > I1) "oui" else if (F_v < I0) "non" else "indécis",
    BG_p = bg, JB_p = jb, BP_p = bp,
    diagnostics_ok = if (all(c(bg, jb, bp) > 0.05)) "oui" else "non",
    VIF_max = max(vif))
}

# Libellés lisibles des lignes du tableau de robustesse
LIBELLES_ROB <- c(
  cas_retard_max = "Cas de Pesaran et al., retard maximal",
  ordre = "Ordre ARDL retenu", n_obs = "Observations utilisées",
  theta_petrole = "θ1 pétrole (élasticité)", theta_taux = "θ2 taux (semi-élasticité)",
  D_ou_effet_1pt = "D en années (niveau : effet de +1 pt en %)",
  theta_marche = "θ3 marché (élasticité)", phi = "ϕ (terme ect)",
  demi_vie_mois = "Demi-vie (mois)", F_bounds = "Statistique F (bounds test)",
  borne_I0_5 = "Borne I(0) à 5 %", borne_I1_5 = "Borne I(1) à 5 %",
  cointegration = "Cointégration à 5 %", BG_p = "p-value Breusch-Godfrey (12)",
  JB_p = "p-value Jarque-Bera (hors mois Covid)", BP_p = "p-value Breusch-Pagan (hors mois Covid)",
  diagnostics_ok = "Trois diagnostics validés", VIF_max = "VIF maximal des facteurs")

# liste_vers_tableau() : met plusieurs colonnes resume_variante() côte à côte.
liste_vers_tableau <- function(liste) {
  lignes <- names(liste[[1]])
  out <- sapply(liste, function(col) sapply(lignes, function(l) {
    v <- col[[l]]
    if (l == "n_obs") return(as.character(v))
    if (is.numeric(v)) formatC(v, digits = 3, format = "f") else as.character(v)
  }))
  data.frame(resultat = unname(LIBELLES_ROB[lignes]), out, row.names = NULL,
             check.names = FALSE)
}


# -----------------------------------------------------------------------------
# 7. EFFETS DE COURT TERME SUR FENÊTRE GLISSANTE
# -----------------------------------------------------------------------------
# Sans relation de long terme, les θ du modèle en niveau ne s'interprètent
# pas : on suit donc les trois chiffres clés du modèle retenu, en différences.

# lignes_hors_covid() : pour chaque ligne de la matrice des régresseurs du
# modèle `m`, TRUE si le mois n'est couvert par aucune indicatrice Covid.
lignes_hors_covid <- function(m) {
  X <- stats::model.matrix(m)
  cv <- grep("^c20[0-9]{2}m[0-9]{2}", colnames(X))
  if (length(cv) == 0) return(rep(TRUE, nrow(X)))
  rowSums(X[, cv, drop = FALSE]) == 0
}

# effets_cles_d() : les trois chiffres clés du rapport, calculés à partir des
# coefficients `b` du modèle en différences, en % d'ICLN :
#  - nasdaq_0   : effet, le mois même, d'une hausse de 10 % du Nasdaq ;
#  - taux_1     : effet cumulé à 1 mois d'une hausse de 1 point du taux ;
#  - petrole_12 : effet cumulé à 12 mois d'une hausse de 10 % du pétrole.
# mult_cumules() est dans R/fonctions_econometrie.R.
effets_cles_d <- function(b, y = "dlclean") {
  mc <- mult_cumules(b, c("dlwti", "dr10", "dlnasdaq"), H = 12, y = y)
  c(nasdaq_0 = 10 * mc["0", "dlnasdaq"], taux_1 = 100 * mc["1", "dr10"],
    petrole_12 = 10 * mc["12", "dlwti"])
}

# ic_delta() : intervalle à 95 % de effets_cles_d() par la méthode delta :
# gradient numérique de la fonction, variance des coefficients du modèle
# (les indicatrices Covid n'interviennent pas dans les effets).
ic_delta <- function(m, y = "dlclean") {
  b <- stats::coef(m); V <- stats::vcov(m)
  k <- names(b)[!grepl("^c20[0-9]{2}m[0-9]{2}", names(b))]
  g0 <- effets_cles_d(b, y)
  G <- sapply(k, function(nm) {
    eps <- 1e-6 * max(1, abs(b[[nm]])); b1 <- b; b1[[nm]] <- b1[[nm]] + eps
    (effets_cles_d(b1, y) - g0) / eps
  })
  se <- sqrt(diag(G %*% V[k, k] %*% t(G)))
  data.frame(effet = names(g0), estimation = unname(g0), et = unname(se),
             bas = unname(g0 - 1.96 * se), haut = unname(g0 + 1.96 * se))
}

# fenetre_glissante_d() : réestime le modèle en différences, avec le même
# ordre de retards, sur des fenêtres de L mois qui avancent d'un mois. Pour
# chaque fenêtre : les trois effets clés et leur intervalle à 95 %. Seules les
# indicatrices Covid des mois réellement utilisés dans la fenêtre entrent dans
# le modèle (une indicatrice toujours nulle rendrait la régression impossible).
fenetre_glissante_d <- function(dd, mois_d, ordre, L = 96, y = "dlclean",
                                fac = c("dlwti", "dr10", "dlnasdaq"), noms_covid) {
  dd <- as.data.frame(dd); n <- nrow(dd); p <- max(ordre)
  if (n < L) stop("Moins de L mois de données.")
  noms <- c("nasdaq_0", "taux_1", "petrole_12")
  res <- lapply(1:(n - L + 1), function(s) {
    w <- dd[s:(s + L - 1), ]
    utiles <- w[(p + 1):L, noms_covid, drop = FALSE]     # mois après les retards
    f_w <- formule_ardl(y, fac, noms_covid[colSums(utiles) > 0])
    out <- tryCatch({
      ic <- ic_delta(ARDL::ardl(f_w, data = w, order = ordre), y)
      c(ic$estimation, ic$bas, ic$haut)
    }, error = function(e) rep(NA_real_, 9))
    names(out) <- c(noms, paste0(noms, "_bas"), paste0(noms, "_haut"))
    data.frame(debut = format(mois_d[s], "%Y-%m"), fin = format(mois_d[s + L - 1], "%Y-%m"),
               t(out), check.names = FALSE)
  })
  do.call(rbind, res)
}

# graph_fenetre_d() : trois panneaux (Nasdaq le mois même, taux à 1 mois,
# pétrole à 12 mois), estimation et intervalle à 95 % de chaque fenêtre ;
# pointillés : estimation sur toute la période.
graph_fenetre_d <- function(res, ref = NULL) {
  dates <- as.Date(zoo::as.yearmon(res$fin))
  lab <- c(nasdaq_0 = "Nasdaq +10 % : effet le mois même (%)",
           taux_1 = "Taux +1 point : effet cumulé à 1 mois (%)",
           petrole_12 = "Pétrole +10 % : effet cumulé à 12 mois (%)")
  d <- do.call(rbind, lapply(names(lab), function(v) data.frame(
    date = dates, valeur = res[[v]], bas = res[[paste0(v, "_bas")]],
    haut = res[[paste0(v, "_haut")]], param = lab[[v]])))
  d$param <- factor(d$param, levels = lab)
  g <- ggplot2::ggplot(d, ggplot2::aes(date, valeur)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey50") +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = bas, ymax = haut), fill = COULEURS[["ajuste"]],
                         alpha = 0.2, na.rm = TRUE) +
    ggplot2::geom_line(linewidth = 0.5, na.rm = TRUE) +
    ggplot2::facet_wrap(~ param, ncol = 1, scales = "free_y")
  if (!is.null(ref)) {
    dr <- data.frame(param = factor(lab, levels = lab), valeur = unname(ref[names(lab)]))
    g <- g + ggplot2::geom_hline(data = dr, ggplot2::aes(yintercept = valeur),
                                 linetype = "dashed", colour = COULEURS[["equilibre"]])
  }
  g + theme_projet +
    ggplot2::labs(title = "Effets de court terme sur fenêtre glissante de 96 mois",
                  x = "Dernier mois de la fenêtre", y = NULL,
                  caption = paste("Modèle en différences, même ordre de retards. Zone : intervalle",
                                  "à 95 % (méthode delta). Pointillés : toute la période. Calculs propres."))
}


# -----------------------------------------------------------------------------
# 8. RUPTURES DE BAI-PERRON
# -----------------------------------------------------------------------------
# On ne cherche pas de ruptures dans l'écart entre ICLN et l'ajustement de
# long terme du modèle en niveau : sans cointégration, cet écart n'est pas stationnaire (il part d'environ +1 400 %
# en 2008) : la théorie de Bai-Perron ne s'y applique pas et les « ruptures »
# trouvées n'ont pas de sens. On cherche donc des ruptures dans les
# coefficients du modèle en différences, dont les variables sont stationnaires.

# rupture_bai_perron_d() : ruptures dans TOUS les coefficients du modèle en
# différences `m`. Les mois Covid sont retirés, ce qui revient exactement aux
# indicatrices (une indicatrice par mois = retirer ce mois). h = 0,15 : chaque
# segment couvre au moins 15 % des mois. Deux lectures :
#  - Bai et Perron (2003) : nombre de ruptures choisi par le critère BIC ;
#  - Andrews (1993) : test supF, H0 = aucune rupture, contre une rupture à une
#    date inconnue ; la date retenue est celle où la statistique F est maximale.
# `mois_reg` : mois de chaque ligne de la matrice des régresseurs de `m`.
rupture_bai_perron_d <- function(m, mois_reg, h = 0.15) {
  X <- stats::model.matrix(m); garde <- lignes_hors_covid(m)
  d <- data.frame(y = as.numeric(stats::fitted(m) + stats::residuals(m))[garde])
  d$X <- X[garde, !grepl("^c20[0-9]{2}m[0-9]{2}", colnames(X)), drop = FALSE]
  mh <- mois_reg[garde]
  bp <- strucchange::breakpoints(y ~ X - 1, data = d, h = h)
  k  <- length(stats::na.omit(bp$breakpoints))
  fs <- strucchange::Fstats(y ~ X - 1, data = d, from = h)
  supf <- strucchange::sctest(fs, type = "supF")
  b1 <- strucchange::breakpoints(bp, breaks = 1)$breakpoints   # meilleure rupture unique
  ci <- stats::confint(bp, breaks = 1)$confint
  list(objet = bp, nb_ruptures_bic = k, bic = summary(bp)$RSS["BIC", ],
       dates_bic = if (k > 0) format(mh[bp$breakpoints], "%Y-%m") else character(0),
       supF = unname(supf$statistic), supF_p = unname(supf$p.value),
       date_1 = format(mh[b1], "%Y-%m"),
       ic_1 = c(bas = format(mh[max(1, ci[1, 1])], "%Y-%m"),
                haut = format(mh[min(length(mh), ci[1, 3])], "%Y-%m")),
       Fstats = data.frame(                       # temps de Fstats : fraction de l'échantillon
         mois = format(mh[round(as.numeric(stats::time(fs$Fstats)) * fs$nobs)], "%Y-%m"),
         F = as.numeric(fs$Fstats)),
       F_critique_5 = unname(strucchange::boundary(fs, alpha = 0.05)[1]),
       n = nrow(d), k = ncol(d$X))
}

# effets_par_periode() : le modèle en différences réestimé (même ordre) avant
# et après une date de rupture, avec les trois effets clés et leur intervalle.
effets_par_periode <- function(dd, mois_d, ordre, date_rupture, noms_covid,
                               y = "dlclean", fac = c("dlwti", "dr10", "dlnasdaq")) {
  r <- zoo::as.yearmon(date_rupture); p <- max(ordre)
  periodes <- list(avant = mois_d <= r, apres = mois_d > r)
  do.call(rbind, lapply(names(periodes), function(nm) {
    k <- periodes[[nm]]; w <- as.data.frame(dd)[k, ]
    utiles <- w[(p + 1):nrow(w), noms_covid, drop = FALSE]
    m_p <- ARDL::ardl(formule_ardl(y, fac, noms_covid[colSums(utiles) > 0]),
                      data = w, order = ordre)
    cbind(periode = paste(format(min(mois_d[k]), "%Y-%m"), "à", format(max(mois_d[k]), "%Y-%m")),
          n_obs = stats::nobs(m_p) - sum(!lignes_hors_covid(m_p)), ic_delta(m_p, y))
  }))
}

# graph_bai_perron_d() : statistique F de Chow pour chaque date de rupture
# possible, et valeur critique à 5 % du test supF d'Andrews (1993).
graph_bai_perron_d <- function(bp_d) {
  d <- data.frame(date = as.Date(zoo::as.yearmon(bp_d$Fstats$mois)), F = bp_d$Fstats$F)
  ggplot2::ggplot(d, ggplot2::aes(date, F)) +
    ggplot2::geom_line(linewidth = 0.5) +
    ggplot2::geom_hline(yintercept = bp_d$F_critique_5, linetype = "dashed",
                        colour = COULEURS[["equilibre"]]) +
    ggplot2::geom_vline(xintercept = as.Date(zoo::as.yearmon(bp_d$date_1)),
                        linetype = "dotted") +
    ggplot2::scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
    theme_projet +
    ggplot2::labs(title = "Une rupture dans le modèle en différences ?",
                  x = "Date de rupture testée", y = "Statistique F",
                  caption = paste("Tirets : valeur critique à 5 % du test supF (Andrews, 1993) ;",
                                  "pointillés : date où F culmine. Mois Covid retirés. Calculs propres."))
}


# -----------------------------------------------------------------------------
# 9. PRÉVISION HORS ÉCHANTILLON CONTRE UNE MARCHE ALÉATOIRE
# -----------------------------------------------------------------------------

# prevision_hors_echantillon() :
#  (a) on estime le modèle SANS les H derniers mois, on prévoit ces H mois de
#      façon dynamique, en dollars, et on compare à la marche aléatoire
#      (« l'indice reste à son dernier niveau », Meese et Rogoff, 1983) ;
#  (b) complément : prévisions à un mois après `fin_1pas` et test de
#      Diebold-Mariano (1995) sur les erreurs des deux méthodes.
# Ce sont des prévisions CONDITIONNELLES aux valeurs observées des facteurs :
# on teste la relation, pas la capacité à prévoir le pétrole ou les taux.
prevision_hors_echantillon <- function(dfd, mois, f, ordre, H = 12,
                                       y = "lclean",
                                       fac = c("lwti", "r10", "lnasdaq"),
                                       fin_1pas = "2024-12") {
  dfd <- as.data.frame(dfd); n <- nrow(dfd)
  fin_est <- n - H; test <- (fin_est + 1):n
  m_est <- ARDL::ardl(f, data = dfd[1:fin_est, ], order = ordre)
  prev_ardl <- prevoir_ardl(stats::coef(m_est), f, ordre, base = dfd[1:fin_est, ],
                            chemin = dfd[test, fac, drop = FALSE], y = y)
  prev_rw <- rep(exp(dfd[[y]][fin_est]), H)
  obs <- exp(dfd[[y]][test])
  rmse <- function(e) sqrt(mean(e^2))
  tab_mois <- data.frame(mois = format(mois[test], "%Y-%m"), observe = obs,
                         prevision_ardl = prev_ardl, marche_aleatoire = prev_rw)
  resume <- data.frame(
    methode = c("ARDL (dynamique, conditionnelle)", "Marche aléatoire"),
    RMSE_dollars = c(rmse(obs - prev_ardl), rmse(obs - prev_rw)),
    MAE_dollars  = c(mean(abs(obs - prev_ardl)), mean(abs(obs - prev_rw))),
    MAPE_pct     = c(100 * mean(abs(obs - prev_ardl) / obs),
                     100 * mean(abs(obs - prev_rw) / obs)))
  # (b) prévisions à un mois et Diebold-Mariano
  fin_1 <- which(format(mois, "%Y-%m") == fin_1pas)
  dm <- NULL; n_1pas <- 0
  if (length(fin_1) == 1 && fin_1 < n - 5) {
    m_1 <- ARDL::ardl(f, data = dfd[1:fin_1, ], order = ordre)
    Xh  <- stats::model.matrix(ARDL::ardl(f, data = dfd, order = ordre))
    n1  <- n - nrow(Xh); h <- (fin_1 + 1):n
    err_a <- dfd[[y]][h] - as.numeric(Xh[h - n1, ] %*% stats::coef(m_1))
    err_r <- dfd[[y]][h] - dfd[[y]][h - 1]
    dm <- forecast::dm.test(err_a, err_r, h = 1, alternative = "two.sided")
    n_1pas <- length(h)
  }
  list(par_mois = tab_mois, resume = resume, dm = dm, n_1pas = n_1pas,
       periode_test = paste(format(mois[test[1]], "%Y-%m"), "à",
                            format(mois[n], "%Y-%m")))
}

# prevision_hors_echantillon_d() : la même épreuve avec le modèle RETENU, en
# différences :
#  (a) on réestime le modèle sans les H derniers mois ; il prévoit les
#      variations d'ICLN de ces H mois de façon dynamique (ses propres
#      prévisions remplacent les variations passées d'ICLN), avec les
#      variations observées des facteurs ; on les additionne au dernier cours
#      connu pour revenir aux dollars ; on compare à la marche aléatoire ;
#  (b) prévisions à un mois après `fin_1pas` et test de Diebold-Mariano : la
#      marche aléatoire prévoit une variation nulle.
# `l_niv` : log du cours d'ICLN, aligné sur les lignes de `dd`.
prevision_hors_echantillon_d <- function(dd, mois_d, f, ordre, l_niv, H = 12,
                                         y = "dlclean",
                                         fac = c("dlwti", "dr10", "dlnasdaq"),
                                         fin_1pas = "2024-12") {
  dd <- as.data.frame(dd); n <- nrow(dd)
  fin_est <- n - H; test <- (fin_est + 1):n
  m_est <- ARDL::ardl(f, data = dd[1:fin_est, ], order = ordre)
  d_prev <- prevoir_ardl(stats::coef(m_est), f, ordre, base = dd[1:fin_est, ],
                         chemin = dd[test, fac, drop = FALSE], y = y, en_log = TRUE)
  prev_d  <- exp(l_niv[fin_est] + cumsum(d_prev))       # retour aux dollars
  prev_rw <- rep(exp(l_niv[fin_est]), H)
  obs <- exp(l_niv[test])
  rmse <- function(e) sqrt(mean(e^2))
  tab_mois <- data.frame(mois = format(mois_d[test], "%Y-%m"), observe = obs,
                         prevision_ardl = prev_d, marche_aleatoire = prev_rw)
  resume <- data.frame(
    methode = c("ARDL en différences (dynamique, conditionnelle)", "Marche aléatoire"),
    RMSE_dollars = c(rmse(obs - prev_d), rmse(obs - prev_rw)),
    MAE_dollars  = c(mean(abs(obs - prev_d)), mean(abs(obs - prev_rw))),
    MAPE_pct     = c(100 * mean(abs(obs - prev_d) / obs),
                     100 * mean(abs(obs - prev_rw) / obs)))
  fin_1 <- which(format(mois_d, "%Y-%m") == fin_1pas)
  dm <- NULL; n_1pas <- 0; rmse_1pas_pct <- c(NA_real_, NA_real_)
  if (length(fin_1) == 1 && fin_1 < n - 5) {
    m_1 <- ARDL::ardl(f, data = dd[1:fin_1, ], order = ordre)
    Xh  <- stats::model.matrix(ARDL::ardl(f, data = dd, order = ordre))
    n1  <- n - nrow(Xh); h <- (fin_1 + 1):n
    err_a <- dd[[y]][h] - as.numeric(Xh[h - n1, ] %*% stats::coef(m_1))
    err_r <- dd[[y]][h]                       # marche aléatoire : variation nulle
    dm <- forecast::dm.test(err_a, err_r, h = 1, alternative = "two.sided")
    n_1pas <- length(h); rmse_1pas_pct <- 100 * c(rmse(err_a), rmse(err_r))
  }
  list(par_mois = tab_mois, resume = resume, dm = dm, n_1pas = n_1pas,
       rmse_1pas_pct = rmse_1pas_pct,
       periode_test = paste(format(mois_d[test[1]], "%Y-%m"), "à",
                            format(mois_d[n], "%Y-%m")))
}

# graph_prevision() : les 36 derniers mois observés, puis, sur la période
# test, la prévision ARDL et la marche aléatoire, en dollars.
graph_prevision <- function(dfull, ph, nom = "Prévision ARDL (12 mois)") {
  hist <- utils::tail(dfull, 36)
  d1 <- data.frame(date = as.Date(hist$mois), valeur = hist$clean,
                   serie = "Réalité : cours observé")
  pm <- ph$par_mois; dt <- as.Date(zoo::as.yearmon(pm$mois))
  d2 <- rbind(data.frame(date = dt, valeur = pm$prevision_ardl, serie = nom),
              data.frame(date = dt, valeur = pm$marche_aleatoire,
                         serie = "Marche aléatoire"))
  d <- rbind(d1, d2)
  d$serie <- factor(d$serie, levels = c("Réalité : cours observé", nom, "Marche aléatoire"))
  ggplot2::ggplot(d, ggplot2::aes(date, valeur, colour = serie, linetype = serie)) +
    ggplot2::geom_line(linewidth = 0.6) +
    ggplot2::scale_colour_manual(name = NULL, values = unname(
      COULEURS[c("observe", "equilibre", "rw")])) +
    ggplot2::scale_linetype_manual(name = NULL, values = c("solid", "solid", "dashed")) +
    theme_projet +
    ggplot2::labs(title = "Prévision hors échantillon à 12 mois, en dollars",
                  x = NULL, y = "$ par part",
                  caption = "Prévision conditionnelle aux valeurs observées des facteurs. Calculs propres.")
}
