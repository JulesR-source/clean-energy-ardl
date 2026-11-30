# =============================================================================
# 06_site.R : CONSTRUCTION DU SITE ET DU SIMULATEUR DE CHOCS (annexe A11)
# =============================================================================
# Le site est un site statique : une page HTML, une feuille de style, un
# script JavaScript (les calculs du simulateur, partie 6.3 du cahier des
# charges) et les polices. Ses SOURCES sont dans site_web/ ; ce script R :
#   1. lit les fichiers de site_data/ écrits par R/script_rapport.R (aucun
#      résultat du site n'est tapé à la main ; seule la composition d'ICLN,
#      site_data/composition_icln.json, vient d'un relevé daté sur iShares) ;
#   2. écrit site_data/chocs.json (dates des chocs et de la période Covid) et,
#      s'il n'existe pas encore, site_data/liens.json (liens et auteurs, à
#      compléter par le groupe) ;
#   3. extrait du script R les morceaux de code montrés dans le site
#      (« Voir le code R ») ;
#   4. assemble site/index.html : UN SEUL fichier, tout intégré (styles,
#      polices, données, script), qui s'ouvre d'un double-clic et se publie
#      tel quel (GitHub Pages, Netlify ou shinyapps.io via R/app_site.R) ;
#   5. dessine avec R l'image de partage site/og.png (1 200 × 630 px).
# R/07_publier.R recopie ensuite site/ dans docs/site/.
# Lancement : automatique à la fin de R/script_rapport.R, ou à la main depuis
# la racine du projet : source("R/06_site.R", encoding = "UTF-8")
# Ne pas modifier site/index.html à la main : il est réécrit à chaque passage.
# =============================================================================

suppressPackageStartupMessages(library(jsonlite))
if (!exists("%||%")) `%||%` <- function(a, b) if (is.null(a)) b else a
if (!exists("CHOCS")) source("R/fonctions.R", encoding = "UTF-8")   # dates des chocs

lire_txt <- function(f) {
  if (!file.exists(f)) stop(f, " introuvable : lancer d'abord R/script_rapport.R")
  paste(readLines(f, encoding = "UTF-8", warn = FALSE), collapse = "\n")
}
ecrire_txt <- function(x, f) writeLines(enc2utf8(x), f, useBytes = TRUE)
dir.create("site", showWarnings = FALSE)

# --- 1. Fichiers ajoutés à site_data/ ------------------------------------------
# chocs.json : les périodes de chocs étudiées (CHOCS, R/fonctions.R) et la
# fenêtre Covid du modèle (16 mois, lue dans series.csv)
series <- read.csv("site_data/series.csv", stringsAsFactors = FALSE)
mois_covid <- series$date[series$covid == 1]
chocs <- data.frame(debut = format(CHOCS$debut, "%Y-%m"), fin = format(CHOCS$fin, "%Y-%m"),
                    type = CHOCS$type)
ecrire_txt(toJSON(list(chocs = chocs,
                       covid = list(debut = min(mois_covid), fin = max(mois_covid),
                                    statut = "neutralisé par indicatrices, non étudié")),
                  dataframe = "rows", auto_unbox = TRUE, pretty = TRUE), "site_data/chocs.json")

# liens.json : créé une seule fois, puis complété À LA MAIN par le groupe
# (lien du dépôt GitHub, noms). Les liens relatifs marchent tels quels une
# fois docs/ en ligne (GitHub Pages ou Netlify). Un lien vide n'est pas affiché.
if (!file.exists("site_data/liens.json"))
  ecrire_txt(toJSON(list(
    rapport_pdf = "../rapport.pdf",
    rapport_web = "../rapport.html",
    depot = "",                      # ex. "https://github.com/compte/clean-energy-ardl"
    tableau_de_bord = "../tableau-de-bord/",
    site = "",                       # adresse publique du site, pour l'image de partage
    auteurs = ""),                   # ex. "Prénom Nom, Prénom Nom et Prénom Nom"
    auto_unbox = TRUE, pretty = TRUE), "site_data/liens.json")
liens <- fromJSON("site_data/liens.json")
# Ouverte d'un double-clic depuis site/, la page cherche le rapport à côté :
# on garde les liens relatifs (ils deviennent justes une fois dans docs/site/).

# --- 2. Morceaux de code R montrés dans le site --------------------------------
# extraire() : lignes d'un fichier entre deux motifs (le second inclus ou non),
# avec le bloc de commentaires qui précède le premier si demandé.
extraire <- function(fichier, de, a, inclure_fin = FALSE, commentaire_avant = FALSE) {
  x <- readLines(fichier, encoding = "UTF-8", warn = FALSE)
  i <- grep(de, x)[1]; if (is.na(i)) return(NULL)
  j <- grep(a, x); j <- j[j > i][1]; if (is.na(j)) return(NULL)
  if (!inclure_fin) j <- j - 1
  if (commentaire_avant) while (i > 1 && grepl("^#", x[i - 1])) i <- i - 1
  sortie <- x[i:j]
  while (length(sortie) && !nzchar(trimws(sortie[length(sortie)]))) sortie <- sortie[-length(sortie)]
  paste(sortie, collapse = "\n")
}
SCR <- "R/script_rapport.R"
coller_code <- function(..., sep = "# ...") { v <- Filter(Negate(is.null), list(...)); if (length(v)) paste(v, collapse = paste0("\n\n", sep, "\n\n")) }
code <- Filter(Negate(is.null), list(
  donnees    = extraire(SCR, "^# --- 1\\.1 ", "^# --- 1\\.3 "),
  modele     = extraire(SCR, "^# --- 6b\\.1 ", "^# --- 6b\\.3 "),
  simulateur = coller_code(extraire(SCR, "^# --- 6b\\.4 ", "^# --- 6b\\.5 "),
                           extraire(SCR, "^# Effets cumulés sur 24 mois, avec leurs bandes",
                                    "site_data/multiplicateurs\\.csv", inclure_fin = TRUE)),
  stress     = extraire(SCR, "^# \\(c\\) Stress test", "^str\\(transmission\\)", inclure_fin = TRUE),
  annee2022  = extraire(SCR, "^# \\(b\\) Rejouer 2022", "^# \\(c\\) Stress test"),
  montecarlo = coller_code(extraire("R/fonctions_econometrie.R", "^simuler_icln_mc <- function", "^}",
                                    inclure_fin = TRUE, commentaire_avant = TRUE),
                           extraire(SCR, "^N_MC ", "^stopifnot\\(all\\(sapply\\(mc_icln", inclure_fin = TRUE)),
  sql        = coller_code(extraire("sql/01_creer_tables.sql", "^-- nom : creer_base", "^-- nom : creer_chocs"),
                           extraire("sql/02_charger.sql", "^-- nom : copier", "^-- nom : chocs"),
                           extraire("sql/03_controles.sql", "^-- nom : mois_manquants", "^-- nom : covid"),
                           extraire("sql/04_analyses.sql", "^-- nom : variations_par_periode", "^-- nom : correlations"), sep = "-- ..."),
  fiabilite  = coller_code(extraire(SCR, "^# --- 6b\\.3 ", "^# --- 6b\\.4 "),
                           extraire(SCR, "^# --- 8\\.3 ", "^# --- 8\\.5 "))))

# --- 3. Les données du site ----------------------------------------------------
mult <- read.csv("site_data/multiplicateurs.csv")
mult <- mult[, !grepl("^effet_", names(mult))]   # approximations : non affichées (cahier, 8)
ser  <- series[, c("date", "clean", "wti", "r10", "nasdaq", "ajuste_1mois_dollars", "covid")]
morceaux <- c(
  coef   = lire_txt("site_data/coefficients.json"),
  tests  = lire_txt("site_data/tests.json"),
  stress = lire_txt("site_data/stress.json"),
  r22    = lire_txt("site_data/rejouer_2022.json"),
  comp   = lire_txt("site_data/complements.json"),
  mult   = toJSON(mult, dataframe = "rows", digits = NA),
  series = toJSON(ser, dataframe = "rows", digits = NA, na = "null"),
  chocs  = toJSON(chocs, dataframe = "rows"),
  liens  = toJSON(liens, auto_unbox = TRUE),
  code   = toJSON(code, auto_unbox = TRUE),
  genere_le = toJSON(format(Sys.Date()), auto_unbox = TRUE))
# Composition d'ICLN (relevé daté sur le site d'iShares, R/09_composition_icln.R) :
# sert seulement à décrire ce que contient l'ETF, pas au modèle
if (file.exists("site_data/composition_icln.json"))
  morceaux["icln"] <- lire_txt("site_data/composition_icln.json")
# Monte-Carlo (bloc 7.6) : 101 quantiles × 25 mois, arrondis à 6 décimales
if (file.exists("site_data/monte_carlo.json")) {
  mc <- fromJSON("site_data/monte_carlo.json")
  morceaux["mc"] <- toJSON(mc, digits = 6, auto_unbox = TRUE)
}
donnees <- paste0("{", paste0('"', names(morceaux), '": ', morceaux, collapse = ",\n"), "}")
stopifnot(validate(donnees))                          # JSON bien formé
donnees <- gsub("</", "<\\/", donnees, fixed = TRUE)  # sans danger dans <script>

# --- 4. Assemblage de site/index.html (un seul fichier, tout intégré) ----------
# regexpr() + substr() plutôt que sub() : le texte est recopié sans
# interprétation des barres obliques inverses.
remplacer <- function(txt, de, a, quoi) {
  i <- regexpr(de, txt, fixed = TRUE); j <- regexpr(a, txt, fixed = TRUE)
  if (i < 0 || j < 0) stop("marque ", de, " absente de site_web/index.html")
  paste0(substr(txt, 1, i - 1), quoi, substr(txt, j + nchar(a), nchar(txt)))
}
en_base64 <- function(f) base64enc::base64encode(f)
css <- lire_txt("site_web/assets/style.css")
for (police in list.files("site_web/assets/fonts", pattern = "\\.woff2$")) {
  css <- gsub(paste0('url("fonts/', police, '")'),
              paste0('url("data:font/woff2;base64,', en_base64(file.path("site_web/assets/fonts", police)), '")'),
              css, fixed = TRUE)
}
js <- lire_txt("site_web/assets/app.js")
stopifnot(!grepl("</script", js, ignore.case = TRUE))
page <- lire_txt("site_web/index.html")
page <- remplacer(page, "<!--STYLES-->", "<!--/STYLES-->", paste0("<style>\n", css, "\n</style>"))
page <- remplacer(page, "<!--SCRIPTS-->", "<!--/SCRIPTS-->",
                  paste0("<script>window.DONNEES = ", donnees, ";</script>\n<script>\n", js, "\n</script>"))
if (nzchar(liens$site %||% ""))           # image de partage : adresse absolue si connue
  page <- sub('content="og.png"', paste0('content="', sub("/?$", "/", liens$site), 'og.png"'), page, fixed = TRUE)
ecrire_txt(page, "site/index.html")
# Données seules, pour qui veut servir site_web/ tel quel (développement)
ecrire_txt(paste0("window.DONNEES = ", donnees, ";"), "site_web/donnees.js")

# --- 5. Image de partage (Open Graph, 1 200 × 630 px), dessinée avec R ---------
dessiner_og <- function(f = "site/og.png") {
  png(f, width = 1200, height = 630, type = if (capabilities("cairo")) "cairo" else "Xlib", bg = "#121C24")
  on.exit(dev.off())
  op <- par(mar = c(0, 0, 0, 0)); on.exit(par(op), add = TRUE)
  plot.new(); plot.window(xlim = c(0, 1200), ylim = c(0, 630), xaxs = "i", yaxs = "i")
  x <- seq(560, 1150, length.out = nrow(series)); yv <- log(series$clean)
  y <- 120 + (yv - min(yv)) / diff(range(yv)) * 360
  for (k in seq_len(nrow(CHOCS))) {                 # périodes de chocs, en fond
    a <- match(format(CHOCS$debut[k], "%Y-%m"), series$date); b <- match(format(CHOCS$fin[k], "%Y-%m"), series$date)
    if (!is.na(a) && !is.na(b)) rect(x[a], 100, x[b], 500, border = NA,
      col = adjustcolor(if (grepl("pétrol", CHOCS$type[k])) "#E69F00" else "#56B4E9", 0.28))
  }
  cv <- which(series$covid == 1); rect(x[min(cv)], 100, x[max(cv)], 500, border = NA, col = adjustcolor("#999999", 0.3))
  lines(x, y, col = "#5FBF92", lwd = 5)
  text(60, 520, "Énergies propres", adj = c(0, 0), col = "white", cex = 4.2, font = 2)
  text(60, 450, "face aux chocs", adj = c(0, 0), col = "white", cex = 4.2, font = 2)
  text(60, 380, "Pétrole, taux à 10 ans et Nasdaq :", adj = c(0, 0), col = "#B9C4BF", cex = 2)
  text(60, 340, "la réaction de l'ETF ICLN, 2008-2026", adj = c(0, 0), col = "#B9C4BF", cex = 2)
  text(60, 200, "Simulateur de chocs · Monte-Carlo · Stress test", adj = c(0, 0), col = "white", cex = 1.7)
  text(60, 70, "Projet ARDL · M1 FRD · Université Catholique de Lille", adj = c(0, 0), col = "#8FA39A", cex = 1.5)
}
dessiner_og()

taille <- file.size("site/index.html") / 1024
cat(sprintf("Site : site/index.html (%.0f Ko, un seul fichier) et site/og.png.\n", taille))
if (taille > 1500) warning("Le site dépasse 1,5 Mo (limite fixée pour le site).")
