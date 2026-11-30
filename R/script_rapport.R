# =============================================================================
# R/script_rapport.R : script de référence du rapport
#
# Titre   : Les actions des énergies propres face aux chocs pétroliers et aux
#           chocs de taux. Une analyse ARDL de l'indice S&P Global Clean
#           Energy (2008-2026) (même titre que rapport/rapport.qmd)
#
# Le test aux bornes ne trouve pas de
# relation de long terme ; le modèle retenu pour l'interprétation est donc le
# modèle EN DIFFÉRENCES (section 6 bis). Le modèle en niveau sert
# au test aux bornes ; ses mesures de long terme sont descriptives (annexe).
# Auteurs : Jules Richez, Farès Bentrari, Zakaria Dona-Erie (M1 FRD, Université Catholique de Lille)
# Version de R : 4.3 ou plus récente (voir sessionInfo() à la fin)
#
# Objectif : ce script fait TOUT le travail chiffré du rapport, du
# téléchargement des données aux fichiers exportés pour le site et le tableau
# de bord. Chaque chiffre du rapport doit pouvoir être retrouvé dans une
# sortie de ce script.
#
# Comment le lancer : ouvrir le projet RStudio (dossier clean-energy-ardl),
# puis Source (Ctrl + Maj + S). Le répertoire de travail doit être la racine
# du projet (là où se trouvent les dossiers R/, data/, rapport/).
#
# Qui écrit quoi :
#   Section 0, 1, 2, 8, 9 : Jules (écrites)
#   Sections 3 à 7        : Farès (économétrie) ; bloc 7.5 : Zakaria
#                           (chocs en dollars, rejouer 2022, stress test).
# =============================================================================


# =============================================================================
# SECTION 0 : PARAMÈTRES ET PACKAGES                                  (Jules)
# =============================================================================

# --- 0.1 Paramètres du projet : on ne les change qu'ici --------------------
RAFRAICHIR_DONNEES <- FALSE   # TRUE : retélécharger Yahoo et FRED et
                              # réécrire le classeur Excel.
                              # FALSE : tout repart du classeur Excel
                              # data/base_projet.xlsx (la base figée du rapport).
RECALCULER         <- FALSE   # TRUE : refaire les calculs longs mis en cache
GRAINE             <- 2026    # graine commune à toutes les simulations
DEBUT_DONNEES      <- "2008-07"  # premier mois complet d'ICLN (créé le 24/06/2008)
DEBUT_ESTIMATION   <- "2008-07"  # à avancer SEULEMENT si les tests de
                                 # stabilité l'imposent
DEBUT_AUTRE_PERIODE <- "2014-01" # variante « autre période » de la robustesse
                                 # si toute la période est retenue
MAX_ORDER          <- 6       # retard maximal testé par auto_ardl
CAS                <- 3       # cas 3 de Pesaran et al. : constante, pas de tendance
FENETRE_COVID      <- "longue"  # indicatrices Covid : "courte" (mars-déc. 2020)
                                # ou "longue" (mars 2020-juin 2021). Choix et
                                # justification : Farès, section 4.1
set.seed(GRAINE)

# --- 0.2 Packages ------------------------------------------------------------
# Si un package manque, il est installé automatiquement depuis le CRAN.
packages <- c("quantmod", "xts", "zoo", "ARDL", "tseries", "urca",
              "performance", "lmtest", "strucchange", "FinTS", "ggplot2",
              "writexl", "readxl", "car", "forecast", "jsonlite", "sandwich")
manquants <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(manquants) > 0) install.packages(manquants)
suppressPackageStartupMessages(invisible(lapply(packages, library, character.only = TRUE)))

# --- 0.3 Dossiers et fonctions communes -------------------------------------
for (d in c("data/brut", "site_data", "mc", "rapport/figures", "rapport/tableaux"))
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
source("R/fonctions.R", encoding = "UTF-8")
fixer_fenetre_covid(FENETRE_COVID)            # zone grise des figures = indicatrices du modèle
source("R/fonctions_econometrie.R", encoding = "UTF-8") # tests, diagnostics, bootstrap
BOOT_B <- 500                                 # nombre de tirages du bootstrap (Farès)

# Petit outil : enregistrer une figure au même format partout (PNG, 300 dpi)
sauver_figure <- function(g, nom, largeur = 17, hauteur = 10) {
  ggsave(file.path("rapport/figures", paste0(nom, ".png")), g,
         width = largeur, height = hauteur, units = "cm", dpi = 300, bg = "white")
}


# =============================================================================
# SECTION 1 : DONNÉES                              (Jules)
# =============================================================================

# --- 1.1 La base : le classeur Excel est la source de tout le projet -------
# Le classeur data/base_projet.xlsx est LA base du projet : le rapport, le
# site et le tableau de bord partent tous de lui.
#  - S'il n'existe pas encore (première exécution) ou si RAFRAICHIR_DONNEES
#    = TRUE : on télécharge les séries réelles (Yahoo Finance : ICLN, Nasdaq,
#    PBW, ACWI ; FRED : WTI, taux à 10 ans, taux de la Fed), puis on écrit le
#    classeur en section 2.3.
#  - Sinon : on relit l'onglet « niveaux » du classeur, et rien d'autre. Le
#    classeur n'est alors jamais réécrit : les chiffres restent figés.
FICHIER_EXCEL <- "data/base_projet.xlsx"
ECRIRE_EXCEL  <- RAFRAICHIR_DONNEES || !file.exists(FICHIER_EXCEL)
if (ECRIRE_EXCEL) {
  series <- collecter_series(from = "2008-06-01")    # moyennes mensuelles
  base   <- construire_base(series, debut = DEBUT_DONNEES)
  date_telechargement <- readLines("data/brut/date_telechargement.txt")
} else {
  base <- lire_base_excel(FICHIER_EXCEL)                   # onglet « niveaux »
  date_telechargement <- date_telechargement_excel(FICHIER_EXCEL)  # onglet « sources »
}

# --- 1.2 Logs et indicatrices Covid ---------------------------------------
# preparer_donnees() (R/fonctions.R) crée :
#   dfull  : tableau complet (niveaux, logs, indicatrices courtes et longues)
#   df     : série temporelle des 4 variables du modèle (lclean, lwti, r10, lnasdaq)
#   df_dum : df + les 10 indicatrices Covid c2020m03 … c2020m12
# Pourquoi le log ? Un coefficient entre deux logs est une ÉLASTICITÉ :
# « +1 % de pétrole » donne « +θ % sur l'indice ». Le taux reste en points.
don        <- preparer_donnees(base)
dfull      <- don$dfull
df         <- don$df
df_dum     <- don$df_dum
mois       <- don$mois
noms_covid <- don$noms_covid           # c2020m03 … c2020m12 (variante « Covid court »)
noms_covid_long <- don$noms_covid_long # c2020m03_l … c2021m06_l (16 mois : modèle retenu)
# Les indicatrices DU MODÈLE (choix FENETRE_COVID, section 0 ; justification
# en section 4.1). Définies ici pour que le tableau des variables les décrive.
noms_dum <- if (FENETRE_COVID == "longue") noms_covid_long else noms_covid

# --- 1.3 Contrôles de la base (livrable de l'étape 1) ----------------------
N_OBS   <- nrow(dfull)
DEBUT_TXT <- format(mois[1], "%Y-%m"); FIN_TXT <- format(mois[N_OBS], "%Y-%m")
stopifnot(sum(is.na(dfull[, c("clean", "nasdaq", "wti", "r10")])) == 0)
stopifnot(N_OBS >= 60)                 # au moins 60 observations
stopifnot(sum(dfull[, noms_covid]) == 10)   # les 10 mois Covid sont bien là
cat("Base : ", N_OBS, " mois, de ", DEBUT_TXT, " à ", FIN_TXT,
    " (téléchargée le ", date_telechargement, ")\n", sep = "")

# --- 1.4 Copie CSV du classeur ---------------------------------
# Simple copie de travail, recalculée à chaque exécution À PARTIR du classeur
# Excel (niveaux, logs et indicatrices en un seul fichier texte, lisible par
# n'importe quel logiciel). La source reste le classeur.
write.csv(data.frame(mois = format(mois, "%Y-%m"),
                     dfull[, setdiff(names(dfull), "mois")]),
          "data/base_projet.csv", row.names = FALSE)

# (Le classeur Excel est écrit en section 2.3, une fois les statistiques
# descriptives calculées, pour qu'il contienne aussi ces tableaux.)

# --- 1.5 Tableau des variables (partie 3 du rapport) -----------------------
tab_variables <- tableau_variables(DEBUT_TXT, FIN_TXT, noms_dum)   # 16 indicatrices
write.csv(tab_variables, "rapport/tableaux/tab_variables.csv", row.names = FALSE)


# =============================================================================
# SECTION 2 : GRAPHIQUES EN NIVEAU ET STATISTIQUES DESCRIPTIVES
#                                                    (Jules)
# =============================================================================

# --- 2.1 Figure 1 : les 4 séries en niveau, chocs annotés, Covid grisé -----
fig_series <- graph_series_niveau(dfull)
sauver_figure(fig_series, "fig1_series_niveau", hauteur = 11)

# --- 2.2 Statistiques descriptives (cours de finance, chapitre 2) ----------
tab_desc <- stats_desc(dfull)
write.csv(tab_desc, "rapport/tableaux/tab_descriptives.csv", row.names = FALSE)
print(tab_desc[, c("variable", "moyenne", "ecart_type", "minimum", "maximum",
                   "rdt_annualise_pct", "vol_annualisee_pct", "max_drawdown_pct")],
      digits = 3)

# Chiffres utilisés dans le texte de la partie Données (lus par le Quarto)
chiffres_donnees <- list(
  n_obs = N_OBS, debut = DEBUT_TXT, fin = FIN_TXT,
  telecharge_le = date_telechargement,
  icln_premier = dfull$clean[1], icln_dernier = dfull$clean[N_OBS],
  desc = tab_desc)
saveRDS(chiffres_donnees, "data/chiffres_donnees.rds")

# --- 2.3 Classeur Excel des données --------
# C'est le fichier joint au mail avec le PDF, et la source de tout le projet.
# Il n'est écrit qu'après un téléchargement (ECRIRE_EXCEL, section 1.1) ;
# sinon on ne le touche pas. Un onglet par usage :
#   lisez_moi    : ce que contient chaque onglet, période, date de téléchargement
#   niveaux      : séries dans leur unité réelle ($, points, %)
#   logs         : séries transformées utilisées dans le modèle
#   indicatrices : les 10 indicatrices Covid (1 le mois concerné, 0 sinon)
#   variables    : définition, source, unité, transformation, signe attendu
#   descriptives : statistiques descriptives (dont volatilité et drawdown)
#   sources      : source, code, unité et rôle de chaque série
mois_txt <- format(mois, "%Y-%m")
if (ECRIRE_EXCEL) {
lisez_moi <- data.frame(
  rubrique = c("Projet", "Rôle de ce classeur", "Période", "Observations", "Fréquence",
               "Téléchargé le", "Onglet niveaux", "Onglet logs",
               "Onglet indicatrices", "Onglet variables", "Onglet descriptives",
               "Onglet sources", "Produit par"),
  contenu = c("ARDL : ICLN face aux chocs pétroliers et aux chocs de taux",
              "Base de tout le projet : le script R relit l'onglet niveaux et recalcule le reste",
              paste(DEBUT_TXT, "à", FIN_TXT), as.character(N_OBS),
              "Mensuelle (moyenne mensuelle des données quotidiennes pour Yahoo Finance)",
              date_telechargement,
              "Séries en niveau : ICLN, Nasdaq, WTI, taux à 10 ans, PBW, ACWI, taux de la Fed",
              "Logarithmes utilisés dans le modèle (le taux reste en %)",
              "Indicatrices Covid de mars à décembre 2020",
              "Définition, source, unité, transformation et signe attendu",
              "Moyenne, écart-type, extrêmes, rendement et volatilité annualisés, maximum drawdown",
              "Source, producteur d'origine, code, unité et lien de vérification de chaque série",
              "R/script_rapport.R (section 2.3), à partir des données téléchargées"))
write_xlsx(list(
  lisez_moi    = lisez_moi,
  niveaux      = data.frame(mois = mois_txt,
                            dfull[, c("clean", "nasdaq", "wti", "r10",
                                      "pbw", "acwi", "fedfunds")]),
  logs         = data.frame(mois = mois_txt,
                            dfull[, c("lclean", "lwti", "r10", "lnasdaq",
                                      "lpbw", "lacwi")]),
  indicatrices = data.frame(mois = mois_txt, dfull[, noms_covid]),
  variables    = tab_variables,
  descriptives = tab_desc,
  sources      = data.frame(variable = SERIES_PROJET$nom,
                            description = SERIES_PROJET$libelle,
                            source = SERIES_PROJET$source_txt,
                            producteur = SERIES_PROJET$producteur,
                            code = SERIES_PROJET$code,
                            lien = SERIES_PROJET$url,
                            unite = SERIES_PROJET$unite,
                            role = SERIES_PROJET$role,
                            agregation = "moyenne mensuelle",
                            telecharge_le = date_telechargement)),
  FICHIER_EXCEL)
}


# =============================================================================
# SECTION 3 : STATIONNARITÉ                                       (Farès)
# =============================================================================
# Objectif (partie 4 du rapport) : montrer que les quatre séries sont I(0) ou
# I(1) et qu'AUCUNE n'est I(2), condition de l'ARDL (Pesaran et al., 2001).
# Méthode : ADF, PP (H0 = racine unitaire) et KPSS (H0 = stationnarité), en
# niveau puis en différence première. Détail des spécifications dans
# tester_serie() (R/fonctions_econometrie.R). On teste sur la série complète : les mois
# Covid ne sont pas neutralisés ici (une indicatrice n'a pas de sens dans un
# test de racine unitaire sans régression), ce que le rapport précise.

# --- 3.1 Tests et classement ------------------------------------------------
stat_res <- tableau_stationnarite(dfull)
tab_stationnarite_detail <- stat_res$detail      # annexe : toutes les statistiques
tab_stationnarite        <- stat_res$synthese    # corps du rapport et export
print(tab_stationnarite, digits = 3)
write.csv(tab_stationnarite_detail, "rapport/tableaux/tab_stationnarite_detail.csv", row.names = FALSE)
write.csv(tab_stationnarite,        "rapport/tableaux/tab_stationnarite.csv",        row.names = FALSE)
if (any(tab_stationnarite$ordre == "à examiner"))
  warning("Une série n'est pas clairement stationnaire en différence : risque I(2), à examiner.")

# --- 3.2 Figure : moyenne et variance mobiles sur 12 mois ------------------
fig_stat <- graph_stationnarite(dfull)
sauver_figure(fig_stat, "fig_stationnarite", hauteur = 12)


# =============================================================================
# SECTION 4 : PÉRIODE, RETARDS ET ESTIMATION ARDL                 (Farès)
# =============================================================================
# Trois décisions, toutes documentées dans le rapport :
#  (1) la fenêtre des indicatrices Covid (courte : mars-déc. 2020 ; longue :
#      mars 2020-juin 2021) ;
#  (2) la période d'estimation (DEBUT_ESTIMATION, section 0) ;
#  (3) les retards, par l'AIC (comparé au BIC).

# --- 4.1 Indicatrices Covid : courtes ou longues ? ---------------------------
# Ce sont les TESTS qui ont signalé le problème : avec les 10 indicatrices
# courtes (mars-décembre 2020), le modèle échoue à 3 diagnostics
# (autocorrélation de Breusch-Godfrey, homoscédasticité de Breusch-Pagan hors
# mois Covid et RESET ; voir tab_spec). Remarque : avant que la normalité soit
# testée hors mois Covid, Jarque-Bera rejetait aussi ; cet échec-là venait
# des résidus nuls. Le choix de la fenêtre ne change pas la conclusion : avec
# la fenêtre courte aussi, le test aux bornes ne trouve pas de relation de
# long terme (F = 2,53 < 3,22 ; tab_spec et tableau de robustesse). L'économie l'explique :
# l'euphorie des énergies propres liée aux plans de relance et aux taux nuls
# culmine en janvier 2021 (29,37 $, plus haut depuis 2008 ; le maximum de la
# période reste juillet 2008) et se dégonfle au printemps 2021. La fenêtre
# longue (16 mois, jusqu'en juin 2021) neutralise cet épisode.
# Limite à écrire : ces 16 mois contiennent aussi la baisse d'ICLN de janvier
# à mars 2021 (-24 %), quand le taux à 10 ans passe de 1,08 % à 1,61 % : un choc
# de taux est donc retiré de l'estimation. La variante courte reste dans le
# tableau de robustesse. FENETRE_COVID est fixé en section 0 et noms_dum en
# section 1.2 (pour que les figures et le tableau des variables en tiennent compte).
fac_modele <- c("lwti", "r10", "lnasdaq")

sel_depuis <- mois >= as.yearmon(DEBUT_ESTIMATION)
df_est   <- dfull[sel_depuis, c("lclean", fac_modele, noms_dum)]   # data.frame
mois_est <- mois[sel_depuis]
cov_est  <- noms_dum[colSums(df_est[, noms_dum]) > 0]
f <- formule_ardl("lclean", fac_modele, cov_est)

# --- 4.2 Choix des retards : AIC et BIC (auto_ardl) -------------------------
sel_aic <- auto_ardl(f, data = df_est, max_order = MAX_ORDER, selection = "AIC")
sel_bic <- auto_ardl(f, data = df_est, max_order = MAX_ORDER, selection = "BIC")
cinq <- function(sel, crit) {
  t <- utils::head(as.data.frame(sel$top_orders), 5)
  names(t)[ncol(t)] <- "valeur_critere"
  cbind(critere = crit, t)
}
tab_retards <- rbind(cinq(sel_aic, "AIC"), cinq(sel_bic, "BIC"))
print(tab_retards)
write.csv(tab_retards, "rapport/tableaux/tab_retards.csv", row.names = FALSE)
# On retient l'AIC : le BIC pénalise davantage les retards, ce qui augmente
# le risque d'autocorrélation des résidus dans un modèle mensuel.
sel   <- sel_aic
m     <- sel$best_model
ordre <- sel$best_order

# --- 4.3 Comparaison des deux fenêtres Covid et de la période --------------
d_sel <- dfull[sel_depuis, ]
spec_une <- function(nom, noms) {
  cv <- noms[colSums(d_sel[, noms]) > 0]
  s  <- auto_ardl(formule_ardl("lclean", fac_modele, cv), data = d_sel,
                  max_order = MAX_ORDER, selection = "AIC")
  cbind(specification = nom, ordre = paste0("(", paste(s$best_order, collapse = ","), ")"),
        evaluer_modele(s$best_model, CAS))
}
tab_spec <- cache_rds("data/spec_covid.rds", recalculer = RECALCULER, expr = rbind(
  spec_une("Covid court : mars-déc. 2020 (10 mois)", noms_covid),
  spec_une("Covid long : mars 2020-juin 2021 (16 mois)", noms_covid_long)))
print(tab_spec, digits = 3)
write.csv(tab_spec, "rapport/tableaux/tab_spec_covid.csv", row.names = FALSE)

# Balayage de la date de début, avec l'ordre retenu. On rapporte TOUTES les
# périodes essayées (jamais seulement la meilleure : ce serait du data-mining).
DEBUTS_SCAN <- c("2008-07", "2010-01", "2012-01", "2014-01", "2016-01", "2018-01")
tab_scan <- cache_rds("data/scan_periodes.rds", recalculer = RECALCULER, expr =
  scan_periodes(dfull, mois, DEBUTS_SCAN, ordre, noms_dum, cas = CAS))
print(tab_scan, digits = 3)
write.csv(tab_scan, "rapport/tableaux/tab_scan_periodes.csv", row.names = FALSE)

cat("Ordre retenu : ARDL(", paste(ordre, collapse = ", "), ")\n", sep = "")


# =============================================================================
# SECTION 5 : BOUNDS TEST, LONG TERME, ECM         (Farès)
#             + FIGURE « RÉALITÉ CONTRE MODÈLE »   (Jules)
# =============================================================================

# --- 5.1 Bounds test de Pesaran, Shin et Smith (2001) (Farès) -----------
# Test F (H0 : aucune relation de long terme) et test t sur le terme de
# rappel. Lecture : F > borne I(1) => cointégration ; F < borne I(0) => pas de
# cointégration ; entre les deux : indécis.
bft <- bounds_f_test(m, case = CAS, alpha = 0.05)
btt <- bounds_t_test(m, case = CAS, alpha = 0.05)
b_f <- lire_bornes(bft); b_t <- lire_bornes(btt)
verdict_coint   <- verdict_bornes(b_f, "F")
verdict_coint_t <- verdict_bornes(b_t, "t")
print(bft); print(btt)

# --- 5.2 Long terme, correction d'erreur, demi-vie, duration -----------------
lr  <- multipliers(m, type = "lr")                       # long terme (package)
ecm <- recm(m, case = CAS)                               # forme à correction d'erreur
phi   <- unname(coef(ecm)["ect"])                        # vitesse d'ajustement
phi_t <- summary(ecm)$coefficients["ect", "t value"]
demi_vie <- log(0.5) / log(1 + phi)                      # mois pour résorber la moitié d'un écart
tab_th <- theta_hac(m)                                   # θ avec écarts-types robustes (Newey-West)
dur    <- duration_equivalente(tab_th)                   # D et son intervalle à 95 %
print(tab_th, digits = 3); print(dur, digits = 3)
write.csv(tab_th, "rapport/tableaux/tab_long_terme.csv", row.names = FALSE)
if (verdict_coint != "oui")
  message("Pas de cointégration au seuil de 5 % (F = ", round(b_f[["stat"]], 2),
          " ; borne I(0) = ", round(b_f[["I0"]], 2), "). Les θ, φ, la demi-vie et D sont",
          " descriptifs : ils vont en annexe ; le modèle interprété est le modèle en",
          " différences (section 6 bis).")

# Cas 2 du cours (constante restreinte), sur le même modèle : complément
# demandé par la comparaison avec l'exemple du cours (bounds_f_test(..., case = 2)).
bft_cas2 <- bounds_f_test(m, case = 2, alpha = 0.05)
b_f_cas2 <- lire_bornes(bft_cas2)
verdict_cas2 <- verdict_bornes(b_f_cas2, "F")

# --- 5.x Figure d'annexe : cours, valeur ajustée et ajustement de long terme
# (Jules). LT = θ0 + θ1·lwti + θ2·r10 + θ3·lnasdaq, calculé sur tous les
# mois. Sans cointégration, exp(LT) n'est PAS un équilibre vers lequel
# l'indice reviendrait : en médiane, il est 68 % sous le cours de 2008 à 2012
# et 45 % sous le cours depuis 2022. La figure va donc en annexe (A4), avec
# une étiquette descriptive. La figure du corps (fig3) vient du modèle en
# différences (section 6 bis).
th <- theta_lt(m)                                        # θ0 … θ3, par leur nom
LT <- equilibre_lt(th, df_est)                           # ajustement de long terme (log)
ajuste <- as.numeric(fitted(m))                          # valeur ajustée (log)
fig_lt <- graph_realite_modele(mois_est, df_est$lclean, LT, ajuste,
  titre = "ICLN : modèle en niveau et ajustement de long terme (descriptif)")
sauver_figure(fig_lt, "fig_annexe_ajustement_long_terme")
ecart_lt <- 100 * (exp(LT - df_est$lclean) - 1)          # LT en % du cours
an_est <- as.integer(format(mois_est, "%Y"))
ecart_lt_med <- c(debut = median(ecart_lt[an_est <= 2012]),
                  recent = median(ecart_lt[an_est >= 2022]))
cat(sprintf("En %s, ICLN cotait %.2f $ ; ajustement de long terme (descriptif) : %.2f $\n",
            format(tail(mois_est, 1), "%Y-%m"), exp(tail(df_est$lclean, 1)),
            exp(tail(LT, 1))))


# =============================================================================
# SECTION 6 : DIAGNOSTICS, RESET, CUSUM, CUSUMSQ                  (Farès)
# =============================================================================
# Tests sur le modèle en niveau `m`, celui du test aux bornes : ses résidus
# doivent être sains pour que le test soit valable. Les résidus sont
# homoscédastiques (Breusch-Pagan, ARCH-LM) : il n'y a rien à corriger, et les
# écarts-types robustes de theta_hac() ne servent que de vérification. La
# normalité et l'homoscédasticité sont testées hors mois Covid (fonctions_econometrie.R).
# Le modèle en différences a ses propres diagnostics (section 6 bis).
dg <- diagnostics_modele(m)
tab_diag <- dg$tab
print(tab_diag, digits = 3)
cat(dg$perf, sep = "\n")                       # sorties du package performance
write.csv(tab_diag, "rapport/tableaux/tab_diagnostics.csv", row.names = FALSE)

cu <- cusum_ardl(m, mois_est)
verdict_cusum   <- cu$verdict_cusum
verdict_cusumsq <- cu$verdict_cusumsq
cat("CUSUM :", verdict_cusum, "; CUSUMSQ :", verdict_cusumsq, "\n")
fig_cusum <- graph_cusum(cu)
sauver_figure(fig_cusum, "fig_cusum", hauteur = 12)


# =============================================================================
# SECTION 6 BIS : LE MODÈLE EN DIFFÉRENCES, MODÈLE RETENU   (Farès)
# =============================================================================
# Pourquoi : le test aux bornes ne trouve pas de relation de long terme
# (section 5.1). On interprète alors seulement le court
# terme, avec un modèle sur les VARIATIONS mensuelles : la variation du log
# d'ICLN (≈ son rendement du mois) est expliquée par ses variations passées et
# par les variations présentes et passées du pétrole, du taux et du Nasdaq.
# Même période, mêmes 16 indicatrices Covid, retards choisis par l'AIC avec
# auto_ardl() et le même retard maximal que le modèle en niveau.

# --- 6b.1 Données en différences --------------------------------------------
dd <- data.frame(dlclean = diff(dfull$lclean), dlwti = diff(dfull$lwti),
                 dr10 = diff(dfull$r10), dlnasdaq = diff(dfull$lnasdaq),
                 dfull[-1, noms_dum])
mois_d  <- mois[-1]                                  # 1er mois perdu (différence)
garde_d <- mois_d >= as.yearmon(DEBUT_ESTIMATION)
dd <- dd[garde_d, ]; mois_d <- mois_d[garde_d]; rownames(dd) <- NULL
fac_d <- c("dlwti", "dr10", "dlnasdaq")
cov_d <- noms_dum[colSums(dd[, noms_dum]) > 0]        # les 16 indicatrices
f_d   <- formule_ardl("dlclean", fac_d, cov_d)

# --- 6b.2 Retards et estimation ---------------------------------------------
sel_d   <- auto_ardl(f_d, data = dd, max_order = MAX_ORDER, selection = "AIC")
sel_d_bic <- auto_ardl(f_d, data = dd, max_order = MAX_ORDER, selection = "BIC")
m_d     <- sel_d$best_model
ordre_d <- sel_d$best_order
tab_retards_d <- rbind(cinq(sel_d, "AIC"), cinq(sel_d_bic, "BIC"))
write.csv(tab_retards_d, "rapport/tableaux/tab_retards_differences.csv", row.names = FALSE)
cat("Modèle en différences : ARDL(", paste(ordre_d, collapse = ", "), ")\n", sep = "")
print(summary(m_d))
co_d <- summary(m_d)$coefficients
tab_coef_d <- data.frame(terme = rownames(co_d), estimation = co_d[, 1],
                         ecart_type = co_d[, 2], t = co_d[, 3], p_value = co_d[, 4],
                         row.names = NULL, stringsAsFactors = FALSE)
tab_coef_d <- tab_coef_d[!grepl("^c20[0-9]{2}m", tab_coef_d$terme), ]   # sans les indicatrices
write.csv(tab_coef_d, "rapport/tableaux/tab_coef_differences.csv", row.names = FALSE)
r2_d <- summary(m_d)$r.squared

# --- 6b.3 Diagnostics et stabilité : les mêmes tests qu'en niveau -----------
dg_d <- diagnostics_modele(m_d)
tab_diag_d <- dg_d$tab
print(tab_diag_d, digits = 3)
write.csv(tab_diag_d, "rapport/tableaux/tab_diagnostics_differences.csv", row.names = FALSE)
cu_d <- cusum_ardl(m_d, mois_d)
cat("Modèle en différences - CUSUM :", cu_d$verdict_cusum, "; CUSUMSQ :",
    cu_d$verdict_cusumsq, "\n")
sauver_figure(graph_cusum(cu_d) +
                ggplot2::labs(title = "Modèle en différences : CUSUM et CUSUMSQ"),
              "fig_cusum_differences", hauteur = 12)

# --- 6b.4 Effets cumulés (multiplicateurs) ----------------------------------
# multipliers(m_d, type = 24) : pour chaque facteur, la colonne Interim est
# l'effet cumulé sur le LOG DU NIVEAU d'ICLN, h mois après une hausse durable
# de 1 unité du facteur. Lecture : +10 % de pétrole ou de Nasdaq => 10 × m %
# sur ICLN ; +1 point de taux => 100 × m % sur ICLN.
mu_d <- multipliers(m_d, type = 24)
if (!isTRUE(all.equal(unname(mu_d$dr10$Interim),
                      unname(mult_cumules(coef(m_d), fac_d, 24, "dlclean")[, "dr10"]))))
  warning("multipliers() et mult_cumules() ne donnent pas les mêmes effets : à vérifier.")
HORIZONS <- c(0, 1, 3, 6, 12)
# Duration « de court terme » : D(h) = -100 × effet cumulé de +1 point de
# taux à h mois (même formule que la duration de long terme, mais pour un
# horizon donné : c'est une sensibilité de court terme, pas de long terme).
D_court <- setNames(-100 * mu_d$dr10$Interim[match(HORIZONS, mu_d$dr10$Period)],
                    paste0("h", HORIZONS))
print(round(D_court, 2))

# --- 6b.5 Bootstrap : bandes à 95 % des effets cumulés (B3) -----------------
# Calcul long : mis en cache dans data/tirages_bootstrap_diff.rds.
tirages_d <- cache_rds("data/tirages_bootstrap_diff.rds", recalculer = RECALCULER, expr =
  bootstrap_ardl(m_d, f_d, ordre_d, dd, B = BOOT_B, H = 24, graine = GRAINE,
                 fac = fac_d, y = "dlclean"))
bd_d <- bandes_irf(tirages_d, m_d, fac = fac_d, H = 24, y = "dlclean")
write.csv(bd_d, "rapport/tableaux/tab_bootstrap_multiplicateurs.csv", row.names = FALSE)
sauver_figure(graph_irf(bd_d, B = length(tirages_d)), "fig_bootstrap_multiplicateurs",
              hauteur = 12)
# Tableau du corps du rapport : effets en % d'ICLN à 0, 1, 3, 6 et 12 mois
ech_d <- c(dlwti = 10, dr10 = 100, dlnasdaq = 10)
choc_d <- c(dlwti = "+10 % de pétrole", dr10 = "+1 point de taux",
            dlnasdaq = "+10 % de Nasdaq")
tab_effets_d <- do.call(rbind, lapply(fac_d, function(v) {
  b <- bd_d[bd_d$facteur == v & bd_d$h %in% HORIZONS, ]
  data.frame(facteur = v, choc = choc_d[[v]], h = b$h,
             effet_pct = ech_d[[v]] * b$centre, bas_pct = ech_d[[v]] * b$bas,
             haut_pct = ech_d[[v]] * b$haut, stringsAsFactors = FALSE)
}))
write.csv(tab_effets_d, "rapport/tableaux/tab_effets_court_terme.csv", row.names = FALSE)
print(tab_effets_d, digits = 3)

# --- 6b.6 Figure du corps : la réalité contre le modèle, en dollars (A5) ----
# Valeur ajustée à un mois du modèle en différences, remise en dollars :
# log P^(t) = log P(t-1) + variation ajustée du mois t. Elle colle au cours
# parce qu'elle part du cours du mois précédent : c'est un ajustement à un mois.
aj_d <- as.numeric(fitted(m_d)); k_d <- length(aj_d); n_d <- nrow(dd)
cle  <- function(x) format(x, "%Y-%m")
lclean_d    <- dfull$lclean[match(cle(mois_d), cle(mois))]
lclean_prec <- dfull$lclean[match(cle(mois_d - 1/12), cle(mois))]
aj_niveau_d <- lclean_prec[(n_d - k_d + 1):n_d] + aj_d
fig_realite <- graph_realite_modele(mois_d, lclean_d, LT = NULL, ajuste = aj_niveau_d,
                                    source = "modèle en différences")
sauver_figure(fig_realite, "fig3_realite_contre_modele")


# =============================================================================
# SECTION 7 : VIF ET FONCTION DE PRÉVISION     (Farès ; Zakaria : analyses de court terme)
# =============================================================================
# --- 7.1 VIF : explicatif ou prévisionnel ? (seuil de 10) ------------------
cc <- check_collinearity(lm(lclean ~ lwti + r10 + lnasdaq, data = df_est))
vif_facteurs <- as.list(setNames(cc$VIF, cc$Term))
# Même calcul pour les facteurs du modèle retenu, en différences : c'est sur
# ses coefficients que porte la statique comparative en dollars (bloc 7.5).
cc_d <- check_collinearity(lm(dlclean ~ dlwti + dr10 + dlnasdaq, data = dd))
vif_facteurs_d <- as.list(setNames(cc_d$VIF, cc_d$Term))
type_modele  <- ifelse(max(unlist(c(vif_facteurs, vif_facteurs_d))) < 10,
                       "explicatif", "previsionnel")
print(cc); print(cc_d)

# --- 7.2 Fonction de prévision du modèle en différences : prevoir_d() (B2) --
# prevoir_d(chemin_d) : trajectoire d'ICLN, en DOLLARS, mois par mois, pour
# une trajectoire future des VARIATIONS mensuelles des facteurs.
#  - chemin_d : data.frame de H lignes, colonnes dlwti, dr10, dlnasdaq
#    (variation du log pour le pétrole et le Nasdaq, soit environ la variation
#    en % / 100 ; variation en points pour le taux) ;
#  - base : données en différences jusqu'au mois de départ (dd par défaut ;
#    dd[mois_d <= as.yearmon("2021-12"), ] pour partir de décembre 2021) ;
#  - y0 : log du cours d'ICLN au mois de départ (trouvé tout seul si NULL) ;
#  - e_fut : surprises futures (0 : trajectoire centrale).
# Principe : prevoir_ardl() (fonctions.R) prévoit les variations d'ICLN en
# réinjectant ses propres variations prévues ; on les additionne pour
# retrouver le niveau, puis on passe en dollars.
# Pas de scénarios à 12 mois dans le rapport : sans cointégration, ils
# n'ont pas de sens. prevoir_d() sert à « rejouer 2022 » et au stress
# test de taux, avec les variations des facteurs données.
prevoir_d <- function(chemin_d, base = dd, y0 = NULL, b_use = coef(m_d),
                      e_fut = rep(0, nrow(chemin_d))) {
  if (is.null(y0)) {
    k0 <- match(cle(mois_d[nrow(base)]), cle(mois))   # mois de départ
    y0 <- dfull$lclean[k0]
  }
  d_fut <- prevoir_ardl(b_use, f_d, ordre_d, base, chemin_d, y = "dlclean",
                        e_fut = e_fut, en_log = TRUE)
  exp(y0 + cumsum(d_fut))
}
# Vérification : avec les vraies variations du dernier mois, la prévision à
# un mois doit redonner exactement la valeur ajustée du modèle (figure 3).
p_test <- prevoir_d(dd[n_d, fac_d, drop = FALSE], base = dd[1:(n_d - 1), ])
stopifnot(abs(log(p_test) - tail(aj_niveau_d, 1)) < 1e-8)

# --- 7.3 Décomposition mois par mois : decomposer_diff() (fonctions.R) ------
# Pour chaque mois : variation d'ICLN expliquée par le modèle, part du
# pétrole, du taux, du Nasdaq et du passé d'ICLN, et surprise du mois. Même
# calcul que le tableau de bord (R/05_signal.R). Contrôle : hors mois Covid,
# la variation expliquée redonne exactement la valeur ajustée du modèle.
dec_d <- decomposer_diff(coef(m_d), dd)
k_aj  <- (n_d - k_d + 1):n_d                             # mois où le modèle est ajusté
hors_cov <- rowSums(dd[k_aj, cov_d]) == 0
stopifnot(max(abs(dec_d$expliquee[k_aj][hors_cov] / 100 - aj_d[hors_cov])) < 1e-10)

# --- 7.4 Ce qui est prêt pour Zakaria ------------------------------------
# mu_d (effets cumulés), tab_effets_d et bd_d (bandes à 95 %), D_court,
# prevoir_d(), dec_d (décomposition mois par mois) et tirages_d
# (incertitude des coefficients). La section 9
# exporte vers le site les objets que C crée au bloc 7.5 : `stress` et
# `transmission` (stress test de taux) et `rejouer_2022`.
# Le bloc 7.6 (Farès) ajoute une simulation Monte-Carlo d'ICLN pour le site.
# Extensions (NARDL, Monte-Carlo du bounds test, causalité de Granger) : scripts
# séparés R/nardl_asymetrie.R, R/mc_bounds_test.R et R/granger.R.


# =============================================================================
# BLOC 7.5 DE ZAKARIA : statique comparative en dollars, rejouer 2022,
# stress test de taux et transmission du taux de la Fed
# =============================================================================
# Intégré le 18 novembre 2026. Avec ce bloc, la section 9 écrit aussi
# site_data/rejouer_2022.json et site_data/stress.json, et la figure
# rapport/figures/fig_rejouer_2022.png est créée (parties 6.2 et 7 du rapport).

# --- 7.5 Analyses de Zakaria (9.5 et 9.7, adaptées) ------------
# Tout part du modèle en différences (m_d) et de prevoir_d() : aucun chiffre
# n'est tapé à la main.

# (a) Statique comparative de court terme : le tableau 6 (tab_effets_d), en
#     dollars par part à partir du dernier cours. tab_effets_d donne l'effet en
#     points de log (≈ %) ; en dollars : p0 × (exp(effet / 100) - 1).
p0 <- exp(tail(df_est$lclean, 1))                  # dernier cours d'ICLN, en $
en_dollars <- function(x) p0 * (exp(x / 100) - 1)
tab_statique <- tab_effets_d
tab_statique$effet_dollars <- en_dollars(tab_statique$effet_pct)
tab_statique$bas_dollars   <- en_dollars(tab_statique$bas_pct)
tab_statique$haut_dollars  <- en_dollars(tab_statique$haut_pct)
write.csv(tab_statique, "rapport/tableaux/tab_statique_comparative.csv",
          row.names = FALSE)
print(tab_statique, digits = 3)

# (b) Rejouer 2022 : on part de décembre 2021 et on donne au modèle les VRAIES
#     variations du pétrole, du taux et du Nasdaq en 2022. Le modèle ne voit
#     jamais le vrai cours d'ICLN en 2022 : il le reconstruit seul.
k22    <- which(format(mois_d, "%Y") == "2022")        # les 12 mois de 2022
base21 <- dd[seq_len(min(k22) - 1), ]           # données jusqu'à déc. 2021
traj22 <- prevoir_d(dd[k22, fac_d], base = base21)   # trajectoire du modèle, $
vrai22 <- exp(dfull$lclean[match(cle(mois_d[k22]), cle(mois))])
dep22  <- exp(dfull$lclean[match("2021-12", cle(mois))])
# Qui a fait bouger ICLN en 2022 ? Somme des contributions mensuelles (points de %)
contrib22 <- colSums(dec_d[k22, c("dlwti", "dr10", "dlnasdaq", "passe_icln",
                                  "constante", "surprise")])
rejouer_2022 <- list(
  mois = format(mois_d[k22], "%Y-%m"), depart_dollars = dep22,
  modele_dollars = traj22, reel_dollars = vrai22,
  ecart_fin_pct = 100 * (tail(traj22, 1) / tail(vrai22, 1) - 1),
  contributions_points = as.list(contrib22))
print(data.frame(mois = rejouer_2022$mois, modele = round(traj22, 2),
                 reel = round(vrai22, 2)))
print(round(contrib22, 1))
# Figure (facultative) : le modèle contre le vrai cours en 2022
mois22 <- as.Date(c(as.yearmon("2021-12"), mois_d[k22]))   # départ commun
d22 <- rbind(
  data.frame(mois = mois22, valeur = c(dep22, vrai22), serie = "Cours observé"),
  data.frame(mois = mois22, valeur = c(dep22, traj22),
             serie = "Modèle, parti de décembre 2021"))
g22 <- ggplot2::ggplot(d22, ggplot2::aes(mois, valeur, colour = serie,
                                         linetype = serie)) +
  ggplot2::geom_line(linewidth = 0.8) +
  ggplot2::scale_colour_manual(name = NULL,
                               values = unname(COULEURS[c("observe", "ajuste")])) +
  ggplot2::scale_linetype_manual(name = NULL, values = c("solid", "dashed")) +
  ggplot2::scale_x_date(date_labels = "%m/%Y") +
  ggplot2::labs(title = "Rejouer 2022 : le modèle face au cours d'ICLN",
                x = NULL, y = "$ par part",
                caption = paste("Le modèle reçoit les vraies variations des trois",
                                "facteurs. Calculs propres.")) +
  theme_projet
sauver_figure(g22, "fig_rejouer_2022", hauteur = 8)

# (c) Stress test de taux échelonné : hausse durable du taux à 10 ans de
#     +0,5, +1, +2 et +3 points le premier mois, rien d'autre ne bouge.
#     On compare à la trajectoire SANS choc (la constante fait baisser les
#     deux trajectoires de la même façon) : l'écart est l'effet du choc.
H_st  <- 13                                            # h = 0 à 12 mois
zero  <- data.frame(dlwti = rep(0, H_st), dr10 = rep(0, H_st),
                    dlnasdaq = rep(0, H_st))
ref   <- prevoir_d(zero)
hz    <- c(0, 1, 3, 6, 12)
stress <- do.call(rbind, lapply(c(0.5, 1, 2, 3), function(s) {
  ch <- zero; ch$dr10[1] <- s
  tr <- prevoir_d(ch)
  r  <- tr[hz + 1] / ref[hz + 1]                      # rapport des deux trajectoires
  data.frame(palier_points = s, h = hz,
             effet_pct = 100 * (r - 1),                 # variation exacte, en %
             effet_dollars = p0 * (r - 1))              # au dernier cours, en $
}))
print(stress, digits = 3)

# (d) Transmission du taux de la Fed au taux à 10 ans, cycle 2022-2023 :
#     de combien le taux à 10 ans a-t-il monté pour 1 point de hausse du taux
#     directeur ? (de janvier 2022 au sommet du taux directeur)
k_dep <- match("2022-01", cle(mois))
k_som <- which(cle(mois) >= "2022-01" & cle(mois) <= "2023-12")
k_som <- k_som[which.max(dfull$fedfunds[k_som])]       # sommet du taux directeur
transmission <- list(
  debut = "2022-01", fin = cle(mois)[k_som],
  hausse_fed_points = dfull$fedfunds[k_som] - dfull$fedfunds[k_dep],
  hausse_10ans_points = dfull$r10[k_som] - dfull$r10[k_dep])
transmission$ratio <- with(transmission, hausse_10ans_points / hausse_fed_points)
str(transmission)


# =============================================================================
# BLOC 7.6 DE FARÈS : SIMULATION MONTE-CARLO D'ICLN (site, section Monte-Carlo)
# =============================================================================
# Ajouté le 23 novembre 2026. Le simulateur du site donne l'effet MOYEN d'un
# choc. Ici, on rejoue N avenirs possibles d'ICLN sur 25 mois (le mois du choc
# et 24 mois après) avec le modèle en différences : variations des facteurs
# tirées dans leur histoire par blocs de 6 mois hors Covid, surprises tirées
# parmi les résidus du modèle hors Covid (simuler_icln_mc(), R/fonctions_econometrie.R).
# Deux variantes : facteurs tirés dans l'histoire, ou figés (seul le choc et
# les surprises bougent). Le modèle étant linéaire, un choc durable déplace
# toutes les trajectoires de son effet cumulé : on simule SANS choc, et le site
# ajoute l'effet du choc choisi. On garde 101 quantiles par mois (0 %, 1 %, …,
# 100 %), exportés en section 9 (site_data/monte_carlo.json).
N_MC     <- 10000                                    # avenirs simulés par variante
BLOC_MC  <- 6                                        # longueur des blocs de mois tirés
covid_d  <- rowSums(dd[, cov_d, drop = FALSE]) > 0   # les 16 mois Covid, lignes de dd
res_mc   <- dec_d$surprise[!is.na(dec_d$surprise) & !covid_d] / 100   # résidus hors Covid
stopifnot(length(res_mc) == sum(lignes_hors_covid(m_d)))   # les 200 résidus du modèle
res_mc   <- res_mc - mean(res_mc)                    # centrés
mc_icln  <- cache_rds("data/monte_carlo_icln.rds", recalculer = RECALCULER, expr =
  lapply(c(historique = "historique", fige = "fige"), function(md) {
    lp <- simuler_icln_mc(coef(m_d), dd, covid_d, res_mc, H = 25, N = N_MC, mode = md,
                          L = BLOC_MC, graine = GRAINE, fac = fac_d)
    apply(lp, 2, stats::quantile, probs = seq(0, 1, 0.01), names = FALSE)   # 101 × 25
  }))
stopifnot(all(sapply(mc_icln, function(q) all(dim(q) == c(101, 25)))))
# Lecture : cours d'ICLN dans 12 mois (h = 11 : le mois du choc + 11), sans choc
q12 <- p0 * exp(mc_icln$historique[c(6, 51, 96), 12])
cat(sprintf("Monte-Carlo (%d avenirs) : ICLN dans 12 mois, médiane %.2f $ (90 %% entre %.2f et %.2f $)\n",
            N_MC, q12[2], q12[1], q12[3]))
# Figure (annexe possible) : 24 derniers mois observés, puis éventail sans choc
q_mc <- p0 * exp(mc_icln$historique[c(6, 26, 51, 76, 96), ])
dates_mc <- as.Date(tail(mois_d, 1) + (0:25) / 12)
d_mc <- data.frame(date = dates_mc, p05 = c(p0, q_mc[1, ]), p25 = c(p0, q_mc[2, ]),
                   p50 = c(p0, q_mc[3, ]), p75 = c(p0, q_mc[4, ]), p95 = c(p0, q_mc[5, ]))
h_mc <- data.frame(date = as.Date(tail(mois, 24)), cours = tail(dfull$clean, 24))
g_mc <- ggplot2::ggplot(d_mc, ggplot2::aes(date)) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = p05, ymax = p95), fill = COULEURS[["ajuste"]], alpha = 0.25) +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = p25, ymax = p75), fill = COULEURS[["ajuste"]], alpha = 0.40) +
  ggplot2::geom_line(ggplot2::aes(y = p50, colour = "Médiane simulée"), linewidth = 0.8) +
  ggplot2::geom_line(data = h_mc, ggplot2::aes(date, cours, colour = "Cours observé"), linewidth = 0.7) +
  ggplot2::scale_colour_manual(name = NULL, values = c("Cours observé" = COULEURS[["observe"]],
                                                       "Médiane simulée" = COULEURS[["ajuste"]])) +
  ggplot2::scale_x_date(date_labels = "%m/%Y") +
  ggplot2::labs(title = "Simulation Monte-Carlo d'ICLN, sans choc",
                subtitle = "Zones : 50 % et 90 % des simulations", x = NULL, y = "$ par part",
                caption = paste0("Modèle en différences ; ", format(N_MC, big.mark = " "),
                                 " avenirs, facteurs tirés par blocs de ", BLOC_MC,
                                 " mois hors Covid, graine ", GRAINE, ". Calculs propres.")) +
  theme_projet
sauver_figure(g_mc, "fig_monte_carlo", hauteur = 8)


# =============================================================================
# SECTION 8 : ROBUSTESSE ET COMPLÉMENTS        (Jules)
# =============================================================================

# --- 8.1 Tableau de robustesse unique -------------------------
# Chaque colonne est une variante, chaque ligne un résultat clé. Toutes les
# variantes utilisent la même période que le modèle de référence, sauf
# « autre période ». auto_ardl rechoisit les retards de chaque variante.
fac_ref <- c("lwti", "r10", "lnasdaq")
d_est <- dfull[mois >= as.yearmon(DEBUT_ESTIMATION), ]     # même période
cov_c_est <- noms_covid[colSums(d_est[, noms_covid]) > 0]   # variante « Covid court »

# Période de la variante « autre période » : si la période d'estimation est
# déjà raccourcie, l'autre période est l'échantillon complet ; sinon, on
# prend une période plus courte qui commence en DEBUT_AUTRE_PERIODE.
debut_autre <- if (DEBUT_ESTIMATION == DEBUT_DONNEES) DEBUT_AUTRE_PERIODE else DEBUT_DONNEES
d_autre <- dfull[mois >= as.yearmon(debut_autre), ]
cov_autre <- noms_dum[colSums(d_autre[, noms_dum]) > 0]

variantes <- list(
  reference = list(f = f, d = d_est, y = "lclean", fac = fac_ref),
  BIC       = list(f = f, d = d_est, y = "lclean", fac = fac_ref, critere = "BIC"),
  covid_court = list(f = formule_ardl("lclean", fac_ref, cov_c_est), d = d_est,
                      y = "lclean", fac = fac_ref),
  ACWI      = list(f = formule_ardl("lclean", c("lwti", "r10", "lacwi"), cov_est),
                   d = d_est, y = "lclean", fac = c("lwti", "r10", "lacwi")),
  PBW       = list(f = formule_ardl("lpbw", fac_ref, cov_est), d = d_est,
                   y = "lpbw", fac = fac_ref),
  niveau    = list(f = formule_ardl("clean", c("wti", "r10", "nasdaq"), cov_est),
                   d = d_est, y = "clean", fac = c("wti", "r10", "nasdaq"),
                   niveau = TRUE),
  autre_periode = list(f = formule_ardl("lclean", fac_ref, cov_autre), d = d_autre,
                       y = "lclean", fac = fac_ref),
  # Cas 2 de Pesaran et al. (constante restreinte), celui de l'exemple du
  # cours, puis l'exemple du cours complet (cas 2 et retard maximal de 3).
  cas2      = list(f = f, d = d_est, y = "lclean", fac = fac_ref, cas = 2),
  cours     = list(f = f, d = d_est, y = "lclean", fac = fac_ref, cas = 2,
                   max_order = 3))

rob <- cache_rds("data/robustesse.rds", recalculer = RECALCULER, expr =
  lapply(variantes, function(v)
    resume_variante(v$f, v$d, y = v$y, fac = v$fac,
                    critere = if (is.null(v$critere)) "AIC" else v$critere,
                    niveau = isTRUE(v$niveau),
                    max_order = if (is.null(v$max_order)) MAX_ORDER else v$max_order,
                    cas = if (is.null(v$cas)) CAS else v$cas)))
tab_rob <- liste_vers_tableau(rob)
write.csv(tab_rob, "rapport/tableaux/tab_robustesse.csv", row.names = FALSE)
print(tab_rob)
# Lecture de la ligne D_ou_effet_1pt : duration équivalente D (années) pour
# les variantes en log ; pour la variante « niveau », effet de +1 point de
# taux en % du dernier cours (D n'y a pas de sens).

# --- 8.2 Effets de court terme sur fenêtre glissante de 96 mois -
# La fenêtre glissante porte sur le modèle RETENU, en différences (les θ du
# modèle en niveau ne s'interprètent pas sans relation de long terme). Même ordre de retards que le modèle du
# rapport ; pour chaque fenêtre, les trois chiffres clés et leur intervalle à
# 95 % (méthode delta) : Nasdaq le mois même, taux à 1 mois, pétrole à 12 mois.
fen_d <- cache_rds("data/fenetre_glissante_diff.rds", recalculer = RECALCULER, expr =
  fenetre_glissante_d(dd, mois_d, ordre_d, L = 96, noms_covid = cov_d))
write.csv(fen_d, "rapport/tableaux/tab_fenetre_glissante.csv", row.names = FALSE)
ref_fen_d <- effets_cles_d(coef(m_d))
sauver_figure(graph_fenetre_d(fen_d, ref = ref_fen_d), "fig_fenetre_glissante", hauteur = 14)
sig_taux_fen <- fen_d$taux_1_haut < 0                     # effet du taux significatif
cat("Fenêtres : ", nrow(fen_d), " ; effet du taux à 1 mois significatif dans ",
    sum(sig_taux_fen), "\n", sep = "")

# --- 8.3 Ruptures de Bai-Perron dans le modèle en différences --
# Pas de ruptures dans l'écart à l'ajustement de long terme du modèle en
# niveau : sans cointégration, cet écart n'est pas
# stationnaire (il part d'environ +1 400 % en 2008), et la théorie de
# Bai-Perron ne s'y applique pas. Ici : ruptures dans tous les coefficients du
# modèle en différences (variables stationnaires), mois Covid retirés.
mois_reg_d <- tail(mois_d, nrow(model.matrix(m_d)))     # mois des lignes du modèle
bp_d <- rupture_bai_perron_d(m_d, mois_reg_d, h = 0.15)
cat("Bai-Perron (BIC) :", bp_d$nb_ruptures_bic, "rupture(s) ; supF =", round(bp_d$supF, 2),
    ", p =", round(bp_d$supF_p, 4), ", meilleure date :", bp_d$date_1, "\n")
sauver_figure(graph_bai_perron_d(bp_d), "fig_bai_perron")
# Effets avant et après la meilleure date de rupture (lecture descriptive :
# la date est choisie par les données).
tab_periodes <- effets_par_periode(dd, mois_d, ordre_d, bp_d$date_1, cov_d)
print(tab_periodes, digits = 3)
write.csv(tab_periodes, "rapport/tableaux/tab_bai_perron.csv", row.names = FALSE)

# --- 8.4 Prévision hors échantillon contre marche aléatoire ---
# Avec le modèle RETENU, en différences (ph_d).
# Le modèle en niveau (ph) est gardé pour mémoire, comme vérification.
ph_d <- prevision_hors_echantillon_d(dd, mois_d, f_d, ordre_d, lclean_d, H = 12,
                                     fin_1pas = "2024-12")
ph <- prevision_hors_echantillon(df_est, mois_est, f, ordre, H = 12,
                                 fin_1pas = "2024-12")
stopifnot(identical(ph$par_mois$mois, ph_d$par_mois$mois))  # même période test
print(ph_d$resume, digits = 3); print(ph_d$dm)
tab_prev <- rbind(ph_d$resume[1, ],
                  transform(ph$resume[1, ], methode = "ARDL en niveau (pour mémoire)"),
                  ph_d$resume[2, ])
rownames(tab_prev) <- NULL
write.csv(cbind(ph_d$par_mois, prevision_niveau = ph$par_mois$prevision_ardl),
          "rapport/tableaux/tab_prevision_par_mois.csv", row.names = FALSE)
write.csv(tab_prev, "rapport/tableaux/tab_prevision_resume.csv", row.names = FALSE)
fig_prev <- graph_prevision(dfull[mois >= as.yearmon(DEBUT_ESTIMATION), ], ph_d,
                            nom = "Prévision du modèle en différences (12 mois)")
sauver_figure(fig_prev, "fig_prevision_hors_echantillon")

# --- 8.5 Tous les tableaux dans un seul classeur Excel ----------------------
# Mêmes chiffres que les CSV de rapport/tableaux/, plus pratiques à relire
# et à transmettre.
write_xlsx(list(
  variables          = tab_variables,
  descriptives       = tab_desc,
  robustesse         = tab_rob,
  fenetre_glissante  = fen_d,
  bai_perron         = tab_periodes,
  prevision_resume   = tab_prev,
  prevision_par_mois = cbind(ph_d$par_mois, prevision_niveau = ph$par_mois$prevision_ardl),
  modele_differences = tab_coef_d,
  effets_court_terme = tab_effets_d,
  diagnostics_diff   = tab_diag_d,
  indicatrices_modele = data.frame(mois = format(mois, "%Y-%m"), dfull[, noms_dum])),
  "rapport/tableaux/tableaux_rapport.xlsx")


# =============================================================================
# SECTION 9 : EXPORTS POUR LE SITE ET LE TABLEAU DE BORD          (Jules)
#
# =============================================================================
# Un seul fichier de coefficients pour les deux usages :
# data/coefficients_rapport.json (tableau de bord) = site_data/coefficients.json.
# Le modèle à utiliser est le modèle EN DIFFÉRENCES (bloc "differences") ; le
# modèle en niveau n'apporte que le test aux bornes et des mesures
# descriptives (bloc "niveau"). Le contenu de chaque fichier est décrit dans
# site_data/LISEZMOI.md.

# VIF des facteurs : calculé en section 7 ; sinon, on le calcule ici
# de la même façon (relation de long terme estimée par MCO).
if (!exists("vif_facteurs")) {
  cc <- check_collinearity(lm(lclean ~ lwti + r10 + lnasdaq, data = df_est))
  vif_facteurs <- as.list(setNames(cc$VIF, cc$Term))
}
coef_d <- coef(m_d)
bande_h <- function(v, h) {                               # bande à 95 % à h mois
  b <- bd_d[bd_d$facteur == v & bd_d$h == h, ]
  c(bas = b$bas, haut = b$haut)
}
coefs <- list(
  modele_interprete = "differences",
  cointegration = unname(verdict_coint == "oui"),
  debut_estimation = DEBUT_ESTIMATION, max_order = MAX_ORDER,
  periode = list(debut = format(mois_d[1], "%Y-%m"),
                 fin = format(tail(mois_d, 1), "%Y-%m")),
  date_fin = format(tail(mois_d, 1), "%Y-%m"),
  p0 = exp(tail(df_est$lclean, 1)),                       # dernier cours, en $
  noms_covid = cov_d,
  differences = list(
    y = "dlclean", facteurs = fac_d,
    ordre = as.integer(ordre_d), n_obs = nobs(m_d), r2 = r2_d,
    sigma = summary(m_d)$sigma,
    coefficients = as.list(coef_d[!grepl("^c20[0-9]{2}m", names(coef_d))]),
    effets_cumules = list(h = 0:24, dlwti = mu_d$dlwti$Interim,
                          dr10 = mu_d$dr10$Interim, dlnasdaq = mu_d$dlnasdaq$Interim),
    bande_12_mois = lapply(setNames(fac_d, fac_d), function(v) as.list(bande_h(v, 12))),
    duration_court_terme = as.list(D_court)),
  niveau = list(
    role = "test aux bornes ; mesures de long terme descriptives",
    ordre = as.integer(ordre), cas = CAS, n_obs = nobs(m),
    bounds = list(F = b_f[["stat"]], I0_5 = b_f[["I0"]], I1_5 = b_f[["I1"]],
                  t = b_t[["stat"]], verdict = verdict_coint,
                  F_cas2 = b_f_cas2[["stat"]], verdict_cas2 = verdict_cas2),
    theta_descriptif = as.list(th),
    se_theta_robuste = as.list(setNames(tab_th$se_hac, tab_th$terme)),
    phi_descriptif = phi, demi_vie_descriptive = demi_vie),
  vif = vif_facteurs, vif_differences = vif_facteurs_d,
  type_modele = type_modele,
  # Contrôle du tableau de bord : avec ces coefficients, le dernier mois du
  # rapport doit redonner exactement cette valeur ajustée (partie 9).
  controle = list(mois = format(tail(mois_d, 1), "%Y-%m"),
                  ajuste_dollars = exp(tail(aj_niveau_d, 1))))
write_json(coefs, "data/coefficients_rapport.json", auto_unbox = TRUE,
           digits = 8, pretty = TRUE)
file.copy("data/coefficients_rapport.json", "site_data/coefficients.json",
          overwrite = TRUE)

# Séries et valeur ajustée à un mois (series.csv). Plus de colonnes
# « equilibre » et « ect » : sans cointégration, ce ne sont pas un équilibre
# ni un écart à l'équilibre.
aj_dollars <- rep(NA_real_, nrow(dfull))
aj_dollars[match(cle(mois_d[(n_d - k_d + 1):n_d]), cle(mois))] <- exp(aj_niveau_d)
write.csv(data.frame(date = format(mois, "%Y-%m"),
                     clean = dfull$clean, wti = dfull$wti, r10 = dfull$r10,
                     nasdaq = dfull$nasdaq, lclean = dfull$lclean,
                     lwti = dfull$lwti, lnasdaq = dfull$lnasdaq,
                     ajuste_1mois_dollars = aj_dollars,
                     covid = as.numeric(rowSums(dfull[, cov_d, drop = FALSE]) > 0)),
          "site_data/series.csv", row.names = FALSE)

# Effets cumulés sur 24 mois, avec leurs bandes (multiplicateurs.csv).
# Colonnes m_* : effet sur le log d'ICLN d'une hausse durable de 1 unité ;
# colonnes effet_* : la même chose en % d'ICLN pour +10 % de pétrole,
# +1 point de taux et +10 % de Nasdaq.
mc_ <- function(v, col) bd_d[bd_d$facteur == v, col]
write.csv(data.frame(
  h = 0:24,
  m_wti = mc_("dlwti", "centre"), m_wti_bas = mc_("dlwti", "bas"), m_wti_haut = mc_("dlwti", "haut"),
  m_r10 = mc_("dr10", "centre"), m_r10_bas = mc_("dr10", "bas"), m_r10_haut = mc_("dr10", "haut"),
  m_nasdaq = mc_("dlnasdaq", "centre"), m_nasdaq_bas = mc_("dlnasdaq", "bas"),
  m_nasdaq_haut = mc_("dlnasdaq", "haut"),
  effet_petrole_10pct = 10 * mc_("dlwti", "centre"),
  effet_taux_1pt = 100 * mc_("dr10", "centre"),
  effet_nasdaq_10pct = 10 * mc_("dlnasdaq", "centre")),
  "site_data/multiplicateurs.csv", row.names = FALSE)

# Résumé des tests (tests.json)
tests <- list(
  bounds = list(F = b_f[["stat"]], I0_5 = b_f[["I0"]], I1_5 = b_f[["I1"]],
                t = b_t[["stat"]], t_I0_5 = b_t[["I0"]], t_I1_5 = b_t[["I1"]],
                conclusion = switch(verdict_coint, oui = "cointégration",
                                    non = "pas de cointégration au seuil de 5 %",
                                    "zone d'indécision au seuil de 5 %"),
                F_cas2 = b_f_cas2[["stat"]], I0_5_cas2 = b_f_cas2[["I0"]],
                I1_5_cas2 = b_f_cas2[["I1"]], conclusion_cas2 = verdict_cas2),
  modele_differences = list(
    ordre = as.integer(ordre_d),
    p_values = as.list(setNames(tab_diag_d$p_value, tab_diag_d$test)),
    cusum = cu_d$verdict_cusum, cusumsq = cu_d$verdict_cusumsq),
  modele_niveau = list(
    p_values = as.list(setNames(tab_diag$p_value, tab_diag$test)),
    cusum = verdict_cusum, cusumsq = verdict_cusumsq),
  normalite = "Jarque-Bera et Shapiro-Wilk calculés hors mois Covid (résidus nuls par construction)")
if (exists("tab_stationnarite")) tests$stationnarite <- tab_stationnarite
if (file.exists("mc/resultats_mc.rds")) {              # étude Monte-Carlo du test aux bornes, si elle existe
  mc_res <- readRDS("mc/resultats_mc.rds")
  tests[c("cv_sim_5", "niveau_reel", "p_emp")] <- mc_res[c("cv_sim_5", "niveau_reel", "p_emp")]
}
write_json(tests, "site_data/tests.json", auto_unbox = TRUE, digits = 6, pretty = TRUE)

# Analyses du bloc 7.5 : exportées seulement si elles existent.
# Pas de scenarios.json : sans cointégration, pas de scénarios à 12 mois.
# S'il y avait cointégration, il faudrait revenir au modèle en
# niveau et à ses scénarios.
if (exists("rejouer_2022")) {
  write_json(rejouer_2022, "site_data/rejouer_2022.json", auto_unbox = TRUE,
             digits = 6, pretty = TRUE)
} else message("rejouer_2022.json non exporté : objet rejouer_2022 absent (Zakaria).")
if (all(sapply(c("stress", "transmission"), exists))) {
  write_json(list(paliers = as.data.frame(stress), transmission = transmission),
             "site_data/stress.json", auto_unbox = TRUE, digits = 6, pretty = TRUE)
} else message("stress.json non exporté : objets stress, transmission absents (Zakaria).")

# Compléments pour le site (ajout du 23 novembre 2026) : période des données,
# rupture de 2012 et prévision hors échantillon (annexes A3 et A5), pour que le
# site ne recopie aucun chiffre à la main (règle 1).
write_json(list(
  donnees = list(debut = DEBUT_TXT, fin = FIN_TXT, n_mois = N_OBS,
                 telechargees_le = date_telechargement),
  rupture = list(supF = bp_d$supF, p = bp_d$supF_p, date = bp_d$date_1,
                 ic_bas = bp_d$ic_1[["bas"]], ic_haut = bp_d$ic_1[["haut"]],
                 ruptures_bic = bp_d$nb_ruptures_bic),
  effets_par_periode = tab_periodes,
  prevision = list(resume = tab_prev,
                   dm_p = if (is.null(ph_d$dm)) NA else unname(ph_d$dm$p.value),
                   n_previsions_1_mois = ph_d$n_1pas,
                   debut_test = as.character(ph_d$par_mois$mois[1]),
                   fin_test = as.character(tail(ph_d$par_mois$mois, 1)))),
  "site_data/complements.json", auto_unbox = TRUE, digits = 6, pretty = TRUE)

# Simulation Monte-Carlo (bloc 7.6 de Farès) : 101 quantiles par mois des
# variations cumulées du log d'ICLN SANS choc ; le site y ajoute l'effet du
# choc choisi (multiplicateurs.csv). Lignes : quantiles 0 %, 1 %, …, 100 % ;
# colonnes : h = 0 (mois du choc) à 24 mois.
if (exists("mc_icln")) {
  write_json(list(N = N_MC, bloc_mois = BLOC_MC, graine = GRAINE, h = 0:24,
                  probs = seq(0, 1, 0.01), historique = mc_icln$historique,
                  fige = mc_icln$fige),
             "site_data/monte_carlo.json", auto_unbox = TRUE, digits = 6)
}

# Site et simulateur de chocs (annexe A11) : site/index.html est
# reconstruit à partir des fichiers ci-dessus par R/06_site.R.
tryCatch(source("R/06_site.R", encoding = "UTF-8"),
         error = function(e) message("Site non reconstruit : ", conditionMessage(e)))

# --- 9.x Reproductibilité : versions de R et des packages ------------------
writeLines(capture.output(sessionInfo()), "data/sessionInfo.txt")
cat("Script terminé sans erreur.\n")
