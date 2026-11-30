# =============================================================================
# R/04_controles.R : tableau de bord, étape 4 (# adaptées au modèle en différences)
# Chaque mois, sur les modèles réestimés en étape 3 :
#  1. la relation de long terme : le test aux bornes conclut-il toujours à
#     son absence ? Si une relation apparaît, le choix du modèle en
#     différences est à réexaminer (il faudrait revenir au modèle à
#     correction d'erreur) ;
#  2. les résidus du modèle en différences : autocorrélation, normalité et
#     homoscédasticité (ces deux-là hors mois Covid, dont les résidus sont nuls) ;
#  3. la stabilité : les effets à 12 mois réestimés restent-ils dans la bande
#     à 95 % du rapport ?
# Puis statut global : fiable / à surveiller / à réexaminer.
# Responsable : Jules
# =============================================================================
suppressPackageStartupMessages({library(ARDL); library(lmtest); library(tseries);
                                library(jsonlite)})
source("R/fonctions.R", encoding = "UTF-8")

cf <- fromJSON("data/coefficients_rapport.json")
mm <- readRDS("data/modele_mois.rds")
# On réestime à partir des données enregistrées : un objet ardl relu depuis
# un .rds a perdu le lien avec ses données, dont bounds_f_test a besoin.
m_n <- ardl(mm$f_n, data = mm$d_n, order = cf$niveau$ordre)
m_d <- ardl(mm$f_d, data = mm$dd, order = cf$differences$ordre)
m_l <- ardl_vers_lm(m_d)
fr  <- function(x, d = 3) formatC(x, format = "f", digits = d, decimal.mark = ",")

# 1. Relation de long terme (modèle en niveau, même cas que le rapport)
bt <- bounds_f_test(m_n, case = cf$niveau$cas, alpha = 0.05)$tab
F_ <- bt[1, "statistic"]; I0 <- bt[1, "Lower-bound I(0)"]; I1 <- bt[1, "Upper-bound I(1)"]
lt <- if (F_ > I1) "présente" else if (F_ < I0) "absente" else "indécise"

# 2. Résidus du modèle en différences
p_bg <- bgtest(m_l, order = 12)$p.value
p_jb <- jarque.bera.test(residus_hors_covid(m_d))$p.value
p_bp <- bptest(modele_hors_covid(m_d))$p.value      # hors mois Covid, comme le rapport

# 3. Stabilité des effets à 12 mois (étape 3) par rapport au rapport
h    <- read.csv("data/coefficients_historique.csv", stringsAsFactors = FALSE)
der  <- h[h$dernier_mois == format(tail(mm$mois_d, 1), "%Y-%m"), ]
fac  <- cf$differences$facteurs
dans <- vapply(fac, function(v) {
  e <- der[[paste0("effet12_", v)]]; bd <- cf$differences$bande_12_mois[[v]]
  e >= bd$bas && e <= bd$haut }, logical(1))

ok <- function(p) if (p > 0.05) "OK" else "alerte"
ctrl <- data.frame(
  controle = c("Relation de long terme (test aux bornes, modèle en niveau)",
               "Autocorrélation (Breusch-Godfrey, 12 retards)",
               "Normalité hors mois Covid (Jarque-Bera)",
               "Homoscédasticité hors mois Covid (Breusch-Pagan)",
               "Stabilité : effets à 12 mois dans la bande à 95 % du rapport"),
  valeur = c(sprintf("F = %s (bornes %s et %s)", fr(F_, 2), fr(I0, 2), fr(I1, 2)),
             paste("p =", fr(p_bg)), paste("p =", fr(p_jb)), paste("p =", fr(p_bp)),
             sprintf("%d facteur(s) sur %d", sum(dans), length(dans))),
  statut = c(lt, ok(p_bg), ok(p_jb), ok(p_bp), if (all(dans)) "OK" else "alerte"),
  stringsAsFactors = FALSE)

statut_global <- if (lt == "présente") "à réexaminer" else
  if (lt == "indécise" || any(ctrl$statut[-1] != "OK")) "à surveiller" else "fiable"

write.csv(ctrl, "data/controles_dernier.csv", row.names = FALSE)
lig <- data.frame(date_calcul = format(Sys.Date()),
                  dernier_mois = format(tail(mm$mois_d, 1), "%Y-%m"),
                  F = F_, long_terme = lt, p_bg = p_bg, p_jb = p_jb, p_bp = p_bp,
                  effets_dans_bande = sum(dans), statut = statut_global)
if (file.exists("data/controles.csv")) {
  h2 <- read.csv("data/controles.csv", stringsAsFactors = FALSE)
  if (identical(names(h2), names(lig)))                     # sinon : ancien format
    lig <- rbind(h2[h2$dernier_mois != lig$dernier_mois, ], lig)
}
write.csv(lig, "data/controles.csv", row.names = FALSE)
cat("Contrôles : relation de long terme", lt, "; statut", statut_global, "\n")
