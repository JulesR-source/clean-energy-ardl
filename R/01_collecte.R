# =============================================================================
# R/01_collecte.R : tableau de bord, étape 1 (partie 4.1)
# Télécharge les séries avec EXACTEMENT le code du rapport (R/fonctions.R) :
# mêmes séries, moyennes mensuelles, prix ajustés, mois en cours exclu.
# Si Yahoo ou FRED refuse la connexion, on garde la base précédente et on
# l'écrit dans data/maj_statut.txt (affiché sur le tableau de bord).
# Responsable : Jules
# =============================================================================
suppressPackageStartupMessages({library(quantmod); library(zoo)})
source("R/fonctions.R", encoding = "UTF-8")

statut <- "à jour"
series <- tryCatch(collecter_series(from = "2008-06-01"),
                   error = function(e) { message(conditionMessage(e)); NULL })
if (is.null(series)) {
  statut <- "données non mises à jour ce mois-ci (échec du téléchargement)"
  if (file.exists("data/base_nouvelle.csv")) file.remove("data/base_nouvelle.csv")
} else {
  b <- construire_base(series, debut = "2008-07")
  write.csv(data.frame(mois = format(index(b), "%Y-%m"), coredata(b)),
            "data/base_nouvelle.csv", row.names = FALSE)
}
writeLines(c(statut, format(Sys.time(), "%Y-%m-%d %H:%M %Z")), "data/maj_statut.txt")
cat("Collecte :", statut, "\n")
