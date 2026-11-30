# =============================================================================
# R/03_modele.R : tableau de bord, étape 3 (adaptée)
# Le rapport conclut à l'ABSENCE de relation de long terme : le modèle
# interprété est le modèle EN DIFFÉRENCES. Chaque mois, on réestime avec les
# données à jour, sans rien changer à la spécification du rapport (mêmes
# ordres, même cas, mêmes indicatrices Covid, lus dans
# data/coefficients_rapport.json) :
#  - le modèle en niveau, seulement pour refaire le test aux bornes : une
#    relation de long terme apparaît-elle avec les nouveaux mois ?
#  - le modèle en différences, pour suivre ses effets cumulés à 12 mois.
# Les coefficients FIGÉS du rapport restent la référence du tableau de bord
# (étape 5) ; la réestimation sert seulement de contrôle (étape 4).
# On ne relance PAS auto_ardl chaque mois (l'ordre changerait au hasard) :
# contrôle seulement en janvier, avril, juillet et octobre.
# Responsable : Jules
# =============================================================================
suppressPackageStartupMessages({library(ARDL); library(zoo); library(jsonlite)})
source("R/fonctions.R", encoding = "UTF-8")

cf    <- fromJSON("data/coefficients_rapport.json")
don   <- preparer_donnees(lire_base_csv("data/base.csv"))
b     <- don$dfull; mois <- don$mois
debut <- as.yearmon(cf$debut_estimation)

# --- Modèle en niveau : test aux bornes seulement --------------------------
fac_n <- c("lwti", "r10", "lnasdaq")
garde <- mois >= debut
d_n   <- b[garde, c("lclean", fac_n, cf$noms_covid)]
f_n   <- formule_ardl("lclean", fac_n, cf$noms_covid)

# --- Modèle en différences : le modèle interprété ----------------------------
fac_d  <- cf$differences$facteurs
dd     <- data.frame(dlclean = diff(b$lclean), dlwti = diff(b$lwti),
                     dr10 = diff(b$r10), dlnasdaq = diff(b$lnasdaq),
                     b[-1, cf$noms_covid])
mois_d <- mois[-1]; garde_d <- mois_d >= debut
dd     <- dd[garde_d, ]; mois_d <- mois_d[garde_d]; rownames(dd) <- NULL
f_d    <- formule_ardl("dlclean", fac_d, cf$noms_covid)
m_d    <- ardl(f_d, data = dd, order = cf$differences$ordre)
saveRDS(list(f_n = f_n, d_n = d_n, f_d = f_d, dd = dd, mois = mois[garde],
             mois_d = mois_d), "data/modele_mois.rds")

# --- Effets cumulés à 12 mois du modèle réestimé -----------------------------
# Même lecture que le rapport : effet sur le log d'ICLN d'une hausse durable
# de 1 unité du facteur (× 10 pour +10 % de pétrole ou de Nasdaq, × 100 pour
# +1 point de taux).
mu  <- multipliers(m_d, type = 12)
e12 <- sapply(fac_d, function(v) mu[[v]]$Interim[mu[[v]]$Period == 12])
ligne <- data.frame(
  date_calcul = format(Sys.Date()), dernier_mois = format(tail(mois_d, 1), "%Y-%m"),
  n_obs = nobs(m_d), effet12_dlwti = e12[["dlwti"]], effet12_dr10 = e12[["dr10"]],
  effet12_dlnasdaq = e12[["dlnasdaq"]], sigma = summary(m_d)$sigma)
hist_f <- "data/coefficients_historique.csv"
if (file.exists(hist_f)) {                                  # une ligne par mois de données
  h <- read.csv(hist_f, stringsAsFactors = FALSE)
  if (identical(names(h), names(ligne)))                    # sinon : ancien format, on repart
    ligne <- rbind(h[h$dernier_mois != ligne$dernier_mois, ], ligne)
}
write.csv(ligne, hist_f, row.names = FALSE)

# --- Contrôle trimestriel de l'ordre (affiché, jamais appliqué en silence) ---
if (as.integer(format(Sys.Date(), "%m")) %in% c(1, 4, 7, 10)) {
  best <- auto_ardl(f_d, data = dd, max_order = cf$max_order, selection = "AIC")$best_order
  msg <- if (identical(as.integer(best), as.integer(cf$differences$ordre))) "ordre inchangé" else
    paste0("ATTENTION : l'ordre optimal du modèle en différences est maintenant (",
           paste(best, collapse = ","), ") au lieu de (",
           paste(cf$differences$ordre, collapse = ","), ")")
  writeLines(c(format(Sys.Date()), msg), "data/controle_ordre.txt")
}
cat("Modèles réestimés sur", nobs(m_d), "mois (en différences)\n")
