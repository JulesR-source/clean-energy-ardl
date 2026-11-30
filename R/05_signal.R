# =============================================================================
# R/05_signal.R : tableau de bord, étape 5 (adaptées)
# Le rapport ne trouve pas de relation de long terme : il n'y a donc ni
# « équilibre », ni signal de sur- ou sous-évaluation. Le tableau de bord suit
# à la place, chaque mois, ce que le modèle en différences explique de la
# variation d'ICLN, avec les coefficients FIGÉS du rapport :
#   variation expliquée = constante + passé d'ICLN + pétrole + taux + Nasdaq
#   surprise = variation observée - variation expliquée ; z = surprise / σ
# (decomposer_diff(), R/fonctions.R ; σ = écart-type des résidus du rapport).
# Les mois Covid sont neutralisés : pas de lecture. Le fichier garde son nom
# (05_signal.R) pour ne pas changer .github/workflows/mensuel.yml.
# Ce n'est PAS un conseil en investissement.
# Responsable : Jules
# =============================================================================
suppressPackageStartupMessages({library(zoo); library(jsonlite)})
source("R/fonctions.R", encoding = "UTF-8")

cf  <- fromJSON("data/coefficients_rapport.json")
b_d <- unlist(cf$differences$coefficients)               # coefficients figés
don <- preparer_donnees(lire_base_csv("data/base.csv")); b <- don$dfull
d   <- data.frame(dlclean = c(NA, diff(b$lclean)), dlwti = c(NA, diff(b$lwti)),
                  dr10 = c(NA, diff(b$r10)), dlnasdaq = c(NA, diff(b$lnasdaq)))
dec <- decomposer_diff(b_d, d, fac = cf$differences$facteurs)
covid <- rowSums(b[, cf$noms_covid, drop = FALSE]) > 0
dec[covid | is.na(dec$expliquee), ] <- NA               # Covid, ou retards manquants
pct <- function(x) 100 * (exp(x / 100) - 1)              # points de log x 100 -> %

suivi <- data.frame(
  mois = format(b$mois, "%Y-%m"), cours = b$clean,
  variation_observee_pct  = pct(100 * d$dlclean),
  variation_expliquee_pct = pct(dec$expliquee),
  ajuste_dollars = c(NA, utils::head(b$clean, -1)) * exp(dec$expliquee / 100),
  contribution_petrole = dec$dlwti, contribution_taux = dec$dr10,
  contribution_nasdaq = dec$dlnasdaq, contribution_passe_icln = dec$passe_icln,
  constante = dec$constante, surprise = dec$surprise,
  z = dec$surprise / (100 * cf$differences$sigma),
  covid = as.numeric(covid))
write.csv(suivi, "data/suivi.csv", row.names = FALSE)

# Contrôle de cohérence (partie 9) : avec les coefficients figés,
# le dernier mois du rapport doit redonner la valeur ajustée du rapport.
k <- match(cf$controle$mois, suivi$mois)
if (!is.na(k) && abs(suivi$ajuste_dollars[k] / cf$controle$ajuste_dollars - 1) > 1e-6)
  warning("Le tableau de bord ne redonne pas la valeur ajustée du rapport pour ",
          cf$controle$mois, " (données révisées ?)")

# Décomposition : le dernier mois, puis la somme des 12 derniers mois. La somme
# des six parts redonne la variation observée (en points de log x 100).
lus <- which(!is.na(dec$expliquee))
parts <- c("dlwti", "dr10", "dlnasdaq", "passe_icln", "constante", "surprise")
noms  <- c("Pétrole", "Taux à 10 ans", "Nasdaq", "Passé d'ICLN", "Constante", "Surprise")
un  <- tail(lus, 1); douze <- tail(lus, 12)
decomp <- data.frame(
  periode = rep(c("Dernier mois", "12 derniers mois"), each = length(parts)),
  facteur = rep(noms, 2),
  contribution = c(unlist(dec[un, parts]), colSums(dec[douze, parts])),
  du = rep(c(suivi$mois[un], suivi$mois[douze[1]]), each = length(parts)),
  au = suivi$mois[un], row.names = NULL)
write.csv(decomp, "data/decomposition.csv", row.names = FALSE)
cat(sprintf("Suivi %s : variation %+.1f %%, dont %+.1f %% expliqués par le modèle (z = %+.2f)\n",
            suivi$mois[un], suivi$variation_observee_pct[un],
            suivi$variation_expliquee_pct[un], suivi$z[un]))
