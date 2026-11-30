# =============================================================================
# CAUSALITÉ AU SENS DE GRANGER                      (Farès)
# =============================================================================
# Question : les variations passées du pétrole, du taux ou du Nasdaq aident-
# elles à prévoir celles d'ICLN (et l'inverse) ? C'est de la PRÉVISIBILITÉ,
# pas de la causalité au sens économique.
# Précautions :
#  - séries I(1) sans relation de long terme (test aux bornes) : on travaille
#    sur un VAR en DIFFÉRENCES (variations mensuelles), ce qui rend le test
#    F valide (sinon, il faudrait Toda-Yamamoto) ;
#  - mêmes 16 indicatrices Covid que le rapport, comme variables exogènes ;
#  - p-values par bootstrap sous H0 (chapitre 5 du cours), en plus du F.
# Lancement : source("R/granger.R", encoding = "UTF-8")
# Résultat : data/granger.rds, lu par l'annexe A14 du rapport.
# =============================================================================

source("R/script_rapport.R", encoding = "UTF-8")   # recrée dd, cov_d, GRAINE…

vars_g <- c("dlclean", "dlwti", "dr10", "dlnasdaq")  # variations mensuelles
P_MAX  <- 6                                          # même retard maximal que le rapport
B_BOOT <- 999                                        # tirages du bootstrap

# Tableau des retards : colonne « v_l » = variation de v il y a l mois.
retard <- function(v, k) c(rep(NA, k), v[seq_len(length(v) - k)])
Z <- dd[, c(vars_g, cov_d)]
for (v in vars_g) for (l in 1:P_MAX) Z[[paste0(v, "_", l)]] <- retard(dd[[v]], l)
Z <- Z[-(1:P_MAX), ]                                 # même échantillon pour tous les p

# --- 1. Nombre de retards p du VAR : AIC multivarié (comme vars::VARselect) --
aic_var <- function(p) {
  E <- sapply(vars_g, function(y) {
    rhs <- c(paste0(rep(vars_g, each = p), "_", rep(1:p, length(vars_g))), cov_d)
    residuals(lm(reformulate(rhs, y), data = Z))
  })
  n <- nrow(E); k <- 1 + length(vars_g) * p + length(cov_d)
  log(det(crossprod(E) / n)) + 2 * k * length(vars_g) / n
}
aic <- sapply(1:P_MAX, aic_var)
p_g <- which.min(aic)
cat("Retards du VAR (AIC) :", p_g, "\n")

# --- 2. Tests F de Granger et bootstrap sous H0 ------------------------------
# Pour la paire « x => y » : équation de y dans le VAR(p) ; H0 : les p
# retards de x sont tous nuls. Bootstrap « à régresseurs fixes » : on
# fabrique y* = valeur ajustée du modèle SOUS H0 + résidus de ce modèle,
# multipliés par ±1 au hasard (bootstrap sauvage, robuste à
# l'hétéroscédasticité), puis on recalcule F. Mois Covid : résidus nuls,
# donc neutralisés comme dans le rapport.
granger_test <- function(x, y, p = p_g, B = B_BOOT) {
  lags <- function(vs) paste0(rep(vs, each = p), "_", rep(1:p, length(vs)))
  rhs_c <- c(lags(setdiff(vars_g, x)), cov_d)        # modèle contraint (sans x)
  rhs_l <- c(rhs_c, lags(x))                         # modèle libre
  m_c <- lm(reformulate(rhs_c, y), data = Z)
  m_l <- lm(reformulate(rhs_l, y), data = Z)
  F_obs <- anova(m_c, m_l)$F[2]
  p_F   <- anova(m_c, m_l)$`Pr(>F)`[2]
  ajuste <- fitted(m_c); e <- residuals(m_c)
  Zb <- Z
  F_b <- replicate(B, {
    Zb[[y]] <- ajuste + e * sample(c(-1, 1), length(e), replace = TRUE)
    anova(lm(reformulate(rhs_c, y), data = Zb), lm(reformulate(rhs_l, y), data = Zb))$F[2]
  })
  data.frame(sens = paste(x, "=>", y), retards = p, F = F_obs, p_F = p_F,
             p_bootstrap = (1 + sum(F_b >= F_obs)) / (B + 1))
}
set.seed(GRAINE)
paires <- rbind(c("dlwti", "dlclean"), c("dr10", "dlclean"), c("dlnasdaq", "dlclean"),
                c("dlclean", "dlwti"), c("dlclean", "dr10"), c("dlclean", "dlnasdaq"))
tab_granger <- do.call(rbind, lapply(seq_len(nrow(paires)),
                                     function(i) granger_test(paires[i, 1], paires[i, 2])))
print(tab_granger, digits = 3)
# Lecture : p < 0,05 => les variations passées de x améliorent la prévision
# de y (x « cause y au sens de Granger ») ; on écrit « aide à prévoir ».

granger <- list(p = p_g, aic = aic, tab = tab_granger, B = B_BOOT, date = Sys.Date())
saveRDS(granger, "data/granger.rds")
cat("Granger : résultats dans data/granger.rds\n")
