# =============================================================================
# ASYMÉTRIE DES CHOCS : NARDL ET MODÈLE EN DIFFÉRENCES   (Farès)
# =============================================================================
# Question : une hausse et une baisse du pétrole (ou du taux) ont-elles des
# effets de même taille ? Deux étapes :
#  (1) NARDL en niveau (Shin, Yu et Greenwood-Nimmo, 2014), : le log du pétrole est coupé en deux sommes cumulées, celle des
#      hausses et celle des baisses, puis on refait le test aux bornes (k = 4).
#      Sans relation de long terme, on ne lit PAS d'asymétrie de long terme
#      (même règle que dans le rapport).
#  (2) Asymétrie de COURT TERME dans le modèle en différences, le modèle
#      interprété du rapport : la variation du pétrole (puis, en option, du
#      taux) est coupée en partie positive et partie négative, et un test de
#      Wald vérifie si leurs effets sont égaux.
# Lancement, depuis le dossier du projet :
#   source("R/nardl_asymetrie.R", encoding = "UTF-8")
# Résultat : data/asymetrie.rds, lu par l'annexe A13 du rapport.
# =============================================================================

source("R/script_rapport.R", encoding = "UTF-8")   # recrée df_est, dd, m_d, ordre_d…

# --- 1. NARDL en niveau ---------------------------------------
dn <- as.data.frame(df_est)                     # mêmes mois et indicatrices que le rapport
dw <- c(0, diff(dn$lwti))                       # variation mensuelle du log du pétrole
dn$lwti_pos <- cumsum(pmax(dw, 0))              # somme cumulée des hausses
dn$lwti_neg <- cumsum(pmin(dw, 0))              # somme cumulée des baisses
f_n   <- formule_ardl("lclean", c("lwti_pos", "lwti_neg", "r10", "lnasdaq"), cov_est)
sel_n <- auto_ardl(f_n, data = dn, max_order = MAX_ORDER, selection = "AIC")
m_n   <- sel_n$best_model
ordre_n <- sel_n$best_order
b_n <- lire_bornes(bounds_f_test(m_n, case = CAS, alpha = 0.05))  # k = 4 : bornes plus hautes
verdict_n <- verdict_bornes(b_n, "F")
cat("NARDL : ARDL(", paste(ordre_n, collapse = ", "), ") ; F =", round(b_n[["stat"]], 2),
    "; bornes à 5 % :", round(b_n[["I0"]], 2), "et", round(b_n[["I1"]], 2), "; relation :", verdict_n, "\n")
# Les deux sommes cumulées évoluent ensemble : VIF élevé attendu,
# d'où un NARDL en annexe seulement.
vif_n <- check_collinearity(lm(lclean ~ lwti_pos + lwti_neg + r10 + lnasdaq, data = dn))
print(vif_n)
# Asymétrie de long terme, seulement s'il y a une relation de long terme :
# θ+ = θ− revient à « somme des coefficients des hausses = somme de ceux des
# baisses » dans l'ARDL (même dénominateur 1 − Σγ).
p_lt <- NA_real_
if (verdict_n == "oui") {
  ml_n <- ardl_vers_lm(m_n)
  nm <- names(coef(ml_n))
  R <- setNames(rep(0, length(nm)), nm)
  R[grepl("lwti_pos", nm)] <- 1; R[grepl("lwti_neg", nm)] <- -1
  wald_lt <- car::linearHypothesis(ml_n, R, rhs = 0)
  print(wald_lt); p_lt <- wald_lt[2, "Pr(>F)"]
  print(multipliers(m_n, type = "lr"))
}

# --- 2. Asymétrie de court terme, modèle en différences ---------------------
# On garde exactement le modèle du rapport (ARDL(3,0,2,1) en différences, mêmes
# 16 indicatrices) et on coupe UN facteur en deux : hausses et baisses.
dd_a <- dd
dd_a$dlwti_pos <- pmax(dd$dlwti, 0); dd_a$dlwti_neg <- pmin(dd$dlwti, 0)
dd_a$dr10_pos  <- pmax(dd$dr10, 0);  dd_a$dr10_neg  <- pmin(dd$dr10, 0)
q_d <- setNames(as.integer(ordre_d), c("dlclean", fac_d))   # retards du modèle du rapport

test_asym <- function(v) {
  autres <- setdiff(fac_d, v)
  regs <- c(paste0(v, "_pos"), paste0(v, "_neg"), autres)
  f_a  <- formule_ardl("dlclean", regs, cov_d)
  m_a  <- ardl(f_a, data = dd_a, order = c(q_d[["dlclean"]], q_d[[v]], q_d[[v]], q_d[autres]))
  ml_a <- ardl_vers_lm(m_a)
  nm <- names(coef(ml_a))
  pos <- nm[grepl(paste0(v, "_pos"), nm)]; neg <- nm[grepl(paste0(v, "_neg"), nm)]
  # H0 : même coefficient pour les hausses et les baisses, à chaque retard
  R <- matrix(0, length(pos), length(nm), dimnames = list(NULL, nm))
  for (j in seq_along(pos)) { R[j, pos[j]] <- 1; R[j, neg[j]] <- -1 }
  w   <- car::linearHypothesis(ml_a, R, rhs = rep(0, length(pos)))
  w_r <- car::linearHypothesis(ml_a, R, rhs = rep(0, length(pos)),
                               vcov. = sandwich::vcovHC(ml_a, type = "HC1"))   # robuste
  co <- summary(ml_a)$coefficients
  data.frame(facteur = v, retards = length(pos),
             hausse_mois0 = co[pos[1], 1], baisse_mois0 = co[neg[1], 1],   # effet le mois du choc
             symetrique_mois0 = coef(m_d)[[v]],                            # modèle du rapport
             hausses_somme = sum(co[pos, 1]), baisses_somme = sum(co[neg, 1]), # somme des retards
             F = w[2, "F"], p = w[2, "Pr(>F)"], p_robuste = w_r[2, "Pr(>F)"],
             AIC_symetrique = AIC(ardl_vers_lm(m_d)), AIC_asymetrique = AIC(ml_a))
}
tab_asym <- rbind(test_asym("dlwti"), test_asym("dr10"))
print(tab_asym, digits = 3)
# Lecture : p < 0,05 => hausses et baisses n'ont pas le même effet ; sinon,
# on garde le modèle symétrique du rapport. Effet pour ±10 % de pétrole :
# 10 × coefficient (en points de log), à comparer entre hausses et baisses.

# --- 3. Sauvegarde pour l'annexe A13 -----------------------------------------
asymetrie <- list(
  nardl = list(ordre = ordre_n, F = b_n[["stat"]], I0 = b_n[["I0"]], I1 = b_n[["I1"]],
               verdict = verdict_n, vif = setNames(vif_n$VIF, vif_n$Term), p_long_terme = p_lt),
  court_terme = tab_asym, date = Sys.Date())
saveRDS(asymetrie, "data/asymetrie.rds")
cat("Asymétrie : résultats dans data/asymetrie.rds\n")
