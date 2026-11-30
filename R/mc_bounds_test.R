# =============================================================================
# ÉTUDE MONTE-CARLO DU TEST AUX BORNES              (Farès)
# =============================================================================
# Question : notre statistique F = 2,39 (sous la borne I(0) de 3,22) veut-elle
# dire « pas de relation de long terme », ou seulement que le test manque de
# puissance avec nos 216 mois ?
# Méthode (protocole du cours en cinq pas) : on fabrique des
# historiques artificiels d'ICLN
#   - sous H0 : même dynamique de court terme que le rapport, mêmes facteurs
#     observés, mêmes 16 indicatrices Covid, mais AUCUNE relation de long terme ;
#   - sous H1 : la même chose plus une force de rappel de vitesse phi connue ;
# puis on refait sur chaque historique EXACTEMENT le test du rapport
# (même formule, même ordre ARDL(4,1,4,2), cas 3) et on regarde la loi de F.
#
# Lancement, depuis le dossier du projet (celui du fichier .Rproj) :
#   source("R/mc_bounds_test.R", encoding = "UTF-8")
# Commencer avec ESSAI <- TRUE (quelques minutes), puis ESSAI <- FALSE.
# Résultats : mc/resultats_mc.rds (lu par la section 9 de script_rapport.R),
# mc/*.csv et trois figures dans rapport/figures/.
# =============================================================================

ESSAI <- FALSE       # TRUE : petit essai (N0 = 200, N1 = 100) ; FALSE : étude complète
N0    <- 5000        # réplications sous H0 (2 000 = version minimale)
N1    <- 1000        # réplications par point de la grille de puissance
N_SEL <- 40          # réplications de la variante « retards choisis à chaque fois » (lente)
N_NORM <- 500        # réplications de la variante « erreurs normales »
# Les tirages déjà faits sont relus dans mc/ (supprimer mc/F_*.rds pour les refaire).
if (ESSAI) { N0 <- 200; N1 <- 100; N_SEL <- 10; N_NORM <- 100 }

# --- 1. Recharger le modèle du rapport et vérifier F ---------
source("R/script_rapport.R", encoding = "UTF-8")  # recrée df_est, f, ordre, m, b_f…
library(future.apply)                              # boucles parallèles reproductibles

d   <- as.data.frame(df_est)      # mêmes mois que le rapport, logs et 16 indicatrices
Tn  <- nrow(d)                    # nombre de mois (220 ; 216 utilisés après 4 retards)
fac <- c("lwti", "r10", "lnasdaq")
X_obs <- as.matrix(d[, fac])      # facteurs observés : identiques dans chaque rejeu
D     <- as.matrix(d[, cov_est])  # les 16 indicatrices Covid du modèle
p <- ordre[1]                     # retards de lclean (4)
q <- setNames(ordre[-1], fac)     # retards des facteurs (1, 4, 2)

m_ref <- ardl(f, data = d, order = ordre)           # le modèle du rapport, réestimé
b_obs <- lire_bornes(bounds_f_test(m_ref, case = CAS, alpha = 0.05))
F_obs <- b_obs[["stat"]]; I0 <- b_obs[["I0"]]; I1 <- b_obs[["I1"]]
cat("F observé :", round(F_obs, 3), "; bornes à 5 % :", round(I0, 3), "et", round(I1, 3), "\n")
# Contrôle obligatoire : on simule bien le modèle du rapport.
stopifnot(abs(F_obs - b_f[["stat"]]) < 1e-8, abs(I1 - b_f[["I1"]]) < 1e-8)
# Bornes du package à 10 %, 5 % et 1 % (tableau B de l'annexe A12).
bornes_pss <- sapply(c(`10 %` = 0.10, `5 %` = 0.05, `1 %` = 0.01), function(a)
  lire_bornes(bounds_f_test(m_ref, case = CAS, alpha = a))[c("I0", "I1")])
print(bornes_pss)

# --- 2. Calibrer le mécanisme sous H0 ----
# Sous H0, le modèle à correction d'erreur du rapport perd ses termes de
# niveau : il ne reste que le court terme,
#   Δy(t) = a + Σ γi Δy(t−i) + Σ δj,l Δxj(t−l) + Σ κk Dk(t) + e(t),
# avec i = 1…p−1 et l = 0…qj−1 : exactement les termes de court terme de
# l'ARDL(4,1,4,2). On l'estime par MCO sur nos données (bootstrap « sous H0 »
# du chapitre 5 : on impose l'hypothèse nulle, puis on rejoue).
retard <- function(v, k) if (k == 0) v else c(rep(NA, k), v[seq_len(length(v) - k)])
y_obs <- d$lclean
dy_obs <- c(NA, diff(y_obs))                         # variation mensuelle du log d'ICLN
dX <- rbind(NA, diff(X_obs)); colnames(dX) <- fac    # variations des facteurs
cal <- data.frame(dy = dy_obs)
for (i in seq_len(p - 1)) cal[[paste0("dy_", i)]] <- retard(dy_obs, i)
for (v in fac) for (l in seq_len(q[[v]]) - 1) cal[[paste0("d", v, "_", l)]] <- retard(dX[, v], l)
cal <- cbind(cal, D)
m0 <- lm(dy ~ ., data = cal, na.action = na.exclude)   # modèle contraint par H0
b  <- coef(m0)                                         # a, γ, δ, κ
stopifnot(!anyNA(b))
print(summary(m0))
e0 <- residuals(m0)                                    # alignés sur les mois (NA au début)
hors_covid <- rowSums(D) == 0
pool <- e0[!is.na(e0) & hors_covid]                    # réservoir de chocs, hors 16 mois Covid
pool <- pool - mean(pool)                              # centré
# Pourquoi exclure les mois Covid : chaque indicatrice absorbe son mois, dont
# le résidu vaut 0 par construction. Les garder ajouterait 16 faux chocs nuls.

# Partie du court terme qui ne dépend pas de l'indice simulé (constante,
# variations des facteurs, indicatrices) : calculée une fois pour toutes.
exo <- rep(b[["(Intercept)"]], Tn)
for (v in fac) for (l in seq_len(q[[v]]) - 1)
  exo <- exo + b[[paste0("d", v, "_", l)]] * retard(dX[, v], l)
exo <- exo + as.numeric(D %*% b[colnames(D)])
gam <- b[paste0("dy_", seq_len(p - 1))]                 # γ1 … γ(p−1)

# Sous H1 : la relation de long terme simulée est celle que le rapport a
# estimée (θ descriptifs, annexe A4) ; seule sa vitesse phi varie.
th <- theta_lt(m)                                      # θ0, θ1 (lwti), θ2 (r10), θ3 (lnasdaq)
lt <- th[["(Intercept)"]] + as.numeric(X_obs %*% th[fac])   # θ0 + θ'x, mois par mois

# --- 3. Le simulateur d'un historique ------------------------
# phi = 0 : pas de relation de long terme (H0) ; phi < 0 : rappel vers θ0 + θ'x.
# e : chocs imposés (pour le contrôle ci-dessous) ; sinon tirés dans le réservoir.
simuler_y <- function(phi, erreurs = "bootstrap", e = NULL) {
  if (is.null(e)) e <- if (erreurs == "bootstrap") sample(pool, Tn, replace = TRUE)
                       else rnorm(Tn, 0, sd(pool))
  y <- numeric(Tn); y[1:p] <- y_obs[1:p]        # même départ que l'histoire réelle
  dy <- c(NA, diff(y[1:p]), rep(NA, Tn - p))
  for (t in (p + 1):Tn) {
    dy[t] <- exo[t] + sum(gam * dy[t - seq_len(p - 1)]) +
             phi * (y[t - 1] - lt[t - 1]) + e[t]        # écart à l'équilibre × phi
    y[t] <- y[t - 1] + dy[t]
  }
  y
}
# Contrôle de cohérence : avec phi = 0 et les VRAIS résidus, le simulateur
# doit redonner exactement l'histoire réelle d'ICLN.
stopifnot(max(abs(simuler_y(0, e = ifelse(is.na(e0), 0, e0)) - y_obs)) < 1e-10)

# --- 4. Une réplication : simuler, réestimer, tester --------
une_rep <- function(phi, erreurs = "bootstrap", selection = FALSE) {
  sim <- d                                           # mêmes dates, mêmes indicatrices
  sim$lclean <- simuler_y(phi, erreurs)              # indice artificiel
  ms <- if (selection) {
    auto_ardl(f, data = sim, max_order = MAX_ORDER, selection = "AIC")$best_model
  } else ardl(f, data = sim, order = ordre)          # même modèle que le rapport
  unname(bounds_f_test(ms, case = CAS, alpha = 0.05, pvalue = FALSE)$statistic)
}

# --- 5. Contrôles avant les grandes simulations ------------
set.seed(1)
duree_1 <- system.time(print(une_rep(phi = 0)))[["elapsed"]]
cat("Durée d'une réplication :", round(duree_1, 3), "s ; estimation pour N0 + 5 × N1 sur un cœur :",
    round(duree_1 * (N0 + 5 * N1) / 60, 1), "min\n")
y0  <- simuler_y(phi = 0)                            # un historique sous H0
y12 <- simuler_y(phi = 0.5^(1 / 12) - 1)             # un historique, demi-vie 12 mois
print(c(reel = sd(diff(y_obs)[hors_covid[-1]]), H0 = sd(diff(y0)[hors_covid[-1]])))  # comparables (±20 %)
F_test <- sapply(1:50, function(i) une_rep(0))       # essai rapide
print(summary(F_test))                               # F positifs, surtout entre 0 et 6
hist_sim <- rbind(
  data.frame(mois = as.Date(mois_est), serie = "Réel", cours = exp(y_obs)),
  data.frame(mois = as.Date(mois_est), serie = "Simulé sous H0", cours = exp(y0)),
  data.frame(mois = as.Date(mois_est), serie = "Simulé, demi-vie 12 mois", cours = exp(y12)))
fig_hist <- ggplot(hist_sim, aes(mois, cours, colour = serie, linewidth = serie)) +
  geom_line() +
  scale_colour_manual(NULL, values = c("Réel" = COULEURS[["observe"]],
    "Simulé sous H0" = COULEURS[["ajuste"]], "Simulé, demi-vie 12 mois" = COULEURS[["equilibre"]])) +
  scale_linewidth_manual(NULL, values = c(0.7, 0.4, 0.4)) +
  labs(title = "Un rejeu de l'histoire d'ICLN", x = NULL, y = "Dollars par part",
       caption = "Simulation des auteurs, graine 1 ; mois Covid neutralisés comme dans l'estimation.") +
  theme_projet
sauver_figure(fig_hist, "fig_mc_historiques", hauteur = 8)

# --- 6. Sous H0 : niveau réel, valeurs critiques, p-value ----
plan(multisession, workers = max(1, parallel::detectCores() - 1))  # en parallèle
t0 <- Sys.time()
set.seed(GRAINE)
F_H0 <- if (file.exists("mc/F_H0.rds") && length(readRDS("mc/F_H0.rds")) == N0) readRDS("mc/F_H0.rds") else {
  x <- future_sapply(1:N0, function(i) une_rep(phi = 0), future.seed = TRUE, future.packages = "ARDL")
  saveRDS(x, "mc/F_H0.rds"); x }
niveau <- c(rejet_I1     = mean(F_H0 > I1),            # rejet franc de H0 : le niveau réel
            au_dessus_I0 = mean(F_H0 > I0),
            indecis      = mean(F_H0 > I0 & F_H0 <= I1),
            sous_I0      = mean(F_H0 <= I0))
marge <- 1.96 * sqrt(niveau * (1 - niveau) / N0)        # marge Monte-Carlo à 95 %
print(round(100 * rbind(niveau, marge), 2))            # en %
cv_sim <- quantile(F_H0, c(0.90, 0.95, 0.99))           # valeurs critiques calibrées
p_emp  <- (1 + sum(F_H0 >= F_obs)) / (N0 + 1)           # p-value empirique de notre F
print(cv_sim); cat("p-value empirique :", round(p_emp, 3), "\n")
# Bornes « exactes » du package pour notre taille d'échantillon (30 s ou plus).
exact <- tryCatch(lire_bornes(bounds_f_test(m_ref, case = CAS, alpha = 0.05, exact = TRUE)),
                  error = function(e) c(stat = NA, I0 = NA, I1 = NA))
print(exact)

# --- 7. Sous H1 : la puissance sur une grille fixée à l'avance
# Jamais au phi estimé (puissance « post-hoc », refusée au chapitre 6).
demi_vies <- c(48, 24, 12, 6, 3)
phis <- 0.5^(1 / demi_vies) - 1                         # −0,014 ; −0,028 ; −0,056 ; −0,109 ; −0,206
F_H1 <- if (file.exists("mc/F_H1.rds") && length(readRDS("mc/F_H1.rds")) == length(phis)) readRDS("mc/F_H1.rds") else {
  x <- lapply(phis, function(ph) future_sapply(1:N1, function(i) une_rep(phi = ph),
                                               future.seed = TRUE, future.packages = "ARDL"))
  saveRDS(x, "mc/F_H1.rds"); x }
puissance <- data.frame(
  demi_vie       = c("aucune (H0)", demi_vies),
  phi            = round(c(0, phis), 3),
  puiss_borne_I1 = c(mean(F_H0 > I1), sapply(F_H1, function(F) mean(F > I1))),
  puiss_ajustee  = c(mean(F_H0 > cv_sim[["95%"]]),
                     sapply(F_H1, function(F) mean(F > cv_sim[["95%"]]))))
print(puissance)
write.csv(puissance, "mc/puissance.csv", row.names = FALSE)
stopifnot(all(diff(puissance$puiss_ajustee[-1]) >= -0.05))  # la puissance croît (à l'erreur MC près)

# --- 8. Robustesse de l'étude ----
plan(sequential); set.seed(GRAINE + 1)
F_norm <- sapply(1:N_NORM, function(i) une_rep(0, erreurs = "normal"))
F_sel  <- sapply(1:N_SEL, function(i) une_rep(0, selection = TRUE))
rob <- data.frame(
  variante = c("Base : résidus rééchantillonnés, ordre du rapport",
               "Erreurs normales", "Retards choisis par l'AIC à chaque rejeu"),
  N = c(N0, length(F_norm), N_SEL),
  niveau_reel = c(mean(F_H0 > I1), mean(F_norm > I1), mean(F_sel > I1)),
  cv_sim_5 = c(quantile(F_H0, 0.95), quantile(F_norm, 0.95), quantile(F_sel, 0.95)))
print(rob)
write.csv(rob, "mc/robustesse_mc.csv", row.names = FALSE)
duree_min <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
plan(sequential)

# --- 9. Figures, au format du rapport -------------------------
fig_loi <- ggplot(data.frame(F = F_H0), aes(F)) +
  geom_histogram(aes(y = after_stat(density)), bins = 60, fill = "grey80", colour = "white") +
  geom_vline(xintercept = c(I0, I1), linetype = "dashed") +
  geom_vline(xintercept = cv_sim[["95%"]], colour = COULEURS[["equilibre"]], linewidth = 0.8) +
  geom_vline(xintercept = F_obs, colour = COULEURS[["nasdaq"]], linewidth = 1.1) +
  labs(title = "Loi de F sous H0, simulée sur nos données",
       subtitle = "Pointillés : bornes I(0) et I(1) à 5 % ; rouge : valeur critique simulée ; vert : F observé",
       x = "Statistique F", y = "Densité",
       caption = paste0("Simulation des auteurs, N = ", N0, " réplications, graine ", GRAINE, ".")) +
  theme_projet
sauver_figure(fig_loi, "fig_mc_loi_F", hauteur = 8)
etiq <- c("aucune\n(H0)", paste0(demi_vies, " mois\n(", formatC(-phis, format = "f", digits = 3), ")"))
pu <- rbind(data.frame(x = factor(etiq, etiq), p = puissance$puiss_ajustee, type = "Ajustée (valeur critique simulée)"),
            data.frame(x = factor(etiq, etiq), p = puissance$puiss_borne_I1, type = "Avec la borne I(1)"))
fig_pu <- ggplot(pu, aes(x, p, linetype = type, group = type)) +
  geom_hline(yintercept = 0.05, colour = "grey50", linetype = "dotted") +
  geom_line() + geom_point() +
  scale_y_continuous(limits = c(0, 1), labels = function(v) paste0(100 * v, " %")) +
  labs(title = "Puissance du test aux bornes sur notre échantillon",
       x = "Demi-vie de l'écart à l'équilibre (|phi|)", y = "Probabilité de rejeter H0", linetype = NULL,
       caption = paste0("Simulation des auteurs, N = ", N1, " réplications par point, graine ", GRAINE, ".")) +
  theme_projet
sauver_figure(fig_pu, "fig_mc_puissance", hauteur = 8)

# --- 10. Sauvegarde -------------------------------------------
# Les trois premiers noms sont ceux que lit la section 9 de script_rapport.R
# (site_data/tests.json) : ne pas les changer.
resultats <- list(cv_sim_5 = unname(cv_sim[["95%"]]), niveau_reel = unname(niveau[["rejet_I1"]]),
                  p_emp = p_emp,
                  F_obs = F_obs, bornes_5 = c(I0 = I0, I1 = I1), bornes_pss = bornes_pss,
                  niveau = niveau, marge = marge, n_pool = length(pool),
                  cv_sim = cv_sim, exact = exact, puissance = puissance, robustesse = rob,
                  phi_estime = phi, demi_vie_estimee = demi_vie,
                  sd_reel = sd(diff(y_obs)[hors_covid[-1]]), sd_pool = sd(pool),
                  N0 = N0, N1 = N1, N_SEL = N_SEL, graine = GRAINE, ordre = ordre,
                  essai = ESSAI, duree_min = duree_min, date = Sys.Date())
saveRDS(resultats, "mc/resultats_mc.rds")
writeLines(capture.output(sessionInfo()), "mc/sessionInfo.txt")
cat("Étude Monte-Carlo terminée en", round(duree_min, 1), "minutes.\n")
