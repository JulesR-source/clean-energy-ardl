# =============================================================================
# R/fonctions_econometrie.R
# Fonctions de Farès (économètre) : stationnarité, diagnostics, CUSUM,
# écarts-types robustes, bootstrap.
#
# Ce fichier complète R/fonctions.R (Jules) sans le modifier. Il est chargé
# par R/script_rapport.R juste après fonctions.R.
#
# Sommaire
#   1. Stationnarité (partie 4 du rapport)
#   2. Diagnostics des résidus, RESET, bornes (parties 5 et 6)
#   3. CUSUM et CUSUMSQ
#   4. Long terme : écarts-types robustes et duration équivalente
#   5. Balayage de la période d'estimation
#   6. Bootstrap des multiplicateurs (annexe)
# =============================================================================


# -----------------------------------------------------------------------------
# 1. STATIONNARITÉ
# -----------------------------------------------------------------------------

# tester_serie() : ADF, PP et KPSS sur une série, en niveau ou en différence
# première (package tseries, comme dans le cours), plus l'ADF de urca avec
# constante et retards choisis par l'AIC.
#  - ADF et PP : H0 = racine unitaire (on veut rejeter, p < 5 %).
#  - KPSS      : H0 = stationnarité (on veut NE PAS rejeter, p > 5 %).
#  - En niveau : spécification avec constante et tendance (ADF/PP tseries) et
#    KPSS autour d'une tendance. En différence : KPSS autour d'un niveau.
# Les p-values de tseries sont bornées (0,01 et 0,10 pour KPSS) : lire
# « p = 0,01 » comme « p ≤ 0,01 ».
tester_serie <- function(x, nom, transfo = c("niveau", "diff1")) {
  transfo <- match.arg(transfo)
  z <- as.numeric(x)
  if (transfo == "diff1") z <- diff(z)
  adf <- suppressWarnings(tseries::adf.test(z))
  pp  <- suppressWarnings(tseries::pp.test(z))
  kp  <- suppressWarnings(tseries::kpss.test(z,
           null = if (transfo == "niveau") "Trend" else "Level"))
  ur  <- urca::ur.df(z, type = "drift", lags = 12, selectlags = "AIC")
  data.frame(variable = nom, transformation = transfo,
             adf_p = adf$p.value, pp_p = pp$p.value, kpss_p = kp$p.value,
             adf_tau_const = ur@teststat[1, "tau2"],
             adf_cv5 = ur@cval["tau2", "5pct"],
             adf_retards = ur@lags, stringsAsFactors = FALSE)
}

# tableau_stationnarite() : applique tester_serie() à toutes les variables,
# en niveau et en différence première, puis classe chaque variable.
# Règle de classement (écrite dans le rapport) : une série est jugée
# stationnaire si ADF et PP rejettent (p < 5 %) ET si KPSS ne rejette pas
# (p > 5 %). I(0) : stationnaire en niveau ; I(1) : non stationnaire en
# niveau mais stationnaire en différence ; sinon « à examiner » (risque I(2)).
tableau_stationnarite <- function(dfull,
                                  vars = c("lclean", "lwti", "r10", "lnasdaq")) {
  detail <- do.call(rbind, lapply(vars, function(v)
    rbind(tester_serie(dfull[[v]], v, "niveau"),
          tester_serie(dfull[[v]], v, "diff1"))))
  stat <- function(l) l$adf_p < 0.05 & l$pp_p < 0.05 & l$kpss_p > 0.05
  synth <- do.call(rbind, lapply(vars, function(v) {
    n <- detail[detail$variable == v & detail$transformation == "niveau", ]
    d <- detail[detail$variable == v & detail$transformation == "diff1", ]
    # En niveau, les tests incluent une tendance : une série stationnaire en
    # niveau l'est AUTOUR D'UNE TENDANCE (elle monte régulièrement, sans
    # revenir vers une moyenne fixe). On l'écrit dans le classement.
    ordre <- if (stat(d)) { if (stat(n)) "I(0) autour d'une tendance" else "I(1)" } else "à examiner"
    data.frame(variable = v,
               adf_p_niveau = n$adf_p, pp_p_niveau = n$pp_p, kpss_p_niveau = n$kpss_p,
               adf_p_diff = d$adf_p,   pp_p_diff = d$pp_p,   kpss_p_diff = d$kpss_p,
               ordre = ordre, stringsAsFactors = FALSE)
  }))
  list(detail = detail, synthese = synth)
}

# graph_stationnarite() : la série (en log), sa moyenne mobile et sa variance
# mobile sur 12 mois. Une série stationnaire oscille autour d'une moyenne
# stable avec une variance stable ; ici, ni l'une ni l'autre ne le sont.
graph_stationnarite <- function(dfull, v = "lclean",
                                titre = "ICLN (log) : moyenne et variance mobiles sur 12 mois") {
  x   <- dfull[[v]]
  moy <- zoo::rollapplyr(x, 12, mean, fill = NA)
  vr  <- zoo::rollapplyr(x, 12, var,  fill = NA)
  dt  <- as.Date(dfull$mois)
  lv1 <- "Moyenne et série (log)"; lv2 <- "Variance mobile 12 mois"
  d <- rbind(
    data.frame(date = dt, valeur = x,   panneau = lv1, courbe = "Série"),
    data.frame(date = dt, valeur = moy, panneau = lv1, courbe = "Moyenne mobile"),
    data.frame(date = dt, valeur = vr,  panneau = lv2, courbe = "Variance mobile"))
  d$panneau <- factor(d$panneau, levels = c(lv1, lv2))
  g <- ggplot2::ggplot(d, ggplot2::aes(date, valeur, colour = courbe)) +
    ggplot2::geom_line(linewidth = 0.5, na.rm = TRUE) +
    ggplot2::facet_wrap(~ panneau, ncol = 1, scales = "free_y") +
    ggplot2::scale_colour_manual(name = NULL, values = c(
      "Série" = "grey55", "Moyenne mobile" = COULEURS[["equilibre"]],
      "Variance mobile" = COULEURS[["ajuste"]]))
  ajouter_reperes(g) +
    ggplot2::labs(title = titre, x = NULL, y = NULL,
                  caption = "Calculs propres. Zone grise : Covid.")
}


# -----------------------------------------------------------------------------
# 2. DIAGNOSTICS, RESET, BORNES
# -----------------------------------------------------------------------------

# lire_bornes() : extrait statistique, borne I(0) et borne I(1) à 5 % d'un
# objet bounds_f_test() ou bounds_t_test(), en cherchant les colonnes par leur
# nom (plus sûr que par leur position).
lire_bornes <- function(bt) {
  tab <- bt$tab
  c(stat = unname(tab[1, "statistic"]),
    I0 = unname(tab[1, grep("Lower", colnames(tab))[1]]),
    I1 = unname(tab[1, grep("Upper", colnames(tab))[1]]))
}

verdict_bornes <- function(b, sens = c("F", "t")) {
  sens <- match.arg(sens)
  # F : on rejette l'absence de cointégration si F > borne haute.
  # t : la statistique est négative ; on rejette si t < borne (négative) haute.
  if (sens == "F") {
    if (b[["stat"]] > b[["I1"]]) "oui" else if (b[["stat"]] < b[["I0"]]) "non" else "indécis"
  } else {
    if (b[["stat"]] < b[["I1"]]) "oui" else if (b[["stat"]] > b[["I0"]]) "non" else "indécis"
  }
}

# diagnostics_modele() : tous les tests de résidus du rapport, pour un modèle
# ARDL `m`. Chaque test est réalisé sur le même modèle réestimé par lm()
# (ardl_vers_lm, fonctions.R). Renvoie un tableau (test, H0, statistique,
# p-value, validé ?) et le texte des fonctions check_*() de performance.
#  - Breusch-Godfrey (ordre 12) : H0 = pas d'autocorrélation. C'est le bon
#    test ici : Durbin-Watson est biaisé quand le modèle contient des retards
#    de la variable expliquée.
#  - Jarque-Bera et Shapiro-Wilk : H0 = résidus normaux. Calculés SANS les
#    mois Covid : leurs résidus valent exactement 0 (une indicatrice par mois),
#    ce qui fausserait les deux tests (residus_hors_covid(), fonctions.R).
#  - Breusch-Pagan et ARCH-LM (12) : H0 = homoscédasticité. Calculés eux
#    aussi hors mois Covid : Breusch-Pagan sur
#    le même modèle réestimé sans ces mois (modele_hors_covid()), ARCH sur les
#    résidus avec NA pour ces mois (residus_na_covid()), pour que les 16 zéros
#    n'entrent pas dans les deux tests.
#  - RESET (puissances 2 et 3) : H0 = forme linéaire correcte.
diagnostics_modele <- function(m, ordre_bg = 12) {
  ml <- ardl_vers_lm(m)
  e_hc <- residus_hors_covid(m)                   # résidus hors mois Covid
  bg <- lmtest::bgtest(ml, order = ordre_bg)
  jb <- tseries::jarque.bera.test(e_hc)
  sw <- stats::shapiro.test(e_hc)
  bp <- lmtest::bptest(modele_hors_covid(m))
  ar <- FinTS::ArchTest(residus_na_covid(m), lags = 12)
  rs <- lmtest::resettest(ml, power = 2:3, type = "fitted")
  ligne <- function(nom, h0, t) data.frame(
    test = nom, h0 = h0, statistique = unname(t$statistic),
    p_value = t$p.value, valide = t$p.value > 0.05, stringsAsFactors = FALSE)
  tab <- rbind(
    ligne(paste0("Breusch-Godfrey (", ordre_bg, ")"), "pas d'autocorrélation", bg),
    ligne("Jarque-Bera", "résidus normaux (hors mois Covid)", jb),
    ligne("Shapiro-Wilk", "résidus normaux (hors mois Covid)", sw),
    ligne("Breusch-Pagan", "homoscédasticité (hors mois Covid)", bp),
    ligne("ARCH-LM (12)", "pas d'effet ARCH (hors mois Covid)", ar),
    ligne("RESET (2 et 3)", "forme linéaire correcte", rs))
  # Sorties des fonctions check_*() du package performance.
  # Attention : check_autocorrelation() repose sur Durbin-Watson, qui n'est pas
  # valable quand le modèle contient un retard de la variable expliquée ;
  # c'est Breusch-Godfrey (ci-dessus) qui fait foi.
  perf <- tryCatch(c(
    capture.output(print(performance::check_autocorrelation(ml))),
    capture.output(print(performance::check_normality(ml))),
    capture.output(print(performance::check_heteroscedasticity(ml)))),
    error = function(e) paste("performance :", conditionMessage(e)))
  list(tab = tab, perf = perf,
       trois_ok = all(tab$valide[tab$test %in% c(tab$test[1], "Jarque-Bera", "Breusch-Pagan")]))
}

# evaluer_modele() : une ligne de résumé (bounds F, diagnostics, RESET) pour
# comparer plusieurs spécifications dans un même tableau.
evaluer_modele <- function(m, cas = 3) {
  dg <- diagnostics_modele(m)$tab
  b  <- lire_bornes(ARDL::bounds_f_test(m, case = cas, alpha = 0.05))
  p  <- function(nom) dg$p_value[dg$test == nom]
  data.frame(n_obs = stats::nobs(m), F = b[["stat"]], borne_I1 = b[["I1"]],
             cointegration = verdict_bornes(b, "F"),
             BG_p = p(dg$test[1]), JB_p = p("Jarque-Bera"),
             BP_p = p("Breusch-Pagan"), ARCH_p = p("ARCH-LM (12)"),
             RESET_p = p("RESET (2 et 3)"))
}


# -----------------------------------------------------------------------------
# 3. CUSUM ET CUSUMSQ (Brown, Durbin et Evans, 1975)
# -----------------------------------------------------------------------------

# cusum_ardl() : tests de stabilité fondés sur les résidus récursifs.
# Un détail important : une indicatrice qui vaut 1 un seul mois revient à
# RETIRER ce mois de la régression. On retire donc les mois Covid (et leurs
# indicatrices) avant de calculer les résidus récursifs : le résultat est le
# même modèle, mais les résidus récursifs restent bien définis.
#  - CUSUM : somme cumulée des résidus récursifs, bornes à 5 % de BDE (a = 0,948).
#  - CUSUMSQ : somme cumulée des carrés, sa droite de référence va de 0 à 1 ;
#    bande de demi-largeur c0 = 1,358 / racine(N/2 - 1) (approximation de la
#    table de Durbin, 1969, à 5 %).
# Verdict « OK » si la courbe reste dans la bande, « sortie » sinon.
cusum_ardl <- function(m, mois_est) {
  X <- stats::model.matrix(m)
  y <- as.numeric(stats::fitted(m) + stats::residuals(m))
  dums <- grep("^c20[0-9]{2}m[0-9]{2}", colnames(X))
  garde <- if (length(dums) > 0) rowSums(X[, dums, drop = FALSE]) == 0 else rep(TRUE, nrow(X))
  Xg <- if (length(dums) > 0) X[garde, -dums, drop = FALSE] else X[garde, , drop = FALSE]
  yg <- y[garde]
  dates <- mois_est[(length(mois_est) - nrow(X) + 1):length(mois_est)][garde]
  w <- strucchange::recresid(Xg, yg)            # N = T - k résidus récursifs
  N <- length(w); k <- ncol(Xg)
  dates_w <- dates[(k + 1):length(dates)]
  s <- sqrt(sum((w - mean(w))^2) / (N - 1))
  r <- seq_len(N)
  W <- cumsum(w) / s
  born_c <- 0.948 * (sqrt(N) + 2 * r / sqrt(N))
  Q <- cumsum(w^2) / sum(w^2)
  centre <- r / N
  c0 <- 1.358 / sqrt(N / 2 - 1)
  list(dates = dates_w, W = W, born_cusum = born_c, Q = Q, centre = centre, c0 = c0,
       verdict_cusum   = if (all(abs(W) < born_c)) "OK" else "sortie",
       verdict_cusumsq = if (all(abs(Q - centre) < c0)) "OK" else "sortie",
       ecart_max_cusum = max(abs(W) / born_c), ecart_max_cusumsq = max(abs(Q - centre)))
}

# graph_cusum() : les deux courbes avec leurs bornes à 5 %.
graph_cusum <- function(cu) {
  dt <- as.Date(cu$dates)
  d <- rbind(
    data.frame(date = dt, courbe = cu$W, bas = -cu$born_cusum, haut = cu$born_cusum,
               test = "CUSUM"),
    data.frame(date = dt, courbe = cu$Q, bas = cu$centre - cu$c0, haut = cu$centre + cu$c0,
               test = "CUSUMSQ"))
  ggplot2::ggplot(d, ggplot2::aes(date)) +
    ggplot2::geom_line(ggplot2::aes(y = bas),  linetype = "dashed", colour = COULEURS[["equilibre"]]) +
    ggplot2::geom_line(ggplot2::aes(y = haut), linetype = "dashed", colour = COULEURS[["equilibre"]]) +
    ggplot2::geom_line(ggplot2::aes(y = courbe), linewidth = 0.6) +
    ggplot2::facet_wrap(~ test, ncol = 1, scales = "free_y") +
    theme_projet +
    ggplot2::labs(title = "Stabilité des coefficients : CUSUM et CUSUMSQ", x = NULL, y = NULL,
                  caption = "Pointillés : bornes à 5 %. Mois Covid retirés. Calculs propres.")
}


# -----------------------------------------------------------------------------
# 4. LONG TERME : ÉCARTS-TYPES ROBUSTES ET DURATION ÉQUIVALENTE
# -----------------------------------------------------------------------------

# theta_hac() : coefficients de long terme θj = (somme des βj) / (1 - somme des γ)
# avec deux écarts-types : celui du package (hypothèse d'homoscédasticité) et
# un écart-type robuste de Newey-West (retard 12), calculé par la méthode
# delta. Ce n'est PAS une « correction » : les résidus sont
# homoscédastiques (Breusch-Pagan, ARCH-LM). Les écarts-types
# robustes ne servent que de vérification ; les coefficients ne changent pas.
theta_hac <- function(m, fac = c("lwti", "r10", "lnasdaq"), lag = 12) {
  ml <- ardl_vers_lm(m)
  b  <- stats::coef(m); nm <- names(b)
  stopifnot(isTRUE(all.equal(unname(stats::coef(ml)), unname(b))))   # même ordre
  V  <- sandwich::NeweyWest(ml, lag = lag, prewhite = FALSE)
  ig <- grep("^L\\(lclean,", nm)
  den <- 1 - sum(b[ig])
  lr <- ARDL::multipliers(m, type = "lr")
  out <- lapply(fac, function(x) {
    idx <- which(nm == x | grepl(paste0("^L\\(", x, ","), nm))
    num <- sum(b[idx]); th <- num / den
    g <- numeric(length(b)); g[idx] <- 1 / den; g[ig] <- num / den^2
    se_h <- sqrt(drop(t(g) %*% V %*% g))
    data.frame(terme = x, estimation = th,
               se_classique = lr$`Std. Error`[lr$Term == x],
               se_hac = se_h, t_hac = th / se_h,
               ic95_bas = th - 1.96 * se_h, ic95_haut = th + 1.96 * se_h,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

# duration_equivalente() : D = -100 × θ(taux). Le taux est en points de %, et
# l'indice en log : +1 point de taux fait varier l'indice de 100·θ %. D > 0
# signifie que l'indice BAISSE quand les taux montent, comme une obligation de
# duration D. L'intervalle à 95 % vient de l'écart-type robuste.
duration_equivalente <- function(tab_th, taux = "r10") {
  l <- tab_th[tab_th$terme == taux, ]
  c(D = -100 * l$estimation, se = 100 * l$se_hac,
    bas = -100 * l$ic95_haut, haut = -100 * l$ic95_bas)
}


# -----------------------------------------------------------------------------
# 5. BALAYAGE DE LA PÉRIODE D'ESTIMATION
# -----------------------------------------------------------------------------

# scan_periodes() : le même modèle (même ordre de retards) estimé sur des
# périodes qui commencent à des dates différentes, jusqu'au dernier mois.
# Sert à répondre à la question « une période plus courte et plus stable
# change-t-elle les conclusions ? ». Attention : choisir la période qui donne
# le « bon » résultat serait du data-mining. On rapporte donc TOUTES les
# périodes essayées, pas seulement la meilleure.
scan_periodes <- function(dfull, mois, debuts, ordre, noms_dum, y = "lclean",
                          fac = c("lwti", "r10", "lnasdaq"), cas = 3) {
  do.call(rbind, lapply(debuts, function(d0) {
    sub <- dfull[mois >= zoo::as.yearmon(d0), ]
    cov_s <- noms_dum[colSums(sub[, noms_dum, drop = FALSE]) > 0]
    f_s <- formule_ardl(y, fac, cov_s)
    res <- tryCatch({
      m_s <- ARDL::ardl(f_s, data = sub, order = ordre)
      cbind(data.frame(debut = d0, mois = nrow(sub)), evaluer_modele(m_s, cas))
    }, error = function(e) NULL)
    res
  }))
}


# -----------------------------------------------------------------------------
# 6. BOOTSTRAP DES MULTIPLICATEURS (annexe)
# -----------------------------------------------------------------------------

# theta_depuis_coef() : (constante, θ pétrole, θ taux, θ marché) et φ à partir
# d'un vecteur de coefficients nommé (sert à chaque tirage bootstrap).
theta_depuis_coef <- function(b, fac = c("lwti", "r10", "lnasdaq"), y = "lclean") {
  nm <- names(b); ig <- grep(paste0("^L\\(", y, ","), nm)
  den <- 1 - sum(b[ig])
  th <- sapply(fac, function(x)
    sum(b[nm == x | grepl(paste0("^L\\(", x, ","), nm)]) / den)
  list(lr = c(unname(b["(Intercept)"]) / den, th), phi = -den)
}

# mult_cumules() : multiplicateurs cumulés sur H mois (réponse de l'indice, en
# log, à une hausse permanente de 1 unité du facteur), calculés à la main à
# partir des coefficients : ψh = βh + Σ γi ψ(h-i), puis somme cumulée.
# Vérifié : identique à ARDL::multipliers(m, type = 24) (écart < 1e-13).
# Avec le modèle en différences (y = "dlclean", facteurs dlwti, dr10,
# dlnasdaq), le multiplicateur cumulé à h mois est l'effet sur le LOG DU
# NIVEAU d'ICLN d'une hausse durable du facteur (un saut de niveau qui reste).
mult_cumules <- function(b, fac = c("lwti", "r10", "lnasdaq"), H = 24, y = "lclean") {
  nm <- names(b)
  ig <- grep(paste0("^L\\(", y, ","), nm); gam <- b[ig]
  lag_y <- as.integer(sub(".*,\\s*([0-9]+)\\)$", "\\1", nm[ig]))
  res <- matrix(NA_real_, H + 1, length(fac), dimnames = list(0:H, fac))
  for (j in seq_along(fac)) {
    idx <- which(nm == fac[j] | grepl(paste0("^L\\(", fac[j], ","), nm))
    lag_x <- rep(0L, length(idx))
    avec <- nm[idx] != fac[j]
    lag_x[avec] <- as.integer(sub(".*,\\s*([0-9]+)\\)$", "\\1", nm[idx][avec]))
    beta <- numeric(H + 1); beta[lag_x + 1] <- b[idx]
    psi <- numeric(H + 1)
    for (h in 0:H) {
      s <- beta[h + 1]
      for (i in seq_along(gam)) if (h - lag_y[i] >= 0) s <- s + gam[i] * psi[h - lag_y[i] + 1]
      psi[h + 1] <- s
    }
    res[, j] <- cumsum(psi)
  }
  res
}

# bootstrap_ardl() : bootstrap sur les résidus (« residual bootstrap »).
# Pour chaque tirage : (1) on tire les résidus du modèle avec remise (hors mois
# Covid, qui restent neutralisés) ; (2) on reconstruit l'indice mois par mois
# avec les vrais facteurs et les coefficients estimés ; (3) on réestime le
# modèle (même ordre) ; (4) on garde θ, φ et les multiplicateurs sur H mois.
# Les bandes à 95 % sont les quantiles 2,5 % et 97,5 % des tirages.
bootstrap_ardl <- function(m, f, ordre, data, B = 500, H = 24, graine = 2026,
                           fac = c("lwti", "r10", "lnasdaq"), y = "lclean") {
  set.seed(graine)
  data <- as.data.frame(data)
  b <- stats::coef(m); Xe <- stats::model.matrix(m); nm <- colnames(Xe)
  e <- as.numeric(stats::residuals(m))
  dums <- grep("^c20[0-9]{2}m[0-9]{2}", nm)
  garde <- if (length(dums) > 0) rowSums(Xe[, dums, drop = FALSE]) == 0 else rep(TRUE, length(e))
  pool <- e[garde]; pool <- pool - mean(pool)
  cy <- grep(paste0("^L\\(", y, ","), nm)
  lag_y <- as.integer(sub(".*,\\s*([0-9]+)\\)$", "\\1", nm[cy]))
  n <- nrow(data); n0 <- n - nrow(Xe)
  tir <- vector("list", B)
  for (r in seq_len(B)) {
    e_star <- sample(pool, nrow(Xe), replace = TRUE)
    e_star[!garde] <- 0
    ysim <- data[[y]]
    for (t in (n0 + 1):n) {
      x_t <- Xe[t - n0, ]
      x_t[cy] <- ysim[t - lag_y]
      ysim[t] <- sum(x_t * b) + e_star[t - n0]
    }
    db <- data; db[[y]] <- ysim
    mb <- tryCatch(ARDL::ardl(f, data = db, order = ordre), error = function(e) NULL)
    if (is.null(mb)) next
    bb <- stats::coef(mb)
    th <- theta_depuis_coef(bb, fac, y)
    tir[[r]] <- list(lr = th$lr, phi = th$phi, mult = mult_cumules(bb, fac, H, y))
  }
  Filter(Negate(is.null), tir)
}

# bandes_irf() : estimation centrale et bande à 95 % des multiplicateurs.
bandes_irf <- function(tirages, m, fac = c("lwti", "r10", "lnasdaq"), H = 24,
                       y = "lclean") {
  centre <- mult_cumules(stats::coef(m), fac, H, y)
  arr <- simplify2array(lapply(tirages, `[[`, "mult"))      # (H+1) x k x B
  q <- apply(arr, c(1, 2), stats::quantile, probs = c(0.025, 0.975), na.rm = TRUE)
  do.call(rbind, lapply(seq_along(fac), function(j)
    data.frame(h = 0:H, facteur = fac[j], centre = centre[, j],
               bas = q[1, , j], haut = q[2, , j])))
}

# graph_irf() : effets cumulés en % de l'indice, avec leur bande à 95 %.
# Pour que les trois panneaux se lisent de la même façon, on montre l'effet
# d'une hausse durable de 10 % du pétrole, de 1 point du taux et de 10 % du
# Nasdaq : effet en % = 10 × m (log-log) ou 100 × m (taux en points).
graph_irf <- function(bd, titre = "Effets cumulés sur ICLN, avec bande bootstrap à 95 %",
                      sous_titre = "Modèle en différences : effet d'une hausse durable du facteur",
                      B = NULL) {
  lab <- c(dlwti = "Pétrole : +10 %", dr10 = "Taux à 10 ans : +1 point",
           dlnasdaq = "Nasdaq : +10 %", lwti = "Pétrole : +10 %",
           r10 = "Taux à 10 ans : +1 point", lnasdaq = "Nasdaq : +10 %")
  echelle <- ifelse(bd$facteur %in% c("dr10", "r10"), 100, 10)
  bd[c("centre", "bas", "haut")] <- bd[c("centre", "bas", "haut")] * echelle
  bd$facteur <- factor(lab[bd$facteur], levels = unique(lab[bd$facteur]))
  ggplot2::ggplot(bd, ggplot2::aes(h)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey50") +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = bas, ymax = haut), alpha = 0.2,
                         fill = COULEURS[["ajuste"]]) +
    ggplot2::geom_line(ggplot2::aes(y = centre), linewidth = 0.6) +
    ggplot2::facet_wrap(~ facteur, ncol = 1, scales = "free_y") +
    theme_projet +
    ggplot2::labs(title = titre, subtitle = sous_titre,
                  x = "Mois après le choc", y = "Effet sur ICLN (%)",
                  caption = paste0("Bootstrap sur les résidus hors mois Covid",
                                   if (!is.null(B)) paste0(", ", B, " tirages"),
                                   ". Calculs propres."))
}


# -----------------------------------------------------------------------------
# SIMULATION MONTE-CARLO D'ICLN (bloc 7.6 de R/script_rapport.R)
# -----------------------------------------------------------------------------
# simuler_icln_mc() : rejoue N avenirs possibles d'ICLN sur H mois avec le
# modèle en différences, SANS choc. Même mécanisme que R/app_monte_carlo.R :
#   ΔlnICLN(t) = constante + Σ γi ΔlnICLN(t−i) + Σ βj,l Δx(j, t−l) + surprise(t)
#  - b      : coefficients du modèle (coef(m_d)) ; ceux des indicatrices Covid
#             sont ignorés (aucun mois futur n'est neutralisé) ;
#  - dd     : données en différences (dlclean et les facteurs), dans l'ordre
#             du temps ; on part de ses derniers mois (les retards du modèle) ;
#  - covid  : TRUE pour les lignes de dd neutralisées (exclues des tirages) ;
#  - res    : surprises à tirer (résidus du modèle hors Covid, centrés) ;
#  - mode   : "historique" : les variations futures des facteurs sont tirées
#             dans leur histoire, par blocs de L mois consécutifs hors Covid
#             (on garde leurs liens : le pétrole et le Nasdaq baissent souvent
#             ensemble) ; "fige" : elles valent 0, seules les surprises jouent.
# Résultat : matrice N × H des variations CUMULÉES du log d'ICLN depuis le
# dernier mois connu (colonne 1 = h = 0, le premier mois simulé). Le cours
# simulé à l'horizon h est p0 × exp(colonne h + 1). Le modèle étant linéaire,
# un choc durable ajoute à chaque trajectoire son effet cumulé (multiplicateurs).
simuler_icln_mc <- function(b, dd, covid, res, H = 25, N = 10000,
                            mode = c("historique", "fige"), L = 6,
                            graine = 2026, fac = c("dlwti", "dr10", "dlnasdaq"),
                            y = "dlclean") {
  mode <- match.arg(mode)
  dd <- as.data.frame(dd)
  stopifnot(length(covid) == nrow(dd), length(res) > 10)
  # Un terme par ligne : variable, retard, coefficient ("L(dr10, 2)" -> dr10, 2)
  b <- b[!grepl("^c20[0-9]{2}m", names(b))]               # sans les indicatrices
  b0 <- unname(b[["(Intercept)"]]); b <- b[names(b) != "(Intercept)"]
  retarde <- grepl("^L\\(", names(b))
  var_ <- ifelse(retarde, trimws(sub("^L\\(([^,]+),.*$", "\\1", names(b))), names(b))
  ret_ <- rep(0L, length(b))
  ret_[retarde] <- as.integer(sub("^L\\([^,]+,\\s*([0-9]+)\\s*\\)$", "\\1", names(b)[retarde]))
  stopifnot(all(var_ %in% c(y, fac)), !anyNA(ret_))
  lmax <- max(ret_)
  set.seed(graine)
  # Variations futures des facteurs (N × H pour chaque facteur)
  if (mode == "fige") {
    X <- setNames(lapply(fac, function(f) matrix(0, N, H)), fac)
  } else {
    L <- max(1, min(L, H)); nb <- ceiling(H / L)
    debuts <- which(vapply(seq_len(nrow(dd) - L + 1),
                           function(s) !any(covid[s:(s + L - 1)]), logical(1)))
    S <- matrix(sample(debuts, N * nb, replace = TRUE), N, nb)
    idx <- do.call(cbind, lapply(seq_len(nb), function(j)
      S[, j] + matrix(0:(L - 1), N, L, byrow = TRUE)))[, seq_len(H), drop = FALSE]
    X <- setNames(lapply(fac, function(f) matrix(dd[[f]][idx], N, H)), fac)
  }
  E <- matrix(sample(res, N * H, replace = TRUE), N, H)  # surprises tirées
  # Matrices « passé connu + futur » : les lmax derniers mois, puis H mois
  fin <- nrow(dd); passe <- seq(fin - lmax + 1, fin)
  M <- list()
  M[[y]] <- cbind(matrix(rep(dd[[y]][passe], each = N), N, lmax), matrix(NA_real_, N, H))
  for (f in fac) M[[f]] <- cbind(matrix(rep(dd[[f]][passe], each = N), N, lmax), X[[f]])
  for (t in seq_len(H)) {
    col <- lmax + t
    v <- b0 + E[, t]
    for (k in seq_along(b)) v <- v + b[[k]] * M[[var_[k]]][, col - ret_[k]]
    M[[y]][, col] <- v
  }
  dy <- M[[y]][, lmax + seq_len(H), drop = FALSE]
  t(apply(dy, 1, cumsum))                                   # cumul des variations
}
