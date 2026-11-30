# =============================================================================
# R/app_monte_carlo.R : SIMULATEUR MONTE-CARLO D'ICLN                (Farès)
# =============================================================================
# Application Shiny qui « rejoue » des milliers d'avenirs possibles pour ICLN
# avec le modèle du rapport (modèle en différences, coefficients figés de
# data/coefficients_rapport.json). Quatre onglets :
#   1. Simulateur : cours d'ICLN dans 1 à 24 mois, avec ou sans choc sur le
#      pétrole, le taux à 10 ans ou le Nasdaq ; risque d'un portefeuille.
#   2. Distributions et trajectoires.
#   3. Rejouer 2022 en Monte-Carlo : le modèle, parti de décembre 2021 avec les
#      vraies variations des facteurs, encadre-t-il le vrai cours ?
#   4. Test aux bornes : résultats d'une étude Monte-Carlo (mc/resultats_mc.rds), s'ils existent.
#
# Mécanisme (le même que dans le rapport, partie 6) : chaque mois,
#   ΔlnICLN(t) = constante + Σ γi ΔlnICLN(t−i) + Σ βj,l Δx(j, t−l) + surprise(t)
# - les variations futures des facteurs sont tirées dans leur histoire
#   (2008-2026, hors Covid), par blocs de mois consécutifs : on garde ainsi
#   leurs liens (le pétrole et le Nasdaq baissent souvent ensemble) ;
# - les surprises sont tirées parmi les 200 résidus du modèle hors mois Covid ;
# - le choc choisi s'ajoute le premier mois et reste (hausse durable).
# Pas de relation de long terme (test aux bornes) : rien ne ramène ICLN vers
# un « équilibre » ; la simulation ne vaut que pour quelques mois.
#
# Lancement, depuis le dossier du projet (celui du fichier .Rproj), APRÈS
# R/script_rapport.R (qui écrit data/coefficients_rapport.json) :
#   source("R/app_monte_carlo.R", encoding = "UTF-8")
# Packages : shiny, ggplot2, jsonlite (rien d'autre ; pas besoin d'ARDL).
# Projet pédagogique : ce n'est pas un conseil en investissement.
# =============================================================================

suppressPackageStartupMessages({library(shiny); library(ggplot2)})
fromJSON <- jsonlite::fromJSON   # jsonlite::validate() masquerait shiny::validate()
# Se placer à la racine du projet (là où sont R/ et data/), même si le
# répertoire de travail est R/ ou rapport/.
local({
  ici <- c(".", "..", tryCatch(dirname(dirname(sys.frame(1)$ofile)), error = function(e) NULL))
  ok <- ici[file.exists(file.path(ici, "data/coefficients_rapport.json"))]
  if (length(ok) && normalizePath(ok[1]) != normalizePath(".")) setwd(ok[1])
})
if (!file.exists("data/coefficients_rapport.json") || !file.exists("data/base_projet.csv"))
  stop("Fichiers introuvables depuis ", getwd(), ". Faire setwd() vers le dossier du projet ",
       "(celui du fichier .Rproj), après avoir lancé une fois R/script_rapport.R.")

# --- 0. Outils ------------------------------------------------------------------
GRAINE <- 2026
COUL <- c(observe = "#000000", modele = "#0072B2", choc = "#D55E00", petrole = "#E69F00",
          taux = "#56B4E9", nasdaq = "#009E73", vert = "#1b6b45")
fmt <- function(x, d = 1) sub("^-", "−", formatC(x, format = "f", digits = d,
                                                big.mark = " ", decimal.mark = ","))
sgn <- function(x, d = 1) ifelse(round(x, d) > 0, paste0("+", fmt(x, d)), fmt(x, d))
dollars <- function(x, d = 0) paste(fmt(x, d), "$")
MOIS_FR <- c("janvier", "février", "mars", "avril", "mai", "juin", "juillet", "août",
             "septembre", "octobre", "novembre", "décembre")
mois_fr <- function(m) paste(MOIS_FR[as.integer(substr(m, 6, 7))], substr(m, 1, 4))
mois_plus <- function(m, k) {                         # "2026-10" + 2 -> "2026-12"
  a <- as.integer(substr(m, 1, 4)); x <- as.integer(substr(m, 6, 7)) + k
  sprintf("%04d-%02d", a + (x - 1) %/% 12, (x - 1) %% 12 + 1)
}
en_date <- function(m) as.Date(paste0(m, "-01"))
theme_app <- theme_minimal(base_size = 13) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold"))


# --- 1. Le modèle du rapport et ses résidus ------------------------------------
cf   <- fromJSON("data/coefficients_rapport.json")
base <- read.csv("data/base_projet.csv", stringsAsFactors = FALSE)
FAC  <- cf$differences$facteurs                              # dlwti, dr10, dlnasdaq
b    <- unlist(cf$differences$coefficients)                  # coefficients figés
# Un terme par ligne : variable, retard, coefficient ("L(dr10, 2)" -> dr10, 2)
noms_b <- names(b)
if (is.null(noms_b) || !("(Intercept)" %in% noms_b))
  stop("Coefficients illisibles dans data/coefficients_rapport.json : relancer R/script_rapport.R.")
retarde <- grepl("^L\\(", noms_b)
TERMES <- data.frame(var = noms_b, ret = 0L, coef = unname(b), stringsAsFactors = FALSE)
TERMES$var[retarde] <- trimws(sub("^L\\(([^,]+),.*$", "\\1", noms_b[retarde]))
TERMES$ret[retarde] <- as.integer(sub("^L\\([^,]+,\\s*([0-9]+)\\s*\\)$", "\\1", noms_b[retarde]))
TERMES <- TERMES[noms_b != "(Intercept)", , drop = FALSE]
LMAX <- if (nrow(TERMES) > 0) max(TERMES$ret, na.rm = TRUE) else NA
if (!is.finite(LMAX) || LMAX < 1 || anyNA(TERMES$ret) || !all(TERMES$var %in% c("dlclean", FAC)))
  stop("Lecture des retards impossible. Coefficients lus : ", paste(noms_b, collapse = " | "))
B0 <- unname(b[["(Intercept)"]])                             # 3 retards au plus (LMAX)

# Variations mensuelles (même construction que le rapport, section 6 bis)
dd <- data.frame(mois = base$mois[-1], dlclean = diff(base$lclean), dlwti = diff(base$lwti),
                 dr10 = diff(base$r10), dlnasdaq = diff(base$lnasdaq))
covid <- rowSums(base[-1, cf$noms_covid, drop = FALSE]) > 0  # 16 mois neutralisés
decale <- function(x, l) if (l == 0) x else c(rep(NA, l), head(x, -l))
expliquee <- rep(B0, nrow(dd))
for (k in seq_len(nrow(TERMES)))
  expliquee <- expliquee + TERMES$coef[k] * decale(dd[[TERMES$var[k]]], TERMES$ret[k])
residu <- dd$dlclean - expliquee
POOL_E <- residu[!is.na(residu) & !covid]                    # 200 surprises hors Covid
POOL_E <- POOL_E - mean(POOL_E)                              # centrées

# Contrôle 1 : avec ces coefficients, on retrouve la valeur ajustée du rapport
k_c <- match(cf$controle$mois, dd$mois)
stopifnot(abs(exp(base$lclean[k_c] + expliquee[k_c]) / cf$controle$ajuste_dollars - 1) < 1e-6)

P0      <- exp(tail(base$lclean, 1))                         # dernier cours, en $
DERNIER <- tail(dd$mois, 1)                                  # "2026-10"


# --- 2. Le moteur de simulation --------------------------------------------------
# Toutes les trajectoires d'un coup : matrices (simulations × mois).
etat_initial <- function(fin) {                              # LMAX derniers mois connus
  fin <- as.integer(fin)
  if (length(fin) != 1 || is.na(fin) || fin < LMAX || fin > nrow(dd))
    stop("Mois de départ de la simulation invalide (fin = ", fin, ", LMAX = ", LMAX, ").")
  v <- c("dlclean", FAC)
  setNames(lapply(v, function(x) dd[[x]][seq(fin - LMAX + 1, fin)]), v)
}

# Variations futures des facteurs : blocs de L mois consécutifs, hors Covid
tirer_facteurs <- function(n, H, mode = "historique", L = 6) {
  if (mode == "fige") return(setNames(lapply(FAC, function(f) matrix(0, n, H)), FAC))
  L <- max(1, min(L, H)); nb <- ceiling(H / L)
  debuts <- which(vapply(seq_len(nrow(dd) - L + 1),
                         function(s) !any(covid[s:(s + L - 1)]), logical(1)))
  S <- matrix(sample(debuts, n * nb, replace = TRUE), n, nb)
  idx <- do.call(cbind, lapply(seq_len(nb), function(j)
    S[, j] + matrix(0:(L - 1), n, L, byrow = TRUE)))[, seq_len(H), drop = FALSE]
  setNames(lapply(FAC, function(f) matrix(dd[[f]][idx], n, H)), FAC)
}

# Surprises : résidus du modèle tirés avec remise, ou loi normale de même écart-type
tirer_surprises <- function(n, H, mode = "bootstrap") {
  if (mode == "normale") matrix(rnorm(n * H, 0, sd(POOL_E)), n, H)
  else matrix(sample(POOL_E, n * H, replace = TRUE), n, H)
}

# Variations simulées du log d'ICLN (n × H). `choc` : ajouté le 1er mois, il
# reste ensuite (hausse durable), comme dans le simulateur du site.
simuler <- function(Xfut, E, choc = NULL, fin = NULL) {
  if (is.null(fin)) fin <- nrow(dd)                          # par défaut : dernier mois connu
  n <- nrow(E); H <- ncol(E)
  M <- lapply(etat_initial(fin), function(v) matrix(rep(v, each = n), n, LMAX))
  M$dlclean <- cbind(M$dlclean, matrix(NA_real_, n, H))
  for (f in FAC) {
    Xf <- Xfut[[f]]
    if (!is.null(choc)) Xf[, 1] <- Xf[, 1] + choc[[f]]
    M[[f]] <- cbind(M[[f]], Xf)
  }
  for (t in seq_len(H)) {
    col <- LMAX + t
    y <- B0 + E[, t]
    for (k in seq_len(nrow(TERMES)))
      y <- y + TERMES$coef[k] * M[[TERMES$var[k]]][, col - TERMES$ret[k]]
    M$dlclean[, col] <- y
  }
  M$dlclean[, LMAX + seq_len(H), drop = FALSE]
}
cumuler <- function(dy) dy %*% (upper.tri(diag(ncol(dy)), diag = TRUE) * 1)   # Σ jusqu'à t

# Contrôle 2 : l'effet d'un choc, mois par mois, redonne exactement les effets
# cumulés du rapport (tableau des effets, multiplicateurs à 0-24 mois).
local({
  z <- setNames(lapply(FAC, function(f) matrix(0, 1, 24)), FAC)
  ch <- c(dlwti = 0.1, dr10 = 1, dlnasdaq = -0.2)
  ecart <- cumuler(simuler(z, matrix(0, 1, 24), ch)) - cumuler(simuler(z, matrix(0, 1, 24)))
  attendu <- Reduce(`+`, lapply(FAC, function(f) ch[[f]] * cf$differences$effets_cumules[[f]][1:24]))
  stopifnot(max(abs(ecart[1, ] - attendu)) < 1e-6)
})

# Rejouer 2022 : départ en décembre 2021, vraies variations des facteurs
K22   <- which(substr(dd$mois, 1, 4) == "2022")
FIN21 <- min(K22) - 1                                        # ligne de décembre 2021
DEP22 <- exp(base$lclean[FIN21 + 1])                         # cours de décembre 2021
REEL22 <- exp(base$lclean[K22 + 1])
X22   <- function(n) setNames(lapply(FAC, function(f) matrix(rep(dd[[f]][K22], each = n), n, 12)), FAC)
# Contrôle 3 : sans surprise, on retrouve la trajectoire « Rejouer 2022 » du rapport
if (file.exists("site_data/rejouer_2022.json")) local({
  r22 <- fromJSON("site_data/rejouer_2022.json")
  traj <- DEP22 * exp(cumuler(simuler(X22(1), matrix(0, 1, 12), fin = FIN21)))[1, ]
  stopifnot(max(abs(traj / r22$modele_dollars - 1)) < 1e-5)
})


# --- 3. Interface ---------------------------------------------------------------
carte <- function(id, legende) div(class = "carte", h3(textOutput(id)), p(legende))
ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { font-family: 'Helvetica Neue', Arial, sans-serif; }
    .well { background: #f4f8f6; border: 1px solid #dce8e1; }
    h4 { color: #1b6b45; margin-top: 16px; font-weight: 700; }
    .carte { background: #fff; border-radius: 6px; padding: 12px 10px; text-align: center;
             border-left: 4px solid #1b6b45; box-shadow: 0 1px 4px rgba(0,0,0,.08); }
    .carte h3 { margin: 4px 0; color: #1b6b45; font-weight: 700; font-size: 22px; }
    .carte p  { margin: 0; color: #555; font-size: 12.5px; }
    .avis { border-left: 3px solid #E69F00; padding: 6px 10px; background: #fffaf0;
            color: #444; font-size: 13px; margin-top: 10px; }
  "))),
  titlePanel(div("Simulation Monte-Carlo d'ICLN face aux chocs pétroliers et de taux",
                 tags$small(style = "color:#555; display:block; font-size:14px; margin-top:4px;",
                            paste0("Projet ARDL · M1 FRD · modèle en différences du rapport, coefficients figés · données jusqu'en ",
                                   mois_fr(DERNIER), " (", fmt(P0, 2), " $)"))),
             windowTitle = "Monte-Carlo ICLN"),
  sidebarLayout(
    sidebarPanel(width = 3,
      h4("Choc durable, dès le premier mois"),
      sliderInput("petrole", "Pétrole WTI (%)", -50, 100, 0, step = 5),
      sliderInput("taux", "Taux à 10 ans (points)", -3, 3, 1, step = 0.25),
      sliderInput("nasdaq", "Nasdaq (%)", -40, 40, 0, step = 5),
      sliderInput("horizon", "Horizon (mois)", 1, 24, 12, step = 1),
      h4("Portefeuille"),
      numericInput("montant", "Montant investi dans ICLN (M$)", 10, 0.1, 1e4, step = 1),
      h4("Hypothèses de simulation"),
      radioButtons("mode_fac", "Les autres variations des facteurs",
                   c("tirées dans leur histoire (2008-2026)" = "historique",
                     "nulles : seul le choc bouge" = "fige")),
      sliderInput("bloc", "Longueur des blocs de mois tirés", 1, 12, 6, step = 1),
      radioButtons("mode_err", "Surprises d'ICLN",
                   c("résidus du modèle, tirés avec remise" = "bootstrap",
                     "loi normale de même écart-type" = "normale")),
      numericInput("n_sim", "Nombre de simulations", 5000, 200, 50000, step = 1000),
      numericInput("graine", "Graine", GRAINE, 1, 1e9),
      actionButton("lancer", "Lancer la simulation", class = "btn-success", width = "100%")
    ),
    mainPanel(width = 9, tabsetPanel(
      tabPanel("Simulateur", br(),
        fluidRow(column(3, carte("c_median", "Cours médian à l'horizon (5-95 %)")),
                 column(3, carte("c_perte", "Probabilité de finir sous le cours actuel")),
                 column(3, carte("c_var", "Perte à 95 % sur le portefeuille (VaR)")),
                 column(3, carte("c_choc", "Effet du choc à l'horizon"))),
        br(), plotOutput("g_eventail", height = "430px"),
        div(class = "avis", textOutput("t_lecture"))),
      tabPanel("Distributions et trajectoires", br(),
        plotOutput("g_distribution", height = "360px"), br(),
        plotOutput("g_trajectoires", height = "380px"), br(),
        tableOutput("t_resume")),
      tabPanel("Rejouer 2022", br(),
        p("Le modèle part de décembre 2021 et reçoit les vraies variations du pétrole, du taux et du Nasdaq en 2022 ; seules les surprises d'ICLN sont tirées au hasard. Si le modèle décrit bien l'incertitude, le vrai cours doit rester dans l'éventail."),
        plotOutput("g_2022", height = "400px"), div(class = "avis", textOutput("t_2022"))),
      tabPanel("Test aux bornes", br(), uiOutput("u_bornes")),
      tabPanel("Méthode", br(),
        h4("Ce que fait la simulation"),
        tags$ol(
          tags$li("On part du dernier mois connu et des trois derniers mois de chaque série (les retards du modèle)."),
          tags$li("Chaque mois futur, la variation d'ICLN = constante + passé d'ICLN + pétrole + taux + Nasdaq + surprise, avec les coefficients du modèle en différences du rapport."),
          tags$li("Les variations futures des facteurs sont tirées dans leur histoire, par blocs de mois consécutifs hors Covid : on garde leurs liens et leurs crises ; le choc choisi s'y ajoute le premier mois et reste."),
          tags$li("Les surprises d'ICLN sont tirées parmi les 200 résidus du modèle hors mois Covid (bootstrap), ou dans une loi normale."),
          tags$li("On recommence des milliers de fois : la dispersion des cours simulés mesure le risque ; la différence avec et sans choc, calculée sur les mêmes tirages, mesure l'effet du choc.")),
        h4("Contrôles intégrés (l'application s'arrête s'ils échouent)"),
        tags$ul(
          tags$li("Les résidus reconstruits redonnent la valeur ajustée du rapport pour ", mois_fr(cf$controle$mois), "."),
          tags$li("L'effet d'un choc, mois par mois, redonne exactement les effets cumulés du rapport (0 à 24 mois)."),
          tags$li("Sans surprise, « Rejouer 2022 » redonne la trajectoire du rapport.")),
        h4("Limites"),
        tags$ul(
          tags$li("Pas de relation de long terme : aucune force ne ramène ICLN vers un niveau d'« équilibre ». Au-delà de quelques mois, l'éventail reflète surtout l'histoire tirée des facteurs."),
          tags$li("Coefficients figés : leur propre incertitude (intervalles bootstrap du rapport) n'est pas ajoutée, l'éventail est donc un peu trop étroit."),
          tags$li("Avenir tiré du passé 2008-2026 ; mois Covid exclus ; moyennes mensuelles, qui lissent les chocs de quelques jours."),
          tags$li("Pas de frais, pas de fiscalité, pas de dividendes au-delà du cours ajusté.")),
        p(strong("Projet pédagogique : ce n'est pas un conseil en investissement.")))
    ))
  )
)


# --- 4. Serveur -------------------------------------------------------------------
server <- function(input, output, session) {

  sim <- eventReactive(input$lancer, {
    shiny::validate(need(input$n_sim >= 200, "Au moins 200 simulations."),
             need(input$montant > 0, "Montant positif."))
    set.seed(input$graine)
    n <- as.integer(min(input$n_sim, 50000)); H <- as.integer(input$horizon)
    Xf <- tirer_facteurs(n, H, input$mode_fac, input$bloc)
    E  <- tirer_surprises(n, H, input$mode_err)
    choc <- c(dlwti = log(1 + input$petrole / 100), dr10 = input$taux,
              dlnasdaq = log(1 + input$nasdaq / 100))
    lp_choc <- cumuler(simuler(Xf, E, choc))                  # mêmes tirages,
    lp_sans <- cumuler(simuler(Xf, E))                        # avec et sans choc
    list(P = P0 * exp(lp_choc), P_sans = P0 * exp(lp_sans), H = H, n = n,
         effet = exp(lp_choc[1, H] - lp_sans[1, H]) - 1,     # identique pour tous
         a_choc = any(choc != 0),
         mois = mois_plus(DERNIER, seq_len(H)), montant = input$montant * 1e6)
  }, ignoreNULL = FALSE)

  rdt <- reactive(sim()$P[, sim()$H] / P0 - 1)                # rendement à l'horizon
  var95 <- reactive(-quantile(rdt(), 0.05, names = FALSE) * sim()$montant)

  output$c_median <- renderText({
    x <- sim()$P[, sim()$H]
    paste0(fmt(median(x), 2), " $ (", fmt(quantile(x, .05), 1), "-", fmt(quantile(x, .95), 1), ")")
  })
  output$c_perte <- renderText(paste(fmt(100 * mean(rdt() < 0)), "%"))
  output$c_var   <- renderText(dollars(round(var95(), -3)))
  output$c_choc  <- renderText(if (sim()$a_choc) paste(sgn(100 * sim()$effet), "%") else "aucun choc")

  # Éventail : 36 derniers mois observés, puis quantiles des cours simulés
  output$g_eventail <- renderPlot({
    s <- sim()
    q <- apply(s$P, 2, quantile, probs = c(.05, .25, .5, .75, .95))
    d <- data.frame(date = en_date(c(DERNIER, s$mois)),
                    p05 = c(P0, q[1, ]), p25 = c(P0, q[2, ]), p50 = c(P0, q[3, ]),
                    p75 = c(P0, q[4, ]), p95 = c(P0, q[5, ]),
                    sans = c(P0, apply(s$P_sans, 2, median)))
    k <- tail(seq_len(nrow(base)), 36)
    h <- data.frame(date = en_date(base$mois[k]), cours = exp(base$lclean[k]))
    g <- ggplot(d, aes(date)) +
      geom_ribbon(aes(ymin = p05, ymax = p95, fill = "5-95 %"), alpha = .30) +
      geom_ribbon(aes(ymin = p25, ymax = p75, fill = "25-75 %"), alpha = .45) +
      geom_line(data = h, aes(date, cours, colour = "Cours observé"), linewidth = .8) +
      geom_line(aes(y = p50, colour = "Médiane simulée, avec le choc"), linewidth = 1.1)
    if (s$a_choc) g <- g + geom_line(aes(y = sans, colour = "Médiane simulée, sans choc"),
                                     linewidth = .8, linetype = "dashed")
    g + geom_vline(xintercept = en_date(DERNIER), linetype = "dotted", colour = "grey40") +
      scale_fill_manual(NULL, values = c("5-95 %" = COUL[["modele"]], "25-75 %" = COUL[["modele"]])) +
      scale_colour_manual(NULL, values = c("Cours observé" = COUL[["observe"]],
        "Médiane simulée, avec le choc" = COUL[["choc"]], "Médiane simulée, sans choc" = "grey45")) +
      scale_x_date(date_labels = "%m/%Y") +
      labs(title = "ICLN : cours observé, puis éventail des cours simulés",
           subtitle = paste0(format(s$n, big.mark = " "), " simulations ; zones : 50 % et 90 % des trajectoires"),
           x = NULL, y = "$ par part") +
      theme_app + guides(fill = guide_legend(order = 2), colour = guide_legend(order = 1, nrow = 2))
  })

  output$t_lecture <- renderText({
    s <- sim(); m <- mois_fr(tail(s$mois, 1))
    paste0("Lecture : en ", m, ", la moitié des simulations finit entre ",
           fmt(quantile(s$P[, s$H], .25), 2), " $ et ", fmt(quantile(s$P[, s$H], .75), 2),
           " $. Pour ", fmt(s$montant / 1e6, 1), " M$ investis, la perte dépasse ",
           dollars(round(var95(), -3)), " dans 5 % des cas. ",
           if (s$a_choc) paste0("Le choc modifie le cours de ", sgn(100 * s$effet),
             " % par rapport aux mêmes tirages sans choc : c'est exactement l'effet cumulé du rapport à cet horizon. ") else "",
           "Sans relation de long terme, rien ne ramène ICLN vers un niveau d'équilibre : l'éventail ne fait que s'élargir.")
  })

  output$g_distribution <- renderPlot({
    s <- sim()
    d <- rbind(data.frame(r = 100 * (s$P[, s$H] / P0 - 1), cas = "Avec le choc"),
               if (s$a_choc) data.frame(r = 100 * (s$P_sans[, s$H] / P0 - 1), cas = "Sans choc"))
    ggplot(d, aes(r, fill = cas)) +
      geom_histogram(bins = 60, alpha = .55, position = "identity", colour = "white") +
      geom_vline(xintercept = 0, colour = "grey30") +
      geom_vline(xintercept = -100 * var95() / s$montant, colour = COUL[["choc"]], linetype = "dashed") +
      scale_fill_manual(NULL, values = c("Avec le choc" = COUL[["choc"]], "Sans choc" = "grey60")) +
      labs(title = paste0("Rendement d'ICLN en ", mois_fr(tail(s$mois, 1)), " (depuis ", mois_fr(DERNIER), ")"),
           subtitle = "Tirets : seuil des 5 % les plus mauvais (VaR à 95 %)", x = "%", y = "Nombre de simulations") +
      theme_app
  })

  output$g_trajectoires <- renderPlot({
    s <- sim(); set.seed(1); k <- sample(s$n, min(60, s$n))
    d <- data.frame(date = rep(en_date(c(DERNIER, s$mois)), each = length(k)),
                    prix = c(rep(P0, length(k)), s$P[k, ]), sim = rep(k, s$H + 1))
    ggplot(d, aes(date, prix, group = sim)) + geom_line(alpha = .25, colour = COUL[["modele"]]) +
      geom_hline(yintercept = P0, linetype = "dotted") +
      scale_x_date(date_labels = "%m/%Y") +
      labs(title = paste(length(k), "trajectoires simulées, prises au hasard"),
           subtitle = "Pointillés : dernier cours observé", x = NULL, y = "$ par part") + theme_app
  })

  output$t_resume <- renderTable({
    s <- sim(); x <- s$P[, s$H]; y <- s$P_sans[, s$H]; r <- rdt()
    cvar <- -mean(r[r <= quantile(r, .05)]) * s$montant
    data.frame(
      Statistique = c("Cours médian", "Cours moyen", "5e centile", "25e centile", "75e centile",
                      "95e centile", "Probabilité de finir sous le cours actuel",
                      "Probabilité de perdre plus de 20 %", "VaR à 95 % du portefeuille",
                      "Perte moyenne dans les 5 % pires cas (CVaR)"),
      `Avec le choc` = c(dollars(c(median(x), mean(x), quantile(x, c(.05, .25, .75, .95))), 2),
                         paste(fmt(100 * mean(x < P0)), "%"), paste(fmt(100 * mean(x < .8 * P0)), "%"),
                         dollars(round(var95(), -3)), dollars(round(cvar, -3))),
      `Sans choc` = c(dollars(c(median(y), mean(y), quantile(y, c(.05, .25, .75, .95))), 2),
                      paste(fmt(100 * mean(y < P0)), "%"), paste(fmt(100 * mean(y < .8 * P0)), "%"),
                      dollars(round(-quantile(y / P0 - 1, .05, names = FALSE) * s$montant, -3)),
                      dollars(round(-mean((y / P0 - 1)[y / P0 - 1 <= quantile(y / P0 - 1, .05)]) * s$montant, -3))),
      check.names = FALSE)
  }, striped = TRUE, bordered = TRUE, align = "lrr")

  # Rejouer 2022 en Monte-Carlo
  sim22 <- eventReactive(input$lancer, {
    set.seed(input$graine); n <- as.integer(min(input$n_sim, 50000))
    E <- tirer_surprises(n, 12, input$mode_err)
    P <- DEP22 * exp(cumuler(simuler(X22(n), E, fin = FIN21)))
    q <- apply(P, 2, quantile, probs = c(.05, .25, .5, .75, .95))
    list(q = q, dans90 = sum(REEL22 >= q[1, ] & REEL22 <= q[5, ]),
         rang = mean(P[, 12] <= tail(REEL22, 1)))
  }, ignoreNULL = FALSE)

  output$g_2022 <- renderPlot({
    s <- sim22(); m <- en_date(dd$mois[c(FIN21, K22)])
    d <- data.frame(date = m, p05 = c(DEP22, s$q[1, ]), p25 = c(DEP22, s$q[2, ]),
                    p50 = c(DEP22, s$q[3, ]), p75 = c(DEP22, s$q[4, ]), p95 = c(DEP22, s$q[5, ]),
                    reel = c(DEP22, REEL22))
    ggplot(d, aes(date)) +
      geom_ribbon(aes(ymin = p05, ymax = p95), fill = COUL[["modele"]], alpha = .25) +
      geom_ribbon(aes(ymin = p25, ymax = p75), fill = COUL[["modele"]], alpha = .40) +
      geom_line(aes(y = p50, colour = "Médiane simulée"), linewidth = 1) +
      geom_line(aes(y = reel, colour = "Cours observé"), linewidth = 1) + geom_point(aes(y = reel)) +
      scale_colour_manual(NULL, values = c("Cours observé" = COUL[["observe"]], "Médiane simulée" = COUL[["modele"]])) +
      scale_x_date(date_labels = "%m/%Y") +
      labs(title = "Rejouer 2022 : éventail des cours simulés et cours observé",
           subtitle = "Zones : 50 % et 90 % des simulations", x = NULL, y = "$ par part") + theme_app
  })
  output$t_2022 <- renderText({
    s <- sim22()
    paste0("Le cours observé reste dans l'éventail à 90 % pendant ", s$dans90, " mois sur 12. ",
           "En décembre 2022, il est au-dessus de ", fmt(100 * s$rang, 0), " % des simulations : ",
           if (s$rang > .95) "une fin d'année bien meilleure que ce que le pétrole, le taux et le Nasdaq laissaient attendre, ce qui rejoint les grosses surprises positives de mars et d'août dans le rapport (crise énergétique, Inflation Reduction Act)."
           else "le modèle couvre bien l'année.",
           " Validation dans l'échantillon : les résidus tirés incluent ceux de 2022.")
  })

  # Test aux bornes : résultats de mc/resultats_mc.rds s'ils existent
  output$u_bornes <- renderUI({
    bn <- cf$niveau$bounds
    tete <- p(paste0("Rapport : F = ", fmt(bn$F, 2), ", sous la borne I(0) de ", fmt(bn$I0_5, 2),
                     " au seuil de 5 % : pas de relation de long terme. Une étude Monte-Carlo du test aux bornes dirait si ce test est fiable avec nos ",
                     cf$niveau$n_obs, " mois, et s'il avait assez de puissance pour trouver une relation lente."))
    if (!file.exists("mc/resultats_mc.rds"))
      return(tagList(tete, div(class = "avis",
        "Cette étude n'est pas réalisée dans le projet : l'onglet affichera ses résultats si le fichier mc/resultats_mc.rds est ajouté.")))
    r <- readRDS("mc/resultats_mc.rds")
    tagList(tete,
      if (isTRUE(r$essai)) div(class = "avis", paste0("Résultats d'ESSAI (N0 = ", r$N0, ") : relancer avec ESSAI <- FALSE pour l'étude complète.")),
      h4("Niveau réel et valeurs critiques"), tableOutput("t_mc_niveau"),
      h4("Puissance : le test aurait-il trouvé une relation de long terme ?"),
      tableOutput("t_mc_puissance"),
      if (file.exists("mc/F_H0.rds")) plotOutput("g_F", height = "330px"))
  })
  output$t_mc_niveau <- renderTable({
    req(file.exists("mc/resultats_mc.rds")); r <- readRDS("mc/resultats_mc.rds")
    data.frame(
      Mesure = c("Rejets à tort au seuil de 5 % (niveau réel)", "Valeur critique simulée à 5 %",
                 "Borne I(1) du package à 5 %", "p-value empirique de notre F", "Réplications sous H0"),
      Valeur = c(paste0(fmt(100 * r$niveau_reel), " % (± ", fmt(100 * r$marge[["rejet_I1"]]), ")"),
                 fmt(r$cv_sim_5, 2), fmt(r$bornes_5[["I1"]], 2), fmt(r$p_emp, 3),
                 format(r$N0, big.mark = " ")), check.names = FALSE)
  }, bordered = TRUE)
  output$t_mc_puissance <- renderTable({
    req(file.exists("mc/resultats_mc.rds")); r <- readRDS("mc/resultats_mc.rds")
    data.frame(
      `Demi-vie de l'écart` = ifelse(r$puissance$demi_vie == "aucune (H0)", "aucune (H0)",
                                     paste(r$puissance$demi_vie, "mois")),
      `Avec la borne I(1) (%)` = fmt(100 * r$puissance$puiss_borne_I1, 0),
      `Avec la valeur critique simulée (%)` = fmt(100 * r$puissance$puiss_ajustee, 0),
      check.names = FALSE)
  }, bordered = TRUE, align = "lrr")
  output$g_F <- renderPlot({
    req(file.exists("mc/F_H0.rds"), file.exists("mc/resultats_mc.rds"))
    F0 <- readRDS("mc/F_H0.rds"); r <- readRDS("mc/resultats_mc.rds")
    ggplot(data.frame(F = F0), aes(F)) +
      geom_histogram(aes(y = after_stat(density)), bins = 60, fill = "grey80", colour = "white") +
      geom_vline(xintercept = r$bornes_5, linetype = "dashed") +
      geom_vline(xintercept = r$cv_sim_5, colour = COUL[["choc"]], linewidth = .9) +
      geom_vline(xintercept = r$F_obs, colour = COUL[["nasdaq"]], linewidth = 1.1) +
      labs(title = "Loi de F sans relation de long terme, simulée sur nos données",
           subtitle = "Pointillés : bornes I(0) et I(1) ; rouge : valeur critique simulée ; vert : notre F",
           x = "Statistique F", y = "Densité") + theme_app
  })
}

app <- shinyApp(ui, server)
if (interactive()) runApp(app, launch.browser = TRUE) else app