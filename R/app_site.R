# =============================================================================
# app_site.R : LE SITE DU PROJET, SERVI PAR R (Shiny)
# =============================================================================
# Le site est construit par R (R/06_site.R) à partir des sorties du script du
# rapport. L'application Shiny app.R (racine du projet) le sert depuis R :
#   - dans RStudio : source("R/app_site.R", encoding = "UTF-8")
#     (ou bouton « Run App ») : le site s'ouvre dans le navigateur ;
#   - en ligne, sur shinyapps.io (gratuit) : voir la partie 3 ci-dessous.
# Deux onglets : le site lui-même (simulateur, stress test, Monte-Carlo…) et
# l'application Monte-Carlo interactive de R/app_monte_carlo.R, qui refait
# les simulations en direct dans R.
# =============================================================================

library(shiny)

# Racine du projet : ce fichier est dans R/
if (!file.exists("site_web/index.html") && file.exists("../site_web/index.html")) setwd("..")

# --- 1. Le site est-il à jour ? ---------------------------------------------
# On le reconstruit si une source ou une donnée est plus récente que la page.
sources <- c(list.files("site_web", recursive = TRUE, full.names = TRUE),
             list.files("site_data", full.names = TRUE), "R/06_site.R")
if (!file.exists("site/index.html") ||
    any(file.mtime(sources) > file.mtime("site/index.html")))
  source("R/06_site.R", encoding = "UTF-8", local = new.env())

# --- 2. Lancement -------------------------------------------------------------
runApp(".", launch.browser = TRUE)

# --- 3. Mise en ligne sur shinyapps.io (facultatif) --------------------------
# install.packages("rsconnect") ; créer un compte sur https://www.shinyapps.io ;
# taper la commande « rsconnect::setAccountInfo(...) » donnée par le site
# DANS LA CONSOLE seulement (jamais dans un fichier du projet : c'est un
# secret), puis :
#   rsconnect::deployApp(appDir = ".", appFiles = c("app.R", "site/index.html", "site/og.png"),
#                        appName = "clean-energy-ardl")
