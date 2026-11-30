# app.R : application Shiny qui sert le site du projet (construit par
# R/06_site.R). Lancer depuis RStudio avec R/app_site.R, qui reconstruit
# d'abord le site si besoin ; c'est aussi le fichier mis en ligne sur
# shinyapps.io (voir R/app_site.R, partie 3).
library(shiny)
addResourcePath("site", normalizePath("site"))

ui <- navbarPage(
  title = "Projet ARDL : énergies propres face aux chocs", id = "onglet",
  header = tags$style(HTML("
    body { padding-top: 0; } .navbar { margin-bottom: 0; }
    .cadre-site { position: absolute; top: 51px; left: 0; right: 0; bottom: 0; }
    .cadre-site iframe { width: 100%; height: 100%; border: 0; }")),
  tabPanel("Le site", div(class = "cadre-site",
    tags$iframe(src = "site/index.html", title = "Site du projet ARDL"))),
  tabPanel("Monte-Carlo en direct (R)",
    if (file.exists("R/app_monte_carlo.R"))
      tags$p(style = "padding: 30px; max-width: 760px;",
        "L'application Monte-Carlo est une application Shiny à part : ",
        tags$code('shiny::runApp("R/app_monte_carlo.R")'), ". Elle refait les 10 000 ",
        "simulations dans R avec vos réglages (nombre de tirages, longueur des blocs, ",
        "surprises tirées ou gaussiennes), rejoue 2022 et calcule la valeur à risque.")
    else tags$p("R/app_monte_carlo.R absent.")))
server <- function(input, output, session) {}
shinyApp(ui, server)

