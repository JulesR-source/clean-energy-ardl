# =============================================================================
# 09_composition_icln.R : COMPOSITION DE L'ETF ICLN (site, section « L'ETF ICLN »)
# =============================================================================
# Facultatif. La composition d'ICLN ne sert pas au modèle (qui n'utilise que le
# cours mensuel, dans data/base_projet.xlsx) : elle aide seulement à comprendre
# ce que l'on mesure. site_data/composition_icln.json a été relevé sur le site
# d'iShares le 27 novembre 2026. Ce script le refait à partir du fichier des
# positions publié chaque jour par iShares :
#   - les 15 premières lignes (nom, pays, secteur, poids) ;
#   - la répartition par pays et par secteur, calculée sur toutes les actions
#     (secteurs GICS, plus larges que les sous-industries de la page du fonds).
# Les descriptions courtes d'activité déjà présentes sont conservées.
# Lancement : source("R/09_composition_icln.R", encoding = "UTF-8"), puis
# source("R/06_site.R", encoding = "UTF-8").
# =============================================================================

suppressPackageStartupMessages(library(jsonlite))
URL_POSITIONS <- "https://www.ishares.com/us/products/239738/ishares-global-clean-energy-etf/latest-holdings.csv"

lire_positions_ishares <- function(fichier) {
  x <- readLines(fichier, encoding = "UTF-8", warn = FALSE)
  date_txt <- sub('^Fund Holdings as of,"?([^"]+)"?.*$', "\\1", grep("^Fund Holdings as of", x, value = TRUE)[1])
  date_pos <- as.Date(date_txt, format = "%b %d, %Y")
  debut <- grep("^Ticker,", x)[1]
  fin <- which(!nzchar(trimws(x)) & seq_along(x) > debut)[1]
  if (is.na(fin)) fin <- length(x) + 1
  t <- read.csv(text = paste(x[debut:(fin - 1)], collapse = "\n"), stringsAsFactors = FALSE, check.names = FALSE)
  t$poids <- as.numeric(gsub(",", "", t[["Weight (%)"]]))
  list(date = date_pos, actions = t[t[["Asset Class"]] == "Equity" & !is.na(t$poids), ])
}

PAYS_FR <- c("United States" = "États-Unis", "China" = "Chine", "Brazil" = "Brésil", "Spain" = "Espagne",
             "India" = "Inde", "Denmark" = "Danemark", "Israel" = "Israël", "Portugal" = "Portugal",
             "Japan" = "Japon", "Germany" = "Allemagne", "Korea (South)" = "Corée du Sud",
             "Canada" = "Canada", "France" = "France", "Italy" = "Italie", "United Kingdom" = "Royaume-Uni",
             "Chile" = "Chili", "Taiwan" = "Taïwan", "New Zealand" = "Nouvelle-Zélande", "Austria" = "Autriche",
             "Switzerland" = "Suisse", "Hong Kong" = "Hong Kong", "Belgium" = "Belgique", "Sweden" = "Suède",
             "Norway" = "Norvège", "Netherlands" = "Pays-Bas", "Australia" = "Australie")
SECTEUR_FR <- c("Utilities" = "Services aux collectivités", "Information Technology" = "Technologies de l'information",
                "Industrials" = "Industrie", "Energy" = "Énergie", "Materials" = "Matériaux")
GROUPE <- c("Utilities" = "producteurs", "Information Technology" = "equipement", "Industrials" = "equipement")
traduire <- function(x, dico) ifelse(x %in% names(dico), dico[x], x)

mettre_a_jour_composition <- function(fichier = NULL, sortie = "site_data/composition_icln.json") {
  if (is.null(fichier)) { fichier <- tempfile(fileext = ".csv"); download.file(URL_POSITIONS, fichier, quiet = TRUE) }
  p <- lire_positions_ishares(fichier); a <- p$actions
  ancien <- if (file.exists(sortie)) fromJSON(sortie) else list(positions = data.frame(ticker = character(), activite = character()))
  a <- a[order(-a$poids), ]
  top <- head(a, 15)
  positions <- data.frame(ticker = top$Ticker, nom = tools::toTitleCase(tolower(top$Name)),
                          pays = traduire(top$Location, PAYS_FR), secteur = traduire(top$Sector, SECTEUR_FR),
                          activite = ancien$positions$activite[match(top$Ticker, ancien$positions$ticker)],
                          poids = round(top$poids, 2))
  positions$activite[is.na(positions$activite)] <- ""
  agreger <- function(cle) { s <- sort(tapply(a$poids, cle, sum), decreasing = TRUE); round(s, 2) }
  sp <- agreger(a$Location); ss <- agreger(a$Sector)
  pays <- data.frame(pays = traduire(names(sp), PAYS_FR), poids = as.numeric(sp))
  if (nrow(pays) > 11) pays <- rbind(pays[1:11, ], data.frame(pays = "Autres", poids = round(sum(pays$poids[-(1:11)]), 2)))
  sortie_l <- list(
    source = "iShares (BlackRock), fichier des positions du fonds ICLN", url_page = "https://www.ishares.com/us/products/239738/icln",
    url_positions = URL_POSITIONS, positions_au = format(p$date), repartition_au = format(p$date), releve_le = format(Sys.Date()),
    nb_lignes = nrow(a), actif_net_dollars = ancien$actif_net_dollars, lancement = "2008-06-24",
    indice = "S&P Global Clean Energy Transition Index (Net)",
    note = paste0("Calculé par R/09_composition_icln.R le ", format(Sys.Date()), " à partir du fichier des positions d'iShares (au ",
                  format(p$date), ") : répartitions sur les ", nrow(a), " actions, secteurs GICS. Actif net : valeur du relevé précédent."),
    historique_indice = ancien$historique_indice, positions = positions,
    secteurs = data.frame(libelle = traduire(names(ss), SECTEUR_FR), poids = as.numeric(ss),
                          groupe = ifelse(names(ss) %in% names(GROUPE), GROUPE[names(ss)], "autre")),
    pays = pays)
  writeLines(toJSON(sortie_l, auto_unbox = TRUE, pretty = TRUE, dataframe = "rows"), sortie, useBytes = TRUE)
  cat("Composition d'ICLN au", format(p$date), ":", nrow(a), "actions ; 15 premières =", round(sum(top$poids), 1), "%\n")
  invisible(sortie_l)
}

if (sys.nframe() == 0 || identical(environment(), globalenv())) mettre_a_jour_composition()
