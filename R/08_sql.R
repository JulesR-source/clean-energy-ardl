# =============================================================================
# 08_sql.R : LA BASE POSTGRESQL DU PROJET, VUE DEPUIS R (annexe A15)
# =============================================================================
# Ce script suit le support de cours (SQL sous Linux, puis R avec DBI et
# RPostgres). Il fait les étapes 1 et 5 à 8 du parcours ; les étapes 2 à 4 se
# font dans le terminal Linux avec psql (bash sql/charger_base.sh).
#
#   Étape 1 (R)     écrire les fichiers CSV à charger (sql/donnees/)
#   Étapes 2-4      (terminal Linux) créer les tables, \copy, contrôles
#   Étape 5 (R)     se connecter, lister et lire les tables (dbReadTable)
#   Étape 6 (R)     vérifier que la base = le classeur Excel, puis
#                   ré-estimer le modèle À PARTIR DE LA BASE SQL : mêmes
#                   coefficients que le script du rapport
#   Étape 7 (R)     écrire les résultats du modèle dans la base (dbWriteTable)
#   Étape 8 (R+SQL) interroger données et résultats en SQL (dbGetQuery),
#                   tableaux repris dans le rapport (rapport/tableaux/)
#
# Lancement depuis la racine du projet :
#   Rscript R/08_sql.R --exporter                 # étape 1 seulement
#   source("R/08_sql.R", encoding = "UTF-8")      # étapes 5 à 8 (et 1)
# Le mot de passe n'est JAMAIS écrit dans un fichier : il est lu dans la
# variable d'environnement PGPASSWORD, sinon demandé à l'écran.
# Prérequis : install.packages(c("DBI", "RPostgres")) et PostgreSQL démarré
# (sous WSL : sudo service postgresql start).
# =============================================================================

if (!file.exists("data/base_projet.xlsx") && file.exists("../data/base_projet.xlsx")) setwd("..")
suppressPackageStartupMessages(library(jsonlite))
EXPORT_SEUL <- "--exporter" %in% commandArgs(trailingOnly = TRUE)
etape <- function(n, txt) cat(sprintf("\n=== Étape %s : %s ===\n", n, txt))

# --- Étape 1 : fichiers CSV à charger -------------------------------------------
# data/base_projet.csv (copie du classeur) est déjà écrit par le script du
# rapport ; on ajoute la table des chocs.
etape(1, "fichiers CSV pour \\copy")
for (f in c("data/base_projet.csv", "site_data/multiplicateurs.csv", "site_data/coefficients.json"))
  if (!file.exists(f)) stop(f, " introuvable : lancer d'abord R/script_rapport.R")
if (!exists("CHOCS")) source("R/fonctions.R", encoding = "UTF-8")
dir.create("sql/donnees", showWarnings = FALSE)
base_csv <- read.csv("data/base_projet.csv", stringsAsFactors = FALSE)
covid <- base_csv$mois[rowSums(base_csv[, grep("_l$", names(base_csv))]) > 0]
chocs <- rbind(data.frame(debut = format(CHOCS$debut, "%Y-%m"), fin = format(CHOCS$fin, "%Y-%m"), type = CHOCS$type),
               data.frame(debut = min(covid), fin = max(covid), type = "Covid"))
write.csv(chocs, "sql/donnees/chocs.csv", row.names = FALSE)
cat("sql/donnees/chocs.csv :", nrow(chocs), "périodes. Prochaine étape, dans le terminal : bash sql/charger_base.sh\n")

if (!EXPORT_SEUL) {
  suppressPackageStartupMessages({ library(DBI); library(RPostgres) })
  tab_dir <- "rapport/tableaux"; dir.create(tab_dir, showWarnings = FALSE, recursive = TRUE)

  # --- Étape 5 : connexion et lecture (comme dans le cours) ----------------------
  etape(5, "connexion à PostgreSQL et lecture des tables")
  mot_de_passe <- Sys.getenv("PGPASSWORD")
  if (!nzchar(mot_de_passe)) mot_de_passe <-
    if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable())
      rstudioapi::askForPassword("Mot de passe PostgreSQL (utilisateur postgres)")
    else readline("Mot de passe PostgreSQL (utilisateur postgres) : ")
  con <- dbConnect(RPostgres::Postgres(),
                   dbname = Sys.getenv("PGDATABASE", "postgres"), host = Sys.getenv("PGHOST", "localhost"),
                   port = as.integer(Sys.getenv("PGPORT", "5432")), user = Sys.getenv("PGUSER", "postgres"),
                   password = mot_de_passe)
  rm(mot_de_passe)
  on.exit(dbDisconnect(con), add = TRUE)

  # Si les étapes 2-3 n'ont pas été faites dans le terminal, R les fait :
  # même fichier SQL exécuté par dbExecute(), puis dbWriteTable() à la place de \copy.
  if (!all(c("base_projet", "chocs") %in% dbListTables(con))) {
    cat("Tables absentes : création depuis R (sql/01_creer_tables.sql, puis dbWriteTable)\n")
    sql <- gsub("--[^\n]*", "", paste(readLines("sql/01_creer_tables.sql", encoding = "UTF-8"), collapse = "\n"))
    for (q in Filter(function(x) nzchar(trimws(x)), strsplit(sql, ";")[[1]])) dbExecute(con, q)
    dbWriteTable(con, "base_projet", base_csv, append = TRUE)
    dbWriteTable(con, "chocs", chocs, append = TRUE)
  }
  cat("Tables de la base :", paste(sort(dbListTables(con)), collapse = ", "), "\n")
  base_sql <- dbReadTable(con, "base_projet")                     # toute la table
  base_sql <- base_sql[order(base_sql$mois), ]; rownames(base_sql) <- NULL
  apercu <- dbGetQuery(con, "SELECT mois, clean, wti, r10, nasdaq FROM base_projet ORDER BY mois LIMIT 5")
  print(apercu)

  # --- Étape 6 : la base SQL est-elle exacte ? Et le modèle s'en sert-il ? -------
  etape(6, "vérification et ré-estimation du modèle à partir de la base")
  # (a) Identique au classeur Excel, la source de tout le projet
  excel <- lire_base_excel("data/base_projet.xlsx")                # onglet « niveaux » (R/fonctions.R)
  excel <- data.frame(mois = format(zoo::index(excel), "%Y-%m"), zoo::coredata(excel))
  stopifnot(identical(base_sql$mois, excel$mois))
  ecart_excel <- max(sapply(setdiff(names(excel), "mois"), function(v) max(abs(as.numeric(base_sql[[v]]) - excel[[v]]), na.rm = TRUE)))
  stopifnot(ecart_excel < 1e-9)
  cat(sprintf("Base SQL = classeur Excel : %d mois, écart maximal %.1e.\n", nrow(base_sql), ecart_excel))

  # (b) Modèle en différences ré-estimé avec les données LUES DANS POSTGRESQL :
  # mêmes variables et mêmes retards que le script (ARDL en différences), par
  # les moindres carrés ordinaires (lm), puis comparaison des coefficients.
  cf <- fromJSON("site_data/coefficients.json")
  num <- function(v) as.numeric(base_sql[[v]])
  dd <- data.frame(dlclean = diff(num("lclean")), dlwti = diff(num("lwti")),
                   dr10 = diff(num("r10")), dlnasdaq = diff(num("lnasdaq")))
  for (d in cf$noms_covid) dd[[d]] <- num(d)[-1]
  retard <- function(x, k) if (k == 0) x else c(rep(NA, k), head(x, -k))
  noms_ref <- setdiff(names(cf$differences$coefficients), "(Intercept)")
  X <- data.frame(dlclean = dd$dlclean)
  for (n in noms_ref) {                                             # « L(dr10, 2) » = dr10 décalé de 2 mois
    v <- sub("^L\\(([^,]+),.*$", "\\1", n); k <- if (grepl("^L\\(", n)) as.integer(sub("^.*,\\s*([0-9]+)\\)$", "\\1", n)) else 0L
    X[[n]] <- retard(dd[[v]], k)
  }
  for (d in cf$noms_covid) X[[d]] <- dd[[d]]
  X <- X[stats::complete.cases(X), ]
  fit <- lm(dlclean ~ ., data = X)
  b_sql <- coef(fit); names(b_sql) <- gsub("`", "", names(b_sql))   # lm() entoure de ` les noms comme « L(dr10, 1) »
  b_sql <- b_sql[c("(Intercept)", noms_ref)]
  b_ref <- unlist(cf$differences$coefficients)[names(b_sql)]
  comparaison <- data.frame(terme = names(b_sql), script_rapport = round(b_ref, 4),
                            base_sql = round(b_sql, 4), ecart = signif(abs(b_sql - b_ref), 2))
  print(comparaison, row.names = FALSE)
  stopifnot(nrow(X) == cf$differences$n_obs, max(abs(b_sql - b_ref)) < 1e-6)
  cat(sprintf("Mêmes %d observations, mêmes coefficients (écart maximal %.1e).\n", nrow(X), max(abs(b_sql - b_ref))))
  write.csv(comparaison, file.path(tab_dir, "tab_sql_coefficients.csv"), row.names = FALSE)

  # --- Étape 7 : écrire les résultats du modèle dans la base ---------------------
  etape(7, "écriture des résultats dans PostgreSQL (dbWriteTable)")
  effets <- read.csv("site_data/multiplicateurs.csv")
  effets <- effets[, c("h", grep("^m_", names(effets), value = TRUE))]
  dbWriteTable(con, "effets_cumules", effets, overwrite = TRUE)
  dbWriteTable(con, "coefficients_modele", comparaison[, c("terme", "base_sql")], overwrite = TRUE)
  if (file.exists("site_data/monte_carlo.json")) {
    mc <- fromJSON("site_data/monte_carlo.json")
    mc_long <- do.call(rbind, lapply(c("historique", "fige"), function(v) {
      q <- mc[[v]]                                                  # 101 quantiles × 25 horizons
      data.frame(variante = v, h = rep(mc$h, each = nrow(q)), probabilite = rep(mc$probs, times = ncol(q)), log_cumule = as.vector(q))
    }))
    dbWriteTable(con, "monte_carlo", mc_long, overwrite = TRUE)
  }
  cat("Tables écrites :", paste(setdiff(sort(dbListTables(con)), c("base_projet", "chocs")), collapse = ", "), "\n")

  # --- Étape 8 : requêtes SQL (sql/03_controles.sql et sql/04_analyses.sql) -------
  etape(8, "requêtes SQL sur les données et les résultats")
  lire_requetes <- function(fichier) {                              # découpe aux lignes « -- nom : … »
    txt <- readLines(fichier, encoding = "UTF-8"); d <- grep("^-- nom : ", txt)
    setNames(lapply(seq_along(d), function(k) {
      fin <- if (k < length(d)) d[k + 1] - 1 else length(txt)
      paste(gsub("--.*$", "", txt[d[k]:fin]), collapse = "\n") }), sub("^-- nom : ", "", txt[d]))
  }
  requetes <- c(lire_requetes("sql/03_controles.sql"), lire_requetes("sql/04_analyses.sql"))
  res <- lapply(requetes, function(q) dbGetQuery(con, q))
  for (n in names(res)) { cat("\n--", n, "\n"); print(res[[n]], row.names = FALSE) }
  stopifnot(res$mois_manquants$mois_manquants == 0, res$controles$lignes == res$controles$mois_distincts,
            nrow(res$covid) == length(cf$noms_covid),
            abs(res$effets_cles$effet_pct[2] - round((exp(effets$m_r10[effets$h == 1]) - 1) * 100, 1)) < 1e-9)
  for (n in c("controles", "mois_manquants", "variations_par_periode", "correlations", "effets_cles", "stress_taux", "monte_carlo"))
    write.csv(res[[n]], file.path(tab_dir, paste0("tab_sql_", n, ".csv")), row.names = FALSE)
  write.csv(apercu, file.path(tab_dir, "tab_sql_apercu.csv"), row.names = FALSE)
  cat("\nBase PostgreSQL vérifiée ; tableaux écrits dans rapport/tableaux/tab_sql_*.csv (annexe A15).\n")
}
