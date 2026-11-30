# =============================================================================
# R/02_stockage.R : tableau de bord, étape 2 (partie 4.2)
# Ajoute les nouveaux mois à la base historique data/base.csv.
# Les mois déjà présents ne changent que si la source les a révisés (FRED
# révise parfois) : chaque révision est consignée dans data/revisions.csv.
# Responsable : Jules
# =============================================================================
source("R/fonctions.R", encoding = "UTF-8")
noms <- SERIES_PROJET$nom

# Première exécution : la base historique part du CLASSEUR EXCEL du rapport
# (onglet « niveaux »), source de tout le projet. Elle s'allonge ensuite d'un
# mois à chaque mise à jour ; le classeur du rapport, lui, reste figé.
if (!file.exists("data/base.csv")) {
  b0 <- lire_base_excel("data/base_projet.xlsx")
  write.csv(data.frame(mois = format(zoo::index(b0), "%Y-%m"), zoo::coredata(b0)),
            "data/base.csv", row.names = FALSE)
}
hist <- read.csv("data/base.csv", stringsAsFactors = FALSE)

if (file.exists("data/base_nouvelle.csv")) {
  nouv <- read.csv("data/base_nouvelle.csv", stringsAsFactors = FALSE)
  communs <- intersect(hist$mois, nouv$mois)
  # Repérer les révisions sur les mois communs (écart relatif > 1e-6)
  rev <- do.call(rbind, lapply(noms, function(v) {
    a <- hist[match(communs, hist$mois), v]; n <- nouv[match(communs, nouv$mois), v]
    k <- which(abs(n - a) > 1e-6 * pmax(1, abs(a)))
    if (length(k) == 0) return(NULL)
    data.frame(date_detection = format(Sys.Date()), mois = communs[k], variable = v,
               ancienne = a[k], nouvelle = n[k])
  }))
  if (!is.null(rev)) {
    if (file.exists("data/revisions.csv"))
      rev <- rbind(read.csv("data/revisions.csv", stringsAsFactors = FALSE), rev)
    write.csv(rev, "data/revisions.csv", row.names = FALSE)
    message(nrow(rev), " révision(s) consignée(s) dans data/revisions.csv")
  }
  # La nouvelle base (révisions comprises) devient la base historique
  ajout <- setdiff(nouv$mois, hist$mois)
  write.csv(nouv[, c("mois", noms)], "data/base.csv", row.names = FALSE)
  cat("Stockage :", length(ajout), "nouveau(x) mois ajouté(s)\n")
} else cat("Stockage : pas de nouvelles données, base inchangée\n")
