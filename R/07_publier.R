# =============================================================================
# 07_publier.R : PRÉPARE LE DOSSIER docs/ POUR GITHUB PAGES ET NETLIFY
# =============================================================================
# À lancer APRÈS la compilation finale du rapport (bouton Render sur
# rapport/rapport.qmd : PDF et version web), depuis la racine du projet :
#   source("R/07_publier.R", encoding = "UTF-8")
# Il remplit docs/, que GitHub Pages publie (Settings > Pages > Deploy from a
# branch > main, dossier /docs) à l'adresse https://<compte>.github.io/<dépôt>/ :
#   docs/index.html               version web du rapport (+ figures et styles)
#   docs/rapport.html             la même page (lien utilisé par le site)
#   docs/rapport.pdf              le rapport (PDF)
#   docs/site/                    site et simulateur de chocs (annexe A11)
#   docs/tableau-de-bord/         tableau de bord mensuel (annexe A6)
#   docs/_redirects               Netlify : l'adresse racine ouvre le site
# Netlify ne fait pas tourner R : il sert docs/ tel quel. Deux façons :
#   (a) relier le dépôt GitHub à Netlify : netlify.toml (racine du projet)
#       indique le dossier à publier (docs) ; aucune commande de construction ;
#   (b) sans GitHub : glisser le dossier docs/ sur https://app.netlify.com/drop
# Rien n'est téléchargé : le tableau de bord est refait sur les données du
# rapport, sans R/01_collecte.R. data/base_projet.xlsx n'est jamais modifié.
# =============================================================================

if (!file.exists("rapport/rapport.pdf") || !file.exists("rapport/rapport.html"))
  stop("Compiler d'abord le rapport (PDF et version web) : bouton Render sur rapport/rapport.qmd")
unlink("docs", recursive = TRUE)                       # on repart d'un dossier propre
dir.create("docs/site", recursive = TRUE)
dir.create("docs/tableau-de-bord", recursive = TRUE)

# --- 1. Rapport : PDF et version web (la page, ses figures et ses styles) ----
file.copy("rapport/rapport.pdf", "docs/rapport.pdf")
file.copy("rapport/rapport.html", "docs/index.html")
file.copy("rapport/rapport.html", "docs/rapport.html")
for (d in c("rapport/rapport_files", "rapport/figures", "rapport/mise-en-page"))
  if (dir.exists(d)) file.copy(d, "docs", recursive = TRUE)

# --- 2. Site : reconstruit à partir de site_data/ -----------------------------
source("R/06_site.R", encoding = "UTF-8")
file.copy(c("site/index.html", "site/og.png"), "docs/site")

# --- 3. Tableau de bord : chaîne 02 à 05 sur les données du rapport ----------
for (f in c("02_stockage", "03_modele", "04_controles", "05_signal"))
  source(file.path("R", paste0(f, ".R")), encoding = "UTF-8", local = new.env())
MOIS_ <- c("janvier", "février", "mars", "avril", "mai", "juin", "juillet", "août",
           "septembre", "octobre", "novembre", "décembre")
der_ <- tail(read.csv("data/base.csv", stringsAsFactors = FALSE)$mois, 1)   # "AAAA-MM"
writeLines(c(paste0("données du rapport jusqu'en ", MOIS_[as.integer(substr(der_, 6, 7))], " ",
                    substr(der_, 1, 4), ", publication manuelle sans collecte automatique"),
             format(Sys.Date(), "%d/%m/%Y")), "data/maj_statut.txt")
# Une seule page HTML autonome (images, styles et scripts inclus)
if (requireNamespace("quarto", quietly = TRUE)) {
  quarto::quarto_render("dashboard/index.qmd", metadata = list(`embed-resources` = TRUE),
                        as_job = FALSE)
} else if (system2("quarto", c("render", "dashboard/index.qmd", "-M", "embed-resources:true")) != 0)
  stop("Quarto introuvable : installer le package quarto (install.packages(\"quarto\"))")
file.copy("dashboard/index.html", "docs/tableau-de-bord/index.html")

file.create("docs/.nojekyll")                          # GitHub Pages : fichiers servis tels quels
# Netlify : la racine du site publié ouvre le site (le rapport web reste à
# /rapport.html et à /index.html) ; « ! » force la règle malgré docs/index.html
writeLines("/    /site/    302!", "docs/_redirects")
cat("docs/ est prêt. Le pousser sur GitHub (commit + push), puis vérifier les pages :\n",
    "  rapport : https://<compte>.github.io/<dépôt>/\n",
    "  site : https://<compte>.github.io/<dépôt>/site/\n",
    "  tableau de bord : https://<compte>.github.io/<dépôt>/tableau-de-bord/\n",
    "Netlify : relier le dépôt (netlify.toml) ou glisser docs/ sur https://app.netlify.com/drop\n")
