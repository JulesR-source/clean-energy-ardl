# clean-energy-ardl

Projet d'économétrie des séries temporelles (M1 FRD, Université Catholique de Lille) :
**Les actions des énergies propres face aux chocs pétroliers et aux chocs de taux.**
Analyse ARDL de l'ETF ICLN (indice S&P Global Clean Energy) expliqué par le pétrole WTI,
le taux du Trésor à 10 ans et le Nasdaq, de juillet 2008 au dernier mois complet.

**Résultat principal.** Le test aux bornes de Pesaran, Shin et Smith (2001) ne trouve pas
de relation de long terme au seuil de 5 %. Le modèle interprété est donc le **modèle ARDL
en différences** : il mesure les effets de court terme des chocs (jusqu'à 24 mois), pas un
équilibre. La stabilité (fenêtre glissante, test de rupture supF) et la prévision hors
échantillon portent aussi sur ce modèle (annexes A3 et A5). Le modèle en niveau ne sert
qu'au test aux bornes et à des mesures descriptives (annexe A4 du rapport).

## En ligne

| Support | Adresse |
|---|---|
| Rapport (version web) | https://julesr-source.github.io/clean-energy-ardl/ |
| Rapport (PDF) | https://julesr-source.github.io/clean-energy-ardl/rapport.pdf |
| Site et simulateur de chocs | https://julesr-source.github.io/clean-energy-ardl/site/ |
| Simulation Monte-Carlo (site) | https://julesr-source.github.io/clean-energy-ardl/site/#monte-carlo |
| Tableau de bord mensuel | https://julesr-source.github.io/clean-energy-ardl/tableau-de-bord/ |

## Lancer le projet (dans RStudio)

1. Ouvrir `clean-energy-ardl.Rproj` (le répertoire de travail devient la racine du projet).
2. Ouvrir `R/script_rapport.R` et cliquer sur **Source**. Le script :
   - installe les packages manquants ;
   - relit le classeur `data/base_projet.xlsx` (onglet `niveaux`) ;
   - crée les figures dans `rapport/figures/`, les tableaux dans `rapport/tableaux/`,
     les exports du site dans `site_data/` et `data/coefficients_rapport.json`.
3. **Tout le projet part du classeur Excel `data/base_projet.xlsx`. Ne jamais le modifier
   à la main.** `RAFRAICHIR_DONNEES <- TRUE` (en haut du script) retélécharge les données
   (Yahoo Finance et FRED, sans clé) et réécrit le classeur : les chiffres du rapport
   changeraient, donc pas avant l'envoi.
4. Les calculs longs (fenêtres Covid, balayage des périodes, robustesse, fenêtre glissante,
   bootstrap) sont mis en cache dans `data/*.rds`. `RECALCULER <- TRUE` les refait
   (quelques minutes), puis on remet `FALSE`.
5. Prolongements (annexes A12 à A14), à lancer une fois, après l'étape 2 :
   `R/nardl_asymetrie.R`, `R/granger.R` puis `R/mc_bounds_test.R` (le plus long). Leurs
   résultats (`data/asymetrie.rds`, `data/granger.rds`, `mc/resultats_mc.rds`) sont relus
   par le rapport.
6. Rapport : `quarto render rapport/rapport.qmd` (PDF et HTML), ou bouton **Render**.
   Le rapport relance le script : il faut que l'étape 2 passe sans erreur.

## Le rapport : mise en page

- **Quarto 1.6 ou plus récent** (Typst est fourni avec Quarto : rien d'autre à installer).
  Version finale compilée avec R 4.6.1, le package ARDL 0.2.5 et Quarto 1.10.
- PDF seul : `quarto render rapport/rapport.qmd --to typst` (environ 20 secondes).
  Version web : `quarto render rapport/rapport.qmd --to html`. Les deux : bouton **Render**.
- Le PDF est en deux colonnes, texte entièrement en noir (gabarit `rapport/mise-en-page/typst-template.typ`) ;
  le corps (parties 1 à 7) tient en 7 pages, hors références et annexes. L'étiquette
  `` `#metadata("fin du corps") <fin-corps>`{=typst} ``, placée après la conclusion, sépare
  le sommaire en deux colonnes : ne pas la déplacer.
- Liens : en haut de `rapport.qmd` (`LIEN_SITE`, `LIEN_TDB`, `LIEN_DEPOT`, `LIEN_WEB`). Le QR
  code du site (annexe A11) suit `LIEN_SITE` : il est refait à chaque compilation.
- Noms des auteurs : liste `author:` en haut de `rapport.qmd`.
- Renvois : dans le texte, `[annexe A15](#sec-a12)[]{#t-a12}` ; sous le titre de l'annexe,
  la ligne de retour entre `::: retour` et `:::`.
- Encadrés : `::: {.encadre titre="..."}`, ajouter `flottant="oui"` pour qu'il se place en
  haut ou en bas de colonne ; notes sous un tableau : `::: {.note-tableau}`.
- Après toute modification, vérifier dans le PDF que le corps ne dépasse pas la page 10
  (le sommaire de la page 1 l'indique) et qu'aucun tableau ne déborde de sa colonne.

## Tableau de bord mensuel

Chaîne `R/01_collecte.R` à `R/05_signal.R`, puis `quarto render dashboard/index.qmd`.
**Publié à la main le 23 novembre 2026**, sur les données du rapport (sans `01_collecte.R`) ;
`R/07_publier.R` refait cette version pour GitHub Pages. La mise à jour automatique
(`.github/workflows/mensuel.yml`) est prête mais **non activée** : elle ne se lance qu'à la
main, depuis l'onglet Actions ; pour la lancer chaque mois, retirer les `#` devant `schedule`.

| Étape | Ce qu'elle fait | Fichiers écrits dans `data/` |
|---|---|---|
| `01_collecte.R` | Télécharge les 4 séries (internet nécessaire) | `base_nouvelle.csv`, `maj_statut.txt` |
| `02_stockage.R` | Allonge la base historique (part du classeur la première fois) | `base.csv`, `revisions.csv` |
| `03_modele.R` | Réestime le modèle en différences, garde les effets à 12 mois | `modele_mois.rds`, `coefficients_historique.csv`, `controle_ordre.txt` |
| `04_controles.R` | Refait le test aux bornes et les diagnostics | `controles_dernier.csv`, `controles.csv` |
| `05_signal.R` | Décompose la variation du mois avec les coefficients figés du rapport | `suivi.csv`, `decomposition.csv` |

Sans relation de long terme, le tableau de bord ne donne **pas** d'écart à un équilibre ni
de signal de sur- ou sous-évaluation : il montre la variation d'ICLN expliquée par le
modèle, la part de chaque facteur, la surprise du mois et l'état des contrôles.

## Site et simulateur de chocs

Le site est un site statique construit **par R** : ses sources (page, styles, calculs
du simulateur en JavaScript, polices) sont dans `site_web/` ; `R/06_site.R`, lancé à la
fin de `R/script_rapport.R`, y place les données de `site_data/` et écrit
`site/index.html`, **un seul fichier tout intégré** (environ 450 Ko) qui s'ouvre d'un
double-clic, plus l'image de partage `site/og.png` (dessinée avec R). Aucun chiffre du
site n'est tapé à la main.

Sections : accueil, le projet en bref (trois canaux, démarche), **l'ETF ICLN (composition)**,
données, résultats, simulateur de chocs, stress test de taux, **simulation Monte-Carlo**,
rejouer 2022, fiabilité, réponse à la question, méthode (chaîne du projet, lexique).
La composition d'ICLN (`site_data/composition_icln.json`) est un relevé daté du site
d'iShares ; `R/09_composition_icln.R` la met à jour depuis le fichier des positions. Chaque section a un bloc
repliable « Voir le code R », extrait automatiquement du script.

- **En R** : `source("R/app_site.R", encoding = "UTF-8")` ouvre le site dans une
  application Shiny (`app.R`), publiable sur shinyapps.io. Ne pas supprimer
  `R/_disable_autoload.R` : il empêche Shiny de lancer tous les scripts de `R/`.
- **Monte-Carlo en direct** : `shiny::runApp("R/app_monte_carlo.R")` refait les
  10 000 simulations dans R (bloc 7.6 du script, fonction `simuler_icln_mc()`).
- **Vérification** (facultatif, Node.js et Playwright) : `node site/verifier_site.js`
  relit les chiffres affichés (`site/verifications.csv`, annexe A11) et rejoue les
  10 cas de test du simulateur (`site/recette_10_cas.csv`).

## Base PostgreSQL (support de cours, SQL sous Linux/WSL)

Les données sont aussi rangées dans PostgreSQL, interrogées en SQL sous Linux, puis
relues par R, comme dans le cours. Le classeur Excel reste la source : la base SQL en
est une copie vérifiée. Huit étapes, expliquées dans l'annexe A15 du rapport et, pas à
pas avec les résultats attendus et les erreurs courantes, dans **`sql/LISEZMOI_SQL.md`**.

```bash
sudo service postgresql start                 # WSL / Linux
Rscript R/08_sql.R --exporter                 # étape 1 : CSV à charger
bash sql/charger_base.sh                      # étapes 2-4 : CREATE TABLE, \copy, contrôles
```

Puis dans RStudio : `source("R/08_sql.R", encoding = "UTF-8")` (étapes 5-8) : connexion
DBI/RPostgres, vérification contre le classeur, **ré-estimation du modèle à partir de la
base (mêmes coefficients)**, écriture des résultats avec `dbWriteTable()`, requêtes SQL.
Le mot de passe est lu dans `PGPASSWORD` ou demandé à l'écran : jamais écrit dans un fichier.

| Fichier | Rôle |
|---|---|
| `sql/01_creer_tables.sql` | Tables `base_projet` (220 mois) et `chocs` |
| `sql/02_charger.sql` | `\copy … WITH (FORMAT csv, HEADER true)` et aperçu |
| `sql/03_controles.sql` | Doublons, valeurs vides, mois manquants (`generate_series`), mois Covid |
| `sql/04_analyses.sql` | Variations pendant les chocs (`LAG`), corrélations (`CORR`), effets, stress test, Monte-Carlo |
| `sql/charger_base.sh` | Étapes 2-4 avec `psql` ; trace dans `sql/sortie_psql.txt` |
| `R/08_sql.R` | Étapes 1 et 5-8 ; tableaux `rapport/tableaux/tab_sql_*.csv` (annexe A15) |

## Publication : GitHub Pages et Netlify

Après la compilation finale du rapport, `source("R/07_publier.R")` remplit `docs/` :
version web du rapport, PDF, site et tableau de bord.

- **GitHub Pages** : Settings > Pages > Deploy from a branch > `main`, dossier `/docs`.
- **Netlify** (ne fait pas tourner R : il sert `docs/` tel quel) : relier le dépôt GitHub
  (Add new site > Import an existing project) ; `netlify.toml` indique le dossier `docs`
  et ouvre le site à l'adresse racine. Sans GitHub : glisser le dossier `docs/` sur
  https://app.netlify.com/drop (le fichier `docs/_redirects` fait la même redirection).
- Liens du site (rapport, dépôt, tableau de bord) et noms des auteurs :
  `site_data/liens.json`, puis relancer `R/06_site.R`.

## Organisation

| Dossier ou fichier | Contenu |
|---|---|
| `R/fonctions.R` | Fonctions communes (données, graphiques, robustesse, prévision, décomposition mensuelle) |
| `R/fonctions_econometrie.R` | Stationnarité, diagnostics, CUSUM, écarts-types robustes, effets cumulés, bootstrap |
| `R/script_rapport.R` | Script de référence : données, graphiques, économétrie, chocs en dollars, robustesse, exports |
| `R/01_collecte.R` … `R/05_signal.R` | Chaîne du tableau de bord mensuel |
| `data/` | Classeur Excel source, copie CSV, coefficients du rapport, caches `.rds`, fichiers du tableau de bord |
| `site_data/` | Exports lus par le site, décrits dans `site_data/LISEZMOI.md` |
| `rapport/rapport.qmd` | Le rapport (texte, appels au script R, annexes) |
| `rapport/mise-en-page/` | Mise en page du PDF (Typst, texte en noir), encadrés, typographie française, style de la version web |
| `dashboard/index.qmd` | Le tableau de bord (2 pages : « Le mois », « Contrôles et méthode ») |
| `.github/workflows/mensuel.yml` | Mise à jour mensuelle, prête mais non activée (lancement à la main) |
| `site_web/`, `R/06_site.R`, `site/` | Site : sources, construction par R, page autonome et vérification |
| `app.R`, `R/app_site.R`, `R/app_monte_carlo.R` | Applications Shiny : le site servi par R, la simulation Monte-Carlo en direct |
| `sql/`, `R/08_sql.R` | Base PostgreSQL (support de cours) et lecture depuis R |
| `netlify.toml` | Publication de `docs/` sur Netlify |
| `R/07_publier.R`, `docs/` | Version publiée (rapport web et PDF, site, tableau de bord), servie telle quelle par GitHub Pages ou Netlify |
| `R/mc_bounds_test.R`, `mc/` | Étude Monte-Carlo du test aux bornes (annexe A12) : `source("R/mc_bounds_test.R")`, environ 15 minutes sur 8 cœurs |
| `R/nardl_asymetrie.R` | Asymétrie des chocs : NARDL et modèle en différences (annexe A13) → `data/asymetrie.rds` |
| `R/granger.R` | Causalité de Granger dans un VAR en différences (annexe A14) → `data/granger.rds` |
| `R/09_composition_icln.R` | Mise à jour de la composition d'ICLN affichée par le site |

## Reproductibilité

- Pour activer la mise à jour mensuelle sur GitHub Actions (étape `setup-renv`), figer
  d'abord les versions des packages : `renv::init()` puis `renv::snapshot()` (crée `renv.lock`).
- Versions de R et des packages utilisées : `data/sessionInfo.txt`, écrit à la fin du script.
- Graine des simulations : 2026.
- Aucun mot de passe dans le dépôt.

## Avertissement

Projet pédagogique : ce n'est pas un conseil en investissement.
