# La base SQL du projet, pas à pas (Linux / WSL, PostgreSQL, R)

Ce guide suit le support de cours : PostgreSQL dans le terminal Linux (`psql`,
`CREATE TABLE`, `\copy`, `SELECT`), puis R avec les packages DBI et RPostgres
(`dbConnect`, `dbListTables`, `dbReadTable`, `dbWriteTable`). Le rapport l'explique
en annexe A15. **Le classeur `data/base_projet.xlsx` reste la seule source** : la
base SQL en est une copie, vérifiée par R.

## Les huit étapes

| Étape | Où | Quoi | Commande |
|---|---|---|---|
| 1 | R | Écrire les CSV à charger | `Rscript R/08_sql.R --exporter` |
| 2 | Linux | Créer les tables | `sql/01_creer_tables.sql` |
| 3 | Linux | Les remplir (`\copy`) | `sql/02_charger.sql` |
| 4 | Linux | Contrôler la qualité | `sql/03_controles.sql` |
| 5 | R | Se connecter, lire les tables | `R/08_sql.R` |
| 6 | R | Vérifier = Excel ; ré-estimer le modèle depuis la base | `R/08_sql.R` |
| 7 | R | Écrire les résultats dans la base (`dbWriteTable`) | `R/08_sql.R` |
| 8 | R + SQL | Requêtes sur données et résultats | `sql/04_analyses.sql` |

Les étapes 2 à 4 se lancent en une fois : `bash sql/charger_base.sh`.

## 0. Une seule fois : installer PostgreSQL (terminal Ubuntu de WSL)

```bash
sudo apt update
sudo apt install postgresql postgresql-contrib
sudo service postgresql start
sudo -u postgres psql -c "ALTER USER postgres PASSWORD 'choisir_un_mot_de_passe';"
```

Le mot de passe se tape dans le terminal, **jamais dans un fichier du projet**.
Côté R (une fois) : `install.packages(c("DBI", "RPostgres"))`.

## 1. Écrire les fichiers à charger

Depuis la racine du projet (sous WSL : `cd /mnt/c/Users/<vous>/Documents/clean-energy-ardl`) :

```bash
Rscript R/08_sql.R --exporter
```

Résultat attendu : `sql/donnees/chocs.csv : 6 périodes.` (`data/base_projet.csv`
existe déjà : le script du rapport l'écrit à partir du classeur.)

## 2 à 4. Créer, remplir et contrôler la base

```bash
sudo service postgresql start      # si le serveur est arrêté
bash sql/charger_base.sh
```

Le script lance `sudo -u postgres psql` (comme dans le cours) sur les trois fichiers
SQL et copie tout ce que `psql` affiche dans `sql/sortie_psql.txt`. Résultats attendus :

- l'aperçu des 5 premiers mois (2008-07 à 2008-11) ;
- `mois_manquants = 0` ; les 16 mois Covid de 2020-03 à 2021-06.

Pour travailler à la main, comme en TD : `sudo -u postgres psql`, puis
`\i sql/01_creer_tables.sql`, `\i sql/02_charger.sql`, `\dt` (liste des tables),
`\d base_projet` (colonnes), `SELECT * FROM chocs;`, `\q` pour quitter.

## 5 à 8. Dans RStudio

```r
Sys.setenv(PGPASSWORD = rstudioapi::askForPassword("Mot de passe PostgreSQL"))
source("R/08_sql.R", encoding = "UTF-8")
```

Le script affiche chaque étape. Résultats attendus :

- `Base SQL = classeur Excel : 220 mois` ;
- le tableau des coefficients : mêmes valeurs dans les colonnes `script_rapport` et
  `base_sql` (`Mêmes 216 observations, mêmes coefficients`) ;
- les tables `effets_cumules`, `coefficients_modele` et `monte_carlo` écrites ;
- les résultats des requêtes, dont `Taux +1 point, 1 mois : -6.2` et la perte de
  617 000 $ pour +1 point dans `stress_taux`.

Il écrit les tableaux `rapport/tableaux/tab_sql_*.csv`, que l'annexe A15 du rapport
reprend. Recompiler ensuite le rapport.

## Erreurs courantes

| Message | Cause | Solution |
|---|---|---|
| `could not connect to server` / `Connection refused` | Serveur arrêté | `sudo service postgresql start` |
| `password authentication failed for user "postgres"` | Mauvais mot de passe, ou jamais défini | refaire `ALTER USER postgres PASSWORD …` (étape 0) |
| `could not open file "data/base_projet.csv"` | `psql` lancé hors de la racine du projet | `cd` vers le dossier du projet, ou passer par `bash sql/charger_base.sh` |
| `Permission denied` sur un fichier de `/home/…` | l'utilisateur `postgres` ne lit pas votre dossier personnel | travailler dans `/mnt/c/…`, ou `PG_CONNEXION="host=localhost user=postgres dbname=postgres" bash sql/charger_base.sh` (lecture par votre propre utilisateur) |
| `relation "effets_cumules" does not exist` | requêtes (b) de `04_analyses.sql` lancées avant l'étape 7 | lancer d'abord `R/08_sql.R` |

## Les fichiers

- `01_creer_tables.sql` : `DROP TABLE`, `CREATE TABLE`, types, clé primaire.
- `02_charger.sql` : `\copy … WITH (FORMAT csv, HEADER true, DELIMITER ',')`, aperçu.
- `03_controles.sql` : `COUNT`, `COUNT(DISTINCT)`, `MIN`/`MAX`, `generate_series` + `LEFT JOIN`.
- `04_analyses.sql` : `WITH`, `LAG() OVER`, `BETWEEN`, `GROUP BY`, `CORR()`, `EXP`/`LN`,
  `UNION ALL`, `CROSS JOIN`.
- `charger_base.sh` : enchaîne les étapes 2 à 4 et garde la trace dans `sortie_psql.txt`.
