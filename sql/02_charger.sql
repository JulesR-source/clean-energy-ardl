-- =============================================================================
-- ÉTAPE 3 : REMPLIR LES TABLES AVEC \copy (sql/02_charger.sql)
-- =============================================================================
-- \copy est une commande de psql (pas du SQL standard) : elle lit un fichier
-- CSV SUR VOTRE ORDINATEUR et l'envoie dans une table. Mêmes options que dans
-- le cours :
--   FORMAT csv     : fichier à valeurs séparées ;
--   HEADER true    : la première ligne contient les noms de colonnes ;
--   DELIMITER ','  : séparateur virgule ;
--   NULL 'NA'      : « NA » (valeur manquante de R) devient NULL en SQL.
-- Les chemins sont relatifs : lancer psql depuis la RACINE du projet
-- (bash sql/charger_base.sh le fait). Sous WSL, le projet est par exemple dans
-- /mnt/c/Users/<vous>/Documents/clean-energy-ardl.
-- data/base_projet.csv est écrit par R/script_rapport.R à partir du classeur ;
-- sql/donnees/chocs.csv par R/08_sql.R --exporter.
-- =============================================================================

-- nom : copier
\copy base_projet FROM 'data/base_projet.csv' WITH (FORMAT csv, HEADER true, DELIMITER ',', NULL 'NA');
\copy chocs FROM 'sql/donnees/chocs.csv' WITH (FORMAT csv, HEADER true, DELIMITER ',');

-- nom : apercu
-- Premier contrôle, comme dans le cours : les cinq premières lignes.
-- ORDER BY trie, LIMIT garde les n premières lignes.
SELECT mois, ROUND(clean, 2) AS icln, wti AS petrole, r10 AS taux_10ans, ROUND(nasdaq, 0) AS nasdaq
FROM base_projet ORDER BY mois LIMIT 5;

-- nom : chocs
SELECT * FROM chocs ORDER BY debut;
