-- =============================================================================
-- ÉTAPE 4 : CONTRÔLER LA QUALITÉ DES DONNÉES EN SQL (sql/03_controles.sql)
-- =============================================================================
-- Avant toute économétrie, on vérifie la base : pas de mois manquant, pas de
-- doublon, pas de valeur vide, des valeurs plausibles. Ces contrôles se
-- lancent dans psql (\i sql/03_controles.sql) ou depuis R (R/08_sql.R).
-- Chaque requête commence par « -- nom : … » : R s'en sert pour les retrouver.
-- =============================================================================

-- nom : controles
-- COUNT(*) compte les lignes ; COUNT(DISTINCT mois) les mois différents ;
-- COUNT(colonne) ne compte pas les NULL, d'où le nombre de valeurs vides par
-- différence ; MIN et MAX donnent la période et les valeurs extrêmes.
SELECT COUNT(*)                         AS lignes,
       COUNT(DISTINCT mois)             AS mois_distincts,
       MIN(mois)                        AS premier_mois,
       MAX(mois)                        AS dernier_mois,
       COUNT(*) - COUNT(clean)          AS icln_vides,
       COUNT(*) - COUNT(wti)            AS petrole_vides,
       COUNT(*) - COUNT(r10)            AS taux_vides,
       COUNT(*) - COUNT(nasdaq)         AS nasdaq_vides,
       ROUND(MIN(clean), 2)             AS icln_min,
       ROUND(MAX(clean), 2)             AS icln_max,
       ROUND(MIN(r10), 2)               AS taux_min,
       ROUND(MAX(r10), 2)               AS taux_max
FROM base_projet;

-- nom : mois_manquants
-- Y a-t-il un trou dans la série ? generate_series() fabrique tous les mois
-- de la période ; LEFT JOIN garde ceux qui n'ont pas de ligne dans la base.
-- Résultat attendu : 0 mois manquant.
WITH tous_les_mois AS (
  SELECT TO_CHAR(m, 'YYYY-MM') AS mois
  FROM generate_series((SELECT MIN(mois) || '-01' FROM base_projet)::date,
                       (SELECT MAX(mois) || '-01' FROM base_projet)::date,
                       INTERVAL '1 month') AS m
)
SELECT COUNT(*) AS mois_manquants
FROM tous_les_mois t LEFT JOIN base_projet b ON b.mois = t.mois
WHERE b.mois IS NULL;

-- nom : covid
-- Les 16 indicatrices Covid : chacune doit valoir 1 un seul mois.
-- SUM() additionne ; la somme des 16 colonnes vaut 1 pour un mois Covid.
SELECT mois, ROUND(clean, 2) AS icln
FROM base_projet
WHERE c2020m03_l + c2020m04_l + c2020m05_l + c2020m06_l + c2020m07_l + c2020m08_l
    + c2020m09_l + c2020m10_l + c2020m11_l + c2020m12_l + c2021m01_l + c2021m02_l
    + c2021m03_l + c2021m04_l + c2021m05_l + c2021m06_l = 1
ORDER BY mois;
