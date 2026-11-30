-- =============================================================================
-- ÉTAPES 5 ET 8 : ANALYSER EN SQL (sql/04_analyses.sql)
-- =============================================================================
-- Deux sortes de requêtes :
--   (a) sur les données (dès l'étape 3) : variations et corrélations pendant
--       les chocs, une analyse descriptive qui prépare le modèle ;
--   (b) sur les résultats du modèle, écrits dans la base par R à l'étape 7
--       (tables effets_cumules, coefficients_modele, monte_carlo).
-- =============================================================================

-- nom : variations_par_periode
-- (a) Variation mensuelle moyenne pendant chaque type de choc et hors chocs.
-- WITH … AS crée des tables temporaires, lues ensuite comme des tables.
-- LAG(x) OVER (ORDER BY mois) donne la valeur du mois précédent : la
-- différence est la variation d'un mois à l'autre (comme diff() dans R).
-- La sous-requête rattache chaque mois au choc qui le contient (BETWEEN).
-- Un mois de 2022 à la fois pétrolier et de taux est compté comme choc de
-- taux (premier type par ordre alphabétique).
WITH variations AS (
  SELECT mois,
         100 * (lclean  - LAG(lclean)  OVER (ORDER BY mois)) AS d_icln,
         100 * (lwti    - LAG(lwti)    OVER (ORDER BY mois)) AS d_petrole,
         r10 - LAG(r10) OVER (ORDER BY mois)                 AS d_taux,
         100 * (lnasdaq - LAG(lnasdaq) OVER (ORDER BY mois)) AS d_nasdaq
  FROM base_projet
), etiquettes AS (
  SELECT v.*, COALESCE((SELECT c.type FROM chocs c
                        WHERE v.mois BETWEEN c.debut AND c.fin
                        ORDER BY c.type LIMIT 1), 'Hors chocs') AS periode
  FROM variations v WHERE d_icln IS NOT NULL
)
SELECT periode, COUNT(*) AS n_mois,
       ROUND(AVG(d_icln), 2) AS icln_pct, ROUND(AVG(d_petrole), 2) AS petrole_pct,
       ROUND(AVG(d_taux), 3) AS taux_points, ROUND(AVG(d_nasdaq), 2) AS nasdaq_pct
FROM etiquettes GROUP BY periode ORDER BY periode;

-- nom : correlations
-- (a) Corrélation des variations mensuelles d'ICLN avec chaque facteur, sur
-- toute la période hors Covid. CORR(x, y) est une fonction d'agrégation de
-- PostgreSQL. Descriptif : une corrélation n'est pas un effet causal ; c'est
-- le modèle ARDL qui mesure les effets, avec les retards.
WITH variations AS (
  SELECT mois,
         lclean  - LAG(lclean)  OVER (ORDER BY mois) AS d_icln,
         lwti    - LAG(lwti)    OVER (ORDER BY mois) AS d_petrole,
         r10     - LAG(r10)     OVER (ORDER BY mois) AS d_taux,
         lnasdaq - LAG(lnasdaq) OVER (ORDER BY mois) AS d_nasdaq
  FROM base_projet
)
SELECT ROUND(CORR(d_icln, d_petrole)::numeric, 2) AS avec_petrole,
       ROUND(CORR(d_icln, d_taux)::numeric, 2)    AS avec_taux,
       ROUND(CORR(d_icln, d_nasdaq)::numeric, 2)  AS avec_nasdaq,
       COUNT(d_icln)                              AS n_mois
FROM variations
WHERE d_icln IS NOT NULL
  AND mois NOT IN (SELECT mois FROM base_projet
                   WHERE c2020m03_l + c2020m04_l + c2020m05_l + c2020m06_l + c2020m07_l + c2020m08_l
                       + c2020m09_l + c2020m10_l + c2020m11_l + c2020m12_l + c2021m01_l + c2021m02_l
                       + c2021m03_l + c2021m04_l + c2021m05_l + c2021m06_l = 1);

-- nom : effets_cles
-- (b) Les trois effets clés, lus dans la table effets_cumules écrite par R.
-- R écrit des nombres à virgule flottante (double precision) : ::numeric les
-- convertit en décimaux exacts, que ROUND() sait arrondir.
-- EXP() et LN() : la variation exacte en % d'un choc de x % est
-- (exp(m × ln(1 + x)) − 1) × 100. UNION ALL empile trois requêtes.
SELECT 'Pétrole +10 %, 12 mois' AS choc, ROUND(((EXP(m_wti * LN(1.1)) - 1) * 100)::numeric, 1) AS effet_pct,
       ROUND(((EXP(m_wti_bas * LN(1.1)) - 1) * 100)::numeric, 1) AS bas, ROUND(((EXP(m_wti_haut * LN(1.1)) - 1) * 100)::numeric, 1) AS haut
FROM effets_cumules WHERE h = 12
UNION ALL
SELECT 'Taux +1 point, 1 mois', ROUND(((EXP(m_r10) - 1) * 100)::numeric, 1),
       ROUND(((EXP(m_r10_bas) - 1) * 100)::numeric, 1), ROUND(((EXP(m_r10_haut) - 1) * 100)::numeric, 1)
FROM effets_cumules WHERE h = 1
UNION ALL
SELECT 'Nasdaq +10 %, mois du choc', ROUND(((EXP(m_nasdaq * LN(1.1)) - 1) * 100)::numeric, 1),
       ROUND(((EXP(m_nasdaq_bas * LN(1.1)) - 1) * 100)::numeric, 1), ROUND(((EXP(m_nasdaq_haut * LN(1.1)) - 1) * 100)::numeric, 1)
FROM effets_cumules WHERE h = 0;

-- nom : stress_taux
-- (b) Stress test en SQL : perte d'un portefeuille de 10 M$ si le taux monte
-- de 0,5 à 3 points, à un mois. generate_series() fabrique les paliers.
SELECT p.palier AS hausse_points,
       ROUND(((EXP(p.palier * e.m_r10) - 1) * 100)::numeric, 1)                  AS effet_pct,
       ROUND((-10000000 * (EXP(p.palier * e.m_r10) - 1))::numeric, -3)           AS perte_dollars
FROM effets_cumules e
CROSS JOIN (SELECT generate_series(0.5, 3, 0.5) AS palier) p
WHERE e.h = 1 ORDER BY p.palier;

-- nom : monte_carlo
-- (b) Monte-Carlo, sans choc : cours d'ICLN dans 12 mois (h = 11) aux
-- quantiles 5 %, 50 % et 95 %. La sous-requête lit le dernier cours.
SELECT m.variante, m.probabilite,
       ROUND((EXP(m.log_cumule) * (SELECT clean FROM base_projet ORDER BY mois DESC LIMIT 1))::numeric, 2) AS cours_dollars
FROM monte_carlo m
WHERE m.h = 11 AND m.probabilite IN (0.05, 0.5, 0.95)
ORDER BY m.variante, m.probabilite;
