-- =============================================================================
-- ÉTAPE 2 : CRÉER LES TABLES (sql/01_creer_tables.sql)
-- =============================================================================
-- Une table SQL ressemble à un onglet Excel, mais chaque colonne a un TYPE
-- fixé à l'avance et la base vérifie les règles qu'on lui donne (clé primaire,
-- valeur obligatoire). On crée ici deux tables :
--   base_projet : les 220 mois de données (copie du classeur Excel) ;
--   chocs       : les périodes de chocs étudiées et la période Covid.
-- Les résultats du modèle (effets cumulés, coefficients, Monte-Carlo) seront
-- écrits plus tard PAR R, avec dbWriteTable() (étape 7).
-- Lancement (dans psql) : \i sql/01_creer_tables.sql
-- =============================================================================

-- nom : supprimer
-- On repart de zéro : DROP TABLE IF EXISTS efface une table si elle existe
-- déjà (sans erreur sinon). Pratique pour relancer le script autant de fois
-- que nécessaire.
DROP TABLE IF EXISTS chocs, base_projet;

-- nom : creer_base
-- TEXT = texte ; NUMERIC = nombre décimal exact ; SMALLINT = petit entier.
-- PRIMARY KEY : le mois identifie chaque ligne ; la base refusera un mois en
-- double. NOT NULL : la valeur est obligatoire.
-- Colonnes : mois (AAAA-MM) ; cours en niveau (clean = ICLN, nasdaq, wti =
-- pétrole, r10 = taux à 10 ans, pbw, acwi, fedfunds) ; logarithmes (l…) ;
-- indicatrices Covid (c2020m03… = 1 ce mois-là, 0 sinon).
CREATE TABLE base_projet (
  mois         TEXT PRIMARY KEY,
  clean        NUMERIC,
  nasdaq       NUMERIC,
  wti          NUMERIC,
  r10          NUMERIC,
  pbw          NUMERIC,
  acwi         NUMERIC,
  fedfunds     NUMERIC,
  lclean       NUMERIC,
  lnasdaq      NUMERIC,
  lwti         NUMERIC,
  lpbw         NUMERIC,
  lacwi        NUMERIC,
  c2020m03     SMALLINT NOT NULL,
  c2020m04     SMALLINT NOT NULL,
  c2020m05     SMALLINT NOT NULL,
  c2020m06     SMALLINT NOT NULL,
  c2020m07     SMALLINT NOT NULL,
  c2020m08     SMALLINT NOT NULL,
  c2020m09     SMALLINT NOT NULL,
  c2020m10     SMALLINT NOT NULL,
  c2020m11     SMALLINT NOT NULL,
  c2020m12     SMALLINT NOT NULL,
  c2020m03_l   SMALLINT NOT NULL,
  c2020m04_l   SMALLINT NOT NULL,
  c2020m05_l   SMALLINT NOT NULL,
  c2020m06_l   SMALLINT NOT NULL,
  c2020m07_l   SMALLINT NOT NULL,
  c2020m08_l   SMALLINT NOT NULL,
  c2020m09_l   SMALLINT NOT NULL,
  c2020m10_l   SMALLINT NOT NULL,
  c2020m11_l   SMALLINT NOT NULL,
  c2020m12_l   SMALLINT NOT NULL,
  c2021m01_l   SMALLINT NOT NULL,
  c2021m02_l   SMALLINT NOT NULL,
  c2021m03_l   SMALLINT NOT NULL,
  c2021m04_l   SMALLINT NOT NULL,
  c2021m05_l   SMALLINT NOT NULL,
  c2021m06_l   SMALLINT NOT NULL
);

-- nom : creer_chocs
CREATE TABLE chocs (
  debut  TEXT NOT NULL,          -- premier mois du choc (AAAA-MM)
  fin    TEXT NOT NULL,          -- dernier mois du choc (inclus)
  type   TEXT NOT NULL,          -- 'Choc pétrolier', 'Choc de taux' ou 'Covid'
  PRIMARY KEY (debut, type)
);

-- Commentaires stockés dans la base (visibles avec \d+ base_projet)
COMMENT ON TABLE base_projet IS 'Copie du classeur data/base_projet.xlsx : moyennes mensuelles 2008-07 à 2026-10';
COMMENT ON TABLE chocs IS 'Périodes de chocs étudiées (R/fonctions.R, CHOCS) et fenêtre Covid du modèle';
