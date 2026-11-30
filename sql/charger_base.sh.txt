#!/usr/bin/env bash
# =============================================================================
# sql/charger_base.sh : étapes 2 à 4 en une commande (Linux / WSL)
# =============================================================================
# Lance, dans l'ordre, la création des tables, leur remplissage (\copy) et les
# contrôles de qualité, et garde la trace de ce que psql affiche dans
# sql/sortie_psql.txt (reprise dans l'annexe A15 du rapport).
# Depuis la RACINE du projet :
#   Rscript R/08_sql.R --exporter     # étape 1 : écrit sql/donnees/chocs.csv
#   bash sql/charger_base.sh          # étapes 2 à 4
# Par défaut, comme dans le cours : sudo -u postgres psql (votre mot de passe
# Linux est demandé par sudo). Variante avec mot de passe PostgreSQL :
#   PG_CONNEXION="host=localhost user=postgres dbname=postgres" bash sql/charger_base.sh
# =============================================================================
set -euo pipefail
cd "$(dirname "$0")/.."                       # racine du projet
for f in data/base_projet.csv sql/donnees/chocs.csv; do
  [ -f "$f" ] || { echo "Fichier absent : $f. Lancer d'abord : Rscript R/08_sql.R --exporter"; exit 1; }
done
if [ -n "${PG_CONNEXION:-}" ]; then PSQL=(psql "$PG_CONNEXION"); else PSQL=(sudo -u postgres psql -d postgres); fi
"${PSQL[@]}" -v ON_ERROR_STOP=1 --echo-queries \
  -f sql/01_creer_tables.sql -f sql/02_charger.sql -f sql/03_controles.sql 2>&1 | tee sql/sortie_psql.txt
echo
echo "Base chargée et contrôlée (trace : sql/sortie_psql.txt)."
echo "Étape suivante, dans RStudio : source(\"R/08_sql.R\", encoding = \"UTF-8\")"
