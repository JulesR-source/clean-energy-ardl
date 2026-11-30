# site_data : les fichiers lus par le site

Tous ces fichiers sont écrits par la section 9 de `R/script_rapport.R`. Ne pas les
modifier à la main : relancer le script.

**À retenir pour le site.** Il n'y a pas de relation de long terme (test aux bornes non
significatif). Le simulateur de chocs doit donc utiliser les **effets cumulés du modèle
en différences** (`multiplicateurs.csv`, jusqu'à 24 mois), jamais les coefficients du
modèle en niveau, et il n'y a pas de scénario « à long terme ».

## coefficients.json

Copie exacte de `data/coefficients_rapport.json` (le même fichier sert au tableau de bord).

| Clé | Contenu |
|---|---|
| `modele_interprete` | `"differences"` : le modèle à utiliser est le bloc `differences` |
| `cointegration` | `false` |
| `debut_estimation`, `max_order` | Premier mois de l'estimation et nombre maximal de retards testés |
| `periode` (`debut`, `fin`), `date_fin` | Premier et dernier mois des données en différences (l'estimation commence quelques mois après `debut`, le temps des retards) |
| `p0` | Dernier cours d'ICLN de l'échantillon, en $ (pour traduire un effet en % en dollars) |
| `noms_covid` | Indicatrices Covid du modèle (un mois neutralisé chacune) |
| `differences` | Le modèle interprété (voir ci-dessous) |
| `niveau` | Le modèle en niveau : test aux bornes et mesures **descriptives** seulement |
| `vif`, `vif_differences`, `type_modele` | Colinéarité des facteurs ; `"explicatif"` si tous les VIF < 10 |
| `controle` (`mois`, `ajuste_dollars`) | Valeur ajustée du dernier mois, en $ : `R/05_signal.R` vérifie qu'il la retrouve |

Bloc `differences` :

- `y`, `facteurs` : `dlclean` expliqué par `dlwti`, `dr10`, `dlnasdaq` (différences des logs ;
  différence du taux en points de pourcentage).
- `ordre` : retards de `dlclean`, `dlwti`, `dr10`, `dlnasdaq`.
- `n_obs`, `r2`, `sigma` (écart-type des résidus, en log : 0,046 = 4,6 % par mois).
- `coefficients` : constante et coefficients, sans les indicatrices Covid.
- `effets_cumules` : pour `h` = 0 à 24 mois, effet sur le log d'ICLN d'une hausse durable
  de 1 unité du facteur (1 unité de log pour le pétrole et le Nasdaq, 1 point pour le taux).
- `bande_12_mois` : bande bootstrap à 95 % de l'effet à 12 mois (`bas`, `haut`), mêmes unités.
- `duration_court_terme` : baisse d'ICLN en % pour une hausse durable du taux de 1 point,
  à 0, 1, 3, 6 et 12 mois (`h0`, `h1`, …).

Bloc `niveau` : `ordre`, `cas` (3), `n_obs`, `bounds` (statistique F, bornes I(0) et I(1) à
5 %, statistique t, verdict, et la même chose pour le cas 2), `theta_descriptif`,
`se_theta_robuste`, `phi_descriptif`, `demi_vie_descriptive`. Sans cointégration, ces
« coefficients de long terme » ne sont pas interprétables : ne pas les afficher comme des
effets.

## series.csv

Une ligne par mois. `date` (AAAA-MM) ; `clean`, `wti`, `r10`, `nasdaq` en niveau (ICLN et
Nasdaq en $ ou points, WTI en $ par baril, taux en %) ; `lclean`, `lwti`, `lnasdaq` en log ;
`ajuste_1mois_dollars` : cours prévu par le modèle en différences à partir du mois
précédent, en $ (vide les premiers mois, le temps des retards du modèle ; égal au cours
observé les mois Covid, neutralisés par une indicatrice) ; `covid` : 1 si le mois est neutralisé.

## multiplicateurs.csv

Une ligne par horizon `h` = 0 à 24 mois.

- `m_wti`, `m_r10`, `m_nasdaq` : effet cumulé sur le log d'ICLN d'une hausse durable de
  1 unité du facteur ; `*_bas` et `*_haut` : bande bootstrap à 95 %.
- `effet_petrole_10pct`, `effet_taux_1pt`, `effet_nasdaq_10pct` : le même effet en % d'ICLN
  pour +10 % de pétrole, +1 point de taux et +10 % de Nasdaq (10 × `m_wti`, 100 × `m_r10`,
  10 × `m_nasdaq`). Pour un choc d'une autre taille, multiplier proportionnellement.

## tests.json

- `bounds` : test aux bornes du modèle en niveau (cas 3, et cas 2 en complément).
- `modele_differences` : ordre, p-values des diagnostics, verdicts CUSUM et CUSUM carré.
- `modele_niveau` : les mêmes diagnostics pour le modèle en niveau.
- `normalite` : rappel que Jarque-Bera et Shapiro-Wilk sont calculés hors mois Covid.
- `stationnarite` : tableau ADF, PP, KPSS.
- `cv_sim_5`, `niveau_reel`, `p_emp` : seulement si l'étude Monte-Carlo a été faite.

## rejouer_2022.json et stress.json

- `rejouer_2022.json` : `mois` de 2022, `depart_dollars` (décembre 2021),
  `modele_dollars` et `reel_dollars` mois par mois, `ecart_fin_pct`, et
  `contributions_points` : somme sur 2022 des contributions mensuelles (pétrole, taux,
  Nasdaq, passé d'ICLN, constante, surprise), en points de log.
- `stress.json` : `paliers` (hausse durable du taux de 0,5 à 3 points ; effet
  exact en % et en $ par part à 0, 1, 3, 6 et 12 mois) et `transmission` (hausse du taux
  de la Fed et du taux à 10 ans de janvier 2022 à août 2023, et leur ratio).

## complements.json (ajouté le 23 novembre 2026)

- `donnees` : premier et dernier mois, nombre de mois, date du téléchargement.
- `rupture` : test supF d'Andrews sur le modèle en différences (statistique, p-value,
  date et intervalle de la rupture, nombre de ruptures retenu par le BIC).
- `effets_par_periode` : effets avant et après la rupture (Nasdaq le mois du choc, taux à
  1 mois, pétrole à 12 mois), en %, avec intervalle à 95 %.
- `prevision` : prévision hors échantillon (RMSE, MAE, MAPE par méthode, p-value de
  Diebold-Mariano, nombre de prévisions à un mois, premier et dernier mois testés).

## monte_carlo.json (ajouté le 23 novembre 2026, bloc 7.6)

Simulation Monte-Carlo du modèle en différences (`simuler_icln_mc()`, R/fonctions_econometrie.R).
- `N` (10 000 avenirs par variante), `bloc_mois` (6), `graine` (2026), `h` (0 à 24),
  `probs` (0, 0,01, …, 1).
- `historique` et `fige` : matrices 101 × 25 des quantiles de la variation cumulée du
  log d'ICLN, SANS choc (facteurs tirés dans leur histoire par blocs hors Covid, ou figés).
  Le modèle étant linéaire, le site ajoute l'effet cumulé du choc choisi :
  cours = p0 × exp(quantile + L(h)).

## chocs.json et liens.json (écrits par R/06_site.R)

- `chocs.json` : périodes des chocs étudiés (`CHOCS`, R/fonctions.R) et fenêtre Covid
  du modèle (16 mois, neutralisée, non étudiée). Réécrit à chaque passage.
- `liens.json` : liens du site (`rapport_pdf`, `rapport_web`, `depot`,
  `tableau_de_bord`, `site`) et `auteurs`. Créé une seule fois avec des liens relatifs
  (justes dans `docs/`), **à compléter à la main** (dépôt GitHub, adresse du site, noms).
  Un lien vide n'est pas affiché.

## composition_icln.json (relevé le 27 novembre 2026)

Composition de l'ETF ICLN, pour la section « L'ETF ICLN » du site ; ne sert pas au modèle.
Source : iShares (page du fonds, répartitions au 25 novembre 2026 ; fichier des positions,
15 premières lignes au 23 novembre 2026) et S&P Dow Jones Indices (historique de l'indice).
URL et dates sont dans le fichier. Les descriptions courtes d'activité sont du groupe.
Mise à jour : `source("R/09_composition_icln.R", encoding = "UTF-8")`.

## Le site lui-même

`R/06_site.R` assemble les sources de `site_web/` (page, styles, script, polices) et ces
fichiers en un seul `site/index.html`. Les effets affichés sont des variations exactes :
(exp(m × ln(1 + x)) − 1) × 100 pour +x de pétrole ou de Nasdaq. `site/verifier_site.js`
(facultatif, Node.js) relit les chiffres affichés (`site/verifications.csv`, annexe A11)
et rejoue les 10 cas de test du simulateur (`site/recette_10_cas.csv`).

## Fichier absent

- `scenarios.json` : **pas produit**. Sans cointégration, pas de scénarios à 12 mois ; le simulateur s'appuie sur `multiplicateurs.csv`.
