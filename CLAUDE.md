# CLAUDE.md — Nemetonshiny Development Reference

## Identité du projet

`nemetonshiny` est l’**application Shiny/golem** de la plateforme
Nemeton (analyse forestière systémique, indicateurs (31 de base,
davantage selon les sources) / 12 familles / radar / perspectives IA par
profil). Le repo cœur métier est `nemeton` (paquet R séparé) ; ici on
**n’écrit pas de logique métier**, on appelle les fonctions exportées de
`nemeton` (\>= 0.20.1.9004) et on présente les résultats à
l’utilisateur.

L’extraction `nemeton` ↔︎ `nemetonshiny` a eu lieu en v0.15.0 (ADR-009).
Depuis, l’i18n, les profils experts, les modules Shiny, l’OAuth2, le LLM
et les services applicatifs (cadastre, communes, projet, monitoring,
sampling, export) vivent ici.

## Convention NMT (Néméton Naming Convention)

Toutes les clés techniques suivent cette norme :

- **snake_case français sans accent** : `famille_biodiversite`,
  `monitoring_ingest_starting`, `health_validation_status`
- **Translittération** : é→e, è→e, ê→e, à→a, ô→o, î→i, ù→u, ç→c
- **Codes courts en majuscules** : B, C, W, A, F, L, T, R, S, P, E, N,
  B1, C2
- **Maximum 30 caractères** par clé i18n
- **Pas d’abréviation** sauf codes établis

Le code legacy en anglais (`mod_home`, `service_compute`, `mod_family`)
reste tel quel — on ne renomme pas ce qui fonctionne. Les **clés i18n
nouvelles** doivent suivre la convention.

## Architecture (packages, ADR-009)

    nemeton                → Cœur métier : indicateurs, familles, NDP, normalisation, FORDEAD, monitoring DB.
    nemetonshiny (ce repo) → Application Shiny/golem : UI, modules, i18n, profils experts, LLM, OAuth2.
    tree_sat_nemeton       → Classification d'essences par Sentinel-1/2 (NDP 0).
    maestro_nemeton        → Classification d'essences par MAESTRO ViT (ortho+MNT, NDP 1+).
    opencanopy             → Canopy Height Models (CHM) consommés par nemeton (spec 005).
    platform_nemeton       → Documentation plateforme, ADR, glossaire.

**Règle de dépendance** : les flèches vont **toujours** vers `nemeton`.
`nemetonshiny` importe `nemeton` (120+ fonctions exportées, commit
`720a433`) ; jamais l’inverse.

## Briefs d’intégration (repo cœur)

Les instructions d’intégration app sont livrées comme briefs dans le
repo frère `nemeton` :
`/home/pascal/dev/nemeton/specs/**/brief-nemetonshiny*.md`. Les lire
avant d’implémenter une fonctionnalité issue du cœur. Lecture seule sur
`nemeton`.

## Les 12 familles d’indicateurs

| Code | Famille | Indicateurs |
|----|----|----|
| B | Biodiversité | B1 (protection), B2 (structure), B3 (connectivité) |
| C | Carbone & Vitalité | C1 (biomasse), C2 (NDVI) |
| W | Eau & Régulation | W1 (réseau hydro), W2 (zones humides), W3 (TWI) |
| A | Air & Microclimat | A1 (couverture arborée), A2 (qualité air) |
| F | Fertilité des sols | F1 (fertilité), F2 (érosion) |
| L | Paysage | L1 (sylvosphère), L2 (fragmentation) |
| T | Dynamique temporelle | T1 (ancienneté), T2 (changement) |
| R | Risques & Résilience | R1 (feu), R2 (tempête), R3 (sécheresse), R4 (abroutissement), R5 (dépérissement, FORDEAD-conditionné — spec 008) |
| S | Social & Usages | S1 (routes), S2 (bâti), S3 (population) |
| P | Production & Économie | P1 (volume bois), P2 (station), P3 (qualité bois) |
| E | Énergie & Climat | E1 (bois-énergie), E2 (évitement carbone) |
| N | Naturalité | N1 (distance infra), N2 (continuité), N3 (composite) |

Détails et formules : voir `nemeton/CLAUDE.md`. Côté app, les noms de
famille / indicateurs sont **lus depuis
[`nemeton::indicator_families()`](https://pobsteta.github.io/nemeton/reference/indicator_families.html)
et
[`nemeton::indicator_labels()`](https://pobsteta.github.io/nemeton/reference/indicator_labels.html)**
(`INDICATOR_FAMILIES` reste interne au cœur ; l’app en reconstruit une
forme liste via `.build_indicator_families()`) — ne pas dupliquer la
liste.

## Système NDP (Niveau De Précision) — ADR-011

Le NDP mesure la **qualité des données d’entrée**, pas le nombre de
familles calculées (les 12 sont toujours calculées). Niveaux 0..4,
pondération Fibonacci, confiance φ. Implémentation dans
`nemeton/R/ndp.R`. Les widgets HTML (`ndp_badge()`,
`ndp_progress_bar()`) ont été déplacés dans ce repo (commit `64ba7b1`
côté nemeton) et vivent dans `R/ndp.R`.

L’app actuelle est en **NDP 0** (sources publiques uniquement). Le score
global affiché par `mod_synthesis` provient de
[`nemeton::compute_general_index()`](https://pobsteta.github.io/nemeton/reference/compute_general_index.html)
— pas d’un [`mean()`](https://rdrr.io/r/base/mean.html) local.

## Profils experts (cible : 15, livrés : 13)

Les profils sont des fichiers YAML bilingues FR/EN dans
`inst/experts/*.yml`. Chacun définit un acteur de la filière forêt-bois
et son focus (familles prioritaires, ton, objectifs). Le module
`R/llm_prompts.R` les charge et construit les prompts envoyés au LLM
(Mistral / Anthropic / OpenAI via `ellmer`).

| Profil                   | Clé YAML              | Familles prioritaires |
|--------------------------|-----------------------|-----------------------|
| Propriétaire privé       | `proprietaire_prive`  | P, E, R               |
| Propriétaire public      | `proprietaire_public` | B, N, S               |
| Gestionnaire ONF         | `gestionnaire_onf`    | P, B, C, R            |
| Gestionnaire coopérative | `gestionnaire_coop`   | P, E, L               |
| Gestionnaire expert      | `gestionnaire_expert` | Toutes                |
| Technicien terrain       | `technicien`          | C, W, F, B            |
| Naturaliste              | `naturaliste`         | B, N, W, R            |
| Élu local                | `elu_local`           | S, L, R               |
| Élu régional             | `elu_regional`        | P, E, C, S            |
| Chasseur                 | `chasseur`            | R4, B, N              |
| Industrie bois           | `industrie_bois`      | P, E                  |
| Bûcheron / ETF           | `bucheron`            | P, S, F               |
| Chercheur                | `chercheur`           | Toutes                |
| Citoyen                  | `citoyen`             | S, L, A               |
| Investisseur             | `investisseur`        | C, P, E               |

Le profil `generalist.yml` est le fallback générique. Le YAML
`_example.yml.template` documente le format pour ajouter un nouveau
profil.

## 7 Bounded Contexts (DDD)

1.  **Inventaire** (`contexte_inventaire`) — collecte/validation données
    terrain et satellite (`mod_home`, `mod_search`, `mod_field_ingest`)
2.  **Analyse systémique** (`contexte_analyse`) — calcul des indicateurs
    (31 de base + conditionnels) via `nemeton`, agrégation 12 familles,
    radar, Fibonacci (`mod_synthesis`, `mod_family`, `service_compute`)
3.  **Cartographie** (`contexte_cartographie`) — Leaflet, parcelles,
    UGF, LiDAR, satellite (`mod_map`, `mod_ug`)
4.  **Santé** (`contexte_sante`) — surveillance rapide (NDVI/NBR
    rolling-window) + diagnostic FORDEAD (CRSWIR + harmonique via
    reticulate), R5, workflow QGIS/QField de validation. Voir spec 008
    et ADR-013. (`mod_monitoring`, `service_monitoring`,
    `service_monitoring_db`)
5.  **Aide à la décision** (`contexte_aide_decision`) — perspectives IA,
    profils experts (`R/llm_prompts.R`, `inst/experts/`)
6.  **Utilisateurs** (`contexte_utilisateurs`) — auth, profils, droits,
    partage (`mod_auth` via `shinyOAuth`)
7.  **Interopérabilité** (`contexte_interoperabilite`) — export IFN,
    GroundForest, QField/QGIS, OGC (`service_export`, `mod_sampling`)

## ADR (Architecture Decision Records)

Les ADR vivent dans `platform_nemeton/docs/`. Rappel des décisions
structurantes pour l’app :

| ADR | Décision |
|----|----|
| 001 | R/Shiny (golem), migration Plumber+Vue.js si \>50 users simultanés |
| 002 | GeoPackage (terrain) + PostGIS (plateforme) + S3 (rasters/LiDAR en COPC) |
| 003 | OVHcloud (principal) + Scaleway GPU L4 (ponctuel) |
| 004 | Mistral API (souveraineté FR), migration self-hosted possible |
| 005 | OAuth2/OIDC via AgentConnect → Keycloak fédéré pour l’Europe |
| 006 | Licences : nemetonshiny en **GPL-3 ou ultérieure** depuis le 2026-07-01 (EUPL v1.2 auparavant, relicence permise par son art. 5, imposée par le cœur GPL-3) + CC-BY 4.0 (données) |
| 007 | Pipeline NDP : TreeSatAI (NDP 0) → PureForest (NDP 1) → local (NDP 2+) |
| 008 | OGC, ETRS89/EPSG:3035 paneuropéen, INSPIRE, sources par pays |
| 009 | 4+ packages (nemeton cœur, nemetonshiny app, opencanopy, tree_sat, maestro) |
| 010 | Docker Compose + GitHub Actions CI/CD, 12-factor app |
| 011 | Nombre d’or : pondération Fibonacci, confiance φ, suite 1-1-2-3-5 |
| 012 | Extensions PG futures : TimescaleDB (monitoring continu) + pgvector (RAG perspectives IA) |
| 013 | **Suivi sanitaire** : FORDEAD via reticulate (CRSWIR + harmonique, GPL-3) en méthode officielle, hybridé avec rolling-window E6.a, 5 garde-fous applicatifs G1-G5 issus du rapport ONF/DSF 2024 |

> **Note du 2026-11-19, Pascal : hébergeur Hostinger.** Pour le
> connecteur distant de l’IA (nemetonmcp), l’hébergeur est un **VPS
> Hostinger**, et non plus OVHcloud + Scaleway (ligne 003 ci-dessus,
> conservée telle quelle) ; voir
> `nemetonplateforme/docs/adr/0002-ia-ouverte-a-tous.md`.

## Walking Skeleton — Épaississements

`nemetonshiny` n’a **pas** son propre PLAN.md : la séquence des
épaississements (E1, E2, …) est partagée avec `nemeton` dans
**`nemeton/PLAN.md`** à la racine du repo voisin. Cette source unique de
vérité indique pour chaque épaississement quel package porte la
livraison (cœur ou app).

À chaque release `nemetonshiny`, on met à jour ce PLAN.md commun (cocher
la case + ajouter une entrée datée au journal) — cf. *Consignes de
release*, étape 8.

## Internationalisation (i18n) — cœur de cette app

L’i18n vit ici depuis v0.15.0. **Tout texte affiché passe par i18n** ;
jamais de littéral français/anglais dans un module.

- **Source unique** : liste `TRANSLATIONS` dans `R/utils_i18n.R` (~360
  clés, FR/EN). Une helper `export_translations_json()` permet un export
  JSON ponctuel pour les traducteurs.
- **API** : `i18n <- get_i18n(lang)` puis `i18n$t("clé")`.
  `i18n$language` retourne `"fr"` ou `"en"`.
- **Encodage** : caractères accentués obligatoirement en `\uXXXX` (ex.
  `synchronisé`, `Répertoire`). Cohérence avec le repo, et évite les
  surprises Windows / locale.
- **Prompts LLM** : bilingues, dans `inst/experts/*.yml` (sections
  `prompt_fr` et `prompt_en`).
- **Extension européenne** : DE, ES, IT prévus ultérieurement. Le format
  `list(fr=..., en=...)` se généralise sans modification structurelle
  (`list(fr=..., en=..., de=..., ...)`).

L’implémentation est **maison** (pas `shiny.i18n`) : refresh automatique
sans rebuild, support dynamique du switch langue.

## Authentification (E4)

- `mod_auth.R` consomme `shinyOAuth` (`Suggests`).
- Provider attendu : Keycloak (ADR-005), avec fédération AgentConnect
  côté ProConnect en France et eIDAS Europe.
- `keycloak/` à la racine du repo contient le compose dev local et les
  realms.
- Mode anonyme : la session démarre en `profil_citoyen` jusqu’à login.

## LLM (E3)

- `R/llm_prompts.R` charge les YAML `inst/experts/*.yml` et construit
  les prompts par profil sélectionné.
- Backend via `ellmer` — supporte Mistral (souverain FR, ADR-004),
  Anthropic (Claude), OpenAI.
- L’API key se lit dans une variable d’environnement (`MISTRAL_API_KEY`,
  `ANTHROPIC_API_KEY`, `OPENAI_API_KEY`) — jamais en dur, jamais
  commitée.

## Stack technique

- **R \>= 4.1.0**
- **golem** pour la structuration Shiny
- **bslib** (Bootstrap 5) pour le layout, **bsicons** pour les icônes
- **leaflet** + **leaflet.extras** + **maptiles** pour la cartographie
- **plotly** pour le radar et les séries temporelles ; `fmsb` était
  utilisé avant la promotion de plotly en `Imports` (v0.21.0)
- **sf**, **terra**, **lwgeom** pour le spatial
- **promises** + **future** + **later** pour l’asynchrone
  ([`shiny::ExtendedTask`](https://rdrr.io/pkg/shiny/man/ExtendedTask.html),
  `future_promise`)
- **ellmer** pour l’intégration LLM multi-provider
- **shinyOAuth** pour l’authentification (Suggests, ADR-005)
- **DT** pour les tables, **htmltools** + **htmlwidgets** pour les tags
  HTML custom
- **DBI** + **RPostgres** pour PostgreSQL/PostGIS (Suggests)
- **arrow** + **geoarrow** pour Parquet/GeoArrow (Suggests)
- **i18n maison** dans `R/utils_i18n.R`
- **testthat** edition 3 (+ **shinytest2** prévu pour les tests E2E)
- **cicerone** pour les tours guidés (Suggests)
- **quarto** pour les exports rapport (Suggests)

`Remotes: pobsteta/nemeton@*release, pobsteta/foretaccess@*release, r-lidar/lasR`
dans `DESCRIPTION`. `@*release` résout le **tag de release le plus
élevé** de chaque dépôt : l’app tire donc les **releases STABLES** du
cœur (ex. `nemeton 0.168.1`, `foretaccess 1.24.0`), PAS le cycle dev
`main`, et sans pin manuel à bumper. ✅ **`@*release` refonctionne
depuis pak 0.11.1** (vérifié 2026-07-26 : résolution du DESCRIPTION
complet OK, 174 paquets). ⚠️ **Historique** : `@*release` **cassait**
l’installation avec **pak 0.11.0** (« the condition has length \> 1 »
dans `pkgdepends`, rendant `nemeton`, `foretaccess` ET `nemetonshiny`
non-installables — vérifié 2026-07-24) ; l’app était alors repassée en
**forme sans ref** (`pobsteta/nemeton`, tirant `main`) de v0.115.10 à
v0.118.x, puis revenue à `@*release` une fois pak corrigé. Si un poste a
encore **pak ≤ 0.11.0**, revenir à la forme sans ref ou pinner
`@vX.Y.Z`. Le plancher `Imports: nemeton (>= X.Y.Z)` reste le
**minimum** que le code app exige (garde-fou contre un cœur déjà
installé trop ancien) — il ne suit PAS la dernière version, il est bumpé
seulement quand le code app consomme une nouvelle API. Installation
locale en dev via `pak::local_install("/home/pascal/dev/nemeton")` ou
`pkgload::load_all("/home/pascal/dev/nemeton")` — pas d’aller-retour
GitHub.

## Commandes de référence

``` bash
# Lancer l'application en dev
Rscript -e 'pkgload::load_all("."); nemetonshiny::run_app()'

# Lancer tous les tests
Rscript -e 'devtools::test()'

# Lancer un test spécifique
Rscript -e 'pkgload::load_all("."); testthat::test_file("tests/testthat/test-mod_monitoring.R")'

# Régénérer la documentation roxygen
Rscript -e 'devtools::document()'

# Vérifier le package
Rscript -e 'devtools::check()'

# Couverture de code
Rscript -e 'cat(covr::percent_coverage(covr::package_coverage(quiet=TRUE)))'

# Exporter les traductions JSON pour les traducteurs
Rscript -e 'pkgload::load_all("."); cat(nemetonshiny:::export_translations_json())'
```

## Conventions de code

### Modules Shiny (`mod_*.R`)

- Pattern **golem** : un module = `mod_xxx_ui(id)` +
  `mod_xxx_server(id, app_state, ...)`.
- `app_state` est un `reactiveValues` partagé (current_project,
  project_id, project_status, current_user, …).
- Les modules **n’appellent jamais directement** une fonction métier de
  calcul d’indicateur — ils passent par `R/service_*.R`.
- Pas de `observe()` orphelin : utiliser `observeEvent()` ou
  `bindEvent()` pour scoper le déclenchement.
- Sortir l’i18n du module sous forme de reactive (`i18n_r()`) si la
  langue peut changer pendant la session.

### Couleurs de boutons (UX) — règle normative

Le thème (`R/utils_theme.R` + `inst/app/www/css/custom.css`) définit une
palette **sémantique Bootstrap**. La couleur de fond d’un bouton encode
son **niveau d’action** — appliquer cette hiérarchie, ne jamais choisir
un fond pour des raisons esthétiques :

| Fond | Classe(s) | Niveau d’action | Quand l’utiliser |
|----|----|----|----|
| 🟢 **Vert** | `btn-primary` (= `btn-success`, même vert `#1B6B1B`) | **Action principale / CTA** | L’action positive forte d’une vue (Lancer, Générer, Créer, Valider, Sauvegarder). **Une seule par vue** idéalement. |
| 🟤 **Brun** | `btn-secondary` / `modalButton` (défaut) | **Action secondaire / fermeture** | Fermer, Annuler, Retour, action neutre. |
| ⚪ **Blanc** | `btn-outline-*` | **Action tertiaire / auxiliaire** | Emphase faible ; la *bordure* porte l’intention (`outline-secondary` neutre, `outline-primary` positif léger, `outline-danger` prudence). Icônes inline (plein écran, options). |
| 🟡 Goldenrod | `btn-warning` | **Prudence** | Action à conséquence réversible mais notable. |
| 🔴 Crimson | `btn-danger` | **Destructif** | Supprimer, réinitialiser des données. |
| 🟠 **Ambre** | `btn-ia` / `bg-ia` (`#E8A33D`) | **Aucun — c’est une *provenance*** | Surfaces produisant du contenu **généré** : suggestions, prédictions, analyses automatiques. Icône trois étoiles (`bsicons::bs_icon("stars")`). |

- **L’ambre est la seule exception à la hiérarchie ci-dessus, et n’en
  est pas une contradiction.** Les cinq autres fonds répondent à « quel
  est le niveau d’action de ce bouton ? ». L’ambre répond à une autre
  question — « d’où vient ce contenu ? » — et c’est ce qui l’autorise à
  échapper à l’échelle plutôt qu’à la rompre. Ne **jamais** l’employer
  pour une action de l’utilisateur : il perdrait son pouvoir de
  signalement et deviendrait une décoration. Le vert du bloc « Tableau
  des actions » reste vert pour cette raison.
- **Texte sombre obligatoire sur l’ambre** (`color: var(--nemeton-fg)`)
  : mesuré à 5,09:1 contre 2,16:1 en blanc, qui échouerait au seuil AA
  de 4,5. Un test verrouille ce choix (`test-mod_synthesis.R`).
- **Toujours une classe explicite** : un `actionButton`/`modalButton`
  sans classe retombe sur le défaut (brun) — ne pas créer de brun *par
  accident*, expliciter l’intention (`btn-primary` / `btn-secondary` /
  `btn-outline-*`).
- **`primary` et `success` partagent le même vert** (`#1B6B1B`,
  fusionnés pour lever l’ambiguïté des deux verts). Préférer
  `btn-primary` pour un CTA.
- Toute **action longue déclenchée par un bouton** doit donner un
  **retour immédiat** (toast `showNotification` + désactivation du
  bouton le temps de l’opération) — cf. règle stricte \#9 et le pattern
  `recompute`/`run_*`.

### Services (`service_*.R`)

- Logique applicative non-Shiny : appel des fonctions `nemeton::*`,
  accès DB, IO disque, cache.
- Une fonction = une responsabilité ; testable hors session Shiny.
- `R/service_compute.R` : `ExtendedTask` + `future_promise` pour les
  calculs longs (calcul indicateurs, ingestion, export).
- `R/service_monitoring.R` / `service_monitoring_db.R` : adaptateurs
  pour le contexte santé (E6).
- `R/service_db.R` : connexion PostGIS, résolution
  `NEMETON_DB_URL > POSTGRESQL_ADDON_* > NEMETON_DB_HOST/...`.
- **Pipeline « Tout calculer » — étapes « à jour »**
  (`R/utils_etape_a_jour*.R`) : une étape est sautée si sa clé
  (entrées + identité du calcul amont) est inchangée ; toute correction
  qui change un RÉSULTAT d’étape doit incrémenter sa constante dans
  `ETAPE_VERSION_LOGIQUE` (la version de l’app, figée en `.9000`, ne le
  fait plus).

### Fonctions R

- Documentation **roxygen en anglais** (cohérence avec `nemeton`).
- Commentaires inline en français OK.
- Nouveaux helpers : préfixés `.` si privés au fichier
  (`.resolve_db_config`, `.coerce_ndp_level`).

### i18n — règles strictes

- **Aucun littéral français/anglais** dans une UI. Toujours
  `i18n$t("clé")`.
- Une nouvelle clé i18n = une entrée dans `TRANSLATIONS`
  (`R/utils_i18n.R`), dans la section thématique appropriée (Project,
  Monitoring, Sampling, …).
- Encodage `\uXXXX` pour les caractères accentués.
- Si un texte combine i18n + variables, utiliser
  `sprintf(i18n$t("foo_with_count"), n)` avec `%d` / `%s` dans la
  traduction.

### Tests

- Framework : **testthat** edition 3.
- Nommage : `tests/testthat/test-{module|service}.R`.
- `testServer()` pour les modules Shiny (contribue à covr).
- [`shinytest2::AppDriver`](https://rstudio.github.io/shinytest2/reference/AppDriver.html)
  pour les tests E2E (ne contribue pas à covr) — `on.exit(app$stop())`
  obligatoire.
- Pour mocker une fonction métier :
  `testthat::local_mocked_bindings(nemeton_fonction = stub, .package = "nemeton")`.
- Variables DB de test : `NEMETON_DB_URL_TEST` (gitignore via
  `.Renviron`).

### Données de test

- `withr::with_envvar(c(...))` pour neutraliser les vars d’env DB /
  OAuth dans les tests.
- [`withr::with_tempdir()`](https://withr.r-lib.org/reference/with_tempfile.html)
  pour les fichiers temporaires (sauvegardes projet, exports).
- Fixtures projet : `tests/testthat/fixtures/`.

## Fichiers clés

    R/app_ui.R                    → UI principale (navbarPage, onglets)
    R/app_server.R                → Server principal, app_state global
    R/run_app.R                   → Point d'entrée golem
    R/app_config.R                → Options app (project_dir, theme, ...)

    R/mod_home.R                  → Sélection commune/cadastre, carte, chargement projet
    R/mod_search.R                → Recherche commune (BAN)
    R/mod_map.R                   → Carte Leaflet partagée
    R/mod_project.R               → Métadonnées projet (nom, owner, profil groupes, dossier)
    R/mod_ug.R                    → Unités de Gestion Forestière (UGF)
    R/mod_synthesis.R             → Score global, radar, perspective IA
    R/mod_family.R                → Vue détaillée par famille
    R/mod_sampling.R              → Plan d'échantillonnage terrain (GRTS, TSP, QGIS export)
    R/mod_field_ingest.R          → Ingestion GPKG terrain (E5.b) + validation sanitaire (E6.c.5)
    R/mod_monitoring.R            → Suivi sanitaire — surveillance rapide + diagnostic FORDEAD (E6)
    R/mod_progress.R              → Toasts/notifications de progression unifiées
    R/mod_auth.R                  → OAuth2/OIDC via shinyOAuth (E4)

    R/service_cadastre.R          → API cadastre IGN
    R/service_communes.R          → BAN, INSEE, départements
    R/service_project.R           → CRUD projet (disque + DB), métadonnées
    R/service_compute.R           → Calcul async des 31 indicateurs (ExtendedTask)
    R/service_db.R                → Connexion PostGIS (résolution env vars)
    R/service_export.R            → Export Quarto, PDF, IFN, GroundForest
    R/service_monitoring.R        → ExtendedTask pour ingest Sentinel-2 + run FORDEAD
    R/service_monitoring_db.R     → Adapter env→URL pour nemeton::db_connect (TimescaleDB)

    R/llm_prompts.R               → Profils experts → prompts LLM (ellmer)
    R/utils_i18n.R                → TRANSLATIONS FR/EN (~360 clés)
    R/utils_theme.R               → Thème bslib, palettes
    R/ndp.R                       → Widgets NDP (badge, progress bar)
    R/config_groupes.R            → Profils groupes UGF (ONF/CRPF/OFB/Generic)
    R/domain_ug.R                 → Helpers domaine UGF
    R/migrate.R                   → Migrations métadonnées projet entre versions
    R/zzz.R                       → .onLoad / .onAttach

    inst/app/                     → Assets statiques (www/css/js/img)
    inst/config/                  → Fichiers de config (golem)
    inst/experts/                 → 13 profils experts YAML + template + generalist
    inst/extdata/                 → Données embarquées (référentiels, schémas)
    inst/quarto/                  → Templates Quarto pour exports rapport
    inst/sql/                     → Migrations PostGIS (schema, indexes)

    keycloak/                     → Compose dev + realms pour auth locale
    .Renviron                     → Vars locales (NEMETON_DB_URL, OAuth secrets) — gitignore

# Consignes de release pour ce projet

**Le tag et la release GitHub sont AUTOMATISÉS** par
`.github/workflows/release.yml` : au push sur `main`, il lit `Version:`
dans DESCRIPTION et, pour une version stable `X.Y.Z` dont le tag
n’existe pas, crée le tag annoté + la release (`--generate-notes`). **Ne
plus faire `git tag` / `git push origin vX.Y.Z` / `gh release create` à
la main.** Le job CI `version-consistency` (r.yml) garantit en amont
`DESCRIPTION = NEWS = CITATION` (sauté en cycle dev `.9000`).

À chaque push qui modifie le code fonctionnel (hors doc pure, hors CI),
Claude doit :

> **Versionnage calendaire `AAAA.M.N` depuis le 2026-10-09** (décision
> de Pascal, alignée sur le cœur, spec 057 § 8 de `nemeton`). La version
> stable est `AAAA.M.N` : année et mois de la release, **mois sans zéro
> en tête** (`2026.1.1`, jamais `2026.01.1`), `N` = numéro de la release
> dans le mois, qui repart à 1 chaque mois. Le cycle dev reste en
> `.9000` (`2026.10.1.9000`), jamais `.9001`. Le numéro ne dit plus la
> nature du changement : la table PATCH/MINOR/MAJOR ci-dessous ne sert
> plus qu’à **qualifier** le changement dans NEWS ; toute rupture
> (retrait ou changement de signature d’une fonction exportée, format de
> projet) va dans une section « Changements cassants » de l’entrée NEWS.
> `version-consistency` vérifie la forme et que `AAAA.M` correspond à la
> date de l’entrée NEWS. **Sans retour** : revenir en `2.x` serait une
> baisse de version (dernière semver : 2.0.1).

1.  Déterminer le type de changement selon Conventional Commits (feat: /
    fix: / BREAKING CHANGE:) → bump semver correspondant (minor / patch
    / major). **PATCH par défaut** : appliquer la table ci-dessous
    (révision **2026-06-14** qui INVERSE la révision 2026-06-02 —
    cf. note ci-dessous).

    | Type de changement                                              | Bump  |
    |-----------------------------------------------------------------|-------|
    | Fix de régression, fix d’un bug existant                        | PATCH |
    | Correctif de perf / réactivité (sans nouvelle UI ni API)        | PATCH |
    | Alignement plancher cœur, doc, cleanup commentaires/tests       | PATCH |
    | Nouveau toggle / radio / input UI isolé                         | PATCH |
    | Nouvelle modale, nouveau bandeau, nouveau bouton inline         | PATCH |
    | Refactor structurel d’un module (ex. layout sidebar)            | PATCH |
    | Retrait d’une feature UX isolée                                 | PATCH |
    | Nouvelle clé i18n consommée par un nouveau composant            | PATCH |
    | **Gros lot cohérent de features** (plusieurs feat regroupés)    | MINOR |
    | **Nouveau module / nouvel onglet / nouveau sous-onglet**        | MINOR |
    | **Nouveau mode majeur** (ex. RECONFORT) ou épaississement livré | MINOR |
    | Changement d’API publique app (signature fonction exportée)     | MAJOR |
    | Retrait d’une fonction exportée                                 | MAJOR |

    Règle d’or : **PATCH par défaut** (`0.x.y → 0.x.z`). Le **MINOR
    (`0.x.0 → 0.y.0`) est réservé** à un lot cohérent de plusieurs
    features, à un nouveau module / onglet / sous-onglet, à un nouveau
    mode majeur, ou à la clôture d’un épaississement. En cas de doute
    entre PATCH et MINOR, **rester en PATCH** ; on regroupe ensuite
    plusieurs PATCH fonctionnels en un MINOR quand un jalon cohérent est
    atteint.

    > **Note d’historique** : la révision 2026-06-02 prescrivait
    > l’inverse (MINOR pour toute UI, « ne pas sous-bumper »), suite au
    > constat que l’app stagnait sur 0.52.x. La révision 2026-06-14
    > corrige le sur-bump qui en a résulté (suite app passée de 0.78 →
    > 0.84 en une session via des MINOR systématiques) et fait du PATCH
    > le défaut, le MINOR devenant un marqueur de jalon.

2.  Mettre à jour le numéro de version dans :

    - DESCRIPTION (champ Version) \[projet R\]
    - NEWS.md (ajouter une entrée datée)
    - CITATION.cff si présent

3.  Si le CHANGELOG.md existe, ajouter la section \[X.Y.Z\] - YYYY-MM-DD
    avec les catégories Added / Changed / Fixed / Removed.

4.  Mettre à jour le **`PLAN.md` du repo `nemeton`** (source unique de
    vérité partagée) : cocher la case du sous-chantier livré, ajouter
    une entrée datée au journal qui indique explicitement le commit
    `nemetonshiny@SHA` et le cycle dev. Ne jamais clore un chantier dans
    `PLAN.md` sans qu’une release correspondante ait été poussée.

5.  Ouvrir une PR vers `main` et la merger → `release.yml` pose le tag +
    la release. **`main` est protégée depuis le 2026-10-03** : les
    checks `version-consistency`, `R-CMD-check` et `tests` doivent être
    verts avant le merge (~35 min de CI) — attendre leur fin
    (`gh pr checks <n> --watch`) puis `gh pr merge`, sans contourner par
    `--admin`. **Rien d’autre à faire** : le badge version du README est
    dynamique (`img.shields.io/github/v/release`) et se met à jour seul.

6.  **Repasser en cycle dev** : bumper DESCRIPTION en `X.Y.Z.900x`
    (cf. *Cycle dev vs release stable* ci-dessous).

## Cycle dev vs release stable

Le repo suit un cycle dev `AAAA.M.N.9000` entre les releases stables.
**Le suffixe `.9000` est réservé au développement et ne bouge pas** :
entre deux releases, `DESCRIPTION` porte `….9000` et y reste ; jamais
`.9001`, `.9002`, etc. (règle de Pascal du 2026-12-05, commune à tous
les projets). Quand un chantier est complet (épaississement clos,
hardening fini, etc.), on bumpe en `vAAAA.M.N` stable et on crée le
tag + release GitHub ; le cycle suivant repart à `.9000`. (Jusqu’au
2026-12-05, chaque commit fonctionnel poussait le quatrième segment,
`.9001`, `.9002`… : c’est abandonné ; la version `.9003` en cours reste
jusqu’à la prochaine release.)

## Règles de cohérence

- Pour une version **stable**, DESCRIPTION = tête de NEWS.md =
  CITATION.cff (vérifié en CI par `version-consistency`). Le tag et la
  release, posés automatiquement par `release.yml`, en découlent et sont
  identiques par construction.
- Vérifier que la page de documentation (pkgdown) est aussi à jour de la
  version et de ses tags.
- Toujours demander confirmation avant une release qui contient des
  changements cassants (ex-« bump majeur »).
- Quand un changement implique aussi `nemeton`, faire les deux releases
  dans l’ordre cœur → app (l’app dépend du cœur, jamais l’inverse).

## Suivi du cœur `nemeton` via `Remotes` — `@*release` (restauré, pak ≥ 0.11.1)

Forme courante :
`Remotes: pobsteta/nemeton@*release, pobsteta/foretaccess@*release, r-lidar/lasR`.
`@*release` résout le **tag de release le plus élevé** de chaque dépôt :
l’app tire donc les **releases STABLES du cœur** (ex. `nemeton 0.168.1`,
`foretaccess 1.24.0`), sans code de cycle dev non publié et sans pin
manuel. Historique : `@main` avant v0.38.0, pin `@vX.Y.Z` de v0.38.0 à
v0.38.7, `@*release` de v0.38.8 jusqu’à ce qu’il casse pak (0.11.0),
**forme sans ref** (`main`) de v0.115.10 à v0.118.x, puis **retour à
`@*release`** dès que pak l’a re-supporté.

> ✅ **`@*release` refonctionne depuis pak 0.11.1** (vérifié 2026-07-26
> : résolution du DESCRIPTION complet OK, 174 paquets, `nemeton@0.168.1`
> / `foretaccess@1.24.0`). ⚠️ **Il CASSAIT avec pak 0.11.0** (« the
> condition has length \> 1 » dans `pkgdepends`, install de
> `nemeton`/`foretaccess`/`nemetonshiny` impossible — incident v0.115.9,
> corrigé v0.115.10 par la forme sans ref). **Si un poste a pak ≤
> 0.11.0**, repasser en forme sans ref (`pobsteta/nemeton`) ou pinner
> `@vX.Y.Z`. Vérifier avant tout doute :
> `Rscript -e 'pak::pkg_deps("pobsteta/nemeton@*release", dependencies=FALSE)'`.

Conséquences pratiques :

- **Pas de bump `Remotes:` après une release cœur.** `@*release` suit
  automatiquement le dernier tag : dès qu’une release
  `nemeton`/`foretaccess` est publiée, l’app la tire sans intervention.
  (C’est justement l’avantage retrouvé sur la forme sans ref, qui tirait
  `main` — cycle dev instable.)
- **Fige des états STABLES par construction** (tags de release), là où
  la forme sans ref pouvait tirer du code non publié. Pour figer une
  version précise malgré tout, pinner `@vX.Y.Z` ou `renv::snapshot()`
  côté projet utilisateur.
- **Le plancher `Imports: nemeton (>= X.Y.Z)`** reste le **minimum** que
  le code app exige (garde-fou contre un cœur déjà installé trop ancien)
  — bumpé seulement quand l’app consomme une nouvelle API cœur
  (`chore(deps):`), jamais « pour suivre » la dernière version.
- **Vérifier la version `nemeton` avant tout travail cœur↔︎app** :
  `gh release list --repo pobsteta/nemeton`, vérifier que la fonction
  visée est exposée dans un **tag de release** (pas seulement sur
  `main`, puisque `@*release` ne tire que les tags) ; ne bumper
  `Imports:` que si l’app exige cette version comme minimum strict.
- **Règle 11 (ordre cœur → app)** toujours valable pour les changements
  d’API : on release/merge d’abord côté `nemeton`, puis l’app consomme.
- **Développement local** :
  `pkgload::load_all("/home/pascal/dev/nemeton")` ou
  `pak::local_install("/home/pascal/dev/nemeton")` court-circuitent
  GitHub — le développeur teste contre son arbre cœur local.

## Workflow de push (branche dev → main)

Le workflow est en **deux temps** et doit être suivi systématiquement.

### Temps 1 — Push sur la branche dev (automatique)

Par défaut Claude pousse **toujours** sur la branche de développement
imposée par la session (ex. `claude/fix-action-plan-data-9wgpI`). Ce
push **ne nécessite pas** de confirmation supplémentaire — c’est le
fonctionnement nominal.

Lors d’un commit fonctionnel sur la branche dev, Claude laisse la
version en `.9000` (jamais `.9001`, `.9002`, etc.) conformément à la
section *Cycle dev vs release stable*, met à jour `NEWS.md` localement,
commit, puis `git push -u origin <branche-dev>`. Pas de tag, pas de
release GitHub à cette étape.

### Temps 2 — Merge vers `main` + release (sur autorisation)

**Après chaque push réussi sur la branche dev**, Claude **doit
systématiquement demander** à l’utilisateur via une question dédiée s’il
faut merger sur `main` et déclencher la release. Le récapitulatif
présenté doit contenir, en suivant les règles déjà décrites dans
*Consignes de release* et *Règles de cohérence* :

1.  La **branche source** (ex. `claude/fix-action-plan-data-9wgpI`) et
    le ou les commits concernés (SHA + sujet).
2.  Le **bump de version stable** proposé (`X.Y.Z` → `X.Y.Z+1` patch /
    `X.Y+1.0` minor / `X+1.0.0` major) déduit du type Conventional
    Commit (`fix:` / `feat:` / `BREAKING CHANGE:`). Pour un bump
    **majeur**, demander une confirmation supplémentaire explicite
    (cf. *Règles de cohérence*).
3.  Les **fichiers de version** à mettre à jour : `DESCRIPTION`,
    `NEWS.md` (résumé de l’entrée datée), `CITATION.cff` si présent,
    `CHANGELOG.md` si présent (section `[X.Y.Z] - YYYY-MM-DD` avec
    Added/Changed/Fixed/Removed).
4.  Le **tag git annoté** prévu (`git tag -a vX.Y.Z -m "Release X.Y.Z"`)
    et son push (`git push origin vX.Y.Z`).
5.  La **release GitHub** prévue
    (`gh release create vX.Y.Z --generate-notes`).
6.  L’impact sur le **`PLAN.md` du repo `nemeton`** : case à cocher +
    entrée datée du journal mentionnant `nemetonshiny@SHA` et le cycle
    dev (cf. *Consignes de release* étape 8).
7.  Toute release couplée côté `nemeton` requise par l’ordre **cœur →
    app** (l’app dépend du cœur, jamais l’inverse).
8.  Vérification que les **badges du README** et la **doc pkgdown**
    pointent vers la nouvelle version.

Tant que l’utilisateur n’a pas explicitement autorisé ce temps 2, Claude
**ne fait pas** : `git checkout main`, `git merge`,
`git push origin main`, `git tag -a vX.Y.Z`, `git push origin vX.Y.Z`,
ni `gh release create`.

Une autorisation vaut **pour la seule release récapitulée** : chaque
nouveau cycle (nouveau push dev → nouvelle question de merge) demande
une nouvelle confirmation.

## Règles strictes

1.  **Aucune logique métier** dans `nemetonshiny` (indicateurs,
    familles, NDP). Tout passe par `nemeton`.

2.  Aucune logique métier dans `R/mod_*.R` non plus — les modules
    consomment `R/service_*.R`.

3.  **i18n obligatoire** : `i18n$t("clé")` partout, jamais de littéral.

4.  **Encodage `\uXXXX`** pour les caractères accentués dans les sources
    R (`utils_i18n.R` notamment).

5.  Chaque nouvelle fonction exportée a un test dans `tests/testthat/`.

6.  Les rasters et le LiDAR ne sont JAMAIS stockés en DB (ADR-002) —
    seulement les agrégats.

7.  Pas de dépendance inverse : `nemeton` n’importe JAMAIS
    `nemetonshiny`.

8.  Pas de secret en dur : OAuth, API LLM, DB → variables
    d’environnement (`.Renviron` gitignore).

9.  Pas de [`print()`](https://rdrr.io/r/base/print.html) /
    [`cat()`](https://rdrr.io/r/base/cat.html) /
    [`message()`](https://rdrr.io/r/base/message.html) en code de prod :
    passer par `cli::cli_*` ou
    [`shiny::showNotification`](https://rdrr.io/pkg/shiny/man/showNotification.html)
    selon contexte.

10. Quand je travaille sur une tâche longue, maintenir le `PLAN.md` du
    repo `nemeton` à jour à chaque étape terminée (chantier en cours +
    journal).

11. **Push branche dev = automatique ; merge `main` + tag + release =
    autorisation explicite**. Après chaque push réussi sur la branche
    dev, Claude doit systématiquement demander s’il faut merger sur
    `main` en présentant le récapitulatif décrit dans *Workflow de push
    (branche dev → main)*. Sans autorisation explicite, jamais de
    `git push origin main`, jamais de tag, jamais de
    `gh release create`, jamais de merge.

12. **Ne jamais MODIFIER le repo `nemeton` (cœur) depuis cette
    session.** Cette session de développement est dédiée à
    `nemetonshiny` (`/home/pascal/dev/nemetonshiny`). Si une
    modification cœur (`nemeton`) est nécessaire — nouvelle fonction
    exportée, fix d’un helper interne, bump cycle dev cœur, mise à jour
    du `PLAN.md` cœur, correction d’une spec, etc. — Claude doit
    **s’arrêter et demander à l’utilisateur d’ouvrir une nouvelle
    instance de dev sur le dépôt `/home/pascal/dev/nemeton`** avec les
    instructions précises (signature de fonction, contenu attendu,
    tests, NEWS, PLAN).

    **Interdit** : `Edit` / `Write` sur `/home/pascal/dev/nemeton/**`,
    `cd /home/pascal/dev/nemeton`, toute commande `git` côté cœur
    (`checkout`, `add`, `commit`, `push`, `branch`…), et toute commande
    shell qui écrit dans l’arbre cœur (`sed -i`, `mv`, `rm`, redirection
    `>`).

    **Autorisé, en lecture seule** : `Read` / `cat` / `grep` / `ls` sur
    `/home/pascal/dev/nemeton/**`, et la **copie SORTANTE** d’un fichier
    cœur vers ce repo ou vers le scratchpad
    (`cp /home/pascal/dev/nemeton/... → ici`). C’est ce qui permet de
    lire les briefs d’intégration (cf. *Briefs d’intégration*) et de
    rapatrier une spec pour la consulter. La copie ENTRANTE (vers
    l’arbre cœur) reste interdite : elle écrit côté cœur.

    Raison de la restriction : **modifier** deux repos en parallèle dans
    la même session brouille l’état du shell, désynchronise le suivi des
    branches, et rend les récap de push ambigus pour l’utilisateur. Lire
    n’a aucun de ces effets — et l’interdire contredisait la section
    *Briefs d’intégration*, qui demande justement de lire
    `nemeton/specs/**/brief-nemetonshiny*.md`. Garder une session = un
    repo **qu’on écrit**.

## Pilotage (méthode de l’Impératrice)

Le projet est piloté selon **la méthode de l’Impératrice** de Pascal
Obstétar (plugin `imperatrice`, méthode : skill `imperatrice:methode`),
installée le 2026-10-24.

### Rôle de l’orchestrateur

La session principale est **l’orchestrateur** : elle tient l’étape
d’**Accompagnement** (confier, suivre, dire). **Pascal garde les rênes,
la décision et l’effort.**

- L’orchestrateur ne code pas lui-même les missions qu’il confie : il
  les prépare, les confie aux agents du plugin, suit et intègre.
- Les sous-agents ne lancent pas d’autres sous-agents : **toute
  délégation passe par l’orchestrateur.**
- Une question de sens, de périmètre ou de valeur n’est jamais tranchée
  par l’IA : elle est préparée et posée à Pascal. **L’IA propose, Pascal
  tranche et assume.**

### Sources de vérité du pilotage

`docs/` est la sortie pkgdown (ignorée par git) : les fichiers que la
méthode place dans `docs/` vivent ici dans **`pilotage/`**.

| Information | Source unique |
|----|----|
| La méthode, les agents, les commandes, les gabarits | plugin `imperatrice` |
| Ce qu’on construit, pour qui | `pilotage/brief.md` puis `pilotage/spec.md` |
| Les décisions d’architecture de l’app | `pilotage/adr/NNNN-titre.md` (plateforme : `platform_nemeton/docs/`) |
| L’équipe validée, le plafond humain | `pilotage/equipe.md` |
| Les missions | `pilotage/missions/NNN-titre.md` |
| L’avancement | `pilotage/kanban.md` |
| La mémoire du projet | `pilotage/journal.md` — **ajout seul, on n’efface jamais** |

Un lien plutôt qu’une copie. Si une information existe à deux endroits,
l’un des deux est faux.

### Déroulé

`/imperatrice:brief` (porte n° 1 : Pascal valide brief et spec) →
`/imperatrice:mission` (porte n° 2 : Pascal valide l’équipe) →
`/imperatrice:boucle` (porte n° 3 : Pascal valide chaque PR vers `main`)
→ `/imperatrice:bilan`.

### Règles techniques de la méthode

- **Pas de code sans tests.** Commande de tests : `.claude/test-command`
  (écrite au `/brief`).
- **Formats ouverts, logiciels libres** de préférence (test du
  successeur).
- **Jamais de push direct sur `main`** : tout passe par une PR (déjà
  imposé par la protection de branche, cf. *Consignes de release*).
