# PLAN — Intégration des sources Theia / DATA TERRA (nemeton v0.40.0)

## Objectif

Câbler dans `nemetonshiny` la consommation des sources Theia exposées par
`nemeton` v0.40.0 pour que les 12 familles d'indicateurs se calculent en
NDP 0 à partir de données publiques Theia. Priorité : débloquer la famille
Production (P1 Volume, P2 Productivité, P3 Qualité) et E1 (Bois-énergie),
aujourd'hui en échec faute de CHM / d'inventaire fournis aux fonctions
`indicateur_*()` de `nemeton`.

## Rappel des règles (CLAUDE.md)

- Aucune logique métier dans l'app : on appelle les fonctions exportées de
  `nemeton`, on ne recalcule rien. La seule transformation tolérée est la
  conversion d'unités explicitement demandée (FORMSpoT décimètres → mètres).
- Tout texte UI passe par `i18n$t()` (FR/EN), nouvelles clés dans
  `R/utils_i18n.R`, accents en `\uXXXX`.
- Tests des modules via `testServer()`.

## Étapes

### A. DESCRIPTION
- [x] `Imports: nemeton (>= 0.40.0)`
- [x] `Remotes: pobsteta/nemeton@v0.40.0`

### B. Service Theia (`R/service_theia.R`, nouveau)
- [x] `theia_python_ready()` — vérifie `reticulate` + modules Python
      `teledetection` / `pystac_client`.
- [x] `theia_api_key_configured()` — vérifie `TLD_ACCESS_KEY` /
      `TLD_SECRET_KEY` ou `~/.config/teledetection/.apikey`.
- [x] `theia_save_api_key()` — persiste la clé (fichier `.apikey` + env vars
      de session).
- [x] `theia_status()` — agrège l'état du pré-requis (python_ok, key_ok,
      ready) pour l'UI et la gestion d'erreur.
- [x] `theia_compute_year()` — année cible FORMSpoT (option ou N-1).
- [x] `download_chm_theia()` — `load_theia_source("formspot", aoi, year)`
      puis `/ 10` (décimètres → mètres), `sanitize_chm()` avec les masques
      disponibles.
- [x] `download_theia_layers()` — charge fapar / snow / soil_moisture.
- [x] `theia_source_provenance()` — provenance / licence / consumed_by via
      `get_data_source()`.

### C. Service de calcul (`R/service_compute.R`)
- [x] Étape CHM Theia dans `download_layers_for_parcels()` : FORMSpoT
      utilisé quand LiDAR HD absent et que Theia est prêt, avant Open-Canopy.
- [x] `compute_single_indicator()` : passage de `species_field = "species"`,
      `fapar` (C2), `snow` / `soil_moisture` (R3) quand la fonction
      `nemeton` les accepte. `fvc` (A1) et `texture` (F1/F2) restent sur
      leur chemin legacy (OSO / SoilGrids) tant que les assets Theia
      correspondants ne sont pas confirmés côté `nemeton`.
- [x] Enrichissement BD Forêt (`species`/`age`) étendu à P1, P3, E1
      (auparavant P2 seul) — débloque la famille Production.

### D. UI configuration Theia (`R/mod_theia_config.R`, nouveau)
- [x] Lien navbar (engrenage) ouvrant une modale.
- [x] Saisie clé API THEIA + statut du pré-requis Python/reticulate.
- [x] Affichage provenance / licence des sources Theia.

### E. Gestion d'erreur
- [x] CHM Theia indisponible (Python/clé manquants) → dégradation propre,
      message i18n, le reste du calcul continue.

### F. Tests & i18n
- [x] Nouvelles clés i18n FR/EN dans `R/utils_i18n.R`.
- [x] `tests/testthat/test-service_theia.R`
- [x] `tests/testthat/test-mod_theia_config.R`

### G. Release
- [x] Bump `0.37.0` → `0.38.0` (feat: intégration Theia), NEWS.md.

## Journal

- 2026-05-20 — Câblage initial Theia / DATA TERRA, cycle dev 0.38.0.
- 2026-05-20 — Fix câblage CHM → P1/P2/P3/E1 : `age_field` transmis à
  P2, échec explicite i18n quand le CHM est absent. Cycle dev 0.38.1.
</content>
</invoke>

**Journal** — *2026-12-12* (release nemetonshiny 2026.12.5, ajout seul) : textes de l onglet « Valeur & risque » (mission 231), avec le cœur nemeton 2026.12.10 (correctifs du lot 1), à la demande de Pascal.

**Journal** — *2026-12-13* (release 2026.12.6, ajout seul) : release de la vue « Production de valeur » du lot 2 de « Valeur & risque », avec le cœur nemeton 2026.12.11, sous la délégation de Pascal.

**Journal** — *2026-12-15* (nemetonshiny, cycle 2026.12.6.9000, ajout seul) : mission 269, onglet UGF : colonnes « Type de gestion » et « Perte saisie » et « i » d information sur les quatre titres ; branche `mission/269`.

**Journal** — *2026-12-16* (release 2026.12.7, ajout seul) : release des missions 256, 257, 263, 265, 269, 270 et 271 (vues « Risque » et « Scénarios » de « Valeur & risque », onglet UGF, desserte au taux du domaine et typage par parts de longueur), avec le cœur nemeton 2026.12.18, sous la délégation de Pascal.

**Journal** — *2026-12-24* (release 2026.12.8, ajout seul) : release des 36 changements du cycle 2026.12.7.9000 (voir NEWS), dont l'ICD (#449 : option « normale des voisins », éteinte par défaut, et avertissement « mois incomplet »), avec le cœur nemeton 2026.12.27 déjà publié ; autorisée par Pascal le 2026-12-24.
