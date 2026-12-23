# Mission 087 — Onglet ICD du suivi sanitaire

> Archive versée le 2026-12-10 : fiche écrite le 2026-11-28 dans une copie locale jamais versée. Ce numéro suit la numérotation du pilotage commun, pas celle de ce dépôt. La mission a été menée sous le numéro 088 de nemetonplateforme (`pilotage/missions/088-nemetonshiny-onglet-icd.md`), fusionnée dans nemetonshiny #352. La fiche n’a pas été mise à jour depuis.

> Créée par l'orchestrateur le 2026-11-28 (Pascal : « oui », après avoir constaté sur 3838
> qu'il n'y a pas d'onglet ICD). Solde
> `/home/pascal/dev/nemeton/specs/071-icd-decoloration/brief-nemetonshiny.md` — **le lire en
> entier** (lecture seule sur le cœur ; le copier dans le scratchpad au besoin).

## Mission

**En une phrase :** ajouter au suivi sanitaire un onglet « ICD » après RECONFORT qui calcule
l'indice composite de décoloration par le cœur, l'affiche en carte (niveaux 0-4), présente au
clic les graphiques des cinq indices et de l'ICD, le compare à FAST, et dont les poids se règlent
par projet dans Sources & paramètres ; plus l'étape `sante_icd` de « Tout calculer ».

## État du cœur

nemeton **v2026.11.47 taguée et installée** : `run_icd_decoloration()`, `read_icd_raster()`,
`read_icd_pixel_series()`, `comparer_fast_icd()`, `icd_indices()`, `icd_poids_defaut()`,
`icd_poids_valider()`. L'arbre local `/home/pascal/dev/nemeton` est **plus ancien** (2026.11.45) :
lire les signatures et la doc dans le paquet **installé** (`args()`, `tools::Rd_db("nemeton")`),
pas dans l'arbre. Ne jamais écrire dans `/home/pascal/dev/nemeton`.

À noter : `run_icd_decoloration()` a un argument `source_s2` ; **ne pas le câbler ici** (mission
088, choix THEIA / Sen2Cor). Le laisser à sa valeur par défaut.

## Travail attendu

Les §§ 1 à 5 du brief, sans rien retrancher :

1. `R/service_icd.R` : appels au cœur, `project_icd_poids()` / `set_project_icd_poids()`
   (métadonnées projet), aucune logique métier.
2. `R/mod_monitoring.R` : `nav_panel(value = "pixel_map_icd")` juste après
   `pixel_map_reconfort` (ligne ~462 ; suivre aussi la liste `reconfort_tabs` ~718 et le
   `nav_select` pour que la navigation reste juste) ; `input_task_button` + `ExtendedTask` +
   `future_promise` sur le modèle RECONFORT ; notification de progression retirée et chrono
   arrêté en fin, arrêt, annulation et erreur (même nettoyage centralisé que la mission 072) ;
   carte, sélecteur d'année, pixels sans ICD transparents avec leur nombre et leur motif.
3. Modale au clic : les deux graphiques plotly décrits au § 2 du brief.
4. Bloc « Comparaison avec FAST » (§ 3), message clair si FAST n'a pas tourné.
5. `R/mod_sources_config.R` : section des poids (§ 4), `deny_if_readonly`, invalidation des
   résultats affichés quand les poids changent.
6. `R/service_pipeline.R` : étape `sante_icd` après `sante_reconfort` (Pascal l'a confirmé le
   2026-11-26), sautée avec motif sans zone ou si le calcul tourne déjà.
7. `DESCRIPTION` : `nemeton (>= 2026.11.47)`.

## Tests

Ceux listés au brief (« Règles de l'app à respecter »), `testServer` avec le cœur simulé par
`local_mocked_bindings(.package = "nemeton")`. Mutations rouges sur au moins : l'ordre des
onglets, la renormalisation affichée, l'invalidation après changement de poids, le retrait de la
notification à l'arrêt. Fichiers ciblés `timeout 540`, un par un. `grep -nP "[^\x00-\x7F]" R/*.R`
sans ajout (piège : Edit décode les `\uXXXX`). Clés i18n NMT ≤ 30 caractères.

## Versionnage

Cycle dev suivant de `main` (`2026.11.6.9024` → `.9025`), entrée NEWS (`feat`, nouveau
sous-onglet), section « Dépendances » pour le plancher.

## Moyens

- Homme : `dev` (sonnet), worktree depuis `origin/main`, branche neuve
  `claude/087-onglet-icd`.
- Relecteur sur la PR. Temps de la main : *appuyer*.
- Terrain : sur l'app 3838, Couchey ou la Colombière : calcul ICD, clic sur un pixel de hêtre,
  puis un de sapin (CRre absent), comparaison FAST après un FAST sur la même zone.
