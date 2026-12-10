# Mission 088 — Choisir THEIA ou Sen2Cor, méthode par méthode, dans le suivi sanitaire

> Archive versée le 2026-12-10 : fiche écrite le 2026-11-28 dans une copie locale jamais versée. Ce numéro suit la numérotation du pilotage commun, pas celle de ce dépôt (le 088 de nemetonplateforme est l’onglet ICD). Pour la suite donnée au choix de la source Sentinel-2, voir les missions 096 et 189 de nemetonplateforme. La fiche n’a pas été mise à jour depuis.

> Créée par l'orchestrateur le 2026-11-28. Pascal ne trouvait pas ce choix dans l'app sur 3838 ;
> le 2026-11-28 il a décidé **« un par méthode »** (un sélecteur pour chaque méthode, pas un
> sélecteur global). Aucun brief cœur → app n'existe pour cette fonction : la fiche s'appuie sur
> l'API du cœur **installé**.

## Mission

**En une phrase :** chaque méthode du suivi sanitaire (FAST, FORDEAD, RECONFORT, ICD) a son
sélecteur « Source Sentinel-2 : THEIA / Sen2Cor », qui part de la source sur laquelle la méthode
est calée, est enregistré par projet, est transmis au cœur par `source_s2`, et fait afficher la
mention du cœur dès qu'on s'écarte du calage.

## État du cœur

nemeton **v2026.11.47 taguée et installée**. L'arbre local `/home/pascal/dev/nemeton` est plus
ancien (2026.11.45) et ne contient pas ce code : lire signatures et doc dans le paquet installé
(`args()`, `tools::Rd_db("nemeton")`). Ne jamais écrire dans `/home/pascal/dev/nemeton`.

- `source_s2 = NULL` (défaut) dans `read_fast_alert_raster()`, `run_fordead_dieback()`,
  `run_reconfort_dieback()`, `run_icd_decoloration()` et `ingest_sentinel2_timeseries()`.
- Valeurs : `"theia"`, `"sen2cor"` (`nemeton:::.S2_SOURCES`, interne : ne pas l'appeler, coder
  les deux valeurs dans l'app ou les déduire de l'export).
- `nemeton::s2_source_resoudre(methode = c("reconfort","fast","fordead","icd"), source_s2)`
  rend `source_s2` (effective), `defaut`, `calee_sur`, `mention` (texte, `NA` si sur le calage).
  Mesuré le 2026-11-28 : RECONFORT calé sur THEIA ; FAST, FORDEAD, ICD calés sur Sen2Cor.
- Piège à éclaircir en lisant la doc : `run_reconfort_dieback()` a déjà
  `acquisition = c("fenetre","archive","sen2cor")` et `correction_sen2cor`. Établir comment
  `source_s2` et `acquisition` se combinent et ne pas proposer à l'utilisateur deux réglages
  contradictoires. **En cas de doute, s'arrêter et le signaler à l'orchestrateur** plutôt que de
  trancher.
- L'ingestion `ingest_sentinel2_timeseries()` sert FAST (et peut-être d'autres) : vérifier
  quelle source elle doit recevoir pour que le cache lu par FAST soit celui de la source choisie.

## Travail attendu

1. Service (`R/service_monitoring.R` ou un `R/service_source_s2.R`) : `project_source_s2(methode)`
   / `set_project_source_s2(methode, valeur)` dans les métadonnées projet ; valeur absente →
   `NULL` (le cœur applique son calage) ; enveloppe de `s2_source_resoudre()`.
2. UI : un sélecteur par méthode, **dans le panneau de chaque méthode** (à côté du bouton de
   calcul), libellés i18n, valeur initiale = source effective rendue par le cœur. Si la mention
   n'est pas `NA`, l'afficher sous le sélecteur (texte du cœur, il est déjà rédigé). Pas de
   sélecteur global.
3. Transmettre la valeur à chaque appel du cœur : FAST (`R/mod_monitoring_fast_alerts.R`,
   `R/service_monitoring.R` ~408 pour l'ingestion), FORDEAD, RECONFORT (`R/mod_monitoring.R`),
   ICD (selon l'avancement de la mission 087 : si 087 est déjà mergée, câbler ; sinon le noter
   dans la PR et l'orchestrateur reportera dans 087).
4. Changer la source invalide les résultats affichés de cette méthode (« source modifiée,
   relancer le calcul »), comme les poids ICD de la mission 087. Lecture seule respectée
   (`deny_if_readonly`).
5. « Tout calculer » (`R/service_pipeline.R`) relit la source enregistrée de chaque méthode.

## Tests

`testServer`, cœur simulé (`local_mocked_bindings(.package = "nemeton")`) : valeur initiale =
calage (THEIA pour RECONFORT, Sen2Cor pour les autres) ; choix enregistré puis relu après
rechargement du projet ; `source_s2` reçu par chaque fonction du cœur (contrôle des arguments du
mock) ; mention affichée hors calage et absente sur le calage ; résultats invalidés au changement ;
lecture seule. Mutations rouges : ne pas transmettre `source_s2` à une méthode ; inverser le
défaut. Fichiers ciblés `timeout 540`, un par un. `grep -nP "[^\x00-\x7F]" R/*.R` sans ajout.
Clés i18n NMT ≤ 30 caractères.

## Versionnage

Cycle dev suivant de `main`, NEWS (`feat`), plancher `nemeton (>= 2026.11.47)`.

## Moyens

- Homme : `dev` (sonnet), worktree depuis `origin/main`, branche neuve
  `claude/088-source-s2-par-methode`. Peut tourner en parallèle de 087 (mêmes fichiers
  `mod_monitoring.R` / `service_pipeline.R` : l'orchestrateur résout l'ordre de merge, 087 d'abord).
- Relecteur sur la PR. Temps de la main : *appuyer*.
- Terrain : sur 3838, FAST en Sen2Cor puis THEIA sur la même zone (mention affichée, résultats
  différents), RECONFORT reste en THEIA par défaut.
