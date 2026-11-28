# Mission 103 - note d'alignement (P4 dans l'app)

Lecture faite sur `origin/main` ac4cfc02c. Le brief a ete ecrit sans lire l'app ; ses noms de fichiers (plan d'actions) relevent de la partie B, hors mission.

| Sujet | Existant | Choix |
|---|---|---|
| Format des donnees UG | `data/ugs.json` ecrit par `save_ug_data()` (`R/service_project.R`), lu par `load_ug_data()` ; objet plat en colonnes, **sans version**. Colonnes facultatives ONF et `type_gestion` (mission 067) ecrites seulement si renseignees, normalisees par `.ug_onf_normaliser()` (`R/domain_ug.R`). | Meme patron pour `vocation` et `perte_saisie`. Version de schema 2 en enveloppe `{schema_ug, ugs}`, **ecrite seulement quand une vocation ou une perte est declaree** ; sinon fichier plat identique a l'ancien (version 1 implicite). Lecture stricte (`.ug_schema_lire()`), migration `.ug_migrer()`. |
| Service qui appelle les indicateurs | `compute_all_indicators()` (`R/service_compute.R`) calcule les valeurs brutes une a une ; la normalisation se fait a l'agregation (`.add_normalized_indicators()`, `normalize_indicator()`). | P4 est **hors de cette boucle** : `R/service_p4.R` le calcule a la demande depuis `indicators_sf` et `ugs`, avec `R*_norm` par `normalize_indicator()`. Aucun nouvel indicateur dans `list_available_indicators()`, donc rien ne change pour un projet existant. |
| Famille P | `mod_family.R`, panneau `production_ifn_panel` propre a P. | Panneau `p4_panel` a cote, via `service_p4.R`. |
| Synthese | `mod_synthesis.R`, `project_family_scores()` (`service_synthesis.R`). | Carte `p4_synthese` sous la synthese. P4 **n'entre pas** dans `famille_production` (question de sens, voir rapport). |
| Export | `export_geopackage` / `download_gpkg` (`mod_synthesis.R`) ; `prepare_report_data()` + `inst/quarto/report_template.qmd`. | Colonnes jointes par `p4_ajouter_colonnes()` ; bloc `p4` du rapport. Le repli PDF sans Quarto et `projet_gpkg()` (API) ne portent pas P4. |
