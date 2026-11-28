# Mission 103 - note d'alignement (P4 dans l'app)

Lecture faite sur `origin/main` ac4cfc02c. Le brief a ete ecrit sans lire l'app ; ses noms de fichiers (plan d'actions) relevent de la partie B, hors mission.

| Sujet | Existant | Choix |
|---|---|---|
| Format des donnees UG | `data/ugs.json` ecrit par `save_ug_data()` (`R/service_project.R`), lu par `load_ug_data()` ; objet plat en colonnes, **sans version**. Colonnes facultatives ONF et `type_gestion` (mission 067) ecrites seulement si renseignees, normalisees par `.ug_onf_normaliser()` (`R/domain_ug.R`). | Meme patron pour `vocation` et `perte_saisie`. Version de schema 2 en enveloppe `{schema_ug, ugs}`, **ecrite seulement quand une vocation ou une perte est declaree** ; sinon fichier plat identique a l'ancien (version 1 implicite). Lecture stricte (`.ug_schema_lire()`), migration `.ug_migrer()`. |
| Service qui appelle les indicateurs | `compute_all_indicators()` (`R/service_compute.R`) calcule les valeurs brutes une a une ; la normalisation se fait a l'agregation (`.add_normalized_indicators()`, `normalize_indicator()`). | P4 est **hors de cette boucle** : `R/service_p4.R` le calcule a la demande depuis `indicators_sf` et `ugs`, avec `R*_norm` par `normalize_indicator()`. Aucun nouvel indicateur dans `list_available_indicators()`, donc rien ne change pour un projet existant. |
| Famille P | `mod_family.R`, panneau `production_ifn_panel` propre a P. | Panneau `p4_panel` a cote, via `service_p4.R`. |
| Synthese | `mod_synthesis.R`, `project_family_scores()` (`service_synthesis.R`). | Carte `p4_synthese` sous la synthese. **P4 entre dans `famille_production`** (decision de Pascal, relecture) : `add_p4_to_indicators()` ajoute la colonne `indicateur_p4_rendement_net` (valeur brute) dans `project_family_scores()` avant `.add_normalized_indicators()`, pour les seules UGF avec vocation et P4 calcule ; `create_family_index()` du coeur fait le reste. Sans vocation, la table est inchangee. |
| Export | `export_geopackage` / `download_gpkg` (`mod_synthesis.R`) ; `prepare_report_data()` + `inst/quarto/report_template.qmd`. | Colonnes jointes par `p4_ajouter_colonnes()` ; bloc `p4` du rapport. Le repli PDF sans Quarto et `projet_gpkg()` (API) ne portent pas P4. |

## Relecture (correctifs)

- Une UGF sans vocation, dans un projet qui en declare ailleurs, est ecartee avant l'appel du coeur (`p4_declaree = FALSE`) : pas de decision, pas de signal, hors synthese, ruine, Pareto et famille P.
- `schema_ug` : 1 explicite accepte ; 2.5, nul, vide, `{}`, `[]` refuses (`nemetonshiny_schema_ug_invalide`) ; version future (`nemetonshiny_schema_ug_futur`) : fichier mis de cote et notification i18n dans l'onglet UGF.
- `p4_calculer()` ne leve jamais ; `p4_colonnes_export()` garantit l'export sans P4 en cas d'echec. Sans source (`skipped_no_p4_source` ou P4 tout NA) : `p4_err_sans_source`. Tous les avertissements du coeur sont consommes par le service.
