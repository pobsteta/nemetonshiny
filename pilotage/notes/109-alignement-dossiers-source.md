# Mission 109 - note d'alignement (dossiers par source dans l'app)

Lecture faite sur `main` 60ba50a (2026.11.6.9036) et sur le coeur `nemeton` v2026.12.1. Elle vérifie, dans le code de l'app, la liste des appelants de l'inventaire du coeur (`specs/073-dossiers-par-source/inventaire.md`, § 3) et ce que l'amendement du 2026-11-30 et les décisions de Pascal du 2026-12-01 en font.

## Règles retenues

- Tout projet est rangé par source. L'app ne garde **aucune branche « non migré »** (décision de Pascal, 2026-12-01). Filet : migration à l'ouverture ; si elle n'aboutit pas (pas de marqueur `s2_disposition_projet()` = `"par_source"`), avertissement persistant et lancements désactivés.
- Le coeur ne lit et n'écrit par source que si l'option `nemeton.dossiers_par_source` est allumée : l'app l'allume **localement** autour de chaque appel (`.s2_avec_dossiers()`), et la transmet aux enfants plafonnés par `run_memory_capped(options =)` (dans `.run_capped()`, seul chemin des trois moteurs). Un seul helper, `service_source_s2.R`.
- La source passe **toujours** (`.source_s2_args(choix, methode)` : choix du projet, sinon `nemeton::s2_source_resoudre()`). Les chemins sont ceux de `nemeton::s2_dossier_source()`.
- Lire ne crée rien : un dossier de source n'est créé que par un lancement.

## Appelants vérifiés

| Appelant (avant) | Constat | Après |
|---|---|---|
| `service_source_s2.R` `.source_s2_dossier`, `.source_s2_dossier_lecture`, `.source_s2_horodatage` | devinent `_theia` et départagent par date | retirés ; `.source_s2_dossier_de()` / `_methode()` (règle du coeur) |
| `mod_monitoring.R` `.resolve_s2_cache_dir` | crée `sentinel2` à chaque rendu (risque M1) | `sentinel2_<source>`, `creer = TRUE` au lancement seulement |
| `.resolve_fordead_output_dir` | `fordead_theia` deviné | `fordead_<source>/output_zone_<id>` |
| `.reconfort_cache_dir` (+ module carte) | `<L>/reconfort`, `dir.exists` devant le coeur | racine sans suffixe donnée au coeur (il tire `reconfort_<source>`) ; dossier de travail `reconfort_<source>/output_zone_<id>` |
| `.fast_alert_cache_dir`, `.fast_alert_mask_cache_dir` | non suffixés | `fast_alert_<source>`, `fast_alert_mask_<source>` (le second est migré par le coeur ; `fast_alert` est un cache adressé par le contenu, recalculé) |
| témoin FAST | un seul dossier | écrit dans le dossier de la source **effective** ; lu : déclarée puis autre ; invalidé dans les deux au lancement |
| marqueur `engine_run.json` | `<L>/<moteur>/` (ancienne disposition) | `<L>/<moteur>_<source>/` ; vivant/arrêt : un marqueur par source |
| `mod_monitoring_*` (fordead, reconfort, fast_alerts, pixel_map, icd) | `dir.exists`, `.source_s2_dossier_lecture` | source + chemin suffixé, option locale, aucun `dir.exists` devant le coeur |
| `service_monitoring.R` (`.fast_ingest_coeur`, args FORDEAD/RECONFORT, `.reconcile_fordead_state`) | `source_s2` seulement si choisi | toujours ; reconcile lit déclarée puis autre |
| `service_icd.R` | `result_dir` non suffixé | `icd_<source>` ; temoin dans la source effective |
| `service_validation_sampling.R` (213, 521 d'origine) et `mod_validation_sampling.R` (~364 : B1) | `dir.exists` coupant l'aperçu après migration | retirés ; lecture par le coeur avec la source |
| `service_compute.R:591, 4120` (`build_spectral_diversity`, `build_s2_ndvi_layer`) | `<L>/sentinel2` | bandes de la source du projet (sinon l'autre) |

## Écarts et points à trancher (signalés, non tranchés)

1. **Bandes FAST : choix d'entrée.** Les cartes FAST sont *calculées* depuis les bandes, pas lues par un lecteur de repli : l'app prend le cache de bandes de la source déclarée s'il porte des scènes, sinon celui de l'autre (`.source_s2_fast_bandes()`), faute de quoi un run THEIA replié sur Sen2Cor n'afficherait plus rien. C'est un test sur une entrée de calcul, pas devant un lecteur.
2. **ICD : pas de repli de lecture** (le coeur n'en a pas pour l'ICD). Un ICD THEIA replié sur Sen2Cor est rangé dans `icd_sen2cor` et n'apparaît pas dans un projet déclaré THEIA ; la notification de fin de run le dit.
3. **`fast_sampling`** (plan de validation FAST) reste non suffixé : cache adressé par le contenu, hors liste du coeur ; lu par le coeur avec la source (ancien emplacement en dernier recours).
4. **Comparaison FAST/ICD** : l'app passait le cache `fast_alert` comme `cache_dir` de `read_fast_alert_raster()` (qui attend les bandes) ; corrigé en passant le cache de bandes.
5. `reconfort_resultat_existant()` rend la date lue dans l'identifiant de run, interprétée dans le fuseau de la machine ; l'app l'affiche en heure de Paris.
6. Limite connue du coeur (prewarm sans source effective) : brief déjà déposé côté nemeton, hors mission.

## Décisions de Pascal du 2026-12-01 (reprise 2)

- Noms de source : ceux déjà affichés par l'app (`s2_src_theia` « THEIA (MAJA) », `s2_src_sen2cor`), dans tous les libellés de la 109 ; repli et étiquette FAST sans parenthèses en cascade (« THEIA (MAJA) — source déclarée : Sen2Cor »). Les clés `s2_nom_*` sont retirées.
- « Lancer en <source> » reste `btn-primary`.
- Migration remise à plus tard (`occupe`) : l'observateur d'ouverture surveille les marqueurs des moteurs plafonnés (5 s) tant que l'état est `occupe`, et retente une seule fois quand aucun ne vit ; s'il échoue, l'état d'échec s'applique. Limite : l'ingestion FAST n'a pas de marqueur de moteur plafonné ; elle n'est pas vue comme « méthode en cours » (comme à l'ouverture).
- Lignes `inconnu` / `doublon` : nombre de dossiers et chemin du journal dans le résumé (toast d'avertissement), sans bloquer les lancements.
