# Cles des quatre etapes (desserte, typage, correction LiDAR, accessibilite)
# -----------------------------------------------------------------------------
# Ce qui entre dans chaque cle est lu dans le code des modules :
#   desserte      : emprise (units_sf), moteur, rayon `buffer_km`, parametres
#                   `.desserte_params_projet()` (mod_desserte.R .lancer_desserte).
#   typage        : emprise + attributs lus (volume P1, essences, ug_id), taux
#                   (voie « saisi » seulement), horizon, voie ; AMONT = identite
#                   du calcul de la desserte + du fichier `reseau_obj_*.rds`
#                   (mod_desserte.R .lancer_typage, run_desserte_typage).
#   correction    : emprise, rayon `buffer_m_r()`, mosaique LiDAR MNT, liste
#                   (nom, taille) des dalles LAZ (service_accessibility.R
#                   run_desserte_lidar_correction).
#   accessibilite : emprise, moteurs, rayon, reseau corrige utilise ou non ;
#                   AMONT (reseau corrige utilise) = identite du calcul de la
#                   correction + du fichier `desserte_corrigee.gpkg`.
# Toutes embarquent la version des paquets moteurs (foretaccess, nemeton) ET la
# version de la logique de calcul de l'etape (`ETAPE_VERSION_LOGIQUE`).
# Voir `utils_etape_a_jour.R` pour le mecanisme.

#' Version de la logique de calcul de chaque etape
#'
#' La version de l'app ne bouge plus (`.9000`) : un correctif qui change un
#' RESULTAT d'etape (pas seulement son affichage) doit incrementer ici la
#' constante de l'etape, sinon les projets deja calcules la garderaient
#' « a jour » sur l'ancien resultat.
#' @noRd
ETAPE_VERSION_LOGIQUE <- list(
  desserte = 1L,
  desserte_typage = 1L,
  accessibilite_correction = 1L,
  accessibilite = 1L,
  regen_annees = 1L,
  regen_gel = 1L,
  regeneration = 1L,
  regen_climat = 1L,
  indicateurs = 1L,
  sante_fast = 1L,
  sante_fordead = 1L,
  sante_reconfort = 1L,
  sante_icd = 1L,
  ia_synthese = 1L,
  ia_plan = 1L
)

#' @noRd
.etape_version_logique <- function(etape) ETAPE_VERSION_LOGIQUE[[etape]]

#' @noRd
.cle_etape_desserte <- function(aoi, engine, buffer_km, params) {
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi), moteur = engine,
                  buffer_km = buffer_km, params = params,
                  versions = .etape_versions_moteurs(),
                  logique = .etape_version_logique("desserte")))
}

# Colonnes de `parcelles` lues par le typage : volume (`P1` / nom persiste),
# essences (`species`) et `ug_id` (resolution de la SER).
.TYPAGE_COLONNES_LUES <- c("P1", "indicateur_p1_volume", "species", "ug_id")

#' @noRd
.cle_etape_typage <- function(cache_dir, aoi, taux, horizon, voie,
                              engine = "glouton", project_path = NULL,
                              seuils = DESSERTE_TYPAGE_SEUILS) {
  voie <- as.character(voie)[1]
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi),
                  attributs = .etape_empreinte_attributs(aoi, .TYPAGE_COLONNES_LUES),
                  # La voie « ifn » n'utilise pas le taux saisi.
                  # `.typage_preparer_ifn` lit la BD Foret quand `species` est vide.
                  bdforet = .etape_identite_fichier(
                    if (is.null(project_path)) NULL else
                      file.path(project_path, "cache", "layers", "bdforet.gpkg")) %||% "absent",
                  taux = if (identical(voie, "ifn")) "sans" else taux,
                  horizon = horizon, voie = voie,
                  # Seuils de classes : changer un seuil perime le typage, pas
                  # le reseau (la cle amont du reseau ne les contient pas).
                  seuils = as.numeric(seuils[c("secondaire", "primaire")]),
                  versions = .etape_versions_moteurs(),
                  logique = .etape_version_logique("desserte_typage")),
             amont = list(
               desserte = .etape_cle_amont(cache_dir, "desserte"),
               reseau = .etape_identite_fichier(
                 file.path(cache_dir, paste0("reseau_obj_", engine, ".rds")))))
}

#' Presence de la mosaique LiDAR MNT et liste (nom, taille) des dalles LAZ
#' @noRd
.etape_entrees_lidar <- function(project_path) {
  mosaique <- .etape_identite_fichier(.lidar_mnt_mosaique_valide(project_path))
  laz_dir <- if (is.null(project_path)) NULL else
    file.path(project_path, "cache", "layers", "lidar_nuage")
  laz <- if (!is.null(laz_dir) && dir.exists(laz_dir)) {
    f <- sort(list.files(laz_dir, pattern = "\\.(copc\\.)?laz$", full.names = TRUE))
    if (length(f)) list(nom = basename(f), taille = file.info(f)$size) else "aucune"
  } else "aucune"
  list(mosaique = mosaique %||% "absente", dalles = laz)
}

#' @noRd
.cle_etape_correction <- function(aoi, buffer_m, project_path = NULL) {
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi), buffer_m = buffer_m,
                  lidar = .etape_entrees_lidar(project_path),
                  versions = .etape_versions_moteurs(),
                  logique = .etape_version_logique("accessibilite_correction")))
}

#' @noRd
.cle_etape_accessibilite <- function(cache_dir, aoi, engines, buffer_m,
                                     use_corrected) {
  amont <- if (isTRUE(use_corrected)) {
    list(correction = .etape_cle_amont(cache_dir, "accessibilite_correction"),
         reseau_corrige = .etape_identite_fichier(.corrected_desserte_path(cache_dir)))
  } else list()
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi),
                  engines = sort(as.character(engines)), buffer_m = buffer_m,
                  use_corrected = isTRUE(use_corrected),
                  versions = .etape_versions_moteurs(),
                  logique = .etape_version_logique("accessibilite")),
             amont = amont)
}
