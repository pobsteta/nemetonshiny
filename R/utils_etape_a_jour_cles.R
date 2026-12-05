# Cles des quatre etapes (desserte, typage, correction LiDAR, accessibilite)
# -----------------------------------------------------------------------------
# Ce qui entre dans chaque cle est lu dans le code des modules :
#   desserte      : emprise (units_sf), moteur, rayon `buffer_km`, parametres
#                   `.desserte_params_projet()` (mod_desserte.R .lancer_desserte).
#   typage        : emprise, taux, horizon, voie ; AMONT = cle de desserte
#                   (mod_desserte.R .lancer_typage).
#   correction    : emprise, rayon `buffer_m_r()` (mod_accessibility.R
#                   .lancer_correction_lidar).
#   accessibilite : emprise, moteurs, rayon, reseau corrige utilise ou non ;
#                   AMONT = cle de correction quand le reseau corrige est
#                   utilise (mod_accessibility.R .lancer_accessibilite).
# Toutes embarquent la version des paquets moteurs (foretaccess, nemeton).
# Voir `utils_etape_a_jour.R` pour le mecanisme.

#' @noRd
.cle_etape_desserte <- function(aoi, engine, buffer_km, params) {
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi), moteur = engine,
                  buffer_km = buffer_km, params = params,
                  versions = .etape_versions_moteurs()))
}

#' @noRd
.cle_etape_typage <- function(cache_dir, aoi, taux, horizon, voie) {
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi), taux = taux,
                  horizon = horizon, voie = voie,
                  versions = .etape_versions_moteurs()),
             amont = list(desserte = .etape_cle_amont(cache_dir, "desserte")))
}

#' @noRd
.cle_etape_correction <- function(aoi, buffer_m) {
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi), buffer_m = buffer_m,
                  versions = .etape_versions_moteurs()))
}

#' @noRd
.cle_etape_accessibilite <- function(cache_dir, aoi, engines, buffer_m,
                                     use_corrected) {
  amont <- if (isTRUE(use_corrected)) {
    list(correction = .etape_cle_amont(cache_dir, "accessibilite_correction"))
  } else list()
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi),
                  engines = sort(as.character(engines)), buffer_m = buffer_m,
                  use_corrected = isTRUE(use_corrected),
                  versions = .etape_versions_moteurs()),
             amont = amont)
}
