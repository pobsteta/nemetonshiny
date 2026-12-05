# Cles des etapes reGeneration de « Tout calculer » (mission 164)
# -----------------------------------------------------------------------------
# Suite de `utils_etape_a_jour_cles.R` (mecanisme : `utils_etape_a_jour.R`).
# Entrees lues dans le code (service_regeneration.R, mod_regeneration.R) :
#   regen_annees  : emprise (`units`), fichier E-OBS `tx` du cache global,
#                   fenetre d'annees `.regen_eobs_years()` (change chaque
#                   janvier : peremption naturelle, sans duree de validite),
#                   `year_window` (run_regeneration_detect_years).
#                   RESULTAT = les deux annees, gardees dans `extra` de la cle.
#   regen_eobs_rr / regen_eobs_tg : PAS de cle. `load_eobs_source()` rend le
#                   fichier du cache GLOBAL deja telecharge (4,3 Go une fois pour
#                   toutes) : le seul vrai travail est le telechargement, que le
#                   coeur evite deja ; le reste (lecture + reduction) est court
#                   et son resultat n'est pas garde. Le fichier .nc entre en
#                   revanche dans la cle de climat, qui le lit.
#   regen_gel     : emprise, annees EFFECTIVES (cfg$year_*), fenetre `doy_range`,
#                   `buffer_m` (rayon climat), MNT, versions (meteoland inclus) ;
#                   AMONT = calcul_id de regen_annees. Resultat present = r7.gpkg.
#                   (run_regeneration_frost, service_regeneration.R)
#   regeneration  : emprise + `ug_id`, annees effectives, champs de `cfg` lus par
#                   `run_regeneration_engine` (forest_type, forcing, ewm,
#                   rooting_depth_cm, lai_max, budburst, leaf_fall, resolution),
#                   mosaique/dalles LiDAR (grille de vegetation) ; AMONT =
#                   calcul_id de regen_annees. Le moteur ne lit PAS R7 : la
#                   couche gel est reportee a la lecture par `.regen_attach_r7()`,
#                   d'ou pas de dependance vers regen_gel.
#   regen_climat  : UNE cle par source (eobs, chelsa, safran) : emprise, rayon,
#                   periode, fichiers E-OBS globaux (source eobs).

.REGEN_PAQUETS_MOTEURS <- c("foretaccess", "nemeton", "microclimf", "meteoland")

#' @noRd
.regen_etape_cache_dir <- function(project_path) {
  file.path(project_path, "cache", "regeneration")
}

# Identite du fichier E-OBS du cache global (ou ancien cache projet), ou "absent".
#' @noRd
.etape_identite_eobs <- function(project_path, var) {
  f <- tryCatch(regen_eobs_cached_nc(project_path, var), error = function(e) NULL)
  .etape_identite_fichier(f) %||% "absent"
}

# Identite des candidats MNT (memes chemins que `.resolve_regen_dem`).
#' @noRd
.etape_identite_mnt <- function(project_path) {
  layers <- file.path(project_path, "cache", "layers")
  f <- c(file.path(project_path, "cache", "regeneration", "dem.tif"),
         file.path(project_path, "lidar_mnt_mosaic.tif"),
         file.path(layers, c("lidar_mnt_mosaic.tif", "lidar_mnt.tif", "dem.tif")))
  vapply(f, function(x) .etape_identite_fichier(x) %||% "absent", character(1),
         USE.NAMES = FALSE)
}

#' @noRd
.cle_etape_regen_annees <- function(aoi, project_path, year_window = 10L) {
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi),
                  eobs_tx = .etape_identite_eobs(project_path, "tx"),
                  annees_fenetre = .regen_eobs_years(year_window),
                  year_window = as.integer(year_window),
                  versions = .etape_versions_moteurs(.REGEN_PAQUETS_MOTEURS),
                  logique = .etape_version_logique("regen_annees")))
}

# `annees` : list(moyenne, canicule) EFFECTIVES (detectees ou saisies).
#' @noRd
.cle_etape_regen_gel <- function(cache_dir, aoi, project_path, annees,
                                 buffer_m, doy_range = c(60L, 180L)) {
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi),
                  annees = c(annees$moyenne, annees$canicule),
                  doy_range = as.integer(doy_range), buffer_m = buffer_m,
                  mnt = .etape_identite_mnt(project_path),
                  versions = .etape_versions_moteurs(.REGEN_PAQUETS_MOTEURS),
                  logique = .etape_version_logique("regen_gel")),
             amont = list(annees = .etape_cle_amont(cache_dir, "regen_annees")))
}

# `cfg` : la liste passee au moteur (`.lancer_moteur_regen`).
#' @noRd
.cle_etape_regeneration <- function(cache_dir, aoi, project_path, cfg) {
  champs <- c("year_moyenne", "year_canicule", "forest_type", "forcing", "ewm",
              "rooting_depth_cm", "lai_max", "budburst", "leaf_fall", "resolution")
  # `NULL` est une valeur legitime (ex. ewm NULL = SoilGrids) : la ramener a
  # une chaine, sinon `.etape_cle()` la prendrait pour une entree manquante.
  p <- lapply(stats::setNames(champs, champs), function(k) {
    v <- cfg[[k]]
    if (is.null(v) || length(v) == 0L) "defaut" else v
  })
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi),
                  attributs = .etape_empreinte_attributs(aoi, "ug_id"),
                  params = p,
                  lidar = .etape_entrees_lidar(project_path),
                  versions = .etape_versions_moteurs(.REGEN_PAQUETS_MOTEURS),
                  logique = .etape_version_logique("regeneration")),
             amont = list(annees = .etape_cle_amont(cache_dir, "regen_annees")))
}

# Nom d'etape (et de fichier de cle) d'une carte climat.
#' @noRd
.etape_regen_climat_nom <- function(source) paste0("regen_climat_", source)

#' @noRd
.cle_etape_regen_climat <- function(aoi, project_path, source, rayon_km, periode) {
  fichiers <- if (identical(source, "eobs")) {
    list(tx = .etape_identite_eobs(project_path, "tx"),
         rr = .etape_identite_eobs(project_path, "rr"))
  } else "sans"
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi), source = source,
                  rayon_km = as.numeric(rayon_km),
                  periode = .regen_climat_periode(periode)$tag,
                  fichiers_globaux = fichiers,
                  versions = .etape_versions_moteurs(.REGEN_PAQUETS_MOTEURS),
                  logique = .etape_version_logique("regen_climat")))
}

# Resultat de MOTEUR reGeneration degrade ? (`warnings` du moteur ;
# `.etape_resultat_degrade` lit `avertissements`, champ des moteurs desserte.)
#' @noRd
.etape_regen_moteur_degrade <- function(res) {
  !is.list(res) || length(res$warnings) > 0L
}

# Resultat gel degrade ? Seul `calculated` est un succes (sinon Tmin
# indisponible : R7 saute, rien a declarer a jour).
#' @noRd
.etape_regen_gel_degrade <- function(res) {
  !is.list(res) || !identical(res$r7_status, "calculated")
}

# Annees gardees avec la cle de regen_annees, ou NULL.
#' @noRd
.etape_regen_annees_gardees <- function(cache_dir) {
  x <- .etape_lire_cle(cache_dir, "regen_annees")
  m <- x$extra$moyenne; k <- x$extra$canicule
  if (is.null(m) || is.null(k)) NULL else list(moyenne = m, canicule = k)
}
