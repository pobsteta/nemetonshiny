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
#                   Resultat present = r7.gpkg. PAS de chainage sur le calcul_id de
#                   regen_annees : son seul resultat, ce sont les deux annees,
#                   deja dans la cle (une detection qui rend les memes annees ne
#                   doit pas relancer un calcul long).
#                   (run_regeneration_frost, service_regeneration.R)
#   regeneration  : emprise + `ug_id`, annees effectives, champs de `cfg` lus par
#                   `run_regeneration_engine` (forest_type, forcing, ewm,
#                   rooting_depth_cm, lai_max, budburst, leaf_fall, resolution),
#                   mosaique/dalles LiDAR, dossiers `lidar_mnt` / `lidar_mnh` (grille
#                   de `resolve_regen_lidar_grid`), etat de la cle CDS (vrai/faux) ;
#                   meme principe : pas de chainage sur regen_annees. Pas de cle si
#                   microclimf a ete saute (pas de `sensibilite` dans `cached`).
#                   Le moteur ne lit PAS R7 : la
#                   couche gel est reportee a la lecture par `.regen_attach_r7()`,
#                   d'ou pas de dependance vers regen_gel.
#   regen_climat  : UNE cle par source (eobs, chelsa, safran) : emprise, rayon,
#                   periode, fichiers E-OBS MENSUELS France (source eobs) lus par le
#                   coeur (cf. `regen_climat_eobs_pret`), pas les journaliers.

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

# Liste (nom, taille) des .tif d'un dossier de `cache/layers`.
#' @noRd
.etape_identite_dossier_tif <- function(project_path, dossier) {
  d <- file.path(project_path, "cache", "layers", dossier)
  f <- if (dir.exists(d)) sort(list.files(d, pattern = "\\.tif$", ignore.case = TRUE,
                                          full.names = TRUE)) else character(0)
  if (!length(f)) return("aucun")
  list(nom = basename(f), taille = file.info(f)$size)
}

# Identite du fichier E-OBS MENSUEL France du cache global (celui que lisent les
# cartes climat), ou "absent".
#' @noRd
.etape_identite_eobs_mensuel <- function(var, version = "33.0e") {
  dir <- tryCatch(file.path(nemeton::get_global_cache_dir(), "eobs"),
                  error = function(e) NULL)
  if (is.null(dir)) return("absent")
  .etape_identite_fichier(file.path(
    dir, sprintf("eobs_%s_mensuel_france_v%s.tif", var, version))) %||% "absent"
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
.cle_etape_regen_gel <- function(aoi, project_path, annees,
                                 buffer_m, doy_range = c(60L, 180L)) {
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi),
                  annees = c(annees$moyenne, annees$canicule),
                  doy_range = as.integer(doy_range), buffer_m = buffer_m,
                  mnt = .etape_identite_mnt(project_path),
                  versions = .etape_versions_moteurs(.REGEN_PAQUETS_MOTEURS),
                  logique = .etape_version_logique("regen_gel")))
}

# `cfg` : la liste passee au moteur (`.lancer_moteur_regen`).
#' @noRd
.cle_etape_regeneration <- function(aoi, project_path, cfg) {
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
                  grille = list(mnt = .etape_identite_dossier_tif(project_path, "lidar_mnt"),
                                mnh = .etape_identite_dossier_tif(project_path, "lidar_mnh")),
                  # Vrai/faux seulement, jamais la cle : sans elle ERA5 et
                  # microclimf sont sautes (service_regeneration.R:1094).
                  cds_pret = isTRUE(regen_cds_credentials_ready()),
                  versions = .etape_versions_moteurs(.REGEN_PAQUETS_MOTEURS),
                  logique = .etape_version_logique("regeneration")))
}

# Nom d'etape (et de fichier de cle) d'une carte climat.
#' @noRd
.etape_regen_climat_nom <- function(source) paste0("regen_climat_", source)

#' @noRd
.cle_etape_regen_climat <- function(aoi, project_path, source, rayon_km, periode) {
  fichiers <- if (identical(source, "eobs")) {
    list(tx = .etape_identite_eobs_mensuel("tx"), rr = .etape_identite_eobs_mensuel("rr"))
  } else "sans"
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi), source = source,
                  rayon_km = as.numeric(rayon_km),
                  periode = .regen_climat_periode(periode)$tag,
                  fichiers_globaux = fichiers,
                  versions = .etape_versions_moteurs(.REGEN_PAQUETS_MOTEURS),
                  logique = .etape_version_logique("regen_climat")))
}

# Resultat de MOTEUR reGeneration degrade ? Avertissement du moteur, OU
# microclimf saute par repli (grille LiDAR / cle CDS absente : seul
# `micro_skip_reason` le dit, rien dans `warnings`) -> pas de `sensibilite`
# dans `cached`.
#' @noRd
.etape_regen_moteur_degrade <- function(res) {
  !is.list(res) || length(res$warnings) > 0L || !("sensibilite" %in% res$cached)
}

# Resultat gel degrade ? Seul `calculated` est un succes (sinon Tmin
# indisponible : R7 saute, rien a declarer a jour).
#' @noRd
.etape_regen_gel_degrade <- function(res) {
  !is.list(res) || !identical(res$r7_status, "calculated")
}

# Une tache reussie peut ne RIEN avoir produit (serveur meteo en panne) : cle
# i18n de la raison, ou NULL si le resultat attendu est la. " Tout calculer "
# marque alors l'etape en echec (non bloquant).
#' @noRd
.regen_gel_vide <- function(res) {
  jours <- if (is.list(res)) res$units[["r7_gel_days"]]
  vide <- .etape_regen_gel_degrade(res) ||
    (!is.null(jours) && !any(is.finite(suppressWarnings(as.numeric(jours)))))
  if (!vide) return(NULL)
  if (is.list(res) && isFALSE(res$tmin_available)) "pipeline_gel_sans_meteo"
  else "pipeline_gel_vide"
}

# Bilan hydrique : seul "biljou" dans `cached` dit qu'il a ete produit.
#' @noRd
.regen_moteur_vide <- function(res) {
  if (is.list(res) && "biljou" %in% res$cached) NULL else "pipeline_bilan_vide"
}

# Annees gardees avec la cle de regen_annees, ou NULL.
#' @noRd
.etape_regen_annees_gardees <- function(cache_dir) {
  x <- .etape_lire_cle(cache_dir, "regen_annees")
  m <- x$extra$moyenne; k <- x$extra$canicule
  if (is.null(m) || is.null(k)) NULL else list(moyenne = m, canicule = k)
}
