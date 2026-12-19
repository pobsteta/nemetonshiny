#' Compute Service for nemetonApp
#'
#' @description
#' Service for managing asynchronous indicator calculations.
#' Handles data downloading, caching, and computation orchestration.
#'
#' @name service_compute
#' @keywords internal
NULL


#' Data sources configuration
#'
#' @description
#' List of data sources required for indicator calculations.
#'
#' @noRd
NULL

#' Get global shared cache directory
#'
#' @description
#' Returns the path to a global cache directory shared across all projects.
#' Used for large datasets like OSO (~6 GB) that should not be duplicated
#' per project.
#'
#' @return Character. Path to the global cache directory.
#' @noRd
get_global_cache_dir <- function() {
  if (requireNamespace("rappdirs", quietly = TRUE)) {
    base_dir <- rappdirs::user_data_dir("nemeton", "nemeton")
  } else {
    base_dir <- file.path(Sys.getenv("HOME"), ".nemeton")
  }
  cache_dir <- file.path(base_dir, "cache")
  if (!dir.exists(cache_dir)) {
    dir.create(cache_dir, recursive = TRUE)
  }
  cache_dir
}

# --- Pool de workers `future` (asynchrone) ---------------------------------
#
# `future::plan("multisession")` SANS `workers` ouvre `availableCores()`
# process. Chacun est une session R complete qui garde sa memoire pour toute la
# duree de l'app : les workers sont PERSISTANTS, ils ne rendent pas leur RSS
# entre deux taches. Sur une machine 8 coeurs, un moteur lourd (desserte,
# accessibilite, FORDEAD) peut donc immobiliser 8 x plusieurs Go - le mode de
# defaillance diagnostique en spec 008 (" les 14 Go n'etaient pas les rasters
# mais les workers "). Le pool est borne ici, en un seul endroit.

#' Resolve the number of `future` workers for async computation
#'
#' Resolution order: app option `parallel_workers` (see `app_config.R`) > env
#' var `NEMETON_PARALLEL_WORKERS` > default `min(4, availableCores() - 2)`
#' floored at 2. The default deliberately leaves cores to the Shiny main process
#' and the OS, and caps the pool so a heavy engine cannot pin every core's worth
#' of RAM. The result is always clamped to `[1, availableCores()]`.
#'
#' The **floor of 2 matters**: `availableCores()` reports 2 under `R CMD check`
#' (`_R_CHECK_LIMIT_CORES_`), on CI and in small containers, where a bare
#' `min(4, cap - 2)` collapses to a SINGLE worker - and `warmup_async_workers()`
#' would then occupy the whole pool, so every subsequent `future_promise()`
#' queues behind it and the Shiny event loop stalls.
#'
#' @return Integer scalar >= 1.
#' @noRd
.resolve_parallel_workers <- function() {
  cap <- tryCatch(as.integer(parallelly::availableCores()), error = function(e) 2L)
  if (length(cap) != 1L || is.na(cap) || cap < 1L) cap <- 2L

  raw <- tryCatch(get_app_options()$parallel_workers, error = function(e) NULL)
  if (is.null(raw) || length(raw) == 0L) {
    raw <- Sys.getenv("NEMETON_PARALLEL_WORKERS", "")
  }
  n <- suppressWarnings(as.integer(raw[1]))
  if (length(n) != 1L || is.na(n) || n < 1L) {
    n <- max(2L, min(4L, cap - 2L))
  }
  max(1L, min(n, cap))
}

#' Ensure a BOUNDED multisession plan is active
#'
#' Single entry point for every site that needs the async plan. Replaces the
#' bare `future::plan("multisession")` calls, which spawned an unbounded pool.
#'
#' @param force When `TRUE`, re-establish the bounded plan even if a parallel
#'   plan is already active. Used by `run_app()`: the app entry point imposes
#'   its bound, otherwise an unbounded plan left over from the console session
#'   would survive. Elsewhere `FALSE` respects a plan the caller set on purpose.
#' @return Invisibly the worker count, or `NA_integer_` if `future` is absent
#'   or the plan could not be established.
#' @noRd
.ensure_async_plan <- function(force = FALSE) {
  if (!requireNamespace("future", quietly = TRUE)) return(invisible(NA_integer_))
  plan_classes <- class(tryCatch(future::plan(), error = function(e) NULL))
  is_parallel <- any(c("multisession", "multicore", "cluster") %in% plan_classes)
  if (is_parallel && !isTRUE(force)) {
    return(invisible(tryCatch(as.integer(future::nbrOfWorkers()),
                              error = function(e) NA_integer_)))
  }
  n <- .resolve_parallel_workers()
  ok <- tryCatch({
    future::plan(future::multisession, workers = n)
    TRUE
  }, error = function(e) FALSE)
  if (!isTRUE(ok)) return(invisible(NA_integer_))
  invisible(n)
}

DATA_SOURCES <- list(
  # Raster sources
  rasters = list(
    ndvi = list(
      name = "NDVI (from IGN IRC)",
      type = "raster",
      source = "ign_irc",
      required_for = c("indicateur_c2_ndvi")
    ),
    dem = list(
      name = "Digital Elevation Model",
      type = "raster",
      source = "ign_bd_alti",
      required_for = c("indicateur_w3_humidite", "risk_erosion")
    ),
    forest_cover = list(
      name = "Forest Cover (OSO)",
      type = "raster",
      source = "oso",
      required_for = c("indicateur_c1_biomasse", "indicateur_l1_effet_lisiere")
    ),
    lidar_mnh = list(
      name = "Canopy Height Model (LiDAR HD)",
      type = "raster",
      source = "ign_lidar_hd",
      product = "mnh",
      required_for = c("indicateur_b2_structure", "indicateur_p1_volume", "indicateur_r2_tempete")
    ),
    lidar_mnt = list(
      name = "Digital Terrain Model (LiDAR HD)",
      type = "raster",
      source = "ign_lidar_hd",
      product = "mnt",
      required_for = c("indicateur_w3_humidite", "risk_erosion", "indicateur_r1_feu", "indicateur_r2_tempete", "indicateur_r3_secheresse")
    )
    # SoilGrids CEC is no longer pre-downloaded to a local cache:
    # indicateur_f1_fertilite(source = "soilgrids") fetches it on
    # demand via nemeton::load_raster_source(), so the app doesn't
    # need to own the download path any more.
  ),
  # Vector sources
  vectors = list(
    protected_areas = list(
      name = "Protected Areas",
      type = "vector",
      source = "inpn_wfs",
      required_for = c("indicateur_b1_protection")
    ),
    water_network = list(
      name = "Water Network",
      type = "vector",
      source = "ign_bd_topo",
      required_for = c("indicateur_w1_reseau")
    ),
    # Sources / resurgences (BD TOPO detail_hydrographique) : couche entiere,
    # sans filtre cote app - le coeur retient natures et etat (W1, bonus de
    # proximite). Absente (echec WFS), W1 se replie sur le reseau de surface.
    water_points = list(
      name = "Water Points",
      type = "vector",
      source = "ign_bd_topo",
      required_for = c("indicateur_w1_reseau")
    ),
    water_surfaces = list(
      name = "Water Surfaces",
      type = "vector",
      source = "ign_bd_topo",
      required_for = c("indicateur_w2_zones_humides")
    ),
    roads = list(
      name = "Roads",
      type = "vector",
      source = "ign_bd_topo",
      required_for = c("indicateur_n1_distance", "indicateur_s1_routes")
    ),
    buildings = list(
      name = "Buildings",
      type = "vector",
      source = "ign_bd_topo",
      required_for = c("indicateur_s2_bati", "indicateur_n1_distance")
    ),
    # Carroyage INSEE Filosofi 2021, la seule entree de S3. Le coeur ne fabrique
    # plus rien depuis sa v0.187.0 : sans grille, S3 vaut NA - et c'est la
    # bonne reponse, l'ancien chemin " proxy " rendant surface_du_tampon x 100
    # hab/km2, un nombre qui variait plausiblement avec la taille de l'unite et
    # passait donc pour une mesure.
    #
    # Son cache est celui du COEUR (~/.cache/nemeton/insee/, ~52 Mo, une fois
    # par machine), pas celui du projet : la grille est nationale et la
    # dupliquer par projet serait absurde.
    population = list(
      name = "Carroyage INSEE Filosofi 2021",
      type = "vector",
      source = "insee_filosofi",
      required_for = c("indicateur_s3_population")
    ),
    bdforet = list(
      name = "BD For\u00eat V2 (IGN)",
      type = "vector",
      source = "ign_bdforet",
      required_for = c("indicateur_c1_biomasse", "indicateur_p1_volume", "indicateur_p2_station",
                        "indicateur_b2_structure", "indicateur_b3_connectivite",
                        "indicateur_t1_anciennete", "indicateur_r1_feu", "indicateur_r4_abroutissement",
                        "indicateur_n2_continuite")
    )
  ),
  # Point cloud sources (not loaded as raster/vector but cached as files)
  point_clouds = list(
    lidar_copc = list(
      name = "LiDAR HD Point Clouds (COPC)",
      type = "point_cloud",
      source = "ign_lidar_hd",
      product = "nuage",
      required_for = c("indicateur_b2_structure")
    )
  )
)


#' Computation status codes
#'
#' @noRd
COMPUTE_STATUS <- list(
  PENDING = "pending",
  DOWNLOADING = "downloading",
  COMPUTING = "computing",
  COMPLETED = "completed",
  ERROR = "error",
  CANCELLED = "cancelled"
)

# Statuts d'un calcul fini ("failed" en plus, au cas ou un ecrivain l'emploie).
.COMPUTE_STATUS_TERMINAUX <- c(COMPUTE_STATUS$COMPLETED, COMPUTE_STATUS$ERROR,
                               COMPUTE_STATUS$CANCELLED, "failed")

#' Does a progress state describe a finished computation?
#'
#' @description
#' A computation that ends writes `progress_state.json` one last time, so a
#' fresh file alone does not mean a live run (brief 2026-10-11, MCP refusals
#' for 60 s after a compute).
#'
#' @param state List from [read_progress_state()], or NULL.
#' @return TRUE when `status` is terminal or `phase` is `"complete"`; FALSE
#'   for NULL, an unreadable or an unknown state (the cautious answer).
#' @noRd
progress_state_termine <- function(state) {
  if (!is.list(state)) return(FALSE)
  statut <- state$status
  phase <- state$phase
  (is.character(statut) && length(statut) == 1L &&
     statut %in% .COMPUTE_STATUS_TERMINAUX) ||
    identical(phase, "complete")
}


#' Initialize computation state
#'
#' @description
#' Creates a reactive state object for tracking computation progress.
#' Checks for existing progress to support resume.
#'
#' @param project_id Character. Project ID.
#' @param indicators Character vector. Indicators to compute.
#'
#' @return List with reactive values for computation state.
#'
#' @noRd
init_compute_state <- function(project_id, indicators = "all") {
  # Get full indicator list if "all" (metadata-gated : A5 LST inclus seulement
  # si la source urbaine est activee sur le projet, cf. list_available_indicators).
  if (length(indicators) == 1 && indicators == "all") {
    meta <- tryCatch(load_project_metadata(project_id), error = function(e) NULL)
    indicators <- list_available_indicators(meta)
  }
  # Ensure indicators is always a character vector (not a list)
  indicators <- as.character(unlist(indicators))

  # Check for existing progress (for resume)
  existing_progress <- get_computation_progress(project_id)
  # Ensure computed_indicators is a character vector (JSON reads as list)
  # Use as.character(unlist()) to handle all edge cases:
  # - list() -> NULL -> character(0)
  # - list("a", "b") -> c("a", "b")
  # - named empty list -> character(0)
  already_computed <- existing_progress$computed_indicators %||% character(0)
  already_computed <- as.character(unlist(already_computed))
  already_computed <- intersect(already_computed, indicators)

  # Initialize status based on existing progress
  initial_status <- stats::setNames(rep("pending", length(indicators)), indicators)
  if (length(already_computed) > 0) {
    initial_status[already_computed] <- "completed"
  }

  list(
    project_id = project_id,
    status = COMPUTE_STATUS$PENDING,
    phase = "init",
    progress = 0,
    progress_max = length(indicators) + 10,  # +10 for download phase
    current_task = NULL,
    indicators_total = length(indicators),
    indicators_completed = length(already_computed),
    indicators_skipped = length(already_computed),
    indicators_failed = 0L,
    indicators_status = initial_status,
    errors = list(),
    started_at = NULL,
    completed_at = NULL,
    is_resume = length(already_computed) > 0,
    last_saved_at = existing_progress$last_saved_at
  )
}


#' List available indicators
#'
#' @description
#' Returns list of indicators that can be computed.
#'
#' @return Character vector of indicator names.
#'
#' @noRd
list_available_indicators <- function(metadata = NULL) {
  base <- c(
    # Carbon (C)
    "indicateur_c1_biomasse", "indicateur_c2_ndvi",
    # Biodiversity (B)
    "indicateur_b1_protection", "indicateur_b2_structure", "indicateur_b3_connectivite",
    "indicateur_b4_div_spectrale",
    # B5 stratification verticale (spec 067) : lit le nuage de points du projet
    # (`cache/layers/lidar_nuage`). Sans nuage : NA et `.b5_status`, famille B
    # inchangee.
    "indicateur_b5_stratification",
    # Water (W)
    "indicateur_w1_reseau", "indicateur_w2_zones_humides", "indicateur_w3_humidite",
    # Air (A)
    "indicateur_a1_couverture", "indicateur_a2_qualite_air",
    # Fertility (F)
    "indicateur_f1_fertilite", "indicateur_f2_erosion",
    # Landscape (L) - slugs renommes par le coeur en v0.176.0 (spec 045) :
    # `l2_fragmentation` -> `l1_effet_lisiere`, `l1_sylvosphere` -> `l2_morcellement`.
    # Chaque fonction portait le nom de la metrique de l'AUTRE ; les valeurs sont
    # inchangees, seuls les slugs cessent de mentir.
    "indicateur_l1_effet_lisiere", "indicateur_l2_morcellement",
    "indicateur_l3_het_spectrale",
    # Temporal (T)
    "indicateur_t1_anciennete", "indicateur_t2_changement",
    "indicateur_t3_coupes_rases",
    # T4 vitalite dynamique (spec 068) : APRES T3, dont il lit la colonne pour
    # ecarter les coupes (.COMPOSANTES_LUES). NA sans serie FORMS-T.
    "indicateur_t4_vitalite",
    # Risk (R)
    "indicateur_r1_feu", "indicateur_r2_tempete", "indicateur_r3_secheresse", "indicateur_r4_abroutissement",
    # Social (S)
    "indicateur_s1_routes", "indicateur_s2_bati", "indicateur_s3_population",
    # Production (P)
    "indicateur_p1_volume", "indicateur_p2_station", "indicateur_p3_qualite_bois",
    # Energy (E)
    "indicateur_e1_bois_energie", "indicateur_e2_evitement",
    # Naturalness (N)
    "indicateur_n1_distance", "indicateur_n2_continuite", "indicateur_n3_naturalite"
  )
  # A5 rafraichissement urbain (LST Thermocity, spec 032) : source ACTIVE PAR
  # DEFAUT (project_lst_enabled) - ajoutee au set sauf desactivation explicite
  # dans les parametres. Desactivee, la famille A reste A1-A4 (indicateur
  # oriente arbre en ville, hors-sujet/NA en rural - aucune requete Theia).
  if (project_lst_enabled(metadata)) {
    base <- c(base, "indicateur_a5_rafraichissement")
  }
  # N5 distance a la reference (embedding AlphaEarth, spec 064) : source
  # FACULTATIVE, eteinte par defaut et sans effet sans le paquet. En DERNIER :
  # sa reference par defaut lit N1 / N2 deja calcules.
  if (project_aef_active(metadata)) {
    base <- c(base, "indicateur_n5_distance_reference")
  }
  base
}


#' Indicators that cannot be computed without a Canopy Height Model
#'
#' @description
#' In NDP 0 (no terrain inventory), the Production family (P1 volume,
#' P2 site index, P3 timber quality) and E1 (wood energy) derive their
#' inputs from a canopy height model. Without a `chm` raster the
#' nemeton functions fall back to the inventory mode and fail with
#' cryptic "Missing required fields" errors (dbh, density, volume...).
#' These four indicators are flagged so the compute service can fail
#' with an explicit, translatable message instead.
#'
#' C1 and B2 also accept a `chm` argument but keep a usable legacy
#' data path (OSO / NDVI), so they are intentionally excluded.
#'
#' Two opt-in modes lift the requirement (spec 054, see
#' `.production_ifn_mode()`): P2 with `source = "ifn_fh"` (production of the
#' sylvoecoregion) and E1 in flux mode (`production_field = "P2"`).
#'
#' @noRd
CHM_REQUIRED_INDICATORS <- c(
  "indicateur_p1_volume",
  "indicateur_p2_station",
  "indicateur_p3_qualite_bois",
  "indicateur_e1_bois_energie"
)


#' Indicators that need a Sentinel-2 spectral-diversity object (biodivMapR)
#'
#' @description
#' B4 (alpha / Shannon) and L3 (beta / Bray-Curtis) both derive from the
#' SAME biodivMapR primitive run over a Sentinel-2 reflectance cube
#' (nemeton >= 0.110.0, spec 028). The cube is not part of the standard
#' download, so the compute pipeline assembles it ONCE
#' (`build_spectral_diversity()`), runs
#' `nemeton::compute_spectral_diversity()` a single time and shares the
#' result with both indicators via `layers$spectral`. When the object
#' cannot be built (no Sentinel-2 cache, failure), both indicators fall
#' back to NA - same graceful degradation as the CHM-derived ones.
#'
#' @noRd
SPECTRAL_INDICATORS <- c(
  "indicateur_b4_div_spectrale",
  "indicateur_l3_het_spectrale"
)


#' Sentinel-2 bands available in the app's COG cache
#'
#' @description
#' The FAST / RECONFORT ingestion stages exactly these six bands in
#' `<project>/cache/layers/sentinel2/<scene>/<band>.tif`, and
#' `nemeton::read_s2_band_raster()` only reads this set. biodivMapR runs
#' its PCA / k-means on whatever bands are present, so six is plenty for
#' spectral-species mapping (the 10-band list in the spec is aspirational
#' - the cache never holds B02/B03/B06/B07 in NDP 0).
#'
#' @noRd
SPECTRAL_S2_BANDS <- c("B04", "B05", "B08", "B8A", "B11", "B12")


#' Inventory the Sentinel-2 COG cache from disk
#'
#' @description
#' Mirrors the disk-driven scan used by the monitoring pixel map: one
#' populated subdirectory per scene, with the acquisition date parsed
#' from the scene id. Returns `NULL` when the cache is missing or empty.
#'
#' @param cache_dir Character. `<project>/cache/layers/sentinel2`.
#'
#' @return data.frame(scene_id, obs_date) ordered by date, or NULL.
#' @noRd
.scan_s2_cache_scenes <- function(cache_dir) {
  if (is.null(cache_dir) || !dir.exists(cache_dir)) return(NULL)
  dirs <- list.dirs(cache_dir, recursive = FALSE, full.names = FALSE)
  if (!length(dirs)) return(NULL)
  populated <- vapply(dirs, function(s) {
    any(grepl("\\.tif$", list.files(file.path(cache_dir, s))))
  }, logical(1))
  dirs <- dirs[populated]
  if (!length(dirs)) return(NULL)
  obs_date <- vapply(dirs, .pixel_scene_date_from_id, character(1))
  keep <- !is.na(obs_date)
  if (!any(keep)) return(NULL)
  out <- data.frame(
    scene_id = dirs[keep],
    obs_date = as.Date(obs_date[keep]),
    stringsAsFactors = FALSE
  )
  out[order(out$obs_date), , drop = FALSE]
}


#' Pick the summer scene best suited for spectral diversity
#'
#' @description
#' biodivMapR wants a single low-cloud summer acquisition (spec 028 P2).
#' We have no per-scene cloud metric on disk, so we approximate: keep
#' scenes whose day-of-year falls in the growing season (Jun 1 - Sep 30,
#' DOY 152-273) and return the one closest to mid-August (DOY 227, peak
#' canopy). Falls back to the overall closest-to-midsummer scene when no
#' scene lands inside the window.
#'
#' @param scenes_df data.frame(scene_id, obs_date).
#'
#' @return A single scene_id, or NULL when `scenes_df` is empty.
#' @noRd
.pick_summer_s2_scene <- function(scenes_df) {
  if (is.null(scenes_df) || nrow(scenes_df) == 0L) return(NULL)
  doy <- as.integer(format(scenes_df$obs_date, "%j"))
  in_summer <- !is.na(doy) & doy >= 152L & doy <= 273L
  cand <- if (any(in_summer)) which(in_summer) else seq_len(nrow(scenes_df))
  # closest to mid-August (peak canopy)
  best <- cand[which.min(abs(doy[cand] - 227L))]
  scenes_df$scene_id[best]
}


#' Assemble a multi-band Sentinel-2 reflectance cube for one scene
#'
#' @description
#' Reads each available band of a single scene through the core reader
#' `nemeton::read_s2_band_raster()`, resamples them onto a common grid
#' (S2 bands mix 10 m and 20 m native resolution, so a naive stack would
#' fail with "extents do not match"), stacks them and crops to the area
#' of interest. Returns `NULL` when fewer than two bands are readable
#' (spectral diversity is undefined with a single band).
#'
#' @param cache_dir Character. Sentinel-2 cache directory.
#' @param scene_id Character. Scene to read.
#' @param aoi sf/sfc. Area of interest to crop to (any CRS). Optional.
#' @param bands Character. Bands to attempt (defaults to the cached set).
#'
#' @return A terra SpatRaster (one layer per band) or NULL.
#' @noRd
build_reflectance_stack <- function(cache_dir, scene_id, aoi = NULL,
                                    bands = SPECTRAL_S2_BANDS) {
  if (!requireNamespace("terra", quietly = TRUE)) return(NULL)
  band_rasters <- list()
  for (b in bands) {
    r <- tryCatch(
      nemeton::read_s2_band_raster(cache_dir, scene_id, b),
      error = function(e) NULL
    )
    if (!is.null(r)) band_rasters[[b]] <- r
  }
  if (length(band_rasters) < 2L) return(NULL)

  # Align onto the first band's grid (10 m B04 first -> 20 m bands are
  # resampled up), otherwise terra::rast() rejects the heterogeneous set.
  ref <- band_rasters[[1]]
  aligned <- lapply(band_rasters, function(r) {
    if (isTRUE(terra::compareGeom(r, ref, stopOnError = FALSE))) {
      r
    } else {
      tryCatch(terra::resample(r, ref), error = function(e) NULL)
    }
  })
  aligned <- aligned[!vapply(aligned, is.null, logical(1))]
  if (length(aligned) < 2L) return(NULL)

  cube <- tryCatch(terra::rast(aligned), error = function(e) NULL)
  if (is.null(cube)) return(NULL)
  names(cube) <- names(aligned)

  if (!is.null(aoi)) {
    aoi_v <- tryCatch(
      terra::vect(sf::st_transform(sf::st_geometry(aoi), terra::crs(cube))),
      error = function(e) NULL
    )
    if (!is.null(aoi_v)) {
      cube <- tryCatch(terra::crop(cube, aoi_v), error = function(e) cube)
    }
  }
  cube
}


#' Build the shared spectral-diversity object for B4 / L3
#'
#' @description
#' The single entry point wired into the compute pipeline (spec 028
#' P2/P3). Best-effort and never fatal: any failure (no Sentinel-2 cache,
#' no summer scene, unreadable bands, biodivMapR error) returns `NULL`,
#' leaving B4/L3 at NA. Runs inside the compute ExtendedTask worker, so
#' the biodivMapR PCA + k-means (notable CPU cost) does not block the UI;
#' the CPU budget is exposed through `getOption("nemeton.biodivmapr_cpu")`.
#'
#' @param parcels sf. Compute units (UGF); double as the forest mask
#'   (rasterised onto the cube grid) and the crop AOI.
#' @param project_path Character. Project directory (locates the S2 cache).
#' @param nb_cpu Integer. Worker count for biodivMapR.
#'
#' @return The `nemeton::compute_spectral_diversity()` result, or NULL.
#' @noRd
build_spectral_diversity <- function(parcels, project_path,
                                     nb_cpu = getOption("nemeton.biodivmapr_cpu", 1L)) {
  if (is.null(project_path) || !nzchar(project_path)) return(NULL)
  # Mission 109 : bandes de la source du projet (sinon defaut de FAST), ou de
  # l'autre source a defaut de scenes. Lecture seule.
  cache_dir <- .source_s2_fast_bandes(
    project_path, .source_s2_choix_projet(project_path))$dossier %||%
    .source_s2_dossier_methode("fast", project_path,
                               .source_s2_choix_projet(project_path))
  if (!dir.exists(cache_dir)) {
    cli::cli_alert_info(
      "Spectral diversity (B4/L3): no Sentinel-2 cache at {.path {cache_dir}} \\
       \u2014 indicators will be NA. Run a health-monitoring ingestion first.")
    return(NULL)
  }

  tryCatch({
    scenes_df <- .scan_s2_cache_scenes(cache_dir)
    scene_id <- .pick_summer_s2_scene(scenes_df)
    if (is.null(scene_id)) {
      cli::cli_alert_info(
        "Spectral diversity (B4/L3): no usable Sentinel-2 scene in cache.")
      return(NULL)
    }

    aoi <- sf::st_buffer(sf::st_transform(parcels, 2154), 50)
    cube <- build_reflectance_stack(cache_dir, scene_id, aoi = aoi)
    if (is.null(cube)) {
      cli::cli_alert_info(
        "Spectral diversity (B4/L3): could not assemble a reflectance cube \\
         for scene {scene_id}.")
      return(NULL)
    }

    # Forest/UGF mask rasterised onto the cube grid (1 inside, NA outside)
    # so biodivMapR's PCA is not polluted by non-forest pixels.
    mask <- tryCatch({
      units_v <- terra::vect(sf::st_transform(sf::st_geometry(parcels),
                                              terra::crs(cube)))
      terra::rasterize(units_v, cube[[1]])
    }, error = function(e) NULL)

    # Persist biodivMapR outputs under the project cache (like the
    # reconfort / fordead layers) instead of a tempfile. Two reasons:
    #   1. correctness - compute_spectral_diversity() returns *lazy*
    #      file-backed SpatRasters pointing into this directory; B4/L3
    #      read them later during aggregation. A tempfile dir unlinked on
    #      return left dangling pointers -> "[readStart] file does not
    #      exist: .../shannon_sd.tiff" (spec 028). A persistent path (same
    #      filesystem, survives the future::multisession worker) stays
    #      readable.
    #   2. reuse - biodivMapR's PCA + k-means is expensive; keeping the
    #      alpha/beta rasters on disk lets a re-run reuse them
    #      (compute_spectral_diversity() skips the run when they exist).
    # Keyed by scene id; invalidated by the project's compute-cache clear.
    spectral_dir <- file.path(project_path, "cache", "layers",
                              "spectral", scene_id)
    # Les sorties biodivMapR dependent du masque des UGF : un cache calcule
    # sur d'autres unites est vide puis recalcule (brief 2026-10-07, point 5).
    cle <- .cache_cle_geometrie(parcels)
    if (dir.exists(spectral_dir) && !.cache_cle_valide(spectral_dir, cle)) {
      unlink(spectral_dir, recursive = TRUE)
      unlink(paste0(spectral_dir, ".cle"))
    }
    dir.create(spectral_dir, recursive = TRUE, showWarnings = FALSE)
    .cache_cle_ecrire(spectral_dir, cle)

    cli::cli_alert_info(
      "Spectral diversity (B4/L3): running biodivMapR on scene {scene_id} \\
       ({terra::nlyr(cube)} bands, nb_cpu={nb_cpu}) \u2192 cache {.path {spectral_dir}}")
    nemeton::compute_spectral_diversity(
      reflectance = cube,
      mask = mask,
      window_size = 10L,
      nb_cpu = nb_cpu,
      output_dir = spectral_dir
    )
  }, error = function(e) {
    cli::cli_warn(
      "Spectral diversity (B4/L3) failed \u2014 indicators set to NA: {conditionMessage(e)}")
    NULL
  })
}


#' Build the translated "CHM unavailable" compute error message
#'
#' v0.46.4 - diagnostic plutot que generique. Le message de base
#' " CHM indisponible " est suivi d'une explication precise :
#'   - `reticulate` manquant
#'   - cle API Theia manquante
#'   - Theia configure mais `load_theia_source()` a echoue (cas
#'     observe avec un setup complet mais une dependance Python
#'     non provisionnee correctement par py_require)
#'
#' @return Character. The diagnostic message in the current app
#'   language.
#' @noRd
.compute_chm_required_message <- function() {
  lang <- tryCatch(get_app_options()$language, error = function(e) NULL)
  i18n <- get_i18n(lang %||% "fr")
  base <- i18n$t("compute_chm_required")
  status <- tryCatch(theia_status(), error = function(e) NULL)
  if (is.null(status)) return(base)
  if (isTRUE(status$ready)) {
    # Pre-requis OK cote config, mais l'appel coeur a quand meme
    # echoue (acquisition/signature via la gateway STAC, R pur).
    return(paste(base, i18n$t("theia_chm_load_failed")))
  }
  paste(base, i18n$t(theia_status_key(status)))
}


#' Re-apply field data persisted by mod_field_ingest, if any
#'
#' When the user has imported a QField GeoPackage via the Field Ingest
#' tab, it is persisted at `<project>/data/field_data.gpkg`. This
#' helper re-imports that file at compute time so that the indicators
#' that consume terrain measurements (P1, P2, B2, C1, R2) see the
#' aggregated metrics on the compute units.
#'
#' Errors are non-fatal: a missing file simply means "no field data,
#' compute as usual"; a corrupted file logs a warning and falls back
#' to the original `compute_unit`. The compute pipeline must never
#' refuse to run because of a stale or unreadable field GPKG.
#'
#' @param compute_unit Sf object built from the project UGFs.
#' @param project_path Character. Path to the project directory.
#'
#' @return The (possibly enriched) compute_unit, with attributes set
#'   by `nemeton::tag_field_data_sources()` so `detect_ndp()` lifts
#'   the NDP along the alternative field path.
#'
#' @noRd
.apply_field_data_if_present <- function(compute_unit, project_path) {
  if (is.null(project_path) || !dir.exists(project_path)) {
    return(compute_unit)
  }
  field_gpkg <- file.path(project_path, "data", "field_data.gpkg")
  if (!file.exists(field_gpkg)) {
    return(compute_unit)
  }

  result <- tryCatch({
    imported <- nemeton::import_qgis_gpkg(field_gpkg)
    if (is.null(imported$placettes) || nrow(imported$placettes) == 0) {
      return(compute_unit)
    }
    agg <- nemeton::aggregate_plot_metrics(
      placettes = imported$placettes,
      arbres    = imported$arbres
    )
    enriched <- nemeton::attach_field_data_to_units(compute_unit, agg)
    nemeton::tag_field_data_sources(
      enriched,
      placettes = imported$placettes,
      arbres    = imported$arbres
    )
  }, error = function(e) {
    cli::cli_warn(c(
      "Failed to re-apply field data from {.path {field_gpkg}}: {conditionMessage(e)}",
      "i" = "Compute will continue without field data."
    ))
    compute_unit
  })

  cli::cli_alert_info(
    "Field data re-applied: {nrow(compute_unit)} UGF enriched from {.path {basename(field_gpkg)}}."
  )
  result
}


#' Start computation workflow
#'
#' @description
#' Main entry point for starting indicator calculations.
#' Orchestrates downloading, caching, and computation.
#'
#' @param project_id Character. Project ID.
#' @param indicators Character vector. Indicators to compute, or "all".
#' @param progress_callback Function. Called with progress updates (for sync mode).
#' @param use_file_progress Logical. If TRUE, write progress to file for async polling.
#' @param project_path Character. Full path to project directory (for async mode).
#'
#' @return List with success status and results.
#'
#' @noRd
start_computation <- function(project_id,
                              indicators = "all",
                              progress_callback = NULL,
                              use_file_progress = FALSE,
                              project_path = NULL,
                              recalculer = FALSE) {

  # Get project path (use provided or look up)
  if (is.null(project_path)) {
    project_path <- get_project_path(project_id)
  }
  if (is.null(project_path) || !dir.exists(project_path)) {
    stop("Project not found: ", project_id)
  }
  # Mission 165 : temoin " une couche n'a pas pu etre telechargee " de CE run
  # (lu par l'etape " a jour " : pas de cle sur un calcul degrade).
  unlink(.indicateurs_temoin_couches(project_path))

  # Clear any previous cancellation signal
  clear_cancel(project_id)

  # Initialize state FIRST (before anything that can fail)
  # This ensures errors can be properly recorded and reported
  state <- init_compute_state(project_id, indicators)
  state$started_at <- Sys.time()

  # Helper function to report progress (callback or file)
  report_progress <- function(state) {
    if (!is.null(progress_callback)) {
      progress_callback(state)
    }
    if (use_file_progress) {
      save_progress_state(project_id, state)
    }
  }

  # Wrap entire computation in tryCatch to handle all errors
  tryCatch({
    # Load parcels - try Parquet first (faster), fall back to GeoPackage
    parquet_path <- file.path(project_path, "data", "parcels.parquet")
    gpkg_path <- file.path(project_path, "data", "parcels.gpkg")

    parcels <- NULL

    # Try Parquet first
    if (file.exists(parquet_path) &&
        requireNamespace("geoarrow", quietly = TRUE) &&
        requireNamespace("arrow", quietly = TRUE)) {
      parcels <- tryCatch({
        parcels_arrow <- arrow::read_parquet(parquet_path, as_data_frame = FALSE)
        sf::st_as_sf(parcels_arrow)
      }, error = function(e) NULL)
    }

    # Fall back to GeoPackage
    if (is.null(parcels) && file.exists(gpkg_path)) {
      parcels <- tryCatch({
        sf::st_read(gpkg_path, quiet = TRUE)
      }, error = function(e) NULL)
    }

    # Check if parcels were loaded
    if (is.null(parcels)) {
      stop("Parcels file not found or could not be loaded")
    }

    if (!inherits(parcels, "sf")) {
      stop("Failed to load parcels as sf object")
    }

    if (nrow(parcels) == 0) {
      stop("No parcels found in project")
    }

    # ------------------------------------------------------------------
    # UGF mode: indicators are computed on UGF geometries (one row per
    # Unite de Gestion Forestiere), not on cadastral parcels. We load
    # the UGF data, build the dissolved UGF sf, and pass that as the
    # compute unit. Parcels stay loaded for reference (they're still
    # used by download_layers_for_parcels to fetch the right map tiles).
    # ------------------------------------------------------------------
    projet_for_ug <- tryCatch(
      load_project(project_id),
      error = function(e) NULL
    )
    if (is.null(projet_for_ug) || !has_ug_data(projet_for_ug)) {
      # First-time compute on a freshly loaded v1 project: make sure
      # UGF data exists (1 UGF = 1 parcel by default).
      projet_for_ug <- ensure_project_ug(project_id, projet_for_ug)
    }
    compute_unit <- ug_build_sf(projet_for_ug)
    if (is.null(compute_unit) || nrow(compute_unit) == 0) {
      stop("Could not build UGF sf for computation")
    }

    # Enrich the UGF sf with columns that the nemeton indicator
    # functions expect to find on cadastral parcels. Without these,
    # most indicator_* functions error out before they even look at
    # the geometry (they join / filter by parcel-like keys).
    #  - id / nemeton_id / geo_parcelle : unique identifier (-> ug_id)
    #  - contenance                      : cadastral surface (m2)
    #  - code_insee                      : commune code, inherited
    #                                     from the first parcel
    #  - section / numero                : placeholder (UGFs don't
    #                                     map to a single cadastral
    #                                     ref - the list is kept in
    #                                     cadastral_refs)
    compute_unit$id <- compute_unit$ug_id
    compute_unit$nemeton_id <- compute_unit$ug_id
    compute_unit$geo_parcelle <- compute_unit$ug_id
    if (!"contenance" %in% names(compute_unit)) {
      compute_unit$contenance <- compute_unit$surface_m2
    }
    if ("code_insee" %in% names(parcels)) {
      # Use the most common INSEE code across the parent parcels;
      # a single UGF normally stays within one commune.
      codes <- as.character(parcels$code_insee)
      compute_unit$code_insee <- names(sort(table(codes), decreasing = TRUE))[1]
    }
    if (!"section" %in% names(compute_unit)) compute_unit$section <- NA_character_
    if (!"numero"  %in% names(compute_unit)) compute_unit$numero  <- NA_character_

    cli::cli_alert_info(
      "Calcul des indicateurs sur {nrow(compute_unit)} UGF (dont {nrow(parcels)} parcelle{?s} cadastrale{?s})"
    )

    # Update project status (with path for async mode)
    update_project_status(project_id, "computing")

    # Report initial progress
    report_progress(state)
    # Phase 1: Download data layers
    state$phase <- "downloading"
    state$status <- COMPUTE_STATUS$DOWNLOADING
    state$current_task <- "download_start"
    report_progress(state)

    layers <- download_layers_for_parcels(
      parcels = parcels,
      project_path = project_path,
      progress_callback = function(layer_progress) {
        # Use <<- to modify state in enclosing scope (start_computation).
        # Plain <- would create a local copy that reverts to the original
        # state$progress (0) whenever layer_progress$completed is NULL
        # (e.g. download_oso progress callbacks), resetting the progress bar.
        #
        # The download phase reserves the [0, 10] band of progress_max
        # (= length(indicators) + 10). We must NORMALISE completed/total
        # into that band: writing the raw source counter (0..13 sources)
        # overshot the 10-unit budget (bar climbed to ~32%) and the compute
        # phase then reset state$progress to 10 (~24%), making the bar jump
        # backward. We also clamp and keep it monotonic so a sub-callback
        # reporting completed=0/total=1 (e.g. download_chm_lidar_hd start)
        # cannot drag the bar back to zero.
        if (!is.null(layer_progress$completed) &&
            !is.null(layer_progress$total) &&
            layer_progress$total > 0) {
          frac <- max(0, min(1, layer_progress$completed / layer_progress$total))
          state$progress <<- max(state$progress %||% 0, frac * 10)
        }
        state$current_task <<- layer_progress$current
        report_progress(state)
      },
      # L'arret de l'utilisateur tue aussi le moteur Python en arriere-plan
      # (Open-Canopy), au lieu de le laisser telecharger jusqu'au bout.
      annule = function() is_cancelled(project_id)
    )

    # Propagate download warnings to state errors (for UI display)
    if (length(layers$warnings) > 0) {
      .indicateurs_ecrire_temoin_couches(project_path)
      state$errors <- c(state$errors, layers$warnings)
      report_progress(state)
    }

    # Embedding AlphaEarth (spec 064, mission 080) : source facultative, eteinte
    # par defaut. Pose `layers$rasters$aef_embedding` et
    # `layers$embedding_source = "aef"` ; un echec ne bloque pas le calcul
    # (N5 sort alors `skipped_no_embedding`), il est remonte a l'interface.
    if (project_aef_active(projet_for_ug$metadata) && !is_cancelled(project_id)) {
      state$current_task <- "aef_embedding"
      report_progress(state)
      # Emprise > AEF_SEUIL_KM2 : l'avertissement part AVANT le telechargement.
      aef_out <- .aef_etape(
        layers, compute_unit, project_path, projet_for_ug$metadata,
        prevenir = function(w) {
          state$errors <<- c(state$errors, list(w))
          report_progress(state)
        })
      layers <- aef_out$layers
      if (length(aef_out$warnings) > 0) {
        state$errors <- c(state$errors, aef_out$warnings)
        report_progress(state)
      }
    }

    # Tag compute_unit with the CHM provenance so nemeton::detect_ndp()
    # picks up the augmented flag (height_ml) when reporting NDP on the
    # saved indicators. Only set when a chm raster is actually present
    # in the downloaded layers (the Open-Canopy call may have failed
    # and degraded silently to legacy mode).
    if (!is.null(layers$rasters$chm) &&
        !is.null(layers$chm_source) &&
        !identical(layers$chm_source, "none")) {
      attr(compute_unit, "chm_source") <- layers$chm_source
    }
    # Embedding de modele de fondation (spec 064) : sa provenance (`aef`,
    # `maestro`, `forpt`) fait lever `embedding_ml` a detect_ndp(). Rien n'est
    # pose sans source nommee : pas d'embedding, pas de drapeau.
    emb_src <- layers$embedding_source
    if (is.character(emb_src) && length(emb_src) == 1L && !is.na(emb_src) &&
        nzchar(emb_src) && !identical(emb_src, "none")) {
      attr(compute_unit, "embedding_source") <- emb_src
    }
    # NDP lifts to 1 ("Observation") as soon as ANY LiDAR HD product
    # is available for the AOI (MNH canopy, MNT terrain, or both).
    # Open-Canopy ML predictions leave the NDP at 0 and are only
    # reported as an augmented flag.
    if (!is.null(layers$rasters$lidar_mnh) ||
        !is.null(layers$rasters$lidar_mnt)) {
      attr(compute_unit, "has_lidar_hd") <- TRUE
    }

    # Persist the actual CHM outcome so the synthesis badge reflects
    # what really happened during this run (auto-detection result),
    # not a pre-selected preference.
    tryCatch(
      update_project_metadata(
        project_id,
        # `embedding_source` n'est ecrit que si une source est donnee ; sans
        # source, NULL retire la cle d'un calcul precedent (jamais "none"), pour
        # qu'un recalcul sans embedding n'allume pas un badge perime.
        list(chm_source = layers$chm_source %||% "none",
             embedding_source = attr(compute_unit, "embedding_source"))
      ),
      error = function(e) {
        cli::cli_warn("Failed to persist chm_source outcome: {e$message}")
      }
    )

    # Check cancellation after download phase
    if (is_cancelled(project_id)) {
      state$status <- COMPUTE_STATUS$CANCELLED
      state$current_task <- "cancelled"
      report_progress(state)
      return(list(success = FALSE, state = state, cancelled = TRUE))
    }

    # E5 dette technique: re-apply field data persisted by
    # mod_field_ingest (if any) before passing the compute_unit to
    # the indicator pipeline. P1, P2, B2, C1 and R2 then see the
    # aggregated terrain metrics and detect_ndp() lifts the NDP
    # along the alternative field path.
    compute_unit <- .apply_field_data_if_present(compute_unit, project_path)

    # Phase 2: Compute indicators
    state$phase <- "computing"
    state$status <- COMPUTE_STATUS$COMPUTING
    state$progress <- 10  # Download phase complete
    state$current_task <- "compute_start"
    report_progress(state)

    effective_indicators <- if (length(indicators) == 1 && indicators == "all") {
      list_available_indicators(projet_for_ug$metadata)
    } else {
      indicators
    }

    # Foret ancienne -> N2 continuite (spec 031). If the user supplied a
    # historical source (metadata$foret_ancienne) AND N2 is being computed,
    # build the ancient-forest mask once (cached) and stage it into
    # layers$vectors$foret_ancienne, where compute_single_indicator resolves
    # it into indicateur_n2_continuite(foret_ancienne = ). No source -> N2 keeps
    # its current behaviour (no regression). Business logic lives in the core
    # (nemeton::build_foret_ancienne_mask) - the app only wires the source in.
    # Auto-fetch national IGN BD Forets anciennes for the AOI (or use a legacy
    # per-project source if one is still stored in metadata). No source / no
    # acquisition -> N2 keeps its bdforet-only behaviour (no regression).
    if ("indicateur_n2_continuite" %in% effective_indicators) {
      state$current_task <- "foret_ancienne"
      report_progress(state)
      fa_layer <- build_foret_ancienne_layer(
        projet_for_ug$metadata$foret_ancienne, project_path,
        crs = sf::st_crs(compute_unit)$epsg %||% 2154,
        aoi = compute_unit
      )
      if (!is.null(fa_layer)) layers$vectors$foret_ancienne <- fa_layer
    }

    # T2 mesure sur FORMS-T (spec 060, nemeton >= 2026.10.3). La serie annuelle
    # des hauteurs est chargee une fois (cache disque a cle d'emprise) et posee
    # dans layers$rasters$forms_t, ou indicateur_t2_changement() la trouve seul.
    # Pas de serie (Theia absent, < 3 annees) -> T2 = NA (le proxy N2 / T1 est
    # retire du coeur depuis nemeton 2026.10.5).
    # T4 (spec 068) lit la MEME serie : un seul chargement pour les deux.
    if (any(c("indicateur_t2_changement", "indicateur_t4_vitalite") %in%
            effective_indicators)) {
      state$current_task <- "forms_t"
      report_progress(state)
      forms_t <- build_forms_t_series(compute_unit, project_path)
      if (!is.null(forms_t)) layers$rasters$forms_t <- forms_t
    }

    # Coupes rases -> T3 (spec 030). SUFOSAT is a national source ENABLED BY
    # DEFAULT (project_sufosat_enabled): T3 is always in
    # list_available_indicators() (like N2), and the Theia fetch happens unless
    # the user turned the source off in the settings. When disabled - or
    # if Theia is not configured / the fetch fails - layers$sufosat stays NULL
    # and indicateur_t3_coupes_rases returns NA per unit, so the T family keeps
    # T1/T2 with no Theia request (no regression). T3 is inverted in the core
    # (normalize_indicator, like R5) - the app never re-inverts. window_years /
    # min_proba are the user's UI parameters, forwarded to the indicator.
    sufosat_cfg <- projet_for_ug$metadata$sufosat
    if (project_sufosat_enabled(projet_for_ug$metadata) &&
        "indicateur_t3_coupes_rases" %in% effective_indicators) {
      state$current_task <- "sufosat"
      report_progress(state)
      sufosat_layer <- build_sufosat_layer(
        sufosat_cfg, project_path, aoi = compute_unit,
        crs = sf::st_crs(compute_unit)$epsg %||% 2154
      )
      if (!is.null(sufosat_layer)) {
        sufosat_layer$window_years <- sufosat_cfg$window_years %||% 5
        sufosat_layer$min_proba    <- sufosat_cfg$min_proba %||% 0.9
        # Ancrage de la fenetre sur l'ANNEE COURANTE (brief 2026-08-20).
        #
        # Sans cet argument le coeur laisse `reference_year = NULL` et deduit
        # l'ancrage de la coupe la PLUS RECENTE trouvee dans les UGF analysees.
        # La fenetre a alors la bonne largeur mais un point d'appui flottant :
        # un massif dont les dernieres coupes datent de 2021 est juge sur
        # 2017-2021, donc une coupe de 2018 y compte comme " recente ". Et deux
        # projets cessent d'etre comparables des lors que leur coupe la plus
        # recente differe, meme regles sur la meme fenetre.
        #
        # Le slider annonce " fenetre en annees " : l'utilisateur suppose
        # legitimement qu'elle se termine aujourd'hui. On ne l'expose pas en
        # troisieme reglage - ce serait lui faire arbitrer une question qui n'a
        # qu'une bonne reponse par defaut ; le parametre reste joignable par le
        # code pour une analyse retrospective.
        sufosat_layer$reference_year <- as.integer(format(Sys.Date(), "%Y"))
        layers$sufosat <- sufosat_layer
      }
    }

    # Rafraichissement urbain -> A5 (LST Theia, spec 032). Source ACTIVE PAR
    # DEFAUT (project_lst_enabled) : desactivee - ou hors couverture
    # urbaine Thermocity / Theia non configure - layers$rasters$lst reste NULL et
    # indicateur_a5_rafraichissement renvoie NA par unite (famille A garde
    # A1-A4, aucune requete Theia, no regression). A5 est a SENS DIRECT (haut =
    # plus frais) : normalisation positive au coeur, l'app ne fait aucune inversion.
    lst_cfg <- projet_for_ug$metadata$lst_urbain
    if (project_lst_enabled(projet_for_ug$metadata) &&
        "indicateur_a5_rafraichissement" %in% effective_indicators) {
      state$current_task <- "lst_urbain"
      report_progress(state)
      lst_r <- build_lst_layer(
        lst_cfg, project_path, aoi = compute_unit,
        crs = sf::st_crs(compute_unit)$epsg %||% 2154
      )
      if (!is.null(lst_r)) {
        layers$rasters$lst <- lst_r
        layers$lst_buffer_m <- lst_cfg$buffer_m %||% 500
      }
    }

    # Production IFN par sylvoecoregion (spec 054, nemeton >= 0.204.0). Modes
    # OPT-IN : par defaut (P2 = CHM, E1 = stock) rien ne bouge. En mode IFN,
    # P2 et E1 lisent le code SER de chaque UGF - localise une fois puis cache
    # (ensure_ugf_ser) - et la production du massif + les ratios de
    # prelevement de ses SER sont calcules ici, dans le worker (~5 s, plus le
    # chargement FORMS-T : pas dans un observer Shiny), puis persistes pour la
    # vue Production.
    prod_cfg <- project_production_ifn_params(projet_for_ug$metadata)
    layers$production_ifn <- prod_cfg
    if (.production_ifn_mode("indicateur_p2_station", prod_cfg) &&
        "indicateur_p2_station" %in% effective_indicators) {
      state$current_task <- "production_ifn"
      report_progress(state)
      compute_unit <- ensure_ugf_ser(compute_unit, project_path)
      # MNT du projet : covariables du massif pour la prediction hybride
      # (nemeton >= 0.206.0, hauteur FORMS-T chargee a part).
      build_production_ifn_summary(compute_unit, project_path,
                                   dem = layers$rasters$dem)
    }

    # T4 (spec 068) compare a des placettes IFN de MEME SER : le code SER des
    # UGF est localise ici (cache data/ugf_ser.rds) meme hors mode IFN. Sans
    # lui le coeur prend ses analogues dans toutes les SER.
    if ("indicateur_t4_vitalite" %in% effective_indicators &&
        !"ser" %in% names(compute_unit)) {
      compute_unit <- ensure_ugf_ser(compute_unit, project_path)
    }

    # B5 (spec 067) : dossier du nuage de points du projet, passe tel quel au
    # coeur par compute_single_indicator(). NULL sans dalle : B5 sera NA avec
    # le statut `skipped_no_lidar`, sans erreur.
    if ("indicateur_b5_stratification" %in% effective_indicators) {
      layers$lidar_nuage_dir <- .b5_dossier_nuage(project_path)
    }

    # Spectral diversity (B4 alpha / L3 beta) - biodivMapR, spec 028.
    # Assemble the Sentinel-2 reflectance cube and run
    # compute_spectral_diversity ONCE here (in the compute worker), then
    # share the object with both indicators through `layers$spectral`
    # (name-resolved into `spectral =` by compute_single_indicator). Gated
    # on B4/L3 being requested; NULL (-> NA) when there is no S2 cache or
    # on any failure. Long op -> immediate progress feedback (rule #9).
    if (length(intersect(SPECTRAL_INDICATORS, effective_indicators)) > 0) {
      state$current_task <- "spectral_diversity"
      report_progress(state)
      layers$spectral <- build_spectral_diversity(
        parcels = compute_unit,
        project_path = project_path
      )
    }

    results <- compute_all_indicators(
      parcels = compute_unit,
      layers = layers,
      indicators = effective_indicators,
      progress_callback = function(ind_progress) {
        # Use <<- to persist state changes in enclosing scope so that
        # post-loop code (error handler, final status) sees accurate values.
        state$progress <<- 10 + ind_progress$completed
        state$indicators_completed <<- ind_progress$completed
        state$indicators_failed <<- ind_progress$failed
        state$indicators_status <<- ind_progress$status
        state$current_task <<- ind_progress$current
        state$errors <<- ind_progress$errors
        # Track skipped indicators (already computed)
        if (!is.null(ind_progress$skipped)) {
          state$indicators_skipped <<- ind_progress$skipped
        }
        report_progress(state)
      },
      project_id = project_id,  # Enable incremental saving
      reprendre = !isTRUE(recalculer)
    )

    # Check cancellation after compute phase
    if (is_cancelled(project_id)) {
      state$status <- COMPUTE_STATUS$CANCELLED
      state$current_task <- "cancelled"
      report_progress(state)
      clear_cancel(project_id)
      return(list(success = FALSE, state = state, cancelled = TRUE))
    }

    # Final save (ensures metadata is updated)
    save_indicators(project_id, results)

    # Houppiers : segmentes ICI, une fois, et mis en cache. Ils ne servent pas
    # aux indicateurs - ils partent dans le lot Marculus, ou ils pre-remplissent
    # la hauteur d'une tige au martelage. Les calculer au telechargement
    # bloquait la session 173 s ; ici on est deja dans l'enfant plafonne, apres
    # un travail qui se compte en heures, et le CHM vient d'etre produit.
    #
    # Best-effort de bout en bout : un echec ne doit pas faire echouer un calcul
    # d'indicateurs qui, lui, a abouti.
    tryCatch(precompute_houppiers(project_id),
             error = function(e) {
               .persist_houppiers_statut(project_id, "echec_segmentation",
                                         detail = conditionMessage(e))
             })

    # Sync to PostGIS database if configured (non-bloquant)
    if (is_db_configured()) {
      tryCatch({
        db_sync_project(project_id)
      }, error = function(e) {
        cli::cli_warn("Database sync failed (non-blocking): {e$message}")
      })
    }

    # Aucun indicateur calcule (reseau coupe, toutes les sources en echec) :
    # c'est un ECHEC, pas un projet " termine " aux 31 colonnes vides.
    if (!.au_moins_un_indicateur(results)) {
      stop("No indicator could be computed (every source failed - check the network ",
           "and the data services), the project is not marked as completed.",
           call. = FALSE)
    }

    # Update final state
    state$status <- COMPUTE_STATUS$COMPLETED
    state$phase <- "complete"
    state$completed_at <- Sys.time()
    state$progress <- state$progress_max
    state$current_task <- "complete"

    # Update project status
    update_project_status(project_id, "completed")

    report_progress(state)

    list(
      success = TRUE,
      state = state,
      results = results
    )

  }, error = function(e) {
    state$status <- COMPUTE_STATUS$ERROR
    state$current_task <- "error"
    state$errors <- c(state$errors, list(
      list(
        type = "fatal",
        message = e$message,
        time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      )
    ))

    # Update project status
    update_project_status(project_id, "error")

    report_progress(state)

    list(
      success = FALSE,
      state = state,
      error = e$message
    )
  })
}


#' Does a result table carry at least one computed indicator value?
#' @param results Data frame / sf of computed indicators.
#' @return Logical scalar.
#' @noRd
.au_moins_un_indicateur <- function(results) {
  if (is.null(results)) return(FALSE)
  df <- if (inherits(results, "sf")) sf::st_drop_geometry(results) else results
  cols <- grep("^indicateur_[a-z][0-9]+_", names(df), value = TRUE)
  cols <- cols[!grepl("_norm$", cols)]
  any(vapply(cols, function(cl) any(is.finite(suppressWarnings(as.numeric(df[[cl]])))),
             logical(1)))
}


#' Auto-fetch the national IGN BD Forets anciennes for an AOI (spec 031)
#'
#' @description
#' Delegates acquisition to the core \code{nemeton::load_foret_ancienne_source()}
#' (fetch of the departmental IGN " BD Forets anciennes " GeoPackage, filter on
#' the \code{Nature = foret ancienne} class, clip to the AOI) and caches the
#' resulting mask under \code{<project>/cache/layers/foret_ancienne/}. Resolved
#' dynamically so the app builds/checks cleanly before the core exports it;
#' returns \code{NULL} (-> N2 on current coverage, no regression) when the core
#' function is absent or the fetch fails.
#'
#' @noRd
.fetch_foret_ancienne_auto <- function(aoi, project_path, crs = 2154) {
  cache_dir <- file.path(project_path, "cache", "layers", "foret_ancienne")
  if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)
  key <- substr(rlang::hash(list("ign_auto",
    tryCatch(as.numeric(sf::st_bbox(aoi)), error = function(e) NULL), crs)), 1, 16)
  cache_gpkg <- file.path(cache_dir, paste0("ign_", key, ".gpkg"))

  if (file.exists(cache_gpkg)) {
    fa <- tryCatch(sf::st_read(cache_gpkg, quiet = TRUE), error = function(e) NULL)
    if (!is.null(fa)) {
      cli::cli_alert_info(
        "For\u00eat ancienne : masque IGN lu depuis le cache ({nrow(fa)} polygone{?s})")
      return(fa)
    }
  }

  loader <- tryCatch(getExportedValue("nemeton", "load_foret_ancienne_source"),
                     error = function(e) NULL)
  if (is.null(loader)) {
    cli::cli_alert_info(paste(
      "For\u00eat ancienne : acquisition IGN indisponible",
      "(nemeton::load_foret_ancienne_source absent) \u2014 N2 sur couverture actuelle"))
    return(NULL)
  }

  fa <- tryCatch(loader(aoi = aoi, crs = crs), error = function(e) {
    cli::cli_warn("For\u00eat ancienne : acquisition IGN \u00e9chou\u00e9e : {conditionMessage(e)}")
    NULL
  })
  if (is.null(fa) || !inherits(fa, "sf")) return(NULL)

  tryCatch(sf::st_write(fa, cache_gpkg, quiet = TRUE, delete_dsn = TRUE),
           error = function(e) cli::cli_warn("For\u00eat ancienne : cache non \u00e9crit"))
  cli::cli_alert_success(
    "For\u00eat ancienne : masque IGN r\u00e9cup\u00e9r\u00e9 ({nrow(fa)} polygone{?s})")
  fa
}

#' Build the foret ancienne (ancient-forest) continuity layer for N2
#'
#' @description
#' Spec 031. Reads the user-provided **historical** source (a classified
#' raster - Cassini/etat-major scan - or a digitised vector - IGN foret
#' ancienne), converts it to an sf mask via
#' \code{nemeton::build_foret_ancienne_mask()} (all business logic stays in the
#' core), and caches the result under
#' \code{<project>/cache/layers/foret_ancienne/<key>.gpkg} so the
#' polygonisation is not repeated on every run. The cache key hashes the source
#' signature (path/size/mtime) and the parameters.
#'
#' @param fa_cfg List from \code{metadata$foret_ancienne}: \code{path} (source
#'   file, relative to the project dir or absolute), \code{forest_class}
#'   (integer class value(s) = forest, raster only), \code{threshold} (numeric,
#'   alternative to forest_class), \code{min_area_m2} (drop specks).
#' @param project_path Character. Project directory.
#' @param crs Target CRS (EPSG) for the mask; defaults to Lambert-93 (2154).
#'
#' @return An sf with \code{foret_ancienne = TRUE} (possibly 0 rows), or
#'   \code{NULL} when no source is configured or the build fails - N2 then
#'   keeps its bdforet-only / default behaviour (no regression).
#'
#' @noRd
build_foret_ancienne_layer <- function(fa_cfg, project_path, crs = 2154, aoi = NULL) {
  # No user-provided historical source -> auto-fetch the national IGN
  # " BD Forets anciennes " (Etalab 2.0) for the AOI. All acquisition + the
  # `Nature = foret ancienne` filter live in the core; the app only orchestrates
  # and caches. Dynamic lookup avoids an R CMD check note while the core symbol
  # is not yet exported - graceful NULL until it is (N2 on current coverage).
  if (is.null(fa_cfg) || is.null(fa_cfg$path) || !nzchar(fa_cfg$path)) {
    if (is.null(aoi)) return(NULL)
    return(.fetch_foret_ancienne_auto(aoi, project_path, crs))
  }

  src_path <- if (startsWith(fa_cfg$path, "/")) {
    fa_cfg$path
  } else {
    file.path(project_path, fa_cfg$path)
  }
  if (!file.exists(src_path)) {
    cli::cli_warn("For\u00eat ancienne : source introuvable ({src_path})")
    return(NULL)
  }

  min_area     <- as.numeric(fa_cfg$min_area_m2 %||% 0)
  forest_class <- fa_cfg$forest_class
  threshold    <- fa_cfg$threshold

  # Cache key : source signature + params. Reused across runs so the
  # (possibly heavy) polygonisation happens once per (source, params).
  fi  <- file.info(src_path)
  key <- substr(rlang::hash(list(
    normalizePath(src_path, mustWork = FALSE), fi$size, as.numeric(fi$mtime),
    forest_class, threshold, min_area, crs
  )), 1, 16)
  cache_dir  <- file.path(project_path, "cache", "layers", "foret_ancienne")
  if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)
  cache_gpkg <- file.path(cache_dir, paste0(key, ".gpkg"))

  if (file.exists(cache_gpkg)) {
    fa <- tryCatch(sf::st_read(cache_gpkg, quiet = TRUE), error = function(e) NULL)
    if (!is.null(fa)) {
      cli::cli_alert_info(
        "For\u00eat ancienne : masque lu depuis le cache ({nrow(fa)} polygone{?s})")
      return(fa)
    }
  }

  # Load the source : raster (.tif/.tiff) or vector (.gpkg/.shp/.geojson).
  ext <- tolower(tools::file_ext(src_path))
  source_obj <- tryCatch(
    if (ext %in% c("tif", "tiff")) terra::rast(src_path) else sf::st_read(src_path, quiet = TRUE),
    error = function(e) {
      cli::cli_warn("For\u00eat ancienne : lecture de la source \u00e9chou\u00e9e : {conditionMessage(e)}")
      NULL
    }
  )
  if (is.null(source_obj)) return(NULL)

  fa <- tryCatch(
    nemeton::build_foret_ancienne_mask(
      source       = source_obj,
      forest_class = if (length(forest_class)) as.integer(forest_class) else NULL,
      threshold    = if (!is.null(threshold) && nzchar(as.character(threshold))) as.numeric(threshold) else NULL,
      min_area_m2  = min_area,
      crs          = crs
    ),
    error = function(e) {
      cli::cli_warn("For\u00eat ancienne : build_foret_ancienne_mask a \u00e9chou\u00e9 : {conditionMessage(e)}")
      NULL
    }
  )
  if (is.null(fa)) return(NULL)

  if (nrow(fa) == 0) {
    cli::cli_alert_info("For\u00eat ancienne : aucune zone d\u00e9tect\u00e9e dans la source")
    return(fa)  # 0-row sf ; indicateur_n2_continuite handles an empty mask
  }

  tryCatch(
    sf::st_write(fa, cache_gpkg, quiet = TRUE, delete_dsn = TRUE),
    error = function(e) cli::cli_warn("For\u00eat ancienne : cache non \u00e9crit : {conditionMessage(e)}")
  )
  cli::cli_alert_success(
    "For\u00eat ancienne : masque construit ({nrow(fa)} polygone{?s})")
  fa
}


#' Build (and cache) the SUFOSAT clear-cut rasters for T3
#'
#' @description
#' Fetches the two national SUFOSAT assets (clear-cut detection \code{dates}
#' and \code{proba}) from Theia for the project AOI, crops them, and caches the
#' result under \code{<project>/cache/layers/sufosat/}. All business logic (the
#' T3 score, and its inversion) stays in the core
#' (\code{nemeton::indicateur_t3_coupes_rases} + \code{normalize_indicator});
#' this helper only acquires and forwards the input rasters - mirroring
#' \code{build_foret_ancienne_layer()}.
#'
#' SUFOSAT is a single national coverage (2018-present) read by bounding box,
#' so the cache key is the AOI bbox only - the \code{window_years} /
#' \code{min_proba} parameters are applied later in the indicator, not baked
#' into the rasters.
#'
#' @param cfg List from \code{metadata$sufosat}. Only \code{enabled} is read by
#'   the caller; the acquisition itself needs no other field.
#' @param project_path Character. Project root (for the cache directory).
#' @param aoi An sf of the compute units (area of interest).
#' @param crs EPSG code the AOI is expressed in (default 2154).
#'
#' @return A list \code{list(dates = <SpatRaster>, proba = <SpatRaster>)}, or
#'   \code{NULL} when Theia is not configured or the fetch fails (T3 then stays
#'   NA - no regression).
#' @noRd
build_sufosat_layer <- function(cfg, project_path, aoi, crs = 2154) {
  if (is.null(aoi) || !inherits(aoi, "sf") || nrow(aoi) == 0) return(NULL)

  aoi_2154 <- tryCatch(sf::st_transform(aoi, 2154), error = function(e) NULL)
  if (is.null(aoi_2154)) return(NULL)

  # Cache key : AOI bbox only (the rasters are the raw national coverage
  # cropped to the AOI ; window/proba are applied downstream in the indicator).
  bb  <- as.numeric(sf::st_bbox(aoi_2154))
  key <- substr(rlang::hash(list(round(bb, 0))), 1, 16)
  cache_dir <- file.path(project_path, "cache", "layers", "sufosat")
  if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)
  dates_tif <- file.path(cache_dir, paste0("dates_", key, ".tif"))
  proba_tif <- file.path(cache_dir, paste0("proba_", key, ".tif"))

  if (file.exists(dates_tif) && file.exists(proba_tif)) {
    out <- tryCatch(
      list(dates = terra::rast(dates_tif), proba = terra::rast(proba_tif)),
      error = function(e) NULL)
    if (!is.null(out)) {
      cli::cli_alert_info("Coupes rases : rasters SUFOSAT lus depuis le cache")
      return(out)
    }
  }

  # Acquire from Theia - needs S3 credentials (TLD_* env vars) configured once.
  # Le coeur signe desormais les URLs en interne via la gateway
  # signing.stac.teledetection.fr (R pur) : `theia_configure_s3()` est deprecie
  # (n'active rien, avertit) et a ete retire. Seul le garde amont sur les cles
  # reste utile.
  if (!theia_api_key_configured()) {
    cli::cli_warn("Coupes rases : cl\u00e9s Theia (TLD_ACCESS_KEY / TLD_SECRET_KEY) absentes.")
    return(NULL)
  }

  fetched <- tryCatch({
    list(
      dates = nemeton::load_theia_source("sufosat", aoi_2154, asset = "dates"),
      proba = nemeton::load_theia_source("sufosat", aoi_2154, asset = "proba")
    )
  }, error = function(e) {
    cli::cli_warn("Coupes rases : load_theia_source a \u00e9chou\u00e9 : {conditionMessage(e)}")
    NULL
  })
  if (is.null(fetched) || is.null(fetched$dates) || is.null(fetched$proba)) {
    return(NULL)
  }

  # Crop to the AOI (safety - load already reads by bbox) then cache.
  aoi_vect <- tryCatch(terra::vect(aoi_2154), error = function(e) NULL)
  crop_to_aoi <- function(r) {
    if (is.null(aoi_vect)) return(r)
    tryCatch(terra::crop(r, terra::project(aoi_vect, terra::crs(r))),
             error = function(e) r)
  }
  dates <- crop_to_aoi(fetched$dates)
  proba <- crop_to_aoi(fetched$proba)

  tryCatch({
    terra::writeRaster(dates, dates_tif, overwrite = TRUE)
    terra::writeRaster(proba, proba_tif, overwrite = TRUE)
  }, error = function(e) {
    cli::cli_warn("Coupes rases : cache non \u00e9crit : {conditionMessage(e)}")
  })

  cli::cli_alert_success("Coupes rases : rasters SUFOSAT acquis (dates + proba)")
  list(dates = dates, proba = proba)
}

#' Acquire + cache the Theia LST raster for A5 urban cooling (spec 032)
#'
#' @description
#' Fetches the Theia surface-temperature (LST, Thermocity) raster for the AOI and
#' caches it under \code{<project>/cache/layers/lst/}, mirroring
#' \code{build_sufosat_layer()} / \code{build_foret_ancienne_layer()}. All the
#' business logic (the A5 score, the local-ring reference, the direct-sense
#' normalisation) stays in the core
#' (\code{nemeton::indicateur_a5_rafraichissement} + \code{create_family_index});
#' this helper only acquires and forwards the LST raster.
#'
#' LST is kelvin (float32, nodata \code{-32768} filtered by the core). Thermocity
#' covers a few metropolitan areas only - on a rural project the fetch returns
#' \code{NULL} and A5 stays NA (no regression). The cache key is the AOI bbox
#' (the raw coverage read by bounding box; \code{buffer_m} is applied downstream
#' in the indicator, not baked into the raster).
#'
#' @param cfg List from \code{metadata$lst_urbain}. Only \code{enabled} is read by
#'   the caller; the acquisition itself needs no other field.
#' @param project_path Character. Project root (for the cache directory).
#' @param aoi An sf of the compute units (area of interest).
#' @param crs EPSG code the AOI is expressed in (default 2154).
#'
#' @return A \code{SpatRaster} (LST, kelvin), or \code{NULL} when Theia is not
#'   configured or the fetch fails / the AOI is outside urban coverage.
#' @noRd
build_lst_layer <- function(cfg, project_path, aoi, crs = 2154) {
  if (is.null(aoi) || !inherits(aoi, "sf") || nrow(aoi) == 0) return(NULL)

  aoi_2154 <- tryCatch(sf::st_transform(aoi, 2154), error = function(e) NULL)
  if (is.null(aoi_2154)) return(NULL)

  # Cache key : AOI bbox only (raw LST coverage cropped to the AOI ; buffer_m is
  # applied downstream in indicateur_a5_rafraichissement, not in the raster).
  bb  <- as.numeric(sf::st_bbox(aoi_2154))
  key <- substr(rlang::hash(list(round(bb, 0))), 1, 16)
  cache_dir <- file.path(project_path, "cache", "layers", "lst")
  if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)
  lst_tif <- file.path(cache_dir, paste0("lst_", key, ".tif"))

  if (file.exists(lst_tif)) {
    out <- tryCatch(terra::rast(lst_tif), error = function(e) NULL)
    if (!is.null(out)) {
      cli::cli_alert_info("Rafra\u00eechissement urbain : LST lue depuis le cache")
      return(out)
    }
  }

  # Acquire from Theia - needs S3 credentials (TLD_* env vars) configured once.
  # Garde amont sur les cles (meme contrat que SUFOSAT).
  if (!theia_api_key_configured()) {
    cli::cli_warn("Rafra\u00eechissement urbain : cl\u00e9s Theia (TLD_ACCESS_KEY / TLD_SECRET_KEY) absentes.")
    save_source_status(project_path, "theia_lst",
                       list(reason = "no_credentials", available = FALSE, n_assets = 0L))
    return(NULL)
  }

  # Demander AVANT de telecharger pourquoi la source repondrait. Sur un projet
  # rural, Thermocity n'a aucune scene : on payait jusqu'ici une requete STAC,
  # un echec et un tryCatch pour un resultat connu d'avance, et surtout la cause
  # se perdait dans un `cli_warn` que l'interface ne lit pas.
  # `NULL` = le coeur ne sait pas repondre (version anterieure a
  # `theia_source_status`) : on retombe alors sur le comportement d'avant, sans
  # court-circuit et sans statut invente.
  status <- theia_source_status_safe("theia_lst", aoi_2154)
  if (!is.null(status)) {
    save_source_status(project_path, "theia_lst", status)
    if (!isTRUE(status$available)) {
      cli::cli_alert_info(
        "Rafra\u00eechissement urbain : source indisponible ({status$reason}) \u2014 A5 restera NA")
      return(NULL)
    }
  }

  lst <- tryCatch(
    nemeton::load_theia_source("theia_lst", aoi_2154, asset = "LST"),
    error = function(e) {
      cli::cli_warn("Rafra\u00eechissement urbain : load_theia_source a \u00e9chou\u00e9 : {conditionMessage(e)}")
      NULL
    })
  # Hors couverture urbaine (Thermocity = quelques metropoles) -> NULL, A5 = NA.
  if (is.null(lst)) {
    # Le coeur n'a pas su nous prevenir en amont : la cause reste indistincte,
    # on l'enregistre comme erreur plutot que de laisser le statut precedent
    # affirmer une couverture qui n'a pas repondu.
    if (is.null(status)) {
      save_source_status(project_path, "theia_lst",
                         list(reason = "error", available = FALSE, n_assets = 0L))
    }
    return(NULL)
  }

  # Crop to the AOI (safety - load already reads by bbox) then cache.
  aoi_vect <- tryCatch(terra::vect(aoi_2154), error = function(e) NULL)
  if (!is.null(aoi_vect)) {
    lst <- tryCatch(terra::crop(lst, terra::project(aoi_vect, terra::crs(lst))),
                    error = function(e) lst)
  }
  tryCatch(terra::writeRaster(lst, lst_tif, overwrite = TRUE),
           error = function(e) cli::cli_warn(
             "Rafra\u00eechissement urbain : cache non \u00e9crit : {conditionMessage(e)}"))

  # Le telechargement a abouti : si le coeur ne sait pas repondre, on le note
  # quand meme, sinon le panneau des sources resterait muet sur un projet qui
  # marche.
  if (is.null(status)) {
    save_source_status(project_path, "theia_lst",
                       list(reason = "ok", available = TRUE, n_assets = NA_integer_))
  }

  cli::cli_alert_success("Rafra\u00eechissement urbain : LST acquise (Theia Thermocity)")
  lst
}


#' Download layers for parcels
#'
#' @description
#' Downloads and caches all required data layers for the parcels extent.
#'
#' @param parcels sf object. Parcels to compute indicators for.
#' @param project_path Character. Path to project directory.
#' @param progress_callback Function. Progress callback.
#' @param annule Optional function; `TRUE` once the user stopped the run.
#'
#' @return nemeton_layers object with downloaded data.
#'
#' @noRd
download_layers_for_parcels <- function(parcels,
                                        project_path,
                                        progress_callback = NULL,
                                        annule = NULL) {

  cache_dir <- file.path(project_path, "cache", "layers")
  if (!dir.exists(cache_dir)) {
    dir.create(cache_dir, recursive = TRUE)
  }

  # Get bounding box with 200m buffer

  # Buffer in a projected CRS (Lambert-93) to ensure meters, then convert

  # back to WGS84 for WFS queries. Applying a numeric offset directly to

  # WGS84 coordinates would treat the value as degrees instead of metres,
  # producing a bbox that covers most of the globe.
  buffer_m <- 200
  parcels_proj <- sf::st_transform(parcels, 2154)
  parcels_buffered <- sf::st_buffer(parcels_proj, buffer_m)
  parcels_buffered_wgs84 <- sf::st_transform(parcels_buffered, 4326)
  bbox_buffered <- as.numeric(sf::st_bbox(parcels_buffered_wgs84))

  # Initialize layers structure
  rasters <- list()
  vectors <- list()
  download_warnings <- list()  # Collect download warnings for UI display
  # Provenance du NDVI : "s2_l2a" (reflectance calibree) ou "wms_irc" (ortho
  # d'affichage). Un NDVI ne se lit pas sans savoir d'ou il vient.
  ndvi_provenance <- NULL

  total_sources <- length(DATA_SOURCES$rasters) + length(DATA_SOURCES$vectors)
  completed <- 0

  # Mapping source names to translation keys
  source_translation_keys <- list(
    ndvi = "source_ndvi",
    dem = "source_dem",
    forest_cover = "source_forest_cover",
    lidar_mnh = "source_lidar_mnh",
    lidar_mnt = "source_lidar_mnt",
    lidar_copc = "source_lidar_copc",
    protected_areas = "source_protected_areas",
    water_network = "source_water_network",
    water_points = "source_water_points",
    water_surfaces = "source_water_surfaces",
    roads = "source_roads",
    buildings = "source_buildings",
    bdforet = "source_bdforet",
    population = "source_population"
  )

  # Download raster sources
  for (source_name in names(DATA_SOURCES$rasters)) {
    source <- DATA_SOURCES$rasters[[source_name]]

    # Get translated source name
    translation_key <- source_translation_keys[[source_name]] %||% source_name
    translated_name <- paste0("download:", translation_key)

    if (!is.null(progress_callback)) {
      progress_callback(list(
        completed = completed,
        total = total_sources,
        current = translated_name,
        source_key = translation_key
      ))
    }

    tryCatch({
      raster_data <- NULL

      # C2 : la serie Sentinel-2 L2A du projet prime sur l'ortho IRC du WMS.
      # L'ortho n'est pas *fausse*, elle est *non calibree* (8 bits etires pour
      # l'affichage) - acceptable en repli, pas comme source de reference.
      if (identical(source_name, "ndvi")) {
        raster_data <- build_s2_ndvi_layer(cache_dir, aoi = parcels_buffered_wgs84)
        ndvi_provenance <- if (!is.null(raster_data)) "s2_l2a" else NULL
      }

      if (is.null(raster_data)) {
        raster_data <- download_raster_source(
          source_name = source_name,
          source_config = source,
          bbox = bbox_buffered,
          cache_dir = cache_dir,
          progress_callback = progress_callback
        )
        if (identical(source_name, "ndvi") && !is.null(raster_data)) {
          ndvi_provenance <- "wms_irc"
          cli::cli_alert_warning(
            "C2 : NDVI d\u00e9riv\u00e9 de l'ortho IRC WMS (non calibr\u00e9) - \\
            aucune s\u00e9rie Sentinel-2 en cache pour ce projet")
        }
      }

      if (!is.null(raster_data)) {
        rasters[[source_name]] <- raster_data
      } else if (source_name == "forest_cover") {
        # Special warning for OSO download failure
        global_oso_dir <- file.path(get_global_cache_dir(), "oso")
        download_warnings <- c(download_warnings, list(list(
          type = "warning",
          source = "OSO",
          key = "dl_oso_echec_manuel", args = list(global_oso_dir),
          message = paste0(
            "Le t\u00e9l\u00e9chargement OSO a \u00e9chou\u00e9 (fichier de 6 Go). ",
            "T\u00e9l\u00e9chargez manuellement depuis: ",
            "https://entrepot.recherche.data.gouv.fr/dataset.xhtml?persistentId=doi:10.57745/UZ2NJ7 ",
            "et placez oso.tif dans: ", global_oso_dir
          ),
          time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
        )))
      } else if (source$source == "ign_lidar_hd") {
        # Warning when LiDAR HD tiles are not available for this area
        product_label <- toupper(source$product %||% "MNH")
        download_warnings <- c(download_warnings, list(list(
          type = "info",
          source = paste0("LiDAR HD ", product_label),
          key = "dl_lidar_absent_alt", args = list(product_label),
          message = paste0(
            "Aucune dalle LiDAR HD ", product_label,
            " disponible pour cette zone. ",
            "La couverture LiDAR HD de l'IGN est progressive et ne couvre pas encore tout le territoire. ",
            "Les indicateurs concern\u00e9s utiliseront des donn\u00e9es alternatives (NDVI, BD ALTI)."
          ),
          time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
        )))
      }
    }, error = function(e) {
      cli::cli_warn("Failed to download {source$name}: {e$message}")
      if (source_name == "forest_cover") {
        global_oso_dir <- file.path(get_global_cache_dir(), "oso")
        download_warnings <<- c(download_warnings, list(list(
          type = "warning",
          source = "OSO",
          key = "dl_oso_echec_err", args = list(e$message, global_oso_dir),
          message = paste0(
            "Le t\u00e9l\u00e9chargement OSO a \u00e9chou\u00e9: ", e$message, ". ",
            "T\u00e9l\u00e9chargez manuellement depuis: ",
            "https://entrepot.recherche.data.gouv.fr/dataset.xhtml?persistentId=doi:10.57745/UZ2NJ7 ",
            "et placez oso.tif dans: ", global_oso_dir
          ),
          time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
        )))
      }
    })

    completed <- completed + 1
  }

  # Download vector sources
  for (source_name in names(DATA_SOURCES$vectors)) {
    source <- DATA_SOURCES$vectors[[source_name]]

    # Get translated source name
    translation_key <- source_translation_keys[[source_name]] %||% source_name
    translated_name <- paste0("download:", translation_key)

    if (!is.null(progress_callback)) {
      progress_callback(list(
        completed = completed,
        total = total_sources,
        current = translated_name,
        source_key = translation_key
      ))
    }

    tryCatch({
      vector_data <- download_vector_source(
        source_name = source_name,
        source_config = source,
        bbox = bbox_buffered,
        cache_dir = cache_dir
      )

      if (!is.null(vector_data)) {
        vectors[[source_name]] <- vector_data
      } else if (identical(source_name, "water_points")) {
        # Absente : le coeur replie W1 sur le reseau de surface, W1 n'est pas NA.
        # Le message commun (retourneront NA) serait faux ici.
        download_warnings <- c(download_warnings, list(list(
          type = "info",
          source = source$name,
          key = "dl_w1_sources_absentes", args = list(),
          message = paste0(
            "Sources non t\u00e9l\u00e9charg\u00e9es : W1 est calcul\u00e9 ",
            "sur le seul r\u00e9seau de surface."
          ),
          time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
        )))
      } else {
        translation_key <- source_translation_keys[[source_name]] %||% source_name
        download_warnings <- c(download_warnings, list(list(
          type = "info",
          source = source$name,
          key = "dl_source_vide", args = list(source$name),
          message = paste0(
            "Aucune donn\u00e9e trouv\u00e9e pour ", source$name,
            " dans cette zone. Les indicateurs concern\u00e9s utiliseront ",
            "des donn\u00e9es alternatives ou retourneront NA."
          ),
          time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
        )))
      }
    }, error = function(e) {
      cli::cli_warn("Failed to download {source$name}: {e$message}")
    })

    completed <- completed + 1
  }

  # Download point cloud sources (LiDAR COPC tiles)
  point_clouds <- list()
  pc_sources <- DATA_SOURCES$point_clouds %||% list()

  for (source_name in names(pc_sources)) {
    source <- pc_sources[[source_name]]

    translation_key <- source_translation_keys[[source_name]] %||% source_name
    translated_name <- paste0("download:", translation_key)

    if (!is.null(progress_callback)) {
      progress_callback(list(
        completed = completed,
        total = total_sources + length(pc_sources),
        current = translated_name,
        source_key = translation_key
      ))
    }

    tryCatch({
      if (source$source == "ign_lidar_hd") {
        pc_files <- download_ign_lidar_hd(
          bbox = bbox_buffered,
          cache_dir = cache_dir,
          product = source$product %||% "nuage",
          progress_callback = progress_callback
        )
        if (!is.null(pc_files)) {
          point_clouds[[source_name]] <- pc_files
        } else {
          product_label <- toupper(source$product %||% "NUAGE")
          download_warnings <- c(download_warnings, list(list(
            type = "info",
            source = paste0("LiDAR HD ", product_label),
            key = "dl_lidar_absent_nuage", args = list(product_label),
            message = paste0(
              "Aucune dalle LiDAR HD ", product_label,
              " (nuages de points) disponible pour cette zone. ",
              "La couverture LiDAR HD de l'IGN est progressive et ne couvre pas encore tout le territoire."
            ),
            time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
          )))
        }
      }
    }, error = function(e) {
      cli::cli_warn("Failed to download {source$name}: {e$message}")
    })

    completed <- completed + 1
  }

  # Promote LiDAR HD MNT (1 m) to the canonical `dem` slot when it
  # is available: W3 (TWI), R1 (fire), R2 (storm), R3 (drought)
  # and the erosion risk all look up `rasters$dem` via
  # resolve_raster_layer(). Replacing BD ALTI 25 m with LiDAR MNT
  # 1 m lifts the terrain-derived indicators to NDP-1 precision
  # whenever LiDAR HD tiles exist for the AOI.
  # Garde-fou final : un raster LiDAR sans pixel valide sur l'emprise ne doit
  # remplacer ni le DEM ni servir de CHM (brief 2026-10-09, dalles vides).
  for (slot in c("lidar_mnh", "lidar_mnt")) {
    if (inherits(rasters[[slot]], "SpatRaster") &&
        !.raster_utilisable(rasters[[slot]], parcels, slot)) {
      rasters[[slot]] <- NULL
    }
  }
  if (!is.null(rasters$lidar_mnt) &&
      inherits(rasters$lidar_mnt, "SpatRaster")) {
    cli::cli_alert_success(
      "Using LiDAR HD MNT (1 m) for terrain indicators instead of BD ALTI 25 m"
    )
    rasters$dem <- rasters$lidar_mnt
  }

  # Optional Canopy Height Model (spec 005 phase 6). Auto-enabled
  # whenever the `opencanopy` package is installed, unless the user
  # opted out via option `nemetonshiny.chm = "none"` or environment
  # variable `NEMETONSHINY_DISABLE_CHM`. The effective provenance is
  # reported back as `chm_source` (either "opencanopy" on success or
  # "none" on skip/failure) so downstream code (badge in mod_synthesis,
  # detect_ndp augmented flag) reflects what actually happened.
  chm_pct_masked <- NULL
  chm_source <- "none"

  # Step 1: try LiDAR HD MNH (direct aerial measurement, ~0.5 m
  # vertical accuracy). IGN coverage is partial in 2026 (full France
  # planned by end of year); a missing-tile return lets us fall back
  # to Open-Canopy ML for AOIs not yet flown.
  if (chm_lidar_enabled()) {
    if (!is.null(progress_callback)) {
      progress_callback(list(
        completed = total_sources + length(pc_sources),
        total     = total_sources + length(pc_sources),
        current   = "chm_phase:lidar_hd_download",
        source_key = NULL
      ))
    }
    lidar_out <- tryCatch(
      download_chm_lidar_hd(parcels, cache_dir,
                            progress_callback = progress_callback),
      error = function(e) {
        cli::cli_warn("LiDAR HD CHM fetch failed: {e$message}")
        NULL
      }
    )
    if (!is.null(lidar_out) && !is.null(lidar_out$chm) &&
        .raster_utilisable(lidar_out$chm, parcels, "chm lidar_hd")) {
      rasters$chm <- lidar_out$chm
      chm_pct_masked <- lidar_out$pct_masked
      chm_source <- "lidar_hd"
      cli::cli_alert_success("Using LiDAR HD MNH as CHM source")
    }
  }

  # Step 1.2: Local lasR fallback - when the IGN MNH raster tiles
  # failed (regularly the case in 2026: CDN serves the NUAGE COPC
  # layer reliably but the pre-rasterised MNH/MNT layers return
  # per-tile 404), derive the CHM directly from the cached
  # `.copc.laz` point clouds via `nemeton::compute_dtm_chm_from_laz`
  # (lasR pipeline). This is a real measurement (vs Open-Canopy's
  # ML prediction), runs locally (no GPU / no model download), and
  # has a lighter install footprint (`lasR` vs torch/rasterio/smp/timm).
  # Open-Canopy keeps its place as a last-resort fallback for AOIs
  # that are not yet flown by IGN LiDAR HD.
  if (chm_source == "none" && chm_lasr_fallback_enabled()) {
    if (!is.null(progress_callback)) {
      progress_callback(list(
        completed = total_sources + length(pc_sources),
        total     = total_sources + length(pc_sources),
        current   = "chm_phase:lasr_fallback",
        source_key = NULL
      ))
    }
    lasr_out <- tryCatch(
      download_chm_lasr_from_copc(parcels, cache_dir,
                                  progress_callback = progress_callback),
      error = function(e) {
        cli::cli_warn("lasR CHM derivation failed: {e$message}")
        download_warnings <<- c(download_warnings, list(list(
          type = "warning", source = "lasR",
          key = "dl_lasr_echec", args = list(e$message),
          message = paste0("D\u00e9rivation CHM via lasR \u00e9chou\u00e9e : ", e$message),
          time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
        )))
        NULL
      }
    )
    if (!is.null(lasr_out) && !is.null(lasr_out$chm) &&
        .raster_utilisable(lasr_out$chm, parcels, "chm lasr")) {
      rasters$chm <- lasr_out$chm
      if (!is.null(lasr_out$mnt) && is.null(rasters$lidar_mnt) &&
          .raster_utilisable(lasr_out$mnt, parcels, "mnt lasr")) {
        rasters$lidar_mnt <- lasr_out$mnt
        rasters$dem <- lasr_out$mnt
        cli::cli_alert_success(
          "Using lasR-derived MNT (1 m) for terrain indicators"
        )
      }
      chm_pct_masked <- NA_real_
      chm_source <- "lasr"
      cli::cli_alert_success("Using lasR-derived MNH as CHM source")
    }
  }

  # Step 1.5: Theia FORMSpoT - public canopy height (NDP 0), used when
  # LiDAR HD is not available for the AOI. This is the primary path
  # that unblocks the Production family (P1/P2/P3) and E1 from public
  # Theia data. Only attempted when Theia is fully ready (Python SDK +
  # API key); otherwise skipped silently and the pipeline degrades to
  # Open-Canopy.
  if (chm_source == "none" && theia_chm_enabled()) {
    if (!is.null(progress_callback)) {
      progress_callback(list(
        completed = total_sources + length(pc_sources),
        total     = total_sources + length(pc_sources),
        current   = "chm_phase:theia_formspot",
        source_key = NULL
      ))
    }
    theia_out <- tryCatch(
      download_chm_theia(parcels, rasters = rasters, vectors = vectors),
      error = function(e) {
        cli::cli_warn("Theia FORMSpoT CHM fetch failed: {e$message}")
        download_warnings <<- c(download_warnings, list(list(
          type = "warning", source = "Theia FORMSpoT",
          key = "dl_formspot_echec", args = list(e$message),
          message = paste0("CHM Theia FORMSpoT non disponible: ", e$message),
          time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
        )))
        NULL
      }
    )
    if (!is.null(theia_out) && !is.null(theia_out$chm) &&
        .raster_utilisable(theia_out$chm, parcels, "chm theia")) {
      rasters$chm <- theia_out$chm
      chm_pct_masked <- theia_out$pct_masked
      chm_source <- theia_out$source
      cli::cli_alert_success("Using Theia FORMSpoT as CHM source")
    }
  }

  # Step 1.6: Secondary Theia rasters (FAPAR, snow, soil moisture).
  # Each is optional and forwarded to the matching nemeton indicator
  # argument by compute_single_indicator(); a missing slot just means
  # the indicator keeps its legacy data path.
  if (theia_chm_enabled()) {
    theia_layers <- tryCatch(
      download_theia_layers(parcels),
      error = function(e) {
        cli::cli_warn("Theia secondary layers failed: {e$message}")
        list()
      }
    )
    for (slot in names(theia_layers)) {
      if (is.null(rasters[[slot]])) rasters[[slot]] <- theia_layers[[slot]]
    }
  }

  # Step 2: Open-Canopy ML - only if LiDAR HD / Theia was skipped or failed.
  if (chm_source == "none" && chm_auto_enabled()) {
    if (!is.null(progress_callback)) {
      # Not "download:" - the pipeline fetches the IGN ortho once
      # (cheap) but the bulk of the time is the PVTv2/UNet ML
      # inference. Use a dedicated task key so the UI shows
      # "Inference CHM Open-Canopy" instead of a misleading
      # "Telechargement ..." status.
      progress_callback(list(
        completed = total_sources + length(pc_sources),
        total     = total_sources + length(pc_sources),
        current   = "chm_inference_opencanopy",
        source_key = NULL
      ))
    }
    # Relay per-tile progress from opencanopy's WMS download loop
    # into the outer progress_callback so the Shiny status line
    # reads e.g. "Telechargement tuile RVB 5/28 (Open-Canopy)..."
    # rather than staying frozen on the generic "Inference CHM"
    # label while 2 minutes of tiles go by.
    chm_progress <- if (is.null(progress_callback)) NULL else
      function(ev) {
        if (!is.list(ev) || is.null(ev$type)) return(invisible())
        current <- switch(ev$type,
          phase = {
            step <- ev$step %||% "?"
            if (!is.null(ev$model) && nzchar(ev$model))
              sprintf("chm_phase:%s:%s", step, ev$model)
            else
              sprintf("chm_phase:%s", step)
          },
          tile_phase_start = sprintf("chm_tile_start:%s:%d",
                                     ev$prefix %||% "ortho",
                                     ev$n_tiles %||% 0L),
          tile = sprintf("chm_tile:%s:%d:%d",
                         ev$prefix %||% "ortho",
                         ev$idx %||% 0L,
                         ev$n_tiles %||% 0L),
          inference_phase_start = sprintf("chm_inference_start:%d",
                                          ev$n_tiles %||% 0L),
          inference_tile = sprintf("chm_inference_tile:%d:%d",
                                   ev$idx %||% 0L,
                                   ev$n_tiles %||% 0L),
          NULL
        )
        if (is.null(current)) return(invisible())
        progress_callback(list(
          completed = total_sources + length(pc_sources),
          total     = total_sources + length(pc_sources),
          current   = current,
          source_key = NULL
        ))
      }

    chm_out <- tryCatch(
      download_chm_opencanopy(parcels, cache_dir, rasters, vectors,
                              progress_callback = chm_progress,
                              annule = annule),
      error = function(e) {
        cli::cli_warn("Open-Canopy CHM fetch failed: {e$message}")
        download_warnings <<- c(download_warnings, list(list(
          type = "warning", source = "Open-Canopy",
          key = "dl_opencanopy_echec", args = list(e$message),
          message = paste0("Open-Canopy CHM non disponible: ", e$message),
          time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
        )))
        NULL
      }
    )
    if (!is.null(chm_out) && !is.null(chm_out$chm) &&
        .raster_utilisable(chm_out$chm, parcels, "chm opencanopy")) {
      rasters$chm <- chm_out$chm
      chm_pct_masked <- chm_out$pct_masked
      chm_source <- "opencanopy"
    }
  }

  # No CHM at all and Theia is not ready: surface an explicit warning
  # so the user understands why the Production family (P1/P2/P3) and
  # E1 cannot be computed and how to fix it (configure the Theia API
  # key / Python prerequisite via the gear menu).
  if (chm_source == "none" && !isTRUE(theia_status()$ready)) {
    download_warnings <- c(download_warnings, list(list(
      type = "info",
      source = "Theia FORMSpoT",
      key = "dl_chm_absent",
      message = paste0(
        "Aucun CHM disponible (LiDAR HD absent, Theia non configur\u00e9). ",
        "Les indicateurs Production (P1/P2/P3) et E1 ne pourront pas \u00eatre ",
        "calcul\u00e9s. Configurez la cl\u00e9 API Theia via le menu de configuration."
      ),
      time = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    )))
  }

  if (!is.null(progress_callback)) {
    progress_callback(list(
      completed = total_sources + length(pc_sources),
      total = total_sources + length(pc_sources),
      current = "download_complete",
      source_key = NULL
    ))
  }

  # Create nemeton_layers object
  structure(
    list(
      rasters = rasters,
      vectors = vectors,
      point_clouds = point_clouds,
      bbox = bbox_buffered,
      crs = sf::st_crs(parcels),
      cache_dir = cache_dir,
      chm_source = chm_source,
      chm_pct_masked = chm_pct_masked,
      ndvi_provenance = ndvi_provenance,
      warnings = download_warnings  # Include download warnings for UI display
    ),
    class = "nemeton_layers"
  )
}


# ============================================================
# CHM fetch via opencanopy (spec 005 phase 6)
# ============================================================

# Pipeline Open-Canopy + sanitize_chm, producing a cleaned CHM
# suitable for indicators P1/P2/C1/B2/R2.
#
# Runs synchronously: opencanopy::pipeline_aoi_to_chm() downloads
# IGN ortho (RVB + IRC), resamples to 1.5 m, runs the ML model
# (Python + GPU recommended), then we apply nemeton::sanitize_chm
# with whatever mask layers we already downloaded.
#
# @param parcels sf of UGFs (user parcels).
# @param cache_dir Character. Project-level cache directory.
# @param rasters List of already-downloaded raster layers (may
#   include `ndvi`).
# @param vectors List of already-downloaded vector layers (may
#   include `bdforet`, `buildings`, `water_surfaces`).
#
# @return list(chm = SpatRaster, pct_masked = numeric,
#   steps_applied = chr), or NULL if opencanopy is unavailable
#   or the pipeline fails.
#
# @noRd
#' Report whether Open-Canopy CHM should be attempted automatically.
#'
#' The pipeline is opt-out: it runs whenever the `opencanopy` package
#' is installed, unless the user forces it off via
#' `options(nemetonshiny.chm = "none")` or the environment variable
#' `NEMETONSHINY_DISABLE_CHM=1`. A hard-failing opencanopy call
#' (missing Python, missing model, network) is still caught by the
#' tryCatch in `download_layers_for_parcels()` and degraded silently.
#'
#' @return Logical.
#' @noRd
chm_auto_enabled <- function() {
  if (identical(getOption("nemetonshiny.chm"), "none")) {
    cli::cli_alert_info(
      "CHM skipped: options(nemetonshiny.chm = \"none\") is set."
    )
    return(FALSE)
  }
  env_val <- Sys.getenv("NEMETONSHINY_DISABLE_CHM")
  if (nzchar(env_val) && env_val != "0") {
    cli::cli_alert_info(
      "CHM skipped: env var NEMETONSHINY_DISABLE_CHM = {.val {env_val}}. \\
       Unset with Sys.unsetenv(\"NEMETONSHINY_DISABLE_CHM\") to re-enable."
    )
    return(FALSE)
  }
  if (!requireNamespace(.OPENCANOPY_PKG, quietly = TRUE)) {
    cli::cli_alert_info(
      "CHM skipped: package {.pkg opencanopy} is not installed."
    )
    return(FALSE)
  }
  TRUE
}


#' Report whether LiDAR HD MNH CHM should be attempted automatically.
#'
#' Opt-out: runs whenever \pkg{happign} is installed, unless the user
#' forces it off via \code{options(nemetonshiny.chm = "none")},
#' \code{options(nemetonshiny.chm_source = "opencanopy")} or env var
#' \code{NEMETONSHINY_DISABLE_CHM=1}. LiDAR HD coverage is incomplete
#' in France (target 2026); a missing-tile failure is caught by the
#' tryCatch in \code{download_layers_for_parcels()} and the pipeline
#' falls back to Open-Canopy ML.
#'
#' @return Logical.
#' @noRd
chm_lidar_enabled <- function() {
  if (identical(getOption("nemetonshiny.chm"), "none")) return(FALSE)
  env_val <- Sys.getenv("NEMETONSHINY_DISABLE_CHM")
  if (nzchar(env_val) && env_val != "0") return(FALSE)
  if (identical(getOption("nemetonshiny.chm_source"), "opencanopy")) {
    cli::cli_alert_info(
      "LiDAR HD CHM skipped: options(nemetonshiny.chm_source) = \"opencanopy\"."
    )
    return(FALSE)
  }
  if (!requireNamespace("happign", quietly = TRUE)) {
    cli::cli_alert_info(
      "LiDAR HD CHM skipped: package {.pkg happign} is not installed."
    )
    return(FALSE)
  }
  TRUE
}


#' Is the lasR fallback enabled?
#'
#' @description
#' Returns TRUE when both \pkg{lasR} (the R bindings to PDAL/lasR for
#' point-cloud rasterisation) and \pkg{nemeton} (>= 0.48.0, exporting
#' \code{compute_dtm_chm_from_laz}) are available, and the user has not
#' opted out via \code{options(nemetonshiny.chm_lasr_fallback = "off")}
#' or env var \code{NEMETONSHINY_DISABLE_CHM_LASR=1}.
#'
#' Emits a one-line cli::cli_alert_info on skip so the user understands
#' why the fallback was bypassed and how to enable it (typically just
#' \code{install.packages("lasR", repos = "https://r-lidar.r-universe.dev")}).
#'
#' @return Logical.
#' @noRd
chm_lasr_fallback_enabled <- function() {
  if (identical(getOption("nemetonshiny.chm_lasr_fallback"), "off")) {
    return(FALSE)
  }
  env_val <- Sys.getenv("NEMETONSHINY_DISABLE_CHM_LASR")
  if (nzchar(env_val) && env_val != "0") return(FALSE)
  if (!requireNamespace("lasR", quietly = TRUE)) {
    cli::cli_alert_info(get_i18n("fr")$t("chm_fallback_lasr_skip_no_pkg"))
    return(FALSE)
  }
  if (!"compute_dtm_chm_from_laz" %in% getNamespaceExports("nemeton")) {
    cli::cli_alert_info(
      "lasR fallback skipped: {.pkg nemeton} (>= 0.48.0) does not export
       compute_dtm_chm_from_laz."
    )
    return(FALSE)
  }
  TRUE
}


#' Derive a CHM (and MNT) from cached LiDAR HD COPC tiles via lasR
#'
#' @description
#' When the IGN pre-rasterised MNH/MNT layers fail to download (regular
#' occurrence: the CDN serves NUAGE COPC reliably but pre-computed
#' rasters return per-tile 404), but at least one
#' \code{<cache_dir>/lidar_nuage/*.copc.laz} (or \code{*.laz}) is on
#' disk, derive the CHM and MNT directly from the point cloud via
#' \code{nemeton::compute_dtm_chm_from_laz()} (lasR pipeline). Mirrors
#' the contract of \code{download_chm_lidar_hd()} and
#' \code{download_chm_opencanopy()} so the call site can swap sources
#' without further branching.
#'
#' @param parcels sf of project parcels (any CRS).
#' @param cache_dir Character. Project cache directory (typically
#'   \code{<project>/cache/layers}).
#' @param progress_callback Optional progress callback (NULL or a
#'   function compatible with the other CHM helpers).
#'
#' @return \code{list(chm = SpatRaster, mnt = SpatRaster, source = "lasr")}
#'   or NULL when no .laz is present / lasR fails. The rasters are
#'   loaded from the GeoTIFFs that
#'   \code{nemeton::compute_dtm_chm_from_laz()} writes to
#'   \code{<cache_dir>/lidar_mnt/dtm.tif} and
#'   \code{<cache_dir>/lidar_mnh/chm.tif} (NMT cache convention, same
#'   layout that \code{nemeton::resolve_project_*()} expects).
#'
#' @noRd
download_chm_lasr_from_copc <- function(parcels, cache_dir,
                                        progress_callback = NULL) {
  laz_dir <- file.path(cache_dir, "lidar_nuage")
  dtm_dir <- file.path(cache_dir, "lidar_mnt")
  chm_dir <- file.path(cache_dir, "lidar_mnh")

  i18n <- get_i18n("fr")

  if (!dir.exists(laz_dir)) {
    cli::cli_alert_info(i18n$t("chm_fallback_lasr_skip_no_tiles"))
    return(NULL)
  }
  laz_files <- list.files(laz_dir,
                          pattern = "\\.(copc\\.)?laz$",
                          full.names = TRUE,
                          ignore.case = TRUE)
  laz_files <- laz_files[file.info(laz_files)$size > 1024]
  if (length(laz_files) == 0) {
    cli::cli_alert_info(i18n$t("chm_fallback_lasr_skip_no_tiles"))
    return(NULL)
  }

  cli::cli_alert_info(
    i18n$t("chm_fallback_lasr_start", n = length(laz_files))
  )
  if (!is.null(progress_callback)) {
    progress_callback(list(current = "chm_phase:lasr_fallback",
                           completed = 0, total = 1))
  }

  # AOI in Lambert-93 (IGN LiDAR HD native CRS) with a 50 m buffer to
  # avoid edge artefacts at parcel boundaries.
  aoi_l93 <- sf::st_buffer(sf::st_transform(parcels, 2154), 50)

  start <- Sys.time()
  out <- .lasr_executer(
    list(laz_dir = laz_dir, dtm_dir = dtm_dir, chm_dir = chm_dir, res = 1,
         aoi = aoi_l93, overwrite = FALSE, verbose = TRUE),
    tailles_dalles = file.size(laz_files),
    log_dir = dirname(dirname(cache_dir)))
  elapsed <- as.numeric(difftime(Sys.time(), start, units = "secs"))

  if (is.null(out) || is.null(out$chm)) {
    return(NULL)
  }

  chm_path <- if (is.character(out$chm)) out$chm else NULL
  mnt_path <- if (is.character(out$dtm)) out$dtm else
              if (is.character(out$mnt)) out$mnt else NULL

  if (is.null(chm_path) || !file.exists(chm_path)) {
    cli::cli_warn("lasR returned but CHM file not found at expected path.")
    return(NULL)
  }

  chm_rast <- terra::rast(chm_path)
  mnt_rast <- if (!is.null(mnt_path) && file.exists(mnt_path)) {
    terra::rast(mnt_path)
  } else {
    NULL
  }

  cli::cli_alert_success(
    i18n$t("chm_fallback_lasr_success", sec = round(elapsed, 1))
  )

  list(chm = chm_rast, mnt = mnt_rast, source = "lasr")
}


#' Run the lasR derivation in its own memory-capped scope, retrying once
#'
#' @description
#' An out-of-memory kill inside the computation's scope took the whole
#' computation with it (Couchey, 28 COPC tiles, killed twice at 12 GB after
#' 16 min). lasR now runs through `nemeton::run_memory_capped()`, in a sibling
#' scope capped at the job's budget: an overshoot kills lasR alone. A run killed
#' for memory is retried once with one worker; any other failure, or a second
#' one, returns `NULL`, and the CHM chain moves on to Theia and Open-Canopy.
#'
#' @param args Arguments of `nemeton::compute_dtm_chm_from_laz()`, `ncores`
#'   excepted.
#' @param tailles_dalles Numeric. Sizes of the COPC tiles, in bytes.
#' @param log_dir Directory of the child's log (project root), or `NULL`.
#' @param budget Bytes available to the run.
#' @return The value of `compute_dtm_chm_from_laz()`, or `NULL`.
#' @noRd
.lasr_executer <- function(args, tailles_dalles, log_dir = NULL,
                           budget = .lasr_budget_octets()) {
  ncores <- .lasr_ncores(tailles_dalles, budget)
  memory_max <- if (is.finite(budget)) sprintf("%dM", as.integer(budget / 2^20))
  log_path <- if (!is.null(log_dir) && dir.exists(file.path(log_dir, "data"))) {
    file.path(log_dir, "data", "lasr_child.log")
  }
  cli::cli_alert_info(
    "lasR: {ncores} worker(s), budget {round(budget / 1e9, 1)} GB, \
     about {round(.lasr_octets_par_worker(tailles_dalles) / 1e9, 1)} GB per worker")
  lancer <- function(n) {
    extra <- list()
    if ("log_path" %in% names(formals(nemeton::run_memory_capped)) &&
        !is.null(log_path)) extra$log_path <- log_path
    do.call(nemeton::run_memory_capped,
            c(list(fun = "compute_dtm_chm_from_laz", package = "nemeton",
                   args = c(args, list(ncores = n)), memory_max = memory_max,
                   quiet = FALSE), extra))
  }
  essai <- function(n) {
    tryCatch(lancer(n), error = function(e) {
      cli::cli_warn("lasR ({n} worker(s)) failed: {conditionMessage(e)}")
      structure(list(), class = "lasr_echec", message = conditionMessage(e))
    })
  }
  out <- essai(ncores)
  # Seule une mort par la memoire (verdict `oom-kill`, ou signal sans verdict
  # systemd) a une chance de passer avec moins de workers.
  par_memoire <- inherits(out, "lasr_echec") &&
    grepl("ran out of memory|was killed", attr(out, "message"))
  if (par_memoire && ncores > 1L) {
    cli::cli_alert_info("lasR: retrying with 1 worker")
    out <- essai(1L)
  }
  if (inherits(out, "lasr_echec")) {
    cli::cli_alert_warning("lasR abandoned; the CHM chain moves on to the next source")
    return(NULL)
  }
  out
}


# Pic de memoire d'un worker lasR, en multiple de la taille de sa dalle COPC.
# Mesure du 2026-10-10 sur Couchey (pipeline MNT + MNH a 1 m) : 7,3 Go pour
# une dalle de 342 Mo, 15,1 Go pour deux dalles a deux workers, 7,9 Go pour
# deux dalles a un worker (pas d'accumulation d'une dalle a l'autre). Les 3 Go par
# worker supposes jusqu'ici en faisaient passer deux sous le plafond de 12 Go,
# qui mouraient ensuite en OOM (brief du 2026-10-09).
.LASR_OCTETS_PAR_OCTET_COPC <- 22
.LASR_WORKER_MIN_OCTETS <- 3e9
# Part du budget laissee aux workers : le reste couvre R et les rasters.
.LASR_PART_BUDGET <- 0.85

#' Memory headroom left by the cgroups of this process
#'
#' @description
#' Walks the cgroup v2 hierarchy of the current process up to the root and
#' returns the smallest `memory.max - memory.current` found. Under
#' `nemeton::run_memory_capped()` the computation runs in a systemd scope whose
#' `memory.max` is the ceiling the core applies: this is what the job may
#' still use, which `MemAvailable` does not reflect.
#'
#' @param racine Root of the cgroup filesystem (tests).
#' @param cgroup_file The process cgroup file (tests).
#' @return Bytes, or `NA_real_` when no ceiling is set or readable.
#' @noRd
.cgroup_marge_octets <- function(racine = "/sys/fs/cgroup",
                                 cgroup_file = "/proc/self/cgroup") {
  if (!file.exists(cgroup_file)) return(NA_real_)
  ligne <- tryCatch(readLines(cgroup_file, warn = FALSE), error = function(e) NULL)
  ligne <- grep("^0::", ligne, value = TRUE)
  if (length(ligne) == 0L) return(NA_real_)
  chemin <- sub("^0::", "", ligne[1])
  parties <- strsplit(chemin, "/", fixed = TRUE)[[1]]
  parties <- parties[nzchar(parties)]
  lire <- function(f) {
    if (!file.exists(f)) return(NA_real_)
    v <- tryCatch(readLines(f, n = 1L, warn = FALSE), error = function(e) NA)
    suppressWarnings(as.numeric(v[1]))
  }
  marge <- NA_real_
  for (k in rev(seq_along(parties))) {
    d <- file.path(racine, paste(parties[seq_len(k)], collapse = "/"))
    mx <- lire(file.path(d, "memory.max"))
    cur <- lire(file.path(d, "memory.current"))
    if (is.finite(mx) && is.finite(cur)) {
      marge <- min(marge, max(0, mx - cur), na.rm = TRUE)
    }
  }
  marge
}

#' Memory budget for a lasR run
#'
#' @description
#' The smallest of: the host's `MemAvailable`, the headroom of the cgroups
#' the job runs in ([.cgroup_marge_octets()]), and the core's memory ceiling
#' (`NEMETON_MEMORY_MAX`, `options(nemeton.memory_max=)`, else a fraction of
#' `MemTotal`), which bounds the run even outside a capped scope.
#'
#' @return Bytes, or `NA_real_` when nothing is known.
#' @noRd
.lasr_budget_octets <- function() {
  plafond <- tryCatch(
    utils::getFromNamespace(".memory_ceiling_bytes", "nemeton")(),
    error = function(e) NA_real_)
  b <- suppressWarnings(min(c(.available_memory_bytes(), .cgroup_marge_octets(),
                              plafond), na.rm = TRUE))
  if (is.finite(b)) b else NA_real_
}

#' Number of lasR workers sized on the job's memory budget
#'
#' @description
#' Each worker processes one COPC tile at a time and peaks at about
#' `.LASR_OCTETS_PAR_OCTET_COPC` times the tile size (at least 3 GB). The
#' count is the number of such workers that fit in `.LASR_PART_BUDGET` of the
#' budget ([.lasr_budget_octets()]), capped at 4 and at `cores - 1`, and never
#' below 1. Override with `options(nemetonshiny.lasr_ncores = n)` or
#' `NEMETON_LASR_NCORES`.
#'
#' @param tailles_dalles Numeric. Sizes of the COPC tiles, in bytes. Empty:
#'   the 3 GB minimum per worker.
#' @param budget Bytes available to the run.
#' @return Integer >= 1.
#' @noRd
.lasr_ncores <- function(tailles_dalles = numeric(0),
                         budget = .lasr_budget_octets()) {
  force_n <- getOption("nemetonshiny.lasr_ncores",
                       Sys.getenv("NEMETON_LASR_NCORES", ""))
  force_n <- suppressWarnings(as.integer(force_n))
  if (length(force_n) == 1L && !is.na(force_n) && force_n >= 1L) return(force_n)
  coeurs <- max(1L, parallel::detectCores(logical = FALSE) - 1L, na.rm = TRUE)
  n <- min(coeurs, 4L)
  if (is.finite(budget)) {
    n <- min(n, floor(budget * .LASR_PART_BUDGET / .lasr_octets_par_worker(tailles_dalles)))
  }
  max(1L, as.integer(n))
}

#' Expected peak memory of one lasR worker
#' @param tailles_dalles Numeric. Sizes of the COPC tiles, in bytes.
#' @return Bytes.
#' @noRd
.lasr_octets_par_worker <- function(tailles_dalles = numeric(0)) {
  t <- suppressWarnings(max(c(0, tailles_dalles), na.rm = TRUE))
  max(.LASR_WORKER_MIN_OCTETS, .LASR_OCTETS_PAR_OCTET_COPC * t)
}


#' Fetch CHM from IGN LiDAR HD MNH tiles via happign
#'
#' Wraps \code{download_ign_lidar_hd(bbox, cache_dir, product = "mnh")}
#' into the same return shape as \code{download_chm_opencanopy()} so
#' the call site in \code{download_layers_for_parcels()} can swap
#' sources without further branching. LiDAR HD MNH is a direct
#' airborne measurement (IGN, national flights 2021-2026) - when
#' tiles are available for the AOI, it is preferred over the
#' Open-Canopy ML prediction (which is a synthesised CHM from ortho
#' imagery, less accurate).
#'
#' Returns \code{NULL} gracefully when the AOI is not yet covered
#' by LiDAR HD flights (caller then falls back to Open-Canopy).
#'
#' @param parcels sf of project parcels (in any CRS).
#' @param cache_dir Character. Project cache directory.
#' @param progress_callback Optional function for per-tile progress
#'   reporting. Same contract as the opencanopy path: receives a
#'   list with \code{current}, \code{completed}, \code{total}.
#'
#' @return list(chm = SpatRaster, pct_masked = numeric or NULL,
#'   steps_applied = character) or NULL if no tiles were fetched.
#'
#' @noRd
download_chm_lidar_hd <- function(parcels, cache_dir,
                                  progress_callback = NULL) {
  if (!requireNamespace("happign", quietly = TRUE)) {
    stop("Package 'happign' is not installed")
  }

  # bbox in WGS84 (same convention as download_ign_lidar_hd).
  parcels_ll <- sf::st_transform(parcels, 4326)
  bbox <- sf::st_bbox(sf::st_buffer(
    sf::st_transform(parcels, 2154), 50
  ))
  bbox <- sf::st_bbox(sf::st_transform(
    sf::st_as_sfc(bbox), 4326
  ))

  if (!is.null(progress_callback)) {
    progress_callback(list(current = "chm_phase:lidar_hd_download",
                           completed = 0, total = 1))
  }

  cli::cli_alert_info("Fetching IGN LiDAR HD MNH tiles (direct measurement)...")
  mnh <- tryCatch(
    download_ign_lidar_hd(bbox, cache_dir, product = "mnh",
                         progress_callback = progress_callback),
    error = function(e) {
      cli::cli_alert_warning("LiDAR HD MNH fetch failed: {e$message}")
      NULL
    }
  )
  if (is.null(mnh)) return(NULL)

  # sanitize_chm() applies the same 5-step cleaning as the
  # opencanopy path (forest mask, buildings, water, slope, NDVI
  # threshold, max height). Degrade gracefully when the helper
  # layers are not available (e.g. happign didn't return buildings).
  if ("sanitize_chm" %in% getNamespaceExports("nemeton")) {
    cleaned <- tryCatch(
      nemeton::sanitize_chm(mnh),
      error = function(e) list(chm_clean = mnh, pct_masked = NA_real_,
                               steps_applied = character(0))
    )
    return(list(
      chm = cleaned$chm_clean,
      pct_masked = cleaned$pct_masked,
      steps_applied = cleaned$steps_applied
    ))
  }

  list(chm = mnh, pct_masked = NA_real_, steps_applied = character(0))
}


# Resolve the Python interpreter of the Open-Canopy conda env. Open-Canopy
# runs through reticulate, which binds ONE Python per R session; pinning
# its env and running it in an isolated subprocess (see below) lets it
# coexist with the FORDEAD reticulate workload (a different env) in the
# same app session. Order: explicit option / env var, reticulate's conda
# resolver, then the usual conda/mamba install roots.

# Forward one line of subprocess output. Open-Canopy's structured progress
# events are emitted by the child as tagged JSON lines (`__CHM_EV__{...}`);
# parse them back and replay them through the app `progress_callback` so the
# Carte / bottom-right messages keep working across the process boundary.
# Everything else is mirrored to the console.
.chm_forward_line <- function(line, progress_callback) {
  if (!is.character(line) || !nzchar(line)) return(invisible())
  if (startsWith(line, "__CHM_EV__")) {
    if (is.function(progress_callback)) {
      ev <- tryCatch(jsonlite::fromJSON(sub("^__CHM_EV__", "", line)),
                     error = function(e) NULL)
      if (!is.null(ev)) tryCatch(progress_callback(ev), error = function(e) NULL)
    }
  } else {
    cli::cli_verbatim(line)
  }
  invisible()
}

# Run opencanopy::pipeline_aoi_to_chm() in an isolated R subprocess with
# RETICULATE_PYTHON pinned to the Open-Canopy env, writing the CHM to
# `chm_path`. The subprocess gets a fresh, unbound reticulate, so it always
# binds to open_canopy regardless of what the parent session already bound
# (uv ephemeral env, FORDEAD virtualenv, Theia, ...). R_ENVIRON_USER="" so a
# RETICULATE_PYTHON in ~/.Renviron cannot override the pin. The child streams
# opencanopy's progress events as tagged JSON lines, which the parent replays
# through `progress_callback` (the app bottom-right messages). Falls back to
# in-process when callr or the env Python is unavailable.
.run_opencanopy_chm <- function(aoi_path, oc_dir, chm_path, progress_callback,
                                annule = NULL) {
  # Le corps de l'enfant DOIT etre auto-suffisant : il traverse une frontiere
  # de processus et ne capture rien d'ici. Les evenements de progression
  # repartent en lignes JSON taguees, que `.chm_forward_line()` rejoue cote
  # parent dans `progress_callback`.
  enfant <- function(aoi_path, output_dir, chm_path) {
    # `opencanopy` est un moteur FACULTATIF, hors CRAN et non declare dans
    # DESCRIPTION (le declarer imposait son installation en CI) : resolu a
    # l'execution, apres le `requireNamespace()` de l'appelant.
    # (litteral, pas la constante : ce corps tourne dans un processus enfant
    # qui ne voit pas l'espace de noms de nemetonshiny)
    pipeline <- getExportedValue("opencanopy", "pipeline_aoi_to_chm")
    pa <- list(aoi_path = aoi_path, output_dir = output_dir)
    if ("progress_callback" %in% names(formals(pipeline))) {
      pa$progress_callback <- function(ev) {
        cat("__CHM_EV__",
            jsonlite::toJSON(ev, auto_unbox = TRUE, null = "null"),
            "\n", sep = "")
      }
    }
    pipe <- do.call(pipeline, pa)
    terra::writeRaster(pipe$chm_1_5m, chm_path, overwrite = TRUE)
    invisible(TRUE)
  }

  res <- tryCatch(
    run_with_python(
      "opencanopy", enfant,
      args    = list(aoi_path = aoi_path, output_dir = oc_dir, chm_path = chm_path),
      on_line = function(ln) .chm_forward_line(ln, progress_callback),
      annule  = annule
    ),
    error = function(e) e
  )
  if (!inherits(res, "error")) return(invisible(TRUE))

  # Repli EN PROCESSUS, et il est risque : il lie cette session a
  # l'interpreteur que `reticulate` trouvera, DEFINITIVEMENT. On ne l'emprunte
  # que si l'isolation n'a pas pu avoir lieu du tout (env introuvable, callr
  # absent) - pas si le pipeline lui-meme a echoue, auquel cas le rejouer ici
  # echouerait pareil en abimant la session au passage.
  if (inherits(res, "nemeton_arret_utilisateur") ||
      !grepl("not found|is required", conditionMessage(res))) stop(res)

  cli::cli_alert_warning(
    "Isolation impossible ({conditionMessage(res)}) ; execution EN PROCESSUS. \\
     Cette session sera liee a l'interpreteur que reticulate choisira.")
  pipeline <- getExportedValue(.OPENCANOPY_PKG, "pipeline_aoi_to_chm")
  pipe_args <- list(aoi_path = aoi_path, output_dir = oc_dir)
  if ("progress_callback" %in% names(formals(pipeline))) {
    pipe_args$progress_callback <- progress_callback
  }
  pipe <- do.call(pipeline, pipe_args)
  terra::writeRaster(pipe$chm_1_5m, chm_path, overwrite = TRUE)
  invisible(TRUE)
}


# Moteur CHM facultatif, hors CRAN : volontairement NON declare dans
# DESCRIPTION (le declarer imposait son installation en CI). Son nom passe par
# cette constante pour que R CMD check ne le prenne pas pour une dependance
# oubliee ; il n'est appele qu'apres `requireNamespace()`.
.OPENCANOPY_PKG <- "opencanopy"


download_chm_opencanopy <- function(parcels, cache_dir, rasters, vectors,
                                    progress_callback = NULL, annule = NULL) {
  if (!requireNamespace(.OPENCANOPY_PKG, quietly = TRUE)) {
    stop("Package 'opencanopy' is not installed")
  }
  oc_dir <- file.path(cache_dir, "opencanopy")
  if (!dir.exists(oc_dir)) dir.create(oc_dir, recursive = TRUE, showWarnings = FALSE)

  chm_path <- file.path(oc_dir, "chm_1_5m.tif")

  # `chm_1_5m.tif` est un TEMOIN, ecrit par l'app apres que le pipeline a
  # RENDU (`.run_opencanopy_chm`, dernier statement). Le pipeline, lui, ecrit
  # ses propres livrables au fil de l'eau : `chm_predicted_1_5m.tif`,
  # `chm_predicted_0_2m.tif`, les quatre indices, les deux orthos.
  #
  # Consequence si l'on ne teste QUE le temoin : un pipeline interrompu -
  # OOM, annulation, coupure - laisse 11 Go de produits valides que le prochain
  # essai ignore, et tout recommence depuis le telechargement des orthos.
  # Constate sur Couchey le 2026-08-22 : tue a sa derniere etape apres 3 h 20
  # de CPU, cache complet sur le disque, et pourtant relance integrale.
  #
  # On adopte donc le livrable du pipeline quand il est la. Le temoin est
  # ecrit dans la foulee, pour que le chemin nominal reste inchange ensuite.
  # Un CHM predit pour une autre emprise (parcelles ajoutees) est mis de cote :
  # il etait reutilise sur sa seule existence (brief 2026-10-07, point 5).
  bbox_aoi <- as.numeric(sf::st_bbox(sf::st_transform(parcels, 4326)))
  for (f in file.path(oc_dir, c("chm_1_5m.tif", "chm_predicted_1_5m.tif"))) {
    if (file.exists(f) && !.raster_covers_bbox(f, bbox_aoi)) {
      cli::cli_alert_info(
        "CHM Open-Canopy {.file {basename(f)}} : l'emprise a chang\u00e9, pr\u00e9diction relanc\u00e9e.")
      file.rename(f, paste0(f, ".perime"))
    }
  }

  if (!file.exists(chm_path)) {
    predit <- file.path(oc_dir, "chm_predicted_1_5m.tif")
    if (file.exists(predit)) {
      cli::cli_alert_info(
        "CHM Open-Canopy repris du cache ({.file {basename(predit)}}) : \
         le pipeline n'est pas relance.")
      ok <- tryCatch(file.copy(predit, chm_path, overwrite = TRUE),
                     error = function(e) FALSE)
      if (!isTRUE(ok)) chm_path <- predit
    }
  }

  if (!file.exists(chm_path)) {
    aoi_path <- file.path(oc_dir, "aoi.gpkg")
    parcels_l93 <- sf::st_transform(parcels, 2154)
    aoi_bbox <- sf::st_as_sfc(sf::st_bbox(sf::st_buffer(parcels_l93, 50)))
    sf::st_write(
      sf::st_sf(id = 1L, geometry = aoi_bbox),
      aoi_path, delete_dsn = TRUE, quiet = TRUE
    )
    # Isolated subprocess (pinned RETICULATE_PYTHON) so Open-Canopy and
    # FORDEAD reticulate envs can coexist in the same app session.
    .run_opencanopy_chm(aoi_path, oc_dir, chm_path, progress_callback,
                        annule = annule)
  }

  chm <- terra::rast(chm_path)
  cli::cli_alert_info("Sanitizing CHM with available mask layers...")

  # download_{raster,vector}_source() return bare SpatRaster / sf
  # objects, not list(object = ...) wrappers. Using $object on a
  # SpatRaster dispatches to [[ and throws "[subset] invalid
  # name(s)" when no layer of that name exists - which aborted the
  # whole CHM pipeline and forced P2 back into legacy mode.
  forest_mask <- vectors$bdforet
  water       <- vectors$water_surfaces
  buildings   <- .masque_ou_null(vectors$buildings)
  water       <- .masque_ou_null(water)
  ndvi        <- rasters$ndvi

  cleaned <- nemeton::sanitize_chm(
    chm,
    forest_mask = forest_mask,
    buildings   = buildings,
    water       = water,
    ndvi        = ndvi
  )
  cli::cli_alert_success(
    "CHM ready: {round(cleaned$pct_masked * 100, 1)}% masked, \\
    steps: {paste(cleaned$steps_applied, collapse = ', ')}"
  )

  list(
    chm           = cleaned$chm_clean,
    pct_masked    = cleaned$pct_masked,
    steps_applied = cleaned$steps_applied
  )
}


#' Download raster source
#'
#' @noRd
download_raster_source <- function(source_name,
                                   source_config,
                                   bbox,
                                   cache_dir,
                                   progress_callback = NULL) {

  cache_file <- file.path(cache_dir, paste0(source_name, ".tif"))

  # Un NDVI SYNTHETIQUE (tirage aleatoire, ecrit jusqu'en v0.152.4 quand le
  # WMS IGN echouait) ne doit pas etre relu comme une mesure : on le jette
  # pour retenter le vrai telechargement.
  if (identical(source_name, "ndvi") && file.exists(cache_file) &&
      .is_synthetic_ndvi(cache_file)) {
    cli::cli_alert_warning("Cached NDVI is the old synthetic placeholder - discarding it.")
    unlink(cache_file)
  }

  # Le LiDAR HD gere lui-meme son cache (tuiles + mosaique, controle
  # d'emprise) : rien a faire ici.
  lidar <- identical(source_config$source, "ign_lidar_hd")

  # Cache reutilise SEULEMENT s'il couvre l'emprise demandee : apres un ajout
  # de parcelles hors de l'ancienne emprise, l'ancien fichier rendait des
  # indicateurs NA ou faux (audit 1.0).
  if (!lidar && .layer_cache_reusable(cache_file, bbox, "raster")) {
    return(suppressWarnings(terra::rast(cache_file)))
  }
  ancien <- if (!lidar) .layer_cache_set_aside(cache_file) else NULL

  # Download based on source type
  raster_data <- switch(
    source_config$source,
    "ign_irc" = download_ign_irc_ndvi(bbox, cache_file),
    "ign_bd_alti" = download_ign_dem(bbox, cache_file),
    "oso" = download_oso(bbox, cache_file, progress_callback = progress_callback),
    "ign_lidar_hd" = download_ign_lidar_hd(
      bbox = bbox,
      cache_dir = dirname(cache_file),
      product = source_config$product %||% "mnh",
      progress_callback = progress_callback
    ),
    {
      cli::cli_warn("Unknown raster source: {source_config$source}")
      NULL
    }
  )

  if (!lidar) {
    raster_data <- .layer_cache_settle(cache_file, ancien, bbox, raster_data,
                                       read = function(f) suppressWarnings(terra::rast(f)))
  }
  raster_data
}


#' Is a cached NDVI the old synthetic placeholder?
#'
#' @description
#' Until v0.152.4 a failed IGN WMS request wrote a random raster
#' (`runif(0.5, 0.85)`, 0.001 degree, EPSG:4326) to `cache/layers/ndvi.tif`,
#' then reused it as a measurement. That signature - exactly 0.001 degree in
#' geographic coordinates, every value between 0.5 and 0.85 - is never produced
#' by the IRC orthophoto, sampled far finer.
#'
#' @param path Path to the cached raster.
#' @return Logical scalar. `FALSE` when the file cannot be read.
#' @noRd
.is_synthetic_ndvi <- function(path) {
  tryCatch({
    r <- terra::rast(path)
    if (!terra::is.lonlat(r)) return(FALSE)
    if (!isTRUE(all(abs(terra::res(r) - 0.001) < 1e-9))) return(FALSE)
    mm <- terra::minmax(r, compute = TRUE)
    # Ecrit en float32 : 0,85 relu vaut 0,8500000238 - tolerance de 1e-6.
    isTRUE(mm[1, 1] >= 0.5 - 1e-6 && mm[2, 1] <= 0.85 + 1e-6)
  }, error = function(e) FALSE)
}


#' Distance (m) over which W1 rewards the proximity of a watercourse
#' (`proximity_m` of `nemeton::indicateur_w1_reseau()`).
#' @noRd
.W1_PROXIMITE_M <- 500

#' Download vector source
#'
#' @noRd
download_vector_source <- function(source_name,
                                   source_config,
                                   bbox,
                                   cache_dir) {

  cache_file <- file.path(cache_dir, paste0(source_name, ".gpkg"))

  # W1 donne un bonus aux UGF a moins de proximity_m (500 m) d'un cours d'eau :
  # un troncon a 100-500 m doit etre telecharge. L'emprise elargie est aussi
  # celle du cache (.bbox.json) : un ancien cache plus etroit n'est pas resservi.
  # Meme emprise pour les sources (water_points), sinon une source juste hors
  # de la parcelle serait perdue.
  if (source_name %in% c("water_network", "water_points")) {
    bbox <- .bbox_elargie(bbox, .W1_PROXIMITE_M)
  }

  lire <- function(f) {
    cached <- sf::st_read(f, quiet = TRUE)
    # Drop Z/M coordinates (BD TOPO 3D data causes s2 warnings)
    sf::st_zm(cached, drop = TRUE, what = "ZM")
  }

  # Cache reutilise seulement s'il couvre l'emprise demandee (cf. raster).
  if (.layer_cache_reusable(cache_file, bbox, "vector")) {
    return(lire(cache_file))
  }
  ancien <- .layer_cache_set_aside(cache_file)

  # Download based on source type
  vector_data <- switch(
    source_config$source,
    "inpn_wfs" = download_inpn_wfs(source_name, bbox, cache_file),
    "ign_bd_topo" = download_ign_bdtopo(source_name, bbox, cache_file),
    "ign_bdforet" = download_ign_bdforet(bbox, cache_file),
    "insee_filosofi" = download_insee_population(bbox, cache_file),
    {
      cli::cli_warn("Unknown vector source: {source_config$source}")
      NULL
    }
  )

  .layer_cache_settle(cache_file, ancien, bbox, vector_data, read = lire)
}


#' Layer cache keyed on the requested extent
#'
#' Each downloaded layer gets a sidecar `<file>.bbox.json` with the WGS84
#' extent it was requested for. A cached layer is reused only when that
#' extent covers the current one. Legacy caches (no sidecar): a raster is
#' checked against its real extent (and adopted with a sidecar when it
#' covers), a vector cannot be checked and is downloaded again.
#'
#' @param cache_file Layer file.
#' @param bbox Numeric WGS84 extent `c(xmin, ymin, xmax, ymax)`.
#' @param kind `"raster"` or `"vector"`.
#' @return Logical scalar.
#' @noRd
.layer_cache_reusable <- function(cache_file, bbox, kind = c("raster", "vector")) {
  kind <- match.arg(kind)
  if (!file.exists(cache_file)) return(FALSE)
  bbox <- as.numeric(bbox)
  side <- paste0(cache_file, ".bbox.json")
  if (file.exists(side)) {
    prev <- tryCatch(as.numeric(unlist(jsonlite::read_json(side)$bbox)),
                     error = function(e) NULL)
    if (length(prev) == 4L && all(is.finite(prev))) {
      return(.bbox_covers(prev, bbox))
    }
  }
  if (identical(kind, "raster") && .raster_covers_bbox(cache_file, bbox)) {
    .layer_cache_write_bbox(cache_file, bbox)
    return(TRUE)
  }
  FALSE
}

#' Does extent `a` cover extent `b` (WGS84, tolerance 1e-6 degree)?
#' @noRd
.bbox_covers <- function(a, b, tol = 1e-6) {
  a[1] <= b[1] + tol && a[2] <= b[2] + tol &&
    a[3] >= b[3] - tol && a[4] >= b[4] - tol
}

#' Does a raster's extent cover a WGS84 bbox (one-cell tolerance)?
#' @noRd
.raster_covers_bbox <- function(path, bbox) {
  isTRUE(tryCatch({
    r <- terra::rast(path)
    req <- sf::st_as_sfc(sf::st_bbox(
      c(xmin = bbox[1], ymin = bbox[2], xmax = bbox[3], ymax = bbox[4]),
      crs = sf::st_crs(4326)))
    r_crs <- terra::crs(r)
    if (!is.na(r_crs) && nzchar(r_crs)) req <- sf::st_transform(req, sf::st_crs(r_crs))
    q <- sf::st_bbox(req)
    tol <- max(terra::res(r))
    terra::xmin(r) <= q[["xmin"]] + tol && terra::xmax(r) >= q[["xmax"]] - tol &&
      terra::ymin(r) <= q[["ymin"]] + tol && terra::ymax(r) >= q[["ymax"]] - tol
  }, error = function(e) FALSE))
}

#' @noRd
.layer_cache_write_bbox <- function(cache_file, bbox) {
  tryCatch(.write_json_atomic(list(bbox = as.numeric(bbox), crs = 4326L),
                              paste0(cache_file, ".bbox.json"), auto_unbox = TRUE,
                              digits = NA),
           error = function(e) NULL)
  invisible(cache_file)
}

#' Cache key of a geometry (units or AOI)
#'
#' Hash of the WKB of the geometry in WGS84, so the same units give the same
#' key whatever their working CRS. A `NULL` geometry (no extent) has its own
#' key, `"sans_emprise"`.
#' @noRd
.cache_cle_geometrie <- function(x) {
  if (is.null(x)) return("sans_emprise")
  g <- sf::st_transform(sf::st_geometry(x), 4326)
  rlang::hash(lapply(sf::st_as_binary(g), function(b) as.raw(b)))
}

#' Does a cached product carry this key? (`<path>.cle` sidecar)
#'
#' A product without a sidecar predates the key: it is not trusted.
#' @noRd
.cache_cle_valide <- function(path, cle) {
  side <- paste0(path, ".cle")
  if (!file.exists(side)) return(FALSE)
  identical(tryCatch(readLines(side, n = 1L, warn = FALSE),
                     error = function(e) ""), as.character(cle))
}

#' @noRd
.cache_cle_ecrire <- function(path, cle) {
  tryCatch(writeLines(as.character(cle), paste0(path, ".cle")),
           error = function(e) NULL)
  invisible(path)
}

#' Move a non-reusable cached layer aside before downloading again
#'
#' The downloaders skip work when their target file exists: the stale file is
#' renamed so they really fetch, and kept so it can be restored if the
#' download fails.
#' @return The set-aside path, or `NULL`.
#' @noRd
.layer_cache_set_aside <- function(cache_file) {
  if (!file.exists(cache_file)) return(NULL)
  dest <- paste0(cache_file, ".perime")
  unlink(dest)
  if (isTRUE(file.rename(cache_file, dest))) {
    cli::cli_alert_info(
      "Couche {.file {basename(cache_file)}} : l'emprise a chang\u00e9, nouveau t\u00e9l\u00e9chargement.")
    unlink(paste0(cache_file, ".bbox.json"))
    return(dest)
  }
  NULL
}

#' Settle a layer after a download attempt
#'
#' Success: record the extent and drop the set-aside copy. Failure with a
#' set-aside copy: restore it (stale extent, warned) rather than lose the
#' layer.
#' @noRd
.layer_cache_settle <- function(cache_file, ancien, bbox, data, read) {
  if (!is.null(data)) {
    if (file.exists(cache_file)) .layer_cache_write_bbox(cache_file, bbox)
    if (!is.null(ancien)) unlink(ancien)
    return(data)
  }
  if (!is.null(ancien) && file.exists(ancien) && !file.exists(cache_file)) {
    file.rename(ancien, cache_file)
    cli::cli_warn(c(
      "Couche {.file {basename(cache_file)}} : nouveau t\u00e9l\u00e9chargement en \u00e9chec.",
      i = "L'ancienne couche est conserv\u00e9e, mais ne couvre peut-\u00eatre pas toute l'emprise."))
    return(tryCatch(read(cache_file), error = function(e) NULL))
  }
  data
}


#' Download functions for external data sources
#'
#' @description
#' Functions to download raster and vector data from various French
#' geographic data providers (IGN, INPN, Copernicus).
#'
#' @name download_functions
#' @keywords internal
NULL


#' Empty BD TOPO layer (Lambert-93)
#'
#' What a successful WFS answer with 0 object stands for: a measurement
#' ("nothing in the extent"), distinct from a failed download (`NULL`).
#' @noRd
.couche_bdtopo_vide <- function() {
  sf::st_sf(geometry = sf::st_sfc(crs = 2154))
}


#' Widen a WGS84 extent by a distance in metres
#'
#' The buffer is applied in Lambert-93 (metres), never as a numeric offset on
#' degrees.
#' @param bbox Numeric `c(xmin, ymin, xmax, ymax)` in WGS84.
#' @param metres Distance in metres.
#' @return Numeric `c(xmin, ymin, xmax, ymax)` in WGS84.
#' @noRd
.bbox_elargie <- function(bbox, metres) {
  bbox <- as.numeric(bbox)
  zone <- sf::st_as_sfc(sf::st_bbox(
    c(xmin = bbox[1], ymin = bbox[2], xmax = bbox[3], ymax = bbox[4]),
    crs = sf::st_crs(4326)))
  zone <- sf::st_buffer(sf::st_transform(zone, 2154), metres,
                        endCapStyle = "SQUARE", joinStyle = "MITRE")
  as.numeric(sf::st_bbox(sf::st_transform(zone, 4326)))
}


#' Vector layer usable as a CHM mask, or NULL when it has no feature
#'
#' An empty layer (BD TOPO: nothing in the extent) masks nothing; the mask
#' step is skipped rather than handed an empty geometry.
#' @noRd
.masque_ou_null <- function(x) {
  if (inherits(x, "sf") && nrow(x) == 0L) return(NULL)
  x
}


#' Download INPN WFS data (protected areas)
#'
#' @description
#' Downloads vector data from INPN WFS service for protected areas in
#' metropolitan France.
#'
#' @param layer_name Character. Name of the layer to download.
#'   Supported: "protected_areas"
#' @param bbox Numeric vector or sf bbox. Bounding box (xmin, ymin, xmax, ymax) in WGS84.
#' @param cache_file Character. Path to save the downloaded data.
#'
#' @return sf object with the downloaded data, or NULL if download fails.
#'
#' @noRd
download_inpn_wfs <- function(layer_name, bbox, cache_file) {
  # Use happign to download protection zones from INPN/patrinat WFS
  # with a 2km buffer around the area (like tutorial 04 section 2)

  if (!requireNamespace("happign", quietly = TRUE)) {
    cli::cli_warn("Package {.pkg happign} required for INPN WFS download")
    return(NULL)
  }

  cli::cli_alert_info("Downloading INPN data for {layer_name} via happign...")

  # Create sf shape from bbox with 2km buffer in projected CRS
  if (inherits(bbox, "bbox")) {
    bbox <- as.numeric(bbox)
  }
  bbox_poly <- sf::st_as_sfc(sf::st_bbox(c(
    xmin = bbox[1], ymin = bbox[2], xmax = bbox[3], ymax = bbox[4]
  ), crs = sf::st_crs(4326)))
  # Project to Lambert-93 for metric buffer, add 2km, back to WGS84
  shape <- sf::st_transform(bbox_poly, 2154)
  shape <- sf::st_buffer(shape, 2000)
  shape <- sf::st_transform(shape, 4326)

  # Get patrinat layers from happign WFS catalog
  wfs_layers <- tryCatch(
    happign::get_layers_metadata("wfs"),
    error = function(e) {
      cli::cli_warn("Failed to get WFS layer metadata: {e$message}")
      return(NULL)
    }
  )
  if (is.null(wfs_layers)) return(NULL)

  # Filter layers based on requested layer_name
  if (layer_name == "protected_areas") {
    target_layers <- wfs_layers$Name[grepl("patrinat", wfs_layers$Name,
                                           ignore.case = TRUE)]
  } else {
    # (La couche " wetlands " est retiree en 1.0.0 : son motif ramenait surtout
    # des ZNIEFF, pas des zones humides, et le coeur ne la lisait pas. W2 vient
    # des surfaces en eau BD TOPO, du TWI et de l'occupation du sol.)
    cli::cli_warn("Unknown INPN layer: {layer_name}")
    return(NULL)
  }

  if (length(target_layers) == 0) {
    cli::cli_alert_warning("No patrinat layers found in WFS catalog")
    return(NULL)
  }

  cli::cli_alert_info("Found {length(target_layers)} patrinat layers to query")

  # Download each layer
  all_features <- list()

  for (layer in target_layers) {
    tryCatch({
      z <- happign::get_wfs(shape, layer)
      if (!is.null(z) && nrow(z) > 0) {
        z$type_protection <- layer
        all_features[[layer]] <- z
        cli::cli_alert_success("  {layer}: {nrow(z)} features")
      }
    }, error = function(e) {
      # Silently skip layers that fail (many patrinat layers may not
      # have data in the area or may return errors)
      NULL
    })
  }

  # Combine all features
  if (length(all_features) == 0) {
    cli::cli_alert_warning("No INPN features found for {layer_name} in this area")
    return(NULL)
  }

  # Standardize columns: zone_id, zone_name, zone_type, geometry
  result <- tryCatch({
    standardized <- lapply(all_features, function(x) {
      # Find name-like column
      name_candidates <- c("nom_site", "NOM", "nom", "SITENAME", "NAME",
                           "nomsit", "nom_s2", "nom_z2", "nom_z1")
      name_col <- intersect(names(x), name_candidates)
      zone_name <- if (length(name_col) > 0) {
        as.character(x[[name_col[1]]])
      } else {
        rep(NA_character_, nrow(x))
      }

      # Find id-like column
      id_candidates <- c("ID_MNHN", "id_mnhn", "SITECODE", "sitecode",
                          "id_sic", "id_zps", "gml_id", "id")
      id_col <- intersect(names(x), id_candidates)
      zone_id <- if (length(id_col) > 0) {
        as.character(x[[id_col[1]]])
      } else {
        rep(NA_character_, nrow(x))
      }

      sf::st_sf(
        zone_id = zone_id,
        zone_name = zone_name,
        zone_type = x$type_protection,
        geometry = sf::st_geometry(x)
      )
    })

    do.call(rbind, standardized)
  }, error = function(e) {
    cli::cli_warn("Failed to standardize features: {e$message}")
    # Fallback: just use the first non-empty result
    all_features[[1]]
  })

  # Save to cache
  if (!is.null(result) && nrow(result) > 0) {
    tryCatch({
      sf::st_write(result, cache_file, quiet = TRUE, delete_dsn = TRUE)
      cli::cli_alert_success("Saved {nrow(result)} INPN features to cache")
    }, error = function(e) {
      cli::cli_warn("Failed to cache INPN data: {e$message}")
    })
  }

  result
}


#' Download IGN BD TOPO data (roads, water network, buildings)
#'
#' @description
#' Downloads vector data from IGN Geoplateforme WFS service.
#'
#' @param layer_name Character. Name of the layer to download.
#'   Supported: "roads", "indicateur_w1_reseau", "buildings"
#' @param bbox Numeric vector or sf bbox. Bounding box in WGS84.
#' @param cache_file Character. Path to save the downloaded data.
#'
#' @return sf object with the downloaded data, or NULL if download fails.
#'
#' @noRd
download_ign_bdtopo <- function(layer_name, bbox, cache_file) {

  if (!requireNamespace("happign", quietly = TRUE)) {
    cli::cli_warn("Package {.pkg happign} required for IGN BD TOPO download")
    return(NULL)
  }

  # Map layer names to BD TOPO V3 typenames (source: inst/datasources/FR.json)
  # Charger la config depuis FR.json (les cles DATA_SOURCES = cles FR.json)
  layer_cfg <- get_data_source(layer_name, "FR")
  typename <- layer_cfg$typename

  # Fallback sur les noms en dur si la config n'est pas trouvee
  if (is.null(typename)) {
    layer_mapping <- list(
      water_network = "BDTOPO_V3:troncon_hydrographique",
      water_points = "BDTOPO_V3:detail_hydrographique",
      water_surfaces = "BDTOPO_V3:surface_hydrographique",
      roads = "BDTOPO_V3:troncon_de_route",
      buildings = "BDTOPO_V3:batiment"
    )
    typename <- layer_mapping[[layer_name]]
  }
  if (is.null(typename)) {
    cli::cli_warn("Unknown BD TOPO layer: {layer_name}")
    return(NULL)
  }

  cli::cli_alert_info("Downloading IGN BD TOPO {layer_name} via happign...")

  tryCatch({
    # Build sf shape from bbox for happign::get_wfs()
    if (inherits(bbox, "bbox")) {
      bbox <- as.numeric(bbox)
    }
    shape <- sf::st_as_sfc(sf::st_bbox(c(
      xmin = bbox[1], ymin = bbox[2], xmax = bbox[3], ymax = bbox[4]
    ), crs = sf::st_crs(4326)))

    result <- happign::get_wfs(x = shape, layer = typename)

    # NULL = la requete a echoue (happign) : pas de mesure, donc NULL.
    if (is.null(result)) {
      cli::cli_alert_warning("No IGN BD TOPO features found for {layer_name}")
      return(NULL)
    }

    # Reponse WFS vide mais reussie : il n'y a rien dans l'emprise, et c'est
    # une MESURE (W1 = 0, pas NA). On ecrit une couche vide en Lambert-93, avec
    # son cache, pour ne pas reinterroger le WFS a chaque calcul.
    if (nrow(result) == 0) {
      vide <- .couche_bdtopo_vide()
      sf::st_write(vide, cache_file, quiet = TRUE, delete_dsn = TRUE)
      cli::cli_alert_info("No IGN BD TOPO features in the extent for {layer_name} (empty layer cached)")
      return(vide)
    }

    # Drop Z/M coordinates (BD TOPO is 3D, s2 engine only supports 2D)
    result <- sf::st_zm(result, drop = TRUE, what = "ZM")

    # Project to Lambert-93
    result <- sf::st_transform(result, 2154)

    # Save to cache
    sf::st_write(result, cache_file, quiet = TRUE, delete_dsn = TRUE)
    cli::cli_alert_success("Downloaded {nrow(result)} BD TOPO features for {layer_name}")

    result

  }, error = function(e) {
    cli::cli_warn("Failed to download IGN BD TOPO {layer_name}: {e$message}")
    NULL
  })
}


#' Download the INSEE population grid that S3 needs
#'
#' @description
#' Thin wrapper over `nemeton::load_insee_population_source()`, which owns the
#' download (~52 Mo, Filosofi 2021 carroyage), the national cache in
#' `~/.cache/nemeton/insee/` and the clipping to the area. Nothing is decided
#' here - the app only turns a bbox into the `sf` the resolver expects.
#'
#' **Why the project cache still gets a copy.** The core caches the *national*
#' grid; what is written here is the clipped extract, alongside `roads.gpkg` and
#' `bdforet.gpkg`, so a recomputation of the project does not re-read 52 Mo to
#' cut out the same few hundred cells.
#'
#' Returns `NULL` when the source cannot be reached. S3 is then `NA` - which is
#' the answer, not a failure: since `nemeton 0.187.0` no population figure is
#' ever fabricated.
#'
#' @param bbox Area of interest, as a `bbox` or an `sf`/`sfc`.
#' @param cache_file Where to write the clipped grid.
#' @return An `sf` of population cells, or `NULL`.
#' @noRd
download_insee_population <- function(bbox, cache_file) {
  if (!exists("load_insee_population_source",
              envir = asNamespace("nemeton"), inherits = FALSE)) {
    cli::cli_warn(
      "nemeton::load_insee_population_source() absente : S3 restera NA.")
    return(NULL)
  }

  # `download_layers_for_parcels()` passe l'emprise en vecteur numerique WGS84
  # (xmin, ymin, xmax, ymax) : `st_as_sfc()` ne sait pas le lire, et l'ancien
  # `error = function(e) NULL` rendait NULL sans un mot (mission 290).
  aoi <- tryCatch({
    if (inherits(bbox, c("sf", "sfc"))) {
      bbox
    } else if (inherits(bbox, "bbox")) {
      sf::st_as_sfc(bbox)
    } else if (is.numeric(bbox) && length(bbox) == 4L && all(is.finite(bbox))) {
      sf::st_as_sfc(sf::st_bbox(
        c(xmin = bbox[[1]], ymin = bbox[[2]], xmax = bbox[[3]], ymax = bbox[[4]]),
        crs = sf::st_crs(4326)))
    } else {
      stop("emprise inexploitable", call. = FALSE)
    }
  }, error = function(e) {
    cli::cli_warn("Carroyage INSEE : {conditionMessage(e)} ; S3 restera NA.")
    NULL
  })
  if (is.null(aoi)) return(NULL)

  grille <- tryCatch(
    nemeton::load_insee_population_source(aoi),
    error = function(e) {
      cli::cli_warn("Carroyage INSEE : {conditionMessage(e)}")
      NULL
    })
  if (!inherits(grille, "sf") || nrow(grille) == 0L) {
    cli::cli_warn("Carroyage INSEE : aucune cellule rendue pour l'emprise ; S3 restera NA.")
    return(NULL)
  }

  tryCatch(
    sf::st_write(grille, cache_file, quiet = TRUE, delete_dsn = TRUE),
    error = function(e) cli::cli_warn(
      "Carroyage INSEE non mis en cache : {conditionMessage(e)}"))

  grille
}


#' Download BD Foret V2 (formations vegetales) from IGN WFS
#'
#' Downloads vegetation formation polygons from IGN Geoplateforme WFS.
#' The layer \code{LANDCOVER.FORESTINVENTORY.V2:formation_vegetale} provides
#' species, type and structure information used by carbon, production and
#' biodiversity indicators.
#'
#' @param bbox Numeric vector. Bounding box (xmin, ymin, xmax, ymax) in WGS84.
#' @param cache_file Character. Path to save the downloaded GeoPackage.
#'
#' @return sf object with BD Foret features, or NULL if download fails.
#' @noRd
download_ign_bdforet <- function(bbox, cache_file) {
  # BD Foret V2 via WFS (source: inst/datasources/FR.json)
  bdforet_cfg <- get_layer_service("bdforet", "FR")
  base_url <- bdforet_cfg$url %||% "https://data.geopf.fr/wfs/ows"
  typename <- bdforet_cfg$typename %||% "LANDCOVER.FORESTINVENTORY.V2:formation_vegetale"

  if (inherits(bbox, "bbox")) {
    bbox <- as.numeric(bbox)
  }

  bbox_str <- paste(bbox[c(1, 2, 3, 4)], collapse = ",")

  cli::cli_alert_info("Downloading BD For\u00eat V2 (formations v\u00e9g\u00e9tales)...")

  tryCatch({
    wfs_url <- paste0(
      base_url,
      "?SERVICE=WFS",
      "&VERSION=2.0.0",
      "&REQUEST=GetFeature",
      "&TYPENAME=", typename,
      "&BBOX=", bbox_str, ",EPSG:4326",
      "&SRSNAME=EPSG:4326",
      "&OUTPUTFORMAT=application/json",
      "&COUNT=10000"
    )

    resp <- httr2::request(wfs_url) |>
      httr2::req_timeout(120) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_perform()

    if (httr2::resp_status(resp) != 200) {
      cli::cli_warn("IGN WFS returned status {httr2::resp_status(resp)} for BD For\u00eat")
      return(NULL)
    }

    geojson <- httr2::resp_body_string(resp)

    if (nchar(geojson) < 50) {
      cli::cli_alert_warning("No BD For\u00eat features found for this area")
      return(NULL)
    }

    result <- sf::st_read(geojson, quiet = TRUE)

    if (nrow(result) == 0) {
      cli::cli_alert_warning("No BD For\u00eat features found for this area")
      return(NULL)
    }

    sf::st_write(result, cache_file, quiet = TRUE, delete_dsn = TRUE)
    cli::cli_alert_success("Downloaded {nrow(result)} BD For\u00eat formations")

    result

  }, error = function(e) {
    cli::cli_warn("Failed to download BD For\u00eat V2: {e$message}")
    NULL
  })
}


#' Download OSO land cover raster
#'
#' @description
#' Downloads OSO (Occupation du Sol) land cover data from Theia/CESBIO via
#' Recherche Data Gouv. OSO provides 10m resolution land cover classification
#' for France with forest classes (17=Feuillus, 18=Coniferes, 19=Mixte).
#'
#' @param bbox Numeric vector or sf bbox. Bounding box in WGS84.
#' @param cache_file Character. Path to save the downloaded raster.
#' @param progress_callback Function. Optional callback for download progress.
#'
#' @return SpatRaster object, or NULL if download fails.
#'
#' @noRd
download_oso <- function(bbox, cache_file, progress_callback = NULL) {
  # Ensure bbox is numeric
  if (inherits(bbox, "bbox")) {
    bbox <- as.numeric(bbox)
  }

  cli::cli_alert_info("Downloading OSO land cover (Theia/CESBIO)...")

  # ---- Global cache: full oso.tif shared across all projects ----
  global_cache <- file.path(get_global_cache_dir(), "oso")
  if (!dir.exists(global_cache)) {
    dir.create(global_cache, recursive = TRUE)
  }
  oso_path <- file.path(global_cache, "oso.tif")

  tryCatch({
    # Download & extract OSO to global cache if not already there
    if (!file.exists(oso_path)) {
      download_oso_global(oso_path, global_cache, progress_callback)
    }

    if (!file.exists(oso_path)) {
      cli::cli_warn("OSO file not found: {oso_path}")
      return(NULL)
    }

    # ---- Project cache: crop to bbox and save per-project ----
    cli::cli_alert_info("Cropping OSO to study area...")
    oso_full <- terra::rast(oso_path)

    # Create bbox extent in OSO CRS
    bbox_sf <- sf::st_bbox(
      c(xmin = bbox[1], ymin = bbox[2], xmax = bbox[3], ymax = bbox[4]),
      crs = sf::st_crs(4326)
    ) |> sf::st_as_sfc()

    bbox_oso_crs <- sf::st_transform(bbox_sf, terra::crs(oso_full))
    bbox_ext <- terra::ext(terra::vect(bbox_oso_crs))

    # Crop to study area
    oso_crop <- terra::crop(oso_full, bbox_ext)

    # Reproject to WGS84
    oso_wgs84 <- terra::project(oso_crop, "EPSG:4326", method = "near")

    # Save cropped raster to project cache (atomique : pas de fichier tronque
    # reutilise si le worker est tue pendant l'ecriture)
    .write_raster_atomic(oso_wgs84, cache_file)

    cli::cli_alert_success("Cropped OSO land cover to project area")
    return(terra::rast(cache_file))

  }, error = function(e) {
    cli::cli_warn("Failed to process OSO: {e$message}")
    NULL
  })
}


#' Download full OSO raster to global shared cache
#'
#' @description
#' Downloads the full OSO raster (~6 GB) to the global shared cache directory.
#' This file is shared across all projects to avoid re-downloading.
#'
#' @param oso_path Character. Destination path for oso.tif.
#' @param global_cache Character. Global cache directory for temporary files.
#' @param progress_callback Function. Optional progress callback.
#'
#' @return Invisible NULL. Side-effect: creates oso_path if download succeeds.
#' @noRd
download_oso_global <- function(oso_path, global_cache, progress_callback = NULL) {
  cli::cli_alert_info("Downloading OSO from Recherche Data Gouv to global cache...")
  cli::cli_alert_info("  Global cache: {global_cache}")

  # URL from datasource config (source: inst/datasources/FR.json)
  oso_cfg <- get_data_source("oso", "FR")
  oso_url <- oso_cfg$url %||% "https://entrepot.recherche.data.gouv.fr/api/access/datafile/:persistentId?persistentId=doi:10.57745/8M1AN1"

  # Check for existing archive
  oso_tar_files <- list.files(global_cache, pattern = "^OSO_.*\\.tar\\.gz$", full.names = TRUE)
  if (length(oso_tar_files) > 0) {
    oso_tar <- oso_tar_files[1]
  } else {
    oso_tar <- file.path(global_cache, "OSO_RASTER.tar.gz")
  }

  oso_expected_size <- 5e9

  # Download if needed
  need_download <- TRUE
  if (file.exists(oso_tar)) {
    existing_size <- file.info(oso_tar)$size
    if (existing_size >= oso_expected_size) {
      cli::cli_alert_info("Using existing OSO archive ({round(existing_size/1e9, 1)} GB)")
      need_download <- FALSE
    }
  }

  if (need_download) {
    cli::cli_alert_info("Downloading OSO (~6 GB, this may take a while)...")

    # Increase timeout for large file download (1 hour)
    old_timeout <- getOption("timeout")
    options(timeout = 3600)
    on.exit(options(timeout = old_timeout), add = TRUE)

    # Use curl for download with progress tracking
    download_result <- tryCatch({
      h <- curl::new_handle()
      curl::handle_setopt(h,
        followlocation = TRUE,
        timeout = 3600,
        low_speed_limit = 1000,
        low_speed_time = 300
      )

      last_report_time <- Sys.time()
      con <- curl::curl(oso_url, handle = h, open = "rb")
      on.exit(try(close(con), silent = TRUE), add = TRUE)
      out <- file(oso_tar, open = "wb")
      on.exit(try(close(out), silent = TRUE), add = TRUE)

      total_size <- oso_expected_size
      downloaded <- 0
      chunk_size <- 1024 * 1024  # 1 MB chunks

      while (TRUE) {
        buf <- readBin(con, raw(), n = chunk_size)
        if (length(buf) == 0) break
        writeBin(buf, out)
        downloaded <- downloaded + length(buf)

        now <- Sys.time()
        if (!is.null(progress_callback) &&
            as.numeric(difftime(now, last_report_time, units = "secs")) >= 2) {
          last_report_time <- now
          pct <- min(round(downloaded / total_size * 100), 99)
          progress_callback(list(
            current = paste0("download_oso_progress:", pct),
            download_percent = pct,
            download_size = downloaded,
            download_total = total_size
          ))
        }
      }
      close(out)
      close(con)

      if (!is.null(progress_callback)) {
        progress_callback(list(
          current = "download_oso_progress:100",
          download_percent = 100,
          download_size = downloaded,
          download_total = total_size
        ))
      }

      cli::cli_alert_success("OSO downloaded: {round(downloaded/1e9, 1)} GB")
      TRUE
    }, error = function(e) {
      cli::cli_warn("Download failed: {e$message}")
      FALSE
    })

    if (!download_result || !file.exists(oso_tar)) {
      cli::cli_warn("OSO download failed. Please download manually from:")
      cli::cli_alert("https://entrepot.recherche.data.gouv.fr/dataset.xhtml?persistentId=doi:10.57745/UZ2NJ7")
      cli::cli_alert("Extract and place oso.tif in: {global_cache}")
      return(invisible(NULL))
    }

    downloaded_size <- file.info(oso_tar)$size
    if (downloaded_size < oso_expected_size) {
      cli::cli_warn("Downloaded file smaller than expected ({round(downloaded_size/1e9, 1)} GB < {round(oso_expected_size/1e9, 1)} GB)")
      cli::cli_alert_info("Download may be incomplete. Please download manually.")
      return(invisible(NULL))
    }
  }

  # Extract archive
  cli::cli_alert_info("Extracting OSO archive...")
  utils::untar(path.expand(oso_tar), exdir = path.expand(global_cache), extras = "--touch")

  # Find extracted TIF file
  tif_files <- list.files(global_cache, pattern = "^OCS_.*\\.tif$",
                          recursive = TRUE, full.names = TRUE)
  if (length(tif_files) > 0) {
    file.copy(tif_files[1], oso_path)
    cli::cli_alert_success("OSO extracted to global cache: {oso_path}")

    # Cleanup extracted directories and archive
    oso_dirs <- list.dirs(global_cache, full.names = TRUE, recursive = FALSE)
    oso_dirs <- oso_dirs[grepl("^OSO_", basename(oso_dirs))]
    if (length(oso_dirs) > 0) {
      unlink(oso_dirs, recursive = TRUE)
    }
    if (file.exists(oso_tar)) {
      file.remove(oso_tar)
    }
  } else {
    cli::cli_warn("Could not find OCS_*.tif in extracted archive")
  }

  invisible(NULL)
}


#' Download IGN BD ALTI DEM
#'
#' @description
#' Downloads Digital Elevation Model from IGN Geoplateforme.
#' Uses the altimetry service or WMS fallback.
#'
#' @param bbox Numeric vector or sf bbox. Bounding box in WGS84.
#' @param cache_file Character. Path to save the downloaded raster.
#'
#' @return SpatRaster object, or NULL if download fails.
#'
#' @noRd
download_ign_dem <- function(bbox, cache_file) {
  # IGN Geoplateforme WMS for elevation (source: inst/datasources/FR.json)
  dem_cfg <- get_layer_service("dem", "FR")
  base_url <- dem_cfg$url %||% "https://data.geopf.fr/wms-r/wms"

  # Ensure bbox is numeric
  if (inherits(bbox, "bbox")) {
    bbox <- as.numeric(bbox)
  }

  cli::cli_alert_info("Downloading IGN elevation data (MNT)...")

  tryCatch({
    # Calculate image dimensions (target ~25m resolution)
    # 1 degree ~ 111km, so 0.00025 degrees ~ 25m
    width <- ceiling((bbox[3] - bbox[1]) / 0.00025)
    height <- ceiling((bbox[4] - bbox[2]) / 0.00025)

    # Limit size
    max_size <- 4000
    if (width > max_size) {
      scale <- max_size / width
      width <- max_size
      height <- ceiling(height * scale)
    }
    if (height > max_size) {
      scale <- max_size / height
      height <- max_size
      width <- ceiling(width * scale)
    }

    # Build WMS GetMap URL for elevation data
    wms_url <- paste0(
      base_url,
      "?SERVICE=WMS",
      "&VERSION=1.3.0",
      "&REQUEST=GetMap",
      "&LAYERS=ELEVATION.ELEVATIONGRIDCOVERAGE",
      "&STYLES=",
      "&CRS=EPSG:4326",
      "&BBOX=", paste(bbox[c(2,1,4,3)], collapse = ","),  # WMS 1.3.0 uses lat,lon order
      "&WIDTH=", width,
      "&HEIGHT=", height,
      "&FORMAT=image/geotiff"
    )

    # Download to temp file
    temp_file <- tempfile(fileext = ".tif")

    resp <- httr2::request(wms_url) |>
      httr2::req_timeout(180) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_perform(path = temp_file)

    if (httr2::resp_status(resp) != 200) {
      cli::cli_warn("IGN WMS returned status {httr2::resp_status(resp)}")
      unlink(temp_file)
      return(NULL)
    }

    # Check if valid GeoTIFF
    if (file.exists(temp_file) && file.size(temp_file) > 1000) {
      # Re-write through terra to fix malformed GeoTIFF tags from WMS
      rast <- suppressWarnings(terra::rast(temp_file))
      # Le WMS IGN sert un datum ambigu (GEOGCRS["unknown"], describe$code NA)
      # alors que la requete demande CRS=EPSG:4326 et que les coordonnees SONT en
      # 4326 (couche soeur forest_cover.tif = 4326). On reassigne l'autorite
      # demandee si elle manque, sinon les indicateurs voient " CRS do not match ".
      if (is.na(terra::crs(rast, describe = TRUE)$code)) terra::crs(rast) <- "EPSG:4326"
      terra::writeRaster(rast, cache_file, overwrite = TRUE)
      unlink(temp_file)

      rast <- terra::rast(cache_file)
      cli::cli_alert_success("Downloaded IGN DEM ({width}x{height} pixels)")
      return(rast)
    } else {
      cli::cli_warn("Invalid or empty DEM response")
      unlink(temp_file)
      return(NULL)
    }

  }, error = function(e) {
    cli::cli_warn("Failed to download IGN DEM: {e$message}")
    NULL
  })
}


#' Download IGN IRC orthophoto and compute NDVI
#'
#' @description
#' Downloads Infrared Color (IRC) orthophoto from IGN Geoplateforme
#' and computes NDVI from the NIR and Red bands.
#'
#' IRC bands:
#' - Band 1: Near-Infrared (NIR)
#' - Band 2: Red
#' - Band 3: Green
#'
#' NDVI = (NIR - Red) / (NIR + Red) = (Band1 - Band2) / (Band1 + Band2)
#'
#' @param bbox Numeric vector or sf bbox. Bounding box in WGS84.
#' @param cache_file Character. Path to save the computed NDVI raster.
#'
#' @return SpatRaster object with NDVI values (-1 to 1), or NULL if download fails.
#'
#' @noRd
download_ign_irc_ndvi <- function(bbox, cache_file) {
  # IGN Geoplateforme WMS for IRC orthophotos (source: inst/datasources/FR.json)
  irc_cfg <- get_layer_service("ortho_irc", "FR")
  base_url <- irc_cfg$url %||% "https://data.geopf.fr/wms-r/wms"

  # Ensure bbox is numeric
  if (inherits(bbox, "bbox")) {
    bbox <- as.numeric(bbox)
  }

  cli::cli_alert_info("Downloading IGN IRC orthophoto for NDVI calculation...")


  tryCatch({
    # Calculate image dimensions
    # Target resolution: ~5m (IRC is available at 50cm but we downsample for performance)
    # 1 degree ~ 111km, so 0.00005 degrees ~ 5m
    target_res <- 0.00005
    width <- ceiling((bbox[3] - bbox[1]) / target_res)
    height <- ceiling((bbox[4] - bbox[2]) / target_res)

    # Limit size to avoid memory issues and server limits
    max_size <- 4000
    if (width > max_size) {
      scale <- max_size / width
      width <- max_size
      height <- ceiling(height * scale)
    }
    if (height > max_size) {
      scale <- max_size / height
      height <- max_size
      width <- ceiling(width * scale)
    }

    # Build WMS GetMap URL for IRC orthophoto
    # Layer: ORTHOIMAGERY.ORTHOPHOTOS.IRC (most recent IRC)
    wms_url <- paste0(
      base_url,
      "?SERVICE=WMS",
      "&VERSION=1.3.0",
      "&REQUEST=GetMap",
      "&LAYERS=ORTHOIMAGERY.ORTHOPHOTOS.IRC",
      "&STYLES=",
      "&CRS=EPSG:4326",
      "&BBOX=", paste(bbox[c(2, 1, 4, 3)], collapse = ","),  # WMS 1.3.0: lat,lon order
      "&WIDTH=", width,
      "&HEIGHT=", height,
      "&FORMAT=image/geotiff"
    )

    # IRC cache file: save alongside ndvi.tif as irc.tif
    irc_cache_file <- file.path(dirname(cache_file), "irc.tif")

    # Use cached IRC if available, otherwise download
    # Reutilise SEULEMENT si l'ortho couvre l'emprise demandee : ndvi.tif etait
    # deja controle, mais l'ancien irc.tif servait encore apres un changement
    # d'emprise (brief 2026-10-07, point 5).
    if (file.exists(irc_cache_file) && file.size(irc_cache_file) > 1000 &&
        .layer_cache_reusable(irc_cache_file, bbox, "raster")) {
      cli::cli_alert_success("Using cached IRC orthophoto")
      irc <- terra::rast(irc_cache_file)
    } else {
      cli::cli_alert_info("  Requesting {width}x{height} pixels...")
      temp_file <- tempfile(fileext = ".tif")

      resp <- httr2::request(wms_url) |>
        httr2::req_timeout(300) |>  # 5 minutes for large images
        httr2::req_error(is_error = function(resp) FALSE) |>
        httr2::req_perform(path = temp_file)

      if (httr2::resp_status(resp) != 200) {
        cli::cli_warn("IGN WMS returned status {httr2::resp_status(resp)}")
        unlink(temp_file)
        return(NULL)
      }

      if (!file.exists(temp_file) || file.size(temp_file) < 1000) {
        cli::cli_warn("Invalid or empty IRC response")
        unlink(temp_file)
        return(NULL)
      }

      # Save IRC to project cache
      file.copy(temp_file, irc_cache_file, overwrite = TRUE)
      unlink(temp_file)
      .layer_cache_write_bbox(irc_cache_file, bbox)
      cli::cli_alert_success("Saved IRC orthophoto to cache")
      irc <- terra::rast(irc_cache_file)
    }

    # WMS IGN : datum ambigu (GEOGCRS["unknown"], describe$code NA) alors que la
    # requete est en EPSG:4326. On reassigne l'autorite si absente ; le NDVI
    # derive (ndvi.tif) en herite -> pas de garde supplementaire aval.
    if (is.na(terra::crs(irc, describe = TRUE)$code)) terra::crs(irc) <- "EPSG:4326"

    # Check we have at least 3 bands
    if (terra::nlyr(irc) < 3) {
      cli::cli_warn("IRC image has insufficient bands ({terra::nlyr(irc)})")
      return(NULL)
    }

    cli::cli_alert_info("  Computing NDVI from IRC bands...")

    ndvi <- ndvi_from_irc(irc)

    # Save to cache
    terra::writeRaster(ndvi, cache_file, overwrite = TRUE)

    cli::cli_alert_success("Computed NDVI from IGN IRC ({width}x{height} pixels)")

    return(terra::rast(cache_file))

  }, error = function(e) {
    cli::cli_warn("Failed to download/compute NDVI from IRC: {e$message}")
    return(NULL)
  })
}


#' Derive NDVI from an IGN IRC orthophoto
#'
#' @description
#' NDVI = (NIR - Red) / (NIR + Red) on the IRC band order served by the IGN WMS
#' (band 1 = near infrared, band 2 = red, band 3 = green). Verified on the
#' Fordead tile: of the six possible band pairs, `(B1 - B2) / (B1 + B2)` is the
#' only one whose distribution reads as vegetation.
#'
#' Extracted from `download_ign_irc_ndvi()` so the arithmetic can be tested
#' without a WMS round-trip.
#'
#' @param irc SpatRaster. At least three bands, IRC order.
#'
#' @return SpatRaster named `ndvi`, values in `[0, 1]`.
#'
#' @noRd
ndvi_from_irc <- function(irc) {
  nir <- irc[[1]]
  red <- irc[[2]]

  ndvi <- (nir - red) / (nir + red)

  # NaN/Inf -> NA et non 0 : une division par zero est une absence de mesure,
  # pas une absence de vegetation (elle vaudrait biomasse nulle en aval).
  ndvi[is.nan(terra::values(ndvi))] <- NA
  ndvi[is.infinite(terra::values(ndvi))] <- NA

  # Borne basse a 0, pas a -1. Un NDVI negatif designe de l'eau, de la neige ou
  # du sol nu : sur une emprise forestiere c'est du bruit radiometrique, et il
  # se propage. C1 estime la biomasse par `pmax(0, ndvi) * 150` quand il n'a ni
  # LiDAR ni BD Foret, et le coeur normalise C2 par `pmax(0, values * 100)` :
  # les deux ecrasent deja le negatif a zero, mais APRES l'avoir moyenne sur
  # l'unite de gestion. Un pixel a -0,2 tire donc la moyenne de la parcelle vers
  # le bas avant d'etre ecrete, ce qui est pire que de ne pas le compter.
  # Ecreter a la source rend la moyenne interpretable.
  ndvi <- terra::clamp(ndvi, lower = 0, upper = 1)

  names(ndvi) <- "ndvi"
  ndvi
}


#' Growing-season Sentinel-2 NDVI composite (brief C2)
#'
#' @description
#' The NDVI that fed C2 came from the **IGN IRC orthophoto** served by WMS: an
#' 8-bit, JPEG-compressed image stretched for *display*, not calibrated
#' reflectance. On the Fordead project it produced 33.7 % negative pixels and a
#' median of 0.168 - C2 came out negative on all 30 units, which is physically
#' impossible under a canopy.
#'
#' Every monitored project already caches dozens of **Sentinel-2 L2A** scenes
#' (fed for FORDEAD): actual atmospherically-corrected surface reflectance. This
#' builds the index from them instead.
#'
#' A **median composite over the growing season** rather than a single date:
#' one acquisition can be hazy, partly shadowed or simply unlucky, and the
#' median of several is robust to that in a way a single scene never is. The
#' composite (scene choice, median, clamping) is built by
#' `nemeton::build_ndvi_season_composite()` (rule 1); the app keeps the cache.
#'
#' @param cache_dir Character. `<project>/cache/layers`.
#' @param aoi An sf area of interest, or `NULL`.
#' @param max_scenes Integer. Cap on the number of scenes stacked, most recent
#'   first. A whole 2017+ series would be tens of gigabytes for no gain: the
#'   median stabilises well before that.
#'
#' @return A single-layer `SpatRaster` named `ndvi`, or `NULL` when the project
#'   has no usable Sentinel-2 cache - the caller then falls back to the WMS
#'   orthophoto.
#'
#' @noRd
build_s2_ndvi_layer <- function(cache_dir, aoi = NULL, max_scenes = 12L) {
  if (is.null(cache_dir) || !nzchar(cache_dir)) return(NULL)

  # Mission 109 : `cache_dir` est `<projet>/cache/layers` ; les bandes sont dans
  # le dossier de la source du projet.
  s2_dir <- .source_s2_fast_bandes(
    dirname(dirname(cache_dir)), .source_s2_choix_projet(dirname(dirname(cache_dir))))$dossier %||%
    .source_s2_dossier_methode("fast", dirname(dirname(cache_dir)),
                               .source_s2_choix_projet(dirname(dirname(cache_dir))))
  scenes <- .scan_s2_cache_scenes(s2_dir)
  if (is.null(scenes) || nrow(scenes) == 0L) return(NULL)

  # `_v2` : les composites ecrits avant nemeton 0.215.0 portent l'offset
  # radiometrique Sentinel-2 (NDVI sous-estime d'environ 0,3 en foret) et le
  # nom n'avait pas de version. On ne les relit pas, on les supprime.
  composite_path <- file.path(cache_dir, "ndvi_s2_v2.tif")
  ancien <- file.path(cache_dir, "ndvi_s2.tif")
  if (file.exists(ancien)) unlink(ancien)
  # Le composite est masque par `aoi` : il ne vaut que pour CETTE emprise
  # (brief 2026-10-07, point 5). Cle d'emprise dans `<fichier>.cle`.
  cle <- .cache_cle_geometrie(aoi)
  if (file.exists(composite_path) && !.cache_cle_valide(composite_path, cle)) {
    cli::cli_alert_info("C2 : l'emprise a chang\u00e9, composite NDVI recalcul\u00e9")
    unlink(c(composite_path, paste0(composite_path, ".cle")))
  }
  if (file.exists(composite_path)) {
    out <- tryCatch(terra::rast(composite_path), error = function(e) NULL)
    if (!is.null(out)) {
      names(out) <- "ndvi"
      cli::cli_alert_info("C2 : NDVI Sentinel-2 lu depuis le cache")
      return(out)
    }
  }

  # Choix des scenes (saison DOY 152-273, les plus recentes), mediane et bornage
  # [0, 1] : definition de la variable de C2, portee par le coeur (n. 64).
  ndvi <- tryCatch(
    nemeton::build_ndvi_season_composite(s2_dir, scenes = scenes, mask_polygon = aoi,
                                         max_scenes = max_scenes),
    error = function(e) {
      cli::cli_warn("C2 : composite NDVI Sentinel-2 impossible : {conditionMessage(e)}")
      NULL
    })
  if (is.null(ndvi)) return(NULL)
  sel <- attr(ndvi, "scenes")
  names(ndvi) <- "ndvi"

  tryCatch({
    .write_raster_atomic(ndvi, composite_path)
    .cache_cle_ecrire(composite_path, cle)
  }, error = function(e) cli::cli_warn(
             "C2 : composite NDVI non mis en cache : {conditionMessage(e)}"))

  if (is.data.frame(sel) && nrow(sel) > 0L) {
    cli::cli_alert_success(
      "C2 : NDVI Sentinel-2 L2A ({nrow(sel)} sc\u00e8ne{?s}, \\
      {format(min(sel$obs_date))} -> {format(max(sel$obs_date))})")
  }
  ndvi
}



# ==============================================================================
# IGN LiDAR HD Download
# ==============================================================================

# Does a cached LiDAR mosaic cover the requested bbox? (v0.38.3)
#
# The LiDAR mosaic cache (`lidar_<product>_mosaic.tif`) used to be
# reused on a bare `file.exists()`, with no check that its extent
# covers the area being computed. Recomputing on a different zone
# then returned the previous zone's raster. This helper compares
# extents in a common CRS.
#
# `bbox` is the requested area as a numeric WGS84 vector
# (xmin, ymin, xmax, ymax). The cached mosaic carries its own CRS
# (LiDAR HD is EPSG:2154, but tests build WGS84 fixtures) - we
# transform the requested bbox into the mosaic CRS before comparing.
#
# Returns TRUE only when the mosaic strictly contains the bbox.
# Any failure (unreadable raster, missing CRS, transform error)
# returns FALSE so the caller regenerates rather than trusts a
# possibly-stale tile.
.lidar_mosaic_covers_bbox <- function(mosaic_path, bbox) {
  out <- tryCatch({
    r <- terra::rast(mosaic_path)
    # LiDAR HD IGN = EPSG:2154 par definition mais le WKT est parfois degenere
    # (DATUM["unnamed"], describe$code = NA) -> le st_transform ci-dessous
    # echouerait et rejetterait a tort la mosaique (-> re-telechargements). On ne
    # stampe QUE si l'autorite est absente.
    if (is.na(terra::crs(r, describe = TRUE)$code)) terra::crs(r) <- "EPSG:2154"
    req_poly <- sf::st_as_sfc(sf::st_bbox(
      c(xmin = bbox[1], ymin = bbox[2], xmax = bbox[3], ymax = bbox[4]),
      crs = sf::st_crs(4326)
    ))
    r_crs <- terra::crs(r)
    if (!is.na(r_crs) && nzchar(r_crs)) {
      req_poly <- sf::st_transform(req_poly, sf::st_crs(r_crs))
    }
    req <- sf::st_bbox(req_poly)
    terra::xmin(r) <= req[["xmin"]] && terra::xmax(r) >= req[["xmax"]] &&
      terra::ymin(r) <= req[["ymin"]] && terra::ymax(r) >= req[["ymax"]]
  }, error = function(e) {
    cli::cli_warn(
      "Cached LiDAR mosaic extent check failed: {conditionMessage(e)}"
    )
    FALSE
  })
  isTRUE(out)
}

#' Is a raster usable over the project extent?
#'
#' @description
#' Last guard, whatever the source: a CHM or DTM whose share of valid pixels
#' over the project extent is near zero is never retained (`sanitize_chm`
#' reports "0 % masked" on an all-NA raster, which reads as a clean result).
#'
#' @param r SpatRaster.
#' @param parcels sf of the project units.
#' @param label Character, for the log.
#' @return Logical.
#' @noRd
.raster_utilisable <- function(r, parcels, label = "raster") {
  part <- .raster_part_valide(r, sf::st_union(sf::st_geometry(parcels)))
  if (part >= .RASTER_PART_MIN) return(TRUE)
  cli::cli_alert_warning(
    "{label}: no valid pixel over the project extent \u2014 not used"
  )
  FALSE
}

# Seuils de pixels valides (brief 2026-10-09, dalles LiDAR HD vides). L'IGN
# publie parfois le nuage de points avant les rasters derives : le WMS sert
# alors des dalles valides au sens GeoTIFF mais 100 % NoData, au lieu d'un 404.
.LIDAR_DALLE_PART_MIN <- 0.01
# Les dalles vides sont notees dans `lidar_<produit>/vides.json` et ne sont
# pas redemandees avant ce delai (jours) : sans cela, chaque recalcul
# retelechargeait toutes les dalles vides (brief 2026-10-11).
.LIDAR_VIDE_TTL_JOURS <- 7
.LIDAR_MEMO_FORMAT <- 1L
.LIDAR_MOSAIQUE_COUVERTURE_MIN <- 0.9
.RASTER_PART_MIN <- 0.01

#' Share of valid pixels in a raster, optionally within a zone
#'
#' @description
#' Reads a regular sample of the first layer (cheap on a 2000 x 2000 tile) and
#' counts the cells that are neither NA nor the IGN NoData value (-9999, in case
#' the file does not declare it). A raster that cannot be read counts as empty.
#'
#' @param r SpatRaster or path to a raster file.
#' @param zone Optional `sf`/`sfc`/`bbox` limiting the measure to its extent.
#' @param n Sample size.
#' @return A share in `[0, 1]`.
#' @noRd
.raster_part_valide <- function(r, zone = NULL, n = 10000L) {
  out <- tryCatch({
    if (is.character(r)) r <- terra::rast(r)
    r <- r[[1]]
    if (!is.null(zone)) {
      if (inherits(zone, "bbox")) zone <- sf::st_as_sfc(zone)
      crs_r <- terra::crs(r)
      if (is.na(crs_r) || !nzchar(crs_r)) crs_r <- "EPSG:2154"
      zone <- sf::st_transform(sf::st_as_sf(zone), sf::st_crs(crs_r))
      r <- terra::crop(r, terra::ext(terra::vect(zone)))
    }
    v <- terra::spatSample(r, size = n, method = "regular",
                           na.rm = FALSE, warn = FALSE)[[1]]
    if (length(v) == 0L) 0 else mean(!is.na(v) & v > -9999)
  }, error = function(e) 0)
  as.numeric(out)
}

#' Retry delay (days) for LiDAR HD tiles found empty
#'
#' @description
#' `options(nemetonshiny.lidar_vide_ttl_jours =)` first, then the
#' `NEMETON_LIDAR_VIDE_TTL_JOURS` environment variable (reachable from the MCP
#' connector, which cannot set an R option in the compute process), else 7.
#' `0` retries every empty tile on the next compute.
#'
#' @return A non-negative number of days.
#' @noRd
.lidar_vide_ttl_jours <- function() {
  lire <- function(x) {
    v <- suppressWarnings(as.numeric(x))
    if (length(v) == 1L && !is.na(v) && v >= 0) v else NA_real_
  }
  v <- lire(getOption("nemetonshiny.lidar_vide_ttl_jours"))
  if (is.na(v)) v <- lire(Sys.getenv("NEMETON_LIDAR_VIDE_TTL_JOURS", ""))
  if (is.na(v)) .LIDAR_VIDE_TTL_JOURS else v
}

#' Read the memo of empty LiDAR HD tiles
#'
#' @description
#' `lidar_<product>/vides.json` lists the tiles IGN served empty, keyed by
#' file name: product, date of the last "empty" finding (`constat`), and the
#' `date_edition` and download URL read in the metadata layer at that time.
#' No raster is stored. An unreadable memo, or one of another format, is
#' ignored (it is rewritten at the next write).
#'
#' @param dir The `lidar_<product>` cache directory.
#' @return A named list of entries (possibly empty).
#' @noRd
.lidar_memo_lire <- function(dir) {
  f <- file.path(dir, "vides.json")
  if (!file.exists(f)) return(list())
  m <- tryCatch(jsonlite::read_json(f), error = function(e) NULL)
  if (!is.list(m) || !identical(as.integer(m$format %||% NA), .LIDAR_MEMO_FORMAT) ||
      !is.list(m$dalles)) {
    cli::cli_alert_info("LiDAR HD empty-tile memo unreadable \u2014 ignored")
    return(list())
  }
  m$dalles
}

#' Write the memo of empty LiDAR HD tiles
#' @param dir The `lidar_<product>` cache directory.
#' @param dalles Named list of entries, see [.lidar_memo_lire()].
#' @noRd
.lidar_memo_ecrire <- function(dir, dalles) {
  f <- file.path(dir, "vides.json")
  if (!length(dalles)) {
    unlink(f)
    return(invisible(NULL))
  }
  tryCatch(
    jsonlite::write_json(list(format = .LIDAR_MEMO_FORMAT, dalles = dalles),
                         f, auto_unbox = TRUE, pretty = TRUE, null = "null"),
    error = function(e) {
      cli::cli_alert_warning("LiDAR HD empty-tile memo not written: {e$message}")
    }
  )
  invisible(NULL)
}

#' State of a LiDAR HD tile against the empty-tile memo
#'
#' @param entree Memo entry or NULL.
#' @param date_edition,url Current values from the metadata layer.
#' @param maintenant Current time.
#' @param ttl Retry delay in days.
#' @return `"inconnue"` (not in the memo, or its metadata changed: download),
#'   `"attente"` (empty, not due: no request) or `"echue"` (empty, due).
#' @noRd
.lidar_memo_etat <- function(entree, date_edition, url,
                             maintenant = Sys.time(),
                             ttl = .lidar_vide_ttl_jours()) {
  if (is.null(entree)) return("inconnue")
  same <- function(a, b) identical(as.character(a %||% NA), as.character(b %||% NA))
  if (!same(entree$date_edition, date_edition) || !same(entree$url, url)) {
    return("inconnue")
  }
  constat <- as.POSIXct(entree$constat %||% NA_character_,
                        format = "%Y-%m-%dT%H:%M:%S")
  if (is.na(constat)) return("echue")
  age <- as.numeric(difftime(maintenant, constat, units = "days"))
  if (age < ttl) "attente" else "echue"
}

#' Index of the tile closest to the centre of the request bbox
#' @param tiles_sf Tiles (sf, WGS84).
#' @param idx Candidate row indices.
#' @param bbox Numeric WGS84 bbox.
#' @noRd
.lidar_dalle_centrale <- function(tiles_sf, idx, bbox) {
  if (length(idx) <= 1L) return(idx[1])
  tryCatch({
    centre <- sf::st_sfc(sf::st_point(c(mean(bbox[c(1, 3)]), mean(bbox[c(2, 4)]))),
                         crs = 4326)
    g <- sf::st_geometry(tiles_sf)[idx]
    xy <- suppressWarnings(sf::st_coordinates(sf::st_centroid(g)))
    c0 <- sf::st_coordinates(centre)
    idx[which.min((xy[, 1] - c0[1])^2 + (xy[, 2] - c0[2])^2)]
  }, error = function(e) idx[1])
}

#' Request bbox (WGS84 numeric) as an sfc polygon
#' @noRd
.lidar_bbox_sfc <- function(bbox) {
  sf::st_as_sfc(sf::st_bbox(
    c(xmin = bbox[1], ymin = bbox[2], xmax = bbox[3], ymax = bbox[4]),
    crs = sf::st_crs(4326)
  ))
}

#' Download IGN LiDAR HD tiles (MNH canopy height model)
#'
#' @description
#' Downloads LiDAR HD derived products (MNH = Modele Numerique de Hauteur,
#' i.e. Canopy Height Model) from the IGN Geoplateforme.
#'
#' The workflow:
#' 1. Query the WFS `IGNF_LIDAR-HD_METADONNEE:metadata` to find tiles
#'    covering the bbox. Each feature carries one download URL per
#'    product (`url_mnh`, `url_mnt`, `url_mns`, `url_npl`). The former
#'    per-product layers (`IGNF_MNH-LIDAR-HD:dalle`, ...) were withdrawn
#'    from the Geoplateforme in 2026 (404) and are only tried as a
#'    fallback.
#' 2. Download each tile (1km x 1km GeoTIFF at 0.5m resolution)
#' 3. Mosaic tiles into a single raster
#' 4. Cache the result for future use
#'
#' Also supports downloading raw COPC point cloud tiles (`url_npl`).
#'
#' @param bbox Numeric vector or sf bbox. Bounding box in WGS84.
#' @param cache_dir Character. Directory to cache downloaded tiles.
#' @param product Character. Product to download:
#'   "mnh" (Canopy Height Model, default), "mnt" (DTM), "mns" (DSM),
#'   or "nuage" (raw COPC point clouds).
#' @param progress_callback Function. Optional progress callback.
#'
#' @return SpatRaster (for mnh/mnt/mns) or character vector of .copc.laz
#'   file paths (for nuage), or NULL if no tiles available.
#'
#' @noRd
download_ign_lidar_hd <- function(bbox,
                                  cache_dir,
                                  product = c("mnh", "mnt", "mns", "nuage"),
                                  progress_callback = NULL) {
  product <- match.arg(product)

  # WFS layer names for each product (source: inst/datasources/FR.json)
  wfs_layers_default <- list(
    mnh = "IGNF_MNH-LIDAR-HD:dalle",
    mnt = "IGNF_MNT-LIDAR-HD:dalle",
    mns = "IGNF_MNS-LIDAR-HD:dalle",
    nuage = "IGNF_NUAGES-DE-POINTS-LIDAR-HD:dalle"
  )
  # Charger depuis la config si disponible
  lidar_key <- paste0("lidar_", product)
  lidar_cfg <- get_data_source(lidar_key, "FR")
  wfs_layers <- wfs_layers_default
  if (!is.null(lidar_cfg$happign_layer)) {
    wfs_layers[[product]] <- lidar_cfg$happign_layer
  }

  wfs_layer <- wfs_layers[[product]]

  # File extension depends on product
  file_ext <- if (product == "nuage") ".copc.laz" else ".tif"
  cache_subdir <- file.path(cache_dir, paste0("lidar_", product))
  if (!dir.exists(cache_subdir)) {
    dir.create(cache_subdir, recursive = TRUE)
  }

  # Ensure bbox is numeric - needed by the extent-aware mosaic check
  # below, so this coercion is hoisted above the cache logic.
  if (inherits(bbox, "bbox")) {
    bbox <- as.numeric(bbox)
  }

  # Check for cached mosaic (raster products only). v0.38.3 - the
  # reuse is now extent-aware: a mosaic built for a previous zone
  # must not be returned for a different one. We only short-circuit
  # when the cached mosaic's extent actually covers the requested
  # bbox; otherwise it is regenerated below from freshly-resolved
  # tiles.
  mosaic_cache <- file.path(cache_dir, paste0("lidar_", product, "_mosaic.tif"))
  if (product != "nuage" && file.exists(mosaic_cache)) {
    # Une mosaique batie sur des dalles vides (avant la 2.0.0.9001) couvre bien
    # l'emprise mais n'a aucun pixel : la jeter et repasser par les dalles.
    couvre <- .lidar_mosaic_covers_bbox(mosaic_cache, bbox)
    if (couvre && .raster_part_valide(mosaic_cache, .lidar_bbox_sfc(bbox)) >=
          .LIDAR_MOSAIQUE_COUVERTURE_MIN) {
      cli::cli_alert_success("Using cached LiDAR {toupper(product)} mosaic")
      r <- terra::rast(mosaic_cache)
      # Reassigne l'autorite 2154 si le WKT cache est degenere (describe$code NA),
      # sinon les indicateurs terrain aval verraient un CRS " sans code ".
      if (is.na(terra::crs(r, describe = TRUE)$code)) terra::crs(r) <- "EPSG:2154"
      return(r)
    }
    if (couvre) {
      cli::cli_alert_warning(
        "Cached LiDAR {toupper(product)} mosaic has no valid pixels \u2014 discarded"
      )
      unlink(c(mosaic_cache, paste0(mosaic_cache, ".aux.xml")))
    } else {
      cli::cli_alert_info(
        "Cached LiDAR {toupper(product)} mosaic does not cover the requested area \u2014 regenerating"
      )
    }
  }

  # v0.38.3 - the previous global COPC short-circuit (return every
  # cached .copc.laz the moment one exists) was NOT extent-aware: it
  # returned zone A's tiles for a zone B request, and froze an
  # incomplete set forever after an interrupted download. Removed.
  # We always query the WFS for the tiles covering the current bbox;
  # the per-tile cache in the download loop below (file.exists +
  # file.size > 100 guard) still skips tiles already on disk - so a
  # same-zone recompute does zero network I/O, a different zone only
  # fetches its missing tiles, and an interrupted set self-heals on
  # the next run.

  cli::cli_alert_info("Querying IGN WFS for LiDAR HD {toupper(product)} tiles...")

  # ---- Step 1: Query WFS to find tiles covering bbox ----
  # The metadata layer lists every tile once, with one URL column per
  # product; the per-product layer is the fallback.
  tiles_sf <- query_lidar_wfs(.LIDAR_METADATA_LAYER, bbox)
  url_col <- .lidar_metadata_url_column(tiles_sf, product)
  if (is.null(url_col)) {
    tiles_sf <- query_lidar_wfs(wfs_layer, bbox)
    url_col <- if (!is.null(tiles_sf) && nrow(tiles_sf) > 0) find_url_column(tiles_sf)
  } else {
    # A tile can be listed with no product yet (production in progress).
    tiles_sf <- tiles_sf[!is.na(tiles_sf[[url_col]]) & nzchar(tiles_sf[[url_col]]), ]
  }

  if (is.null(tiles_sf) || nrow(tiles_sf) == 0) {
    cli::cli_alert_warning(
      "No LiDAR HD {toupper(product)} tiles found for this area (coverage may be incomplete)"
    )
    return(NULL)
  }

  cli::cli_alert_info("Found {nrow(tiles_sf)} LiDAR HD {toupper(product)} tiles")

  # ---- Step 2: Extract download URLs and download tiles ----
  # The WFS response should contain a download URL attribute
  if (is.null(url_col)) {
    cli::cli_alert_warning("LiDAR WFS response has no download URL column")
    return(NULL)
  }

  download_urls <- as.character(tiles_sf[[url_col]])

  # Extract tile names for caching
  tile_names <- extract_tile_names(download_urls, file_ext)

  downloaded_files <- character(0)
  n_tiles <- length(download_urls)
  n_vides <- 0L

  # Memo des dalles vides (brief 2026-10-11) : une dalle notee vide n'est pas
  # redemandee avant l'echeance, sauf si ses metadonnees IGN ont change. A
  # l'echeance, une seule dalle (la plus centrale) sert de sonde : encore vide,
  # elle repousse l'echeance des autres sans les telecharger.
  memo_actif <- product != "nuage"
  memo <- if (memo_actif) .lidar_memo_lire(cache_subdir) else list()
  maintenant <- Sys.time()
  ttl <- .lidar_vide_ttl_jours()
  constat <- format(maintenant, "%Y-%m-%dT%H:%M:%S")
  colonne <- function(nm) {
    if (nm %in% names(tiles_sf)) as.character(tiles_sf[[nm]]) else rep(NA_character_, n_tiles)
  }
  date_edition <- colonne("date_edition")
  dalle_id <- colonne("coordonnees_nw")
  dalle_id[is.na(dalle_id)] <- tile_names[is.na(dalle_id)]
  etats <- vapply(seq_len(n_tiles), function(i) {
    if (!memo_actif) return("inconnue")
    .lidar_memo_etat(memo[[tile_names[i]]], date_edition[i], download_urls[i],
                     maintenant, ttl)
  }, character(1))
  noter_vide <- function(i) {
    memo[[tile_names[i]]] <<- list(dalle = dalle_id[i], produit = product,
                                   constat = constat,
                                   date_edition = date_edition[i],
                                   url = download_urls[i])
  }
  echues <- which(etats == "echue")
  sonde <- if (length(echues) > 1L) .lidar_dalle_centrale(tiles_sf, echues, bbox) else NA_integer_
  ordre <- if (is.na(sonde)) seq_len(n_tiles) else c(sonde, setdiff(seq_len(n_tiles), sonde))

  for (k in seq_along(ordre)) {
    i <- ordre[k]
    url <- download_urls[i]
    tile_file <- file.path(cache_subdir, tile_names[i])

    if (!is.null(progress_callback)) {
      progress_callback(list(
        current = paste0("download_lidar:", toupper(product), ":", k, "/", n_tiles),
        lidar_tile = k - 1,
        lidar_tiles_total = n_tiles
      ))
    }

    # Dalle vide, echeance non atteinte : comptee vide sans requete.
    if (etats[i] == "attente") {
      n_vides <- n_vides + 1L
      vu <- as.POSIXct(memo[[tile_names[i]]]$constat, format = "%Y-%m-%dT%H:%M:%S")
      cli::cli_alert_info(paste0(
        "  Tile {i}/{n_tiles}: vide (m\u00e9mo du {format(vu, '%Y-%m-%d')}, ",
        "nouvel essai apr\u00e8s le {format(vu + ttl * 86400, '%Y-%m-%d')})"
      ))
      next
    }

    # Skip if already cached - unless the cached tile is empty (NoData only):
    # it is then purged and fetched again, the IGN may have published it since.
    if (file.exists(tile_file) && file.size(tile_file) > 100) {
      if (product == "nuage" ||
          .raster_part_valide(tile_file) >= .LIDAR_DALLE_PART_MIN) {
        cli::cli_alert_success("  Tile {i}/{n_tiles}: cached")
        downloaded_files <- c(downloaded_files, tile_file)
        memo[[tile_names[i]]] <- NULL
        next
      }
      unlink(c(tile_file, paste0(tile_file, ".aux.xml")))
    }

    # Download tile
    result <- download_lidar_tile(url, tile_file)
    if (!is.null(result) && product != "nuage" &&
        .raster_part_valide(result) < .LIDAR_DALLE_PART_MIN) {
      # Valide au sens GeoTIFF, mais 100 % NoData : le produit n'est pas
      # encore publie. Un echec comme un 404, hors du cache, note au memo.
      unlink(c(result, paste0(result, ".aux.xml")))
      noter_vide(i)
      n_vides <- n_vides + 1L
      cli::cli_alert_warning(
        "  Tile {i}/{n_tiles}: vide (produit non encore publi\u00e9 par l'IGN)"
      )
      if (identical(i, sonde)) {
        # Sonde encore vide : les autres dalles echues attendent l'echeance
        # suivante, sans requete.
        autres <- setdiff(echues, sonde)
        for (j in autres) noter_vide(j)
        etats[autres] <- "attente"
        cli::cli_alert_info(paste0(
          "  Sonde toujours vide : {length(autres)} autre{?s} dalle{?s} ",
          "repouss\u00e9e{?s} sans t\u00e9l\u00e9chargement"
        ))
      }
    } else if (!is.null(result)) {
      memo[[tile_names[i]]] <- NULL
      downloaded_files <- c(downloaded_files, result)
      cli::cli_alert_success("  Tile {i}/{n_tiles}: downloaded")
    } else {
      cli::cli_alert_warning("  Tile {i}/{n_tiles}: failed")
    }
  }
  if (memo_actif) .lidar_memo_ecrire(cache_subdir, memo)

  if (length(downloaded_files) == 0 && n_vides > 0L) {
    cli::cli_alert_warning(
      "All {n_vides} LiDAR HD {toupper(product)} tiles are empty (not yet published by IGN)"
    )
    return(NULL)
  }

  if (length(downloaded_files) == 0) {
    cli::cli_alert_warning("No LiDAR HD tiles were successfully downloaded")
    # When nemeton >= 0.48.0 exposes the probe helper, classify the
    # failing URLs (404 / 403 / timeout / dns / server_error) so the
    # user gets actionable diagnostics instead of a laconic "failed":
    # 404 = production retardee cote IGN, timeout = reseau sature, etc.
    if ("probe_ign_lidar_tiles" %in% getNamespaceExports("nemeton")) {
      tryCatch({
        probe <- nemeton::probe_ign_lidar_tiles(download_urls)
        # Accept either a named character vector or a data.frame with
        # a `category` column - both are documented contracts of the
        # helper across minor revisions.
        cats <- if (is.data.frame(probe) && "category" %in% names(probe)) {
          probe$category
        } else if (is.character(probe)) {
          unname(probe)
        } else {
          NULL
        }
        if (!is.null(cats) && length(cats) > 0) {
          summary <- sort(table(cats), decreasing = TRUE)
          cli::cli_alert_info(
            "  Diagnostic IGN: {paste0(names(summary), '=', summary,
             collapse = ', ')}"
          )
        }
      }, error = function(e) {
        cli::cli_alert_info("  Diagnostic IGN indisponible: {e$message}")
      })
    }
    return(NULL)
  }

  # ---- Step 3: For raster products, mosaic tiles ----
  if (product != "nuage") {
    result <- mosaic_lidar_tiles(downloaded_files, mosaic_cache)
    # Couverture partielle (dalles vides ou manquantes) : la mosaique n'est
    # gardee que si elle couvre l'essentiel de l'emprise, sinon la source
    # suivante (lasR, BD ALTI...) fera mieux qu'un raster troue.
    if (!is.null(result)) {
      part <- .raster_part_valide(result, .lidar_bbox_sfc(bbox))
      if (part < .LIDAR_MOSAIQUE_COUVERTURE_MIN) {
        cli::cli_alert_warning(paste0(
          "LiDAR HD {toupper(product)} mosaic covers only ",
          "{round(100 * part)}% of the area \u2014 not used"
        ))
        unlink(mosaic_cache)
        return(NULL)
      }
    }
    return(result)
  }

  # For COPC, return file paths
  downloaded_files
}


# Geoplateforme WFS layer listing LiDAR HD tiles, with one download URL
# column per product (replaces the per-product `...:dalle` layers).
.LIDAR_METADATA_LAYER <- "IGNF_LIDAR-HD_METADONNEE:metadata"

#' Download URL column of the LiDAR HD metadata layer for a product
#'
#' @param tiles_sf sf returned by [query_lidar_wfs()] for
#'   `.LIDAR_METADATA_LAYER`, or NULL.
#' @param product One of "mnh", "mnt", "mns", "nuage".
#' @return The column name (`url_mnh`, `url_mnt`, `url_mns`, `url_npl`)
#'   when present with at least one URL, else NULL.
#' @noRd
.lidar_metadata_url_column <- function(tiles_sf, product) {
  if (is.null(tiles_sf) || !nrow(tiles_sf)) return(NULL)
  col <- paste0("url_", if (identical(product, "nuage")) "npl" else product)
  if (!col %in% names(tiles_sf)) return(NULL)
  urls <- as.character(tiles_sf[[col]])
  if (!any(!is.na(urls) & nzchar(urls))) return(NULL)
  col
}


#' Query IGN WFS for LiDAR HD tiles covering a bounding box
#'
#' @param wfs_layer Character. WFS typename.
#' @param bbox Numeric vector. Bounding box (xmin, ymin, xmax, ymax) in WGS84.
#'
#' @return sf object with tile features, or NULL on failure.
#' @noRd
query_lidar_wfs <- function(wfs_layer, bbox) {
  # WFS URL from datasource config (source: inst/datasources/FR.json)
  wfs_cfg <- get_data_source("ign_wfs", "FR")
  base_url <- wfs_cfg$url %||% "https://data.geopf.fr/wfs/ows"

  bbox_str <- paste(bbox[c(1, 2, 3, 4)], collapse = ",")

  wfs_url <- paste0(
    base_url,
    "?SERVICE=WFS",
    "&VERSION=2.0.0",
    "&REQUEST=GetFeature",
    "&TYPENAMES=", wfs_layer,
    "&BBOX=", bbox_str, ",EPSG:4326",
    "&SRSNAME=EPSG:4326",
    "&OUTPUTFORMAT=application/json",
    "&COUNT=500"
  )

  tryCatch({
    resp <- httr2::request(wfs_url) |>
      httr2::req_timeout(120) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_perform()

    if (httr2::resp_status(resp) != 200) {
      cli::cli_warn("IGN LiDAR WFS returned status {httr2::resp_status(resp)}")
      return(NULL)
    }

    geojson <- httr2::resp_body_string(resp)

    if (nchar(geojson) < 50) {
      return(NULL)
    }

    tiles <- sf::st_read(geojson, quiet = TRUE)

    if (nrow(tiles) == 0) {
      return(NULL)
    }

    tiles
  }, error = function(e) {
    cli::cli_warn("LiDAR WFS query failed: {e$message}")
    NULL
  })
}


#' Find the download URL column in WFS response
#'
#' @param tiles_sf sf object from WFS response.
#' @return Column name containing download URLs, or NULL.
#' @noRd
find_url_column <- function(tiles_sf) {
  # Possible column names for the download URL
  url_candidates <- c(
    "url_telechargement", "lien_telechargement",
    "url", "lien", "download_url", "href",
    "nom_pkk", "url_fichier"
  )

  cols <- names(tiles_sf)

  # Try exact match first

  for (candidate in url_candidates) {
    if (candidate %in% cols) {
      return(candidate)
    }
  }

  # Try case-insensitive match
  cols_lower <- tolower(cols)
  for (candidate in url_candidates) {
    idx <- which(cols_lower == candidate)
    if (length(idx) > 0) {
      return(cols[idx[1]])
    }
  }

  # Try partial match on "url" or "lien" or "telechargement"
  url_cols <- cols[grepl("url|lien|telecharg|download|href", cols, ignore.case = TRUE)]
  if (length(url_cols) > 0) {
    return(url_cols[1])
  }

  NULL
}


#' Extract tile filenames from download URLs
#'
#' @description
#' Derives a safe on-disk cache filename for each LiDAR HD tile URL.
#'
#' The IGN Geoplateforme delivers MNH/MNT/MNS dalles through a WMS
#' `GetMap` request (`.../wms-r?...&FORMAT=image/geotiff&...&FILENAME=LHD_...tif`),
#' not a static file. `basename()` on such a URL returns query-string
#' junk (`geotiff&...&CRS=EPSG:2154&BBOX=...&FILENAME=...tif`) carrying `:` and
#' `,`, which are illegal in Windows filenames - so the download write
#' fails and every tile is reported missing even though the dalle exists.
#' We therefore prefer the canonical name carried by the `FILENAME=`
#' query parameter, fall back to a clean basename (static-file URLs, e.g.
#' raw COPC point clouds), then to a generated name, and finally strip any
#' character that is illegal on Windows.
#'
#' @param urls Character vector of download URLs.
#' @param file_ext Character. Expected file extension (e.g. ".tif").
#' @return Character vector of safe filenames.
#' @noRd
extract_tile_names <- function(urls, file_ext) {
  # Ensure urls is a character vector (WFS GeoJSON parsing may return a list)
  urls <- as.character(urls)
  ext_rx <- gsub("\\.", "\\\\.", file_ext)

  vapply(seq_along(urls), function(i) {
    u <- urls[i]
    nm <- NA_character_

    # 1) Canonical tile name from the WMS GetMap FILENAME= query param.
    m <- regmatches(u, regexpr("[?&][Ff][Ii][Ll][Ee][Nn][Aa][Mm][Ee]=[^&]+", u))
    if (length(m) == 1L && nzchar(m)) {
      nm <- utils::URLdecode(sub("^[?&][^=]+=", "", m))
    }

    # 2) Clean basename - only when it has no leftover URL separators.
    if (is.na(nm) || !nzchar(nm)) {
      bn <- basename(u)
      if (grepl(ext_rx, bn) && !grepl("[?&=:,]", bn)) {
        nm <- bn
      }
    }

    # 3) Generated fallback.
    if (is.na(nm) || !nzchar(nm)) {
      nm <- paste0("tile_", i, file_ext)
    }

    # Final guard: neutralise characters illegal on Windows / awkward on disk.
    nm <- gsub("[<>:\"/\\\\|?*&=,]", "_", nm)
    if (!grepl(ext_rx, nm)) {
      nm <- paste0(nm, file_ext)
    }
    nm
  }, character(1))
}


#' Download a single LiDAR tile with retry
#'
#' @param url Character. Download URL.
#' @param dest_file Character. Destination file path.
#' @return dest_file on success, NULL on failure.
#' @noRd
download_lidar_tile <- function(url, dest_file) {
  max_retries <- 3

  for (attempt in seq_len(max_retries)) {
    tryCatch({
      # Ecrit dans `.part` puis renomme : un worker tue en plein transfert
      # laissait une tuile tronquee que la boucle (file.exists) reutilisait
      # ensuite indefiniment.
      part <- paste0(dest_file, ".part")
      resp <- httr2::request(url) |>
        httr2::req_timeout(300) |>
        httr2::req_error(is_error = function(resp) FALSE) |>
        httr2::req_perform(path = part)

      if (httr2::resp_status(resp) == 200 && file.exists(part) &&
          file.size(part) > 100 && isTRUE(file.rename(part, dest_file))) {
        return(dest_file)
      }

      # Clean up failed download
      if (file.exists(part)) unlink(part)

      if (attempt < max_retries) {
        Sys.sleep(2^attempt)  # Exponential backoff
      }
    }, error = function(e) {
      if (file.exists(paste0(dest_file, ".part"))) unlink(paste0(dest_file, ".part"))
      if (attempt < max_retries) {
        Sys.sleep(2^attempt)
      }
    })
  }

  NULL
}


#' Mosaic multiple LiDAR raster tiles into one
#'
#' @param tile_files Character vector of tile file paths.
#' @param output_file Character. Path for the mosaic output.
#' @return SpatRaster, or NULL on failure.
#' @noRd
mosaic_lidar_tiles <- function(tile_files, output_file) {
  tryCatch({
    # LiDAR HD IGN est en EPSG:2154 par definition ; on stampe l'autorite si le
    # WKT source est degenere (describe$code NA) pour ne pas propager un CRS
    # " sans code " dans le cache mosaique (spec 027, hygiene CRS a la source).
    .stamp_2154 <- function(r) {
      if (is.na(terra::crs(r, describe = TRUE)$code)) terra::crs(r) <- "EPSG:2154"
      r
    }
    if (length(tile_files) == 1) {
      # Single tile - just copy/load
      rast <- .stamp_2154(terra::rast(tile_files[1]))
      .write_raster_atomic(rast, output_file)
      return(terra::rast(output_file))
    }

    # Load all tiles
    rast_list <- lapply(tile_files, function(f) {
      tryCatch(terra::rast(f), error = function(e) NULL)
    })
    rast_list <- Filter(Negate(is.null), rast_list)

    if (length(rast_list) == 0) {
      return(NULL)
    }

    if (length(rast_list) == 1) {
      rast <- rast_list[[1]]
    } else {
      # Create a SpatRasterCollection and mosaic
      src <- terra::sprc(rast_list)
      rast <- terra::mosaic(src, fun = "mean")
    }

    rast <- .stamp_2154(rast)
    .write_raster_atomic(rast, output_file)
    cli::cli_alert_success("Created LiDAR mosaic ({length(tile_files)} tiles)")
    terra::rast(output_file)

  }, error = function(e) {
    cli::cli_warn("Failed to mosaic LiDAR tiles: {e$message}")
    # NULL, et non la premiere tuile seule : une tuile presentee comme la
    # mosaique donnait des indicateurs NA sur tout le reste de l'emprise.
    NULL
  })
}


#' Compute all indicators
#'
#' @description
#' Computes all requested indicators on the parcels.
#' Supports incremental computation and resume from previous state.
#'
#' @param parcels sf object. Parcels to compute indicators for.
#' @param layers nemeton_layers object. Data layers.
#' @param indicators Character vector. Indicators to compute.
#' @param progress_callback Function. Progress callback.
#' @param project_id Character. Project ID for incremental saving.
#'
#' @return sf object with computed indicator values.
#'
#' @noRd
compute_all_indicators <- function(parcels,
                                   layers,
                                   indicators,
                                   progress_callback = NULL,
                                   project_id = NULL,
                                   reprendre = TRUE) {

  # Load existing results if available (for resume)
  existing_results <- NULL
  computed_indicators <- character(0)

  # `reprendre = FALSE` (mission 165, " Forcer " ou entrees changees) : tous
  # les indicateurs sont recalcules, y compris ceux deja remplis ; la reprise
  # ne sert qu'a une relance sans changement d'entrees (apres un echec).
  if (!is.null(project_id) && isTRUE(reprendre)) {
    existing_results <- load_indicators(project_id)
    if (!is.null(existing_results)) {
      # Find which indicators are already computed
      # Skip indicators that are all NA or all zero (likely failed previous computation)
      available_cols <- intersect(names(existing_results), indicators)
      for (col in available_cols) {
        vals <- existing_results[[col]]
        has_data <- !all(is.na(vals))
        all_zero <- has_data && all(vals == 0, na.rm = TRUE)
        if (has_data && !all_zero) {
          computed_indicators <- c(computed_indicators, col)
        } else if (all_zero) {
          cli::cli_alert_info(
            "Indicator {col} has all-zero values, will recompute"
          )
        }
      }

      if (length(computed_indicators) > 0) {
        cli::cli_alert_info(
          "Found {length(computed_indicators)} already computed indicator(s), skipping..."
        )
      }
    }
  }

  # Start with existing results or parcels.
  # When resuming from a parquet snapshot, existing_results is a plain
  # data.frame (arrow::read_parquet drops the sf class). Re-attach the
  # live geometry from `parcels` so subsequent calls to
  # save_indicators_incremental() can extract geometry_wkt cleanly and
  # do not emit the "Results is not an sf object" warning.
  if (!is.null(existing_results) && nrow(existing_results) == nrow(parcels)) {
    if (!inherits(existing_results, "sf")) {
      existing_results$geometry_wkt <- NULL  # dropped - rebuilt below
      existing_results[[attr(parcels, "sf_column") %||% "geometry"]] <-
        sf::st_geometry(parcels)
      existing_results <- sf::st_as_sf(
        existing_results,
        sf_column_name = attr(parcels, "sf_column") %||% "geometry",
        crs = sf::st_crs(parcels)
      )
    }
    results <- existing_results
  } else {
    results <- parcels
  }

  # Un P2 / E1 calcule sous un autre mode de production (CHM vs IFN, stock vs
  # flux, autre taux) ne se reprend pas : il se recalcule (spec 054).
  prod_cfg <- layers$production_ifn %||% project_production_ifn_params(NULL)
  if (!is.null(existing_results) && length(computed_indicators) > 0) {
    stale <- .production_mode_stale(existing_results, computed_indicators,
                                    prod_cfg)
    if (length(stale) > 0) {
      cli::cli_alert_info(
        "Production mode changed, recomputing: {paste(stale, collapse = ', ')}")
      computed_indicators <- setdiff(computed_indicators, stale)
    }
  }

  # Un B4 / L3 / N5 calcule sous un autre etat AlphaEarth (source activee ou
  # coupee, autre annee) ne se reprend pas : sans cela, activer la source sur un
  # projet deja calcule laisserait B4 / L3 sur leur ancienne methode (mission 080).
  aef_etat <- .aef_etat_courant(layers)
  if (!is.null(project_id) && length(computed_indicators) > 0) {
    perimes <- .aef_stale(project_id, computed_indicators, aef_etat)
    if (length(perimes) > 0) {
      cli::cli_alert_info(
        "AlphaEarth state changed, recomputing: {paste(perimes, collapse = ', ')}")
      computed_indicators <- setdiff(computed_indicators, perimes)
    }
  }

  # Filter out already computed indicators
  indicators_to_compute <- setdiff(indicators, computed_indicators)
  n_indicators <- length(indicators)
  n_to_compute <- length(indicators_to_compute)

  # BD Foret enrichment (species/age) for the Production family and E1.
  # In CHM mode (Theia FORMSpoT / LiDAR HD / Open-Canopy) the nemeton
  # functions indicateur_p1_volume / p2_station / p3_qualite_bois /
  # e1_bois_energie derive volume from canopy height and need a
  # `species` column (and `age` for P2) to pick the right allometric
  # model. These are filled from BD Foret V2 via
  # nemeton::enrich_parcels_bdforet. We enrich once up-front rather
  # than inside compute_single_indicator because the enrichment does
  # a spatial intersection that is not cheap.
  # T4 (spec 068) y lit aussi l'essence dominante (code IFN ESPAR).
  needs_bdforet_enrich <-
    length(intersect(c(CHM_REQUIRED_INDICATORS, "indicateur_t4_vitalite"),
                     indicators_to_compute)) > 0 &&
    !all(c("species", "age") %in% names(parcels))
  if (needs_bdforet_enrich) {
    bd <- resolve_vector_layer(layers, "bdforet")
    if (!is.null(bd) && nrow(bd) > 0) {
      enriched <- tryCatch(
        nemeton::enrich_parcels_bdforet(parcels, bd),
        error = function(e) {
          cli::cli_warn("BD For\u00eat enrichment failed: {e$message}")
          NULL
        }
      )
      if (!is.null(enriched)) {
        if (!"species" %in% names(parcels)) parcels$species <- enriched$species
        if (!"age" %in% names(parcels))     parcels$age     <- enriched$age
        n_ok <- sum(!is.na(parcels$species))
        cli::cli_alert_info(
          "BD For\u00eat enrichment: species/age set on {n_ok}/{nrow(parcels)} UGF for Production indicators"
        )
      }
    } else {
      cli::cli_alert_info("Skipping BD For\u00eat enrichment: layer not available")
    }
  }

  # L'essence / l'age BD Foret poses sur `parcels` par l'enrichissement
  # ci-dessus doivent suivre dans `results` (pris AVANT l'enrichissement, ou
  # repris du parquet sans ces colonnes) : sinon ils sont perdus a
  # l'enregistrement et P4 / la fenetre des prix ne trouvent aucune essence.
  results <- .reporter_enrichissement_bdforet(results, parcels)

  # Initialize counters (include already completed)
  completed <- length(computed_indicators)
  failed <- 0
  errors <- list()

  # Initialize status
  status <- stats::setNames(rep("pending", n_indicators), indicators)
  status[computed_indicators] <- "completed"

  # Report initial progress
  if (!is.null(progress_callback)) {
    progress_callback(list(
      completed = completed,
      failed = failed,
      total = n_indicators,
      current = if (n_to_compute > 0) "resuming" else "complete",
      status = status,
      errors = errors,
      skipped = length(computed_indicators)
    ))
  }

  # Compute remaining indicators
  for (ind in indicators_to_compute) {
    # Check for cancellation before each indicator
    if (!is.null(project_id) && is_cancelled(project_id)) {
      cli::cli_alert_warning("Computation cancelled by user")
      break
    }

    # Cle de l'indicateur NMT pour la traduction
    indicator_key <- ind

    if (!is.null(progress_callback)) {
      progress_callback(list(
        completed = completed,
        failed = failed,
        total = n_indicators,
        current = paste0("compute:", indicator_key),
        indicator_key = indicator_key,
        status = status,
        errors = errors
      ))
    }

    status[ind] <- "running"

    tryCatch({
      # Compute indicator
      values <- compute_single_indicator(
        ind, .units_for_indicator(ind, parcels, results, prod_cfg), layers)

      # La cause d'un NA voyage en attribut depuis compute_single_indicator() :
      # on la materialise en colonne `.<code>_status` AVANT de depouiller les
      # attributs. Prefixee et textuelle, elle traverse le parquet jusqu'a l'UI
      # sans etre prise pour un indicateur.
      st_name <- attr(values, "nemeton_status_name")
      st_vals <- attr(values, "nemeton_status")

      # Add to results (raw values - normalization happens at family aggregation)
      results[[ind]] <- as.numeric(values)
      # Le statut d'un calcul precedent ne survit pas a celui-ci : un P2 passe
      # du mode CHM (`p2_status = "indice_station_m"`) au mode IFN, qui n'a
      # pas de statut, serait sinon normalise avec le plafond en metres
      # (nemeton >= 0.207.0, ecart n. 17).
      old_st <- .indicator_status_col(ind)
      if (!is.null(old_st)) results[[old_st]] <- NULL
      if (!is.null(st_name) && !is.null(st_vals) &&
          length(st_vals) == nrow(results)) {
        results[[paste0(".", st_name)]] <- st_vals
      }
      # Colonnes annexes (P2_rse, P2_provenance, E1_mode... spec 054) : celles
      # d'un calcul precedent sous un autre mode sont retirees avant d'ecrire
      # les nouvelles, sinon un P2 repasse en CHM garderait une RSE IFN.
      results <- .write_production_annex(results, ind, values, prod_cfg)
      status[ind] <- "completed"
      completed <- completed + 1

      # Incremental save after each successful computation
      if (!is.null(project_id)) {
        save_indicators_incremental(project_id, results, ind)
      }

    }, error = function(e) {
      status[ind] <<- "error"
      failed <<- failed + 1
      errors <<- c(errors, list(list(
        indicator = ind,
        message = e$message,
        time = Sys.time()
      )))

      # Set NA for failed indicators
      results[[ind]] <<- rep(NA_real_, nrow(results))
      results <<- .write_production_annex(results, ind, NULL, prod_cfg)

      cli::cli_warn("Failed to compute {ind}: {e$message}")
    })
  }

  if (!is.null(progress_callback)) {
    progress_callback(list(
      completed = completed,
      failed = failed,
      total = n_indicators,
      current = "complete",
      status = status,
      errors = errors
    ))
  }

  # Summary of what failed - helps diagnose UGF-column compatibility
  # issues with nemeton indicator functions.
  if (failed > 0) {
    cli::cli_h2("R\u00e9capitulatif des \u00e9checs de calcul ({failed}/{n_indicators} indicateur{?s})")
    for (err in errors) {
      cli::cli_alert_danger("{err$indicator} : {err$message}")
    }
  }

  # L'etat AlphaEarth du calcul n'est note qu'une fois B4 / L3 / N5 refaits :
  # un calcul arrete ou interrompu laisse l'ancien etat, et le suivant les
  # recalcule encore.
  if (!is.null(project_id) && !is_cancelled(project_id)) {
    .aef_etat_ecrire(project_id, aef_etat)
  }

  # Marquer les sources de donnees disponibles pour detect_ndp()
  results <- set_ndp_attributes(results, layers)

  results
}


#' Carry the core's status column alongside the indicator value
#'
#' @description
#' Source-conditioned indicators return, next to their value, a
#' `<code>_status` column that **names** why the value is `NA` (`a5_status`,
#' spec 032; `r5_status`, spec 008). `nemeton::extract_indicator_value()`
#' returns only the value, so the cause was lost here - and an indicator that is
#' empty because the source does not cover the area looked exactly like one that
#' is empty because the fetch broke.
#'
#' The cause travels as an attribute up to `compute_all_indicators()`, which
#' turns it into a dot-prefixed column. An attribute rather than a second return
#' value keeps every other caller of this function unchanged.
#'
#' @param vals Numeric vector from `extract_indicator_value()`.
#' @param result The sf / data.frame the core indicator returned.
#'
#' @return `vals`, possibly carrying `nemeton_status` / `nemeton_status_name`.
#'
#' @noRd
.capture_status_attr <- function(vals, result) {
  status_col <- grep("^[a-z][0-9]+_status$", names(result), value = TRUE)

  # Une seule colonne de statut attendue ; deux voudrait dire que la convention
  # a change, et deviner laquelle serait pire que de ne rien transporter.
  if (length(status_col) == 1L &&
      length(result[[status_col]]) == length(vals)) {
    attr(vals, "nemeton_status") <- as.character(result[[status_col]])
    attr(vals, "nemeton_status_name") <- status_col
  }

  vals
}


#' Compute single indicator
#'
#' @description
#' Computes a single indicator. Dispatches to appropriate function.
#'
#' @param indicator Character. Indicator name.
#' @param parcels sf object. Parcels.
#' @param layers nemeton_layers object. Data layers.
#'
#' @return Numeric vector of indicator values.
#'
#' @noRd
compute_single_indicator <- function(indicator, parcels, layers) {
  # Utiliser directement le nom NMT comme nom de fonction (ex: indicateur_c1_biomasse)
  func_name <- indicator

  if (exists(func_name, mode = "function")) {
    func <- get(func_name, mode = "function")

    # Get function's formal arguments
    func_args <- names(formals(func))

    # Build argument list based on what the function accepts
    args <- list()

    # units/parcels parameter (required)
    if ("units" %in% func_args) {
      args$units <- parcels
    } else if ("parcels" %in% func_args) {
      args$parcels <- parcels
    }

    # layers parameter (optional - only pass if function accepts it)
    if ("layers" %in% func_args) {
      args$layers <- .layers_mnh_depuis_chm(indicator, layers)
    }

    # Extract specific layers from nemeton_layers structure
    # Rasters are in layers$rasters, vectors in layers$vectors
    if ("dem" %in% func_args) {
      dem <- resolve_raster_layer(layers, "dem")
      if (is.null(dem)) dem <- resolve_raster_layer(layers, "elevation")
      if (!is.null(dem)) args$dem <- dem
    }
    if ("ndvi" %in% func_args) {
      ndvi <- resolve_raster_layer(layers, "ndvi")
      if (!is.null(ndvi)) args$ndvi <- ndvi
    }
    if ("land_cover" %in% func_args) {
      lc <- resolve_raster_layer(layers, "landcover")
      if (is.null(lc)) lc <- resolve_raster_layer(layers, "forest_cover")
      if (!is.null(lc)) args$land_cover <- lc
    }
    if ("protected_areas" %in% func_args) {
      pa <- resolve_vector_layer(layers, "protected_areas")
      if (!is.null(pa)) args$protected_areas <- pa
    }
    if ("roads" %in% func_args) {
      roads <- resolve_vector_layer(layers, "roads")
      if (!is.null(roads)) args$roads <- roads
    }
    if ("buildings" %in% func_args) {
      buildings <- resolve_vector_layer(layers, "buildings")
      if (!is.null(buildings)) args$buildings <- buildings
    }
    if ("bdforet" %in% func_args) {
      bd <- resolve_vector_layer(layers, "bdforet")
      if (!is.null(bd)) args$bdforet <- bd
    }
    # Foret ancienne (spec 031) -> N2 continuite. The sf mask is built once
    # up-front in start_computation() from the user-provided historical source
    # (build_foret_ancienne_layer) and staged in layers$vectors$foret_ancienne.
    # When absent, indicateur_n2_continuite falls back to its bdforet-only /
    # default behaviour - no regression.
    if ("foret_ancienne" %in% func_args) {
      fa <- resolve_vector_layer(layers, "foret_ancienne")
      if (!is.null(fa)) args$foret_ancienne <- fa
    }
    # Coupes rases (spec 030) -> T3. The two SUFOSAT rasters (dates + proba)
    # and the user's window_years / min_proba are staged in layers$sufosat by
    # start_computation() when the source is enabled. Absent (source disabled
    # or Theia fetch failed) -> sufosat_dates stays NULL and
    # indicateur_t3_coupes_rases returns NA per unit - no regression, no
    # re-inversion (the core inverts T3 in normalize_indicator).
    if ("sufosat_dates" %in% func_args && !is.null(layers$sufosat)) {
      args$sufosat_dates <- layers$sufosat$dates
    }
    if ("sufosat_proba" %in% func_args && !is.null(layers$sufosat)) {
      args$sufosat_proba <- layers$sufosat$proba
    }
    if ("window_years" %in% func_args && !is.null(layers$sufosat$window_years)) {
      args$window_years <- layers$sufosat$window_years
    }
    if ("min_proba" %in% func_args && !is.null(layers$sufosat$min_proba)) {
      args$min_proba <- layers$sufosat$min_proba
    }
    # Sans ce relais, `reference_year` reste NULL cote coeur et la fenetre se
    # rancre sur la derniere coupe detectee au lieu de l'annee courante
    # (cf. le commentaire de start_computation()).
    if ("reference_year" %in% func_args &&
        !is.null(layers$sufosat$reference_year)) {
      args$reference_year <- layers$sufosat$reference_year
    }

    # Rafraichissement urbain (spec 032) -> A5. La LST Theia est stagee dans
    # layers$rasters$lst par start_computation() quand la source est activee.
    # Absente (source desactivee, Theia non configure, ou projet hors couverture
    # urbaine) -> lst reste NULL et indicateur_a5_rafraichissement renvoie NA par
    # unite. A5 est a sens direct : aucune inversion cote app. buffer_m (rayon de
    # l'anneau de reference) est propage s'il a ete saisi ; sinon defaut coeur.
    if ("lst" %in% func_args) {
      lst <- resolve_raster_layer(layers, "lst")
      if (!is.null(lst)) args$lst <- lst
    }
    # Serie FORMS-T (spec 060) -> T2, stagee dans layers$rasters$forms_t par
    # start_computation(). Absente -> T2 = NA.
    if ("forms_t" %in% func_args) {
      ft <- resolve_raster_layer(layers, "forms_t")
      if (!is.null(ft)) args$forms_t <- ft
    }
    # Embedding de modele de fondation (spec 064) -> N5, B4, L3 : couche
    # `aef_embedding` posee par .aef_etape(). Absente -> rien n'est passe et le
    # coeur garde son comportement (N5 `skipped_no_embedding`, B4/L3 sans
    # embedding).
    # Ceinture : cet argument est REDONDANT avec `layers$rasters$aef_embedding`,
    # que le coeur lit lui-meme quand `embedding = NULL` (il recoit `layers`).
    # On le passe explicitement pour ne pas dependre de cette lecture implicite.
    if ("embedding" %in% func_args) {
      emb <- resolve_raster_layer(layers, "aef_embedding")
      if (!is.null(emb)) args$embedding <- emb
    }
    if ("buffer_m" %in% func_args && !is.null(layers$lst_buffer_m)) {
      args$buffer_m <- layers$lst_buffer_m
    }

    # Canopy Height Model. Routed to every nemeton indicator that
    # accepts a `chm` argument: P1 volume, P2 site index, P3 timber
    # quality, E1 wood energy, C1 biomass, B2 structure. The raster is
    # produced upstream (Theia FORMSpoT / LiDAR HD / Open-Canopy) and
    # staged in `layers$rasters$chm` by download_layers_for_parcels().
    #
    # For the four CHM-required indicators (P1/P2/P3/E1), a missing
    # CHM means the nemeton function would fall back to inventory mode
    # and fail with a cryptic "Missing required fields" error. We stop
    # early here with an explicit, translatable message instead - the
    # other indicators of the run are unaffected.
    # Spec 054 : P2 en mode IFN (`source = "ifn_fh"`) et E1 en mode flux
    # (`production_field = "P2"`) n'ont pas besoin de CHM - ce sont justement
    # les reponses au cas NDP 0 sans CHM. Le CHM ne leur est donc ni transmis
    # ni exige. E1 trouve P2 / P2_provenance dans ses `units`
    # (cf. .units_for_indicator()).
    ifn_mode <- .production_ifn_mode(indicator, layers$production_ifn)
    if (ifn_mode && identical(indicator, "indicateur_p2_station")) {
      args$source <- "ifn_fh"
      args$ser_field <- "ser"
    }
    if (ifn_mode && identical(indicator, "indicateur_e1_bois_energie")) {
      args$production_field <- "P2"
      args$taux_mobilisation <- layers$production_ifn$taux_mobilisation
    }

    if ("chm" %in% func_args && !ifn_mode) {
      chm <- resolve_raster_layer(layers, "chm")
      if (!is.null(chm)) {
        args$chm <- chm
      } else if (indicator %in% CHM_REQUIRED_INDICATORS) {
        stop(.compute_chm_required_message(), call. = FALSE)
      }
    }
    if ("pct_masked" %in% func_args && !is.null(layers$chm_pct_masked)) {
      args$pct_masked <- layers$chm_pct_masked
    }

    # Tree species column name. In CHM mode P1, P3 and E1 need to know
    # which `units` column carries the dominant species so they pick
    # the right allometric model. The `species` column is filled
    # upstream by nemeton::enrich_parcels_bdforet() in
    # compute_all_indicators().
    if ("species_field" %in% func_args && "species" %in% names(parcels)) {
      args$species_field <- "species"
    }

    # Stand age column name. In CHM mode P2 (site index) switches to
    # the height/age model and needs the `age` column, also filled by
    # enrich_parcels_bdforet().
    if ("age_field" %in% func_args && "age" %in% names(parcels)) {
      args$age_field <- "age"
    }

    # Theia-derived rasters forwarded to the indicators that accept
    # them (nemeton v0.40.0): FAPAR -> C2, snow days / soil moisture
    # -> R3. Loaded upstream by download_theia_layers(). All optional:
    # a missing layer leaves the indicator on its legacy data path.
    if ("fapar" %in% func_args) {
      fapar <- resolve_raster_layer(layers, "fapar")
      if (!is.null(fapar)) args$fapar <- fapar
    }
    if ("snow" %in% func_args) {
      snow <- resolve_raster_layer(layers, "snow")
      if (!is.null(snow)) args$snow <- snow
    }
    if ("soil_moisture" %in% func_args) {
      sm <- resolve_raster_layer(layers, "soil_moisture")
      if (!is.null(sm)) args$soil_moisture <- sm
    }

    # Spectral diversity (biodivMapR) forwarded to B4 (alpha / Shannon)
    # and L3 (beta / Bray-Curtis) - nemeton >= 0.110.0, spec 028. The
    # object is produced ONCE per run by compute_spectral_diversity()
    # over a Sentinel-2 reflectance cube and staged in `layers$spectral`
    # (see build_spectral_diversity()). Same name-resolved injection as
    # `fapar`/`snow`: when absent, B4/L3 fall back to NA (both nemeton
    # functions accept `spectral = NULL`). Assembling the S2 reflectance
    # cube is a follow-up (spec 028 P2/P3); until then `layers$spectral`
    # is NULL and the two indicators surface as not-yet-available.
    if ("spectral" %in% func_args && !is.null(layers$spectral)) {
      args$spectral <- layers$spectral
    }

    # S3 population: hand over the INSEE grid. Same name-resolved injection as
    # `spectral` above - and the ONLY thing that makes S3 a measurement. The
    # core's dispatcher filters arguments on the target's formals, and
    # `indicateur_s3_population()` declares `population_grid` but neither
    # `layers` nor `...`: without this line the grid never reaches it and S3 is
    # NA everywhere, silently (nemeton >= 0.189.0, brief du 2026-08-26).
    # La grille vit dans `layers$vectors$population` (comme les autres couches
    # vectorielles) : `layers$population` n'existe pas et valait toujours NULL
    # (mission 290) - d'ou un S3 NA sur tous les projets.
    if ("population_grid" %in% func_args) {
      pop <- resolve_vector_layer(layers, "population")
      if (!is.null(pop)) args$population_grid <- pop
    }

    # F1 soil fertility: opt into the absolute SoilGrids CEC path
    # (nemeton::cec_to_fertility_score - scores comparable across
    # projects) instead of the legacy min-max "layer" mode. nemeton
    # fetches SoilGrids itself via load_raster_source(), so no
    # layer needs to be staged in `layers$rasters$soil`.
    if (identical(indicator, "indicateur_f1_fertilite") &&
        "source" %in% func_args) {
      args$source <- "soilgrids"
    }

    # B5 stratification verticale (spec 067) -> `nuage` : le DOSSIER des dalles
    # du projet, lu dalle par dalle par le coeur (lidR). Les dalles brutes de
    # l'IGN portent des altitudes, d'ou `normaliser = TRUE`. Sans dossier, rien
    # n'est passe : le coeur rend NA et `skipped_no_lidar`.
    if ("nuage" %in% func_args && !is.null(layers$lidar_nuage_dir)) {
      args$nuage <- layers$lidar_nuage_dir
      if ("normaliser" %in% func_args) args$normaliser <- TRUE
    }

    # Call function with appropriate arguments
    result <- do.call(func, args)

    # Extract the indicator value from result. The naming convention
    # (family short code P1/R1/... -> value column) lives in ONE place,
    # nemeton::extract_indicator_value(), shared with the core dispatcher
    # so the two can never drift (nemeton >= 0.108.0). `exclude` passes the
    # pre-existing parcel columns so a freshly added value column wins.
    if (inherits(result, "sf") || inherits(result, "data.frame")) {
      vals <- nemeton::extract_indicator_value(
        result, indicator, exclude = names(parcels))

      vals <- .capture_status_attr(vals, result)
      vals <- .capture_annex_attr(vals, result, indicator)

      if (identical(indicator, "indicateur_c2_ndvi") &&
          is.null(attr(vals, "nemeton_status_name"))) {
        vals <- .c2_apply_provenance(vals, layers$ndvi_provenance)
      }
      vals <- .cause_sans_age(vals, indicator, parcels, layers,
                              ifn_mode = isTRUE(ifn_mode))
      vals <- .cause_sans_raster(vals, indicator, func_args, args)

      return(vals)
    }

    # If result is a vector, return it directly
    if (is.numeric(result) && length(result) == nrow(parcels)) {
      return(result)
    }

    # Return as-is and hope for the best
    return(result)
  }

  # Indicateur inconnu du coeur (slug renomme, coeur trop ancien) : une
  # ERREUR, que la boucle de calcul transforme en NA avec sa cause. Ce repli
  # renvoyait `runif(0, 100)`, sauvegarde et affiche comme une valeur reelle.
  stop(sprintf("Indicator %s is unknown to the installed nemeton core.", indicator),
       call. = FALSE)
}


#' Folder of the project's LiDAR point cloud, when it holds tiles
#'
#' @description
#' `<project>/cache/layers/lidar_nuage` is where the LiDAR HD COPC tiles are
#' cached. B5 reads the folder itself; this only says whether it is worth
#' passing (at least one non-trivial `.laz` / `.las`). A tile of a few bytes is
#' a failed download, not a cloud.
#'
#' @param project_path Character. Project directory.
#'
#' @return The folder path, or `NULL` (no folder, no tile).
#'
#' @noRd
.b5_dossier_nuage <- function(project_path) {
  if (is.null(project_path) || !nzchar(project_path)) return(NULL)
  dossier <- file.path(project_path, "cache", "layers", "lidar_nuage")
  if (!dir.exists(dossier)) return(NULL)
  dalles <- list.files(dossier, pattern = "\\.la[sz]$", full.names = TRUE,
                       ignore.case = TRUE)
  dalles <- dalles[file.info(dalles)$size > 1024]
  if (length(dalles) == 0L) return(NULL)
  dossier
}


#' Expose the retained CHM as `lidar_mnh` to the indicators that read it
#'
#' @description
#' R4 reads its vulnerability from `resolve_raster_layer(layers, "lidar_mnh")`,
#' a slot filled only by the published LiDAR HD mosaic. With a CHM from lasR,
#' Theia or Open-Canopy, R4 was NA everywhere although C1 and P1 used that CHM
#' (brief du 2026-10-09). The retained CHM is handed to R4 under that name, in
#' a copy of `layers` only: the NDP (`has_lidar_hd`) and the C1 status keep
#' reading the real `lidar_mnh` slot.
#'
#' @param indicator Indicator name.
#' @param layers `nemeton_layers`.
#' @return `layers`, possibly with `rasters$lidar_mnh` set to the CHM.
#' @noRd
.layers_mnh_depuis_chm <- function(indicator, layers) {
  if (!identical(indicator, "indicateur_r4_abroutissement") ||
      is.null(layers$rasters$chm) || !is.null(layers$rasters$lidar_mnh)) {
    return(layers)
  }
  layers$rasters$lidar_mnh <- layers$rasters$chm
  cli::cli_alert_info(
    "R4: CHM ({layers$chm_source %||% 'unknown'}) used as canopy height model")
  layers
}


#' Name the cause of a P2 / C1 computed without a real stand age
#'
#' @description
#' Since nemeton 1.0.0 (spec 056), `enrich_parcels_bdforet()` no longer
#' invents an age (60 years) nor a density: BD Foret does not carry them. In
#' CHM mode P2 (site index from height and age) is then NA everywhere, and C1
#' falls back on the NDVI proxy unless a LiDAR canopy model is available. The
#' core ships no status for those two cases; the app knows both conditions and
#' names them, so the family view explains the value instead of showing a bare
#' gap or an unqualified figure.
#'
#' @param vals Indicator values (may carry `nemeton_status` attributes).
#' @param indicator Indicator name.
#' @param parcels Units passed to the core.
#' @param layers `nemeton_layers`.
#' @param ifn_mode Logical. P2 computed in IFN mode (no age involved).
#' @return `vals`, possibly with a `p2_status = "sans_age"` or
#'   `c1_status = "ndvi_sans_age"` attribute.
#' @noRd
.cause_sans_age <- function(vals, indicator, parcels, layers, ifn_mode = FALSE) {
  n <- length(vals)
  sans_age <- !"age" %in% names(parcels) || all(is.na(parcels$age))
  if (!sans_age || n == 0L) return(vals)
  statut_vide <- is.null(attr(vals, "nemeton_status")) ||
    all(is.na(attr(vals, "nemeton_status")))
  if (identical(indicator, "indicateur_p2_station") && !isTRUE(ifn_mode) &&
      all(is.na(vals)) && statut_vide) {
    attr(vals, "nemeton_status") <- rep("sans_age", n)
    attr(vals, "nemeton_status_name") <- "p2_status"
    # Le coeur journalise « Calculated P2 ... via CHM » meme quand toutes les
    # valeurs sont NA : le journal dit ici pourquoi (brief du 2026-10-09).
    cli::cli_alert_warning(
      "P2: NA on every unit, stand age unknown (BD For\u00eat has none); enter an age or switch P2 to IFN mode")
  } else if (identical(indicator, "indicateur_c1_biomasse") && statut_vide &&
             any(!is.na(vals)) &&
             is.null(tryCatch(resolve_raster_layer(layers, "lidar_mnh"),
                              error = function(e) NULL))) {
    attr(vals, "nemeton_status") <- rep("ndvi_sans_age", n)
    attr(vals, "nemeton_status_name") <- "c1_status"
  }
  vals
}


#' Name the cause of an indicator left empty for lack of a raster
#'
#' @description
#' An indicator that takes a `chm` or `dem` argument and comes back all `NA`
#' while that raster was not available gets a `<code>_status` of `sans_chm`
#' or `sans_mnt`, so the views can say why the cell is empty instead of
#' reading "completed" with no value (brief 2026-10-09, dalles LiDAR vides).
#' A status already set by the core or by [.cause_sans_age()] is kept.
#'
#' @param vals Indicator values (may carry `nemeton_status` attributes).
#' @param indicator Indicator name.
#' @param func_args Formal argument names of the core function.
#' @param args Arguments actually passed to it.
#' @return `vals`, possibly with a `sans_chm` / `sans_mnt` status.
#' @noRd
.cause_sans_raster <- function(vals, indicator, func_args, args) {
  n <- length(vals)
  if (n == 0L || !all(is.na(vals))) return(vals)
  statut_vide <- is.null(attr(vals, "nemeton_status")) ||
    all(is.na(attr(vals, "nemeton_status")))
  if (!statut_vide) return(vals)
  code <- regmatches(indicator, regexec("^indicateur_([a-z][0-9]+)_", indicator))[[1]]
  if (length(code) < 2L) return(vals)
  statut <- if ("chm" %in% func_args && is.null(args$chm)) {
    "sans_chm"
  } else if ("dem" %in% func_args && is.null(args$dem)) {
    "sans_mnt"
  }
  if (is.null(statut)) return(vals)
  attr(vals, "nemeton_status") <- rep(statut, n)
  attr(vals, "nemeton_status_name") <- paste0(code[2], "_status")
  vals
}


#' Save indicators incrementally
#'
#' @description
#' Saves indicators after each successful computation.
#' Uses a lightweight approach to avoid overhead.
#'
#' @param project_id Character. Project ID.
#' @param results sf object. Current results.
#' @param indicator Character. Name of just-computed indicator.
#'
#' @return Logical. TRUE if successful.
#'
#' @noRd
save_indicators_incremental <- function(project_id, results, indicator) {
  project_path <- get_project_path(project_id)
  if (is.null(project_path)) {
    return(FALSE)
  }

  # Save to temporary incremental file
  results_path <- file.path(project_path, "data", "indicators.parquet")
  progress_path <- file.path(project_path, "data", "compute_progress.json")

  tryCatch({
    if (!requireNamespace("arrow", quietly = TRUE)) {
      return(FALSE)
    }

    # Convert sf to data.frame with WKT geometry
    results_df <- results

    # Check if results is an sf object before extracting geometry
    if (inherits(results, "sf")) {
      results_df$geometry_wkt <- sf::st_as_text(sf::st_geometry(results))
      results_df <- sf::st_drop_geometry(results_df)
    } else if (is.data.frame(results)) {
      # Already a data.frame, check if geometry_wkt exists
      if (!"geometry_wkt" %in% names(results_df)) {
        cli::cli_warn("Results is not an sf object, geometry may be missing")
      }
    } else {
      cli::cli_warn("Unexpected results type: {class(results)[1]}")
      return(FALSE)
    }

    # Brut ET normalise, comme l'enregistrement final (save_indicators()).
    results_df <- .add_normalized_indicators(results_df, quiet = TRUE)

    # Write parquet via temp file to avoid Windows memory-mapped file lock
    tmp_path <- paste0(results_path, ".tmp")
    arrow::write_parquet(results_df, tmp_path)
    if (file.exists(results_path)) file.remove(results_path)
    file.rename(tmp_path, results_path)

    # Update progress tracking file
    progress <- list(
      last_indicator = indicator,
      last_saved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      computed_indicators = names(results)[
        vapply(names(results), function(col) {
          # A5 LST reconnu inconditionnellement ici (le garde !all(is.na) suffit :
          # un A5 rural est tout-NA -> non compte), evite un load metadata par save.
          # Meme motif pour N5 (source AlphaEarth, mission 080) : la liste sans
          # metadonnees ne le contient jamais.
          (col %in% list_available_indicators() ||
             col == "indicateur_a5_rafraichissement" ||
             col == "indicateur_n5_distance_reference") &&
            !all(is.na(results[[col]]))
        }, logical(1))
      ]
    )
    jsonlite::write_json(progress, progress_path, auto_unbox = TRUE, pretty = TRUE)

    cli::cli_alert_success("Saved indicator: {indicator}")
    TRUE

  }, error = function(e) {
    cli::cli_warn("Failed to save incrementally: {e$message}")
    FALSE
  })
}


#' Save progress state for async polling
#'
#' @description
#' Saves the full computation progress state to a JSON file for polling.
#' Used by ExtendedTask to communicate progress to the UI.
#'
#' @param project_id Character. Project ID.
#' @param state List. Full progress state.
#' @param project_path Character. Optional project path (for async mode).
#'
#' @return Invisible NULL.
#'
#' @noRd
save_progress_state <- function(project_id, state, project_path = NULL) {
  if (is.null(project_path)) {
    project_path <- get_project_path(project_id)
  }
  if (is.null(project_path) || !dir.exists(project_path)) {
    return(invisible(NULL))
  }

  progress_file <- file.path(project_path, "data", "progress_state.json")

  # Ensure data directory exists
  data_dir <- file.path(project_path, "data")
  if (!dir.exists(data_dir)) {
    dir.create(data_dir, recursive = TRUE)
  }

  # Convert state to JSON-safe format
  state_json <- list(
    project_id = state$project_id,
    status = state$status,
    phase = state$phase,
    progress = state$progress,
    progress_max = state$progress_max,
    current_task = state$current_task,
    indicators_total = state$indicators_total,
    indicators_completed = state$indicators_completed,
    indicators_skipped = state$indicators_skipped %||% 0L,
    indicators_failed = state$indicators_failed,
    indicators_status = as.list(state$indicators_status),
    errors = state$errors,
    started_at = if (!is.null(state$started_at)) format(state$started_at, "%Y-%m-%d %H:%M:%S") else NULL,
    completed_at = if (!is.null(state$completed_at)) format(state$completed_at, "%Y-%m-%d %H:%M:%S") else NULL,
    updated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  )

  tryCatch({
    jsonlite::write_json(state_json, progress_file, auto_unbox = TRUE, pretty = TRUE)
  }, error = function(e) {
    cli::cli_warn("Failed to save progress state: {e$message}")
  })

  invisible(NULL)
}


#' Cancel a running computation
#'
#' @description
#' Writes a cancellation signal file that the compute process checks
#' between indicators.
#'
#' @param project_id Character. Project ID.
#'
#' @noRd
cancel_computation <- function(project_id) {
  project_path <- get_project_path(project_id)
  if (is.null(project_path)) return(invisible(NULL))

  cancel_file <- file.path(project_path, "data", "cancel_requested")
  tryCatch({
    writeLines("cancel", cancel_file)
  }, error = function(e) {
    cli::cli_warn("Failed to write cancel file: {e$message}")
  })

  invisible(NULL)
}


#' Check if cancellation was requested
#'
#' @param project_id Character. Project ID.
#'
#' @return Logical. TRUE if cancellation was requested.
#'
#' @noRd
is_cancelled <- function(project_id) {
  project_path <- get_project_path(project_id)
  if (is.null(project_path)) return(FALSE)

  cancel_file <- file.path(project_path, "data", "cancel_requested")
  file.exists(cancel_file)
}


#' Clear cancellation signal
#'
#' @param project_id Character. Project ID.
#'
#' @noRd
clear_cancel <- function(project_id) {
  project_path <- get_project_path(project_id)
  if (is.null(project_path)) return(invisible(NULL))

  cancel_file <- file.path(project_path, "data", "cancel_requested")
  if (file.exists(cancel_file)) {
    file.remove(cancel_file)
  }

  invisible(NULL)
}


#' Read progress state for async polling
#'
#' @description
#' Reads the full computation progress state from the JSON file.
#' Used by the UI to poll progress during ExtendedTask execution.
#'
#' @param project_id Character. Project ID.
#'
#' @return List with progress state, or NULL if not found.
#'
#' @noRd
read_progress_state <- function(project_id) {
  project_path <- get_project_path(project_id)
  if (is.null(project_path)) {
    return(NULL)
  }

  progress_file <- file.path(project_path, "data", "progress_state.json")

  if (!file.exists(progress_file)) {
    return(NULL)
  }

  tryCatch({
    jsonlite::read_json(progress_file)
  }, error = function(e) {
    NULL
  })
}


#' Age (seconds) of a project's progress-state file
#'
#' @description
#' Returns how long ago `progress_state.json` was last written, used to tell a
#' genuinely-running computation (a live worker rewrites the file every ~2 s)
#' from a stale one left behind when the app was restarted while a computation
#' was interrupted (the original `future` worker is gone but the file still
#' says `downloading`/`computing`). A large age means the worker is dead.
#'
#' @param project_id Character. Project ID.
#'
#' @return Numeric seconds since the file's last modification, or `Inf` when
#'   the project path or the progress file cannot be resolved.
#' @noRd
progress_state_age_sec <- function(project_id) {
  project_path <- get_project_path(project_id)
  if (is.null(project_path)) return(Inf)
  progress_file <- file.path(project_path, "data", "progress_state.json")
  if (!file.exists(progress_file)) return(Inf)
  mtime <- tryCatch(file.info(progress_file)$mtime, error = function(e) NA)
  if (length(mtime) != 1L || is.na(mtime)) return(Inf)
  as.numeric(difftime(Sys.time(), mtime, units = "secs"))
}


#' Clear computation cache for a project
#'
#' @description
#' Removes cached indicator results and progress tracking files,
#' forcing a full recomputation on next run.
#'
#' @param project_id Character. Project ID.
#'
#' @return Logical. TRUE if cache was cleared successfully.
#'
#' @noRd
clear_computation_cache <- function(project_id) {
  project_path <- get_project_path(project_id)
  if (is.null(project_path)) return(FALSE)

  files_to_remove <- c(
    file.path(project_path, "data", "indicators.parquet"),
    file.path(project_path, "data", "compute_progress.json"),
    file.path(project_path, "data", "progress_state.json")
  )

  removed <- vapply(files_to_remove, function(f) {
    if (file.exists(f)) {
      unlink(f) == 0
    } else {
      TRUE
    }
  }, logical(1))

  cli::cli_alert_info("Cleared computation cache for project {project_id}")
  all(removed)
}


get_computation_progress <- function(project_id) {
  project_path <- get_project_path(project_id)
  if (is.null(project_path)) {
    return(NULL)
  }

  progress_path <- file.path(project_path, "data", "compute_progress.json")

  if (!file.exists(progress_path)) {
    return(list(
      computed_indicators = character(0),
      last_indicator = NULL,
      last_saved_at = NULL
    ))
  }

  tryCatch({
    jsonlite::read_json(progress_path)
  }, error = function(e) {
    list(
      computed_indicators = character(0),
      last_indicator = NULL,
      last_saved_at = NULL
    )
  })
}


# NOTE: save_indicators() et load_indicators() sont definis dans
# R/service_project.R (version canonique avec NDP).
# Ne pas les redefinir ici pour eviter les conflits de masquage.


# NB: aggregate_indicators_to_ug() was removed. Indicators are now
# computed directly on the UGF geometries in a single pass by
# compute_all_indicators() - there is nothing to aggregate post-hoc.



# --- Calcul des indicateurs en process enfant plafonne -----------------------
#
# INCIDENT 2026-08-15 : le calcul des 31 indicateurs sur un projet avec R5 a
# fait tuer RStudio par `systemd-oomd` -- 17,1 Go dans le scope, la limite de
# pression du user slice depassee (77,22 % > 50,00 % pendant plus de 20 s).
#
# Le mode d'echec est celui deja rencontre en juillet 2025 sur la reGeneration
# et sur FORDEAD : un worker `future` NU tourne DANS le scope de la session, si
# bien qu'un pic dans le worker fait tuer l'IDE. Les deux autres chemins avaient
# ete isoles en enfant plafonne ; le calcul des indicateurs, lui, etait reste
# sans aucune garde -- contrairement a la desserte (`.desserte_memory_check`) et
# a la correction LiDAR (`.lidar_memory_check`).
#
# `nemeton::run_memory_capped()` place le heavy dans un cgroup a `MemoryMax` :
# c'est L'ENFANT qui meurt de sa propre limite, pas la session. Le coeur le dit
# lui-meme dans son message d'echec -- " The rest of the session was spared,
# only the job died ". Le progres continue de passer par le disque
# (`use_file_progress = TRUE`), canal qui traverse un process enfant sans
# changement, et la valeur de retour est bien relayee (`readRDS`).

#' Decide what C2 is worth, given where its NDVI came from
#'
#' @description
#' **A display-image NDVI is not an NDVI.** The IGN WMS IRC orthophoto is an
#' 8-bit image stretched for the eye and JPEG-compressed: those are not
#' reflectances. Measured on Couchey, which has no Sentinel-2 cache: median
#' NDVI **0.227**, where healthy forest sits between 0.6 and 0.8. On Fordead the
#' same source came out **negative on all 30 UGF** (v0.126.1).
#'
#' The fallback therefore produced a value that was credible and wrong, and a
#' console warning did not rescue it: a user reads an indicator, not a
#' provenance. C2 is left **unavailable** instead, and the reason travels with
#' the emptiness - `indicator_na_banner()` turns `c2_status` into a sentence via
#' the `c2_wms_irc` key.
#'
#' C2 carries no status column in the core: its provenance is decided at
#' acquisition, not at computation. It is injected into the same channel so the
#' interface has one mechanism to know, not two.
#'
#' @param vals Numeric vector of C2 values.
#' @param provenance Character, `"s2_l2a"` or `"wms_irc"`, or `NULL`.
#' @return `vals`, emptied when the source cannot bear the indicator, carrying
#'   `nemeton_status` / `nemeton_status_name`.
#' @noRd
.c2_apply_provenance <- function(vals, provenance) {
  if (is.null(provenance)) return(vals)
  prov <- as.character(provenance)[1L]
  if (is.na(prov) || !nzchar(prov)) return(vals)

  if (identical(prov, "wms_irc")) vals <- rep(NA_real_, length(vals))

  attr(vals, "nemeton_status") <- rep(prov, length(vals))
  attr(vals, "nemeton_status_name") <- "c2_status"
  vals
}


#' Turn a computation failure into something the user can act on
#'
#' @description
#' The core distinguishes four failures, and the app must not flatten them back
#' into one. Since `nemeton 0.183.1` the core **names the transient scope** and
#' asks systemd what happened, so it no longer guesses from an exit code:
#'
#' | Core message | What is known | What we say |
#' |---|---|---|
#' | `ran out of memory ... (ceiling: X)` | `Result=oom-kill`: **certain** | the ceiling was exceeded |
#' | `was killed (signal N; systemd's verdict unavailable)` | killed, cause unknown | the ceiling is the *usual* cause |
#' | `failed ... (systemd: "signal")` | systemd says **not** memory | passed through untouched |
#' | anything else | an ordinary R error | passed through untouched |
#'
#' The middle row is why the prudent wording still exists: with no cgroup and no
#' `systemctl`, a stopped scope and an outside `kill` look exactly like an OOM
#' from here. The top row is why it is no longer the *only* wording - re-hedging
#' a verdict systemd actually delivered would throw away a certainty that was
#' expensive to obtain (`briefs/vers-nemetonshiny/2026-08-23-reponse-oom-sigterm-scope.md`).
#'
#' The exit code itself never reaches the screen: it tells a user nothing. The
#' **ceiling** does, since raising it is the remedy - so it is extracted from
#' whichever core message carries it and appended.
#'
#' @param msg Character. Raw error message from the task.
#' @param i18n The i18n object.
#' @return An `HTML` string for `showNotification()`.
#' @noRd
.compute_error_message <- function(msg, i18n) {
  msg <- as.character(msg %||% "")

  join <- function(...) {
    parts <- Filter(nzchar, c(...))
    htmltools::HTML(paste(parts, collapse = " "))
  }
  ceiling_note <- function() {
    ceil <- .compute_error_ceiling(msg)
    if (is.null(ceil)) "" else sprintf(i18n$t("compute_error_ceiling_fmt"), ceil)
  }

  # 1. Certitude : systemd a constate `oom-kill`. (Un coeur anterieur a 0.183.1
  #    produisait la meme phrase par inference sur -9 ; elle reste juste.)
  if (grepl("ran out of memory", msg, fixed = TRUE)) {
    return(join(i18n$t("compute_error_oom"), ceiling_note()))
  }

  # 2. Tue, verdict indisponible. Le coeur >= 0.183.1 le dit explicitement ; un
  #    coeur anterieur laissait un `exit -15` nu, qui etait DEJA cela sans le
  #    dire - c'est l'incident du 2026-08-22.
  # " verdict unavailable " et non " systemd's verdict unavailable " :
  # l'apostrophe est justement le caractere que cli peut rendre en U+2019.
  tue <- grepl("verdict unavailable", msg, fixed = TRUE) ||
    (grepl("capped child process", msg, fixed = TRUE) &&
       grepl("exit (-9|-15|137|143)\\b", msg))
  if (tue) return(join(i18n$t("compute_error_killed"), ceiling_note()))

  # 3. Tout le reste tel quel - dont `systemd: "signal"`, que le coeur
  #    accompagne de " This is not the memory ceiling ". Le contredire en
  #    invoquant la memoire serait exactement le faux positif qu'il evite.
  htmltools::HTML(sprintf(i18n$t("compute_error_fmt"), htmltools::htmlEscape(msg)))
}


#' Extract the ceiling named by a core failure message
#'
#' Two shapes carry it: `(ceiling: 10G)` when the OOM is certain, and
#' `The memory ceiling (10G) is the usual cause` when it is not. `"none"` is a
#' real value - it means the run was uncapped, which is worth showing.
#'
#' @param msg Character. Raw error message.
#' @return A length-1 character, or `NULL` when no ceiling is named.
#' @noRd
.compute_error_ceiling <- function(msg) {
  m <- regmatches(msg, regexpr("ceiling: [^)]+", msg))
  if (!length(m)) {
    m <- regmatches(msg, regexpr("memory ceiling \\([^)]+\\)", msg))
    if (!length(m)) return(NULL)
    m <- sub("^memory ceiling \\(", "", m)
    m <- sub("\\)$", "", m)
  } else {
    m <- sub("^ceiling: ", "", m)
  }
  m <- trimws(gsub("[\"`']", "", m))
  if (!nzchar(m)) NULL else m
}


#' Run the full indicator computation in a memory-capped child process
#'
#' Same shape as `.regen_run_engine_capped()`. Falls back to the direct call
#' when the installed core predates the generalised `run_memory_capped()`
#' (`package=` / `options=` arguments, nemeton >= 0.158.0), so the app never
#' breaks on an older core - it merely loses the protection.
#'
#' `getOption("nemetonshiny.compute_capped")` forces the fallback, which is what
#' the tests use and what a developer needs when the installed library lags
#' behind the `pkgload` source.
#'
#' @param project_id Project identifier.
#' @param app_opts App options to restore in the child.
#' @return Whatever `start_computation()` returns.
#' @noRd
.compute_run_capped <- function(project_id, app_opts, recalculer = FALSE) {
  options(nemeton.app_options = app_opts)
  args <- list(project_id = project_id, indicators = "all",
               progress_callback = NULL, use_file_progress = TRUE,
               recalculer = isTRUE(recalculer))
  rmc <- if (requireNamespace("nemeton", quietly = TRUE)) {
    nemeton::run_memory_capped
  } else NULL
  capped_ok <- isTRUE(getOption("nemetonshiny.compute_capped", TRUE)) &&
    !is.null(rmc) &&
    all(c("package", "options") %in% names(formals(rmc)))
  if (!capped_ok) {
    fn <- utils::getFromNamespace("start_computation", "nemetonshiny")
    return(do.call(fn, args))
  }
  # Pas de `memory_max =` : le plafond est une POLITIQUE, et elle appartient au
  # coeur depuis `nemeton 0.183.0` (50 % de MemTotal, plancher 4 Go, avec
  # `NEMETON_MEMORY_MAX` et `options(nemeton.memory_max=)` par-dessus). L'app en
  # portait sa propre copie ; trois chemins lourds de la meme session tournaient
  # ainsi sous trois plafonds differents. Une fraction reintroduite ici en
  # ferait un quatrieme.
  # Log de l'enfant (coeur >= 0.195.0) : sans lui, la sortie du calcul part dans
  # le `/dev/null` du worker `future` et un echec ne laisse que son code retour.
  # Garde de capacite separee de `capped_ok` : un coeur peut savoir plafonner
  # sans savoir journaliser.
  extra <- list()
  if ("log_path" %in% names(formals(rmc))) {
    ppath <- tryCatch(get_project_path(project_id), error = function(e) NULL)
    # `file.path(NA, "data")` donne la CHAINE "NA/data" : sans ce test on
    # creerait un repertoire nomme "NA" dans le cwd du worker.
    lp <- if (length(ppath) == 1L && !is.na(ppath) && nzchar(ppath)) {
      .child_log_path(file.path(ppath, "data"), "compute")
    } else NULL
    if (!is.null(lp)) extra$log_path <- lp
  }
  do.call(rmc, c(list(fun = "start_computation", package = "nemetonshiny",
                      args = args, options = list(nemeton.app_options = app_opts),
                      quiet = FALSE), extra))
}


#' Carry the BD Foret enrichment (species, age) over to the results table
#'
#' `results` resumed from `indicators.parquet` lacks the `species` / `age`
#' columns set on the parcels by the BD Foret enrichment; without them they are
#' lost at save time and P4 (and the wood price window) sees no species. Columns
#' already present in `results` are never overwritten.
#'
#' @param results Table being filled with indicators (same row order as parcels).
#' @param parcels Parcels, possibly carrying `species` / `age`.
#' @return `results`, with `species` / `age` added when missing.
#' @noRd
.reporter_enrichissement_bdforet <- function(results, parcels) {
  if (is.null(results) || is.null(parcels) || nrow(results) != nrow(parcels)) {
    return(results)
  }
  for (col in c("species", "age")) {
    if (col %in% names(parcels) && !col %in% names(results)) {
      results[[col]] <- parcels[[col]]
    }
  }
  results
}
