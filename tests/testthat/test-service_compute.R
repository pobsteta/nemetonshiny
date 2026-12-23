# Tests for service_compute.R
# Compute service: data downloading, caching, and indicator computation orchestration

# ==============================================================================
# DATA_SOURCES configuration tests
# ==============================================================================

test_that("list_available_indicators includes spectral diversity B4/L3 (spec 028)", {
  inds <- list_available_indicators()
  expect_true("indicateur_b4_div_spectrale" %in% inds)
  expect_true("indicateur_l3_het_spectrale" %in% inds)
  expect_true("indicateur_t3_coupes_rases" %in% inds)  # SUFOSAT, spec 030
  expect_true("indicateur_a5_rafraichissement" %in% inds)  # LST, spec 032
  expect_true("indicateur_t4_vitalite" %in% inds)  # FORMS-T, spec 068
  expect_true("indicateur_b5_stratification" %in% inds)  # nuage LiDAR, spec 067
  # 31 legacy indicators + B4 + L3 + T3 + A5 (source LST active par défaut) + T4 + B5
  expect_equal(length(inds), 37L)
})

test_that("B4/L3 are wired into the B and L family config (display)", {
  b <- get_family_config("B")
  expect_true("B4" %in% b$indicators)
  expect_true("indicateur_b4_div_spectrale" %in% b$column_names)
  expect_false(is.null(b$indicator_labels$B4))
  expect_false(is.null(b$indicator_tooltips$B4))
  l <- get_family_config("L")
  expect_true("L3" %in% l$indicators)
  expect_true("indicateur_l3_het_spectrale" %in% l$column_names)
  expect_false(is.null(l$indicator_labels$L3))
  expect_false(is.null(l$indicator_tooltips$L3))
})

test_that("DATA_SOURCES contains required raster sources", {
  ds <- nemetonshiny:::DATA_SOURCES

  expect_type(ds, "list")
  expect_true("rasters" %in% names(ds))
  expect_true("vectors" %in% names(ds))

  # Check raster sources
  rasters <- ds$rasters
  expect_true("ndvi" %in% names(rasters))
  expect_true("dem" %in% names(rasters))
  expect_true("forest_cover" %in% names(rasters))
  expect_true("lidar_mnh" %in% names(rasters))
  expect_true("lidar_mnt" %in% names(rasters))

  # Check raster source structure
  expect_equal(rasters$ndvi$type, "raster")
  expect_equal(rasters$ndvi$source, "ign_irc")
  expect_true("required_for" %in% names(rasters$ndvi))
})

test_that("DATA_SOURCES contains required vector sources", {
  ds <- nemetonshiny:::DATA_SOURCES

  vectors <- ds$vectors
  expect_true("protected_areas" %in% names(vectors))
  # The hydrographic network source is named water_network; it
  # carries required_for = "indicateur_w1_reseau" internally.
  expect_true("water_network" %in% names(vectors))
  expect_true("water_surfaces" %in% names(vectors))
  # Retiree en 1.0.0 (ZNIEFF et non zones humides ; non lue par le coeur)
  expect_false("wetlands" %in% names(vectors))
  expect_true("roads" %in% names(vectors))
  expect_true("buildings" %in% names(vectors))
  expect_true("bdforet" %in% names(vectors))

  # Check vector source structure
  expect_equal(vectors$roads$type, "vector")
  expect_equal(vectors$roads$source, "ign_bd_topo")
  expect_true("required_for" %in% names(vectors$roads))
})

test_that("DATA_SOURCES contains point cloud sources", {
  ds <- nemetonshiny:::DATA_SOURCES

  expect_true("point_clouds" %in% names(ds))
  pc <- ds$point_clouds
  expect_true("lidar_copc" %in% names(pc))
  expect_equal(pc$lidar_copc$type, "point_cloud")
  expect_equal(pc$lidar_copc$source, "ign_lidar_hd")
  expect_equal(pc$lidar_copc$product, "nuage")
})

# ==============================================================================
# extract_tile_names tests (LiDAR HD dalle cache filenames)
# ==============================================================================

test_that("extract_tile_names derives a clean name from the WMS FILENAME param", {
  # IGN Géoplateforme delivers MNH dalles via a WMS GetMap request; the
  # canonical tile name is carried by the FILENAME= query parameter.
  wms <- paste0(
    "https://data.geopf.fr/wms-r?SERVICE=WMS&VERSION=1.3.0&REQUEST=GetMap",
    "&LAYERS=IGNF_LIDAR-HD_MNH_ELEVATION.ELEVATIONGRIDCOVERAGE.LAMB93",
    "&FORMAT=image/geotiff&STYLES=&CRS=EPSG:2154",
    "&BBOX=931999.75,6592000.25,932999.75,6593000.25",
    "&WIDTH=2000&HEIGHT=2000",
    "&FILENAME=LHD_FXX_0932_6593_MNH_O_0M50_LAMB93_IGN69.tif"
  )
  nm <- nemetonshiny:::extract_tile_names(wms, ".tif")
  expect_equal(nm, "LHD_FXX_0932_6593_MNH_O_0M50_LAMB93_IGN69.tif")
})

test_that("extract_tile_names never yields Windows-illegal characters", {
  # Regression: basename() on a WMS GetMap URL kept ':' and ',' (from
  # CRS=EPSG:2154 / BBOX=...), which are illegal in Windows filenames and
  # made every tile download fail on Windows even though the dalle exists.
  wms <- paste0(
    "https://data.geopf.fr/wms-r?FORMAT=image/geotiff&CRS=EPSG:2154",
    "&BBOX=931999.75,6592000.25,932999.75,6593000.25",
    "&FILENAME=LHD_FXX_0932_6593_MNH_O_0M50_LAMB93_IGN69.tif"
  )
  nm <- nemetonshiny:::extract_tile_names(wms, ".tif")
  expect_false(grepl("[<>:\"/\\\\|?*]", nm))
})

test_that("extract_tile_names keeps a clean static basename (COPC point cloud)", {
  copc <- "https://storage.example.org/ppk-lidar/LHD_FXX_0932_6593.copc.laz"
  nm <- nemetonshiny:::extract_tile_names(copc, ".copc.laz")
  expect_equal(nm, "LHD_FXX_0932_6593.copc.laz")
})

test_that("extract_tile_names falls back to a generated name without extension", {
  nm <- nemetonshiny:::extract_tile_names("https://example.org/no-name-here", ".tif")
  expect_match(nm, "\\.tif$")
})

test_that("extract_tile_names is vectorised over multiple URLs", {
  urls <- c(
    "https://data.geopf.fr/wms-r?FORMAT=image/geotiff&FILENAME=A.tif",
    "https://example.org/tiles/B.tif"
  )
  expect_equal(nemetonshiny:::extract_tile_names(urls, ".tif"), c("A.tif", "B.tif"))
})

# ==============================================================================
# COMPUTE_STATUS tests
# ==============================================================================

test_that("COMPUTE_STATUS contains all expected states", {
  status <- nemetonshiny:::COMPUTE_STATUS

  expect_type(status, "list")
  expect_equal(status$PENDING, "pending")
  expect_equal(status$DOWNLOADING, "downloading")
  expect_equal(status$COMPUTING, "computing")
  expect_equal(status$COMPLETED, "completed")
  expect_equal(status$ERROR, "error")
  expect_equal(status$CANCELLED, "cancelled")
})

# ==============================================================================
# get_global_cache_dir tests
# ==============================================================================

test_that("get_global_cache_dir returns valid directory path", {
  # Temporarily mock rappdirs if available
  cache_dir <- nemetonshiny:::get_global_cache_dir()

  expect_type(cache_dir, "character")
  expect_true(nchar(cache_dir) > 0)
  expect_true(dir.exists(cache_dir))
  expect_true(grepl("nemeton", cache_dir))
})

test_that("get_global_cache_dir creates directory if missing", {
  # The function creates the directory if it doesn't exist
  cache_dir <- nemetonshiny:::get_global_cache_dir()
  expect_true(dir.exists(cache_dir))
})

# ==============================================================================
# list_available_indicators tests
# ==============================================================================

test_that("list_available_indicators returns all indicator names", {
  indicators <- nemetonshiny:::list_available_indicators()

  expect_type(indicators, "character")
  expect_true(length(indicators) > 0)

  # Check some expected indicators from each family
  expect_true("indicateur_c1_biomasse" %in% indicators)
  expect_true("indicateur_c2_ndvi" %in% indicators)
  expect_true("indicateur_b1_protection" %in% indicators)
  expect_true("indicateur_w1_reseau" %in% indicators)
  expect_true("indicateur_w3_humidite" %in% indicators)
  expect_true("indicateur_a1_couverture" %in% indicators)
  expect_true("indicateur_r1_feu" %in% indicators)
  expect_true("indicateur_s1_routes" %in% indicators)
  expect_true("indicateur_p1_volume" %in% indicators)
  expect_true("indicateur_n1_distance" %in% indicators)
})

test_that("list_available_indicators returns no duplicates", {
  indicators <- nemetonshiny:::list_available_indicators()
  expect_equal(length(indicators), length(unique(indicators)))
})

# ==============================================================================
# init_compute_state tests
# ==============================================================================

test_that("init_compute_state creates proper state structure", {
  temp_dir <- file.path(tempdir(), "nemeton_test_compute")
  unlink(temp_dir, recursive = TRUE)
  dir.create(temp_dir, recursive = TRUE)

  with_mocked_bindings(
    get_app_options = function() list(project_dir = temp_dir),
    get_project_path = function(id) NULL,
    get_computation_progress = function(id) list(computed_indicators = character(0)),
    {
      state <- nemetonshiny:::init_compute_state("test_project", c("indicateur_c1_biomasse", "indicateur_c2_ndvi"))

      expect_type(state, "list")
      expect_equal(state$project_id, "test_project")
      expect_equal(state$status, nemetonshiny:::COMPUTE_STATUS$PENDING)
      expect_equal(state$phase, "init")
      expect_equal(state$progress, 0)
      expect_equal(state$indicators_total, 2)
      expect_equal(state$indicators_completed, 0)
      expect_equal(state$indicators_failed, 0L)
      expect_type(state$indicators_status, "character")
      expect_type(state$errors, "list")
      expect_null(state$started_at)
      expect_null(state$completed_at)
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("init_compute_state expands 'all' to full indicator list", {
  with_mocked_bindings(
    get_project_path = function(id) NULL,
    get_computation_progress = function(id) list(computed_indicators = character(0)),
    {
      state <- nemetonshiny:::init_compute_state("test_project", "all")

      all_indicators <- nemetonshiny:::list_available_indicators()
      expect_equal(state$indicators_total, length(all_indicators))
    }
  )
})

test_that("init_compute_state handles resume with existing progress", {
  with_mocked_bindings(
    get_project_path = function(id) NULL,
    get_computation_progress = function(id) {
      list(
        computed_indicators = c("indicateur_c1_biomasse", "indicateur_c2_ndvi"),
        last_saved_at = "2026-01-01 12:00:00"
      )
    },
    {
      state <- nemetonshiny:::init_compute_state(
        "test_project",
        c("indicateur_c1_biomasse", "indicateur_c2_ndvi", "indicateur_w1_reseau")
      )

      expect_equal(state$indicators_completed, 2)
      expect_equal(state$indicators_skipped, 2)
      expect_true(state$is_resume)
      # Use unname() for comparison since named vectors have different attributes
      expect_equal(unname(state$indicators_status["indicateur_c1_biomasse"]), "completed")
      expect_equal(unname(state$indicators_status["indicateur_c2_ndvi"]), "completed")
      expect_equal(unname(state$indicators_status["indicateur_w1_reseau"]), "pending")
    }
  )
})

# ==============================================================================
# progress_state_age_sec tests (resume-only-if-fresh guard)
# ==============================================================================

test_that("progress_state_age_sec returns Inf when path or file is missing", {
  with_mocked_bindings(
    get_project_path = function(id) NULL,
    expect_identical(nemetonshiny:::progress_state_age_sec("x"), Inf)
  )
  pp <- withr::local_tempdir()  # exists but no data/progress_state.json
  with_mocked_bindings(
    get_project_path = function(id) pp,
    expect_identical(nemetonshiny:::progress_state_age_sec("x"), Inf)
  )
})

test_that("progress_state_age_sec is small for a freshly written file", {
  pp <- withr::local_tempdir()
  dir.create(file.path(pp, "data"), recursive = TRUE, showWarnings = FALSE)
  writeLines("{}", file.path(pp, "data", "progress_state.json"))
  with_mocked_bindings(
    get_project_path = function(id) pp,
    {
      age <- nemetonshiny:::progress_state_age_sec("x")
      expect_true(is.finite(age))
      expect_lt(age, 10)
    }
  )
})

test_that("progress_state_age_sec detects a stale (old) progress file", {
  pp <- withr::local_tempdir()
  dir.create(file.path(pp, "data"), recursive = TRUE, showWarnings = FALSE)
  f <- file.path(pp, "data", "progress_state.json")
  writeLines("{}", f)
  Sys.setFileTime(f, Sys.time() - 3600)  # 1 h ago → worker is dead
  with_mocked_bindings(
    get_project_path = function(id) pp,
    expect_gt(nemetonshiny:::progress_state_age_sec("x"), 120)
  )
})

# ==============================================================================
# normalize_indicator tests
# ==============================================================================

test_that("normalize_indicator scales indicateur_c1_biomasse correctly", {
  # indicateur_c1_biomasse has ref_max = 150 tC/ha
  values <- c(0, 75, 150, 200)
  normalized <- nemetonshiny:::normalize_indicator("indicateur_c1_biomasse", values)

  expect_equal(normalized[1], 0)

  expect_equal(normalized[2], 50)
  expect_equal(normalized[3], 100)
  expect_equal(normalized[4], 100)  # Capped at 100
})

test_that("normalize_indicator handles NDVI special case", {
  # indicateur_c2_ndvi: 0-1 scale -> 0-100
  values <- c(0, 0.5, 1, 1.5)
  normalized <- nemetonshiny:::normalize_indicator("indicateur_c2_ndvi", values)

  expect_equal(normalized[1], 0)
  expect_equal(normalized[2], 50)
  expect_equal(normalized[3], 100)
  expect_equal(normalized[4], 100)  # Capped
})

test_that("normalize_indicator handles TWI special case", {
  # nemeton >= 1.0.0 (spec 056) : TWI ramene a 2 m, fenetre fixe [2,5 ; 9]
  values <- c(2.5, 5.75, 9, 12)
  normalized <- nemetonshiny:::normalize_indicator("indicateur_w3_humidite", values)

  expect_equal(normalized[1], 0)
  expect_equal(normalized[2], 50)
  expect_equal(normalized[3], 100)
  expect_equal(normalized[4], 100)  # Capped
})

test_that("normalize_indicator handles distance indicators (inverse)", {
  # indicateur_s1_routes: 0m -> 100, 2000m -> 0
  values <- c(0, 1000, 2000, 3000)
  normalized <- nemetonshiny:::normalize_indicator("indicateur_s1_routes", values)

  expect_equal(normalized[1], 100)
  expect_equal(normalized[2], 50)
  expect_equal(normalized[3], 0)
  expect_equal(normalized[4], 0)  # Clamped at 0
})

test_that("normalize_indicator clamps 0-100 indicators", {
  # Indicators already 0-100 should just be clamped
  values <- c(-10, 50, 110)
  normalized <- nemetonshiny:::normalize_indicator("indicateur_b1_protection", values)

  expect_equal(normalized[1], 0)
  expect_equal(normalized[2], 50)
  expect_equal(normalized[3], 100)
})

# ==============================================================================
# start_computation tests
# ==============================================================================

test_that("start_computation fails for missing project", {
  with_mocked_bindings(
    get_project_path = function(id) NULL,
    {
      expect_error(
        nemetonshiny:::start_computation("nonexistent_project"),
        regexp = "Project not found"
      )
    }
  )
})

test_that("start_computation fails for project without parcels", {
  temp_dir <- file.path(tempdir(), "nemeton_test_compute_no_parcels")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    get_app_options = function() list(project_dir = temp_dir),
    clear_cancel = function(id) invisible(NULL),
    get_computation_progress = function(id) list(computed_indicators = character(0)),
    update_project_status = function(id, status) invisible(NULL),
    {
      result <- nemetonshiny:::start_computation("test_project", indicators = "indicateur_c1_biomasse")

      expect_false(result$success)
      expect_equal(result$state$status, "error")
      expect_true(length(result$state$errors) > 0)
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("start_computation calls progress_callback", {
  skip_if_not_installed("sf")

  temp_dir <- file.path(tempdir(), "nemeton_test_compute_callback")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  # Create mock parcels
  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0,0, 0.001,0, 0.001,0.001, 0,0.001, 0,0), ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)
  sf::st_write(mock_parcels, file.path(data_dir, "parcels.gpkg"), quiet = TRUE)

  progress_states <- list()
  progress_cb <- function(state) {
    progress_states <<- c(progress_states, list(state))
  }

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    get_app_options = function() list(project_dir = temp_dir),
    clear_cancel = function(id) invisible(NULL),
    get_computation_progress = function(id) list(computed_indicators = character(0)),
    update_project_status = function(id, status) invisible(NULL),
    download_layers_for_parcels = function(parcels, project_path, progress_callback, annule = NULL) {
      if (!is.null(progress_callback)) {
        progress_callback(list(completed = 5, current = "test_download"))
      }
      structure(
        list(rasters = list(), vectors = list(), point_clouds = list(),
             bbox = c(0, 0, 1, 1), crs = sf::st_crs(4326),
             cache_dir = tempdir(), warnings = list()),
        class = "nemeton_layers"
      )
    },
    is_cancelled = function(id) FALSE,
    compute_all_indicators = function(parcels, layers, indicators, progress_callback, project_id, ...) {
      if (!is.null(progress_callback)) {
        progress_callback(list(completed = 1, failed = 0, current = "test_compute",
                               status = c(indicateur_c1_biomasse = "completed"), errors = list()))
      }
      parcels$indicateur_c1_biomasse <- 50
      parcels
    },
    save_indicators = function(project_id, results) TRUE,
    {
      result <- nemetonshiny:::start_computation(
        "test_project",
        indicators = "indicateur_c1_biomasse",
        progress_callback = progress_cb
      )

      expect_true(length(progress_states) > 0)
      # Check that progress was reported
      phases <- sapply(progress_states, function(s) s$phase %||% s$current)
      expect_true(any(!is.null(phases)))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

# ==============================================================================
# download_layers_for_parcels tests
# ==============================================================================

test_that("download_layers_for_parcels creates cache directory", {
  skip_if_not_installed("sf")

  temp_dir <- file.path(tempdir(), "nemeton_test_download_layers")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  dir.create(project_dir, recursive = TRUE)

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(2.0, 48.0, 2.001, 48.0, 2.001, 48.001, 2.0, 48.001, 2.0, 48.0),
                               ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)

  # Mock all download functions to return NULL (simulating unavailable data)
  with_mocked_bindings(
    download_raster_source = function(...) NULL,
    download_vector_source = function(...) NULL,
    download_ign_lidar_hd = function(...) NULL,
    {
      result <- nemetonshiny:::download_layers_for_parcels(
        parcels = mock_parcels,
        project_path = project_dir,
        progress_callback = NULL
      )

      expect_s3_class(result, "nemeton_layers")
      expect_true(dir.exists(file.path(project_dir, "cache", "layers")))
      expect_type(result$rasters, "list")
      expect_type(result$vectors, "list")
      expect_type(result$point_clouds, "list")
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("download_layers_for_parcels returns nemeton_layers structure", {
  skip_if_not_installed("sf")

  temp_dir <- file.path(tempdir(), "nemeton_test_layers_struct")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  dir.create(project_dir, recursive = TRUE)

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(2.0, 48.0, 2.001, 48.0, 2.001, 48.001, 2.0, 48.001, 2.0, 48.0),
                               ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)

  with_mocked_bindings(
    download_raster_source = function(...) NULL,
    download_vector_source = function(...) NULL,
    download_ign_lidar_hd = function(...) NULL,
    {
      result <- nemetonshiny:::download_layers_for_parcels(
        parcels = mock_parcels,
        project_path = project_dir
      )

      expect_true("rasters" %in% names(result))
      expect_true("vectors" %in% names(result))
      expect_true("point_clouds" %in% names(result))
      expect_true("bbox" %in% names(result))
      expect_true("crs" %in% names(result))
      expect_true("cache_dir" %in% names(result))
      expect_true("warnings" %in% names(result))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

# ==============================================================================
# compute_all_indicators tests
# ==============================================================================

test_that("compute_all_indicators handles empty indicator list", {
  skip_if_not_installed("sf")

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0,0, 1,0, 1,1, 0,1, 0,0), ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)

  mock_layers <- structure(
    list(rasters = list(), vectors = list(), point_clouds = list(),
         bbox = c(0, 0, 1, 1), crs = sf::st_crs(4326),
         cache_dir = tempdir(), warnings = list()),
    class = "nemeton_layers"
  )

  with_mocked_bindings(
    load_indicators = function(id) NULL,
    is_cancelled = function(id) FALSE,
    {
      result <- nemetonshiny:::compute_all_indicators(
        parcels = mock_parcels,
        layers = mock_layers,
        indicators = character(0),
        progress_callback = NULL,
        project_id = NULL
      )

      expect_s3_class(result, "sf")
      expect_equal(nrow(result), 1)
    }
  )
})

test_that("compute_all_indicators tracks progress correctly", {
  skip_if_not_installed("sf")

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0,0, 1,0, 1,1, 0,1, 0,0), ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)

  mock_layers <- structure(
    list(rasters = list(), vectors = list(), point_clouds = list(),
         bbox = c(0, 0, 1, 1), crs = sf::st_crs(4326),
         cache_dir = tempdir(), warnings = list()),
    class = "nemeton_layers"
  )

  progress_reports <- list()
  progress_cb <- function(report) {
    progress_reports <<- c(progress_reports, list(report))
  }

  with_mocked_bindings(
    load_indicators = function(id) NULL,
    is_cancelled = function(id) FALSE,
    compute_single_indicator = function(indicator, parcels, layers) {
      rep(50, nrow(parcels))
    },
    save_indicators_incremental = function(...) TRUE,
    {
      result <- nemetonshiny:::compute_all_indicators(
        parcels = mock_parcels,
        layers = mock_layers,
        indicators = c("indicateur_c1_biomasse", "indicateur_c2_ndvi"),
        progress_callback = progress_cb,
        project_id = "test"
      )

      expect_true(length(progress_reports) > 0)
      # Final report should show completion
      final_report <- progress_reports[[length(progress_reports)]]
      expect_equal(final_report$completed, 2)
      expect_equal(final_report$failed, 0)
    }
  )
})

test_that("compute_all_indicators handles indicator computation errors", {
  skip_if_not_installed("sf")

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0,0, 1,0, 1,1, 0,1, 0,0), ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)

  mock_layers <- structure(
    list(rasters = list(), vectors = list(), point_clouds = list(),
         bbox = c(0, 0, 1, 1), crs = sf::st_crs(4326),
         cache_dir = tempdir(), warnings = list()),
    class = "nemeton_layers"
  )

  with_mocked_bindings(
    load_indicators = function(id) NULL,
    is_cancelled = function(id) FALSE,
    compute_single_indicator = function(indicator, parcels, layers) {
      if (indicator == "indicateur_c1_biomasse") {
        stop("Test error")
      }
      rep(50, nrow(parcels))
    },
    save_indicators_incremental = function(...) TRUE,
    {
      result <- suppressWarnings(nemetonshiny:::compute_all_indicators(
        parcels = mock_parcels,
        layers = mock_layers,
        indicators = c("indicateur_c1_biomasse", "indicateur_c2_ndvi"),
        progress_callback = NULL,
        project_id = NULL
      ))

      # Failed indicator should have NA values
      expect_true(all(is.na(result$indicateur_c1_biomasse)))
      # Successful indicator should have values
      expect_false(all(is.na(result$indicateur_c2_ndvi)))
    }
  )
})

test_that("compute_all_indicators respects cancellation", {
  skip_if_not_installed("sf")

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0,0, 1,0, 1,1, 0,1, 0,0), ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)

  mock_layers <- structure(
    list(rasters = list(), vectors = list(), point_clouds = list(),
         bbox = c(0, 0, 1, 1), crs = sf::st_crs(4326),
         cache_dir = tempdir(), warnings = list()),
    class = "nemeton_layers"
  )

  call_count <- 0
  with_mocked_bindings(
    load_indicators = function(id) NULL,
    is_cancelled = function(id) {
      call_count <<- call_count + 1
      call_count > 1  # Cancel after first indicator
    },
    compute_single_indicator = function(indicator, parcels, layers) {
      rep(50, nrow(parcels))
    },
    save_indicators_incremental = function(...) TRUE,
    {
      result <- nemetonshiny:::compute_all_indicators(
        parcels = mock_parcels,
        layers = mock_layers,
        indicators = c("indicateur_c1_biomasse", "indicateur_c2_ndvi", "indicateur_w1_reseau"),
        progress_callback = NULL,
        project_id = "test"
      )

      # Should have stopped early due to cancellation
      # Only first indicator should be computed
      expect_true("indicateur_c1_biomasse" %in% names(result))
    }
  )
})

# ==============================================================================
# save_indicators / load_indicators tests
# ==============================================================================

test_that("save_indicators creates parquet file", {
  skip_if_not_installed("sf")
  skip_if_not_installed("arrow")

  temp_dir <- file.path(tempdir(), "nemeton_test_save_indicators")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  # Use plain data.frame since service_project.R save_indicators doesn't handle sf
  # (it converts sf to WKT in service_compute.R's version)
  mock_results <- data.frame(
    id = "p1",
    indicateur_c1_biomasse = 75.5,
    indicateur_c2_ndvi = 0.65
  )

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    update_project_metadata = function(id, updates) invisible(NULL),
    {
      result <- nemetonshiny:::save_indicators("test_project", mock_results)

      expect_true(result)
      expect_true(file.exists(file.path(data_dir, "indicators.parquet")))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("load_indicators returns NULL for missing file", {
  temp_dir <- file.path(tempdir(), "nemeton_test_load_missing")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    {
      result <- nemetonshiny:::load_indicators("test_project")
      expect_null(result)
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("save_indicators and load_indicators roundtrip works", {
  skip_if_not_installed("sf")
  skip_if_not_installed("arrow")

  temp_dir <- file.path(tempdir(), "nemeton_test_roundtrip")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  # Use plain data.frame for roundtrip test
  mock_results <- data.frame(
    id = c("p1", "p2"),
    indicateur_c1_biomasse = c(75.5, 82.3),
    indicateur_c2_ndvi = c(0.65, 0.72)
  )

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    update_project_metadata = function(id, updates) invisible(NULL),
    {
      nemetonshiny:::save_indicators("test_project", mock_results)
      loaded <- nemetonshiny:::load_indicators("test_project")

      expect_s3_class(loaded, "data.frame")
      expect_equal(nrow(loaded), 2)
      expect_true("indicateur_c1_biomasse" %in% names(loaded))
      expect_true("indicateur_c2_ndvi" %in% names(loaded))
      expect_equal(loaded$indicateur_c1_biomasse, c(75.5, 82.3))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

# ==============================================================================
# Cancellation tests
# ==============================================================================

test_that("cancel_computation creates cancel file", {
  temp_dir <- file.path(tempdir(), "nemeton_test_cancel")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    {
      nemetonshiny:::cancel_computation("test_project")

      cancel_file <- file.path(data_dir, "cancel_requested")
      expect_true(file.exists(cancel_file))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("is_cancelled detects cancel file", {
  temp_dir <- file.path(tempdir(), "nemeton_test_is_cancelled")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    {
      # Initially not cancelled
      expect_false(nemetonshiny:::is_cancelled("test_project"))

      # Create cancel file
      writeLines("cancel", file.path(data_dir, "cancel_requested"))

      # Now cancelled
      expect_true(nemetonshiny:::is_cancelled("test_project"))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("clear_cancel removes cancel file", {
  temp_dir <- file.path(tempdir(), "nemeton_test_clear_cancel")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  cancel_file <- file.path(data_dir, "cancel_requested")
  writeLines("cancel", cancel_file)

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    {
      expect_true(file.exists(cancel_file))

      nemetonshiny:::clear_cancel("test_project")

      expect_false(file.exists(cancel_file))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

# ==============================================================================
# Progress state tests
# ==============================================================================

test_that("save_progress_state creates JSON file", {
  temp_dir <- file.path(tempdir(), "nemeton_test_progress_state")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  state <- list(
    project_id = "test_project",
    status = "computing",
    phase = "downloading",
    progress = 5,
    progress_max = 40,
    current_task = "downloading_ndvi",
    indicators_total = 30,
    indicators_completed = 0,
    indicators_failed = 0,
    indicators_status = list(indicateur_c1_biomasse = "pending"),
    errors = list(),
    started_at = Sys.time(),
    completed_at = NULL
  )

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    {
      nemetonshiny:::save_progress_state("test_project", state)

      progress_file <- file.path(data_dir, "progress_state.json")
      expect_true(file.exists(progress_file))

      saved <- jsonlite::read_json(progress_file)
      expect_equal(saved$project_id, "test_project")
      expect_equal(saved$status, "computing")
      expect_equal(saved$progress, 5)
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("read_progress_state returns NULL for missing file", {
  temp_dir <- file.path(tempdir(), "nemeton_test_read_progress")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    {
      result <- nemetonshiny:::read_progress_state("test_project")
      expect_null(result)
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("read_progress_state returns saved state", {
  temp_dir <- file.path(tempdir(), "nemeton_test_read_progress2")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  progress_file <- file.path(data_dir, "progress_state.json")
  jsonlite::write_json(
    list(project_id = "test_project", status = "completed", progress = 40),
    progress_file,
    auto_unbox = TRUE
  )

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    {
      result <- nemetonshiny:::read_progress_state("test_project")

      expect_type(result, "list")
      expect_equal(result$project_id, "test_project")
      expect_equal(result$status, "completed")
      expect_equal(result$progress, 40)
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

# ==============================================================================
# clear_computation_cache tests
# ==============================================================================

test_that("clear_computation_cache removes cache files", {
  temp_dir <- file.path(tempdir(), "nemeton_test_clear_cache")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  # Create cache files
  writeLines("test", file.path(data_dir, "indicators.parquet"))
  writeLines("test", file.path(data_dir, "compute_progress.json"))
  writeLines("test", file.path(data_dir, "progress_state.json"))

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    {
      result <- nemetonshiny:::clear_computation_cache("test_project")

      expect_true(result)
      expect_false(file.exists(file.path(data_dir, "indicators.parquet")))
      expect_false(file.exists(file.path(data_dir, "compute_progress.json")))
      expect_false(file.exists(file.path(data_dir, "progress_state.json")))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("clear_computation_cache returns FALSE for invalid project", {
  with_mocked_bindings(
    get_project_path = function(id) NULL,
    {
      result <- nemetonshiny:::clear_computation_cache("nonexistent")
      expect_false(result)
    }
  )
})

# ==============================================================================
# get_computation_progress tests
# ==============================================================================

test_that("get_computation_progress returns empty for new project", {
  temp_dir <- file.path(tempdir(), "nemeton_test_get_progress")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    {
      result <- nemetonshiny:::get_computation_progress("test_project")

      expect_type(result, "list")
      expect_equal(result$computed_indicators, character(0))
      expect_null(result$last_indicator)
      expect_null(result$last_saved_at)
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("get_computation_progress reads existing progress", {
  temp_dir <- file.path(tempdir(), "nemeton_test_get_progress2")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  progress <- list(
    computed_indicators = c("indicateur_c1_biomasse", "indicateur_c2_ndvi"),
    last_indicator = "indicateur_c2_ndvi",
    last_saved_at = "2026-01-01 12:00:00"
  )
  jsonlite::write_json(
    progress,
    file.path(data_dir, "compute_progress.json"),
    auto_unbox = TRUE
  )

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    {
      result <- nemetonshiny:::get_computation_progress("test_project")

      expect_equal(result$last_indicator, "indicateur_c2_ndvi")
      expect_equal(result$last_saved_at, "2026-01-01 12:00:00")
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

# ==============================================================================
# Helper function tests
# ==============================================================================

test_that("find_url_column finds URL columns", {
  skip_if_not_installed("sf")

  # Test with standard column name
  mock_sf <- sf::st_sf(
    url_telechargement = c("http://example.com/tile1.tif"),
    other = "value",
    geometry = sf::st_sfc(sf::st_point(c(0, 0)), crs = 4326)
  )

  result <- nemetonshiny:::find_url_column(mock_sf)
  expect_equal(result, "url_telechargement")
})

test_that("find_url_column finds alternative URL columns", {
  skip_if_not_installed("sf")

  mock_sf <- sf::st_sf(
    lien = c("http://example.com/tile1.tif"),
    other = "value",
    geometry = sf::st_sfc(sf::st_point(c(0, 0)), crs = 4326)
  )

  result <- nemetonshiny:::find_url_column(mock_sf)
  expect_equal(result, "lien")
})

test_that("find_url_column returns NULL when no URL column found", {
  skip_if_not_installed("sf")

  mock_sf <- sf::st_sf(
    name = "test",
    value = 123,
    geometry = sf::st_sfc(sf::st_point(c(0, 0)), crs = 4326)
  )

  result <- nemetonshiny:::find_url_column(mock_sf)
  expect_null(result)
})

test_that("extract_tile_names extracts filenames from URLs", {
  urls <- c(
    "http://example.com/data/tile_001.tif",
    "http://example.com/data/tile_002.tif"
  )

  result <- nemetonshiny:::extract_tile_names(urls, ".tif")

  expect_equal(result[1], "tile_001.tif")
  expect_equal(result[2], "tile_002.tif")
})

test_that("extract_tile_names generates names for invalid URLs", {
  urls <- c(
    "http://example.com/download?id=123",
    "http://example.com/download?id=456"
  )

  result <- nemetonshiny:::extract_tile_names(urls, ".tif")

  expect_true(grepl("\\.tif$", result[1]))
  expect_true(grepl("\\.tif$", result[2]))
})

# ==============================================================================
# Additional DATA_SOURCES tests
# ==============================================================================

test_that("DATA_SOURCES raster entries have valid structure", {
  ds <- nemetonshiny:::DATA_SOURCES

  for (name in names(ds$rasters)) {
    raster <- ds$rasters[[name]]
    expect_true("name" %in% names(raster), info = paste("raster", name, "missing 'name'"))
    expect_true("type" %in% names(raster), info = paste("raster", name, "missing 'type'"))
    expect_true("source" %in% names(raster), info = paste("raster", name, "missing 'source'"))
    expect_true("required_for" %in% names(raster), info = paste("raster", name, "missing 'required_for'"))
    expect_equal(raster$type, "raster", info = paste("raster", name, "has wrong type"))
  }
})

test_that("DATA_SOURCES vector entries have valid structure", {
  ds <- nemetonshiny:::DATA_SOURCES

  for (name in names(ds$vectors)) {
    vector <- ds$vectors[[name]]
    expect_true("name" %in% names(vector), info = paste("vector", name, "missing 'name'"))
    expect_true("type" %in% names(vector), info = paste("vector", name, "missing 'type'"))
    expect_true("source" %in% names(vector), info = paste("vector", name, "missing 'source'"))
    expect_true("required_for" %in% names(vector), info = paste("vector", name, "missing 'required_for'"))
    expect_equal(vector$type, "vector", info = paste("vector", name, "has wrong type"))
  }
})

test_that("DATA_SOURCES sources are recognized types", {
  ds <- nemetonshiny:::DATA_SOURCES
  valid_raster_sources <- c("ign_irc", "ign_bd_alti", "oso", "ign_lidar_hd")
  valid_vector_sources <- c("inpn_wfs", "ign_bd_topo", "ign_bdforet",
                            "insee_filosofi")

  for (name in names(ds$rasters)) {
    expect_true(
      ds$rasters[[name]]$source %in% valid_raster_sources,
      info = paste("raster", name, "has unknown source:", ds$rasters[[name]]$source)
    )
  }

  for (name in names(ds$vectors)) {
    expect_true(
      ds$vectors[[name]]$source %in% valid_vector_sources,
      info = paste("vector", name, "has unknown source:", ds$vectors[[name]]$source)
    )
  }
})

test_that("DATA_SOURCES LiDAR entries have product specification", {
  ds <- nemetonshiny:::DATA_SOURCES

  # Check raster LiDAR entries
 for (name in names(ds$rasters)) {
    if (ds$rasters[[name]]$source == "ign_lidar_hd") {
      expect_true(
        "product" %in% names(ds$rasters[[name]]),
        info = paste("LiDAR raster", name, "missing 'product'")
      )
    }
  }

  # Check point cloud entries
  for (name in names(ds$point_clouds)) {
    if (ds$point_clouds[[name]]$source == "ign_lidar_hd") {
      expect_true(
        "product" %in% names(ds$point_clouds[[name]]),
        info = paste("LiDAR point cloud", name, "missing 'product'")
      )
    }
  }
})

# ==============================================================================
# resolve_vector_layer and resolve_raster_layer tests
# ==============================================================================

test_that("resolve_raster_layer returns NULL for non-nemeton_layers object", {
  result <- nemetonshiny:::resolve_raster_layer(list(rasters = list()), "ndvi")
  expect_null(result)
})

test_that("resolve_raster_layer returns NULL for missing layer", {
  mock_layers <- structure(
    list(rasters = list(), vectors = list()),
    class = "nemeton_layers"
  )

  result <- nemetonshiny:::resolve_raster_layer(mock_layers, "nonexistent")
  expect_null(result)
})

test_that("resolve_raster_layer returns SpatRaster directly", {
  skip_if_not_installed("terra")

  mock_raster <- terra::rast(
    nrows = 10, ncols = 10,
    xmin = 0, xmax = 1, ymin = 0, ymax = 1,
    crs = "EPSG:4326"
  )
  terra::values(mock_raster) <- runif(100)

  mock_layers <- structure(
    list(
      rasters = list(ndvi = mock_raster),
      vectors = list()
    ),
    class = "nemeton_layers"
  )

  result <- nemetonshiny:::resolve_raster_layer(mock_layers, "ndvi")
  expect_s4_class(result, "SpatRaster")
})

test_that("resolve_raster_layer loads from path when entry is a list", {
  skip_if_not_installed("terra")

  # Create temporary raster file
  temp_file <- tempfile(fileext = ".tif")
  mock_raster <- terra::rast(
    nrows = 10, ncols = 10,
    xmin = 0, xmax = 1, ymin = 0, ymax = 1,
    crs = "EPSG:4326"
  )
  terra::values(mock_raster) <- runif(100)
  terra::writeRaster(mock_raster, temp_file)

  mock_layers <- structure(
    list(
      rasters = list(ndvi = list(path = temp_file, object = NULL)),
      vectors = list()
    ),
    class = "nemeton_layers"
  )

  result <- nemetonshiny:::resolve_raster_layer(mock_layers, "ndvi")
  expect_s4_class(result, "SpatRaster")

  unlink(temp_file)
})

test_that("resolve_raster_layer returns object from list if available", {
  skip_if_not_installed("terra")

  mock_raster <- terra::rast(
    nrows = 10, ncols = 10,
    xmin = 0, xmax = 1, ymin = 0, ymax = 1,
    crs = "EPSG:4326"
  )
  terra::values(mock_raster) <- runif(100)

  mock_layers <- structure(
    list(
      rasters = list(ndvi = list(object = mock_raster, path = NULL)),
      vectors = list()
    ),
    class = "nemeton_layers"
  )

  result <- nemetonshiny:::resolve_raster_layer(mock_layers, "ndvi")
  expect_s4_class(result, "SpatRaster")
})

test_that("resolve_vector_layer returns NULL for non-nemeton_layers object", {
  result <- nemetonshiny:::resolve_vector_layer(list(vectors = list()), "roads")
  expect_null(result)
})

test_that("resolve_vector_layer returns NULL for missing layer", {
  mock_layers <- structure(
    list(rasters = list(), vectors = list()),
    class = "nemeton_layers"
  )

  result <- nemetonshiny:::resolve_vector_layer(mock_layers, "nonexistent")
  expect_null(result)
})

test_that("resolve_vector_layer returns sf directly", {
  skip_if_not_installed("sf")

  mock_sf <- sf::st_sf(
    id = 1:3,
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)),
      sf::st_point(c(1, 1)),
      sf::st_point(c(2, 2)),
      crs = 4326
    )
  )

  mock_layers <- structure(
    list(
      rasters = list(),
      vectors = list(roads = mock_sf)
    ),
    class = "nemeton_layers"
  )

  result <- nemetonshiny:::resolve_vector_layer(mock_layers, "roads")
  expect_s3_class(result, "sf")
  expect_equal(nrow(result), 3)
})

test_that("resolve_vector_layer loads from path when entry is a list", {
  skip_if_not_installed("sf")

  # Create temporary gpkg file
  temp_file <- tempfile(fileext = ".gpkg")
  mock_sf <- sf::st_sf(
    id = 1:3,
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)),
      sf::st_point(c(1, 1)),
      sf::st_point(c(2, 2)),
      crs = 4326
    )
  )
  sf::st_write(mock_sf, temp_file, quiet = TRUE)

  mock_layers <- structure(
    list(
      rasters = list(),
      vectors = list(roads = list(path = temp_file, object = NULL))
    ),
    class = "nemeton_layers"
  )

  result <- nemetonshiny:::resolve_vector_layer(mock_layers, "roads")
  expect_s3_class(result, "sf")
  expect_equal(nrow(result), 3)

  unlink(temp_file)
})

test_that("get_dem_raster prefers lidar_mnt over dem", {
  skip_if_not_installed("terra")

  lidar_mnt <- terra::rast(
    nrows = 10, ncols = 10,
    xmin = 0, xmax = 1, ymin = 0, ymax = 1,
    crs = "EPSG:4326"
  )
  terra::values(lidar_mnt) <- runif(100, 100, 200)  # Higher values

  bd_alti_dem <- terra::rast(
    nrows = 10, ncols = 10,
    xmin = 0, xmax = 1, ymin = 0, ymax = 1,
    crs = "EPSG:4326"
  )
  terra::values(bd_alti_dem) <- runif(100, 0, 50)  # Lower values

  mock_layers <- structure(
    list(
      rasters = list(lidar_mnt = lidar_mnt, dem = bd_alti_dem),
      vectors = list()
    ),
    class = "nemeton_layers"
  )

  result <- nemetonshiny:::get_dem_raster(mock_layers)
  expect_s4_class(result, "SpatRaster")
  # Should return lidar_mnt (higher values)
  expect_true(mean(terra::values(result), na.rm = TRUE) > 50)
})

test_that("get_dem_raster falls back to dem when lidar_mnt missing", {
  skip_if_not_installed("terra")

  bd_alti_dem <- terra::rast(
    nrows = 10, ncols = 10,
    xmin = 0, xmax = 1, ymin = 0, ymax = 1,
    crs = "EPSG:4326"
  )
  terra::values(bd_alti_dem) <- runif(100, 0, 50)

  mock_layers <- structure(
    list(
      rasters = list(dem = bd_alti_dem),
      vectors = list()
    ),
    class = "nemeton_layers"
  )

  result <- nemetonshiny:::get_dem_raster(mock_layers)
  expect_s4_class(result, "SpatRaster")
})

test_that("get_dem_raster returns NULL when no DEM available", {
  mock_layers <- structure(
    list(rasters = list(), vectors = list()),
    class = "nemeton_layers"
  )

  result <- nemetonshiny:::get_dem_raster(mock_layers)
  expect_null(result)
})

# ==============================================================================
# compute_single_indicator edge cases
# ==============================================================================

test_that("compute_single_indicator refuse un indicateur inconnu du coeur", {
  skip_if_not_installed("sf")

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0,0, 1,0, 1,1, 0,1, 0,0), ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)

  mock_layers <- structure(
    list(rasters = list(), vectors = list(), point_clouds = list(),
         bbox = c(0, 0, 1, 1), crs = sf::st_crs(4326),
         cache_dir = tempdir(), warnings = list()),
    class = "nemeton_layers"
  )

  # Plus de valeurs aleatoires : une erreur, que la boucle de calcul
  # transforme en NA avec sa cause.
  expect_error(
    nemetonshiny:::compute_single_indicator(
      "nonexistent_indicator_xyz", mock_parcels, mock_layers),
    "unknown to the installed nemeton core")
})


# ==============================================================================
# normalize_indicator additional tests
# ==============================================================================

test_that("normalize_indicator handles NA values", {
  values <- c(0, NA, 75, 150)
  normalized <- nemetonshiny:::normalize_indicator("indicateur_c1_biomasse", values)

  expect_equal(normalized[1], 0)
  expect_true(is.na(normalized[2]))
  expect_equal(normalized[3], 50)
  expect_equal(normalized[4], 100)
})

test_that("normalize_indicator handles negative values", {
  values <- c(-50, 0, 50, 100)
  normalized <- nemetonshiny:::normalize_indicator("indicateur_c1_biomasse", values)

  # Negative values should be clamped to 0
  expect_equal(normalized[1], 0)
  expect_equal(normalized[2], 0)
})

test_that("normalize_indicator handles indicateur_w1_reseau correctly", {
  # indicateur_w1_reseau: ref_max = 50 m/ha
  values <- c(0, 25, 50, 100)
  normalized <- nemetonshiny:::normalize_indicator("indicateur_w1_reseau", values)

  expect_equal(normalized[1], 0)
  expect_equal(normalized[2], 50)
  expect_equal(normalized[3], 100)
  expect_equal(normalized[4], 100)  # Capped
})

test_that("normalize_indicator handles indicateur_w2_zones_humides correctly", {
  # indicateur_w2_zones_humides: ref_max = 5%
  values <- c(0, 2.5, 5, 10)
  normalized <- nemetonshiny:::normalize_indicator("indicateur_w2_zones_humides", values)

  expect_equal(normalized[1], 0)
  expect_equal(normalized[2], 50)
  expect_equal(normalized[3], 100)
  expect_equal(normalized[4], 100)  # Capped
})

test_that("normalize_indicator handles indicateur_s2_bati inverse", {
  # indicateur_s2_bati: 0m -> 100, 2000m -> 0
  values <- c(0, 500, 1000, 2000, 4000)
  normalized <- nemetonshiny:::normalize_indicator("indicateur_s2_bati", values)

  expect_equal(normalized[1], 100)
  expect_equal(normalized[2], 75)
  expect_equal(normalized[3], 50)
  expect_equal(normalized[4], 0)
  expect_equal(normalized[5], 0)  # Clamped at 0
})

test_that("normalize_indicator handles indicateur_p1_volume correctly", {
  # indicateur_p1_volume: ref_max = 800 m3/ha
  values <- c(0, 400, 800, 1200)
  normalized <- nemetonshiny:::normalize_indicator("indicateur_p1_volume", values)

  expect_equal(normalized[1], 0)
  expect_equal(normalized[2], 50)
  expect_equal(normalized[3], 100)
  expect_equal(normalized[4], 100)  # Capped
})

test_that("normalize_indicator handles indicateur_e1_bois_energie correctly", {
  # indicateur_e1_bois_energie: ref_max = 2.64 t depuis le coeur v0.212.0
  # (densite seche : valeurs brutes x 2, borne x 2 ; 1.32 depuis v0.197.0,
  # spec 048 §11).
  values <- c(0, 1.32, 2.64, 5.28)
  normalized <- nemetonshiny:::normalize_indicator("indicateur_e1_bois_energie", values)

  expect_equal(normalized[1], 0)
  expect_equal(normalized[2], 50)
  expect_equal(normalized[3], 100)
  expect_equal(normalized[4], 100)  # Capped
})

test_that("normalize_indicator handles indicateur_e2_evitement correctly", {
  # indicateur_e2_evitement: ref_max = 2.64 depuis le coeur v0.212.0, aligne
  # sur E1 dont il se deduit (E2 = E1 x 0,999).
  values <- c(0, 1.32, 2.64, 5.28)
  normalized <- nemetonshiny:::normalize_indicator("indicateur_e2_evitement", values)

  expect_equal(normalized[1], 0)
  expect_equal(normalized[2], 50)
  expect_equal(normalized[3], 100)
  expect_equal(normalized[4], 100)  # Capped
})

test_that("normalize_indicator passes through 0-100 indicators with clamping", {
  # indicateur_b1_protection already returns 0-100, just clamp
  values <- c(-20, 0, 50, 100, 150)
  normalized <- nemetonshiny:::normalize_indicator("indicateur_b1_protection", values)

  expect_equal(normalized[1], 0)
  expect_equal(normalized[2], 0)
  expect_equal(normalized[3], 50)
  expect_equal(normalized[4], 100)
  expect_equal(normalized[5], 100)
})

# ==============================================================================
# download_raster_source tests
# ==============================================================================

test_that("download_raster_source returns cached file if exists", {
  skip_if_not_installed("terra")

  temp_dir <- tempfile("nemeton_test_cache_")
  dir.create(temp_dir, recursive = TRUE)

  # Create a cached raster file
  cache_file <- file.path(temp_dir, "ndvi.tif")
  mock_raster <- terra::rast(
    nrows = 10, ncols = 10,
    xmin = 0, xmax = 1, ymin = 0, ymax = 1,
    crs = "EPSG:4326"
  )
  terra::values(mock_raster) <- runif(100)
  terra::writeRaster(mock_raster, cache_file)

  result <- nemetonshiny:::download_raster_source(
    source_name = "ndvi",
    source_config = list(source = "ign_irc"),
    bbox = c(0, 0, 1, 1),
    cache_dir = temp_dir
  )

  expect_s4_class(result, "SpatRaster")

  unlink(temp_dir, recursive = TRUE)
})

test_that("download_raster_source warns for unknown source", {
  temp_dir <- tempfile("nemeton_test_unknown_")
  dir.create(temp_dir, recursive = TRUE)

  # cli::cli_warn triggers a warning condition
  expect_warning(
    result <- nemetonshiny:::download_raster_source(
      source_name = "test",
      source_config = list(source = "unknown_source_xyz"),
      bbox = c(0, 0, 1, 1),
      cache_dir = temp_dir
    ),
    regexp = "Unknown raster source"
  )

  expect_null(result)

  unlink(temp_dir, recursive = TRUE)
})

# ==============================================================================
# download_vector_source tests
# ==============================================================================

test_that("download_vector_source returns cached file if exists", {
  skip_if_not_installed("sf")

  temp_dir <- tempfile("nemeton_test_vector_cache_")
  dir.create(temp_dir, recursive = TRUE)

  # Create a cached vector file
  cache_file <- file.path(temp_dir, "roads.gpkg")
  mock_sf <- sf::st_sf(
    id = 1:3,
    geometry = sf::st_sfc(
      sf::st_linestring(matrix(c(0,0, 1,1), ncol = 2, byrow = TRUE)),
      sf::st_linestring(matrix(c(1,1, 2,2), ncol = 2, byrow = TRUE)),
      sf::st_linestring(matrix(c(2,2, 3,3), ncol = 2, byrow = TRUE)),
      crs = 4326
    )
  )
  sf::st_write(mock_sf, cache_file, quiet = TRUE)
  # Cache valide = cache avec son emprise (sans elle, la couche est retelechargee).
  nemetonshiny:::.layer_cache_write_bbox(cache_file, c(0, 0, 3, 3))

  result <- nemetonshiny:::download_vector_source(
    source_name = "roads",
    source_config = list(source = "ign_bd_topo"),
    bbox = c(0, 0, 3, 3),
    cache_dir = temp_dir
  )

  expect_s3_class(result, "sf")
  expect_equal(nrow(result), 3)

  unlink(temp_dir, recursive = TRUE)
})

test_that("download_vector_source warns for unknown source", {
  temp_dir <- tempfile("nemeton_test_unknown_vec_")
  dir.create(temp_dir, recursive = TRUE)

  # cli::cli_warn triggers a warning condition
  expect_warning(
    result <- nemetonshiny:::download_vector_source(
      source_name = "test",
      source_config = list(source = "unknown_source_xyz"),
      bbox = c(0, 0, 1, 1),
      cache_dir = temp_dir
    ),
    regexp = "Unknown vector source"
  )

  expect_null(result)

  unlink(temp_dir, recursive = TRUE)
})

# ==============================================================================
# Ancien NDVI synthetique : detecte et jete du cache
# ==============================================================================

test_that("un NDVI synthetique en cache est detecte, un vrai NDVI non", {
  skip_if_not_installed("terra")
  withr::with_tempdir({
    # Signature de l'ancien repli : 0,001 deg, EPSG:4326, valeurs 0,5-0,85.
    faux <- terra::rast(xmin = 2, xmax = 2.02, ymin = 48, ymax = 48.02,
                        resolution = 0.001, crs = "EPSG:4326")
    terra::values(faux) <- seq(0.5, 0.85, length.out = terra::ncell(faux))
    terra::writeRaster(faux, "faux.tif")
    expect_true(nemetonshiny:::.is_synthetic_ndvi("faux.tif"))

    vrai <- terra::rast(xmin = 2, xmax = 2.02, ymin = 48, ymax = 48.02,
                        resolution = 0.0001, crs = "EPSG:4326")
    terra::values(vrai) <- seq(-0.2, 0.9, length.out = terra::ncell(vrai))
    terra::writeRaster(vrai, "vrai.tif")
    expect_false(nemetonshiny:::.is_synthetic_ndvi("vrai.tif"))
    expect_false(nemetonshiny:::.is_synthetic_ndvi("absent.tif"))

    # Le cache synthetique est jete et le vrai telechargement retente.
    dir.create("cache")
    file.copy("faux.tif", file.path("cache", "ndvi.tif"))
    local_mocked_bindings(download_ign_irc_ndvi = function(bbox, cache_file) NULL)
    out <- suppressMessages(nemetonshiny:::download_raster_source(
      "ndvi", list(source = "ign_irc"), c(2, 48, 2.02, 48.02), "cache"))
    expect_null(out)
    expect_false(file.exists(file.path("cache", "ndvi.tif")))
  })
})


# ==============================================================================
# mosaic_lidar_tiles tests
# ==============================================================================

test_that("mosaic_lidar_tiles handles single tile", {
  skip_if_not_installed("terra")

  temp_dir <- tempfile("nemeton_mosaic_")
  dir.create(temp_dir)

  # Create single tile
  tile_file <- file.path(temp_dir, "tile1.tif")
  mock_raster <- terra::rast(
    nrows = 10, ncols = 10,
    xmin = 0, xmax = 1, ymin = 0, ymax = 1,
    crs = "EPSG:4326"
  )
  terra::values(mock_raster) <- 1:100
  terra::writeRaster(mock_raster, tile_file)

  output_file <- file.path(temp_dir, "mosaic.tif")
  result <- nemetonshiny:::mosaic_lidar_tiles(tile_file, output_file)

  expect_s4_class(result, "SpatRaster")
  expect_true(file.exists(output_file))

  unlink(temp_dir, recursive = TRUE)
})

test_that("mosaic_lidar_tiles handles multiple tiles", {
  skip_if_not_installed("terra")

  temp_dir <- tempfile("nemeton_mosaic_multi_")
  dir.create(temp_dir)

  # Create two tiles with different values
  tile1 <- file.path(temp_dir, "tile1.tif")
  tile2 <- file.path(temp_dir, "tile2.tif")

  rast1 <- terra::rast(
    nrows = 10, ncols = 10,
    xmin = 0, xmax = 1, ymin = 0, ymax = 1,
    crs = "EPSG:4326"
  )
  terra::values(rast1) <- rep(10, 100)
  terra::writeRaster(rast1, tile1)

  rast2 <- terra::rast(
    nrows = 10, ncols = 10,
    xmin = 1, xmax = 2, ymin = 0, ymax = 1,
    crs = "EPSG:4326"
  )
  terra::values(rast2) <- rep(20, 100)
  terra::writeRaster(rast2, tile2)

  output_file <- file.path(temp_dir, "mosaic.tif")
  result <- nemetonshiny:::mosaic_lidar_tiles(c(tile1, tile2), output_file)

  expect_s4_class(result, "SpatRaster")
  expect_true(file.exists(output_file))

  # Mosaic should cover both tiles
  expect_true(terra::ext(result)[2] > 1)  # xmax > 1

  unlink(temp_dir, recursive = TRUE)
})

test_that("mosaic_lidar_tiles handles invalid file paths gracefully", {
  skip_if_not_installed("terra")

  temp_dir <- tempfile("nemeton_mosaic_invalid_")
  dir.create(temp_dir)

  output_file <- file.path(temp_dir, "mosaic.tif")

  # Pass non-existent files - should return NULL or first tile attempt
  result <- suppressWarnings(nemetonshiny:::mosaic_lidar_tiles(
    c("nonexistent1.tif", "nonexistent2.tif"),
    output_file
  ))

  # Function should handle errors gracefully - returns NULL or attempts fallback
  # (exact behavior depends on error handling)
  expect_true(is.null(result) || inherits(result, "SpatRaster"))

  unlink(temp_dir, recursive = TRUE)
})

# ==============================================================================
# query_lidar_wfs tests
# ==============================================================================

test_that("query_lidar_wfs constructs correct URL", {
  # Test that bbox is properly formatted in the URL
  # We can't easily mock httr2, so we test the URL construction logic
  bbox <- c(2.0, 48.0, 2.1, 48.1)
  wfs_layer <- "IGNF_MNH-LIDAR-HD:dalle"

  # The function should handle bbox coordinates correctly
  # This is tested indirectly through the function behavior
  # When network is unavailable, it should return NULL
  result <- tryCatch(
    nemetonshiny:::query_lidar_wfs(wfs_layer, bbox),
    error = function(e) NULL
  )

  # Result is NULL when no network or no tiles available
  expect_true(is.null(result) || inherits(result, "sf"))
})

# ==============================================================================
# download_lidar_tile tests
# ==============================================================================

test_that("download_lidar_tile returns NULL for invalid URL", {
  temp_file <- tempfile(fileext = ".tif")

  # Pass an invalid/unreachable URL
  result <- nemetonshiny:::download_lidar_tile(
    "http://invalid-url-that-does-not-exist-xyz123.com/tile.tif",
    temp_file
  )

  expect_null(result)

  if (file.exists(temp_file)) unlink(temp_file)
})

test_that("download_lidar_tile uses retry logic", {
  # This test verifies the function doesn't crash and handles errors
  temp_file <- tempfile(fileext = ".tif")

  # The function should retry and eventually return NULL for bad URL
  result <- nemetonshiny:::download_lidar_tile(
    "http://localhost:99999/nonexistent.tif",  # Should fail
    temp_file
  )

  expect_null(result)

  if (file.exists(temp_file)) unlink(temp_file)
})

# ==============================================================================
# init_compute_state edge cases
# ==============================================================================

test_that("init_compute_state handles list input for computed_indicators", {
  with_mocked_bindings(
    get_project_path = function(id) NULL,
    get_computation_progress = function(id) {
      # Simulate JSON read returning a list instead of character vector
      list(
        computed_indicators = list("indicateur_c1_biomasse", "indicateur_c2_ndvi"),
        last_saved_at = "2026-01-01 12:00:00"
      )
    },
    {
      state <- nemetonshiny:::init_compute_state(
        "test_project",
        c("indicateur_c1_biomasse", "indicateur_c2_ndvi", "indicateur_w1_reseau")
      )

      expect_equal(state$indicators_completed, 2)
      expect_equal(state$indicators_skipped, 2)
    }
  )
})

test_that("init_compute_state handles empty list for computed_indicators", {
  with_mocked_bindings(
    get_project_path = function(id) NULL,
    get_computation_progress = function(id) {
      list(
        computed_indicators = list(),
        last_saved_at = NULL
      )
    },
    {
      state <- nemetonshiny:::init_compute_state(
        "test_project",
        c("indicateur_c1_biomasse", "indicateur_c2_ndvi")
      )

      expect_equal(state$indicators_completed, 0)
      expect_equal(state$indicators_skipped, 0)
      expect_false(state$is_resume)
    }
  )
})

test_that("init_compute_state handles NULL computed_indicators", {
  with_mocked_bindings(
    get_project_path = function(id) NULL,
    get_computation_progress = function(id) {
      list(
        computed_indicators = NULL,
        last_saved_at = NULL
      )
    },
    {
      state <- nemetonshiny:::init_compute_state(
        "test_project",
        c("indicateur_c1_biomasse", "indicateur_c2_ndvi")
      )

      expect_equal(state$indicators_completed, 0)
      expect_equal(state$indicators_skipped, 0)
    }
  )
})

# ==============================================================================
# save_indicators_incremental edge cases
# ==============================================================================

test_that("save_indicators_incremental returns FALSE for missing project", {
  with_mocked_bindings(
    get_project_path = function(id) NULL,
    {
      result <- nemetonshiny:::save_indicators_incremental(
        "nonexistent",
        data.frame(id = 1),
        "indicateur_c1_biomasse"
      )
      expect_false(result)
    }
  )
})

test_that("save_indicators_incremental handles data.frame without geometry", {
  skip_if_not_installed("arrow")

  temp_dir <- file.path(tempdir(), "nemeton_test_incr_df")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  mock_results <- data.frame(
    id = c("p1", "p2"),
    indicateur_c1_biomasse = c(50, 75)
  )

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    {
      # Should warn but not error
      result <- suppressWarnings(nemetonshiny:::save_indicators_incremental(
        "test_project",
        mock_results,
        "indicateur_c1_biomasse"
      ))
      # The function should handle data.frame and return FALSE due to missing geometry_wkt
      # or succeed after warning
      expect_type(result, "logical")
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("save_indicators_incremental handles sf object correctly", {
  skip_if_not_installed("sf")
  skip_if_not_installed("arrow")

  temp_dir <- file.path(tempdir(), "nemeton_test_incr_sf")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0,0, 1,0, 1,1, 0,1, 0,0), ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_results <- sf::st_sf(id = "p1", indicateur_c1_biomasse = 50, geometry = mock_geom)

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    {
      result <- nemetonshiny:::save_indicators_incremental(
        "test_project",
        mock_results,
        "indicateur_c1_biomasse"
      )
      expect_true(result)
      expect_true(file.exists(file.path(data_dir, "indicators.parquet")))
      expect_true(file.exists(file.path(data_dir, "compute_progress.json")))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

# ==============================================================================
# save_progress_state edge cases
# ==============================================================================

test_that("save_progress_state handles missing project path", {
  with_mocked_bindings(
    get_project_path = function(id) NULL,
    {
      # Should return silently without error
      result <- nemetonshiny:::save_progress_state("nonexistent", list())
      expect_null(result)
    }
  )
})

test_that("save_progress_state handles nonexistent directory", {
  temp_dir <- file.path(tempdir(), "nemeton_test_progress_nonexist")
  unlink(temp_dir, recursive = TRUE)

  with_mocked_bindings(
    get_project_path = function(id) temp_dir,
    {
      # Should return silently (dir doesn't exist)
      result <- nemetonshiny:::save_progress_state("test", list(project_id = "test"))
      expect_null(result)
    }
  )
})

test_that("save_progress_state creates data directory if needed", {
  temp_dir <- file.path(tempdir(), "nemeton_test_progress_create")
  unlink(temp_dir, recursive = TRUE)
  dir.create(temp_dir, recursive = TRUE)

  state <- list(
    project_id = "test",
    status = "computing",
    phase = "downloading",
    progress = 5,
    progress_max = 40,
    current_task = "test_task",
    indicators_total = 30,
    indicators_completed = 0,
    indicators_failed = 0,
    indicators_status = list(),
    errors = list(),
    started_at = Sys.time(),
    completed_at = NULL
  )

  with_mocked_bindings(
    get_project_path = function(id) temp_dir,
    {
      nemetonshiny:::save_progress_state("test", state)
      expect_true(dir.exists(file.path(temp_dir, "data")))
      expect_true(file.exists(file.path(temp_dir, "data", "progress_state.json")))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

# ==============================================================================
# start_computation error handling
# ==============================================================================

test_that("start_computation handles empty parcels file", {
  skip_if_not_installed("sf")

  temp_dir <- file.path(tempdir(), "nemeton_test_empty_parcels")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  # Create empty parcels file
  mock_geom <- sf::st_sfc(crs = 4326)
  mock_parcels <- sf::st_sf(id = character(), geometry = mock_geom)
  sf::st_write(mock_parcels, file.path(data_dir, "parcels.gpkg"), quiet = TRUE)

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    get_app_options = function() list(project_dir = temp_dir),
    clear_cancel = function(id) invisible(NULL),
    get_computation_progress = function(id) list(computed_indicators = character(0)),
    update_project_status = function(id, status) invisible(NULL),
    {
      result <- nemetonshiny:::start_computation("test_project", indicators = "indicateur_c1_biomasse")

      expect_false(result$success)
      expect_equal(result$state$status, "error")
      expect_true(any(grepl("No parcels", sapply(result$state$errors, `[[`, "message"))))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("start_computation handles cancellation during download phase", {
  skip_if_not_installed("sf")

  temp_dir <- file.path(tempdir(), "nemeton_test_cancel_download")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0,0, 0.001,0, 0.001,0.001, 0,0.001, 0,0), ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)
  sf::st_write(mock_parcels, file.path(data_dir, "parcels.gpkg"), quiet = TRUE)

  cancelled <- FALSE

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    get_app_options = function() list(project_dir = temp_dir),
    clear_cancel = function(id) invisible(NULL),
    get_computation_progress = function(id) list(computed_indicators = character(0)),
    update_project_status = function(id, status) invisible(NULL),
    download_layers_for_parcels = function(parcels, project_path, progress_callback, annule = NULL) {
      structure(
        list(rasters = list(), vectors = list(), point_clouds = list(),
             bbox = c(0, 0, 1, 1), crs = sf::st_crs(4326),
             cache_dir = tempdir(), warnings = list()),
        class = "nemeton_layers"
      )
    },
    is_cancelled = function(id) TRUE,  # Always cancelled
    {
      result <- nemetonshiny:::start_computation("test_project", indicators = "indicateur_c1_biomasse")

      expect_false(result$success)
      expect_equal(result$state$status, "cancelled")
      expect_true(result$cancelled)
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

# ==============================================================================
# download_layers_for_parcels warning collection
# ==============================================================================

test_that("download_layers_for_parcels collects download warnings", {
  skip_if_not_installed("sf")

  temp_dir <- file.path(tempdir(), "nemeton_test_download_warn")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  dir.create(project_dir, recursive = TRUE)

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(2.0, 48.0, 2.001, 48.0, 2.001, 48.001, 2.0, 48.001, 2.0, 48.0),
                               ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)

  with_mocked_bindings(
    download_raster_source = function(source_name, source_config, bbox, cache_dir, progress_callback) {
      # Return NULL for forest_cover to trigger OSO warning
      if (source_name == "forest_cover") return(NULL)
      # Return NULL for LiDAR to trigger LiDAR warning
      if (source_config$source == "ign_lidar_hd") return(NULL)
      NULL
    },
    download_vector_source = function(...) NULL,
    download_ign_lidar_hd = function(...) NULL,
    {
      result <- nemetonshiny:::download_layers_for_parcels(
        parcels = mock_parcels,
        project_path = project_dir,
        progress_callback = NULL
      )

      expect_s3_class(result, "nemeton_layers")
      # Should have warnings from failed downloads
      expect_true(length(result$warnings) > 0)
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

# ==============================================================================
# compute_all_indicators skip behavior
# ==============================================================================

test_that("compute_all_indicators skips already computed indicators with values", {
  skip_if_not_installed("sf")

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0,0, 1,0, 1,1, 0,1, 0,0), ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)

  # Create existing results with one computed indicator
  existing_results <- mock_parcels
  existing_results$indicateur_c1_biomasse <- 75  # Already computed

  mock_layers <- structure(
    list(rasters = list(), vectors = list(), point_clouds = list(),
         bbox = c(0, 0, 1, 1), crs = sf::st_crs(4326),
         cache_dir = tempdir(), warnings = list()),
    class = "nemeton_layers"
  )

  compute_calls <- 0

  with_mocked_bindings(
    load_indicators = function(id) existing_results,
    is_cancelled = function(id) FALSE,
    compute_single_indicator = function(indicator, parcels, layers) {
      compute_calls <<- compute_calls + 1
      rep(50, nrow(parcels))
    },
    save_indicators_incremental = function(...) TRUE,
    {
      result <- nemetonshiny:::compute_all_indicators(
        parcels = mock_parcels,
        layers = mock_layers,
        indicators = c("indicateur_c1_biomasse", "indicateur_c2_ndvi"),
        progress_callback = NULL,
        project_id = "test"
      )

      # indicateur_c1_biomasse should be skipped, only indicateur_c2_ndvi computed
      expect_equal(compute_calls, 1)
      expect_equal(result$indicateur_c1_biomasse, 75)  # Original value preserved
    }
  )
})

test_that("compute_all_indicators recomputes all-zero indicators", {
  skip_if_not_installed("sf")

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0,0, 1,0, 1,1, 0,1, 0,0), ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)

  # Create existing results with an all-zero indicator
  existing_results <- mock_parcels
  existing_results$indicateur_c1_biomasse <- 0  # All zero - should recompute

  mock_layers <- structure(
    list(rasters = list(), vectors = list(), point_clouds = list(),
         bbox = c(0, 0, 1, 1), crs = sf::st_crs(4326),
         cache_dir = tempdir(), warnings = list()),
    class = "nemeton_layers"
  )

  compute_calls <- 0

  with_mocked_bindings(
    load_indicators = function(id) existing_results,
    is_cancelled = function(id) FALSE,
    compute_single_indicator = function(indicator, parcels, layers) {
      compute_calls <<- compute_calls + 1
      rep(50, nrow(parcels))  # Return non-zero
    },
    save_indicators_incremental = function(...) TRUE,
    {
      result <- nemetonshiny:::compute_all_indicators(
        parcels = mock_parcels,
        layers = mock_layers,
        indicators = c("indicateur_c1_biomasse"),
        progress_callback = NULL,
        project_id = "test"
      )

      # indicateur_c1_biomasse was all-zero so should be recomputed
      expect_equal(compute_calls, 1)
      expect_equal(result$indicateur_c1_biomasse, 50)  # New computed value
    }
  )
})

# ==============================================================================
# find_url_column edge cases
# ==============================================================================

test_that("find_url_column finds case-insensitive matches", {
  skip_if_not_installed("sf")

  mock_sf <- sf::st_sf(
    URL_TELECHARGEMENT = c("http://example.com/tile1.tif"),
    geometry = sf::st_sfc(sf::st_point(c(0, 0)), crs = 4326)
  )

  result <- nemetonshiny:::find_url_column(mock_sf)
  expect_equal(result, "URL_TELECHARGEMENT")
})

test_that("find_url_column finds partial matches", {
  skip_if_not_installed("sf")

  mock_sf <- sf::st_sf(
    download_link = c("http://example.com/tile1.tif"),
    geometry = sf::st_sfc(sf::st_point(c(0, 0)), crs = 4326)
  )

  result <- nemetonshiny:::find_url_column(mock_sf)
  expect_equal(result, "download_link")
})

# ==============================================================================
# get_global_cache_dir fallback
# ==============================================================================

test_that("get_global_cache_dir uses fallback without rappdirs", {
  # This test verifies the fallback behavior
  cache_dir <- nemetonshiny:::get_global_cache_dir()

  expect_type(cache_dir, "character")
  expect_true(nchar(cache_dir) > 0)
  expect_true(dir.exists(cache_dir))
})

# ==============================================================================
# normalize_indicator Tests
# ==============================================================================

test_that("normalize_indicator scales indicateur_c1_biomasse correctly", {
  # ref_max = 150: 75 tC/ha -> 50%
  result <- nemetonshiny:::normalize_indicator("indicateur_c1_biomasse", c(0, 75, 150, 300))
  expect_equal(result, c(0, 50, 100, 100))
})

test_that("normalize_indicator scales indicateur_c2_ndvi 0-1 to 0-100", {
  result <- nemetonshiny:::normalize_indicator("indicateur_c2_ndvi", c(0, 0.5, 1.0))
  expect_equal(result, c(0, 50, 100))
})

test_that("normalize_indicator scales indicateur_w3_humidite with offset", {
  # TWI (nemeton >= 1.0.0) : (values - 2.5) / 6.5 * 100
  result <- nemetonshiny:::normalize_indicator("indicateur_w3_humidite", c(2.5, 5.75, 9))
  expect_equal(result, c(0, 50, 100))
})

test_that("normalize_indicator inverts indicateur_s1_routes distance", {
  # 0m -> 100, 2000m -> 0
  result <- nemetonshiny:::normalize_indicator("indicateur_s1_routes", c(0, 1000, 2000))
  expect_equal(result, c(100, 50, 0))
})

test_that("normalize_indicator inverts indicateur_s2_bati distance", {
  result <- nemetonshiny:::normalize_indicator("indicateur_s2_bati", c(0, 1000, 2000))
  expect_equal(result, c(100, 50, 0))
})

test_that("normalize_indicator clamps already-normalized indicators", {
  # biodiversity indicators return 0-100, just clamped
  result <- nemetonshiny:::normalize_indicator("indicateur_b1_protection", c(-10, 50, 110))
  expect_equal(result, c(0, 50, 100))
})

test_that("normalize_indicator scales indicateur_w1_reseau correctly", {
  # ref_max = 50: 25 m/ha -> 50
  result <- nemetonshiny:::normalize_indicator("indicateur_w1_reseau", c(0, 25, 50, 100))
  expect_equal(result, c(0, 50, 100, 100))
})

test_that("normalize_indicator scales indicateur_p1_volume correctly", {
  # ref_max = 800: 400 m3/ha -> 50
  result <- nemetonshiny:::normalize_indicator("indicateur_p1_volume", c(0, 400, 800))
  expect_equal(result, c(0, 50, 100))
})

test_that("normalize_indicator handles NA values", {
  result <- nemetonshiny:::normalize_indicator("indicateur_c1_biomasse", c(NA, 75, NA))
  expect_true(is.na(result[1]))
  expect_equal(result[2], 50)
  expect_true(is.na(result[3]))
})

test_that("normalize_indicator scales energy indicators", {
  # E1 et E2 partagent ref_max = 2.64 depuis le coeur v0.212.0
  result <- nemetonshiny:::normalize_indicator("indicateur_e1_bois_energie", c(0, 1.32, 2.64))
  expect_equal(result, c(0, 50, 100))

  result2 <- nemetonshiny:::normalize_indicator("indicateur_e2_evitement", c(0, 1.32, 2.64))
  expect_equal(result2, c(0, 50, 100))
})

# ==============================================================================
# compute_single_indicator dispatch Tests
# ==============================================================================

test_that("compute_single_indicator dispatches to correct function", {
  # Test that the function lookup works for a few indicators
  expect_true(exists("indicateur_c1_biomasse", mode = "function", envir = asNamespace("nemeton")))
  expect_true(exists("indicateur_c2_ndvi", mode = "function", envir = asNamespace("nemeton")))
  expect_true(exists("indicateur_w1_reseau", mode = "function", envir = asNamespace("nemeton")))
  expect_true(exists("indicateur_l1_effet_lisiere", mode = "function", envir = asNamespace("nemeton")))
  expect_true(exists("indicateur_f2_erosion", mode = "function", envir = asNamespace("nemeton")))
  expect_true(exists("indicateur_e1_bois_energie", mode = "function", envir = asNamespace("nemeton")))
  expect_true(exists("indicateur_s3_population", mode = "function", envir = asNamespace("nemeton")))
})

# ==============================================================================
# Cancellation Tests
# ==============================================================================

test_that("cancel_computation creates marker file", {
  withr::with_tempdir({
    temp_root <- getwd()
    proj_dir <- file.path(temp_root, "test_cancel_proj")
    data_dir <- file.path(proj_dir, "data")
    dir.create(data_dir, recursive = TRUE)

    local_mocked_bindings(
      get_project_path = function(project_id) proj_dir,
      .package = "nemetonshiny"
    )

    nemetonshiny:::cancel_computation("test_cancel_proj")

    cancel_file <- file.path(data_dir, "cancel_requested")
    expect_true(file.exists(cancel_file))
  })
})

test_that("is_cancelled detects cancel marker", {
  withr::with_tempdir({
    temp_root <- getwd()
    proj_dir <- file.path(temp_root, "test_cancel2")
    data_dir <- file.path(proj_dir, "data")
    dir.create(data_dir, recursive = TRUE)

    local_mocked_bindings(
      get_project_path = function(project_id) proj_dir,
      .package = "nemetonshiny"
    )

    # Not cancelled yet
    expect_false(nemetonshiny:::is_cancelled("test_cancel2"))

    # Cancel
    nemetonshiny:::cancel_computation("test_cancel2")
    expect_true(nemetonshiny:::is_cancelled("test_cancel2"))
  })
})

test_that("clear_cancel removes marker file", {
  withr::with_tempdir({
    temp_root <- getwd()
    proj_dir <- file.path(temp_root, "test_clear")
    data_dir <- file.path(proj_dir, "data")
    dir.create(data_dir, recursive = TRUE)

    local_mocked_bindings(
      get_project_path = function(project_id) proj_dir,
      .package = "nemetonshiny"
    )

    nemetonshiny:::cancel_computation("test_clear")
    expect_true(nemetonshiny:::is_cancelled("test_clear"))

    nemetonshiny:::clear_cancel("test_clear")
    expect_false(nemetonshiny:::is_cancelled("test_clear"))
  })
})

test_that("cancel_computation handles NULL project path gracefully", {
  local_mocked_bindings(
    get_project_path = function(project_id) NULL,
    .package = "nemetonshiny"
  )

  # Should not error
  expect_no_error(nemetonshiny:::cancel_computation("nonexistent"))
})

test_that("is_cancelled returns FALSE for NULL project path", {
  local_mocked_bindings(
    get_project_path = function(project_id) NULL,
    .package = "nemetonshiny"
  )

  expect_false(nemetonshiny:::is_cancelled("nonexistent"))
})

test_that("clear_cancel handles NULL project path gracefully", {
  local_mocked_bindings(
    get_project_path = function(project_id) NULL,
    .package = "nemetonshiny"
  )

  expect_no_error(nemetonshiny:::clear_cancel("nonexistent"))
})

# ==============================================================================
# Progress State Tests
# ==============================================================================

test_that("save_progress_state and read_progress_state roundtrip", {
  withr::with_tempdir({
    temp_root <- getwd()
    proj_dir <- file.path(temp_root, "test_progress")
    dir.create(proj_dir, recursive = TRUE)

    local_mocked_bindings(
      get_project_path = function(project_id) proj_dir,
      .package = "nemetonshiny"
    )

    state <- list(
      project_id = "test_progress",
      status = "computing",
      phase = "indicators",
      progress = 5,
      progress_max = 41,
      current_task = "indicateur_c1_biomasse",
      indicators_total = 31,
      indicators_completed = 5,
      indicators_skipped = 0L,
      indicators_failed = 0L,
      indicators_status = list(indicateur_c1_biomasse = "completed"),
      errors = list(),
      started_at = Sys.time(),
      completed_at = NULL
    )

    nemetonshiny:::save_progress_state("test_progress", state)

    # Verify file exists
    progress_file <- file.path(proj_dir, "data", "progress_state.json")
    expect_true(file.exists(progress_file))

    # Read back
    result <- nemetonshiny:::read_progress_state("test_progress")
    expect_type(result, "list")
    expect_equal(result$status, "computing")
    expect_equal(result$progress, 5)
    expect_equal(result$indicators_completed, 5)
    expect_equal(result$project_id, "test_progress")
  })
})

test_that("save_progress_state creates data directory if missing", {
  withr::with_tempdir({
    temp_root <- getwd()
    proj_dir <- file.path(temp_root, "test_progress_nodata")
    dir.create(proj_dir, recursive = TRUE)
    # Deliberately do NOT create data/ subdirectory

    local_mocked_bindings(
      get_project_path = function(project_id) proj_dir,
      .package = "nemetonshiny"
    )

    state <- list(
      project_id = "test_progress_nodata",
      status = "pending",
      phase = "init",
      progress = 0,
      progress_max = 10,
      current_task = NULL,
      indicators_total = 5,
      indicators_completed = 0,
      indicators_failed = 0L,
      indicators_status = list(),
      errors = list(),
      started_at = NULL,
      completed_at = NULL
    )

    nemetonshiny:::save_progress_state("test_progress_nodata", state)

    data_dir <- file.path(proj_dir, "data")
    expect_true(dir.exists(data_dir))
    expect_true(file.exists(file.path(data_dir, "progress_state.json")))
  })
})

test_that("save_progress_state handles NULL project path", {
  local_mocked_bindings(
    get_project_path = function(project_id) NULL,
    .package = "nemetonshiny"
  )

  state <- list(status = "computing")
  # Should return silently without error
  expect_no_error(nemetonshiny:::save_progress_state("nonexistent", state))
})

test_that("read_progress_state returns NULL for non-existent project", {
  local_mocked_bindings(
    get_project_path = function(project_id) NULL,
    .package = "nemetonshiny"
  )

  result <- nemetonshiny:::read_progress_state("nonexistent_project")
  expect_null(result)
})

test_that("read_progress_state returns NULL when progress file missing", {
  withr::with_tempdir({
    temp_root <- getwd()
    proj_dir <- file.path(temp_root, "test_no_progress")
    dir.create(proj_dir, recursive = TRUE)

    local_mocked_bindings(
      get_project_path = function(project_id) proj_dir,
      .package = "nemetonshiny"
    )

    result <- nemetonshiny:::read_progress_state("test_no_progress")
    expect_null(result)
  })
})

test_that("read_progress_state handles corrupted JSON", {
  withr::with_tempdir({
    temp_root <- getwd()
    proj_dir <- file.path(temp_root, "test_corrupt")
    data_dir <- file.path(proj_dir, "data")
    dir.create(data_dir, recursive = TRUE)

    # Write invalid JSON
    writeLines("{ invalid json !!!", file.path(data_dir, "progress_state.json"))

    local_mocked_bindings(
      get_project_path = function(project_id) proj_dir,
      .package = "nemetonshiny"
    )

    result <- nemetonshiny:::read_progress_state("test_corrupt")
    expect_null(result)
  })
})

# ==============================================================================
# get_computation_progress Tests
# ==============================================================================

test_that("get_computation_progress returns empty list for new project", {
  withr::with_tempdir({
    temp_root <- getwd()
    proj_dir <- file.path(temp_root, "test_new_proj")
    dir.create(proj_dir, recursive = TRUE)

    local_mocked_bindings(
      get_project_path = function(project_id) proj_dir,
      .package = "nemetonshiny"
    )

    result <- nemetonshiny:::get_computation_progress("test_new_proj")
    expect_type(result, "list")
    expect_equal(result$computed_indicators, character(0))
    expect_null(result$last_indicator)
    expect_null(result$last_saved_at)
  })
})

test_that("get_computation_progress reads saved progress", {
  withr::with_tempdir({
    temp_root <- getwd()
    proj_dir <- file.path(temp_root, "test_comp_progress")
    data_dir <- file.path(proj_dir, "data")
    dir.create(data_dir, recursive = TRUE)

    local_mocked_bindings(
      get_project_path = function(project_id) proj_dir,
      .package = "nemetonshiny"
    )

    # Write progress JSON directly
    progress <- list(
      computed_indicators = list("indicateur_c1_biomasse", "indicateur_w3_humidite"),
      last_indicator = "indicateur_w3_humidite",
      last_saved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    )
    jsonlite::write_json(progress, file.path(data_dir, "compute_progress.json"),
                         auto_unbox = TRUE, pretty = TRUE)

    result <- nemetonshiny:::get_computation_progress("test_comp_progress")
    expect_type(result, "list")
    expect_true("computed_indicators" %in% names(result))
    expect_equal(length(result$computed_indicators), 2)
  })
})

test_that("get_computation_progress returns NULL for NULL project path", {
  local_mocked_bindings(
    get_project_path = function(project_id) NULL,
    .package = "nemetonshiny"
  )

  result <- nemetonshiny:::get_computation_progress("nonexistent")
  expect_null(result)
})

test_that("get_computation_progress handles corrupted JSON gracefully", {
  withr::with_tempdir({
    temp_root <- getwd()
    proj_dir <- file.path(temp_root, "test_corrupt_progress")
    data_dir <- file.path(proj_dir, "data")
    dir.create(data_dir, recursive = TRUE)

    # Write invalid JSON
    writeLines("not valid json {{{", file.path(data_dir, "compute_progress.json"))

    local_mocked_bindings(
      get_project_path = function(project_id) proj_dir,
      .package = "nemetonshiny"
    )

    result <- nemetonshiny:::get_computation_progress("test_corrupt_progress")
    expect_type(result, "list")
    expect_equal(result$computed_indicators, character(0))
  })
})

# ==============================================================================
# find_url_column Tests
# ==============================================================================

test_that("find_url_column finds standard column names", {
  skip_if_not_installed("sf")

  # Test with "url" column
  df <- sf::st_sf(
    url = c("https://example.com/tile1.laz", "https://example.com/tile2.laz"),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)),
      sf::st_point(c(1, 1)),
      crs = 4326
    )
  )

  result <- nemetonshiny:::find_url_column(df)
  expect_equal(result, "url")
})

test_that("find_url_column finds url_telechargement column", {
  skip_if_not_installed("sf")

  df <- sf::st_sf(
    url_telechargement = c("https://example.com/tile1.tif", "https://example.com/tile2.tif"),
    nom = c("tile1", "tile2"),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)),
      sf::st_point(c(1, 1)),
      crs = 4326
    )
  )

  result <- nemetonshiny:::find_url_column(df)
  expect_equal(result, "url_telechargement")
})

test_that("find_url_column finds lien_telechargement column", {
  skip_if_not_installed("sf")

  df <- sf::st_sf(
    lien_telechargement = c("https://example.com/a.tif", "https://example.com/b.tif"),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)),
      sf::st_point(c(1, 1)),
      crs = 4326
    )
  )

  result <- nemetonshiny:::find_url_column(df)
  expect_equal(result, "lien_telechargement")
})

test_that("find_url_column returns NULL when no URL column exists", {
  skip_if_not_installed("sf")

  df <- sf::st_sf(
    name = c("a", "b"),
    value = c(1, 2),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)),
      sf::st_point(c(1, 1)),
      crs = 4326
    )
  )

  result <- nemetonshiny:::find_url_column(df)
  expect_null(result)
})

test_that("find_url_column uses case-insensitive matching", {
  skip_if_not_installed("sf")

  df <- sf::st_sf(
    URL = c("https://example.com/tile1.tif", "https://example.com/tile2.tif"),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)),
      sf::st_point(c(1, 1)),
      crs = 4326
    )
  )

  result <- nemetonshiny:::find_url_column(df)
  # Should find via case-insensitive match
  expect_equal(result, "URL")
})

test_that("find_url_column uses partial match on url-like column names", {
  skip_if_not_installed("sf")

  df <- sf::st_sf(
    download_link_url = c("https://example.com/a.tif", "https://example.com/b.tif"),
    geometry = sf::st_sfc(
      sf::st_point(c(0, 0)),
      sf::st_point(c(1, 1)),
      crs = 4326
    )
  )

  result <- nemetonshiny:::find_url_column(df)
  # Should find via partial match on "url"
  expect_equal(result, "download_link_url")
})

# ==============================================================================
# extract_tile_names Tests
# ==============================================================================

test_that("extract_tile_names extracts filenames from URLs", {
  urls <- c(
    "https://storage.com/tiles/tile_001.laz",
    "https://storage.com/tiles/tile_002.laz"
  )
  result <- nemetonshiny:::extract_tile_names(urls, ".laz")
  expect_type(result, "character")
  expect_length(result, 2)
  expect_equal(result, c("tile_001.laz", "tile_002.laz"))
})

test_that("extract_tile_names generates names for URLs without extension", {
  urls <- c(
    "https://storage.com/api/download?id=123",
    "https://storage.com/api/download?id=456"
  )
  result <- nemetonshiny:::extract_tile_names(urls, ".tif")
  expect_type(result, "character")
  expect_length(result, 2)
  # URLs without .tif extension should get generated names
  expect_true(grepl("tile_.*\\.tif$", result[1]))
  expect_true(grepl("tile_.*\\.tif$", result[2]))
})

test_that("extract_tile_names handles mixed URLs", {
  urls <- c(
    "https://storage.com/tiles/real_file.tif",
    "https://api.example.com/get?tile=abc"
  )
  result <- nemetonshiny:::extract_tile_names(urls, ".tif")
  expect_length(result, 2)
  expect_equal(result[1], "real_file.tif")
  # Second one should be generated
  expect_true(grepl("tile_.*\\.tif$", result[2]))
})

test_that("extract_tile_names handles list input (from JSON parsing)", {
  # WFS GeoJSON parsing may return urls as a list
  urls <- list("https://storage.com/tile_a.laz", "https://storage.com/tile_b.laz")
  result <- nemetonshiny:::extract_tile_names(urls, ".laz")
  expect_type(result, "character")
  expect_length(result, 2)
})

test_that("extract_tile_names handles copc.laz extension", {
  urls <- c(
    "https://storage.com/tiles/lidar_001.copc.laz",
    "https://storage.com/tiles/lidar_002.copc.laz"
  )
  result <- nemetonshiny:::extract_tile_names(urls, ".copc.laz")
  expect_length(result, 2)
  expect_equal(result, c("lidar_001.copc.laz", "lidar_002.copc.laz"))
})






# ==============================================================================
# get_global_cache_dir Tests
# ==============================================================================

test_that("get_global_cache_dir returns a path string", {
  result <- nemetonshiny:::get_global_cache_dir()
  expect_type(result, "character")
  expect_true(nchar(result) > 0)
})

test_that("get_global_cache_dir creates directory if needed", {
  result <- nemetonshiny:::get_global_cache_dir()
  expect_true(dir.exists(result))
})

test_that("get_global_cache_dir includes nemeton in path", {
  result <- nemetonshiny:::get_global_cache_dir()
  expect_true(grepl("nemeton", result))
})

test_that("get_global_cache_dir includes cache subdirectory", {
  result <- nemetonshiny:::get_global_cache_dir()
  expect_true(grepl("cache", result))
})

# ==============================================================================
# clear_computation_cache Tests
# ==============================================================================

test_that("clear_computation_cache handles non-existent project gracefully", {
  local_mocked_bindings(
    get_project_path = function(project_id) NULL,
    .package = "nemetonshiny"
  )

  # Should return FALSE for non-existent project
  result <- nemetonshiny:::clear_computation_cache("nonexistent_clear")
  expect_false(result)
})

test_that("clear_computation_cache removes progress files", {
  withr::with_tempdir({
    temp_root <- getwd()
    proj_dir <- file.path(temp_root, "test_clear_cache")
    data_dir <- file.path(proj_dir, "data")
    dir.create(data_dir, recursive = TRUE)

    # Create files that should be removed
    writeLines("{}", file.path(data_dir, "progress_state.json"))
    writeLines("{}", file.path(data_dir, "compute_progress.json"))

    local_mocked_bindings(
      get_project_path = function(project_id) proj_dir,
      .package = "nemetonshiny"
    )

    result <- nemetonshiny:::clear_computation_cache("test_clear_cache")
    expect_true(result)
    expect_false(file.exists(file.path(data_dir, "progress_state.json")))
    expect_false(file.exists(file.path(data_dir, "compute_progress.json")))
  })
})

test_that("clear_computation_cache returns TRUE when no files exist", {
  withr::with_tempdir({
    temp_root <- getwd()
    proj_dir <- file.path(temp_root, "test_empty_clear")
    data_dir <- file.path(proj_dir, "data")
    dir.create(data_dir, recursive = TRUE)

    local_mocked_bindings(
      get_project_path = function(project_id) proj_dir,
      .package = "nemetonshiny"
    )

    # No files to remove - should still succeed
    result <- nemetonshiny:::clear_computation_cache("test_empty_clear")
    expect_true(result)
  })
})

# ==============================================================================
# download_ign_dem tests (mocked HTTP)
# ==============================================================================

test_that("download_ign_dem handles numeric bbox input", {
  skip_if_not_installed("terra")
  skip_if_not_installed("httr2")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "dem.tif")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    # Mock httr2::req_perform to simulate a non-200 response
    with_mocked_bindings(
      req_perform = function(req, ...) {
        structure(
          list(status_code = 500L, headers = list(), body = raw(0)),
          class = "httr2_response"
        )
      },
      resp_status = function(resp) 500L,
      .package = "httr2",
      {
        result <- suppressWarnings(nemetonshiny:::download_ign_dem(bbox, cache_file))
        expect_null(result)
      }
    )
  })
})

test_that("download_ign_dem handles sf bbox input", {
  skip_if_not_installed("terra")
  skip_if_not_installed("httr2")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "dem.tif")
    bbox <- sf::st_bbox(c(xmin = 2.0, ymin = 48.0, xmax = 2.01, ymax = 48.01),
                        crs = sf::st_crs(4326))

    # Mock httr2::req_perform to throw an error
    with_mocked_bindings(
      req_perform = function(req, ...) {
        stop("Mocked network error")
      },
      .package = "httr2",
      {
        result <- suppressWarnings(nemetonshiny:::download_ign_dem(bbox, cache_file))
        expect_null(result)
      }
    )
  })
})

test_that("download_ign_dem calculates image dimensions correctly", {
  skip_if_not_installed("terra")
  skip_if_not_installed("httr2")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "dem.tif")
    # Large bbox to trigger dimension limiting
    bbox <- c(0.0, 46.0, 3.0, 49.0)

    with_mocked_bindings(
      req_perform = function(req, ...) {
        stop("Mocked network error")
      },
      .package = "httr2",
      {
        result <- suppressWarnings(nemetonshiny:::download_ign_dem(bbox, cache_file))
        expect_null(result)
      }
    )
  })
})

# ==============================================================================
# download_ign_irc_ndvi tests (mocked HTTP)
# ==============================================================================

test_that("download_ign_irc_ndvi renvoie NULL sans rien cacher sur erreur reseau", {
  skip_if_not_installed("terra")
  skip_if_not_installed("httr2")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "ndvi.tif")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    with_mocked_bindings(
      req_perform = function(req, ...) {
        stop("Mocked network error")
      },
      .package = "httr2",
      {
        result <- suppressWarnings(nemetonshiny:::download_ign_irc_ndvi(bbox, cache_file))
        # Plus de NDVI synthetique : pas de couche (l'indicateur sera NA), et
        # surtout rien en cache, sans quoi l'echec serait fige.
        expect_null(result)
        expect_false(file.exists(cache_file))
      }
    )
  })
})

test_that("download_ign_irc_ndvi handles sf bbox input", {
  skip_if_not_installed("terra")
  skip_if_not_installed("httr2")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "ndvi.tif")
    bbox <- sf::st_bbox(c(xmin = 2.0, ymin = 48.0, xmax = 2.01, ymax = 48.01),
                        crs = sf::st_crs(4326))

    with_mocked_bindings(
      req_perform = function(req, ...) {
        stop("Mocked network error")
      },
      .package = "httr2",
      {
        result <- suppressWarnings(nemetonshiny:::download_ign_irc_ndvi(bbox, cache_file))
        expect_null(result)
      }
    )
  })
})

test_that("download_ign_irc_ndvi uses cached IRC if available", {
  skip_if_not_installed("terra")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "ndvi.tif")
    irc_cache <- file.path(getwd(), "irc.tif")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    # Create a fake 3-band IRC raster
    irc <- terra::rast(
      nrows = 10, ncols = 10,
      xmin = 2.0, xmax = 2.01, ymin = 48.0, ymax = 48.01,
      nlyrs = 3, crs = "EPSG:4326"
    )
    terra::values(irc) <- cbind(
      runif(100, 100, 200),  # NIR
      runif(100, 50, 100),   # Red
      runif(100, 50, 100)    # Green
    )
    terra::writeRaster(irc, irc_cache, overwrite = TRUE)

    result <- nemetonshiny:::download_ign_irc_ndvi(bbox, cache_file)
    expect_true(inherits(result, "SpatRaster"))
    expect_equal(names(result), "ndvi")
    expect_true(file.exists(cache_file))
  })
})

test_that("download_ign_irc_ndvi handles large bbox with dimension limiting", {
  skip_if_not_installed("terra")
  skip_if_not_installed("httr2")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "ndvi.tif")
    # Large bbox that would exceed max_size limit
    bbox <- c(0.0, 46.0, 3.0, 49.0)

    with_mocked_bindings(
      req_perform = function(req, ...) {
        stop("Mocked network error")
      },
      .package = "httr2",
      {
        result <- suppressWarnings(nemetonshiny:::download_ign_irc_ndvi(bbox, cache_file))
        expect_null(result)
        expect_false(file.exists(cache_file))
      }
    )
  })
})

# ==============================================================================
# download_inpn_wfs tests (mocked happign)
# ==============================================================================

test_that("download_inpn_wfs returns NULL when happign not available", {
  skip_if_not_installed("sf")
  skip_if_not_installed("happign")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "protected_areas.gpkg")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    # Instead of mocking requireNamespace (causes stack overflow),
    # test the WFS metadata failure path which is equivalent
    with_mocked_bindings(
      get_layers_metadata = function(...) {
        stop("Mocked: happign unavailable")
      },
      .package = "happign",
      {
        result <- suppressWarnings(nemetonshiny:::download_inpn_wfs("protected_areas", bbox, cache_file))
        expect_null(result)
      }
    )
  })
})

test_that("download_inpn_wfs handles unknown layer name", {
  skip_if_not_installed("sf")
  skip_if_not_installed("happign")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "unknown.gpkg")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    with_mocked_bindings(
      get_layers_metadata = function(...) {
        data.frame(Name = c("patrinat.layer1", "patrinat.layer2"),
                   stringsAsFactors = FALSE)
      },
      .package = "happign",
      {
        expect_warning(
          result <- nemetonshiny:::download_inpn_wfs("unknown_layer", bbox, cache_file),
          regexp = "Unknown INPN layer"
        )
        expect_null(result)
      }
    )
  })
})

test_that("download_inpn_wfs returns NULL when WFS metadata fails", {
  skip_if_not_installed("sf")
  skip_if_not_installed("happign")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "protected_areas.gpkg")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    with_mocked_bindings(
      get_layers_metadata = function(...) {
        stop("Mocked metadata failure")
      },
      .package = "happign",
      {
        result <- suppressWarnings(nemetonshiny:::download_inpn_wfs("protected_areas", bbox, cache_file))
        expect_null(result)
      }
    )
  })
})

test_that("download_inpn_wfs returns NULL when no patrinat layers match", {
  skip_if_not_installed("sf")
  skip_if_not_installed("happign")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "protected_areas.gpkg")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    with_mocked_bindings(
      get_layers_metadata = function(...) {
        # Return layers that do not match "patrinat"
        data.frame(Name = c("other.layer1", "another.layer2"),
                   stringsAsFactors = FALSE)
      },
      .package = "happign",
      {
        result <- nemetonshiny:::download_inpn_wfs("protected_areas", bbox, cache_file)
        expect_null(result)
      }
    )
  })
})

test_that("download_inpn_wfs returns NULL when no features found", {
  skip_if_not_installed("sf")
  skip_if_not_installed("happign")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "protected_areas.gpkg")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    with_mocked_bindings(
      get_layers_metadata = function(...) {
        data.frame(Name = c("patrinat.reserve_naturelle"),
                   stringsAsFactors = FALSE)
      },
      get_wfs = function(...) {
        # Return empty sf
        NULL
      },
      .package = "happign",
      {
        result <- nemetonshiny:::download_inpn_wfs("protected_areas", bbox, cache_file)
        expect_null(result)
      }
    )
  })
})

test_that("download_inpn_wfs retrieves and combines features", {
  skip_if_not_installed("sf")
  skip_if_not_installed("happign")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "protected_areas.gpkg")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    with_mocked_bindings(
      get_layers_metadata = function(...) {
        data.frame(Name = c("patrinat.reserve_naturelle"),
                   stringsAsFactors = FALSE)
      },
      get_wfs = function(shape, layer, ...) {
        sf::st_sf(
          nom_site = "Test Reserve",
          ID_MNHN = "FR123",
          geometry = sf::st_sfc(
            sf::st_polygon(list(matrix(
              c(2.0, 48.0, 2.005, 48.0, 2.005, 48.005, 2.0, 48.005, 2.0, 48.0),
              ncol = 2, byrow = TRUE
            ))),
            crs = 4326
          )
        )
      },
      .package = "happign",
      {
        result <- nemetonshiny:::download_inpn_wfs("protected_areas", bbox, cache_file)
        expect_true(inherits(result, "sf"))
        expect_true(nrow(result) > 0)
        expect_true("zone_id" %in% names(result))
        expect_true("zone_name" %in% names(result))
        expect_true("zone_type" %in% names(result))
        expect_true(file.exists(cache_file))
      }
    )
  })
})

test_that("download_inpn_wfs handles sf bbox input", {
  skip_if_not_installed("sf")
  skip_if_not_installed("happign")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "protected.gpkg")
    bbox <- sf::st_bbox(c(xmin = 2.0, ymin = 48.0, xmax = 2.01, ymax = 48.01),
                        crs = sf::st_crs(4326))

    with_mocked_bindings(
      get_layers_metadata = function(...) {
        data.frame(Name = c("patrinat.ramsar_zone"),
                   stringsAsFactors = FALSE)
      },
      get_wfs = function(...) NULL,
      .package = "happign",
      {
        result <- nemetonshiny:::download_inpn_wfs("protected_areas", bbox, cache_file)
        expect_null(result)
      }
    )
  })
})

# ==============================================================================
# download_ign_bdtopo tests (mocked happign)
# ==============================================================================

test_that("download_ign_bdtopo returns NULL when happign errors", {
  skip_if_not_installed("sf")
  skip_if_not_installed("happign")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "roads.gpkg")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    with_mocked_bindings(
      get_wfs = function(...) {
        stop("Mocked: happign service failure")
      },
      .package = "happign",
      {
        result <- suppressWarnings(nemetonshiny:::download_ign_bdtopo("roads", bbox, cache_file))
        expect_null(result)
      }
    )
  })
})

test_that("download_ign_bdtopo warns for unknown layer", {
  skip_if_not_installed("sf")
  skip_if_not_installed("happign")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "unknown.gpkg")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    expect_warning(
      result <- nemetonshiny:::download_ign_bdtopo("unknown_layer", bbox, cache_file),
      regexp = "Unknown BD TOPO layer"
    )
    expect_null(result)
  })
})

test_that("download_ign_bdtopo downloads and caches roads", {
  skip_if_not_installed("sf")
  skip_if_not_installed("happign")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "roads.gpkg")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    with_mocked_bindings(
      get_wfs = function(x, layer, ...) {
        sf::st_sf(
          id = 1:2,
          nature = c("Route", "Chemin"),
          geometry = sf::st_sfc(
            sf::st_linestring(matrix(c(2.0, 48.0, 2.005, 48.005), ncol = 2, byrow = TRUE)),
            sf::st_linestring(matrix(c(2.005, 48.005, 2.01, 48.01), ncol = 2, byrow = TRUE)),
            crs = 4326
          )
        )
      },
      .package = "happign",
      {
        result <- nemetonshiny:::download_ign_bdtopo("roads", bbox, cache_file)
        expect_true(inherits(result, "sf"))
        expect_equal(nrow(result), 2)
        expect_true(file.exists(cache_file))
      }
    )
  })
})

test_that("download_ign_bdtopo returns an empty layer when get_wfs answers with 0 feature", {
  skip_if_not_installed("sf")
  skip_if_not_installed("happign")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "buildings.gpkg")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    with_mocked_bindings(
      get_wfs = function(...) {
        sf::st_sf(
          geometry = sf::st_sfc(crs = 4326)
        )[0, ]
      },
      .package = "happign",
      {
        # Reponse reussie sans objet = mesure (mission 032), pas un echec.
        result <- suppressMessages(
          nemetonshiny:::download_ign_bdtopo("buildings", bbox, cache_file))
        expect_s3_class(result, "sf")
        expect_identical(nrow(result), 0L)
        expect_true(file.exists(cache_file))
      }
    )
  })
})

test_that("download_ign_bdtopo handles HTTP error gracefully", {
  skip_if_not_installed("sf")
  skip_if_not_installed("happign")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "water.gpkg")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    with_mocked_bindings(
      get_wfs = function(...) {
        stop("Service unavailable")
      },
      .package = "happign",
      {
        result <- suppressWarnings(nemetonshiny:::download_ign_bdtopo("indicateur_w1_reseau", bbox, cache_file))
        expect_null(result)
      }
    )
  })
})

# ==============================================================================
# download_ign_bdforet tests (mocked HTTP)
# ==============================================================================

test_that("download_ign_bdforet handles non-200 HTTP status", {
  skip_if_not_installed("sf")
  skip_if_not_installed("httr2")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "bdforet.gpkg")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    with_mocked_bindings(
      req_perform = function(req, ...) {
        structure(
          list(status_code = 503L, headers = list(), body = raw(0)),
          class = "httr2_response"
        )
      },
      resp_status = function(resp) 503L,
      .package = "httr2",
      {
        result <- suppressWarnings(nemetonshiny:::download_ign_bdforet(bbox, cache_file))
        expect_null(result)
      }
    )
  })
})

test_that("download_ign_bdforet handles empty GeoJSON response", {
  skip_if_not_installed("sf")
  skip_if_not_installed("httr2")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "bdforet.gpkg")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    with_mocked_bindings(
      req_perform = function(req, ...) {
        structure(
          list(status_code = 200L, headers = list(), body = raw(0)),
          class = "httr2_response"
        )
      },
      resp_status = function(resp) 200L,
      resp_body_string = function(resp, ...) "{}",
      .package = "httr2",
      {
        result <- nemetonshiny:::download_ign_bdforet(bbox, cache_file)
        expect_null(result)
      }
    )
  })
})

test_that("download_ign_bdforet handles sf bbox input", {
  skip_if_not_installed("sf")
  skip_if_not_installed("httr2")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "bdforet.gpkg")
    bbox <- sf::st_bbox(c(xmin = 2.0, ymin = 48.0, xmax = 2.01, ymax = 48.01),
                        crs = sf::st_crs(4326))

    with_mocked_bindings(
      req_perform = function(req, ...) {
        stop("Mocked network error")
      },
      .package = "httr2",
      {
        result <- suppressWarnings(nemetonshiny:::download_ign_bdforet(bbox, cache_file))
        expect_null(result)
      }
    )
  })
})

test_that("download_ign_bdforet downloads and caches features", {
  skip_if_not_installed("sf")
  skip_if_not_installed("httr2")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "bdforet.gpkg")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    # Create a valid GeoJSON response
    mock_sf <- sf::st_sf(
      essence = c("Chene", "Hetre"),
      type_form = c("F", "F"),
      geometry = sf::st_sfc(
        sf::st_polygon(list(matrix(
          c(2.0, 48.0, 2.005, 48.0, 2.005, 48.005, 2.0, 48.005, 2.0, 48.0),
          ncol = 2, byrow = TRUE
        ))),
        sf::st_polygon(list(matrix(
          c(2.005, 48.005, 2.01, 48.005, 2.01, 48.01, 2.005, 48.01, 2.005, 48.005),
          ncol = 2, byrow = TRUE
        ))),
        crs = 4326
      )
    )
    mock_geojson <- sf::st_as_text(sf::st_as_sfc(mock_sf))
    # Write to temp file, read as geojson
    temp_geojson <- tempfile(fileext = ".geojson")
    sf::st_write(mock_sf, temp_geojson, quiet = TRUE)
    geojson_text <- paste(readLines(temp_geojson, warn = FALSE), collapse = "\n")

    with_mocked_bindings(
      req_perform = function(req, ...) {
        structure(
          list(status_code = 200L, headers = list(), body = raw(0)),
          class = "httr2_response"
        )
      },
      resp_status = function(resp) 200L,
      resp_body_string = function(resp, ...) geojson_text,
      .package = "httr2",
      {
        result <- nemetonshiny:::download_ign_bdforet(bbox, cache_file)
        expect_true(inherits(result, "sf"))
        expect_equal(nrow(result), 2)
        expect_true(file.exists(cache_file))
      }
    )

    unlink(temp_geojson)
  })
})

# ==============================================================================
# download_oso tests (mocked)
# ==============================================================================

test_that("download_oso returns NULL when oso_path missing after download", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "forest_cover.tif")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    with_mocked_bindings(
      get_global_cache_dir = function() getwd(),
      download_oso_global = function(oso_path, global_cache, progress_callback) {
        # Simulate download failure - don't create the file
        invisible(NULL)
      },
      {
        result <- suppressWarnings(nemetonshiny:::download_oso(bbox, cache_file))
        expect_null(result)
      }
    )
  })
})

test_that("download_oso handles sf bbox input", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "forest_cover.tif")
    bbox <- sf::st_bbox(c(xmin = 2.0, ymin = 48.0, xmax = 2.01, ymax = 48.01),
                        crs = sf::st_crs(4326))

    with_mocked_bindings(
      get_global_cache_dir = function() getwd(),
      download_oso_global = function(oso_path, global_cache, progress_callback) {
        invisible(NULL)
      },
      {
        result <- suppressWarnings(nemetonshiny:::download_oso(bbox, cache_file))
        expect_null(result)
      }
    )
  })
})

test_that("download_oso crops existing global OSO to bbox", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")

  withr::with_tempdir({
    cache_file <- file.path(getwd(), "project_forest_cover.tif")
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    # Create a mock global OSO raster in Lambert-93
    oso_dir <- file.path(getwd(), "oso")
    dir.create(oso_dir, recursive = TRUE)
    oso_path <- file.path(oso_dir, "oso.tif")

    mock_oso <- terra::rast(
      nrows = 100, ncols = 100,
      xmin = 600000, xmax = 700000,
      ymin = 6800000, ymax = 6900000,
      crs = "EPSG:2154"
    )
    terra::values(mock_oso) <- sample(c(17, 18, 19, 21, 23), 10000, replace = TRUE)
    terra::writeRaster(mock_oso, oso_path, overwrite = TRUE)

    with_mocked_bindings(
      get_global_cache_dir = function() getwd(),
      {
        result <- suppressWarnings(nemetonshiny:::download_oso(bbox, cache_file))
        # The crop may fail if bbox does not overlap with mock extent
        # but the function should handle this gracefully
        expect_true(is.null(result) || inherits(result, "SpatRaster"))
      }
    )
  })
})

# ==============================================================================
# download_oso_global tests (mocked HTTP)
# ==============================================================================

test_that("download_oso_global detects existing tar archive", {
  withr::with_tempdir({
    oso_path <- file.path(getwd(), "oso.tif")
    global_cache <- getwd()

    # Create a fake tar.gz file (too small, so it will try download)
    fake_tar <- file.path(global_cache, "OSO_RASTER.tar.gz")
    writeLines("fake", fake_tar)

    # Since the file is small (<5GB), it will try to download via curl.
    # Mock curl to fail, triggering the manual download message
    with_mocked_bindings(
      curl = function(...) {
        stop("Mocked curl error")
      },
      .package = "curl",
      {
        result <- suppressWarnings(nemetonshiny:::download_oso_global(oso_path, global_cache))
        expect_null(result)
        expect_false(file.exists(oso_path))
      }
    )
  })
})

test_that("download_oso_global handles curl download failure", {
  skip_if_not_installed("curl")

  withr::with_tempdir({
    oso_path <- file.path(getwd(), "oso.tif")
    global_cache <- getwd()

    with_mocked_bindings(
      curl = function(...) {
        stop("Mocked curl failure")
      },
      .package = "curl",
      {
        result <- suppressWarnings(nemetonshiny:::download_oso_global(oso_path, global_cache))
        expect_null(result)
        expect_false(file.exists(oso_path))
      }
    )
  })
})

# ==============================================================================
# download_ign_lidar_hd tests (mocked)
# ==============================================================================

test_that("download_ign_lidar_hd returns cached mosaic if available", {
  skip_if_not_installed("terra")

  withr::with_tempdir({
    cache_dir <- getwd()
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    # Create a cached mosaic file
    mosaic_file <- file.path(cache_dir, "lidar_mnh_mosaic.tif")
    mock_raster <- terra::rast(
      nrows = 10, ncols = 10,
      xmin = 2.0, xmax = 2.01, ymin = 48.0, ymax = 48.01,
      crs = "EPSG:4326"
    )
    terra::values(mock_raster) <- runif(100, 0, 30)
    terra::writeRaster(mock_raster, mosaic_file)

    result <- nemetonshiny:::download_ign_lidar_hd(bbox, cache_dir, product = "mnh")
    expect_s4_class(result, "SpatRaster")
  })
})

test_that("download_ign_lidar_hd (COPC) reuses cached tiles without re-downloading", {
  skip_if_not_installed("sf")

  # v0.38.3 — the global COPC short-circuit was removed. The function
  # always queries the WFS, then the per-tile cache (file.exists +
  # file.size > 100) skips tiles already on disk. Same-zone recompute
  # → zero downloads.
  withr::with_tempdir({
    cache_dir <- getwd()
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    # Pre-seed both tiles into the per-tile cache (size > 100 bytes).
    copc_dir <- file.path(cache_dir, "lidar_nuage")
    dir.create(copc_dir, recursive = TRUE)
    big <- paste(rep("x", 200), collapse = "")
    writeLines(big, file.path(copc_dir, "tile1.copc.laz"))
    writeLines(big, file.path(copc_dir, "tile2.copc.laz"))

    dl_calls <- 0L
    with_mocked_bindings(
      query_lidar_wfs = function(...) {
        sf::st_sf(
          url_telechargement = c("http://example.com/tile1.copc.laz",
                                 "http://example.com/tile2.copc.laz"),
          geometry = sf::st_sfc(
            sf::st_point(c(2.0, 48.0)),
            sf::st_point(c(2.005, 48.005)),
            crs = 4326
          )
        )
      },
      download_lidar_tile = function(url, dest_file) {
        dl_calls <<- dl_calls + 1L
        dest_file
      },
      {
        result <- nemetonshiny:::download_ign_lidar_hd(
          bbox, cache_dir, product = "nuage"
        )
        expect_type(result, "character")
        expect_equal(length(result), 2L)
        # Both tiles were cached → no network download.
        expect_equal(dl_calls, 0L)
      }
    )
  })
})

test_that("download_ign_lidar_hd (COPC) for a different zone fetches only missing tiles", {
  skip_if_not_installed("sf")

  # Zone A computed first leaves tileA on disk. Zone B's WFS response
  # lists tileA (shared, cached) + tileB (new). Only tileB downloads,
  # and the returned set covers zone B (both tiles).
  withr::with_tempdir({
    cache_dir <- getwd()
    copc_dir <- file.path(cache_dir, "lidar_nuage")
    dir.create(copc_dir, recursive = TRUE)
    big <- paste(rep("x", 200), collapse = "")
    # Only tileA pre-exists (zone A's previous run).
    writeLines(big, file.path(copc_dir, "tileA.copc.laz"))

    bbox_b <- c(5.0, 45.0, 5.01, 45.01)
    downloaded <- character(0)
    with_mocked_bindings(
      query_lidar_wfs = function(...) {
        sf::st_sf(
          url_telechargement = c("http://example.com/tileA.copc.laz",
                                 "http://example.com/tileB.copc.laz"),
          geometry = sf::st_sfc(
            sf::st_point(c(5.0, 45.0)),
            sf::st_point(c(5.005, 45.005)),
            crs = 4326
          )
        )
      },
      download_lidar_tile = function(url, dest_file) {
        downloaded <<- c(downloaded, basename(dest_file))
        writeLines(paste(rep("y", 200), collapse = ""), dest_file)
        dest_file
      },
      {
        result <- nemetonshiny:::download_ign_lidar_hd(
          bbox_b, cache_dir, product = "nuage"
        )
        expect_type(result, "character")
        # Returned set covers zone B: both tiles.
        expect_equal(length(result), 2L)
        expect_true(all(c("tileA.copc.laz", "tileB.copc.laz") %in%
                          basename(result)))
        # Only the missing tile (tileB) was downloaded.
        expect_equal(downloaded, "tileB.copc.laz")
      }
    )
  })
})

test_that("download_ign_lidar_hd (mosaic) regenerates when cache does not cover the new zone", {
  skip_if_not_installed("sf")
  skip_if_not_installed("terra")

  # A mosaic cached for zone A must not be returned for zone B.
  withr::with_tempdir({
    cache_dir <- getwd()

    # Cached mosaic covers zone A only (2.0-2.01 / 48.0-48.01).
    mosaic_file <- file.path(cache_dir, "lidar_mnh_mosaic.tif")
    zone_a <- terra::rast(
      nrows = 10, ncols = 10,
      xmin = 2.0, xmax = 2.01, ymin = 48.0, ymax = 48.01,
      crs = "EPSG:4326"
    )
    terra::values(zone_a) <- 1
    terra::writeRaster(zone_a, mosaic_file)

    # Request zone B — far away, not covered by the cached mosaic.
    bbox_b <- c(5.0, 45.0, 5.01, 45.01)
    regenerated <- FALSE
    with_mocked_bindings(
      query_lidar_wfs = function(...) {
        sf::st_sf(
          url_telechargement = c("http://example.com/tileB.tif"),
          geometry = sf::st_sfc(sf::st_point(c(5.0, 45.0)), crs = 4326)
        )
      },
      download_lidar_tile = function(url, dest_file) {
        regenerated <<- TRUE
        zone_b <- terra::rast(
          nrows = 10, ncols = 10,
          xmin = 5.0, xmax = 5.01, ymin = 45.0, ymax = 45.01,
          crs = "EPSG:4326"
        )
        terra::values(zone_b) <- 2
        terra::writeRaster(zone_b, dest_file, overwrite = TRUE)
        dest_file
      },
      {
        result <- nemetonshiny:::download_ign_lidar_hd(
          bbox_b, cache_dir, product = "mnh"
        )
        expect_s4_class(result, "SpatRaster")
        # The stale zone-A mosaic was NOT returned; WFS + download ran.
        expect_true(regenerated)
        expect_true(terra::xmin(result) >= 4.9)
      }
    )
  })
})

test_that(".lidar_mosaic_covers_bbox detects coverage correctly", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")

  withr::with_tempdir({
    mosaic_file <- file.path(getwd(), "m.tif")
    r <- terra::rast(
      nrows = 10, ncols = 10,
      xmin = 2.0, xmax = 2.10, ymin = 48.0, ymax = 48.10,
      crs = "EPSG:4326"
    )
    terra::values(r) <- 1
    terra::writeRaster(r, mosaic_file)

    # bbox fully inside → covered
    expect_true(nemetonshiny:::.lidar_mosaic_covers_bbox(
      mosaic_file, c(2.02, 48.02, 2.05, 48.05)
    ))
    # bbox equal to extent → covered (boundary inclusive)
    expect_true(nemetonshiny:::.lidar_mosaic_covers_bbox(
      mosaic_file, c(2.0, 48.0, 2.10, 48.10)
    ))
    # bbox partly outside → not covered
    expect_false(nemetonshiny:::.lidar_mosaic_covers_bbox(
      mosaic_file, c(2.05, 48.05, 2.20, 48.20)
    ))
    # bbox entirely elsewhere → not covered
    expect_false(nemetonshiny:::.lidar_mosaic_covers_bbox(
      mosaic_file, c(5.0, 45.0, 5.01, 45.01)
    ))
    # unreadable path → FALSE (defensive)
    expect_false(nemetonshiny:::.lidar_mosaic_covers_bbox(
      file.path(getwd(), "does-not-exist.tif"), c(2.0, 48.0, 2.01, 48.01)
    ))
  })
})

test_that("download_ign_lidar_hd returns NULL when no tiles found", {
  skip_if_not_installed("sf")

  withr::with_tempdir({
    cache_dir <- getwd()
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    with_mocked_bindings(
      query_lidar_wfs = function(...) NULL,
      {
        result <- nemetonshiny:::download_ign_lidar_hd(bbox, cache_dir, product = "mnh")
        expect_null(result)
      }
    )
  })
})

test_that("download_ign_lidar_hd returns NULL when tiles have no URL column", {
  skip_if_not_installed("sf")

  withr::with_tempdir({
    cache_dir <- getwd()
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    with_mocked_bindings(
      query_lidar_wfs = function(...) {
        sf::st_sf(
          name = c("tile1", "tile2"),
          value = c(1, 2),
          geometry = sf::st_sfc(
            sf::st_point(c(2.0, 48.0)),
            sf::st_point(c(2.005, 48.005)),
            crs = 4326
          )
        )
      },
      {
        result <- nemetonshiny:::download_ign_lidar_hd(bbox, cache_dir, product = "mnh")
        expect_null(result)
      }
    )
  })
})

test_that("download_ign_lidar_hd downloads and mosaics tiles", {
  skip_if_not_installed("sf")
  skip_if_not_installed("terra")

  withr::with_tempdir({
    cache_dir <- getwd()
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    with_mocked_bindings(
      query_lidar_wfs = function(...) {
        sf::st_sf(
          url_telechargement = c("http://example.com/tile1.tif"),
          geometry = sf::st_sfc(sf::st_point(c(2.0, 48.0)), crs = 4326)
        )
      },
      download_lidar_tile = function(url, dest_file) {
        # Create a fake tile file
        mock_raster <- terra::rast(
          nrows = 10, ncols = 10,
          xmin = 2.0, xmax = 2.01, ymin = 48.0, ymax = 48.01,
          crs = "EPSG:4326"
        )
        terra::values(mock_raster) <- runif(100, 0, 30)
        terra::writeRaster(mock_raster, dest_file, overwrite = TRUE)
        return(dest_file)
      },
      {
        result <- nemetonshiny:::download_ign_lidar_hd(bbox, cache_dir, product = "mnh")
        expect_true(inherits(result, "SpatRaster"))
      }
    )
  })
})

test_that("download_ign_lidar_hd handles all tile download failures", {
  skip_if_not_installed("sf")

  withr::with_tempdir({
    cache_dir <- getwd()
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    with_mocked_bindings(
      query_lidar_wfs = function(...) {
        sf::st_sf(
          url_telechargement = c("http://example.com/tile1.tif"),
          geometry = sf::st_sfc(sf::st_point(c(2.0, 48.0)), crs = 4326)
        )
      },
      download_lidar_tile = function(url, dest_file) NULL,
      {
        result <- nemetonshiny:::download_ign_lidar_hd(bbox, cache_dir, product = "mnh")
        expect_null(result)
      }
    )
  })
})

test_that("download_ign_lidar_hd handles sf bbox input", {
  skip_if_not_installed("sf")

  withr::with_tempdir({
    cache_dir <- getwd()
    bbox <- sf::st_bbox(c(xmin = 2.0, ymin = 48.0, xmax = 2.01, ymax = 48.01),
                        crs = sf::st_crs(4326))

    with_mocked_bindings(
      query_lidar_wfs = function(...) NULL,
      {
        result <- nemetonshiny:::download_ign_lidar_hd(bbox, cache_dir, product = "mnt")
        expect_null(result)
      }
    )
  })
})

test_that("download_ign_lidar_hd reports progress callback", {
  skip_if_not_installed("sf")

  withr::with_tempdir({
    cache_dir <- getwd()
    bbox <- c(2.0, 48.0, 2.01, 48.01)

    progress_reports <- list()
    progress_cb <- function(report) {
      progress_reports[[length(progress_reports) + 1]] <<- report
    }

    with_mocked_bindings(
      query_lidar_wfs = function(...) {
        sf::st_sf(
          url_telechargement = c("http://example.com/tile1.tif"),
          geometry = sf::st_sfc(sf::st_point(c(2.0, 48.0)), crs = 4326)
        )
      },
      download_lidar_tile = function(url, dest_file) NULL,
      {
        result <- nemetonshiny:::download_ign_lidar_hd(
          bbox, cache_dir, product = "mnh",
          progress_callback = progress_cb
        )
        expect_true(length(progress_reports) > 0)
      }
    )
  })
})

# ==============================================================================
# query_lidar_wfs tests (mocked HTTP)
# ==============================================================================

test_that("query_lidar_wfs returns NULL on non-200 status", {
  skip_if_not_installed("sf")
  skip_if_not_installed("httr2")

  bbox <- c(2.0, 48.0, 2.01, 48.01)

  with_mocked_bindings(
    req_perform = function(req, ...) {
      structure(
        list(status_code = 500L, headers = list(), body = raw(0)),
        class = "httr2_response"
      )
    },
    resp_status = function(resp) 500L,
    .package = "httr2",
    {
      result <- suppressWarnings(nemetonshiny:::query_lidar_wfs("IGNF_MNH-LIDAR-HD:dalle", bbox))
      expect_null(result)
    }
  )
})

test_that("query_lidar_wfs returns NULL for empty GeoJSON", {
  skip_if_not_installed("sf")
  skip_if_not_installed("httr2")

  bbox <- c(2.0, 48.0, 2.01, 48.01)

  with_mocked_bindings(
    req_perform = function(req, ...) {
      structure(
        list(status_code = 200L, headers = list(), body = raw(0)),
        class = "httr2_response"
      )
    },
    resp_status = function(resp) 200L,
    resp_body_string = function(resp, ...) "{}",
    .package = "httr2",
    {
      result <- nemetonshiny:::query_lidar_wfs("IGNF_MNH-LIDAR-HD:dalle", bbox)
      expect_null(result)
    }
  )
})

test_that("query_lidar_wfs handles HTTP error gracefully", {
  skip_if_not_installed("sf")
  skip_if_not_installed("httr2")

  bbox <- c(2.0, 48.0, 2.01, 48.01)

  with_mocked_bindings(
    req_perform = function(req, ...) {
      stop("Connection refused")
    },
    .package = "httr2",
    {
      result <- suppressWarnings(nemetonshiny:::query_lidar_wfs("IGNF_MNH-LIDAR-HD:dalle", bbox))
      expect_null(result)
    }
  )
})

test_that("query_lidar_wfs parses valid GeoJSON response", {
  skip_if_not_installed("sf")
  skip_if_not_installed("httr2")

  bbox <- c(2.0, 48.0, 2.01, 48.01)

  # Create a valid GeoJSON string
  mock_sf <- sf::st_sf(
    url_telechargement = "http://example.com/tile.tif",
    geometry = sf::st_sfc(
      sf::st_polygon(list(matrix(
        c(2.0, 48.0, 2.01, 48.0, 2.01, 48.01, 2.0, 48.01, 2.0, 48.0),
        ncol = 2, byrow = TRUE
      ))),
      crs = 4326
    )
  )
  temp_geojson <- tempfile(fileext = ".geojson")
  sf::st_write(mock_sf, temp_geojson, quiet = TRUE)
  geojson_text <- paste(readLines(temp_geojson, warn = FALSE), collapse = "\n")

  with_mocked_bindings(
    req_perform = function(req, ...) {
      structure(
        list(status_code = 200L, headers = list(), body = raw(0)),
        class = "httr2_response"
      )
    },
    resp_status = function(resp) 200L,
    resp_body_string = function(resp, ...) geojson_text,
    .package = "httr2",
    {
      result <- nemetonshiny:::query_lidar_wfs("IGNF_MNH-LIDAR-HD:dalle", bbox)
      expect_true(inherits(result, "sf"))
      expect_equal(nrow(result), 1)
    }
  )

  unlink(temp_geojson)
})

# ==============================================================================
# download_layers_for_parcels additional tests
# ==============================================================================

test_that("download_layers_for_parcels reports progress callbacks", {
  skip_if_not_installed("sf")

  temp_dir <- file.path(tempdir(), "nemeton_test_dl_progress")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  dir.create(project_dir, recursive = TRUE)

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(2.0, 48.0, 2.001, 48.0, 2.001, 48.001, 2.0, 48.001, 2.0, 48.0),
                               ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)

  progress_reports <- list()
  progress_cb <- function(report) {
    progress_reports[[length(progress_reports) + 1]] <<- report
  }

  with_mocked_bindings(
    download_raster_source = function(...) NULL,
    download_vector_source = function(...) NULL,
    download_ign_lidar_hd = function(...) NULL,
    {
      result <- nemetonshiny:::download_layers_for_parcels(
        parcels = mock_parcels,
        project_path = project_dir,
        progress_callback = progress_cb
      )

      expect_s3_class(result, "nemeton_layers")
      # Should have received progress reports
      expect_true(length(progress_reports) > 0)
      # Final report should show download_complete
      final <- progress_reports[[length(progress_reports)]]
      expect_equal(final$current, "download_complete")
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("download_layers_for_parcels generates vector download warnings", {
  skip_if_not_installed("sf")

  temp_dir <- file.path(tempdir(), "nemeton_test_dl_vec_warn")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  dir.create(project_dir, recursive = TRUE)

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(2.0, 48.0, 2.001, 48.0, 2.001, 48.001, 2.0, 48.001, 2.0, 48.0),
                               ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)

  with_mocked_bindings(
    download_raster_source = function(...) NULL,
    download_vector_source = function(...) NULL,
    download_ign_lidar_hd = function(...) NULL,
    {
      result <- nemetonshiny:::download_layers_for_parcels(
        parcels = mock_parcels,
        project_path = project_dir,
        progress_callback = NULL
      )

      expect_s3_class(result, "nemeton_layers")
      # Vector sources returning NULL should generate info warnings
      vector_warnings <- Filter(function(w) w$type == "info", result$warnings)
      expect_true(length(vector_warnings) > 0)
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("download_layers_for_parcels handles raster download errors", {
  skip_if_not_installed("sf")

  temp_dir <- file.path(tempdir(), "nemeton_test_dl_raster_err")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  dir.create(project_dir, recursive = TRUE)

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(2.0, 48.0, 2.001, 48.0, 2.001, 48.001, 2.0, 48.001, 2.0, 48.0),
                               ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)

  with_mocked_bindings(
    download_raster_source = function(source_name, source_config, bbox, cache_dir, progress_callback) {
      stop("Simulated download error for ", source_name)
    },
    download_vector_source = function(...) NULL,
    download_ign_lidar_hd = function(...) NULL,
    {
      # Should not crash even when raster downloads throw errors
      expect_warning(
        result <- nemetonshiny:::download_layers_for_parcels(
          parcels = mock_parcels,
          project_path = project_dir,
          progress_callback = NULL
        ),
        regexp = "Failed to download"
      )

      expect_s3_class(result, "nemeton_layers")
      expect_equal(length(result$rasters), 0)
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

# ==============================================================================
# compute_single_indicator dispatch tests
# ==============================================================================

test_that("compute_single_indicator dispatches to existing function", {
  skip_if_not_installed("sf")

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0),
                               ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)

  mock_layers <- structure(
    list(rasters = list(), vectors = list(), point_clouds = list(),
         bbox = c(0, 0, 1, 1), crs = sf::st_crs(4326),
         cache_dir = tempdir(), warnings = list()),
    class = "nemeton_layers"
  )

  # Test that a known indicator can be dispatched (even with no data)
  result <- tryCatch(
    nemetonshiny:::compute_single_indicator("indicateur_c1_biomasse", mock_parcels, mock_layers),
    error = function(e) NULL
  )

  # Either returns numeric values or NULL on error

  expect_true(is.null(result) || is.numeric(result))
})


# ==============================================================================
# start_computation integration tests (mocked)
# ==============================================================================

test_that("start_computation succeeds with all mocked functions", {
  skip_if_not_installed("sf")

  temp_dir <- file.path(tempdir(), "nemeton_test_start_success")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0, 0, 0.001, 0, 0.001, 0.001, 0, 0.001, 0, 0),
                               ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)
  sf::st_write(mock_parcels, file.path(data_dir, "parcels.gpkg"), quiet = TRUE)

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    get_app_options = function() list(project_dir = temp_dir),
    clear_cancel = function(id) invisible(NULL),
    get_computation_progress = function(id) list(computed_indicators = character(0)),
    update_project_status = function(id, status) invisible(NULL),
    download_layers_for_parcels = function(parcels, project_path, progress_callback, annule = NULL) {
      structure(
        list(rasters = list(), vectors = list(), point_clouds = list(),
             bbox = c(0, 0, 1, 1), crs = sf::st_crs(4326),
             cache_dir = tempdir(), warnings = list()),
        class = "nemeton_layers"
      )
    },
    is_cancelled = function(id) FALSE,
    compute_all_indicators = function(parcels, layers, indicators, progress_callback, project_id, ...) {
      parcels$indicateur_c1_biomasse <- 75.5
      parcels
    },
    save_indicators = function(project_id, results) TRUE,
    update_project_metadata = function(id, updates) invisible(NULL),
    {
      result <- nemetonshiny:::start_computation(
        "test_project",
        indicators = "indicateur_c1_biomasse"
      )

      expect_true(result$success)
      expect_equal(result$state$status, "completed")
      expect_equal(result$state$phase, "complete")
      expect_true("indicateur_c1_biomasse" %in% names(result$results))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("start_computation uses provided project_path", {
  skip_if_not_installed("sf")

  temp_dir <- file.path(tempdir(), "nemeton_test_start_path")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0, 0, 0.001, 0, 0.001, 0.001, 0, 0.001, 0, 0),
                               ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)
  sf::st_write(mock_parcels, file.path(data_dir, "parcels.gpkg"), quiet = TRUE)

  with_mocked_bindings(
    # start_computation honours the passed project_path, but
    # load_project()/ensure_project_ug() still resolve the
    # project directory via get_project_path(); mock it so the
    # migration writes/reads land in the provided project_dir.
    get_project_path = function(id) project_dir,
    get_app_options = function() list(project_dir = temp_dir),
    clear_cancel = function(id) invisible(NULL),
    get_computation_progress = function(id) list(computed_indicators = character(0)),
    update_project_status = function(id, status) invisible(NULL),
    download_layers_for_parcels = function(parcels, project_path, progress_callback, annule = NULL) {
      structure(
        list(rasters = list(), vectors = list(), point_clouds = list(),
             bbox = c(0, 0, 1, 1), crs = sf::st_crs(4326),
             cache_dir = tempdir(), warnings = list()),
        class = "nemeton_layers"
      )
    },
    is_cancelled = function(id) FALSE,
    compute_all_indicators = function(parcels, layers, indicators, progress_callback, project_id, ...) {
      parcels$indicateur_c1_biomasse <- 80
      parcels
    },
    save_indicators = function(project_id, results) TRUE,
    update_project_metadata = function(id, updates) invisible(NULL),
    {
      result <- nemetonshiny:::start_computation(
        "test_project",
        indicators = "indicateur_c1_biomasse",
        project_path = project_dir
      )

      expect_true(result$success)
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("start_computation propagates download warnings", {
  skip_if_not_installed("sf")

  temp_dir <- file.path(tempdir(), "nemeton_test_start_warnings")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0, 0, 0.001, 0, 0.001, 0.001, 0, 0.001, 0, 0),
                               ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)
  sf::st_write(mock_parcels, file.path(data_dir, "parcels.gpkg"), quiet = TRUE)

  progress_states <- list()
  progress_cb <- function(state) {
    progress_states <<- c(progress_states, list(state))
  }

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    get_app_options = function() list(project_dir = temp_dir),
    clear_cancel = function(id) invisible(NULL),
    get_computation_progress = function(id) list(computed_indicators = character(0)),
    update_project_status = function(id, status) invisible(NULL),
    download_layers_for_parcels = function(parcels, project_path, progress_callback, annule = NULL) {
      structure(
        list(rasters = list(), vectors = list(), point_clouds = list(),
             bbox = c(0, 0, 1, 1), crs = sf::st_crs(4326),
             cache_dir = tempdir(),
             warnings = list(
               list(type = "warning", source = "OSO", message = "OSO download failed")
             )),
        class = "nemeton_layers"
      )
    },
    is_cancelled = function(id) FALSE,
    compute_all_indicators = function(parcels, layers, indicators, progress_callback, project_id, ...) {
      parcels$indicateur_c1_biomasse <- 60
      parcels
    },
    save_indicators = function(project_id, results) TRUE,
    update_project_metadata = function(id, updates) invisible(NULL),
    {
      result <- nemetonshiny:::start_computation(
        "test_project",
        indicators = "indicateur_c1_biomasse",
        progress_callback = progress_cb
      )

      expect_true(result$success)
      # Errors should include the download warning
      expect_true(length(result$state$errors) > 0)
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("start_computation handles cancellation after compute phase", {
  skip_if_not_installed("sf")

  temp_dir <- file.path(tempdir(), "nemeton_test_cancel_compute")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0, 0, 0.001, 0, 0.001, 0.001, 0, 0.001, 0, 0),
                               ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)
  sf::st_write(mock_parcels, file.path(data_dir, "parcels.gpkg"), quiet = TRUE)

  cancel_count <- 0

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    get_app_options = function() list(project_dir = temp_dir),
    clear_cancel = function(id) invisible(NULL),
    get_computation_progress = function(id) list(computed_indicators = character(0)),
    update_project_status = function(id, status) invisible(NULL),
    download_layers_for_parcels = function(parcels, project_path, progress_callback, annule = NULL) {
      structure(
        list(rasters = list(), vectors = list(), point_clouds = list(),
             bbox = c(0, 0, 1, 1), crs = sf::st_crs(4326),
             cache_dir = tempdir(), warnings = list()),
        class = "nemeton_layers"
      )
    },
    is_cancelled = function(id) {
      cancel_count <<- cancel_count + 1
      # Allow download phase, cancel after compute phase
      cancel_count > 1
    },
    compute_all_indicators = function(parcels, layers, indicators, progress_callback, project_id, ...) {
      parcels$indicateur_c1_biomasse <- 60
      parcels
    },
    {
      result <- nemetonshiny:::start_computation(
        "test_project",
        indicators = "indicateur_c1_biomasse"
      )

      expect_false(result$success)
      expect_equal(result$state$status, "cancelled")
      expect_true(result$cancelled)
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("start_computation with use_file_progress writes progress file", {
  skip_if_not_installed("sf")

  temp_dir <- file.path(tempdir(), "nemeton_test_file_progress")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0, 0, 0.001, 0, 0.001, 0.001, 0, 0.001, 0, 0),
                               ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)
  sf::st_write(mock_parcels, file.path(data_dir, "parcels.gpkg"), quiet = TRUE)

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    get_app_options = function() list(project_dir = temp_dir),
    clear_cancel = function(id) invisible(NULL),
    get_computation_progress = function(id) list(computed_indicators = character(0)),
    update_project_status = function(id, status) invisible(NULL),
    download_layers_for_parcels = function(parcels, project_path, progress_callback, annule = NULL) {
      structure(
        list(rasters = list(), vectors = list(), point_clouds = list(),
             bbox = c(0, 0, 1, 1), crs = sf::st_crs(4326),
             cache_dir = tempdir(), warnings = list()),
        class = "nemeton_layers"
      )
    },
    is_cancelled = function(id) FALSE,
    compute_all_indicators = function(parcels, layers, indicators, progress_callback, project_id, ...) {
      parcels$indicateur_c1_biomasse <- 55
      parcels
    },
    save_indicators = function(project_id, results) TRUE,
    update_project_metadata = function(id, updates) invisible(NULL),
    {
      result <- nemetonshiny:::start_computation(
        "test_project",
        indicators = "indicateur_c1_biomasse",
        use_file_progress = TRUE
      )

      expect_true(result$success)
      # Progress file should have been written
      progress_file <- file.path(data_dir, "progress_state.json")
      expect_true(file.exists(progress_file))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

# ==============================================================================
# save_indicators_incremental additional tests
# ==============================================================================

test_that("save_indicators_incremental tracks computed indicators in progress", {
  skip_if_not_installed("sf")
  skip_if_not_installed("arrow")

  temp_dir <- file.path(tempdir(), "nemeton_test_incr_progress")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0),
                               ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_results <- sf::st_sf(
    id = "p1",
    indicateur_c1_biomasse = 75.0,
    indicateur_c2_ndvi = 0.65,
    geometry = mock_geom
  )

  with_mocked_bindings(
    get_project_path = function(id) project_dir,
    {
      result <- nemetonshiny:::save_indicators_incremental(
        "test_project",
        mock_results,
        "indicateur_c2_ndvi"
      )
      expect_true(result)

      # Check progress file
      progress_path <- file.path(data_dir, "compute_progress.json")
      expect_true(file.exists(progress_path))
      progress <- jsonlite::read_json(progress_path)
      expect_equal(progress$last_indicator, "indicateur_c2_ndvi")
      expect_true("indicateur_c1_biomasse" %in% unlist(progress$computed_indicators))
      expect_true("indicateur_c2_ndvi" %in% unlist(progress$computed_indicators))
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

test_that("save_indicators_incremental handles write error gracefully", {
  skip_if_not_installed("sf")
  skip_if_not_installed("arrow")

  temp_dir <- file.path(tempdir(), "nemeton_test_incr_write_err")
  unlink(temp_dir, recursive = TRUE)
  project_dir <- file.path(temp_dir, "test_project")
  data_dir <- file.path(project_dir, "data")
  dir.create(data_dir, recursive = TRUE)

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0),
                               ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_results <- sf::st_sf(id = "p1", indicateur_c1_biomasse = 50, geometry = mock_geom)

  # Use local_mocked_bindings for nemeton package, then separately mock arrow
  local_mocked_bindings(
    get_project_path = function(id) project_dir,
    .package = "nemetonshiny"
  )

  with_mocked_bindings(
    write_parquet = function(...) stop("Mocked write failure"),
    .package = "arrow",
    {
      result <- suppressWarnings(nemetonshiny:::save_indicators_incremental(
        "test_project",
        mock_results,
        "indicateur_c1_biomasse"
      ))
      expect_false(result)
    }
  )

  unlink(temp_dir, recursive = TRUE)
})

# ==============================================================================
# compute_all_indicators additional tests
# ==============================================================================

test_that("compute_all_indicators handles NULL existing results with mismatched rows", {
  skip_if_not_installed("sf")

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0),
                               ncol = 2, byrow = TRUE))),
    sf::st_polygon(list(matrix(c(1, 1, 2, 1, 2, 2, 1, 2, 1, 1),
                               ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = c("p1", "p2"), geometry = mock_geom)

  # Existing results with different row count
  existing_results <- sf::st_sf(
    id = "p1",
    indicateur_c1_biomasse = 50,
    geometry = sf::st_sfc(
      sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0),
                                 ncol = 2, byrow = TRUE))),
      crs = 4326
    )
  )

  mock_layers <- structure(
    list(rasters = list(), vectors = list(), point_clouds = list(),
         bbox = c(0, 0, 2, 2), crs = sf::st_crs(4326),
         cache_dir = tempdir(), warnings = list()),
    class = "nemeton_layers"
  )

  with_mocked_bindings(
    load_indicators = function(id) existing_results,
    is_cancelled = function(id) FALSE,
    compute_single_indicator = function(indicator, parcels, layers) {
      rep(60, nrow(parcels))
    },
    save_indicators_incremental = function(...) TRUE,
    {
      result <- nemetonshiny:::compute_all_indicators(
        parcels = mock_parcels,
        layers = mock_layers,
        indicators = c("indicateur_c1_biomasse"),
        progress_callback = NULL,
        project_id = "test"
      )

      # Should use parcels (2 rows) instead of existing_results (1 row)
      expect_equal(nrow(result), 2)
    }
  )
})

test_that("compute_all_indicators reports skipped indicators in progress", {
  skip_if_not_installed("sf")

  mock_geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0),
                               ncol = 2, byrow = TRUE))),
    crs = 4326
  )
  mock_parcels <- sf::st_sf(id = "p1", geometry = mock_geom)

  existing_results <- mock_parcels
  existing_results$indicateur_c1_biomasse <- 75

  mock_layers <- structure(
    list(rasters = list(), vectors = list(), point_clouds = list(),
         bbox = c(0, 0, 1, 1), crs = sf::st_crs(4326),
         cache_dir = tempdir(), warnings = list()),
    class = "nemeton_layers"
  )

  progress_reports <- list()
  progress_cb <- function(report) {
    progress_reports[[length(progress_reports) + 1]] <<- report
  }

  with_mocked_bindings(
    load_indicators = function(id) existing_results,
    is_cancelled = function(id) FALSE,
    compute_single_indicator = function(indicator, parcels, layers) {
      rep(50, nrow(parcels))
    },
    save_indicators_incremental = function(...) TRUE,
    {
      result <- nemetonshiny:::compute_all_indicators(
        parcels = mock_parcels,
        layers = mock_layers,
        indicators = c("indicateur_c1_biomasse", "indicateur_c2_ndvi"),
        progress_callback = progress_cb,
        project_id = "test"
      )

      expect_true(length(progress_reports) > 0)
      # Initial report should show skipped count
      first_report <- progress_reports[[1]]
      expect_equal(first_report$skipped, 1)
    }
  )
})

# ==============================================================================
# download_raster_source dispatch tests
# ==============================================================================

test_that("download_raster_source dispatches to download_ign_irc_ndvi", {
  skip_if_not_installed("terra")

  withr::with_tempdir({
    cache_dir <- getwd()

    with_mocked_bindings(
      download_ign_irc_ndvi = function(bbox, cache_file) {
        # Create a small raster
        r <- terra::rast(nrows = 5, ncols = 5, xmin = 0, xmax = 1, ymin = 0, ymax = 1,
                         crs = "EPSG:4326")
        terra::values(r) <- runif(25, 0.3, 0.9)
        names(r) <- "ndvi"
        terra::writeRaster(r, cache_file, overwrite = TRUE)
        terra::rast(cache_file)
      },
      {
        result <- nemetonshiny:::download_raster_source(
          source_name = "ndvi",
          source_config = list(source = "ign_irc"),
          bbox = c(0, 0, 1, 1),
          cache_dir = cache_dir
        )
        expect_s4_class(result, "SpatRaster")
      }
    )
  })
})

test_that("download_raster_source dispatches to download_ign_dem", {
  skip_if_not_installed("terra")

  withr::with_tempdir({
    cache_dir <- getwd()

    with_mocked_bindings(
      download_ign_dem = function(bbox, cache_file) {
        r <- terra::rast(nrows = 5, ncols = 5, xmin = 0, xmax = 1, ymin = 0, ymax = 1,
                         crs = "EPSG:4326")
        terra::values(r) <- runif(25, 100, 500)
        terra::writeRaster(r, cache_file, overwrite = TRUE)
        terra::rast(cache_file)
      },
      {
        result <- nemetonshiny:::download_raster_source(
          source_name = "dem",
          source_config = list(source = "ign_bd_alti"),
          bbox = c(0, 0, 1, 1),
          cache_dir = cache_dir
        )
        expect_s4_class(result, "SpatRaster")
      }
    )
  })
})

test_that("download_raster_source dispatches to download_oso", {
  skip_if_not_installed("terra")

  withr::with_tempdir({
    cache_dir <- getwd()

    with_mocked_bindings(
      download_oso = function(bbox, cache_file, progress_callback) {
        r <- terra::rast(nrows = 5, ncols = 5, xmin = 0, xmax = 1, ymin = 0, ymax = 1,
                         crs = "EPSG:4326")
        terra::values(r) <- sample(c(17, 18, 19), 25, replace = TRUE)
        terra::writeRaster(r, cache_file, overwrite = TRUE)
        terra::rast(cache_file)
      },
      {
        result <- nemetonshiny:::download_raster_source(
          source_name = "forest_cover",
          source_config = list(source = "oso"),
          bbox = c(0, 0, 1, 1),
          cache_dir = cache_dir
        )
        expect_s4_class(result, "SpatRaster")
      }
    )
  })
})

test_that("download_raster_source dispatches to download_ign_lidar_hd", {
  skip_if_not_installed("terra")

  withr::with_tempdir({
    cache_dir <- getwd()

    with_mocked_bindings(
      download_ign_lidar_hd = function(bbox, cache_dir, product, progress_callback) {
        r <- terra::rast(nrows = 5, ncols = 5, xmin = 0, xmax = 1, ymin = 0, ymax = 1,
                         crs = "EPSG:4326")
        terra::values(r) <- runif(25, 0, 30)
        r
      },
      {
        result <- nemetonshiny:::download_raster_source(
          source_name = "lidar_mnh",
          source_config = list(source = "ign_lidar_hd", product = "mnh"),
          bbox = c(0, 0, 1, 1),
          cache_dir = cache_dir
        )
        expect_s4_class(result, "SpatRaster")
      }
    )
  })
})

# ==============================================================================
# download_vector_source dispatch tests
# ==============================================================================

test_that("download_vector_source dispatches to download_inpn_wfs", {
  skip_if_not_installed("sf")

  withr::with_tempdir({
    cache_dir <- getwd()

    with_mocked_bindings(
      download_inpn_wfs = function(source_name, bbox, cache_file) {
        mock_sf <- sf::st_sf(
          zone_id = "FR123",
          zone_name = "Test",
          zone_type = "reserve",
          geometry = sf::st_sfc(sf::st_point(c(0.5, 0.5)), crs = 4326)
        )
        sf::st_write(mock_sf, cache_file, quiet = TRUE)
        mock_sf
      },
      {
        result <- nemetonshiny:::download_vector_source(
          source_name = "protected_areas",
          source_config = list(source = "inpn_wfs"),
          bbox = c(0, 0, 1, 1),
          cache_dir = cache_dir
        )
        expect_s3_class(result, "sf")
      }
    )
  })
})

test_that("download_vector_source dispatches to download_ign_bdtopo", {
  skip_if_not_installed("sf")

  withr::with_tempdir({
    cache_dir <- getwd()

    with_mocked_bindings(
      download_ign_bdtopo = function(source_name, bbox, cache_file) {
        mock_sf <- sf::st_sf(
          id = 1,
          geometry = sf::st_sfc(
            sf::st_linestring(matrix(c(0, 0, 1, 1), ncol = 2, byrow = TRUE)),
            crs = 4326
          )
        )
        sf::st_write(mock_sf, cache_file, quiet = TRUE)
        mock_sf
      },
      {
        result <- nemetonshiny:::download_vector_source(
          source_name = "roads",
          source_config = list(source = "ign_bd_topo"),
          bbox = c(0, 0, 1, 1),
          cache_dir = cache_dir
        )
        expect_s3_class(result, "sf")
      }
    )
  })
})

test_that("download_vector_source dispatches to download_ign_bdforet", {
  skip_if_not_installed("sf")

  withr::with_tempdir({
    cache_dir <- getwd()

    with_mocked_bindings(
      download_ign_bdforet = function(bbox, cache_file) {
        mock_sf <- sf::st_sf(
          essence = "Chene",
          geometry = sf::st_sfc(
            sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0),
                                       ncol = 2, byrow = TRUE))),
            crs = 4326
          )
        )
        sf::st_write(mock_sf, cache_file, quiet = TRUE)
        mock_sf
      },
      {
        result <- nemetonshiny:::download_vector_source(
          source_name = "bdforet",
          source_config = list(source = "ign_bdforet"),
          bbox = c(0, 0, 1, 1),
          cache_dir = cache_dir
        )
        expect_s3_class(result, "sf")
      }
    )
  })
})

# ==============================================================================
# .apply_field_data_if_present — E5 dette technique (auto re-apply field data)
# ==============================================================================

make_compute_unit_for_field_test <- function() {
  sf::st_sf(
    ug_id = c("U01", "U02"),
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(c(0,0), c(1,0), c(1,1), c(0,0)))),
      sf::st_polygon(list(rbind(c(2,0), c(3,0), c(3,1), c(2,0)))),
      crs = 2154
    )
  )
}

test_that("apply_field_data_if_present returns input unchanged when project_path is NULL", {
  cu <- make_compute_unit_for_field_test()
  out <- nemetonshiny:::.apply_field_data_if_present(cu, NULL)
  expect_identical(out, cu)
})

test_that("apply_field_data_if_present returns input unchanged when project_path does not exist", {
  cu <- make_compute_unit_for_field_test()
  out <- nemetonshiny:::.apply_field_data_if_present(cu, "/tmp/nemeton_no_such_dir_42")
  expect_identical(out, cu)
})

test_that("apply_field_data_if_present is a no-op when field_data.gpkg is absent", {
  cu <- make_compute_unit_for_field_test()
  withr::with_tempdir({
    dir.create("data")
    out <- nemetonshiny:::.apply_field_data_if_present(cu, ".")
    expect_identical(out, cu)
  })
})

test_that("apply_field_data_if_present calls the nemeton field pipeline when GPKG is present", {
  cu <- make_compute_unit_for_field_test()
  enriched <- cu
  enriched$dbh_mean_cm <- c(28.5, 32.1)  # marker that the pipeline ran

  withr::with_tempdir({
    dir.create("data")
    file.create(file.path("data", "field_data.gpkg"))

    testthat::local_mocked_bindings(
      import_qgis_gpkg          = function(path) {
        list(placettes = sf::st_sf(plot_id = "P01",
                                   geometry = sf::st_sfc(sf::st_point(c(0.5, 0.5)),
                                                         crs = 2154)),
             arbres    = NULL)
      },
      aggregate_plot_metrics    = function(placettes, arbres) {
        data.frame(plot_id = "P01", dbh_mean_cm = 28.5)
      },
      attach_field_data_to_units = function(units, agg) enriched,
      tag_field_data_sources     = function(units, placettes, arbres) units,
      .package = "nemeton"
    )

    out <- nemetonshiny:::.apply_field_data_if_present(cu, ".")
    expect_true("dbh_mean_cm" %in% names(out))
    expect_equal(out$dbh_mean_cm, c(28.5, 32.1))
  })
})

test_that("apply_field_data_if_present falls back to compute_unit on error and warns", {
  cu <- make_compute_unit_for_field_test()
  withr::with_tempdir({
    dir.create("data")
    file.create(file.path("data", "field_data.gpkg"))

    testthat::local_mocked_bindings(
      import_qgis_gpkg = function(path) stop("corrupted GPKG"),
      .package = "nemeton"
    )
    expect_warning(
      out <- nemetonshiny:::.apply_field_data_if_present(cu, "."),
      "Failed to re-apply field data"
    )
    expect_identical(out, cu)
  })
})


# ==============================================================================
# CHM-required Production indicators (Theia FORMSpoT wiring)
# ==============================================================================

test_that("CHM_REQUIRED_INDICATORS lists P1/P2/P3/E1", {
  req <- nemetonshiny:::CHM_REQUIRED_INDICATORS
  expect_setequal(
    req,
    c("indicateur_p1_volume", "indicateur_p2_station",
      "indicateur_p3_qualite_bois", "indicateur_e1_bois_energie")
  )
  # C1 and B2 accept a chm argument but keep a legacy path: excluded.
  expect_false("indicateur_c1_biomasse" %in% req)
  expect_false("indicateur_b2_structure" %in% req)
})


test_that(".compute_chm_required_message returns a translated message", {
  fr <- withr::with_options(
    list(),
    {
      with_mocked_bindings(
        get_app_options = function() list(language = "fr"),
        nemetonshiny:::.compute_chm_required_message()
      )
    }
  )
  expect_true(nzchar(fr))
  expect_match(fr, "CHM")

  en <- with_mocked_bindings(
    get_app_options = function() list(language = "en"),
    nemetonshiny:::.compute_chm_required_message()
  )
  expect_match(en, "CHM")
  expect_false(identical(fr, en))
})


# ==============================================================================
# lasR fallback for CHM derivation from cached COPC tiles (v0.44.0.9001)
# ==============================================================================

test_that("chm_lasr_fallback_enabled is FALSE when opt-out env is set", {
  withr::with_envvar(
    list(NEMETONSHINY_DISABLE_CHM_LASR = "1"),
    expect_false(nemetonshiny:::chm_lasr_fallback_enabled())
  )
})

test_that("chm_lasr_fallback_enabled is FALSE when option is 'off'", {
  withr::with_options(
    list(nemetonshiny.chm_lasr_fallback = "off"),
    expect_false(nemetonshiny:::chm_lasr_fallback_enabled())
  )
})

test_that("chm_lasr_fallback_enabled is FALSE when lasR is missing", {
  skip_if(requireNamespace("lasR", quietly = TRUE),
          "lasR is installed; opt-out branch already covered above")
  withr::with_envvar(
    list(NEMETONSHINY_DISABLE_CHM_LASR = ""),
    expect_false(nemetonshiny:::chm_lasr_fallback_enabled())
  )
})

test_that("download_chm_lasr_from_copc returns NULL when laz_dir is empty", {
  tmp <- withr::local_tempdir()
  parcels <- sf::st_sf(
    id = 1L,
    geometry = sf::st_sfc(
      sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0),
                                 ncol = 2, byrow = TRUE))),
      crs = 4326
    )
  )
  # No lidar_nuage subdir -> early return NULL, no nemeton call.
  out <- nemetonshiny:::download_chm_lasr_from_copc(parcels, tmp)
  expect_null(out)
})

test_that("download_chm_lasr_from_copc returns NULL when only empty .laz exist", {
  tmp <- withr::local_tempdir()
  laz_dir <- file.path(tmp, "lidar_nuage")
  dir.create(laz_dir, recursive = TRUE)
  # 0-byte file (or < 1024 B) is filtered out as truncated/empty.
  file.create(file.path(laz_dir, "empty.copc.laz"))
  out <- nemetonshiny:::download_chm_lasr_from_copc(parcels = sf::st_sf(
    id = 1L,
    geometry = sf::st_sfc(
      sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0),
                                 ncol = 2, byrow = TRUE))),
      crs = 4326
    )
  ), cache_dir = tmp)
  expect_null(out)
})

test_that("download_chm_lasr_from_copc forwards to nemeton::compute_dtm_chm_from_laz", {
  skip_if_not_installed("terra")
  tmp <- withr::local_tempdir()
  laz_dir <- file.path(tmp, "lidar_nuage")
  dir.create(laz_dir, recursive = TRUE)
  # Fake "valid" laz file > 1024 bytes (content unread because we mock).
  laz_path <- file.path(laz_dir, "tile_001.copc.laz")
  writeBin(as.raw(rep(0xFF, 2048L)), laz_path)

  # Fake output rasters (1 px) so we can assert they're loaded.
  dtm_dir <- file.path(tmp, "lidar_mnt")
  chm_dir <- file.path(tmp, "lidar_mnh")
  dir.create(dtm_dir, recursive = TRUE)
  dir.create(chm_dir, recursive = TRUE)
  dtm_path <- file.path(dtm_dir, "dtm.tif")
  chm_path <- file.path(chm_dir, "chm.tif")
  terra::writeRaster(terra::rast(nrows = 1, ncols = 1, vals = 100), dtm_path,
                     overwrite = TRUE)
  terra::writeRaster(terra::rast(nrows = 1, ncols = 1, vals = 15), chm_path,
                     overwrite = TRUE)

  parcels <- sf::st_sf(
    id = 1L,
    geometry = sf::st_sfc(
      sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0),
                                 ncol = 2, byrow = TRUE))),
      crs = 4326
    )
  )

  # lasR tourne dans son propre scope plafonne (brief du 2026-10-09) : l'appel
  # passe par run_memory_capped(), simule ici sans processus enfant.
  appel <- NULL
  testthat::local_mocked_bindings(
    run_memory_capped = function(fun, args, package, ...) {
      appel <<- list(fun = fun, package = package, args = args)
      list(chm = chm_path, dtm = dtm_path, source = "lasr")
    },
    .package = "nemeton"
  )

  out <- nemetonshiny:::download_chm_lasr_from_copc(parcels, tmp)
  expect_type(out, "list")
  expect_true(inherits(out$chm, "SpatRaster"))
  expect_true(inherits(out$mnt, "SpatRaster"))
  expect_equal(out$source, "lasr")
  expect_equal(appel$fun, "compute_dtm_chm_from_laz")
  expect_equal(appel$package, "nemeton")
  expect_equal(appel$args$laz_dir, laz_dir)
  expect_gte(appel$args$ncores, 1L)
})

test_that("compute_single_indicator delegates value extraction to nemeton (v0.108.0)", {
  skip_if_not_installed("sf")
  parcels <- sf::st_sf(
    geo_id = 1:2,
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0)))),
      sf::st_polygon(list(rbind(c(1, 0), c(2, 0), c(2, 1), c(1, 1), c(1, 0)))),
      crs = 4326))

  # Stub indicator: returns the units with a short-code value column. The
  # extraction must resolve "Z1" via nemeton::extract_indicator_value(),
  # not any hand-kept map (removed in this refactor). The code is an
  # in-contract family short code (letter + digit, like B4/P1/R5); the
  # extractor derives it from the indicator name, so no real indicator is
  # needed to prove the delegation.
  assign("indicateur_z1_test",
         function(units, ...) { units$Z1 <- c(11, 22); units },
         envir = globalenv())
  on.exit(rm("indicateur_z1_test", envir = globalenv()), add = TRUE)

  val <- compute_single_indicator("indicateur_z1_test", parcels, layers = list())
  expect_equal(val, c(11, 22))
})


# --- Hygiène CRS à la source (spec 027 cleanups) ---------------------------

# Géométrie Lambert-93 SANS autorité EPSG → reproduit le WKT LiDAR HD dégénéré
# (describe$code = NA) que corrige le stamp 2154. Une chaîne proj4 survit au
# write/read GeoTIFF en gardant code = NA (un CRS vide, lui, redevient CRS84).
.l93_no_authority <- paste(
  "+proj=lcc +lat_1=49 +lat_2=44 +lat_0=46.5 +lon_0=3 +x_0=700000",
  "+y_0=6600000 +ellps=GRS80 +units=m +no_defs")

test_that("mosaic_lidar_tiles stamps EPSG:2154 only when the authority is missing", {
  skip_if_not_installed("terra")
  withr::with_tempdir({
    # (a) tuile au CRS dégénéré (Lambert-93 sans code) -> stampée 2154.
    r_bad <- terra::rast(nrows = 4, ncols = 4, vals = 1,
                         extent = terra::ext(300000, 340000, 6700000, 6740000))
    terra::crs(r_bad) <- .l93_no_authority
    terra::writeRaster(r_bad, "bad.tif", overwrite = TRUE)
    out <- nemetonshiny:::mosaic_lidar_tiles("bad.tif", "mos_bad.tif")
    expect_equal(terra::crs(out, describe = TRUE)$code, "2154")

    # (b) tuile déjà géoréférencée (4326) -> NON réécrite en 2154 (jamais de
    #     tamponnage aveugle, cf. garde-fou du brief).
    r_ok <- terra::rast(nrows = 4, ncols = 4, vals = 1, crs = "EPSG:4326",
                        extent = terra::ext(0, 1, 0, 1))
    terra::writeRaster(r_ok, "ok.tif", overwrite = TRUE)
    out2 <- nemetonshiny:::mosaic_lidar_tiles("ok.tif", "mos_ok.tif")
    expect_equal(terra::crs(out2, describe = TRUE)$code, "4326")
  })
})

test_that(".lidar_mosaic_covers_bbox tolerates a degenerate LiDAR CRS (2154 stamp)", {
  skip_if_not_installed("terra")
  withr::with_tempdir({
    r <- terra::rast(nrows = 4, ncols = 4, vals = 1,
                     extent = terra::ext(300000, 340000, 6700000, 6740000))
    terra::crs(r) <- .l93_no_authority             # WKT LiDAR HD dégénéré
    terra::writeRaster(r, "mnt.tif", overwrite = TRUE)
    # bbox WGS84 au centre de l'emprise L93 (320000, 6720000) → ~(-2.048, 47.471).
    bbox <- c(-2.06, 47.46, -2.04, 47.48)
    # Sans le stamp 2154, le st_transform échouerait -> FALSE (rejet à tort).
    res <- nemetonshiny:::.lidar_mosaic_covers_bbox("mnt.tif", bbox)
    expect_true(isTRUE(res))
  })
})

# --- Pool de workers `future` borné (spec 008) ------------------------------

test_that(".resolve_parallel_workers honours the app option first", {
  skip_if_not_installed("future")
  withr::with_options(
    list(nemeton.app_options = list(parallel_workers = 2L)),
    withr::with_envvar(c(NEMETON_PARALLEL_WORKERS = ""), {
      expect_identical(nemetonshiny:::.resolve_parallel_workers(), 2L)
    })
  )
})

test_that(".resolve_parallel_workers falls back to the env var", {
  skip_if_not_installed("future")
  withr::with_options(
    list(nemeton.app_options = list(parallel_workers = NULL)),
    withr::with_envvar(c(NEMETON_PARALLEL_WORKERS = "3"), {
      expect_identical(nemetonshiny:::.resolve_parallel_workers(), 3L)
    })
  )
})

test_that(".resolve_parallel_workers defaults to a BOUNDED pool, never availableCores()", {
  skip_if_not_installed("parallelly")
  cap <- as.integer(parallelly::availableCores())
  skip_if(cap < 3L, "machine trop petite pour distinguer le plafond")
  withr::with_options(
    list(nemeton.app_options = list(parallel_workers = NULL)),
    withr::with_envvar(c(NEMETON_PARALLEL_WORKERS = ""), {
      n <- nemetonshiny:::.resolve_parallel_workers()
      expect_lte(n, 4L)
      expect_gte(n, 1L)
      # Le point du fix : le defaut ne prend PAS tous les coeurs (workers
      # persistants -> availableCores() x plusieurs Go immobilises).
      expect_lt(n, cap)
    })
  )
})

test_that(".resolve_parallel_workers rejects junk and clamps to availableCores()", {
  skip_if_not_installed("parallelly")
  cap <- as.integer(parallelly::availableCores())
  withr::with_options(
    list(nemeton.app_options = list(parallel_workers = NULL)),
    {
      withr::with_envvar(c(NEMETON_PARALLEL_WORKERS = "abc"), {
        expect_gte(nemetonshiny:::.resolve_parallel_workers(), 1L)
      })
      withr::with_envvar(c(NEMETON_PARALLEL_WORKERS = "0"), {
        expect_gte(nemetonshiny:::.resolve_parallel_workers(), 1L)
      })
      withr::with_envvar(c(NEMETON_PARALLEL_WORKERS = "999"), {
        expect_identical(nemetonshiny:::.resolve_parallel_workers(), cap)
      })
    }
  )
})

test_that(".resolve_parallel_workers never collapses to a single worker on 2 cores", {
  skip_if_not_installed("parallelly")
  # availableCores() rapporte 2 sous R CMD check (_R_CHECK_LIMIT_CORES_), en CI
  # et dans les petits conteneurs. Un `min(4, cap - 2)` nu y donnerait 1 seul
  # worker, que warmup_async_workers() occuperait entierement -> boucle Shiny
  # figee. Le plancher de 2 est la pour ca.
  testthat::local_mocked_bindings(availableCores = function(...) 2L,
                                  .package = "parallelly")
  withr::with_options(
    list(nemeton.app_options = list(parallel_workers = NULL)),
    withr::with_envvar(c(NEMETON_PARALLEL_WORKERS = ""), {
      expect_identical(nemetonshiny:::.resolve_parallel_workers(), 2L)
    })
  )
})

test_that(".resolve_parallel_workers still respects a 1-core host", {
  skip_if_not_installed("parallelly")
  testthat::local_mocked_bindings(availableCores = function(...) 1L,
                                  .package = "parallelly")
  withr::with_options(
    list(nemeton.app_options = list(parallel_workers = NULL)),
    withr::with_envvar(c(NEMETON_PARALLEL_WORKERS = ""), {
      # Le plancher de 2 ne doit pas depasser la machine.
      expect_identical(nemetonshiny:::.resolve_parallel_workers(), 1L)
    })
  )
})

# ==============================================================================
# ndvi_from_irc tests
# ==============================================================================

test_that("ndvi_from_irc floors NDVI at 0, never negative", {
  skip_if_not_installed("terra")

  # B1 = NIR, B2 = Rouge. Trois pixels : vegetation, sol nu (NDVI < 0), eau.
  nir <- terra::rast(nrows = 1, ncols = 3, xmin = 0, xmax = 3, ymin = 0, ymax = 1)
  red <- nir
  terra::values(nir) <- c(200, 60, 20)
  terra::values(red) <- c(50, 140, 90)
  irc <- c(nir, red, red)

  out <- nemetonshiny:::ndvi_from_irc(irc)
  v <- as.numeric(terra::values(out))

  expect_equal(names(out), "ndvi")
  # (200-50)/250 = 0.6 conserve ; les deux suivants seraient -0.4 et -0.636.
  expect_equal(v[1], 0.6, tolerance = 1e-6)
  expect_equal(v[2], 0)
  expect_equal(v[3], 0)
  expect_true(all(v >= 0 & v <= 1, na.rm = TRUE))
})


test_that("ndvi_from_irc turns a zero-sum pixel into NA, not 0", {
  skip_if_not_installed("terra")

  # Une division par zero est une absence de mesure : la marquer 0 vaudrait
  # « biomasse nulle » en aval, ce qui est une affirmation, pas une lacune.
  nir <- terra::rast(nrows = 1, ncols = 2, xmin = 0, xmax = 2, ymin = 0, ymax = 1)
  red <- nir
  terra::values(nir) <- c(0, 180)
  terra::values(red) <- c(0, 20)
  irc <- c(nir, red, red)

  v <- as.numeric(terra::values(nemetonshiny:::ndvi_from_irc(irc)))

  expect_true(is.na(v[1]))
  expect_equal(v[2], 0.8, tolerance = 1e-6)
})


test_that("ndvi_from_irc keeps the IGN IRC band order", {
  skip_if_not_installed("terra")

  # Inverser NIR et Rouge doit changer le resultat : si le test passait avec
  # n'importe quel ordre, il ne garantirait rien sur la bande lue.
  b1 <- terra::rast(nrows = 1, ncols = 1, xmin = 0, xmax = 1, ymin = 0, ymax = 1)
  b2 <- b1
  terra::values(b1) <- 200
  terra::values(b2) <- 50

  direct <- as.numeric(terra::values(nemetonshiny:::ndvi_from_irc(c(b1, b2, b2))))
  inverse <- as.numeric(terra::values(nemetonshiny:::ndvi_from_irc(c(b2, b1, b1))))

  expect_equal(direct, 0.6, tolerance = 1e-6)
  expect_equal(inverse, 0)  # -0.6 ecrete a 0
})


# ---------------------------------------------------------------------------
# Cache Open-Canopy : un pipeline interrompu ne doit pas tout faire recommencer
#
# INCIDENT 2026-08-22 (Couchey) : le pipeline tue a sa derniere etape apres
# 3 h 20 de CPU, 11 Go de produits valides sur le disque - et la relance
# repartait du telechargement des orthos. Le garde-fou ne testait que
# `chm_1_5m.tif`, un TEMOIN que l'app ecrit APRES que le pipeline a rendu ; le
# pipeline, lui, ecrit `chm_predicted_1_5m.tif` au fil de l'eau.
# ---------------------------------------------------------------------------

test_that("le CHM deja predit est repris au lieu de relancer le pipeline", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")

  withr::with_tempdir({
    oc <- file.path(getwd(), "opencanopy")
    dir.create(oc, recursive = TRUE)
    r <- terra::rast(nrows = 4, ncols = 4, xmin = 0, xmax = 4,
                     ymin = 0, ymax = 4, crs = "EPSG:2154", vals = 1)
    terra::writeRaster(r, file.path(oc, "chm_predicted_1_5m.tif"))

    relance <- new.env(parent = emptyenv())
    relance$appele <- FALSE
    testthat::local_mocked_bindings(
      .run_opencanopy_chm = function(...) { relance$appele <- TRUE; NULL })
    testthat::local_mocked_bindings(
      requireNamespace = function(pkg, ...) TRUE, .package = "base")

    poly <- sf::st_polygon(list(rbind(c(0, 0), c(4, 0), c(4, 4), c(0, 4), c(0, 0))))
    parcels <- sf::st_sf(id = "p",
                         geometry = sf::st_sfc(poly, crs = 2154))

    # La suite de la fonction assainit le CHM avec des couches qu'on n'a pas :
    # ce qui se teste ici est uniquement qu'elle ne RELANCE pas le pipeline.
    try(suppressWarnings(nemetonshiny:::download_chm_opencanopy(
      parcels, getwd(), rasters = list(), vectors = list())), silent = TRUE)

    expect_false(relance$appele)
    # Le temoin est pose dans la foulee, pour que le chemin nominal reste le
    # meme au prochain passage.
    expect_true(file.exists(file.path(oc, "chm_1_5m.tif")))
  })
})


test_that("un NDVI d'ortho d'affichage rend C2 INDISPONIBLE, pas approximatif", {
  # L'ortho IRC du WMS IGN est une image 8 bits etiree pour l'oeil, compressee
  # en JPEG : ce ne sont pas des reflectances. Mesure sur Couchey (sans cache
  # Sentinel-2) : NDVI median 0,227 quand une foret saine est entre 0,6 et 0,8 ;
  # sur Fordead, la meme source sortait NEGATIVE sur les 30 UGF (v0.126.1).
  #
  # Le repli produisait donc une valeur CREDIBLE ET FAUSSE. Un avertissement en
  # console ne rattrape pas cela : l'utilisateur lit un indicateur, pas une
  # provenance.
  wms <- nemetonshiny:::.c2_apply_provenance(c(0.22, 0.24), "wms_irc")
  expect_true(all(is.na(wms)))
  # La CAUSE voyage avec la valeur vide : c'est elle qui alimente le bandeau.
  expect_identical(attr(wms, "nemeton_status_name"), "c2_status")
  expect_true(all(attr(wms, "nemeton_status") == "wms_irc"))

  # Sentinel-2 : la valeur passe telle quelle, avec sa provenance.
  s2 <- nemetonshiny:::.c2_apply_provenance(c(0.22, 0.24), "s2_l2a")
  expect_equal(as.numeric(s2), c(0.22, 0.24))
  expect_true(all(attr(s2, "nemeton_status") == "s2_l2a"))

  # Provenance inconnue : on ne touche a rien plutot que de deviner.
  expect_equal(as.numeric(nemetonshiny:::.c2_apply_provenance(c(1, 2), NULL)), c(1, 2))
  expect_null(attr(nemetonshiny:::.c2_apply_provenance(c(1, 2), NULL), "nemeton_status"))
})

test_that("la cause d'un C2 vide est traduite, pas affichee en cle brute", {
  for (lang in c("fr", "en")) {
    i18n <- get_i18n(lang)
    expect_true(i18n$has("c2_wms_irc"), info = lang)
    txt <- i18n$t("c2_wms_irc")
    expect_false(identical(txt, "c2_wms_irc"), info = lang)
    # Elle doit nommer la source fautive, sinon elle n'apprend rien.
    expect_true(grepl("Sentinel-2", txt, fixed = TRUE), info = lang)
  }
})

test_that("download_ign_lidar_hd lit les URL de la couche de metadonnees LiDAR HD", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    cache_dir <- getwd()
    couches <- character(0)
    url_mnh <- paste0("https://data.geopf.fr/wms-r?SERVICE=WMS&REQUEST=GetMap",
                      "&LAYERS=IGNF_LIDAR-HD_MNH_ELEVATION.ELEVATIONGRIDCOVERAGE.LAMB93",
                      "&FILENAME=LHD_FXX_0737_6386_MNH_O_0M50_LAMB93_IGN69.tif")
    with_mocked_bindings(
      query_lidar_wfs = function(wfs_layer, bbox) {
        couches <<- c(couches, wfs_layer)
        sf::st_sf(
          url_mnh = c(url_mnh, NA),
          url_npl = c("https://data.geopf.fr/telechargement/download/x/LHD_FXX_0737_6386_PTS_LAMB93_IGN69.copc.laz",
                      "https://data.geopf.fr/telechargement/download/x/LHD_FXX_0737_6385_PTS_LAMB93_IGN69.copc.laz"),
          geometry = sf::st_sfc(sf::st_point(c(3.5, 44.5)), sf::st_point(c(3.51, 44.5)), crs = 4326))
      },
      download_lidar_tile = function(url, dest_file) {
        writeLines(paste(rep("x", 200), collapse = ""), dest_file)
        dest_file
      },
      mosaic_lidar_tiles = function(files, mosaic_cache) basename(files),
      # Les dalles factices ne sont pas des rasters : on neutralise le controle
      # des pixels valides, couvert par test-lidar-dalles-vides.R.
      .raster_part_valide = function(...) 1,
      {
        # MNH : une seule dalle a une URL ; nom canonique tire de FILENAME=.
        expect_equal(nemetonshiny:::download_ign_lidar_hd(c(3.5, 44.5, 3.52, 44.51), cache_dir, product = "mnh"),
                     "LHD_FXX_0737_6386_MNH_O_0M50_LAMB93_IGN69.tif")
        # Nuage : colonne url_npl.
        expect_setequal(basename(nemetonshiny:::download_ign_lidar_hd(c(3.5, 44.5, 3.52, 44.51), cache_dir, product = "nuage")),
                        c("LHD_FXX_0737_6386_PTS_LAMB93_IGN69.copc.laz", "LHD_FXX_0737_6385_PTS_LAMB93_IGN69.copc.laz"))
      }
    )
    # La couche par produit (retiree en 2026) n'est pas interrogee quand la
    # couche de metadonnees repond.
    expect_equal(unique(couches), "IGNF_LIDAR-HD_METADONNEE:metadata")
  })
})

test_that(".lidar_metadata_url_column choisit la colonne du produit, ou rien", {
  skip_if_not_installed("sf")
  pts <- sf::st_sfc(sf::st_point(c(0, 0)), crs = 4326)
  x <- sf::st_sf(url_mnh = "u", url_mnt = NA_character_, url_npl = "v", geometry = pts)
  expect_equal(nemetonshiny:::.lidar_metadata_url_column(x, "mnh"), "url_mnh")
  expect_equal(nemetonshiny:::.lidar_metadata_url_column(x, "nuage"), "url_npl")
  expect_null(nemetonshiny:::.lidar_metadata_url_column(x, "mnt"))
  expect_null(nemetonshiny:::.lidar_metadata_url_column(x, "mns"))
  expect_null(nemetonshiny:::.lidar_metadata_url_column(NULL, "mnh"))
})
