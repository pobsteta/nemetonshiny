# Tests for the FAST alerts module helpers — v0.45.0.

test_that("fast alerts UI exposes NDMI first with NDVI as default", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("bsicons")

  ui <- nemetonshiny:::mod_monitoring_fast_alerts_ui("fa")
  html <- as.character(ui)
  expect_true(grepl("fa-index", html))
  expect_true(grepl("NDMI", html))
  # NDMI listed first; NDVI is the checked default.
  expect_lt(regexpr('value="NDMI"', html), regexpr('value="NDVI"', html))
  expect_match(html, 'value="NDVI"[^>]*checked', perl = TRUE)
  # v0.70.5 — Le placeholder `fa-ndmi_note` a été retiré avec le
  # helper `.fast_ndmi_note()` (avertissement B11 obsolète depuis
  # plancher cœur nemeton >= 0.65.1).
  expect_false(grepl("fa-ndmi_note", html))
})

# v0.70.5 — Test `.fast_ndmi_note` retiré : le helper a été
# supprimé avec ses 2 clés i18n (`monitoring_fast_ndmi_hint` +
# `monitoring_fast_ndmi_b11_note`). L'avertissement B11 était
# obsolète depuis le plancher cœur `nemeton (>= 0.65.1)` qui
# garantit la mise en cache best-effort de B11 (spec 019 D3).

test_that("fast alerts UI exposes the three modes and trend params", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("bsicons")

  ui <- nemetonshiny:::mod_monitoring_fast_alerts_ui("fa")
  html <- as.character(ui)
  # Three radio mode values, including the new trend mode.
  expect_true(grepl('value="count"', html))
  expect_true(grepl('value="rolling"', html))
  expect_true(grepl('value="trend"', html))
  # Trend-only params live in a conditionalPanel (rendered in the DOM).
  expect_true(grepl("fa-trend_months", html))
  expect_true(grepl("fa-trend_min_years", html))
  expect_true(grepl("fa-trend_alpha", html))
})

test_that(".fast_index_choices is mode-dependent (trend -> NDMI/NDRE)", {
  # count / rolling : indices de choc court terme (NDRE réservé à trend).
  cr <- nemetonshiny:::.fast_index_choices("count")
  expect_setequal(unname(cr), c("NDMI", "NDVI", "NBR"))
  expect_false("NDRE" %in% cr)
  rr <- nemetonshiny:::.fast_index_choices("rolling")
  expect_setequal(unname(rr), c("NDMI", "NDVI", "NBR"))
  expect_false("NDRE" %in% rr)
  tr <- nemetonshiny:::.fast_index_choices("trend")
  expect_setequal(unname(tr), c("NDMI", "NDRE"))
  # Defaults : NDVI for short-term modes, NDMI for trend.
  expect_equal(nemetonshiny:::.fast_index_default("count"), "NDVI")
  expect_equal(nemetonshiny:::.fast_index_default("rolling"), "NDVI")
  expect_equal(nemetonshiny:::.fast_index_default("trend"), "NDMI")
})

test_that(".fordead_class_labels returns the i18n labels in fr and en", {
  for (lang in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lang)
    out <- nemetonshiny:::.fordead_class_labels(i18n)
    expect_identical(names(out), c("1", "2", "3", "4"))
    for (k in 1:4) {
      expect_identical(out[[as.character(k)]],
                       i18n$t(sprintf("validation_class_fordead_%d", k)))
    }
  }
  expect_identical(nemetonshiny:::.fordead_class_labels(
    nemetonshiny:::get_i18n("fr"))[["4"]], "4 \u2014 sol nu")
  expect_identical(nemetonshiny:::.fordead_class_labels(
    nemetonshiny:::get_i18n("en"))[["4"]], "4 \u2014 bare soil")
})

test_that(".ugf_for_overlay reprojects to WGS84", {
  poly <- sf::st_polygon(list(rbind(
    c(800000, 6500000), c(800100, 6500000),
    c(800100, 6500100), c(800000, 6500100),
    c(800000, 6500000)
  )))
  ug <- sf::st_sf(ug_id = 1L,
                  geometry = sf::st_sfc(poly, crs = 2154))
  project <- list(indicators_sf = ug)
  out <- nemetonshiny:::.ugf_for_overlay(project)
  expect_s3_class(out, "sf")
  expect_equal(sf::st_crs(out)$epsg, 4326L)
})

test_that(".ugf_for_overlay returns NULL when indicators_sf is missing", {
  expect_null(nemetonshiny:::.ugf_for_overlay(NULL))
  expect_null(nemetonshiny:::.ugf_for_overlay(list()))
  expect_null(nemetonshiny:::.ugf_for_overlay(list(indicators_sf = NULL)))
})

test_that(".compute_fast_mask forwards index/threshold/mode to the core fn", {
  captured <- NULL
  testthat::local_mocked_bindings(
    compute_fast_alert_mask = function(con, zone_id, index, threshold,
                                       date_from, date_to, mode, window_days,
                                       months, min_years, alpha, cache_dir,
                                       mask_cache_dir, cache_result,
                                       result_cache_dir, parallel, source_s2) {
      captured <<- list(
        zone_id = zone_id, index = index, threshold = threshold,
        mode = mode, months = months, min_years = min_years, alpha = alpha,
        cache_result = cache_result, parallel = parallel,
        source_s2 = source_s2, option = getOption("nemeton.dossiers_par_source"),
        dirs = c(cache_dir, mask_cache_dir, result_cache_dir)
      )
      "/tmp/mask_NDRE.tif"
    },
    .package = "nemeton"
  )

  out <- nemetonshiny:::.compute_fast_mask(
    con = NULL, zone = "42", index = "NDRE", threshold = 0.2,
    dr = c("2020-06-01", "2024-09-30"), mode = "trend",
    window_days = 30L, months = 6:9, min_years = 4L, alpha = 0.05,
    cache_dir = "/cd", mask_cache = "/mc", result_cache = "/rc",
    source_s2 = "theia"
  )

  expect_equal(out, "/tmp/mask_NDRE.tif")
  # Mission 109 : la source est passee, l'option du coeur est allumee pendant l'appel.
  expect_identical(captured$source_s2, "theia")
  expect_true(captured$option)
  expect_identical(captured$dirs, c("/cd", "/mc", "/rc"))
  expect_equal(captured$zone_id, 42L)        # coerced to integer
  expect_equal(captured$index, "NDRE")
  expect_equal(captured$threshold, 0.2)
  expect_equal(captured$mode, "trend")
  expect_true(captured$cache_result)         # always disk-caches
  expect_true(captured$parallel)
})

# ---------------------------------------------------------------------------
# Clic carte (mode trend) → extract_pixel_trend() (graphe trend par pixel)
# ---------------------------------------------------------------------------

.fast_trend_test_project <- function() {
  proj <- list(path = withr::local_tempdir(.local_envir = parent.frame()))
  cd <- file.path(proj$path, "cache", "layers", "sentinel2_sen2cor")
  dir.create(cd, recursive = TRUE)
  sid <- "S2A_MSIL2A_20250610T103021_T31TGM"
  dir.create(file.path(cd, sid))
  file.create(file.path(cd, sid, "B05.tif"))
  proj
}

test_that("trend-mode map click invokes extract_pixel_trend with xy/index", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("plotly")

  captured <- new.env()
  fake_res <- list(
    index = "NDRE",
    composites = data.frame(year = 2019:2024,
                            value = c(0.55, 0.54, 0.50, 0.45, 0.40, 0.36)),
    n_years = 6L, theil_sen_slope = -0.03, theil_sen_intercept = 60,
    mann_kendall_p = 0.02, mann_kendall_tau = -0.7,
    significant_decline = TRUE, alert_value = 0.03, enough_years = TRUE
  )

  testthat::with_mocked_bindings(
    extract_pixel_trend = function(cache_dir, scenes_df, xy, crs = 4326,
                                   index = "NDRE", ...) {
      captured$xy    <- xy
      captured$index <- index
      captured$crs   <- crs
      fake_res
    },
    .package = "nemeton",
    {
      proj <- .fast_trend_test_project()
      shiny::testServer(
        nemetonshiny:::mod_monitoring_fast_alerts_server,
        args = list(
          app_state    = shiny::reactiveValues(language = "fr",
                                               current_project = proj),
          zone_id_r    = shiny::reactive(""),  # court-circuite raster_r (pas de DB)
          date_range_r = shiny::reactive(as.Date(c("2017-01-01", "2025-12-31"))),
          thresholds_r = shiny::reactive(list(ndvi = 0.6, nbr = 0.5, ndmi = 0.2))
        ),
        {
          session$setInputs(mode = "trend", index = "NDRE",
                            trend_months = c(6L, 9L), trend_min_years = 4L,
                            trend_alpha = 0.05,
                            map_click = list(lat = 46.65, lng = 6.11))
          session$flushReact()  # onFlushed exécute show_pixel_trend()
          expect_equal(captured$xy, c(6.11, 46.65))  # (lng, lat)
          expect_equal(captured$index, "NDRE")
          expect_equal(captured$crs, 4326)
        }
      )
    }
  )
})

test_that("non-trend map click does NOT invoke extract_pixel_trend", {
  skip_if_not_installed("shiny")

  called <- new.env(); called$n <- 0L
  testthat::with_mocked_bindings(
    extract_pixel_trend = function(...) { called$n <- called$n + 1L; NULL },
    .package = "nemeton",
    {
      proj <- .fast_trend_test_project()
      shiny::testServer(
        nemetonshiny:::mod_monitoring_fast_alerts_server,
        args = list(
          app_state    = shiny::reactiveValues(language = "fr",
                                               current_project = proj),
          zone_id_r    = shiny::reactive(""),
          date_range_r = shiny::reactive(as.Date(c("2017-01-01", "2025-12-31"))),
          thresholds_r = shiny::reactive(list(ndvi = 0.6, nbr = 0.5, ndmi = 0.2))
        ),
        {
          session$setInputs(mode = "count", index = "NDVI",
                            map_click = list(lat = 46.65, lng = 6.11))
          session$flushReact()
          expect_equal(called$n, 0L)  # ignoré hors mode trend
        }
      )
    }
  )
})


# ---- Retour sur l'onglet : pas de recalcul sans changement d'entree ----

.fast_raster_tab_harness <- function(mask_fn, code) {
  mask_tif <- withr::local_tempfile(fileext = ".tif", .local_envir = parent.frame())
  # Raster georeference (Lambert-93) : la carte le reprojette pour le peindre.
  r <- terra::rast(nrows = 2, ncols = 2, crs = "EPSG:2154",
                   xmin = 950000, xmax = 950020, ymin = 6620000, ymax = 6620020,
                   vals = c(0, 1, 2, 4))
  terra::writeRaster(r, mask_tif)
  testthat::local_mocked_bindings(
    get_monitoring_db_connection   = function(...) "CON",
    close_monitoring_db_connection = function(...) invisible(NULL),
    .compute_fast_mask = function(con, zone, index, ...) mask_fn(index, mask_tif),
    .env = parent.frame()
  )
}

test_that("returning to the Suivi tab does not recompute an unchanged FAST raster", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("terra")

  calls <- new.env(); calls$index <- character(0)
  .fast_raster_tab_harness(function(index, tif) {
    calls$index <- c(calls$index, index)
    tif
  })
  proj <- .fast_trend_test_project()
  app_state <- shiny::reactiveValues(language = "fr",
                                     active_main_tab = "monitoring",
                                     current_project = proj)
  shiny::testServer(
    nemetonshiny:::mod_monitoring_fast_alerts_server,
    args = list(
      app_state    = app_state,
      zone_id_r    = shiny::reactive("5"),
      date_range_r = shiny::reactive(as.Date(c("2017-01-01", "2025-12-31"))),
      thresholds_r = shiny::reactive(list(ndvi = 0.6, nbr = 0.5, ndmi = 0.2,
                                          window_days = 30L))
    ),
    {
      session$setInputs(mode = "count", index = "NDVI")
      session$elapse(500)  # seuils debounces (400 ms)
      session$flushReact()
      expect_equal(calls$index, "NDVI")
      expect_false(session$getReturned()$computing())

      # Aller-retour d'onglet, rien d'autre ne change.
      app_state$active_main_tab <- "home"
      session$flushReact()
      app_state$active_main_tab <- "monitoring"
      session$flushReact()
      expect_equal(calls$index, "NDVI")
      expect_false(session$getReturned()$computing())

      # Un vrai changement d'entree recalcule toujours.
      session$setInputs(index = "NBR")
      session$flushReact()
      expect_equal(calls$index, c("NDVI", "NBR"))
    }
  )
})

test_that("a failed FAST raster is retried on the next tab entry", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("terra")

  calls <- new.env(); calls$n <- 0L
  .fast_raster_tab_harness(function(index, tif) {
    calls$n <- calls$n + 1L
    NULL  # le coeur n'a rien produit
  })
  proj <- .fast_trend_test_project()
  app_state <- shiny::reactiveValues(language = "fr",
                                     active_main_tab = "monitoring",
                                     current_project = proj)
  shiny::testServer(
    nemetonshiny:::mod_monitoring_fast_alerts_server,
    args = list(
      app_state    = app_state,
      zone_id_r    = shiny::reactive("5"),
      date_range_r = shiny::reactive(as.Date(c("2017-01-01", "2025-12-31"))),
      thresholds_r = shiny::reactive(list(ndvi = 0.6, nbr = 0.5, ndmi = 0.2,
                                          window_days = 30L))
    ),
    {
      session$setInputs(mode = "count", index = "NDVI")
      session$elapse(500)
      session$flushReact()
      n0 <- calls$n
      expect_gte(n0, 1L)
      app_state$active_main_tab <- "home"
      session$flushReact()
      app_state$active_main_tab <- "monitoring"
      session$flushReact()
      expect_equal(calls$n, n0 + 1L)
    }
  )
})
