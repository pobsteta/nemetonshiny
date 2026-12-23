# Mission 116 : Plan de validation ICD (couche `niveau`). Coeur et base moques :
# aucun vrai raster ni vraie base. Aucun expect_* dans un mock (les lecteurs sont
# enveloppes dans tryCatch) : on capture dans un environnement.

`%||%` <- function(a, b) if (is.null(a)) b else a

.icd_plan <- function() {
  sf::st_sf(
    plot_id = c("V01", "V02", "T01"),
    type = c("Validation", "Validation", "Temoin"),
    alert_class = c(3L, 4L, 0L), source = "ICD", zone_id = 7L,
    geometry = sf::st_sfc(lapply(1:3, function(i) sf::st_point(c(i * 10, i * 10))),
                          crs = 2154))
}

# 2x2, EPSG:2154 : niveaux 0 a 4.
.icd_niveau <- function() {
  terra::rast(nrows = 2, ncols = 2, crs = "EPSG:2154",
              xmin = 950000, xmax = 950020, ymin = 6620000, ymax = 6620020,
              vals = c(0, 3, 4, 2))
}

test_that("l'onglet Plan de validation ICD existe, visible en mode ICD seulement", {
  skip_sans_sources(chemin_source("R", "mod_monitoring.R"))
  src <- readLines(chemin_source("R", "mod_monitoring.R"), warn = FALSE)
  expect_true(any(grepl('value = "validation_sampling_icd"', src, fixed = TRUE)))
  expect_true(any(grepl('source = "ICD"', src, fixed = TRUE)))
  expect_true(any(grepl('icd_tabs       <- c("pixel_map_icd", "validation_sampling_icd")',
                        src, fixed = TRUE)))
  expect_identical(get_i18n("fr")$t("validation_sampling_title_icd"),
                   "Plan de validation ICD")
  expect_identical(get_i18n("en")$t("validation_sampling_title_icd"),
                   "ICD validation plan")
})

test_that("l'UI ICD : classes 3 et 4 en validation, 0 en temoin, sans choix de ponderation", {
  html <- as.character(mod_validation_sampling_ui("v", source = "ICD"))
  expect_match(html, 'value="3" checked', fixed = TRUE)
  expect_match(html, 'value="4" checked', fixed = TRUE)
  expect_match(html, "3 \u00b7 alerte forte", fixed = TRUE)
  expect_false(grepl('id="v-weighting"', html, fixed = TRUE))
  expect_match(html, 'id="v-icd_annee"', fixed = TRUE)
})

test_that("le service ICD tire sur la couche niveau avec source ICD et les classes par defaut", {
  skip_if_not_installed("sf"); skip_if_not_installed("terra")
  seen <- new.env()
  testthat::local_mocked_bindings(
    get_monitoring_zone_aoi = function(con, zone_id) {
      sf::st_sf(zone_id = zone_id, geometry = sf::st_sfc(
        sf::st_polygon(list(rbind(c(950000, 6620000), c(950020, 6620000),
                                  c(950020, 6620020), c(950000, 6620020),
                                  c(950000, 6620000)))), crs = 2154))
    }
  )
  testthat::local_mocked_bindings(
    read_icd_raster = function(zone_id, annee, result_dir, layer = "niveau", ...) {
      seen$lu <- list(zone_id = zone_id, annee = annee, layer = layer,
                      result_dir = result_dir)
      .icd_niveau()
    },
    create_validation_sampling_plan = function(zone, alert_raster, ...) {
      seen$tirage <- list(...)
      .icd_plan()
    },
    .package = "nemeton"
  )
  proj <- list(id = "p", path = withr::local_tempdir(),
               metadata = list(monitoring_zone_id = 6L), indicators_sf = NULL)
  plan <- generate_validation_plan(
    "con", proj, source = "ICD", zone_id = 6L, run_zone_id = 5L,
    annee = 2025L, result_dir = "/res/icd", weighting = "continuous")
  expect_identical(seen$tirage$source, "ICD")
  expect_identical(seen$tirage$classes, c(3L, 4L))
  expect_identical(seen$tirage$control_classes, 0L)
  expect_identical(seen$tirage$weighting, "uniform")   # jamais continu pour l'ICD
  expect_identical(seen$lu$layer, "niveau")
  expect_identical(seen$lu$annee, 2025L)
  expect_identical(seen$lu$zone_id, 5L)                # lu sur la zone du calcul
  expect_identical(seen$lu$result_dir, "/res/icd")
  expect_identical(plan$zone_id[1], 6L)
  expect_identical(plan$source_run_id[1], "icd_2025")
})

test_that("sans ICD calcule, le service leve validation_no_icd (sous-classe de validation_no_mask)", {
  skip_if_not_installed("sf"); skip_if_not_installed("terra")
  testthat::local_mocked_bindings(
    get_monitoring_zone_aoi = function(con, zone_id) {
      sf::st_sf(zone_id = zone_id, geometry = sf::st_sfc(
        sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0)))),
        crs = 2154))
    }
  )
  testthat::local_mocked_bindings(
    read_icd_raster = function(...) NULL, .package = "nemeton")
  proj <- list(id = "p", path = withr::local_tempdir(),
               metadata = list(monitoring_zone_id = 6L), indicators_sf = NULL)
  err <- tryCatch(
    generate_validation_plan("con", proj, source = "ICD", zone_id = 6L,
                             annee = 2025L, result_dir = "/res/icd"),
    error = function(e) e)
  expect_s3_class(err, "validation_no_icd")
  expect_s3_class(err, "validation_no_mask")
})

.icd_state <- function() {
  shiny::reactiveValues(
    language = "fr", active_main_tab = "monitoring",
    current_project = list(id = "p", path = withr::local_tempdir(.local_envir = parent.frame()),
                           metadata = list(monitoring_zone_id = 7L)))
}

test_that("l'onglet ICD transmet source, annee et dossier, et l'export est fait", {
  skip_if_not_installed("shiny"); skip_if_not_installed("sf")
  seen <- new.env()
  testthat::local_mocked_bindings(
    get_monitoring_db_connection   = function(...) structure(list(), class = "fakecon"),
    close_monitoring_db_connection = function(con) invisible(TRUE),
    generate_validation_plan = function(con, project, source, classes, control_classes,
                                        weighting, annee, result_dir, ...) {
      seen$appel <- list(source = source, classes = classes,
                         control_classes = control_classes, weighting = weighting,
                         annee = annee, result_dir = result_dir)
      .icd_plan()
    },
    qgis_zip_livraison = function(qgz, file) { seen$zip <- qgz; file.create(file) }
  )
  testthat::local_mocked_bindings(
    create_qgis_project = function(placettes, output_dir, project_name, ...) {
      seen$qgis <- nrow(placettes)
      f <- file.path(output_dir, paste0(project_name, ".qgz")); file.create(f); f
    },
    .package = "nemeton"
  )
  shiny::testServer(
    mod_validation_sampling_server,
    args = list(id = "icd", app_state = .icd_state(),
                zone_id_r = shiny::reactive("7"), mode_r = shiny::reactive("icd"),
                thresholds_r = shiny::reactive(list(index = "NDVI")),
                date_range_r = shiny::reactive(NULL), source_fixed = "ICD",
                icd_annee_r = shiny::reactive("2025"),
                icd_result_dir_r = shiny::reactive("/res/icd")),
    {
      session$setInputs(classes = c("3", "4"), control_classes = "0",
                        n_validation = 2L, n_control = 1L, buffer_m = 0, seed = 42L)
      session$flushReact()
      expect_null(session$returned$plan())
      session$setInputs(generate = 1L)
      session$flushReact()
      expect_identical(seen$appel$source, "ICD")
      expect_identical(seen$appel$classes, c(3L, 4L))
      expect_identical(seen$appel$control_classes, 0L)
      expect_identical(seen$appel$weighting, "uniform")
      expect_identical(seen$appel$annee, "2025")
      expect_identical(seen$appel$result_dir, "/res/icd")
      expect_equal(nrow(session$returned$plan()), 3L)
      # Export : le coeur construit le projet QGIS, puis la livraison est zippee.
      invisible(output$export_qgis)
      expect_identical(seen$qgis, 3L)
      expect_false(is.null(seen$zip))
    }
  )
})

test_that("sans ICD, le panneau affiche le message qui invite a lancer l'ICD", {
  skip_if_not_installed("shiny"); skip_if_not_installed("sf")
  testthat::local_mocked_bindings(
    get_monitoring_db_connection   = function(...) structure(list(), class = "fakecon"),
    close_monitoring_db_connection = function(con) invisible(TRUE),
    generate_validation_plan = function(...) {
      rlang::abort("No ICD", class = c("validation_no_icd", "validation_no_mask"))
    }
  )
  shiny::testServer(
    mod_validation_sampling_server,
    args = list(id = "icd", app_state = .icd_state(),
                zone_id_r = shiny::reactive("7"), mode_r = shiny::reactive("icd"),
                thresholds_r = shiny::reactive(list(index = "NDVI")),
                date_range_r = shiny::reactive(NULL), source_fixed = "ICD",
                icd_annee_r = shiny::reactive(NULL),
                icd_result_dir_r = shiny::reactive(NULL)),
    {
      session$setInputs(classes = c("3", "4"), control_classes = "0",
                        n_validation = 2L, n_control = 1L, buffer_m = 0, seed = 42L)
      session$setInputs(generate = 1L)
      session$flushReact()
      expect_null(session$returned$plan())
      html <- as.character(output$panel$html)
      expect_match(html, get_i18n("fr")$t("validation_no_icd_title"), fixed = TRUE)
      expect_match(html, get_i18n("fr")$t("validation_no_icd_body"), fixed = TRUE)
    }
  )
})

test_that("legende de la surcouche ICD : niveaux 1 a 4 avec leurs libelles", {
  skip_if_not_installed("terra"); skip_if_not_installed("leaflet")
  ov <- .validation_overlay_style(.icd_niveau(), "ICD", get_i18n("en"))
  expect_identical(ov$legend$labels,
                   vapply(1:4, function(k) get_i18n("en")$t(paste0("icd_niv_", k)),
                          character(1)))
  expect_identical(ov$legend$title, get_i18n("en")$t("icd_legende_titre"))
})

test_that("i18n : cles ICD en FR et EN, 30 caracteres au plus pour les nouvelles", {
  cles <- c("validation_sampling_title_icd", "validation_icd_annee_fmt",
            "validation_no_icd_title", "validation_no_icd_body")
  for (k in cles) {
    expect_true(nzchar(TRANSLATIONS[[k]]$fr))
    expect_true(nzchar(TRANSLATIONS[[k]]$en))
    expect_lte(nchar(k), 30L)
  }
})
