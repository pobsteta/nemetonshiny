# Mission 187 (reprise) : run replie THEIA -> Sen2Cor, clic sur un pixel, dans la
# VUE (testServer). La carte dit Sen2Cor ; la serie est lue dans Sen2Cor, jamais
# refusee a tort, avec la meme mention de repli que sous la carte.

.projet_replie_187 <- function(methode, dossier, env = parent.frame()) {
  proj <- withr::local_tempdir(.local_envir = env)
  couches <- file.path(proj, "cache", "layers")
  # ANCIEN run THEIA de la meme zone (source declaree), plus vieux que le frais.
  d_old <- file.path(couches, paste0(methode, "_theia"), "zone_1")
  dir.create(d_old, recursive = TRUE)
  f_old <- file.path(d_old, "run_meta.json")
  jsonlite::write_json(list(source_s2 = "theia", calee_sur = "theia",
                            run_id = "20260101T000000"),
                       f_old, auto_unbox = TRUE)
  Sys.setFileTime(f_old, Sys.time() - 86400)
  # Run FRAIS replie sur Sen2Cor (choix du projet = THEIA).
  d <- file.path(couches, dossier, "zone_1")
  dir.create(d, recursive = TRUE)
  jsonlite::write_json(
    list(source_s2 = "sen2cor", calee_sur = "theia", repli_sen2cor = TRUE,
         causes_repli = list("THEIA indisponible"), run_id = "20261206T100000"),
    file.path(d, "run_meta.json"), auto_unbox = TRUE)
  proj
}

.prepare_187 <- function() {
  d <- as.Date("2023-01-01") + seq(0, 500, 20)
  yr <- as.integer(format(d, "%Y")); dy <- as.integer(format(d, "%j"))
  g <- data.frame(date = d, val = 0.4, year = yr, doy = dy)
  list(grid_swir = g, grid_re = g, obs_swir = g, obs_re = g,
       trough_swir = data.frame(year = 2023L, date = d[8], val = 0.35),
       peak_re = data.frame(year = 2023L, date = d[8], val = 0.65),
       state = data.frame(date = d[6:10], year = 2023L, val_sw = 0.4, val_re = 0.6),
       centroids = data.frame(year = 2023L, val_sw = 0.4, val_re = 0.6),
       gaps = data.frame(from = as.Date(character(0)), to = as.Date(character(0))))
}

.html_187 <- function(x) paste(as.character(x), collapse = " ")

test_that("RECONFORT : run replie, clic pixel -> serie Sen2Cor affichee avec le repli", {
  skip_if_not_installed("plotly"); skip_if_not_installed("DT")
  skip_if_not(exists("prepare_pixel_dieback_series",
                     where = asNamespace("nemeton"), inherits = FALSE))
  proj_dir <- .projet_replie_187("reconfort", "reconfort_sen2cor")
  serie <- data.frame(
    obs_date = as.Date(c("2023-05-01", "2023-06-01", "2023-07-01")),
    crswir_obs = c(0.2, 0.25, 0.31), crre_obs = c(0.55, 0.5, 0.42))
  attr(serie, "source_s2") <- "sen2cor"
  attr(serie, "source_s2_repli") <- TRUE
  demandee <- new.env(); demandee$src <- NULL; demandee$run <- NULL
  modale <- new.env(); modale$ui <- NULL; modale$notifs <- character()
  testthat::local_mocked_bindings(
    get_monitoring_db_connection = function(...) NULL,
    close_monitoring_db_connection = function(con) invisible(TRUE))
  testthat::local_mocked_bindings(
    read_reconfort_pixel_series = function(con, zone_id, xy, crs = 4326,
                                           run_id = NULL, cache_dir,
                                           source_s2 = NULL) {
      demandee$src <- source_s2
      demandee$run <- run_id
      serie
    },
    prepare_pixel_dieback_series = function(df, ...) .prepare_187(),
    .package = "nemeton")
  testthat::local_mocked_bindings(
    showModal = function(ui, ...) modale$ui <- ui,
    showNotification = function(ui, ...) {
      modale$notifs <- c(modale$notifs, as.character(ui)); invisible("id")
    },
    removeNotification = function(...) invisible(NULL),
    .package = "shiny")
  app_state <- shiny::reactiveValues(
    language = "fr",
    current_project = list(id = "p", path = proj_dir,
                           metadata = list(source_s2 = "theia")))
  shiny::testServer(
    nemetonshiny:::mod_monitoring_reconfort_map_server,
    args = list(id = "rc", app_state = app_state,
                zone_id_r = shiny::reactive("1"),
                result_r = shiny::reactive(list(run_id = "20261206T100000"))), {
      session$flushReact()
      session$setInputs(map_click = list(lat = 47.05, lng = 5.05))
      session$flushReact()
      # La serie est demandee a la source de la carte (Sen2Cor), pas a THEIA.
      expect_identical(demandee$src, "sen2cor")
      # La serie est celle du run FRAIS, pas de l'ancien run THEIA.
      expect_identical(demandee$run, "20261206T100000")
      expect_false(any(grepl("série pour la source", modale$notifs)))
      html <- .html_187(modale$ui)
      expect_match(html, "Sen2Cor", fixed = TRUE)
      expect_match(html, "THEIA indisponible", fixed = TRUE)
      expect_false(grepl("Source : THEIA", html, fixed = TRUE))
      # Meme ligne que sous la carte.
      carte <- .html_187(output$source_s2)
      expect_match(carte, "THEIA indisponible", fixed = TRUE)
    })
})

test_that("FORDEAD : run replie, clic pixel -> serie Sen2Cor affichee avec le repli", {
  skip_if_not_installed("plotly")
  proj_dir <- .projet_replie_187("fordead", "fordead_sen2cor")
  serie <- data.frame(
    obs_date = as.Date(c("2023-05-01", "2023-06-01", "2023-07-01")),
    crswir_obs = c(0.2, 0.25, 0.31), crswir_pred = c(0.21, 0.24, 0.3),
    seuil_haut = c(0.3, 0.33, 0.4), anomalie = c(FALSE, FALSE, TRUE))
  attr(serie, "source_s2") <- "sen2cor"
  attr(serie, "source_s2_repli") <- TRUE
  demandee <- new.env(); demandee$src <- NULL
  modale <- new.env(); modale$ui <- NULL; modale$notifs <- character()
  testthat::local_mocked_bindings(
    get_monitoring_db_connection = function(...) NULL,
    close_monitoring_db_connection = function(con) invisible(TRUE))
  testthat::local_mocked_bindings(
    read_fordead_pixel_series = function(con, zone_id, xy, crs = 4326,
                                         run_id = NULL, cache_dir,
                                         source_s2 = NULL) {
      demandee$src <- source_s2
      serie
    },
    .package = "nemeton")
  testthat::local_mocked_bindings(
    showModal = function(ui, ...) modale$ui <- ui,
    showNotification = function(ui, ...) {
      modale$notifs <- c(modale$notifs, as.character(ui)); invisible("id")
    },
    removeNotification = function(...) invisible(NULL),
    .package = "shiny")
  app_state <- shiny::reactiveValues(
    language = "fr",
    current_project = list(id = "p", path = proj_dir,
                           metadata = list(source_s2 = "theia")))
  shiny::testServer(
    nemetonshiny:::mod_monitoring_fordead_map_server,
    args = list(app_state = app_state, zone_id_r = shiny::reactive("1")), {
      session$flushReact()
      session$setInputs(map_click = list(lat = 47.05, lng = 5.05))
      session$flushReact()
      expect_identical(demandee$src, "sen2cor")
      expect_false(any(grepl("série pour la source", modale$notifs)))
      html <- .html_187(modale$ui)
      expect_match(html, "Sen2Cor", fixed = TRUE)
      expect_match(html, "THEIA indisponible", fixed = TRUE)
      expect_false(grepl("Source : THEIA", html, fixed = TRUE))
      # La ligne sous la carte dit la meme chose (m1).
      carte <- .html_187(output$source_s2)
      expect_match(carte, "Sen2Cor", fixed = TRUE)
      expect_match(carte, "THEIA indisponible", fixed = TRUE)
      expect_false(grepl("Source : THEIA", carte, fixed = TRUE))
    })
})

test_that("RECONFORT : serie d'une autre source que la carte -> message, pas de modale", {
  skip_if_not_installed("plotly")
  proj_dir <- .projet_replie_187("reconfort", "reconfort_sen2cor")
  serie <- data.frame(obs_date = as.Date("2023-05-01"), crswir_obs = 0.2,
                      crre_obs = 0.5)
  attr(serie, "source_s2") <- "theia"   # le coeur a servi l'autre source
  attr(serie, "source_s2_repli") <- TRUE
  modale <- new.env(); modale$ui <- NULL; modale$notifs <- character()
  testthat::local_mocked_bindings(
    get_monitoring_db_connection = function(...) NULL,
    close_monitoring_db_connection = function(con) invisible(TRUE))
  testthat::local_mocked_bindings(
    read_reconfort_pixel_series = function(...) serie, .package = "nemeton")
  testthat::local_mocked_bindings(
    showModal = function(ui, ...) modale$ui <- ui,
    showNotification = function(ui, ...) {
      modale$notifs <- c(modale$notifs, as.character(ui)); invisible("id")
    },
    removeNotification = function(...) invisible(NULL),
    .package = "shiny")
  app_state <- shiny::reactiveValues(
    language = "fr",
    current_project = list(id = "p", path = proj_dir,
                           metadata = list(source_s2 = "theia")))
  shiny::testServer(
    nemetonshiny:::mod_monitoring_reconfort_map_server,
    args = list(id = "rc", app_state = app_state,
                zone_id_r = shiny::reactive("1")), {
      session$flushReact()
      session$setInputs(map_click = list(lat = 47.05, lng = 5.05))
      session$flushReact()
      expect_null(modale$ui)
      expect_true(any(grepl("Sen2Cor", modale$notifs, fixed = TRUE)))
    })
})
