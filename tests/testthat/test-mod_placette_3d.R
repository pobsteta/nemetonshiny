test_that("l'onglet Placette en 3D a ses textes fr et en", {
  for (k in c("tab_terrain_3d", "p3d_intro", "p3d_preparer", "p3d_bandeau_role", "p3d_erreur")) {
    expect_true(nzchar(get_i18n("fr")$t(k)), info = k)
    expect_true(nzchar(get_i18n("en")$t(k)), info = k)
  }
})

test_that("mod_placette_3d_ui rend le formulaire", {
  html <- as.character(mod_placette_3d_ui("x"))
  expect_match(html, "x-gpkg")
  expect_match(html, "x-preparer")
  expect_match(html, "btn-primary")
})

test_that("sans projet ouvert, la preparation previent au lieu de planter", {
  d <- withr::local_tempdir()
  gpkg <- file.path(d, "iv.gpkg")
  sf::st_write(sf::st_sf(plot_id = "P1", rayon_m = 15,
                         geometry = sf::st_sfc(sf::st_point(c(1, 1)), crs = 2154)),
               gpkg, "placettes", quiet = TRUE)
  expect_equal(.p3d_placettes_ids(gpkg), "P1")
  app_state <- shiny::reactiveValues(current_project = NULL)
  shiny::testServer(mod_placette_3d_server, args = list(app_state = app_state), {
    session$setInputs(gpkg = gpkg, rapport = "")
    session$setInputs(placette = "P1")
    expect_no_error(session$setInputs(preparer = 1))
  })
})

test_that("dans l'application, la derive du rapport arrive dans scene.json et le bandeau", {
  skip_if_not_installed("lidR")
  d <- withr::local_tempdir()
  j <- .p3d_jeu_synthetique(d)
  writeLines('{"plot_id": "P1", "fermeture_boucle_m": 7.697}', file.path(d, "P1_rapport.json"))
  testthat::local_mocked_bindings(get_project_path = function(id, ...) j$projet)
  app_state <- shiny::reactiveValues(current_project = list(id = "p"))
  shiny::testServer(mod_placette_3d_server, args = list(app_state = app_state), {
    session$setInputs(gpkg = j$gpkg, placette = "P1", rapport = "")
    session$setInputs(preparer = 1)
    sj <- jsonlite::read_json(file.path(tempdir(), paste0("p3d_", session$token), "scene.json"))
    expect_equal(sj$ecart_serveur_m, 7.697)
    expect_match(sj$libelles$bandeau_position, "7,7 m")
    expect_match(sj$libelles$bandeau_position, "3,79")
    expect_match(url_vue(), "^placette3d/index.html\\?donnees=\\.\\./p3d_")
  })
})

test_that("la vue trouve seule le rapport copie dans le projet, sans chemin saisi", {
  skip_if_not_installed("lidR")
  d <- withr::local_tempdir()
  j <- .p3d_jeu_synthetique(d)
  dir.create(.p3d_dossier_rapports(j$projet), recursive = TRUE)
  writeLines('{"plot_id": "P1", "fermeture_boucle_m": 7.697}',
             file.path(.p3d_dossier_rapports(j$projet), "P1_rapport.json"))
  testthat::local_mocked_bindings(get_project_path = function(id, ...) j$projet)
  app_state <- shiny::reactiveValues(current_project = list(id = "p"))
  shiny::testServer(mod_placette_3d_server, args = list(app_state = app_state), {
    session$setInputs(gpkg = j$gpkg, placette = "P1", rapport = "")
    session$setInputs(preparer = 1)
    sj <- jsonlite::read_json(file.path(tempdir(), paste0("p3d_", session$token), "scene.json"))
    expect_equal(sj$ecart_serveur_m, 7.697)
  })
})

test_that("un chemin de rapport mal saisi est signale par une notification", {
  skip_if_not_installed("lidR")
  d <- withr::local_tempdir()
  j <- .p3d_jeu_synthetique(d)
  testthat::local_mocked_bindings(get_project_path = function(id, ...) j$projet)
  vus <- character(0)
  testthat::local_mocked_bindings(
    showNotification = function(ui, ...) { vus <<- c(vus, as.character(ui)); invisible(NULL) },
    .package = "shiny")
  app_state <- shiny::reactiveValues(current_project = list(id = "p"))
  shiny::testServer(mod_placette_3d_server, args = list(app_state = app_state), {
    session$setInputs(gpkg = j$gpkg, placette = "P1", rapport = "/inexistant/P1_rapport.json")
    session$setInputs(preparer = 1)
    sj <- jsonlite::read_json(file.path(tempdir(), paste0("p3d_", session$token), "scene.json"))
    expect_null(sj$ecart_serveur_m)            # rien d'invente
    expect_match(sj$libelles$bandeau_position, "non mesur")
  })
  expect_true(any(grepl("/inexistant/P1_rapport.json", vus, fixed = TRUE)))
  expect_true(any(grepl("introuvable", vus)))
})

test_that("le dossier temporaire p3d_<token> est supprime a la fin de la session", {
  skip_if_not_installed("lidR")
  d <- withr::local_tempdir()
  j <- .p3d_jeu_synthetique(d)
  testthat::local_mocked_bindings(get_project_path = function(id, ...) j$projet)
  app_state <- shiny::reactiveValues(current_project = list(id = "p"))
  shiny::testServer(mod_placette_3d_server, args = list(app_state = app_state), {
    session$setInputs(gpkg = j$gpkg, placette = "P1", rapport = "")
    session$setInputs(preparer = 1)
    sortie <- file.path(tempdir(), paste0("p3d_", session$token))
    expect_true(dir.exists(sortie))
    expect_true(paste0("p3d_", session$token) %in% names(shiny::resourcePaths()))
    session$close()
    expect_false(dir.exists(sortie))
    expect_false(paste0("p3d_", session$token) %in% names(shiny::resourcePaths()))
  })
})
