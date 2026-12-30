test_that("SUFOSAT reste la source des coupes par defaut", {
  expect_equal(project_coupes_source(NULL), "sufosat")
  expect_equal(project_coupes_source(list(coupes_source = "autre")), "sufosat")
  expect_equal(project_coupes_source(list(coupes_source = "nemetonsar")), "nemetonsar")
})

test_that("le temoin garde la source des coupes et l'oublie avant un nouveau calcul", {
  withr::with_tempdir({
    rd <- file.path(getwd(), "icd")
    .icd_ecrire_temoin(rd, 1L, nemeton::icd_poids_defaut(), 2024:2025, 2025,
                       coupes_retirees = TRUE, source_coupes = "nemetonsar")
    expect_equal(icd_source_coupes(rd, 1L), "nemetonsar")
    .icd_oublier_coupes(rd, 1L)
    expect_true(is.na(icd_source_coupes(rd, 1L)))
    expect_true(is.na(icd_coupes_retirees(rd, 1L)))
  })
})

test_that("Evenements : un ICD aux coupes nemetonsar n'est pas ecarte", {
  withr::with_tempdir({
    zone <- file.path(getwd(), "zone")
    dir.create(file.path(zone, "annuel"), recursive = TRUE)
    icd <- file.path(zone, "annuel", "2025.tif")
    file.create(icd)
    temoin <- function(src) jsonlite::write_json(
      list(coupes_retirees = TRUE, source_coupes = src),
      file.path(zone, "app_icd.json"), auto_unbox = TRUE)
    temoin("nemetonsar")
    Sys.setFileTime(icd, Sys.time() - 60)
    expect_false(.evt_icd_sufosat(icd, getwd(), list()))
    temoin("sufosat")
    expect_true(.evt_icd_sufosat(icd, getwd(), list()))
  })
})

test_that("un echec nemetonsar est dit, sans repli sur SUFOSAT", {
  testthat::local_mocked_bindings(
    .evt_paquets_manquants = function(...) NULL,
    .evt_radar = function(...) stop("panne ?sig=secret"))
  err <- tryCatch(.coupes_nemetonsar_dates(tempdir(), NULL),
                  error = conditionMessage)
  expect_match(err, "nemetonsar en")
  expect_false(grepl("secret", err))
})

test_that("Evenements a deux sous-onglets, la carte en premier", {
  ui <- as.character(mod_monitoring_events_ui("e", "fr"))
  expect_match(ui, 'data-value="carte"')
  expect_match(ui, 'data-value="tableau"')
  expect_lt(regexpr('data-value="carte"', ui), regexpr('data-value="tableau"', ui))
  expect_match(ui, "e-notes")
})

test_that("RECONFORT : zone pas choisie, base injoignable, emprise absente", {
  proj <- list(path = tempdir())
  expect_null(.reconfort_avis_emprise(.reconfort_aoi(NULL, proj)$cas))
  expect_null(.reconfort_avis_emprise(.reconfort_aoi("", proj)$cas))
  testthat::local_mocked_bindings(
    get_monitoring_db_connection = function(...) NULL)
  expect_equal(.reconfort_aoi("1", proj)$cas, "base")
  testthat::local_mocked_bindings(
    get_monitoring_db_connection = function(...) 1,
    close_monitoring_db_connection = function(...) NULL,
    get_monitoring_zone_aoi = function(...) NULL)
  expect_equal(.reconfort_avis_emprise(.reconfort_aoi("1", proj)$cas),
               "reconfort_emprise_manquante")
})

test_that("un arret demande ailleurs clot aussi la chaine", {
  withr::local_options(nemeton.app_options = list(language = "fr"))
  proj <- withr::local_tempdir()
  app_state <- shiny::reactiveValues(
    language = "fr", current_project = list(id = "p", path = proj),
    project_id = "p")
  suppressWarnings(shiny::testServer(
    mod_pipeline_server, args = list(app_state = app_state), {
      session$setInputs(scope = "indicateurs", profil = "generalist")
      session$setInputs(start = 1)
      expect_true(app_state$pipeline_running)
      app_state$cancel_computation <- Sys.time()
      session$flushReact()
      expect_false(app_state$pipeline_running)
      expect_null(app_state$pipeline_request)
      expect_true(pipeline_is_done(rv$state))
    }))
})

test_that("l'arret est lu entre deux telechargements, sans etre une erreur", {
  expect_null(.arret_telechargement(NULL))
  expect_null(.arret_telechargement(function() FALSE))
  vu <- tryCatch(
    tryCatch(.arret_telechargement(function() TRUE), error = function(e) "avale"),
    nmt_annule = function(e) "arret")
  expect_equal(vu, "arret")
})

test_that("ICD : une seule source a la fois, seconde version pour Evenements", {
  withr::with_tempdir({
    bd <- file.path(getwd(), "bd.gpkg")
    sf::st_write(sf::st_sf(geometry = sf::st_sfc(sf::st_point(c(0, 0)), crs = 2154)),
                 bd, quiet = TRUE)
    r <- terra::rast(nrows = 2, ncols = 2, vals = 2025001)
    for (f in c("d.tif", "p.tif", "n.tif")) terra::writeRaster(r, f)
    appels <- list()
    testthat::local_mocked_bindings(
      run_icd_decoloration = function(...) {
        appels[[length(appels) + 1L]] <<- list(...)
        list(status = "cancelled")
      }, .package = "nemeton")
    testthat::local_mocked_bindings(
      .coupes_nemetonsar_dates = function(...) "n.tif")
    lancer <- function(source) {
      appels <<- list()
      .icd_enfant(NULL, 1L, getwd(), getwd(), nemeton::icd_poids_defaut(), bd,
                  sufosat_dates_path = "d.tif", sufosat_proba_path = "p.tif",
                  coupes = list(source = source, project_path = getwd()))
    }
    lancer("nemetonsar")
    expect_length(appels, 1L)
    expect_null(appels[[1]]$sufosat_dates)
    expect_false(is.null(appels[[1]]$nemetonsar_dates))
    lancer("sufosat")
    expect_false(is.null(appels[[1]]$sufosat_dates))
    expect_null(appels[[1]]$nemetonsar_dates)
  })
})

test_that("ICD SUFOSAT reussi : la version Evenements ne telecharge rien", {
  withr::with_tempdir({
    bd <- file.path(getwd(), "bd.gpkg")
    sf::st_write(sf::st_sf(geometry = sf::st_sfc(sf::st_point(c(0, 0)), crs = 2154)),
                 bd, quiet = TRUE)
    r <- terra::rast(nrows = 2, ncols = 2, vals = 2025001)
    for (f in c("d.tif", "p.tif", "n.tif")) terra::writeRaster(r, f)
    appels <- list()
    testthat::local_mocked_bindings(
      run_icd_decoloration = function(...) {
        appels[[length(appels) + 1L]] <<- list(...)
        # Comme le coeur en source Theia : dossier suffixe.
        an <- file.path(paste0(list(...)$result_dir, "_theia"), "annuel")
        dir.create(an, recursive = TRUE, showWarnings = FALSE)
        file.create(file.path(an, "2025.tif"))
        list(status = "success", poids = nemeton::icd_poids_defaut(),
             annees = 2025L, coupes_retirees = TRUE, source_coupes = "sufosat")
      }, .package = "nemeton")
    testthat::local_mocked_bindings(
      .coupes_nemetonsar_dates = function(...) "n.tif")
    .icd_enfant(NULL, 1L, getwd(), file.path(getwd(), "res"),
                nemeton::icd_poids_defaut(), bd,
                sufosat_dates_path = "d.tif", sufosat_proba_path = "p.tif",
                coupes = list(source = "sufosat", project_path = getwd()))
    expect_length(appels, 2L)
    expect_false(appels[[2]]$ingest)
    expect_false(appels[[2]]$write_alerts)
    expect_null(appels[[2]]$sufosat_dates)
    expect_false(is.null(appels[[2]]$nemetonsar_dates))
    expect_false(is.null(.evt_icd_raster(.icd_evenements_dir(getwd()))))
  })
})
