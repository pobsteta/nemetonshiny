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

test_that("reprise 1 : erreur des coupes lisible et gardee", {
  e <- .erreur_coupes("panne")
  expect_equal(.erreur_en_liste(e), e)
  expect_equal(.erreur_en_liste("vieille chaine")$message, "vieille chaine")
  expect_equal(.garder_erreurs_coupes(list("x", e), list()), list(e))
})

test_that("reprise 1 : T3 d'une autre source (ou inconnue) est perime", {
  res <- data.frame(indicateur_t3_coupes_rases = 0)
  col <- "indicateur_t3_coupes_rases"
  nsar <- list(coupes_source = "nemetonsar")
  expect_equal(.coupes_stale(res, col, nsar), col)
  expect_length(.coupes_stale(res, col, list()), 0L)
  res$.t3_source <- "nemetonsar"
  expect_length(.coupes_stale(res, col, nsar), 0L)
  expect_equal(.coupes_stale(res, col, list()), col)
})

test_that("reprise 1 : source du temoin inconnue = ICD ecarte", {
  withr::with_tempdir({
    dir.create("z/annuel", recursive = TRUE)
    file.create("z/annuel/2025.tif")
    writeLines("{\"annees\":2025}", "z/app_icd.json")
    Sys.setFileTime("z/annuel/2025.tif", Sys.time() - 60)
    expect_true(.evt_icd_sufosat("z/annuel/2025.tif", getwd(),
                                 list(sufosat = list(enabled = FALSE))))
  })
})

test_that("reprise 1 : la source de T3 est lue du coeur et dite a l'ecran", {
  v <- .capture_status_attr(1, data.frame(t3_status = "ok", t3_source = "nemetonsar"))
  expect_equal(attr(v, "nemeton_coupes_source"), "nemetonsar")
  b <- t3_source_banner(data.frame(.t3_source = "nemetonsar"),
                        "indicateur_t3_coupes_rases_norm", get_i18n("fr"))
  expect_match(as.character(b), "nemetonsar")
})

test_that("reprise 1 : T3 lit nemetonsar, transmet dates et fenetre, dit la periode", {
  testthat::local_mocked_bindings(
    .coupes_nemetonsar_dates = function(...) "d.tif",
    .coupes_lire_dates = identity)
  meta <- list(coupes_source = "nemetonsar", sufosat = list(window_years = 10))
  x <- .coupes_couche_t3(meta, "p", NULL, annee = 2026L)
  expect_match(x$avis$message, "2019")
  a <- .coupes_args_t3(list(), c("nemetonsar_dates", "window_years", "reference_year"),
                       x$couche)
  expect_equal(a, list(nemetonsar_dates = "d.tif", window_years = 10,
                       reference_year = 2026L))
  expect_null(.coupes_couche_t3(list(), "p", NULL))
  testthat::local_mocked_bindings(
    .coupes_nemetonsar_dates = function(...) stop("panne"))
  y <- .coupes_couche_t3(meta, "p", NULL, annee = 2026L)
  expect_null(y$couche)
  expect_equal(y$avis$source, "coupes")
})

test_that("reprise 1 : ICD nemetonsar en echec, le coeur n'est pas appele", {
  withr::with_tempdir({
    sf::st_write(sf::st_sf(geometry = sf::st_sfc(sf::st_point(c(0, 0)), crs = 2154)),
                 "bd.gpkg", quiet = TRUE)
    n <- 0L
    testthat::local_mocked_bindings(
      run_icd_decoloration = function(...) { n <<- n + 1L; list(status = "cancelled") },
      .package = "nemeton")
    testthat::local_mocked_bindings(
      .coupes_nemetonsar_dates = function(...) stop("panne nsar"))
    expect_error(
      .icd_enfant(NULL, 1L, getwd(), getwd(), nemeton::icd_poids_defaut(), "bd.gpkg",
                  coupes = list(source = "nemetonsar", project_path = getwd())),
      "panne nsar")
    expect_equal(n, 0L)
  })
})

test_that("reprise 1 : le reglage est enregistre et entre dans la cle des indicateurs", {
  vu <- NULL
  testthat::local_mocked_bindings(
    get_project_path = function(...) "p",
    update_project_metadata = function(id, x, ...) vu <<- x)
  set_project_coupes_source("p", "nemetonsar")
  expect_equal(vu, list(coupes_source = "nemetonsar"))
  withr::with_tempdir({
    dir.create("data")
    writeLines("x", "data/parcels.gpkg")
    a <- .cle_etape_indicateurs(getwd(), list(lst_urbain = 1))
    b <- .cle_etape_indicateurs(getwd(), list(lst_urbain = 1, coupes_source = "nemetonsar"))
    expect_false(is.null(a))
    expect_false(identical(a, b))
  })
})

test_that("reprise 1 : l'arret interrompt la boucle des sources", {
  n <- 0L
  testthat::local_mocked_bindings(
    download_raster_source = function(...) { n <<- n + 1L; NULL },
    download_vector_source = function(...) NULL,
    download_ign_lidar_hd = function(...) NULL)
  p <- sf::st_sf(geometry = sf::st_as_sfc(
    "POLYGON((5 47,5.01 47,5.01 47.01,5 47))", crs = 4326))
  vu <- withr::with_tempdir(tryCatch(
    download_layers_for_parcels(p, getwd(), annule = function() n >= 1L),
    nmt_annule = function(e) "arret"))
  expect_equal(vu, "arret")
  expect_equal(n, 1L)
})

test_that("reprise 1 : l'export Evenements nomme la source des coupes de l'ICD", {
  expect_match(.evt_ligne_coupes_icd("nemetonsar"), "nemetonsar")
  expect_match(.evt_ligne_coupes_icd("sufosat")[1], "CC BY-NC")
  expect_null(.evt_ligne_coupes_icd(NULL))
})
