# ICD : normale de repli par les voisins (option `repli_voisins` du coeur, brief
# de la spec 071, complement du 2026-12-23). Eteinte par defaut ; rien ne change
# tant qu'elle l'est, ni sur un coeur qui ne la connait pas.

.coeur_avec_repli <- function(vu = NULL, env = parent.frame()) {
  testthat::local_mocked_bindings(
    run_icd_decoloration = function(..., repli_voisins = FALSE) {
      if (!is.null(vu)) vu$args <- c(list(...), if (!missing(repli_voisins))
        list(repli_voisins = repli_voisins))
      list(status = "success", annees = 2020:2021,
           poids = nemetonshiny:::icd_poids_resume(
             nemetonshiny:::project_icd_poids(NULL))$valide)
    }, .package = "nemeton", .env = env)
}

.coeur_sans_repli <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    run_icd_decoloration = function(con, zone_id) NULL, .package = "nemeton",
    .env = env)
}

.bd_repli <- function(env = parent.frame()) {
  gpkg <- file.path(withr::local_tempdir(.local_envir = env), "bd.gpkg")
  sf::st_write(sf::st_sf(code_tfv = "FF1G01-01",
                         geometry = sf::st_sfc(sf::st_point(c(0, 0)), crs = 2154)),
               gpkg, quiet = TRUE)
  gpkg
}

.origine_repli <- function() {
  r <- terra::rast(nrows = 10, ncols = 10, xmin = 850000, xmax = 850100,
                   ymin = 6680000, ymax = 6680100, crs = "EPSG:2154")
  v <- rep(1, 100); v[1:20] <- 2; v[100] <- 0
  terra::values(r) <- v
  r
}

test_that("l'option est eteinte par defaut, et sur un coeur qui l'ignore", {
  .coeur_avec_repli()
  expect_false(nemetonshiny:::project_icd_repli(NULL))
  expect_false(nemetonshiny:::project_icd_repli(list()))
  expect_true(nemetonshiny:::project_icd_repli(list(icd_repli_voisins = TRUE)))
  .coeur_sans_repli()
  expect_false(nemetonshiny:::project_icd_repli(list(icd_repli_voisins = TRUE)))
  expect_null(nemetonshiny:::icd_lire_origine(1L, 2024L, tempdir()))
})

test_that("le choix est enregistre sur le projet et relu", {
  .coeur_avec_repli()
  dir <- withr::local_tempdir()
  jsonlite::write_json(list(id = "p1"), file.path(dir, "metadata.json"), auto_unbox = TRUE)
  testthat::local_mocked_bindings(get_project_path = function(id) dir)
  lu <- function() nemetonshiny:::project_icd_repli(
    jsonlite::read_json(file.path(dir, "metadata.json")))
  nemetonshiny:::set_project_icd_repli("p1", TRUE);  expect_true(lu())
  nemetonshiny:::set_project_icd_repli("p1", FALSE); expect_false(lu())
})

test_that("`repli_voisins` n'atteint le coeur que s'il est demande", {
  vu <- new.env(); .coeur_avec_repli(vu)
  gpkg <- .bd_repli(); rd <- withr::local_tempdir()
  nemetonshiny:::.icd_enfant(NULL, 5, "c", rd, NULL, gpkg)
  expect_false("repli_voisins" %in% names(vu$args))
  rs <- paste0(rd, "_sen2cor")
  expect_false(nemetonshiny:::icd_repli_obsolete(rs, 5L, FALSE))
  expect_true(nemetonshiny:::icd_repli_obsolete(rs, 5L, TRUE))

  nemetonshiny:::.icd_enfant(NULL, 5, "c", rd, NULL, gpkg, repli_voisins = TRUE)
  expect_true(vu$args$repli_voisins)
  expect_false(nemetonshiny:::icd_repli_obsolete(rs, 5L, TRUE))
  expect_true(nemetonshiny:::icd_repli_obsolete(rs, 5L, FALSE))
  # Sans temoin : pas de verdict.
  expect_false(nemetonshiny:::icd_repli_obsolete(withr::local_tempdir(), 5L, TRUE))
})

test_that(".icd_executer passe l'option a l'enfant plafonne", {
  vu <- NULL
  testthat::local_mocked_bindings(
    .run_capped = function(...) { vu <<- list(...); list(status = "success") })
  f <- function(...) nemetonshiny:::.icd_executer("db", 5L, "c", "r", "P", "bd",
                                                  plafonne = TRUE, ...)
  f(); expect_false("repli_voisins" %in% names(vu$args))
  f(repli_voisins = TRUE); expect_true(vu$args$repli_voisins)
})

test_that("la cle de l'etape ne change que si l'option est allumee", {
  withr::with_tempdir({
    cache <- nemetonshiny:::.etape_cache_dir(getwd())
    aoi <- sf::st_sf(geometry = sf::st_sfc(sf::st_point(c(900000, 6500000)), crs = 2154))
    nemetonshiny:::.etape_ecrire_cle(cache, "sante_fast", "cle-fast")
    k <- function(...) nemetonshiny:::.cle_etape_sante_icd(
      cache, aoi, 1L, list(a = 1), NULL, NULL, as.Date("2026-12-01"), "cdse", ...)
    expect_type(k(), "character")
    expect_identical(k(), k(repli_voisins = FALSE))
    expect_false(identical(k(), k(repli_voisins = TRUE)))
  })
})

test_that("le contour ne prend que les pixels d'origine 2", {
  v <- nemetonshiny:::.icd_contour_voisins(.origine_repli())
  expect_identical(v$n, 20L)
  expect_equal(sf::st_crs(v$contour)$epsg, 4326L)
  expect_equal(sum(as.numeric(sf::st_area(sf::st_transform(v$contour, 2154)))), 2000,
               tolerance = 1e-3)
  expect_null(nemetonshiny:::.icd_contour_voisins(NULL))
  expect_null(nemetonshiny:::.icd_contour_voisins(.origine_repli() * 0 + 1))
})

test_that("l'en-tete du pixel ne parle des voisins que pour l'origine 2", {
  i18n <- get_i18n("fr")
  s <- function(o) {
    an <- data.frame(annee = 2025L, classe = 0, niveau = 0, date_alerte = as.Date(NA))
    if (!is.null(o)) an$origine <- o
    list(essence = "chene", poids = c(GRVI = 1), annuel = an)
  }
  dit <- function(o) i18n$t("icd_normale_voisins") %in%
    nemetonshiny:::icd_entete_pixel(s(o), 2025L, i18n)
  expect_true(dit(2)); expect_false(dit(1)); expect_false(dit(NA)); expect_false(dit(NULL))
})

test_that("la carte dit le nombre de pixels voisins et l'option changee depuis", {
  .coeur_avec_repli()
  proj <- withr::local_tempdir()
  rd <- file.path(proj, "cache", "layers", "icd_sen2cor"); dir.create(rd, recursive = TRUE)
  v <- nemetonshiny:::icd_poids_resume(nemetonshiny:::project_icd_poids(NULL))$valide
  nemetonshiny:::.icd_ecrire_temoin(rd, 9L, v, 2024:2025, 2025L, repli_voisins = TRUE)
  r <- .origine_repli() * 0
  for (k in c("n_pixels_zone", "n_pixels_icd")) attr(r, k) <- 100L
  attr(r, "n_pixels_sans_icd") <- 0L
  testthat::local_mocked_bindings(
    icd_lire_carte = function(...) r, icd_lire_origine = function(...) .origine_repli())
  i18n <- get_i18n("fr")
  st <- shiny::reactiveValues(language = "fr", current_project = list(
    path = proj, metadata = list(icd_repli_voisins = TRUE)))
  shiny::testServer(nemetonshiny:::mod_monitoring_icd_server,
    args = list(app_state = st, zone_id_r = shiny::reactive(9L)), {
      session$setInputs(annee = "2025"); session$flushReact(); session$flushReact()
      expect_match(paste(output$sans_icd$html, collapse = ""),
                   sprintf(i18n$t("icd_voisins_compte"), "20"), fixed = TRUE)
      expect_null(session$returned$bandeau())
      st$current_project$metadata$icd_repli_voisins <- FALSE
      session$flushReact()
      expect_match(as.character(session$returned$bandeau()),
                   substr(i18n$t("icd_repli_modifie"), 1, 20), fixed = TRUE)
    })
})

test_that("un mois incomplet avertit sans retirer le toast de progression", {
  notes <- list()
  testthat::local_mocked_bindings(
    showNotification = function(ui, id = NULL, type = NULL, ...) {
      notes[[length(notes) + 1L]] <<- list(txt = as.character(ui), id = id, type = type) },
    removeNotification = function(...) stop("ne doit rien retirer"), .package = "shiny")
  h <- function(actif) nemetonshiny:::.icd_handle_progress_event(
    list(current = "icd:composite_incomplet", annee = 2024, mois = 7,
         n_echecs = 4, n_scenes = 9),
    list(ns = shiny::NS("mon")), get_i18n("fr"), est_actif = function() actif)
  h(TRUE)
  expect_length(notes, 1L)
  expect_match(notes[[1]]$txt, "07/2024", fixed = TRUE)
  expect_match(notes[[1]]$txt, "4 sc", fixed = TRUE)
  expect_identical(notes[[1]]$id, "mon-icd_incomplet")
  h(FALSE); expect_length(notes, 1L)
})

test_that("la case enregistre l'option, part au calcul, et respecte la lecture seule", {
  .coeur_avec_repli()
  dir <- withr::local_tempdir(); appels <- list(); ecrits <- list(); lecture_seule <- FALSE
  tache <- list(invoke = function(...) { appels[[length(appels) + 1L]] <<- list(...) },
                result = function() NULL, status = function() "initial")
  con <- structure(list(), class = "fausse")
  testthat::local_mocked_bindings(
    find_zones_by_project = function(con, ...) data.frame(
      id = 4L, name = "projet_tot", stringsAsFactors = FALSE), .package = "nemeton")
  testthat::local_mocked_bindings(
    showNotification = function(...) invisible(NULL),
    removeNotification = function(...) invisible(NULL), .package = "shiny")
  testthat::local_mocked_bindings(
    get_monitoring_zone_aoi = function(...) NULL,
    get_monitoring_db_connection = function(...) con,
    close_monitoring_db_connection = function(con) invisible(TRUE),
    run_icd_async = function() tache,
    .icd_bdforet_path = function(...) "bd.gpkg", .icd_result_dir = function(...) "res",
    .resolve_s2_cache_dir = function(...) "cache-s2",
    .resolve_monitoring_db_url = function(...) "db://x",
    deny_if_readonly = function(...) lecture_seule,
    set_project_icd_repli = function(id, actif) {
      ecrits[[length(ecrits) + 1L]] <<- list(id = id, actif = actif) })
  st <- shiny::reactiveValues(language = "fr", current_project = list(
    path = dir, id = "p", metadata = list()))
  shiny::testServer(nemetonshiny:::mod_monitoring_server, args = list(app_state = st), {
    session$flushReact()
    expect_match(output$icd_repli_ui$html, "icd_repli", fixed = TRUE)
    expect_no_match(output$icd_repli_ui$html, "checked", fixed = TRUE)
    session$setInputs(icd_repli = FALSE)       # premier envoi du navigateur
    expect_length(ecrits, 0L)
    session$setInputs(run_icd = 1)
    expect_false(appels[[1]]$repli_voisins)
    session$setInputs(icd_repli = TRUE)
    expect_identical(ecrits, list(list(id = "p", actif = TRUE)))
    expect_true(st$current_project$metadata$icd_repli_voisins)
    session$setInputs(run_icd = 2)
    expect_true(appels[[2]]$repli_voisins)
    lecture_seule <<- TRUE
    session$setInputs(icd_repli = FALSE)
    expect_length(ecrits, 1L)
    expect_true(st$current_project$metadata$icd_repli_voisins)
  })
})

test_that("sans l'option dans le coeur, pas de case", {
  .coeur_sans_repli()
  st <- shiny::reactiveValues(language = "fr", current_project = NULL)
  testthat::local_mocked_bindings(get_monitoring_db_connection = function(...) NULL)
  shiny::testServer(nemetonshiny:::mod_monitoring_server, args = list(app_state = st), {
    session$flushReact()
    expect_null(output$icd_repli_ui)
  })
})
