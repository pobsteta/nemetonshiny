# Mission 422 : le chargement de CarHab se voit et ne fige plus la session.
# Aucun reseau : le worker est remplace par une promesse tenue a la main.

.c422_ugf <- function() {
  sf::st_sf(ug_id = "u1", geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(845000, 6686000), c(846000, 6686000),
                              c(846000, 6687000), c(845000, 6686000)))), crs = 2154))
}

.c422_run <- function(code, lecture_seule = FALSE) {
  dir <- withr::local_tempdir()
  vu <- new.env()
  vu$avis <- list(); vu$retires <- character(); vu$lances <- list(); vu$maj <- 0L
  testthat::local_mocked_bindings(
    get_project_path = function(id) file.path(dir, id),
    .station_ugf_projet = function(project_id) .c422_ugf(),
    station_relance_finaliser = function(...) NULL,
    project_is_readonly = function(app_state) lecture_seule,
    deny_if_readonly = function(...) lecture_seule,
    .carhab_worker = function(project_path, bbox_2154) {
      promises::promise(function(resolve, reject) {
        vu$lances[[basename(project_path)]] <- list(ok = resolve, echec = reject)
      })
    },
    .package = "nemetonshiny")
  testthat::local_mocked_bindings(
    showNotification = function(ui, ..., id = NULL, duration = 5) {
      vu$avis <- c(vu$avis, list(list(txt = paste(as.character(ui), collapse = ""),
                                      id = id, duration = duration)))
      invisible(id)
    },
    removeNotification = function(id, ...) vu$retires <- c(vu$retires, id),
    .package = "shiny")
  withr::defer(rm(list = ls(.carhab_chargements), envir = .carhab_chargements))
  st <- shiny::reactiveValues(language = "fr", project_id = "p1", current_project = list())
  shiny::testServer(mod_station_server, args = list(app_state = st), {
    session$flushReact()
    fin <- function() {
      for (i in 1:5) { later::run_now(0.05); session$flushReact() }
    }
    bouton <- function() output$bouton_carhab$html
    code(session, st, vu, fin, bouton, output)
  })
}

.c422_txt <- function(vu) vapply(vu$avis, function(a) a$txt, character(1))

test_that("session libre, avis sans duree puis retire, bouton grise puis rendu", {
  .c422_run(function(session, st, vu, fin, bouton, output) {
    expect_no_match(bouton(), "disabled")
    session$setInputs(charger_carhab = 1)
    # La main est rendue alors que rien n'est fini.
    expect_true("p1" %in% names(vu$lances))
    expect_match(bouton(), "disabled")
    expect_match(bouton(), "Chargement\u2026")
    a <- vu$avis[[length(vu$avis)]]
    expect_identical(a$txt, "Chargement de CarHab en cours\u2026")
    expect_null(a$duration)
    expect_length(vu$retires, 0)
    st$language <- "en"
    session$flushReact()
    expect_match(bouton(), "disabled")
    expect_true("Loading CarHab\u2026" %in% .c422_txt(vu))
    session$setInputs(charger_carhab = 2)   # pas de second chargement
    expect_match(.c422_txt(vu)[length(vu$avis)], "already loading")
    avant <- shiny::isolate(st$station_maj) %||% 0L
    vu$lances$p1$ok(list(ok = TRUE))
    fin()
    expect_identical(vu$retires, "carhab_p1")
    expect_no_match(bouton(), "disabled")
    expect_identical(shiny::isolate(st$station_maj), avant + 1L)
    expect_false(carhab_en_cours(get_project_path("p1")))
  })
})

test_that("echec : la raison est dite et le bouton rendu", {
  .c422_run(function(session, st, vu, fin, bouton, output) {
    session$setInputs(charger_carhab = 1)
    vu$lances$p1$ok(list(ok = FALSE, raison = "service_indisponible"))
    fin()
    expect_identical(.c422_txt(vu)[length(vu$avis)],
                     get_i18n("fr")$t("station_aff_carhab_hors_ligne"))
    expect_no_match(bouton(), "disabled")
    session$setInputs(charger_carhab = 0)
    session$setInputs(charger_carhab = 1)
    vu$lances$p1$echec(simpleError("worker mort"))
    fin()
    expect_match(.c422_txt(vu)[length(vu$avis)], "worker mort")
    expect_no_match(bouton(), "disabled")
    expect_identical(vu$retires, c("carhab_p1", "carhab_p1"))
  })
})

test_that("changement de projet : ni rafraichi a tort, ni bloque", {
  .c422_run(function(session, st, vu, fin, bouton, output) {
    session$setInputs(charger_carhab = 1)
    st$project_id <- "p2"
    session$flushReact()
    expect_no_match(bouton(), "disabled")
    session$setInputs(charger_carhab = 0)
    session$setInputs(charger_carhab = 1)
    expect_setequal(names(vu$lances), c("p1", "p2"))
    avant <- shiny::isolate(st$station_maj) %||% 0L
    vu$lances$p1$ok(list(ok = TRUE))
    fin()
    expect_identical(shiny::isolate(st$station_maj) %||% 0L, avant)
    expect_match(.c422_txt(vu)[length(vu$avis)], "^p1 : ")
    expect_match(bouton(), "disabled")      # p2 court toujours
    st$project_id <- "p1"
    session$flushReact()
    expect_no_match(bouton(), "disabled")
  })
})

test_that("lecture seule : rien n'est lance", {
  .c422_run(function(session, st, vu, fin, bouton, output) {
    session$setInputs(charger_carhab = 1)
    expect_length(vu$lances, 0)
    expect_no_match(bouton(), "disabled")
  }, lecture_seule = TRUE)
})

test_that("un seul chargement par projet dans le processus", {
  testthat::local_mocked_bindings(
    .carhab_worker = function(...) promises::promise(function(resolve, reject) NULL),
    .package = "nemetonshiny")
  withr::defer(rm(list = ls(.carhab_chargements), envir = .carhab_chargements))
  expect_false(is.null(carhab_lancer("/tmp/c422", 1:4)))
  expect_null(carhab_lancer("/tmp/c422", 1:4))
})

test_that("ecriture interrompue : pas de cache a moitie ecrit", {
  dir <- withr::local_tempdir()
  bb <- c(845000, 6686000, 847000, 6688000)
  rd <- function(url) sf::st_sf(id_polygone_carhab = 1L,
                                geometry = sf::st_geometry(.c422_ugf()))
  testthat::local_mocked_bindings(
    write_json = function(x, path, ...) stop("arret"), .package = "jsonlite")
  expect_error(carhab_couche(dir, bb, reader = rd), "arret")
  expect_length(list.files(dir, recursive = TRUE), 0)
})

test_that("le vrai worker rend un compte rendu (cache, sans reseau)", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("callr")
  dir <- withr::local_tempdir()
  bb <- c(845000, 6686000, 847000, 6688000)
  carhab_couche(dir, bb, reader = function(url) sf::st_sf(
    id_polygone_carhab = 1L, geometry = sf::st_geometry(.c422_ugf())))
  # Sous-processus : ici `helper-fixtures.R` remplace `future_promise`, et aucun
  # worker ne serait lance.
  r <- callr::r(
    function(chemin, dev, dir, bb) {
      if (dev) pkgload::load_all(chemin, quiet = TRUE, helpers = FALSE)
      else loadNamespace("nemetonshiny", lib.loc = dirname(chemin))
      future::plan(future::multisession, workers = 2)
      on.exit(future::plan(future::sequential))
      r <- NULL
      promises::then(
        utils::getFromNamespace("carhab_lancer", "nemetonshiny")(dir, bb),
        function(v) r <<- v, function(e) r <<- list(erreur = conditionMessage(e)))
      fin <- Sys.time() + 120
      while (is.null(r) && Sys.time() < fin) later::run_now(0.1)
      r
    },
    args = list(chemin = find.package("nemetonshiny"),
                dev = pkgload::is_dev_package("nemetonshiny"), dir = dir, bb = bb),
    libpath = .libPaths(), timeout = 180,
    env = c(callr::rcmd_safe_env(), TESTTHAT = "false"))
  expect_null(r$erreur)
  expect_true(r$ok)
  # L'ecriture par renommage garde le format du cache (GeoJSON).
  expect_match(readLines(.carhab_cache(dir)$geo, n = 1L, warn = FALSE), "^\\{")
})

test_that("page rechargee ou seconde fenetre : deja en cours, sans second telechargement", {
  .c422_run(function(session, st, vu, fin, bouton, output) {
    # Lance par une session precedente du meme processus.
    carhab_lancer(get_project_path("p1"), 1:4)
    vu$lances <- list()
    session$setInputs(charger_carhab = 1)
    expect_length(vu$lances, 0)
    expect_identical(.c422_txt(vu)[length(vu$avis)],
                     get_i18n("fr")$t("station_aff_carhab_deja"))
  })
})

test_that("projet supprime pendant le chargement : son dossier n'est pas recree", {
  dir <- file.path(withr::local_tempdir(), "p1")
  dir.create(dir)
  r <- carhab_couche(dir, c(845000, 6686000, 847000, 6688000), reader = function(url) {
    unlink(dir, recursive = TRUE)
    sf::st_sf(id_polygone_carhab = 1L, geometry = sf::st_geometry(.c422_ugf()))
  })
  expect_identical(r$raison, "projet_absent")
  expect_false(dir.exists(dir))
})

# Ajout : les polygones de CarHab se posent SOUS les contours d'UGF.

.c422_panneaux <- function(x) {
  # Panneau de chaque `addPolygons` d'une carte, nomme par son groupe.
  appels <- Filter(function(a) identical(a$method, "addPolygons"), x$calls)
  stats::setNames(
    lapply(appels, function(a) a$args[[4]]$pane %||% "overlayPane"),
    vapply(appels, function(a) a$args[[3]], character(1)))
}

test_that("CarHab : panneau sous celui des UGF, au rendu comme au proxy", {
  s <- .c422_ugf()
  s$code_physio <- "A1"; s$nom_physio <- "Foret"; s$cd_hab <- "H1"
  d <- list(ok = TRUE, id = "carhab", sf = sf::st_transform(s, 4326))
  m <- station_couche_sur_carte(leaflet::leaflet(), d, 0.7, get_i18n("fr"))
  expect_identical(.c422_panneaux(m$x)$station, "nemetonRaster")

  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "p1"))
  carhab_couche(file.path(dir, "p1"), c(845000, 6686000, 847000, 6688000),
                reader = function(url) {
                  p <- .c422_ugf()
                  p$id_polygone_carhab <- 1L; p$code_physio <- "A1"
                  p$nom_physio <- "Foret"; p$cd_hab <- "H1"
                  p
                })
  testthat::local_mocked_bindings(
    get_project_path = function(id) file.path(dir, id),
    .station_ugf_projet = function(project_id) .c422_ugf(),
    station_relance_finaliser = function(...) NULL,
    project_is_readonly = function(app_state) FALSE,
    .package = "nemetonshiny")
  st <- shiny::reactiveValues(language = "fr", project_id = "p1", current_project = list())
  shiny::testServer(mod_station_server, args = list(app_state = st), {
    session$flushReact()
    expect_identical(couche_r(), "carhab")
    carte <- jsonlite::fromJSON(output$map, simplifyVector = FALSE)$x
    p <- .c422_panneaux(carte)
    expect_identical(p$station, "nemetonRaster")
    expect_identical(p$UGF, "overlayPane")     # zIndex 400, au-dessus de 250
    # Le clic rend toujours la valeur.
    pt <- sf::st_coordinates(sf::st_transform(sf::st_sfc(
      sf::st_point(c(845600, 6686300)), crs = 2154), 4326))
    session$setInputs(map_click = list(lng = pt[[1]], lat = pt[[2]]))
    expect_match(output$clic$html, "Foret")
  })
})
