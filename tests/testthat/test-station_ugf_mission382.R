# Mission 382, reprise 2 : lecture des UGF pour le sous-onglet Station.

.u_poly <- function(...) sf::st_polygon(list(matrix(c(...), ncol = 2, byrow = TRUE)))
# Carre sain (UGF "a") et contour en noeud papillon (UGF "b"), en EPSG:4326.
.u_sain <- function() .u_poly(5.00,47.00, 5.01,47.00, 5.01,47.01, 5.00,47.01, 5.00,47.00)
.u_noeud <- function() .u_poly(5.02,47.00, 5.04,47.02, 5.04,47.00, 5.02,47.01, 5.02,47.00)
.u_donnees <- function(polys, ids) list(
  tenements = sf::st_sf(ug_id = ids, geometry = sf::st_sfc(polys, crs = 4326)))

test_that("un contour qui se croise : les UGF sont lues, reparees, surfaciques", {
  testthat::local_mocked_bindings(
    load_ug_data = function(project_id) .u_donnees(list(.u_sain(), .u_noeud()), c("a", "b")),
    .package = "nemetonshiny")
  g <- .station_ugf_projet("p")
  expect_identical(g$ug_id, c("a", "b"))
  expect_true(all(sf::st_is_valid(g)))
  expect_true(all(sf::st_geometry_type(g) %in% c("POLYGON", "MULTIPOLYGON")))
  expect_true(all(as.numeric(sf::st_area(sf::st_transform(g, 2154))) > 1e5))
  expect_identical(sf::st_crs(g)$epsg, 4326L)
  # Le clic au point ne doit pas buter sur la geometrie reparee.
  pt <- sf::st_sfc(sf::st_point(c(5.005, 47.005)), crs = 4326)
  expect_identical(which(lengths(sf::st_intersects(g, pt)) > 0), 1L)
})

test_that("une UGF saine garde son empreinte : pas de fausse peremption", {
  d <- .u_donnees(list(.u_sain(), .u_noeud()), c("a", "b"))
  testthat::local_mocked_bindings(load_ug_data = function(project_id) d,
                                  .package = "nemetonshiny")
  ancien <- sf::st_sf(ug_id = "a", geometry = sf::st_union(sf::st_geometry(d$tenements)[1]))
  neuf <- .station_empreintes_ugf(.station_ugf_projet("p"))
  expect_identical(neuf$ugf$a, .station_empreintes_ugf(ancien)$ugf$a)
  expect_identical(neuf$ugf$b, .station_empreintes_ugf(.station_ugf_projet("p"))$ugf$b)
})

test_that("des fichiers d'UGF illisibles : une erreur dite, jamais \u00ab pas d'UGF \u00bb", {
  pp <- withr::local_tempdir()
  dir.create(file.path(pp, "data"))
  writeLines("pas un gpkg", file.path(pp, "data", "tenements.gpkg"))
  writeLines("{", file.path(pp, "data", "ugs.json"))
  testthat::local_mocked_bindings(get_project_path = function(id) pp,
                                  .package = "nemetonshiny")
  e <- expect_error(suppressWarnings(.station_ugf_projet("p")),
                    class = "nemetonshiny_station_lecture_ugf")
  for (lang in c("fr", "en")) {
    txt <- station_message_erreur(e, get_i18n(lang))
    expect_match(txt, if (lang == "fr") "UGF du projet n'ont pas pu \u00eatre lues :" else
      "could not be read:")
  }
  h <- suppressWarnings(as.character(station_bandeau_projet("p", get_i18n("fr"))))
  expect_length(h, 0L)
  dir.create(file.path(pp, "station", "sylvostation"), recursive = TRUE)
  testthat::local_mocked_bindings(
    lire_livrable_station = function(...) list(producteur = "sylvostation"),
    .package = "nemetonshiny")
  h <- suppressWarnings(as.character(station_bandeau_projet("p", get_i18n("fr"))))
  expect_match(h, "pas pu \u00eatre lues")
  # Station : l'erreur est deja dite en tete, le bandeau ne la repete pas.
  h <- suppressWarnings(as.character(
    station_bandeau_projet("p", get_i18n("fr"), dire_erreur = FALSE)))
  expect_no_match(h, "pas pu \u00eatre lues")
  # Un seul des deux fichiers : le manquant est nomme (mission 388).
  unlink(file.path(pp, "data", "tenements.gpkg"))
  e <- expect_error(suppressWarnings(.station_ugf_projet("p")),
                    class = "nemetonshiny_station_lecture_ugf")
  expect_match(station_message_erreur(e, get_i18n("fr")), "tenements.gpkg", fixed = TRUE)
  unlink(file.path(pp, "data", "ugs.json"))
  expect_null(.station_ugf_projet("p"))
})

test_that("Charger CarHab : une erreur de lecture des UGF est dite au clic", {
  dits <- new.env()
  dits$txt <- character()
  testthat::local_mocked_bindings(
    get_project_path = function(id) tempdir(),
    load_ug_data = function(project_id) stop("Loop 0 is not valid"),
    station_relance_finaliser = function(...) NULL,
    project_is_readonly = function(app_state) FALSE,
    deny_if_readonly = function(...) FALSE,
    .package = "nemetonshiny")
  testthat::local_mocked_bindings(
    showNotification = function(ui, ...) dits$txt <- c(dits$txt, paste(as.character(ui), collapse = "")),
    .package = "shiny")
  app_state <- shiny::reactiveValues(project_id = "p1", current_project = list(), language = "fr")
  shiny::testServer(mod_station_server, args = list(app_state = app_state), {
    session$flushReact()
    session$setInputs(charger_carhab = 1)
  })
  expect_true(any(grepl("Loop 0 is not valid", dits$txt, fixed = TRUE)))
})

test_that("module Station : l'erreur de lecture s'affiche, pas \u00ab pas encore d'UGF \u00bb", {
  testthat::local_mocked_bindings(
    get_project_path = function(id) tempdir(),
    load_ug_data = function(project_id) stop("Loop 0 is not valid"),
    station_relance_finaliser = function(...) NULL,
    project_is_readonly = function(app_state) FALSE,
    .package = "nemetonshiny")
  app_state <- shiny::reactiveValues(project_id = "p1", current_project = list(), language = "fr")
  shiny::testServer(mod_station_server, args = list(app_state = app_state), {
    session$flushReact()
    expect_match(output$etat$html, "pas pu \u00eatre lues : ")
    expect_match(output$etat$html, "Loop 0 is not valid")
    expect_no_match(output$etat$html, "pas encore d")
  })
})

test_that("Evenements : union apres reparation dans le CRS de la carte", {
  r <- terra::rast(xmin = 800000, xmax = 900000, ymin = 6600000, ymax = 6700000,
                   crs = "EPSG:2154", resolution = 1000)
  ugf <- sf::st_sf(geometry = sf::st_sfc(.u_sain(), .u_noeud(), crs = 4326))
  expect_s4_class(.events_ugf(ugf, r), "SpatVector")
})

test_that("Atlas : Selection, Station, Synthese ; la Synthese s'ouvre par sa valeur", {
  html <- as.character(app_ui(list()))
  pos <- vapply(c("selection", "station", "synthesis"), function(v)
    regexpr(sprintf('data-value="%s"', v), html, fixed = TRUE)[[1]], numeric(1))
  expect_true(all(pos > 0))
  expect_false(is.unsorted(pos))
  expect_identical(ATLAS_SUBTABS, c("selection", "station", "synthesis"))
  expect_identical(.onglet_effectif("atlas", NULL), "selection")
  expect_identical(.onglet_effectif("atlas", "synthesis"), "synthesis")
})

test_that("Evenements : une lecture d'UGF qui echoue est signalee", {
  messages <- character()
  testthat::local_mocked_bindings(
    ug_build_sf = function(...) stop("Loop 0 is not valid"), .package = "nemetonshiny")
  testthat::local_mocked_bindings(
    showNotification = function(ui, ...) messages <<- c(messages, as.character(ui)),
    .package = "shiny")
  app_state <- shiny::reactiveValues(current_project = list(path = tempdir()), language = "fr")
  shiny::testServer(mod_monitoring_events_server, args = list(app_state = app_state), {
    session$flushReact()
  })
  expect_match(messages, "pas pu \u00eatre lues : Loop 0", all = FALSE)
})
