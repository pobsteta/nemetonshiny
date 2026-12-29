# Mission 380 : sous-onglet Station d'Atlas.

.st_raster <- function(noms = NULL, valeurs = 1:2) {
  r <- terra::rast(nrows = 10, ncols = 10, xmin = 845000, xmax = 846000,
                   ymin = 6686000, ymax = 6687000, crs = "EPSG:2154",
                   nlyrs = max(1L, length(noms)))
  terra::values(r) <- rep(valeurs, length.out = 100 * terra::nlyr(r))
  if (!is.null(noms)) names(r) <- noms
  r
}

.st_livrable <- function(pp, types = "type_station.tif") {
  d <- file.path(pp, "station", "sylvostation")
  dir.create(d, recursive = TRUE)
  terra::writeRaster(.st_raster(c("trophic", "hydric", "bioclim")), file.path(d, "gradients.tif"))
  if (!is.null(types)) terra::writeRaster(.st_raster(), file.path(d, types), datatype = "INT4S")
  utils::write.csv2(data.frame(id = 1:2, type = c("<b>A</b>", "B")),
                    file.path(d, "legende_types.csv"), row.names = FALSE)
  list(dossier = d,
       contrat = list(bandes = list(
         list(nom = "hydric", sens = "plus haut = plus humide"),
         list(nom = "bioclim", sens = "plus haut = plus chaud (axe 1)"))),
       moyennes = data.frame(ugf = "u1", bande = c("hydric", "bioclim"),
                             moyenne = c(1.5, NA), couverture = 1))
}

.st_ugf <- function() {
  g <- sf::st_as_sfc(sf::st_bbox(c(xmin = 845000, ymin = 6686000, xmax = 846000,
                                   ymax = 6687000), crs = sf::st_crs(2154)))
  sf::st_sf(ug_id = "u1", geometry = g)
}

test_that("couches : une absente reste listee, grisee, avec sa raison", {
  withr::with_tempdir({
    res <- .st_livrable("p")
    testthat::local_mocked_bindings(livrable_station_actif = function(project_path) res,
                                    .package = "nemetonshiny")
    cs <- station_couches("p")
    expect_equal(vapply(cs, `[[`, "", "id"),
                 c("types", "hydric", "bioclim", "incertitude", "carhab",
                   "h_pot", "h_pot_sd", "type_peuplement"))
    expect_equal(vapply(cs, `[[`, TRUE, "ok"), c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
    html <- as.character(station_selecteur_ui("s-couche", cs, "hydric", get_i18n("fr")))
    expect_equal(lengths(regmatches(html, gregexpr('disabled="disabled"', html))), 5L)
    expect_match(html, "ne contient pas cette couche")
    expect_match(html, "pas encore charg")
  })
})

test_that("type_station.tif : pas de repli sur types.tif, le nom attendu est dit", {
  withr::with_tempdir({
    res <- .st_livrable("p", types = "types.tif")
    testthat::local_mocked_bindings(livrable_station_actif = function(project_path) res,
                                    .package = "nemetonshiny")
    t <- station_types_couche("p")
    expect_false(t$ok)
    expect_equal(t$raison, "types_ancien_nom")
    expect_match(station_affichage_raison(t$raison, get_i18n("fr")), "type_station.tif")
    expect_true(station_couche_donnees("p", "hydric")$ok)
  })
})

test_that("legende d'un gradient : le sens est lu dans le contrat", {
  i18n <- get_i18n("fr")
  expect_equal(station_bouts_gradient("plus haut = plus humide", i18n),
               list(bas = "sec", haut = "humide"))
  expect_equal(station_bouts_gradient("plus haut = plus sec", i18n),
               list(bas = "humide", haut = "sec"))
  expect_equal(station_bouts_gradient("plus haut = plus chaud (axe 1)", i18n)$bas, "froid")
  expect_null(station_bouts_gradient("autre chose", i18n))
  expect_null(station_bouts_gradient(NULL, i18n))
})

test_that("clic, carte et tableau : valeur, UGF, virgule, libelles echappes", {
  withr::with_tempdir({
    res <- .st_livrable("p")
    testthat::local_mocked_bindings(livrable_station_actif = function(project_path) res,
                                    .package = "nemetonshiny")
    pt <- sf::st_coordinates(sf::st_transform(
      sf::st_sfc(sf::st_point(c(845050, 6686950)), crs = 2154), 4326))
    ugf <- .st_ugf(); ugf$libelle <- "<i>UGF 1</i>"
    d <- station_couche_donnees("p", "types")
    p <- station_valeur_au_point(d, ugf, pt[1], pt[2])
    expect_equal(p$valeur, "<b>A</b>")
    expect_false(grepl("<b>A</b>|<i>", as.character(station_clic_ui(p, d, get_i18n("fr")))))
    carte <- station_couche_sur_carte(leaflet::leaflet(), d, 0.7, get_i18n("fr"))
    methodes <- vapply(carte$x$calls, `[[`, "", "method")
    expect_true(all(c("addRasterImage", "addLegend") %in% methodes))
    g <- station_couche_sur_carte(leaflet::leaflet(), station_couche_donnees("p", "hydric"),
                                  0.7, get_i18n("fr"))
    expect_match(paste(unlist(g$x$calls), collapse = " "), "1,000 \\(sec\\)")
    poly <- sf::st_sf(nom_physio = "Foret", cd_hab = "H1", geometry = sf::st_geometry(.st_ugf()))
    expect_equal(station_valeur_au_point(list(ok = TRUE, id = "carhab", sf = poly),
                                         ugf, pt[1], pt[2])$valeur, "Foret \u2014 H1")
    tab <- as.character(station_tableau_ui(res, ugf, get_i18n("fr")))
    expect_match(tab, "1,500"); expect_match(tab, "&lt;i&gt;UGF 1")
  })
})

test_that("module : sans projet, sans livrable, sans UGF, lecture seule, puis changements", {
  withr::with_tempdir({
    pp <- normalizePath(".")
    res <- NULL
    ugf <- NULL
    testthat::local_mocked_bindings(
      get_project_path = function(id) file.path(pp, id),
      .station_ugf_projet = function(project_id) ugf,
      livrable_station_actif = function(project_path) {
        if (dir.exists(file.path(project_path, "station", "sylvostation"))) res else NULL
      },
      station_relance_finaliser = function(...) NULL,
      project_is_readonly = function(app_state) isTRUE(app_state$lecture_seule),
      carhab_couche = function(...) stop("reseau interdit") ,
      .package = "nemetonshiny")
    testthat::local_mocked_bindings(
      carhab_couche = function(project_path, bbox_2154, telecharger = TRUE, ...) {
        if (isTRUE(telecharger)) stop("reseau interdit")
        list(ok = FALSE, raison = "pas_en_cache")
      }, .package = "nemetonshiny")
    st <- shiny::reactiveValues(language = "fr")
    shiny::testServer(mod_station_server, args = list(app_state = st), {
      expect_match(output$etat$html, "Chargez ou cr")
      st$project_id <- "p1"
      session$flushReact()
      expect_match(output$etat$html, "Aucun livrable")
      expect_match(output$etat$html, "UGF")
      expect_null(couche_r())

      res <<- .st_livrable(file.path(pp, "p2"))
      ugf <<- .st_ugf()
      st$project_id <- "p2"
      st$lecture_seule <- TRUE
      session$flushReact()
      expect_equal(couche_r(), "types")          # visible des l'ouverture
      expect_match(output$etat$html, "lecture seule")
      expect_match(output$map, "addRasterImage") # la couche est dans le rendu
      session$setInputs(couche = "hydric")
      expect_equal(couche_r(), "hydric")
      session$setInputs(charger_carhab = 1)      # lecture seule : aucun reseau

      st$language <- "en"
      session$flushReact()
      expect_match(output$selecteur$html, "Water gradient")
      expect_match(output$map, "Water gradient")
      expect_match(output$tableau$html, "1\\.500")
    })
  })
})

test_that("textes du sous-onglet en FR et EN, sous-onglet Atlas declare", {
  expect_true("station" %in% ATLAS_SUBTABS)
  for (k in c("tab_station", "station_renvoi", "station_aff_types_ancien_nom",
              "station_couche_hydric", "station_tab_lecture_seule", "station_licence")) {
    for (l in c("fr", "en")) expect_false(identical(get_i18n(l)$t(k), k), info = k)
  }
})

test_that("Evenements : seuil hors carte rapporte a la surface, 4 M de pixels sans reduction", {
  expect_equal(events_seuil_hors(NULL), 0.05)
  expect_equal(events_seuil_hors(.st_ugf()), 0.05)   # 100 ha : plancher
  grand <- sf::st_sfc(sf::st_polygon(list(rbind(c(0, 0), c(5000, 0), c(5000, 2000),
                                                c(0, 2000), c(0, 0)))), crs = 2154)
  expect_equal(events_seuil_hors(sf::st_sf(geometry = grand)), 0.2)
  expect_equal(eval(formals(events_reduire)$max_cells[[3]]), 4e6)
})

test_that("Evenements : reaffecter le meme projet n'invalide pas la carte", {
  n <- 0L
  projet <- list(path = tempfile(), indicators_sf = .st_ugf())
  testthat::local_mocked_bindings(ug_build_sf = function(...) NULL, .package = "nemetonshiny")
  st <- shiny::reactiveValues(current_project = projet, language = "fr")
  shiny::testServer(mod_monitoring_events_server, args = list(app_state = st), {
    session$flushReact()
    shiny::observeEvent(list(ugf_r(), path_r()), n <<- n + 1L)
    session$flushReact()
    avant <- n
    st$current_project <- c(projet, list(autre = 1))
    session$flushReact()
    expect_equal(n, avant)
  })
})
