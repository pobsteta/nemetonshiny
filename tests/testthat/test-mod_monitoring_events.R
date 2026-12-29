# Carte des evenements (mission 362). Raster fabrique ici, jamais une carte reelle.

evt_classes <- '{"0":"Arbousier","5":"Chenes","8":"Hetre"}'
evt_evts <- paste0(
  '{"0":"Rien signale","1":"Deperissement possible (ICD)","2":"Coupe rase",',
  '"3":"Feu","4":"A verifier (radar seul)","5":"Feu leger probable",',
  '"6":"Coupe probable (Sentinel-2 seul)","7":"Chablis",',
  '"9":"Deperissement non suivi"}')

# 10 colonnes x 2 lignes de 10 m : un code par colonne (0:7, 9, et 8 sans
# libelle), ligne du haut en essence 5, ligne du bas en essence 8.
evt_fichiers <- function(dir = withr::local_tempdir(.local_envir = env),
                         couches = c("essence", "evenement", "date_debut",
                                     "date_fin"),
                         metags = TRUE, x0 = 800000, classes = evt_classes,
                         crs = "EPSG:2154", env = parent.frame()) {
  codes <- c(0, 1, 2, 3, 4, 5, 6, 7, 8, 9)
  g <- terra::rast(nrows = 2, ncols = 10, xmin = x0, xmax = x0 + 100,
                   ymin = 6700000, ymax = 6700020, crs = crs)
  ev <- rep(codes, 2)
  date <- ifelse(ev %in% c(2, 3, 6), 20250625, NA)
  fin <- ifelse(ev %in% c(2, 3, 6), 20250705, NA)
  r <- terra::rast(g, nlyrs = 4)
  terra::values(r) <- cbind(rep(c(5, 8), each = 10), ev, date, fin)
  names(r) <- c("essence", "evenement", "date_debut", "date_fin")
  r <- r[[couches]]
  if (metags) terra::metags(r) <- c(CLASSES = classes, EVENEMENTS = evt_evts)
  f <- file.path(dir, "evenements.tif")
  terra::writeRaster(r, f, datatype = "INT4S", overwrite = TRUE)
  data.frame(name = "evenements.tif", datapath = f)
}

evt_ugf <- function(xmin = 800000, xmax = 800100, ymin = 6700000,
                    ymax = 6700020) {
  p <- sf::st_as_sfc(sf::st_bbox(c(xmin = xmin, ymin = ymin, xmax = xmax,
                                   ymax = ymax), crs = 2154))
  sf::st_sf(id = 1L, geometry = p)
}

evt_ha <- function(s, code) sum(s$surface_ha[s$evenement == code])

test_that("import copie les fichiers et ignore les autres", {
  proj <- withr::local_tempdir()
  f <- evt_fichiers()
  csv <- file.path(dirname(f$datapath), "z.csv")
  writeLines('"zone","part_sufosat","source"\n1,NA,"radar"', csv)
  f <- rbind(f, data.frame(name = c("zones_radar.csv", "surfaces_ha.csv"),
                           datapath = c(csv, csv)))
  res <- events_importer(f, proj, evt_ugf())
  expect_equal(res$statut, "ok")
  expect_equal(res$ignores, "surfaces_ha.csv")
  expect_setequal(list.files(events_dir(proj)),
                  c("evenements.tif", "zones_radar.csv"))
  expect_equal(list.files(file.path(proj, "data")), "evenements")
  # Export : les fichiers importes, et eux seuls.
  expect_setequal(basename(events_fichiers(proj)),
                  c("evenements.tif", "zones_radar.csv"))
  # La seule colonne part_sufosat ne vaut pas citation.
  expect_false(events_cite_sufosat(proj))
  writeLines('"zone","part_sufosat","source"\n1,1,"SUFOSAT"',
             file.path(events_dir(proj), "zones_radar.csv"))
  expect_true(events_cite_sufosat(proj))
})

test_that("chaque refus n'ecrit rien", {
  proj <- withr::local_tempdir()
  cas <- list(
    evt_refus_sans_raster = list(
      data.frame(name = "a.gpkg", datapath = tempfile()), evt_ugf()),
    evt_refus_couches = list(
      evt_fichiers(couches = c("essence", "evenement", "date_debut")),
      evt_ugf()),
    evt_refus_metadonnees = list(evt_fichiers(metags = FALSE), evt_ugf()),
    evt_refus_emprise = list(evt_fichiers(x0 = 900000), evt_ugf()),
    evt_refus_sans_ugf = list(evt_fichiers(), NULL))
  for (cle in names(cas)) {
    res <- events_importer(cas[[cle]][[1]], proj, cas[[cle]][[2]])
    expect_equal(res$statut, "refus", info = cle)
    expect_equal(res$cle, cle)
    expect_false(dir.exists(file.path(proj, "data")), info = cle)
    expect_true(cle %in% names(TRANSLATIONS))
  }
})

test_that("surfaces exactes, entieres et coupees aux UGF", {
  proj <- withr::local_tempdir()
  events_importer(evt_fichiers(), proj, evt_ugf())
  r <- events_lire(events_raster_path(proj))$raster
  s <- events_surfaces(r, evt_ugf())
  expect_equal(sum(s$surface_ha), 0.2, tolerance = 1e-6)
  # Coupe rase (2) et coupe probable (6) comptees a part : 2 pixels chacune.
  expect_equal(evt_ha(s, 2), 0.02, tolerance = 1e-6)
  expect_equal(evt_ha(s, 6), 0.02, tolerance = 1e-6)
  # UGF : colonnes 1 a 2 entieres, moitie de la 3 (code 2), ligne du haut.
  s <- events_surfaces(r, evt_ugf(xmax = 800025, ymin = 6700010))
  expect_equal(evt_ha(s, 2), 0.005, tolerance = 1e-6)
  expect_equal(sum(s$surface_ha), 0.025, tolerance = 1e-6)
  expect_equal(unique(s$essence), 5L)
  expect_equal(nrow(events_surfaces(r, evt_ugf(900000, 900010))), 0L)
})

test_that("clic, dates vides, code inconnu", {
  f <- evt_fichiers()
  carte <- events_lire(f$datapath)
  pt <- function(x, y) {
    p <- sf::st_sfc(sf::st_point(c(x, y)), crs = 2154)
    sf::st_coordinates(sf::st_transform(p, 4326))
  }
  a <- pt(800025, 6700015)
  p <- events_pixel(carte$raster, a[1], a[2])
  expect_equal(c(p$essence, p$evenement), c(5L, 2L))
  expect_equal(c(p$date_debut, p$date_fin), c("25/06/2025", "05/07/2025"))
  b <- pt(800005, 6700005)
  p <- events_pixel(carte$raster, b[1], b[2])
  expect_equal(p$essence, 8L)
  expect_true(is.na(p$date_debut) && is.na(p$date_fin))
  expect_null(events_pixel(carte$raster, 0, 0))
  # Code inconnu : libelle du raster, sinon numero ; toujours en gris.
  expect_equal(events_libelle(c(7, 8), carte$evenements), c("Chablis", "8"))
  expect_equal(events_couleurs(c(2, 7, 8), "evenement"),
               c("#7a3fa0", "#7f7f7f", "#7f7f7f"))
})

evt_projet <- function(path, ugf = evt_ugf()) {
  list(id = "evt", path = path, metadata = list(), indicators_sf = ugf)
}

test_that("le module : projet sans carte, import, remplacement, legende", {
  proj <- withr::local_tempdir()
  app_state <- shiny::reactiveValues(language = "fr",
                                     current_project = evt_projet(proj))
  modales <- 0L
  testthat::local_mocked_bindings(
    ug_build_sf = function(projet) NULL, .package = "nemetonshiny")
  testthat::local_mocked_bindings(
    showModal = function(...) modales <<- modales + 1L,
    removeModal = function(...) NULL, .package = "shiny")

  shiny::testServer(mod_monitoring_events_server,
                    args = list(app_state = app_state), {
    expect_match(output$vide$html, "Aucune carte import")
    expect_null(output$tableau$html %||% NULL)

    session$setInputs(fichiers = evt_fichiers())
    expect_true(file.exists(events_raster_path(proj)))
    expect_equal(evt_ha(session$returned$surfaces(), 3), 0.02,
                 tolerance = 1e-6)
    x <- session$returned$couche()
    expect_equal(x$codes, c(0:9))
    expect_match(output$tableau$html, "Coupe probable")
    expect_match(output$avertissements$html, "rien n&#39;a|rien n'a")
    expect_false(grepl("SUFOSAT, CC BY-NC", output$avertissements$html))

    session$setInputs(couche = "essence")
    expect_equal(session$returned$couche()$libelles, c("Chenes", "Hetre"))

    # Remplacement : refuse tant qu'il n'est pas confirme.
    avant <- tools::md5sum(events_raster_path(proj))
    autre <- evt_fichiers(x0 = 800010)
    session$setInputs(fichiers = autre)
    expect_equal(modales, 1L)
    expect_equal(tools::md5sum(events_raster_path(proj)), avant)
    session$setInputs(remplacer = 1L)
    expect_false(identical(unname(tools::md5sum(events_raster_path(proj))),
                           unname(avant)))

    pt <- sf::st_coordinates(sf::st_transform(
      sf::st_sfc(sf::st_point(c(800035, 6700015)), crs = 2154), 4326))
    session$setInputs(map_click = list(lng = pt[1], lat = pt[2]))
    expect_match(output$clic$html, "Coupe rase")
    expect_match(output$clic$html, "25/06/2025")
  })
})

test_that("une couche entierement vide n'est pas envoyee a la carte", {
  proj <- withr::local_tempdir()
  d <- events_dir(proj)
  dir.create(d, recursive = TRUE)
  evt_fichiers(dir = d)
  r <- terra::rast(events_raster_path(proj))
  v <- terra::values(r)
  v[, "essence"] <- NA
  r2 <- terra::setValues(r, v)
  terra::metags(r2) <- c(CLASSES = evt_classes, EVENEMENTS = evt_evts)
  terra::writeRaster(r2, file.path(d, "tmp.tif"), datatype = "INT4S")
  file.rename(file.path(d, "tmp.tif"), events_raster_path(proj))
  app_state <- shiny::reactiveValues(language = "fr",
                                     current_project = evt_projet(proj))
  testthat::local_mocked_bindings(
    ug_build_sf = function(projet) NULL, .package = "nemetonshiny")
  shiny::testServer(mod_monitoring_events_server,
                    args = list(app_state = app_state), {
    session$setInputs(couche = "essence")
    expect_null(session$returned$couche())
  })
})

test_that("l'onglet suit ICD et masque la barre de calcul", {
  html <- as.character(mod_monitoring_ui("m"))
  expect_lt(regexpr('data-value="icd"', html),
            regexpr('data-value="evenements"', html))
  expect_match(html, "input[&#39;m-mode&#39;] != &#39;evenements&#39;",
               fixed = TRUE)
})

# --- Reprises de la relecture de la PR 454 -----------------------------------

evt_module <- function(proj, code, lang = "fr", ugf = evt_ugf(),
                       env = parent.frame()) {
  app_state <- shiny::reactiveValues(language = lang,
                                     current_project = evt_projet(proj, ugf))
  testthat::local_mocked_bindings(
    ug_build_sf = function(projet) NULL, .package = "nemetonshiny", .env = env)
  eval(substitute(shiny::testServer(mod_monitoring_events_server,
                                    args = list(app_state = app_state), code)),
       list(app_state = app_state), env)
}

evt_projet_avec_carte <- function(..., env = parent.frame()) {
  proj <- withr::local_tempdir(.local_envir = env)
  dir.create(events_dir(proj), recursive = TRUE)
  evt_fichiers(dir = events_dir(proj), ...)
  proj
}

evt_appels <- function(json, methode) {
  x <- jsonlite::fromJSON(json, simplifyVector = FALSE)$x
  Filter(function(a) identical(a$method, methode), x$calls)
}

test_that("la carte rendue porte sa couche et sa legende, apres tout changement", {
  a <- evt_projet_avec_carte()
  b <- evt_projet_avec_carte()
  evt_module(a, {
    expect_length(evt_appels(output$map, "addRasterImage"), 1L)
    expect_length(evt_appels(output$map, "addLegend"), 1L)
    # Autre projet, puis UGF modifiees : la carte est refaite, avec sa couche.
    app_state$current_project <- evt_projet(b)
    session$flushReact()
    expect_length(evt_appels(output$map, "addRasterImage"), 1L)
    app_state$current_project <- evt_projet(b, evt_ugf(xmax = 800050))
    session$flushReact()
    expect_length(evt_appels(output$map, "addRasterImage"), 1L)
    expect_length(evt_appels(output$map, "addLegend"), 1L)
  })
})

test_that("les libelles du fichier sont echappes a l'ecran", {
  piege <- '{"5":"<img src onerror>","8":"Hetre"}'
  proj <- evt_projet_avec_carte(classes = piege)
  evt_module(proj, {
    session$setInputs(couche = "essence")
    session$flushReact()
    app_state$current_project <- evt_projet(proj)
    session$flushReact()
    labels <- unlist(lapply(evt_appels(output$map, "addLegend"),
                            function(x) x$args[[1]]$labels))
    expect_true(any(grepl("&lt;img", labels, fixed = TRUE)))
    expect_false(any(grepl("<img", labels, fixed = TRUE)))
    expect_false(grepl("<img", output$tableau$html, fixed = TRUE))
    pt <- sf::st_coordinates(sf::st_transform(
      sf::st_sfc(sf::st_point(c(800025, 6700015)), crs = 2154), 4326))
    session$setInputs(map_click = list(lng = pt[1], lat = pt[2]))
    expect_false(grepl("<img", output$clic$html, fixed = TRUE))
  })
})

test_that("une carte hors Lambert-93 est refusee", {
  proj <- withr::local_tempdir()
  res <- events_importer(evt_fichiers(crs = "EPSG:3857"), proj, evt_ugf())
  expect_equal(res$cle, "evt_refus_crs")
  expect_false(dir.exists(file.path(proj, "data")))
})

test_that("la surface des UGF hors de la carte est dite", {
  proj <- evt_projet_avec_carte()
  evt_module(proj, ugf = evt_ugf(xmax = 800200), {
    expect_match(output$avertissements$html,
                 "0,20 ha de vos UGF ne sont pas couverts par cette carte")
  })
  evt_module(proj, {
    expect_false(grepl("pas couverts", output$avertissements$html))
  })
})

test_that("grande carte : affichage seul reduit, classes gardees, et dit", {
  proj <- evt_projet_avec_carte()
  withr::local_options(nemeton.events_max_cells = 5)
  evt_module(proj, {
    x <- session$returned$couche()
    expect_lte(terra::ncell(x$raster), 6)
    expect_true(all(terra::values(x$raster) %in% 0:9))
    expect_match(output$avertissements$html, "Affichage r\u00e9duit")
    expect_equal(evt_ha(session$returned$surfaces(), 2), 0.02,
                 tolerance = 1e-6)
  })
})

test_that("une couche trop lourde donne un message, pas une erreur", {
  proj <- evt_projet_avec_carte()
  testthat::local_mocked_bindings(
    addRasterImage = function(...) stop("Raster image too large"),
    .package = "leaflet")
  evt_module(proj, {
    expect_length(evt_appels(output$map, "addLegend"), 0L)
    session$flushReact()
    expect_match(output$avertissements$html, "trop grande")
  })
})

test_that("un petit CSV sans saut de ligne final est accepte", {
  proj <- withr::local_tempdir()
  f <- evt_fichiers()
  csv <- file.path(dirname(f$datapath), "z.csv")
  cat('"zone","source"\n1,"SUFOSAT"', file = csv)
  res <- events_importer(rbind(f, data.frame(name = "zones_radar.csv",
                                             datapath = csv)),
                         proj, evt_ugf())
  expect_equal(res$statut, "ok")
  expect_true(events_cite_sufosat(proj))
})

test_that("decimales : virgule en francais, point en anglais", {
  proj <- evt_projet_avec_carte()
  evt_module(proj, {
    expect_match(output$tableau$html, ">0,02<")
    expect_false(grepl(">0\\.02<", output$tableau$html))
  })
  evt_module(proj, lang = "en", {
    expect_match(output$tableau$html, ">0\\.02<")
  })
})

test_that("coupes sans zones_radar.csv : source inconnue, dite", {
  proj <- evt_projet_avec_carte()
  evt_module(proj, {
    expect_match(output$avertissements$html, "source des coupes rases")
  })
  writeLines('"zone","source"\n1,"radar"',
             file.path(events_dir(proj), "zones_radar.csv"))
  evt_module(proj, {
    expect_false(grepl("source des coupes rases",
                       output$avertissements$html))
  })
})
