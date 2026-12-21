# Mission 326 : types.tif et CarHab en affichage seul (ADR 0007, decisions 5 bis et 14).

.fab_station <- function(pp, avec_types = TRUE) {
  d <- file.path(pp, "station", "sylvostation")
  dir.create(d, recursive = TRUE)
  r <- terra::rast(nrows = 10, ncols = 10, xmin = 845000, xmax = 846000,
                   ymin = 6686000, ymax = 6687000, crs = "EPSG:2154")
  terra::values(r) <- rep(c(1, 2, 3, NA), length.out = 100)
  if (avec_types) terra::writeRaster(r, file.path(d, "types.tif"), datatype = "INT4S")
  d
}

.FIX_CARHAB <- normalizePath(testthat::test_path("fixtures", "carhab_wfs.geojson"))
.fixture_carhab <- function() .FIX_CARHAB

test_that("types.tif : absent du livrable ou pas de livrable -> couche non proposee, raison dite", {
  withr::with_tempdir({
    expect_equal(station_types_couche("p")$raison, "pas_de_livrable")
    expect_equal(station_types_couche(NULL)$raison, "pas_de_livrable")
    i18n <- get_i18n("fr")
    expect_match(station_affichage_raison("pas_de_livrable", i18n), "Aucun livrable")
    expect_match(station_affichage_raison("pas_de_types", get_i18n("en")), "no types.tif")
  })
})

test_that("types.tif : codes lus du livrable actif (sans libelles)", {
  testthat::skip_if_not(exists("valider_station_gradients", asNamespace("nemeton")))
  withr::with_tempdir({
    # Livrable minimal : on court-circuite la validation du contrat (testee ailleurs).
    testthat::local_mocked_bindings(
      livrable_station_actif = function(project_path) list(dossier = file.path(project_path, "station", "sylvostation")),
      .package = "nemetonshiny")
    .fab_station("p")
    t <- station_types_couche("p")
    expect_true(t$ok)
    expect_equal(t$codes, 1:3)
    unlink("p/station/sylvostation/types.tif")
    expect_equal(station_types_couche("p")$raison, "pas_de_types")
  })
})

test_that("CarHab : telecharge une fois, puis cache du projet sans reseau", {
  withr::with_tempdir({
    appels <- 0L
    rd <- function(url) { appels <<- appels + 1L; sf::read_sf(.fixture_carhab()) |> sf::st_set_crs(2154) }
    bb <- c(845000, 6686000, 847000, 6688000)
    r1 <- carhab_couche("p", bb, reader = rd)
    expect_true(r1$ok); expect_false(r1$depuis_cache)
    expect_equal(nrow(r1$sf), 2L)
    expect_equal(appels, 1L)
    expect_true(file.exists("p/station/affichage/carhab.geojson"))
    r2 <- carhab_couche("p", bb, reader = function(url) stop("reseau interdit"))
    expect_true(r2$ok); expect_true(r2$depuis_cache)
    expect_equal(appels, 1L)
    expect_match(r2$licence, "Etalab"); expect_match(r2$millesime, "^\\d{4}-\\d{2}-\\d{2}$")
    ms <- station_affichage_mentions(list(ok = FALSE), r2, get_i18n("fr"))
    expect_match(ms, "Etalab"); expect_match(ms, r2$millesime)
  })
})

test_that("CarHab : hors ligne -> message, pas d'erreur, rien ecrit", {
  withr::with_tempdir({
    r <- carhab_couche("p", c(845000, 6686000, 847000, 6688000),
                       reader = function(url) stop("hors ligne"))
    expect_false(r$ok); expect_equal(r$raison, "service_indisponible")
    expect_false(file.exists("p/station/affichage/carhab.geojson"))
    expect_match(station_affichage_raison(r$raison, get_i18n("fr")), "indisponible")
    # Cache seul, rien en cache : pas de reseau tente
    r0 <- carhab_couche("p", c(0, 0, 0, 0), reader = function(url) stop("non"), telecharger = FALSE)
    expect_equal(r0$raison, "pas_en_cache")
  })
})

test_that("CarHab : pagination et dedoublonnage", {
  withr::with_tempdir({
    n <- 0L
    rd <- function(url) { n <<- n + 1L; sf::read_sf(.fixture_carhab()) |> sf::st_set_crs(2154) }
    r <- carhab_couche("p", c(845000, 6686000, 847000, 6688000), reader = rd, taille_page = 2L)
    expect_equal(n, 2L)                 # page pleine -> page suivante, puis page sans nouveauté -> arrêt
    expect_equal(nrow(r$sf), 2L)      # doublons ecartes
  })
})

test_that("textes FR/EN presents pour toutes les cles d'affichage", {
  cles <- grep("^station_aff_", names(TRANSLATIONS), value = TRUE)
  expect_gte(length(cles), 12L)
  for (k in cles) {
    expect_true(nzchar(TRANSLATIONS[[k]]$fr)); expect_true(nzchar(TRANSLATIONS[[k]]$en))
  }
})

test_that("VERROU : ni l'effet de la gestion ni les indicateurs ne lisent types.tif ni CarHab", {
  skip_si_pas_de_sources <- function() {
    if (!dir.exists(file.path(testthat::test_path("..", ".."), "R")) &&
        !dir.exists("R")) testthat::skip("sources R/ absentes")
  }
  skip_si_pas_de_sources()
  racine <- if (dir.exists("R")) "R" else file.path(testthat::test_path("..", ".."), "R")
  fichiers <- list.files(racine, "^(service_effet_gestion|service_compute|service_synthesis)\\.R$",
                         full.names = TRUE)
  expect_gte(length(fichiers), 2L)
  for (f in fichiers) {
    code <- readLines(f, warn = FALSE, encoding = "UTF-8")
    code <- code[!grepl("^\\s*#", code)]
    expect_false(any(grepl("types\\.tif|carhab_couche|station_types_couche|station_affichage", code,
                           ignore.case = TRUE)), info = f)
  }
  # contre-epreuve : le motif detecte bien une lecture
  expect_true(grepl("types\\.tif|carhab_couche", "terra::rast('types.tif')"))
  expect_false("types" %in% EG_COV_ORDRE)
  expect_false(any(grepl("types|carhab", EG_COV_LIVRABLE, ignore.case = TRUE)))
})

test_that("emprise Lambert-93 d'un raster", {
  r <- terra::rast(nrows = 2, ncols = 2, xmin = 845000, xmax = 846000, ymin = 6686000,
                   ymax = 6687000, crs = "EPSG:2154")
  e <- .emprise_2154(r, marge = 0)
  expect_equal(e, c(845000, 6686000, 846000, 6687000), tolerance = 1e-3)
})
