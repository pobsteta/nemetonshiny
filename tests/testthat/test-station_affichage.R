# Mission 326 : type_station.tif et CarHab en affichage seul (ADR 0007, decisions 5 bis et 14).

.fab_station <- function(pp, avec_types = TRUE) {
  d <- file.path(pp, "station", "sylvostation")
  dir.create(d, recursive = TRUE)
  r <- terra::rast(nrows = 10, ncols = 10, xmin = 845000, xmax = 846000,
                   ymin = 6686000, ymax = 6687000, crs = "EPSG:2154")
  terra::values(r) <- rep(c(1, 2, 3, NA), length.out = 100)
  if (avec_types) terra::writeRaster(r, file.path(d, "type_station.tif"), datatype = "INT4S")
  d
}

.FIX_CARHAB <- normalizePath(testthat::test_path("fixtures", "carhab_wfs.geojson"))
.fixture_carhab <- function() .FIX_CARHAB

test_that("type_station.tif : absent du livrable ou pas de livrable -> couche non proposee, raison dite", {
  withr::with_tempdir({
    expect_equal(station_types_couche("p")$raison, "pas_de_livrable")
    expect_equal(station_types_couche(NULL)$raison, "pas_de_livrable")
    i18n <- get_i18n("fr")
    expect_match(station_affichage_raison("pas_de_livrable", i18n), "Aucun livrable")
    expect_match(station_affichage_raison("pas_de_types", get_i18n("en")), "no type_station.tif")
  })
})

test_that("type_station.tif : codes lus du livrable actif (sans libelles)", {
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
    unlink("p/station/sylvostation/type_station.tif")
    expect_equal(station_types_couche("p")$raison, "pas_de_types")
  })
})

test_that("CarHab : telecharge une fois, puis cache du projet sans reseau", {
  withr::with_tempdir({
    dir.create("p")   # le dossier du projet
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
    expect_equal(r2$licence, "Licence Ouverte (Etalab)")   # sans numero de version
    expect_false(grepl("2\\.0", r2$licence))
    expect_equal(r2$millesime, "2025-06-01")
    ms <- station_affichage_mentions(list(ok = FALSE, raison = "pas_de_types"), r2, get_i18n("fr"))
    expect_true(any(grepl("Etalab", ms) & grepl("2025-06-01", ms) & grepl("juin 2024", ms) &
                    grepl(format(Sys.time(), "%d/%m/%Y", tz = "Europe/Paris"), ms)))
    expect_true(any(grepl("type_station.tif", ms)))   # raison de l'absence, jamais silencieuse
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
    dir.create("p")   # le dossier du projet
    n <- 0L
    # la doublure echoue (au lieu de boucler) si la garde ne coupe pas la pagination
    rd <- function(url) { n <<- n + 1L; if (n > 5L) stop("pagination sans fin"); sf::read_sf(.fixture_carhab()) |> sf::st_set_crs(2154) }
    r <- carhab_couche("p", c(845000, 6686000, 847000, 6688000), reader = rd, taille_page = 2L)
    expect_true(r$ok)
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

test_that("VERROU : ni l'effet de la gestion ni les indicateurs ne lisent type_station.tif ni CarHab", {
  racine <- if (dir.exists("R")) "R" else file.path(testthat::test_path("..", ".."), "R")
  # covr : le R/ installe existe mais ne contient aucune source .R
  if (!length(list.files(racine, "\\.R$"))) testthat::skip("sources R/ absentes")
  fichiers <- list.files(racine, "^(service_effet_gestion|service_compute|service_synthesis)\\.R$",
                         full.names = TRUE)
  expect_gte(length(fichiers), 2L)
  for (f in fichiers) {
    code <- readLines(f, warn = FALSE, encoding = "UTF-8")
    code <- code[!grepl("^\\s*#", code)]
    expect_false(any(grepl("types\\.tif|type_station|carhab|station/affichage|legende_types|station_types_couche|station_affichage", code,
                           ignore.case = TRUE)), info = f)
  }
  # contre-epreuve : une lecture de carhab.geojson injectee dans service_effet_gestion.R
  # est detectee (le verrou echouerait)
  code <- readLines(fichiers[grepl("effet_gestion", fichiers)], warn = FALSE, encoding = "UTF-8")
  code <- code[!grepl("^\\s*#", code)]
  motif <- "types\\.tif|type_station|carhab|station/affichage|legende_types|station_types_couche|station_affichage"
  expect_false(any(grepl(motif, code, ignore.case = TRUE)))
  injecte <- c(code, "x <- sf::read_sf(file.path(pp, 'station', 'affichage', 'carhab.geojson'))")
  expect_equal(sum(grepl(motif, injecte, ignore.case = TRUE)), 1L)
  expect_false("types" %in% EG_COV_ORDRE)
  expect_false(any(grepl("types|carhab", EG_COV_LIVRABLE, ignore.case = TRUE)))
})

test_that("emprise Lambert-93 d'un raster", {
  r <- terra::rast(nrows = 2, ncols = 2, xmin = 845000, xmax = 846000, ymin = 6686000,
                   ymax = 6687000, crs = "EPSG:2154")
  e <- .emprise_2154(r, marge = 0)
  expect_equal(e, c(845000, 6686000, 846000, 6687000), tolerance = 1e-3)
})

test_that("CarHab : plafond de pages -> emprise trop grande, rien ecrit", {
  withr::with_tempdir({
    n <- 0L
    rd <- function(url) {   # chaque page est pleine et NOUVELLE
      n <<- n + 1L
      g <- sf::read_sf(.fixture_carhab()) |> sf::st_set_crs(2154)
      g$id_polygone_carhab <- paste0("P", n, c("a", "b")); g
    }
    r <- carhab_couche("p", c(845000, 6686000, 847000, 6688000), reader = rd,
                       taille_page = 2L, pages_max = 3L)
    expect_equal(r$raison, "emprise_trop_grande")
    expect_equal(n, 3L)
    expect_false(file.exists("p/station/affichage/carhab.geojson"))
    expect_match(station_affichage_raison(r$raison, get_i18n("fr")), "trop grande")
    expect_equal(CARHAB_PAGES_MAX, 20L)
  })
})

test_that("CarHab : le cache est refait si l'emprise a change", {
  withr::with_tempdir({
    dir.create("p")   # le dossier du projet
    n <- 0L
    rd <- function(url) { n <<- n + 1L; sf::read_sf(.fixture_carhab()) |> sf::st_set_crs(2154) }
    bb <- c(845000, 6686000, 847000, 6688000)
    carhab_couche("p", bb, reader = rd)
    carhab_couche("p", bb + 0.5, reader = rd)      # meme emprise (< 1 m) : cache
    expect_equal(n, 1L)
    r <- carhab_couche("p", bb + 500, reader = rd) # emprise changee : refait
    expect_equal(n, 2L); expect_false(r$depuis_cache)
    expect_equal(r$bbox_2154, bb + 500)
    # affichage (bbox NULL, sans reseau) : cache tel quel
    expect_true(carhab_couche("p", NULL, reader = function(u) stop("non"), telecharger = FALSE)$ok)
  })
})

test_that("legende des types : libelles lus de legende_types.csv, sinon codes et mention", {
  withr::with_tempdir({
    testthat::local_mocked_bindings(
      livrable_station_actif = function(project_path) list(
        dossier = file.path(project_path, "station", "sylvostation"),
        contrat = list(validation = list(statut = "non_valide",
                                         accord_cle = list(valeur = 0.432, critere = 0.7)))),
      .package = "nemetonshiny")
    d <- .fab_station("p")
    t0 <- station_types_couche("p")
    expect_null(t0$libelles)
    ms0 <- station_affichage_mentions(t0, list(ok = FALSE, raison = "pas_en_cache"), get_i18n("fr"))
    expect_true(any(grepl("codes", ms0)))
    expect_true(any(grepl("non valid", ms0)))
    expect_true(any(grepl("0,432", ms0) & grepl("0,700", ms0)))
    expect_true(any(grepl("jamais utilis", ms0)))
    writeLines(c('"id";"type";"azonal"', '1;"T1-H1-B1";FALSE', '2;"T1-H1-B2";FALSE'),
               file.path(d, "legende_types.csv"))
    t1 <- station_types_couche("p")
    expect_equal(t1$libelles, c("T1-H1-B1", "T1-H1-B2", "3"))   # 3 absent de la legende : code
    ms1 <- station_affichage_mentions(t1, list(ok = FALSE, raison = "pas_en_cache"), get_i18n("fr"))
    expect_false(any(grepl("libell\u00e9s absents", ms1)))
  })
})

test_that("palette CarHab par grande physionomie", {
  g <- sf::read_sf(.fixture_carhab()); g$code_physio <- c("F1", "H2")
  p <- .carhab_palette(g)
  expect_equal(p$niveaux, c("F", "H")); expect_length(p$fill, 2L)
})

test_that("VERROU : le motif attrape une lecture de CarHab, de station/affichage ou de la legende", {
  motif <- "types\\.tif|type_station|carhab|station/affichage|legende_types|station_types_couche|station_affichage"
  for (l in c("sf::read_sf('carhab.geojson')", "file.path(p, 'station/affichage')",
              "read.csv2('legende_types.csv')", "station_types_couche(p)"))
    expect_true(grepl(motif, l, ignore.case = TRUE), info = l)
  expect_false(grepl(motif, "hydric <- moyennes$hydric"))
})
