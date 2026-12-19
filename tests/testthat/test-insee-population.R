# Cablage de la grille INSEE, la seule entree de S3.
#
# Depuis `nemeton 0.187.0` le coeur ne fabrique plus aucune valeur de
# population : sans grille, S3 vaut NA - et c'est la reponse, pas une panne.
# L'ancien chemin « proxy » rendait `surface_du_tampon x 100 hab/km2`, un nombre
# qui variait plausiblement avec la taille de l'unite et passait donc pour une
# mesure.

test_that("la couche population est declaree comme les autres sources vectorielles", {
  v <- nemetonshiny:::DATA_SOURCES$vectors
  expect_true("population" %in% names(v))
  expect_identical(v$population$type, "vector")
  expect_identical(v$population$source, "insee_filosofi")
  expect_identical(v$population$required_for, "indicateur_s3_population")
})

# Mission 290 : la grille arrive jusqu'a S3 par le vrai chemin du calcul.
# (Aucun test ne lit un fichier source du paquet : R/ n'est pas installe.)

.m290_unites <- function() {
  sf::st_sf(ug_id = c("a", "b"), geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(800000, 6700000), c(800500, 6700000),
      c(800500, 6700500), c(800000, 6700500), c(800000, 6700000)))),
    sf::st_polygon(list(rbind(c(803000, 6700000), c(803500, 6700000),
      c(803500, 6700500), c(803000, 6700500), c(803000, 6700000)))),
    crs = 2154))
}

.m290_grille <- function() {
  # Quatre carreaux de 1 km autour des unites, 100 habitants chacun
  xs <- c(799500, 802500); ys <- c(6699500, 6700500)
  cases <- expand.grid(x = xs, y = ys)
  sf::st_sf(ind = rep(100, nrow(cases)), geometry = sf::st_sfc(
    lapply(seq_len(nrow(cases)), function(i) {
      x <- cases$x[i]; y <- cases$y[i]
      sf::st_polygon(list(rbind(c(x, y), c(x + 1000, y), c(x + 1000, y + 1000),
                                c(x, y + 1000), c(x, y))))
    }), crs = 2154))
}

.m290_s3 <- function(layers) {
  skip_if_not_installed("arrow")
  # Meme classe que celle rendue par download_layers_for_parcels()
  layers <- structure(layers, class = "nemeton_layers")
  racine <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(racine, "data"), recursive = TRUE)
  local_mocked_bindings(get_project_path = function(project_id) racine,
                        .package = "nemetonshiny")
  suppressWarnings(suppressMessages(compute_all_indicators(
    parcels = .m290_unites(), layers = layers,
    indicators = "indicateur_s3_population",
    project_id = "m290", reprendre = FALSE)))
  lu <- as.data.frame(arrow::read_parquet(
    file.path(racine, "data", "indicators.parquet")))
  lu$indicateur_s3_population
}

test_that("la grille rangee dans layers$vectors$population atteint S3 : mesure, pas NA", {
  skip_if_not_installed("nemeton")
  s3 <- .m290_s3(list(vectors = list(population = .m290_grille())))
  expect_false(anyNA(s3))
  expect_true(all(s3 > 0))
})

test_that("sans grille, S3 reste NA (contre-epreuve du test precedent)", {
  skip_if_not_installed("nemeton")
  s3 <- .m290_s3(list(vectors = list()))
  expect_true(all(is.na(s3)))
})

test_that("l'ancien acces layers$population ne passe plus pour une grille", {
  # Une grille posee au mauvais niveau n'est pas lue : NA, jamais un chiffre.
  skip_if_not_installed("nemeton")
  s3 <- .m290_s3(list(population = .m290_grille(), vectors = list()))
  expect_true(all(is.na(s3)))
})

test_that("download_insee_population lit l'emprise numerique WGS84 de download_layers_for_parcels", {
  skip_if_not_installed("sf")
  d <- withr::local_tempdir()
  cible <- file.path(d, "population.gpkg")
  recu <- NULL
  testthat::local_mocked_bindings(
    load_insee_population_source = function(aoi, ...) {
      recu <<- aoi
      .m290_grille()
    }, .package = "nemeton")
  out <- nemetonshiny:::download_insee_population(
    c(4.9, 47.2, 5.0, 47.3), cible)
  expect_s3_class(out, "sf")
  expect_true(file.exists(cible))
  expect_s3_class(recu, "sfc")
  expect_equal(sf::st_crs(recu)$epsg, 4326L)
  expect_equal(as.numeric(sf::st_bbox(recu)), c(4.9, 47.2, 5.0, 47.3))
})

test_that("une source qui ne rend rien laisse un avertissement visible", {
  d <- withr::local_tempdir()
  cible <- file.path(d, "population.gpkg")
  expect_warning(
    expect_null(nemetonshiny:::download_insee_population("pas une emprise", cible)),
    "S3 restera NA")
  testthat::local_mocked_bindings(
    load_insee_population_source = function(...) NULL, .package = "nemeton")
  expect_warning(
    expect_null(nemetonshiny:::download_insee_population(c(4.9, 47.2, 5, 47.3), cible)),
    "aucune cellule")
})

test_that("download_insee_population degrade sans jamais fabriquer de valeur", {
  # Un coeur trop ancien, une source injoignable : NULL, un avertissement, et
  # S3 restera NA. Jamais un nombre invente.
  d <- withr::local_tempdir()
  cible <- file.path(d, "population.gpkg")

  # Entree inexploitable : ni sf, ni bbox.
  suppressWarnings(
    expect_null(nemetonshiny:::download_insee_population("pas une emprise", cible)))
  expect_false(file.exists(cible))

  # Le coeur rend NULL (source injoignable) : on n'ecrit rien.
  testthat::local_mocked_bindings(
    load_insee_population_source = function(...) NULL, .package = "nemeton")
  aoi <- sf::st_as_sfc(sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 1, ymax = 1),
                                   crs = 2154))
  suppressWarnings(expect_null(nemetonshiny:::download_insee_population(aoi, cible)))
  expect_false(file.exists(cible))
})

test_that("download_insee_population met en cache ce qu'il rend", {
  # Le coeur cache la grille NATIONALE (~52 Mo) ; ce cache-ci porte l'extrait
  # decoupe, pour qu'un recalcul du projet ne relise pas 52 Mo afin d'y
  # retailler les memes cellules.
  skip_if_not_installed("sf")
  d <- withr::local_tempdir()
  cible <- file.path(d, "population.gpkg")
  carre <- sf::st_sf(
    ind = 42,
    geometry = sf::st_sfc(sf::st_polygon(list(rbind(
      c(0, 0), c(1000, 0), c(1000, 1000), c(0, 1000), c(0, 0)))), crs = 2154))

  testthat::local_mocked_bindings(
    load_insee_population_source = function(...) carre, .package = "nemeton")
  aoi <- sf::st_as_sfc(sf::st_bbox(carre))
  out <- nemetonshiny:::download_insee_population(aoi, cible)

  expect_s3_class(out, "sf")
  expect_equal(nrow(out), 1L)
  expect_true(file.exists(cible))
  expect_equal(sf::st_read(cible, quiet = TRUE)$ind, 42)
})

test_that("download_vector_source aiguille la source population vers download_insee_population (mission 292)", {
  # Sans reseau : l'aiguillage `"insee_filosofi"` est verifie par un appel
  # moque, sans lire le fichier source du paquet (lecon de la mission 286).
  d <- withr::local_tempdir()
  bbox <- c(4.9, 47.2, 5.0, 47.3)
  appel <- NULL
  testthat::local_mocked_bindings(
    download_insee_population = function(bbox, cache_file) {
      appel <<- list(bbox = bbox, cache_file = cache_file)
      NULL
    },
    .package = "nemetonshiny")
  suppressWarnings(nemetonshiny:::download_vector_source(
    "population", list(source = "insee_filosofi"), bbox, d))
  expect_false(is.null(appel))
  expect_equal(basename(appel$cache_file), "population.gpkg")
  expect_equal(as.numeric(appel$bbox), bbox)
})
