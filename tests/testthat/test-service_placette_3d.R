test_that(".p3d_rayon_decoupe ajoute la marge et refuse un rayon invalide", {
  expect_equal(.p3d_rayon_decoupe(15), 25)
  expect_equal(.p3d_rayon_decoupe(15, marge = 5), 20)
  expect_error(.p3d_rayon_decoupe(NA), "invalide")
  expect_error(.p3d_rayon_decoupe(-1), "invalide")
})

test_that(".p3d_dalles_couvrant choisit les dalles LiDAR HD touchees", {
  d <- withr::local_tempdir()
  noms <- c("LHD_FXX_0849_6690_PTS_LAMB93_IGN69.copc.laz",
            "LHD_FXX_0850_6690_PTS_LAMB93_IGN69.copc.laz",
            "LHD_FXX_0849_6691_PTS_LAMB93_IGN69.copc.laz")
  file.create(file.path(d, noms))
  # (849659, 6689238) : dalle x 849-850 km, y 6689-6690 km => nom 0849_6690
  r <- .p3d_dalles_couvrant(d, 849659, 6689238, 25)
  expect_equal(basename(r), noms[1])
  # pres du bord est (x = 849990) : la dalle voisine est aussi touchee
  r2 <- .p3d_dalles_couvrant(d, 849990, 6689238, 25)
  expect_setequal(basename(r2), noms[1:2])
  expect_length(.p3d_dalles_couvrant(d, 700000, 6000000, 25), 0)
})

test_that("le binaire du nuage relit ce que ecrit R (contrat avec la page)", {
  nuage <- .p3d_nuage_local(c(10, 11), c(20, 18), c(300, 312.5), c(2, 5), c(10, 20, 300))
  f <- withr::local_tempfile(fileext = ".bin")
  .p3d_ecrire_bin(nuage, f)
  expect_equal(file.size(f), 4 + 13 * 2)
  con <- file(f, "rb"); on.exit(close(con))
  n <- readBin(con, "integer", 1, size = 4, endian = "little")
  xyz <- readBin(con, "numeric", 6, size = 4, endian = "little")
  cl <- readBin(con, "integer", 2, size = 1, signed = FALSE)
  expect_equal(n, 2L)
  expect_equal(xyz, c(0, 0, 0, 1, -2, 12.5))
  expect_equal(cl, c(2L, 5L))
})

test_that(".p3d_arbres ne garde que la placette et ne fabrique pas de hauteur", {
  a <- sf::st_sf(
    plot_id = c("P067", "P067", "P010"), tree_id = c("1", "2", "3"),
    dbh_cm = c(24, 9, 30), h_m = c(NA, 12, 20), h_source = c("aucune", "mesuree", "mnh"),
    espece = c(NA, "chene", NA), azimut = c(10, 20, 30), distance_m = c(1, 2, 3),
    geometry = sf::st_sfc(sf::st_point(c(849663, 6689240)), sf::st_point(c(849661, 6689234)),
                          sf::st_point(c(1, 1)), crs = 2154))
  r <- .p3d_arbres(a, "P067")
  expect_equal(nrow(r), 2L)
  expect_true(is.na(r$h_m[1]))
  expect_equal(r$h_source, c("aucune", "mesuree"))
  expect_equal(r$espece[1], "")
  expect_equal(nrow(.p3d_arbres(NULL, "P067")), 0L)
})

test_that(".p3d_libelles dit l'imprecision et la derive (fr et en)", {
  fr <- .p3d_libelles(get_i18n("fr"), "P067", 3.79, 7.7)
  expect_match(fr$bandeau_position, "impr\u00e9cise")
  expect_match(fr$bandeau_position, "3,79")
  expect_match(fr$bandeau_position, "7,7")
  expect_match(fr$bandeau_role, "ne valide pas")
  en <- .p3d_libelles(get_i18n("en"), "P067", 3.79, NA)
  expect_match(en$bandeau_position, "imprecise")
  expect_false(grepl("drift", en$bandeau_position))
})

test_that("la page construite est livree avec le depot", {
  racine <- testthat::test_path("..", "..", "inst", "placette3d", "dist")
  skip_if_not(dir.exists(racine), "sources R absentes (covr / paquet installe)")
  expect_true(file.exists(file.path(racine, "index.html")))
  expect_true(file.exists(file.path(racine, "placette3d.js")))
})

test_that(".p3d_exporter ecrit scene, arbres, nuage sur un mini jeu synthetique", {
  skip_if_not_installed("lidR")
  skip_if_not_installed("sf")
  d <- withr::local_tempdir()
  gpkg <- file.path(d, "inventaire_video.gpkg")
  pt <- function(x, y) sf::st_sfc(sf::st_point(c(x, y)), crs = 2154)
  sf::st_write(sf::st_sf(plot_id = "P1", rayon_m = 15, geometry = pt(849500, 6689500)),
               gpkg, "placettes", quiet = TRUE)
  sf::st_write(sf::st_sf(plot_id = "P1", qualite_gnss = "telephone", precision_h_m = 3.79,
                         date_mesure = "2026-11-20", geometry = pt(849500, 6689500)),
               gpkg, "centres_mesures", quiet = TRUE)
  sf::st_write(sf::st_sf(plot_id = "P1", tree_id = "1", dbh_cm = 20, h_m = NA_real_,
                         h_source = "aucune", espece = NA_character_, azimut = 0,
                         distance_m = 3, geometry = pt(849503, 6689500)),
               gpkg, "arbres", quiet = TRUE)
  sf::st_write(sf::st_sf(plot_id = "P1", houppier_id = 1L, h_max = 10, surface_m2 = 5,
                         x_sommet = 849500, y_sommet = 6689500,
                         geometry = sf::st_sfc(sf::st_buffer(sf::st_point(c(849500, 6689500)), 2), crs = 2154)),
               gpkg, "houppiers", quiet = TRUE)
  # nuage synthetique : sol (classe 2) + points de canopee
  set.seed(1)
  n <- 400
  data <- data.frame(X = 849500 + stats::runif(n, -20, 20), Y = 6689500 + stats::runif(n, -20, 20),
                     Z = 300 + stats::runif(n, 0, 20),
                     Classification = rep(c(2L, 5L), length.out = n))
  data$Z[data$Classification == 2L] <- 300
  dn <- file.path(d, "nuage"); dir.create(dn)
  data[c("X", "Y", "Z")] <- lapply(data[c("X", "Y", "Z")], round, 2)
  rlas::write.las(file.path(dn, "LHD_FXX_0849_6690_PTS_LAMB93_IGN69.laz"),
                  rlas::header_create(data.frame(X = round(data$X, 2), Y = round(data$Y, 2), Z = round(data$Z, 2))), data)
  r <- file.path(d, "r.tif")
  terra::writeRaster(terra::rast(nrows = 2, ncols = 2, xmin = 849475, xmax = 849525,
                                 ymin = 6689475, ymax = 6689525, crs = "EPSG:2154", vals = 300), r)
  s <- .p3d_exporter(gpkg, "P1", dn, r, r, file.path(d, "out"), ecart_serveur_m = 7.7,
                     libelles = list(bandeau_role = "x"))
  expect_equal(s$crs, "EPSG:2154")
  expect_equal(s$rayon_decoupe_m, 25)
  expect_equal(s$precision_c0_m, 3.79)
  expect_equal(s$n_arbres, 1L)
  expect_gt(s$n_points, 100)
  for (f in c("scene.json", "arbres.json", "nuage.bin", "nuage.laz", "houppiers.geojson", "mnt.tif", "mnh.tif")) {
    expect_true(file.exists(file.path(d, "out", f)), info = f)
  }
  expect_equal(file.size(file.path(d, "out", "nuage.bin")), 4 + 13 * s$n_points)
  expect_error(.p3d_exporter(gpkg, "ABSENTE", dn, r, r, file.path(d, "o2")), "absente")
})
