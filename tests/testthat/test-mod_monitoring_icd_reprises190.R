# Mission 190 : reprises de la relecture de la 186 (ICD, listes de zones).

test_that("selection de zone gardee quand seule la langue change", {
  ch <- c("Surface totale" = "1", "Surface mixte" = "2")
  # Memes ids, valeur courante valide : on la garde.
  expect_equal(nemetonshiny:::.selection_conservee(TRUE, "2", ch, "1"), "2")
  # Ids differents (autre projet, nouvelle zone) : defaut.
  expect_equal(nemetonshiny:::.selection_conservee(FALSE, "2", ch, "1"), "1")
  # Valeur courante absente ou vide : defaut.
  expect_equal(nemetonshiny:::.selection_conservee(TRUE, "9", ch, "1"), "1")
  expect_equal(nemetonshiny:::.selection_conservee(TRUE, NULL, ch, "1"), "1")
  expect_equal(nemetonshiny:::.selection_conservee(TRUE, "", ch, "1"), "1")
})

test_that("l'observateur des listes isole la selection et suit les ids", {
  skip_if_not(file.exists("../../R/mod_monitoring.R"))
  src <- paste(readLines("../../R/mod_monitoring.R", warn = FALSE), collapse = "\n")
  expect_match(src, "shiny::isolate(input[[id]])", fixed = TRUE)
  expect_match(src, "shiny::isolate(input$zone_icd)", fixed = TRUE)
  expect_match(src, "shiny::isolate(zone_listes_ids())", fixed = TRUE)
})

test_that("le plan de validation ICD suit la strate choisie, le calcul reste sur _tot", {
  skip_if_not(file.exists("../../R/mod_monitoring.R"))
  src <- paste(readLines("../../R/mod_monitoring.R", warn = FALSE), collapse = "\n")
  i <- regexpr("mod_validation_sampling_server(\n      \"validation_sampling_icd\"", src, fixed = TRUE)
  expect_gt(i, 0)
  bloc <- substr(src, i, i + 700L)
  expect_match(bloc, "zone_id_r    = shiny::reactive(input$zone_icd)", fixed = TRUE)
  expect_match(bloc, "run_zone_id_r = shiny::reactive(icd_zone_id())", fixed = TRUE)
})

test_that("strate sans pixel ICD : etat dedie, pas de raster tout NA", {
  r <- terra::rast(nrows = 4, ncols = 4, xmin = 0, xmax = 4, ymin = 0, ymax = 4,
                   crs = "EPSG:2154", vals = 1)
  aoi <- sf::st_sf(geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0)))),
    crs = 2154))
  vide <- r; vide[] <- NA
  attr(vide, "n_pixels_icd") <- 0L
  plein <- r; attr(plein, "n_pixels_icd") <- 3L
  expect_true(nemetonshiny:::.icd_strate_sans_pixel(vide, aoi))
  expect_false(nemetonshiny:::.icd_strate_sans_pixel(plein, aoi))
  expect_false(nemetonshiny:::.icd_strate_sans_pixel(vide, NULL))   # pas de decoupe
  expect_false(nemetonshiny:::.icd_strate_sans_pixel(NULL, aoi))
  # Le decoupage reel donne bien 0 pixel quand la strate est hors des donnees.
  hors <- sf::st_sf(geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(10, 10), c(11, 10), c(11, 11), c(10, 11), c(10, 10)))),
    crs = 2154))
  cl <- nemetonshiny:::.icd_clip_strate(r, hors)
  expect_true(nemetonshiny:::.icd_strate_sans_pixel(cl, hors))
})

test_that("un clic hors de la strate est reconnu comme tel", {
  # Carre d'environ 1 km autour de (5 E, 45 N) en Lambert-93.
  centre <- sf::st_transform(sf::st_sfc(sf::st_point(c(5, 45)), crs = 4326), 2154)
  cc <- sf::st_coordinates(centre)
  aoi <- sf::st_sf(geometry = sf::st_sfc(sf::st_polygon(list(rbind(
    cc + c(-500, -500), cc + c(500, -500), cc + c(500, 500), cc + c(-500, 500),
    cc + c(-500, -500)))), crs = 2154))
  expect_true(nemetonshiny:::.icd_point_dans_strate(aoi, 5, 45))
  expect_false(nemetonshiny:::.icd_point_dans_strate(aoi, 5.5, 45))
  expect_true(nemetonshiny:::.icd_point_dans_strate(NULL, 5.5, 45))
})

test_that("nouvelles cles i18n ICD FR/EN presentes", {
  for (k in c("icd_cmp_surface_totale", "icd_strate_sans_pixel_titre",
              "icd_strate_sans_pixel_corps", "icd_clic_hors_strate")) {
    for (l in c("fr", "en")) {
      v <- get_i18n(l)$t(k)
      expect_true(nzchar(v) && v != k, info = paste(k, l))
    }
  }
})
