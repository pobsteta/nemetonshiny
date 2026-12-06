# Mission 186 - ICD : affichage par strate (calcul toujours sur `_tot`) et
# bouton plein ecran de la fenetre des graphiques d'un pixel.

.carte_icd_186 <- function() {
  r <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 10, ymin = 0,
                   ymax = 10, crs = "EPSG:2154")
  terra::values(r) <- 3
  r[1:10, 1] <- NA            # colonne 1 : zone sans ICD
  attr(r, "annee") <- 2025L
  attr(r, "a_date") <- FALSE
  attr(r, "provisoire") <- NA_integer_
  attr(r, "n_pixels_zone") <- 100L
  attr(r, "n_pixels_icd") <- 90L
  attr(r, "n_pixels_sans_icd") <- 10L
  r
}

.strate_186 <- function(xmax) {
  sf::st_sf(geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(0, 0), c(xmax, 0), c(xmax, 10), c(0, 10), c(0, 0)))),
    crs = 2154))
}

test_that("strate = zone du calcul (aoi NULL) : carte et comptes inchanges", {
  skip_if_not_installed("terra"); skip_if_not_installed("sf")
  r <- .carte_icd_186()
  expect_identical(nemetonshiny:::.icd_clip_strate(r, NULL), r)
  expect_null(nemetonshiny:::.icd_clip_strate(NULL, .strate_186(5)))
})

test_that("strate != _tot : raster decoupe et comptes de la strate", {
  skip_if_not_installed("terra"); skip_if_not_installed("sf")
  r <- .carte_icd_186()
  out <- nemetonshiny:::.icd_clip_strate(r, .strate_186(5))   # 5 colonnes = 50 pixels
  expect_equal(attr(out, "n_pixels_zone"), 50L)
  expect_equal(attr(out, "n_pixels_icd"), 40L)        # colonne 1 sans ICD
  expect_equal(attr(out, "n_pixels_sans_icd"), 10L)
  expect_equal(attr(out, "annee"), 2025L)
  # hors strate : plus de valeur
  expect_true(all(is.na(terra::values(out)[terra::cellFromRowCol(out, 1:10, 8)])))
  # la carte `_tot` n'est pas modifiee
  expect_equal(attr(r, "n_pixels_zone"), 100L)
})

test_that("le bouton plein ecran est sur la fenetre des graphiques d'un pixel", {
  skip_if_not_installed("plotly"); skip_if_not_installed("bsicons")
  i18n <- nemetonshiny:::get_i18n("fr")
  m <- nemetonshiny:::.icd_modal_pixel("Pixel", c("ligne"), NULL,
                                       shiny::NS("icd"), i18n)
  html <- as.character(m)
  expect_true(grepl("icd-plein-ecran", html, fixed = TRUE))
  expect_true(grepl("modal-fullscreen", html, fixed = TRUE))
  expect_true(grepl("dispatchEvent(new Event('resize'))", html, fixed = TRUE) ||
              grepl("dispatchEvent(new Event(&#39;resize&#39;))", html, fixed = TRUE))
  expect_true(grepl("arrows-fullscreen", html, fixed = TRUE))
  expect_true(grepl("Plein écran", html, fixed = TRUE))
  # regle CSS : les deux graphiques s'agrandissent
  expect_equal(lengths(regmatches(html, gregexpr("icd-pixel-g\"", html))), 2L)
  expect_true(grepl(".modal-fullscreen .icd-pixel-g", html, fixed = TRUE))
})

test_that("libelle plein ecran traduit FR et EN", {
  for (l in c("fr", "en")) {
    expect_false(identical(nemetonshiny:::get_i18n(l)$t("icd_pixel_plein_ecran"),
                           "icd_pixel_plein_ecran"))
  }
})
