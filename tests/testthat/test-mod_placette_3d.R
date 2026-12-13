test_that("l'onglet Placette en 3D a ses textes fr et en", {
  for (k in c("tab_terrain_3d", "p3d_intro", "p3d_preparer", "p3d_bandeau_role", "p3d_erreur")) {
    expect_true(nzchar(get_i18n("fr")$t(k)), info = k)
    expect_true(nzchar(get_i18n("en")$t(k)), info = k)
  }
})

test_that("mod_placette_3d_ui rend le formulaire", {
  html <- as.character(mod_placette_3d_ui("x"))
  expect_match(html, "x-gpkg")
  expect_match(html, "x-preparer")
  expect_match(html, "btn-primary")
})

test_that("sans projet ouvert, la preparation previent au lieu de planter", {
  d <- withr::local_tempdir()
  gpkg <- file.path(d, "iv.gpkg")
  sf::st_write(sf::st_sf(plot_id = "P1", rayon_m = 15,
                         geometry = sf::st_sfc(sf::st_point(c(1, 1)), crs = 2154)),
               gpkg, "placettes", quiet = TRUE)
  expect_equal(.p3d_placettes_ids(gpkg), "P1")
  app_state <- shiny::reactiveValues(current_project = NULL)
  shiny::testServer(mod_placette_3d_server, args = list(app_state = app_state), {
    session$setInputs(gpkg = gpkg)
    session$setInputs(placette = "P1")
    expect_no_error(session$setInputs(preparer = 1))
  })
})
