# Mission 423 : la liste " Essence a tester " de reGeneration.

.m423_square <- function(x0, x1) {
  sf::st_polygon(list(rbind(c(x0, 0), c(x1, 0), c(x1, 100), c(x0, 100), c(x0, 0)) +
                        matrix(c(850000, 6700000), 5, 2, byrow = TRUE)))
}

# Projet invente : une UGF, couverte a 70 % de hetraie et 30 % de chenaie.
.m423_project <- function(path = withr::local_tempdir(.local_envir = parent.frame())) {
  dir.create(file.path(path, "cache", "layers"), recursive = TRUE)
  bd <- sf::st_sf(code_tfv = c("FF1-09-09", "FF1G01-01"),
    geometry = sf::st_sfc(.m423_square(0, 70), .m423_square(70, 100), crs = 2154))
  sf::st_write(bd, file.path(path, "cache", "layers", "bdforet.gpkg"), quiet = TRUE)
  units <- sf::st_sf(ug_id = "u1",
    geometry = sf::st_sfc(.m423_square(0, 100), crs = 2154))
  list(id = "p1", path = path, indicators_sf = units)
}

test_that("les textes de la mission existent en francais et en anglais", {
  fr <- get_i18n("fr")
  en <- get_i18n("en")
  expect_equal(fr$t("regen_species_target"), "Essence \u00e0 tester")
  expect_equal(en$t("regen_species_target"), "Species to test")
  expect_equal(fr$t("regen_species_generic"), "Sans essence pr\u00e9cise (d\u00e9faut)")
  cles <- paste0("regen_species_aide_", c("usage", "sans", "avec", "carte", "exclu"))
  for (k in c(cles, paste0(cles, "_titre"), "t3_coupes_source", "regen_map_legend_fixe")) {
    for (i18n in list(fr, en)) expect_false(identical(i18n$t(k), k), info = k)
  }
  expect_match(fr$t("regen_species_aide_usage"), "ne conseille pas d'essence")
  expect_match(fr$t("regen_species_aide_carte"), "de 0 \u00e0 100")
  expect_match(fr$t("regen_species_aide_avec"), "toutes les UGF du projet")
})

test_that("l'interface porte le titre, l'aide en paragraphes et la legende fixe", {
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"), .package = "nemetonshiny")
  html <- as.character(mod_regeneration_ui("r"))
  i18n <- get_i18n("fr")
  expect_match(html, "Essence \u00e0 tester", fixed = TRUE)
  expect_no_match(html, "(option)", fixed = TRUE)
  expect_match(html, i18n$t("regen_species_aide_exclu"), fixed = TRUE)
  expect_match(html, "les cartes se comparent d", fixed = TRUE)
  aide <- .regen_species_help(i18n)
  expect_equal(length(aide$children[[1]]), 5L)
  # le defilement est porte par l'aide, pas par toutes les bulles popover-lg.
  expect_match(aide$attribs$style, "overflow-y: auto", fixed = TRUE)
  css <- paste(readLines(system.file("app/www/css/custom.css", package = "nemetonshiny")), collapse = "\n")
  expect_no_match(css, "popover-lg[^{}]*\\{[^}]*(max-height|overflow)")
})

test_that("un meme indice a la meme couleur quels que soient l'essence et le projet", {
  couleurs <- function(vals, col = "indice_priorite_regen") {
    proj <- .m423_project()
    units <- proj$indicators_sf[rep(1, length(vals)), ]
    units$ug_id <- paste0("u", seq_along(vals))
    proj$indicators_sf <- units
    vu <- new.env()
    testthat::local_mocked_bindings(
      get_app_options = function() list(language = "fr"),
      load_regeneration_precomputed = function(pp) list(),
      regeneration_species_choices = function(...) NULL,
      .package = "nemetonshiny")
    testthat::local_mocked_bindings(
      addPolygons = function(map, ..., fillColor = NULL) {
        if (length(fillColor) == length(vals)) vu$fill <- fillColor
        map
      },
      addLegend = function(map, ..., values) { vu$values <- values; map },
      .package = "leaflet")
    shiny::testServer(mod_regeneration_server,
      args = list(app_state = shiny::reactiveValues(current_project = proj)), {
        # premier flush : la restauration du cache passe avant le resultat.
        session$setInputs(map_layer = col)
        res <- units
        res[[col]] <- vals
        rv$result <- res
        session$flushReact()
      })
    list(fill = vu$fill, values = vu$values)
  }
  a <- couleurs(c(40, 55))
  expect_length(a$fill, 2L)
  b <- couleurs(c(10, 40, 95))
  expect_equal(a$fill[1], b$fill[2])
  expect_equal(a$values, c(0, 100))
  expect_equal(b$values, c(0, 100))
  # les autres couches restent relatives aux unites affichees (observateur).
  expect_equal(couleurs(c(3, 8), "njstress")$values, c(3, 8))
})

test_that("le code BD Foret dominant est apporte aux UGF", {
  proj <- .m423_project()
  u <- regen_units_bdforet(proj$indicators_sf, proj$path)
  expect_equal(u$code_tfv, "FF1-09-09")
  vide <- regen_units_bdforet(proj$indicators_sf, withr::local_tempdir())
  expect_false("code_tfv" %in% names(vide))
})

test_that("la liste recoit les UGF avec leur code et nomme le groupe sans dire present", {
  proj <- .m423_project()
  vu <- new.env()
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    load_regeneration_precomputed = function(pp) list(),
    regeneration_species_choices = function(units = NULL, lang = "fr") {
      vu$units <- units
      data.frame(code = c("a", "b"), label = c("A", "B"),
                 groupe = c("present", "adaptation"))
    },
    .package = "nemetonshiny")
  testthat::local_mocked_bindings(
    updateSelectizeInput = function(session, inputId, ..., choices = NULL) {
      vu$choices <- choices
    },
    .package = "shiny")
  shiny::testServer(mod_regeneration_server,
    args = list(app_state = shiny::reactiveValues(current_project = proj)), {
      session$setInputs(map_layer = "indice_priorite_regen")
    })
  expect_equal(vu$units$code_tfv, "FF1-09-09")
  expect_true("M\u00eame groupe que les peuplements en place" %in% names(vu$choices))
})

test_that("sous la carte de T3, la source des coupes est dite sans 'retirees'", {
  b <- as.character(t3_source_banner(data.frame(.t3_source = "sufosat"),
    "indicateur_t3_coupes_rases", get_i18n("fr")))
  expect_match(b, "Source des coupes : SUFOSAT", fixed = TRUE)
  expect_no_match(b, "retir")
  expect_match(get_i18n("fr")$t("icd_coupes_source"), "retir")
})
