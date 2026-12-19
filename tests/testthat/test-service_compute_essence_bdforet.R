# Mission 286 : l'essence BD Foret survit a l'enregistrement du projet.

test_that("l'essence et l'age des parcelles passent dans les resultats repris du parquet", {
  parcels <- data.frame(id = 1:3, species = c("QUPE", NA, "FASY"),
                        age = c(80, NA, 60))
  repris <- data.frame(id = 1:3, indicateur_c1_biomasse = c(1, 2, 3))
  out <- .reporter_enrichissement_bdforet(repris, parcels)
  expect_equal(out$species, parcels$species)
  expect_equal(out$age, parcels$age)
  expect_equal(p4_prix_essences_projet(list(indicators_sf = out)),
               c("FASY", "QUPE"))
})

test_that("une colonne deja presente n'est jamais ecrasee", {
  parcels <- data.frame(id = 1:2, species = c("QUPE", "FASY"))
  res <- data.frame(id = 1:2, species = c("PIAB", "PIAB"))
  expect_equal(.reporter_enrichissement_bdforet(res, parcels)$species,
               c("PIAB", "PIAB"))
})

test_that("sans essence sur les parcelles ou lignes differentes : inchange", {
  res <- data.frame(id = 1:2)
  expect_identical(.reporter_enrichissement_bdforet(res, data.frame(id = 1:2)), res)
  expect_identical(
    .reporter_enrichissement_bdforet(res, data.frame(id = 1:3, species = "a")), res)
})

test_that("round-trip parquet : species reste lisible par la fenetre des prix", {
  skip_if_not_installed("arrow")
  parcels <- data.frame(id = 1:2, species = c("QUPE", "FASY"), age = c(50, 70))
  res <- .reporter_enrichissement_bdforet(
    data.frame(id = 1:2, indicateur_p1_volume = c(10, 20)), parcels)
  f <- withr::local_tempfile(fileext = ".parquet")
  arrow::write_parquet(res, f)
  lu <- as.data.frame(arrow::read_parquet(f))
  expect_equal(p4_prix_essences_projet(list(indicators_sf = lu)), c("FASY", "QUPE"))
})

test_that("les codes de la BD Foret ont un prix de reference (ou restent vides)", {
  skip_if_not_installed("nemeton")
  codes <- nemeton:::map_essence_to_species(
    c("Ch\u00eane sessile", "H\u00eatre", "Sapin pectin\u00e9", "Douglas", "Pin sylvestre"))
  ref <- .p4_prix_ref_codes()
  expect_true(all(codes %in% ref$code_p4))
})

test_that("le message dit quoi relancer", {
  i18n <- get_i18n("fr")
  expect_match(i18n$t("p4_prix_aucune_essence"), "recalcul complet")
  expect_false(grepl("calculez d'abord", i18n$t("p4_prix_aucune_essence")))
})

# --- Par compute_all_indicators() : le vrai chemin du defaut -----------------

.m286_parcelles <- function() {
  g <- sf::st_sfc(
    sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0)))),
    sf::st_polygon(list(rbind(c(2, 0), c(3, 0), c(3, 1), c(2, 1), c(2, 0)))),
    crs = 4326)
  sf::st_sf(ug_id = c("a", "b"), geometry = g)
}

.m286_lancer <- function(racine, reprendre, avec_existant) {
  skip_if_not_installed("arrow")
  dir.create(file.path(racine, "data"), recursive = TRUE, showWarnings = FALSE)
  if (avec_existant) {
    # Resultats d'un calcul precedent : sans species / age
    arrow::write_parquet(
      data.frame(ug_id = c("a", "b"), indicateur_c1_biomasse = c(5, 6),
                 geometry_wkt = c("POLYGON ((0 0, 1 0, 1 1, 0 1, 0 0))",
                                  "POLYGON ((2 0, 3 0, 3 1, 2 1, 2 0))")),
      file.path(racine, "data", "indicators.parquet"))
  }
  local_mocked_bindings(
    get_project_path = function(project_id) racine,
    resolve_vector_layer = function(layers, nom) .m286_parcelles(),
    compute_single_indicator = function(ind, units, layers) c(1, 2),
    .package = "nemetonshiny")
  local_mocked_bindings(
    enrich_parcels_bdforet = function(parcels, bdforet_sf) {
      data.frame(species = c("QUPE", "FASY"), age = c(80, 60), density = NA_real_)
    },
    .package = "nemeton")
  suppressWarnings(suppressMessages(compute_all_indicators(
    parcels = .m286_parcelles(), layers = list(),
    indicators = c("indicateur_c1_biomasse", "indicateur_p1_volume"),
    project_id = "m286", reprendre = reprendre)))
  as.data.frame(arrow::read_parquet(file.path(racine, "data", "indicators.parquet")))
}

test_that("premier calcul : species/age BD Foret sont dans indicators.parquet", {
  racine <- withr::local_tempdir()
  lu <- .m286_lancer(racine, reprendre = FALSE, avec_existant = FALSE)
  expect_equal(lu$species, c("QUPE", "FASY"))
  expect_equal(lu$age, c(80, 60))
  expect_equal(p4_prix_essences_projet(list(indicators_sf = lu)), c("FASY", "QUPE"))
})

test_that("reprise depuis le parquet : species/age sont aussi enregistres", {
  racine <- withr::local_tempdir()
  lu <- .m286_lancer(racine, reprendre = TRUE, avec_existant = TRUE)
  expect_equal(lu$species, c("QUPE", "FASY"))
  expect_equal(lu$age, c(80, 60))
})

test_that("le message sans essence nomme le chemin reel, libelles existants", {
  for (lg in c("fr", "en")) {
    i18n <- get_i18n(lg)
    m <- .p4_prix_message_sans_essence(i18n)
    expect_match(m, i18n$t("pipeline_button"), fixed = TRUE)
    expect_match(m, i18n$t("pipeline_forcer"), fixed = TRUE)
    # Les deux cles existent vraiment (pas de repli sur la cle brute)
    expect_false(identical(i18n$t("pipeline_button"), "pipeline_button"))
    expect_false(identical(i18n$t("pipeline_forcer"), "pipeline_forcer"))
  }
  # Le bouton nomme est bien celui de l'UI reelle du pipeline
  withr::local_options(nemeton.language = NULL)
  html <- as.character(mod_pipeline_ui("x"))
  expect_match(html, get_i18n("fr")$t("pipeline_button"), fixed = TRUE)
})
