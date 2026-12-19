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
  expect_match(i18n$t("p4_prix_aucune_essence"), "Production")
  expect_false(grepl("calculez d'abord", i18n$t("p4_prix_aucune_essence")))
})
