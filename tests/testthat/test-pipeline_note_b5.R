test_that("sans nuage (skipped_no_lidar), la note B5 est donnee", {
  d <- data.frame(x = 1:2, .b5_status = c("skipped_no_lidar", "skipped_no_lidar"))
  expect_identical(nemetonshiny:::.pipeline_note_b5(d), "pipeline_b5_sans_nuage")
})

test_that("avec nuage (calculated), pas de note", {
  d <- data.frame(x = 1:2, .b5_status = c("calculated", "calculated"))
  expect_null(nemetonshiny:::.pipeline_note_b5(d))
})

test_that("sans colonne ni donnees, pas de note", {
  expect_null(nemetonshiny:::.pipeline_note_b5(data.frame(x = 1)))
  expect_null(nemetonshiny:::.pipeline_note_b5(NULL))
})

test_that("le message existe en fr et en", {
  expect_equal(nemetonshiny:::get_i18n("fr")$t("pipeline_b5_sans_nuage"),
               "B5 non calculable : pas de nuage de points")
  expect_equal(nemetonshiny:::get_i18n("en")$t("pipeline_b5_sans_nuage"),
               "B5 not computable: no point cloud")
})

test_that("la liste de la mission 220 ne bouge pas : B5 reste annonce", {
  expect_true("indicateur_b5_stratification" %in%
                nemetonshiny:::list_available_indicators(NULL))
})
