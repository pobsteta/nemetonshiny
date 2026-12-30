test_that("SUFOSAT reste la source des coupes par defaut", {
  expect_equal(project_coupes_source(NULL), "sufosat")
  expect_equal(project_coupes_source(list(coupes_source = "autre")), "sufosat")
  expect_equal(project_coupes_source(list(coupes_source = "nemetonsar")), "nemetonsar")
})

test_that("le temoin garde la source des coupes et l'oublie avant un nouveau calcul", {
  withr::with_tempdir({
    rd <- file.path(getwd(), "icd")
    .icd_ecrire_temoin(rd, 1L, nemeton::icd_poids_defaut(), 2024:2025, 2025,
                       coupes_retirees = TRUE, source_coupes = "nemetonsar")
    expect_equal(icd_source_coupes(rd, 1L), "nemetonsar")
    .icd_oublier_coupes(rd, 1L)
    expect_true(is.na(icd_source_coupes(rd, 1L)))
    expect_true(is.na(icd_coupes_retirees(rd, 1L)))
  })
})

test_that("Evenements : un ICD aux coupes nemetonsar n'est pas ecarte", {
  withr::with_tempdir({
    zone <- file.path(getwd(), "zone")
    dir.create(file.path(zone, "annuel"), recursive = TRUE)
    icd <- file.path(zone, "annuel", "2025.tif")
    file.create(icd)
    temoin <- function(src) jsonlite::write_json(
      list(coupes_retirees = TRUE, source_coupes = src),
      file.path(zone, "app_icd.json"), auto_unbox = TRUE)
    temoin("nemetonsar")
    Sys.setFileTime(icd, Sys.time() - 60)
    expect_false(.evt_icd_sufosat(icd, getwd(), list()))
    temoin("sufosat")
    expect_true(.evt_icd_sufosat(icd, getwd(), list()))
  })
})

test_that("un echec nemetonsar est dit, sans repli sur SUFOSAT", {
  testthat::local_mocked_bindings(
    .evt_paquets_manquants = function(...) NULL,
    .evt_radar = function(...) stop("panne ?sig=secret"))
  err <- tryCatch(.coupes_nemetonsar_dates(tempdir(), NULL),
                  error = conditionMessage)
  expect_match(err, "nemetonsar en")
  expect_false(grepl("secret", err))
})
