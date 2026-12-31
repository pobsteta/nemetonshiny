# Mission 431 : T3 et l'ICD a refaire quand nemetonsar change de version.
.v431 <- function(v, env = parent.frame()) {
  testthat::local_mocked_bindings(.evt_version = function(p) v, .env = env)
}
.col431 <- "indicateur_t3_coupes_rases"
.res431 <- function(version = NULL, source = "nemetonsar") {
  r <- data.frame(x = 1, .t3_source = source)
  r[[".t3_version"]] <- version
  r
}

test_that("T3 : version changee ou absente a refaire, inchangee et SUFOSAT non", {
  .v431("2.0")
  expect_equal(.coupes_stale(.res431("1.0"), .col431, list()), .col431)
  expect_equal(.coupes_stale(.res431(), .col431, list()), .col431)
  expect_length(.coupes_stale(.res431("2.0"), .col431, list()), 0L)
  expect_length(.coupes_stale(.res431(source = "sufosat"), .col431,
                              list(coupes_source = "sufosat")), 0L)
})

test_that("T3 : « a refaire » disparait apres un calcul reussi", {
  .v431("2.0")
  r <- .coupes_noter_t3(.res431("1.0"), "nemetonsar", list(feux = "a"))
  expect_equal(r$.t3_version, "2.0")
  expect_length(.coupes_stale(r, .col431, list()), 0L)
  expect_null(.coupes_noter_t3(r, NULL, NULL)$.t3_version)
})

test_that("banniere T3 : dit « dates de coupe ameliorees »", {
  .v431("2.0")
  i18n <- get_i18n("fr")
  html <- function(v) as.character(t3_source_banner(
    cbind(.res431(v), indicateur_t3_coupes_rases = 1), .col431, i18n, list()))
  msg <- i18n$t("coupes_dates_ameliorees")
  expect_match(paste(html("1.0"), collapse = ""), msg, fixed = TRUE)
  expect_false(grepl(msg, paste(html("2.0"), collapse = ""), fixed = TRUE))
})

test_that("ICD : temoin signale la version changee ou absente", {
  .v431("2.0")
  dir <- withr::local_tempdir()
  notes <- function(v, meta = list()) {
    testthat::local_mocked_bindings(.icd_lire_temoin = function(...)
      list(source_coupes = "nemetonsar", version_coupes = v))
    .icd_notes_coupes(dir, 1L, meta)
  }
  expect_true("coupes_dates_ameliorees" %in% notes("1.0"))
  expect_true("coupes_dates_ameliorees" %in% notes(NULL))
  expect_false("coupes_dates_ameliorees" %in% notes("2.0"))
  expect_false("coupes_dates_ameliorees" %in%
                 notes("1.0", list(coupes_source = "sufosat")))
})

test_that("cles d'etape : la version de nemetonsar les change", {
  dir <- withr::local_tempdir()
  testthat::local_mocked_bindings(.coupes_feux_cle = function(...) "f",
                                  .etape_cle_amont = function(...) "k",
                                  .etape_cle = function(entrees, amont = list())
                                    rlang::hash(list(entrees, amont)))
  cles <- function(v, meta = list()) {
    .v431(v)
    list(
      ind = .cle_etape_indicateurs(dir, meta),
      icd = .cle_etape_sante_icd(
        dir, sf::st_sfc(sf::st_point(c(1, 1)), crs = 4326), 1L, NULL, NULL,
        if (project_coupes_source(meta) == "nemetonsar")
          .icd_cle_coupes(dir, NULL, meta),
        as.Date("2026-01-01"), NULL))
  }
  a <- cles("1.0"); b <- cles("2.0")
  expect_type(a$ind, "character")
  expect_type(a$icd, "character")
  expect_false(identical(a$ind, b$ind))
  expect_false(identical(a$icd, b$icd))
  expect_identical(cles("1.0"), a)
  s <- list(coupes_source = "sufosat")
  expect_identical(cles("1.0", s), cles("2.0", s))
})
