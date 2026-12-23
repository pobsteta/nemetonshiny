# Mission 100 : versions installees dans la fenetre d'aide.

test_that("versions : deux chaines egales a packageVersion()", {
  v <- .versions_paquets()
  expect_identical(
    unname(v[["nemetonshiny"]]),
    as.character(utils::packageVersion("nemetonshiny"))
  )
  expect_identical(
    unname(v[["nemeton"]]),
    as.character(utils::packageVersion("nemeton"))
  )
  expect_true(all(nzchar(v)))
})

test_that("versions : un paquet introuvable donne NA sans erreur", {
  testthat::local_mocked_bindings(
    packageVersion = function(pkg, ...) {
      if (identical(pkg, "nemeton")) stop("introuvable")
      base::as.package_version("1.2.3")
    },
    .package = "utils"
  )
  v <- expect_no_error(.versions_paquets())
  expect_true(is.na(v[["nemeton"]]))
  expect_identical(unname(v[["nemetonshiny"]]), "1.2.3")
})

test_that("aide : la ligne contient les deux versions, 'inconnue' si NA", {
  for (lang in c("fr", "en")) {
    i18n <- get_i18n(lang)
    html <- as.character(.aide_versions_tag(
      i18n, c(nemetonshiny = "9.8.7", nemeton = "6.5.4")
    ))
    expect_match(html, "9.8.7", fixed = TRUE)
    expect_match(html, "6.5.4", fixed = TRUE)
    expect_match(html, "text-muted", fixed = TRUE)
    html_na <- as.character(.aide_versions_tag(
      i18n, c(nemetonshiny = "9.8.7", nemeton = NA_character_)
    ))
    expect_match(html_na, i18n$t("version_unknown"), fixed = TRUE)
    expect_false(grepl("NA", html_na, fixed = TRUE))
  }
})

test_that("aide : app_server appelle le helper dans la fenetre d'aide", {
  f <- file.path(chemin_source("R"), "app_server.R")
  skip_sans_sources(f)
  expect_match(paste(readLines(f, warn = FALSE), collapse = "\n"),
               ".aide_versions_tag(", fixed = TRUE)
})
