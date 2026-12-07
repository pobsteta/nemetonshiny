# Mission 198 : robustesse de l'import du sommier

.fabrique_zip198 <- function(dir, contenu = list(datapackage.json = "{}", flux.csv = "id_flux\n")) {
  src <- file.path(dir, "src")
  dir.create(src, showWarnings = FALSE)
  for (n in names(contenu)) {
    f <- file.path(src, n)
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    writeLines(contenu[[n]], f)
  }
  zip <- file.path(dir, "paquet.zip")
  old <- setwd(src); on.exit(setwd(old))
  utils::zip(zip, list.files(".", recursive = TRUE, all.files = TRUE), flags = "-q")
  zip
}

.coeur198 <- function(nom) {
  function(chemin) {
    stopifnot(file.exists(file.path(chemin, "datapackage.json")))
    list()
  }
}

test_that("plafond de taille : refuse sans rien ecrire, option reglable", {
  withr::with_tempdir({
    projet <- list(path = file.path(getwd(), "proj")); dir.create(projet$path)
    zip <- .fabrique_zip198(getwd(), list(datapackage.json = "{}",
                                          gros.csv = strrep("a", 3 * 1024^2)))
    testthat::local_mocked_bindings(.vr_coeur = .coeur198, .package = "nemetonshiny")
    withr::local_options(nemetonshiny.sommier_max_mo = 1)
    r <- importer_paquet_flux(projet, zip)
    expect_false(isTRUE(r)); expect_equal(attr(r, "cause"), "taille")
    expect_equal(length(list.files(projet$path, all.files = TRUE, no.. = TRUE)), 0L)
    withr::local_options(nemetonshiny.sommier_max_mo = 50)
    expect_true(isTRUE(importer_paquet_flux(projet, zip)))
  })
})

test_that("avertissements du coeur recueillis, import accepte", {
  withr::with_tempdir({
    projet <- list(path = file.path(getwd(), "proj")); dir.create(projet$path)
    zip <- .fabrique_zip198(getwd())
    testthat::local_mocked_bindings(.vr_coeur = function(nom) {
      function(chemin) { warning("poste inconnu"); warning("sinistres ignores"); list() }
    }, .package = "nemetonshiny")
    r <- importer_paquet_flux(projet, zip)
    expect_true(isTRUE(r))
    expect_equal(attr(r, "avertissements"), c("poste inconnu", "sinistres ignores"))
  })
})

test_that("archive macOS : __MACOSX/ et ._* ignores, pas refuses", {
  withr::with_tempdir({
    projet <- list(path = file.path(getwd(), "proj")); dir.create(projet$path)
    zip <- .fabrique_zip198(getwd(), list(
      datapackage.json = "{}", flux.csv = "id_flux\n", "._flux.csv" = "x",
      "__MACOSX/._datapackage.json" = "x"))
    testthat::local_mocked_bindings(.vr_coeur = .coeur198, .package = "nemetonshiny")
    expect_true(isTRUE(importer_paquet_flux(projet, zip)))
    expect_equal(sort(list.files(file.path(projet$path, "sommier"), all.files = TRUE, no.. = TRUE)),
                 c("datapackage.json", "flux.csv"))
  })
})

test_that("nettoyage des restes d'import interrompu (ages seulement)", {
  withr::with_tempdir({
    projet <- list(path = getwd())
    vieux <- file.path(getwd(), ".sommier_import_vieux"); dir.create(vieux)
    neuf <- file.path(getwd(), ".sommier_import_neuf"); dir.create(neuf)
    autre <- file.path(getwd(), "sommier"); dir.create(autre)
    Sys.setFileTime(vieux, Sys.time() - 3600)
    expect_equal(nettoyer_imports_sommier(projet), 1L)
    expect_false(dir.exists(vieux)); expect_true(dir.exists(neuf)); expect_true(dir.exists(autre))
  })
})

test_that("module : import CSV garde en lecture seule, boutons desactives, cles i18n", {
  f <- file.path("..", "..", "R", "mod_valeur_risque.R")
  testthat::skip_if_not(file.exists(f), "sources R absentes")
  src <- paste(readLines(f, warn = FALSE), collapse = "\n")
  expect_match(src, "observeEvent\\(input\\$importer, \\{\\s*if \\(deny_if_readonly", perl = TRUE)
  expect_match(src, "disabled = if \\(project_is_readonly")
  for (k in c("valeur_risque_sommier_gros", "valeur_risque_sommier_avert")) {
    tr <- nemetonshiny:::TRANSLATIONS[[k]]
    expect_true(nzchar(tr$fr) && nzchar(tr$en))
  }
})
