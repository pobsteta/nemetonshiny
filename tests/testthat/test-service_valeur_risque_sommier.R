# Mission 185 : import du paquet de flux de sommieR (.zip) dans <projet>/sommier/

.fabrique_zip <- function(dir, contenu = list(datapackage.json = "{}", flux.csv = "id_flux\n"),
                          prefixe = "") {
  src <- file.path(dir, "src")
  dir.create(src, showWarnings = FALSE)
  for (n in names(contenu)) {
    f <- file.path(src, prefixe, n)
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    writeLines(contenu[[n]], f)
  }
  zip <- file.path(dir, "paquet.zip")
  old <- setwd(src); on.exit(setwd(old))
  utils::zip(zip, list.files(".", recursive = TRUE, all.files = TRUE), flags = "-q")
  zip
}

.coeur_valide <- function(ok = TRUE) {
  function(nom) {
    if (!identical(nom, "lire_paquet_flux")) return(NULL)
    function(chemin) {
      stopifnot(file.exists(file.path(chemin, "datapackage.json")))
      if (!ok) stop("paquet invalide")
      list(flux = data.frame())
    }
  }
}

test_that("sans paquet, chemin_paquet_flux est NULL (bilan masque)", {
  withr::with_tempdir({
    expect_null(chemin_paquet_flux(list(path = getwd())))
  })
})

test_that("zip valide : installe <projet>/sommier/ et chemin_paquet_flux le voit", {
  withr::with_tempdir({
    projet <- list(path = file.path(getwd(), "proj")); dir.create(projet$path)
    zip <- .fabrique_zip(getwd())
    testthat::local_mocked_bindings(.vr_coeur = .coeur_valide(TRUE), .package = "nemetonshiny")
    expect_true(importer_paquet_flux(projet, zip))
    expect_equal(chemin_paquet_flux(projet), file.path(projet$path, "sommier"))
    expect_true(file.exists(file.path(projet$path, "sommier", "flux.csv")))
    # aucun residu : ni staging ni sauvegarde
    expect_equal(list.files(projet$path, all.files = TRUE, no.. = TRUE), "sommier")
  })
})

test_that("zip avec un sous-dossier unique est accepte", {
  withr::with_tempdir({
    projet <- list(path = file.path(getwd(), "proj")); dir.create(projet$path)
    zip <- .fabrique_zip(getwd(), prefixe = "export")
    testthat::local_mocked_bindings(.vr_coeur = .coeur_valide(TRUE), .package = "nemetonshiny")
    expect_true(importer_paquet_flux(projet, zip))
    expect_false(is.null(chemin_paquet_flux(projet)))
  })
})

test_that("paquet invalide : refuse et l'ancien sommier est intact", {
  withr::with_tempdir({
    projet <- list(path = file.path(getwd(), "proj"))
    dir.create(file.path(projet$path, "sommier"), recursive = TRUE)
    writeLines("ancien", file.path(projet$path, "sommier", "datapackage.json"))
    zip <- .fabrique_zip(getwd())
    testthat::local_mocked_bindings(.vr_coeur = .coeur_valide(FALSE), .package = "nemetonshiny")
    r <- importer_paquet_flux(projet, zip)
    expect_false(isTRUE(r)); expect_identical(attr(r, "cause"), "invalide")
    expect_equal(readLines(file.path(projet$path, "sommier", "datapackage.json")), "ancien")
    expect_equal(list.files(projet$path, all.files = TRUE, no.. = TRUE), "sommier")
  })
})

test_that("paquet valide remplace l'ancien, sans sauvegarde residuelle", {
  withr::with_tempdir({
    projet <- list(path = file.path(getwd(), "proj"))
    dir.create(file.path(projet$path, "sommier"), recursive = TRUE)
    writeLines("ancien", file.path(projet$path, "sommier", "vieux.txt"))
    zip <- .fabrique_zip(getwd())
    testthat::local_mocked_bindings(.vr_coeur = .coeur_valide(TRUE), .package = "nemetonshiny")
    expect_true(importer_paquet_flux(projet, zip))
    expect_false(file.exists(file.path(projet$path, "sommier", "vieux.txt")))
    expect_equal(list.files(projet$path, all.files = TRUE, no.. = TRUE), "sommier")
  })
})

test_that("zip sans datapackage.json, fichier non zip, zip-slip : refuses sans ecrire", {
  withr::with_tempdir({
    projet <- list(path = file.path(getwd(), "proj")); dir.create(projet$path)
    testthat::local_mocked_bindings(.vr_coeur = .coeur_valide(TRUE), .package = "nemetonshiny")
    z1 <- .fabrique_zip(getwd(), contenu = list(flux.csv = "x"))
    expect_identical(attr(importer_paquet_flux(projet, z1), "cause"), "invalide")
    pas_zip <- file.path(getwd(), "pas.zip"); writeLines("texte", pas_zip)
    expect_false(isTRUE(importer_paquet_flux(projet, pas_zip)))
    # zip-slip : un nom d'entree qui remonte
    testthat::local_mocked_bindings(
      unzip = function(zipfile, list = FALSE, ...) data.frame(Name = "../evil.txt"),
      .package = "utils")
    expect_identical(attr(importer_paquet_flux(projet, z1), "cause"), "zip")
    expect_equal(list.files(projet$path, all.files = TRUE, no.. = TRUE), character(0))
    expect_false(file.exists(file.path(getwd(), "evil.txt")))
  })
})

test_that("coeur sans lire_paquet_flux : refuse, rien n'est range", {
  withr::with_tempdir({
    projet <- list(path = file.path(getwd(), "proj")); dir.create(projet$path)
    zip <- .fabrique_zip(getwd())
    testthat::local_mocked_bindings(.vr_coeur = function(nom) NULL, .package = "nemetonshiny")
    r <- importer_paquet_flux(projet, zip)
    expect_identical(attr(r, "cause"), "coeur_absent")
    expect_null(chemin_paquet_flux(projet))
  })
})

test_that("module : lecture seule bloque l'import, projet editable l'accepte", {
  withr::with_tempdir({
    projet <- list(path = file.path(getwd(), "proj")); dir.create(projet$path)
    zip <- .fabrique_zip(getwd())
    testthat::local_mocked_bindings(.vr_coeur = .coeur_valide(TRUE), .package = "nemetonshiny")
    st <- shiny::reactiveValues(current_project = projet, language = "fr", readonly = TRUE)
    shiny::testServer(mod_valeur_risque_server, args = list(app_state = st), {
      session$setInputs(fichier_sommier = list(datapackage = "x", datapath = zip, name = "p.zip"))
      session$setInputs(importer_sommier = 1)
      expect_null(chemin_paquet_flux(projet))
      expect_match(output$sommier_ro$html, "lecture seule")
      st$readonly <- FALSE
      session$setInputs(importer_sommier = 2)
      expect_false(is.null(chemin_paquet_flux(projet)))
    })
  })
})

test_that("cles i18n du sommier presentes FR/EN", {
  for (k in c("valeur_risque_sommier", "valeur_risque_sommier_aide", "valeur_risque_sommier_ok",
              "valeur_risque_sommier_ko", "valeur_risque_sommier_ecr", "valeur_risque_sommier_ro")) {
    for (l in c("fr", "en")) expect_false(identical(get_i18n(l)$t(k), k), info = paste(k, l))
  }
})
