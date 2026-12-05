test_that("cle identique -> etape a jour, avec la date du calcul garde", {
  d <- withr::local_tempdir()
  aoi <- sf::st_sfc(sf::st_point(c(6, 46)), crs = 4326)
  cle <- nemetonshiny:::.cle_etape_desserte(aoi, "glouton", 1, list(a = 1))
  expect_type(cle, "character")
  nemetonshiny:::.etape_ecrire_cle(d, "desserte", cle)
  date <- nemetonshiny:::.etape_a_jour(d, "desserte", cle)
  expect_match(date, "^\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}$")
  # Stable : recalculer la cle donne la meme chose.
  expect_identical(cle, nemetonshiny:::.cle_etape_desserte(aoi, "glouton", 1, list(a = 1)))
})

test_that("emprise, parametre ou version changes -> relance", {
  d <- withr::local_tempdir()
  aoi <- sf::st_sfc(sf::st_point(c(6, 46)), crs = 4326)
  cle <- nemetonshiny:::.cle_etape_desserte(aoi, "glouton", 1, list(a = 1))
  nemetonshiny:::.etape_ecrire_cle(d, "desserte", cle)
  aoi2 <- sf::st_sfc(sf::st_point(c(6.1, 46)), crs = 4326)
  expect_null(nemetonshiny:::.etape_a_jour(
    d, "desserte", nemetonshiny:::.cle_etape_desserte(aoi2, "glouton", 1, list(a = 1))))
  expect_null(nemetonshiny:::.etape_a_jour(
    d, "desserte", nemetonshiny:::.cle_etape_desserte(aoi, "glouton", 1, list(a = 2))))
  expect_null(nemetonshiny:::.etape_a_jour(
    d, "desserte", nemetonshiny:::.cle_etape_desserte(aoi, "glouton", 2, list(a = 1))))
  testthat::local_mocked_bindings(
    .etape_versions_moteurs = function(...) list(foretaccess = "0.0.1", nemeton = "0.0.1"),
    .package = "nemetonshiny")
  expect_null(nemetonshiny:::.etape_a_jour(
    d, "desserte", nemetonshiny:::.cle_etape_desserte(aoi, "glouton", 1, list(a = 1))))
})

test_that("amont recalcule -> aval relance (typage apres desserte)", {
  d <- withr::local_tempdir()
  aoi <- sf::st_sfc(sf::st_point(c(6, 46)), crs = 4326)
  # Sans cle amont, la cle du typage n'est pas calculable : il recalcule.
  expect_null(nemetonshiny:::.cle_etape_typage(d, aoi, 0.3, 20, "saisi"))
  nemetonshiny:::.etape_ecrire_cle(d, "desserte", "cle-desserte-1")
  cle_t <- nemetonshiny:::.cle_etape_typage(d, aoi, 0.3, 20, "saisi")
  nemetonshiny:::.etape_ecrire_cle(d, "desserte_typage", cle_t)
  expect_false(is.null(nemetonshiny:::.etape_a_jour(d, "desserte_typage", cle_t)))
  nemetonshiny:::.etape_ecrire_cle(d, "desserte", "cle-desserte-2")
  expect_null(nemetonshiny:::.etape_a_jour(
    d, "desserte_typage", nemetonshiny:::.cle_etape_typage(d, aoi, 0.3, 20, "saisi")))
})

test_that("amont recalcule -> analyse d'accessibilite relancee seulement si reseau corrige utilise", {
  d <- withr::local_tempdir()
  aoi <- sf::st_sfc(sf::st_point(c(6, 46)), crs = 4326)
  nemetonshiny:::.etape_ecrire_cle(d, "accessibilite_correction", "c1")
  cle <- nemetonshiny:::.cle_etape_accessibilite(d, aoi, c("b", "a"), 1000, TRUE)
  cle_brut <- nemetonshiny:::.cle_etape_accessibilite(d, aoi, c("a", "b"), 1000, FALSE)
  nemetonshiny:::.etape_ecrire_cle(d, "accessibilite_correction", "c2")
  expect_false(identical(cle, nemetonshiny:::.cle_etape_accessibilite(d, aoi, c("a", "b"), 1000, TRUE)))
  expect_identical(cle_brut, nemetonshiny:::.cle_etape_accessibilite(d, aoi, c("b", "a"), 1000, FALSE))
})

test_that("Forcer, resultat absent ou cle non calculable -> relance ; echec -> pas de cle", {
  d <- withr::local_tempdir()
  nemetonshiny:::.etape_ecrire_cle(d, "x", "k")
  expect_false(is.null(nemetonshiny:::.etape_a_jour(d, "x", "k")))
  expect_null(nemetonshiny:::.etape_a_jour(d, "x", "k", forcer = TRUE))
  expect_null(nemetonshiny:::.etape_a_jour(d, "x", "k", resultat_present = FALSE))
  expect_null(nemetonshiny:::.etape_a_jour(d, "x", NULL))
  # Aucun succes enregistre : aucune cle sur disque, donc jamais " a jour ".
  expect_null(nemetonshiny:::.etape_a_jour(d, "jamais_reussie", "k"))
  # Une cle non calculable efface l'ancienne.
  nemetonshiny:::.etape_ecrire_cle(d, "x", NULL)
  expect_null(nemetonshiny:::.etape_lire_cle(d, "x"))
  # JSON corrompu : relance, pas d'erreur.
  writeLines("{pas du json", nemetonshiny:::.etape_cle_fichier(d, "y"))
  expect_null(nemetonshiny:::.etape_a_jour(d, "y", "k"))
})

test_that("la case Forcer traverse pipeline_new_run", {
  expect_false(nemetonshiny:::pipeline_new_run(c("desserte"))$forcer)
  expect_true(nemetonshiny:::pipeline_new_run(c("desserte"), forcer = TRUE)$forcer)
})

test_that("textes i18n de l'etape a jour en FR et EN", {
  for (k in c("pipeline_skip_etape_a_jour", "pipeline_forcer")) {
    for (l in c("fr", "en")) {
      expect_true(nzchar(nemetonshiny:::get_i18n(l)$t(k)), info = paste(k, l))
    }
  }
})

test_that("le bouton de l'onglet ne consulte jamais la cle ; la chaine, si", {
  src <- file.path("..", "..", "R")
  skip_if_not(dir.exists(src) && length(list.files(src, "\\.R$")) > 0L)
  for (f in c("mod_desserte.R", "mod_accessibility.R")) {
    txt <- readLines(file.path(src, f), warn = FALSE)
    expect_true(any(grepl("\\.etape_a_jour\\(", txt)), info = f)
    # Les .lancer_* (partages avec le bouton) n'appellent pas .etape_a_jour.
    debuts <- grep("^    \\.lancer_[a-z_]+ <- function", txt)
    for (i in debuts) {
      fin <- min(c(grep("^    }$", txt)[grep("^    }$", txt) > i][1], length(txt)))
      expect_false(any(grepl("\\.etape_a_jour\\(", txt[i:fin])), info = txt[i])
    }
  }
})
