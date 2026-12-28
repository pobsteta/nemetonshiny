# Mission 364 : SPOT ou FORMSpoT quand le LiDAR HD manque. Sans reseau ni
# Python : tout est double.

parcelles <- function() {
  sf::st_sf(id = 1L, geometry = sf::st_as_sfc(sf::st_bbox(
    c(xmin = 399000, ymin = 6345000, xmax = 399100, ymax = 6345100),
    crs = 2154)))
}

# Double l'ensemble des sources ; `journal$appels` garde l'ordre des essais.
lancer <- function(annee_spot = 2025L, annee_fs = 2024L, fs_echoue = FALSE,
                   spot_echoue = FALSE, recherche = NULL, moteur = "ok",
                   theia = TRUE, env = parent.frame()) {
  journal <- new.env()
  journal$appels <- character(0)
  testthat::local_mocked_bindings(
    theia_chm_enabled = function() theia,
    chm_auto_enabled = function() TRUE,
    formspot_latest_year = function() annee_fs,
    spot_engine_status = function(...) moteur,
    .opencanopy_version = function() "1.0.4",
    .raster_utilisable = function(...) TRUE,
    spot_fetch_image = function(...) {
      if (!is.null(recherche)) stop(recherche)
      list(pan = "p", xs = "x", id = "A",
           date = as.Date(paste0(annee_spot, "-07-05")))
    },
    download_chm_theia = function(parcels, year, ...) {
      journal$appels <- c(journal$appels, paste("formspot", year))
      if (fs_echoue) stop("404")
      list(chm = "fs", source = "theia_formspot", pct_masked = 0)
    },
    download_chm_spot = function(...) {
      journal$appels <- c(journal$appels, "spot")
      if (spot_echoue) stop("modele absent")
      list(chm = "spot", source = "spot", pct_masked = 0, info = list())
    })
  res <- nemetonshiny:::choose_chm_without_lidar(parcelles(), tempdir())
  list(res = res, appels = journal$appels,
       cles = vapply(res$warnings, function(w) w$key, character(1)))
}

test_that("SPOT passe devant seulement s'il est plus recent que FORMSpoT", {
  r <- lancer(annee_spot = 2025L)
  expect_identical(r$res$source, "spot")
  expect_identical(r$appels, "spot")
  r <- lancer(annee_spot = 2024L)
  expect_identical(r$res$source, "theia_formspot")
  expect_identical(r$appels, "formspot 2024")
  expect_identical(r$res$info$annee, 2024L)
})

test_that("une source en echec laisse la place a la suivante, avec un avis", {
  r <- lancer(annee_spot = 2025L, spot_echoue = TRUE)
  expect_identical(r$appels, c("spot", "formspot 2024"))
  expect_identical(r$res$source, "theia_formspot")
  expect_identical(r$cles, "dl_spot_echec")
  # FORMSpoT en echec : SPOT meme plus ancien.
  r <- lancer(annee_spot = 2020L, fs_echoue = TRUE)
  expect_identical(r$appels, c("formspot 2024", "spot"))
  expect_identical(r$res$source, "spot")
  expect_identical(r$cles, "dl_formspot_echec")
})

test_that("version trop ancienne et zone a cheval : SPOT saute, et c'est dit", {
  r <- lancer(moteur = "ancien")
  expect_identical(r$res$source, "theia_formspot")
  expect_identical(r$cles, "dl_spot_version")
  r <- lancer(recherche = "Aucune image SPOT ne couvre toute la zone")
  expect_identical(r$res$source, "theia_formspot")
  expect_identical(r$cles, "dl_spot_deux_scenes")
})

test_that("sans aucune source : pas de hauteur et un message qui dit quoi faire", {
  r <- lancer(fs_echoue = TRUE, spot_echoue = TRUE)
  expect_null(r$res$chm)
  expect_identical(r$res$source, "none")
  expect_identical(r$cles[length(r$cles)], "dl_chm_absent")
  r <- lancer(moteur = "absent", theia = FALSE)
  expect_identical(r$cles, "dl_chm_absent")
  expect_match(nemetonshiny:::get_i18n("fr")$t("dl_chm_absent"), "THEIA")
})

test_that("l'arret demande n'est pas avale comme un echec de source", {
  arret <- structure(class = c("nemeton_arret_utilisateur", "error", "condition"),
                     list(message = "stop", call = NULL))
  expect_error(lancer(recherche = arret), class = "nemeton_arret_utilisateur")
})

test_that("annee FORMSpoT : la derniere du catalogue, 2024 s'il est muet", {
  withr::local_options(nemetonshiny.theia_year = NULL)
  testthat::local_mocked_bindings(
    .formspot_catalogue_ids = function(...) c("FORMSpoT-2022", "FORMSpoT-2023"))
  expect_identical(nemetonshiny:::formspot_latest_year(), 2023L)
  testthat::local_mocked_bindings(
    .formspot_catalogue_ids = function(...) stop("hors ligne"))
  expect_identical(nemetonshiny:::formspot_latest_year(), 2024L)
})

# Contre-epreuve : remettre « l'annee passee » fait echouer ce test.
test_that("FORMSpoT demande l'annee publiee, pas l'annee passee", {
  withr::local_options(nemetonshiny.theia_year = NULL)
  vu <- NULL
  testthat::local_mocked_bindings(
    theia_status = function() list(ready = TRUE),
    .formspot_catalogue_ids = function(...) c("FORMSpoT-2014", "FORMSpoT-2024"))
  testthat::local_mocked_bindings(
    load_theia_source = function(..., year) { vu <<- year; NULL },
    .package = "nemeton")
  nemetonshiny:::download_chm_theia(parcelles())
  expect_identical(vu, 2024L)
})

test_that("version d'opencanopy", {
  expect_identical(nemetonshiny:::spot_engine_status(NA_character_), "absent")
  expect_identical(nemetonshiny:::spot_engine_status("1.0.4"), "ancien")
  expect_identical(nemetonshiny:::spot_engine_status("1.1.0"), "ok")
})

test_that("la carte SPOT a sa fiche, et l'ancienne carte de l'ortho reste, ignoree", {
  projet <- withr::local_tempdir()
  cache <- file.path(projet, "cache", "layers")
  dir.create(file.path(cache, "opencanopy"), recursive = TRUE)
  carte <- function(chemin, valeur) {
    r <- terra::rast(xmin = 398900, xmax = 399200, ymin = 6344900,
                     ymax = 6345200, res = 10, crs = "EPSG:2154")
    terra::values(r) <- valeur
    terra::writeRaster(r, chemin, overwrite = TRUE)
  }
  ortho <- file.path(cache, "opencanopy", "chm_1_5m.tif")
  carte(ortho, 15)
  expect_true(nemetonshiny:::.chm_est_ortho(terra::rast(ortho)))

  calculs <- 0L
  testthat::local_mocked_bindings(
    .run_spot_chm = function(aoi_path, output_dir, ...) {
      calculs <<- calculs + 1L
      carte(file.path(output_dir, "chm_spot_1_5m.tif"), 20)
      "La v\u00e9g\u00e9tation est 2 fois plus claire"
    },
    .opencanopy_version = function() "1.1.0")
  testthat::local_mocked_bindings(
    sanitize_chm = function(chm, ...) list(chm_clean = chm, pct_masked = 0),
    .package = "nemeton")
  image <- list(pan = "p", xs = "x", id = "A", date = as.Date("2025-07-05"))
  out <- nemetonshiny:::download_chm_spot(parcelles(), cache, image)
  expect_identical(out$info$annee, 2025L)
  expect_true(out$info$avert_couleurs)
  fiche <- jsonlite::fromJSON(file.path(cache, "chm_spot", "fiche.json"))
  expect_identical(fiche[c("source", "image_id", "image_date", "modele",
                           "version_opencanopy")],
                   list(source = "spot", image_id = "A",
                        image_date = "2025-07-05", modele = "pvtv2",
                        version_opencanopy = "1.1.0"))
  # Meme image, meme emprise : reprise. Autre emprise : recalcul.
  nemetonshiny:::download_chm_spot(parcelles(), cache, image)
  expect_identical(calculs, 1L)
  plus_loin <- parcelles()
  sf::st_geometry(plus_loin) <- sf::st_geometry(plus_loin) + c(5000, 0)
  sf::st_crs(plus_loin) <- 2154
  nemetonshiny:::download_chm_spot(plus_loin, cache, image)
  expect_identical(calculs, 2L)
  expect_false(is.null(nemetonshiny:::.chm_spot_du_projet(projet)))
  expect_true(file.exists(ortho))
})

test_that("le resolveur refuse l'ortho et retombe sur la carte SPOT", {
  projet <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    get_project_path = function(...) projet,
    .chm_spot_du_projet = function(...) "spot")
  d <- file.path(projet, "cache", "layers", "opencanopy")
  dir.create(d, recursive = TRUE)
  r <- terra::rast(nrows = 10, ncols = 10, xmin = 0, xmax = 10, ymin = 0,
                   ymax = 10, crs = "EPSG:2154", vals = 15)
  terra::writeRaster(r, file.path(d, "chm_1_5m.tif"))
  expect_identical(nemetonshiny:::.project_chm_detail("p")$chm, "spot")
})

test_that("badge : source, annee, infobulle, ancienne methode, deux langues", {
  for (lang in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lang)
    s <- nemetonshiny:::chm_badge_info(list(
      chm_source = "spot",
      chm_info = list(annee = 2025L, date = "2025-07-05", avert_couleurs = TRUE)),
      i18n)
    expect_match(s$label, "SPOT 2025")
    expect_match(s$tooltip, "20 m")
    expect_match(s$tooltip, i18n$t("chm_spot_couleurs"), fixed = TRUE)
    f <- nemetonshiny:::chm_badge_info(list(
      chm_source = "theia_formspot", chm_info = list(annee = 2024L)), i18n)
    expect_match(f$label, "FORMSpoT 2024")
    a <- nemetonshiny:::chm_badge_info(list(chm_source = "opencanopy"), i18n)
    expect_identical(a$type, "ancienne")
    expect_match(nemetonshiny:::chm_report_note(
      list(chm_source = "spot"), lang), "DINAMIS")
  }
  expect_null(nemetonshiny:::chm_badge_info(list(), i18n))
})

test_that("aucun chemin de l'application n'appelle le pipeline de l'ortho", {
  sources <- list.files(testthat::test_path("..", "..", "R"), "\\.R$",
                        full.names = TRUE)
  testthat::skip_if(length(sources) == 0L)
  code <- unlist(lapply(sources, readLines, warn = FALSE))
  code <- code[!grepl("^\\s*#", code)]
  expect_false(any(grepl("pipeline_aoi_to_chm", code)))
})

test_that("un projet calcule avec l'ortho n'en reprend pas les valeurs", {
  testthat::local_mocked_bindings(
    load_project_metadata = function(id) list(chm_source = id))
  expect_true(nemetonshiny:::.chm_resultats_de_l_ortho("opencanopy"))
  expect_false(nemetonshiny:::.chm_resultats_de_l_ortho("spot"))
  # L'etape « indicateurs » des projets deja calcules n'est plus « a jour ».
  expect_gte(nemetonshiny:::ETAPE_VERSION_LOGIQUE$indicateurs, 3L)
})
