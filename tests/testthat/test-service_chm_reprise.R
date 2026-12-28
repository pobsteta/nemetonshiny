# Mission 364, reprise 1 : une correction, un test.

zone <- function(cote = 100) {
  sf::st_sf(id = 1L, geometry = sf::st_as_sfc(sf::st_bbox(
    c(xmin = 399000, ymin = 6345000, xmax = 399000 + cote,
      ymax = 6345000 + cote), crs = 2154)))
}
arret <- structure(class = c("nemeton_arret_utilisateur", "error", "condition"),
                   list(message = "arret demande", call = NULL))
couches <- function(...) structure(list(
  rasters = list(), vectors = list(), point_clouds = list(),
  bbox = c(0, 0, 1, 1), crs = sf::st_crs(4326), cache_dir = tempdir(),
  warnings = list(), ...), class = "nemeton_layers")

# Lance `start_computation()` sur un projet double.
calculer <- function(telecharger, annule = FALSE, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  maj <- new.env()
  maj$liste <- list()
  vu <- new.env()
  vu$oui <- FALSE
  telecharge <- function(...) {
    vu$oui <- TRUE
    telecharger(...)
  }
  dir.create(file.path(d, "data"))
  sf::st_write(zone(), file.path(d, "data", "parcels.gpkg"), quiet = TRUE)
  testthat::local_mocked_bindings(
    get_project_path = function(...) d,
    clear_cancel = function(...) invisible(NULL),
    get_computation_progress = function(...) list(computed_indicators = character(0)),
    update_project_status = function(...) invisible(NULL),
    update_project_metadata = function(project_id, updates, ...) {
      maj$liste <- c(maj$liste, list(updates))
    },
    load_project = function(...) list(id = "p", path = d, parcels = zone(),
                                      metadata = list()),
    download_layers_for_parcels = telecharge,
    is_cancelled = function(...) annule && vu$oui)
  res <- nemetonshiny:::start_computation("p",
                                          indicators = "indicateur_c1_biomasse")
  list(res = res, maj = maj$liste)
}

test_that("B1 la cle de l'etape change avec le moteur SPOT", {
  d <- withr::local_tempdir()
  # La cle n'existe que si chaque entree est presente.
  dir.create(file.path(d, "cache", "layers", "lidar_nuage"), recursive = TRUE)
  writeLines("x", file.path(d, "cache", "layers", "a.tif"))
  writeLines("x", file.path(d, "cache", "layers", "lidar_nuage", "n.laz"))
  meta <- stats::setNames(list("a"), nemetonshiny:::.INDICATEURS_METADATA_LUES[1])
  cle <- function() nemetonshiny:::.cle_etape_indicateurs(d, meta)
  etat <- "absent"
  testthat::local_mocked_bindings(spot_engine_status = function(...) etat)
  avant <- cle()
  expect_false(is.null(avant))
  etat <- "ok"
  expect_false(identical(avant, cle()))
})

test_that("B1 une hauteur d'une autre source ne se reprend pas", {
  meta <- list(chm_source = "theia_formspot", chm_info = list(annee = 2024L))
  disque <- data.frame(indicateur_c1_biomasse = 111, indicateur_w1_reseau = 7)
  testthat::local_mocked_bindings(
    load_project_metadata = function(...) meta,
    update_project_metadata = function(project_id, updates, ...) {
      meta <<- utils::modifyList(meta, updates)
    },
    load_indicators = function(...) disque,
    save_indicators = function(project_id, indicators) disque <<- indicators)
  info <- list(annee = 2025L, image_id = "A", methode = "pvtv2 1.1.0")
  expect_true(nemetonshiny:::.chm_basculer("p", "spot", info))
  expect_true(is.na(disque$indicateur_c1_biomasse))
  expect_identical(disque$indicateur_w1_reseau, 7)
  expect_identical(meta$chm_source, "spot")
  # Meme image : rien ne perime.
  disque$indicateur_c1_biomasse <- 222
  expect_false(nemetonshiny:::.chm_basculer("p", "spot", info))
  expect_identical(disque$indicateur_c1_biomasse, 222)
  # Autre image, meme source : perime.
  info$image_id <- "B"
  expect_true(nemetonshiny:::.chm_basculer("p", "spot", info))
})

test_that("B1 annulation apres le telechargement : le badge ne change pas", {
  r <- calculer(function(...) couches(chm_source = "spot"), annule = TRUE)
  expect_false(any(vapply(r$maj, function(u) "chm_source" %in% names(u),
                          logical(1))))
})

test_that("C1 un arret pendant SPOT finit en « annule », pas en erreur", {
  r <- calculer(function(...) stop(arret))
  expect_identical(r$res$state$status, nemetonshiny:::COMPUTE_STATUS$CANCELLED)
  expect_true(isTRUE(r$res$cancelled))
})

carte <- function(chemin, cote) {
  r <- terra::rast(xmin = 398950, xmax = 399050 + cote, ymin = 6344950,
                   ymax = 6345050 + cote, res = 10, crs = "EPSG:2154", vals = 20)
  terra::writeRaster(r, chemin, overwrite = TRUE)
}
image <- list(pan = "p", xs = "x", id = "A", date = as.Date("2025-07-05"))

test_that("C2 le cache SPOT est reconnu sur 2 km et 5 km", {
  calculs <- 0L
  testthat::local_mocked_bindings(
    .opencanopy_version = function() "1.1.0",
    .run_spot_chm = function(aoi_path, output_dir, ...) {
      calculs <<- calculs + 1L
      carte(file.path(output_dir, "chm_spot_1_5m.tif"), cote)
      character(0)
    })
  testthat::local_mocked_bindings(
    sanitize_chm = function(chm, ...) list(chm_clean = chm, pct_masked = 0),
    .package = "nemeton")
  for (cote in c(2000, 5000)) {
    cache <- withr::local_tempdir()
    calculs <- 0L
    nemetonshiny:::download_chm_spot(zone(cote), cache, image)
    nemetonshiny:::download_chm_spot(zone(cote), cache, image)
    expect_identical(calculs, 1L, info = cote)
  }
})

# Ordre des sources avec doublures.
choisir <- function(recherche, fs = NULL, theia = TRUE, cache = tempfile()) {
  testthat::local_mocked_bindings(
    theia_chm_enabled = function() theia,
    chm_auto_enabled = function() TRUE,
    formspot_latest_year = function() 2024L,
    spot_engine_status = function(...) "ok",
    .opencanopy_version = function() "1.1.0",
    .raster_utilisable = function(...) TRUE,
    spot_fetch_image = function(...) stop(recherche),
    download_chm_theia = function(...) fs(),
    download_chm_spot = function(parcels, cache_dir, images, ...) {
      list(chm = "spot", source = "spot", info = list(image_id = images$id))
    })
  res <- nemetonshiny:::choose_chm_without_lidar(zone(), cache)
  res$cles <- vapply(res$warnings, function(w) w$key, character(1))
  res
}

test_that("C3 catalogue muet : la carte en cache sert, et c'est dit", {
  cache <- withr::local_tempdir()
  dir.create(file.path(cache, "chm_spot"))
  carte(file.path(cache, "chm_spot", "chm_spot_1_5m.tif"), 100)
  writeLines('{"image_id":"A","image_date":"2025-07-05"}',
             file.path(cache, "chm_spot", "fiche.json"))
  r <- choisir("Could not resolve host", fs = function() stop("x"), cache = cache)
  expect_identical(r$source, "spot")
  expect_true("dl_spot_cache" %in% r$cles)
  r <- choisir("Could not resolve host",
               fs = function() stop("Timeout was reached"))
  expect_true("dl_chm_absent_reseau" %in% r$cles)
})

test_that("C5 FORMSpoT sans carte : un avis", {
  r <- choisir("boum", fs = function() NULL)
  expect_true("dl_formspot_vide" %in% r$cles)
})

test_that("M1 et M7 : pas de FORMSpoT promis sans cle, pas d'erreur brute", {
  r <- choisir("Aucune image SPOT ne couvre toute la zone", theia = FALSE)
  expect_false("dl_spot_deux_scenes_formspot" %in% r$cles)
  expect_true("dl_spot_deux_scenes" %in% r$cles)
  expect_false(grepl("FORMSpoT", nemetonshiny:::get_i18n("fr")$t(
    "dl_spot_deux_scenes")))
  r <- choisir("in callr subprocess. erreur", theia = FALSE)
  expect_length(r$warnings[[1]]$args, 0L)
  expect_false(grepl("%s", nemetonshiny:::get_i18n("en")$t("dl_spot_echec")))
})

test_that("C4 des houppiers sans source etablie sont ecartes", {
  d <- withr::local_tempdir()
  gpkg <- file.path(d, "houppiers.gpkg")
  h <- zone()
  h$h_max <- 20
  sf::st_write(h, gpkg, layer = "houppier", quiet = TRUE)
  testthat::local_mocked_bindings(.houppiers_cache_path = function(...) gpkg)
  expect_null(nemetonshiny:::.marculus_houppiers("p"))
  nemetonshiny:::.houppiers_noter_source("p", "LiDAR HD MNH")
  expect_s3_class(nemetonshiny:::.marculus_houppiers("p"), "sf")
  nemetonshiny:::.houppiers_noter_source("p", "Open-Canopy CHM 1,5 m")
  expect_null(nemetonshiny:::.marculus_houppiers("p"))
})

test_that("C6 une carte predite n'alimente pas les houppiers, et c'est dit", {
  statut <- NULL
  testthat::local_mocked_bindings(
    .persist_houppiers_statut = function(project_id, s, ...) statut <<- s,
    .houppiers_cache_path = function(...) tempfile(),
    .project_chm_detail = function(...) list(chemin = "p", chm = "spot", erreur = NULL),
    .marculus_segment_houppiers = function(...) stop("ne pas segmenter"))
  nemetonshiny:::precompute_houppiers("p")
  expect_identical(statut, "chm_predit")
  expect_match(nemetonshiny:::get_i18n("fr")$t("houppier_chm_predit"), "houppiers")
})

test_that("M2 seul le dossier du cache est celui de l'ortho", {
  d <- file.path(withr::local_tempdir(), "opencanopy")
  dir.create(d)
  carte(file.path(d, "chm.tif"), 10)
  expect_false(nemetonshiny:::.chm_est_ortho(terra::rast(file.path(d, "chm.tif"))))
})

test_that("M3 ortho presente : lasR n'est pas lance en lisant la hauteur", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "cache", "layers", "opencanopy"), recursive = TRUE)
  vu <- NULL
  testthat::local_mocked_bindings(get_project_path = function(...) d)
  testthat::local_mocked_bindings(
    resolve_project_chm = function(project_path, ..., try_compute_from_laz = TRUE) {
      vu <<- try_compute_from_laz
      NULL
    }, .package = "nemeton")
  nemetonshiny:::.project_chm_detail("p")
  expect_false(vu)
})

test_that("M4 et M6 : licence du modele a confirmer, plus d'ortho dans les textes", {
  i18n <- nemetonshiny:::get_i18n("fr")
  expect_match(i18n$t("chm_attribution_spot"), "confirmer")
  for (cle in c("augmented_height_ml_tooltip", "regen_canopee_chm_info")) {
    expect_false(grepl("ortho", i18n$t(cle), ignore.case = TRUE), info = cle)
  }
})

# ---- reprise 2 ------------------------------------------------------------

# Projet reel sur disque : anciennes hauteurs de `source`, C1 = 111.
projet_calcule <- function(source, env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(d, "data"))
  jsonlite::write_json(list(id = "p", chm_source = source),
                       file.path(d, "metadata.json"), auto_unbox = TRUE)
  arrow::write_parquet(data.frame(indicateur_c1_biomasse = 111,
                                  indicateur_w1_reseau = 7),
                       file.path(d, "data", "indicators.parquet"))
  testthat::local_mocked_bindings(
    get_project_path = function(...) d,
    compute_single_indicator = function(...) 222, .env = env)
  d
}
relire <- function(d) {
  list(v = as.data.frame(arrow::read_parquet(file.path(d, "data", "indicators.parquet"))),
       source = jsonlite::fromJSON(file.path(d, "metadata.json"))$chm_source)
}
tout <- function(d, layers, indicators = nemetonshiny:::.CHM_INDICATEURS[4],
                 reprendre = TRUE) {
  suppressMessages(nemetonshiny:::compute_all_indicators(
    zone(), layers, indicators, progress_callback = NULL, project_id = "p",
    reprendre = reprendre))
  relire(d)
}

test_that("N4 ortho puis SPOT : la valeur relue sur disque est la nouvelle", {
  d <- projet_calcule("opencanopy")
  r <- tout(d, couches(chm_source = "spot", chm_info = list(annee = 2025L)))
  expect_equal(r$v$indicateur_c1_biomasse, 222)
  expect_identical(r$source, "spot")
  expect_gte(nemetonshiny:::ETAPE_VERSION_LOGIQUE$indicateurs, 3L)
})

test_that("N2 calcul partiel : anciennes valeurs et ancienne source", {
  d <- projet_calcule("theia_formspot")
  r <- tout(d, couches(chm_source = "spot"), "indicateur_w1_reseau",
            reprendre = FALSE)
  expect_equal(r$v$indicateur_c1_biomasse, 111)
  expect_identical(r$source, "theia_formspot")
})

test_that("N5 reseau coupe : on garde, sauf l'ortho", {
  panne <- function() couches(chm_source = "none")
  l <- panne()
  l$warnings <- list(list(key = "dl_chm_absent_reseau"))
  d <- projet_calcule("spot")
  r <- tout(d, l, reprendre = FALSE)
  expect_equal(r$v$indicateur_c1_biomasse, 111)
  expect_identical(r$source, "spot")
  d <- projet_calcule("opencanopy")
  r <- tout(d, l)
  expect_false(isTRUE(r$v$indicateur_c1_biomasse == 111))
  expect_identical(r$source, "none")
})

test_that("N1 houppiers sans .source : la fiche du projet fait foi", {
  f <- tempfile()
  ok <- function(src, statut) nemetonshiny:::.houppiers_source_sure(
    f, list(chm_source = src, houppiers = list(statut = statut)))
  expect_true(ok("lidar_hd", "ok"))
  expect_true(ok("lasr", "ok"))
  expect_false(ok("spot", "ok"))
  expect_false(ok("lidar_hd", "vide"))
  expect_false(nemetonshiny:::.houppiers_source_sure(f))
})

test_that("N4 houppiers calcules puis relus", {
  gpkg <- file.path(withr::local_tempdir(), "houppiers.gpkg")
  chm <- structure(list(), nemeton_chm_layer = "LiDAR HD MNH")
  h <- zone()
  h$h_max <- 20
  testthat::local_mocked_bindings(
    .persist_houppiers_statut = function(...) invisible(),
    .persist_chm_verdict = function(...) invisible(),
    .houppiers_cache_path = function(...) gpkg,
    .project_chm_detail = function(...) list(chemin = "p", chm = chm, erreur = NULL),
    .marculus_segment_houppiers = function(...) h,
    load_project = function(...) NULL,
    load_project_metadata = function(...) list())
  suppressMessages(nemetonshiny:::precompute_houppiers("p"))
  expect_s3_class(nemetonshiny:::.marculus_houppiers("p"), "sf")
})

test_that("N3 autre version : la carte sert hors ligne et survit a un echec", {
  cache <- withr::local_tempdir()
  dir.create(file.path(cache, "chm_spot"))
  tif <- file.path(cache, "chm_spot", "chm_spot_1_5m.tif")
  fiche <- file.path(cache, "chm_spot", "fiche.json")
  carte(tif, 100)
  writeLines('{"image_id":"A","version_opencanopy":"1.1.0"}', fiche)
  testthat::local_mocked_bindings(
    .opencanopy_version = function() "1.2.0",
    .run_spot_chm = function(...) stop("hors ligne"))
  testthat::local_mocked_bindings(
    sanitize_chm = function(chm, ...) list(chm_clean = chm, pct_masked = 0),
    .package = "nemeton")
  sans_images <- list(id = "A", date = "2025-07-05")
  expect_identical(nemetonshiny:::download_chm_spot(zone(), cache, sans_images)$source,
                   "spot")
  expect_error(nemetonshiny:::download_chm_spot(zone(), cache, image), "hors ligne")
  expect_true(file.exists(fiche) && file.exists(tif))
})

test_that("N6 N7 N8 : avis permanent, passerelle muette, cle refusee", {
  r <- choisir("Aucune image SPOT ne couvre toute la zone",
               fs = function() list(chm = "fs", source = "theia_formspot"))
  etat <- list(errors = r$warnings, indicators_failed = 0L)
  testthat::local_mocked_bindings(
    .indicateurs_temoin_couches = function(...) tempfile(),
    .indicateurs_colonne_vide = function(...) FALSE)
  expect_false(nemetonshiny:::.indicateurs_run_degrade("p", etat, NULL))
  expect_true(nemetonshiny:::.chm_est_reseau(
    "La passerelle de signature THEIA ne r\u00e9pond pas (x)"))
  r <- choisir("Cl\u00e9 THEIA refus\u00e9e (HTTP 401).", fs = function() stop("x"))
  expect_true("dl_spot_cle" %in% r$cles)
})
