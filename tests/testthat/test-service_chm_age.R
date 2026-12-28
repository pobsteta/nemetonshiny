# Mission 365 : age du vol LiDAR, ordre des sources, coupes. Sans reseau.

parc <- function(n = 2L) {
  carre <- function(x) sf::st_polygon(list(rbind(
    c(x, 6345000), c(x + 100, 6345000), c(x + 100, 6345100),
    c(x, 6345100), c(x, 6345000))))
  sf::st_sf(ug_id = paste0("u", seq_len(n)), geometry = sf::st_sfc(
    lapply(seq_len(n), function(i) carre(399000 + 200 * (i - 1))), crs = 2154))
}
mnh <- function() terra::rast(
  xmin = 398800, xmax = 399600, ymin = 6344800, ymax = 6345300,
  resolution = 10, crs = "EPSG:2154", vals = 12)
# Raster SUFOSAT : u1 coupee a la date `code` (YYDDD), u2 intacte.
sufosat <- function(code = 23060, cote = 100) {
  d <- terra::rast(mnh())
  terra::values(d) <- 0
  d[terra::cells(d, terra::ext(399000, 399000 + cote,
                                6345000, 6345000 + cote))] <- code
  list(dates = d, proba = d * 0 + 100)
}

test_that("vol de 5 ans juste : recent ; un jour de plus : ancien ; absent", {
  auj <- as.Date("2026-07-15")
  expect_false(.lidar_vol_ancien(as.Date("2021-07-15"), auj))
  expect_true(.lidar_vol_ancien(as.Date("2021-07-14"), auj))
  expect_false(.lidar_vol_ancien(as.Date(NA), auj))
})

test_that("date du vol : la fin la plus ancienne des dalles, NA si absente", {
  reponse <- data.frame(
    date_fin_acquisition = c("2022-08-01Z", "2021-07-20Z", NA))
  testthat::local_mocked_bindings(query_lidar_wfs = function(...) reponse)
  expect_identical(lidar_date_vol(parc()), as.Date("2021-07-20"))
  reponse <- data.frame(date_edition = "2025-01-01")
  expect_identical(lidar_date_vol(parc()), as.Date(NA))
})

# Telechargement double : seul l'ordre des sources de hauteur est observe.
telecharger <- function(date_vol, spot_ok = TRUE) {
  d <- withr::local_tempdir()
  vu <- new.env()
  vu$ordre <- character(0)
  testthat::local_mocked_bindings(
    lidar_date_vol = function(...) date_vol,
    chm_lidar_enabled = function() TRUE,
    chm_lasr_fallback_enabled = function() FALSE,
    theia_chm_enabled = function() FALSE,
    download_raster_source = function(source_name, ...) {
      if (source_name == "lidar_mnh") vu$dalle_mnh <- TRUE
      NULL
    },
    build_s2_ndvi_layer = function(...) NULL,
    download_vector_source = function(...) NULL,
    download_ign_lidar_hd = function(...) NULL,
    download_chm_lidar_hd = function(...) {
      vu$ordre <- c(vu$ordre, "lidar")
      list(chm = mnh(), pct_masked = 0)
    },
    choose_chm_without_lidar = function(...) {
      vu$ordre <- c(vu$ordre, "autres")
      if (!spot_ok) {
        return(list(chm = NULL, source = "none", warnings = list(
          .chm_avertissement("dl_chm_absent", message = "rien"))))
      }
      list(chm = mnh(), pct_masked = 0, source = "spot",
           info = list(annee = 2025L, date = "2025-07-01"), warnings = list())
    })
  res <- suppressMessages(suppressWarnings(
    download_layers_for_parcels(parc(), d)))
  list(res = res, ordre = vu$ordre, dalle_mnh = isTRUE(vu$dalle_mnh))
}

test_that("vol recent ou sans date : le LiDAR d'abord", {
  for (date in list(Sys.Date() - 365, as.Date(NA))) {
    r <- telecharger(date)
    expect_identical(r$ordre, "lidar")
    expect_identical(r$res$chm_source, "lidar_hd")
  }
})

test_that("vol de plus de 5 ans : les autres d'abord, sans dalle MNH", {
  r <- telecharger(Sys.Date() - 3000)
  expect_identical(r$ordre, "autres")
  expect_identical(r$res$chm_source, "spot")
  expect_false(r$dalle_mnh)
})

test_that("repli sur le LiDAR ancien, avec son age et sans 'aucune hauteur'", {
  date <- Sys.Date() - 3000
  r <- telecharger(date, spot_ok = FALSE)
  expect_identical(r$ordre, c("autres", "lidar"))
  expect_identical(r$res$chm_source, "lidar_hd")
  expect_identical(r$res$chm_info$date_vol, format(date))
  cles <- vapply(r$res$warnings, function(w) w$key %||% "", character(1))
  expect_true("dl_lidar_ancien" %in% cles)
  expect_false(any(grepl("^dl_chm_absent", cles)))
})

test_that("coupe apres le vol signalee, avant le vol non", {
  meta <- list(chm_source = "lidar_hd", chm_info = list(date_vol = "2021-07-20"))
  apres <- chm_coupes_depuis(parc(), meta, sufosat(23060))
  expect_identical(apres$statut, "ok")
  expect_identical(unlist(apres$ids), "u1")
  expect_identical(unlist(apres$dates), "2023-03-01")
  avant <- chm_coupes_depuis(parc(), meta, sufosat(20100))
  expect_length(avant$ids, 0L)
})

test_that("un pixel isole n'est pas une coupe ; SPOT et FORMSpoT : leur image", {
  spot <- list(chm_source = "spot", chm_info = list(date = "2024-07-01"))
  expect_length(chm_coupes_depuis(parc(), spot, sufosat(23060))$ids, 0L)
  expect_length(chm_coupes_depuis(parc(), spot, sufosat(25060, 10))$ids, 0L)
  expect_length(chm_coupes_depuis(parc(), spot, sufosat(25060))$ids, 1L)
  fs <- list(chm_source = "theia_formspot", chm_info = list(annee = 2024L))
  expect_length(chm_coupes_depuis(parc(), fs, sufosat(24200))$ids, 1L)
})

test_that("coupes absentes : c'est dit, jamais un silence", {
  i18n <- get_i18n("fr")
  meta <- list(chm_source = "lidar_hd", chm_info = list(date_vol = "2021-07-20"))
  expect_identical(chm_coupes_depuis(parc(), meta, NULL, FALSE)$statut,
                   "desactivees")
  expect_identical(chm_coupes_depuis(parc(), meta, NULL)$statut, "illisibles")
  expect_identical(
    chm_coupes_depuis(parc(), list(chm_source = "lidar_hd"), sufosat())$statut,
    "date_inconnue")
  for (statut in c("desactivees", "illisibles", "date_inconnue")) {
    meta$chm_coupes <- list(statut = statut)
    expect_identical(chm_coupes_libelles(meta, "u1", i18n),
                     i18n$t(paste0("chm_coupes_", statut)))
    expect_true(nzchar(chm_coupes_resume(meta, i18n)))
  }
  meta$chm_coupes <- NULL
  expect_identical(chm_coupes_libelles(meta, "u1", i18n),
                   i18n$t("chm_coupes_non_verifiees"))
  meta$chm_coupes <- list(statut = "ok", ids = list("u1"))
  expect_identical(chm_coupes_libelles(meta, c("u1", "u2"), i18n),
                   c(i18n$t("chm_coupee"), ""))
  expect_null(chm_coupes_libelles(list(), "u1", i18n))
})

test_that("badge : date du vol ou date inconnue, en francais et en anglais", {
  for (lang in c("fr", "en")) {
    i18n <- get_i18n(lang)
    avec <- chm_badge_info(list(chm_source = "lasr",
                                chm_info = list(date_vol = "2018-07-20")), i18n)
    expect_match(avec$label, "07/2018")
    expect_true(grepl(i18n$t("chm_vol_ancien"), avec$tooltip, fixed = TRUE))
    sans <- chm_badge_info(list(chm_source = "lidar_hd"), i18n)
    expect_true(grepl(i18n$t("chm_vol_inconnu"), sans$tooltip, fixed = TRUE))
  }
})

test_that("projet existant : la date relue complete la fiche, rien d'autre", {
  meta <- list(chm_source = "lidar_hd")
  expect_identical(.chm_info_date_relue(meta, as.Date("2021-07-20")),
                   list(date_vol = "2021-07-20"))
  expect_null(.chm_info_date_relue(meta, as.Date(NA)))
  expect_null(.chm_info_date_relue(list(chm_source = "spot"), Sys.Date()))
})

# Suites de la mission 364.

test_that("364.1 cle refusee ou Python absent : la carte SPOT en cache sert", {
  testthat::local_mocked_bindings(
    theia_chm_enabled = function() FALSE,
    chm_auto_enabled = function() TRUE,
    spot_engine_status = function(...) "ok",
    .chm_spot_cache = function(...) list(image_id = "i", image_date = "2025-07-01"),
    download_chm_spot = function(...) list(chm = mnh(), source = "spot"),
    .raster_utilisable = function(...) TRUE)
  for (msg in c("TLD_ACCESS_KEY missing", "python env not found")) {
    testthat::local_mocked_bindings(spot_fetch_image = function(...) stop(msg))
    r <- suppressWarnings(choose_chm_without_lidar(parc(), tempdir()))
    expect_identical(r$source, "spot")
  }
})

# Projet double pour `.chm_basculer()` et `compute_all_indicators()`.
projet <- function(valeurs, env = parent.frame()) {
  etat <- new.env()
  etat$valeurs <- valeurs
  testthat::local_mocked_bindings(
    load_project_metadata = function(...) list(chm_source = "lidar_hd"),
    load_indicators = function(...) etat$valeurs,
    save_indicators = function(id, v) etat$valeurs <- v,
    save_indicators_incremental = function(...) TRUE,
    update_project_metadata = function(...) invisible(NULL),
    list_available_indicators = function(...) c(
      "indicateur_c1_biomasse", "indicateur_w3_humidite", "indicateur_p1_volume"),
    compute_single_indicator = function(ind, parcels, layers) {
      rep(1, nrow(parcels))
    },
    .env = env)
  etat
}
couches <- structure(list(chm_source = "spot", rasters = list(),
                          warnings = list()), class = "nemeton_layers")
calcul <- function(indicateurs, reprendre = TRUE) {
  suppressMessages(suppressWarnings(compute_all_indicators(
    parc(), couches, indicateurs, project_id = "p", reprendre = reprendre)))
}

test_that("364.2 indicateur de hauteur seul apres un changement : avertir", {
  projet(data.frame(indicateur_c1_biomasse = c(5, 5),
                    indicateur_p1_volume = c(7, 7)))
  res <- calcul("indicateur_c1_biomasse")
  expect_identical(attr(res, "avis_hauteur")$key, "dl_chm_calcul_complet")
  expect_identical(res$indicateur_c1_biomasse, c(5, 5))
})

test_that("364.3 A3, A4 et W4 ne rendent pas le calcul partiel", {
  etat <- projet(data.frame(indicateur_c1_biomasse = c(5, 5),
                            indicateur_a3_microclimat = c(2, 2)))
  bascule <- .chm_basculer("p", "spot", NULL,
                           demandes = "indicateur_c1_biomasse")
  expect_null(attr(bascule, "garde"))
  expect_true(all(is.na(etat$valeurs$indicateur_c1_biomasse)))
})

test_that("364.4 la panne ne promet des hauteurs que s'il y en avait", {
  expect_false(grepl("conserv", get_i18n("fr")$t("dl_chm_absent_reseau")))
  panne <- structure(list(chm_source = "none", rasters = list(), warnings = list(
    .chm_avertissement("dl_chm_absent_reseau", message = "x"))),
    class = "nemeton_layers")
  projet(data.frame(indicateur_c1_biomasse = c(5, 5)))
  res <- suppressMessages(compute_all_indicators(
    parc(), panne, "indicateur_c1_biomasse", project_id = "p"))
  expect_identical(attr(res, "avis_hauteur")$key, "dl_chm_gardees")
})

test_that("364.5 recalcul force partiel : les autres colonnes restent", {
  projet(data.frame(indicateur_w3_humidite = c(3, 3),
                    indicateur_b1_protection = c(4, 4)))
  res <- calcul("indicateur_w3_humidite", reprendre = FALSE)
  expect_identical(res$indicateur_b1_protection, c(4, 4))
  expect_identical(res$indicateur_w3_humidite, c(1, 1))
})

test_that("ouverture d'un projet existant : la date est relue et gardee", {
  ecrit <- NULL
  testthat::local_mocked_bindings(
    .lidar_date_vol_async = function(...) {
      promises::promise_resolve(as.Date("2021-07-20"))
    },
    update_project_metadata = function(project_id, updates, ...) ecrit <<- updates)
  app_state <- shiny::reactiveValues(language = "fr", current_project = NULL)
  suppressWarnings(shiny::testServer(
    mod_synthesis_server, args = list(app_state = app_state), {
      app_state$current_project <- list(
        id = "p", parcels = parc(), metadata = list(chm_source = "lidar_hd"))
      for (i in 1:20) {
        session$flushReact()
        later::run_now(0.05)
      }
      expect_identical(app_state$current_project$metadata$chm_info$date_vol,
                       "2021-07-20")
    }))
  expect_identical(ecrit$chm_info$date_vol, "2021-07-20")
})
