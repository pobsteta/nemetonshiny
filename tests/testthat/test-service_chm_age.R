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
  # Comme SUFOSAT (nodata 0) : " pas de coupe " se lit NA, jamais 0.
  d <- terra::rast(mnh())
  terra::values(d) <- NA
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
telecharger <- function(date_vol, spot_ok = TRUE, connue = NULL, lasr = FALSE) {
  d <- withr::local_tempdir()
  vu <- new.env()
  vu$ordre <- character(0)
  testthat::local_mocked_bindings(
    lidar_date_vol = function(...) date_vol,
    chm_lidar_enabled = function() TRUE,
    chm_lasr_fallback_enabled = function() lasr,
    theia_chm_enabled = function() FALSE,
    .raster_utilisable = function(...) TRUE,
    download_raster_source = function(source_name, ...) {
      if (source_name == "lidar_mnh") {
        vu$dalle_mnh <- TRUE
        return(mnh())
      }
      NULL
    },
    build_s2_ndvi_layer = function(...) NULL,
    download_vector_source = function(...) NULL,
    download_ign_lidar_hd = function(...) NULL,
    download_chm_lidar_hd = function(...) {
      vu$ordre <- c(vu$ordre, "lidar")
      if (lasr) return(NULL)
      list(chm = mnh(), pct_masked = 0)
    },
    download_chm_lasr_from_copc = function(...) {
      vu$ordre <- c(vu$ordre, "lasr")
      list(chm = mnh(), mnt = mnh(), source = "lasr")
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
  args <- list(parc(), d)
  if (!is.null(connue)) args$date_vol_connue <- connue
  res <- suppressMessages(suppressWarnings(
    do.call(download_layers_for_parcels, args)))
  list(res = res, ordre = vu$ordre, dalle_mnh = isTRUE(vu$dalle_mnh),
       cles = vapply(res$warnings, function(w) w$key %||% "", character(1)))
}
panne <- function() structure(as.Date(NA), panne = TRUE)

test_that("vol recent ou sans date : le LiDAR d'abord", {
  for (date in list(Sys.Date() - 365, as.Date(NA))) {
    r <- telecharger(date)
    expect_identical(r$ordre, "lidar")
    expect_identical(r$res$chm_source, "lidar_hd")
  }
})

test_that("vol ancien : mesures acquises, seule la carte passe a SPOT", {
  r <- telecharger(Sys.Date() - 3000)
  expect_identical(r$ordre, c("lidar", "autres"))
  expect_identical(r$res$chm_source, "spot")
  expect_true(r$dalle_mnh)
  expect_null(r$res$rasters$lidar_mnh)
  l <- telecharger(Sys.Date() - 3000, lasr = TRUE)
  expect_identical(l$ordre, c("lidar", "lasr", "autres"))
  expect_identical(l$res$chm_source, "spot")
  expect_false(is.null(l$res$rasters$lidar_mnt))
})

test_that("IGN muet : la panne se distingue d'une date absente", {
  testthat::local_mocked_bindings(
    query_lidar_wfs = function(..., panne = function() NULL) panne())
  expect_true(isTRUE(attr(lidar_date_vol(parc()), "panne")))
})

test_that("IGN muet : la derniere date connue sert", {
  r <- telecharger(panne(), connue = "2018-07-20")
  expect_identical(r$res$chm_source, "spot")
  expect_identical(r$res$date_vol, "2018-07-20")
  expect_false("dl_lidar_age_non_verifie" %in% r$cles)
})

test_that("IGN muet sans date connue : LiDAR premier, avis qui degrade", {
  r <- telecharger(panne())
  expect_identical(r$res$chm_source, "lidar_hd")
  expect_true("dl_lidar_age_non_verifie" %in% r$cles)
  cles <- vapply(.chm_avis_degradants(r$res$warnings), function(w) w$key, "")
  expect_true("dl_lidar_age_non_verifie" %in% cles)
})

test_that("la date du vol reste dans la fiche, meme quand SPOT est retenu", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  p <- parc()
  p$id <- seq_len(nrow(p))
  sf::st_write(p, file.path(d, "data", "parcels.gpkg"), quiet = TRUE)
  maj <- list()
  recu <- NULL
  fini <- FALSE
  testthat::local_mocked_bindings(
    get_project_path = function(...) d,
    clear_cancel = function(...) invisible(NULL),
    get_computation_progress = function(...) list(computed_indicators = character(0)),
    update_project_status = function(...) invisible(NULL),
    update_project_metadata = function(project_id, updates, ...) {
      maj <<- c(maj, updates)
    },
    load_project = function(...) list(
      id = "p", path = d, parcels = p,
      metadata = list(lidar_date_vol = "2018-07-20")),
    download_layers_for_parcels = function(..., date_vol_connue = NULL) {
      recu <<- date_vol_connue
      fini <<- TRUE
      structure(list(rasters = list(), warnings = list(), chm_source = "spot",
                     date_vol = "2019-01-02"), class = "nemeton_layers")
    },
    is_cancelled = function(...) fini)
  suppressMessages(suppressWarnings(
    start_computation("p", indicators = "indicateur_c1_biomasse")))
  expect_identical(recu, "2018-07-20")
  expect_identical(maj$lidar_date_vol, "2019-01-02")
})

test_that("age des houppiers : seulement s'ils viennent du LiDAR HD ou de lasR", {
  i18n <- get_i18n("fr")
  gpkg <- withr::local_tempfile(fileext = ".gpkg")
  testthat::local_mocked_bindings(.houppiers_cache_path = function(...) gpkg)
  meta <- list(lidar_date_vol = "2018-07-20", houppiers = list(statut = "ok"))
  txt <- sprintf(i18n$t("chm_houppiers_vol"), "07/2018")
  expect_identical(chm_age_houppiers(meta, i18n, "p"), "")  # source inconnue
  for (source in c("LiDAR HD MNH", "lasR")) {
    writeLines(source, .houppiers_fichier_source(gpkg))
    expect_identical(chm_age_houppiers(meta, i18n, "p"), txt)
    expect_identical(.houppiers_date_vol("p", meta), "2018-07-20")
  }
  writeLines("drone MNH", .houppiers_fichier_source(gpkg))
  expect_identical(chm_age_houppiers(meta, i18n, "p"), "")
  expect_null(.houppiers_date_vol("p", meta))
  res <- list(n_contexts = 1L, n_gpkg = 1L, n_houppiers = 5L,
              has_desserte = TRUE, lidar_date_vol = "2018-07-20")
  expect_true(any(grepl(txt, unlist(.marculus_export_notice(res, i18n)),
                        fixed = TRUE)))
})

test_that("'il faut le LiDAR HD' seulement s'il n'existe pas", {
  statut <- NULL
  meta <- list(chm_source = "spot", lidar_date_vol = "2018-07-20")
  testthat::local_mocked_bindings(
    .houppiers_cache_path = function(...) tempfile(),
    .project_chm_detail = function(...) list(chm = NULL, erreur = NULL),
    load_project_metadata = function(...) meta,
    .persist_houppiers_statut = function(project_id, s, ...) statut <<- s)
  precompute_houppiers("p")
  expect_identical(statut, "lidar_a_relancer")
  expect_true(get_i18n("fr")$has("houppier_lidar_a_relancer"))
  meta$lidar_date_vol <- NULL
  precompute_houppiers("p")
  expect_identical(statut, "chm_predit")
})

test_that("repli sur le LiDAR ancien, avec son age et sans 'aucune hauteur'", {
  date <- Sys.Date() - 3000
  r <- telecharger(date, spot_ok = FALSE)
  expect_identical(r$ordre, c("lidar", "autres"))
  expect_identical(r$res$chm_source, "lidar_hd")
  expect_identical(r$res$chm_info$date_vol, format(date))
  expect_true("dl_lidar_ancien" %in% r$cles)
  expect_false(any(grepl("^dl_chm_absent", r$cles)))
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

test_that("petites parcelles : 25 % suffisent", {
  petite <- function(cote) sf::st_sf(ug_id = "p", geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(399000, 6345000), c(399000 + cote, 6345000),
      c(399000 + cote, 6345000 + cote), c(399000, 6345000 + cote),
      c(399000, 6345000)))), crs = 2154))
  for (cote in c(20, 30)) {
    lu <- parcelles_coupes(petite(cote), sufosat(23060, cote))
    expect_identical(lu$date_coupe, as.Date("2023-03-01"))
  }
})

test_that("parcelle hors emprise : non verifiee ; raster sans coupe : rien", {
  meta <- list(chm_source = "lidar_hd", chm_info = list(date_vol = "2021-07-20"))
  i18n <- get_i18n("fr")
  vide <- sufosat()
  terra::values(vide$dates) <- NA
  meta$chm_coupes <- chm_coupes_depuis(parc(), meta, vide)
  expect_identical(meta$chm_coupes$statut, "ok")
  expect_identical(chm_coupes_libelles(meta, c("u1", "u2"), i18n), c("", ""))
  dehors <- parc(8L)[8L, ]
  expect_identical(chm_coupes_depuis(dehors, meta, vide)$statut, "hors_donnees")
  loin <- parc(8L)  # u4 a u8 sortent du raster
  meta$chm_coupes <- chm_coupes_depuis(loin, meta, sufosat())
  expect_identical(meta$chm_coupes$statut, "ok")
  libelles <- chm_coupes_libelles(meta, loin$ug_id, i18n)
  expect_identical(libelles[c(2, 8)], c("", i18n$t("chm_coupes_hors_donnees")))
  expect_true(nzchar(chm_coupes_resume(meta, i18n)))
})

test_that("seuil de probabilite des coupes", {
  s <- sufosat(23060)
  s$proba <- s$dates * 0 + 80
  expect_identical(parcelles_coupes(parc(), s)$date_coupe[1], as.Date(NA))
  expect_false(is.na(parcelles_coupes(parc(), s, 0.7)$date_coupe[1]))
})

test_that("accord : une UGF coupee", {
  meta <- list(chm_source = "spot",
               chm_coupes = list(statut = "ok", ids = list("u1")))
  expect_match(chm_coupes_resume(meta, get_i18n("fr")), "^1 UGF coup\u00e9e ")
})

test_that("relecture en echec hors ligne : on reessaie dans la session", {
  essais <- 0L
  withr::local_options(nemetonshiny.vol_retry_s = 0.05)
  testthat::local_mocked_bindings(
    .lidar_date_vol_async = function(...) {
      essais <<- essais + 1L
      promises::promise_resolve(
        if (essais == 1L) panne() else as.Date("2021-07-20"))
    },
    update_project_metadata = function(...) invisible(NULL))
  app_state <- shiny::reactiveValues(language = "fr", current_project = NULL)
  suppressWarnings(shiny::testServer(
    mod_synthesis_server, args = list(app_state = app_state), {
      app_state$current_project <- list(
        id = "p", parcels = parc(), metadata = list(chm_source = "lidar_hd"))
      for (i in 1:60) {
        session$flushReact()
        later::run_now(0.02)
      }
      expect_identical(app_state$current_project$metadata$lidar_date_vol,
                       "2021-07-20")
    }))
  expect_identical(essais, 2L)
})

test_that("part d'un quart : ni le moindre pixel, ni la parcelle entiere", {
  p <- sf::st_sf(ug_id = "p", geometry = sf::st_sfc(sf::st_polygon(list(rbind(
    c(399000, 6345000), c(399030, 6345000), c(399030, 6345030),
    c(399000, 6345030), c(399000, 6345000)))), crs = 2154))
  # 900 m2 : seuil a 225 m2.
  expect_identical(parcelles_coupes(p, sufosat(23060, 10))$date_coupe,
                   as.Date(NA))
  expect_false(is.na(parcelles_coupes(p, sufosat(23060, 20))$date_coupe))
})

test_that("IGN toujours muet : trois reessais, pas plus", {
  essais <- 0L
  withr::local_options(nemetonshiny.vol_retry_s = 0.01)
  testthat::local_mocked_bindings(.lidar_date_vol_async = function(...) {
    essais <<- essais + 1L
    promises::promise_resolve(panne())
  })
  app_state <- shiny::reactiveValues(language = "fr", current_project = NULL)
  suppressWarnings(shiny::testServer(
    mod_synthesis_server, args = list(app_state = app_state), {
      app_state$current_project <- list(
        id = "p", parcels = parc(), metadata = list(chm_source = "lidar_hd"))
      for (i in 1:120) {
        session$flushReact()
        later::run_now(0.02)
      }
    }))
  expect_identical(essais, 4L)
})

test_that("date absente, ancienne connue : badge, coupes et ordre la gardent", {
  i18n <- get_i18n("fr")
  meta <- list(chm_source = "lidar_hd", lidar_date_vol = "2018-07-20")
  expect_match(chm_badge_info(meta, i18n)$label, "07/2018")
  expect_identical(.chm_date_mesure(meta), as.Date("2018-07-20"))
  r <- telecharger(as.Date(NA), connue = "2018-07-20")
  expect_identical(r$res$date_vol, "2018-07-20")
  expect_identical(r$res$chm_source, "spot")
})

test_that("session fermee avant le reessai : rien ne remonte", {
  withr::local_options(nemetonshiny.vol_retry_s = 3)
  testthat::local_mocked_bindings(.lidar_date_vol_async = function(...) {
    promises::promise_resolve(panne())
  })
  app_state <- shiny::reactiveValues(language = "fr", current_project = NULL)
  suppressWarnings(shiny::testServer(
    mod_synthesis_server, args = list(app_state = app_state), {
      app_state$current_project <- list(
        id = "p", parcels = parc(), metadata = list(chm_source = "lidar_hd"))
      for (i in 1:40) {
        session$flushReact()
        later::run_now(0.02)
      }
      # Le reessai est programme, puis la session se ferme.
      expect_false(later::loop_empty())
      session$destroy()
      expect_no_error({
        fin <- Sys.time() + 4
        while (Sys.time() < fin) later::run_now(0.1)
      })
      expect_true(later::loop_empty())
    }))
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
