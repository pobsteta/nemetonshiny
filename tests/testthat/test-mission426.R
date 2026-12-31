# Mission 426 : nemetonsar par defaut, feux retires comme SUFOSAT, un seul bloc.

.meta_choix <- list(sufosat_choisi = list(coupes_source = "sufosat"),
                    neuf = NULL,
                    ancien = list(sufosat = list(window_years = 5)))

test_that("projet neuf : nemetonsar", {
  expect_equal(project_coupes_source(.meta_choix$neuf), "nemetonsar")
})

test_that("projet ancien sans choix : nemetonsar, T3 SUFOSAT a refaire", {
  expect_equal(project_coupes_source(.meta_choix$ancien), "nemetonsar")
  r <- data.frame(.t3_source = "sufosat")
  col <- "indicateur_t3_coupes_rases"
  expect_equal(.coupes_stale(r, col, .meta_choix$ancien), col)
  b <- as.character(t3_source_banner(r, col, get_i18n("fr"), .meta_choix$ancien))
  expect_match(paste(b, collapse = ""), "SUFOSAT ne couvre pas 2026", fixed = TRUE)
})

test_that("SUFOSAT choisi : respecte, rien a refaire, cle inchangee", {
  m <- .meta_choix$sufosat_choisi
  expect_equal(project_coupes_source(m), "sufosat")
  expect_length(.coupes_stale(data.frame(.t3_source = "sufosat"),
                              "indicateur_t3_coupes_rases", m), 0L)
  withr::with_tempdir({
    dir.create("data")
    writeLines("x", "data/parcels.gpkg")
    sans <- .cle_etape_indicateurs(getwd(), list())
    choisi <- .cle_etape_indicateurs(getwd(), m)
    expect_false(identical(sans, choisi))
  })
})

# Carte radar inventee : deux objets de 1 ha (pixels de 1 m), 2024.
.radar_invente <- function(dir) {
  dir.create(dir, recursive = TRUE)
  o <- terra::rast(xmin = 0, xmax = 300, ymin = 0, ymax = 100, res = 1,
                   crs = "EPSG:2154")
  x <- terra::xFromCell(o, seq_len(terra::ncell(o)))
  terra::values(o) <- ifelse(x < 100, 1L, ifelse(x >= 200, 2L, NA))
  names(o) <- "objets"
  terra::writeRaster(o, file.path(dir, "objets.tif"), datatype = "INT4S")
  d <- o * 0 + 24100
  names(d) <- "dates"
  terra::writeRaster(d, file.path(dir, "dates.tif"), datatype = "INT4S")
  p <- terra::as.polygons(o)
  p$identifiant <- p$objets
  p$date_mediane <- 24100
  terra::writeVector(p, file.path(dir, "objets.gpkg"))
  file.path(dir, "dates.tif")
}

.feux <- function(annee) {
  carre <- function(x0, x1) sf::st_polygon(list(cbind(
    c(x0, x1, x1, x0, x0), c(0, 0, 100, 100, 0))))
  sf::st_sf(annee = c(annee, annee),
            geometry = sf::st_sfc(carre(0, 75), carre(200, 274), crs = 2154))
}

test_that("objet brule a 75 % retire, a 74 % garde, carte radar intacte", {
  skip_if_not_installed("nemetonsar")
  withr::with_tempdir({
    f <- .radar_invente(file.path(getwd(), "radar"))
    avant <- tools::md5sum(list.files("radar", full.names = TRUE))
    for (an in c(2024L, 2023L)) {  # annee de la detection et la precedente
      out <- .coupes_masquer_feux(f, .feux(an))
      d <- terra::rast(out)
      expect_true(is.na(terra::extract(d, cbind(50, 50))[1, 1]))
      expect_equal(terra::extract(d, cbind(250, 50))[1, 1], 24100)
    }
    # Coupe de recuperation bien plus tardive que le feu : comptee.
    expect_equal(.coupes_masquer_feux(f, .feux(2022L)), f)
    expect_equal(tools::md5sum(list.files("radar", full.names = TRUE)), avant)
  })
})

test_that("EFFIS en panne : dit, T3 rendu, refait ensuite ; zero feu n'est pas une panne", {
  withr::with_tempdir({
    aoi <- .feux(2024L)
    testthat::local_mocked_bindings(
      .coupes_nemetonsar_dates = function(...) "d.tif",
      .coupes_lire_dates = identity,
      .coupes_moteur_feux = function(...) stop("503"))
    x <- .coupes_couche_t3(list(), getwd(), aoi, annee = 2026L)
    expect_equal(x$couche$dates, "d.tif")
    expect_equal(x$couche$feux, .FEUX_PANNE)
    expect_match(x$avis$message, "feux non retir")
    r <- data.frame(.t3_source = "nemetonsar", .t3_feux = .FEUX_PANNE,
                    .t3_version = .evt_version("nemetonsar"))
    col <- "indicateur_t3_coupes_rases"
    expect_length(.coupes_stale(r, col, list(), getwd(), aoi), 0L)
    expect_match(paste(as.character(t3_source_banner(r, col, get_i18n("fr"))),
                       collapse = ""), "Feux non retir")
    unlink("cache", recursive = TRUE)  # panne oubliee : EFFIS est revenu

    testthat::local_mocked_bindings(
      .coupes_moteur_feux = function(...) .feux(2024L)[0, ])
    expect_equal(.coupes_stale(r, col, list(), getwd(), aoi), col)
    y <- .coupes_couche_t3(list(), getwd(), aoi, annee = 2026L)
    expect_equal(y$couche$feux, "aucun_feu")
    expect_null(y$avis)
    expect_equal(.coupes_feux_cle(getwd(), aoi), "aucun_feu")
  })
})

test_that("un feu ajoute par EFFIS fait refaire T3 et change la cle", {
  feux <- .feux(2024L)[1, ]
  testthat::local_mocked_bindings(.coupes_feux = function(...) feux,
                                  .coupes_feux_lire = function(...) feux)
  col <- "indicateur_t3_coupes_rases"
  r <- data.frame(.t3_source = "nemetonsar",
                  .t3_version = .evt_version("nemetonsar"),
                  .t3_feux = .coupes_feux_empreinte(feux))
  expect_length(.coupes_stale(r, col, list(), "p", .feux(2024L)), 0L)
  avant <- .coupes_feux_cle("p", NULL)
  feux <- .feux(2024L)
  expect_equal(.coupes_stale(r, col, list(), "p", .feux(2024L)), col)
  expect_false(identical(avant, .coupes_feux_cle("p", NULL)))
})

test_that("le temoin de l'ICD garde les feux et les oublie avant un calcul", {
  withr::with_tempdir({
    rd <- file.path(getwd(), "icd")
    .icd_ecrire_temoin(rd, 1L, nemeton::icd_poids_defaut(), 2025L, 2025,
                       source_coupes = "nemetonsar", feux = .FEUX_PANNE)
    expect_equal(icd_feux(rd, 1L), .FEUX_PANNE)
    .icd_oublier_coupes(rd, 1L)
    expect_true(is.na(icd_feux(rd, 1L)))
  })
  expect_match(.evt_ligne_coupes_icd("nemetonsar", .FEUX_PANNE)[1], "Feux non retir")
})

test_that("bloc unique : rien n'est enregistre sans le bouton", {
  source_ecrite <- NULL
  reglages <- NULL
  testthat::local_mocked_bindings(
    theia_api_key_configured = function() TRUE,
    set_project_coupes_source = function(pid, source) source_ecrite <<- source,
    set_project_sufosat = function(pid, ...) reglages <<- list(...),
    load_project = function(...) NULL)
  shiny::testServer(mod_sources_config_server, args = list(
    app_state = shiny::reactiveValues(
      language = "fr", project_id = "p1",
      current_project = list(id = "p1", metadata = list()))
  ), {
    session$setInputs(x = 1)
    html <- paste(as.character(output$coupes_block), collapse = " ")
    expect_match(html, "coupes_source")
    expect_match(html, "sufosat_save")
    session$setInputs(coupes_source = "sufosat")
    expect_null(source_ecrite)
    session$setInputs(sufosat_enabled = TRUE, sufosat_window = 5,
                      sufosat_min_proba = 0.9, sufosat_save = 1)
    expect_equal(source_ecrite, "sufosat")
    expect_equal(reglages$window_years, 5)
  })
})
