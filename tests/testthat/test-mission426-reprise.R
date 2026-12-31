# Mission 426, reprise 1.
.carre <- function(x0, x1, crs = 2154) sf::st_polygon(list(cbind(
  c(x0, x1, x1, x0, x0), c(0, 0, 100, 100, 0))))
.aoi <- function() sf::st_sf(geometry = sf::st_sfc(
  .carre(850000, 850100) , crs = 2154))
.feu <- function(x0, x1, an = 2026L) sf::st_sf(annee = an,
  geometry = sf::st_sfc(.carre(x0, x1), crs = 2154))
.col <- "indicateur_t3_coupes_rases"

test_that("1. EFFIS muet : le calcul rend la main, sans tuer R", {
  skip_if_not_installed("alphaearthnemeton")
  port <- 11000L + sample.int(2000L, 1L)
  s <- serverSocket(port)
  on.exit(close(s))
  withr::local_options(nemetonshiny.effis_delai = 8,
    nemetonshiny.effis_url = paste0("http://127.0.0.1:", port))
  t0 <- Sys.time()
  expect_null(.coupes_moteur_feux_sur(.aoi()))
  expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 40)
})

test_that("1. la session n'interroge jamais EFFIS", {
  withr::with_tempdir({
    n <- 0L
    testthat::local_mocked_bindings(
      .coupes_moteur_feux = function(...) { n <<- n + 1L; .feu(0, 1) })
    .coupes_feux_cle(getwd(), .aoi())
    expect_equal(n, 0L)
  })
})

test_that("2. une panne est gardee dix minutes ; deux ecritures, une interrogation", {
  withr::with_tempdir({
    n <- 0L
    testthat::local_mocked_bindings(
      .coupes_moteur_feux = function(...) { n <<- n + 1L; stop("503") })
    .coupes_feux(getwd(), .aoi())
    .coupes_feux(getwd(), .aoi())
    expect_equal(n, 1L)
  })
  withr::with_tempdir({
    n <- 0L
    testthat::local_mocked_bindings(
      .coupes_moteur_feux = function(...) { n <<- n + 1L; .feu(0, 1) })
    .coupes_feux(getwd(), .aoi())
    .coupes_feux(getwd(), sf::st_transform(.aoi(), 4326))
    expect_equal(n, 1L)
  })
})

test_that("3. source inconnue : T3 et ICD disent a refaire", {
  d <- stats::setNames(data.frame(0.5), .col)
  b <- paste(as.character(t3_source_banner(d, .col, get_i18n("fr"), list())),
             collapse = "")
  expect_match(b, "refaire")
  expect_match(b, "par d\u00e9faut")
  choisi <- paste(as.character(t3_source_banner(
    d, .col, get_i18n("fr"), list(coupes_source = "nemetonsar"))), collapse = "")
  expect_match(choisi, "refaire")
  expect_false(grepl("par d\u00e9faut", choisi))
  withr::with_tempdir({
    rd <- file.path(getwd(), "icd")
    for (retirees in c(TRUE, FALSE)) {
      .icd_ecrire_temoin(rd, 1L, nemeton::icd_poids_defaut(), 2025L, 2025,
                         coupes_retirees = retirees)
      expect_true("icd_a_refaire" %in% .icd_notes_coupes(rd, 1L, list()))
    }
    .icd_ecrire_temoin(rd, 1L, nemeton::icd_poids_defaut(), 2025L, 2025,
                       coupes_retirees = TRUE, source_coupes = "nemetonsar",
                       feux = "aucun_feu",
                       version_coupes = .evt_version("nemetonsar"))
    expect_length(.icd_notes_coupes(rd, 1L, list()), 0L)
    # 7. Coupes decochees : retirees quand meme de l'ICD, et dit.
    expect_equal(.icd_notes_coupes(rd, 1L, list(sufosat = list(enabled = FALSE))),
                 "icd_coupes_malgre_decoche")
  })
  expect_false(grepl("SUFOSAT", get_i18n("fr")$t("icd_coupes_non_retirees")))
})

test_that("4. panne : derniers feux connus gardes, cle stable, rien a refaire", {
  withr::with_tempdir({
    testthat::local_mocked_bindings(
      .coupes_moteur_feux = function(...) .feu(850000, 850050))
    connus <- .coupes_feux(getwd(), .aoi())
    cle <- .coupes_feux_cle(getwd(), .aoi())
    testthat::local_mocked_bindings(
      .coupes_moteur_feux = function(...) stop("503"))
    garde <- .coupes_feux(getwd(), .aoi(), ttl_s = 0)
    expect_equal(nrow(garde), 1L)
    expect_false(is.null(attr(garde, "connus_au")))
    expect_identical(.coupes_feux_cle(getwd(), .aoi()), cle)
    r <- data.frame(.t3_source = "nemetonsar",
                    .t3_version = .evt_version("nemetonsar"),
                    .t3_feux = .coupes_feux_empreinte(connus))
    expect_length(.coupes_stale(r, .col, list(), getwd(), .aoi()), 0L)
  })
  withr::with_tempdir({
    testthat::local_mocked_bindings(
      .coupes_moteur_feux = function(...) stop("503"))
    a <- .coupes_feux_cle(getwd(), .aoi())
    Sys.sleep(0.01)
    expect_identical(.coupes_feux_cle(getwd(), .aoi()), a)
  })
})

test_that("5. la carte radar est prise sous le verrou d'Evenements", {
  withr::with_tempdir({
    tenu <- NULL
    testthat::local_mocked_bindings(
      .evt_paquets_manquants = function(...) NULL,
      .evt_radar = function(aoi, dir, ...) {
        tenu <<- dir.exists(.evt_verrou(getwd()))
        dir.create(dir, recursive = TRUE, showWarnings = FALSE)
        file.create(file.path(dir, "dates.tif"))
      })
    .coupes_nemetonsar_dates(getwd(), .aoi())
    expect_true(tenu)
    expect_false(dir.exists(.evt_verrou(getwd())))
    .evt_reserver(getwd(), id = "autre")
    tenu <- NULL
    withr::local_options(nemetonshiny.coupes_attente = 1)
    expect_error(.coupes_nemetonsar_dates(getwd(), .aoi()), "occup")
    expect_null(tenu)
  })
})

# Un objet de 1 ha : `ans` = annee de chaque colonne de 1 m.
.radar <- function(ans, mediane) {
  dir.create("radar")
  o <- terra::rast(xmin = 0, xmax = 100, ymin = 0, ymax = 100, res = 1,
                   crs = "EPSG:2154", vals = 1L)
  names(o) <- "objets"
  terra::writeRaster(o, "radar/objets.tif", datatype = "INT4S")
  d <- terra::setValues(o, rep((ans - 2000L) * 1000L + 100L, 100))
  names(d) <- "dates"
  terra::writeRaster(d, "radar/dates.tif", datatype = "INT4S")
  p <- terra::as.polygons(o)
  p$identifiant <- 1L
  p$date_mediane <- (mediane - 2000L) * 1000L + 100L
  terra::writeVector(p, "radar/objets.gpkg")
  file.path(getwd(), "radar", "dates.tif")
}

test_that("6. l'annee la plus representee fait aussi retirer l'objet brule", {
  skip_if_not_installed("nemetonsar")
  retire <- function(ans, mediane, brule = 100) withr::with_tempdir({
    f <- .radar(ans, mediane)
    !identical(.coupes_masquer_feux(f, .feu(0, brule)), f)
  })
  mode26 <- rep(c(2023L, 2025L, 2026L), c(30, 30, 40))
  expect_true(retire(mode26, 2025L))
  expect_true(retire(rep(c(2024L, 2026L), c(50, 50)), 2024L))  # egalite
  expect_false(retire(rep(2024L, 100), 2024L))                 # deux ans avant
  expect_false(retire(mode26, 2025L, brule = 74))
  expect_match(get_i18n("fr")$t("coupes_source_feu"), "plus repr\u00e9sent")
})

test_that("10. projet decoche, cles avec feux, .t3_feux ecrit", {
  off <- list(sufosat = list(enabled = FALSE))
  expect_null(.coupes_stale(data.frame(.t3_source = "nemetonsar"), .col, off,
                            "p", .aoi()) |> (\(x) if (length(x)) x)())
  res <- .coupes_noter_t3(data.frame(a = 1), "nemetonsar",
                          list(feux = "abc", connus_au = "2026-12-01"))
  expect_equal(res$.t3_feux, "abc")
  expect_equal(res$.t3_feux_du, "2026-12-01")
  expect_null(.coupes_noter_t3(res, "sufosat", NULL)$.t3_feux)
  withr::with_tempdir({
    dir.create("data")
    sf::st_write(.aoi(), "data/parcels.gpkg", quiet = TRUE)
    dir.create("cache/layers/lidar_nuage", recursive = TRUE)
    writeLines("x", "cache/layers/a.tif")
    writeLines("x", "cache/layers/lidar_nuage/n.laz")
    testthat::local_mocked_bindings(.etape_cle_amont = function(...) "f")
    meta <- list(lst_urbain = list(buffer_m = 500))
    nsar <- .cle_etape_indicateurs(getwd(), meta)
    suf <- .cle_etape_indicateurs(getwd(), c(meta, coupes_source = "sufosat"))
    expect_false(is.null(nsar))
    expect_false(is.null(suf))
    testthat::local_mocked_bindings(
      .coupes_moteur_feux = function(...) .feu(850000, 850050))
    .coupes_feux(getwd(), .aoi())
    expect_false(identical(.cle_etape_indicateurs(getwd(), meta), nsar))
    expect_identical(
      .cle_etape_indicateurs(getwd(), c(meta, coupes_source = "sufosat")), suf)
    icd <- function(feux) .cle_etape_sante_icd(
      getwd(), .aoi(), 1L, nemeton::icd_poids_defaut(), "bd",
      list(source = "nemetonsar", feux = list(feux)), as.Date("2026-01-01"), "x")
    expect_false(is.null(icd("a")))
    expect_false(identical(icd("a"), icd("b")))
  })
})
