# Etapes reGeneration de « Tout calculer » : regen_annees, regen_gel,
# regeneration, regen_climat (mission 164). Mecanisme : test-utils_etape_a_jour.R.

.regen_aoi <- function(x = 6) sf::st_sfc(sf::st_point(c(x, 46)), crs = 4326)

.regen_cfg <- function(...) {
  base <- list(year_moyenne = 2018L, year_canicule = 2022L, forest_type = "feuillu",
               forcing = "safran", ewm = NULL, rooting_depth_cm = NULL,
               lai_max = NULL, budburst = NULL, leaf_fall = NULL, resolution = "2")
  modifyList(base, list(...), keep.null = TRUE)
}

# Projet factice + E-OBS fige : les cles ne dependent d'aucun fichier reel.
.regen_env <- function(env = parent.frame()) {
  pp <- withr::local_tempdir(.local_envir = env)
  testthat::local_mocked_bindings(
    .etape_identite_eobs = function(project_path, var) paste0("nc-", var),
    .etape_identite_eobs_mensuel = function(var, version = "33.0e") paste0("mens-", var),
    regen_cds_credentials_ready = function() TRUE,
    .etape_versions_moteurs = function(...) list(nemeton = "1"),
    .package = "nemetonshiny", .env = env)
  pp
}

test_that("regen_annees : cle identique -> sautee, annees rendues a l'aval", {
  pp <- .regen_env()
  cd <- nemetonshiny:::.regen_etape_cache_dir(pp)
  cle <- nemetonshiny:::.cle_etape_regen_annees(.regen_aoi(), pp)
  expect_type(cle, "character")
  nemetonshiny:::.etape_ecrire_cle(cd, "regen_annees", cle,
                                   extra = list(moyenne = 2017L, canicule = 2022L))
  date <- nemetonshiny:::.etape_a_jour(
    cd, "regen_annees", cle,
    resultat_present = !is.null(nemetonshiny:::.etape_regen_annees_gardees(cd)))
  expect_match(date, "^\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}$")
  expect_identical(nemetonshiny:::.etape_regen_annees_gardees(cd),
                   list(moyenne = 2017L, canicule = 2022L))
})

test_that("regen_annees : emprise, fichier E-OBS, fenetre, logique changes -> relance", {
  pp <- .regen_env()
  cd <- nemetonshiny:::.regen_etape_cache_dir(pp)
  cle <- nemetonshiny:::.cle_etape_regen_annees(.regen_aoi(), pp)
  nemetonshiny:::.etape_ecrire_cle(cd, "regen_annees", cle,
                                   extra = list(moyenne = 2017L, canicule = 2022L))
  a_jour <- function(k) nemetonshiny:::.etape_a_jour(cd, "regen_annees", k)
  expect_false(is.null(a_jour(cle)))
  expect_null(a_jour(nemetonshiny:::.cle_etape_regen_annees(.regen_aoi(6.1), pp)))
  expect_null(a_jour(nemetonshiny:::.cle_etape_regen_annees(.regen_aoi(), pp, year_window = 5L)))
  # Nouvelle annee civile : la fenetre E-OBS avance, la cle change (peremption).
  testthat::local_mocked_bindings(
    .regen_eobs_years = function(...) 1990:2030, .package = "nemetonshiny")
  expect_null(a_jour(nemetonshiny:::.cle_etape_regen_annees(.regen_aoi(), pp)))
})

test_that("regen_annees : fichier E-OBS tx remplace ou version de logique -> relance", {
  pp <- withr::local_tempdir()
  cd <- nemetonshiny:::.regen_etape_cache_dir(pp)
  testthat::local_mocked_bindings(
    .etape_versions_moteurs = function(...) list(nemeton = "1"), .package = "nemetonshiny")
  testthat::local_mocked_bindings(
    .etape_identite_eobs = function(project_path, var) "nc-v1", .package = "nemetonshiny")
  cle <- nemetonshiny:::.cle_etape_regen_annees(.regen_aoi(), pp)
  nemetonshiny:::.etape_ecrire_cle(cd, "regen_annees", cle)
  testthat::local_mocked_bindings(
    .etape_identite_eobs = function(project_path, var) "nc-v2", .package = "nemetonshiny")
  expect_null(nemetonshiny:::.etape_a_jour(
    cd, "regen_annees", nemetonshiny:::.cle_etape_regen_annees(.regen_aoi(), pp)))
  testthat::local_mocked_bindings(
    .etape_identite_eobs = function(project_path, var) "nc-v1",
    .etape_version_logique = function(etape) 99L, .package = "nemetonshiny")
  expect_null(nemetonshiny:::.etape_a_jour(
    cd, "regen_annees", nemetonshiny:::.cle_etape_regen_annees(.regen_aoi(), pp)))
})

test_that("pas de cle sur resultat degrade ; cle effacee au lancement ; Forcer relance", {
  pp <- .regen_env()
  cd <- nemetonshiny:::.regen_etape_cache_dir(pp)
  # Gel : seul `calculated` est un succes.
  expect_true(nemetonshiny:::.etape_regen_gel_degrade(NULL))
  expect_true(nemetonshiny:::.etape_regen_gel_degrade(list(r7_status = "skipped_no_tmin")))
  expect_false(nemetonshiny:::.etape_regen_gel_degrade(list(r7_status = "calculated")))
  # Moteur : tout avertissement degrade.
  expect_true(nemetonshiny:::.etape_regen_moteur_degrade(NULL))
  expect_true(nemetonshiny:::.etape_regen_moteur_degrade(
    list(warnings = "microclimf saute", cached = "sensibilite")))
  # Microclimf saute par repli (grille LiDAR / cle CDS absente) : rien dans
  # `warnings`, mais pas de `sensibilite` -> degrade.
  expect_true(nemetonshiny:::.etape_regen_moteur_degrade(
    list(warnings = character(0), cached = character(0))))
  expect_true(nemetonshiny:::.etape_regen_moteur_degrade(
    list(warnings = character(0), cached = "biljou")))
  expect_false(nemetonshiny:::.etape_regen_moteur_degrade(
    list(warnings = character(0), cached = c("sensibilite", "biljou"))))
  # Un degrade n'ecrit pas de cle : rien a lire, l'etape recalcule.
  cle <- nemetonshiny:::.cle_etape_regen_annees(.regen_aoi(), pp)
  expect_null(nemetonshiny:::.etape_a_jour(cd, "regen_annees", cle))
  # Cle ecrite, puis lancement : effacee, un echec ne laisse rien « a jour ».
  nemetonshiny:::.etape_ecrire_cle(cd, "regen_annees", cle)
  expect_false(is.null(nemetonshiny:::.etape_a_jour(cd, "regen_annees", cle)))
  expect_null(nemetonshiny:::.etape_a_jour(cd, "regen_annees", cle, forcer = TRUE))
  nemetonshiny:::.etape_effacer_cle(cd, "regen_annees")
  expect_null(nemetonshiny:::.etape_a_jour(cd, "regen_annees", cle))
})

test_that("regen_gel : annees, rayon, MNT changes -> relance", {
  pp <- .regen_env()
  cd <- nemetonshiny:::.regen_etape_cache_dir(pp)
  an <- list(moyenne = 2018L, canicule = 2022L)
  cle <- nemetonshiny:::.cle_etape_regen_gel(.regen_aoi(), pp, an, 25000)
  expect_type(cle, "character")
  nemetonshiny:::.etape_ecrire_cle(cd, "regen_gel", cle)
  k <- function(...) nemetonshiny:::.cle_etape_regen_gel(.regen_aoi(), pp, ...)
  expect_false(is.null(nemetonshiny:::.etape_a_jour(cd, "regen_gel", cle)))
  expect_null(nemetonshiny:::.etape_a_jour(
    cd, "regen_gel", k(list(moyenne = 2017L, canicule = 2022L), 25000)))
  expect_null(nemetonshiny:::.etape_a_jour(cd, "regen_gel", k(an, 30000)))
  expect_null(nemetonshiny:::.etape_a_jour(
    cd, "regen_gel", nemetonshiny:::.cle_etape_regen_gel(.regen_aoi(6.1), pp, an, 25000)))
  # Un MNT ecrit ou remplace change la cle.
  writeLines("x", file.path(pp, "lidar_mnt_mosaic.tif"))
  expect_null(nemetonshiny:::.etape_a_jour(cd, "regen_gel", k(an, 25000)))
})

test_that("regeneration : seul ce que le moteur lit entre dans la cle", {
  pp <- .regen_env()
  cd <- nemetonshiny:::.regen_etape_cache_dir(pp)
  aoi <- sf::st_sf(ug_id = "u1", geometry = .regen_aoi())
  k <- function(cfg, a = aoi) nemetonshiny:::.cle_etape_regeneration(a, pp, cfg)
  cle <- k(.regen_cfg())
  expect_type(cle, "character")   # ewm NULL (SoilGrids) ne rend pas la cle NULL
  nemetonshiny:::.etape_ecrire_cle(cd, "regeneration", cle)
  ok <- function(cfg, a = aoi) nemetonshiny:::.etape_a_jour(cd, "regeneration", k(cfg, a))
  expect_false(is.null(ok(.regen_cfg())))
  expect_null(ok(.regen_cfg(resolution = "5")))
  expect_null(ok(.regen_cfg(ewm = 120)))          # sol uniforme force
  expect_null(ok(.regen_cfg(forcing = "era5")))
  expect_null(ok(.regen_cfg(year_canicule = 2019L)))
  expect_null(ok(.regen_cfg(), sf::st_sf(ug_id = "u2", geometry = .regen_aoi())))
  # Une dalle LiDAR de plus (grille de vegetation) invalide.
  dir.create(file.path(pp, "cache", "layers", "lidar_nuage"), recursive = TRUE)
  writeLines("x", file.path(pp, "cache", "layers", "lidar_nuage", "a.laz"))
  expect_null(ok(.regen_cfg()))
})

test_that("regeneration : etat de la cle CDS et dossiers lidar_mnt / lidar_mnh dans la cle", {
  pp <- .regen_env()
  cd <- nemetonshiny:::.regen_etape_cache_dir(pp)
  aoi <- sf::st_sf(ug_id = "u1", geometry = .regen_aoi())
  cle <- nemetonshiny:::.cle_etape_regeneration(aoi, pp, .regen_cfg())
  nemetonshiny:::.etape_ecrire_cle(cd, "regeneration", cle)
  ok <- function() nemetonshiny:::.etape_a_jour(
    cd, "regeneration", nemetonshiny:::.cle_etape_regeneration(aoi, pp, .regen_cfg()))
  expect_false(is.null(ok()))
  # Cle CDS retiree : ERA5 / microclimf ne tourneraient plus -> relance.
  testthat::local_mocked_bindings(regen_cds_credentials_ready = function() FALSE,
                                  .package = "nemetonshiny")
  expect_null(ok())
  testthat::local_mocked_bindings(regen_cds_credentials_ready = function() TRUE,
                                  .package = "nemetonshiny")
  expect_false(is.null(ok()))
  # Une dalle MNT ou MNH apparait : la grille change -> relance.
  for (d in c("lidar_mnt", "lidar_mnh")) {
    dd <- file.path(pp, "cache", "layers", d)
    dir.create(dd, recursive = TRUE)
    writeLines("x", file.path(dd, "a.tif"))
    expect_null(ok())
    nemetonshiny:::.etape_ecrire_cle(
      cd, "regeneration", nemetonshiny:::.cle_etape_regeneration(aoi, pp, .regen_cfg()))
    expect_false(is.null(ok()))
  }
  # Le secret n'entre jamais dans la cle : seul un booleen.
  expect_identical(nemetonshiny:::.etape_identite_dossier_tif(tempdir(), "absent"), "aucun")
})

test_that("pas de chainage sur le calcul_id de regen_annees : memes annees -> gel et moteur restent a jour", {
  pp <- .regen_env()
  cd <- nemetonshiny:::.regen_etape_cache_dir(pp)
  aoi <- sf::st_sf(ug_id = "u1", geometry = .regen_aoi())
  cle_a <- nemetonshiny:::.cle_etape_regen_annees(.regen_aoi(), pp)
  nemetonshiny:::.etape_ecrire_cle(cd, "regen_annees", cle_a)
  an <- list(moyenne = 2018L, canicule = 2022L)
  cg <- function(a = an) nemetonshiny:::.cle_etape_regen_gel(.regen_aoi(), pp, a, 25000)
  cm <- function(cfg = .regen_cfg()) nemetonshiny:::.cle_etape_regeneration(aoi, pp, cfg)
  nemetonshiny:::.etape_ecrire_cle(cd, "regen_gel", cg())
  nemetonshiny:::.etape_ecrire_cle(cd, "regeneration", cm())
  # Detection refaite, memes annees : un moteur de plusieurs heures ne repart pas.
  nemetonshiny:::.etape_ecrire_cle(cd, "regen_annees", cle_a,
                                   extra = list(moyenne = 2018L, canicule = 2022L))
  expect_false(is.null(nemetonshiny:::.etape_a_jour(cd, "regen_gel", cg())))
  expect_false(is.null(nemetonshiny:::.etape_a_jour(cd, "regeneration", cm())))
  # Annees differentes : relance, par les annees EFFECTIVES de la cle.
  expect_null(nemetonshiny:::.etape_a_jour(
    cd, "regen_gel", cg(list(moyenne = 2017L, canicule = 2022L))))
  expect_null(nemetonshiny:::.etape_a_jour(
    cd, "regeneration", cm(.regen_cfg(year_moyenne = 2017L))))
})

test_that("regen_climat : une cle par source, rayon/periode/fichiers E-OBS", {
  pp <- .regen_env()
  cd <- nemetonshiny:::.regen_etape_cache_dir(pp)
  k <- function(s, r = 25, p = c(2006L, 2020L), a = .regen_aoi())
    nemetonshiny:::.cle_etape_regen_climat(a, pp, s, r, p)
  expect_identical(nemetonshiny:::.etape_regen_climat_nom("eobs"), "regen_climat_eobs")
  nemetonshiny:::.etape_ecrire_cle(cd, "regen_climat_eobs", k("eobs"))
  nemetonshiny:::.etape_ecrire_cle(cd, "regen_climat_chelsa", k("chelsa"))
  aj <- function(s, ...) nemetonshiny:::.etape_a_jour(
    cd, nemetonshiny:::.etape_regen_climat_nom(s), k(s, ...))
  expect_false(is.null(aj("eobs"))); expect_false(is.null(aj("chelsa")))
  expect_null(aj("safran"))                        # jamais calculee
  expect_null(aj("eobs", r = 50)); expect_null(aj("chelsa", p = c(2000L, 2020L)))
  expect_null(aj("eobs", a = .regen_aoi(6.1)))
  # Le fichier E-OBS global n'invalide que la source eobs.
  # Seuls les fichiers MENSUELS France lus par le coeur comptent (pas les
  # journaliers tx/rr du cache de detection).
  testthat::local_mocked_bindings(
    .etape_identite_eobs = function(project_path, var) "journalier-change",
    .package = "nemetonshiny")
  expect_false(is.null(aj("eobs")))
  testthat::local_mocked_bindings(
    .etape_identite_eobs_mensuel = function(var, version = "33.0e") "autre",
    .package = "nemetonshiny")
  expect_null(aj("eobs")); expect_false(is.null(aj("chelsa")))
})
