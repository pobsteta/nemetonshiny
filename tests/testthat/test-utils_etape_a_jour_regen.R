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
  expect_true(nemetonshiny:::.etape_regen_moteur_degrade(list(warnings = "microclimf saute")))
  expect_false(nemetonshiny:::.etape_regen_moteur_degrade(list(warnings = character(0))))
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

test_that("regen_gel : annees, rayon, MNT changes -> relance ; amont absent -> pas de cle", {
  pp <- .regen_env()
  cd <- nemetonshiny:::.regen_etape_cache_dir(pp)
  an <- list(moyenne = 2018L, canicule = 2022L)
  # Amont sans cle : la cle du gel n'est pas calculable -> recalcule.
  expect_null(nemetonshiny:::.cle_etape_regen_gel(cd, .regen_aoi(), pp, an, 25000))
  nemetonshiny:::.etape_ecrire_cle(
    cd, "regen_annees", nemetonshiny:::.cle_etape_regen_annees(.regen_aoi(), pp))
  cle <- nemetonshiny:::.cle_etape_regen_gel(cd, .regen_aoi(), pp, an, 25000)
  expect_type(cle, "character")
  nemetonshiny:::.etape_ecrire_cle(cd, "regen_gel", cle)
  k <- function(...) nemetonshiny:::.cle_etape_regen_gel(cd, .regen_aoi(), pp, ...)
  expect_false(is.null(nemetonshiny:::.etape_a_jour(cd, "regen_gel", cle)))
  expect_null(nemetonshiny:::.etape_a_jour(
    cd, "regen_gel", k(list(moyenne = 2017L, canicule = 2022L), 25000)))
  expect_null(nemetonshiny:::.etape_a_jour(cd, "regen_gel", k(an, 30000)))
  expect_null(nemetonshiny:::.etape_a_jour(
    cd, "regen_gel", nemetonshiny:::.cle_etape_regen_gel(cd, .regen_aoi(6.1), pp, an, 25000)))
  # Un MNT ecrit ou remplace change la cle.
  writeLines("x", file.path(pp, "lidar_mnt_mosaic.tif"))
  expect_null(nemetonshiny:::.etape_a_jour(cd, "regen_gel", k(an, 25000)))
})

test_that("regeneration : seul ce que le moteur lit entre dans la cle", {
  pp <- .regen_env()
  cd <- nemetonshiny:::.regen_etape_cache_dir(pp)
  nemetonshiny:::.etape_ecrire_cle(
    cd, "regen_annees", nemetonshiny:::.cle_etape_regen_annees(.regen_aoi(), pp))
  aoi <- sf::st_sf(ug_id = "u1", geometry = .regen_aoi())
  k <- function(cfg, a = aoi) nemetonshiny:::.cle_etape_regeneration(cd, a, pp, cfg)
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

test_that("chainage : une detection d'annees refaite (meme entrees) invalide gel et moteur", {
  pp <- .regen_env()
  cd <- nemetonshiny:::.regen_etape_cache_dir(pp)
  aoi <- sf::st_sf(ug_id = "u1", geometry = .regen_aoi())
  cle_a <- nemetonshiny:::.cle_etape_regen_annees(.regen_aoi(), pp)
  nemetonshiny:::.etape_ecrire_cle(cd, "regen_annees", cle_a)
  an <- list(moyenne = 2018L, canicule = 2022L)
  nemetonshiny:::.etape_ecrire_cle(cd, "regen_gel",
    nemetonshiny:::.cle_etape_regen_gel(cd, .regen_aoi(), pp, an, 25000))
  nemetonshiny:::.etape_ecrire_cle(cd, "regeneration",
    nemetonshiny:::.cle_etape_regeneration(cd, aoi, pp, .regen_cfg()))
  g <- function() nemetonshiny:::.etape_a_jour(cd, "regen_gel",
    nemetonshiny:::.cle_etape_regen_gel(cd, .regen_aoi(), pp, an, 25000))
  m <- function() nemetonshiny:::.etape_a_jour(cd, "regeneration",
    nemetonshiny:::.cle_etape_regeneration(cd, aoi, pp, .regen_cfg()))
  expect_false(is.null(g())); expect_false(is.null(m()))
  # Amont recalcule, entrees egales : nouveau calcul_id.
  nemetonshiny:::.etape_ecrire_cle(cd, "regen_annees", cle_a)
  expect_null(g()); expect_null(m())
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
  testthat::local_mocked_bindings(
    .etape_identite_eobs = function(project_path, var) "autre", .package = "nemetonshiny")
  expect_null(aj("eobs")); expect_false(is.null(aj("chelsa")))
})
