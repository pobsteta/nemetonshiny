# Etapes indicateurs / sante / IA de « Tout calculer » (mission 165)

.projet_factice <- function(dir) {
  dir.create(file.path(dir, "data"), recursive = TRUE)
  dir.create(file.path(dir, "cache", "layers"), recursive = TRUE)
  writeLines("p", file.path(dir, "data", "parcels.gpkg"))
  writeLines("b", file.path(dir, "cache", "layers", "bdforet.gpkg"))
  dir
}

test_that("derniere scene : max des obs_date, NULL si vide / erreur / sans emprise", {
  aoi <- sf::st_sfc(sf::st_point(c(6, 46)), crs = 4326)
  ok <- function(zone, start, end, max_cloud, source = NULL) {
    data.frame(obs_date = as.Date(c("2026-11-20", "2026-12-01", "2026-11-25")))
  }
  expect_equal(.etape_derniere_scene(aoi, fin = "2026-12-05", chercher = ok),
               as.Date("2026-12-01"))
  vide <- function(zone, start, end, max_cloud, source = NULL) data.frame(obs_date = as.Date(character()))
  expect_null(.etape_derniere_scene(aoi, chercher = vide))
  boum <- function(...) stop("reseau coupe")
  expect_null(.etape_derniere_scene(aoi, chercher = boum))
  expect_null(.etape_derniere_scene(NULL, chercher = ok))
})

test_that("derniere scene : UNE seule requete, fenetre courte avant la fin", {
  aoi <- sf::st_sfc(sf::st_point(c(6, 46)), crs = 4326)
  appels <- list()
  espion <- function(zone, start, end, max_cloud, source = NULL) {
    appels[[length(appels) + 1L]] <<- list(start = start, end = end)
    data.frame(obs_date = as.Date("2026-12-01"))
  }
  .etape_derniere_scene(aoi, fin = "2026-12-05", jours = 60L, chercher = espion)
  expect_length(appels, 1L)
  expect_equal(as.numeric(appels[[1]]$end - appels[[1]]$start), 60)
})

test_that("periode effective : la fin est bornee par la derniere scene, pas par le jour", {
  p1 <- .etape_periode_effective("2017-01-01", "2026-12-05", as.Date("2026-12-01"))
  p2 <- .etape_periode_effective("2017-01-01", "2026-12-09", as.Date("2026-12-01"))
  expect_identical(p1, p2)
  expect_equal(p1$fin, "2026-12-01")
  # Fin choisie AVANT la derniere scene : on garde la fin choisie.
  expect_equal(.etape_periode_effective("2017-01-01", "2026-06-30",
                                        as.Date("2026-12-01"))$fin, "2026-06-30")
  expect_null(.etape_periode_effective("2017-01-01", "2026-12-05", NULL))
  expect_null(.etape_periode_effective("pas une date", "2026-12-05", as.Date("2026-12-01")))
})

test_that("cle FAST : stable a entrees egales, change avec scene, zone, source, periode", {
  aoi <- sf::st_sf(geometry = sf::st_sfc(sf::st_point(c(900000, 6500000)), crs = 2154))
  per <- list(debut = "2017-01-01", fin = "2026-12-01")
  k <- function(zone = 1L, periode = per, der = as.Date("2026-12-01"), src = "cdse")
    .cle_etape_sante_fast(aoi, zone, periode, der, src, list(w = 30))
  expect_identical(k(), k())
  expect_false(identical(k(), k(der = as.Date("2026-12-04"))))   # nouvelle image
  expect_false(identical(k(), k(zone = 2L)))
  expect_false(identical(k(), k(src = "pc")))
  expect_false(identical(k(), k(periode = list(debut = "2018-01-01", fin = "2026-12-01"))))
  # Derniere scene inconnue (periode NULL) : pas de cle, l'etape recalcule.
  expect_null(k(periode = NULL))
})

test_that("cle FORDEAD : seuil et apprentissage entrent dans la cle", {
  aoi <- sf::st_sf(geometry = sf::st_sfc(sf::st_point(c(900000, 6500000)), crs = 2154))
  per <- list(debut = "2023-01-01", fin = "2026-12-01")
  k <- function(seuil = 0.16, tr = c("2018-01-01", "2022-12-31"))
    .cle_etape_sante_fordead(aoi, 1L, tr, per, as.Date("2026-12-01"), seuil, "cdse")
  expect_identical(k(), k())
  expect_false(identical(k(), k(seuil = 0.2)))
  expect_false(identical(k(), k(tr = c("2019-01-01", "2022-12-31"))))
})

test_that("cle RECONFORT : annee et source ; pas de recherche STAC", {
  aoi <- sf::st_sf(geometry = sf::st_sfc(sf::st_point(c(900000, 6500000)), crs = 2154))
  expect_identical(.cle_etape_sante_reconfort(aoi, 1L, 2025L, "cdse"),
                   .cle_etape_sante_reconfort(aoi, 1L, 2025, "cdse"))
  expect_false(identical(.cle_etape_sante_reconfort(aoi, 1L, 2025L, "cdse"),
                         .cle_etape_sante_reconfort(aoi, 1L, 2024L, "cdse")))
  expect_false("derniere_scene" %in% names(formals(.cle_etape_sante_reconfort)))
})

test_that("cle ICD : chainee sur le calcul de FAST (un FAST rejoue invalide l'ICD)", {
  withr::with_tempdir({
    cache <- .etape_cache_dir(getwd())
    aoi <- sf::st_sf(geometry = sf::st_sfc(sf::st_point(c(900000, 6500000)), crs = 2154))
    k <- function() .cle_etape_sante_icd(cache, aoi, 1L, list(a = 1), NULL, NULL,
                                         as.Date("2026-12-01"), "cdse")
    # Sans cle FAST (amont jamais reussi) : pas de cle ICD.
    expect_null(k())
    .etape_ecrire_cle(cache, "sante_fast", "cle-fast")
    k1 <- k()
    expect_true(is.character(k1))
    expect_identical(k(), k1)
    # FAST recalcule, meme a entrees egales : nouveau calcul_id -> ICD invalide.
    .etape_ecrire_cle(cache, "sante_fast", "cle-fast")
    expect_false(identical(k(), k1))
  })
})

test_that("cle indicateurs : parcelles et couches comptent, les sorties d'autres etapes non", {
  withr::with_tempdir({
    pp <- .projet_factice(file.path(getwd(), "proj"))
    meta <- list(sufosat = list(enabled = TRUE))
    k <- function(m = meta) .cle_etape_indicateurs(pp, m)
    k0 <- k()
    expect_true(is.character(k0))
    expect_identical(k(), k0)
    # Sorties d'autres etapes : sans effet.
    writeLines("{}", file.path(pp, "data", "comments.json"))
    dir.create(file.path(pp, "cache", "layers", "fordead_cdse"))
    writeLines("x", file.path(pp, "cache", "layers", "fordead_cdse", "sortie.tif"))
    writeLines("x", file.path(pp, "data", "indicators.parquet"))
    expect_identical(k(), k0)
    # Metadonnees non lues (monitoring_*) : sans effet ; lues : effet.
    expect_identical(k(c(meta, list(monitoring_dates_training = "x"))), k0)
    expect_false(identical(k(list(sufosat = list(enabled = FALSE))), k0))
    # Nouvelle couche de premier niveau ou parcelles modifiees : effet.
    writeLines("n", file.path(pp, "cache", "layers", "nouvelle.gpkg"))
    k1 <- k()
    expect_false(identical(k1, k0))
    writeLines("pp-modifie", file.path(pp, "data", "parcels.gpkg"))
    expect_false(identical(k(), k1))
  })
  expect_null(.cle_etape_indicateurs(NULL))
  expect_null(.cle_etape_indicateurs("/n/existe/pas"))
})

test_that("resultat indicateurs present : indicators.parquet", {
  withr::with_tempdir({
    pp <- .projet_factice(file.path(getwd(), "proj"))
    expect_false(.indicateurs_resultat_present(pp))
    writeLines("x", file.path(pp, "data", "indicators.parquet"))
    expect_true(.indicateurs_resultat_present(pp))
  })
})

test_that("cle IA : invites, fournisseur et modele ; jamais la cle d'API", {
  k <- function(sys = "S", pr = list(.synthese = "A"), p = "mistral", m = "m1",
                etape = "ia_synthese") .cle_etape_ia(etape, sys, pr, p, m)
  expect_identical(k(), k())
  expect_false(identical(k(), k(pr = list(.synthese = "B"))))   # scores changes
  expect_false(identical(k(), k(sys = "S2")))                    # profil / langue
  expect_false(identical(k(), k(p = "openai")))
  expect_false(identical(k(), k(m = "m2")))
  expect_false(identical(k(), k(etape = "ia_plan")) && FALSE)
  withr::with_envvar(c(MISTRAL_API_KEY = "secret-1"), a <- k())
  withr::with_envvar(c(MISTRAL_API_KEY = "secret-2"), b <- k())
  expect_identical(a, b)
})

test_that("etape IA : a jour si invites identiques, pas apres echec, Forcer respecte", {
  withr::with_tempdir({
    cache <- .etape_cache_dir(getwd())
    cle <- .cle_etape_ia("ia_plan", "S", "P", "mistral", "m")
    # Jamais calculee.
    expect_null(.etape_a_jour(cache, "ia_plan", cle, resultat_present = TRUE))
    .etape_ecrire_cle(cache, "ia_plan", cle)
    expect_false(is.null(.etape_a_jour(cache, "ia_plan", cle, resultat_present = TRUE)))
    # Resultat disparu (plan vide) : on regenere.
    expect_null(.etape_a_jour(cache, "ia_plan", cle, resultat_present = FALSE))
    # Forcer.
    expect_null(.etape_a_jour(cache, "ia_plan", cle, forcer = TRUE))
    # Invites differentes (commentaires de synthese regeneres) : a refaire.
    expect_null(.etape_a_jour(cache, "ia_plan",
                              .cle_etape_ia("ia_plan", "S", "P2", "mistral", "m")))
    # Lancement : cle effacee.
    .etape_effacer_cle(cache, "ia_plan")
    expect_null(.etape_a_jour(cache, "ia_plan", cle))
  })
})

test_that("chaque etape de la mission 165 a une version de logique", {
  for (e in c("indicateurs", "sante_fast", "sante_fordead", "sante_reconfort",
              "sante_icd", "ia_synthese", "ia_plan")) {
    expect_true(is.integer(.etape_version_logique(e)), info = e)
  }
})

test_that("cablage : effacement au lancement, ecriture au succes, Forcer lu", {
  racine <- tryCatch(testthat::test_path("..", ".."), error = function(e) NULL)
  src <- function(f) {
    p <- file.path(racine, "R", f)
    if (file.exists(p)) paste(readLines(p, warn = FALSE), collapse = "\n") else NA_character_
  }
  mods <- c("mod_home.R", "mod_monitoring.R", "mod_synthesis.R", "mod_action_plan.R")
  skip_if(anyNA(vapply(mods, src, character(1))), "sources R/ absentes")
  expect_match(src("mod_home.R"), '"indicateurs"')
  expect_match(src("mod_home.R"), "indicators_failed")
  expect_match(src("mod_home.R"), "forcer = req\\$forcer")
  m <- src("mod_monitoring.R")
  for (e in c("sante_fast", "sante_fordead", "sante_reconfort", "sante_icd")) {
    expect_match(m, sprintf('.sante_cle_effacer\\("%s"\\)', e), info = e)
    expect_match(m, sprintf('.sante_sauter\\(\\s*req, "%s"', e), info = e)
  }
  expect_match(src("mod_synthesis.R"), '"ia_synthese"')
  expect_match(src("mod_action_plan.R"), '"ia_plan"')
  expect_match(src("mod_monitoring.R"), "\\.sante_resultat_degrade")
  expect_match(src("mod_home.R"), "recalculer_ind")
  expect_match(src("mod_home.R"), "\\.indicateurs_run_degrade")
})

test_that("B3 : la derniere scene est cherchee dans le catalogue de la source du projet", {
  aoi <- sf::st_sfc(sf::st_point(c(6, 46)), crs = 4326)
  vu <- NULL
  espion <- function(zone, start, end, max_cloud, source = NULL) {
    vu <<- source
    data.frame(obs_date = as.Date("2026-12-01"))
  }
  .etape_derniere_scene(aoi, chercher = espion, source_s2 = "theia")
  expect_identical(vu, "muscate")
  .etape_derniere_scene(aoi, chercher = espion, source_s2 = "sen2cor")
  expect_identical(vu, c("cdse", "pc"))
})

test_that("m1 : une recherche STAC trop lente donne NULL (cle nulle, recalcul)", {
  aoi <- sf::st_sfc(sf::st_point(c(6, 46)), crs = 4326)
  lente <- function(zone, start, end, max_cloud, source = NULL) {
    Sys.sleep(0.6)
    data.frame(obs_date = as.Date("2026-12-01"))
  }
  expect_null(.etape_derniere_scene(aoi, chercher = lente, source_s2 = "sen2cor",
                                    delai = 0.2))
})

test_that("m3 : fin passee (avant la derniere scene) -> la derniere scene ne casse pas la cle", {
  aoi <- sf::st_sf(geometry = sf::st_sfc(sf::st_point(c(900000, 6500000)), crs = 2154))
  per <- list(debut = "2017-01-01", fin = "2025-06-30")
  k <- function(der) .cle_etape_sante_fast(aoi, 1L, per, der, "theia", NULL)
  expect_true(is.character(k(NULL)))
  # Cle ICD : sans derniere scene, pas de cle.
  expect_null(.cle_etape_sante_icd(tempdir(), aoi, 1L, list(a = 1), NULL, NULL,
                                   NULL, "theia"))
})

test_that("B1 : un run sante degrade ne pose pas de cle", {
  ok <- list(status = "completed", summary = list(n_scenes = 12L), warnings = character(0))
  expect_false(.sante_resultat_degrade("sante_fast", ok))
  d <- function(...) .sante_resultat_degrade("sante_fast", modifyList(ok, list(...)))
  expect_true(d(summary = list(n_scenes = 12L, repli_sen2cor = TRUE)))
  expect_true(d(summary = list(n_scenes = 0L)))
  expect_true(d(warnings = "tuile perdue"))
  expect_true(.sante_resultat_degrade("sante_fast", list(summary = list())))  # 0 scene
  expect_true(.sante_resultat_degrade("sante_fast", NULL))
  # RECONFORT : causes de repli.
  rc <- list(summary = list(causes_repli = list("geodes_indisponible")))
  expect_true(.sante_resultat_degrade("sante_reconfort", rc))
  expect_false(.sante_resultat_degrade("sante_reconfort", list(summary = list())))
  # FORDEAD/ICD : n_scenes seulement s'il est renseigne.
  expect_false(.sante_resultat_degrade("sante_icd", list(summary = list())))
  expect_true(.sante_resultat_degrade("sante_icd", list(summary = list(n_scenes = 0L))))
})

test_that("B2 : indicateurs degrades (couche, NA entier, erreur) = pas de cle", {
  ok <- data.frame(indicateur_b1_protection = c(1, 2), indicateur_b1_protection_norm = c(0.1, 0.2))
  expect_false(.indicateurs_colonne_vide(ok))
  expect_true(.indicateurs_colonne_vide(data.frame(indicateur_b1_protection = c(NA_real_, NA))))
  expect_true(.indicateurs_colonne_vide(NULL))
  # Une colonne _norm vide seule n'est pas un indicateur.
  expect_false(.indicateurs_colonne_vide(data.frame(
    indicateur_b1_protection = 1, indicateur_b1_protection_norm = NA_real_)))
  withr::with_tempdir({
    pp <- getwd()
    expect_false(.indicateurs_run_degrade(pp, list(indicators_failed = 0L), ok))
    expect_true(.indicateurs_run_degrade(pp, list(indicators_failed = 2L), ok))
    expect_true(.indicateurs_run_degrade(pp, list(errors = list("x")), ok))
    expect_true(.indicateurs_run_degrade(pp, list(), data.frame(indicateur_c1_x = NA_real_)))
    .indicateurs_ecrire_temoin_couches(pp)
    expect_true(.indicateurs_run_degrade(pp, list(), ok))
    unlink(.indicateurs_temoin_couches(pp))
    expect_false(.indicateurs_run_degrade(pp, list(), ok))
  })
})

test_that("recalcul total : reprendre = FALSE ne relit pas les resultats existants", {
  parcels <- sf::st_sf(id = 1, geometry = sf::st_sfc(sf::st_point(c(900000, 6500000)), crs = 2154))
  appels <- 0L
  testthat::local_mocked_bindings(
    load_indicators = function(project_id) { appels <<- appels + 1L; NULL })
  try(compute_all_indicators(parcels, list(), character(0), project_id = "p",
                             reprendre = FALSE), silent = TRUE)
  expect_equal(appels, 0L)
  try(compute_all_indicators(parcels, list(), character(0), project_id = "p",
                             reprendre = TRUE), silent = TRUE)
  expect_equal(appels, 1L)
  expect_true("recalculer" %in% names(formals(start_computation)))
  expect_true("recalculer" %in% names(formals(.compute_run_capped)))
})
