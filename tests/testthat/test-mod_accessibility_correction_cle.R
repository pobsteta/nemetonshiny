# Mission 282 (reprise 1) : le module Accessibilite garde la correction LiDAR
# « a jour » (testServer ; le worker `future` est un plan sequentiel simule).

.cc_units <- function() {
  sf::st_sf(ug_id = "U1", geometry = sf::st_sfc(sf::st_polygon(list(rbind(
    c(6, 46), c(6.001, 46), c(6.001, 46.001), c(6, 46.001), c(6, 46)))), crs = 4326))
}
.cc_state <- function(pp) {
  shiny::reactiveValues(
    current_project = list(id = "p1", path = pp,
                           indicators_sf = .cc_units()),
    language = "fr", pipeline_request = NULL, pipeline_answer = NULL,
    active_main_tab = "terrain", active_terrain_tab = "accessibility")
}
.cc_gpkg <- function(cache_dir, contenu = 1) {
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  d <- sf::st_sf(id = seq_len(contenu), classe = "route", geometry = sf::st_sfc(
    rep(list(sf::st_linestring(rbind(c(0, 0), c(1, 1)))), contenu), crs = 2154))
  sf::st_write(d, nemetonshiny:::.corrected_desserte_path(cache_dir),
               layer = "desserte_corrigee", quiet = TRUE, delete_dsn = TRUE)
}
.cc_mocks <- function(run = NULL, env = parent.frame()) {
  force(env)
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    deny_if_readonly = function(...) FALSE,
    .ensure_async_plan = function(...) invisible(NA_integer_),
    .package = "nemetonshiny", .env = env)
  # helper-fixtures.R remplace future_promise par un resolveur qui rend NULL : on
  # le remplace ici par une evaluation synchrone, en processus, du « worker ».
  testthat::local_mocked_bindings(
    future_promise = function(expr, ...) {
      tryCatch(promises::promise_resolve(expr),
               error = function(e) promises::promise_reject(e))
    },
    .package = "promises", .env = env)
  # Pas de rechargement du paquet dans le « worker » (il effacerait les mocks).
  testthat::local_mocked_bindings(is_dev_package = function(...) FALSE,
                                  .package = "pkgload", .env = env)
  if (!is.null(run)) {
    testthat::local_mocked_bindings(run_desserte_lidar_correction = run,
                                    .package = "nemetonshiny", .env = env)
  }
}
.cc_attendre <- function(session, cond, essais = 300) {
  for (i in seq_len(essais)) {
    later::run_now(0.05); session$flushReact()
    if (isTRUE(cond())) return(TRUE)
  }
  FALSE
}
.cc_requete <- function(forcer = FALSE)
  list(run_id = "r1", step_id = "accessibilite_correction", forcer = forcer,
       ts = Sys.time())

test_that("(b) lancer la correction laisse la cle d'un bon resultat en place", {
  skip_if_not_installed("sf"); skip_if_not_installed("later")
  drapeau <- withr::local_tempfile()   # le mock tourne dans une copie (future)
  .cc_mocks(run = function(...) { writeLines("x", drapeau)
    list(status = "error", reason = "acc_correct_failed") })
  pp <- withr::local_tempdir()
  as <- .cc_state(pp)
  cd <- nemetonshiny:::.accessibility_cache_dir(pp)
  .cc_gpkg(cd)
  shiny::testServer(nemetonshiny:::mod_accessibility_server, args = list(app_state = as), {
    nemetonshiny:::.etape_correction_apres_run(
      cd, list(status = "success"),
      nemetonshiny:::.cle_etape_correction(units_sf(), buffer_m_r(), pp))
    session$setInputs(correct_desserte = 1)
    session$flushReact()
    # Des le lancement, avant la fin du calcul : la cle est toujours la.
    expect_false(is.null(nemetonshiny:::.etape_lire_cle(cd, "accessibilite_correction")))
    expect_true(.cc_attendre(session, function() file.exists(drapeau)))
    .cc_attendre(session, function() !identical(correct_task$status(), "running"))
    # Echec du calcul : l'ancien resultat reste « a jour ».
    expect_false(is.null(nemetonshiny:::.etape_correction_a_jour(
      cd, nemetonshiny:::.cle_etape_correction(units_sf(), buffer_m_r(),
                                               pp))))
  })
})

test_that("(d) fin de calcul degradee : la cle est retiree par le module", {
  skip_if_not_installed("sf"); skip_if_not_installed("later")
  drapeau <- withr::local_tempfile()
  .cc_mocks(run = function(...) { writeLines("x", drapeau)
    list(status = "success", avertissements = "tuiles perdues") })
  pp <- withr::local_tempdir()
  as <- .cc_state(pp)
  cd <- nemetonshiny:::.accessibility_cache_dir(pp)
  .cc_gpkg(cd)
  shiny::testServer(nemetonshiny:::mod_accessibility_server, args = list(app_state = as), {
    nemetonshiny:::.etape_correction_apres_run(
      cd, list(status = "success"),
      nemetonshiny:::.cle_etape_correction(units_sf(), buffer_m_r(), pp))
    session$setInputs(correct_desserte = 1)
    session$flushReact()
    expect_true(.cc_attendre(session, function() file.exists(drapeau)))
    expect_true(.cc_attendre(session, function()
      is.null(nemetonshiny:::.etape_lire_cle(cd, "accessibilite_correction"))))
    # B3 : au « Tout calculer » suivant, le resultat degrade n'est PAS adopte.
    expect_true(file.exists(nemetonshiny:::.etape_cle_fichier(cd, "accessibilite_correction")))
    unlink(drapeau)
    as$pipeline_request <- .cc_requete()
    session$flushReact()
    expect_false(identical(as$pipeline_answer$status, "skipped"))
    expect_true(.cc_attendre(session, function() file.exists(drapeau)))   # relancee
  })
})

test_that("(a) gpkg sans cle : adopte, puis etape 'a jour' sans lancer la correction", {
  skip_if_not_installed("sf"); skip_if_not_installed("later")
  .cc_mocks()   # la correction lancee serait visible : statut de la tache
  pp <- withr::local_tempdir()
  as <- .cc_state(pp)
  .cc_gpkg(nemetonshiny:::.accessibility_cache_dir(pp))
  shiny::testServer(nemetonshiny:::mod_accessibility_server, args = list(app_state = as), {
    as$pipeline_request <- .cc_requete()
    session$flushReact()
    rep <- as$pipeline_answer
    expect_identical(rep$status, "skipped")
    expect_identical(rep$message, sprintf(
      nemetonshiny:::get_i18n("fr")$t("pipeline_skip_etape_a_jour"),
      nemetonshiny:::.etape_lire_cle(
        nemetonshiny:::.accessibility_cache_dir(pp),
        "accessibilite_correction")$date))
    expect_identical(correct_task$status(), "initial")
    x <- nemetonshiny:::.etape_lire_cle(
      nemetonshiny:::.accessibility_cache_dir(pp),
      "accessibilite_correction")
    expect_true(x$extra$adoptee)
  })
})

test_that("(c) cle posee, gpkg remplace (session morte) : l'etape n'est PAS a jour", {
  skip_if_not_installed("sf"); skip_if_not_installed("later")
  .cc_mocks(run = function(...) list(status = "error", reason = "acc_correct_failed"))
  pp <- withr::local_tempdir()
  as <- .cc_state(pp)
  cd <- nemetonshiny:::.accessibility_cache_dir(pp)
  .cc_gpkg(cd)
  shiny::testServer(nemetonshiny:::mod_accessibility_server, args = list(app_state = as), {
    cle <- nemetonshiny:::.cle_etape_correction(units_sf(), buffer_m_r(),
                                                pp)
    nemetonshiny:::.etape_correction_apres_run(cd, list(status = "success"), cle)
    # Le worker survit a la session et remplace le fichier (degrade / tronque).
    .cc_gpkg(cd, contenu = 25)
    as$pipeline_request <- .cc_requete()
    session$flushReact()
    # Pas de reponse « a jour » : le module relance la correction.
    expect_false(identical(as$pipeline_answer$status, "skipped"))
    expect_false(identical(correct_task$status(), "initial"))
  })
})

test_that("(a') « Forcer » n'adopte pas : aucune cle posee sur l'ancien fichier", {
  skip_if_not_installed("sf"); skip_if_not_installed("later")
  .cc_mocks(run = function(...) list(status = "error", reason = "acc_correct_failed"))
  pp <- withr::local_tempdir()
  as <- .cc_state(pp)
  cd <- nemetonshiny:::.accessibility_cache_dir(pp)
  .cc_gpkg(cd)
  shiny::testServer(nemetonshiny:::mod_accessibility_server, args = list(app_state = as), {
    as$pipeline_request <- .cc_requete(forcer = TRUE)
    session$flushReact()
    expect_null(nemetonshiny:::.etape_lire_cle(cd, "accessibilite_correction"))
  })
})
