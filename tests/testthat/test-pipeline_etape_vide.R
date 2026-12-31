# Mission 430 : une etape de " Tout calculer " sans resultat n'est plus " ok ".

test_that(".regen_gel_vide / .regen_moteur_vide give a reason only when nothing was produced", {
  gel <- nemetonshiny:::.regen_gel_vide
  bon <- list(r7_status = "calculated", tmin_available = TRUE,
              units = data.frame(r7_gel_days = c(0, NA)))
  expect_null(gel(bon))
  expect_identical(gel(list(r7_status = "skipped_no_tmin", tmin_available = FALSE)),
                   "pipeline_gel_sans_meteo")
  bon$units$r7_gel_days <- NA_real_
  expect_identical(gel(bon), "pipeline_gel_vide")
  expect_identical(gel(NULL), "pipeline_gel_vide")
  moteur <- nemetonshiny:::.regen_moteur_vide
  expect_null(moteur(list(cached = c("sensibilite", "biljou"))))
  expect_identical(moteur(list(cached = "sensibilite")), "pipeline_bilan_vide")
  expect_identical(moteur(NULL), "pipeline_bilan_vide")
})

.vide_units <- function() sf::st_sf(
  ug_id = "a", geometry = sf::st_sfc(sf::st_polygon(list(rbind(c(5, 47), c(5.01, 47), c(5.01, 47.01), c(5, 47)))), crs = 4326))

.vide_gel <- function(frost, attendu) {
  skip_if_not_installed("shiny"); skip_if_not_installed("sf")
  withr::local_options(nemetonshiny.analyse_inline = TRUE)
  pp <- withr::local_tempdir()
  as <- shiny::reactiveValues(current_project = list(id = "p1", path = pp,
                                                     indicators_sf = .vide_units()))
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    load_regeneration_precomputed = function(pp) list(),
    regeneration_species_choices = function(...) NULL,
    regen_meteoland_available = function() TRUE,
    run_regeneration_frost = frost,
    .package = "nemetonshiny")
  shiny::testServer(nemetonshiny:::mod_regeneration_server, args = list(app_state = as), {
    session$setInputs(climat_rayon_km = 25, year_moyenne = 2018, year_canicule = 2022)
    as$pipeline_request <- list(run_id = "r", step_id = "regen_gel", profil = NULL,
                                forcer = FALSE, ts = Sys.time())
    session$flushReact()
    for (i in 1:60) { later::run_now(0.05); session$flushReact() }
    rep <- as$pipeline_answer
    expect_identical(rep$status, attendu$status)
    if (!is.null(attendu$message)) expect_match(rep$message, attendu$message, fixed = TRUE)
    # La cle " a jour " n'est posee que sur un resultat.
    expect_identical(
      !is.null(nemetonshiny:::.etape_lire_cle(nemetonshiny:::.regen_etape_cache_dir(pp),
                                              "regen_gel")),
      identical(attendu$status, "ok"))
  })
}

test_that("regen_gel : tache rendue vide -> echec avec sa raison, sans cle", {
  .vide_gel(function(units, project_path, cfg) {
    list(units = units, r7_status = "skipped_no_tmin", tmin_available = FALSE)
  }, list(status = "error", message = "Serveur m\u00e9t\u00e9o indisponible"))
})

test_that("regen_gel : tache en erreur -> echec, sans cle", {
  .vide_gel(function(units, project_path, cfg) stop("panne"), list(status = "error"))
})

test_that("regen_gel : tache bonne -> ok, cle posee", {
  .vide_gel(function(units, project_path, cfg) {
    units$r7_gel_days <- 2
    list(units = units, r7_status = "calculated", tmin_available = TRUE)
  }, list(status = "ok",
          # Annees non detectees par E-OBS : la reponse " ok " les nomme.
          message = sprintf(nemetonshiny:::get_i18n("fr")$t("pipeline_regen_annees_defaut"),
                            "2018", "2022")))
})
