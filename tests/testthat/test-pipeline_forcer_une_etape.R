# Mission 292 : recalculer de force UNE seule etape (les indicateurs) sans
# refaire les autres, et le dire a l'ecran et dans les messages.

test_that("libelles : la case force les etapes cochees, l'aide dit de decocher", {
  for (lg in c("fr", "en")) {
    i18n <- get_i18n(lg)
    expect_false(grepl("toutes|every", i18n$t("pipeline_forcer"), ignore.case = TRUE))
    expect_false(identical(i18n$t("pipeline_scope_aide"), "pipeline_scope_aide"))
    expect_false(identical(i18n$t("pipeline_indicateurs_seuls"), "pipeline_indicateurs_seuls"))
  }
  expect_match(get_i18n("fr")$t("pipeline_forcer"), "coch\u00e9es")
})

test_that("la liste des etapes porte l'aide et le raccourci, defaut inchange", {
  i18n <- get_i18n("fr")
  choix <- c("Indicateurs" = "indicateurs", "Autre" = "autre")
  html <- as.character(nemetonshiny:::.pipeline_scope_inputs(function(x) x, i18n, choix))
  expect_match(html, i18n$t("pipeline_scope_aide"), fixed = TRUE)
  expect_match(html, "id=\"indicateurs_seuls\"", fixed = TRUE)
  expect_match(html, i18n$t("pipeline_indicateurs_seuls"), fixed = TRUE)
  # tout reste coche par defaut
  expect_equal(lengths(regmatches(html, gregexpr("checked=\"checked\"", html))), 2L)
})

test_that("le chemin court est construit depuis les libelles i18n", {
  for (lg in c("fr", "en")) {
    i18n <- get_i18n(lg)
    chemin <- nemetonshiny:::.pipeline_chemin_recalcul(i18n)
    for (k in c("pipeline_button", "pipeline_step_indicateurs", "pipeline_forcer",
                "pipeline_indicateurs_seuls")) {
      expect_match(chemin, i18n$t(k), fixed = TRUE)
    }
    expect_false(grepl("%", chemin, fixed = TRUE))
    # les messages qui renvoient au recalcul reprennent ce chemin
    expect_match(.p4_prix_message_sans_essence(i18n), chemin, fixed = TRUE)
    expect_match(sprintf(i18n$t("p4_av_aucune_essence"), chemin), chemin, fixed = TRUE)
  }
})

test_that("le raccourci ne coche que les indicateurs", {
  app_state <- shiny::reactiveValues(
    language = "fr", current_project = list(id = "p1"),
    pipeline_request = NULL, pipeline_answer = NULL)
  appels <- list()
  local_mocked_bindings(
    updateCheckboxGroupInput = function(session, inputId, ..., selected = NULL) {
      appels[[length(appels) + 1L]] <<- list(id = inputId, selected = selected)
    },
    .package = "shiny")
  shiny::testServer(
    nemetonshiny:::mod_pipeline_server,
    args = list(app_state = app_state),
    {
      session$setInputs(indicateurs_seuls = 1)
      expect_length(appels, 1L)
      expect_identical(appels[[1]]$id, "scope")
      expect_identical(appels[[1]]$selected, "indicateurs")
    }
  )
})

test_that("forcer sur la seule etape indicateurs : une seule requete, forcee", {
  run <- nemetonshiny:::pipeline_new_run("indicateurs", forcer = TRUE)
  expect_identical(run$steps, "indicateurs")
  expect_true(run$forcer)

  app_state <- shiny::reactiveValues(
    language = "fr", project_id = "p1",
    current_project = list(id = "p1", path = withr::local_tempdir()),
    pipeline_request = NULL, pipeline_answer = NULL)
  suppressWarnings(shiny::testServer(
    nemetonshiny:::mod_pipeline_server,
    args = list(app_state = app_state),
    {
      session$setInputs(scope = "indicateurs", profil = "generalist", forcer = TRUE)
      session$setInputs(start = 1)
      expect_identical(app_state$pipeline_request$step_id, "indicateurs")
      expect_true(app_state$pipeline_request$forcer)
      run_id <- rv$state$run_id
      app_state$pipeline_answer <- list(run_id = run_id, step_id = "indicateurs",
                                        status = "ok", message = NULL, ts = Sys.time())
      session$flushReact()
      # Fin du run : aucune autre etape (acces, desserte, regeneration...) n'a ete postee.
      expect_true(nemetonshiny:::pipeline_is_done(rv$state))
      expect_identical(names(rv$state$results), "indicateurs")
    }
  ))
})

.m292_parcelles <- function() {
  g <- sf::st_sfc(
    sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0)))),
    sf::st_polygon(list(rbind(c(2, 0), c(3, 0), c(3, 1), c(2, 1), c(2, 0)))),
    crs = 4326)
  sf::st_sf(ug_id = c("a", "b"), geometry = g)
}

# Calcul des indicateurs (chemin de `.lancer_calcul_indicateurs(recalculer)` :
# reprendre = !recalculer) sur un parquet deja rempli.
.m292_lancer <- function(racine, reprendre) {
  dir.create(file.path(racine, "data"), recursive = TRUE, showWarnings = FALSE)
  arrow::write_parquet(
    data.frame(ug_id = c("a", "b"), indicateur_c1_biomasse = c(5, 6),
               geometry_wkt = c("POLYGON ((0 0, 1 0, 1 1, 0 1, 0 0))",
                                "POLYGON ((2 0, 3 0, 3 1, 2 1, 2 0))")),
    file.path(racine, "data", "indicators.parquet"))
  local_mocked_bindings(
    get_project_path = function(project_id) racine,
    resolve_vector_layer = function(layers, nom) .m292_parcelles(),
    compute_single_indicator = function(ind, units, layers) c(1, 2),
    .package = "nemetonshiny")
  local_mocked_bindings(
    enrich_parcels_bdforet = function(parcels, bdforet_sf) {
      data.frame(species = c("QUPE", "FASY"), age = c(80, 60), density = NA_real_)
    },
    .package = "nemeton")
  suppressWarnings(suppressMessages(compute_all_indicators(
    parcels = .m292_parcelles(), layers = list(),
    indicators = c("indicateur_c1_biomasse", "indicateur_p1_volume"),
    project_id = "m292", reprendre = reprendre)))
  as.data.frame(arrow::read_parquet(file.path(racine, "data", "indicators.parquet")))
}

test_that("forcer recalcule tous les indicateurs, reprises de parquet comprises", {
  skip_if_not_installed("arrow")
  # Reprise (pas forcee) : la colonne deja remplie est gardee
  lu_reprise <- .m292_lancer(withr::local_tempdir(), reprendre = TRUE)
  expect_equal(lu_reprise$indicateur_c1_biomasse, c(5, 6))
  # Forcee : meme colonne deja presente dans le parquet, recalculee
  lu_force <- .m292_lancer(withr::local_tempdir(), reprendre = FALSE)
  expect_equal(lu_force$indicateur_c1_biomasse, c(1, 2))
})

test_that("les guillemets du chemin court et des messages sont tous fermes (reprise 1)", {
  compte <- function(x, car) lengths(regmatches(x, gregexpr(car, x, fixed = TRUE)))
  paires <- list(fr = c("\u00ab", "\u00bb"), en = c("\u201c", "\u201d"))
  for (lg in names(paires)) {
    i18n <- get_i18n(lg)
    chemin <- nemetonshiny:::.pipeline_chemin_recalcul(i18n)
    textes <- list(chemin,
                   .p4_prix_message_sans_essence(i18n),
                   sprintf(i18n$t("p4_av_aucune_essence"), chemin))
    for (t in textes) {
      expect_equal(compte(t, paires[[lg]][1]), compte(t, paires[[lg]][2]))
    }
    expect_equal(compte(chemin, paires[[lg]][1]), 4L)
  }
})
