# Mission 329 : scenario "aleas enchaines" choisi a l'ecran. Le coeur est double : on verifie
# les arguments qu'il recoit et ce que la vue dit de son retour ; un test joue le vrai coeur.

.h329 <- function(x) paste(as.character(htmltools::as.tags(x)), collapse = " ")
.sr329 <- function() list(risque = list(x = 1), ugf = data.frame(id_ugf = "U1"), rotation = list())

# Double du coeur : garde les arguments recus.
.coeur329 <- function(vu, avec_scenario = TRUE) {
  f <- if (avec_scenario) {
    function(risque, rotation = NULL, n_tirages = NULL, graine = NULL, borne = "central", fourchette = FALSE,
             horizon_ans = NULL, parametres = NULL, scenario = NULL, mult_p = NULL) {
      vu$args <- names(match.call())[-1L]; vu$scenario <- scenario; vu$mult_p <- mult_p
      list(valeurs = list(N_systemique = c(0L, 0L, 0L, 0L)), graine = graine,
           controle = list(N_systemique_horizon = c(0L, 1L, 2L, 1L), horizon_ans = 100L))
    }
  } else {
    function(risque, rotation = NULL, n_tirages = NULL, graine = NULL, fourchette = FALSE) {
      vu$args <- names(match.call())[-1L]; list(valeurs = list(), graine = graine)
    }
  }
  function(nom) if (nom == "simulation_rotation") f else NULL
}

test_that("defaut : appel identique, ni scenario ni mult_p, meme avec un mult_p oublie", {
  vu <- new.env()
  testthat::local_mocked_bindings(.vr_coeur = .coeur329(vu))
  r <- service_scenarios_simulation(.sr329(), n_tirages = 100L, graine = 7L, mult_p = 9)
  expect_identical(vu$args, c("risque", "rotation", "n_tirages", "graine", "fourchette"))
  expect_null(r$scenario_demande)
  expect_identical(r$valeurs$sinistres_moyens, 1)   # horizon fixe, pas N_systemique (0)
  expect_null(r$controle$N_systemique_horizon)
})

test_that("scenario et mult_p transmis ; mult_p non touche non transmis ; bornes", {
  vu <- new.env()
  testthat::local_mocked_bindings(.vr_coeur = .coeur329(vu))
  r <- service_scenarios_simulation(.sr329(), graine = 7L, scenario = "aleas_enchaines")
  expect_identical(vu$scenario, "aleas_enchaines")
  expect_false("mult_p" %in% vu$args)
  expect_identical(r$scenario_demande, "aleas_enchaines")
  for (m in c(2, 8, 10)) {
    service_scenarios_simulation(.sr329(), graine = 7L, scenario = "aleas_enchaines", mult_p = m)
    expect_identical(vu$mult_p, m)
  }
  for (m in c(1.9, 10.1)) {
    e <- expect_error(service_scenarios_simulation(.sr329(), scenario = "aleas_enchaines", mult_p = m),
                      class = "vr_sc_mult_p_bornes")
    expect_match(.vr_sc_erreur_txt(e, get_i18n("fr")), "entre 2 et 10")
    expect_match(.vr_sc_erreur_txt(e, get_i18n("en")), "between 2 and 10")
  }
})

test_that("coeur sans l'argument : une phrase a la place du choix, defaut intact, scenario refuse", {
  vu <- new.env()
  testthat::local_mocked_bindings(.vr_coeur = .coeur329(vu, avec_scenario = FALSE))
  expect_false(.vr_sc_enchaines_dispo())
  for (l in c("fr", "en")) {
    h <- .h329(.vr_sc_choix_ui(shiny::NS("m"), get_i18n(l)))
    expect_match(h, get_i18n(l)$t("vr_sc_scen_indispo"), fixed = TRUE)
    expect_false(grepl("sc_scenario", h, fixed = TRUE))
  }
  expect_no_error(service_scenarios_simulation(.sr329(), graine = 7L))
  expect_error(service_scenarios_simulation(.sr329(), scenario = "aleas_enchaines"), class = "vr_coeur_absent")
})

test_that("choix : independants par defaut, multiplicateur vide, borne 2 a 10", {
  vu <- new.env()
  testthat::local_mocked_bindings(.vr_coeur = .coeur329(vu))
  h <- .h329(.vr_sc_choix_ui(shiny::NS("m"), get_i18n("fr")))
  expect_match(h, 'value="independants" checked="checked"', fixed = TRUE)
  expect_match(h, 'min="2"', fixed = TRUE)
  expect_match(h, 'max="10"', fixed = TRUE)
  expect_false(grepl('id="m-sc_mult_p"[^>]*value="[0-9]', h))
})

test_that("raisons et provisoire dits en clair, fr et en", {
  sim <- list(valeurs = list(), statut = "indicatif", graine = 3L, scenario_demande = "aleas_enchaines",
              indicatif_raisons = c("scenario_aleas_enchaines", "scenario_sans_cible"),
              hypotheses = "limite du coeur")
  for (l in c("fr", "en")) {
    i <- get_i18n(l); h <- .h329(.vr_sc_sim_ui(sim, i))
    for (k in c("vr_sc_r_scenario_aleas_enchaines", "vr_sc_r_scenario_sans_cible", "vr_sc_scen_provisoire")) {
      expect_match(h, i$t(k), fixed = TRUE)
    }
    expect_match(h, "limite du coeur", fixed = TRUE)
    expect_false(grepl("scenario_", h, fixed = TRUE))
  }
  sim$scenario_demande <- NULL
  expect_false(grepl(get_i18n("fr")$t("vr_sc_scen_provisoire"), .h329(.vr_sc_sim_ui(sim, get_i18n("fr"))), fixed = TRUE))
})

.res329 <- function(graine, n, med, prud, lib, cens) list(graine = graine, valeurs = list(
  sinistres_moyens = n, mediane = med, T_prudence = list(valeur = prud, libelle = lib), part_censuree = cens))

test_that("comparaison chiffree a graine egale ; graine differente : on le dit", {
  i <- get_i18n("fr")
  cmp <- list(defaut = .res329(5L, 1.25, 40, 62, "", 0.02), enchaines = .res329(5L, 1.75, 47, 71, "", 0.05))
  cmp$enchaines$controle <- list(horizon_ans = 100L)
  cmp$enchaines$mult_p_demande <- 8
  h <- .h329(.vr_sc_comparaison_ui(cmp, i))
  expect_match(h, "sur 100 ans", fixed = TRUE)
  expect_match(h, paste("multiplicateur", .vr_sc_n(8, i)), fixed = TRUE)
  en <- .h329(.vr_sc_comparaison_ui(cmp, get_i18n("en")))
  expect_match(en, "over 100 years", fixed = TRUE)
  expect_match(en, paste("multiplier", .vr_sc_n(8, get_i18n("en"))), fixed = TRUE)
  sans <- cmp; sans$enchaines$mult_p_demande <- NULL
  expect_match(.h329(.vr_sc_comparaison_ui(sans, i)), paste("multiplicateur", .vr_sc_n(5, i)), fixed = TRUE)
  for (x in c(.vr_sc_n(1.25, i, 2), .vr_sc_n(1.75, i, 2), paste0("+", .vr_sc_n(0.5, i, 2)),
              paste0("+", .vr_sc_n(7, i)), paste0("+", .vr_sc_n(9, i)), paste0("+", .vr_sc_n(3, i)))) {
    expect_match(h, x, fixed = TRUE)
  }
  # contre-epreuve : sans enchainement d'effet, aucun ecart positif n'apparait
  h0 <- .h329(.vr_sc_comparaison_ui(list(defaut = cmp$defaut, enchaines = cmp$defaut), i))
  expect_false(grepl("+", h0, fixed = TRUE))
  # seuil au-dela de l'horizon : libelle du coeur, pas d'ecart invente
  cmp$enchaines <- .res329(5L, 1.75, 47, 100, "> 100", 0.15)
  h1 <- .h329(.vr_sc_comparaison_ui(cmp, i))
  expect_match(h1, "&gt; 100", fixed = TRUE)
  expect_false(grepl(paste0("+", .vr_sc_n(38, i)), h1, fixed = TRUE))
  autre <- list(defaut = .res329(6L, 1, 40, 62, "", 0), enchaines = cmp$enchaines)
  for (x in list(autre, list(enchaines = cmp$enchaines))) {
    expect_match(.h329(.vr_sc_comparaison_ui(x, i)), i$t("vr_sc_scen_cmp_graine"), fixed = TRUE)
  }
  expect_null(.vr_sc_comparaison_ui(list(defaut = cmp$defaut), i))
})

test_that("module : choix et multiplicateur transmis seulement quand l'utilisateur les pose", {
  testthat::skip_if_not_installed("shiny")
  appels <- list()
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    lire_inventaire_valeur_risque = function(projet) list(t1 = data.frame(essence = "CHSE"), t0 = NULL),
    p4_prix_lire = function(project, ...) data.frame(code = "CHSE", prix = NA_real_, source = "foret_privee"),
    service_valeur_risque = function(...) list(statut = "complet"),
    service_production_valeur = function(...) NULL,
    service_risque_valeur = function(...) .sr329(),
    service_scenarios_simulation = function(sr, ...) {
      appels[[length(appels) + 1L]] <<- list(...)
      .res329(42L, 1, 40, 60, "", 0)
    },
    service_scenarios_tout = function(...) list(climat = NULL, crise = NULL, regret = NULL, bilan = NULL, erreurs = list()))
  as <- shiny::reactiveValues(current_project = list(id = "p", path = tempfile("vr")))
  shiny::testServer(mod_valeur_risque_server, args = list(app_state = as), {
    session$setInputs(calculer = 1)
    session$setInputs(sc_graine = 42, sc_fourchette = FALSE, sc_edition = "lbc",
                      sc_scenario = "independants", sc_mult_p = 8)
    session$setInputs(sc_simuler = 1)
    expect_identical(names(appels[[1]]), c("graine", "fourchette"))
    session$setInputs(sc_scenario = "aleas_enchaines", sc_mult_p = NA)
    session$setInputs(sc_simuler = 2)
    expect_identical(appels[[2]]$scenario, "aleas_enchaines")
    expect_false("mult_p" %in% names(appels[[2]]))
    expect_identical(appels[[2]]$langue, "fr")
    session$setInputs(sc_mult_p = 8)
    session$setInputs(sc_simuler = 3)
    expect_identical(appels[[3]]$mult_p, 8)
    expect_setequal(names(comparaison()), c("defaut", "enchaines"))
  })
})

test_that("vrai coeur : limites dans la langue de l'ecran, langue du coeur remise", {
  testthat::skip_if_not_installed("nemeton", "2026.12.25")
  testthat::skip_if_not(.vr_sc_enchaines_dispo(), "coeur sans le scenario")
  lire <- .vr_coeur("get_language"); avant <- lire()
  expect_identical(.vr_sc_mult_p(), list(valeur = 5, plage = c(2, 10)))
  fr <- .vr_sc_en_langue("fr", .vr_coeur(".vr_hyp_enchaines")())
  en <- .vr_sc_en_langue("en", .vr_coeur(".vr_hyp_enchaines")())
  expect_match(fr[2], "4 ans", fixed = TRUE)
  expect_match(en[2], "Four-year", fixed = TRUE)
  expect_identical(lire(), avant)
})
