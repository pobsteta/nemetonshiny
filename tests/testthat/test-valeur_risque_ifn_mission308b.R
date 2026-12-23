# Mission 308b : la vue Risque dit « IFN charge le ... » et demande confirmation avant de recharger.
# Aucun telechargement : `.vr_ifn_fn` et `service_ifn_charger` sont simules.

.fr308 <- function() get_i18n("fr")
.en308 <- function() get_i18n("en")
.ifn308 <- function(date_archive = as.POSIXct("2026-12-20 23:30:00", tz = "UTC"),
                    charge_le = as.POSIXct("2026-12-21 08:05:00", tz = "UTC"), campagne = 2025L) {
  list(mortalite = data.frame(m = 1), accroissement = data.frame(a = 1), version = "2026.12.22",
       charge_le = charge_le, campagne = campagne, millesime = "2005-2025", date_archive = date_archive)
}

test_that("service : la campagne et la date de l'archive du coeur sont gardees avec la date de chargement", {
  p <- list(path = withr::local_tempdir())
  morta <- data.frame(m = 1)
  attr(morta, "ifn_campagne") <- 2025L
  attr(morta, "ifn_millesime") <- "2005-2025"
  attr(morta, "ifn_date") <- as.POSIXct("2026-12-20 14:14:38", tz = "UTC")
  testthat::local_mocked_bindings(
    .vr_ifn_fn = function(nom) function() if (nom == "ifn_mortalite") morta else data.frame(a = 1),
    .vr_nemeton_version = function() "2026.12.22")
  avant <- Sys.time()
  expect_true(service_ifn_charger(p)$ok)
  x <- .vr_ifn_tables(p)
  expect_identical(x$campagne, 2025L)
  expect_identical(x$millesime, "2005-2025")
  expect_equal(as.numeric(x$date_archive), as.numeric(attr(morta, "ifn_date")))
  expect_true(x$charge_le >= avant)           # date du chargement, distincte de celle de l'archive
  expect_false(isTRUE(all.equal(as.numeric(x$charge_le), as.numeric(x$date_archive))))
})

test_that("libelle : date de l'archive et chargement en heure de Paris, FR et EN", {
  # 23:30 UTC le 20/12 = 00:30 le 21/12 a Paris : un format en UTC donnerait le 20 (contre-epreuve)
  fr <- .vr_ifn_libelle(.ifn308(), .fr308())
  expect_match(fr, "archive du 21/12/2026", fixed = TRUE)
  expect_match(fr, "campagne 2025", fixed = TRUE)
  expect_match(fr, "21/12/2026 09:05", fixed = TRUE)     # 08:05 UTC = 09:05 Paris
  expect_match(fr, "IFN charg\u00e9", fixed = TRUE)
  expect_false(grepl("20/12/2026", fr, fixed = TRUE))
  en <- .vr_ifn_libelle(.ifn308(), .en308())
  expect_match(en, "NFI loaded", fixed = TRUE)
  expect_match(en, "campaign 2025", fixed = TRUE)
})

test_that("libelle : sans cache rien ; cache anterieur aux attributs -> dit inconnu", {
  expect_null(.vr_ifn_libelle(list(mortalite = NULL, accroissement = NULL, version = NULL, perime = "2026.1.1"), .fr308()))
  vieux <- list(mortalite = data.frame(m = 1), accroissement = NULL, version = "2026.12.22")
  expect_match(.vr_ifn_libelle(vieux, .fr308()), "inconnues", fixed = TRUE)
})

.module308 <- function(rec, ifn, env = parent.frame()) {
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    lire_inventaire_valeur_risque = function(projet) list(t1 = data.frame(essence = "CHSE"), t0 = NULL, info = NULL),
    p4_prix_lire = function(project, ...) data.frame(code = "CHSE", prix = NA_real_, source = "saisi"),
    service_valeur_risque = function(projet, ...) { rec$n <- (rec$n %||% 0L) + 1L; list(statut = "complet", n = rec$n) },
    service_production_valeur = function(...) NULL,
    service_ifn_charger = function(projet) { rec$appels <- (rec$appels %||% 0L) + 1L; list(ok = TRUE) },
    service_risque_valeur = function(...) list(n = Sys.time()),
    service_scenarios_tout = function(...) list(climat = NULL, crise = NULL, regret = NULL, bilan = NULL, erreurs = list()),
    .vr_ri_ui = function(...) "RISQUE",
    .vr_ifn_tables = function(projet) ifn(),
    .package = "nemetonshiny", .env = env)
}
.panel308 <- function(output) paste(as.character(output$risque_panel$html), collapse = " ")
.app308 <- function() shiny::reactiveValues(current_project = list(id = "p", path = "chemin_A"))

test_that("module : IFN deja charge -> libelle pres du bouton, confirmation avant de relancer", {
  rec <- new.env()
  .module308(rec, function() .ifn308())
  shiny::testServer(mod_valeur_risque_server, args = list(app_state = .app308()), {
    session$setInputs(calculer = 1)
    session$flushReact()
    expect_match(.panel308(output), "IFN charg\u00e9 : archive du 21/12/2026, campagne 2025", fixed = TRUE)
    session$setInputs(ifn_charger = 1)
    expect_null(rec$appels)                       # le clic seul ne relance rien : confirmation d'abord
    session$setInputs(ifn_recharger_oui = 1)
    expect_identical(rec$appels, 1L)              # confirme : une seule relance
  })
})

test_that("module : IFN absent -> comportement inchange (pas de libelle, chargement direct)", {
  rec <- new.env()
  .module308(rec, function() list(mortalite = NULL, accroissement = NULL, version = NULL, perime = NULL))
  shiny::testServer(mod_valeur_risque_server, args = list(app_state = .app308()), {
    session$setInputs(calculer = 1)
    session$flushReact()
    expect_false(grepl("vr_ifn_etat", .panel308(output), fixed = TRUE))
    session$setInputs(ifn_charger = 1)
    expect_identical(rec$appels, 1L)
  })
})

test_that("cles i18n de la mission 308b : FR et EN, <= 30 caracteres", {
  cles <- c("vr_ri_ifn_charge", "vr_ri_ifn_charge_ancien", "vr_ri_ifn_recharger_titre",
            "vr_ri_ifn_recharger_texte", "vr_ri_ifn_recharger_oui")
  for (k in cles) {
    expect_true(nzchar(TRANSLATIONS[[k]]$fr)); expect_true(nzchar(TRANSLATIONS[[k]]$en))
    expect_lte(nchar(k), 30L)
  }
})
