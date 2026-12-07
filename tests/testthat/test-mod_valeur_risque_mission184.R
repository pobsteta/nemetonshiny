# Mission 184 (reprise) : source de l'inventaire, flux nuls, NA affiches
# « inconnu », coeur trop ancien, NDP tout NA. Harnais compact, independant du
# fichier test-mod_valeur_risque.R.

.v4_html <- function(x) {
  if (is.null(x)) return("")
  paste(as.character(if (is.list(x)) x$html else x), collapse = " ")
}

.v4_bilan <- function(statut = "complet", ...) {
  b <- list(
    statut = statut,
    periode = list(t0 = as.Date("2020-01-01"), t1 = as.Date("2025-01-01"), duree_ans = 5),
    bilan = list(
      recettes_gestion_eur = 0, depenses_gestion_eur = 0, subventions_eur = 0,
      solde_gestion_sans_aide_eur = 0, solde_gestion_avec_aide_eur = 0,
      variation_capital_eur = -6000, bilan_sans_aide_eur = -6000,
      bilan_avec_aide_eur = -6000, bilan_sans_aide_eur_ha_an = -40,
      bilan_avec_aide_eur_ha_an = -40, investissements_durables_eur = 7777,
      avantage_habitants_eur = 1000, depenses_par_ligne = list()),
    solde_tresorerie_eur = NA_real_,
    capital = list(vc_t0_eur = 24000, vc_t1_eur = 18000, vc_partiel_eur = NA_real_,
                   essences_sans_prix = character(0), surface_ha = 30,
                   par_classe = data.frame(
                     id_ugf = "U1", inventaire = "t1", essence = "CHSE",
                     classe_diametre_cm = NA_real_, niveau = "classe",
                     volume_m3 = NA_real_, valeur_eur = NA_real_)),
    taux = list(valeur = NA_real_, source = "vocation"),
    prix = data.frame(essence = "CHSE", classe_diametre_cm = NA_real_,
                      prix_eur_m3 = NA_real_, source = "saisie",
                      annee_prix = NA_integer_, provisoire = FALSE, estime = FALSE),
    deflateur = list(serie_id = "S", source = "X", annee_euros = 2025L,
                     annee_base_indice = 2015L),
    fourchette = NULL,
    qualite_flux = data.frame(id_flux = c("F1", "F2"), reprise = c(NA, NA),
                              ndp = c(NA_integer_, NA_integer_)))
  b
}

.v4_serveur <- function(bilan_ou_fn, code, info = NULL) {
  q <- rlang::enquo(code)
  as <- shiny::reactiveValues(current_project = list(id = "p", path = tempfile("vr")))
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    lire_inventaire_valeur_risque = function(projet) {
      list(t1 = data.frame(essence = "CHSE"), t0 = NULL, info = info)
    },
    p4_prix_lire = function(project, ...) {
      data.frame(code = "CHSE", prix = NA_real_, source = "saisi")
    },
    service_valeur_risque = function(projet, taux_proprietaire = NULL, prix = NULL,
                                     statut_foret = NULL) {
      if (is.function(bilan_ou_fn)) bilan_ou_fn() else bilan_ou_fn
    },
    .package = "nemetonshiny")
  rlang::inject(shiny::testServer(nemetonshiny:::mod_valeur_risque_server,
                                  !!q, args = list(app_state = as)))
}

test_that("sans_flux_en_periode : bilan visible, panneaux presents, pas de message sans sommier", {
  testthat::skip_if_not_installed("shiny")
  .v4_serveur(.v4_bilan("sans_flux_en_periode"), {
    session$setInputs(calculer = 1)
    expect_true(isTRUE(bilan_visible()))
    b <- .v4_html(output$bilan_panel)
    expect_match(b, "6\\D?000")
    expect_match(b, "flux nuls")
    expect_false(grepl("sommier", b, ignore.case = TRUE))
    expect_match(.v4_html(output$affouage_panel), "1\\D?000")
    expect_match(.v4_html(output$investissements_panel), "7\\D?777")
    expect_match(.v4_html(output$qualite_flux_panel), "reprises")
  })
})

test_that("NA : « inconnu » dans les tableaux et le taux, jamais « NA »", {
  testthat::skip_if_not_installed("shiny")
  .v4_serveur(.v4_bilan(), {
    session$setInputs(calculer = 1)
    for (s in c("prix_table", "capital_table", "taux_affiche")) {
      h <- .v4_html(output[[s]])
      expect_true(grepl("inconnu", h), info = s)
      expect_false(grepl("(^|[^A-Za-z])NA([^A-Za-z]|$)", h), info = s)
    }
  })
})

test_that("NDP tout NA : pas d'Inf ni d'avertissement", {
  testthat::skip_if_not_installed("shiny")
  .v4_serveur(.v4_bilan(), {
    session$setInputs(calculer = 1)
    h <- expect_no_warning(.v4_html(output$qualite_flux_panel))
    expect_false(grepl("Inf", h))
  })
})

test_that("Coeur trop ancien : message dedie traduit, pas le message generique", {
  testthat::skip_if_not_installed("shiny")
  panne <- function() {
    stop(structure(class = c("vr_coeur_absent", "error", "condition"),
                   list(message = "BRUT", call = NULL)))
  }
  suppressMessages(.v4_serveur(panne, {
    session$setInputs(calculer = 1)
    h <- .v4_html(output$message_erreur)
    expect_match(h, "mettez . jour", ignore.case = TRUE)
    expect_match(h, "nemeton")
    expect_false(grepl("BRUT|a .chou", h))
    expect_null(resultat())
  }))
})

test_that("Inventaire : placettes sans fonction du coeur -> message dedie", {
  testthat::skip_if_not_installed("shiny")
  as <- shiny::reactiveValues(current_project = list(id = "p", path = tempfile("vr")))
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    .vr_coeur = function(nom) NULL,
    p4_prix_lire = function(project, ...) NULL,
    .package = "nemetonshiny")
  shiny::testServer(nemetonshiny:::mod_valeur_risque_server, {
    session$setInputs(calculer = 1)
    expect_match(.v4_html(output$message_erreur), "plac", ignore.case = TRUE)
    expect_null(resultat())
  }, args = list(app_state = as))
})

test_that("lire_inventaire : placettes via le coeur, t0/t1 au choix, fichier importe", {
  testthat::skip_if_not(exists("importer_inventaire_valeur_risque",
                               envir = asNamespace("nemetonshiny")))
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  file.create(file.path(d, "data", "field_data.gpkg"))
  projet <- list(id = "p", path = d)
  testthat::local_mocked_bindings(
    .vr_coeur = function(nom) {
      switch(nom,
        inventaire_depuis_projet = function(projet, ugf = NULL, tarif = NULL, ...) {
          list(t1 = data.frame(essence = "P1"), t0 = data.frame(essence = "P0"),
               a_verifier = list(t1 = list(n_arbres = 3L, volume_m3 = 5, part_volume = 0.1)),
               ecartes = data.frame(type = "placette", id = "x", motif = "sans_surface"))
        },
        valider_inventaire_vr = function(inventaire) invisible(inventaire),
        NULL)
    }, .package = "nemetonshiny")
  inv <- nemetonshiny:::lire_inventaire_valeur_risque(projet)       # defaut
  expect_equal(inv$t1$essence, "P1")
  expect_equal(inv$info$a_verifier$t1$n_arbres, 3L)
  expect_null(inv$t0)
  projet$vr_sources <- list(t1 = "placettes", t0 = "placettes")
  expect_equal(nemetonshiny:::lire_inventaire_valeur_risque(projet)$t0$essence, "P0")
  # import d'un CSV puis lecture
  f <- file.path(d, "src.csv")
  utils::write.csv(data.frame(essence = "CHSE", date_inventaire = "2025-01-01"), f,
                   row.names = FALSE)
  expect_true(nemetonshiny:::importer_inventaire_valeur_risque(projet, f, "t1"))
  projet$vr_sources <- list(t1 = "fichier", t0 = "aucun")
  inv <- nemetonshiny:::lire_inventaire_valeur_risque(projet)
  expect_equal(inv$t1$essence, "CHSE")
  expect_s3_class(inv$t1$date_inventaire, "Date")
  expect_false(nemetonshiny:::importer_inventaire_valeur_risque(projet, "absent.csv"))
})

test_that("Import : sans validateur du coeur, refus (jamais de CSV range sans validation)", {
  testthat::skip_if_not(exists("importer_inventaire_valeur_risque",
                               envir = asNamespace("nemetonshiny")))
  d <- withr::local_tempdir()
  f <- file.path(d, "src.csv")
  utils::write.csv(data.frame(essence = "CHSE"), f, row.names = FALSE)
  testthat::local_mocked_bindings(.vr_coeur = function(nom) NULL, .package = "nemetonshiny")
  expect_false(nemetonshiny:::importer_inventaire_valeur_risque(list(path = d), f, "t1"))
  expect_false(file.exists(file.path(d, "valeur_risque", "inventaire_t1.csv")))
})

test_that("Erreurs du coeur sur l'inventaire : message traduit qui dit la cause", {
  testthat::skip_if_not_installed("shiny")
  for (cl in c("nemeton_vr_inventaire_vide", "nemeton_vr_inventaire_ambigu",
               "nemeton_vr_surface_ugf_manquante", "nemeton_vr_tarif_manquant")) {
    panne <- function() {
      stop(structure(class = c(cl, "error", "condition"),
                     list(message = "BRUT", call = NULL)))
    }
    .v4_serveur(panne, {
      session$setInputs(calculer = 1)
      h <- .v4_html(output$message_erreur)
      expect_true(nzchar(trimws(h)), info = cl)
      expect_false(grepl("BRUT|a .chou", h), info = cl)
    })
  }
})

test_that("Info inventaire : tarif, arbres a verifier et ecartes affiches", {
  testthat::skip_if_not_installed("shiny")
  b <- .v4_bilan()
  b$inventaire_info <- list(
    tarif = "Schaeffer IFN",
    a_verifier = list(t1 = list(n_arbres = 4L, volume_m3 = 2, part_volume = 0.25)),
    ecartes = data.frame(type = "arbre", id = "a1", motif = "sans_essence"))
  .v4_serveur(b, {
    session$setInputs(calculer = 1)
    h <- .v4_html(output$capital_resume)
    expect_match(h, "Schaeffer")
    expect_match(h, "4")
    expect_match(h, "25")
    expect_match(h, "sans_essence")
  })
})

test_that("Import : un validateur du coeur qui refuse bloque l'import", {
  testthat::skip_if_not(exists("importer_inventaire_valeur_risque",
                               envir = asNamespace("nemetonshiny")))
  d <- withr::local_tempdir()
  f <- file.path(d, "src.csv")
  utils::write.csv(data.frame(essence = "CHSE"), f, row.names = FALSE)
  testthat::local_mocked_bindings(
    .vr_coeur = function(nom) function(x) stop("invalide"),
    .package = "nemetonshiny")
  expect_false(nemetonshiny:::importer_inventaire_valeur_risque(
    list(path = d), f, "t1"))
  expect_false(file.exists(file.path(d, "valeur_risque", "inventaire_t1.csv")))
})

test_that("service : coeur sans bilan_valeur_risque -> erreur de classe vr_coeur_absent", {
  testthat::skip_if_not(exists("service_valeur_risque",
                               envir = asNamespace("nemetonshiny")))
  testthat::local_mocked_bindings(
    lire_inventaire_valeur_risque = function(projet) list(t1 = data.frame(a = 1), t0 = NULL),
    chemin_paquet_flux = function(projet) NULL,
    .vr_coeur = function(nom) NULL,
    .package = "nemetonshiny")
  expect_error(nemetonshiny:::service_valeur_risque(list(path = "x")),
               class = "vr_coeur_absent")
})

test_that("Formats selon la langue : virgule decimale en fr, point en en", {
  fr <- nemetonshiny:::get_i18n("fr")
  en <- nemetonshiny:::get_i18n("en")
  expect_match(nemetonshiny:::.vr_pct(0.025, fr), "^2,5")
  expect_match(nemetonshiny:::.vr_pct(0.025, en), "^2\\.5")
  expect_match(nemetonshiny:::.vr_eur(12345, en), "^12,345")
  expect_false(grepl("NA", nemetonshiny:::.vr_pct(NA_real_, fr)))
  expect_false(grepl("NA", nemetonshiny:::.vr_num(NA_real_, fr)))
})

# Vrai chemin : lire_inventaire_valeur_risque() reel, .vr_placettes simulee.
.v4_chemin <- function(placettes, code) {
  as <- shiny::reactiveValues(current_project = list(id = "p", path = tempfile("vr")))
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    .vr_placettes = placettes,
    p4_prix_lire = function(project, ...) NULL,
    .package = "nemetonshiny")
  q <- rlang::enquo(code)
  rlang::inject(shiny::testServer(nemetonshiny:::mod_valeur_risque_server, !!q,
                                  args = list(app_state = as)))
}

test_that("Erreurs du coeur dans le vrai chemin : message traduit par cause, au clic", {
  testthat::skip_if_not_installed("shiny")
  causes <- c(nemeton_vr_inventaire_ambigu = "campagnes",
              nemeton_vr_surface_ugf_manquante = "surface",
              nemeton_vr_tarif_manquant = "tarif",
              nemeton_vr_inventaire_projet_introuvable = "introuvable")
  for (cl in names(causes)) {
    lever <- function(projet) {
      stop(structure(class = c(cl, "error", "condition"),
                     list(message = "BRUT", call = NULL)))
    }
    .v4_chemin(lever, {
      session$setInputs(calculer = 1)
      h <- .v4_html(output$message_erreur)
      expect_match(h, causes[[cl]], ignore.case = TRUE, info = cl)
      expect_false(grepl("BRUT", h), info = cl)
      expect_false(grepl("Aucun inventaire exploitable", h), info = cl)
    })
  }
})

test_that("t0 par defaut : « placettes » quand le coeur rend un t0", {
  testthat::skip_if_not_installed("shiny")
  vu <- new.env()
  placettes <- function(projet) {
    list(t1 = data.frame(essence = "CHSE"), t0 = data.frame(essence = "CHSE"),
         dates = list(t0 = as.Date("2020-06-01"), t1 = as.Date("2025-06-01")),
         campagnes = data.frame(campagne = 1:2,
                                date_inventaire = as.Date(c("2020-06-01", "2025-06-01"))))
  }
  testthat::local_mocked_bindings(
    service_valeur_risque = function(projet, ...) {
      vu$t0 <- projet$vr_sources$t0
      .v4_bilan()
    }, .package = "nemetonshiny")
  .v4_chemin(placettes, {
    session$flushReact()
    session$setInputs(calculer = 1)
    expect_equal(vu$t0, "placettes")
    expect_match(.v4_html(output$source_t0_ui), "value=\"placettes\" selected")
  })
})

test_that("Campagnes : affichage seul des dates retenues par le coeur, sans choix", {
  testthat::skip_if_not_installed("shiny")
  placettes <- function(projet) {
    list(t1 = data.frame(essence = "CHSE"), t0 = NULL,
         dates = list(t0 = as.Date(NA), t1 = as.Date("2025-06-01")),
         campagnes = data.frame(campagne = 1L, date_inventaire = as.Date("2025-06-01")))
  }
  .v4_chemin(placettes, {
    session$flushReact()
    h <- .v4_html(output$campagnes_ui)
    expect_match(h, "2025-06-01")
    expect_false(grepl("<select", h))
  })
})

test_that("SER : d'abord data/ugf_ser.rds, puis localiser_ser(), sinon NULL", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, "data"))
  saveRDS(data.frame(ug_id = c("a", "b", "c"), geom_hash = "h",
                     ser = c("C11", "C11", "D22")), file.path(d, "data", "ugf_ser.rds"))
  expect_equal(nemetonshiny:::.vr_ser_projet(list(path = d)), "C11")
  expect_null(nemetonshiny:::.vr_ser_projet(list(path = withr::local_tempdir())))
})

test_that("Import sans validateur du coeur : cause coeur_absent, message « mettez a jour »", {
  testthat::skip_if_not(exists("importer_inventaire_valeur_risque",
                               envir = asNamespace("nemetonshiny")))
  d <- withr::local_tempdir()
  f <- file.path(d, "src.csv")
  utils::write.csv(data.frame(essence = "CHSE"), f, row.names = FALSE)
  testthat::local_mocked_bindings(.vr_coeur = function(nom) NULL, .package = "nemetonshiny")
  ok <- nemetonshiny:::importer_inventaire_valeur_risque(list(path = d), f, "t1")
  expect_false(isTRUE(ok))
  expect_identical(attr(ok, "cause"), "coeur_absent")
  expect_match(nemetonshiny:::TRANSLATIONS$valeur_risque_err_coeur$fr, "mettez . jour")
})

test_that("UGF : tirees des tenements du modele UG, surfaces en ha", {
  tn <- data.frame(tenement_id = c("t1", "t2", "t3"), ug_id = c("ug_1", "ug_1", "ug_2"),
                   surface_m2 = c(20000, 10000, 50000))
  u <- nemetonshiny:::.vr_ugf_projet(list(tenements = tn))
  expect_equal(u$id_ugf, c("ug_1", "ug_2"))
  expect_equal(u$surface_ugf_ha, c(3, 5))
  expect_null(nemetonshiny:::.vr_ugf_projet(list()))
})

test_that("SER : majoritaire sur les tenements ; absente -> NULL (cascade) et dit a l'ecran", {
  testthat::skip_if_not_installed("sf")
  g <- sf::st_sf(id = 1:3, geometry = sf::st_sfc(
    sf::st_point(c(1, 45)), sf::st_point(c(1.1, 45)), sf::st_point(c(2, 46)), crs = 4326))
  testthat::local_mocked_bindings(
    .vr_coeur = function(nom) if (identical(nom, "localiser_ser")) {
      function(x) list(ser = c("A11", "A11", "B22"))
    }, .package = "nemetonshiny")
  expect_equal(nemetonshiny:::.vr_ser_projet(list(tenements = g)), "A11")
  expect_null(nemetonshiny:::.vr_ser_projet(list()))
  fr <- nemetonshiny:::get_i18n("fr")
  h <- as.character(nemetonshiny:::.vr_info_inventaire(
    list(tarif = list(niveau = "SER", ser = "A11")), fr))
  expect_match(h, "SER A11")
  h2 <- as.character(nemetonshiny:::.vr_info_inventaire(
    list(tarif = list(niveau = "cascade", ser = NULL)), fr))
  expect_match(h2, "France")
})

test_that("Statuts : complet, indicatif avec raisons traduites", {
  testthat::skip_if_not_installed("shiny")
  .v4_serveur(.v4_bilan("complet"), {
    session$setInputs(calculer = 1)
    expect_match(.v4_html(output$bilan_panel), "complet")
  })
  b <- .v4_bilan("indicatif")
  b$indicatif_raisons <- c("moins_de_deux_placettes", "poids_absent")
  .v4_serveur(b, {
    session$setInputs(calculer = 1)
    h <- .v4_html(output$bilan_panel)
    expect_match(h, "indicatif")
    expect_match(h, "moins de deux placettes")
    expect_match(h, "poids de placette absent")
    expect_false(grepl("moins_de_deux", h))
  })
})

test_that("Lecture seule : message dedie FR/EN pour le lancement du suivi sanitaire", {
  tr <- nemetonshiny:::TRANSLATIONS$s2_mig_lancements_ro
  expect_match(tr$fr, "lecture seule")
  expect_match(tr$fr, "migration report")
  expect_match(tr$en, "read-only")
  src <- system.file("R", package = "nemetonshiny")
  f <- file.path("..", "..", "R", "mod_monitoring.R")
  testthat::skip_if_not(file.exists(f), "sources R absentes")
  expect_match(paste(readLines(f, warn = FALSE), collapse = "\n"), "s2_mig_lancements_ro")
})
