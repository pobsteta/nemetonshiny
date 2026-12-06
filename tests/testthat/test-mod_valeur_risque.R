# Tests d'acceptation (testServer) de l'onglet « Valeur & risque » — mission 183,
# lot 1 de la spec 076 de nemeton (Annexe A n° 15-16). Écrits AVANT le code.
#
# Statut : tant que `mod_valeur_risque_server()` et `service_valeur_risque()`
# n'existent pas dans nemetonshiny, chaque test se SAUTE proprement (skip). Les
# missions 15 et 16 de la spec font passer ces tests du saut au vert.
#
# Interface PROPOSÉE par le testeur (à ratifier par la mission qui code l'onglet ;
# si elle la change, elle change d'abord ce fichier, dans la même PR) :
#   mod_valeur_risque_server(id, app_state)
#   service_valeur_risque(projet, taux_proprietaire = NULL, prix = NULL,
#                         statut_foret = NULL)
#       point d'appel unique vers nemeton::bilan_valeur_risque() ; rend la liste de
#       INTERFACE.md de nemeton (tests/testthat/fixtures/valeur_risque/). Mocké ici :
#       ces tests ne dépendent ni de la version du cœur du lot 1, ni de sommieR.
#   Entrées  : `taux_proprietaire` (proportion/an, [0 ; 0,20], vide = vocation),
#              `prix_saisie` (data.frame essence/prix_eur_m3, facultatif),
#              `calculer` (bouton).
#   Sorties  : `capital_resume`, `capital_table`, `taux_affiche`, `prix_table`,
#              `bilan_panel`, `affouage_panel`, `investissements_panel`.
#   Retours  : `resultat()` (la liste du service, ou NULL), `bilan_visible()`.
# Les données sont une forêt FICTIVE (essence CHSE, 2 UGF), aucun prix réel.

.vr_pret <- function() {
  ns <- asNamespace("nemetonshiny")
  exists("mod_valeur_risque_server", envir = ns, inherits = FALSE) &&
    exists("service_valeur_risque", envir = ns, inherits = FALSE)
}

.vr_skip <- function() {
  testthat::skip_if_not_installed("shiny")
  testthat::skip_if_not(.vr_pret(),
    "onglet Valeur & risque pas encore livre (missions 15-16, spec 076)")
}

# Bilan fictif, structure de INTERFACE.md. Chiffres choisis à la main, cohérents :
#  gestion sans aide = 12 000 - 4 000 = 8 000 ; avec aide = 8 000 + 1 500 = 9 500 ;
#  variation du capital = -6 000 ; bilan sans aide = 2 000 ; avec aide = 3 500.
.vr_bilan <- function(statut = "complet",
                      taux = list(valeur = 0.03, source = "vocation"),
                      avec_flux = TRUE, avantage = 1000) {
  list(
    statut = statut,
    periode = list(t0 = as.Date("2020-01-01"), t1 = as.Date("2025-01-01"),
                   duree_ans = 1827 / 365.25),
    bilan = if (avec_flux && statut %in% c("complet", "indicatif")) list(
      recettes_gestion_eur = 12000, depenses_gestion_eur = 4000,
      subventions_eur = 1500, solde_gestion_sans_aide_eur = 8000,
      solde_gestion_avec_aide_eur = 9500, variation_capital_eur = -6000,
      bilan_sans_aide_eur = 2000, bilan_avec_aide_eur = 3500,
      bilan_sans_aide_eur_ha_an = 13.3, bilan_avec_aide_eur_ha_an = 23.3,
      investissements_durables_eur = 7777, avantage_habitants_eur = avantage,
      depenses_par_ligne = list(travaux = 1000, gestion = 1000, impots = 1000,
                                assurances = 500, autres = 500)) else NULL,
    solde_tresorerie_eur = if (statut == "sans_second_inventaire") 4242 else NA_real_,
    capital = list(vc_t0_eur = 24000, vc_t1_eur = 18000, vc_partiel_eur = NA_real_,
                   essences_sans_prix = character(0), surface_ha = 30,
                   par_classe = data.frame(
                     id_ugf = c("U1", "U2"), inventaire = "t1", essence = "CHSE",
                     classe_diametre_cm = c(40, 45), niveau = "arbre",
                     volume_m3 = c(100, 125), valeur_eur = c(8000, 10000))),
    taux = taux,
    prix = data.frame(essence = c("CHSE", "HETR"), classe_diametre_cm = NA_real_,
                      prix_eur_m3 = c(80, 55),
                      source = c("saisie", "ventes_foret"),
                      annee_prix = 2025L, provisoire = c(FALSE, TRUE),
                      estime = c(FALSE, TRUE)),
    deflateur = list(serie_id = "ipc_fictif", source = "fixture",
                     annee_euros = 2025L, annee_base_indice = 2015L),
    fourchette = NULL
  )
}

.vr_projet <- function() {
  list(id = "p_vr", path = tempfile("vr"),
       metadata = list(statut_foret = "privee"))
}

# Lance le module avec un service mocké ; `code` voit resultat()/bilan_visible()/output.
# `appels` : environnement où le mock consigne chaque appel au service.
.vr_serveur <- function(bilan_ou_fn, code, projet = .vr_projet(), appels = NULL) {
  as <- shiny::reactiveValues(current_project = projet)
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    service_valeur_risque = function(projet, taux_proprietaire = NULL,
                                     prix = NULL, statut_foret = NULL) {
      if (!is.null(appels)) {
        appels$liste[[length(appels$liste) + 1L]] <-
          list(taux_proprietaire = taux_proprietaire, prix = prix,
               statut_foret = statut_foret)
      }
      if (is.function(bilan_ou_fn)) bilan_ou_fn() else bilan_ou_fn
    },
    .package = "nemetonshiny")
  shiny::testServer(nemetonshiny:::mod_valeur_risque_server,
                    args = list(app_state = as), code)
}

.vr_appels <- function() {
  e <- new.env()
  e$liste <- list()
  e
}

.html <- function(x) paste(as.character(if (is.list(x)) x$html else x), collapse = " ")

test_that("Capital : valeurs t0 et t1 et repartition par classe affichees", {
  .vr_skip()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    expect_equal(resultat()$capital$vc_t1_eur, 18000)
    h <- .html(output$capital_resume)
    expect_match(h, "18[   .,]?000")
    expect_match(h, "24[   .,]?000")
    expect_false(is.null(output$capital_table))
  })
})

test_that("Taux : defaut = vocation, rien passe au service, source affichee", {
  .vr_skip()
  appels <- .vr_appels()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    expect_length(appels$liste, 1L)
    expect_null(appels$liste[[1]]$taux_proprietaire)
    h <- .html(output$taux_affiche)
    expect_match(h, "3")                      # 0,03 de la vocation, toujours montre
    expect_match(h, "vocation", ignore.case = TRUE)
  }, appels = appels)
})

test_that("Taux : le taux saisi est transmis tel quel et affiche avec sa source", {
  .vr_skip()
  appels <- .vr_appels()
  b <- .vr_bilan(taux = list(valeur = 0.025, source = "proprietaire"))
  .vr_serveur(b, {
    session$setInputs(taux_proprietaire = 0.025, calculer = 1)
    expect_equal(appels$liste[[1]]$taux_proprietaire, 0.025)
    expect_equal(resultat()$taux$source, "proprietaire")
    h <- .html(output$taux_affiche)
    expect_match(h, "2[,.]5")
    expect_match(h, "propri", ignore.case = TRUE)
  }, appels = appels)
})

test_that("Taux hors [0 ; 0,20] : nemeton_vr_taux_invalide gere sans planter", {
  .vr_skip()
  panne <- function() {
    stop(structure(class = c("nemeton_vr_taux_invalide", "error", "condition"),
                   list(message = "taux invalide", call = NULL)))
  }
  .vr_serveur(panne, {
    expect_no_error(session$setInputs(taux_proprietaire = 3, calculer = 1))
    expect_null(resultat())
    expect_false(isTRUE(bilan_visible()))
  })
})

test_that("Prix : une ligne par essence avec sa source, estime et provisoire signales", {
  .vr_skip()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    h <- .html(output$prix_table)
    expect_match(h, "CHSE")
    expect_match(h, "HETR")
    expect_match(h, "80")
    expect_match(h, "saisi", ignore.case = TRUE)
    expect_match(h, "vente", ignore.case = TRUE)
    expect_match(h, "estim", ignore.case = TRUE)      # prix reel estime
    expect_match(h, "provisoire", ignore.case = TRUE)
  })
})

test_that("Prix saisis : transmis au service sous la forme essence/prix_eur_m3", {
  .vr_skip()
  appels <- .vr_appels()
  px <- data.frame(essence = "CHSE", prix_eur_m3 = 80)
  .vr_serveur(.vr_bilan(), {
    session$setInputs(prix_saisie = px, calculer = 1)
    p <- appels$liste[[1]]$prix
    expect_s3_class(p, "data.frame")
    expect_true(all(c("essence", "prix_eur_m3") %in% names(p)))
    expect_equal(p$prix_eur_m3[p$essence == "CHSE"], 80)
  }, appels = appels)
})

test_that("Bilan : montants avec ET sans aide, cote a cote, jamais fusionnes", {
  .vr_skip()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    expect_true(isTRUE(bilan_visible()))
    h <- .html(output$bilan_panel)
    expect_match(h, "2[   .,]?000")       # bilan sans aide
    expect_match(h, "3[   .,]?500")       # bilan avec aide
    expect_match(h, "6[   .,]?000")       # variation du capital, visible
    expect_match(h, "sans", ignore.case = TRUE)
    expect_match(h, "aide|subvention", ignore.case = TRUE)
  })
})

test_that("Affouage : avantage aux habitants a part du bilan", {
  .vr_skip()
  .vr_serveur(.vr_bilan(avantage = 1000), {
    session$setInputs(calculer = 1)
    h_aff <- .html(output$affouage_panel)
    expect_match(h_aff, "1[   .,]?000")
    expect_match(h_aff, "affouage|habitants", ignore.case = TRUE)
    # l'avantage n'est pas une ligne du bilan : son panneau ne le porte pas
    expect_false(grepl("habitants", .html(output$bilan_panel), ignore.case = TRUE))
  })
})

test_that("Affouage sans volume (NA) : indique comme inconnu, pas 0 euro", {
  .vr_skip()
  .vr_serveur(.vr_bilan(avantage = NA_real_), {
    session$setInputs(calculer = 1)
    h <- .html(output$affouage_panel)
    expect_false(grepl("(^|[^0-9])0[   ]?(€|EUR)", h))
    expect_match(h, "volume|inconnu|non (renseign|disponible)|n/d",
                 ignore.case = TRUE)
  })
})

test_that("Investissements durables : panneau a part, hors du bilan de gestion", {
  .vr_skip()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    h_inv <- .html(output$investissements_panel)
    expect_match(h_inv, "7[   .,]?777")
    expect_false(grepl("7[   .,]?777", .html(output$bilan_panel)))
  })
})

test_that("Sans sommier (sans_flux) : bilan masque, Capital seul affiche", {
  .vr_skip()
  .vr_serveur(.vr_bilan(statut = "sans_flux", avec_flux = FALSE), {
    session$setInputs(calculer = 1)
    expect_false(isTRUE(bilan_visible()))
    expect_false(grepl("[0-9]", .html(output$bilan_panel)))
    # ni affouage ni investissements : rien a chiffrer sans flux
    expect_false(grepl("[0-9]", .html(output$investissements_panel)))
    expect_match(.html(output$capital_resume), "18[   .,]?000")
    expect_false(is.null(resultat()))                       # pas d'erreur
  })
})

test_that("Un seul inventaire : solde de tresorerie, jamais appele bilan", {
  .vr_skip()
  .vr_serveur(.vr_bilan(statut = "sans_second_inventaire", avec_flux = FALSE), {
    session$setInputs(calculer = 1)
    expect_false(isTRUE(bilan_visible()))
    h <- .html(output$bilan_panel)
    expect_match(h, "4[   .,]?242")
    expect_match(h, "trésorerie|tresorerie", ignore.case = TRUE)
    reste <- gsub("(?i)bilan de tr(é|e)sorerie", "", h, perl = TRUE)
    expect_false(grepl("\\bbilan\\b", reste, ignore.case = TRUE))
  })
})

test_that("Bilan indicatif : visible mais signale comme indicatif", {
  .vr_skip()
  .vr_serveur(.vr_bilan(statut = "indicatif"), {
    session$setInputs(calculer = 1)
    expect_true(isTRUE(bilan_visible()))
    expect_match(.html(output$bilan_panel), "indicatif", ignore.case = TRUE)
  })
})

test_that("Euros constants : l'annee des euros du bilan est affichee", {
  .vr_skip()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    expect_match(.html(output$bilan_panel), "2025")
  })
})

test_that("Sans projet charge : aucun appel au service, aucune erreur", {
  .vr_skip()
  appels <- .vr_appels()
  .vr_serveur(.vr_bilan(), {
    expect_no_error(session$setInputs(calculer = 1))
    expect_length(appels$liste, 0L)
    expect_null(resultat())
    expect_false(isTRUE(bilan_visible()))
  }, projet = NULL, appels = appels)
})

test_that("Statut de la foret : tire du projet et transmis au service", {
  .vr_skip()
  appels <- .vr_appels()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    expect_equal(appels$liste[[1]]$statut_foret, "privee")
  }, appels = appels)
})

test_that("Pas de calcul avant le clic : le bouton declenche, pas la saisie", {
  .vr_skip()
  appels <- .vr_appels()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(taux_proprietaire = 0.02)
    expect_length(appels$liste, 0L)
  }, appels = appels)
})

test_that("Textes par i18n : cles FR et EN presentes pour l'onglet", {
  .vr_skip()
  tr <- nemetonshiny:::TRANSLATIONS
  cles <- grep("^valeur_risque_", names(tr), value = TRUE)
  expect_gt(length(cles), 0L)
  for (k in cles) {
    expect_true(nzchar(tr[[k]]$fr), info = k)
    expect_true(nzchar(tr[[k]]$en), info = k)
    expect_lte(nchar(k), 30L)                   # convention NMT
  }
})
