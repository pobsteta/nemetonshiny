# Tests d'acceptation de l'onglet « Valeur & risque » — mission 183, lot 1 de la
# spec 076 de nemeton (Annexe A n° 15-16). Écrits AVANT le code.
#
# Statut : tant que les fonctions ci-dessous n'existent pas dans nemetonshiny,
# les tests qui les visent se SAUTENT (skip). Le test d'outillage, lui, tourne
# toujours : il prouve que le harnais fonctionne contre un module factice.
#
# Interface PROPOSÉE par le testeur (à ratifier par la mission qui code l'onglet ;
# si elle la change, elle change d'abord ce fichier, dans la même PR) :
#
#   mod_valeur_risque_server(id, app_state)
#     Entrées : `taux_proprietaire` (proportion/an dans [0 ; 0,20], vide = vocation),
#               `prix_<CODE>` : un champ numérique par essence de l'inventaire
#               (ex. `prix_CHSE`, €/m3 ; vide = pas de prix saisi), construits par
#               la sortie `prix_saisie_ui` ; `calculer` (bouton, seul déclencheur).
#     Sorties : `capital_resume`, `capital_table`, `taux_affiche`, `prix_table`,
#               `deflateur_affiche`, `bilan_panel`, `fourchette_panel`,
#               `affouage_panel`, `investissements_panel`, `qualite_flux_panel`,
#               `message_erreur`.
#     Retours : `resultat()` (liste du service, ou NULL), `bilan_visible()`.
#
#   service_valeur_risque(projet, taux_proprietaire = NULL, prix = NULL,
#                         statut_foret = NULL)
#     Seul point d'appel vers nemeton::bilan_valeur_risque() ; rend la liste de
#     INTERFACE.md du cœur (tests/testthat/fixtures/valeur_risque/), plus un
#     élément `qualite_flux` (data.frame `id_flux`, `reprise`, `ndp`) relu du paquet.
#   lire_inventaire_valeur_risque(projet) -> list(t1 = <tableau § 7>, t0 = <tableau ou NULL>)
#   chemin_paquet_flux(projet)            -> chemin du paquet de l'export sommieR, ou NULL
#
#   Statut privé/public : UNE source de vérité, le choix déjà fait pour P4 (décision de
#   l'orchestrateur) — l'origine `source` des prix de `p4_prix_lire(projet)`
#   (`foret_privee` -> "privee", `foret_publique` -> "publique" ; les prix `saisi` ou
#   absents ne comptent pas ; origines mêlées ou aucune -> NULL, sans référence publique).
#   Jamais un champ `metadata$statut_foret` du projet.
#
# Les données sont une forêt FICTIVE (essence CHSE, 2 UGF), aucun prix réel.

# ---- Outillage -------------------------------------------------------------

# Exécute `code` (une quosure) dans testServer. testServer capture l'expression
# SANS la forcer : l'injecter (!!) évite « session introuvable ».
.vr_lancer <- function(app, args, q) {
  rlang::inject(shiny::testServer(app, !!q, args = args))
}

.vr_ns <- function() asNamespace("nemetonshiny")

.vr_pret <- function(...) {
  noms <- c(...)
  all(vapply(noms, exists, logical(1), envir = .vr_ns(), inherits = FALSE))
}

.vr_skip <- function(...) {
  testthat::skip_if_not_installed("shiny")
  testthat::skip_if_not(.vr_pret("mod_valeur_risque_server", "service_valeur_risque",
                                 "lire_inventaire_valeur_risque", ...),
    "onglet Valeur & risque pas encore livre (missions 15-16, spec 076)")
}

.vr_appels <- function() {
  e <- new.env()
  e$liste <- list()
  e
}

.html <- function(x) {
  if (is.null(x)) return("")
  paste(as.character(if (is.list(x)) x$html else x), collapse = " ")
}

# Séparateur de milliers toléré : espace, insécable, fine insécable, point, virgule.
.m <- function(x) {
  s <- format(x, big.mark = "|", scientific = FALSE, trim = TRUE)
  gsub("|", "[   .,]?", s, fixed = TRUE)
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
                      annee_prix = c(2025L, 2021L), provisoire = c(FALSE, TRUE),
                      estime = c(FALSE, TRUE)),
    deflateur = list(serie_id = "SERIE_FICTIVE_001", source = "SOURCE_FICTIVE",
                     annee_euros = 2025L, annee_base_indice = 2015L),
    fourchette = NULL,
    qualite_flux = if (avec_flux) data.frame(
      id_flux = paste0("F", 1:5), reprise = c(TRUE, TRUE, FALSE, FALSE, FALSE),
      ndp = c(1L, 2L, 3L, 3L, 2L)) else NULL
  )
}

.vr_projet <- function() list(id = "p_vr", path = tempfile("vr"))

# Lance le module avec service, inventaire et prix P4 mockés. `code` voit
# resultat()/bilan_visible()/output/session. `appels` consigne les appels au service.
.vr_serveur <- function(bilan_ou_fn, code, projet = .vr_projet(), appels = NULL,
                        sources_p4 = "foret_privee") {
  q <- rlang::enquo(code)
  as <- shiny::reactiveValues(current_project = projet)
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    lire_inventaire_valeur_risque = function(projet) {
      list(t1 = data.frame(essence = c("CHSE", "HETR")), t0 = NULL)
    },
    p4_prix_lire = function(project, ...) {
      data.frame(code = c("CHSE", "HETR")[seq_along(sources_p4)],
                 prix = NA_real_, source = sources_p4)
    },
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
  .vr_lancer(nemetonshiny:::mod_valeur_risque_server, list(app_state = as), q)
}

# ---- Outillage : le harnais marche contre un module factice -----------------

test_that("outillage : le harnais voit session, input, reactive et output", {
  testthat::skip_if_not_installed("shiny")
  testthat::skip_if_not_installed("rlang")
  factice <- function(id, app_state) {
    shiny::moduleServer(id, function(input, output, session) {
      resultat <- shiny::reactive({
        shiny::req(input$calculer)
        list(statut = "complet", n = input$calculer)
      })
      output$bilan_panel <- shiny::renderUI(shiny::HTML(sprintf("bilan %d", resultat()$n)))
      session$userData$vu <- TRUE
    })
  }
  as <- shiny::reactiveValues(current_project = NULL)
  # Appelé comme .vr_serveur(): code transmis sous forme de quosure.
  enveloppe <- function(code) {
    q <- rlang::enquo(code)
    .vr_lancer(factice, list(app_state = as), q)
  }
  attendu <- 3L
  enveloppe({
    session$setInputs(calculer = attendu)
    expect_true(isTRUE(session$userData$vu))
    expect_equal(resultat()$n, attendu)             # variable du test visible
    expect_match(.html(output$bilan_panel), "bilan 3")
  })
})

# ---- Capital ---------------------------------------------------------------

test_that("Capital : valeurs t0 et t1 et repartition par classe affichees", {
  .vr_skip()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    expect_equal(resultat()$capital$vc_t1_eur, 18000)
    h <- .html(output$capital_resume)
    expect_match(h, .m(18000))
    expect_match(h, .m(24000))
    expect_false(is.null(output$capital_table))
  })
})

test_that("Capital : essence sans prix -> total inconnu, partiel et essences nommes, jamais 0", {
  .vr_skip()
  b <- .vr_bilan(statut = "sans_second_inventaire", avec_flux = FALSE)
  b$capital$vc_t1_eur <- NA_real_
  b$capital$vc_partiel_eur <- 9000
  b$capital$essences_sans_prix <- "HETR"
  .vr_serveur(b, {
    session$setInputs(calculer = 1)
    h <- .html(output$capital_resume)
    expect_match(h, .m(9000))
    expect_match(h, "HETR")
    expect_match(h, "partiel", ignore.case = TRUE)
    expect_false(grepl("(^|[^0-9.,])0[   ]?(€|EUR)", h))
  })
})

# ---- Taux ------------------------------------------------------------------

test_that("Taux : defaut = vocation, rien passe au service, valeur et source affichees", {
  .vr_skip()
  appels <- .vr_appels()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    expect_length(appels$liste, 1L)
    expect_null(appels$liste[[1]]$taux_proprietaire)
    h <- .html(output$taux_affiche)
    expect_match(h, "(^|[^0-9,.])3([,.]0+)?[   ]?%")   # 0,03 -> « 3 % »
    expect_match(h, "vocation", ignore.case = TRUE)
  }, appels = appels)
})

test_that("Taux : le taux saisi est transmis tel quel, affiche exactement, avec sa source", {
  .vr_skip()
  appels <- .vr_appels()
  b <- .vr_bilan(taux = list(valeur = 0.025, source = "proprietaire"))
  .vr_serveur(b, {
    session$setInputs(taux_proprietaire = 0.025, calculer = 1)
    expect_equal(appels$liste[[1]]$taux_proprietaire, 0.025)
    expect_equal(resultat()$taux$source, "proprietaire")
    h <- .html(output$taux_affiche)
    expect_match(h, "(^|[^0-9,.])2[,.]5[   ]?%")
    expect_match(h, "propri", ignore.case = TRUE)
  }, appels = appels)
})

test_that("Taux invalide : message i18n a l'utilisateur, jamais le texte brut du coeur", {
  .vr_skip()
  panne <- function() {
    stop(structure(class = c("nemeton_vr_taux_invalide", "error", "condition"),
                   list(message = "MESSAGE_BRUT_DU_COEUR", call = NULL)))
  }
  .vr_serveur(panne, {
    expect_no_error(session$setInputs(taux_proprietaire = 3, calculer = 1))
    expect_null(resultat())
    expect_false(isTRUE(bilan_visible()))
    h <- .html(output$message_erreur)
    expect_true(nzchar(trimws(h)))
    expect_match(h, "taux", ignore.case = TRUE)
    expect_false(grepl("MESSAGE_BRUT_DU_COEUR", h, fixed = TRUE))
  })
})

# ---- Prix ------------------------------------------------------------------

test_that("Prix : une ligne par essence avec source, annee, estime et provisoire", {
  .vr_skip()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    h <- .html(output$prix_table)
    expect_match(h, "CHSE")
    expect_match(h, "HETR")
    expect_match(h, "80")
    expect_match(h, "saisi", ignore.case = TRUE)
    expect_match(h, "vente", ignore.case = TRUE)
    expect_match(h, "estim", ignore.case = TRUE)         # « prix reel estime »
    expect_match(h, "provisoire", ignore.case = TRUE)
    expect_match(h, "2021")                              # annee du prix de HETR
    expect_match(h, "2025")
  })
})

test_that("Prix saisis : un champ par essence de l'inventaire, vides ignores", {
  .vr_skip()
  appels <- .vr_appels()
  .vr_serveur(.vr_bilan(), {
    ui <- .html(output$prix_saisie_ui)
    expect_match(ui, "prix_CHSE")
    expect_match(ui, "prix_HETR")
    session$setInputs(prix_CHSE = 80, prix_HETR = NA, calculer = 1)
    p <- appels$liste[[1]]$prix
    expect_s3_class(p, "data.frame")
    expect_equal(p$essence, "CHSE")
    expect_equal(p$prix_eur_m3, 80)
  }, appels = appels)
})

test_that("Prix saisis : aucun champ rempli -> prix = NULL (grille du coeur)", {
  .vr_skip()
  appels <- .vr_appels()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    expect_null(appels$liste[[1]]$prix)
  }, appels = appels)
})

# ---- Bilan -----------------------------------------------------------------

test_that("Bilan : montants avec ET sans aide, cote a cote, jamais fusionnes", {
  .vr_skip()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    expect_true(isTRUE(bilan_visible()))
    h <- .html(output$bilan_panel)
    expect_match(h, .m(2000))       # bilan sans aide
    expect_match(h, .m(3500))       # bilan avec aide
    expect_match(h, .m(6000))       # variation du capital, visible
    expect_match(h, "sans", ignore.case = TRUE)
    expect_match(h, "aide|subvention", ignore.case = TRUE)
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

test_that("Euros constants : serie, source, annee de base et annee des euros affichees", {
  .vr_skip()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    h <- .html(output$deflateur_affiche)
    expect_match(h, "SERIE_FICTIVE_001", fixed = TRUE)
    expect_match(h, "SOURCE_FICTIVE", fixed = TRUE)
    expect_match(h, "2015")                      # annee de base de l'indice (= 100)
    expect_match(h, "2025")                      # annee des euros du bilan
    expect_match(h, "base", ignore.case = TRUE)
  })
})

test_that("Fourchette : bornes a 95 % affichees quand elles existent, rien sinon", {
  .vr_skip()
  b <- .vr_bilan()
  b$fourchette <- list(vc_t0 = c(20000, 28000), vc_t1 = c(15000, 21000),
                       variation_capital = c(-9000, -3000),
                       bilan_sans_aide = c(-1000, 5000))
  .vr_serveur(b, {
    session$setInputs(calculer = 1)
    h <- .html(output$fourchette_panel)
    expect_match(h, .m(15000))
    expect_match(h, .m(21000))
    expect_match(h, .m(9000))
    expect_match(h, "95")
  })
  .vr_serveur(.vr_bilan(), {                       # inventaire en plein : NULL
    session$setInputs(calculer = 1)
    expect_false(grepl("[0-9]", .html(output$fourchette_panel)))
  })
})

test_that("Reprise et NDP : part des entrees reprises et niveaux de precision affiches", {
  .vr_skip()
  .vr_serveur(.vr_bilan(), {                       # 2 entrees reprises sur 5, NDP 1 a 3
    session$setInputs(calculer = 1)
    h <- .html(output$qualite_flux_panel)
    expect_match(h, "ndp", ignore.case = TRUE)
    expect_match(h, "2\\D{1,12}5")
    expect_match(h, "1")
    expect_match(h, "3")
    expect_match(h, "reprise|transcri", ignore.case = TRUE)
  })
})

# ---- Affouage et investissements ----------------------------------------------

test_that("Affouage : avantage aux habitants a part du bilan", {
  .vr_skip()
  .vr_serveur(.vr_bilan(avantage = 1000), {
    session$setInputs(calculer = 1)
    h_aff <- .html(output$affouage_panel)
    expect_match(h_aff, .m(1000))
    expect_match(h_aff, "affouage|habitants", ignore.case = TRUE)
    expect_false(grepl("habitants", .html(output$bilan_panel), ignore.case = TRUE))
  })
})

test_that("Affouage sans volume (NA) : indique comme inconnu, pas 0 euro", {
  .vr_skip()
  .vr_serveur(.vr_bilan(avantage = NA_real_), {
    session$setInputs(calculer = 1)
    h <- .html(output$affouage_panel)
    expect_false(grepl("(^|[^0-9.,])0[   ]?(€|EUR)", h))
    expect_match(h, "volume|inconnu|non (renseign|disponible)|n/d",
                 ignore.case = TRUE)
  })
})

test_that("Investissements durables : panneau a part, hors du bilan de gestion", {
  .vr_skip()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    expect_match(.html(output$investissements_panel), .m(7777))
    expect_false(grepl(.m(7777), .html(output$bilan_panel)))
  })
})

# ---- Cas degrades -----------------------------------------------------------

test_that("Sans sommier (sans_flux) : bilan masque, Capital seul affiche", {
  .vr_skip()
  .vr_serveur(.vr_bilan(statut = "sans_flux", avec_flux = FALSE), {
    session$setInputs(calculer = 1)
    expect_false(isTRUE(bilan_visible()))
    expect_false(grepl("[0-9]", .html(output$bilan_panel)))
    expect_false(grepl("[0-9]", .html(output$investissements_panel)))
    expect_false(grepl("[0-9]", .html(output$qualite_flux_panel)))
    expect_match(.html(output$capital_resume), .m(18000))   # le Capital reste
    expect_false(is.null(resultat()))                       # pas d'erreur
  })
})

test_that("Un seul inventaire : solde de tresorerie, le mot « bilan » n'apparait nulle part", {
  .vr_skip()
  .vr_serveur(.vr_bilan(statut = "sans_second_inventaire", avec_flux = FALSE), {
    session$setInputs(calculer = 1)
    expect_false(isTRUE(bilan_visible()))
    expect_match(.html(output$bilan_panel), .m(4242))
    expect_match(.html(output$bilan_panel), "trésorerie|tresorerie",
                 ignore.case = TRUE)
    # spec § 4.6 : « jamais appele bilan » — dans aucune sortie, « bilan de
    # tresorerie » compris.
    sorties <- c("capital_resume", "taux_affiche", "prix_table", "deflateur_affiche",
                 "bilan_panel", "fourchette_panel", "affouage_panel",
                 "investissements_panel", "qualite_flux_panel", "message_erreur")
    tout <- paste(vapply(sorties, function(s) .html(output[[s]]), ""), collapse = " ")
    expect_false(grepl("bilan", tout, ignore.case = TRUE))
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

test_that("Pas de calcul avant le clic : le bouton declenche, pas la saisie", {
  .vr_skip()
  appels <- .vr_appels()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(taux_proprietaire = 0.02)
    expect_length(appels$liste, 0L)
  }, appels = appels)
})

# ---- Statut prive / public : source unique = choix P4 --------------------------

test_that("Statut : tire de l'origine des prix P4 (privee)", {
  .vr_skip()
  appels <- .vr_appels()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    expect_equal(appels$liste[[1]]$statut_foret, "privee")
  }, appels = appels, sources_p4 = c("foret_privee", "foret_privee"))
})

test_that("Statut : tire de l'origine des prix P4 (publique)", {
  .vr_skip()
  appels <- .vr_appels()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    expect_equal(appels$liste[[1]]$statut_foret, "publique")
  }, appels = appels, sources_p4 = c("foret_publique", "foret_publique"))
})

test_that("Statut : prix tous saisis ou origines melees -> NULL, jamais devine", {
  .vr_skip()
  appels <- .vr_appels()
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    expect_null(appels$liste[[1]]$statut_foret)
  }, appels = appels, sources_p4 = c("saisi", "saisi"))
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    expect_null(appels$liste[[2]]$statut_foret)
  }, appels = appels, sources_p4 = c("foret_privee", "foret_publique"))
})

test_that("Statut : un champ metadata$statut_foret du projet est ignore", {
  .vr_skip()
  appels <- .vr_appels()
  projet <- c(.vr_projet(), list(metadata = list(statut_foret = "publique")))
  .vr_serveur(.vr_bilan(), {
    session$setInputs(calculer = 1)
    expect_equal(appels$liste[[1]]$statut_foret, "privee")    # P4 l'emporte
  }, projet = projet, appels = appels, sources_p4 = c("foret_privee", "foret_privee"))
})

# ---- i18n ------------------------------------------------------------------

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

# ---- service_valeur_risque() lui-meme ----------------------------------------

.vr_service <- function(chemin_flux, appels, retour = list(statut = "complet")) {
  inv <- list(
    t1 = data.frame(id_ugf = "U1", essence = "CHSE", volume_m3 = 10,
                    date_inventaire = as.Date("2025-01-01")),
    t0 = data.frame(id_ugf = "U1", essence = "CHSE", volume_m3 = 8,
                    date_inventaire = as.Date("2020-01-01")))
  testthat::local_mocked_bindings(
    lire_inventaire_valeur_risque = function(projet) inv,
    chemin_paquet_flux = function(projet) chemin_flux,
    .package = "nemetonshiny", .env = parent.frame())
  testthat::local_mocked_bindings(
    bilan_valeur_risque = function(...) {
      appels$args <- list(...)
      retour
    },
    .package = "nemeton", .env = parent.frame())
  inv
}

.vr_skip_service <- function() {
  testthat::skip_if_not(
    .vr_pret("service_valeur_risque", "lire_inventaire_valeur_risque",
             "chemin_paquet_flux"),
    "service_valeur_risque pas encore livre (missions 15-16, spec 076)")
  testthat::skip_if_not(
    exists("bilan_valeur_risque", envir = asNamespace("nemeton"), inherits = FALSE),
    "nemeton::bilan_valeur_risque() absente (nemeton < lot 1 de la spec 076)")
}

test_that("service : l'inventaire du projet est transmis a nemeton, t0 et t1", {
  .vr_skip_service()
  appels <- new.env()
  inv <- .vr_service(NULL, appels)
  nemetonshiny:::service_valeur_risque(.vr_projet())
  expect_equal(appels$args$inventaire_t1, inv$t1)
  expect_equal(appels$args$inventaire_t0, inv$t0)
})

test_that("service : sans sommier, flux = NULL est passe (jamais un chemin vide)", {
  .vr_skip_service()
  appels <- new.env()
  .vr_service(NULL, appels)
  nemetonshiny:::service_valeur_risque(.vr_projet())
  expect_true("flux" %in% names(appels$args))
  expect_null(appels$args$flux)
})

test_that("service : avec sommier, le chemin du paquet est passe tel quel", {
  .vr_skip_service()
  appels <- new.env()
  chemin <- withr::local_tempdir()
  .vr_service(chemin, appels)
  nemetonshiny:::service_valeur_risque(.vr_projet())
  expect_equal(appels$args$flux, chemin)
})

test_that("service : taux, prix et statut sont transmis ; absents = NULL", {
  .vr_skip_service()
  appels <- new.env()
  .vr_service(NULL, appels)
  px <- data.frame(essence = "CHSE", prix_eur_m3 = 80)
  nemetonshiny:::service_valeur_risque(.vr_projet(), taux_proprietaire = 0.025,
                                       prix = px, statut_foret = "publique")
  expect_equal(appels$args$taux_proprietaire, 0.025)
  expect_equal(appels$args$prix, px)
  expect_equal(appels$args$statut_foret, "publique")
  nemetonshiny:::service_valeur_risque(.vr_projet())
  expect_null(appels$args$taux_proprietaire)
  expect_null(appels$args$prix)
  expect_null(appels$args$statut_foret)
})

test_that("service : rend la liste du coeur ; une erreur du coeur remonte avec sa classe", {
  .vr_skip_service()
  appels <- new.env()
  .vr_service(NULL, appels, retour = list(statut = "sans_flux"))
  expect_equal(nemetonshiny:::service_valeur_risque(.vr_projet())$statut, "sans_flux")
  testthat::local_mocked_bindings(
    bilan_valeur_risque = function(...) {
      stop(structure(class = c("nemeton_vr_taux_invalide", "error", "condition"),
                     list(message = "x", call = NULL)))
    },
    .package = "nemeton")
  expect_error(nemetonshiny:::service_valeur_risque(.vr_projet(), taux_proprietaire = 3),
               class = "nemeton_vr_taux_invalide")
})

# ---- Mission 206 : methode de la fourchette --------------------------------

test_that("Fourchette : la methode (appariee / independante) est dite en clair, absente = rien ne casse", {
  .vr_skip()
  f <- list(vc_t0 = c(20000, 28000), vc_t1 = c(15000, 21000),
            variation_capital = c(-9000, -3000), bilan_sans_aide = c(-1000, 5000))
  b <- .vr_bilan(); b$fourchette <- c(f, list(methode = "appariee"))
  .vr_serveur(b, {
    session$setInputs(calculer = 1)
    expect_match(.html(output$fourchette_panel), "mêmes placettes aux deux dates", fixed = TRUE)
  })
  b$fourchette <- c(f, list(methode = "independante"))
  .vr_serveur(b, {
    session$setInputs(calculer = 1)
    h <- .html(output$fourchette_panel)
    expect_match(h, "deux échantillons indépendants", fixed = TRUE)
    expect_false(grepl("mêmes placettes", h, fixed = TRUE))
  })
  b$fourchette <- f                                  # champ absent
  .vr_serveur(b, {
    session$setInputs(calculer = 1)
    h <- .html(output$fourchette_panel)
    expect_match(h, .m(21000))
    expect_false(grepl("indépendants|mêmes placettes", h))
  })
})
