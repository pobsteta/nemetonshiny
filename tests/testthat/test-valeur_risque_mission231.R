# Mission 231 : l'onglet « Valeur & risque » dit juste et en français ce que le
# coeur rend, sans avertissement dans la console.

.c231 <- function(cl, msg) list(classes = c(cl, "warning", "condition"), message = msg)
.h231 <- function(x) if (is.null(x)) "" else paste(as.character(if (is.list(x)) x$html else x), collapse = " ")

# --- 1. poste de repli -------------------------------------------------------
test_that("poste de repli : dit quel poste est rabattu sur lequel, ou la liste", {
  fr <- get_i18n("fr")
  base <- .vr_textes_avertissements(list(.c231("nemeton_vr_poste_de_repli", "")), fr)
  expect_false(grepl("inconnu", base))
  expect_match(base, "rabattus sur un poste existant", fixed = TRUE)
  paire <- .vr_textes_avertissements(list(.c231("nemeton_vr_poste_de_repli",
    "repli : divers -> autres, frais → gestion.")), fr)
  expect_match(paire, "divers rabattu sur autres", fixed = TRUE)
  expect_match(paire, "frais rabattu sur gestion", fixed = TRUE)
  liste <- .vr_textes_avertissements(list(.c231("nemeton_vr_poste_de_repli",
    "poste dedie absent, repli sur le poste existant : divers.")), fr)
  expect_match(liste, "postes concernés : divers", fixed = TRUE)
})

# --- 2. une seule lecture du paquet, aucun avertissement en console ----------
.service231 <- function(lectures) {
  testthat::local_mocked_bindings(
    lire_inventaire_valeur_risque = function(projet) list(t1 = data.frame(x = 1), t0 = data.frame(x = 0), info = NULL),
    chemin_paquet_flux = function(projet) "paquet",
    .vr_coeur = function(nom) {
      if (identical(nom, "lire_paquet_flux")) {
        return(function(chemin) {
          lectures$n <- lectures$n + 1L
          rlang::warn("units", class = "nemeton_vr_contrat_ugf_sans_lien")
          list(flux = data.frame(id_flux = "F1", reprise = TRUE, ndp = 2L))
        })
      }
      if (identical(nom, "bilan_valeur_risque")) {
        return(function(inventaire_t1, inventaire_t0, flux, ...) {
          lectures$flux <- flux
          list(statut = "complet")
        })
      }
      NULL
    }, .package = "nemetonshiny", .env = parent.frame())
  service_valeur_risque(list(path = "x"))
}

test_that("le paquet est lu une seule fois, l'avertissement est collecté, pas affiché", {
  lectures <- new.env(); lectures$n <- 0L
  res <- NULL
  expect_no_warning(res <- .service231(lectures))
  expect_equal(lectures$n, 1L)
  expect_true(is.list(lectures$flux))               # le paquet lu est passé au coeur
  cl <- lapply(res$avertissements, `[[`, "classes")
  expect_true(any(vapply(cl, function(x) "nemeton_vr_contrat_ugf_sans_lien" %in% x, NA)))
  expect_equal(res$qualite_flux$id_flux, "F1")      # qualité lue sur le même paquet
})

# --- 3. détails en français, jamais l'anglais du coeur -----------------------
test_that("les six classes affichent le détail en français, sans le texte anglais", {
  fr <- get_i18n("fr"); en <- get_i18n("en")
  cas <- list(
    nemeton_vr_ugf_flux_inconnue = c("Flux attached to UGF unknown to the inventory, counted as not distributed: U9, U12.", "unités : U9, U12"),
    nemeton_vr_flux_hors_periode_partiel = c("3 flux dated outside the period (2020-01-01, 2025-01-01] are ignored: net amount 1200.50 EUR (not deflated).", "3 flux datés hors de la période"),
    nemeton_vr_placettes_ugf_unique = c("4 plot(s) without `ug_id` and without `ugf` layer attached to the only UGF U1.", "4 placettes rattachées à l'unité U1"),
    nemeton_vr_placette_deplacee = c("Plot(s) moved by more than 5 m between the two inventories, independent interval kept: P7.", "plus de 5 m ; placettes : P7"),
    nemeton_vr_deflateur_annee_non_publiee = c("Deflator year(s) not published, brought back to the last published year 2024 (no deflation between them): 2025, 2026.", "dernière année publiée : 2024 ; années ramenées : 2025, 2026"),
    nemeton_vr_contrat_ugf_sans_lien = c("Sommier units not linked to the project (ug_uuid): abc-1, abc-2; matching id_ugf (display number) in correspondance_ugf: 3, 4.", "abc-1, abc-2 ; numéros d'unité correspondants : 3, 4"))
  for (cl in names(cas)) {
    t_fr <- .vr_textes_avertissements(list(.c231(cl, cas[[cl]][1])), fr)
    expect_match(t_fr, cas[[cl]][2], fixed = TRUE, info = cl)
    expect_false(grepl("outside|unknown|moved|brought|linked|attached|Flux|Plot|Deflator|Sommier", t_fr), info = cl)
    t_en <- .vr_textes_avertissements(list(.c231(cl, cas[[cl]][1])), en)
    expect_false(identical(t_fr, t_en), info = cl)
  }
  # Montant net converti et nombres selon la langue
  expect_match(.vr_textes_avertissements(list(.c231("nemeton_vr_flux_hors_periode_partiel",
    cas$nemeton_vr_flux_hors_periode_partiel[1])), en), "1,200", fixed = TRUE)
})

test_that("message du coeur de format inattendu : traduction seule, rien d'anglais", {
  t <- .vr_textes_avertissements(list(.c231("nemeton_vr_placette_deplacee", "something else entirely")), get_i18n("fr"))
  expect_false(grepl("something", t))
  expect_false(grepl("(", t, fixed = TRUE))
})

# --- 4 et 5 : écran ----------------------------------------------------------
.b231 <- function(deflateur, fourchette = NULL) {
  list(statut = "complet",
       periode = list(t0 = as.Date("2020-01-01"), t1 = as.Date("2025-01-01"), duree_ans = 5),
       bilan = list(solde_gestion_sans_aide_eur = 0, solde_gestion_avec_aide_eur = 0,
                    variation_capital_eur = 0, bilan_sans_aide_eur = 0, bilan_avec_aide_eur = 0,
                    bilan_sans_aide_eur_ha_an = 0, bilan_avec_aide_eur_ha_an = 0,
                    investissements_durables_eur = 0, avantage_habitants_eur = 0,
                    depenses_par_ligne = list()),
       solde_tresorerie_eur = NA_real_,
       capital = list(vc_t0_eur = 1, vc_t1_eur = 1, vc_partiel_eur = NA_real_,
                      essences_sans_prix = character(0), surface_ha = 1,
                      par_classe = data.frame(id_ugf = "U1", inventaire = "t1", essence = "CHSE",
                                              classe_diametre_cm = NA_real_, niveau = "classe",
                                              volume_m3 = NA_real_, valeur_eur = NA_real_)),
       taux = list(valeur = NA_real_, source = "vocation"),
       prix = data.frame(essence = "CHSE", classe_diametre_cm = NA_real_, prix_eur_m3 = NA_real_,
                         source = "saisie", annee_prix = NA_integer_, provisoire = FALSE, estime = FALSE),
       deflateur = deflateur, fourchette = fourchette, qualite_flux = NULL)
}

.s231 <- function(bilan, code) {
  q <- rlang::enquo(code)
  as <- shiny::reactiveValues(current_project = list(id = "p", path = tempfile("vr")))
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    lire_inventaire_valeur_risque = function(projet) list(t1 = data.frame(essence = "CHSE"), t0 = NULL, info = NULL),
    p4_prix_lire = function(project, ...) data.frame(code = "CHSE", prix = NA_real_, source = "saisi"),
    service_valeur_risque = function(projet, taux_proprietaire = NULL, prix = NULL, statut_foret = NULL) bilan,
    .package = "nemetonshiny")
  rlang::inject(shiny::testServer(nemetonshiny:::mod_valeur_risque_server, !!q, args = list(app_state = as)))
}

test_that("année en euros : celle réellement utilisée quand des années sont ramenées", {
  testthat::skip_if_not_installed("shiny")
  ramene <- list(serie_id = "S", source = "X", annee_euros = 2026L, annee_base_indice = 2015L,
                 annee_max = 2025L, annees_ramenees = 2026L)
  .s231(.b231(ramene), {
    session$setInputs(calculer = 1)
    h <- .h231(output$deflateur_affiche)
    expect_match(h, "Euros constants de 2025", fixed = TRUE)
    expect_false(grepl("2026", h))
  })
  normal <- list(serie_id = "S", source = "X", annee_euros = 2025L, annee_base_indice = 2015L,
                 annees_ramenees = integer(0))
  .s231(.b231(normal), {
    session$setInputs(calculer = 1)
    expect_match(.h231(output$deflateur_affiche), "Euros constants de 2025", fixed = TRUE)
  })
})

test_that("fourchette d'un seul inventaire : texte propre, pas de t0 inconnu", {
  testthat::skip_if_not_installed("shiny")
  defl <- list(serie_id = "S", source = "X", annee_euros = 2025L, annee_base_indice = 2015L)
  seul <- list(vc_t0 = NA_real_, vc_t1 = c(900, 1100), variation_capital = NA_real_,
               bilan_sans_aide = NA_real_, methode = "independante")
  .s231(.b231(defl, seul), {
    session$setInputs(calculer = 1)
    h <- .h231(output$fourchette_panel)
    expect_match(h, "inventaire unique", fixed = TRUE)
    expect_false(grepl("deux échantillons", h, fixed = TRUE))
    expect_false(grepl("inconnu", h, fixed = TRUE))
    expect_match(h, "900")
  })
  deux <- list(vc_t0 = c(800, 900), vc_t1 = c(900, 1100), variation_capital = c(0, 300),
               bilan_sans_aide = c(0, 300), methode = "independante")
  .s231(.b231(defl, deux), {
    session$setInputs(calculer = 1)
    h <- .h231(output$fourchette_panel)
    expect_match(h, "deux échantillons indépendants", fixed = TRUE)
    expect_match(h, "Valeur au début", fixed = TRUE)
  })
})
