# Mission 249 : vue \u00ab Production de valeur \u00bb (spec 076, lot 2). La vue affiche ce
# que rend nemeton::production_valeur() ; elle ne recalcule rien.

.html249 <- function(x) paste(as.character(htmltools::as.tags(x)), collapse = " ")
.nb <- "\u00a0"

# Jeu d'essai du brief : foret fictive de 10 ha, chene sessile.
.ref249 <- function(...) {
  utils::modifyList(list(
    statut = "complet", indicatif_raisons = character(0), mode = "reference",
    libelle = "accroissement de r\u00e9f\u00e9rence", source_table = "jeu d'essai",
    production = list(delta_eur_ha_an = 121.37, part_volume_eur_ha_an = 100,
                      part_composition_eur_ha_an = 21.37, part_composition_pct = 0.176,
                      croissance_valeur_eur = NA_real_),
    taux_fonctionnement = list(valeur = 0.03, denominateur = "capital moyen",
                               vc_eur_ha = 4000, taux_r = 0.02, source_taux_r = "proprietaire",
                               ecart = 0.01),
    prelevement = list(taux_volume = 0.5, taux_valeur = 0.55, lecture = "capitalisation",
                       nature = "de r\u00e9f\u00e9rence, brut, arbres sains"),
    effet_des_cours = list(reevaluation_pour_memoire_eur = NA_real_),
    avertissements = list(), avec_sommier = TRUE), list(...))
}
.mes249 <- function(...) {
  utils::modifyList(.ref249(
    mode = "mesure", libelle = "accroissement net", source_table = NULL,
    indicatif_raisons = "recrutement_non_separe", statut = "indicatif",
    production = list(delta_eur_ha_an = 213.91, part_volume_eur_ha_an = 190,
                      part_composition_eur_ha_an = 23.91, part_composition_pct = 0.11,
                      croissance_valeur_eur = 10700),
    fourchette = list(delta_eur_ha_an = c(150, 280), methode = "appariee"),
    par_classe = data.frame(essence = "CHSE", classe_diametre_cm = c(40, 45),
                            delta_eur_ha_an = c(100, 113.91), niveau = "arbre",
                            methode_passage = "log"),
    par_ugf = data.frame(id_ugf = "U1", delta_eur_ha_an = 213.91,
                         variation_capital_eur_ha_an = 180),
    effet_des_cours = list(reevaluation_pour_memoire_eur = 1234)), list(...))
}

test_that("jeu d'essai du brief : 121,37 et 213,91 \u20ac/ha/an, 10 700 \u20ac (fr)", {
  fr <- get_i18n("fr")
  h <- .html249(.vr_prod_ui(.ref249(), fr))
  expect_match(h, paste0("121,37", .nb, "\u20ac"), fixed = TRUE)
  expect_match(h, "Accroissement de r\u00e9f\u00e9rence", fixed = TRUE)
  m <- .html249(.vr_prod_ui(.mes249(), fr))
  expect_match(m, paste0("213,91", .nb, "\u20ac"), fixed = TRUE)
  expect_match(m, paste0("10", .nb, "700", .nb, "\u20ac"), fixed = TRUE)
  expect_match(m, "Accroissement net", fixed = TRUE)
  en <- .html249(.vr_prod_ui(.mes249(), get_i18n("en")))
  expect_match(en, "213.91", fixed = TRUE)
  expect_match(en, "10,700", fixed = TRUE)
})

test_that("libell\u00e9s impos\u00e9s ; jamais le mot \u00ab prix \u00bb pour l'effet de composition", {
  fr <- get_i18n("fr")
  h <- .html249(.vr_prod_ui(.mes249(), fr))
  for (l in c("Effet de volume", "Effet de composition (bois mieux pay\u00e9s)",
              "Taux de fonctionnement", "Taux de pr\u00e9l\u00e8vement", "avant prise en compte du risque",
              "Pour m\u00e9moire"))
    expect_match(h, l, fixed = TRUE)
  expect_match(h, "indicatif (recrutement non s\u00e9par\u00e9)", fixed = TRUE)
  expect_false(grepl("effet prix", h, ignore.case = TRUE))
  expect_false(grepl("effet de prix", h, ignore.case = TRUE))
  for (k in c("vr_prod_volume", "vr_prod_composition", "vr_prod_comp_indic", "vr_prod_comp_non_mes"))
    expect_false(grepl("\\bprix\\b", fr$t(k), ignore.case = TRUE) &&
                 !grepl("grille de prix", fr$t(k)))
})

test_that("le bois du brief : fourchette, phrase de mortalit\u00e9, info P4", {
  fr <- get_i18n("fr")
  h <- .html249(.vr_prod_ui(.mes249(), fr))
  expect_match(h, "net de la mortalit\u00e9 naturelle", ignore.case = TRUE)
  expect_match(h, "Fourchette", fixed = TRUE)
  expect_match(h, "p4_gain_valeur", fixed = TRUE)
})

test_that("\u03b4 < 0 : d\u00e9croissance nette", {
  fr <- get_i18n("fr")
  r <- .mes249(production = list(delta_eur_ha_an = -12.5, part_volume_eur_ha_an = -12.5,
                                 part_composition_eur_ha_an = 0, part_composition_pct = 0))
  expect_match(.html249(.vr_prod_ui(r, fr)), "D\u00e9croissance nette", fixed = TRUE)
  expect_false(grepl("D\u00e9croissance nette", .html249(.vr_prod_ui(.mes249(), fr))))
})

test_that("NA : \u00ab non disponible \u00bb, jamais 0", {
  fr <- get_i18n("fr")
  r <- .ref249(production = list(delta_eur_ha_an = 10, part_volume_eur_ha_an = NA_real_,
                                 part_composition_eur_ha_an = NA_real_, part_composition_pct = NA_real_),
               taux_fonctionnement = list(valeur = NA_real_, denominateur = NA, vc_eur_ha = NA_real_,
                                          taux_r = NA_real_, source_taux_r = NA, ecart = NA_real_),
               prelevement = list(taux_volume = NA_real_, taux_valeur = NA_real_, lecture = NA))
  h <- .html249(.vr_prod_ui(r, fr))
  expect_match(h, "non disponible", fixed = TRUE)
  expect_false(grepl(paste0("0,00", .nb, "\u20ac|0", .nb, "%"), h))
  expect_false(grepl(">NA<|NA ", h))
  expect_equal(.vr_prod_eur2(NA_real_, fr), "non disponible")
})

test_that("composition non mesurable : message de la grille, pas 0 %", {
  fr <- get_i18n("fr")
  r <- .mes249(statut = "indicatif", indicatif_raisons = "part_composition_non_mesurable",
               production = list(delta_eur_ha_an = 50, part_volume_eur_ha_an = 50,
                                 part_composition_eur_ha_an = NA_real_, part_composition_pct = NA_real_))
  h <- .html249(.vr_prod_ui(r, fr))
  expect_match(h, "n'a pas de classes de diam\u00e8tre", fixed = TRUE)
  expect_false(grepl("0\\s*%", sub("100 %", "", h)))
})

test_that("sans table ni second inventaire : production non calculable", {
  fr <- get_i18n("fr")
  r <- list(statut = "sans_accroissement", mode = NA, production = list(delta_eur_ha_an = NA_real_),
            avertissements = list(), avec_sommier = TRUE)
  h <- .html249(.vr_prod_ui(r, fr))
  expect_match(h, "Production non calcul", fixed = TRUE)
  expect_match(h, "sans table d'accroissement", fixed = TRUE)
  expect_false(grepl("complet", h))
})

test_that("sans sommier : le dit ; tableaux : niveau, m\u00e9thode, variation nette", {
  fr <- get_i18n("fr")
  expect_match(.html249(.vr_prod_ui(.mes249(avec_sommier = FALSE), fr)), "Sans sommier", fixed = TRUE)
  expect_false(grepl("Sans sommier", .html249(.vr_prod_ui(.mes249(), fr))))
  h <- .html249(.vr_prod_ui(.mes249(), fr))
  expect_match(h, "Niveau : arbre", fixed = TRUE)
  expect_match(h, "nette du retrait des ventes non exploit\u00e9es", fixed = TRUE)
  expect_match(h, "celle du bilan ci-dessus est brute", fixed = TRUE)
  expect_match(h, "Pas de parts de volume", fixed = TRUE)
  cl <- .mes249(par_classe = data.frame(essence = "CHSE", classe_diametre_cm = 40,
    delta_eur_ha_an = 1, niveau = "classe", methode_passage = "passage"))
  expect_match(.html249(.vr_prod_ui(cl, fr)), "pas comparable", fixed = TRUE)
})

test_that("effet des cours : pour m\u00e9moire, ou non mesur\u00e9 sans prix_t0 ; \u00e9cart seulement si deux modes", {
  fr <- get_i18n("fr")
  expect_match(.html249(.vr_prod_ui(.mes249(), fr)), paste0("1", .nb, "234", .nb, "\u20ac"), fixed = TRUE)
  expect_match(.html249(.vr_prod_ui(.ref249(), fr)), "Non mesur\u00e9", fixed = TRUE)
  expect_false(grepl("Reference|R\u00e9f\u00e9rence \u2212 mesur", .html249(.vr_prod_ui(.mes249(), fr))))
  deux <- .mes249(reference = list(), ecart_reference_mesure_eur_ha_an = 92.54,
                  ecart_reference_mesure_causes = c("a", "b", "c"))
  h <- .html249(.vr_prod_ui(deux, fr))
  expect_match(h, "\u00c9cart r\u00e9f\u00e9rence \u2212 mesur\u00e9|\u00c9cart r\u00e9f\u00e9rence \u2212 mesur\u00e9")
  expect_match(h, "vigueur des arbres sains", fixed = TRUE)
})

test_that("r\u00e9f\u00e9rence : brut, arbres sains, non comparable \u00e0 l'IFN", {
  fr <- get_i18n("fr")
  expect_match(.html249(.vr_prod_ui(.ref249(), fr)),
               "Brut, arbres sains, non comparable \u00e0 l'IFN", fixed = TRUE)
  expect_false(grepl("non comparable \u00e0 l'IFN", .html249(.vr_prod_ui(.mes249(), fr))))
})

test_that("statuts et raisons traduits dans les deux langues", {
  raisons <- c("part_composition_non_mesurable", "vente_sans_volume", "tarif_different",
    "precomptage_different", "coupes_apres_inventaire", "accroissement_net_negatif",
    "recrutement_non_separe", "deflateur_annee_non_publiee", "gradient_prix_negatif",
    "ecorce_sous_ecorce", "prix_date_apres_t1", "essence_nouvelle", "essence_disparue",
    "tarif_absent", "prix_classe_suivante_absent", "accroissement_absent",
    "id_placette_absent", "fourchette_non_calculable", "ventes_sans_lot_recentes")
  for (lg in c("fr", "en")) {
    i <- get_i18n(lg)
    for (x in raisons) {
      k <- .vr_prod_cle_raison(x)
      expect_false(is.null(k), info = x)
      expect_false(identical(i$t(k), k), info = paste(lg, x))
    }
    for (st in c("complet", "indicatif", "sans_second_inventaire", "sans_accroissement",
                 "croissance_nulle_ou_negative")) {
      t <- .vr_prod_statut_texte(list(statut = st, indicatif_raisons = raisons[1]), i)
      expect_false(grepl("^vr_prod|^valeur_risque", t), info = st)
    }
  }
  expect_match(.vr_prod_statut_texte(list(statut = "indicatif",
    indicatif_raisons = c("tarif_absent", "inconnue_x")), get_i18n("fr")), "inconnue_x", fixed = TRUE)
})

test_that("cl\u00e9s vr_prod_* : fr et en pr\u00e9sentes, NMT \u2264 30 caract\u00e8res", {
  cles <- grep("^vr_prod_", names(TRANSLATIONS), value = TRUE)
  expect_gt(length(cles), 60)
  for (k in cles) {
    expect_lte(nchar(k), 30)
    expect_true(nzchar(TRANSLATIONS[[k]]$fr) && nzchar(TRANSLATIONS[[k]]$en), info = k)
  }
})

test_that("conditions nemeton_vr_prod_* relay\u00e9es dans la langue de l'utilisateur", {
  w <- function(cl) list(classes = c(cl, "warning", "condition"), message = "english text from core")
  for (cl in c("accroissement_absent", "classe_sans_prix", "essence_nouvelle",
               "essence_hors_inventaire", "precomptage")) {
    for (lg in c("fr", "en")) {
      t <- .vr_textes_avertissements(list(w(paste0("nemeton_vr_prod_", cl))), get_i18n(lg))
      expect_false(grepl("english text", t), info = cl)
    }
  }
  for (cl in c("accroissement_colonne", "accroissement_invalide", "tarif_invalide")) {
    k <- .vr_cle_erreur(c(paste0("nemeton_vr_prod_", cl), "error", "condition"))
    expect_false(is.null(k))
    expect_false(identical(get_i18n("fr")$t(k), k))
  }
  # conditions du lot 1 toujours relay\u00e9es
  expect_equal(.vr_cle_erreur("nemeton_vr_taux_invalide"), "valeur_risque_err_taux")
  expect_equal(.vr_cle_erreur("nemeton_vr_deflateur_manquant"), "valeur_risque_err_defl")
  r <- .mes249()
  r$avertissements <- list(w("nemeton_vr_prod_precomptage"))
  expect_match(.html249(.vr_prod_ui(r, get_i18n("fr"))), "pr\u00e9comptage", fixed = TRUE)
})

test_that("service : appelle production_valeur() sans table d'accroissement ni tarif", {
  vu <- new.env()
  testthat::local_mocked_bindings(
    lire_inventaire_valeur_risque = function(projet) list(t1 = data.frame(x = 1), t0 = NULL, info = NULL),
    chemin_paquet_flux = function(projet) NULL,
    .vr_date_calcul = function() as.Date("2025-12-31"),
    .vr_coeur = function(nom) {
      if (identical(nom, "production_valeur")) {
        return(function(...) {
          vu$args <- list(...)
          rlang::warn("x", class = "nemeton_vr_prod_precomptage")
          list(statut = "complet", mode = "reference")
        })
      }
      NULL
    })
  r <- service_production_valeur(list(path = "p"), taux_proprietaire = 0.02)
  expect_null(vu$args$accroissement_diametre)
  expect_null(vu$args$tarif_volume)
  expect_equal(vu$args$taux_proprietaire, 0.02)
  expect_false(r$avec_sommier)
  expect_true("nemeton_vr_prod_precomptage" %in% r$avertissements[[1]]$classes)
})

test_that("service : c\u0153ur sans production_valeur() -> erreur vr_coeur_absent traduite", {
  testthat::local_mocked_bindings(.vr_coeur = function(nom) NULL)
  e <- tryCatch(service_production_valeur(list(path = "p")), error = function(e) e)
  expect_s3_class(e, "vr_coeur_absent")
  expect_match(get_i18n("fr")$t("vr_prod_err_coeur"), "2026.12.11", fixed = TRUE)
})

test_that("module : le panneau rend la vue apr\u00e8s Calculer, et l'erreur du c\u0153ur n'efface pas le bilan", {
  testthat::local_mocked_bindings(
    service_valeur_risque = function(projet, ...) list(statut = "complet", bilan = NULL),
    lire_inventaire_valeur_risque = function(projet) list(t1 = data.frame(essence = "CHSE"), t0 = NULL, info = NULL),
    service_production_valeur = function(projet, ...) .mes249())
  app_state <- shiny::reactiveValues(current_project = list(path = tempdir()), language = "fr")
  shiny::testServer(mod_valeur_risque_server, args = list(app_state = app_state), {
    session$setInputs(source_t1 = "placettes", source_t0 = "aucun", calculer = 1)
    h <- paste(as.character(output$production_panel$html), collapse = " ")
    expect_match(h, paste0("213,91", .nb, "\u20ac"), fixed = TRUE)
  })
  testthat::local_mocked_bindings(
    service_production_valeur = function(projet, ...) {
      stop(structure(class = c("vr_coeur_absent", "error", "condition"), list(message = "x", call = NULL)))
    })
  shiny::testServer(mod_valeur_risque_server, args = list(app_state = app_state), {
    session$setInputs(source_t1 = "placettes", source_t0 = "aucun", calculer = 1)
    h <- paste(as.character(output$production_panel$html), collapse = " ")
    expect_match(h, "2026.12.11", fixed = TRUE)
    expect_null(output$message_erreur)
  })
})
