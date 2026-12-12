# Mission 206 : traduction des signalements de nemeton 2026.12.8

.cond206 <- function(cl, msg) list(classes = c(cl, "warning", "condition"), message = msg)

test_that("chaque nouvelle classe est traduite (fr/en) et reprend le message du coeur", {
  cas <- list(
    nemeton_vr_ugf_flux_inconnue = c("unité de gestion inconnue de l'inventaire", "Flux attached to UGF unknown to the inventory, counted as not distributed: U9, U12."),
    nemeton_vr_flux_hors_periode_partiel = c("hors de la période", "3 flux dated outside the period (2020-01-01, 2025-01-01] are ignored: net amount 1200.50 EUR (not deflated)."),
    nemeton_vr_placettes_ugf_unique = c("rattachées", "4 plot(s) without `ug_id` and without `ugf` layer attached to the only UGF U1."),
    nemeton_vr_placette_deplacee = c("s'est déplacée", "Plot(s) moved by more than 5 m between the two inventories, independent interval kept: P7."),
    nemeton_vr_deflateur_annee_non_publiee = c("ramenées à la dernière année publiée", "Deflator year(s) not published, brought back to the last published year 2024 (no deflation between them): 2025, 2026."),
    nemeton_vr_contrat_ugf_sans_lien = c("non reliées au projet", "Sommier units not linked to the project (ug_uuid): abc-1, abc-2."))
  fr <- get_i18n("fr"); en <- get_i18n("en")
  for (cl in names(cas)) {
    brut <- cas[[cl]][2]
    t_fr <- .vr_textes_avertissements(list(.cond206(cl, brut)), fr)
    t_en <- .vr_textes_avertissements(list(.cond206(cl, brut)), en)
    expect_match(t_fr, cas[[cl]][1], fixed = TRUE, info = cl)
    expect_false(grepl(brut, t_fr, fixed = TRUE), info = cl)         # plus de message anglais brut (mission 231)
    expect_false(identical(t_fr, t_en), info = cl)
    expect_false(grepl("^valeur_risque", t_fr), info = cl)            # pas la clé brute
  }
})

test_that("une classe connue sans message brut n'affiche que la traduction", {
  t <- .vr_textes_avertissements(list(.cond206("nemeton_vr_placette_deplacee", "")), get_i18n("fr"))
  expect_false(grepl("(", t, fixed = TRUE))
})

test_that("les classes déjà traduites n'ajoutent pas le message brut (non-régression)", {
  t <- .vr_textes_avertissements(list(.cond206("nemeton_vr_plan_inconnu", "raw4")), get_i18n("fr"))
  expect_false(grepl("raw4", t))
})

test_that("l'avertissement d'import contrat_ugf_sans_lien sort dans la liste des avertissements", {
  h <- as.character(htmltools::as.tags(.vr_liste_avertissements(
    list(.cond206("nemeton_vr_contrat_ugf_sans_lien", "Sommier units not linked to the project (ug_uuid): abc-1.")), get_i18n("fr"))))
  expect_match(h, "non reliées au projet", fixed = TRUE)
  expect_match(h, "abc-1", fixed = TRUE)
})

test_that("raison de statut deflateur_annee_non_publiee : indicatif et sans_second_inventaire", {
  fr <- get_i18n("fr")
  ind <- .vr_statut_texte(list(statut = "indicatif",
                               indicatif_raisons = list("deflateur_annee_non_publiee")), fr)
  expect_match(ind, "dernière année publiée", fixed = TRUE)
  seul <- .vr_statut_texte(list(statut = "sans_second_inventaire",
                                indicatif_raisons = "deflateur_annee_non_publiee"), fr)
  expect_match(seul, "dernière année publiée", fixed = TRUE)
  sans <- .vr_statut_texte(list(statut = "sans_second_inventaire", indicatif_raisons = NULL), fr)
  expect_false(grepl("dernière année publiée", sans, fixed = TRUE))
  complet <- .vr_statut_texte(list(statut = "complet",
                                   indicatif_raisons = "deflateur_annee_non_publiee"), fr)
  expect_false(grepl("dernière année publiée", complet, fixed = TRUE))
})

test_that("motif des placettes écartées : hors_ugf et ugf_inconnue traduits, autre valeur brute", {
  fr <- get_i18n("fr"); en <- get_i18n("en")
  expect_match(.vr_motif_ecarte("hors_ugf", fr), "hors des unités de gestion", fixed = TRUE)
  expect_match(.vr_motif_ecarte("ugf_inconnue", fr), "inconnue de l'inventaire", fixed = TRUE)
  expect_false(identical(.vr_motif_ecarte("ugf_inconnue", fr), .vr_motif_ecarte("ugf_inconnue", en)))
  expect_equal(.vr_motif_ecarte("autre_motif", fr), "autre_motif")
  expect_equal(.vr_motif_ecarte(NA, fr), fr$t("valeur_risque_inconnu"))
})

test_that("méthode de la fourchette : phrase, champ absent ou inconnu = NULL", {
  fr <- get_i18n("fr")
  expect_match(.vr_methode_fourchette(list(methode = "appariee"), fr), "écarts par placette", fixed = TRUE)
  expect_match(.vr_methode_fourchette(list(methode = "independante"), fr), "deux échantillons indépendants", fixed = TRUE)
  expect_null(.vr_methode_fourchette(list(), fr))
  expect_null(.vr_methode_fourchette(list(methode = "autre"), fr))
  expect_null(.vr_methode_fourchette(NULL, fr))
})

test_that("vrai cœur 2026.12.8 : les classes traduites existent dans le cœur installé", {
  testthat::skip_if_not_installed("nemeton", minimum_version = "2026.12.8")
  ns <- asNamespace("nemeton")
  src <- unlist(lapply(ls(ns, all.names = TRUE), function(n) {
    f <- get(n, ns); if (is.function(f)) deparse(f) else NULL }))
  for (cl in c("nemeton_vr_ugf_flux_inconnue", "nemeton_vr_flux_hors_periode_partiel",
               "nemeton_vr_placettes_ugf_unique", "nemeton_vr_placette_deplacee",
               "nemeton_vr_deflateur_annee_non_publiee", "nemeton_vr_contrat_ugf_sans_lien")) {
    expect_true(any(grepl(cl, src, fixed = TRUE)), info = cl)
    expect_false(is.null(.vr_cle_avertissement(cl)), info = cl)
  }
})

test_that("clés i18n des nouveaux textes : fr et en présents", {
  for (k in c("valeur_risque_av_ugf_flux", "valeur_risque_av_hors_partiel",
              "valeur_risque_av_ugf_unique", "valeur_risque_av_deplacee",
              "valeur_risque_av_defl_ann", "valeur_risque_av_sans_lien",
              "valeur_risque_rais_defl", "valeur_risque_mot_hors_ugf",
              "valeur_risque_mot_ugf_inconnue", "valeur_risque_f_meth_app",
              "valeur_risque_f_meth_ind")) {
    expect_true(nzchar(TRANSLATIONS[[k]]$fr), info = k)
    expect_true(nzchar(TRANSLATIONS[[k]]$en), info = k)
  }
})
