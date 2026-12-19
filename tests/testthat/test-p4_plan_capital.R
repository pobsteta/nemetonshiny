# Mission 295 : le plan d'actions P4 doit marcher quand le capital vient des
# prix saisis (colonnes `p4_capital` / `p4_gain_valeur` du coeur), et les
# avertissements P4 disent pour combien d'UGF ils valent.

# Projet de reference sans capital fourni, avec P1/P2, des essences et des prix
# pour une partie seulement (ug4 : essence sans prix, ug5 : sans essence).
.projet_prix_partiel <- function(prix = c(FASY = 80, QURO = 120)) {
  p <- .p4_projet_ref(capital = FALSE, p1p2 = TRUE)
  p$indicators_sf$species <- c("FASY", "QURO", "FASY", "PIAB", NA)
  p$metadata$p4_parametres <- list(prix = list(par_essence = as.list(prix)))
  p
}

test_that("plan IA : le capital vient des prix, le plan se prepare (contre-epreuve 295)", {
  p <- .projet_prix_partiel()
  res <- suppressWarnings(nemetonshiny:::p4_calculer(p, p$indicators_sf))
  expect_null(res$erreur)
  expect_false("capital" %in% names(res$units))
  expect_true("p4_capital" %in% names(res$units))
  prep <- nemetonshiny:::p4_plan_preparer(p, res, "generalist", "fr")
  expect_false(is.null(prep))
  expect_true(nzchar(prep$prompt))
  # Seules les UGF avec un P4 calcule entrent dans le plan.
  expect_false(anyNA(prep$ud$P4))
  expect_setequal(prep$ud$ug_id, c("ug1", "ug2", "ug3"))
  expect_length(prep$contexte, 3L)
})

test_that("plan IA : un capital fourni marche toujours", {
  p <- .p4_projet_ref()
  res <- suppressWarnings(nemetonshiny:::p4_calculer(p, p$indicators_sf))
  expect_false(is.null(nemetonshiny:::p4_plan_preparer(p, res, "generalist", "fr")))
})

test_that("colonnes manquantes : reconnues par la classe de la vraie erreur du coeur", {
  p <- .p4_projet_ref()
  res <- suppressWarnings(nemetonshiny:::p4_calculer(p, p$indicators_sf))
  ud <- res$units
  ud$p4_capital <- ud$p4_gain_valeur <- NULL
  e <- tryCatch(nemeton::p4_options(ud, nemeton::p4_regles_actions(), res$ruine,
                                    id_field = "ug_id", capital_field = "p4_capital",
                                    gain_field = "p4_gain_valeur"),
                error = function(e) e)
  expect_s3_class(e, "nemeton_p4_entree_invalide")
  expect_identical(nemetonshiny:::.p4_plan_erreur_cle(e), "p4p_err_colonnes")
  # Un message qui dit "required" sans la classe n'est plus pris pour des colonnes.
  expect_identical(nemetonshiny:::.p4_plan_erreur_cle(simpleError("capital required")),
                   "p4p_err_preparation_inconnue")
})

test_that("erreurs du plan : les erreurs connues du coeur ont un message precis", {
  i18n <- nemetonshiny:::get_i18n("fr")
  cle <- function(e) nemetonshiny:::.p4_plan_erreur_cle(e)
  expect_identical(cle(structure(class = c("nemeton_p4_entree_invalide", "error", "condition"),
                                 list(message = "x", call = NULL))), "p4p_err_colonnes")
  expect_identical(cle(structure(class = c("nemeton_p4_regles_invalides", "error", "condition"),
                                 list(message = "x", call = NULL))), "p4p_err_regles")
  expect_identical(cle(structure(class = c("nemeton_p4_parametres_invalides", "error", "condition"),
                                 list(message = "x", call = NULL))), "p4p_err_parametres")
  expect_identical(cle(simpleError("autre chose")), "p4p_err_preparation_inconnue")
  for (k in c("p4p_err_colonnes", "p4p_err_regles", "p4p_err_parametres",
              "p4p_err_preparation_inconnue")) {
    expect_true(nzchar(i18n$t(k)), info = k)
    expect_true(nzchar(nemetonshiny:::get_i18n("en")$t(k)), info = k)
  }
})

test_that("avertissements : prix absents pour N UGF, avec les essences", {
  p <- .projet_prix_partiel()
  res <- suppressWarnings(nemetonshiny:::p4_calculer(p, p$indicators_sf))
  d <- res$avertissements_detail$p4_av_prix_absent
  expect_identical(d$n, 2L)
  expect_setequal(d$essences, "PIAB")
  expect_identical(d$sans_essence, 1L)
  i18n <- nemetonshiny:::get_i18n("fr")
  txt <- nemetonshiny:::.p4_avertissement_texte(i18n, "p4_av_prix_absent", d)
  expect_match(txt, "pour 2 UGF", fixed = TRUE)
  expect_match(txt, "\u00c9pic\u00e9a", fixed = TRUE)
  expect_match(txt, "pour elles", fixed = TRUE)
  # Le chemin reel (onglet, sous-onglet, bouton) reste dit, sans %s residuel.
  for (k in c("tab_selection", "tab_tableau_ug", "p4_prix_ouvrir")) {
    expect_match(txt, i18n$t(k), fixed = TRUE)
  }
  expect_false(grepl("%", txt, fixed = TRUE))
  # Capital nul ou manquant : le nombre est dit aussi.
  # Les deux UGF sans prix ne sont pas recomptees dans « Capital nul ou manquant ».
  expect_false("p4_av_capital_invalide" %in% res$avertissements)
  expect_match(txt, "UGF : UGF 4, UGF 5", fixed = TRUE)
})

test_that("avertissements : aucune UGF n'a de prix => message global inchange", {
  p <- .p4_projet_ref(capital = FALSE, p1p2 = TRUE)
  res <- suppressWarnings(nemetonshiny:::p4_calculer(p, p$indicators_sf))
  expect_true("p4_av_prix_absent" %in% res$avertissements)
  i18n <- nemetonshiny:::get_i18n("fr")
  txt <- nemetonshiny:::.p4_avertissement_texte(i18n, "p4_av_prix_absent",
                                                res$avertissements_detail$p4_av_prix_absent)
  expect_match(txt, "Prix du bois absents : capital et gain non calcul", fixed = TRUE)
  expect_no_match(txt, "pour [0-9]+ UGF")
})

test_that("erreur inconnue : message generique ET texte brut au journal", {
  i18n <- nemetonshiny:::get_i18n("fr")
  expect_message(
    txt <- nemetonshiny:::.p4_plan_erreur_texte(simpleError("detail brut {x}"), i18n),
    "detail brut {x}", fixed = TRUE)
  expect_identical(txt, i18n$t("p4p_err_preparation_inconnue"))
  expect_false(grepl("r\u00e8gles ou param\u00e8tres", txt))
})

test_that("PIAB, BROADLEAF_GENUS : nom lisible, jamais le code brut", {
  fr <- nemetonshiny:::get_i18n("fr"); en <- nemetonshiny:::get_i18n("en")
  expect_identical(nemetonshiny:::p4_essence_nom(fr, "BROADLEAF_GENUS"),
                   "Feuillus (sans essence dominante)")
  expect_match(nemetonshiny:::p4_essence_nom(en, "CONIFER_GENUS"), "Conifers")
  expect_identical(nemetonshiny:::p4_essence_nom(fr, "ZZZZ"), "ZZZZ")
  expect_false(identical(nemetonshiny:::p4_essence_nom(fr, "FASY"), "FASY"))
  d <- list(n = 2L, total = 5L, labels = c("a", "b"), essences = "BROADLEAF_GENUS",
            sans_essence = 0L)
  txt <- nemetonshiny:::.p4_avertissement_texte(fr, "p4_av_prix_absent", d)
  expect_match(txt, "Feuillus (sans essence dominante)", fixed = TRUE)
  expect_no_match(txt, "GENUS")
})

test_that("UGF sans essence : une seule ligne, nommees par leur label", {
  p <- .projet_prix_partiel(c(FASY = 80, QURO = 120))
  p$indicators_sf$species <- c("FASY", "QURO", "FASY", NA, NA)
  p$indicators_sf$label <- c("1", "2", "3", "45", "46")
  p$ugs$label <- p$indicators_sf$label
  res <- suppressWarnings(nemetonshiny:::p4_calculer(p, p$indicators_sf))
  expect_identical(res$avertissements, "p4_av_sans_essence_ugf")
  d <- res$avertissements_detail$p4_av_sans_essence_ugf
  expect_identical(d$labels, c("45", "46"))
  for (lg in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lg)
    txt <- nemetonshiny:::.p4_avertissement_texte(i18n, "p4_av_sans_essence_ugf", d)
    expect_match(txt, "2 UGF", fixed = TRUE)
    expect_match(txt, "45, 46", fixed = TRUE)
    expect_false(grepl("%", txt, fixed = TRUE))
    # Aucune action proposee : un recalcul force redonnerait NA (BD Foret sans essence).
    expect_false(grepl(i18n$t("pipeline_forcer"), txt, fixed = TRUE))
    expect_false(grepl(i18n$t("pipeline_button"), txt, fixed = TRUE))
    expect_match(txt, i18n$t("p4_av_essence_bd_vide"), fixed = TRUE)
    html <- as.character(nemetonshiny:::.p4_notes(res, i18n))
    expect_equal(length(gregexpr("text-muted small", html)[[1]]), 1L)
  }
  # Au-dela de dix UGF, on dit le nombre sans les nommer.
  d$labels <- as.character(1:11)
  expect_no_match(nemetonshiny:::.p4_avertissement_texte(nemetonshiny:::get_i18n("fr"),
                                                         "p4_av_sans_essence_ugf", d), "\\(UGF :")
})

test_that("en-tetes des tableaux de synthese : chacun a son aide fr/en", {
  cles <- c("p4_synth_net", "p4_synth_part_neg", "p4_synth_pertes", "p4_synth_alea",
            "p4_col_alea", "p4_ruine_perte", "p4_ruine_part", "p4_ruine_annees",
            "p4_ruine_proba", "p4_ruine_concentrante", "p4_ruine_plafond")
  for (lg in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lg)
    for (k in cles) {
      aide <- paste0(k, "_aide")
      expect_false(is.null(nemetonshiny:::TRANSLATIONS[[aide]]), info = aide)
      expect_true(nzchar(i18n$t(aide)), info = aide)
      expect_false(identical(i18n$t(aide), aide), info = aide)
    }
  }
  p <- .projet_prix_partiel(c(FASY = 80, QURO = 120))
  res <- suppressWarnings(nemetonshiny:::p4_calculer(p, p$indicators_sf))
  i18n <- nemetonshiny:::get_i18n("fr")
  html <- as.character(nemetonshiny:::p4_synthese_panel(res, i18n))
  ths <- regmatches(html, gregexpr("<th>.*?</th>", html))[[1]]
  expect_length(ths, length(cles))
  for (k in cles) {
    th <- ths[grepl(i18n$t(k), ths, fixed = TRUE)]
    expect_true(length(th) >= 1L, info = k)
    expect_true(any(grepl("fa-circle-info|circle-info|popover", th)), info = k)
  }
})

test_that("aucune UGF n'a d'essence : le conseil de recalcul est donne, lui seul", {
  p <- .p4_projet_ref(capital = FALSE, p1p2 = TRUE)
  res <- suppressWarnings(nemetonshiny:::p4_calculer(p, p$indicators_sf))
  for (lg in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lg)
    txt <- nemetonshiny:::.p4_avertissement_texte(i18n, "p4_av_prix_absent",
                                                  res$avertissements_detail$p4_av_prix_absent)
    expect_match(txt, i18n$t("pipeline_forcer"), fixed = TRUE)
    expect_false(grepl("%", txt, fixed = TRUE))
  }
})
