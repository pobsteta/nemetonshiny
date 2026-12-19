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

test_that("erreurs du plan : les erreurs connues du coeur ont un message precis", {
  i18n <- nemetonshiny:::get_i18n("fr")
  cle <- function(e) nemetonshiny:::.p4_plan_erreur_cle(e)
  expect_identical(cle(simpleError("Column(s) capital and gain_valeur required: pass")),
                   "p4p_err_colonnes")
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
  expect_match(txt, "PIAB", fixed = TRUE)
  expect_match(txt, "pour elles", fixed = TRUE)
  # Le chemin reel (onglet, sous-onglet, bouton) reste dit, sans %s residuel.
  for (k in c("tab_selection", "tab_tableau_ug", "p4_prix_ouvrir")) {
    expect_match(txt, i18n$t(k), fixed = TRUE)
  }
  expect_false(grepl("%", txt, fixed = TRUE))
  # Capital nul ou manquant : le nombre est dit aussi.
  dc <- res$avertissements_detail$p4_av_capital_invalide
  expect_identical(dc$n, 2L)
  expect_match(nemetonshiny:::.p4_avertissement_texte(i18n, "p4_av_capital_invalide", dc),
               "2 UGF", fixed = TRUE)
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
