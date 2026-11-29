# Mission 119 : ecran des prix du bois sur pied de P4. Les prix de reference
# viennent du coeur ; ces tests verifient l'assemblage, la regle "jamais
# d'office, jamais ecraser un prix saisi" et l'aller-retour d'enregistrement.

.projet_prix <- function(especes = c("QURO", "FASY", "LARI")) {
  ind <- data.frame(ug_id = paste0("ug", seq_along(especes)), species = especes,
                    stringsAsFactors = FALSE)
  list(indicators_sf = ind, metadata = list(id = "prix_test"))
}

test_that("essences du projet : celles que l'app passe a P4, triees et sans NA", {
  p <- .projet_prix(c("FASY", NA, "QURO", "FASY"))
  expect_identical(nemetonshiny:::p4_prix_essences_projet(p), c("FASY", "QURO"))
  expect_identical(nemetonshiny:::p4_prix_essences_projet(list()), character(0))
})

test_that("pre-remplissage foret privee : prix du coeur, essence sans reference vide", {
  t <- nemetonshiny:::p4_prix_table_vide(c("FASY", "LARI", "QURO"))
  r <- nemetonshiny:::p4_prix_preremplir(t, "privee")
  ref <- nemeton::p4_prix_par_essence("privee")
  expect_equal(r$prix[r$code == "FASY"], unname(ref[["FASY"]]))
  expect_equal(r$prix[r$code == "QURO"], unname(ref[["QURO"]]))
  expect_true(is.na(r$prix[r$code == "LARI"]))
  expect_true(is.na(r$source[r$code == "LARI"]))
  expect_identical(r$source[r$code == "FASY"], "foret_privee")
  expect_identical(r$categorie[r$code == "FASY"], "moyenne")
  expect_identical(r$annee[r$code == "FASY"], 2025L)
})

test_that("pre-remplissage ONF : total par defaut, classe de diametre si elle existe", {
  t <- nemetonshiny:::p4_prix_table_vide(c("FASY", "PIPI", "POSP"))
  r <- nemetonshiny:::p4_prix_preremplir(t, "publique")
  ref <- nemeton::p4_prix_par_essence("publique")
  expect_equal(r$prix[r$code == "FASY"], unname(ref[["FASY"]]))
  expect_identical(r$source[r$code == "FASY"], "foret_publique")
  expect_identical(r$annee[r$code == "FASY"], 2024L)
  expect_true(is.na(r$prix[r$code == "POSP"]))   # pas de peuplier a l'ONF
  # Classe de diametre : le hetre l'a, le pin maritime non.
  expect_true("40_et_plus" %in% nemetonshiny:::p4_prix_categories_onf("FASY"))
  r2 <- nemetonshiny:::p4_prix_preremplir(t, "publique", "40_et_plus")
  expect_equal(r2$prix[r2$code == "FASY"],
               unname(nemeton::p4_prix_par_essence("publique", "40_et_plus")[["FASY"]]))
  expect_identical(r2$categorie[r2$code == "FASY"], "40_et_plus")
  expect_true(is.na(r2$prix[r2$code == "PIPI"]))
  expect_identical(nemetonshiny:::p4_prix_categories_onf("POSP"), character(0))
  expect_identical(nemetonshiny:::p4_prix_categories_onf("FASY")[1L], "total")
})

test_that("un prix saisi n'est jamais ecrase par le pre-remplissage", {
  t <- nemetonshiny:::p4_prix_table_vide(c("FASY", "QURO"))
  t <- nemetonshiny:::p4_prix_synchroniser(t, c(12, NA))
  expect_identical(t$source, c("saisi", NA))
  r <- nemetonshiny:::p4_prix_preremplir(t, "privee")
  expect_equal(r$prix[r$code == "FASY"], 12)
  expect_identical(r$source[r$code == "FASY"], "saisi")
  expect_identical(attr(r, "remplies"), "QURO")
})

test_that("modifier un prix pre-rempli le marque saisi ; le vider retire son origine", {
  t <- nemetonshiny:::p4_prix_preremplir(
    nemetonshiny:::p4_prix_table_vide(c("FASY", "QURO")), "privee")
  p <- t$prix
  s0 <- nemetonshiny:::p4_prix_synchroniser(t, p)
  expect_identical(s0$source, t$source)            # inchange : l'origine reste
  s1 <- nemetonshiny:::p4_prix_synchroniser(t, c(p[1L] + 1, NA))
  expect_identical(s1$source[1L], "saisi")
  expect_true(is.na(s1$categorie[1L]))
  expect_true(is.na(s1$prix[2L]) && is.na(s1$source[2L]))
})

test_that("enregistrement : aller-retour par metadata$p4_parametres$prix", {
  ecrit <- NULL
  testthat::local_mocked_bindings(
    update_project_metadata = function(project_id, updates, ...) {
      ecrit <<- updates
      TRUE
    }, .package = "nemetonshiny")
  p <- .projet_prix()
  t <- nemetonshiny:::p4_prix_preremplir(
    nemetonshiny:::p4_prix_table_vide(c("FASY", "QURO", "LARI")), "privee")
  t <- nemetonshiny:::p4_prix_synchroniser(t, c(t$prix[1:2], 33))
  neuf <- nemetonshiny:::p4_prix_enregistrer(p, t)
  prix <- ecrit$p4_parametres$prix
  expect_true(prix$provisoire)
  expect_setequal(names(prix$par_essence), t$code[!is.na(t$prix)])
  expect_identical(prix$origine$FASY$source, "foret_privee")
  expect_identical(prix$origine$FASY$categorie, "moyenne")
  expect_identical(prix$origine$FASY$annee, 2025L)
  expect_identical(neuf$metadata$p4_parametres$prix, prix)
  # Relecture : memes prix et memes origines.
  lu <- nemetonshiny:::p4_prix_lire(neuf, c("FASY", "QURO", "LARI"))
  expect_equal(lu$prix, t$prix)
  expect_identical(lu$source, t$source)
  # Les parametres du coeur acceptent le format.
  expect_no_error(nemeton::p4_parametres(surcharge = neuf$metadata$p4_parametres))
})

test_that("enregistrer sans aucun prix retire la cle, les autres reglages P4 restent", {
  ecrit <- NULL
  testthat::local_mocked_bindings(
    update_project_metadata = function(project_id, updates, ...) {
      ecrit <<- updates
      TRUE
    }, .package = "nemetonshiny")
  p <- .projet_prix()
  p$metadata$p4_parametres <- list(horizon = list(annees = 10))
  neuf <- nemetonshiny:::p4_prix_enregistrer(
    p, nemetonshiny:::p4_prix_table_vide(c("FASY")))
  expect_null(ecrit$p4_parametres$prix)
  expect_identical(neuf$metadata$p4_parametres$horizon$annees, 10)
})

test_that("projet sans prix : table vide, rien d'invente", {
  t <- nemetonshiny:::p4_prix_lire(.projet_prix())
  expect_true(all(is.na(t$prix)))
  expect_identical(t$code, c("FASY", "LARI", "QURO"))
  expect_null(nemetonshiny:::p4_prix_vers_metadata(t))
  expect_null(nemetonshiny:::p4_parametres_projet(.projet_prix()))
})

test_that("un prix absurde est refuse par le coeur : rien n'est ecrit", {
  ecrit <- FALSE
  testthat::local_mocked_bindings(
    update_project_metadata = function(...) { ecrit <<- TRUE; TRUE },
    .package = "nemetonshiny")
  t <- nemetonshiny:::p4_prix_synchroniser(
    nemetonshiny:::p4_prix_table_vide("FASY"), -5)
  expect_error(nemetonshiny:::p4_prix_enregistrer(.projet_prix(), t))
  expect_false(ecrit)
})

test_that("P4 se calcule une fois les prix poses (petit projet factice)", {
  p <- .p4_projet_ref(ndp = 3L, capital = FALSE, p1p2 = TRUE)
  p$indicators_sf$species <- c("QURO", "FASY", "PIAB", "QURO", "FASY")
  # Sans prix : pas de source, P4 absent (comportement existant).
  sans <- nemetonshiny:::p4_calculer(p)
  expect_identical(sans$erreur, "p4_err_sans_source")
  # Prix poses par le service, relus par p4_parametres_projet() : le coeur
  # calcule P4 pour chaque UGF vocation declaree.
  t <- nemetonshiny:::p4_prix_preremplir(
    nemetonshiny:::p4_prix_table_vide(c("FASY", "PIAB", "QURO")), "privee")
  p$metadata$p4_parametres <- list(prix = nemetonshiny:::p4_prix_vers_metadata(t))
  u <- nemetonshiny:::p4_unites(p)
  ud <- u[!is.na(u$vocation), , drop = FALSE]
  r <- nemeton::indicateur_p4_rendement_net(
    ud, parametres = nemetonshiny:::p4_parametres_projet(p), ndp = 3L)
  expect_true(all(!is.na(r$P4)))
  expect_true(all(r$p4_status == "calculated"))
  # Un prix manquant pour une essence : P4 reste NA pour ses UGF, jamais invente.
  p$metadata$p4_parametres$prix$par_essence$FASY <- NULL
  r2 <- suppressWarnings(nemeton::indicateur_p4_rendement_net(
    ud, parametres = nemetonshiny:::p4_parametres_projet(p), ndp = 3L))
  expect_true(all(is.na(r2$P4[ud$species == "FASY"])))
  expect_true(all(!is.na(r2$P4[ud$species != "FASY"])))
})

test_that("i18n : les cles de l'ecran existent en FR et EN", {
  cles <- grep("^p4_prix_", names(nemetonshiny:::TRANSLATIONS), value = TRUE)
  expect_gt(length(cles), 15L)
  for (k in cles) {
    expect_true(nzchar(nemetonshiny:::TRANSLATIONS[[k]]$fr), info = k)
    expect_true(nzchar(nemetonshiny:::TRANSLATIONS[[k]]$en), info = k)
    expect_lte(nchar(k), 30L)
  }
  i <- nemetonshiny:::get_i18n("fr")
  expect_identical(
    nemetonshiny:::.p4_prix_source_libelle(i, "foret_privee", "moyenne", 2025L),
    "France Bois Forêt 2025")
  expect_identical(
    nemetonshiny:::.p4_prix_source_libelle(i, "foret_publique", "total", 2024L),
    "ONF automne 2024 (total)")
  expect_identical(nemetonshiny:::.p4_prix_source_libelle(i, NA, NA, NA), "à saisir")
})

test_that("la fenetre se construit avec les sources lues dans le coeur", {
  t <- nemetonshiny:::p4_prix_table_vide(c("FASY", "QURO"))
  m <- nemetonshiny:::.p4_prix_modal(shiny::NS("ug"), nemetonshiny:::get_i18n("fr"), t)
  html <- as.character(m)
  expect_match(html, "ug-p4_prix_FASY", fixed = TRUE)
  expect_match(html, "btn-primary", fixed = TRUE)
  expect_match(html, "CC BY 4.0", fixed = TRUE)
  expect_match(html, "btn-outline-primary", fixed = TRUE)
})
