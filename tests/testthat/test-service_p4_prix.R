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

test_that("pre-remplissage ONF : prix toutes grosseurs stocke, categorie `diametre_ugf`", {
  t <- nemetonshiny:::p4_prix_table_vide(c("FASY", "PIPI", "POSP"))
  r <- nemetonshiny:::p4_prix_preremplir(t, "publique")
  expect_identical(r$categorie[r$code == "FASY"], "diametre_ugf")
  # categorie fixe explicite : toujours possible
  r <- nemetonshiny:::p4_prix_preremplir(t, "publique", "total")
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
  expect_identical(attr(r, "gardes"), "FASY")
})

test_that("bascule privee -> publique : les prix de reference sont remplaces, le saisi reste", {
  t <- nemetonshiny:::p4_prix_table_vide(c("FASY", "QURO", "PIAB"))
  t <- nemetonshiny:::p4_prix_synchroniser(t, c(NA, NA, 77))
  t <- nemetonshiny:::p4_prix_preremplir(t, "privee")
  expect_identical(attr(t, "ajoutes"), c("FASY", "QURO"))
  p0 <- t$prix[t$code == "FASY"]
  r <- nemetonshiny:::p4_prix_preremplir(t, "publique")
  expect_identical(attr(r, "remplaces"), c("FASY", "QURO"))
  expect_length(attr(r, "ajoutes"), 0L)
  expect_identical(attr(r, "gardes"), "PIAB")
  expect_identical(r$source[r$code == "FASY"], "foret_publique")
  expect_equal(r$prix[r$code == "FASY"], unname(nemeton::p4_prix_par_essence("publique")[["FASY"]]))
  expect_false(isTRUE(all.equal(r$prix[r$code == "FASY"], p0)))   # contre-epreuve : le prix a bien change
  expect_equal(r$prix[r$code == "PIAB"], 77)
  expect_identical(r$source[r$code == "PIAB"], "saisi")
})

test_that("categorie ONF d'un diametre : 28 cm = classe 30, listes propres a chaque essence", {
  f <- nemetonshiny:::p4_categorie_diametre
  expect_identical(nemetonshiny:::p4_classe_diametre(28), 30)
  expect_identical(f(28, nemetonshiny:::p4_prix_categories_onf("FASY")), "30_35")
  expect_identical(f(28, nemetonshiny:::p4_prix_categories_onf("QURO")), "30_45")
  expect_identical(f(55, nemetonshiny:::p4_prix_categories_onf("QURO")), "50_et_plus")
  expect_identical(f(15, nemetonshiny:::p4_prix_categories_onf("QURO")), "25_et_moins")
  expect_identical(f(NA_real_, nemetonshiny:::p4_prix_categories_onf("QURO")), "total")
  expect_false(identical(f(28, nemetonshiny:::p4_prix_categories_onf("FASY")),
                         f(55, nemetonshiny:::p4_prix_categories_onf("FASY"))))   # contre-epreuve
})

test_that("diametre par UGF : Dg et nombre de tiges de l'inventaire, rien sans inventaire", {
  testthat::local_mocked_bindings(
    .vr_placettes = function(projet) list(t1 = data.frame(
      id_ugf = c("a", "a", "b"), diametre_cm = c(20, 40, 30), nb_tiges = c(1, 1, 1))),
    .package = "nemetonshiny")
  d <- nemetonshiny:::p4_diametre_ugf(list())
  expect_equal(d$dg_cm[d$id_ugf == "a"], sqrt((400 + 1600) / 2))   # Dg, pas la moyenne (30)
  expect_identical(d$n_tiges[d$id_ugf == "a"], 2L)
  cats <- nemetonshiny:::p4_categories_ugf(c("a", "b", "c"), d)
  expect_identical(cats$source, c("dg_par_tige", "dg_par_tige", "aucune"))   # surface inconnue
  expect_identical(cats$classe_cm, c(30, 30, NA))
})

test_that("diametre par UGF : sans inventaire lisible, zero ligne", {
  testthat::local_mocked_bindings(
    .vr_placettes = function(projet) stop("pas d'inventaire"), .package = "nemetonshiny")
  expect_equal(nrow(nemetonshiny:::p4_diametre_ugf(list())), 0L)
})

test_that("P4 par UGF : le prix suit la classe de diametre, sans diametre = toutes grosseurs", {
  capture <- list()
  testthat::local_mocked_bindings(
    .vr_placettes = function(projet) list(t1 = data.frame(
      id_ugf = c("a", "b"), diametre_cm = c(28, 55), nb_tiges = 1)),
    project_ndp_level = function(project) 0L,
    .package = "nemetonshiny")
  testthat::local_mocked_bindings(
    indicateur_p4_rendement_net = function(x, parametres = NULL, ndp = 0L) {
      capture[[length(capture) + 1L]] <<- list(ug = x$ug_id, prix = parametres$prix$par_essence$QURO)
      x$P4 <- 1
      x
    }, .package = "nemeton")
  projet <- list(metadata = list(p4_parametres = list(prix = list(
    par_essence = list(QURO = 90), origine = list(QURO = list(
      source = "foret_publique", categorie = "diametre_ugf", annee = 2024L))))))
  ud <- data.frame(ug_id = c("a", "b", "c"), stringsAsFactors = FALSE)
  p <- list(prix = list(par_essence = list(QURO = 90)))
  r <- nemetonshiny:::.p4_rendement_par_diametre(projet, ud, p)
  ref <- function(k) unname(nemeton::p4_prix_par_essence("publique", categorie = k)[["QURO"]])
  prix_de <- function(u) capture[[which(vapply(capture, function(z) u %in% z$ug, TRUE))]]$prix
  expect_equal(prix_de("a"), ref("30_45"))
  expect_equal(prix_de("b"), ref("50_et_plus"))
  expect_equal(prix_de("c"), ref("total"))
  expect_false(isTRUE(all.equal(prix_de("a"), prix_de("b"))))   # contre-epreuve
  expect_identical(r$ug_id, c("a", "b", "c"))
  expect_identical(attr(r, "prix_ugf")$source, c("dg_par_tige", "dg_par_tige", "aucune"))
})

test_that("saisie manuelle prioritaire : un prix saisi n'est pas recalcule par diametre", {
  appels <- 0L
  testthat::local_mocked_bindings(
    indicateur_p4_rendement_net = function(x, parametres = NULL, ndp = 0L) {
      appels <<- appels + 1L; x$P4 <- 1; x
    }, .package = "nemeton")
  testthat::local_mocked_bindings(project_ndp_level = function(project) 0L,
                                  .package = "nemetonshiny")
  projet <- list(metadata = list(p4_parametres = list(prix = list(
    par_essence = list(QURO = 90), origine = list(QURO = list(source = "saisi"))))))
  r <- nemetonshiny:::.p4_rendement_par_diametre(
    projet, data.frame(ug_id = c("a", "b")), list(prix = list(par_essence = list(QURO = 90))))
  expect_identical(appels, 1L)                       # un seul appel : un prix pour toutes les UGF
  expect_null(attr(r, "prix_ugf"))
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

test_that("P4 de bout en bout par p4_calculer() : prix pre-remplis, erreur NULL, synthese non NULL", {
  # Le coeur 2026.11.55 rendait p4_err_generique (ruine en echec, synthese NaN
  # faute de capital) ; le correctif (p4_capital) est dans 2026.11.56, dont les
  # builds de developpement suivant la 2026.11.55 (>= 2026.11.55.9000).
  p <- .p4_projet_ref(ndp = 3L, capital = FALSE, p1p2 = TRUE)
  p$indicators_sf$species <- c("QURO", "FASY", "PIAB", "QURO", "FASY")
  # Sans prix : pas de source, P4 absent (comportement existant).
  sans <- nemetonshiny:::p4_calculer(p)
  expect_identical(sans$erreur, "p4_err_sans_source")
  # Prix poses par le service, relus par p4_parametres_projet().
  t <- nemetonshiny:::p4_prix_preremplir(
    nemetonshiny:::p4_prix_table_vide(c("FASY", "PIAB", "QURO")), "privee")
  p$metadata$p4_parametres <- list(prix = nemetonshiny:::p4_prix_vers_metadata(t))
  res <- nemetonshiny:::p4_calculer(p)
  expect_null(res$erreur)
  expect_false(is.null(res$synthese))
  expect_true(all(!is.na(res$units$P4[!is.na(res$units$vocation)])))
})

test_that("P4 par unite : tous calcules ; un prix manquant laisse P4 vide, jamais invente", {
  p <- .p4_projet_ref(ndp = 3L, capital = FALSE, p1p2 = TRUE)
  p$indicators_sf$species <- c("QURO", "FASY", "PIAB", "QURO", "FASY")
  t <- nemetonshiny:::p4_prix_preremplir(
    nemetonshiny:::p4_prix_table_vide(c("FASY", "PIAB", "QURO")), "privee")
  p$metadata$p4_parametres <- list(prix = nemetonshiny:::p4_prix_vers_metadata(t))
  u <- nemetonshiny:::p4_unites(p)
  ud <- u[!is.na(u$vocation), , drop = FALSE]
  r <- nemeton::indicateur_p4_rendement_net(
    ud, parametres = nemetonshiny:::p4_parametres_projet(p), ndp = 3L)
  expect_true(all(!is.na(r$P4)))
  expect_true(all(r$p4_status == "calculated"))
  p$metadata$p4_parametres$prix$par_essence$FASY <- NULL
  r2 <- suppressWarnings(nemeton::indicateur_p4_rendement_net(
    ud, parametres = nemetonshiny:::p4_parametres_projet(p), ndp = 3L))
  expect_true(all(is.na(r2$P4[ud$species == "FASY"])))
  expect_true(all(!is.na(r2$P4[ud$species != "FASY"])))
})

test_that("i18n : les cles de l'ecran existent en FR et EN", {
  cles <- grep("^p4_prix_", names(nemetonshiny:::TRANSLATIONS), value = TRUE)
  expect_gt(length(cles), 30L)
  for (k in cles) {
    expect_true(nzchar(nemetonshiny:::TRANSLATIONS[[k]]$fr), info = k)
    expect_true(nzchar(nemetonshiny:::TRANSLATIONS[[k]]$en), info = k)
    expect_lte(nchar(k), 30L)
  }
  i <- nemetonshiny:::get_i18n("fr")
  # Source, annee, page quand elle existe ; categorie dans sa propre colonne.
  expect_identical(
    nemetonshiny:::.p4_prix_source_libelle(i, "foret_privee", 2025L, "12-13"),
    "France Bois For\u00eat 2025, p. 12-13")
  expect_identical(
    nemetonshiny:::.p4_prix_source_libelle(i, "foret_publique", 2024L, "388"),
    "ONF automne 2024, p. 388")
  expect_identical(
    nemetonshiny:::.p4_prix_source_libelle(i, "foret_publique", 2024L, NA),
    "ONF automne 2024")
  expect_identical(
    nemetonshiny:::.p4_prix_source_libelle(i, "foret_privee", 2025L, "54", TRUE),
    "France Bois For\u00eat 2025, p. 54 (correspondance approch\u00e9e)")
  expect_identical(nemetonshiny:::.p4_prix_source_libelle(i, NA, NA, NA), "\u00e0 saisir")
})

test_that("categories : colonne propre, moyenne comprise, libelles i18n (FR et EN)", {
  fr <- nemetonshiny:::get_i18n("fr"); en <- nemetonshiny:::get_i18n("en")
  expect_identical(nemetonshiny:::.p4_prix_categorie_libelle(fr, "moyenne"), "moyenne")
  expect_identical(nemetonshiny:::.p4_prix_categorie_libelle(fr, "30_45"), "30 \u00e0 45 cm")
  expect_identical(nemetonshiny:::.p4_prix_categorie_libelle(en, "30_45"), "30 to 45 cm")
  expect_identical(nemetonshiny:::.p4_prix_categorie_libelle(fr, NA), "")
  expect_identical(nemetonshiny:::.p4_prix_categorie_libelle(fr, "inconnue"), "inconnue")
  # Toute categorie du coeur a sa cle : aucun code brut a l'ecran.
  for (k in unique(nemeton::p4_prix_reference()$categorie)) {
    expect_false(is.null(nemetonshiny:::TRANSLATIONS[[paste0("p4_prix_cat_", k)]]), info = k)
  }
  t <- nemetonshiny:::p4_prix_preremplir(nemetonshiny:::p4_prix_table_vide("FASY"), "privee")
  expect_identical(nemetonshiny:::.p4_prix_infos_ligne(fr, t, 1L)$categorie, "moyenne")
})

test_that("chaque ligne donne source, annee et licence ; la page est lue dans le coeur", {
  fr <- nemetonshiny:::get_i18n("fr")
  t <- nemetonshiny:::p4_prix_preremplir(
    nemetonshiny:::p4_prix_table_vide(c("FASY", "QURO")), "publique")
  expect_identical(t$page, c("388", "388"))
  inf <- nemetonshiny:::.p4_prix_infos_ligne(fr, t, 1L)
  expect_identical(inf$source, "ONF automne 2024, p. 388")
  expect_identical(inf$annee, "2024")
  expect_identical(inf$licence, "CC BY 4.0")
  tp <- nemetonshiny:::p4_prix_preremplir(nemetonshiny:::p4_prix_table_vide("FASY"), "privee")
  ip <- nemetonshiny:::.p4_prix_infos_ligne(fr, tp, 1L)
  expect_match(ip$source, "^France Bois For\u00eat 2025, p\\. ")
  expect_identical(ip$licence, "r\u00e9utilisation autoris\u00e9e")
  # Sources sous le tableau : la page y figure.
  s <- nemetonshiny:::p4_prix_sources()
  expect_identical(s$pages[s$foret == "publique"], "388")
  expect_match(s$licence[s$foret == "publique"], "CC BY 4.0", fixed = TRUE)
  # Relecture d'un projet : page et licence retrouvees avec l'origine.
  p <- list(metadata = list(p4_parametres = list(prix = nemetonshiny:::p4_prix_vers_metadata(t))))
  lu <- nemetonshiny:::p4_prix_lire(p, c("FASY", "QURO"))
  expect_identical(lu$page, c("388", "388"))
  expect_identical(lu$licence, t$licence)
})

test_that("correspondance approchee : signalee, et exclue avec approchee = FALSE comme le coeur", {
  t0 <- nemetonshiny:::p4_prix_table_vide(c("PINI", "FASY"))
  ref <- nemeton::p4_prix_par_essence("privee", approchee = TRUE)
  skip_if(!"PINI" %in% names(ref), "pas de PINI dans la reference privee du coeur")
  r <- nemetonshiny:::p4_prix_preremplir(t0, "privee")
  expect_equal(r$prix[r$code == "PINI"], unname(ref[["PINI"]]))
  expect_true(r$approchee[r$code == "PINI"])
  expect_false(r$approchee[r$code == "FASY"])
  r2 <- nemetonshiny:::p4_prix_preremplir(t0, "privee", approchee = FALSE)
  expect_true(is.na(r2$prix[r2$code == "PINI"]))
  expect_false(is.na(r2$prix[r2$code == "FASY"]))
  expect_identical(
    names(nemeton::p4_prix_par_essence("privee", approchee = FALSE)),
    setdiff(names(ref), "PINI"))
})

test_that("identifiants d'input : sans collision, toujours des noms valides", {
  codes <- c("A-B", "A.B", "A_B", "A B", "FASY", "QURO", "\u00e9a")
  id <- nemetonshiny:::p4_prix_id(codes)
  expect_false(anyDuplicated(id) > 0L)
  expect_true(all(grepl("^[A-Za-z0-9_]+$", id)))
  expect_identical(nemetonshiny:::p4_prix_id(c("FASY", "QURO")), c("FASY", "QURO"))
})

test_that("libelle : libelle_<langue> quand le coeur le fournit, sinon le francais", {
  # Le coeur ne publie que libelle_fr (verifie) : l'anglais retombe sur le francais.
  expect_false("libelle_en" %in% names(nemeton::p4_prix_reference()))
  fr <- nemetonshiny:::p4_prix_table_vide("FASY", "fr")$libelle
  expect_identical(nemetonshiny:::p4_prix_table_vide("FASY", "en")$libelle, fr)
})

test_that("validation cote service : nombre, au moins 0, fini ; cle i18n, jamais le texte du coeur", {
  expect_null(nemetonshiny:::p4_prix_valider(c(0, 12.5, NA)))
  expect_identical(nemetonshiny:::p4_prix_valider(-1), "p4_prix_err_negatif")
  expect_identical(nemetonshiny:::p4_prix_valider(c(5, Inf)), "p4_prix_err_fini")
  expect_identical(nemetonshiny:::p4_prix_valider(NaN), "p4_prix_err_nombre")
  expect_identical(nemetonshiny:::p4_prix_valider("abc"), "p4_prix_err_nombre")
  ecrit <- FALSE
  testthat::local_mocked_bindings(
    update_project_metadata = function(...) { ecrit <<- TRUE; TRUE },
    .package = "nemetonshiny")
  for (v in list(-5, Inf)) {
    t <- nemetonshiny:::p4_prix_table_vide("FASY"); t$prix <- v; t$source <- "saisi"
    e <- tryCatch(nemetonshiny:::p4_prix_enregistrer(.projet_prix(), t),
                  error = function(e) e)
    expect_s3_class(e, "nemetonshiny_p4_prix_refuse")
    expect_true(e$cle %in% c("p4_prix_err_negatif", "p4_prix_err_fini"))
    expect_false(is.null(nemetonshiny:::TRANSLATIONS[[e$cle]]))
  }
  expect_false(ecrit)
})

test_that("une erreur inattendue du coeur devient la cle generique, sans son texte anglais", {
  ecrit <- FALSE
  testthat::local_mocked_bindings(
    update_project_metadata = function(...) { ecrit <<- TRUE; TRUE },
    .package = "nemetonshiny")
  testthat::local_mocked_bindings(
    p4_parametres = function(...) stop("Boom: internal core failure"),
    .package = "nemeton")
  t <- nemetonshiny:::p4_prix_synchroniser(nemetonshiny:::p4_prix_table_vide("FASY"), 40)
  e <- suppressMessages(tryCatch(
    nemetonshiny:::p4_prix_enregistrer(.projet_prix(), t), error = function(e) e))
  expect_s3_class(e, "nemetonshiny_p4_prix_refuse")
  expect_identical(e$cle, "p4_prix_err_generique")
  expect_false(grepl("Boom", conditionMessage(e), fixed = TRUE))
  expect_false(ecrit)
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

# --- mission 301 : Dg a l'hectare, par essence -----------------------------------

inv_301 <- function() {
  # UGF u1 : placette A (100 m2) 2 chenes de 50 cm ; placette B (400 m2) 12 charmes
  # de 20 cm et 1 chene de 30 cm. UGF u2 : 3 hetres de 40 cm (sous le seuil).
  data.frame(
    id_ugf = c("u1", "u1", "u1", "u2"),
    essence = c("QURO", "CABE", "QURO", "FASY"),
    diametre_cm = c(50, 20, 30, 40),
    nb_tiges = c(2, 12, 1, 3),
    surface_placette_m2 = c(100, 400, 400, 500),
    stringsAsFactors = FALSE)
}
mock_inv <- function(t1) testthat::local_mocked_bindings(
  .vr_placettes = function(projet) list(t1 = t1), .package = "nemetonshiny",
  .env = parent.frame())

test_that("Dg a l'hectare : les placettes de surfaces differentes ne pesent pas pareil", {
  mock_inv(inv_301())
  d <- nemetonshiny:::p4_diametre_ugf(list())
  # poids/ha : 2*10000/100 = 200 ; 12*10000/400 = 300 ; 1*10000/400 = 25
  attendu <- sqrt((200 * 50^2 + 300 * 20^2 + 25 * 30^2) / (200 + 300 + 25))
  par_tige <- sqrt((2 * 50^2 + 12 * 20^2 + 1 * 30^2) / 15)
  expect_equal(d$dg_cm[d$id_ugf == "u1"], attendu)
  expect_identical(d$source[d$id_ugf == "u1"], "dg")
  expect_false(isTRUE(all.equal(attendu, par_tige)))   # contre-epreuve : le poids compte
  expect_identical(d$n_tiges[d$id_ugf == "u1"], 15L)
})

test_that("Dg par essence : gros chenes et petits charmes, deux categories", {
  mock_inv(inv_301())
  t <- inv_301(); t$nb_tiges[1] <- 12L   # chenes : 12 + 1 tiges
  mock_inv(t)
  de <- nemetonshiny:::p4_diametre_ugf_essence(list())
  chene <- de[de$id_ugf == "u1" & de$code_p4 == "QURO", ]
  charme <- de[de$id_ugf == "u1" & de$code_p4 == "CABE", ]
  w <- c(12 * 10000 / 100, 10000 / 400)
  expect_equal(chene$dg_cm, sqrt(sum(w * c(50, 30)^2) / sum(w)))
  expect_equal(charme$dg_cm, 20)
  expect_identical(chene$source, "par_essence")
  f <- nemetonshiny:::p4_categorie_diametre
  expect_false(identical(f(chene$dg_cm, nemetonshiny:::p4_prix_categories_onf("QURO")),
                         f(charme$dg_cm, nemetonshiny:::p4_prix_categories_onf("QURO"))))
})

test_that("essence sous le seuil : Dg de l'UGF entiere, source dite", {
  mock_inv(inv_301())
  de <- nemetonshiny:::p4_diametre_ugf_essence(list())
  fa <- de[de$id_ugf == "u2" & de$code_p4 == "FASY", ]
  expect_identical(fa$source, "dg_ugf")
  expect_equal(fa$dg_cm, 40)
  qu <- de[de$id_ugf == "u1" & de$code_p4 == "QURO", ]   # 3 tiges < 10
  expect_identical(qu$source, "dg_ugf")
  expect_equal(qu$dg_cm, nemetonshiny:::p4_diametre_ugf(list())$dg_cm[1])
})

test_that("surface de placette manquante : poids par tige, source par_tige / dg_par_tige", {
  t <- inv_301(); t$surface_placette_m2 <- NA_real_; t$nb_tiges <- c(12, 12, 1, 12)
  mock_inv(t)
  expect_identical(nemetonshiny:::p4_diametre_ugf(list())$source[1], "dg_par_tige")
  de <- nemetonshiny:::p4_diametre_ugf_essence(list())
  expect_identical(de$source[de$code_p4 == "CABE"], "par_tige")
})

test_that("sans inventaire : aucune ligne par essence, categorie total", {
  testthat::local_mocked_bindings(
    .vr_placettes = function(projet) stop("pas d'inventaire"), .package = "nemetonshiny")
  expect_equal(nrow(nemetonshiny:::p4_diametre_ugf_essence(list())), 0L)
  c0 <- nemetonshiny:::p4_categories_essence("u1", "QURO",
          nemetonshiny:::p4_diametre_ugf(list()), nemetonshiny:::p4_diametre_ugf_essence(list()))
  expect_identical(c0$source, "aucune")
  expect_identical(nemetonshiny:::p4_categorie_diametre(c0$dg_cm, c("total", "25_et_moins")), "total")
})

test_that("P4 : dans une meme UGF chaque essence prend la categorie de son Dg", {
  capture <- list()
  t <- data.frame(id_ugf = "u1", essence = rep(c("QURO", "FASY"), each = 12),
                  diametre_cm = rep(c(55, 22), each = 12), nb_tiges = 1,
                  surface_placette_m2 = 400, stringsAsFactors = FALSE)
  testthat::local_mocked_bindings(
    .vr_placettes = function(projet) list(t1 = t),
    project_ndp_level = function(project) 0L, .package = "nemetonshiny")
  testthat::local_mocked_bindings(
    indicateur_p4_rendement_net = function(x, parametres = NULL, ndp = 0L) {
      capture[[length(capture) + 1L]] <<- parametres$prix$par_essence
      x$P4 <- 1; x
    }, .package = "nemeton")
  org <- function(cd) list(source = "foret_publique", categorie = "diametre_ugf", annee = 2024L)
  projet <- list(metadata = list(p4_parametres = list(prix = list(
    par_essence = list(QURO = 90, FASY = 40), origine = list(QURO = org(), FASY = org())))))
  p <- list(prix = list(par_essence = list(QURO = 90, FASY = 40)))
  r <- nemetonshiny:::.p4_rendement_par_diametre(projet, data.frame(ug_id = "u1"), p)
  ref <- function(k, cd) unname(nemeton::p4_prix_par_essence("publique", categorie = k)[[cd]])
  f <- nemetonshiny:::p4_categorie_diametre
  kq <- f(55, nemetonshiny:::p4_prix_categories_onf("QURO"))
  kc <- f(22, nemetonshiny:::p4_prix_categories_onf("FASY"))
  expect_equal(capture[[1]]$QURO, ref(kq, "QURO"))
  expect_equal(capture[[1]]$FASY, ref(kc, "FASY"))
  expect_identical(attr(r, "prix_essence")$source, c("par_essence", "par_essence"))
})
