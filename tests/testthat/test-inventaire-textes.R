# Inventaire de tous les textes affiches (mission 412). Les regles sont dans
# helper-inventaire-textes.R. Ce test ne dit PAS si un texte decrit
# fidelement ce que fait le code : aucune regle generale ne le peut.

fab <- function(...) {
  lapply(list(...), function(x) list(fr = x[1], en = x[2]))
}
code <- function(txt) list(fabrique.R = parse(text = txt, keep.source = FALSE))
vrai <- function() .translations()

test_that("chaque cle a un francais et un anglais non vides", {
  expect_identical(inv_vides(fab(a = c("Oui", ""), b = c("Non", "No"))), "a")
  expect_identical(inv_vides(vrai()), character())
})

test_that("le francais n'est pas la copie de l'anglais", {
  expect_identical(
    inv_copies(fab(a = c("Stress index", "Stress index"),
                   b = c("NDVI %s", "NDVI %s"), c = c("Type", "Type"))), "a")
  expect_identical(inv_copies(vrai()), character())
})

test_that("memes %s et {..} dans les deux langues", {
  d <- fab(a = c("%s et %d", "%d and %s"), b = c("{n} UGF", "units"),
           c = c("50 % de %s", "50% of %s"))
  expect_identical(inv_formats_differents(d), c("a", "b"))
  expect_identical(inv_formats_differents(vrai()), character())
})

test_that("un guillemet cite un libelle qui existe", {
  d <- fab(a = c("Lancez \u00ab Tout calculer \u00bb.", "Run \u201cAll\u201d."),
           b = c("Tout calculer", "All"),
           c = c("Cliquez \u00ab Enregistrer \u00bb.", "Click."))
  expect_identical(inv_citations(d), "c [fr] : Enregistrer")
  d <- fab(a = c("Voir \"Absent\".", "<a href=\"u\">x</a>"))
  expect_identical(inv_citations(d), "a [fr] : Absent")
  expect_identical(inv_citations(vrai()), character())
})

test_that("\u00ab tenement \u00bb s'ecrit avec un accent en francais", {
  d <- fab(a = c("2 Tenements", "tenements"), b = c("t\u00e8nement", "tenement"))
  expect_identical(inv_tenement(d), "a")
  expect_identical(inv_tenement(vrai()), character())
})

test_that("aucun texte a trou montre sans ses arguments", {
  d <- fab(a = c("{n} UGF", "{n} units"), b = c("%s ha", "%s ha"),
           c = c("Surface", "Area"))
  expect_identical(
    inv_trous_bruts(code('p(i18n$t("a")); tags$td(if (x) i18n()$t("b"))
                          p(i18n$t("c")); p(sprintf(i18n$t("b"), 1))
                          p(i18n$t("a", n = 1))'), d),
    c("fabrique.R a", "fabrique.R b"))

  codes <- inv_sources()
  testthat::skip_if(length(codes) == 0L, "sources R/ absentes")
  expect_identical(inv_trous_bruts(codes, vrai()), character())
})

test_that("aucun texte ne dit \u00ab embedding \u00bb", {
  expect_identical(inv_mot_banni(fab(a = c("L'Embedding", "x"))), "a")
  expect_identical(inv_mot_banni(vrai()), character())
})

test_that("les cles appelees existent et recoivent leurs arguments", {
  d <- fab(a = c("%s sur %s", "%s of %s"), b = c("{n} UGF", "{n} units"))
  r <- inv_appels(code('i18n$t("zz"); i18n_r()$t(if (x) "a" else "yy")
                        sprintf(i18n$t("a"), 1); i18n$t("b", m = 2)'), d)
  expect_identical(r$inconnues, c("fabrique.R zz", "fabrique.R yy"))
  expect_length(r$arguments, 2L)

  codes <- inv_sources()
  testthat::skip_if(length(codes) == 0L, "sources R/ absentes")
  r <- inv_appels(codes, vrai())
  expect_identical(r$inconnues, character())
  expect_identical(r$arguments, character())
})

test_that("les cles jamais appelees sont listees", {
  d <- fab(vue_a = c("a", "a"), fam_b = c("b", "b"), seule_c = c("c", "c"))
  expect_identical(
    inv_jamais_appelees(code('i18n$t("vue_a"); paste0("fam_", x)'), d),
    "seule_c")

  codes <- inv_sources()
  testthat::skip_if(length(codes) == 0L, "sources R/ absentes")
  orphelines <- inv_jamais_appelees(codes, vrai())
  # Liste, sans echec : rien n'est supprime d'office.
  cat("\n", length(orphelines), "cles sans appel litteral trouve (des cles sont construites par le code,",
      "r5_appl_*, a5_appl_* : ne rien supprimer sur cette seule liste) :\n",
      strwrap(paste(orphelines, collapse = " "), 100), sep = "\n")
  expect_lt(length(orphelines), length(vrai()))
})

test_that("aucun nouveau texte ecrit en dur", {
  vus <- inv_textes_en_dur(code(
    'shiny::showNotification("Erreur de calcul"); h4("Surface", class = "a b")
     div(class = "text-muted small", i18n$t("x"))'))
  expect_identical(vus, c("fabrique.R\tErreur de calcul", "fabrique.R\tSurface"))
  expect_identical(inv_en_trop(c(vus, vus[1]), vus), vus[1])
  autres <- inv_textes_en_dur(code(
    'p(if (x) "surface" else glue("Total {n}")); tags$td("Volume brut")
     tags$script("var a = 1"); fileInput("f", "Fichier joint")'))
  expect_identical(autres, paste0("fabrique.R\t", c(
    "Fichier joint", "Total {n}", "Volume brut", "surface")))

  codes <- inv_sources()
  testthat::skip_if(length(codes) == 0L, "sources R/ absentes")
  # Liste figee a la mission 412 : elle ne doit que raccourcir. Ecrire le
  # texte dans R/utils_i18n.R plutot que de l'y ajouter.
  figes <- readLines(testthat::test_path("fixtures", "textes_en_dur.txt"),
                     encoding = "UTF-8")
  trouves <- inv_textes_en_dur(codes)
  expect_identical(inv_en_trop(trouves, figes), character())
  # une entree perimee se retire : la liste ne garde pas de place libre
  expect_identical(inv_en_trop(figes, trouves), character())
})
