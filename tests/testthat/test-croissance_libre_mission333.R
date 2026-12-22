# Mission 333 : encart "Votre parcelle et la croissance libre". La comparaison est
# celle du coeur (nemeton::ecart_croissance_libre()), jamais refaite ici.

.bilan333 <- function(n = 1L, statut = "complet", prel = 100) {
  ids <- paste0("u", seq_len(n))
  ligne <- function(inv, v) data.frame(id_ugf = ids, inventaire = inv, volume_m3 = v)
  list(statut = statut,
       periode = list(t0 = as.Date("2019-01-01"), t1 = as.Date("2024-01-01"), duree_ans = 5),
       capital = list(par_classe = rbind(ligne("t0", 1000), ligne("t1", 1200))),
       par_ugf = data.frame(id_ugf = ids),
       comptes_actifs = list(prelevements_m3 = prel),
       surfaces_ugf = list(t0 = data.frame(id_ugf = ids, surface_ugf_ha = 10),
                           t1 = data.frame(id_ugf = ids, surface_ugf_ha = 10)))
}
.projet333 <- function(n = 1L, ser = "C20") {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  ids <- paste0("u", seq_len(n))
  if (!is.null(ser)) {
    dir.create(file.path(d, "data"))
    saveRDS(data.frame(ug_id = ids, ser = ser), file.path(d, "data", "ugf_ser.rds"))
  }
  list(path = d, tenements = data.frame(ug_id = ids, surface_m2 = 1e5),
       ugs = data.frame(ug_id = ids, label = paste("Parcelle", seq_len(n))))
}
.html333 <- function(x, lang = "fr", deux = TRUE) {
  as.character(htmltools::as.tags(.vr_ecl_ui(x, deux, get_i18n(lang))))[1]
}

test_that("une UGF : les prelevements de la foret sont les siens", {
  skip_if(is.null(.vr_coeur("ecart_croissance_libre")), "coeur trop ancien")
  x <- service_croissance_libre(.projet333(), .bilan333())
  expect_identical(x$etat, "ok")
  expect_null(x$prelevements_raison)
  expect_equal(x$table$variation_m3_ha_an, 4, tolerance = 0.01)
  expect_equal(x$table$prelevements_m3_ha_an, 2, tolerance = 0.01)
  expect_equal(x$table$croissance_observee_m3_ha_an, 6, tolerance = 0.01)
  h <- .html333(x)
  expect_match(h, "Parcelle 1", fixed = TRUE)
  expect_match(h, "Ceci est une comparaison, pas une preuve.", fixed = TRUE)
  expect_match(h, "borne haute", fixed = TRUE)
  expect_match(h, "Croissance observ", fixed = TRUE)
})

test_that("les ventes sur pied non exploitees ne sont pas des prelevements", {
  b <- .bilan333()
  b$lots_non_exploites <- data.frame(retrait_m3 = 40)
  expect_equal(.vr_ecl_prelevements(b), 60)
})

test_that("sans sommier ou sans flux sur la periode : inconnus, jamais 0", {
  expect_identical(.vr_ecl_prelevements(.bilan333(statut = "sans_flux", prel = 0)), NA_real_)
  expect_identical(.vr_ecl_prelevements(.bilan333(statut = "sans_flux_en_periode", prel = 0)), NA_real_)
})

test_that("trois UGF : prelevements NA, croissance observee absente et dite", {
  skip_if(is.null(.vr_coeur("ecart_croissance_libre")), "coeur trop ancien")
  # Contre-epreuve : passer les 100 m3 de la foret a une UGF ferait tomber ces attentes.
  x <- service_croissance_libre(.projet333(3L), .bilan333(3L))
  expect_identical(x$prelevements_raison, "plusieurs_ugf")
  expect_true(all(is.na(x$table$prelevements_m3_ha_an)))
  expect_true(all(is.na(x$table$croissance_observee_m3_ha_an)))
  expect_equal(x$table$variation_m3_ha_an, rep(4, 3), tolerance = 0.01)
  expect_false(anyNA(x$table$ecart_m3_ha_an))
  h <- .html333(x)
  expect_match(h, "l\u00e8vements inconnus par UGF")
  expect_no_match(h, "Croissance observ\u00e9e,")
})

test_that("un seul inventaire : une phrase", {
  b <- .bilan333(statut = "sans_second_inventaire")
  x <- service_croissance_libre(.projet333(), b)
  expect_identical(x$etat, "un_inventaire")
  expect_match(.html333(x), "Il faut deux inventaires", fixed = TRUE)
  expect_match(.html333(NULL, deux = FALSE), "Il faut deux inventaires", fixed = TRUE)
  expect_null(service_croissance_libre(.projet333(), NULL))
})

test_that("SER inconnue : le repli est dit", {
  skip_if(is.null(.vr_coeur("ecart_croissance_libre")), "coeur trop ancien")
  x <- service_croissance_libre(.projet333(ser = NULL), .bilan333())
  expect_identical(x$table$statut, "ser_inconnue")
  h <- .html333(x)
  expect_match(h, "n foresti\u00e8re inconnue")
  expect_match(h, "la France enti\u00e8re", fixed = TRUE)
})

test_that("coeur sans la fonction : une phrase", {
  testthat::local_mocked_bindings(.vr_coeur = function(nom) NULL)
  x <- service_croissance_libre(.projet333(), .bilan333())
  expect_identical(x$etat, "coeur_absent")
})

test_that("aucun libelle de l'encart n'emploie le mot \u00ab effet \u00bb (fr, en)", {
  cles <- grep("^vr_ecl_", names(TRANSLATIONS), value = TRUE)
  cles <- setdiff(cles, "vr_ecl_renvoi")  # affiche dans l'onglet Effet de la gestion
  expect_gt(length(cles), 20L)
  textes <- unlist(TRANSLATIONS[cles])
  expect_length(grep("\\b(effets?|effects?)\\b", textes, ignore.case = TRUE), 0L)
})

test_that("module : l'encart s'affiche", {
  projet <- .projet333()
  app_state <- shiny::reactiveValues(current_project = projet, language = "fr")
  shiny::testServer(mod_valeur_risque_server, args = list(app_state = app_state), {
    h <- as.character(output$croissance_panel$html)
    expect_match(h, "Votre parcelle et la croissance libre", fixed = TRUE)
    expect_match(h, "Il faut deux inventaires", fixed = TRUE)
  })
})

test_that("un vrai bilan du coeur alimente l'encart (volumes par UGF)", {
  skip_if(is.null(.vr_coeur("ecart_croissance_libre")), "coeur trop ancien")
  inv <- function(date, n) data.frame(
    id_ugf = "u1", surface_ugf_ha = 10, date_inventaire = as.Date(date), mode_inventaire = "plein",
    essence = "CHSE", diametre_cm = 40, volume_m3 = 1, nb_tiges = 1L)[rep(1, n), ]
  projet <- .projet333()
  projet$vr_sources <- list(t1 = "fichier", t0 = "fichier")
  dir.create(file.path(projet$path, "valeur_risque"))
  utils::write.csv(inv("2024-01-01", 1200), row.names = FALSE,
                   file.path(projet$path, "valeur_risque", "inventaire_t1.csv"))
  utils::write.csv(inv("2019-01-01", 1000), row.names = FALSE,
                   file.path(projet$path, "valeur_risque", "inventaire_t0.csv"))
  b <- suppressWarnings(service_valeur_risque(
    projet, prix = data.frame(essence = "CHSE", prix_eur_m3 = 80)))
  x <- service_croissance_libre(projet, b)
  expect_identical(x$etat, "ok")
  expect_equal(x$table$variation_m3_ha_an, 4, tolerance = 0.01)
  expect_identical(x$prelevements_raison, "sans_sommier")
})
