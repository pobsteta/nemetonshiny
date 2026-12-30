# Mission 413 : l'essence des UGF arrive aux itineraires (BD Foret du cache,
# choix a la main, proposition de la carte des essences). Donnees simulees.

skip_si_essences <- function() {
  testthat::skip_if_not("resoudre_espar_bdforet" %in% getNamespaceExports("nemeton"),
                        "nemeton sans resoudre_espar_bdforet")
}

.carre413 <- function(x0, x1) {
  sf::st_polygon(list(rbind(c(x0, 6600000), c(x1, 6600000), c(x1, 6600100),
                            c(x0, 6600100), c(x0, 6600000))))
}
.couche413 <- function(bornes, essence) {
  sf::st_sf(essence = essence, geometry = sf::st_sfc(
    lapply(bornes, function(b) .carre413(700000 + b[1], 700000 + b[2])), crs = 2154))
}

# Trois UGF de 100 m : A = hetre 70 % ; B = feuillus 60 % + hetre 40 % ;
# C = rien de la BD Foret.
.projet413 <- function(dir, carte = TRUE) {
  dir.create(file.path(dir, "cache", "layers"), recursive = TRUE)
  sf::st_write(.couche413(list(c(0, 70), c(70, 100), c(100, 160), c(160, 200)),
                          c("H\u00eatre", "Douglas", "Feuillus", "H\u00eatre")),
               file.path(dir, "cache", "layers", "bdforet.gpkg"), quiet = TRUE)
  if (carte) {
    d <- file.path(dir, "cache", "evenements", "aef", "essences")
    dir.create(d, recursive = TRUE)
    sf::st_write(.couche413(list(c(0, 100), c(100, 200), c(200, 280)),
                            c("Douglas", "Sapin ou \u00e9pic\u00e9a", "H\u00eatre")),
                 file.path(d, "essences_2024_polygones.gpkg"), quiet = TRUE)
  }
  ugf <- .couche413(list(c(0, 100), c(100, 200), c(200, 300)), rep("x", 3))
  list(id = "p413", path = dir,
       indicators_sf = sf::st_sf(ug_id = c("A", "B", "C"),
                                 geometry = sf::st_geometry(ugf)))
}

.res413 <- function(projet) {
  u <- nemetonshiny:::.itin_unites(projet)
  nemetonshiny:::.itin_essences_resoudre(projet$path, u$unites, u$geometrie)
}

test_that("BD Foret : essence dominante par UGF et sa part ; generique = rien", {
  skip_si_essences()
  withr::with_tempdir({
    e <- .res413(.projet413(getwd()))
    expect_equal(e$essence, c("09", NA, NA))
    expect_equal(e$source, c("bdforet", NA, NA))
    expect_equal(e$part[1], 0.7, tolerance = 0.01)
  })
})

test_that("la carte propose sans jamais appliquer ; deux essences = a trancher", {
  skip_si_essences()
  withr::with_tempdir({
    e <- .res413(.projet413(getwd()))
    expect_equal(e$carte_label, c("Douglas", "Sapin ou \u00e9pic\u00e9a", "H\u00eatre"))
    expect_equal(e$carte_codes[[1]], "64")
    expect_true(all(c("61", "62") %in% e$carte_codes[[2]]))
    expect_equal(e$carte_part[3], 0.8, tolerance = 0.01)
    expect_true(is.na(e$essence[3]))
  })
})

test_that("le choix est garde, prioritaire et reversible", {
  skip_si_essences()
  withr::with_tempdir({
    p <- .projet413(getwd(), carte = FALSE)
    expect_true(nemetonshiny:::.itin_essences_ecrire(p$path, c("A", "C"), "62", "choix"))
    expect_true(nemetonshiny:::.itin_essences_ecrire(p$path, "B", "64", "carte"))
    e <- .res413(p)
    expect_equal(e$essence, c("62", "64", "62"))
    expect_equal(e$source, c("choix", "carte", "choix"))
    expect_true(nemetonshiny:::.itin_essences_ecrire(p$path, c("A", "B", "C"), NULL))
    expect_equal(.res413(p)$essence, c("09", NA, NA))
  })
})

test_that("l'essence arrive au coeur, sans toucher aux indicateurs", {
  skip_si_essences()
  skip_si_noyau_ancien <- nemetonshiny:::.itin_noyau_disponible()
  testthat::skip_if_not(skip_si_noyau_ancien)
  withr::with_tempdir({
    p <- .projet413(getwd())
    res <- nemetonshiny:::itineraires_calculer(p, "profil_gestionnaire_expert")
    expect_equal(res$statut, "ok")
    expect_equal(res$unites$essence, c("09", NA, NA))
    expect_false("essence" %in% names(p$indicators_sf))
  })
})

test_that("le bandeau compte l'essence et sa provenance, et accorde « fournies »", {
  i18n <- nemetonshiny:::get_i18n("fr")
  ess <- data.frame(unit_id = c("A", "B", "C"), essence = c("09", "62", NA),
                    source = c("bdforet", "choix", NA))
  h <- as.character(nemetonshiny:::.itin_bandeau_essences(ess, i18n))
  expect_match(h, "2 UGF sur 3")
  expect_match(h, "BD For\u00eat : 1")
  expect_match(h, "choix : 1")
  d <- as.character(nemetonshiny:::.itin_bandeau_donnees(
    list(pente = TRUE, desserte = TRUE, protection = TRUE), i18n))
  expect_match(d, "3/3 fournies")
})

test_that("« Essence manquante » remplace « Donnee manquante », sans ligne colorée", {
  adm <- data.frame(unit_id = "A", itineraire = "x", admissible = NA,
                    raison = "donnee_manquante", detail = "missing: essence")
  t_fr <- nemetonshiny:::itineraires_table_admissibles(adm, list(), nemetonshiny:::get_i18n("fr"))
  expect_equal(t_fr$raison, "Essence manquante")
  res <- list(statut = "ok", admissibles = adm, catalogue = list())
  h <- as.character(nemetonshiny:::.itin_bloc_admissibles(res, nemetonshiny:::get_i18n("fr")))
  expect_false(grepl("table-warning", h))
  expect_match(h, "itin-manque")
})

test_that("module : accepter toutes les propositions ne remplit que les UGF sans essence", {
  skip_si_essences()
  testthat::skip_if_not(nemetonshiny:::.itin_noyau_disponible())
  withr::with_tempdir({
    p <- .projet413(getwd())
    app_state <- shiny::reactiveValues(current_project = p, language = "fr")
    shiny::testServer(nemetonshiny:::mod_itineraires_server,
                      args = list(app_state = app_state), {
      session$setInputs(profil = "profil_gestionnaire_expert")
      session$setInputs(ess_tout = 1)
      # A garde la BD Foret, B (deux essences) reste a trancher, C est rempli.
      expect_equal(resultat()$essences$essence, c("09", NA, "09"))
      expect_equal(resultat()$essences$source, c("bdforet", NA, "carte"))
      session$setInputs(ess_accepter = "A")
      expect_equal(resultat()$essences$essence[1], "64")
      session$setInputs(ess_ugf = "B", ess_code = "62", ess_appliquer = 1)
      expect_equal(resultat()$essences$essence[2], "62")
      session$setInputs(ess_retirer = 1)
      expect_true(is.na(resultat()$essences$essence[2]))
    })
  })
})
