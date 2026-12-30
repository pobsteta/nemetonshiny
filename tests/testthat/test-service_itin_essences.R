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

# Reprise apres relecture : classes de groupe, seuil, ecran.
.projet413g <- function(dir, id = "g413") {
  dir.create(file.path(dir, "cache", "layers"), recursive = TRUE)
  # A = chenes decidus 90 % ; B = hetre 10 % seulement ; C = hetre 100 %.
  sf::st_write(.couche413(list(c(0, 90), c(100, 110), c(200, 300)),
                          c("Ch\u00eanes d\u00e9cidus", "H\u00eatre", "H\u00eatre")),
               file.path(dir, "cache", "layers", "bdforet.gpkg"), quiet = TRUE)
  d <- file.path(dir, "cache", "evenements", "aef", "essences")
  dir.create(d, recursive = TRUE)
  sf::st_write(.couche413(list(c(100, 200)), "Ch\u00eanes d\u00e9cidus"),
               file.path(d, "essences_2024_polygones.gpkg"), quiet = TRUE)
  ugf <- .couche413(list(c(0, 100), c(100, 200), c(200, 300)), rep("x", 3))
  list(id = id, path = dir,
       indicators_sf = sf::st_sf(ug_id = c("A", "B", "C"),
                                 geometry = sf::st_geometry(ugf)))
}

test_that("un libelle de groupe est « a confirmer » ; sous 20 % = manquante", {
  skip_si_essences()
  withr::with_tempdir({
    e <- .res413(.projet413g(getwd()))
    expect_equal(e$a_confirmer, c(TRUE, FALSE, FALSE))
    expect_equal(e$bd_libelle[1], "Ch\u00eanes d\u00e9cidus")
    expect_true(length(e$membres[[1]]) > 1L && e$essence[1] %in% e$membres[[1]])
    expect_true(is.na(e$essence[2]))
    expect_true(e$carte_groupe[2])
    expect_false(is.na(e$carte_retenu[2]))
    i18n <- nemetonshiny:::get_i18n("fr")
    b <- paste(as.character(nemetonshiny:::.itin_bandeau_essences(e, i18n)), collapse = "")
    expect_match(b, "1 UGF sur 3")
    expect_match(b, "\u00e0 confirmer : 1")
    expect_match(b, "manquante : 1")
    h <- as.character(nemetonshiny:::.itin_bloc_essences(
      list(statut = "ok", essences = e), i18n))
    expect_match(h, "Ch\u00eanes d\u00e9cidus \\(90 %\\) \u00b7 BD For\u00eat, retenu : ")
    nom <- nemetonshiny:::.itin_essences_noms()[[e$carte_retenu[2]]]
    expect_match(h, paste("Accepter :", nom))
    en <- as.character(nemetonshiny:::.itin_bloc_essences(
      list(statut = "ok", essences = e), nemetonshiny:::get_i18n("en")))
    expect_match(en, "Deciduous oaks")
  })
})

test_that("exclu pour la seule espece retenue dans le groupe = « a trancher »", {
  ess <- data.frame(unit_id = c("A", "C"), essence = c("03", "09"),
                    a_confirmer = c(TRUE, FALSE))
  ess$membres <- list(c("02", "03"), "09")
  # Le coeur simule : « x » n'accepte que le pedoncule (02), « y » que 62.
  evaluer <- function(e) {
    d <- expand.grid(itineraire = c("x", "y"), unit_id = ess$unit_id,
                     stringsAsFactors = FALSE)
    veut <- c(x = "02", y = "62")[d$itineraire]
    d$admissible <- unname(e[match(d$unit_id, ess$unit_id)] == veut)
    d$raison <- ifelse(d$admissible, NA, "essence_absente")
    d
  }
  adm <- nemetonshiny:::.itin_a_trancher(evaluer(ess$essence), ess, evaluer)
  expect_equal(adm$a_trancher, c(TRUE, FALSE, FALSE, FALSE))
  t_fr <- nemetonshiny:::itineraires_table_admissibles(adm, list(),
                                                       nemetonshiny:::get_i18n("fr"))
  expect_equal(t_fr$etat[1], "\u00c0 trancher")
})

.module413 <- function(app_state, code) {
  testthat::skip_if_not(nemetonshiny:::.itin_noyau_disponible())
  eval(substitute(shiny::testServer(nemetonshiny:::mod_itineraires_server,
                                    args = list(app_state = app_state), code)),
       list(app_state = app_state), parent.frame())
}

test_that("module : accepter en bloc laisse les groupes ; trancher puis autre UGF", {
  skip_si_essences()
  withr::with_tempdir({
    app_state <- shiny::reactiveValues(current_project = .projet413g(getwd()),
                                       language = "fr")
    .module413(app_state, {
      session$setInputs(profil = "profil_gestionnaire_expert")
      complete <- length(choix_essences())
      session$setInputs(ess_tout = 1)
      expect_true(is.na(resultat()$essences$essence[2]))
      session$setInputs(ess_trancher_bd = "A")
      expect_lt(length(choix_essences()), complete)
      session$setInputs(ess_ugf = "A", ess_code = "02", ess_appliquer = 1)
      expect_equal(resultat()$essences$source[1], "bdforet")
      expect_false(resultat()$essences$a_confirmer[1])
      expect_length(choix_essences(), complete)
      session$setInputs(ess_trancher = "B")
      expect_lt(length(choix_essences()), complete)
      session$setInputs(ess_ugf = "C")
      expect_length(choix_essences(), complete)
    })
  })
})

test_that("module : lecture seule, rien n'est ecrit", {
  skip_si_essences()
  withr::with_tempdir({
    app_state <- shiny::reactiveValues(current_project = .projet413g(getwd()),
                                       language = "fr", readonly = TRUE)
    .module413(app_state, {
      session$setInputs(profil = "profil_gestionnaire_expert")
      session$setInputs(ess_confirmer = "A", ess_accepter = "B")
      session$setInputs(ess_ugf = "C", ess_code = "62", ess_appliquer = 1)
      session$setInputs(ess_retirer = 1)
    })
    expect_false(file.exists(file.path("data", "itin_essences.json")))
  })
})

test_that("module : changer de projet oublie l'arbitrage et ecrit dans le bon projet", {
  skip_si_essences()
  withr::with_tempdir({
    p1 <- .projet413g(file.path(getwd(), "p1"), "p1")
    p2 <- .projet413g(file.path(getwd(), "p2"), "p2")
    app_state <- shiny::reactiveValues(current_project = p1, language = "fr")
    .module413(app_state, {
      session$setInputs(profil = "profil_gestionnaire_expert")
      complete <- length(choix_essences())
      session$setInputs(ess_trancher_bd = "A")
      app_state$current_project <- p2
      session$flushReact()
      expect_length(choix_essences(), complete)
      session$setInputs(ess_confirmer = "A")
    })
    expect_false(file.exists(file.path(p1$path, "data", "itin_essences.json")))
    expect_true(file.exists(file.path(p2$path, "data", "itin_essences.json")))
  })
})
