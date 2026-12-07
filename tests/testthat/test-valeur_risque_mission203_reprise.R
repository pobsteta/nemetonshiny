# Mission 203 (reprise apres relecture) : choix des campagnes, sommier refuse,
# liens symboliques, avertissements d'import, copie temporaire.

.camp203 <- data.frame(campagne = 1:3,
                       date_inventaire = as.Date(c("2024-05-01", "2025-05-01", "2026-05-01")))

.serveur203 <- function(code, cpt) {
  q <- rlang::enquo(code)
  as <- shiny::reactiveValues(current_project = list(id = "p", path = tempfile("vr")))
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    lire_inventaire_valeur_risque = function(projet) {
      cpt$n <- cpt$n + 1L
      cpt$dernier <- projet$vr_campagnes
      if (identical(projet$vr_campagnes$t1, 99L)) {
        stop(structure(class = c("nemeton_vr_campagne_inconnue", "error", "condition"),
                       list(message = "unknown", call = NULL)))
      }
      list(t1 = data.frame(essence = "CHSE"), t0 = NULL,
           info = list(dates = list(t0 = as.Date("2025-05-01"), t1 = as.Date("2026-05-01")),
                       campagnes = .camp203))
    },
    p4_prix_lire = function(project, ...) data.frame(code = "CHSE", prix = NA_real_, source = "saisi"),
    service_valeur_risque = function(projet, ...) list(statut = "complet"),
    .package = "nemetonshiny")
  rlang::inject(shiny::testServer(nemetonshiny:::mod_valeur_risque_server, !!q,
                                  args = list(app_state = as)))
}
.h203 <- function(x) paste(as.character(if (is.list(x)) x$html else x), collapse = " ")

test_that("campagnes : defauts, choix invalide sans appel du coeur, reprise apres correction", {
  testthat::skip_if_not_installed("shiny")
  cpt <- new.env(); cpt$n <- 0L
  .serveur203(cpt = cpt, {
    session$flushReact()
    h <- .h203(output$campagnes_ui)
    expect_match(h, "value=\"2\" selected")   # t0 par defaut : l'avant-derniere
    expect_match(h, "value=\"3\" selected")   # t1 par defaut : la derniere
    expect_equal(.h203(output$message_erreur), "")
    avant <- cpt$n
    session$setInputs(camp_t0 = "3", camp_t1 = "1")      # t0 apres t1 : invalide
    session$flushReact()
    expect_equal(cpt$n, avant)                            # le coeur n'est PAS appele
    expect_match(.h203(output$message_erreur), "t0 avant t1")
    expect_match(.h203(output$campagnes_ui), "camp_t0")   # selecteurs toujours la
    session$setInputs(camp_t0 = "2", camp_t1 = "2")      # egalite : invalide aussi
    session$flushReact()
    expect_equal(cpt$n, avant)
    expect_match(.h203(output$message_erreur), "t0 avant t1")
    session$setInputs(camp_t0 = "1", camp_t1 = "3")      # correction
    session$flushReact()
    expect_gt(cpt$n, avant)
    expect_equal(cpt$dernier, list(t0 = 1L, t1 = 3L))
    expect_equal(.h203(output$message_erreur), "")
  })
})

test_that("campagnes : erreur du coeur, selecteurs gardes, effacee au changement de choix", {
  testthat::skip_if_not_installed("shiny")
  cpt <- new.env(); cpt$n <- 0L
  .serveur203(cpt = cpt, {
    session$flushReact()
    session$setInputs(camp_t0 = "1", camp_t1 = "99")      # inconnue : le coeur refuse
    session$setInputs(calculer = 1)
    session$flushReact()
    expect_match(.h203(output$message_erreur), "Campagne inconnue")
    expect_match(.h203(output$campagnes_ui), "camp_t1")   # liste memorisee
    session$setInputs(camp_t1 = "3")                      # changement de choix
    session$flushReact()
    expect_equal(.h203(output$message_erreur), "")
  })
})

test_that("campagnes : l'erreur ne survit pas a un changement de projet", {
  testthat::skip_if_not_installed("shiny")
  cpt <- new.env(); cpt$n <- 0L
  .serveur203(cpt = cpt, {
    session$flushReact()
    session$setInputs(camp_t0 = "1", camp_t1 = "99")
    session$setInputs(calculer = 1)
    session$flushReact()
    expect_match(.h203(output$message_erreur), "Campagne inconnue")
    app_state$current_project <- list(id = "q", path = tempfile("vr"))
    session$flushReact()
    expect_equal(.h203(output$message_erreur), "")
  })
})

test_that("ordre des campagnes : par date, repli numerique, inconnu laisse au coeur", {
  expect_true(.vr_ordre_campagnes_ok(.camp203, 1L, 3L))
  expect_false(.vr_ordre_campagnes_ok(.camp203, 3L, 1L))
  expect_false(.vr_ordre_campagnes_ok(.camp203, 2L, 2L))
  expect_true(.vr_ordre_campagnes_ok(.camp203, NULL, 3L))
  expect_true(.vr_ordre_campagnes_ok(NULL, 1L, 2L))
  expect_false(.vr_ordre_campagnes_ok(NULL, 2L, 1L))
})

test_that("sommier refuse (classe contrat) : le TEXTE rendu est le message du coeur", {
  cond <- list(classes = c("nemeton_vr_contrat_colonne_inconnue", "error"),
               message = "colonne inconnue : montant_ttc")
  for (l in c("fr", "en")) {
    txt <- .vr_texte_refus(cond, get_i18n(l)$t("valeur_risque_sommier_ko"), get_i18n(l))
    expect_match(txt, "colonne inconnue : montant_ttc", fixed = TRUE)
    expect_false(grepl(get_i18n(l)$t("valeur_risque_err_flux"), txt, fixed = TRUE))
  }
})

test_that("import de sommier refuse : la notification porte le message du coeur", {
  testthat::skip_if_not_installed("shiny")
  d <- withr::local_tempdir()
  as <- shiny::reactiveValues(current_project = list(id = "p", path = d))
  vu <- new.env(); vu$msg <- character()
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    lire_inventaire_valeur_risque = function(projet) NULL,
    project_is_readonly = function(...) FALSE,
    deny_if_readonly = function(...) FALSE,
    importer_paquet_flux = function(projet, zip) {
      structure(FALSE, cause = "invalide",
                condition = list(classes = c("nemeton_vr_contrat_poste_inconnu", "error"),
                                 message = "poste inconnu : XYZ"))
    }, .package = "nemetonshiny")
  testthat::local_mocked_bindings(
    showNotification = function(ui, ...) { vu$msg <- c(vu$msg, as.character(ui)); invisible() },
    .package = "shiny")
  shiny::testServer(nemetonshiny:::mod_valeur_risque_server, args = list(app_state = as), {
    session$setInputs(fichier_sommier = data.frame(datapath = "x.zip", name = "x.zip"))
    session$setInputs(importer_sommier = 1)
  })
  expect_true(any(grepl("poste inconnu : XYZ", vu$msg, fixed = TRUE)))
})

test_that("dossier avec lien symbolique : refuse, rien ecrit ; cause dossier != zip", {
  skip_on_os("windows")
  withr::with_tempdir({
    projet <- list(path = file.path(getwd(), "proj")); dir.create(projet$path)
    testthat::local_mocked_bindings(.vr_coeur = function(nom) function(chemin) list(),
                                    .package = "nemetonshiny")
    ext <- file.path(getwd(), "externe.txt"); writeLines("secret", ext)
    d <- file.path(getwd(), "export"); dir.create(d)
    writeLines("{}", file.path(d, "datapackage.json"))
    file.symlink(ext, file.path(d, "lien.txt"))
    r <- importer_paquet_flux(projet, d)
    expect_false(isTRUE(r)); expect_equal(attr(r, "cause"), "lien_symbolique")
    expect_false(dir.exists(file.path(projet$path, "sommier")))
    d2 <- file.path(getwd(), "export2"); dir.create(d2)       # lien vers un dossier
    writeLines("{}", file.path(d2, "datapackage.json"))
    file.symlink(getwd(), file.path(d2, "boucle"))
    expect_equal(attr(importer_paquet_flux(projet, d2), "cause"), "lien_symbolique")
    d3 <- file.path(getwd(), "vide"); dir.create(d3)          # dossier sans fichier
    expect_equal(attr(importer_paquet_flux(projet, d3), "cause"), "dossier")
    bidon <- file.path(getwd(), "x.zip"); writeLines("pas un zip", bidon)
    expect_equal(attr(importer_paquet_flux(projet, bidon), "cause"), "zip")
  })
})

test_that("avertissements d'import frequents traduits par classe, repli brut sinon", {
  i <- get_i18n("fr")
  avs <- list(
    list(classes = c("nemeton_vr_tva_inconnue", "warning"), message = "raw_tva"),
    list(classes = c("nemeton_vr_inventaire_vide", "warning"), message = "raw_vide"),
    list(classes = c("nemeton_vr_flux_hors_periode", "warning"), message = "raw_hp"),
    list(classes = c("nemeton_vr_rare", "warning"), message = "raw_rare"))
  txt <- .vr_textes_avertissements(avs, i)
  expect_false(any(grepl("raw_tva|raw_vide|raw_hp", txt)))
  expect_equal(txt[4], "raw_rare")
  expect_false(identical(txt, .vr_textes_avertissements(avs, get_i18n("en"))))
  for (k in c("valeur_risque_av_tva", "valeur_risque_av_vide", "valeur_risque_av_hors_periode",
              "valeur_risque_sommier_lien", "valeur_risque_sommier_dossier")) {
    for (l in c("fr", "en")) expect_false(identical(get_i18n(l)$t(k), k), info = paste(k, l))
  }
})

test_that("la copie temporaire du gpkg est supprimee apres usage", {
  withr::with_tempdir({
    f <- file.path(getwd(), "field_data.gpkg")
    sf::st_write(sf::st_sf(plot_id = "p1", geometry = sf::st_sfc(sf::st_point(c(1, 1)), crs = 2154)),
                 f, layer = "placettes", quiet = TRUE)
    tn <- sf::st_sf(ug_id = "U1", surface_m2 = 40000, geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(c(0, 0), c(0, 2), c(2, 2), c(2, 0), c(0, 0)))), crs = 2154))
    vu <- new.env()
    .vr_avec_gpkg_ugf(list(tenements = tn), f, function(g) {
      vu$g <- g; expect_true(file.exists(g)); expect_false(identical(g, f))
    })
    expect_false(file.exists(vu$g))
    expect_true(file.exists(f))
    .vr_avec_gpkg_ugf(list(), f, function(g) expect_identical(g, f))
    expect_true(file.exists(f))      # le gpkg de l'utilisateur n'est jamais supprime
  })
})
