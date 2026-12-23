# Mission 119 : module UGF, fenetre des prix du bois sur pied (P4).
# Le module ne lit ni n'ecrit les prix : ces tests verifient le cablage
# (ouverture, pre-remplissage, refus en lecture seule, projet courant mis a jour).

.projet_prix_mod <- function(par_essence = NULL) {
  ind <- data.frame(ug_id = c("ug1", "ug2", "ug3"),
                    species = c("FASY", "QURO", "LARI"), stringsAsFactors = FALSE)
  md <- list(id = "prix_mod")
  if (!is.null(par_essence)) {
    md$p4_parametres <- list(prix = list(
      provisoire = TRUE, par_essence = par_essence,
      origine = lapply(par_essence, function(x) list(source = "saisi"))))
  }
  list(indicators_sf = ind, metadata = md)
}

# Enregistre ce que le module montre (modale, toasts) sans session navigateur.
.espion_ui <- function() {
  e <- new.env()
  e$modales <- list(); e$toasts <- character(); e$maj <- list(); e$retiree <- 0L
  e
}

.avec_espion <- function(e, code) {
  testthat::with_mocked_bindings(
    showModal = function(ui, ...) e$modales[[length(e$modales) + 1L]] <- ui,
    removeModal = function(...) e$retiree <- e$retiree + 1L,
    showNotification = function(ui, ..., type = "default") {
      e$toasts <- c(e$toasts, paste0(type, ":", as.character(ui)))
      invisible("id")
    },
    updateNumericInput = function(session, inputId, ..., value = NULL) {
      e$maj[[inputId]] <- value
    },
    .package = "shiny", code)
}

test_that("ouverture : la fenetre liste les essences du projet, pre-remplie de ses prix", {
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"), .package = "nemetonshiny")
  e <- .espion_ui()
  app_state <- shiny::reactiveValues(
    language = "fr", current_project = .projet_prix_mod(list(FASY = 77)))
  shiny::testServer(nemetonshiny:::mod_ug_server, args = list(app_state = app_state), {
    .avec_espion(e, session$setInputs(btn_p4_prix = 1L))
  })
  expect_length(e$modales, 1L)
  html <- as.character(e$modales[[1L]])
  expect_match(html, "p4_prix_FASY", fixed = TRUE)
  expect_match(html, "p4_prix_QURO", fixed = TRUE)
  expect_match(html, "p4_prix_LARI", fixed = TRUE)
  # Pre-remplissage depuis le projet : le prix enregistre est dans la case.
  expect_match(html, "id=\"[^\"]*p4_prix_FASY\"[^>]*value=\"77\"")
  expect_false(grepl("id=\"[^\"]*p4_prix_QURO\"[^>]*value=\"[0-9]", html))
})

test_that("ouverture sans essence connue : un avertissement, pas de fenetre", {
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"), .package = "nemetonshiny")
  e <- .espion_ui()
  app_state <- shiny::reactiveValues(language = "fr", current_project = NULL)
  shiny::testServer(nemetonshiny:::mod_ug_server, args = list(app_state = app_state), {
    .avec_espion(e, session$setInputs(btn_p4_prix = 1L))
  })
  expect_length(e$modales, 0L)
  expect_true(any(grepl("^warning:", e$toasts)))
})

test_that("pre-remplissage : cases vides seulement, le toast compte les cases remplies", {
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"), .package = "nemetonshiny")
  e <- .espion_ui()
  app_state <- shiny::reactiveValues(language = "fr", current_project = .projet_prix_mod())
  attendu <- nemeton::p4_prix_par_essence("privee")
  shiny::testServer(nemetonshiny:::mod_ug_server, args = list(app_state = app_state), {
    .avec_espion(e, {
      session$setInputs(btn_p4_prix = 1L)
      # FASY saisi a la main ; LARI n'a pas de reference ; QURO est vide.
      session$setInputs(p4_prix_FASY = 12, p4_prix_QURO = NA, p4_prix_LARI = NA,
                        p4_prix_foret = "privee")
      session$setInputs(btn_p4_prix_prerempli = 1L)
    })
  })
  expect_equal(e$maj$`p4_prix_QURO`, unname(attendu[["QURO"]]))
  expect_null(e$maj$`p4_prix_FASY`)          # un prix saisi n'est jamais ecrase
  expect_null(e$maj$`p4_prix_LARI`)          # sans reference : reste vide
  toast <- grep("^message:.*prix", e$toasts, value = TRUE)
  expect_length(toast, 1L)
  expect_match(toast, "1 prix ajout", fixed = FALSE)   # 1 seule case remplie a l'instant
})

test_that("enregistrement refuse en lecture seule : rien n'est ecrit, projet inchange", {
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"), .package = "nemetonshiny")
  ecrit <- FALSE
  testthat::local_mocked_bindings(
    update_project_metadata = function(...) { ecrit <<- TRUE; TRUE },
    .package = "nemetonshiny")
  e <- .espion_ui()
  projet <- .projet_prix_mod()
  app_state <- shiny::reactiveValues(language = "fr", current_project = projet,
                                     readonly = TRUE)
  shiny::testServer(nemetonshiny:::mod_ug_server, args = list(app_state = app_state), {
    .avec_espion(e, {
      session$setInputs(btn_p4_prix = 1L)
      session$setInputs(p4_prix_FASY = 50, p4_prix_QURO = NA, p4_prix_LARI = NA)
      session$setInputs(btn_p4_prix_enregistrer = 1L)
    })
  })
  expect_false(ecrit)
  expect_identical(shiny::isolate(app_state$current_project), projet)
  expect_equal(e$retiree, 0L)
  expect_true(any(grepl("^warning:", e$toasts)))
})

test_that("enregistrement : le projet courant porte les prix, la fenetre se ferme", {
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"), .package = "nemetonshiny")
  ecrit <- NULL
  testthat::local_mocked_bindings(
    update_project_metadata = function(id, updates, ...) { ecrit <<- updates; TRUE },
    .package = "nemetonshiny")
  e <- .espion_ui()
  app_state <- shiny::reactiveValues(language = "fr", current_project = .projet_prix_mod())
  shiny::testServer(nemetonshiny:::mod_ug_server, args = list(app_state = app_state), {
    .avec_espion(e, {
      session$setInputs(btn_p4_prix = 1L)
      session$setInputs(p4_prix_FASY = 50, p4_prix_QURO = NA, p4_prix_LARI = NA)
      session$setInputs(btn_p4_prix_enregistrer = 1L)
    })
  })
  p <- shiny::isolate(app_state$current_project)
  prix <- p$metadata$p4_parametres$prix
  expect_true(prix$provisoire)
  expect_equal(prix$par_essence$FASY, 50)
  expect_identical(prix$origine$FASY$source, "saisi")
  expect_identical(ecrit$p4_parametres$prix, prix)
  expect_equal(e$retiree, 1L)
  expect_true(any(grepl("^message:", e$toasts)))
})

test_that("un prix negatif est refuse avec un message i18n : rien d'ecrit, fenetre ouverte", {
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"), .package = "nemetonshiny")
  ecrit <- FALSE
  testthat::local_mocked_bindings(
    update_project_metadata = function(...) { ecrit <<- TRUE; TRUE },
    .package = "nemetonshiny")
  e <- .espion_ui()
  projet <- .projet_prix_mod()
  app_state <- shiny::reactiveValues(language = "fr", current_project = projet)
  shiny::testServer(nemetonshiny:::mod_ug_server, args = list(app_state = app_state), {
    .avec_espion(e, {
      session$setInputs(btn_p4_prix = 1L)
      session$setInputs(p4_prix_FASY = -3, p4_prix_QURO = NA, p4_prix_LARI = NA)
      session$setInputs(btn_p4_prix_enregistrer = 1L)
    })
  })
  expect_false(ecrit)
  expect_identical(shiny::isolate(app_state$current_project), projet)
  expect_equal(e$retiree, 0L)
  err <- grep("^error:", e$toasts, value = TRUE)
  expect_length(err, 1L)
  expect_match(err, "n\u00e9gatif|negatif", fixed = FALSE)
  expect_false(grepl("must|price", err))
})

# Mission 294 : nom lisible des essences generiques + bandeau aligne.
.table_generique <- function() {
  data.frame(code = c("BROADLEAF_GENUS", "CONIFER_GENUS", "FASY"),
             libelle = c("BROADLEAF_GENUS", "CONIFER_GENUS", "H\u00eatre"),
             prix = NA_real_, source = NA_character_, categorie = NA_character_,
             annee = NA_integer_, page = NA_character_, licence = NA_character_,
             approchee = FALSE, stringsAsFactors = FALSE)
}

test_that("les essences generiques ont un nom lisible fr/en, jamais le code brut", {
  for (lg in c("fr", "en")) {
    i18n <- get_i18n(lg)
    for (code in c("BROADLEAF_GENUS", "CONIFER_GENUS")) {
      cel <- htmltools::renderTags(.p4_prix_essence_cellule(i18n, code, code))$html
      expect_false(grepl("_GENUS", cel), info = paste(lg, code))
      expect_true(grepl(i18n$t("p4_prix_gen_aide"), cel, fixed = TRUE))
    }
  }
  fr <- get_i18n("fr"); en <- get_i18n("en")
  expect_match(as.character(.p4_prix_essence_cellule(fr, "BROADLEAF_GENUS", "x")), "Feuillus")
  expect_match(as.character(.p4_prix_essence_cellule(en, "CONIFER_GENUS", "x")), "Conifers")
  expect_identical(.p4_prix_essence_cellule(fr, "FASY", "H\u00eatre"), "H\u00eatre")
})

test_that("la fenetre n'affiche aucun *_GENUS hors de la colonne Code", {
  testthat::local_mocked_bindings(
    p4_prix_categories_onf_projet = function(codes) "total", .package = "nemetonshiny")
  html <- as.character(.p4_prix_modal(function(x) x, get_i18n("fr"), .table_generique()))
  sans_code <- gsub("<code>[^<]*</code>", "", html); sans_code <- gsub("(id|for|name|data-[a-z-]*)=\"[^\"]*\"", "", sans_code)
  expect_false(grepl("_GENUS", sans_code))
  expect_equal(lengths(regmatches(html, gregexpr("<code>[A-Z_]*_GENUS</code>", html))), 2L)
})

test_that("bandeau : plus de liste de categorie unique, la regle par UGF est dite (mission 296)", {
  html <- as.character(.p4_prix_modal(function(x) x, get_i18n("fr"), .table_generique()))
  expect_match(html, "p4-prix-bandeau d-flex[^\"]*align-items-center")
  expect_false(grepl("p4_prix_categorie", html, fixed = TRUE))
  expect_match(html, "diam\u00e8tre de l'UGF", fixed = FALSE)
  expect_match(html, "saisi \u00e0 la main l'emporte", fixed = FALSE)
  expect_match(html, "une seule cat\u00e9gorie est publi\u00e9e", fixed = FALSE)
})

test_that("tableau par UGF : diametre, source et classe ; sans inventaire, le dire", {
  i18n <- get_i18n("fr")
  cats <- data.frame(ug_id = c("a", "b"), dg_cm = c(28.2, NA), n_tiges = c(40L, NA),
                     source = c("dg", "aucune"), classe_cm = c(30, NA),
                     stringsAsFactors = FALSE)
  h <- as.character(.p4_prix_ugf_ui(i18n, cats))
  expect_match(h, "28.2", fixed = TRUE)
  expect_match(h, "Dg à l.hectare de 40 tiges")
  expect_match(h, "classe 30 cm")
  expect_match(h, "aucun diam\u00e8tre mesur\u00e9")
  cats$source <- "aucune"
  expect_match(as.character(.p4_prix_ugf_ui(i18n, cats)), "Aucun inventaire dans ce projet")
})

test_that("tableau par UGF et par essence : Dg, source et categorie ONF lisibles (mission 301)", {
  i18n <- get_i18n("fr")
  cats <- data.frame(ug_id = "u1", dg_cm = 40, n_tiges = 30L, source = "dg",
                     classe_cm = 40, stringsAsFactors = FALSE)
  ess <- data.frame(ug_id = c("u1", "u1"), code_p4 = c("QURO", "FASY"),
                    dg_cm = c(55, 40), n_tiges = c(12L, 4L),
                    source = c("par_essence", "dg_ugf"), classe_cm = c(55, 40),
                    stringsAsFactors = FALSE)
  h <- as.character(.p4_prix_ugf_ui(i18n, cats, ess, c(QURO = "Chêne rouvre", FASY = "Hêtre")))
  expect_match(h, "Chêne rouvre")
  expect_match(h, "Dg de l'essence à l'hectare, 12 tiges")
  expect_match(h, "trop peu de tiges de l'essence (4)", fixed = TRUE)
  expect_false(grepl(">par_essence<|>dg_ugf<", h))   # pas de code brut
  expect_match(h, "<td>55</td>", fixed = TRUE)
})
