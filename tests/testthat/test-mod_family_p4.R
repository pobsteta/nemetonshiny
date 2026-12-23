# Mission 297 : la famille Production montre P4 quand il est calcule, et
# l'avertissement ne cache plus les cartes.

.p4_famille_projet <- function(...) {
  p <- .p4_projet_ref(...)
  p$indicators <- sf::st_drop_geometry(p$indicators_sf)
  p
}

.p4_etat <- function(projet) {
  shiny::reactiveValues(current_project = projet, language = "fr",
                        family_comments = list())
}

test_that("famille P : colonne P4 presente et pas dans les donnees manquantes", {
  skip_if_not_installed("nemeton")
  shiny::testServer(nemetonshiny:::mod_family_server,
    args = list(family_code = "P", app_state = .p4_etat(.p4_famille_projet())), {
    col <- nemetonshiny:::.p4_colonne_cible()
    # la vue prefere la note 0-100 (`_norm`) quand elle existe
    cn <- paste0(col, "_norm")
    expect_true(cn %in% names(indicators_data()))
    expect_true(any(!is.na(indicators_data()[[cn]])))
    html <- as.character(output$missing_warning$html %||% "")
    expect_false(grepl("P4", html, fixed = TRUE))
  })
})

test_that("contre-epreuve : sans vocation, P4 absent et dit pourquoi", {
  skip_if_not_installed("nemeton")
  shiny::testServer(nemetonshiny:::mod_family_server,
    args = list(family_code = "P",
                app_state = .p4_etat(.p4_famille_projet(vocations = FALSE))), {
    col <- nemetonshiny:::.p4_colonne_cible()
    expect_false(any(c(col, paste0(col, "_norm")) %in% names(indicators_data())))
    html <- as.character(output$missing_warning$html)
    expect_true(grepl("aucune vocation", html, fixed = TRUE))
    expect_false(grepl("Donn\u00e9es source manquantes: P4", html, fixed = TRUE))
  })
})

test_that("famille C : aucune colonne P4 ajoutee", {
  skip_if_not_installed("nemeton")
  shiny::testServer(nemetonshiny:::mod_family_server,
    args = list(family_code = "C", app_state = .p4_etat(.p4_famille_projet())), {
    expect_false(any(grepl("p4", names(indicators_data()))))
  })
})

test_that("mise en page : avertissement avant les cartes, cartes non remplissantes", {
  withr::local_options(nemeton.app_options = list(language = "fr"))
  html <- as.character(nemetonshiny:::mod_family_ui("famille_production", "P"))
  expect_lt(regexpr("famille_production-missing_warning", html, fixed = TRUE)[1],
            regexpr("famille_production-indicator_table", html, fixed = TRUE)[1])
  expect_true(grepl("family-data-row", html, fixed = TRUE))
})
