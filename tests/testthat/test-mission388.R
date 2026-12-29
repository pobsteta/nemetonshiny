# Mission 388 : boutons dans un panneau a droite, P4 en deux sous-onglets,
# Itineraires lisible. Aucun calcul ne change.

.ui388 <- function(f, lang = "fr") {
  with_mocked_bindings(
    get_app_options = function() list(language = lang),
    as.character(htmltools::renderTags(f())$html))
}
.avant_apres <- function(h) {
  i <- regexpr('<aside|class="sidebar"', h)[1]
  j <- regexpr("</aside>", h, fixed = TRUE)[1]
  stopifnot(i > 0, j > i)
  list(panneau = substr(h, i, j), centre = paste0(substr(h, 1, i), substr(h, j, nchar(h))))
}

test_that("effet de la gestion, sondes et plan P4 : les boutons sont a droite", {
  cas <- list(
    list(function() nemetonshiny:::mod_effet_gestion_ui("eg"),
         c("eg-run", "eg-reference"), c("eg-tableau", "eg-intro", "eg-mention")),
    list(function() nemetonshiny:::mod_sondes_embedding_ui("sd"),
         "sd-run", c("sd-tableau", "sd-intro")),
    list(function() nemetonshiny:::mod_p4_plan_ui("p4"), "p4-actions", "p4-carte"))
  for (lang in c("fr", "en")) for (cs in cas) {
    h <- .ui388(cs[[1]], lang)
    z <- .avant_apres(h)
    expect_match(h, "sidebar-right", fixed = TRUE)
    expect_match(z$panneau, nemetonshiny:::get_i18n(lang)$t("action_plan_actions_title"),
                 fixed = TRUE)
    for (id in cs[[2]]) {
      expect_match(z$panneau, paste0('id="', id, '"'), fixed = TRUE)
      expect_false(grepl(paste0('id="', id, '"'), z$centre, fixed = TRUE))
    }
    for (id in cs[[3]]) expect_match(z$centre, paste0('id="', id, '"'), fixed = TRUE)
  }
})

test_that("les commandes du plan P4 : profil et bouton ambre en pleine largeur", {
  h <- as.character(nemetonshiny:::.p4_plan_actions_ui(
    nemetonshiny:::get_i18n("fr"), shiny::NS("t"), c(G = "generalist")))
  expect_match(h, "t-profil", fixed = TRUE)
  expect_match(h, "t-generer", fixed = TRUE)
  expect_match(h, "btn-ia btn-sm w-100", fixed = TRUE)
  plan <- as.character(nemetonshiny:::p4_plan_panel(
    NULL, nemetonshiny:::get_i18n("fr"), shiny::NS("t"), c(G = "generalist")))
  expect_false(grepl("t-profil|t-generer", plan))
})

test_that("sans P4, le plan dit quoi faire (sans projet, puis avec un projet)", {
  etat <- shiny::reactiveValues(current_project = NULL, project_id = NULL, language = "fr")
  shiny::testServer(nemetonshiny:::mod_p4_plan_server,
                    args = list(app_state = etat, family_scores = shiny::reactive(NULL)), {
    i18n <- nemetonshiny:::get_i18n("fr")
    session$flushReact()
    expect_match(output$carte$html, i18n$t("p4_vide_projet"), fixed = TRUE)
    expect_match(output$actions$html, i18n$t("p4p_actions_sans_p4"), fixed = TRUE)
    etat$current_project <- list(id = "x")
    session$flushReact()
    expect_match(output$carte$html, i18n$t("p4_vide_plan"), fixed = TRUE)
    expect_false(grepl("generer", output$actions$html, fixed = TRUE))
  })
})

.res388 <- function(donnees = c(pente = TRUE, desserte = FALSE, protection = TRUE)) {
  cat <- nemeton::itineraires_catalogue()
  list(statut = "ok", catalogue = cat, donnees = donnees,
       admissibles = data.frame(unit_id = c("ug_1", "ug_2"),
                                itineraire = names(cat)[1], admissible = TRUE,
                                raison = NA_character_),
       comparaison = NULL)
}

test_that("Itineraires : le nom de l'UGF remplace l'identifiant, sinon l'identifiant", {
  h <- as.character(nemetonshiny:::.itin_bloc_admissibles(
    .res388(), nemetonshiny:::get_i18n("fr"), c(ug_1 = "Les Hauts")))
  expect_match(h, ">Les Hauts</td>", fixed = TRUE)
  expect_false(grepl(">ug_1</td>", h, fixed = TRUE))
  expect_match(h, ">ug_2</td>", fixed = TRUE)
  expect_match(h, "itin-defile", fixed = TRUE)
  expect_null(nemetonshiny:::.itin_noms_ugf(NULL))
  expect_null(nemetonshiny:::.itin_noms_ugf(list(id = "x")))
})

test_that("Itineraires : bandeaux d'une ligne, la donnee manquante visible sans clic", {
  for (lang in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lang)
    h <- as.character(nemetonshiny:::.itin_bandeaux(.res388(), i18n))
    # ce qui reste visible, les details replies
    visible <- gsub("(?s)</summary>.*?</details>", "</summary>", h, perl = TRUE)
    expect_false(grepl("<details[^>]*open", h))
    expect_match(visible, i18n$t("itin_poids_provisoires_court"), fixed = TRUE)
    expect_false(grepl(i18n$t("itin_poids_provisoires"), visible, fixed = TRUE))
    expect_match(visible, i18n$t("itin_don_how_desserte"), fixed = TRUE)
    expect_false(grepl(i18n$t("itin_don_how_pente"), h, fixed = TRUE))
  }
})

test_that("Itineraires : deux sous-onglets statiques, classement ouvert, profil commun", {
  for (lang in c("fr", "en")) {
    h <- .ui388(function() nemetonshiny:::mod_itineraires_ui("it"), lang)
    expect_match(h, 'class="tab-pane active[^>]*data-value="classement"')
    expect_match(h, 'data-value="admissibles"', fixed = TRUE)
    expect_lt(regexpr("it-profil", h)[1], regexpr('data-value="classement"', h)[1])
    expect_match(h, "width:22rem", fixed = TRUE)
  }
})

test_that("Itineraires : le serveur montre les noms d'UGF et suit la langue et le projet", {
  skip_if_not_installed("nemeton")
  local_mocked_bindings(
    ug_build_sf = function(project, ...) data.frame(ug_id = "ug_1", label = "Les Hauts"),
    itineraires_calculer = function(project, profil, ...) .res388())
  etat <- shiny::reactiveValues(current_project = list(id = "a"), language = "fr")
  shiny::testServer(nemetonshiny:::mod_itineraires_server, args = list(app_state = etat), {
    session$setInputs(profil = "p")
    expect_match(output$admissibles$html, "Les Hauts", fixed = TRUE)
    expect_match(output$contenu$html, "Poids provisoires", fixed = TRUE)
    etat$language <- "en"
    session$flushReact()
    expect_match(output$admissibles$html, "Les Hauts", fixed = TRUE)
    expect_match(output$contenu$html, "Provisional weights", fixed = TRUE)
  })
})

test_that("un projet sans inventaire de terrain ne fait pas lire un fichier absent", {
  tn <- sf::st_sf(ug_id = "u", surface_m2 = 1,
                  geometry = sf::st_sfc(sf::st_point(c(0, 0)), crs = 2154))
  absent <- file.path(tempdir(), "absent388", "field_data.gpkg")
  local_mocked_bindings(st_layers = function(...) stop("lu a tort"), .package = "sf")
  expect_silent(r <- nemetonshiny:::.vr_gpkg_avec_ugf(list(tenements = tn), absent))
  expect_identical(r, absent)
})

test_that("la restauration lente est attendue, pas une restauration morte", {
  expect_true(nemetonshiny:::.restore_patienter("running", 1L))
  expect_false(nemetonshiny:::.restore_patienter("error", 1L))
  expect_false(nemetonshiny:::.restore_patienter("success", 1L))
  expect_false(nemetonshiny:::.restore_patienter("running", 20L))
})
