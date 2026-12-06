# Missions 146 et 190 : bandeaux du suivi sanitaire dans la barre laterale.
# Structure de l'UI uniquement, sans reseau.

.doc_monitoring <- function() {
  testthat::with_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    xml2::read_html(as.character(nemetonshiny:::mod_monitoring_ui("monitoring")))
  )
}

test_that("mission 146 : bandeaux de la sidebar", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("xml2")

  doc <- .doc_monitoring()
  xp <- function(id) sprintf("//*[@id='monitoring-%s']", id)
  dans <- function(id, ancetre) {
    length(xml2::xml_find_all(doc, paste0(ancetre, xp(id)))) == 1L
  }
  sidebar <- "//*[@id='monitoring-sidebar']"
  principal <- "//*[contains(concat(' ', normalize-space(@class), ' '), ' main ')]"
  for (id in c("source_s2_migration_banner", "validity_banners",
               "reconfort_validity_banner", "fast_zone_surfaces")) {
    expect_equal(length(xml2::xml_find_all(doc, xp(id))), 1L, info = id)
    expect_true(dans(id, sidebar), info = id)
    expect_false(dans(id, principal), info = id)
  }
})

# Mission 190 : plus aucun bandeau au-dessus des cartes ; db_status et les
# bandeaux propres a une vue (FAST, ICD) passent dans la barre laterale.
test_that("mission 190 : tous les bandeaux sont dans la sidebar, aucun uiOutput ne precede une carte", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("xml2")

  doc <- .doc_monitoring()
  xp <- function(id) sprintf("//*[@id='monitoring-%s']", id)
  sidebar <- "//*[@id='monitoring-sidebar']"
  principal <- "//*[contains(concat(' ', normalize-space(@class), ' '), ' main ')]"
  for (id in c("db_status", "fast_banner", "icd_bandeau")) {
    expect_equal(length(xml2::xml_find_all(doc, paste0(sidebar, xp(id)))), 1L, info = id)
    expect_equal(length(xml2::xml_find_all(doc, paste0(principal, xp(id)))), 0L, info = id)
  }
  # Les modules ne rendent plus leur bandeau au-dessus de la carte.
  expect_equal(length(xml2::xml_find_all(doc, "//*[@id='monitoring-fast_alerts-banner']")), 0L)
  expect_equal(length(xml2::xml_find_all(doc, "//*[@id='monitoring-icd_map-bandeau']")), 0L)
  # Aucun uiOutput ne precede un leafletOutput (frere suivant) dans la zone principale.
  avant <- xml2::xml_find_all(
    doc, paste0(principal, "//*[contains(@class,'shiny-html-output')]",
                "[following-sibling::*[contains(@class,'leaflet-output')]]"))
  expect_equal(length(avant), 0L)
})

test_that("mission 190 : le bandeau FAST est expose par le module", {
  skip_if_not_installed("shiny")
  shiny::testServer(nemetonshiny:::mod_monitoring_fast_alerts_server,
    args = list(app_state = shiny::reactiveValues(language = "fr"),
                zone_id_r = shiny::reactive(NA),
                date_range_r = shiny::reactive(Sys.Date() - c(30, 0)),
                thresholds_r = shiny::reactive(list(ndvi = 0.1, nbr = 0.1, window_days = 30))), {
      expect_true(is.function(banner_r))
  })
})
