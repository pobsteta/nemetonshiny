# Mission 146 : bandeaux du suivi sanitaire dans la barre laterale.
# Structure de l'UI uniquement, sans reseau.

test_that("seul db_status reste au-dessus des sous-onglets ; les autres bandeaux sont dans la sidebar", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("xml2")

  testthat::with_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    {
      html <- as.character(nemetonshiny:::mod_monitoring_ui("monitoring"))
      doc <- xml2::read_html(html)
      xp <- function(id) sprintf("//*[@id='monitoring-%s']", id)
      dans <- function(id, ancetre) {
        length(xml2::xml_find_all(doc, paste0(ancetre, xp(id)))) == 1L
      }
      sidebar <- "//*[@id='monitoring-sidebar']"
      principal <- "//*[contains(concat(' ', normalize-space(@class), ' '), ' main ')]"
      autres <- c("source_s2_migration_banner", "validity_banners",
                  "reconfort_validity_banner", "fast_zone_surfaces")
      for (id in autres) {
        expect_equal(length(xml2::xml_find_all(doc, xp(id))), 1L, info = id)
        expect_true(dans(id, sidebar), info = id)
        expect_false(dans(id, principal), info = id)
      }
      expect_equal(length(xml2::xml_find_all(doc, xp("db_status"))), 1L)
      expect_true(dans("db_status", principal))
      expect_false(dans("db_status", sidebar))
    }
  )
})
