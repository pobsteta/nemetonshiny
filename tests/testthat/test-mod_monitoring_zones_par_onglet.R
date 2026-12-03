# Mission 147 - une liste de zones PAR onglet du Suivi sanitaire (FAST,
# FORDEAD, RECONFORT, ICD), a la place de la liste unique `zone_id`.

.zones_onglet_html <- function() {
  html <- NULL
  testthat::with_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    html <- as.character(nemetonshiny:::mod_monitoring_ui("monitoring"))
  )
  html
}

test_that("chaque onglet a sa liste de zones, visible dans son seul onglet", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("bsicons")
  html <- .zones_onglet_html()

  # Plus de liste commune.
  expect_false(grepl('id="monitoring-zone_id"', html, fixed = TRUE))

  attendu <- c(zone_fast = "quick", zone_fordead = "health",
               zone_reconfort = "reconfort", zone_icd = "icd")
  for (id in names(attendu)) {
    expect_equal(lengths(regmatches(
      html, gregexpr(sprintf('id="monitoring-%s"', id), html, fixed = TRUE))),
      1L, info = id)
    # Le conditionalPanel qui entoure le select porte la condition du mode.
    motif <- sprintf("input['monitoring-mode'] == '%s'", attendu[[id]])
    pos_cond <- gregexpr(motif, html, fixed = TRUE)[[1]]
    pos_id <- regexpr(sprintf('id="monitoring-%s"', id), html, fixed = TRUE)[[1]]
    # Le dernier conditionalPanel ouvert AVANT le select est celui de son mode.
    ouvre <- gregexpr('data-display-if="[^"]*"', html)[[1]]
    ouvre <- ouvre[ouvre < pos_id]
    expect_true(length(ouvre) >= 1L, info = id)
    dernier <- substr(html, max(ouvre), max(ouvre) + 80L)
    expect_true(grepl(gsub("'", "&#39;", motif, fixed = TRUE), dernier, fixed = TRUE), info = id)
  }
})

test_that("les libelles des listes sont traduits en FR et EN", {
  for (k in c("zone_liste_fast", "zone_liste_fordead",
              "zone_liste_reconfort", "zone_liste_icd")) {
    for (l in c("fr", "en")) {
      expect_true(nzchar(nemetonshiny:::get_i18n(l)$t(k)), info = paste(k, l))
      expect_false(identical(nemetonshiny:::get_i18n(l)$t(k), k), info = k)
    }
    expect_lte(nchar(k), 30L)
  }
})
