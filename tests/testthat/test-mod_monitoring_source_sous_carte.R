# Mission 113 : la ligne Source et le bandeau bleu d'information s'affichent
# SOUS la carte (ordre du DOM), jamais au-dessus.

.pos <- function(html, motif) {
  p <- regexpr(motif, html, fixed = TRUE)[[1]]
  expect_true(p > 0L, info = motif)
  p
}

.html_ui <- function(f, id = "m") {
  paste(as.character(f(id)), collapse = " ")
}

test_that("Alertes FAST : carte, puis bandeau bleu, puis Source ; plus de banner au-dessus (mission 190)", {
  h <- .html_ui(nemetonshiny:::mod_monitoring_fast_alerts_ui)
  carte <- .pos(h, 'id="m-map"')
  expect_lt(carte, .pos(h, 'id="m-resolution_badge"'))
  expect_lt(.pos(h, 'id="m-resolution_badge"'), .pos(h, 'id="m-source_s2"'))
  expect_false(grepl('id="m-banner"', h, fixed = TRUE))
})

test_that("Carte FAST : le bandeau bleu vient apres la carte", {
  h <- .html_ui(nemetonshiny:::mod_monitoring_pixel_map_ui)
  expect_lt(.pos(h, 'id="m-map"'), .pos(h, "alert alert-info"))
})

test_that("Carte FORDEAD : Source apres la carte, hors du conteneur de l'overlay", {
  h <- .html_ui(nemetonshiny:::mod_monitoring_fordead_map_ui)
  expect_lt(.pos(h, 'id="m-map"'), .pos(h, 'id="m-source_s2"'))
  expect_lt(.pos(h, 'id="m-overlay"'), .pos(h, 'id="m-source_s2"'))
  # la carte reste en UI statique, dans le conteneur `position: relative`
  expect_lt(.pos(h, "position: relative"), .pos(h, 'id="m-map"'))
})

test_that("ICD : Source apres la carte, plus d'avertissement au-dessus (mission 190)", {
  h <- .html_ui(nemetonshiny:::mod_monitoring_icd_ui)
  carte <- .pos(h, 'id="m-map"')
  expect_lt(carte, .pos(h, 'id="m-source_s2"'))
  expect_false(grepl('id="m-bandeau"', h, fixed = TRUE))
})

test_that("Carte RECONFORT : Source apres la carte", {
  h <- .html_ui(nemetonshiny:::mod_monitoring_reconfort_map_ui)
  expect_lt(.pos(h, 'id="m-map"'), .pos(h, 'id="m-source_s2"'))
})
