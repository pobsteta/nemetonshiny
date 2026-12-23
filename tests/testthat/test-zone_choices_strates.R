# Mission 186 - listes de zones du Suivi sanitaire : quatre surfaces.
.z186 <- function(suff) {
  data.frame(id = seq_along(suff), name = paste0("projet_", suff),
             stringsAsFactors = FALSE)
}

test_that("quatre strates dans l'ordre demande, libelles FR", {
  z <- .z186(c("res", "tot", "feu", "mix"))
  ch <- nemetonshiny:::.zone_choices_strates(z, nemetonshiny:::get_i18n("fr"))
  expect_equal(names(ch), c("Surface totale", "Surface mixte",
                            "Surface feuillus", "Surface résineux"))
  expect_equal(unname(ch), c("2", "4", "3", "1"))
})

test_that("libelles EN", {
  ch <- nemetonshiny:::.zone_choices_strates(.z186(c("tot", "mix", "feu", "res")),
                                             nemetonshiny:::get_i18n("en"))
  expect_equal(names(ch), c("Total area", "Mixed area", "Broadleaved area",
                            "Coniferous area"))
})

test_that("zones etrangeres ecartees, strate absente non listee", {
  z <- data.frame(id = 1:4, name = c("autre", "p_tot", "p_sans_suffixe", "p_res"))
  ch <- nemetonshiny:::.zone_choices_strates(z, nemetonshiny:::get_i18n("fr"))
  expect_equal(names(ch), c("Surface totale", "Surface résineux"))
  expect_equal(unname(ch), c("2", "4"))
  expect_equal(nemetonshiny:::.zone_choices_strates(z[0, ], nemetonshiny:::get_i18n("fr")),
               character(0))
})

test_that("ICD reduit a la surface totale", {
  ch <- nemetonshiny:::.zone_choices_strates(.z186(c("tot", "mix", "feu")),
                                             nemetonshiny:::get_i18n("fr"),
                                             strates = "tot")
  expect_equal(names(ch), "Surface totale")
})
