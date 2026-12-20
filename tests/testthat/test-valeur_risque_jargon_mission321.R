# Mission 321 : aucun texte affich\u00e9 de \u00ab Valeur & risque \u00bb ne montre un num\u00e9ro de lot,
# un nom de colonne (snake_case) ni \u00ab Vc t1 \u00bb.
.vr321_chaines <- function() {
  cles <- grep("^(vr_|valeur_risque_|eg_)", names(TRANSLATIONS), value = TRUE)
  out <- list()
  for (k in cles) for (lg in c("fr", "en")) {
    v <- TRANSLATIONS[[k]][[lg]]
    if (is.character(v) && length(v) == 1L) out[[paste(k, lg)]] <- v
  }
  out
}
.vr321_jargon <- function(x) {
  grepl("\\blots? [0-9]", x, ignore.case = TRUE) ||
    grepl("\\b[a-z][a-z0-9]*(_[a-z0-9]+)+\\b", gsub("%[sd]", "", x)) ||
    grepl("\\bVc t[01]\\b", x)
}

test_that("les trois textes corrig\u00e9s disent le nouveau texte (fr, en)", {
  fr <- get_i18n("fr"); en <- get_i18n("en")
  expect_match(fr$t("vr_prod_net_de"), "compt\u00e9es \u00e0 part (pertes catastrophiques)", fixed = TRUE)
  expect_match(en$t("vr_prod_net_de"), "counted separately (catastrophic losses)", fixed = TRUE)
  expect_match(fr$t("vr_prod_net_de_sans_sin"), "sans fichier de sinistres", fixed = TRUE)
  expect_match(en$t("vr_prod_net_de_sans_sin"), "without a disasters file", fixed = TRUE)
  expect_match(fr$t("vr_ri_rot_p4_val"), "En mode p4, la part du capital perdue par an", fixed = TRUE)
  expect_match(en$t("vr_ri_rot_p4_val"), "In p4 mode, the share of capital lost per year", fixed = TRUE)
  expect_match(fr$t("vr_prod_info_p4"), "gain en valeur de l'indicateur P4", fixed = TRUE)
  expect_match(en$t("vr_prod_info_p4"), "value gain of the P4 indicator", fixed = TRUE)
  expect_identical(fr$t("vr_prod_den_vc_t1"), "capital \u00e0 la date de l'inventaire")
  expect_identical(en$t("vr_prod_den_vc_t1"), "capital at the inventory date")
})

test_that("aucune cha\u00eene de Valeur & risque ne contient lot N, snake_case ni Vc t1", {
  ch <- .vr321_chaines()
  expect_gt(length(ch), 200)
  mauvais <- names(ch)[vapply(ch, .vr321_jargon, logical(1))]
  expect_identical(mauvais, character(0))
})

test_that("contre-\u00e9preuve : le d\u00e9tecteur voit l'ancien texte", {
  anciens <- c("Net de ... tant que le lot 3 n'est pas l\u00e0",
               "\u03b4 ne remplace pas p4_gain_valeur.", "capital (Vc t1)")
  expect_identical(vapply(anciens, .vr321_jargon, logical(1), USE.NAMES = FALSE),
                   c(TRUE, TRUE, TRUE))
  expect_false(.vr321_jargon("capital \u00e0 la date de l'inventaire"))
})
