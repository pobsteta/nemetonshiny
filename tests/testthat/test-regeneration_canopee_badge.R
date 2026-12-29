# Mission 368 : le badge de canopee de reGeneration nomme la vraie source de la
# hauteur predite (`canopy_provenance()` rend « opencanopy » pour les trois).

test_that("le badge de canopee suit chm_source, en francais et en anglais", {
  for (lang in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lang)
    badge <- function(src) nemetonshiny:::regen_canopee_chm_badge(src, i18n)
    spot <- badge("spot")
    formspot <- badge("theia_formspot")
    expect_match(spot$label, "(SPOT)", fixed = TRUE)
    expect_match(formspot$label, "(FORMSpoT)", fixed = TRUE)
    expect_identical(formspot$tooltip, i18n$t("chm_formspot_aide"))
    for (src in list("opencanopy", "none", NULL)) {
      autre <- badge(src)
      expect_no_match(paste(autre$label, autre$tooltip), "Open-Canopy|SPOT")
    }
  }
  i18n <- nemetonshiny:::get_i18n("fr")
  expect_identical(nemetonshiny:::regen_canopee_chm_badge("x", i18n)$label,
                   "Canop\u00e9e : hauteur pr\u00e9dite par un mod\u00e8le")
})

test_that("l'infobulle d'une source inconnue ne dit pas « satellite »", {
  for (lang in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lang)
    for (src in list("opencanopy", "x", NULL)) {
      aide <- nemetonshiny:::regen_canopee_chm_badge(src, i18n)$tooltip
      expect_no_match(aide, "satellite")
      expect_match(aide, "image")
    }
  }
})
