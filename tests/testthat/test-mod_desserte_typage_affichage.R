# Affichage du typage relatif de la desserte (mission 274, reliquat de #409) :
# `.typage_seuils_ui()` (parts demandees + seuils de flux) et `.typage_recap_ui()`
# (colonne « Part »). Les resultats sont ceux du VRAI `run_desserte_typage()`
# (vrai `typer_desserte()`, vrai `volume_mobilisable()`) ; seule la construction
# du graphe de troncons est remplacee, comme dans test-service_desserte_typage.R.

.aff_graphe <- function(flux, longueur = rep(100, length(flux))) {
  n <- length(flux)
  geom <- sf::st_sfc(lapply(seq_len(n), function(i)
    sf::st_linestring(rbind(c(0, 10 * i), c(100, 10 * i)))), crs = 2154)
  sf::st_sf(longueur = longueur, flux_test = flux, geometry = geom)
}

.aff_typage <- function(flux, parts, echelle = 1) {
  skip_if_not_installed("foretaccess")
  skip_if_not_installed("nemeton")
  skip_if_not_installed("terra")
  cache <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(cache, recursive = TRUE, showWarnings = FALSE)
  r <- terra::rast(nrows = 4, ncols = 4, vals = 1,
                   xmin = 900000, xmax = 900040, ymin = 6500000, ymax = 6500040,
                   crs = "EPSG:2154")
  lignes <- sf::st_sf(id = 1L, geometry = sf::st_sfc(
    sf::st_linestring(rbind(c(900000, 6500000), c(900040, 6500040))), crs = 2154))
  saveRDS(structure(list(reseau = terra::wrap(r), lignes = lignes),
                    class = "foretaccess_reseau"),
          file.path(cache, "reseau_obj_glouton.rds"))
  parcelles <- sf::st_sf(P1 = 200, geometry = sf::st_sfc(sf::st_polygon(list(rbind(
    c(900000, 6500000), c(900040, 6500000), c(900040, 6500040),
    c(900000, 6500040), c(900000, 6500000)))), crs = 2154))
  graphe <- structure(list(troncons = .aff_graphe(flux), noeuds = NULL, sources = NULL),
                      class = "foretaccess_reseau_graphe")
  res <- testthat::with_mocked_bindings(
    nemetonshiny:::run_desserte_typage(cache, parcelles, 0.5, 10, parts_typage = parts),
    vectoriser_reseau = function(reseau) graphe,
    calculer_flux = function(graphe, parcelles, ...) {
      graphe$troncons$flux <- graphe$troncons$flux_test * echelle
      graphe
    },
    .package = "foretaccess")
  expect_identical(res$status, "success")
  res
}

.aff_texte <- function(tag) {
  if (is.null(tag)) return("")
  gsub("\\s+", " ", htmltools::doRenderTags(tag))
}
.aff_seuils <- function(res, lang) {
  .aff_texte(nemetonshiny:::.typage_seuils_ui(res, nemetonshiny:::get_i18n(lang)))
}
.aff_recap <- function(res, lang) {
  .aff_texte(nemetonshiny:::.typage_recap_ui(res$recap, nemetonshiny:::get_i18n(lang)))
}
# Valeur de la cellule « Part » de la ligne d'un type.
.aff_part <- function(html, type) {
  m <- regmatches(html, regexec(
    sprintf("<td class=\"small\">%s</td>\\s*<td[^>]*>[^<]*</td>\\s*<td[^>]*>([^<]*)</td>", type),
    html))[[1]]
  if (length(m) < 2L) NA_character_ else m[[2]]
}

for (lang in c("fr", "en")) {
  i18n <- nemetonshiny:::get_i18n(lang)

  test_that(paste0("seuils finis : parts demandees et seuils deduits (", lang, ")"), {
    res <- .aff_typage(1:20, c(primaire = 10, secondaire = 30))
    txt <- .aff_seuils(res, lang)
    expect_identical(txt, .aff_texte(htmltools::tags$small(
      class = "text-muted d-block mt-1",
      sprintf(i18n$t("dess_typage_seuils_deduits"), "10", "30",
              format(round(res$seuils[["secondaire"]], 1)),
              format(round(res$seuils[["primaire"]], 1))))))
    expect_match(txt, "10"); expect_match(txt, "30")
    expect_match(txt, format(res$seuils[["primaire"]]))
    expect_match(txt, format(res$seuils[["secondaire"]]))
    expect_no_match(txt, "∞|Inf")
  })

  test_that(paste0("part primaire 0 : aucun primaire dit, pas d'infini (", lang, ")"), {
    res <- .aff_typage(1:20, c(primaire = 0, secondaire = 30))
    expect_identical(res$seuils[["primaire"]], Inf)
    txt <- .aff_seuils(res, lang)
    expect_no_match(txt, "∞|Inf")
    expect_match(txt, sub(".*; ", "", sprintf(i18n$t("dess_typage_seuils_sans_primaire"),
                                              "0", "30", "x")), fixed = TRUE)
    expect_match(txt, format(res$seuils[["secondaire"]]))
  })

  test_that(paste0("part secondaire 0 : aucun secondaire dit, pas deux fois le meme seuil (", lang, ")"), {
    res <- .aff_typage(1:20, c(primaire = 10, secondaire = 0))
    expect_equal(res$seuils[["secondaire"]], res$seuils[["primaire"]])
    txt <- .aff_seuils(res, lang)
    attendu <- sprintf(i18n$t("dess_typage_seuils_sans_secondaire"), "10", "0",
                       format(res$seuils[["primaire"]]))
    expect_identical(txt, .aff_texte(htmltools::tags$small(
      class = "text-muted d-block mt-1", attendu)))
    # Un seul seuil chiffre : plus de « secondaire >= x, primaire >= x ».
    expect_length(gregexpr("≥", txt)[[1]], 1L)
  })

  test_that(paste0("parts toutes deux a 0 : tout tertiaire parce que demande (", lang, ")"), {
    res <- .aff_typage(1:20, c(primaire = 0, secondaire = 0))
    txt <- .aff_seuils(res, lang)
    expect_match(txt, sprintf(i18n$t("dess_typage_parts_nulles"), "0", "0"), fixed = TRUE)
    expect_no_match(txt, "∞|Inf")
  })

  test_that(paste0("flux tous nuls ou absents : message dedie, aucun seuil (", lang, ")"), {
    # Flux nuls : vrai resultat du service. Flux absents : le cœur refuse de
    # typer (« no rows to aggregate », erreur du service, rien a afficher) ;
    # l'ecran ne voit alors que les seuils rendus par `.seuils_depuis_parts()`.
    res <- .aff_typage(rep(0, 10), c(primaire = 10, secondaire = 30))
    absents <- res
    absents$seuils <- nemetonshiny:::.seuils_depuis_parts(rep(NA_real_, 10),
                                                          rep(100, 10), 10, 30)
    for (r in list(res, absents)) {
      expect_identical(unname(r$seuils[c("secondaire", "primaire")]), c(Inf, Inf))
      txt <- .aff_seuils(r, lang)
      expect_match(txt, i18n$t("dess_typage_aucun_flux"), fixed = TRUE)
      expect_no_match(txt, "\u2265|\u221e|Inf")
    }
  })

  test_that(paste0("classe sous-remplie : parts demandees et obtenues toutes deux dites (", lang, ")"), {
    # 4 troncons sur 20 portent du flux (20 % de la longueur) : le secondaire
    # demande 30 % mais ne peut en remplir que 10 %.
    res <- .aff_typage(c(rep(0, 16), 1, 2, 3, 4), c(primaire = 10, secondaire = 30))
    expect_lt(res$parts_obtenues[["secondaire"]], 30)
    html <- .aff_recap(res, lang)
    expect_match(html, i18n$t("dess_typage_col_part"), fixed = TRUE)
    expect_identical(.aff_part(html, "secondaire"),
                     sprintf("%.1f %%", res$parts_obtenues[["secondaire"]]))
    expect_identical(.aff_part(html, "primaire"),
                     sprintf("%.1f %%", res$parts_obtenues[["primaire"]]))
    expect_identical(.aff_part(html, "tertiaire"),
                     sprintf("%.1f %%", res$parts_obtenues[["tertiaire"]]))
    # Les parts demandees (30 %) restent dites a cote, dans la ligne des seuils.
    expect_match(.aff_seuils(res, lang), "30")
  })
}

test_that("colonne « Part » : parts obtenues du recap reel, jamais les demandees", {
  # Ex aequo : 6 troncons sur 10 au meme flux deviennent tous primaires (60 %).
  res <- .aff_typage(c(rep(5, 6), 1, 2, 3, 4), c(primaire = 10, secondaire = 30))
  html <- .aff_recap(res, "fr")
  expect_identical(.aff_part(html, "primaire"), "60.0 %")
  expect_false(identical(.aff_part(html, "primaire"), "10.0 %"))
})

test_that("seuils : sans parts demandees ou sans seuils, rien n'est affiche", {
  i18n <- nemetonshiny:::get_i18n("fr")
  expect_null(nemetonshiny:::.typage_seuils_ui(list(), i18n))
  expect_null(nemetonshiny:::.typage_seuils_ui(list(seuils = c(secondaire = 1, primaire = 2)), i18n))
})

# ---- Mission 368 : troncons « indetermine » (foretaccess >= 2.6.4) ----------
# Longueur 100 m par troncon ; flux NA = volume d'une parcelle manquant.

.aff_indetermine <- function(flux) {
  skip_if_not_installed("foretaccess", "2.6.4")
  suppressWarnings(.aff_typage(flux, c(primaire = 10, secondaire = 30)))
}

for (lang in c("fr", "en")) {
  libelle <- if (lang == "fr") "Ind\u00e9termin\u00e9" else "Undetermined"
  i18n <- nemetonshiny:::get_i18n(lang)

  test_that(paste0("indetermine : ligne, tiret, parts sur le classe, note (", lang, ")"), {
    res <- .aff_indetermine(c(10, 5, 1, NA))
    expect_identical(res$recap$type[nrow(res$recap)], "indetermine")
    expect_equal(res$parts_obtenues,
                 c(primaire = 100, secondaire = 100, tertiaire = 100) / 3)
    html <- .aff_recap(res, lang)
    for (type in c("primaire", "secondaire", "tertiaire")) {
      expect_identical(.aff_part(html, type), "33.3 %")
    }
    expect_identical(.aff_part(html, libelle), "\u2014")
    expect_match(html, "0.10 km", fixed = TRUE)
    expect_no_match(html, ">indetermine<")
    expect_match(html, i18n$t("dess_typage_indetermine_note"), fixed = TRUE)
    expect_match(i18n$t("dess_typage_indetermine_note"), "volume")
  })

  test_that(paste0("tout indetermine : ni part ni message de flux (", lang, ")"), {
    res <- .aff_indetermine(rep(NA_real_, 3))
    expect_null(res$parts_obtenues)
    html <- .aff_recap(res, lang)
    expect_identical(.aff_part(html, libelle), "\u2014")
    expect_match(html, "0.30 km", fixed = TRUE)
    expect_no_match(html, "%")
    expect_identical(.aff_seuils(res, lang), "")
  })

  test_that(paste0("sans indetermine : tableau sans note (", lang, ")"), {
    html <- .aff_recap(.aff_typage(c(10, 5, 1), c(primaire = 10, secondaire = 30)), lang)
    expect_identical(.aff_part(html, "primaire"), "33.3 %")
    expect_no_match(html, i18n$t("dess_typage_indetermine_note"), fixed = TRUE)
    expect_match(html, "^ ?<table")
    expect_no_match(html, libelle)
  })
}

test_that("un ancien typage.rds se relit et s'affiche comme avant", {
  cache <- withr::local_tempdir()
  ancien <- list(status = "success", engine = "glouton",
                 recap = data.frame(type = c("primaire", "tertiaire"),
                                    longueur = c(100, 300)))
  saveRDS(ancien, file.path(cache, "typage.rds"))
  res <- nemetonshiny:::.load_cached_typage(cache)
  html <- .aff_recap(res, "fr")
  expect_identical(.aff_part(html, "primaire"), "25.0 %")
  expect_identical(.aff_part(html, "tertiaire"), "75.0 %")
  expect_no_match(html, "Ind\u00e9termin\u00e9")
})

.aff_carte <- function(types, lang = "fr") {
  d <- sf::st_transform(.aff_graphe(seq_along(types)), 4326)
  d$type <- types
  nemetonshiny:::.typage_carte_couche(leaflet::leaflet(), d,
                                      nemetonshiny:::get_i18n(lang))$x$calls
}
.aff_appel <- function(calls, methode) {
  Filter(function(x) identical(x$method, methode), calls)
}

test_that("carte : indetermine en gris neutre, sans legende liee au groupe", {
  calls <- .aff_carte(c("primaire", NA))
  lignes <- .aff_appel(calls, "addPolylines")[[1]]$args
  expect_identical(lignes[[4]]$color, c("#C62828", "#9E9E9E"))
  expect_true("Ind\u00e9termin\u00e9" %in% unlist(lignes))
  # `addLegend(group = )` laisse des ecouteurs que removeControl() ne retire pas.
  expect_length(.aff_appel(calls, "addLegend"), 0L)
})

test_that("carte : sans indetermine, couleurs inchangees", {
  calls <- .aff_carte(c("primaire", "tertiaire"))
  expect_identical(.aff_appel(calls, "addPolylines")[[1]]$args[[4]]$color,
                   c("#C62828", "#2E7D32"))
})

.aff_legende <- function(types, visible, lang = "fr") {
  nemetonshiny:::.typage_legende(leaflet::leaflet(), types, visible,
                                 nemetonshiny:::get_i18n(lang))$x$calls
}

test_that("legende : posee sans group, avec son layerId", {
  calls <- .aff_legende(c("primaire", "indetermine"), TRUE)
  expect_identical(calls[[1]]$method, "removeControl")
  legende <- .aff_appel(calls, "addLegend")[[1]]$args[[1]]
  expect_null(legende$group)
  expect_identical(legende$layerId, "dess_type_legend")
  expect_identical(as.character(legende$colors), c("#C62828", "#9E9E9E"))
})

test_that("legende : retiree sans indetermine (retypage)", {
  calls <- .aff_legende(c("primaire", "tertiaire"), TRUE)
  expect_length(.aff_appel(calls, "removeControl"), 1L)
  expect_length(.aff_appel(calls, "addLegend"), 0L)
})

test_that("legende : absente quand la couche est eteinte", {
  calls <- .aff_legende(c("primaire", "indetermine"), FALSE)
  expect_length(.aff_appel(calls, "removeControl"), 1L)
  expect_length(.aff_appel(calls, "addLegend"), 0L)
})

test_that("legende : libelles traduits", {
  types <- c("primaire", "secondaire", "tertiaire", "indetermine")
  lab <- function(lang) as.character(.aff_appel(
    .aff_legende(types, TRUE, lang), "addLegend")[[1]]$args[[1]]$labels)
  expect_identical(lab("en"),
                   c("Primary", "Secondary", "Tertiary", "Undetermined"))
  expect_identical(lab("fr"),
    c("Primaire", "Secondaire", "Tertiaire", "Ind\u00e9termin\u00e9"))
})

test_that("messages de seuils : avec indetermine, seul le reseau classe", {
  base <- list(seuils = c(tertiaire = 0, secondaire = Inf, primaire = Inf),
    recap = data.frame(type = c("tertiaire", "indetermine"),
                       longueur = c(100, 100)))
  for (parts in list(c(primaire = 0, secondaire = 0),
                     c(primaire = 10, secondaire = 30))) {
    res <- c(base, list(parts_demandees = parts))
    expect_match(.aff_seuils(res, "fr"), "tout le r\u00e9seau class\u00e9 reste")
    expect_match(.aff_seuils(res, "en"), "whole classified network stays")
    res$recap <- res$recap[1, ]
    expect_match(.aff_seuils(res, "fr"), "tout le r\u00e9seau reste")
    expect_match(.aff_seuils(res, "en"), "whole network stays")
  }
})
