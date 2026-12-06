# Mission 187 : les graphiques du suivi sanitaire lisent la MEME source
# Sentinel-2 que la carte affichee, et l'affichent (ligne « Source : ... »).

.lire_r_187 <- function(f) {
  chemin <- testthat::test_path("..", "..", "R", f)
  if (!file.exists(chemin)) testthat::skip("sources R/ absentes (paquet installe)")
  paste(readLines(chemin, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

.scene_187 <- function(projet, nom_dossier) {
  d <- file.path(projet, "cache", "layers", nom_dossier, "S2A_scene_1")
  dir.create(d, recursive = TRUE)
  d
}

# --- Source de la carte, jamais un choix propre au graphique --------------------

test_that("la source d'un graphique est la source LUE de la carte, a defaut la declaree", {
  f <- nemetonshiny:::.source_s2_de_carte
  expect_identical(f("sen2cor", list(source = "theia", repli = TRUE)), "theia")
  expect_identical(f("theia", list(source = "sen2cor", repli = FALSE)), "sen2cor")
  expect_identical(f("theia", list(source = NA_character_, repli = FALSE)), "theia")
  expect_identical(f("sen2cor", NULL), "sen2cor")
})

test_that("une serie d'une autre source que la carte est refusee, jamais affichee", {
  ok <- nemetonshiny:::.source_s2_serie_conforme
  expect_true(ok(list(source = "theia", repli = FALSE), "theia"))
  expect_true(ok(list(source = "sen2cor", repli = FALSE), "sen2cor"))
  expect_false(ok(list(source = "sen2cor", repli = TRUE), "theia"))
  expect_false(ok(list(source = "theia", repli = TRUE), "sen2cor"))
  # Serie non etiquetee : ne contredit pas la carte.
  expect_true(ok(NULL, "theia"))
  expect_true(ok(list(source = NA_character_, repli = FALSE), "theia"))
})

test_that("le message « pas de serie » nomme la source de la carte, dans les deux langues", {
  for (l in c("fr", "en")) {
    i18n <- get_i18n(l)
    m <- nemetonshiny:::.source_s2_message_pas_de_serie("theia", i18n)
    expect_match(m, "THEIA", fixed = TRUE)
    expect_false(grepl("%", m, fixed = TRUE))
    expect_false(grepl("Sen2Cor", m, fixed = TRUE))
  }
  expect_match(nemetonshiny:::.source_s2_message_pas_de_serie(
    "sen2cor", get_i18n("fr")), "Sen2Cor", fixed = TRUE)
})

# --- Bandes FAST : une source, sans repli ---------------------------------------

test_that("les bandes d'une source ne basculent jamais sur l'autre", {
  projet <- withr::local_tempdir()
  # Scenes seulement dans la source Sen2Cor.
  .scene_187(projet, "sentinel2_sen2cor")
  b <- nemetonshiny:::.source_s2_bandes_de_source(projet, "sen2cor")
  expect_identical(b$source, "sen2cor")
  expect_true(dir.exists(b$dossier))
  # THEIA n'a rien : NULL, pas le dossier Sen2Cor.
  expect_null(nemetonshiny:::.source_s2_bandes_de_source(projet, "theia"))
})

test_that("la lecture des bandes dit la source lue et signale le repli", {
  l <- nemetonshiny:::.source_s2_lecture_bandes
  expect_null(l(NULL))
  expect_identical(l(list(source = "sen2cor", repli = TRUE)),
                   list(source = "sen2cor", repli = TRUE))
  expect_false(l(list(source = "theia", repli = FALSE))$repli)
})

# --- La ligne « Source » : THEIA et Sen2Cor, partout la meme --------------------

test_that("carte THEIA puis Sen2Cor : la ligne dit la source lue", {
  projet <- withr::local_tempdir()
  .scene_187(projet, "sentinel2_theia")
  .scene_187(projet, "sentinel2_sen2cor")
  i18n <- get_i18n("fr")
  for (cas in list(c("theia", "THEIA"), c("sen2cor", "Sen2Cor"))) {
    proj <- list(path = projet, metadata = list(source_s2 = cas[[1]]))
    b <- nemetonshiny:::.source_s2_fast_bandes(projet, cas[[1]])
    expect_identical(b$source, cas[[1]])
    info <- nemetonshiny:::.source_s2_info_projet(
      "fast", proj, lecture = nemetonshiny:::.source_s2_lecture_bandes(b))
    html <- paste(as.character(nemetonshiny:::.source_s2_ligne_ui(info, i18n)),
                  collapse = " ")
    expect_match(html, cas[[2]], fixed = TRUE)
    expect_match(html, "Source", fixed = TRUE)
  }
})

test_that("bandes en repli (declaree sans scene) : la ligne signale le repli", {
  projet <- withr::local_tempdir()
  .scene_187(projet, "sentinel2_sen2cor")  # THEIA declaree, mais sans scene
  b <- nemetonshiny:::.source_s2_fast_bandes(projet, "theia")
  expect_identical(b$source, "sen2cor")
  expect_true(b$repli)
  info <- nemetonshiny:::.source_s2_info_projet(
    "fast", list(path = projet, metadata = list(source_s2 = "theia")),
    lecture = nemetonshiny:::.source_s2_lecture_bandes(b))
  expect_identical(info$lue, "sen2cor")
  expect_true(info$lecture_repli)
})

# --- Cablage par vue (lecture des sources : pas d'app complete en suite rapide) --

test_that("FORDEAD et RECONFORT : serie lue dans la source de la carte, sinon message", {
  for (f in c("mod_monitoring_fordead_map.R", "mod_monitoring_reconfort_map.R")) {
    src <- .lire_r_187(f)
    expect_match(src, ".source_s2_de_carte(", fixed = TRUE, info = f)
    expect_match(src, ".source_s2_serie_conforme(", fixed = TRUE, info = f)
    expect_match(src, ".source_s2_message_pas_de_serie(", fixed = TRUE, info = f)
  }
})

test_that("ICD : la fenetre d'un pixel porte la ligne Source, la comparaison ne bascule pas", {
  src <- .lire_r_187("mod_monitoring_icd.R")
  expect_match(src, "source_ui = .source_s2_ligne_ui(", fixed = TRUE)
  expect_match(src, ".source_s2_bandes_de_source(", fixed = TRUE)
  # Plus de lecture des bandes avec repli sur l'autre source dans l'ICD.
  expect_false(grepl(".source_s2_fast_bandes(", src, fixed = TRUE))
})

test_that("ICD : .icd_modal_pixel place la ligne Source sous les graphiques", {
  ligne <- htmltools::div(class = "x-ligne-source", "Source : THEIA")
  m <- nemetonshiny:::.icd_modal_pixel(
    "t", list("e"), NULL, shiny::NS("m"), get_i18n("fr"), source_ui = ligne)
  html <- paste(as.character(m), collapse = " ")
  expect_match(html, "x-ligne-source", fixed = TRUE)
  expect_lt(regexpr("icd_g2", html, fixed = TRUE),
            regexpr("x-ligne-source", html, fixed = TRUE))
})

test_that("FAST (alertes et carte pixel) : la fenetre d'un pixel porte la ligne Source", {
  a <- .lire_r_187("mod_monitoring_fast_alerts.R")
  expect_match(a, "pixel_trend_source", fixed = TRUE)
  expect_match(a, ".source_s2_lecture_masque_fast(\n        app_state$current_project$path, zone, mask_path, src_bandes)",
               fixed = TRUE)
  p <- .lire_r_187("mod_monitoring_pixel_map.R")
  expect_match(p, "source_s2_pixel", fixed = TRUE)
  expect_match(p, "ns(\"source_s2\")", fixed = TRUE)
})
