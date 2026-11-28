# Mission 103 : exposition de P4 (spec 072 du coeur) dans l'app.
# Les chiffres viennent du coeur ; ces tests verifient que l'app les assemble,
# les persiste et les affiche sans les recalculer.

.carre <- function(x) sf::st_polygon(list(matrix(c(x, 0, x + 1, 0, x + 1, 1, x, 1, x, 0), ncol = 2, byrow = TRUE)))
create_projet_p4 <- function() {
  parcels <- sf::st_sf(
    id = c("p1", "p2", "p3"), geo_parcelle = c("REF001", "REF002", "REF003"),
    section = c("A", "A", "B"), numero = c("1", "2", "3"),
    contenance = c(10000, 10000, 10000),
    geometry = sf::st_sfc(.carre(0), .carre(1), .carre(2), crs = 4326))
  list(parcels = parcels, metadata = list(id = "test_project"))
}

.p4_projet_ref <- function(ndp = 3L, vocations = TRUE) {
  noms <- paste("UGF", 1:5)
  ids <- paste0("ug", 1:5)
  norm <- list(R1 = c(70, 85, 75, 95, 85), R2 = c(40, 75, 30, 70, 60),
               R3 = c(45, 70, 20, 60, 50), R4 = c(80, 50, 85, 60, 70))
  ind <- data.frame(ug_id = ids, label = noms,
                    surface_m2 = c(12, 18, 6, 3, 5) * 1e4,
                    capital = c(14000, 9000, 11000, 4000, 12000),
                    gain_valeur = c(750, 330, 380, 80, 150),
                    stringsAsFactors = FALSE)
  for (code in names(norm)) {
    col <- nemetonshiny:::.p4_colonne_indicateur(code, unlist(lapply(
      nemetonshiny:::INDICATOR_FAMILIES, function(f) f$column_names)))
    # `Ri_norm = 100 - Ri` (spec 048) : on stocke la valeur brute.
    ind[[col]] <- 100 - norm[[code]]
  }
  geom <- sf::st_sfc(lapply(1:5, function(i) sf::st_polygon(list(rbind(
    c(i, 0), c(i + .5, 0), c(i + .5, .5), c(i, .5), c(i, 0))))), crs = 2154)
  sfd <- sf::st_sf(ind, geometry = geom)
  for (f in nemeton::indicator_families()$family_column) sfd[[f]] <- c(35, 65, 30, 80, 90)
  ugs <- data.frame(ug_id = ids, label = noms, groupe = NA_character_,
                    stringsAsFactors = FALSE)
  if (vocations) {
    ugs$vocation <- c("production", "production", "production", "protection", "naturalite")
  }
  list(ugs = nemetonshiny:::.ug_onf_normaliser(ugs), indicators_sf = sfd,
       metadata = list(ndp_level = ndp))
}

test_that("vocations : la liste vient du coeur et compte les cinq vocations", {
  expect_setequal(nemetonshiny:::ug_vocations(),
                  c("production", "mixte", "protection", "accueil", "naturalite"))
})

test_that("vocation inconnue : message lisible, rien n'est ecrit", {
  projet <- nemetonshiny:::ug_init_default(create_projet_p4())
  id <- projet$ugs$ug_id[1]
  e <- expect_error(nemetonshiny:::ug_set_vocation(projet, id, "chasse"),
                    class = "nemetonshiny_vocation_inconnue")
  expect_match(conditionMessage(e), "Unknown vocation")
  expect_match(conditionMessage(e), "production")
  ok <- nemetonshiny:::ug_set_vocation(projet, id, "mixte")
  expect_identical(ok$ugs$vocation[ok$ugs$ug_id == id], "mixte")
  expect_error(nemetonshiny:::ug_set_perte_saisie(projet, id, 1.5),
               class = "nemetonshiny_perte_saisie_invalide")
  # Une valeur inconnue lue dans un fichier est ecartee avec un avertissement.
  projet$ugs$vocation <- "chasse"
  expect_warning(u <- nemetonshiny:::.ug_onf_normaliser(projet$ugs), "Unknown vocation")
  expect_true(all(is.na(u$vocation)))
})

test_that("ugs.json : aller-retour vocation + perte_saisie, schema versionne", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    testthat::local_mocked_bindings(
      get_app_options = function() list(project_dir = getwd()),
      .package = "nemetonshiny")
    pid <- suppressMessages(nemetonshiny:::create_project(name = "P4", parcels = NULL)$id)
    projet <- nemetonshiny:::ug_init_default(create_projet_p4())
    f <- file.path(nemetonshiny:::get_project_path(pid), "data", "ugs.json")

    # Sans declaration : fichier plat, version 1, aucun champ P4.
    suppressMessages(nemetonshiny:::save_ug_data(pid, projet))
    txt <- paste(readLines(f), collapse = "")
    expect_false(grepl("schema_ug|vocation|perte_saisie", txt))
    expect_warning(lu <- nemetonshiny:::load_ug_data(pid)$ugs, NA)
    expect_true(all(is.na(lu$vocation)) && all(is.na(lu$perte_saisie)))

    # Avec declaration : enveloppe versionnee, aller-retour sans perte.
    projet$ugs$vocation <- c("production", NA, "protection")
    projet$ugs$perte_saisie <- c(NA, 0.012, NA)
    suppressMessages(nemetonshiny:::save_ug_data(pid, projet))
    expect_identical(jsonlite::read_json(f)$schema_ug, nemetonshiny:::UG_SCHEMA_VERSION)
    lu <- nemetonshiny:::load_ug_data(pid)$ugs
    lu <- lu[match(projet$ugs$ug_id, lu$ug_id), ]
    expect_identical(lu$vocation, c("production", NA, "protection"))
    expect_equal(lu$perte_saisie, c(NA, 0.012, NA))

    # Effacer les declarations revient au fichier plat d'avant.
    projet$ugs$vocation <- NA_character_
    projet$ugs$perte_saisie <- NA_real_
    suppressMessages(nemetonshiny:::save_ug_data(pid, projet))
    expect_false(grepl("schema_ug", paste(readLines(f), collapse = "")))
  })
})

test_that("schema lu strictement : version future ou invalide refusee", {
  withr::with_tempdir({
    ecrire <- function(v) {
      jsonlite::write_json(list(schema_ug = v, ugs = list(ug_id = "a", label = "A",
                                                          groupe = "G")),
                           "u.json", auto_unbox = TRUE, na = "null")
    }
    ecrire(99L)
    expect_error(nemetonshiny:::.ug_schema_lire("u.json"),
                 class = "nemetonshiny_schema_ug_futur")
    ecrire("x")
    expect_error(nemetonshiny:::.ug_schema_lire("u.json"), "Invalid ugs.json")
    ecrire(2L)
    expect_identical(attr(nemetonshiny:::.ug_schema_lire("u.json"), "schema_ug"), 2L)
    # Fichier plat anterieur : version 1, migre a NA.
    writeLines('{"ug_id":["a"],"label":["A"],"groupe":[null]}', "v1.json")
    v1 <- nemetonshiny:::.ug_schema_lire("v1.json")
    expect_identical(attr(v1, "schema_ug"), 1L)
    expect_true("vocation" %in% names(v1) && is.na(v1$vocation))
  })
})

test_that("projet sans vocation : P4 absent, rien d'affiche", {
  p <- .p4_projet_ref(vocations = FALSE)
  expect_null(nemetonshiny:::p4_calculer(p))
  i18n <- nemetonshiny:::get_i18n("fr")
  expect_null(nemetonshiny:::p4_panel(NULL, i18n))
  expect_null(nemetonshiny:::p4_synthese_panel(NULL, i18n))
  sf0 <- p$indicators_sf
  expect_identical(nemetonshiny:::p4_ajouter_colonnes(sf0, NULL), sf0)
})

test_that("foret de reference (spec 072 par. 10) : l'app affiche les valeurs du coeur", {
  p <- .p4_projet_ref(ndp = 3L)
  res <- nemetonshiny:::p4_calculer(p, p$indicators_sf)
  expect_null(res$erreur)
  expect_false(res$signal_seulement)
  u <- res$units[match(paste0("ug", 1:5), res$units$ug_id), ]
  expect_equal(round(100 * u$P4, 3), c(3.817, 2.837, 1.565, 1.100, 0.070))
  expect_equal(round(100 * u$p4_rendement_geometrique, 3), c(3.505, 2.757, 1.131, 1.015, -0.062))
  expect_identical(u$p4_decision, c("capitaliser", "equilibre", "recolter", "equilibre", "equilibre"))
  expect_equal(round(100 * res$synthese$rendement_net_foret, 3), 2.610)
  expect_equal(round(res$synthese$pertes_attendues_eur_an, 1), 5995.2)
  a <- res$ruine$aleas
  expect_equal(a$perte_sinistre_eur[a$alea == "tempete"], 107550)
  expect_identical(a$ugf_concentrante[a$alea == "tempete"], "ug1")
  expect_true(a$exposition_depassee[a$alea == "tempete"])
  expect_false(any(a$exposition_depassee[a$alea != "tempete"]))
  # Aucune valeur recalculee : identique a l'appel direct du coeur.
  direct <- nemeton::indicateur_p4_rendement_net(
    res$units[, c("ug_id", "vocation", "surface_ha", "capital", "gain_valeur",
                  paste0("R", 1:4, "_norm"))], ndp = 3)
  expect_identical(res$units$P4, direct$P4)
  expect_true("p4_pareto_statut" %in% names(res$units))

  # Rendu : les chiffres du coeur sont ceux affiches.
  i18n <- nemetonshiny:::get_i18n("fr")
  html <- as.character(nemetonshiny:::p4_panel(res, i18n))
  expect_match(html, "3,82 %", fixed = TRUE)
  expect_match(html, "Capitaliser", fixed = TRUE)
  html2 <- as.character(nemetonshiny:::p4_synthese_panel(res, i18n))
  expect_match(html2, "2,61 %", fixed = TRUE)
  expect_match(html2, "23,0 %", fixed = TRUE)
  expect_match(html2, "ug1", fixed = TRUE)
})

test_that("signal seulement (NDP < 3) : aucune decision de coupe affichee", {
  p <- .p4_projet_ref(ndp = 0L)
  res <- nemetonshiny:::p4_calculer(p, p$indicators_sf)
  expect_true(res$signal_seulement)
  expect_true(all(is.na(nemetonshiny:::p4_decision_affichable(res$units))))
  i18n <- nemetonshiny:::get_i18n("fr")
  html <- as.character(nemetonshiny:::p4_panel(res, i18n))
  for (d in c("Capitaliser", "Récolter", "Surveiller", "Équilibre")) {
    expect_false(grepl(d, html, fixed = TRUE))
  }
  expect_match(html, "Signal seulement", fixed = TRUE)
  # Export : pas de decision non plus.
  out <- nemetonshiny:::p4_ajouter_colonnes(p$indicators_sf, res)
  expect_true(all(is.na(out$p4_decision)))
  expect_true("P4" %in% names(out))
})

test_that("export GeoPackage : colonnes P4 du coeur jointes par ug_id", {
  p <- .p4_projet_ref(ndp = 3L)
  res <- nemetonshiny:::p4_calculer(p, p$indicators_sf)
  out <- nemetonshiny:::p4_ajouter_colonnes(p$indicators_sf, res)
  expect_true(all(c("vocation", "P4", "P4_norm", "p4_decision", "p4_pareto_statut",
                    "p4_rendement_geometrique") %in% names(out)))
  expect_identical(out$p4_decision[3], "recolter")
  bloc <- nemetonshiny:::.build_p4_report_block(res, nemetonshiny:::get_i18n("en"), "en")
  expect_equal(nrow(bloc$table), 5L)
  expect_equal(nrow(bloc$ruine), 4L)
})

test_that("i18n P4 : cles FR et EN, 30 caracteres au plus", {
  cles <- c("p4_titre", "ug_vocation",
            paste0("p4_vocation_", nemetonshiny:::ug_vocations()),
            paste0("p4_decision_", c("capitaliser", "equilibre", "recolter", "surveiller")),
            paste0("p4_alea_", c("incendie", "tempete", "secheresse_sanitaire", "abroutissement")))
  for (k in cles) {
    expect_true(k %in% names(nemetonshiny:::TRANSLATIONS), info = k)
    expect_true(nzchar(nemetonshiny:::TRANSLATIONS[[k]]$fr) && nzchar(nemetonshiny:::TRANSLATIONS[[k]]$en))
  }
  p4 <- grep("^(p4_|ug_vocation|ug_perte)", names(nemetonshiny:::TRANSLATIONS), value = TRUE)
  expect_true(all(nchar(p4) <= 30))
})

test_that("service_p4 / mod_p4 : sources en ASCII", {
  for (f in c("service_p4.R", "mod_p4.R")) {
    chemin <- file.path(chemin_source("R"), f)
    skip_sans_sources(chemin)
    expect_false(any(grepl("[^\x01-\x7F]", readLines(chemin, warn = FALSE), perl = TRUE)), info = f)
  }
})
