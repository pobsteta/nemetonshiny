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

.p4_projet_ref <- function(ndp = 3L, vocations = TRUE, capital = TRUE, p1p2 = FALSE) {
  noms <- paste("UGF", 1:5)
  ids <- paste0("ug", 1:5)
  norm <- list(R1 = c(70, 85, 75, 95, 85), R2 = c(40, 75, 30, 70, 60),
               R3 = c(45, 70, 20, 60, 50), R4 = c(80, 50, 85, 60, 70))
  ind <- data.frame(ug_id = ids, label = noms,
                    surface_m2 = c(12, 18, 6, 3, 5) * 1e4,
                    capital = c(14000, 9000, 11000, 4000, 12000),
                    gain_valeur = c(750, 330, 380, 80, 150),
                    stringsAsFactors = FALSE)
  if (!capital) ind$capital <- ind$gain_valeur <- NULL
  if (p1p2) {
    ind$indicateur_p1_volume <- c(250, 180, 300, 150, 200)
    ind$indicateur_p2_station <- c(9, 5, 10, 3, 4)
  }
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

test_that("vocation inconnue : refusee par une classe, rien n'est ecrit", {
  projet <- nemetonshiny:::ug_init_default(create_projet_p4())
  id <- projet$ugs$ug_id[1]
  expect_error(nemetonshiny:::ug_set_vocation(projet, id, "chasse"),
               class = "nemetonshiny_vocation_inconnue")
  ok <- nemetonshiny:::ug_set_vocation(projet, id, "mixte")
  expect_identical(ok$ugs$vocation[ok$ugs$ug_id == id], "mixte")
  expect_error(nemetonshiny:::ug_set_perte_saisie(projet, id, 1.5),
               class = "nemetonshiny_perte_saisie_invalide")
  # Une valeur inconnue lue dans un fichier est ecartee avec un avertissement.
  projet$ugs$vocation <- "chasse"
  expect_warning(u <- nemetonshiny:::.ug_onf_normaliser(projet$ugs),
                 class = "nemetonshiny_vocation_ignoree")
  expect_true(all(is.na(u$vocation)))
})

test_that("appliquer une vocation n'ecrase pas la perte saisie (formulaire pre-rempli)", {
  projet <- nemetonshiny:::ug_init_default(create_projet_p4())
  id <- projet$ugs$ug_id[1]
  projet <- nemetonshiny:::ug_set_perte_saisie(projet, id, 0.012)
  init <- list(vocation = "", perte = 1.2)   # pre-rempli depuis la selection
  ch <- nemetonshiny:::.ug_p4_champs_modifies(init, "mixte", 1.2)
  expect_identical(ch, list(vocation = TRUE, perte = FALSE))
  if (ch$vocation) projet <- nemetonshiny:::ug_set_vocation(projet, id, "mixte")
  if (ch$perte) projet <- nemetonshiny:::ug_set_perte_saisie(projet, id, NA)
  expect_equal(projet$ugs$perte_saisie[projet$ugs$ug_id == id], 0.012)
  expect_identical(projet$ugs$vocation[projet$ugs$ug_id == id], "mixte")
  expect_identical(nemetonshiny:::.ug_p4_champs_modifies(init, "", NA),
                   list(vocation = FALSE, perte = TRUE))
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

test_that("schema lu strictement : versions et documents refuses ou acceptes", {
  withr::with_tempdir({
    ecrire <- function(txt) writeLines(txt, "u.json")
    lire <- function() nemetonshiny:::.ug_schema_lire("u.json")
    corps <- '"ugs": {"ug_id": ["a"], "label": ["A"], "groupe": ["G"]}'
    ecrire(sprintf('{"schema_ug": 99, %s}', corps))
    expect_error(lire(), class = "nemetonshiny_schema_ug_futur")
    for (v in c('2.5', '"x"', 'null', '""', '0', '-1')) {
      ecrire(sprintf('{"schema_ug": %s, %s}', v, corps))
      expect_error(lire(), class = "nemetonshiny_schema_ug_invalide", info = v)
    }
    for (txt in c("{}", "[]")) {
      ecrire(txt)
      expect_error(lire(), class = "nemetonshiny_schema_ug_invalide", info = txt)
    }
    ecrire(sprintf('{"schema_ug": 2, %s}', corps))
    expect_identical(attr(lire(), "schema_ug"), 2L)
    # `1` ecrit explicitement : accepte comme version 1.
    ecrire(sprintf('{"schema_ug": 1, %s}', corps))
    expect_identical(attr(lire(), "schema_ug"), 1L)
    ecrire('{"schema_ug": 1, "ug_id": ["a"], "label": ["A"], "groupe": ["G"]}')
    expect_identical(lire()$ug_id, "a")
    # Fichier plat anterieur : version 1, migre a NA.
    ecrire('{"ug_id":["a"],"label":["A"],"groupe":["G"]}')
    v1 <- lire()
    expect_identical(attr(v1, "schema_ug"), 1L)
    expect_true("vocation" %in% names(v1) && is.na(v1$vocation))
  })
})

test_that("ugs.json de version future : mis de cote, cause memorisee pour l'utilisateur", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    testthat::local_mocked_bindings(
      get_app_options = function() list(project_dir = getwd()),
      .package = "nemetonshiny")
    pid <- suppressMessages(nemetonshiny:::create_project(name = "Futur", parcels = NULL)$id)
    projet <- nemetonshiny:::ug_init_default(create_projet_p4())
    suppressMessages(nemetonshiny:::save_ug_data(pid, projet))
    f <- file.path(nemetonshiny:::get_project_path(pid), "data", "ugs.json")
    writeLines('{"schema_ug": 99, "ugs": {"ug_id": ["a"]}}', f)
    expect_warning(expect_null(nemetonshiny:::load_ug_data(pid)))
    suppressWarnings(suppressMessages(nemetonshiny:::ensure_project_ug(pid)))
    expect_identical(nemetonshiny:::.ug_motif_prendre(pid), "schema_futur")
    expect_null(nemetonshiny:::.ug_motif_prendre(pid))
    sauve <- list.files(file.path(nemetonshiny:::get_project_path(pid), "data"),
                        pattern = "^ug_sauvegarde_", full.names = TRUE)
    expect_length(sauve, 1L)
    expect_true(file.exists(file.path(sauve, "ugs.json")))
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
  expect_match(html, i18n$t("p4_decision_capitaliser"), fixed = TRUE)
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
  for (d in vapply(c("capitaliser", "recolter", "surveiller", "equilibre"), function(d) i18n$t(paste0("p4_decision_", d)), character(1))) {
    expect_false(grepl(d, html, fixed = TRUE))
  }
  expect_match(html, i18n$t("p4_signal_seulement"), fixed = TRUE)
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

test_that("declaration partielle : l'UGF sans vocation n'a ni decision, ni signal, ni poids", {
  p <- .p4_projet_ref(ndp = 3L)
  p$ugs$vocation[3] <- NA   # la Pessiere ne declare rien
  res <- nemetonshiny:::p4_calculer(p, p$indicators_sf)
  expect_null(res$erreur)
  u <- res$units[match(paste0("ug", 1:5), res$units$ug_id), ]
  expect_identical(u$p4_declaree, c(TRUE, TRUE, FALSE, TRUE, TRUE))
  expect_true(is.na(u$P4[3]) && is.na(u$p4_decision[3]) && is.na(u$p4_signal_seulement[3]))
  expect_true(is.na(nemetonshiny:::p4_decision_affichable(u)[3]))
  # Les UGF declarees gardent leur P4 ; la synthese exclut l'UGF non declaree.
  expect_equal(round(100 * u$P4[c(1, 2)], 3), c(3.817, 2.837))
  expect_lt(res$synthese$capital_total_eur, 468000)
  i18n <- nemetonshiny:::get_i18n("fr")
  html <- as.character(nemetonshiny:::p4_panel(res, i18n))
  expect_match(html, i18n$t("p4_non_declaree"), fixed = TRUE)
  bloc <- nemetonshiny:::.build_p4_report_block(res, i18n, "fr")
  expect_true(i18n$t("p4_non_declaree") %in% bloc$table[[i18n$t("p4_decision")]])
  # Famille P : seule l'UGF declaree compte.
  fs <- nemetonshiny:::project_family_scores(p)
  expect_true(is.na(fs$famille_production[fs$ug_id == "ug3"]))
  expect_false(is.na(fs$famille_production[fs$ug_id == "ug1"]))
})

test_that("famille Production : P4 compte avec une vocation, rien ne bouge sans", {
  p <- .p4_projet_ref(ndp = 3L, vocations = FALSE, p1p2 = TRUE)
  p$indicators_sf$indicateur_p3_qualite_bois <- c(50, 60, 40, 70, 55)
  sans <- nemetonshiny:::project_family_scores(p)
  expect_false("indicateur_p4_rendement_net" %in% names(sans))
  moy <- function(x) mean(x)
  p1 <- nemeton::normalize_indicator("indicateur_p1_volume", p$indicators_sf$indicateur_p1_volume)
  expect_false(isTRUE(all.equal(sans$famille_production, rep(NA_real_, 5))))

  p$ugs$vocation <- c("production", "production", "production", "protection", "naturalite")
  avec <- nemetonshiny:::project_family_scores(p)
  res <- nemetonshiny:::p4_calculer(p, NULL)
  expect_true("indicateur_p4_rendement_net" %in% names(avec))
  # Ce que le coeur calcule avec la colonne P4 en plus.
  b <- sf::st_drop_geometry(p$indicators_sf)
  b <- nemetonshiny:::.add_normalized_indicators(b, quiet = TRUE)
  b$indicateur_p4_rendement_net <- res$units$P4[match(b$ug_id, res$units$ug_id)]
  b <- nemetonshiny:::.add_normalized_indicators(b, quiet = TRUE)
  attendu <- nemeton::create_family_index(
    sf::st_sf(b, geometry = sf::st_geometry(p$indicators_sf)), method = "mean", na.rm = TRUE)
  expect_equal(avec$famille_production, attendu$famille_production)
  expect_false(isTRUE(all.equal(avec$famille_production, sans$famille_production)))
  # Autres familles et score global inchanges ; production seule differe.
  autres <- setdiff(grep("^famille_", names(sans), value = TRUE), "famille_production")
  for (a in autres) expect_equal(avec[[a]], sans[[a]], info = a)
})

test_that("sans capital ni prix : message clair (p4_status), aucun avertissement parasite", {
  p <- .p4_projet_ref(capital = FALSE)
  expect_no_warning(res <- nemetonshiny:::p4_calculer(p, p$indicators_sf))
  expect_identical(res$erreur, "p4_err_sans_source")
  expect_true(nzchar(nemetonshiny:::get_i18n("fr")$t(res$erreur)))
  expect_null(res$synthese)
  html <- as.character(nemetonshiny:::p4_synthese_panel(res, nemetonshiny:::get_i18n("fr")))
  expect_match(html, nemetonshiny:::get_i18n("fr")$t("p4_err_sans_source"), fixed = TRUE)

  # P1 et P2 presents mais aucun prix : l'avertissement du coeur devient une cle i18n.
  p <- .p4_projet_ref(capital = FALSE, p1p2 = TRUE)
  expect_no_warning(res <- nemetonshiny:::p4_calculer(p, p$indicators_sf))
  expect_identical(res$erreur, "p4_err_sans_source")
  expect_true("p4_av_prix_absent" %in% res$avertissements)
})

test_that("erreurs du coeur : jamais fatales, l'export se fait sans colonnes P4", {
  p <- .p4_projet_ref(ndp = 3L)
  for (cl in c("nemeton_p4_norm_incoherent", "nemeton_p4_vocation_inconnue")) {
    testthat::local_mocked_bindings(
      indicateur_p4_rendement_net = function(...) rlang::abort("boom", class = cl),
      .package = "nemeton")
    res <- nemetonshiny:::p4_calculer(p, p$indicators_sf)
    expect_identical(res$erreur, unname(nemetonshiny:::.P4_ERREURS[cl]))
    appels <- 0L
    out <- nemetonshiny:::p4_colonnes_export(p$indicators_sf, p,
                                             on_echec = function() appels <<- appels + 1L)
    expect_identical(names(out), names(p$indicators_sf))
    expect_identical(appels, 1L)
    # Le calcul de la famille P ne casse pas non plus.
    expect_s3_class(nemetonshiny:::project_family_scores(p), "sf")
  }
  # Erreur inattendue : generique, toujours sans lever.
  testthat::local_mocked_bindings(
    indicateur_p4_rendement_net = function(...) stop("inattendu"), .package = "nemeton")
  expect_identical(nemetonshiny:::p4_calculer(p, p$indicators_sf)$erreur, "p4_err_generique")
  # p4_unites en erreur : meme chose.
  testthat::local_mocked_bindings(
    p4_unites = function(...) stop("inattendu"), .package = "nemetonshiny")
  expect_identical(nemetonshiny:::p4_calculer(p, p$indicators_sf)$erreur, "p4_err_generique")
})

test_that("i18n P4 : cles FR et EN, 30 caracteres au plus", {
  cles <- c("p4_titre", "ug_vocation", "p4_non_declaree", "p4_err_sans_source",
            "p4_export_sans", "ug_schema_futur",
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
