# Tests du service de typage de desserte (volume_mobilisable -> typer_desserte).

# Objet reseau persisté factice : une liste de classe foretaccess_reseau avec un
# SpatRaster wrappé (comme le persiste run_desserte).
.typage_write_reseau_obj <- function(cache_dir, engine = "glouton") {
  skip_if_not_installed("terra")
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  r <- terra::rast(nrows = 4, ncols = 4, vals = 1,
                   xmin = 900000, xmax = 900040, ymin = 6500000, ymax = 6500040,
                   crs = "EPSG:2154")
  # `lignes` = les routes NOUVELLES a creer. Un vrai `foretaccess_reseau` en
  # porte toujours un champ, et c'est sur lui que `vectoriser_reseau()`
  # travaille. La fixture l'omettait : elle decrivait donc, sans le vouloir, un
  # reseau n'ayant AUCUNE route a typer - le cas que `run_desserte_typage()`
  # distingue desormais (statut « empty », cf. Couchey). Ces tests-ci portent
  # sur la suite du typage (unite m3_total, recap), pas sur ce cas limite : la
  # fixture doit donc fournir une route.
  lignes <- sf::st_sf(
    id = 1L,
    geometry = sf::st_sfc(
      sf::st_linestring(rbind(c(900000, 6500000), c(900040, 6500040))),
      crs = 2154))
  obj <- structure(list(reseau = terra::wrap(r), lignes = lignes),
                   class = "foretaccess_reseau")
  saveRDS(obj, file.path(cache_dir, paste0("reseau_obj_", engine, ".rds")))
}

.typage_parcelles <- function(with_p1 = TRUE) {
  p <- sf::st_sf(
    P1 = if (with_p1) 200 else NA_real_,
    geometry = sf::st_sfc(sf::st_polygon(list(rbind(
      c(900000, 6500000), c(900040, 6500000), c(900040, 6500040),
      c(900000, 6500040), c(900000, 6500000)))), crs = 2154))
  p
}

test_that("run_desserte_typage : gardes structurées", {
  skip_if_not_installed("foretaccess")
  skip_if_not_installed("nemeton")
  skip_if_not_installed("sf")
  cache <- withr::local_tempdir()

  # Pas d'objet reseau persisté -> no_reseau (avant toute autre garde).
  expect_equal(
    nemetonshiny:::run_desserte_typage(cache, .typage_parcelles(), 0.5, 30)$reason,
    "desserte_typage_no_reseau")

  .typage_write_reseau_obj(cache)
  # Parcelles absentes.
  expect_equal(
    nemetonshiny:::run_desserte_typage(cache, NULL, 0.5, 30)$reason,
    "desserte_typage_no_parcelles")
  # Volume P1 absent.
  expect_equal(
    nemetonshiny:::run_desserte_typage(cache, .typage_parcelles(with_p1 = FALSE), 0.5, 30)$reason,
    "desserte_typage_no_volume")
  # Paramètres invalides.
  expect_equal(
    nemetonshiny:::run_desserte_typage(cache, .typage_parcelles(), 0, 30)$reason,
    "desserte_typage_bad_params")
})

test_that("run_desserte_typage : chaîne complète (piège d'unité vérifié)", {
  skip_if_not_installed("foretaccess")
  skip_if_not_installed("nemeton")
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  cache <- withr::local_tempdir()
  .typage_write_reseau_obj(cache)
  parc <- .typage_parcelles()

  troncons <- sf::st_sf(
    type = c("primaire", "tertiaire"),
    geometry = sf::st_sfc(
      sf::st_linestring(rbind(c(900000, 6500000), c(900040, 6500040))),
      sf::st_linestring(rbind(c(900000, 6500040), c(900040, 6500000))),
      crs = 2154))
  recap <- data.frame(type = c("primaire", "tertiaire"),
                      longueur = c(1000, 2000), stringsAsFactors = FALSE)

  # Capture l'`unite` passée à volume_mobilisable : DOIT être "m3_total" (§3).
  seen_unite <- NULL

  testthat::with_mocked_bindings(
    volume_mobilisable = function(units, volume_col = "P1", unite = "m3_total", ...) {
      seen_unite <<- unite
      units$volume_mobilisable <- 3000
      units
    },
    .package = "nemeton",
    testthat::with_mocked_bindings(
      vectoriser_reseau = function(reseau) list(troncons = troncons, noeuds = NULL),
      calculer_flux = function(graphe, parcelles, volume_champ = "volume", ...) graphe,
      typer_desserte = function(graphe, seuils_flux, ...) {
        structure(list(troncons = troncons, recap = recap, seuils_flux = seuils_flux),
                  class = "foretaccess_desserte_typee")
      },
      .package = "foretaccess",
      {
        res <- nemetonshiny:::run_desserte_typage(cache, parc, 0.5, 30)
        expect_equal(res$status, "success")
        # Le piège d'unité : le typage DOIT demander m3_total, jamais m3_ha.
        expect_equal(seen_unite, "m3_total")
        expect_s3_class(res$recap, "data.frame")
        expect_setequal(res$recap$type, c("primaire", "tertiaire"))
        expect_true(!is.null(res$gpkg_path) && file.exists(res$gpkg_path))
        expect_true("reseau_type" %in% sf::st_layers(res$gpkg_path)$name)
      }))
})

# --- Resolution du nom de la colonne volume (P1) -----------------------------
# Le coeur ecrit `P1` (indicateur_p1_volume(column_name = "P1")), le projet
# persiste `indicateur_p1_volume` : chercher « P1 » en dur produisait un faux
# « volume P1 absent » sur un projet entierement calcule.

test_that(".resolve_volume_col accepts the core's P1 name", {
  df <- data.frame(P1 = c(10, 20), autre = c(1, 2))
  expect_identical(nemetonshiny:::.resolve_volume_col(df), "P1")
})

test_that(".resolve_volume_col accepts the PERSISTED indicateur_p1_volume name", {
  df <- data.frame(indicateur_p1_volume = c(682.5, 2315.5), ug_id = 1:2)
  expect_identical(nemetonshiny:::.resolve_volume_col(df), "indicateur_p1_volume")
})

test_that(".resolve_volume_col prefers P1 when both are present", {
  df <- data.frame(indicateur_p1_volume = c(1, 2), P1 = c(3, 4))
  expect_identical(nemetonshiny:::.resolve_volume_col(df), "P1")
})

test_that(".resolve_volume_col skips an all-NA column and falls through", {
  df <- data.frame(P1 = c(NA_real_, NA_real_),
                   indicateur_p1_volume = c(100, 200))
  expect_identical(nemetonshiny:::.resolve_volume_col(df), "indicateur_p1_volume")
})

test_that(".resolve_volume_col is case-insensitive as a last resort", {
  df <- data.frame(Indicateur_P1_Volume = c(5, 6))
  expect_identical(nemetonshiny:::.resolve_volume_col(df), "Indicateur_P1_Volume")
})

test_that(".resolve_volume_col returns NULL when there is genuinely no volume", {
  expect_null(nemetonshiny:::.resolve_volume_col(data.frame(a = 1, b = 2)))
  expect_null(nemetonshiny:::.resolve_volume_col(data.frame()))
  expect_null(nemetonshiny:::.resolve_volume_col(NULL))
  # Colonne presente mais non numerique exploitable.
  expect_null(nemetonshiny:::.resolve_volume_col(
    data.frame(P1 = c("beaucoup", "peu"))))
})

test_that("run_desserte_typage no longer reports no_volume for a persisted P1", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    parcelles <- sf::st_sf(
      indicateur_p1_volume = c(682.5, 1556, 2315.5),
      geometry = sf::st_sfc(
        sf::st_polygon(list(cbind(c(0, 10, 10, 0, 0), c(0, 0, 10, 10, 0)))),
        sf::st_polygon(list(cbind(c(20, 30, 30, 20, 20), c(0, 0, 10, 10, 0)))),
        sf::st_polygon(list(cbind(c(40, 50, 50, 40, 40), c(0, 0, 10, 10, 0)))),
        crs = 2154))
    dir.create("cache")
    # Pas de reseau persiste -> on doit sortir sur no_reseau, PAS sur no_volume :
    # la colonne volume est desormais reconnue.
    res <- nemetonshiny:::run_desserte_typage("cache", parcelles,
                                             taux_prelevement = 0.5,
                                             horizon_ans = 30)
    expect_identical(res$reason, "desserte_typage_no_reseau")
    expect_false(identical(res$reason, "desserte_typage_no_volume"))
  })
})

# --- Voie IFN et comblement de P1 (brief 040 sect.4, 7, 8) -------------------

.typage_mocks_foretaccess <- function(code) {
  troncons <- sf::st_sf(
    type = "primaire",
    geometry = sf::st_sfc(
      sf::st_linestring(rbind(c(900000, 6500000), c(900040, 6500040))), crs = 2154))
  testthat::with_mocked_bindings(
    vectoriser_reseau = function(reseau) list(troncons = troncons),
    calculer_flux = function(graphe, parcelles, volume_champ = "volume", ...) graphe,
    typer_desserte = function(graphe, seuils_flux, ...) list(
      troncons = troncons,
      recap = data.frame(type = "primaire", longueur = 1000)),
    .package = "foretaccess", code)
}

test_that("voie IFN : taux NULL, mode domaine, SER transmise, echelon remonte", {
  skip_if_not_installed("foretaccess")
  skip_if_not_installed("terra")
  cache <- withr::local_tempdir()
  .typage_write_reseau_obj(cache)
  parc <- .typage_parcelles()
  parc$species <- "QUPE"
  vu <- new.env()
  testthat::local_mocked_bindings(
    .typage_preparer_ifn = function(parcelles, project_path)
      list(parcelles = parcelles, has_species = TRUE, ser = "C20", n_non_resolues = 2L))
  testthat::local_mocked_bindings(
    volume_mobilisable = function(units, taux_prelevement = NULL, taux_mode = NULL,
                                  ser = NULL, ...) {
      vu$taux <- taux_prelevement; vu$mode <- taux_mode; vu$ser <- ser
      units$volume_mobilisable <- 10
      structure(units, niveau_prelevement = "ser")
    },
    .package = "nemeton")
  .typage_mocks_foretaccess({
    res <- nemetonshiny:::run_desserte_typage(cache, parc, 0.5, 30, voie = "ifn")
    expect_identical(res$status, "success")
    expect_null(vu$taux)                         # le taux saisi est ignore
    expect_identical(vu$mode, "domaine")
    expect_identical(vu$ser, "C20")
    expect_identical(res$niveau_prelevement, c(ser = 1L))
    expect_identical(res$taux_mode, "domaine")
    # Mode domaine : l'essence n'entre pas dans le taux, plus d'avertissement.
    expect_identical(res$n_essences_non_resolues, 0L)
  })
})

# Vraies sorties du coeur (nemeton::volume_mobilisable, taux_mode = "domaine") :
# seul foretaccess est simule, pour recuperer les parcelles dont le volume
# mobilisable est calcule.
.typage_volume_reel <- function(species, ser = "C20", voie = "ifn", taux = 0.5) {
  cache <- withr::local_tempdir(.local_envir = parent.frame())
  .typage_write_reseau_obj(cache)
  n <- length(species %||% 1L)
  poly <- function(i) sf::st_polygon(list(cbind(
    c(0, 100, 100, 0, 0) + 200 * i, c(0, 0, 100, 100, 0) + 6500000)))
  parc <- sf::st_sf(P1 = rep(200, n),
                    geometry = sf::st_sfc(lapply(seq_len(n), poly), crs = 2154))
  if (!is.null(species)) parc$species <- species
  testthat::local_mocked_bindings(
    .typage_preparer_ifn = function(parcelles, project_path)
      list(parcelles = parcelles, has_species = !is.null(species), ser = ser,
           n_non_resolues = 0L),
    .env = parent.frame())
  vu <- new.env()
  troncons <- sf::st_sf(type = "primaire", geometry = sf::st_sfc(
    sf::st_linestring(rbind(c(900000, 6500000), c(900040, 6500040))), crs = 2154))
  res <- testthat::with_mocked_bindings(
    nemetonshiny:::run_desserte_typage(cache, parc, taux, 10, voie = voie),
    vectoriser_reseau = function(reseau) list(troncons = troncons),
    calculer_flux = function(graphe, parcelles, ...) { vu$parc <- parcelles; graphe },
    typer_desserte = function(graphe, seuils_flux, ...) list(
      troncons = troncons, recap = data.frame(type = "primaire", longueur = 1000)),
    .package = "foretaccess")
  list(res = res, parc = vu$parc)
}

test_that("voie IFN, vrai coeur : hetre = taux du domaine, Feuillus recoit un volume", {
  skip_if_not_installed("foretaccess")
  skip_if_not_installed("terra")
  skip_if_not("taux_mode" %in% names(formals(nemeton::volume_mobilisable)),
              "nemeton sans taux_mode")
  out <- .typage_volume_reel(c("FASY", "Feuillus"))
  expect_identical(out$res$status, "success")
  v <- out$parc$volume_mobilisable
  # 1 ha, 10 ans, ~3 m3/ha/an : de l'ordre de 33 m3 (et non 2,5 m3 par essence),
  # plafonne par P1 (200 m3).
  expect_true(all(is.finite(v)))
  expect_gt(v[1], 15); expect_lt(v[1], 60); expect_lte(v[1], 200)
  # Le taux est celui du domaine : l'essence ne change rien.
  expect_equal(v[1], v[2])
  expect_identical(out$res$taux_mode, "domaine")
  expect_true(all(names(out$res$niveau_prelevement) %in% c("ser", "greco", "national")))
})

test_that("voie IFN, vrai coeur : sans colonne d'essence, le typage passe", {
  skip_if_not_installed("foretaccess")
  skip_if_not_installed("terra")
  skip_if_not("taux_mode" %in% names(formals(nemeton::volume_mobilisable)),
              "nemeton sans taux_mode")
  out <- .typage_volume_reel(NULL)
  expect_identical(out$res$status, "success")
  expect_true(is.finite(out$parc$volume_mobilisable))
})

test_that("voie saisi, vrai coeur : taux saisi inchange (valeur exacte du coeur)", {
  skip_if_not_installed("foretaccess")
  skip_if_not_installed("terra")
  out <- .typage_volume_reel("FASY", voie = "saisi", taux = 0.5)
  expect_identical(out$res$status, "success")
  expect_identical(out$res$taux_mode, "essence")
  expect_null(out$res$niveau_prelevement)
  # 1 ha, taux saisi 0,5, 10 ans : 5 m3 (valeur rendue par le coeur ; P1 = 200
  # m3 ne plafonne pas ici). Independant de la SER et du taux du domaine.
  expect_equal(out$parc$volume_mobilisable, 5)
})

test_that("le texte du taux du domaine s'affiche en voie IFN, pas en voie saisi", {
  for (l in c("fr", "en")) {
    i18n <- get_i18n(l)
    ui <- function(res) as.character(nemetonshiny:::.typage_provenance_ui(res, i18n))
    expect_match(ui(list(taux_mode = "domaine", niveau_prelevement = c(ser = 1L))),
                 i18n$t("dess_typage_taux_domaine"), fixed = TRUE)
    expect_identical(ui(list(taux_mode = "essence")), character(0))
  }
  expect_match(get_i18n("fr")$t("dess_typage_taux_domaine"), "toutes essences")
})

test_that("P1 vide en NDP 0 : comble par la reference IFN, provenance comptee", {
  skip_if_not_installed("foretaccess")
  skip_if_not_installed("terra")
  cache <- withr::local_tempdir()
  .typage_write_reseau_obj(cache)
  parc <- .typage_parcelles(with_p1 = FALSE)
  parc$species <- "QUPE"
  testthat::local_mocked_bindings(
    .typage_preparer_ifn = function(parcelles, project_path)
      list(parcelles = parcelles, has_species = TRUE, ser = NULL, n_non_resolues = 0L))
  testthat::local_mocked_bindings(
    completer_volume_ifn = function(units, volume_col, ...) {
      units[[volume_col]] <- 150; units$volume_source <- "ifn_national"; units
    },
    volume_mobilisable = function(units, ...) { units$volume_mobilisable <- 5; units },
    .package = "nemeton")
  .typage_mocks_foretaccess({
    res <- nemetonshiny:::run_desserte_typage(cache, parc, 0.5, 30)
    expect_identical(res$status, "success")
    expect_identical(res$volume_source, c(ifn_national = 1L))
    expect_null(res$niveau_prelevement)          # voie saisie : pas d'echelon
  })
})

test_that("la provenance du typage s'affiche : badge, volume IFN, essences", {
  i18n <- get_i18n("fr")
  ui <- function(res) as.character(nemetonshiny:::.typage_provenance_ui(res, i18n))
  expect_identical(ui(list(voie = "saisi")), character(0))
  expect_match(ui(list(niveau_prelevement = c(ser = 3L), ser = "C20")), "SER C20", fixed = TRUE)
  expect_match(ui(list(niveau_prelevement = c(ser = 2L, `NA` = 1L))), "2 parcelles sur 3")
  expect_match(ui(list(niveau_prelevement = c(national = 3L))),
               i18n$t("dess_typage_taux_national"), fixed = TRUE)
  expect_match(ui(list(volume_source = c(mesure = 1L, ifn_ser = 2L))), "2 parcelles sur 3")
  expect_match(ui(list(n_essences_non_resolues = 4L)), "4 parcelles")
})


# ---- Mission 040 : « rien a typer » AVANT le volume ---------------------------

.typage_ecrire_reseau_vide <- function(cache_dir) {
  skip_if_not_installed("terra")
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  r <- terra::rast(nrows = 2, ncols = 2, vals = 1)
  obj <- structure(list(reseau = terra::wrap(r), lignes = NULL),
                   class = "foretaccess_reseau")
  saveRDS(obj, file.path(cache_dir, "reseau_obj_glouton.rds"))
}

test_that("lignes vide et sans P1 : empty / rien_a_typer, sans preparation IFN", {
  skip_if_not_installed("foretaccess")
  skip_if_not_installed("nemeton")
  skip_if_not_installed("sf")
  cache <- withr::local_tempdir()
  .typage_ecrire_reseau_vide(cache)
  prep_appelee <- FALSE
  testthat::local_mocked_bindings(
    .typage_preparer_ifn = function(...) { prep_appelee <<- TRUE; stop("ne doit pas etre appelee") },
    .package = "nemetonshiny")
  res <- nemetonshiny:::run_desserte_typage(
    cache, .typage_parcelles(with_p1 = FALSE), 0.5, 30)
  expect_equal(res$status, "empty")
  expect_equal(res$reason, "desserte_typage_rien_a_typer")
  expect_false(prep_appelee)
})

test_that("lignes non vide et sans P1 : no_volume inchange, apres la preparation IFN", {
  skip_if_not_installed("foretaccess")
  skip_if_not_installed("nemeton")
  skip_if_not_installed("sf")
  cache <- withr::local_tempdir()
  .typage_write_reseau_obj(cache)
  prep_appelee <- FALSE
  testthat::local_mocked_bindings(
    .typage_preparer_ifn = function(parcelles, project_path) {
      prep_appelee <<- TRUE
      list(parcelles = parcelles, has_species = FALSE, ser = NA, n_non_resolues = 0L)
    },
    .package = "nemetonshiny")
  res <- nemetonshiny:::run_desserte_typage(
    cache, .typage_parcelles(with_p1 = FALSE), 0.5, 30)
  expect_equal(res$status, "error")
  expect_equal(res$reason, "desserte_typage_no_volume")
  expect_true(prep_appelee)
})

# --- Typage relatif par parts de longueur (mission 271, voie B) ---------------
# Vrai `typer_desserte()` et vrai `volume_mobilisable()` : seule la CONSTRUCTION
# du graphe (raster -> troncons) est remplacee, par un graphe de troncons aux
# longueurs et flux connus (le flux est mis a l'echelle par `echelle`, pour
# simuler un taux de prelevement different).
.typage_graphe_test <- function(n = 20, flux = NULL, longueur = NULL) {
  geom <- sf::st_sfc(lapply(seq_len(n), function(i)
    sf::st_linestring(rbind(c(0, 10 * i), c(100, 10 * i)))), crs = 2154)
  sf::st_sf(longueur = longueur %||% rep(100, n), flux_test = flux %||% seq_len(n),
            geometry = geom)
}

.typage_parts_obtenues <- function(troncons, parts, echelle = 1) {
  cache <- withr::local_tempdir(.local_envir = parent.frame())
  .typage_write_reseau_obj(cache)
  graphe <- structure(list(troncons = troncons, noeuds = NULL, sources = NULL),
                      class = "foretaccess_reseau_graphe")
  res <- testthat::with_mocked_bindings(
    nemetonshiny:::run_desserte_typage(cache, .typage_parcelles(), 0.5, 10,
                                       parts_typage = parts),
    vectoriser_reseau = function(reseau) graphe,
    calculer_flux = function(graphe, parcelles, ...) {
      graphe$troncons$flux <- graphe$troncons$flux_test * echelle
      graphe
    },
    .package = "foretaccess")
  res
}

test_that("typage relatif, vrai typer_desserte : les parts obtenues collent aux parts demandees", {
  skip_if_not_installed("foretaccess")
  skip_if_not_installed("terra")
  res <- .typage_parts_obtenues(.typage_graphe_test(20),
                                c(primaire = 10, secondaire = 30))
  expect_identical(res$status, "success")
  po <- res$parts_obtenues
  # 20 troncons de 100 m, sans ex aequo : tolerance d'un troncon (5 %).
  expect_lte(abs(po[["primaire"]] - 10), 5)
  expect_lte(abs(po[["secondaire"]] - 30), 5)
  expect_equal(sum(po), 100)
  # Les troncons les plus charges sont les primaires.
  expect_equal(res$seuils[["primaire"]], 19)
  expect_equal(res$seuils[["secondaire"]], 13)
  expect_equal(res$parts_demandees, c(primaire = 10, secondaire = 30))
  expect_true(!is.null(res$gpkg_path) && file.exists(res$gpkg_path))
})

test_that("typage relatif : un taux de prelevement x6,6 ne change pas le classement", {
  skip_if_not_installed("foretaccess")
  skip_if_not_installed("terra")
  tr <- .typage_graphe_test(20)
  a <- .typage_parts_obtenues(tr, c(primaire = 10, secondaire = 30), echelle = 1)
  b <- .typage_parts_obtenues(tr, c(primaire = 10, secondaire = 30), echelle = 6.6)
  expect_equal(a$parts_obtenues, b$parts_obtenues)
  # Seuils en m3 differents, classement identique.
  expect_equal(b$seuils[["primaire"]], a$seuils[["primaire"]] * 6.6)
  la <- sf::st_read(a$gpkg_path, layer = "reseau_type", quiet = TRUE)
  lb <- sf::st_read(b$gpkg_path, layer = "reseau_type", quiet = TRUE)
  expect_identical(la$type, lb$type)
})

test_that("typage relatif : longueurs inegales ponderees par la longueur", {
  skip_if_not_installed("foretaccess")
  skip_if_not_installed("terra")
  # Un seul tronçon tres long au flux le plus fort : il fait a lui seul la part.
  tr <- .typage_graphe_test(4, flux = c(10, 20, 30, 40),
                            longueur = c(300, 300, 300, 100))
  res <- .typage_parts_obtenues(tr, c(primaire = 10, secondaire = 30))
  expect_identical(res$status, "success")
  # Le tronçon de flux 40 (10 % de la longueur) est primaire a lui seul.
  expect_equal(res$parts_obtenues[["primaire"]], 10)
  expect_equal(res$seuils[["primaire"]], 40)
  # Ponderation par la LONGUEUR (et non par le nombre de troncons) : le troncon
  # de flux 4 porte 70 % de la longueur, il couvre donc aussi la cible
  # primaire + secondaire (40 %) ; compte par troncons, la coupe tomberait a 3.
  tr <- .typage_graphe_test(4, flux = c(1, 2, 3, 4), longueur = c(100, 100, 100, 700))
  res <- .typage_parts_obtenues(tr, c(primaire = 10, secondaire = 30))
  expect_equal(res$seuils[["secondaire"]], 4)
  expect_equal(res$parts_obtenues[["primaire"]], 70)
  expect_equal(unname(res$parts_obtenues[["secondaire"]]), 0)
})

test_that("typage relatif : ex aequo, troncon unique, part 0", {
  skip_if_not_installed("foretaccess")
  skip_if_not_installed("terra")
  f <- nemetonshiny:::.seuils_depuis_parts
  # Ex aequo : un meme flux recoit la meme classe, la part obtenue s'ecarte.
  tr <- .typage_graphe_test(10, flux = c(rep(5, 6), 1, 2, 3, 4))
  res <- .typage_parts_obtenues(tr, c(primaire = 10, secondaire = 30))
  expect_identical(res$status, "success")
  expect_equal(res$parts_obtenues[["primaire"]], 60)
  expect_equal(res$seuils[["primaire"]], 5)
  # Tous les flux egaux : tout est primaire, jamais une coupe arbitraire.
  tr <- .typage_graphe_test(5, flux = rep(7, 5))
  res <- .typage_parts_obtenues(tr, c(primaire = 10, secondaire = 30))
  expect_equal(res$parts_obtenues[["primaire"]], 100)
  # Troncon unique.
  tr <- .typage_graphe_test(1, flux = 12)
  res <- .typage_parts_obtenues(tr, c(primaire = 10, secondaire = 30))
  expect_identical(res$status, "success")
  expect_equal(res$parts_obtenues[["primaire"]], 100)
  # Part primaire 0 : aucun primaire (seuil infini), le typage passe.
  tr <- .typage_graphe_test(20)
  res <- .typage_parts_obtenues(tr, c(primaire = 0, secondaire = 30))
  expect_identical(res$status, "success")
  expect_equal(unname(res$parts_obtenues[["primaire"]]), 0)
  expect_equal(res$parts_obtenues[["secondaire"]], 30)
  expect_identical(res$seuils[["primaire"]], Inf)
  # Les deux parts a 0 : tout est tertiaire.
  res <- .typage_parts_obtenues(tr, c(primaire = 0, secondaire = 0))
  expect_equal(res$parts_obtenues[["tertiaire"]], 100)
  # Secondaire 0 : seulement des primaires et des tertiaires.
  res <- .typage_parts_obtenues(tr, c(primaire = 10, secondaire = 0))
  expect_equal(res$parts_obtenues[["secondaire"]], 0)
  expect_equal(res$parts_obtenues[["primaire"]], 10)
  # Parts 100 / 0 et 0 / 100.
  expect_equal(f(1:10, rep(1, 10), 100, 0)[["primaire"]], 1)
  expect_equal(f(1:10, rep(1, 10), 0, 100)[["secondaire"]], 1)
  # Flux absents ou longueurs nulles : repli interne, jamais d'erreur.
  # Flux absents ou longueurs nulles : tout reste tertiaire, jamais de seuils
  # en dur.
  tout <- c(tertiaire = 0, secondaire = Inf, primaire = Inf)
  expect_identical(f(NA_real_, 0, 10, 30), tout)
  expect_identical(f(c(NA, NA), c(100, 100), 10, 30), tout)
  expect_identical(f(numeric(0), numeric(0), 10, 30), tout)
  expect_false(exists("DESSERTE_TYPAGE_SEUILS", envir = asNamespace("nemetonshiny")))
})

# Un troncon a flux nul (aucun bois n'y passe) reste TERTIAIRE : sinon
# `findInterval(0, c(0, 0, s))` le rangerait au-dessus (foretaccess).
.typage_types_et_flux <- function(res) {
  d <- sf::st_read(res$gpkg_path, layer = "reseau_type", quiet = TRUE)
  data.frame(type = d$type, flux = d$flux)
}

test_that("typage relatif : un troncon a flux nul reste tertiaire (vrai typer_desserte)", {
  skip_if_not_installed("foretaccess")
  skip_if_not_installed("terra")
  # 7 troncons sur 10 sans flux : aucun ne depasse tertiaire, meme avec 100 %.
  tr <- .typage_graphe_test(10, flux = c(rep(0, 7), 5, 6, 7))
  for (parts in list(c(primaire = 10, secondaire = 30),
                     c(primaire = 50, secondaire = 50),
                     c(primaire = 0, secondaire = 100))) {
    res <- .typage_parts_obtenues(tr, parts)
    expect_identical(res$status, "success")
    d <- .typage_types_et_flux(res)
    expect_equal(nrow(d), 10)
    expect_true(all(d$type[d$flux == 0] == "tertiaire"), info = format(parts))
    expect_true(all(res$seuils[c("secondaire", "primaire")] > 0))
  }
  # 95 nuls + 5 positifs : les positifs seuls sont classes, les nuls jamais.
  tr <- .typage_graphe_test(100, flux = c(rep(0, 95), 1:5))
  res <- .typage_parts_obtenues(tr, c(primaire = 10, secondaire = 30))
  d <- .typage_types_et_flux(res)
  expect_true(all(d$type[d$flux == 0] == "tertiaire"))
  expect_equal(res$parts_obtenues[["tertiaire"]], 95)
  # La cible (10 %) n'est pas atteignable : les 5 positifs sont primaires,
  # classe sous-remplie, dite par les parts obtenues.
  expect_equal(res$parts_obtenues[["primaire"]], 5)
  # Tous les flux nuls : tout tertiaire, seuils infinis.
  tr <- .typage_graphe_test(10, flux = rep(0, 10))
  res <- .typage_parts_obtenues(tr, c(primaire = 10, secondaire = 30))
  expect_identical(res$status, "success")
  expect_equal(res$parts_obtenues[["tertiaire"]], 100)
  expect_identical(unname(res$seuils[c("secondaire", "primaire")]), c(Inf, Inf))
  d <- .typage_types_et_flux(res)
  expect_true(all(d$type == "tertiaire"))
})

test_that("seuils deduits : seul un flux > 0 peut devenir un seuil", {
  f <- nemetonshiny:::.seuils_depuis_parts
  s <- f(c(0, 0, 0, 0, 0, 0, 0, 5, 6, 7), rep(100, 10), 10, 30)
  expect_true(all(s[c("secondaire", "primaire")] > 0))
  expect_equal(s[["primaire"]], 7)
  expect_equal(s[["secondaire"]], 5)  # 30 % + 10 % = 4 troncons, 3 positifs
  s <- f(c(rep(0, 95), 1:5), rep(1, 100), 10, 30)
  expect_equal(unname(s[c("secondaire", "primaire")]), c(1, 1))
  expect_identical(unname(f(rep(0, 4), rep(1, 4), 10, 30)[c("secondaire", "primaire")]),
                   c(Inf, Inf))
})


test_that("typage relatif : parts invalides refusees par le service", {
  skip_if_not_installed("foretaccess")
  skip_if_not_installed("terra")
  cache <- withr::local_tempdir()
  .typage_write_reseau_obj(cache)
  for (p in list(c(primaire = 80, secondaire = 30), c(primaire = -1, secondaire = 30),
                 c(primaire = NA_real_, secondaire = 30))) {
    expect_identical(
      nemetonshiny:::run_desserte_typage(cache, .typage_parcelles(), 0.5, 10,
                                         parts_typage = p)$reason,
      "desserte_typage_bad_params")
  }
})

test_that("parts du projet : defauts 10 / 30 tires de la constante", {
  d <- nemetonshiny:::project_desserte_params(NULL)
  expect_equal(d$part_primaire_pct, 10)
  expect_equal(d$part_secondaire_pct, 30)
  expect_identical(nemetonshiny:::.parts_typage_projet(d),
                   nemetonshiny:::DESSERTE_TYPAGE_PARTS)
  d2 <- nemetonshiny:::project_desserte_params(list(desserte_params = list(
    part_primaire_pct = 5, part_secondaire_pct = 20)))
  expect_identical(nemetonshiny:::.parts_typage_projet(d2),
                   c(primaire = 5, secondaire = 20))
})
