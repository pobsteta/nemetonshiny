# Mission 328 : temps de rotation par bloc d'UGF (table d'UGF, appel du coeur, rendu).

.blocs_carre <- function(x0, x1) {
  sf::st_polygon(list(rbind(c(x0, 0), c(x1, 0), c(x1, 100), c(x0, 100), c(x0, 0))))
}

# 4 UGF d'un hectare cote a cote en Lambert-93 ; CarHab (cache) couvre u3 aux 70/30.
.blocs_projet <- function(dir, carhab = TRUE) {
  if (carhab) {
    d <- sf::st_sf(
      nom_physio = c("Foret fermee", "Lande"),
      geometry = sf::st_sfc(.blocs_carre(200, 270), .blocs_carre(270, 300), crs = 2154))
    dir.create(.carhab_cache(dir)$dir, recursive = TRUE)
    sf::write_sf(sf::st_transform(d, 4326), .carhab_cache(dir)$geo)
  }
  list(path = dir, ugs = data.frame(
    ug_id = paste0("u", 1:4),
    type_gestion = c("reguliere", "reguliere", "non_renseigne", NA),
    stringsAsFactors = FALSE))
}

.blocs_ugf <- function() {
  data.frame(id_ugf = paste0("u", 1:4), essence = c("FASY", "FASY", "FASY", "PIAB"),
             surface_ha = c(1, 3, 1, 1), stringsAsFactors = FALSE)
}

.blocs_geom <- function() {
  sf::st_sf(ug_id = paste0("u", 1:4),
            geometry = sf::st_sfc(lapply(0:3, function(i) .blocs_carre(100 * i, 100 * i + 100)),
                                  crs = 2154))
}

.blocs_rot <- function(central) {
  t <- list(bas = central - 5, central = central, haut = central + 5)
  list(statut = "complet", indicatif_raisons = character(0),
       vol = list(brut = t, net_fond = t, net_risque = t),
       val = list(reference = t, mesure = t, net = t))
}

test_that("table d'UGF : type de gestion, sinon CarHab majoritaire, lu dans le cache", {
  testthat::local_mocked_bindings(ug_build_sf = function(projet) .blocs_geom())
  withr::with_tempdir({
    t <- .vr_blocs_ugf(.blocs_projet("p"), .blocs_ugf())
    expect_true(t$carhab_cache)
    expect_equal(t$ugf$type_peuplement, c("reguliere", "reguliere", NA, NA))
    # u3 : 70 % foret, 30 % lande ; u4 hors CarHab ; u1/u2 ont un type : pas de CarHab
    expect_equal(t$ugf$carhab, c(NA, NA, "Foret fermee", NA))
    expect_equal(t$ugf$surface_ha, c(1, 3, 1, 1))
  })
})

test_that("sans cache CarHab : type inconnu, aucun telechargement", {
  testthat::local_mocked_bindings(ug_build_sf = function(projet) stop("pas de geometrie lue"))
  withr::with_tempdir({
    t <- .vr_blocs_ugf(.blocs_projet("p", carhab = FALSE), .blocs_ugf())
    expect_false(t$carhab_cache)
    expect_true(all(is.na(t$ugf$carhab)))
    expect_false(file.exists(.carhab_cache("p")$geo))
  })
})

test_that("appel du coeur : rotations nommees par id_ugf, UGF en echec gardee a NULL", {
  testthat::local_mocked_bindings(ug_build_sf = function(projet) .blocs_geom())
  vu <- NULL
  testthat::local_mocked_bindings(.vr_coeur = function(nom) function(ugf, rotations) {
    vu <<- list(ugf = ugf, rotations = rotations); list(blocs = NULL, rotation = NULL)
  })
  withr::with_tempdir({
    r <- service_rotation_blocs(.blocs_projet("p"), .blocs_ugf(),
                                list(u2 = .blocs_rot(80), u1 = .blocs_rot(20), u3 = NULL))
  })
  expect_equal(r$etat, "ok")
  expect_equal(names(vu$rotations), paste0("u", 1:4))
  expect_equal(vu$rotations$u1$vol$brut$central, 20)
  expect_null(vu$rotations$u3)
  expect_setequal(names(vu$ugf), c("id_ugf", "essence", "type_peuplement", "carhab", "surface_ha"))
})

test_that("contre-epreuve : moyenne ponderee du coeur reel, et rendu FR/EN", {
  skip_if(is.null(.vr_coeur("temps_rotation_blocs")), "nemeton sans temps_rotation_blocs()")
  testthat::local_mocked_bindings(ug_build_sf = function(projet) .blocs_geom())
  withr::with_tempdir({
    b <- service_rotation_blocs(.blocs_projet("p"), .blocs_ugf(),
      list(u1 = .blocs_rot(20), u2 = .blocs_rot(80), u3 = .blocs_rot(40), u4 = NULL))
  })
  expect_equal(b$etat, "ok")
  expect_equal(nrow(b$blocs), 3L)
  reg <- b$blocs$cle_bloc[b$blocs$type_source == "type"]
  x <- b$rotation[b$rotation$cle_bloc == reg & b$rotation$temps == "vol_brut", ]
  expect_equal(x$central, (1 * 20 + 3 * 80) / 4)   # 65, et non 50
  expect_equal(c(x$bas, x$haut), c(60, 70))
  expect_equal(x$n_comptees, 2L)

  fr <- as.character(.vr_ri_blocs(b, get_i18n("fr")))
  nom_fr <- p4_essence_nom(get_i18n("fr"), "FASY")
  expect_false(identical(nom_fr, "FASY"))
  expect_match(fr, paste0(nom_fr, " \u2014 R\u00e9guli\u00e8re"), fixed = TRUE)
  expect_no_match(fr, "FASY|PIAB")
  expect_match(fr, "Foret fermee (type d'apr\u00e8s la carte CarHab", fixed = TRUE)
  expect_match(fr, paste0(p4_essence_nom(get_i18n("fr"), "PIAB"), " \u2014 type inconnu"), fixed = TRUE)
  expect_match(fr, "2 / 2", fixed = TRUE)
  expect_match(fr, "65", fixed = TRUE)
  expect_match(fr, "m\u00eale 20 et 80 ans")
  expect_match(fr, "aucune UGF du bloc")
  expect_no_match(fr, "raison non reconnue|Charger CarHab|reguliere")
  en <- as.character(.vr_ri_blocs(b, get_i18n("en")))
  nom_en <- p4_essence_nom(get_i18n("en"), "FASY")
  # Le referentiel des essences n'a qu'un libelle francais : en anglais, meme nom (jamais le code).
  expect_false(identical(nom_en, "FASY"))
  expect_no_match(en, "FASY|PIAB")
  expect_match(en, paste0(nom_en, " \u2014 Even-aged (regular)"), fixed = TRUE)
  expect_match(en, "type taken from the CarHab map", fixed = TRUE)
  expect_match(en, "a block mixing 20 and 80 years", fixed = TRUE)
  b$carhab_cache <- FALSE
  expect_match(as.character(.vr_ri_blocs(b, get_i18n("fr"))), "Charger CarHab", fixed = TRUE)
})

test_that("coeur sans la fonction, ou en erreur : une phrase, pas d'ecran casse", {
  testthat::local_mocked_bindings(.vr_coeur = function(nom) NULL)
  b <- service_rotation_blocs(list(path = NULL), .blocs_ugf(), list())
  expect_equal(b$etat, "coeur_absent")
  expect_match(as.character(.vr_ri_blocs(b, get_i18n("fr"))), "version plus r\u00e9cente")
  testthat::local_mocked_bindings(.vr_coeur = function(nom) function(ugf, rotations) stop("boum"))
  b <- service_rotation_blocs(list(path = NULL), .blocs_ugf(), list())
  expect_equal(b$etat, "erreur")
  expect_match(as.character(.vr_ri_blocs(b, get_i18n("en"))), "could not be computed")
})

test_that("cache CarHab sans nom_physio : type inconnu, et l'ecran le dit", {
  skip_if(is.null(.vr_coeur("temps_rotation_blocs")), "nemeton sans temps_rotation_blocs()")
  testthat::local_mocked_bindings(ug_build_sf = function(projet) .blocs_geom())
  withr::with_tempdir({
    projet <- .blocs_projet("p", carhab = FALSE)
    d <- sf::st_sf(code_physio = "F1",
                   geometry = sf::st_sfc(.blocs_carre(200, 300), crs = 2154))
    dir.create(.carhab_cache("p")$dir, recursive = TRUE)
    sf::write_sf(sf::st_transform(d, 4326), .carhab_cache("p")$geo)
    b <- service_rotation_blocs(projet, .blocs_ugf(),
      list(u1 = .blocs_rot(20), u2 = .blocs_rot(80), u3 = .blocs_rot(40), u4 = .blocs_rot(30)))
  })
  expect_true(b$carhab_sans_physio)
  expect_false("carhab" %in% b$blocs$type_source)
  fr <- as.character(.vr_ri_blocs(b, get_i18n("fr")))
  expect_match(fr, "ne donne pas de physionomie", fixed = TRUE)
  expect_no_match(fr, "Charger CarHab|nom_physio")
  expect_match(as.character(.vr_ri_blocs(b, get_i18n("en"))), "gives no physiognomy", fixed = TRUE)
})
