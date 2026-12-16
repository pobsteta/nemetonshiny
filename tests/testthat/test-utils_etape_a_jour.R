test_that("cle identique -> etape a jour, avec la date du calcul garde", {
  d <- withr::local_tempdir()
  aoi <- sf::st_sfc(sf::st_point(c(6, 46)), crs = 4326)
  cle <- nemetonshiny:::.cle_etape_desserte(aoi, "glouton", 1, list(a = 1))
  expect_type(cle, "character")
  nemetonshiny:::.etape_ecrire_cle(d, "desserte", cle)
  date <- nemetonshiny:::.etape_a_jour(d, "desserte", cle)
  expect_match(date, "^\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}$")
  # Stable : recalculer la cle donne la meme chose.
  expect_identical(cle, nemetonshiny:::.cle_etape_desserte(aoi, "glouton", 1, list(a = 1)))
})

test_that("emprise, parametre ou version changes -> relance", {
  d <- withr::local_tempdir()
  aoi <- sf::st_sfc(sf::st_point(c(6, 46)), crs = 4326)
  cle <- nemetonshiny:::.cle_etape_desserte(aoi, "glouton", 1, list(a = 1))
  nemetonshiny:::.etape_ecrire_cle(d, "desserte", cle)
  aoi2 <- sf::st_sfc(sf::st_point(c(6.1, 46)), crs = 4326)
  expect_null(nemetonshiny:::.etape_a_jour(
    d, "desserte", nemetonshiny:::.cle_etape_desserte(aoi2, "glouton", 1, list(a = 1))))
  expect_null(nemetonshiny:::.etape_a_jour(
    d, "desserte", nemetonshiny:::.cle_etape_desserte(aoi, "glouton", 1, list(a = 2))))
  expect_null(nemetonshiny:::.etape_a_jour(
    d, "desserte", nemetonshiny:::.cle_etape_desserte(aoi, "glouton", 2, list(a = 1))))
  testthat::local_mocked_bindings(
    .etape_versions_moteurs = function(...) list(foretaccess = "0.0.1", nemeton = "0.0.1"),
    .package = "nemetonshiny")
  expect_null(nemetonshiny:::.etape_a_jour(
    d, "desserte", nemetonshiny:::.cle_etape_desserte(aoi, "glouton", 1, list(a = 1))))
})

.parcelles_test <- function(p1 = 100, species = "chene") {
  sf::st_sf(P1 = p1, species = species, ug_id = "u1",
            geometry = sf::st_sfc(sf::st_point(c(6, 46)), crs = 4326))
}

.poser_reseau <- function(d, contenu = "a") {
  writeLines(contenu, file.path(d, "reseau_obj_glouton.rds"))
}

test_that("amont recalcule -> aval relance (typage apres desserte)", {
  d <- withr::local_tempdir()
  aoi <- .parcelles_test()
  # Sans cle amont ni reseau, la cle du typage n'est pas calculable : il recalcule.
  expect_null(nemetonshiny:::.cle_etape_typage(d, aoi, 0.3, 20, "saisi"))
  .poser_reseau(d)
  nemetonshiny:::.etape_ecrire_cle(d, "desserte", "cle-desserte-1")
  cle_t <- nemetonshiny:::.cle_etape_typage(d, aoi, 0.3, 20, "saisi")
  nemetonshiny:::.etape_ecrire_cle(d, "desserte_typage", cle_t)
  expect_false(is.null(nemetonshiny:::.etape_a_jour(d, "desserte_typage", cle_t)))
  # B1 : la desserte est RECALCULEE A ENTREES EGALES (meme cle reecrite par un
  # nouveau calcul) : le typage doit etre relance.
  nemetonshiny:::.etape_ecrire_cle(d, "desserte", "cle-desserte-1")
  expect_null(nemetonshiny:::.etape_a_jour(
    d, "desserte_typage", nemetonshiny:::.cle_etape_typage(d, aoi, 0.3, 20, "saisi")))
})

test_that("B1 : le reseau amont reecrit (fichier change) relance le typage", {
  d <- withr::local_tempdir()
  aoi <- .parcelles_test()
  .poser_reseau(d, "a")
  nemetonshiny:::.etape_ecrire_cle(d, "desserte", "k")
  cle1 <- nemetonshiny:::.cle_etape_typage(d, aoi, 0.3, 20, "saisi")
  .poser_reseau(d, "un reseau plus long")
  expect_false(identical(cle1, nemetonshiny:::.cle_etape_typage(d, aoi, 0.3, 20, "saisi")))
})

test_that("B2 : attributs lus par le typage dans la cle ; M4 : taux ignore en voie ifn", {
  d <- withr::local_tempdir()
  .poser_reseau(d)
  nemetonshiny:::.etape_ecrire_cle(d, "desserte", "k")
  cle <- function(aoi, taux, voie) {
    nemetonshiny:::.cle_etape_typage(d, aoi, taux, 20, voie)
  }
  base <- cle(.parcelles_test(100), 0.3, "saisi")
  expect_identical(base, cle(.parcelles_test(100), 0.3, "saisi"))
  expect_false(identical(base, cle(.parcelles_test(250), 0.3, "saisi")))
  expect_false(identical(base, cle(.parcelles_test(100, "hetre"), 0.3, "saisi")))
  expect_identical(cle(.parcelles_test(), 0.3, "ifn"), cle(.parcelles_test(), 0.9, "ifn"))
})

test_that("B1 : correction recalculee -> analyse relancee seulement si reseau corrige utilise", {
  d <- withr::local_tempdir()
  aoi <- sf::st_sfc(sf::st_point(c(6, 46)), crs = 4326)
  writeLines("x", nemetonshiny:::.corrected_desserte_path(d))
  nemetonshiny:::.etape_ecrire_cle(d, "accessibilite_correction", "c1")
  cle <- nemetonshiny:::.cle_etape_accessibilite(d, aoi, c("b", "a"), 1000, TRUE)
  cle_brut <- nemetonshiny:::.cle_etape_accessibilite(d, aoi, c("a", "b"), 1000, FALSE)
  # Meme cle reecrite par un nouveau calcul : l'analyse sur reseau corrige change.
  nemetonshiny:::.etape_ecrire_cle(d, "accessibilite_correction", "c1")
  expect_false(identical(cle, nemetonshiny:::.cle_etape_accessibilite(d, aoi, c("a", "b"), 1000, TRUE)))
  expect_identical(cle_brut, nemetonshiny:::.cle_etape_accessibilite(d, aoi, c("b", "a"), 1000, FALSE))
})

test_that("B3 : cle de la correction = mosaique LiDAR + dalles LAZ", {
  p <- withr::local_tempdir()
  aoi <- sf::st_sfc(sf::st_point(c(6, 46)), crs = 4326)
  laz <- file.path(p, "cache", "layers", "lidar_nuage")
  dir.create(laz, recursive = TRUE)
  c0 <- nemetonshiny:::.cle_etape_correction(aoi, 1000, p)
  writeLines("nuage", file.path(laz, "d1.laz"))
  c1 <- nemetonshiny:::.cle_etape_correction(aoi, 1000, p)
  expect_false(identical(c0, c1))
  writeLines("nuage plus gros", file.path(laz, "d1.laz"))
  expect_false(identical(c1, nemetonshiny:::.cle_etape_correction(aoi, 1000, p)))
  c2 <- nemetonshiny:::.cle_etape_correction(aoi, 1000, p)
  writeLines("autre dalle", file.path(laz, "d2.laz"))
  expect_false(identical(c2, nemetonshiny:::.cle_etape_correction(aoi, 1000, p)))
})

test_that("B3 : un resultat degrade ne pose pas de cle", {
  expect_false(nemetonshiny:::.etape_resultat_degrade(list(status = "success")))
  expect_false(nemetonshiny:::.etape_resultat_degrade(
    list(status = "success", avertissements = character(0), osm_statut = "ok")))
  expect_true(nemetonshiny:::.etape_resultat_degrade(
    list(status = "success", avertissements = "tuiles WFS perdues")))
  expect_true(nemetonshiny:::.etape_resultat_degrade(
    list(status = "success", osm_statut = "osm_injoignable")))
  expect_true(nemetonshiny:::.etape_resultat_degrade(NULL))
})

test_that("M2 : cle effacee au lancement ; version de logique et date limite", {
  d <- withr::local_tempdir()
  nemetonshiny:::.etape_ecrire_cle(d, "x", "k")
  nemetonshiny:::.etape_effacer_cle(d, "x")
  expect_null(nemetonshiny:::.etape_a_jour(d, "x", "k"))
  # La version de logique entre dans la cle.
  aoi <- sf::st_sfc(sf::st_point(c(6, 46)), crs = 4326)
  c1 <- nemetonshiny:::.cle_etape_desserte(aoi, "glouton", 1, list(a = 1))
  testthat::local_mocked_bindings(
    .etape_version_logique = function(etape) 99L, .package = "nemetonshiny")
  expect_false(identical(c1, nemetonshiny:::.cle_etape_desserte(aoi, "glouton", 1, list(a = 1))))
  # Date limite de validite (prevue pour la peremption des donnees externes).
  nemetonshiny:::.etape_ecrire_cle(d, "y", "k", valide_jusqu = Sys.time() + 3600)
  expect_false(is.null(nemetonshiny:::.etape_a_jour(d, "y", "k")))
  nemetonshiny:::.etape_ecrire_cle(d, "z", "k", valide_jusqu = Sys.time() - 3600)
  expect_null(nemetonshiny:::.etape_a_jour(d, "z", "k"))
})

test_that("Forcer, resultat absent ou cle non calculable -> relance ; echec -> pas de cle", {
  d <- withr::local_tempdir()
  nemetonshiny:::.etape_ecrire_cle(d, "x", "k")
  expect_false(is.null(nemetonshiny:::.etape_a_jour(d, "x", "k")))
  expect_null(nemetonshiny:::.etape_a_jour(d, "x", "k", forcer = TRUE))
  expect_null(nemetonshiny:::.etape_a_jour(d, "x", "k", resultat_present = FALSE))
  expect_null(nemetonshiny:::.etape_a_jour(d, "x", NULL))
  # Aucun succes enregistre : aucune cle sur disque, donc jamais " a jour ".
  expect_null(nemetonshiny:::.etape_a_jour(d, "jamais_reussie", "k"))
  # Une cle non calculable efface l'ancienne.
  nemetonshiny:::.etape_ecrire_cle(d, "x", NULL)
  expect_null(nemetonshiny:::.etape_lire_cle(d, "x"))
  # JSON corrompu : relance, pas d'erreur.
  writeLines("{pas du json", nemetonshiny:::.etape_cle_fichier(d, "y"))
  expect_null(nemetonshiny:::.etape_a_jour(d, "y", "k"))
})

test_that("la case Forcer traverse pipeline_new_run", {
  expect_false(nemetonshiny:::pipeline_new_run(c("desserte"))$forcer)
  expect_true(nemetonshiny:::pipeline_new_run(c("desserte"), forcer = TRUE)$forcer)
})

test_that("textes i18n de l'etape a jour en FR et EN", {
  for (k in c("pipeline_skip_etape_a_jour", "pipeline_forcer")) {
    for (l in c("fr", "en")) {
      expect_true(nzchar(nemetonshiny:::get_i18n(l)$t(k)), info = paste(k, l))
    }
  }
})

test_that("le bouton de l'onglet ne consulte jamais la cle ; la chaine, si", {
  src <- file.path("..", "..", "R")
  skip_if_not(dir.exists(src) && length(list.files(src, "\\.R$")) > 0L)
  for (f in c("mod_desserte.R", "mod_accessibility.R")) {
    txt <- readLines(file.path(src, f), warn = FALSE)
    expect_true(any(grepl("\\.etape_a_jour\\(", txt)), info = f)
    # Les .lancer_* (partages avec le bouton) n'appellent pas .etape_a_jour.
    debuts <- grep("^    \\.lancer_[a-z_]+ <- function", txt)
    for (i in debuts) {
      fin <- min(c(grep("^    }$", txt)[grep("^    }$", txt) > i][1], length(txt)))
      expect_false(any(grepl("\\.etape_a_jour\\(", txt[i:fin])), info = txt[i])
    }
  }
})

test_that("N1 : osm_vide et osm_rien_a_ajouter sont normaux (cle posee), les echecs OSM degradent", {
  for (st in c("ok", "osm_vide", "osm_rien_a_ajouter")) {
    expect_false(nemetonshiny:::.etape_resultat_degrade(
      list(status = "success", osm_statut = st)), info = st)
  }
  for (st in c("osm_injoignable", "osm_indisponible", "osm_fusion_echouee")) {
    expect_true(nemetonshiny:::.etape_resultat_degrade(
      list(status = "success", osm_statut = st)), info = st)
  }
})

test_that("m1 : la BD Foret (taille, date) entre dans la cle du typage", {
  d <- withr::local_tempdir()
  p <- withr::local_tempdir()
  .poser_reseau(d)
  nemetonshiny:::.etape_ecrire_cle(d, "desserte", "k")
  aoi <- .parcelles_test()
  cle <- function() nemetonshiny:::.cle_etape_typage(d, aoi, 0.3, 20, "saisi",
                                                     project_path = p)
  c0 <- cle()
  expect_identical(c0, cle())
  dir.create(file.path(p, "cache", "layers"), recursive = TRUE)
  bd <- file.path(p, "cache", "layers", "bdforet.gpkg")
  writeLines("bd v1", bd)
  c1 <- cle()
  expect_false(identical(c0, c1))
  writeLines("bd v2 plus longue", bd)
  expect_false(identical(c1, cle()))
})

test_that("m271 : une part de typage change la cle du typage, pas celle du reseau", {
  d <- withr::local_tempdir()
  .poser_reseau(d)
  nemetonshiny:::.etape_ecrire_cle(d, "desserte", "k")
  aoi <- .parcelles_test()
  cle <- function(...) nemetonshiny:::.cle_etape_typage(d, aoi, 0.3, 20, "saisi", ...)
  defaut <- nemetonshiny:::DESSERTE_TYPAGE_PARTS
  # Les parts par defaut = l'appel sans parts (cle stable pour un projet intact).
  expect_identical(cle(), cle(parts = defaut))
  pri <- c(primaire = 15, secondaire = 30)
  sec <- c(primaire = 10, secondaire = 40)
  expect_false(identical(cle(), cle(parts = pri)))
  expect_false(identical(cle(), cle(parts = sec)))
  expect_false(identical(cle(parts = pri), cle(parts = sec)))
  # Etape a jour tant que rien ne change ; perimee des qu'une part bouge.
  nemetonshiny:::.etape_ecrire_cle(d, "desserte_typage", cle())
  expect_false(is.null(nemetonshiny:::.etape_a_jour(
    d, "desserte_typage", cle(), resultat_present = TRUE)))
  expect_null(nemetonshiny:::.etape_a_jour(
    d, "desserte_typage", cle(parts = pri), resultat_present = TRUE))
  # Le reseau, lui, reste a jour : changer une part ne recalcule pas le trace.
  expect_false(is.null(nemetonshiny:::.etape_a_jour(d, "desserte", "k")))
})

test_that("m271 : une cle de typage anterieure, sans les parts, diverge", {
  d <- withr::local_tempdir()
  .poser_reseau(d)
  nemetonshiny:::.etape_ecrire_cle(d, "desserte", "k")
  aoi <- .parcelles_test()
  # Cle telle que l'ecrivait le premier etat de l'etape : memes entrees, SANS
  # le champ `parts` (reconstruite avec les memes helpers que la cle courante).
  ancienne <- nemetonshiny:::.etape_cle(
    list(emprise = nemetonshiny:::.etape_empreinte_emprise(aoi),
         attributs = nemetonshiny:::.etape_empreinte_attributs(
           aoi, nemetonshiny:::.TYPAGE_COLONNES_LUES),
         bdforet = "absent", taux = 0.3, horizon = 20, voie = "saisi",
         versions = nemetonshiny:::.etape_versions_moteurs(),
         logique = nemetonshiny:::.etape_version_logique("desserte_typage")),
    amont = list(
      desserte = nemetonshiny:::.etape_cle_amont(d, "desserte"),
      reseau = nemetonshiny:::.etape_identite_fichier(
        file.path(d, "reseau_obj_glouton.rds"))))
  courante <- nemetonshiny:::.cle_etape_typage(d, aoi, 0.3, 20, "saisi")
  expect_false(identical(ancienne, courante))
  nemetonshiny:::.etape_ecrire_cle(d, "desserte_typage", ancienne)
  expect_null(nemetonshiny:::.etape_a_jour(d, "desserte_typage", courante,
                                           resultat_present = TRUE))
})
