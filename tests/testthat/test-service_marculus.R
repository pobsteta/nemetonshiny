# test-service_marculus.R - export vers Marculus (martelage sur telephone)
#
# Ce qui se teste ici est un CONTRAT AVEC UN AUTRE LOGICIEL, dont la
# specification vit dans `marculus/docs/specs/couches-gpkg.md` et dont
# l'implementation vit en Kotlin. Les valeurs figees ci-dessous ne sont donc
# pas des choix de l'app : ce sont les seules que la partie d'en face lit.

test_that("les separateurs d'essences sont ceux de MartelageRepository.kt", {
  e <- nemetonshiny:::.marculus_encode_essences(c("Hetre", "Chene"))
  octets <- utf8ToInt(e)
  # US (0x1F) entre nom / fond / texte, RS (0x1E) entre enregistrements.
  expect_true(0x1FL %in% octets)
  expect_true(0x1EL %in% octets)
  expect_equal(sum(octets == 0x1EL), 1L)   # deux essences -> un seul RS
  expect_equal(sum(octets == 0x1FL), 4L)   # deux champs de couleur par essence

  # Vide est LEGITIME : la feuille arrive sans colonne, l'operateur les ajoute.
  # Le contraire - inventer des essences - remplirait la matrice de colonnes
  # que personne n'a demandees.
  expect_identical(nemetonshiny:::.marculus_encode_essences(character(0)), "")
  expect_identical(nemetonshiny:::.marculus_encode_essences(c(NA, "")), "")
})

test_that("le contexte porte TOUS les champs non optionnels de versContexte()", {
  # Cote Kotlin ces champs se lisent avec `getString`/`getInt`/`getBoolean`/
  # `getLong` : un seul manquant fait echouer l'import de tout le fichier.
  a <- list(id = "a1", ug_id = "ug_2", type = "eclaircie",
            annee_cible = 2028, statut = "validee")
  p <- list(id = "p1", metadata = list(name = "Dabo", owner = "Etat"))
  ctx <- nemetonshiny:::marculus_context_from_action(a, p)

  for (champ in c("id", "nom", "mode", "classeMin", "classeMax", "classePas",
                  "increment", "exporte", "dateCreation")) {
    expect_false(is.null(ctx[[champ]]), info = champ)
  }
  expect_true(is.logical(ctx$exporte))
  expect_true(ctx$mode %in% c("DIAMETRE", "CIRCONFERENCE"))

  # `cheminGpkg` est un chemin DANS le stockage prive du telephone : cette
  # machine ne peut pas le connaitre, et en inventer un ferait pointer le
  # contexte sur un fichier absent.
  expect_null(ctx$cheminGpkg)
})

test_that("les cinq statuts Kanban se transposent tels quels", {
  p <- list(id = "p", metadata = list(name = "F"))
  for (s in names(nemetonshiny:::MARCULUS_STATUTS)) {
    ctx <- nemetonshiny:::marculus_context_from_action(
      list(id = "x", ug_id = "u", type = "eclaircie", statut = s), p)
    expect_identical(ctx$statut, toupper(s), info = s)
  }
  # Statut inconnu : on ne devine pas, on retombe sur l'entree du Kanban.
  ctx <- nemetonshiny:::marculus_context_from_action(
    list(id = "x", ug_id = "u", type = "eclaircie", statut = "farfelu"), p)
  expect_identical(ctx$statut, "PROPOSEE")
})

test_that("le JSON est celui de la FUSION, pas celui de la restauration", {
  p <- list(id = "p", metadata = list(name = "F"))
  ctx <- nemetonshiny:::marculus_context_from_action(
    list(id = "x", ug_id = "u", type = "eclaircie"), p)
  j <- nemetonshiny:::marculus_sync_json(list(ctx))
  parsed <- jsonlite::fromJSON(j, simplifyVector = FALSE)

  expect_identical(parsed$version, 1L)
  expect_length(parsed$contextes, 1L)
  # `tiges` et `configs` VIDES et presents : la fusion est une union par UUID,
  # donc une liste vide n'ajoute ni ne retire rien.
  expect_length(parsed$tiges, 0L)
  expect_length(parsed$configs, 0L)
  # `referentiels` ABSENT : seul `importerJson()` le lirait, et celui-la EFFACE
  # contextes, tiges et configs avant d'inserer. Ce fichier ne doit jamais
  # ressembler a une sauvegarde complete.
  expect_null(parsed$referentiels)
})

test_that("seules les actions qui designent des tiges deviennent des contextes", {
  plan <- list(actions = list(
    list(id = "1", type = "eclaircie"), list(id = "2", type = "coupe_rase"),
    list(id = "3", type = "depressage"), list(id = "4", type = "observation"),
    list(id = "5", type = "plantation"), list(id = "6", type = "desserte"),
    list(id = "7", type = "protection"), list(id = "8", type = "entretien")))
  el <- nemetonshiny:::marculus_eligible_actions(plan)
  expect_identical(vapply(el, function(a) a$id, ""), c("1", "2", "3", "4"))
})

test_that("la couche de parcelles porte les noms de colonnes que le telephone cherche", {
  skip_if_not_installed("sf")
  poly <- function(dx) sf::st_polygon(list(rbind(
    c(dx, 0), c(dx + 1, 0), c(dx + 1, 1), c(dx, 1), c(dx, 0))))

  parcels <- sf::st_sf(
    id = c("p1", "p2"), section = c("AY", "AY"), numero = c("12", "13"),
    commune = c("48042", "48042"),
    geometry = sf::st_sfc(poly(0), poly(2), crs = 4326))
  tenements <- sf::st_sf(
    tenement_id = c("t1", "t2"), parent_parcelle_id = c("p1", "p2"),
    ug_id = c("ug_1", "ug_2"),
    geom = sf::st_sfc(poly(0), poly(2), crs = 4326))
  commune_geometry <- sf::st_sf(
    code = "48042", nom = "Chastel-Nouvel",
    geom = sf::st_sfc(poly(0), crs = 4326))

  projet <- list(id = "p", metadata = list(name = "ForetAccess", owner = "Privé"),
                 parcels = parcels, tenements = tenements,
                 commune_geometry = commune_geometry)

  out <- nemetonshiny:::.marculus_parcelles(projet, "ug_1")
  expect_s3_class(out, "sf")
  # Le perimetre est celui de l'UGF de l'action, pas celui du projet : un
  # contexte est UN chantier.
  expect_equal(nrow(out), 1L)
  for (col in c("proprietaire", "foret", "commune", "section", "numero")) {
    expect_true(col %in% names(out), info = col)
  }
  # Le code INSEE ne dit rien a un marteleur : c'est le nom qui s'affiche.
  expect_identical(out$commune, "Chastel-Nouvel")
  expect_identical(out$section, "AY")
  # Aucune surface : Marculus la calcule depuis la geometrie et n'en lit aucune.
  expect_false(any(grepl("surface|contenance", names(out))))

  # Sans commune_geometry (projet ancien), le code vaut mieux que rien.
  projet$commune_geometry <- NULL
  expect_identical(nemetonshiny:::.marculus_parcelles(projet, "ug_1")$commune,
                   "48042")

  # UGF inconnue : NULL, et surtout pas le projet entier.
  expect_null(nemetonshiny:::.marculus_parcelles(projet, "ug_inexistante"))
})

test_that("le GeoPackage ne porte QUE les noms de couches reconnus", {
  skip_if_not_installed("sf")
  poly <- sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0))))
  projet <- list(
    id = "p", metadata = list(name = "F", owner = "O"),
    parcels = sf::st_sf(id = "p1", section = "A", numero = "1", commune = "1",
                        geometry = sf::st_sfc(poly, crs = 4326)),
    tenements = sf::st_sf(tenement_id = "t1", parent_parcelle_id = "p1",
                          ug_id = "ug_1", geom = sf::st_sfc(poly, crs = 4326)))
  desserte <- sf::st_sf(
    nom = "RF du Haut", type = "existante",
    geometry = sf::st_sfc(sf::st_linestring(rbind(c(0, 0), c(1, 1))), crs = 4326))

  withr::with_tempdir({
    f <- "ctx.gpkg"
    ok <- nemetonshiny:::marculus_write_action_gpkg(
      projet, list(ug_id = "ug_1"), f, desserte = desserte)
    expect_true(ok)

    couches <- sf::st_layers(f)$name
    # `desserte` est un nom RESERVE ; tout autre nom aurait fait de ces lignes
    # une couche de parcelles, et chaque troncon serait devenu candidat au
    # rattachement spatial des tiges.
    expect_setequal(couches, c("parcelle", "desserte"))
    # Pas de table de tuiles : l'ortho du projet pese des gigaoctets, et un
    # fond de carte qui ne tient pas sur le telephone n'est pas un fond.
    expect_false(any(grepl("^gpkg_|_wm$", couches)))
  })
})

test_that("sans parcelle a envoyer, rien n'est ecrit", {
  skip_if_not_installed("sf")
  projet <- list(id = "p", metadata = list(name = "F"), tenements = NULL)
  withr::with_tempdir({
    expect_false(nemetonshiny:::marculus_write_action_gpkg(
      projet, list(ug_id = "ug_1"), "vide.gpkg"))
    expect_false(file.exists("vide.gpkg"))
  })
})


# ---------------------------------------------------------------------------
# Pre-remplissage de la feuille de martelage
# ---------------------------------------------------------------------------

test_that("les essences viennent du profil de groupe du projet", {
  # ONF, CRPF et OFB ne martelent pas les memes essences : le profil de groupe
  # est ce que le projet porte de plus proche d'un contexte sylvicole.
  onf  <- nemetonshiny:::get_groupes_essences("onf")
  crpf <- nemetonshiny:::get_groupes_essences("crpf")
  ofb  <- nemetonshiny:::get_groupes_essences("ofb")

  expect_gt(length(onf), 0L)
  expect_false(identical(onf, crpf))
  # Le peuplier est une essence de plantation privee ; il n'a rien a faire en
  # tete d'une feuille ONF, ni l'aulne glutineux hors zone humide.
  expect_true("Peuplier" %in% crpf)
  expect_false("Peuplier" %in% onf)
  expect_true("Aulne glutineux" %in% ofb)

  # Profil inconnu : on retombe sur le defaut, pas sur une feuille vide.
  expect_gt(length(nemetonshiny:::get_groupes_essences("profil-inexistant")), 0L)
})

test_that("les libelles d'essence sont ceux que Marculus sait apparier", {
  # Le telephone normalise (minuscules, accents otes) avant de chercher son
  # coefficient de cubage : « Hetre » et « hetre » sont la meme cle. On ecrit
  # donc la forme LISIBLE, sans sacrifier l'appariement.
  toutes <- unique(unlist(lapply(c("onf", "crpf", "ofb", "generic"),
                                 nemetonshiny:::get_groupes_essences)))
  expect_true(all(nzchar(toutes)))
  # Aucun code a trois lettres : c'est le telephone qui derive « HET » de
  # « Hetre », pas l'inverse.
  expect_false(any(grepl("^[A-Z]{3}$", toutes)))
  # Les separateurs du format ne doivent JAMAIS apparaitre dans un libelle :
  # ils casseraient l'encodage de la matrice entiere.
  expect_false(any(grepl("[\u001E\u001F]", toutes)))
})

test_that("une liste explicite prime sur le profil, et le vide reste possible", {
  projet <- list(metadata = list(groupes_profile = "onf"))
  ctx <- nemetonshiny:::marculus_context_from_action(
    list(id = "x", ug_id = "u", type = "eclaircie"), projet,
    essences = c("M\u00e9l\u00e8ze"))
  expect_true(grepl("M\u00e9l\u00e8ze", ctx$essences))

  vide <- nemetonshiny:::marculus_context_from_action(
    list(id = "x", ug_id = "u", type = "eclaircie"), projet,
    essences = character(0))
  expect_identical(vide$essences, "")
})


# ---------------------------------------------------------------------------
# `gpkgNom` : l'appariement contexte <-> fichier dans le lot
#
# Sans lui, receptionner treize chantiers demande treize rattachements manuels
# depuis un selecteur de fichiers, sur des noms qui se ressemblent. Une erreur
# d'appariement ne se voit pas : la carte affiche une parcelle - la mauvaise -
# et les tiges se rattachent a un perimetre qui n'est pas le leur.
# Cf. `specs/BRIEF-marculus-import-zip.md`.
# ---------------------------------------------------------------------------

test_that("le contexte nomme le fichier de son GeoPackage, sans chemin", {
  p <- list(id = "p", metadata = list(name = "F"))
  a <- list(id = "x", ug_id = "u", type = "eclaircie")

  ctx <- nemetonshiny:::marculus_context_from_action(a, p, gpkg_nom = "chantier.gpkg")
  expect_identical(ctx$gpkgNom, "chantier.gpkg")

  # Un nom NU, jamais un chemin : le lot est a plat, et un chemin relatif
  # ouvrirait la porte au zip-slip cote telephone.
  ctx <- nemetonshiny:::marculus_context_from_action(
    a, p, gpkg_nom = "../../evasion.gpkg")
  expect_identical(ctx$gpkgNom, "evasion.gpkg")

  # Absent par defaut : le champ ne doit pas apparaitre vide.
  expect_null(nemetonshiny:::marculus_context_from_action(a, p)$gpkgNom)
})

test_that("chaque contexte du lot designe un fichier qui existe", {
  skip_if_not_installed("sf")
  skip_if_not_installed("jsonlite")
  poly <- function(dx) sf::st_polygon(list(rbind(
    c(dx, 0), c(dx + 1, 0), c(dx + 1, 1), c(dx, 1), c(dx, 0))))

  withr::with_tempdir({
    racine <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = racine),
      {
        parcels <- sf::st_sf(
          id = "p1", section = "A", numero = "1", commune = "1",
          contenance = 1e4, geometry = sf::st_sfc(poly(0), crs = 4326))
        pid <- nemetonshiny:::create_project(name = "Lot", parcels = parcels)$id

        # Deux actions eligibles sur la meme UGF, pour que les noms different
        # bien par l'action et pas seulement par l'UGF.
        chemin <- nemetonshiny:::get_project_path(pid)
        jsonlite::write_json(list(
          version = 1L, project_id = pid, horizon_annees = 20L,
          actions = list(
            list(id = "a1", ug_id = "ug_1", type = "eclaircie",
                 annee_cible = 2028L, priorite = "haute", statut = "validee"),
            list(id = "a2", ug_id = "ug_1", type = "coupe_rase",
                 annee_cible = 2030L, priorite = "basse", statut = "proposee")),
          audit = list()),
          file.path(chemin, "data", "action_plan.json"), auto_unbox = TRUE)

        z <- file.path(racine, "lot.zip")
        res <- nemetonshiny:::marculus_export_bundle(pid, z)
        expect_equal(res$n_contexts, 2L)

        d <- file.path(racine, "ouvert")
        dir.create(d)
        utils::unzip(z, exdir = d)

        ms <- list.files(d, pattern = "[.]marsync$", full.names = TRUE)
        expect_length(ms, 1L)
        j <- jsonlite::fromJSON(ms, simplifyVector = FALSE)

        for (ctx in j$contextes) {
          expect_false(is.null(ctx$gpkgNom), info = ctx$id)
          # LE point du brief : le nom annonce designe un fichier PRESENT.
          expect_true(file.exists(file.path(d, ctx$gpkgNom)), info = ctx$gpkgNom)
          # ASCII seul : le nom doit traverser un ZIP et un systeme de fichiers
          # Android sans surprise.
          expect_false(grepl("[^A-Za-z0-9_.-]", ctx$gpkgNom), info = ctx$gpkgNom)
        }
        # Deux actions, deux fichiers distincts : sans cela le second ecraserait
        # le premier et un contexte pointerait sur le chantier de l'autre.
        noms <- vapply(j$contextes, function(c) c$gpkgNom, "")
        expect_length(unique(noms), 2L)
      }
    )
  })
})


# ---------------------------------------------------------------------------
# Couche `houppier` (coeur >= 0.184.0)
# ---------------------------------------------------------------------------

test_that("un coeur sans segment_houppiers degrade en silence", {
  # Le plancher n'est PAS releve tant que v0.184.0 n'est pas taguee : l'app doit
  # tourner sur les deux, et un GeoPackage sans houppiers reste valide - le
  # telephone se contente de ne pas pre-remplir les hauteurs.
  testthat::local_mocked_bindings(
    .project_chm_detail = function(...) list(chemin = "p", chm = NULL, erreur = NULL))
  expect_null(nemetonshiny:::.marculus_houppiers("projet-sans-chm"))
})

test_that("chaque contexte ne recoit que les houppiers de SES parcelles", {
  skip_if_not_installed("sf")
  poly <- function(dx) sf::st_polygon(list(rbind(
    c(dx, 0), c(dx + 1, 0), c(dx + 1, 1), c(dx, 1), c(dx, 0))))
  hp <- sf::st_sf(h_max = c(20, 25, 30),
                  geometry = sf::st_sfc(poly(0), poly(2), poly(10), crs = 4326))
  par <- sf::st_sf(id = "p", geometry = sf::st_sfc(poly(0), crs = 4326))

  out <- nemetonshiny:::.marculus_clip_houppiers(hp, par)
  expect_equal(nrow(out), 1L)
  expect_equal(out$h_max, 20)

  # INTERSECTION et non decoupe : un houppier a cheval garde son contour entier.
  # Le rogner deplacerait son centroide et retrecirait le polygone dans lequel
  # une tige doit tomber - l'estimation raterait justement les arbres de bord.
  chevauche <- sf::st_sf(h_max = 22, geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(0.5, 0), c(1.5, 0), c(1.5, 1), c(0.5, 1), c(0.5, 0)))),
    crs = 4326))
  garde <- nemetonshiny:::.marculus_clip_houppiers(chevauche, par)
  expect_equal(nrow(garde), 1L)
  expect_equal(as.numeric(sf::st_area(garde)), as.numeric(sf::st_area(chevauche)))

  expect_null(nemetonshiny:::.marculus_clip_houppiers(NULL, par))
  expect_null(nemetonshiny:::.marculus_clip_houppiers(hp, NULL))
})

test_that("un CRS sans bloc d'autorite est retamponne avant l'ecriture", {
  # Le MNH de Couchey porte le NOM « EPSG:2154 » sans bloc d'autorite :
  # `st_crs(x)$epsg` y lit NA. Ecrite telle quelle, la couche partirait avec un
  # CRS que le telephone ne sait pas rattacher - et Marculus reprojette tout en
  # WGS84 a la lecture, donc il n'aurait rien a reprojeter DEPUIS.
  skip_if_not_installed("sf")
  g <- sf::st_sfc(sf::st_point(c(900000, 6500000)))
  x <- sf::st_sf(h_max = 20, geometry = g)
  sf::st_crs(x) <- sf::st_crs("EPSG:2154")$wkt   # WKT nu, sans AUTHORITY
  out <- nemetonshiny:::.marculus_to_4326(x)
  expect_equal(sf::st_crs(out)$epsg, 4326L)
})


test_that("le contexte est nomme par sa PARCELLE FORESTIERE, pas par un identifiant", {
  # `ug_20260822203555_001` ne dit rien a un marteleur : sur un telephone, la
  # liste des contextes est plate, et il connait sa parcelle forestiere, pas le
  # rang qu'elle occupe dans une table. Le libelle est deja ecrit par le
  # croisement ONF.
  projet <- list(
    id = "p", metadata = list(name = "Couchey"),
    ugs = data.frame(
      ug_id = c("ug_001", "ug_002"),
      label = c("For\u00eat communale de Couchey \u2014 parcelle 1",
                "For\u00eat communale de Couchey \u2014 parcelle 10"),
      stringsAsFactors = FALSE))

  ctx <- nemetonshiny:::marculus_context_from_action(
    list(id = "a", ug_id = "ug_001", type = "coupe_rase"), projet)
  expect_identical(ctx$nom, "Couchey - parcelle 1 - coupe_rase")
  # Le nom de la foret est retire QUAND il repete celui du projet : sinon le
  # contexte dirait « Couchey » deux fois pour rien.
  expect_false(grepl("Couchey.*Couchey", ctx$nom))

  # Un libelle qui ne reprend pas le nom du projet est garde entier.
  projet$metadata$name <- "Massif Est"
  ctx <- nemetonshiny:::marculus_context_from_action(
    list(id = "a", ug_id = "ug_002", type = "eclaircie"), projet)
  expect_true(grepl("parcelle 10", ctx$nom, fixed = TRUE))
  expect_true(grepl("For\u00eat communale", ctx$nom))
})

test_that("sans libelle, l'identifiant vaut mieux qu'un vide", {
  # Projet ancien dont `ugs` est un simple vecteur, ou groupe que le croisement
  # n'a jamais nomme : un identifiant est pauvre, un milieu vide est pire.
  projet <- list(id = "p", metadata = list(name = "F"), ugs = c("ug_1", "ug_2"))
  ctx <- nemetonshiny:::marculus_context_from_action(
    list(id = "a", ug_id = "ug_1", type = "eclaircie"), projet)
  expect_identical(ctx$nom, "F - ug_1 - eclaircie")

  projet$ugs <- data.frame(ug_id = "ug_1", label = NA_character_,
                           stringsAsFactors = FALSE)
  ctx <- nemetonshiny:::marculus_context_from_action(
    list(id = "a", ug_id = "ug_1", type = "eclaircie"), projet)
  expect_identical(ctx$nom, "F - ug_1 - eclaircie")
})


test_that("les houppiers sont precalcules, pas segmentes au telechargement", {
  # 173 s dans un `downloadHandler` gelent la session. La segmentation a donc
  # quitte l'export pour la fin du calcul des indicateurs, ou l'on est deja
  # dans l'enfant plafonne apres un travail qui se compte en heures.
  expect_true(exists("precompute_houppiers",
                     envir = asNamespace("nemetonshiny"), inherits = FALSE))

  # L'export LIT un cache ; il ne connait plus `segment_houppiers`.
  src <- deparse(body(nemetonshiny:::.marculus_houppiers))
  expect_false(any(grepl("segment_houppiers", src, fixed = TRUE)))
  expect_true(any(grepl("houppiers_cache_path", src, fixed = TRUE)))

  # Et `start_computation()` le declenche.
  f <- testthat::test_path("..", "..", "R", "service_compute.R")
  testthat::skip_if_not(file.exists(f), "sources R absentes")
  code <- readLines(f, warn = FALSE)
  code <- code[!grepl("^\\s*#", code)]
  expect_true(any(grepl("precompute_houppiers", code, fixed = TRUE)))
})

test_that("sans cache, l'export se passe de la couche au lieu d'echouer", {
  # Un projet calcule avant ce mecanisme n'a pas de houppiers. Le GeoPackage
  # reste valide - le telephone se contente de ne pas pre-remplir les hauteurs.
  withr::with_tempdir({
    with_mocked_bindings(
      get_app_options = function() list(project_dir = getwd()),
      {
        dir.create("p1")
        expect_null(nemetonshiny:::.marculus_houppiers("p1"))
      })
  })
})

test_that("un echec de segmentation ne fait pas echouer le precalcul", {
  # Best-effort de bout en bout : un calcul d'indicateurs qui aboutit ne doit
  # pas echouer parce que les houppiers n'ont pas pu etre segmentes. Constate
  # en vrai le 2026-08-23 : le coeur de developpement rendait
  # `st_crs(x) == st_crs(y) is not TRUE`.
  testthat::local_mocked_bindings(
    .project_chm_detail = function(...) list(chemin = "p", chm = "chm.tif", erreur = NULL),
    .chm_mesure = function(...) TRUE,
    .marculus_segment_houppiers = function(...) NULL)
  withr::with_tempdir({
    with_mocked_bindings(
      get_app_options = function() list(project_dir = getwd()),
      {
        dir.create("p1")
        expect_identical(nemetonshiny:::precompute_houppiers("p1"), 0L)
      })
  })
})

test_that("un modele de hauteur sans vegetation n'est pas retenu", {
  skip_if_not_installed("terra")
  # Le projet " Fordead " : ses quatre rasters Open-Canopy sont PLATS - toutes
  # les valeurs entre 0 et 0,20 m - alors que le MNH LiDAR HD du meme cache a
  # une mediane de 20,7 m. La segmentation tournait 142 s pour rendre 0
  # houppier, en silence, a la fin de CHAQUE calcul d'indicateurs.
  plat <- terra::rast(nrows = 60, ncols = 60, xmin = 0, xmax = 60,
                      ymin = 0, ymax = 60, crs = "EPSG:2154")
  terra::values(plat) <- runif(terra::ncell(plat), 0, 0.2)
  expect_false(nemetonshiny:::.chm_exploitable(plat))

  boise <- plat
  terra::values(boise) <- runif(terra::ncell(boise), 0, 25)
  expect_true(nemetonshiny:::.chm_exploitable(boise))

  # Un raster entierement NA n'est pas un modele de hauteur non plus.
  vide <- plat
  terra::values(vide) <- NA_real_
  expect_false(nemetonshiny:::.chm_exploitable(vide))

  # Ce qui n'est pas un raster ne l'est pas davantage.
  expect_false(nemetonshiny:::.chm_exploitable(NULL))
})

test_that("la segmentation garde son emprise et son budget de cellules", {
  # De v0.140.0 a v0.140.1 l'appel etait bride par un `max_cells` force a 5e6,
  # qui coutait la resolution (0,50 m travaille a 2 m). Il ne doit pas revenir.
  # L'emprise est de nouveau confiee au cœur (>= 0.199.2), qui garde entiers
  # les houppiers a cheval ; le contournement de v0.144.1 (processus `callr`
  # neuf + filtrage cote app) est retire.
  f <- testthat::test_path("..", "..", "R", "service_marculus.R")
  testthat::skip_if_not(file.exists(f), "sources R absentes")
  code <- readLines(f, warn = FALSE)
  code <- code[!grepl("^\\s*#", code)]

  expect_false(any(grepl("MARCULUS_HOUPPIER_MAX_CELLS", code, fixed = TRUE)))
  expect_true(any(grepl(".marculus_aoi(projet)", code, fixed = TRUE)))
  expect_true(any(grepl("segment_houppiers(chm, aoi = aoi)", code, fixed = TRUE)))
  expect_false(any(grepl("callr::r(", code, fixed = TRUE)))
  expect_false(any(grepl(".houppiers_dans_emprise", code, fixed = TRUE)))
})


# ---- Repli desserte sur le cache Accessibilite -------------------------

# Un projet peut porter sa desserte SANS avoir jamais ouvert l'onglet Desserte :
# l'onglet Accessibilite acquiert la meme BD TOPO et la range dans son propre
# cache. La lire ailleurs faisait partir la table `desserte` vide sur le
# telephone alors que le reseau existait sur le disque.

# Ecrit un projet minimal et renvoie son identifiant.
.projet_marculus_test <- function(racine) {
  poly <- sf::st_polygon(list(rbind(
    c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0))))
  parcels <- sf::st_sf(
    id = "p1", section = "A", numero = "1", commune = "1",
    contenance = 1e4, geometry = sf::st_sfc(poly, crs = 4326))
  nemetonshiny:::create_project(name = "Repli", parcels = parcels)$id
}

# Une desserte de deux troncons, ecrite dans le CRS reel du cache (Lambert-93)
# pour que la reprojection soit exercee et pas seulement supposee.
.ecrire_desserte_gpkg <- function(gpkg, layer, n = 2L) {
  dir.create(dirname(gpkg), recursive = TRUE, showWarnings = FALSE)
  lignes <- lapply(seq_len(n), function(i) {
    sf::st_linestring(rbind(c(850000 + i * 10, 6900000),
                            c(850000 + i * 10, 6900100)))
  })
  d <- sf::st_sf(classe = rep("route", n), largeur = rep(4, n),
                 geometry = sf::st_sfc(lignes, crs = 2154))
  sf::st_write(d, gpkg, layer = layer, quiet = TRUE, delete_dsn = TRUE)
}

test_that("sans onglet Desserte, la desserte de l'Accessibilite prend le relais", {
  skip_if_not_installed("sf")

  withr::with_tempdir({
    racine <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = racine),
      {
        pid <- .projet_marculus_test(racine)
        chemin <- nemetonshiny:::get_project_path(pid)

        # Avant : rien nulle part. C'est l'etat qui produisait la couche vide.
        expect_null(nemetonshiny:::.marculus_desserte(pid))

        .ecrire_desserte_gpkg(
          file.path(chemin, "cache", "accessibility", "accessibilite.gpkg"),
          "desserte")

        d <- nemetonshiny:::.marculus_desserte(pid)
        expect_s3_class(d, "sf")
        expect_equal(nrow(d), 2L)
        # Acquise du terrain, pas dessinee par le moteur.
        expect_equal(unique(d$type), "existante")
        # Marculus lit du 4326 ; le cache Accessibilite est en 2154.
        expect_equal(sf::st_crs(d)$epsg, 4326L)
        # La couche n'a pas de colonne `nom` : la sienne doit rester une vraie
        # colonne NA, pas faire echouer la lecture.
        expect_true(all(is.na(d$nom)))
      })
  })
})

test_that("le repli ne s'applique pas quand l'onglet Desserte a tourne", {
  skip_if_not_installed("sf")

  withr::with_tempdir({
    racine <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = racine),
      {
        pid <- .projet_marculus_test(racine)
        chemin <- nemetonshiny:::get_project_path(pid)

        .ecrire_desserte_gpkg(
          file.path(chemin, "cache", "desserte", "desserte.gpkg"),
          "desserte_existante", n = 3L)
        .ecrire_desserte_gpkg(
          file.path(chemin, "cache", "accessibility", "accessibilite.gpkg"),
          "desserte", n = 2L)

        d <- nemetonshiny:::.marculus_desserte(pid)
        # 3 et non 5 : les deux caches redisent la meme BD TOPO, celui de
        # l'onglet Desserte en plus corrige. Les cumuler doublerait le reseau.
        expect_equal(nrow(d), 3L)
      })
  })
})

test_that("le repli fait exister la table desserte dans le GeoPackage exporte", {
  skip_if_not_installed("sf")
  skip_if_not_installed("jsonlite")

  withr::with_tempdir({
    racine <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = racine),
      {
        pid <- .projet_marculus_test(racine)
        chemin <- nemetonshiny:::get_project_path(pid)

        jsonlite::write_json(list(
          version = 1L, project_id = pid, horizon_annees = 20L,
          actions = list(
            list(id = "a1", ug_id = "ug_1", type = "eclaircie",
                 annee_cible = 2028L, priorite = "haute", statut = "validee")),
          audit = list()),
          file.path(chemin, "data", "action_plan.json"), auto_unbox = TRUE)

        .ecrire_desserte_gpkg(
          file.path(chemin, "cache", "accessibility", "accessibilite.gpkg"),
          "desserte")

        z <- file.path(racine, "repli.zip")
        res <- nemetonshiny:::marculus_export_bundle(pid, z)
        expect_true(res$has_desserte)

        d <- file.path(racine, "ouvert")
        dir.create(d)
        utils::unzip(z, exdir = d)
        gp <- list.files(d, pattern = "[.]gpkg$", full.names = TRUE)
        expect_length(gp, 1L)
        # LE symptome : la table etait absente, donc vide sur le telephone.
        expect_true("desserte" %in% sf::st_layers(gp)$name)
        expect_equal(nrow(sf::st_read(gp, layer = "desserte", quiet = TRUE)), 2L)
      })
  })
})


test_that(".project_chm passe le garde de contenu au cœur, et ne sonde plus rien", {
  # v0.143.7 - `nemeton` >= 0.193.0 prend le predicat en argument `validate` :
  # un candidat refuse est SAUTE et la recherche continue a la source suivante.
  # C'est ce qui autorise a retirer d'ici la boucle en dur sur
  # `cache/layers/opencanopy/` - le repli inter-sources n'est plus perdu, il est
  # rendu au cœur, qui balaie ses six candidats au lieu de nos trois noms.
  vu <- new.env(parent = emptyenv())
  testthat::local_mocked_bindings(
    resolve_project_chm = function(project_path, validate = NULL, ...) {
      vu$validate <- validate
      NULL
    },
    .package = "nemeton")
  testthat::local_mocked_bindings(get_project_path = function(...) "/tmp/projet")

  expect_null(nemetonshiny:::.project_chm("projet"))
  # C'est bien NOTRE predicat qui part au coeur : le garde de contenu, plus
  # le refus des cartes tirees de l'ortho (mission 364).
  testthat::local_mocked_bindings(.chm_est_ortho = function(r) identical(r, "ortho"),
                                  .chm_exploitable = function(r) r != "plat")
  expect_true(vu$validate("lidar"))
  expect_false(vu$validate("ortho"))
  expect_false(vu$validate("plat"))
})

test_that(".project_chm ne rattrape plus un Open-Canopy que le cœur a ecarte", {
  skip_if_not_installed("terra")
  # Le contre-test de la boucle retiree : un `chm_predicted_0_2m.tif`
  # parfaitement exploitable existe sur le disque, et le cœur rend `NULL`.
  # Avant v0.143.7 la boucle en dur l'aurait trouve ; desormais le verdict du
  # cœur est le seul. Sans ce test, supprimer la boucle ne serait verifie par
  # rien (verifie par mutation : le test echoue si on la remet).
  dir <- withr::local_tempdir()
  cache <- file.path(dir, "cache", "layers", "opencanopy")
  dir.create(cache, recursive = TRUE)
  r <- terra::rast(nrows = 20, ncols = 20, xmin = 0, xmax = 20,
                   ymin = 0, ymax = 20, crs = "EPSG:2154")
  terra::values(r) <- runif(terra::ncell(r), 10, 25)
  terra::writeRaster(r, file.path(cache, "chm_predicted_0_2m.tif"))

  testthat::local_mocked_bindings(
    resolve_project_chm = function(...) NULL, .package = "nemeton")
  testthat::local_mocked_bindings(get_project_path = function(...) dir)

  expect_null(nemetonshiny:::.project_chm("projet"))
})

test_that(".chm_exploitable ne leve jamais - le cœur s'arreterait sur le candidat", {
  skip_if_not_installed("terra")
  # Une erreur levee dans `validate` remonte au cœur et arrete la resolution
  # sur ce candidat, au lieu de passer au suivant : exactement ce que
  # l'argument sert a eviter. Deux formes d'echec, la seconde etant celle que
  # l'ancienne ecriture ratait - `spatSample()` peut rendre un data.frame SANS
  # COLONNE, sur lequel `v[[1]]` levait « subscript out of bounds ».
  r <- terra::rast(nrows = 4, ncols = 4)
  terra::values(r) <- 1

  testthat::local_mocked_bindings(
    spatSample = function(...) stop("GDAL a rendu la main"),
    .package = "terra")
  expect_true(nemetonshiny:::.chm_exploitable(r))
})

test_that(".chm_exploitable survit a un echantillon sans colonne", {
  skip_if_not_installed("terra")
  r <- terra::rast(nrows = 4, ncols = 4)
  terra::values(r) <- 1
  testthat::local_mocked_bindings(
    spatSample = function(...) data.frame(), .package = "terra")
  # Dans le doute on GARDE le candidat : un faux positif coute deux minutes de
  # segmentation, un faux negatif coute la source. Mais ce `TRUE` ne delegue
  # plus rien - le cœur ne tranche plus apres nous, il accepte.
  expect_true(nemetonshiny:::.chm_exploitable(r))
})


# ---- Verdict « CHM suspect » du cœur (2026-09-18) --------------------
#
# Le cœur (>= 0.191.1) estampille `attr(x, "chm_suspect")` : « ce modele de
# hauteur est vraisemblablement une prediction ratee se faisant passer pour
# une coupe rase ». Il le disait dans le vide - rien cote app ne le lisait.

test_that(".persist_chm_verdict ecrit le verdict dans les metadonnees", {
  vu <- NULL
  testthat::with_mocked_bindings(
    update_project_metadata = function(project_id, updates, ...) {
      vu <<- updates; TRUE
    },
    {
      hp <- structure(list(), chm_verdict = list(
        suspect = TRUE, chm_max = 0.2, frac_low = 0.98))
      expect_true(nemetonshiny:::.persist_chm_verdict("p1", hp))
      expect_true(vu$chm_suspect)
      expect_equal(vu$chm_suspect_max, 0.2)
      expect_equal(vu$chm_suspect_frac, 0.98)
    }
  )
})


test_that("un CHM sain persiste un verdict NEGATIF, pas rien", {
  # Ecrire FALSE compte autant qu'ecrire TRUE : sans cela, un projet
  # anciennement suspect garderait son bandeau apres correction du CHM.
  vu <- NULL
  testthat::with_mocked_bindings(
    update_project_metadata = function(project_id, updates, ...) {
      vu <<- updates; TRUE
    },
    {
      hp <- structure(list(), chm_verdict = list(
        suspect = FALSE, chm_max = NULL, frac_low = NULL))
      nemetonshiny:::.persist_chm_verdict("p1", hp)
      expect_false(vu$chm_suspect)
      expect_null(vu$chm_suspect_max)
    }
  )
})


test_that("le cas VIDE porte quand meme son verdict", {
  # Zero houppier ET CHM suspect : c'est la combinaison qui doit remonter.
  # Avant, elle disparaissait dans un NULL muet - or c'est le cas vide qui a
  # le plus besoin de porter le diagnostic.
  vu <- NULL
  testthat::with_mocked_bindings(
    update_project_metadata = function(project_id, updates, ...) {
      vu <<- updates; TRUE
    },
    {
      hp <- structure(list(), class = "chm_suspect_vide",
                      verdict = list(suspect = TRUE, chm_max = 0.19,
                                     frac_low = 1))
      expect_true(nemetonshiny:::.persist_chm_verdict("p1", hp))
      expect_true(vu$chm_suspect)
      expect_equal(vu$chm_suspect_max, 0.19)
    }
  )
})


test_that(".persist_chm_verdict ne fait rien sans verdict, et ne leve pas", {
  appele <- FALSE
  testthat::with_mocked_bindings(
    update_project_metadata = function(...) { appele <<- TRUE; TRUE },
    {
      expect_false(nemetonshiny:::.persist_chm_verdict("p1", NULL))
      expect_false(nemetonshiny:::.persist_chm_verdict("p1", list()))
      expect_false(appele)
    }
  )
})


test_that("une ecriture de metadonnees en echec n'interrompt pas le calcul", {
  # Un calcul d'indicateurs ne doit pas mourir parce que son verdict n'a pas
  # pu s'ecrire.
  testthat::with_mocked_bindings(
    update_project_metadata = function(...) stop("disque plein"),
    {
      hp <- structure(list(), chm_verdict = list(suspect = TRUE,
                                                 chm_max = 0.2, frac_low = 1))
      expect_warning(
        res <- nemetonshiny:::.persist_chm_verdict("p1", hp),
        "non persiste")
      expect_false(res)
    }
  )
})


test_that("les deux cles i18n du bandeau existent en FR et EN", {
  for (lg in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lg)
    expect_true(i18n$has("chm_suspect_avertissement"))
    expect_true(i18n$has("chm_suspect_hauteur_max"))
    # Le format porte bien un %f : sans lui, sprintf rendrait le litteral.
    expect_match(i18n$t("chm_suspect_hauteur_max"), "%.2f", fixed = TRUE)
  }
})


# ---- Houppiers : emprise invalide et repli sans emprise (v0.144.x) -------

test_that("une parcelle au contour croise donne quand meme une emprise", {
  # « Reconfort » : un contour qui se recoupe faisait echouer l'union en WGS84
  # (s2 : « Edge 0 crosses edge 3 ») et l'emprise revenait NULL, en silence.
  noeud <- sf::st_polygon(list(rbind(
    c(2.00, 47.90), c(2.01, 47.91), c(2.01, 47.90), c(2.00, 47.91),
    c(2.00, 47.90))))
  carre <- sf::st_polygon(list(rbind(
    c(2.02, 47.90), c(2.03, 47.90), c(2.03, 47.91), c(2.02, 47.91),
    c(2.02, 47.90))))
  ten <- sf::st_sf(id = 1:2, geometry = sf::st_sfc(noeud, carre, crs = 4326))
  expect_false(all(sf::st_is_valid(ten)))

  aoi <- nemetonshiny:::.marculus_aoi(list(tenements = ten))
  expect_s3_class(aoi, "sf")
  expect_equal(sf::st_crs(aoi)$epsg, 2154L)
  expect_true(all(sf::st_is_valid(aoi)))
})

test_that("le cœur recoit l'emprise, dans le processus", {
  recu <- "non appele"
  hp <- sf::st_sf(h_max = 20, geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0)))),
    crs = 2154))
  testthat::local_mocked_bindings(
    segment_houppiers = function(chm, aoi = NULL, ...) {
      recu <<- aoi
      hp
    },
    .package = "nemeton"
  )
  out <- nemetonshiny:::.marculus_segment_houppiers("chm", aoi = "emprise")
  expect_equal(recu, "emprise")
  expect_equal(out$h_max, 20)
})


# ---- Performance de l'export (v0.144.2.9001) ---------------------------

test_that("les houppiers sont repartis entre chantiers en une passe", {
  # Carres de ~100 m autour d'Orleans, en WGS84 comme le cache.
  carre <- function(x0, y0, d = 0.001) sf::st_polygon(list(rbind(
    c(x0, y0), c(x0 + d, y0), c(x0 + d, y0 + d), c(x0, y0 + d), c(x0, y0))))
  hp <- sf::st_sf(h_max = c(20, 25, 30), geometry = sf::st_sfc(
    carre(1.9000, 47.9000),              # dans A
    carre(1.9105, 47.9000),              # a cheval sur B, garde entier
    carre(1.9500, 47.9500),              # nulle part
    crs = 4326))
  zone_a <- sf::st_sf(id = "a", geometry = sf::st_sfc(carre(1.899, 47.899, 0.003), crs = 4326))
  zone_b <- sf::st_sf(id = "b", geometry = sf::st_sfc(carre(1.911, 47.899, 0.003), crs = 4326))

  out <- nemetonshiny:::.marculus_houppiers_par_zone(hp, list(zone_a, zone_b, NULL))
  expect_length(out, 3L)
  expect_equal(out[[1]]$h_max, 20)
  expect_equal(out[[2]]$h_max, 25)
  expect_null(out[[3]])
  # Rendus dans le CRS du cache, geometrie entiere.
  expect_equal(sf::st_crs(out[[2]])$epsg, 4326L)
  expect_equal(as.numeric(sf::st_area(out[[2]])),
               as.numeric(sf::st_area(hp[2, ])), tolerance = 1e-6)

  expect_equal(nemetonshiny:::.marculus_houppiers_par_zone(NULL, list(zone_a)),
               list(NULL))
})

test_that("le lot filtre une fois et ne refiltre pas par chantier", {
  f <- testthat::test_path("..", "..", "R", "service_marculus.R")
  testthat::skip_if_not(file.exists(f), "sources R absentes")
  code <- readLines(f, warn = FALSE)
  code <- code[!grepl("^\\s*#", code)]
  expect_true(any(grepl("hp_par_action <- .marculus_houppiers_par_zone(",
                        code, fixed = TRUE)))
  expect_true(any(grepl("houppiers_filtres = TRUE", code, fixed = TRUE)))
  # Ecritures sans synchronisation disque, et zip au niveau par defaut.
  expect_equal(sum(grepl("config_options = MARCULUS_GPKG_CONFIG", code,
                         fixed = TRUE)), 3L)
  expect_true(any(grepl('flags = "-j6Xq"', code, fixed = TRUE)))
})

test_that("un GeoPackage deja filtre n'est pas refiltre", {
  poly <- sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0))))
  par <- sf::st_sf(proprietaire = "x", geometry = sf::st_sfc(poly, crs = 4326))
  hp  <- sf::st_sf(h_max = 20, geometry = sf::st_sfc(poly, crs = 4326))
  appels <- 0L
  testthat::local_mocked_bindings(
    .marculus_parcelles = function(project, ug_id) par,
    .marculus_clip_houppiers = function(...) { appels <<- appels + 1L; NULL }
  )
  f <- withr::local_tempfile(fileext = ".gpkg")
  nemetonshiny:::marculus_write_action_gpkg(list(), list(ug_id = "u"), f,
                                            houppiers = hp,
                                            houppiers_filtres = TRUE)
  expect_equal(appels, 0L)
  expect_true("houppier" %in% sf::st_layers(f)$name)
})

test_that("la date de martelage est l'annee REELLE de l'action, pas son decalage", {
  # `annee_cible` est un decalage depuis l'annee en cours. L'export en faisait
  # une annee civile : Marculus recevait des martelages en l'an 3.
  a <- list(id = "act_1", ug_id = "ug_1", type = "eclaircie",
            annee_cible = 3L, statut = "proposee")
  ctx <- nemetonshiny:::marculus_context_from_action(
    a, list(metadata = list(name = "P")), essences = character(0))
  annee <- as.integer(format(as.POSIXct(ctx$dateMartelage / 1000,
                                        origin = "1970-01-01", tz = "UTC"), "%Y"))
  expect_equal(annee, as.integer(format(Sys.Date(), "%Y")) + 3L)

  expect_equal(nemetonshiny:::.marculus_annee_civile(2L, base = 2026L), 2028L)
  expect_equal(nemetonshiny:::.marculus_annee_civile(2030L, base = 2026L), 2030L)
  expect_true(is.na(nemetonshiny:::.marculus_annee_civile(NULL)))
})

test_that("deux chantiers identiques ne partagent plus leur nom ni leur fichier", {
  # « Reconfort » : deux eclaircies sur trois UGF, 20 contextes pour 17 noms
  # de fichier - le second GeoPackage ecrasait le premier.
  f <- nemetonshiny:::.marculus_suffixes_doublons
  expect_equal(f(c("A", "B", "A"), c(2027L, 2028L, 2032L)),
               c("(2027)", "", "(2032)"))
  expect_equal(f(c("C", "C"), c(2030L, 2030L)), c("(2030 #1)", "(2030 #2)"))
  expect_equal(f(c("A", "B"), c(NA, NA)), c("", ""))

  a <- list(id = "x", ug_id = "ug_1", type = "eclaircie", statut = "proposee")
  ctx <- nemetonshiny:::marculus_context_from_action(
    a, list(metadata = list(name = "P")), suffixe = "(2039)")
  expect_match(ctx$nom, "eclaircie \\(2039\\)$")
})

test_that("les essences exportees portent les couleurs BD Foret V2 de Marculus", {
  hex <- function(x) sprintf("#%06X", bitwAnd(x, 0xFFFFFF))
  e <- c("Hêtre", "Chêne sessile", "Chêne pédonculé",
         "Sapin pectiné", "Épicéa commun", "Douglas",
         "Pin sylvestre", "Frêne", "Érable sycomore", "Charme",
         "Essence inconnue")
  c <- nemetonshiny:::.marculus_couleurs_essences(e)
  f <- hex(c$fond)
  # Couleurs du referentiel (Referentiels.kt de Marculus).
  expect_equal(f[1:2], c("#5061B8", "#2A7FA6"))
  expect_equal(f[4:7], c("#94304D", "#C2502F", "#B23B39", "#D07A2E"))
  # Deux chenes : deux colonnes distinctes, mais toutes deux du registre bleu.
  expect_false(f[3] == f[2])
  expect_true(grepl("^#[0-9A-F]{6}$", f[3]))
  # Aucune colonne en double sur la feuille.
  expect_equal(length(unique(f)), length(f))
  # ARGB signe opaque, comme Color.toArgb() : alpha 0xFF => entier negatif.
  expect_true(all(c$fond < 0L))
  expect_true(all(c$texte %in% c(-1L, -16777216L)))
  # Texte lisible : contraste WCAG d'au moins 4,5:1 sur chaque fond.
  rgb <- grDevices::col2rgb(f) / 255
  lin <- ifelse(rgb <= 0.03928, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
  L <- colSums(lin * c(0.2126, 0.7152, 0.0722))
  ctr <- ifelse(c$texte == -1L, 1.05 / (L + 0.05), (L + 0.05) / 0.05)
  expect_true(all(ctr >= 4.5))
})

test_that("le champ essences porte une couleur par colonne, plus un blanc uniforme", {
  e <- nemetonshiny:::.marculus_encode_essences(c("Hêtre", "Douglas"))
  champs <- strsplit(strsplit(e, "\u001e", fixed = TRUE)[[1]], "\u001f", fixed = TRUE)
  expect_equal(vapply(champs, `[`, "", 1), c("Hêtre", "Douglas"))
  expect_false(identical(champs[[1]][2], champs[[2]][2]))
  expect_false(any(vapply(champs, `[`, "", 2) == "-1"))
})

test_that("les contextes partent au diametre, classes 20 a 90 par pas de 5", {
  # Memes valeurs par defaut qu'un contexte cree sur le telephone
  # (CreationContexteScreen.kt) ; la circonference 20-200 etait a corriger.
  a <- list(id = "a1", ug_id = "ug_1", type = "eclaircie", annee_cible = 2L,
            statut = "proposee")
  ctx <- nemetonshiny:::marculus_context_from_action(
    a, list(metadata = list(name = "P")))
  expect_identical(ctx$mode, "DIAMETRE")
  expect_identical(c(ctx$classeMin, ctx$classeMax, ctx$classePas), c(20L, 90L, 5L))
})


# ---- Houppiers : chaque sortie laisse une trace (brief 2026-08-25 §2) ----

.houppiers_trace <- function(code) {
  withr::with_tempdir({
    with_mocked_bindings(
      get_app_options = function() list(project_dir = getwd()),
      {
        dir.create("p1")
        jsonlite::write_json(list(name = "P1"), "p1/metadata.json",
                             auto_unbox = TRUE)
        n <- suppressWarnings(nemetonshiny:::precompute_houppiers("p1"))
        list(n = n, trace = jsonlite::read_json("p1/metadata.json")$houppiers)
      })
  })
}

test_that("houppiers : sans CHM, la trace le dit", {
  testthat::local_mocked_bindings(.project_chm_detail = function(...) list(chemin = "p", chm = NULL, erreur = NULL))
  out <- .houppiers_trace()
  expect_identical(out$n, 0L)
  expect_equal(out$trace$statut, "sans_chm")
  expect_equal(out$trace$nombre, 0L)
})

test_that("houppiers : une segmentation vide n'est pas une erreur", {
  testthat::local_mocked_bindings(
    .project_chm_detail = function(...) list(chemin = "p", chm = "chm.tif", erreur = NULL),
    .chm_mesure = function(...) TRUE,
    .marculus_segment_houppiers = function(...) NULL)
  expect_equal(.houppiers_trace()$trace$statut, "vide")
})

test_that("houppiers : une erreur de segmentation est consignee avec son message", {
  testthat::local_mocked_bindings(
    .project_chm_detail = function(...) list(chemin = "p", chm = "chm.tif", erreur = NULL),
    .chm_mesure = function(...) TRUE,
    .marculus_segment_houppiers = function(...) {
      structure(list(), class = "houppiers_erreur",
                message = "st_crs(x) == st_crs(y) is not TRUE")
    })
  out <- .houppiers_trace()
  expect_identical(out$n, 0L)
  expect_equal(out$trace$statut, "echec_segmentation")
  expect_match(out$trace$detail, "st_crs")
})

test_that("houppiers : un succes consigne le nombre ecrit", {
  hp <- sf::st_sf(h_max = c(20, 25), geometry = sf::st_sfc(
    sf::st_point(c(1.9, 47.9)), sf::st_point(c(1.91, 47.9)), crs = 4326))
  testthat::local_mocked_bindings(
    .project_chm_detail = function(...) list(chemin = "p", chm = "chm.tif", erreur = NULL),
    .chm_mesure = function(...) TRUE,
    .marculus_segment_houppiers = function(...) hp)
  out <- .houppiers_trace()
  expect_identical(out$n, 2L)
  expect_equal(out$trace$statut, "ok")
  expect_equal(out$trace$nombre, 2L)
})

test_that("la segmentation distingue l'erreur du resultat vide", {
  testthat::local_mocked_bindings(
    segment_houppiers = function(...) stop("lidR a refuse le raster"),
    .package = "nemeton")
  out <- suppressWarnings(nemetonshiny:::.marculus_segment_houppiers("chm"))
  expect_s3_class(out, "houppiers_erreur")
  expect_match(attr(out, "message"), "lidR")
})


# ---- Message de fin d'export : ce que le lot ne porte pas ---------------

test_that("export : couches manquantes et dates d'annee cible sont annoncees", {
  i18n <- nemetonshiny:::get_i18n("fr")
  res <- list(n_contexts = 3L, n_gpkg = 3L, n_essences = 12L,
              has_desserte = FALSE, n_houppiers = 0L,
              houppiers_statut = "sans_chm", n_date_annee = 2L)
  n <- nemetonshiny:::.marculus_export_notice(res, i18n)
  expect_equal(n$type, "warning")
  expect_match(n$message, sprintf(i18n$t("marculus_export_sans_houppiers"),
                                  i18n$t("houppier_sans_chm")), fixed = TRUE)
  expect_match(n$message, i18n$t("marculus_export_sans_desserte"), fixed = TRUE)
  expect_match(n$message, sprintf(i18n$t("marculus_export_date_annee"), 2L),
               fixed = TRUE)

  # Projet calcule avant la trace : on dit de relancer le calcul.
  res$houppiers_statut <- NA_character_
  expect_match(nemetonshiny:::.marculus_export_notice(res, i18n)$message,
               i18n$t("houppier_non_calcule"), fixed = TRUE)

  # Lot complet, dates toutes saisies : le message habituel, sans reserve.
  res <- list(n_contexts = 1L, n_gpkg = 1L, n_essences = 12L,
              has_desserte = TRUE, n_houppiers = 500L,
              houppiers_statut = "ok", n_date_annee = 0L)
  n <- nemetonshiny:::.marculus_export_notice(res, i18n)
  expect_equal(n$type, "message")
  expect_equal(n$message, sprintf(i18n$t("marculus_export_ok_fmt"), 1L, 1L, 12L))
})

test_that("une date revenue du terrain n'est pas comptee comme annee cible", {
  expect_true(nemetonshiny:::.marculus_date_depuis_annee(
    list(annee_cible = 2L)))
  expect_false(nemetonshiny:::.marculus_date_depuis_annee(
    list(annee_cible = 2L, date_martelage = "2026-11-14")))
  expect_false(nemetonshiny:::.marculus_date_depuis_annee(
    list(annee_cible = NA)))
})

test_that(".marculus_nom_fichier rend un nom de fichier sur (audit 1.0)", {
  f <- nemetonshiny:::.marculus_nom_fichier
  expect_identical(f("Forêt / Dabo : lot 2", "pid"), "Foret_Dabo_lot_2")
  expect_identical(f("///", "pid"), "pid")
  expect_identical(f(NULL, "pid"), "pid")
  expect_identical(f("../../etc", "pid"), "etc")
})


# ---- Choix a l'export (mission 070) ---------------------------------------

.plan_choix <- function() {
  mk <- function(id, annee, statut, type = "eclaircie")
    list(id = id, ug_id = "ug_1", type = type, annee_cible = annee,
         priorite = "haute", statut = statut)
  list(annee_base = 2026L, actions = list(
    mk("a2025_faite", 2025L, "realisee"),
    mk("a2026_afaire", 2026L, "validee"),
    mk("a2026_faite", 2026L, "realisee"),
    mk("a2027_afaire", 2027L, "proposee"),
    mk("a2027_abandon", 2027L, "abandonnee"),
    mk("plantation", 2027L, "proposee", type = "plantation")))
}

test_that("la presélection coche l'annee en cours et les suivantes non faites", {
  ids <- nemetonshiny:::marculus_selection_defaut(
    .plan_choix(), aujourd_hui = as.Date("2026-06-15"))
  expect_identical(ids, c("a2026_afaire", "a2027_afaire"))
})

test_that("la presélection suit la date injectee et lit les decalages", {
  plan <- .plan_choix()
  expect_identical(
    nemetonshiny:::marculus_selection_defaut(plan, aujourd_hui = as.Date("2027-01-02")),
    "a2027_afaire")
  # annee_cible est un decalage depuis annee_base quand il est petit
  plan2 <- list(annee_base = 2026L, actions = list(
    list(id = "x", ug_id = "u", type = "eclaircie", annee_cible = 1L, statut = "validee"),
    list(id = "y", ug_id = "u", type = "eclaircie", annee_cible = 0L, statut = "validee")))
  expect_identical(
    nemetonshiny:::marculus_selection_defaut(plan2, aujourd_hui = as.Date("2027-03-01")),
    "x")
  expect_identical(nemetonshiny:::marculus_selection_defaut(list()), character(0))
})

test_that("les lignes du dialogue ne portent que les actions eligibles", {
  l <- nemetonshiny:::marculus_choix_lignes(.plan_choix(), NULL)
  expect_identical(nrow(l), 5L)
  expect_identical(l$annee[1:2], c(2025L, 2026L))
  expect_false("plantation" %in% l$id)
})

test_that("le filtre garde l'ordre du plan et NULL ne filtre pas", {
  el <- nemetonshiny:::marculus_eligible_actions(.plan_choix())
  f <- nemetonshiny:::marculus_filtrer_actions(el, c("a2027_afaire", "a2026_afaire"))
  expect_identical(vapply(f, function(a) a$id, ""), c("a2026_afaire", "a2027_afaire"))
  expect_length(nemetonshiny:::marculus_filtrer_actions(el, NULL), 5L)
  expect_length(nemetonshiny:::marculus_filtrer_actions(el, character(0)), 0L)
})

test_that("le bundle choisi n'exporte que les actions cochees", {
  skip_if_not_installed("sf")
  poly <- function(dx) sf::st_polygon(list(rbind(
    c(dx, 0), c(dx + 1, 0), c(dx + 1, 1), c(dx, 1), c(dx, 0))))
  withr::with_tempdir({
    racine <- getwd()
    with_mocked_bindings(
      get_app_options = function() list(project_dir = racine),
      {
        parcels <- sf::st_sf(
          id = "p1", section = "A", numero = "1", commune = "1",
          contenance = 1e4, geometry = sf::st_sfc(poly(0), crs = 4326))
        pid <- nemetonshiny:::create_project(name = "Lot", parcels = parcels)$id
        chemin <- nemetonshiny:::get_project_path(pid)
        jsonlite::write_json(list(
          version = 1L, project_id = pid, horizon_annees = 20L,
          actions = list(
            list(id = "a1", ug_id = "ug_1", type = "eclaircie",
                 annee_cible = 2028L, priorite = "haute", statut = "validee"),
            list(id = "a2", ug_id = "ug_1", type = "coupe_rase",
                 annee_cible = 2030L, priorite = "basse", statut = "proposee")),
          audit = list()),
          file.path(chemin, "data", "action_plan.json"), auto_unbox = TRUE)
        z <- file.path(racine, "choix.zip")
        res <- nemetonshiny:::marculus_export_bundle_choix(
          pid, z, ids_actions = "a2")
        expect_equal(res$n_contexts, 1L)
        d <- file.path(racine, "ouvert")
        dir.create(d)
        utils::unzip(z, exdir = d)
        ms <- list.files(d, pattern = "[.]marsync$", full.names = TRUE)
        j <- jsonlite::fromJSON(ms, simplifyVector = FALSE)
        expect_length(j$contextes, 1L)
        expect_length(list.files(d, pattern = "[.]gpkg$"), 1L)
        # rien de coche : rien n'est construit
        res0 <- nemetonshiny:::marculus_export_bundle_choix(
          pid, file.path(racine, "zero.zip"), ids_actions = character(0))
        expect_equal(res0$n_contexts, 0L)
      })
  })
})


test_that("houppiers : une erreur du coeur donne erreur_chm, pas sans_chm (mission 086)", {
  cond <- structure(class = c("nemeton_mosaique_srs", "error", "condition"),
                    list(message = "mosaique en deux SRS", call = NULL))
  testthat::local_mocked_bindings(
    resolve_project_chm = function(...) stop(cond), .package = "nemeton")
  out <- .houppiers_trace()
  expect_equal(out$trace$statut, "erreur_chm")
  expect_match(out$trace$detail, "nemeton_mosaique_srs")
  expect_match(out$trace$detail, "mosaique en deux SRS")
})

test_that("houppiers : .project_chm avertit avec le message du coeur, sans dire 'pas de LiDAR HD'", {
  cond <- structure(class = c("nemeton_mosaique_srs", "error", "condition"),
                    list(message = "mosaique en deux SRS", call = NULL))
  testthat::local_mocked_bindings(
    resolve_project_chm = function(...) stop(cond), .package = "nemeton")
  testthat::local_mocked_bindings(get_project_path = function(...) "p")
  msgs <- character()
  res <- withCallingHandlers(
    nemetonshiny:::.project_chm("x"),
    warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    },
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
  expect_null(res)
  txt <- paste(msgs, collapse = " ")
  expect_match(txt, "mosaique en deux SRS")
  expect_match(txt, "nemeton_mosaique_srs")
  expect_no_match(txt, "pas de LiDAR HD")
})

test_that("houppiers : un NULL du coeur garde le message 'pas de LiDAR HD' et sans_chm", {
  testthat::local_mocked_bindings(
    resolve_project_chm = function(...) NULL, .package = "nemeton")
  testthat::local_mocked_bindings(get_project_path = function(...) "p")
  msgs <- character()
  res <- withCallingHandlers(
    nemetonshiny:::.project_chm("x"),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
  expect_null(res)
  expect_match(paste(msgs, collapse = " "), "pas de LiDAR HD")
})

test_that("houppiers : un NULL du coeur laisse le statut sans_chm (mission 086)", {
  testthat::local_mocked_bindings(
    resolve_project_chm = function(...) NULL, .package = "nemeton")
  expect_equal(.houppiers_trace()$trace$statut, "sans_chm")
})
