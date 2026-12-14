test_that(".p3d_rayon_decoupe ajoute la marge et refuse un rayon invalide", {
  expect_equal(.p3d_rayon_decoupe(15), 25)
  expect_equal(.p3d_rayon_decoupe(15, marge = 5), 20)
  expect_error(.p3d_rayon_decoupe(NA), "invalide")
  expect_error(.p3d_rayon_decoupe(-1), "invalide")
})

test_that(".p3d_dalles_couvrant choisit les dalles LiDAR HD touchees", {
  d <- withr::local_tempdir()
  noms <- c("LHD_FXX_0849_6690_PTS_LAMB93_IGN69.copc.laz",
            "LHD_FXX_0850_6690_PTS_LAMB93_IGN69.copc.laz",
            "LHD_FXX_0849_6691_PTS_LAMB93_IGN69.copc.laz")
  file.create(file.path(d, noms))
  # (849659, 6689238) : dalle x 849-850 km, y 6689-6690 km => nom 0849_6690
  r <- .p3d_dalles_couvrant(d, 849659, 6689238, 25)
  expect_equal(basename(r), noms[1])
  # pres du bord est (x = 849990) : la dalle voisine est aussi touchee
  r2 <- .p3d_dalles_couvrant(d, 849990, 6689238, 25)
  expect_setequal(basename(r2), noms[1:2])
  expect_length(.p3d_dalles_couvrant(d, 700000, 6000000, 25), 0)
})

test_that("le binaire du nuage relit ce que ecrit R (contrat avec la page)", {
  nuage <- .p3d_nuage_local(c(10, 11), c(20, 18), c(300, 312.5), c(2, 5), c(10, 20, 300))
  f <- withr::local_tempfile(fileext = ".bin")
  .p3d_ecrire_bin(nuage, f)
  expect_equal(file.size(f), 4 + 13 * 2)
  con <- file(f, "rb"); on.exit(close(con))
  n <- readBin(con, "integer", 1, size = 4, endian = "little")
  xyz <- readBin(con, "numeric", 6, size = 4, endian = "little")
  cl <- readBin(con, "integer", 2, size = 1, signed = FALSE)
  expect_equal(n, 2L)
  expect_equal(xyz, c(0, 0, 0, 1, -2, 12.5))
  expect_equal(cl, c(2L, 5L))
})

test_that(".p3d_arbres ne garde que la placette et ne fabrique pas de hauteur", {
  a <- sf::st_sf(
    plot_id = c("P067", "P067", "P010"), tree_id = c("1", "2", "3"),
    dbh_cm = c(24, 9, 30), h_m = c(NA, 12, 20), h_source = c("aucune", "mesuree", "mnh"),
    espece = c(NA, "chene", NA), azimut = c(10, 20, 30), distance_m = c(1, 2, 3),
    geometry = sf::st_sfc(sf::st_point(c(849663, 6689240)), sf::st_point(c(849661, 6689234)),
                          sf::st_point(c(1, 1)), crs = 2154))
  r <- .p3d_arbres(a, "P067")
  expect_equal(nrow(r), 2L)
  expect_true(is.na(r$h_m[1]))
  expect_equal(r$h_source, c("aucune", "mesuree"))
  expect_equal(r$espece[1], "")
  expect_equal(nrow(.p3d_arbres(NULL, "P067")), 0L)
})

test_that(".p3d_libelles dit l'imprecision et la derive (fr et en)", {
  fr <- .p3d_libelles(get_i18n("fr"), "P067", 3.79, 7.7)
  expect_match(fr$bandeau_position, "impr\u00e9cise")
  expect_match(fr$bandeau_position, "3,79")
  expect_match(fr$bandeau_position, "7,7")
  expect_match(fr$bandeau_role, "ne valide pas")
  en <- .p3d_libelles(get_i18n("en"), "P067", 3.79, NA)
  expect_match(en$bandeau_position, "imprecise")
  expect_match(en$bandeau_position, "drift not measured")
})

test_that("la page construite est livree avec le depot", {
  racine <- testthat::test_path("..", "..", "inst", "placette3d", "dist")
  skip_if_not(dir.exists(racine), "sources R absentes (covr / paquet installe)")
  expect_true(file.exists(file.path(racine, "index.html")))
  expect_true(file.exists(file.path(racine, "placette3d.js")))
})

test_that(".p3d_lire_derive lit fermeture_boucle_m et n'invente rien", {
  d <- withr::local_tempdir()
  f <- file.path(d, "P1_rapport.json")
  writeLines('{"plot_id": "P1", "fermeture_boucle_m": 7.697}', f)
  expect_equal(.p3d_lire_derive(f), 7.697)
  writeLines('{"plot_id": "P1", "fermeture_boucle_m": null}', f)
  expect_true(is.na(.p3d_lire_derive(f)))
  writeLines('{"plot_id": "P1"}', f)
  expect_true(is.na(.p3d_lire_derive(f)))
  expect_true(is.na(.p3d_lire_derive(NA_character_)))
  expect_true(is.na(.p3d_lire_derive(file.path(d, "absent.json"))))
  g <- file.path(d, "iv.gpkg")
  expect_true(is.na(.p3d_trouver_rapport(file.path(withr::local_tempdir(), "iv.gpkg"), "P1")))
  writeLines("{}", f)
  expect_equal(.p3d_trouver_rapport(g, "P1"), f)
  expect_equal(.p3d_trouver_rapport(g, "P1", "/x/y.json"), f)   # chemin saisi inexistant : repli, le module le signale
})

test_that(".p3d_date_vol convertit le temps GPS ajuste, sinon NA", {
  t0 <- as.numeric(difftime(as.POSIXct("2024-06-10 12:00:00", tz = "UTC"),
                            as.POSIXct("1980-01-06", tz = "UTC"), units = "secs")) - 1e9
  expect_equal(.p3d_date_vol(c(t0, t0 + 80)), "2024-06-10")
  expect_equal(.p3d_date_vol(c(t0, t0 + 86400 * 2)), "2024-06-10 / 2024-06-12")
  expect_true(is.na(.p3d_date_vol(c(1000, 2000))))
  expect_true(is.na(.p3d_date_vol(numeric(0))))
})

test_that(".p3d_exporter : meme C0 pour le cercle et le bandeau, derive dans scene.json", {
  skip_if_not_installed("lidR")
  d <- withr::local_tempdir()
  j <- .p3d_jeu_synthetique(d)
  s <- .p3d_exporter(j$gpkg, "P1", j$nuage, j$mnt, j$mnh, file.path(d, "out"),
                     ecart_serveur_m = 7.697, i18n = get_i18n("fr"))
  expect_equal(s$crs, "EPSG:2154")
  expect_equal(s$rayon_decoupe_m, 25)
  expect_equal(s$precision_c0_m, 3.79)             # la plus recente, pas max()
  expect_equal(s$centre$x, 849500)
  expect_equal(s$ecart_serveur_m, 7.697)
  expect_match(s$libelles$bandeau_position, "3,79")
  expect_match(s$libelles$bandeau_position, "7,7 m")       # derive au decimetre
  expect_false(grepl("7,697|7,69", s$libelles$bandeau_position))
  expect_false(grepl("9,5", s$libelles$bandeau_position))
  expect_equal(s$langue, "fr")
  expect_equal(s$sources$nuage$date_vol, "2024-06-10")
  expect_equal(s$n_arbres, 1L)
  expect_gt(s$n_points, 100)
  for (f in c("scene.json", "arbres.geojson", "nuage.bin", "nuage.laz", "houppiers.geojson", "mnt.tif", "mnh.tif")) {
    expect_true(file.exists(file.path(d, "out", f)), info = f)
  }
  sj <- jsonlite::read_json(file.path(d, "out", "scene.json"))
  expect_equal(sj$ecart_serveur_m, 7.697)
  expect_equal(file.size(file.path(d, "out", "nuage.bin")), 4 + 13 * s$n_points)
  expect_error(.p3d_exporter(j$gpkg, "ABSENTE", j$nuage, j$mnt, j$mnh, file.path(d, "o2")), "absente")
})

test_that("sans rapport, le bandeau dit derive non mesuree", {
  skip_if_not_installed("lidR")
  d <- withr::local_tempdir()
  j <- .p3d_jeu_synthetique(d)
  s <- .p3d_exporter(j$gpkg, "P1", j$nuage, j$mnt, j$mnh, file.path(d, "out"), i18n = get_i18n("fr"))
  expect_true(is.na(s$ecart_serveur_m))
  expect_match(s$libelles$bandeau_position, "d\u00e9rive non mesur\u00e9e")
})

test_that("la derive est arrondie au decimetre (fr et en)", {
  expect_match(.p3d_libelles(get_i18n("fr"), "P1", 3.79, 7.697)$bandeau_position, "7,7 m")
  expect_match(.p3d_libelles(get_i18n("en"), "P1", 3.79, 7.74)$bandeau_position, "7\\.7 m")
  expect_match(.p3d_libelles(get_i18n("fr"), "P1", 3.79, 8)$bandeau_position, "8,0 m")
})

test_that("les textes de la page 3D viennent tous de l'i18n (fr et en)", {
  fr <- .p3d_libelles(get_i18n("fr"), "P1", 3.79, 7.7)
  en <- .p3d_libelles(get_i18n("en"), "P1", 3.79, 7.7)
  attendu <- c("titre_page", "couleur", "houppiers", "mnh", "mesurer", "etat_chargement",
               "etat_pret", "etat_erreur", "mesure_clic", "mesure_resultat", "titre_vue",
               "sources", "fiche_arbre", "fiche_hauteur_inconnue")
  expect_true(all(attendu %in% names(fr)))
  expect_identical(names(fr), names(en))
  for (k in attendu) {
    expect_true(nzchar(fr[[k]]), info = k)
    expect_false(grepl("^p3d_ui_", fr[[k]]), info = k)   # pas de cle brute (traduction absente)
  }
  expect_false(identical(fr$mesurer, en$mesurer))
  expect_equal(en$etat_pret, "ready")
})

test_that("arbres.geojson : points Lambert-93, NA = null, placette vide valide", {
  skip_if_not_installed("jsonlite")
  d <- withr::local_tempdir()
  a <- sf::st_sf(plot_id = "P1", tree_id = "1", dbh_cm = 24, h_m = NA_real_,
                 h_source = "aucune", espece = NA_character_, azimut = 10, distance_m = 3,
                 geometry = sf::st_sfc(sf::st_point(c(849663, 6689240)), crs = 2154))
  f <- file.path(d, "arbres.geojson")
  .p3d_ecrire_arbres(.p3d_arbres(a, "P1"), f)
  gj <- jsonlite::read_json(f)
  expect_equal(gj$type, "FeatureCollection")
  expect_length(gj$features, 1L)
  expect_equal(unlist(gj$features[[1]]$geometry$coordinates), c(849663, 6689240))
  expect_null(gj$features[[1]]$properties$h_m)
  expect_equal(gj$features[[1]]$properties$h_source, "aucune")
  expect_equal(sf::st_read(f, quiet = TRUE)$dbh_cm, 24)       # lisible par un SIG
  .p3d_ecrire_arbres(.p3d_arbres(NULL, "P1"), f)
  expect_length(jsonlite::read_json(f)$features, 0L)
})

test_that(".p3d_trouver_rapport prend le chemin saisi s'il existe, puis la copie du projet, puis les replis", {
  d <- withr::local_tempdir()
  g <- file.path(d, "iv", "inventaire_video.gpkg")
  dir.create(dirname(g))
  pp <- file.path(d, "projet")
  dir.create(.p3d_dossier_rapports(pp), recursive = TRUE)
  proj <- file.path(.p3d_dossier_rapports(pp), "P1_rapport.json")
  saisi <- file.path(d, "saisi.json")
  cote <- file.path(dirname(g), "P1_rapport.json")
  for (x in c(saisi, cote)) writeLines("{}", x)
  expect_equal(.p3d_trouver_rapport(g, "P1", saisi, pp), saisi)   # pas de copie projet : le saisi
  writeLines("{}", proj)
  expect_equal(.p3d_trouver_rapport(g, "P1", saisi, pp), saisi)   # saisi existant : il l'emporte
  expect_equal(.p3d_trouver_rapport(g, "P1", "", pp), proj)       # sinon copie projet, avant les replis
  expect_equal(.p3d_trouver_rapport(g, "P1", file.path(d, "faux.json"), pp), proj)  # saisi introuvable : copie projet
  expect_equal(.p3d_trouver_rapport(g, "P1", "", NULL), cote)     # repli a cote du gpkg
  expect_true(is.na(.p3d_trouver_rapport(g, "P2", "", pp)))
  expect_equal(.p3d_trouver_rapport(g, "P1", file.path(d, "faux.json"), file.path(d, "autre")), cote)
})

test_that("l'import copie les rapports du serveur dans le projet, et la vue les trouve sans chemin saisi", {
  pp <- withr::local_tempdir()
  srv <- file.path(withr::local_tempdir(), "resultats_serveur")
  dir.create(srv)
  gp <- file.path(srv, "P001_inventaire_video.gpkg")
  file.create(gp)
  writeLines('{"plot_id": "P001", "fermeture_boucle_m": 7.697}', file.path(srv, "P001_rapport.json"))
  writeLines('{"plot_id": "P002", "fermeture_boucle_m": null}', file.path(srv, "P002_rapport.json"))
  writeLines("<html></html>", file.path(srv, "P001_rapport.html"))
  testthat::local_mocked_bindings(.video_appeler = function(nom, ...) list(ndp = 2L))
  video_integrer(NULL, gp, pp, terrain = file.path(pp, "P001_terrain.zip"))
  rap <- .p3d_dossier_rapports(pp)
  expect_setequal(list.files(rap), c("P001_rapport.json", "P002_rapport.json"))   # le HTML n'est pas copie
  expect_match(rap, "data/inventaire_video/rapports$")                             # emplacement stable
  # la vue le trouve sans chemin saisi ni rapport a cote du GeoPackage
  g <- file.path(withr::local_tempdir(), "inventaire_video.gpkg")
  expect_equal(.p3d_lire_derive(.p3d_trouver_rapport(g, "P001", "", pp)), 7.697)
  expect_true(is.na(.p3d_lire_derive(.p3d_trouver_rapport(g, "P002", "", pp))))   # champ null : non mesuree
  expect_true(is.na(.p3d_trouver_rapport(g, "P003", "", pp)))                      # absent : rien d'invente
  # sans rapport au telechargement : rien n'est cree
  pp2 <- withr::local_tempdir()
  vide <- withr::local_tempdir()
  expect_length(video_copier_rapports(file.path(vide, "x.gpkg"), pp2), 0L)
  expect_false(dir.exists(.p3d_dossier_rapports(pp2)))
})
