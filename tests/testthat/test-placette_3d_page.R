# Capture de la page Giro3D au navigateur (comme viewer-web de sylvigenese) :
# la page se charge, lit un jeu synthetique, declare etre prete, dessine les
# houppiers et expose la couche MNH. Hors CI, saute sans Chrome / chromote /
# httpuv / page livree ; en CI (CI=true), chaque absence fait ECHOUER le test.
.p3d_exiger <- function(ok, raison) {
  if (isTRUE(ok)) return(invisible(TRUE))
  if (identical(Sys.getenv("CI"), "true")) {
    testthat::fail(paste("absent en CI :", raison))
    return(invisible(FALSE))
  }
  testthat::skip(raison)
}

test_that("la page 3D se charge au navigateur et lit les donnees d'une placette", {
  .p3d_exiger(requireNamespace("chromote", quietly = TRUE), "chromote")
  .p3d_exiger(requireNamespace("httpuv", quietly = TRUE), "httpuv")
  .p3d_exiger(requireNamespace("terra", quietly = TRUE), "terra")
  dist <- system.file("placette3d", "dist", package = "nemetonshiny")
  if (!nzchar(dist)) dist <- testthat::test_path("..", "..", "inst", "placette3d", "dist")
  .p3d_exiger(file.exists(file.path(dist, "placette3d.js")), "page 3D non livree")
  chrome <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
  .p3d_exiger(!is.null(chrome) && nzchar(chrome), "Chrome")

  d <- withr::local_tempdir()
  cx <- 849500; cy <- 6689500
  set.seed(2)
  n <- 500
  .p3d_ecrire_bin(.p3d_nuage_local(cx + stats::runif(n, -20, 20), cy + stats::runif(n, -20, 20),
                                   300 + stats::runif(n, 0, 20), rep(c(2L, 5L), length.out = n),
                                   c(cx, cy, 300)), file.path(d, "nuage.bin"))
  .p3d_ecrire_arbres(.p3d_arbres(sf::st_sf(
    plot_id = "P1", tree_id = "1", dbh_cm = 20, h_m = 15, h_source = "mesuree",
    espece = "chene", azimut = 0, distance_m = 3,
    geometry = sf::st_sfc(sf::st_point(c(cx + 3, cy)), crs = 2154)), "P1"),
    file.path(d, "arbres.geojson"))
  terra::writeRaster(terra::rast(nrows = 10, ncols = 10, xmin = cx - 40, xmax = cx + 40,
                                 ymin = cy - 40, ymax = cy + 40, crs = "EPSG:2154", vals = 300),
                     file.path(d, "mnt.tif"))
  terra::writeRaster(terra::rast(nrows = 10, ncols = 10, xmin = cx - 40, xmax = cx + 40,
                                 ymin = cy - 40, ymax = cy + 40, crs = "EPSG:2154", vals = 12),
                     file.path(d, "mnh.tif"))
  sf::st_write(sf::st_sf(plot_id = "P1", houppier_id = 1:2, h_max = c(18, 9),
                         geometry = sf::st_sfc(sf::st_buffer(sf::st_point(c(cx + 3, cy)), 2),
                                               sf::st_buffer(sf::st_point(c(cx - 5, cy + 4)), 1.5), crs = 2154)),
               file.path(d, "houppiers.geojson"), quiet = TRUE)
  jsonlite::write_json(list(
    plot_id = "P1", crs = "EPSG:2154", altitudes = "IGN69",
    centre = list(x = cx, y = cy, z = 300), rayon_m = 15, rayon_decoupe_m = 25,
    precision_c0_m = 3.79, ecart_serveur_m = 7.7, n_points = n, n_arbres = 1,
    sources = list(nuage = list(fichiers = "synthetique", date_vol = NA, licence = "test")),
    langue = "en",
    libelles = .p3d_libelles(get_i18n("en"), "P1", 3.79, 7.697)), file.path(d, "scene.json"), auto_unbox = TRUE, na = "null")

  port <- httpuv::randomPort()
  srv <- httpuv::startServer("127.0.0.1", port, list(
    staticPaths = list("/" = httpuv::staticPath(dist, indexhtml = TRUE),
                       "/data" = httpuv::staticPath(d))))
  withr::defer(httpuv::stopServer(srv))
  # Navigateur dedie, avec ses propres drapeaux (sonde CI du 2026-12-13 : sans
  # eux WebGL est nul dans Chrome headless ; set_chrome_args() est sans effet
  # si un Chrome par defaut a deja demarre dans la session de tests).
  navigateur <- chromote::Chromote$new(browser = chromote::Chrome$new(
    args = c(chromote::default_chrome_args(), "--use-gl=angle", "--use-angle=swiftshader-webgl",
             "--enable-unsafe-swiftshader", "--ignore-gpu-blocklist")))
  withr::defer(navigateur$close())
  # Delai de chaque commande Chromote (navigate, evaluate, creation de session) :
  # 90 s, comme l'attente active ci-dessous. Le defaut de chromote (10 s) fait
  # echouer le test sous charge (machine occupee, WebGL logiciel). La session
  # herite du delai de son parent a sa creation : le fixer AVANT.
  delai <- 90
  navigateur$default_timeout <- delai
  b <- chromote::ChromoteSession$new(parent = navigateur, width = 900, height = 600)
  withr::defer(b$close())
  b$Page$navigate(sprintf("http://127.0.0.1:%d/?sans_ortho&donnees=/data/", port), timeout_ = delai)
  etat <- ""
  fin <- Sys.time() + 90
  derniere_erreur <- NULL
  lire_etat <- function() {
    # Une erreur (delai) de lecture est reessayee par la boucle, pas propagee ;
    # la derniere est gardee pour le message d'echec. Delai borne au temps restant.
    reste <- max(1, as.numeric(difftime(fin, Sys.time(), units = "secs")))
    v <- tryCatch(
      b$Runtime$evaluate("document.getElementById('etat') ? document.getElementById('etat').textContent : ''",
                         timeout_ = reste)$result$value,
      error = function(e) {
        derniere_erreur <<- conditionMessage(e)
        NULL
      })
    if (is.null(v)) "" else v
  }
  # Attente active (jusqu'a 90 s) : la page charge nuage, rasters et WebGL logiciel.
  while (Sys.time() < fin) {
    later::run_now(0.5)
    etat <- lire_etat()
    if (nzchar(etat) && !identical(etat, "loading\u2026")) break
  }
  # Une erreur de la page fait echouer avec son message.
  if (grepl("^error", etat) && !grepl("WebGL", etat)) fail(paste("page 3D :", etat))
  # Hors CI, un Chrome sans WebGL saute le test ; en CI il doit echouer.
  if (grepl("WebGL", etat)) .p3d_exiger(FALSE, "WebGL indisponible dans ce Chrome")
  expect_identical(etat, "ready",
                   info = if (!is.null(derniere_erreur)) paste("derniere erreur de lecture :", derniere_erreur))
  bandeau <- b$Runtime$evaluate("document.getElementById('bandeau').textContent")$result$value
  expect_match(bandeau, "does not validate")
  expect_match(bandeau, "7.7 m")
  # tous les textes de la page viennent de R : ici en anglais, aucune page figee en francais
  expect_equal(b$Runtime$evaluate("document.getElementById('mesurer').textContent")$result$value, "Measure a height")
  expect_equal(b$Runtime$evaluate("document.documentElement.lang")$result$value, "en")
  expect_equal(b$Runtime$evaluate("window.__placette3d.arbres")$result$value, 1)
  pts <- b$Runtime$evaluate("window.__placette3d.nuage")$result$value
  expect_equal(pts, n)
  expect_equal(b$Runtime$evaluate("window.__placette3d.houppiers")$result$value, 2)
  # la case MNH rend la couche visible
  expect_false(b$Runtime$evaluate("window.__placette3d.mnh.visible")$result$value)
  b$Runtime$evaluate("document.getElementById('mnh').click()")
  expect_true(b$Runtime$evaluate("window.__placette3d.mnh.visible")$result$value)
  b$Runtime$evaluate("document.getElementById('houppiers').click()")
  expect_false(b$Runtime$evaluate("window.__placette3d.groupeHouppiers.visible")$result$value)
})
