# Capture de la page Giro3D au navigateur (comme viewer-web de sylvigenese) :
# la page se charge, lit un jeu synthetique et declare etre prete. Saute sans
# Chrome / chromote / httpuv / sources du depot.
test_that("la page 3D se charge au navigateur et lit les donnees d'une placette", {
  skip_if_not_installed("chromote")
  skip_if_not_installed("httpuv")
  skip_if_not_installed("terra")
  dist <- testthat::test_path("..", "..", "inst", "placette3d", "dist")
  skip_if_not(file.exists(file.path(dist, "placette3d.js")), "page non livree")
  chrome <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
  if (identical(Sys.getenv("CI"), "true")) {
    expect_true(!is.null(chrome) && nzchar(chrome), info = "Chrome absent en CI")
  }
  skip_if(is.null(chrome) || !nzchar(chrome), "Chrome absent")

  d <- withr::local_tempdir()
  cx <- 849500; cy <- 6689500
  set.seed(2)
  n <- 500
  .p3d_ecrire_bin(.p3d_nuage_local(cx + stats::runif(n, -20, 20), cy + stats::runif(n, -20, 20),
                                   300 + stats::runif(n, 0, 20), rep(c(2L, 5L), length.out = n),
                                   c(cx, cy, 300)), file.path(d, "nuage.bin"))
  jsonlite::write_json(.p3d_arbres(sf::st_sf(
    plot_id = "P1", tree_id = "1", dbh_cm = 20, h_m = 15, h_source = "mesuree",
    espece = "chene", azimut = 0, distance_m = 3,
    geometry = sf::st_sfc(sf::st_point(c(cx + 3, cy)), crs = 2154)), "P1"),
    file.path(d, "arbres.json"), auto_unbox = TRUE, na = "null")
  terra::writeRaster(terra::rast(nrows = 10, ncols = 10, xmin = cx - 40, xmax = cx + 40,
                                 ymin = cy - 40, ymax = cy + 40, crs = "EPSG:2154", vals = 300),
                     file.path(d, "mnt.tif"))
  jsonlite::write_json(list(
    plot_id = "P1", crs = "EPSG:2154", altitudes = "IGN69",
    centre = list(x = cx, y = cy, z = 300), rayon_m = 15, rayon_decoupe_m = 25,
    precision_c0_m = 3.79, ecart_serveur_m = 7.7, n_points = n, n_arbres = 1,
    sources = list(nuage = list(fichiers = "synthetique", date_vol = NA, licence = "test")),
    libelles = list()), file.path(d, "scene.json"), auto_unbox = TRUE, na = "null")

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
  b <- chromote::ChromoteSession$new(parent = navigateur, width = 900, height = 600)
  withr::defer(b$close())
  b$Page$navigate(sprintf("http://127.0.0.1:%d/?sans_ortho&donnees=/data/", port))
  etat <- ""
  for (i in 1:120) {
    later::run_now(0.5)
    etat <- b$Runtime$evaluate("document.getElementById('etat') ? document.getElementById('etat').textContent : ''")$result$value
    if (!identical(etat, "chargement\u2026") && nzchar(etat)) break
  }
  # Hors CI, un Chrome sans WebGL saute le test ; en CI il doit echouer.
  if (grepl("WebGL", etat) && !identical(Sys.getenv("CI"), "true")) {
    skip("WebGL indisponible dans ce Chrome")
  }
  expect_identical(etat, "pr\u00eat")
  bandeau <- b$Runtime$evaluate("document.getElementById('bandeau').textContent")$result$value
  expect_match(bandeau, "ne valide pas")
  pts <- b$Runtime$evaluate("window.__placette3d.nuage")$result$value
  expect_equal(pts, n)
})
