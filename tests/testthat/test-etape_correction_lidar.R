# Mission 282 : une correction LiDAR reussie reste « a jour » (cles, sans calcul reel).

.aoi_corr <- function(x = 6) {
  sf::st_sf(id = 1, geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(x, 46), c(x + .01, 46), c(x + .01, 46.01),
                              c(x, 46.01), c(x, 46)))), crs = 4326))
}
.projet_corr <- function(env = parent.frame()) {
  p <- withr::local_tempdir(.local_envir = env)
  laz <- file.path(p, "cache", "layers", "lidar_nuage")
  dir.create(laz, recursive = TRUE)
  writeLines("aaaa", file.path(laz, "t1.copc.laz"))
  p
}
.poser_gpkg <- function(cache_dir, classe = TRUE) {
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  d <- sf::st_sf(id = 1, geometry = sf::st_sfc(sf::st_linestring(rbind(c(0, 0), c(1, 1))),
                                               crs = 2154))
  if (classe) d$classe <- "route"
  sf::st_write(d, nemetonshiny:::.corrected_desserte_path(cache_dir),
               layer = "desserte_corrigee", quiet = TRUE, delete_dsn = TRUE)
}
.cle_corr <- function(p, aoi = .aoi_corr(), buf = 500)
  nemetonshiny:::.cle_etape_correction(aoi, buf, p)
.a_jour <- function(d, cle) nemetonshiny:::.etape_correction_a_jour(d, cle)

test_that("deux calculs de la cle sur les memes entrees sont identiques", {
  p <- .projet_corr()
  expect_type(.cle_corr(p), "character")
  expect_identical(.cle_corr(p), .cle_corr(p))
})

test_that("emprise, rayon ou dalles changes -> cle differente", {
  p <- .projet_corr()
  k <- .cle_corr(p)
  expect_false(identical(k, .cle_corr(p, aoi = .aoi_corr(6.5))))
  expect_false(identical(k, .cle_corr(p, buf = 600)))
  writeLines("bbbb", file.path(p, "cache", "layers", "lidar_nuage", "t2.copc.laz"))
  expect_false(identical(k, .cle_corr(p)))
})

test_that("succes sans degradation -> cle ecrite -> etape a jour", {
  p <- .projet_corr(); d <- file.path(p, "cache", "accessibility")
  .poser_gpkg(d)
  k <- .cle_corr(p)
  expect_null(.a_jour(d, k))
  expect_identical(nemetonshiny:::.etape_correction_apres_run(
    d, list(status = "success"), k), "ecrite")
  expect_match(.a_jour(d, k), "^\\d{4}-")
})

test_that("relance annulee ou en echec : l'ancien resultat reste a jour", {
  p <- .projet_corr(); d <- file.path(p, "cache", "accessibility")
  .poser_gpkg(d); k <- .cle_corr(p)
  nemetonshiny:::.etape_correction_apres_run(d, list(status = "success"), k)
  id0 <- nemetonshiny:::.etape_cle_amont(d, "accessibilite_correction")
  for (res in list(list(status = "error", reason = "acc_correct_failed"),
                   list(status = "error", reason = "acc_correct_invariant_broken"),
                   NULL, "annule")) {
    expect_identical(nemetonshiny:::.etape_correction_apres_run(d, res, k), "conservee")
    expect_match(.a_jour(d, k), "^\\d{4}-")
  }
  # L'aval (analyse) voit le MEME calcul amont : son resultat reste juste.
  expect_identical(nemetonshiny:::.etape_cle_amont(d, "accessibilite_correction"), id0)
})

test_that("fichier remplace par un resultat degrade ou tronque -> cle retiree", {
  p <- .projet_corr(); d <- file.path(p, "cache", "accessibility")
  .poser_gpkg(d); k <- .cle_corr(p)
  nemetonshiny:::.etape_correction_apres_run(d, list(status = "success"), k)
  expect_identical(nemetonshiny:::.etape_correction_apres_run(
    d, list(status = "success", avertissements = "tuiles perdues"), k), "retiree")
  expect_null(.a_jour(d, k))
  nemetonshiny:::.etape_correction_apres_run(d, list(status = "success"), k)
  expect_identical(nemetonshiny:::.etape_correction_apres_run(
    d, list(status = "error", reason = "acc_correct_write_failed"), k), "retiree")
  expect_null(.a_jour(d, k))
})

test_that("un succes refait change l'identite du calcul amont (aval invalide)", {
  p <- .projet_corr(); d <- file.path(p, "cache", "accessibility")
  .poser_gpkg(d); k <- .cle_corr(p)
  nemetonshiny:::.etape_correction_apres_run(d, list(status = "success"), k)
  id1 <- nemetonshiny:::.etape_cle_amont(d, "accessibilite_correction")
  nemetonshiny:::.etape_correction_apres_run(d, list(status = "success"), k)
  expect_false(identical(id1, nemetonshiny:::.etape_cle_amont(d, "accessibilite_correction")))
})

test_that("resultat sans cle -> adopte une fois, puis a jour ; marque dans le JSON", {
  p <- .projet_corr(); d <- file.path(p, "cache", "accessibility")
  .poser_gpkg(d); k <- .cle_corr(p)
  expect_null(.a_jour(d, k))
  expect_true(nemetonshiny:::.etape_correction_adopter(d, k))
  expect_match(.a_jour(d, k), "^\\d{4}-")
  expect_true(nemetonshiny:::.etape_lire_cle(d, "accessibilite_correction")$extra$adoptee)
  # Une fois seulement : une cle presente n'est plus touchee.
  expect_false(nemetonshiny:::.etape_correction_adopter(d, k))
})

test_that("adoption refusee : pas de fichier, sans colonne classe, illisible, cle NULL", {
  p <- .projet_corr(); d <- file.path(p, "cache", "accessibility")
  k <- .cle_corr(p)
  dir.create(d, recursive = TRUE)
  expect_false(nemetonshiny:::.etape_correction_adopter(d, k))
  .poser_gpkg(d, classe = FALSE)
  expect_false(nemetonshiny:::.etape_correction_adopter(d, k))
  writeLines("pas un gpkg", nemetonshiny:::.corrected_desserte_path(d))
  expect_false(nemetonshiny:::.etape_correction_adopter(d, k))
  .poser_gpkg(d)
  expect_false(nemetonshiny:::.etape_correction_adopter(d, NULL))
  expect_false(file.exists(nemetonshiny:::.etape_cle_fichier(d, "accessibilite_correction")))
})

test_that("adoption : si les entrees changent ensuite, recalcul ; une cle differente n'est pas ecrasee", {
  p <- .projet_corr(); d <- file.path(p, "cache", "accessibility")
  .poser_gpkg(d); k <- .cle_corr(p)
  nemetonshiny:::.etape_correction_adopter(d, k)
  k2 <- .cle_corr(p, buf = 900)
  expect_null(.a_jour(d, k2))
  expect_false(nemetonshiny:::.etape_correction_adopter(d, k2))
  expect_null(.a_jour(d, k2))
})

test_that("la case Forcer ignore la cle adoptee", {
  p <- .projet_corr(); d <- file.path(p, "cache", "accessibility")
  .poser_gpkg(d); k <- .cle_corr(p)
  nemetonshiny:::.etape_correction_adopter(d, k)
  expect_null(nemetonshiny:::.etape_a_jour(d, "accessibilite_correction", k, forcer = TRUE))
})

test_that("B1 : gpkg remplace apres la pose de la cle (worker survivant) -> pas a jour", {
  p <- .projet_corr(); d <- file.path(p, "cache", "accessibility")
  .poser_gpkg(d); k <- .cle_corr(p)
  nemetonshiny:::.etape_correction_apres_run(d, list(status = "success"), k)
  expect_match(.a_jour(d, k), "^\\d{4}-")
  Sys.sleep(1.1)
  .poser_gpkg(d)   # meme contenu, autre mtime : un worker a reecrit le fichier
  expect_null(.a_jour(d, k))
})

test_that("B1 : identite posee aussi par l'adoption ; cle sans identite = pas a jour", {
  p <- .projet_corr(); d <- file.path(p, "cache", "accessibility")
  .poser_gpkg(d); k <- .cle_corr(p)
  nemetonshiny:::.etape_correction_adopter(d, k)
  expect_false(is.null(nemetonshiny:::.etape_lire_cle(d, "accessibilite_correction")$extra$fichier))
  expect_match(.a_jour(d, k), "^\\d{4}-")
  nemetonshiny:::.etape_ecrire_cle(d, "accessibilite_correction", k)   # sans identite
  Sys.setFileTime(nemetonshiny:::.corrected_desserte_path(d), Sys.time() + 3600)
  expect_null(.a_jour(d, k))   # gpkg plus recent que la cle : non migrable
})

test_that("B3 : resultat degrade ou ecriture echouee -> marque sans cle, jamais adopte", {
  for (res in list(list(status = "success", avertissements = "tuiles perdues"),
                   list(status = "error", reason = "acc_correct_write_failed"))) {
    p <- .projet_corr(); d <- file.path(p, "cache", "accessibility")
    .poser_gpkg(d); k <- .cle_corr(p)
    nemetonshiny:::.etape_correction_apres_run(d, list(status = "success"), k)
    expect_identical(nemetonshiny:::.etape_correction_apres_run(d, res, k), "retiree")
    expect_null(nemetonshiny:::.etape_lire_cle(d, "accessibilite_correction"))
    expect_true(file.exists(nemetonshiny:::.etape_cle_fichier(d, "accessibilite_correction")))
    expect_false(nemetonshiny:::.etape_correction_adopter(d, k))
    expect_null(.a_jour(d, k))
  }
})

test_that("B4 : cle de la version precedente (sans identite) -> migree si gpkg non reecrit", {
  p <- .projet_corr(); d <- file.path(p, "cache", "accessibility")
  .poser_gpkg(d); k <- .cle_corr(p)
  nemetonshiny:::.etape_ecrire_cle(d, "accessibilite_correction", k)   # ancienne forme
  id0 <- nemetonshiny:::.etape_cle_amont(d, "accessibilite_correction")
  expect_match(.a_jour(d, k), "^\\d{4}-")
  x <- nemetonshiny:::.etape_lire_cle(d, "accessibilite_correction")
  expect_false(is.null(x$extra$fichier))
  expect_identical(x$calcul_id, id0)          # l'aval n'est pas invalide
  expect_match(.a_jour(d, k), "^\\d{4}-")     # puis a jour normalement
})

test_that("B4 : cle sans identite et gpkg plus recent que la cle -> pas a jour", {
  p <- .projet_corr(); d <- file.path(p, "cache", "accessibility")
  .poser_gpkg(d); k <- .cle_corr(p)
  nemetonshiny:::.etape_ecrire_cle(d, "accessibilite_correction", k)
  Sys.setFileTime(nemetonshiny:::.corrected_desserte_path(d), Sys.time() + 3600)
  expect_null(.a_jour(d, k))
})
