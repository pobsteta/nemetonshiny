# Mission 141 : campagne de calibration du LiDAR dans Inventaire video.
# Le plan est tire par le coeur (`nemeton::plan_calibration_lidar()`) : ici on
# ne teste que le branchement (reglages, passage de `objet` et `h_pot_m`,
# avertissements montres, traduction des motifs).

.plan_calibration_simule <- function(avertir = NULL, defauts = character(0)) {
  function(zone, raster_type, raster_hauteur, bornes_hauteur_m = 99,
           n_par_strate = 7L, rayon_m = 15, raster_h_pot = NULL, seed = 42L) {
    if (!is.null(avertir)) warning(avertir, call. = FALSE)
    plan <- sf::st_sf(
      plot_id = c("C001", "C002"), objet = "calibration_lidar",
      h_pot_m = c(18.5, NA),
      geometry = sf::st_sfc(sf::st_point(c(900250, 6500250)),
                            sf::st_point(c(900750, 6500750)), crs = 2154))
    attr(plan, "defauts_provisoires") <- defauts
    plan
  }
}

.raster_tif <- function(dossier, nom) {
  r <- terra::rast(nrows = 4, ncols = 4, xmin = 900000, xmax = 901000,
                   ymin = 6500000, ymax = 6501000, crs = "EPSG:2154", vals = 1)
  chemin <- file.path(dossier, nom)
  terra::writeRaster(r, chemin, overwrite = TRUE)
  chemin
}

test_that("defauts : lus dans formals() du coeur, jamais recopies", {
  local_mocked_bindings(plan_calibration_lidar = .plan_calibration_simule(),
                        .package = "nemeton")
  d <- video_calibration_defauts()
  # Valeurs du simulacre (99 et 7), pas celles du vrai coeur (15 et 10).
  expect_identical(d$bornes_hauteur_m, 99)
  expect_identical(d$n_par_strate, 7L)
})

test_that("defauts : NULL quand le coeur n'a pas la fonction", {
  local_mocked_bindings(.video_coeur = function(nom) NULL)
  expect_null(video_calibration_defauts())
  expect_false(video_calibration_disponible())
})

test_that("bornes : 'a;b;c' lu, le reste refuse", {
  expect_identical(video_calibration_bornes("15;25"), c(15, 25))
  expect_identical(video_calibration_bornes(" 12,5 ; 20 "), c(12.5, 20))
  expect_identical(video_calibration_bornes("15"), 15)
  for (mauvais in c("", "a;b", "25;15", "15;15", "15;;25", "-3", NA_character_)) {
    expect_null(video_calibration_bornes(mauvais), info = mauvais)
  }
  expect_null(video_calibration_bornes(NULL))
  expect_identical(video_calibration_bornes_texte(c(15, 25)), "15;25")
})

test_that("hauteur : le fichier televerse prime, sinon le MNH du projet", {
  expect_identical(video_calibration_chemin_hauteur("/t/h.tif", "/p/mnh.tif"), "/t/h.tif")
  expect_identical(video_calibration_chemin_hauteur(NULL, "/p/mnh.tif"), "/p/mnh.tif")
  expect_null(video_calibration_chemin_hauteur(NULL, NULL))
})

test_that("service : le plan du coeur passe a creer_projet avec objet et h_pot_m", {
  pp <- withr::local_tempdir()
  tmp <- withr::local_tempdir()
  type <- .raster_tif(tmp, "type.tif"); haut <- .raster_tif(tmp, "h.tif")
  recu <- NULL; vu <- NULL
  simule <- .plan_calibration_simule(avertir = "stratum S1: 3 of 10 plots",
                                     defauts = c("n_par_strate"))
  local_mocked_bindings(
    plan_calibration_lidar = function(...) { vu <<- list(...); simule(...) },
    .package = "nemeton")
  local_mocked_bindings(
    video_coeur_disponible = function() TRUE,
    video_creer_projet = function(...) { recu <<- list(...); file.path(pp, "x.qgz") })
  zone <- sf::st_sf(geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(900000, 6500000), c(901000, 6500000),
                              c(901000, 6501000), c(900000, 6501000),
                              c(900000, 6500000)))), crs = 2154))
  res <- video_calibration_creer(zone, type, haut, NULL,
                                 bornes_hauteur_m = c(15, 25), n_par_strate = 4L,
                                 project_path = pp)
  # Reglages passes tels quels au coeur ; rasters lus par l'app.
  expect_identical(vu$bornes_hauteur_m, c(15, 25))
  expect_identical(vu$n_par_strate, 4L)
  expect_s4_class(vu$raster_type, "SpatRaster")
  expect_null(vu$raster_h_pot)
  # Passage a creer_projet_inventaire_video().
  expect_identical(recu$objet, "calibration_lidar")
  expect_identical(recu$h_pot_m, c(C001 = 18.5, C002 = NA_real_))
  expect_identical(recu$plot_ids, c("C001", "C002"))
  expect_identical(recu$output_dir, file.path(pp, "data", "inventaire_video", "calibration"))
  # Avertissement du coeur rendu, pas avale ; defauts rappeles.
  expect_identical(res$avertissements, "stratum S1: 3 of 10 plots")
  expect_identical(res$defauts_provisoires, "n_par_strate")
  expect_identical(res$qgz, file.path(pp, "x.qgz"))
})

test_that("service : la hauteur potentielle televersee est lue et transmise", {
  pp <- withr::local_tempdir(); tmp <- withr::local_tempdir()
  type <- .raster_tif(tmp, "type.tif"); haut <- .raster_tif(tmp, "h.tif")
  hp <- .raster_tif(tmp, "hp.tif")
  vu <- NULL; simule <- .plan_calibration_simule()
  local_mocked_bindings(
    plan_calibration_lidar = function(...) { vu <<- list(...); simule(...) },
    .package = "nemeton")
  local_mocked_bindings(video_coeur_disponible = function() TRUE,
                        video_creer_projet = function(...) "x.qgz")
  zone <- sf::st_sf(geometry = sf::st_sfc(sf::st_point(c(900500, 6500500)), crs = 2154))
  video_calibration_creer(zone, type, haut, hp, 15, 10L, pp)
  expect_s4_class(vu$raster_h_pot, "SpatRaster")
})

test_that("motifs d'alerte de calibration traduits, hors 'autre alerte'", {
  al <- data.frame(plot_id = c("C1", "C2"),
                   motif = c("calibration_non_close", "calibration_coupe_recente"))
  for (lg in c("fr", "en")) {
    tr <- get_i18n(lg)
    out <- video_alertes_traduites(al, tr)
    expect_identical(out$motif, c(tr$t("video_motif_cal_non_close"),
                                  tr$t("video_motif_cal_coupe_rec")))
    expect_false(any(grepl("calibration_", out$motif)))
  }
})

test_that("UI : case de calibration, bouton vert, generation ordinaire conservee", {
  local_mocked_bindings(get_app_options = function() list(language = "fr"))
  html <- as.character(mod_inventaire_video_ui("iv"))
  for (id in c("iv-calibration", "iv-cal_type", "iv-cal_hauteur", "iv-cal_h_pot",
               "iv-calibration_champs", "iv-calibration_generer", "iv-generer")) {
    expect_match(html, id, fixed = TRUE)
  }
  expect_match(html, 'btn-primary[^>]*id="iv-calibration_generer"')
})

.etat_cal <- function() {
  shiny::reactiveValues(current_project = list(id = "p_cal", metadata = list()),
                        language = "fr")
}

test_that("module : champs pre-remplis avec les defauts du coeur, marques provisoires", {
  local_mocked_bindings(
    get_project_path = function(id) withr::local_tempdir(.local_envir = parent.frame(2)),
    .project_chm = function(id) NULL,
    video_placettes_plan = function(project_path) NULL,
    video_coeur_disponible = function() TRUE,
    video_calibration_defauts = function() list(n_par_strate = 7L, bornes_hauteur_m = c(12, 20)))
  shiny::testServer(mod_inventaire_video_server, args = list(app_state = .etat_cal()), {
    session$setInputs(calibration = TRUE)
    html <- as.character(output$calibration_champs$html)
    expect_match(html, 'cal_n" type="number"[^>]*value="7"')
    expect_match(html, 'cal_bornes" type="text"[^>]*value="12;20"')
    expect_match(html, "Valeurs provisoires", fixed = TRUE)
  })
})

test_that("module : le bouton appelle le service avec les reglages, et refuse l'incomplet", {
  pp <- withr::local_tempdir(); tmp <- withr::local_tempdir()
  type <- .raster_tif(tmp, "type.tif"); haut <- .raster_tif(tmp, "h.tif")
  recu <- NULL
  zone <- sf::st_sf(geometry = sf::st_sfc(sf::st_point(c(900500, 6500500)), crs = 2154))
  local_mocked_bindings(
    get_project_path = function(id) pp,
    .project_chm = function(id) NULL,
    video_placettes_plan = function(project_path) NULL,
    video_coeur_disponible = function() TRUE,
    video_calibration_disponible = function() TRUE,
    video_calibration_zone = function(id) zone,
    video_lancer_calibration = function(tache, args, dev_path = NULL) recu <<- args)
  shiny::testServer(mod_inventaire_video_server, args = list(app_state = .etat_cal()), {
    session$setInputs(calibration = TRUE, cal_n = 6, cal_bornes = "15;25")
    # Sans raster : rien n'est lance.
    session$setInputs(calibration_generer = 1)
    expect_null(recu)
    session$setInputs(cal_type = data.frame(name = "t.tif", datapath = type),
                      cal_hauteur = data.frame(name = "h.tif", datapath = haut))
    # Bornes illisibles : rien n'est lance.
    session$setInputs(cal_bornes = "25;15")
    session$setInputs(calibration_generer = 2)
    expect_null(recu)
    session$setInputs(cal_bornes = "15;25")
    session$setInputs(calibration_generer = 3)
    expect_identical(recu$bornes_hauteur_m, c(15, 25))
    expect_identical(recu$n_par_strate, 6L)
    expect_identical(recu$chemin_type, type)
    expect_identical(recu$chemin_hauteur, haut)
    expect_null(recu$chemin_h_pot)
    expect_identical(recu$project_path, pp)
  })
})
