# Mission 313 : import d'un livrable de station (ADR 0007).
# Livrable fabrique : raster 20 m de 100 x 100 cellules, contrat conforme.

.fab_livrable <- function(dir, nom_tif = "gradients.tif", avant = c(trophic = "oui", hydric = "oui", bioclim = "non"),
                          version_schema = 1, producteur = "sylvostation", annexes = TRUE) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  r <- terra::rast(nrows = 100, ncols = 100, xmin = 845000, xmax = 847000,
                   ymin = 6686000, ymax = 6688000, crs = "EPSG:2154", nlyr = 3)
  names(r) <- c("trophic", "hydric", "bioclim")
  terra::values(r) <- cbind(seq_len(1e4), 2, 3)
  terra::writeRaster(r, file.path(dir, nom_tif), overwrite = TRUE)
  if (annexes) {
    terra::writeRaster(r[[1]], file.path(dir, "incertitude.tif"), overwrite = TRUE)
    terra::writeRaster(r[[1]], file.path(dir, "types.tif"), overwrite = TRUE)
  }
  bandes <- lapply(names(avant), function(n) {
    b <- list(nom = n, sens = "plus haut = plus", unite = NULL, avant_traitement = unname(avant[n]))
    if (n == "bioclim") {
      b$axe <- list(vars = list("a", "b"), center = list(1, 2), scale = list(1, 2),
                    loadings = list(-0.7, 0.7), sens = "plus haut = plus chaud", statut = "provisoire")
    }
    b
  })
  ct <- list(
    version_schema = version_schema, fichier = nom_tif, ser = "C20",
    emprise = list(xmin = 845000, ymin = 6686000, xmax = 847000, ymax = 6688000),
    masque = list(empreinte = paste(rep("a", 64), collapse = ""), fichier = "m.gpkg"),
    grille = list(crs = "EPSG:2154", resolution_m = 20, nb_colonnes = 100, nb_lignes = 100,
                  xmin = 845000, ymax = 6688000),
    producteur = list(nom = producteur, version = "2026.11.0", commit = "95d7c84"),
    date_calcul = "2026-12-21T02:56:06Z",
    validation = list(statut = "non_valide", accord_cle = list(valeur = 0.432, critere = 0.7),
                      part_extrapolee = 0.296),
    bandes = bandes
  )
  jsonlite::write_json(ct, file.path(dir, "station-gradients.json"), auto_unbox = TRUE,
                       null = "null", digits = NA)
  file.path(dir, "station-gradients.json")
}

.fab_ugf <- function() {
  # 1 UGF de 200 m au centre du raster, 1 UGF hors emprise, 1 a moitie dehors.
  sq <- function(x, y, l = 200) sf::st_polygon(list(rbind(c(x, y), c(x + l, y), c(x + l, y + l), c(x, y + l), c(x, y))))
  sf::st_sf(ug_id = c("ug_dedans", "ug_dehors", "ug_bord"),
            geometry = sf::st_sfc(sq(845900, 6686900), sq(850000, 6690000), sq(846900, 6686900), crs = 2154))
}

skip_si_pas_de_coeur <- function() {
  testthat::skip_if_not(exists("valider_station_gradients", asNamespace("nemeton")), "coeur sans station")
}

test_that("import accepte : copie decoupee a 300 m, revalidee, moyennes par UGF", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    ct <- .fab_livrable("src")
    res <- importer_livrable_station(ct, .fab_ugf()[c(1, 2), ], "projet")
    expect_equal(res$producteur, "sylvostation")
    expect_true(file.exists("projet/station/sylvostation/gradients.tif"))
    expect_true(file.exists("projet/station/sylvostation/incertitude.tif"))
    expect_true(file.exists("projet/station/sylvostation/types.tif"))
    # Source intacte
    expect_equal(terra::ncol(terra::rast("src/gradients.tif")), 100)
    # Emprise decoupee : UGF (845900-846100, 6686900-6687100) +/- 300 m, calee sur 20 m
    cp <- terra::rast("projet/station/sylvostation/gradients.tif")
    # `ug_dehors` est loin : l'emprise est celle de l'union des deux UGF,
    # bornee au raster ; le tampon seul est verifie sur l'UGF seule ci-dessous.
    expect_lte(terra::xmin(cp), 845900 - 300)
    # Contrat copie : origine + grille mises a jour, revalide
    c2 <- nemeton::valider_station_gradients("projet/station/sylvostation/station-gradients.json")
    expect_equal(c2$origine$emprise_calcul$xmax, 847000)
    expect_equal(c2$grille$nb_colonnes, terra::ncol(cp))
    expect_equal(c2$grille$nb_lignes, terra::nrow(cp))
    expect_equal(c2$grille$xmin, terra::xmin(cp))
    expect_equal(c2$grille$ymax, terra::ymax(cp))
    # UGF hors emprise : exclue et comptee
    expect_equal(res$exclues, "ug_dehors")
    m <- res$moyennes
    expect_true(all(is.na(m$moyenne[m$ugf == "ug_dehors"])))
    expect_false(any(is.na(m$moyenne[m$ugf == "ug_dedans"])))
    expect_true(file.exists("projet/station/sylvostation/moyennes_ugf.csv"))
  })
})

test_that("tampon de 300 m : emprise exacte autour d'une UGF seule (contre-epreuve du tampon)", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    ct <- .fab_livrable("src")
    u <- .fab_ugf()[1, ]
    importer_livrable_station(ct, u, "projet")
    cp <- terra::rast("projet/station/sylvostation/gradients.tif")
    expect_equal(terra::xmin(cp), 845600)
    expect_equal(terra::xmax(cp), 846400)
    expect_equal(terra::ymin(cp), 6686600)
    expect_equal(terra::ymax(cp), 6687400)
    unlink("projet", recursive = TRUE)
    # Contre-epreuve : sans tampon l'emprise serait plus petite -> l'assertion ci-dessus echouerait.
    importer_livrable_station(ct, u, "projet", tampon_m = 0)
    cp0 <- terra::rast("projet/station/sylvostation/gradients.tif")
    expect_equal(terra::xmin(cp0), 845900)
    expect_false(isTRUE(all.equal(terra::xmin(cp0), 845600)))
  })
})

test_that("fichiers synth_ refuses", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    ct <- .fab_livrable("src", nom_tif = "synth_gradients.tif")
    expect_error(importer_livrable_station(ct, .fab_ugf(), "projet"), class = "nemetonshiny_station_synth")
    file.copy(ct, "synth_station-gradients.json")
    expect_error(importer_livrable_station("synth_station-gradients.json", .fab_ugf(), "projet"),
                 class = "nemetonshiny_station_synth")
    expect_false(dir.exists("projet/station"))
  })
})

test_that("contrat invalide et version 2 refuses avec la classe du coeur, message traduit", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    ct <- .fab_livrable("src", version_schema = 2)
    e <- tryCatch(importer_livrable_station(ct, .fab_ugf(), "projet"), error = identity)
    expect_s3_class(e, "nemeton_station_version")
    expect_match(station_message_erreur(e, get_i18n("fr")), "Version de contrat inconnue")
    expect_match(station_message_erreur(e, get_i18n("en")), "Unknown contract version")

    ct <- .fab_livrable("src2")
    j <- jsonlite::read_json(ct); j$grille <- NULL
    jsonlite::write_json(j, ct, auto_unbox = TRUE, null = "null")
    expect_error(importer_livrable_station(ct, .fab_ugf(), "projet"), class = "nemeton_station_champ")
    expect_false(dir.exists("projet/station"))
  })
})

test_that("trophic et bande avant_traitement non : jamais covariables ; seules hydric/bioclim peuvent l'etre", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    ct <- .fab_livrable("src")  # trophic oui, hydric oui, bioclim non
    m <- importer_livrable_station(ct, .fab_ugf()[1, ], "projet")$moyennes
    u <- function(b) m$utilisable_covariable[m$bande == b]
    expect_false(u("trophic"))  # meme avec avant_traitement = oui
    expect_true(u("hydric"))
    expect_false(u("bioclim"))
    expect_equal(unique(m$part_extrapolee), 0.296)
  })
})

test_that("reimport : l'ancien livrable est garde dans un sous-dossier date", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    ct <- .fab_livrable("src")
    importer_livrable_station(ct, .fab_ugf()[1, ], "projet")
    res <- importer_livrable_station(ct, .fab_ugf()[1, ], "projet")
    expect_true(dir.exists(res$ancien))
    expect_match(basename(res$ancien), "^20261221T025606Z")
    expect_true(file.exists(file.path(res$ancien, "gradients.tif")))
    expect_true(file.exists(file.path(res$ancien, "station-gradients.json")))
    expect_true(file.exists("projet/station/sylvostation/gradients.tif"))
    res3 <- importer_livrable_station(ct, .fab_ugf()[1, ], "projet")
    expect_length(list.files("projet/station/sylvostation/anciens"), 2)
  })
})

test_that("mentions FR/EN : producteur, SER, date Paris, non validee, accord, part, exclues", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    ct <- .fab_livrable("src")
    res <- importer_livrable_station(ct, .fab_ugf()[c(1, 2), ], "projet")
    fr <- station_mentions(res, get_i18n("fr"))
    en <- station_mentions(res, get_i18n("en"))
    expect_true(any(grepl("sylvostation", fr)))
    expect_true(any(grepl("C20", fr)))
    expect_true(any(grepl("21/12/2021|21/12/2026 03:56", fr)))  # 02:56 UTC = 03:56 a Paris
    expect_true(any(grepl("Carte non valid", fr)))
    expect_true(any(grepl("0,432.*0,700", fr)))
    expect_true(any(grepl("29,6", fr)))
    expect_true(any(grepl("ug_dehors", fr)))
    expect_true(any(grepl("Unvalidated map", en)))
    expect_true(any(grepl("0.432.*0.700", en)))
    expect_true(any(grepl("Excluded units: ug_dehors", en)))
    # Une carte validee n'affiche pas la mention
    res$contrat$validation$statut <- "valide"
    expect_false(any(grepl("non valid|Unvalidated", station_mentions(res, get_i18n("fr")))))
  })
})

test_that("relecture d'un livrable importe", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    expect_null(lire_livrable_station("projet"))
    ct <- .fab_livrable("src")
    importer_livrable_station(ct, .fab_ugf()[c(1, 2), ], "projet")
    r <- lire_livrable_station("projet")
    expect_equal(r$exclues, "ug_dehors")
  })
})
