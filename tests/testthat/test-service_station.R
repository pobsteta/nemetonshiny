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
    terra::writeRaster(r[[1]], file.path(dir, "type_station.tif"), overwrite = TRUE)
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
    expect_true(file.exists("projet/station/sylvostation/type_station.tif"))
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
    expect_true(any(grepl("21/12/2026 03:56", fr)))  # 02:56 UTC = 03:56 a Paris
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

# ---- Mission 315 : livrable perime, comparaison, cartes de la relecture 313 ----

.fab_projet <- function(commit = "95d7c84") {
  ct <- .fab_livrable("src")
  # Deux UGF entierement dans l'emprise du livrable.
  ugf <- .fab_ugf()[c(1, 1), ]
  ugf$ug_id <- c("ug_dedans", "ug_b")
  sf::st_geometry(ugf)[2] <- sf::st_geometry(ugf)[2] + c(400, 400)
  list(ct = ct, ugf = ugf, res = importer_livrable_station(ct, ugf, "projet"))
}

test_that("a jour : aucune raison, aucun bandeau", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    p <- .fab_projet()
    res <- lire_livrable_station("projet")
    per <- station_peremption(res, p$ugf)
    expect_equal(nrow(per$raisons), 0L)
    expect_null(station_bandeau(res, per, get_i18n("fr")))
  })
})

test_that("peremption (a) geometrie changee : une UGF deplacee, comptee", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    p <- .fab_projet()
    res <- lire_livrable_station("projet")
    u <- p$ugf
    sf::st_geometry(u)[1] <- sf::st_geometry(u)[1] + c(10, 0)
    per <- station_peremption(res, u)
    expect_equal(per$raisons$code, "geometrie")
    expect_equal(per$raisons$n, 1L)
    expect_equal(per$raisons$ugf, "ug_dedans")
  })
})

test_that("peremption (a) UGF hors de l'emprise de decoupage", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    p <- .fab_projet()
    res <- lire_livrable_station("projet")
    u <- rbind(p$ugf, .fab_ugf()[2, ])
    per <- station_peremption(res, u)
    expect_true("emprise" %in% per$raisons$code)
    expect_equal(per$raisons$n[per$raisons$code == "emprise"], 1L)
  })
})

test_that("aucun appel au producteur : seul le coeur de lecture est utilise", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    p <- .fab_projet()
    testthat::local_mocked_bindings(system2 = function(...) stop("producteur appele"), .package = "base")
    res <- lire_livrable_station("projet")
    expect_no_error(station_bandeau(res, station_peremption(res, p$ugf), get_i18n("fr")))
  })
})

test_that("comparaison actif / ancien chiffree, jamais melangee", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    ct <- .fab_livrable("src")
    u <- .fab_ugf()[1, ]
    expect_null({importer_livrable_station(ct, u, "projet"); comparer_livrables_station("projet")})
    # Second livrable : hydric = 5 au lieu de 2
    ct2 <- .fab_livrable("src2")
    r <- terra::rast("src2/gradients.tif"); r[["hydric"]] <- 5
    terra::writeRaster(r, "src2/g2.tif"); file.rename("src2/g2.tif", "src2/gradients.tif")
    importer_livrable_station(ct2, u, "projet")
    cmp <- comparer_livrables_station("projet")
    h <- cmp[cmp$bande == "hydric", ]
    expect_equal(h$moyenne_ancien, 2)
    expect_equal(h$moyenne_actif, 5)
    expect_equal(h$ecart, 3)
    expect_equal(h$couverture_actif, 1)
    expect_false("trophic" %in% cmp$bande)
    expect_match(as.character(station_comparaison_ui(cmp, get_i18n("fr"))), "3,000")
  })
})

test_that("echec simule de la nouvelle copie : l'actif reste en place, rien n'est range", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    ct <- .fab_livrable("src")
    u <- .fab_ugf()[1, ]
    importer_livrable_station(ct, u, "projet")
    avant <- tools::md5sum(file.path("projet/station/sylvostation", c("gradients.tif", "station-gradients.json", "moyennes_ugf.csv")))
    testthat::local_mocked_bindings(moyenne_station_ugf = function(...) stop("echec simule"), .package = "nemeton")
    expect_error(importer_livrable_station(ct, u, "projet"), "echec simule")
    apres <- tools::md5sum(file.path("projet/station/sylvostation", c("gradients.tif", "station-gradients.json", "moyennes_ugf.csv")))
    expect_equal(unname(apres), unname(avant))
    expect_false(dir.exists("projet/station/sylvostation/anciens"))
    expect_false(any(grepl("^\\.import_", list.files("projet/station", all.files = TRUE))))
    expect_false(is.null(lire_livrable_station("projet")))
  })
})

test_that("un autre producteur est relu sans nom fige", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    ct <- .fab_livrable("src", producteur = "autre_outil")
    importer_livrable_station(ct, .fab_ugf()[1, ], "projet")
    r <- lire_livrable_station("projet")
    expect_equal(r$producteur, "autre_outil")
  })
})

test_that("date_calcul avec fractions de seconde : pas de NA (le schema du coeur n'en accepte pas, la lecture reste tolerante)", {
  skip_si_pas_de_coeur()
  expect_equal(format(.station_date_utc("2026-12-21T02:56:06.123456Z"), "%H:%M:%S"), "02:56:06")
  expect_equal(.station_horodatage("2026-12-21T02:56:06.789Z"), "20261221T025606Z")
  withr::with_tempdir({
    res <- importer_livrable_station(.fab_livrable("src"), .fab_ugf()[1, ], "projet")
    res$contrat$date_calcul <- "2026-12-21T02:56:06.789Z"
    fr <- station_mentions(res, get_i18n("fr"))
    expect_true(any(grepl("21/12/2026 03:56", fr)))
    expect_false(any(grepl("NA", fr)))
  })
})

test_that("mentions : trophic n'est pas une covariable", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    res <- importer_livrable_station(.fab_livrable("src"), .fab_ugf()[1, ], "projet")
    expect_true(any(grepl("trophic n'est pas une covariable", station_mentions(res, get_i18n("fr")))))
    expect_true(any(grepl("trophic band is not a covariate", station_mentions(res, get_i18n("en")))))
  })
})

# ---- Mission 315, reprise 1 ----

.deplacer_hors_copie <- function(u, res, i = 2L) {
  # Deplace l'UGF i pour qu'elle depasse de la copie (couverture ~ 1/3).
  g <- sf::st_geometry(u)[i]
  sf::st_geometry(u)[i] <- g + c(res$contrat$emprise$xmax - sf::st_bbox(g)[["xmax"]] + 140, 0)
  u
}

test_that("peremption (c) : couverture PASSEE sous 50 % apres l'import ; une UGF deja exclue a l'import n'est pas une raison", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    p <- .fab_projet()
    res <- lire_livrable_station("projet")
    res$moyennes$couverture[res$moyennes$ugf == "ug_b"] <- 0.3
    res$moyennes$exclue[res$moyennes$ugf == "ug_b"] <- TRUE
    expect_equal(nrow(station_peremption(res, p$ugf)$raisons), 0L)
    res <- lire_livrable_station("projet")
    per <- station_peremption(res, .deplacer_hors_copie(p$ugf, res))
    expect_true(all(c("geometrie", "couverture") %in% per$raisons$code))
    expect_equal(per$raisons$n[per$raisons$code == "couverture"], 1L)
    expect_false(per$commit_verifiable)
  })
})

test_that("peremption (b) commit connu different ; meme commit = a jour", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    p <- .fab_projet()
    res <- lire_livrable_station("projet")
    per2 <- station_peremption(res, p$ugf, commit_connu = "deadbee")
    expect_equal(per2$raisons$code, "commit")
    expect_true(per2$commit_verifiable)
    expect_equal(nrow(station_peremption(res, p$ugf, commit_connu = "95d7c84")$raisons), 0L)
  })
})

test_that("une UGF ajoutee est une raison distincte de la geometrie modifiee", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    p <- .fab_projet()
    res <- lire_livrable_station("projet")
    u <- p$ugf[1, ]; u$ug_id <- "ug_nouvelle"
    per <- station_peremption(res, rbind(p$ugf, u))
    expect_equal(per$raisons$code, "ajoutee")
    fr <- as.character(station_bandeau(res, per, get_i18n("fr")))
    expect_match(fr, "UGF ajout\u00e9e depuis l'import : 1 UGF")
    expect_match(as.character(station_bandeau(res, per, get_i18n("en"))), "Unit added since the import: 1 unit")
  })
})

test_that("livrable sans empreinte (import 313) : ligne visible, FR/EN", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    p <- .fab_projet()
    file.remove("projet/station/sylvostation/empreinte_ugf.json")
    res <- lire_livrable_station("projet")
    per <- station_peremption(res, p$ugf)
    expect_true(per$empreinte_absente)
    expect_match(as.character(station_bandeau(res, per, get_i18n("fr"))),
                 "Empreinte des UGF absente (import ant\u00e9rieur) : r\u00e9importer le livrable pour v\u00e9rifier la g\u00e9om\u00e9trie.", fixed = TRUE)
    expect_match(as.character(station_bandeau(res, per, get_i18n("en"))), "fingerprint missing", fixed = TRUE)
  })
})

test_that("a jour : les mentions disent que la version du producteur n'est pas connue", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    p <- .fab_projet()
    expect_true(any(grepl("ne peut pas \u00eatre connue sans le lancer", station_mentions(p$res, get_i18n("fr")))))
  })
})

test_that("les raisons ensemble : bandeau FR/EN, accord et singulier, resultats utilisables", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    p <- .fab_projet()
    res <- lire_livrable_station("projet")
    u <- rbind(.deplacer_hors_copie(p$ugf, res), .fab_ugf()[2, ])
    per <- station_peremption(res, u)
    expect_true(all(c("geometrie", "ajoutee", "emprise", "couverture") %in% per$raisons$code))
    fr <- as.character(station_bandeau(res, per, get_i18n("fr")))
    en <- as.character(station_bandeau(res, per, get_i18n("en")))
    expect_match(fr, "Couverture pass\u00e9e sous 50 % apr\u00e8s l'import : 2 UGF")
    expect_match(fr, "La comparaison utilise un livrable p\u00e9rim\u00e9")
    expect_match(fr, "seules les UGF")
    expect_false(grepl("<button|<input", fr))
    expect_match(en, "Geometry changed since the import: 1 unit\\.")
    expect_match(en, "outdated deliverable")
  })
})

test_that("un dossier de travail .import_x n'est jamais le livrable actif (une seule regle)", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    importer_livrable_station(.fab_livrable("src"), .fab_ugf()[1, ], "projet")
    dir.create("projet/station/.import_x")
    file.copy(list.files("projet/station/sylvostation", full.names = TRUE, pattern = "json$|csv$"),
              "projet/station/.import_x")
    Sys.setFileTime("projet/station/.import_x/moyennes_ugf.csv", Sys.time() + 100)
    expect_equal(.station_producteur_actif("projet"), "sylvostation")
    expect_equal(lire_livrable_station("projet")$producteur, "sylvostation")
    expect_equal(livrable_station_actif("projet")$producteur, "sylvostation")
  })
})

test_that("comparaison : les anciens sont tries par date, pas par nom (-10 apres -9)", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    importer_livrable_station(.fab_livrable("src"), .fab_ugf()[1, ], "projet")
    base <- "projet/station/sylvostation/anciens"
    for (n in c("20261221T025606Z", "20261221T025606Z-9", "20261221T025606Z-10")) {
      dir.create(file.path(base, n), recursive = TRUE)
      m <- utils::read.csv("projet/station/sylvostation/moyennes_ugf.csv")
      utils::write.csv(m, file.path(base, n, "moyennes_ugf.csv"), row.names = FALSE)
    }
    expect_equal(attr(comparer_livrables_station("projet"), "ancien"), "20261221T025606Z-10")
  })
})

test_that("import : legende_types.csv copiee a cote de type_station.tif, facultative (mission 326)", {
  skip_si_pas_de_coeur()
  withr::with_tempdir({
    ct <- .fab_livrable("src")
    res0 <- importer_livrable_station(ct, .fab_ugf()[1, ], "projet0")
    expect_false(file.exists("projet0/station/sylvostation/legende_types.csv"))
    expect_true(file.exists("projet0/station/sylvostation/type_station.tif"))
    writeLines(c('"id";"type";"azonal"', '1;"T1-H1-B1";FALSE'), "src/legende_types.csv")
    importer_livrable_station(ct, .fab_ugf()[1, ], "projet1")
    f <- "projet1/station/sylvostation/legende_types.csv"
    expect_true(file.exists(f))
    expect_equal(readLines(f), readLines("src/legende_types.csv"))
    expect_equal(.lire_legende_types("projet1/station/sylvostation")$type, "T1-H1-B1")
  })
})
