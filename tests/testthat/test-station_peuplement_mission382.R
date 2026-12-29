# Mission 382 : groupe "Peuplement", un livrable actif par producteur.

.p_raster <- function(noms, v = 1:2) {
  r <- terra::rast(nrows = 10, ncols = 10, xmin = 845000, xmax = 846000,
                   ymin = 6686000, ymax = 6687000, crs = "EPSG:2154", nlyrs = length(noms))
  terra::values(r) <- rep(v, length.out = 100 * length(noms))
  names(r) <- noms
  r
}

.p_ugf <- function() {
  g <- sf::st_as_sfc(sf::st_bbox(c(xmin = 845000, ymin = 6686000, xmax = 846000,
                                   ymax = 6687000), crs = sf::st_crs(2154)))
  sf::st_sf(ug_id = "u1", geometry = g)
}

# Livrable SOURCE (valeurs fictives). L'accord de cle est chiffre ici pour que le
# coeur publie le valide ; le cas `null` est teste a part.
.p_source <- function(producteur, bandes) {
  d <- tempfile(producteur)
  dir.create(d)
  terra::writeRaster(.p_raster(bandes), file.path(d, "gradients.tif"))
  jsonlite::write_json(list(
    version_schema = 1L, fichier = "gradients.tif", ser = "C20",
    emprise = list(xmin = 845000, ymin = 6686000, xmax = 846000, ymax = 6687000),
    masque = list(fichier = "m.gpkg", empreinte = strrep("a", 64)),
    grille = list(crs = "EPSG:2154", resolution_m = 100, nb_colonnes = 10, nb_lignes = 10,
                  xmin = 845000, ymax = 6687000),
    producteur = list(nom = producteur, version = "1.0", commit = "abcdef1"),
    date_calcul = "2026-12-01T10:00:00Z",
    validation = list(statut = "non_valide", accord_cle = list(valeur = 0.4, critere = 0.7),
                      part_extrapolee = 0.1),
    bandes = lapply(bandes, function(b) c(
      list(nom = b, sens = "test",
           avant_traitement = if (producteur == "sylvostation") "oui" else "non"),
      if (producteur == "sylvostation") list(unite = NULL) else list(unite = "m")))),
    file.path(d, "station-gradients.json"), auto_unbox = TRUE, pretty = TRUE, null = "null")
  d
}

.p_importer <- function(src, pp) {
  importer_livrable_station(file.path(src, "station-gradients.json"), .p_ugf(), pp)
}

.p_sylvo <- function() .p_source("sylvostation", c("trophic", "hydric"))
.p_typo <- function() {
  d <- .p_source("typopeuplement", c("h_pot", "h_pot_sd", "G"))
  types <- .p_raster(c("type", "appartenance", "type_second", "entre_deux"))
  v <- terra::values(types)
  v[, "appartenance"] <- 0.35
  terra::values(types) <- v
  terra::writeRaster(types, file.path(d, "type_peuplement.tif"))
  writeLines(c("valeur,code,libelle", "1,A,Futaie", "2,B,\"Taillis, <b>\""),
             file.path(d, "correspondance_types.csv"))
  d
}

test_that("les deux ordres d'import : la station reste sylvostation, peuplement a part", {
  resultats <- lapply(list(c("s", "t"), c("t", "s")), function(ordre) {
    pp <- withr::local_tempdir()
    for (k in ordre) {
      .p_importer(if (k == "s") .p_sylvo() else .p_typo(), pp)
      Sys.sleep(1.1)
    }
    act <- livrable_station_actif(pp)
    expect_identical(act$producteur, "sylvostation")
    expect_identical(lire_livrable_station(pp)$producteur, "sylvostation")
    expect_identical(livrable_peuplement_actif(pp)$producteur, "typopeuplement")
    act$moyennes[, c("ugf", "bande", "moyenne", "utilisable_covariable")]
  })
  expect_identical(resultats[[1]], resultats[[2]])
})

test_that("typopeuplement seul : aucun livrable de station ; aucune covariable", {
  pp <- withr::local_tempdir()
  res <- .p_importer(.p_typo(), pp)
  expect_null(livrable_station_actif(pp))
  expect_false(any(res$moyennes$utilisable_covariable))
})

test_that("reimport d'un producteur : l'autre n'est pas touche", {
  pp <- withr::local_tempdir()
  .p_importer(.p_sylvo(), pp)
  .p_importer(.p_typo(), pp)
  fic <- list.files(file.path(pp, "station", "sylvostation"), recursive = TRUE, full.names = TRUE)
  avant <- tools::md5sum(fic)
  res <- .p_importer(.p_typo(), pp)
  expect_false(is.null(res$ancien))
  expect_identical(tools::md5sum(fic), avant)
  expect_true(file.exists(file.path(res$ancien, "type_peuplement.tif")))
  cmp <- comparer_livrables_station(pp, "typopeuplement")
  expect_setequal(cmp$bande, c("h_pot", "h_pot_sd"))
})

test_that("couches peuplement : decimales gardees, legende, hauteurs en metres", {
  i18n <- get_i18n("fr")
  pp <- withr::local_tempdir()
  .p_importer(.p_typo(), pp)
  tif <- file.path(pp, "station", "typopeuplement", "type_peuplement.tif")
  expect_equal(unname(unlist(terra::global(terra::rast(tif)[["appartenance"]], "max"))), 0.35,
               tolerance = 1e-6)
  d <- station_couche_donnees(pp, "type_peuplement")
  expect_identical(d$libelles, c("Futaie", "Taillis, <b>"))
  m <- station_couche_sur_carte(leaflet::leaflet(), d, 0.7, i18n)
  expect_match(paste(unlist(m$x$calls), collapse = " "), "Taillis, &lt;b&gt;", fixed = TRUE)
  h <- station_couche_donnees(pp, "h_pot_sd")
  expect_true(h$ok)
  expect_match(as.character(station_clic_ui(list(valeur = 2, ugf = "u1"), h, i18n)), "2,000 m")
  tab <- as.character(station_tableau_ui(livrable_peuplement_actif(pp), .p_ugf(), i18n))
  expect_match(tab, "Hauteur potentielle \\(m\\)")
  expect_no_match(tab, ">G<|h_pot")
})

test_that("couches : deux groupes, absentes grisees avec leur raison", {
  i18n <- get_i18n("fr")
  pp <- withr::local_tempdir()
  .p_importer(.p_sylvo(), pp)
  cc <- station_couches(pp)
  html <- as.character(station_selecteur_ui("c", cc, "hydric", i18n))
  expect_match(html, "<h6>Station</h6>")
  expect_match(html, "<h6>Peuplement</h6>")
  expect_match(html, "Aucun livrable de typopeuplement")
  # Livrable sans types de peuplement (Marsannay, Couchey)
  src <- .p_typo()
  unlink(file.path(src, "type_peuplement.tif"))
  .p_importer(src, pp)
  expect_identical(station_couche_donnees(pp, "type_peuplement")$raison, "pas_de_types_peuplement")
  expect_true(station_couche_donnees(pp, "h_pot")$ok)
})

test_that("un import qui ne porte que types.tif dit le nom attendu et garde le reste", {
  for (src in list(.p_sylvo(), .p_source("typopeuplement", c("h_pot", "h_pot_sd")))) {
    pp <- withr::local_tempdir()
    file.create(file.path(src, "types.tif"))
    res <- .p_importer(src, pp)
    expect_true(res$types_ancien_nom)
    expect_true(file.exists(file.path(res$dossier, "gradients.tif")))
    expect_false(file.exists(file.path(res$dossier, "type_peuplement.tif")))
  }
})

test_that("accord_cle null : sans objet et la raison, echappee, sans NA", {
  ct <- list(producteur = list(nom = "typopeuplement", version = "1"), ser = "C20",
             date_calcul = "2026-12-01T10:00:00Z",
             validation = list(statut = "non_valide", accord_cle = NULL,
                               accord_cle_raison = "Pas de <cle>.", part_extrapolee = 0.1))
  res <- list(producteur = "typopeuplement", contrat = ct, exclues = character())
  for (lang in c("fr", "en")) {
    i18n <- get_i18n(lang)
    ms <- station_mentions(res, i18n)
    accord <- grep("<cle>", ms, value = TRUE)
    expect_length(accord, 1L)
    expect_match(accord, if (lang == "fr") "sans objet" else "not applicable")
    expect_false(any(grepl("\\bNA\\b", ms) | !nzchar(ms)))
    expect_match(as.character(htmltools::tags$li(accord)), "&lt;cle&gt;", fixed = TRUE)
    af <- station_affichage_mentions(list(ok = TRUE, res = res, libelles = "a"), list(), i18n)
    expect_true(accord %in% af)
  }
})

test_that("noms de bandes traduits ; phrase francaise absente de la legende anglaise", {
  en <- get_i18n("en")
  expect_identical(.station_nom_bande(c("trophic", "hydric"), en),
                   c("Trophic gradient", "Water gradient"))
  d <- list(id = "hydric", sens = "plus haut = plus humide", bande = "hydric")
  expect_no_match(as.character(.station_legende_gradient(d, c(1, 2), en)), "plus haut")
})

test_that("CarHab : la legende dit l'habitat", {
  p <- .carhab_palette(data.frame(code_physio = c("F1", "F2"), nom_physio = c("Hetraie", "Chenaie")))
  expect_identical(p$libelles, "F \u2014 Chenaie, Hetraie")
})

test_that("module : rien n'est lu onglet cache ; UGF creees apres l'ouverture", {
  lectures <- 0L
  ugf <- NULL
  testthat::local_mocked_bindings(
    get_project_path = function(id) tempdir(),
    .station_ugf_projet = function(project_id) { lectures <<- lectures + 1L; ugf },
    .station_libelles_ugf = function(projet, ids) ids,
    station_relance_finaliser = function(...) NULL,
    project_is_readonly = function(app_state) FALSE,
    .package = "nemetonshiny")
  app_state <- shiny::reactiveValues(project_id = "p1", current_project = list(a = 1),
                                     language = "fr")
  shiny::testServer(mod_station_server, args = list(app_state = app_state), {
    session$flushReact()
    expect_identical(lectures, 1L)
    expect_null(ugf_r())
    ugf <<- .p_ugf()
    app_state$current_project <- list(a = 2)
    session$flushReact()
    expect_identical(ugf_r()$ug_id, "u1")
  })
})

# L'onglet cache par le COMPORTEMENT : `clientData` remplace par des valeurs
# reactives (Shiny dit ainsi qu'une sortie est cachee).
.p_session <- function(cle) {
  s <- shiny::MockShinySession$new()
  v <- shiny::reactiveValues()
  v[[cle]] <- TRUE
  unlockBinding("clientData", s)
  s$clientData <- v
  s
}

test_that("Station : rien n'est lu onglet cache, tout l'est a l'ouverture", {
  lectures <- 0L
  testthat::local_mocked_bindings(
    get_project_path = function(id) tempdir(),
    .station_ugf_projet = function(project_id) { lectures <<- lectures + 1L; NULL },
    station_relance_finaliser = function(...) NULL,
    .package = "nemetonshiny")
  s <- .p_session("output_station-map_hidden")
  app_state <- shiny::reactiveValues(project_id = "p1", current_project = list(), language = "fr")
  shiny::withReactiveDomain(s, mod_station_server("station", app_state))
  s$flushReact()
  expect_identical(lectures, 0L)
  shiny::isolate(s$clientData[["output_station-map_hidden"]] <- FALSE)
  s$flushReact()
  expect_identical(lectures, 1L)
})

test_that("Evenements : les UGF ne sont lues qu'onglet ouvert", {
  lectures <- 0L
  testthat::local_mocked_bindings(
    ug_build_sf = function(...) { lectures <<- lectures + 1L; NULL },
    .package = "nemetonshiny")
  s <- .p_session("output_ev-map_hidden")
  app_state <- shiny::reactiveValues(current_project = list(path = tempdir()), language = "fr")
  shiny::withReactiveDomain(s, mod_monitoring_events_server("ev", app_state))
  s$flushReact()
  expect_identical(lectures, 0L)
  shiny::isolate(s$clientData[["output_ev-map_hidden"]] <- FALSE)
  s$flushReact()
  expect_identical(lectures, 1L)
})

test_that("nemeton trop ancien : le message demande la mise a jour, sans accuser le contrat", {
  err <- function(msg) structure(class = c("nemeton_station_invalide", "error", "condition"),
                                 list(message = msg, call = NULL))
  vieux <- err("Contrat invalide (1 \u00e9cart) :\n- /validation/accord_cle : type object attendu")
  for (lang in c("fr", "en")) {
    i18n <- get_i18n(lang)
    txt <- station_message_erreur(vieux, i18n)
    expect_match(txt, "2026.12.27", fixed = TRUE)
    expect_match(txt, "nemeton")
    expect_no_match(txt, "type object|sch\u00e9ma|schema")
    autre <- station_message_erreur(err("- /ser : type string attendu"), i18n)
    expect_no_match(autre, "2026.12.27", fixed = TRUE)
  }
})

test_that("aide d'import : une phrase par producteur, avec ses fichiers", {
  for (lang in c("fr", "en")) {
    ph <- strsplit(get_i18n(lang)$t("station_aide"), "(?<=\\.) ", perl = TRUE)[[1]]
    sylvo <- grep("sylvostation", ph, value = TRUE)
    typo <- grep("typopeuplement", ph, value = TRUE)
    expect_length(sylvo, 1L)
    expect_length(typo, 1L)
    for (f in c("gradients.tif", "incertitude.tif", "type_station.tif", "legende_types.csv"))
      expect_match(sylvo, f, fixed = TRUE)
    for (f in c("variables.tif", "type_peuplement.tif", "correspondance_types.csv"))
      expect_match(typo, f, fixed = TRUE)
  }
})

test_that("bandeau de peremption : le peuplement a son titre, sans parler de comparaison", {
  i18n <- get_i18n("fr")
  per <- list(raisons = data.frame(code = "geometrie", n = 1L, ugf = "u1"),
              commit_verifiable = FALSE, empreinte_absente = FALSE)
  res <- list(producteur = "typopeuplement", contrat = list())
  h <- as.character(station_bandeau(res, per, i18n))
  expect_match(h, "Livrable de peuplement p\u00e9rim\u00e9")
  expect_no_match(h, "comparaison")
  res$producteur <- "sylvostation"
  h <- as.character(station_bandeau(res, per, i18n))
  expect_match(h, "Livrable de station p\u00e9rim\u00e9")
  expect_match(h, "comparaison")
})

test_that("couche constante : une couleur, une valeur", {
  d <- list(ok = TRUE, id = "h_pot_sd", bande = "h_pot_sd",
            raster = .p_raster("h_pot_sd", 3))
  m <- station_couche_sur_carte(leaflet::leaflet(), d, 0.7, get_i18n("fr"))
  html <- paste(unlist(m$x$calls), collapse = " ")
  expect_no_match(html, "linear-gradient")
  expect_identical(lengths(regmatches(html, gregexpr("3,000", html))), 1L)
})

test_that("incertitude : \u00ab trophique \u00bb seulement si la bande l'est", {
  i18n <- get_i18n("fr")
  for (cas in list(list("sd_cv_trophic", TRUE), list("autre", FALSE))) {
    pp <- withr::local_tempdir()
    res <- .p_importer(.p_sylvo(), pp)
    terra::writeRaster(.p_raster(cas[[1]]), file.path(res$dossier, "incertitude.tif"))
    cc <- station_couches(pp)
    html <- as.character(station_selecteur_ui("c", cc, "incertitude", i18n))
    expect_identical(grepl("Incertitude du gradient trophique", html), cas[[2]])
    d <- station_couche_donnees(pp, "incertitude")
    leg <- as.character(.station_legende_gradient(d, c(1, 2), i18n))
    expect_identical(grepl("trophique", leg), cas[[2]])
  }
})

test_that("types de peuplement : la bande `type` par son nom, sinon la seule", {
  pp <- withr::local_tempdir()
  res <- .p_importer(.p_typo(), pp)
  f <- file.path(res$dossier, "type_peuplement.tif")
  ecrire <- function(r) terra::writeRaster(r, f, overwrite = TRUE)
  r <- .p_raster(c("appartenance", "type"), 1)
  r[["type"]] <- r[["type"]] + 1
  ecrire(r)
  expect_identical(station_couche_donnees(pp, "type_peuplement")$codes, 2L)
  ecrire(.p_raster("classe", 2))
  expect_identical(station_couche_donnees(pp, "type_peuplement")$codes, 2L)
  ecrire(.p_raster(c("a", "b"), 1))
  expect_false(station_couche_donnees(pp, "type_peuplement")$ok)
})
