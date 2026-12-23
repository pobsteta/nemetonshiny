# Mission 109 : l'app range le suivi sanitaire par source (`<dossier>_sen2cor` /
# `<dossier>_theia`), passe toujours la source au coeur, migre a l'ouverture du
# projet et demande avant de relancer RECONFORT. Arbres de fichiers factices ;
# le coeur est reel (migration, disposition, lecteurs) ou simule (lancements).

.arbre_s2 <- function(env = parent.frame()) {
  p <- withr::local_tempdir(.local_envir = env)
  jsonlite::write_json(list(), file.path(p, "metadata.json"), auto_unbox = TRUE)
  L <- file.path(p, "cache", "layers")
  dir.create(L, recursive = TRUE)
  list(p = p, L = L)
}

.raster_2154 <- function(f, v = 1) {
  r <- terra::rast(nrows = 3, ncols = 3, xmin = 800000, xmax = 800030,
                   ymin = 6500000, ymax = 6500030, crs = "EPSG:2154")
  terra::values(r) <- v
  terra::writeRaster(r, f, overwrite = TRUE)
}

# --- Migration a l'ouverture ---------------------------------------------------

test_that("la migration renomme les dossiers, ecrit le marqueur du coeur et un journal lisible", {
  a <- .arbre_s2()
  dir.create(file.path(a$L, "sentinel2", "S2A_20250101"), recursive = TRUE)
  dir.create(file.path(a$L, "fordead_theia", "zone_1"), recursive = TRUE)
  res <- nemetonshiny:::.source_s2_migrer_projet(a$p)
  expect_identical(res$etat, "ok")
  expect_equal(res$n_renomme, 2L)   # sentinel2 -> par source ; fordead_theia -> fordead/theia (mission 189)
  expect_true(dir.exists(file.path(a$L, "sentinel2_sen2cor", "S2A_20250101")))
  expect_true(dir.exists(file.path(a$L, "fordead", "theia", "zone_1")))
  expect_false(dir.exists(file.path(a$L, "sentinel2")))
  expect_identical(nemeton::s2_disposition_projet(a$L), "par_source")
  # Journal relatif au projet, lisible.
  expect_identical(res$chemin_journal, "cache/layers/migration_source_s2_journal.json")
  expect_true(file.exists(file.path(a$p, res$chemin_journal)))
  # Rien n'est supprime ; un second passage ne fait rien (marqueur).
  again <- nemetonshiny:::.source_s2_migrer_projet(a$p)
  expect_identical(again$etat, "ok")
  expect_equal(again$n_renomme, 0L)
  # L'option du coeur n'est pas restee allumee.
  expect_false(isTRUE(getOption("nemeton.dossiers_par_source")))
})

test_that("un projet neuf (sans cache) recoit son marqueur sans fabriquer de dossier de source", {
  p <- withr::local_tempdir()
  res <- nemetonshiny:::.source_s2_migrer_projet(p)
  expect_identical(res$etat, "ok")
  L <- file.path(p, "cache", "layers")
  expect_identical(nemeton::s2_disposition_projet(L), "par_source")
  expect_length(list.dirs(L, recursive = FALSE), 0L)
})

test_that("la source du dernier ingest FAST (temoin) guide la migration des caches FAST", {
  a <- .arbre_s2()
  dir.create(file.path(a$L, "sentinel2"))
  jsonlite::write_json(list(source_s2 = "theia"),
                       file.path(a$L, "sentinel2", "app_source_s2_fast.json"),
                       auto_unbox = TRUE)
  expect_identical(nemetonshiny:::.source_s2_source_fast_ancienne(a$L), "theia")
  vu <- NULL
  testthat::local_mocked_bindings(
    s2_migrer_dossiers_source = function(cache_layers_dir, source_fast = NULL, ...) {
      vu <<- list(source_fast = source_fast, ...)
      data.frame(dossier = character(), action = character())
    }, s2_disposition_projet = function(...) "par_source", .package = "nemeton")
  nemetonshiny:::.source_s2_migrer_projet(a$p)
  expect_identical(vu$source_fast, "theia")
  expect_true(vu$force)
})

test_that("un conflit : etat incomplet, avertissement avec resume et journal relatif, lancements bloques", {
  a <- .arbre_s2()
  dir.create(file.path(a$L, "fordead", "zone_1"), recursive = TRUE)
  writeLines("ancien", file.path(a$L, "fordead", "zone_1", "x.txt"))
  dir.create(file.path(a$L, "fordead_sen2cor", "zone_1"), recursive = TRUE)
  writeLines("autre", file.path(a$L, "fordead_sen2cor", "zone_1", "x.txt"))
  res <- nemetonshiny:::.source_s2_migrer_projet(a$p)
  expect_identical(res$etat, "incomplet")
  expect_gte(res$problemes[["conflit"]], 1L)
  expect_identical(nemeton::s2_disposition_projet(a$L), "ancienne")
  # Rien n'est supprime : l'ancien fichier est toujours la.
  expect_true(file.exists(file.path(a$L, "fordead", "zone_1", "x.txt")))
  expect_true(nemetonshiny:::.source_s2_lancement_bloque(res))
  expect_true(file.exists(file.path(a$p, res$chemin_journal)))
  for (lg in c("fr", "en")) {
    i18n <- get_i18n(lg)
    w <- nemetonshiny:::.source_s2_migration_avertissement(res, i18n)
    expect_match(w, "cache/layers/migration_source_s2_journal.json", fixed = TRUE)
    expect_match(w, "1", fixed = TRUE)
  }
  expect_match(nemetonshiny:::.source_s2_migration_avertissement(res, get_i18n("fr")),
               "conflit", fixed = TRUE)
  expect_match(nemetonshiny:::.source_s2_migration_avertissement(res, get_i18n("en")),
               "conflict", fixed = TRUE)
})

test_that("une erreur du coeur : etat erreur, message, lancements bloques", {
  a <- .arbre_s2()
  testthat::local_mocked_bindings(
    s2_migrer_dossiers_source = function(...) stop("disque plein"),
    .package = "nemeton")
  res <- nemetonshiny:::.source_s2_migrer_projet(a$p)
  expect_identical(res$etat, "erreur")
  expect_true(nemetonshiny:::.source_s2_lancement_bloque(res))
  expect_match(nemetonshiny:::.source_s2_migration_avertissement(res, get_i18n("fr")),
               "disque plein", fixed = TRUE)
})

test_that("le toast resume les dossiers renommes ou fusionnes, FR et EN, et se tait sinon", {
  res <- list(etat = "ok", n_renomme = 3L, n_fusionne = 1L)
  expect_match(nemetonshiny:::.source_s2_migration_resume(res, get_i18n("fr")),
               "3 renomm.*1 fusionn", perl = TRUE)
  expect_match(nemetonshiny:::.source_s2_migration_resume(res, get_i18n("en")),
               "3 renamed, 1 merged", fixed = TRUE)
  expect_null(nemetonshiny:::.source_s2_migration_resume(
    list(etat = "ok", n_renomme = 0L, n_fusionne = 0L), get_i18n("fr")))
  expect_false(nemetonshiny:::.source_s2_lancement_bloque(res))
  expect_false(nemetonshiny:::.source_s2_lancement_bloque(NULL))
  # mission 193 : un projet en lecture seule bloque les lancements
  expect_true(nemetonshiny:::.source_s2_lancement_bloque(list(etat = "lecture_seule")))
})

test_that("la migration part UNE fois par projet ouvert, pas a chaque reaffectation", {
  appels <- character(0)
  notes <- character(0)
  testthat::local_mocked_bindings(
    showNotification = function(ui, ...) { notes <<- c(notes, as.character(ui)); invisible("id") },
    .package = "shiny")
  migrer <- function(chemin) {
    appels <<- c(appels, chemin)
    list(etat = "incomplet", n_renomme = 2L, n_fusionne = 0L,
         problemes = c(conflit = 1L, occupe = 0L, lien = 0L, echec = 0L),
         chemin_journal = "cache/layers/migration_source_s2_journal.json")
  }
  app_state <- shiny::reactiveValues(language = "fr", current_project = NULL,
                                     readonly = FALSE, source_s2_migration = NULL)
  shiny::testServer(function(input, output, session) {
    nemetonshiny:::.source_s2_observer_ouverture(
      app_state, migrer = migrer, vivants = function(...) character(0))
  }, {
    app_state$current_project <- list(path = "/p/un", metadata = list())
    session$flushReact()
    expect_equal(appels, "/p/un")
    expect_identical(app_state$source_s2_migration$etat, "incomplet")
    expect_identical(app_state$source_s2_migration$path, "/p/un")
    # Reaffectation du meme projet (metadonnees changees) : rien ne repart.
    app_state$current_project <- list(path = "/p/un", metadata = list(source_s2 = "theia"))
    session$flushReact()
    app_state$current_project <- list(path = "/p/un", metadata = list(source_s2 = "theia"), x = 1)
    session$flushReact()
    expect_equal(appels, "/p/un")
    # Un autre projet, puis le premier rouvert : une migration chacun.
    app_state$current_project <- list(path = "/p/deux")
    session$flushReact()
    app_state$current_project <- NULL
    session$flushReact()
    expect_null(app_state$source_s2_migration)
    app_state$current_project <- list(path = "/p/un")
    session$flushReact()
    expect_equal(appels, c("/p/un", "/p/deux", "/p/un"))
  })
  # Toast de resume (2 renommes) et avertissement persistant du conflit.
  expect_true(any(grepl("2 renomm", notes)))
  expect_true(any(grepl("conflit", notes)))
})

test_that("pas de migration pendant qu'une methode tourne, ni sur un projet en lecture seule", {
  appels <- 0L
  testthat::local_mocked_bindings(
    showNotification = function(ui, ...) invisible("id"), .package = "shiny")
  migrer <- function(chemin) { appels <<- appels + 1L; list(etat = "ok", n_renomme = 0L, n_fusionne = 0L) }
  app_state <- shiny::reactiveValues(language = "fr", current_project = NULL,
                                     readonly = FALSE, source_s2_migration = NULL)
  shiny::testServer(function(input, output, session) {
    nemetonshiny:::.source_s2_observer_ouverture(
      app_state, migrer = migrer, vivants = function(chemin) if (chemin == "/p/vivant") "fordead" else character(0))
  }, {
    app_state$current_project <- list(path = "/p/vivant")
    session$flushReact()
    expect_identical(app_state$source_s2_migration$etat, "occupe")
    expect_true(nemetonshiny:::.source_s2_lancement_bloque(app_state$source_s2_migration))
    app_state$readonly <- TRUE
    app_state$current_project <- list(path = "/p/lecture")
    session$flushReact()
    expect_identical(app_state$source_s2_migration$etat, "lecture_seule")
    expect_equal(appels, 0L)
  })
})

# --- Chemins par source, sans creation en lecture ------------------------------

test_that("FAST, FORDEAD, ICD : cache, sortie et marqueur dans le dossier de la source", {
  a <- .arbre_s2()
  proj <- list(path = a$p, metadata = list(source_s2 = "theia"))
  norm <- function(x) normalizePath(x, winslash = "/", mustWork = FALSE)
  cd <- nemetonshiny:::.resolve_s2_cache_dir(proj, "fordead", creer = TRUE)
  expect_identical(cd, norm(file.path(a$L, "sentinel2_theia")))
  expect_true(dir.exists(cd))
  out <- nemetonshiny:::.resolve_fordead_output_dir(proj, 4)
  expect_identical(out, norm(file.path(a$L, "fordead_theia", "output_zone_4")))
  expect_identical(nemetonshiny:::.fast_alert_cache_dir(a$p, "theia"),
                   file.path(a$L, "fast_alert_theia"))
  expect_identical(nemetonshiny:::.fast_alert_mask_cache_dir(a$p, "sen2cor"),
                   file.path(a$L, "fast_alert_mask_sen2cor"))
  expect_identical(nemetonshiny:::.icd_result_dir(a$p, "theia"),
                   file.path(a$L, "icd_theia"))
  expect_false(dir.exists(file.path(a$L, "icd_theia")))   # lire ne cree rien
  expect_true(dir.exists(dirname(
    nemetonshiny:::.moteur_sante_marker_path(a$p, "icd", "theia", creer = TRUE))))
  # Aucun dossier de l'ancienne disposition n'a ete fabrique.
  expect_false(any(c("sentinel2", "fordead", "icd", "fast_alert") %in% list.files(a$L)))
})

test_that("un dossier de source vide cree au rendu ne fausse plus la lecture (M1)", {
  a <- .arbre_s2()
  proj <- list(path = a$p, metadata = list())
  # Rendre l'indice / lire ne cree rien.
  nemetonshiny:::.resolve_s2_cache_dir(proj)
  nemetonshiny:::.source_s2_info_projet("fast", proj)
  nemetonshiny:::.source_s2_fast_bandes(a$p, NULL)
  expect_length(list.files(a$L), 0L)
})

# --- Lancements : la source et des chemins suffixes, pour chaque methode ------

test_that("les trois moteurs et FAST recoivent source_s2 ET des chemins de cette source", {
  a <- .arbre_s2()
  for (choix in list(NULL, "theia", "sen2cor")) {
    proj <- list(path = a$p, metadata = if (is.null(choix)) list() else list(source_s2 = choix))
    for (m in c("fast", "fordead", "icd", "reconfort")) {
      src <- nemetonshiny:::.source_s2_declaree(m, choix)
      args <- nemetonshiny:::.source_s2_args(choix, m)
      expect_identical(args$source_s2, src)
      d <- nemetonshiny:::.source_s2_dossier_methode(m, a$p, choix)
      expect_true(endsWith(d, paste0("_", src)), info = paste(m, choix))
    }
  }
})

test_that("le lancement RECONFORT n'ecrit jamais dans l'ancien dossier reconfort", {
  a <- .arbre_s2()
  # Racine donnee au coeur : sans suffixe (il en tire `reconfort_<source>`) ; le
  # dossier de travail est dans le dossier de la source.
  expect_identical(nemetonshiny:::.reconfort_cache_dir_coeur(a$p),
                   file.path(a$L, "reconfort"))
  expect_false(dir.exists(file.path(a$L, "reconfort")))
})

# --- Aucun dir.exists ne coupe le coeur ----------------------------------------

test_that("les lecteurs sont appeles sans test d'existence, avec la source et l'option du coeur", {
  a <- .arbre_s2()   # aucun dossier fordead / reconfort : le coeur doit etre appele
  vu <- list()
  testthat::local_mocked_bindings(
    read_fordead_dieback_mask = function(con, zone_id, run_id = NULL, cache_dir = NULL,
                                         apply_zone_mask = TRUE, mask_polygon = NULL,
                                         source_s2 = NULL) {
      vu$fordead <<- list(cache_dir = cache_dir, source_s2 = source_s2,
                          option = getOption("nemeton.dossiers_par_source"))
      NULL
    },
    read_reconfort_alert_mask = function(con, zone_id, run_id = NULL, cache_dir = NULL,
                                         apply_zone_mask = TRUE, mask_polygon = NULL,
                                         source_s2 = NULL) {
      vu$reconfort <<- list(cache_dir = cache_dir, source_s2 = source_s2,
                            option = getOption("nemeton.dossiers_par_source"))
      NULL
    },
    find_zones_by_project = function(...) stop("pas de base"),
    .package = "nemeton")
  proj <- list(id = "x", path = a$p, metadata = list(source_s2 = "sen2cor"))
  nemetonshiny:::.read_categorical_mask_chain(NULL, proj, 1, "FORDEAD")
  nemetonshiny:::.read_categorical_mask_chain(NULL, proj, 1, "RECONFORT")
  expect_identical(vu$fordead$cache_dir, file.path(a$L, "fordead_sen2cor"))
  expect_identical(vu$fordead$source_s2, "sen2cor")
  expect_true(vu$fordead$option)
  expect_identical(vu$reconfort$cache_dir, file.path(a$L, "reconfort"))
  expect_identical(vu$reconfort$source_s2, "sen2cor")
  expect_true(vu$reconfort$option)
})

test_that("aucun appelant ne teste l'existence d'un dossier de methode avant le coeur", {
  for (f in c("mod_monitoring_reconfort_map.R", "mod_monitoring_fordead_map.R",
              "service_validation_sampling.R", "mod_validation_sampling.R",
              "mod_monitoring_icd.R")) {
    src <- chemin_source("R", f)
    skip_sans_sources(src)
    txt <- readLines(src, warn = FALSE)
    txt <- txt[!grepl("^\\s*#", txt)]
    expect_false(any(grepl("dir\\.exists\\(cd\\)", txt)), info = f)
    expect_false(any(grepl("file\\.path\\([a-z.$]*path, \"cache\", \"layers\", \"(fordead|reconfort)\"",
                           txt)), info = f)
  }
})

# --- Repli : une carte et une serie servies par l'autre source -----------------

test_that("FORDEAD servi par l'autre source : le coeur etiquete, la ligne le dit (FR et EN)", {
  a <- .arbre_s2()
  nemetonshiny:::.source_s2_migrer_projet(a$p)            # pose le marqueur
  zd <- file.path(a$L, "fordead_sen2cor", "zone_1")
  dir.create(zd, recursive = TRUE)
  .raster_2154(file.path(zd, "dieback_mask_20260101T000000.tif"))
  proj <- list(id = "x", path = a$p, metadata = list(source_s2 = "theia"))
  testthat::local_mocked_bindings(
    find_zones_by_project = function(...) stop("pas de base"), .package = "nemeton")
  r <- nemetonshiny:::.read_categorical_mask_chain(NULL, proj, 1, "FORDEAD")
  expect_false(is.null(r$raster))
  lect <- nemetonshiny:::.source_s2_lecture(r$raster)
  expect_identical(lect, list(source = "sen2cor", repli = TRUE))
  info <- nemetonshiny:::.source_s2_info_projet("fordead", proj, 1, lecture = lect)
  fr <- paste(as.character(nemetonshiny:::.source_s2_ligne_ui(info, get_i18n("fr"))), collapse = "")
  expect_match(fr, "Sen2Cor \u2014 repli : THEIA (MAJA) indisponible", fixed = TRUE)
  en <- paste(as.character(nemetonshiny:::.source_s2_ligne_ui(info, get_i18n("en"))), collapse = "")
  expect_match(en, "Sen2Cor \u2014 fallback: THEIA (MAJA) unavailable", fixed = TRUE)
  # La source declaree a le resultat : pas de repli.
  zd2 <- file.path(a$L, "fordead_theia", "zone_1")
  dir.create(zd2, recursive = TRUE)
  .raster_2154(file.path(zd2, "dieback_mask_20260102T000000.tif"))
  r2 <- nemetonshiny:::.read_categorical_mask_chain(NULL, proj, 1, "FORDEAD")
  expect_identical(nemetonshiny:::.source_s2_lecture(r2$raster),
                   list(source = "theia", repli = FALSE))
})

test_that("le masque FAST : l'etiquette du fichier prime, repli dit quand elle contredit la source declaree", {
  a <- .arbre_s2()
  nemetonshiny:::.source_s2_migrer_projet(a$p)
  zd <- file.path(a$L, "fast", "alert_mask_sen2cor", "zone_1")
  dir.create(zd, recursive = TRUE)
  f <- file.path(zd, "fast_alert_NDVI_count_abc.tif")
  .raster_2154(f)
  r <- terra::rast(f); terra::metags(r) <- c(source_s2 = "theia")
  tmp <- tempfile(fileext = ".tif"); terra::writeRaster(r, tmp)
  file.copy(tmp, f, overwrite = TRUE)
  lect <- nemetonshiny:::.source_s2_lecture_masque_fast(a$p, 1, f, "sen2cor")
  expect_identical(lect, list(source = "theia", repli = TRUE))
  proj <- list(path = a$p, metadata = list(source_s2 = "sen2cor"))
  info <- nemetonshiny:::.source_s2_info_projet("fast", proj, lecture = lect)
  fr <- paste(as.character(nemetonshiny:::.source_s2_ligne_ui(info, get_i18n("fr"))), collapse = "")
  expect_match(fr, "THEIA (MAJA) \u2014 source d\u00e9clar\u00e9e : Sen2Cor", fixed = TRUE)
})

# --- RECONFORT : fenetre quand un resultat existe ------------------------------

.pose_run_reconfort <- function(L, source, zone = 1L, annee = 2025L,
                                run_id = "20250901T100000") {
  zd <- file.path(L, paste0("reconfort_", source), sprintf("zone_%d", zone))
  dir.create(zd, recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(list(run_id = run_id, s2_year = annee, source_s2 = source),
                       file.path(zd, sprintf("reconfort_run_%s.json", run_id)),
                       auto_unbox = TRUE)
}

test_that("reconfort_resultat_existant : la source demandee, puis seulement l'autre", {
  a <- .arbre_s2()
  expect_null(nemetonshiny:::.reconfort_existant(a$p, 1, 2025, "theia")$meme)
  .pose_run_reconfort(a$L, "theia")
  ex <- nemetonshiny:::.reconfort_existant(a$p, 1, 2025, "theia")
  expect_identical(ex$meme$run_id, "20250901T100000")
  expect_null(ex$autre)
  # Autre annee ou autre zone : rien.
  expect_null(nemetonshiny:::.reconfort_existant(a$p, 1, 2024, "theia")$meme)
  expect_null(nemetonshiny:::.reconfort_existant(a$p, 2, 2025, "theia")$meme)
  # Seule l'autre source a un resultat.
  ex2 <- nemetonshiny:::.reconfort_existant(a$p, 1, 2025, "sen2cor")
  expect_null(ex2$meme)
  expect_identical(ex2$autre$source, "theia")
})

test_that("la date de la fenetre : heure de Paris, 1er du mois, FR et EN", {
  t <- as.POSIXct("2025-09-01 10:00:00", tz = "Europe/Paris")
  expect_identical(nemetonshiny:::.date_paris_lisible(t, get_i18n("fr")),
                   "1er septembre 2025 \u00e0 10 h 00, heure de Paris")
  expect_identical(nemetonshiny:::.date_paris_lisible(t, get_i18n("en")),
                   "1 September 2025 at 10:00, Paris time")
  t2 <- as.POSIXct("2025-12-03 09:05:00", tz = "Europe/Paris")
  expect_identical(nemetonshiny:::.date_paris_lisible(t2, get_i18n("fr")),
                   "3 d\u00e9cembre 2025 \u00e0 9 h 05, heure de Paris")
  # Un instant UTC est converti a Paris (ete : +2 h).
  u <- as.POSIXct("2025-09-01 08:00:00", tz = "UTC")
  expect_identical(nemetonshiny:::.date_paris_lisible(u, get_i18n("fr")),
                   "1er septembre 2025 \u00e0 10 h 00, heure de Paris")
})

.html_modale <- function(m) paste(as.character(m), collapse = " ")

test_that("fenetre RECONFORT, resultat dans la source : trois boutons, couleurs de la decision", {
  ex <- list(meme = data.frame(run_id = "20250901T100000",
                               date = as.POSIXct("2025-09-01 10:00:00", tz = "Europe/Paris"),
                               source = "theia"), autre = NULL)
  for (lg in c("fr", "en")) {
    i18n <- get_i18n(lg)
    h <- .html_modale(nemetonshiny:::.reconfort_modale_existant(ex, 2025L, "theia", i18n, identity))
    expect_match(h, "btn btn-secondary", fixed = TRUE)                  # Annuler : brun
    expect_match(h, "id=\"reconfort_modal_afficher\"[^>]*btn-outline-primary|btn-outline-primary[^>]*id=\"reconfort_modal_afficher\"", perl = TRUE)
    expect_match(h, "id=\"reconfort_modal_relancer\"[^>]*btn-warning|btn-warning[^>]*id=\"reconfort_modal_relancer\"", perl = TRUE)
    expect_false(grepl("reconfort_modal_lancer_autre", h, fixed = TRUE))
    expect_match(h, i18n$t("cancel"), fixed = TRUE)
  }
  h <- .html_modale(nemetonshiny:::.reconfort_modale_existant(ex, 2025L, "theia", get_i18n("fr"), identity))
  expect_match(h, "Un r\u00e9sultat existe pour cette zone, l'ann\u00e9e 2025 et la source THEIA (MAJA), calcul\u00e9 le 1er septembre 2025 \u00e0 10 h 00, heure de Paris.", fixed = TRUE)
  expect_match(h, "Afficher l'existant", fixed = TRUE)
  expect_match(h, "Relancer", fixed = TRUE)
  h <- .html_modale(nemetonshiny:::.reconfort_modale_existant(ex, 2025L, "theia", get_i18n("en"), identity))
  expect_match(h, "computed on 1 September 2025 at 10:00, Paris time.", fixed = TRUE)
})

test_that("fenetre RECONFORT, seule l'autre source a un resultat : dit-le, un seul bouton Lancer en", {
  ex <- list(meme = NULL, autre = data.frame(run_id = "20250901T100000", source = "sen2cor"))
  h <- .html_modale(nemetonshiny:::.reconfort_modale_existant(ex, 2025L, "theia", get_i18n("fr"), identity))
  expect_match(h, "Aucun r\u00e9sultat THEIA (MAJA) pour cette zone et cette ann\u00e9e ; un r\u00e9sultat Sen2Cor existe.", fixed = TRUE)
  expect_match(h, "Lancer en THEIA (MAJA)", fixed = TRUE)
  expect_false(grepl("reconfort_modal_afficher", h, fixed = TRUE))   # pas d'affichage de l'autre
  expect_false(grepl("reconfort_modal_relancer", h, fixed = TRUE))
  h <- .html_modale(nemetonshiny:::.reconfort_modale_existant(ex, 2025L, "sen2cor", get_i18n("en"), identity))
  expect_match(h, "No Sen2Cor result for this zone and year; a Sen2Cor result exists.", fixed = TRUE)
  expect_match(h, "Run with Sen2Cor", fixed = TRUE)
})

# --- i18n ------------------------------------------------------------------------

test_that("les cles de la mission 109 existent en FR et EN, 30 caracteres au plus", {
  cles <- c(sprintf("mois_%02d", 1:12), "date_paris_fmt", "s2_mig_restes",
            "s2_lue_repli", "s2_lue_declaree", "s2_mig_resume", "s2_mig_occupe",
            "s2_mig_erreur", "s2_mig_sans_journal", "s2_mig_incomplete",
            "s2_mig_lancements_bloques", "reconfort_existant_titre",
            "reconfort_existant_texte", "reconfort_existant_autre",
            "reconfort_btn_afficher", "reconfort_btn_relancer",
            "reconfort_btn_lancer_en", "reconfort_existant_affiche")
  expect_true(all(nchar(cles) <= 30L))
  for (k in cles) {
    expect_true(all(c("fr", "en") %in% names(TRANSLATIONS[[k]])), info = k)
    expect_true(nzchar(TRANSLATIONS[[k]]$fr) && nzchar(TRANSLATIONS[[k]]$en), info = k)
  }
})

# --- Fichiers de R : jamais de caractere non ASCII ------------------------------

test_that("les fichiers R de la mission restent ASCII (hors utils_i18n deja echappe)", {
  for (f in c("service_source_s2.R", "service_monitoring.R", "service_icd.R",
              "mod_monitoring.R", "mod_monitoring_fast_alerts.R",
              "mod_monitoring_reconfort_map.R", "mod_monitoring_fordead_map.R",
              "service_validation_sampling.R", "mod_validation_sampling.R")) {
    src <- chemin_source("R", f)
    skip_sans_sources(src)
    txt <- readLines(src, warn = FALSE, encoding = "UTF-8")
    expect_false(any(grepl("[^\x01-\x7F]", txt, perl = TRUE, useBytes = TRUE)), info = f)
  }
})

# --- Module de suivi : fenetre RECONFORT, lancement enchaine, migration ----------

.fausse_tache_109 <- function() {
  st <- new.env(parent = emptyenv()); st$calls <- list()
  list(invoke = function(...) { st$calls[[length(st$calls) + 1L]] <- list(...); invisible(NULL) },
       result = function() NULL, status = function() "initial",
       .calls = function() st$calls)
}

.lance_module_109 <- function(project, expr, migration = NULL, reconfort = .fausse_tache_109()) {
  modales <- list(); retirees <- 0L; notes <- character(0)
  testthat::local_mocked_bindings(
    showNotification = function(ui, ...) { notes <<- c(notes, paste(as.character(ui), collapse = " ")); invisible("id") },
    showModal = function(ui, ...) { modales[[length(modales) + 1L]] <<- paste(as.character(ui), collapse = " ") },
    removeModal = function(...) { retirees <<- retirees + 1L },
    .package = "shiny")
  testthat::local_mocked_bindings(
    reconfort_year_bounds = function(...) list(min = 2016L, max = 2025L, default = 2025L),
    .package = "nemeton")
  app_state <- shiny::reactiveValues(language = "fr", current_project = project,
                                     source_s2_migration = migration)
  testthat::with_mocked_bindings(
    get_monitoring_db_connection = function(...) NULL,
    close_monitoring_db_connection = function(con) invisible(TRUE),
    run_ingestion_async = function() .fausse_tache_109(),
    run_fordead_async = function() .fausse_tache_109(),
    run_reconfort_async = function() reconfort,
    .capped_marker_alive = function(...) NULL,
    shiny::testServer(mod_monitoring_server, args = list(app_state = app_state), {
      session$flushReact()
      expr(session, input, app_state, environment())
    }))
  list(modales = modales, notes = notes, retirees = retirees, tache = reconfort)
}

test_that("RECONFORT : un resultat existe -> fenetre, pas de lancement ; Relancer lance dans le dossier de la source", {
  a <- .arbre_s2()
  .pose_run_reconfort(a$L, "theia")
  proj <- list(id = "p", path = a$p, metadata = list(name = "P"))
  r <- .lance_module_109(proj, expr = function(session, input, app_state, env) {
    session$setInputs(zone_fast = "1", zone_fordead = "1", zone_reconfort = "1", zone_icd = "1", reconfort_s2_year = 2025L)
    expect_false(get(".invoke_reconfort", envir = env)(zone_id = 1L))
    expect_length(get("reconfort_task", envir = env)$.calls(), 0L)
    session$setInputs(reconfort_modal_relancer = 1L)
  })
  expect_length(r$modales, 1L)
  expect_match(r$modales[[1]], "reconfort_modal_relancer", fixed = TRUE)
  appels <- r$tache$.calls()
  expect_length(appels, 1L)
  expect_identical(appels[[1]]$source_s2, NULL)           # pas de choix : defaut de la methode
  expect_false(appels[[1]]$skip_ingest)                   # le coeur repond FALSE (rien a reprendre)
  expect_identical(appels[[1]]$cache_dir, file.path(a$L, "reconfort"))
  expect_identical(appels[[1]]$output_dir, file.path(a$L, "reconfort_theia", "output_zone_1"))
  expect_match(appels[[1]]$marker_path, "reconfort_theia/engine_run.json", fixed = TRUE)
  expect_false(dir.exists(file.path(a$L, "reconfort")))
})

# --- Mission 133 : la reprise est decidee par le coeur -------------------------

.relance_133 <- function(reponse, source = "theia", choisie = TRUE) {
  a <- .arbre_s2()
  .pose_run_reconfort(a$L, source)
  meta <- list(name = "P")
  if (isTRUE(choisie)) meta$source_s2 <- source
  proj <- list(id = "p", path = a$p, metadata = meta)
  vus <- list()
  testthat::local_mocked_bindings(
    reconfort_reprise_possible = function(output_dir, s2_year, source_s2 = NULL, tiles = NULL) {
      vus[[length(vus) + 1L]] <<- list(output_dir = output_dir, s2_year = s2_year,
                                       source_s2 = source_s2, tiles = tiles)
      reponse
    },
    .package = "nemeton")
  r <- .lance_module_109(proj, expr = function(session, input, app_state, env) {
    session$setInputs(zone_fast = "1", zone_fordead = "1", zone_reconfort = "1", zone_icd = "1", reconfort_s2_year = 2025L)
    get(".invoke_reconfort", envir = env)(zone_id = 1L)
    session$setInputs(reconfort_modal_relancer = 1L)
  })
  list(appels = r$tache$.calls(), vus = vus, a = a)
}

test_that("Relancer : skip_ingest suit la reponse du coeur, TRUE", {
  x <- .relance_133(TRUE)
  expect_length(x$appels, 1L)
  expect_true(x$appels[[1]]$skip_ingest)
})

test_that("Relancer : skip_ingest suit la reponse du coeur, FALSE avec raison", {
  x <- .relance_133(structure(FALSE, reason = "autre source"))
  expect_length(x$appels, 1L)
  expect_false(x$appels[[1]]$skip_ingest)
})

test_that("Relancer transmet la source du lancement et le dossier, jamais les tuiles", {
  x <- .relance_133(TRUE, source = "sen2cor")
  expect_length(x$vus, 1L)
  expect_identical(x$vus[[1]]$source_s2, "sen2cor")
  expect_identical(x$vus[[1]]$s2_year, 2025L)
  expect_null(x$vus[[1]]$tiles)
  expect_identical(x$vus[[1]]$output_dir,
                   file.path(x$a$L, "reconfort_sen2cor", "output_zone_1"))
})

test_that("Relancer sans source choisie transmet la source par defaut resolue, jamais NULL", {
  x <- .relance_133(TRUE, source = "theia", choisie = FALSE)
  expect_null(project_source_s2(list(name = "P")))
  expect_length(x$vus, 1L)
  expect_identical(x$vus[[1]]$source_s2, .source_s2_declaree("reconfort", NULL))
  expect_identical(x$vus[[1]]$source_s2, "theia")
  expect_identical(x$vus[[1]]$output_dir,
                   file.path(x$a$L, "reconfort_theia", "output_zone_1"))
})

test_that("l'app ne lit plus extracted/ ni run_meta.json pour decider de la reprise", {
  # Sources absentes sous R CMD check (paquet installe) : meme garde que
  # test-arret_moteurs_plafonnes.R.
  skip_if_not(file.exists(testthat::test_path("..", "..", "R", "mod_monitoring.R")),
              "sources R absentes (R CMD check)")
  lire <- function(f) paste(readLines(testthat::test_path("..", "..", "R", f), warn = FALSE),
                            collapse = "\n")
  src <- lire("mod_monitoring.R")
  expect_false(grepl("run_meta.json", src, fixed = TRUE))
  # Aucune lecture de s2_download dans le module ni dans les services
  # (`run_meta.json` reste lu legitimement par reconfort_resultat_existant).
  for (f in c("mod_monitoring.R", list.files(testthat::test_path("..", "..", "R"),
                                              pattern = "^service_.*[.]R$"))) {
    expect_false(grepl("s2_download", lire(f), fixed = TRUE), info = f)
  }
})

test_that("le helper .reconfort_peut_reprendre n'existe plus", {
  expect_false(exists(".reconfort_peut_reprendre", envir = asNamespace("nemetonshiny")))
})

test_that("RECONFORT : Afficher l'existant ne lance rien et charge ce run", {
  a <- .arbre_s2()
  .pose_run_reconfort(a$L, "theia")
  proj <- list(id = "p", path = a$p, metadata = list(name = "P"))
  vu <- NULL
  r <- .lance_module_109(proj, expr = function(session, input, app_state, env) {
    session$setInputs(zone_fast = "1", zone_fordead = "1", zone_reconfort = "1", zone_icd = "1", reconfort_s2_year = 2025L)
    get(".invoke_reconfort", envir = env)(zone_id = 1L)
    session$setInputs(reconfort_modal_afficher = 1L)
    vu <<- get("reconfort_run_id_affiche", envir = env)()
  })
  expect_identical(vu, "20250901T100000")
  expect_length(r$tache$.calls(), 0L)
  expect_gte(r$retirees, 1L)
})

test_that("RECONFORT : le lancement enchaine (Tout calculer) ne demande pas et relance", {
  a <- .arbre_s2()
  .pose_run_reconfort(a$L, "theia")
  proj <- list(id = "p", path = a$p, metadata = list(name = "P"))
  r <- .lance_module_109(proj, expr = function(session, input, app_state, env) {
    session$setInputs(zone_fast = "1", zone_fordead = "1", zone_reconfort = "1", zone_icd = "1", reconfort_s2_year = 2025L)
    expect_true(get(".invoke_reconfort", envir = env)(zone_id = 1L, demander = FALSE))
  })
  expect_length(r$modales, 0L)
  expect_length(r$tache$.calls(), 1L)
})

test_that("RECONFORT : seule l'autre source a un resultat -> fenetre avec Lancer en <source>", {
  a <- .arbre_s2()
  .pose_run_reconfort(a$L, "sen2cor")
  proj <- list(id = "p", path = a$p, metadata = list(name = "P", source_s2 = "theia"))
  r <- .lance_module_109(proj, expr = function(session, input, app_state, env) {
    session$setInputs(zone_fast = "1", zone_fordead = "1", zone_reconfort = "1", zone_icd = "1", reconfort_s2_year = 2025L)
    get(".invoke_reconfort", envir = env)(zone_id = 1L)
    session$setInputs(reconfort_modal_lancer_autre = 1L)
  })
  expect_match(r$modales[[1]], "Lancer en THEIA (MAJA)", fixed = TRUE)
  expect_false(grepl("reconfort_modal_afficher", r$modales[[1]], fixed = TRUE))
  expect_length(r$tache$.calls(), 1L)
  expect_identical(r$tache$.calls()[[1]]$source_s2, "theia")
})

test_that("une migration incomplete desactive les lancements RECONFORT, FAST, FORDEAD et ICD", {
  a <- .arbre_s2()
  proj <- list(id = "p", path = a$p, metadata = list(name = "P"))
  mig <- list(etat = "incomplet", n_renomme = 0L, n_fusionne = 0L,
              problemes = c(conflit = 1L, occupe = 0L, lien = 0L, echec = 0L),
              chemin_journal = "cache/layers/migration_source_s2_journal.json")
  r <- .lance_module_109(proj, migration = mig, expr = function(session, input, app_state, env) {
    session$setInputs(zone_fast = "1", zone_fordead = "1", zone_reconfort = "1", zone_icd = "1", reconfort_s2_year = 2025L)
    expect_false(get(".invoke_reconfort", envir = env)(zone_id = 1L))
    expect_false(get(".invoke_reconfort", envir = env)(zone_id = 1L, demander = FALSE))
    expect_false(get(".invoke_fordead", envir = env)(zone_id = 1L))
    expect_false(get(".invoke_icd", envir = env)(zone_id = 1L))
    expect_null(get(".lancer_fast", envir = env)(zone_id = 1L))
    expect_null(get(".lancer_fordead", envir = env)(zone_id = 1L))
  })
  expect_length(r$tache$.calls(), 0L)
  expect_true(any(grepl("migration", r$notes, ignore.case = TRUE)))
})

test_that("le nettoyage des caches de zones orphelines voit les dossiers par source", {
  opt <- NULL
  testthat::local_mocked_bindings(
    prune_orphan_zone_caches = function(con, cache_root, ...) {
      opt <<- getOption("nemeton.dossiers_par_source"); "ok"
    }, .package = "nemeton")
  expect_identical(nemetonshiny:::.prune_zone_caches("con", list(path = "/p", id = "x")), "ok")
  expect_true(opt)
})

# --- Reprise 1 : gardes de la fenetre, Annuler, comparaison FAST/ICD ------------

test_that("Relancer et Lancer en <source> reverifient migration, tache en cours et moteur vivant", {
  a <- .arbre_s2()
  .pose_run_reconfort(a$L, "theia")
  proj <- list(id = "p", path = a$p, metadata = list(name = "P"))
  # Migration devenue incomplete entre l'ouverture de la fenetre et le clic.
  mig <- list(etat = "incomplet", n_renomme = 0L, n_fusionne = 0L,
              problemes = c(conflit = 1L, occupe = 0L, lien = 0L, echec = 0L),
              chemin_journal = NA_character_)
  r <- .lance_module_109(proj, expr = function(session, input, app_state, env) {
    session$setInputs(zone_fast = "1", zone_fordead = "1", zone_reconfort = "1", zone_icd = "1", reconfort_s2_year = 2025L)
    get(".invoke_reconfort", envir = env)(zone_id = 1L)
    app_state$source_s2_migration <- mig
    session$setInputs(reconfort_modal_relancer = 1L)
  })
  expect_length(r$tache$.calls(), 0L)
  # Une tache deja en cours.
  occupee <- .fausse_tache_109(); occupee$status <- function() "running"
  .pose_run_reconfort(a$L, "sen2cor")   # (autre source : sans effet ici)
  r2 <- .lance_module_109(proj, reconfort = occupee, expr = function(session, input, app_state, env) {
    session$setInputs(zone_fast = "1", zone_fordead = "1", zone_reconfort = "1", zone_icd = "1", reconfort_s2_year = 2025L)
    e <- get("reconfort_en_attente", envir = env)
    e(list(zid = 1L, s2_year = 2025L, source = "theia", existant = list()))
    session$setInputs(reconfort_modal_relancer = 1L)
  })
  expect_length(occupee$.calls(), 0L)
  # Moteur deja vivant (marqueur du coeur).
  vivant <- .fausse_tache_109()
  testthat::local_mocked_bindings(.moteur_sante_vivant = function(...) list(pid = 1L))
  r3 <- .lance_module_109(proj, reconfort = vivant, expr = function(session, input, app_state, env) {
    session$setInputs(zone_fast = "1", zone_fordead = "1", zone_reconfort = "1", zone_icd = "1", reconfort_s2_year = 2025L)
    e <- get("reconfort_en_attente", envir = env)
    e(list(zid = 1L, s2_year = 2025L, source = "theia", existant = list()))
    session$setInputs(reconfort_modal_lancer_autre = 1L)
  })
  expect_length(vivant$.calls(), 0L)
})

test_that("Annuler vide le contexte de la fenetre", {
  a <- .arbre_s2()
  .pose_run_reconfort(a$L, "theia")
  proj <- list(id = "p", path = a$p, metadata = list(name = "P"))
  etat <- NULL
  .lance_module_109(proj, expr = function(session, input, app_state, env) {
    session$setInputs(zone_fast = "1", zone_fordead = "1", zone_reconfort = "1", zone_icd = "1", reconfort_s2_year = 2025L)
    get(".invoke_reconfort", envir = env)(zone_id = 1L)
    expect_false(is.null(get("reconfort_en_attente", envir = env)()))
    session$setInputs(reconfort_modal_annuler = 1L)
    etat <<- get("reconfort_en_attente", envir = env)()
  })
  expect_null(etat)
  h <- .html_modale(nemetonshiny:::.reconfort_modale_existant(
    list(meme = data.frame(run_id = "x", date = Sys.time(), source = "theia"), autre = NULL),
    2025L, "theia", get_i18n("fr"), identity))
  expect_match(h, "id=\"reconfort_modal_annuler\"", fixed = TRUE)
})

test_that("la comparaison FAST/ICD prend les bandes de la source de la carte ICD, sans repli (mission 187)", {
  src <- chemin_source("R", "mod_monitoring_icd.R")
  skip_sans_sources(src)
  txt <- paste(readLines(src, warn = FALSE), collapse = "\n")
  expect_match(txt, "cache_dir = bandes\\$dossier", perl = TRUE)
  expect_match(txt, "\\.source_s2_bandes_de_source\\(", perl = TRUE)
  expect_false(grepl("\"fast\", proj\\$path", txt))
})

# --- Reprise 2 : migration remise a plus tard, dossiers laisses en place --------

test_that("migration remise a plus tard : une seule tentative a la fin de la methode, lancements debloques", {
  testthat::local_mocked_bindings(
    showNotification = function(...) invisible("id"),
    removeNotification = function(...) invisible(NULL), .package = "shiny")
  vivant <- TRUE; appels <- 0L; sondes <- 0L
  migrer <- function(chemin) {
    appels <<- appels + 1L
    list(etat = "ok", n_renomme = 1L, n_fusionne = 0L, n_restes = 0L,
         problemes = c(conflit = 0L, occupe = 0L, lien = 0L, echec = 0L))
  }
  vivants <- function(chemin) { sondes <<- sondes + 1L; if (vivant) "fordead" else character(0) }
  app_state <- shiny::reactiveValues(language = "fr", current_project = NULL,
                                     readonly = FALSE, source_s2_migration = NULL)
  shiny::testServer(function(input, output, session) {
    nemetonshiny:::.source_s2_observer_ouverture(app_state, migrer = migrer,
                                                vivants = vivants, intervalle_ms = 1000)
  }, {
    app_state$current_project <- list(path = "/p/un")
    session$flushReact()
    expect_identical(app_state$source_s2_migration$etat, "occupe")
    expect_true(nemetonshiny:::.source_s2_lancement_bloque(app_state$source_s2_migration))
    expect_equal(appels, 0L)
    # La methode tourne encore : aucune tentative.
    session$elapse(3000)
    expect_equal(appels, 0L)
    expect_gte(sondes, 2L)
    # Elle se termine : une seule tentative, qui aboutit et debloque.
    vivant <<- FALSE
    session$elapse(1000)
    expect_equal(appels, 1L)
    expect_identical(app_state$source_s2_migration$etat, "ok")
    expect_false(nemetonshiny:::.source_s2_lancement_bloque(app_state$source_s2_migration))
    # Plus rien ensuite : le minuteur s'arrete hors de l'etat `occupe`.
    n <- sondes
    session$elapse(5000)
    expect_equal(appels, 1L)
    expect_equal(sondes, n)
  })
})

test_that("migration remise a plus tard qui echoue : l'etat d'echec s'applique", {
  testthat::local_mocked_bindings(
    showNotification = function(...) invisible("id"),
    removeNotification = function(...) invisible(NULL), .package = "shiny")
  vivant <- TRUE; appels <- 0L
  migrer <- function(chemin) {
    appels <<- appels + 1L
    list(etat = "incomplet", n_renomme = 0L, n_fusionne = 0L, n_restes = 0L,
         problemes = c(conflit = 1L, occupe = 0L, lien = 0L, echec = 0L),
         chemin_journal = "cache/layers/migration_source_s2_journal.json")
  }
  app_state <- shiny::reactiveValues(language = "fr", current_project = NULL,
                                     readonly = FALSE, source_s2_migration = NULL)
  shiny::testServer(function(input, output, session) {
    nemetonshiny:::.source_s2_observer_ouverture(
      app_state, migrer = migrer, intervalle_ms = 1000,
      vivants = function(chemin) if (vivant) "icd" else character(0))
  }, {
    app_state$current_project <- list(path = "/p/un")
    session$flushReact()
    vivant <<- FALSE
    session$elapse(1000)
    session$elapse(5000)
    expect_equal(appels, 1L)
    expect_identical(app_state$source_s2_migration$etat, "incomplet")
    expect_true(nemetonshiny:::.source_s2_lancement_bloque(app_state$source_s2_migration))
  })
})

test_that("dossiers inconnu / doublon : resume avec leur nombre et le journal, lancements non bloques", {
  a <- .arbre_s2()
  j <- data.frame(dossier = c("sentinel2", "reconfort", "reconfort", "fordead"),
                  de = c("/L/sentinel2", "/L/reconfort/s2_bands", "/L/reconfort/x", "/L/fordead"),
                  vers = NA_character_, source = NA_character_,
                  action = c("renomme", "doublon", "inconnu", "inconnu"),
                  detail = NA_character_, stringsAsFactors = FALSE)
  attr(j, "deja_fait") <- FALSE
  testthat::local_mocked_bindings(
    s2_migrer_dossiers_source = function(...) j,
    s2_migrer_dossiers_methode = function(...) {
      m <- j[0, ]; attr(m, "deja_fait") <- TRUE; m
    },
    s2_disposition_projet = function(...) "par_source",
    s2_disposition_methode = function(...) "par_methode", .package = "nemeton")
  res <- nemetonshiny:::.source_s2_migrer_projet(a$p)
  expect_identical(res$etat, "ok")
  expect_equal(res$n_restes, 3L)
  expect_false(nemetonshiny:::.source_s2_lancement_bloque(res))
  expect_true(nemetonshiny:::.source_s2_migration_resume_avertit(res))
  fr <- nemetonshiny:::.source_s2_migration_resume(res, get_i18n("fr"))
  expect_match(fr, "1 renomm", fixed = TRUE)
  expect_match(fr, "3 dossier(s) laiss", fixed = TRUE)
  expect_match(fr, "cache/layers/migration_source_s2_journal.json", fixed = TRUE)
  en <- nemetonshiny:::.source_s2_migration_resume(res, get_i18n("en"))
  expect_match(en, "3 folder(s) left in place", fixed = TRUE)
  expect_match(en, "nothing was deleted", fixed = TRUE)
  # Rien d'autre que des restes : le resume parle quand meme.
  seul <- list(etat = "ok", n_renomme = 0L, n_fusionne = 0L, n_restes = 2L,
               chemin_journal = NA_character_)
  expect_match(nemetonshiny:::.source_s2_migration_resume(seul, get_i18n("fr")),
               "2 dossier(s)", fixed = TRUE)
})

test_that("les libelles de source reprennent le nom deja affiche par l'app", {
  for (lg in c("fr", "en")) {
    i18n <- get_i18n(lg)
    expect_identical(nemetonshiny:::.source_s2_nom("theia", i18n), i18n$t("s2_src_theia"))
    expect_identical(nemetonshiny:::.source_s2_nom("sen2cor", i18n), i18n$t("s2_src_sen2cor"))
  }
  expect_null(TRANSLATIONS$s2_nom_theia)
})

# --- Reprise 3 : surveillance de l'attente, fermeture et bascule de projet -------

test_that("fermer le projet pendant l'attente arrete la surveillance ; basculer ne retente pas l'ancien projet", {
  testthat::local_mocked_bindings(
    showNotification = function(...) invisible("id"),
    removeNotification = function(...) invisible(NULL), .package = "shiny")
  vivant <- TRUE; appels <- 0L; sondes <- 0L
  migres <- character(0)
  migrer <- function(chemin) { appels <<- appels + 1L; migres <<- c(migres, chemin)
    list(etat = "ok", n_renomme = 0L, n_fusionne = 0L, n_restes = 0L) }
  vivants <- function(chemin) { sondes <<- sondes + 1L; if (vivant) "fordead" else character(0) }
  app_state <- shiny::reactiveValues(language = "fr", current_project = NULL,
                                     readonly = FALSE, source_s2_migration = NULL)
  shiny::testServer(function(input, output, session) {
    nemetonshiny:::.source_s2_observer_ouverture(app_state, migrer = migrer,
                                                vivants = vivants, intervalle_ms = 1000)
  }, {
    app_state$current_project <- list(path = "/p/un"); session$flushReact()
    expect_identical(app_state$source_s2_migration$etat, "occupe")
    # reaffectation du meme projet pendant l'attente : rien
    app_state$current_project <- list(path = "/p/un", x = 1); session$flushReact()
    app_state$current_project <- list(path = "/p/un", x = 2); session$flushReact()
    expect_equal(appels, 0L)
    n0 <- sondes
    # fermeture : minuteur arrete
    app_state$current_project <- NULL; session$flushReact()
    expect_null(app_state$source_s2_migration)
    n1 <- sondes
    session$elapse(5000)
    expect_equal(sondes, n1)
    expect_equal(appels, 0L)
    # reouverture, methode finie : une migration ; puis reaffectations : rien
    vivant <<- FALSE
    app_state$current_project <- list(path = "/p/un"); session$flushReact()
    expect_equal(appels, 1L)
    app_state$current_project <- list(path = "/p/un", y = 1); session$flushReact()
    session$elapse(5000)
    expect_equal(appels, 1L)
    # autre projet occupe puis bascule vers un troisieme : le minuteur de l'ancien ne migre pas le nouveau
    vivant <<- TRUE
    app_state$current_project <- list(path = "/p/deux"); session$flushReact()
    expect_identical(app_state$source_s2_migration$etat, "occupe")
    vivant <<- FALSE
    app_state$current_project <- list(path = "/p/trois"); session$flushReact()
    session$elapse(5000)
    expect_equal(appels, 2L)   # seulement /p/trois
    expect_identical(migres, c("/p/un", "/p/trois"))
  })
})
