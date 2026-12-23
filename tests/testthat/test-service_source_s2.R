# Mission 099 : source Sentinel-2 du suivi sanitaire (choix par projet, appels du
# coeur, dossiers de lecture, "indicatif", repli, erreurs de cles THEIA).

.projet_s2 <- function(meta = list(), env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  jsonlite::write_json(meta, file.path(dir, "metadata.json"), auto_unbox = TRUE)
  dir
}

.bd_gpkg_s2 <- function(env = parent.frame()) {
  gpkg <- file.path(withr::local_tempdir(.local_envir = env), "bd.gpkg")
  sf::st_write(sf::st_sf(code_tfv = "FF1G01-01",
                         geometry = sf::st_sfc(sf::st_point(c(0, 0)), crs = 2154)),
               gpkg, quiet = TRUE)
  gpkg
}

.render_html_s2 <- function(x) paste(as.character(x), collapse = " ")

# --- Choix du projet ----------------------------------------------------------

test_that("sans reglage la source du projet est la methode, et elle est TOUJOURS passee au coeur", {
  expect_null(nemetonshiny:::project_source_s2(NULL))
  expect_null(nemetonshiny:::project_source_s2(list(name = "x")))
  # Defaut de chaque methode (regle du coeur) : RECONFORT sur THEIA, le reste sur Sen2Cor.
  expect_identical(nemetonshiny:::.source_s2_args(NULL, "fast"), list(source_s2 = "sen2cor"))
  expect_identical(nemetonshiny:::.source_s2_args(NULL, "icd"), list(source_s2 = "sen2cor"))
  expect_identical(nemetonshiny:::.source_s2_args(NULL, "reconfort"), list(source_s2 = "theia"))
  expect_identical(nemetonshiny:::.source_s2_vers_choix(NULL), "methode")
  # Une valeur inconnue ou 'methode' retombe sur le defaut.
  expect_null(nemetonshiny:::project_source_s2(list(source_s2 = "methode")))
  expect_null(nemetonshiny:::project_source_s2(list(source_s2 = "autre")))
  # Le choix du projet prime sur le defaut de la methode.
  expect_identical(nemetonshiny:::.source_s2_args("theia", "fast"), list(source_s2 = "theia"))
  expect_identical(nemetonshiny:::.source_s2_args("sen2cor", "reconfort"), list(source_s2 = "sen2cor"))
})

test_that("le choix se sauve, se relit, et 'par methode' retire la cle", {
  dir <- .projet_s2(list(name = "p"))
  testthat::local_mocked_bindings(get_project_path = function(id) dir)
  nemetonshiny:::set_project_source_s2("p1", "theia")
  meta <- jsonlite::read_json(file.path(dir, "metadata.json"))
  expect_identical(nemetonshiny:::project_source_s2(meta), "theia")
  nemetonshiny:::set_project_source_s2("p1", "methode")
  meta <- jsonlite::read_json(file.path(dir, "metadata.json"))
  expect_null(meta$source_s2)
  expect_identical(meta$name, "p")
})

test_that("le reglage propose trois valeurs, 'par methode' preselectionne", {
  shiny::testServer(nemetonshiny:::mod_sources_config_server, args = list(
    app_state = shiny::reactiveValues(
      language = "fr", project_id = "p1",
      current_project = list(id = "p1", metadata = list()))
  ), {
    session$setInputs(x = 1)
    html <- .render_html_s2(output$s2_block)
    i18n <- get_i18n("fr")
    for (k in c("s2_source_titre", "s2_choix_methode", "s2_choix_theia",
                "s2_choix_sen2cor", "s2_source_aide")) {
      expect_true(grepl(htmltools::htmlEscape(i18n$t(k)), html, fixed = TRUE), info = k)
    }
    expect_match(html, "value=\"methode\" selected")
  })
})

# --- Appels du coeur ----------------------------------------------------------

test_that("l'ICD recoit TOUJOURS source_s2, l'option du coeur allumee, et le temoin suit la source effective", {
  rd <- withr::local_tempdir(); gpkg <- .bd_gpkg_s2()
  p <- nemetonshiny:::project_icd_poids(NULL)
  v <- nemetonshiny:::icd_poids_resume(p)$valide
  vu <- NULL; opt <- NULL
  testthat::local_mocked_bindings(
    run_icd_decoloration = function(...) {
      vu <<- list(...); opt <<- getOption("nemeton.dossiers_par_source")
      list(status = "success", poids = v, annees = 2020:2021)
    }, .package = "nemeton")
  nemetonshiny:::.icd_enfant(NULL, 5, "c", rd, p, gpkg)
  expect_identical(
    names(vu), c("con", "zone_id", "cache_dir", "result_dir", "poids", "bdforet",
                 "sufosat_dates", "sufosat_proba", "progress_callback",
                 "cancel_path", "source_s2"))
  expect_identical(vu$source_s2, "sen2cor")
  expect_true(opt)
  # L'option n'est allumee que le temps de l'appel.
  expect_false(isTRUE(getOption("nemeton.dossiers_par_source")))
  expect_true(file.exists(file.path(paste0(rd, "_sen2cor"), "zone_5", "app_icd.json")))

  nemetonshiny:::.icd_enfant(NULL, 5, "c", rd, p, gpkg, source_s2 = "theia")
  expect_identical(vu$source_s2, "theia")
  expect_true(file.exists(file.path(paste0(rd, "_theia"), "zone_5", "app_icd.json")))
})

test_that(".icd_executer transmet toujours source_s2 a l'enfant", {
  vu <- NULL
  testthat::local_mocked_bindings(
    .run_capped = function(...) { vu <<- list(...); list(status = "success") })
  base <- list(db_url = "db://x", zone_id = 5L, cache_dir = "c", result_dir = "r",
               poids = "P", bdforet_path = "bd.gpkg", plafonne = TRUE)
  do.call(nemetonshiny:::.icd_executer, base)
  expect_identical(vu$args$source_s2, "sen2cor")
  do.call(nemetonshiny:::.icd_executer, c(base, list(source_s2 = "theia")))
  expect_identical(vu$args$source_s2, "theia")
})

test_that(".run_capped transmet l'option du coeur a l'enfant sans perdre les options de l'appelant", {
  vu <- NULL
  testthat::local_mocked_bindings(
    run_memory_capped = function(...) { vu <<- list(...); NULL }, .package = "nemeton")
  nemetonshiny:::.run_capped(fun = "f", args = list())
  expect_true(vu$options$nemeton.dossiers_par_source)
  nemetonshiny:::.run_capped(fun = "f", args = list(), options = list(a = 1))
  expect_identical(vu$options$a, 1)
  expect_true(vu$options$nemeton.dossiers_par_source)
})

test_that("FAST : source_s2 toujours passee en dernier, option allumee pendant l'appel", {
  vu <- NULL; opt <- NULL
  testthat::local_mocked_bindings(
    ingest_sentinel2_timeseries = function(...) {
      vu <<- list(...); opt <<- getOption("nemeton.dossiers_par_source"); list(ok = TRUE)
    }, .package = "nemeton")
  base <- list(con = "C", zone_id = 3L, start = "2025-01-01", end = "2025-02-01",
               bands = c("NDVI", "NBR"), max_cloud = 20, skip_cached = FALSE,
               cache_dir = "cd", progress_callback = NULL, cancel_path = "flag",
               prewarm_alerts = TRUE, prewarm_mask_cache_dir = "pm")
  noms <- c("con", "zone_id", "start", "end", "bands", "max_cloud", "skip_cached",
            "cache_dir", "progress_callback", "cancel_path", "prewarm_alerts",
            "prewarm_mask_cache_dir")
  do.call(nemetonshiny:::.fast_ingest_coeur, base)
  expect_identical(names(vu), c(noms, "source_s2"))
  expect_identical(vu$source_s2, "sen2cor")
  expect_true(opt)
  do.call(nemetonshiny:::.fast_ingest_coeur, c(base, list(source_s2 = "theia")))
  expect_identical(vu$source_s2, "theia")
})

test_that("FORDEAD et RECONFORT : source_s2 toujours dans la liste exacte des arguments", {
  f <- list(zone_id = 3L, cache_dir = "cd", dates_training = c("a", "b"),
            dates_monitoring = c("c", "d"), threshold_anomaly = 0.16,
            vegetation_index = "CRSWIR", output_dir = "out", keep_output = TRUE,
            cancel_path = "flag")
  sans <- do.call(nemetonshiny:::.fordead_args_coeur, f)
  expect_identical(sans, c(f, list(source_s2 = "sen2cor")))
  expect_true(all(names(sans) %in% names(formals(nemeton::run_fordead_dieback))))
  avec <- do.call(nemetonshiny:::.fordead_args_coeur, c(f, list(source_s2 = "theia")))
  expect_identical(avec, c(f, list(source_s2 = "theia")))

  r <- list(zone_id = 3L, cache_dir = "cd", s2_year = 2025L, output_dir = "out",
            cancel_path = "flag")
  expect_identical(do.call(nemetonshiny:::.reconfort_args_coeur, r),
                   c(r, list(source_s2 = "theia")))
  avec <- do.call(nemetonshiny:::.reconfort_args_coeur, c(r, list(source_s2 = "sen2cor")))
  expect_identical(avec, c(r, list(source_s2 = "sen2cor")))
  # `skip_ingest` n'entre dans l'appel que s'il est vrai.
  rs <- do.call(nemetonshiny:::.reconfort_args_coeur, c(r, list(skip_ingest = TRUE)))
  expect_true(rs$skip_ingest)
  expect_true(all(names(rs) %in% names(formals(nemeton::run_reconfort_dieback))))
})

# --- Dossiers de lecture ------------------------------------------------------

test_that("chaque methode a son dossier par source, par la regle du coeur, sans rien creer", {
  p <- withr::local_tempdir()
  L <- file.path(p, "cache", "layers")
  expect_identical(nemetonshiny:::.source_s2_dossier_methode("fast", p, NULL),
                   file.path(L, "sentinel2_sen2cor"))
  expect_identical(nemetonshiny:::.source_s2_dossier_methode("fast", p, "theia"),
                   file.path(L, "sentinel2_theia"))
  expect_identical(nemetonshiny:::.source_s2_dossier_methode("fordead", p, "theia"),
                   file.path(L, "fordead_theia"))
  expect_identical(nemetonshiny:::.source_s2_dossier_methode("icd", p, NULL),
                   file.path(L, "icd_sen2cor"))
  expect_identical(nemetonshiny:::.source_s2_dossier_methode("reconfort", p, NULL),
                   file.path(L, "reconfort_theia"))
  expect_identical(nemetonshiny:::.source_s2_dossier_de(p, "fast_alert_mask", "theia"),
                   file.path(L, "fast_alert_mask_theia"))
  expect_identical(nemetonshiny:::.reconfort_cache_dir_coeur(p), file.path(L, "reconfort"))
  # Lire ne fabrique aucun dossier.
  expect_false(dir.exists(file.path(p, "cache")))
  expect_null(nemetonshiny:::.source_s2_dossier_de(NULL, "fast", "theia"))
})

test_that("l'option du coeur est allumee localement et rendue a son etat", {
  expect_false(isTRUE(getOption("nemeton.dossiers_par_source")))
  vu <- nemetonshiny:::.s2_avec_dossiers(getOption("nemeton.dossiers_par_source"))
  expect_true(vu)
  expect_false(isTRUE(getOption("nemeton.dossiers_par_source")))
  options(nemeton.dossiers_par_source = FALSE)
  withr::defer(options(nemeton.dossiers_par_source = NULL))
  try(nemetonshiny:::.s2_avec_dossiers(stop("x")), silent = TRUE)
  expect_false(getOption("nemeton.dossiers_par_source"))
  expect_true(nemetonshiny:::.s2_options_coeur()$nemeton.dossiers_par_source)
})

# --- "indicatif" et repli -----------------------------------------------------

test_that("indicatif : THEIA sur FAST, FORDEAD et ICD, Sen2Cor sur RECONFORT seulement", {
  ind <- function(m, choix) nemetonshiny:::source_s2_info(
    m, if (is.null(choix)) NULL else list(source_s2 = choix))$indicatif
  for (m in c("fast", "fordead", "icd")) {
    expect_true(ind(m, "theia"), info = m)
    expect_false(ind(m, "sen2cor"), info = m)
    expect_false(ind(m, NULL), info = m)
  }
  expect_false(ind("reconfort", "theia"))
  expect_true(ind("reconfort", "sen2cor"))
  expect_false(ind("reconfort", NULL))
  i <- nemetonshiny:::source_s2_info("fast", list(source_s2 = "theia"))
  expect_match(i$mention, "FAST")
})

test_that("RECONFORT sur la voie Sen2Cor est indicatif sans source_s2 (voie 095)", {
  meta <- list(source_reflectances = "sen2cor", mention = "indicative only")
  i <- nemetonshiny:::source_s2_info("reconfort", meta)
  expect_identical(i$source, "sen2cor")
  expect_true(i$indicatif)
  expect_identical(i$mention, "indicative only")
})

test_that("la ligne Source porte le badge d'avertissement et la mention en infobulle", {
  i18n <- get_i18n("fr")
  info <- nemetonshiny:::source_s2_info("icd", list(source_s2 = "theia"))
  html <- .render_html_s2(nemetonshiny:::.source_s2_ligne_ui(info, i18n))
  expect_match(html, "Source : THEIA (MAJA)", fixed = TRUE)
  expect_match(html, "text-bg-warning", fixed = TRUE)
  expect_false(grepl("bg-ia", html, fixed = TRUE))
  expect_match(html, "title=", fixed = TRUE)
  expect_match(html, i18n$t("s2_indicatif"), fixed = TRUE)
  # Source de calage : pas de badge.
  ok <- .render_html_s2(nemetonshiny:::.source_s2_ligne_ui(
    nemetonshiny:::source_s2_info("icd", NULL), i18n))
  expect_false(grepl("badge", ok, fixed = TRUE))
})

test_that("un repli est lu dans le meta.json de l'ICD et la cause s'affiche", {
  p <- withr::local_tempdir()
  zd <- file.path(p, "cache", "layers", "icd_sen2cor", "zone_7")
  dir.create(zd, recursive = TRUE)
  jsonlite::write_json(
    list(source_s2 = "sen2cor", source_s2_demandee = "theia",
         calee_sur = "sen2cor", repli_sen2cor = TRUE,
         cause_repli = "stac.example: HTTP 503"),
    file.path(zd, "meta.json"), auto_unbox = TRUE)
  proj <- list(path = p, metadata = list(source_s2 = "theia"))
  info <- nemetonshiny:::.source_s2_info_projet("icd", proj, 7)
  expect_true(info$repli)
  expect_false(info$indicatif)
  html <- .render_html_s2(nemetonshiny:::.source_s2_ligne_ui(info, get_i18n("fr")))
  expect_match(html, "repli : stac.example: HTTP 503", fixed = TRUE)
  msgs <- nemetonshiny:::.source_s2_notifications("icd", info, get_i18n("fr"))
  expect_length(msgs, 1L)
  expect_match(msgs, "Sen2Cor")
})

test_that("RECONFORT : causes_repli donne la ligne repli", {
  info <- nemetonshiny:::source_s2_info(
    "reconfort", list(acquisition = "sen2cor", source_reflectances = "sen2cor",
                      causes_repli = c("THEIA: delai", "GEODES: absent")))
  expect_true(info$repli)
  expect_match(info$cause, "THEIA: delai ; GEODES: absent", fixed = TRUE)
})

# --- Erreurs et avertissements du coeur ---------------------------------------

test_that("nemeton_s2_theia_refuse parle des cles THEIA, sans pile d'appels", {
  i18n <- get_i18n("fr")
  e <- structure(class = c("nemeton_s2_theia_refuse", "rlang_error", "error", "condition"),
                 list(message = paste0(
                   "THEIA STAC catalogue (\"stac.teledetection.fr\") refused the request: HTTP 403.\n",
                   "Backtrace:\n  1. nemeton:::.s2_choisir_source()\n"),
                   call = NULL))
  txt <- nemetonshiny:::.monitoring_run_error_msg(conditionMessage(e), i18n, "monitoring_health_error")
  expect_match(txt, "THEIA", fixed = TRUE)
  expect_match(txt, "TLD_ACCESS_KEY", fixed = TRUE)
  expect_false(grepl("Backtrace|nemeton:::", txt))
  # Par la classe seule, et pour les deux autres erreurs du coeur.
  for (cl in c("nemeton_s2_theia_refuse", "nemeton_s2_theia_sans_cles",
               "nemeton_reconfort_stac_refuse")) {
    cnd <- structure(class = c(cl, "error", "condition"),
                     list(message = "x", call = NULL))
    expect_identical(nemetonshiny:::.source_s2_message_erreur(cnd, i18n),
                     i18n$t("s2_err_cles_theia"))
  }
  expect_null(nemetonshiny:::.source_s2_message_erreur("panne reseau", i18n))
  expect_match(nemetonshiny:::.source_s2_message_erreur(
    "`source_s2 = \"theia\"` needs THEIA credentials to sign the asset URLs.", i18n),
    "Sources & param", fixed = FALSE)
})

test_that("les cles i18n de la mission 099 existent en FR et EN, 30 caracteres au plus", {
  cles <- grep("^s2_", names(TRANSLATIONS), value = TRUE)
  expect_gte(length(cles), 15L)
  # Aucune cle maintenue par un test seul : toutes sont lues dans R/.
  src <- chemin_source("R")
  # Sous covr, `R/` peut exister sans les sources : on exige un fichier connu.
  skip_sans_sources(file.path(src, "service_source_s2.R"))
  code <- paste(unlist(lapply(list.files(src, "\\.R$", full.names = TRUE), readLines, warn = FALSE)), collapse = "\n")
  non_lues <- cles[!vapply(cles, function(k) grepl(paste0("\"", k, "\""), code, fixed = TRUE), logical(1))]
  expect_identical(non_lues, character(0))
  expect_true(all(nchar(cles) <= 30L))
  for (k in cles) {
    expect_true(all(c("fr", "en") %in% names(TRANSLATIONS[[k]])), info = k)
  }
})

# --- Mission 099, correctifs de relecture --------------------------------------

.pose_meta <- function(dir, zone, meta, quand) {
  zd <- file.path(dir, sprintf("zone_%s", zone))
  dir.create(zd, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(zd, "meta.json")
  jsonlite::write_json(meta, f, auto_unbox = TRUE)
  Sys.setFileTime(f, quand)
  f
}

test_that("la source declaree est lue d'abord, puis l'autre ; la ligne dit la source lue", {
  p <- withr::local_tempdir()
  rd <- file.path(p, "cache", "layers", "icd")
  .pose_meta(paste0(rd, "_sen2cor"), 7, list(source_s2 = "sen2cor"), Sys.time())
  proj <- list(path = p, metadata = list(source_s2 = "theia"))
  # Projet THEIA, resultat seulement en Sen2Cor : l'autre source est lue.
  info <- nemetonshiny:::.source_s2_info_projet("icd", proj, 7)
  expect_identical(info$lue, "sen2cor")
  expect_identical(info$declaree, "theia")
  expect_true(info$lecture_repli)
  html <- .render_html_s2(nemetonshiny:::.source_s2_ligne_ui(info, get_i18n("fr")))
  expect_match(html, "Sen2Cor \u2014 repli : THEIA (MAJA) indisponible", fixed = TRUE)
  html_en <- .render_html_s2(nemetonshiny:::.source_s2_ligne_ui(info, get_i18n("en")))
  expect_match(html_en, "Sen2Cor \u2014 fallback: THEIA (MAJA) unavailable", fixed = TRUE)
  # La source declaree a aussi un resultat : elle prime, pas de repli.
  .pose_meta(paste0(rd, "_theia"), 7, list(source_s2 = "theia"), Sys.time() - 7200)
  info <- nemetonshiny:::.source_s2_info_projet("icd", proj, 7)
  expect_identical(info$lue, "theia")
  expect_false(info$lecture_repli)
})

test_that("FAST : l'etiquette du fichier qui contredit son dossier est dite, FR et EN", {
  p <- withr::local_tempdir()
  proj <- list(path = p, metadata = list(source_s2 = "sen2cor"))
  info <- nemetonshiny:::.source_s2_info_projet(
    "fast", proj, lecture = list(source = "theia", repli = TRUE))
  fr <- .render_html_s2(nemetonshiny:::.source_s2_ligne_ui(info, get_i18n("fr")))
  expect_match(fr, "THEIA (MAJA) \u2014 source d\u00e9clar\u00e9e : Sen2Cor", fixed = TRUE)
  en <- .render_html_s2(nemetonshiny:::.source_s2_ligne_ui(info, get_i18n("en")))
  expect_match(en, "THEIA (MAJA) \u2014 declared source: Sen2Cor", fixed = TRUE)
  # L'inverse.
  proj$metadata$source_s2 <- "theia"
  info <- nemetonshiny:::.source_s2_info_projet(
    "fast", proj, lecture = list(source = "sen2cor", repli = TRUE))
  fr <- .render_html_s2(nemetonshiny:::.source_s2_ligne_ui(info, get_i18n("fr")))
  expect_match(fr, "Sen2Cor \u2014 source d\u00e9clar\u00e9e : THEIA (MAJA)", fixed = TRUE)
  # Source lue inconnue (ancien emplacement) : pas de repli.
  info <- nemetonshiny:::.source_s2_info_projet(
    "fast", proj, lecture = list(source = NA_character_, repli = FALSE))
  expect_false(info$lecture_repli)
})

test_that("une carte et une serie servies par l'autre source portent l'etiquette du coeur", {
  x <- structure(1, source_s2 = "sen2cor", source_s2_repli = TRUE)
  expect_identical(nemetonshiny:::.source_s2_lecture(x), list(source = "sen2cor", repli = TRUE))
  expect_null(nemetonshiny:::.source_s2_lecture(1))
  expect_null(nemetonshiny:::.source_s2_lecture(NULL))
  y <- structure(1, source_s2 = NA_character_, source_s2_repli = FALSE)
  expect_identical(nemetonshiny:::.source_s2_lecture(y), list(source = NA_character_, repli = FALSE))
})

test_that("les bandes FAST : source declaree si elle a des scenes, sinon l'autre, sinon rien", {
  p <- withr::local_tempdir()
  L <- file.path(p, "cache", "layers")
  expect_null(nemetonshiny:::.source_s2_fast_bandes(p, NULL))
  # Dossier vide : ne compte pas (et rien n'est cree par la lecture).
  dir.create(file.path(L, "sentinel2_sen2cor"), recursive = TRUE)
  expect_null(nemetonshiny:::.source_s2_fast_bandes(p, NULL))
  dir.create(file.path(L, "sentinel2_theia", "S2A_20250101"), recursive = TRUE)
  b <- nemetonshiny:::.source_s2_fast_bandes(p, NULL)
  expect_identical(b$source, "theia"); expect_true(b$repli); expect_identical(b$declaree, "sen2cor")
  dir.create(file.path(L, "sentinel2_sen2cor", "S2A_20250102"))
  b <- nemetonshiny:::.source_s2_fast_bandes(p, NULL)
  expect_identical(b$source, "sen2cor"); expect_false(b$repli)
  b <- nemetonshiny:::.source_s2_fast_bandes(p, "theia")
  expect_identical(b$source, "theia"); expect_false(b$repli)
})

test_that("le choix de source se lit dans metadata.json pour les services qui n'ont que le chemin", {
  p <- .projet_s2(list(source_s2 = "theia"))
  expect_identical(nemetonshiny:::.source_s2_choix_projet(p), "theia")
  expect_null(nemetonshiny:::.source_s2_choix_projet(.projet_s2(list())))
  expect_null(nemetonshiny:::.source_s2_choix_projet(NULL))
})

test_that("un ancien meta.json sans source_s2 est lu sur le defaut, pas sur le choix", {
  p <- withr::local_tempdir()
  rd <- file.path(p, "cache", "layers", "icd")
  .pose_meta(rd, 7, list(annees = 2020), Sys.time())
  proj <- list(path = p, metadata = list(source_s2 = "theia"))
  info <- nemetonshiny:::.source_s2_info_projet("icd", proj, 7)
  expect_identical(info$source, "sen2cor")
  expect_false(info$indicatif)
  html <- .render_html_s2(nemetonshiny:::.source_s2_ligne_ui(info, get_i18n("fr")))
  expect_match(html, "Source : Sen2Cor", fixed = TRUE)
  expect_false(grepl("badge", html, fixed = TRUE))
})

test_that("repli de voie RECONFORT, repli Sen2Cor et cause absente", {
  i18n <- get_i18n("fr")
  voie <- nemetonshiny:::source_s2_info("reconfort", list(
    acquisition = "geodes", causes_repli = "THEIA STAC: delai"))
  expect_identical(voie$repli_vers, "voie")
  msg <- nemetonshiny:::.source_s2_notifications("reconfort", voie, i18n)
  expect_identical(msg, sprintf(i18n$t("s2_notif_repli_voie"), "THEIA STAC: delai"))
  sen <- nemetonshiny:::source_s2_info("reconfort", list(
    acquisition = "sen2cor", source_reflectances = "sen2cor",
    causes_repli = c("THEIA: x", "GEODES: y")))
  expect_identical(sen$repli_vers, "sen2cor")
  expect_match(nemetonshiny:::.source_s2_notifications("reconfort", sen, i18n)[1],
               "Sen2Cor", fixed = TRUE)
  # FAST : repli sans cause enregistree.
  fast <- nemetonshiny:::source_s2_info("fast", list(
    source_s2 = "sen2cor", repli_sen2cor = TRUE))
  html <- .render_html_s2(nemetonshiny:::.source_s2_ligne_ui(fast, i18n))
  expect_false(grepl("repli :", html, fixed = TRUE))
  expect_match(html, i18n$t("s2_repli_sans_cause"), fixed = TRUE)
  expect_identical(nemetonshiny:::.source_s2_notifications("fast", fast, i18n),
                   i18n$t("s2_repli_sans_cause"))
})

test_that("le temoin FAST est invalide au lancement, ecrit au succes, et trace son echec", {
  d <- withr::local_tempdir()
  f <- file.path(d, "app_source_s2_fast.json")
  nemetonshiny:::.source_s2_ecrire_temoin_fast(d, list(source_s2 = "theia"), "theia")
  expect_true(file.exists(f))
  nemetonshiny:::.source_s2_invalider_temoin_fast(d)
  expect_false(file.exists(f))
  nemetonshiny:::.source_s2_ecrire_temoin_fast(d, list(source_s2 = "sen2cor", repli_sen2cor = TRUE), "theia")
  expect_true(jsonlite::read_json(f)$repli_sen2cor)
  # Ecriture impossible : un fichier a la place du dossier.
  bloque <- file.path(d, "fichier"); writeLines("x", bloque)
  expect_warning(
    nemetonshiny:::.source_s2_ecrire_temoin_fast(bloque, list(source_s2 = "theia"), "theia"),
    "not written")
  # Le lancement FAST appelle l'invalidation avant l'invoke.
  src <- chemin_source("R", "mod_monitoring.R")
  skip_sans_sources(src)
  txt <- paste(readLines(src, warn = FALSE), collapse = "\n")
  expect_match(txt, "\\.source_s2_invalider_temoin_fast\\([^}]*\\}\\s+fast_task\\$invoke")
})

test_that("reconcile FORDEAD, dossier de sortie et validation lisent le dossier de la source", {
  p <- withr::local_tempdir()
  fd <- file.path(p, "cache", "layers", "fordead")
  dir.create(file.path(paste0(fd, "_theia"), "zone_4"), recursive = TRUE)
  file.create(file.path(paste0(fd, "_theia"), "zone_4", "dieback_mask_20260101T000000.tif"))
  proj <- list(path = p, metadata = list(source_s2 = "theia"))
  expect_false(is.null(nemetonshiny:::.reconcile_fordead_state(proj, 4)))
  # Projet Sen2Cor (defaut) : le run n'existe que dans l'autre source -> lu quand meme.
  expect_false(is.null(nemetonshiny:::.reconcile_fordead_state(list(path = p, metadata = list()), 4)))
  expect_null(nemetonshiny:::.reconcile_fordead_state(list(path = p, metadata = list()), 9))
  out <- nemetonshiny:::.resolve_fordead_output_dir(proj, 4)
  expect_identical(dirname(out), normalizePath(paste0(fd, "_theia"), winslash = "/"))
  out0 <- nemetonshiny:::.resolve_fordead_output_dir(list(path = p, metadata = list()), 4)
  expect_identical(dirname(out0), normalizePath(paste0(fd, "_sen2cor"), winslash = "/"))
  expect_match(nemetonshiny:::.extract_mask_run_id(proj, "FORDEAD", 4), "20260101", fixed = TRUE)
})

