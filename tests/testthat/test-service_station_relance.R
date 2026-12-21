# Mission 317 : relance du calcul de station (ADR 0007). Aucun vrai pipeline :
# sylvostation et callr::r_bg sont remplaces par des doublures.

.fab_px <- function(vivant = TRUE, resultat = NULL, pid = 424242L, tues = NULL) {
  env <- new.env()
  env$tues <- tues
  list(
    get_pid = function() pid,
    is_alive = function() vivant,
    get_result = function() if (inherits(resultat, "error")) stop(resultat) else resultat,
    kill_tree = function() { assign("tues", c(get("tues", env), pid), env); invisible(TRUE) },
    kill = function() invisible(TRUE),
    env = env
  )
}

.rel_cadre <- function(dossier, depot = TRUE, paquet = TRUE, check_erreur = NULL, ser = "C20") {
  dir.create(file.path(dossier, "proj", "data"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(dossier, "depot"), showWarnings = FALSE)
  withr::local_options(nemetonshiny.sylvostation_depot = if (depot) file.path(dossier, "depot"),
                       .local_envir = parent.frame())
  withr::local_envvar(SYLVOSTATION_DEPOT = NA, .local_envir = parent.frame())
  fns <- list(
    check_station_prereqs = function(depot, config = "config.yml", script = "_targets.R") {
      if (!is.null(check_erreur)) stop(check_erreur)
      invisible(list(depot = depot, config = config, avertissements = "GRASS absent",
                     cfg = list(ser_code = ser)))
    },
    run_station = function(...) NULL,
    station_progress = function(store) list(etat = "en_cours", total = 10L, terminees = 4L)
  )
  testthat::local_mocked_bindings(
    .sylvostation_fn = function(nom) if (paquet) fns[[nom]] else NULL,
    get_project_path = function(id) file.path(dossier, "proj"),
    .env = parent.frame(), .package = "nemetonshiny")
  invisible(fns)
}

.erreur_prereq <- function(cause, msg) {
  structure(class = c(paste0("sylvostation_prerequis_", cause), "sylvostation_prerequis", "error", "condition"),
            list(message = msg, call = NULL))
}

test_that("sans sylvostation : bouton refuse, raison dite en FR et EN", {
  withr::with_tempdir({
    .rel_cadre(getwd(), paquet = FALSE)
    for (l in c("fr", "en")) {
      i18n <- get_i18n(l)
      pre <- station_relance_prerequis(i18n, file.path(getwd(), "proj"))
      expect_false(pre$ok)
      expect_equal(pre$raisons, i18n$t("station_rel_pre_paquet"))
    }
    expect_error(station_relance_lancer("p", get_i18n("fr")), "sylvostation")
  })
})

test_that("sans dossier de depot connu : refuse, raison dite", {
  withr::with_tempdir({
    .rel_cadre(getwd(), depot = FALSE)
    pre <- station_relance_prerequis(get_i18n("en"), file.path(getwd(), "proj"))
    expect_false(pre$ok)
    expect_match(pre$raisons, "SYLVOSTATION_DEPOT")
  })
})

test_that("chaque prerequis manquant est dit en clair (FR/EN)", {
  for (cause in c("depot", "script", "config", "sylvigenese", "targets")) {
    withr::with_tempdir({
      .rel_cadre(getwd(), check_erreur = .erreur_prereq(cause, "detail-xyz"))
      for (l in c("fr", "en")) {
        i18n <- get_i18n(l)
        pre <- station_relance_prerequis(i18n, file.path(getwd(), "proj"))
        expect_false(pre$ok, info = cause)
        expect_equal(pre$raisons, sprintf(i18n$t(paste0("station_rel_pre_", cause)), "detail-xyz"))
      }
    })
  }
})

test_that("prerequis satisfaits : ok, avertissements remontes", {
  withr::with_tempdir({
    .rel_cadre(getwd())
    pre <- station_relance_prerequis(get_i18n("fr"), file.path(getwd(), "proj"))
    expect_true(pre$ok)
    expect_equal(pre$avertissements, "GRASS absent")
  })
})

test_that("lancement : nice -n 15 dans la commande, travail enregistre, un seul a la fois", {
  withr::with_tempdir({
    .rel_cadre(getwd())
    appels <- list()
    px <- .fab_px()
    testthat::local_mocked_bindings(
      .station_spawn = function(depot, config, store, log) {
        appels[[length(appels) + 1L]] <<- list(depot = depot, config = config, store = store)
        px
      }, .package = "nemetonshiny")
    i18n <- get_i18n("fr")
    job <- station_relance_lancer("p317", i18n)
    expect_equal(job$statut, "en_cours")
    expect_equal(job$pid, 424242L)
    expect_equal(job$type, "station")
    expect_length(appels, 1L)
    # deuxieme lancement : refuse tant que le processus de CETTE session tourne
    pre <- station_relance_prerequis(i18n, file.path(getwd(), "proj"), "p317")
    expect_false(pre$ok)
    expect_match(pre$raisons[1], "d\u00e9j\u00e0 en cours")
    expect_error(station_relance_lancer("p317", i18n), "d\u00e9j\u00e0 en cours")
    expect_length(appels, 1L)
    rm(list = "p317", envir = .station_procs)
  })
})

test_that("le wrapper passe a callr lance bien R sous nice -n 15", {
  d <- tempfile("w"); dir.create(d)
  w <- .station_wrapper_nice(d)
  txt <- readLines(w)
  expect_true(any(grepl("exec nice -n 15 ", txt, fixed = TRUE)))
  expect_true(any(grepl(file.path(R.home("bin"), "R"), txt, fixed = TRUE)))
  expect_equal(file.access(w, 1L)[[1]], 0L)
  # .station_spawn transmet ce wrapper (arch) a callr::r_bg
  vu <- NULL
  testthat::local_mocked_bindings(
    r_bg = function(func, args, arch, ...) { vu <<- list(arch = arch, args = args); "px" },
    .package = "callr")
  expect_equal(.station_spawn("/d", "c.yml", "/s", "/l"), "px")
  expect_true(grepl("R-nice15$", vu$arch))
  expect_equal(vu$args$depot, "/d")
})

test_that("annulation : tue seulement le processus lance, par son identifiant", {
  withr::with_tempdir({
    .rel_cadre(getwd())
    px <- .fab_px(pid = 777001L)
    testthat::local_mocked_bindings(.station_spawn = function(...) px, .package = "nemetonshiny")
    testthat::local_mocked_bindings(
      pskill = function(...) stop("aucun signal par numero de processus"), .package = "tools")
    station_relance_lancer("p317", get_i18n("fr"))
    expect_true(station_relance_annuler("p317"))
    expect_equal(px$env$tues, 777001L)
    job <- .mcp_job_read(file.path(getwd(), "proj"))
    expect_equal(job$statut, "annule")
    # le processus n'est plus connu : une seconde annulation ne vise rien
    expect_false(station_relance_annuler("p317"))
    expect_false(exists("p317", envir = .station_procs, inherits = FALSE))
  })
})

test_that("progression : cibles terminees / totales et journal", {
  withr::with_tempdir({
    .rel_cadre(getwd())
    testthat::local_mocked_bindings(.station_spawn = function(...) .fab_px(), .package = "nemetonshiny")
    station_relance_lancer("p317", get_i18n("fr"))
    writeLines(c("l1", "l2"), file.path(getwd(), "proj", "data", "compute_station.log"))
    pg <- station_relance_progression("p317")
    expect_equal(c(pg$terminees, pg$total), c(4L, 10L))
    expect_equal(pg$journal, c("l1", "l2"))
    rm(list = "p317", envir = .station_procs)
  })
})

test_that("fin reussie : import appele sur le contrat, ancien garde (via l'import)", {
  withr::with_tempdir({
    .rel_cadre(getwd())
    contrat <- file.path(getwd(), "sortie", "station-gradients.json")
    dir.create(dirname(contrat)); writeLines("{}", contrat)
    px <- .fab_px(vivant = FALSE, resultat = list(contrat = contrat, ser = "C20"))
    testthat::local_mocked_bindings(.station_spawn = function(...) px, .package = "nemetonshiny")
    station_relance_lancer("p317", get_i18n("fr"))
    importe <- NULL
    testthat::local_mocked_bindings(
      importer_livrable_station = function(contrat, ugf, project_path, ...) {
        importe <<- list(contrat = contrat, ugf = ugf, pp = project_path)
        list(producteur = "sylvostation", ancien = "anciens/x")
      }, .package = "nemetonshiny")
    fin <- station_relance_finaliser("p317", get_i18n("fr"), ugf = "UGF")
    expect_equal(fin$statut, "termine")
    expect_equal(importe$contrat, contrat)
    expect_equal(importe$ugf, "UGF")
    expect_equal(fin$res$ancien, "anciens/x")
    expect_equal(.mcp_job_read(file.path(getwd(), "proj"))$statut, "termine")
    # plus rien a finaliser
    expect_null(station_relance_finaliser("p317", get_i18n("fr"), ugf = "UGF"))
  })
})

test_that("calcul encore vivant : rien n'est importe", {
  withr::with_tempdir({
    .rel_cadre(getwd())
    testthat::local_mocked_bindings(.station_spawn = function(...) .fab_px(vivant = TRUE),
                                    .package = "nemetonshiny")
    station_relance_lancer("p317", get_i18n("fr"))
    testthat::local_mocked_bindings(
      importer_livrable_station = function(...) stop("ne doit pas etre appele"), .package = "nemetonshiny")
    expect_null(station_relance_finaliser("p317", get_i18n("fr"), ugf = "UGF"))
    rm(list = "p317", envir = .station_procs)
  })
})

test_that("echec du calcul ou de l'import : message clair, livrable actif intact", {
  for (cas in c("calcul", "sans_contrat", "import")) {
    withr::with_tempdir({
      .rel_cadre(getwd())
      actif <- file.path(getwd(), "proj", "station", "sylvostation", "gradients.tif")
      dir.create(dirname(actif), recursive = TRUE); writeLines("ACTIF", actif)
      contrat <- file.path(getwd(), "c.json"); writeLines("{}", contrat)
      res <- switch(cas,
        calcul = simpleError("pipeline en echec"),
        sans_contrat = list(contrat = structure(NA_character_, raison = "ligne 16 bis")),
        import = list(contrat = contrat))
      testthat::local_mocked_bindings(.station_spawn = function(...) .fab_px(vivant = FALSE, resultat = res),
                                      .package = "nemetonshiny")
      testthat::local_mocked_bindings(
        importer_livrable_station = function(...) stop("contrat refuse"), .package = "nemetonshiny")
      station_relance_lancer("p317", get_i18n("fr"))
      fin <- station_relance_finaliser("p317", get_i18n("fr"), ugf = "UGF")
      expect_equal(fin$statut, "echec", info = cas)
      expect_true(nzchar(fin$message))
      expect_equal(readLines(actif), "ACTIF", info = cas)
      expect_equal(.mcp_job_read(file.path(getwd(), "proj"))$statut, "echec")
    })
  }
})

test_that("textes de la relance : FR et EN presents, cles <= 30 caracteres", {
  cles <- grep("^station_(rel_|recalculer)", names(TRANSLATIONS), value = TRUE)
  expect_gte(length(cles), 20L)
  for (k in cles) {
    expect_lte(nchar(k), 30L)
    expect_true(nzchar(TRANSLATIONS[[k]]$fr) && nzchar(TRANSLATIONS[[k]]$en), info = k)
  }
  expect_match(TRANSLATIONS$station_rel_confirm$fr, "61 dalles")
  expect_match(TRANSLATIONS$station_rel_confirm$en, "61 tiles")
})

test_that("jamais automatique : aucun appel de lancement hors du bouton", {
  src <- list.files(testthat::test_path("..", "..", "R"), "\\.R$", full.names = TRUE)
  skip_if(!length(src), "pas de sources R")
  appels <- Filter(function(f) any(grepl("station_relance_lancer(", readLines(f, warn = FALSE), fixed = TRUE)), src)
  expect_equal(basename(appels), "mod_project.R")
  mod <- readLines(file.path(dirname(src[1]), "mod_project.R"))
  i <- grep("station_relance_lancer(", mod, fixed = TRUE)
  ouvert <- grep("observeEvent\\(input\\$station_lancer", mod)
  expect_true(length(i) == 1L && length(ouvert) == 1L && ouvert < i && i - ouvert < 6L)
})

# ---- reprise 1 : jamais de signal sur un numero lu dans un fichier -----------

test_that("pid etranger dans compute_job.json : aucun signal, travail perdu, nouveau calcul permis", {
  withr::with_tempdir({
    .rel_cadre(getwd())
    pp <- file.path(getwd(), "proj")
    .mcp_job_write(pp, list(job_id = "vieux", type = "station", statut = "en_cours",
                            pid = Sys.getpid(), lance_a = .mcp_now()))
    testthat::local_mocked_bindings(
      pskill = function(...) stop("signal interdit"), .package = "tools")
    i18n <- get_i18n("fr")
    expect_false(station_relance_annuler("p317"))
    expect_true(station_relance_prerequis(i18n, pp, "p317")$ok)
    fin <- station_relance_finaliser("p317", i18n, ugf = "UGF")
    expect_equal(fin$statut, "echec")
    expect_equal(fin$message, i18n$t("station_rel_perdu"))
    expect_equal(.mcp_job_read(pp)$statut, "echec")
    # et un nouveau calcul part
    .mcp_job_write(pp, list(job_id = "vieux", type = "station", statut = "en_cours",
                            pid = Sys.getpid(), lance_a = .mcp_now()))
    testthat::local_mocked_bindings(.station_spawn = function(...) .fab_px(), .package = "nemetonshiny")
    expect_equal(station_relance_lancer("p317", i18n)$statut, "en_cours")
    rm(list = "p317", envir = .station_procs)
  })
})

test_that("un autre travail (calcul) en cours bloque le calcul de station", {
  withr::with_tempdir({
    .rel_cadre(getwd())
    pp <- file.path(getwd(), "proj")
    .mcp_job_write(pp, list(job_id = "j", type = "calcul", statut = "en_cours",
                            pid = Sys.getpid(), lance_a = .mcp_now()))
    expect_false(station_relance_prerequis(get_i18n("fr"), pp, "p317")$ok)
  })
})

# ---- reprise 1 : configuration et magasin par projet --------------------------

test_that("configurations du depot listees, reglage range dans le projet, relu", {
  withr::with_tempdir({
    .rel_cadre(getwd())
    pp <- file.path(getwd(), "proj")
    for (f in c("config.yml", "config-marsannay.yml", "autre.yml")) writeLines("a: 1", file.path("depot", f))
    writeLines("store: data/marsannay/_targets", file.path("depot", "config-marsannay.yml"))
    i18n <- get_i18n("fr")
    pre <- station_relance_prerequis(i18n, pp, "p317")
    expect_equal(pre$configs, c("config-marsannay.yml", "config.yml"))
    expect_equal(c(pre$config, pre$store), c("config.yml", "_targets"))
    pre <- station_relance_prerequis(i18n, pp, "p317", config = "config-marsannay.yml")
    expect_equal(pre$store, "data/marsannay/_targets")
    testthat::local_mocked_bindings(.station_spawn = function(depot, config, store, log) {
      expect_equal(c(config, store), c("config-marsannay.yml", "data/marsannay/_targets"))
      .fab_px()
    }, .package = "nemetonshiny")
    station_relance_lancer("p317", i18n, config = "config-marsannay.yml")
    expect_equal(station_relance_reglage(pp), list(config = "config-marsannay.yml",
                                                   store = "data/marsannay/_targets"))
    expect_true(file.exists(file.path(pp, "station", "relance.json")))
    rm(list = "p317", envir = .station_procs)
    # le reglage du projet est la proposition suivante
    expect_equal(station_relance_prerequis(i18n, pp, "p317")$config, "config-marsannay.yml")
  })
})

test_that("variable SYLVOSTATION_CONFIG (et non _APP) propose la configuration", {
  withr::with_tempdir({
    .rel_cadre(getwd())
    pp <- file.path(getwd(), "proj")
    withr::local_envvar(SYLVOSTATION_CONFIG = "config-x.yml", SYLVOSTATION_CONFIG_APP = "config-y.yml")
    expect_equal(station_relance_prerequis(get_i18n("fr"), pp)$config, "config-x.yml")
  })
})

test_that("SER de la configuration differente de celle du livrable actif : refus avec la raison", {
  withr::with_tempdir({
    .rel_cadre(getwd(), ser = "D11")
    pp <- file.path(getwd(), "proj")
    testthat::local_mocked_bindings(
      lire_livrable_station = function(...) list(contrat = list(ser = "C20")), .package = "nemetonshiny")
    for (l in c("fr", "en")) {
      i18n <- get_i18n(l)
      pre <- station_relance_prerequis(i18n, pp, "p317", "config-marsannay.yml")
      expect_false(pre$ok)
      expect_equal(pre$raisons, sprintf(i18n$t("station_rel_pre_ser"), "config-marsannay.yml", "D11", "C20"))
    }
    expect_match(TRANSLATIONS$station_rel_pre_ser$fr, "calcule la SER")
    # meme SER : accepte
    .rel_cadre(getwd(), ser = "C20")
    expect_true(station_relance_prerequis(get_i18n("fr"), pp, "p317")$ok)
  })
})

test_that("hors Linux/macOS : refuse avec la raison", {
  withr::with_tempdir({
    .rel_cadre(getwd())
    testthat::local_mocked_bindings(.station_os_ok = function() FALSE, .package = "nemetonshiny")
    pre <- station_relance_prerequis(get_i18n("en"), file.path(getwd(), "proj"))
    expect_false(pre$ok)
    expect_equal(pre$raisons, get_i18n("en")$t("station_rel_pre_os"))
  })
})

# ---- reprise 1 : connecteur MCP ------------------------------------------------

test_that("mcp_annuler_calcul : travail de station = message juste, rien d'annule", {
  withr::with_tempdir({
    dir.create(file.path("proj", "data"), recursive = TRUE)
    pp <- file.path(getwd(), "proj")
    testthat::local_mocked_bindings(
      .mcp_resolve_project = function(p) "p317", get_project_path = function(id) pp,
      cancel_computation = function(id) stop("ne doit pas etre appele"),
      .package = "nemetonshiny")
    .mcp_job_write(pp, list(job_id = "j", type = "station", statut = "en_cours",
                            pid = Sys.getpid(), lance_a = .mcp_now()))
    r <- jsonlite::fromJSON(as.character(mcp_annuler_calcul("p317")))
    expect_false(r$annule)
    expect_equal(r$type, "station")
    expect_match(r$message, "calcul de station")
    expect_false(grepl("rapport ou croisement", r$message))
  })
})

test_that(".mcp_calcule_le ignore la fin d'un calcul de station", {
  withr::with_tempdir({
    dir.create(file.path("proj", "data"), recursive = TRUE)
    pp <- file.path(getwd(), "proj")
    .mcp_job_write(pp, list(type = "station", statut = "termine", fin_a = "2026-12-21T10:00:00"))
    expect_true(is.na(.mcp_calcule_le(pp)))
    .mcp_job_write(pp, list(type = "calcul", statut = "termine", fin_a = "2026-12-21T10:00:00"))
    expect_match(.mcp_calcule_le(pp), "^2026-12-21T10:00:00")
  })
})

# ---- reprise 1 : bouton grise dans le module -----------------------------------

test_that("module : bouton grise avec les raisons sans sylvostation, actif sinon", {
  skip_if_not_installed("shiny")
  withr::with_tempdir({
    for (cas in c("sans", "avec")) {
      .rel_cadre(getwd(), paquet = (cas == "avec"))
      pp <- file.path(getwd(), "proj")
      testthat::local_mocked_bindings(
        get_app_options = function() list(language = "fr"),
        deny_if_readonly = function(...) FALSE, .package = "nemetonshiny")
      st <- shiny::reactiveValues(current_project = NULL, project_id = "p317", refresh_projects = NULL,
                                  project_status = NULL, current_user = NULL)
      shiny::testServer(mod_project_server, args = list(app_state = st, selected_parcels = shiny::reactiveVal(NULL)), {
        html <- as.character(output$station_relance$html)
        if (cas == "sans") {
          expect_match(html, "disabled")
          expect_match(html, "sylvostation n'est pas install")
        } else {
          expect_false(grepl("disabled", html))
        }
        expect_match(html, "station_recalculer")
      })
    }
  })
})
