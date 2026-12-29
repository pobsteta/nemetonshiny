# Mission 387 : calcul de la carte des evenements, moteurs simules.

evc_aoi <- function() {
  sf::st_sf(geometry = sf::st_sfc(sf::st_polygon(list(rbind(
    c(800000, 6700000), c(800100, 6700000), c(800100, 6700100),
    c(800000, 6700100), c(800000, 6700000)))), crs = 2154))
}

evc_sources <- function(codes = character()) {
  s <- data.frame(source = c("signatures", "sentinel2", "bdforet",
                             "voisinage", "feux", "radar", "icd"),
                  statut = "lue", code = "ok", consequence = "", message = "")
  for (n in names(codes)) s$code[s$source == n] <- codes[[n]]
  s
}

# Moteurs simules. `appels` note ce qui a ete appele.
evc_moteurs <- function(appels, codes = character(), radar = NULL,
                        modele = function() "modele.rds", foret = TRUE,
                        env = parent.frame()) {
  testthat::local_mocked_bindings(
    .evt_moteur_modele = modele,
    .evt_moteur_radar = radar %||% function(aoi, debut, fin, dossier, ...) {
      appels$radar <- (appels$radar %||% 0L) + 1L
      appels$debut <- debut
      file.create(file.path(dossier, "objets.tif"))
      warning(structure(class = c("nemetonsar_avertissement_bascule",
                                  "warning", "condition"),
                        list(message = "bascule", call = NULL)))
      list(bascule_s1 = list(date = as.Date("2026-06-30"),
                             periode_apres = TRUE, nb_objets_apres = 4L))
    },
    .evt_moteur_carte = function(aoi, s2_dir, dir, icd = NULL, radar = NULL,
                                 model = NULL, progress = NULL) {
      progress("essences", 5L, 7L, "debut")
      appels$radar_dir <- radar
      if (!foret) return(list(events = NULL, sources = evc_sources()))
      sortie <- file.path(dir, "evenements")
      dir.create(sortie, recursive = TRUE, showWarnings = FALSE)
      writeLines("nouvelle", file.path(sortie, "evenements.tif"))
      list(events = TRUE, sources = evc_sources(codes))
    },
    .package = "nemetonshiny", .env = env)
}

evc_calcul <- function(proj, ...) {
  .evenements_enfant(proj, evc_aoi(), s2_dir = proj,
                     etat_path = file.path(proj, "etat.json"), ...)
}

evc_ancienne <- function(proj) {
  dir.create(events_dir(proj), recursive = TRUE)
  writeLines("importee", file.path(events_dir(proj), "evenements.tif"))
}

evc_carte <- function(proj) {
  readLines(file.path(events_dir(proj), "evenements.tif"))
}

test_that("paquet absent ou trop ancien : nomme avec sa version", {
  expect_null(.evt_paquets_manquants(function(p) "9999.1.1"))
  expect_match(.evt_paquets_manquants(function(p) NA_character_),
               "alphaearthnemeton \\(>= 2026.12.1\\).*nemetonsar.*ranger")
  v <- function(p) if (p == "nemetonsar") "2026.12.1" else "9999.1.1"
  expect_equal(.evt_paquets_manquants(v, function() FALSE),
               "nemetonsar (>= 2026.12.2)")
  # Tag v2026.12.2, qui s'annonce 2026.12.1.
  expect_null(.evt_paquets_manquants(v, function() TRUE))
})

test_that("calcul : publie, bascule interceptee sans perdre la carte", {
  proj <- withr::local_tempdir()
  evc_ancienne(proj)
  appels <- new.env()
  evc_moteurs(appels)
  expect_no_warning(res <- evc_calcul(proj))
  expect_equal(res, list(status = "ok", degrade = FALSE))
  expect_equal(evc_carte(proj), "nouvelle")
  s <- events_sources(proj)
  expect_equal(s$radar$bascule$nb, 4L)
  expect_equal(appels$debut, as.Date("2019-01-01"))
  expect_equal(events_lire_etape(file.path(proj, "etat.json"))$etape,
               "essences")
  # Meme jour, meme emprise : le radar n'est pas retelecharge, sauf force.
  evc_calcul(proj)
  expect_equal(appels$radar, 1L)
  expect_true(events_sources(proj)$radar$repris)
  evc_calcul(proj, forcer = TRUE)
  expect_equal(appels$radar, 2L)
})

test_that("radar en panne : la carte sort quand meme et le dit", {
  proj <- withr::local_tempdir()
  appels <- new.env()
  evc_moteurs(appels, codes = c(radar = "non_fourni"),
              radar = function(...) stop("service muet"))
  res <- evc_calcul(proj)
  expect_true(res$degrade)
  expect_null(appels$radar_dir)
  s <- events_sources(proj)$sources
  expect_equal(s$code[s$source == "radar"], "panne")
})

test_that("chaque source manquante degrade le calcul", {
  for (n in c("feux", "icd", "bdforet", "voisinage")) {
    proj <- withr::local_tempdir()
    evc_moteurs(new.env(), codes = stats::setNames("panne", n))
    expect_true(evc_calcul(proj)$degrade, info = n)
  }
})

test_that("sans modele ou sans foret : saute, l'ancienne carte reste", {
  proj <- withr::local_tempdir()
  evc_ancienne(proj)
  appels <- new.env()
  evc_moteurs(appels, modele = function() stop("offline"))
  expect_equal(evc_calcul(proj)$cle, "evt_modele_absent")
  expect_null(appels$radar)
  evc_moteurs(appels, foret = FALSE)
  expect_equal(evc_calcul(proj)$cle, "evt_sans_foret")
  expect_equal(evc_carte(proj), "importee")
})

test_that("echec du croisement : l'erreur sort, la carte importee reste", {
  proj <- withr::local_tempdir()
  evc_ancienne(proj)
  evc_moteurs(new.env())
  testthat::local_mocked_bindings(
    .evt_moteur_carte = function(...) stop("signatures"),
    .package = "nemetonshiny")
  expect_error(evc_calcul(proj), "signatures")
  expect_equal(evc_carte(proj), "importee")
})

test_that("arret demande : rien n'est publie", {
  proj <- withr::local_tempdir()
  evc_ancienne(proj)
  evc_moteurs(new.env())
  drapeau <- file.path(proj, "arret.flag")
  file.create(drapeau)
  expect_equal(evc_calcul(proj, cancel_path = drapeau)$status, "cancelled")
  expect_equal(evc_carte(proj), "importee")
})

# --- Module : bouton et etape, meme chemin ----------------------------------

evc_tache <- function(appels) {
  st <- shiny::reactiveVal("initial")
  res <- NULL
  appels$finir <- function(x) {
    res <<- x
    st("success")
  }
  list(status = function() st(), result = function() res,
       invoke = function(args, marker_path = NULL) {
         appels$args <- args
         st("running")
       })
}

evc_module <- function(proj, appels, code, entrees = NULL,
                       env = parent.frame()) {
  dir.create(file.path(proj, "S2A_1"), showWarnings = FALSE)
  file.create(file.path(proj, "S2A_1", "B8A.tif"))
  testthat::local_mocked_bindings(
    ug_build_sf = function(projet) NULL,
    run_events_async = function() evc_tache(appels),
    events_entrees = function(project) entrees %||% list(
      ok = TRUE, path = proj, aoi = evc_aoi(), s2_dir = proj, icd = NULL),
    .package = "nemetonshiny", .env = env)
  app_state <- shiny::reactiveValues(
    language = "fr",
    current_project = list(id = "a", path = proj, metadata = list()))
  eval(substitute(shiny::testServer(mod_monitoring_events_server,
                                    args = list(app_state = app_state), code),
                  list(code = substitute(code))))
}

evc_requete <- function(forcer = FALSE, run = "r1") {
  list(run_id = run, step_id = "sante_evenements", forcer = forcer,
       ts = Sys.time())
}

test_that("etape : lancee, repondue, puis a jour, puis forcee", {
  proj <- withr::local_tempdir()
  appels <- new.env()
  evc_module(proj, appels, {
    session$flushReact()
    app_state$pipeline_request <- evc_requete()
    session$flushReact()
    expect_equal(appels$args$path, proj)
    expect_false(appels$args$forcer)
    evc_ancienne(proj)
    writeLines('{"sources":[]}', file.path(events_dir(proj), "sources.json"))
    appels$finir(list(status = "ok", degrade = FALSE))
    session$flushReact()
    expect_equal(app_state$pipeline_answer$status, "ok")
    appels$args <- NULL
    app_state$pipeline_request <- evc_requete(run = "r2")
    session$flushReact()
    expect_equal(app_state$pipeline_answer$status, "skipped")
    expect_null(appels$args)
    app_state$pipeline_request <- evc_requete(forcer = TRUE, run = "r3")
    session$flushReact()
    expect_true(appels$args$forcer)
  })
})

test_that("etape sans paquet : sautee avec sa raison", {
  proj <- withr::local_tempdir()
  evc_module(proj, new.env(), {
    session$flushReact()
    app_state$pipeline_request <- evc_requete()
    session$flushReact()
    expect_equal(app_state$pipeline_answer$status, "skipped")
    expect_match(app_state$pipeline_answer$message, "nemetonsar")
  }, entrees = list(ok = FALSE, cle = "evt_paquet_absent",
                    arg = "nemetonsar (>= 2026.12.2)"))
})

test_that("bouton, arret et changement de projet pendant le calcul", {
  proj <- withr::local_tempdir()
  appels <- new.env()
  evc_module(proj, appels, {
    session$setInputs(calculer = 1L)
    expect_equal(appels$args$path, proj)
    expect_match(output$avancement$html, "Calcul en cours")
    app_state$current_project <- list(id = "b", path = tempfile(),
                                      metadata = list())
    session$flushReact()
    expect_match(output$avancement$html, "autre projet")
    session$setInputs(arreter = 1L)
    expect_true(file.exists(appels$args$cancel_path))
    appels$finir(list(status = "ok", degrade = FALSE))
    session$flushReact()
    expect_null(session$returned$en_cours())
    # Arrete : pas de cle « a jour ».
    expect_null(app_state$pipeline_answer)
  })
})

test_that("sources manquantes dites a l'ecran, feux compris", {
  proj <- withr::local_tempdir()
  evc_ancienne(proj)
  jsonlite::write_json(
    list(date = "2026-12-29 10:00",
         sources = evc_sources(c(feux = "panne", radar = "non_fourni")),
         radar = list(bascule = list(date = "2026-06-30", nb = 4L))),
    file.path(events_dir(proj), "sources.json"), auto_unbox = TRUE)
  evc_module(proj, new.env(), {
    expect_match(output$sources$html, "un feu peut")
    expect_match(output$sources$html, "Radar")
    expect_match(output$sources$html, "2026-06-30")
    expect_false(grepl("Signatures", output$sources$html))
  })
})

test_that("l'etape suit l'ICD dans la chaine", {
  ids <- pipeline_all_step_ids()
  expect_equal(which(ids == "sante_evenements"), which(ids == "sante_icd") + 1L)
})
