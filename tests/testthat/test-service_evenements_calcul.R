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
                       env = parent.frame(), ugf = NULL) {
  dir.create(file.path(proj, "S2A_1"), showWarnings = FALSE)
  file.create(file.path(proj, "S2A_1", c("B8A.tif", "B12.tif", "SCL.tif")))
  testthat::local_mocked_bindings(
    ug_build_sf = function(projet) NULL,
    run_events_async = function() evc_tache(appels),
    events_entrees = function(project) entrees %||% list(
      ok = TRUE, path = proj, aoi = evc_aoi(), s2_dir = proj, icd = NULL),
    .package = "nemetonshiny", .env = env)
  app_state <- shiny::reactiveValues(
    language = "fr",
    current_project = list(id = "a", path = proj, metadata = list(),
                           indicators_sf = ugf))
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

# --- Reprise 1 --------------------------------------------------------------

test_that("une scene sans B8A, B12 et SCL ne compte pas", {
  d <- withr::local_tempdir()
  for (n in c("complete", "partielle")) dir.create(file.path(d, n))
  file.create(file.path(d, "complete", c("B8A.tif", "B12.tif", "SCL.tif")))
  file.create(file.path(d, "partielle", "B8A.tif"))
  expect_equal(.evt_scenes(d), "complete")
})

test_that("un ICD dont les coupes viennent de SUFOSAT n'est pas passe", {
  proj <- withr::local_tempdir()
  zone <- file.path(proj, "icd", "zone_1")
  dir.create(file.path(zone, "annuel"), recursive = TRUE)
  f <- file.path(zone, "annuel", "2026.tif")
  file.create(f)
  temoin <- function(v) writeLines(sprintf('{"coupes_retirees":%s}', v),
                                   file.path(zone, "app_icd.json"))
  temoin("true")
  expect_true(.evt_icd_sufosat(f, proj, list()))
  temoin("false")
  expect_false(.evt_icd_sufosat(f, proj, list()))
  # Sans temoin : prudence seulement si le cache SUFOSAT est la et actif.
  unlink(file.path(zone, "app_icd.json"))
  expect_false(.evt_icd_sufosat(f, proj, list()))
  d <- file.path(proj, "cache", "layers", "sufosat")
  dir.create(d, recursive = TRUE)
  file.create(file.path(d, c("dates_a.tif", "proba_a.tif")))
  expect_true(.evt_icd_sufosat(f, proj, list()))
  expect_false(.evt_icd_sufosat(f, proj, list(sufosat = list(enabled = FALSE))))
})

test_that("ICD ecarte : dit a l'ecran, sans empecher l'etape d'etre a jour", {
  proj <- withr::local_tempdir()
  evc_moteurs(new.env(), codes = c(icd = "non_fourni"))
  res <- evc_calcul(proj, icd_ecarte = TRUE)
  expect_false(res$degrade)
  s <- events_sources(proj)$sources
  expect_equal(s$code[s$source == "icd"], "sufosat")
})

test_that("sans foret dans la BD Foret du projet : pas de radar", {
  proj <- withr::local_tempdir()
  d <- file.path(proj, "cache", "layers")
  dir.create(d, recursive = TRUE)
  bd <- evc_aoi()
  bd$code_tfv <- "LA4"
  sf::st_write(bd, file.path(d, "bdforet.gpkg"), quiet = TRUE)
  appels <- new.env()
  evc_moteurs(appels)
  expect_equal(evc_calcul(proj)$cle, "evt_sans_foret")
  expect_null(appels$radar)
})

test_that("cause d'une panne radar : au journal, sans jeton ni chemin", {
  x <- .evt_expurger(
    "403 https://h/x.tif?sig=SECRET&se=1 dans /home/moi/projet/a.tif")
  expect_false(grepl("SECRET|se=1|/home/moi", x))
  expect_match(x, "403")
  proj <- withr::local_tempdir()
  evc_moteurs(new.env(), radar = function(...) stop("boum ?sig=SECRET"))
  journal <- testthat::capture_messages(evc_calcul(proj))
  expect_match(paste(journal, collapse = ""), "boum")
  expect_false(grepl("SECRET", paste(journal, collapse = "")))
})

test_that("arret : attente de 3 s comme les autres moteurs Sante", {
  vu <- NULL
  testthat::local_mocked_bindings(
    .sante_marker_stop = function(marker) vu <<- marker,
    .package = "nemetonshiny")
  m <- withr::local_tempfile()
  file.create(m)
  events_arreter(NULL, m)
  expect_equal(vu, m)
})

test_that("un calcul deja vivant sur le projet : refus, rien n'est efface", {
  proj <- withr::local_tempdir()
  travail <- events_travail_dir(proj)
  dir.create(travail, recursive = TRUE)
  drapeau <- file.path(travail, "arret.flag")
  file.create(drapeau)
  file.create(file.path(travail, "engine_run.json"))
  appels <- new.env()
  testthat::local_mocked_bindings(
    .capped_marker_alive = function(marker, ...) list(pid = 1L),
    .sante_marker_stop = function(marker) appels$tue <- marker,
    .package = "nemetonshiny")
  evc_module(proj, appels, {
    session$setInputs(calculer = 1L)
    expect_null(appels$args)
    expect_true(file.exists(file.path(events_travail_dir(proj), "arret.flag")))
    app_state$pipeline_request <- evc_requete()
    session$flushReact()
    expect_equal(app_state$pipeline_answer$status, "skipped")
    session$setInputs(arreter_vivant = 1L)
    expect_equal(basename(appels$tue), "engine_run.json")
  })
})

test_that("le bouton refuse pendant « Tout calculer » ou un moteur Sante", {
  proj <- withr::local_tempdir()
  appels <- new.env()
  testthat::local_mocked_bindings(
    .source_s2_moteurs_vivants = function(...) appels$moteurs,
    .package = "nemetonshiny")
  evc_module(proj, appels, {
    app_state$pipeline_running <- TRUE
    session$setInputs(calculer = 1L)
    expect_null(appels$args)
    app_state$pipeline_running <- FALSE
    appels$moteurs <- "icd"
    session$setInputs(calculer = 2L)
    expect_null(appels$args)
    appels$moteurs <- NULL
    session$setInputs(calculer = 3L)
    expect_equal(appels$args$path, proj)
  })
})

test_that("attributions : sous la carte et dans l'archive", {
  textes <- paste(events_attributions("2026"), collapse = "\n")
  for (m in c("Sentinel-1 RTC", "Planetary Computer", "CC BY 4.0",
              "Sentinel data 2018-2026", "EFFIS", "BD For",
              "Licence Ouverte 2.0", "AlphaEarth Foundations")) {
    expect_match(textes, m, fixed = TRUE)
  }
  proj <- withr::local_tempdir()
  evc_ancienne(proj)
  writeLines('{"date":"2026-12-29 10:00","sources":[]}',
             file.path(events_dir(proj), "sources.json"))
  z <- withr::local_tempfile(fileext = ".zip")
  events_zip(z, proj)
  expect_true("ATTRIBUTIONS.txt" %in% utils::unzip(z, list = TRUE)$Name)
  evc_module(proj, new.env(), {
    expect_match(output$attributions$html, "Planetary Computer")
  })
})

test_that("textes : plus d'import, et les feux manquants sont dits", {
  i18n <- get_i18n("fr")
  expect_false(grepl("import", i18n$t("evt_sans_projet")))
  expect_match(i18n$t("evt_code_anciens"), "pas vus")
  expect_match(get_i18n("en")$t("evt_code_anciens"), "not seen")
})

# --- Reprise 2 --------------------------------------------------------------

test_that("ICD non passe : le code 0 ne dit jamais « rien signale » seul", {
  libelles <- c("0" = "Rien signal\u00e9", "3" = "Feu")
  for (cas in list(list(code = "sufosat", attendu = TRUE),
                   list(code = "non_fourni", attendu = TRUE),
                   list(code = "ok", attendu = FALSE),
                   list(code = NULL, attendu = FALSE))) {   # ancienne carte
    proj <- withr::local_tempdir()
    evc_ancienne(proj)
    if (!is.null(cas$code)) {
      jsonlite::write_json(
        list(date = "2026-12-29 10:00",
             sources = evc_sources(c(icd = cas$code))),
        file.path(events_dir(proj), "sources.json"), auto_unbox = TRUE)
    }
    for (lang in c("fr", "en")) {
      l <- .events_libelles_evt(libelles, proj, get_i18n(lang))
      expect_equal(l[["3"]], "Feu")
      expect_equal(grepl(if (lang == "fr") "non suivi" else "not monitored",
                         l[["0"]]), cas$attendu, info = paste(cas$code, lang))
    }
  }
})

test_that("ICD non passe : legende, clic, tableau et archive le disent", {
  proj <- withr::local_tempdir()
  dir.create(events_dir(proj), recursive = TRUE)
  g <- terra::rast(nrows = 10, ncols = 10, xmin = 800000, xmax = 800100,
                   ymin = 6700000, ymax = 6700100, crs = "EPSG:2154")
  r <- terra::rast(g, nlyrs = 4)
  terra::values(r) <- cbind(rep(5, 100), rep(0, 100), NA, NA)
  names(r) <- c("essence", "evenement", "date_debut", "date_fin")
  terra::metags(r) <- c(CLASSES = '{"5":"Chenes"}',
                        EVENEMENTS = '{"0":"Rien signal\\u00e9"}')
  terra::writeRaster(r, file.path(events_dir(proj), "evenements.tif"),
                     datatype = "INT4S")
  jsonlite::write_json(
    list(date = "2026-12-29 10:00", sources = evc_sources(c(icd = "sufosat"))),
    file.path(events_dir(proj), "sources.json"), auto_unbox = TRUE)
  z <- withr::local_tempfile(fileext = ".zip")
  events_zip(z, proj)
  d <- withr::local_tempdir()
  utils::unzip(z, exdir = d)
  t <- paste(readLines(file.path(d, "LEGENDE.txt"), encoding = "UTF-8"),
             collapse = "\n")
  expect_match(t, "non suivi")
  expect_match(t, "not monitored")
  evc_module(proj, new.env(), ugf = evc_aoi(), code = {
    expect_match(session$returned$couche()$libelles, "non suivi")
    expect_match(output$tableau$html, "non suivi")
    pt <- sf::st_coordinates(sf::st_transform(
      sf::st_sfc(sf::st_point(c(800055, 6700055)), crs = 2154), 4326))
    session$setInputs(map_click = list(lng = pt[1], lat = pt[2]))
    expect_match(output$clic$html, "non suivi")
  })
})

# --- Reprise 3 --------------------------------------------------------------
test_that("aucun jeton ni chemin, erreurs comme avertissements", {
  for (x in c("a sig=SECRET&x", "u%3Fsig%3DSECRET", "a ?si\ng=SECRET",
              "sig=AB\nSECRET", "Authorization: Bearer SECRET",
              "token=SECRET st=SECRET")) {
    expect_false(grepl("SECRET", .evt_expurger(x)), info = x)
  }
  for (p in c("/home/a b/c d.tif", "/media/SECRET x/y", "/mnt/d/SECRET")) {
    expect_false(grepl("SECRET|a b|c d", .evt_expurger(paste("lu", p))), info = p)
  }
  testthat::local_mocked_bindings(
    .evt_moteur_radar = function(...) {
      warning("lent sig=SECRET")
      list()
    }, .package = "nemetonshiny")
  d <- withr::local_tempdir()
  j <- testthat::capture_messages(
    expect_no_warning(.evt_radar(evc_aoi(), file.path(d, "r"), TRUE)))
  expect_match(paste(j, collapse = ""), "lent")
  expect_false(grepl("SECRET", paste(j, collapse = "")))
})

test_that("reservation : un seul, perimee ignoree", {
  p <- withr::local_tempdir()
  expect_true(.evt_reserver(p))
  expect_false(.evt_reserver(p))
  expect_true(.evt_reserver(p, delai = -1))
  writeLines("999999999", file.path(.evt_verrou(p), "pid"))
  expect_true(.evt_reserver(p))
  .evt_liberer(p)
  expect_false(dir.exists(.evt_verrou(p)))
})

test_that("second clic avant le marqueur : refuse ; libere en succes et erreur", {
  proj <- withr::local_tempdir()
  appels <- new.env()
  evc_module(proj, appels, {
    for (fin in c("ok", "error")) {
      session$setInputs(calculer = 1 + (fin == "error") * 10)
      expect_true(dir.exists(.evt_verrou(proj)))
      expect_false(.evt_reserver(proj))
      appels$finir(list(status = fin, degrade = TRUE, detail = "x"))
      session$flushReact()
      expect_false(dir.exists(.evt_verrou(proj)))
      appels$relance <- TRUE
    }
    .evt_reserver(proj)
    appels$args <- NULL
    session$setInputs(calculer = 20)
    expect_null(appels$args)
  })
})

test_that("events_entrees() : jamais l'ICD filtre par SUFOSAT", {
  proj <- withr::local_tempdir()
  zone <- file.path(proj, "icd", "zone_1")
  dir.create(file.path(zone, "annuel"), recursive = TRUE)
  file.create(file.path(zone, "annuel", "2026.tif"))
  testthat::local_mocked_bindings(
    .evt_paquets_manquants = function(...) NULL,
    .resolve_s2_cache_dir = function(...) proj,
    .evt_scenes = function(...) "s",
    .icd_result_dir = function(...) file.path(proj, "icd"),
    .package = "nemetonshiny")
  e <- function() events_entrees(list(path = proj, parcels = evc_aoi(),
                                      metadata = list()))
  writeLines('{"coupes_retirees":true}', file.path(zone, "meta.json"))
  expect_null(e()$icd)   # meta.json seul
  expect_true(e()$icd_ecarte)
  unlink(file.path(zone, "meta.json"))
  writeLines('{"coupes_retirees":false}', file.path(zone, "app_icd.json"))
  expect_false(e()$icd_ecarte)
  Sys.setFileTime(file.path(zone, "annuel", "2026.tif"), Sys.time() + 120)
  expect_true(e()$icd_ecarte)   # raster plus recent que son temoin
  k <- function(x) .cle_etape_sante_evenements(proj, list(
    aoi = evc_aoi(), s2_dir = proj, icd = NULL, icd_ecarte = x))
  expect_false(identical(k(TRUE), k(FALSE)))
})

test_that("sous « Tout calculer », l'etape ne se refuse pas elle-meme", {
  proj <- withr::local_tempdir()
  appels <- new.env()
  evc_module(proj, appels, {
    session$flushReact()
    app_state$pipeline_running <- TRUE
    app_state$pipeline_request <- evc_requete()
    session$flushReact()
    expect_equal(appels$args$path, proj)
  })
})

test_that("attributions exactes", {
  t <- paste(events_attributions("2026"), collapse = " ")
  for (m in c("European Commission Joint Research Centre", "modified data",
              "Source : IGN", "(2006-2019)")) expect_match(t, m, fixed = TRUE)
})

# --- Reprise 4 --------------------------------------------------------------
test_that("page fermee puis arret : le worker libere le verrou", {
  proj <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    .run_capped = function(...) stop("enfant tue"),
    .icd_plafond_possible = function() TRUE,
    .ensure_async_plan = function(...) NULL,
    .package = "nemetonshiny")
  testthat::local_mocked_bindings(
    is_dev_package = function(...) FALSE, .package = "pkgload")
  # `helper-fixtures.R` neutralise `future_promise` : ici il faut un vrai
  # `future`, dont l'evaluation decide si la liberation a lieu.
  testthat::local_mocked_bindings(
    future_promise = function(expr, ...) {
      promises::as.promise(future::future(substitute(expr), substitute = FALSE,
                                          envir = parent.frame(), seed = TRUE))
    }, .package = "promises")
  ancien <- future::plan(future::sequential)
  on.exit(future::plan(ancien), add = TRUE)
  expect_true(.evt_reserver(proj))
  tache <- run_events_async()
  d <- events_travail_dir(proj)
  # Personne n'observe la tache : la page est fermee.
  shiny::isolate(tache$invoke(
    args = list(path = proj, etat_path = file.path(d, "etat.json"))))
  events_arreter(file.path(d, "arret.flag"), file.path(d, "engine_run.json"))
  for (i in 1:100) {
    if (!dir.exists(.evt_verrou(proj))) break
    later::run_now(0.1)
  }
  expect_true(.evt_reserver(proj))
})

test_that("l'enfant libere le verrou", {
  proj <- withr::local_tempdir()
  evc_moteurs(new.env())
  expect_true(.evt_reserver(proj))
  evc_calcul(proj)
  expect_false(dir.exists(.evt_verrou(proj)))
})

test_that("archive : ni le GeoPackage ni le TIF ne disent « rien signale » seul", {
  proj <- withr::local_tempdir()
  dir.create(events_dir(proj), recursive = TRUE)
  r <- terra::rast(nrows = 2, ncols = 2, xmin = 800000, xmax = 800020,
                   ymin = 6700000, ymax = 6700020, crs = "EPSG:2154")
  terra::values(r) <- c(0, 0, 3, 3)
  names(r) <- "evenement"
  terra::metags(r) <- c(EVENEMENTS = '{"0":"Rien signal\\u00e9","3":"Feu"}',
                        CLASSES = '{"5":"Chenes"}')
  terra::writeRaster(r, file.path(events_dir(proj), "evenements.tif"),
                     datatype = "INT4S")
  g <- rbind(evc_aoi(), evc_aoi())
  g$evenement <- c("Rien signal\u00e9", "Feu")
  sf::st_write(g, file.path(events_dir(proj), "evenements.gpkg"), quiet = TRUE)
  jsonlite::write_json(
    list(date = "2026-12-29 10:00", sources = evc_sources(c(icd = "sufosat"))),
    file.path(events_dir(proj), "sources.json"), auto_unbox = TRUE)
  z <- withr::local_tempfile(fileext = ".zip")
  events_zip(z, proj)
  d <- withr::local_tempdir()
  utils::unzip(z, exdir = d)
  x <- sf::st_read(file.path(d, "evenements.gpkg"), quiet = TRUE)
  expect_match(x$evenement[1], "non suivi")
  expect_equal(x$evenement[2], "Feu")
  lu <- events_lire(file.path(d, "evenements.tif"))
  expect_match(lu$evenements[["0"]], "non suivi")
  expect_equal(lu$classes[["5"]], "Chenes")
  expect_equal(as.vector(terra::values(lu$raster)), c(0, 0, 3, 3))
  # La carte du projet n'est pas touchee.
  expect_equal(events_lire(events_raster_path(proj))$evenements[["0"]],
               "Rien signal\u00e9")
})

test_that("expurger : garde ce qui suit l'adresse, sans coller les mots", {
  x <- .evt_expurger("GET https://h/x.tif?sig=SECRET HTTP 503\nservice muet")
  expect_match(x, "HTTP 503 service muet", fixed = TRUE)
  expect_false(grepl("SECRET", x))
  for (y in c("Bearer abc\nSECRET", "to\nken=SECRET", "a ?si\ng=SECRET",
              "sig=AB\nSECRET")) {
    expect_false(grepl("SECRET", .evt_expurger(y)), info = y)
  }
})

test_that("un calcul fini ne libere pas le verrou du suivant (mission 388)", {
  p <- withr::local_tempdir()
  expect_true(.evt_reserver(p, id = "ancien"))
  expect_true(.evt_reserver(p, delai = -1, id = "suivant"))
  .evt_liberer(p, "ancien")
  expect_true(dir.exists(.evt_verrou(p)))
  .evt_liberer(p, "suivant")
  expect_false(dir.exists(.evt_verrou(p)))
})

test_that("jeton JSON et identifiants d'URL masques (mission 388)", {
  x <- .evt_expurger('{"token":"abc123"} https://moi:secret@hote.fr/x')
  expect_no_match(x, "abc123|secret")
  expect_match(x, "hote.fr", fixed = TRUE)
})
