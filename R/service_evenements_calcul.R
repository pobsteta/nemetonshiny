# service_evenements_calcul.R - Calcul de la carte des evenements (mission 387).
#
# Aucun calcul d'evenement ici : radar par `nemetonsar::nemetonsar_run()`,
# croisement par `alphaearthnemeton::aef_event_map()` (jamais SUFOSAT). L'app
# enchaine, publie dans `<projet>/data/evenements/` et dit ce qui a manque.

# Versions minimales (les deux paquets sont en Suggests).
.EVT_PAQUETS <- c(alphaearthnemeton = "2026.12.1", nemetonsar = "2026.12.2",
                  ranger = "0")
# La carte radar commence en 2019 (nemetonsar).
.EVT_RADAR_DEBUT <- "2019-01-01"

.evt_version <- function(p) {
  tryCatch(as.character(utils::packageVersion(p)),
           error = function(e) NA_character_)
}

# Le tag v2026.12.2 de nemetonsar a ete pose avant le changement de numero : il
# s'annonce 2026.12.1. Il est reconnu a ce qu'il rend (`bascule_s1`).
.evt_nemetonsar_bascule <- function() {
  tryCatch(any(grepl("bascule_s1",
                     deparse(utils::getFromNamespace("nemetonsar_run",
                                                     "nemetonsar")),
                     fixed = TRUE)),
           error = function(e) FALSE)
}

# NULL si tout est la ; sinon "paquet (>= version)" separes par des virgules.
.evt_paquets_manquants <- function(version = .evt_version,
                                   bascule = .evt_nemetonsar_bascule) {
  ko <- vapply(names(.EVT_PAQUETS), function(p) {
    v <- version(p)
    if (p == "nemetonsar" && identical(v, "2026.12.1") && bascule()) {
      return(FALSE)
    }
    is.na(v) || utils::compareVersion(v, .EVT_PAQUETS[[p]]) < 0L
  }, logical(1))
  if (!any(ko)) return(NULL)
  p <- names(.EVT_PAQUETS)[ko]
  paste(ifelse(.EVT_PAQUETS[p] == "0", p,
               sprintf("%s (>= %s)", p, .EVT_PAQUETS[p])), collapse = ", ")
}

# Appels aux moteurs, isoles pour les simuler dans les tests.
.evt_moteur_modele <- function() alphaearthnemeton::aef_model_download()
.evt_moteur_radar <- function(...) nemetonsar::nemetonsar_run(...)
.evt_moteur_carte <- function(...) alphaearthnemeton::aef_event_map(...)

# Scenes Sentinel-2 du cache (un sous-dossier par scene).
.evt_scenes <- function(s2_dir) {
  if (is.null(s2_dir) || !dir.exists(s2_dir)) return(character(0))
  d <- list.dirs(s2_dir, recursive = FALSE)
  complet <- vapply(d, function(x) {
    all(file.exists(file.path(x, c("B8A.tif", "B12.tif", "SCL.tif"))))
  }, logical(1))
  sort(basename(d[complet]))
}

# Dernier raster ICD annuel (`annuel/<annee>.tif`), NULL sans ICD.
.evt_icd_raster <- function(result_dir) {
  if (is.null(result_dir) || !dir.exists(result_dir)) return(NULL)
  f <- list.files(result_dir, "^[0-9]{4}\\.tif$", recursive = TRUE,
                  full.names = TRUE)
  f <- f[basename(dirname(f)) == "annuel"]
  if (!length(f)) return(NULL)
  f[order(basename(f), file.mtime(f), decreasing = TRUE)][1]
}

# Les coupes de cet ICD viennent-elles de SUFOSAT (interdit ici) ? Le coeur les
# retire avant tout calcul : aucune version d'avant n'est gardee. Sans temoin,
# prudence si le meta du coeur le dit, ou si le cache SUFOSAT est actif.
.evt_icd_sufosat <- function(icd, project_path, metadata) {
  zone <- dirname(dirname(icd))
  lire <- function(f) {
    tryCatch(jsonlite::read_json(file.path(zone, f))$coupes_retirees,
             error = function(e) NULL, warning = function(w) NULL)
  }
  v <- lire("app_icd.json")
  if (!is.null(v)) {
    src <- tryCatch(jsonlite::read_json(file.path(zone, "app_icd.json"))$source_coupes,
                    error = function(e) NULL, warning = function(w) NULL)
    if (isTRUE(src %in% c("nemetonsar", "aucune"))) v <- FALSE
    # Raster refait apres son temoin : on ne sait plus ce qu'il contient.
    return(isTRUE(v) ||
             isTRUE(file.mtime(icd) > file.mtime(file.path(zone, "app_icd.json"))))
  }
  # Temoin sans source (arret, echec) : inconnue, donc ecarte.
  if (file.exists(file.path(zone, "app_icd.json"))) return(TRUE)
  isTRUE(lire("meta.json")) ||
    !is.null(.icd_sufosat_chemins(project_path, metadata))
}

# Aucun poste forestier (TFV FF, FO, FP) dans la BD Foret du projet : inutile de
# telecharger le radar. Sans fichier lisible, on ne conclut pas.
.evt_sans_foret <- function(project_path) {
  f <- file.path(project_path, "cache", "layers", "bdforet.gpkg")
  if (!file.exists(f)) return(FALSE)
  x <- tryCatch(sf::st_read(f, quiet = TRUE), error = function(e) NULL)
  i <- which(tolower(names(x)) == "code_tfv")
  if (is.null(x) || !nrow(x) || !length(i)) return(FALSE)
  !any(grepl("^F[FOP]", x[[i[1]]]))
}

# Recolle les lignes : sans espace si la coupure tombe dans une adresse ou un
# jeton (masquer trop vaut mieux que fuir), avec sinon.
.evt_recoller <- function(x) {
  l <- strsplit(paste(x, collapse = "\n"), "[\r\n]+[ \t]*")[[1]]
  if (!length(l)) return("")
  cle <- "(sig|se|st|sv|token)(=|%3[Dd])"
  out <- l[1]
  for (suite in l[-1]) {
    avant <- sub(".*[ \"']", "", out)
    apres <- sub("[ \"'].*", "", suite)
    coupe <- grepl("\\?|=|%3[FfDd]|://|[/&_-]$", avant) ||
      grepl("bearer +[^ ]*$", out, ignore.case = TRUE) ||
      (grepl(cle, paste0(avant, apres), ignore.case = TRUE) &&
         !grepl(cle, apres, ignore.case = TRUE))
    out <- paste0(out, if (coupe) "" else " ", suite)
  }
  out
}

# Message d'erreur sans jeton (tout ce qui suit un `?`) ni chemin personnel.
.evt_expurger <- function(x) {
  x <- .evt_recoller(x)
  x <- gsub("\\?[^ \"']*", "?...", x)
  x <- gsub("(sig|se|st|sv|token)(=|%3[Dd])[^ &\"']*", "\\1=...", x,
            ignore.case = TRUE)
  # JSON `{"token":"..."}` et identifiants d'URL `https://moi:...@hote`.
  x <- gsub("(\"(sig|token)\"\\s*:\\s*\")[^\"]*", "\\1...", x, ignore.case = TRUE)
  x <- gsub("([A-Za-z][A-Za-z0-9+.-]*://)[^/ \"'@]+@", "\\1...@", x)
  x <- gsub("bearer +[^ \"']+", "Bearer ...", x, ignore.case = TRUE)
  # Chemins, espaces compris : jusqu'au prochain guillemet ou deux-points.
  gsub("(~/|/home/|/media/|/mnt/|/Users/|[A-Za-z]:[\\\\/]Users[\\\\/])[^'\":]*",
       "<chemin>", x)
}

# Reservation du calcul d'un projet, posee avant l'envoi au worker : le marqueur
# de l'enfant n'existe que bien apres le clic. `dir.create()` est atomique.
.evt_verrou <- function(project_path) {
  file.path(events_travail_dir(project_path), "verrou")
}

# Avec `id`, ne libere que SON verrou : la liberation tardive d'un calcul fini
# ne doit pas retirer celui du suivant (mission 388).
.evt_liberer <- function(project_path, id = NULL) {
  v <- .evt_verrou(project_path)
  if (!is.null(id)) {
    tenu <- tryCatch(readLines(file.path(v, "id")), error = function(e) NULL,
                     warning = function(w) NULL)
    if (!identical(tenu, id)) return(invisible(FALSE))
  }
  unlink(v, recursive = TRUE)
}

.evt_reserver <- function(project_path, delai = 24 * 3600, id = NULL) {
  v <- .evt_verrou(project_path)
  dir.create(dirname(v), recursive = TRUE, showWarnings = FALSE)
  prendre <- function() {
    ok <- dir.create(v, showWarnings = FALSE)
    if (ok) writeLines(as.character(Sys.getpid()), file.path(v, "pid"))
    if (ok && !is.null(id)) writeLines(id, file.path(v, "id"))
    ok
  }
  if (prendre()) return(TRUE)
  pid <- tryCatch(as.integer(readLines(file.path(v, "pid"))),
                  error = function(e) NA_integer_, warning = function(w) NA_integer_)
  mort <- dir.exists("/proc") && length(pid) == 1L && !is.na(pid) &&
    !dir.exists(file.path("/proc", pid))
  age <- as.numeric(difftime(Sys.time(), file.mtime(v), units = "secs"))
  if (!mort && !isTRUE(age > delai)) return(FALSE)
  unlink(v, recursive = TRUE)
  prendre()
}

# Textes a reproduire avec la carte (nemetonsar, alphaearthnemeton).
events_attributions <- function(annee = format(Sys.Date(), "%Y")) {
  c(paste0("Contains modified Copernicus Sentinel data 2018-", annee,
           ". Sentinel-1 RTC processed by Catalyst, hosted by Microsoft ",
           "Planetary Computer, CC BY 4.0."),
    paste0("Contains modified Copernicus Sentinel data (Sentinel-2)."),
    paste0("European Forest Fire Information System (EFFIS), European ",
           "Commission Joint Research Centre, CC BY 4.0 (modified data)."),
    paste0("Source : IGN, BD For\u00eat\u00ae version 2.0 (2006-2019), Licence Ouverte 2.0 ",
           "(donn\u00e9es modifi\u00e9es)."),
    paste0("The AlphaEarth Foundations Satellite Embedding dataset is ",
           "produced by Google and Google DeepMind. CC BY 4.0."))
}

# Carte publiee sans ICD : le code 0 du raster ne dit rien du deperissement, son
# libelle non plus. L'etat se lit dans `sources.json` (ecrit avec la carte) ;
# une carte sans cet etat garde ses libelles.
.events_libelles_evt <- function(libelles, project_path, i18n) {
  s <- events_sources(project_path)$sources
  code <- if (is.data.frame(s)) s$code[s$source == "icd"]
  if (!length(code) || identical(as.character(code[1]), "ok")) return(libelles)
  libelles <- c(libelles[names(libelles) != "0"],
                "0" = i18n$t("evt_rien_sans_icd"))
  libelles[order(as.integer(names(libelles)))]
}

# Copies du GeoPackage et du TIF pour l'archive, avec le libelle du code 0
# corrige : les valeurs du raster et la carte du projet ne changent pas.
.events_copies_libelles <- function(f, lib, nouveau, dir) {
  ancien <- unname(lib["0"])
  if (is.na(ancien) || identical(ancien, unname(nouveau["0"]))) return(f)
  for (i in seq_along(f)) {
    out <- file.path(dir, basename(f[i]))
    if (basename(f[i]) == .EVT_FICHIERS[["gpkg"]]) {
      for (couche in sf::st_layers(f[i])$name) {
        x <- sf::st_read(f[i], layer = couche, quiet = TRUE)
        if ("evenement" %in% names(x)) {
          v <- x$evenement
          if (is.factor(v)) v <- as.character(v)
          if (is.character(v)) v[v %in% ancien] <- unname(nouveau["0"])
          x$evenement <- v
        }
        sf::st_write(x, out, layer = couche, quiet = TRUE, append = FALSE)
      }
    } else if (basename(f[i]) == .EVT_FICHIERS[["tif"]]) {
      r <- terra::rast(f[i])
      m <- terra::metags(r)
      if (is.data.frame(m)) m <- stats::setNames(m$value, m$name)
      m[["EVENEMENTS"]] <- as.character(jsonlite::toJSON(as.list(nouveau),
                                                         auto_unbox = TRUE))
      terra::metags(r) <- m
      terra::writeRaster(r, out, datatype = "INT4S")
    } else next
    f[i] <- out
  }
  f
}

# Archive pour QGIS ; une carte calculee y porte ses attributions.
events_zip <- function(file, project_path) {
  f <- events_fichiers(project_path)
  s <- events_sources(project_path)
  if (!is.null(s)) {
    d <- tempfile("attributions_")
    dir.create(d)
    on.exit(unlink(d, recursive = TRUE), add = TRUE)
    a <- file.path(d, "ATTRIBUTIONS.txt")
    writeLines(c(events_attributions(substr(s$date, 1, 4)),
                 .evt_ligne_coupes_icd(s$coupes_icd, s$feux_icd)), a, useBytes = TRUE)
    f <- c(f, a)
    # Les codes du raster ne changent pas : leurs libelles sont ici.
    lib <- tryCatch(events_lire(events_raster_path(project_path))$evenements,
                    error = function(e) NULL)
    if (!is.null(lib)) {
      l <- file.path(d, "LEGENDE.txt")
      writeLines(unlist(lapply(c("fr", "en"), function(lang) {
        x <- .events_libelles_evt(lib, project_path, get_i18n(lang))
        c(paste0("[", lang, "]"), paste(names(x), x, sep = " = "))
      })), l, useBytes = TRUE)
      f <- c(.events_copies_libelles(
        f, lib, .events_libelles_evt(lib, project_path, get_i18n("fr")), d), l)
    }
  }
  utils::zip(zipfile = file, files = f, flags = "-j9Xq")
}

# Entrees du calcul, ou la raison pour laquelle il n'a pas lieu.
events_entrees <- function(project) {
  non <- function(cle, arg = NULL) list(ok = FALSE, cle = cle, arg = arg)
  if (is.null(project) || is.null(project$path)) return(non("evt_sans_projet"))
  ko <- .evt_paquets_manquants()
  if (!is.null(ko)) return(non("evt_paquet_absent", ko))
  aoi <- project$parcels
  if (!inherits(aoi, "sf") || !nrow(aoi)) return(non("evt_sans_emprise"))
  src <- project_source_s2(project$metadata)
  s2 <- .resolve_s2_cache_dir(project, "icd")
  if (!length(.evt_scenes(s2))) return(non("evt_sans_sentinel2"))
  icd <- .evt_icd_raster(.icd_result_dir(
    project$path, .source_s2_declaree("icd", src)))
  ecarte <- !is.null(icd) &&
    .evt_icd_sufosat(icd, project$path, project$metadata)
  if (ecarte) {
    # Seconde version (coupes nemetonsar), si elle suit l'ICD affiche.
    v2 <- .evt_icd_raster(.icd_evenements_dir(project$path))
    if (!is.null(v2) && isTRUE(file.mtime(v2) >= file.mtime(icd))) {
      icd <- v2
      ecarte <- FALSE
    }
  }
  list(ok = TRUE, path = project$path, aoi = aoi, s2_dir = s2,
       icd = if (!ecarte) icd, icd_ecarte = ecarte)
}

events_travail_dir <- function(project_path) {
  file.path(project_path, "cache", "evenements")
}

# Cle de l'etape "a jour".
.cle_etape_sante_evenements <- function(cache_dir, e) {
  .etape_cle(list(
    emprise = .etape_empreinte_emprise(e$aoi),
    scenes = .evt_scenes(e$s2_dir),
    icd = .etape_identite_fichier(e$icd) %||%
      if (isTRUE(e$icd_ecarte)) "sufosat" else "absent",
    versions = vapply(names(.EVT_PAQUETS), .evt_version, character(1)),
    logique = .etape_version_logique("sante_evenements")),
    # ICD facultatif : sa cle absente ne doit pas rendre celle-ci incalculable.
    amont = list(icd = .etape_cle_amont(cache_dir, "sante_icd") %||% "sans"))
}

# Etat d'avancement, ecrit par l'enfant et lu par l'ecran.
.evt_noter_etape <- function(path, etape, i = NA, n = NA) {
  if (is.null(path)) return(invisible(NULL))
  tryCatch(jsonlite::write_json(
    list(etape = etape, i = i, n = n, depuis = as.numeric(Sys.time())),
    path, auto_unbox = TRUE, na = "null"), error = function(e) NULL)
  invisible(NULL)
}

events_lire_etape <- function(path) {
  if (is.null(path) || !file.exists(path)) return(NULL)
  tryCatch(jsonlite::fromJSON(path), error = function(e) NULL,
           warning = function(w) NULL)
}

.evt_stop_demande <- function(cancel_path) {
  if (!is.null(cancel_path) && file.exists(cancel_path)) {
    rlang::abort("Event map cancelled.", class = "evt_annule")
  }
}

# Radar : carte du jour reprise si l'emprise et la version sont les memes ;
# sinon tout est retelecharge (nemetonsar ne garde pas les images).
.evt_radar <- function(aoi, dir, forcer, date_fin = Sys.Date()) {
  cle <- rlang::hash(list(sf::st_as_text(sf::st_geometry(aoi)),
                          as.character(date_fin), .evt_version("nemetonsar")))
  marque <- file.path(dir, "radar.rds")
  vu <- if (!forcer && file.exists(marque)) {
    tryCatch(readRDS(marque), error = function(e) NULL)
  }
  if (identical(vu$cle, cle) && file.exists(file.path(dir, "objets.tif"))) {
    return(c(vu, repris = TRUE))
  }
  unlink(dir, recursive = TRUE)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  contour <- file.path(dir, "emprise.gpkg")
  sf::st_write(sf::st_sf(geometry = sf::st_geometry(aoi)), contour,
               quiet = TRUE)
  t0 <- Sys.time()
  # Jamais `tryCatch(warning = )` : la carte serait perdue.
  res <- withCallingHandlers(
    .evt_moteur_radar(contour, as.Date(.EVT_RADAR_DEBUT), date_fin,
                               dir, bdforet = "wfs"),
    nemetonsar_avertissement_bascule = function(w) {
      invokeRestart("muffleWarning")
    },
    warning = function(w) {
      texte <- .evt_expurger(conditionMessage(w))
      cli::cli_alert_warning("Radar: {texte}")
      invokeRestart("muffleWarning")
    })
  b <- res$bascule_s1
  out <- list(
    cle = cle,
    duree_s = as.numeric(difftime(Sys.time(), t0, units = "secs")),
    bascule = if (!is.null(b) && isTRUE(b$periode_apres)) {
      list(date = format(b$date), nb = b$nb_objets_apres)
    })
  saveRDS(out, marque)
  c(out, repris = FALSE)
}

# Calcul complet, dans l'enfant plafonne. Rend `list(status, cle, arg)`.
.evenements_enfant <- function(path, aoi, s2_dir, icd = NULL, forcer = FALSE,
                               etat_path = NULL, cancel_path = NULL,
                               icd_ecarte = FALSE, verrou_id = NULL) {
  annule <- list(status = "cancelled")
  travail <- events_travail_dir(path)
  dir.create(travail, recursive = TRUE, showWarnings = FALSE)
  on.exit(.evt_liberer(path, verrou_id), add = TRUE)
  tryCatch({
    if (.evt_sans_foret(path)) {
      return(list(status = "skipped", cle = "evt_sans_foret"))
    }
    .evt_noter_etape(etat_path, "modele")
    # Avant le radar : sans modele, inutile de telecharger.
    modele <- tryCatch(.evt_moteur_modele(),
                       error = function(e) NULL)
    if (is.null(modele)) {
      return(list(status = "skipped", cle = "evt_modele_absent"))
    }
    .evt_stop_demande(cancel_path)
    .evt_noter_etape(etat_path, "radar")
    erreur <- NULL
    radar_dir <- file.path(travail, "radar")
    radar <- tryCatch(.evt_radar(aoi, radar_dir, forcer),
                      error = function(e) {
                        erreur <<- .evt_expurger(conditionMessage(e))
                        # Journal de l'enfant.
                        cli::cli_alert_warning("Radar failed: {erreur}")
                        NULL
                      })
    .evt_stop_demande(cancel_path)
    aef_dir <- file.path(travail, "aef")
    if (forcer) unlink(file.path(aef_dir, "etapes"), recursive = TRUE)
    res <- .evt_moteur_carte(
      aoi, s2_dir, aef_dir, icd = icd,
      radar = if (!is.null(radar)) radar_dir, model = modele,
      progress = function(step, i, n, state) {
        .evt_stop_demande(cancel_path)
        if (identical(state, "debut")) .evt_noter_etape(etat_path, step, i, n)
      })
    if (is.null(res$events)) {
      return(list(status = "skipped", cle = "evt_sans_foret"))
    }
    sources <- res$sources
    if (!is.null(erreur)) {
      i <- sources$source == "radar"
      sources$statut[i] <- "en \u00e9chec"
      sources$code[i] <- "panne"
    }
    if (icd_ecarte) {
      i <- sources$source == "icd"
      sources$statut[i] <- "absente"
      sources$code[i] <- "sufosat"
    }
    # "sufosat" est un choix, pas une panne : relancer ne changerait rien.
    degrade <- any(!sources$code %in% c("ok", "sans_objet", "sufosat"))
    ok <- .events_publier(file.path(aef_dir, "evenements"), path, list(
      date = format(Sys.time(), "%Y-%m-%d %H:%M"),
      coupes_icd = .evt_source_coupes_icd(icd, path),
      feux_icd = if (!is.null(icd)) tryCatch(
        jsonlite::read_json(file.path(dirname(dirname(icd)), "app_icd.json"))$feux,
        error = function(e) NULL, warning = function(w) NULL),
      sources = sources[, c("source", "statut", "code")],
      radar = list(repris = isTRUE(radar$repris), duree_s = radar$duree_s,
                   bascule = radar$bascule)))
    if (!ok) return(list(status = "error", cle = "evt_publication"))
    list(status = "ok", degrade = degrade)
  }, evt_annule = function(e) annule)
}

# Copie dans un dossier d'attente puis bascule : l'ancienne carte reste entiere
# tant que la nouvelle n'est pas complete.
.events_publier <- function(source_dir, project_path, sources) {
  f <- file.path(source_dir, unname(.EVT_FICHIERS))
  f <- f[file.exists(f)]
  if (!any(basename(f) == .EVT_FICHIERS[["tif"]])) return(FALSE)
  dest <- events_dir(project_path)
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  attente <- tempfile("evenements_", tmpdir = dirname(dest))
  dir.create(attente)
  on.exit(unlink(attente, recursive = TRUE), add = TRUE)
  if (!all(file.copy(f, attente))) return(FALSE)
  jsonlite::write_json(sources, file.path(attente, "sources.json"),
                       auto_unbox = TRUE, null = "null")
  ancien <- paste0(attente, "_ancien")
  if (dir.exists(dest) && !file.rename(dest, ancien)) return(FALSE)
  if (!file.rename(attente, dest)) {
    if (dir.exists(ancien)) file.rename(ancien, dest)
    return(FALSE)
  }
  unlink(ancien, recursive = TRUE)
  TRUE
}

# Sources du dernier calcul ; NULL pour une carte importee ou absente.
events_sources <- function(project_path) {
  d <- events_dir(project_path)
  if (is.null(d)) return(NULL)
  f <- file.path(d, "sources.json")
  if (!file.exists(f)) return(NULL)
  tryCatch(jsonlite::fromJSON(f), error = function(e) NULL)
}

run_events_async <- function() {
  .dev_pkg_path <- tryCatch(
    if (isTRUE(pkgload::is_dev_package("nemetonshiny")))
      find.package("nemetonshiny")
    else NULL,
    error = function(e) NULL)
  .worker_envvars <- .capture_worker_envvars()
  shiny::ExtendedTask$new(function(args, marker_path = NULL) {
    if (requireNamespace("future", quietly = TRUE)) {
      if (!any(c("multisession", "multicore", "cluster") %in%
               class(future::plan()))) .ensure_async_plan()
    }
    promises::future_promise({
      .apply_worker_envvars(.worker_envvars)
      on.exit(.release_worker_memory(), add = TRUE)
      # Le worker survit a l'enfant tue et a la page fermee : c'est lui qui
      # libere le verrou quand personne d'autre ne le peut.
      on.exit(.evt_liberer(args$path, args$verrou_id), add = TRUE)
      if (!is.null(.dev_pkg_path) && requireNamespace("pkgload", quietly = TRUE)) {
        pkgload::load_all(.dev_pkg_path, quiet = TRUE)
      } else {
        loadNamespace("nemetonshiny")
      }
      # En developpement, l'enfant chargerait le paquet installe : appel direct.
      if (is.null(.dev_pkg_path) && .icd_plafond_possible()) {
        .run_capped(fun = ".evenements_enfant", package = "nemetonshiny",
                    args = args, marker_path = marker_path, quiet = FALSE,
                    log_path = .child_log_path(dirname(args$etat_path),
                                               "evenements"))
      } else {
        do.call(.evenements_enfant, args)
      }
    }, seed = TRUE)
  })
}

# Arret : drapeau lu entre les etapes, et arret dur de l'enfant plafonne.
events_arreter <- function(cancel_path, marker_path) {
  if (!is.null(cancel_path)) file.create(cancel_path)
  if (!is.null(marker_path) && file.exists(marker_path)) {
    .sante_marker_stop(marker_path)
  }
  invisible(TRUE)
}

# Source des coupes retirees de l'ICD lu par la carte ; NULL sans ICD.
.evt_source_coupes_icd <- function(icd, project_path) {
  if (is.null(icd)) return(NULL)
  if (startsWith(icd, .icd_evenements_dir(project_path))) return("nemetonsar")
  tryCatch(jsonlite::read_json(file.path(dirname(dirname(icd)),
                                         "app_icd.json"))$source_coupes,
           error = function(e) NULL, warning = function(w) NULL)
}

.evt_ligne_coupes_icd <- function(source, feux = NULL) {
  nom <- switch(source %||% "", sufosat = "SUFOSAT (CC BY-NC 4.0)",
                nemetonsar = "nemetonsar")
  if (is.null(nom)) return(NULL)
  vapply(c("fr", "en"), function(l) {
    paste(c(sprintf(get_i18n(l)$t("evt_attr_coupes_icd"), nom),
            if (identical(feux, .FEUX_PANNE))
              get_i18n(l)$t("coupes_feux_non_retires")), collapse = " ")
  }, character(1), USE.NAMES = FALSE)
}
