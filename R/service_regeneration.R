# reGeneration - orchestration service (spec 027, L4)
#
# Non-Shiny application layer for the climate-vulnerability read. All business
# logic (microclimate exposure, soil water balance, priority index, and the
# inversion of any indicator) lives in the core `nemeton` package (>= 0.118.0);
# this service only *orchestrates* the exported functions and *forwards* their
# outputs. Every engine has a `precomputed` path, so the app runs today by
# passing pre-computed engine outputs (no microclimf / biljouR / LiDAR run
# needed here). When neither a precomputed input nor the engine is available,
# the core raises a clean, actionable error that we surface as-is.
#
# See CLAUDE.md rule #1/#2: no business logic in the app; modules go through
# services; services call nemeton::*.

#' Column contract of a reGeneration run (spec 027 sect.7)
#'
#' The full set of per-UGF columns produced by a run, persisted (PostGIS) and
#' exported (GeoPackage). A given run may leave some as NA when the
#' corresponding engine/precomputed input is missing.
#' @noRd
REGEN_OUTPUT_COLUMNS <- c(
  # Microclimatic exposure (regen_sensibilite)
  "tmax_moyenne", "tmax_canicule", "vpd_moyenne", "vpd_canicule",
  "d_tmax", "d_vpd", "sensibilite", "rang_sensibilite",
  "robustesse", "signal_robuste", "couverture_pct",
  # Soil water balance (regen_bilan_hydrique)
  "rew_min", "njstress", "istress", "deb_stress",
  # Priority index (indice_priorite_regen)
  "indice_priorite_regen", "regen_exposition", "regen_hydrique",
  "parcelle_sensible", "priorite", "regen_essence",
  # Normalised sub-indicators feeding the A/W/R radar
  "indicateur_a3_microclimat", "indicateur_a4_tamponnement",
  "indicateur_w4_vpd", "indicateur_r6_sensibilite",
  "indicateur_r3_secheresse"
)

#' Run one core step, degrading gracefully on failure
#'
#' Calls `fn()` (a nemeton engine/indicator). On success returns its `units`
#' result; on error, records an actionable message in `env$warnings` and
#' returns `units` unchanged (the missing columns stay absent -> NA downstream,
#' no crash). Engine-missing errors from the core are already actionable.
#' @noRd
# Core engine messages are formatted with cli and carry ANSI colour escapes;
# strip them so they render cleanly in the HTML status panel.
.strip_ansi <- function(x) gsub("\033\\[[0-9;]*m", "", x)

.regen_step <- function(fn, units, env, label) {
  out <- tryCatch(fn(), error = function(e) {
    env$warnings <- c(env$warnings, .strip_ansi(sprintf("%s: %s", label, conditionMessage(e))))
    NULL
  })
  if (is.null(out) || !inherits(out, "sf")) units else out
}

#' Orchestrate a full reGeneration analysis for a set of UGF
#'
#' @description
#' Sequences the core calls (spec 027 sect.1-2): year detection -> microclimatic
#' sensitivity -> soil water balance -> microclimate sub-indicators (A3/A4/W4/R6)
#' -> BILJOU-enriched R3 -> priority index. Each engine step is fed from
#' `precomputed` outputs when provided and degrades gracefully otherwise. No
#' re-inversion is done here (R3/R6 keep their sense; the core owns inversion).
#'
#' @param units An sf of the project UGF (EPSG:2154 expected).
#' @param cfg List of run parameters (year_moyenne, year_canicule, year_window,
#'   forest_type, lai_max, species, hydric_only, ...). All optional.
#' @param precomputed Optional list of engine outputs, any subset of:
#'   `sensibilite`, `biljou`, `micro`, `micro_moyenne`, `micro_canicule`,
#'   `dem`, `eobs`.
#' @param progress Optional callback `function(list(message=, frac=))` for the
#'   background-task progress bar.
#'
#' @return A list with `units` (enriched sf), `years` (detected/overridden
#'   pair), and `warnings` (character vector of actionable engine messages).
#' @noRd
run_regeneration <- function(units, cfg = list(), precomputed = NULL,
                             progress = NULL) {
  if (!inherits(units, "sf")) {
    stop("run_regeneration: `units` must be an sf object", call. = FALSE)
  }
  pc  <- precomputed %||% list()
  env <- new.env(parent = emptyenv())
  env$warnings <- character(0)
  report <- function(message, frac) {
    if (is.function(progress)) progress(list(message = message, frac = frac))
  }
  hydric_only <- isTRUE(cfg$hydric_only)
  i18n <- get_i18n(get_app_options()$language %||% "fr")

  # 1. Reference years (average / heatwave) - user override or E-OBS detection.
  report("regen_detect_years", 0.05)
  years <- if (!is.null(cfg$year_moyenne) && !is.null(cfg$year_canicule)) {
    list(year_moyenne = cfg$year_moyenne, year_canicule = cfg$year_canicule)
  } else {
    # `load_regeneration_precomputed()` expose la serie estivale sous `eobs_tx`
    # (Tmax JJA, une couche par annee) et JAMAIS sous `eobs` - or c'est exactement
    # le contrat attendu par le coeur. Lire `pc$eobs` seul revenait a toujours lui
    # passer NULL, donc a echouer systematiquement des que l'utilisateur n'avait
    # pas fixe les deux annees.
    eobs <- pc$eobs %||% pc$eobs_tx
    if (is.null(eobs)) {
      # Sans serie E-OBS, microclimate_detect_years() abandonne d'emblee. Ne pas
      # l'appeler : l'avertissement " detect_years: ... " ne renseignait sur rien
      # d'autre que l'absence de donnee, deja visible cote UI.
      list(year_moyenne = cfg$year_moyenne, year_canicule = cfg$year_canicule)
    } else {
      tryCatch(
        nemeton::microclimate_detect_years(
          eobs = eobs, aoi = units, year_window = cfg$year_window %||% 10),
        error = function(e) {
          env$warnings <- c(env$warnings, .strip_ansi(sprintf("detect_years: %s", conditionMessage(e))))
          list(year_moyenne = cfg$year_moyenne, year_canicule = cfg$year_canicule)
        }
      )
    }
  }

  # 2. Microclimatic sensitivity (microclimf) - skipped in water-balance-only.
  #    Option A (garde) : n'appeler le moteur que si une sortie microclimf est
  #    fournie via le cache (`precomputed`). Sinon message i18n propre plutot
  #    que l'erreur coeur brute. Le run reel du moteur (LiDAR) = option B opt-in.
  if (!hydric_only) {
    report("regen_sensibilite", 0.20)
    if (!is.null(pc$sensibilite)) {
      units <- .regen_step(function() nemeton::regen_sensibilite(
        units, precomputed = pc$sensibilite,
        annees_moy = years$year_moyenne, annees_canic = years$year_canicule),
        units, env, "regen_sensibilite")
    } else {
      env$warnings <- c(env$warnings, i18n$t("regen_guard_sensibilite"))
    }
  }

  # 3. Soil water balance (biljouR, SAFRAN forcing). Meme garde : sans sortie
  #    BILJOU precalculee, on saute proprement (option B = entrees meteo/sol).
  report("regen_bilan_hydrique", 0.40)
  if (!is.null(pc$biljou)) {
    units <- .regen_step(function() nemeton::regen_bilan_hydrique(
      units, precomputed = pc$biljou, lai_max = cfg$lai_max,
      forest_type = cfg$forest_type %||% "feuillu"),
      units, env, "regen_bilan_hydrique")
  } else {
    env$warnings <- c(env$warnings, i18n$t("regen_guard_hydrique"))
  }

  # 4. Microclimate sub-indicators feeding the A/W/R radar (need micro rasters).
  if (!hydric_only && !is.null(pc$micro)) {
    report("regen_indicateurs_micro", 0.60)
    units <- .regen_step(function() nemeton::indicateur_a3_microclimat(units, micro = pc$micro),
                         units, env, "indicateur_a3_microclimat")
    units <- .regen_step(function() nemeton::indicateur_a4_tamponnement(units, micro = pc$micro),
                         units, env, "indicateur_a4_tamponnement")
    units <- .regen_step(function() nemeton::indicateur_w4_vpd(units, micro = pc$micro),
                         units, env, "indicateur_w4_vpd")
    units <- .regen_step(function() nemeton::indicateur_r6_sensibilite(
      units, micro_moyenne = pc$micro_moyenne, micro_canicule = pc$micro_canicule),
      units, env, "indicateur_r6_sensibilite")
  }

  # 5. Drought R3 enriched by the BILJOU water balance (or njstress on units).
  report("regen_r3_secheresse", 0.75)
  units <- .regen_step(function() nemeton::indicateur_r3_secheresse(
    units, dem = pc$dem, biljou = pc$biljou),
    units, env, "indicateur_r3_secheresse")

  # 6. Priority index (tab head) - generic by default; species = optional.
  report("regen_indice_priorite", 0.90)
  units <- .regen_step(function() nemeton::indice_priorite_regen(
    units, species = cfg$species),
    units, env, "indice_priorite_regen")

  report("regen_done", 1)
  list(units = units, years = years, warnings = env$warnings)
}

#' Re-rank the priority index for a new target species - cheap, live
#'
#' The target species (`Essence cible`) only feeds the LAST step of
#' `run_regeneration()` - `nemeton::indice_priorite_regen()` - which re-derives
#' `indice_priorite_regen` / `rang_sensibilite` from columns already present in an
#' analysed result (`sensibilite`, `regen_hydrique`, ...). Re-running the whole
#' analysis just to change the species would needlessly replay the upstream steps
#' (incl. R3, which re-derives topography from the LiDAR DTM). This wrapper
#' re-prioritises an existing result in place, so the choropleth can update live
#' when the user picks another species - no engine, no heavy recompute.
#'
#' @param units An analysed `sf` (output of `run_regeneration()$units`).
#' @param species Target-species key, or `NULL`/`""` for the generic index.
#' @return `units` with the priority columns recomputed, or the input unchanged
#'   on failure (defensive: a bad species must never blank the map).
#' @noRd
regen_reprioritize <- function(units, species = NULL) {
  if (is.null(units)) return(units)
  sp <- if (is.null(species) || !nzchar(species)) NULL else species
  tryCatch(
    nemeton::indice_priorite_regen(units, species = sp),
    error = function(e) units)
}

#' Locate a cached E-OBS NetCDF, without ever downloading
#'
#' Since nemeton 2026.11.39 the E-OBS archive is cached once, globally (one file
#' per variable x version x resolution, ~4.3 GB), and located through
#' `nemeton::eobs_cached_file()`. Projects downloaded before that keep their
#' own copy under `<project>/cache/regeneration/eobs/`: it is the fallback.
#' Reading the file back through `nc =` bypasses CDS entirely - no network, no
#' key. Returning `NULL` when the file is absent is what keeps a tab render from
#' silently firing a multi-GB download.
#'
#' @param project_path Project root, or `NULL` (then only the global cache is
#'   consulted).
#' @param var `"tx"` (maximum temperature), `"rr"` (precipitation) or `"tg"`
#'   (mean temperature, required by the ombrothermic diagram - spec 036 sect.3).
#' @return An existing `.nc` path, or `NULL`.
#' @noRd
regen_eobs_cached_nc <- function(project_path, var = c("tx", "rr", "tg")) {
  var <- match.arg(var)
  f <- tryCatch(nemeton::eobs_cached_file(var), error = function(e) NULL)
  if (is.character(f) && length(f) == 1L && !is.na(f) && file.exists(f)) return(f)
  if (is.null(project_path)) return(NULL)
  dir <- file.path(project_path, "cache", "regeneration", "eobs")
  if (!dir.exists(dir)) return(NULL)
  # Ancien cache de projet : le nom encode la variable CDS, tirets a la place
  # des soulignes (cf. `.eobs_cache_file()` cote coeur).
  pat <- switch(var,
    tx = "^eobs_maximum-temperature.*\\.nc$",
    rr = "^eobs_precipitation-amount.*\\.nc$",
    tg = "^eobs_mean-temperature.*\\.nc$")
  f <- list.files(dir, pattern = pat, full.names = TRUE)
  if (!length(f)) return(NULL)
  f[[1]]
}

#' Last year of the E-OBS window, bounded by the data
#'
#' `min(current year - 1, nemeton::eobs_last_complete_year(version, months))`:
#' a version that stops mid-year (34.0e ends on 2026-06-30) has no complete
#' summer for the previous calendar year. When the core answers `NA` (unknown
#' version without cache) or fails, falls back on `current year - 1`; the
#' core's warning is caught and never reaches the session.
#' @param annee_courante Integer, current calendar year.
#' @param version,months E-OBS version and summer months; same values as the
#'   summer reduction of `nemeton::load_eobs_source()` (its defaults, which
#'   the app never overrides).
#' @return An integer year.
#' @noRd
.regen_eobs_fin_fenetre <- function(annee_courante, version = "34.0e", months = 6:8) {
  fin <- as.integer(annee_courante) - 1L
  der <- tryCatch(
    suppressWarnings(nemeton::eobs_last_complete_year(version = version, months = months)),
    error = function(e) NA_integer_)
  der <- suppressWarnings(as.integer(der))
  if (length(der) != 1L || is.na(der)) return(fin)
  min(fin, der)
}

#' E-OBS year window shared by detection and downloads
#'
#' The CDS now delivers the whole series since 1950 in one file, so the window
#' only bounds the years read back. It ends at `.regen_eobs_fin_fenetre()`
#' (the last complete summer present in the data, at most `current year - 1`).
#' @noRd
.regen_eobs_years <- function(year_window = 10L, today = Sys.Date()) {
  end_year <- .regen_eobs_fin_fenetre(as.integer(format(today, "%Y")))
  win      <- max(as.integer(year_window %||% 10L) + 2L, 7L)
  seq.int(end_year - win + 1L, end_year)
}

#' Fetch one E-OBS variable into the shared core cache (shared by rr / tg)
#'
#' @return `TRUE` when the `.nc` is present afterwards; otherwise `FALSE` with a
#'   `reason` attribute (the core's error message when there is one).
#' @noRd
.regen_fetch_eobs_var <- function(ugf, project_path, var, year_window = 10L) {
  if (!inherits(ugf, "sf") || is.null(project_path)) return(FALSE)
  err <- NULL
  # Pas de `cache_dir` : le coeur utilise son cache GLOBAL (un seul jeu de
  # fichiers pour tous les projets, ~4,3 Go par variable).
  tryCatch(
    nemeton::load_eobs_source(aoi = ugf, var = var,
                              years = .regen_eobs_years(year_window)),
    error = function(e) { err <<- conditionMessage(e); NULL })
  if (!is.null(regen_eobs_cached_nc(project_path, var))) return(TRUE)
  structure(FALSE, reason = if (!is.null(err)) .strip_ansi(err) else NULL)
}

#' Pipeline status of an E-OBS download step, from the task's returned value
#'
#' `ExtendedTask` "success" only means the worker did not crash: the value it
#' returns (`TRUE`/`FALSE`) says whether the `.nc` is there.
#'
#' @param task_status `"success"` or `"error"`.
#' @param value The task's returned value (may be `NULL`).
#' @return `list(status = "ok"|"error", detail = chr|NULL)`; `detail` is the
#'   core's reason (`reason` attribute) when there is one.
#' @noRd
.regen_eobs_step_status <- function(task_status, value) {
  if (identical(task_status, "success") && isTRUE(value)) {
    return(list(status = "ok", detail = NULL))
  }
  reason <- attr(value, "reason", exact = TRUE)
  list(status = "error",
       detail = if (is.null(reason) || !nzchar(reason[[1]])) NULL else as.character(reason)[[1]])
}

#' Answer of a pipeline E-OBS step (status + detail), decision of the observer
#'
#' @param task_status `"success"` / `"error"`.
#' @param value Value returned by the task (`NULL` when the task errored).
#' @param failed_label Message when the failure carries no reason of its own
#'   (already translated; differs for `rr` and `tg`).
#' @param task_error `function(default)` giving the task's own error message,
#'   or `default` (wraps `pipeline_task_error()`).
#' @return `list(status, detail)` for `pipeline_answer()`.
#' @noRd
.regen_eobs_step_answer <- function(task_status, value, failed_label,
                                    task_error = function(default) default) {
  res <- .regen_eobs_step_status(task_status, value)
  if (!identical(res$status, "ok") && is.null(res$detail)) {
    res$detail <- task_error(failed_label)
  }
  res
}

#' Monthly climatology of one E-OBS variable over the recent window
#'
#' The cached `.nc` now holds the whole series since 1950: without `years` the
#' ombrothermic diagram would average 1950-last year. Same ten-year window as
#' the pipeline (`.regen_eobs_years()`).
#' @return The climatology, or `NULL` on failure.
#' @noRd
.regen_eobs_monthly_clim <- function(nc, pt, var, year_window = 10L) {
  tryCatch(
    nemeton::eobs_monthly_climatology(nc, pt, var = var,
                                      years = .regen_eobs_years(year_window)),
    error = function(e) NULL)
}

#' Download the E-OBS precipitation series into the shared cache (opt-in)
#'
#' Heavy (~4.3 GB at the first download, then shared between projects) and
#' network-bound: never called from a render, only from an explicit user action,
#' inside a `future` worker. Idempotent - `load_eobs_source()` returns the cached
#' file on a second call.
#'
#' @return `TRUE` when the `.nc` is present afterwards.
#' @noRd
regen_fetch_eobs_rr <- function(ugf, project_path, year_window = 10L) {
  .regen_fetch_eobs_var(ugf, project_path, "rr", year_window)
}

#' Download the E-OBS mean-temperature (`tg`) series into the shared cache (opt-in)
#'
#' Required by the ombrothermic (Gaussen-Bagnouls) diagram - spec 036 sect.3 - which
#' needs the *mean* temperature. Modelled on [regen_fetch_eobs_rr()] : heavy
#' (~4.3 GB at the first download, then shared between projects), network-bound,
#' so never called from a render - only from an explicit user action inside a
#' `future` worker. Idempotent.
#'
#' @return `TRUE` when the `tg` `.nc` is present afterwards.
#' @noRd
regen_fetch_eobs_tg <- function(ugf, project_path, year_window = 10L) {
  .regen_fetch_eobs_var(ugf, project_path, "tg", year_window)
}

#' Attach the dominant BD Foret v2 TFV code to each management unit
#'
#' Reads `<project>/cache/layers/bdforet.gpkg` (written by the project compute)
#' and adds `code_tfv`: the code covering the largest area of each unit. Units
#' are returned unchanged when the layer is missing or unreadable.
#'
#' @noRd
regen_units_bdforet <- function(units, project_path) {
  if (!inherits(units, "sf") || is.null(project_path) ||
      "code_tfv" %in% names(units)) return(units)
  gpkg <- file.path(project_path, "cache", "layers", "bdforet.gpkg")
  if (!file.exists(gpkg)) return(units)
  tryCatch({
    bd <- sf::st_read(gpkg, quiet = TRUE)
    col <- intersect(c("code_tfv", "CODE_TFV", "tfv_code", "codetfv"), names(bd))
    if (!length(col)) return(units)
    u <- sf::st_sf(i = seq_len(nrow(units)),
      geometry = sf::st_make_valid(sf::st_geometry(sf::st_transform(units, 2154))))
    bd <- sf::st_sf(code = as.character(bd[[col[[1]]]]),
      geometry = sf::st_make_valid(sf::st_geometry(sf::st_transform(bd, 2154))))
    x <- suppressWarnings(sf::st_intersection(u, bd))
    x$area <- as.numeric(sf::st_area(x))
    x <- sf::st_drop_geometry(x)[x$area > 0, , drop = FALSE]
    if (!nrow(x)) return(units)
    x <- stats::aggregate(area ~ i + code, data = x, FUN = sum)
    x <- x[order(x$i, -x$area), ]
    units$code_tfv <- x$code[match(seq_len(nrow(units)), x$i)]
    units
  }, error = function(e) {
    cli::cli_warn("BD For\u00eat codes not attached to the units: {conditionMessage(e)}")
    units
  })
}

#' Target-species option list for the reGeneration selector
#'
#' @description
#' Delegates to `nemeton::regen_species_choices()` (the core owns the TFV ->
#' species-class mapping and the FRM/atlas tables). When `units` carry a BD Foret
#' v2 TFV column (auto-detected among common names) the species actually present
#' on the parcels are flagged (`present = TRUE`, `groupe = "present"`) and listed
#' first. Falls back to the raw tolerance table if the core function is
#' unavailable, and to `NULL` on total failure.
#'
#' @param units Optional `sf`/data.frame of UGF for presence flagging.
#' @param lang UI language ("fr"/"en").
#' @return A data.frame with at least `code`, `label`, `present`, `groupe`, or
#'   `NULL`.
#' @noRd
regeneration_species_choices <- function(units = NULL, lang = "fr") {
  # Auto-detection d'une colonne TFV BD Foret v2 (presence), sinon NULL.
  tfv_col <- NULL
  if (inherits(units, c("sf", "data.frame"))) {
    cand <- c("tfv_code", "code_tfv", "CODE_TFV", "tfv", "TFV", "CODE_TFV11", "codetfv")
    hit <- intersect(cand, names(units))
    if (length(hit)) tfv_col <- hit[[1]]
  }
  out <- tryCatch(
    nemeton::regen_species_choices(units = units, tfv_col = tfv_col,
                                   level = "species", lang = lang),
    error = function(e) NULL)
  if (is.data.frame(out) && nrow(out) > 0L) return(out)
  # Repli : table de tolerances brute (comportement historique).
  tryCatch(nemeton::regeneration_tolerances(), error = function(e) NULL)
}

#' Load precomputed engine outputs from a project cache
#'
#' @description
#' Looks under \code{<project>/cache/regeneration/} for engine outputs produced
#' offline (microclimf sensitivity, biljou water balance, PAI raster, summer
#' micro rasters, E-OBS). Returns a named list with whatever is present - an
#' empty list when nothing is cached, in which case \code{run_regeneration()}
#' degrades gracefully (engine errors surfaced as actionable warnings). This is
#' the app's forward hook: drop real engine outputs here and the run picks them
#' up without code change.
#'
#' The R3 terrain \code{dem} slot is resolved separately via
#' \code{.resolve_regen_dem()} - it reuses the LiDAR MNT / BD ALTI terrain model
#' already fetched by the main compute pipeline (project root or
#' \code{cache/layers/}), so R3 gets topographic drought modulation without a
#' dedicated \code{cache/regeneration/dem.tif}.
#'
#' @param project_path Character. Project root, or NULL.
#' @return A named list (possibly empty) of precomputed inputs.
#' @noRd
# Resolve the terrain DEM (MNT - elevation in meters) feeding R3's topographic
# drought modulation (slope / aspect / TWI). NOT the canopy height model
# (`lidar_mnh_mosaic.tif` = MNH), which is a different layer. Mirrors the main
# compute pipeline (service_compute.R): LiDAR HD MNT (1 m, NDP-1) is preferred,
# BD ALTI (25 m) is the fallback. Both the project root (where the LiDAR mosaics
# are surfaced) and the canonical `cache/layers/` dir are searched so the DEM is
# found regardless of layout. Returns a SpatRaster or NULL.
.resolve_regen_dem <- function(project_path) {
  if (is.null(project_path) || !nzchar(project_path)) return(NULL)
  layers <- file.path(project_path, "cache", "layers")
  candidates <- c(
    # explicit reGeneration override (highest priority, back-compat)
    file.path(project_path, "cache", "regeneration", "dem.tif"),
    # LiDAR HD MNT 1 m mosaic (NDP-1) - root then canonical cache
    file.path(project_path, "lidar_mnt_mosaic.tif"),
    file.path(layers, "lidar_mnt_mosaic.tif"),
    file.path(layers, "lidar_mnt.tif"),
    # BD ALTI 25 m fallback
    file.path(layers, "dem.tif")
  )
  for (path in candidates) {
    if (file.exists(path)) {
      r <- tryCatch(terra::rast(path), error = function(e) NULL)
      # Un MNT LiDAR sans pixel valide (dalles IGN non publiees) cede la place
      # au candidat suivant (brief 2026-10-09).
      if (!is.null(r) && .raster_part_valide(r) >= .RASTER_PART_MIN) {
        cli::cli_alert_info("regen R3: using terrain DEM {.path {basename(path)}}")
        return(r)
      }
    }
  }
  NULL
}

load_regeneration_precomputed <- function(project_path) {
  if (is.null(project_path)) return(list())
  dir <- file.path(project_path, "cache", "regeneration")
  # Le DEM terrain (R3) est resolu hors de `cache/regeneration` (LiDAR MNT /
  # BD ALTI du pipeline principal) : il doit etre disponible meme sans dossier
  # de precalcul reGeneration dedie.
  dem <- .resolve_regen_dem(project_path)
  if (!dir.exists(dir)) {
    return(if (is.null(dem)) list() else list(dem = dem))
  }

  read_vec <- function(name) {
    gpkg <- file.path(dir, paste0(name, ".gpkg"))
    if (file.exists(gpkg)) {
      return(tryCatch(sf::st_read(gpkg, quiet = TRUE), error = function(e) NULL))
    }
    NULL
  }
  read_ras <- function(name) {
    tif <- file.path(dir, paste0(name, ".tif"))
    if (file.exists(tif)) {
      return(tryCatch(terra::rast(tif), error = function(e) NULL))
    }
    NULL
  }

  pc <- list(
    sensibilite    = read_vec("sensibilite"),
    biljou         = read_vec("biljou"),
    micro          = read_ras("micro"),
    micro_moyenne  = read_ras("micro_moyenne"),
    micro_canicule = read_ras("micro_canicule"),
    dem            = dem,
    eobs_tx        = read_ras("eobs_tx"),
    eobs_rr        = read_ras("eobs_rr"),
    # Resultat R7 (gelees tardives) par UGF, ecrit par run_regeneration_frost.
    r7             = read_vec("r7")
  )
  # Drop absent entries so the run's `%||% list()` / is.null checks are clean.
  pc[!vapply(pc, is.null, logical(1))]
}

#' Inject the reGeneration R6/R7 indicators into a family sf, when available
#'
#' R6 (microclimatic sensitivity) and R7 (late frost) are produced by the
#' reGeneration engine and persisted per UGF under `cache/regeneration/` as the
#' raw columns `sensibilite` (R6) and `R7` (R7) - NOT under the canonical
#' `INDICATOR_FAMILIES$R` column names, and without a normalised variant. This
#' reads them back and joins them by `ug_id` into `base_sf` under the canonical
#' names `indicateur_r6_sensibilite` / `indicateur_r7_gel`, so the Familles tab
#' *displays and counts* them next to R1-R5 as soon as a reGeneration result
#' exists. Best-effort: returns `base_sf` unchanged when there is no persisted
#' reGeneration result or no `ug_id`. Display/count only - the values are raw
#' (z-score / score), so they are NOT fed to `create_family_index` (which would
#' need core-side normalisation to keep the R family score meaningful).
#'
#' @param base_sf An `sf` keyed by `ug_id`.
#' @param project The current project (reads `project$path`).
#' @return `base_sf`, possibly with `indicateur_r6_sensibilite` /
#'   `indicateur_r7_gel` columns added.
#' @noRd
add_regen_r_indicators <- function(base_sf, project) {
  if (!inherits(base_sf, "sf") || is.null(project) ||
      !"ug_id" %in% names(base_sf)) {
    return(base_sf)
  }
  pp <- tryCatch(project$path, error = function(e) NULL)
  if (is.null(pp)) return(base_sf)
  pc <- tryCatch(load_regeneration_precomputed(pp), error = function(e) list())
  ids <- as.character(base_sf$ug_id)
  joined <- function(src, src_col) {
    if (is.null(src)) return(NULL)
    df <- if (inherits(src, "sf")) sf::st_drop_geometry(src) else src
    if (!is.data.frame(df) || !all(c("ug_id", src_col) %in% names(df))) return(NULL)
    v <- df[[src_col]][match(ids, as.character(df$ug_id))]
    if (any(is.finite(suppressWarnings(as.numeric(v))))) v else NULL
  }
  # R6 : injecter la sensibilite NORMALISEE 0-100 (`sensibilite_score`, produite a
  # la source par nemeton::regen_sensibilite >= 0.161.0) et non le z-score brut, afin
  # qu'elle entre correctement dans le score de famille - `normalize_indicator` la
  # traite en passthrough 0-100. Repli sur le z-score `sensibilite` pour les caches
  # reGeneration anterieurs (affichage ; relancer l'analyse pour un score R6 exact).
  r6 <- joined(pc$sensibilite, "sensibilite_score")
  if (is.null(r6)) r6 <- joined(pc$sensibilite, "sensibilite")
  if (!is.null(r6)) base_sf[["indicateur_r6_sensibilite"]] <- r6
  r7 <- joined(pc$r7, "R7")
  if (!is.null(r7)) base_sf[["indicateur_r7_gel"]] <- r7
  base_sf
}

#' Rank the top-N regeneration species per UGF (spec 039)
#'
#' Thin app-service wrapper around `nemeton::regen_rank_species()` (>= 0.162.0).
#' Given the reGeneration result units - which carry the station columns the core
#' scorer needs (`tmax_moyenne`/`d_tmax`, `vpd_canicule`, `rew_min`, `r7_gel_days`,
#' `couverture_pct`) - it returns the long ranking data.frame with one row per
#' (UGF x rank): `ug_id`, `rank`, `species_code`, `label`, `type`, `suitability`
#' (0-100), `limiting_factor`, `confidence`, `invasif`. Error/empty-safe: returns
#' `NULL` when the core cannot rank (missing geometry, empty species pool, ...).
#'
#' @param units The reGeneration result sf (one row per UGF).
#' @param top_n Number of species to keep per UGF.
#' @param region Species-pool region passed to the core (default "BFC").
#' @param lai_max Optional per-unit LAI (one value per row of `units`), the
#'   `lai_max` the engine actually used. When given, it activates the core's
#'   shade axis (`lai_col`, spec 039 sect.7); otherwise the axis is omitted.
#' @return The long ranking data.frame, or `NULL`.
#' @noRd
regeneration_species_ranking <- function(units, top_n = 3L, region = "BFC",
                                         lai_max = NULL) {
  if (!inherits(units, "sf") || nrow(units) == 0L) return(NULL)
  lai <- suppressWarnings(as.numeric(unlist(lai_max)))
  lai_col <- NULL
  if (length(lai) == nrow(units) && any(is.finite(lai))) {
    units$lai_ugf <- lai
    lai_col <- "lai_ugf"
  }
  out <- tryCatch(
    nemeton::regen_rank_species(units, top_n = top_n, region = region,
                                lai_col = lai_col),
    error = function(e) {
      cli::cli_warn("Species ranking skipped: {conditionMessage(e)}")
      NULL
    })
  if (!is.data.frame(out) || nrow(out) == 0L) return(NULL)
  out
}

# ============================================================================
# Moteur microclimf reel (option B, spec 027 L1) - opt-in, couteux, async.
#
# Le chemin *moteur* de `nemeton::regen_sensibilite` (portage du prototype
# valide sur donnees reelles) construit la grille LiDAR-HD, telecharge
# ERA5 (mcera5/ecmwfr -> identifiants CDS) et lance microclimf par annee.
# On le cable en reutilisant la grille LiDAR HD deja produite par le pipeline
# d'indices (`<project>/cache/layers/lidar_mnt` + `lidar_mnh`), en passant des
# REPERTOIRES de tuiles (chemins serialisables pour un worker `future`) et en
# ne renvoyant qu'un `sf`. La sortie est ecrite comme entree `precomputed`
# (`sensibilite.gpkg`) pour que le run normal la consomme en fast-path.
#
# BILJOU reste sur la garde option A tant que l'acquisition meteo/sol n'est pas
# exposee par le coeur (brief coeur dedie).
# ============================================================================

#' Canopy-data provenance of a reGeneration result (spec 033 D5)
#'
#' @description
#' Reads (never recomputes - rule #1) the canopy structure source from the core
#' \code{nemeton::detect_ndp()} augmentation flags, mapped to a canonical key by
#' \code{nemeton::canopy_provenance()}: \code{"lidar_hd"}, \code{"prosail_s2"}
#' (Sentinel-2 fallback) or \code{"opencanopy"} (ML CHM).
#'
#' \code{canopy_provenance()} always answers (default \code{"lidar_hd"}) : the
#' badge must only show once a canopy analysis has actually run, hence the
#' \code{NA} when no canopy flag is present.
#'
#' @param units A reGeneration result \code{sf} (carries the NDP flags/attrs).
#' @return \code{"lidar_hd"}, \code{"prosail_s2"}, \code{"opencanopy"}, or
#'   \code{NA_character_}.
#' @noRd
regen_canopy_provenance <- function(units) {
  if (!inherits(units, "sf") || nrow(units) == 0L) return(NA_character_)
  aug <- tryCatch(nemeton::detect_ndp(units)$augmented, error = function(e) NULL)
  aug <- as.character(aug)
  if (!any(aug %in% REGEN_CANOPY_FLAGS)) return(NA_character_)
  nemeton::canopy_provenance(aug)
}

#' Label and tooltip of the predicted-height canopy badge
#'
#' \code{canopy_provenance()} answers \code{"opencanopy"} for every ML height:
#' the actual source is the project's \code{chm_source}.
#'
#' @param chm_source Project metadata \code{chm_source}, or \code{NULL}.
#' @return list(label, tooltip).
#' @noRd
regen_canopee_chm_badge <- function(chm_source, i18n) {
  keys <- switch(chm_source %||% "none",
    spot = c("regen_canopee_chm_spot", "chm_spot_aide"),
    theia_formspot = c("regen_canopee_chm_formspot", "chm_formspot_aide"),
    c("regen_canopee_chm", "regen_canopee_chm_info"))
  list(label = i18n$t(keys[1]), tooltip = i18n$t(keys[2]))
}

#' Augmentation flags that mean a canopy analysis ran
#'
#' Gate only (whether to show the badge) : the flag -> provenance mapping is
#' the core's, \code{nemeton::canopy_provenance()}.
#' @noRd
REGEN_CANOPY_FLAGS <- c("lai_ml", "height_ml", "height_lidar", "microclimate_model")

#' Locate the project's LiDAR-HD DTM/CHM tile grid (spec 027 L1)
#'
#' The index-computation pipeline caches per-tile DTM (`lidar_mnt`) and canopy
#' height (`lidar_mnh`) GeoTIFFs under `<project>/cache/layers/` whenever a run
#' resolves the CHM from LiDAR HD (source `lidar_hd`/`lasr`). The microclimf
#' engine consumes those two directories directly (VRT-mosaicked by the core),
#' plus the LiDAR HD point cloud (`lidar_nuage`, `.las/.laz/.copc.laz`) from
#' which the core derives the PAI (vegetation structure) via `pai_depuis_nuage()`.
#'
#' @return `list(mnt_dir=, mnh_dir=, las_dir=)` when both DTM/CHM directories
#'   hold at least one `.tif` (`las_dir` is `NULL` when no point-cloud tile is
#'   present), otherwise `NULL`.
#' @noRd
resolve_regen_lidar_grid <- function(project_path) {
  if (is.null(project_path)) return(NULL)
  base <- file.path(project_path, "cache", "layers")
  mnt_dir <- file.path(base, "lidar_mnt")
  mnh_dir <- file.path(base, "lidar_mnh")
  las_dir <- file.path(base, "lidar_nuage")
  has_tif <- function(d) dir.exists(d) &&
    length(list.files(d, pattern = "\\.tif$", ignore.case = TRUE)) > 0L
  # `.copc.laz` se termine par `.laz` -> capture par le motif ci-dessous.
  has_las <- function(d) dir.exists(d) &&
    length(list.files(d, pattern = "\\.(las|laz)$", ignore.case = TRUE)) > 0L
  if (has_tif(mnt_dir) && has_tif(mnh_dir)) {
    return(list(mnt_dir = mnt_dir, mnh_dir = mnh_dir,
                las_dir = if (has_las(las_dir)) las_dir else NULL))
  }
  NULL
}

#' Normalised spelling of a CRS (PROJ string without an all-zero `+towgs84`)
#'
#' Internal copy of the core's helper (not exported there).
#' @noRd
.srs_normalise <- function(crs_wkt) {
  if (is.na(crs_wkt) || !nzchar(crs_wkt)) return(NA_character_)
  p <- terra::crs(crs_wkt, proj = TRUE)
  if (!nzchar(p)) return(NA_character_)
  p <- gsub("\\+towgs84=0(,0){6}\\s*", "", p)
  trimws(gsub("\\s+", " ", p))
}

#' Do two CRS (WKT) have the same meaning, whatever their spelling?
#' @noRd
.srs_deux_equivalents <- function(a, b) {
  a_vide <- is.na(a) || !nzchar(a)
  b_vide <- is.na(b) || !nzchar(b)
  if (a_vide || b_vide) return(a_vide && b_vide)
  if (isTRUE(terra::same.crs(a, b))) return(TRUE)
  na <- .srs_normalise(a)
  nb <- .srs_normalise(b)
  !is.na(na) && !is.na(nb) && identical(na, nb)
}

#' Number of distinct source files kept by a VRT
#' @noRd
.vrt_sources_utilisees <- function(vrt_path) {
  x <- readLines(vrt_path, warn = FALSE)
  m <- regmatches(x, regexpr("(?<=<SourceFilename)[^>]*>[^<]+", x, perl = TRUE))
  length(unique(sub("^[^>]*>", "", m)))
}

#' Mosaic of DTM tiles that keeps every tile of one coordinate system
#'
#' `terra::vrt()` silently drops the tiles whose CRS spelling differs from the
#' first one (e.g. Lambert-93 as a PROJ string with a null `+towgs84`), and
#' terra 1.7.x does not pass `-allow_projection_difference`. The VRT is built
#' with `sf::gdal_utils("buildvrt")`. A tile in a really different CRS is an
#' error naming it (class `nemetonshiny_mosaique_srs`); a mosaic that does not
#' use every file is an error (class `nemetonshiny_mosaique_sources`).
#'
#' @param fich Character vector of raster file paths.
#' @return A `SpatRaster` (VRT).
#' @noRd
.regen_vrt_dalles <- function(fich) {
  fich <- as.character(fich)
  if (!length(fich)) {
    cli::cli_abort("No DTM tile to mosaic.")
  }
  if (length(fich) == 1L) return(terra::rast(fich))
  srs <- vapply(fich, function(f) terra::crs(terra::rast(f)), character(1))
  ok <- vapply(srs, .srs_deux_equivalents, logical(1), b = srs[[1L]])
  if (!all(ok)) {
    autres <- fich[!ok]
    cli::cli_abort(c(
      "DTM tiles do not share one coordinate system: {length(autres)} of {length(fich)} differ from {.file {basename(fich[[1L]])}}.",
      x = "Different CRS: {.file {basename(autres)}}."),
      class = "nemetonshiny_mosaique_srs")
  }
  sortie <- tempfile("mosaique_mnt_", fileext = ".vrt")
  sf::gdal_utils("buildvrt", source = normalizePath(fich, winslash = "/"),
                 destination = sortie,
                 options = c("-allow_projection_difference"), quiet = TRUE)
  n <- .vrt_sources_utilisees(sortie)
  if (n != length(unique(fich))) {
    cli::cli_abort("The DTM mosaic uses {n} of {length(unique(fich))} tiles.",
                   class = "nemetonshiny_mosaique_sources")
  }
  terra::rast(sortie)
}

#' Target grid of the PAI when microclimf does not run (brief lai-lidar)
#'
#' `nemeton::pai_depuis_nuage()` needs a target grid. It is built here exactly as
#' `regen_sensibilite()` builds its DTM grid (DTM tiles cropped to the units
#' buffered by 150 m, aggregated to 2 m): the cached `pai.tif` then has the
#' geometry microclimf expects, and a later run WITH a CDS key re-reads it
#' instead of paying the point-cloud pass again.
#'
#' @param grid Result of [resolve_regen_lidar_grid()].
#' @param units `sf` of the units.
#' @param res Working resolution in metres (core default 2).
#' @param tampon Buffer in metres (core default 150).
#' @return A `SpatRaster`.
#' @noRd
.regen_grille_pai <- function(grid, units, res = 2, tampon = 150) {
  parc <- terra::vect(sf::st_transform(units, 2154))
  emprise <- terra::ext(terra::buffer(parc, tampon))
  fich <- list.files(grid$mnt_dir, pattern = "\\.tif$", full.names = TRUE,
                     ignore.case = TRUE)
  dtm <- terra::crop(.regen_vrt_dalles(fich), emprise)
  f <- max(1, round(res / terra::res(dtm)[1]))
  if (f > 1) dtm <- terra::aggregate(dtm, f, fun = "mean", na.rm = TRUE)
  names(dtm) <- "dtm"
  dtm
}

#' Whether CDS/ERA5 credentials are configured for the microclimf engine
#'
#' The engine path downloads ERA5 through `mcera5`/`ecmwfr`, which needs a
#' Copernicus CDS key. Credentials are considered ready when `ecmwfr` is
#' installed and a key is resolvable - from the environment (`CDSAPI_KEY` /
#' `ECMWFR_CDS_KEY`) or from the user's `ecmwfr` keyring. No secret is stored in
#' the repo (rule #8): the deployment injects the key and calls
#' `ecmwfr::wf_set_key()` at startup.
#' @noRd
regen_cds_credentials_ready <- function() {
  if (!requireNamespace("ecmwfr", quietly = TRUE)) return(FALSE)
  env_key <- Sys.getenv("CDSAPI_KEY", unset = Sys.getenv("ECMWFR_CDS_KEY", unset = ""))
  if (nzchar(env_key)) return(TRUE)
  # ecmwfr stocke la cle en variable d'environnement `ecmwfr_<user>` (ex.
  # `ecmwfr_ecmwfr` pose dans ~/.Renviron) : detecter ce motif directement,
  # `wf_get_key()` ne le remontant pas toujours sans argument `user`.
  env_all <- Sys.getenv()
  if (any(grepl("^ecmwfr_", names(env_all)) & nzchar(env_all))) return(TRUE)
  key <- tryCatch(ecmwfr::wf_get_key(), error = function(e) "")
  isTRUE(nzchar(key %||% ""))
}

#' Prerequisites for the real microclimf engine run (spec 027 L1)
#'
#' @param project_path Project directory (holds the LiDAR HD tile cache).
#' @return `list(ok=logical, reason=<i18n key or NULL>, grid=<list or NULL>)`.
#'   The first failing check sets `reason`; UI surfaces it as a clean message.
#' @noRd
regen_engine_prereqs <- function(project_path, forcing = "safran") {
  exports <- tryCatch(getNamespaceExports("nemeton"), error = function(e) character(0))
  needed <- c("regen_sensibilite", "regen_bilan_hydrique",
              "load_biljou_forcing", "build_biljou_soil")
  if (!all(needed %in% exports)) {
    return(list(ok = FALSE, reason = "regen_engine_prereq_core",
                grid = NULL, microclimf = FALSE, biljou = FALSE))
  }
  grid <- resolve_regen_lidar_grid(project_path)
  cds  <- regen_cds_credentials_ready()
  # microclimf : toujours LiDAR HD + ERA5 (cle CDS). BILJOU : SAFRAN sans cle,
  # ERA5 avec cle (meme que microclimf). Le moteur est lancable des qu'AU MOINS
  # un des deux est pret (SAFRAN debloque le bilan hydrique sans Copernicus).
  micro_ok  <- !is.null(grid) && cds
  biljou_ok <- !identical(forcing, "era5") || cds
  ok <- micro_ok || biljou_ok
  reason <- if (ok) NULL
            else if (identical(forcing, "era5")) "regen_engine_prereq_cds"
            else "regen_engine_prereq_lidar"
  list(ok = ok, reason = reason, grid = grid,
       microclimf = micro_ok, biljou = biljou_ok)
}

# Atomically write the current engine phase to `engine_status.json` in the
# regeneration cache (worker-side channel polled by the module, spec 027 /
# brief engine-phase-status). tmp+rename so the poll never reads a truncated
# JSON. Never fatal: a failed status write must not abort the engine.
.regen_write_phase <- function(out_dir, phase, extra = list()) {
  tryCatch({
    payload <- c(list(phase = phase, ts = as.integer(Sys.time())), extra)
    tmp <- file.path(out_dir, ".engine_status.json.tmp")
    fin <- file.path(out_dir, "engine_status.json")
    writeLines(jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null"), tmp)
    file.rename(tmp, fin)   # rename atomique -> pas de lecture partielle cote poll
  }, error = function(e) invisible(NULL))
}

# Journal d'execution du moteur, en AJOUT (une ligne JSON par entree) dans
# `engine.log` (spec 035 B3.a). Le moteur tourne dans un processus `future`
# distinct : ses cli_warn/message partent sur le stdout du worker, que
# `multisession` ne relaie pas. Seul le POST ntfy en sortait - d'ou des erreurs
# invisibles dans l'app et dans la console. Le disque, lui, traverse la frontiere
# de processus ET survit a la mort du worker (OOM) : c'est le seul post-mortem.
#
# Fichier distinct de `engine_status.json`, que `.regen_write_phase()` ECRASE a
# chaque phase et qui ne peut donc pas accumuler.
#
# `cat(file=)` ecrit dans un fichier, pas sur la console : la regle #9
# (pas de print/cat de prod) vise la sortie console. Jamais fatal.
.regen_log <- function(out_dir, level, source, message) {
  # `cat(file=)` sur un repertoire absent emet un WARNING avant de lever : sans
  # le handler `warning`, un journal " jamais fatal " polluait quand meme la sortie.
  tryCatch({
    line <- jsonlite::toJSON(
      list(ts = as.integer(Sys.time()), level = level,
           source = source, message = .strip_ansi(as.character(message))),
      auto_unbox = TRUE)
    cat(line, "\n", sep = "", file = file.path(out_dir, "engine.log"), append = TRUE)
  }, error = function(e) invisible(NULL), warning = function(w) invisible(NULL))
}

# Reserve utile effective et provenance du sol rendu par `build_biljou_soil()`
# (spec 035 B4.a). Une LISTE de `biljou_soil` de longueur `n` = une reserve utile
# par UGF (SoilGrids). Un objet `biljou_soil` unique = sol uniforme : voulu si
# l'utilisateur a saisi `ewm`, sinon repli SILENCIEUX de SoilGrids (files.isric.org
# injoignable ; le `cli_warn` du coeur meurt sur le stderr du worker).
#
# Purement informatif : toute forme inattendue rend `source = NA` plutot que de
# lever - cette lecture ne doit jamais faire echouer le bilan hydrique.
.regen_soil_ewm <- function(sol, n, forced = FALSE) {
  none <- list(values = NULL, source = NA_character_)
  tryCatch({
    if (inherits(sol, "biljou_soil")) {
      return(list(values = as.numeric(sol$ewm %||% NA_real_),
                  source = if (forced) "uniform" else "soilgrids_fallback"))
    }
    per_unit <- is.list(sol) && length(sol) == n &&
      all(vapply(sol, inherits, logical(1), "biljou_soil"))
    if (!per_unit) return(none)
    list(values = vapply(sol, function(s) as.numeric(s$ewm %||% NA_real_), numeric(1)),
         source = "soilgrids")
  }, error = function(e) none)
}

# Tronque le journal au DEBUT d'un run. Il doit survivre a la fin du run (le
# post-mortem se lit apres coup) - `.regen_cleanup_status()` n'y touche pas.
.regen_log_reset <- function(out_dir) {
  tryCatch(unlink(file.path(out_dir, "engine.log")), error = function(e) invisible(NULL))
}

#' Run the real microclimf engine for a project and persist its output
#'
#' @description
#' Heavy, opt-in path (LiDAR HD + ERA5 + microclimf, minutes->hours). Designed to
#' run inside a `future` worker: every input is serialisable (an `sf`, directory
#' paths, a config list); no in-memory raster crosses the worker boundary. On
#' success the per-UGF sensitivity `sf` is written to the project's regeneration
#' cache (`sensibilite.gpkg`) so the normal `run_regeneration()` fast-path picks
#' it up on the next analysis.
#'
#' @param units An `sf` of the UGF (EPSG:2154 expected).
#' @param project_path Project directory (LiDAR grid + cache location).
#' @param cfg Run parameters; `year_moyenne` / `year_canicule` drive the
#'   average-vs-heatwave summers.
#' @return The enriched `sf` (regen_sensibilite output). Stops on engine error.
#' @noRd
run_regeneration_engine <- function(units, project_path, cfg = list()) {
  if (!inherits(units, "sf")) {
    stop("run_regeneration_engine: `units` must be an sf object", call. = FALSE)
  }
  i18n <- get_i18n(get_app_options()$language %||% "fr")
  # Nom de projet pour l'en-tete ntfy (lu depuis metadata.json ; repli sur le
  # nom de dossier). Purement cosmetique - jamais fatal.
  .regen_project_name <- tryCatch(
    jsonlite::read_json(file.path(project_path, "metadata.json"))$name,
    error = function(e) NULL) %||% basename(project_path)
  out_dir <- file.path(project_path, "cache", "regeneration")
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  # Phase initiale : preparation de la grille LiDAR HD (avant tout emit coeur).
  .regen_write_phase(out_dir, "grille")
  warnings <- character(0)
  cached   <- character(0)
  canopy   <- NA_character_       # provenance canopee effective (spec 033 D5), cles de nemeton::canopy_provenance()
  lai_source <- NA_character_     # provenance du lai_max de BILJOU (spec 035 B1)
  ewm_values <- NULL              # reserve utile effective, par UGF (spec 035 B4)
  ewm_source <- NA_character_     # "soilgrids" | "soilgrids_fallback" | "uniform"
  # Initialise ici (et pas seulement dans la branche BILJOU) : la valeur de retour
  # le lit meme quand cette branche est sautee (ERA5 sans cle CDS).
  lai_max <- cfg$lai_max
  # Resolution microclimat (m) demandee par l'utilisateur, reglee dans
  # " Sources & parametres ". Le coeur l'attend en NUMERIQUE (`regen_sensibilite`
  # a `res = 2` par defaut) alors que le radio la porte en chaine ("2" / "5") :
  # on coerce ici plutot que de lui passer un type qu'il ne documente pas.
  # Toute valeur illisible retombe sur le defaut coeur.
  micro_res <- suppressWarnings(as.numeric(cfg$resolution %||% 2))
  if (length(micro_res) != 1L || !is.finite(micro_res) || micro_res <= 0) {
    micro_res <- 2
  }
  # ATTENTION : `res` designe ici les UNITES (sf) qui traversent le pipeline, pas
  # une resolution. D'ou `micro_res` ci-dessus - reutiliser `res` ecraserait les
  # unites au premier appel moteur.
  res <- units
  years <- c(cfg$year_moyenne, cfg$year_canicule)  # c() drops NULLs
  years <- if (length(years)) years else NULL

  # --- Notifications ntfy (opt-in strict, comme FAST/FORDEAD/RECONFORT). -----
  # Ce corps EST le worker future ; les vars d'env se propagent -> .ntfy_config()
  # fonctionne cote worker. NULL si NEMETON_NTFY_TOPIC absent -> tous les envois
  # deviennent des no-op. `title` = ASCII (en-tetes ntfy non UTF-8 safe).
  ntfy  <- .ntfy_config()
  tags0 <- c(default = "evergreen_tree", ok = "white_check_mark",
             skip = "fast_forward", warn = "warning", done = "checkered_flag")
  # Callback fin (nemeton >= 0.142.0 ; `regen_expo:pai` des 0.144.0) : mappe les
  # evenements coeur vers (a) le fichier d'etat in-app engine_status.json - TOUJOURS,
  # meme sans ntfy, car c'est le canal de la notif bas-droite (brief engine-phase-
  # status sect.2) - et (b) le push ntfy existant (opt-in strict). Toujours defini
  # desormais : le cout est une ecriture fichier atomique par phase (negligeable).
  on_prog <- function(p) {
    cur <- p$current %||% ""
    # (a) fichier d'etat pour la notif in-app (independant de ntfy).
    switch(cur,
      "regen_expo:pai" =
        .regen_write_phase(out_dir, "pai", list(source = p$source %||% NA)),
      "regen_expo:microclimf" =
        .regen_write_phase(out_dir, paste0("microclimf_", p$category %||% "moyenne")),
      "regen_expo:era5" =
        .regen_write_phase(out_dir, paste0("microclimf_", p$category %||% "moyenne"),
                           list(year = p$year, i = p$i, n = p$n)),
      # Un evenement par requete terminee du lot ERA5 : `mois_i`/`mois_n` sont des
      # mois (coeur >= 2026.10.6, chemin classique) ou, sur le jeu `timeseries`
      # (coeur >= 2026.11.42), des mailles-annees (4 par point et par annee).
      # category/year sont ceux de la derniere terminee - ils changent en route.
      # On n'affiche donc que le compteur global, dans une phase propre au lot.
      "regen_expo:era5_mois" =
        .regen_write_phase(out_dir, "era5_lot",
                           list(mois_i = p$mois_i, mois_n = p$mois_n)),
      # Attente au CDS (coeur >= 2026.11.40) : un evenement toutes les 5 min tant
      # que la requete ERA5 est en file ou en cours. Meme phase que le lot, avec
      # l'attente et l'etat CDS. Volontairement SANS ntfy (voir (b) plus bas).
      "regen_expo:era5_attente" = , "biljou:era5_attente" =
        .regen_write_phase(out_dir, "era5_lot",
                           list(mois_i = p$mois_i, mois_n = p$mois_n,
                                attente_file_s = p$attente_file_s,
                                etat_cds = p$etat_cds)),
      "regen_expo:complete" = .regen_write_phase(out_dir, "exposition"),
      "regen_biljou:start"  = .regen_write_phase(out_dir, "biljou", list(n = p$n)),
      "regen_biljou:complete" = .regen_write_phase(out_dir, "biljou"),
      # Forcage meteo BILJOU (brief 027 biljou) : un evenement par unite SAFRAN,
      # ou par unite x annee ERA5 - le telechargement ERA5 dure des minutes.
      "biljou:safran_unit" =
        .regen_write_phase(out_dir, "biljou_safran", list(i = p$i, n = p$n)),
      # Sans `id`, c'est le lot ERA5 (i/n = mois termines / taille du lot) ;
      # avec `id`, la lecture par unite qui suit, une fois tout en cache.
      "biljou:era5_download" = if (is.null(p$id))
        .regen_write_phase(out_dir, "era5_lot", list(mois_i = p$i, mois_n = p$n))
      else
        .regen_write_phase(out_dir, "biljou_era5", list(i = p$i, n = p$n, year = p$year)),
      "biljou:complete" = .regen_write_phase(out_dir, "biljou"),
      # Reserve utile SoilGrids (spec 035 B1.e) : un evenement par horizon de
      # profondeur, puis complete/unavailable. `unavailable` n'est pas une erreur
      # (le coeur retombe sur un sol uniforme) -> on n'affiche pas de phase dediee.
      "ewm:layer"    = .regen_write_phase(out_dir, "ewm", list(i = p$i, n = p$n)),
      "ewm:complete" = .regen_write_phase(out_dir, "ewm"),
      NULL)
    # (b) push ntfy existant (inchange) - no-op si NEMETON_NTFY_TOPIC absent.
    if (!is.null(ntfy)) {
      msg <- tryCatch(switch(cur,
        "regen_expo:era5" = sprintf(i18n$t("regen_ntfy_era5"),
          as.integer(p$year), as.character(p$category),
          as.integer(p$i), as.integer(p$n)),
        "regen_expo:microclimf" = sprintf(i18n$t("regen_ntfy_micro_cat"),
          as.character(p$category)),
        "regen_biljou:start" = sprintf(i18n$t("regen_ntfy_biljou_pts"),
          as.integer(p$n)),
        NULL), error = function(e) NULL)
      if (!is.null(msg) && length(msg) == 1L && nzchar(msg)) {
        .ntfy_send(ntfy, msg, title = .ntfy_title("Regen", .regen_project_name),
                   priority = "low", tags = tags0[["default"]])
      }
    }
    invisible()
  }
  # Journal d'execution : tronque ici, jamais en fin de run (B3.a).
  .regen_log_reset(out_dir)
  .regen_log(out_dir, "info", "engine", i18n$t("regen_ntfy_start"))

  # B3.d - ne pas avaler l'echec de ntfy. `.ntfy_send()` renvoie FALSE en cas
  # d'echec (et quand `cfg` est NULL, c'est-a-dire opt-out : rien a signaler).
  # Perdre silencieusement le canal de notification est precisement ce qui rendait
  # ce type de panne indiagnosticable.
  ntfy_ok <- .ntfy_send(ntfy, i18n$t("regen_ntfy_start"),
                        title = .ntfy_title("Regen", .regen_project_name),
                        tags = tags0[["default"]])
  if (!is.null(ntfy) && !isTRUE(ntfy_ok)) {
    .regen_log(out_dir, "warning", "ntfy", i18n$t("regen_log_ntfy_failed"))
  }

  # --- microclimf (LiDAR HD + ERA5) : grille LiDAR HD + cle CDS requises. ---
  # Le coeur EXIGE la structure de vegetation (PAI). On la fournit via `las`
  # (dossier nuage LiDAR HD -> PAI derive par pai_depuis_nuage, prioritaire) ou,
  # a defaut, `pai` (repli LAI Sentinel-2/PROSAIL deja cache par le bloc BILJOU).
  # Sans structure, regen_sensibilite() abandonne AVANT tout ERA5 -> on l'explicite
  # au lieu de laisser un dossier micro_cache vide (fausse impression de run).
  grid <- resolve_regen_lidar_grid(project_path)
  micro_skip_reason <- NULL   # pose quand microclimf est saute faute de grille/cle
  if (!is.null(grid) && regen_cds_credentials_ready()) {
    veg_args <- list()
    if (!is.null(grid$las_dir)) {
      veg_args$las <- grid$las_dir            # PAI derive du nuage (spec 033, LiDAR HD)
      canopy <- "lidar_hd"
    } else {
      lai_r <- .regen_lai_fallback(res, out_dir, cfg)   # SpatRaster LAI S2/PROSAIL, cache
      if (!is.null(lai_r)) { veg_args$pai <- lai_r; canopy <- "prosail_s2" }
    }

    if (length(veg_args)) {
      # micro_cache cree UNIQUEMENT quand on va reellement lancer le moteur. Les
      # era5_*.nc y persistent -> un re-lancement reprend depuis le cache ; ne pas
      # le vider entre deux tentatives (throttle CDS, cf. warning dedie).
      micro_cache <- file.path(out_dir, "microclimf")
      if (!dir.exists(micro_cache)) dir.create(micro_cache, recursive = TRUE)
      # Push debut (c'est la phase ERA5 + microclimf, la plus longue).
      .ntfy_send(ntfy, i18n$t("regen_ntfy_micro_start"), title = .ntfy_title("Regen", .regen_project_name),
                 tags = tags0[["default"]])
      # Cache PAI persistant (spec 027, brief pai-cache ; nemeton >= 0.146.2).
      # Branche LiDAR seulement : le coeur relit cache/regeneration/pai.tif si la
      # geometrie s'aligne (phase PAI eclair, ~38 min economisees/run), sinon
      # recalcule depuis le nuage COPC + reecrit (auto-invalidation sur AOI/res).
      # Ignore cote repli satellite (`pai` deja fourni) -> ne le poser que si las.
      pai_arg <- if (!is.null(grid$las_dir))
        list(pai_cache = file.path(out_dir, "pai.tif")) else list()
      sens <- tryCatch(
        do.call(nemeton::regen_sensibilite, c(list(res,
          mnt = grid$mnt_dir, mnh = grid$mnh_dir,
          annees_moy = cfg$year_moyenne, annees_canic = cfg$year_canicule,
          # Resolution de la grille microclimf : 2 m (fin, defaut) ou 5 m (plus
          # rapide, moins de cellules). Le radio existait depuis longtemps mais
          # n'etait transmis a personne - le moteur tournait donc toujours a 2 m.
          res = micro_res,
          cache_dir = micro_cache, era5_cache_dir = .regen_era5_cache_dir(),
          progress_callback = on_prog), pai_arg, veg_args)),
        error = function(e) {
          msg <- conditionMessage(e)
          # Echec du jeu `timeseries` (coeur >= 2026.11.42) : le message du coeur
          # dit la cause et comment passer au chemin classique
          # (`options(nemeton.era5_source = "classique")`). Remonte tel quel ;
          # l'app ne bascule jamais d'elle-meme.
          if (inherits(e, "rsen_era5ts_echec")) {
            warnings <<- c(warnings, .strip_ansi(msg))
            .regen_log(out_dir, "error", "microclimf", msg)
          # Throttle/coupure CDS pendant l'acquisition ERA5 : la structure est
          # OK, c'est reseau -> warning " relancez pour reprendre ".
          } else if (grepl("era5|mcera5|curl|rate.?limit|throttl|timeout|too many|429",
                    msg, ignore.case = TRUE)) {
            warnings <<- c(warnings, i18n$t("regen_engine_era5_interrupted"))
            .regen_log(out_dir, "warning", "microclimf", i18n$t("regen_engine_era5_interrupted"))
          } else {
            warnings <<- c(warnings, .strip_ansi(sprintf("microclimf: %s", msg)))
            .regen_log(out_dir, "error", "microclimf", msg)
          }
          NULL
        })
      if (inherits(sens, "sf")) {
        res <- sens
        tryCatch(sf::st_write(res, file.path(out_dir, "sensibilite.gpkg"),
                              quiet = TRUE, delete_dsn = TRUE),
                 error = function(e) cli::cli_warn("regen engine: sensibilite cache not written"))
        cached <- c(cached, "sensibilite")
        .regen_log(out_dir, "info", "microclimf", i18n$t("regen_ntfy_micro_done"))
        .ntfy_send(ntfy, i18n$t("regen_ntfy_micro_done"), title = .ntfy_title("Regen", .regen_project_name),
                   tags = tags0[["ok"]])
      } else {
        if (dir.exists(micro_cache) && length(list.files(micro_cache)) == 0L) {
          # Echec sans aucun fichier cache : retirer le dossier vide (ne pas
          # laisser croire qu'un run a eu lieu). Les era5_*.nc deja rapatries
          # (throttle CDS) sont preserves -> reprise au re-lancement.
          unlink(micro_cache, recursive = TRUE)
        }
        .ntfy_send(ntfy, i18n$t("regen_ntfy_micro_skip"), title = .ntfy_title("Regen", .regen_project_name),
                   priority = "low", tags = tags0[["skip"]])
      }
    } else {
      warnings <- c(warnings, i18n$t("regen_engine_no_vegetation_structure"))
      .regen_log(out_dir, "warning", "microclimf",
                 i18n$t("regen_engine_no_vegetation_structure"))
      # Phase sautee = information de premier plan : structure de vegetation absente.
      .regen_write_phase(out_dir, "microclimf_skipped",
                         list(reason = i18n$t("regen_phase_skip_reason_structure")))
      .ntfy_send(ntfy, i18n$t("regen_ntfy_micro_skip"), title = .ntfy_title("Regen", .regen_project_name),
                 priority = "low", tags = tags0[["skip"]])
    }
  } else {
    # Bloc microclimf entierement saute (cas RECONFORT) : pas de cle CDS au run,
    # ou pas de grille LiDAR HD. pai_depuis_nuage() n'est jamais appele, aucun
    # microclimf/ cree, sensibilite.gpkg reste absent -> afficher la raison plutot
    # que rester bloque sur `grille` (BILJOU en SAFRAN peut, lui, reussir).
    # Trois causes distinctes, trois messages. Ce bloc est atteint quand la
    # grille LiDAR HD manque, ou la cle CDS, ou les deux - jamais parce que la
    # vegetation manquerait : ce cas-la est traite plus haut, DANS le bloc
    # grille. Y afficher " structure de vegetation manquante " (ce que faisait
    # ce code) designait la consequence en cachant la cause, et envoyait
    # chercher un LAI qui, meme present dans le cache, n'aurait servi a rien -
    # le repli satellite ne vit qu'a l'interieur du bloc grille.
    sans_grille <- is.null(grid)
    sans_cds    <- !regen_cds_credentials_ready()
    reason <- if (sans_grille && sans_cds) {
      i18n$t("regen_phase_skip_reason_lidar_cds")
    } else if (sans_grille) {
      i18n$t("regen_phase_skip_reason_lidar")
    } else {
      i18n$t("regen_phase_skip_reason_cds")
    }
    .regen_write_phase(out_dir, "microclimf_skipped", list(reason = reason))
    micro_skip_reason <- reason
  }

  # --- BILJOU (SAFRAN par defaut, sans cle ; ERA5 => cle CDS). ---
  forcing <- cfg$forcing %||% "safran"
  if (identical(forcing, "era5") && !regen_cds_credentials_ready()) {
    warnings <- c(warnings, i18n$t("regen_engine_prereq_cds"))
    .regen_log(out_dir, "warning", "biljou", i18n$t("regen_engine_prereq_cds"))
  } else {
    biljou_cache <- file.path(out_dir, "biljou")
    if (!dir.exists(biljou_cache)) dir.create(biljou_cache, recursive = TRUE)

    # lai_max : valeur UI si fournie ; sinon priorite au PAI structural LiDAR HD
    # deja derive du nuage et cache par microclimf (pai.tif). Il decrit la meme
    # canopee que celle du bilan hydrique et ne coute pas une seconde de plus -
    # avant spec 035 il n'etait consomme que par microclimf, et BILJOU retombait
    # sur le defaut coeur par type de peuplement (5 / 4,5). Repli NDP 0 inchange :
    # LAI Sentinel-2/PROSAIL, seulement en l'absence de grille LiDAR HD.
    # Dans les deux cas le coeur derive le PLATEAU de LAI (percentile haut, pixels
    # non-canopee exclus) - une moyenne zonale le sous-estimerait (spec 035 D5).
    lai_max <- cfg$lai_max
    if (is.null(lai_max)) {
      pai_tif <- file.path(out_dir, "pai.tif")   # meme chemin que le cache PAI
      if (file.exists(pai_tif)) {
        lai_max <- tryCatch(nemeton::lai_max_depuis_pai(res, pai_tif),
                            error = function(e) NULL)
        if (!is.null(lai_max)) {
          canopy <- "lidar_hd"
          lai_source <- "pai_lidar"
        }
      }
      # LiDAR HD SANS cle CDS (cas RECONFORT, brief lai-lidar) : microclimf a ete
      # saute, donc pas de pai.tif. Deriver le PAI du nuage sans ERA5, et le
      # mettre en cache au meme chemin : le cout (~30 min sur un grand nuage)
      # n'est paye qu'une fois. Echec -> lai_max reste NULL, le coeur applique
      # son defaut par type de peuplement.
      if (is.null(lai_max) && !is.null(grid$las_dir) && !is.null(micro_skip_reason)) {
        .regen_write_phase(out_dir, "pai", list(source = "lidar"))
        pai_r <- tryCatch(
          nemeton::pai_depuis_nuage(dossier_las = grid$las_dir,
                                    grille = .regen_grille_pai(grid, res), res = 2),
          error = function(e) {
            warnings <<- c(warnings, .strip_ansi(sprintf("PAI LiDAR: %s", conditionMessage(e))))
            .regen_log(out_dir, "warning", "pai", conditionMessage(e))
            NULL
          })
        if (!is.null(pai_r)) {
          tryCatch(terra::writeRaster(pai_r, pai_tif, overwrite = TRUE),
                   error = function(e) cli::cli_warn("regen engine: PAI cache not written"))
          lai_max <- tryCatch(nemeton::lai_max_depuis_pai(res, pai_r),
                              error = function(e) NULL)
          if (!is.null(lai_max)) {
            canopy <- "lidar_hd"
            lai_source <- "pai_lidar"
          }
        }
        # La phase PAI passee, la notif redit pourquoi microclimf n'a pas tourne.
        .regen_write_phase(out_dir, "microclimf_skipped", list(reason = micro_skip_reason))
      }
      if (is.null(lai_max) && is.null(grid)) {
        lai_r <- .regen_lai_fallback(res, out_dir, cfg)
        if (!is.null(lai_r)) {
          lai_max <- tryCatch(.regen_lai_per_unit(res, lai_r), error = function(e) NULL)
          if (!is.null(lai_max)) {
            canopy <- "prosail_s2"
            lai_source <- "prosail_s2"
          }
        }
      }
    }
    if (!is.na(lai_source)) attr(res, "lai_source") <- lai_source

    .ntfy_send(ntfy, i18n$t("regen_ntfy_biljou_start"), title = .ntfy_title("Regen", .regen_project_name),
               tags = tags0[["default"]])
    bil <- tryCatch({
      meteo <- nemeton::load_biljou_forcing(res, years = years, source = forcing,
                                            cache_dir = biljou_cache,
                                            era5_cache_dir = .regen_era5_cache_dir(),
                                            progress_callback = on_prog)
      # Sol : SoilGrids 250 m par defaut (reserve utile derivee par UGF via la
      # fonction de pedotransfert Saxton & Rawls, spec 035 D3) -> liste nommee par
      # id d'UGF, consommee telle quelle par le coeur. Degrade proprement en sol
      # uniforme si files.isric.org est injoignable. Un `ewm` saisi dans la
      # sidebar force l'ancien comportement uniforme (retrocompatibilite).
      sol <- if (is.null(cfg$ewm)) {
        nemeton::build_biljou_soil(res, source = "soilgrids",
                                   rooting_depth_cm = cfg$rooting_depth_cm %||% 100,
                                   progress_callback = on_prog)
      } else {
        nemeton::build_biljou_soil(res, ewm = cfg$ewm)
      }
      # Provenance EFFECTIVE du sol (spec 035 B4.a) - purement informatif : ne doit
      # JAMAIS faire echouer le bilan hydrique (cf. `.regen_soil_ewm`).
      # `<-` et non `<<-` : le bloc d'un tryCatch() est evalue dans le frame de
      # l'appelant (contrairement aux handlers error=/warning=, qui sont des
      # fonctions et exigent `<<-`). Un `<<-` ici ecrirait dans l'environnement
      # du package.
      ewm_info   <- .regen_soil_ewm(sol, nrow(res), forced = !is.null(cfg$ewm))
      ewm_values <- ewm_info$values
      ewm_source <- ewm_info$source
      nemeton::regen_bilan_hydrique(res, meteo = meteo, sol = sol,
        lai_max = lai_max, forest_type = cfg$forest_type %||% "feuillu",
        years = years, budburst = cfg$budburst, leaf_fall = cfg$leaf_fall,
        progress_callback = on_prog)
    }, error = function(e) {
      warnings <<- c(warnings, .strip_ansi(sprintf("BILJOU: %s", conditionMessage(e))))
      .regen_log(out_dir, "error", "biljou", conditionMessage(e))
      NULL
    })

    # Repli SoilGrids -> sol uniforme : jusqu'ici totalement silencieux. Le bilan
    # hydrique n'est alors plus spatialise par le sol ; l'utilisateur doit le savoir.
    if (identical(ewm_source, "soilgrids_fallback")) {
      msg <- sprintf(i18n$t("regen_ewm_fallback_uniform"),
                     format(round(ewm_values[1], 0), trim = TRUE))
      warnings <- c(warnings, msg)
      .regen_log(out_dir, "warning", "soilgrids", msg)
    }
    if (inherits(bil, "sf")) {
      # `bil` est un nouvel objet : reposer l'attribut, sinon detect_ndp() perd la
      # provenance du LAI (badge canopee).
      if (!is.na(lai_source)) attr(bil, "lai_source") <- lai_source
      res <- bil
      tryCatch(sf::st_write(res, file.path(out_dir, "biljou.gpkg"),
                            quiet = TRUE, delete_dsn = TRUE),
               error = function(e) cli::cli_warn("regen engine: biljou cache not written"))
      cached <- c(cached, "biljou")
      .regen_log(out_dir, "info", "biljou", i18n$t("regen_ntfy_biljou_done"))
      .ntfy_send(ntfy, i18n$t("regen_ntfy_biljou_done"), title = .ntfy_title("Regen", .regen_project_name),
                 tags = tags0[["ok"]])
    } else {
      warnings <- c(warnings, i18n$t("regen_guard_biljou"))
      .regen_log(out_dir, "warning", "biljou", i18n$t("regen_guard_biljou"))
    }
  }

  # --- Resume de fin (jalon global). ---
  done_msg <- if (length(cached)) {
    sprintf(i18n$t("regen_ntfy_done"), paste(cached, collapse = ", "))
  } else {
    i18n$t("regen_ntfy_done_empty")
  }
  .regen_log(out_dir, "info", "engine", done_msg)
  .ntfy_send(ntfy, done_msg, title = .ntfy_title("Regen", .regen_project_name),
             priority = if (length(cached)) "default" else "low",
             tags = if (length(cached)) tags0[["done"]] else tags0[["warn"]])
  if (length(warnings)) {
    .ntfy_send(ntfy, paste(warnings, collapse = " \u2014 "), title = .ntfy_title("Regen", .regen_project_name),
               priority = "low", tags = tags0[["warn"]])
  }

  # Phase terminale : le module lit `done` -> retire la notif, puis supprime le
  # fichier (sect.3.3). Le worker ne le supprime PAS ici (course avec le poll).
  .regen_write_phase(out_dir, "done")

  # `lai_max` / `ewm_values` remontent pour l'affichage des valeurs derivees
  # (spec 035 B4.a) : sans eux, rien a l'ecran ne distingue un lai_max par UGF
  # d'un scalaire, et la spatialisation reste invisible.
  list(units = res, warnings = warnings, cached = cached, canopy = canopy,
       lai_source = lai_source, lai_max = lai_max, ewm = ewm_values,
       ewm_source = ewm_source)
}

#' Is the meteoland engine available (Suggests) ?
#'
#' `meteoland_daily_grid()` and the frost engine degrade to `NULL` without it -
#' the UI greys the frost option out and explains why. Kept app-side so the
#' module can test availability without loading the (heavy) namespace.
#' @noRd
regen_meteoland_available <- function() {
  requireNamespace("meteoland", quietly = TRUE)
}

# ============================================================================
# Froid d'hiver de la station (minimum decennal E-OBS TN, coeur >= 2026.11.32)
#
# `nemeton::regen_tmin_decennale()` pose `tmin_decennale` (degC) sur les UGF ;
# `regen_rank_species()` ecarte alors les essences qui ne tiennent pas ce froid
# (facteur `froid_hiver`). Le calcul coute ~15 min au premier passage (fichier
# E-OBS TN du KNMI, mis en cache machine par le coeur) : il tourne dans un worker
# (cf. tmin_task de mod_regeneration), et son resultat est cache par projet dans
# `cache/regeneration/tmin_decennale.csv` (format ouvert), cle = ug_id + position.
# ============================================================================

.REGEN_TMIN_COLS <- c("tmin_decennale", "tmin_decennale_n_annees")

# Signature de position d'une UGF (point sur la surface, arrondi a 100 m, L93) :
# un meme ug_id deplace ou redessine invalide son entree de cache.
.regen_tmin_signature <- function(units) {
  pts <- tryCatch(
    sf::st_coordinates(sf::st_point_on_surface(
      sf::st_transform(sf::st_geometry(units), 2154))),
    error = function(e) NULL)
  if (is.null(pts) || nrow(pts) != nrow(units)) return(rep(NA_character_, nrow(units)))
  sprintf("%d_%d", as.integer(round(pts[, 1] / 100)), as.integer(round(pts[, 2] / 100)))
}

.regen_tmin_cache_path <- function(project_path) {
  file.path(project_path, "cache", "regeneration", "tmin_decennale.csv")
}

# Cle de validite du cache : version du coeur + parametres EFFECTIVEMENT passes au
# coeur (defauts de `regen_tmin_decennale()` : prob, annees, source, version
# E-OBS). Un changement de coeur ou de parametre invalide tout le cache.
.regen_tmin_params_key <- function() {
  fm <- tryCatch(formals(nemeton::regen_tmin_decennale), error = function(e) list())
  par <- vapply(c("prob", "years", "source", "version"), function(n) {
    v <- tryCatch(eval(fm[[n]]), error = function(e) NULL)
    paste(deparse(v), collapse = "")
  }, character(1))
  paste(c(paste0("nemeton=", tryCatch(as.character(utils::packageVersion("nemeton")),
                                      error = function(e) "?")),
          paste0(names(par), "=", par)), collapse = ";")
}

# `units` enrichi de `tmin_decennale` depuis le cache disque, ou `units` inchange
# si une UGF n'a pas d'entree valide (ug_id + signature NON NA + cle de
# parametres). Une entree a valeur NA est valide : l'UGF a ete "essayee", elle
# reste sans froid (le coeur la classe sans filtre) sans relance en boucle.
.regen_tmin_from_cache <- function(units, project_path) {
  if (!inherits(units, "sf") || is.null(project_path) || !"ug_id" %in% names(units)) {
    return(units)
  }
  f <- .regen_tmin_cache_path(project_path)
  if (!file.exists(f)) return(units)
  tab <- tryCatch(utils::read.csv(f, stringsAsFactors = FALSE, colClasses = c(
    ug_id = "character", sig = "character", cle = "character")),
    error = function(e) NULL)
  if (!is.data.frame(tab) ||
      !all(c("ug_id", "sig", "cle", .REGEN_TMIN_COLS) %in% names(tab))) {
    return(units)
  }
  sig_u <- .regen_tmin_signature(units)
  if (anyNA(sig_u)) return(units)                       # position inconnue : invalide
  tab <- tab[!is.na(tab$sig) & !is.na(tab$cle) & tab$cle == .regen_tmin_params_key(), ,
             drop = FALSE]
  idx <- match(paste(as.character(units$ug_id), sig_u, sep = "|"),
               paste(tab$ug_id, tab$sig, sep = "|"))
  if (anyNA(idx)) return(units)
  units$tmin_decennale <- suppressWarnings(as.numeric(tab$tmin_decennale[idx]))
  units$tmin_decennale_n_annees <- as.integer(tab$tmin_decennale_n_annees[idx])
  units
}

# Reporte `tmin_decennale` d'un resultat precedent (ou d'un data.frame) sur
# `units`, par ug_id : un nouveau resultat d'analyse ne doit pas faire perdre le
# froid deja calcule (motif de `.regen_attach_r7`). No-op si rien a reporter.
.regen_attach_tmin <- function(units, src) {
  if (!inherits(units, "sf") || is.null(src) || !is.data.frame(src)) return(units)
  if (!"tmin_decennale" %in% names(src) || !"ug_id" %in% names(units) ||
      !"ug_id" %in% names(src)) return(units)
  s <- if (inherits(src, "sf")) sf::st_drop_geometry(src) else src
  idx <- match(as.character(units$ug_id), as.character(s$ug_id))
  if (!any(is.finite(suppressWarnings(as.numeric(s$tmin_decennale[idx]))))) return(units)
  for (col in intersect(.REGEN_TMIN_COLS, names(s))) units[[col]] <- s[[col]][idx]
  units
}

#' Compute the ten-year winter minimum of the UGF (worker)
#'
#' Reads the per-project cache first; otherwise calls
#' `nemeton::regen_tmin_decennale()` (E-OBS TN, ~15 min the first time) and caches
#' the successful result. NEVER errors: with E-OBS unavailable or any failure the
#' column is absent, a `cli` warning is emitted and the ranking stays as before.
#'
#' @param units UGF `sf`.
#' @param project_path Project root (cache), or `NULL`.
#' @return `list(units, status)`, `status` in `"cached"`, `"calculated"`,
#'   `"skipped"`.
#' @noRd
run_regeneration_tmin <- function(units, project_path = NULL) {
  if (!inherits(units, "sf")) {
    stop("run_regeneration_tmin: `units` must be an sf object", call. = FALSE)
  }
  hit <- .regen_tmin_from_cache(units, project_path)
  if ("tmin_decennale" %in% names(hit)) return(list(units = hit, status = "cached"))

  out <- tryCatch(
    nemeton::regen_tmin_decennale(units),
    error = function(e) {
      cli::cli_warn("Winter-cold (tmin_decennale) skipped: {conditionMessage(e)}")
      NULL
    })
  vals <- if (inherits(out, "sf") && "tmin_decennale" %in% names(out) &&
              nrow(out) == nrow(units)) {
    suppressWarnings(as.numeric(out$tmin_decennale))
  }
  if (is.null(vals) || !any(is.finite(vals))) {
    # Echec total (E-OBS indisponible...) : transitoire, rien n'est cache.
    if (!is.null(out)) {
      cli::cli_warn("Winter-cold (tmin_decennale) unavailable: ranking unchanged.")
    }
    return(list(units = units, status = "skipped"))
  }
  # Resultat partiel : les UGF a valeur finie sont gardees et cachees ; les UGF NA
  # restent sans froid (le coeur les classe sans filtre), notees "essayees".
  vals[!is.finite(vals)] <- NA_real_
  if (anyNA(vals)) {
    cli::cli_warn("Winter-cold (tmin_decennale): {sum(is.na(vals))} unit{?s} without value, ranked without cold filter.")
  }
  res <- units
  res$tmin_decennale <- vals
  nan <- suppressWarnings(as.integer(out$tmin_decennale_n_annees %||% 0L))
  nan[is.na(vals) | is.na(nan)] <- 0L
  res$tmin_decennale_n_annees <- nan

  if (!is.null(project_path) && "ug_id" %in% names(res)) {
    dir <- dirname(.regen_tmin_cache_path(project_path))
    if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
    tab <- data.frame(ug_id = as.character(res$ug_id),
                      sig = .regen_tmin_signature(res),
                      cle = .regen_tmin_params_key(),
                      tmin_decennale = res$tmin_decennale,
                      tmin_decennale_n_annees = res$tmin_decennale_n_annees,
                      stringsAsFactors = FALSE)
    tryCatch(utils::write.csv(tab, .regen_tmin_cache_path(project_path),
                              row.names = FALSE),
             error = function(e) NULL)
  }
  list(units = res, status = "calculated")
}

# Libelle traduit d'un facteur limitant du classement (partage fiche / export).
.regen_lf_label <- function(lf, i18n) {
  lf <- as.character(lf)
  key <- switch(lf,
    secheresse = "regen_limit_secheresse", gel = "regen_limit_gel",
    chaleur = "regen_limit_chaleur", ombre = "regen_limit_ombre",
    froid_hiver = "regen_limit_froid_hiver", NA_character_)
  if (is.na(key)) lf else i18n$t(key)
}

# Froid de la station d'une UGF : `tmin_decennale` (degC) ou NULL si absent.
.regen_tmin_of <- function(units, ug) {
  if (is.null(units) || !is.data.frame(units) ||
      !all(c("ug_id", "tmin_decennale") %in% names(units))) return(NULL)
  v <- suppressWarnings(as.numeric(
    units$tmin_decennale[as.character(units$ug_id) == as.character(ug)]))
  v <- v[is.finite(v)]
  if (length(v)) v[1] else NULL
}

# Vrai si le froid a deja ete tente pour ces UGF (colonne presente, meme avec des
# NA "essayes") : rien a relancer.
.regen_tmin_essaye <- function(units) {
  is.data.frame(units) && "tmin_decennale" %in% names(units)
}

# Nombre d'essences ecartees pour le froid dans l'UGF (`attr(, "exclus_froid")`).
.regen_n_exclus_froid <- function(rank_df, ug) {
  ex <- attr(rank_df, "exclus_froid")
  if (!is.data.frame(ex) || !"ug_id" %in% names(ex)) return(0L)
  sum(as.character(ex$ug_id) == as.character(ug))
}

# Valeur de froid affichee : minus typographique, virgule decimale en francais.
.regen_fmt_tmin <- function(v, lang = "fr") {
  x <- sprintf("%.1f", v)
  if (identical(lang, "fr")) x <- sub(".", ",", x, fixed = TRUE)
  sub("-", "\u2212", x, fixed = TRUE)
}

# Cle de cache du stack Tmin : emprise UGF (bbox arrondie) + annees + fenetre doy.
# Deux runs sur la meme emprise/annees/fenetre reutilisent le .tif (patron pai.tif).
.regen_frost_cache_key <- function(units, years, doy) {
  bb <- tryCatch(round(as.numeric(sf::st_bbox(units))), error = function(e) c(0, 0, 0, 0))
  paste0(paste(bb, collapse = "_"),
         "__y", paste(sort(unique(years)), collapse = "-"),
         "__doy", paste(doy, collapse = "-"))
}

#' Frost-risk engine (R7) - meteoland Tmin grid then indicateur_r7_gel (worker)
#'
#' Opt-in, cached, run in a background worker. Interpolates the daily minimum
#' temperature over the late-frost spring window via
#' `nemeton::meteoland_daily_grid()` (SAFRAN pseudo-stations -> MNT), caches the
#' stack under `cache/regeneration/meteoland/tmin_<key>.tif` (reloaded with
#' `terra::rast()`), then enriches `units` with R7 through
#' `nemeton::indicateur_r7_gel()`.
#'
#' Degrades gracefully to `tmin = NULL` (`r7_status = "skipped_no_tmin"`, R7 = NA,
#' absent from the radar) when meteoland is unavailable, the DEM/years are
#' missing, or the grid cannot be produced - it NEVER errors and never blocks.
#'
#' @param units Analysed or bare UGF `sf` (EPSG:2154).
#' @param project_path Project root (for DEM resolution + cache).
#' @param cfg List: `year_moyenne`, `year_canicule` (reference years), optional
#'   `doy_range`, `buffer_m`.
#' @return `list(units, r7_status, tmin_available)`.
#' @noRd
run_regeneration_frost <- function(units, project_path, cfg = list()) {
  if (!inherits(units, "sf")) {
    stop("run_regeneration_frost: `units` must be an sf object", call. = FALSE)
  }
  years <- c(cfg$year_moyenne, cfg$year_canicule)      # c() drops NULLs
  years <- if (length(years)) unique(years) else NULL
  doy   <- cfg$doy_range %||% c(60L, 180L)

  tmin <- NULL
  if (regen_meteoland_available() && !is.null(project_path) && !is.null(years)) {
    dem <- .resolve_regen_dem(project_path)
    if (!is.null(dem)) {
      cache_dir <- file.path(project_path, "cache", "regeneration", "meteoland")
      if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)
      cache_tif <- file.path(cache_dir,
        paste0("tmin_", .regen_frost_cache_key(units, years, doy), ".tif"))
      tmin <- if (file.exists(cache_tif)) {
        tryCatch(terra::rast(cache_tif), error = function(e) NULL)
      } else {
        g <- tryCatch(nemeton::meteoland_daily_grid(
          aoi = units, dem = dem, years = years,
          variable = "MinTemperature", doy_range = doy,
          buffer_m = cfg$buffer_m %||% 25000, calibrate = FALSE),
          error = function(e) NULL)
        if (!is.null(g)) {
          tryCatch(terra::writeRaster(g, cache_tif, overwrite = TRUE),
                   error = function(e) NULL)
        }
        g
      }
    }
  }

  # tmin NULL (meteoland absent / grille impossible) => R7 = NA, jamais d'erreur.
  units <- tryCatch(
    nemeton::indicateur_r7_gel(units, tmin = tmin),
    error = function(e) {
      units$R7 <- NA_real_
      units$r7_status <- "skipped_no_tmin"
      units
    })
  status <- if ("r7_status" %in% names(units)) as.character(units$r7_status[1]) else NA_character_

  # Persister le resultat R7 par UGF pour la restauration a la reouverture du
  # projet (symetrique de biljou.gpkg / sensibilite.gpkg). Sans ca, la couche
  # " Gelees tardives " disparaissait entre deux sessions : restore_regeneration()
  # ne re-attachait que l'exposition et le bilan hydrique. On n'ecrit QUE si R7 a
  # reellement ete calcule (au moins une valeur finie) - un skip (tout NA) n'a
  # rien a restaurer.
  finite_r7 <- "r7_gel_days" %in% names(units) &&
    any(is.finite(suppressWarnings(as.numeric(units$r7_gel_days))))
  if (!is.null(project_path) && finite_r7) {
    out_dir <- file.path(project_path, "cache", "regeneration")
    if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
    tryCatch(
      sf::st_write(units, file.path(out_dir, "r7.gpkg"),
                   delete_dsn = TRUE, quiet = TRUE),
      error = function(e) NULL)
  }

  list(units = units, r7_status = status, tmin_available = !is.null(tmin))
}

#' Re-attach a cached reGeneration result, without recomputing anything
#'
#' @description
#' Restoration path for opening a project (spec 035 B2). Attaches only what the
#' disk cache already holds - microclimate exposure and soil water balance, both
#' via their `precomputed` fast-path - then recomputes the priority index, which
#' is a pure per-row arithmetic over those columns.
#'
#' Deliberately does **not** run `indicateur_r3_secheresse()` nor the A3/A4/W4/R6
#' micro sub-indicators. `indicateur_r3_secheresse(dem = )` re-derives terrain
#' (slope / aspect / TWI) from the LiDAR DTM mosaic on every call: measured at
#' **132 s** on a 30-unit project, against 0.3 s for everything else. That cost is
#' acceptable once, inside an explicit analysis; it is not acceptable on every
#' project open, where it froze the whole (single-threaded) Shiny session.
#'
#' Those radar columns belong to a real analysis, not to a restoration: the map,
#' the priority index and the table - B2's acceptance criteria - need none of them.
#'
#' @param units An sf of the project UGF.
#' @param precomputed The `load_regeneration_precomputed()` list.
#' @return A list with `units` (enriched sf) and `warnings` (always empty:
#'   restoring is not analysing), or `NULL` when nothing can be restored.
#' @noRd
restore_regeneration <- function(units, precomputed = NULL) {
  if (!inherits(units, "sf")) return(NULL)
  pc <- precomputed %||% list()
  if (is.null(pc$sensibilite) && is.null(pc$biljou)) return(NULL)

  env <- new.env(parent = emptyenv())
  env$warnings <- character(0)

  if (!is.null(pc$sensibilite)) {
    units <- .regen_step(function() nemeton::regen_sensibilite(
      units, precomputed = pc$sensibilite), units, env, "regen_sensibilite")
  }
  if (!is.null(pc$biljou)) {
    units <- .regen_step(function() nemeton::regen_bilan_hydrique(
      units, precomputed = pc$biljou), units, env, "regen_bilan_hydrique")
  }
  units <- .regen_step(function() nemeton::indice_priorite_regen(units),
                       units, env, "indice_priorite_regen")

  # Sans indice, il n'y a ni choroplethe ni table : ne rien restaurer plutot que
  # d'afficher une carte vide.
  if (!"indice_priorite_regen" %in% names(units)) return(NULL)

  # Re-attacher R7 (gelees tardives) si un run gel a ete persiste (r7.gpkg) :
  # jointure pure par UGF, aucun recalcul. Restaure la couche " Gelees tardives "
  # a l'ouverture, comme l'exposition et le bilan hydrique.
  if (!is.null(pc$r7)) units <- .regen_attach_r7(units, pc$r7)

  list(units = units, warnings = character(0))
}

# Re-attache les colonnes R7 (R7 / r7_gel_days / r7_status) d'un `r7.gpkg` restaure
# sur les UGF courants. Jointure par `ug_id` si disponible des deux cotes ; repli
# sur l'ordre des lignes si les effectifs coincident. Ne clobbere jamais une
# colonne deja presente hors R7.
.regen_attach_r7 <- function(units, r7_sf) {
  if (!inherits(units, "sf") || !inherits(r7_sf, "sf")) return(units)
  cols <- intersect(c("R7", "r7_gel_days", "r7_status"), names(r7_sf))
  if (!length(cols)) return(units)
  src <- sf::st_drop_geometry(r7_sf)
  idx <- if ("ug_id" %in% names(units) && "ug_id" %in% names(src)) {
    match(units$ug_id, src$ug_id)
  } else if (nrow(src) == nrow(units)) {
    seq_len(nrow(units))            # repli : meme ordre (memes UGF projet)
  } else {
    return(units)                   # incoherent : ne rien attacher
  }
  for (col in cols) units[[col]] <- src[[col]][idx]
  units
}

#' Detect reference years from E-OBS for an AOI (spec 027 L2 / 034)
#'
#' @description
#' Builds the per-year summer E-OBS field for the units' footprint via the core
#' \code{nemeton::load_eobs_source()} (best-effort CDS download, same key as
#' ERA5; cached on disk), then derives the average / heatwave reference years
#' with \code{nemeton::microclimate_detect_years()}. Heavy (E-OBS acquisition)
#' and network-bound: run it in a \code{future} worker (serialisable inputs:
#' an \code{sf} + a path). Returns \code{NULL} on any failure (no key, no scene,
#' CI) so the UI falls back to manual year entry.
#'
#' An explicit \code{years} window is passed to \code{load_eobs_source()}: the
#' core CDS fetch bails out to \code{NULL} \emph{before downloading} when both
#' \code{years} and \code{period} are \code{NULL}. The CDS delivers the whole
#' series since 1950 in one file (cached globally by the core, shared between
#' projects), so the window only ends at \code{current year - 1}.
#'
#' @param units An \code{sf} of the UGF footprint.
#' @param project_path Project directory (hosts only the `eobs_status.json`
#'   progress file; the E-OBS cache itself is the core's global one).
#' @param year_window Integer window for the detection (default 10).
#' @return \code{list(year_moyenne=, year_canicule=)} or \code{NULL}.
#' @noRd
run_regeneration_detect_years <- function(units, project_path, year_window = 10) {
  if (!inherits(units, "sf")) return(NULL)
  cache_dir <- NULL
  if (!is.null(project_path)) {
    cache_dir <- file.path(project_path, "cache", "regeneration", "eobs")
    if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)
  }
  # Plage explicite (sans `years`, le coeur sort avant tout telechargement) ;
  # serie complete depuis 1950 : la fenetre finit a `annee_courante - 1`.
  years <- .regen_eobs_years(year_window)
  eobs <- tryCatch(
    nemeton::load_eobs_source(aoi = units, var = "tx", years = years,
                              progress_callback = .regen_eobs_progress_cb(cache_dir)),
    error = function(e) {
      cli::cli_warn("regen detect_years: load_eobs_source failed: {conditionMessage(e)}")
      NULL
    })
  if (is.null(eobs)) return(NULL)
  yrs <- tryCatch(
    nemeton::microclimate_detect_years(eobs = eobs, aoi = units,
                                       year_window = year_window),
    error = function(e) {
      cli::cli_warn("regen detect_years: microclimate_detect_years failed: {conditionMessage(e)}")
      NULL
    })
  if (is.null(yrs) || is.null(yrs$year_moyenne)) return(NULL)
  list(year_moyenne = yrs$year_moyenne, year_canicule = yrs$year_canicule)
}

#' Shared ERA5 cache directory
#'
#' ERA5 files are named by rounded position and year, so they can be shared
#' across projects: a second project in the same area no longer waits for the
#' CDS queue (7 h 40 of the 9 h 04 run on Couchey, 2026-10-13). Passed as
#' `era5_cache_dir` to `nemeton::regen_sensibilite()` and
#' `nemeton::load_biljou_forcing()` (nemeton >= 2026.10.6); microclimate `.tif`
#' caches stay in the project.
#'
#' @return Path to `<R_user_dir("nemeton", "cache")>/era5`, created if needed.
#' @noRd
.regen_era5_cache_dir <- function() {
  d <- file.path(tools::R_user_dir("nemeton", "cache"), "era5")
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
  d
}

#' Progress callback of the E-OBS acquisition (brief 034 sect.2.1)
#'
#' `load_eobs_source()` reports each step (`eobs:cds_request`, `eobs:unzip`,
#' ...). It runs in a `future` worker, so the step crosses the process boundary
#' through `eobs_status.json` in the E-OBS cache, polled by the module - same
#' channel as the engine's `engine_status.json`. Never fatal.
#'
#' @param cache_dir E-OBS cache directory, or `NULL` (no callback).
#' @return A function of the core payload, or `NULL`.
#' @noRd
.regen_eobs_progress_cb <- function(cache_dir) {
  if (is.null(cache_dir)) return(NULL)
  function(p) {
    tryCatch({
      payload <- list(phase = as.character(p$current %||% ""),
                      n_years = p$n_years %||% NULL,
                      ts = as.integer(Sys.time()))
      tmp <- file.path(cache_dir, ".eobs_status.json.tmp")
      writeLines(jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null"), tmp)
      file.rename(tmp, file.path(cache_dir, "eobs_status.json"))
    }, error = function(e) invisible(NULL))
    invisible(NULL)
  }
}

#' Satellite LAI fallback (Sentinel-2 / PROSAIL) for reGeneration (spec 033 D5)
#'
#' Delegates the LAI inversion to \code{nemeton::lai_sentinel2()} (the core owns
#' the model) over the units' footprint for the reference summer, caching the
#' result under \code{<project>/cache/regeneration/lai_prosail.tif}. Returns the
#' \code{terra::SpatRaster} or \code{NULL} on any failure (graceful, no badge).
#' @noRd
.regen_lai_fallback <- function(units, out_dir, cfg = list()) {
  lai_cache <- file.path(out_dir, "lai_prosail.tif")
  if (file.exists(lai_cache)) {
    r <- tryCatch(terra::rast(lai_cache), error = function(e) NULL)
    if (!is.null(r)) return(r)
  }
  yr <- cfg$year_moyenne %||% cfg$year_canicule
  start <- if (!is.null(yr)) sprintf("%d-06-01", as.integer(yr)) else NULL
  end   <- if (!is.null(yr)) sprintf("%d-09-30", as.integer(yr)) else NULL
  r <- tryCatch(nemeton::lai_sentinel2(aoi = units, start = start, end = end),
                error = function(e) NULL)
  if (is.null(r)) return(NULL)
  tryCatch(terra::writeRaster(r, lai_cache, overwrite = TRUE),
           error = function(e) cli::cli_warn("regen engine: LAI cache not written"))
  r
}

#' Aggregate a LAI/PAI raster to a per-unit maximum-LAI vector (spec 035 D5)
#'
#' Delegates to the core: a zonal *mean* underestimates `lai_max`, which
#' `biljouR::biljou_lai()` reads as the phenology *plateau* - the more so as the
#' unit holds canopy gaps. The core takes a high percentile (P90) after dropping
#' non-canopy pixels. Accepts a `SpatRaster` or a path, hence serves both the
#' LiDAR-HD PAI and the Sentinel-2 LAI branches.
#' @noRd
.regen_lai_per_unit <- function(units, lai_r) {
  nemeton::lai_max_depuis_pai(units, lai_r)
}


# ---------------------------------------------------------------------------
# Commentaires de fiche parcelle (reGeneration) - persistes par projet
#
# Chaque UGF peut porter un commentaire libre (notes de regeneration, conseil
# IA insere). Stockes dans `<project>/data/regen_comments.json` : un objet
# JSON { ug_id: texte }. Ecriture atomique (tmp -> rename), sur le patron de
# save_action_plan(). Le PDF pourra les lire ulterieurement.
# ---------------------------------------------------------------------------

#' Path to a project's reGeneration comments file
#' @noRd
regen_comments_path <- function(project_path) {
  data_dir <- file.path(project_path, "data")
  if (!dir.exists(data_dir)) {
    dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
  }
  file.path(data_dir, "regen_comments.json")
}

#' Load per-UGF reGeneration comments for a project
#'
#' @param project_id Character. Project id.
#' @return Named list `ug_id -> comment` (empty list when none / on error).
#' @noRd
load_regen_comments <- function(project_id) {
  project_path <- tryCatch(get_project_path(project_id), error = function(e) NULL)
  if (is.null(project_path)) return(list())
  path <- file.path(project_path, "data", "regen_comments.json")
  if (!file.exists(path)) return(list())
  out <- tryCatch(jsonlite::read_json(path, simplifyVector = FALSE),
                  error = function(e) NULL)
  if (!is.list(out)) return(list())
  # Ne garder que des chaines non vides, cles = ug_id.
  out <- lapply(out, function(x) as.character(x %||% ""))
  out[nzchar(unlist(out, use.names = FALSE))]
}

#' Persist per-UGF reGeneration comments for a project
#'
#' @param project_id Character. Project id.
#' @param comments Named list `ug_id -> comment`.
#' @return TRUE on success, FALSE otherwise (best-effort).
#' @noRd
save_regen_comments <- function(project_id, comments) {
  project_path <- tryCatch(get_project_path(project_id), error = function(e) NULL)
  if (is.null(project_path)) {
    cli::cli_warn("save_regen_comments: unknown project {project_id}")
    return(FALSE)
  }
  # Nettoyage : chaines, on ecarte les commentaires vides.
  comments <- comments %||% list()
  comments <- lapply(comments, function(x) as.character(x %||% ""))
  comments <- comments[nzchar(unlist(comments, use.names = FALSE))]
  path <- regen_comments_path(project_path)
  tryCatch({
    tmp <- paste0(path, ".tmp")
    jsonlite::write_json(comments, tmp, auto_unbox = TRUE, pretty = TRUE)
    file.rename(tmp, path)
    TRUE
  }, error = function(e) {
    cli::cli_warn("Failed to save regen comments: {e$message}")
    FALSE
  })
}
