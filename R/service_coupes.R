# Source des coupes rases pour T3 et l'ICD (mission 373 b) : nemetonsar (defaut
# depuis la mission 426) ou SUFOSAT. Une seule a la fois, jamais de bascule silencieuse de l'une a
# l'autre. La carte radar est celle de l'etape " Evenements" (`.evt_radar()`),
# calculee par le premier qui en a besoin et reprise par les suivants.

#' Clear-cut source of a project: "nemetonsar" (default) or "sufosat"
#' @noRd
project_coupes_source <- function(metadata) {
  if (identical(metadata$coupes_source, "sufosat")) "sufosat" else "nemetonsar"
}

#' @noRd
set_project_coupes_source <- function(project_id, source) {
  source <- match.arg(source, c("sufosat", "nemetonsar"))
  update_project_metadata(project_id, list(coupes_source = source),
                          project_path = get_project_path(project_id))
  invisible(source)
}

# Chemin du `dates.tif` (AAJJJ) de la carte radar du projet, calculee au besoin.
# Erreur (message sans jeton) si nemetonsar est absent ou echoue.
.coupes_nemetonsar_dates <- function(project_path, aoi) {
  ko <- .evt_paquets_manquants()
  if (!is.null(ko) && grepl("nemetonsar", ko, fixed = TRUE)) {
    stop("nemetonsar indisponible / not available: ", ko, call. = FALSE)
  }
  dir <- file.path(events_travail_dir(project_path), "radar")
  tryCatch(.evt_radar(aoi, dir, forcer = FALSE),
           error = function(e) {
             stop("Carte nemetonsar en \u00e9chec / nemetonsar map failed: ",
                  .evt_expurger(conditionMessage(e)), call. = FALSE)
           })
  f <- file.path(dir, "dates.tif")
  if (!file.exists(f)) {
    stop("Carte nemetonsar sans dates.tif / no dates.tif.", call. = FALSE)
  }
  f
}

# --- Feux (mission 426) ------------------------------------------------------
# Comme SUFOSAT, un objet brule a 75 % ou plus n'est pas une coupe. La regle
# (seuil, annee de la detection et la precedente) est celle de nemetonsar ; la
# carte radar reste brute pour " Evenements ", T3 et l'ICD lisent une copie.

.FEUX_PANNE <- "feux non retir\u00e9s"

.coupes_moteur_feux <- function(aoi) alphaearthnemeton::effis_fires(aoi)

.coupes_marque_panne <- function(project_path) {
  file.path(events_travail_dir(project_path), "feux_non_retires")
}

# Feux connus d'EFFIS sur l'emprise, gardes une heure dans le projet. NULL : EFFIS
# en panne (zero feu connu rend un tableau vide, ce n'est pas une panne).
.coupes_feux <- function(project_path, aoi, ttl_s = 3600) {
  cle <- tryCatch(.etape_empreinte_emprise(aoi), error = function(e) NULL)
  f <- if (length(project_path) == 1L && dir.exists(project_path)) {
    file.path(events_travail_dir(project_path), "feux.rds")
  }
  if (!is.null(f) && file.exists(f) &&
      difftime(Sys.time(), file.mtime(f), units = "secs") < ttl_s) {
    vu <- tryCatch(readRDS(f), error = function(e) NULL)
    if (identical(vu$cle, cle)) return(vu$feux)
  }
  if (is.null(aoi)) return(NULL)
  # Appele aussi par la session Shiny (cles " a jour ") : jamais plus d'une minute.
  feux <- tryCatch({
    setTimeLimit(elapsed = 60, transient = TRUE)
    on.exit(setTimeLimit(), add = TRUE)
    .coupes_moteur_feux(aoi)
  }, error = function(e) {
    cli::cli_alert_warning("EFFIS: {(.evt_expurger(conditionMessage(e)))}")
    NULL
  })
  if (!is.null(feux) && !is.null(f)) {
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    saveRDS(list(cle = cle, feux = feux), f)
  }
  feux
}

.coupes_feux_empreinte <- function(feux) {
  if (is.null(feux)) return(.FEUX_PANNE)
  if (!nrow(feux)) return("aucun_feu")
  rlang::hash(sort(paste(feux$annee, sf::st_as_text(sf::st_geometry(feux)))))
}

# Entree de cle " a jour " : une panne ne doit jamais rendre l'etape a jour.
.coupes_feux_cle <- function(project_path, aoi) {
  e <- .coupes_feux_empreinte(.coupes_feux(project_path, aoi))
  marque <- .coupes_marque_panne(project_path)
  if (identical(e, .FEUX_PANNE) || isTRUE(file.exists(marque))) {
    e <- paste(e, format(Sys.time(), "%Y-%m-%d %H:%M:%OS6"))
  }
  e
}

# `dates.tif` sans les objets brules ; la carte radar n'est pas modifiee.
.coupes_masquer_feux <- function(dates_path, feux) {
  radar <- dirname(dates_path)
  objets <- file.path(radar, "objets.tif")
  table <- file.path(radar, "objets.gpkg")
  if (!file.exists(table)) return(dates_path)  # aucun objet detecte
  # Fonction interne de nemetonsar : celle que joue `nemetonsar_run(effis = )`.
  run_feu <- utils::getFromNamespace("run_feu", "nemetonsar")
  feu <- run_feu(objets, as.data.frame(terra::vect(table)), terra::vect(feux),
                 "annee", nemetonsar::parametres_sufosat())
  retires <- feu$identifiant[feu$retire]
  if (!length(retires)) return(dates_path)
  dest <- file.path(dirname(radar), "coupes")
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  o <- terra::classify(terra::rast(objets), cbind(retires, NA))
  tmp <- tempfile(tmpdir = dest, fileext = ".tif")
  terra::mask(terra::rast(dates_path), o, filename = tmp, datatype = "INT4S")
  out <- file.path(dest, "dates_sans_feu.tif")
  file.rename(tmp, out)
  out
}

# Dates des coupes lues par T3 et l'ICD : `list(dates, feux)`.
.coupes_dates_sans_feux <- function(project_path, aoi) {
  dates <- .coupes_nemetonsar_dates(project_path, aoi)
  feux <- .coupes_feux(project_path, aoi)
  if (!is.null(feux) && nrow(feux)) dates <- .coupes_masquer_feux(dates, feux)
  list(dates = dates, feux = .coupes_feux_empreinte(feux))
}

# Seconde version de l'ICD, coupes retirees par nemetonsar, pour la seule carte
# " Evenements" : memes images du cache (`ingest = FALSE`), aucune alerte.
.icd_evenements_dir <- function(project_path) {
  file.path(events_travail_dir(project_path), "icd")
}

# La carte radar commence en 2019 (`.EVT_RADAR_DEBUT`).
.coupes_lire_dates <- function(f) terra::rast(f)

# Erreur de la source des coupes, sous la forme lue par le bloc de progression.
.erreur_coupes <- function(message) list(source = "coupes", message = message)

# Le suivi des indicateurs remplace `state$errors` : garder celle des coupes.
.garder_erreurs_coupes <- function(avant, nouvelles) {
  c(Filter(function(e) is.list(e) && identical(e$source, "coupes"), avant),
    nouvelles)
}

# Une ancienne erreur de `state$errors` peut n'etre qu'une chaine.
.erreur_en_liste <- function(e) {
  if (is.list(e)) e else list(message = paste(as.character(e), collapse = " "))
}

# Couche T3 quand nemetonsar est choisi : NULL sinon. `couche` est NULL en
# echec ; `avis` porte l'erreur ou la periode non couverte.
.coupes_couche_t3 <- function(metadata, project_path, parcels,
                              annee = as.integer(format(Sys.Date(), "%Y"))) {
  if (project_coupes_source(metadata) != "nemetonsar") return(NULL)
  fenetre <- as.integer(metadata$sufosat$window_years %||% 5)
  lu <- tryCatch({
    x <- .coupes_dates_sans_feux(project_path, parcels)
    list(dates = .coupes_lire_dates(x$dates), feux = x$feux)
  }, error = function(e) e)
  if (inherits(lu, "error")) {
    return(list(couche = NULL, avis = .erreur_coupes(conditionMessage(lu))))
  }
  debut <- as.integer(substr(.EVT_RADAR_DEBUT, 1, 4))
  avis <- c(
    if (annee - fenetre + 1L < debut) sprintf(
      paste0("La carte nemetonsar commence en %d : fen\u00eatre de %d ans non ",
             "couverte / map starts in %d, %d-year window not covered."),
      debut, fenetre, debut, fenetre),
    if (identical(lu$feux, .FEUX_PANNE)) paste0(
      "EFFIS indisponible : feux non retir\u00e9s / EFFIS unavailable: ",
      "fires not removed."))
  marque <- .coupes_marque_panne(project_path)
  if (identical(lu$feux, .FEUX_PANNE)) {
    if (dir.exists(dirname(marque))) file.create(marque)
  } else unlink(marque)
  list(
    couche = list(dates = lu$dates, window_years = fenetre,
                  reference_year = annee, feux = lu$feux),
    avis = if (length(avis)) .erreur_coupes(paste(avis, collapse = " ")))
}

.coupes_args_t3 <- function(args, func_args, couche) {
  if (is.null(couche) || !"nemetonsar_dates" %in% func_args) return(args)
  args$nemetonsar_dates <- couche$dates
  if ("window_years" %in% func_args) args$window_years <- couche$window_years
  args$reference_year <- couche$reference_year
  args
}

# T3 calcule avec une autre source que celle choisie, ou avec d'autres feux : a
# refaire. Une source inconnue date d'avant nemetonsar par defaut.
.coupes_stale <- function(results, computed, metadata, project_path = NULL,
                          parcels = NULL) {
  col <- "indicateur_t3_coupes_rases"
  if (!col %in% computed) return(character(0))
  vue <- unique(stats::na.omit(as.character(results[[".t3_source"]])))
  vue <- setdiff(vue, "aucune")
  choisie <- project_coupes_source(metadata)
  perime <- if (length(vue)) !identical(vue, choisie) else choisie == "nemetonsar"
  if (!perime && choisie == "nemetonsar" && !is.null(parcels) &&
      project_sufosat_enabled(metadata)) {
    avant <- unique(stats::na.omit(as.character(results[[".t3_feux"]])))
    maintenant <- .coupes_feux_empreinte(.coupes_feux(project_path, parcels))
    # EFFIS en panne : on ne remplace pas un T3 debarrasse des feux.
    perime <- !length(avant) || identical(avant, .FEUX_PANNE) ||
      (maintenant != .FEUX_PANNE && !identical(avant, maintenant))
  }
  if (perime) col else character(0)
}

# Source de T3, dite sous la carte de l'indicateur.
t3_source_banner <- function(data, ind_col, i18n, metadata = NULL) {
  if (!identical(sub("_norm$", "", ind_col), "indicateur_t3_coupes_rases") ||
      is.null(data)) return(NULL)
  src <- unique(stats::na.omit(as.character(data[[".t3_source"]])))
  noms <- c(sufosat = "SUFOSAT (CC BY-NC 4.0)", nemetonsar = "nemetonsar")
  src <- src[src %in% names(noms)]
  if (!length(src)) return(NULL)
  alerte <- function(cle) htmltools::p(class = "small text-warning mb-1",
                                       i18n$t(cle))
  htmltools::tagList(
    htmltools::p(class = "small text-muted mb-1",
                 sprintf(i18n$t("t3_coupes_source"),
                         paste(noms[src], collapse = ", "))),
    if (!is.null(metadata) && "sufosat" %in% src &&
        project_coupes_source(metadata) == "nemetonsar")
      alerte("t3_a_refaire"),
    if ("nemetonsar" %in% src && .FEUX_PANNE %in% data[[".t3_feux"]])
      alerte("coupes_feux_non_retires"))
}
