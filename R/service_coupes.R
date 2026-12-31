# Source des coupes rases pour T3 et l'ICD (mission 373 b) : SUFOSAT (defaut) ou
# nemetonsar. Une seule a la fois, jamais de bascule silencieuse de l'une a
# l'autre. La carte radar est celle de l'etape " Evenements" (`.evt_radar()`),
# calculee par le premier qui en a besoin et reprise par les suivants.

#' Clear-cut source of a project: "sufosat" (default) or "nemetonsar"
#' @noRd
project_coupes_source <- function(metadata) {
  if (identical(metadata$coupes_source, "nemetonsar")) "nemetonsar" else "sufosat"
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
  dates <- tryCatch(
    .coupes_lire_dates(.coupes_nemetonsar_dates(project_path, parcels)),
    error = function(e) e)
  if (inherits(dates, "error")) {
    return(list(couche = NULL, avis = .erreur_coupes(conditionMessage(dates))))
  }
  debut <- as.integer(substr(.EVT_RADAR_DEBUT, 1, 4))
  list(
    couche = list(dates = dates, window_years = fenetre, reference_year = annee),
    avis = if (annee - fenetre + 1L < debut) .erreur_coupes(sprintf(
      paste0("La carte nemetonsar commence en %d : fen\u00eatre de %d ans non ",
             "couverte / map starts in %d, %d-year window not covered."),
      debut, fenetre, debut, fenetre)))
}

.coupes_args_t3 <- function(args, func_args, couche) {
  if (is.null(couche) || !"nemetonsar_dates" %in% func_args) return(args)
  args$nemetonsar_dates <- couche$dates
  if ("window_years" %in% func_args) args$window_years <- couche$window_years
  args$reference_year <- couche$reference_year
  args
}

# T3 calcule avec une autre source que celle choisie : a refaire. Une source
# inconnue ne vaut que pour SUFOSAT, seul avant ce choix.
.coupes_stale <- function(results, computed, metadata) {
  col <- "indicateur_t3_coupes_rases"
  if (!col %in% computed) return(character(0))
  vue <- unique(stats::na.omit(as.character(results[[".t3_source"]])))
  vue <- setdiff(vue, "aucune")
  choisie <- project_coupes_source(metadata)
  perime <- if (length(vue)) !identical(vue, choisie) else choisie == "nemetonsar"
  if (perime) col else character(0)
}

# Source de T3, dite sous la carte de l'indicateur.
t3_source_banner <- function(data, ind_col, i18n) {
  if (!identical(sub("_norm$", "", ind_col), "indicateur_t3_coupes_rases") ||
      is.null(data)) return(NULL)
  src <- unique(stats::na.omit(as.character(data[[".t3_source"]])))
  noms <- c(sufosat = "SUFOSAT (CC BY-NC 4.0)", nemetonsar = "nemetonsar")
  src <- noms[src[src %in% names(noms)]]
  if (!length(src)) return(NULL)
  htmltools::p(class = "small text-muted mb-1",
               sprintf(i18n$t("icd_coupes_source"), paste(src, collapse = ", ")))
}
