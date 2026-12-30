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
    stop("nemetonsar indisponible : ", ko, call. = FALSE)
  }
  dir <- file.path(events_travail_dir(project_path), "radar")
  tryCatch(.evt_radar(aoi, dir, forcer = FALSE),
           error = function(e) {
             stop("Carte nemetonsar en \u00e9chec : ",
                  .evt_expurger(conditionMessage(e)), call. = FALSE)
           })
  f <- file.path(dir, "dates.tif")
  if (!file.exists(f)) {
    stop("Carte nemetonsar sans dates.tif.", call. = FALSE)
  }
  f
}

# Seconde version de l'ICD, coupes retirees par nemetonsar, pour la seule carte
# " Evenements" : memes images du cache (`ingest = FALSE`), aucune alerte.
.icd_evenements_dir <- function(project_path) {
  file.path(events_travail_dir(project_path), "icd")
}
