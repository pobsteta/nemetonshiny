# reGeneration - module Shiny (spec 027, L4)
#
# Onglet de lecture de vulnerabilite climatique : exposition microclimatique x
# stress hydrique du sol, pour prioriser les interventions de regeneration.
# Pattern golem : mod_regeneration_ui(id) + mod_regeneration_server(id, app_state).
# Aucune logique metier ici - tout passe par service_regeneration (-> nemeton).

# `.fmt_elapsed()` (chrono MM:SS des boutons/notifs async) est desormais partage
# dans R/utils_notif.R avec le rendu unifie `.running_notif_content()`.

# --- Phase en cours du moteur reGeneration (canal fichier, spec 027) ---------
# Le worker future ecrit sa phase dans cache/regeneration/engine_status.json ;
# la session principale le poll (invalidateLater 1000) et rend la phase dans la
# notif bas-droite. Cf. brief engine-phase-status.

# Au-dela de ce silence, la notif dit depuis combien de temps le worker n'a
# plus rien ecrit. La valeur est celle de l'ancienne peremption : ce n'est plus
# le seuil ou l'on OUBLIE la phase, c'est celui ou l'on avoue le silence.
.REGEN_PHASE_SILENCE_S <- 120L

# Lit engine_status.json ; NULL si absent/illisible. Un fichier vieux n'est PLUS
# jete : il l'etait, et la notif retombait alors sur " Moteur en cours... ", un
# libelle qui ne dit rien de ce qui tourne. Or le coeur n'emet qu'UN evenement
# par annee ERA5 (`.rsen_moyenne_categorie()`), et, sur le chemin
# classique (option `nemeton.era5_source = "classique"`), les douze telechargements
# mensuels qui suivent durent plus d'une heure sans un mot : la phase reelle
# etait effacee precisement pendant le plus long moment du run, celui ou
# l'utilisateur se demande si ca tourne encore. On garde la derniere phase
# connue et on datera son silence (cf. `.regen_silence_suffix()`).
# `stale_s` : secondes depuis la derniere ecriture, NA quand le worker n'a pas
# horodate. La protection contre une phase FANTOME d'un run precedent ne tenait
# de toute facon pas a cette peremption : `engine_status.json` est efface au
# lancement et en fin de tache, et le poll est garde par `rv$engine_running`.
.regen_read_phase <- function(project_path, now = Sys.time()) {
  if (is.null(project_path)) return(NULL)
  f <- file.path(project_path, "cache", "regeneration", "engine_status.json")
  if (!file.exists(f)) return(NULL)
  st <- tryCatch(jsonlite::fromJSON(f), error = function(e) NULL)
  if (is.null(st) || is.null(st$phase)) return(NULL)
  st$stale_s <- if (is.null(st$ts)) NA_integer_ else
    max(0L, as.integer(now) - as.integer(st$ts))
  st
}

# Etape en cours de l'acquisition E-OBS (brief 034 sect.2.1), ecrite par le
# worker dans cache/regeneration/eobs/eobs_status.json. NULL si absente ou
# inconnue : l'appelant garde alors son libelle generique.
.regen_read_eobs_step <- function(project_path) {
  if (is.null(project_path)) return(NULL)
  f <- file.path(project_path, "cache", "regeneration", "eobs", "eobs_status.json")
  if (!file.exists(f)) return(NULL)
  tryCatch(jsonlite::fromJSON(f), error = function(e) NULL)
}

.regen_eobs_step_label <- function(i18n, st) {
  if (is.null(st) || is.null(st$phase)) return(NULL)
  switch(st$phase,
    "eobs:cds_request"       = i18n$t("regen_eobs_dl_request"),
    "eobs:cds_download_done" = i18n$t("regen_eobs_dl_done"),
    "eobs:unzip"             = i18n$t("regen_eobs_unzip"),
    "eobs:read"              = i18n$t("regen_eobs_read"),
    "eobs:reduce"            = i18n$t("regen_eobs_reduce"),
    "eobs:complete"          = sprintf(i18n$t("regen_eobs_complete"),
                                       format(st$n_years %||% "?")),
    NULL)
}

# " - dernier signe de vie il y a N min ", ou "" tant que le worker parle.
.regen_silence_suffix <- function(i18n, st) {
  s <- st$stale_s
  if (is.null(s) || is.na(s) || s < .REGEN_PHASE_SILENCE_S) return("")
  sprintf(i18n$t("regen_phase_silence"), as.integer(round(s / 60)))
}

# " base ({i}/{n}) " seulement si l'evenement a fourni l'avancement.
.regen_step_lbl <- function(i18n, key, st) {
  base <- i18n$t(key)
  if (!is.null(st$i) && !is.null(st$n))
    sprintf("%s (%d/%d)", base, as.integer(st$i), as.integer(st$n))
  else base
}

# " base {year} ({i}/{n}) - requetes {mois_i}/{mois_n} ", chaque morceau n'apparaissant
# que si l'evenement l'a fourni. L'annee vient de `regen_expo:era5` ; le mois de
# `regen_expo:era5_mois`, qu'un coeur assez recent emet pendant les douze
# telechargements CDS mensuels d'une annee du chemin classique (le jeu `timeseries`,
# par defaut, n'en fait pas : voir `regen_phase_micro_requetes`) - cf. specs/BRIEF-nemeton-era5-progression-
# mensuelle.md. Sans lui, une annee entiere tient en "(1/1)" pendant plus d'une
# heure : le compteur est exact et n'apprend rien.
.regen_micro_lbl <- function(i18n, key, st) {
  base <- i18n$t(key)
  if (!is.null(st$year)) base <- paste(base, st$year)
  if (!is.null(st$i) && !is.null(st$n))
    base <- sprintf("%s (%d/%d)", base, as.integer(st$i), as.integer(st$n))
  if (!is.null(st$mois_i) && !is.null(st$mois_n))
    base <- paste0(base, sprintf(i18n$t("regen_phase_micro_requetes"),
                                 as.integer(st$mois_i), as.integer(st$mois_n)))
  base <- paste0(base, .regen_cds_suffix(i18n, st))
  base
}

# Duree d'attente lisible : "3 h 40" (>= 1 h, minutes tronquees) ou "12 min".
# NULL/NA/negatif -> "".
.regen_duree_hm <- function(i18n, secondes) {
  if (is.null(secondes) || length(secondes) != 1L || !is.numeric(secondes) ||
      is.na(secondes) || secondes < 0) return("")
  min_tot <- as.integer(floor(secondes / 60))
  if (min_tot < 60L) return(sprintf(i18n$t("regen_cds_duree_min"), min_tot))
  sprintf(i18n$t("regen_cds_duree_hm"), min_tot %/% 60L, min_tot %% 60L)
}

# Suffixe d'attente CDS (evenement `era5_attente`) : " - en file CDS depuis 3 h 40"
# (`accepted`) ou " - en cours au CDS" (`running`). "" sans etat connu.
.regen_cds_suffix <- function(i18n, st) {
  etat <- st$etat_cds
  if (is.null(etat) || length(etat) != 1L || is.na(etat)) return("")
  if (identical(etat, "running")) return(i18n$t("regen_cds_cours"))
  if (identical(etat, "accepted")) {
    d <- .regen_duree_hm(i18n, st$attente_file_s)
    if (nzchar(d)) return(sprintf(i18n$t("regen_cds_file"), d))
  }
  ""
}

# Lit engine.log (JSONL, ecrit en ajout par le worker - spec 035 B3.b). Renvoie
# un data.frame (ts, level, source, message), vide si absent/illisible. Contrairement
# a engine_status.json, ce fichier SURVIT a la mort du worker (OOM) : c'est le seul
# moyen de recuperer les diagnostics quand engine_task$result() est inaccessible.
.regen_read_log <- function(project_path) {
  empty <- data.frame(ts = integer(0), level = character(0),
                      source = character(0), message = character(0),
                      stringsAsFactors = FALSE)
  if (is.null(project_path)) return(empty)
  f <- file.path(project_path, "cache", "regeneration", "engine.log")
  if (!file.exists(f)) return(empty)
  lines <- tryCatch(readLines(f, warn = FALSE), error = function(e) character(0))
  lines <- lines[nzchar(trimws(lines))]
  if (!length(lines)) return(empty)
  rows <- lapply(lines, function(l) tryCatch(jsonlite::fromJSON(l), error = function(e) NULL))
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(empty)
  do.call(rbind, lapply(rows, function(r) data.frame(
    ts = as.integer(r$ts %||% NA_integer_),
    level = as.character(r$level %||% "info"),
    source = as.character(r$source %||% ""),
    message = as.character(r$message %||% ""),
    stringsAsFactors = FALSE)))
}

# Relaie le journal du worker vers la console du processus PRINCIPAL (B3.c) -
# les cli_warn du worker `multisession` n'y arrivent jamais d'eux-memes.
.regen_relay_log <- function(log) {
  if (!is.data.frame(log) || !nrow(log)) return(invisible(NULL))
  for (i in seq_len(nrow(log))) {
    msg <- sprintf("[%s] %s", log$source[i], log$message[i])
    switch(log$level[i],
      "error"   = cli::cli_alert_danger(msg),
      "warning" = cli::cli_alert_warning(msg),
      invisible(NULL))   # `info` : jalons, pas de bruit console
  }
  invisible(NULL)
}

# Mediane + etendue d'un vecteur derive par UGF (spec 035 B4.a). NULL si le
# vecteur est scalaire ou absent : il n'y a alors rien de spatialise a montrer.
.regen_derived_stats <- function(x, digits = 1) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]
  if (length(x) < 2L) return(NULL)
  fmt <- function(v) format(round(v, digits), trim = TRUE, nsmall = digits)
  list(median = fmt(stats::median(x)), min = fmt(min(x)), max = fmt(max(x)), n = length(x))
}

# Entrees actionnables du journal (erreurs + avertissements), formatees " source: message ".
.regen_log_issues <- function(log) {
  if (!is.data.frame(log) || !nrow(log)) return(character(0))
  sel <- log$level %in% c("error", "warning")
  if (!any(sel)) return(character(0))
  unique(sprintf("%s: %s", log$source[sel], log$message[sel]))
}

# Supprime engine_status.json en fin de tache (success/error). Le worker ecrit
# `done` mais ne supprime PAS (course avec le poll) : c'est le module qui nettoie.
# NE TOUCHE PAS a engine.log : il doit survivre au run pour le post-mortem (B3.a).
.regen_cleanup_status <- function(app_state) {
  project_path <- tryCatch(app_state$current_project$path, error = function(e) NULL)
  if (!is.null(project_path))
    unlink(file.path(project_path, "cache", "regeneration", "engine_status.json"))
}

# --- Un seul moteur vivant par projet (mission 043) --------------------------
# Le coeur (nemeton >= 2026.11.38, pas encore tague : tout est sous garde de
# capacite) depose un marqueur JSON `engine_run.json` pendant le run plafonne et
# sait dire s'il vit (`capped_run_alive`) et l'arreter (`stop_memory_capped`).

# Chemin du marqueur de run du moteur d'un projet.
.regen_marker_path <- function(project_path) {
  file.path(project_path, "cache", "regeneration", "engine_run.json")
}

# Resout une fonction exportee du coeur si elle existe, sinon NULL (coeur
# anterieur : comportement actuel, sans erreur). Logique commune aux trois
# moteurs : `.capped_core_fn()` (service_monitoring.R).
.regen_core_fn <- function(nom) .capped_core_fn(nom)

# Le moteur du marqueur vit-il encore ? Liste du marqueur, ou NULL (absent,
# perime, ou coeur sans la fonction). Ne leve jamais. Enveloppe mockable.
.regen_marker_alive <- function(marker) {
  .capped_marker_alive(marker, core_fn = .regen_core_fn)
}

# Arrete le moteur du marqueur. TRUE si quelque chose a ete arrete, sinon FALSE
# (coeur sans la fonction compris). Ne leve jamais. Enveloppe mockable.
.regen_marker_stop <- function(marker) {
  .capped_marker_stop(marker, core_fn = .regen_core_fn)
}

# Arrete le moteur precedent d'un projet s'il vit. TRUE si un moteur vivant a
# ete arrete. `alive`/`arreter` injectables (tests).
.regen_arreter_precedent <- function(project_path, alive = .regen_marker_alive,
                                     arreter = .regen_marker_stop) {
  marker <- .regen_marker_path(project_path)
  if (is.null(alive(marker))) return(FALSE)
  arreter(marker)
  TRUE
}

# Preparation d'un lancement : le moteur encore vivant est arrete et annonce
# AVANT l'effacement d'engine_status.json (le moteur precedent l'ecrit encore
# tant qu'il vit). `notifier` est appele sans argument si un moteur a ete arrete.
.regen_preparer_lancement <- function(project_path, notifier = function() NULL,
                                      precedent = .regen_arreter_precedent) {
  if (isTRUE(precedent(project_path))) notifier()
  unlink(file.path(project_path, "cache", "regeneration", "engine_status.json"))
  invisible(TRUE)
}

# Arret demande de l'exterieur (annulation du pipeline, projet change) : arrete le
# moteur du marqueur. Rend TRUE si l'echec de tache qui suit est VOULU (moteur
# en cours dans ce module) : pas de toast d'echec dans ce cas.
.regen_arret_demande <- function(marker, engine_running,
                                 arreter = .regen_marker_stop) {
  arrete <- if (!is.null(marker) && nzchar(marker)) isTRUE(arreter(marker)) else FALSE
  # Voulu seulement si un moteur de ce module a REELLEMENT ete arrete : sinon un
  # vrai echec ulterieur perdrait son toast.
  isTRUE(engine_running) && arrete
}

# Fin de session : arrete le moteur lance par CETTE session (marqueur memorise
# au lancement). Best-effort, ne leve jamais. TRUE si un arret a ete tente.
.regen_arreter_fin_session <- function(marker, arreter = .regen_marker_stop) {
  if (is.null(marker) || !is.character(marker) || !nzchar(marker[1])) return(FALSE)
  try(arreter(marker[1]), silent = TRUE)
  TRUE
}

# Execute le moteur reGeneration sous PLAFOND memoire (cgroup systemd) quand le
# coeur le permet, sinon repli sur l'appel direct dans ce worker (brief 035
# regen-capped). Appele DANS le worker `future` (nemeton + nemetonshiny charges).
#
# Anti-OOM : le moteur microclimf+BILJOU tournait dans un worker multisession NU,
# dans le scope de l'app - un pic memoire posterieur au run faisait tuer RStudio
# par systemd-oomd (incident 2026-07-15). `nemeton::run_memory_capped()` isole le
# heavy dans un enfant sous cgroup plafonne (comme FORDEAD, spec 008).
#
# Garde de CAPACITE : la version generalisee de run_memory_capped (arguments
# `package=`/`options=`, nemeton >= 0.158.0) sait lancer une fonction INTERNE
# d'un autre package (`run_regeneration_engine` n'est pas exporte). Tant que le
# coeur installe ne l'expose pas, on retombe proprement sur le chemin nu - l'app
# ne casse pas sur un coeur anterieur. Flag `nemetonshiny.regen_capped` (TRUE par
# defaut) : le passer FALSE force le repli (utile en dev quand la lib installee
# est en retard sur la source pkgload, cf. caveat sect.1 du brief).
.regen_run_engine_capped <- function(units, project_path, cfg, app_opts) {
  options(nemeton.app_options = app_opts)
  fn <- utils::getFromNamespace("run_regeneration_engine", "nemetonshiny")
  # Meme reference pour le test de capacite ET l'appel (coherence + mockable).
  rmc <- if (requireNamespace("nemeton", quietly = TRUE)) nemeton::run_memory_capped else NULL
  capped_ok <- isTRUE(getOption("nemetonshiny.regen_capped", TRUE)) &&
    !is.null(rmc) &&
    all(c("package", "options") %in% names(formals(rmc)))
  if (!capped_ok) return(fn(units, project_path, cfg))   # repli : appel direct
  # Log de l'enfant (coeur >= 0.195.0). Garde de capacite propre : un coeur peut
  # savoir plafonner sans savoir journaliser.
  extra <- list()
  if ("log_path" %in% names(formals(rmc))) {
    lp <- .child_log_path(file.path(project_path, "data"), "regeneration")
    if (!is.null(lp)) extra$log_path <- lp
  }
  # Marqueur de run (coeur >= 2026.11.38) : permet d'arreter CE moteur depuis un
  # autre worker, une autre session ou un rechargement. Garde de capacite propre.
  if ("marker_path" %in% names(formals(rmc))) {
    mp <- .regen_marker_path(project_path)
    dir.create(dirname(mp), recursive = TRUE, showWarnings = FALSE)
    extra$marker_path <- mp
  }
  do.call(rmc, c(list(
    fun     = "run_regeneration_engine",
    package = "nemetonshiny",
    args    = list(units = units, project_path = project_path, cfg = cfg),
    options = list(nemeton.app_options = app_opts),
    # memory_max = NULL -> politique coeur (50 % MemTotal depuis nemeton
    # 0.183.0, plancher 4 Go) ; MemorySwapMax=0 deja gere cote
    # coeur. Le progress reste le canal disque (engine_status.json/engine.log),
    # poll 1 s inchange : pas de progress_callback necessaire.
    quiet   = FALSE), extra))
}

# Libelle i18n d'une phase (voir modele 6 phases + etats terminaux du brief).
.regen_phase_label <- function(i18n, st) {
  switch(st$phase %||% "",
    "grille"     = i18n$t("regen_phase_grille"),
    "pai"        = sprintf(i18n$t("regen_phase_pai"),
                           i18n$t(switch(st$source %||% "",
                             "cache" = "regen_phase_pai_cache",   # hit disque : phase eclair
                             "lidar" = "regen_phase_pai_lidar",   # derive du nuage COPC : long
                             "regen_phase_pai_raster"))),         # repli satellite S2/PROSAIL
    "microclimf_moyenne"  = .regen_micro_lbl(i18n, "regen_phase_micro_moy", st),
    "microclimf_canicule" = .regen_micro_lbl(i18n, "regen_phase_micro_can", st),
    # Lot ERA5 (coeur >= 2026.10.6) : compteur global des mois termines, sans
    # annee ni categorie - elles se melangent dans le lot.
    "era5_lot"   = .regen_micro_lbl(i18n, "regen_phase_era5_lot", st),
    "exposition" = i18n$t("regen_phase_exposition"),
    # Reserve utile SoilGrids : " (i/n) " compte les horizons de profondeur.
    "ewm"        = .regen_step_lbl(i18n, "regen_phase_ewm", st),
    "biljou"     = i18n$t("regen_phase_biljou"),
    # Forcage BILJOU : " (i/n) " compte les unites ; ERA5 dit aussi l'annee.
    "biljou_safran" = .regen_step_lbl(i18n, "regen_biljou_safran", st),
    "biljou_era5"   = trimws(paste(.regen_step_lbl(i18n, "regen_biljou_era5", st),
                            if (is.null(st$year)) "" else as.character(st$year))),
    "microclimf_skipped" = sprintf(i18n$t("regen_phase_micro_skip"),
                                   st$reason %||% ""),
    "done"       = "",
    "")
}

# --- Couches composites de la carte reGeneration ----------------------------

# Palette bivariee 3x3 (schema de J. Stevens) : DeltaVPD croit vers la DROITE
# (rose), DeltaTmax vers le HAUT (bleu) ; les deux forts = brun fonce, l'angle le
# plus expose. Indexee comme `classe_bivariee` du coeur :
# classe = (rang_y - 1) * 3 + rang_x.
.REGEN_BIV_PALETTE <- c(
  "1" = "#e8e8e8", "2" = "#e4acac", "3" = "#c85a5a",
  "4" = "#b0d5df", "5" = "#ad9ea5", "6" = "#985356",
  "7" = "#64acbe", "8" = "#627f8c", "9" = "#574249")

# Terciles d'affichage (1/2/3) d'une colonne du resultat, NA conserve. C'est un
# decoupage de LEGENDE, comme le `colorNumeric()` des autres couches - pas un
# classement metier : les valeurs viennent du coeur, intactes.
.regen_tercile <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  n <- sum(!is.na(x))
  if (n == 0L) return(rep(NA_integer_, length(x)))
  as.integer(pmax(1, pmin(3, ceiling(3 * rank(x, na.last = "keep") / n))))
}

# Classe bivariee 1..9 (DeltaTmax en ligne, DeltaVPD en colonne), NA si l'un manque.
.regen_bivariate_class <- function(d_tmax, d_vpd) {
  (.regen_tercile(d_tmax) - 1L) * 3L + .regen_tercile(d_vpd)
}

.regen_map_bivariee <- function(proxy, res, i18n) {
  cls <- .regen_bivariate_class(res$d_tmax, res$d_vpd)
  geo <- tryCatch(sf::st_transform(res, 4326), error = function(e) res)
  fill <- unname(.REGEN_BIV_PALETTE[as.character(cls)])
  fill[is.na(fill)] <- "#cccccc"
  lbl <- sprintf("\u0394T\u00b0max %s \u00b7 \u0394VPD %s",
                 format(signif(suppressWarnings(as.numeric(res$d_tmax)), 3)),
                 format(signif(suppressWarnings(as.numeric(res$d_vpd)), 3)))
  proxy |>
    leaflet::addPolygons(data = geo, group = "UGF", weight = 1, color = "#333",
      layerId = if ("ug_id" %in% names(geo)) geo$ug_id else NULL,
      fillColor = fill, fillOpacity = 0.8, label = lbl) |>
    leaflet::addControl(
      html = as.character(bivariate_legend_html(
        palette = .REGEN_BIV_PALETTE, ncol = 3L,
        axis_x = "\u0394VPD", axis_y = "\u0394T\u00b0max",
        title = i18n$t("regen_map_bivariee"),
        subtitle = i18n$t("regen_map_bivariee_sub"),
        x_range = res$d_vpd, y_range = res$d_tmax)),
      position = "bottomright", layerId = "regen_legend",
      className = "info legend nmt-bivariate-control")
  invisible(TRUE)
}

# Essence de rang 1 par UGF (classement deterministe du coeur). FALSE quand il
# n'y a pas de classement exploitable : l'appelant retombe sur le contour.
.regen_map_meilleure_essence <- function(proxy, res, ranking, i18n) {
  if (!is.data.frame(ranking) || !all(c("ug_id", "rank", "label") %in% names(ranking)) ||
      !"ug_id" %in% names(res)) return(FALSE)
  top <- ranking[!is.na(ranking$rank) & ranking$rank == 1L, , drop = FALSE]
  if (nrow(top) == 0L) return(FALSE)
  idx <- match(as.character(res$ug_id), as.character(top$ug_id))
  essence <- as.character(top$label)[idx]
  score <- suppressWarnings(as.numeric(top$suitability))[idx]
  geo <- tryCatch(sf::st_transform(res, 4326), error = function(e) res)
  niveaux <- sort(unique(stats::na.omit(essence)))
  pal <- leaflet::colorFactor("Set2", domain = niveaux, na.color = "#cccccc")
  lbl <- ifelse(is.na(essence), i18n$t("regen_map_essence_aucune"),
                sprintf("%s (%s/100)", essence, format(round(score))))
  proxy |>
    leaflet::addPolygons(data = geo, group = "UGF", weight = 1, color = "#333",
      layerId = geo$ug_id, fillColor = pal(essence), fillOpacity = 0.75,
      label = lbl) |>
    leaflet::addLegend(pal = pal, values = niveaux, position = "bottomright",
      layerId = "regen_legend", title = i18n$t("regen_map_essence"))
  TRUE
}

#' Selectize render bolding species present on the AOI (BDforet v2)
#'
#' Returns the JS `render` object (as a string, wrap in `I()`) for the target
#' species selectize: any option whose optgroup equals the "present" group label
#' is shown in bold, both in the dropdown and once selected. Lets the user see at
#' a glance where the present species (BDforet v2) end and the adaptation ones
#' begin. `present_label` is the localized optgroup title used as the marker.
#' @noRd
.species_bold_render <- function(present_label) {
  lbl <- gsub("\\", "\\\\", present_label, fixed = TRUE)
  lbl <- gsub('"', '\\"', lbl, fixed = TRUE)
  fn <- paste0(
    "function(item, escape){",
    "var b = item.optgroup === \"", lbl, "\";",
    "var l = escape(item.label);",
    "return '<div>' + (b ? '<strong>' + l + '</strong>' : l) + '</div>';}")
  paste0("{option: ", fn, ", item: ", fn, "}")
}

#' Values spanning the colour scale of a reGeneration map layer
#'
#' The priority index has a fixed 0-100 scale, so that a given value keeps the
#' same colour whatever the species or project. Other layers stay relative to
#' the displayed units.
#'
#' @noRd
.regen_map_scale <- function(col, vals) {
  if (identical(col, "indice_priorite_regen")) c(0, 100) else vals
}

# Aide du " i " de la liste " Essence a tester ", en paragraphes courts.
.regen_species_help <- function(i18n) {
  # Zone defilante propre a cette aide (comme les autres aides longues) : une
  # regle CSS sur `.popover-lg` doublait la barre des aides du radar.
  htmltools::div(style = "max-height: min(450px, calc(45vh - 25px)); overflow-y: auto;", lapply(
    c("usage", "sans", "avec", "carte", "exclu"),
    function(k) {
      key <- paste0("regen_species_aide_", k)
      htmltools::tags$p(class = "mb-2 fw-normal",
        htmltools::tags$strong(i18n$t(paste0(key, "_titre"))), " ", i18n$t(key))
    }))
}

#' Archive a rendered reGeneration PDF into the project's `exports/` directory
#'
#' Mirrors `.archive_action_plan_pdf` (mod_action_plan.R): a single current PDF
#' per project under `<project_path>/exports/<slug>_regeneration.pdf`. Called
#' only on the success path of `output$export_pdf`. Best-effort: a missing path,
#' an unwritable directory or a failed copy is warned but never aborts the
#' browser download.
#'
#' @param rendered_file Path to the freshly rendered PDF handed to the browser.
#' @param project The current project (list with `path` and `metadata$name`).
#' @return Invisibly `TRUE` when a copy was made, `FALSE` otherwise.
#' @noRd
.archive_regeneration_pdf <- function(rendered_file, project) {
  project_path <- tryCatch(project$path, error = function(e) NULL)
  if (is.null(project_path) || !dir.exists(project_path)) return(invisible(FALSE))
  exports_dir <- file.path(project_path, "exports")
  if (!dir.exists(exports_dir)) {
    dir.create(exports_dir, recursive = TRUE, showWarnings = FALSE)
  }
  export_name <- .project_export_slug(project, "nemeton")
  export_file <- file.path(exports_dir, paste0(export_name, "_regeneration.pdf"))
  tryCatch(
    {
      ok <- file.copy(rendered_file, export_file, overwrite = TRUE)
      invisible(isTRUE(ok))
    },
    error = function(e) {
      cli::cli_warn("reG\u00e9n\u00e9ration PDF archive failed: {conditionMessage(e)}")
      invisible(FALSE)
    }
  )
}

#' Shiny-safe input key for a per-UGF comment textarea
#'
#' UGF ids may contain characters invalid in an input id. Maps `ug` to a stable
#' token `regcom_<sanitised>`. `input[[key]]` and `ns(key)` share this token.
#' @noRd
.regen_comment_key <- function(ug) {
  paste0("regcom_", gsub("[^A-Za-z0-9]", "_", as.character(ug)))
}

#' Top-N regeneration species ranking UI block for one UGF (spec 039)
#'
#' Renders the deterministic top-N species (from `nemeton::regen_rank_species`,
#' long data.frame) for a single UGF: each species with its suitability 0-100,
#' translated limiting factor and confidence. Returns `NULL` when the ranking is
#' absent or has no row for that UGF (NA/empty-safe). `ug` is the UGF id string.
#' @noRd
.regen_species_ranking_ui <- function(rank_df, ug, i18n, tmin = NULL) {
  if (is.null(rank_df) || !is.data.frame(rank_df) ||
      !all(c("ug_id", "rank", "label", "suitability") %in% names(rank_df))) {
    return(NULL)
  }
  sub <- rank_df[as.character(rank_df$ug_id) == as.character(ug), , drop = FALSE]
  if (nrow(sub) == 0L) return(NULL)
  sub <- sub[order(sub$rank), , drop = FALSE]
  lf_label <- function(lf) .regen_lf_label(lf, i18n)
  conf_label <- function(cf) {
    cf <- as.character(cf)
    key <- switch(cf,
      eleve = "regen_conf_eleve", moyen = "regen_conf_moyen",
      faible = "regen_conf_faible", NA_character_)
    if (is.na(key)) cf else i18n$t(key)
  }
  # Froid de la station (hiver decennal) + essences ecartees pour le froid.
  n_froid <- .regen_n_exclus_froid(rank_df, ug)
  froid <- if (!is.null(tmin) || n_froid > 0L) {
    htmltools::div(class = "small text-muted mb-1",
      if (!is.null(tmin)) htmltools::span(class = "me-3",
        sprintf(i18n$t("regen_tmin_decennale"),
                .regen_fmt_tmin(tmin, i18n$language))),
      if (n_froid > 0L) htmltools::span(
        sprintf(i18n$t("regen_froid_ecartees"), n_froid)))
  }
  # Ligne `rank = NA` : aucune essence ne tient le froid (`froid_hiver`) ou pas de
  # donnee ; jamais de "NA/100".
  sans_rang <- is.na(sub$rank)
  tout_froid <- any(sans_rang & as.character(sub$limiting_factor) %in% "froid_hiver")
  sub <- sub[!sans_rang, , drop = FALSE]
  htmltools::div(class = "mt-1 mb-3",
    htmltools::tags$strong(class = "small", i18n$t("regen_species_ranking_title")),
    froid,
    if (tout_froid && nrow(sub) == 0L) htmltools::div(class = "small text-warning",
      i18n$t("regen_froid_tout_exclu")),
    htmltools::tags$ol(class = "mb-0 ps-3 small",
      lapply(seq_len(nrow(sub)), function(i) {
        s <- sub[i, , drop = FALSE]
        htmltools::tags$li(
          htmltools::tags$span(class = "fw-semibold", as.character(s$label)),
          sprintf(" \u2014 %d/100", round(as.numeric(s$suitability))),
          if (!is.na(s$limiting_factor)) htmltools::tags$span(class = "text-muted",
            sprintf(" \u00b7 %s : %s", i18n$t("regen_species_limiting"),
                    lf_label(s$limiting_factor))),
          if (!is.na(s$confidence)) htmltools::tags$span(class = "text-muted",
            sprintf(" \u00b7 %s", conf_label(s$confidence))))
      })))
}

#' reGeneration tab UI
#' @param id Module id.
#' @noRd
mod_regeneration_ui <- function(id) {
  ns <- shiny::NS(id)
  opts <- get_app_options()
  i18n <- get_i18n(opts$language %||% "fr")

  # Label + " i " d'information. Pattern UNIQUE de l'app : `info_popover()`,
  # celui des titres de l'onglet Synthese (icone bleue `circle-info` + popover
  # au clic). Ne pas reintroduire d'icone d'information ad hoc ici.
  label_tt <- function(label, tooltip) {
    htmltools::tagList(label, " ",
      info_popover(tooltip, placement = "right"))
  }

  # Variante pour les entrees du radio " Couche affichee " : le contenu decrit la
  # variable puis rappelle la lecture de l'echelle de couleurs, commune aux 4
  # couches (degrade continu borne aux min/max des UG affichees).
  # `info_popover_in_label()` et non `info_popover()` : le " i " vit DANS le
  # <label> d'un radio, ou un clic selectionnerait aussi la couche (cf. son
  # roxygen). Ici la consequence est chere : la vue " precipitations "
  # declenche un telechargement E-OBS de ~4,3 Go.
  layer_tt <- function(label, tooltip, scale_key = "regen_map_legend_scale") {
    htmltools::tagList(label, " ",
      info_popover_in_label(
        htmltools::tagList(
          htmltools::tags$div(tooltip),
          htmltools::tags$div(class = "mt-1 fst-italic",
                              i18n$t(scale_key))),
        placement = "left"))
  }

  bslib::layout_sidebar(
    fillable = TRUE,
    sidebar = bslib::sidebar(
      id = ns("sidebar"), width = 360, open = TRUE,

      htmltools::tags$p(class = "text-muted small", i18n$t("regen_intro")),

      # Verrou instantane cote client (brief 035 verrou-boutons, retour UX) :
      # des qu'un bouton `.regen-calc-btn` est clique, TOUS passent `disabled`
      # sans attendre l'aller-retour serveur - supprime la fenetre ou les autres
      # boutons paraissent encore cliquables. Le serveur reste l'autorite :
      # l'observer de verrou re-active (ou maintient grise) selon l'etat reel.
      # `setTimeout(0)` : laisser l'evenement de clic courant enregistrer son
      # input Shiny AVANT de desactiver. Idempotent (garde `__regenCalcLock`).
      htmltools::tags$script(htmltools::HTML(paste0(
        "(function(){",
        "if(window.__regenCalcLock)return;window.__regenCalcLock=true;",
        "document.addEventListener('click',function(e){",
        "var h=e.target.closest('.regen-calc-btn');",
        "if(!h||h.disabled)return;",
        "setTimeout(function(){",
        "document.querySelectorAll('.regen-calc-btn').forEach(function(b){b.disabled=true;});",
        "},0);},false);})();"))),

      # --- Annees de reference - placees en tete -------------------------
      # Le bloc annee moyenne / caniculaire + le bouton Auto (E-OBS) + l'indice
      # E-OBS precedent le moteur : l'utilisateur choisit d'abord les millesimes
      # de reference, puis lance le moteur microclimf qui les consomme.
      htmltools::tags$strong(i18n$t("regen_years_section")),
      shiny::fluidRow(
        shiny::column(6, shiny::numericInput(ns("year_moyenne"),
          i18n$t("regen_year_moyenne"), value = 2018, min = 1990, max = 2100, step = 1)),
        shiny::column(6, shiny::numericInput(ns("year_canicule"),
          i18n$t("regen_year_canicule"), value = 2022, min = 1990, max = 2100, step = 1))
      ),
      bslib::tooltip(
        bslib::input_task_button(ns("auto_years"), i18n$t("regen_year_auto"),
          icon = bsicons::bs_icon("magic"),
          label_busy = i18n$t("regen_busy_generic"),
          type = "outline-secondary", class = "btn-sm mb-2 regen-calc-btn"),
        i18n$t("regen_year_auto_tip"), placement = "right"),
      shiny::uiOutput(ns("eobs_status")),
      htmltools::tags$hr(class = "my-2"),

      # --- Moteur microclimf reel (opt-in, couteux) ----------------------
      # Lance le vrai run microclimf (LiDAR HD + ERA5) via nemeton, en async.
      # Desactive tant que les prerequis (grille LiDAR HD + identifiants CDS)
      # ne sont pas reunis ; le statut est affiche sous le bouton.
      htmltools::tags$small(class = "text-muted d-block mb-1", i18n$t("regen_engine_section")),
      bslib::tooltip(
        bslib::input_task_button(ns("run_engine"), i18n$t("regen_engine_run"),
          icon = bsicons::bs_icon("cpu"),
          label_busy = i18n$t("regen_busy_generic"),
          type = "outline-primary", class = "btn-sm w-100 regen-calc-btn"),
        i18n$t("regen_engine_tip"), placement = "right"),
      shiny::uiOutput(ns("engine_status")),
      # Journal du moteur (spec 035 B3.e) : replie par defaut, alimente par
      # engine.log. Seul support durable des diagnostics du worker.
      shiny::uiOutput(ns("engine_log")),
      htmltools::tags$hr(class = "my-2"),

      # --- Moteur " risque de gel tardif " (R7, meteoland) ---------------
      # Opt-in, couteux (interpolation Tmin journaliere SAFRAN->MNT) -> worker +
      # cache. Grise si meteoland (Suggests) est absent, avec explication.
      htmltools::tags$small(class = "text-muted d-block mb-1", i18n$t("regen_frost_section")),
      if (regen_meteoland_available()) {
        bslib::tooltip(
          bslib::input_task_button(ns("run_frost"), i18n$t("regen_frost_run"),
            icon = bsicons::bs_icon("snow"),
            label_busy = i18n$t("regen_busy_generic"),
            type = "outline-primary", class = "btn-sm w-100 regen-calc-btn"),
          i18n$t("regen_frost_tip"), placement = "right")
      } else {
        htmltools::tagList(
          htmltools::tagAppendAttributes(
            bslib::input_task_button(ns("run_frost"), i18n$t("regen_frost_run"),
              icon = bsicons::bs_icon("snow"),
              type = "outline-secondary", class = "btn-sm w-100"),
            disabled = NA),
          htmltools::tags$small(class = "text-muted d-block mt-1",
            i18n$t("regen_frost_unavailable")))
      },
      # Bilan persistant du dernier calcul gel (retour UX) : surtout le cas
      # " aucun jour de gel tardif ", sinon un run reussi sans gel semble n'avoir
      # rien produit. Alimente par l'observer de fin de frost_task.
      shiny::uiOutput(ns("frost_status")),
      htmltools::tags$hr(class = "my-2"),

      # --- Peuplement ----------------------------------------------------
      htmltools::tags$strong(i18n$t("regen_stand_section")),
      shiny::radioButtons(ns("forest_type"),
        label_tt(i18n$t("regen_forest_type"), i18n$t("regen_forest_type_tip")),
        choices = stats::setNames(c("feuillu", "resineux"),
          c(i18n$t("regen_forest_feuillu"), i18n$t("regen_forest_resineux"))),
        selected = "feuillu", inline = TRUE),
      # --- Calibrages deplaces vers " Sources & parametres " -------------
      # La phenologie (debourrement / chute des feuilles), les deux overrides
      # experts (`lai_max`, `ewm`), la profondeur d'integration SoilGrids, le
      # forcage meteo et la resolution microclimat ont quitte ce sidebar pour
      # l'onglet " Sources & parametres " de la modale des reglages, ou ils sont
      # persistes par projet - meme mouvement que les seuils du Suivi sanitaire
      # (v0.126.2). Ils y gagnent surtout de ne plus etre a portee de clic : un
      # `lai_max` saisi par reflexe annule un PAI LiDAR calcule en 57 min, sans
      # aucun signal. Le type de peuplement, l'essence a tester et le mode de run
      # restent ici : eux se changent d'un essai a l'autre.
      #
      # L'" Essence a tester " vit a droite de la carte (sous " Couche affichee ")
      # car elle met a jour la choroplethe en direct ; le " Buffer contexte
      # regional " vit dans l'onglet carte " Contexte regional (E-OBS) ".
      shiny::uiOutput(ns("params_recap")),

      # La case " Bilan hydrique seul (rapide) " est retiree : l'analyse est
      # toujours complete (bilan hydrique + microclimat). L'option reste dans
      # le service (`cfg$hydric_only`), pour un appel programmatique.
      shiny::actionButton(ns("run"), i18n$t("regen_run"),
        class = "btn-primary w-100 regen-calc-btn", icon = bsicons::bs_icon("play-fill")),

      # Provenance de la donnee canopee effectivement utilisee (spec 033 D5) :
      # LiDAR HD (PAI structural) ou repli satellite S2/PROSAIL (NDP 0). Lu
      # depuis nemeton::detect_ndp() ; ne s'affiche que si une canopee est utilisee.
      shiny::uiOutput(ns("canopy_provenance")),
      # Valeurs reellement utilisees par le moteur (spec 035 B4.a) : mediane +
      # etendue du lai_max et de la reserve utile par UGF, ou badge " force ".
      # Les exports ont migre dans le sidebar droit de Carte+Tableau, sous le
      # panneau " Affiner la reGeneration avec l'IA ".
      shiny::uiOutput(ns("derived_stats"))
    ),

    # --- Resultats -------------------------------------------------------
    # Onglets en tete du panneau, comme le Plan d'actions : soulignes, avec
    # icone, et le bandeau d'etat passe en `header` (sous les onglets) au lieu
    # de les repousser vers le bas.
    bslib::navset_card_underline(
      header = shiny::uiOutput(ns("status")),
      bslib::nav_panel(
        i18n$t("regen_map_table_view"),
        icon = bsicons::bs_icon("map"),
        # Pattern " Plan d'actions " : Carte (colonne gauche, pleine hauteur) et,
        # dans la colonne droite, Tableau des UGF (moitie haute) + Fiches parcelles
        # (moitie basse) empiles. Un clic carte selectionne l'UGF (surlignage + ligne
        # de table), la table pilote la carte en retour (croise, multi-selection).
        # Sidebar DROITE : panneau IA repliable " Affiner la reGeneration avec l'IA "
        # (pattern " Affiner " du Plan d'actions) - conseil narratif (P2) en surcouche
        # du classement deterministe top-3 (P1).
        bslib::layout_sidebar(
          fillable = FALSE,
          sidebar = bslib::sidebar(
            position = "right", open = "always", width = 340,
            htmltools::tags$div(
              class = "card",
              htmltools::tags$div(
                # Accent IA : ce panneau est un espace de dialogue avec le
                # modele, pas un succes (`bg-success`). Meme jeton que le
                # bouton de la Synthese et que le panneau du Plan d'actions.
                class = "card-header bg-ia py-2",
                style = "cursor: pointer;",
                `data-bs-toggle` = "collapse",
                `data-bs-target` = paste0("#", ns("regen_ai_collapse")),
                `aria-expanded` = "true",
                `aria-controls` = ns("regen_ai_collapse"),
                htmltools::div(
                  class = "d-flex align-items-center justify-content-between",
                  htmltools::div(class = "d-flex align-items-center",
                    bsicons::bs_icon("stars", class = "me-2"),
                    i18n$t("regen_ai_panel_title")),
                  bsicons::bs_icon("chevron-down", class = "collapse-icon"))),
              htmltools::tags$div(
                id = ns("regen_ai_collapse"), class = "collapse show",
                htmltools::tags$div(
                  class = "card-body",
                  htmltools::tags$p(class = "small text-muted",
                    i18n$t("regen_ai_panel_help")),
                  # Conseil(s) affiche(s) en haut (facon historique de chat).
                  shiny::uiOutput(ns("regen_ai_advice")),
                  # Portee : memes possibilites que " Affiner le plan avec l'IA ".
                  shiny::radioButtons(ns("regen_ai_scope"),
                    i18n$t("regen_ai_scope"),
                    choices = stats::setNames(
                      c("all", "selected"),
                      c(i18n$t("regen_ai_scope_all"), i18n$t("regen_ai_scope_sel"))),
                    selected = "all", inline = TRUE),
                  shiny::checkboxInput(ns("regen_ai_replace"),
                    i18n$t("regen_ai_replace"), value = TRUE),
                  # Zone de texte libre + exemple en placeholder.
                  shiny::textAreaInput(ns("regen_ai_input"), label = NULL,
                    placeholder = i18n$t("regen_ai_placeholder"),
                    rows = 3, width = "100%", resize = "vertical"),
                  htmltools::div(class = "d-flex gap-2 mt-2",
                    shiny::actionButton(ns("regen_ai_clear"),
                      i18n$t("regen_ai_clear"),
                      icon = shiny::icon("broom"),
                      class = "btn-sm btn-outline-secondary flex-fill"),
                    shiny::actionButton(ns("regen_ai_send"),
                      i18n$t("regen_ai_send"),
                      icon = shiny::icon("paper-plane"),
                      class = "btn-sm btn-primary flex-fill"))))),
            # --- Exports (sous le panneau IA) : dans le bloc " Tableau des
            # actions " du Plan d'actions, meme en-tete vert repliable et meme
            # sous-titre " Exports " en h6. Memes boutons/toasts que le Plan
            # d'actions ; Envoyer vers Terrain / Enregistrer en base = toast
            # bas-droite au clic (onclick) + gel via .regen-calc-btn.
            action_table_card(
              ns("regen_actions_collapse"),
              i18n$t("action_plan_actions_title"),
              card_class = "card mt-3",
              htmltools::tags$h6(class = "mt-1",
                                 i18n$t("action_plan_section_exports")),
              htmltools::tagAppendAttributes(
                shiny::actionButton(ns("export_terrain"), i18n$t("regen_export_terrain"),
                  icon = shiny::icon("crosshairs"),
                  class = "btn-outline-success btn-sm w-100 mb-2 regen-calc-btn"),
                onclick = sprintf("nemetonShowDownloadToast(%s);",
                  jsonlite::toJSON(i18n$t("send_to_field_busy"), auto_unbox = TRUE))),
              htmltools::tagAppendAttributes(
                shiny::downloadButton(ns("export_gpkg"), i18n$t("regen_download_gpkg"),
                  icon = shiny::icon("database"),
                  class = "btn-outline-success btn-sm w-100 mb-2"),
                onclick = sprintf("nemetonShowDownloadToast(%s);",
                  jsonlite::toJSON(i18n$t("regen_export_gpkg_busy"), auto_unbox = TRUE))),
              htmltools::tagAppendAttributes(
                shiny::downloadButton(ns("export_pdf"), i18n$t("regen_download_pdf"),
                  icon = shiny::icon("file-pdf"),
                  class = "btn-outline-success btn-sm w-100 mb-2"),
                onclick = sprintf("nemetonShowDownloadToast(%s);",
                  jsonlite::toJSON(i18n$t("regen_export_pdf_busy"), auto_unbox = TRUE))),
              htmltools::tags$hr(class = "my-2"),
              htmltools::tagAppendAttributes(
                shiny::actionButton(ns("persist_db"), i18n$t("save_to_db_button"),
                  icon = bsicons::bs_icon("database"),
                  class = "btn-outline-secondary btn-sm w-100 regen-calc-btn"),
                onclick = sprintf("nemetonShowDownloadToast(%s);",
                  jsonlite::toJSON(i18n$t("save_to_db_busy"), auto_unbox = TRUE))))
          ),
        bslib::layout_columns(
          col_widths = c(6, 6), fillable = FALSE,
          # --- Carte (colonne gauche) ------------------------------------------
          # Sidebar DROITE dediee : le radio " Couche affichee " vit a droite de la
          # carte ; les fonds OSM/Satellite/UGF restent dans le controle natif
          # Leaflet (coin carte).
          bslib::card(
            full_screen = TRUE,
            bslib::card_header(i18n$t("regen_map_card_title")),
            bslib::card_body(
              class = "p-0",
              bslib::layout_sidebar(
                fillable = TRUE,
                sidebar = bslib::sidebar(
                  position = "right", open = "always", width = 240,
                  htmltools::tags$strong(i18n$t("regen_map_layer")),
                  # Chaque couche porte un " i " qui explique la variable
                  # cartographiee et comment lire sa legende.
                  shiny::radioButtons(ns("map_layer"), NULL,
                    choiceValues = c("indice_priorite_regen", "sensibilite", "njstress",
                                     "d_tmax", "r7_gel_days", "bivariee", "meilleure_essence"),
                    choiceNames = list(
                      layer_tt(i18n$t("regen_map_priorite"), i18n$t("regen_map_priorite_info"),
                        "regen_map_legend_fixe"),
                      layer_tt(i18n$t("regen_map_sensibilite"), i18n$t("regen_map_sensibilite_info")),
                      layer_tt(i18n$t("regen_map_njstress"), i18n$t("regen_map_njstress_info")),
                      layer_tt(i18n$t("regen_map_dtmax"), i18n$t("regen_map_dtmax_info")),
                      layer_tt(i18n$t("regen_map_gel"), i18n$t("regen_map_gel_info")),
                      layer_tt(i18n$t("regen_map_bivariee"), i18n$t("regen_map_bivariee_info")),
                      layer_tt(i18n$t("regen_map_essence"), i18n$t("regen_map_essence_info"))),
                    selected = "indice_priorite_regen"),
                  # Essence a tester : re-priorise la choroplethe en direct (sans
                  # relancer l'analyse). N'affecte QUE la couche " Indice de
                  # priorite " - masquee pour les autres couches (conditionalPanel).
                  shiny::conditionalPanel(
                    condition = "input.map_layer == 'indice_priorite_regen'", ns = ns,
                    htmltools::tags$hr(class = "my-2"),
                    # Les essences du MEME GROUPE que les peuplements en place (BDforet v2, optgroup en
                    # tete) sont affichees EN GRAS pour distinguer d'emblee la
                    # frontiere avec les essences d'adaptation. Le render selectize
                    # met en gras toute option dont l'optgroup == libelle de ce groupe.
                    shiny::selectizeInput(ns("species"),
                      # " i " dans un <label> : sans in_label, le clic ouvrirait
                      # aussi la liste, par-dessus l'aide.
                      htmltools::tagList(i18n$t("regen_species_target"), " ",
                        info_popover_in_label(.regen_species_help(i18n),
                                              placement = "bottom")),
                      choices = stats::setNames("", i18n$t("regen_species_generic")),
                      options = list(render = I(.species_bold_render(
                        i18n$t("regen_species_group_present"))))))
                ),
                leaflet::leafletOutput(ns("map"), height = "70vh")
              )
            )
          ),
          # --- Colonne droite : Tableau (60 %) + Fiches (40 %) --------------------
          # Pile verticale calee sur la hauteur de la carte (70vh). Chaque carte
          # fait defiler son contenu (min-height:0 requis pour qu'un enfant flex
          # puisse retrecir sous son contenu). Le tableau prend 60 % : a 50 %,
          # ses 5 lignes et sa pagination (sous le tableau, comme le Plan
          # d'actions) ne tenaient pas sans defiler.
          htmltools::div(
            style = htmltools::css(display = "flex", `flex-direction` = "column",
              height = "70vh", gap = "0.5rem"),
            bslib::card(
              full_screen = TRUE,
              style = "flex:3 1 0; min-height:0;",
              bslib::card_header(
                htmltools::div(
                  class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
                  htmltools::tags$span(i18n$t("regen_table_title")),
                  # La case " Masquer les UG mal couvertes " est retiree : toutes
                  # les UG sont affichees, et la colonne " Couverture (%) " dit
                  # sur quelle part de sa surface chacune a ete modelisee.
                  htmltools::div(
                    class = "d-flex align-items-center gap-3",
                    shiny::actionButton(ns("clear_selection"),
                      i18n$t("regen_clear_selection"),
                      icon = shiny::icon("eraser"),
                      class = "btn-outline-secondary btn-sm")))),
              bslib::card_body(
                class = "overflow-auto",
                DT::dataTableOutput(ns("table")))
            ),
            bslib::card(
              full_screen = TRUE,
              style = "flex:2 1 0; min-height:0;",
              bslib::card_header(i18n$t("regen_selected_sheets")),
              bslib::card_body(
                class = "overflow-auto",
                shiny::uiOutput(ns("parcel_sheet")))
            )
          )
        )
        )
      ),
      # Contexte climatique estival sur un cercle autour du projet (spec 063) :
      # quatre sous-onglets E-OBS / CHELSA / SAFRAN / nuages annuels.
      .regen_climat_ui(ns, i18n)
    )
  )
}

#' reGeneration tab server
#' @param id Module id.
#' @param app_state reactiveValues carrying `current_project` (whose
#'   `indicators_sf` holds the UGF units).
#' @noRd
mod_regeneration_server <- function(id, app_state) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    i18n <- get_i18n(get_app_options()$language %||% "fr")

    # ----- Calibrages lus dans les metadonnees du projet ---------------------
    # Phenologie, overrides experts, profondeur SoilGrids, forcage et resolution
    # sont regles dans " Sources & parametres ". Un enregistrement la-bas
    # recharge `app_state$current_project`, donc ce reactive s'invalide et le
    # prochain run part avec les nouvelles valeurs.
    regen_params_r <- shiny::reactive({
      project_regen_params(app_state$current_project$metadata)
    })

    # Rappel des valeurs en vigueur. Les deux overrides s'affichent " derive "
    # quand ils sont vides : c'est leur etat normal, et le confondre avec un
    # zero ferait mal lire toutes les cartes qui en dependent.
    output$params_recap <- shiny::renderUI({
      rp <- regen_params_r()
      ovr <- function(x) if (is.na(x)) i18n$t("regen_param_derived") else format(x)
      forcage <- if (identical(rp$forcing, "era5")) {
        i18n$t("regen_forcing_era5")
      } else i18n$t("regen_forcing_safran")
      htmltools::div(
        class = "small text-muted border rounded p-2 mb-2",
        htmltools::div(
          class = "fw-semibold mb-1",
          bsicons::bs_icon("sliders", class = "me-1"),
          i18n$t("regen_params_section")),
        htmltools::tags$div(sprintf(
          "%s %s \u00b7 %s %s",
          i18n$t("regen_budburst"), format(rp$budburst),
          i18n$t("regen_leaf_fall"), format(rp$leaf_fall))),
        htmltools::tags$div(sprintf(
          "%s : %s \u00b7 %s : %s",
          i18n$t("regen_lai_max"), ovr(rp$lai_max),
          i18n$t("regen_ewm"), ovr(rp$ewm))),
        htmltools::tags$div(sprintf(
          "%s \u00b7 %s m", forcage, rp$resolution)),
        htmltools::tags$div(class = "fst-italic mt-1",
                            i18n$t("regen_params_where"))
      )
    })

    # Verrou projet (serveur multi-utilisateurs) : chaque action mutante est
    # gardee par `deny_if_readonly(app_state, i18n)` (helper partage, R/service_lock.R)
    # qui refuse l'action et previent l'utilisateur quand le projet est ouvert en
    # lecture seule (verrou d'autrui, ou anonyme).

    rv <- shiny::reactiveValues(
      result = NULL, years = NULL, warnings = character(0),
      running = FALSE, eobs = NULL, lai_source = NA_character_,
      engine_log = NULL,
      # Valeurs derivees par le moteur (spec 035 B4.a) : rendent visible la
      # spatialisation du lai_max et de la reserve utile.
      lai_max = NULL, ewm = NULL, ewm_source = NA_character_,
      # Incremente a chaque clic sur un bouton de calcul : force l'observer de
      # verrou a re-synchroniser l'etat des boutons (verrou instantane cote client).
      click_tick = 0L,
      # Chrono des boutons async (spec 027 feedback) : instant de depart, remis
      # a NULL a la fin de la tache. NULL = pas de run en cours.
      engine_running = FALSE, eobs_running = FALSE,
      engine_start = NULL, eobs_start = NULL,
      # Chrono du telechargement des precipitations E-OBS (~4,3 Go, cache partage) : notif
      # persistante " engrenage + MM:SS " tant que la tache tourne.
      eobs_rr_running = FALSE, eobs_rr_start = NULL,
      # Idem pour la Tdeg moyenne (tg) - requise par le diagramme ombrothermique.
      eobs_tg_running = FALSE, eobs_tg_start = NULL,
      # Serie au dernier point clique sur la carte de contexte (4 graphes E-OBS).
      click_series = NULL,
      # Chrono du moteur " risque de gel tardif " (R7, meteoland).
      frost_running = FALSE, frost_start = NULL,
      # Bilan persistant du dernier calcul gel (status none/detected/skipped/error
      # + stats) affiche sous le bouton " Risque de gel " - retour UX.
      frost_summary = NULL,
      # Restauration differee a l'entree dans l'onglet reGeneration (et non a
      # l'ouverture du projet) : un changement de projet/UGF pose ce drapeau ;
      # l'observer de restauration ne le consomme (toast + relecture cache) que
      # lorsque l'onglet reGeneration est actif.
      regen_needs_restore = FALSE
    )

    # UGF units of the current project (EPSG:2154), with the same geometry
    # fallback chain as mod_monitoring_pixel_map : indicators_sf -> UGF ->
    # parcelles. Sans ce repli, un projet Reconfort/monitoring qui n'a pas
    # (encore) calcule les 31 indicateurs n'a pas d'indicators_sf, et l'onglet
    # tombait sur le message trompeur " besoin d'un projet ".
    units_sf <- shiny::reactive({
      project <- app_state$current_project
      if (is.null(project)) return(NULL)
      to_2154 <- function(x) tryCatch(sf::st_transform(x, 2154), error = function(e) x)

      sfx <- project$indicators_sf
      if (inherits(sfx, "sf") && nrow(sfx) > 0L) return(to_2154(sfx))

      ugf <- tryCatch(if (has_ug_data(project)) ug_build_sf(project) else NULL,
                      error = function(e) NULL)
      if (inherits(ugf, "sf") && nrow(ugf) > 0L) return(to_2154(ugf))

      parc <- project$parcels
      if (inherits(parc, "sf") && nrow(parc) > 0L) return(to_2154(parc))
      NULL
    })

    # --- Restauration a l'ouverture d'un projet (spec 035 B2) ----------------
    # Sans ca, rouvrir un projet deja analyse affichait les contours d'UGF nus :
    # `rv$result` n'etait ecrit que par " Lancer l'analyse " ou par la fin du
    # moteur. Ici on RELIT le cache disque via `restore_regeneration()`.
    #
    # NE PAS appeler `run_regeneration()` ici. Son etape R3
    # (`indicateur_r3_secheresse(dem = )`) re-derive la topographie depuis la
    # mosaique MNT LiDAR : 132 s mesurees sur un projet de 30 UGF, contre 0,3 s
    # pour tout le reste. Shiny etant mono-thread, cet appel synchrone gelait
    # TOUTE la session a l'ouverture - y compris l'onglet Selection.
    #
    # Declenche sur (projet, unites) : le projet est pose avant les geometries,
    # donc un observateur sur le seul `current_project` verrait `units_sf()` NULL
    # et n'aurait aucune occasion de reessayer.
    # (A) Observateur DONNEES - tout onglet. Un changement de projet (ou d'UGF)
    # purge le resultat precedent (sinon le choroplethe d'un projet resterait a
    # l'ecran, et mod_synthesis lirait une reGeneration perimee) et pose le
    # drapeau " a restaurer ". AUCUN toast, AUCUNE relecture ici : la
    # restauration est differee a l'entree dans l'onglet reGeneration (obs. B).
    shiny::observeEvent(list(app_state$current_project, units_sf()), {
      rv$result <- NULL
      rv$lai_source <- NA_character_
      app_state$regeneration_result <- NULL
      rv$regen_needs_restore <- TRUE
    }, ignoreNULL = FALSE)

    # (B) Observateur RESTAURATION - uniquement quand l'onglet reGeneration est
    # actif. C'est ici - et pas a l'ouverture du projet - que le toast " en bas "
    # s'affiche et que le cache disque est relu. Declenche par l'activation de
    # l'onglet OU par un nouveau drapeau (changement de projet/UGF pendant qu'on
    # est deja sur l'onglet). Le drapeau est consomme (une seule tentative) pour
    # ne pas re-toaster a chaque aller-retour d'onglet.
    shiny::observeEvent(list(app_state$active_main_tab, rv$regen_needs_restore), {
      if (!identical(app_state$active_main_tab, "regeneration")) return()
      if (!isTRUE(rv$regen_needs_restore)) return()
      project_path <- tryCatch(app_state$current_project$path, error = function(e) NULL)
      if (is.null(project_path)) return()
      units <- units_sf()
      if (is.null(units)) return()

      rv$regen_needs_restore <- FALSE   # consommer : une seule tentative

      pc <- load_regeneration_precomputed(project_path)
      # Ne restaurer que si une sortie de MOTEUR existe : `dem` / `eobs_*` seuls
      # ne produisent aucun indice, et une restauration a vide n'affiche rien.
      if (is.null(pc$biljou) && is.null(pc$sensibilite)) return()

      # Retour visuel " en bas " (parite Suivi sanitaire) : la restauration +
      # le rendu des cartes prennent un temps perceptible. On peint le toast
      # MAINTENANT, puis on differe le travail synchrone d'un tick (`later`) pour
      # qu'il s'affiche AVANT le calcul - sinon show + remove tomberaient dans le
      # meme flush Shiny (invisibles).
      nid <- session$ns("regen_restore_notif")
      shiny::showNotification(i18n$t("regen_restore_loading"), id = nid,
                              duration = NULL, type = "message")
      .later_sur(function() {
        res <- tryCatch(restore_regeneration(units, precomputed = pc),
                        error = function(e) NULL)
        if (!is.null(res)) {
          # Froid d'hiver deja calcule (cache disque) : relu, jamais recalcule.
          res$units <- .regen_tmin_from_cache(res$units, project_path)
          rv$result <- res$units
          # Une tache froid a ete ignoree pendant un changement de projet : ce
          # projet-ci n'a pas sa valeur en cache, on la (re)lance.
          if (isTRUE(shiny::isolate(rv$tmin_retry))) {
            rv$tmin_retry <- FALSE
            .lancer_tmin(res$units)
          }
          # Restaurer n'est pas analyser : ni avertissements, ni annees detectees.
          rv$warnings <- character(0)
          rv$canopy_source <- regen_canopy_provenance(res$units)
          # mod_synthesis lit app_state$regeneration_result pour la perspective
          # IA : sans cette ligne, la synthese d'un projet rouvert ignore la
          # reGeneration.
          app_state$regeneration_result <- res$units
        }
        try(shiny::removeNotification(nid, session = session), silent = TRUE)
      }, delay = 0.05)
    }, ignoreNULL = FALSE)

    # Populate the optional target-species selector from the core
    # (nemeton::regen_species_choices). Reactif a l'AOI : les essences
    # du meme groupe que les peuplements en place (code BD Foret joint aux UGF,
    # classe via map_tfv_to_species_class) en tete, puis les essences d'adaptation.
    shiny::observe({
      units <- tryCatch(units_sf(), error = function(e) NULL)
      # Le code BD Foret n'est joint QUE pour la liste : l'ajouter a `units_sf()`
      # changerait les cles des etapes deja calculees.
      units <- regen_units_bdforet(units, app_state$current_project$path)
      df <- regeneration_species_choices(units = units, lang = i18n$language)
      generic_lbl <- i18n$t("regen_species_generic")
      if (is.null(df) || !is.data.frame(df) || !all(c("code", "label") %in% names(df))) {
        shiny::updateSelectizeInput(session, "species",
          choices = stats::setNames("", generic_lbl))
        return()
      }
      named <- function(sub) stats::setNames(sub$code, sub$label)
      choices <- list()
      choices[[generic_lbl]] <- ""   # option generique (toutes essences) en tete
      if ("groupe" %in% names(df)) {
        present <- df[df$groupe == "present", , drop = FALSE]
        others  <- df[df$groupe != "present", , drop = FALSE]
        if (nrow(present)) choices[[i18n$t("regen_species_group_present")]] <- named(present)
        if (nrow(others))  choices[[i18n$t("regen_species_group_adaptation")]] <- named(others)
      } else {
        choices[[i18n$t("regen_species_group_adaptation")]] <- named(df)
      }
      shiny::updateSelectizeInput(session, "species", choices = choices,
                                  selected = shiny::isolate(input$species) %||% "")
    })

    # Auto-detect the average / heatwave years from E-OBS for this AOI.
    # Async : l'acquisition E-OBS (CDS) est deleguee a un worker future (cf.
    # eobs_task) ; le resultat met a jour les deux champs Annee.
    # ORCHESTRATION - corps extrait (detection E-OBS des annees moyenne /
    # canicule). Premiere etape reGeneration de la chaine : c'est elle qui
    # fixe les annees que le gel et le moteur consommeront ensuite.
    # Cles d'etape des lancements en cours (list(cle, pp)) : calculees au
    # lancement, ecrites au succes seulement (cf. utils_etape_a_jour_regen.R).
    cle_annees_run <- shiny::reactiveVal(NULL)
    cle_gel_run <- shiny::reactiveVal(NULL)
    cle_moteur_run <- shiny::reactiveVal(NULL)

    .lancer_eobs_annees <- function() {
      if (deny_if_busy()) return()
      units <- units_sf()
      if (is.null(units)) {
        # Le bouton passe " busy " des le clic : le remettre pret sur ce retour
        # anticipe, sinon il reste grise.
        bslib::update_task_button("auto_years", state = "ready")
        shiny::showNotification(i18n$t("regen_need_project"), type = "warning")
        return()
      }
      project_path <- tryCatch(app_state$current_project$path, error = function(e) NULL)
      # Etape d'un run precedent : sans ce menage, elle s'afficherait au depart.
      if (!is.null(project_path)) {
        unlink(file.path(project_path, "cache", "regeneration", "eobs", "eobs_status.json"))
      }
      # Cle de l'etape (cf. utils_etape_a_jour_regen.R), posee au succes
      # seulement ; effacee ICI, au lancement, pour qu'un echec ou une annulation
      # ne laisse pas l'etape " a jour " sur un resultat partiel. Posee aussi par
      # le bouton : l'aval voit ainsi que les annees ont ete recalculees.
      if (!is.null(project_path)) {
        .etape_effacer_cle(.regen_etape_cache_dir(project_path), "regen_annees")
        # La cle est calculee APRES le run (le fichier E-OBS `tx` a pu etre
        # telecharge pendant : une cle d'avant le run ne le verrait pas et
        # relancerait l'etape une fois de trop).
        cle_annees_run(list(aoi = units, pp = project_path))
      }
      rv$eobs_running <- TRUE
      rv$eobs_start <- Sys.time()
      # Notif persistante en bas a droite (retiree en fin de tache) - le run
      # E-OBS (CDS) peut durer plusieurs minutes.
      shiny::showNotification(i18n$t("regen_auto_running"), type = "message",
                              duration = NULL, id = session$ns("eobs_notif"))
      eobs_task$invoke(units, project_path, .dev_pkg_path, get_app_options())
      invisible(TRUE)
    }

    shiny::observeEvent(input$auto_years, .lancer_eobs_annees())

    # Requete du lancement enchaine pour l'etape " regen_annees ".
    eobs_pipeline_req <- shiny::reactiveVal(NULL)

    shiny::observeEvent(eobs_task$status(), {
      st <- eobs_task$status()
      if (identical(st, "success")) {
        rv$eobs_running <- FALSE
        rv$eobs_start <- NULL
        shiny::removeNotification(session$ns("eobs_notif"))
        yrs <- tryCatch(eobs_task$result(), error = function(e) NULL)
        run <- shiny::isolate(cle_annees_run())
        if (!is.null(run) && !is.null(yrs) && !is.null(yrs$year_moyenne)) {
          # Les annees vont avec la cle : l'etape sautee doit les rendre a l'aval.
          .etape_ecrire_cle(.regen_etape_cache_dir(run$pp), "regen_annees",
                            .cle_etape_regen_annees(run$aoi, run$pp),
                            extra = list(moyenne = yrs$year_moyenne,
                                         canicule = yrs$year_canicule))
        }
        cle_annees_run(NULL)
        if (!is.null(yrs) && !is.null(yrs$year_moyenne)) {
          shiny::updateNumericInput(session, "year_moyenne", value = yrs$year_moyenne)
          shiny::updateNumericInput(session, "year_canicule", value = yrs$year_canicule)
          rv$eobs <- yrs
          shiny::showNotification(
            sprintf(i18n$t("regen_auto_done"), yrs$year_moyenne, yrs$year_canicule),
            type = "message", duration = 6)
        } else {
          shiny::showNotification(i18n$t("regen_auto_none"), type = "warning", duration = 6)
        }
      } else if (identical(st, "error")) {
        cle_annees_run(NULL)
        rv$eobs_running <- FALSE
        rv$eobs_start <- NULL
        shiny::removeNotification(session$ns("eobs_notif"))
        shiny::showNotification(i18n$t("regen_auto_none"), type = "warning", duration = 6)
      }
    })

    # Statut/chrono sous le bouton Auto (E-OBS) - tick chaque seconde tant que
    # la detection tourne (spec 027 feedback). Le sablier " en cours " vit
    # desormais ici (retire de eobs_index_display pour ne pas doubler).
    output$eobs_status <- shiny::renderUI({
      if (isTRUE(rv$eobs_running)) {
        shiny::invalidateLater(1000)
        # Etape rapportee par le worker (telechargement CDS, decompression,
        # lecture, reduction...) ; libelle generique tant qu'il n'a rien ecrit.
        etape <- .regen_eobs_step_label(i18n, .regen_read_eobs_step(
          tryCatch(app_state$current_project$path, error = function(e) NULL)))
        return(htmltools::div(class = "small text-info mt-1",
          bsicons::bs_icon("gear-fill", class = "me-1"),
          etape %||% i18n$t("regen_auto_running_short"),
          htmltools::tags$span(class = "ms-1 font-monospace",
                               .fmt_elapsed(rv$eobs_start))))
      }
      # Detection terminee : confirmation persistante sous le bouton (le toast
      # regen_auto_done ne dure que 6 s). Rappelle les millesimes retenus.
      if (is.null(rv$eobs)) return(NULL)
      htmltools::div(class = "small text-success mt-1",
        bsicons::bs_icon("check-circle", class = "me-1"),
        sprintf(i18n$t("regen_auto_done"),
                rv$eobs$year_moyenne %||% "?", rv$eobs$year_canicule %||% "?"))
    })

    # --- Run --------------------------------------------------------------
    shiny::observeEvent(input$run, {
      if (deny_if_busy()) return()
      if (deny_if_readonly(app_state, i18n)) return()
      units <- units_sf()
      if (is.null(units)) {
        shiny::showNotification(i18n$t("regen_need_project"), type = "warning")
        return()
      }
      rv$running <- TRUE
      project_path <- tryCatch(app_state$current_project$path, error = function(e) NULL)
      # NA/NULL numeric inputs -> NULL (let the core auto-detect / default).
      na_null <- function(x) if (is.null(x) || (length(x) == 1 && is.na(x))) NULL else x
      cfg <- list(
        year_moyenne = na_null(input$year_moyenne),
        year_canicule = na_null(input$year_canicule),
        forest_type = input$forest_type %||% "feuillu",
        lai_max = na_null(regen_params_r()$lai_max),
        species = if (nzchar(input$species %||% "")) input$species else NULL,
        hydric_only = FALSE
      )

      # ASYNCHRONE : run_regeneration() tenait la boucle Shiny plus de 2 min
      # (R3 sur MNT LiDAR, 132 s mesures) et gelait TOUTES les sessions.
      .lancer_analyse(units, project_path, cfg, mode = "manuel")
    })

    # Lance l'analyse dans un worker. `mode` : "manuel" (bouton) ou
    # "post_moteur" (relance rapide apres microclimf, qui cumule les
    # avertissements du moteur). Le projet lanceur est memorise : un resultat
    # arrive apres un changement de projet n'est pas applique a l'autre.
    .lancer_analyse <- function(units, project_path, cfg, mode = "manuel",
                                eng_warns = character(0)) {
      rv$running <- TRUE
      rv$analysis_mode <- mode
      rv$analysis_eng_warns <- eng_warns
      rv$analysis_pid <- shiny::isolate(app_state$project_id %||% app_state$current_project$id)
      shiny::showNotification(i18n$t("regen_running"), id = session$ns("analysis_notif"),
                              type = "message", duration = NULL)
      analysis_task$invoke(units, project_path, cfg, .dev_pkg_path, get_app_options())
    }

    # --- Essence a tester : mise a jour LIVE de la choroplethe ----------------
    # L'essence n'alimente que la derniere etape (indice de priorite). Sur un
    # resultat deja analyse, on re-priorise en place - sans rejouer l'analyse
    # complete (donc sans R3/topographie LiDAR) - pour que la carte reflete
    # aussitot l'essence choisie. `ignoreInit` : ne pas reagir au peuplement du
    # selecteur. On s'efface pendant un run / le moteur (qui appliquent deja
    # l'essence eux-memes).
    shiny::observeEvent(input$species, {
      if (is.null(rv$result)) return()
      if (isTRUE(rv$running) || isTRUE(rv$engine_running)) return()
      updated <- regen_reprioritize(rv$result, input$species)
      rv$result <- updated
      app_state$regeneration_result <- updated
    }, ignoreInit = TRUE)

    # --- Moteur microclimf reel (option B, async) -------------------------
    # Provenance identique a la session principale pour recharger le namespace
    # dans le worker future (cf. mod_home compute_task). Le run est lourd
    # (LiDAR HD + ERA5 + microclimf) : il tourne dans un process separe, ne
    # renvoie qu'un sf, et la sortie est cachee (sensibilite.gpkg) pour etre
    # consommee en fast-path par run_regeneration au run suivant.
    .dev_pkg_path <- tryCatch(
      if (isTRUE(pkgload::is_dev_package("nemetonshiny")))
        find.package("nemetonshiny") else NULL,
      error = function(e) NULL)

    # Analyse reGeneration (run_regeneration) en worker : cf. .lancer_analyse().
    analysis_task <- shiny::ExtendedTask$new(
      function(units, project_path, cfg, dev_path, app_opts) {
        # Tests : execution dans le processus (doublures visibles), toujours
        # derriere une promesse - meme sequence d'etats que le worker.
        if (isTRUE(getOption("nemetonshiny.analyse_inline"))) {
          return(promises::promise(function(resolve, reject) {
            .later_sur(function() {
              tryCatch(resolve(run_regeneration(
                units, cfg = cfg,
                precomputed = load_regeneration_precomputed(project_path))),
                error = function(e) reject(e))
            })
          }))
        }
        if (requireNamespace("future", quietly = TRUE)) {
          plan_classes <- class(future::plan())
          if (!any(c("multisession", "multicore", "cluster") %in% plan_classes)) {
            .ensure_async_plan()
          }
        }
        promises::future_promise({
          on.exit(utils::getFromNamespace(".release_worker_memory", "nemetonshiny")(), add = TRUE)
          if (!is.null(dev_path) && requireNamespace("pkgload", quietly = TRUE)) {
            pkgload::load_all(dev_path, quiet = TRUE)
          } else {
            loadNamespace("nemetonshiny")
          }
          options(nemeton.app_options = app_opts)
          pre <- utils::getFromNamespace("load_regeneration_precomputed", "nemetonshiny")(project_path)
          utils::getFromNamespace("run_regeneration", "nemetonshiny")(
            units, cfg = cfg, precomputed = pre)
        }, seed = TRUE)
      })

    shiny::observeEvent(analysis_task$status(), {
      st <- analysis_task$status()
      if (!st %in% c("success", "error")) return()
      rv$running <- FALSE
      shiny::removeNotification(session$ns("analysis_notif"))
      mode <- rv$analysis_mode %||% "manuel"
      eng_warns <- rv$analysis_eng_warns %||% character(0)
      courant <- shiny::isolate(app_state$project_id %||% app_state$current_project$id)
      if (!identical(courant, rv$analysis_pid)) return()   # autre projet ouvert
      if (identical(st, "error")) {
        err <- tryCatch(analysis_task$result(), error = function(e) conditionMessage(e))
        shiny::showNotification(sprintf("%s: %s", i18n$t("error"), err), type = "error")
        return()
      }
      res <- tryCatch(analysis_task$result(), error = function(e) NULL)
      if (is.null(res)) return()
      # Reporter R7 (gel) du resultat precedent (brief 035 sect.8) : run_regeneration()
      # ne produit pas r7_gel_days (pas de tmin en entree) et ecrasait sechement
      # rv$result, vidant la couche gel des qu'on relancait l'analyse apres R7.
      # `.regen_attach_r7` reattache par ug_id (no-op si aucun R7 anterieur).
      carried <- .regen_attach_r7(res$units, shiny::isolate(rv$result))
      # Idem pour le froid d'hiver (tmin_decennale), relu du cache valide par
      # position d'UGF (un ug_id redessine ne reprend pas l'ancienne valeur).
      carried <- .regen_tmin_from_cache(carried,
        tryCatch(app_state$current_project$path, error = function(e) NULL))
      rv$result <- carried
      rv$years <- res$years
      # Publier le resultat pour l'export PDF (section reGeneration de mod_synthesis).
      app_state$regeneration_result <- carried
      # Froid d'hiver de la station : tache de fond (~15 min au premier passage),
      # seulement si le cache projet n'a pas deja la valeur. Le classement des
      # essences reste celui d'aujourd'hui tant qu'elle n'est pas la.
      .lancer_tmin(carried)
      if (identical(mode, "post_moteur")) {
        # B3.b - CUMULER les diagnostics du moteur avec ceux du re-run.
        rv$warnings <- unique(c(res$warnings %||% character(0), eng_warns))
        return()
      }
      rv$warnings <- res$warnings %||% character(0)
      # Provenance canopee lue sur le resultat (repli satellite / LiDAR HD).
      rv$canopy_source <- regen_canopy_provenance(res$units)
      nw <- length(rv$warnings)
      if (nw > 0L) {
        shiny::showNotification(sprintf(i18n$t("regen_run_done_warn"), nw),
                                type = "warning", duration = 8)
      } else {
        shiny::showNotification(i18n$t("regen_run_done"), type = "message", duration = 5)
      }
    })

    engine_task <- shiny::ExtendedTask$new(
      function(units, project_path, cfg, dev_path, app_opts) {
        if (requireNamespace("future", quietly = TRUE)) {
          plan_classes <- class(future::plan())
          if (!any(c("multisession", "multicore", "cluster") %in% plan_classes)) {
            .ensure_async_plan()
          }
        }
        promises::future_promise({
          # spec 008 sect.4 - le worker (superviseur) est PERSISTANT : lui rendre sa
          # memoire. Avec le chemin cape, le heavy vit dans un ENFANT cgroup ; ce
          # worker ne fait que bloquer dessus (peu de RAM).
          on.exit(utils::getFromNamespace(".release_worker_memory", "nemetonshiny")(), add = TRUE)
          if (!is.null(dev_path) && requireNamespace("pkgload", quietly = TRUE)) {
            pkgload::load_all(dev_path, quiet = TRUE)
          } else {
            loadNamespace("nemetonshiny")
          }
          utils::getFromNamespace(".regen_run_engine_capped", "nemetonshiny")(units, project_path, cfg, app_opts)
        }, seed = TRUE)
      })

    # Auto E-OBS async : l'acquisition E-OBS (CDS, meme cle qu'ERA5) peut etre
    # lente / mise en file -> worker future, ne renvoie que la paire d'annees.
    eobs_task <- shiny::ExtendedTask$new(
      function(units, project_path, dev_path, app_opts) {
        if (requireNamespace("future", quietly = TRUE)) {
          plan_classes <- class(future::plan())
          if (!any(c("multisession", "multicore", "cluster") %in% plan_classes)) {
            .ensure_async_plan()
          }
        }
        promises::future_promise({
          # spec 008 sect.4 - le worker est PERSISTANT : lui rendre sa memoire.
          on.exit(utils::getFromNamespace(".release_worker_memory", "nemetonshiny")(), add = TRUE)
          if (!is.null(dev_path) && requireNamespace("pkgload", quietly = TRUE)) {
            pkgload::load_all(dev_path, quiet = TRUE)
          } else {
            loadNamespace("nemetonshiny")
          }
          options(nemeton.app_options = app_opts)
          fn <- utils::getFromNamespace("run_regeneration_detect_years", "nemetonshiny")
          fn(units, project_path)
        }, seed = TRUE)
      })

    # Acquisition opt-in de la serie precipitations E-OBS (~4,3 Go la premiere fois, cache partage, CDS). Jamais
    # declenchee par un rendu : uniquement sur clic explicite, dans un worker.
    eobs_rr_task <- shiny::ExtendedTask$new(
      function(units, project_path, dev_path, app_opts) {
        if (requireNamespace("future", quietly = TRUE)) {
          plan_classes <- class(future::plan())
          if (!any(c("multisession", "multicore", "cluster") %in% plan_classes)) {
            .ensure_async_plan()
          }
        }
        promises::future_promise({
          # spec 008 sect.4 - le worker est PERSISTANT : lui rendre sa memoire.
          on.exit(utils::getFromNamespace(".release_worker_memory", "nemetonshiny")(), add = TRUE)
          if (!is.null(dev_path) && requireNamespace("pkgload", quietly = TRUE)) {
            pkgload::load_all(dev_path, quiet = TRUE)
          } else {
            loadNamespace("nemetonshiny")
          }
          options(nemeton.app_options = app_opts)
          fn <- utils::getFromNamespace("regen_fetch_eobs_rr", "nemetonshiny")
          fn(units, project_path)
        }, seed = TRUE)
      })

    # Acquisition de la Tdeg moyenne (tg) pour le diagramme ombrothermique - meme
    # patron que rr (opt-in, worker future, ~4,3 Go, cache .nc).
    eobs_tg_task <- shiny::ExtendedTask$new(
      function(units, project_path, dev_path, app_opts) {
        if (requireNamespace("future", quietly = TRUE)) {
          plan_classes <- class(future::plan())
          if (!any(c("multisession", "multicore", "cluster") %in% plan_classes)) {
            .ensure_async_plan()
          }
        }
        promises::future_promise({
          on.exit(utils::getFromNamespace(".release_worker_memory", "nemetonshiny")(), add = TRUE)
          if (!is.null(dev_path) && requireNamespace("pkgload", quietly = TRUE)) {
            pkgload::load_all(dev_path, quiet = TRUE)
          } else {
            loadNamespace("nemetonshiny")
          }
          options(nemeton.app_options = app_opts)
          fn <- utils::getFromNamespace("regen_fetch_eobs_tg", "nemetonshiny")
          fn(units, project_path)
        }, seed = TRUE)
      })

    # Moteur " risque de gel tardif " (R7, meteoland). Opt-in, worker future,
    # sortie cachee (tmin_*.tif) : interpolation Tmin journaliere -> indicateur R7.
    frost_task <- shiny::ExtendedTask$new(
      function(units, project_path, cfg, dev_path, app_opts) {
        # Tests : en processus (doublures visibles), meme sequence d'etats.
        if (isTRUE(getOption("nemetonshiny.analyse_inline"))) {
          return(promises::promise(function(resolve, reject) {
            .later_sur(function() {
              tryCatch(resolve(run_regeneration_frost(units, project_path, cfg)),
                       error = function(e) reject(e))
            })
          }))
        }
        if (requireNamespace("future", quietly = TRUE)) {
          plan_classes <- class(future::plan())
          if (!any(c("multisession", "multicore", "cluster") %in% plan_classes)) {
            .ensure_async_plan()
          }
        }
        promises::future_promise({
          # spec 008 sect.4 - le worker est PERSISTANT : lui rendre sa memoire.
          on.exit(utils::getFromNamespace(".release_worker_memory", "nemetonshiny")(), add = TRUE)
          if (!is.null(dev_path) && requireNamespace("pkgload", quietly = TRUE)) {
            pkgload::load_all(dev_path, quiet = TRUE)
          } else {
            loadNamespace("nemetonshiny")
          }
          options(nemeton.app_options = app_opts)
          fn <- utils::getFromNamespace("run_regeneration_frost", "nemetonshiny")
          fn(units, project_path, cfg)
        }, seed = TRUE)
      })

    # Froid d'hiver de la station (minimum decennal E-OBS TN, coeur >= 2026.11.32) :
    # ~15 min au premier passage (fichier KNMI mis en cache machine par le coeur),
    # donc worker future, resultat cache dans le projet (tmin_decennale.csv).
    tmin_task <- shiny::ExtendedTask$new(
      function(units, project_path, dev_path, app_opts) {
        # Tests : execution dans le processus (doublures visibles), derriere une
        # promesse - meme sequence d'etats que le worker.
        if (isTRUE(getOption("nemetonshiny.tmin_inline"))) {
          return(promises::promise(function(resolve, reject) {
            .later_sur(function() {
              tryCatch(resolve(run_regeneration_tmin(units, project_path)),
                       error = function(e) reject(e))
            })
          }))
        }
        if (requireNamespace("future", quietly = TRUE)) {
          plan_classes <- class(future::plan())
          if (!any(c("multisession", "multicore", "cluster") %in% plan_classes)) {
            .ensure_async_plan()
          }
        }
        promises::future_promise({
          on.exit(utils::getFromNamespace(".release_worker_memory", "nemetonshiny")(), add = TRUE)
          if (!is.null(dev_path) && requireNamespace("pkgload", quietly = TRUE)) {
            pkgload::load_all(dev_path, quiet = TRUE)
          } else {
            loadNamespace("nemetonshiny")
          }
          options(nemeton.app_options = app_opts)
          fn <- utils::getFromNamespace("run_regeneration_tmin", "nemetonshiny")
          fn(units, project_path)
        }, seed = TRUE)
      })

    # Lance le calcul du froid d'hiver s'il manque (jamais synchrone). Le projet
    # lanceur est memorise : un resultat arrive apres un changement de projet
    # n'est pas applique a l'autre.
    .lancer_tmin <- function(units) {
      if (!inherits(units, "sf") || nrow(units) == 0L) return(invisible(FALSE))
      if (.regen_tmin_essaye(units)) return(invisible(FALSE))
      if (project_is_readonly(app_state)) return(invisible(FALSE))
      # Tests de l'analyse (execution dans le processus) : ne jamais atteindre le
      # reseau E-OBS ; seul `nemetonshiny.tmin_inline` (doublure) l'autorise.
      if (isTRUE(getOption("nemetonshiny.analyse_inline")) &&
          !isTRUE(getOption("nemetonshiny.tmin_inline"))) return(invisible(FALSE))
      if (identical(tmin_task$status(), "running")) return(invisible(FALSE))
      project_path <- tryCatch(app_state$current_project$path, error = function(e) NULL)
      rv$tmin_pid <- shiny::isolate(app_state$project_id %||% app_state$current_project$id)
      rv$tmin_start <- Sys.time()
      shiny::showNotification(i18n$t("regen_tmin_running"),
        id = session$ns("tmin_notif"), type = "message", duration = NULL)
      tmin_task$invoke(units, project_path, .dev_pkg_path, get_app_options())
      invisible(TRUE)
    }

    shiny::observeEvent(tmin_task$status(), {
      st <- tmin_task$status()
      if (!st %in% c("success", "error")) return()
      shiny::removeNotification(session$ns("tmin_notif"))
      if (!.est_projet_courant(app_state, rv$tmin_pid)) {
        # Autre projet ouvert pendant la tache : son resultat est sur SON disque
        # (cache), on ne l'injecte pas ici. Le projet courant, lui, ne doit pas
        # rester prive du froid : a sa restauration la tache est relancee si son
        # cache n'a pas la valeur.
        rv$tmin_retry <- TRUE
        return()
      }
      res <- if (identical(st, "success")) {
        tryCatch(tmin_task$result(), error = function(e) NULL)
      }
      if (is.null(res) || !res$status %in% c("calculated", "cached")) {
        # E-OBS indisponible / echec : classement inchange, jamais une erreur.
        shiny::showNotification(i18n$t("regen_tmin_skipped"), type = "warning", duration = 10)
        return()
      }
      cur <- shiny::isolate(rv$result)
      if (is.null(cur)) return()
      updated <- .regen_attach_tmin(cur, res$units)
      rv$result <- updated
      app_state$regeneration_result <- updated
      shiny::showNotification(i18n$t("regen_tmin_done"), type = "message", duration = 6)
    })

    # Contexte climatique (spec 063) : cartes et nuages, au clic seulement.
    climat_task <- .regen_climat_task()

    # Lier chaque input_task_button a sa tache : bslib desactive le bouton +
    # affiche le spinner tant que la tache tourne, puis le reactive (succes OU
    # erreur). Empeche les runs concurrents (reecriture sensibilite/biljou.gpkg).
    # `bind_task_button()` prend l'id local au module (sans ns()).
    bslib::bind_task_button(engine_task, "run_engine")
    bslib::bind_task_button(eobs_task, "auto_years")
    bslib::bind_task_button(eobs_rr_task, "fetch_eobs_rr")
    bslib::bind_task_button(eobs_tg_task, "fetch_eobs_tg")
    bslib::bind_task_button(frost_task, "run_frost")
    bslib::bind_task_button(climat_task, "climat_calculer")

    # --- Verrou d'exclusion mutuelle des calculs (brief 035 verrou-boutons) ---
    # Chaque task button ne connait que SA tache (bind_task_button) : rien
    # n'empeche de lancer un 2e calcul lourd pendant qu'un 1er tourne (workers
    # future concurrents sur les memes rasters/RAM/cache/regeneration). `busy()`
    # est vrai des qu'une tache UTILISATEUR tourne. Le contexte climatique en fait
    # partie : il n'est plus lance qu'au clic (spec 063, E-OBS = 8 Go).
    busy <- shiny::reactive({
      any(vapply(
        list(engine_task, eobs_task, eobs_rr_task, eobs_tg_task, frost_task, analysis_task,
             climat_task),
        function(t) identical(t$status(), "running"),
        logical(1)))
    })
    # Le froid d'hiver (tmin_task) ne bloque que le LANCEMENT d'un autre calcul
    # lourd : il ne grise pas les gestes legers (export terrain, sauvegarde DB).
    # Fonction simple (pas un reactive) : elle relit `busy` a chaque appel.
    busy_lourd <- function() {
      isTRUE(busy()) || identical(tmin_task$status(), "running")
    }

    # Grisage client : task buttons via update_task_button (le binding bslib
    # ignore la cle `disabled`), actionButton classiques via updateActionButton.
    TASK_BTNS   <- c("run_engine", "auto_years", "fetch_eobs_rr", "fetch_eobs_tg", "run_frost",
                     "climat_calculer")
    # `export_terrain` porte `.regen-calc-btn` (le verrou client le grise au clic)
    # mais n'est ni un task button ni un moteur : il DOIT figurer ici, sinon
    # l'observer d'autorite ne le re-active jamais et il reste grise a vie.
    ACTION_BTNS <- c("run", "recompute_pai", "persist_db", "export_terrain", "climat_recalculer")
    # Gestes legers : grises par un calcul en cours, pas par le froid d'hiver.
    ACTION_BTNS_LEGERS <- c("persist_db", "export_terrain")
    # meteoland absent -> run_frost est rendu desactive : ne jamais le repasser
    # " ready " (sinon l'observer l'activerait alors qu'il ne doit pas l'etre).
    frost_ok <- regen_meteoland_available()

    # Grisage instantane cote client (JS delegue, cf. UI) : au clic, TOUS les
    # boutons de calcul passent `disabled` sans attendre l'aller-retour serveur.
    # Cet observer est la source d'autorite qui RE-active - des que le verrou
    # retombe. Il depend de `rv$click_tick` pour se re-executer APRES chaque clic,
    # y compris un clic qui n'a rien lance (pas de projet, prerequis KO,
    # lecture seule...) : sans ca, le grisage client resterait colle.
    shiny::observe({
      rv$click_tick                                   # dependance : re-sync post-clic
      locked <- isTRUE(busy()) || isTRUE(rv$running)
      locked_lourd <- locked || isTRUE(busy_lourd())
      for (btn in TASK_BTNS) {
        if (identical(btn, "run_frost") && !frost_ok) next
        bslib::update_task_button(btn, state = if (locked_lourd) "busy" else "ready")
      }
      for (btn in ACTION_BTNS) {
        shiny::updateActionButton(session, btn,
          disabled = if (btn %in% ACTION_BTNS_LEGERS) locked else locked_lourd)
      }
    })

    # Bump du compteur au moindre clic sur un bouton de calcul : force l'observer
    # ci-dessus a recalculer l'etat d'autorite (re-active ce que le JS a grise si
    # le clic n'a finalement lance aucun calcul).
    shiny::observeEvent(
      list(input$run_engine, input$run_frost, input$auto_years,
           input$fetch_eobs_rr, input$fetch_eobs_tg, input$run,
           input$recompute_pai, input$persist_db, input$export_terrain,
           input$climat_calculer, input$climat_recalculer), {
        rv$click_tick <- (rv$click_tick %||% 0L) + 1L
      }, ignoreInit = TRUE)

    # Garde serveur (la partie robuste) : le grisage client est contournable
    # (double-clic rapide, race websocket, page rechargee avec un etat perime).
    # En tete de chaque observeEvent de declencheur. Ne remet PAS le task button
    # " ready " : le laisser grise est coherent avec le verrou ; l'observer
    # ci-dessus le reactive quand busy() repasse FALSE (fin de la tache active).
    deny_if_busy <- function() {
      if (!isTRUE(busy_lourd())) return(FALSE)
      shiny::showNotification(i18n$t("regen_busy_already"), type = "warning", duration = 5)
      TRUE
    }

    # Contexte climatique (spec 063) : sidebar, cartes, nuages. Renvoie l'etat
    # par source, lu par le clic sur une maille (graphes spec 036).
    climat_pipeline_req <- shiny::reactiveVal(NULL)  # etape " regen_climat "
    climat <- .regen_climat_server(input, output, session, i18n, app_state,
                                   units_sf, climat_task, deny_if_busy, .dev_pkg_path,
                                   pipeline_req = climat_pipeline_req)

    # ORCHESTRATION - telechargement E-OBS des precipitations (~4,3 Go la premiere fois, cache partage, CDS).
    .lancer_eobs_rr <- function() {
      if (deny_if_busy()) return()
      if (deny_if_readonly(app_state, i18n)) {
        bslib::update_task_button("fetch_eobs_rr", state = "ready")
        return()
      }
      units <- units_sf()
      project_path <- tryCatch(app_state$current_project$path, error = function(e) NULL)
      if (is.null(units) || is.null(project_path)) {
        bslib::update_task_button("fetch_eobs_rr", state = "ready")
        shiny::showNotification(i18n$t("regen_need_project"), type = "warning")
        return()
      }
      # Notif persistante " engrenage qui tourne + chrono MM:SS " (cadre unifie
      # partage avec les moteurs) : le telechargement (~4,3 Go la premiere fois, cache partage, CDS) dure
      # plusieurs minutes. Retiree en fin de tache par l'observer de statut.
      rv$eobs_rr_running <- TRUE
      rv$eobs_rr_start <- Sys.time()
      shiny::showNotification(
        .running_notif_content(i18n$t("regen_eobs_rr_running"), rv$eobs_rr_start),
        id = session$ns("eobs_rr_notif"), type = "message", duration = NULL)
      eobs_rr_task$invoke(units, project_path, .dev_pkg_path, get_app_options())
      invisible(TRUE)
    }

    shiny::observeEvent(input$fetch_eobs_rr, .lancer_eobs_rr())

    # Tick 1 s : rafraichit le chrono de la notif de telechargement `rr` (meme id
    # -> Shiny remplace le contenu en place) tant que la tache tourne.
    shiny::observe({
      if (!isTRUE(rv$eobs_rr_running)) return()
      shiny::invalidateLater(1000)
      shiny::showNotification(
        .running_notif_content(i18n$t("regen_eobs_rr_running"),
                               shiny::isolate(rv$eobs_rr_start)),
        id = session$ns("eobs_rr_notif"), type = "message", duration = NULL)
    })

    shiny::observeEvent(eobs_rr_task$status(), {
      st <- eobs_rr_task$status()
      if (identical(st, "success") || identical(st, "error")) {
        rv$eobs_rr_running <- FALSE
        rv$eobs_rr_start <- NULL
        shiny::removeNotification(session$ns("eobs_rr_notif"))
      }
      if (identical(st, "success")) {
        # La valeur rendue (TRUE/FALSE) fixe le resultat, pas le seul `success`.
        val <- tryCatch(eobs_rr_task$result(), error = function(e) FALSE)
        if (isTRUE(val)) {
          shiny::showNotification(i18n$t("regen_eobs_rr_done"), type = "message", duration = 6)
        } else {
          why <- .regen_eobs_step_status("success", val)$detail
          shiny::showNotification(
            paste(c(i18n$t("regen_eobs_rr_failed"), why), collapse = " \u2014 "),
            type = "warning", duration = 10)
        }
      } else if (identical(st, "error")) {
        err <- tryCatch(eobs_rr_task$result(), error = function(e) conditionMessage(e))
        shiny::showNotification(
          sprintf("%s: %s", i18n$t("error"), .strip_ansi(as.character(err))),
          type = "error", duration = 10)
      }
    })

    # --- Acquisition Tdeg moyenne (tg) pour le diagramme ombrothermique --------
    # ORCHESTRATION - telechargement E-OBS de la temperature moyenne (~4,3 Go la premiere fois, cache partage, CDS).
    .lancer_eobs_tg <- function() {
      if (deny_if_busy()) return()
      if (deny_if_readonly(app_state, i18n)) {
        bslib::update_task_button("fetch_eobs_tg", state = "ready")
        return()
      }
      units <- units_sf()
      project_path <- tryCatch(app_state$current_project$path, error = function(e) NULL)
      if (is.null(units) || is.null(project_path)) {
        bslib::update_task_button("fetch_eobs_tg", state = "ready")
        shiny::showNotification(i18n$t("regen_need_project"), type = "warning")
        return()
      }
      rv$eobs_tg_running <- TRUE
      rv$eobs_tg_start <- Sys.time()
      shiny::showNotification(
        .running_notif_content(i18n$t("regen_fetch_tg_running"), rv$eobs_tg_start),
        id = session$ns("eobs_tg_notif"), type = "message", duration = NULL)
      eobs_tg_task$invoke(units, project_path, .dev_pkg_path, get_app_options())
      invisible(TRUE)
    }

    shiny::observeEvent(input$fetch_eobs_tg, .lancer_eobs_tg())

    shiny::observe({
      if (!isTRUE(rv$eobs_tg_running)) return()
      shiny::invalidateLater(1000)
      shiny::showNotification(
        .running_notif_content(i18n$t("regen_fetch_tg_running"),
                               shiny::isolate(rv$eobs_tg_start)),
        id = session$ns("eobs_tg_notif"), type = "message", duration = NULL)
    })

    shiny::observeEvent(eobs_tg_task$status(), {
      st <- eobs_tg_task$status()
      if (identical(st, "success") || identical(st, "error")) {
        rv$eobs_tg_running <- FALSE
        rv$eobs_tg_start <- NULL
        shiny::removeNotification(session$ns("eobs_tg_notif"))
      }
      if (identical(st, "success")) {
        val <- tryCatch(eobs_tg_task$result(), error = function(e) FALSE)
        ok <- isTRUE(val)
        why <- if (ok) NULL else .regen_eobs_step_status("success", val)$detail
        shiny::showNotification(
          paste(c(i18n$t(if (ok) "regen_fetch_tg_done" else "regen_fetch_tg_failed"), why),
                collapse = " \u2014 "),
          type = if (ok) "message" else "warning", duration = if (ok) 6 else 10)
      } else if (identical(st, "error")) {
        err <- tryCatch(eobs_tg_task$result(), error = function(e) conditionMessage(e))
        shiny::showNotification(
          sprintf("%s: %s", i18n$t("error"), .strip_ansi(as.character(err))),
          type = "error", duration = 10)
      }
    })

    # --- Moteur " risque de gel tardif " (R7, meteoland) ------------------
    # ORCHESTRATION - meme contrat que le moteur : `annees` prime sur les
    # champs, pour la meme raison d'aller-retour client.
    .lancer_gel <- function(annees = NULL) {
      if (deny_if_busy()) return()
      if (deny_if_readonly(app_state, i18n)) {
        bslib::update_task_button("run_frost", state = "ready")
        return()
      }
      units <- rv$result %||% units_sf()   # enrichir le resultat courant si present
      project_path <- tryCatch(app_state$current_project$path, error = function(e) NULL)
      if (is.null(units) || is.null(project_path)) {
        bslib::update_task_button("run_frost", state = "ready")
        shiny::showNotification(i18n$t("regen_need_project"), type = "warning")
        return()
      }
      if (!regen_meteoland_available()) {
        bslib::update_task_button("run_frost", state = "ready")
        shiny::showNotification(i18n$t("regen_frost_unavailable"), type = "warning", duration = 8)
        return()
      }
      na_null <- function(x) if (is.null(x) || (length(x) == 1 && is.na(x))) NULL else x
      cfg <- list(
        year_moyenne = annees$moyenne %||% na_null(input$year_moyenne),
        year_canicule = annees$canicule %||% na_null(input$year_canicule),
        # Rayon de contexte de l'onglet Contexte climatique (ex-`buffer_km`).
        buffer_m = (input$climat_rayon_km %||% 25) * 1000)
      .etape_effacer_cle(.regen_etape_cache_dir(project_path), "regen_gel")
      cle_gel_run(list(pp = project_path,
                       cle = .cle_etape_regen_gel(
                         units, project_path,
                         list(moyenne = cfg$year_moyenne, canicule = cfg$year_canicule),
                         cfg$buffer_m)))
      rv$frost_running <- TRUE
      rv$frost_start <- Sys.time()
      shiny::showNotification(
        .running_notif_content(i18n$t("regen_frost_running"), rv$frost_start),
        id = session$ns("frost_notif"), type = "message", duration = NULL)
      rv$frost_pid <- shiny::isolate(app_state$project_id %||% app_state$current_project$id)  # projet du run (resultat rendu a CE projet)
      frost_task$invoke(units, project_path, cfg, .dev_pkg_path, get_app_options())
      invisible(TRUE)
    }

    shiny::observeEvent(input$run_frost, .lancer_gel())

    # Tick 1 s : chrono de la notif " interpolation gel ".
    shiny::observe({
      if (!isTRUE(rv$frost_running)) return()
      shiny::invalidateLater(1000)
      shiny::showNotification(
        .running_notif_content(i18n$t("regen_frost_running"),
                               shiny::isolate(rv$frost_start)),
        id = session$ns("frost_notif"), type = "message", duration = NULL)
    })

    shiny::observeEvent(frost_task$status(), {
      st <- frost_task$status()
      if (identical(st, "success") || identical(st, "error")) {
        rv$frost_running <- FALSE
        rv$frost_start <- NULL
        shiny::removeNotification(session$ns("frost_notif"))
        # Cle posee seulement apres un succes NON degrade (R7 calcule) ; le
        # resultat est sur le disque du projet du run, pas forcement l'ouvert.
        run <- shiny::isolate(cle_gel_run())
        if (!is.null(run) && identical(st, "success") &&
            !.etape_regen_gel_degrade(tryCatch(frost_task$result(), error = function(e) NULL))) {
          .etape_ecrire_cle(.regen_etape_cache_dir(run$pp), "regen_gel", run$cle)
        }
        cle_gel_run(NULL)
      }
      if (identical(st, "success") && !.est_projet_courant(app_state, rv$frost_pid)) {
        # Lance sur un autre projet : le resultat est sur SON disque, il sera
        # relu a sa reouverture. Ne pas l'injecter dans le projet ouvert.
        return()
      }
      if (identical(st, "success")) {
        res <- tryCatch(frost_task$result(), error = function(e) NULL)
        if (!is.null(res) && !is.null(res$units)) {
          rv$result <- res$units
          app_state$regeneration_result <- res$units
          if (identical(res$r7_status, "calculated")) {
            # Bilan persistant sous le bouton (retour UX) : mediane/etendue des
            # jours de gel tardif par UGF, ou " aucun gel detecte " si tout est nul.
            vals <- suppressWarnings(as.numeric(res$units$r7_gel_days))
            vals <- vals[is.finite(vals)]
            rv$frost_summary <- if (length(vals) && max(vals) > 0) {
              f <- function(v) format(round(v, 1), trim = TRUE, nsmall = 1)
              list(status = "detected", stats = list(
                median = f(stats::median(vals)), min = f(min(vals)),
                max = f(max(vals)), n = length(vals)))
            } else {
              list(status = "none")
            }
            shiny::showNotification(i18n$t("regen_frost_done"), type = "message", duration = 6)
          } else {
            # Tmin indisponible (meteoland/SAFRAN KO, < N stations) : R7 skip,
            # jamais un crash - l'utilisateur sait pourquoi le radar n'a pas R7.
            rv$frost_summary <- list(status = "skipped")
            shiny::showNotification(i18n$t("regen_frost_skipped"), type = "warning", duration = 10)
          }
        }
      } else if (identical(st, "error")) {
        rv$frost_summary <- list(status = "error")
        err <- tryCatch(frost_task$result(), error = function(e) conditionMessage(e))
        shiny::showNotification(
          sprintf("%s: %s", i18n$t("error"), .strip_ansi(as.character(err))),
          type = "error", duration = 10)
      }
    })

    # Bilan persistant du dernier calcul gel, sous le bouton " Risque de gel "
    # (retour UX). Le cas " aucun gel " est le plus important - un run reussi
    # sans gelee tardive semblait sinon n'avoir rien produit. Rien tant qu'aucun
    # calcul n'a ete lance, ni pendant le run (la notif bas-droite suffit).
    output$frost_status <- shiny::renderUI({
      if (isTRUE(rv$frost_running)) return(NULL)
      s <- rv$frost_summary
      if (is.null(s)) return(NULL)
      frost_line <- function(cls, icon, body) htmltools::div(
        class = sprintf("small %s mt-1", cls),
        bsicons::bs_icon(icon, class = "me-1"), body)
      switch(s$status %||% "",
        "none" = frost_line("text-success", "check-circle", i18n$t("regen_frost_none_detected")),
        "detected" = {
          st <- s$stats
          if (is.null(st)) return(NULL)
          frost_line("text-warning", "thermometer-snow",
               sprintf(i18n$t("regen_frost_detected_stats"),
                       st$median, st$min, st$max, st$n))
        },
        "skipped" = frost_line("text-muted", "dash-circle", i18n$t("regen_frost_skipped")),
        NULL)
    })

    # Invalidation manuelle du cache PAI (sect.3 brief pai-cache) : supprime
    # cache/regeneration/pai.tif -> le prochain run recalcule la structure de
    # vegetation depuis le nuage LiDAR. Sans effet si le fichier n'existe pas.
    shiny::observeEvent(input$recompute_pai, {
      if (deny_if_busy()) return()
      if (deny_if_readonly(app_state, i18n)) return()
      project_path <- tryCatch(app_state$current_project$path, error = function(e) NULL)
      if (is.null(project_path)) return()
      f <- file.path(project_path, "cache", "regeneration", "pai.tif")
      if (file.exists(f)) {
        unlink(f)
        shiny::showNotification(i18n$t("regen_pai_cache_cleared"), type = "message")
      }
    })

    # ORCHESTRATION - meme motif que mod_accessibility / mod_desserte.
    # `annees` (list(moyenne, canicule)) permet au lancement enchaine d'imposer
    # les annees que l'etape E-OBS vient de determiner. Indispensable :
    # `eobs_task` les publie par `updateNumericInput()`, qui ne remonte au
    # serveur qu'apres un aller-retour CLIENT - `input$year_moyenne` porterait
    # encore la valeur precedente (2018 / 2022 par defaut) si on la lisait dans
    # la foulee. NULL = on lit les champs, comportement inchange pour le bouton.
    # Configuration du moteur : UNE seule construction, pour le lancement ET pour
    # la cle de l'etape " a jour " (sinon la cle pourrait ne plus decrire ce que
    # le moteur lit reellement).
    .cfg_moteur_regen <- function(annees = NULL) {
      rp <- regen_params_r()
      na_null <- function(x) if (is.null(x) || (length(x) == 1 && is.na(x))) NULL else x
      list(
        year_moyenne = annees$moyenne %||% na_null(input$year_moyenne),
        year_canicule = annees$canicule %||% na_null(input$year_canicule),
        forest_type = input$forest_type %||% "feuillu",
        forcing = rp$forcing,
        # ewm NULL => SoilGrids par UGF ; valeur saisie => sol uniforme force.
        ewm = na_null(rp$ewm),
        rooting_depth_cm = na_null(rp$rooting_depth_cm),
        lai_max = na_null(rp$lai_max),
        budburst = na_null(rp$budburst),
        leaf_fall = na_null(rp$leaf_fall),
        # Resolution de la grille microclimf. Le radio existait depuis longtemps
        # mais n'entrait dans AUCUNE cfg : le moteur tournait donc toujours au
        # defaut coeur (2 m), quel que soit le choix affiche. Le service la
        # coerce en numerique avant de la passer a `regen_sensibilite(res=)`.
        resolution = rp$resolution
      )
    }

    .lancer_moteur_regen <- function(annees = NULL) {
      if (deny_if_busy()) return()
      if (deny_if_readonly(app_state, i18n)) {
        bslib::update_task_button("run_engine", state = "ready")
        return()
      }
      units <- units_sf()
      project_path <- tryCatch(app_state$current_project$path, error = function(e) NULL)
      if (is.null(units) || is.null(project_path)) {
        bslib::update_task_button("run_engine", state = "ready")
        shiny::showNotification(i18n$t("regen_need_project"), type = "warning")
        return()
      }
      forcing <- regen_params_r()$forcing
      pre <- regen_engine_prereqs(project_path, forcing)
      if (!isTRUE(pre$ok)) {
        bslib::update_task_button("run_engine", state = "ready")
        shiny::showNotification(i18n$t(pre$reason), type = "warning", duration = 8)
        return()
      }
      cfg <- .cfg_moteur_regen(annees)
      # Cle de l'etape : calculee sur la MEME cfg que celle qui part au moteur.
      .etape_effacer_cle(.regen_etape_cache_dir(project_path), "regeneration")
      cle_moteur_run(list(pp = project_path,
                          cle = .cle_etape_regeneration(units, project_path, cfg)))
      # Supprimer un engine_status.json perime d'un run precedent : sans ca, le
      # poll afficherait une phase fantome du run anterieur au demarrage.
      # Un moteur encore vivant sur ce projet (autre session, onglet recharge) est
      # arrete AVANT cet effacement : le lancement le plus recent l'emporte.
      .regen_preparer_lancement(project_path, notifier = function() {
        shiny::showNotification(i18n$t("regen_moteur_precedent_arrete"),
                                type = "warning", duration = 8)
      })
      rv$arret_voulu <- FALSE
      rv$engine_running <- TRUE
      rv$engine_start <- Sys.time()
      # Notif persistante bas-droite (retiree en fin de tache) - le moteur reel
      # (LiDAR HD + ERA5 + microclimf) peut durer plusieurs minutes. Le libelle
      # est ensuite rafraichi phase par phase par l'observe de poll ci-dessous.
      shiny::showNotification(i18n$t("regen_engine_running"), type = "message",
                              duration = NULL, id = session$ns("engine_notif"))
      rv$engine_pid <- shiny::isolate(app_state$project_id %||% app_state$current_project$id)  # projet du run (resultat rendu a CE projet)
      # Marqueur memorise au plus pres du demarrage de la tache ; efface si
      # l'invocation echoue (rien ne tourne, rien a arreter en fin de session).
      app_state$regen_marker <- .regen_marker_path(project_path)
      tryCatch(
        engine_task$invoke(units, project_path, cfg, .dev_pkg_path, get_app_options()),
        error = function(e) {
          app_state$regen_marker <- NULL
          stop(e)
        })
      invisible(TRUE)
    }

    shiny::observeEvent(input$run_engine, .lancer_moteur_regen())

    # --- Lancement enchaine : reGeneration en trois etapes ---------------
    # Ordre impose par les DONNEES, pas par confort de lecture :
    #   1. `regen_annees` (E-OBS) determine les annees moyenne / canicule ;
    #   2. `regen_gel` (R7, meteoland) enrichit le resultat courant ;
    #   3. `regeneration` lance le moteur, qui consomme les annees de (1) et
    #      dont le re-run post-moteur reporte le R7 de (2) via
    #      `.regen_attach_r7()`.
    # Lancer (3) seul le ferait tourner sur les annees par defaut (2018/2022)
    # sans que rien ne le signale a l'utilisateur.
    pipeline_req <- shiny::reactiveVal(NULL)   # etape " regeneration " (moteur)
    gel_pipeline_req <- shiny::reactiveVal(NULL)
    annees_pipeline <- shiny::reactiveVal(NULL)  # annees E-OBS du run en cours
    # Annees REELLEMENT utilisees par la derniere etape lancee, et d'ou elles
    # viennent. Cf. `.annees_du_run()`.
    annees_rapport <- shiny::reactiveVal(NULL)

    # Quelles annees l'etape va-t-elle consommer, et sont-elles DETECTEES ?
    #
    # Quand E-OBS est saute - " Detection E-OBS indisponible, saisir les annees
    # manuellement ", cas du projet Lajoux - `annees_pipeline()` reste NULL et
    # le `%||%` des lanceurs retombe sur les champs du formulaire, dont les
    # valeurs d'usine sont 2018 et 2022. Le moteur et le gel R7 tournaient donc
    # sur des annees arbitraires, et le rapport les affichait en VERT sans rien
    # dire. C'est le mode de defaillance annonce a la livraison de la chaine
    # (v0.143.0) pour le cas " E-OBS reussit " ; le cas " E-OBS saute " n'avait
    # rien prevu.
    #
    # On ne bloque pas : quelqu'un a pu saisir ses annees expres. On rend le
    # repli VISIBLE dans le rapport, ce qui est le minimum honnete.
    .annees_du_run <- function(annees) {
      na_null <- function(x) {
        if (is.null(x) || (length(x) == 1 && is.na(x))) NULL else x
      }
      list(
        moyenne   = annees$moyenne  %||% na_null(input$year_moyenne),
        canicule  = annees$canicule %||% na_null(input$year_canicule),
        detectees = !is.null(annees$moyenne) && !is.null(annees$canicule)
      )
    }

    # Message a joindre a une etape REUSSIE quand ses annees viennent du repli.
    # NULL quand elles ont ete detectees - une etape normale reste muette.
    .message_annees <- function() {
      a <- annees_rapport()
      if (is.null(a) || isTRUE(a$detectees)) return(NULL)
      sprintf(i18n$t("pipeline_regen_annees_defaut"),
              as.character(a$moyenne %||% "?"), as.character(a$canicule %||% "?"))
    }

    # Prerequis communs aux trois etapes. Repond `skipped` et rend FALSE quand
    # l'etape ne peut pas tourner - toute requete reconnue doit repondre.
    .regen_pipeline_pret <- function(req) {
      if (is.null(units_sf()) ||
          is.null(tryCatch(app_state$current_project$path, error = function(e) NULL))) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_no_project"))
        return(FALSE)
      }
      TRUE
    }

    # 1. Annees moyenne / canicule (E-OBS)
    shiny::observeEvent(app_state$pipeline_request, {
      req <- app_state$pipeline_request
      if (!pipeline_targets(req, "regen_annees")) return()
      if (!.regen_pipeline_pret(req)) return()
      if (isTRUE(rv$eobs_running)) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_busy"))
        return()
      }
      # Etape a jour : memes entrees que la derniere detection reussie. On
      # rend alors les annees GARDEES a l'aval (champs + `annees_pipeline`),
      # comme si la detection venait de tourner. Le bouton, lui, relance toujours.
      pp <- app_state$current_project$path
      cache_dir <- .regen_etape_cache_dir(pp)
      gardees <- .etape_regen_annees_gardees(cache_dir)
      date_ok <- .etape_a_jour(
        cache_dir, "regen_annees", .cle_etape_regen_annees(units_sf(), pp),
        resultat_present = !is.null(gardees), forcer = req$forcer)
      if (!is.null(date_ok)) {
        annees_pipeline(gardees)
        shiny::updateNumericInput(session, "year_moyenne", value = gardees$moyenne)
        shiny::updateNumericInput(session, "year_canicule", value = gardees$canicule)
        rv$eobs <- list(year_moyenne = gardees$moyenne, year_canicule = gardees$canicule)
        pipeline_answer(app_state, req, "skipped",
                        sprintf(i18n$t("pipeline_skip_etape_a_jour"), date_ok))
        return()
      }
      annees_pipeline(NULL)
      eobs_pipeline_req(req)
      if (!isTRUE(.lancer_eobs_annees())) {
        eobs_pipeline_req(NULL)
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_not_started"))
      }
    })

    # 1bis / 1ter. Telechargements E-OBS (precipitations, temperature moyenne).
    # Deux fetch CDS d'environ 4,3 Go chacun (cache global) : ce sont les etapes les plus
    # longues de la partie reGeneration, et les seules qui dependent du reseau
    # plutot que du CPU.
    rr_pipeline_req <- shiny::reactiveVal(NULL)
    tg_pipeline_req <- shiny::reactiveVal(NULL)

    shiny::observeEvent(app_state$pipeline_request, {
      req <- app_state$pipeline_request
      if (!pipeline_targets(req, "regen_eobs_rr")) return()
      if (!.regen_pipeline_pret(req)) return()
      rr_pipeline_req(req)
      if (!isTRUE(.lancer_eobs_rr())) {
        rr_pipeline_req(NULL)
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_not_started"))
      }
    })

    shiny::observeEvent(app_state$pipeline_request, {
      req <- app_state$pipeline_request
      if (!pipeline_targets(req, "regen_eobs_tg")) return()
      if (!.regen_pipeline_pret(req)) return()
      tg_pipeline_req(req)
      if (!isTRUE(.lancer_eobs_tg())) {
        tg_pipeline_req(NULL)
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_not_started"))
      }
    })

    shiny::observe({
      for (item in list(list(rv = rr_pipeline_req, st = eobs_rr_task$status(), tk = eobs_rr_task,
                             failed_key = "regen_eobs_rr_failed"),
                        list(rv = tg_pipeline_req, st = eobs_tg_task$status(), tk = eobs_tg_task,
                             failed_key = "regen_fetch_tg_failed"))) {
        req <- shiny::isolate(item$rv())
        if (is.null(req) || !item$st %in% c("success", "error")) next
        # Le statut vient de la valeur rendue (TRUE/FALSE), pas du seul
        # `success` : une tache qui n'a rien telecharge ne repond plus `ok`.
        val <- if (identical(item$st, "success"))
          tryCatch(item$tk$result(), error = function(e) FALSE) else FALSE
        res <- .regen_eobs_step_answer(
          item$st, val, i18n$t(item$failed_key),
          task_error = function(d) pipeline_task_error(item$tk, d))
        pipeline_answer(app_state, req, res$status, res$detail)
        item$rv(NULL)
      }
    })

    # 2. Risque de gel tardif (R7)
    shiny::observeEvent(app_state$pipeline_request, {
      req <- app_state$pipeline_request
      if (!pipeline_targets(req, "regen_gel")) return()
      if (!.regen_pipeline_pret(req)) return()
      if (!regen_meteoland_available()) {
        pipeline_answer(app_state, req, "skipped", i18n$t("regen_frost_unavailable"))
        return()
      }
      if (isTRUE(rv$frost_running)) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_busy"))
        return()
      }
      annees_rapport(.annees_du_run(annees_pipeline()))
      # Etape a jour : memes entrees + meme calcul d'annees en amont. Le moteur
      # ne lit pas R7 : on reporte la couche gel gardee sur le resultat courant
      # (`.regen_attach_r7`), comme le fait la restauration a l'ouverture.
      pp <- app_state$current_project$path
      cache_dir <- .regen_etape_cache_dir(pp)
      r7_gpkg <- file.path(cache_dir, "r7.gpkg")
      a <- annees_rapport()
      date_ok <- .etape_a_jour(
        cache_dir, "regen_gel",
        .cle_etape_regen_gel(units_sf(), pp,
                             list(moyenne = a$moyenne, canicule = a$canicule),
                             (input$climat_rayon_km %||% 25) * 1000),
        resultat_present = file.exists(r7_gpkg), forcer = req$forcer)
      if (!is.null(date_ok)) {
        r7 <- tryCatch(sf::st_read(r7_gpkg, quiet = TRUE), error = function(e) NULL)
        if (!is.null(r7)) {
          rv$result <- .regen_attach_r7(rv$result %||% units_sf(), r7)
          app_state$regeneration_result <- rv$result
          pipeline_answer(app_state, req, "skipped",
                          sprintf(i18n$t("pipeline_skip_etape_a_jour"), date_ok))
          return()
        }
      }
      gel_pipeline_req(req)
      if (!isTRUE(.lancer_gel(annees = annees_pipeline()))) {
        gel_pipeline_req(NULL)
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_not_started"))
      }
    })

    # 3. Moteur
    shiny::observeEvent(app_state$pipeline_request, {
      req <- app_state$pipeline_request
      if (!pipeline_targets(req, "regeneration")) return()
      if (!.regen_pipeline_pret(req)) return()
      if (isTRUE(rv$engine_running)) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_busy"))
        return()
      }
      annees_rapport(.annees_du_run(annees_pipeline()))
      # Etape a jour : memes entrees (cfg lue par le moteur, LiDAR, emprise) et
      # meme calcul d'annees en amont. Sinon le moteur est lance comme avant.
      pp <- app_state$current_project$path
      cache_dir <- .regen_etape_cache_dir(pp)
      date_ok <- .etape_a_jour(
        cache_dir, "regeneration",
        .cle_etape_regeneration(units_sf(), pp,
                                .cfg_moteur_regen(annees_pipeline())),
        resultat_present = any(file.exists(file.path(cache_dir,
                                 c("sensibilite.gpkg", "biljou.gpkg")))),
        forcer = req$forcer)
      if (!is.null(date_ok)) {
        pipeline_answer(app_state, req, "skipped",
                        sprintf(i18n$t("pipeline_skip_etape_a_jour"), date_ok))
        return()
      }
      pipeline_req(req)
      if (!isTRUE(.lancer_moteur_regen(annees = annees_pipeline()))) {
        pipeline_req(NULL)
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_not_started"))
      }
    })

    # 4. Contexte climatique (spec 063) : les trois cartes E-OBS, CHELSA et
    # SAFRAN du rayon et de la periode affiches. Le module climat les enchaine
    # et repond lui-meme a la requete.
    shiny::observeEvent(app_state$pipeline_request, {
      req <- app_state$pipeline_request
      if (!pipeline_targets(req, "regen_climat")) return()
      if (!.regen_pipeline_pret(req)) return()
      if (isTRUE(busy_lourd())) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_busy"))
        return()
      }
      if (project_is_readonly(app_state)) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_not_started"))
        return()
      }
      climat_pipeline_req(req)
    })

    # Reponses des etapes 1 et 2 (le moteur repond depuis son propre observer
    # de statut, plus bas).
    shiny::observe({
      st <- eobs_task$status()
      req <- shiny::isolate(eobs_pipeline_req())
      if (is.null(req) || !st %in% c("success", "error")) return()
      if (identical(st, "success")) {
        # Memoriser les annees ICI plutot que de relire `input$year_moyenne` a
        # l'etape suivante : `updateNumericInput()` n'a pas encore fait son
        # aller-retour client.
        yrs <- tryCatch(eobs_task$result(), error = function(e) NULL)
        if (!is.null(yrs) && !is.null(yrs$year_moyenne)) {
          annees_pipeline(list(moyenne = yrs$year_moyenne,
                               canicule = yrs$year_canicule))
          pipeline_answer(app_state, req, "ok")
        } else {
          pipeline_answer(app_state, req, "skipped", i18n$t("regen_auto_none"))
        }
      } else {
        pipeline_answer(app_state, req, "error",
                        pipeline_task_error(eobs_task, i18n$t("error")))
      }
      eobs_pipeline_req(NULL)
    })

    # Reponse d'une etape a " Tout calculer " : tache en erreur, ou reussie mais
    # sans resultat (`vide`) -> echec avec sa raison ; la chaine continue.
    .repondre_etape <- function(req, st, task, vide) {
      if (!identical(st, "success")) {
        return(pipeline_answer(app_state, req, "error",
                               pipeline_task_error(task, i18n$t("error"))))
      }
      cle <- vide(tryCatch(task$result(), error = function(e) NULL))
      pipeline_answer(app_state, req, if (is.null(cle)) "ok" else "error",
                      if (is.null(cle)) .message_annees() else i18n$t(cle))
    }

    shiny::observe({
      st <- frost_task$status()
      req <- shiny::isolate(gel_pipeline_req())
      if (is.null(req) || !st %in% c("success", "error")) return()
      .repondre_etape(req, st, frost_task, .regen_gel_vide)
      gel_pipeline_req(NULL)
    })

    # Poll (1 s) du fichier d'etat ecrit par le worker : rafraichit la notif
    # persistante bas-droite (meme id -> Shiny remplace le contenu en place) avec
    # le libelle de la phase en cours + chrono. Cf. brief engine-phase-status sect.3.3.
    shiny::observe({
      if (!isTRUE(rv$engine_running)) return()
      shiny::invalidateLater(1000)
      project_path <- tryCatch(app_state$current_project$path, error = function(e) NULL)
      st  <- .regen_read_phase(project_path)
      lbl <- i18n$t("regen_engine_running")                     # done / illisible
      if (!is.null(st)) {
        phase_lbl <- .regen_phase_label(i18n, st)
        # Le silence ne se date que sur une phase NOMMEE : accroche a
        # " Moteur en cours... ", il daterait un libelle qui n'a jamais rien
        # promis, et ne dirait qu'une inquietude de plus.
        if (nzchar(phase_lbl)) lbl <- paste0(phase_lbl, .regen_silence_suffix(i18n, st))
      }
      shiny::showNotification(
        .running_notif_content(lbl, rv$engine_start),
        id = session$ns("engine_notif"), type = "message", duration = NULL)
    })

    shiny::observeEvent(engine_task$status(), {
      st <- engine_task$status()
      # Tache tranchee : le moteur n'est plus a arreter en fin de session.
      if (st %in% c("success", "error")) app_state$regen_marker <- NULL
      # Reponse au lancement enchaine des que la tache est tranchee, avant tout
      # le rechargement qui suit : celui-ci peut echouer sans que le MOTEUR ait
      # echoue, et la chaine doit rapporter le moteur, pas le rafraichissement
      # de la carte.
      # Cle d'etape : succes SANS avertissement du moteur seulement (un run
      # degrade - microclimf saute, ERA5 sans cle - se refait au prochain passage).
      if (st %in% c("success", "error")) {
        run <- shiny::isolate(cle_moteur_run())
        if (!is.null(run) && identical(st, "success") &&
            !.etape_regen_moteur_degrade(tryCatch(engine_task$result(), error = function(e) NULL))) {
          .etape_ecrire_cle(.regen_etape_cache_dir(run$pp), "regeneration", run$cle)
        }
        cle_moteur_run(NULL)
      }
      req_pipeline <- shiny::isolate(pipeline_req())
      if (st %in% c("success", "error") && !is.null(req_pipeline)) {
        .repondre_etape(req_pipeline, st, engine_task, .regen_moteur_vide)
        pipeline_req(NULL)
      }
      if (identical(st, "success") && !.est_projet_courant(app_state, rv$engine_pid)) {
        # Moteur lance sur un autre projet : ses fichiers sont ecrits dans le
        # dossier de CE projet ; n'en afficher ni les statistiques ni le
        # resultat ici, et ne pas effacer le fichier de statut du projet ouvert.
        rv$engine_running <- FALSE
        rv$engine_start <- NULL
        shiny::removeNotification(session$ns("engine_notif"))
        return()
      }
      if (identical(st, "success")) {
        rv$engine_running <- FALSE
        rv$engine_start <- NULL
        shiny::removeNotification(session$ns("engine_notif"))
        .regen_cleanup_status(app_state)
        # Le worker a ecrit sensibilite.gpkg / biljou.gpkg : recharger le
        # precomputed et relancer l'analyse normale (fast-path) pour rafraichir
        # carte/table. Les avertissements specifiques du moteur (echec reel
        # microclimf/BILJOU) sont remontes en toast.
        eng <- tryCatch(engine_task$result(), error = function(e) NULL)
        project_path <- tryCatch(app_state$current_project$path, error = function(e) NULL)
        units <- units_sf()
        # Provenance rapportee par le moteur (fiable : survit au cache gpkg qui
        # perdrait l'attribut lai_source lu par detect_ndp).
        rv$canopy_source <- eng$canopy %||% NA_character_
        rv$lai_source <- eng$lai_source %||% NA_character_
        rv$lai_max <- eng$lai_max
        rv$ewm <- eng$ewm
        rv$ewm_source <- eng$ewm_source %||% NA_character_

        # B3.b - CUMULER, ne pas ecraser. `res$warnings` sont ceux du re-run
        # fast-path (un ensemble sans rapport) ; les ecrire seuls effacait les
        # diagnostics du moteur, qui ne survivaient alors que dans un toast de 10 s.
        eng_warns <- eng$warnings %||% character(0)
        log <- .regen_read_log(project_path)
        rv$engine_log <- log
        .regen_relay_log(log)                            # B3.c - console du process principal
        rv$warnings <- eng_warns
        # Relance rapide (fast-path) de l'analyse pour rafraichir carte/table,
        # EN WORKER desormais : elle cumulera ses avertissements a ceux-ci.
        if (!is.null(units) && !is.null(project_path)) {
          na_null <- function(x) if (is.null(x) || (length(x) == 1 && is.na(x))) NULL else x
          cfg <- list(
            year_moyenne = na_null(input$year_moyenne),
            year_canicule = na_null(input$year_canicule),
            forest_type = input$forest_type %||% "feuillu",
            lai_max = na_null(regen_params_r()$lai_max),
            species = if (nzchar(input$species %||% "")) input$species else NULL,
            hydric_only = FALSE)
          .lancer_analyse(units, project_path, cfg, mode = "post_moteur",
                          eng_warns = eng_warns)
        }

        if (length(eng_warns)) {
          shiny::showNotification(
            htmltools::tags$span(paste(eng_warns, collapse = " \u2014 ")),
            type = "warning", duration = 10)
        }
        shiny::showNotification(i18n$t("regen_engine_done"), type = "message", duration = 6)
      } else if (identical(st, "error")) {
        rv$engine_running <- FALSE
        rv$engine_start <- NULL
        shiny::removeNotification(session$ns("engine_notif"))
        .regen_cleanup_status(app_state)
        project_path <- tryCatch(app_state$current_project$path, error = function(e) NULL)
        err <- tryCatch(engine_task$result(), error = function(e) conditionMessage(e))

        # B3.b - le worker est mort (OOM, kill) : `engine_task$result()` leve et
        # `eng` n'existe pas. Les avertissements accumules avant la mort ne sont
        # recuperables que par le journal disque.
        log <- .regen_read_log(project_path)
        rv$engine_log <- log
        .regen_relay_log(log)
        err_txt <- .strip_ansi(as.character(err))
        cli::cli_alert_danger("regen engine: {err_txt}")
        rv$warnings <- unique(c(.regen_log_issues(log), err_txt))

        # Arret VOULU (annulation du pipeline, projet change) : la mort du moteur
        # n'est pas un echec a signaler.
        if (isTRUE(shiny::isolate(rv$arret_voulu))) {
          rv$arret_voulu <- FALSE
        } else {
          shiny::showNotification(
            sprintf("%s: %s", i18n$t("error"), err_txt),
            type = "error", duration = 10)
        }
      }
    })

    # Arret demande par le lancement enchaine (bouton Arreter, projet change)
    # pendant l'etape `regeneration` : on tue le moteur, l'observateur de statut
    # ci-dessus constate l'erreur sans toast.
    shiny::observeEvent(app_state$regen_stop_request, {
      rq <- app_state$regen_stop_request
      if (is.null(rq)) return()
      marker <- if (!is.null(rq$project_path)) .regen_marker_path(rq$project_path)
                else shiny::isolate(app_state$regen_marker)
      if (.regen_arret_demande(marker, rv$engine_running)) rv$arret_voulu <- TRUE
    }, ignoreNULL = TRUE)

    output$engine_status <- shiny::renderUI({
      if (isTRUE(rv$engine_running)) {
        shiny::invalidateLater(1000)   # chrono re-rendu chaque seconde
        return(htmltools::div(class = "small text-info mt-1",
          bsicons::bs_icon("gear-fill", class = "me-1"),
          i18n$t("regen_engine_running_short"),
          htmltools::tags$span(class = "ms-1 font-monospace",
                               .fmt_elapsed(rv$engine_start))))
      }
      project_path <- tryCatch(app_state$current_project$path, error = function(e) NULL)
      if (is.null(project_path)) return(NULL)
      pre <- regen_engine_prereqs(project_path, regen_params_r()$forcing)
      if (isTRUE(pre$reason == "regen_engine_prereq_core")) {
        return(htmltools::div(class = "small text-muted mt-1",
          bsicons::bs_icon("info-circle", class = "me-1"), i18n$t("regen_engine_prereq_core")))
      }
      # Une ligne par moteur : pret (vert) ou prerequis manquant (gris).
      engine_line <- function(ready, ok_key, ko_key) {
        if (isTRUE(ready)) {
          htmltools::div(class = "small text-success",
            bsicons::bs_icon("check-circle", class = "me-1"), i18n$t(ok_key))
        } else {
          htmltools::div(class = "small text-muted",
            bsicons::bs_icon("dash-circle", class = "me-1"), i18n$t(ko_key))
        }
      }
      htmltools::div(class = "mt-1",
        engine_line(pre$microclimf, "regen_engine_ready_micro", "regen_engine_status_micro"),
        engine_line(pre$biljou, "regen_engine_ready_biljou", "regen_engine_status_biljou_era5"))
    })

    # Badge de provenance canopee (spec 033 D5). Priorite a la source rapportee
    # par le moteur (rv$canopy_source) ; sinon lecture de detect_ndp() sur le
    # resultat. Rien affiche tant qu'aucune canopee n'est utilisee.
    output$canopy_provenance <- shiny::renderUI({
      src <- rv$canopy_source
      if (is.null(src) || is.na(src)) {
        src <- if (!is.null(rv$result)) regen_canopy_provenance(rv$result) else NA_character_
      }
      if (is.na(src)) return(NULL)
      # Cles de nemeton::canopy_provenance() : "prosail_s2" | "opencanopy" |
      # "lidar_hd".
      if (identical(src, "prosail_s2")) {
        bslib::tooltip(
          htmltools::tags$span(class = "badge text-bg-warning mt-2 d-inline-block",
            bsicons::bs_icon("badge-sd", class = "me-1"), i18n$t("regen_canopee_satellite")),
          i18n$t("regen_canopee_satellite_info"), placement = "right")
      } else if (identical(src, "opencanopy")) {
        chm <- regen_canopee_chm_badge(
          app_state$current_project$metadata$chm_source, i18n)
        bslib::tooltip(
          htmltools::tags$span(class = "badge text-bg-info mt-2 d-inline-block",
            bsicons::bs_icon("badge-sd", class = "me-1"), chm$label),
          chm$tooltip, placement = "right")
      } else {
        # Canopee LiDAR HD : le PAI structural a ete derive du nuage et mis en
        # cache (cache/regeneration/pai.tif). On expose ici l'invalidation manuelle
        # du cache - pertinente seulement dans ce cas (le repli satellite n'ecrit
        # pas de pai.tif). Le lien n'apparait donc qu'apres un run LiDAR reussi.
        htmltools::tagList(
          htmltools::tags$span(class = "badge text-bg-success mt-2 d-inline-block",
            bsicons::bs_icon("badge-hd", class = "me-1"), i18n$t("regen_canopee_lidar")),
          # Le PAI structural alimente aussi le lai_max de BILJOU (spec 035 B1.a) :
          # le dire, sinon rien ne distingue ce run de l'ancien, ou le bilan
          # hydrique retombait sur le defaut coeur par type de peuplement.
          if (identical(rv$lai_source, "pai_lidar"))
            htmltools::tags$small(class = "text-muted d-block mt-1",
              bsicons::bs_icon("droplet-half", class = "me-1"),
              i18n$t("regen_canopy_pai_lidar")),
          bslib::tooltip(
            shiny::actionLink(ns("recompute_pai"), i18n$t("regen_pai_recompute"),
              icon = bsicons::bs_icon("arrow-repeat"), class = "small d-block mt-1"),
            i18n$t("regen_pai_recompute_tip"), placement = "right")
        )
      }
    })

    # Valeurs derivees (spec 035 B4.a) : ce que le moteur a REELLEMENT utilise.
    # Sans ca, rien a l'ecran ne distingue un lai_max par UGF d'un scalaire, et le
    # repli SoilGrids -> sol uniforme reste invisible.
    output$derived_stats <- shiny::renderUI({
      na_null <- function(x) if (is.null(x) || (length(x) == 1 && is.na(x))) NULL else x
      forced_badge <- htmltools::tags$span(
        class = "badge text-bg-warning ms-1", i18n$t("regen_override_badge"))
      note_line <- function(icon, body) htmltools::tags$div(
        class = "small text-muted mt-1", bsicons::bs_icon(icon, class = "me-1"), body)

      rp <- regen_params_r()
      lai <- if (!is.null(na_null(rp$lai_max))) {
        note_line("sliders", htmltools::tagList(i18n$t("regen_lai_max"), forced_badge))
      } else {
        st <- .regen_derived_stats(rv$lai_max)
        if (!is.null(st))
          note_line("bounding-box", sprintf(i18n$t("regen_lai_derived_stats"),
                                       st$median, st$min, st$max, st$n))
      }

      ewm <- if (!is.null(na_null(rp$ewm))) {
        note_line("sliders", htmltools::tagList(i18n$t("regen_ewm"), forced_badge))
      } else if (identical(rv$ewm_source, "soilgrids_fallback")) {
        # Le seul endroit ou le repli silencieux devient visible sans lire le journal.
        htmltools::tags$div(class = "small text-warning mt-1",
          bsicons::bs_icon("exclamation-triangle-fill", class = "me-1"),
          sprintf(i18n$t("regen_ewm_fallback_uniform"),
                  format(round(as.numeric(rv$ewm)[1], 0), trim = TRUE)))
      } else {
        st <- .regen_derived_stats(rv$ewm, digits = 0)
        if (!is.null(st))
          note_line("layers", sprintf(i18n$t("regen_ewm_derived_stats"),
                                 st$median, st$min, st$max, st$n))
      }

      if (is.null(lai) && is.null(ewm)) return(NULL)
      htmltools::tagList(lai, ewm)
    })

    # Journal du moteur (B3.e) : `<details>` replie, horodatage + niveau + source.
    # Rendu des qu'une entree existe - y compris apres un worker mort, ou c'est
    # la seule trace des diagnostics.
    output$engine_log <- shiny::renderUI({
      log <- rv$engine_log
      if (!is.data.frame(log) || !nrow(log)) return(NULL)
      icon_of <- function(lvl) switch(lvl,
        "error" = bsicons::bs_icon("x-circle-fill", class = "text-danger me-1"),
        "warning" = bsicons::bs_icon("exclamation-triangle-fill", class = "text-warning me-1"),
        bsicons::bs_icon("info-circle", class = "text-muted me-1"))
      htmltools::tags$details(class = "small mt-1",
        htmltools::tags$summary(class = "text-muted",
          sprintf("%s (%d)", i18n$t("regen_engine_log"), nrow(log))),
        htmltools::tags$ul(class = "list-unstyled mb-0 mt-1",
          lapply(seq_len(nrow(log)), function(i) htmltools::tags$li(
            icon_of(log$level[i]),
            htmltools::tags$span(class = "font-monospace text-muted me-1",
              format(as.POSIXct(log$ts[i], origin = "1970-01-01"), "%H:%M:%S")),
            htmltools::tags$strong(class = "me-1", log$source[i]),
            log$message[i]))))
    })

    output$status <- shiny::renderUI({
      if (isTRUE(rv$running)) {
        return(htmltools::div(class = "alert alert-info py-2",
          bsicons::bs_icon("gear-fill", class = "me-1"), i18n$t("regen_running")))
      }
      warns <- if (length(rv$warnings)) {
        htmltools::div(class = "alert alert-warning py-2 small",
          bsicons::bs_icon("exclamation-triangle", class = "me-1"),
          htmltools::tags$ul(class = "mb-0",
            lapply(rv$warnings, function(w) htmltools::tags$li(w))))
      }
      # Sans resultat, on affiche quand meme les avertissements : un moteur qui
      # meurt (OOM) ne produit AUCUN resultat, et c'est precisement la qu'il faut
      # voir pourquoi. Auparavant le `return()` precoce les masquait.
      if (is.null(rv$result)) {
        return(htmltools::div(
          htmltools::div(class = "text-muted small fst-italic mb-2",
                         i18n$t("regen_need_project")),
          warns))
      }
      htmltools::div(
        htmltools::div(class = "alert alert-secondary py-2 small mb-2",
          bsicons::bs_icon("info-circle", class = "me-1"), i18n$t("regen_ndp_model")),
        warns
      )
    })

    # Base map - STABLE widget (parite cartes FORDEAD/FAST) : fonds OSM/Satellite
    # + controle de couches natif (boitier coin haut-droit). Ne depend que du
    # cadrage ; les polygones colores (groupe " UGF ") sont (re)dessines par
    # l'observer leafletProxy ci-dessous selon la couche choisie dans la sidebar.
    output$map <- leaflet::renderLeaflet({
      units <- units_sf()
      m <- leaflet::leaflet() |>
        leaflet::addProviderTiles("OpenStreetMap", group = "OSM") |>
        leaflet::addProviderTiles("Esri.WorldImagery", group = "Satellite") |>
        leaflet::addLayersControl(
          baseGroups    = c("OSM", "Satellite"),
          overlayGroups = "UGF",
          options       = leaflet::layersControlOptions(collapsed = TRUE))
      if (!is.null(units)) {
        # Contour UGF de base, visible immediatement (avant toute analyse).
        # L'observer proxy le remplace par le choroplethe des qu'un resultat existe.
        geo <- tryCatch(sf::st_transform(units, 4326), error = function(e) units)
        m <- leaflet::addPolygons(m, data = geo, group = "UGF", weight = 1,
          layerId = if ("ug_id" %in% names(geo)) geo$ug_id else NULL,
          color = "#1B6B1B", fillColor = "#1B6B1B", fillOpacity = 0.10)
        bb <- tryCatch(as.numeric(sf::st_bbox(geo)), error = function(e) NULL)
        if (!is.null(bb) && all(is.finite(bb))) {
          m <- leaflet::fitBounds(m, bb[1], bb[2], bb[3], bb[4])
        }
      }
      m
    })

    # Data layer via proxy - swap the choropleth + legend without recreating the
    # widget (preserve le LayersControl et le zoom). Reagit au resultat et au
    # radio " Couche affichee " de la sidebar.
    shiny::observe({
      res <- rv$result
      units <- units_sf()
      col <- input$map_layer %||% "indice_priorite_regen"
      proxy <- leaflet::leafletProxy("map")
      leaflet::clearGroup(proxy, "UGF")
      leaflet::removeControl(proxy, "regen_legend")
      # Couches composites : la bivariee croise deux colonnes du resultat, la
      # meilleure essence lit le classement du coeur (spec 039).
      if (!is.null(res) && identical(col, "bivariee") &&
          all(c("d_tmax", "d_vpd") %in% names(res))) {
        .regen_map_bivariee(proxy, res, i18n)
        return()
      }
      if (!is.null(res) && identical(col, "meilleure_essence")) {
        if (.regen_map_meilleure_essence(proxy, res, species_ranking(), i18n)) return()
      }
      # Pas (encore) de resultat exploitable -> garder le contour UGF de base
      # visible plutot qu'une carte vide.
      if (is.null(res) || !col %in% names(res)) {
        if (!is.null(units)) {
          geo <- tryCatch(sf::st_transform(units, 4326), error = function(e) units)
          leaflet::addPolygons(proxy, data = geo, group = "UGF", weight = 1,
            layerId = if ("ug_id" %in% names(geo)) geo$ug_id else NULL,
            color = "#1B6B1B", fillColor = "#1B6B1B", fillOpacity = 0.10)
        }
        return()
      }

      vals <- suppressWarnings(as.numeric(res[[col]]))
      geo <- tryCatch(sf::st_transform(res, 4326), error = function(e) res)
      if (all(is.na(vals))) {
        leaflet::addPolygons(proxy, data = geo, group = "UGF", weight = 1,
          layerId = if ("ug_id" %in% names(geo)) geo$ug_id else NULL,
          color = "#888", fillOpacity = 0.2)
        return()
      }
      # reverse = TRUE : pour les 4 couches, une valeur HAUTE est toujours
      # defavorable (plus vulnerable, plus de jours de stress, canopee moins
      # tamponnante). Sans inversion, RdYlGn peindrait les UG les plus critiques
      # en vert. Rouge = critique, vert = favorable.
      scale <- .regen_map_scale(col, vals)
      pal <- leaflet::colorNumeric("RdYlGn", domain = scale, na.color = "#cccccc",
                                   reverse = TRUE)
      proxy |>
        leaflet::addPolygons(data = geo, group = "UGF", weight = 1, color = "#333",
          layerId = if ("ug_id" %in% names(geo)) geo$ug_id else NULL,
          fillColor = pal(vals), fillOpacity = 0.75) |>
        leaflet::addLegend(pal = pal, values = scale, position = "bottomright",
          layerId = "regen_legend",
          title = i18n$t(paste0("regen_map_",
            switch(col, indice_priorite_regen = "priorite", sensibilite = "sensibilite",
                   njstress = "njstress", d_tmax = "dtmax", r7_gel_days = "gel",
                   "priorite"))))
    })

    # --- Selection croisee carte <-> tableau (pattern " Plan d'actions ") -----
    # `selected_ug_rv` (vecteur d'ug_id) est l'UNIQUE source de verite de la
    # selection. Un clic carte et une selection de lignes la mettent a jour ;
    # l'overlay bleu et la/les fiche(s) parcelle en decoulent. `reactiveVal`
    # dedoublonne par identical(), donc le round-trip (carte -> rv -> table ->
    # retour) ne boucle pas.
    selected_ug_rv <- shiny::reactiveVal(character())

    # Classement top-3 des essences de regeneration par UGF (spec 039, coeur
    # `regen_rank_species` >= 0.162.0). Calcule une fois par resultat ; la fiche
    # parcelle le filtre par UGF selectionnee. Deterministe (tolerances ecologiques
    # vs conditions de station), le narratif IA viendra en surcouche (P2).
    species_ranking <- shiny::reactive({
      res <- rv$result
      if (is.null(res)) return(NULL)
      # LAI par UGF reellement utilise par le moteur : active l'axe ombre.
      regeneration_species_ranking(res, top_n = 3L, lai_max = rv$lai_max)
    })

    # --- Conseil de regeneration par IA (spec 039, P2) -----------------------
    # Surcouche narrative du classement d\u00e9terministe : le LLM ne CLASSE pas, il
    # met en prose le top-3 + les conditions de station, via le profil FIG\u00c9
    # `regeneration` (comme le Plan d'actions fige `planificateur`). Panneau
    # \u00ab Affiner \u00bb : consigne libre + Port\u00e9e (toutes / s\u00e9lection) + case Remplacer.
    # L'historique est une liste de blocs {q, a} rendus empil\u00e9s.
    regen_ai_hist <- shiny::reactiveVal(list())

    shiny::observeEvent(input$regen_ai_clear, {
      regen_ai_hist(list())
      shiny::updateTextAreaInput(session, "regen_ai_input", value = "")
    })

    shiny::observeEvent(input$regen_ai_send, {
      provider <- get_app_config("llm_provider", "anthropic")
      key_var <- get_llm_api_key_var(provider)
      if (!is.null(key_var) && nchar(Sys.getenv(key_var)) == 0) {
        shiny::showNotification(
          gsub("\\{key_var\\}", key_var, i18n$t("ai_no_api_key")),
          type = "warning", duration = 8)
        return()
      }
      ranking <- species_ranking()
      res <- rv$result
      if (is.null(ranking) || is.null(res)) {
        shiny::showNotification(i18n$t("regen_ai_need_ranking"), type = "warning")
        return()
      }
      # Port\u00e9e : \u00ab selected \u00bb restreint aux UGF s\u00e9lectionn\u00e9es ; \u00ab all \u00bb = toutes.
      scope <- input$regen_ai_scope %||% "all"
      sel <- selected_ug_rv()
      if (identical(scope, "selected")) {
        if (length(sel) == 0L) {
          shiny::showNotification(i18n$t("regen_ai_need_selection"), type = "warning")
          return()
        }
        ranking <- ranking[as.character(ranking$ug_id) %in% sel, , drop = FALSE]
      }
      if (nrow(ranking) == 0L) {
        shiny::showNotification(i18n$t("regen_ai_need_ranking"), type = "warning")
        return()
      }
      question <- trimws(input$regen_ai_input %||% "")
      language <- if (identical(i18n$language, "fr")) "fran\u00e7ais" else "English"
      shiny::updateActionButton(session, "regen_ai_send",
        label = i18n$t("ai_generating"),
        icon = shiny::icon("spinner", class = "fa-spin"))
      notif_id <- shiny::showNotification(
        htmltools::div(shiny::icon("spinner", class = "fa-spin me-2"),
                       i18n$t("ai_generating")),
        type = "message", duration = NULL)
      system_prompt <- build_system_prompt(language, expert = "regeneration")
      prompt <- build_regen_advice_prompt(ranking, res, language, question = question)
      # Appel LLM en worker (audit 1.0) : traite par l'observateur de la tache.
      regen_ai$ctx <- list(notif = notif_id, question = question,
                           remplacer = isTRUE(input$regen_ai_replace),
                           pid = shiny::isolate(app_state$project_id %||%
                                                  app_state$current_project$id))
      regen_ai_task$invoke(system_prompt, prompt)
    })

    regen_ai <- new.env(parent = emptyenv())
    regen_ai_task <- shiny::ExtendedTask$new(function(system_prompt, prompt) {
      llm_chat_async(system_prompt, prompt)
    })
    shiny::observeEvent(regen_ai_task$status(), {
      st <- regen_ai_task$status()
      if (!st %in% c("success", "error")) return()
      ctxa <- regen_ai$ctx
      if (!is.null(ctxa$notif)) shiny::removeNotification(ctxa$notif)
      shiny::updateActionButton(session, "regen_ai_send",
        label = i18n$t("regen_ai_send"), icon = shiny::icon("paper-plane"))
      courant <- shiny::isolate(app_state$project_id %||% app_state$current_project$id)
      if (!identical(courant, ctxa$pid)) return()
      if (identical(st, "error")) {
        err <- tryCatch(regen_ai_task$result(), error = function(e) conditionMessage(e))
        shiny::showNotification(paste(i18n$t("ai_error"), ":", strip_ansi(as.character(err)[1])),
                                type = "error", duration = 8)
        return()
      }
      entry <- list(q = ctxa$question, a = regen_ai_task$result())
      # Case cochee -> remplace l'affichage ; decochee -> ajoute en dessous.
      if (isTRUE(ctxa$remplacer)) {
        regen_ai_hist(list(entry))
      } else {
        regen_ai_hist(c(regen_ai_hist(), list(entry)))
      }
      shiny::updateTextAreaInput(session, "regen_ai_input", value = "")
    })

    output$regen_ai_advice <- shiny::renderUI({
      hist <- regen_ai_hist()
      if (length(hist) == 0L) {
        return(htmltools::div(class = "text-muted small fst-italic",
          i18n$t("regen_ai_advice_empty")))
      }
      htmltools::div(class = "regen-ai-advice small",
        lapply(hist, function(e) {
          htmltools::tagList(
            if (nzchar(e$q %||% "")) htmltools::tags$p(
              class = "fw-bold mb-1", e$q),
            markdown_safe(e$a %||% ""),
            htmltools::tags$hr(class = "my-2"))
        }))
    })

    # Source UNIQUE du tableau : memes lignes et meme ordre pour le rendu DT, le
    # mapping clic->ligne et la/les fiche(s) parcelle. Plus de filtre de
    # couverture (case retiree) : toutes les UG, couverture en colonne.
    regen_table_df <- shiny::reactive({
      res <- rv$result
      shiny::req(res)
      df <- sf::st_drop_geometry(res)
      cols <- intersect(c("ug_id", "priorite", "indice_priorite_regen", "sensibilite",
        "rang_sensibilite", "njstress", "istress", "deb_stress", "rew_min",
        "d_tmax", "d_vpd", "couverture_pct"), names(df))
      df[, cols, drop = FALSE]
    })

    # Clic carte -> toggle l'UGF dans la selection + surligne la/les ligne(s)
    # correspondante(s) du tableau (DT::selectRows). L'overlay bleu et les fiches
    # suivent via `selected_ug_rv`.
    shiny::observeEvent(input$map_shape_click, {
      click <- input$map_shape_click
      if (is.null(click$id)) return()
      uid <- as.character(click$id)
      cur <- selected_ug_rv()
      cur <- if (uid %in% cur) setdiff(cur, uid) else c(cur, uid)
      selected_ug_rv(cur)
      df <- regen_table_df()
      if (is.null(df) || nrow(df) == 0L) return()
      rows <- which(as.character(df$ug_id) %in% cur)
      DT::selectRows(DT::dataTableProxy("table"),
        if (length(rows) > 0L) rows else NULL)
    })

    # Selection de lignes -> met a jour la source de verite (sens tableau ->
    # carte). ignoreNULL = FALSE pour capter aussi la deselection totale.
    shiny::observeEvent(input$table_rows_selected, {
      df <- regen_table_df()
      sel <- input$table_rows_selected
      ugs <- if (is.null(sel) || is.null(df)) character() else as.character(df$ug_id[sel])
      selected_ug_rv(ugs)
    }, ignoreNULL = FALSE)

    # Bouton " Effacer la selection " : vide la selection carte + table.
    shiny::observeEvent(input$clear_selection, {
      selected_ug_rv(character())
      DT::selectRows(DT::dataTableProxy("table"), NULL)
    })

    # Overlay des UGF selectionnees (groupe " Selection " distinct du groupe
    # " UGF " choroplethe -> ne le recouvre pas, se met a jour seul). Meme orange
    # (#FF8C00) que le surlignage de selection du Plan d'actions, pour la coherence.
    shiny::observe({
      units <- units_sf()
      sel <- selected_ug_rv()
      proxy <- leaflet::leafletProxy("map")
      leaflet::clearGroup(proxy, "Selection")
      if (is.null(units) || length(sel) == 0L) return()
      geo <- tryCatch(sf::st_transform(units, 4326), error = function(e) units)
      if (!"ug_id" %in% names(geo)) return()
      sub <- geo[as.character(geo$ug_id) %in% sel, , drop = FALSE]
      if (nrow(sub) == 0L) return()
      leaflet::addPolygons(proxy, data = sub, group = "Selection",
        layerId = paste0("sel_", sub$ug_id),
        color = "#FF8C00", weight = 4, fill = FALSE, opacity = 0.95)
    })

    # --- Graphiques au clic sur une maille (spec 036) ------------------------
    # Le clic leaflet sur une des trois cartes du contexte climatique (lng/lat
    # 4326) ouvre un panneau de 4 graphes rendant la donnee SOUS la couleur, a la
    # maille cliquee, a partir des series ESTIVALES du sous-onglet (spec 063 :
    # une couche par an nommee par l'annee, lue telle quelle par
    # `eobs_summer_series()`). Toute la donnee vient des accesseurs coeur ; l'app
    # ne fait que clic -> point -> trace.

    # Serie estivale au point + son ajustement de tendance pour une variable ;
    # NULL si la serie est absente. `pt` = c(lng, lat) en 4326 (le coeur
    # reprojette pour SAFRAN, en Lambert-93).
    .ctx_series_entry <- function(stk, var, pt) {
      if (!inherits(stk, "SpatRaster")) return(NULL)
      ser <- tryCatch(nemeton::eobs_summer_series(stk, pt), error = function(e) NULL)
      if (is.null(ser)) return(NULL)
      fit <- tryCatch(nemeton::eobs_trend_fit(ser), error = function(e) NULL)
      list(var = var, ser = ser, fit = fit,
        label = i18n$t(if (var == "tx") "regen_ctx_series_tx" else "regen_ctx_series_rr"),
        unit  = i18n$t(if (var == "tx") "regen_ctx_unit_tx" else "regen_ctx_unit_rr"),
        sense = if (var == "tx") "hot_red" else "dry_red")
    }

    # Distribution des variations totales du cercle (`_tendances.tif` de la
    # carte) + valeur de la maille cliquee ; NULL sans raster de tendances.
    .ctx_distrib_entry <- function(tend, var, ev) {
      if (!inherits(tend, "SpatRaster")) return(NULL)
      couche <- if (var == "tx") "tendance_tmax" else "tendance_precip"
      if (!couche %in% names(tend)) return(NULL)
      rast <- tend[[couche]]
      vals <- tryCatch(as.numeric(terra::values(rast)), error = function(e) NULL)
      pv <- tryCatch({
        v <- terra::vect(cbind(ev$lng, ev$lat), crs = "EPSG:4326")
        v <- terra::project(v, terra::crs(rast))
        as.numeric(terra::extract(rast, v)[1, 2])
      }, error = function(e) NA_real_)
      list(values = vals, point = pv,
        label = i18n$t(if (var == "tx") "regen_ctx_series_tx" else "regen_ctx_series_rr"),
        unit  = i18n$t(if (var == "tx") "regen_ctx_unit_tx" else "regen_ctx_unit_rr"))
    }

    # Garde anti-multi-clics (parite FAST/FORDEAD) : ignore tout nouveau clic tant
    # que le graphique precedent n'a pas fini de se calculer.
    ctx_computing <- shiny::reactiveVal(FALSE)

    .ouvrir_clic <- function(source, ev) {
      if (isTRUE(shiny::isolate(ctx_computing()))) return()
      shiny::req(ev$lng, ev$lat)
      units <- units_sf()
      project_path <- tryCatch(app_state$current_project$path, error = function(e) NULL)
      if (is.null(units) || is.null(project_path)) {
        shiny::showNotification(i18n$t("regen_need_project"), type = "warning")
        return()
      }
      etat <- shiny::isolate(climat[[source]])
      if (!identical(etat$status, "ok")) return()
      pt <- c(ev$lng, ev$lat)                   # EPSG:4326, accepte tel quel

      notif_id <- session$ns("ctx_computing")
      ctx_computing(TRUE)
      # Message " Calcul du graphique en cours... " affiche TOUT DE SUITE.
      shiny::showNotification(i18n$t("regen_ctx_computing"),
        id = notif_id, type = "message", duration = NULL)

      # Calcul APRES le flush courant (`onFlushed`) : la notification part au
      # client AVANT l'extraction synchrone (serie/climatologie, quelques
      # secondes) ; le flag `ctx_computing` bloque les clics entre-temps.
      session$onFlushed(function() {
        on.exit({
          shiny::removeNotification(notif_id, session = session)
          shiny::isolate(ctx_computing(FALSE))
        }, add = TRUE)

        # Graphes 1-2 : series + tendances des DEUX variables (carte bivariee).
        stk <- .regen_climat_series_rasters(etat$series)
        vars <- c("tx", "rr")
        entries <- Filter(Negate(is.null),
          lapply(vars, function(v) .ctx_series_entry(stk[[v]], v, pt)))

        # Graphe 3 : distribution des variations totales du cercle + maille.
        distrib_entries <- Filter(Negate(is.null),
          lapply(vars, function(v) .ctx_distrib_entry(etat$tendances, v, ev)))

        # Graphe 4 : climatologie mensuelle. tg si acquise (honnete), sinon repli tx.
        nc_tg <- regen_eobs_cached_nc(project_path, "tg")
        nc_t  <- nc_tg %||% regen_eobs_cached_nc(project_path, "tx")
        temp_is_tg <- !is.null(nc_tg)
        nc_rr <- regen_eobs_cached_nc(project_path, "rr")
        clim_t  <- if (!is.null(nc_t))
          .regen_eobs_monthly_clim(nc_t, pt, if (temp_is_tg) "tg" else "tx")
        clim_rr <- if (!is.null(nc_rr)) .regen_eobs_monthly_clim(nc_rr, pt, "rr")

        shiny::isolate(rv$click_series <- list(view = source, entries = entries,
          distrib = distrib_entries, clim_t = clim_t, clim_rr = clim_rr,
          temp_is_tg = temp_is_tg, has_temp = !is.null(nc_t)))

        # Bouton " plein ecran " ancre en HAUT A DROITE du titre (meme patron que
        # FAST/FORDEAD, mod_monitoring_pixel_map) : un JS bascule la classe BS5
        # `.modal-fullscreen` sur la `.modal-dialog` + dispatch `resize` (plotly
        # responsive n'ecoute que window.resize). Le wrapper flex + la regle CSS
        # `.modal-fullscreen` font grandir le graphe a la taille de l'ecran.
        shiny::showModal(shiny::modalDialog(
          title = htmltools::tagList(
            htmltools::span(sprintf(i18n$t("regen_ctx_cell_title"), ev$lat, ev$lng)),
            htmltools::tags$button(type = "button",
              class = "btn btn-sm btn-outline-secondary",
              style = "position:absolute;top:0.75rem;right:0.75rem;z-index:2;",
              title = i18n$t("regen_ctx_fullscreen"),
              onclick = paste0(
                "this.closest('.modal-dialog').classList.toggle('modal-fullscreen');",
                "setTimeout(function(){window.dispatchEvent(new Event('resize'));},250);"),
              bsicons::bs_icon("arrows-fullscreen"))),
          size = "xl", easyClose = TRUE,
          footer = shiny::modalButton(i18n$t("close")),
          htmltools::tags$style(htmltools::HTML(paste0(
            ".regen-ctx-wrap{height:440px;display:flex;flex-direction:column;}",
            ".regen-ctx-wrap>.tabbable{display:flex;flex-direction:column;flex:1 1 auto;min-height:0;}",
            ".regen-ctx-wrap .tab-content{flex:1 1 auto;min-height:0;}",
            ".regen-ctx-wrap .tab-pane.active{height:100%;}",
            ".modal-fullscreen .regen-ctx-wrap{height:calc(100vh - 170px)!important;}"))),
          htmltools::div(class = "regen-ctx-wrap",
            shiny::tabsetPanel(
              shiny::tabPanel(i18n$t("regen_ctx_series"),  plotly::plotlyOutput(ns("ctx_g1"), height = "100%")),
              shiny::tabPanel(i18n$t("regen_ctx_anomaly"), plotly::plotlyOutput(ns("ctx_g2"), height = "100%")),
              shiny::tabPanel(i18n$t("regen_ctx_distrib"), plotly::plotlyOutput(ns("ctx_g3"), height = "100%")),
              shiny::tabPanel(i18n$t("regen_ctx_ombro"),   plotly::plotlyOutput(ns("ctx_g4"), height = "100%"))))))
      }, once = TRUE)
    }
    lapply(.REGEN_CLIMAT_SOURCES, function(s) {
      shiny::observeEvent(input[[paste0("climat_carte_", s, "_click")]],
        .ouvrir_clic(s, input[[paste0("climat_carte_", s, "_click")]]))
    })

    # Graphe 1 - serie(s) + tendance(s). Bivariee -> deux panneaux cote a cote.
    output$ctx_g1 <- plotly::renderPlotly({
      cs <- rv$click_series
      if (is.null(cs) || !length(cs$entries)) return(.regen_ctx_empty_plot(i18n$t("regen_ctx_out_of_coverage")))
      plots <- lapply(cs$entries, function(e)
        .regen_ctx_series_plot(e$ser, e$fit, e$label, e$unit, i18n))
      if (length(plots) == 1L) plots[[1]] else plotly::subplot(plots, nrows = 1L, titleX = TRUE, titleY = TRUE, margin = 0.06)
    })

    # Graphe 2 - anomalies annuelles. Bivariee -> deux panneaux.
    output$ctx_g2 <- plotly::renderPlotly({
      cs <- rv$click_series
      if (is.null(cs) || !length(cs$entries)) return(.regen_ctx_empty_plot(i18n$t("regen_ctx_out_of_coverage")))
      plots <- lapply(cs$entries, function(e)
        .regen_ctx_anomaly_plot(e$ser, e$label, e$sense, i18n))
      if (length(plots) == 1L) plots[[1]] else plotly::subplot(plots, nrows = 1L, titleX = TRUE, titleY = TRUE, margin = 0.06)
    })

    # Graphe 3 - distribution regionale des pentes + maille cliquee. Bivariee ->
    # deux panneaux (tx et rr) cote a cote.
    output$ctx_g3 <- plotly::renderPlotly({
      cs <- rv$click_series
      d <- cs$distrib
      if (is.null(d) || !length(d)) return(.regen_ctx_empty_plot(i18n$t("regen_ctx_distrib_na")))
      plots <- lapply(d, function(e)
        .regen_ctx_distrib_plot(e$values, e$point, e$label, e$unit, i18n))
      if (length(plots) == 1L) plots[[1]] else plotly::subplot(plots, nrows = 1L, titleX = TRUE, titleY = TRUE, margin = 0.06)
    })

    # Graphe 4 - diagramme ombrothermique (Gaussen). Sans temperature acquise :
    # panneau d'invite a telecharger la serie (bouton tg dans la sidebar).
    output$ctx_g4 <- plotly::renderPlotly({
      cs <- rv$click_series
      if (is.null(cs) || !isTRUE(cs$has_temp)) return(.regen_ctx_empty_plot(i18n$t("regen_ctx_ombro_need_temp")))
      .regen_ctx_ombro_plot(cs$clim_rr, cs$clim_t, cs$temp_is_tg, i18n)
    })

    # Libelles lisibles des UGF (" Foret domaniale d'Orleans -- parcelle 1111 "),
    # comme dans le Plan d'actions : `ug_id` est un identifiant interne.
    ug_labels_r <- shiny::reactive({
      project <- app_state$current_project
      if (is.null(project)) return(character(0))
      sf <- tryCatch(if (has_ug_data(project)) ug_build_sf(project) else NULL,
                     error = function(e) NULL)
      if (!inherits(sf, "sf") || !nrow(sf) || is.null(sf$label)) return(character(0))
      stats::setNames(as.character(sf$label), as.character(sf$ug_id))
    })

    # Meme presentation que le tableau du Plan d'actions : UGF lisible en
    # premiere colonne, recherche en regex en haut, nombre de lignes et
    # pagination SOUS le tableau, compte a droite. Les lignes restent dans
    # l'ordre de `regen_table_df()` : le lien ligne -> carte -> fiche en depend.
    output$table <- DT::renderDataTable({
      df <- regen_table_df()
      display <- .regen_table_display(df, ug_labels_r(), i18n)
      order_col <- if ("rang_sensibilite" %in% names(df)) "rang_sensibilite" else NULL
      DT::datatable(display, rownames = FALSE,
        class = "display compact stripe hover nowrap",
        selection = list(mode = "multiple", target = "row"),
        options = list(
          pageLength = 5,
          lengthMenu = list(c(5, 10, 25, 50, -1),
                            c("5", "10", "25", "50", i18n$t("regen_dt_all"))),
          dom = paste0(
            '<"top"f>rt',
            '<"d-flex justify-content-between align-items-center pt-2 dt-bottom-row"',
              '<"d-flex gap-3 align-items-center"lp>',
              'i',
            '>'),
          scrollX = TRUE,
          search = list(regex = TRUE, caseInsensitive = TRUE, smart = FALSE),
          columnDefs = list(list(targets = "_all", className = "dt-truncate")),
          language = list(
            search = i18n$t("regen_dt_search"),
            info = i18n$t("regen_dt_info"),
            infoEmpty = i18n$t("regen_dt_info_empty"),
            infoFiltered = "",
            lengthMenu = i18n$t("regen_dt_length"),
            zeroRecords = i18n$t("regen_dt_zero"),
            paginate = list(previous = i18n$t("regen_dt_prev"),
                            `next` = i18n$t("regen_dt_next"))),
          order = if (!is.null(order_col))
            list(list(which(names(df) == order_col) - 1, "asc")) else list()))
    })

    # ============================================================
    # Commentaires de fiche parcelle (persist\u00e9s par projet) \u2014 spec 039
    # ============================================================
    # Un commentaire libre par UGF (notes, conseil IA ins\u00e9r\u00e9). Source de v\u00e9rit\u00e9 :
    # regen_comments_rv (liste ug_id -> texte), charg\u00e9e \u00e0 l'ouverture du projet
    # et sauvegard\u00e9e (d\u00e9bounce) dans data/regen_comments.json.
    regen_comments_rv <- shiny::reactiveVal(list())

    # (Re)chargement \u00e0 chaque changement de projet.
    shiny::observeEvent(app_state$current_project, {
      pid <- tryCatch(app_state$current_project$id, error = function(e) NULL)
      cm <- if (is.null(pid)) list() else tryCatch(load_regen_comments(pid),
        error = function(e) list())
      regen_comments_rv(cm %||% list())
    }, ignoreNULL = FALSE)

    # Sauvegarde d\u00e9bounc\u00e9e (au plus une \u00e9criture disque par seconde de repos).
    regen_comments_deb <- shiny::debounce(shiny::reactive(regen_comments_rv()), 1000)
    shiny::observeEvent(regen_comments_deb(), {
      pid <- tryCatch(app_state$current_project$id, error = function(e) NULL)
      if (is.null(pid)) return()
      save_regen_comments(pid, regen_comments_deb())
    }, ignoreInit = TRUE)

    # Observateur paresseux par UGF s\u00e9lectionn\u00e9e : capte les \u00e9ditions du textarea
    # et les r\u00e9percute dans regen_comments_rv. Une seule fois par UGF.
    comment_obs_done <- new.env(parent = emptyenv())
    shiny::observe({
      sel <- selected_ug_rv()
      for (ug in sel) {
        key <- .regen_comment_key(ug)
        if (isTRUE(comment_obs_done[[key]])) next
        comment_obs_done[[key]] <- TRUE
        local({
          ug_local <- ug; key_local <- key
          shiny::observeEvent(input[[key_local]], {
            cur <- regen_comments_rv()
            cur[[ug_local]] <- input[[key_local]] %||% ""
            regen_comments_rv(cur)
          }, ignoreInit = TRUE)
        })
      }
    })

    # Bouton unique : ins\u00e8re le dernier conseil IA g\u00e9n\u00e9r\u00e9 dans le commentaire de
    # TOUTES les UGF s\u00e9lectionn\u00e9es (remplace le contenu ; \u00e9ditable ensuite).
    shiny::observeEvent(input$regen_comment_insert_ai, {
      sel <- selected_ug_rv()
      if (length(sel) == 0L) {
        shiny::showNotification(i18n$t("regen_select_ug"), type = "warning")
        return()
      }
      hist <- regen_ai_hist()
      advice <- if (length(hist) > 0L) hist[[length(hist)]]$a %||% "" else ""
      if (!nzchar(trimws(advice))) {
        shiny::showNotification(i18n$t("regen_comment_no_advice"), type = "warning")
        return()
      }
      cur <- regen_comments_rv()
      for (ug in sel) {
        cur[[ug]] <- advice
        shiny::updateTextAreaInput(session, .regen_comment_key(ug), value = advice)
      }
      regen_comments_rv(cur)
      shiny::showNotification(sprintf(i18n$t("regen_comment_inserted_fmt"), length(sel)),
        type = "message", duration = 4)
    })


    # Fiche(s) parcelle : une par UGF selectionnee (multi-selection). Les lignes
    # viennent de la MEME `regen_table_df()` que le tableau, l'ordre suit la
    # selection courante (`selected_ug_rv`, alimentee carte + table).
    output$parcel_sheet <- shiny::renderUI({
      df <- tryCatch(regen_table_df(), error = function(e) NULL)
      if (is.null(df)) return(htmltools::div(class = "text-muted fst-italic",
                                             i18n$t("regen_need_project")))
      sel <- selected_ug_rv()
      if (length(sel) == 0L) {
        return(htmltools::div(class = "text-muted fst-italic", i18n$t("regen_select_ug")))
      }
      fields <- c("indice_priorite_regen", "sensibilite", "njstress",
        "istress", "deb_stress", "rew_min", "d_tmax", "d_vpd", "couverture_pct")
      # Classement top-3 des essences (spec 039) : calcule une fois, filtre par UGF.
      rk <- tryCatch(species_ranking(), error = function(e) NULL)
      one_sheet <- function(row) {
        fs <- intersect(fields, names(row))
        ug <- if ("ug_id" %in% names(row)) as.character(row$ug_id) else ""
        # Zone de commentaire editable par UGF (persistee). Lecture ISOLEE pour
        # ne pas re-rendre la fiche a chaque frappe (sinon le curseur saute) ;
        # le bouton d'insertion IA passe par updateTextAreaInput (pas de re-render).
        key <- .regen_comment_key(ug)
        comment_zone <- htmltools::div(class = "mt-1 mb-3",
          htmltools::tags$label(class = "form-label small fw-bold mb-1",
            `for` = ns(key), i18n$t("regen_comment_label")),
          shiny::textAreaInput(ns(key), label = NULL,
            value = shiny::isolate(regen_comments_rv())[[ug]] %||% "",
            placeholder = i18n$t("regen_comment_placeholder"),
            rows = 4, width = "100%", resize = "vertical"))
        htmltools::tagList(
          htmltools::tags$table(class = "table table-sm mb-2",
            htmltools::tags$caption(class = "fw-bold text-body",
              sprintf("%s %s", i18n$t("regen_table_card_title"), ug)),
            lapply(fs, function(f) htmltools::tags$tr(
              htmltools::tags$th(i18n$t(paste0("regen_col_",
                switch(f, indice_priorite_regen = "indice", sensibilite = "sensibilite",
                  njstress = "njstress", istress = "istress", deb_stress = "deb_stress",
                  rew_min = "rew_min", d_tmax = "dtmax", d_vpd = "dvpd",
                  couverture_pct = "couverture", f)))),
              htmltools::tags$td(format(row[[f]], digits = 3))))),
          .regen_species_ranking_ui(rk, ug, i18n,
                                    tmin = .regen_tmin_of(rv$result, ug)),
          comment_zone)
      }
      rows <- which(as.character(df$ug_id) %in% sel)
      if (length(rows) == 0L) {
        return(htmltools::div(class = "text-muted fst-italic", i18n$t("regen_select_ug")))
      }
      # Bouton unique : insere le dernier conseil IA dans TOUTES les UGF selectionnees.
      insert_btn <- htmltools::div(class = "mb-2",
        shiny::actionButton(ns("regen_comment_insert_ai"),
          i18n$t("regen_comment_insert_ai"),
          # Insere un conseil GENERE : meme accent que les autres surfaces IA.
          icon = bsicons::bs_icon("stars"),
          class = "btn-sm btn-ia"))
      htmltools::tagList(insert_btn,
        htmltools::div(class = "row",
          lapply(rows, function(i) htmltools::div(class = "col-md-6",
            one_sheet(df[i, , drop = FALSE])))))
    })

    # --- Export GPKG (sect.7) -------------------------------------------------
    # --- Envoyer vers Terrain : centro\u00efdes des UGF (s\u00e9lection ou toutes) vers la
    # couche \u00ab regeneration \u00bb du samples.gpkg (parit\u00e9 Plan d'actions). Rafra\u00eechit
    # mod_sampling via app_state$samples_refresh.
    shiny::observeEvent(input$export_terrain, {
      # Le toast bas-droite est affiche client-side (onclick) ; on le masque a la
      # fin de l'operation quel que soit le chemin (succes, garde, erreur).
      on.exit(session$sendCustomMessage("nemetonHideDownloadToast", list()), add = TRUE)
      if (deny_if_readonly(app_state, i18n)) return()
      project <- app_state$current_project
      res <- rv$result
      if (is.null(project) || is.null(res) || !inherits(res, "sf") || nrow(res) == 0L) {
        shiny::showNotification(i18n$t("regen_export_terrain_empty"), type = "warning")
        return()
      }
      ids <- as.character(res$ug_id)
      sel <- selected_ug_rv()
      keep <- if (length(sel) > 0L) which(ids %in% sel) else seq_along(ids)
      if (length(keep) == 0L) {
        shiny::showNotification(i18n$t("regen_export_terrain_empty"), type = "warning")
        return()
      }
      sub <- res[keep, , drop = FALSE]
      centroids <- tryCatch(
        suppressWarnings(sf::st_centroid(sf::st_geometry(sub))),
        error = function(e) NULL)
      if (is.null(centroids)) {
        shiny::showNotification(i18n$t("regen_export_terrain_failed"), type = "error")
        return()
      }
      dropped <- sf::st_drop_geometry(sub)
      num_col <- function(nm) if (nm %in% names(dropped)) as.numeric(dropped[[nm]]) else rep(NA_real_, nrow(sub))
      df <- data.frame(
        plot_id = paste0("regen_", as.character(sub$ug_id)),
        ug_id = as.character(sub$ug_id),
        indice_priorite = num_col("indice_priorite_regen"),
        sensibilite = num_col("sensibilite"),
        rang = num_col("rang_sensibilite"),
        stringsAsFactors = FALSE)
      sf_pts <- sf::st_sf(df, geometry = centroids)
      ok <- tryCatch(save_samples(project$id, sf_pts, layer = "regeneration"),
        error = function(e) FALSE)
      if (isTRUE(ok)) {
        app_state$samples_refresh <- (app_state$samples_refresh %||% 0L) + 1L
        shiny::showNotification(
          sprintf(i18n$t("regen_export_terrain_ok_fmt"), nrow(sf_pts)),
          type = "message", duration = 6)
      } else {
        shiny::showNotification(i18n$t("regen_export_terrain_failed"),
          type = "error", duration = 6)
      }
    })


    output$export_gpkg <- shiny::downloadHandler(
      filename = function() {
        paste0(.project_export_slug(app_state$current_project, "nemeton"),
               "_regeneration.gpkg")
      },
      content = function(file) {
        res <- rv$result
        if (is.null(res)) {
          shiny::showNotification(i18n$t("regen_export_empty"), type = "warning")
          return(invisible(NULL))
        }
        export_regeneration_geopackage(res, file)
      }
    )

    # --- Export PDF (fiche par UGF : conditions + top-3 + commentaire) -----
    # Meme patron que le Plan d'actions : nom <slug>_regeneration.pdf, toast
    # client (nemetonShowDownloadToast) masque en on.exit, et archivage best-
    # effort dans <projet>/exports/ sur le seul chemin succes.
    output$export_pdf <- shiny::downloadHandler(
      filename = function() {
        paste0(.project_export_slug(app_state$current_project, "nemeton"),
               "_regeneration.pdf")
      },
      content = function(file) {
        i18n <- get_i18n(app_state$language)
        on.exit(session$sendCustomMessage("nemetonHideDownloadToast", list()),
                add = TRUE)
        res <- rv$result
        project <- app_state$current_project
        if (is.null(res) || is.null(project)) {
          shiny::showNotification(i18n$t("regen_export_empty"), type = "warning")
          writeLines("No data available", file)
          return()
        }
        if (!is_quarto_installed()) {
          shiny::showNotification(i18n$t("regen_export_no_quarto"), type = "warning")
          writeLines("Quarto is required for the PDF export.", file)
          return()
        }
        result <- tryCatch(
          generate_regeneration_pdf(project, res, regen_comments_rv(), file,
            language = i18n$language),
          error = function(e) {
            err_msg <- conditionMessage(e)
            cli::cli_warn("reG\u00e9n\u00e9ration PDF export failed: {err_msg}")
            shiny::showNotification(
              paste(i18n$t("regen_export_pdf_failed"), ":", err_msg),
              type = "error", duration = NULL)
            NULL
          })
        if (is.null(result)) {
          writeLines(
            c("PDF generation failed.",
              "See the in-app error toast for the underlying cause."), file)
        } else {
          # Chemin succes uniquement : archive une copie dans exports/, parite
          # avec le Plan d'actions et le rapport de synthese. Best-effort.
          .archive_regeneration_pdf(file, project)
        }
      }
    )

    # --- Persistance versionnee en base (sect.6A) -----------------------------
    shiny::observeEvent(input$persist_db, {
      on.exit(session$sendCustomMessage("nemetonHideDownloadToast", list()), add = TRUE)
      if (deny_if_readonly(app_state, i18n)) return()
      res <- rv$result
      if (is.null(res)) {
        shiny::showNotification(i18n$t("regen_export_empty"), type = "warning")
        return()
      }
      if (!is_db_configured()) {
        shiny::showNotification(i18n$t("regen_db_unavailable"), type = "warning")
        return()
      }
      pid <- tryCatch(app_state$current_project$id, error = function(e) NULL)
      ver <- tryCatch({
        con <- get_db_connection()
        on.exit(close_db_connection(con), add = TRUE)
        db_save_regeneration(con, pid, res)
      }, error = function(e) {
        shiny::showNotification(
          sprintf("%s: %s", i18n$t("error"), conditionMessage(e)), type = "error")
        NULL
      })
      if (!is.null(ver)) {
        shiny::showNotification(sprintf(i18n$t("regen_persisted"), ver), type = "message")
      }
    })

    list(result = shiny::reactive(rv$result))
  })
}


#' Display version of the reGeneration table
#'
#' Same rows, same order as `regen_table_df()` (the row -> map -> sheet link
#' relies on it); only the presentation changes: the readable UGF label replaces
#' `ug_id` in the first column (falling back to the id), numbers are rounded,
#' and column names come from the `regen_col_*` keys.
#'
#' @param df The table from `regen_table_df()`.
#' @param labels Named character vector `ug_id -> label`.
#' @param i18n An i18n object.
#' @return A data.frame.
#' @noRd
.regen_table_display <- function(df, labels, i18n) {
  out <- df
  if ("ug_id" %in% names(out)) {
    id <- as.character(out$ug_id)
    lbl <- unname(labels[id])
    out$ug_id <- ifelse(is.na(lbl) | !nzchar(lbl), id, lbl)
  }
  num <- vapply(out, is.numeric, logical(1))
  out[num] <- lapply(out[num], function(x) round(x, 2))
  cle <- c(ug_id = "ugid", priorite = "priorite", indice_priorite_regen = "indice",
           sensibilite = "sensibilite", rang_sensibilite = "rang",
           njstress = "njstress", istress = "istress", deb_stress = "deb_stress",
           rew_min = "rew_min", d_tmax = "dtmax", d_vpd = "dvpd",
           couverture_pct = "couverture")
  names(out) <- vapply(names(out), function(n)
    if (n %in% names(cle)) i18n$t(paste0("regen_col_", cle[[n]])) else n,
    character(1))
  out
}
