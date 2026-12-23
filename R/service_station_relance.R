# Relance du calcul de station depuis nemetonshiny (mission 317, ADR 0007 de
# nemetonplateforme, decisions 7/12, 9 et 13, section "Le mecanisme de relance").
#
# sylvostation est une dependance OPTIONNELLE (Suggests) : tout appel passe par
# `.sylvostation_fn()`, qui rend NULL s'il n'est pas installe. Le calcul tourne
# dans un processus separe (callr::r_bg) en `nice -n 15`, depuis le depot clone de
# sylvostation. Jamais automatique : seul le bouton, apres confirmation.

#' Fonction exportee de sylvostation, ou NULL s'il n'est pas installe
#' @noRd
.sylvostation_fn <- function(nom) {
  if (!requireNamespace("sylvostation", quietly = TRUE)) return(NULL)
  tryCatch(getExportedValue("sylvostation", nom), error = function(e) NULL)
}

#' Dossier du depot clone de sylvostation (NULL si inconnu ou absent)
#'
#' Option `nemetonshiny.sylvostation_depot`, sinon variable `SYLVOSTATION_DEPOT`.
#' Aucun chemin n'est devine.
#' @noRd
.station_depot <- function() {
  d <- getOption("nemetonshiny.sylvostation_depot", Sys.getenv("SYLVOSTATION_DEPOT", ""))
  if (!is.character(d) || length(d) != 1L || is.na(d) || !nzchar(d)) return(NULL)
  d <- path.expand(d)
  if (dir.exists(d)) d else NULL
}

#' Configurations `config*.yml` du depot (liste lue, rien devine)
#' @noRd
.station_configs <- function(depot) {
  sort(list.files(depot, pattern = "^config.*\\.yml$"))
}

#' Reglage de relance range dans le projet (`station/relance.json`)
#' @return list(config, store), champs NULL si absents.
#' @noRd
station_relance_reglage <- function(project_path) {
  f <- file.path(project_path, "station", "relance.json")
  r <- if (file.exists(f)) tryCatch(jsonlite::read_json(f), error = function(e) NULL)
  list(config = if (is.character(r$config) && nzchar(r$config[1])) r$config[1],
       store = if (is.character(r$store) && nzchar(r$store[1])) r$store[1])
}

#' @noRd
station_relance_ecrire_reglage <- function(project_path, config, store) {
  d <- file.path(project_path, "station")
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
  .write_json_atomic(list(config = config, store = store), file.path(d, "relance.json"),
                     auto_unbox = TRUE, pretty = TRUE)
  invisible(TRUE)
}

#' Configuration proposee : reglage du projet, puis SYLVOSTATION_CONFIG, puis config.yml
#' @noRd
.station_config_propose <- function(project_path = NULL) {
  r <- if (is.null(project_path)) NULL else station_relance_reglage(project_path)$config
  e <- Sys.getenv("SYLVOSTATION_CONFIG", "")
  o <- getOption("nemetonshiny.sylvostation_config", "")
  for (c in list(r, e, o)) if (is.character(c) && length(c) == 1L && !is.na(c) && nzchar(c)) return(basename(c))
  "config.yml"
}

#' Magasin targets : reglage du projet, sinon cle `store` de la configuration, sinon `_targets`
#' @noRd
.station_store_choisi <- function(depot, config, project_path = NULL) {
  r <- if (is.null(project_path)) NULL else station_relance_reglage(project_path)$store
  if (!is.null(r)) return(r)
  f <- file.path(depot, config)
  y <- if (file.exists(f)) tryCatch(yaml::read_yaml(f), error = function(e) NULL)
  if (is.list(y) && is.character(y$store) && length(y$store) == 1L && nzchar(y$store)) return(y$store)
  "_targets"
}

#' Chemin absolu du magasin targets (relatif au depot sinon)
#' @noRd
.station_store_abs <- function(depot, store) {
  if (grepl("^(/|[A-Za-z]:)", store)) store else file.path(depot, store)
}

#' Le script `nice` (sh) n'existe que sous Linux/macOS
#' @noRd
.station_os_ok <- function() .Platform$OS.type == "unix"

#' Cette session a-t-elle un processus de station (vivant ou a finaliser) ?
#' @noRd
.station_suivi <- function(project_id) exists(project_id, envir = .station_procs, inherits = FALSE)

#' Un calcul de station vivant est-il suivi par CETTE session ?
#'
#' Seul un objet callr vivant compte : un numero de processus lu dans le fichier
#' de travail peut, apres redemarrage, designer un autre processus.
#' @noRd
.station_actif <- function(project_id) {
  if (!exists(project_id, envir = .station_procs, inherits = FALSE)) return(FALSE)
  px <- get(project_id, envir = .station_procs, inherits = FALSE)
  isTRUE(tryCatch(px$is_alive(), error = function(e) FALSE))
}

# Registre des processus lances par cette session (cle : identifiant du projet).
.station_procs <- new.env(parent = emptyenv())

#' Verifie, avant tout lancement, ce qu'il faut ; dit chaque manque (FR/EN)
#'
#' @param config Fichier `config*.yml` du depot (NULL : proposition du projet).
#' @return list(ok, raisons, avertissements, depot, config, configs, ser, store).
#' @noRd
station_relance_prerequis <- function(i18n, project_path = NULL, project_id = NULL, config = NULL) {
  raisons <- character(0)
  vide <- function() list(ok = FALSE, raisons = raisons, avertissements = character(0),
                          configs = character(0))
  if (!.station_os_ok()) {
    raisons <- c(raisons, i18n$t("station_rel_pre_os"))
    return(vide())
  }
  if (!is.null(project_id) && .station_actif(project_id)) {
    raisons <- c(raisons, i18n$t("station_rel_pre_occupe"))
  } else if (!is.null(project_path)) {
    # Un AUTRE travail (calcul, rapport...) tourne : un calcul de station attend.
    job <- .mcp_job_read(project_path)
    if (!identical(job$type, "station") && .mcp_job_running(job)) {
      raisons <- c(raisons, i18n$t("station_rel_pre_occupe"))
    }
  }
  check <- .sylvostation_fn("check_station_prereqs")
  if (is.null(check) || is.null(.sylvostation_fn("run_station"))) {
    raisons <- c(raisons, i18n$t("station_rel_pre_paquet"))
    return(vide())
  }
  depot <- .station_depot()
  if (is.null(depot)) {
    raisons <- c(raisons, i18n$t("station_rel_pre_depot_inconnu"))
    return(vide())
  }
  configs <- .station_configs(depot)
  config <- basename(config %||% .station_config_propose(project_path))
  pre <- tryCatch(check(depot, config), error = function(e) e)
  avert <- character(0)
  ser <- NA_character_
  if (inherits(pre, "error")) {
    cause <- sub("^sylvostation_prerequis_", "",
                 grep("^sylvostation_prerequis_", class(pre), value = TRUE)[1])
    cle <- if (!is.na(cause) && cause %in% c("depot", "script", "config", "sylvigenese", "targets")) {
      paste0("station_rel_pre_", cause)
    } else NULL
    raisons <- c(raisons, if (!is.null(cle)) sprintf(i18n$t(cle), conditionMessage(pre))
                 else sprintf(i18n$t("station_rel_pre_autre"), conditionMessage(pre)))
  } else {
    avert <- as.character(pre$avertissements %||% character(0))
    ser <- as.character(pre$cfg$ser_code %||% NA_character_)[1]
    actif <- if (is.null(project_path)) NULL else tryCatch(lire_livrable_station(project_path), error = function(e) NULL)
    ser_actif <- as.character(actif$contrat$ser %||% NA_character_)[1]
    if (!is.na(ser) && !is.na(ser_actif) && !identical(ser, ser_actif)) {
      raisons <- c(raisons, sprintf(i18n$t("station_rel_pre_ser"), config, ser, ser_actif))
    }
  }
  list(ok = !length(raisons), raisons = raisons, avertissements = avert, depot = depot,
       config = config, configs = configs, ser = ser,
       store = .station_store_choisi(depot, config, project_path))
}

#' Wrapper executable `nice -n 15 R` passe a callr (option `arch` = chemin)
#' @noRd
.station_wrapper_nice <- function(dir = tempdir()) {
  f <- file.path(dir, "R-nice15")
  writeLines(c("#!/bin/sh", sprintf("exec nice -n 15 '%s' \"$@\"", file.path(R.home("bin"), "R"))), f)
  Sys.chmod(f, "0755")
  f
}

#' Lance le calcul dans un processus separe (injectable en test)
#' @noRd
.station_spawn <- function(depot, config, store, log) {
  func <- function(depot, config, store) {
    sylvostation::run_station(depot, config, store = store)
  }
  callr::r_bg(func, args = list(depot = depot, config = config, store = store),
              arch = .station_wrapper_nice(), stdout = log, stderr = "2>&1",
              supervise = TRUE)
}

#' Lance le calcul de station d'un projet (apres prerequis et confirmation)
#'
#' Un seul calcul a la fois par projet (`data/compute_job.json`).
#' @return Le travail enregistre (liste).
#' @noRd
station_relance_lancer <- function(project_id, i18n, config = NULL) {
  path <- get_project_path(project_id)
  if (is.null(path)) stop(i18n$t("station_pas_de_projet"), call. = FALSE)
  pre <- station_relance_prerequis(i18n, path, project_id, config)
  if (!pre$ok) stop(paste(pre$raisons, collapse = " "), call. = FALSE)
  station_relance_ecrire_reglage(path, pre$config, pre$store)
  store <- .station_store_abs(pre$depot, pre$store)
  log <- file.path(path, "data", "compute_station.log")
  dir.create(dirname(log), showWarnings = FALSE, recursive = TRUE)
  job <- list(job_id = paste0(format(Sys.time(), "%Y%m%d%H%M%S"), "-station"),
              type = "station", statut = "lancement", source = "app",
              lance_a = .mcp_now(), log = log, store = store, depot = pre$depot,
              config = pre$config, ser = pre$ser)
  .mcp_job_write(path, job)
  px <- tryCatch(.station_spawn(pre$depot, pre$config, pre$store, log),
                 error = function(e) {
                   job$statut <- "echec"
                   job$erreur <- conditionMessage(e)
                   job$fin_a <- .mcp_now()
                   .mcp_job_write(path, job)
                   stop(e)
                 })
  assign(project_id, px, envir = .station_procs)
  job$pid <- as.integer(px$get_pid())
  job$statut <- "en_cours"
  .mcp_job_write(path, job)
  job
}

#' Progression du calcul (cibles terminees / totales), journal visible
#' @return list(etat, terminees, total, journal) ; etat "absent" si rien ne tourne.
#' @noRd
station_relance_progression <- function(project_id, lignes_journal = 8L) {
  path <- get_project_path(project_id)
  job <- if (is.null(path)) NULL else .mcp_job_read(path)
  if (is.null(job) || !identical(job$type, "station")) {
    return(list(etat = "absent", terminees = 0L, total = 0L, journal = character(0)))
  }
  prog <- .sylvostation_fn("station_progress")
  p <- if (is.null(prog) || is.null(job$store)) NULL else tryCatch(prog(job$store), error = function(e) NULL)
  jr <- character(0)
  if (!is.null(job$log) && file.exists(job$log)) {
    jr <- utils::tail(tryCatch(readLines(job$log, warn = FALSE), error = function(e) character(0)),
                      lignes_journal)
  }
  list(etat = job$statut %||% "absent", terminees = as.integer(p$terminees %||% 0L),
       total = as.integer(p$total %||% 0L), journal = jr)
}

#' Annule le calcul : arrete SEULEMENT le processus lance, par son identifiant
#'
#' Jamais par motif de nom. Le livrable actif n'est pas touche.
#' @return TRUE si un processus a ete arrete.
#' @noRd
station_relance_annuler <- function(project_id) {
  path <- get_project_path(project_id)
  job <- if (is.null(path)) NULL else .mcp_job_read(path)
  if (is.null(job) || !identical(job$type, "station")) return(FALSE)
  if (!exists(project_id, envir = .station_procs, inherits = FALSE)) return(FALSE)
  px <- get(project_id, envir = .station_procs, inherits = FALSE)
  tue <- isTRUE(tryCatch({ px$kill_tree(); TRUE },
                         error = function(e) tryCatch({ px$kill(); TRUE }, error = function(e2) FALSE)))
  rm(list = project_id, envir = .station_procs)
  job$statut <- "annule"
  job$fin_a <- .mcp_now()
  .mcp_job_write(path, job)
  tue
}

#' A appeler a intervalle regulier : si le processus a fini, importe le resultat
#'
#' Succes : import par `importer_livrable_station()` (validation du contrat,
#' copie, decoupe, `synth_` refuses, moyennes par UGF, ancien range dans
#' `anciens/`). Echec du calcul ou de l'import : message clair, livrable actif
#' intact.
#' @param ugf UGF du projet (sf) ; lues dans le projet si NULL.
#' @return NULL si rien a signaler (pas de calcul, ou encore en cours) ; sinon
#'   list(statut = "termine"|"echec", res, message).
#' @noRd
station_relance_finaliser <- function(project_id, i18n, ugf = NULL) {
  path <- get_project_path(project_id)
  job <- if (is.null(path)) NULL else .mcp_job_read(path)
  if (is.null(job) || !identical(job$type, "station") ||
      !(job$statut %||% "") %in% c("lancement", "en_cours")) return(NULL)
  px <- if (exists(project_id, envir = .station_procs, inherits = FALSE)) {
    get(project_id, envir = .station_procs, inherits = FALSE)
  }
  if (is.null(px)) {
    # Calcul d'une session precedente, mort sans qu'on ait pu le suivre.
    return(.station_relance_clore(path, job, "echec", i18n$t("station_rel_perdu")))
  }
  if (isTRUE(px$is_alive())) return(NULL)
  rm(list = project_id, envir = .station_procs)
  sortie <- tryCatch(px$get_result(), error = function(e) e)
  if (inherits(sortie, "error")) {
    return(.station_relance_clore(path, job, "echec", conditionMessage(sortie)))
  }
  contrat <- sortie$contrat
  if (is.null(contrat) || length(contrat) != 1L || is.na(contrat) || !file.exists(contrat)) {
    raison <- attr(contrat, "raison") %||% ""
    return(.station_relance_clore(path, job, "echec",
                                  paste(i18n$t("station_rel_sans_contrat"), raison)))
  }
  res <- tryCatch({
    if (is.null(ugf)) ugf <- .station_ugf_projet(project_id)
    if (is.null(ugf)) stop(i18n$t("station_pas_d_ugf"), call. = FALSE)
    importer_livrable_station(contrat, ugf, path)
  }, error = function(e) e)
  if (inherits(res, "error")) {
    return(.station_relance_clore(path, job, "echec", station_message_erreur(res, i18n)))
  }
  .station_relance_clore(path, job, "termine", NULL, res)
}

#' @noRd
.station_relance_clore <- function(path, job, statut, message = NULL, res = NULL) {
  job$statut <- statut
  job$fin_a <- .mcp_now()
  if (!is.null(message)) job$erreur <- message
  .mcp_job_write(path, job)
  list(statut = statut, res = res, message = message)
}
