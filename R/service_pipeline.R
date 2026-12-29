#' Chained-run orchestration ("Tout calculer")
#'
#' @description
#' Application-level state machine that runs every engine of the app one after
#' another, then the AI generations, and reports what happened.
#'
#' Deliberately Shiny-free: the whole decision logic (what runs next, what is
#' skipped, what the final report says) is plain data so it can be tested
#' without a session. `mod_pipeline.R` holds the UI and the signalling; the
#' engines themselves stay where they are, in their own modules.
#'
#' Why signalling rather than calling the engines directly: each engine is an
#' `ExtendedTask` defined inside its module's server, and its arguments are
#' built from that tab's inputs (selected engines, buffer, corrected network,
#' S2 period...). An outside orchestrator would have to duplicate all of it and
#' would drift the day a tab gains an option. Instead the orchestrator posts a
#' request on `app_state` and the owning module launches its own engine through
#' the very code path its button uses.
#'
#' @name service_pipeline
#' @keywords internal
NULL


# =============================================================================
# Registre des etapes
# =============================================================================

#' Ordered registry of the chained run
#'
#' `id` is the contract between the orchestrator and the module that answers
#' it. `module` is informational (reports, debugging). `label` is the i18n key
#' shown in the progress panel and the final report.
#'
#' The order encodes what depends on what: the indicators come first (every
#' other view reads them), the AI generations come last (they summarise
#' everything above). Between the two, the engines are independent - the
#' ordering there is the reading order of the tabs.
#'
#' @noRd
PIPELINE_STEPS <- list(
  list(id = "indicateurs",     module = "home",          label = "pipeline_step_indicateurs"),
  # Correction LiDAR du reseau (~2-3 h) AVANT l'analyse : celle-ci consomme le
  # reseau corrige des qu'il existe sur disque. L'inverse produirait une analyse
  # sur reseau brut, puis une correction dont plus rien ne se servirait du run.
  list(id = "accessibilite_correction", module = "accessibility", label = "pipeline_step_accessibilite_correction"),
  list(id = "accessibilite",   module = "accessibility", label = "pipeline_step_accessibilite"),
  list(id = "desserte",        module = "desserte",      label = "pipeline_step_desserte"),
  # Typage du reseau : calcul metier a part entiere (volume mobilisable,
  # classes de desserte), pas un simple affichage - et il lit le cache que le
  # moteur vient de remplir, d'ou sa place juste apres.
  list(id = "desserte_typage", module = "desserte",      label = "pipeline_step_desserte_typage"),
  list(id = "desserte_integrite", module = "desserte",   label = "pipeline_step_desserte_integrite"),
  # reGeneration en TROIS temps, dans l'ordre que suit l'utilisateur a la main.
  # Ce n'est pas un decoupage cosmetique : `eobs_task` DETERMINE les annees
  # moyenne / canicule et les pousse dans les champs que le moteur lira ensuite.
  # Lancer le moteur seul le ferait tourner sur les valeurs par defaut codees en
  # dur (2018 / 2022), sans que rien ne le signale. Le gel R7 vient ensuite : il
  # enrichit le resultat courant, et `.regen_attach_r7()` reporte sa couche sur
  # le resultat du moteur - c'est justement le cas " analyse relancee apres R7 "
  # que ce helper couvre.
  list(id = "regen_annees",    module = "regeneration",  label = "pipeline_step_regen_annees"),
  # Precipitations et temperature moyenne E-OBS : deux telechargements CDS
  # d'environ 4,3 Go chacun (cache global, partage entre projets). Places APRES la detection des annees, qui les
  # borne, et avant le gel et le moteur, qui les consomment.
  list(id = "regen_eobs_rr",   module = "regeneration",  label = "pipeline_step_regen_eobs_rr"),
  list(id = "regen_eobs_tg",   module = "regeneration",  label = "pipeline_step_regen_eobs_tg"),
  list(id = "regen_gel",       module = "regeneration",  label = "pipeline_step_regen_gel"),
  list(id = "regeneration",    module = "regeneration",  label = "pipeline_step_regeneration"),
  # Contexte climatique (spec 063) : cartes E-OBS, CHELSA et SAFRAN du rayon et
  # de la periode affiches. Independant du moteur, place apres lui parce que
  # long et sans consommateur dans la chaine ; la premiere carte E-OBS d'un
  # poste telecharge environ 8 Go.
  list(id = "regen_climat",    module = "regeneration",  label = "pipeline_step_regen_climat"),
  # Creation des zones de suivi AVANT les trois moteurs sante : ils exigent
  # tous un `zone_id`, et sans zone enregistree ils se sautent - ce qu'a montre
  # le premier run reel sur Couchey (" Aucune zone de suivi enregistree ").
  # `build_project_monitoring_zones()` est en upsert : relancer l'etape recree
  # les zones du projet plutot que d'en accumuler.
  list(id = "sante_zone",      module = "monitoring",    label = "pipeline_step_sante_zone"),
  list(id = "sante_fast",      module = "monitoring",    label = "pipeline_step_sante_fast"),
  list(id = "sante_fordead",   module = "monitoring",    label = "pipeline_step_sante_fordead"),
  list(id = "sante_reconfort", module = "monitoring",    label = "pipeline_step_sante_reconfort"),
  # ICD (indicateur composite de decoloration) : lit le cache Sentinel-2 que
  # l'ingest FAST remplit, d'ou sa place apres lui ; independant des deux autres.
  list(id = "sante_icd",       module = "monitoring",    label = "pipeline_step_sante_icd"),
  # Carte des evenements (mission 387) : croise l'ICD et les images de FAST.
  list(id = "sante_evenements", module = "monitoring",   label = "pipeline_step_sante_evenements"),
  list(id = "ia_synthese",     module = "synthesis",     label = "pipeline_step_ia_synthese"),
  list(id = "ia_plan",         module = "action_plan",   label = "pipeline_step_ia_plan")
)

#' Statuts d'etape
#'
#' `skipped` n'est PAS une erreur : c'est un module qui declare, en toute
#' connaissance de cause, qu'il n'a pas de quoi tourner (pas de zone monitoring
#' enregistree, pas de periode Sentinel-2, moteur non installe). Les distinguer
#' est ce qui rend le rapport final lisible - " 3 sautees faute de
#' configuration " ne se lit pas comme " 3 en echec ".
#' @noRd
PIPELINE_STATUSES <- c("pending", "running", "ok", "error", "skipped", "cancelled")

#' All step ids, in run order
#' @noRd
pipeline_all_step_ids <- function() {
  vapply(PIPELINE_STEPS, function(s) s$id, character(1))
}

#' Look a step up by id
#' @noRd
pipeline_step_def <- function(step_id) {
  for (s in PIPELINE_STEPS) if (identical(s$id, step_id)) return(s)
  NULL
}


#' Count the indicators and families computed on a project
#'
#' The count is read from the project data, never hard-coded: it varies with
#' the sources (conditional indicators of the core). `_norm` twins are not
#' indicators of their own; a family counts when at least one of its columns
#' (long name or short code) is present.
#'
#' @param data A data.frame / sf of indicators, or `NULL`.
#' @param familles Family table (defaults to `INDICATOR_FAMILIES`).
#' @param attendus Character vector of indicator function names the
#'   computation runs (`list_available_indicators()`), or `NULL`. When given,
#'   the count IS this list (what the step will compute, same source as the
#'   progress panel) whatever columns the data already holds; when `NULL`,
#'   the count is read from the data columns.
#' @return `list(n, familles)`; `n` is `NA_integer_` when nothing is computed.
#' @noRd
.pipeline_compte_indicateurs <- function(data, familles = INDICATOR_FAMILIES,
                                         attendus = NULL) {
  vide <- list(n = NA_integer_, familles = length(familles))
  if (!is.null(attendus)) {
    # Mission 220 : on annonce ce que l'etape CALCULE (meme liste que le
    # panneau « Calcul en cours »), pas ce que les donnees contiennent deja.
    attendus <- unique(as.character(unlist(attendus)))
    if (length(attendus) == 0L) return(vide)
    nb_fam <- sum(vapply(familles, function(f) {
      any(attendus %in% c(f$column_names, f$indicators))
    }, logical(1)))
    return(list(n = length(attendus), familles = as.integer(nb_fam)))
  }
  if (is.null(data) || !is.data.frame(data)) return(vide)
  cols <- tryCatch({
    d <- if (inherits(data, "sf")) sf::st_drop_geometry(data) else data
    get_indicator_cols(d)
  }, error = function(e) character(0))
  cols <- unique(sub("_norm$", "", cols))
  if (length(cols) == 0L) return(vide)
  nb_fam <- sum(vapply(familles, function(f) {
    any(c(f$indicators, f$column_names) %in% cols)
  }, logical(1)))
  list(n = length(cols), familles = as.integer(nb_fam))
}

#' Indicator count of the current project (data frame read from the project)
#' @noRd
.pipeline_compte_projet <- function(project) {
  data <- .pipeline_donnees_projet(project)
  attendus <-tryCatch(list_available_indicators(project$metadata),
                       error = function(e) NULL)
  .pipeline_compte_indicateurs(data, attendus = attendus)
}

#' Note du rapport : B5 non calculable faute de nuage de points
#'
#' B5 reste annonce par `list_available_indicators()` (decision de Pascal du
#' 2026-12-10, mission 222) : le nuage est telecharge PENDANT le calcul, la
#' liste ne peut pas savoir avant. Le rapport dit apres coup pourquoi B5 est
#' vide, quand le coeur l'a marque `skipped_no_lidar` (`.b5_status`).
#'
#' @param data data.frame / sf des indicateurs du projet, ou `NULL`.
#' @return La cle i18n `pipeline_b5_sans_nuage`, ou `NULL`.
#' @noRd
.pipeline_note_b5 <- function(data) {
  if (is.null(data) || !is.data.frame(data) || !".b5_status" %in% names(data)) {
    return(NULL)
  }
  if (any(as.character(data[[".b5_status"]]) %in% "skipped_no_lidar")) {
    "pipeline_b5_sans_nuage"
  } else NULL
}

#' Indicators data of the current project (in memory, else from disk)
#' @noRd
.pipeline_donnees_projet <- function(project) {
  data <- project$indicators
  if (!is.data.frame(data) && !is.null(project$id)) {
    data <- tryCatch(load_indicators(project$id), error = function(e) NULL)
  }
  data
}

#' Short path to force recomputing the indicators only
#'
#' Built from the i18n labels of the box, so the message cannot drift from
#' the screen: "Run everything" > tick only "Indicators" > "Force ...".
#'
#' @param i18n i18n object.
#' @noRd
.pipeline_chemin_recalcul <- function(i18n) {
  sprintf(i18n$t("pipeline_chemin_recalcul"),
          i18n$t("pipeline_button"), i18n$t("pipeline_step_indicateurs"),
          i18n$t("pipeline_forcer"), i18n$t("pipeline_indicateurs_seuls"))
}

#' Display label of a pipeline step
#'
#' Only the `indicateurs` step carries a count; every other label is the plain
#' translated key.
#'
#' @param i18n i18n object.
#' @param label i18n key of the step.
#' @param compte Result of `.pipeline_compte_indicateurs()` (or `NULL`).
#' @noRd
pipeline_step_label <- function(i18n, label, compte = NULL) {
  base <- i18n$t(label)
  if (!identical(label, "pipeline_step_indicateurs") || is.null(compte)) {
    return(base)
  }
  fam <- sprintf(i18n$t(if (identical(as.integer(compte$familles), 1L))
    "pipeline_ind_famille_un" else "pipeline_ind_famille_n"), compte$familles)
  if (is.na(compte$n)) return(sprintf("%s (%s)", base, fam))
  ind <- sprintf(i18n$t(if (identical(as.integer(compte$n), 1L))
    "pipeline_ind_indicateur_un" else "pipeline_ind_indicateur_n"), compte$n)
  sprintf("%s (%s, %s)", base, ind, fam)
}


# =============================================================================
# Etat d'un run
# =============================================================================

#' Start a new chained run
#'
#' @param step_ids Character. Steps to run, in `PIPELINE_STEPS` order. Unknown
#'   ids are dropped rather than aborting the run: a stale bookmark or an old
#'   saved scope must not make the button unusable.
#' @param profil Character. Expert profile applied to every AI generation.
#' @param project The project the run belongs to (`$id`, `$path`), or NULL.
#' @return A run state (plain list).
#' @noRd
pipeline_new_run <- function(step_ids = pipeline_all_step_ids(), profil = NULL,
                             project = NULL, forcer = FALSE) {
  connus <- pipeline_all_step_ids()
  step_ids <- intersect(connus, step_ids)   # intersect() impose l'ordre du registre
  list(
    run_id  = sprintf("run_%s_%s", format(Sys.time(), "%Y%m%d%H%M%S"),
                      paste(sample(letters, 4, replace = TRUE), collapse = "")),
    # Le run appartient au projet qui l'a lance : ses etapes ne doivent pas
    # partir sur un autre projet ouvert entre-temps, ni son etat s'ecrire
    # dans le dossier de cet autre projet.
    project_id   = project$id %||% NULL,
    project_path = project$path %||% NULL,
    profil  = profil,
    # Case " Forcer le recalcul " : les etapes ignorent leur cle " a jour ".
    forcer  = isTRUE(forcer),
    steps   = step_ids,
    index   = 1L,
    results = stats::setNames(vector("list", length(step_ids)), step_ids),
    started = Sys.time(),
    ended   = NULL
  )
}

#' Id of the step awaiting execution, or NULL when the run is over
#' @noRd
pipeline_current_step <- function(state) {
  if (is.null(state) || length(state$steps) == 0L) return(NULL)
  if (state$index > length(state$steps)) return(NULL)
  state$steps[[state$index]]
}

#' Is the run finished?
#' @noRd
pipeline_is_done <- function(state) {
  is.null(pipeline_current_step(state))
}

#' Record the outcome of a step and move to the next one
#'
#' Records under the step's OWN id rather than at the current index: a late
#' answer from a step already recorded (a module answering twice, a stale
#' reply from a previous run) must not overwrite its successor's result nor
#' shift the cursor. An id outside the run is ignored.
#'
#' @param state Run state.
#' @param step_id Character. Step that just finished.
#' @param status One of `PIPELINE_STATUSES`.
#' @param message Character or NULL. Shown verbatim in the report.
#' @return The updated state.
#' @noRd
pipeline_record <- function(state, step_id, status = "ok", message = NULL) {
  if (is.null(state)) return(state)

  # Les trois rejets ci-dessous etaient MUETS. Or ils sont le mode de
  # defaillance decrit en tete de ce fichier : une reponse qui n'avance pas le
  # curseur laisse la chaine " en cours " pour toujours, sans rien afficher.
  # Le 2026-09-16, un run d'Aumur est reste bloque sur une etape alors que tout
  # le travail avait abouti - et l'etat vivant en memoire, il n'est rien reste
  # a lire. Ces avertissements sont la trace qui manquait.
  courante <- pipeline_current_step(state)

  if (!step_id %in% state$steps) {
    cli::cli_warn(c(
      "Pipeline: reponse pour une etape hors run : {.val {step_id}}.",
      i = "Etape courante : {.val {courante %||% 'aucune (run termine)'}}.",
      i = "Reponse ignoree, le curseur ne bouge pas."
    ))
    return(state)
  }
  if (!status %in% PIPELINE_STATUSES) status <- "error"

  deja <- state$results[[step_id]]
  if (!is.null(deja) && !identical(deja$status, "running")) {
    cli::cli_warn(c(
      "Pipeline: seconde reponse pour {.val {step_id}}, deja tranchee \
       en {.val {deja$status}}.",
      i = "Etape courante : {.val {courante %||% 'aucune (run termine)'}}.",
      i = "Reponse ignoree, le curseur ne bouge pas."
    ))
    return(state)   # deja tranchee : une reponse tardive ne rejoue pas
  }
  if (!identical(courante, step_id)) {
    cli::cli_warn(c(
      "Pipeline: {.val {step_id}} repond hors de son tour.",
      i = "Etape courante : {.val {courante %||% 'aucune (run termine)'}}.",
      i = "Le resultat est enregistre mais le curseur RESTE sur l'etape \
           courante - la chaine ne progressera plus tant que celle-ci n'aura \
           pas repondu."
    ))
  }

  state$results[[step_id]] <- list(
    status  = status,
    message = message,
    started = if (!is.null(deja)) deja$started else Sys.time(),
    ended   = Sys.time()
  )

  # N'avancer que si c'est bien l'etape courante qui vient de repondre.
  if (identical(pipeline_current_step(state), step_id)) {
    state$index <- state$index + 1L
    if (pipeline_is_done(state)) state$ended <- Sys.time()
  }
  state
}

#' Mark the current step as started
#' @noRd
pipeline_mark_running <- function(state) {
  cur <- pipeline_current_step(state)
  if (is.null(cur)) return(state)
  state$results[[cur]] <- list(status = "running", message = NULL,
                               started = Sys.time(), ended = NULL)
  state
}

#' Must cancelling this run also stop the reGeneration engine?
#'
#' TRUE when the run is still open and its current step is `regeneration`: the
#' engine lives in a background worker that `pipeline_cancel()` does not reach.
#' Call it BEFORE `pipeline_cancel()` (which moves the cursor past the end).
#' @noRd
pipeline_arret_moteur_requis <- function(state) {
  if (is.null(state) || pipeline_is_done(state)) return(FALSE)
  identical(pipeline_current_step(state), "regeneration")
}

#' Cancel the run: everything not yet decided becomes `cancelled`
#' @noRd
pipeline_cancel <- function(state) {
  if (is.null(state)) return(state)
  for (id in state$steps) {
    r <- state$results[[id]]
    if (is.null(r) || identical(r$status, "running")) {
      state$results[[id]] <- list(status = "cancelled", message = NULL,
                                  started = if (is.null(r)) NULL else r$started,
                                  ended = Sys.time())
    }
  }
  state$index <- length(state$steps) + 1L
  state$ended <- Sys.time()
  state
}


# =============================================================================
# Rapport
# =============================================================================

#' Tabular report of a run
#'
#' @param state Run state.
#' @return A data.frame with one row per step: `step_id`, `label` (i18n key),
#'   `status`, `message`, `seconds`.
#' @noRd
pipeline_report <- function(state) {
  vide <- data.frame(step_id = character(0), label = character(0),
                     status = character(0), message = character(0),
                     seconds = numeric(0), stringsAsFactors = FALSE)
  if (is.null(state) || length(state$steps) == 0L) return(vide)

  lignes <- lapply(state$steps, function(id) {
    r   <- state$results[[id]]
    def <- pipeline_step_def(id)
    secs <- if (!is.null(r) && !is.null(r$started) && !is.null(r$ended)) {
      as.numeric(difftime(r$ended, r$started, units = "secs"))
    } else NA_real_
    data.frame(
      step_id = id,
      label   = if (is.null(def)) id else def$label,
      status  = if (is.null(r)) "pending" else r$status,
      message = if (is.null(r) || is.null(r$message)) NA_character_ else as.character(r$message)[1],
      seconds = secs,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, lignes)
}

#' Longest a step may stay silent before the watchdog fails it
#'
#' A module that never answers used to block the chain forever. Engines that
#' legitimately run for hours (indicators, accessibility, road design,
#' reGeneration, health engines) get 24 h; the short steps 2 h. Option
#' `nemetonshiny.pipeline_timeout_h` overrides both (hours).
#'
#' @param step_id Character.
#' @return Seconds.
#' @noRd
pipeline_step_timeout_s <- function(step_id) {
  h <- getOption("nemetonshiny.pipeline_timeout_h", NULL)
  if (is.numeric(h) && length(h) == 1L && is.finite(h) && h > 0) return(h * 3600)
  courtes <- c("regen_annees", "regen_gel", "sante_zone", "ia_synthese", "ia_plan")
  if (step_id %in% courtes) 2 * 3600 else 24 * 3600
}

#' Count of each status in a run
#' @noRd
pipeline_tally <- function(state) {
  rep <- pipeline_report(state)
  vapply(c("ok", "error", "skipped", "cancelled"),
         function(s) sum(rep$status == s), integer(1))
}


# =============================================================================
# Protocole orchestrateur <-> modules
# =============================================================================
#
# Deux champs de `app_state`, et rien d'autre :
#
#   app_state$pipeline_request = list(run_id, step_id, profil, ts)
#       pose par l'orchestrateur : " module proprietaire de `step_id`, lance
#       ton moteur ".
#   app_state$pipeline_answer  = list(run_id, step_id, status, message, ts)
#       pose par le module : " voila ce que ca a donne ".
#
# Regle unique et non negociable cote module : TOUT chemin de code qui a
# reconnu une requete doit finir par une reponse - succes, echec, ou `skipped`.
# Un module qui se tait bloque la chaine sur cette etape, sans rien afficher a
# l'utilisateur, et le seul recours devient le bouton d'arret. C'est le mode de
# defaillance a surveiller quand on branche un nouveau moteur.

#' Does this request target the given step?
#'
#' @param request The value of `app_state$pipeline_request` (or NULL).
#' @param step_id Character. Step owned by the calling module.
#' @return `TRUE` when the module must act on this request.
#' @noRd
pipeline_targets <- function(request, step_id) {
  !is.null(request) &&
    !is.null(request$step_id) &&
    identical(request$step_id, step_id)
}

#' Answer a pipeline request
#'
#' `run_id` travels back with the answer so the orchestrator can drop a reply
#' from a previous run - a module whose engine finishes long after the user
#' cancelled and relaunched would otherwise advance the new run by one step.
#'
#' @param app_state The shared `reactiveValues`.
#' @param request The request being answered.
#' @param status One of `PIPELINE_STATUSES`.
#' @param message Character or NULL. Shown verbatim in the report - prefer an
#'   i18n string, this reaches the user.
#' @return Invisibly `TRUE`.
#' @noRd
pipeline_answer <- function(app_state, request, status = "ok", message = NULL) {
  if (is.null(request)) return(invisible(FALSE))
  app_state$pipeline_answer <- list(
    run_id  = request$run_id,
    step_id = request$step_id,
    status  = status,
    message = message,
    ts      = Sys.time()
  )
  invisible(TRUE)
}

#' Expert profile requested for this run, if any
#'
#' @param request The value of `app_state$pipeline_request`.
#' @return Character scalar, or NULL.
#' @noRd
pipeline_profil <- function(request) {
  if (is.null(request) || is.null(request$profil)) return(NULL)
  p <- as.character(request$profil)[1]
  if (!nzchar(p)) NULL else p
}

#' Message d'echec d'une etape : traduction + cause precise
#'
#' @description
#' Le rapport du lancement enchaine ne montrait que la traduction du motif
#' (`res$reason`) ; le `detail` (vraie erreur) n'allait que dans une
#' notification invisible pendant un run. Calcule UNE fois le message, pour le
#' rapport ET la notification : `msg` + " - " + `detail` sans ANSI, tronque.
#'
#' @param msg Character. Message deja traduit.
#' @param detail Character or NULL. Cause precise ; ignoree si vide.
#' @param max Integer. Longueur maximale du detail.
#' @return Character scalar.
#' @noRd
pipeline_error_message <- function(msg, detail = NULL, max = 300L) {
  d <- tryCatch(as.character(detail)[1], error = function(e) NA_character_)
  if (is.null(detail) || length(detail) == 0L || is.na(d) || !nzchar(trimws(d))) {
    return(msg)
  }
  d <- trimws(.strip_ansi(d))
  if (nchar(d) > max) d <- paste0(substr(d, 1L, max), "\u2026")
  paste0(msg, " \u2014 ", d)
}

#' Message d'echec d'un resultat de moteur : le MOTIF precis, puis le detail
#'
#' @description
#' Un resultat d'echec porte `reason` (cle i18n du motif : `no_volume`,
#' `no_reseau`, `bad_params`...) et parfois `detail`. Le rapport du pipeline et
#' la notification de l'onglet doivent dire la meme chose : le libelle generique
#' (`defaut`) ne sert que si `reason` est absent. Un seul calcul, partage.
#'
#' @param res Liste de resultat (ou NULL).
#' @param i18n Objet i18n (`$t()`).
#' @param defaut Character. Cle i18n de repli.
#' @return Character scalar.
#' @noRd
pipeline_reason_message <- function(res, i18n, defaut) {
  reason <- tryCatch(res$reason, error = function(e) NULL) %||% defaut
  pipeline_error_message(
    i18n$t(reason), tryCatch(res$detail, error = function(e) NULL))
}

#' Message d'alerte d'une etape REUSSIE dont une couche IGN est incomplete
#'
#' @description
#' foretaccess (>= 2.6.3) perd une tuile WFS apres 3 tentatives sans faire
#' echouer l'etape : le reseau rendu est incomplet sur une partie de l'emprise.
#' Le resultat porte ces alertes (`avertissements`, cf.
#' `.capturer_alertes_tuiles()`) ; ce helper en fait UN message pour le rapport
#' du pipeline ET la notification `warning` : intitule traduit + messages
#' complets (sur une ligne, sans ANSI ; la derniere ligne porte l'erreur de l'IGN).
#'
#' @param alertes Character vector (peut etre NULL / vide).
#' @param i18n Objet i18n (`$t()`).
#' @param max Integer. Longueur maximale du detail.
#' @return Character scalar, ou NULL s'il n'y a aucune alerte.
#' @noRd
pipeline_alertes_message <- function(alertes, i18n, max = 600L) {
  # Les codes ANSI sont retires UNE fois, par `pipeline_error_message()`.
  a <- trimws(as.character(unlist(alertes)))
  a <- a[!is.na(a) & nzchar(a)]
  if (length(a) == 0L) return(NULL)
  a <- gsub("\\s*\n\\s*", " ", a)
  pipeline_error_message(i18n$t("tuiles_en_echec"),
                         paste(unique(a), collapse = " | "), max = max)
}

#' Issue d'une etape moteur (desserte, accessibilite) pour le pipeline
#'
#' @description
#' Decision pure de fin de tache, partagee par `mod_desserte` et
#' `mod_accessibility` : statut a repondre, message (traduction + `detail`),
#' et `run_id` a memoriser quand la desserte echoue (le typage du meme run
#' sera alors saute).
#'
#' @param res Resultat de la tache (`list(status, reason, detail)`) ou autre.
#' @param i18n Objet i18n (`$t()`).
#' @param defaut Character. Motif de repli si `res$reason` est absent.
#' @param step_id Character. Etape qui repond.
#' @param run_id Character or NULL. Run courant.
#' @return Liste `ok`, `status`, `message`, `ko_run`, `alerte`. `message` est
#'   NULL si ok sans alerte ; sur une etape reussie dont `res$avertissements`
#'   porte des tuiles perdues, le statut reste `"ok"`, `message` porte l'alerte
#'   et `alerte` vaut TRUE.
#' @noRd
pipeline_engine_outcome <- function(res, i18n, defaut, step_id = NULL,
                                    run_id = NULL) {
  ok <- is.list(res) && identical(res$status, "success")
  if (ok) {
    alerte <- pipeline_alertes_message(
      tryCatch(res$avertissements, error = function(e) NULL), i18n)
    return(list(ok = TRUE, status = "ok", message = alerte, ko_run = NULL,
                alerte = !is.null(alerte)))
  }
  msg <- pipeline_reason_message(res, i18n, defaut)
  list(ok = FALSE, status = "error", message = msg, alerte = FALSE,
       ko_run = if (identical(step_id, "desserte")) run_id else NULL)
}

#' Issue d'une `ExtendedTask` moteur enchainee (integrite, correction LiDAR)
#'
#' @description
#' Une tache qui REUSSIT peut rendre `list(status = "error", reason = ...)` :
#' repondre "ok" au pipeline sur la seule fin de tache cachait l'echec.
#' Decision pure : tache en erreur -> message reel du worker ; tache reussie ->
#' `pipeline_engine_outcome()` sur son resultat (motif traduit + `detail`, ou
#' succes avec alertes de tuiles).
#'
#' @param task Objet avec `$status()` et `$result()` (un `ExtendedTask`).
#' @param i18n Objet i18n.
#' @param defaut Character. Motif de repli.
#' @param step_id,run_id Voir `pipeline_engine_outcome()`.
#' @return Liste `status`, `message` (+ champs de `pipeline_engine_outcome()`).
#' @noRd
pipeline_task_outcome <- function(task, i18n, defaut, step_id = NULL,
                                  run_id = NULL) {
  if (!identical(task$status(), "success")) {
    return(list(ok = FALSE, status = "error", alerte = FALSE, ko_run = NULL,
                message = pipeline_task_error(task, i18n$t("error"))))
  }
  res <- tryCatch(task$result(), error = function(e) {
    list(status = "error", reason = defaut, detail = conditionMessage(e))
  })
  pipeline_engine_outcome(res, i18n, defaut, step_id = step_id, run_id = run_id)
}

#' Message d'erreur reel d'un `ExtendedTask`, pour le rapport de la chaine
#'
#' @description
#' `task$result()` RE-LEVE l'erreur du worker : c'est le seul endroit ou son
#' message existe encore. Sans cette extraction, le rapport du lancement
#' enchaine n'affichait qu'un " Erreur " nu - et sur des moteurs qui tournent
#' des heures (13 h 40 pour l'ingest FAST, 4 h 10 pour FORDEAD sur Couchey),
#' c'est la seule information qui permette de savoir quoi corriger sans tout
#' relancer.
#'
#' @param task An `ExtendedTask`.
#' @param defaut Character. Message de repli quand rien n'est extractible.
#' @return Character scalar.
#' @noRd
pipeline_task_error <- function(task, defaut = "error") {
  msg <- tryCatch({
    res <- task$result()
    # Une tache peut " reussir " en rendant une liste d'echec (contrat
    # `list(status = "error", ...)` de plusieurs moteurs de l'app).
    if (is.list(res) && !is.null(res$detail)) as.character(res$detail)[1]
    else if (is.list(res) && !is.null(res$reason)) as.character(res$reason)[1]
    else NULL
  }, error = function(e) {
    m <- conditionMessage(e)
    # Le message seul ne suffit pas. " objet 'con' introuvable " (run
    # Couchey du 2026-08-31, deux moteurs Sante) ne dit PAS dans quel
    # appel : il a fallu fouiller les deux paquets sans le trouver.
    # `conditionCall()` le nomme, et il TRAVERSE la frontiere `future`
    # (verifie : un `stop()` dans un worker rend bien son appel).
    # Sans lui, savoir " ou " coute un run de plusieurs heures de plus.
    cl <- tryCatch(conditionCall(e), error = function(...) NULL)
    if (!is.null(cl)) {
      d <- tryCatch(paste(utils::head(deparse(cl), 2L), collapse = " "),
                    error = function(...) "")
      if (nzchar(d)) m <- paste0(m, " \u2014 dans ", d)
    }
    m
  })
  if (is.null(msg) || !nzchar(msg)) return(defaut)
  # Tronquer : un traceback Python (FORDEAD via reticulate) tiendrait sur des
  # dizaines de lignes et noierait le rapport.
  msg <- gsub("\\s+", " ", .strip_ansi(msg))
  if (nchar(msg) > 300) paste0(substr(msg, 1, 300), " [...]") else msg
}


# =============================================================================
# Persistance de l'etat de run
# =============================================================================
#
# L'etat vivait UNIQUEMENT en memoire (`rv$state` de mod_pipeline). Un run
# bloque ne laissait donc aucune trace : le 2026-09-16 sur Aumur, la chaine
# est restee figee sur une etape alors que la synthese, les 12 commentaires de
# famille et le plan de 15 actions avaient tous abouti - et il n'est rien reste
# a lire pour dire LAQUELLE n'avait pas repondu.
#
# Le fichier est ecrit a chaque transition, a cote de `progress_state.json`.
# Il est fait pour etre lu par un humain apres coup : statuts en clair, dates
# ISO, etape courante nommee. Ce n'est PAS un format de reprise - la chaine ne
# se reprend pas, et le relire ne relance rien.

#' Path of the run-state file for a project
#'
#' @param project A project list (needs `$path`), or NULL.
#' @return Absolute path, or NULL when the project has no directory.
#' @noRd
pipeline_state_path <- function(project) {
  chemin <- tryCatch(project$path, error = function(e) NULL)
  if (is.null(chemin) || !nzchar(chemin)) return(NULL)
  data_dir <- file.path(chemin, "data")
  if (!dir.exists(data_dir)) {
    ok <- tryCatch(
      dir.create(data_dir, recursive = TRUE, showWarnings = FALSE),
      error = function(e) FALSE)
    if (!isTRUE(ok) && !dir.exists(data_dir)) return(NULL)
  }
  file.path(data_dir, "pipeline_state.json")
}


# Date -> chaine ISO, ou NULL. `NULL` traverse `toJSON(null = "null")` et
# reste lisible ; un POSIXct brut sortirait en secondes depuis l'epoque.
.pipeline_iso <- function(x) {
  if (is.null(x) || length(x) == 0L || all(is.na(x))) return(NULL)
  format(as.POSIXct(x), "%Y-%m-%d %H:%M:%S")
}


#' Serialise a run state into the shape written to disk
#'
#' Kept separate from the write so the shape can be tested without touching
#' the filesystem.
#'
#' @param state A run state, or NULL.
#' @return A named list ready for `jsonlite::toJSON()`, or NULL.
#' @noRd
pipeline_state_payload <- function(state) {
  if (is.null(state)) return(NULL)
  courante <- pipeline_current_step(state)
  list(
    run_id       = state$run_id,
    profil       = state$profil,
    started      = .pipeline_iso(state$started),
    ended        = .pipeline_iso(state$ended),
    index        = as.integer(state$index),
    total        = length(state$steps),
    current_step = courante,
    done         = pipeline_is_done(state),
    steps = lapply(state$steps, function(id) {
      r <- state$results[[id]]
      list(
        id      = id,
        status  = if (is.null(r)) "pending" else r$status,
        message = if (is.null(r)) NULL else r$message,
        started = if (is.null(r)) NULL else .pipeline_iso(r$started),
        ended   = if (is.null(r)) NULL else .pipeline_iso(r$ended)
      )
    })
  )
}


#' Write the run state next to the project's other progress files
#'
#' Best-effort by construction: a run must never mourir parce que son journal
#' n'a pas pu s'ecrire (disque plein, projet lu seul, repertoire efface sous
#' les pieds). L'echec est signale une fois et la chaine continue.
#'
#' @param state A run state, or NULL.
#' @param project A project list, or NULL.
#' @return `TRUE` when written, `FALSE` otherwise (invisibly).
#' @noRd
pipeline_state_save <- function(state, project) {
  chemin <- pipeline_state_path(project)
  if (is.null(chemin) || is.null(state)) return(invisible(FALSE))
  ok <- tryCatch({
    jsonlite::write_json(pipeline_state_payload(state), chemin,
                         auto_unbox = TRUE, null = "null", pretty = TRUE)
    TRUE
  }, error = function(e) {
    cli::cli_warn("Pipeline: etat non persiste ({.path {chemin}}) : {conditionMessage(e)}")
    FALSE
  })
  invisible(ok)
}


#' Read back a persisted run state
#'
#' For diagnosis: says which step a stalled run was waiting on. Returns NULL
#' rather than raising when the file is absent or unreadable - a corrupted
#' journal must not become a second incident.
#'
#' @param project A project list, or NULL.
#' @return The parsed payload, or NULL.
#' @noRd
pipeline_state_read <- function(project) {
  chemin <- pipeline_state_path(project)
  if (is.null(chemin) || !file.exists(chemin)) return(NULL)
  tryCatch(
    jsonlite::read_json(chemin, simplifyVector = FALSE),
    error = function(e) {
      cli::cli_warn("Pipeline: etat illisible ({.path {chemin}}) : {conditionMessage(e)}")
      NULL
    })
}
