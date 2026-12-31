#' Chained-run module ("Tout calculer")
#'
#' @description
#' One button in the Selection tab that runs every engine of the app one after
#' another, then the AI generations, and reports what happened.
#'
#' This module owns the *ordering* and the *reporting*. It never runs an
#' engine itself: it posts a request on `app_state$pipeline_request` and the
#' owning module answers on `app_state$pipeline_answer` (see the protocol
#' section of `service_pipeline.R`). That is what lets each engine keep its own
#' guards, its own tab options and its own progress feedback.
#'
#' @name mod_pipeline
#' @keywords internal
NULL


#' Chained-run UI (button + progress panel)
#'
#' @param id Module namespace ID.
#' @param actions_ui Optional UI rendered INSIDE the collapsible body, above the
#'   chain button. `mod_home` y place ses actions de projet (" Voir les
#'   resultats ") : elles flottaient
#'   au-dessus du bloc alors qu'elles relevent de la meme famille de geste.
#'   Le bloc porte le chrome (entete, repli, chevron), l'appelant garde SON
#'   namespace - d'ou le passage par argument plutot qu'un `uiOutput` cable ici.
#' @return Shiny UI.
#' @noRd
mod_pipeline_ui <- function(id, actions_ui = NULL) {
  ns <- shiny::NS(id)
  opts <- get_app_options()
  i18n <- get_i18n(opts$language)

  # Section retractable, comme les autres blocs de cette sidebar (projets
  # recents, recherche...) : meme entete cliquable `data-bs-toggle="collapse"`
  # et meme chevron. Le panneau de progression peut lister dix-sept etapes -
  # sans repli, il pousse tout le reste de la sidebar hors de l'ecran une fois
  # la chaine lancee.
  htmltools::tags$div(
    id = ns("pipeline_section"),
    class = "card mb-3",
    htmltools::tags$div(
      class = "card-header bg-secondary text-white py-2",
      style = "cursor: pointer;",
      `data-bs-toggle` = "collapse",
      `data-bs-target` = paste0("#", ns("pipeline_collapse")),
      `aria-expanded` = "true",
      `aria-controls` = ns("pipeline_collapse"),
      htmltools::div(
        class = "d-flex align-items-center justify-content-between",
        htmltools::div(
          class = "d-flex align-items-center",
          bsicons::bs_icon("play-circle", class = "me-2"),
          i18n$t("pipeline_section_title")
        ),
        bsicons::bs_icon("chevron-down", class = "collapse-icon")
      )
    ),
    htmltools::tags$div(
      id = ns("pipeline_collapse"),
      class = "collapse show",
      htmltools::tags$div(
        class = "card-body p-2",
        # Actions de l'appelant en tete : elles dependent de l'etat du projet
        # (brouillon / calcule) et sont donc les plus proches de ce que
        # l'utilisateur vient de faire. Le lancement de la chaine, lui, est
        # toujours la - il ferme la liste.
        if (!is.null(actions_ui)) htmltools::div(class = "mb-2", actions_ui),
        htmltools::div(
          class = "d-grid",
          # v0.143.17 - BLANC A BORDURE VERTE, plus vert plein.
          #
          # Depuis que les actions de projet ont rejoint ce bloc, deux boutons
          # verts s'y touchaient : " Voir les resultats " (`btn-success`) et
          # celui-ci (`btn-primary`) - meme vert `#1B6B1B`, les deux classes
          # ayant ete fusionnees. La regle normative dit une seule action
          # principale par vue.
          #
          # C'est celui-ci qui cede, et pas l'autre : a l'etat `completed`,
          # consulter les resultats est le geste ATTENDU, relancer toute la
          # chaine est l'exception. `outline-primary` garde l'intention
          # positive dans la bordure et rend l'emphase pleine a l'action que
          # l'utilisateur veut vraiment a ce moment-la.
          #
          # Toujours PAS d'ambre : l'ambre signale une PROVENANCE (contenu
          # genere), pas un niveau d'action - et ce bouton lance surtout des
          # calculs, dont l'IA n'est que la derniere etape.
          shiny::actionButton(
            ns("open"),
            label = i18n$t("pipeline_button"),
            class = "btn-outline-primary w-100",
            icon = bsicons::bs_icon("play-circle")
          )
        ),
        shiny::uiOutput(ns("panel"))
      )
    )
  )
}


# Liste des etapes + profil de la boite « Lancer tous les calculs ».
# width = "100%" : sans cela Shiny borne le champ a ~300 px et les libelles
# longs passent a la ligne alors que la boite est en size = "l".
.pipeline_scope_inputs <- function(ns, i18n, choix) {
  htmltools::tagList(
    shiny::checkboxGroupInput(
      ns("scope"),
      label = i18n$t("pipeline_scope"),
      choices = choix,
      selected = unname(choix),
      width = "100%"
    ),
    htmltools::div(
      class = "small text-muted mb-3",
      i18n$t("pipeline_scope_aide"), " ",
      shiny::actionLink(ns("indicateurs_seuls"),
                        i18n$t("pipeline_indicateurs_seuls"))
    ),
    shiny::selectInput(
      ns("profil"),
      label = i18n$t("pipeline_profil"),
      choices = get_expert_choices(i18n$language),
      selected = "generalist",
      width = "100%"
    )
  )
}

#' Chained-run server
#'
#' @param id Module namespace ID.
#' @param app_state Shared `reactiveValues`.
#' @return Invisible NULL.
#' @noRd
mod_pipeline_server <- function(id, app_state) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    i18n_r <- shiny::reactive(get_i18n(app_state$language %||% "fr"))

    rv <- shiny::reactiveValues(
      state = NULL,      # etat du run (cf. service_pipeline.R)
      last_answer = NULL # horodatage de la derniere reponse traitee
    )

    # ------------------------------------------------------------------
    # Modale de lancement
    # ------------------------------------------------------------------
    shiny::observeEvent(input$open, {
      i18n <- i18n_r()
      # Le bouton est grise pendant la chaine, donc ce chemin n'est pas
      # atteignable a la souris. La garde couvre le reste : un clic reste en
      # vol au moment ou la chaine demarre, un `updateActionButton` perdu,
      # un test qui pousse l'input directement. Sans elle, un second
      # `pipeline_new_run()` ecraserait le run en cours et ses reponses
      # seraient rejetees sur le `run_id` - une chaine orpheline.
      if (!is.null(rv$state) && !pipeline_is_done(rv$state)) {
        shiny::showNotification(i18n$t("pipeline_running_toast"),
                                type = "message", duration = 5)
        return()
      }
      if (is.null(app_state$current_project)) {
        shiny::showNotification(i18n$t("pipeline_no_project"),
                                type = "warning", duration = 5)
        return()
      }

      compte <- .pipeline_compte_projet(app_state$current_project)
      choix <- stats::setNames(
        pipeline_all_step_ids(),
        vapply(PIPELINE_STEPS,
               function(s) pipeline_step_label(i18n, s$label, compte),
               character(1))
      )

      shiny::showModal(shiny::modalDialog(
        title = htmltools::div(
          bsicons::bs_icon("play-circle", class = "me-2"),
          i18n$t("pipeline_title")
        ),
        size = "l",
        htmltools::p(class = "text-muted small", i18n$t("pipeline_help")),
        htmltools::div(
          class = "alert alert-warning py-2 small",
          bsicons::bs_icon("hourglass-split", class = "me-1"),
          i18n$t("pipeline_duration_warning")
        ),
        htmltools::div(
          class = "alert alert-warning py-2 small pipeline-selection-warning",
          bsicons::bs_icon("lock", class = "me-1"),
          i18n$t("pipeline_selection_warning")
        ),
        .pipeline_scope_inputs(ns, i18n, choix),
        shiny::checkboxInput(
          ns("forcer"), i18n$t("pipeline_forcer"), value = FALSE
        ),
        footer = htmltools::tagList(
          shiny::modalButton(i18n$t("cancel")),
          shiny::actionButton(ns("start"), i18n$t("pipeline_run"),
                              class = "btn-primary",
                              icon = bsicons::bs_icon("play-fill"))
        )
      ))
    })

    # ------------------------------------------------------------------
    # Raccourci : ne cocher que l'etape des indicateurs (defaut inchange).
    # ------------------------------------------------------------------
    shiny::observeEvent(input$indicateurs_seuls, {
      shiny::updateCheckboxGroupInput(session, "scope", selected = "indicateurs")
    })

    # ------------------------------------------------------------------
    # Demarrage
    # ------------------------------------------------------------------
    shiny::observeEvent(input$start, {
      i18n <- i18n_r()
      etapes <- input$scope %||% character(0)
      if (length(etapes) == 0L) {
        shiny::showNotification(i18n$t("pipeline_no_step"),
                                type = "warning", duration = 5)
        return()
      }
      shiny::removeModal()
      .poser_etat(pipeline_new_run(etapes, profil = input$profil,
                                    project = app_state$current_project,
                                    forcer = isTRUE(input$forcer)))
      # Retour immediat (regle stricte #9) : bouton grise + toast, le temps de
      # l'operation. Les deux sont pilotes par l'ETAT DU RUN et non par le clic
      # sur "Tout calculer" : ce clic-la n'ouvre que la modale, et l'annuler
      # laisserait un bouton mort si on grisait des l'ouverture. Le toast est
      # persistant (`duration = NULL`) - `.cloturer()` le retire.
      shiny::updateActionButton(session, "open", disabled = TRUE)
      shiny::showNotification(
        i18n$t("pipeline_running_toast"),
        type = "message", duration = NULL, id = ns("running_notif")
      )
      cli::cli_alert_info(
        "Pipeline {rv$state$run_id}: {length(etapes)} etape{?s}, profil {input$profil %||% '?'}")
      .emettre()
    })

    # Toute transition passe par ICI. Assigner `rv$state` en direct
    # marcherait, mais il a suffi d'un oubli pour qu'un run bloque ne laisse
    # aucune trace : le setter rend la persistance non-optionnelle.
    .poser_etat <- function(nouvel_etat) {
      rv$state <- nouvel_etat
      # Verrou de selection (mission 300) : pose des le lancement, leve des que
      # le run est fini quelle qu'en soit la cause (succes, erreur, annulation,
      # projet change). Derive de l'etat du run, donc jamais colle : `rv$state`
      # est propre a la session et repart de NULL a un rechargement. Drapeau
      # DISTINCT de `computation_running` (qui pilote aussi la progression et
      # le bouton d'indicateurs de mod_home).
      app_state$pipeline_running <- !pipeline_is_done(nouvel_etat)
      # L'etat s'ecrit dans le dossier du projet DU RUN, pas dans celui du
      # projet ouvert a cet instant.
      projet <- if (!is.null(nouvel_etat$project_path)) {
        list(path = nouvel_etat$project_path)
      } else {
        app_state$current_project
      }
      pipeline_state_save(nouvel_etat, projet)
      invisible(nouvel_etat)
    }

    # Arret du run pendant l'etape `regeneration` : le moteur vit dans un worker
    # que l'annulation de l'etat n'atteint pas. On demande au module reGeneration
    # de l'arreter (a faire AVANT pipeline_cancel : le curseur y passe au-dela).
    .arreter_moteur_regen <- function(etat) {
      # Meme chose pour la carte des evenements (worker a part).
      if (!is.null(etat) && !pipeline_is_done(etat) &&
          identical(pipeline_current_step(etat), "sante_evenements")) {
        app_state$evenements_stop_request <- Sys.time()
      }
      if (!pipeline_arret_moteur_requis(etat)) return(invisible(FALSE))
      app_state$regen_stop_request <- list(project_path = etat$project_path,
                                           ts = Sys.time())
      invisible(TRUE)
    }

    # Poste la requete de l'etape courante, ou cloture le run.
    .emettre <- function() {
      etat <- rv$state
      cur <- pipeline_current_step(etat)
      if (is.null(cur)) {
        .cloturer()
        return(invisible(NULL))
      }
      # Projet change entre deux etapes : on arrete le run plutot que de lancer
      # les etapes suivantes sur le projet ouvert entre-temps.
      courant <- shiny::isolate(app_state$project_id %||% app_state$current_project$id)
      if (!is.null(etat$project_id) && !identical(as.character(courant),
                                                  as.character(etat$project_id))) {
        .arreter_moteur_regen(etat)
        .poser_etat(pipeline_cancel(etat))
        app_state$pipeline_request <- NULL
        shiny::showNotification(i18n_r()$t("pipeline_projet_change"),
                                type = "warning", duration = 10)
        .cloturer()
        return(invisible(NULL))
      }
      .poser_etat(pipeline_mark_running(etat))
      app_state$pipeline_request <- list(
        run_id  = etat$run_id,
        step_id = cur,
        profil  = etat$profil,
        forcer  = isTRUE(etat$forcer),
        ts      = Sys.time()
      )
      invisible(NULL)
    }

    # ------------------------------------------------------------------
    # Reponses des modules
    # ------------------------------------------------------------------
    shiny::observeEvent(app_state$pipeline_answer, {
      rep <- app_state$pipeline_answer
      etat <- rv$state
      if (is.null(rep) || is.null(etat)) return()
      # Run deja clos (arret manuel, projet change) : une reponse tardive du
      # moteur encore en cours ne doit ni le rouvrir ni le recloturer.
      if (pipeline_is_done(etat)) return()
      # Une reponse d'un run precedent (moteur qui finit apres une annulation
      # puis un relancement) ferait avancer le run COURANT d'une etape.
      if (!identical(rep$run_id, etat$run_id)) return()
      if (identical(rv$last_answer, rep$ts)) return()
      rv$last_answer <- rep$ts

      cli::cli_alert_info(
        "Pipeline {etat$run_id}: {rep$step_id} -> {rep$status}")
      nouvel <- pipeline_record(etat, rep$step_id, rep$status, rep$message)
      .poser_etat(nouvel)
      # Reemettre SEULEMENT si le curseur a avance : une reponse tardive
      # (etape deja tranchee, ex. par le chien de garde) reposterait sinon la
      # requete de l'etape courante une seconde fois.
      if (!identical(nouvel$index, etat$index)) .emettre()
    })

    # Chien de garde : une etape sans reponse au-dela de son delai est
    # declaree en erreur et la chaine continue. Un module muet bloquait
    # sinon le run indefiniment, sans rien afficher.
    shiny::observe({
      etat <- rv$state
      if (is.null(etat) || pipeline_is_done(etat)) return()
      shiny::invalidateLater(60000, session)
      req <- shiny::isolate(app_state$pipeline_request)
      if (is.null(req) || !identical(req$run_id, etat$run_id)) return()
      if (!identical(req$step_id, pipeline_current_step(etat))) return()
      ecoule <- as.numeric(difftime(Sys.time(), req$ts, units = "secs"))
      limite <- pipeline_step_timeout_s(req$step_id)
      if (is.finite(ecoule) && ecoule > limite) {
        msg <- sprintf(i18n_r()$t("pipeline_step_timeout"), format_elapsed(limite))
        cli::cli_warn("Pipeline {etat$run_id}: {req$step_id} sans reponse depuis {round(ecoule)} s.")
        app_state$pipeline_request <- NULL
        .poser_etat(pipeline_record(etat, req$step_id, "error", msg))
        .emettre()
      }
    })

    # ------------------------------------------------------------------
    # Arret manuel
    # ------------------------------------------------------------------
    # Un arret demande ailleurs (bloc de progression, onglet Sante) arrete
    # aussi la chaine : elle restait " running ", avis compris (mission 373 b).
    shiny::observeEvent(app_state$cancel_computation, {
      if (is.null(rv$state) || pipeline_is_done(rv$state)) return()
      .arreter_moteur_regen(rv$state)
      .poser_etat(pipeline_cancel(rv$state))
      app_state$pipeline_request <- NULL
      .cloturer()
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$cancel, {
      i18n <- i18n_r()
      if (is.null(rv$state)) return()
      .arreter_moteur_regen(rv$state)
      .poser_etat(pipeline_cancel(rv$state))
      app_state$pipeline_request <- NULL
      shiny::showNotification(i18n$t("pipeline_cancelled_notice"),
                              type = "warning", duration = 6)
      .cloturer()
    })

    .cloturer <- function() {
      etat <- rv$state
      if (is.null(etat)) return(invisible(NULL))
      i18n <- i18n_r()
      # Passage OBLIGE des deux sorties - fin naturelle (`.emettre()` sans
      # etape suivante) et arret manuel (`input$cancel`). Rendre le bouton
      # ailleurs laisserait un des deux chemins avec un bouton mort.
      shiny::removeNotification(ns("running_notif"))
      shiny::updateActionButton(session, "open", disabled = FALSE)
      compte <- pipeline_tally(etat)
      duree <- if (!is.null(etat$ended)) {
        format_elapsed(as.numeric(difftime(etat$ended, etat$started, units = "secs")))
      } else "?"
      shiny::showNotification(
        htmltools::tagList(
          bsicons::bs_icon("check2-circle", class = "me-2"),
          sprintf("%s \u2014 %s", i18n$t("pipeline_done"),
                  sprintf(i18n$t("pipeline_report_summary_fmt"),
                          compte[["ok"]], compte[["error"]],
                          compte[["skipped"]], duree))
        ),
        type = "message", duration = 12, id = ns("done_notif")
      )
      invisible(NULL)
    }

    # ------------------------------------------------------------------
    # Panneau de progression / rapport
    # ------------------------------------------------------------------
    output$panel <- shiny::renderUI({
      etat <- rv$state
      if (is.null(etat)) return(NULL)
      i18n <- i18n_r()
      rep <- pipeline_report(etat)
      en_cours <- !pipeline_is_done(etat)
      projet <- shiny::isolate(app_state$current_project)
      compte <- .pipeline_compte_projet(projet)
      note_b5 <- if (any(rep$step_id == "indicateurs" & rep$status == "ok")) {
        .pipeline_note_b5(.pipeline_donnees_projet(projet))
      }

      lignes <- lapply(seq_len(nrow(rep)), function(i) {
        st <- rep$status[i]
        htmltools::div(
          class = "d-flex justify-content-between align-items-start smaller py-1",
          htmltools::div(
            htmltools::span(class = "me-1", .pipeline_icone(st)),
            pipeline_step_label(i18n, rep$label[i], compte),
            if (!is.na(rep$message[i])) {
              htmltools::div(class = "text-muted fst-italic", rep$message[i])
            },
            if (!is.null(note_b5) && identical(rep$step_id[i], "indicateurs")) {
              htmltools::div(class = "text-muted fst-italic", i18n$t(note_b5))
            }
          ),
          htmltools::span(
            class = paste("badge", .pipeline_badge(st)),
            if (!is.na(rep$seconds[i]) && st %in% c("ok", "error")) {
              format_elapsed(rep$seconds[i])
            } else {
              i18n$t(paste0("pipeline_status_", st))
            }
          )
        )
      })

      bslib::card(
        class = "mt-2",
        bslib::card_header(
          class = "py-2 d-flex justify-content-between align-items-center",
          htmltools::span(
            class = "small fw-semibold",
            if (en_cours) {
              sprintf(i18n$t("pipeline_running_fmt"),
                      etat$index, length(etat$steps),
                      pipeline_step_label(i18n, pipeline_step_def(pipeline_current_step(etat))$label,
                                          compte))
            } else {
              i18n$t("pipeline_report_title")
            }
          ),
          if (en_cours) {
            shiny::actionButton(ns("cancel"), i18n$t("pipeline_cancel"),
                                class = "btn-outline-danger btn-sm")
          }
        ),
        bslib::card_body(class = "py-2", lignes)
      )
    })

    invisible(NULL)
  })
}


#' Icon for a step status
#' @noRd
.pipeline_icone <- function(status) {
  switch(
    status,
    ok        = bsicons::bs_icon("check-circle-fill", class = "text-success"),
    error     = bsicons::bs_icon("x-circle-fill", class = "text-danger"),
    skipped   = bsicons::bs_icon("skip-forward-fill", class = "text-muted"),
    cancelled = bsicons::bs_icon("dash-circle", class = "text-muted"),
    running   = bsicons::bs_icon("arrow-repeat", class = "text-primary"),
    bsicons::bs_icon("circle", class = "text-muted")
  )
}

#' Badge class for a step status
#' @noRd
.pipeline_badge <- function(status) {
  switch(
    status,
    ok        = "bg-success",
    error     = "bg-danger",
    skipped   = "bg-secondary",
    cancelled = "bg-secondary",
    running   = "bg-primary",
    "bg-light text-dark"
  )
}
