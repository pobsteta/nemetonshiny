# Plan d'actions P4 : onglet de redaction par IA et de validation (mission 105).
#
# Module mince : tout le travail est dans `service_p4_plan.R` (prompts,
# validation de la sortie, repli, persistance) et dans le coeur (candidates,
# options, priorites). Ici : un profil, un bouton, un appel asynchrone
# (`ExtendedTask`), et pour chaque action les gestes de l'utilisateur
# (accepter, modifier, rejeter). Ambre (`bg-ia`) seulement pour ce que l'IA a
# redige ; le plan degrade du coeur n'est pas du contenu IA.

#' UI of the P4 action plan card
#' @param id Module id.
#' @noRd
mod_p4_plan_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("carte"))
}

#' Server of the P4 action plan card
#'
#' @param id Module id.
#' @param app_state The shared `reactiveValues`.
#' @param family_scores Reactive: output of [project_family_scores()].
#' @noRd
mod_p4_plan_server <- function(id, app_state, family_scores) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    i18n_r <- shiny::reactive(get_i18n(app_state$language %||% "fr"))
    plan_rv <- shiny::reactiveVal(NULL)
    suivi <- new.env(parent = emptyenv())

    p4_res <- shiny::reactive(p4_calculer(app_state$current_project, family_scores()))

    # Le plan enregistre se recharge a chaque changement de projet ; un fichier
    # illisible ou d'une version future est mis de cote par le service.
    shiny::observeEvent(app_state$project_id, {
      pid <- app_state$project_id
      plan <- if (is.null(pid)) NULL else withCallingHandlers(
        p4_plan_charger(pid),
        warning = function(w) {
          shiny::showNotification(i18n_r()$t("p4p_plan_illisible"), type = "warning", duration = 8)
          invokeRestart("muffleWarning")
        })
      plan_rv(plan)
    }, ignoreNULL = FALSE)

    sauver <- function(plan) {
      i18n <- i18n_r()
      plan_rv(plan)
      pid <- app_state$project_id
      if (is.null(pid) || !isTRUE(p4_plan_sauver(pid, plan))) {
        shiny::showNotification(i18n$t("p4p_err_sauvegarde"), type = "error", duration = 6)
      }
    }

    task <- shiny::ExtendedTask$new(function(prep) p4_plan_lancer(prep))
    bslib::bind_task_button(task, "generer")

    shiny::observeEvent(input$generer, {
      i18n <- i18n_r()
      if (deny_if_readonly(app_state, i18n)) return()
      project <- app_state$current_project
      prep <- p4_plan_preparer(project, p4_res(), input$profil %||% "generalist",
                               app_state$language %||% "fr")
      if (is.null(prep)) {
        shiny::showNotification(i18n$t("p4p_sans_p4"), type = "warning", duration = 6)
        return()
      }
      suivi$pid <- app_state$project_id
      provider <- get_app_config("llm_provider", "anthropic")
      cle <- get_llm_api_key_var(provider)
      if (!is.null(cle) && nchar(Sys.getenv(cle)) == 0L) {
        # Pas de cle : pas d'appel, le plan degrade du coeur.
        sauver(p4_plan_finaliser(prep, erreur = "cle_absente"))
        return()
      }
      suivi$notif <- shiny::showNotification(
        htmltools::div(shiny::icon("spinner", class = "fa-spin me-2"), i18n$t("p4p_lance")),
        type = "message", duration = NULL)
      task$invoke(prep)
    })

    shiny::observeEvent(task$status(), {
      st <- task$status()
      if (!st %in% c("success", "error")) return()
      if (!is.null(suivi$notif)) shiny::removeNotification(suivi$notif)
      suivi$notif <- NULL
      if (!identical(shiny::isolate(app_state$project_id), suivi$pid)) return()
      if (identical(st, "success")) sauver(task$result())
    })

    # ---- Gestes de l'utilisateur -----------------------------------
    appliquer <- function(f, ...) {
      i18n <- i18n_r()
      if (deny_if_readonly(app_state, i18n)) return(invisible(FALSE))
      plan <- plan_rv()
      if (is.null(plan)) return(invisible(FALSE))
      nouveau <- tryCatch(f(plan, ...), error = function(e) e)
      if (inherits(nouveau, "error")) {
        cle <- if (inherits(nouveau, "nemetonshiny_plan_p4_libelle_invalide")) "p4p_err_libelle" else
          if (inherits(nouveau, "nemetonshiny_plan_p4_annee_invalide")) "p4p_err_annee" else "p4p_err_sauvegarde"
        shiny::showNotification(i18n$t(cle), type = "error", duration = 6)
        return(invisible(FALSE))
      }
      sauver(nouveau)
      invisible(TRUE)
    }

    shiny::observeEvent(input$accepter, {
      appliquer(p4_plan_accepter, input$accepter$id)
    })
    shiny::observeEvent(input$rejeter, {
      appliquer(p4_plan_rejeter, input$rejeter$id)
    })
    shiny::observeEvent(input$modifier, {
      i18n <- i18n_r()
      a <- Filter(function(x) identical(x$id, input$modifier$id), plan_rv()$actions)
      if (!length(a)) return()
      a <- a[[1L]]
      suivi$edition <- a$id
      shiny::showModal(shiny::modalDialog(
        title = i18n$t("p4p_modifier"),
        shiny::textInput(ns("edit_libelle"), i18n$t("p4p_libelle"), value = a$libelle, width = "100%"),
        shiny::textInput(ns("edit_annee"), i18n$t("p4p_annee"), value = a$annee),
        footer = htmltools::tagList(
          shiny::modalButton(i18n$t("p4p_annuler")),
          shiny::actionButton(ns("edit_ok"), i18n$t("p4p_enregistrer"), class = "btn-primary")),
        easyClose = TRUE))
    })
    shiny::observeEvent(input$edit_ok, {
      if (isTRUE(appliquer(p4_plan_modifier, suivi$edition, input$edit_libelle, input$edit_annee))) {
        shiny::removeModal()
      }
    })

    # ---- Affichage --------------------------------------------------
    output$carte <- shiny::renderUI({
      i18n <- i18n_r()
      res <- p4_res()
      if (is.null(res)) return(NULL)
      p4_plan_panel(plan_rv(), i18n, ns, p4_plan_profils_choix(app_state$language %||% "fr"),
                    shiny::isolate(input$profil) %||% "generalist",
                    p4_possible = is.null(res$erreur) && !is.null(res$units$P4))
    })
  })
}

#' Profile choices of the plan card (key -> label)
#' @noRd
p4_plan_profils_choix <- function(lang) {
  ch <- get_expert_choices(lang)
  ch[ch %in% .p4_plan_profils_connus()]
}

#' One action of the plan, as a card
#' @noRd
.p4_plan_action_ui <- function(a, i18n, ns, sans_redaction) {
  lang <- i18n$language %||% "fr"
  bouton <- function(evt, cle, classe, id) {
    htmltools::tags$button(
      type = "button", class = paste("btn btn-sm", classe),
      onclick = sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})", ns(evt),
                        jsonlite::toJSON(list(id = id), auto_unbox = TRUE)),
      i18n$t(cle))
  }
  statut_classe <- switch(a$statut, validee = "text-bg-success", abandonnee = "text-bg-secondary",
                          "text-bg-light border")
  htmltools::div(
    class = paste("border rounded p-2 mb-2", if (identical(a$statut, "abandonnee")) "opacity-50"),
    htmltools::div(
      class = "d-flex flex-wrap gap-2 align-items-center mb-1",
      htmltools::strong(a$ugf_nom),
      if (!is.na(a$p4$rang)) htmltools::span(class = "badge text-bg-light border",
                                             sprintf("%s %d", i18n$t("p4p_rang"), a$p4$rang)),
      htmltools::span(class = "badge text-bg-light border", i18n$t(paste0("p4_opt_", a$option))),
      htmltools::span(class = "badge text-bg-light border", i18n$t(paste0("p4t_", a$tableau))),
      htmltools::span(class = paste("badge", statut_classe), i18n$t(paste0("p4s_", a$statut))),
      if (a$modifiee) htmltools::span(class = "badge text-bg-info", i18n$t("p4p_modifiee")),
      if (length(a$arbitrage_axes)) {
        htmltools::span(class = "badge text-bg-warning", i18n$t("p4p_arbitrage_axe"))
      }),
    htmltools::div(htmltools::strong(a$libelle), " ", htmltools::span(class = "text-muted", a$annee)),
    if (nzchar(a$justification)) {
      htmltools::p(class = "mb-1 small", htmltools::strong(paste0(i18n$t("p4p_justification"), " : ")),
                   a$justification)
    } else if (sans_redaction) {
      htmltools::p(class = "mb-1 small text-muted", i18n$t("p4p_sans_redaction"))
    },
    if (nzchar(a$arbitrage)) {
      htmltools::p(class = "mb-1 small", htmltools::strong(paste0(i18n$t("p4p_arbitrage"), " : ")),
                   a$arbitrage)
    },
    if (length(a$conflit_profils)) {
      htmltools::p(class = "mb-1 small", htmltools::strong(paste0(i18n$t("p4p_conflit"), " : ")),
                   paste(a$conflit_profils, collapse = ", "))
    },
    htmltools::p(
      class = "mb-1 small text-muted",
      sprintf("%s %s - P4 %s - %s %s - %s", i18n$t("p4p_regle"), a$regle %||% "-",
              .p4_pct(a$p4$rendement_net, lang),
              i18n$t("p4p_net_apres"), .p4_pct(a$p4$p4_net_apres, lang),
              if (!is.na(a$p4$manque_a_gagner_eur_an) && a$p4$manque_a_gagner_eur_an > 0) {
                paste(i18n$t("p4p_manque"), .p4_eur(a$p4$manque_a_gagner_eur_an, lang, "/an"))
              } else "")),
    htmltools::div(
      class = "d-flex gap-2",
      bouton("accepter", "p4p_accepter", "btn-outline-primary", a$id),
      bouton("modifier", "p4p_modifier", "btn-outline-secondary", a$id),
      bouton("rejeter", "p4p_rejeter", "btn-outline-danger", a$id)))
}

#' The P4 action plan card (pure HTML builder)
#'
#' @param plan A plan, or `NULL`.
#' @param i18n An i18n object.
#' @param ns Namespace function of the module.
#' @param profils Named vector of profile choices.
#' @param profil Selected profile key.
#' @param p4_possible Whether P4 is computed for the project.
#' @return An htmltools tag.
#' @noRd
p4_plan_panel <- function(plan, i18n, ns, profils, profil = "generalist", p4_possible = TRUE) {
  llm <- !is.null(plan) && identical(plan$origine, "llm")
  entete_classe <- if (llm) "bg-ia" else NULL
  notes <- NULL
  if (!is.null(plan) && !llm) {
    motifs <- vapply(plan$rejets, function(r) i18n$t(paste0("p4r_", r$code)), character(1))
    notes <- htmltools::div(
      class = "alert alert-warning py-1 mb-2",
      i18n$t(if (identical(plan$erreur, "reponse_rejetee")) "p4p_repli_rejet" else "p4p_repli_api"),
      if (length(motifs)) htmltools::tags$ul(
        class = "mb-0 small",
        lapply(unique(motifs), htmltools::tags$li)))
  }
  corps <- if (is.null(plan)) {
    htmltools::p(class = "text-muted", i18n$t(if (p4_possible) "p4p_aucun" else "p4p_sans_p4"))
  } else {
    htmltools::tagList(
      htmltools::p(class = "small mb-2",
                   htmltools::span(class = if (llm) "badge bg-ia" else "badge text-bg-light border",
                                   i18n$t(if (llm) "p4p_origine_llm" else "p4p_origine_repli")),
                   " ", sprintf(i18n$t("p4p_versions"), plan$regles$version_parametres,
                                plan$regles$version_regles),
                   if (isTRUE(plan$regles$provisoire)) paste0(" - ", i18n$t("p4p_provisoire"))),
      notes,
      lapply(plan$actions, .p4_plan_action_ui, i18n = i18n, ns = ns,
             sans_redaction = !llm),
      if (length(plan$sans_option)) {
        htmltools::p(class = "small text-muted mb-0",
                     paste0(i18n$t("p4p_sans_option"), " : ",
                            paste(vapply(plan$sans_option, function(s) s$ugf_nom, character(1)),
                                  collapse = ", ")))
      })
  }
  bslib::card(
    bslib::card_header(class = entete_classe,
                       if (llm) bsicons::bs_icon("stars", class = "me-2"),
                       i18n$t("p4p_titre")),
    bslib::card_body(
      htmltools::p(class = "text-muted small mb-2", i18n$t("p4p_explication")),
      if (p4_possible) {
        htmltools::div(
          class = "d-flex flex-wrap gap-2 align-items-end mb-2",
          shiny::selectInput(ns("profil"), i18n$t("p4p_profil"), choices = profils,
                             selected = profil, width = "260px"),
          htmltools::div(
            class = "mb-3",
            bslib::input_task_button(
              ns("generer"), i18n$t("p4p_generer"), label_busy = i18n$t("p4p_en_cours"),
              icon = bsicons::bs_icon("stars"), type = "light", class = "btn-ia btn-sm")))
      },
      corps))
}
