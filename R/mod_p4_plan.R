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
    en_cours <- function() identical(task$status(), "running")
    pret <- function() bslib::update_task_button("generer", state = "ready", session = session)

    # Remplace le plan courant par un plan genere. Si le plan courant porte des
    # actions validees ou modifiees, une copie datee en est gardee d'abord ; si
    # la copie echoue, rien n'est ecrase.
    sauver_generation <- function(plan) {
      i18n <- i18n_r()
      if (is.null(plan)) {
        shiny::showNotification(i18n$t("p4p_err_generation"), type = "error", duration = 8)
        return(invisible(FALSE))
      }
      pid <- app_state$project_id
      if (p4_plan_a_validations(plan_rv()) && !is.null(pid)) {
        chemin <- p4_plan_chemin(pid)
        if (!is.null(chemin) && file.exists(chemin) && is.null(p4_plan_archiver(pid))) {
          shiny::showNotification(i18n$t("p4p_err_sauvegarde"), type = "error", duration = 8)
          return(invisible(FALSE))
        }
      }
      sauver(plan)
      invisible(TRUE)
    }

    lancer <- function() {
      i18n <- i18n_r()
      project <- app_state$current_project
      prep <- tryCatch(
        p4_plan_preparer(project, p4_res(), input$profil %||% "generalist",
                         app_state$language %||% "fr"),
        error = function(e) e)
      if (inherits(prep, "error")) {
        # Une erreur du coeur (regles ou parametres refuses) : on le dit,
        # rien n'est ecrit, la session continue.
        pret()
        shiny::showNotification(i18n$t("p4p_err_preparation"), type = "error", duration = 10)
        return(invisible())
      }
      if (is.null(prep)) {
        pret()
        shiny::showNotification(i18n$t("p4p_sans_p4"), type = "warning", duration = 6)
        return(invisible())
      }
      suivi$pid <- app_state$project_id
      suivi$prep <- prep
      provider <- get_app_config("llm_provider", "anthropic")
      cle <- get_llm_api_key_var(provider)
      if (!is.null(cle) && nchar(Sys.getenv(cle)) == 0L) {
        # Pas de cle : pas d'appel, le plan degrade du coeur.
        pret()
        sauver_generation(.p4_plan_finaliser_sur(prep, erreur = "cle_absente"))
        return(invisible())
      }
      suivi$notif <- shiny::showNotification(
        htmltools::div(shiny::icon("spinner", class = "fa-spin me-2"), i18n$t("p4p_lance")),
        type = "message", duration = NULL)
      task$invoke(prep)
      invisible()
    }

    shiny::observeEvent(input$generer, {
      i18n <- i18n_r()
      if (deny_if_readonly(app_state, i18n) || en_cours()) { pret(); return() }
      if (p4_plan_a_validations(plan_rv())) {
        # Demander avant d'ecraser le travail de l'utilisateur ; le bouton
        # repasse a "pret" : aucune tache ne part tant qu'il n'a pas dit oui.
        pret()
        shiny::showModal(shiny::modalDialog(
          title = i18n$t("p4p_remplacer_titre"),
          i18n$t("p4p_remplacer_texte"),
          footer = htmltools::tagList(
            shiny::modalButton(i18n$t("p4p_annuler")),
            shiny::actionButton(ns("generer_confirme"), i18n$t("p4p_remplacer"),
                                class = "btn-warning")),
          easyClose = TRUE))
        return()
      }
      lancer()
    })
    shiny::observeEvent(input$generer_confirme, {
      shiny::removeModal()
      i18n <- i18n_r()
      if (deny_if_readonly(app_state, i18n) || en_cours()) return()
      lancer()
    })

    shiny::observeEvent(task$status(), {
      st <- task$status()
      if (!st %in% c("success", "error")) return()
      if (!is.null(suivi$notif)) shiny::removeNotification(suivi$notif)
      suivi$notif <- NULL
      if (!identical(shiny::isolate(app_state$project_id), suivi$pid)) return()
      plan <- if (identical(st, "success")) {
        task$result()
      } else {
        # Tache en erreur : meme repli que l'erreur interne, motif visible.
        p4_plan_repli_erreur(suivi$prep)
      }
      sauver_generation(plan)
    })

    # ---- Gestes de l'utilisateur -----------------------------------
    appliquer <- function(f, ...) {
      i18n <- i18n_r()
      if (deny_if_readonly(app_state, i18n)) return(invisible(FALSE))
      # Pendant la redaction, un geste serait ecrase par le retour du LLM.
      if (en_cours()) return(invisible(FALSE))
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
      if (en_cours()) return()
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
      occupe <- en_cours()
      if (occupe) {
        # Le panneau est redessine au demarrage de la tache : le bouton est
        # recree a "pret", on le remet a "occupe" une fois affiche.
        session$onFlushed(function() {
          bslib::update_task_button("generer", state = "busy", session = session)
        }, once = TRUE)
      }
      p4_plan_panel(plan_rv(), i18n, ns, p4_plan_profils_choix(app_state$language %||% "fr"),
                    shiny::isolate(input$profil) %||% "generalist",
                    p4_possible = is.null(res$erreur) && !is.null(res$units$P4),
                    occupe = occupe)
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
.p4_plan_action_ui <- function(a, i18n, ns, sans_redaction, profils = character(0), occupe = FALSE) {
  lang <- i18n$language %||% "fr"
  champ <- function(cle, valeur) sprintf(i18n$t("p4p_champ"), i18n$t(cle), valeur)
  libelle_profil <- function(k) {
    j <- match(k, profils)
    if (is.na(j) || is.null(names(profils))) k else names(profils)[j]
  }
  bouton <- function(evt, cle, classe, id) {
    htmltools::tags$button(
      type = "button", class = paste("btn btn-sm", classe),
      disabled = if (occupe) NA else NULL,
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
      htmltools::p(class = "mb-1 small", htmltools::strong(champ("p4p_justification", "")),
                   a$justification)
    } else if (sans_redaction) {
      htmltools::p(class = "mb-1 small text-muted", i18n$t("p4p_sans_redaction"))
    },
    if (nzchar(a$arbitrage)) {
      htmltools::p(class = "mb-1 small", htmltools::strong(champ("p4p_arbitrage", "")),
                   a$arbitrage)
    },
    if (length(a$conflit_profils)) {
      htmltools::p(class = "mb-1 small", htmltools::strong(champ("p4p_conflit", "")),
                   paste(unique(vapply(a$conflit_profils, libelle_profil, "")), collapse = ", "))
    },
    htmltools::p(
      class = "mb-1 small text-muted",
      sprintf("%s %s - P4 %s - %s %s - %s", i18n$t("p4p_regle"), a$regle %||% "-",
              .p4_pct(a$p4$rendement_net, lang),
              i18n$t("p4p_net_apres"), .p4_pct(a$p4$p4_net_apres, lang),
              if (!is.na(a$p4$manque_a_gagner_eur_an) && a$p4$manque_a_gagner_eur_an > 0) {
                paste(i18n$t("p4p_manque"),
                    sprintf(i18n$t("p4p_par_an"), .p4_eur(a$p4$manque_a_gagner_eur_an, lang)))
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
#' @param occupe Whether a drafting is running (the user's gestures are disabled).
#' @return An htmltools tag.
#' @noRd
p4_plan_panel <- function(plan, i18n, ns, profils, profil = "generalist", p4_possible = TRUE,
                          occupe = FALSE) {
  llm <- !is.null(plan) && identical(plan$origine, "llm")
  entete_classe <- if (llm) "bg-ia" else NULL
  notes <- NULL
  if (!is.null(plan) && !llm) {
    motifs <- vapply(plan$rejets, function(r) i18n$t(paste0("p4r_", r$code)), character(1))
    notes <- htmltools::div(
      class = "alert alert-warning py-1 mb-2",
      i18n$t(switch(if (is.na(plan$erreur %||% NA)) "api" else plan$erreur, reponse_rejetee = "p4p_repli_rejet",
                    erreur = "p4p_repli_erreur", "p4p_repli_api")),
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
             sans_redaction = !llm, profils = profils, occupe = occupe),
      if (length(plan$sans_option)) {
        htmltools::p(class = "small text-muted mb-0",
                     sprintf(i18n$t("p4p_champ"), i18n$t("p4p_sans_option"),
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
              icon = bsicons::bs_icon("stars"), type = NULL, class = "btn btn-ia btn-sm")))
      },
      corps))
}
