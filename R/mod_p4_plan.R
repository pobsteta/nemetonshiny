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
  action_sidebar_layout(
    ns("actions_collapse"), get_i18n(get_app_options()$language),
    actions = shiny::uiOutput(ns("actions")),
    shiny::uiOutput(ns("carte"))
  )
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
        # Une erreur du coeur : message precis si elle est connue, generique
        # sinon ; le texte brut va au journal. Rien n'est ecrit, la session
        # continue.
        pret()
        shiny::showNotification(.p4_plan_erreur_texte(prep, i18n), type = "error", duration = 10)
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
          if (inherits(nouveau, "nemetonshiny_plan_p4_annee_invalide")) "p4p_err_annee" else
          if (inherits(nouveau, "nemetonshiny_plan_p4_option_manquante")) "p4p_err_option" else
          "p4p_err_sauvegarde"
        shiny::showNotification(i18n$t(cle), type = "error", duration = 6)
        return(invisible(FALSE))
      }
      sauver(nouveau)
      invisible(TRUE)
    }

    shiny::observeEvent(input$accepter, {
      appliquer(p4_plan_accepter, input$accepter$id)
    })
    shiny::observeEvent(input$choisir, {
      appliquer(p4_plan_choisir, input$choisir$id, input$choisir$option)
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
    output$actions <- shiny::renderUI({
      i18n <- i18n_r()
      res <- p4_res()
      if (is.null(res) || !is.null(res$erreur) || is.null(res$units$P4)) {
        return(htmltools::p(class = "small text-muted mb-0", i18n$t("p4p_actions_sans_p4")))
      }
      occupe <- shiny::isolate(en_cours())
      if (occupe) {
        # Le bouton est recree a "pret" : on le remet a "occupe" une fois affiche.
        session$onFlushed(function() {
          bslib::update_task_button("generer", state = "busy", session = session)
        }, once = TRUE)
      }
      .p4_plan_actions_ui(i18n, ns, p4_plan_profils_choix(app_state$language %||% "fr"),
                          shiny::isolate(input$profil) %||% "generalist")
    })

    output$carte <- shiny::renderUI({
      i18n <- i18n_r()
      res <- p4_res()
      if (is.null(res)) {
        # Mission 388 : sous-onglet vide sans P4, il dit quoi faire.
        return(htmltools::div(
          class = "alert alert-info",
          i18n$t(if (is.null(app_state$current_project)) "p4_vide_projet" else "p4_vide_plan")))
      }
      p4_plan_panel(plan_rv(), i18n, ns, p4_plan_profils_choix(app_state$language %||% "fr"),
                    p4_possible = is.null(res$erreur) && !is.null(res$units$P4),
                    occupe = en_cours())
    })
  })
}

#' Controls of the plan (actor profile, AI drafting), in the action panel
#' @noRd
.p4_plan_actions_ui <- function(i18n, ns, profils, profil = "generalist") {
  htmltools::tagList(
    shiny::selectInput(ns("profil"), i18n$t("p4p_profil"), choices = profils,
                       selected = profil, width = "100%"),
    bslib::input_task_button(
      ns("generer"), i18n$t("p4p_generer"), label_busy = i18n$t("p4p_en_cours"),
      icon = bsicons::bs_icon("stars"), type = NULL, class = "btn btn-ia btn-sm w-100"))
}

#' Profile choices of the plan card (key -> label)
#' @noRd
p4_plan_profils_choix <- function(lang) {
  ch <- get_expert_choices(lang)
  ch[ch %in% .p4_plan_profils_connus()]
}

#' One action of the plan, as a card
#' @noRd
.p4_plan_action_ui <- function(a, i18n, ns, profils = character(0), occupe = FALSE) {
  lang <- i18n$language %||% "fr"
  champ <- function(cle, valeur) sprintf(i18n$t("p4p_champ"), i18n$t(cle), valeur)
  libelle_profil <- function(k) {
    j <- match(k, profils)
    if (is.na(j) || is.null(names(profils))) k else names(profils)[j]
  }
  a_choisir <- identical(a$origine, "repli") && !nzchar(a$option)
  sans_redaction <- !identical(a$origine, "llm")
  bouton <- function(evt, cle, classe, id, desactive = FALSE) {
    htmltools::tags$button(
      type = "button", class = paste("btn btn-sm", classe),
      disabled = if (occupe || desactive) NA else NULL,
      onclick = sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})", ns(evt),
                        jsonlite::toJSON(list(id = id), auto_unbox = TRUE)),
      i18n$t(cle))
  }
  option_ui <- function(o) {
    choisie <- identical(o$option, a$option)
    ef <- if (length(o$effets)) paste(sprintf("%s %s", names(o$effets), unlist(o$effets)), collapse = ", ") else "-"
    htmltools::div(
      class = paste("d-flex flex-wrap gap-2 align-items-center small border-top py-1",
                    if (choisie) "fw-bold"),
      htmltools::span(i18n$t(paste0("p4_opt_", o$option))),
      htmltools::span(class = "badge text-bg-light border", i18n$t(paste0("p4t_", o$tableau))),
      htmltools::span(class = "badge text-bg-light border",
                      i18n$t(if (isTRUE(o$dominee)) "p4p_dominee" else "p4p_non_dominee")),
      htmltools::span(class = "text-muted",
                      sprintf("%s %s - %s %s - %s %s", i18n$t("p4p_net_apres"), .p4_pct(o$p4_net_apres, lang),
                              i18n$t("p4p_gain"), .p4_pct(o$delta_p4, lang), i18n$t("p4p_effets"), ef)),
      if (choisie) {
        htmltools::span(class = "badge text-bg-success", i18n$t("p4p_choisie"))
      } else {
        htmltools::tags$button(
          type = "button", class = "btn btn-sm btn-outline-primary",
          disabled = if (occupe) NA else NULL,
          onclick = sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})", ns("choisir"),
                            jsonlite::toJSON(list(id = a$id, option = o$option), auto_unbox = TRUE)),
          i18n$t("p4p_choisir"))
      })
  }
  statut_classe <- switch(a$statut, validee = "text-bg-success", abandonnee = "text-bg-secondary",
                          "text-bg-light border")
  titre <- if (nzchar(a$libelle)) a$libelle else if (nzchar(a$option)) i18n$t(paste0("p4_opt_", a$option)) else
    i18n$t("p4p_sans_choix")
  htmltools::div(
    class = paste("border rounded p-2 mb-2", if (identical(a$statut, "abandonnee")) "opacity-50"),
    htmltools::div(
      class = "d-flex flex-wrap gap-2 align-items-center mb-1",
      htmltools::strong(a$ugf_nom),
      if (!is.na(a$p4$rang)) htmltools::span(class = "badge text-bg-light border",
                                             sprintf("%s %d", i18n$t("p4p_rang"), a$p4$rang)),
      if (!is.na(a$alea_concentrante)) {
        htmltools::span(class = "badge text-bg-light border", i18n$t("p4p_concentrante"))
      },
      if (identical(a$origine, "coeur")) {
        htmltools::span(class = "badge text-bg-light border", i18n$t("p4p_origine_coeur"))
      },
      if (nzchar(a$option)) {
        htmltools::span(class = "badge text-bg-light border", i18n$t(paste0("p4_opt_", a$option)))
      } else if (a_choisir) {
        htmltools::span(class = "badge text-bg-warning", i18n$t("p4p_sans_choix"))
      },
      if (nzchar(a$tableau)) {
        htmltools::span(class = "badge text-bg-light border", i18n$t(paste0("p4t_", a$tableau)))
      },
      htmltools::span(class = paste("badge", statut_classe), i18n$t(paste0("p4s_", a$statut))),
      if (a$modifiee) htmltools::span(class = "badge text-bg-info", i18n$t("p4p_modifiee")),
      if (length(a$arbitrage_axes)) {
        htmltools::span(class = "badge text-bg-warning", i18n$t("p4p_arbitrage_axe"))
      }),
    htmltools::div(htmltools::strong(titre), " ", htmltools::span(class = "text-muted", a$annee)),
    if (a_choisir) {
      htmltools::div(
        class = "mb-1",
        htmltools::p(class = "mb-1 small text-warning-emphasis", i18n$t("p4p_choisir_msg")),
        lapply(a$options, option_ui))
    },
    if (nzchar(a$justification)) {
      htmltools::p(class = "mb-1 small", htmltools::strong(champ("p4p_justification", "")),
                   a$justification)
    } else if (sans_redaction && !a_choisir) {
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
      bouton("accepter", "p4p_accepter", "btn-outline-primary", a$id, desactive = a_choisir),
      bouton("modifier", "p4p_modifier", "btn-outline-secondary", a$id, desactive = a_choisir),
      bouton("rejeter", "p4p_rejeter", "btn-outline-danger", a$id)))
}

#' Actions of the plan in the blocks of the core's priority lists
#' @noRd
.p4_plan_blocs_ui <- function(plan, i18n, ns, profils, occupe) {
  blocs <- lapply(.P4_PLAN_LISTES, function(l) {
    acts <- Filter(function(a) identical(a$liste, l), plan$actions)
    if (!length(acts)) return(NULL)
    htmltools::div(
      class = "mb-2",
      htmltools::h6(class = "mt-2", i18n$t(paste0("p4p_liste_", l))),
      lapply(acts, .p4_plan_action_ui, i18n = i18n, ns = ns, profils = profils, occupe = occupe))
  })
  htmltools::tagList(blocs)
}

#' The P4 action plan card (pure HTML builder)
#'
#' @param plan A plan, or `NULL`.
#' @param i18n An i18n object.
#' @param ns Namespace function of the module.
#' @param profils Named vector of profile choices.
#' @param p4_possible Whether P4 is computed for the project.
#' @param occupe Whether a drafting is running (the user's gestures are disabled).
#' @return An htmltools tag.
#' @noRd
p4_plan_panel <- function(plan, i18n, ns, profils, p4_possible = TRUE,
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
      .p4_plan_blocs_ui(plan, i18n, ns, profils, occupe))
  }
  bslib::card(
    fill = FALSE, class = "flex-shrink-0",
    bslib::card_header(class = entete_classe,
                       if (llm) bsicons::bs_icon("stars", class = "me-2"),
                       i18n$t("p4p_titre")),
    bslib::card_body(
      fill = FALSE,
      htmltools::p(class = "text-muted small mb-2", i18n$t("p4p_explication")),
      corps))
}
