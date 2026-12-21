#' Project Module for nemetonApp
#'
#' @description
#' Shiny module for project metadata form.
#' Handles project name, description, owner, and creation date.
#'
#' @name mod_project
#' @keywords internal
NULL


#' Project Module UI
#'
#' @param id Character. Module namespace ID.
#'
#' @return Shiny UI elements.
#'
#' @noRd
mod_project_ui <- function(id) {
  ns <- shiny::NS(id)

  # Get language for translations
  opts <- get_app_options()
  lang <- opts$language %||% "fr"
  i18n <- get_i18n(lang)

  # Collapsible card using bslib::card with Bootstrap collapse
  htmltools::tagList(
    # Header that toggles collapse
    htmltools::tags$div(
      class = "card mb-3",
      htmltools::tags$div(
        class = "card-header bg-success text-white py-2",
        style = "cursor: pointer;",
        `data-bs-toggle` = "collapse",
        `data-bs-target` = paste0("#", ns("project_collapse")),
        `aria-expanded` = "false",
        `aria-controls` = ns("project_collapse"),
        htmltools::div(
          class = "d-flex align-items-center justify-content-between",
          htmltools::div(
            class = "d-flex align-items-center",
            bsicons::bs_icon("folder-plus", class = "me-2"),
            i18n$t("project_info")
          ),
          bsicons::bs_icon("chevron-down", class = "collapse-icon")
        )
      ),
      # Collapsible body
      htmltools::tags$div(
        id = ns("project_collapse"),
        class = "collapse",
        htmltools::tags$div(
          class = "card-body",
          # Project name (required)
          htmltools::div(
            class = "mb-3",
            shiny::textInput(
              ns("name"),
              label = htmltools::tagList(
                i18n$t("project_name"),
                htmltools::span("*", class = "text-danger")
              ),
              placeholder = i18n$t("project_name_placeholder"),
              width = "100%"
            ),
            htmltools::div(
              id = ns("name_feedback"),
              class = "invalid-feedback d-none",
              i18n$t("field_required")
            ),
            htmltools::tags$small(
              class = "text-muted",
              sprintf("%s: 100 %s", i18n$t("max_chars"), i18n$t("characters"))
            )
          ),

          # Description (optional)
          htmltools::div(
            class = "mb-3",
            shiny::textAreaInput(
              ns("description"),
              label = i18n$t("project_description"),
              placeholder = i18n$t("project_description_placeholder"),
              rows = 3,
              width = "100%"
            ),
            htmltools::tags$small(
              class = "text-muted",
              sprintf("%s: 500 %s", i18n$t("max_chars"), i18n$t("characters"))
            )
          ),

          # Owner (optional)
          htmltools::div(
            class = "mb-3",
            shiny::textInput(
              ns("owner"),
              label = i18n$t("project_owner"),
              placeholder = i18n$t("project_owner_placeholder"),
              width = "100%"
            ),
            htmltools::tags$small(
              class = "text-muted",
              sprintf("%s: 100 %s", i18n$t("max_chars"), i18n$t("characters"))
            )
          ),

          # UGF classification profile (ONF / CRPF / OFB / Generic, configurable)
          htmltools::div(
            class = "mb-3",
            shiny::selectInput(
              ns("groupes_profile"),
              label = i18n$t("project_groupes_profile"),
              choices = get_groupes_profile_choices(lang = lang),
              selected = get_default_groupes_profile(),
              width = "100%"
            ),
            htmltools::tags$small(
              class = "text-muted",
              i18n$t("project_groupes_profile_help")
            )
          ),

          # Foret ancienne -> N2 continuite (spec 031) : plus de bloc d'upload.
          # La couche IGN " BD Forets anciennes " (nationale, Etalab 2.0) est
          # recuperee automatiquement au calcul (voir build_foret_ancienne_layer
          # -> nemeton::load_foret_ancienne_source). Rien a configurer.

          # Les sources Theia optionnelles (coupes rases SUFOSAT -> T3, spec
          # 030 ; rafraichissement urbain LST -> A5, spec 032) ne sont plus
          # configurees ici : elles ont rejoint l'onglet " Sources
          # optionnelles " du modal de parametres (roue dentee), aux cotes des
          # identifiants Theia dont elles dependent - cf. mod_sources_config.

          # Creation date (auto)
          htmltools::div(
            class = "mb-3",
            htmltools::tags$label(
              class = "form-label",
              i18n$t("project_date")
            ),
            shiny::uiOutput(ns("date_display")),
            htmltools::tags$small(
              class = "text-muted",
              i18n$t("auto_generated")
            )
          ),

          # Storage directory (visible only when a project is loaded)
          shiny::uiOutput(ns("path_display")),

          # Livrable de station (mission 313) : place dans les donnees du
          # projet, a cote du dossier de stockage, car c'est une donnee
          # copiee dans ce dossier (station/<producteur>/).
          shiny::uiOutput(ns("station_bloc"))
        ),
        # Footer
        htmltools::tags$div(
          class = "card-footer d-flex justify-content-between align-items-center",
          shiny::uiOutput(ns("validation_message")),
          shiny::uiOutput(ns("action_button"))
        )
      )
    ),
    # JavaScript for character limits and collapse icon rotation
    htmltools::tags$script(htmltools::HTML(sprintf("
      $(document).ready(function() {
        // Character limits
        $('#%s').on('input', function() {
          if ($(this).val().length > 100) {
            $(this).val($(this).val().substring(0, 100));
          }
        });
        $('#%s').on('input', function() {
          if ($(this).val().length > 500) {
            $(this).val($(this).val().substring(0, 500));
          }
        });
        $('#%s').on('input', function() {
          if ($(this).val().length > 100) {
            $(this).val($(this).val().substring(0, 100));
          }
        });
      });
    ", ns("name"), ns("description"), ns("owner"))))
  )
}


#' Project Module Server
#'
#' @param id Character. Module namespace ID.
#' @param app_state Reactive values. Application state.
#' @param selected_parcels Reactive. Selected parcels sf object.
#' @param commune_geometry Reactive. Current commune boundary sf object,
#'   persisted with the project so it can be restored without a refetch.
#'
#' @return List with reactive values:
#'   - project_created: Reactive that fires when project is created
#'   - current_project: Reactive with current project info
#'
#' @noRd
mod_project_server <- function(id, app_state, selected_parcels,
                               commune_geometry = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Get translations
    opts <- get_app_options()
    lang <- opts$language %||% "fr"
    i18n <- get_i18n(lang)

    # Reactive values
    rv <- shiny::reactiveValues(
      current_project = NULL,
      editing_project_id = NULL,  # NULL = create mode, ID = edit mode
      validation_errors = character(0),
      project_date = format(Sys.time(), "%d/%m/%Y %H:%M"),
      last_opened_project_id = NULL  # Track to avoid re-opening panel on same project
    )

    # ========================================
    # Validation
    # ========================================

    validate_form <- function() {
      errors <- character(0)

      # Name is required
      name <- trimws(input$name %||% "")
      if (nchar(name) == 0) {
        errors <- c(errors, i18n$t("name_required"))
      } else if (nchar(name) > 100) {
        errors <- c(errors, i18n$t("name_too_long"))
      }

      # Description length
      description <- input$description %||% ""
      if (nchar(description) > 500) {
        errors <- c(errors, i18n$t("description_too_long"))
      }

      # Owner length
      owner <- input$owner %||% ""
      if (nchar(owner) > 100) {
        errors <- c(errors, i18n$t("owner_too_long"))
      }

      rv$validation_errors <- errors
      length(errors) == 0
    }


    # ========================================
    # UI Outputs
    # ========================================

    # Date display
    output$date_display <- shiny::renderUI({
      htmltools::div(
        class = "form-control-plaintext",
        rv$project_date
      )
    })

    # Storage directory (only meaningful for a loaded/edited project)
    output$path_display <- shiny::renderUI({
      pid <- rv$editing_project_id
      if (is.null(pid)) return(NULL)
      path <- get_project_path(pid)
      if (is.null(path)) return(NULL)
      htmltools::div(
        class = "mb-3",
        htmltools::tags$label(
          class = "form-label",
          i18n$t("project_path_label")
        ),
        htmltools::tags$code(
          class = "d-block text-break",
          style = "background:#f8f9fa;padding:.4rem .6rem;border-radius:.25rem;",
          path
        )
      )
    })

    # Action button (Create/Update)
    # Force rendering even when the collapse panel is hidden, otherwise
    # the button's disabled state won't update until the panel opens.
    output$action_button <- shiny::renderUI({
      parcels <- selected_parcels()

      # Check if we have parcels
      has_parcels <- !is.null(parcels) && nrow(parcels) > 0

      if (is.null(rv$editing_project_id)) {
        # Create mode
        shiny::actionButton(
          ns("create_project"),
          label = i18n$t("create_project"),
          class = "btn-success",
          icon = bsicons::bs_icon("plus-circle"),
          disabled = !has_parcels
        )
      } else {
        # Edit mode
        htmltools::tagList(
          shiny::actionButton(
            ns("update_project"),
            label = i18n$t("update_project"),
            class = "btn-primary",
            icon = bsicons::bs_icon("save")
          ),
          shiny::actionButton(
            ns("delete_project"),
            label = i18n$t("delete"),
            class = "btn-outline-danger",
            icon = bsicons::bs_icon("trash")
          )
        )
      }
    })
    shiny::outputOptions(output, "action_button", suspendWhenHidden = FALSE)

    # ========================================
    # Restore Project Form When Loading
    # ========================================

    shiny::observeEvent(app_state$current_project, {
      project <- app_state$current_project
      if (is.null(project) || is.null(project$metadata)) {
        # Reset form fields when project is cleared (e.g., commune change)
        shiny::updateTextInput(session, "name", value = "")
        shiny::updateTextAreaInput(session, "description", value = "")
        shiny::updateTextInput(session, "owner", value = "")
        shiny::updateSelectInput(session, "groupes_profile",
                                 selected = get_default_groupes_profile())
        rv$editing_project_id <- NULL
        rv$current_project <- NULL
        rv$project_date <- format(Sys.time(), "%d/%m/%Y %H:%M")
        # Collapse the panel
        shiny::insertUI(
          selector = "body",
          where = "beforeEnd",
          ui = htmltools::tags$script(htmltools::HTML(sprintf(
            "$('#%s').collapse('hide');", ns("project_collapse")
          ))),
          immediate = TRUE
        )
        return()
      }

      # Fill in form fields with project data
      shiny::updateTextInput(
        session,
        "name",
        value = project$metadata$name %||% ""
      )
      shiny::updateTextAreaInput(
        session,
        "description",
        value = project$metadata$description %||% ""
      )
      shiny::updateTextInput(
        session,
        "owner",
        value = project$metadata$owner %||% ""
      )

      # Restore UGF groupes profile (fall back to config default)
      shiny::updateSelectInput(
        session,
        "groupes_profile",
        choices = get_groupes_profile_choices(lang = lang),
        selected = project$metadata$groupes_profile %||% get_default_groupes_profile()
      )

      # Store date for display update
      if (!is.null(project$metadata$created_at)) {
        rv$project_date <- format(as.POSIXct(project$metadata$created_at), "%d/%m/%Y %H:%M")
      }

      # Set editing mode with project ID
      rv$editing_project_id <- project$id
      rv$current_project <- project

      # Open the collapse panel only when a NEW project is loaded for
      # the first time (different project ID). Skip when the same project
      # is reloaded (after computation, retry, cancel, etc.) to avoid
      # the panel popping open unexpectedly.
      is_new_project <- !identical(project$id, rv$last_opened_project_id)
      rv$last_opened_project_id <- project$id
      if (is_new_project && !isTRUE(app_state$restore_in_progress)) {
        shiny::insertUI(
          selector = "body",
          where = "beforeEnd",
          ui = htmltools::tags$script(htmltools::HTML(sprintf("
            $('#%s').collapse('show');
          ", ns("project_collapse")))),
          immediate = TRUE
        )
      }
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    # Open collapse when parcels are selected (new project mode)
    shiny::observeEvent(selected_parcels(), {
      parcels <- selected_parcels()
      if (!is.null(parcels) && nrow(parcels) > 0 && is.null(rv$editing_project_id)) {
        # New parcels selected and not in edit mode - open the form
        shiny::insertUI(
          selector = "body",
          where = "beforeEnd",
          ui = htmltools::tags$script(htmltools::HTML(sprintf("
            $('#%s').collapse('show');
          ", ns("project_collapse")))),
          immediate = TRUE
        )
      }
    }, ignoreInit = TRUE)


    # ========================================
    # Create Project
    # ========================================

    # Validation message output
    output$validation_message <- shiny::renderUI({
      errors <- rv$validation_errors
      if (length(errors) == 0) return(NULL)
      htmltools::div(
        class = "text-danger small",
        htmltools::HTML(paste(errors, collapse = "<br>"))
      )
    })

    shiny::observe({
      if (!validate_form()) {
        # Validation errors are displayed via renderUI above
        return()
      }

      # Get parcels
      parcels <- selected_parcels()

      # Check if parcels are selected
      if (is.null(parcels) || nrow(parcels) == 0) {
        shiny::showNotification(
          i18n$t("no_parcels_selected"),
          type = "warning"
        )
        return()
      }

      # Guard against renderUI button creation (NULL -> 0 transition)
      # When the form switches from create to edit mode, the new button's
      # input value goes from NULL to 0, which triggers bindEvent.
      # Only proceed if a button was actually clicked (value > 0).
      create_clicked <- isTRUE(input$create_project > 0)
      update_clicked <- isTRUE(input$update_project > 0)
      shiny::req(create_clicked || update_clicked)

      # Mettre a jour un projet ouvert en lecture seule (verrou d'autrui, role
      # lecteur) reecrirait ses parcelles et ses metadonnees sous ce verrou.
      # Creer un projet neuf reste permis.
      if (!is.null(rv$editing_project_id) && deny_if_readonly(app_state)) return()

      # Validate parcels are sf objects
      if (!inherits(parcels, "sf")) {
        cli::cli_alert_danger("Parcels are not sf objects! Class: {paste(class(parcels), collapse=', ')}")
        shiny::showNotification(
          "Erreur: les parcelles ne sont pas au format spatial",
          type = "error"
        )
        return()
      }

      cli::cli_alert_info("Saving {nrow(parcels)} parcels (class: {paste(class(parcels), collapse=', ')})")

      # Snapshot the current commune boundary (cached for instant restore).
      commune_geom <- tryCatch(commune_geometry(), error = function(e) NULL)

      tryCatch({
        if (is.null(rv$editing_project_id)) {
          # CREATE mode
          project <- create_project(
            name = trimws(input$name),
            description = input$description %||% "",
            owner = input$owner %||% "",
            parcels = parcels,
            groupes_profile = input$groupes_profile %||% NULL,
            commune_geometry = commune_geom
          )

          rv$current_project <- project
          rv$editing_project_id <- project$id

          # Update app state - reload through load_project() so the UGF
          # tab receives a fully-populated object (parcels + tenements +
          # ugs auto-generated via ensure_project_ug). Without
          # this, create_project() only returns list(id, path, metadata)
          # and the mod_ug observer short-circuits on is.null(parcels),
          # leaving the UGF map empty.
          full_project <- tryCatch(
            load_project(project$id),
            error = function(e) project
          )
          app_state$current_project <- full_project %||% project
          app_state$project_id <- project$id
          app_state$refresh_projects <- Sys.time()  # Refresh recent projects list

          shiny::showNotification(
            sprintf("%s: %s", i18n$t("project_created"), project$metadata$name),
            type = "message"
          )
        } else {
          # UPDATE mode
          project <- update_project(
            project_id = rv$editing_project_id,
            name = trimws(input$name),
            description = input$description %||% "",
            owner = input$owner %||% "",
            parcels = parcels,
            groupes_profile = input$groupes_profile %||% NULL,
            commune_geometry = commune_geom
          )

          rv$current_project <- project

          # Update app state - see CREATE branch above. update_project()
          # returns parcels + indicators but no tenements/ugs, so we
          # also reload through load_project() to keep the UGF map in
          # sync (especially after a parcel change that may have made
          # the previous UGF layout obsolete).
          full_project <- tryCatch(
            load_project(project$id),
            error = function(e) project
          )
          app_state$current_project <- full_project %||% project
          app_state$refresh_projects <- Sys.time()

          shiny::showNotification(
            sprintf("%s: %s", i18n$t("project_updated"), project$metadata$name),
            type = "message"
          )
          if (isTRUE(project$ugf_reinitialisees)) {
            shiny::showNotification(i18n$t("ugf_reinitialisees"),
                                    type = "warning", duration = 15)
          }
        }
      }, error = function(e) {
        cli::cli_alert_danger("Error saving project: {e$message}")
        shiny::showNotification(
          paste(i18n$t("error"), e$message),
          type = "error"
        )
      })
    }) |> shiny::bindEvent(input$create_project, input$update_project)


    # ========================================
    # Delete Project
    # ========================================

    shiny::observeEvent(input$delete_project, {
      if (deny_if_readonly(app_state)) return()
      shiny::showModal(shiny::modalDialog(
        title = htmltools::div(
          class = "text-danger",
          bsicons::bs_icon("exclamation-triangle", class = "me-2"),
          i18n$t("delete_project")
        ),
        htmltools::p(i18n$t("confirm_delete_project")),
        htmltools::p(class = "text-muted small", i18n$t("delete_project_warning")),
        footer = htmltools::tagList(
          shiny::modalButton(i18n$t("cancel")),
          shiny::actionButton(
            ns("confirm_delete_project"),
            i18n$t("delete"),
            class = "btn-danger"
          )
        )
      ))
    })

    shiny::observeEvent(input$confirm_delete_project, {
      if (deny_if_readonly(app_state)) return()
      shiny::removeModal()

      tryCatch({
        delete_project(rv$editing_project_id)

        # Reset state
        rv$current_project <- NULL
        rv$editing_project_id <- NULL
        rv$project_date <- format(Sys.time(), "%d/%m/%Y %H:%M")

        # Clear form
        shiny::updateTextInput(session, "name", value = "")
        shiny::updateTextAreaInput(session, "description", value = "")
        shiny::updateTextInput(session, "owner", value = "")
        shiny::updateSelectInput(session, "groupes_profile",
                                 selected = get_default_groupes_profile())

        # Update app state
        app_state$current_project <- NULL
        app_state$project_id <- NULL
        app_state$refresh_projects <- Sys.time()

        shiny::showNotification(
          i18n$t("project_deleted"),
          type = "message"
        )
      }, error = function(e) {
        shiny::showNotification(
          paste(i18n$t("error"), e$message),
          type = "error"
        )
      })
    })


    # ========================================
    # Livrable de station (mission 313)
    # ========================================

    station_res <- shiny::reactiveVal(NULL)

    shiny::observeEvent(app_state$project_id, {
      pid <- app_state$project_id
      pp <- if (is.null(pid)) NULL else get_project_path(pid)
      station_res(if (is.null(pp)) NULL else tryCatch(lire_livrable_station(pp), error = function(e) NULL))
    }, ignoreNULL = FALSE)

    shiny::observeEvent(input$station_importer, {
      if (deny_if_readonly(app_state)) return()
      f <- input$station_fichiers
      pid <- app_state$project_id
      if (is.null(f) || !any(f$name == "station-gradients.json")) {
        shiny::showNotification(i18n$t("station_pas_de_contrat"), type = "warning")
        return()
      }
      shiny::showNotification(i18n$t("station_importer"), type = "message", duration = 3)
      tryCatch({
        ugf <- .station_ugf_projet(pid)
        if (is.null(ugf)) {
          shiny::showNotification(i18n$t("station_pas_d_ugf"), type = "warning")
          return()
        }
        # Les fichiers televerses sont renommes par Shiny : on les range sous
        # leur nom d'origine dans un dossier temporaire.
        tmp <- tempfile("station_")
        dir.create(tmp)
        on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
        file.copy(f$datapath, file.path(tmp, f$name))
        res <- importer_livrable_station(file.path(tmp, "station-gradients.json"),
                                         ugf, get_project_path(pid))
        station_res(res)
        shiny::showNotification(i18n$t("station_import_ok"), type = "message")
        if (!is.null(res$ancien)) {
          shiny::showNotification(i18n$t("station_import_ancien"), type = "message")
        }
      }, error = function(e) {
        shiny::showNotification(station_message_erreur(e, i18n), type = "error", duration = 15)
      })
    })

    # Sans projet charge : bloc d'import remplace par la raison.
    output$station_bloc <- shiny::renderUI({
      if (is.null(app_state$project_id)) {
        return(htmltools::div(
          class = "mb-3 border-top pt-3 small text-muted",
          i18n$t("station_pas_de_projet")
        ))
      }
      htmltools::div(
        class = "mb-3 border-top pt-3",
        htmltools::tags$label(class = "form-label fw-semibold", i18n$t("station_titre")),
        htmltools::tags$small(class = "d-block text-muted mb-2", i18n$t("station_aide")),
        shiny::fileInput(ns("station_fichiers"), label = i18n$t("station_fichiers"),
                         multiple = TRUE, accept = c(".json", ".tif", ".tiff")),
        shiny::actionButton(ns("station_importer"), i18n$t("station_importer"),
                            class = "btn-outline-primary btn-sm"),
        shiny::uiOutput(ns("station_relance")),
        shiny::uiOutput(ns("station_mentions"))
      )
    })

    # Relance du calcul de station (mission 317) : jamais automatique, bouton
    # + confirmation ; sans sylvostation / sans depot, bouton grise avec la raison.
    station_tic <- shiny::reactiveVal(0L)

    output$station_relance <- shiny::renderUI({
      station_tic()
      pid <- app_state$project_id
      pp <- if (is.null(pid)) NULL else get_project_path(pid)
      if (is.null(pp)) return(NULL)
      if (.station_actif(pid)) {
        shiny::invalidateLater(3000)
        pg <- station_relance_progression(pid)
        return(htmltools::div(
          class = "mt-2 small",
          htmltools::tags$div(sprintf(i18n$t("station_rel_progres"), pg$terminees, pg$total)),
          if (pg$total > 0L) htmltools::tags$div(
            class = "progress mb-1", style = "height: 6px;",
            htmltools::tags$div(class = "progress-bar", role = "progressbar",
                                style = sprintf("width: %d%%;", round(100 * pg$terminees / pg$total)))),
          shiny::actionButton(ns("station_arreter"), i18n$t("station_rel_arreter"),
                              class = "btn-outline-danger btn-sm"),
          htmltools::tags$details(
            class = "mt-1",
            htmltools::tags$summary(i18n$t("station_rel_journal")),
            htmltools::tags$pre(class = "small mb-0", paste(pg$journal, collapse = "\n")))
        ))
      }
      pre <- station_relance_prerequis(i18n, pp, pid)
      btn <- shiny::actionButton(ns("station_recalculer"), i18n$t("station_recalculer"),
                                 class = "btn-outline-primary btn-sm mt-2")
      if (!pre$ok) {
        btn <- htmltools::tagAppendAttributes(btn, disabled = "disabled")
      }
      htmltools::tagList(
        btn,
        if (!pre$ok) htmltools::tags$ul(
          class = "small text-muted mb-0 mt-1",
          lapply(pre$raisons, htmltools::tags$li)))
    })

    shiny::observeEvent(input$station_recalculer, {
      if (deny_if_readonly(app_state)) return()
      pid <- app_state$project_id
      pp <- if (is.null(pid)) NULL else get_project_path(pid)
      if (is.null(pp)) return()
      pre <- station_relance_prerequis(i18n, pp, pid)
      if (!pre$ok && !length(pre$configs)) {
        shiny::showNotification(paste(pre$raisons, collapse = " "), type = "warning", duration = 15)
        return()
      }
      shiny::showModal(shiny::modalDialog(
        title = i18n$t("station_rel_titre"),
        shiny::selectInput(ns("station_config"), i18n$t("station_rel_config"),
                           choices = pre$configs, selected = pre$config),
        shiny::uiOutput(ns("station_apercu")),
        footer = htmltools::tagList(
          shiny::modalButton(i18n$t("cancel")),
          shiny::actionButton(ns("station_lancer"), i18n$t("station_rel_lancer"),
                              class = "btn-primary")),
        easyClose = TRUE))
    })

    # Ce que le calcul va faire, pour la configuration choisie : jamais en silence.
    output$station_apercu <- shiny::renderUI({
      pid <- app_state$project_id
      pp <- if (is.null(pid)) NULL else get_project_path(pid)
      cfg <- input$station_config
      if (is.null(pp) || is.null(cfg)) return(NULL)
      pre <- station_relance_prerequis(i18n, pp, pid, cfg)
      htmltools::tagList(
        htmltools::tags$ul(
          class = "small",
          htmltools::tags$li(sprintf(i18n$t("station_rel_l_depot"), pre$depot %||% "?")),
          htmltools::tags$li(sprintf(i18n$t("station_rel_l_config"), pre$config %||% cfg)),
          htmltools::tags$li(sprintf(i18n$t("station_rel_l_ser"), if (is.na(pre$ser %||% NA)) "?" else pre$ser)),
          htmltools::tags$li(sprintf(i18n$t("station_rel_l_store"), pre$store %||% "_targets"))),
        htmltools::tags$p(i18n$t("station_rel_confirm")),
        htmltools::tags$p(class = "small text-muted", i18n$t("station_rel_fermer")),
        if (length(pre$avertissements)) htmltools::tags$ul(
          class = "small text-muted", lapply(pre$avertissements, htmltools::tags$li)),
        if (!pre$ok) htmltools::tags$ul(
          class = "small text-danger", lapply(pre$raisons, htmltools::tags$li)))
    })

    shiny::observeEvent(input$station_lancer, {
      shiny::removeModal()
      if (deny_if_readonly(app_state)) return()
      pid <- app_state$project_id
      tryCatch({
        station_relance_lancer(pid, i18n, config = input$station_config)
        shiny::showNotification(i18n$t("station_rel_lance"), type = "message")
      }, error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error", duration = 15)
      })
      station_tic(station_tic() + 1L)
      app_state$station_maj <- (app_state$station_maj %||% 0L) + 1L
    })

    shiny::observeEvent(input$station_arreter, {
      pid <- app_state$project_id
      if (is.null(pid)) return()
      station_relance_annuler(pid)
      shiny::showNotification(i18n$t("station_rel_annule"), type = "message")
      station_tic(station_tic() + 1L)
      app_state$station_maj <- (app_state$station_maj %||% 0L) + 1L
    })

    # Suivi de la fin du calcul : import du livrable produit (ou message d'echec).
    shiny::observe({
      station_tic()
      pid <- app_state$project_id
      if (is.null(pid)) return()
      # Ne tourne (toutes les 3 s) que pendant un calcul de station de ce projet.
      if (.station_suivi(pid)) shiny::invalidateLater(3000)
      fin <- station_relance_finaliser(pid, i18n)
      if (is.null(fin)) return()
      if (identical(fin$statut, "termine")) {
        station_res(fin$res)
        shiny::showNotification(i18n$t("station_rel_fini"), type = "message")
        if (!is.null(fin$res$ancien)) {
          shiny::showNotification(i18n$t("station_import_ancien"), type = "message")
        }
      } else {
        shiny::showNotification(sprintf(i18n$t("station_rel_echec"), fin$message),
                                type = "error", duration = 20)
      }
      station_tic(station_tic() + 1L)
      app_state$station_maj <- (app_state$station_maj %||% 0L) + 1L
    })

    output$station_mentions <- shiny::renderUI({
      res <- station_res()
      if (is.null(res)) return(NULL)
      pid <- app_state$project_id
      pp <- if (is.null(pid)) NULL else get_project_path(pid)
      cmp <- if (is.null(pp)) NULL else tryCatch(comparer_livrables_station(pp), error = function(e) NULL)
      htmltools::tagList(
        station_bandeau_projet(pid, i18n),
        htmltools::tags$ul(
          class = "small mt-2 mb-0",
          lapply(station_mentions(res, i18n), htmltools::tags$li)
        ),
        if (!is.null(cmp)) station_comparaison_ui(cmp, i18n)
      )
    })

    # ========================================
    # Return Values
    # ========================================

    list(
      current_project = shiny::reactive(rv$current_project),
      project_created = shiny::reactive(rv$editing_project_id)
    )
  })
}
