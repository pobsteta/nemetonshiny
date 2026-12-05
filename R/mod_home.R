#' Home Module for nemetonApp
#'
#' @description
#' Main home/selection page module that integrates:
#' - Recent projects list
#' - Commune search
#' - Map with parcel selection
#' - Project creation form
#'
#' @name mod_home
#' @keywords internal
NULL


#' Home Module UI
#'
#' @param id Character. Module namespace ID.
#'
#' @return Shiny UI elements.
#'
#' @noRd
mod_home_ui <- function(id) {
  ns <- shiny::NS(id)

  # Get translations
  opts <- get_app_options()
  lang <- opts$language %||% "fr"
  i18n <- get_i18n(lang)

  bslib::layout_sidebar(
    fillable = TRUE,

    # ========================================
    # Sidebar: Search + Project Form
    # ========================================
    sidebar = bslib::sidebar(
      id = ns("sidebar"),
      width = 350,
      open = TRUE,

      # Recent Projects Section (collapsible)
      htmltools::tags$div(
        id = ns("recent_projects_section"),
        class = "card mb-3",
        htmltools::tags$div(
          class = "card-header bg-secondary text-white py-2",
          style = "cursor: pointer;",
          `data-bs-toggle` = "collapse",
          `data-bs-target` = paste0("#", ns("recent_collapse")),
          `aria-expanded` = "true",
          `aria-controls` = ns("recent_collapse"),
          htmltools::div(
            class = "d-flex align-items-center justify-content-between",
            htmltools::div(
              class = "d-flex align-items-center",
              bsicons::bs_icon("clock-history", class = "me-2"),
              i18n$t("recent_projects")
            ),
            bsicons::bs_icon("chevron-down", class = "collapse-icon")
          )
        ),
        htmltools::tags$div(
          id = ns("recent_collapse"),
          class = "collapse show",
          htmltools::tags$div(
            class = "card-body p-2",
            shiny::uiOutput(ns("recent_projects_list"))
          )
        )
      ),

      # Search Section (collapsible)
      # `search_card` porte la CARTE ENTIERE (en-tete + corps). C'est l'ancre
      # du tour guide : ancre sur `search_collapse` (le corps seul), le cadre
      # laissait le titre " Rechercher une commune... " sous le voile sombre.
      htmltools::tags$div(
        id = ns("search_card"),
        class = "card mb-3",
        htmltools::tags$div(
          class = "card-header bg-primary text-white py-2",
          style = "cursor: pointer;",
          `data-bs-toggle` = "collapse",
          `data-bs-target` = paste0("#", ns("search_collapse")),
          `aria-expanded` = "true",
          `aria-controls` = ns("search_collapse"),
          htmltools::div(
            class = "d-flex align-items-center justify-content-between",
            htmltools::div(
              class = "d-flex align-items-center",
              bsicons::bs_icon("search", class = "me-2"),
              i18n$t("search_commune")
            ),
            bsicons::bs_icon("chevron-down", class = "collapse-icon")
          )
        ),
        htmltools::tags$div(
          id = ns("search_collapse"),
          class = "collapse show",
          htmltools::tags$div(
            class = "card-body",
            mod_search_ui(ns("search"))
          )
        )
      ),

      htmltools::hr(class = "my-3"),

      # Project Form Section (shown after parcel selection)
      htmltools::div(
        id = ns("project_form_section"),
        mod_project_ui(ns("project"))
      ),

      htmltools::hr(class = "my-3"),

      # Progress Module (shown during computation)
      mod_progress_ui(ns("progress")),

      # Bloc " Tableau des actions " : il REGROUPE desormais les actions de
      # projet (" Voir les resultats ", " Reessayer ", " Lancer le calcul ")
      # et le lancement enchaine. Elles flottaient au-dessus du bloc alors
      # qu'elles relevent de la meme famille de geste - un bloc qui s'appelle
      # " Tableau des actions " et qui n'en contient qu'une seule ne tenait
      # pas sa promesse. L'id `compute_section` est conserve tel quel - rien ne
      # le cible aujourd'hui (verifie : aucune occurrence en R ni en JS), mais
      # le changer serait un remaniement gratuit dans un commit qui deplace.
      mod_pipeline_ui(
        ns("pipeline"),
        actions_ui = htmltools::div(
          id = ns("compute_section"),
          shiny::uiOutput(ns("compute_button_ui"))
        )
      ),

      # Carte UGF actions (map-based + global actions)
      # Visible uniquement dans le sous-onglet " Carte UGF " : ces actions
      # portent sur la carte des UGF, elles n'ont pas de sens ailleurs. Le
      # separateur est DANS le conditionalPanel, sinon il resterait seul en bas
      # de la sidebar sur l'onglet " Carte cadastrale ".
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'tenements'", ns("main_tabs")),
        htmltools::hr(class = "my-3"),
        htmltools::tags$div(
          id = ns("ug_map_actions_section"),
          class = "card mb-3",
          htmltools::tags$div(
            class = "card-header bg-success text-white py-2",
            style = "cursor: pointer;",
            `data-bs-toggle` = "collapse",
            `data-bs-target` = paste0("#", ns("ug_map_actions_collapse")),
            `aria-expanded` = "false",
            `aria-controls` = ns("ug_map_actions_collapse"),
            htmltools::div(
              class = "d-flex align-items-center justify-content-between",
              htmltools::div(
                class = "d-flex align-items-center",
                bsicons::bs_icon("diagram-3", class = "me-2"),
                i18n$t("ug_sidebar_title")
              ),
              bsicons::bs_icon("chevron-down", class = "collapse-icon")
            )
          ),
          htmltools::tags$div(
            id = ns("ug_map_actions_collapse"),
            class = "collapse",
            htmltools::tags$div(
              class = "card-body p-2",
              mod_ug_map_actions_bar("ug")
            )
          )
        )
      ),

      # Tableau UGF actions (table-based actions: merge, split, rename, groupe)
      # Visible uniquement dans le sous-onglet " Tableau UGF ", pour la meme
      # raison que le bloc ci-dessus.
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'table_ug'", ns("main_tabs")),
        htmltools::hr(class = "my-3"),
        htmltools::tags$div(
          id = ns("ug_table_actions_section"),
          class = "card mb-3",
          htmltools::tags$div(
            class = "card-header bg-info text-white py-2",
            style = "cursor: pointer;",
            `data-bs-toggle` = "collapse",
            `data-bs-target` = paste0("#", ns("ug_table_actions_collapse")),
            `aria-expanded` = "false",
            `aria-controls` = ns("ug_table_actions_collapse"),
            htmltools::div(
              class = "d-flex align-items-center justify-content-between",
              htmltools::div(
                class = "d-flex align-items-center",
                bsicons::bs_icon("table", class = "me-2"),
                i18n$t("ug_table_sidebar_title")
              ),
              bsicons::bs_icon("chevron-down", class = "collapse-icon")
            )
          ),
          htmltools::tags$div(
            id = ns("ug_table_actions_collapse"),
            class = "collapse",
            htmltools::tags$div(
              class = "card-body p-2",
              mod_ug_table_actions_bar("ug")
            )
          )
        )
      )
    ),

    # ========================================
    # Main: Tabbed maps + UG table
    # ========================================
    bslib::navset_card_tab(
      id = ns("main_tabs"),
      bslib::nav_panel(
        title = i18n$t("tab_carte_cadastrale"),
        icon = bsicons::bs_icon("geo-alt"),
        value = "cadastral",
        mod_map_ui(ns("map"))
      ),
      bslib::nav_panel(
        title = i18n$t("tab_carte_tenements"),
        icon = bsicons::bs_icon("diagram-3"),
        value = "tenements",
        mod_ug_map_panel("ug")
      ),
      bslib::nav_panel(
        title = i18n$t("tab_tableau_ug"),
        icon = bsicons::bs_icon("table"),
        value = "table_ug",
        mod_ug_table_panel("ug")
      )
    )
  )
}


#' Home Module Server
#'
#' @param id Character. Module namespace ID.
#' @param app_state Reactive values. Application state.
#'
#' @return List with reactive values for project and selection state.
#'
#' @noRd
mod_home_server <- function(id, app_state) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Get translations
    opts <- get_app_options()
    lang <- opts$language %||% "fr"
    i18n <- get_i18n(lang)

    # ========================================
    # Recent Projects
    # ========================================

    output$recent_projects_list <- shiny::renderUI({
      # Refresh when requested or when active project changes
      app_state$refresh_projects
      current_id <- app_state$project_id

      projects <- list_recent_projects(limit = 50)

      if (nrow(projects) == 0) {
        return(htmltools::div(
          class = "text-muted small fst-italic",
          i18n$t("no_recent_projects")
        ))
      }

      # Create project cards
      project_items <- lapply(seq_len(nrow(projects)), function(i) {
        proj <- projects[i, ]

        # Check if this is the currently loaded project
        is_active <- !is.null(current_id) && identical(proj$id, current_id)

        # Determine status badge color
        status_class <- switch(
          proj$status,
          "completed" = "bg-success",
          "computing" = "bg-warning",
          "downloading" = "bg-info",
          "error" = "bg-danger",
          "bg-secondary"
        )

        # Corrupted project styling
        card_class <- if (proj$is_corrupted) {
          "border-danger"
        } else if (is_active) {
          "border-primary bg-light"
        } else {
          "border-light"
        }

        icon <- if (proj$is_corrupted) {
          bsicons::bs_icon("exclamation-triangle", class = "text-danger me-1")
        } else if (is_active) {
          bsicons::bs_icon("folder-fill", class = "text-primary me-1")
        } else {
          bsicons::bs_icon("folder", class = "text-muted me-1")
        }

        # Disable click on active project
        onclick_handler <- if (is_active) {
          NULL
        } else if (proj$is_corrupted) {
          sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'});",
                  ns("delete_corrupted"), proj$id)
        } else {
          sprintf(
            "Shiny.setInputValue('%s', '%s', {priority: 'event'});",
            ns("load_project"), proj$id
          )
        }

        cursor_class <- if (is_active) "project-card-active" else "cursor-pointer project-card"

        htmltools::div(
          class = paste("card mb-2", cursor_class, card_class),
          id = ns(paste0("project_", proj$id)),
          `data-project-id` = proj$id,
          `data-corrupted` = tolower(as.character(proj$is_corrupted)),
          style = if (is_active) "opacity: 0.7; pointer-events: none;" else NULL,
          onclick = onclick_handler,

          htmltools::div(
            class = "card-body py-2 px-3",
            htmltools::div(
              class = "d-flex justify-content-between align-items-start",
              htmltools::div(
                htmltools::div(
                  class = "fw-semibold small",
                  icon,
                  proj$name
                ),
                htmltools::div(
                  class = "text-muted smaller",
                  sprintf("%d %s", proj$parcels_count,
                    if (proj$parcels_count <= 1) i18n$t("parcel") else i18n$t("parcels"))
                )
              ),
              if (is_active) {
                htmltools::span(
                  class = "badge bg-primary smaller",
                  i18n$t("active") %||% "Actif"
                )
              } else {
                htmltools::span(
                  class = paste("badge", status_class, "smaller"),
                  if (isTRUE(proj$is_ancien)) i18n$t("projet_ancien_format")
                  else if (proj$is_corrupted) i18n$t("corrupted")
                  else i18n$t(paste0("status_", proj$status))
                )
              }
            )
          )
        )
      })

      htmltools::div(
        style = "max-height: 240px; overflow-y: auto;",
        project_items
      )
    })

    # ========================================
    # Load Project Handler
    # ========================================

    shiny::observe({
      project_id <- input$load_project
      shiny::req(project_id)

      # PERF - horloge du chemin critique " clic projet recent -> UGFs ".
      # Active uniquement si NEMETON_PERF_TRACE est vrai (cf. service_project.R).
      .t_click0 <- Sys.time()

      # Skip if this project is already loaded
      if (!is.null(app_state$project_id) && identical(app_state$project_id, project_id)) {
        return()
      }

      # Immediate feedback: show loading notification (removed later
      # in the flow once the project is fully loaded and rendered).
      shiny::showNotification(
        htmltools::tagList(
          shiny::icon("spinner", class = "fa-spin me-2"),
          sprintf("%s...", i18n$t("project_loading"))
        ),
        type = "message",
        duration = NULL,
        id = "project_loading_notif",
        session = session
      )

      # Load the project from disk (sync PostGIS si configure).
      # `build_indicators_sf = FALSE` defers the heavy per-UGF
      # ug_build_sf() geometry build off the critical path - it's
      # re-attached via later() once the map has rendered (see below).
      project <- load_project(project_id, build_indicators_sf = FALSE)
      shiny::req(project)

      # Spec 011 - hydrate `metadata$monitoring_zone_id` from the
      # monitoring DB (`monitoring_zone.project_uuid` column, added in
      # nemeton 0.44.0) when the metadata.json doesn't carry it. Covers
      # pre-spec-011 zones (registered before this binding existed) and
      # any project copy / metadata loss scenario. No-op when the
      # metadata is already populated or the DB is not connected.
      #
      # PERF - only OPEN the (synchronous) monitoring-DB connection when
      # hydration could actually do something: i.e. the id is missing.
      # For any project saved after spec 011 the id is already in
      # metadata.json, so we skip the connect + schema-migration
      # round-trip that was previously paid on every load and could
      # freeze the UI for seconds on a slow/unreachable Postgres host.
      if (!.has_monitoring_zone_id(project)) {
        project <- tryCatch({
          .t_hydr0 <- Sys.time()
          con <- get_monitoring_db_connection(project = project,
                                              read_only = TRUE)
          on.exit(close_monitoring_db_connection(con), add = TRUE)
          .res_hydr <- hydrate_monitoring_zone_id(project, con)
          if (.perf_trace_on()) {
            .dt <- as.numeric(difftime(Sys.time(), .t_hydr0, units = "secs")) * 1000
            cli::cli_inform("\u23f1 [perf] hydrate_monitoring_zone_id (DB): {sprintf('%.0f', .dt)} ms")
          }
          .res_hydr
        }, error = function(e) {
          cli::cli_warn("monitoring_zone_id hydration skipped: {conditionMessage(e)}")
          project
        })
      }

      # Notification sync PostGIS au chargement.
      # Persistante (duration = NULL) avec un id stable : elle reste
      # affich\u00e9e en bas \u00e0 droite jusqu'\u00e0 ce que la carte prenne le relais
      # (apparition de l'overlay \u00ab Affichage des parcelles\u2026 \u00bb), moment o\u00f9
      # mod_map.R la retire via removeNotification("db_sync_notif").
      # Sans cela, l'ancien duration = 5 pouvait la faire dispara\u00eetre AVANT
      # que l'overlay n'apparaisse, laissant un trou de feedback. Un filet
      # de s\u00e9curit\u00e9 later() la retire apr\u00e8s 12 s si l'overlay ne s'affiche
      # jamais (projet sans parcelles, chemin d'erreur).
      if (is_db_configured() && isTRUE(project$metadata$indicators_computed)) {
        db_target <- db_target_label()
        db_msg <- sprintf(i18n$t("projet_synchro_postgis_fmt"), db_target)
        shiny::showNotification(
          htmltools::tagList(shiny::icon("database", class = "me-1"), db_msg),
          type = "message", duration = NULL, id = "db_sync_notif",
          session = session
        )
        if (requireNamespace("later", quietly = TRUE)) {
          .later_sur(
            function() shiny::removeNotification("db_sync_notif", session = session),
            delay = 12
          )
        }
      }

      # Update app state with loaded project
      app_state$current_project <- project
      app_state$project_id <- project$id
      app_state$project_status <- project$metadata$status %||% "draft"

      if (.perf_trace_on()) {
        .dt_sync <- as.numeric(difftime(Sys.time(), .t_click0, units = "secs")) * 1000
        cli::cli_inform(c("i" = "\u23f1 [perf] CLIC \u2192 app_state pret (portion synchrone bloquante): {sprintf('%.0f', .dt_sync)} ms"))
      }

      # PERF - defer the UGF geometry build (ug_build_sf, 0.5-3 s for
      # many UGFs) until AFTER the parcels have a chance to render. It
      # produces `indicators_sf`, consumed only by the Synthesis /
      # Family / Sampling / Monitoring tabs (none active at load time),
      # so building it inline only delayed the map. We re-attach it on
      # the next event loop and re-assign current_project so those
      # (inactive, suspended) reactives pick it up when their tab opens.
      if (requireNamespace("later", quietly = TRUE)) {
        .deferred_ind_id <- project$id
        .later_sur(function() {
          # The session may have been destroyed before this deferred
          # callback fires - typically a project load that triggers a
          # restore via `session$reload()`. Reading/writing `app_state`
          # then throws "Can't access reactive ...; module session has been
          # destroyed", even inside withReactiveDomain(). Bail out FIRST.
          if (isTRUE(tryCatch(session$isClosed(), error = function(e) TRUE))) {
            return()
          }
          # A later() callback runs OUTSIDE any reactive consumer, so
          # reading/writing `app_state` here would raise "Can't access
          # reactive value outside of reactive consumer". Re-enter the
          # session's reactive domain and isolate() so the read of
          # project_id/current_project and the write back are legal and
          # the downstream (suspended) reactives flush in this session.
          shiny::withReactiveDomain(session, shiny::isolate({
            cur <- app_state$current_project
            # Attach only if still the same project and not already done.
            if (identical(app_state$project_id, .deferred_ind_id) &&
                !is.null(cur) && is.null(cur$indicators_sf)) {
              .t_att0 <- Sys.time()
              app_state$current_project <- attach_indicators_sf(cur)
              if (.perf_trace_on()) {
                .dt_att <- as.numeric(difftime(Sys.time(), .t_att0, units = "secs")) * 1000
                cli::cli_inform("\u23f1 [perf] attach_indicators_sf (defere): {sprintf('%.0f', .dt_att)} ms")
              }
            }
          }))
        }, delay = 0.1)
      } else {
        app_state$current_project <- attach_indicators_sf(project)
      }

      # Extract commune code from parcels if available
      if (!is.null(project$parcels) && nrow(project$parcels) > 0 &&
          "code_insee" %in% names(project$parcels)) {
        commune_code <- unique(project$parcels$code_insee)[1]

        # Guard against NA/empty commune code (corrupted project data)
        if (!is.na(commune_code) && nzchar(commune_code)) {
          # Extract department from commune code (first 2 or 3 chars)
          dept_code <- if (grepl("^97", commune_code)) {
            substr(commune_code, 1, 3)  # DOM-TOM
          } else {
            substr(commune_code, 1, 2)
          }

          # Flag for other modules to detect restore-in-progress
          # Cleared by mod_search.R's restore_task result handler
          app_state$restore_in_progress <- TRUE

          # NOTE: Do NOT set app_state$clear_map_selection here.
          # It runs in the same expression as parcels_data() and
          # restore_project, so all downstream observers fire in
          # the same flush in non-deterministic order. If the
          # clear_map_selection observer fires AFTER the combined
          # observer restores selection, it wipes rv$selected_ids.
          # The combined observer already calls clearGroup("selection")
          # every time it re-renders, so cleanup is handled there.

          # Set parcels directly from stored project data - no API call needed.
          # This makes parcels() available immediately for mod_map.R's restore
          # observer, avoiding the slow async chain (restore_task -> commune_task
          # -> parcels_task) which could get stuck or take several seconds.
          parcels_data(project$parcels)

          # Signal to restore location and parcels. `geometry` carries the
          # commune boundary cached at save time (NULL for legacy projects):
          # when present, mod_search injects it synchronously so the map
          # renders immediately instead of waiting for the async refetch
          # (worker spawn + nemeton load + 2 calls to geo.api.gouv.fr).
          app_state$restore_project <- list(
            commune_code = commune_code,
            department_code = dept_code,
            parcels = project$parcels,
            geometry = project$commune_geometry,
            selected_ids = project$parcels$id,  # All saved parcels were selected
            timestamp = Sys.time()  # Force reactivity
          )
        } else {
          cli::cli_warn("Project {project$id}: invalid commune code in parcels")
          # No restore -> the map overlay never appears, so retire the
          # persistent DB notification here rather than waiting for the
          # 12 s safety fallback.
          shiny::removeNotification("db_sync_notif", session = session)
          session$sendCustomMessage("showMapLoading", list(
            loadingId = ns("map-map_loading_overlay"),
            show = FALSE
          ))
        }
      }

      # Replace loading notification with success
      shiny::showNotification(
        htmltools::tagList(
          shiny::icon("check-circle", class = "me-2"),
          sprintf("%s: %s", i18n$t("project_loaded"),
                  project$metadata$name %||% project$id)
        ),
        type = "message",
        duration = 5,
        id = "project_loading_notif",
        session = session
      )

      # If project has indicators, stay on Selection tab so the user
      # can see parcels on the map first. The "Voir les resultats" button
      # lets them navigate to Synthesis when ready.
    }) |> shiny::bindEvent(input$load_project)

    # ========================================
    # Delete Corrupted Project Handler
    # ========================================

    shiny::observe({
      project_id <- input$delete_corrupted
      shiny::req(project_id)

      # Projet anterieur a la 1.0.0 (pas repris) ou vraiment corrompu : meme
      # geste, la suppression, mais pas le meme message.
      ancien <- isTRUE(tryCatch(check_project_health(project_id)$ancien,
                                error = function(e) FALSE))

      # Show confirmation modal
      shiny::showModal(shiny::modalDialog(
        title = htmltools::div(
          class = "text-danger",
          bsicons::bs_icon("exclamation-triangle", class = "me-2"),
          i18n$t(if (ancien) "projet_ancien_titre" else "delete_corrupted_project")
        ),
        htmltools::p(i18n$t(if (ancien) "projet_ancien_confirm" else "delete_corrupted_confirm")),
        footer = htmltools::tagList(
          shiny::modalButton(i18n$t("cancel")),
          shiny::actionButton(
            ns("confirm_delete"),
            i18n$t("delete"),
            class = "btn-danger",
            `data-project-id` = project_id
          )
        )
      ))
    }) |> shiny::bindEvent(input$delete_corrupted)

    shiny::observe({
      # Get project ID from button attribute
      project_id <- input$delete_corrupted

      # L'identifiant vient du navigateur : ne supprimer que s'il designe un
      # projet existant ET reellement corrompu - ce bouton ne sert qu'a ca -,
      # et jamais depuis une session en lecture seule.
      if (deny_if_readonly(app_state, i18n)) return()
      if (is.null(get_project_path(project_id)) ||
          isTRUE(check_project_health(project_id)$valid)) {
        shiny::removeModal()
        return()
      }

      if (delete_project(project_id)) {
        shiny::removeModal()
        shiny::showNotification(
          i18n$t("project_deleted"),
          type = "message"
        )

        # Refresh project list
        app_state$refresh_projects <- Sys.time()
      }
    }) |> shiny::bindEvent(input$confirm_delete)

    # ========================================
    # Search Module
    # ========================================

    search_result <- mod_search_server("search", app_state)

    # Orchestrateur du lancement enchaine. Il ne lance aucun moteur lui-meme :
    # il poste `app_state$pipeline_request` et attend `app_state$pipeline_answer`
    # (cf. service_pipeline.R).
    mod_pipeline_server("pipeline", app_state)

    # ========================================
    # Cadastre Parcels
    # ========================================

    # Provenance of the app code for every future worker spawned by this
    # module's ExtendedTasks (parcels_task, compute_task). A worker is a
    # fresh R process : we reproduce the SAME package the main session
    # runs. Only treat it as a *dev* checkout when nemetonshiny was
    # genuinely load_all()'d (`is_dev_package()`), NOT merely because
    # getwd() sits inside a package source tree - otherwise an installed-
    # package user launched from a (possibly stale) clone would make the
    # worker load_all() that clone, running different/older code than the
    # main session (cf. v0.50.1 worker-bootstrap fix).
    .dev_pkg_path <- tryCatch(
      if (isTRUE(pkgload::is_dev_package("nemetonshiny")))
        find.package("nemetonshiny")
      else NULL,
      error = function(e) NULL
    )

    # ExtendedTask for parcel loading (non-blocking)
    parcels_task <- shiny::ExtendedTask$new(function(commune, commune_geom) {
      if (requireNamespace("future", quietly = TRUE)) {
        plan_classes <- class(future::plan())
        is_parallel <- any(c("multisession", "multicore", "cluster") %in% plan_classes)
        if (!is_parallel) .ensure_async_plan()
      }
      promises::future_promise({
        # spec 008 sect.4 - le worker est PERSISTANT : lui rendre sa memoire.
        on.exit(utils::getFromNamespace(".release_worker_memory", "nemetonshiny")(), add = TRUE)
        if (!is.null(.dev_pkg_path) && requireNamespace("pkgload", quietly = TRUE)) {
          pkgload::load_all(.dev_pkg_path, quiet = TRUE)
        } else {
          loadNamespace("nemetonshiny")
        }
        get_cadastral_parcels(commune, commune_geom)
      }, seed = TRUE)
    })

    # Hold parcel data in a reactiveVal (updated by task result observer)
    parcels_data <- shiny::reactiveVal(NULL)

    # Invoke parcels task when commune is selected
    shiny::observeEvent(search_result$selected_commune(), {
      commune <- search_result$selected_commune()
      if (is.null(commune) || commune == "") {
        # A transient "" blip (selectize emits it while its choices are
        # swapped during restore) must NOT drop a loaded project's parcels.
        if (!is.null(app_state$current_project)) return()
        parcels_data(NULL)
        return()
      }

      # During project restore, parcels are set directly - skip API call
      if (isTRUE(app_state$restore_in_progress)) return()

      # Re-selecting the loaded project's OWN commune (restore re-populates the
      # dropdown with the full department list, re-emitting the same value)
      # must not replace its parcels with the full commune cadastre.
      if (identical(commune, loaded_project_commune())) return()

      commune_geom <- search_result$commune_geometry()
      shiny::req(commune_geom)

      # Clear stale parcels while loading new ones.
      # Also clear the transitioning flag so the combined observer in mod_map
      # can render once fresh parcels arrive.
      parcels_data(NULL)
      app_state$commune_transitioning <- FALSE
      parcels_task$invoke(commune, commune_geom)
    }, ignoreInit = TRUE)

    # Handle parcels task result
    # Use observe() + tryCatch for proper ExtendedTask error handling.
    # observeEvent(result()) silently swallows task errors because result()
    # re-raises the error in the event expression, preventing the handler
    # from ever executing.
    shiny::observe({
      result <- tryCatch(
        parcels_task$result(),
        error = function(e) {
          if (inherits(e, "shiny.silent.error")) stop(e)
          shiny::showNotification(
            sprintf("%s: %s", i18n$t("error_loading_parcels"), e$message),
            type = "error"
          )
          NULL
        }
      )
      parcels_data(result)
      is_restoring <- isTRUE(shiny::isolate(app_state$restore_in_progress))
      if (!is.null(result) && nrow(result) > 0 && !is_restoring) {
        shiny::showNotification(
          sprintf("%d %s", nrow(result), i18n$t("parcels_loaded")),
          type = "message",
          duration = 3
        )
      }
    })

    # Un AUTRE module peut charger un projet - l'import CSV vit dans mod_ug - et
    # il annonce le changement par `restore_project`, le signal prevu pour cela.
    # Mais les parcelles de la Selection sont une reactive LOCALE a mod_home :
    # personne d'autre ne peut la poser. Sans ce relais, le signal partait, la
    # carte et la recherche de commune suivaient, et les sous-onglets qui lisent
    # `parcels()` continuaient d'afficher le projet PRECEDENT.
    #
    # Le chemin d'ouverture nominal (mod_home lui-meme) pose deja les deux a la
    # suite ; ce relais le rejoue pour lui sans effet, et le rattrape pour les
    # autres.
    shiny::observeEvent(app_state$restore_project, {
      r <- app_state$restore_project
      p <- r$parcels
      if (inherits(p, "sf") && nrow(p) > 0L) parcels_data(p)
    }, ignoreInit = TRUE, ignoreNULL = TRUE)

    # Parcels reactive (consumed by mod_map_server)
    parcels <- shiny::reactive(parcels_data())

    # ========================================
    # Map Module
    # ========================================

    map_result <- mod_map_server(
      "map",
      app_state = app_state,
      commune_geometry = search_result$commune_geometry,
      parcels = parcels,
      # Le sous-onglet actif, pour que la carte se redonne ses dimensions et
      # recadre en revenant. `navset_card_tab` masque les panneaux en
      # `display: none` : la carte y perd ses dimensions, et rien ne les lui
      # rendait (`input$main_tabs` n'etait observe nulle part).
      active_tab = shiny::reactive(input$main_tabs)
    )

    # ========================================
    # Project Module
    # ========================================

    project_result <- mod_project_server(
      "project",
      app_state = app_state,
      selected_parcels = map_result$selected_parcels,
      commune_geometry = search_result$commune_geometry
    )

    # ========================================
    # Compute Button
    # ========================================

    output$compute_button_ui <- shiny::renderUI({
      project <- app_state$current_project
      if (is.null(project)) return(NULL)

      # Hide the button only while THIS project's computation is running -
      # PAS quand un AUTRE projet calcule en arriere-plan. `computing_project_id()`
      # est un id unique (un seul calcul a la fois) : sans le test d'egalite,
      # lancer un calcul sur le projet B masquait le bouton du projet A
      # recharge (bouton " calcul " disparu).
      if (identical(computing_project_id(), project$id)) return(NULL)

      # Check project status
      status <- project$metadata$status %||% "draft"

      # Show the start button for draft/error AND for a STALE transient
      # status. "computing"/"downloading"/"pending" persisted on disk mean a
      # run that was interrupted (app restart/crash between the "computing"
      # write in service_compute and the "completed"/"error" write): the
      # worker is gone, the resume observer already declined to reconnect
      # (stale progress file > 120 s), and computing_project_id() is NULL so
      # the live-computation guard above did NOT fire. Without treating these
      # as restartable, the compute button vanished for such projects (they
      # fell through to `else NULL`) with no way to relaunch - cf. Reconfort
      # bloque en "computing". A genuinely live run is already short-circuited
      # at the identical(computing_project_id(), project$id) guard above.
      if (status %in% c("draft", "error", "computing", "downloading", "pending")) {
        htmltools::div(
          htmltools::div(
            class = "d-grid",
            shiny::actionButton(
              ns("start_compute"),
              label = i18n$t("compute_button"),
              class = "btn-primary w-100",
              icon = bsicons::bs_icon("cpu")
            )
          )
        )
      } else if (status == "completed") {
        htmltools::div(
          htmltools::div(
            class = "d-grid mb-2",
            shiny::actionButton(
              ns("view_results"),
              label = i18n$t("view_results"),
              class = "btn-success w-100",
              icon = bsicons::bs_icon("bar-chart")
            )
          ),
          htmltools::div(
            class = "d-grid",
            shiny::actionButton(
              ns("recompute"),
              label = i18n$t("retry"),
              class = "btn-outline-secondary btn-sm w-100",
              icon = bsicons::bs_icon("arrow-repeat")
            )
          )
        )
      } else {
        NULL
      }
    })

    # ========================================
    # Progress Module (ExtendedTask for async computation)
    # ========================================

    # Computation state (reactive)
    compute_state <- shiny::reactiveVal(NULL)

    # Track active computation project
    computing_project_id <- shiny::reactiveVal(NULL)

    # Progress module server
    progress_result <- mod_progress_server(
      "progress",
      compute_state = compute_state,
      app_state = app_state
    )

    # ========================================
    # Reset state when commune or department changes
    # ========================================

    # Helper to clear all project/computation state
    # Commune INSEE code of the currently-loaded project, derived from its
    # parcels (single source of truth - correct for both restored and freshly
    # created projects, no separate state to keep in sync). Used by the
    # selected_commune observers to distinguish a genuine commune switch from
    # a restore artifact (blank "" blip / re-selection of the same commune).
    loaded_project_commune <- function() {
      proj <- app_state$current_project
      if (is.null(proj) || is.null(proj$parcels) ||
          !"code_insee" %in% names(proj$parcels)) {
        return(NULL)
      }
      cc <- unique(proj$parcels$code_insee)
      cc <- cc[!is.na(cc) & nzchar(cc)]
      if (length(cc)) as.character(cc[1]) else NULL
    }

    # Etat de CALCUL seul - sans toucher au projet courant. Extrait de
    # `reset_project_state()` parce qu'un remplacement de projet (import CSV) a
    # besoin de cette moitie-la et surtout PAS de l'autre : le nouveau projet
    # vient d'etre pose dans `app_state`, l'effacer le detruirait.
    reset_computation_state <- function() {
      # Reset computation state (setting computing_project_id to NULL
      # also stops the later::later polling loop)
      compute_state(NULL)
      computing_project_id(NULL)
      poll_last_key <<- ""
      progress_result$reset_tracking()

      # Stop elapsed timer and computing mode
      session$sendCustomMessage("stopElapsedTimer", list())
      session$sendCustomMessage("setComputingMode", list(active = FALSE))

      # Hide all progress/completion/error cards
      session$sendCustomMessage("hideElement", list(
        id = ns("progress-progress_card_wrapper")
      ))
      session$sendCustomMessage("hideElement", list(
        id = ns("progress-complete_card_wrapper")
      ))
      session$sendCustomMessage("hideElement", list(
        id = ns("progress-error_card_wrapper")
      ))

      # Clear map selection
      app_state$clear_map_selection <- Sys.time()
    }

    reset_project_state <- function() {
      # Clear current project
      app_state$current_project <- NULL
      app_state$project_id <- NULL

      # Clear all comments (synthesis + families)
      app_state$family_comments <- list()
      app_state$clear_all_comments <- Sys.time()

      reset_computation_state()
    }

    # Un projet en remplace un autre (import CSV) : le calcul, le minuteur et
    # les cartes de progression parlaient du projet detruit. Le projet courant,
    # lui, est deja le NOUVEAU - d'ou `reset_computation_state()` et non
    # `reset_project_state()`.
    shiny::observeEvent(app_state$project_replaced, {
      reset_computation_state()
    }, ignoreInit = TRUE, ignoreNULL = TRUE)

    # When the user selects a different commune, reset project state.
    # No need for a department_changed observer: when the department
    # changes, the commune dropdown is cleared asynchronously, which
    # triggers this observer. This avoids touching the map prematurely
    # on department selection (the map stays unchanged until the commune
    # dropdown is actually updated).
    shiny::observeEvent(search_result$selected_commune(), {
      if (isTRUE(app_state$restore_in_progress)) return()
      commune <- search_result$selected_commune()
      # Only a genuine switch to a DIFFERENT commune tears down the current
      # project. Ignore a blank "" blip and a re-selection of the project's
      # own commune - both occur during restore, independently of the
      # (racy) restore flags - so the loaded project is never wiped.
      if (is.null(commune) || !nzchar(commune)) return()
      if (identical(commune, loaded_project_commune())) return()
      reset_project_state()
    }, ignoreInit = TRUE)

    # Create ExtendedTask for async computation
    # Uses future_promise() to run in a separate R process via future::multisession
    # This prevents blocking the Shiny main loop during computation
    #
    # The future worker is a fresh R process that does not have the app
    # code loaded - it is reloaded with the same provenance as the main
    # session via the shared `.dev_pkg_path` defined above (Cadastre
    # Parcels section).
    compute_task <- shiny::ExtendedTask$new(function(project_id, app_opts, recalculer = FALSE) {
      # Ensure multisession plan is active before creating the future.
      # Without this, the future runs sequentially in the main process,
      # blocking the Shiny event loop (no UI updates, no progress polling).
      if (requireNamespace("future", quietly = TRUE)) {
        plan_classes <- class(future::plan())
        is_parallel <- any(c("multisession", "multicore", "cluster") %in% plan_classes)
        if (!is_parallel) {
          .ensure_async_plan()
        }
      }
      promises::future_promise({
        # spec 008 sect.4 - le worker est PERSISTANT : lui rendre sa memoire.
        on.exit(utils::getFromNamespace(".release_worker_memory", "nemetonshiny")(), add = TRUE)
        # Make the app code available in the worker with the SAME
        # provenance as the main session.
        if (!is.null(.dev_pkg_path) && requireNamespace("pkgload", quietly = TRUE)) {
          # Dev mode: reload nemetonshiny (and deps) from source.
          pkgload::load_all(.dev_pkg_path, quiet = TRUE)
        } else {
          # Production: load the installed nemetonshiny namespace (pulls
          # nemeton in transitively). loadNamespace() avoids the R CMD
          # check note about library() calls in package code.
          loadNamespace("nemetonshiny")
        }

        # Restore app options in the future process
        # (needed by get_project_path and other functions)
        options(nemeton.app_options = app_opts)

        # Le calcul lui-meme part dans un ENFANT PLAFONNE, il ne tourne pas
        # dans ce worker. Sans cela, un pic du calcul est un pic du scope de la
        # session, et `systemd-oomd` tue RStudio - mesure le 2026-08-15 :
        # 17,1 Go dans le scope, pression du user slice a 77,22 % contre une
        # limite de 50 %. Le worker `future` reste le porteur de la promesse ;
        # l'enfant porte la memoire, et meurt seul s'il deborde.
        #
        # `project_path` est resolu a l'interieur par `get_project_path()`,
        # d'ou la restauration des options ci-dessus - et leur retransmission
        # a l'enfant par `.compute_run_capped()`.
        utils::getFromNamespace(".compute_run_capped", "nemetonshiny")(
          project_id, app_opts, recalculer)
      }, seed = TRUE)
    })

    # ========================================
    # Resume progress tracking on project load
    # ========================================
    # When a project is loaded, check if computation is in progress
    shiny::observeEvent(app_state$current_project, {
      project <- app_state$current_project
      if (is.null(project)) return()

      # Don't interfere if we already have an active computation
      if (!is.null(computing_project_id())) return()

      # Check if there's an ongoing computation for this project
      progress_state <- read_progress_state(project$id)

      # Only RESUME tracking for a computation that is genuinely still
      # running. A live `future` worker rewrites progress_state.json every
      # ~2 s, so a fresh file means a real in-flight run (e.g. the browser
      # reconnected to a still-computing app). A STALE file means the app
      # was restarted while a computation was interrupted - the worker is
      # gone but the file still says "downloading"/"computing". Resuming
      # then showed a phantom "Calcul en cours" stuck at 0 % forever. Skip
      # it (the user re-launches the compute manually if needed).
      RESUME_MAX_AGE_SEC <- 120
      is_fresh <- progress_state_age_sec(project$id) < RESUME_MAX_AGE_SEC

      if (!is.null(progress_state) &&
          progress_state$status %in% c("downloading", "computing") &&
          isTRUE(is_fresh)) {

        cli::cli_alert_info("Resuming progress tracking for project {project$id}")

        # Set computing project ID and start non-reactive polling
        computing_project_id(project$id)
        progress_result$reset_tracking()
        start_progress_polling(project$id)

        # Push initial state to UI directly (no reactive flush)
        progress_result$send_running_update(progress_state)

        # Suppress busy bar flicker during computation
        session$sendCustomMessage("setComputingMode", list(active = TRUE))

        # Show progress card
        session$sendCustomMessage("showElement", list(
          id = ns("progress-progress_card_wrapper")
        ))

        # Hide completion/error cards
        session$sendCustomMessage("hideElement", list(
          id = ns("progress-complete_card_wrapper")
        ))
        session$sendCustomMessage("hideElement", list(
          id = ns("progress-error_card_wrapper")
        ))
      }
    }, ignoreInit = TRUE)

    # Start computation handler - show confirmation modal (T088)
    shiny::observeEvent(input$start_compute, {
      if (deny_if_readonly(app_state)) return()
      project <- app_state$current_project
      shiny::req(project)

      # Get counts for the confirmation dialog - indicators are
      # computed on UGF geometries, so the UGF count is what really
      # drives runtime. Keep the cadastral count for context.
      n_parcels <- if (!is.null(project$parcels)) nrow(project$parcels) else 0
      n_ugs     <- if (!is.null(project$ugs))     nrow(project$ugs)     else 0

      # Show confirmation modal
      shiny::showModal(shiny::modalDialog(
        title = i18n$t("confirm_computation_title"),
        htmltools::div(
          htmltools::p(i18n$t("confirm_computation_message")),
          htmltools::tags$ul(
            htmltools::tags$li(
              htmltools::strong(i18n$t("project_name"), ": "),
              project$metadata$name %||% project$id
            ),
            htmltools::tags$li(
              htmltools::strong(i18n$t("unites_gestion_label"), " : "),
              n_ugs
            ),
            htmltools::tags$li(
              htmltools::strong("Parcelles cadastrales : "),
              n_parcels
            )
          ),
          htmltools::p(
            class = "text-warning",
            bsicons::bs_icon("exclamation-triangle", class = "me-1"),
            i18n$t("confirm_computation_warning")
          )
        ),
        footer = htmltools::tagList(
          shiny::modalButton(i18n$t("cancel")),
          shiny::actionButton(
            ns("confirm_compute"),
            label = i18n$t("start_computation"),
            class = "btn-primary",
            icon = bsicons::bs_icon("cpu")
          )
        ),
        size = "m",
        easyClose = TRUE
      ))
    })

    # Confirmed computation handler
    # PERF/ORCHESTRATION - le lancement du calcul est extrait en fonction
    # locale : il a desormais DEUX appelants, le bouton (via sa modale de
    # confirmation) et le lancement enchaine (`mod_pipeline`), qui ne doit pas
    # rouvrir une modale que l'utilisateur vient deja de valider. Dupliquer le
    # bloc aurait fait diverger les deux chemins des la premiere evolution.
    .lancer_calcul_indicateurs <- function(recalculer = FALSE) {
      if (deny_if_readonly(app_state)) return()

      project <- app_state$current_project
      shiny::req(project)

      # Block parcel modification (T089)
      app_state$computation_running <- TRUE

      # Get project path for async mode
      project_path <- get_project_path(project$id)

      # Mission 165 : la cle de l'etape est effacee a CHAQUE lancement (bouton
      # compris) et reecrite au succes seulement ; un echec ou une annulation ne
      # laisse donc pas l'etape " a jour " sur un resultat partiel.
      if (!is.null(project_path)) {
        .etape_effacer_cle(.etape_cache_dir(project_path), "indicateurs")
      }

      # Initialize computation state. Tag it with a dedicated
      # "initializing" task so the UI immediately shows a spinning
      # gear + "Initialisation des calculs..." toast, instead of the
      # few-seconds blank gap between the click and the first real
      # progress update that used to be surfaced by the async worker.
      state <- init_compute_state(project$id)
      state$current_task <- "initializing"
      state$status <- COMPUTE_STATUS$DOWNLOADING  # kick polling display
      state$phase <- "init"
      compute_state(state)

      # Write initial "pending" state to progress file BEFORE launching
      # the async future. Without this, the polling observer reads the
      # stale progress file (e.g. status="error" from a previous run)
      # and immediately stops polling, preventing any UI updates.
      save_progress_state(project$id, state)

      # Store project ID and start non-reactive polling
      computing_project_id(project$id)
      progress_result$reset_tracking()
      start_progress_polling(project$id)

      # Suppress busy bar flicker during computation
      session$sendCustomMessage("setComputingMode", list(active = TRUE))

      # Show progress card immediately
      session$sendCustomMessage("showElement", list(
        id = ns("progress-progress_card_wrapper")
      ))

      # Hide completion/error cards if visible
      session$sendCustomMessage("hideElement", list(
        id = ns("progress-complete_card_wrapper")
      ))
      session$sendCustomMessage("hideElement", list(
        id = ns("progress-error_card_wrapper")
      ))

      # Push the "initializing" status to the UI right away so the
      # user sees a spinning gear the moment they click the button,
      # rather than waiting 1-3 s for the first async progress write.
      progress_result$send_running_update(state)

      # Start the async computation with project_id and app options
      # App options are passed explicitly because future runs in a separate R process
      cli::cli_alert_info("Starting computation for project {project$id}")
      compute_task$invoke(project$id, get_app_options(), isTRUE(recalculer))
      invisible(TRUE)
    }

    # Confirmed computation handler
    shiny::observeEvent(input$confirm_compute, {
      if (deny_if_readonly(app_state)) return()
      shiny::removeModal()
      .lancer_calcul_indicateurs()
    })

    # ------------------------------------------------------------------
    # Lancement enchaine : etape " indicateurs "
    # ------------------------------------------------------------------
    # Contrat (cf. service_pipeline.R) : tout chemin qui a reconnu la requete
    # DOIT repondre, sinon la chaine reste bloquee sur cette etape. Les deux
    # sorties precoces ci-dessous repondent donc `skipped` plutot que de se
    # taire, et les reponses de fin sont posees par les handlers de resultat
    # existants (succes et erreur), pas ici : `compute_task` est asynchrone.
    pipeline_req <- shiny::reactiveVal(NULL)

    shiny::observeEvent(app_state$pipeline_request, {
      req <- app_state$pipeline_request
      if (!pipeline_targets(req, "indicateurs")) return()
      i18n <- get_i18n(app_state$language %||% "fr")

      if (is.null(app_state$current_project)) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_no_project"))
        return()
      }
      if (isTRUE(app_state$computation_running)) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_busy"))
        return()
      }
      # Mission 165 : etape a jour = memes donnees, couches, sources et versions
      # que le dernier calcul COMPLET. Le bouton, lui, recalcule toujours.
      pp <- tryCatch(get_project_path(app_state$current_project$id),
                     error = function(e) NULL)
      if (!is.null(pp)) {
        date_ok <- .etape_a_jour(
          .etape_cache_dir(pp), "indicateurs",
          .cle_etape_indicateurs(pp, app_state$current_project$metadata),
          resultat_present = .indicateurs_resultat_present(pp) &&
            isTRUE(app_state$current_project$metadata$indicators_computed),
          forcer = req$forcer)
        if (!is.null(date_ok)) {
          pipeline_answer(app_state, req, "skipped",
                          sprintf(i18n$t("pipeline_skip_etape_a_jour"), date_ok))
          return()
        }
      }
      # Decision de l'orchestrateur : relance par " Forcer " OU parce que la cle
      # a CHANGE (entrees modifiees) => tous les indicateurs sont recalcules, y
      # compris ceux deja remplis. La reprise ne garde les colonnes remplies que
      # pour une relance sans changement d'entrees (apres un echec : pas de cle).
      recalculer_ind <- isTRUE(req$forcer)
      if (!is.null(pp) && !recalculer_ind) {
        ancienne <- .etape_lire_cle(.etape_cache_dir(pp), "indicateurs")
        cle_now <- .cle_etape_indicateurs(pp, app_state$current_project$metadata)
        recalculer_ind <- !is.null(ancienne) && !identical(ancienne$cle, cle_now)
      }
      pipeline_req(req)
      # Une garde interne peut refuser le lancement (lecture seule, projet
      # incomplet) : la fonction rend alors NULL et aucune tache ne demarre.
      # Sans ce test, plus personne ne repondrait et la chaine resterait
      # bloquee sur cette etape, sans rien afficher.
      if (!isTRUE(.lancer_calcul_indicateurs(recalculer = recalculer_ind))) {
        pipeline_req(NULL)
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_not_started"))
      }
    })

    # Watch for ExtendedTask errors (handles failures before progress file is written)
    shiny::observe({
      # Only check when we have an active computation
      project_id <- computing_project_id()
      shiny::req(project_id)

      # Get ExtendedTask status
      task_status <- compute_task$status()

      if (task_status == "error") {
        cli::cli_alert_danger("ExtendedTask failed")

        # Try to read the final state from progress file
        progress_state <- read_progress_state(project_id)
        if (!is.null(progress_state)) {
          compute_state(progress_state)
        }

        # Unblock parcel modification (T089)
        app_state$computation_running <- FALSE

        # Ici on EST en contexte reactif (observe sur `compute_task$status()`),
        # mais `isolate()` reste juste : sans lui, cet observer prendrait une
        # dependance sur `pipeline_req` et se redeclencherait a chaque fois que
        # la chaine change d'etape - une reactivite parasite sur un chemin
        # d'erreur.
        req_pipeline <- shiny::isolate(pipeline_req())
        if (!is.null(req_pipeline)) {
          pipeline_answer(app_state, req_pipeline, "error",
                          i18n$t("computation_error"))
          pipeline_req(NULL)
        }

        # End computing mode, hide progress card, show error card
        session$sendCustomMessage("setComputingMode", list(active = FALSE))
        session$sendCustomMessage("hideElement", list(
          id = ns("progress-progress_card_wrapper")
        ))
        session$sendCustomMessage("showElement", list(
          id = ns("progress-error_card_wrapper")
        ))

        # Try to get the error message from task result or progress state
        error_msg <- tryCatch({
          result <- compute_task$result()
          if (inherits(result, "error")) {
            result$message
          } else if (!is.null(progress_state) && length(progress_state$errors) > 0) {
            last_error <- progress_state$errors[[length(progress_state$errors)]]
            last_error$message %||% "Unknown error"
          } else {
            "Unknown error"
          }
        }, error = function(e) e$message)

        # Le message brut du coeur ne dit rien a l'utilisateur : " failed in its
        # capped child process (exit -15) " est le visage habituel d'un
        # depassement de plafond memoire. `.compute_error_message()` le traduit
        # et nomme le remede. i18n, aussi : ce `paste()` francais en dur
        # traversait la regle depuis longtemps.
        shiny::showNotification(
          .compute_error_message(error_msg, i18n),
          type = "error",
          duration = 15
        )

        # Reset computing state
        computing_project_id(NULL)
      }
    })

    # ========================================
    # Progress polling via later::later (non-reactive)
    #
    # Uses later::later instead of invalidateLater to avoid triggering
    # Shiny's reactive flush cycle every 2 seconds. The flush sets
    # data-shiny-busy on <html>, which activates bslib's white overlay
    # despite CSS/JS suppression (timing gap in MutationObserver).
    #
    # Running-state updates go directly through sendCustomMessage via
    # progress_result$send_running_update() - no reactive values change,
    # no busy state, no white flash.
    #
    # Terminal states (completed, error, cancelled) update compute_state()
    # for a single reactive flush, which is acceptable for one-time events.
    # ========================================

    # Non-reactive variable for change detection in the polling loop
    poll_last_key <- ""

    start_progress_polling <- function(project_id) {
      # Reset key for new computation
      poll_last_key <<- ""

      poll_fn <- function() {
        # The session may have been destroyed while this non-reactive
        # later::later loop was still scheduled - most commonly because a
        # project load triggers a restore via `session$reload()`, which
        # tears down the current session out from under the poll loop. Any
        # reactive read on a dead session (incl. the `computing_project_id()`
        # guard just below, and the `app_state$*` writes in the terminal
        # branches) throws "Can't access reactive ...; module session has
        # been destroyed". Nothing else stops this loop, so bail out FIRST,
        # before touching any reactive. `isClosed()` is wrapped defensively
        # (a destroyed session proxy can itself error).
        if (isTRUE(tryCatch(session$isClosed(), error = function(e) TRUE))) {
          return()
        }

        # Check if still computing (isolate - we're outside reactive context)
        current_id <- shiny::isolate(computing_project_id())
        if (is.null(current_id) || current_id != project_id) return()

        # Read progress from file
        progress_state <- read_progress_state(project_id)

        if (is.null(progress_state)) {
          # No progress file yet - schedule next poll
          .later_sur(poll_fn, delay = 2)
          return()
        }

        is_running <- progress_state$status %in% c("pending", "downloading", "computing")

        if (is_running) {
          # Create a key based on important state values to detect changes
          progress_pct <- round(
            (progress_state$progress %||% 0) /
            (progress_state$progress_max %||% 1) * 100
          )
          current_key <- paste(
            progress_state$status,
            progress_pct,
            progress_state$indicators_completed %||% 0,
            progress_state$indicators_failed %||% 0,
            progress_state$current_task %||% "",
            sep = "|"
          )

          # Only push UI update if something changed
          if (current_key != poll_last_key) {
            poll_last_key <<- current_key
            # Direct JS update - no reactive flush, no busy state
            progress_result$send_running_update(progress_state)
          }

          # Schedule next poll
          .later_sur(poll_fn, delay = 2)

        } else if (progress_state$status == "completed") {
          # Terminal: update compute_state for mod_progress completion handler
          compute_state(progress_state)

          session$sendCustomMessage("setComputingMode", list(active = FALSE))
          session$sendCustomMessage("hideElement", list(
            id = ns("progress-progress_card_wrapper")
          ))
          session$sendCustomMessage("showElement", list(
            id = ns("progress-complete_card_wrapper")
          ))

          # Unblock parcel modification (T089)
          app_state$computation_running <- FALSE

          # Recharger le projet CALCULE seulement s'il est toujours celui
          # ouvert : l'utilisateur a pu en ouvrir un autre pendant le calcul
          # (cas prevu), et le reassigner basculait l'affichage sur l'ancien
          # projet alors que `project_id` - qui guide verrou et sauvegardes -
          # restait le nouveau.
          if (.est_projet_courant(app_state, project_id)) {
            app_state$current_project <- load_project(project_id)
            app_state$project_status <- "completed"
          }
          app_state$refresh_projects <- Sys.time()

          # `isolate()` OBLIGATOIRE : ce bloc vit dans `poll_fn`, un callback
          # `later::later()` qui s'execute HORS contexte reactif - comme le
          # signalent deja le `shiny::isolate(computing_project_id())` plus haut
          # et le commentaire d'entree de la boucle. Sans lui, la lecture du
          # reactiveVal leve " Operation not allowed without an active reactive
          # context ", l'erreur remonte, la reponse n'est jamais posee et le
          # lancement enchaine reste bloque sur " Indicateurs / En cours "
          # indefiniment - alors meme que le calcul, lui, s'est bien termine.
          # Constate sur Couchey le 2026-08-29.
          #
          # `tryCatch` par-dessus : cette reponse est un effet de bord de
          # confort ; elle ne doit en aucun cas casser la boucle de progression
          # du calcul, qui est le chemin critique.
          # Mission 165 : cle posee APRES le run (les couches ont pu etre
          # telechargees pendant) et jamais sur un calcul degrade (indicateur
          # en echec). Posee aussi apres un clic bouton : meme resultat.
          tryCatch({
            pid_cle <- shiny::isolate(computing_project_id())
            pp_cle <- if (!is.null(pid_cle)) get_project_path(pid_cle)
            # Pas de cle si une couche n'a pas pu etre telechargee, si une erreur
            # ou un indicateur en echec est signale, ou si une colonne
            # d'indicateur est entierement NA (la reprise la recalculerait).
            # Metadonnees du projet CALCULE (pas du projet ouvert).
            if (!is.null(pp_cle) &&
                !.indicateurs_run_degrade(pp_cle, progress_state,
                                          load_indicators(pid_cle))) {
              .etape_ecrire_cle(
                .etape_cache_dir(pp_cle), "indicateurs",
                .cle_etape_indicateurs(pp_cle, load_project_metadata(pid_cle)))
            }
          }, error = function(e) NULL)

          tryCatch({
            req_pipeline <- shiny::isolate(pipeline_req())
            if (!is.null(req_pipeline)) {
              pipeline_answer(app_state, req_pipeline, "ok")
              pipeline_req(NULL)
            }
          }, error = function(e) {
            cli::cli_warn("pipeline: reponse \u00ab indicateurs \u00bb impossible : {conditionMessage(e)}")
          })

          shiny::showNotification(
            i18n$t("computation_complete"),
            type = "message",
            session = session
          )

          # Notification sync PostGIS
          if (is_db_configured()) {
            db_target <- db_target_label()
            db_msg <- sprintf(i18n$t("projet_synchro_postgis_fmt"), db_target)
            shiny::showNotification(
              htmltools::tagList(shiny::icon("database", class = "me-1"), db_msg),
              type = "message", duration = 5, session = session
            )
          }

          computing_project_id(NULL)

        } else if (progress_state$status == "error") {
          compute_state(progress_state)

          session$sendCustomMessage("setComputingMode", list(active = FALSE))
          session$sendCustomMessage("hideElement", list(
            id = ns("progress-progress_card_wrapper")
          ))
          session$sendCustomMessage("showElement", list(
            id = ns("progress-error_card_wrapper")
          ))

          # Unblock parcel modification (T089)
          app_state$computation_running <- FALSE

          error_msg <- if (length(progress_state$errors) > 0) {
            progress_state$errors[[length(progress_state$errors)]]$message
          } else {
            "Unknown error"
          }

          shiny::showNotification(
            paste(i18n$t("computation_error"), error_msg),
            type = "error",
            duration = 10,
            session = session
          )

          computing_project_id(NULL)

        } else if (progress_state$status == "cancelled") {
          session$sendCustomMessage("setComputingMode", list(active = FALSE))
          session$sendCustomMessage("hideElement", list(
            id = ns("progress-progress_card_wrapper")
          ))

          # Unblock parcel modification (T089)
          app_state$computation_running <- FALSE

          shiny::showNotification(
            i18n$t("computation_cancelled"),
            type = "warning",
            session = session
          )

          computing_project_id(NULL)

        } else {
          session$sendCustomMessage("setComputingMode", list(active = FALSE))
          cli::cli_warn("Unknown computation status: {progress_state$status}")
          session$sendCustomMessage("hideElement", list(
            id = ns("progress-progress_card_wrapper")
          ))
          computing_project_id(NULL)
        }
      }

      # Start polling after a short delay
      .later_sur(poll_fn, delay = 0.5)
    }

    # Note: ExtendedTask completion is handled by the polling observer above
    # which detects status changes from the progress_state.json file

    # Recompute handler
    shiny::observeEvent(input$recompute, {
      if (deny_if_readonly(app_state)) return()
      project <- app_state$current_project
      shiny::req(project)
      i18n <- get_i18n(app_state$language %||% "fr")

      # RETOUR IMMEDIAT : le vidage du cache + le rechargement projet sont
      # synchrones et bloquants (quelques secondes). On desactive le bouton +
      # affiche un toast TOUT DE SUITE, puis on differe le travail lourd.
      shiny::updateActionButton(session, "recompute", disabled = TRUE)
      shiny::showNotification(
        i18n$t("retry_in_progress"),
        id = session$ns("recompute_toast"),
        type = "message", duration = NULL, closeButton = FALSE
      )

      # Le travail lourd est differe via `later::later` (et NON `onFlushed`) :
      # onFlushed s'execute dans le MEME tick de la boucle d'evenements, donc
      # le travail synchrone bloque httpuv AVANT qu'il ait transmis le toast
      # au navigateur -> toast non immediat. `later::later(delay>0)` rend la
      # main a la boucle (le toast + l'etat desactive partent), puis execute
      # le travail au tick suivant. On re-entre le domaine reactif de la
      # session (ecriture de `app_state`) + garde `isClosed()` (la session a
      # pu etre detruite entre-temps). Repli synchrone si `later` absent.
      .recompute_work <- function() {
        # Clear indicator cache to force full recomputation
        clear_computation_cache(project$id)
        # Reset status to allow recomputation. The UI re-renders the
        # compute_button_ui with the Start button ; single entry point for
        # compute_task == input$start_compute.
        update_project_status(project$id, "draft")
        app_state$current_project <- load_project(project$id)
        progress_result$reset_tracking()
        computing_project_id(NULL)
        session$sendCustomMessage("setComputingMode", list(active = FALSE))
        session$sendCustomMessage("hideElement", list(
          id = ns("progress-progress_card_wrapper")))
        session$sendCustomMessage("hideElement", list(
          id = ns("progress-complete_card_wrapper")))
        session$sendCustomMessage("hideElement", list(
          id = ns("progress-error_card_wrapper")))
        # Remplace le toast " en cours " par la confirmation.
        shiny::removeNotification(session$ns("recompute_toast"))
        shiny::showNotification(
          i18n$t("retry_toast"), type = "message", duration = 5)
      }

      if (requireNamespace("later", quietly = TRUE)) {
        .later_sur(function() {
          if (isTRUE(tryCatch(session$isClosed(), error = function(e) TRUE))) {
            return()
          }
          shiny::withReactiveDomain(session, .recompute_work())
        }, delay = 0.2)
      } else {
        .recompute_work()
      }
    })

    # View results handler
    shiny::observeEvent(input$view_results, {
      # Navigate to synthesis tab
      .aller_onglet(session$userData$root_session %||% session, "synthesis")
    })

    # Handle cancel from progress module
    shiny::observeEvent(app_state$cancel_computation, {
      project_id <- computing_project_id()

      # Write cancelled status to progress file (so async process can detect it)
      if (!is.null(project_id)) {
        cancel_computation(project_id)

        # Reset project status to draft so "Lancer les calculs" reappears
        update_project_status(project_id, "draft")
        if (.est_projet_courant(app_state, project_id)) {
          app_state$current_project <- load_project(project_id)
        }
      }

      # Cancel the ExtendedTask process if running
      tryCatch({
        if (compute_task$status() == "running") {
          compute_task$cancel()
        }
      }, error = function(e) {
        # ExtendedTask may not be running (resumed tracking mode)
      })

      # End computing mode and hide progress card
      session$sendCustomMessage("setComputingMode", list(active = FALSE))
      session$sendCustomMessage("hideElement", list(
        id = ns("progress-progress_card_wrapper")
      ))

      # Reset computing state
      computing_project_id(NULL)

      # Le toast n'est pose QUE si une chaine tournait vraiment. Depuis le
      # 2026-09-14 ce signal est partage : les boutons d'annulation de
      # mod_monitoring le posent aussi, pour que " un arret est un arret ".
      # Sans cette garde, arreter une simple ingestion S2 afficherait
      # " Calcul annule " alors qu'aucun calcul ne tournait.
      if (!is.null(project_id)) {
        shiny::showNotification(
          i18n$t("computation_cancelled") %||% "Calcul annul\u00e9",
          id = "calcul_arrete", type = "warning"
        )
      }
    }, ignoreInit = TRUE)

    # Handle retry from progress module.
    #
    # Previously this fired compute_task$invoke() immediately, which
    # skipped any chance for the user to change the CHM source
    # (spec 005 phase 6). Now we only reset the project to draft
    # and hide the error card -- compute_button_ui will re-render
    # with the CHM selector and the Start button, and the user
    # launches the new run manually. That matches the Recompute
    # flow on a completed project and keeps a single entry point
    # to compute_task.
    shiny::observeEvent(app_state$retry_computation, {
      cli::cli_alert_info("retry_computation observer fired")
      project <- app_state$current_project
      shiny::req(project)

      i18n <- get_i18n(app_state$language %||% "fr")

      # Immediate toast so the user gets a click-feedback the moment
      # "Reessayer" is pressed (cache clearing + reload can take a
      # few hundred ms). Same pattern as the "Projet charge" toast.
      # We dispatch on the root session so the notification always
      # appears in the top-level toast stack, even when this observer
      # fires from inside the home module.
      root_session <- session$userData$root_session %||% session
      shiny::showNotification(
        htmltools::tagList(
          shiny::icon("arrow-clockwise", class = "me-2 fa-spin"),
          i18n$t("retry_toast")
        ),
        type = "message",
        duration = 4,
        id = "retry_notif",
        session = root_session
      )

      # Clear indicator cache to force full recomputation
      clear_computation_cache(project$id)

      # Reset status so compute_button_ui shows the selector + button
      update_project_status(project$id, "draft")
      app_state$current_project <- load_project(project$id)

      # Stop any stale progress polling, reset UI cards
      progress_result$reset_tracking()
      computing_project_id(NULL)

      session$sendCustomMessage("setComputingMode", list(active = FALSE))
      session$sendCustomMessage("hideElement", list(
        id = ns("progress-progress_card_wrapper")
      ))
      session$sendCustomMessage("hideElement", list(
        id = ns("progress-error_card_wrapper")
      ))
      session$sendCustomMessage("hideElement", list(
        id = ns("progress-complete_card_wrapper")
      ))
    }, ignoreInit = TRUE)

    # Handle view_results from progress module
    shiny::observeEvent(app_state$view_results, {
      .aller_onglet(session$userData$root_session %||% session, "synthesis")
    }, ignoreInit = TRUE)

    # ========================================
    # Guided Tour (cicerone)
    # ========================================

    if (requireNamespace("cicerone", quietly = TRUE)) {
      # Track if tour has been shown in this session
      tour_shown_this_session <- shiny::reactiveVal(FALSE)

      # Function to open collapsed sections
      # Note: must pass session explicitly because this may be called from
      # later::later() which runs outside the Shiny reactive context
      open_collapsed_sections <- function() {
        shiny::insertUI(
          selector = "body",
          where = "beforeEnd",
          ui = htmltools::tags$script(htmltools::HTML(sprintf("
            $('#%s').collapse('show');
            $('#%s').collapse('show');
          ", ns("search_collapse"), "home-project-project_collapse"))),
          immediate = TRUE,
          session = session
        )
      }

      # Function to create and start tour.
      #
      # The step definitions live in R/service_tour.R (build_tour_guide) :
      # a single cicerone guide that spans ALL main_nav tabs (cicerone
      # activates each step's `tab` before highlighting). The mechanics
      # below (collapse opening, JS-timed auto-start, restart) stay here.
      do_start_tour <- function() {
        tryCatch({
          # Le statut conditionne les etapes : Synthese et les familles ne
          # sont atteignables qu'avec un projet `completed` - les proposer
          # avant declencherait le renvoi vers l'Accueil (app_server).
          guide <- build_tour_guide(
            i18n, max_parcels = get_app_config("max_parcels", 30L),
            project_status = app_state$project_status)
          if (is.null(guide)) return(invisible(NULL))
          guide$init(session = session)$start()
        }, error = function(e) {
          cli::cli_warn("[Tour] Could not start: {e$message}")
        })
      }

      # Combined function: open sections then start tour with delay
      # Note: must pass session explicitly because this is called from
      # later::later() which runs outside the Shiny reactive context
      start_tour <- function() {
        open_collapsed_sections()
        # Mark tour as seen in browser localStorage
        session$sendCustomMessage("markTourSeen", list())
        # Add delay to allow UI to render before starting tour
        shiny::insertUI(
          selector = "body",
          where = "beforeEnd",
          # Le tour ne demarre plus sur un delai aveugle. `collapse('show')`
          # est ANIME : pendant la transition, la page se reorganise sous le
          # tour, et driver.js cadre une geometrie deja perimee - c'est ce
          # qui donnait des cadres a cote a la premiere ouverture, quand
          # rien n'est en cache et que tout arrive en meme temps.
          #
          # On attend donc `shown.bs.collapse` sur les deux sections. Piege :
          # une section DEJA ouverte n'emet rien, l'attente ne se resoudrait
          # jamais - d'ou le test d'etat prealable et le repli a 1,2 s, qui
          # garantit que le tour demarre quoi qu'il arrive.
          ui = htmltools::tags$script(htmltools::HTML(sprintf("
            (function(){
              var ids = ['%s', '%s'];
              var restants = 0, parti = false;
              var go = function(){
                if (parti) { return; }
                parti = true;
                requestAnimationFrame(function(){ requestAnimationFrame(function(){
                  Shiny.setInputValue('home-tour_ready', Date.now());
                }); });
              };
              ids.forEach(function(id){
                var el = document.getElementById(id);
                if (!el || el.classList.contains('show')) { return; }
                restants++;
                el.addEventListener('shown.bs.collapse', function h(){
                  el.removeEventListener('shown.bs.collapse', h);
                  if (--restants <= 0) { go(); }
                });
              });
              if (restants === 0) { go(); }
              setTimeout(go, 1200);
            })();
          ", ns("search_collapse"), "home-project-project_collapse"))),
          immediate = TRUE,
          session = session
        )
      }

      # Start tour when UI is ready (triggered by JavaScript)
      shiny::observeEvent(input$tour_ready, {
        do_start_tour()
      }, ignoreInit = TRUE)

      # Auto-start tour only if not already seen in browser localStorage.
      # The 'tour_seen_browser' input is sent by custom.js on shiny:connected.
      # Gated by run_app(tour = ) / NEMETON_TOUR (cf. .tour_autostart_enabled) :
      # only the AUTO-start is suppressed, the help-menu restart below stays live.
      shiny::observeEvent(input$tour_seen_browser, {
        if (!.tour_autostart_enabled()) return()
        if (!isTRUE(input$tour_seen_browser) && !tour_shown_this_session()) {
          tour_shown_this_session(TRUE)
          # Delay to let UI fully render before starting tour
          .later_sur(function() {
            start_tour()
          }, delay = 2)
        }
      }, once = TRUE)

      # Restart tour when requested from app_server
      shiny::observeEvent(app_state$restart_tour, {
        start_tour()
      }, ignoreInit = TRUE)
    } else {
      # Regle 9 : pas de message() en prod.
      cli::cli_alert_info("Guided tour disabled: package {.pkg cicerone} not installed.")
    }

    # ========================================
    # Return Values
    # ========================================

    list(
      selected_commune = search_result$selected_commune,
      selected_parcels = map_result$selected_parcels,
      selection_count = map_result$selection_count,
      current_project = project_result$current_project
    )
  })
}


#' Is this project still the one open in the session?
#'
#' @description
#' Asynchronous results (a computation, an engine run) come back for the
#' project that STARTED them. The user may have opened another one meanwhile;
#' writing the result into `app_state` then shows - and lets the user edit -
#' the wrong project. Readable outside a reactive context (`later` callbacks).
#'
#' @param app_state The shared `reactiveValues`.
#' @param project_id Id of the project the result belongs to.
#' @return Logical scalar.
#' @noRd
.est_projet_courant <- function(app_state, project_id) {
  courant <- shiny::isolate(app_state$project_id %||% app_state$current_project$id)
  !is.null(project_id) && identical(as.character(courant), as.character(project_id))
}

