#' Search Module for nemetonApp
#'
#' @description
#' Shiny module for searching and selecting French communes.
#' Provides department filtering and commune selection.
#'
#' @name mod_search
#' @keywords internal
NULL


#' Search Module UI
#'
#' @param id Module namespace ID.
#'
#' @return Shiny UI elements.
#'
#' @noRd
mod_search_ui <- function(id) {
  ns <- shiny::NS(id)
  opts <- get_app_options()
  i18n <- get_i18n(opts$language)

  htmltools::tagList(
    # Department selector
    shiny::selectInput(
      inputId = ns("departement"),
      label = htmltools::tagList(
        bsicons::bs_icon("geo-alt"),
        i18n$t("department")
      ),
      choices = NULL,
      selected = NULL,
      width = "100%"
    ),

    # Commune search with autocomplete
    shiny::selectizeInput(
      inputId = ns("commune"),
      label = htmltools::tagList(
        bsicons::bs_icon("building"),
        i18n$t("commune")
      ),
      choices = NULL,
      options = list(
        placeholder = i18n$t("search_commune"),
        maxOptions = 500
      ),
      width = "100%"
    ),

    # Results info
    shiny::uiOutput(ns("search_info")),

    # Loading indicator
    shiny::conditionalPanel(
      condition = sprintf("input['%s']", ns("commune")),
      ns = ns,
      htmltools::div(
        class = "text-center py-2",
        id = ns("loading_indicator"),
        style = "display: none;",
        htmltools::div(
          class = "spinner-border spinner-border-sm text-primary",
          role = "status"
        ),
        htmltools::span(class = "ms-2 text-muted", i18n$t("loading_commune"))
      )
    )
  )
}


#' Search Module Server
#'
#' @param id Module namespace ID.
#' @param app_state Reactive values for app state.
#'
#' @return List of reactive values:
#'   - selected_commune: Reactive with selected commune code
#'   - commune_info: Reactive with commune metadata
#'   - commune_geometry: Reactive with commune sf geometry
#'
#' @noRd
mod_search_server <- function(id, app_state) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Get language with fallback
    get_lang <- function() {
      lang <- app_state$language
      if (is.null(lang) || lang == "") "fr" else lang
    }

    # ========================================
    # Reactive Values
    # ========================================

    rv <- shiny::reactiveValues(
      selected_commune = NULL,
      commune_info = NULL,
      commune_geometry = NULL,
      is_loading = FALSE,
      is_restoring = FALSE,
      restore_gen = 0L,  # Generation counter: incremented on each new restore
      geometry_injected = FALSE,  # TRUE when restore used the cached geometry
      department_changed = NULL  # Signal when department changes (timestamp)
    )


    # ========================================
    # ExtendedTask: non-blocking API calls
    #
    # Unlike future_promise() in observers (which still blocks the
    # current session), ExtendedTask truly frees the session so the
    # browser stays responsive during the API call.
    # ========================================

    # Worker code provenance : dev source only when nemetonshiny was
    # genuinely load_all()'d (is_dev_package), else the installed
    # namespace. Avoids load_all()'ing a stale git clone just because
    # getwd() sits in one (cf. v0.50.1 worker-bootstrap fix).
    .dev_pkg_path <- tryCatch(
      if (isTRUE(pkgload::is_dev_package("nemetonshiny")))
        find.package("nemetonshiny")
      else NULL,
      error = function(e) NULL
    )

    # Helper: ensure future plan is parallel in the worker
    ensure_future_plan <- function() {
      if (requireNamespace("future", quietly = TRUE)) {
        plan_classes <- class(future::plan())
        is_parallel <- any(c("multisession", "multicore", "cluster") %in% plan_classes)
        if (!is_parallel) .ensure_async_plan()
      }
    }

    # Helper: load the app code in the future worker process with the
    # same provenance as the main session.
    load_nemeton_in_worker <- function() {
      if (!is.null(.dev_pkg_path) && requireNamespace("pkgload", quietly = TRUE)) {
        pkgload::load_all(.dev_pkg_path, quiet = TRUE)
      } else {
        loadNamespace("nemetonshiny")
      }
    }

    # ExtendedTask: fetch communes for a department
    dept_task <- shiny::ExtendedTask$new(function(dept) {
      ensure_future_plan()
      promises::future_promise({
        load_nemeton_in_worker()
        get_communes_in_department(dept)
      }, seed = TRUE)
    })

    # ExtendedTask: fetch commune geometry + info
    commune_task <- shiny::ExtendedTask$new(function(code, dept) {
      ensure_future_plan()
      promises::future_promise({
        load_nemeton_in_worker()
        geometry <- get_commune_geometry(code)
        communes <- get_communes_in_department(dept)
        list(geometry = geometry, communes = communes, code = code)
      }, seed = TRUE)
    })

    # ExtendedTask: fetch communes + commune geometry for project restore.
    # By fetching geometry here (instead of relying on input$commune ->
    # commune_task chain), we eliminate the fragile 4-step async chain
    # and set commune_geometry directly in the result handler.
    restore_task <- shiny::ExtendedTask$new(function(dept_code, commune_code) {
      ensure_future_plan()
      promises::future_promise({
        load_nemeton_in_worker()
        communes <- get_communes_in_department(dept_code)
        geometry <- get_commune_geometry(commune_code)
        list(communes = communes, commune_code = commune_code, geometry = geometry)
      }, seed = TRUE)
    })


    # ========================================
    # Initialize Department Dropdown (once on start)
    # ========================================

    shiny::observeEvent(TRUE, {
      i18n <- get_i18n(get_lang())
      depts <- get_departments()

      shiny::updateSelectInput(
        session,
        "departement",
        choices = c(
          stats::setNames("", i18n$t("select_department")),
          depts
        )
      )
    }, once = TRUE, ignoreInit = FALSE)


    # ========================================
    # Update Communes When Department Changes
    # ========================================

    # Step 1: invoke the ExtendedTask (non-blocking)
    shiny::observeEvent(input$departement, {
      dept <- input$departement

      # During project restore, the restore observer handles commune loading
      # directly via later::later - skip redundant API call here
      if (rv$is_restoring) return()

      # Signal that department changed (so other modules can reset state)
      rv$department_changed <- Sys.time()

      if (is.null(dept) || dept == "") {
        shiny::updateSelectizeInput(
          session,
          "commune",
          choices = character(0),
          server = TRUE
        )
        return()
      }

      # Show loading and invoke async task
      rv$is_loading <- TRUE
      dept_task$invoke(dept)
    }, ignoreInit = TRUE)

    # Step 2: handle the result when the task completes
    #
    # Use observe() + tryCatch instead of observeEvent(result()) to properly
    # handle ExtendedTask errors. See restore_task handler for full explanation.
    shiny::observe({
      communes <- tryCatch(
        dept_task$result(),
        error = function(e) {
          if (inherits(e, "shiny.silent.error")) stop(e)
          e
        }
      )

      # Safety net: if a restore is still in progress, the dept_task was
      # triggered by a stale department change. Don't overwrite the commune
      # dropdown that restore_task already populated.
      # isolate() prevents is_restoring from becoming a reactive dependency
      # of this observe (it's just a guard, not a trigger).
      if (shiny::isolate(rv$is_restoring)) return()

      i18n <- get_i18n(get_lang())

      # Handle task error
      if (inherits(communes, "error")) {
        cli::cli_alert_danger("Error loading communes: {communes$message}")
        shiny::showNotification(
          paste(i18n$t("error_loading_communes"), communes$message),
          type = "error",
          duration = 8
        )
        communes <- NULL
      }

      if (is.null(communes)) {
        shiny::updateSelectizeInput(
          session, "commune",
          choices = character(0), selected = "", server = TRUE
        )
        rv$is_loading <- FALSE
        return()
      }

      # Check for errors (returned as attribute)
      error_type <- attr(communes, "error")
      if (!is.null(error_type)) {
        if (error_type == "network") {
          shiny::showNotification(
            i18n$t("error_no_internet"),
            type = "error",
            duration = 8
          )
        } else {
          shiny::showNotification(
            paste(i18n$t("error_loading_communes"), attr(communes, "error_message")),
            type = "error",
            duration = 8
          )
        }
        shiny::updateSelectizeInput(
          session, "commune",
          choices = character(0), selected = "", server = TRUE
        )
      } else if (!is.null(communes) && nrow(communes) > 0) {
        choices <- format_communes_for_selectize(communes)
        shiny::updateSelectizeInput(
          session, "commune",
          choices = choices, selected = "", server = TRUE
        )
      } else {
        shiny::updateSelectizeInput(
          session, "commune",
          choices = character(0), selected = "", server = TRUE
        )
      }

      rv$is_loading <- FALSE
    })


    # ========================================
    # Handle Commune Selection
    # ========================================

    # Step 1: invoke the ExtendedTask (non-blocking)
    shiny::observeEvent(input$commune, {
      code <- input$commune

      if (is.null(code) || code == "") {
        # During restore, selectize may briefly fire "" when choices are
        # updated before the selected value is applied. Don't clear
        # geometry that restore_task just set.
        if (rv$is_restoring) return()
        rv$selected_commune <- NULL
        rv$commune_info <- NULL
        rv$commune_geometry <- NULL
        return()
      }

      # During restore, geometry + selected_commune are set directly by
      # restore_task result handler -- skip redundant commune_task call.
      # Delay clearing is_restoring so the department observer
      # (triggered by the updateSelectInput roundtrip that hasn't arrived
      # yet) still sees is_restoring = TRUE and skips dept_task$invoke().
      if (rv$is_restoring) {
        # Capture current generation so stale callbacks from a previous
        # restore don't clear is_restoring during a newer restore.
        gen_snapshot <- rv$restore_gen
        .later_sur(function() {
          if (shiny::isolate(rv$restore_gen) == gen_snapshot) {
            rv$is_restoring <- FALSE
          }
        }, delay = 1)
        return()
      }

      # Also skip if geometry is already available for this exact commune
      # (browser roundtrip from updateSelectizeInput fires input$commune
      # AFTER restore_task already set everything).
      if (!is.null(rv$commune_geometry) && identical(rv$selected_commune, code)) return()

      rv$is_loading <- TRUE
      commune_task$invoke(code, input$departement)
    }, ignoreInit = TRUE)

    # Step 2: handle the result when the task completes
    # Use observe() + tryCatch for proper ExtendedTask error handling.
    shiny::observe({
      result <- tryCatch(
        commune_task$result(),
        error = function(e) {
          if (inherits(e, "shiny.silent.error")) stop(e)
          cli::cli_alert_danger("Error loading commune: {e$message}")
          NULL
        }
      )

      if (!is.null(result) && !is.null(result$geometry)) {
        # Signal that commune is transitioning -- prevents the combined observer
        # in mod_map from rendering stale parcels with the new geometry during
        # the flush cycle (observer execution order is non-deterministic).
        app_state$commune_transitioning <- TRUE

        rv$selected_commune <- result$code
        rv$commune_geometry <- result$geometry

        communes <- result$communes
        if (!is.null(communes) && nrow(communes) > 0) {
          info <- communes[communes$code_insee == result$code, ]
          if (nrow(info) > 0) {
            rv$commune_info <- as.list(info[1, ])
          }
        }
      }

      # isolate() prevents is_restoring from becoming a reactive dependency
      if (shiny::isolate(rv$is_restoring)) {
        rv$is_restoring <- FALSE
      }
      rv$is_loading <- FALSE
    })


    shiny::observeEvent(app_state$restore_project, {
      restore <- app_state$restore_project
      if (is.null(restore) || is.null(restore$commune_code)) return()

      dept_code <- restore$department_code
      commune_code <- restore$commune_code

      # Increment generation counter. All later::later callbacks and
      # result handlers snapshot this value and compare before acting,
      # ensuring stale callbacks from a previous restore are no-ops.
      rv$restore_gen <- shiny::isolate(rv$restore_gen) + 1L
      gen_snapshot <- rv$restore_gen

      # Fast path -- the commune boundary was cached on disk at save time
      # (project$commune_geometry, threaded through restore$geometry). Set
      # it SYNCHRONOUSLY here so the combined observer in mod_map sees both
      # parcels (set by the load_project handler in the same flush) AND the
      # geometry on its very first firing, and renders immediately -- no
      # wait for the async restore_task (worker spawn + nemeton load + 2
      # calls to geo.api.gouv.fr). The task still runs below to populate
      # the commune dropdown, but it no longer gates the map render.
      cached_geom <- restore$geometry
      has_cached_geom <- inherits(cached_geom, "sf") && nrow(cached_geom) > 0
      if (has_cached_geom) {
        rv$commune_geometry <- cached_geom
        rv$selected_commune <- commune_code
        rv$geometry_injected <- TRUE
        cli::cli_alert_success("Restore: injected cached commune geometry (gen={gen_snapshot})")

        # Peuple le dropdown IMMEDIATEMENT avec la seule commune restauree,
        # sans attendre restore_task (spawn worker + load nemeton + appel API
        # geo.api.gouv.fr pour toute la liste du departement -- plusieurs
        # secondes). Le contour cache porte deja le nom de la commune (colonne
        # `nom`, propriete GeoJSON), donc on affiche le bon libelle tout de
        # suite ; restore_task remplacera ce choix unique par la liste complete
        # du departement en arriere-plan (pour changer de commune), en
        # conservant la selection. Sans ca, le dropdown restait vide/en
        # chargement plusieurs secondes au chargement d'un projet.
        commune_label <- tryCatch({
          nm <- if ("nom" %in% names(cached_geom)) cached_geom[["nom"]][1] else NA
          if (is.null(nm) || is.na(nm) || !nzchar(nm)) commune_code else as.character(nm)
        }, error = function(e) commune_code)
        # `server = FALSE` (options inline) pour tout le flux de RESTAURATION :
        # la 2e mise a jour ci-dessous (liste complete du departement) remplace
        # ces choix. En mode serveur, ce remplacement recharge les options en
        # AJAX et selectize vide brievement l'affichage (" Selectionner une
        # commune ") avant de reappliquer la selection - le fameux flicker
        # Loury -> placeholder -> Loury. En mode local, les options arrivent
        # inline et la selection reste affichee en continu.
        shiny::updateSelectizeInput(
          session, "commune",
          choices  = stats::setNames(commune_code, commune_label),
          selected = commune_code,
          server   = FALSE
        )
      } else {
        # Legacy project (no cached geometry): clear stale geometry from the
        # previous commune/project. Without this, the combined observer in
        # mod_map fires with new parcels (set by load_project handler) + OLD
        # geometry, rendering prematurely. When restore_task completes and
        # sets the correct geometry, the combined observer fires AGAIN --
        # clearGroup wipes the map (white flash) then re-renders. Nullifying
        # the geometry here makes the combined observer see NULL on its first
        # firing and return early, avoiding the double-render entirely.
        rv$commune_geometry <- NULL
        rv$geometry_injected <- FALSE
      }

      cli::cli_alert_info("Restoring location: dept={dept_code}, commune={commune_code} (gen={gen_snapshot})")

      # Flag to prevent department observer from making redundant API calls
      rv$is_restoring <- TRUE

      # Update department dropdown
      shiny::updateSelectInput(session, "departement", selected = dept_code)

      # Fetch communes asynchronously via ExtendedTask.
      # If the task is already running (rapid project switching), invoke()
      # throws. Don't clear flags -- the running task's result handler will
      # detect the generation mismatch and re-invoke for the current project.
      tryCatch(
        restore_task$invoke(dept_code, commune_code),
        error = function(e) {
          cli::cli_warn("restore_task busy (gen={gen_snapshot}): {e$message}")
          # Schedule a retry after a short delay. The running task should
          # complete soon; when it does, its result handler re-invokes.
          # This is a fallback in case the result handler doesn't fire.
          .later_sur(function() {
            if (shiny::isolate(rv$restore_gen) != gen_snapshot) return()
            current <- shiny::isolate(app_state$restore_project)
            if (is.null(current)) return()
            tryCatch(
              restore_task$invoke(current$department_code, current$commune_code),
              error = function(e2) {
                cli::cli_warn("restore_task retry also failed (gen={gen_snapshot}): {e2$message}")
              }
            )
          }, delay = 3)
        }
      )

      # Safety timeout: if restore_task never completes (worker crash, etc.),
      # clear flags after 30 seconds so the spinner doesn't spin forever.
      garde <- function(essai) {
        # Only act if this is still the same restore generation
        if (shiny::isolate(rv$restore_gen) != gen_snapshot) return()
        statut <- tryCatch(shiny::isolate(restore_task$status()), error = function(e) "error")
        if (isTRUE(shiny::isolate(rv$is_restoring)) && .restore_patienter(statut, essai)) {
          # Lente mais vivante : lever les drapeaux ferait reinitialiser le
          # projet quand elle aboutit (mission 388).
          cli::cli_inform("Restore still running (gen={gen_snapshot}), waiting")
          .later_sur(function() garde(essai + 1L), delay = 30)
          return()
        }
        if (isTRUE(shiny::isolate(rv$is_restoring))) {
          cli::cli_inform("Restore safety timeout (gen={gen_snapshot}) -- clearing stale flags")
          rv$is_restoring <- FALSE
        }
        if (isTRUE(shiny::isolate(app_state$restore_in_progress))) {
          app_state$restore_in_progress <- FALSE
        }
      }
      .later_sur(function() garde(1L), delay = 30)
    }, ignoreInit = TRUE)

    # Step 2: handle restore task result
    #
    # IMPORTANT: We use observe() + tryCatch instead of observeEvent(result()).
    # When an ExtendedTask fails, result() re-raises the error. observeEvent
    # sees this error in the event expression and NEVER fires the handler.
    # The tryCatch inside the handler is useless because the handler code
    # never executes. This left flags stuck and the spinner spinning forever.
    #
    # With observe(), we catch the error ourselves and handle it properly.
    # - "shiny.silent.error" (from req()) = task not ready -> re-raise to suspend
    # - Regular error = task failed -> handle and clear flags
    # - Normal value = task succeeded -> process result
    shiny::observe({
      result <- tryCatch(
        restore_task$result(),
        error = function(e) {
          if (inherits(e, "shiny.silent.error")) {
            # Task not yet invoked or still running -- re-raise to suspend
            stop(e)
          }
          # Task error -- return error object for handling below
          e
        }
      )

      # Handle task error
      if (inherits(result, "error")) {
        cli::cli_alert_danger("Error restoring location: {result$message}")
        rv$is_restoring <- FALSE
        .later_sur(function() {
          app_state$restore_in_progress <- FALSE
        }, delay = 0)
        return()
      }

      # Check if this result is still relevant. If the user switched
      # projects while restore_task was running, app_state$restore_project
      # now points to a different commune. Discard stale result and
      # re-invoke for the current project.
      current_restore <- shiny::isolate(app_state$restore_project)
      if (!is.null(current_restore) &&
          !identical(result$commune_code, current_restore$commune_code)) {
        cli::cli_alert_info(
          "Discarding stale restore result for {result$commune_code}, current target is {current_restore$commune_code}"
        )
        tryCatch(
          restore_task$invoke(
            current_restore$department_code,
            current_restore$commune_code
          ),
          error = function(e) {
            cli::cli_warn("Re-invoke for current project failed: {e$message}")
            rv$is_restoring <- FALSE
            .later_sur(function() {
              app_state$restore_in_progress <- FALSE
            }, delay = 0)
          }
        )
        return()
      }

      communes <- result$communes
      commune_code <- result$commune_code

      # Set commune geometry and selection DIRECTLY -- no need to go
      # through input$commune -> commune_task chain. This makes
      # commune_geometry() available immediately for the combined
      # observer in mod_map (together with parcels_data set earlier).
      if (isTRUE(rv$geometry_injected)) {
        # Fast path already rendered the map from the cached geometry. The
        # task result only needed to populate the dropdown / commune_info.
        # Re-setting rv$commune_geometry to the (identical) refetched
        # contour would retrigger the combined observer -> clearGroup ->
        # re-render = white flash. So keep the cached geometry as-is.
        rv$selected_commune <- commune_code
        if (!is.null(communes) && nrow(communes) > 0) {
          info <- communes[communes$code_insee == commune_code, ]
          if (nrow(info) > 0) {
            rv$commune_info <- as.list(info[1, ])
          }
        }
      } else if (!is.null(result$geometry)) {
        rv$commune_geometry <- result$geometry
        rv$selected_commune <- commune_code

        if (!is.null(communes) && nrow(communes) > 0) {
          info <- communes[communes$code_insee == commune_code, ]
          if (nrow(info) > 0) {
            rv$commune_info <- as.list(info[1, ])
          }
        }

        # Lazy backfill - on vient de re-telecharger le contour communal
        # via le chemin async lent (worker + 2 appels geo.api.gouv.fr)
        # parce que ce projet n'a pas de cache disque (projet legacy,
        # sauvegarde avant v0.74.0). On persiste le contour maintenant pour
        # que le PROCHAIN chargement l'injecte synchroniquement et rende la
        # carte instantanement (cf. mod_search restore fast-path). Best
        # effort, jamais bloquant. La garde `is.null(...$commune_geometry)`
        # evite une reecriture quand le cache existe deja.
        proj <- shiny::isolate(app_state$current_project)
        if (!is.null(proj) && is.null(proj$commune_geometry) &&
            identical(proj$id, shiny::isolate(app_state$project_id))) {
          tryCatch(
            if (isTRUE(save_commune_geometry(proj$id, result$geometry))) {
              cli::cli_alert_success(
                "Backfill cache geometrie commune pour le projet {proj$id}")
            },
            error = function(e) cli::cli_warn(
              "Backfill geometrie commune ignore : {conditionMessage(e)}")
          )
        }
      } else {
        # Geometry fetch failed and no cached geometry was injected -- clear
        # flags so the spinner doesn't spin forever.
        cli::cli_warn("Restore: commune geometry is NULL for {commune_code}")
        rv$is_restoring <- FALSE
        .later_sur(function() {
          app_state$restore_in_progress <- FALSE
        }, delay = 0)
        return()
      }

      if (!is.null(communes) && nrow(communes) > 0) {
        choices <- format_communes_for_selectize(communes)
        cli::cli_alert_info("Updating commune dropdown with {nrow(communes)} choices")

        # Remplacement par la liste complete du departement (pour changer de
        # commune). `server = FALSE` (options inline) : selectize met les options
        # a jour EN PLACE et garde la commune restauree affichee sans le flicker
        # " Loury -> Selectionner une commune -> Loury " qu'imposait le rechargement
        # AJAX du mode serveur. La liste tient largement cote client (<= quelques
        # centaines de communes / departement, `maxOptions = 500`).
        shiny::updateSelectizeInput(
          session,
          "commune",
          choices = choices,
          selected = commune_code,
          server = FALSE
        )

        cli::cli_alert_success("Location restored successfully")
      }

      # Clear restore_in_progress AFTER this flush cycle.
      # The mod_home selected_commune observer runs in the SAME flush;
      # it must see TRUE to skip reset_project_state(). Using delay = 0
      # defers the write to the NEXT event loop iteration.
      # Use generation check so a stale callback from a previous restore
      # doesn't clear flags during a newer restore.
      gen_snapshot <- shiny::isolate(rv$restore_gen)
      .later_sur(function() {
        if (shiny::isolate(rv$restore_gen) != gen_snapshot) return()
        app_state$restore_in_progress <- FALSE
      }, delay = 0)

      # NOTE: Don't clear rv$is_restoring here. The updateSelectizeInput
      # above queues a message to the browser. The selectize may briefly
      # fire input$commune="" before the selected value. If is_restoring
      # is already FALSE, the commune observer clears rv$commune_geometry.
      # is_restoring is cleared by the commune observer when the final
      # input$commune value arrives.
      rv$is_loading <- FALSE
    })


    # ========================================
    # Return Values
    # ========================================

    list(
      selected_commune = shiny::reactive(rv$selected_commune),
      commune_info = shiny::reactive(rv$commune_info),
      commune_geometry = shiny::reactive(rv$commune_geometry),
      is_loading = shiny::reactive(rv$is_loading),
      department_changed = shiny::reactive(rv$department_changed)
    )
  })
}


# Faut-il encore attendre la restauration ? Oui tant que la tache tourne,
# au plus 20 tours de 30 s (10 minutes).
.restore_patienter <- function(statut, essai, max_essais = 20L) {
  identical(statut, "running") && essai < max_essais
}
