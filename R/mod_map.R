#' Map Module for nemetonApp
#'
#' @description
#' Shiny module for displaying an interactive Leaflet map with cadastral parcels.
#' Supports parcel selection/deselection by click, basemap switching, and
#' enforces maximum selection limit.
#'
#' @name mod_map
#' @keywords internal
NULL


#' Map Module UI
#'
#' @param id Module namespace ID.
#'
#' @return Shiny UI elements.
#'
#' @noRd
mod_map_ui <- function(id) {
  ns <- shiny::NS(id)
  opts <- get_app_options()
  i18n <- get_i18n(opts$language)

  bslib::card(
    full_screen = TRUE,
    id = ns("map_card"),

    bslib::card_header(
      class = "d-flex justify-content-between align-items-center py-2",

      # Title
      htmltools::span(
        bsicons::bs_icon("map"),
        i18n$t("map_title"),
        class = "fw-semibold"
      ),

      # Controls
      htmltools::div(
        class = "d-flex gap-2 align-items-center",

        # Couches d'affichage station (mission 326) : CarHab, mis en cache
        shiny::actionButton(
          ns("charger_carhab"),
          label = i18n$t("station_aff_charger_carhab"),
          icon = bsicons::bs_icon("layers"),
          class = "btn btn-outline-secondary btn-sm"
        ),

        # Clear selection button
        shiny::actionButton(
          ns("clear_selection"),
          label = NULL,
          icon = bsicons::bs_icon("x-circle"),
          class = "btn btn-outline-danger btn-sm",
          title = i18n$t("clear_selection")
        )
      )
    ),

    bslib::card_body(
      padding = 0,
      class = "p-0",

      # Map container with loading overlay
      htmltools::div(
        id = ns("map_container"),
        style = "height: 100%; min-height: 500px; position: relative;",

        # Loading overlay (semi-transparent over map, hidden by default)
        htmltools::div(
          id = ns("map_loading_overlay"),
          class = "position-absolute top-0 start-0 w-100 h-100 d-none",
          style = "background: rgba(255,255,255,0.7); z-index: 99999; display: none; align-items: center; justify-content: center;",
          htmltools::div(
            class = "text-center",
            htmltools::div(
              class = "spinner-border text-success mb-2",
              role = "status"
            ),
            htmltools::div(
              class = "text-muted",
              i18n$t("rendering_parcels")
            )
          )
        ),

        # Leaflet output
        leaflet::leafletOutput(ns("map"), height = "100%")
      )
    ),

    bslib::card_footer(
      class = "py-2",

      # Selection summary - static HTML updated via JS (no renderUI)
      # to avoid Shiny busy state on each parcel click
      htmltools::div(
        id = ns("selection_summary"),
        class = "text-muted",
        htmltools::span(id = ns("selection_text"), i18n$t("click_to_select")),
        htmltools::span(id = ns("selection_area"), class = "text-muted ms-2")
      ),
      # Mentions des couches d'affichage station (mission 326)
      shiny::uiOutput(ns("station_mentions"))
    )
  )
}


#' Map Module Server
#'
#' @param id Module namespace ID.
#' @param app_state Reactive values for app state.
#' @param commune_geometry Reactive sf object with commune boundary.
#' @param parcels Reactive sf object with cadastral parcels.
#'
#' @return List of reactive values:
#'   - selected_ids: Reactive character vector of selected parcel IDs
#'   - selected_parcels: Reactive sf object of selected parcels
#'   - selection_count: Reactive integer
#'
#' @noRd
# Sur quoi recadrer en revenant sur l'onglet : les parcelles du projet
# d'abord, la commune a defaut, rien si ni l'une ni l'autre.
#
# Extrait en fonction PURE : l'observateur qui l'utilise vit derriere un
# `later::later()` et un proxy leaflet, la decision se teste sans rien de
# tout cela.
#
# @param parcels Un `sf` de parcelles, ou NULL.
# @param commune Un `sf` de commune, ou NULL.
# @return Une bbox `sf`, ou NULL quand il n'y a rien a cadrer.
# @noRd
.map_bbox_recadrage <- function(parcels, commune) {
  utilisable <- function(x) inherits(x, "sf") && nrow(x) > 0L
  geom <- if (utilisable(parcels)) parcels else if (utilisable(commune)) commune else NULL
  if (is.null(geom)) return(NULL)
  tryCatch(sf::st_bbox(geom), error = function(e) NULL)
}


# Selection bloquee pendant un calcul d'indicateurs OU pendant « Tout calculer »
# (drapeau `pipeline_running`, pose par mod_pipeline, mission 300).
.selection_bloquee <- function(app_state) {
  isTRUE(app_state$computation_running) || isTRUE(app_state$pipeline_running)
}

mod_map_server <- function(id, app_state, commune_geometry, parcels,
                           active_tab = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ========================================
    # Constants
    # ========================================

    MAX_PARCELS <- get_app_config("max_parcels", 30L)

    # Display-only geometry simplification tolerance, in metres. Cadastral
    # parcels carry far more vertices than needed at commune zoom; simplifying
    # the *displayed* layer slashes the GeoJSON payload sent to the browser
    # (the dominant cause of the slow "rendering parcels" overlay). The full
    # resolution geometry is kept in parcels() for selection, zoom and export.
    PARCEL_SIMPLIFY_TOLERANCE_M <- get_app_config("parcel_simplify_tolerance_m", 1)

    # Map styling
    STYLE <- list(
      # Commune boundary
      commune = list(
        color = "#1B6B1B",
        weight = 3,
        fill = FALSE,
        dashArray = "5, 5"
      ),
      # Unselected parcels
      parcel_default = list(
        color = "#666666",
        weight = 1,
        fillColor = "#CCCCCC",
        fillOpacity = 0.3
      ),
      # Selected parcels
      parcel_selected = list(
        color = "#1B6B1B",
        weight = 2,
        fillColor = "#1B6B1B",
        fillOpacity = 0.5
      ),
      # Hover state
      parcel_hover = list(
        weight = 2,
        fillOpacity = 0.4
      )
    )


    # ========================================
    # Reactive Values
    # ========================================

    rv <- shiny::reactiveValues(
      selected_ids = character(0),
      parcels_zoomed = FALSE,  # Flag to zoom only once per commune
      last_restore_timestamp = NULL, # Track last processed restore request
      last_parcels_change = NULL     # Idem pour app_state$parcels_changed
    )


    # ========================================
    # Map Loading Overlay
    # ========================================

    # Helper to show/hide map loading overlay via direct JS message
    # (avoids renderUI round-trip delay that caused green flash)
    #
    show_map_loading <- function(show, ...) {
      # The map now owns the bottom-right feedback: retire the persistent
      # PostGIS-sync notification shown by mod_home (id "db_sync_notif") the
      # moment the loading overlay takes over. removeNotification is a no-op
      # when the id is absent (commune search, no DB sync), so this is safe
      # on every call. Notifications are session-global, hence reachable
      # across modules by id.
      shiny::removeNotification("db_sync_notif", session = session)
      session$sendCustomMessage("showMapLoading", list(
        loadingId = ns("map_loading_overlay"),
        show = show
      ))
    }


    # ========================================
    # ================================================================
    # Retour sur l'onglet : redonner ses dimensions A LA CARTE, et sa vue
    # ================================================================
    # Un `.tab-pane` masque est en `display: none` : sa carte leaflet a des
    # dimensions NULLES. Tout ce qui lui arrive pendant ce temps (proxy,
    # polygones, recadrage) s'applique a un conteneur de taille zero, et au
    # retour la carte reste sur une vue fausse - c'est le symptome constate
    # le 2026-09-18 : revenir de " Carte UGF " a " Carte cadastrale " laissait
    # la carte decentree du projet.
    #
    # `invalidateSize()` SEUL ne suffit pas : il restaure les dimensions, pas
    # la vue. Il faut donc recadrer derriere, comme le fait deja la carte UGF
    # (mod_ug.R:929). Le delai de 0,3 s laisse le panneau se poser avant la
    # mesure - meme raison que pour le tour guide.
    if (!is.null(active_tab)) {
      shiny::observeEvent(active_tab(), {
        if (!identical(active_tab(), "cadastral")) return()

        # Cadrer sur le projet : les parcelles d'abord, la commune a defaut.
        # Sans l'une ni l'autre il n'y a rien a recadrer - on se contente
        # alors de rendre ses dimensions a la carte.
        bbox <- .map_bbox_recadrage(
          tryCatch(parcels(), error = function(e) NULL),
          tryCatch(commune_geometry(), error = function(e) NULL))

        .later_sur(function() {
          session$sendCustomMessage("leafletInvalidateSize",
                                    list(id = session$ns("map")))
          if (!is.null(bbox)) {
            leaflet::leafletProxy("map", session = session) |>
              leaflet::fitBounds(
                lng1 = as.numeric(bbox[["xmin"]]),
                lat1 = as.numeric(bbox[["ymin"]]),
                lng2 = as.numeric(bbox[["xmax"]]),
                lat2 = as.numeric(bbox[["ymax"]])
              )
          }
        }, delay = 0.3)
      }, ignoreInit = TRUE)
    }

    # Base Map Rendering
    # ========================================

    output$map <- leaflet::renderLeaflet({
      leaflet::leaflet() |>
        # Set default view (France)
        leaflet::setView(lng = 2.5, lat = 46.5, zoom = 6) |>
        # Fonds de carte - declares comme deux GROUPES exclusifs et
        # confies au LayersControl de Leaflet, comme partout ailleurs dans
        # l'app (mod_ug, FAST, FORDEAD, RECONFORT, desserte...). Avant, deux
        # boutons dans l'entete de la carte pilotaient un `clearGroup()` +
        # `addProviderTiles()` via `leafletProxy`, avec un message JS maison
        # pour l'etat actif : trois mecanismes pour ce que le controle natif
        # fait seul.
        leaflet::addProviderTiles(
          leaflet::providers$OpenStreetMap,
          group = "OSM",
          options = leaflet::providerTileOptions(
            updateWhenZooming = FALSE,
            updateWhenIdle = TRUE
          )
        ) |>
        leaflet::addProviderTiles(
          leaflet::providers$Esri.WorldImagery,
          group = "Satellite",
          options = leaflet::providerTileOptions(
            updateWhenZooming = FALSE,
            updateWhenIdle = TRUE
          )
        ) |>
        # `baseGroups` re-applique sa PREMIERE entree comme defaut a chaque
        # remontage du widget : OSM doit donc rester en tete pour que le
        # defaut ne change pas. Ce rendu est statique (aucune lecture
        # reactive), donc le choix de l'utilisateur survit.
        leaflet::addLayersControl(
          baseGroups = c("OSM", "Satellite"),
          options = leaflet::layersControlOptions(collapsed = TRUE)
        ) |>
        # Scale bar
        leaflet::addScaleBar(
          position = "bottomleft",
          options = leaflet::scaleBarOptions(imperial = FALSE)
        ) |>
        # Attribution
        htmlwidgets::onRender("
          function(el, x) {
            // Add keyboard navigation for parcels
            el.addEventListener('keydown', function(e) {
              if (e.key === 'Enter' || e.key === ' ') {
                var target = e.target;
                if (target.classList.contains('leaflet-interactive')) {
                  target.click();
                }
              }
            });
          }
        ")
    })


    # ========================================
    # Basemap Toggle
    # ========================================
    #
    # Plus d'observer : le LayersControl de Leaflet bascule les deux
    # groupes cote client. `rv$basemap` a disparu avec eux - il n'etait
    # jamais LU, seulement ecrit (verifie par grep sur les deux modules).


    # ========================================
    # Show loading when commune changes (before parcels arrive)
    # ========================================

    shiny::observe({
      geom <- commune_geometry()
      parcel_data <- parcels()
      if (!is.null(geom)) {
        rv$parcels_zoomed <- FALSE
        # Only show loading if parcels aren't available yet.
        # During project restore, parcels are set directly BEFORE
        # commune_geometry arrives, so loading is already visible
        # (shown by mod_home) and the combined observer will render
        # immediately - no need to re-show here.
        if (is.null(parcel_data) || nrow(parcel_data) == 0) {
          show_map_loading(TRUE)
        }
      }
    })


    # ========================================
    # Single combined observer: render map when both
    # commune_geometry AND parcels are ready
    # ========================================

    shiny::observe({
      parcel_data <- parcels()
      geom <- commune_geometry()

      # Both cleared (commune deselected): clear map and hide overlay
      if ((is.null(parcel_data) || nrow(parcel_data) == 0) && is.null(geom)) {
        leaflet::leafletProxy(ns("map")) |>
          leaflet::clearGroup("commune") |>
          leaflet::clearGroup("parcels") |>
          leaflet::clearGroup("selection")
        show_map_loading(FALSE)
        return()
      }

      # Wait for both commune geometry AND parcels before rendering.
      # While parcels are loading (geom set, parcels NULL), the loading
      # overlay stays visible - no map clearing or flashing.
      if (is.null(geom) || is.null(parcel_data) || nrow(parcel_data) == 0) {
        return()
      }

      # During commune transitions, the new geometry may arrive before stale
      # parcels are cleared (observer execution order is non-deterministic).
      # Skip rendering to prevent a flash of old parcels with new boundary.
      if (isTRUE(shiny::isolate(app_state$commune_transitioning))) {
        return()
      }

      # --- Both commune geometry and parcels are ready: render everything ---

      # 1. Validate and add commune boundary
      geom_types <- sf::st_geometry_type(geom)
      polygon_idx <- geom_types %in% c("POLYGON", "MULTIPOLYGON")
      if (sum(polygon_idx) == 0) {
        cli::cli_warn("Commune geometry is not a polygon, skipping display")
        show_map_loading(FALSE)
        return()
      }
      if (sum(!polygon_idx) > 0) {
        geom <- geom[polygon_idx, ]
      }

      bbox_commune <- sf::st_bbox(geom)

      leaflet::leafletProxy(ns("map")) |>
        leaflet::clearGroup("commune") |>
        leaflet::clearGroup("parcels") |>
        leaflet::clearGroup("selection") |>
        leaflet::addPolygons(
          data = geom,
          group = "commune",
          color = STYLE$commune$color,
          weight = STYLE$commune$weight,
          fill = STYLE$commune$fill,
          dashArray = STYLE$commune$dashArray
        )

      # 2. Render parcels
      render_parcels_to_map(parcel_data)

      # 3. Handle project restore (apply saved selection)
      restore <- shiny::isolate(app_state$restore_project)
      # Lectures ISOLEES : l'observateur ecrit ces deux valeurs plus bas ; les
      # lire en dependance le faisait se relancer et redessiner les parcelles
      # une seconde fois.
      last_ts <- shiny::isolate(rv$last_restore_timestamp)
      if (!is.null(restore) && !is.null(restore$selected_ids) &&
          (is.null(last_ts) || !identical(last_ts, restore$timestamp))) {

        matching_ids <- intersect(restore$selected_ids, parcel_data$id)
        if (length(matching_ids) > 0) {
          rv$last_restore_timestamp <- restore$timestamp
          rv$selected_ids <- matching_ids
          cli::cli_alert_info("Restoring {length(matching_ids)} parcels")

          # Apply selection styles
          for (pid in matching_ids) {
            update_parcel_style(pid, selected = TRUE)
          }

          # Zoom to selected parcels
          selected_sf <- parcel_data[parcel_data$id %in% matching_ids, ]
          bbox_sel <- sf::st_bbox(selected_sf)
          leaflet::leafletProxy(ns("map")) |>
            leaflet::fitBounds(
              lng1 = as.numeric(bbox_sel[["xmin"]]),
              lat1 = as.numeric(bbox_sel[["ymin"]]),
              lng2 = as.numeric(bbox_sel[["xmax"]]),
              lat2 = as.numeric(bbox_sel[["ymax"]])
            )
          rv$parcels_zoomed <- TRUE

          # NOTE: Do NOT clear restore_in_progress here. This observer
          # can fire BEFORE restore_task completes (if parcels_data was set
          # while commune_geometry still holds the PREVIOUS commune's geom).
          # Clearing here would cause the selected_commune observer in
          # mod_home to call reset_project_state(), wiping the selection.
          # restore_in_progress is cleared by mod_search.R's restore_task
          # result handler, after the commune geometry is actually updated.
          cli::cli_alert_success("Parcels selection restored on map")
        }

      } else {
        # Normal navigation: zoom to parcels on first load
        if (!isTRUE(shiny::isolate(rv$parcels_zoomed))) {
          cli::cli_alert_info("Zooming to all parcels")
          bbox_p <- sf::st_bbox(parcel_data)
          leaflet::leafletProxy(ns("map")) |>
            leaflet::fitBounds(
              lng1 = as.numeric(bbox_p[["xmin"]]),
              lat1 = as.numeric(bbox_p[["ymin"]]),
              lng2 = as.numeric(bbox_p[["xmax"]]),
              lat2 = as.numeric(bbox_p[["ymax"]])
            )
          rv$parcels_zoomed <- TRUE
        }

        # Re-apply selection styling if needed
        if (length(shiny::isolate(rv$selected_ids)) > 0) {
          update_parcel_styles(shiny::isolate(rv$selected_ids))
        }
      }

      show_map_loading(FALSE)
    })


    # ========================================
    # Handle Parcel Click (Toggle Selection)
    # ========================================

    shiny::observeEvent(input$map_shape_click, {
      click <- input$map_shape_click

      if (is.null(click) || is.null(click$id)) return()

      i18n <- get_i18n(app_state$language)

      # Block parcel modification during computation (T089)
      if (.selection_bloquee(app_state)) {
        shiny::showNotification(
          i18n$t("selection_blocked_during_computation"),
          type = "warning"
        )
        return()
      }

      parcel_id <- click$id

      # Check if already selected
      if (parcel_id %in% rv$selected_ids) {
        # Deselect
        rv$selected_ids <- setdiff(rv$selected_ids, parcel_id)

        # Update styling
        update_parcel_style(parcel_id, selected = FALSE)

        # Announce to screen reader
        session$sendCustomMessage("announceSelection", list(
          action = "deselected",
          id = parcel_id,
          count = length(rv$selected_ids),
          message = sprintf(i18n$t("annonce_selection_fmt"),
                            length(rv$selected_ids), MAX_PARCELS)
        ))

      } else {
        # Check limit
        if (length(rv$selected_ids) >= MAX_PARCELS) {
          shiny::showNotification(
            i18n$t("max_parcels_warning", max = MAX_PARCELS),
            type = "warning"
          )
          return()
        }

        # Select
        rv$selected_ids <- c(rv$selected_ids, parcel_id)

        # Update styling
        update_parcel_style(parcel_id, selected = TRUE)

        # Announce
        session$sendCustomMessage("announceSelection", list(
          action = "selected",
          id = parcel_id,
          count = length(rv$selected_ids),
          message = sprintf(i18n$t("annonce_selection_fmt"),
                            length(rv$selected_ids), MAX_PARCELS)
        ))
      }
    })


    # ========================================
    # Clear Selection
    # ========================================

    # ---- Couches d'affichage station (mission 326) : lecture seule -------
    # Cache seul a l'ouverture (jamais de reseau) ; CarHab se telecharge au
    # clic, une fois, puis vit dans le projet.
    aff_tic <- shiny::reactiveVal(0L)
    chemin_projet <- function() {
      pid <- app_state$project_id
      if (is.null(pid)) NULL else tryCatch(get_project_path(pid), error = function(e) NULL)
    }
    afficher_station <- function() {
      i18n <- get_i18n(get_app_options()$language)
      pp <- chemin_projet()
      prox <- leaflet::leafletProxy(ns("map")) |>
        leaflet::clearGroup("station_types") |>
        leaflet::clearGroup("station_carhab") |>
        leaflet::removeControl("station_types_legende") |>
        leaflet::removeControl("station_carhab_legende")
      aff_tic(shiny::isolate(aff_tic()) + 1L)
      if (is.null(pp)) return(invisible(NULL))
      a <- station_affichage_ajoute(prox, pp, i18n)
      a$proxy |>
        leaflet::addLayersControl(
          baseGroups = c("OSM", "Satellite"),
          overlayGroups = a$groupes,
          options = leaflet::layersControlOptions(collapsed = TRUE)
        ) |>
        leaflet::hideGroup(a$groupes)
      invisible(a)
    }
    # Changement de projet ET nouvel import de livrable (app_state$station_maj)
    shiny::observeEvent(list(app_state$project_id, app_state$station_maj),
                        afficher_station(), ignoreNULL = FALSE)

    output$station_mentions <- shiny::renderUI({
      aff_tic()
      pp <- chemin_projet()
      if (is.null(pp)) return(NULL)
      i18n <- get_i18n(get_app_options()$language)
      ms <- station_affichage_etat(pp, i18n)$mentions
      if (!length(ms)) return(NULL)
      htmltools::tags$ul(class = "small text-muted mb-0 mt-1 ps-3",
                         lapply(ms, htmltools::tags$li))
    })

    shiny::observeEvent(input$charger_carhab, {
      i18n <- get_i18n(get_app_options()$language)
      pid <- app_state$project_id
      pp <- chemin_projet()
      # Emprise = UGF du projet (jamais les parcelles de la commune)
      ugf <- if (is.null(pid)) NULL else tryCatch(.station_ugf_projet(pid), error = function(e) NULL)
      emp <- if (is.null(ugf)) NULL else tryCatch(.emprise_2154(ugf), error = function(e) NULL)
      if (is.null(pp)) {
        shiny::showNotification(i18n$t("station_aff_pas_livrable"), type = "warning")
        return(invisible(NULL))
      }
      if (is.null(emp)) {
        shiny::showNotification(station_affichage_raison("pas_d_ugf", i18n), type = "warning")
        return(invisible(NULL))
      }
      shiny::showNotification(i18n$t("station_aff_charger_carhab"), type = "message")
      r <- carhab_couche(pp, emp)
      if (isTRUE(r$ok)) {
        shiny::showNotification(i18n$t("station_aff_carhab_charge"), type = "message")
      } else {
        shiny::showNotification(station_affichage_raison(r$raison, i18n), type = "warning")
      }
      afficher_station()
    })

    shiny::observeEvent(input$clear_selection, {
      if (length(rv$selected_ids) == 0) return()

      # Block during computation (T089)
      if (.selection_bloquee(app_state)) {
        shiny::showNotification(
          get_i18n(app_state$language)$t("selection_blocked_during_computation"),
          type = "warning"
        )
        return()
      }

      # Clear the selection overlay group
      leaflet::leafletProxy(ns("map")) |>
        leaflet::clearGroup("selection")

      rv$selected_ids <- character(0)

      shiny::showNotification(
        get_i18n(app_state$language)$t("selection_cleared"),
        type = "message"
      )
    })

    # Clear selection when triggered externally (e.g., project deletion)
    shiny::observeEvent(app_state$clear_map_selection, {
      if (length(rv$selected_ids) == 0) return()

      # Clear the selection overlay group
      leaflet::leafletProxy(ns("map")) |>
        leaflet::clearGroup("selection")

      rv$selected_ids <- character(0)
      rv$parcels_zoomed <- FALSE
    }, ignoreInit = TRUE)


    # ========================================
    # Restore Project: show loading overlay immediately
    # ========================================

    shiny::observeEvent(app_state$restore_project, {
      restore <- app_state$restore_project
      if (!is.null(restore) && !is.null(restore$selected_ids)) {
        show_map_loading(TRUE)

        # Reset restore tracking so the combined observer re-enters
        # the restore block when it fires with the correct geometry.
        # Without this, if the combined observer fires first with stale
        # geometry (before restore_task completes), it sets
        # last_restore_timestamp. The second firing (with correct geometry)
        # skips the restore block because the timestamp already matches.
        rv$last_restore_timestamp <- NULL
        rv$parcels_zoomed <- FALSE
      }
    }, ignoreInit = TRUE)

    # Safety net: when restore_in_progress goes FALSE (from success in the
    # combined observer, or from failure in mod_search), ensure the spinner
    # is hidden. On success, the combined observer already called
    # show_map_loading(FALSE), so this is a no-op. On failure (e.g.
    # commune_geometry never arrived), this ensures the spinner stops.
    shiny::observeEvent(app_state$restore_in_progress, {
      if (identical(app_state$restore_in_progress, FALSE)) {
        show_map_loading(FALSE)
      }
    }, ignoreInit = TRUE)


    # ========================================
    # Render Parcels Helper
    # ========================================

    # Renders base parcel polygons to the map.
    # ========================================
    # Parcelles modifiees ailleurs dans l'app (spec 001-app)
    # ========================================
    #
    # Un module qui RETIRE ou AJOUTE des parcelles au projet pose
    # `app_state$parcels_changed`. Sans ce signal, la Selection continuerait
    # d'afficher des parcelles qui ne sont plus dans le projet - elle ne lit pas
    # `current_project`, elle tient son propre etat.
    #
    # Pourquoi PAS `restore_project` : ce signal-la dit " charge ce projet ",
    # il est aussi ecoute par `mod_search` qui peut relancer un appel a
    # geo.api.gouv.fr, et il exige `commune_code` / `department_code` qu'un
    # module comme mod_ug n'a pas sous la main. Un signal qui en dit plus que
    # necessaire finit par declencher plus que necessaire.
    shiny::observeEvent(app_state$parcels_changed, {
      chg <- app_state$parcels_changed
      if (is.null(chg)) return()
      # Garde d'idempotence, comme pour restore_project : toute invalidation de
      # app_state rejouerait sinon le redessin.
      if (!is.null(rv$last_parcels_change) &&
          identical(rv$last_parcels_change, chg$timestamp)) {
        return()
      }
      pd <- chg$parcels
      # Un signal mal forme ne doit pas vider la carte.
      if (!inherits(pd, "sf") || nrow(pd) == 0L || !"id" %in% names(pd)) {
        cli::cli_warn("parcels_changed: signal sans parcelles exploitables, ignore")
        return()
      }
      rv$last_parcels_change <- chg$timestamp

      render_parcels_to_map(pd)

      # On RESTREINT la selection aux parcelles encore la, sans jamais en
      # ajouter : le signal annonce une modification, pas une selection neuve.
      restants <- intersect(rv$selected_ids, as.character(pd$id))
      rv$selected_ids <- restants
      for (pid in restants) update_parcel_style(pid, selected = TRUE)

      # Ni fond de carte, ni zoom, ni commune : rien de tout cela n'a change.
      cli::cli_alert_info(
        "Selection rafraichie : {nrow(pd)} parcelle{?s}, {length(restants)} selectionnee{?s}")
    }, ignoreNULL = TRUE)


    render_parcels_to_map <- function(parcel_data) {
      # Filter to keep only polygon geometries (defensive check)
      geom_types <- sf::st_geometry_type(parcel_data)
      polygon_idx <- geom_types %in% c("POLYGON", "MULTIPOLYGON")
      if (sum(polygon_idx) == 0) {
        cli::cli_warn("No polygon geometries in parcel data")
        leaflet::leafletProxy(ns("map")) |>
          leaflet::clearGroup("parcels")
        return(invisible(FALSE))
      }
      if (sum(!polygon_idx) > 0) {
        parcel_data <- parcel_data[polygon_idx, ]
      }

      # Build hover labels once over the attribute table (vectorised), before
      # any geometry simplification - labels depend only on attributes.
      labels <- create_parcel_labels(
        parcel_data,
        hint = get_i18n(shiny::isolate(app_state$language) %||% "fr")$t("click_to_select"))

      # Simplify geometry for display only. When the data is projected (metres),
      # simplify with a metre tolerance in the source CRS, then transform to
      # WGS84; this is both cheaper and more meaningful than simplifying in
      # degrees. WGS84 input is left unsimplified (tolerance would be in
      # degrees). preserveTopology guards against self-intersections.
      crs_epsg <- tryCatch(sf::st_crs(parcel_data)$epsg, error = function(e) NULL)
      is_wgs84 <- !is.null(crs_epsg) && !is.na(crs_epsg) && crs_epsg == 4326

      if (!is_wgs84 && PARCEL_SIMPLIFY_TOLERANCE_M > 0) {
        parcel_data <- tryCatch(
          sf::st_simplify(
            parcel_data,
            dTolerance = PARCEL_SIMPLIFY_TOLERANCE_M,
            preserveTopology = TRUE
          ),
          error = function(e) parcel_data
        )
      }

      # Ensure WGS84 for Leaflet
      if (!is_wgs84 && !is.null(crs_epsg) && !is.na(crs_epsg)) {
        parcel_data <- sf::st_transform(parcel_data, 4326)
      }

      leaflet::leafletProxy(ns("map")) |>
        leaflet::clearGroup("parcels") |>
        leaflet::addPolygons(
          data = parcel_data,
          layerId = parcel_data$id,
          group = "parcels",
          color = STYLE$parcel_default$color,
          weight = STYLE$parcel_default$weight,
          fillColor = STYLE$parcel_default$fillColor,
          fillOpacity = STYLE$parcel_default$fillOpacity,
          label = lapply(labels, htmltools::HTML),
          # Pas de `font-size` ni de `textsize` ici : la taille des infobulles
          # est fixee une seule fois, dans `.leaflet-tooltip` (custom.css). Un
          # style inline la surpasserait et ferait diverger cette carte des
          # autres. Le reste de l'habillage (ombre, coins) est propre a cette
          # carte et reste ici.
          labelOptions = leaflet::labelOptions(
            style = list(
              "font-weight" = "normal",
              "background-color" = "white",
              "border" = "1px solid #ccc",
              "border-radius" = "4px",
              "box-shadow" = "0 2px 4px rgba(0,0,0,0.2)"
            ),
            direction = "auto",
            offset = c(0, -5)
          ),
          highlightOptions = leaflet::highlightOptions(
            weight = STYLE$parcel_hover$weight,
            fillOpacity = STYLE$parcel_hover$fillOpacity,
            bringToFront = TRUE
          ),
          options = leaflet::pathOptions(
            className = "parcel-polygon"
          )
        )

      invisible(TRUE)
    }


    # ========================================
    # Restore Project Selection
    # ========================================

    # Capture restore request
    shiny::observeEvent(app_state$restore_project, {
      restore <- app_state$restore_project
      if (!is.null(restore) && !is.null(restore$selected_ids)) {
        rv$pending_restore <- restore
        cli::cli_alert_info("Restoration pending for {length(restore$selected_ids)} parcels")
      }
    }, ignoreInit = TRUE)

    # Apply restoration when parcels are loaded
    shiny::observe({
      restore <- rv$pending_restore
      if (is.null(restore)) return()

      parcel_data <- parcels()
      if (is.null(parcel_data) || nrow(parcel_data) == 0) return()

      # Find matching parcel IDs
      matching_ids <- intersect(restore$selected_ids, parcel_data$id)

      if (length(matching_ids) > 0) {
        # Set selected IDs
        rv$selected_ids <- matching_ids

        # Update styles for selected parcels
        for (pid in matching_ids) {
          update_parcel_style(pid, selected = TRUE)
        }

        # Zoom to selected parcels extent
        selected_parcels <- parcel_data[parcel_data$id %in% matching_ids, ]
        if (nrow(selected_parcels) > 0) {
          bbox <- sf::st_bbox(selected_parcels)
          leaflet::leafletProxy(ns("map")) |>
            leaflet::fitBounds(
              lng1 = as.numeric(bbox[["xmin"]]),
              lat1 = as.numeric(bbox[["ymin"]]),
              lng2 = as.numeric(bbox[["xmax"]]),
              lat2 = as.numeric(bbox[["ymax"]])
            )
        }

        cli::cli_alert_success("Restored {length(matching_ids)} selected parcels")
      }

      # Clear pending restore
      rv$pending_restore <- NULL
    })


    # ========================================
    # Update Parcel Style Helper
    # ========================================

    update_parcel_style <- function(parcel_id, selected) {
      if (selected) {
        # Add parcel to selection overlay
        parcel_data <- shiny::isolate(parcels())
        if (is.null(parcel_data)) return()

        parcel <- parcel_data[parcel_data$id == parcel_id, ]
        if (nrow(parcel) == 0) return()

        style <- STYLE$parcel_selected

        leaflet::leafletProxy(ns("map")) |>
          leaflet::addPolygons(
            data = parcel,
            layerId = paste0("sel_", parcel_id),
            group = "selection",
            color = style$color,
            weight = style$weight,
            fillColor = style$fillColor,
            fillOpacity = style$fillOpacity,
            options = leaflet::pathOptions(
              interactive = FALSE
            )
          )
      } else {
        # Remove from selection overlay
        leaflet::leafletProxy(ns("map")) |>
          leaflet::removeShape(paste0("sel_", parcel_id))
      }
    }

    update_parcel_styles <- function(selected_ids) {
      for (pid in selected_ids) {
        update_parcel_style(pid, selected = TRUE)
      }
    }


    # ========================================
    # Selection Summary (JS-driven, no renderUI)
    #
    # Using sendCustomMessage instead of renderUI avoids triggering
    # Shiny's busy state on every parcel click, which caused the
    # white overlay flash between selections.
    # ========================================

    shiny::observe({
      i18n <- get_i18n(app_state$language)
      n <- length(rv$selected_ids)
      parcel_data <- parcels()

      area_text <- ""
      if (n > 0 && !is.null(parcel_data)) {
        selected <- parcel_data[parcel_data$id %in% rv$selected_ids, ]
        stats <- calculate_parcel_stats(selected)
        area_text <- sprintf("| %.2f ha", stats$total_area_ha)
      }

      at_limit <- n >= MAX_PARCELS

      session$sendCustomMessage("updateSelectionSummary", list(
        containerId = ns("selection_summary"),
        textId = ns("selection_text"),
        areaId = ns("selection_area"),
        count = n,
        max = MAX_PARCELS,
        atLimit = at_limit,
        areaText = area_text,
        emptyLabel = i18n$t("click_to_select"),
        selectedLabel = i18n$t("parcels_selected")
      ))
    })


    # ========================================
    # Return Values
    # ========================================

    list(
      selected_ids = shiny::reactive(rv$selected_ids),
      selected_parcels = shiny::reactive({
        parcel_data <- parcels()
        if (is.null(parcel_data) || length(rv$selected_ids) == 0) {
          return(NULL)
        }
        filter_selected_parcels(parcel_data, rv$selected_ids)
      }),
      selection_count = shiny::reactive(length(rv$selected_ids))
    )
  })
}
