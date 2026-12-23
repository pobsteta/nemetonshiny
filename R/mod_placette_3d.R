# mod_placette_3d.R - Terrain > Placette en 3D (mission 254)
#
# Sous-onglet a cote de l'inventaire video : prepare les donnees d'une
# placette (service_placette_3d.R) et les montre dans la page Giro3D livree
# sous inst/placette3d/dist. Aucune logique metier ici.

#' Plot 3D sub-tab - UI
#' @param id Module namespace ID.
#' @noRd
mod_placette_3d_ui <- function(id) {
  ns <- shiny::NS(id)
  i18n <- get_i18n(get_app_options()$language %||% "fr")
  htmltools::tagList(
    shiny::p(i18n$t("p3d_intro")),
    bslib::layout_columns(
      col_widths = c(4, 3, 2, 3),
      # Chemin local : les rasters se lisent dans rasters/ a cote du fichier,
      # ce qu'un televersement ferait perdre (application lancee en local).
      shiny::textInput(ns("gpkg"), i18n$t("p3d_gpkg"),
                       placeholder = i18n$t("p3d_ph_gpkg")),
      shiny::textInput(ns("rapport"), i18n$t("p3d_rapport"),
                       placeholder = i18n$t("p3d_ph_rapport")),
      shiny::selectInput(ns("placette"), i18n$t("p3d_placette"), choices = character(0)),
      shiny::div(class = "pt-4",
                 shiny::actionButton(ns("preparer"), i18n$t("p3d_preparer"),
                                     icon = bsicons::bs_icon("badge-3d"),
                                     class = "btn-primary"))
    ),
    shiny::uiOutput(ns("vue"))
  )
}

#' Plot 3D sub-tab - server
#' @param id Module namespace ID.
#' @param app_state Shared reactiveValues.
#' @noRd
mod_placette_3d_server <- function(id, app_state) {
  shiny::moduleServer(id, function(input, output, session) {
    i18n <- get_i18n(get_app_options()$language %||% "fr")
    dist <- system.file("placette3d", "dist", package = "nemetonshiny")
    if (nzchar(dist)) shiny::addResourcePath("placette3d", dist)
    url_vue <- shiny::reactiveVal(NULL)
    # Dossiers temporaires p3d_<token> : nettoyes a la fin de la session.
    # Le chemin de ressource disparait avec le dossier (sinon un chemin mort reste
    # enregistre et fait echouer addResourcePath ailleurs).
    session$onSessionEnded(function() {
      prefixe <- paste0("p3d_", session$token)
      if (prefixe %in% names(shiny::resourcePaths())) shiny::removeResourcePath(prefixe)
      unlink(file.path(tempdir(), prefixe), recursive = TRUE)
    })

    shiny::observeEvent(input$gpkg, {
      ids <- if (file.exists(input$gpkg)) {
        tryCatch(.p3d_placettes_ids(input$gpkg), error = function(e) character(0))
      } else character(0)
      shiny::updateSelectInput(session, "placette", choices = ids)
    })

    shiny::observeEvent(input$preparer, {
      shiny::req(nzchar(input$gpkg), file.exists(input$gpkg), input$placette)
      msg <- function(txt, type = "error") {
        shiny::showNotification(txt, type = type, session = session)
      }
      projet <- shiny::isolate(app_state$current_project)
      pp <- tryCatch(get_project_path(projet$id), error = function(e) NULL)
      if (is.null(pp)) return(msg(i18n$t("p3d_sans_projet"), "warning"))
      nuage <- file.path(pp, "cache", "layers", "lidar_nuage")
      if (!dir.exists(nuage)) return(msg(i18n$t("p3d_sans_nuage"), "warning"))
      gpkg <- input$gpkg
      r <- .p3d_rasters(gpkg, input$placette)
      if (is.null(r)) return(msg(i18n$t("p3d_sans_raster"), "warning"))
      shiny::withProgress(message = i18n$t("p3d_en_cours"), value = 0.5, {
        sortie <- file.path(tempdir(), paste0("p3d_", session$token))
        res <- tryCatch({
          rapport <- .p3d_trouver_rapport(gpkg, input$placette, input$rapport, pp)
          # Chemin saisi qui n'existe pas : on le dit (pas de derive muette).
          if (nzchar(input$rapport %||% "") && !file.exists(input$rapport)) {
            msg(sprintf(i18n$t("p3d_rapport_introuvable"), input$rapport), "warning")
          }
          .p3d_exporter(gpkg, input$placette, nuage, r$mnt, r$mnh, sortie,
                        ecart_serveur_m = .p3d_lire_derive(rapport), i18n = i18n)
          NULL
        }, error = function(e) conditionMessage(e))
      })
      if (!is.null(res)) return(msg(sprintf(i18n$t("p3d_erreur"), res)))
      prefixe <- paste0("p3d_", session$token)
      shiny::addResourcePath(prefixe, sortie)
      url_vue(sprintf("placette3d/index.html?donnees=../%s/", prefixe))
      msg(i18n$t("p3d_pret"), "message")
    })

    output$vue <- shiny::renderUI({
      u <- url_vue()
      if (is.null(u)) return(NULL)
      shiny::tags$iframe(src = u, style = "width:100%;height:75vh;border:1px solid #ccc;",
                         title = i18n$t("tab_terrain_3d"))
    })
  })
}
