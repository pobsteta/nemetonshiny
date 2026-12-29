# mod_monitoring_events.R - Onglet "Evenements" du Suivi sanitaire.
#
# Import puis affichage d'une carte des evenements deja calculee. Aucun calcul
# n'est lance d'ici (voir R/service_events.R).

#' @param id Module namespace id.
#' @param lang UI language.
#' @noRd
mod_monitoring_events_ui <- function(id, lang = "fr") {
  ns <- shiny::NS(id)
  i18n <- get_i18n(lang)
  bslib::card(
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 300L, position = "right", open = "always",
        shiny::fileInput(
          ns("fichiers"), i18n$t("evt_importer_lbl"), multiple = TRUE,
          accept = c(".tif", ".tiff", ".gpkg", ".csv"),
          buttonLabel = i18n$t("evt_parcourir"),
          placeholder = i18n$t("evt_aucun_fichier")),
        htmltools::p(class = "small text-muted", i18n$t("evt_importer_aide")),
        shiny::uiOutput(ns("controls"))
      ),
      shiny::uiOutput(ns("vide")),
      leaflet::leafletOutput(ns("map"), height = "55vh"),
      shiny::uiOutput(ns("avertissements")),
      shiny::uiOutput(ns("clic")),
      shiny::uiOutput(ns("tableau"))
    )
  )
}

# Tableau des surfaces : essences en lignes, evenements en colonnes (jamais
# regroupes), total par evenement.
.events_tableau <- function(s, classes, evenements, i18n) {
  if (!nrow(s)) {
    return(htmltools::p(class = "text-muted", i18n$t("evt_tableau_vide")))
  }
  fmt <- function(v) formatC(v, format = "f", digits = 2)
  ev <- sort(unique(s$evenement))
  ess <- sort(unique(s$essence))
  m <- matrix(0, length(ess), length(ev), dimnames = list(ess, ev))
  m[cbind(as.character(s$essence), as.character(s$evenement))] <- s$surface_ha
  noms <- events_libelle(ess, classes)
  noms[ess == -1L] <- i18n$t("evt_essence_inconnue")
  ligne <- function(titre, valeurs) htmltools::tags$tr(
    htmltools::tags$th(titre),
    lapply(valeurs, function(v) htmltools::tags$td(class = "text-end", fmt(v))))
  htmltools::div(
    class = "table-responsive mt-2",
    htmltools::tags$h6(i18n$t("evt_tableau_titre")),
    htmltools::tags$table(
      class = "table table-sm table-bordered w-auto evt-surfaces",
      htmltools::tags$thead(htmltools::tags$tr(
        htmltools::tags$th(i18n$t("evt_essence")),
        lapply(events_libelle(ev, evenements), htmltools::tags$th))),
      htmltools::tags$tbody(lapply(seq_along(ess), function(i) {
        ligne(noms[i], m[i, ])
      })),
      htmltools::tags$tfoot(ligne(i18n$t("evt_total"), colSums(m)))))
}

#' @param id Module namespace id.
#' @param app_state Parent `reactiveValues` (`language`, `current_project`).
#' @noRd
mod_monitoring_events_server <- function(id, app_state) {
  shiny::moduleServer(id, function(input, output, session) {

    i18n_r <- shiny::reactive(get_i18n(app_state$language %||% "fr"))
    version <- shiny::reactiveVal(0L)
    attente <- shiny::reactiveVal(NULL)
    clic_r <- shiny::reactiveVal(NULL)

    path_r <- shiny::reactive(app_state$current_project$path)

    ugf_r <- shiny::reactive({
      proj <- app_state$current_project
      if (is.null(proj)) return(NULL)
      g <- tryCatch(ug_build_sf(proj), error = function(e) NULL)
      if (is.null(g) || !inherits(g, "sf") || !nrow(g)) g <- proj$indicators_sf
      if (is.null(g) || !inherits(g, "sf") || !nrow(g)) return(NULL)
      g
    })

    carte_r <- shiny::reactive({
      version()
      f <- events_raster_path(path_r())
      if (is.null(f)) return(NULL)
      tryCatch(events_lire(f), error = function(e) {
        cli::cli_alert_warning("Event map unreadable: {conditionMessage(e)}")
        NULL
      })
    })

    importer <- function(files, remplacer) {
      i18n <- i18n_r()
      res <- tryCatch(
        events_importer(files, path_r(), ugf_r(), remplacer = remplacer),
        error = function(e) {
          cli::cli_alert_warning("Event map import failed: {conditionMessage(e)}")
          list(statut = "refus", cle = "evt_refus_copie")
        })
      if (res$statut == "refus") {
        msg <- i18n$t(res$cle)
        if (!is.null(res$arg)) msg <- sprintf(msg, res$arg)
        shiny::showNotification(msg, type = "error", duration = 10)
      } else if (res$statut == "confirmer") {
        attente(files)
        shiny::showModal(shiny::modalDialog(
          title = i18n$t("evt_remplacer_titre"),
          i18n$t("evt_remplacer_corps"),
          footer = htmltools::tagList(
            shiny::modalButton(i18n$t("cancel")),
            shiny::actionButton(session$ns("remplacer"),
                                i18n$t("evt_remplacer_btn"),
                                class = "btn-warning"))))
      } else {
        attente(NULL)
        clic_r(NULL)
        version(version() + 1L)
        shiny::showNotification(i18n$t("evt_importe"), type = "message")
        if (length(res$ignores)) {
          shiny::showNotification(
            sprintf(i18n$t("evt_ignores"),
                    paste(res$ignores, collapse = ", ")),
            type = "warning", duration = 10)
        }
      }
      invisible(res$statut)
    }

    shiny::observeEvent(input$fichiers, {
      if (is.null(path_r()) || deny_if_readonly(app_state, i18n_r())) return()
      importer(input$fichiers, remplacer = FALSE)
    })

    shiny::observeEvent(input$remplacer, {
      shiny::removeModal()
      files <- attente()
      if (is.null(files) || deny_if_readonly(app_state, i18n_r())) return()
      importer(files, remplacer = TRUE)
    })

    # Changement de projet : rien ne passe d'un projet a l'autre.
    shiny::observeEvent(path_r(), {
      attente(NULL)
      clic_r(NULL)
    }, ignoreNULL = FALSE)

    output$vide <- shiny::renderUI({
      if (!is.null(carte_r())) return(NULL)
      i18n <- i18n_r()
      htmltools::div(
        class = "alert alert-info",
        i18n$t(if (is.null(path_r())) "evt_sans_projet" else "evt_sans_carte"))
    })

    couche_r <- shiny::reactive({
      if (identical(input$couche, "essence")) "essence" else "evenement"
    })

    output$controls <- shiny::renderUI({
      i18n <- i18n_r()
      if (is.null(carte_r())) return(NULL)
      htmltools::tagList(
        shiny::radioButtons(
          session$ns("couche"), i18n$t("evt_couche_lbl"),
          choiceNames = list(i18n$t("evt_couche_evenements"),
                             i18n$t("evt_couche_essences")),
          choiceValues = list("evenement", "essence"),
          selected = shiny::isolate(couche_r())),
        shiny::sliderInput(session$ns("opacity"), i18n$t("evt_opacite"),
                           min = 0, max = 1, value = 0.8, step = 0.05),
        shiny::downloadButton(session$ns("export"), i18n$t("evt_exporter"),
                              class = "btn-outline-primary btn-sm w-100"))
    })

    output$export <- shiny::downloadHandler(
      filename = function() "evenements.zip",
      content = function(file) {
        utils::zip(zipfile = file, files = events_fichiers(path_r()),
                   flags = "-j9Xq")
      },
      contentType = "application/zip")

    output$map <- leaflet::renderLeaflet({
      ugf <- ugf_r()
      map <- leaflet::leaflet() |>
        leaflet::addProviderTiles("OpenStreetMap", group = "OSM") |>
        leaflet::addProviderTiles("Esri.WorldImagery", group = "Satellite") |>
        leaflet::addMapPane("nemetonRaster", zIndex = 250) |>
        leaflet::addLayersControl(
          baseGroups = c("OSM", "Satellite"), overlayGroups = "UGF",
          options = leaflet::layersControlOptions(collapsed = TRUE))
      if (!is.null(ugf)) {
        g <- sf::st_transform(ugf, 4326)
        map <- leaflet::addPolygons(map, data = g, group = "UGF",
                                    color = "#1f78b4", weight = 2,
                                    opacity = 0.9, fillOpacity = 0)
        bb <- sf::st_bbox(g)
        map <- leaflet::fitBounds(map, bb[["xmin"]], bb[["ymin"]],
                                  bb[["xmax"]], bb[["ymax"]])
      }
      map
    })

    # Couche affichee et sa legende (classes presentes seulement). NULL si la
    # couche est entierement vide : rien n'est envoye a la carte (mission 190).
    couche_affichee_r <- shiny::reactive({
      carte <- carte_r()
      if (is.null(carte)) return(NULL)
      couche <- couche_r()
      codes <- events_codes_presents(carte$raster, couche)
      if (!length(codes)) return(NULL)
      lib <- if (couche == "essence") carte$classes else carte$evenements
      list(raster = carte$raster[[couche]], couche = couche, codes = codes,
           libelles = events_libelle(codes, lib),
           couleurs = events_couleurs(codes, couche))
    })

    shiny::observe({
      x <- couche_affichee_r(); i18n <- i18n_r()
      op <- suppressWarnings(as.numeric(input$opacity %||% 0.8))
      proxy <- leaflet::leafletProxy("map") |>
        leaflet::clearGroup("evt") |> leaflet::removeControl("legend_evt")
      if (is.null(x)) return(proxy)
      pal <- leaflet::colorFactor(x$couleurs, levels = x$codes,
                                  na.color = "transparent")
      proxy <- leaflet::addRasterImage(
        proxy, x = x$raster, colors = pal, opacity = op, method = "ngb",
        project = TRUE, group = "evt",
        options = leaflet::gridOptions(pane = "nemetonRaster"))
      leaflet::addLegend(
        proxy, position = "bottomright", colors = x$couleurs,
        labels = x$libelles, opacity = 1, layerId = "legend_evt",
        title = i18n$t(if (x$couche == "essence") "evt_couche_essences"
                       else "evt_couche_evenements"))
    })

    shiny::observeEvent(input$map_click, {
      carte <- carte_r(); c0 <- input$map_click
      if (is.null(carte)) return()
      clic_r(events_pixel(carte$raster, c0$lng, c0$lat))
    })

    output$clic <- shiny::renderUI({
      p <- clic_r(); carte <- carte_r(); i18n <- i18n_r()
      if (is.null(carte)) return(NULL)
      if (is.null(p)) {
        return(htmltools::p(class = "small text-muted", i18n$t("evt_clic_aide")))
      }
      essence <- if (is.na(p$essence)) i18n$t("evt_essence_inconnue")
                 else events_libelle(p$essence, carte$classes)
      ligne <- function(cle, v) htmltools::div(
        htmltools::tags$strong(i18n$t(cle)), " : ",
        if (is.na(v)) "\u2014" else v)
      htmltools::div(
        class = "border rounded p-2 mb-2",
        ligne("evt_essence", essence),
        ligne("evt_evenement",
              events_libelle(p$evenement, carte$evenements)),
        ligne("evt_date_debut", p$date_debut),
        ligne("evt_date_fin", p$date_fin))
    })

    output$avertissements <- shiny::renderUI({
      if (is.null(carte_r())) return(NULL)
      i18n <- i18n_r()
      htmltools::tagList(
        htmltools::p(class = "small text-muted mt-2 mb-1",
                     bsicons::bs_icon("exclamation-triangle", class = "me-1"),
                     i18n$t("evt_non_verifie")),
        htmltools::p(class = "small text-muted mb-1", i18n$t("evt_reserves")),
        if (events_cite_sufosat(path_r())) htmltools::div(
          class = "alert alert-warning py-2 mb-2",
          i18n$t("evt_licence_sufosat")))
    })

    surfaces_r <- shiny::reactive({
      carte <- carte_r()
      if (is.null(carte)) return(NULL)
      events_surfaces(carte$raster, ugf_r())
    })

    output$tableau <- shiny::renderUI({
      s <- surfaces_r()
      if (is.null(s)) return(NULL)
      .events_tableau(s, carte_r()$classes, carte_r()$evenements, i18n_r())
    })

    invisible(list(surfaces = surfaces_r, couche = couche_affichee_r,
                   clic = clic_r))
  })
}
