# mod_monitoring_icd.R - Sous-onglet "Carte ICD" du Suivi sanitaire.
#
# Presentation pure de l'indicateur composite de decoloration : le calcul, la
# lecture des rasters et des series, la comparaison avec FAST sont au coeur
# (voir R/service_icd.R). Ici : carte Leaflet du niveau de l'annee choisie,
# clic -> modale a deux graphiques, bloc de comparaison avec FAST.

# Palette ordonnee des niveaux 0 (normal) a 4 (alerte repetee).
.ICD_COULEURS_NIVEAUX <- c("0" = "#ffffb2", "1" = "#fecc5c", "2" = "#fd8d3c",
                           "3" = "#e31a1c", "4" = "#800026")

#' @param id Module namespace id.
#' @return A `shiny.tag`.
#' @noRd
mod_monitoring_icd_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::card(
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 250L, position = "right", open = "always",
        shiny::uiOutput(ns("controls"))
      ),
      htmltools::div(
        style = "position: relative;",
        leaflet::leafletOutput(ns("map"), height = "55vh"),
        shiny::uiOutput(ns("overlay"))
      ),
      # Mission 113 : la ligne Source passe sous la carte.
      htmltools::div(class = "mt-2", shiny::uiOutput(ns("source_s2"))),
      shiny::uiOutput(ns("sans_icd")),
      shiny::uiOutput(ns("comparaison"))
    )
  )
}

# Mission 186 - decoupe la carte ICD `_tot` au polygone d'une strate (presentation
# pure) et recalcule les comptes affiches : pixels de la strate, avec ICD, sans
# ICD. `aoi` NULL (strate = zone du calcul) : carte et comptes inchanges.
.icd_clip_strate <- function(r, aoi) {
  if (is.null(r) || is.null(aoi)) return(r)
  tryCatch({
    poly <- terra::vect(sf::st_transform(aoi, terra::crs(r)))
    dans <- terra::mask(terra::setValues(r, 1), poly)
    clip <- terra::mask(r, poly)
    n_zone <- as.integer(terra::global(dans, "sum", na.rm = TRUE)[[1]])
    n_icd <- as.integer(terra::global(!is.na(clip), "sum", na.rm = TRUE)[[1]])
    for (k in c("annee", "a_date", "provisoire")) attr(clip, k) <- attr(r, k)
    attr(clip, "n_pixels_zone") <- n_zone
    attr(clip, "n_pixels_icd") <- n_icd
    attr(clip, "n_pixels_sans_icd") <- max(n_zone - n_icd, 0L)
    clip
  }, error = function(e) {
    cli::cli_alert_warning("ICD strata mask failed: {conditionMessage(e)}")
    r
  })
}

# Contour (WGS84) des pixels dont la normale vient des voisins (origine 2) et leur
# nombre. `NULL` sans couche `origine` ou sans pixel concerne.
.ICD_COULEUR_VOISINS <- "#6a3d9a"
.icd_contour_voisins <- function(r) {
  if (is.null(r)) return(NULL)
  tryCatch({
    v <- terra::ifel(r == 2, 1, NA)
    n <- as.integer(terra::global(!is.na(v), "sum", na.rm = TRUE)[[1]])
    if (is.na(n) || n == 0L) return(NULL)
    p <- sf::st_as_sf(terra::as.polygons(v, dissolve = TRUE))
    list(contour = sf::st_transform(sf::st_geometry(p), 4326), n = n)
  }, error = function(e) {
    cli::cli_alert_warning("ICD origin outline failed: {conditionMessage(e)}")
    NULL
  })
}

# Mission 190 - vrai si la strate affichee ne contient aucun pixel ICD (carte
# decoupee dont tous les pixels sont NA). Sans decoupe (`aoi` NULL) : jamais.
.icd_strate_sans_pixel <- function(r, aoi) {
  if (is.null(r) || is.null(aoi)) return(FALSE)
  n <- attr(r, "n_pixels_icd")
  !is.null(n) && !is.na(n) && n == 0L
}

# Mission 190 - le point (lng, lat) est-il dans la strate affichee ? `aoi` NULL
# (strate = zone du calcul) : oui. Erreur de geometrie : on laisse passer.
.icd_point_dans_strate <- function(aoi, lng, lat) {
  if (is.null(aoi)) return(TRUE)
  tryCatch({
    pt <- sf::st_sfc(sf::st_point(c(lng, lat)), crs = 4326)
    pt <- sf::st_transform(pt, sf::st_crs(aoi))
    length(sf::st_intersects(pt, sf::st_union(sf::st_geometry(aoi)))[[1]]) > 0L
  }, error = function(e) TRUE)
}

# Mission 186 - bouton plein ecran de la fenetre des graphiques d'un pixel.
.icd_bouton_plein_ecran <- function(titre) {
  htmltools::tags$button(
    type = "button",
    class = "btn btn-sm btn-outline-secondary icd-plein-ecran",
    style = paste("position: absolute; top: 0.75rem;",
                  "right: 0.75rem; z-index: 2;"),
    title = titre,
    onclick = paste0(
      "this.closest('.modal-dialog').classList.toggle('modal-fullscreen');",
      "setTimeout(function(){window.dispatchEvent(new Event('resize'));},250);"),
    bsicons::bs_icon("arrows-fullscreen"))
}

# Plein ecran : les deux graphiques se partagent la hauteur de la fenetre.
.ICD_CSS_PLEIN_ECRAN <- paste0(
  ".modal-fullscreen .icd-pixel-g{height:calc((100vh - 250px) / 2) !important;}",
  ".modal-fullscreen .icd-pixel-g .plotly{height:100% !important;}")

# Mission 186 - fenetre des graphiques d'un pixel ICD, avec le bouton plein ecran
# (parite FAST et FORDEAD).
.icd_modal_pixel <- function(titre, entete, note, ns, i18n, source_ui = NULL) {
  shiny::modalDialog(
    title = htmltools::tagList(
      htmltools::span(titre),
      .icd_bouton_plein_ecran(i18n$t("icd_pixel_plein_ecran"))),
    size = "xl", easyClose = TRUE,
    footer = shiny::modalButton(i18n$t("close")),
    htmltools::tags$style(htmltools::HTML(.ICD_CSS_PLEIN_ECRAN)),
    htmltools::div(class = "small mb-2",
                   lapply(entete, function(l) htmltools::div(l)), note),
    shiny::radioButtons(
      ns("valeur"), i18n$t("icd_val_lbl"), inline = TRUE,
      choiceNames = list(i18n$t("icd_val_z"), i18n$t("icd_val_brut")),
      choiceValues = list("z", "brut"), selected = "z"),
    htmltools::div(
      class = "icd-pixel-g",
      plotly::plotlyOutput(ns("icd_g1"), height = "340px")),
    htmltools::div(
      class = "icd-pixel-g",
      plotly::plotlyOutput(ns("icd_g2"), height = "340px")),
    # Mission 187 : meme ligne "Source" que sous la carte.
    source_ui)
}

# Tableau croise FAST (lignes) x ICD (colonnes), en hectares.
.icd_table_croisement <- function(cr, i18n) {
  tab <- stats::xtabs(surface_ha ~ fast + icd, data = cr)
  ent <- htmltools::tags$tr(
    htmltools::tags$th(i18n$t("icd_cmp_fast_icd")),
    lapply(colnames(tab), function(j) htmltools::tags$th(
      class = "text-end", sprintf(i18n$t("icd_cmp_ent_icd"), j))))
  lignes <- lapply(rownames(tab), function(i) htmltools::tags$tr(
    htmltools::tags$th(sprintf(i18n$t("icd_cmp_ent_fast"), i)),
    lapply(colnames(tab), function(j) htmltools::tags$td(
      class = "text-end", format(round(tab[i, j], 2), nsmall = 2)))))
  htmltools::tags$table(
    class = "table table-sm table-bordered w-auto",
    htmltools::tags$thead(ent), htmltools::tags$tbody(lignes))
}

# Rendu du bloc de comparaison a partir du resultat du coeur.
.icd_rendu_comparaison <- function(cmp, i18n) {
  if (is.null(cmp)) return(NULL)
  if (!identical(cmp$statut, "ok")) {
    return(htmltools::div(
      class = "alert alert-info mt-2",
      i18n$t(paste0("icd_cmp_", cmp$statut))))
  }
  se <- cmp$surface_egale
  pct <- function(x) sprintf("%.1f %%", 100 * x)
  htmltools::tagList(
    .icd_table_croisement(cmp$croisement, i18n),
    htmltools::p(sprintf(i18n$t("icd_cmp_accord"), pct(cmp$accord_global),
                         format(round(cmp$kappa, 3), nsmall = 3))),
    htmltools::p(class = "small text-muted", i18n$t("icd_cmp_kappa_note")),
    if (!is.null(se)) htmltools::div(
      htmltools::tags$strong(i18n$t("icd_cmp_egale_titre")),
      htmltools::p(sprintf(i18n$t("icd_cmp_egale"), pct(se$part_alertee),
                           pct(se$accord),
                           format(round(se$kappa, 3), nsmall = 3))),
      htmltools::p(class = "small", sprintf(
        i18n$t("icd_cmp_egale_ha"), format(round(se$les_deux, 2), nsmall = 2),
        format(round(se$fast_seul, 2), nsmall = 2),
        format(round(se$icd_seul, 2), nsmall = 2))))
  )
}

#' @param id Module namespace id.
#' @param app_state Parent `reactiveValues` (`language`, `current_project`).
#' @param zone_id_r Reactive: the zone the ICD is computed on (`_tot`).
#' @param strate_id_r Reactive: the stratum displayed (mission 186). Presentation
#'   only: the `_tot` raster is clipped to its polygon, nothing is recomputed.
#'   Defaults to the zone of the calculation.
#' @param refresh_r Reactive bumped when a run ends.
#' @return invisible list of reactives (`obsolete`, `annee`).
#' @noRd
mod_monitoring_icd_server <- function(id, app_state, zone_id_r,
                                      refresh_r = shiny::reactive(0L),
                                      strate_id_r = zone_id_r) {
  shiny::moduleServer(id, function(input, output, session) {

    i18n_r <- shiny::reactive(get_i18n(app_state$language %||% "fr"))

    zone_r <- shiny::reactive({
      z <- suppressWarnings(as.integer(zone_id_r()))
      if (length(z) != 1L || is.na(z)) NA_integer_ else z
    })

    # Mission 109 : les resultats sont dans `icd_<source>` (source du projet, sinon
    # defaut de l'ICD). Ne cree rien. Le coeur ne se replie pas sur l'autre source
    # pour l'ICD : un run replie sur Sen2Cor depuis THEIA n'est pas affiche ici.
    result_dir_r <- shiny::reactive({
      refresh_r()
      proj <- app_state$current_project
      .source_s2_dossier_methode("icd", proj$path, project_source_s2(proj$metadata))
    })

    output$source_s2 <- shiny::renderUI({
      refresh_r()
      z <- zone_r()
      proj <- app_state$current_project
      if (is.null(proj) || is.na(z)) return(NULL)
      .source_s2_ligne_ui(.source_s2_info_projet("icd", proj, z), i18n_r())
    })

    annees_r <- shiny::reactive({
      refresh_r()
      rd <- result_dir_r(); z <- zone_r()
      if (is.null(rd) || is.na(z)) return(NULL)
      icd_annees_disponibles(rd, z)
    })

    # L'option de repli a-t-elle change depuis le dernier calcul ?
    repli_obsolete_r <- shiny::reactive({
      refresh_r()
      rd <- result_dir_r(); z <- zone_r()
      if (is.null(rd) || is.na(z)) return(FALSE)
      icd_repli_obsolete(rd, z, project_icd_repli(app_state$current_project$metadata))
    })

    # Les poids du projet ont-ils change depuis le dernier calcul ?
    obsolete_r <- shiny::reactive({
      refresh_r()
      rd <- result_dir_r(); z <- zone_r()
      if (is.null(rd) || is.na(z)) return(FALSE)
      icd_poids_obsoletes(rd, z, project_icd_poids(app_state$current_project$metadata))
    })

    output$controls <- shiny::renderUI({
      i18n <- i18n_r()
      a <- annees_r()
      if (is.null(a)) {
        return(htmltools::p(class = "text-muted small mb-0",
                            i18n$t("icd_carte_vide_corps")))
      }
      etiq <- as.character(a$annees)
      etiq[a$annees %in% a$provisoire] <- sprintf(
        "%d (%s)", a$provisoire, i18n$t("icd_provisoire"))
      choix <- stats::setNames(as.character(a$annees), etiq)
      cur <- shiny::isolate(input$annee)
      sel <- if (!is.null(cur) && cur %in% choix) cur else utils::tail(choix, 1L)
      htmltools::tagList(
        shiny::selectInput(session$ns("annee"), i18n$t("icd_annee_lbl"),
                           choices = choix, selected = sel),
        shiny::sliderInput(session$ns("opacity"), i18n$t("icd_opacite"),
                           min = 0, max = 1, value = 0.8, step = 0.05),
        htmltools::hr(),
        shiny::actionButton(session$ns("cmp_run"), i18n$t("icd_cmp_btn"),
                            icon = bsicons::bs_icon("bar-chart"),
                            class = "btn-outline-primary btn-sm w-100")
      )
    })

    # Mission 114 : la lecture de la carte est differee apres le flush
    # (`onFlushed`) pour que le message " chargement " parte au client avant
    # le travail long ; `loading` le porte, comme `loading_overlay` des
    # cartes pixel.
    raster_rv <- shiny::reactiveVal(NULL)
    origine_rv <- shiny::reactiveVal(NULL)
    loading <- shiny::reactiveVal(FALSE)
    # Mission 186 : `raster_rv` garde la carte `_tot` NON decoupee ; `raster_r`
    # en est la vue decoupee a la strate du menu (parite FAST), comptes compris.
    aoi_r <- shiny::reactive({
      strate <- strate_id_r(); run <- zone_id_r()
      proj <- app_state$current_project
      if (is.null(proj) || is.null(proj$path)) return(NULL)
      sel <- suppressWarnings(as.integer(strate))
      if (length(sel) != 1L || is.na(sel) ||
          identical(sel, suppressWarnings(as.integer(run)))) return(NULL)
      con <- get_monitoring_db_connection(project = proj, read_only = TRUE)
      if (is.null(con)) return(NULL)
      on.exit(close_monitoring_db_connection(con), add = TRUE)
      .fast_stratum_aoi(con, strate, run)
    })
    raster_r <- shiny::reactive(.icd_clip_strate(raster_rv(), aoi_r()))
    voisins_r <- shiny::reactive(
      .icd_contour_voisins(.icd_clip_strate(origine_rv(), aoi_r())))

    shiny::observeEvent(
      list(refresh_r(), result_dir_r(), zone_r(), input$annee), {
        rd <- result_dir_r(); z <- zone_r(); an <- input$annee
        if (is.null(rd) || is.na(z) || is.null(an) || !nzchar(an)) {
          loading(FALSE)
          raster_rv(NULL)
          origine_rv(NULL)
          return()
        }
        loading(TRUE)
        session$onFlushed(function() {
          on.exit(loading(FALSE), add = TRUE)
          shiny::isolate({
            origine_rv(icd_lire_origine(z, an, rd))
            raster_rv(icd_lire_carte(z, an, rd))
          })
        }, once = TRUE)
      }, ignoreNULL = FALSE)

    output$overlay <- shiny::renderUI({
      i18n <- i18n_r()
      if (isTRUE(loading())) {
        return(htmltools::div(
          class = "position-absolute top-50 start-50 translate-middle",
          style = paste("z-index: 1000; padding: 12px 18px;",
                        "background: rgba(255,255,255,0.85);",
                        "border-radius: 6px;",
                        "box-shadow: 0 2px 6px rgba(0,0,0,0.15);"),
          shiny::icon("gear", class = "fa-spin me-2"),
          i18n$t("icd_carte_chargement")))
      }
      msg <- if (is.null(raster_r())) {
        list(t = "icd_carte_vide_titre", b = "icd_carte_vide_corps")
      } else if (.icd_strate_sans_pixel(raster_r(), aoi_r())) {
        # Mission 190 : strate sans aucun pixel ICD, comme l'etat " strate sans
        # alerte " de la mission 022 : un message, pas un raster tout NA.
        list(t = "icd_strate_sans_pixel_titre", b = "icd_strate_sans_pixel_corps")
      } else NULL
      if (is.null(msg)) return(NULL)
      htmltools::div(
        style = paste("position: absolute; inset: 0; z-index: 500;",
                      "background: #fff; display: flex; align-items: center;",
                      "justify-content: center;"),
        htmltools::div(
          class = "p-4 text-center text-muted",
          bsicons::bs_icon("hourglass-split", class = "fs-1 d-block mx-auto mb-3"),
          htmltools::h5(class = "mt-3", i18n$t(msg$t)),
          htmltools::p(class = "mb-0", i18n$t(msg$b))))
    })

    # Poids modifies depuis le calcul : la carte reste visible (c'est celle du
    # dernier calcul), un bandeau dit de relancer.
    bandeau_r <- shiny::reactive({
      cles <- c(if (isTRUE(obsolete_r())) "icd_poids_modifies",
                if (isTRUE(repli_obsolete_r())) "icd_repli_modifie")
      if (!length(cles)) return(NULL)
      htmltools::tagList(lapply(cles, function(k) htmltools::div(
        class = "alert alert-warning py-2 mb-2",
        bsicons::bs_icon("exclamation-triangle", class = "me-1"),
        i18n_r()$t(k))))
    })

    # Coupes rases : retirees ou non au dernier calcul (dit par le temoin).
    .note_coupes <- function() {
      rd <- result_dir_r(); z <- zone_r()
      if (is.null(rd) || is.na(z)) return(NULL)
      if (isFALSE(icd_coupes_retirees(rd, z)))
        htmltools::p(class = "small text-muted mb-0",
                     i18n_r()$t("icd_coupes_non_retirees"))
      else {
        src <- icd_source_coupes(rd, z)
        nom <- switch(if (is.na(src)) "" else src,
                      sufosat = "SUFOSAT (CC BY-NC 4.0)",
                      nemetonsar = "nemetonsar")
        alerte <- function(cle) htmltools::p(class = "small text-warning mb-0",
                                             i18n_r()$t(cle))
        if (!is.null(nom)) htmltools::tagList(
          htmltools::p(class = "small text-muted mb-0",
                       sprintf(i18n_r()$t("icd_coupes_source"), nom)),
          if (identical(src, "sufosat") && project_coupes_source(
            app_state$current_project$metadata) == "nemetonsar")
            alerte("icd_a_refaire"),
          if (identical(icd_feux(rd, z), .FEUX_PANNE))
            alerte("coupes_feux_non_retires"))
      }
    }

    # Pixels sans ICD : combien et pourquoi.
    output$sans_icd <- shiny::renderUI({
      r <- raster_r()
      if (is.null(r)) return(NULL)
      n <- attr(r, "n_pixels_sans_icd"); tot <- attr(r, "n_pixels_zone")
      if (is.null(n) || is.na(n)) return(NULL)
      htmltools::tagList(
        htmltools::p(class = "small text-muted mt-2 mb-0",
                     sprintf(i18n_r()$t("icd_sans_icd"),
                             format(as.integer(n), big.mark = " "),
                             format(as.integer(tot), big.mark = " "))),
        if (!is.null(voisins_r())) htmltools::p(
          class = "small text-muted mb-0",
          sprintf(i18n_r()$t("icd_voisins_compte"),
                  format(voisins_r()$n, big.mark = " "))),
        .note_coupes())
    })

    output$map <- leaflet::renderLeaflet({
      proj <- app_state$current_project
      ugf <- shiny::isolate(.ugf_for_overlay(proj))
      map <- leaflet::leaflet() |>
        leaflet::addProviderTiles("OpenStreetMap", group = "OSM") |>
        leaflet::addProviderTiles("Esri.WorldImagery", group = "Satellite") |>
        leaflet::addMapPane("nemetonRaster", zIndex = 250) |>
        leaflet::addLayersControl(
          baseGroups = c("OSM", "Satellite"), overlayGroups = "UGF",
          options = leaflet::layersControlOptions(collapsed = TRUE))
      if (!is.null(ugf)) {
        map <- leaflet::addPolygons(map, data = ugf, group = "UGF",
                                    color = "#1f78b4", weight = 2, opacity = 0.9,
                                    fillOpacity = 0)
        bb <- tryCatch(sf::st_bbox(ugf), error = function(e) NULL)
        if (!is.null(bb)) {
          map <- leaflet::fitBounds(map, bb[["xmin"]], bb[["ymin"]],
                                    bb[["xmax"]], bb[["ymax"]])
        }
      }
      map
    })

    # Couche du niveau + legende, redessinees par proxy.
    shiny::observe({
      r <- raster_r(); i18n <- i18n_r()
      op <- suppressWarnings(as.numeric(input$opacity %||% 0.8))
      proxy <- leaflet::leafletProxy("map") |>
        leaflet::clearGroup("icd") |> leaflet::removeControl("legend_icd")
      if (is.null(r)) return(proxy)
      # Mission 190 : pas d'addRasterImage d'un raster entierement NA.
      if (.icd_strate_sans_pixel(r, aoi_r())) return(proxy)
      cols <- .ICD_COULEURS_NIVEAUX
      pal <- leaflet::colorFactor(unname(cols), levels = as.integer(names(cols)),
                                  na.color = "transparent")
      proxy <- leaflet::addRasterImage(
        proxy, x = r, colors = pal, opacity = op, method = "ngb",
        project = TRUE, group = "icd",
        options = leaflet::gridOptions(pane = "nemetonRaster"))
      # Sans UGF pour cadrer la carte, on cadre sur l'emprise du resultat.
      if (is.null(.ugf_for_overlay(shiny::isolate(app_state$current_project)))) {
        bb <- tryCatch(
          sf::st_bbox(sf::st_transform(sf::st_as_sfc(sf::st_bbox(r)), 4326)),
          error = function(e) NULL)
        if (!is.null(bb)) {
          proxy <- leaflet::fitBounds(proxy, bb[["xmin"]], bb[["ymin"]],
                                      bb[["xmax"]], bb[["ymax"]])
        }
      }
      leaflet::addLegend(
        proxy, position = "bottomright", colors = unname(cols),
        labels = vapply(0:4, function(k) i18n$t(paste0("icd_niv_", k)), character(1)),
        title = i18n$t("icd_legende_titre"), opacity = op, layerId = "legend_icd")
    })

    # Contour des pixels dont la normale est tiree des voisins : la couleur du
    # niveau reste lisible dessous.
    shiny::observe({
      v <- voisins_r(); i18n <- i18n_r()
      proxy <- leaflet::leafletProxy("map") |>
        leaflet::clearGroup("icd_voisins") |>
        leaflet::removeControl("legend_icd_voisins")
      if (is.null(v)) return(proxy)
      proxy |>
        leaflet::addPolygons(data = v$contour, group = "icd_voisins", fill = FALSE,
                             color = .ICD_COULEUR_VOISINS, weight = 2.5,
                             opacity = 0.9,
                             options = leaflet::pathOptions(interactive = FALSE)) |>
        leaflet::addLegend(position = "bottomright", colors = .ICD_COULEUR_VOISINS,
                           labels = i18n$t("icd_voisins_legende"), opacity = 1,
                           layerId = "legend_icd_voisins")
    })

    shiny::outputOptions(output, "controls", suspendWhenHidden = FALSE)
    shiny::outputOptions(output, "map", suspendWhenHidden = FALSE)
    shiny::outputOptions(output, "overlay", suspendWhenHidden = FALSE)

    # --- Clic : modale a deux graphiques ---------------------------------
    shiny::observeEvent(input$map_click, {
      i18n <- i18n_r()
      rd <- result_dir_r(); z <- zone_r()
      if (is.null(rd) || is.na(z) || is.null(raster_r())) return()
      lat <- input$map_click$lat; lng <- input$map_click$lng
      if (is.null(lat) || is.null(lng)) return()
      # Mission 190 : un clic hors de la strate affichee est ignore, avec un message.
      if (!.icd_point_dans_strate(aoi_r(), lng, lat)) {
        shiny::showNotification(i18n$t("icd_clic_hors_strate"),
                                type = "warning", duration = 8)
        return()
      }
      # Mission 114 : message " calcul en cours " affiche tout de suite, le
      # calcul part apres le flush ; `on.exit` le retire quoi qu'il arrive
      # (succes, pixel hors grille, erreur de lecture).
      nid <- session$ns("icd_pixel_loading")
      shiny::showNotification(i18n$t("monitoring_pixel_map_computing"),
                              id = nid, type = "message", duration = NULL)
      session$onFlushed(function() {
        on.exit(shiny::removeNotification(nid, session = session), add = TRUE)
        shiny::isolate({
          s <- icd_lire_pixel(z, lng, lat, rd)
          if (is.null(s)) {
            shiny::showNotification(i18n$t("icd_pixel_hors_grille"),
                                    type = "warning", duration = 8)
            return()
          }
          annee <- suppressWarnings(as.integer(input$annee))
          titre <- sprintf(i18n$t("icd_modal_titre"), round(lat, 5), round(lng, 5))
          if (is.na(s$essence)) {
            shiny::showModal(shiny::modalDialog(
              title = titre, easyClose = TRUE,
              footer = shiny::modalButton(i18n$t("close")),
              htmltools::p(i18n$t("icd_pas_icd"))))
            return()
          }
          output$icd_g1 <- plotly::renderPlotly(
            plotly::config(plot_icd_indices(s, input$valeur %||% "z", i18n_r()),
                           responsive = TRUE))
          output$icd_g2 <- plotly::renderPlotly(
            plotly::config(plot_icd_composite(s, i18n_r()), responsive = TRUE))
          entete <- icd_entete_pixel(s, annee, i18n)
          shiny::showModal(.icd_modal_pixel(
            titre, entete, .note_coupes(), session$ns, i18n,
            source_ui = .source_s2_ligne_ui(
              .source_s2_info_projet("icd", app_state$current_project, z),
              i18n)))
        })
      }, once = TRUE)
    })

    # --- Comparaison avec FAST (a la demande) ----------------------------
    cmp_r <- shiny::reactiveVal(NULL)
    shiny::observeEvent(list(input$annee, zone_r(), refresh_r()),
                        cmp_r(NULL), ignoreInit = TRUE)

    shiny::observeEvent(input$cmp_run, {
      i18n <- i18n_r()
      rd <- result_dir_r(); z <- zone_r()
      proj <- app_state$current_project
      if (is.null(rd) || is.na(z) || is.null(input$annee)) return()
      con <- get_monitoring_db_connection(project = proj, read_only = TRUE)
      nid <- session$ns("icd_cmp_calcul")
      shiny::showNotification(i18n$t("icd_cmp_calcul"), id = nid,
                              type = "message", duration = NULL)
      annee <- input$annee
      session$onFlushed(function() {
        on.exit({
          shiny::removeNotification(nid, session = session)
          if (!is.null(con)) close_monitoring_db_connection(con)
        }, add = TRUE)
        # Mission 187 : les bandes FAST de la comparaison sont celles de la
        # source de la carte ICD (aucun repli sur l'autre source) ; sans scene
        # dans cette source, un message, pas l'autre source.
        src_icd <- .source_s2_declaree("icd", project_source_s2(proj$metadata))
        bandes <- .source_s2_bandes_de_source(proj$path, src_icd)
        if (is.null(bandes)) {
          # Message propre au tableau (pas un mot de "serie"), dans la zone
          # de comparaison.
          shiny::isolate(cmp_r(list(statut = "sans_scene", source = src_icd)))
          return()
        }
        shiny::isolate(
          cmp_r(icd_comparer_fast(z, annee, rd, con = con,
                                  cache_dir = bandes$dossier)))
      }, once = TRUE)
    })

    output$comparaison <- shiny::renderUI({
      i18n <- i18n_r()
      cmp <- cmp_r()
      if (is.null(cmp)) return(NULL)
      proj <- app_state$current_project
      if (identical(cmp$statut, "sans_scene")) {
        return(htmltools::div(
          class = "mt-3",
          htmltools::h6(i18n$t("icd_cmp_titre")),
          htmltools::p(class = "small text-warning-emphasis",
                       sprintf(i18n$t("icd_cmp_sans_scene"),
                               .source_s2_nom(cmp$source, i18n)))))
      }
      htmltools::div(
        class = "mt-3",
        htmltools::h6(i18n$t("icd_cmp_titre")),
        # Mission 190 : la comparaison est calculee par le coeur sur `_tot` ;
        # on le dit quand la strate affichee est une autre surface.
        if (!is.null(aoi_r())) htmltools::p(
          class = "small fst-italic text-muted mb-1",
          i18n$t("icd_cmp_surface_totale")),
        .icd_rendu_comparaison(cmp, i18n),
        # Mission 187 : meme ligne "Source" que sous la carte.
        if (!is.null(proj) && !is.null(proj$path))
          .source_s2_ligne_ui(
            .source_s2_info_projet("icd", proj, zone_r()), i18n))
    })

    invisible(list(bandeau = bandeau_r, obsolete = obsolete_r, annee = shiny::reactive(input$annee),
                   result_dir = result_dir_r, comparaison = cmp_r))
  })
}

# Dispatcher des evenements de progression du calcul : `s2:*` (telechargement
# des scenes) et `icd:*` (composites, anomalies, annees, alertes). Meme contrat
# que `.reconfort_handle_progress_event()` : effets de bord seuls, `on_msg`
# alimente le chrono, les evenements tardifs d'un run arrete sont ignores et
# les evenements terminaux retirent toujours le toast.
.icd_handle_progress_event <- function(ev, session, i18n, start = NULL,
                                       on_msg = NULL, est_actif = NULL) {
  current <- as.character(ev$current %||% "")
  persistants <- c("s2:scene", "s2:scene_cached", "icd:composite",
                   "icd:anomalies", "icd:annuel", "icd:alertes",
                   "icd:composite_incomplet")
  if (.evenement_tardif(est_actif, current, persistants)) {
    return(invisible(NULL))
  }
  # Mois incomplet (trop de scenes en echec) : avertissement a part, le toast de
  # progression continue. Le coeur refera ce mois au prochain lancement.
  if (identical(current, "icd:composite_incomplet")) {
    shiny::showNotification(
      sprintf(i18n$t("icd_mois_incomplet"), as.integer(ev$mois %||% 0L),
              as.integer(ev$annee %||% 0L), as.integer(ev$n_echecs %||% 0L),
              as.integer(ev$n_scenes %||% 0L)),
      id = session$ns("icd_incomplet"), type = "warning", duration = 15)
    return(invisible(NULL))
  }
  msg <- switch(
    current,
    "s2:scene" = , "s2:scene_cached" = i18n$t(
      "icd_phase_scenes", n = as.integer(ev$completed %||% 0L),
      total = as.integer(ev$total %||% 0L)),
    "icd:composite" = i18n$t(
      "icd_phase_composites", n = as.integer(ev$completed %||% 0L),
      total = as.integer(ev$total %||% 0L)),
    "icd:anomalies" = i18n$t("icd_phase_anomalies"),
    "icd:annuel"    = i18n$t("icd_phase_annuel", annee = as.integer(ev$annee %||% 0L)),
    "icd:alertes"   = i18n$t("icd_phase_alertes"),
    NULL)
  if (!is.null(msg)) {
    if (is.function(on_msg)) on_msg(msg)
    shiny::showNotification(
      .monitoring_spinning_msg(msg, start),
      id = session$ns("icd_progress"), type = "message",
      duration = NULL, closeButton = FALSE)
    return(invisible(NULL))
  }
  if (current %in% c("icd:complete", "icd:cancelled", "icd:error")) {
    if (is.function(on_msg)) on_msg(NULL)
    shiny::removeNotification(session$ns("icd_progress"))
  }
  invisible(NULL)
}
