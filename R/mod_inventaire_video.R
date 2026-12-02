# mod_inventaire_video.R - Terrain > Inventaire video (brief groma 2026-10-12)
#
# Trois blocs : Preparer (projet QField de l'inventaire video), Suivre (etat des
# placettes sur le serveur Groma) et Integrer (retour terrain + resultats
# definitifs dans `data/field_data.gpkg`). Aucune logique metier : tout passe
# par `R/service_inventaire_video.R`, qui appelle le coeur.

# Declinaison magnetique facultative : vide, Groma la calcule a la placette
# avec le modele WMM2025 qu'il embarque (brief nemeton du 2026-10-16).

#' Video inventory sub-tab - UI
#'
#' @param id Module namespace ID.
#' @return Shiny UI.
#' @noRd
mod_inventaire_video_ui <- function(id) {
  ns <- shiny::NS(id)
  i18n <- get_i18n(get_app_options()$language %||% "fr")

  htmltools::tagList(shiny::uiOutput(ns("coeur_absent")), bslib::accordion(
    id = ns("blocs"),
    multiple = TRUE,
    bslib::accordion_panel(
      title = i18n$t("video_bloc_preparer"),
      value = "preparer",
      icon = bsicons::bs_icon("qr-code"),
      bslib::layout_columns(
        col_widths = c(5, 7),
        htmltools::div(
          # Rayon, diametre minimal, unite d'azimut et declinaison : regles
          # une fois par massif dans Parametres > Sources & parametres ; la
          # vue n'en garde qu'un rappel.
          shiny::uiOutput(ns("params_rappel")),
          shiny::checkboxInput(ns("lidar"), i18n$t("video_avec_lidar"), value = TRUE),
          shiny::uiOutput(ns("lidar_info")),
          shiny::uiOutput(ns("cvat_info")),
          shiny::checkboxInput(ns("calibration"), i18n$t("video_cal_case"),
                               value = FALSE),
          # Campagne de calibration du LiDAR : le plan est tire par le coeur
          # (mission 141). Cochee, elle porte l'action principale de la vue.
          shiny::conditionalPanel(
            condition = "input.calibration", ns = ns,
            shiny::fileInput(ns("cal_type"), i18n$t("video_cal_type"),
                             accept = c(".tif", ".tiff", "image/tiff"),
                             buttonLabel = i18n$t("field_ingest_browse"),
                             placeholder = i18n$t("field_ingest_placeholder")),
            shiny::fileInput(ns("cal_hauteur"), i18n$t("video_cal_hauteur"),
                             accept = c(".tif", ".tiff", "image/tiff"),
                             buttonLabel = i18n$t("field_ingest_browse"),
                             placeholder = i18n$t("field_ingest_placeholder")),
            shiny::uiOutput(ns("cal_hauteur_info")),
            shiny::fileInput(ns("cal_h_pot"), i18n$t("video_cal_h_pot"),
                             accept = c(".tif", ".tiff", "image/tiff"),
                             buttonLabel = i18n$t("field_ingest_browse"),
                             placeholder = i18n$t("field_ingest_placeholder")),
            shiny::uiOutput(ns("calibration_champs")),
            shiny::actionButton(ns("calibration_generer"), i18n$t("video_cal_generer"),
                                icon = bsicons::bs_icon("phone"),
                                class = "btn-primary w-100 mb-2")
          ),
          shiny::conditionalPanel(
            condition = "!input.calibration", ns = ns,
            shiny::actionButton(ns("generer"), i18n$t("video_generer"),
                                icon = bsicons::bs_icon("phone"),
                                class = "btn-primary w-100 mb-2")
          ),
          shiny::uiOutput(ns("progression_info")),
          shiny::uiOutput(ns("telechargement")),
          # Liste des placettes sous le bouton (Pascal, 2026-11-25) : la
          # colonne de droite garde la carte seule.
          shiny::uiOutput(ns("placettes_ui"))
        ),
        htmltools::div(
          shiny::uiOutput(ns("carte_ui"))
        )
      )
    ),
    bslib::accordion_panel(
      title = i18n$t("video_bloc_suivre"),
      value = "suivre",
      icon = bsicons::bs_icon("cloud-arrow-up"),
      shiny::uiOutput(ns("serveur_info")),
      shiny::actionButton(ns("actualiser"), i18n$t("video_actualiser"),
                          icon = bsicons::bs_icon("arrow-clockwise"),
                          class = "btn-outline-secondary mb-2"),
      shiny::uiOutput(ns("etats"))
    ),
    bslib::accordion_panel(
      title = i18n$t("video_bloc_integrer"),
      value = "integrer",
      icon = bsicons::bs_icon("box-arrow-in-down"),
      bslib::layout_columns(
        col_widths = c(5, 7),
        htmltools::div(
          shiny::fileInput(ns("gpkg_terrain"), i18n$t("video_gpkg_terrain"),
                           accept = c(".gpkg", "application/geopackage+sqlite3",
                                      "application/octet-stream"),
                           buttonLabel = i18n$t("field_ingest_browse"),
                           placeholder = i18n$t("field_ingest_placeholder")),
          shiny::actionButton(ns("recuperer"), i18n$t("video_recuperer_resultats"),
                              icon = bsicons::bs_icon("cloud-download"),
                              class = "btn-outline-secondary w-100 mb-2"),
          shiny::fileInput(ns("gpkg_resultats"), i18n$t("video_resultats_serveur"),
                           multiple = TRUE,
                           accept = c(".gpkg", "application/geopackage+sqlite3",
                                      "application/octet-stream"),
                           buttonLabel = i18n$t("field_ingest_browse"),
                           placeholder = i18n$t("field_ingest_placeholder")),
          shiny::uiOutput(ns("resultats_info")),
          shiny::actionButton(ns("integrer"), i18n$t("video_integrer"),
                              icon = bsicons::bs_icon("check2-circle"),
                              class = "btn-primary w-100")
        ),
        htmltools::div(
          shiny::uiOutput(ns("bilan")),
          shiny::uiOutput(ns("renvoi")))
      )
    )
  ))
}

#' Paint the plots on a map or a map proxy
#'
#' Solid green dot = selected, hollow grey-ish dot = deselected; the label is
#' the plot identifier.
#' @param m A leaflet map or proxy.
#' @param d Result of [video_carte_donnees()], or `NULL`.
#' @noRd
.peindre_placettes <- function(m, d) {
  if (is.null(d)) return(m)
  xy <- sf::st_coordinates(d)
  leaflet::addCircleMarkers(
    m, lng = xy[, 1], lat = xy[, 2], layerId = d$plot_id, group = "placettes",
    label = d$plot_id, radius = 8, weight = 2, color = "#1B6B1B",
    fillColor = ifelse(d$selectionnee, "#1B6B1B", "#FFFFFF"),
    fillOpacity = ifelse(d$selectionnee, 0.9, 0.05),
    opacity = ifelse(d$selectionnee, 1, 0.7),
    # Taille de l'infobulle : `.leaflet-tooltip` de custom.css, pas ici.
    labelOptions = leaflet::labelOptions(noHide = TRUE, direction = "top"))
}

#' Video inventory sub-tab - server
#'
#' @param id Module namespace ID.
#' @param app_state Shared reactiveValues (`current_project`, `language`).
#' @return A reactiveValues (`qgz`, `etats`, `resultats`, `integration`,
#'   `import`, `qgz_retour`, `envoi`), for tests.
#' @noRd
mod_inventaire_video_server <- function(id, app_state) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    i18n <- shiny::reactive(get_i18n(app_state$language %||% "fr"))
    rv <- shiny::reactiveValues(qgz = NULL, etats = NULL, resultats = NULL,
                                terrain = NULL, integration = NULL, import = NULL,
                                qgz_retour = NULL, envoi = NULL, srv = NULL)

    project_path <- shiny::reactive({
      p <- app_state$current_project
      if (is.null(p) || is.null(p$id)) return(NULL)
      tryCatch(get_project_path(p$id), error = function(e) NULL)
    })

    # Changement de projet : rien de l'ancien ne doit survivre (un .qgz ou une
    # integration d'un projet servis sous le nom d'un autre).
    # Seulement sur un VRAI changement : `load_project()` apres l'integration
    # reaffecte `current_project` sans changer de projet, et effacait le bilan.
    projet_vu <- NULL
    shiny::observeEvent(project_path(), {
      if (identical(project_path(), projet_vu)) return()
      projet_vu <<- project_path()
      rv$qgz <- NULL; rv$etats <- NULL; rv$resultats <- NULL
      rv$terrain <- NULL
      rv$integration <- NULL; rv$import <- NULL; rv$qgz_retour <- NULL
      rv$envoi <- NULL; rv$srv <- NULL
    }, ignoreNULL = FALSE)

    # Relu a chaque enregistrement signale par `samples_refresh` (le plan est
    # ecrit par mod_sampling ; le plan d'actions et la reGeneration
    # incrementent aussi ce compteur pour d'autres couches). La valeur ne
    # change que si le plan relu differe : une simple incrementation ne
    # remet ni la selection a " tout " ni la carte a zero.
    plan <- shiny::reactiveVal(NULL)
    shiny::observeEvent(list(project_path(), app_state$samples_refresh), {
      p <- video_placettes_plan(project_path())
      if (!identical(p, shiny::isolate(plan()))) plan(p)
    }, ignoreNULL = FALSE)
    params <- shiny::reactive(
      project_video_params(app_state$current_project$metadata))
    chm <- shiny::reactive({
      p <- app_state$current_project
      if (is.null(p) || is.null(p$id)) return(NULL)
      tryCatch(.project_chm(p$id), error = function(e) NULL)
    })
    serveur <- shiny::reactive(video_config_serveur(app_state$current_project$metadata))

    output$coeur_absent <- shiny::renderUI({
      if (video_coeur_disponible()) return(NULL)
      htmltools::div(class = "alert alert-warning small m-2",
                     i18n()$t("video_coeur_absent"))
    })

    # --- Preparer ------------------------------------------------------
    # Selection des placettes : la liste a cocher et la carte en sont deux
    # vues. `selection` suit la liste ; un clic sur la carte met la liste a
    # jour, qui renvoie la meme valeur (aller-retour sans effet).
    selection <- shiny::reactiveVal(character(0))
    liste_vue <- FALSE   # la liste a deja envoye une valeur (sinon NULL = pas encore rendue)
    shiny::observeEvent(plan(), {
      p <- plan()
      liste_vue <<- FALSE
      selection(if (is.null(p)) character(0) else as.character(p$plot_id))
    }, ignoreNULL = FALSE)
    shiny::observeEvent(input$placettes, {
      # NULL avant le premier rendu de la liste n'est pas " tout decoche " ;
      # apres, c'est bien une liste vide.
      if (is.null(input$placettes) && !liste_vue) return()
      liste_vue <<- TRUE
      sel <- as.character(input$placettes)
      if (!identical(sel, selection())) selection(sel)
    }, ignoreNULL = FALSE)

    output$params_rappel <- shiny::renderUI({
      tr <- i18n()
      pr <- params()
      decl <- if (is.na(pr$declinaison_deg)) tr$t("video_decl_auto")
              else format(pr$declinaison_deg)
      unite <- tr$t(if (identical(pr$unite_azimut, "gr")) "video_grades" else "video_degres")
      htmltools::div(
        class = "small text-muted mb-3",
        htmltools::p(class = "mb-1",
                     sprintf(tr$t("video_params_rappel"), format(pr$rayon_m),
                             format(pr$seuil_diam_cm), tolower(unite), decl)),
        htmltools::p(class = "mb-0 fst-italic", tr$t("video_params_modifier")))
    })

    output$placettes_ui <- shiny::renderUI({
      tr <- i18n()
      p <- plan()
      if (is.null(p)) {
        return(htmltools::div(class = "alert alert-info small",
                              tr$t("video_sans_plan")))
      }
      ids <- as.character(p$plot_id)
      shiny::checkboxGroupInput(ns("placettes"), tr$t("video_placettes"),
                                choices = ids, selected = ids, inline = TRUE)
    })

    # Carte des placettes : point vert plein = selectionnee, gris creux = non.
    carte_donnees <- shiny::reactive(video_carte_donnees(plan(), selection()))

    # La presence de la carte ne depend que du plan : lire `carte_donnees()`
    # ici detruirait et recreerait la carte (zoom perdu, clignotement) a chaque
    # case cochee ou clic.
    carte_presente <- shiny::reactive(
      !is.null(video_carte_donnees(plan(), character(0))))

    output$carte_ui <- shiny::renderUI({
      if (!carte_presente()) return(NULL)
      htmltools::tagList(
        htmltools::tags$label(class = "form-label fw-semibold",
                              i18n()$t("video_carte_titre")),
        leaflet::leafletOutput(ns("carte"), height = "70vh"),  # carte agrandie (Pascal, 2026-11-25)
        htmltools::tags$small(class = "text-muted d-block mb-2",
                              i18n()$t("video_carte_aide")))
    })

    output$carte <- leaflet::renderLeaflet({
      # Recree (cadrage, fond CVAT) quand le PROJET ou le PLAN change, jamais
      # quand seule la selection change : `plan()` et `project_path()` sont lus
      # ici sans isolate, la selection avec.
      p <- plan()
      pp <- project_path()
      ids <- if (is.null(p)) character(0) else as.character(p$plot_id)
      sel <- intersect(shiny::isolate(selection()), ids)
      # Selection d'un autre plan (observateur pas encore passe) : tout.
      if (!length(sel)) sel <- ids
      d <- video_carte_donnees(p, sel)
      m <- leaflet::leaflet() |>
        leaflet::addProviderTiles("OpenStreetMap", group = "OSM") |>
        leaflet::addProviderTiles("Esri.WorldImagery", group = "Satellite") |>
        leaflet::addMapPane("nemetonCvatBase", zIndex = 230)
      # Relief CVAT en fond s'il existe deja (jamais calcule ici).
      cvat_bg <- tryCatch(.acc_cvat_overlay_raster(pp),
                          error = function(e) NULL)
      if (!is.null(cvat_bg)) {
        grey <- leaflet::colorNumeric(grDevices::grey.colors(64, 0, 1),
                                      domain = c(0, 1), na.color = "transparent")
        m <- leaflet::addRasterImage(m, cvat_bg, colors = grey, opacity = 0.6,
          group = "Relief CVAT", maxBytes = 16 * 1024^2,
          options = leaflet::gridOptions(pane = "nemetonCvatBase"))
      }
      m <- leaflet::addLayersControl(
        m, baseGroups = c("OSM", "Satellite"),
        overlayGroups = if (!is.null(cvat_bg)) "Relief CVAT" else NULL,
        options = leaflet::layersControlOptions(collapsed = TRUE))
      if (!is.null(d)) {
        bb <- as.numeric(sf::st_bbox(d))
        m <- leaflet::fitBounds(m, bb[1], bb[2], bb[3], bb[4])
      }
      # Marqueurs de la selection initiale peints ici : le proxy part dans le
      # meme flush que le rendu de la carte, avant que le widget existe.
      .peindre_placettes(m, d)
    })

    # Marqueurs repeints par proxy : la carte ne se recree pas a chaque clic.
    shiny::observe({
      d <- carte_donnees()
      if (is.null(d)) return()
      prox <- leaflet::leafletProxy("carte", session) |>
        leaflet::clearGroup("placettes")
      .peindre_placettes(prox, d)
    })

    shiny::observeEvent(input$carte_marker_click, {
      p <- plan()
      if (is.null(p)) return()
      nouvelle <- video_basculer_selection(selection(), input$carte_marker_click$id,
                                           as.character(p$plot_id))
      selection(nouvelle)
      shiny::updateCheckboxGroupInput(session, "placettes", selected = nouvelle)
    })

    shiny::observeEvent(chm(), {
      ok <- !is.null(chm())
      if (!ok) shiny::updateCheckboxInput(session, "lidar", value = FALSE)
      session$sendCustomMessage("nemetonSetDisabled",
                                list(id = ns("lidar"), disabled = !ok))
    }, ignoreNULL = FALSE)

    output$lidar_info <- shiny::renderUI({
      if (!is.null(chm())) return(NULL)
      htmltools::p(class = "text-muted small fst-italic",
                   i18n()$t("video_lidar_absent"))
    })

    dev_path <- tryCatch(
      if (isTRUE(pkgload::is_dev_package("nemetonshiny")))
        find.package("nemetonshiny") else NULL,
      error = function(e) NULL)

    # --- Relief CVAT : dit s'il sera joint, et le calcule s'il manque ---------
    # Calcul en tache de fond, sur le seul MNT LiDAR HD natif, au meme patron
    # que l'onglet Accessibilite. Il part a l'arrivee sur cette vue (jamais au
    # simple chargement d'un projet depuis un autre onglet). Le bouton
    # " Generer " reste utilisable : un projet genere pendant le calcul part sans
    # relief, et la ligne d'etat le dit (le bloquer ferait attendre quelques
    # minutes un forestier qui n'en a pas besoin).
    cvat_en_cours <- shiny::reactiveVal(FALSE)
    cvat_echec <- shiny::reactiveVal(FALSE)
    # Le coeur a refuse le CVAT du projet (codage inconnu) : le projet genere
    # est parti sans relief, alors que le fichier existe toujours.
    cvat_refuse <- shiny::reactiveVal(FALSE)
    cvat_maj <- shiny::reactiveVal(0L)

    cvat_task <- shiny::ExtendedTask$new(
      function(mnt_path, aoi, buffer_m, dev, app_opts) {
        if (requireNamespace("future", quietly = TRUE)) {
          plan_classes <- class(future::plan())
          if (!any(c("multisession", "multicore", "cluster") %in% plan_classes)) {
            .ensure_async_plan()
          }
        }
        promises::future_promise({
          on.exit(utils::getFromNamespace(".release_worker_memory", "nemetonshiny")(), add = TRUE)
          if (!is.null(dev) && requireNamespace("pkgload", quietly = TRUE)) {
            pkgload::load_all(dev, quiet = TRUE)
          } else {
            loadNamespace("nemetonshiny")
          }
          options(nemeton.app_options = app_opts)
          asNamespace("nemetonshiny")$video_cvat_calculer(
            mnt_path, aoi = aoi, buffer_m = buffer_m)
        }, seed = TRUE)
      })

    cvat_aoi <- function() {
      tryCatch(.resolve_project_aoi_2154(app_state$current_project),
               error = function(e) NULL)
    }
    cvat_buffer <- function() {
      .acc_buffer_m(project_accessibility_params(
        app_state$current_project$metadata)$buffer_m)
    }
    cvat_plan <- function() {
      video_cvat_plan(project_path(), cvat_aoi(), cvat_buffer())
    }

    # Changement de projet : l'etat du calcul de l'ancien ne vaut plus.
    # Projet du calcul lance : sa fin ne vaut que pour lui. Un changement de
    # projet remet l'etat a zero (la fin du calcul de A ne doit pas etre
    # attribuee a B).
    cvat_projet <- NULL
    shiny::observeEvent(project_path(), {
      if (!identical(project_path(), cvat_projet) && shiny::isolate(cvat_en_cours())) {
        shiny::removeNotification(ns("cvat_calcul"), session = session)
      }
      cvat_en_cours(FALSE)
      cvat_echec(FALSE)
      cvat_refuse(FALSE)
    }, ignoreNULL = FALSE)

    shiny::observeEvent(
      list(app_state$active_main_tab, app_state$active_terrain_tab, project_path()), {
        on_tab <- identical(app_state$active_main_tab, "terrain") &&
          identical(app_state$active_terrain_tab, "inventaire_video")
        if (!on_tab || is.null(project_path())) return()
        if (shiny::isolate(cvat_en_cours()) || shiny::isolate(cvat_echec())) return()
        if (identical(cvat_task$status(), "running")) return()
        pl <- cvat_plan()
        if (!identical(pl$etat, "a_calculer")) return()
        cvat_en_cours(TRUE)
        cvat_projet <<- project_path()
        shiny::showNotification(i18n()$t("video_cvat_toast"), type = "message",
                                duration = NULL, closeButton = FALSE,
                                id = ns("cvat_calcul"), session = session)
        tryCatch(video_lancer_cvat(cvat_task, pl, cvat_aoi(), dev_path),
                 error = function(e) .cvat_terminer(echec = TRUE))
      }, ignoreNULL = TRUE)

    .cvat_terminer <- function(echec = FALSE) {
      # Fin d'un calcul lance pour un autre projet : ignoree.
      if (is.null(cvat_projet) || !identical(cvat_projet, project_path())) return()
      shiny::removeNotification(ns("cvat_calcul"), session = session)
      cvat_en_cours(FALSE)
      pret <- !echec && identical(cvat_plan()$etat, "joint")
      cvat_echec(!pret)
      # Un nouveau CVAT calcule avec succes remplace celui que le coeur a refuse.
      if (pret) cvat_refuse(FALSE)
      cvat_maj(cvat_maj() + 1L)
      shiny::showNotification(
        i18n()$t(if (pret) "video_cvat_pret" else "video_cvat_echec"),
        type = if (pret) "message" else "warning", duration = 6)
    }

    shiny::observeEvent(cvat_task$status(), {
      st <- cvat_task$status()
      if (st %in% c("success", "error")) .cvat_terminer(echec = identical(st, "error"))
    })

    output$cvat_info <- shiny::renderUI({
      cvat_maj()
      tr <- i18n()
      if (is.null(project_path())) return(NULL)
      # Relue de temps en temps : un CVAT calcule dans Accessibilite pendant
      # que cette vue est ouverte doit apparaitre (sortie suspendue masquee).
      shiny::invalidateLater(10000, session)
      pl <- cvat_plan()
      texte <- if (cvat_refuse()) {
        sprintf(tr$t("video_cvat_absent"), tr$t("video_cvat_codage"))
      } else if (identical(pl$etat, "joint")) {
        tr$t("video_cvat_joint")
      } else if (cvat_en_cours()) {
        tr$t("video_cvat_encours")
      } else {
        raison <- if (cvat_echec()) "video_cvat_echec" else
          pl$raison %||% "video_cvat_attente"
        sprintf(tr$t("video_cvat_absent"), tr$t(raison))
      }
      classe <- if (identical(pl$etat, "joint") && !cvat_refuse()) "text-success" else "text-muted"
      htmltools::p(class = paste("small", classe), texte)
    })

    # Tache de fond : le worker execute `video_creer_projet` (generation
    # ordinaire) ou, si `calibration`, `video_calibration_creer`.
    nouvelle_tache <- function(calibration = FALSE) {
      shiny::ExtendedTask$new(function(args, dev, app_opts) {
        if (requireNamespace("future", quietly = TRUE)) {
          plan_classes <- class(future::plan())
          if (!any(c("multisession", "multicore", "cluster") %in% plan_classes)) {
            .ensure_async_plan()
          }
        }
        promises::future_promise({
          on.exit(utils::getFromNamespace(".release_worker_memory", "nemetonshiny")(), add = TRUE)
          if (!is.null(dev) && requireNamespace("pkgload", quietly = TRUE)) {
            pkgload::load_all(dev, quiet = TRUE)
          } else {
            loadNamespace("nemetonshiny")
          }
          options(nemeton.app_options = app_opts)
          ns_app <- asNamespace("nemetonshiny")
          f <- if (calibration) ns_app$video_calibration_creer else ns_app$video_creer_projet
          do.call(f, args)
        }, seed = TRUE)
      })
    }
    tache <- nouvelle_tache()
    tache_cal <- nouvelle_tache(calibration = TRUE)

    # Arguments of `creer_projet_inventaire_video()` from the inputs
    # (NULL with a notification when something is missing).
    .args_generation <- function() {
      pp <- project_path()
      # Le MNT est resolu par le coeur depuis `project_path`.
      res <- video_args_generation(
        project_path = pp, placettes = plan(), plot_ids = selection(),
        avec_lidar = isTRUE(input$lidar), chm = chm(),
        lang = app_state$language %||% "fr",
        metadata = app_state$current_project$metadata)
      if (is.character(res)) {
        shiny::showNotification(i18n()$t(res), type = "warning")
        return(NULL)
      }
      res
    }

    shiny::observeEvent(input$generer, {
      if (identical(tache$status(), "running")) return()
      tr <- i18n()
      if (!video_coeur_disponible()) {
        shiny::showNotification(tr$t("video_coeur_absent"), type = "error")
        return()
      }
      args <- .args_generation()
      if (is.null(args)) return()
      rv$qgz <- NULL
      shiny::showNotification(
        htmltools::tagList(shiny::icon("spinner", class = "fa-spin me-2"),
                           tr$t("video_en_cours")),
        type = "message", duration = NULL, closeButton = FALSE,
        id = "video_en_cours", session = session)
      session$sendCustomMessage("nemetonSetDisabled",
                                list(id = ns("generer"), disabled = TRUE))
      # Progression relayee depuis le worker par un petit fichier (patron de
      # mod_action_plan) ; l'argument n'a d'effet qu'avec un coeur qui la rapporte.
      args$progression_fichier <- tempfile("progression_generation_", fileext = ".txt")
      gen_fichier(args$progression_fichier)
      gen_debut(Sys.time())
      video_lancer_generation(tache, args, dev_path)
    })

    # Fichier de progression et instant du clic : NULL hors generation.
    gen_fichier <- shiny::reactiveVal(NULL)
    gen_debut <- shiny::reactiveVal(NULL)

    output$progression_info <- shiny::renderUI({
      debut <- gen_debut()
      if (is.null(debut) || !video_coeur_accepte_progression()) return(NULL)
      # Minuteur actif SEULEMENT pendant la generation.
      shiny::invalidateLater(500, session)
      prog <- video_progression_lire(gen_fichier())
      ecoule <- max(0, as.numeric(difftime(Sys.time(), debut, units = "secs")))
      htmltools::p(class = "small text-muted",
                   video_progression_ligne(prog, ecoule, i18n()))
    })

    shiny::observeEvent(tache$status(), {
      st <- tache$status()
      if (!st %in% c("success", "error")) return()
      tr <- i18n()
      if (!is.null(gen_fichier())) unlink(c(gen_fichier(), paste0(gen_fichier(), ".tmp")))
      gen_fichier(NULL)
      gen_debut(NULL)
      shiny::removeNotification("video_en_cours", session = session)
      session$sendCustomMessage("nemetonSetDisabled",
                                list(id = ns("generer"), disabled = FALSE))
      qgz <- tryCatch(tache$result(), error = function(e) e)
      if (inherits(qgz, "error") || !is.character(qgz) || !file.exists(qgz[1])) {
        msg <- if (inherits(qgz, "error")) conditionMessage(qgz) else ""
        shiny::showNotification(paste(tr$t("error"), msg), type = "error",
                                duration = 15)
        return()
      }
      rv$qgz <- qgz[1]
      shiny::showNotification(tr$t("qfield_ready"), type = "message", duration = 6)
      .noter_cvat_refuse(qgz)
    })

    # --- Campagne de calibration du LiDAR (mission 141) -----------------
    # Champs pre-remplis avec les defauts du coeur (lus dans `formals()`),
    # marques provisoires : l'utilisateur les regle.
    output$calibration_champs <- shiny::renderUI({
      tr <- i18n()
      d <- video_calibration_defauts()
      htmltools::tagList(
        shiny::numericInput(session$ns("cal_n"), tr$t("video_cal_n_strate"),
                            value = d$n_par_strate %||% NA, min = 1, step = 1),
        shiny::textInput(session$ns("cal_bornes"), tr$t("video_cal_bornes"),
                         value = if (is.null(d)) "" else
                           video_calibration_bornes_texte(d$bornes_hauteur_m)),
        htmltools::p(class = "small text-warning",
                     bsicons::bs_icon("exclamation-triangle"), " ",
                     tr$t("video_cal_provisoire")))
    })

    output$cal_hauteur_info <- shiny::renderUI({
      if (is.null(chm())) return(NULL)
      htmltools::p(class = "small text-muted", i18n()$t("video_cal_hauteur_projet"))
    })

    shiny::observeEvent(input$calibration_generer, {
      if (identical(tache_cal$status(), "running")) return()
      tr <- i18n()
      avertir <- function(cle) {
        shiny::showNotification(tr$t(cle), type = "warning")
        NULL
      }
      if (!video_calibration_disponible()) {
        shiny::showNotification(tr$t("video_cal_coeur_absent"), type = "error")
        return()
      }
      pp <- project_path()
      if (is.null(pp)) return(avertir("field_ingest_no_project"))
      zone <- video_calibration_zone(app_state$current_project$id)
      if (is.null(zone)) return(avertir("video_cal_sans_zone"))
      chemin_type <- input$cal_type$datapath
      chemin_hauteur <- video_calibration_chemin_hauteur(input$cal_hauteur$datapath, chm())
      if (is.null(chemin_type) || is.null(chemin_hauteur)) {
        return(avertir("video_cal_sans_raster"))
      }
      bornes <- video_calibration_bornes(input$cal_bornes)
      if (is.null(bornes)) return(avertir("video_cal_bornes_inv"))
      n <- suppressWarnings(as.integer(input$cal_n))
      if (length(n) != 1L || is.na(n) || n < 1L) return(avertir("video_cal_n_inv"))
      rv$qgz <- NULL
      shiny::showNotification(
        htmltools::tagList(shiny::icon("spinner", class = "fa-spin me-2"),
                           tr$t("video_cal_en_cours")),
        type = "message", duration = NULL, closeButton = FALSE,
        id = "video_cal_en_cours", session = session)
      session$sendCustomMessage("nemetonSetDisabled",
                                list(id = ns("calibration_generer"), disabled = TRUE))
      video_lancer_calibration(tache_cal, list(
        zone = zone, chemin_type = chemin_type, chemin_hauteur = chemin_hauteur,
        chemin_h_pot = input$cal_h_pot$datapath,
        bornes_hauteur_m = bornes, n_par_strate = n,
        project_path = pp, lang = app_state$language %||% "fr",
        metadata = app_state$current_project$metadata), dev_path)
    })

    shiny::observeEvent(tache_cal$status(), {
      st <- tache_cal$status()
      if (!st %in% c("success", "error")) return()
      tr <- i18n()
      shiny::removeNotification("video_cal_en_cours", session = session)
      session$sendCustomMessage("nemetonSetDisabled",
                                list(id = ns("calibration_generer"), disabled = FALSE))
      res <- tryCatch(tache_cal$result(), error = function(e) e)
      if (inherits(res, "error") || !is.list(res) || is.null(res$qgz) ||
          !file.exists(res$qgz)) {
        msg <- if (inherits(res, "error")) conditionMessage(res) else ""
        shiny::showNotification(paste(tr$t("error"), msg), type = "error",
                                duration = 15)
        return()
      }
      rv$qgz <- res$qgz
      # Les avertissements du coeur (strate trop petite...) sont montres tels quels.
      for (a in res$avertissements) {
        shiny::showNotification(a, type = "warning", duration = NULL)
      }
      if (length(res$defauts_provisoires)) {
        shiny::showNotification(
          sprintf(tr$t("video_cal_defauts_rappel"),
                  paste(res$defauts_provisoires, collapse = ", ")),
          type = "warning", duration = 15)
      }
      shiny::showNotification(tr$t("qfield_ready"), type = "message", duration = 6)
    })

    # Le coeur a refuse le CVAT et le projet est reparti sans relief : la ligne
    # d'etat passe a " absent " et un avertissement le dit.
    .noter_cvat_refuse <- function(qgz) {
      # Chaque generation reussie dit l'etat : une reprise ulterieure avec un
      # CVAT joint remet la ligne a " joint ".
      refuse <- isTRUE(attr(qgz, "cvat_refuse"))
      cvat_refuse(refuse)
      cvat_maj(cvat_maj() + 1L)
      if (!refuse) return(invisible(FALSE))
      shiny::showNotification(i18n()$t("video_cvat_codage_avert"),
                              type = "warning", duration = 15)
      invisible(TRUE)
    }

    output$telechargement <- shiny::renderUI({
      if (is.null(rv$qgz)) return(NULL)
      tr <- i18n()
      raison <- video_raison_envoi_inactif(serveur())
      envoyer <- shiny::actionButton(
        ns("envoyer"), tr$t("video_envoyer_telephone"),
        icon = bsicons::bs_icon("send"), class = "btn-outline-primary w-100")
      if (!is.null(raison)) envoyer <- htmltools::tagAppendAttributes(envoyer,
                                                                      disabled = NA)
      htmltools::tagList(
        shiny::downloadButton(ns("qgz"), tr$t("video_telecharger"),
                              class = "btn-outline-primary w-100 mb-2"),
        # Un bouton desactive ne recoit pas le survol : l'info-bulle est sur
        # son conteneur.
        htmltools::tags$span(class = "d-block", title = if (!is.null(raison)) tr$t(raison),
                             envoyer))
    })

    # --- Envoi au telephone via le serveur Groma (brief 2026-10-17) -------
    # nemetonshiny publie le projet sur le serveur ; sur le telephone, Groma
    # le telecharge (menu > Projets du serveur) et l'ouvre dans QField.
    tache_envoi <- shiny::ExtendedTask$new(function(qgz, url, jeton, dev, app_opts) {
      if (requireNamespace("future", quietly = TRUE)) {
        plan_classes <- class(future::plan())
        if (!any(c("multisession", "multicore", "cluster") %in% plan_classes)) {
          .ensure_async_plan()
        }
      }
      promises::future_promise({
        if (!is.null(dev) && requireNamespace("pkgload", quietly = TRUE)) {
          pkgload::load_all(dev, quiet = TRUE)
        } else {
          loadNamespace("nemetonshiny")
        }
        options(nemeton.app_options = app_opts)
        asNamespace("nemetonshiny")$video_envoyer_projet(qgz, url, jeton)
      }, seed = TRUE)
    })

    shiny::observeEvent(input$envoyer, {
      tr <- i18n()
      if (identical(tache_envoi$status(), "running")) return()
      if (is.null(rv$qgz) || !file.exists(rv$qgz)) return()
      cfg <- serveur()
      raison <- video_raison_envoi_inactif(cfg)
      if (!is.null(raison)) {
        shiny::showNotification(tr$t(raison), type = "warning")
        return()
      }
      rv$envoi <- NULL
      shiny::showNotification(
        htmltools::tagList(shiny::icon("spinner", class = "fa-spin me-2"),
                           tr$t("video_envoi_en_cours")),
        type = "message", duration = NULL, closeButton = FALSE,
        id = "video_envoi_en_cours", session = session)
      session$sendCustomMessage("nemetonSetDisabled",
                                list(id = ns("envoyer"), disabled = TRUE))
      tryCatch(video_lancer_envoi(tache_envoi, rv$qgz, cfg, dev_path),
               error = function(e) {
                 shiny::removeNotification("video_envoi_en_cours", session = session)
                 session$sendCustomMessage("nemetonSetDisabled",
                                           list(id = ns("envoyer"), disabled = FALSE))
                 m <- video_message_envoi(e, tr)
                 shiny::showNotification(m$message, type = m$type, duration = 15)
               })
    })

    shiny::observeEvent(tache_envoi$status(), {
      st <- tache_envoi$status()
      if (!st %in% c("success", "error")) return()
      shiny::removeNotification("video_envoi_en_cours", session = session)
      session$sendCustomMessage("nemetonSetDisabled",
                                list(id = ns("envoyer"), disabled = FALSE))
      res <- tryCatch(tache_envoi$result(), error = function(e) e)
      if (!inherits(res, "error")) rv$envoi <- res
      m <- video_message_envoi(res, i18n())
      shiny::showNotification(m$message, type = m$type,
                              duration = if (m$type == "error") 15 else 10)
    }, ignoreInit = TRUE)

    # Un .zip : le .qgz ET le plugin Groma (.qml) a cote, que QField
    # cherche sur le disque sous le nom du projet.
    output$qgz <- shiny::downloadHandler(
      filename = function() video_nom_livraison(rv$qgz, "inventaire_video.qgz"),
      content = function(file) video_zip_livraison(rv$qgz, file),
      contentType = "application/zip"
    )

    # --- Suivre --------------------------------------------------------
    output$serveur_info <- shiny::renderUI({
      cfg <- serveur()
      tr <- i18n()
      if (!nzchar(cfg$url) || !nzchar(cfg$jeton)) {
        return(htmltools::div(class = "alert alert-info small",
                              tr$t("video_serveur_absent")))
      }
      htmltools::p(class = "text-muted small",
                   paste0(tr$t("video_serveur"), " : ", cfg$url))
    })

    # Server call with an i18n message on failure (network, missing core).
    .appel_serveur <- function(expr) {
      tr <- i18n()
      cfg <- serveur()
      if (!nzchar(cfg$url) || !nzchar(cfg$jeton)) {
        shiny::showNotification(tr$t("video_serveur_absent"), type = "warning")
        return(NULL)
      }
      tryCatch(expr(cfg), error = function(e) {
        msg <- if (inherits(e, "video_coeur_absent")) tr$t("video_coeur_absent")
               else sprintf(tr$t("video_erreur_serveur"), conditionMessage(e))
        shiny::showNotification(msg, type = "error", duration = 10)
        NULL
      })
    }

    shiny::observeEvent(input$actualiser, {
      srv <- .appel_serveur(function(cfg) video_etat_serveur(cfg$url, cfg$jeton))
      if (is.null(srv)) return()
      rv$srv <- srv
      rv$etats <- video_tableau_etats(srv, video_etat_local(project_path()))
    })

    output$etats <- shiny::renderUI({
      tr <- i18n()
      et <- rv$etats
      if (is.null(et) || !nrow(et)) return(NULL)
      lib_etat <- c(a_faire = "video_etat_a_faire",
                    sans_paquet = "video_etat_sans_paquet", provisoire = "video_etat_provisoire",
                    envoye = "video_etat_envoye", definitif = "video_etat_definitif")
      lib_verdict <- c(conforme = "video_verdict_conforme",
                       a_verifier = "video_verdict_a_verifier")
      .lib <- function(v, table) {
        k <- table[as.character(v)]
        ifelse(is.na(k), ifelse(is.na(v), "", as.character(v)),
               vapply(k, function(x) if (is.na(x)) "" else tr$t(x), character(1)))
      }
      en_tetes <- c("video_col_placette", "video_col_etat", "video_col_date",
                    "video_col_verdict", "video_col_arbres", "video_col_alertes",
                    "video_col_terrain")
      htmltools::tags$table(
        class = "table table-sm table-hover",
        htmltools::tags$thead(htmltools::tags$tr(
          lapply(en_tetes, function(k) htmltools::tags$th(tr$t(k))))),
        htmltools::tags$tbody(lapply(seq_len(nrow(et)), function(i) {
          htmltools::tags$tr(
            style = "cursor: pointer;",
            onclick = sprintf(
              "Shiny.setInputValue('%s', '%s', {priority: 'event'})",
              ns("rapport_plot"), et$plot_id[i]),
            htmltools::tags$td(et$plot_id[i]),
            htmltools::tags$td(.lib(et$etat[i], lib_etat)),
            htmltools::tags$td(if (is.na(et$date[i])) "" else as.character(et$date[i])),
            htmltools::tags$td(.lib(et$verdict[i], lib_verdict)),
            htmltools::tags$td(if (is.na(et$n_arbres[i])) "" else as.character(et$n_arbres[i])),
            htmltools::tags$td(if (is.na(et$alertes[i])) "" else as.character(et$alertes[i])),
            htmltools::tags$td(
              if (nzchar(rec <- video_terrain_recu(et$terrain_envoye_le[i])))
                sprintf(tr$t("video_terrain_recu"), rec) else ""))
        })))
    })

    shiny::observeEvent(input$rapport_plot, {
      tr <- i18n()
      id <- input$rapport_plot
      fichiers <- .appel_serveur(function(cfg) video_telecharger(
        cfg$url, cfg$jeton, plot_ids = id,
        dossier = tempfile(paste0("groma_", id, "_"))))
      if (is.null(fichiers)) return()
      html <- fichiers[grepl("\\.html?$", fichiers, ignore.case = TRUE)]
      alertes <- rv$etats$alertes[match(id, rv$etats$plot_id)]
      shiny::showModal(shiny::modalDialog(
        title = paste(tr$t("video_rapport"), "\u2014", id),
        size = "xl", easyClose = TRUE,
        footer = shiny::modalButton(tr$t("close")),
        if (length(alertes) && !is.na(alertes) && nzchar(alertes))
          htmltools::div(class = "alert alert-warning small", alertes),
        if (length(html)) {
          htmltools::tags$iframe(
            srcdoc = paste(readLines(html[1], warn = FALSE, encoding = "UTF-8"),
                           collapse = "\n"),
            sandbox = "", style = "width: 100%; height: 70vh; border: 0;")
        } else {
          htmltools::p(class = "text-muted", tr$t("video_rapport_absent"))
        }
      ))
    })

    # --- Integrer ------------------------------------------------------
    shiny::observeEvent(input$recuperer, {
      tr <- i18n()
      # Etat frais a chaque clic (simple GET) : un terrain renvoye depuis
      # « Suivre » ne doit pas etre manque en silence.
      srv <- .appel_serveur(function(cfg) video_etat_serveur(cfg$url, cfg$jeton))
      if (is.null(srv)) return()
      rv$srv <- srv
      et <- rv$etats <- video_tableau_etats(srv, video_etat_local(project_path()))
      a_recuperer <- video_plots_a_recuperer(et)
      if (!length(a_recuperer$definitifs) && !length(a_recuperer$terrain_seul)) {
        shiny::showNotification(tr$t("video_aucun_definitif"), type = "warning")
        return()
      }
      # Dossier stable du projet : le temoin `<plot_id>_terrain.envoye_le` du
      # coeur y survit, un terrain.zip inchange n'est pas redemande.
      dossier <- video_dossier_serveur(project_path())
      srv_brut <- srv
      f <- character(0)
      # Placettes definitives : les quatre fichiers (terrain.zip absent = 404
      # silencieux du coeur). Placettes avec seule saisie : terrain.zip seul.
      if (length(a_recuperer$definitifs)) {
        f <- .appel_serveur(function(cfg) video_telecharger(
          cfg$url, cfg$jeton, plot_ids = a_recuperer$definitifs, dossier = dossier,
          etat = srv_brut))
        if (is.null(f)) return()
      }
      if (length(a_recuperer$terrain_seul)) {
        ft <- .appel_serveur(function(cfg) video_telecharger(
          cfg$url, cfg$jeton, plot_ids = a_recuperer$terrain_seul,
          dossier = dossier, fichiers = "terrain.zip", etat = srv_brut))
        if (is.null(ft)) return()
        f <- c(f, ft)
      }
      rv$resultats <- f[grepl("\\.gpkg$", f, ignore.case = TRUE)]
      rv$terrain <- f[grepl("terrain\\.zip$", f, ignore.case = TRUE)]
    })

    shiny::observeEvent(input$gpkg_resultats, {
      up <- input$gpkg_resultats
      # Copies sous le nom d'origine : Shiny nomme les datapath 0.gpkg, 1.gpkg...
      d <- tempfile("groma_resultats_")
      dir.create(d)
      dest <- file.path(d, basename(up$name))
      file.copy(up$datapath, dest)
      rv$resultats <- dest[file.exists(dest)]
    })

    output$resultats_info <- shiny::renderUI({
      if (!length(rv$resultats) && !length(rv$terrain)) return(NULL)
      tr <- i18n()
      htmltools::tagList(
        if (length(rv$resultats))
          htmltools::p(class = "small text-muted mb-1",
                       paste0(tr$t("video_resultats_serveur"), " : ",
                              paste(basename(rv$resultats), collapse = ", "))),
        if (length(rv$terrain))
          htmltools::p(class = "small text-muted",
                       paste0(tr$t("video_saisie_groma"), " : ",
                              paste(basename(rv$terrain), collapse = ", "))))
    })

    shiny::observeEvent(input$integrer, {
      if (deny_if_readonly(app_state)) return()
      tr <- i18n()
      project <- app_state$current_project
      pp <- project_path()
      if (is.null(project) || is.null(pp)) {
        shiny::showNotification(tr$t("field_ingest_no_project"), type = "warning")
        return()
      }
      # La copie de QField est facultative des qu'on a la saisie de Groma.
      up <- input$gpkg_terrain
      gpkg <- if (!is.null(up) && nrow(up)) up$datapath[1]
      if (is.null(gpkg) && !length(rv$terrain)) {
        shiny::showNotification(tr$t("field_ingest_no_file"), type = "warning")
        return()
      }
      session$sendCustomMessage("nemetonSetDisabled",
                                list(id = ns("integrer"), disabled = TRUE))
      on.exit(session$sendCustomMessage("nemetonSetDisabled",
                                        list(id = ns("integrer"), disabled = FALSE)),
              add = TRUE)
      res <- tryCatch(video_integrer(gpkg, rv$resultats, pp, terrain = rv$terrain),
                      error = function(e) e)
      if (inherits(res, "error")) {
        msg <- if (inherits(res, "video_coeur_absent")) tr$t("video_coeur_absent")
               else paste(tr$t("error"), conditionMessage(res))
        shiny::showNotification(msg, type = "error", duration = 12)
        return()
      }
      bilan <- video_bilan(res)
      rv$integration <- bilan
      rv$import <- res
      rv$qgz_retour <- NULL
      if (!isTRUE(bilan$validation$ok)) {
        shiny::showNotification(
          sprintf(tr$t("field_ingest_errors"), nrow(bilan$validation$errors)),
          type = "error", duration = 8)
        return()
      }
      maj <- list(field_data_imported_at = Sys.time(),
                  field_data_source = "inventaire_video")
      if (!is.na(bilan$ndp)) maj$ndp_level <- bilan$ndp
      ok <- tryCatch({
        update_project_metadata(project$id, maj)
        TRUE
      }, error = function(e) {
        shiny::showNotification(paste("persist:", conditionMessage(e)),
                                type = "error", duration = 8)
        FALSE
      })
      if (!ok) return()
      app_state$current_project <- load_project(project$id)
      app_state$field_imported_at <- Sys.time()
      shiny::showNotification(tr$t("video_integration_ok"), type = "message",
                              duration = 6)
    })

    output$bilan <- shiny::renderUI(
      video_bilan_ui(rv$integration, i18n(), app_state$language %||% "fr"))

    # Renvoi sur le terrain des arbres a completer / a verifier (option du
    # brief groma, section 4).
    output$renvoi <- shiny::renderUI({
      if (!video_a_renvoyer(rv$integration) || !video_renvoi_disponible()) {
        return(NULL)
      }
      tr <- i18n()
      htmltools::div(
        class = "border-top pt-2 mt-2",
        htmltools::p(class = "small text-muted mb-2", tr$t("video_renvoi_aide")),
        shiny::actionButton(ns("renvoyer"), tr$t("video_renvoyer"),
                            icon = bsicons::bs_icon("arrow-repeat"),
                            class = "btn-outline-primary w-100 mb-2"),
        if (!is.null(rv$qgz_retour))
          shiny::downloadButton(ns("qgz_retour_dl"), tr$t("video_renvoi_telecharger"),
                                class = "btn-outline-primary w-100"))
    })

    shiny::observeEvent(input$renvoyer, {
      if (deny_if_readonly(app_state)) return()
      tr <- i18n()
      pp <- project_path()
      if (is.null(rv$import) || is.null(pp)) return()
      session$sendCustomMessage("nemetonSetDisabled",
                                list(id = ns("renvoyer"), disabled = TRUE))
      on.exit(session$sendCustomMessage("nemetonSetDisabled",
                                        list(id = ns("renvoyer"), disabled = FALSE)),
              add = TRUE)
      qgz <- tryCatch(video_renvoyer(rv$import, pp), error = function(e) e)
      if (inherits(qgz, "error") || !is.character(qgz) || !file.exists(qgz[1])) {
        msg <- if (inherits(qgz, "video_coeur_absent")) tr$t("video_coeur_absent")
               else paste(tr$t("error"),
                          if (inherits(qgz, "error")) conditionMessage(qgz) else "")
        shiny::showNotification(msg, type = "error", duration = 12)
        return()
      }
      rv$qgz_retour <- qgz[1]
      shiny::showNotification(
        sprintf(tr$t("video_renvoi_pret"),
                as.integer(attr(qgz, "n_arbres") %||% NA_integer_),
                length(attr(qgz, "plot_ids"))),
        type = "message", duration = 8)
    })

    output$qgz_retour_dl <- shiny::downloadHandler(
      filename = function() video_nom_livraison(rv$qgz_retour,
                                                "inventaire_video_retour.qgz"),
      content = function(file) video_zip_livraison(rv$qgz_retour, file),
      contentType = "application/zip"
    )

    rv
  })
}

#' Share of trees measured with a tape, per plot
#'
#' @param dbh_ruban `dbh_ruban` table of [video_bilan()] (`plot_id`,
#'   `n_arbres`, `n_ruban`); a plot with `NA` `n_ruban` shows nothing.
#' @noRd
video_part_ruban_ui <- function(dbh_ruban, i18n) {
  d <- dbh_ruban
  if (is.null(d) || !nrow(d) || !all(c("plot_id", "n_arbres", "n_ruban") %in% names(d)))
    return(NULL)
  d <- d[!is.na(d$n_ruban), , drop = FALSE]
  if (!nrow(d)) return(NULL)
  htmltools::tags$ul(class = "small mb-2", lapply(seq_len(nrow(d)), function(i)
    htmltools::tags$li(paste0(
      d$plot_id[i], " : ",
      sprintf(i18n$t("video_part_ruban"), as.integer(d$n_ruban[i]),
              as.integer(d$n_arbres[i]))))))
}

#' Summary of a video inventory integration
#'
#' @param bilan Result of [video_bilan()], or `NULL`.
#' @param i18n Translator.
#' @param lang Language code, for the NDP badge.
#' @return A tag list.
#' @noRd
video_bilan_ui <- function(bilan, i18n, lang = "fr") {
  if (is.null(bilan)) return(NULL)
  table_df <- function(df, titre, noms = NULL) {
    if (is.null(df) || !nrow(df)) return(NULL)
    if (!is.null(noms)) colnames(df) <- unname(noms[colnames(df)])
    htmltools::tagList(
      htmltools::tags$h6(class = "mt-2", sprintf("%s (%d)", titre, nrow(df))),
      htmltools::div(
        class = "table-responsive", style = "max-height: 200px;",
        htmltools::tags$table(
          class = "table table-sm",
          htmltools::tags$thead(htmltools::tags$tr(
            lapply(colnames(df), htmltools::tags$th))),
          htmltools::tags$tbody(lapply(seq_len(nrow(df)), function(i)
            htmltools::tags$tr(lapply(df[i, , drop = TRUE], function(v)
              htmltools::tags$td(as.character(v)))))))))
  }
  val <- bilan$validation
  # Plusieurs centres par placette = information (severity "info"), pas un
  # avertissement : ni compte, ni colore comme tel.
  sep <- video_separer_infos(val$warnings)
  n_err <- nrow(val$errors); n_warn <- NROW(sep$avertissements)
  classe <- if (val$ok && n_warn == 0) "alert alert-success"
            else if (val$ok) "alert alert-warning" else "alert alert-danger"
  nm <- bilan$numeros_modifies
  numeros <- if (nrow(nm) && all(c("ancien", "nouveau") %in% names(nm))) {
    htmltools::tagList(
      htmltools::tags$h6(class = "mt-2", i18n$t("video_numeros_modifies")),
      htmltools::tags$ul(class = "small", lapply(seq_len(nrow(nm)), function(i)
        htmltools::tags$li(paste0(
          if ("plot_id" %in% names(nm)) paste0(nm$plot_id[i], " : "),
          sprintf("%s \u2192 %s", nm$ancien[i], nm$nouveau[i]))))))
  }
  htmltools::tagList(
    htmltools::div(
      class = classe,
      htmltools::tags$strong(
        sprintf(i18n$t("field_ingest_report_header"), n_err, n_warn)),
      table_df(val$errors, i18n$t("field_ingest_report_errors")),
      table_df(sep$avertissements, i18n$t("field_ingest_report_warnings"))),
    if (NROW(sep$infos))
      htmltools::div(class = "alert alert-info small",
                     table_df(sep$infos, i18n$t("video_infos_validation"))),
    if (bilan$classique_conserve > 0L)
      htmltools::div(class = "alert alert-info small",
                     sprintf(i18n$t("video_fusion_classique"),
                             bilan$classique_conserve)),
    if (!is.na(bilan$ndp))
      htmltools::div(class = "mb-2",
                     htmltools::tags$small(class = "text-muted me-2",
                                           i18n$t("field_ingest_ndp_after")),
                     ndp_badge(bilan$ndp, lang)),
    table_df(video_alertes_traduites(bilan$alertes, i18n),
             i18n$t("video_alertes_import"), noms = c(
               plot_id = i18n$t("video_col_placette"),
               motif = i18n$t("video_col_motif"),
               detail = i18n$t("video_col_detail"))),
    video_part_ruban_ui(bilan$dbh_ruban, i18n),
    table_df(bilan$a_completer, i18n$t("video_a_completer")),
    table_df(bilan$a_verifier, i18n$t("video_a_verifier")),
    numeros)
}
