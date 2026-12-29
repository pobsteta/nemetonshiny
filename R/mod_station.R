# Sous-onglet "Station" d'Atlas (mission 380) : livrable de station (import,
# recalcul), CarHab et carte. Une couche a la fois. Affichage et import
# seulement : aucun calcul n'est lance tout seul.

mod_station_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::card(
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 320L, position = "right", open = "always",
        shiny::uiOutput(ns("actions")),
        shiny::uiOutput(ns("selecteur")),
        shiny::uiOutput(ns("opacite_ui"))
      ),
      shiny::uiOutput(ns("etat")),
      leaflet::leafletOutput(ns("map"), height = "55vh"),
      shiny::uiOutput(ns("clic")),
      shiny::uiOutput(ns("mentions")),
      shiny::uiOutput(ns("tableau"))
    )
  )
}

mod_station_server <- function(id, app_state) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    i18n_r <- shiny::reactive(get_i18n(app_state$language %||% "fr"))
    station_tic <- shiny::reactiveVal(0L)
    clic_r <- shiny::reactiveVal(NULL)

    rafraichir <- function() {
      station_tic(shiny::isolate(station_tic()) + 1L)
      app_state$station_maj <- (shiny::isolate(app_state$station_maj) %||% 0L) + 1L
    }

    # reactiveVal : une reaffectation du projet sans changement n'invalide rien
    # (la carte ne se recadre pas).
    pp_r <- shiny::reactiveVal(NULL)
    ugf_r <- shiny::reactiveVal(NULL)
    erreur_ugf_r <- shiny::reactiveVal(NULL)
    # Rien n'est lu tant que l'onglet est cache (UGF, rasters, CarHab) : Shiny
    # dit si la carte l'est (NULL hors navigateur = visible).
    cache_cle <- paste0("output_", ns("map"), "_hidden")
    visible_r <- shiny::reactive(!isTRUE(session$clientData[[cache_cle]]))
    lu <- NULL
    shiny::observe({
      pid <- app_state$project_id
      # Lu en tete : des UGF creees apres l'ouverture doivent relancer la lecture.
      projet <- app_state$current_project
      cle <- list(pid, projet)
      if (!visible_r()) {
        if (!identical(pid, lu[[1]])) {
          lu <<- NULL
          pp_r(NULL)
          ugf_r(NULL)
          erreur_ugf_r(NULL)
        }
        return()
      }
      if (identical(cle, lu)) return()
      pp <- if (is.null(pid)) NULL else tryCatch(get_project_path(pid), error = function(e) NULL)
      erreur <- NULL
      g <- if (is.null(pid)) NULL else tryCatch(.station_ugf_projet(pid), error = function(e) {
        erreur <<- e
        NULL
      })
      erreur_ugf_r(erreur)
      if (!is.null(g)) g$libelle <- .station_libelles_ugf(projet, g$ug_id)
      lu <<- cle
      pp_r(pp)
      ugf_r(g)
    }, priority = 10)

    # Change avec le projet, un import, un recalcul ou un chargement CarHab.
    tic_r <- shiny::reactive(list(station_tic(), app_state$station_maj))

    couches_r <- shiny::reactive({
      tic_r()
      station_couches(pp_r())
    })

    couche_r <- shiny::reactive({
      dispo <- Filter(function(x) x$ok, couches_r())
      ids <- vapply(dispo, function(x) x$id, character(1))
      if (length(input$couche) && input$couche %in% ids) input$couche
      else if (length(ids)) ids[[1]] else NULL
    })

    # Mentions, peremption et tableau : ceux du producteur de la couche affichee.
    groupe_r <- shiny::reactive(.station_groupe_couche(couche_r() %||% "types"))
    res_r <- shiny::reactive({
      tic_r()
      if (is.null(pp_r())) return(NULL)
      if (groupe_r() == "peuplement") livrable_peuplement_actif(pp_r()) else
        livrable_station_actif(pp_r())
    })

    donnees_r <- shiny::reactive({
      id <- couche_r()
      if (is.null(id)) return(NULL)
      tic_r()
      station_couche_donnees(pp_r(), id)
    })

    shiny::observeEvent(list(pp_r(), couche_r()), clic_r(NULL), ignoreNULL = FALSE)

    # ---- Actions ----------------------------------------------------------
    output$actions <- shiny::renderUI({
      i18n <- i18n_r()
      if (is.null(pp_r())) {
        return(htmltools::p(class = "small text-muted", i18n$t("station_pas_de_projet")))
      }
      htmltools::tagList(
        htmltools::tags$label(class = "form-label fw-semibold", i18n$t("station_titre")),
        htmltools::tags$small(class = "d-block text-muted mb-2", i18n$t("station_aide")),
        shiny::fileInput(ns("station_fichiers"), label = i18n$t("station_fichiers"),
                         multiple = TRUE, accept = c(".json", ".tif", ".tiff", ".csv"),
                         buttonLabel = i18n$t("evt_parcourir"),
                         placeholder = i18n$t("evt_aucun_fichier")),
        shiny::actionButton(ns("station_importer"), i18n$t("station_importer"),
                            class = "btn-outline-primary btn-sm"),
        shiny::uiOutput(ns("station_relance")),
        shiny::actionButton(ns("charger_carhab"), i18n$t("station_aff_charger_carhab"),
                            icon = bsicons::bs_icon("layers"),
                            class = "btn-outline-secondary btn-sm mt-2"),
        htmltools::hr()
      )
    })

    shiny::observeEvent(input$station_importer, {
      i18n <- i18n_r()
      if (deny_if_readonly(app_state, i18n)) return()
      f <- input$station_fichiers
      pid <- app_state$project_id
      if (is.null(pid) || is.null(f) || !any(f$name == "station-gradients.json")) {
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
        rafraichir()
        shiny::showNotification(i18n$t("station_import_ok"), type = "message")
        if (!is.null(res$ancien)) {
          shiny::showNotification(i18n$t("station_import_ancien"), type = "message")
        }
        if (isTRUE(res$types_ancien_nom)) {
          shiny::showNotification(i18n$t(
            if (res$producteur == STATION_PRODUCTEUR_PEUPLEMENT)
              "station_aff_types_ancien_nom_peuplement" else "station_aff_types_ancien_nom"),
                                  type = "warning", duration = 15)
        }
      }, error = function(e) {
        shiny::showNotification(station_message_erreur(e, i18n), type = "error", duration = 15)
      })
    })

    shiny::observeEvent(input$charger_carhab, {
      i18n <- i18n_r()
      if (deny_if_readonly(app_state, i18n)) return()
      pid <- app_state$project_id
      pp <- pp_r()
      if (is.null(pid) || is.null(pp)) return()
      # Emprise = UGF du projet (jamais les parcelles de la commune)
      ugf <- tryCatch(.station_ugf_projet(pid), error = function(e) e)
      if (inherits(ugf, "error")) {
        shiny::showNotification(station_message_erreur(ugf, i18n), type = "error", duration = 15)
        return()
      }
      emp <- if (is.null(ugf)) NULL else tryCatch(.emprise_2154(ugf), error = function(e) NULL)
      if (is.null(emp)) {
        shiny::showNotification(station_affichage_raison("pas_d_ugf", i18n), type = "warning")
        return()
      }
      shiny::showNotification(i18n$t("station_aff_charger_carhab"), type = "message")
      r <- carhab_couche(pp, emp)
      if (isTRUE(r$ok)) {
        shiny::showNotification(i18n$t("station_aff_carhab_charge"), type = "message")
        rafraichir()
      } else {
        shiny::showNotification(station_affichage_raison(r$raison, i18n), type = "warning")
      }
    })

    # Relance du calcul de station (mission 317) : jamais automatique, bouton
    # + confirmation ; sans sylvostation / sans depot, bouton grise avec la raison.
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
          htmltools::tags$div(sprintf(i18n_r()$t("station_rel_progres"), pg$terminees, pg$total)),
          if (pg$total > 0L) htmltools::tags$div(
            class = "progress mb-1", style = "height: 6px;",
            htmltools::tags$div(class = "progress-bar", role = "progressbar",
                                style = sprintf("width: %d%%;", round(100 * pg$terminees / pg$total)))),
          shiny::actionButton(ns("station_arreter"), i18n_r()$t("station_rel_arreter"),
                              class = "btn-outline-danger btn-sm"),
          htmltools::tags$details(
            class = "mt-1",
            htmltools::tags$summary(i18n_r()$t("station_rel_journal")),
            htmltools::tags$pre(class = "small mb-0", paste(pg$journal, collapse = "\n")))
        ))
      }
      pre <- station_relance_prerequis(i18n_r(), pp, pid)
      btn <- shiny::actionButton(ns("station_recalculer"), i18n_r()$t("station_recalculer"),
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
      if (deny_if_readonly(app_state, i18n_r())) return()
      pid <- app_state$project_id
      pp <- if (is.null(pid)) NULL else get_project_path(pid)
      if (is.null(pp)) return()
      pre <- station_relance_prerequis(i18n_r(), pp, pid)
      if (!pre$ok && !length(pre$configs)) {
        shiny::showNotification(paste(pre$raisons, collapse = " "), type = "warning", duration = 15)
        return()
      }
      shiny::showModal(shiny::modalDialog(
        title = i18n_r()$t("station_rel_titre"),
        shiny::selectInput(ns("station_config"), i18n_r()$t("station_rel_config"),
                           choices = pre$configs, selected = pre$config),
        shiny::uiOutput(ns("station_apercu")),
        footer = htmltools::tagList(
          shiny::modalButton(i18n_r()$t("cancel")),
          shiny::actionButton(ns("station_lancer"), i18n_r()$t("station_rel_lancer"),
                              class = "btn-primary")),
        easyClose = TRUE))
    })

    # Ce que le calcul va faire, pour la configuration choisie : jamais en silence.
    output$station_apercu <- shiny::renderUI({
      pid <- app_state$project_id
      pp <- if (is.null(pid)) NULL else get_project_path(pid)
      cfg <- input$station_config
      if (is.null(pp) || is.null(cfg)) return(NULL)
      pre <- station_relance_prerequis(i18n_r(), pp, pid, cfg)
      htmltools::tagList(
        htmltools::tags$ul(
          class = "small",
          htmltools::tags$li(sprintf(i18n_r()$t("station_rel_l_depot"), pre$depot %||% "?")),
          htmltools::tags$li(sprintf(i18n_r()$t("station_rel_l_config"), pre$config %||% cfg)),
          htmltools::tags$li(sprintf(i18n_r()$t("station_rel_l_ser"), if (is.na(pre$ser %||% NA)) "?" else pre$ser)),
          htmltools::tags$li(sprintf(i18n_r()$t("station_rel_l_store"), pre$store %||% "_targets"))),
        htmltools::tags$p(i18n_r()$t("station_rel_confirm")),
        htmltools::tags$p(class = "small text-muted", i18n_r()$t("station_rel_fermer")),
        if (length(pre$avertissements)) htmltools::tags$ul(
          class = "small text-muted", lapply(pre$avertissements, htmltools::tags$li)),
        if (!pre$ok) htmltools::tags$ul(
          class = "small text-danger", lapply(pre$raisons, htmltools::tags$li)))
    })

    shiny::observeEvent(input$station_lancer, {
      shiny::removeModal()
      if (deny_if_readonly(app_state, i18n_r())) return()
      pid <- app_state$project_id
      tryCatch({
        station_relance_lancer(pid, i18n_r(), config = input$station_config)
        shiny::showNotification(i18n_r()$t("station_rel_lance"), type = "message")
      }, error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error", duration = 15)
      })
      rafraichir()
    })

    shiny::observeEvent(input$station_arreter, {
      pid <- app_state$project_id
      if (is.null(pid)) return()
      station_relance_annuler(pid)
      shiny::showNotification(i18n_r()$t("station_rel_annule"), type = "message")
      rafraichir()
    })

    # Suivi de la fin du calcul : import du livrable produit (ou message d'echec).
    shiny::observe({
      station_tic()
      pid <- app_state$project_id
      if (is.null(pid)) return()
      # Ne tourne (toutes les 3 s) que pendant un calcul de station de ce projet.
      if (.station_suivi(pid)) shiny::invalidateLater(3000)
      fin <- station_relance_finaliser(pid, i18n_r())
      if (is.null(fin)) return()
      if (identical(fin$statut, "termine")) {
        shiny::showNotification(i18n_r()$t("station_rel_fini"), type = "message")
        if (isTRUE(fin$res$types_ancien_nom)) {
          shiny::showNotification(i18n_r()$t("station_aff_types_ancien_nom"),
                                  type = "warning", duration = 15)
        }
        if (!is.null(fin$res$ancien)) {
          shiny::showNotification(i18n_r()$t("station_import_ancien"), type = "message")
        }
      } else {
        shiny::showNotification(sprintf(i18n_r()$t("station_rel_echec"), fin$message),
                                type = "error", duration = 20)
      }
      rafraichir()
    })


    # ---- Selecteur, etat, carte -------------------------------------------
    output$selecteur <- shiny::renderUI({
      if (is.null(pp_r())) return(NULL)
      station_selecteur_ui(ns("couche"), couches_r(), shiny::isolate(couche_r()), i18n_r())
    })

    output$opacite_ui <- shiny::renderUI({
      if (is.null(couche_r())) return(NULL)
      shiny::sliderInput(ns("opacite"), i18n_r()$t("evt_opacite"), min = 0, max = 1,
                         value = shiny::isolate(opacite()), step = 0.05)
    })

    opacite <- function() suppressWarnings(as.numeric(input$opacite %||% 0.7))

    output$etat <- shiny::renderUI({
      i18n <- i18n_r()
      cle <- c(
        if (is.null(pp_r())) "station_pas_de_projet" else c(
          if (is.null(ugf_r()) && is.null(erreur_ugf_r())) "station_pas_d_ugf",
          if (is.null(res_r())) "station_tab_sans_livrable",
          if (project_is_readonly(app_state)) "station_tab_lecture_seule"))
      erreur <- erreur_ugf_r()
      htmltools::tagList(
        if (!is.null(erreur)) htmltools::div(class = "alert alert-danger py-2",
                                             station_message_erreur(erreur, i18n)),
        if (length(cle)) htmltools::div(
          class = "alert alert-info py-2",
          lapply(cle, function(k) htmltools::div(i18n$t(k)))))
    })

    output$map <- leaflet::renderLeaflet({
      ugf <- ugf_r()
      pp_r()
      tic_r()
      i18n <- i18n_r()
      map <- leaflet::leaflet() |>
        leaflet::addProviderTiles("OpenStreetMap", group = "OSM") |>
        leaflet::addProviderTiles("Esri.WorldImagery", group = "Satellite") |>
        leaflet::addMapPane("nemetonRaster", zIndex = 250) |>
        leaflet::addLayersControl(
          baseGroups = c("OSM", "Satellite"), overlayGroups = "UGF",
          options = leaflet::layersControlOptions(collapsed = TRUE))
      if (!is.null(ugf)) {
        g <- sf::st_transform(ugf, 4326)
        # Non interactif : le clic doit arriver a la carte (valeur au point).
        map <- leaflet::addPolygons(map, data = g, group = "UGF", color = "#1f78b4",
                                    weight = 2, opacity = 0.9, fillOpacity = 0,
                                    options = leaflet::pathOptions(interactive = FALSE))
        bb <- sf::st_bbox(g)
        map <- leaflet::fitBounds(map, bb[["xmin"]], bb[["ymin"]],
                                  bb[["xmax"]], bb[["ymax"]])
      }
      # La couche est posee DANS le rendu : carte jamais vide au retour.
      shiny::isolate(station_couche_sur_carte(map, donnees_r(), opacite(), i18n))
    })

    shiny::observeEvent(list(couche_r(), input$opacite), {
      proxy <- leaflet::leafletProxy("map") |>
        leaflet::clearGroup("station") |>
        leaflet::removeControl("station_legende")
      station_couche_sur_carte(proxy, donnees_r(), opacite(), i18n_r())
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$map_click, {
      p <- input$map_click
      clic_r(station_valeur_au_point(donnees_r(), ugf_r(), p$lng, p$lat))
    })

    output$clic <- shiny::renderUI({
      i18n <- i18n_r()
      if (is.null(donnees_r())) return(NULL)
      p <- clic_r()
      if (is.null(p)) {
        return(htmltools::p(class = "small text-muted", i18n$t("station_tab_clic_aide")))
      }
      station_clic_ui(p, donnees_r(), i18n)
    })

    output$mentions <- shiny::renderUI({
      i18n <- i18n_r()
      tic_r()
      pid <- app_state$project_id
      pp <- pp_r()
      if (is.null(pp)) return(NULL)
      res <- res_r()
      peuplement <- groupe_r() == "peuplement"
      cmp <- if (is.null(res)) NULL else
        tryCatch(comparer_livrables_station(pp, if (peuplement) res$producteur),
                 error = function(e) NULL)
      lignes <- c(
        if (!is.null(res)) c(station_mentions(res, i18n),
                             station_licence_mention(res, i18n)),
        if (!peuplement) station_affichage_mentions(
          station_types_couche(pp), carhab_couche(pp, NULL, telecharger = FALSE), i18n)
        else if (identical(couche_r(), "type_peuplement") && is.null(donnees_r()$libelles))
          i18n$t("station_aff_types_codes_peuplement"))
      htmltools::tagList(
        if (!is.null(res)) station_bandeau_projet(pid, i18n, peuplement = peuplement,
                                                  dire_erreur = FALSE),
        htmltools::tags$ul(class = "small mt-2 mb-0",
                           lapply(unique(lignes), htmltools::tags$li)),
        if (!is.null(cmp)) station_comparaison_ui(cmp, i18n)
      )
    })

    output$tableau <- shiny::renderUI({
      res <- res_r()
      if (is.null(res)) return(NULL)
      station_tableau_ui(res, ugf_r(), i18n_r())
    })
  })
}
