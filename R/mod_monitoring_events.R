# mod_monitoring_events.R - Onglet "Evenements" du Suivi sanitaire.
#
# Calcul (bouton ou etape "sante_evenements" du lancement enchaine, meme
# chemin) puis affichage de la carte des evenements.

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
        shiny::actionButton(
          ns("calculer"), i18n$t("evt_calculer"), class = "btn-primary w-100",
          icon = bsicons::bs_icon("play-fill")),
        htmltools::p(class = "small text-muted", i18n$t("evt_calculer_aide")),
        shiny::uiOutput(ns("avancement")),
        shiny::uiOutput(ns("controls"))
      ),
      shiny::uiOutput(ns("vide")),
      # Deux sous-onglets : la carte garde son widget (et son zoom) au retour.
      bslib::navset_underline(
        id = ns("sous_onglet"),
        bslib::nav_panel(
          i18n$t("evt_onglet_carte"), value = "carte",
          shiny::uiOutput(ns("sources")),
          shiny::uiOutput(ns("avertissements")),
          leaflet::leafletOutput(ns("map"), height = "calc(100vh - 380px)"),
          shiny::uiOutput(ns("clic")),
          shiny::uiOutput(ns("attributions"))),
        bslib::nav_panel(
          i18n$t("evt_onglet_tableau"), value = "tableau",
          shiny::uiOutput(ns("notes")),
          shiny::uiOutput(ns("tableau")))
      )
    )
  )
}

# Decimales selon la langue : virgule en francais, point en anglais.
.events_nombre <- function(v, i18n, digits) {
  formatC(v, format = "f", digits = digits,
          decimal.mark = if (identical(i18n$language, "fr")) "," else ".")
}

# Couche et legende, sur la carte rendue comme sur son proxy. Les libelles
# viennent du fichier importe et la legende les pose en HTML : ils sont
# echappes ici. FALSE dans `ok` si la couche n'a pas pu etre envoyee.
.events_couche_carte <- function(map, x, opacite, i18n) {
  tryCatch({
    pal <- leaflet::colorFactor(x$couleurs, levels = x$codes,
                                na.color = "transparent")
    m <- leaflet::addRasterImage(
      map, x = x$raster, colors = pal, opacity = opacite, method = "ngb",
      project = TRUE, group = "evt",
      options = leaflet::gridOptions(pane = "nemetonRaster"))
    m <- leaflet::addLegend(
      m, position = "bottomright", colors = x$couleurs,
      labels = unname(htmltools::htmlEscape(x$libelles)), opacity = 1,
      layerId = "legend_evt",
      title = i18n$t(if (x$couche == "essence") "evt_couche_essences"
                     else "evt_couche_evenements"))
    list(map = m, ok = TRUE)
  }, error = function(e) {
    cli::cli_alert_warning("Event layer not displayed: {conditionMessage(e)}")
    list(map = map, ok = FALSE)
  })
}

# Tableau des surfaces : essences en lignes, evenements en colonnes (jamais
# regroupes), total par evenement.
.events_tableau <- function(s, classes, evenements, i18n) {
  if (!nrow(s)) {
    return(htmltools::p(class = "text-muted", i18n$t("evt_tableau_vide")))
  }
  fmt <- function(v) .events_nombre(v, i18n, 2L)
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
    clic_r <- shiny::reactiveVal(NULL)

    # reactiveVal : une reaffectation du projet sans changement n'invalide rien
    # (la carte ne se recadre pas).
    path_r <- shiny::reactiveVal(shiny::isolate(app_state$current_project$path))
    lire_ugf <- function() {
      proj <- app_state$current_project
      if (is.null(proj)) return(NULL)
      # Une lecture qui echoue se dit : ce n'est pas « pas d'UGF ».
      g <- tryCatch(ug_build_sf(proj), error = function(e) {
        shiny::showNotification(
          sprintf(shiny::isolate(i18n_r())$t("station_err_lecture_ugf"), conditionMessage(e)),
          type = "error", duration = 15)
        NULL
      })
      if (is.null(g) || !inherits(g, "sf") || !nrow(g)) g <- proj$indicators_sf
      if (is.null(g) || !inherits(g, "sf") || !nrow(g)) return(NULL)
      g
    }
    ugf_r <- shiny::reactiveVal(NULL)
    # Rien n'est lu tant que l'onglet est cache (NULL hors navigateur = visible).
    cache_cle <- paste0("output_", session$ns("map"), "_hidden")
    visible_r <- shiny::reactive(!isTRUE(session$clientData[[cache_cle]]))
    lu <- NULL
    shiny::observe({
      proj <- app_state$current_project
      if (!visible_r()) {
        if (!identical(proj$path, lu$path)) {
          lu <<- NULL
          path_r(NULL)
          ugf_r(NULL)
        }
        return()
      }
      if (identical(proj, lu)) return()
      lu <<- proj
      path_r(proj$path)
      ugf_r(lire_ugf())
    }, priority = 10)

    carte_r <- shiny::reactive({
      version()
      f <- events_raster_path(path_r())
      if (is.null(f)) return(NULL)
      tryCatch(events_lire(f), error = function(e) {
        cli::cli_alert_warning("Event map unreadable: {conditionMessage(e)}")
        NULL
      })
    })

    # ---- Calcul : bouton et etape du lancement enchaine ------------------
    tache <- run_events_async()
    en_cours <- shiny::reactiveVal(NULL)   # list(path, args, marker, debut, req, cle)

    dire <- function(cle, arg = NULL, type = "warning") {
      msg <- i18n_r()$t(cle)
      if (!is.null(arg)) msg <- sprintf(msg, arg)
      shiny::showNotification(msg, type = type, duration = 10)
      msg
    }

    lancer <- function(req = NULL) {
      sauter <- function(msg) {
        if (!is.null(req)) pipeline_answer(app_state, req, "skipped", msg)
        invisible(FALSE)
      }
      if (!is.null(en_cours())) return(sauter(i18n_r()$t("pipeline_skip_busy")))
      proj <- app_state$current_project
      # `en_cours()` ne vit que dans la session : page rechargee ou second
      # onglet, c'est le marqueur de l'enfant qui dit qu'un calcul tourne. Rien
      # n'est efface avant ce controle.
      vivant <- if (!is.null(proj$path)) {
        file.path(events_travail_dir(proj$path), "engine_run.json")
      }
      if (!is.null(vivant) && !is.null(.capped_marker_alive(vivant))) {
        if (is.null(req)) {
          shiny::showNotification(
            htmltools::tagList(
              i18n_r()$t("evt_verrou"), htmltools::tags$br(),
              shiny::actionLink(session$ns("arreter_vivant"),
                                i18n_r()$t("monitoring_moteur_arreter"))),
            type = "warning", duration = 15)
        }
        return(sauter(i18n_r()$t("evt_verrou")))
      }
      if (is.null(req) && !is.null(proj$path)) {
        if (isTRUE(app_state$pipeline_running)) {
          dire("evt_pipeline_en_cours")
          return(invisible(FALSE))
        }
        if (length(.source_s2_moteurs_vivants(proj$path))) {
          dire("evt_moteur_sante")
          return(invisible(FALSE))
        }
      }
      e <- events_entrees(proj)
      if (!e$ok) {
        msg <- i18n_r()$t(e$cle)
        if (!is.null(e$arg)) msg <- sprintf(msg, e$arg)
        if (is.null(req)) dire(e$cle, e$arg)
        return(sauter(msg))
      }
      cache <- .etape_cache_dir(e$path)
      cle <- .cle_etape_sante_evenements(cache, e)
      if (!is.null(req)) {
        date_ok <- .etape_a_jour(
          cache, "sante_evenements", cle, forcer = req$forcer,
          resultat_present = !is.null(events_raster_path(e$path)) &&
            !is.null(events_sources(e$path)))
        if (!is.null(date_ok)) {
          return(sauter(sprintf(i18n_r()$t("pipeline_skip_etape_a_jour"), date_ok)))
        }
      }
      verrou_id <- basename(tempfile(paste0("calc", Sys.getpid(), "_")))
      if (!.evt_reserver(e$path, id = verrou_id)) {
        if (is.null(req)) dire("evt_verrou")
        return(sauter(i18n_r()$t("evt_verrou")))
      }
      .etape_effacer_cle(cache, "sante_evenements")
      travail <- events_travail_dir(e$path)
      dir.create(travail, recursive = TRUE, showWarnings = FALSE)
      etat <- file.path(travail, "etat.json")
      drapeau <- file.path(travail, "arret.flag")
      unlink(c(etat, drapeau))
      args <- list(path = e$path, aoi = e$aoi, s2_dir = e$s2_dir, icd = e$icd,
                   forcer = isTRUE(req$forcer), etat_path = etat,
                   cancel_path = drapeau, icd_ecarte = isTRUE(e$icd_ecarte),
                   verrou_id = verrou_id)
      marque <- file.path(travail, "engine_run.json")
      en_cours(list(path = e$path, args = args, marker = marque,
                    debut = Sys.time(), req = req, cle = cle))
      tache$invoke(args = args, marker_path = marque)
      invisible(TRUE)
    }

    arreter <- function() {
      x <- shiny::isolate(en_cours())
      if (is.null(x)) return(invisible(FALSE))
      events_arreter(x$args$cancel_path, x$marker)
      invisible(TRUE)
    }

    shiny::observeEvent(input$calculer, {
      if (deny_if_readonly(app_state, i18n_r())) return()
      lancer()
    })
    shiny::observeEvent(input$arreter, arreter())
    # Arret d'un calcul lance par une autre session.
    shiny::observeEvent(input$arreter_vivant, {
      p <- path_r()
      if (is.null(p) || deny_if_readonly(app_state, i18n_r())) return()
      d <- events_travail_dir(p)
      events_arreter(file.path(d, "arret.flag"),
                     file.path(d, "engine_run.json"))
    })
    shiny::observeEvent(app_state$evenements_stop_request, arreter())
    shiny::observeEvent(app_state$pipeline_request, {
      req <- app_state$pipeline_request
      if (pipeline_targets(req, "sante_evenements")) lancer(req)
    })

    shiny::observe({
      statut <- tache$status()
      if (!statut %in% c("success", "error")) return()
      x <- shiny::isolate(en_cours())
      if (is.null(x)) return()
      res <- tryCatch(tache$result(), error = function(e) {
        if (inherits(e, "shiny.silent.error")) stop(e)
        list(status = "error", detail = conditionMessage(e))
      })
      shiny::isolate({
        en_cours(NULL)
        .evt_liberer(x$path, x$args$verrou_id)
        # Un arret dur tue l'enfant : l'erreur qui en sort est un arret.
        if (file.exists(x$args$cancel_path)) res <- list(status = "cancelled")
        i18n <- i18n_r()
        msg <- switch(
          res$status,
          skipped = i18n$t(res$cle),
          error = res$detail %||% i18n$t(res$cle %||% "error"),
          NULL)
        if (identical(res$status, "ok")) {
          clic_r(NULL)
          version(version() + 1L)
          # Source manquante : pas de cle, l'etape recalculera.
          if (!isTRUE(res$degrade)) {
            .etape_ecrire_cle(.etape_cache_dir(x$path), "sante_evenements", x$cle)
          }
        }
        if (is.null(x$req)) {
          shiny::showNotification(
            switch(res$status, ok = i18n$t("evt_calcule"),
                   cancelled = i18n$t("evt_arrete"), msg),
            type = if (res$status == "error") "error" else "message",
            duration = 10)
        } else {
          pipeline_answer(app_state, x$req, res$status, msg)
        }
      })
    })

    output$avancement <- shiny::renderUI({
      x <- en_cours()
      if (is.null(x)) return(NULL)
      shiny::invalidateLater(2000, session)
      i18n <- i18n_r()
      depuis <- function(t) format_elapsed(
        as.numeric(difftime(Sys.time(), t, units = "secs")))
      et <- events_lire_etape(x$args$etat_path)
      htmltools::div(
        class = "alert alert-info py-2",
        if (!identical(x$path, path_r())) htmltools::div(i18n$t("evt_autre_projet")),
        htmltools::div(sprintf(i18n$t("evt_en_cours"), depuis(x$debut))),
        if (!is.null(et)) htmltools::div(sprintf(
          i18n$t("evt_etape"), i18n$t(paste0("evt_etape_", et$etape)),
          depuis(as.POSIXct(et$depuis, origin = "1970-01-01")))),
        shiny::actionButton(session$ns("arreter"), i18n$t("evt_arreter"),
                            class = "btn-outline-danger btn-sm mt-1"))
    })

    output$attributions <- shiny::renderUI({
      version()
      s <- events_sources(path_r())
      if (is.null(s)) return(NULL)
      htmltools::p(
        class = "small text-muted mb-1",
        htmltools::tags$strong(i18n_r()$t("evt_attributions")), " ",
        paste(events_attributions(substr(s$date, 1, 4)), collapse = " | "))
    })

    output$sources <- shiny::renderUI({
      version()
      s <- events_sources(path_r())
      if (is.null(s)) return(NULL)
      i18n <- i18n_r()
      d <- s$sources
      d <- d[!d$code %in% c("ok", "sans_objet"), , drop = FALSE]
      b <- s$radar$bascule
      htmltools::tagList(
        htmltools::p(class = "small text-muted mb-1",
                     sprintf(i18n$t("evt_calculee_le"), s$date)),
        lapply(seq_len(nrow(d)), function(i) htmltools::div(
          class = "alert alert-warning small py-1 mb-1",
          htmltools::tags$strong(i18n$t(paste0("evt_src_", d$source[i]))), " : ",
          i18n$t(paste0("evt_code_", d$code[i])), " ",
          i18n$t(paste0("evt_sans_", d$source[i])))),
        if (isTRUE(b$nb > 0)) htmltools::div(
          class = "alert alert-warning small py-1 mb-1",
          sprintf(i18n$t("evt_bascule"), b$date, as.integer(b$nb))))
    })

    # Changement de projet : rien ne passe d'un projet a l'autre.
    shiny::observeEvent(path_r(), {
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
        # Couche et opacite : seulement avec la carte.
        shiny::conditionalPanel(
          sprintf("input['%s'] != 'tableau'", session$ns("sous_onglet")),
        shiny::radioButtons(
          session$ns("couche"), i18n$t("evt_couche_lbl"),
          choiceNames = list(i18n$t("evt_couche_evenements"),
                             i18n$t("evt_couche_essences")),
          choiceValues = list("evenement", "essence"),
          selected = shiny::isolate(couche_r())),
        shiny::sliderInput(session$ns("opacity"), i18n$t("evt_opacite"),
                           min = 0, max = 1, value = 0.8, step = 0.05)),
        shiny::downloadButton(session$ns("export"), i18n$t("evt_exporter"),
                              class = "btn-outline-primary btn-sm w-100"))
    })

    output$export <- shiny::downloadHandler(
      filename = function() "evenements.zip",
      content = function(file) events_zip(file, path_r()),
      contentType = "application/zip")

    affichage_ko <- shiny::reactiveVal(FALSE)
    opacite <- function() {
      suppressWarnings(as.numeric(input$opacity %||% 0.8))
    }

    # La couche et la legende font partie du rendu : un proxy envoye pendant
    # que l'onglet est cache serait perdu quand la carte est refaite (autre
    # projet, UGF modifiees). Les choix de l'utilisateur passent, eux, par le
    # proxy, sans recadrer la carte.
    output$map <- leaflet::renderLeaflet({
      ugf <- ugf_r()
      carte_r()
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
      shiny::isolate({
        x <- couche_affichee_r()
        if (!is.null(x)) {
          res <- .events_couche_carte(map, x, opacite(), i18n_r())
          affichage_ko(!res$ok)
          map <- res$map
        }
      })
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
      lib <- if (couche == "essence") carte$classes
             else .events_libelles_evt(carte$evenements, path_r(), i18n_r())
      r <- carte$raster[[couche]]
      affichage <- events_reduire(r)
      list(raster = affichage,
           reduit = terra::ncell(affichage) < terra::ncell(r),
           couche = couche, codes = codes,
           libelles = events_libelle(codes, lib),
           couleurs = events_couleurs(codes, couche))
    })

    shiny::observeEvent(
      list(input$couche, input$opacity, app_state$language), {
        x <- couche_affichee_r()
        proxy <- leaflet::leafletProxy("map") |>
          leaflet::clearGroup("evt") |> leaflet::removeControl("legend_evt")
        if (is.null(x)) return()
        affichage_ko(!.events_couche_carte(proxy, x, opacite(), i18n_r())$ok)
      }, ignoreInit = TRUE)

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
              events_libelle(p$evenement, .events_libelles_evt(
                carte$evenements, path_r(), i18n))),
        ligne("evt_date_debut", p$date_debut),
        ligne("evt_date_fin", p$date_fin))
    })

    output$avertissements <- shiny::renderUI({
      carte <- carte_r()
      if (is.null(carte)) return(NULL)
      i18n <- i18n_r()
      s <- surfaces_r()
      hors <- events_hors_carte(carte$raster, ugf_r(), s)
      x <- couche_affichee_r()
      alerte <- function(texte) {
        htmltools::div(class = "alert alert-warning py-2 mb-2", texte)
      }
      htmltools::tagList(
        if (isTRUE(affichage_ko())) alerte(i18n$t("evt_affichage_impossible")),
        if (!is.null(x) && x$reduit) {
          alerte(sprintf(i18n$t("evt_reduit"),
                         round(terra::res(x$raster)[1])))
        },
        if (events_source_inconnue(path_r(), events_codes_presents(
          carte$raster, "evenement"))) alerte(i18n$t("evt_source_coupes")),
        if (events_cite_sufosat(path_r())) htmltools::div(
          class = "alert alert-warning py-2 mb-2",
          i18n$t("evt_licence_sufosat")))
    })

    output$notes <- shiny::renderUI({
      carte <- carte_r()
      if (is.null(carte)) return(NULL)
      i18n <- i18n_r()
      hors <- events_hors_carte(carte$raster, ugf_r(), surfaces_r())
      htmltools::tagList(
        # Sous le seuil (0,02 % de la surface, plancher 0,05 ha) : bruit de
        # l'estimation de couverture.
        if (!is.null(ugf_r()) && hors >= events_seuil_hors(ugf_r())) {
          htmltools::div(class = "alert alert-warning py-2 mb-2",
                         sprintf(i18n$t("evt_hors_carte"),
                                 .events_nombre(hors, i18n, 2L)))
        },
        htmltools::p(class = "small text-muted mt-2 mb-1",
                     bsicons::bs_icon("exclamation-triangle", class = "me-1"),
                     i18n$t("evt_non_verifie")),
        htmltools::p(class = "small text-muted mb-1", i18n$t("evt_reserves")))
    })

    surfaces_r <- shiny::reactive({
      carte <- carte_r()
      if (is.null(carte)) return(NULL)
      events_surfaces(carte$raster, ugf_r())
    })

    output$tableau <- shiny::renderUI({
      s <- surfaces_r()
      if (is.null(s)) return(NULL)
      .events_tableau(s, carte_r()$classes, .events_libelles_evt(
        carte_r()$evenements, path_r(), i18n_r()), i18n_r())
    })

    invisible(list(surfaces = surfaces_r, couche = couche_affichee_r,
                   clic = clic_r, en_cours = en_cours, tache = tache))
  })
}
