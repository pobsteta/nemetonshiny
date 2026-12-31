# mod_regeneration_climat.R - sous-onglets " Contexte climatique " de
# reGeneration (spec 063 coeur, brief 2026-10-18 cablage).
#
# Quatre sous-onglets : tendances E-OBS / CHELSA / SAFRAN (cartes bivariees
# leaflet, a la resolution native de la source) et nuages annuels (plotly).
# Sidebar commune : rayon du cercle, periode, opacite, Calculer / Recalculer.
# Les calculs sont lances au CLIC, ou par l'etape `regen_climat` de " Tout
# calculer " (les trois cartes, E-OBS = 8 Go au premier usage) ; sinon
# l'onglet ne fait que relire le cache du projet.
#
# Ces fonctions sont appelees depuis `mod_regeneration_ui()` /
# `mod_regeneration_server()` : elles partagent leur `session` (memes ids,
# meme verrou `busy()` des calculs).

# ---- UI -----------------------------------------------------------------------

#' UI of the climate-context panel (spec 063)
#' @param ns Namespace function of the reGeneration module.
#' @param i18n Translator.
#' @noRd
.regen_climat_ui <- function(ns, i18n) {
  an_max <- as.integer(format(Sys.Date(), "%Y")) - 1L
  onglet_carte <- function(source) {
    bslib::nav_panel(i18n$t(paste0("regen_climat_onglet_", source)), value = source,
      leaflet::leafletOutput(ns(paste0("climat_carte_", source)), height = "68vh"))
  }
  sur_nuages <- sprintf("input['%s'] == 'nuages'", ns("climat_onglet"))
  hors_nuages <- sprintf("input['%s'] != 'nuages'", ns("climat_onglet"))

  bslib::nav_panel(i18n$t("regen_climat"),
    icon = bsicons::bs_icon("cloud-sun"),
    bslib::layout_sidebar(
      fillable = TRUE,
      sidebar = bslib::sidebar(
        position = "right", open = "always", width = 260,
        shiny::sliderInput(ns("climat_rayon_km"), i18n$t("regen_climat_rayon"),
          min = 10, max = 100, value = 25, step = 5, ticks = FALSE),
        shiny::conditionalPanel(hors_nuages,
          shiny::radioButtons(ns("climat_periode"), i18n$t("regen_climat_periode"),
            # Choix des annees par defaut, sur 2006-2020 : la periode de la
            # Figure 1 de L'IF n. 49.
            choiceValues = c("libre", "complete"),
            choiceNames = list(i18n$t("regen_climat_periode_libre"),
                               i18n$t("regen_climat_periode_complete")),
            selected = "libre"),
          shiny::conditionalPanel(
            sprintf("input['%s'] == 'libre'", ns("climat_periode")),
            shiny::sliderInput(ns("climat_periode_libre"), NULL,
              min = 1950, max = an_max, value = .REGEN_CLIMAT_PERIODE_DEFAUT, step = 1,
              sep = "", ticks = FALSE)),
          shiny::sliderInput(ns("climat_opacite"), i18n$t("regen_climat_opacite"),
            min = 0, max = 1, value = 0.8, step = 0.05, ticks = FALSE)),
        shiny::conditionalPanel(sur_nuages,
          shiny::radioButtons(ns("climat_nuages_source"), i18n$t("regen_climat_nuages_source"),
            choiceValues = c("chelsa", "safran", "eobs"),
            choiceNames = list("CHELSA (1 km)", "SAFRAN (8 km)", "E-OBS (0,1\u00b0)"),
            selected = "chelsa"),
          shiny::radioButtons(ns("climat_nuages_mode"), i18n$t("regen_climat_nuages_mode"),
            choiceValues = c("anomalie", "tendance_cumulee"),
            choiceNames = list(i18n$t("regen_climat_mode_anomalie"),
                               i18n$t("regen_climat_mode_tendance")),
            selected = "anomalie")),
        # Series CDS du projet (precipitations, T moyenne) : seul le diagramme
        # ombrothermique du clic (graphe 4, spec 036) en a encore besoin.
        shiny::conditionalPanel(sprintf("input['%s'] == 'eobs'", ns("climat_onglet")),
          bslib::input_task_button(ns("fetch_eobs_rr"), i18n$t("regen_eobs_rr_fetch"),
            icon = bsicons::bs_icon("cloud-download"),
            label_busy = i18n$t("regen_busy_generic"),
            type = "outline-secondary", class = "btn-sm w-100 mb-2 regen-calc-btn"),
          bslib::input_task_button(ns("fetch_eobs_tg"), i18n$t("regen_fetch_tg"),
            icon = bsicons::bs_icon("thermometer-half"),
            label_busy = i18n$t("regen_busy_generic"),
            type = "outline-secondary", class = "btn-sm w-100 mb-2 regen-calc-btn")),
        htmltools::tags$hr(class = "my-2"),
        bslib::input_task_button(ns("climat_calculer"), i18n$t("regen_climat_calculer"),
          icon = bsicons::bs_icon("play-fill"),
          label_busy = i18n$t("regen_busy_generic"),
          type = "primary", class = "btn-sm w-100 mb-2 regen-calc-btn"),
        shiny::actionButton(ns("climat_recalculer"), i18n$t("regen_climat_recalculer"),
          icon = bsicons::bs_icon("arrow-repeat"),
          class = "btn-outline-warning btn-sm w-100 regen-calc-btn")
      ),
      shiny::uiOutput(ns("climat_statut")),
      bslib::navset_card_underline(
        id = ns("climat_onglet"),
        onglet_carte("eobs"),
        onglet_carte("chelsa"),
        onglet_carte("safran"),
        bslib::nav_panel(i18n$t("regen_climat_onglet_nuages"), value = "nuages",
          # Le nuage anime occupe toute la hauteur utile de l'ecran.
          plotly::plotlyOutput(ns("climat_nuages"), height = "calc(100vh - 190px)"))
      ),
      shiny::uiOutput(ns("climat_attribution"))
    ))
}

# ---- Tache de calcul ------------------------------------------------------------

#' ExtendedTask of the climate context (maps and yearly clouds)
#'
#' One task for both kinds (`type = "carte"` or `"nuages"`): a single task
#' button (`climat_calculer`) can only be bound to one task. Persistent `future`
#' worker, like the other reGeneration tasks; the inline option runs it in the
#' session for the tests.
#' @noRd
.regen_climat_task <- function() {
  shiny::ExtendedTask$new(
    function(type, units, project_path, source, rayon_km, choix, dev_path, app_opts) {
      run <- function() {
        if (identical(type, "nuages")) {
          run_regeneration_nuages(units, project_path, source, rayon_km, choix)
        } else {
          run_regeneration_climat(units, project_path, source, rayon_km, choix)
        }
      }
      if (isTRUE(getOption("nemetonshiny.analyse_inline"))) {
        return(promises::promise(function(resolve, reject) {
          .later_sur(function() tryCatch(resolve(run()), error = function(e) reject(e)))
        }))
      }
      if (requireNamespace("future", quietly = TRUE)) {
        plan_classes <- class(future::plan())
        if (!any(c("multisession", "multicore", "cluster") %in% plan_classes)) {
          .ensure_async_plan()
        }
      }
      promises::future_promise({
        on.exit(utils::getFromNamespace(".release_worker_memory", "nemetonshiny")(), add = TRUE)
        if (!is.null(dev_path) && requireNamespace("pkgload", quietly = TRUE)) {
          pkgload::load_all(dev_path, quiet = TRUE)
        } else {
          loadNamespace("nemetonshiny")
        }
        options(nemeton.app_options = app_opts)
        fn <- utils::getFromNamespace(
          if (identical(type, "nuages")) "run_regeneration_nuages" else "run_regeneration_climat",
          "nemetonshiny")
        fn(units, project_path, source, rayon_km, choix)
      }, seed = TRUE)
    })
}

# ---- Helpers de presentation (purs) -----------------------------------------------

#' Toast label of a climate progress step, or NULL
#' @noRd
.regen_climat_step_label <- function(i18n, st) {
  if (is.null(st) || is.null(st$phase)) return(NULL)
  nom <- c(eobs = "E-OBS", chelsa = "CHELSA", safran = "SAFRAN")
  num <- function(x) suppressWarnings(as.integer(x %||% NA)[1])
  switch(st$phase,
    "climat:telechargement" = sprintf(i18n$t("regen_climat_etape_dl"), st$var %||% ""),
    "climat:mensualisation" = sprintf(i18n$t("regen_climat_etape_mensuel"),
                                      num(st$annee), num(st$i), num(st$n)),
    "climat:annee" = sprintf(i18n$t("regen_climat_etape_annee"),
                             nom[[st$source %||% "eobs"]] %||% "", num(st$annee),
                             num(st$i), num(st$n)),
    "climat:cache_hit" = i18n$t("regen_climat_etape_cache"),
    NULL)
}

#' Bivariate 10 x 10 legend of a climate map (HTML string)
#' @noRd
.regen_climat_legende <- function(meta, i18n) {
  pal <- meta$palette %||% list()
  per <- suppressWarnings(as.integer(meta$periode))
  mode <- meta$bornes$mode %||% "emprise"
  lib_mode <- switch(mode,
    france = i18n$t("regen_climat_bornes_france"),
    i18n$t("regen_climat_bornes_emprise"))
  sous_titre <- if (length(per) == 2L && all(is.finite(per)))
    sprintf("%d-%d \u00b7 %s", per[1], per[2], lib_mode) else lib_mode
  leg <- bivariate_legend_html(
    palette = stats::setNames(pal$colors, pal$classes),
    axis_x = i18n$t("regen_climat_axe_precip"),
    axis_y = i18n$t("regen_climat_axe_tmax"),
    title = i18n$t("regen_climat_legende_titre"),
    subtitle = sous_titre,
    ncol = pal$ncol,
    zero = pal$zero,
    x_range = meta$bornes$precip,
    y_range = meta$bornes$tmax)
  if (identical(meta$bornes$reason, "france_eobs_cache_missing")) {
    leg <- htmltools::tagList(leg, htmltools::tags$div(
      class = "small text-warning-emphasis mt-1", style = "max-width:220px;",
      i18n$t("regen_climat_bornes_relatives")))
  }
  as.character(leg)
}

#' Add the class raster of a climate map to a leaflet map or proxy
#'
#' Nearest neighbour only (`method = "ngb"`): a bilinear warp would invent
#' colours between two classes. The grid is the source's native one; leaflet's
#' Web Mercator projection is the only reprojection.
#' @noRd
.regen_climat_add_raster <- function(m, etat, op, groupe) {
  if (!identical(etat$status, "ok") || !inherits(etat$raster, "SpatRaster")) return(m)
  pal <- etat$meta$palette
  r <- terra::round(etat$raster)
  cmap <- leaflet::colorFactor(pal$colors, domain = pal$classes, na.color = "transparent")
  leaflet::addRasterImage(m, r, colors = cmap, opacity = op, project = TRUE,
    method = "ngb", group = groupe,
    options = leaflet::gridOptions(pane = "climatRaster"))
}

#' Axis titles of the yearly clouds
#' @noRd
.regen_nuages_axes <- function(meta, i18n) {
  if (identical(meta$mode, "tendance_cumulee")) {
    ans <- suppressWarnings(as.integer(meta$annees))
    debut <- if (length(ans)) min(ans) - (as.integer(meta$recul_min %||% 10L) - 1L) else NA
    list(x = sprintf(i18n$t("regen_climat_nuages_x_tendance"), debut),
         y = sprintf(i18n$t("regen_climat_nuages_y_tendance"), debut))
  } else {
    list(x = i18n$t("regen_climat_nuages_x_anomalie"),
         y = i18n$t("regen_climat_nuages_y_anomalie"))
  }
}

#' Animated plotly cloud (one frame per year, shared axes)
#' @noRd
.regen_nuages_plot <- function(res, i18n) {
  ax <- .regen_nuages_axes(res$meta, i18n)
  pts <- res$points; moy <- res$moyennes
  moy <- moy[is.finite(moy$x) & is.finite(moy$y), , drop = FALSE]
  zero_l <- list(color = "#9e9e9e", width = 1)
  p <- plotly::plot_ly()
  p <- plotly::add_trace(p, data = pts, x = ~x, y = ~y, frame = ~annee,
    type = "scattergl", mode = "markers", name = i18n$t("regen_climat_nuages_mailles"),
    marker = list(size = 4, opacity = 0.3, color = "#A3195B"), hoverinfo = "skip")
  p <- plotly::add_trace(p, data = moy, x = ~x, y = ~y, frame = ~annee,
    type = "scattergl", mode = "markers", name = i18n$t("regen_climat_nuages_moyenne"),
    marker = list(size = 11, color = "#FFFFFF", line = list(color = "#000000", width = 1.5)))
  p <- plotly::layout(p,
    xaxis = list(title = ax$x, range = res$limites$x, zeroline = TRUE,
                 zerolinecolor = zero_l$color),
    yaxis = list(title = ax$y, range = res$limites$y, zeroline = TRUE,
                 zerolinecolor = zero_l$color),
    showlegend = TRUE, legend = list(orientation = "h", y = -0.2))
  # scattergl n'anime qu'avec redraw = TRUE (seul `scatter` s'en passe).
  p <- plotly::animation_opts(p, frame = 600, transition = 0, redraw = TRUE)
  plotly::animation_slider(p, currentvalue = list(prefix = ""))
}

# ---- Serveur ------------------------------------------------------------------

#' Server side of the climate-context panel
#'
#' Called from `mod_regeneration_server()` with its session and lock helpers.
#'
#' @param task The `.regen_climat_task()` (bound to `climat_calculer` and part
#'   of the module's `busy()` lock by the caller).
#' @param units_sf Reactive of the project units.
#' @param deny_if_busy Lock guard of the module.
#' @param dev_path Package path in dev mode (worker reload), or `NULL`.
#' @param pipeline_req `reactiveVal` set by the caller with a `regen_climat`
#'   pipeline request: the three maps of the displayed radius and period are
#'   computed in turn (cached ones skipped), then the request is answered.
#' @return The `reactiveValues` state (one entry per source + `nuages`), used
#'   by the map click.
#' @noRd
.regen_climat_server <- function(input, output, session, i18n, app_state,
                                 units_sf, task, deny_if_busy, dev_path,
                                 pipeline_req = NULL) {
  cl <- shiny::reactiveValues(eobs = NULL, chelsa = NULL, safran = NULL,
                              nuages = NULL, running = FALSE, start = NULL,
                              pid = NULL, job = NULL, refresh = 0L)
  notif_id <- session$ns("climat_notif")
  couche <- i18n$t("regen_climat_couche")
  cercle_grp <- i18n$t("regen_climat_cercle")

  projet <- function() tryCatch(app_state$current_project$path, error = function(e) NULL)
  onglet <- function() input$climat_onglet %||% "eobs"
  rayon <- function() as.numeric(input$climat_rayon_km %||% 25)
  periode <- function() {
    p <- input$climat_periode %||% "libre"
    if (identical(p, "libre")) input$climat_periode_libre %||% .REGEN_CLIMAT_PERIODE_DEFAUT else p
  }
  source_nuages <- function() input$climat_nuages_source %||% "chelsa"
  mode_nuages <- function() input$climat_nuages_mode %||% "anomalie"
  # Periode de la source : la fin est bornee sur la donnee pour E-OBS seulement.
  periode_src <- function(s) .regen_climat_periode_source(periode(), s)
  demande_carte <- function(s) {
    list(type = "carte", source = s, choix = periode_src(s),
         cle = paste(projet(), s, rayon(), .regen_climat_periode(periode_src(s))$tag), etat = s)
  }
  # Ce que le sous-onglet courant demande : type, source, choix, cle d'etat.
  demande <- function() {
    o <- onglet()
    if (identical(o, "nuages")) {
      list(type = "nuages", source = source_nuages(), choix = mode_nuages(),
           cle = paste(projet(), source_nuages(), rayon(), mode_nuages()), etat = "nuages")
    } else {
      demande_carte(o)
    }
  }

  # --- Chargement paresseux DEPUIS LE CACHE seulement (aucun calcul) ---------
  shiny::observeEvent(
    list(input$climat_onglet, input$climat_rayon_km, input$climat_periode,
         input$climat_periode_libre, input$climat_nuages_source,
         input$climat_nuages_mode, units_sf(), cl$refresh), {
      pp <- projet(); if (is.null(pp) || is.null(units_sf())) return()
      d <- demande()
      cur <- shiny::isolate(cl[[d$etat]])
      if (!is.null(cur) && identical(cur$cle, d$cle)) return()
      if (identical(d$type, "nuages")) {
        res <- regeneration_nuages_cached(pp, d$source, rayon(), d$choix)
        cl$nuages <- if (!is.null(res))
          list(cle = d$cle, status = "ok", res = res, meta = res$meta) else
          list(cle = d$cle, status = "a_calculer", source = d$source)
      } else {
        x <- regeneration_climat_cached(pp, d$source, rayon(), d$choix)
        cl[[d$etat]] <- if (!is.null(x))
          c(list(cle = d$cle, status = "ok"), x) else
          list(cle = d$cle, status = "a_calculer", source = d$source)
      }
    }, ignoreNULL = FALSE)

  # --- Calcul au clic -------------------------------------------------------------
  lancer <- function(d = demande()) {
    if (deny_if_busy()) return(invisible(FALSE))
    if (deny_if_readonly(app_state, i18n)) {
      bslib::update_task_button("climat_calculer", state = "ready")
      return(invisible(FALSE))
    }
    pp <- projet(); units <- units_sf()
    if (is.null(pp) || is.null(units)) {
      bslib::update_task_button("climat_calculer", state = "ready")
      shiny::showNotification(i18n$t("regen_need_project"), type = "warning")
      return(invisible(FALSE))
    }
    unlink(file.path(.regen_climat_dir(pp), "climat_status.json"))
    # Cle d'etape de la carte (cf. utils_etape_a_jour_regen.R) : effacee au
    # lancement, ecrite au succes seulement (carte `ok`). Posee aussi par le
    # bouton, pour que la chaine sache que la carte a ete recalculee.
    if (identical(d$type, "carte")) {
      .etape_effacer_cle(.regen_etape_cache_dir(pp), .etape_regen_climat_nom(d$source))
      d$cle_etape <- .cle_etape_regen_climat(units, pp, d$source, rayon(), d$choix)
      d$pp_etape <- pp
    }
    cl$running <- TRUE; cl$start <- Sys.time(); cl$job <- d
    cl$pid <- shiny::isolate(app_state$project_id %||% app_state$current_project$id)
    shiny::showNotification(
      .running_notif_content(i18n$t("regen_climat_en_cours"), cl$start),
      id = notif_id, type = "message", duration = NULL)
    task$invoke(d$type, units, pp, d$source, rayon(), d$choix, dev_path, get_app_options())
    invisible(TRUE)
  }
  shiny::observeEvent(input$climat_calculer, lancer())

  # --- Etape " regen_climat " de " Tout calculer " -----------------------------
  # Les trois cartes du rayon et de la periode affiches, l'une apres l'autre sur
  # la tache unique. Une carte deja en cache n'est pas relancee : la chaine ne
  # repaie ni les 8 Go E-OBS ni les minutes CHELSA. Une source hors couverture
  # ou en echec n'arrete pas les suivantes ; le bilan par source part dans le
  # message de la reponse.
  pl <- shiny::reactiveVal(NULL)   # list(req, reste, bilan)

  .pipeline_repondre <- function(p) {
    pl(NULL)
    lib <- c(eobs = "E-OBS", chelsa = "CHELSA", safran = "SAFRAN")
    msg <- vapply(names(p$bilan), function(s) {
      b <- p$bilan[[s]]
      etat <- switch(b$statut,
        ok = i18n$t("regen_climat_bilan_ok"),
        cache = i18n$t("regen_climat_bilan_cache"),
        hors_couverture = i18n$t("regen_climat_bilan_hors"),
        donnees_insuffisantes = i18n$t("regen_climat_insuffisant"),
        erreur = sprintf(i18n$t("regen_climat_bilan_echec"), b$message %||% ""),
        i18n$t("regen_climat_indisponible"))
      paste0(lib[[s]], " : ", etat)
    }, character(1))
    reussies <- vapply(p$bilan, function(b) b$statut %in% c("ok", "cache"), logical(1))
    # Les trois cartes etaient a jour : l'etape est sautee, avec la date du
    # plus ancien calcul garde.
    if (all(vapply(p$bilan, function(b) identical(b$statut, "cache"), logical(1)))) {
      dates <- vapply(p$bilan, function(b) as.character(b$date %||% "?"), character(1))
      return(pipeline_answer(app_state, p$req, "skipped",
                             sprintf(i18n$t("pipeline_skip_etape_a_jour"), min(dates))))
    }
    # Une carte restee vide sur une panne (serveur muet, erreur) met l'etape en
    # echec, meme si les autres sont la : sa cle n'est pas posee, la relance la
    # refait. Hors couverture et donnees insuffisantes ne se relancent pas.
    panne <- !any(reussies) || any(vapply(p$bilan, function(b)
      b$statut %in% c("erreur", "indisponible"), logical(1)))
    pipeline_answer(app_state, p$req, if (panne) "error" else "ok",
                    paste(c(if (panne) i18n$t("pipeline_climat_vide"), msg),
                          collapse = " \u00b7 "))
  }

  .pipeline_suite <- function() {
    p <- pl(); if (is.null(p)) return(invisible(NULL))
    while (length(p$reste)) {
      s <- p$reste[1]; p$reste <- p$reste[-1]
      # Une carte en cache n'est sautee que si sa cle d'etape dit qu'elle a ete
      # produite avec les memes entrees (rayon, periode, emprise, fichiers
      # E-OBS, versions). Une carte en cache SANS cle valide (ancienne, ou
      # entrees changees) est recalculee : la presence d'un fichier ne dit pas
      # qu'il est a jour. Elle n'est PAS purgee avant : le recalcul l'ecrase
      # (`climat_tendance_bivariee(cache_path=)` ecrit, ne relit pas) et
      # l'ancienne reste en place si le recalcul echoue.
      pp <- projet()
      cache_ok <- regeneration_climat_cached(pp, s, rayon(), periode_src(s))
      date_ok <- .etape_a_jour(
        .regen_etape_cache_dir(pp), .etape_regen_climat_nom(s),
        .cle_etape_regen_climat(units_sf(), pp, s, rayon(), periode_src(s)),
        resultat_present = !is.null(cache_ok), forcer = p$req$forcer)
      if (!is.null(date_ok)) {
        p$bilan[[s]] <- list(statut = "cache", date = date_ok); next
      }
      pl(p)
      d <- demande_carte(s); d$pipeline <- TRUE
      if (isTRUE(lancer(d))) return(invisible(NULL))
      p$bilan[[s]] <- list(statut = "indisponible")
    }
    .pipeline_repondre(p)
  }

  # Bilan d'une carte lancee par la chaine, puis carte suivante.
  .pipeline_note <- function(d, statut, message = NULL) {
    if (!isTRUE(d$pipeline)) return(invisible(NULL))
    p <- pl(); if (is.null(p)) return(invisible(NULL))
    p$bilan[[d$source]] <- list(statut = statut, message = message)
    pl(p)
    .pipeline_suite()
  }

  if (!is.null(pipeline_req)) {
    shiny::observeEvent(pipeline_req(), {
      req <- pipeline_req()
      pl(list(req = req, reste = .REGEN_CLIMAT_SOURCES, bilan = list()))
      .pipeline_suite()
    })
  }

  # Recalcul : purge le cache PROJET du couple courant (jamais le cache machine
  # E-OBS ni les series du cercle), puis relance.
  shiny::observeEvent(input$climat_recalculer, {
    if (deny_if_busy()) return()
    if (deny_if_readonly(app_state, i18n)) return()
    pp <- projet(); if (is.null(pp)) {
      shiny::showNotification(i18n$t("regen_need_project"), type = "warning")
      return()
    }
    d <- demande()
    if (identical(d$type, "nuages")) {
      unlink(.regen_nuages_path(pp, d$source, rayon(), d$choix))
    } else {
      regeneration_climat_purge(pp, d$source, rayon(), d$choix)
    }
    cl[[d$etat]] <- NULL
    shiny::showNotification(i18n$t("regen_climat_recalcul_lance"), type = "message", duration = 4)
    lancer()
  })

  # Chrono + etape du coeur dans le toast, chaque seconde.
  shiny::observe({
    if (!isTRUE(cl$running)) return()
    shiny::invalidateLater(1000)
    etape <- .regen_climat_step_label(i18n, .regen_read_climat_step(shiny::isolate(projet())))
    lib <- if (is.null(etape)) i18n$t("regen_climat_en_cours") else
      paste0(i18n$t("regen_climat_en_cours"), " \u2014 ", etape)
    shiny::showNotification(.running_notif_content(lib, shiny::isolate(cl$start)),
      id = notif_id, type = "message", duration = NULL)
  })

  shiny::observeEvent(task$status(), {
    st <- task$status()
    if (!st %in% c("success", "error")) return()
    cl$running <- FALSE; cl$start <- NULL
    shiny::removeNotification(notif_id)
    d <- cl$job; cl$job <- NULL
    if (is.null(d)) return()
    if (!.est_projet_courant(app_state, cl$pid)) {
      # Resultat d'un autre projet : relire le cache du projet ouvert. La
      # chaine, lancee sur l'ancien projet, s'arrete la.
      cl[[d$etat]] <- NULL
      cl$refresh <- (shiny::isolate(cl$refresh) %||% 0L) + 1L
      if (isTRUE(d$pipeline) && !is.null(pl())) {
        p <- pl(); pl(NULL)
        pipeline_answer(app_state, p$req, "skipped", i18n$t("pipeline_no_project"))
      }
      return()
    }
    if (identical(st, "error")) {
      msg <- tryCatch({ task$result(); "" }, error = function(e) conditionMessage(e))
      shiny::showNotification(sprintf(i18n$t("regen_climat_echec"), msg),
                              type = "error", duration = 10)
      cl[[d$etat]] <- list(cle = d$cle, status = "indisponible", message = msg,
                           source = d$source)
      .pipeline_note(d, "erreur", msg)
      return()
    }
    res <- tryCatch(task$result(), error = function(e) NULL)
    if (identical(d$type, "nuages")) {
      ok <- identical(res$meta$status, "ok")
      cl$nuages <- c(list(cle = d$cle, source = d$source,
                          status = res$meta$status %||% "indisponible"),
                     if (ok) list(res = res), list(meta = res$meta))
    } else {
      meta <- res$carte %||% res$series %||% list(status = "indisponible")
      x <- if (identical(meta$status, "ok"))
        regeneration_climat_cached(projet(), d$source, rayon(), d$choix)
      cl[[d$etat]] <- if (!is.null(x)) c(list(cle = d$cle, status = "ok"), x) else
        list(cle = d$cle, status = if (identical(meta$status, "ok")) "indisponible" else
          meta$status %||% "indisponible", meta = meta, source = d$source,
          message = meta$message %||% NULL)
    }
    if (identical(cl[[d$etat]]$status, "ok")) {
      shiny::showNotification(i18n$t("regen_climat_termine"), type = "message", duration = 4)
      # Carte lue avec succes sur le disque : l'etape est a jour pour cette cle.
      if (identical(d$type, "carte") && !is.null(d$pp_etape)) {
        .etape_ecrire_cle(.regen_etape_cache_dir(d$pp_etape),
                          .etape_regen_climat_nom(d$source), d$cle_etape)
      }
    }
    .pipeline_note(d, cl[[d$etat]]$status %||% "indisponible")
  })

  # --- Bandeau de statut du sous-onglet courant ---------------------------------
  output$climat_statut <- shiny::renderUI({
    if (isTRUE(cl$running)) return(NULL)
    o <- onglet()
    e <- cl[[if (identical(o, "nuages")) "nuages" else o]]
    if (is.null(e)) return(NULL)
    boite <- function(classe, icone, ...) htmltools::div(
      class = paste("alert py-2 small d-flex align-items-center", classe),
      bsicons::bs_icon(icone, class = "me-2 flex-shrink-0"),
      htmltools::div(class = "flex-grow-1", ...))
    detail <- function() {
      x <- e$message %||% e$meta$message %||% e$meta$reason
      if (!is.null(x) && nzchar(x)) paste0(" : ", x) else ""
    }
    switch(e$status,
      a_calculer = boite("alert-info", "info-circle",
        i18n$t(if (identical(o, "nuages")) "regen_climat_nuages_a_calculer" else "regen_climat_a_calculer"),
        if (identical(e$source, "eobs") && !regen_climat_eobs_pret())
          htmltools::div(class = "mt-1 fw-semibold", i18n$t("regen_climat_eobs_1er_usage"))),
      ok = {
        per <- suppressWarnings(as.integer(e$meta$periode))
        if (!identical(o, "nuages") && length(per) == 2L && all(is.finite(per))) {
          htmltools::div(class = "text-muted small mb-1",
            sprintf(i18n$t("regen_climat_periode_utilisee"), per[1], per[2],
                    as.integer(e$meta$n_annees %||% NA)),
            " \u00b7 ", i18n$t("regen_climat_unite_totale"))
        }
      },
      hors_couverture = boite("alert-warning", "exclamation-triangle-fill",
                              i18n$t("regen_climat_hors_couverture")),
      donnees_insuffisantes = boite("alert-warning", "exclamation-triangle-fill",
                                    paste0(i18n$t("regen_climat_insuffisant"), detail())),
      boite("alert-warning", "exclamation-triangle-fill",
            paste0(i18n$t("regen_climat_indisponible"), detail())))
  })

  output$climat_attribution <- shiny::renderUI({
    o <- onglet()
    e <- cl[[if (identical(o, "nuages")) "nuages" else o]]
    att <- e$meta$attribution
    src <- if (identical(o, "nuages")) source_nuages() else o
    htmltools::tags$p(class = "text-muted small mt-1 mb-0",
      bsicons::bs_icon("c-circle", class = "me-1"),
      if (identical(src, "eobs")) i18n$t("regen_eobs_attribution") else att %||% "")
  })

  # --- Cartes : une par source, re-rendue quand son etat change ------------------
  lapply(.REGEN_CLIMAT_SOURCES, function(s) {
    id <- paste0("climat_carte_", s)
    output[[id]] <- leaflet::renderLeaflet({
      units <- units_sf(); shiny::req(units)
      etat <- cl[[s]]
      op <- max(0, min(1, as.numeric(shiny::isolate(input$climat_opacite) %||% 0.8)))
      geo_ugf <- tryCatch(sf::st_transform(units, 4326), error = function(e) units)
      m <- leaflet::leaflet() |>
        leaflet::addProviderTiles("OpenStreetMap", group = "OSM") |>
        leaflet::addProviderTiles("Esri.WorldImagery", group = "Satellite") |>
        leaflet::addMapPane("climatRaster", zIndex = 250) |>
        leaflet::addLayersControl(baseGroups = c("OSM", "Satellite"),
          overlayGroups = c(couche, cercle_grp, "UGF"),
          options = leaflet::layersControlOptions(collapsed = TRUE))
      m <- .regen_climat_add_raster(m, etat, op, couche)
      m <- leaflet::addPolygons(m, data = geo_ugf, group = "UGF", weight = 1.5,
        color = "#1f6feb", fillColor = "#1f6feb", fillOpacity = 0.05)
      cercle <- etat$cercle
      if (inherits(cercle, "sf")) {
        cercle <- tryCatch(sf::st_transform(cercle, 4326), error = function(e) cercle)
        m <- leaflet::addPolygons(m, data = cercle, group = cercle_grp, color = "#000000",
          weight = 1.5, fill = FALSE, opacity = 1)
      }
      if (identical(etat$status, "ok")) {
        m <- leaflet::addControl(m, html = .regen_climat_legende(etat$meta, i18n),
          position = "bottomright", layerId = paste0(id, "_legende"),
          className = "nmt-bivariate-control")
      }
      bb <- tryCatch(as.numeric(sf::st_bbox(if (inherits(cercle, "sf")) cercle else geo_ugf)),
                     error = function(e) NULL)
      if (!is.null(bb) && all(is.finite(bb))) m <- leaflet::fitBounds(m, bb[1], bb[2], bb[3], bb[4])
      m
    })
  })

  # Opacite : proxy sur la carte visible, sans re-rendu (zoom conserve).
  shiny::observeEvent(input$climat_opacite, {
    s <- onglet(); if (!s %in% .REGEN_CLIMAT_SOURCES) return()
    etat <- cl[[s]]; if (!identical(etat$status, "ok")) return()
    op <- max(0, min(1, as.numeric(input$climat_opacite)))
    proxy <- leaflet::leafletProxy(paste0("climat_carte_", s)) |> leaflet::clearGroup(couche)
    .regen_climat_add_raster(proxy, etat, op, couche)
  }, ignoreInit = TRUE)

  # --- Nuages annuels ------------------------------------------------------------
  output$climat_nuages <- plotly::renderPlotly({
    e <- cl$nuages
    if (is.null(e$res)) return(.regen_ctx_empty_plot(i18n$t("regen_climat_nuages_a_calculer")))
    p <- .regen_nuages_plot(e$res, i18n)
    m <- e$res$meta
    plotly::layout(p, annotations = list(list(
      text = sprintf(i18n$t("regen_climat_nuages_legende"), m$attribution %||% "",
                     as.integer(m$n_cellules %||% 0L)),
      xref = "paper", yref = "paper", x = 0, y = 1.06, showarrow = FALSE,
      xanchor = "left", font = list(size = 10, color = "#555555"))))
  })

  cl
}
