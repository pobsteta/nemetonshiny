# mod_validation_sampling.R - Spec 014 phase B (sous-onglet UI).
#
# Cinquieme sous-onglet de Suivi sanitaire : " Plan de validation ".
# Toujours visible quand une `monitoring_zone_id` est posee (pas
# mode-driven comme les couples FAST / FORDEAD). L'utilisateur choisit
# la source d'alerte (FORDEAD ou FAST) et genere un plan
# d'echantillonnage de validation terrain via le coeur
# `nemeton::create_validation_sampling_plan()`, encapsule cote app par
# `generate_validation_plan()`.
#
# Sortie : carte Leaflet (raster d'alerte + markers Validation / Temoin),
# table DT du plan, bouton " Persister dans samples.gpkg " et bouton
# " Exporter pour QGIS " qui livre le dossier QGIS ouvrable du plan, zippe.


#' Plan de validation sub-tab UI
#'
#' @param id Module namespace id.
#' @param source Optional character `"FAST"` or `"FORDEAD"`. When
#'   provided, the radio button " Source d'alerte " is omitted from
#'   the sidebar - the source is **fixed** for this instance. This is
#'   the mode used by `mod_monitoring`, which mounts two instances of
#'   the module (one per source, mode-driven visibility like the
#'   FAST / FORDEAD alerts and pixel map couples). v0.43.3.
#'   When `NULL`, the radio is shown (legacy behaviour).
#' @noRd
mod_validation_sampling_ui <- function(id, source = NULL) {
  ns <- shiny::NS(id)
  i18n <- get_i18n("fr")
  radio_ui <- if (is.null(source)) {
    shiny::radioButtons(
      ns("source"),
      label  = i18n$t("validation_source_label"),
      inline = TRUE,
      choices = c("FORDEAD" = "FORDEAD", "FAST" = "FAST"),
      selected = "FORDEAD"
    )
  } else {
    # Fixed source - surface it as a static badge so the user knows
    # *which* source this sub-tab targets without exposing a control.
    htmltools::div(
      class = "mb-2",
      htmltools::tags$small(class = "text-muted",
                            i18n$t("validation_source_label"), ":"),
      htmltools::tags$strong(
        class = "ms-1",
        if (identical(source, "FAST")) i18n$t("validation_source_fast_trend")
        else as.character(source)
      )
    )
  }
  is_fast <- identical(source, "FAST")
  # ----- Parametres : trend (FAST, spec 025) vs categoriel (FORDEAD/RECONFORT)
  param_ui <- if (is_fast) {
    # Plan sanitaire branche sur le trend (declin pluriannuel) - pas de
    # classes/temoins/tampon : la ponderation est continue (|pente|).
    htmltools::tagList(
      shiny::selectInput(
        ns("trend_index"), i18n$t("validation_trend_index_label"),
        choices = c("NDRE" = "NDRE", "NDMI" = "NDMI"), selected = "NDRE"
      ),
      shiny::dateRangeInput(
        ns("trend_win"), i18n$t("validation_trend_window_label"),
        start = "2017-01-01", end = Sys.Date(),
        weekstart = 1, separator = " \u2192 "
      ),
      shiny::numericInput(
        ns("n_validation"), i18n$t("validation_trend_n_plots_label"),
        value = 20L, min = 1L, max = 200L, step = 1L
      ),
      shiny::numericInput(
        ns("n_control"), i18n$t("validation_trend_n_control_label"),
        value = 5L, min = 0L, max = 100L, step = 1L
      ),
      shiny::numericInput(
        ns("seed"), i18n$t("validation_seed_label"),
        value = 42L, min = 0L, max = 1e6L, step = 1L
      ),
      # v0.87.x - les parametres de tendance (mois saison / annees min /
      # alpha) ne sont plus dupliques ici : ils sont definis dans l'onglet
      # " Alertes FAST " (mode Tendance) et reutilises via `trend_params_r`.
      htmltools::tags$small(
        class = "text-muted d-block mt-1",
        i18n$t("validation_trend_params_note")
      )
    )
  } else {
    htmltools::tagList(
      shiny::numericInput(
        ns("n_validation"),
        label = i18n$t("validation_n_validation_label"),
        value = 20L, min = 1L, max = 200L, step = 1L
      ),
      shiny::numericInput(
        ns("n_control"),
        label = i18n$t("validation_n_control_label"),
        value = 5L, min = 0L, max = 100L, step = 1L
      ),
      # spec 014 - ponderation du tirage. Continu (prop severite par pixel :
      # FORDEAD anomaly_index / RECONFORT score) = defaut, parite FAST ; les
      # classes ci-dessous restent le masque d'eligibilite. Uniforme = poids
      # par classe (historique).
      # ICD (mission 116) : tirage uniforme seulement, aucun raster continu.
      if (!identical(source, "ICD")) {
        shiny::radioButtons(
          ns("weighting"),
          label = i18n$t("validation_weighting_label"),
          choices = stats::setNames(
            c("continuous", "uniform"),
            c(i18n$t("validation_weighting_continuous"),
              i18n$t("validation_weighting_uniform"))
          ),
          selected = "continuous"
        )
      },
      # spec 021 - RECONFORT : masque categoriel 1/2/3, alertes c(2,3),
      # temoins c(1). FORDEAD : echelle 0-4.
      if (identical(source, "ICD")) {
        shiny::checkboxGroupInput(
          ns("classes"),
          label   = i18n$t("validation_classes_label"),
          choices = .validation_icd_choix(i18n, 4:1),
          selected = c("3", "4"),
          inline = FALSE
        )
      } else if (identical(source, "RECONFORT")) {
        shiny::checkboxGroupInput(
          ns("classes"),
          label   = i18n$t("validation_classes_label"),
          choices = stats::setNames(
            c("2", "3", "1"),
            c(i18n$t("reconfort_class_label_2"),
              i18n$t("reconfort_class_label_3"),
              i18n$t("reconfort_class_label_1"))
          ),
          selected = c("2", "3"),
          inline = FALSE
        )
      } else {
        shiny::checkboxGroupInput(
          ns("classes"),
          label   = i18n$t("validation_classes_label"),
          # Ordre decroissant de severite : 4, 3, 2, 1.
          choices = stats::setNames(
            c("4", "3", "2", "1"),
            c(i18n$t("validation_class_fordead_4"),
              i18n$t("validation_class_fordead_3"),
              i18n$t("validation_class_fordead_2"),
              i18n$t("validation_class_fordead_1"))
          ),
          selected = c("3", "4"),
          inline = FALSE
        )
      },
      if (identical(source, "ICD")) {
        shiny::checkboxGroupInput(
          ns("control_classes"),
          label   = i18n$t("validation_control_classes_label"),
          choices = .validation_icd_choix(i18n, 0:4),
          selected = "0",
          inline = FALSE
        )
      } else if (identical(source, "RECONFORT")) {
        shiny::checkboxGroupInput(
          ns("control_classes"),
          label   = i18n$t("validation_control_classes_label"),
          choices = c("1", "2", "3"),
          selected = "1",
          inline = TRUE
        )
      } else {
        shiny::checkboxGroupInput(
          ns("control_classes"),
          label   = i18n$t("validation_control_classes_label"),
          choices = c("0", "1", "2", "3", "4"),
          selected = "0",
          inline = TRUE
        )
      },
      shiny::uiOutput(ns("class_distribution")),
      shiny::numericInput(
        ns("buffer_m"),
        label = i18n$t("validation_buffer_label"),
        value = 0, min = 0, max = 100, step = 5
      ),
      shiny::numericInput(
        ns("seed"),
        label = i18n$t("validation_seed_label"),
        value = 42L, min = 0L, max = 1e6L, step = 1L
      )
    )
  }

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 320,
      title = i18n$t("validation_sampling_title"),

      radio_ui,
      if (identical(source, "ICD")) shiny::uiOutput(ns("icd_annee")),
      param_ui,
      shiny::actionButton(
        ns("generate"),
        label = if (is_fast) i18n$t("validation_trend_generate_btn")
                else i18n$t("validation_generate_btn"),
        icon  = shiny::icon("play"),
        class = "btn-primary mt-2"
      ),
      shiny::hr(),
      shiny::actionButton(
        ns("persist"),
        label = i18n$t("validation_persist_btn"),
        icon  = shiny::icon("save"),
        class = "btn-outline-secondary",
        disabled = NA
      ),
      shiny::downloadButton(
        ns("export_qgis"),
        label = i18n$t("validation_export_qgis_btn"),
        icon  = shiny::icon("file-export"),
        class = "btn-outline-secondary",
        disabled = NA
      )
    ),
    shiny::uiOutput(ns("panel")),
    shiny::uiOutput(ns("table_panel"))
  )
}


#' Plan de validation sub-tab server
#'
#' @param id Module namespace id.
#' @param app_state Parent reactiveValues with `language`,
#'   `current_project`.
#' @param zone_id_r Reactive returning the active monitoring zone id.
#' @param run_zone_id_r Reactive returning the zone the FAST mask is computed
#'   and cached on (the `_tot` zone). `zone_id_r` (the stratum) only bounds the
#'   draw and the display. FAST only: FORDEAD and RECONFORT resolve `_tot`
#'   themselves from the project (missions 019 and 021). Defaults to `zone_id_r`
#'   for back-compat.
#' @param mode_r Reactive returning the parent sidebar mode
#'   (`"quick"` / `"health"`). When `source_fixed` is NULL, drives
#'   the default of the inner `source` radio. Unused when the source
#'   is fixed.
#' @param thresholds_r Reactive returning the FAST sidebar thresholds
#'   `list(ndvi, nbr, window_days)`.
#' @param date_range_r Reactive returning the parent date range.
#' @param source_fixed Optional character `"FAST"` or `"FORDEAD"`.
#'   When non-NULL, the module ignores `input$source` (which the UI
#'   omits) and uses this value verbatim. Pair with
#'   [mod_validation_sampling_ui()] called with the same `source`.
#'   v0.43.3.
#' @noRd
mod_validation_sampling_server <- function(id, app_state,
                                           zone_id_r,
                                           mode_r,
                                           thresholds_r,
                                           date_range_r,
                                           trend_params_r = shiny::reactive(NULL),
                                           source_fixed = NULL,
                                           run_zone_id_r = zone_id_r,
                                           icd_annee_r = shiny::reactive(NULL),
                                           icd_result_dir_r = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {

    i18n_r <- shiny::reactive({
      get_i18n(app_state$language %||% "fr")
    })

    # Reactive that returns the active source for this module instance.
    # Either the fixed value passed at construction, or whatever the
    # user picked in the radio.
    current_source <- shiny::reactive({
      if (!is.null(source_fixed)) return(as.character(source_fixed))
      as.character(input$source %||% "FORDEAD")
    })

    # Default the source radio to whatever the parent sidebar mode is
    # at first sub-tab open. After that the user owns the choice - the
    # observer only fires once per parent-mode flip.
    # No-op when source is fixed (the radio doesn't exist).
    if (is.null(source_fixed)) {
      last_mode <- shiny::reactiveVal(NULL)
      shiny::observe({
        m <- mode_r()
        if (is.null(m) || identical(m, last_mode())) return()
        last_mode(m)
        target <- if (identical(m, "quick")) "FAST" else "FORDEAD"
        if (!identical(input$source, target)) {
          shiny::updateRadioButtons(session, "source", selected = target)
        }
      })
    }

    # ICD (mission 116) : l'annee est celle de l'onglet ICD ; on la rappelle.
    output$icd_annee <- shiny::renderUI({
      an <- suppressWarnings(as.integer(icd_annee_r()))
      if (length(an) != 1L || is.na(an)) return(NULL)
      htmltools::div(
        class = "small text-muted mb-2",
        sprintf(i18n_r()$t("validation_icd_annee_fmt"), an))
    })

    # Libelles des classes FORDEAD (4 = sol nu ... 1 = faible), traduits dans
    # la langue courante : l'UI les pose en dur en francais. Le resultat
    # alimente le checkbox `classes` via updateCheckboxGroupInput (preserve la
    # selection courante). FAST (trend) et RECONFORT n'ont pas ces cases, et
    # `.fordead_class_labels()` ne rend que des libelles FORDEAD : on saute
    # donc l'observateur pour ces deux sources.
    shiny::observe({
      i18n <- i18n_r()
      src  <- current_source()
      if (identical(src, "ICD")) {
        # Niveaux de l'ICD, dans la langue courante (4 a 1 ; temoins 0 a 4).
        shiny::updateCheckboxGroupInput(
          session, "classes", choices = .validation_icd_choix(i18n, 4:1),
          selected = input$classes %||% c("3", "4"))
        shiny::updateCheckboxGroupInput(
          session, "control_classes", choices = .validation_icd_choix(i18n, 0:4),
          selected = input$control_classes %||% "0")
        return()
      }
      if (identical(src, "RECONFORT") || identical(src, "FAST")) return()
      labels <- .fordead_class_labels(i18n)
      # Ordre decroissant de severite : 4, 3, 2, 1.
      shiny::updateCheckboxGroupInput(
        session, "classes",
        choices = stats::setNames(
          c("4", "3", "2", "1"),
          c(labels[["4"]], labels[["3"]],
            labels[["2"]], labels[["1"]])
        ),
        selected = input$classes %||% c("3", "4")
      )
    })

    # Classified alert mask (0-4) for the current source/zone, read from
    # the project cache (no compute - best-effort). This is the raster
    # whose class values the `classes` / `control_classes` filters act on,
    # so its distribution drives both the on-screen hint and the
    # control-class auto-relax. Returns NULL when no cached mask exists.
    alert_mask_r <- shiny::reactive({
      # PERF/UX - ne toucher la base monitoring + lire le raster d'alerte
      # QUE lorsque l'onglet Sante est reellement actif. Sinon cette
      # reactive se re-evalue a chaque changement de `current_project` (donc
      # a chaque chargement de projet depuis l'Accueil), ouvrant une
      # connexion DB + lisant un raster hors du chemin de chargement, et
      # l'observateur auto-relax ci-dessous fait fuiter son toast " Aucun
      # pixel sain " par-dessus la carte. Meme garde que `pixel_stack_r`
      # (v0.75.2) : `active_main_tab` est expose par app_server.
      shiny::req(identical(app_state$active_main_tab, "monitoring"))
      proj <- app_state$current_project
      if (is.null(proj) || is.null(proj$path)) return(NULL)
      # Zone choisie (`zone_id_r`), comme la generation : l'histogramme et
      # l'auto-relachement des temoins lisaient la zone de la metadata.
      zid <- suppressWarnings(as.integer(zone_id_r()))
      if (length(zid) != 1L || is.na(zid)) return(NULL)
      src <- current_source()
      if (identical(src, "ICD")) {
        return(.icd_mask_pour_module(proj, zid, run_zone_id_r(),
                                     icd_annee_r(), icd_result_dir_r()))
      }
      # Mission 109 : FORDEAD et RECONFORT sont lus par le coeur dans les dossiers
      # par source (`.read_categorical_mask_stratum()`), sans test d'existence
      # d'un dossier non suffixe (qui n'existe plus apres la migration) ; seul
      # le masque FAST de l'echantillonnage a son propre dossier.
      cd <- file.path(proj$path, "cache", "layers", "fast_sampling")
      con <- get_monitoring_db_connection(project = proj, read_only = TRUE)
      if (is.null(con)) return(NULL)
      on.exit(close_monitoring_db_connection(con), add = TRUE)
      # FAST : masque lu sur `_tot` puis decoupe a la strate (mission 017).
      if (!src %in% c("FORDEAD", "RECONFORT")) {
        return(.read_fast_mask_stratum(
          con, zid, run_zone_id_r(), cd,
          source_s2 = .source_s2_declaree(
            "fast", project_source_s2(proj$metadata))))
      }
      # FORDEAD (mission 019) / RECONFORT (mission 021) : masque lu sur `_tot`
      # puis decoupe a la strate.
      .read_categorical_mask_stratum(con, proj, zid, src)
    })

    class_distribution_r <- shiny::reactive({
      .validation_class_distribution(alert_mask_r())
    })

    # Distribution hint : "Distribution du raster : 0=0, 1=0, ..., 4=8471".
    # Plus a help note when no healthy (class 0) pixel exists.
    output$class_distribution <- shiny::renderUI({
      i18n <- i18n_r()
      dist <- class_distribution_r()
      if (is.null(dist)) return(NULL)
      body <- paste(sprintf("%s=%d", names(dist), dist), collapse = ", ")
      # Classe " saine " propre au moteur : 0 pour FAST/FORDEAD, 1 pour
      # RECONFORT (0 = pas de donnee) - le message s'affichait toujours.
      saine <- .validation_classe_saine(current_source())
      note <- if (isTRUE((dist[[saine]] %||% 0L) == 0L)) {
        htmltools::tags$div(
          class = "text-warning small mt-1",
          i18n$t("validation_no_healthy_pixel_hint"))
      } else NULL
      htmltools::div(
        class = "small text-muted mt-1 mb-2",
        htmltools::tags$em(sprintf(
          i18n$t("validation_class_distribution_fmt"), body)),
        note
      )
    })

    # Auto-relax : when the alert mask has no class-0 cell and the user
    # has not touched `control_classes` (still the c("0") default), switch
    # the selection to the lowest present class so control plots can be
    # drawn at all. Fires once.
    auto_relax_done <- shiny::reactiveVal(FALSE)
    shiny::observe({
      # FAST = trend (pas de masque categoriel ni de cases temoins).
      if (identical(current_source(), "FAST")) return()
      if (isTRUE(auto_relax_done())) return()
      dist <- class_distribution_r()
      if (is.null(dist)) return()
      present <- as.integer(names(dist))[dist > 0L]
      if (!length(present)) return()
      saine <- .validation_classe_saine(current_source())
      cur <- input$control_classes %||% saine
      if (!(as.integer(saine) %in% present) && identical(sort(cur), saine)) {
        relaxed <- as.character(min(present))
        shiny::updateCheckboxGroupInput(session, "control_classes",
                                        selected = relaxed)
        auto_relax_done(TRUE)
        shiny::showNotification(
          sprintf(i18n_r()$t("validation_control_auto_relaxed"), relaxed),
          type = "warning", duration = 6
        )
      }
    })

    # The plan reactive : only fires on the Generate button. eventReactive
    # makes input changes invalidate the value silently - the user must
    # re-click Generate to get a fresh plan.
    plan_rv <- shiny::reactiveVal(NULL)
    plan_error <- shiny::reactiveVal(NULL)
    # Garde anti-clics : empeche de relancer une generation tant que la
    # precedente n'est pas terminee (le tirage + lecture raster est lourd).
    generating <- shiny::reactiveVal(FALSE)

    # Generation effective du plan. Appelee en differe (onFlushed) par
    # l'observateur du bouton, pour que la notification " calcul en cours "
    # s'affiche AVANT le calcul lourd.
    run_generate <- function() {
      plan_rv(NULL)
      plan_error(NULL)
      proj <- app_state$current_project
      if (is.null(proj)) return()
      con <- get_monitoring_db_connection(project = proj)
      if (is.null(con)) {
        plan_error(list(class = "validation_no_db",
                        message = "Monitoring DB not configured"))
        return()
      }
      on.exit(close_monitoring_db_connection(con), add = TRUE)

      # Zone d'echantillonnage = zone choisie dans le selecteur " Zone de
      # suivi " (`zone_id_r`), PAS la zone memorisee dans la metadata (qui
      # peut pointer sur une zone d'un autre projet / une essence obsolete).
      zid <- suppressWarnings(as.integer(zone_id_r()))
      if (length(zid) != 1L || is.na(zid)) zid <- NULL

      # ----- FAST = plan sanitaire branche sur le trend (spec 025) -------
      # Ponderation continue par |pente| ; pas de classes/temoins/tampon.
      if (identical(current_source(), "FAST")) {
        win <- input$trend_win
        # Definition de tendance reutilisee depuis Alertes FAST (mois /
        # annees min / alpha) ; repli sur les defauts coeur si indisponible.
        tp <- trend_params_r() %||% list()
        months_v    <- tp$months %||% 6:9
        min_years_v <- as.integer(tp$min_years %||% 4L)
        alpha_v     <- as.numeric(tp$alpha %||% 0.05)
        res <- tryCatch(
          generate_trend_sanitary_plan(
            con              = con,
            project          = proj,
            zone_id          = zid,
            index            = input$trend_index %||% "NDRE",
            n_plots          = as.integer(input$n_validation %||% 20L),
            n_control        = as.integer(input$n_control %||% 5L),
            date_from        = if (length(win) == 2L) win[1] else NULL,
            date_to          = if (length(win) == 2L) win[2] else NULL,
            months           = months_v,
            min_years        = min_years_v,
            min_obs_per_year = 2L,
            alpha            = alpha_v,
            seed             = as.integer(input$seed %||% 42L),
            run_zone_id      = run_zone_id_r()
          ),
          error = function(e) e
        )
        if (inherits(res, "error")) {
          plan_error(list(class = setdiff(class(res),
                                          c("error", "condition")),
                          message = conditionMessage(res)))
          return()
        }
        plan_rv(res)
        n_temoin <- tryCatch(
          sum(as.character(res$type) == "Temoin", na.rm = TRUE),
          error = function(e) 0L
        )
        if (as.integer(input$n_control %||% 5L) > 0L && n_temoin == 0L) {
          shiny::showNotification(
            i18n_r()$t("validation_no_control_warning"),
            type = "warning", duration = 8
          )
        }
        return()
      }

      # spec 021 - RECONFORT : classes categorielles 1/2/3 (alertes 2/3,
      # temoin 1) au lieu de l'echelle 0-4 FORDEAD/FAST. Les defauts
      # ci-dessous ne servent que si la selection est videe (input NULL).
      is_reconfort <- identical(current_source(), "RECONFORT")
      classes_int <- as.integer(
        input$classes %||% (if (is_reconfort) c("2", "3") else c("3", "4")))
      control_int <- as.integer(
        input$control_classes %||% (if (is_reconfort) "1" else "0"))
      n_control_req <- as.integer(input$n_control %||% 5L)
      th <- thresholds_r()
      dr <- date_range_r()
      res <- tryCatch(
        generate_validation_plan(
          con             = con,
          project         = proj,
          source          = current_source(),
          zone_id         = zid,
          n_validation    = as.integer(input$n_validation %||% 20L),
          n_control       = n_control_req,
          classes         = classes_int,
          control_classes = control_int,
          buffer_m        = as.numeric(input$buffer_m %||% 0),
          # spec 014 - ponderation continue (FORDEAD/RECONFORT). NULL sur FAST
          # (chemin trend separe) -> "uniform". Le service replie proprement en
          # uniforme si la couche de severite est absente.
          weighting       = input$weighting %||% "uniform",
          seed            = as.integer(input$seed %||% 42L),
          run_zone_id     = run_zone_id_r(),
          ndvi_threshold  = th$ndvi,
          nbr_threshold   = th$nbr,
          window_days     = th$window_days %||% 30L,
          date_from       = if (length(dr) == 2L) dr[1] else NULL,
          date_to         = if (length(dr) == 2L) dr[2] else NULL,
          # v0.52.15 - index mono-indice (spec 017). `th$index` est
          # alimente par le retour `index_r` de mod_monitoring_fast_alerts
          # (cf. v0.52.14) pour le source FAST. Source FORDEAD est
          # `index`-agnostic mais le param est inoffensif.
          index           = th$index,
          annee           = icd_annee_r(),
          result_dir      = icd_result_dir_r()
        ),
        error = function(e) e
      )
      if (inherits(res, "error")) {
        plan_error(list(class = setdiff(class(res), c("error",
                                                      "condition")),
                        message = conditionMessage(res)))
        return()
      }
      plan_rv(res)

      # Deliverable 5 - the coeur warns (cli) "No cell matching
      # control_classes" and returns 0 temoins silently. Surface a clean
      # UI toast when control plots were requested but none came back.
      n_temoin <- tryCatch(
        sum(as.character(res$type) == "Temoin", na.rm = TRUE),
        error = function(e) 0L
      )
      if (n_control_req > 0L && n_temoin == 0L) {
        shiny::showNotification(
          i18n_r()$t("validation_no_control_warning"),
          type = "warning", duration = 8
        )
      }
    }

    shiny::observeEvent(input$generate, {
      if (deny_if_readonly(app_state)) return()
      if (isTRUE(shiny::isolate(generating()))) return()  # garde anti-clics
      generating(TRUE)
      notif_id <- session$ns("plan_generating")
      # Message bas-droite " generation en cours " affiche TOUT DE SUITE.
      shiny::showNotification(
        i18n_r()$t("validation_generating"),
        id = notif_id, type = "message", duration = NULL
      )
      # Calcul apres le flush (onFlushed) : la notif part au client avant
      # le calcul lourd (un observateur synchrone ne flush qu'a sa sortie).
      session$onFlushed(function() {
        on.exit({
          shiny::removeNotification(notif_id, session = session)
          shiny::isolate(generating(FALSE))
        }, add = TRUE)
        shiny::isolate(run_generate())
      }, once = TRUE)
    })

    # Invalidate the result silently if the user touches any input
    # after the plan was generated - the toast hint is rendered in the
    # panel state.
    shiny::observe({
      # Categoriel (FORDEAD/RECONFORT) + trend (FAST) : on depend des deux
      # jeux d'inputs ; ceux absents dans un mode valent NULL (sans effet).
      input$source; input$n_validation; input$n_control;
      input$classes; input$control_classes; input$buffer_m; input$seed
      input$trend_index; input$trend_win
      # Only invalidate if a plan exists already.
      if (!is.null(plan_rv())) {
        plan_rv(NULL)
        plan_error(NULL)
      }
    }) |> shiny::bindEvent(
      input$source, input$n_validation, input$n_control,
      input$classes, input$control_classes, input$buffer_m, input$seed,
      input$trend_index, input$trend_win,
      ignoreInit = TRUE
    )

    # Cache_dir resolver for the alert raster overlay on the map.
    alert_raster_r <- shiny::reactive({
      plan <- plan_rv()
      if (is.null(plan)) return(NULL)
      proj <- app_state$current_project
      if (is.null(proj) || is.null(proj$path)) return(NULL)
      zone_id <- as.integer(plan$zone_id[1])
      src <- as.character(plan$source[1])
      if (identical(src, "ICD")) {
        return(.icd_mask_pour_module(proj, zone_id, run_zone_id_r(),
                                     icd_annee_r(), icd_result_dir_r()))
      }
      cd <- file.path(proj$path, "cache", "layers", "fast_sampling")
      con <- get_monitoring_db_connection(project = proj, read_only = TRUE)
      if (is.null(con)) return(NULL)
      on.exit(close_monitoring_db_connection(con), add = TRUE)
      if (!src %in% c("FORDEAD", "RECONFORT")) {
        return(.read_fast_mask_stratum(
          con, zone_id, run_zone_id_r(), cd,
          source_s2 = .source_s2_declaree(
            "fast", project_source_s2(proj$metadata))))
      }
      .read_categorical_mask_stratum(con, proj, zone_id, src)
    })

    # Panel : empty state, error state, generating state, or the map.
    output$panel <- shiny::renderUI({
      i18n <- i18n_r()
      err  <- plan_error()
      plan <- plan_rv()

      if (!is.null(err)) {
        # FAST trend : aucun declin significatif sur la fenetre -> message
        # dedie (!= " zone saine " du masque categoriel count/rolling).
        empty_trend <- "validation_empty_trend" %in% err$class
        empty_mask  <- "validation_empty_mask" %in% err$class
        # spec 014 - raster de severite non georeference / non alignable
        # (ponderation continue) : message dedie, != " pas de masque ".
        weight_mismatch <- "validation_weight_mismatch" %in% err$class
        no_icd <- "validation_no_icd" %in% err$class
        title_key <- if (no_icd) {
          "validation_no_icd_title"
        } else if (empty_trend) {
          "validation_empty_trend_title"
        } else if (empty_mask) {
          "validation_empty_mask_title"
        } else if (weight_mismatch) {
          "validation_weight_mismatch_title"
        } else {
          "validation_no_mask_title"
        }
        body_key <- if (no_icd) {
          "validation_no_icd_body"
        } else if (empty_trend) {
          "validation_empty_trend_body"
        } else if (empty_mask) {
          "validation_empty_mask_body"
        } else if (weight_mismatch) {
          "validation_weight_mismatch_msg"
        } else {
          "validation_no_mask_body"
        }
        css <- if (empty_trend || empty_mask)
          "alert alert-success" else "alert alert-warning"
        return(htmltools::div(
          class = paste("p-4 m-3", css),
          htmltools::h5(i18n$t(title_key)),
          htmltools::p(i18n$t(body_key)),
          htmltools::tags$small(class = "text-muted", err$message)
        ))
      }
      if (is.null(plan)) {
        return(htmltools::div(
          class = "p-4 text-center text-muted",
          bsicons::bs_icon("compass",
                           class = "fs-1 d-block mx-auto mb-3"),
          htmltools::p(i18n$t("validation_idle_hint"))
        ))
      }
      leaflet::leafletOutput(session$ns("map"), height = "55vh")
    })

    output$map <- leaflet::renderLeaflet({
      plan <- plan_rv()
      if (is.null(plan) || !nrow(plan)) return(NULL)
      i18n <- i18n_r()

      plan_ll <- sf::st_transform(plan, 4326)
      coords <- sf::st_coordinates(plan_ll)
      types  <- as.character(plan_ll$type)
      # FAST trend : plan sanitaire (source "FAST_TREND"), couleur continue
      # par severite (|pente|) ; FORDEAD/RECONFORT : 2 couleurs categorielles.
      is_trend <- identical(as.character(plan_ll$source[1] %||% ""),
                            "FAST_TREND")

      sev_pal <- NULL
      if (is_trend) {
        av <- suppressWarnings(as.numeric(plan_ll$alert_value))
        av[is.na(av)] <- 0
        sev_max <- max(av, 0, na.rm = TRUE)
        sev_pal <- leaflet::colorNumeric(
          c("#2CA02C", "#FFD27F", "#FF9933", "#D62728"),
          domain = c(0, if (sev_max > 0) sev_max else 1)
        )
        is_temoin <- types == "Temoin"
        fill <- ifelse(is_temoin, "#7F7F7F", sev_pal(av))
        idx_lbl <- as.character(plan_ll$index[1] %||% "NDRE")
        popups <- vapply(seq_len(nrow(plan_ll)), function(i) {
          sprintf(
            "<strong>%s</strong><br/>%s<br/>%s : %s",
            htmltools::htmlEscape(as.character(plan_ll$plot_id[i])),
            htmltools::htmlEscape(types[i]),
            htmltools::htmlEscape(idx_lbl),
            if (is_temoin[i]) "0" else sprintf("%+.4f /an", av[i])
          )
        }, character(1))
      } else {
        colors <- c(Validation = "#2CA02C", Temoin = "#7F7F7F")
        types[!types %in% names(colors)] <- "Validation"
        fill <- unname(colors[types])
        # spec 014 - ponderation continue : le plan porte `alert_weight`
        # (severite brute au point tire). Ajoute a l'infobulle quand present.
        has_weight <- "alert_weight" %in% names(plan_ll)
        wt <- if (has_weight)
          suppressWarnings(as.numeric(plan_ll$alert_weight)) else NULL
        sev_lbl <- i18n$t("validation_alert_weight_col")
        popups <- vapply(seq_len(nrow(plan_ll)), function(i) {
          base <- sprintf(
            "<strong>%s</strong><br/>%s \u2014 class %s<br/>visit_order: %d",
            htmltools::htmlEscape(as.character(plan_ll$plot_id[i])),
            htmltools::htmlEscape(types[i]),
            htmltools::htmlEscape(as.character(
              plan_ll$alert_class[i] %||% NA)),
            as.integer(plan_ll$visit_order[i] %||% NA))
          if (has_weight && is.finite(wt[i])) {
            base <- sprintf("%s<br/>%s : %.3g", base,
                            htmltools::htmlEscape(sev_lbl), wt[i])
          }
          base
        }, character(1))
      }

      # v0.45.0 - overlay UGF (polygones bleu vif) pour le repere spatial.
      ugf_4326 <- .ugf_for_overlay(app_state$current_project)

      m <- leaflet::leaflet() |>
        leaflet::addProviderTiles("OpenStreetMap",     group = "OSM") |>
        leaflet::addProviderTiles("Esri.WorldImagery", group = "Satellite") |>
        leaflet::addLayersControl(
          baseGroups    = c("OSM", "Satellite"),
          overlayGroups = if (!is.null(ugf_4326)) "UGF" else NULL,
          options       = leaflet::layersControlOptions(collapsed = TRUE)
        )

      # Overlay du masque categoriel sous les marqueurs - uniquement
      # FORDEAD/RECONFORT (le plan trend ne repose pas sur un masque 0-4).
      if (!is_trend) {
        r <- alert_raster_r()
        if (!is.null(r) && inherits(r, "SpatRaster") &&
            terra::ncell(r) > 0L) {
          ov <- .validation_overlay_style(
            r, as.character(plan_ll$source[1] %||% current_source()),
            i18n, index = if ("index" %in% names(plan_ll))
              as.character(plan_ll$index[1]) else NULL)
          r_show <- ov$r_show
          pal    <- ov$pal
          m <- m |>
            leaflet::addRasterImage(r_show, colors = pal, opacity = 0.55,
                                    method = "ngb") |>
            leaflet::addLegend(
              position = "bottomright", colors = ov$legend$colors,
              labels = ov$legend$labels, title = ov$legend$title,
              opacity = 0.95
            )
        }
      }

      if (!is.null(ugf_4326)) {
        m <- m |>
          leaflet::addPolygons(
            data        = ugf_4326,
            group       = "UGF",
            color       = "#1f78b4",
            weight      = 2,
            opacity     = 0.9,
            fillOpacity = 0
          )
      }

      m <- m |>
        leaflet::addCircleMarkers(
          lng = coords[, "X"], lat = coords[, "Y"],
          radius = 7, weight = 1, color = "#000",
          fillColor = fill, fillOpacity = 0.95,
          popup = popups
        )

      if (is_trend) {
        m |>
          leaflet::addLegend(
            position = "bottomright", pal = sev_pal, values = av,
            title = sprintf(i18n$t("validation_trend_legend_title"), idx_lbl),
            opacity = 0.95
          ) |>
          leaflet::addLegend(
            position = "bottomright", colors = "#7F7F7F",
            labels = i18n$t("validation_legend_temoin"), opacity = 0.95
          )
      } else {
        m |>
          leaflet::addLegend(
            position = "bottomright",
            colors   = unname(colors),
            labels   = c(i18n$t("validation_legend_validation"),
                         i18n$t("validation_legend_temoin")),
            title    = NULL,
            opacity  = 0.95
          )
      }
    })

    output$table_panel <- shiny::renderUI({
      if (is.null(plan_rv())) return(NULL)
      htmltools::div(
        class = "p-3",
        DT::DTOutput(session$ns("table"))
      )
    })

    output$table <- DT::renderDT({
      plan <- plan_rv()
      if (is.null(plan)) return(NULL)
      df <- sf::st_drop_geometry(plan)
      # `alert_weight` (spec 014, mode continu) insere apres `alert_value` ;
      # absent en mode uniforme et sur FAST categoriel (intersect le retire).
      keep <- intersect(
        c("plot_id", "type", "alert_value", "alert_weight", "index",
          "alert_class", "visit_order", "source", "source_run_id",
          "generated_at"),
        names(df)
      )
      DT::datatable(df[, keep, drop = FALSE], rownames = FALSE,
                    options = list(pageLength = 10, dom = "tip"))
    })

    # Persist + Export QGIS buttons : disable state mirrors plan_rv().
    shiny::observe({
      enabled <- !is.null(plan_rv())
      shiny::updateActionButton(session, "persist",
                                disabled = !enabled)
      # Handler JS reel (custom.js) : le message `shiny:disabled` n'avait
      # aucun ecouteur, et le bouton d'export restait cliquable sans plan.
      session$sendCustomMessage(
        "nemetonSetDisabled",
        list(id = session$ns("export_qgis"), disabled = !enabled)
      )
    })

    shiny::observeEvent(input$persist, {
      if (deny_if_readonly(app_state)) return()
      i18n <- i18n_r()
      plan <- plan_rv()
      proj <- app_state$current_project
      if (is.null(plan) || is.null(proj) || is.null(proj$path)) return()
      n <- tryCatch(
        persist_validation_plan(plan, proj$path),
        error = function(e) e
      )
      if (inherits(n, "error")) {
        shiny::showNotification(
          sprintf("%s: %s", i18n$t("validation_persist_btn"),
                  conditionMessage(n)),
          type = "error", duration = 8
        )
        return()
      }
      shiny::showNotification(
        sprintf(i18n$t("validation_persisted_toast"), as.integer(n)),
        type = "message", duration = 5
      )
    })

    output$export_qgis <- shiny::downloadHandler(
      filename = function() {
        # Dossier ouvrable zippe (cf. qgis_zip_livraison) : le `.qgz` seul
        # s'ouvrirait sans couche.
        sprintf("validation_%s.zip", format(Sys.time(), "%Y%m%dT%H%M%S"))
      },
      content = function(file) {
        i18n <- i18n_r()
        plan <- plan_rv()
        proj <- app_state$current_project
        if (is.null(plan) || is.null(proj)) {
          shiny::showNotification(i18n$t("validation_export_sans_plan"),
                                  type = "warning", duration = 6)
          file.create(file)
          return(invisible())
        }
        out_dir <- tempfile("validation-qgis-")
        dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
        zone_etude <- if (!is.null(proj$indicators_sf)) {
          tryCatch(sf::st_transform(proj$indicators_sf, 2154),
                   error = function(e) NULL)
        } else NULL
        qgz <- tryCatch(
          nemeton::create_qgis_project(
            placettes    = plan,
            zone_etude   = zone_etude,
            parcours_tsp = NULL,
            output_dir   = out_dir,
            project_name = sprintf("validation_%s",
                                   format(Sys.time(), "%Y%m%dT%H%M%S")),
            crs          = 2154,
            region       = "BFC",
            lang         = app_state$language %||% "fr",
            overwrite    = TRUE
          ),
          error = function(e) {
            cli::cli_alert_warning(
              "create_qgis_project failed: {e$message}"
            )
            NULL
          }
        )
        if (is.null(qgz) || !file.exists(qgz)) {
          file.create(file)
          return(invisible())
        }
        qgis_zip_livraison(qgz, file)
        shiny::showNotification(
          sprintf(i18n$t("validation_qgis_exported_toast"),
                  basename(qgz)),
          type = "message", duration = 6
        )
      },
      contentType = "application/zip"
    )

    # Force the panel renderUI to evaluate while the sub-tab is
    # hidden, same defensive pattern as the other Suivi sanitaire
    # sub-modules (bslib nav_show/hide is unreliable for output
    # suspension).
    shiny::outputOptions(output, "panel",       suspendWhenHidden = FALSE)
    shiny::outputOptions(output, "table_panel", suspendWhenHidden = FALSE)

    invisible(list(plan = plan_rv))
  })
}


# Class frequency (0-4) of an alert mask SpatRaster. Returns a named
# integer vector ("0".."4") with NA cells dropped, or NULL when the
# raster is unusable. Used by the distribution hint and the
# control-class auto-relax.
.validation_class_distribution <- function(r) {
  if (is.null(r) || !inherits(r, "SpatRaster") ||
      terra::ncell(r) == 0L) {
    return(NULL)
  }
  vals <- tryCatch(terra::values(r, mat = FALSE), error = function(e) NULL)
  if (is.null(vals)) return(NULL)
  vals <- vals[!is.na(vals)]
  if (!length(vals)) return(NULL)
  tab <- table(factor(as.integer(vals), levels = 0:4))
  stats::setNames(as.integer(tab), names(tab))
}


#' Healthy class code of an engine's categorical alert mask
#'
#' FAST and FORDEAD use 0 = healthy; RECONFORT uses 1 = healthy (0 / NA =
#' no data, see `nemeton::read_reconfort_alert_mask()`).
#'
#' @param source `"FAST"`, `"FORDEAD"` or `"RECONFORT"`.
#' @return `"0"` or `"1"`.
#' @noRd
.validation_classe_saine <- function(source) {
  if (identical(source, "RECONFORT")) "1" else "0"
}

#' Style of the categorical alert overlay of the validation map
#'
#' Healthy class transparent (`NA` when `is.na(r) | r <= healthy`), colours of
#' the engine's own health map (single source of truth per engine) and a
#' legend of the painted (alert) classes only.
#'
#' @param r Categorical `SpatRaster` (alert mask).
#' @param source `"FAST"`, `"FORDEAD"` or `"RECONFORT"` (other: FORDEAD).
#' @param i18n i18n object.
#' @param index Optional FAST index name for the legend title.
#' @return list(`r_show`, `pal`, `legend` = list(colors, labels, title)).
#' @noRd
.validation_overlay_style <- function(r, source, i18n, index = NULL) {
  source <- if (source %in% c("FAST", "RECONFORT", "ICD")) source else "FORDEAD"
  saine  <- as.integer(.validation_classe_saine(source))
  r_show <- terra::ifel(is.na(r) | r <= saine, NA, r)
  if (identical(source, "FAST")) {
    cols <- .FAST_ALERT_CLASS_COLORS
    keep <- c("1", "2", "3", "4")
    labels <- vapply(keep, function(k) i18n$t(paste0("fast_alert_class_", k)),
                     character(1))
    title <- if (!is.null(index) && !is.na(index) && nzchar(index))
      sprintf(i18n$t("fast_alert_legend_title"), index) else NULL
  } else if (identical(source, "ICD")) {
    cols <- .ICD_COULEURS_NIVEAUX
    keep <- c("1", "2", "3", "4")
    labels <- vapply(keep, function(k) i18n$t(paste0("icd_niv_", k)), character(1))
    title <- i18n$t("icd_legende_titre")
  } else if (identical(source, "RECONFORT")) {
    cols <- .RECONFORT_CLASSIF_COLORS
    keep <- c("2", "3")
    labels <- vapply(keep, function(k) i18n$t(paste0("reconfort_class_label_", k)),
                     character(1))
    title <- i18n$t("reconfort_couche_classes")
  } else {
    cols <- .FORDEAD_SEVERITY_COLORS
    keep <- c("1", "2", "3", "4")
    labels <- vapply(keep, function(k) {
      sprintf("%s - %s", k, i18n$t(paste0("monitoring_fordead_class_", k)))
    }, character(1))
    title <- i18n$t("monitoring_fordead_class_title")
  }
  pal <- leaflet::colorFactor(unname(cols), levels = as.integer(names(cols)),
                              na.color = "transparent")
  list(r_show = r_show, pal = pal,
       legend = list(colors = unname(cols[keep]), labels = unname(labels),
                     title = title))
}


#' Choices of the ICD level checkboxes (value = level, label = i18n name)
#' @param levels Integer vector of levels, in display order.
#' @noRd
.validation_icd_choix <- function(i18n, levels) {
  stats::setNames(
    as.character(levels),
    vapply(levels, function(k) i18n$t(paste0("icd_niv_", k)), character(1)))
}

#' ICD level raster clipped to the stratum, for the validation tab
#' (distribution hint, auto-relax, map overlay). `NULL` without result.
#' @noRd
.icd_mask_pour_module <- function(proj, zone_id, run_zone_id, annee, result_dir) {
  con <- get_monitoring_db_connection(project = proj, read_only = TRUE)
  if (is.null(con)) return(NULL)
  on.exit(close_monitoring_db_connection(con), add = TRUE)
  .read_icd_mask_stratum(con, zone_id, run_zone_id, annee, result_dir)
}
