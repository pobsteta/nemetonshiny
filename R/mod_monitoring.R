#' Monitoring Module for nemetonApp (E6.b + E6.c.5 - health monitoring)
#'
#' @description
#' Two-mode forest health monitoring:
#'
#' * **Mode 1 - Surveillance rapide** (E6.b): rolling-window NDVI/NBR on
#'   Sentinel-2, detects recent shocks (cuts, windthrows, fires).
#'   Seconds-scale.
#' * **Mode 2 - Diagnostic sanitaire** (E6.c.5, spec 008): FORDEAD via
#'   reticulate (CRSWIR + harmonic model), detects progressive dieback
#'   (bark beetle, drought). Minutes-to-hours scale.
#'
#' Both pipelines write to the same `alert` table (alert_type
#' discriminant). The G3 garde-fou (geographic + species validity check
#' via `nemeton::check_fordead_validity`) is enforced before any FORDEAD
#' run, with a confirmation modal when the user forces an out-of-domain
#' run.
#'
#' @name mod_monitoring
#' @keywords internal
NULL


# ---- UI --------------------------------------------------------------

#' Monitoring Module UI
#'
#' @param id Character. Module namespace ID.
#' @return Shiny UI elements.
#' @noRd
mod_monitoring_ui <- function(id) {
  ns <- shiny::NS(id)

  opts <- get_app_options()
  lang <- opts$language %||% "fr"
  i18n <- get_i18n(lang)

  # Les trois modes de suivi sont des SOUS-ONGLETS (parite " Terrain
  # accessible "), qui remplacent le radio " Mode de suivi ". Le navset garde
  # l'id `mode` et ses valeurs (quick / health / reconfort) : `input$mode`, les
  # conditionalPanel de la sidebar et l'observer de visibilite des sous-onglets
  # internes (`subtab`) restent inchanges. Les panneaux sont vides : le contenu,
  # commun aux trois modes et filtre par `input$mode`, est passe en `header`.
  bslib::navset_card_underline(
    id = ns("mode"),
    selected = "quick",
    bslib::nav_panel(
      title = i18n$t("monitoring_onglet_fast"),
      value = "quick",
      icon  = bsicons::bs_icon("lightning")
    ),
    bslib::nav_panel(
      title = i18n$t("monitoring_onglet_fordead"),
      value = "health",
      icon  = bsicons::bs_icon("tree")
    ),
    bslib::nav_panel(
      title = i18n$t("monitoring_onglet_reconfort"),
      value = "reconfort",
      icon  = .icone_feuillu()
    ),
    # Indicateur composite de decoloration (ICD), apres RECONFORT. Meme logique
    # que les trois autres : un mode, ses controles dans la sidebar, sa carte.
    bslib::nav_panel(
      title = htmltools::tags$span(title = i18n$t("icd_onglet_info"),
                                   i18n$t("icd_onglet")),
      value = "icd",
      icon  = bsicons::bs_icon("graph-down-arrow")
    ),
    # Carte des evenements deja calculee (mission 362) : ni sidebar de calcul,
    # ni sous-onglets. Le contenu commun est masque sur cet onglet, par un
    # conteneur (la grille bslib impose son `display` : on ne peut pas la masquer
    # elle-meme), qui reste transparent pour le remplissage.
    bslib::nav_panel(
      title = i18n$t("evt_onglet"),
      value = "evenements",
      icon  = bsicons::bs_icon("fire"),
      mod_monitoring_events_ui(ns("events"), lang)
    ),
    header = bslib::as_fill_carrier(htmltools::div(
      `data-display-if` = sprintf("input['%s'] != 'evenements'", ns("mode")),
      `data-ns-prefix` = "",
      .monitoring_contenu_ui(ns, i18n, lang)))
  )
}

#' Shared body of the monitoring tab (sidebar + inner sub-tabs)
#'
#' Common to the three mode sub-tabs; mode-specific parts are filtered by
#' `input$mode` (conditionalPanel in the sidebar, nav_show/nav_hide on
#' `subtab`).
#' @noRd
.monitoring_contenu_ui <- function(ns, i18n, lang) {
  bslib::layout_sidebar(
    fillable = TRUE,

    sidebar = bslib::sidebar(
      id = ns("sidebar"),
      width = 360,
      open = TRUE,

      # Collapsible card - same pattern as mod_field_ingest.
      htmltools::tags$div(
        class = "card mb-3",
        htmltools::tags$div(
          class = "card-header bg-success text-white py-2",
          style = "cursor: pointer;",
          `data-bs-toggle` = "collapse",
          `data-bs-target` = paste0("#", ns("monitor_collapse")),
          `aria-expanded` = "true",
          `aria-controls` = ns("monitor_collapse"),
          htmltools::div(
            class = "d-flex align-items-center justify-content-between",
            htmltools::div(
              class = "d-flex align-items-center",
              bsicons::bs_icon("activity", class = "me-2"),
              i18n$t("monitoring_accordion_title")
            ),
            bsicons::bs_icon("chevron-down", class = "collapse-icon")
          )
        ),
        htmltools::tags$div(
          id = ns("monitor_collapse"),
          class = "collapse show",
          htmltools::tags$div(
            class = "card-body",

            htmltools::tags$p(class = "text-muted small",
                              i18n$t("monitoring_subtitle")),

            # Le mode (FAST / FORDEAD / RECONFORT) se choisit par les
            # sous-onglets en tete de l'onglet (`ns("mode")`, ci-dessous).
            shiny::uiOutput(ns("mode_help")),

            # --- Common: zone + date range --------------------------
            # Mission 147 - UNE liste de zones par onglet (plus de liste
            # commune `zone_id`) : chacune n'est visible que dans son onglet
            # et ne propose que les zones utiles a l'outil. Remplie par
            # l'observer `zones()` du serveur.
            shiny::conditionalPanel(
              condition = sprintf("input['%s'] == 'quick'", ns("mode")),
              shiny::selectInput(
                ns("zone_fast"), i18n$t("zone_liste_fast"),
                choices = character(0), selected = NULL
              )
            ),
            shiny::conditionalPanel(
              condition = sprintf("input['%s'] == 'health'", ns("mode")),
              shiny::selectInput(
                ns("zone_fordead"), i18n$t("zone_liste_fordead"),
                choices = character(0), selected = NULL
              )
            ),
            shiny::conditionalPanel(
              condition = sprintf("input['%s'] == 'reconfort'", ns("mode")),
              shiny::selectInput(
                ns("zone_reconfort"), i18n$t("zone_liste_reconfort"),
                choices = character(0), selected = NULL
              )
            ),
            shiny::conditionalPanel(
              condition = sprintf("input['%s'] == 'icd'", ns("mode")),
              shiny::selectInput(
                ns("zone_icd"), i18n$t("zone_liste_icd"),
                choices = character(0), selected = NULL
              )
            ),

            # Bridge between the loaded project (Home tab) and the
            # monitoring DB: registers the project's UGF union + the
            # placettes generated in the Sampling tab as a fresh
            # `monitoring_zone` row, then auto-selects it above.
            # Common to both modes (FAST + FORDEAD). Disabled until
            # The hint below the button surfaces which precondition
            # is missing. The button is NOT disabled at the HTML
            # level - clicking it when preconditions are not met
            # triggers a clear error notification (see observer
            # below). Hardcoding `disabled = NA` here would prevent
            # the click entirely and confuse the user.
            shiny::actionButton(
              ns("register"), i18n$t("monitoring_register_btn"),
              icon  = bsicons::bs_icon("geo-alt-fill"),
              class = "btn-outline-primary btn-sm w-100"
            ),
            shiny::uiOutput(ns("register_hint"), class = "mb-3"),

            # --- Quick-mode parameters (NDVI/NBR) -------------------
            shiny::conditionalPanel(
              condition = sprintf("input['%s'] == 'quick'", ns("mode")),
              # Periode d'OBSERVATION FAST - propre au mode quick. Debut
              # par defaut 01/01/2017 (archive Sentinel-2 exploitable,
              # S2A+S2B operationnels). FORDEAD et RECONFORT ont leurs
              # propres periodes d'observation (`dates_observation` /
              # `reconfort_s2_year`) dans leurs panneaux respectifs - un
              # seul input " Periode d'observation " visible par mode.
              shiny::dateRangeInput(
                ns("date_range"), i18n$t("monitoring_date_range"),
                start = as.Date("2017-01-01"),
                end   = Sys.Date(),
                language  = lang,
                separator = i18n$t("date_range_separator")
              ),
              # v0.61.0 - Le `checkboxGroupInput("bands")` est retire.
              # NDVI et NBR sont systematiquement telecharges lors du
              # Diagnostic FAST (les radios NDVI/NBR des sidebars droits
              # des onglets Alertes FAST + Carte FAST pilotent
              # l'AFFICHAGE des deux indices, independamment du
              # telechargement). Le cablage de `bands` est desormais en
              # dur dans `fast_task$invoke()`.
              # v0.126.2 - Les 3 seuils absolus (NDVI / NBR / NDMI) et la
              # fenetre roulante ont quitte ce sidebar pour l'onglet
              # " Sources & parametres " de la modale des reglages, ou ils
              # sont persistes par projet (`metadata$fast_params`). Ce sont
              # des CALIBRAGES, regles une fois par massif ; la periode
              # d'observation ci-dessus est restee ici parce qu'elle est le
              # geste courant d'un diagnostic. Les valeurs sont relues via
              # `project_fast_params()` dans `thresholds_r` plus bas - un
              # enregistrement dans la modale recharge le projet, donc les
              # cartes se reactualisent sans intervention.
              #
              # Semantique inchangee (spec 013, nemeton@v0.46.0) : un pixel
              # est en alerte quand son indice tombe SOUS le seuil. NDRE
              # reste reserve au mode Tendance, qui ignore les seuils
              # (Theil-Sen / Mann-Kendall).
              shiny::uiOutput(ns("fast_params_recap")),
              # Checkbox + popover info icon (same pattern as the
              # "Tout" button popover in mod_synthesis): keeps the
              # sidebar tight while making the long explanation
              # one click away instead of pre-filling vertical space.
              htmltools::div(
                class = "d-flex align-items-center mb-1",
                shiny::checkboxInput(
                  ns("reprime_cache"),
                  i18n$t("monitoring_reprime_cache_label"),
                  value = FALSE,
                  width = "100%"
                ),
                bslib::popover(
                  htmltools::tags$span(
                    class = "text-info ms-2",
                    style = "cursor: help;",
                    shiny::icon("circle-info", class = "fa-sm")
                  ),
                  htmltools::div(
                    style = paste("max-width: 380px;",
                                  "font-size: 0.85rem;",
                                  "line-height: 1.5;"),
                    htmltools::HTML(i18n$t("monitoring_reprime_cache_help"))
                  ),
                  options = list(customClass = "popover-lg"),
                  title = NULL
                )
              ),
              shiny::actionButton(
                ns("run"), i18n$t("monitoring_run_btn"),
                icon  = bsicons::bs_icon("play-fill"),
                class = "btn-primary w-100"
              ),
              # v0.85.2.9000 - Bandeau " ingestion en cours / interrompue "
              # detecte au (re)chargement depuis la sentinelle disque du
              # worker (survit a la fermeture de session). Inclut un bouton
              # " Reprendre " quand le worker est mort en cours de route.
              # v0.106.6 - Roue dentee + chrono SOUS le bouton (parite RECONFORT).
              shiny::uiOutput(ns("run_status")),
              shiny::uiOutput(ns("ingest_resume_banner")),
              # "Cancel / reset" button - only visible while the worker
              # is running. Force-unlocks the UI without killing the
              # background future (which Shiny's ExtendedTask cannot
              # cancel anyway). See the run_cancel observer for the
              # full story.
              shiny::uiOutput(ns("run_cancel_panel")),
              shiny::uiOutput(ns("cache_hint"), class = "small text-muted mt-1")
            ),

            # --- Health-mode parameters (FORDEAD) -------------------
            shiny::conditionalPanel(
              condition = sprintf("input['%s'] == 'health'", ns("mode")),
              # Periode d'OBSERVATION FORDEAD - propre au mode sante (le
              # `date_range` du haut pilote, lui, le Diagnostic FAST).
              # Detection des anomalies SUR cette fenetre, qui demarre
              # apres la periode d'entrainement.
              shiny::dateRangeInput(
                ns("dates_observation"),
                i18n$t("monitoring_dates_observation_label"),
                start     = as.Date("2019-01-01"),
                end       = Sys.Date(),
                language  = lang,
                separator = i18n$t("date_range_separator")
              ),
              shiny::dateRangeInput(
                ns("dates_training"),
                i18n$t("monitoring_dates_training_label"),
                # Periode d'entrainement par defaut : 01/01/2017 ->
                # 31/12/2018 (baseline " saine " sur 2 ans, precede la
                # periode d'observation FORDEAD qui demarre en 2019).
                start     = as.Date("2017-01-01"),
                end       = as.Date("2018-12-31"),
                language  = lang,
                separator = i18n$t("date_range_separator")
              ),
              # v0.90.x - L'indice de vegetation FORDEAD est deplace a
              # droite des cartes (sidebar des onglets Alertes/Carte
              # FORDEAD, parite avec Diagnostic FAST). FORDEAD ne modelise
              # que le CRSWIR cote coeur ; le radio d'affichage n'expose
              # donc que CRSWIR (NDVI/NDWI retires car non calcules).
              #
              # Le slider " Seuil d'anomalie (CRSWIR) " a quitte ce sidebar pour
              # l'onglet " Sources & parametres " de la modale des reglages, ou
              # il est persiste par projet - meme raison que les trois seuils
              # FAST (v0.126.2) : c'est un CALIBRAGE regle une fois par massif,
              # pas le geste courant d'un diagnostic. Les periodes
              # d'entrainement / d'observation, elles, restent ici.
              shiny::uiOutput(ns("fordead_params_recap")),
              shiny::actionButton(
                ns("run_health"), i18n$t("monitoring_run_health_btn"),
                icon  = bsicons::bs_icon("activity"),
                class = "btn-primary w-100"
              ),
              # v0.106.6 - Roue dentee + chrono SOUS le bouton (parite RECONFORT).
              shiny::uiOutput(ns("run_health_status")),
              shiny::uiOutput(ns("run_health_cancel_panel"))
            ),
            # ----- RECONFORT params (spec 021, L6) ---------------------
            # Mode "reconfort" : deperissement feuillus. Le run lourd
            # utilise par defaut le moteur NATIF R du coeur (nemeton >=
            # 2026.12.4, aucun Python requis) ; la voie IOTA2/GEODES (conda)
            # reste une option du coeur. La carte + le diagnostic pixel
            # restent utilisables sur les runs deja produits.
            shiny::conditionalPanel(
              condition = sprintf("input['%s'] == 'reconfort'", ns("mode")),
              # Bornes du selecteur d'annee Sentinel-2 deleguees au coeur
              # (regle 1 : zero logique metier ici). `reconfort_year_bounds()`
              # calcule la derniere saison S2 CLOSE selon l'`edate` du modele
              # (defaut "v3", fin de fenetre ~29 oct) : on n'offre donc jamais
              # une annee dont la saison n'est pas terminee. `default`/`max` =
              # derniere annee complete, `min` = premiere annee S2 exploitable.
              local({
                .rc <- nemeton::reconfort_year_bounds("v3")
                shiny::numericInput(
                  ns("reconfort_s2_year"),
                  i18n$t("monitoring_reconfort_s2_year"),
                  value = .rc$default,
                  min   = .rc$min,
                  max   = .rc$max,
                  step  = 1L
                )
              }),
              shiny::actionButton(
                ns("run_reconfort"), i18n$t("monitoring_run_reconfort_btn"),
                icon  = bsicons::bs_icon("activity"),
                class = "btn-primary w-100"
              ),
              # v0.106.4 - Chrono SOUS le bouton (parite moteur reGeneration).
              # Le chrono existait deja, mais uniquement dans le toast en haut
              # a droite : un run RECONFORT dure ~15 min, l'utilisateur qui
              # ferme ou rate le toast n'avait plus aucun retour a l'endroit
              # meme ou il a clique. Le toast reste (il porte l'etape en cours).
              shiny::uiOutput(ns("run_reconfort_status")),
              shiny::uiOutput(ns("run_reconfort_cancel_panel"))
            ),
            # ----- ICD (spec 071) --------------------------------------
            # Indicateur composite de decoloration : calcul sur la zone `_tot`
            # (UGF du projet), annees de 2017 a l'annee en cours. Les poids se
            # reglent dans " Sources & parametres ".
            shiny::conditionalPanel(
              condition = sprintf("input['%s'] == 'icd'", ns("mode")),
              shiny::uiOutput(ns("icd_params_recap")),
              shiny::uiOutput(ns("icd_repli_ui")),
              bslib::input_task_button(
                ns("run_icd"), i18n$t("icd_lancer_btn"),
                icon  = bsicons::bs_icon("activity"),
                label_busy = i18n$t("icd_en_cours"),
                class = "btn-primary w-100"
              ),
              shiny::uiOutput(ns("run_icd_status")),
              shiny::uiOutput(ns("run_icd_cancel_panel"))
            )
          )
        )
      ),

      # Mission 146 - Les bandeaux (migration source S2, validite FORDEAD,
      # domaine de calibration RECONFORT, surfaces FAST) vivent SOUS le
      # contenu de la barre laterale ; seul `db_status` reste au-dessus des
      # sous-onglets. Memes outputs, memes conditions d'affichage.
      htmltools::tags$div(
        class = "monitoring-bandeaux-sidebar",
        shiny::uiOutput(ns("db_status")),
        shiny::uiOutput(ns("fast_banner")),
        shiny::uiOutput(ns("icd_bandeau")),
        shiny::uiOutput(ns("source_s2_migration_banner")),
        shiny::uiOutput(ns("validity_banners")),
        shiny::uiOutput(ns("reconfort_validity_banner")),
        shiny::uiOutput(ns("fast_zone_surfaces"))
      )
    ),

    # Main area: DB status + 3 sub-tabs (Alerts / Per-plot
    # time series / Pixel map). v0.28.0 wraps the previously single-
    # column layout into a navset_card_tab so the new spec-010 "Carte
    # pixel" view fits naturally without burying the existing alerts
    # map deep below.
    htmltools::tags$div(
      class = "p-2",
      bslib::navset_card_tab(
        id = ns("subtab"),
        # ---------- FAST mode sub-tabs (visible en mode quick) -------
        # ----- Sub-tab - Alertes FAST (raster depuis v0.42.0) --------
        # Carte Leaflet d'un raster d'alerte pixel-par-pixel
        # (10 m S2) produit par `nemeton::read_fast_alert_raster()`
        # (spec 013, nemeton@v0.46.0). Toggle count / rolling expose
        # par le sous-module. Masque en mode health par l'observer
        # mode-driven.
        bslib::nav_panel(
          title = i18n$t("monitoring_subtab_alerts_fast"),
          value = "alerts_fast",
          icon  = bsicons::bs_icon("bell"),
          mod_monitoring_fast_alerts_ui(ns("fast_alerts"))
        ),
        # ----- Sub-tab - Carte FAST (spec 010) -----------------------
        # Visible en mode quick - raster NDVI/NBR + slider date.
        # Masque en mode health par l'observer mode-driven du server.
        bslib::nav_panel(
          title = i18n$t("monitoring_subtab_pixel_map_fast"),
          value = "pixel_map_fast",
          icon  = bsicons::bs_icon("map"),
          mod_monitoring_pixel_map_ui(ns("pixel_map"))
        ),
        # ---------- FORDEAD mode sub-tabs (visible en mode health) ---
        # v0.92.x - Sous-onglet " Alertes FORDEAD " SUPPRIME : il etait
        # devenu un strict doublon de " Carte FORDEAD ". Depuis v0.88.2
        # (export QGIS deplace vers " Plan de validation FORDEAD ") et
        # v0.90.x (passage raster-driven), il lisait le MEME raster de
        # severite 0-4 (`fordead_map_ret$mask()`), meme palette, que la
        # couche " severite " de la Carte FORDEAD - laquelle offre en plus
        # les couches date/anomalie/zone modelisee, le slider temporel et
        # le clic-pixel. La carte " zone saine " (etat b) est, elle aussi,
        # deja rendue par l'overlay de la Carte FORDEAD. Contrairement au
        # couple FAST (Alertes = produit derive seuils/tendance, Carte =
        # indice brut), les deux onglets FORDEAD montraient la meme donnee.
        # ----- Sub-tab - Carte FORDEAD (wired v0.36.0) ---------------
        # Raster categoriel 0-4 du deperissement (sain/faible/moyenne/
        # forte/sol-nu) lu via `nemeton::read_fordead_dieback_mask()`
        # (shipped en nemeton@v0.25.0). Le reader retourne NULL tant
        # que le writer coeur (persist hook dans run_fordead_dieback)
        # n'a pas shippe - la sub-tab affiche alors un empty-state.
        # Masque en mode quick par l'observer mode-driven.
        bslib::nav_panel(
          title = i18n$t("monitoring_subtab_pixel_map_fordead"),
          value = "pixel_map_fordead",
          icon  = bsicons::bs_icon("tree"),
          # v0.90.x - Parite FAST : sidebar droite (indice CRSWIR +
          # opacite du raster). UGF + " Raster " via le LayersControl.
          # Le clic-pixel (graphe CRSWIR + seuil + dates de stress) reste
          # gere par le sous-module.
          bslib::card(
            bslib::layout_sidebar(
              sidebar = bslib::sidebar(
                width = 250L, position = "right", open = "always",
                htmltools::tagAppendAttributes(
                  shiny::radioButtons(
                    ns("fordead_index_cm"),
                    label    = i18n$t("monitoring_vegetation_index"),
                    choices  = c(CRSWIR = "CRSWIR"),
                    selected = "CRSWIR", inline = TRUE
                  ),
                  class = "mb-2"
                ),
                # Selecteur de couche pixel (Partie B, nemeton >= 0.94.0) :
                # severite 0-4 (defaut) + date 1re detection + indice
                # d'anomalie + zone modelisee. Lu via read_fordead_layer().
                # Chaque choix porte une icone " i " (tooltip) expliquant
                # ce que la couche affiche (.fordead_layer_choice ci-dessous).
                htmltools::tagAppendAttributes(
                  shiny::radioButtons(
                    ns("fordead_layer"),
                    label = i18n$t("monitoring_fordead_layer_label"),
                    choiceNames  = list(
                      .fordead_layer_choice(
                        i18n$t("monitoring_fordead_layer_severity"),
                        i18n$t("monitoring_fordead_layer_info_severity")),
                      .fordead_layer_choice(
                        i18n$t("monitoring_fordead_layer_first_detection"),
                        i18n$t("monitoring_fordead_layer_info_first_detection")),
                      .fordead_layer_choice(
                        i18n$t("monitoring_fordead_layer_anomaly_index"),
                        i18n$t("monitoring_fordead_layer_info_anomaly_index")),
                      .fordead_layer_choice(
                        i18n$t("monitoring_fordead_layer_confidence"),
                        i18n$t("monitoring_fordead_layer_info_confidence"))),
                    choiceValues = list("severity", "first_anomaly",
                                        "anomaly_index", "modelled_pixels"),
                    selected = "severity"
                  ),
                  class = "mb-2"
                ),
                # Slider temporel cumulatif (couches " severite " et " date
                # de 1re detection ") : affiche les pixels detectes jusqu'a
                # la date choisie (progression du deperissement). Bouton de
                # defilement automatique natif (parite Carte FAST). Domaine
                # rendu cote serveur a partir de la couche " date de 1re
                # detection " du run.
                shiny::conditionalPanel(
                  condition = sprintf(
                    "input['%s'] == 'severity' || input['%s'] == 'first_anomaly'",
                    ns("fordead_layer"), ns("fordead_layer")),
                  shiny::uiOutput(ns("fordead_date_slider"))
                ),
                shiny::sliderInput(
                  ns("fordead_opacity"),
                  label = i18n$t("monitoring_fast_alerts_opacity_label"),
                  min = 0, max = 1, value = 0.75, step = 0.05
                )
              ),
              mod_monitoring_fordead_map_ui(ns("fordead_map"))
            )
          )
        ),
        # ----- Sub-tab - Carte RECONFORT (spec 021, L6) --------------
        # Rasters de deperissement feuillus (score / classes de sante /
        # probabilite) + diagnostic pixel CRSWIR/CRre au clic. Masque hors
        # mode "reconfort" par l'observer mode-driven ci-dessous.
        # v0.106.4 - la couche vectorielle " Alertes " (marqueurs placettes
        # lus en base) a ete supprimee : parite 100 % raster avec FAST et
        # FORDEAD.
        bslib::nav_panel(
          title = i18n$t("monitoring_subtab_pixel_map_reconfort"),
          value = "pixel_map_reconfort",
          icon  = .icone_feuillu(),
          mod_monitoring_reconfort_map_ui(ns("reconfort_map"))
        ),
        # ----- Sub-tab - Carte ICD (spec 071) -------------------------
        # Niveau de l'annee choisie ; le clic ouvre les graphiques des cinq
        # indices et de l'ICD. Masque hors mode "icd".
        bslib::nav_panel(
          title = i18n$t("icd_subtab_carte"),
          value = "pixel_map_icd",
          icon  = bsicons::bs_icon("graph-down-arrow"),
          mod_monitoring_icd_ui(ns("icd_map"))
        ),
        # Mission 116 - Plan de validation ICD (couche `niveau`).
        # Masque hors mode "icd" par l'observer de visibilite.
        bslib::nav_panel(
          title = i18n$t("validation_sampling_title_icd"),
          value = "validation_sampling_icd",
          icon  = bsicons::bs_icon("compass"),
          mod_validation_sampling_ui(ns("validation_sampling_icd"),
                                     source = "ICD")
        ),
        # ----- Sub-tabs - Plan de validation (spec 014, v0.43.0) -----
        # v0.43.3 - passe de 1 onglet single avec radio a 2 sous-onglets
        # mode-driven, symetriques avec les couples Alertes/Carte :
        #   mode = "quick"  -> Plan de validation FAST
        #   mode = "health" -> Plan de validation FORDEAD
        # Coherent avec la logique FAST vs FORDEAD du reste du module ;
        # la source est implicite, pas de radio a choisir.
        bslib::nav_panel(
          title = i18n$t("validation_sampling_title_fast"),
          value = "validation_sampling_fast",
          icon  = bsicons::bs_icon("compass"),
          mod_validation_sampling_ui(ns("validation_sampling_fast"),
                                     source = "FAST")
        ),
        bslib::nav_panel(
          title = i18n$t("validation_sampling_title_fordead"),
          value = "validation_sampling_fordead",
          icon  = bsicons::bs_icon("compass"),
          mod_validation_sampling_ui(ns("validation_sampling_fordead"),
                                     source = "FORDEAD")
        ),
        # spec 021 (L6 G4) - Plan de validation RECONFORT (feuillus).
        # Masque hors mode "reconfort" par l'observer de visibilite.
        bslib::nav_panel(
          title = i18n$t("validation_sampling_title_reconfort"),
          value = "validation_sampling_reconfort",
          icon  = bsicons::bs_icon("compass"),
          mod_validation_sampling_ui(ns("validation_sampling_reconfort"),
                                     source = "RECONFORT")
        )
      )
    )
  )
}


# ---- Server ----------------------------------------------------------

#' Monitoring Module Server
#'
#' @param id Character. Module namespace ID.
#' @param app_state reactiveValues carrying `language` and (later)
#'   monitoring config persisted on `current_project`.
#'
#' @return A list of reactives (currently `zones` only - phases 2+
#'   add ingestion result and alerts).
#' @noRd
mod_monitoring_server <- function(id, app_state) {
  shiny::moduleServer(id, function(input, output, session) {

    i18n_r <- shiny::reactive({
      get_i18n(app_state$language %||% "fr")
    })

    # Mission 109 : la migration des dossiers vers la disposition par source n'a
    # pas abouti -> les lancements (FAST, FORDEAD, RECONFORT, ICD, reprise)
    # sont refuses : jamais d'ecriture dans l'ancienne disposition. Le bandeau
    # ci-dessous reste affiche tant que le projet n'est pas rouvert avec succes.
    .lancement_bloque_migration <- function() {
      if (!.source_s2_lancement_bloque(shiny::isolate(app_state$source_s2_migration))) {
        return(FALSE)
      }
      ro <- identical(shiny::isolate(app_state$source_s2_migration)$etat, "lecture_seule")
      shiny::showNotification(
        i18n_r()$t(if (ro) "s2_mig_lancements_ro" else "s2_mig_lancements_bloques"),
        type = "warning", duration = 8)
      TRUE
    }
    output$source_s2_migration_banner <- shiny::renderUI({
      w <- .source_s2_migration_avertissement(app_state$source_s2_migration,
                                              i18n_r())
      if (is.null(w)) return(NULL)
      htmltools::div(class = "alert alert-warning py-2 px-2 mt-2 small mb-0",
                     role = "alert", w)
    })

    # Requetes du lancement enchaine en cours, une par moteur sante. Trois
    # memoires distinctes : les trois moteurs peuvent etre demandes dans la
    # meme chaine, et chacun repond quand SA tache est tranchee.
    sante_fast_pipeline_req      <- shiny::reactiveVal(NULL)
    sante_fordead_pipeline_req   <- shiny::reactiveVal(NULL)
    # Mission 073 : VRAI quand la chaine a lance FORDEAD hors de la zone de
    # calibration ONF/DSF (classes extrapolees) ; la reponse de l'etape porte
    # alors un avertissement, comme R5 (`eligible_fordead_out_of_calibration`).
    sante_fordead_hors_calib     <- shiny::reactiveVal(FALSE)
    sante_reconfort_pipeline_req <- shiny::reactiveVal(NULL)
    sante_icd_pipeline_req       <- shiny::reactiveVal(NULL)

    # Mission 165 : cles d'etape des lancements ENCHAINES en cours
    # (etape -> list(cle, pp)), calculees AVANT le lancement et ecrites au succes
    # seulement (cf. utils_etape_a_jour_sante_ia.R). Les clics bouton n'y posent
    # rien : le lancement efface la cle (`.sante_cle_effacer`).
    cles_sante_run <- new.env(parent = emptyenv())
    .sante_cle_effacer <- function(etape) {
      pp <- app_state$current_project$path
      if (!is.null(pp)) .etape_effacer_cle(.etape_cache_dir(pp), etape)
      invisible(NULL)
    }
    # Etape a jour ? Rend la date du dernier calcul, ou NULL ; garde la cle
    # courante pour l'ecriture au succes. `cle` NULL = non calculable : recalcul.
    .sante_a_jour <- function(req, etape, cle, resultat_present) {
      pp <- app_state$current_project$path
      cles_sante_run[[etape]] <- if (!is.null(cle) && !is.null(pp)) list(cle = cle, pp = pp)
      if (is.null(pp)) return(NULL)
      .etape_a_jour(.etape_cache_dir(pp), etape, cle,
                    resultat_present = resultat_present, forcer = req$forcer)
    }
    # Repond " sautee, a jour " et rend TRUE si l'etape est a jour.
    .sante_sauter <- function(req, etape, cle, resultat_present) {
      date_ok <- .sante_a_jour(req, etape, cle, isTRUE(resultat_present))
      if (is.null(date_ok)) return(FALSE)
      cles_sante_run[[etape]] <- NULL
      pipeline_answer(app_state, req, "skipped",
                      sprintf(i18n_r()$t("pipeline_skip_etape_a_jour"), date_ok))
      TRUE
    }
    # Fenetre de suivi effective + derniere scene S2 de l'emprise (une requete STAC).
    # Catalogue de la source du projet (comme les appels des moteurs). Si la fin
    # choisie est ANTERIEURE a la derniere scene, celle-ci n'entre pas dans la
    # cle (une scene plus recente n'est pas une entree de cette periode).
    .sante_fenetre <- function(debut, fin, methode = "fast") {
      aoi <- app_state$current_project$parcels
      derniere <- .etape_derniere_scene(
        aoi, fin = Sys.Date(),
        source_s2 = project_source_s2(app_state$current_project$metadata),
        methode = methode)
      periode <- .etape_periode_effective(debut, fin, derniere)
      passee <- !is.null(periode) &&
        as.Date(fin) < as.Date(derniere)
      list(aoi = aoi, derniere = if (passee) NULL else derniere,
           periode = periode)
    }

    # Repond au lancement enchaine des qu'un moteur sante est tranche.
    # `shiny::observe()` sur les trois statuts : ils sont reactifs, donc cet
    # observer se reveille a chaque transition, y compris "error" - qu'un
    # `observeEvent` sur le seul resultat manquerait (result() re-leve
    # l'erreur et le handler ne s'executerait jamais, cf. le commentaire de
    # mod_search sur restore_task).
    shiny::observe({
      i18n <- i18n_r()
      for (item in list(
        list(rv = sante_fast_pipeline_req,      st = fast_task$status(),      tk = fast_task,
             etape = "sante_fast"),
        list(rv = sante_fordead_pipeline_req,   st = fordead_task$status(),   tk = fordead_task,
             avert = sante_fordead_hors_calib, etape = "sante_fordead"),
        list(rv = sante_reconfort_pipeline_req, st = reconfort_task$status(), tk = reconfort_task,
             etape = "sante_reconfort"),
        list(rv = sante_icd_pipeline_req,       st = icd_task$status(),       tk = icd_task,
             etape = "sante_icd")
      )) {
        req <- shiny::isolate(item$rv())
        if (is.null(req)) next
        if (!item$st %in% c("success", "error")) next

        # Un run ANNULE rend une liste `status = "cancelled"` SANS lever (coeur
        # : monitoring.R:489, fordead_pipeline.R:812, reconfort_pipeline.R:862).
        # Pour l'ExtendedTask c'est donc un "success", et la chaine enregistrait
        # " ok " pour une etape que l'utilisateur venait d'arreter : le rapport
        # final annoncait une reussite la ou rien n'avait ete produit.
        #
        # Defaut PREEXISTANT sur FAST et FORDEAD ; etendu a RECONFORT par le
        # cablage de `cancel_path` en v0.143.21. Corrige ici pour les trois
        # d'un coup, l'observateur etant commun.
        #
        # `result()` n'est lu que sur un "success" (sur "error" il re-leve).
        # Le `shiny.silent.error` doit remonter et non etre avale : c'est lui
        # qui signale " pas encore pret " a Shiny (meme idiome l. 3745).
        annule <- identical(item$st, "success") && identical(
          tryCatch(item$tk$result()$status,
                   error = function(e) {
                     if (inherits(e, "shiny.silent.error")) stop(e)
                     NULL
                   }),
          "cancelled")

        statut <- .sante_pipeline_statut(item$st, annule)
        # Avertissement " hors calibration " : seulement si l'etape a abouti.
        avert <- !is.null(item$avert) && isTRUE(shiny::isolate(item$avert()))
        # Mission 165 : cle ecrite SEULEMENT apres un succes sans degradation
        # (ni annulation, ni erreur, ni avertissement " hors calibration ").
        run_cle <- cles_sante_run[[item$etape]]
        cles_sante_run[[item$etape]] <- NULL
        # Run degrade (repli Sen2Cor, causes de repli, avertissements, aucune
        # scene) : pas de cle, l'etape recalcule au prochain passage.
        degrade <- identical(statut, "ok") && !is.null(run_cle) &&
          .sante_resultat_degrade(
            item$etape,
            tryCatch(item$tk$result(), error = function(e) {
              if (inherits(e, "shiny.silent.error")) stop(e)
              NULL
            }))
        if (identical(statut, "ok") && !avert && !degrade && !is.null(run_cle)) {
          .etape_ecrire_cle(.etape_cache_dir(run_cle$pp), item$etape, run_cle$cle)
        }
        pipeline_answer(
          app_state, req, statut,
          if (identical(statut, "error"))
            pipeline_task_error(item$tk, i18n$t("error"))
          else if (identical(statut, "ok") && avert)
            i18n$t("pipeline_warn_hors_calib")
          else NULL)
        if (!is.null(item$avert)) item$avert(FALSE)
        item$rv(NULL)
      }
    })

    # ----- Calibrages FAST, lus dans les metadonnees du projet --------
    # v0.126.2 - Les seuils NDVI/NBR/NDMI et la fenetre roulante etaient des
    # sliders de ce sidebar ; ils vivent desormais dans l'onglet
    # " Sources & parametres " de la modale des reglages et sont persistes par
    # projet. Un enregistrement la-bas recharge `app_state$current_project`,
    # donc ce reactive s'invalide et les cartes se reactualisent - sans que le
    # sidebar ait a porter les widgets.
    #
    # Les noms de sortie (`ndvi` / `nbr` / `ndmi`) sont ceux que les
    # sous-modules attendaient deja : le contrat aval ne change pas.
    fast_params_r <- shiny::reactive({
      fp <- project_fast_params(app_state$current_project$metadata)
      list(
        ndvi        = fp$threshold_ndvi,
        nbr         = fp$threshold_nbr,
        ndmi        = fp$threshold_ndmi,
        window_days = fp$window_days
      )
    })

    # Rappel des calibrages en vigueur, avec le chemin pour les changer. Sans
    # lui, les valeurs deviendraient invisibles : on ne peut pas lire une carte
    # d'alertes sans savoir sous quel seuil elle a ete produite.
    output$fast_params_recap <- shiny::renderUI({
      i18n <- i18n_r()
      fp <- fast_params_r()
      htmltools::div(
        class = "small text-muted border rounded p-2 mb-3",
        htmltools::div(
          class = "fw-semibold mb-1",
          bsicons::bs_icon("sliders", class = "me-1"),
          i18n$t("fast_params_section")),
        htmltools::tags$div(sprintf(
          "NDVI %.2f \u00b7 NBR %.2f \u00b7 NDMI %.2f \u00b7 %d j",
          fp$ndvi, fp$nbr, fp$ndmi, as.integer(fp$window_days))),
        htmltools::tags$div(class = "fst-italic mt-1",
                            i18n$t("fast_params_where"))
      )
    })

    # ----- Calibrage FORDEAD, lu dans les metadonnees du projet -------
    # Meme mouvement que les seuils FAST : le slider " Seuil d'anomalie " vit
    # desormais dans " Sources & parametres ". La cle de stockage est inchangee
    # (`monitoring_threshold_anomaly`), donc les projets deja calibres gardent
    # leur valeur.
    fordead_params_r <- shiny::reactive({
      project_fordead_params(app_state$current_project$metadata)
    })

    # Meme rappel que pour FAST : on ne lit pas une carte de deperissement sans
    # savoir sous quel seuil elle a ete produite.
    output$fordead_params_recap <- shiny::renderUI({
      i18n <- i18n_r()
      fdp <- fordead_params_r()
      htmltools::div(
        class = "small text-muted border rounded p-2 mb-3",
        htmltools::div(
          class = "fw-semibold mb-1",
          bsicons::bs_icon("sliders", class = "me-1"),
          i18n$t("fast_params_section")),
        htmltools::tags$div(sprintf(
          "%s : %.2f", i18n$t("monitoring_threshold_anomaly"),
          fdp$threshold_anomaly)),
        htmltools::tags$div(class = "fst-italic mt-1",
                            i18n$t("fast_params_where"))
      )
    })

    # ----- Connexion monitoring read-only MISE EN CACHE (perf) -------
    # Ouvrir une connexion PostGIS distante coute ~0,4-1,2 s. Les
    # reactives du mode sante (zones, validity, masque...) en ouvraient
    # une CHACUNE a chaque evaluation -> plusieurs secondes par bascule
    # de mode. On reutilise donc UNE connexion RO par session,
    # reconnectee si elle est invalide (timeout serveur) ou si l'URL DB
    # du projet change (cas SQLite per-projet). Fermee en fin de session.
    # Le worker FORDEAD / l'ingestion gardent leurs propres connexions RW
    # (chemins inchanges) - aucun impact de concurrence (R mono-thread,
    # les reactives ne s'executent jamais en parallele).
    .mon_con_cache <- local({ con <- NULL; key <- NULL; environment() })
    mon_con <- function() {
      proj <- app_state$current_project
      pid  <- proj$id %||% ""
      cached <- .mon_con_cache$con
      # Reutilise la connexion mise en cache si elle concerne le meme
      # projet ET qu'elle est toujours valide (sinon le serveur l'a
      # peut-etre fermee par timeout d'inactivite -> on reconnecte).
      valid <- !is.null(cached) &&
        identical(.mon_con_cache$key, pid) &&
        isTRUE(tryCatch(DBI::dbIsValid(cached), error = function(e) FALSE))
      if (valid) return(cached)
      if (!is.null(cached)) {
        tryCatch(close_monitoring_db_connection(cached),
                 error = function(e) NULL)
      }
      # `get_monitoring_db_connection` resout l'URL en interne et renvoie
      # NULL si la DB n'est pas configuree - on delegue ce choix.
      newcon <- get_monitoring_db_connection(project = proj, read_only = TRUE)
      .mon_con_cache$con <- newcon
      .mon_con_cache$key <- if (!is.null(newcon)) pid else NULL
      newcon
    }
    session$onSessionEnded(function() {
      if (!is.null(.mon_con_cache$con)) {
        tryCatch(close_monitoring_db_connection(.mon_con_cache$con),
                 error = function(e) NULL)
        .mon_con_cache$con <- NULL
      }
    })

    # Mode-driven sub-tab visibility (v0.34.0 -> v0.35.0). Quatre
    # sous-onglets, deux affiches a la fois selon `input$mode` :
    #
    #   mode = "quick"  -> Alertes FAST    + Carte FAST    + Plan val. FAST
    #   mode = "health" -> Alertes FORDEAD + Carte FORDEAD + Plan val. FORDEAD
    #
    # Symetrie : chaque mode a son trio (liste d'alertes + carte + plan
    # de validation). Pattern uniforme `bslib::nav_show()` / `nav_hide()`
    # plutot qu'un conditionalPanel interne, parce qu'on veut aussi
    # eviter de declencher les reactives lourdes (build_index_stack
    # cote FAST, lecture du masque raster cote FORDEAD,
    # generate_validation_plan cote Plan val.) quand l'onglet est masque.
    shiny::observe({
      mode <- input$mode
      # Helper : hide a set of sub-tab targets.
      .hide <- function(targets) for (t in targets)
        bslib::nav_hide("subtab", target = t, session = session)
      .show <- function(targets) for (t in targets)
        bslib::nav_show("subtab", target = t, session = session)

      fast_tabs     <- c("alerts_fast", "pixel_map_fast",
                         "validation_sampling_fast")
      fordead_tabs  <- c("pixel_map_fordead",
                         "validation_sampling_fordead")
      reconfort_tabs <- c("pixel_map_reconfort", "validation_sampling_reconfort")
      icd_tabs       <- c("pixel_map_icd", "validation_sampling_icd")

      if (identical(mode, "quick")) {
        .show(fast_tabs)
        .hide(c(fordead_tabs, reconfort_tabs, icd_tabs))
        # v0.37.1 - re-anchor the active tab onto a visible one.
        # Without this, when the user toggles mode the navset keeps
        # its previously-active pane - which may now be hidden -
        # leaving the content area in an inconsistent state.
        bslib::nav_select("subtab", selected = "alerts_fast",
                          session = session)
      } else if (identical(mode, "health")) {
        .hide(c(fast_tabs, reconfort_tabs, icd_tabs))
        .show(fordead_tabs)
        bslib::nav_select("subtab", selected = "pixel_map_fordead",
                          session = session)
      } else if (identical(mode, "reconfort")) {
        .hide(c(fast_tabs, fordead_tabs, icd_tabs))
        .show(reconfort_tabs)
        bslib::nav_select("subtab", selected = "pixel_map_reconfort",
                          session = session)
      } else if (identical(mode, "icd")) {
        .hide(c(fast_tabs, fordead_tabs, reconfort_tabs))
        .show(icd_tabs)
        bslib::nav_select("subtab", selected = "pixel_map_icd",
                          session = session)
      }
    })

    # Bumped after each FORDEAD run so the alerts reactive (wired in C5)
    # re-fetches from the DB.
    alerts_refresh <- shiny::reactiveVal(0L)

    # spec 021 (L6) - bumped after a RECONFORT run completes / when the
    # RECONFORT sub-tab opens, so the reconfort map's alerts reactive
    # re-fetches from the DB. Independent of `alerts_refresh` (FAST /
    # FORDEAD) so a FORDEAD run does not needlessly re-query RECONFORT.
    reconfort_refresh <- shiny::reactiveVal(0L)

    # v0.52.16 - `obs_refresh` reactiveVal supprime : il servait a
    # signaler aux consommateurs de `obs_pixel_data()` une nouvelle
    # ingestion. Comme le reactive est supprime (FAST = pure raster
    # per-pixel, plus de lecture de `obs_pixel`), ce compteur n'a plus
    # de consommateur. `fast_reload` ci-dessous suffit pour signaler
    # le rafraichissement aux modules raster qui dependent du cache
    # COG (mod_monitoring_pixel_map, mod_monitoring_fast_alerts).

    # v0.42.0 - generic FAST refresh signal. Wired into sub-modules
    # whose reactives have no other path back to a post-ingestion
    # state change. Bumped from the FAST success handler (see below).
    # Consumed by :
    #   - mod_monitoring_fast_alerts (alerts() / future raster reactive)
    #   - mod_monitoring_pixel_map   (cache_dir_r - dir.exists() is not
    #                                 a reactive dep, so the reactive
    #                                 stays frozen on its pre-ingest
    #                                 NULL value otherwise).
    # Symmetric with how `alerts_refresh` is wired into FORDEAD-side
    # modules.
    fast_reload <- shiny::reactiveVal(0L)

    # ----- Async DB probe (E6.x - persistent loading feedback) ------
    # Open db_connect + db_migrate in a future worker so the user sees
    # a real "loading" state (spinning gear card) while the schema
    # bootstraps. On warm cache the round-trip is < 100 ms; on a fresh
    # SQLite file or a slow Postgres it can take a couple of seconds -
    # that is exactly when a visible state matters most.
    #
    # The worker only probes reachability: DBI connections are not
    # serializable across processes, so the actual connection used by
    # validity()/alerts()/zones() is re-opened (sync, fast - schema
    # already migrated) in the main process once the probe succeeded.
    db_probe_task <- shiny::ExtendedTask$new(function(db_url) {
      if (requireNamespace("future", quietly = TRUE)) {
        plan_classes <- class(future::plan())
        is_parallel <- any(c("multisession", "multicore", "cluster") %in%
                             plan_classes)
        if (!is_parallel) .ensure_async_plan()
      }
      promises::future_promise({
        # The worker only depends on `nemeton` (a hard dependency in
        # DESCRIPTION) - never on nemetonshiny. Going through
        # nemetonshiny's internal wrapper introduced two flavours of
        # silent failure:
        #   * `utils::getFromNamespace("last_monitoring_db_error")` would throw
        #     "objet 'X' introuvable" when an older nemetonshiny was
        #     loaded in the worker (v0.24.4 regression);
        #   * `get_monitoring_db_connection(db_url = ...)` would throw
        #     "argument inutile (db_url = db_url)" when an older
        #     nemetonshiny without the `db_url` parameter was loaded
        #     (v0.24.5 regression - typically a stale dev checkout via
        #     pkgload, or a binary cached by pak that shadowed the
        #     fresh install for the worker subprocess).
        # Calling nemeton:: directly bypasses both classes of mismatch.
        if (!nzchar(db_url)) {
          return(list(ok = FALSE, error = "no_url"))
        }
        if (!requireNamespace("nemeton", quietly = TRUE)) {
          return(list(
            ok    = FALSE,
            error = "Package 'nemeton' not available in worker."
          ))
        }

        probe_err <- NULL
        con <- tryCatch(
          nemeton::db_connect(db_url),
          error = function(e) {
            probe_err <<- conditionMessage(e)
            NULL
          }
        )
        if (is.null(con)) {
          msg <- if (!is.null(probe_err) && nzchar(probe_err))
                   probe_err
                 else
                   "connect_failed"
          return(list(ok = FALSE, error = msg))
        }

        # Migration is itself idempotent (schema_migration table). On
        # a fresh SQLite file it creates the schema; on an already-
        # migrated base it's a single SELECT.
        mig_ok <- tryCatch({
          nemeton::db_migrate(con)
          TRUE
        }, error = function(e) {
          probe_err <<- if (inherits(e, "nemeton_legacy_schema") ||
                            grepl("predates nemeton 1.0.0", conditionMessage(e), fixed = TRUE))
            "legacy_schema" else paste0("Migration failed: ", conditionMessage(e))
          FALSE
        })
        # Always close, even on migration failure.
        tryCatch(nemeton::db_disconnect(con), error = function(e) NULL)
        if (!isTRUE(mig_ok)) {
          return(list(ok = FALSE, error = probe_err))
        }
        list(ok = TRUE, error = NULL)
      }, seed = TRUE)
    })

    # Invoke the probe whenever the project changes (or the env URL
    # changes via the resolver). `bindEvent` would also work but we
    # want a fresh probe even when the same project is re-loaded.
    shiny::observe({
      project <- app_state$current_project
      url     <- .resolve_monitoring_db_url(project)
      backend <- monitoring_db_backend(project = project)
      # Skip probe when there is nothing to probe - output$db_status
      # handles the "no project / RSQLite missing" cases synchronously.
      if (identical(backend, "none") || !nzchar(url)) return()
      db_probe_task$invoke(db_url = url)
    })

    # Turn the task status into a small UI-facing reactive - keeps
    # output$db_status free of ExtendedTask plumbing.
    db_probe_state <- shiny::reactive({
      status <- db_probe_task$status()
      if (identical(status, "initial")) return(list(state = "initial"))
      if (identical(status, "running")) return(list(state = "running"))
      if (identical(status, "error")) {
        err <- tryCatch(
          {
            db_probe_task$result()
            NULL
          },
          error = function(e) conditionMessage(e)
        )
        return(list(state = "error", error = err))
      }
      # status == "success"
      res <- tryCatch(db_probe_task$result(),
                      error = function(e) NULL)
      if (is.null(res) || isFALSE(res$ok)) {
        return(list(state = "error",
                    error = res$error %||% "unknown"))
      }
      list(state = "ready")
    })

    # ----- Restore monitoring config from project metadata ----------
    # Fires whenever the user opens a project. Mirrors the persistence
    # in .invoke_fordead() (and mode/threshold changes via the sidebar).
    #
    # v0.85.16 - On NE restaure PLUS `monitoring_mode` : l'onglet Suivi
    # sanitaire ouvre toujours sur le mode par defaut " Diagnostic FAST "
    # (`quick`, cf. radioButtons `selected = "quick"`), quel que soit le
    # dernier mode persiste du projet (la plupart des projets ayant lance
    # FORDEAD avaient `health` persiste -> ouverture systematique sur
    # FORDEAD, non desiree). L'utilisateur bascule sur FORDEAD a la
    # demande. Les autres reglages (seuils, indice, dates FORDEAD) restent
    # restaures ci-dessous.
    shiny::observe({
      m <- app_state$current_project$metadata
      if (is.null(m)) return()
      # v0.127.2.9001 - Plus rien a restaurer pour le seuil d'anomalie : il n'est
      # plus un input de ce sidebar mais une valeur lue a la volee dans les
      # metadonnees par `fordead_params_r()`.
      # v0.90.x - `vegetation_index` n'est plus un input (CRSWIR seul,
      # affiche en radio a droite des cartes) : plus rien a restaurer.
      if (!is.null(m$monitoring_dates_training)) {
        dt <- as.Date(unlist(m$monitoring_dates_training))
        if (length(dt) == 2L && all(!is.na(dt))) {
          shiny::updateDateRangeInput(session, "dates_training",
                                      start = dt[1], end = dt[2])
        }
      }
      if (!is.null(m$monitoring_dates_observation)) {
        do <- as.Date(unlist(m$monitoring_dates_observation))
        if (length(do) == 2L && all(!is.na(do))) {
          shiny::updateDateRangeInput(session, "dates_observation",
                                      start = do[1], end = do[2])
        }
      }
    })

    # ----- Mode help text -------------------------------------------
    output$mode_help <- shiny::renderUI({
      i18n <- i18n_r()
      key <- switch(input$mode %||% "quick",
                    health    = "monitoring_mode_health_help",
                    reconfort = "monitoring_mode_reconfort_help",
                    icd       = "icd_mode_help",
                    "monitoring_mode_quick_help")
      htmltools::tags$p(class = "text-muted small fst-italic", i18n$t(key))
    })

    # ----- G3 - Validity banners (geo + species) --------------------
    # Recomputed when zone or mode changes. Quick mode does not need
    # the FORDEAD validity check, so banners only show in health mode.
    #
    # v0.37.0 - passe `bdforet` a `validity_check_for_zone()` quand le
    # projet a une cache `<project>/cache/layers/bdforet.gpkg` (ecrite
    # par `download_ign_bdforet()` pendant le compute des indicateurs).
    # Le coeur (nemeton@v0.26.0+) utilise BD Foret V2 pour deriver
    # l'essence dominante par parcelle quand `units` n'a pas de
    # colonne d'essence - ce qui est le cas par defaut pour les UGFs
    # de cette app. Sans cache (projet sans compute, ou compute
    # lance sur une fenetre ou le telechargement BD Foret a echoue),
    # `bdforet = NULL` et le comportement v0.25.9 est preserve
    # (warning " species check skipped ").
    # Memoisation du check de validite (BD Foret + intersection spatiale,
    # ~1 s) : il ne depend QUE du projet et de la zone, pas du mode. Sans
    # cache, chaque bascule de mode (qui change input$mode -> invalide la
    # reactive) relancait le check. On le memoise par (projet, zone) ->
    # les bascules de mode aller-retour sont gratuites. Recalcul seulement
    # si la zone ou le projet change.
    .validity_cache <- local({ key <- NULL; val <- NULL; environment() })
    # Validite (G3) d'une zone, INDEPENDANTE du mode : la chaine lance FORDEAD
    # sans passer par le mode " health ", et le garde-fou etait alors saute.
    .validity_for <- function(zone) {
      zone <- as.character(zone %||% "")
      if (!isTRUE(nzchar(zone))) return(NULL)
      proj <- shiny::isolate(app_state$current_project)
      .validity_compute(proj, zone)
    }
    validity <- shiny::reactive({
      if (!identical(input$mode, "health")) return(NULL)
      zone <- input$zone_fordead
      if (!isTRUE(nzchar(zone))) return(NULL)
      .validity_compute(app_state$current_project, zone)
    })
    .validity_compute <- function(proj, zone) {
      key  <- paste(proj$id %||% "", zone, sep = "|")
      if (identical(.validity_cache$key, key)) return(.validity_cache$val)
      con <- .perf_time("monitoring: mon_con(validity)", mon_con())
      if (is.null(con)) return(NULL)
      units   <- proj$indicators_sf
      bdforet <- .perf_time("monitoring: load_bdforet",
                            .load_project_bdforet(proj))
      v <- .perf_time("monitoring: validity_check_for_zone (BD Foret)",
                      validity_check_for_zone(con, as.integer(zone),
                                              units   = units,
                                              bdforet = bdforet))
      .validity_cache$key <- key
      .validity_cache$val <- v
      v
    }

    output$validity_banners <- shiny::renderUI({
      v <- validity()
      if (is.null(v)) return(NULL)
      i18n <- i18n_r()
      banners <- list()
      if (isFALSE(v$geo_valid)) {
        pct <- (v$geo_intersection_pct %||% 0) * 100
        banners[[length(banners) + 1L]] <- .monitoring_validity_banner(
          icon  = "geo-alt",
          title = i18n$t("monitoring_warning_geo_title"),
          body  = sprintf(i18n$t("monitoring_warning_geo_body"), pct)
        )
      }
      if (isFALSE(v$species_valid)) {
        pct <- (v$species_resineux_pct %||% 0) * 100
        banners[[length(banners) + 1L]] <- .monitoring_validity_banner(
          icon  = "tree",
          title = i18n$t("monitoring_warning_species_title"),
          body  = sprintf(i18n$t("monitoring_warning_species_body"), pct)
        )
      }
      # v0.90.x - bandeau `include_low` retire : depuis la Phase A (D2)
      # l'affichage est pilote par le raster (toujours les 5 classes 0-4),
      # le filtre de classes d'alertes vectorielles n'existe plus.
      if (!length(banners)) return(NULL)
      htmltools::tagList(banners)
    })

    # v0.90.x - La reactive legacy `alerts()` (filtre DB des alertes
    # vectorielles) avait deja ete supprimee (Phase A : affichage
    # raster-driven via `fordead_map_ret$mask`). Son helper
    # `list_alerts_for_zone()` est supprime a son tour en v0.106.4,
    # RECONFORT etant passe lui aussi en 100 % raster.
    # v0.92.x - Les outputs `alerts_panel` / `alerts_map` + l'observer
    # d'opacite associes au sous-onglet " Alertes FORDEAD " sont retires
    # avec le sous-onglet lui-meme : doublon strict de la Carte FORDEAD
    # (meme raster de severite, meme carte " zone saine " via l'overlay
    # du sous-module). La logique de verdict sain/affecte + etat placeholder
    # vit desormais entierement dans `mod_monitoring_fordead_map`.

    # v0.52.16 - Bloc `obs_pixel_inputs` + `obs_pixel_data` supprime.
    # FAST est desormais une analyse pure raster per-pixel (spec 017
    # coeur + clarification utilisateur 2026-06-02), donc `read_obs_pixel`
    # n'est plus consomme : ni la modale clic-placette (supprimee
    # dans mod_monitoring_pixel_map), ni le `scenes_df_r` qui derive
    # desormais entierement du cache COG disque, ne reposent plus sur
    # la table `obs_pixel`.

    # ----- QGIS sanitaire panel (T6app.12) --------------------------
    # v0.88.2 - `output$qgis_panel` + `output$qgis_download` (generateur
    # QGIS legacy E6.c.5 attache aux Alertes FORDEAD) retires : doublon avec
    # le sous-onglet dedie " Plan de validation FORDEAD " (mod_validation_
    # sampling, spec 014), qui produit le plan + l'export QGIS avec la
    # methodologie complete (placettes validation/temoins, classes, tampon).

    # Zones reactive: open a fresh connection, list, close. Re-runs on
    # session start, on demand via zones_refresh(), and whenever the
    # active project changes (each project may have its own local
    # SQLite DB, and even in shared Postgres mode we want a fresh
    # list in case zones were added externally).
    #
    # v0.36.2 - explicit `proj <-` read to force the dep on
    # `app_state$current_project`. Reading via the lazy `project =`
    # function argument was insufficient: in Postgres mode
    # `.resolve_monitoring_db_url()` returns early on the
    # `NEMETON_DB_URL` envvar without ever forcing the promise, so the
    # reactive missed its dep on `current_project` and never re-fetched
    # on project switch. In local SQLite mode the bug was masked
    # because the resolver does end up touching `project$path`.
    zones_refresh <- shiny::reactiveVal(0L)

    # v0.73.0 (spec 020) - Le selecteur ne liste plus TOUTES les zones
    # de la base (`list_monitoring_zones`) mais UNIQUEMENT celles du
    # projet courant (`nemeton::find_zones_by_project(con,
    # project_uuid)`). Avant ce bump, charger un projet sans zone
    # propre faisait retomber le menu sur la 1re zone alphabetique
    # de la base (ex. " villards ") - l'utilisateur voyait des alertes
    # d'un AUTRE projet sans s'en rendre compte. Desormais le menu
    # est vide tant que `build_project_monitoring_zones()` n'a pas
    # cree les 4 strates `_tot/_feu/_res/_mix` du projet courant.
    zones <- shiny::reactive({
      zones_refresh()                       # explicit refresh trigger
      proj <- app_state$current_project     # explicit dep on project
      if (is.null(proj) || is.null(proj$id)) {
        return(data.frame(id = integer(0), name = character(0),
                          stringsAsFactors = FALSE))
      }
      con <- mon_con()  # connexion RO reutilisee (perf)
      if (is.null(con)) {
        return(data.frame(id = integer(0), name = character(0),
                          stringsAsFactors = FALSE))
      }
      tryCatch(
        nemeton::find_zones_by_project(con, project_uuid = proj$id),
        error = function(e) {
          cli::cli_alert_warning(
            "find_zones_by_project failed: {e$message}")
          data.frame(id = integer(0), name = character(0),
                     stringsAsFactors = FALSE)
        }
      )
    })

    # Phase A (spec 008 sect.15, ADR-013 A5, decision D2) - FORDEAD est
    # TOUJOURS calcule sur la zone `_tot` (union complete des UGFs),
    # quelle que soit la strate selectionnee au menu `zone_id`.
    # L'affichage par strate n'est plus qu'un masquage du raster `_tot`
    # (cf. mod_monitoring_fordead_map). Cette resolution centralise l'id
    # de la zone `_tot` pour le lancement du run, le stamping du resultat
    # et la reconciliation disque - tous doivent pointer sur la MEME
    # zone `_tot` (cache `zone_<id_tot>/`). Renvoie NA s'il n'y a pas de
    # zone `_tot` (projet sans zones generees) -> le garde-fou de
    # lancement bascule alors sur " validez d'abord une zone ".
    fordead_zone_id <- shiny::reactive({
      z <- zones()
      if (is.null(z) || !nrow(z)) return(NA_integer_)
      idx <- grep("_tot$", as.character(z$name))
      if (!length(idx)) return(NA_integer_)
      suppressWarnings(as.integer(z$id[idx[1]]))
    })

    # Zone sur laquelle FAST est CALCULE et mis en cache (mission 017, parite
    # FORDEAD / RECONFORT) : la zone `_tot`, la strate du menu ne fait que
    # decouper l'affichage. REPLI EXPLICITE sur le menu quand le projet n'a pas
    # de `_tot` : `as.character(NA)` passerait la garde `nzchar()` des modules
    # (nzchar(NA) vaut TRUE) et le coeur s'arreterait sur un NA.
    fast_run_zone_id <- shiny::reactive({
      id <- fordead_zone_id()
      if (is.na(id)) input$zone_fast else as.character(id)
    })

    # Mission 147 - zone de l'ICD : celle de SA liste (`_tot`), repli sur la
    # zone `_tot` resolue en base. Calcul et cartes ICD pointent la meme zone.
    # Mission 186 : le calcul reste TOUJOURS sur `_tot` ; la strate de la liste
    # (`icd_strate_id`) ne decoupe que l'affichage, comme FAST. Repli sur la
    # liste quand le projet n'a pas de `_tot`.
    icd_zone_id <- shiny::reactive({
      id <- fordead_zone_id()
      if (!is.na(id)) return(id)
      sel <- suppressWarnings(as.integer(input$zone_icd %||% NA))
      if (length(sel) == 1L && !is.na(sel)) sel else NA_integer_
    })
    icd_strate_id <- shiny::reactive({
      sel <- suppressWarnings(as.integer(input$zone_icd %||% NA))
      if (length(sel) == 1L && !is.na(sel)) sel else icd_zone_id()
    })

    # Push zones into the selectInput. Empty list -> empty choices, the
    # status card explains why. If the loaded project was previously
    # registered as a zone (`metadata$monitoring_zone_id`), pre-select
    # that zone instead of the first alphabetic one - saves the user a
    # click on every project re-open.
    #
    # v0.36.2 - when the active project has NO `monitoring_zone_id`
    # (fresh project, zone never registered), clear the selection
    # rather than falling back to `choices[1]`. Pre-selecting the first
    # alphabetic zone was misleading because that zone belongs to
    # *another* project and the user would see its alerts / pixel-map
    # data thinking they were for the new project. An empty selection
    # propagates correctly through downstream reactives (`alerts`,
    # `validity`, `obs_pixel_data`, FAST/FORDEAD modules) which all
    # bail on `!nzchar(les listes de zones)`. The user registers a zone via
    # the dedicated button to bind it to this project.
    zone_listes_ids <- shiny::reactiveVal(NULL)
    shiny::observe({
      z <- zones()
      choices <- if (nrow(z)) stats::setNames(as.character(z$id), z$name)
                 else character(0)

      preferred <- character(0)
      # v0.73.0 (spec 020) - Strategie de selection par defaut :
      # 1. La zone `_tot` du projet courant (toujours presente apres
      #    `build_project_monitoring_zones`, contient l'union de
      #    toutes les UGFs sans filtre essence).
      # 2. Sinon, le `monitoring_zone_id` memorise dans les
      #    metadonnees du projet (back-compat avant spec 020 ou
      #    une seule zone etait creee par projet).
      # 3. Sinon, vide (selected = "") - le bandeau " generer les
      #    zones " apparaitra cote UI.
      if (nrow(z)) {
        # Cherche la zone dont le nom se termine par `_tot`
        # (convention spec 020, independante du slug projet).
        tot_idx <- grep("_tot$", as.character(z$name))
        if (length(tot_idx) >= 1L) {
          preferred <- as.character(z$id[tot_idx[1]])
        }
      }
      if (!length(preferred)) {
        pmeta_id <- app_state$current_project$metadata$monitoring_zone_id
        if (!is.null(pmeta_id) && length(pmeta_id) == 1L) {
          candidate <- as.character(pmeta_id)
          if (candidate %in% choices) preferred <- candidate
        }
      }
      # v0.72.0 - `selected = ""` force explicitement la
      # non-selection (le `character(0)` etait interprete comme
      # " ne pas changer " par certaines combos Shiny).
      selected <- if (length(preferred)) preferred else ""

      # Mission 147 - quatre listes, une par onglet. FAST / FORDEAD /
      # RECONFORT proposent toutes les strates du projet (la strate decoupe
      # l'affichage et borne le plan de validation ; le calcul reste sur
      # `_tot`). L'ICD n'a de sens que sur `_tot`.
      # Mission 186 - quatre surfaces seulement (total, mixte, feuillus,
      # resineux), libellees ; les valeurs (id) restent celles des zones.
      i18n_z <- i18n_r()
      choices <- .zone_choices_strates(z, i18n_z)
      choices_tot <- .zone_choices_strates(z, i18n_z, strates = "tot")
      selected_tot <- if (length(choices_tot)) unname(choices_tot[1]) else ""
      if (!(selected %in% choices)) selected <- ""
      # Mission 190 : un simple changement de langue ne change que les
      # libelles (memes ids) : on garde alors la surface choisie dans chaque
      # liste au lieu de la remettre sur `_tot`.
      memes_ids <- identical(shiny::isolate(zone_listes_ids()), unname(choices))
      zone_listes_ids(unname(choices))
      for (id in c("zone_fast", "zone_fordead", "zone_reconfort")) {
        shiny::updateSelectInput(
          session, id, choices = choices,
          selected = .selection_conservee(
            memes_ids, shiny::isolate(input[[id]]), choices, selected))
      }
      # Mission 186 : l'ICD propose les quatre surfaces (calcul sur `_tot`).
      shiny::updateSelectInput(
        session, "zone_icd", choices = choices,
        selected = .selection_conservee(
          memes_ids, shiny::isolate(input$zone_icd), choices, selected_tot))
    })

    # v0.87.2 - Re-aligne `metadata$monitoring_zone_id` du projet courant
    # sur sa zone `_tot` (union complete des UGFs, convention spec 020).
    # Corrige les projets dont la metadata pointe encore sur une zone
    # pre-spec-020 (mono-zone) ou sur une zone d'un autre projet. Memoire
    # + persistance disque, une seule fois (garde sur l'egalite). N'opere
    # que sur l'onglet Suivi sanitaire (ou la zone est utilisee).
    shiny::observe({
      shiny::req(identical(app_state$active_main_tab, "monitoring"))
      z <- zones()
      proj <- app_state$current_project
      if (is.null(proj) || is.null(proj$id) || !nrow(z)) return()
      tot_idx <- grep("_tot$", as.character(z$name))
      if (!length(tot_idx)) return()
      tot_id <- suppressWarnings(as.integer(z$id[tot_idx[1]]))
      if (is.na(tot_id)) return()
      cur <- suppressWarnings(as.integer(proj$metadata$monitoring_zone_id))
      if (length(cur) == 1L && !is.na(cur) && identical(cur, tot_id)) return()
      proj$metadata$monitoring_zone_id <- tot_id
      app_state$current_project <- proj
      tryCatch(
        update_project_metadata(proj$id, list(monitoring_zone_id = tot_id)),
        error = function(e) cli::cli_alert_warning(
          "realign monitoring_zone_id failed: {e$message}")
      )
      cli::cli_alert_info(
        "monitoring_zone_id realigned to _tot zone {tot_id}")
    })

    # ----- FAST zone surfaces banner (v0.77.0) -----------------------
    # Surface (ha) + part (%) des 4 strates projet `_tot/_feu/_res/_mix`,
    # affichee dans la barre laterale (bandeaux). Depend de `zones()` (les
    # zones du projet courant) ; calcule l'aire de chaque polygone via
    # `get_monitoring_zone_aoi()` (EPSG:2154) + `sf::st_area`. NULL hors
    # mode quick ou quand aucune zone n'existe -> le bandeau disparait.
    fast_zone_surfaces <- shiny::reactive({
      if (!identical(input$mode %||% "quick", "quick")) return(NULL)
      z <- zones()
      if (is.null(z) || !nrow(z)) return(NULL)
      con <- mon_con()  # connexion RO reutilisee (perf)
      if (is.null(con)) return(NULL)
      .compute_zone_surfaces(con, z)
    })

    output$fast_zone_surfaces <- shiny::renderUI({
      df <- fast_zone_surfaces()
      if (is.null(df) || !nrow(df)) return(NULL)
      i18n <- i18n_r()
      # Un segment par strate presente, format " Label : X.X ha (NN %) ".
      items <- lapply(seq_len(nrow(df)), function(i) {
        label <- i18n$t(df$label_key[i])
        txt <- if (identical(df$strata[i], "tot") || is.na(df$pct[i])) {
          sprintf(i18n$t("monitoring_fast_surf_item_tot"),
                  label, df$ha[i])
        } else {
          sprintf(i18n$t("monitoring_fast_surf_item"),
                  label, df$ha[i], df$pct[i])
        }
        htmltools::tags$span(class = "badge bg-light text-dark border me-2", txt)
      })
      # v0.77.1 - Bloc en carte (symetrie avec les bandeaux de validite
      # FORDEAD " Composition d'essences... "), bordure info bleue : icone
      # + titre en gras, surfaces des strates dans le corps.
      htmltools::tags$div(
        class = "card border-info mb-3",
        htmltools::tags$div(
          class = "card-body py-2",
          htmltools::div(
            class = "d-flex align-items-start",
            bsicons::bs_icon("rulers", class = "me-2 fs-4 text-info"),
            htmltools::tags$div(
              htmltools::tags$strong(i18n$t("monitoring_fast_surfaces_title")),
              htmltools::tags$div(
                class = "small d-flex flex-wrap gap-2 mt-1", items)
            )
          )
        )
      )
    })
    shiny::outputOptions(output, "fast_zone_surfaces",
                         suspendWhenHidden = FALSE)

    # ----- Register-this-project-as-zone bridge ----------------------

    # Reactive: does the loaded project have UGFs defined? Depuis spec
    # 020, les zones de suivi sont construites par croisement UGF x BD
    # Foret v2 (`build_project_monitoring_zones`) - PLUS a partir d'un
    # plan d'echantillonnage. Le prerequis du bouton " Enregistrer la
    # zone " est donc " des UGF definies ", pas un `samples.gpkg`
    # (vestige pre-spec-020). Check leger : `project$ugs` (1re garde de
    # `ug_build_sf`), pas de geometrie reconstruite.
    ugf_present <- shiny::reactive({
      project <- app_state$current_project
      if (is.null(project)) return(FALSE)
      ugs <- project$ugs
      !is.null(ugs) && nrow(ugs) > 0L
    })

    # Reactive: la BD Foret v2 du projet est-elle en cache ? Les zones de
    # suivi sont un croisement UGF x BD Foret v2 : le GPKG
    # `<projet>/cache/layers/bdforet.gpkg` est produit par
    # `download_ign_bdforet()` AU PREMIER CALCUL du projet (onglet Synthese).
    # Sans lui, `build_project_monitoring_zones()` ne peut pas croiser les
    # strates - prerequis au meme titre que " UGF definies ".
    bdforet_present <- shiny::reactive({
      project <- app_state$current_project
      if (is.null(project) || is.null(project$path)) return(FALSE)
      file.exists(file.path(project$path, "cache", "layers", "bdforet.gpkg"))
    })

    register_running <- shiny::reactiveVal(FALSE)

    # Button state: enabled iff project is loaded, samples exist on
    # disk, the DB is configured, and no registration is in flight.
    shiny::observe({
      has_project <- !is.null(app_state$current_project) &&
                     !is.null(app_state$current_project$id)
      has_db <- {
        con <- get_monitoring_db_connection(project = app_state$current_project,
                                            read_only = TRUE)
        on.exit(close_monitoring_db_connection(con), add = TRUE)
        !is.null(con)
      }
      shiny::updateActionButton(
        session, "register",
        disabled = !has_project || !ugf_present() || !bdforet_present() ||
                   !has_db || isTRUE(register_running())
      )
    })

    # Hint surfaces the first failing gate so the user knows what to
    # do (load a project / define UGFs / configure the monitoring DB).
    # Hidden when the button is enabled.
    output$register_hint <- shiny::renderUI({
      i18n <- i18n_r()
      has_project <- !is.null(app_state$current_project) &&
                     !is.null(app_state$current_project$id)
      if (!has_project) {
        return(htmltools::tags$small(class = "text-danger d-block",
          i18n$t("monitoring_register_no_project")))
      }
      if (!bdforet_present()) {
        return(htmltools::tags$small(class = "text-danger d-block",
          i18n$t("zones_bdforet_missing")))
      }
      if (!ugf_present()) {
        return(htmltools::tags$small(class = "text-danger d-block",
          i18n$t("monitoring_register_no_samples")))
      }
      # Distinguish "RSQLite pkg missing" from "PG configured but
      # unreachable" so the user gets an actionable hint instead of
      # the generic "non configuree" message.
      backend <- monitoring_db_backend(project = app_state$current_project)
      if (identical(backend, "none")) {
        return(htmltools::tags$small(class = "text-danger d-block",
          i18n$t("monitoring_db_local_pkg_missing")))
      }
      con <- get_monitoring_db_connection(project = app_state$current_project,
                                          read_only = TRUE)
      on.exit(close_monitoring_db_connection(con), add = TRUE)
      if (is.null(con)) {
        return(htmltools::tags$small(class = "text-danger d-block",
          i18n$t("monitoring_register_no_db")))
      }
      NULL
    })

    # v0.73.0 (spec 020) - Click handler refactore.
    #
    # Avant : `register_project_as_zone(con, project)` creait UNE
    # zone a partir des placettes (`samples.gpkg`). Le selecteur
    # multi-projets pouvait alors croiser des zones de plusieurs
    # projets (bug villards/Mouthe).
    #
    # Maintenant : `nemeton::build_project_monitoring_zones()` cree
    # jusqu'a 4 zones (`_tot/_feu/_res/_mix`) par croisement de
    # l'union des UGFs avec les strates BD Foret v2. La fonction
    # core est en `upsert` (`replace = TRUE` par defaut) -> un re-clic
    # supprime puis recree les zones du projet (les `zone_id`
    # changent ; `prune_orphan_zone_caches()` nettoie les anciens
    # dossiers `cache/layers/*/zone_<old_id>/` orphelins).
    #
    # Inputs coeur :
    #   * `project_name = project$metadata$name`  (ex. "Mouthe" ;
    #     le nom vit dans `metadata`, pas au 1er niveau de l'objet
    #     projet - fallback `project$id` si jamais absent)
    #   * `project_uuid = project$id`           (`<ts>_<rand>` = id local)
    #   * `ugf = ug_build_sf(project)`          (sf des UGFs)
    #   * `bdforet = sf::st_read(<proj>/cache/layers/bdforet.gpkg)`
    #     Si absent -> message " lancer le calcul du projet d'abord "
    #     (ne PAS appeler la fonction).
    # ORCHESTRATION - corps extrait : le bouton d'enregistrement et l'etape
    # " sante_zone " du lancement enchaine creent les zones par le meme
    # chemin.
    # Un moteur sante (FAST, FORDEAD, RECONFORT) tourne-t-il ? Les taches sont
    # definies plus bas dans le module : resolues a l'appel, pas ici.
    .moteur_sante_en_cours <- function() {
      en_cours <- function(nom) {
        t <- get0(nom, envir = environment(.moteur_sante_en_cours), inherits = FALSE)
        !is.null(t) && identical(tryCatch(shiny::isolate(t$status()),
                                          error = function(e) NA), "running")
      }
      any(vapply(c("fast_task", "fordead_task", "reconfort_task",
                 "icd_task"), en_cours, logical(1)))
    }

    .enregistrer_zones_suivi <- function() {
      i18n <- i18n_r()
      project <- app_state$current_project
      if (is.null(project) || is.null(project$id)) {
        shiny::showNotification(i18n$t("monitoring_register_no_project"),
                                type = "warning", duration = 4)
        return(invisible(FALSE))
      }
      # Pre-requis BD Foret : produite au 1er calcul projet via
      # `download_ign_bdforet`. Sans ce GPKG, le croisement avec les
      # strates BD Foret v2 est impossible.
      # Pas pendant un calcul : recreer les zones change leurs identifiants et
      # purge les caches de l'ancien - le resultat du run en cours etait perdu.
      if (.moteur_sante_en_cours()) {
        shiny::showNotification(i18n$t("zones_bloquees_calcul"),
                                type = "warning", duration = 6)
        return(invisible(FALSE))
      }
      bdforet_gpkg <- file.path(project$path, "cache", "layers",
                                "bdforet.gpkg")
      if (!file.exists(bdforet_gpkg)) {
        shiny::showNotification(
          i18n$t("zones_bdforet_missing"),
          type = "warning", duration = 8
        )
        return(invisible(FALSE))
      }
      # Pre-requis UGFs : ug_build_sf renvoie NULL quand le projet
      # n'a pas d'UGF defini (ex. nouveau projet).
      ugf_sf <- tryCatch(ug_build_sf(project), error = function(e) NULL)
      if (is.null(ugf_sf) || nrow(ugf_sf) == 0L) {
        shiny::showNotification(
          i18n$t("monitoring_register_no_samples"),
          type = "warning", duration = 5
        )
        return(invisible(FALSE))
      }
      con <- get_monitoring_db_connection(project = app_state$current_project)
      if (is.null(con)) {
        shiny::showNotification(i18n$t("monitoring_register_no_db"),
                                type = "error", duration = 5)
        return(invisible(FALSE))
      }
      on.exit(close_monitoring_db_connection(con), add = TRUE)

      register_running(TRUE)
      shiny::showNotification(i18n$t("monitoring_register_running"),
                              type = "message", duration = 3,
                              id = session$ns("register_running_notif"))

      bdforet_sf <- tryCatch(
        sf::st_read(bdforet_gpkg, quiet = TRUE),
        error = function(e) NULL
      )
      if (is.null(bdforet_sf)) {
        register_running(FALSE)
        shiny::showNotification(
          sprintf("%s : %s",
                  i18n$t("monitoring_register_error"),
                  i18n$t("bdforet_gpkg_illisible")),
          type = "error", duration = 8
        )
        return(invisible(FALSE))
      }

      result <- tryCatch(
        nemeton::build_project_monitoring_zones(
          con,
          project_name = project$metadata$name %||% project$id,
          project_uuid = project$id,
          ugf          = ugf_sf,
          bdforet      = bdforet_sf
          # strata=c("tot","feu","res","mix"), replace=TRUE (defaults)
        ),
        error = function(e) e
      )
      register_running(FALSE)
      # Empreinte des sources qui viennent de produire ces zones. C'est elle
      # qui permettra a la chaine de NE PAS les recreer pour rien : `replace`
      # supprime puis reinsere, donc les ids changent, et tout ce qui est
      # indexe dessus (`output_zone_<id>/`, marqueurs de reprise compris)
      # devient orphelin.
      if (!inherits(result, "error")) .ecrire_zones_cle(project)

      if (inherits(result, "error")) {
        shiny::showNotification(
          sprintf("%s : %s", i18n$t("monitoring_register_error"),
                  conditionMessage(result)),
          type = "error", duration = 8
        )
        return(invisible(FALSE))
      }

      # v0.73.0 - Best-effort : purger les caches orphelins
      # `cache/layers/*/zone_<old_id>/` (les zone_id changent a
      # chaque upsert, donc les anciens dossiers trainent sinon).
      .prune_zone_caches(con, project)

      # Memoriser la zone `_tot` (la plus inclusive) comme zone
      # par defaut du projet - l'observer du selecteur s'aligne
      # deja sur cette convention via `grep(\"_tot$\", z$name)`.
      tot_id <- result$tot %||% NA_integer_
      if (!is.na(tot_id)) {
        project$metadata$monitoring_zone_id <- tot_id
        app_state$current_project <- project
      }
      zones_refresh(zones_refresh() + 1L)

      # Recap : strates creees (cles non-NULL du resultat) + strates
      # vides (cles manquantes, ex. projet 100% feuillu -> `res` absent).
      built_strata <- names(result)[!vapply(
        result, is.null, logical(1))]
      n_built <- length(built_strata)
      shiny::showNotification(
        sprintf(i18n$t("zones_build_success_fmt"),
                n_built,
                paste(built_strata, collapse = ", ")),
        type = "message", duration = 6
      )
      invisible(TRUE)
    }

    shiny::observe({
      .enregistrer_zones_suivi()
    }) |>
      shiny::bindEvent(input$register, input$register_inline,
                       ignoreInit = TRUE)

    # --- Lancement enchaine : etape " sante_zone " ---------------------
    # Cree les zones de suivi du projet, prealable des trois moteurs sante.
    # L'enregistrement est SYNCHRONE : on repond dans la foulee, en relisant
    # les metadonnees pour savoir si une zone existe desormais - c'est le
    # seul critere qui compte pour les etapes suivantes.
    shiny::observeEvent(app_state$pipeline_request, {
      req <- app_state$pipeline_request
      if (!pipeline_targets(req, "sante_zone")) return()
      i18n <- i18n_r()
      projet <- app_state$current_project
      if (is.null(projet)) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_no_project"))
        return()
      }
      # Le suivi tourne aussi en SQLite local (defaut sans PostgreSQL) :
      # tester le backend reel, pas la seule configuration PostgreSQL.
      if (identical(monitoring_db_backend(projet), "none")) {
        pipeline_answer(app_state, req, "skipped",
                        i18n$t("monitoring_register_no_db"))
        return()
      }
      # Zones deja a jour : ne PAS les recreer. `replace = TRUE` supprime puis
      # reinsere, donc les identifiants changent - et avec eux le repertoire
      # `output_zone_<id>` de FORDEAD et de RECONFORT. Mesure sur Couchey :
      # 6,3 Go orphelins en trois runs, et surtout les marqueurs d'idempotence
      # de l'ingestion RECONFORT laisses derriere, ce qui faisait tout
      # re-telecharger a chaque fois. Ici seulement : le bouton de l'onglet
      # reenregistre toujours.
      if (.zones_a_jour(projet, shiny::isolate(zones()))) {
        pipeline_answer(app_state, req, "skipped",
                        i18n$t("pipeline_skip_zones_a_jour"))
        return()
      }
      # Le helper rend TRUE ou FALSE : ses echecs (pas de BD Foret, pas d'UGF,
      # base indisponible...) etaient notifies sans erreur, et la chaine
      # affichait " zones ok " avant de sauter les trois moteurs.
      ok <- tryCatch(
        if (isTRUE(.enregistrer_zones_suivi())) TRUE
        else i18n$t("monitoring_register_error"),
        error = function(e) {
          cli::cli_warn("pipeline sante_zone: {conditionMessage(e)}")
          conditionMessage(e)
        })
      pipeline_answer(app_state, req,
                      if (isTRUE(ok)) "ok" else "error",
                      if (isTRUE(ok)) NULL else .strip_ansi(as.character(ok)))
    })

    # DB status card - seven states:
    #   0. Async probe still running        -> spinning gear card
    #   1. No PG env AND no project         -> "open a project" hint (warning)
    #   2. No PG env, project loaded, RSQLite pkg missing -> install hint (warning)
    #   3. Probe failed (server down, bad URL, migration error, ...) -> warning + real message
    #   4. Local SQLite ready                -> info banner with multi-user hint
    #   5. Postgres connected, zero zones    -> info
    #   6. Postgres or SQLite ready, zones available -> success
    #
    # The probe (ExtendedTask) is fired by the observer above whenever
    # the project changes. While it runs, the spinning gear card stays
    # visible - no toast race, no perceived freeze, no busy overlay.
    output$db_status <- shiny::renderUI({
      i18n     <- i18n_r()
      project  <- app_state$current_project
      backend  <- monitoring_db_backend(project = project)

      # Diagnose first WITHOUT opening a connection, so we can pick
      # the right user-facing message even when the connection itself
      # would later fail.
      if (identical(backend, "none")) {
        if (is.null(project)) {
          return(.monitoring_status_card(
            icon  = "folder2-open",
            class = "border-warning",
            title = i18n$t("monitoring_db_unavailable"),
            body  = i18n$t("monitoring_db_no_project")
          ))
        }
        # Project loaded, PG env absent, and not classified as a local
        # file backend means RSQLite is missing (otherwise the resolver
        # would have produced a sqlite://... URL).
        return(.monitoring_status_card(
          icon  = "exclamation-circle",
          class = "border-warning",
          title = i18n$t("monitoring_db_unavailable"),
          body  = i18n$t("monitoring_db_local_pkg_missing")
        ))
      }

      # Probe still running or not yet fired - show the spinning gear.
      st <- db_probe_state()
      if (identical(st$state, "initial") || identical(st$state, "running")) {
        title <- if (identical(backend, "local"))
                   i18n$t("monitoring_db_local_creating")
                 else
                   i18n$t("monitoring_db_connecting")
        return(.monitoring_loading_card(
          icon  = "gear-fill",
          title = title,
          body  = i18n$t("monitoring_db_loading_hint")
        ))
      }

      # Probe failed - surface the real cause captured in the worker
      # (db_connect or migration error) so the user can act.
      if (identical(st$state, "error")) {
        err <- st$error
        body <- if (identical(err, "legacy_schema")) {
          i18n$t("monitoring_db_legacy_schema")
        } else if (!is.null(err) && nzchar(err) && !identical(err, "no_url")) {
          paste0(i18n$t("monitoring_db_check_env"), " \u2014 ", err)
        } else {
          i18n$t("monitoring_db_check_env")
        }
        return(.monitoring_status_card(
          icon  = "exclamation-circle",
          class = "border-warning",
          title = i18n$t("monitoring_db_unavailable"),
          body  = body
        ))
      }

      # Probe succeeded - open a sync connection in the main process to
      # count zones for the success banner. Schema is already migrated
      # so this is a fast handshake (< 100 ms typical). v0.48.2 -
      # read_only : un simple COUNT, ne doit pas tenir un verrou RW
      # qui bloquerait le worker d'ingestion.
      con <- get_monitoring_db_connection(project = project,
                                          read_only = TRUE)
      on.exit(close_monitoring_db_connection(con), add = TRUE)
      if (is.null(con)) {
        err <- last_monitoring_db_error()
        body <- if (identical(err, "legacy_schema")) {
          i18n$t("monitoring_db_legacy_schema")
        } else if (!is.null(err) && nzchar(err)) {
          paste0(i18n$t("monitoring_db_check_env"), " \u2014 ", err)
        } else {
          i18n$t("monitoring_db_check_env")
        }
        return(.monitoring_status_card(
          icon  = "exclamation-circle",
          class = "border-warning",
          title = i18n$t("monitoring_db_unavailable"),
          body  = body
        ))
      }
      n <- nrow(zones())
      # Local SQLite mode gets its own bandeau so the user sees it is
      # a single-user fallback (not a misconfigured Postgres). Hint
      # mentions how to switch to Postgres for multi-user setups.
      if (identical(backend, "local")) {
        body <- if (n == 0L) {
          paste(i18n$t("monitoring_zone_register_hint"),
                i18n$t("monitoring_db_local_hint"), sep = " \u2014 ")
        } else {
          paste(sprintf(i18n$t("monitoring_db_connected"), n),
                i18n$t("monitoring_db_local_hint"), sep = " \u2014 ")
        }
        return(.monitoring_status_card(
          icon  = "database",
          class = "border-info",
          title = i18n$t("monitoring_db_local"),
          body  = body
        ))
      }
      if (n == 0L) {
        # v0.52.7 - Bouton d'action INLINE dans le bandeau. Le bouton
        # sidebar `input$register` existe deja, mais il vit sous la
        # zone "Mode de suivi" et tombe souvent sous le pli sur les
        # ecrans courants -> l'utilisateur voit le message mais pas
        # l'action. On rajoute donc un bouton dans le bandeau lui-meme
        # qui appelle la meme logique (via `input$register_inline` ;
        # observer ci-dessous est un alias de `input$register`).
        return(.monitoring_status_card(
          icon  = "info-circle",
          class = "border-info",
          title = i18n$t("monitoring_zone_none"),
          body  = htmltools::tagList(
            htmltools::tags$div(i18n$t("monitoring_zone_register_hint")),
            htmltools::tags$div(
              class = "mt-2",
              shiny::actionButton(
                session$ns("register_inline"),
                label = i18n$t("monitoring_register_btn"),
                icon  = shiny::icon("plus-circle"),
                class = "btn-primary btn-sm"
              )
            )
          )
        ))
      }
      # v0.52.5 - Detection de l'etat " orphelin " : la DB contient
      # des zones (n > 0) mais aucune n'est rattachee au projet
      # charge. Symptome typique d'un wipe par les tests coeur
      # (`helper-monitoring.R` ligne 82-88 DROP CASCADE 7 tables
      # monitoring sans garde-fou - incident villards 2026-05-31).
      # Sans cette detection, l'utilisateur voyait le bandeau de
      # succes vert " N zone(s) connectee(s) " alors qu'aucune ne
      # lui appartient, le dropdown restait vide, et FAST plantait
      # plus tard en FK violation " plot_id=2 not in plot ". Avec
      # ce bandeau jaune-warning, l'utilisateur sait quoi faire :
      # cliquer sur " Enregistrer ce projet comme zone de suivi "
      # dans la barre laterale (le bouton existe deja, on ne
      # duplique pas l'action - on guide).
      #
      # Detection : on lit la colonne `project_uuid` de
      # `monitoring_zone` (ajoutee par migration 0003) et on verifie
      # qu'au moins une zone porte l'id du projet courant. Si
      # toutes les zones ont `project_uuid IS NULL` (stubs de tests)
      # ou correspondent a d'AUTRES projets, on bascule sur le
      # warning. Requete en best-effort : si la colonne n'existe
      # pas encore (migration 0003 non appliquee), on retombe sur
      # le banner de succes classique.
      if (!is.null(project) && !is.null(project$id)) {
        zones_pu <- tryCatch(
          DBI::dbGetQuery(
            con,
            "SELECT project_uuid FROM monitoring_zone WHERE project_uuid IS NOT NULL"
          )$project_uuid,
          error = function(e) NULL
        )
        if (!is.null(zones_pu) && !(project$id %in% zones_pu)) {
          # v0.52.7 - Meme logique que la branche n==0 : bouton
          # d'action INLINE dans le bandeau orphelin (le bouton
          # sidebar existant tombe souvent sous le pli).
          return(.monitoring_status_card(
            icon  = "exclamation-triangle-fill",
            class = "border-warning",
            title = i18n$t("monitoring_zone_orphan_title"),
            body  = htmltools::tagList(
              htmltools::tags$div(
                sprintf(i18n$t("monitoring_zone_orphan_body"), n)),
              htmltools::tags$div(
                class = "mt-2",
                shiny::actionButton(
                  session$ns("register_inline"),
                  label = i18n$t("monitoring_register_btn"),
                  icon  = shiny::icon("plus-circle"),
                  class = "btn-warning btn-sm"
                )
              )
            )
          ))
        }
      }
      .monitoring_status_card(
        icon  = "check-circle",
        class = "border-success",
        title = sprintf(i18n$t("monitoring_db_connected"), n),
        body  = NULL
      )
    })

    # ----- Async ingestion (phase 2) ----------------------------------

    # Surface the active Sentinel-2 COG cache path below the Run button
    # so the user knows where bands are persisted between runs (and so
    # they can wipe it from the filesystem if they need to). NULL when
    # no project is open - in that case nemeton falls back to its
    # in-memory legacy path and we display nothing.
    output$cache_hint <- shiny::renderUI({
      i18n <- i18n_r()
      cache_dir <- .resolve_s2_cache_dir(app_state$current_project)
      if (is.null(cache_dir)) return(NULL)
      htmltools::tags$div(
        title = sprintf(i18n$t("monitoring_cache_active_fmt"), cache_dir),
        sprintf(i18n$t("monitoring_cache_active_fmt"), cache_dir)
      )
    })

    fast_task <- run_ingestion_async()

    # Path to the progress.json file written by the ingest worker via
    # the nemeton progress_callback API (>= 0.21.2). NULL until the
    # first invoke. The reactivePoll below watches this path and the
    # toast observer re-renders the persistent "X/N tuiles..." card.
    ingest_progress_path <- shiny::reactiveVal(NULL)
    # Chrono unifie FAST (cf. R/utils_notif.R) : `fast_run_start` = instant
    # de lancement (NULL hors run) ; `fast_run_msg` = dernier libelle " en
    # cours ". Un observe dedie (plus bas) re-rend la notif chaque seconde
    # pour que le " - MM:SS " defile entre deux events de progression.
    fast_run_start <- shiny::reactiveVal(NULL)
    fast_run_msg   <- shiny::reactiveVal(NULL)
    # v0.85.2.9000 - Etat d'ingestion detecte au (re)chargement depuis
    # la sentinelle disque ecrite par le worker (`ingest_run.json`),
    # independant de toute session. Pilote `output$ingest_resume_banner`.
    # Voir `.detect_ingest_state()` + l'observer de detection plus bas.
    ingest_detected <- shiny::reactiveVal(list(state = "none"))
    # v0.70.4 - Garde contre le re-traitement du result du worker
    # FAST. Shiny ExtendedTask$result() peut, dans certains cycles
    # de vie (cascade reactive, transition status, etc.), refire
    # plusieurs fois pour le MEME result. Sans garde, l'observer
    # de fin de worker (l.~2020) re-emet le toast
    # `monitoring_ingest_success` (duration = 6 s) -> l'utilisateur
    # voit le toast apparaitre, disparaitre apres 6 s, re-apparaitre,
    # plusieurs fois. Le flag est reset a FALSE a chaque
    # `fast_task$invoke()` (cf. observeEvent input$run).
    fast_result_consumed <- shiny::reactiveVal(FALSE)
    # v0.71.1 - Parite FORDEAD : meme garde d'idempotence pour
    # `fordead_task$result()`. Symetrique a `fast_result_consumed`
    # (v0.70.4). Sans cela, le toast `fordead_success` est re-emis
    # plusieurs fois (clignote) ET le bouton " Lancer le diagnostic
    # FORDEAD " peut rester grise apparemment (l'observer fire en
    # boucle mais le `removeNotification`/`force_unlock_health` est
    # correctement re-applique).
    fordead_result_consumed <- shiny::reactiveVal(FALSE)

    # Path to the worker console log. The worker `sink()`s its stdout
    # and message stream to this file (see service_monitoring.R) so we
    # can tail it from the parent and mirror every `cli::cli_*` line
    # from nemeton into the developer's R console - including the
    # CACHE-DEBUG traces (`NEMETON_S2_CACHE_DEBUG=TRUE`) that nemeton
    # emits inside `.get_s2_band_raster`. Offset tracks how much has
    # already been streamed so we only print new content per tick.
    ingest_log_path   <- shiny::reactiveVal(NULL)
    ingest_log_offset <- shiny::reactiveVal(0L)

    ingest_progress <- shiny::reactivePoll(
      intervalMillis = 500L, session,
      checkFunc = function() {
        p <- ingest_progress_path()
        if (is.null(p) || !file.exists(p)) return("0")
        as.character(file.info(p)$mtime)
      },
      valueFunc = function() {
        p <- ingest_progress_path()
        if (is.null(p) || !file.exists(p)) return(NULL)
        tryCatch(
          jsonlite::read_json(p, simplifyVector = TRUE),
          error = function(e) NULL
        )
      }
    )

    # Tail the worker console log: every 500 ms, check the file size;
    # if it grew since the previous tick, read the new bytes and write
    # them straight to the parent's stdout via cat(). This bypasses
    # `future`'s built-in stdout capture (which would only release the
    # output at task completion) and gives the developer line-by-line
    # tracing in real time - exactly what running `run_app()` from a
    # terminal expects.
    ingest_log_tick <- shiny::reactivePoll(
      intervalMillis = 500L, session,
      checkFunc = function() {
        p <- ingest_log_path()
        if (is.null(p) || !file.exists(p)) return("0")
        as.character(file.info(p)$size)
      },
      valueFunc = function() {
        p <- ingest_log_path()
        if (is.null(p) || !file.exists(p)) return(NULL)
        sz <- as.numeric(file.info(p)$size)
        if (is.na(sz) || sz <= 0) return(NULL)
        off <- as.numeric(ingest_log_offset())
        if (sz <= off) return(NULL)
        chunk <- tryCatch({
          con <- file(p, open = "rb")
          on.exit(close(con), add = TRUE)
          if (off > 0) seek(con, where = off, origin = "start")
          raw <- readBin(con, what = "raw", n = sz - off)
          rawToChar(raw)
        }, error = function(e) "")
        ingest_log_offset(as.integer(sz))
        chunk
      }
    )

    # Forward newly-tailed bytes to the parent console. Single line of
    # cat() per tick keeps the worker's own newlines intact (we don't
    # re-wrap with cli::cli_*).
    shiny::observe({
      chunk <- ingest_log_tick()
      if (is.null(chunk) || !nzchar(chunk)) return()
      cli::cli_verbatim(sub("\n$", "", chunk))
    })

    # ------------------------------------------------------------------
    # v0.70.0 - Drain NDJSON append-only (brief logs FAST propres).
    # ------------------------------------------------------------------
    # Le worker ecrit en parallele 2 fichiers :
    #   * `<progress_path>.json`    : DERNIER event (replace), pilote le
    #     toast Shiny coalesce (observer `ingest_progress` plus haut).
    #   * `<progress_path>.ndjson`  : journal APPEND-ONLY, une ligne par
    #     event, jamais ecrase. Draine ici par offset (meme pattern que
    #     `ingest_log_tick`), garantit l'ordre 1->120 sans saut ni
    #     entrelacement pour le mirror console des `.log_band_event` /
    #     `.log_ingest_event`.
    #
    # Avant v0.70.0, le mirror console reposait uniquement sur le JSON
    # " dernier event " -> tick polling 500 ms, worker emettant 4-5 events
    # par scene en < 50 ms -> la quasi-totalite des events etait ecrasee
    # avant le poll suivant. Cause des " sauts " 1/120 -> 3 -> 23 -> 51 et
    # de la desynchro Tuile / Bande affichees (cf. brief).
    ingest_ndjson_path   <- shiny::reactive({
      p <- ingest_progress_path()
      if (is.null(p) || !nzchar(p)) return(NULL)
      if (grepl("\\.json$", p)) sub("\\.json$", ".ndjson", p)
      else paste0(p, ".ndjson")
    })
    ingest_ndjson_offset <- shiny::reactiveVal(0L)
    # Nouveau run = nouveau fichier : repartir du debut. Sans cela, au 2e run
    # FAST, l'offset du 1er run sautait les premieres lignes de progression.
    shiny::observeEvent(ingest_ndjson_path(), ingest_ndjson_offset(0L),
                        ignoreNULL = FALSE)

    ingest_ndjson_lines <- shiny::reactivePoll(
      intervalMillis = 300L, session,
      checkFunc = function() {
        p <- ingest_ndjson_path()
        if (is.null(p) || !file.exists(p)) return("0")
        as.character(file.info(p)$size)
      },
      valueFunc = function() {
        p <- ingest_ndjson_path()
        if (is.null(p) || !file.exists(p)) return(NULL)
        sz <- as.numeric(file.info(p)$size)
        if (is.na(sz) || sz <= 0) return(NULL)
        off <- as.numeric(ingest_ndjson_offset())
        # Fichier recree plus court (meme chemin) : relire depuis le debut.
        if (sz < off) off <- 0
        if (sz <= off) return(NULL)
        txt <- tryCatch({
          con <- file(p, open = "rb")
          on.exit(close(con), add = TRUE)
          if (off > 0) seek(con, where = off, origin = "start")
          raw <- readBin(con, what = "raw", n = sz - off)
          rawToChar(raw)
        }, error = function(e) "")
        ingest_ndjson_offset(as.integer(sz))
        if (!nzchar(txt)) return(NULL)
        Filter(nzchar, strsplit(txt, "\n", fixed = TRUE)[[1]])
      }
    )

    # Mirror console : itere sur CHAQUE event NDJSON dans l'ordre.
    # Seule responsabilite = lignes `Tuile X/N` / `-> Bande ...` -
    # le toast Shiny reste pilote par le JSON dernier-event.
    shiny::observe({
      lines <- ingest_ndjson_lines()
      if (is.null(lines) || !length(lines)) return()
      for (ln in lines) {
        ev <- tryCatch(jsonlite::fromJSON(ln), error = function(e) NULL)
        if (is.null(ev)) next
        current_phase <- as.character(ev$current %||% "")
        # Bandes : mirror systematique (volume principal du flux).
        if (current_phase %in% c("s2:band_cached", "s2:band_fetched")) {
          .log_band_event(ev, current_phase)
          next
        }
        # Scenes : Tuile X/N (les events scene_id / completed / total
        # passent dans .log_ingest_event).
        if (current_phase %in% c("s2:scene", "s2:scene_cached")) {
          status <- ev$status %||% "running"
          i_val  <- as.integer(ev$completed %||% ev$i %||% 0L)
          n_val  <- as.integer(ev$total     %||% ev$n %||% 0L)
          scene  <- as.character(ev$scene_id %||% "")
          .log_ingest_event(ev, status, i_val, n_val, scene)
        }
      }
    })

    # Render the persistent progress toast. Each event from the worker
    # replaces the previous one (same notification id) so we don't
    # stack 50 toasts during a long ingestion. The notification body
    # is built as HTML so we can prepend a spinning gear icon.
    #
    # nemeton@v0.21.2 emits payloads of the shape:
    #   { current: "s2:scene", completed: 0, total: 26,
    #     scene_id: "...", obs_date: "...", cloud_pct: 2.94,
    #     source: "pc" }
    # We also accept `i`/`n`/`status`/`phase` as fallbacks so the
    # observer survives a future schema rename without code changes.
    #
    # The observer also mirrors each event to the R console via
    # `cli::cli_alert_*` so a developer running the app from a
    # terminal sees the same per-scene progress as in the browser
    # (helpful for long ingestions and to spot scene-level errors).
    shiny::observe({
      ev <- ingest_progress()
      if (is.null(ev)) return()
      i18n <- i18n_r()
      status <- ev$status %||% "running"
      if (identical(status, "done")) return()
      current_phase <- as.character(ev$current %||% "")
      # Worker instrumentation events (v0.26.4+) - mirror them to the
      # console so developers see them in the terminal even when the
      # Shiny toast pipeline is debounced. Keep the persistent toast
      # updated so the user knows the worker reached each step.
      if (current_phase %in% c("s2:worker_started",
                               "s2:nemeton_call_starting")) {
        cli::cli_alert_info("Worker event: {current_phase}")
        m <- sprintf(i18n$t("monitoring_ingest_worker_event_fmt"),
                     current_phase)
        fast_run_msg(m)
        shiny::showNotification(
          .monitoring_spinning_msg(m, fast_run_start()),
          id          = session$ns("ingest_progress"),
          type        = "message",
          duration    = NULL,
          closeButton = FALSE
        )
        return()
      }
      # Fatal-error event surfaced by the worker BEFORE the future
      # rejects - gives us a real R error message instead of
      # "MultisessionFuture was interrupted".
      if (identical(current_phase, "s2:fatal_error")) {
        msg <- as.character(ev$error_message %||% "(unknown)")
        cls <- as.character(ev$error_class %||% "")
        cli::cli_alert_danger("Worker fatal error ({cls}): {msg}")
        shiny::showModal(shiny::modalDialog(
          title = i18n$t("monitoring_ingest_fatal_title"),
          shiny::tags$pre(msg),
          if (nzchar(cls)) shiny::tags$p(shiny::tags$small(cls)),
          easyClose = TRUE,
          footer    = shiny::modalButton(i18n$t("close"))
        ))
        return()
      }
      # Band-level success events fire sub-second per scene (2-4 bands
      # per scene) - letting them rewrite the toast would make it
      # flicker and lose the scene-level context.
      # v0.70.0 - Le mirror console (`.log_band_event`) passe desormais
      # par le drain NDJSON (cf. observer dedie plus haut), garanti
      # complet et ordonne. Ici on absorbe l'event sans rien faire
      # cote toast (le toast reste sur le scene-level state precedent).
      if (current_phase %in% c("s2:band_cached", "s2:band_fetched")) {
        return()
      }
      # Band-level FAILURE bubbles up as a non-persistent warning toast
      # (separate id so it stacks alongside the scene-level toast
      # instead of replacing it).
      if (identical(current_phase, "s2:band_fetch_failed")) {
        shiny::showNotification(
          sprintf(i18n$t("monitoring_ingest_band_failed_fmt"),
                  as.character(ev$band %||% "?"),
                  as.character(ev$error_message %||% ev$error %||% "")),
          id          = session$ns("ingest_band_failed"),
          type        = "warning",
          duration    = 6
        )
        return()
      }
      # v0.55.0 - Events `fast_prewarm:<index>_<mode>[ _done|_failed]`
      # emis par le coeur en fin d'ingestion reussie (spec 018
      # nemeton@v0.61.0). On les transforme en toasts localises a
      # partir des CLES MACHINE du payload (index / mode), pas en
      # parsant du texte FR. Mapping mode -> libelle i18n :
      #   "count"   -> fast_mode_frequence  (Frequence / Frequency)
      #   "rolling" -> fast_mode_intensite  (Intensite / Intensity)
      #   "trend"   -> fast_mode_trend      (Tendance / Trend)
      if (startsWith(current_phase, "fast_prewarm:")) {
        if (identical(current_phase, "fast_prewarm:complete")) {
          # v0.70.1 - Bug observe : sans `removeNotification`, le
          # toast running `fast_prewarm_progress` (id stable,
          # `duration = NULL`, persistent - cf. branche running plus
          # bas l.1601) survivait a la fin du worker. Consequence
          # UX : " Pre-calcul carte NDMI Intensite en cours... "
          # restait colle en bas a droite alors que le worker etait
          # termine. On retire explicitement le toast running ici,
          # puis on emet un toast court (4 s) confirmant la
          # disponibilite de l'app.
          shiny::removeNotification(session$ns("fast_prewarm_progress"))
          shiny::showNotification(
            i18n$t("monitoring_fast_diagnostic_complete"),
            id       = session$ns("fast_prewarm_complete"),
            type     = "message",
            duration = 4
          )
          cli::cli_alert_info("Worker event: fast_prewarm:complete")
          return()
        }
        if (identical(current_phase, "fast_prewarm:cancelled")) {
          shiny::showNotification(
            i18n$t("fast_prewarm_cancelled"),
            id       = session$ns("fast_prewarm_cancelled"),
            type     = "warning",
            duration = 5
          )
          return()
        }
        idx_payload  <- as.character(ev$index %||% "")
        mode_payload <- as.character(ev$mode  %||% "")
        if (!nzchar(idx_payload) || !nzchar(mode_payload)) {
          # Payload malforme (coeur incoherent). On log et ignore.
          cli::cli_alert_info(
            "Worker event: {current_phase} (payload incomplet)")
          return()
        }
        mode_label <- if (identical(mode_payload, "count")) {
          i18n$t("fast_mode_frequence")
        } else if (identical(mode_payload, "rolling")) {
          i18n$t("fast_mode_intensite")
        } else if (identical(mode_payload, "trend")) {
          i18n$t("fast_mode_trend")
        } else mode_payload
        if (endsWith(current_phase, "_done")) {
          shiny::showNotification(
            sprintf(i18n$t("fast_prewarm_done"), idx_payload, mode_label),
            id       = session$ns(
              sprintf("fast_prewarm_done_%s_%s",
                      idx_payload, mode_payload)),
            type     = "message",
            duration = 4
          )
        } else if (endsWith(current_phase, "_failed")) {
          err <- as.character(ev$error_message %||% ev$error %||% "")
          msg <- sprintf(i18n$t("fast_prewarm_failed"),
                         idx_payload, mode_label)
          if (nzchar(err)) msg <- paste0(msg, " \u2014 ", err)
          shiny::showNotification(
            msg,
            id       = session$ns(
              sprintf("fast_prewarm_failed_%s_%s",
                      idx_payload, mode_payload)),
            type     = "warning",
            duration = 6
          )
        } else {
          # phase running (sans suffixe `_done`/`_failed`).
          shiny::showNotification(
            sprintf(i18n$t("fast_prewarm_running"),
                    idx_payload, mode_label),
            id          = session$ns("fast_prewarm_progress"),
            type        = "message",
            duration    = NULL,
            closeButton = FALSE
          )
        }
        return()
      }
      # PC SAS token rotation is informational only - we surface it so
      # the user can correlate a brief pause with token rotation
      # instead of suspecting a network issue.
      if (identical(current_phase, "s2:pc_token_refreshed")) {
        shiny::showNotification(
          i18n$t("monitoring_ingest_token_refreshed"),
          id       = session$ns("ingest_pc_token"),
          type     = "default",
          duration = 3
        )
        return()
      }
      # DB cache lookup result: helps the user understand why a run is
      # fast (lots of obs already cached, skip_cached=TRUE shortcuts).
      if (identical(current_phase, "s2:cache_lookup")) {
        n_cached     <- as.integer(ev$n_cached     %||% 0L)
        n_to_process <- as.integer(ev$n_to_process %||% ev$n_remaining %||% 0L)
        m <- sprintf(i18n$t("monitoring_ingest_cache_lookup_fmt"),
                     n_cached, n_to_process)
        fast_run_msg(m)
        shiny::showNotification(
          .monitoring_spinning_msg(m, fast_run_start()),
          id          = session$ns("ingest_progress"),
          type        = "message",
          duration    = NULL,
          closeButton = FALSE
        )
        return()
      }
      # v0.70.3 - STAC search complete : initialise le toast a
      # (1/N) AVANT que le 1er event `s2:scene` ne soit capture.
      # Sans ce handler, le polling 500 ms du JSON dernier-event
      # rate frequemment la 1re scene (worker pousse `s2:scene
      # completed=0` puis `s2:scene completed=1` en bien moins
      # de 500 ms -> le JSON est ecrase deux fois entre 2 polls ->
      # le 1er event capturable etait souvent `completed=1`,
      # affiche " (2/N) " apres le `+1` de v0.70.2). Desormais
      # `(1/N) - demarrage...` apparait des `s2:search_done` ;
      # le 1er `s2:scene` capture remplace le toast par le
      # numero reel (qui peut sauter directement a `(3/N)`, mais
      # l'utilisateur a vu `(1/N)` au moins une fois).
      if (identical(current_phase, "s2:search_done")) {
        n_val_init <- as.integer(ev$total %||% ev$n %||% 0L)
        if (n_val_init > 0L) {
          m <- sprintf(i18n$t("monitoring_ingest_search_done_fmt"),
                       1L, n_val_init)
          fast_run_msg(m)
          shiny::showNotification(
            .monitoring_spinning_msg(m, fast_run_start()),
            id          = session$ns("ingest_progress"),
            type        = "message",
            duration    = NULL,
            closeButton = FALSE
          )
        }
        return()
      }
      i_val <- as.integer(ev$completed %||% ev$i %||% 0L)
      n_val <- as.integer(ev$total     %||% ev$n %||% 0L)
      scene <- as.character(ev$scene_id %||% "")
      # When scene_id is empty AND completed == 0, we're between the
      # STAC search and the first tile - show "Recherche STAC..." so
      # the user doesn't see a misleading "Tuile Sentinel-2 (0/N)".
      msg <- if (identical(status, "starting")) {
        i18n$t("monitoring_ingest_starting")
      } else if (!nzchar(scene) && i_val == 0L) {
        if (n_val > 0L)
          sprintf(i18n$t("monitoring_stac_search_with_count_fmt"), n_val)
        else
          i18n$t("monitoring_stac_search")
      } else if (nzchar(scene)) {
        # Sentinel-2 scene IDs are 60+ chars (e.g.
        # S2A_MSIL2A_20250610T103631_N0500_R108_T31TFM_20250610T142536)
        # and overflow the ~250 px Shiny notification box. Wrap the
        # scene_id in a small monospace span so the full id stays
        # readable on two short lines instead of being truncated.
        scene_html <- sprintf(
          paste0("<span style=\"font-size:9px;",
                 "font-family:monospace;",
                 "word-break:break-all;\">%s</span>"),
          htmltools::htmlEscape(scene)
        )
        # v0.70.2 - `i_val + 1L` : compteur 1-based pour la tuile
        # en cours (brief console FAST, Partie B). La garde STAC
        # plus haut (l.1664) reste sur `i_val == 0L` brut.
        htmltools::HTML(sprintf(
          i18n$t("monitoring_ingest_progress_named_fmt"),
          scene_html, i_val + 1L, n_val
        ))
      } else {
        sprintf(i18n$t("monitoring_ingest_progress_fmt"),
                i_val + 1L, n_val)
      }
      # v0.70.0 - `.log_ingest_event` (mirror Tuile X/N) demenage
      # dans l'observer NDJSON drain (cf. plus haut). Ici on ne
      # touche plus qu'au toast Shiny (replacement par id stable).
      fast_run_msg(msg)
      shiny::showNotification(
        .monitoring_spinning_msg(msg, fast_run_start()),
        id          = session$ns("ingest_progress"),
        type        = if (identical(status, "scene_error")) "warning" else "message",
        duration    = NULL,
        closeButton = FALSE
      )
    })

    # Chrono qui defile (FAST) : re-rend la notif " en cours " chaque
    # seconde entre deux events de progression (telechargement d'une scene
    # peut durer > 1 s). Meme id `ingest_progress` -> Shiny remplace le
    # contenu en place ; s'arrete des que le run se termine (`fast_run_start`
    # remis a NULL par les handlers de fin, qui suppriment aussi la notif).
    shiny::observe({
      st  <- fast_run_start()
      msg <- fast_run_msg()
      if (is.null(st) || is.null(msg)) return()
      shiny::invalidateLater(1000)
      shiny::showNotification(
        .monitoring_spinning_msg(msg, st),
        id          = session$ns("ingest_progress"),
        type        = "message",
        duration    = NULL,
        closeButton = FALSE
      )
    })

    # User-side override that force-unlocks the "Lancer" button even
    # when the worker is technically still running. Used by the
    # run_cancel button (see below): Shiny's ExtendedTask cannot be
    # cancelled, so when the worker is stuck looping over scenes that
    # all 403/404 (e.g. PC SAS token expired mid-run, Azure regional
    # outage), the user has no way to relaunch without restarting the
    # whole app. This flag lets them get a fresh "Lancer" button while
    # the orphan future continues in the background - that's safe
    # because the DB INSERTs are ON CONFLICT DO NOTHING.
    force_unlock_quick <- shiny::reactiveVal(FALSE)

    # Button state: grey out during a running ingestion (double-click
    # protection) AND the user has not overridden via run_cancel. The
    # observer fires every time `fast_task$status()` (a Shiny reactive)
    # transitions, which is the canonical way to track ExtendedTask
    # state.
    #
    # Cross-lock (v0.39.2): also greyed while a FORDEAD run is in
    # flight. FAST and FORDEAD share the project Sentinel-2 band cache
    # (`cache/layers/sentinel2/<scene>/<band>.tif`) - running both at
    # once risks two workers racing on the same `<band>.tif.tmp`. The
    # lock respects the *other* task's force-unlock: if FORDEAD was
    # abandoned via its cancel button, FAST is launchable again.
    shiny::observe({
      fast_running    <- identical(fast_task$status(), "running") &&
                         !isTRUE(force_unlock_quick())
      fordead_running <- identical(fordead_task$status(), "running") &&
                         !isTRUE(force_unlock_health())
      shiny::updateActionButton(session, "run",
                                disabled = fast_running || fordead_running)
    })

    # v0.70.1 - Filet de securite du toast `fast_prewarm_progress`
    # (persistent, `duration = NULL`). Si le coeur n'emet pas
    # `fast_prewarm:complete` a la fin (cas pathologique : hang
    # silencieux, exception non capturee cote prewarm, etc.), le
    # toast restait colle en bas a droite apres que le worker s'est
    # deja arrete. Cet observer watch la transition de
    # `fast_task$status()` hors de "running" et nettoie le toast de
    # force - y compris si l'utilisateur a force-unlocked via le
    # bouton " Annuler le diagnostic ".
    shiny::observe({
      status <- fast_task$status()
      if (!identical(status, "running")) {
        shiny::removeNotification(session$ns("fast_prewarm_progress"))
      }
    })

    # Render the cancel/reset button only while a real task is in
    # flight AND the user hasn't already force-unlocked. The button is
    # secondary-styled to make clear it's a recovery action, not the
    # primary CTA.
    output$run_cancel_panel <- shiny::renderUI({
      ns <- session$ns
      i18n <- i18n_r()
      if (!identical(fast_task$status(), "running")) return(NULL)
      if (isTRUE(force_unlock_quick())) return(NULL)
      shiny::actionButton(
        ns("run_cancel"),
        i18n$t("monitoring_run_cancel_btn"),
        icon  = bsicons::bs_icon("x-circle"),
        class = "btn-outline-secondary btn-sm w-100 mt-1"
      )
    })

    # Arret d'un run FAST (ingestion Sentinel-2). Extrait en helper :
    # appele par le bouton de l'onglet ET par le signal d'arret partage.
    #
    # `fast_run_start(NULL)` n'est pas cosmetique : l'observer du chrono
    # (plus bas, `invalidateLater(1000)`) RECREE la notification
    # `ingest_progress` chaque seconde tant qu'il est non-NULL. Un
    # `removeNotification()` seul serait annule une seconde plus tard -
    # c'est exactement le bandeau fantome constate le 2026-09-14.
    .reset_fast_run <- function() {
      # v0.52.0 - Vrai cancel cooperatif. On ecrit le flag AVANT le
      # force-unlock UI : le worker poll ce fichier entre chaque tuile
      # (nemeton@v0.53.0+) et sort proprement a la prochaine iteration
      # avec un resume `status = "cancelled"` (commit partiel des
      # tuiles deja ingerees). Le force-unlock libere l'UI sans
      # attendre cette sortie.
      cancel_path <- .resolve_progress_path(
        app_state$current_project, "fast_cancel.flag")
      if (!is.null(cancel_path)) {
        tryCatch(file.create(cancel_path),
                 error = function(e) NULL)
      }
      # Force-unlock the button immediately so the user can relaunch.
      actif <- !is.null(shiny::isolate(fast_run_start()))
      force_unlock_quick(TRUE)
      # Wipe every in-flight ingestion toast so the screen stops being
      # polluted by the old worker's stream of 403/404 warnings.
      # `fast_prewarm_progress` est du lot : elle n'etait retiree que par
      # l'event `fast_prewarm:complete`, donc un arret pendant le
      # prechauffage la laissait elle aussi a l'ecran.
      .retirer_toasts_progression(session, "fast")
      # Cleanup local progress + log files so the next run starts on a
      # blank slate (poll observers will treat NULL as "no run").
      fast_run_start(NULL); fast_run_msg(NULL)   # stoppe le chrono
      .cleanup_progress_file(ingest_progress_path())
      ingest_progress_path(NULL)
      .cleanup_progress_file(ingest_log_path())
      ingest_log_path(NULL)
      ingest_log_offset(0L)
      invisible(actif)
    }

    shiny::observeEvent(input$run_cancel, {
      .reset_fast_run()
      shiny::showNotification(
        i18n_r()$t("monitoring_run_cancel_done"),
        id       = session$ns("run_cancel_info"),
        type     = "default",
        duration = 6
      )
      # Un arret est un arret : on coupe aussi la chaine de calcul.
      app_state$cancel_computation <- Sys.time()
    })

    # ------------------------------------------------------------------
    # Signal d'arret partage
    # ------------------------------------------------------------------
    # `app_state$cancel_computation` est LE signal d'arret de l'app. Il est
    # pose par " Arreter les calculs " (Tableau des actions, via
    # mod_progress) et par les trois boutons d'annulation ci-dessus.
    #
    # Avant le 2026-09-14, mod_home l'observait seul : annuler depuis le
    # Tableau des actions coupait la chaine mais laissait tourner les runs
    # de ce module, dont le bandeau `ingest_progress` que rien ne pouvait
    # plus retirer (`duration = NULL` + `closeButton = FALSE`, recree
    # chaque seconde par l'observer du chrono).
    #
    # Les helpers ne reposent JAMAIS `cancel_computation` - seuls les
    # boutons le font. Sans cette regle, ce simple observer bouclerait.
    shiny::observeEvent(app_state$cancel_computation, {
      actifs <- c(.reset_fast_run(), .reset_fordead_run(),
                  .reset_reconfort_run(), .reset_icd_run())
      # Un run etait vivant : l'ecran le dit, au lieu de se contenter de faire
      # disparaitre ses toasts. Meme id que le toast de mod_home, pour qu'un
      # arret de " Tout calculer " n'en affiche qu'un. Les boutons d'arret ont
      # deja remis leur run a zero : pas de doublon.
      if (any(actifs)) {
        shiny::showNotification(
          i18n_r()$t("computation_cancelled"),
          id = "calcul_arrete", type = "warning", duration = 6)
      }
    }, ignoreInit = TRUE)

    # v0.85.2.9000 - Sequence d'invocation FAST factorisee : toast
    # persistant -> reset des fichiers progress/console -> invoke du
    # worker (avec sentinelle de run ecrite cote worker). Appelee par
    # " Lancer " (observeEvent input$run, apres validation +
    # reamorcage eventuel) ET par " Reprendre " (observeEvent
    # input$ingest_resume, avec les parametres d'un run interrompu lus
    # dans la sentinelle). Le reamorcage cache ([x] reprime) reste cote
    # input$run uniquement (pas de wipe sur une reprise).
    start_fast_ingest <- function(zone_id_int, d_from, d_to) {
      i18n <- i18n_r()
      shiny::showNotification(
        i18n$t("monitoring_ingest_starting"),
        id          = session$ns("ingest_progress"),
        type        = "message",
        duration    = NULL,
        closeButton = FALSE
      )
      .sante_cle_effacer("sante_fast")   # mission 165 : effacee a chaque lancement
      # Amorce le chrono unifie (bas-droite) - le tick 1 s prend le relais.
      fast_run_start(Sys.time())
      fast_run_msg(i18n$t("monitoring_ingest_starting"))
      ppath <- .resolve_progress_path(app_state$current_project,
                                      "ingest_progress.json")
      if (!is.null(ppath) && file.exists(ppath)) {
        tryCatch(unlink(ppath), error = function(e) NULL)
      }
      ingest_progress_path(ppath)

      # Mission 109 : cache de la source de FAST (cree : c'est un lancement).
      cache_dir <- .resolve_s2_cache_dir(app_state$current_project, "fast",
                                         creer = TRUE)

      lpath <- .resolve_progress_path(app_state$current_project,
                                      "ingest_console.log")
      if (!is.null(lpath)) {
        tryCatch(writeLines(character(0), lpath, useBytes = TRUE),
                 error = function(e) NULL)
      }
      ingest_log_path(lpath)
      ingest_log_offset(0L)

      .fast_cancel_flag <- .resolve_progress_path(
        app_state$current_project, "fast_cancel.flag")

      # Mission 099 : le temoin de source du run precedent ne doit pas decrire
      # celui-ci s'il echoue ou s'il est annule.
      for (.src in SOURCE_S2_VALEURS) {
        .source_s2_invalider_temoin_fast(
          .source_s2_dossier_de(app_state$current_project$path, "fast", .src))
      }

      fast_task$invoke(
        zone_id       = zone_id_int,
        start         = d_from,
        end           = d_to,
        # NDVI + NBR + NDMI + NDRE (cf. commentaire historique du
        # premier invoke - bandes cablees en dur).
        bands         = c("NDVI", "NBR", "NDMI", "NDRE"),
        max_cloud     = 20,
        db_url        = .resolve_monitoring_db_url(app_state$current_project),
        progress_path = ppath,
        sentinel_path = .resolve_progress_path(app_state$current_project,
                                               "ingest_run.json"),
        cache_dir     = cache_dir,
        skip_cached   = FALSE,
        log_path      = lpath,
        lang          = app_state$language %||% "fr",
        cancel_path   = .fast_cancel_flag,
        # Nom de projet (a jour) pour l'en-tete ntfy - evite le nom de zone
        # DB perime quand le projet a ete renomme (cf. run_ingestion_async).
        project_name  = app_state$current_project$metadata$name %||%
                        app_state$current_project$name,
        prewarm_alerts         = TRUE,
        prewarm_mask_cache_dir = .fast_alert_cache_dir(
          app_state$current_project$path,
          .source_s2_declaree(
            "fast", project_source_s2(app_state$current_project$metadata))
        ),
        # Mission 109 : la source est toujours passee au coeur (choix du projet,
        # sinon defaut de FAST).
        source_s2 = project_source_s2(app_state$current_project$metadata)
      )
    }

    # Click handler: validate state, build window dates, fire the task.
    # ORCHESTRATION - corps extrait : bouton de l'onglet ET lancement
    # enchaine (`mod_pipeline`) empruntent le meme chemin, gardes comprises.
    # `zone_id` : le lancement enchaine l'impose. `la liste de l onglet` est alimente
    # par `updateSelectInput()`, qui ne remonte au serveur qu'apres un
    # aller-retour CLIENT - il est encore vide juste apres l'etape de creation
    # des zones. NULL = on lit le menu, comportement inchange pour le bouton.
    .lancer_fast <- function(zone_id = NULL) {
      i18n <- i18n_r()
      if (.lancement_bloque_migration()) return()
      # New manual launch: discard any prior force-unlock so the
      # button correctly greys out for the new worker.
      force_unlock_quick(FALSE)
      # v0.70.4 - Reset le flag idempotence : le prochain
      # `fast_task$result()` doit etre traite (toast success /
      # error emis).
      fast_result_consumed(FALSE)
      # Cross-lock: refuse to start FAST while a FORDEAD run is in
      # flight (shared Sentinel-2 cache - cf. the run-button observer).
      # An abandoned FORDEAD run (cancel button -> force-unlock) does
      # not block.
      if (identical(fordead_task$status(), "running") &&
          !isTRUE(force_unlock_health())) {
        shiny::showNotification(i18n$t("monitoring_busy_fordead"),
                                type = "warning", duration = 6)
        return()
      }
      if (identical(fast_task$status(), "running")) {
        shiny::showNotification(i18n$t("monitoring_ingest_starting"),
                                type = "message", duration = 4)
        return()
      }
      # v0.52.0 - Purge un eventuel cancel_path residuel d'un run
      # precedent (sinon, le worker abandonne des la 1re tuile !).
      # APRES le controle " en cours " : purger avant revoquait
      # l'annulation d'un run encore vivant.
      .fast_cancel_flag <- .resolve_progress_path(
        app_state$current_project, "fast_cancel.flag")
      if (!is.null(.fast_cancel_flag) && file.exists(.fast_cancel_flag)) {
        tryCatch(unlink(.fast_cancel_flag, force = TRUE),
                 error = function(e) NULL)
      }
      if (is.null(zone_id) && !isTRUE(nzchar(input$zone_fast))) {
        shiny::showNotification(i18n$t("monitoring_validate_zone"),
                                type = "warning", duration = 4)
        return()
      }
      # v0.61.0 - `bands` est desormais cable en dur (NDVI + NBR
      # systematiquement) lors du `fast_task$invoke()` plus bas.
      # La validation `length(input$bands) == 0L` est retiree.
      dr <- input$date_range
      if (is.null(dr) || length(dr) != 2L || any(is.na(dr))) {
        shiny::showNotification(i18n$t("monitoring_validate_dates"),
                                type = "warning", duration = 4)
        return()
      }

      # Reamorcage cache optionnel ([x] reprime_cache) - RESTREINT a la
      # fenetre FAST [dr[1], dr[2]] ; les scenes hors fenetre (periode
      # d'apprentissage FORDEAD, cache S2 partage) sont preservees.
      # Doit preceder l'invocation. v0.30.1 : skip_cached reste FALSE
      # dans tous les cas (INSERTs idempotents) - seule la branche wipe
      # differe. v0.85.2.9000 : la sequence toast -> invoke a ete
      # factorisee dans `start_fast_ingest()` (reutilisee par Reprendre).
      if (isTRUE(input$reprime_cache)) {
        cache_dir <- .resolve_s2_cache_dir(app_state$current_project)
        if (!is.null(cache_dir) && dir.exists(cache_dir)) {
          d_from <- suppressWarnings(as.Date(dr[1]))
          d_to   <- suppressWarnings(as.Date(dr[2]))
          scene_dirs <- list.dirs(cache_dir, recursive = FALSE,
                                  full.names = TRUE)
          if (length(scene_dirs) && !is.na(d_from) && !is.na(d_to)) {
            in_window <- vapply(scene_dirs, function(d) {
              sd <- .s2_scene_date_from_id(basename(d))
              !is.na(sd) && sd >= d_from && sd <= d_to
            }, logical(1))
            victims <- scene_dirs[in_window]
            if (length(victims)) {
              tryCatch(
                unlink(victims, recursive = TRUE, force = TRUE),
                error = function(e) NULL
              )
            }
            cli::cli_alert_info(
              "Cache S2 r\u00e9amorc\u00e9 sur la fen\u00eatre FAST [{d_from} \u2014 {d_to}] : {length(victims)} sc\u00e8ne(s) supprim\u00e9e(s), {length(scene_dirs) - length(victims)} conserv\u00e9e(s) hors fen\u00eatre (FORDEAD pr\u00e9serv\u00e9)."
            )
          }
        }
      }

      start_fast_ingest(as.integer(zone_id %||% fast_run_zone_id()),
                        as.Date(dr[1]), as.Date(dr[2]))
      invisible(TRUE)
    }

    shiny::observeEvent(input$run, .lancer_fast())

    # --- Lancement enchaine : etape " sante_fast " ---
    shiny::observeEvent(app_state$pipeline_request, {
      req <- app_state$pipeline_request
      if (!pipeline_targets(req, "sante_fast")) return()
      i18n <- i18n_r()
      if (is.null(app_state$current_project)) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_no_project"))
        return()
      }
      # `fordead_zone_id()` (zones lues EN BASE) et non `la liste de zones` : ce
      # selectInput est alimente par `updateSelectInput()`, qui ne remonte au
      # serveur qu'apres un aller-retour CLIENT. Juste apres l'etape de
      # creation des zones, il est encore vide - les trois moteurs se sautaient
      # donc sur " Aucune zone de suivi enregistree " alors que les quatre
      # zones venaient d'etre creees en base (constate sur Couchey, run du
      # 2026-08-29). Troisieme occurrence du meme piege dans cette chaine.
      zid_pipeline <- suppressWarnings(as.integer(fordead_zone_id()))
      if (is.na(zid_pipeline)) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_no_zone"))
        return()
      }
      if (identical(fast_task$status(), "running")) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_busy"))
        return()
      }
      # Mission 165 : etape a jour si memes zone, fenetre effective (fin bornee
      # par la derniere scene S2), source et calibrages que le dernier succes.
      dr_cle <- input$date_range
      if (length(dr_cle) == 2L) {
        fen <- .sante_fenetre(dr_cle[1], dr_cle[2])
        proj_cle <- app_state$current_project
        if (.sante_sauter(
          req, "sante_fast",
          .cle_etape_sante_fast(fen$aoi, zid_pipeline, fen$periode, fen$derniere,
                                project_source_s2(proj_cle$metadata),
                                fast_params_r()),
          isTRUE(file.exists(.resolve_progress_path(proj_cle, "ingest_run.json"))))) {
          return()
        }
      }
      sante_fast_pipeline_req(req)
      if (!isTRUE(.lancer_fast(zone_id = zid_pipeline))) {
        sante_fast_pipeline_req(NULL)
        cles_sante_run[["sante_fast"]] <- NULL
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_not_started"))
      }
    })

    # v0.85.2.9000 - " Reprendre " une ingestion interrompue detectee au
    # relancement. Lit la sentinelle disque (zone + periode du run mort),
    # re-invoque le worker via `start_fast_ingest()` ; `skip_cached`
    # cote coeur saute les tuiles deja telechargees -> reprise effective.
    shiny::observeEvent(input$ingest_resume, {
      i18n <- i18n_r()
      if (.lancement_bloque_migration()) return()
      if (identical(fast_task$status(), "running")) return()
      sp <- .resolve_progress_path(app_state$current_project,
                                   "ingest_run.json")
      sentinel <- .read_ingest_sentinel(sp)
      zid    <- suppressWarnings(as.integer(sentinel$zone_id %||% NA))
      d_from <- suppressWarnings(as.Date(as.character(sentinel$date_from %||% NA)))
      d_to   <- suppressWarnings(as.Date(as.character(sentinel$date_to   %||% NA)))
      if (is.na(zid) || is.na(d_from) || is.na(d_to)) {
        shiny::showNotification(i18n$t("monitoring_resume_no_state"),
                                type = "warning", duration = 5)
        return()
      }
      # Cross-lock FORDEAD (cache S2 partage) - symetrique input$run.
      if (identical(fordead_task$status(), "running") &&
          !isTRUE(force_unlock_health())) {
        shiny::showNotification(i18n$t("monitoring_busy_fordead"),
                                type = "warning", duration = 6)
        return()
      }
      force_unlock_quick(FALSE)
      fast_result_consumed(FALSE)
      # Purge un cancel-flag residuel (sinon abandon des la 1re tuile).
      cf <- .resolve_progress_path(app_state$current_project,
                                   "fast_cancel.flag")
      if (!is.null(cf) && file.exists(cf)) {
        tryCatch(unlink(cf, force = TRUE), error = function(e) NULL)
      }
      ingest_detected(list(state = "session_running"))
      start_fast_ingest(zid, d_from, d_to)
    })

    # v0.85.2.9000 - Detection periodique de l'etat d'ingestion a partir
    # de la sentinelle disque. Rafraichi toutes les 5 s (pour basculer
    # " en cours " -> " interrompue " des que le worker cesse d'ecrire) et
    # a chaque changement de projet. Quand CETTE session pilote le run
    # (`fast_task$status() == "running"`), le toast/poll gerent deja
    # l'affichage -> etat `session_running`, pas de bandeau.
    ingest_detect_tick <- shiny::reactiveTimer(5000L, session)
    shiny::observe({
      ingest_detect_tick()
      if (identical(fast_task$status(), "running")) {
        ingest_detected(list(state = "session_running"))
        return()
      }
      ingest_detected(.detect_ingest_state(app_state$current_project))
    })

    # Bandeau " ingestion en cours / interrompue " + bouton Reprendre.
    output$ingest_resume_banner <- shiny::renderUI({
      i18n <- i18n_r()
      st <- ingest_detected()
      state <- as.character(st$state %||% "none")
      if (state == "running") {
        tiles <- ""
        if (length(st$tile_tot) == 1L && !is.na(st$tile_tot) &&
            st$tile_tot > 0L && !is.na(st$tile_cur)) {
          tiles <- sprintf(" (%d/%d)", as.integer(st$tile_cur),
                           as.integer(st$tile_tot))
        }
        return(htmltools::div(
          class = "alert alert-info d-flex align-items-center gap-2 py-2 px-2 mt-2 small mb-0",
          bsicons::bs_icon("gear-fill", class = "flex-shrink-0"),
          htmltools::tags$span(
            sprintf(i18n$t("monitoring_ingest_running_banner"), tiles)
          )
        ))
      }
      if (state == "interrupted") {
        tiles <- ""
        if (length(st$tile_tot) == 1L && !is.na(st$tile_tot) &&
            st$tile_tot > 0L && !is.na(st$tile_cur)) {
          tiles <- sprintf(" (%d/%d)", as.integer(st$tile_cur),
                           as.integer(st$tile_tot))
        }
        return(htmltools::div(
          class = "alert alert-warning py-2 px-2 mt-2 small mb-0",
          htmltools::div(
            class = "d-flex align-items-center gap-2 mb-2",
            bsicons::bs_icon("exclamation-triangle-fill",
                             class = "flex-shrink-0"),
            htmltools::tags$span(
              sprintf(i18n$t("monitoring_ingest_interrupted_banner"), tiles)
            )
          ),
          shiny::actionButton(
            session$ns("ingest_resume"),
            i18n$t("monitoring_ingest_resume_btn"),
            icon  = bsicons::bs_icon("arrow-clockwise"),
            class = "btn-warning btn-sm w-100"
          )
        ))
      }
      NULL
    })

    # Result handler: re-runs whenever the task transitions to a
    # terminal state. While "running", task$result() throws
    # shiny.silent.error which we re-raise to keep the observer paused.
    shiny::observe({
      i18n <- i18n_r()
      result <- tryCatch(
        fast_task$result(),
        error = function(e) {
          if (inherits(e, "shiny.silent.error")) stop(e)
          # v0.70.4 - Garde idempotence (cf. fast_result_consumed)
          # appliquee AUSSI au branchement erreur : sans elle, un
          # re-fire de l'observer post-erreur re-emet le toast
          # `ingest_error`.
          if (isTRUE(shiny::isolate(fast_result_consumed()))) {
            return(NULL)
          }
          fast_result_consumed(TRUE)
          shiny::removeNotification(session$ns("ingest_progress"))
          fast_run_start(NULL); fast_run_msg(NULL)   # stoppe le chrono
          # Echec : on ARCHIVE la trace au lieu de l'effacer (cf. le
          # commentaire de `.cleanup_progress_file`).
          .cleanup_progress_file(ingest_progress_path(), archive = TRUE)
          ingest_progress_path(NULL)
          .cleanup_progress_file(ingest_log_path(), archive = TRUE)
          ingest_log_path(NULL)
          ingest_log_offset(0L)
          shiny::showNotification(
            sprintf("%s : %s", i18n$t("monitoring_ingest_error"),
                    .source_s2_message_erreur(e, i18n) %||% e$message),
            id       = session$ns("ingest_error"),
            type     = "error", duration = 8
          )
          NULL
        }
      )
      if (!is.null(result)) {
        # v0.70.4 - Garde idempotence : `fast_task$result()` peut
        # refire plusieurs fois pour le MEME result (cascade
        # reactive, transition status, etc.). Sans cette garde, le
        # toast `monitoring_ingest_success` (duration = 6 s) etait
        # re-emis plusieurs fois -> clignotement visible cote UX.
        # Le flag est reset a FALSE dans observeEvent(input$run).
        if (isTRUE(shiny::isolate(fast_result_consumed()))) {
          return()
        }
        fast_result_consumed(TRUE)
        shiny::removeNotification(session$ns("ingest_progress"))
        fast_run_start(NULL); fast_run_msg(NULL)   # stoppe le chrono
        .cleanup_progress_file(ingest_progress_path())
        ingest_progress_path(NULL)
        .cleanup_progress_file(ingest_log_path())
        ingest_log_path(NULL)
        ingest_log_offset(0L)
        if (identical(result$status, "cancelled") ||
            identical(result$summary$status, "cancelled")) {
          # Annule : resultat sans erreur, affiche jusqu'ici comme un succes.
          shiny::showNotification(i18n$t("monitoring_fast_annule"),
                                  id = session$ns("ingest_success"),
                                  type = "warning", duration = 8)
          return()
        }
        # Mission 099 : source effective du run (temoin pour la carte) et
        # notifications lisibles du repli / du resultat indicatif.
        # Mission 109 : le temoin va dans le dossier de la source EFFECTIVE du run
        # (apres un repli, celle que le coeur dit), pas forcement la declaree.
        .fast_proj <- shiny::isolate(app_state$current_project)
        .fast_src <- .source_s2_normaliser(result$summary$source_s2) %||%
          .source_s2_declaree("fast", project_source_s2(.fast_proj$metadata))
        .source_s2_ecrire_temoin_fast(
          .source_s2_dossier_de(.fast_proj$path, "fast", .fast_src),
          result$summary, project_source_s2(.fast_proj$metadata))
        .source_s2_notifier_projet("fast", shiny::isolate(app_state$current_project),
                                   NULL, i18n)
        n_scenes <- as.integer(result$summary$n_scenes %||% 0L)
        # v0.53.1 - `n_obs_inserted` toujours 0 depuis nemeton@v0.58.0
        # (drop obs_pixel insertion). Plus consomme dans le toast.
        warns    <- result$warnings %||% character(0)
        if (n_scenes == 0L) {
          # 0 scenes peut signifier soit "vraiment rien dans la periode"
          # soit "STAC en panne" (HTTP 504, timeout reseau...). On
          # surface les warnings captures (resumes pour rester
          # lisibles - cf. .summarize_backend_warnings) pour que
          # l'utilisateur sache si c'est une vraie absence ou un echec
          # backend. `id` explicite pour qu'un re-clic remplace le
          # toast au lieu de l'empiler.
          detail <- if (length(warns) > 0L) {
            paste(.summarize_backend_warnings(warns), collapse = " ; ")
          } else {
            i18n$t("monitoring_ingest_zero_default")
          }
          shiny::showNotification(
            sprintf(i18n$t("monitoring_ingest_zero_fmt"), detail),
            id       = session$ns("ingest_zero"),
            type     = "warning", duration = 12
          )
        } else {
          shiny::showNotification(
            sprintf(i18n$t("monitoring_ingest_success"), n_scenes),
            id       = session$ns("ingest_success"),
            type     = "message", duration = 6
          )
          # Si malgre le succes on a recolte des warnings non bloquants,
          # on les montre en plus dans un toast secondaire (id distinct
          # pour cohabiter avec le toast success). Les warnings sont
          # nettoyes (URLs pre-signees Azure / STAC strippees, cap a
          # ~200 chars par entree) pour eviter le mur de texte du SAS
          # token quand un crop echoue en HTTP 403/404.
          if (length(warns) > 0L) {
            shiny::showNotification(
              sprintf(i18n$t("monitoring_ingest_warns_fmt"),
                      paste(.summarize_backend_warnings(warns),
                            collapse = " ; ")),
              id       = session$ns("ingest_warns"),
              type     = "warning", duration = 10
            )
          }
        }
        zones_refresh(zones_refresh() + 1L)  # force re-fetch in case
                                             # the ingestion changed state
        # v0.52.16 - bump `obs_refresh` retire : `obs_pixel_data()`
        # n'existe plus, plus rien a invalider. `fast_reload` ci-dessous
        # suffit pour signaler aux modules raster (Alertes FAST + Carte
        # FAST) qu'ils doivent re-scanner le cache COG.
        # v0.42.0 - propagate to Alertes FAST + Carte FAST so they pick
        # up the new DB rows / new cache files. Before this bump, the
        # toast "ingestion success" would show but those two tabs
        # remained frozen on their pre-ingest empty state until the
        # user touched a slider - cf. bug report 2026-05-23 sur villards.
        fast_reload(fast_reload() + 1L)
      }
    })

    # ----- Async FORDEAD diagnosis (E6.c.5 - health mode) -----------

    fordead_task <- run_fordead_async()

    # v0.36.5 - snapshot du dernier resultat FORDEAD resolu. Permet
    # a l'onglet " Alertes FORDEAD " d'afficher une card " Zone saine "
    # avec la duree du run quand le diagnostic se termine avec 0
    # alertes inserees (reponse a un cas reel reporte : run reussi en
    # 142 s, n_alerts_inserted = 0, mais l'UI restait muette). NULL
    # tant qu'aucun diagnostic n'a abouti dans la session.
    fordead_last_result <- shiny::reactiveVal(NULL)

    # Same per-task progress plumbing as ingestion. FORDEAD emits phase
    # events (training / forest mask / dieback / export) - the toast
    # surfaces whichever phase the worker is currently on.
    fordead_progress_path <- shiny::reactiveVal(NULL)
    # Chrono unifie FORDEAD (cf. R/utils_notif.R) - memes semantiques que
    # `fast_run_start`/`fast_run_msg`. Un run FORDEAD reste souvent plusieurs
    # minutes sur une phase reticulate : le tick 1 s garde le " - MM:SS " vivant.
    fordead_run_start <- shiny::reactiveVal(NULL)
    fordead_run_msg   <- shiny::reactiveVal(NULL)

    fordead_progress <- shiny::reactivePoll(
      intervalMillis = 500L, session,
      checkFunc = function() {
        p <- fordead_progress_path()
        if (is.null(p) || !file.exists(p)) return("0")
        as.character(file.info(p)$mtime)
      },
      valueFunc = function() {
        p <- fordead_progress_path()
        if (is.null(p) || !file.exists(p)) return(NULL)
        tryCatch(
          jsonlite::read_json(p, simplifyVector = TRUE),
          error = function(e) NULL
        )
      }
    )

    # FORDEAD progress dispatcher (v0.32.0). The coeur emits structured
    # events via progress_callback; we route each `ev$current` value
    # to its own toast strategy. Toasts position themselves in
    # bottom-right via the .shiny-notification-panel CSS override
    # in inst/app/www/css/custom.css (no per-call positioning API in
    # Shiny).
    #
    # Event -> behavior:
    #   fordead:start       silent (button state is enough signal)
    #   fordead:phase       persistent spinner toast
    #                       "Phase {n}/{total} - {label}"
    #   fordead:phase_done  brief check toast "[ok] {label}" (1.5 s)
    #   fordead:complete    8 s success toast with alert count + duration
    #   fordead:error       persistent error toast (user closes)
    #
    # Phase labels are looked up via i18n with humanized fallback -
    # see `.fordead_phase_label` - so a new phase name added in a
    # future nemeton release auto-shows as a Title-Cased version of
    # its raw key (no app release strictly required to consume it,
    # though we should add proper i18n strings in the next patch).
    #
    # The legacy status-based branch is kept as a safety net for
    # any pre-v0.22.5 nemeton that might still be in someone's env.
    shiny::observe({
      ev <- fordead_progress()
      if (is.null(ev)) return()
      .fordead_handle_progress_event(ev, session, i18n_r(),
                                     start = fordead_run_start(),
                                     on_msg = fordead_run_msg)
    })

    # Chrono qui defile (FORDEAD) : cf. l'observe FAST equivalent. Une phase
    # reticulate (fit harmonique) peut durer plusieurs minutes sans event ;
    # le tick 1 s garde le " - MM:SS " vivant. Le handler remet `on_msg` a
    # NULL sur complete/error pour empecher la notif de " ressusciter " ici.
    shiny::observe({
      st  <- fordead_run_start()
      msg <- fordead_run_msg()
      if (is.null(st) || is.null(msg)) return()
      shiny::invalidateLater(1000)
      shiny::showNotification(
        .monitoring_spinning_msg(msg, st),
        id          = session$ns("fordead_progress"),
        type        = "message",
        duration    = NULL,
        closeButton = FALSE
      )
    })

    # User-side override that force-unlocks the run_health button -
    # same purpose as force_unlock_quick (cf. above). FORDEAD runs can
    # take 10-30 minutes and have no built-in cancellation, so a stuck
    # phase (network outage on STAC, reticulate Python OOM, etc.)
    # would otherwise block the user from relaunching.
    force_unlock_health <- shiny::reactiveVal(FALSE)

    # Button state for run_health: same logic as `run` - grey out
    # during an active FORDEAD run (long task) AND no user override,
    # preconditions are validated in the click observer for explicit
    # toast feedback.
    #
    # Cross-lock (v0.39.2): also greyed while a FAST ingestion is in
    # flight (shared Sentinel-2 cache - cf. the run-button observer).
    # Respects FAST's force-unlock symmetrically.
    shiny::observe({
      fordead_running <- identical(fordead_task$status(), "running") &&
                         !isTRUE(force_unlock_health())
      fast_running    <- identical(fast_task$status(), "running") &&
                         !isTRUE(force_unlock_quick())
      shiny::updateActionButton(session, "run_health",
                                disabled = fordead_running || fast_running)
    })

    output$run_health_cancel_panel <- shiny::renderUI({
      ns <- session$ns
      i18n <- i18n_r()
      if (!identical(fordead_task$status(), "running")) return(NULL)
      if (isTRUE(force_unlock_health())) return(NULL)
      shiny::actionButton(
        ns("run_health_cancel"),
        i18n$t("monitoring_run_cancel_btn"),
        icon  = bsicons::bs_icon("x-circle"),
        class = "btn-outline-secondary btn-sm w-100 mt-1"
      )
    })

    # --- Moteurs plafonnes : arret dur et verrou (mission 075) -----------------
    # Tue les moteurs `moteurs` encore vivants du projet courant (marqueur de run
    # du coeur) ; rend ceux qui ont ete arretes. N'ecrit pas le drapeau
    # cooperatif : c'est le role de chaque `.reset_*_run()`.
    .arreter_moteur_dur <- function(moteurs) {
      tryCatch(
        .moteurs_sante_arreter(app_state$current_project$path, moteurs),
        error = function(e) character(0))
    }

    # Un moteur du meme type vit encore sur le projet : pas de second lancement.
    # Message clair, avec l'option de l'arreter (lien -> observer plus bas).
    .moteur_deja_vivant <- function(moteur) {
      if (is.null(.moteur_sante_vivant(app_state$current_project$path, moteur)))
        return(FALSE)
      i18n <- i18n_r()
      shiny::showNotification(
        shiny::tagList(
          i18n$t(paste0("monitoring_", moteur, "_verrou")),
          shiny::tags$br(),
          shiny::actionLink(session$ns(paste0("arreter_moteur_", moteur)),
                            i18n$t("monitoring_moteur_arreter"))),
        id = session$ns(paste0("moteur_vivant_", moteur)),
        type = "warning", duration = 15)
      TRUE
    }

    lapply(.moteurs_sante_plafonnes, function(moteur) {
      shiny::observeEvent(input[[paste0("arreter_moteur_", moteur)]], {
        if (length(.arreter_moteur_dur(moteur))) {
          shiny::removeNotification(session$ns(paste0("moteur_vivant_", moteur)))
          shiny::showNotification(
            i18n_r()$t("monitoring_moteur_arrete"),
            id = session$ns(paste0("moteur_arrete_", moteur)),
            type = "default", duration = 6)
        }
      }, ignoreInit = TRUE)
    })

    # Arret d'un run FORDEAD. Extrait en helper : appele par le bouton
    # de l'onglet ET par le signal d'arret partage (cf. plus bas).
    .reset_fordead_run <- function() {
      i18n <- i18n_r()
      # v0.52.0 - Vrai cancel cooperatif. Symetrique au FAST :
      # ecrit le flag AVANT le force-unlock UI. Le worker FORDEAD
      # poll ce fichier entre phases reticulate (nemeton@v0.53.0+) et
      # sort proprement au prochain checkpoint.
      cancel_path <- .resolve_progress_path(
        app_state$current_project, "fordead_cancel.flag")
      if (!is.null(cancel_path)) {
        tryCatch(file.create(cancel_path),
                 error = function(e) NULL)
      }
      # Arret DUR (mission 075), comme RECONFORT : tuer l'enfant plafonne.
      if (length(.arreter_moteur_dur("fordead"))) fordead_result_consumed(TRUE)
      actif <- !is.null(shiny::isolate(fordead_run_start()))
      force_unlock_health(TRUE)
      .retirer_toasts_progression(session, "fordead")
      fordead_run_start(NULL); fordead_run_msg(NULL)   # stoppe le chrono
      .cleanup_progress_file(fordead_progress_path())
      fordead_progress_path(NULL)
      invisible(actif)
    }

    shiny::observeEvent(input$run_health_cancel, {
      .reset_fordead_run()
      shiny::showNotification(
        i18n_r()$t("monitoring_run_cancel_done"),
        id       = session$ns("run_health_cancel_info"),
        type     = "default",
        duration = 6
      )
      # Un arret est un arret : on coupe aussi la chaine de calcul.
      app_state$cancel_computation <- Sys.time()
    })

    # Helper - kicks off the FORDEAD task with the current sidebar
    # values. Called both from the direct-click path (validity OK) and
    # from the modal "force anyway" path (G3 garde-fou).
    #
    # v0.33.0 migration: nemeton@v0.24.0 derives the AOI from
    # (con, zone_id) internally - no need to fabricate `aoi` here
    # or open a throwaway DB connection. The worker now takes
    # cache_dir so its new phase-0 `ingest` can fetch missing bands
    # (B02 / B05 / B8A / B11) on top of what FAST already cached
    # (B04 / B12). zone_id presence is validated up front; the
    # actual existence check happens core-side.
    # `zone_id` ne sert qu'a NEUTRALISER le pre-check sur le menu : la zone
    # reellement utilisee est resolue plus bas par `fordead_zone_id()` (lecture
    # en base). Le lancement enchaine passe donc la zone qu'il a resolue, et le
    # pre-check - qui interroge un `input` pas encore remonte du client - ne
    # bloque plus.
    .invoke_fordead <- function(zone_id = NULL) {
      i18n <- i18n_r()
      if (.lancement_bloque_migration()) return(invisible(FALSE))
      # Meme garde que RECONFORT : la confirmation G3 appelle cette fonction
      # directement, sans passer par le controle de `.lancer_fordead()`.
      if (identical(fordead_task$status(), "running")) {
        shiny::showNotification(i18n$t("monitoring_run_precedent_actif"),
                                type = "warning", duration = 8)
        return(invisible(FALSE))
      }
      # Un enfant plafonne du meme type vit encore (marqueur de run du coeur) :
      # le relancer ferait deux moteurs sur le meme dossier de travail.
      if (.moteur_deja_vivant("fordead")) return(invisible(FALSE))
      if (is.null(zone_id) && !isTRUE(nzchar(input$zone_fordead))) {
        shiny::showNotification(i18n$t("monitoring_validate_zone"),
                                type = "warning", duration = 4)
        return(invisible(FALSE))
      }
      # Phase A (D2) - le run cible la zone `_tot` (union des UGFs),
      # jamais la strate selectionnee. Si le projet n'a pas de zone
      # `_tot`, on garde le garde-fou " validez d'abord une zone ".
      id_tot <- fordead_zone_id()
      if (length(id_tot) != 1L || is.na(id_tot)) {
        shiny::showNotification(i18n$t("monitoring_validate_zone"),
                                type = "warning", duration = 4)
        return(invisible(FALSE))
      }
      shiny::showNotification(
        i18n$t("monitoring_health_starting"),
        id          = session$ns("fordead_progress"),
        type        = "message",
        duration    = NULL,
        closeButton = FALSE
      )
      # Amorce le chrono unifie (bas-droite) - le tick 1 s prend le relais.
      fordead_run_start(Sys.time())
      fordead_run_msg(i18n$t("monitoring_health_starting"))
      ppath <- .resolve_progress_path(app_state$current_project,
                                      "fordead_progress.json")
      if (!is.null(ppath) && file.exists(ppath)) {
        tryCatch(unlink(ppath), error = function(e) NULL)
      }
      fordead_progress_path(ppath)

      # v0.52.0 - Purge un eventuel cancel_path residuel avant un
      # nouveau lancement (sinon le worker abandonne des l'entree).
      .fordead_cancel_flag <- .resolve_progress_path(
        app_state$current_project, "fordead_cancel.flag")
      if (!is.null(.fordead_cancel_flag) &&
          file.exists(.fordead_cancel_flag)) {
        tryCatch(unlink(.fordead_cancel_flag, force = TRUE),
                 error = function(e) NULL)
      }

      .sante_cle_effacer("sante_fordead")   # mission 165 : effacee a chaque lancement
      fordead_task$invoke(
        dates_training    = as.character(input$dates_training),
        dates_monitoring  = as.character(input$dates_observation),
        threshold_anomaly = as.numeric(fordead_params_r()$threshold_anomaly),
        # v0.90.x - FORDEAD ne modelise que le CRSWIR (NDVI/NDWI non
        # calcules). L'indice n'est plus un input run mais un affichage.
        vegetation_index  = "CRSWIR",
        # Phase A (D2) - zone `_tot`, pas la strate selectionnee.
        zone_id           = id_tot,
        cache_dir         = .resolve_s2_cache_dir(app_state$current_project,
                                                  "fordead", creer = TRUE),
        db_url            = .resolve_monitoring_db_url(app_state$current_project),
        progress_path     = ppath,
        # v0.71.1 - Force l'output FORDEAD dans le cache projet
        # (sortait par defaut dans /tmp via tempfile("fordead_")).
        # `keep_output = TRUE` pour preserver les outputs (training,
        # masks bruts) - inspectables. Le dossier est per-zone et
        # ecrase a chaque relance, taille bornee.
        output_dir        = .resolve_fordead_output_dir(
                              app_state$current_project, id_tot),
        keep_output       = TRUE,
        # Forwarded so the worker builds its ntfy push messages in the
        # user's language (the worker has no access to app_state).
        lang              = app_state$language %||% "fr",
        # Nom de projet (a jour) pour l'en-tete ntfy - cf. FAST.
        project_name      = app_state$current_project$metadata$name %||%
                            app_state$current_project$name,
        # v0.52.0 - cancel cooperatif (polled entre phases reticulate
        # par nemeton@v0.53.0+).
        cancel_path       = .fordead_cancel_flag,
        # Arret dur de l'enfant plafonne (mission 075).
        marker_path       = .moteur_sante_marker_path(
                              app_state$current_project$path, "fordead",
                              .source_s2_declaree(
                                "fordead",
                                project_source_s2(app_state$current_project$metadata)),
                              creer = TRUE),
        source_s2         = project_source_s2(app_state$current_project$metadata)
      )
      .persist_monitoring_metadata()
      invisible(TRUE)
    }

    # Persist sidebar state in the project metadata.json so a reopen
    # restores the user's last FORDEAD configuration. Best-effort -
    # silent no-op if the project has no on-disk path or metadata.
    .persist_monitoring_metadata <- function() {
      project_id <- app_state$current_project$id
      if (is.null(project_id)) return(invisible(FALSE))
      v <- validity()
      tryCatch(
        update_project_metadata(project_id, list(
          monitoring_mode               = input$mode,
          monitoring_vegetation_index   = "CRSWIR",
          monitoring_dates_training     = as.character(input$dates_training),
          monitoring_dates_observation  = as.character(input$dates_observation),
          monitoring_validity_geo_pct   = v$geo_intersection_pct %||% NA_real_,
          monitoring_validity_species_pct = v$species_resineux_pct %||% NA_real_
        )),
        error = function(e) {
          cli::cli_warn("Could not persist monitoring metadata: {conditionMessage(e)}")
          invisible(FALSE)
        }
      )
    }

    # Click handler with G3 garde-fou: when the zone is out of validity
    # domain (geographic OR species), pop a confirmation modal before
    # invoking. The user can still proceed but knows the calibration
    # warranty doesn't apply.
    # ORCHESTRATION - corps extrait (meme motif que FAST).
    # `zone_id` : le lancement enchaine l'impose. `la liste de l onglet` est alimente
    # par `updateSelectInput()`, qui ne remonte au serveur qu'apres un
    # aller-retour CLIENT - il est encore vide juste apres l'etape de creation
    # des zones. NULL = on lit le menu, comportement inchange pour le bouton.
    .lancer_fordead <- function(zone_id = NULL) {
      i18n <- i18n_r()
      if (.lancement_bloque_migration()) return()
      # New manual launch: discard any prior force-unlock so the
      # button correctly greys out for the new worker.
      force_unlock_health(FALSE)
      sante_fordead_hors_calib(FALSE)
      # v0.71.1 - Reset le flag idempotence (parite FAST v0.70.4).
      # Le prochain `fordead_task$result()` doit etre traite (toast
      # success / error emis).
      fordead_result_consumed(FALSE)
      # Cross-lock: refuse to start FORDEAD while a FAST ingestion is
      # in flight (shared Sentinel-2 cache - cf. the run_health button
      # observer). An abandoned FAST run does not block.
      if (identical(fast_task$status(), "running") &&
          !isTRUE(force_unlock_quick())) {
        shiny::showNotification(i18n$t("monitoring_busy_fast"),
                                type = "warning", duration = 6)
        return()
      }
      if (identical(fordead_task$status(), "running")) {
        shiny::showNotification(i18n$t("monitoring_health_starting"),
                                type = "message", duration = 4)
        return()
      }
      if (is.null(zone_id) && !isTRUE(nzchar(input$zone_fordead))) {
        shiny::showNotification(i18n$t("monitoring_validate_zone"),
                                type = "warning", duration = 4)
        return()
      }
      dr <- input$dates_observation
      if (is.null(dr) || length(dr) != 2L || any(is.na(dr))) {
        shiny::showNotification(i18n$t("monitoring_validate_dates"),
                                type = "warning", duration = 4)
        return()
      }
      dt <- input$dates_training
      if (is.null(dt) || length(dt) != 2L || any(is.na(dt))) {
        shiny::showNotification(i18n$t("monitoring_validate_dates"),
                                type = "warning", duration = 4)
        return()
      }

      v <- .validity_for(zone_id %||% input$zone_fordead)
      if (!is.null(zone_id) && !is.null(v)) {
        # Chaine (zone imposee) : pas de modale a valider en l'absence de
        # l'utilisateur. Meme regle que R5 : seule une part de resineux
        # insuffisante saute l'etape ; hors zone de calibration, FORDEAD
        # tourne et le rapport l'avertit (classes extrapolees).
        if (isFALSE(v$species_valid)) return("resineux_insuffisants")
        # Geographie fausse OU indeterminable (NA) : prudence, on avertit.
        if (!isTRUE(v$geo_valid)) sante_fordead_hors_calib(TRUE)
      } else if (!is.null(v) && isFALSE(v$overall_valid)) {
        shiny::showModal(shiny::modalDialog(
          title = i18n$t("monitoring_confirm_invalid_title"),
          i18n$t("monitoring_confirm_invalid_body"),
          easyClose = FALSE,
          footer = htmltools::tagList(
            shiny::modalButton(i18n$t("monitoring_confirm_no")),
            shiny::actionButton(session$ns("confirm_invalid_run"),
                                i18n$t("monitoring_confirm_yes"),
                                class = "btn-warning")
          )
        ))
        return()
      }
      .invoke_fordead(zone_id = zone_id)
      invisible(TRUE)
    }

    shiny::observeEvent(input$run_health, .lancer_fordead())

    # --- Lancement enchaine : etape " sante_fordead " ---
    shiny::observeEvent(app_state$pipeline_request, {
      req <- app_state$pipeline_request
      if (!pipeline_targets(req, "sante_fordead")) return()
      i18n <- i18n_r()
      if (is.null(app_state$current_project)) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_no_project"))
        return()
      }
      # `fordead_zone_id()` (zones lues EN BASE) et non `la liste de zones` : ce
      # selectInput est alimente par `updateSelectInput()`, qui ne remonte au
      # serveur qu'apres un aller-retour CLIENT. Juste apres l'etape de
      # creation des zones, il est encore vide - les trois moteurs se sautaient
      # donc sur " Aucune zone de suivi enregistree " alors que les quatre
      # zones venaient d'etre creees en base (constate sur Couchey, run du
      # 2026-08-29). Troisieme occurrence du meme piege dans cette chaine.
      zid_pipeline <- suppressWarnings(as.integer(fordead_zone_id()))
      if (is.na(zid_pipeline)) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_no_zone"))
        return()
      }
      if (identical(fordead_task$status(), "running")) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_busy"))
        return()
      }
      # Mission 165 : memes zone, periodes (suivi borne par la derniere scene
      # S2), seuil et source que le dernier succes.
      dobs_cle <- input$dates_observation
      if (length(dobs_cle) == 2L) {
        fen <- .sante_fenetre(dobs_cle[1], dobs_cle[2], "fordead")
        proj_cle <- app_state$current_project
        if (.sante_sauter(
          req, "sante_fordead",
          .cle_etape_sante_fordead(
            fen$aoi, zid_pipeline, input$dates_training, fen$periode, fen$derniere,
            as.numeric(fordead_params_r()$threshold_anomaly),
            project_source_s2(proj_cle$metadata)),
          .etape_dossier_non_vide(.resolve_fordead_output_dir(proj_cle, zid_pipeline)))) {
          return()
        }
      }
      sante_fordead_pipeline_req(req)
      res_lancement <- .lancer_fordead(zone_id = zid_pipeline)
      if (!isTRUE(res_lancement)) {
        sante_fordead_pipeline_req(NULL)
        cles_sante_run[["sante_fordead"]] <- NULL
        pipeline_answer(app_state, req, "skipped",
                        if (identical(res_lancement, "resineux_insuffisants"))
                          i18n$t("pipeline_skip_resineux")
                        else i18n$t("pipeline_skip_not_started"))
      }
    })

    # G3 modal "Run anyway" path.
    shiny::observeEvent(input$confirm_invalid_run, {
      shiny::removeModal()
      .invoke_fordead()
    })

    # FORDEAD result handler.
    #
    # v0.36.5 - trois fixes pour le bug UX reporte (run reussi en 142 s
    # avec 0 alertes mais bouton " Lancer " reste grise + sous-onglets
    # muets) :
    #
    #   1. Belt-and-suspenders re-enable du bouton via
    #      updateActionButton(disabled = FALSE) en plus de l'observer
    #      base sur fordead_task$status() (au cas ou une transition de
    #      statut serait manquee par Shiny pour une raison quelconque).
    #   2. Reset explicite de force_unlock_health(FALSE) pour rester
    #      coherent avec l'observer click qui le pose a TRUE puis FALSE.
    #   3. Snapshot du resultat dans fordead_last_result() pour que
    #      l'onglet " Alertes FORDEAD " puisse afficher la card
    #      " Zone saine " avec la duree du run.
    shiny::observe({
      i18n <- i18n_r()
      result <- tryCatch(
        fordead_task$result(),
        error = function(e) {
          if (inherits(e, "shiny.silent.error")) stop(e)
          # v0.71.1 - Garde d'idempotence (symetrique FAST v0.70.4).
          # Sans elle, un re-fire de l'observer post-erreur re-emet
          # le toast `fordead_error`.
          if (isTRUE(shiny::isolate(fordead_result_consumed()))) {
            return(NULL)
          }
          fordead_result_consumed(TRUE)
          shiny::removeNotification(session$ns("fordead_progress"))
          fordead_run_start(NULL); fordead_run_msg(NULL)   # stoppe le chrono
          .cleanup_progress_file(fordead_progress_path(), archive = TRUE)
          fordead_progress_path(NULL)
          shiny::showNotification(
            .monitoring_run_error_msg(e$message, i18n, "monitoring_health_error"),
            id       = session$ns("fordead_error"),
            type     = "error", duration = 10
          )
          # Belt-and-suspenders : re-enable + reset force-unlock pour
          # ne pas laisser le bouton grise en cas de timing race.
          shiny::updateActionButton(session, "run_health",
                                    disabled = FALSE)
          force_unlock_health(FALSE)
          # Memoriser le statut "error" - l'UI Alertes FORDEAD distingue
          # " pas encore lance " de " run termine en erreur ".
          fordead_last_result(list(
            status  = "error",
            message = conditionMessage(e),
            # Phase A (D2) - stamp la zone `_tot` reellement calculee.
            zone_id = suppressWarnings(shiny::isolate(fordead_zone_id()))
          ))
          NULL
        }
      )
      if (!is.null(result)) {
        # v0.71.1 - Garde d'idempotence : `fordead_task$result()` peut
        # refire plusieurs fois pour le MEME result (cascade reactive,
        # transition status, etc.). Sans cette garde, le toast
        # `fordead_success` (duration = 8 s) etait re-emis ->
        # clignotement + bouton " Lancer " percu grise.
        # Reset a FALSE dans observeEvent(input$run_health).
        if (isTRUE(shiny::isolate(fordead_result_consumed()))) {
          return()
        }
        fordead_result_consumed(TRUE)
        shiny::removeNotification(session$ns("fordead_progress"))
        fordead_run_start(NULL); fordead_run_msg(NULL)   # stoppe le chrono
        .cleanup_progress_file(fordead_progress_path())
        fordead_progress_path(NULL)
        # Stamp the zone so the disk-reconciliation observer can tell
        # this in-session result apart from a synthetic reconciled one
        # and never clobbers it (cf. .reconcile_fordead_state).
        # Phase A (D2) - la zone calculee est `_tot`, pas la strate.
        result$zone_id <- suppressWarnings(shiny::isolate(fordead_zone_id()))
        fordead_last_result(result)
        if (identical(result$status, "cancelled")) {
          # Un run annule rend un resultat SANS erreur : il s'affichait
          # comme une reussite.
          shiny::showNotification(i18n$t("monitoring_fordead_annule"),
                                  id = session$ns("fordead_success"),
                                  type = "warning", duration = 8)
        } else if (identical(result$status, "error")) {
          shiny::showNotification(
            .monitoring_run_error_msg(result$message, i18n,
                                      "monitoring_health_error"),
            id       = session$ns("fordead_error"),
            type     = "error", duration = 10
          )
        } else {
          # Phase A (D2) - la notif n'annonce plus de decompte d'alertes
          # (n_alerts_inserted = NA cote coeur ; le verdict sain/affecte
          # se lit sur le raster masque de la Carte FORDEAD). Duree seule.
          shiny::showNotification(
            sprintf(i18n$t("monitoring_health_success_done"),
                    format_elapsed(result$duration_sec %||% 0)),
            id       = session$ns("fordead_success"),
            type     = "message", duration = 8
          )
          alerts_refresh(alerts_refresh() + 1L)
          .source_s2_notifier_projet("fordead", shiny::isolate(app_state$current_project),
                                     result$zone_id, i18n)
        }
        # Belt-and-suspenders : re-enable explicite du bouton apres
        # toute resolution (success ou error) en plus du status-based
        # observe. Meme reset de force_unlock_health pour coherence.
        shiny::updateActionButton(session, "run_health",
                                  disabled = FALSE)
        force_unlock_health(FALSE)
      }
    })

    # ----- Piste 1 - re-read disk + DB on FORDEAD sub-tab open -------
    #
    # `alerts_refresh` is normally bumped only by the run-completion
    # observer above. That observer never fires when a FORDEAD run
    # outlives its Shiny session (long run + browser disconnect): the
    # `future` worker still finishes, persists the dieback mask and
    # inserts alerts, but the orphaned `$result()` is never delivered.
    # Bumping `alerts_refresh` whenever the user opens "Carte FORDEAD"
    # makes the Carte FORDEAD `mask_r` re-read the mask, so a
    # completed-but-undelivered run surfaces on the next tab visit.
    shiny::observeEvent(input$subtab, {
      if (isTRUE(input$subtab == "pixel_map_fordead")) {
        alerts_refresh(alerts_refresh() + 1L)
      }
      # spec 021 - same for the RECONFORT map sub-tab.
      if (isTRUE(input$subtab == "pixel_map_reconfort")) {
        reconfort_refresh(reconfort_refresh() + 1L)
      }
    }, ignoreInit = FALSE)

    # ----- Piste 2 - reconcile FORDEAD result state from disk --------
    #
    # `fordead_last_result()` is an in-session reactiveVal: a reload
    # loses it. A run that completed out-of-session therefore showed
    # the generic "not run yet" placeholder on the Alertes FORDEAD
    # tab instead of the "Zone saine" card. This observer rebuilds a
    # synthetic success result from the persisted dieback mask
    # whenever the project / zone changes - unless a genuine
    # in-session result for that exact zone already exists (richer:
    # it carries the real run duration). The mask timestamp drives
    # the card's meta line (`monitoring_fordead_no_alerts_meta_date`).
    shiny::observe({
      proj <- app_state$current_project
      zone <- input$zone_fordead
      if (!identical(input$mode, "health")) return()
      if (!isTRUE(nzchar(zone))) return()
      if (identical(fordead_task$status(), "running")) return()
      # Phase A (D2) - reconcilier l'etat depuis le masque de la zone
      # `_tot` reellement calculee (cache `zone_<id_tot>/`), pas la strate
      # selectionnee (qui n'a pas de masque propre).
      zone_int <- fordead_zone_id()
      if (length(zone_int) != 1L || is.na(zone_int)) return()
      cur <- shiny::isolate(fordead_last_result())
      if (!is.null(cur) && !isTRUE(cur$reconciled) &&
          identical(cur$zone_id, zone_int)) {
        return()
      }
      fordead_last_result(.reconcile_fordead_state(proj, zone_int))
    })

    # Spec 010 - Carte pixel sub-tab.
    #
    # v0.52.16 - parametre `obs_pixel_data` retire. Le module derive
    # desormais `scenes_df` directement du cache COG disque (parse de
    # la date depuis le nom de scene Sentinel-2). FAST = pure raster
    # per-pixel, plus de SQL roundtrip sur `obs_pixel`.
    #
    # v0.42.0 - `refresh_r = fast_reload` allows cache_dir_r() to
    # re-evaluate after an ingestion creates the cache directory
    # (the dir.exists() check is not a Shiny dep on its own).
    # `thresholds_r` feeds Livrable 3 - horizontal reference lines on
    # the per-pixel modal plot drawn at the current sidebar NDVI / NBR
    # threshold values.
    pixel_map_ret <- mod_monitoring_pixel_map_server(
      "pixel_map",
      app_state      = app_state,
      mode_input     = shiny::reactive(input$mode),
      refresh_r      = shiny::reactive(fast_reload()),
      # v0.52.14 - pixel_map a son propre `input$index` (radio dans son
      # sidebar droit) ; le `thresholds_r` parent ne porte plus
      # `index` (relicat de v0.52.13).
      thresholds_r   = fast_params_r
    )

    # v0.42.0 - Alertes FAST sub-tab. Spec 013 raster wiring : the
    # module now consumes `nemeton::read_fast_alert_raster()` (count
    # / rolling modes, pixel resolution S2 10 m). Sidebar widgets
    # (zone_id, date_range, threshold_ndvi, threshold_nbr,
    # window_days) are forwarded as before, plus the new `mode_r`
    # toggle owned by the sub-module itself.
    # `refresh_r = fast_reload` so the raster reactive picks up the
    # post-ingestion DB state without a manual slider wiggle.
    fast_alerts_ret <- mod_monitoring_fast_alerts_server(
      "fast_alerts",
      app_state    = app_state,
      zone_id_r    = shiny::reactive(input$zone_fast),
      date_range_r = shiny::reactive(input$date_range),
      # v0.52.14 - fast_alerts a son propre `input$index` (radio dans
      # son sidebar droit) ; le `thresholds_r` parent ne porte plus
      # `index`.
      thresholds_r = fast_params_r,
      refresh_r    = shiny::reactive(fast_reload()),
      # Calcul et cache sur `_tot` ; la strate du menu decoupe l'affichage.
      run_zone_id_r = fast_run_zone_id
    )

    # Mission 190 : bandeaux propres a une vue (FAST, ICD), exposes par leur
    # module et rendus ici dans la barre laterale, uniquement quand la vue est
    # active (le module ne les rend plus au-dessus de sa carte).
    output$fast_banner <- shiny::renderUI({
      if (!identical(input$subtab, "alerts_fast")) return(NULL)
      fast_alerts_ret$banner()
    })
    output$icd_bandeau <- shiny::renderUI({
      if (!identical(input$subtab, "pixel_map_icd")) return(NULL)
      icd_map_ret$bandeau()
    })

    # v0.91.x - indicateur UNIQUE " calcul en cours " a l'arrivee sur
    # l'onglet Suivi sanitaire. Les DEUX calculs lourds du Suivi sont
    # differes (onFlushed) et exposent leur etat :
    #   * raster d'alerte FAST   -> fast_alerts_ret$computing()
    #   * build_index_stack pixel -> pixel_map_ret$loading()
    # Tant que l'un tourne ET que l'onglet Suivi est actif, on affiche une
    # notification bas-droite ; sinon, a froid, l'utilisateur arrivait sur
    # une UI figee sans aucun retour visuel et pouvait cliquer dans le vide.
    # Un seul `id` -> une seule notif, retiree des que tout est calcule.
    shiny::observe({
      on_tab <- identical(app_state$active_main_tab, "monitoring")
      busy   <- isTRUE(fast_alerts_ret$computing()) ||
                isTRUE(pixel_map_ret$loading())
      notif_id <- session$ns("monitoring_busy")
      if (on_tab && busy) {
        shiny::showNotification(
          i18n_r()$t("monitoring_computing"),
          id = notif_id, type = "message", duration = NULL
        )
      } else {
        shiny::removeNotification(notif_id, session = session)
      }
    })

    # v0.36.0 - Carte FORDEAD sub-tab. nemeton@v0.41.0 ships the mask
    # persist hook, so a completed FORDEAD run drops the categorical
    # 0-4 raster into <project>/cache/layers/fordead/ and the module
    # renders it.
    #
    # v0.38.6 - `refresh_r = alerts_refresh` is passed so the module's
    # mask_r reactive re-reads the cache after each FORDEAD run.
    # alerts_refresh is bumped by the FORDEAD result observer on
    # success; without threading it in, the Carte FORDEAD panel
    # stayed frozen on its pre-run empty-state even though the mask
    # had just been written to disk.
    fordead_map_ret <- mod_monitoring_fordead_map_server(
      "fordead_map",
      app_state = app_state,
      zone_id_r = shiny::reactive(input$zone_fordead),
      refresh_r = shiny::reactive(alerts_refresh()),
      # v0.90.x - opacite du raster pilotee par le slider de la sidebar
      # droite de l'onglet Carte FORDEAD (parite FAST).
      opacity_r = shiny::reactive(input$fordead_opacity),
      # Partie B - couche pixel selectionnee (severite / 1re detection /
      # indice d'anomalie / zone modelisee).
      layer_r   = shiny::reactive(input$fordead_layer %||% "severity"),
      # Slider temporel cumulatif (couche severite) : la date choisie filtre
      # l'affichage aux pixels detectes jusqu'a cette date.
      date_r    = shiny::reactive(input$fordead_date),
      # perf - reutilise la connexion RO mise en cache du parent (evite
      # de rouvrir une connexion PostGIS ~0,4-1,2 s a chaque lecture de
      # masque / clic-pixel).
      con_provider = mon_con
    )

    # Slider de date de la Carte FORDEAD : domaine = etendue des dates de
    # 1re detection du run (expose par le sous-module). Defaut = borne max
    # (affiche toute la severite). Rendu nul si la couche n'est pas dans le
    # bundle (anciens runs) -> pas de slider.
    output$fordead_date_slider <- shiny::renderUI({
      ns   <- session$ns
      i18n <- i18n_r()
      dom  <- fordead_map_ret$date_domain()
      if (is.null(dom) || length(dom) != 2L || any(is.na(dom))) return(NULL)
      shiny::sliderInput(
        ns("fordead_date"),
        label = i18n$t("monitoring_fordead_date_label"),
        min = dom[1], max = dom[2], value = dom[2],
        timeFormat = "%Y-%m-%d", width = "100%",
        # Parite Carte FAST : bouton de defilement automatique sous le
        # slider (play/pause natif). Pas de 5 jours aligne sur la cadence
        # Sentinel-2 ; `display_r()` filtre les pixels par date a chaque
        # cran (progression cumulative du deperissement dans le temps).
        step  = 5L,
        animate = shiny::animationOptions(interval = 800L,
                                          loop     = FALSE)
      )
    })

    # spec 021 (L6) - Carte RECONFORT : alertes feuillus + diagnostic
    # pixel CRSWIR/CRre. Lazy comme FORDEAD ; `reconfort_refresh` est
    # bumpe a la fin d'un run RECONFORT (et a l'ouverture du sous-onglet)
    # pour re-invalider la couche d'alertes.
    # In-memory result of the last RECONFORT run this session - carries
    # `$rasters` (EPSG:2154 paths on disk). Fed to the map sub-module so it
    # can render the layered display via `nemeton::reconfort_layer_manifest()`.
    # NULL until a run completes (the sub-module then falls back to the
    # DB-only alerts view).
    reconfort_result <- shiny::reactiveVal(NULL)
    # Run RECONFORT que l'utilisateur a demande d'afficher (fenetre " un
    # resultat existe ") : NULL = le plus recent du cache.
    reconfort_run_id_affiche <- shiny::reactiveVal(NULL)
    # Contexte de la fenetre ouverte (zone, annee, source, resultats trouves).
    reconfort_en_attente <- shiny::reactiveVal(NULL)

    # Drop the in-memory result when the PROJECT changes (not the zone) :
    # the rasters belong to the previous project's run. Across strates of
    # the SAME project the result is kept and merely clipped to the selected
    # zone AOI in the map sub-module (parity with FORDEAD's `_tot` -> strate
    # masking). `observeEvent` de-dups on the id value, so metadata-only
    # updates that keep the same id do not clear the result.
    shiny::observeEvent(app_state$current_project$id, {
      reconfort_result(NULL)
      reconfort_run_id_affiche(NULL)
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    reconfort_map_ret <- mod_monitoring_reconfort_map_server(
      "reconfort_map",
      app_state = app_state,
      zone_id_r = shiny::reactive(input$zone_reconfort),
      refresh_r = shiny::reactive(reconfort_refresh()),
      result_r  = shiny::reactive(reconfort_result()),
      # Run et cache sur la zone `_tot` (parite FORDEAD) ; la strate du menu
      # ne sert qu'a decouper l'affichage.
      run_zone_id_r = shiny::reactive(as.character(fordead_zone_id())),
      # Mission 109 : run choisi dans la fenetre " un resultat existe ".
      run_id_r = shiny::reactive(reconfort_run_id_affiche())
    )

    # Bandeaux RECONFORT rendus au niveau parent (UI :
    # output$reconfort_validity_banner, dans la barre laterale, `monitoring-bandeaux-sidebar`),
    # meme emplacement/style que les bandeaux FORDEAD. Visibles uniquement en
    # mode reconfort. `validity` provient du sous-module carte, qui appelle
    # `nemeton::check_reconfort_validity()` - advisory, jamais bloquant.
    #
    # v0.106.4 - DEUX bandeaux, parite stricte avec FORDEAD (`validity_banners`) :
    #   1. zone hors domaine geographique (`geo_valid == FALSE`) ;
    #   2. composition d'essences hors domaine (`species_valid == FALSE`) - ce
    #      second bandeau n'existait pas. Il ne pouvait de toute facon pas
    #      s'afficher tant que le sous-module ne passait ni `units` ni `bdforet`
    #      au coeur (`species_valid` restait NA) : les deux manques se
    #      masquaient l'un l'autre.
    output$reconfort_validity_banner <- shiny::renderUI({
      if (!identical(input$mode, "reconfort")) return(NULL)
      v <- reconfort_map_ret$validity()
      if (is.null(v)) return(NULL)
      i18n <- i18n_r()
      banners <- list()
      if (isFALSE(v$geo_valid)) {
        banners[[length(banners) + 1L]] <- .monitoring_validity_banner(
          icon  = "geo-alt",
          title = i18n$t("monitoring_reconfort_outside_validity_title"),
          body  = i18n$t("monitoring_reconfort_outside_validity_body")
        )
      }
      # `species_valid` vaut NA quand la composition est indeterminable (ni
      # colonne essence sur les UGF, ni BD Foret en cache) : dans ce cas on
      # n'affiche RIEN - on n'a rien a reprocher a la zone.
      if (isFALSE(v$species_valid)) {
        pct <- (v$species_target_pct %||% 0) * 100
        banners[[length(banners) + 1L]] <- .monitoring_validity_banner(
          icon  = "tree",
          title = i18n$t("monitoring_reconfort_species_title"),
          body  = sprintf(i18n$t("monitoring_reconfort_species_body"), pct)
        )
      }
      if (!length(banners)) return(NULL)
      htmltools::tagList(banners)
    })
    shiny::outputOptions(output, "reconfort_validity_banner",
                         suspendWhenHidden = FALSE)

    # spec 021 (L6) - Lancement d'un run RECONFORT (ExtendedTask).
    #
    # Miroir de la machinerie FORDEAD (task + reactivePoll progress +
    # dispatcher + result observer + force-unlock). Le run coeur
    # `nemeton::run_reconfort_dieback()` tourne par defaut sur le moteur
    # NATIF R (nemeton >= 2026.12.4 ; `moteur = "iota2"` = voie conda
    # IOTA2 + GEODES + OTB/Shark, optionnelle, non exposee ici) : si le
    # moteur echoue, le worker echoue et l'erreur est surfacee via le toast d'erreur - la carte et
    # le diagnostic restent fonctionnels sur les runs deja produits
    # (Limite #1 spec 021). Pas de cancel cooperatif cote coeur (pas de
    # `cancel_path`) : seul le force-unlock rearme le bouton.
    reconfort_task <- run_reconfort_async()
    reconfort_progress_path <- shiny::reactiveVal(NULL)
    # Chrono unifie RECONFORT (cf. R/utils_notif.R) - idem FAST/FORDEAD.
    reconfort_run_start <- shiny::reactiveVal(NULL)
    reconfort_run_msg   <- shiny::reactiveVal(NULL)
    reconfort_result_consumed <- shiny::reactiveVal(FALSE)
    force_unlock_reconfort <- shiny::reactiveVal(FALSE)

    reconfort_progress <- shiny::reactivePoll(
      intervalMillis = 500L, session,
      checkFunc = function() {
        p <- reconfort_progress_path()
        if (is.null(p) || !file.exists(p)) return("0")
        as.character(file.info(p)$mtime)
      },
      valueFunc = function() {
        p <- reconfort_progress_path()
        if (is.null(p) || !file.exists(p)) return(NULL)
        tryCatch(jsonlite::read_json(p, simplifyVector = TRUE),
                 error = function(e) NULL)
      }
    )

    shiny::observe({
      ev <- reconfort_progress()
      if (is.null(ev)) return()
      .reconfort_handle_progress_event(
        ev, session, i18n_r(),
        start = reconfort_run_start(), on_msg = reconfort_run_msg,
        est_actif = function() !is.null(shiny::isolate(reconfort_run_start())))
    })

    # Chrono qui defile (RECONFORT) : cf. les observe FAST/FORDEAD.
    shiny::observe({
      st  <- reconfort_run_start()
      msg <- reconfort_run_msg()
      if (is.null(st) || is.null(msg)) return()
      shiny::invalidateLater(1000)
      shiny::showNotification(
        .monitoring_spinning_msg(msg, st),
        id          = session$ns("reconfort_progress"),
        type        = "message",
        duration    = NULL,
        closeButton = FALSE
      )
    })

    # Chrono SOUS le bouton " Lancer... ", pour les TROIS modes (v0.106.6 - FAST et
    # FORDEAD alignes sur RECONFORT). Meme contenu que le toast - la roue dentee
    # qui tourne + l'etape en cours + le chrono MM:SS (`.running_notif_content`,
    # partage avec le moteur reGeneration) - mais rendu a l'endroit ou
    # l'utilisateur a clique : un run peut durer des heures, et le toast peut
    # etre ferme ou manque. Le toast reste, les deux se completent.
    #
    # Meme source que le toast (`*_run_start` / `*_run_msg`), donc l'affichage
    # disparait tout seul quand le run se termine : les handlers de fin
    # remettent `*_run_start` a NULL.
    .run_status_output <- function(start_rv, msg_rv, starting_key) {
      shiny::renderUI({
        st <- start_rv()
        if (is.null(st)) return(NULL)
        shiny::invalidateLater(1000)   # fait defiler le chrono
        i18n <- i18n_r()
        htmltools::div(
          class = "small text-info mt-1 text-center",
          .running_notif_content(msg_rv() %||% i18n$t(starting_key), st)
        )
      })
    }

    output$run_status <- .run_status_output(
      fast_run_start, fast_run_msg, "monitoring_ingest_starting")
    output$run_health_status <- .run_status_output(
      fordead_run_start, fordead_run_msg, "monitoring_health_starting")
    output$run_reconfort_status <- .run_status_output(
      reconfort_run_start, reconfort_run_msg, "monitoring_reconfort_starting")

    # suspendWhenHidden = FALSE : les sous-onglets sont masques par nav_hide(),
    # le chrono doit continuer de tourner meme si l'onglet n'est pas au premier
    # plan.
    for (.o in c("run_status", "run_health_status", "run_reconfort_status")) {
      shiny::outputOptions(output, .o, suspendWhenHidden = FALSE)
    }

    # Mission 109 : racine RECONFORT donnee au coeur (sans suffixe, il en tire
    # `reconfort_<source>`). Rien n'est cree ici : le coeur et le dossier de
    # sortie (suffixe, cree au lancement) le font.
    .reconfort_cache_dir <- function(proj) {
      if (is.null(proj) || is.null(proj$path)) return(NULL)
      .reconfort_cache_dir_coeur(proj$path)
    }

    # Button state : grey out while a RECONFORT run is in flight (and no
    # force-unlock) OR while a FAST / FORDEAD run holds the shared
    # Sentinel-2 cache.
    shiny::observe({
      reconfort_running <- identical(reconfort_task$status(), "running") &&
                           !isTRUE(force_unlock_reconfort())
      fast_running     <- identical(fast_task$status(), "running") &&
                          !isTRUE(force_unlock_quick())
      fordead_running  <- identical(fordead_task$status(), "running") &&
                          !isTRUE(force_unlock_health())
      shiny::updateActionButton(
        session, "run_reconfort",
        disabled = reconfort_running || fast_running || fordead_running)
    })

    output$run_reconfort_cancel_panel <- shiny::renderUI({
      ns <- session$ns
      i18n <- i18n_r()
      if (!identical(reconfort_task$status(), "running")) return(NULL)
      if (isTRUE(force_unlock_reconfort())) return(NULL)
      shiny::actionButton(
        ns("run_reconfort_cancel"),
        i18n$t("monitoring_run_cancel_btn"),
        icon  = bsicons::bs_icon("x-circle"),
        class = "btn-outline-secondary btn-sm w-100 mt-1"
      )
    })

    # Arret d'un run RECONFORT. Extrait en helper : appele par le bouton
    # de l'onglet ET par le signal d'arret partage (cf. plus bas).
    #
    # L'asymetrie signalee ici jusqu'au 2026-09-14 - " le coeur ne poll aucun
    # reconfort_cancel.flag, on libere l'UI sans pouvoir interrompre le
    # worker " - est levee : `run_reconfort_dieback(cancel_path=)` existe
    # depuis nemeton 0.196.0. Les trois moteurs Sante s'arretent maintenant
    # pour de vrai.
    .reset_reconfort_run <- function() {
      # Vrai cancel cooperatif, symetrique a FAST et FORDEAD depuis
      # nemeton 0.196.0 : on ecrit le flag AVANT le force-unlock. Le worker
      # le scrute aux FRONTIERES DE PHASE (moteur natif : entre deux blocs de
      # la carte ; IOTA2 : pas de point d'arret plus fin que la phase), termine l'etape en cours, puis sort
      # avec `status = "cancelled"` en conservant son workdir.
      cancel_path <- .resolve_progress_path(
        app_state$current_project, "reconfort_cancel.flag")
      if (!is.null(cancel_path)) {
        tryCatch(file.create(cancel_path), error = function(e) NULL)
      }
      # Arret DUR (mission 075) : le flag n'est lu qu'aux frontieres de phase,
      # alors que l'enfant plafonne continue de telecharger et tient son verrou.
      # On le tue par son marqueur de run. Son erreur de sortie (" killed ")
      # n'est pas une panne : le gestionnaire de resultat l'ignore.
      if (length(.arreter_moteur_dur("reconfort"))) reconfort_result_consumed(TRUE)
      actif <- !is.null(shiny::isolate(reconfort_run_start()))
      force_unlock_reconfort(TRUE)
      .retirer_toasts_progression(session, "reconfort")
      reconfort_run_start(NULL); reconfort_run_msg(NULL)   # stoppe le chrono
      # Comme FAST et FORDEAD : on lache le fichier de progression. Le worker
      # (ingestion de plusieurs centaines de scenes) peut ecrire encore apres
      # l'arret ; sans cela le poll relisait ces evenements tardifs et reposait
      # le toast, chrono vivant, pour un calcul arrete (mission 072).
      .cleanup_progress_file(reconfort_progress_path())
      reconfort_progress_path(NULL)
      invisible(actif)
    }

    shiny::observeEvent(input$run_reconfort_cancel, {
      .reset_reconfort_run()
      # Le bouton ne disait RIEN, contrairement a FAST et FORDEAD. Maintenant
      # que le flag part, le silence serait pire qu'avant : l'UI se
      # deverrouille dans l'instant alors que le worker travaille encore une
      # phase entiere. " Arret demande ", donc - pas " arrete ".
      shiny::showNotification(
        i18n_r()$t("monitoring_reconfort_run_cancel_requested"),
        id       = session$ns("reconfort_cancelled"),
        type     = "warning",
        duration = 10
      )
      # Un arret est un arret : on coupe aussi la chaine de calcul.
      app_state$cancel_computation <- Sys.time()
    })

    # `zone_id` : le lancement enchaine l'impose. `la liste de l onglet` est alimente
    # par `updateSelectInput()`, qui ne remonte au serveur qu'apres un
    # aller-retour CLIENT - il est encore vide juste apres l'etape de creation
    # des zones. NULL = on lit le menu, comportement inchange pour le bouton.
    # `demander` : mission 109, un resultat existe deja pour cette zone, cette
    # annee et cette source -> fenetre (Annuler / Afficher l'existant / Relancer)
    # au lieu de relancer. Le lancement enchaine (Tout calculer) ne demande pas :
    # il relance, comme avant.
    .invoke_reconfort <- function(zone_id = NULL, demander = TRUE) {
      i18n <- i18n_r()
      if (.lancement_bloque_migration()) return(invisible(FALSE))
      # Le run precedent tourne encore (annule mais pas encore sorti, ou
      # simplement en cours) : NE PAS purger son drapeau d'annulation ni
      # mettre un second run en file - l'annulation etait revoquee et le
      # resultat de l'ancien run affiche comme celui du nouveau.
      if (identical(reconfort_task$status(), "running")) {
        shiny::showNotification(i18n$t("monitoring_run_precedent_actif"),
                                type = "warning", duration = 8)
        return(invisible(FALSE))
      }
      # Un enfant plafonne RECONFORT vit encore (marqueur de run du coeur) :
      # il tient le verrou du dossier de travail.
      if (.moteur_deja_vivant("reconfort")) return(invisible(FALSE))
      if (is.null(zone_id) && !isTRUE(nzchar(input$zone_reconfort))) {
        shiny::showNotification(i18n$t("monitoring_validate_zone"),
                                type = "warning", duration = 4)
        return(invisible(FALSE))
      }
      proj <- app_state$current_project
      cd <- .reconfort_cache_dir(proj)
      if (is.null(cd)) {
        shiny::showNotification(i18n$t("monitoring_validate_zone"),
                                type = "warning", duration = 4)
        return(invisible(FALSE))
      }
      # Garde-fou serveur : le numericInput borne min/max mais le champ reste
      # saisissable au clavier. On refuse une annee hors [min, derniere saison
      # close] - bornes calculees par le coeur (regle 1). Evite de lancer un run
      # lourd sur une saison Sentinel-2 non terminee.
      .rc     <- nemeton::reconfort_year_bounds("v3")
      s2_year <- suppressWarnings(as.integer(input$reconfort_s2_year))
      if (is.na(s2_year) || s2_year < .rc$min || s2_year > .rc$max) {
        shiny::showNotification(
          i18n$t("monitoring_reconfort_year_incomplete"),
          type = "warning", duration = 6)
        return(invisible(FALSE))
      }
      # Zone `_tot` (union des UGF), comme FORDEAD et comme la chaine : le run
      # manuel ciblait la strate du menu, la chaine `_tot`, et le cache comme
      # le clic lisaient la strate - trois zones pour un meme resultat.
      zid <- as.integer(zone_id %||% fordead_zone_id())
      if (is.na(zid)) {
        shiny::showNotification(i18n$t("monitoring_validate_zone"),
                                type = "warning", duration = 4)
        return(invisible(FALSE))
      }
      src <- .source_s2_declaree("reconfort", project_source_s2(proj$metadata))
      if (isTRUE(demander)) {
        ex <- .reconfort_existant(proj$path, zid, s2_year, src)
        if (!is.null(ex$meme) || !is.null(ex$autre)) {
          reconfort_en_attente(list(zid = zid, s2_year = s2_year, source = src,
                                    existant = ex))
          shiny::showModal(.reconfort_modale_existant(
            ex, s2_year, src, i18n, session$ns))
          return(invisible(FALSE))
        }
      }
      .demarrer_reconfort(zid, s2_year, src, skip_ingest = FALSE)
    }

    # `skip_ingest` : refaire la classification seule, scenes du dossier de
    # travail gardees (decision du coeur, cf. le bouton Relancer).
    .demarrer_reconfort <- function(zid, s2_year, src, skip_ingest = FALSE) {
      i18n <- i18n_r()
      proj <- app_state$current_project
      cd <- .reconfort_cache_dir(proj)
      reconfort_run_id_affiche(NULL)
      reconfort_result_consumed(FALSE)
      reconfort_result(NULL)   # clear the previous run's layered display
      force_unlock_reconfort(FALSE)
      shiny::showNotification(
        i18n$t("monitoring_reconfort_starting"),
        id          = session$ns("reconfort_progress"),
        type        = "message",
        duration    = NULL,
        closeButton = FALSE
      )
      # Amorce le chrono unifie (bas-droite) - le tick 1 s prend le relais.
      reconfort_run_start(Sys.time())
      reconfort_run_msg(i18n$t("monitoring_reconfort_starting"))
      ppath <- .resolve_progress_path(proj, "reconfort_progress.json")
      if (!is.null(ppath) && file.exists(ppath)) {
        tryCatch(unlink(ppath), error = function(e) NULL)
      }
      reconfort_progress_path(ppath)
      # Dossier de travail dans le dossier de la source : cree ici (un lancement).
      out <- file.path(.source_s2_dossier_de(proj$path, "reconfort", src),
                       paste0("output_zone_", zid))
      tryCatch(dir.create(out, recursive = TRUE, showWarnings = FALSE),
               error = function(e) NULL)

      # Purge d'un flag residuel d'un run precedent. SANS CECI, le garde-fou
      # anti-" phantom cancel " du coeur (.make_cancel_checker) verrait le
      # flag present a l'entree, DESARMERAIT l'annulation et previendrait par
      # un warning - le run suivant deviendrait ininterruptible. Symetrique a
      # FAST (l. 2390) et FORDEAD (l. 2924). Idempotent : `unlink` sur un
      # fichier absent rend 0 sans erreur.
      .reconfort_cancel_flag <- .resolve_progress_path(
        proj, "reconfort_cancel.flag")
      if (!is.null(.reconfort_cancel_flag) &&
          file.exists(.reconfort_cancel_flag)) {
        tryCatch(unlink(.reconfort_cancel_flag, force = TRUE),
                 error = function(e) NULL)
      }

      .sante_cle_effacer("sante_reconfort")   # mission 165 : effacee a chaque lancement
      reconfort_task$invoke(
        zone_id       = zid,
        cache_dir     = cd,
        s2_year       = s2_year,
        db_url        = .resolve_monitoring_db_url(proj),
        progress_path = ppath,
        lang          = app_state$language %||% "fr",
        output_dir    = out,
        cancel_path   = .reconfort_cancel_flag,
        # Arret dur de l'enfant plafonne (mission 075).
        marker_path   = .moteur_sante_marker_path(proj$path, "reconfort", src,
                                                  creer = TRUE),
        # Nom de projet (a jour) pour l'en-tete ntfy - cf. FAST.
        project_name  = proj$metadata$name %||% proj$name,
        source_s2     = project_source_s2(proj$metadata),
        skip_ingest   = isTRUE(skip_ingest)
      )
      invisible(TRUE)
    }

    # --- Fenetre " un resultat existe deja " (mission 109) -------------------
    shiny::observeEvent(input$reconfort_modal_afficher, {
      p <- reconfort_en_attente()
      shiny::removeModal()
      reconfort_en_attente(NULL)
      if (is.null(p) || is.null(p$existant$meme)) return()
      # Charge ce run sans calcul : la carte relit le cache sur ce run.
      reconfort_result(NULL)
      reconfort_run_id_affiche(p$existant$meme$run_id)
      reconfort_refresh(reconfort_refresh() + 1L)
      shiny::showNotification(i18n_r()$t("reconfort_existant_affiche"),
                              type = "message", duration = 6)
    })
    # Garde commune de " Relancer " et " Lancer en <source> " : le clic peut venir
    # longtemps apres l'ouverture de la fenetre ; on reverifie ce qu'un lancement
    # normal verifie (tache en cours, moteur vivant, migration).
    .peut_lancer_reconfort <- function() {
      if (.lancement_bloque_migration()) return(FALSE)
      if (identical(reconfort_task$status(), "running")) {
        shiny::showNotification(i18n_r()$t("monitoring_run_precedent_actif"),
                                type = "warning", duration = 8)
        return(FALSE)
      }
      !.moteur_deja_vivant("reconfort")
    }
    # Annuler : la fenetre se ferme (bouton Bootstrap) ; le contexte en attente
    # est vide.
    shiny::observeEvent(input$reconfort_modal_annuler, {
      reconfort_en_attente(NULL)
    })
    shiny::observeEvent(input$reconfort_modal_relancer, {
      p <- reconfort_en_attente()
      shiny::removeModal()
      reconfort_en_attente(NULL)
      if (is.null(p) || !.peut_lancer_reconfort()) return()
      proj <- app_state$current_project
      out <- file.path(.source_s2_dossier_de(proj$path, "reconfort", p$source),
                       paste0("output_zone_", p$zid))
      # Le coeur decide de la reprise (via le service) ; l'app ne lit pas son
      # dossier de travail.
      reprise <- .reconfort_reprise_possible(out, p$s2_year, p$source)
      .demarrer_reconfort(p$zid, p$s2_year, p$source,
                          skip_ingest = reprise)
    })
    shiny::observeEvent(input$reconfort_modal_lancer_autre, {
      p <- reconfort_en_attente()
      shiny::removeModal()
      reconfort_en_attente(NULL)
      if (is.null(p) || !.peut_lancer_reconfort()) return()
      .demarrer_reconfort(p$zid, p$s2_year, p$source, skip_ingest = FALSE)
    })

    shiny::observeEvent(input$run_reconfort, {
      .invoke_reconfort()
    })

    # --- Lancement enchaine : etape " sante_reconfort " ---
    shiny::observeEvent(app_state$pipeline_request, {
      req <- app_state$pipeline_request
      if (!pipeline_targets(req, "sante_reconfort")) return()
      i18n <- i18n_r()
      if (is.null(app_state$current_project)) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_no_project"))
        return()
      }
      # `fordead_zone_id()` (zones lues EN BASE) et non `la liste de zones` : ce
      # selectInput est alimente par `updateSelectInput()`, qui ne remonte au
      # serveur qu'apres un aller-retour CLIENT. Juste apres l'etape de
      # creation des zones, il est encore vide - les trois moteurs se sautaient
      # donc sur " Aucune zone de suivi enregistree " alors que les quatre
      # zones venaient d'etre creees en base (constate sur Couchey, run du
      # 2026-08-29). Troisieme occurrence du meme piege dans cette chaine.
      zid_pipeline <- suppressWarnings(as.integer(fordead_zone_id()))
      if (is.na(zid_pipeline)) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_no_zone"))
        return()
      }
      if (identical(reconfort_task$status(), "running")) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_busy"))
        return()
      }
      # Mission 165 : memes zone, annee S2 (saison close) et source.
      proj_cle <- app_state$current_project
      src_cle <- project_source_s2(proj_cle$metadata)
      if (.sante_sauter(
        req, "sante_reconfort",
        .cle_etape_sante_reconfort(proj_cle$parcels, zid_pipeline,
                                   input$reconfort_s2_year, src_cle),
        .etape_dossier_non_vide(file.path(
          .source_s2_dossier_de(proj_cle$path, "reconfort",
                                .source_s2_declaree("reconfort", src_cle)),
          paste0("output_zone_", zid_pipeline))))) {
        return()
      }
      sante_reconfort_pipeline_req(req)
      if (!isTRUE(.invoke_reconfort(zone_id = zid_pipeline, demander = FALSE))) {
        sante_reconfort_pipeline_req(NULL)
        cles_sante_run[["sante_reconfort"]] <- NULL
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_not_started"))
      }
    })

    # RECONFORT result handler (mirror of the FORDEAD one) : idempotent
    # toast + reconfort_refresh bump on success, error toast otherwise,
    # belt-and-suspenders button re-enable.
    shiny::observe({
      i18n <- i18n_r()
      result <- tryCatch(
        reconfort_task$result(),
        error = function(e) {
          if (inherits(e, "shiny.silent.error")) stop(e)
          if (isTRUE(shiny::isolate(reconfort_result_consumed()))) return(NULL)
          reconfort_result_consumed(TRUE)
          shiny::removeNotification(session$ns("reconfort_progress"))
          reconfort_run_start(NULL); reconfort_run_msg(NULL)   # stoppe le chrono
          .cleanup_progress_file(reconfort_progress_path(), archive = TRUE)
          reconfort_progress_path(NULL)
          shiny::showNotification(
            .monitoring_run_error_msg(conditionMessage(e), i18n,
                                      "monitoring_reconfort_error"),
            id = session$ns("reconfort_error"), type = "error", duration = 10
          )
          shiny::updateActionButton(session, "run_reconfort", disabled = FALSE)
          force_unlock_reconfort(FALSE)
          NULL
        }
      )
      if (!is.null(result)) {
        if (isTRUE(shiny::isolate(reconfort_result_consumed()))) return()
        reconfort_result_consumed(TRUE)
        shiny::removeNotification(session$ns("reconfort_progress"))
        reconfort_run_start(NULL); reconfort_run_msg(NULL)   # stoppe le chrono
        .cleanup_progress_file(reconfort_progress_path())
        reconfort_progress_path(NULL)
        # Un run ANNULE entre aussi par ici. Sans cette branche il afficherait
        # le toast de succes, avec `n_alerts = NA` (donc un sprintf sur NA) et
        # un `$rasters` NULL passe au sous-module carte. C'etait sans
        # consequence tant que le coeur ne rendait que " completed " - un
        # echec abortait ; ca cesse de l'etre des que `cancel_path` est
        # branche (nemeton >= 0.196.0).
        if (identical(result$status, "cancelled")) {
          shiny::showNotification(
            i18n$t("monitoring_reconfort_cancelled",
                   label = .reconfort_phase_label(result$phase %||% "", i18n)),
            id       = session$ns("reconfort_cancelled"),
            type     = "warning",
            duration = 8
          )
          # Ni `reconfort_refresh()` ni passe-plat carte : il n'y a pas de
          # nouveau raster. Le cache du run precedent reste affichable.
          return()
        }
        shiny::showNotification(
          sprintf(i18n$t("monitoring_reconfort_success"),
                  result$n_alerts %||% result$n_alerts_inserted %||% 0L,
                  # Le coeur rend `elapsed_sec` (nom historique de RECONFORT) ;
                  # `duration_sec` est celui de FORDEAD. Le chrono de ce toast
                  # affichait donc 0 depuis toujours.
                  format_elapsed(result$elapsed_sec %||%
                                 result$duration_sec %||% 0)),
          id = session$ns("reconfort_success"), type = "message", duration = 8
        )
        .source_s2_notifier_projet("reconfort", shiny::isolate(app_state$current_project),
                                   result$zone_id %||% suppressWarnings(shiny::isolate(fordead_zone_id())), i18n)
        reconfort_refresh(reconfort_refresh() + 1L)
        # Hand the fresh result (with `$rasters`) to the map sub-module so
        # the layered display (score / classes / proba + opacity) lights up.
        reconfort_result(result)
        shiny::updateActionButton(session, "run_reconfort", disabled = FALSE)
        force_unlock_reconfort(FALSE)
      }
    })

    # ===== ICD : indicateur composite de decoloration (spec 071) =========
    # Meme machinerie que RECONFORT (tache asynchrone, fichier de progression
    # relu par un poll, chrono, arret), sans calcul dans l'app : le coeur fait
    # tout (`nemeton::run_icd_decoloration()`, via `R/service_icd.R`).
    icd_refresh <- shiny::reactiveVal(0L)
    icd_task <- run_icd_async()
    # Le bouton suit l'etat de la tache (occupe pendant le calcul). Gardee : les
    # tests injectent une fausse tache qui n'est pas une `ExtendedTask`.
    if (inherits(icd_task, "ExtendedTask")) bslib::bind_task_button(icd_task, "run_icd")
    icd_progress_path <- shiny::reactiveVal(NULL)
    icd_run_start <- shiny::reactiveVal(NULL)
    icd_run_msg   <- shiny::reactiveVal(NULL)
    icd_result_consumed <- shiny::reactiveVal(FALSE)
    force_unlock_icd <- shiny::reactiveVal(FALSE)

    # Les calculs se font sur la zone `_tot`, comme RECONFORT : la strate du menu
    # ne sert qu'a l'affichage.
    mod_monitoring_events_server("events", app_state = app_state)

    icd_map_ret <- mod_monitoring_icd_server(
      "icd_map", app_state = app_state,
      zone_id_r = shiny::reactive(icd_zone_id()),
      strate_id_r = shiny::reactive(icd_strate_id()),
      refresh_r = shiny::reactive(icd_refresh()))

    # Rappel des poids en vigueur et du chemin pour les changer.
    output$icd_params_recap <- shiny::renderUI({
      i18n <- i18n_r()
      htmltools::div(
        class = "small text-muted border rounded p-2 mb-3",
        htmltools::div(
          class = "fw-semibold mb-1",
          bsicons::bs_icon("sliders", class = "me-1"),
          i18n$t("icd_poids_section")),
        htmltools::tags$div(class = "fst-italic", i18n$t("icd_poids_ou")))
    })

    # Normale de repli par les voisins : case eteinte par defaut, enregistree sur
    # le projet (" Tout calculer " la lit aussi). Rien si le coeur ne la connait pas.
    output$icd_repli_ui <- shiny::renderUI({
      if (!.icd_repli_possible()) return(NULL)
      i18n <- i18n_r()
      htmltools::div(
        class = "mb-3",
        shiny::checkboxInput(
          session$ns("icd_repli"), i18n$t("icd_repli_lbl"),
          value = project_icd_repli(app_state$current_project$metadata),
          width = "100%"),
        htmltools::p(class = "small text-muted mb-0", i18n$t("icd_repli_aide")))
    })
    # La sidebar est masquee hors mode ICD : la case doit suivre le projet meme la.
    shiny::outputOptions(output, "icd_repli_ui", suspendWhenHidden = FALSE)

    shiny::observeEvent(input$icd_repli, {
      proj <- app_state$current_project
      if (is.null(proj) || is.null(proj$id)) return()
      actif <- isTRUE(input$icd_repli)
      ancien <- project_icd_repli(proj$metadata)
      if (identical(actif, ancien)) return()
      .remettre <- function() shiny::updateCheckboxInput(session, "icd_repli", value = ancien)
      if (deny_if_readonly(app_state)) return(.remettre())
      tryCatch({
        set_project_icd_repli(proj$id, actif)
        proj$metadata$icd_repli_voisins <- actif
        app_state$current_project <- proj
      }, error = function(e) {
        .remettre()
        shiny::showNotification(
          paste(i18n_r()$t("error"), cli::ansi_strip(conditionMessage(e))),
          type = "error")
      })
    }, ignoreInit = TRUE)

    icd_progress <- shiny::reactivePoll(
      intervalMillis = 500L, session,
      checkFunc = function() {
        p <- icd_progress_path()
        if (is.null(p) || !file.exists(p)) return("0")
        as.character(file.info(p)$mtime)
      },
      valueFunc = function() {
        p <- icd_progress_path()
        if (is.null(p) || !file.exists(p)) return(NULL)
        tryCatch(jsonlite::read_json(p, simplifyVector = TRUE),
                 error = function(e) NULL)
      }
    )

    shiny::observe({
      ev <- icd_progress()
      if (is.null(ev)) return()
      .icd_handle_progress_event(
        ev, session, i18n_r(),
        start = icd_run_start(), on_msg = icd_run_msg,
        est_actif = function() !is.null(shiny::isolate(icd_run_start())))
    })

    # Chrono qui defile, tant que le calcul est actif.
    shiny::observe({
      st  <- icd_run_start()
      msg <- icd_run_msg()
      if (is.null(st) || is.null(msg)) return()
      shiny::invalidateLater(1000)
      shiny::showNotification(
        .monitoring_spinning_msg(msg, st),
        id = session$ns("icd_progress"), type = "message",
        duration = NULL, closeButton = FALSE)
    })

    output$run_icd_status <- .run_status_output(
      icd_run_start, icd_run_msg, "icd_starting")
    shiny::outputOptions(output, "run_icd_status", suspendWhenHidden = FALSE)

    output$run_icd_cancel_panel <- shiny::renderUI({
      i18n <- i18n_r()
      if (!identical(icd_task$status(), "running")) return(NULL)
      if (isTRUE(force_unlock_icd())) return(NULL)
      shiny::actionButton(
        session$ns("run_icd_cancel"), i18n$t("monitoring_run_cancel_btn"),
        icon = bsicons::bs_icon("x-circle"),
        class = "btn-outline-secondary btn-sm w-100 mt-1")
    })

    # Arret : drapeau cooperatif (lu par le coeur avant chaque scene et chaque
    # mois), puis liberation de l'interface, toast et chrono retires, fichier de
    # progression lache (meme regle que les trois autres moteurs, mission 072).
    # Renvoie TRUE si un calcul etait actif.
    .reset_icd_run <- function() {
      actif <- !is.null(shiny::isolate(icd_run_start()))
      # Le drapeau n'est pose que si un calcul ICD tourne : sans calcul, il
      # resterait en place et serait lu comme un arret par le suivant.
      if (actif) {
        cancel_path <- .resolve_progress_path(app_state$current_project,
                                              "icd_cancel.flag")
        if (!is.null(cancel_path)) {
          tryCatch(file.create(cancel_path), error = function(e) NULL)
        }
      }
      # Arret DUR : l'enfant plafonne continue sinon de telecharger. Son erreur
      # de sortie (" killed ") n'est pas une panne : le gestionnaire l'ignore.
      if (length(.arreter_moteur_dur("icd"))) icd_result_consumed(TRUE)
      force_unlock_icd(TRUE)
      .retirer_toasts_progression(session, "icd")
      icd_run_start(NULL); icd_run_msg(NULL)
      .cleanup_progress_file(icd_progress_path())
      icd_progress_path(NULL)
      invisible(actif)
    }

    shiny::observeEvent(input$run_icd_cancel, {
      .reset_icd_run()
      shiny::showNotification(
        i18n_r()$t("icd_arret_demande"), id = session$ns("icd_cancelled"),
        type = "warning", duration = 10)
      app_state$cancel_computation <- Sys.time()
    })

    # `zone_id` : le lancement enchaine l'impose (cf. `.invoke_reconfort`).
    .invoke_icd <- function(zone_id = NULL) {
      i18n <- i18n_r()
      if (.lancement_bloque_migration()) return(invisible(FALSE))
      if (identical(icd_task$status(), "running")) {
        shiny::showNotification(i18n$t("monitoring_run_precedent_actif"),
                                type = "warning", duration = 8)
        return(invisible(FALSE))
      }
      if (.moteur_sante_en_cours()) {
        shiny::showNotification(i18n$t("pipeline_skip_busy"),
                                type = "warning", duration = 8)
        return(invisible(FALSE))
      }
      # Un enfant plafonne ICD vit encore (marqueur de run du coeur).
      if (.moteur_deja_vivant("icd")) return(invisible(FALSE))
      proj <- app_state$current_project
      zid <- suppressWarnings(as.integer(zone_id %||% icd_zone_id()))
      if (is.null(proj) || is.null(proj$path) || length(zid) != 1L || is.na(zid)) {
        shiny::showNotification(i18n$t("monitoring_validate_zone"),
                                type = "warning", duration = 4)
        return(invisible(FALSE))
      }
      bd <- .icd_bdforet_path(proj$path)
      if (is.null(bd)) {
        shiny::showNotification(i18n$t("icd_bdforet_absente"),
                                type = "warning", duration = 10)
        return(invisible(FALSE))
      }
      poids <- project_icd_poids(proj$metadata)
      resume <- icd_poids_resume(poids)
      if (is.null(resume$valide)) {
        shiny::showNotification(
          paste(i18n$t("icd_poids_refuses"), resume$erreur),
          type = "error", duration = 10)
        return(invisible(FALSE))
      }
      cd <- .resolve_s2_cache_dir(proj, "icd", creer = TRUE)
      rd <- .icd_result_dir(proj$path, .source_s2_declaree(
        "icd", project_source_s2(proj$metadata)), creer = TRUE)

      icd_result_consumed(FALSE)
      force_unlock_icd(FALSE)
      shiny::showNotification(
        i18n$t("icd_starting"), id = session$ns("icd_progress"),
        type = "message", duration = NULL, closeButton = FALSE)
      icd_run_start(Sys.time())
      icd_run_msg(i18n$t("icd_starting"))
      ppath <- .resolve_progress_path(proj, "icd_progress.json")
      if (!is.null(ppath) && file.exists(ppath)) {
        tryCatch(unlink(ppath), error = function(e) NULL)
      }
      icd_progress_path(ppath)
      # Purge d'un drapeau residuel : le coeur le lirait comme un arret.
      flag <- .resolve_progress_path(proj, "icd_cancel.flag")
      if (!is.null(flag) && file.exists(flag)) {
        tryCatch(unlink(flag, force = TRUE), error = function(e) NULL)
      }
      .sante_cle_effacer("sante_icd")   # mission 165 : effacee a chaque lancement
      icd_task$invoke(
        zone_id = zid, cache_dir = cd, result_dir = rd, poids = poids,
        bdforet_path = bd,
        # Coupes rases : couple SUFOSAT deja en cache du projet, sinon rien (le
        # coeur et l'ecran disent alors que les coupes ne sont pas retirees).
        sufosat = if (project_coupes_source(proj$metadata) == "sufosat")
          .icd_sufosat_chemins(proj$path, proj$metadata),
        db_url = .resolve_monitoring_db_url(proj),
        progress_path = ppath, cancel_path = flag,
        marker_path = .moteur_sante_marker_path(
          proj$path, "icd",
          .source_s2_declaree("icd", project_source_s2(proj$metadata)),
          creer = TRUE),
        source_s2 = project_source_s2(proj$metadata),
        repli_voisins = project_icd_repli(proj$metadata),
        coupes = list(source = project_coupes_source(proj$metadata),
                      project_path = proj$path, aoi = proj$parcels))
      invisible(TRUE)
    }

    shiny::observeEvent(input$run_icd, {
      if (deny_if_readonly(app_state)) return()
      .invoke_icd()
    })

    # --- Lancement enchaine : etape " sante_icd " ---
    shiny::observeEvent(app_state$pipeline_request, {
      req <- app_state$pipeline_request
      if (!pipeline_targets(req, "sante_icd")) return()
      i18n <- i18n_r()
      if (is.null(app_state$current_project)) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_no_project"))
        return()
      }
      zid_pipeline <- suppressWarnings(as.integer(fordead_zone_id()))
      if (is.na(zid_pipeline)) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_no_zone"))
        return()
      }
      if (identical(icd_task$status(), "running")) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_busy"))
        return()
      }
      if (is.null(.icd_bdforet_path(app_state$current_project$path))) {
        pipeline_answer(app_state, req, "skipped", i18n$t("icd_bdforet_absente"))
        return()
      }
      # Mission 165 : memes zone, poids, BD Foret, SUFOSAT, source et derniere
      # scene S2 ; chaine sur le calcul de FAST dont l'ICD lit le cache S2.
      proj_cle <- app_state$current_project
      src_cle <- project_source_s2(proj_cle$metadata)
      if (.sante_sauter(
        req, "sante_icd",
        .cle_etape_sante_icd(
          .etape_cache_dir(proj_cle$path), proj_cle$parcels, zid_pipeline,
          project_icd_poids(proj_cle$metadata),
          .icd_bdforet_path(proj_cle$path),
          if (project_coupes_source(proj_cle$metadata) == "nemetonsar")
            list(source = "nemetonsar", feux = list(
              .coupes_feux_cle(proj_cle$path, proj_cle$parcels)))
          else .icd_sufosat_chemins(proj_cle$path, proj_cle$metadata),
          .etape_derniere_scene(proj_cle$parcels, source_s2 = src_cle,
                                methode = "icd"), src_cle,
          repli_voisins = project_icd_repli(proj_cle$metadata)),
        .etape_dossier_non_vide(.icd_result_dir(
          proj_cle$path, .source_s2_declaree("icd", src_cle))) &&
          # ICD calcule sans les feux (EFFIS en panne) : a refaire.
          !(identical(icd_feux(.icd_result_dir(
            proj_cle$path, .source_s2_declaree("icd", src_cle)),
            zid_pipeline), .FEUX_PANNE) &&
            !is.null(.coupes_feux_lire(proj_cle$path, proj_cle$parcels))))) {
        return()
      }
      sante_icd_pipeline_req(req)
      if (!isTRUE(.invoke_icd(zone_id = zid_pipeline))) {
        sante_icd_pipeline_req(NULL)
        cles_sante_run[["sante_icd"]] <- NULL
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_not_started"))
      }
    })

    # Fin du calcul : succes, annulation ou erreur. Dans tous les cas le toast
    # a chrono est retire et le chrono arrete.
    shiny::observe({
      i18n <- i18n_r()
      .fin <- function() {
        shiny::removeNotification(session$ns("icd_progress"))
        duree <- if (!is.null(shiny::isolate(icd_run_start()))) {
          as.numeric(difftime(Sys.time(), shiny::isolate(icd_run_start()),
                              units = "secs"))
        } else 0
        icd_run_start(NULL); icd_run_msg(NULL)
        duree
      }
      result <- tryCatch(
        icd_task$result(),
        error = function(e) {
          if (inherits(e, "shiny.silent.error")) stop(e)
          if (isTRUE(shiny::isolate(icd_result_consumed()))) return(NULL)
          icd_result_consumed(TRUE)
          .fin()
          .cleanup_progress_file(icd_progress_path(), archive = TRUE)
          icd_progress_path(NULL)
          shiny::showNotification(
            .monitoring_run_error_msg(conditionMessage(e), i18n, "icd_error"),
            id = session$ns("icd_error"), type = "error", duration = 10)
          force_unlock_icd(FALSE)
          NULL
        }
      )
      if (is.null(result)) return()
      if (isTRUE(shiny::isolate(icd_result_consumed()))) return()
      icd_result_consumed(TRUE)
      duree <- .fin()
      .cleanup_progress_file(icd_progress_path())
      icd_progress_path(NULL)
      force_unlock_icd(FALSE)
      if (identical(result$status, "cancelled")) {
        shiny::showNotification(
          i18n$t("icd_cancelled"), id = session$ns("icd_cancelled"),
          type = "warning", duration = 8)
        return()
      }
      shiny::showNotification(
        sprintf(i18n$t("icd_complete"),
                as.integer(result$n_pixels_icd %||% 0L), format_elapsed(duree)),
        id = session$ns("icd_complete"), type = "message", duration = 8)
      .source_s2_notifier_projet("icd", shiny::isolate(app_state$current_project),
                                 result$zone_id %||% suppressWarnings(shiny::isolate(fordead_zone_id())),
                                 i18n)
      icd_refresh(icd_refresh() + 1L)
    })

    # v0.43.3 - Plan de validation : 2 instances mode-driven (FAST +
    # FORDEAD), source figee par instance. Symetrique avec les couples
    # Alertes/Carte FAST/FORDEAD. Threading des reactives sidebar (zone,
    # mode, thresholds, dates) identique pour les deux ; chaque instance
    # ne consomme que ce dont elle a besoin (source FAST -> thresholds +
    # dates pour compute_fast_alert_mask ; source FORDEAD -> ignore les
    # thresholds car le mask FORDEAD est deja sur disque).
    validation_sampling_fast_ret <- mod_validation_sampling_server(
      "validation_sampling_fast",
      app_state    = app_state,
      zone_id_r    = shiny::reactive(input$zone_fast),
      # Zone du calcul FAST (`_tot`) ; `zone_id_r` reste la strate qui borne le tirage.
      run_zone_id_r = fast_run_zone_id,
      mode_r       = shiny::reactive(input$mode),
      # v0.52.14 - `index` suit le choix utilisateur cote Alertes FAST
      # (via le reactive exporte `fast_alerts_ret$index_r`), pour que le
      # plan de validation FAST utilise le meme indice que ce que
      # l'utilisateur voit dans l'onglet Alertes FAST.
      thresholds_r = shiny::reactive(c(
        list(index = fast_alerts_ret$index_r() %||% "NDVI"),
        fast_params_r()
      )),
      date_range_r = shiny::reactive(input$date_range),
      # Reutilise la definition de tendance d'Alertes FAST (mois / annees
      # min / alpha) - pas de duplication des controles dans la sidebar.
      trend_params_r = fast_alerts_ret$trend_params_r,
      source_fixed = "FAST"
    )

    validation_sampling_fordead_ret <- mod_validation_sampling_server(
      "validation_sampling_fordead",
      app_state    = app_state,
      zone_id_r    = shiny::reactive(input$zone_fordead),
      mode_r       = shiny::reactive(input$mode),
      # v0.52.14 - FORDEAD validation_sampling n'utilise pas
      # `read_fast_alert_raster` (sa source de mask est FORDEAD sur
      # disque, pas FAST). On laisse `index = "NDVI"` en valeur par
      # defaut au cas ou le code aval y accede.
      thresholds_r = shiny::reactive(c(list(index = "NDVI"), fast_params_r())),
      # Le plan de validation FORDEAD doit utiliser la periode d'OBSERVATION
      # FORDEAD (`dates_observation`), pas le `date_range` du Diagnostic FAST.
      date_range_r = shiny::reactive(input$dates_observation),
      source_fixed = "FORDEAD"
    )

    # spec 021 (L6 G4) - Plan de validation RECONFORT (feuillus). Source
    # fixe RECONFORT ; thresholds inoffensif (RECONFORT lit son masque
    # categoriel sur disque, n'utilise pas les parametres FAST).
    validation_sampling_reconfort_ret <- mod_validation_sampling_server(
      "validation_sampling_reconfort",
      app_state    = app_state,
      zone_id_r    = shiny::reactive(input$zone_reconfort),
      mode_r       = shiny::reactive(input$mode),
      thresholds_r = shiny::reactive(list(index = "NDVI")),
      # La periode d'observation RECONFORT est l'annee S2 (`reconfort_s2_year`,
      # feuillus - un millesime). On la traduit en plage 01/01 -> 31/12 de
      # cette annee pour `generate_validation_plan`, plutot que le
      # `date_range` du Diagnostic FAST.
      date_range_r = shiny::reactive({
        y <- suppressWarnings(as.integer(input$reconfort_s2_year))
        if (length(y) != 1L || is.na(y)) return(NULL)
        c(as.Date(sprintf("%d-01-01", y)), as.Date(sprintf("%d-12-31", y)))
      }),
      source_fixed = "RECONFORT"
    )

    # Mission 116 - Plan de validation ICD : niveau de l'ICD de l'annee choisie
    # dans l'onglet ICD, lu sur la zone `_tot` (celle du calcul), comme la carte.
    validation_sampling_icd_ret <- mod_validation_sampling_server(
      "validation_sampling_icd",
      app_state    = app_state,
      zone_id_r    = shiny::reactive(input$zone_icd),
      run_zone_id_r = shiny::reactive(icd_zone_id()),
      mode_r       = shiny::reactive(input$mode),
      thresholds_r = shiny::reactive(list(index = "NDVI")),
      date_range_r = shiny::reactive(NULL),
      source_fixed = "ICD",
      icd_annee_r      = icd_map_ret$annee,
      icd_result_dir_r = icd_map_ret$result_dir
    )

    list(
      zones                       = zones,
      fast_task                   = fast_task,
      fordead_task                = fordead_task,
      validity                    = validity,
      pixel_map                   = pixel_map_ret,
      fast_alerts                 = fast_alerts_ret,
      fordead_map                 = fordead_map_ret,
      validation_sampling_fast    = validation_sampling_fast_ret,
      validation_sampling_fordead = validation_sampling_fordead_ret,
      validation_sampling_reconfort = validation_sampling_reconfort_ret,
      validation_sampling_icd     = validation_sampling_icd_ret
    )
  })
}


# ---- Internal --------------------------------------------------------

# Resolve the absolute path where the async worker will write its
# `progress.json`. Returns NULL when no project is loaded - in that
# case the persistent "Ingestion en cours..." toast just stays put
# without per-scene refresh (the worker still completes successfully,
# we just have no progress channel).
.resolve_progress_path <- function(project, filename) {
  if (is.null(project) || is.null(project$path)) return(NULL)
  data_dir <- file.path(project$path, "data")
  if (!dir.exists(data_dir)) {
    tryCatch(
      dir.create(data_dir, recursive = TRUE, showWarnings = FALSE),
      error = function(e) NULL
    )
  }
  normalizePath(file.path(data_dir, filename),
                winslash = "/", mustWork = FALSE)
}

# v0.85.2.9000 - Detecte l'etat d'une ingestion FAST a partir des seuls
# fichiers disque (sentinelle `ingest_run.json` + `ingest_progress.json`),
# independamment de toute session Shiny. Permet a une instance relancee
# de savoir si un worker tourne encore (deconnexion navigateur) ou s'il
# est mort en cours de route (process R redemarre).
#
# Liveness fondee sur la FRAICHEUR (mtime) des fichiers de progression -
# robuste cross-host/container (contrairement au PID, non verifiable au
# travers d'un redemarrage de process). `freshness_sec` : au-dela de ce
# silence, le worker est repute mort.
#
# Retour : `list(state, ...)` avec `state` dans
#   "none"        - pas de sentinelle, ou pas de projet sur disque
#   "running"     - sentinelle "running" + progress frais (< freshness)
#   "interrupted" - sentinelle "running" mais progress perime (worker mort)
#   "finished"    - sentinelle terminale (done / error / cancelled)
# Les etats "running"/"interrupted" portent aussi `tile_cur`/`tile_tot`
# (dernier event de progression) et le contenu `sentinel`.
.detect_ingest_state <- function(project, freshness_sec = 90) {
  sp <- .resolve_progress_path(project, "ingest_run.json")
  if (is.null(sp)) return(list(state = "none"))
  sentinel <- .read_ingest_sentinel(sp)
  if (is.null(sentinel) || is.null(sentinel$status)) {
    return(list(state = "none"))
  }
  if (!identical(as.character(sentinel$status), "running")) {
    return(list(state = "finished", sentinel = sentinel))
  }
  pp  <- .resolve_progress_path(project, "ingest_progress.json")
  ndj <- if (!is.null(pp)) sub("\\.json$", ".ndjson", pp) else NULL
  mtimes <- numeric(0)
  for (f in c(pp, ndj, sp)) {
    if (!is.null(f) && file.exists(f)) {
      mtimes <- c(mtimes, as.numeric(file.info(f)$mtime))
    }
  }
  last <- if (length(mtimes)) max(mtimes) else NA_real_
  age  <- if (is.finite(last)) as.numeric(Sys.time()) - last else Inf
  tile_cur <- NA_integer_
  tile_tot <- NA_integer_
  if (!is.null(pp) && file.exists(pp)) {
    prog <- tryCatch(jsonlite::read_json(pp, simplifyVector = TRUE),
                     error = function(e) NULL)
    if (!is.null(prog)) {
      tile_cur <- suppressWarnings(as.integer(prog$completed %||% prog$i %||% NA))
      tile_tot <- suppressWarnings(as.integer(prog$total     %||% prog$n %||% NA))
    }
  }
  state <- if (is.finite(age) && age < freshness_sec) "running" else "interrupted"
  list(state = state, sentinel = sentinel, age = age,
       tile_cur = tile_cur, tile_tot = tile_tot)
}

# v0.55.0 - Helper unique pour le chemin du cache D6 FAST alert
# (spec 017 + spec 018 nemeton). Utilise a 3 endroits :
# (1) `mod_monitoring.R::fast_task$invoke()` pour `prewarm_mask_cache_dir`
# (2) `mod_monitoring_fast_alerts.R::raster_r()` pour `result_cache_dir`
# (3) `mod_validation_sampling.R` pour la previsualisation
# Il est CRITIQUE que les 3 utilisent le meme chemin, sinon le hash D6
# est calcule/lu a des endroits differents et le cache rate.
# Mission 109 : le dossier est celui de la source (`fast_alert_<source>`), jamais
# l'ancien `fast_alert`. `source_s2` : source de FAST pour ce projet
# (`.source_s2_declaree("fast", choix)`). Ne cree rien.
.fast_alert_cache_dir <- function(project_path, source_s2) {
  .source_s2_dossier_de(project_path, "fast_alert", source_s2)
}

# v0.57.0 - Helper parallele pour le cache des MASKS d'alerte
# discretises en quartiles 0-4 (spec 017 D1-D2 nemeton@v0.55.0+).
# `nemeton::compute_fast_alert_mask(..., mask_cache_dir = ...)` persiste
# un TIF categoriel 0-4 sous ce chemin. Distinct du cache du raster
# continu (`.fast_alert_cache_dir()`) car ce sont 2 produits differents :
#   * continu = score d'intensite du deficit NDVI/NBR (read_fast_alert_raster)
#   * mask    = classe de severite quartilee 0-4 (compute_fast_alert_mask)
# Mission 109 : `fast_alert_mask_<source>`, le dossier que migre le coeur.
.fast_alert_mask_cache_dir <- function(project_path, source_s2) {
  .source_s2_dossier_de(project_path, "fast_alert_mask", source_s2)
}

# Best-effort acquisition date (Date) parsed from a Sentinel-2 scene id
# (the cache subdir name). S2 product ids embed the datetime as
# YYYYMMDDTHHMMSS, so the first 8-digit run is the acquisition date.
# Returns NA when no plausible date token is found. Used by the
# date-windowed COG reprime to spare FORDEAD's out-of-window scenes.
.s2_scene_date_from_id <- function(scene_id) {
  m <- regmatches(scene_id, regexpr("[0-9]{8}", scene_id))
  if (!length(m) || !nzchar(m)) return(as.Date(NA))
  as.Date(m, format = "%Y%m%d")
}

# Resolve the Sentinel-2 band cache directory for the current project.
# Returns NULL when no project is loaded (no path = no cache, nemeton
# falls back to its in-memory legacy path).
#
# Layout (NMT cache convention, aligned with lidar_mnh / lidar_mnt /
# opencanopy/ already used by mod_sampling), one folder per source since
# mission 108/109 :
#
#   <project>/cache/layers/sentinel2_sen2cor/   (ou sentinel2_theia)
#     S2A_MSIL2A_20240515.../
#       B04.tif
#       B08.tif
#       B12.tif
#
# `methode` : la methode dont on veut le cache ("fast", "fordead", "icd") ; la
# source est le choix du projet, sinon le defaut de la methode. Le dossier n'est
# cree que par un LANCEMENT (`creer = TRUE`) : lire (affichage, indice) ne
# fabrique jamais un dossier de source, un dossier vide fausserait la lecture.
.resolve_s2_cache_dir <- function(project, methode = "fast", creer = FALSE) {
  if (is.null(project) || is.null(project$path)) return(NULL)
  # Les bandes sont un seul cache (`sentinel2_<source>`) ; `methode` decide de la
  # source (defaut de FAST, FORDEAD ou ICD : Sen2Cor).
  cache_dir <- .source_s2_dossier_de(
    project$path, "fast",
    .source_s2_declaree(methode, project_source_s2(project$metadata)))
  if (isTRUE(creer) && !dir.exists(cache_dir)) {
    tryCatch(
      dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE),
      error = function(e) NULL
    )
  }
  normalizePath(cache_dir, winslash = "/", mustWork = FALSE)
}

# v0.71.1 - Helper pour resoudre l'output_dir des runs FORDEAD.
# Avant ce bump, `nemeton::run_fordead_dieback()` utilisait son
# defaut `tempfile(\"fordead_\")` -> outputs intermediaires (training,
# masks bruts, calibration) ecrits dans /tmp puis supprimes a la
# fin (`keep_output = FALSE`). Desormais, on force l'output sous
# `<projet>/cache/layers/fordead_<source>/output_zone_<id>` (mission 109) :
#   - Plus de pollution /tmp.
#   - Outputs preserves (`keep_output = TRUE`) -> inspection possible.
#   - **Per-zone**, ecrase a chaque relance -> taille bornee
#     (50-200 Mo par zone, pas multiplie par run).
# Appele au lancement : le dossier est cree.
.resolve_fordead_output_dir <- function(project, zone_id) {
  if (is.null(project) || is.null(project$path)) return(NULL)
  zid <- suppressWarnings(as.integer(zone_id))
  if (length(zid) != 1L || is.na(zid)) return(NULL)
  out_dir <- file.path(
    .source_s2_dossier_methode("fordead", project$path,
                               project_source_s2(project$metadata)),
    sprintf("output_zone_%d", zid))
  if (!dir.exists(out_dir)) {
    tryCatch(
      dir.create(out_dir, recursive = TRUE, showWarnings = FALSE),
      error = function(e) NULL
    )
  }
  normalizePath(out_dir, winslash = "/", mustWork = FALSE)
}

# Load the project's BD Foret V2 cache for the G3 validity check
# (v0.37.0). nemeton@v0.26.0 accepts `bdforet =` on
# `check_fordead_validity()` and derives the dominant species per
# parcel via `enrich_parcels_bdforet()` when the UGFs don't carry an
# essence column. The cache file is written by `download_ign_bdforet()`
# during the indicator compute phase
# (cf. `R/service_compute.R:1308`).
#
# Returns NULL when the project isn't loaded, no path, or the cache
# isn't built yet - caller treats NULL as "skip species check",
# matching nemeton@v0.25.9 behavior.
.load_project_bdforet <- function(project) {
  if (is.null(project) || is.null(project$path)) return(NULL)
  gpkg <- file.path(project$path, "cache", "layers", "bdforet.gpkg")
  if (!file.exists(gpkg)) return(NULL)
  tryCatch(
    sf::st_read(gpkg, quiet = TRUE),
    error = function(e) {
      cli::cli_warn(
        ".load_project_bdforet failed for {.path {gpkg}}: {conditionMessage(e)}"
      )
      NULL
    }
  )
}

# Best-effort removal of the progress.json file (and its .tmp sibling
# if the worker was interrupted mid-write). Errors are swallowed -
# leaving a stale file behind is harmless because the next invoke
# clears it before firing.
#
# v0.70.0 - Etend aussi au NDJSON append-only (brief logs FAST
# propres). Le path NDJSON est derive du JSON (cf. writer cote
# `service_monitoring.R::.build_progress_writer`).
# v0.143.15 - `archive = TRUE` sur les chemins d'ECHEC.
#
# Le NDJSON est la seule trace structuree d'un run : une ligne par item,
# une par phase, du debut a la fin. L'effacer sur le chemin d'erreur
# detruisait la preuve a la seconde ou elle devenait utile. Constate sur
# Couchey le 2026-09-03 : RECONFORT echoue apres 20 h 19 (`exit 1`), et il ne
# restait ni le NDJSON de 203 items ni le message de l'enfant - la sortie de
# celui-ci part par ailleurs dans le `/dev/null` du worker `future` (cf. le
# brief coeur `specs/BRIEF-nemeton-trace-enfant-plafonne.md`). Le diagnostic a
# du etre reconstitue depuis les fichiers laisses par IOTA2.
#
# Sur SUCCES et sur ANNULATION on efface comme avant : il n'y a rien a
# comprendre, et l'annulation est un geste delibere de l'utilisateur.
# Toasts PERSISTANTS de progression (`duration = NULL`, sans bouton de
# fermeture) des chaines sante, par mode. Source unique de la liste : l'arret,
# l'annulation, l'erreur et la fin d'un run passent tous par
# `.retirer_toasts_progression()`, au lieu de repeter chacun sa boucle
# `removeNotification()` (mission 072 : `reconfort_progress` restait a l'ecran,
# chrono vivant, apres l'arret de " Tout calculer ").
.TOASTS_PROGRESSION <- list(
  fast      = c("ingest_progress", "ingest_band_failed", "ingest_pc_token",
                "ingest_error", "ingest_warns", "ingest_zero",
                "ingest_success", "ingest_cache_lookup",
                "fast_prewarm_progress"),
  fordead   = c("fordead_progress", "fordead_error", "fordead_success",
                "fordead_warns"),
  reconfort = c("reconfort_progress", "reconfort_error",
                "reconfort_complete", "reconfort_cancelled"),
  icd       = c("icd_progress", "icd_error", "icd_complete", "icd_cancelled")
)

# Retire les toasts de progression d'un mode (`fast`, `fordead`, `reconfort`)
# ou de tous (`mode = NULL`). `session` porte `ns()`. Effet de bord seul.
.retirer_toasts_progression <- function(session, mode = NULL) {
  ids <- if (is.null(mode)) unlist(.TOASTS_PROGRESSION, use.names = FALSE)
         else .TOASTS_PROGRESSION[[mode]]
  for (nid in ids) shiny::removeNotification(session$ns(nid))
  invisible(ids)
}

# Un evenement de progression PERSISTANT (celui qui pose ou rafraichit le toast
# a chrono) est-il a ignorer ? Oui quand l'appelant fournit `est_actif` et que
# le run n'est plus actif : le processus asynchrone peut emettre encore apres
# l'arret, et un toast ne doit pas reapparaitre pour un calcul arrete. Les
# evenements terminaux (complete, cancelled, error) passent toujours.
.evenement_tardif <- function(est_actif, current, persistants) {
  is.function(est_actif) && !isTRUE(est_actif()) && current %in% persistants
}

.cleanup_progress_file <- function(path, archive = FALSE) {
  if (is.null(path)) return(invisible(NULL))
  ndjson <- if (grepl("\\.json$", path)) {
    sub("\\.json$", ".ndjson", path)
  } else {
    paste0(path, ".ndjson")
  }
  # Le `.tmp` est un artefact d'ecriture atomique : jamais d'interet, meme
  # en echec.
  tryCatch(unlink(paste0(path, ".tmp")), error = function(e) invisible(NULL))

  if (!isTRUE(archive)) {
    tryCatch(unlink(c(path, ndjson)), error = function(e) invisible(NULL))
    return(invisible(NULL))
  }

  suffixe <- format(Sys.time(), "%Y%m%d-%H%M%S")
  garde <- character(0)
  for (f in c(path, ndjson)) {
    if (!file.exists(f)) next
    cible <- paste0(f, ".failed-", suffixe)
    ok <- tryCatch(file.rename(f, cible), error = function(e) FALSE)
    # Un renommage refuse (volume different, droits) ne doit pas laisser le
    # fichier en place : le prochain run le relirait comme s'il etait le sien.
    if (isTRUE(ok)) garde <- c(garde, cible)
    else tryCatch(unlink(f), error = function(e) invisible(NULL))
  }
  if (length(garde) > 0L) {
    cli::cli_alert_info("Trace du run en echec conservee : {.file {garde}}")
    .prune_run_traces(c(path, ndjson))
  }
  invisible(NULL)
}

# Bornage des archives : cinq par fichier de base. Sans cela, chaque echec
# laisse un depot de plus dans le repertoire projet de l'utilisateur, sans
# limite - on remplacerait un probleme de diagnostic par un probleme de
# menage.
#
# v0.143.16 - `motif` : deux familles de traces se bornent de la meme facon,
# les `.failed-<ts>` (NDJSON archive a l'echec) et les `.prev-<ts>` (log de
# l'enfant plafonne, tourne au demarrage du run suivant).
.prune_run_traces <- function(bases, keep = 5L, motif = ".failed-*") {
  for (b in unique(bases)) {
    archives <- Sys.glob(paste0(b, motif))
    if (length(archives) <= keep) next
    # Les suffixes sont horodates en `%Y%m%d-%H%M%S` : l'ordre lexicographique
    # EST l'ordre chronologique, pas besoin de `file.info()`.
    # `sort(decreasing)` met les plus recentes en tete ; on jette la queue.
    trop <- sort(archives, decreasing = TRUE)[-seq_len(keep)]
    tryCatch(unlink(trop), error = function(e) invisible(NULL))
  }
  invisible(NULL)
}

# Make backend warning strings readable in a Shiny toast (v0.36.4).
#
# Sentinel-2 STAC + Microsoft Planetary Computer warnings can carry
# huge presigned SAS-token URLs (~400+ chars of `?st=...&se=...&sp=...&
# sv=...&sr=...&skoid=...&sktid=...&skt=...&ske=...&sks=...&skv=...&sig=...`) which
# turn the toast into a wall of text and obscure the useful part
# (HTTP status, scene id, reason). We strip those URLs to a short
# placeholder and hard-cap each warning at ~200 chars.
#
# Returns a character vector of the same length as `warns` (we
# don't dedupe/aggregate at this layer - the caller can collapse
# with " ; " to keep one entry per scene).
.summarize_backend_warnings <- function(warns, max_per_warning = 200L) {
  if (!length(warns)) return(character(0))
  vapply(as.character(warns), function(w) {
    if (is.na(w) || !nzchar(w)) return("")
    # Collapse the long Azure / STAC URL to a tiny placeholder.
    w <- gsub("https?://\\S+", "<URL>", w, perl = TRUE)
    # Whitespace normalize so multi-line warnings fit one line.
    w <- gsub("\\s+", " ", w, perl = TRUE)
    w <- trimws(w)
    if (nchar(w) > max_per_warning) {
      w <- paste0(substr(w, 1L, max_per_warning - 1L), "\u2026")
    }
    w
  }, character(1), USE.NAMES = FALSE)
}

# Console mirror for an ingestion progress event. Called once per
# event from the reactivePoll observer (which itself only fires on
# mtime change), so we get exactly one line per scene without
# duplicates. We don't reuse the toast text verbatim because the
# console has more room for the extra fields nemeton emits
# (obs_date, cloud_pct).
.log_ingest_event <- function(ev, status, i_val, n_val, scene) {
  if (identical(status, "starting")) {
    cli::cli_alert_info("Sentinel-2 download starting ({n_val} scene(s) to process).")
    return(invisible(NULL))
  }
  # No scene_id + 0 completed = we're between the STAC search and the
  # first actual tile. Don't pollute the console with a misleading
  # "Tuile Sentinel-2 (scene_id missing) (0/N)".
  # NOTE : cette garde teste `i_val == 0L` BRUT (semantique coeur :
  # `completed` = scenes terminees AVANT celle-ci). Le decalage 1-based
  # n'est applique qu'a l'affichage de la tuile en cours.
  if (!nzchar(scene) && i_val == 0L) {
    if (n_val > 0L) {
      cli::cli_alert_info("Sentinel-2 STAC search done: {n_val} scene(s) found.")
    } else {
      cli::cli_alert_info("Sentinel-2 STAC search in progress\u2026")
    }
    return(invisible(NULL))
  }
  # v0.70.2 - Compteur 1-based pour l'affichage (brief
  # `BRIEF-nemetonshiny-console-FAST.md`, Partie B). Le coeur emet
  # `completed = i - 1` (" scenes terminees avant celle-ci ",
  # convention spec ingest pour calculer une fraction de
  # progression). Affiche tel quel, ca donnait " Tuile 0/120 " sur
  # la 1re scene. On affiche desormais `i_val + 1` = numero de la
  # tuile EN COURS (1..total). La garde STAC ci-dessus continue a
  # utiliser `i_val` brut (0).
  tile_no <- i_val + 1L
  extras <- c(
    if (!is.null(ev$obs_date) && nzchar(as.character(ev$obs_date)))
      paste0(as.character(ev$obs_date)),
    if (!is.null(ev$cloud_pct) && is.finite(as.numeric(ev$cloud_pct)))
      sprintf("%.1f%% nuages", as.numeric(ev$cloud_pct)),
    if (!is.null(ev$source) && nzchar(as.character(ev$source)))
      paste0("source=", as.character(ev$source))
  )
  suffix <- if (length(extras)) sprintf(" \u2014 %s", paste(extras, collapse = ", ")) else ""
  if (identical(status, "scene_error")) {
    cli::cli_alert_warning(
      "Tuile Sentinel-2 {scene} ({tile_no}/{n_val}) \u2014 erreur{suffix}"
    )
  } else {
    cli::cli_alert_info(
      "Tuile Sentinel-2 {scene} ({tile_no}/{n_val}){suffix}"
    )
  }
  invisible(NULL)
}

# Console mirror for a Sentinel-2 band-level event
# (`s2:band_cached` / `s2:band_fetched` emitted by nemeton@v0.21.3+).
# Stays out of the toast - the scene-level event drives the UI - but
# we log each band so a developer following along in the terminal
# sees cache hits vs fresh downloads, which is the most useful info
# for diagnosing why a run is slow or large on disk.
.log_band_event <- function(ev, current_phase) {
  band  <- as.character(ev$band %||% "?")
  scene <- as.character(ev$scene_id %||% "")
  scene_short <- if (nzchar(scene)) substr(scene, 1L, 24L) else "(?)"
  if (identical(current_phase, "s2:band_cached")) {
    cli::cli_alert_info(
      "  \u2937 Bande {band} (cache) \u2014 sc\u00e8ne {scene_short}\u2026"
    )
  } else {
    cli::cli_alert_info(
      "  \u2937 Bande {band} (t\u00e9l\u00e9chargement) \u2014 sc\u00e8ne {scene_short}\u2026"
    )
  }
  invisible(NULL)
}

# i18n label for a FORDEAD phase name. Looks up the
# `monitoring_fordead_phase_<name>` key; if missing, returns a
# humanized Title-Cased version of the raw name so a new phase
# emitted by a future nemeton release still shows readably without
# requiring an app update.
.fordead_phase_label <- function(phase_name, i18n) {
  if (!nzchar(phase_name)) return("")
  key <- paste0("monitoring_fordead_phase_", phase_name)
  if (i18n$has(key)) {
    return(i18n$t(key))
  }
  tools::toTitleCase(gsub("_", " ", phase_name, fixed = TRUE))
}

# Dispatcher for the FORDEAD progress event stream emitted by
# nemeton@v0.22.5+. Extracted from the observe() body in
# mod_monitoring_server so it can be unit-tested directly with a
# fake session + i18n object (no reactivePoll plumbing needed).
#
# `ev`      : list parsed from the worker's JSON progress file.
# `session` : the moduleServer session (used for ns() + side-effect
#             notifications). Tests pass a stub list(ns = identity).
# `i18n`    : the get_i18n() translator.
# `start`   : run start time (POSIXct) for the unified ticking chrono, or
#             NULL to render without a chrono (tests / legacy callers).
# `on_msg`  : optional setter (a reactiveVal) recording the current running
#             label so the per-second ticker can re-render it ; set to NULL
#             on terminal events (complete/error) so the ticker stops.
#
# Side effects only (showNotification / removeNotification). Returns
# invisible NULL.
.fordead_handle_progress_event <- function(ev, session, i18n,
                                           start = NULL, on_msg = NULL) {
  current <- as.character(ev$current %||% "")

  if (identical(current, "fordead:start")) {
    # Silent - the disabled "Lancer" button is enough feedback.
    return(invisible(NULL))
  }

  if (identical(current, "fordead:phase")) {
    phase_name <- as.character(ev$phase_name %||% "")
    completed  <- as.integer(ev$completed   %||% 0L)
    total      <- as.integer(ev$total       %||% 0L)
    label <- .fordead_phase_label(phase_name, i18n)
    msg <- i18n$t("monitoring_fordead_phase_progress",
                  n = completed + 1L, total = total, label = label)
    .log_fordead_event(ev, "running", completed, total, phase_name)
    if (is.function(on_msg)) on_msg(msg)
    shiny::showNotification(
      .monitoring_spinning_msg(msg, start),
      id          = session$ns("fordead_progress"),
      type        = "message",
      duration    = NULL,
      closeButton = FALSE
    )
    return(invisible(NULL))
  }

  if (identical(current, "fordead:phase_done")) {
    phase_name <- as.character(ev$phase_name %||% "")
    label <- .fordead_phase_label(phase_name, i18n)
    msg <- i18n$t("monitoring_fordead_phase_done", label = label)
    shiny::showNotification(
      msg,
      id       = session$ns("fordead_phase_done"),
      type     = "default",
      duration = 1.5
    )
    return(invisible(NULL))
  }

  if (identical(current, "fordead:complete")) {
    n_alerts <- as.integer(ev$n_alerts_inserted %||% 0L)
    duration <- as.numeric(ev$duration_sec     %||% 0)
    msg <- i18n$t("monitoring_fordead_complete",
                  n = n_alerts, duree = format_elapsed(duration))
    if (is.function(on_msg)) on_msg(NULL)   # stoppe le ticker chrono
    shiny::removeNotification(session$ns("fordead_progress"))
    shiny::showNotification(
      msg,
      id       = session$ns("fordead_complete"),
      type     = "message",
      duration = 8
    )
    return(invisible(NULL))
  }

  if (identical(current, "fordead:error")) {
    phase_name <- as.character(ev$phase_name    %||% "")
    err_msg    <- as.character(ev$error_message %||% "")
    msg <- i18n$t("monitoring_fordead_error",
                  phase = phase_name, msg = err_msg)
    if (is.function(on_msg)) on_msg(NULL)   # stoppe le ticker chrono
    shiny::removeNotification(session$ns("fordead_progress"))
    shiny::showNotification(
      msg,
      id          = session$ns("fordead_error"),
      type        = "error",
      duration    = NULL,
      closeButton = TRUE
    )
    return(invisible(NULL))
  }

  # ----- Legacy fallback (pre-v0.22.5 nemeton payloads) -------------
  # Same logic as before v0.32.0 - keeps the UI alive if the worker
  # emits the older status/phase shape.
  status <- ev$status %||% "running"
  if (identical(status, "done")) return(invisible(NULL))
  phase <- as.character(ev$current %||% ev$phase %||% ev$scene_id %||% "")
  i_val <- as.integer(ev$completed %||% ev$i %||% 0L)
  n_val <- as.integer(ev$total     %||% ev$n %||% 0L)
  msg <- if (identical(status, "starting") || !nzchar(phase)) {
    i18n$t("monitoring_health_starting")
  } else if (n_val > 0L) {
    sprintf(i18n$t("monitoring_health_phase_fmt"),
            phase, i_val, n_val)
  } else {
    sprintf(i18n$t("monitoring_health_phase_simple_fmt"), phase)
  }
  .log_fordead_event(ev, status, i_val, n_val, phase)
  if (is.function(on_msg)) on_msg(msg)
  shiny::showNotification(
    .monitoring_spinning_msg(msg, start),
    id          = session$ns("fordead_progress"),
    type        = if (identical(status, "phase_error")) "warning" else "message",
    duration    = NULL,
    closeButton = FALSE
  )
  invisible(NULL)
}

# Per-phase label for RECONFORT (mirror of .fordead_phase_label). The
# core emits phase_name dans {env, model, mask, tiles, ingest, stage,
# mapprod, collect, postprocess, persist} - each has an i18n key
# `monitoring_reconfort_phase_<name>` ; an unknown name falls back to a
# Title-Cased version of the raw key.
# Statut de chaine d'un moteur Sante, a partir de l'etat de l'ExtendedTask et
# du fait que le resultat porte `status = "cancelled"`.
#
# Extrait en fonction PURE parce que l'observateur qui l'utilise tourne sur
# trois vraies `ExtendedTask` : la decision, elle, se teste sans session ni
# tache. Les trois moteurs partagent cette table.
#
#   tache "error"                      -> "error"
#   tache "success" + resultat annule  -> "cancelled"
#   tache "success"                    -> "ok"
#
# @param task_status Character. `ExtendedTask$status()`.
# @param annule Logical. Le resultat porte-t-il `status = "cancelled"` ?
# @return Un element de `PIPELINE_STATUSES`.
# @noRd
.sante_pipeline_statut <- function(task_status, annule = FALSE) {
  if (!identical(task_status, "success")) return("error")
  if (isTRUE(annule)) return("cancelled")
  "ok"
}


.reconfort_phase_label <- function(phase_name, i18n) {
  if (!nzchar(phase_name)) return("")
  key <- paste0("monitoring_reconfort_phase_", phase_name)
  if (i18n$has(key)) return(i18n$t(key))
  tools::toTitleCase(gsub("_", " ", phase_name, fixed = TRUE))
}

# Dispatcher for the RECONFORT progress event stream emitted by
# nemeton::run_reconfort_dieback() (events `reconfort:start|phase|
# complete|cancelled|error`). Mirror of .fordead_handle_progress_event ; testable
# directly with a fake session + i18n. Side effects only. `start` / `on_msg`
# alimentent le chrono unifie (cf. .fordead_handle_progress_event).
.reconfort_handle_progress_event <- function(ev, session, i18n,
                                              start = NULL, on_msg = NULL,
                                              est_actif = NULL) {
  current <- as.character(ev$current %||% "")

  # Evenement tardif d'un run arrete : ni toast, ni chrono (mission 072).
  if (.evenement_tardif(est_actif, current,
                        c("reconfort:phase", "reconfort:ingest_listed",
                          "reconfort:ingest_item"))) {
    return(invisible(NULL))
  }

  if (identical(current, "reconfort:start")) {
    return(invisible(NULL))  # silent - disabled button is enough
  }

  if (identical(current, "reconfort:phase")) {
    phase_name <- as.character(ev$phase_name %||% "")
    completed  <- as.integer(ev$completed   %||% 0L)
    total      <- as.integer(ev$total       %||% 0L)
    label <- .reconfort_phase_label(phase_name, i18n)
    msg <- i18n$t("monitoring_reconfort_phase_progress",
                  n = completed + 1L, total = total, label = label)
    if (is.function(on_msg)) on_msg(msg)
    shiny::showNotification(
      .monitoring_spinning_msg(msg, start),
      id          = session$ns("reconfort_progress"),
      type        = "message",
      duration    = NULL,
      closeButton = FALSE
    )
    return(invisible(NULL))
  }

  if (identical(current, "reconfort:ingest_listed")) {
    total <- as.integer(ev$total %||% 0L)
    msg <- i18n$t("monitoring_reconfort_ingest_listed", total = total)
    if (is.function(on_msg)) on_msg(msg)
    shiny::showNotification(
      .monitoring_spinning_msg(msg, start),
      id          = session$ns("reconfort_progress"),
      type        = "message",
      duration    = NULL,
      closeButton = FALSE
    )
    return(invisible(NULL))
  }

  if (identical(current, "reconfort:ingest_item")) {
    n     <- as.integer(ev$completed %||% 0L)
    total <- as.integer(ev$total     %||% 0L)
    step  <- as.character(ev$step %||% "")
    date  <- as.character(ev$item_date %||% "")
    step_key <- switch(step,
      download = "monitoring_reconfort_step_download",
      crop     = "monitoring_reconfort_step_crop",
      done     = "monitoring_reconfort_step_done",
      cached   = "monitoring_reconfort_step_cached",
      failed   = "monitoring_reconfort_step_failed",
      NULL)
    step_lbl <- if (is.null(step_key)) step else i18n$t(step_key)
    detail <- if (nzchar(date) && !identical(date, "NA")) {
      paste0(step_lbl, " \u00b7 ", date)
    } else step_lbl
    msg <- i18n$t("monitoring_reconfort_ingest_item",
                  n = n, total = total, detail = detail)
    if (is.function(on_msg)) on_msg(msg)
    shiny::showNotification(
      .monitoring_spinning_msg(msg, start),
      id          = session$ns("reconfort_progress"),
      type        = "message",
      duration    = NULL,
      closeButton = FALSE
    )
    return(invisible(NULL))
  }

  if (identical(current, "reconfort:complete")) {
    n_alerts <- as.integer(ev$n_alerts     %||% ev$n_alerts_inserted %||% 0L)
    duration <- as.numeric(ev$duration_sec %||% 0)
    if (is.function(on_msg)) on_msg(NULL)   # stoppe le ticker chrono
    shiny::removeNotification(session$ns("reconfort_progress"))
    shiny::showNotification(
      i18n$t("monitoring_reconfort_complete",
             n = n_alerts, duree = format_elapsed(duration)),
      id       = session$ns("reconfort_complete"),
      type     = "message",
      duration = 8
    )
    return(invisible(NULL))
  }

  # Emis par le coeur (>= 0.196.0) quand le flag cooperatif est vu a une
  # frontiere de phase. `phase_name` porte la derniere phase TERMINEE.
  #
  # Cet evenement et le resultat (`status = "cancelled"`) disent la meme
  # chose et arrivent tous deux : ils partagent donc l'id de notification
  # `reconfort_cancelled`, pour que l'un remplace l'autre au lieu de
  # s'empiler.
  if (identical(current, "reconfort:cancelled")) {
    if (is.function(on_msg)) on_msg(NULL)   # stoppe le ticker chrono
    shiny::removeNotification(session$ns("reconfort_progress"))
    shiny::showNotification(
      i18n$t("monitoring_reconfort_cancelled",
             label = .reconfort_phase_label(
               as.character(ev$phase_name %||% ""), i18n)),
      id       = session$ns("reconfort_cancelled"),
      type     = "warning",
      duration = 8
    )
    return(invisible(NULL))
  }

  if (identical(current, "reconfort:error")) {
    err_msg <- as.character(ev$error_message %||% ev$message %||% "")
    if (is.function(on_msg)) on_msg(NULL)   # stoppe le ticker chrono
    shiny::removeNotification(session$ns("reconfort_progress"))
    shiny::showNotification(
      .monitoring_run_error_msg(err_msg, i18n, "monitoring_reconfort_error"),
      id          = session$ns("reconfort_error"),
      type        = "error",
      duration    = NULL,
      closeButton = TRUE
    )
    return(invisible(NULL))
  }

  invisible(NULL)
}

# Console mirror for a FORDEAD phase event. The payload is simpler
# than ingestion (no per-scene extras), so the line is just the
# phase name and the X/N counter when nemeton emits one.
.log_fordead_event <- function(ev, status, i_val, n_val, phase) {
  if (identical(status, "starting") || !nzchar(phase)) {
    cli::cli_alert_info("FORDEAD diagnosis starting.")
    return(invisible(NULL))
  }
  if (identical(status, "phase_error")) {
    cli::cli_alert_warning("FORDEAD phase {phase} \u2014 erreur")
    return(invisible(NULL))
  }
  if (n_val > 0L) {
    cli::cli_alert_info("FORDEAD phase {phase} ({i_val}/{n_val})")
  } else {
    cli::cli_alert_info("FORDEAD phase {phase}")
  }
  invisible(NULL)
}

# Wrap a message body with a spinning gear icon so the persistent
# toast (`duration = NULL`) shows the user that something is still
# happening. The `.nmt-spin` CSS keyframe is defined in
# `inst/app/www/css/custom.css` and is also re-used by the DB probe
# loading card (see `.monitoring_loading_card`).
# spec 008 sect.3 - Un diagnostic (RECONFORT / FORDEAD) qui depasse le plafond
# memoire est tue par SIGKILL dans son cgroup : le coeur remonte alors une erreur
# R ordinaire dont le message porte " exit 137 " (128 + 9) ou " killed ". Brut,
# ce message ne dit RIEN a l'utilisateur (" RECONFORT map production failed for
# zone 3 (exit 137) ") : on lui substitue une consigne actionnable. Tout autre
# echec garde son message d'origine, prefixe du titre du mode.
.monitoring_is_oom <- function(msg) {
  msg <- as.character(msg %||% "")
  if (!nzchar(msg)) return(FALSE)
  grepl("exit 137|\\bkilled\\b", msg, ignore.case = TRUE)
}

# Le dossier de travail RECONFORT est tenu par un processus VIVANT (verrou
# `<workdir>/.lock` du coeur, `.reconfort_lock_workdir()`) : un run precedent
# tourne encore. Le coeur l'enrobe dans " failed in its capped child process "
# suivi de la fin du journal de l'enfant ; brut, c'est une pile d'appels.
.monitoring_is_verrou_reconfort <- function(msg) {
  # `cli::cli_abort()` replie le message a 80 colonnes : " in use by\nanother
  # process " des qu'un chemin depasse ~24 caracteres. On normalise d'abord.
  msg <- gsub("[[:space:]]+", " ", paste(as.character(msg %||% ""), collapse = " "))
  if (!nzchar(msg)) return(FALSE)
  grepl("working directory", msg, fixed = TRUE) &&
    grepl("in use by another process", msg, fixed = TRUE)
}

.monitoring_run_error_msg <- function(msg, i18n, title_key) {
  msg <- as.character(msg %||% "")
  # Le message COMPLET reste en console ; la notification recoit la version
  # lisible (sans codes de terminal ni pile d'appels, avec la cause racine).
  if (nzchar(paste(msg, collapse = ""))) {
    try(cli::cli_verbatim(cli::ansi_strip(paste(msg, collapse = "\n"))), silent = TRUE)
  }
  if (!is.null(m_s2 <- .source_s2_message_erreur(msg, i18n))) {
    # Cles THEIA refusees ou absentes : renvoi vers Sources & parametres.
    htmltools::htmlEscape(m_s2)
  } else if (.monitoring_is_verrou_reconfort(msg)) {
    i18n$t("monitoring_reconfort_verrou")
  } else if (.monitoring_is_oom(msg)) {
    sprintf("%s : %s", i18n$t("monitoring_error_oom_short"),
            i18n$t("monitoring_error_oom"))
  } else {
    # showNotification() rend une chaine en HTML : tout morceau est echappe,
    # les sauts de ligne deviennent des <br> construits ici.
    lis <- strsplit(.message_erreur_lisible(msg, i18n), "\r?\n")[[1]]
    sprintf("%s : %s", htmltools::htmlEscape(i18n$t(title_key)),
            paste(htmltools::htmlEscape(lis), collapse = "<br>"))
  }
}

.monitoring_spinning_msg <- function(text, start = NULL) {
  # Cadre unifie (sablier anime + police + chrono monospace optionnel),
  # partage avec le moteur reGeneration - cf. R/utils_notif.R. `start` (POSIXct) :
  # si fourni, ajoute le chronometre " - MM:SS " qui defile.
  .running_notif_content(text, start = start)
}

# Persistent "connecting..." / "creating local SQLite..." card shown while
# the async DB probe (ExtendedTask) is running. The spinning gear icon
# uses the existing `.nmt-spin` CSS keyframe from inst/app/www/css. The
# card replaces the previous toast-based feedback (which was easy to
# miss because Shiny notifications are top-right and auto-dismiss).
.monitoring_loading_card <- function(icon = "gear-fill", title, body = NULL) {
  htmltools::tags$div(
    class = "card mb-3 border-secondary",
    htmltools::tags$div(
      class = "card-body py-3",
      htmltools::div(
        class = "d-flex align-items-center",
        htmltools::tags$span(
          class = "me-2 fs-4 nmt-spin text-secondary",
          bsicons::bs_icon(icon)
        ),
        htmltools::tags$div(
          htmltools::tags$strong(title),
          if (!is.null(body)) htmltools::tags$div(class = "text-muted small", body)
        )
      )
    )
  )
}


.monitoring_status_card <- function(icon, class, title, body = NULL) {
  htmltools::tags$div(
    class = paste("card mb-3", class),
    htmltools::tags$div(
      class = "card-body py-3",
      htmltools::div(
        class = "d-flex align-items-center",
        bsicons::bs_icon(icon, class = "me-2 fs-4"),
        htmltools::tags$div(
          htmltools::tags$strong(title),
          if (!is.null(body)) htmltools::tags$div(class = "text-muted small", body)
        )
      )
    )
  )
}

# G3 banner - used when zone is outside FORDEAD validity domain or when
# the user opts into low/medium classes (>50% FP per ONF/DSF 2024).
.monitoring_validity_banner <- function(icon, title, body = NULL) {
  htmltools::tags$div(
    class = "card border-warning mb-3",
    htmltools::tags$div(
      class = "card-body py-2",
      htmltools::div(
        class = "d-flex align-items-start",
        bsicons::bs_icon(icon, class = "me-2 fs-4 text-warning"),
        htmltools::tags$div(
          htmltools::tags$strong(title),
          if (!is.null(body)) htmltools::tags$div(class = "small", body)
        )
      )
    )
  )
}


# v0.77.0 - Surfaces (ha) + part (%) des 4 strates projet `_tot/_feu/
# _res/_mix` pour le bandeau FAST. Lit le polygone de chaque zone via
# `get_monitoring_zone_aoi()` (EPSG:2154) et calcule l'aire avec
# `sf::st_area`. Le pourcentage est relatif a la strate `_tot` (union
# de toutes les essences, surface de reference du projet).
#
# @param con DBIConnection vers la base monitoring.
# @param zones_df data.frame `(id, name)` des zones du projet courant
#   (sortie de `nemeton::find_zones_by_project`).
# @return data.frame `(strata, label_key, ha, pct)` ordonne
#   tot -> feu -> res -> mix, limite aux strates reellement presentes.
#   Lignes vides (aire incalculable) ecartees. NULL/0-row si rien.
.compute_zone_surfaces <- function(con, zones_df) {
  if (is.null(con) || is.null(zones_df) || !nrow(zones_df)) return(NULL)
  # Mappe le suffixe du nom de zone -> (strate, cle i18n du label).
  strata_map <- list(
    tot = "zone_tot", feu = "zone_feu",
    res = "zone_res", mix = "zone_mix"
  )
  rows <- lapply(names(strata_map), function(st) {
    idx <- grep(sprintf("_%s$", st), as.character(zones_df$name))
    if (!length(idx)) return(NULL)
    zid <- as.integer(zones_df$id[idx[1]])
    aoi <- tryCatch(get_monitoring_zone_aoi(con, zid),
                    error = function(e) NULL)
    if (is.null(aoi)) return(NULL)
    ha <- tryCatch(
      as.numeric(sum(sf::st_area(aoi))) / 1e4,
      error = function(e) NA_real_
    )
    if (!is.finite(ha)) return(NULL)
    data.frame(strata = st, label_key = strata_map[[st]],
               ha = ha, pct = NA_real_, stringsAsFactors = FALSE)
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(NULL)
  df <- do.call(rbind, rows)
  # Pourcentage relatif a `_tot` (toutes essences).
  tot_ha <- df$ha[df$strata == "tot"]
  if (length(tot_ha) == 1L && is.finite(tot_ha) && tot_ha > 0) {
    df$pct <- ifelse(df$strata == "tot", NA_real_, df$ha / tot_ha * 100)
  }
  df
}


#' Prune orphan zone caches of a project, best-effort
#'
#' `project_uuid` (nemeton >= 0.209.0) turns on the per-project guard: nothing
#' is pruned when the connected database knows no zone of this project - the
#' case of an app pointed at another database, where every local zone cache
#' would otherwise look orphan and be deleted.
#'
#' @param con Monitoring database connection.
#' @param project Project list (`id`, `path`).
#' @return The core result, or `NULL` on error (warned).
#' @noRd
.prune_zone_caches <- function(con, project) {
  tryCatch(
    # Mission 109 : option du coeur allumee, pour qu'il nettoie aussi les dossiers
    # `<dossier>_sen2cor` / `<dossier>_theia` (ses sous-dossiers par defaut).
    .s2_avec_dossiers(nemeton::prune_orphan_zone_caches(
      con,
      cache_root = file.path(project$path, "cache", "layers"),
      project_uuid = project$id
    )),
    error = function(e) {
      cli::cli_alert_warning("prune_orphan_zone_caches failed: {e$message}")
      NULL
    }
  )
}

#' Broadleaf tree icon for the RECONFORT tabs
#'
#' @description
#' RECONFORT watches broadleaves (oak, chestnut) while FORDEAD watches
#' conifers. Bootstrap Icons only ship conifers (`tree`, `tree-fill`), so this
#' draws a round-crowned tree in the same format as [bsicons::bs_icon()]: 1em
#' square, `currentColor`, hidden from screen readers (the tab title says it).
#'
#' @return An [htmltools::HTML] inline SVG.
#'
#' @noRd
.icone_feuillu <- function() {
  htmltools::HTML(paste0(
    '<svg xmlns="http://www.w3.org/2000/svg" width="1em" height="1em" ',
    'viewBox="0 0 16 16" class="bi bi-feuillu" fill="none" ',
    'stroke="currentColor" stroke-width="1.2" stroke-linecap="round" ',
    'stroke-linejoin="round" aria-hidden="true" ',
    'style="height:1em;width:1em;vertical-align:-0.125em;">',
    '<path d="M5 10.5 A3 3 0 0 1 3.4 5.2 A3.2 3.2 0 0 1 8 2 ',
    'A3.2 3.2 0 0 1 12.6 5.2 A3 3 0 0 1 11 10.5 A4 4 0 0 1 5 10.5 Z"/>',
    '<path d="M8 8.5 V15 M8 11.5 L9.8 9.8 M6 15 H10"/>',
    '</svg>'
  ))
}

# Fenetre " un resultat RECONFORT existe deja " (mission 109). Trois boutons,
# couleurs de la regle du depot et decision de Pascal du 2026-12-01 : Annuler
# (brun, `btn-secondary`), Afficher l'existant (blanc a bordure verte,
# `btn-outline-primary`), Relancer (jaune, `btn-warning`).
# Quand seule l'AUTRE source a un resultat, la fenetre le dit, sans proposer de
# l'afficher : un seul bouton " Lancer en <source> ".
# `ex` : `.reconfort_existant()` ; `ns` : `session$ns`.
.reconfort_modale_existant <- function(ex, s2_year, source, i18n, ns) {
  annuler <- htmltools::tags$button(
    id = ns("reconfort_modal_annuler"), type = "button",
    class = "btn btn-secondary action-button",
    `data-dismiss` = "modal", `data-bs-dismiss` = "modal",
    i18n$t("cancel"))
  if (!is.null(ex$meme)) {
    texte <- sprintf(i18n$t("reconfort_existant_texte"), as.integer(s2_year),
                     .source_s2_nom(source, i18n),
                     .date_paris_lisible(ex$meme$date, i18n))
    boutons <- list(
      annuler,
      shiny::actionButton(ns("reconfort_modal_afficher"),
                          i18n$t("reconfort_btn_afficher"),
                          class = "btn-outline-primary"),
      shiny::actionButton(ns("reconfort_modal_relancer"),
                          i18n$t("reconfort_btn_relancer"),
                          class = "btn-warning"))
  } else {
    texte <- sprintf(i18n$t("reconfort_existant_autre"),
                     .source_s2_nom(source, i18n),
                     .source_s2_nom(ex$autre$source, i18n))
    boutons <- list(
      annuler,
      shiny::actionButton(
        ns("reconfort_modal_lancer_autre"),
        sprintf(i18n$t("reconfort_btn_lancer_en"), .source_s2_nom(source, i18n)),
        class = "btn-primary"))
  }
  shiny::modalDialog(
    title = i18n$t("reconfort_existant_titre"),
    htmltools::p(texte),
    footer = htmltools::tagList(boutons),
    easyClose = FALSE)
}

#' Choices of the monitoring zone lists (mission 186)
#'
#' Keeps only the project zones whose name ends in `_tot`, `_mix`, `_feu`
#' or `_res` (spec 020 convention), labelled "Surface totale / mixte /
#' feuillus / resineux", in that order. Values are the zone ids.
#'
#' @param z data.frame with `id` and `name`.
#' @param i18n i18n object.
#' @param strates Suffixes to keep (default the four).
#' @return Named character vector (labels -> ids), empty if none.
#' @noRd
.zone_choices_strates <- function(z, i18n,
                                  strates = c("tot", "mix", "feu", "res")) {
  if (is.null(z) || !nrow(z)) return(character(0))
  noms <- as.character(z$name)
  ids <- as.character(z$id)
  out <- character(0)
  for (s in strates) {
    idx <- grep(paste0("_", s, "$"), noms)
    if (length(idx)) {
      out[i18n$t(paste0("zone_liste_surf_", s))] <- ids[idx[1]]
    }
  }
  out
}

# Mission 190 - selection a garder quand seule la langue change : si les ids
# proposes sont inchanges et que la valeur courante en fait partie, on la garde.
.selection_conservee <- function(memes_ids, courante, choices, defaut) {
  if (isTRUE(memes_ids) && length(courante) == 1L && !is.na(courante) &&
      courante %in% choices) {
    return(courante)
  }
  defaut
}
