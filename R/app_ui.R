#' nemetonApp UI
#'
#' @description
#' Main UI function for the nemetonApp Shiny application.
#' Uses bslib page_navbar with a forest theme.
#'
#' @param request Internal parameter for bookmarking.
#' @return A Shiny UI definition.
#'
#' @noRd
app_ui <- function(request) {
  # Langue de la REQUETE (`?lang=`), appliquee le temps de construire la page :
  # toutes les fonctions UI lisent `get_app_options()$language`. La
  # construction est synchrone, la surcharge ne deborde sur aucune session.
  lang_req <- .langue_requete(request)
  if (!is.null(lang_req)) {
    base <- getOption("nemeton.app_options")
    old_opt <- options(nemeton.app_options = utils::modifyList(
      if (is.list(base)) base else list(), list(language = lang_req)))
    on.exit(options(old_opt), add = TRUE)
  }
  # Get current language
  opts <- get_app_options()
  lang <- opts$language

  # Get translations
  i18n <- get_i18n(lang)

  # Disable Shiny 1.8+ / bslib 0.6+ busy indicators (white overlays)
  busy_indicator_tag <- tryCatch(
    shiny::useBusyIndicators(spinners = FALSE, pulse = FALSE),
    error = function(e) NULL
  )

  # Un onglet de famille d'indicateurs. Le libelle porte le CODE entre
  # parentheses - " Carbone & Vitalite (C) " : ce code est la cle qui circule
  # partout ailleurs (radar, exports, profils experts, briefs coeur, tableaux
  # d'indicateurs B1/C2/...), et le menu etait le seul endroit qui ne le donnait
  # pas. Le composer ici, a partir du code deja passe au module, evite de
  # l'ecrire deux fois par famille.
  familles <- nemeton::indicator_families()
  family_tab <- function(key, code) {
    bslib::nav_panel(
      title = sprintf("%s (%s)", i18n$t(key), code),
      value = key,
      mod_family_ui(key, code)
    )
  }

  htmltools::tagList(
    # Add external resources (CSS, JS)
    app_add_external_resources(),

    # Disable busy indicators (safe - returns NULL if function doesn't exist)
    busy_indicator_tag,

    # Cicerone for guided tours
    if (requireNamespace("cicerone", quietly = TRUE)) cicerone::use_cicerone(),

    # shinyOAuth (si configure)
    if (is_oauth_configured() && requireNamespace("shinyOAuth", quietly = TRUE))
      shinyOAuth::use_shinyOAuth(),

    # Main page with navbar
    bslib::page_navbar(
      id = "main_nav",
      title = htmltools::img(
        src = "www/img/logo.svg",
        height = "80px",
        alt = "N\u00e9m\u00e9ton logo"
      ),
      window_title = i18n$t("app_title"),
      theme = nemeton_theme(),
      fillable = TRUE,
      navbar_options = bslib::navbar_options(bg = "#1B6B1B"),

      # Bandeau lecture seule (verrou projet) - sous la navbar, au-dessus des
      # onglets, visible partout tant qu'un projet est ouvert en lecture seule.
      header = shiny::uiOutput("lock_banner"),

      # === Tab 1: Atlas (sub-tabs: Selection / Synthesis) ===
      # Les valeurs des sous-onglets restent "selection" et "synthesis" : le
      # reste de l'app raisonne en onglets logiques (cf. service_navigation.R).
      bslib::nav_panel(
        title = i18n$t("tab_atlas"),
        value = "atlas",
        icon = bsicons::bs_icon("map"),
        bslib::navset_card_underline(
          id = "atlas_nav",
          bslib::nav_panel(
            title = i18n$t("tab_selection"),
            value = "selection",
            icon = bsicons::bs_icon("cursor"),
            mod_home_ui("home")
          ),
          bslib::nav_panel(
            title = i18n$t("tab_synthesis"),
            value = "synthesis",
            icon = bsicons::bs_icon("pie-chart"),
            mod_synthesis_ui("synthesis")
          )
        )
      ),

      # === Tab 2bis: Action Plan ===
      bslib::nav_panel(
        title = i18n$t("tab_action_plan"),
        value = "action_plan",
        icon = bsicons::bs_icon("clipboard-check"),
        mod_action_plan_ui("action_plan")
      ),

      # === Tab 2ter: Value & risk (spec 076, lot 1) ===
      bslib::nav_panel(
        title = i18n$t("tab_valeur_risque"),
        value = "valeur_risque",
        icon = bsicons::bs_icon("cash-coin"),
        mod_valeur_risque_ui("valeur_risque")
      ),

      # === Tab 3: Terrain (sub-tabs: Export / Import, E5.a + E5.b) ===
      bslib::nav_panel(
        title = i18n$t("tab_sampling"),
        value = "terrain",
        icon = bsicons::bs_icon("crosshair"),
        bslib::navset_card_underline(
          id = "terrain_nav",
          bslib::nav_panel(
            title = i18n$t("tab_terrain_export"),
            value = "sampling",
            icon = bsicons::bs_icon("download"),
            mod_sampling_ui("sampling")
          ),
          bslib::nav_panel(
            title = i18n$t("tab_terrain_import"),
            value = "field_ingest",
            icon = bsicons::bs_icon("upload"),
            mod_field_ingest_ui("field_ingest")
          ),
          bslib::nav_panel(
            title = i18n$t("tab_terrain_video"),
            value = "inventaire_video",
            icon = bsicons::bs_icon("camera-video"),
            mod_inventaire_video_ui("inventaire_video")
          ),
          bslib::nav_panel(
            title = i18n$t("tab_terrain_3d"),
            value = "placette_3d",
            icon = bsicons::bs_icon("badge-3d"),
            mod_placette_3d_ui("placette_3d")
          ),
          bslib::nav_panel(
            title = i18n$t("tab_terrain_accessibilite"),
            value = "accessibility",
            icon = bsicons::bs_icon("signpost-split"),
            mod_accessibility_ui("accessibility")
          ),
          bslib::nav_panel(
            title = i18n$t("tab_terrain_desserte"),
            value = "desserte",
            icon = bsicons::bs_icon("diagram-3"),
            mod_desserte_ui("desserte")
          )
        )
      ),

      # === Tab 4: Monitoring (E6.b - continuous Sentinel-2 NDVI/NBR) ===
      bslib::nav_panel(
        title = i18n$t("tab_monitoring"),
        value = "monitoring",
        icon = bsicons::bs_icon("activity"),
        mod_monitoring_ui("monitoring")
      ),

      bslib::nav_panel(
        title = i18n$t("regen_tab_title"),
        value = "regeneration",
        icon = bsicons::bs_icon("thermometer-sun"),
        mod_regeneration_ui("regeneration")
      ),

      # === Tabs 5-16: Indicator Families ===
      # Les 12 familles dans l'ordre canonique du coeur. `family_column`
      # (famille_carbone...) est a la fois la valeur de navigation, le
      # namespace du module et la colonne de score : un contrat public du
      # coeur, plus un litteral a recopier ici.
      do.call(bslib::nav_menu, c(
        list(title = i18n$t("tab_families"), icon = bsicons::bs_icon("layers")),
        unname(Map(family_tab, familles$family_column, familles$code))
      )),

      # === Navbar items (right side) ===
      bslib::nav_spacer(),

      # Language selector
      bslib::nav_item(
        shiny::selectInput(
          inputId = "app_language",
          label = NULL,
          choices = c("FR" = "fr", "EN" = "en"),
          selected = lang,
          width = "80px"
        )
      ),

      # Theia / DATA TERRA configuration
      mod_theia_config_ui("theia_config"),

      # Help button
      bslib::nav_item(
        shiny::actionLink(
          inputId = "show_help",
          label = NULL,
          icon = bsicons::bs_icon("question-circle"),
          class = "nav-link",
          title = i18n$t("help")
        )
      )
    )
  )
}


#' Add external resources to the app
#'
#' @description
#' Adds CSS, JavaScript, and other external resources to the app.
#'
#' @return A tagList of HTML dependencies.
#' @noRd
app_add_external_resources <- function() {
  # Add resource path for static files (www folder)
  www_path <- system.file("app/www", package = "nemetonshiny")
  if (www_path != "") {
    shiny::addResourcePath("www", www_path)
  }

  htmltools::tagList(
    # Pile unique des messages en bas a droite (mission 302) : le panneau de
    # notifications Shiny (meme id, Shiny l'utilise s'il existe) et le toast de
    # tache (deplace ici par custom.js) s'y empilent, sans recouvrement.
    htmltools::div(
      id = "nemeton-pile-messages",
      htmltools::div(id = "shiny-notification-panel")
    ),
    # Add CSS
    htmltools::tags$head(
      # Critical inline CSS: loads BEFORE external stylesheets to prevent
      # flash of white background while custom.css is being fetched.
      # Also nudges the Shiny notification panel 13px off the bottom-right
      # corner so toasts don't touch the viewport edges (FORDEAD phase
      # toasts, v0.32.0). Shiny defaults to bottom:0/right:0 already, the
      # offset just gives the cards a small breathing margin.
      htmltools::tags$style(htmltools::HTML("
        html, body { background-color: #f0f0f0 !important; }
        .bslib-page-fill, .html-fill-container { background-color: #f0f0f0 !important; }
        .card, .bslib-card { background-color: #ffffff !important; }
        .bslib-page-fill::after, .bslib-page-fill::before,
        .html-fill-container::after, .html-fill-container::before {
          content: none !important; display: none !important;
        }
        /* Pile unique des messages (mission 302) : panneau Shiny + toast de
           tache dans UN conteneur flex en colonne, jamais superposes. */
        #nemeton-pile-messages {
          position: fixed; bottom: 13px; right: 13px; z-index: 1080;
          display: flex; flex-direction: column-reverse; align-items: flex-end;
          gap: 8px; max-width: calc(100vw - 26px); max-height: calc(100vh - 26px);
          overflow-y: auto; pointer-events: none;
        }
        #nemeton-pile-messages > * { pointer-events: auto; max-width: 100%; }
        #nemeton-pile-messages #shiny-notification-panel {
          position: static !important; top: auto !important; bottom: auto !important;
          left: auto !important; right: auto !important; width: 250px; flex: none;
        }
        #nemeton-pile-messages .nemeton-task-toast { position: static; }
        .nemeton-task-toast { position: fixed; bottom: 13px; right: 13px; z-index: 1080; }
        /* Volet de comparaison \u00ab swipe \u00bb (nemeton_swipe.js) : ligne verticale
           draggable qui clippe deux panes raster gauche/droite. */
        .nemeton-swipe-divider {
          position: absolute; top: 0; bottom: 0; width: 0;
          border-left: 2px solid rgba(255,255,255,0.9);
          box-shadow: 0 0 3px rgba(0,0,0,0.5); z-index: 1002;
          margin-left: -1px; pointer-events: none;
        }
        .nemeton-swipe-handle {
          position: absolute; top: 50%; left: 50%;
          transform: translate(-50%, -50%);
          width: 34px; height: 34px; border-radius: 50%;
          background: #fff; border: 2px solid #1B6B1B;
          box-shadow: 0 1px 4px rgba(0,0,0,0.4);
          cursor: ew-resize; pointer-events: auto;
          background-image: url(\"data:image/svg+xml;utf8,<svg xmlns='http://www.w3.org/2000/svg' width='24' height='24' viewBox='0 0 24 24' fill='none' stroke='%231B6B1B' stroke-width='2.5' stroke-linecap='round' stroke-linejoin='round'><polyline points='9 6 4 12 9 18'/><polyline points='15 6 20 12 15 18'/></svg>\");
          background-repeat: no-repeat; background-position: center;
          background-size: 20px 20px;
        }
      ")),
      # Custom CSS - le FICHIER SOURCE, avec cache-busting.
      #
      # On servait `custom.min.css`, un fichier " minifie " qui ne l'etait pas
      # (747 lignes commentees, copie manuelle de `custom.css`) et que rien ne
      # regenerait - ni build, ni script, ni CI. Il a derive de deux commits, et
      # deux regles n'ont jamais atteint le navigateur : les ascenseurs de la
      # legende bivariee E-OBS et l'affordance de la cellule commentaire du plan
      # d'action. Servir la source supprime la classe de bug au lieu de la
      # surveiller. Ne pas reintroduire de copie " min " sans build qui la
      # produise ET une etape CI qui verifie qu'elle est a jour.
      htmltools::tags$link(
        rel = "stylesheet",
        type = "text/css",
        href = paste0("www/css/custom.css?v=", as.integer(Sys.time()))
      ),
      # Favicon
      htmltools::tags$link(
        rel = "icon",
        type = "image/svg+xml",
        href = "www/img/logo.svg"
      ),
      # Meta tags for mobile
      htmltools::tags$meta(
        name = "viewport",
        content = "width=device-width, initial-scale=1"
      ),
      htmltools::tags$meta(
        name = "theme-color",
        content = "#1B6B1B"
      )
    ),

    # SortableJS for the Plan d'actions Kanban drag-and-drop. Vendored
    # in inst/app/www/js/ to avoid an external runtime dependency.
    htmltools::tags$script(src = "www/js/Sortable-1.15.6.min.js"),
    htmltools::tags$script(
      src = paste0("www/js/action_plan_kanban.js?v=",
                   as.integer(Sys.time()))
    ),

    # Custom JS - le FICHIER SOURCE, meme raison que le CSS ci-dessus :
    # `custom.min.js` etait une copie octet pour octet de `custom.js` (816
    # lignes, pas minifiee) que rien ne regenerait. Le CSS avait deja derive de
    # deux commits ; ici la copie etait encore a jour, mais le piege etait le
    # meme - la prochaine edition ne serait pas partie en production.
    htmltools::tags$script(
      src = paste0("www/js/custom.js?v=", as.integer(Sys.time()))
    ),

    # Comparaison " swipe " de deux rasters (Accessibilite : classes de debardage
    # vs ACCESSFOR IGN). Vendore, sans plugin : clippe deux panes gauche/droite.
    htmltools::tags$script(
      src = paste0("www/js/nemeton_swipe.js?v=", as.integer(Sys.time()))
    )
  )
}


#' Placeholder for mod_synthesis_ui
#'
#' @param id Module ID
#' @return UI elements
#' @noRd
mod_synthesis_ui <- function(id) {
  ns <- shiny::NS(id)
  opts <- get_app_options()
  i18n <- get_i18n(opts$language)

  # Quatre onglets (missions 084, 285), comme la Selection : la synthese du projet, ce
  # que la gestion a produit sur le massif, ce que les modeles voient. Deplacement d'UI seulement : les modules
  # gardent leurs identifiants. Les sorties d'un sous-onglet masque restent
  # suspendues jusqu'a son affichage ; les calculs (ExtendedTask) se poursuivent.
  bslib::navset_card_tab(
    id = ns("synthese_nav"),
    bslib::nav_panel(
      title = i18n$t("synthese_sous_projet"),
      value = "synthese_projet",
      icon = bsicons::bs_icon("pie-chart"),
      bslib::layout_columns(
        col_widths = c(12),
        # La carte " Synthese du projet " (1re rangee) ne porte que quelques
        # lignes : sans contrainte, la grille fillable du nav_panel etire ses
        # deux rangees a parts egales et laisse un grand vide sous l'en-tete.
        # On force la 1re rangee a la hauteur de son contenu (auto) et on
        # laisse la 2e (radar / recap / commentaires) prendre le reste (1fr).
        row_heights = c("auto", 1),

        # Top row: Downloads, summary, and global score
        #
        # `summary_card` est l'ancre du tour guide. Elle porte la CARTE, pas le
        # `uiOutput("project_summary")` qu'elle contient : un output suspendu sur
        # un onglet masque ne rend rien avant un aller-retour serveur, donc il
        # mesure 0 de haut a l'instant ou driver.js cadre l'etape - qui serait
        # alors sautee en silence. Une ancre de tour doit etre STATIQUE.
        bslib::card(
          id = ns("summary_card"),
          bslib::card_header(i18n$t("synthesis_title")),
          bslib::card_body(
            bslib::layout_columns(
              col_widths = c(4, 4, 4),

              # Project summary
              shiny::uiOutput(ns("project_summary")),

              # Download buttons
              htmltools::div(
                class = "d-grid gap-2",
                shiny::downloadButton(
                  ns("download_pdf"),
                  label = i18n$t("download_pdf"),
                  icon = shiny::icon("file-pdf"),
                  class = "btn-primary btn-lg"
                ),
                shiny::downloadButton(
                  ns("download_gpkg"),
                  label = i18n$t("download_gpkg"),
                  icon = shiny::icon("database"),
                  # Une seule action principale par vue : le rapport PDF ;
                  # l'export GeoPackage est secondaire (regle des boutons).
                  class = "btn-outline-primary btn-lg"
                ),
                # Cover image upload for PDF
                #
                # v0.52.3 - La legende " Taille image Max 5 Mo, PNG/JPG "
                # est a DROITE du fileInput, alignee verticalement au
                # NIVEAU DU BOUTON (et donc de la ligne des badges
                # `NDP / Hauteur LiDAR / Inventaire ML` de la colonne de
                # droite). Pourquoi `align-items: flex-start` + un
                # `padding-top` plutot que `align-items: center` :
                #   * Le `shiny::fileInput` rend bouton + placeholder +
                #     barre de progression. La barre de progression
                #     s'affiche des qu'un upload est en cours/complet,
                #     ce qui change la hauteur totale du fileInput.
                #   * `align-items: center` aurait centre le texte sur la
                #     hauteur totale (incluant la barre quand visible),
                #     donc plus bas que le bouton des qu'on a charge une
                #     image - exactement le decalage qu'on essaie de
                #     supprimer.
                #   * `flex-start` ancre le texte en haut du flex (donc
                #     au niveau du haut du bouton), et un `padding-top`
                #     de ~0.55rem (~= la moitie de la hauteur du bouton
                #     38px) le descend pile au centre du bouton.
                htmltools::div(
                  class = "mt-2 d-flex gap-2",
                  style = "align-items: flex-start;",
                  htmltools::div(
                    style = "flex: 1;",
                    shiny::fileInput(
                      ns("cover_image"),
                      label = NULL,
                      accept = c("image/png", "image/jpeg", "image/jpg"),
                      buttonLabel = htmltools::tagList(
                        shiny::icon("image"),
                        paste0(" ", i18n$t("image_couverture"))
                      ),
                      placeholder = i18n$t("aucune_image")
                    )
                  ),
                  htmltools::span(
                    class = "text-muted small",
                    # v0.52.6 - padding-top ajuste de 0.55rem (centre du
                    # bouton 38px) a 1rem. v0.52.3 avait cale le centre
                    # vertical du texte sur le centre du bouton ; mais la
                    # ligne des badges (`NDP / Hauteur LiDAR / Inventaire
                    # ML`) a droite tombe en realite ~8 px plus bas que le
                    # centre du bouton, parce que le flux de la colonne
                    # droite (`Score global` -> `54.8` -> `/100 (12
                    # familles)`) ne donne pas exactement la meme hauteur
                    # cumulee que les 2 boutons PDF/GeoPackage de la
                    # colonne du milieu. 1rem (~= 16 px) descend le texte
                    # juste au niveau du centre des badges, ce que voulait
                    # l'utilisateur.
                    style = "white-space: nowrap; padding-top: 1rem;",
                    i18n$t("image_couverture_limite")
                  )
                )
              ),

              # Global score
              shiny::uiOutput(ns("global_score"))
            )
          )
        ),

        # Radar + Summary table + Comments (3 columns)
        bslib::layout_columns(
          col_widths = c(4, 4, 4),
          bslib::card(
            bslib::card_header(
              class = "d-flex align-items-center gap-2",
              i18n$t("radar_title"),
              bslib::popover(
                htmltools::tags$span(
                  class = "text-info",
                  style = "cursor: help;",
                  shiny::icon("circle-info", class = "fa-sm")
                ),
                htmltools::div(
                  style = "max-height: 450px; overflow-y: auto; font-size: 0.85rem; line-height: 1.5;",
                  # Title
                  htmltools::div(
                    style = "border-left: 4px solid #4a7c3f; padding: 10px 12px; background: #f4f8f2; margin-bottom: 10px;",
                    htmltools::tags$div(
                      style = "font-weight: bold; font-size: 1rem; color: #3a6330; margin-bottom: 2px;",
                      htmltools::HTML("&#9670; "), i18n$t("radar_tip_title")
                    ),
                    htmltools::tags$em(style = "color: #555;", i18n$t("radar_tip_subtitle"))
                  ),
                  # Intro
                  htmltools::p(
                    style = "margin: 8px 0; text-align: justify;",
                    htmltools::HTML(i18n$t("radar_tip_intro"))
                  ),
                  # Section: Ce que le radar ne dit pas
                  htmltools::div(
                    style = "background: #eaf1e6; padding: 5px 10px; margin: 10px 0 6px 0; border-radius: 3px; font-weight: bold; color: #3a6330;",
                    htmltools::HTML("&#10006; &nbsp;"), i18n$t("radar_tip_not_title")
                  ),
                  htmltools::p(
                    style = "margin: 0 0 8px 0; text-align: justify;",
                    i18n$t("radar_tip_not_text")
                  ),
                  # Section: Ce que le radar dit
                  htmltools::div(
                    style = "background: #eaf1e6; padding: 5px 10px; margin: 10px 0 6px 0; border-radius: 3px; font-weight: bold; color: #3a6330;",
                    htmltools::HTML("&#10004; &nbsp;"), i18n$t("radar_tip_yes_title")
                  ),
                  htmltools::p(
                    style = "margin: 0 0 8px 0; text-align: justify;",
                    htmltools::HTML(i18n$t("radar_tip_yes_text"))
                  ),
                  # Section: Comment l'utiliser
                  htmltools::div(
                    style = "background: #eaf1e6; padding: 5px 10px; margin: 10px 0 6px 0; border-radius: 3px; font-weight: bold; color: #3a6330;",
                    htmltools::HTML("&#9658; &nbsp;"), i18n$t("radar_tip_how_title")
                  ),
                  htmltools::p(
                    style = "margin: 0 0 10px 0; text-align: justify;",
                    htmltools::HTML(i18n$t("radar_tip_how_text"))
                  ),
                  # Conclusion
                  htmltools::tags$p(
                    style = "font-style: italic; color: #555; margin: 10px 0 0 0; padding-top: 8px; border-top: 1px solid #ddd; text-align: justify;",
                    htmltools::HTML(i18n$t("radar_tip_conclusion"))
                  )
                ),
                options = list(customClass = "popover-lg"),
                title = NULL
              )
            ),
            bslib::card_body(
              shiny::plotOutput(ns("radar_plot"), height = "500px")
            )
          ),
          bslib::card(
            bslib::card_header(
              class = "d-flex align-items-center gap-2",
              i18n$t("summary_table_title"),
              bslib::popover(
                htmltools::tags$span(
                  class = "text-info",
                  style = "cursor: help;",
                  shiny::icon("circle-info", class = "fa-sm")
                ),
                htmltools::div(
                  style = "max-height: 450px; overflow-y: auto; font-size: 0.85rem; line-height: 1.5;",
                  # Title
                  htmltools::div(
                    style = "border-left: 4px solid #4a7c3f; padding: 10px 12px; background: #f4f8f2; margin-bottom: 10px;",
                    htmltools::tags$div(
                      style = "font-weight: bold; font-size: 1rem; color: #3a6330; margin-bottom: 2px; text-transform: uppercase;",
                      htmltools::HTML("&#9670; "), i18n$t("summary_tip_title")
                    ),
                    htmltools::tags$em(style = "color: #555;", i18n$t("summary_tip_subtitle"))
                  ),
                  # Intro
                  htmltools::p(
                    style = "margin: 8px 0; text-align: justify;",
                    htmltools::HTML(i18n$t("summary_tip_intro"))
                  ),
                  # Section: Carre de base
                  htmltools::div(
                    style = "background: #eaf1e6; padding: 5px 10px; margin: 10px 0 4px 0; border-radius: 3px; font-weight: bold; color: #3a6330;",
                    i18n$t("summary_tip_base_title")
                  ),
                  htmltools::p(style = "margin: 0 0 4px 0;", htmltools::HTML(i18n$t("summary_tip_base_text"))),
                  # Section: Supports du vivant
                  htmltools::div(
                    style = "background: #eaf1e6; padding: 5px 10px; margin: 6px 0 4px 0; border-radius: 3px; font-weight: bold; color: #3a6330;",
                    i18n$t("summary_tip_support_title")
                  ),
                  htmltools::p(style = "margin: 0 0 4px 0;", htmltools::HTML(i18n$t("summary_tip_support_text"))),
                  # Section: Dimensions humaines
                  htmltools::div(
                    style = "background: #eaf1e6; padding: 5px 10px; margin: 6px 0 4px 0; border-radius: 3px; font-weight: bold; color: #3a6330;",
                    i18n$t("summary_tip_human_title")
                  ),
                  htmltools::p(style = "margin: 0 0 8px 0;", htmltools::HTML(i18n$t("summary_tip_human_text"))),
                  # Section: Acrostiche VIVREENFORET
                  htmltools::div(
                    style = "background: #eaf1e6; padding: 5px 10px; margin: 10px 0 6px 0; border-radius: 3px; font-weight: bold; color: #3a6330;",
                    htmltools::HTML("&#9733; &nbsp;"), i18n$t("summary_tip_acrostic_title")
                  ),
                  htmltools::p(
                    style = "margin: 0 0 10px 0; line-height: 1.7;",
                    htmltools::HTML(i18n$t("summary_tip_acrostic"))
                  ),
                  # Conclusion
                  htmltools::tags$p(
                    style = "font-style: italic; color: #555; margin: 10px 0 0 0; padding-top: 8px; border-top: 1px solid #ddd; text-align: justify;",
                    i18n$t("summary_tip_conclusion")
                  )
                ),
                options = list(customClass = "popover-lg"),
                title = NULL
              )
            ),
            bslib::card_body(
              shiny::tableOutput(ns("summary_table")),
              # Sens de lecture de la colonne Score, sous le tableau et non dans un
              # " i " : c'est la cle de lecture des douze lignes. Depuis l'inversion
              # de R1-R4 (spec 048), " Risques & Resilience " avec un score eleve se
              # lit spontanement " beaucoup de risque " - c'est l'inverse.
              htmltools::tags$p(
                class = "text-muted small fst-italic mb-0 mt-2",
                i18n$t("summary_score_direction")
              )
            )
          ),
          bslib::card(
            bslib::card_header(
              class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
              htmltools::div(
                class = "d-flex align-items-center gap-2",
                i18n$t("comments_title"),
                bslib::popover(
                  htmltools::tags$span(
                    class = "text-info",
                    style = "cursor: help;",
                    shiny::icon("circle-info", class = "fa-sm")
                  ),
                  htmltools::HTML(i18n$t("comments_markdown_tooltip")),
                  title = i18n$t("comments_markdown_tooltip_title")
                ),
                bslib::tooltip(
                  shiny::tags$div(
                    class = "form-check form-switch mb-0 ms-1",
                    shiny::tags$input(type = "checkbox", class = "form-check-input",
                                      id = ns("fill_all_comments"), role = "switch"),
                    shiny::tags$label(class = "form-check-label small text-muted",
                                      `for` = ns("fill_all_comments"),
                                      i18n$t("fill_all_label"))
                  ),
                  i18n$t("fill_all_tooltip")
                )
              ),
              htmltools::div(
                class = "d-flex align-items-center gap-2",
                htmltools::div(
                  class = "expert-select-inline",
                  shiny::selectInput(
                    ns("expert_profile"),
                    label = NULL,
                    choices = get_expert_choices(opts$language),
                    selected = "generalist",
                    width = "auto"
                  )
                ),
                # Accent IA : ambre + trois etoiles. Cette couleur ne suit PAS la
                # palette semantique des boutons (vert = action principale, brun =
                # secondaire) parce qu'elle ne dit pas un niveau d'action : elle dit
                # une PROVENANCE - ce que ce bouton produit est genere, pas mesure.
                shiny::actionButton(
                  ns("ai_generate"),
                  label = i18n$t("ai_generate"),
                  icon = bsicons::bs_icon("stars"),
                  class = "btn-ia btn-sm"
                )
              )
            ),
            bslib::card_body(
              shiny::textAreaInput(
                ns("synthesis_comments"),
                label = NULL,
                placeholder = i18n$t("synthesis_comments_placeholder"),
                rows = 12,
                width = "100%"
              ),
              # v0.56.0 - RAG " perspectives sourcees " : bloc " Sources
              # documentaires " rendu en dessous du commentaire IA quand
              # la recuperation corpus a renvoye >= 1 chunk. Le format
              # markdown vient de `nemeton::format_citations()` (titre i18n
              # gere cote coeur). uiOutput vide quand pas de sources ->
              # zero impact visuel sur le layout existant.
              shiny::uiOutput(ns("ai_sources"))
            )
          )
        )
      )
    ),
    bslib::nav_panel(
      title = i18n$t("eg_title"),
      value = "gestion_massif",
      icon = bsicons::bs_icon("tree"),
      # Effet de la gestion declaree (mission 067).
      mod_effet_gestion_ui(ns("effet_gestion"))
    ),
    bslib::nav_panel(
      title = i18n$t("rendement_plan_titre"),
      value = "rendement_plan",
      fillable = FALSE,
      icon = bsicons::bs_icon("cash-coin"),
      # Mission 285 : les deux blocs P4 quittent la synthese du projet. Memes
      # identifiants, un seul defilement : rendement en haut, plan dessous.
      # P4 a l'echelle de la foret et risque de ruine (spec 072) : vide sans
      # vocation declaree.
      shiny::uiOutput(ns("p4_synthese")),
      # Plan d'actions P4 redige par IA et valide par l'utilisateur
      # (mission 105) : vide sans P4.
      mod_p4_plan_ui(ns("p4_plan"))
    ),
    bslib::nav_panel(
      title = i18n$t("sd_title"),
      value = "modeles_voient",
      icon = bsicons::bs_icon("search"),
      # Ce que les modeles de fondation voient des indicateurs (mission 078).
      mod_sondes_embedding_ui(ns("sondes_embedding"))
    )
  )
}


#' Placeholder for mod_family_ui
#'
#' @param id Module ID
#' @param family_code Character. Family code (C, B, W, etc.)
#' @return UI elements
#' @noRd
mod_family_ui <- function(id, family_code) {
  ns <- shiny::NS(id)
  opts <- get_app_options()
  i18n <- get_i18n(opts$language)
  family <- get_family_config(family_code)

  if (is.null(family)) {
    return(htmltools::div(i18n$t("famille_inconnue")))
  }

  family_name <- if (opts$language == "fr") family$name_fr else family$name_en

  htmltools::tagList(
    # Family header
    # `family_header` est l'ancre du tour guide : statique, donc mesurable des
    # l'affichage de l'onglet (cf. `summary_card` dans mod_synthesis_ui).
    htmltools::div(
      id = ns("family_header"),
      class = "d-flex align-items-center mb-3",
      bsicons::bs_icon(family$icon, class = "me-2"),
      htmltools::span(family_name, class = "fw-bold me-2"),
      htmltools::span(
        class = "text-muted",
        paste0("\u2014 ", i18n$t(paste0(get_famille_col(family_code), "_desc")))
      )
    ),

    # Maps (dynamic: adapts to number of indicators)
    shiny::uiOutput(ns("maps_row")),

    # Production du massif (IFN, spec 054) - famille P seulement
    if (identical(toupper(family_code), "P")) {
      shiny::uiOutput(ns("production_ifn_panel"))
    },

    # P4, rendement net du risque (spec 072) - famille P seulement ; vide sans
    # vocation declaree
    if (identical(toupper(family_code), "P")) {
      shiny::uiOutput(ns("p4_panel"))
    },

    # Avertissement AU-DESSUS des cartes, dans le flux (mission 297) : en bas
    # d'une page remplissante il ecrasait les cartes a une ligne.
    shiny::uiOutput(ns("missing_warning")),

    # Data table + Statistics + Comments (3 columns). `fill = FALSE` + hauteur
    # minimale : les cartes ne sont plus compressees par la fenetre.
    bslib::layout_columns(
      col_widths = c(4, 4, 4),
      fill = FALSE,
      class = "family-data-row",
      bslib::card(
        bslib::card_header(i18n$t("data_table")),
        bslib::card_body(
          DT::dataTableOutput(ns("indicator_table"))
        )
      ),
      bslib::card(
        bslib::card_header(i18n$t("statistics_title")),
        bslib::card_body(
          shiny::uiOutput(ns("analysis_stats"))
        )
      ),
      bslib::card(
        bslib::card_header(
          class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
          i18n$t("comments_title"),
          htmltools::div(
            class = "d-flex align-items-center gap-2",
            htmltools::div(
              class = "expert-select-inline",
              shiny::selectInput(
                ns("expert_profile"),
                label = NULL,
                choices = get_expert_choices(opts$language),
                selected = "generalist",
                width = "auto"
              )
            ),
            # Accent IA, comme la Synthese : ce bouton produit du contenu
            # GENERE, la couleur dit une provenance et non un niveau d'action.
            shiny::actionButton(
              ns("ai_generate"),
              label = i18n$t("ai_generate"),
              icon = bsicons::bs_icon("stars"),
              class = "btn-ia btn-sm"
            )
          )
        ),
        bslib::card_body(
          shiny::textAreaInput(
            ns("analysis_comments"),
            label = NULL,
            placeholder = i18n$t("analysis_comments_placeholder"),
            rows = 12,
            width = "100%"
          ),
          # Bloc " Sources documentaires " de la famille : liste les sources
          # documentaires citees dans le commentaire (memes donnees RAG que la
          # synthese). uiOutput vide quand le commentaire ne cite aucune source.
          shiny::uiOutput(ns("ai_sources"))
        )
      )
    )
  )
}
