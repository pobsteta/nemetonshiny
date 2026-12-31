# mod_monitoring_reconfort_map.R - Sous-onglet "Carte RECONFORT" du Suivi
# sanitaire (spec 021, L6). Miroir de mod_monitoring_fordead_map.R, adapte
# au pipeline RECONFORT (deperissement feuillus, methode RECONFORT/DSF).
#
# Mise en page (parite FORDEAD / FAST) : `bslib::layout_sidebar` avec une
# sidebar DROITE portant les controles (choix de la couche + curseur
# d'opacite des rasters) et, a gauche, la carte Leaflet STATIQUE surmontee
# d'un overlay d'etat (empty-state). La carte est en UI statique pour
# preserver le binding `input$map_click` (clic -> diagnostic pixel).
#
# AFFICHAGE 100 % RASTER (parite FAST / FORDEAD) - le module expose les
# couches du manifeste : score, classes de sante, probabilite. AUCUNE
# semantique metier ici : ids, palettes, domaines, sens (reverse) et
# visibilite par defaut viennent tous du manifeste (CLAUDE.md sect.2-4). Le
# manifeste vient soit du `result` en memoire d'un run de la session
# (`reconfort_layer_manifest()`), soit du cache disque d'un run persiste
# (`reconfort_cache_manifest()`, parite FORDEAD) - schema identique.
#
# v0.106.4 - La couche VECTORIELLE " Alertes " (marqueurs lus en base via
# `nemeton::list_alerts()`) est SUPPRIMEE. Elle etait le dernier vestige de
# la notion de " placette " dans le suivi sanitaire, alors que FAST
# (a18f3ab2) et FORDEAD (Phase A, decision D2) sont passes en pur raster ;
# elle dupliquait de surcroit le signal de la couche " Classes de sante ".
# La table `alerts` de la base de suivi reste ecrite par le coeur et lue par
# `service_r5.R` (indicateur R5) - seul l'affichage cartographique disparait.
#
# Couche UGF (parite FORDEAD / FAST) : les Unites de Gestion Forestiere du
# projet (`project$indicators_sf`) sont dessinees en overlay toggleable via
# le LayersControl natif de leaflet.
#
# Clip a la zone de suivi : les resultats (rasters) sont masques a l'AOI de
# la zone selectionnee dans la liste deroulante (`zone_id_r`) - strates
# `_tot` / `_res` / `_feu` / `_mix` - exactement comme FORDEAD masque le
# raster `_tot` par strate. Presentation pure (clip d'affichage), aucun
# calcul metier (CLAUDE.md sect.3).
#
# cache_dir RECONFORT : <project>/cache/layers/reconfort (la phase persist
# du run y ecrit zone_<id>/run_<run_id>/ ; meme repertoire passe a
# read_reconfort_pixel_series()).

#' Couleurs des classes du raster de classification RECONFORT (codes 1-2-3).
#' 1-sain (vert), 2-deperissant (orange), 3-tres-deperissant (rouge). Mappe
#' sur les codes entiers du raster `classification` du manifeste.
#' @noRd
.RECONFORT_CLASSIF_COLORS <- c(
  "1" = "#1A9850",  # vert    (sain)
  "2" = "#FF9933",  # orange  (deperissant)
  "3" = "#D62728"   # rouge   (tres deperissant)
)

#' Libelle d'une couche (radio) avec le " i " d'information de l'app -
#' `info_popover_in_label()`, variant sur dans un <label> de radio : s'informer
#' sur une couche ne doit pas la selectionner. Parite avec
#' `.fordead_layer_choice()` de la Carte FORDEAD.
#' @noRd
.reconfort_layer_choice <- function(label, info) {
  htmltools::tagList(label, " ", info_popover_in_label(info))
}

#' Carte RECONFORT sub-tab UI
#'
#' @param id Module namespace id.
#' @return A `shiny.tag`.
#' @noRd
mod_monitoring_reconfort_map_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::card(
    bslib::layout_sidebar(
      # Sidebar DROITE - controles (cases a cocher des couches + opacite),
      # rendus cote serveur car pilotes par le manifeste (choix dynamiques).
      sidebar = bslib::sidebar(
        width = 250L, position = "right", open = "always",
        shiny::uiOutput(ns("controls"))
      ),
      # Carte STATIQUE + overlay empty-state. Le bandeau " hors domaine de
      # calibration " est desormais rendu au niveau PARENT (mod_monitoring,
      # output$reconfort_validity_banner), dans la barre laterale (conteneur
      # `monitoring-bandeaux-sidebar`) - parite de placement et de
      # style avec le bandeau FORDEAD. Le module expose `validity` (voir le
      # `invisible(list(...))` de retour) que le parent consomme.
      htmltools::div(
        style = "position: relative;",
        leaflet::leafletOutput(ns("map"), height = "55vh"),
        shiny::uiOutput(ns("overlay"))
      ),
      # Mission 113 : la ligne Source passe sous la carte.
      htmltools::div(class = "mt-2", shiny::uiOutput(ns("source_s2")))
    )
  )
}

#' Carte RECONFORT sub-tab server
#'
#' @param id Module namespace id.
#' @param app_state Parent `reactiveValues` carrying `language`,
#'   `current_project`.
#' @param zone_id_r Reactive returning the active monitoring zone id.
#' @param refresh_r Reactive bumped whenever a RECONFORT run completes (the
#'   parent's refresh counter). Read by `manifest_r` so a completed run
#'   re-discovers the freshly-persisted raster cache without a project
#'   reload. Optional - defaults to a constant reactive for back-compat.
#' @param result_r Reactive returning the in-memory `result` list of the last
#'   `nemeton::run_reconfort_dieback()` of this session (carries `$rasters`),
#'   or `NULL`. When NULL, the module falls back to the cached run discovered
#'   on disk. Optional - defaults to a constant `NULL` reactive.
#' @param run_zone_id_r Reactive returning the zone the RECONFORT run and its
#'   cache are keyed on (the `_tot` zone, parity FORDEAD). `zone_id_r` (the
#'   stratum picked in the dropdown) only clips the display. Defaults to
#'   `zone_id_r` for back-compat.
#' @param run_id_r Reactive returning the run to display (mission 109, "show the
#'   existing result"), or `NULL` for the latest run of the cache. Optional.
#' @return invisible list with a `validity` reactive.
#' @noRd
mod_monitoring_reconfort_map_server <- function(id, app_state, zone_id_r,
                                                refresh_r = shiny::reactive(0L),
                                                result_r = shiny::reactive(NULL),
                                                run_zone_id_r = zone_id_r,
                                                run_id_r = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {

    i18n_r <- shiny::reactive({
      get_i18n(app_state$language %||% "fr")
    })

    # Missions 099 et 109 : source Sentinel-2 du run affiche, "indicatif" hors
    # calage, et source LUE quand le coeur a servi l'autre source (repli).
    output$source_s2 <- shiny::renderUI({
      refresh_r(); result_r()
      proj <- app_state$current_project
      if (is.null(proj) || is.null(proj$path)) return(NULL)
      z <- suppressWarnings(as.integer(run_zone_id_r()))
      .source_s2_ligne_ui(
        .source_s2_info_projet("reconfort", proj,
                               if (length(z) == 1L && !is.na(z)) z else NULL,
                               lecture = .source_s2_lecture(manifest_r()),
                               run_id = run_effectif_r()),
        i18n_r())
    })

    # Mission 187 : run dont la carte montre les rasters : le run affiche
    # (" Afficher l'existant "), sinon celui du resultat en memoire. Source, repli
    # et serie suivent CE run, jamais un ancien run d'une autre source.
    run_effectif_r <- shiny::reactive({
      rid <- run_id_r()
      if (!is.null(rid)) return(rid)
      res <- result_r()
      r <- if (is.list(res)) res$run_id else NULL
      if (length(r) == 1L && !is.na(r) && nzchar(as.character(r))) as.character(r)
      else NULL
    })

    # ----- cache_dir resolver -------------------------------------------
    # Mission 109 : racine RECONFORT sans suffixe ; le coeur en tire
    # `reconfort_<source>` et lit la source declaree, puis l'autre. Rien n'est
    # teste ici (`dir.exists`) : le coeur rend NULL quand rien n'existe, et un
    # test ici couperait le repli.
    .reconfort_cache_dir <- function(proj) {
      if (is.null(proj) || is.null(proj$path)) return(NA_character_)
      .reconfort_cache_dir_coeur(proj$path)
    }

    # ----- Layer manifest (coeur) ----------------------------------------
    # Le contrat stable : le module ne lit JAMAIS result$rasters en dur, il
    # delegue au coeur la liste des couches + palettes/domaines/sens.
    #
    # Deux sources, schema identique (interchangeable) :
    #   1. `result` EN MEMOIRE d'un run de la session -> reconfort_layer_manifest() ;
    #   2. sinon (projet recharge, plus de result) -> DECOUVERTE CACHE via
    #      reconfort_cache_manifest(cache_dir, zone_id) (nemeton >= 0.100.0) :
    #      le run persiste est lu depuis le disque, parite FORDEAD - les
    #      rasters reapparaissent apres rechargement, pas seulement apres un
    #      run frais.
    # NULL quand ni run memoire ni run cache ne sont disponibles.
    manifest_r <- shiny::reactive({
      refresh_r()   # un run termine -> re-decouverte du cache disque
      res <- result_r()
      if (!is.null(res)) {
        m <- tryCatch(
          nemeton::reconfort_layer_manifest(res, include_range = TRUE),
          error = function(e) {
            cli::cli_alert_warning("reconfort_layer_manifest failed: {e$message}")
            NULL
          }
        )
        if (!is.null(m) && nrow(m)) return(m)
      }
      # Fallback cache (parite FORDEAD) : le cache est cle sur la zone du RUN
      # (`_tot`), pas sur la strate affichee - lire la strate ne trouvait rien.
      zone <- run_zone_id_r()
      proj <- app_state$current_project
      if (is.null(zone) || !isTRUE(nzchar(zone)) ||
          is.null(proj) || is.null(proj$path)) return(NULL)
      cd <- .reconfort_cache_dir(proj)
      if (is.na(cd)) return(NULL)
      rid <- run_id_r()
      m <- tryCatch(
        .s2_avec_dossiers(nemeton::reconfort_cache_manifest(
          cd, zone_id = as.integer(zone), run_id = rid, include_range = TRUE,
          source_s2 = .source_s2_declaree(
            "reconfort", project_source_s2(proj$metadata)))),
        error = function(e) {
          cli::cli_alert_warning("reconfort_cache_manifest failed: {e$message}")
          NULL
        }
      )
      if (is.null(m) || !nrow(m)) return(NULL)
      m
    })

    raster_manifest_r <- shiny::reactive({
      m <- manifest_r()
      if (is.null(m)) return(NULL)
      rm <- m[m$type == "raster", , drop = FALSE]
      if (!nrow(rm)) return(NULL)
      rm
    })

    # ----- Selected-zone AOI (for raster clipping) ----------------------
    # `get_monitoring_zone_aoi()` returns the polygon (EPSG:2154) of the
    # zone picked in the dropdown (`_tot` / `_res` / `_feu` / `_mix`). The
    # result rasters are clipped to it before display (parity FORDEAD). NULL
    # when unresolved -> no clip (full raster shown).
    aoi_etat_r <- shiny::reactive({
      .reconfort_aoi(zone_id_r(), app_state$current_project)
    })
    aoi_r <- shiny::reactive(aoi_etat_r()$aoi)

    # L'avis suit l'etat : retire des que l'emprise arrive ou que le projet
    # change ; rien tant que la zone n'est pas choisie.
    shiny::observe({
      etat <- aoi_etat_r()
      id <- session$ns("emprise_manquante")
      shiny::removeNotification(id, session = session)
      cle <- .reconfort_avis_emprise(etat$cas)
      if (is.null(cle) || is.null(raster_manifest_r())) return()
      shiny::showNotification(i18n_r()$t(cle), id = id, type = "warning",
                              duration = 10, session = session)
    })

    # ----- UGF overlay (parite FORDEAD / FAST) --------------------------
    ugf_r <- shiny::reactive({
      .ugf_for_overlay(app_state$current_project)
    })

    # ----- BD Foret v2 du projet (repli composition d'essences) ----------
    # `<project>/cache/layers/bdforet.gpkg`, ecrit pendant le calcul projet
    # (meme source que l'overlay de l'onglet Echantillonnage). Lue telle
    # quelle et passee AU COEUR : aucun traitement metier ici (CLAUDE.md sect.1).
    # NULL quand le cache est absent.
    bdforet_r <- shiny::reactive({
      proj <- app_state$current_project
      if (is.null(proj) || is.null(proj$path)) return(NULL)
      gpkg <- file.path(proj$path, "cache", "layers", "bdforet.gpkg")
      if (!file.exists(gpkg)) return(NULL)
      bd <- tryCatch(sf::st_read(gpkg, quiet = TRUE), error = function(e) NULL)
      if (is.null(bd) || !nrow(bd)) return(NULL)
      bd
    })

    # ----- Validity (G3, advisory) --------------------------------------
    # `check_reconfort_validity()` is advisory (`advisory = TRUE`) : it
    # warns when the zone sits outside the calibration domain but never
    # blocks. Returns NULL when the AOI cannot be resolved.
    #
    # v0.106.4 - `units` (les UGF du projet) et `bdforet` sont desormais
    # PASSES au coeur. Sans eux, le coeur ne peut pas evaluer la composition
    # d'essences : `species_valid` restait NA en toutes circonstances, et le
    # bandeau " composition hors domaine valide " ne pouvait donc JAMAIS
    # s'afficher. Le coeur lit la colonne essence des UGF et, a defaut,
    # retombe sur la BD Foret (`enrich_parcels_bdforet()`).
    validity_r <- shiny::reactive({
      aoi <- aoi_r()
      if (is.null(aoi)) return(NULL)
      proj  <- app_state$current_project
      units <- proj$indicators_sf
      if (!inherits(units, "sf") || !nrow(units)) units <- NULL
      tryCatch(
        nemeton::check_reconfort_validity(aoi, units = units,
                                          bdforet = bdforet_r()),
        error = function(e) {
          cli::cli_alert_warning("check_reconfort_validity failed: {e$message}")
          NULL
        }
      )
    })

    # Toggleable layers = the manifest's RASTER rows (run result OR cache).
    # NULL when no run is available -> empty state (parity FAST / FORDEAD).
    available_layers_r <- shiny::reactive({
      rm <- raster_manifest_r()
      if (is.null(rm) || !nrow(rm)) return(NULL)
      data.frame(
        id              = as.character(rm$id),
        label_key       = as.character(rm$label_key),
        default_visible = rm$default_visible %in% TRUE,
        stringsAsFactors = FALSE
      )
    })

    # ----- Sidebar controls (manifest-driven, dynamic choices) ----------
    output$controls <- shiny::renderUI({
      i18n <- i18n_r()
      lay <- available_layers_r()
      if (is.null(lay)) {
        # Ni run en memoire ni run cache - pas de toggles ; rappel.
        return(htmltools::p(
          class = "text-muted small mb-0",
          i18n$t("monitoring_reconfort_map_empty_body")
        ))
      }
      # Chaque couche porte une icone " i " (tooltip) decrivant ce qu'elle
      # affiche - parite FORDEAD. La cle d'info = `<label_key>_info`.
      choice_names <- lapply(seq_len(nrow(lay)), function(k) {
        .reconfort_layer_choice(
          i18n$t(lay$label_key[k]),
          i18n$t(paste0(lay$label_key[k], "_info"))
        )
      })
      # Couches EXCLUSIVES (une seule a la fois) : radioButtons, parite
      # FORDEAD. Defaut = premiere couche `default_visible` (sinon la 1re).
      dv <- as.character(lay$id[lay$default_visible])
      selected <- if (length(dv)) dv[1L] else as.character(lay$id[1L])
      htmltools::tagList(
        shiny::radioButtons(
          session$ns("layers"), i18n$t("reconfort_couches"),
          choiceNames = choice_names,
          choiceValues = as.character(lay$id),
          selected = selected
        ),
        # Toutes les couches sont des rasters -> le curseur d'opacite
        # s'applique toujours.
        shiny::sliderInput(
          session$ns("opacity"), i18n$t("reconfort_opacite"),
          min = 0, max = 1, value = 0.8, step = 0.05
        )
      )
    })

    # ----- Validity banner (G3 advisory) --------------------------------
    # v0.94.x - Le rendu du bandeau " hors domaine de calibration " a ete
    # deplace au niveau PARENT (mod_monitoring::output$reconfort_validity_banner)
    # pour etre affiche dans la barre laterale (`monitoring-bandeaux-sidebar`), au meme emplacement
    # et dans le meme style (`.monitoring_validity_banner`) que le bandeau
    # FORDEAD. Le module se contente d'exposer `validity_r` dans son retour.

    # ----- Empty-state overlay (no raster layer at all) -----------------
    output$overlay <- shiny::renderUI({
      i18n <- i18n_r()
      if (!is.null(available_layers_r())) {
        # Mission 022 - strate (!= `_tot`) sans pixel 2/3 alors que `_tot` en
        # compte : carte informative. Couche `classification` seulement ; sur
        # score / probabilite, rien ne change.
        if (!identical(selected_ids_r(), "classification") ||
            !isTRUE(is_strate_r())) return(NULL)
        r <- masked_rasters_r()[["classification"]]
        if (is.null(r)) return(NULL)
        etat <- .etat_strate_sante(r, classification_tot_r(), "reconfort")
        if (!identical(etat$etat, "strate_vide_tot_alerte")) return(NULL)
        return(htmltools::div(
          style = paste(
            "position: absolute; inset: 0; z-index: 500;",
            "background: #fff; display: flex; align-items: center;",
            "justify-content: center;"),
          htmltools::div(
            bslib::card(
              class = "border-info",
              bslib::card_header(htmltools::div(
                class = "d-flex align-items-center",
                bsicons::bs_icon("info-circle-fill",
                                 class = "me-2 text-info fs-4"),
                htmltools::tags$strong(
                  i18n$t("sante_strate_sans_alerte_titre")))),
              bslib::card_body(htmltools::tags$p(
                .sante_rappel_tot(i18n, etat))))
          )
        ))
      }
      htmltools::div(
        style = paste(
          "position: absolute; inset: 0; z-index: 500;",
          "background: #fff; display: flex; align-items: center;",
          "justify-content: center;"),
        htmltools::div(
          class = "p-4 text-center text-muted",
          bsicons::bs_icon("hourglass-split",
                           class = "fs-1 d-block mx-auto mb-3"),
          htmltools::h5(class = "mt-3",
                        i18n$t("monitoring_reconfort_map_empty_title")),
          htmltools::p(class = "mb-0",
                       i18n$t("monitoring_reconfort_map_empty_body"))
        )
      )
    })

    # ----- Raster layer helper (shared by base render + proxy) -----------
    # Draws one manifest raster row (continuous or categorical) + its legend
    # at the requested opacity. `r` is the SpatRaster ALREADY read and masked
    # to the UGF zone by the core reader (`masked_rasters_r`) - the module
    # carries no spatial masking of its own (spec 021 L7, CLAUDE.md sect.1-3).
    # Palettes / domain / reverse come from the manifest - no business
    # semantics here.
    .add_raster <- function(map, r, row, opacity, i18n) {
      if (is.null(r)) return(map)
      if (terra::nlyr(r) > 1L) r <- r[[1L]]

      if (isTRUE(row$categorical)) {
        cols <- .RECONFORT_CLASSIF_COLORS
        lv   <- as.integer(names(cols))
        pal  <- leaflet::colorFactor(unname(cols), levels = lv,
                                     na.color = "transparent")
        # Classe 1 (1-sain) rendue TRANSPARENTE - n'afficher que les pixels
        # affectes (2-deperissant / 3-tres-deperissant), parite avec la
        # severite FORDEAD qui rend la classe 0 (sain) transparente. Le fond
        # de carte reste ainsi visible sous la foret saine.
        r_show <- terra::ifel(is.na(r) | r <= 1, NA, r)
        map <- leaflet::addRasterImage(
          map, x = r_show, colors = pal, opacity = opacity,
          method = "ngb", project = TRUE, group = row$id,
          options = leaflet::gridOptions(pane = "nemetonRaster")
        )
        # v0.106.4 - La legende ne liste QUE les classes reellement peintes
        # (2 et 3). Elle affichait auparavant un carre vert " 1-sain " que la
        # carte ne dessine jamais (classe masquee juste au-dessus) : la legende
        # promettait une couleur absente de la carte.
        painted <- names(cols) %in% c("2", "3")
        map <- leaflet::addLegend(
          map, position = "bottomright", colors = unname(cols[painted]),
          labels = c(i18n$t("reconfort_class_label_2"),
                     i18n$t("reconfort_class_label_3")),
          title = i18n$t("reconfort_couche_classes"),
          opacity = opacity, layerId = paste0("legend_", row$id)
        )
      } else {
        palname <- if (!is.na(row$palette)) row$palette else "viridis"
        # Echelle de couleur PAR QUANTILES (parite avec la carte FAST),
        # calculee sur les valeurs reelles du raster affiche : une
        # distribution continue concentree (score / probabilite) utilise
        # alors toute la palette uniformement, au lieu d'une rampe lineaire
        # min/max qui delave les valeurs groupees. Le vmin/vmax generique
        # du manifeste (score 1-100, proba 0-1000) n'est PAS utilise.
        # Repli sur une rampe lineaire reelle si la distribution est trop
        # degeneree pour des bornes de quantiles.
        vals <- tryCatch(terra::values(r, na.rm = TRUE, mat = FALSE),
                         error = function(e) numeric(0))
        vals <- vals[is.finite(vals)]
        qbreaks <- if (length(vals)) unique(as.numeric(stats::quantile(
          vals, probs = seq(0, 1, length.out = 6L), na.rm = TRUE))) else numeric(0)
        if (length(qbreaks) >= 3L) {
          pal <- leaflet::colorBin(palname, domain = range(vals),
                                   bins = qbreaks, reverse = isTRUE(row$reverse),
                                   na.color = "transparent")
          legend_vals <- range(vals)
        } else {
          dom <- if (length(vals)) range(vals) else c(0, 1)
          if (dom[1L] == dom[2L]) dom <- dom + c(0, 1)
          pal <- leaflet::colorNumeric(palname, domain = dom,
                                       reverse = isTRUE(row$reverse),
                                       na.color = "transparent")
          legend_vals <- dom
        }
        map <- leaflet::addRasterImage(
          map, x = r, colors = pal, opacity = opacity,
          method = "bilinear", project = TRUE, group = row$id,
          options = leaflet::gridOptions(pane = "nemetonRaster")
        )
        map <- leaflet::addLegend(
          map, position = "bottomright", pal = pal, values = legend_vals,
          title = i18n$t(row$label_key), opacity = opacity,
          layerId = paste0("legend_", row$id)
        )
      }
      map
    }

    # Currently selected layer id(s) : the radio state (a single id since
    # layers are EXCLUSIVE), defaulting to the first default-visible layer
    # until the user interacts. Kept as a vector so the drawing observer
    # (which iterates `id %in% sel`) stays unchanged.
    selected_ids_r <- shiny::reactive({
      lay <- available_layers_r()
      if (is.null(lay)) return(character())
      sel <- input$layers
      if (is.null(sel)) {
        dv  <- as.character(lay$id[lay$default_visible])
        sel <- if (length(dv)) dv[1L] else as.character(lay$id[1L])
      }
      as.character(sel)
    })

    opacity_r <- shiny::reactive({
      op <- suppressWarnings(as.numeric(input$opacity))
      if (length(op) != 1L || !is.finite(op)) op <- 0.8
      max(0, min(1, op))
    })

    # ----- Masked rasters (READ + UGF MASK delegated to the core) -------
    # `nemeton::read_reconfort_layer(layer = row, mask_polygon = aoi)`
    # returns a SpatRaster already masked to the selected monitoring-zone
    # polygon (spec 021 L7) : the module no longer performs ANY spatial
    # masking (no terra::mask) - strict parity with FAST / FORDEAD readers
    # (CLAUDE.md sect.1-3). Cached on manifest / zone (`aoi_r`), NOT on opacity :
    # a slider move only re-adds the cached rasters at the new opacity
    # (parity FORDEAD - the mask lives in a reactive, opacity is a render
    # param). `aoi` is the mask polygon ; passing it avoids a per-tick DB
    # round-trip (the reader would otherwise resolve it from con + zone_id).
    # Returns a named list id -> SpatRaster for every `type == "raster"` row
    # (the `vector` alert row is never passed to the reader - it rejects it).
    masked_rasters_r <- shiny::reactive({
      rm <- raster_manifest_r()
      if (is.null(rm)) return(NULL)
      aoi <- aoi_r()
      # Mission 388 : sans emprise, le coeur rendrait l'image NON decoupee avec
      # un avis en console. On ne lit rien et on le dit a l'ecran.
      if (is.null(aoi)) return(NULL)
      # spec 008 sect.4 - Ne lire QUE la couche affichee. Les couches sont
      # EXCLUSIVES (radioButtons) : lire les trois pour n'en peindre qu'une
      # masquait et materialisait deux rasters pleins pour rien, que le cache du
      # `reactive()` gardait ensuite vivants dans la session. Le masquage cote
      # coeur renvoie de l'in-memory : le cout est reel, pas theorique.
      sel <- selected_ids_r()
      keep <- as.character(rm$id) %in% sel
      if (!any(keep)) return(NULL)
      rm <- rm[keep, , drop = FALSE]
      out <- list()
      for (k in seq_len(nrow(rm))) {
        row <- rm[k, ]
        r <- tryCatch(
          nemeton::read_reconfort_layer(
            layer           = row,
            mask_polygon    = aoi,
            apply_zone_mask = TRUE
          ),
          error = function(e) {
            cli::cli_alert_warning(
              "read_reconfort_layer ({row$id}) failed: {conditionMessage(e)}")
            NULL
          }
        )
        if (!is.null(r)) out[[as.character(row$id)]] <- r
      }
      if (!length(out)) return(NULL)
      out
    })

    # ----- Mission 022 : classification `_tot` (rappel " aucune alerte ") --
    # TRUE quand la strate du menu differe de la zone du run (`_tot`).
    # `run_zone_id_r()` vaut la chaine "NA" sans `_tot` (as.character(NA)) :
    # on passe par as.integer() puis is.na(), jamais par nzchar().
    is_strate_r <- shiny::reactive({
      sel <- suppressWarnings(as.integer(zone_id_r()))
      run <- suppressWarnings(as.integer(run_zone_id_r()))
      length(sel) == 1L && length(run) == 1L &&
        !is.na(sel) && !is.na(run) && !identical(sel, run)
    })

    # Couche `classification` de la zone `_tot` : UNE relecture par run (cle =
    # manifeste + zone du run ; surtout PAS la strate ni l'opacite, sinon chaque
    # changement de strate relirait `_tot`). Paresseuse : seul l'overlay
    # l'appelle, et uniquement sur une strate distincte. Lecture
    # par le coeur avec `mask_polygon` = AOI de `_tot` - jamais
    # `apply_zone_mask = FALSE`, qui ne rend pas `_tot`.
    classification_tot_r <- shiny::reactive({
      # Appelee par l'overlay seulement quand `is_strate_r()` (donc `_tot`
      # existe) ; PAS de garde sur la strate ici (cf. ci-dessus).
      run <- suppressWarnings(as.integer(run_zone_id_r()))
      rm <- raster_manifest_r()
      if (is.null(rm)) return(NULL)
      row <- rm[as.character(rm$id) == "classification", , drop = FALSE]
      if (!nrow(row)) return(NULL)
      proj <- app_state$current_project
      if (is.null(proj) || is.null(proj$path)) return(NULL)
      con <- get_monitoring_db_connection(project = proj, read_only = TRUE)
      if (is.null(con)) return(NULL)
      on.exit(close_monitoring_db_connection(con), add = TRUE)
      aoi_tot <- tryCatch(
        get_monitoring_zone_aoi(con, run),
        error = function(e) NULL)
      if (is.null(aoi_tot)) return(NULL)
      tryCatch(
        nemeton::read_reconfort_layer(
          layer = row[1L, ], mask_polygon = aoi_tot, apply_zone_mask = TRUE),
        error = function(e) {
          cli::cli_alert_warning(
            "read_reconfort_layer (classification _tot) failed: {conditionMessage(e)}")
          NULL
        }
      )
    })

    # ----- Base map (stable widget - parity FORDEAD) --------------------
    # Depends ONLY on the current project (re-render on project change, not
    # on zone / layer / opacity). A re-render recreates the widget and would
    # otherwise drop the `input$map_click` binding + reset zoom. Tiles +
    # panes + LayersControl (UGF overlay) + framing only ; the data layers
    # (rasters) are drawn by the observer below via leafletProxy.
    output$map <- leaflet::renderLeaflet({
      proj <- app_state$current_project          # SEUL dep reactif
      i18n <- shiny::isolate(i18n_r())
      ugf  <- shiny::isolate(ugf_r())

      # " UGF " TOUJOURS dans le controle (parite Carte pixel FAST) : ses
      # polygones sont (re)dessines par l'observer reactif plus bas des que
      # `indicators_sf` est disponible (attache differee au chargement -> l'UGF
      # pouvait manquer si le render de base precedait l'attache).
      overlays <- "UGF"
      map <- leaflet::leaflet() |>
        leaflet::addProviderTiles("OpenStreetMap",     group = "OSM") |>
        leaflet::addProviderTiles("Esri.WorldImagery", group = "Satellite") |>
        leaflet::addMapPane("nemetonRaster", zIndex = 250) |>
        leaflet::addLayersControl(
          baseGroups    = c("OSM", "Satellite"),
          overlayGroups = overlays,
          options       = leaflet::layersControlOptions(collapsed = TRUE)
        )

      if (!is.null(ugf)) {
        map <- leaflet::addPolygons(
          map, data = ugf, group = "UGF", color = "#1f78b4",
          weight = 2, opacity = 0.9, fillOpacity = 0
        )
      }

      # Framing : UGF en priorite, sinon AOI de la zone de suivi.
      bb <- NULL
      if (!is.null(ugf)) {
        bb <- tryCatch(sf::st_bbox(ugf), error = function(e) NULL)
      }
      if (is.null(bb)) {
        aoi <- shiny::isolate(aoi_r())
        if (!is.null(aoi))
          bb <- tryCatch(sf::st_bbox(sf::st_transform(aoi, 4326)),
                         error = function(e) NULL)
      }
      if (!is.null(bb)) {
        map <- leaflet::fitBounds(
          map, lng1 = bb[["xmin"]], lat1 = bb[["ymin"]],
          lng2 = bb[["xmax"]], lat2 = bb[["ymax"]]
        )
      }
      map
    })

    # ----- Data layers -> leafletProxy (toggles + opacity, re-render leger)
    # addRasterImage has no dynamic opacity setter, so a slider move (or a
    # checkbox toggle, a zone change -> new AOI clip, a completed run -> new
    # manifest) re-draws the checked layers via leafletProxy. The base map,
    # zoom, base layer and UGF overlay are preserved. Mirror of FORDEAD.
    shiny::observe({
      sel     <- selected_ids_r()
      op      <- opacity_r()
      i18n    <- i18n_r()
      rm      <- raster_manifest_r()
      rasters <- masked_rasters_r()

      proxy <- leaflet::leafletProxy("map")
      # Clear every known raster group + its legend (NOT the UGF overlay),
      # then re-add the selected one.
      if (!is.null(rm)) {
        for (g in as.character(rm$id)) {
          proxy <- proxy |>
            leaflet::clearGroup(g) |>
            leaflet::removeControl(paste0("legend_", g))
        }
      }
      if (!is.null(rm) && !is.null(rasters)) {
        for (k in seq_len(nrow(rm))) {
          id <- as.character(rm$id[k])
          if (id %in% sel && !is.null(rasters[[id]])) {
            proxy <- .add_raster(proxy, rasters[[id]], rm[k, ], op, i18n)
          }
        }
      }
      proxy
    })

    # UGF overlay via leafletProxy (reactif sur le projet) : (re)dessine les
    # polygones UGF des que `indicators_sf` est attache - corrige la
    # disparition de l'UGF quand le render de base precedait l'attache
    # differee. Parite avec la Carte pixel FAST / FORDEAD.
    shiny::observe({
      ugf <- ugf_r()
      proxy <- leaflet::leafletProxy("map") |> leaflet::clearGroup("UGF")
      if (is.null(ugf) || !nrow(ugf)) return()
      leaflet::addPolygons(
        proxy, data = ugf, group = "UGF", color = "#1f78b4",
        weight = 2, opacity = 0.9, fillOpacity = 0)
    })

    # Force the controls / map / overlay to render even while the sub-tab is
    # hidden (the Suivi navset toggles nav_panels via nav_show/nav_hide,
    # which leaves Shiny's per-output visibility detection unreliable). Same
    # rationale as the FORDEAD / FAST map modules.
    shiny::outputOptions(output, "controls", suspendWhenHidden = FALSE)
    shiny::outputOptions(output, "map",      suspendWhenHidden = FALSE)
    shiny::outputOptions(output, "overlay",  suspendWhenHidden = FALSE)

    # ----- Pixel diagnostic on map click --------------------------------
    # Mirror of the FORDEAD pixel click, adapted to RECONFORT : the series
    # carries CRSWIR + CRre observed only (no harmonic prediction / seuil).
    shiny::observeEvent(input$map_click, {
      i18n <- i18n_r()
      zone <- run_zone_id_r()
      if (is.null(zone) || !isTRUE(nzchar(zone))) return()
      proj <- app_state$current_project
      if (is.null(proj) || is.null(proj$path)) return()
      cd <- .reconfort_cache_dir(proj)
      if (is.na(cd)) return()
      # Run affiche (" Afficher l'existant "), NULL = le dernier : la serie doit
      # etre celle de la carte.
      rid <- run_effectif_r()
      lat <- input$map_click$lat
      lng <- input$map_click$lng
      if (is.null(lat) || is.null(lng)) return()
      # Mission 187 : la serie est lue dans la source LUE par la carte (apres
      # repli eventuel), jamais dans un choix propre au graphique.
      # Le manifeste en memoire (run frais) ne dit pas sa source : on prend alors
      # celle que la ligne de la carte affiche (`$lue`, metadonnees du run), pas
      # la source declaree (un run replie THEIA -> Sen2Cor serait refuse a tort).
      info_carte <- .source_s2_info_projet(
        "reconfort", proj, as.integer(zone),
        lecture = .source_s2_lecture(manifest_r()), run_id = rid)
      src_carte <- info_carte$lue

      # Message " calcul en cours " affiche TOUT DE SUITE (parite Cartes
      # FAST / FORDEAD). La lecture de la serie CRSWIR/CRre + le trace plotly
      # sont deferes via `session$onFlushed` pour que la notification parte au
      # client AVANT le calcul (un observateur synchrone ne flushe l'UI qu'a
      # sa sortie). `on.exit` retire la notif quoi qu'il arrive (succes, " pas
      # de donnees ", erreur).
      .notif_id <- session$ns("reconfort_pixel_loading")
      shiny::showNotification(
        i18n$t("monitoring_pixel_map_computing"),
        id = .notif_id, type = "message", duration = NULL
      )
      session$onFlushed(function() {
        on.exit(shiny::removeNotification(.notif_id, session = session),
                add = TRUE)
      # `onFlushed` s'execute HORS consommateur reactif : on enveloppe tout le
      # calcul dans `shiny::isolate()` (parite Cartes FAST / FORDEAD). Les
      # valeurs reactives (zone, proj, cd, lat, lng, i18n) ont deja ete
      # capturees plus haut en contexte reactif.
      shiny::isolate({
      s <- tryCatch(
        .s2_avec_dossiers(nemeton::read_reconfort_pixel_series(
          con       = NULL,   # spec : con reserve, NULL accepte
          zone_id   = as.integer(zone),
          xy        = c(lng, lat),
          crs       = 4326,
          run_id    = rid,    # run affiche, NULL = dernier run
          cache_dir = cd,
          source_s2 = src_carte
        )),
        error = function(e) {
          cli::cli_alert_warning(sprintf(
            "read_reconfort_pixel_series failed: %s", conditionMessage(e)))
          NULL
        }
      )
      # Mission 187 : serie d'une autre source que la carte -> refusee, message.
      if (!is.null(s) && nrow(s) &&
          !.source_s2_serie_conforme(.source_s2_lecture(s), src_carte)) {
        shiny::showNotification(
          .source_s2_message_pas_de_serie(src_carte, i18n),
          type = "warning", duration = 8
        )
        return()
      }
      if (is.null(s) || !nrow(s)) {
        shiny::showNotification(
          i18n$t("monitoring_reconfort_pixel_no_data"),
          type = "warning", duration = 8
        )
        return()
      }

      species <- attr(s, "species")
      v_model <- attr(s, "v_model")
      subtitle_bits <- c(
        if (!is.null(species) && length(species) == 1L && !is.na(species))
          sprintf("%s : %s", i18n$t("monitoring_reconfort_species"), species),
        if (!is.null(v_model) && length(v_model) == 1L && !is.na(v_model))
          sprintf("%s : %s", i18n$t("monitoring_reconfort_model"), v_model)
      )
      subtitle <- if (length(subtitle_bits))
        paste(subtitle_bits, collapse = " \u2014 ") else NULL

      # Planche 4 panneaux (Partie B) : TOUT le derive vient du coeur
      # (`nemeton::prepare_pixel_dieback_series()`), le trace pur est delegue
      # a `plot_pixel_dieback()` (regles 1-3 : zero calcul dans l'app). Le
      # rendu est reactif aux controles `pixel_smooth` / `pixel_points` de la
      # modale : basculer le lissage / les points brutes re-render la planche
      # sans nouveau clic (le `s` du pixel clique est capture par la closure).
      output$pixel_ts_plot <- plotly::renderPlotly({
        prepared <- nemeton::prepare_pixel_dieback_series(
          s, smooth = input$pixel_smooth %||% "light"
        )
        plotly::config(
          plot_pixel_dieback(
            prepared,
            opts = list(show_points = isTRUE(input$pixel_points %||% TRUE),
                        species = species, v_model = v_model,
                        lat = lat, lng = lng),
            i18n = i18n_r()
          ),
          responsive = TRUE
        )
      })
      # Repli non-graphique (WCAG 2.1 AA) : la serie brute du pixel en table DT.
      output$pixel_ts_table <- DT::renderDT({
        tbl <- data.frame(
          date   = as.Date(s$obs_date),
          CRswir = round(as.numeric(s$crswir_obs), 4L),
          CRre   = round(as.numeric(s$crre_obs), 4L)
        )
        DT::datatable(tbl, rownames = FALSE,
                      options = list(pageLength = 8L, dom = "tip"))
      })

      # Modale plein ecran (parite FORDEAD). Controles lissage/points en tete,
      # sous-titre espece/modele conserve, planche agrandie (~760 px) + table
      # DT equivalente en repli accessible.
      shiny::showModal(shiny::modalDialog(
        title = htmltools::tagList(
          htmltools::span(sprintf(
            i18n$t("monitoring_reconfort_pixel_modal_title_fmt"),
            round(lat, 5), round(lng, 5)
          )),
          htmltools::tags$button(
            type = "button",
            class = "btn btn-sm btn-outline-secondary",
            style = paste("position: absolute; top: 0.75rem;",
                          "right: 0.75rem; z-index: 2;"),
            title = i18n$t("monitoring_pixel_map_fullscreen"),
            onclick = paste0(
              "this.closest('.modal-dialog').classList.toggle('modal-fullscreen');",
              "setTimeout(function(){window.dispatchEvent(new Event('resize'));},250);"),
            bsicons::bs_icon("arrows-fullscreen")
          )
        ),
        size  = "xl",
        easyClose = TRUE,
        footer = shiny::modalButton(i18n$t("close")),
        htmltools::tags$style(htmltools::HTML(
          ".modal-fullscreen .pixel-ts-wrap{height:calc(100vh - 220px) !important;}"
        )),
        # Controles d'affichage (aucun impact metier : smooth passe au coeur,
        # points = simple toggle de traces). Lissage fort volontairement absent
        # (le coeur n'offre que none/light).
        #
        # v0.106.4 - TOUT SUR UNE SEULE LIGNE : " Lissage : Aucun / Leger "
        # + " Observations brutes ". Shiny rend chaque input dans un
        # form-group bloc (label AU-DESSUS des options, marge basse), d'ou les
        # deux lignes precedentes. Le CSS `.pixel-ctl` ci-dessous remet le
        # label du groupe radio en ligne avec ses options et annule les marges.
        htmltools::tags$style(htmltools::HTML(paste0(
          ".pixel-ctl .shiny-input-container,.pixel-ctl .form-group",
          "{margin-bottom:0 !important;}",
          ".pixel-ctl .control-label",
          "{display:inline-block;margin:0 .5rem 0 0;}",
          ".pixel-ctl .shiny-options-group",
          "{display:inline-flex;gap:.75rem;vertical-align:middle;}",
          ".pixel-ctl .checkbox,.pixel-ctl .form-check{margin:0;}"
        ))),
        htmltools::div(
          class = "pixel-ctl d-flex align-items-center gap-3 mb-2",
          shiny::radioButtons(
            session$ns("pixel_smooth"), i18n$t("pixel_smooth_label"),
            choiceNames  = list(i18n$t("pixel_smooth_none"),
                                i18n$t("pixel_smooth_light")),
            choiceValues = list("none", "light"),
            selected = "light", inline = TRUE
          ),
          shiny::checkboxInput(
            session$ns("pixel_points"), i18n$t("pixel_points_label"), TRUE
          )
        ),
        if (!is.null(subtitle))
          htmltools::div(class = "small text-muted mb-2", subtitle),
        htmltools::div(
          class = "pixel-ts-wrap", role = "img",
          `aria-label` = i18n$t("pixel_plot_alt"),
          style = "height: 760px;",
          plotly::plotlyOutput(session$ns("pixel_ts_plot"), height = "100%")
        ),
        # Mission 109 : source de la serie (et repli, si le coeur a servi l'autre
        # source) ; sous la serie, comme sous chaque carte.
        # Meme info (donc meme mention de repli) que sous la carte.
        .source_s2_ligne_ui(info_carte, i18n),
        htmltools::tags$details(
          class = "mt-2",
          htmltools::tags$summary(i18n$t("pixel_table_label")),
          DT::DTOutput(session$ns("pixel_ts_table"))
        )
      ))
      })  # fin shiny::isolate (calcul differe hors contexte reactif)
      }, once = TRUE)  # fin session$onFlushed
    })

    # `validity` : expose pour que le PARENT (mod_monitoring) rende le bandeau
    # " hors domaine de calibration " dans la barre laterale, au meme
    # emplacement/style que FORDEAD (parite). NULL si l'AOI est irresolue.
    invisible(list(validity = validity_r))
  })
}

# Emprise de la zone de suivi et raison de son absence : "attente" (zone ou
# projet pas encore la), "base" (injoignable), "absente", "ok".
.reconfort_aoi <- function(zone, proj) {
  rien <- function(cas) list(aoi = NULL, cas = cas)
  if (is.null(zone) || !isTRUE(nzchar(zone)) || is.null(proj$path)) {
    return(rien("attente"))
  }
  con <- tryCatch(get_monitoring_db_connection(project = proj, read_only = TRUE),
                  error = function(e) NULL)
  if (is.null(con)) return(rien("base"))
  on.exit(close_monitoring_db_connection(con), add = TRUE)
  aoi <- tryCatch(get_monitoring_zone_aoi(con, as.integer(zone)),
                  error = function(e) e)
  if (inherits(aoi, "error")) return(rien("base"))
  if (is.null(aoi)) return(rien("absente"))
  list(aoi = aoi, cas = "ok")
}

.reconfort_avis_emprise <- function(cas) {
  switch(cas, base = "reconfort_emprise_base",
         absente = "reconfort_emprise_manquante")
}
