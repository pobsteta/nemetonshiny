#' Family Indicator Module - Server
#'
#' @description
#' Generic server module for displaying one indicator family.
#' Used for all 12 families (C, B, W, A, F, L, T, R, S, P, E, N).
#'
#' @param id Character. Module namespace ID.
#' @param family_code Character. Single-letter family code.
#' @param app_state reactiveValues. Application state containing current_project.
#'
#' @return NULL (called for side effects)
#'
#' @noRd
mod_family_server <- function(id, family_code, app_state) {
  shiny::moduleServer(id, function(input, output, session) {

    family_config <- get_family_config(family_code)

    # ================================================================
    # REACTIVE: Extract family indicator columns from project
    # ================================================================
    # R5 deperissement (32e indicateur, CONDITIONNEL) : injecte en direct
    # depuis les alertes de la zone de suivi liee, a l'identique du radar
    # (mod_synthesis). Best-effort - sans zone / sans alerte, l'sf est rendu
    # inchange et la famille R reste R1-R4. N'enrichit QUE la famille R
    # (les 11 autres n'ont pas de R5 -> on evite le cout DB + spatial).
    # `project$indicators == st_drop_geometry(project$indicators_sf)`
    # (cf. attach_indicators_sf), donc les deux reactifs ci-dessous derivent
    # de cette meme source enrichie : la colonne R5 apparait cote config
    # (deja listee dans INDICATOR_FAMILIES$R) ET cote donnees.
    # P4 calcule UNE fois par rendu, partage par le panneau P4 et la carte/le
    # tableau de la famille P. NULL hors famille P.
    p4_res <- shiny::reactive({
      if (!identical(toupper(family_code), "P")) return(NULL)
      project <- app_state$current_project
      if (is.null(project)) return(NULL)
      tryCatch(p4_calculer(project, project_family_scores(project)),
               error = function(e) NULL)
    })

    enriched_sf <- shiny::reactive({
      project <- app_state$current_project
      if (is.null(project)) return(NULL)
      base_sf <- project$indicators_sf
      # Fallback: some projects only carry `indicators` and it is itself an
      # sf (geoarrow). Use it so the family page keeps working without a
      # separate `indicators_sf` (parity with the previous behaviour).
      if (is.null(base_sf) || !inherits(base_sf, "sf")) {
        if (inherits(project$indicators, "sf")) base_sf <- project$indicators
      }
      if (is.null(base_sf) || !inherits(base_sf, "sf") || nrow(base_sf) == 0L) {
        return(NULL)
      }
      if (identical(toupper(family_code), "R")) {
        # R5 (deperissement, alertes suivi) + R6/R7 (sensibilite / gel, resultat
        # reGeneration persiste) : injectes pour etre affiches et comptes a cote
        # de R1-R4 des qu'ils sont accessibles. Best-effort chacun.
        # Leur `_norm` est ajoute comme a la lecture du parquet : la vue
        # prefere les notes 0-100 et ne doit pas melanger les echelles.
        .add_normalized_indicators(
          add_regen_r_indicators(add_r5_to_indicators(base_sf, project), project),
          quiet = TRUE)
      } else if (identical(toupper(family_code), "P")) {
        # P4 est calcule a la demande (absent du parquet) : meme traitement
        # que R5 pour la famille R. Sans P4 la table est rendue inchangee.
        .add_normalized_indicators(
          add_p4_to_indicators(base_sf, project, res = p4_res()), quiet = TRUE)
      } else {
        base_sf
      }
    })

    indicators_data <- shiny::reactive({
      sf_enriched <- enriched_sf()
      if (is.null(sf_enriched)) return(NULL)

      df <- tryCatch(sf::st_drop_geometry(sf_enriched),
                     error = function(e) {
                       geo_col <- attr(sf_enriched, "sf_column") %||% "geometry"
                       result <- sf_enriched[, setdiff(names(sf_enriched), geo_col),
                                             drop = FALSE]
                       class(result) <- "data.frame"
                       result
                     })

      all_cols <- names(df)

      # Try both short codes (C1, C2) and long-form column names
      candidates <- c(family_config$indicators, family_config$column_names)
      matched <- character(0)
      for (col in candidates) {
        norm_col <- paste0(col, "_norm")
        if (norm_col %in% all_cols) {
          matched <- c(matched, norm_col)
        } else if (col %in% all_cols) {
          matched <- c(matched, col)
        }
      }

      matched <- unique(matched)

      # UN INDICATEUR NON CALCULE NE PREND PAS DE COLONNE. Une colonne
      # entierement vide occupe une carte, une colonne du tableau et une case du
      # radar pour ne rien dire - et laisse croire a une mesure nulle plutot
      # qu'a une mesure absente. Ce qui n'a pas ete calcule sort de la vue ; la
      # RAISON, elle, reste dite (cf. `indicator_na_banner()`, qui traduit le
      # statut des indicateurs ainsi ecartes).
      vides <- vapply(matched, function(cc) all(is.na(df[[cc]])), logical(1))
      ecartes <- matched[vides]
      matched <- matched[!vides]

      if (length(matched) == 0) return(NULL)

      # Keep the UGF identifier + display metadata + matched indicators.
      # Rows are always keyed by ug_id with label / groupe / refs.
      meta_cols <- intersect(
        c("ug_id", "label", "groupe", "cadastral_refs",
          "surface_m2", "surface_sig_m2", "n_tenements"),
        all_cols
      )

      # Les colonnes de cause (`.a5_status`, `.r5_status`) suivent leur
      # indicateur jusqu'ici, sinon le bandeau qui explique un axe vide n'aurait
      # rien a lire. Elles sont textuelles et prefixees : `get_indicator_cols()`
      # ne les prend pas pour des indicateurs, ni le tableau, ni les stats.
      # Les statuts des indicateurs ECARTES sont conserves eux aussi : c'est
      # tout ce qui reste pour dire POURQUOI ils ne sont pas la.
      status_cols <- intersect(
        unique(vapply(c(matched, ecartes),
                      function(col) .indicator_status_col(col) %||% NA_character_,
                      character(1), USE.NAMES = FALSE)),
        all_cols
      )

      df[, c(meta_cols, matched, status_cols), drop = FALSE]
    })

    # ================================================================
    # REACTIVE: UGF sf (geometry + selected indicator columns)
    # ================================================================
    indicators_sf <- shiny::reactive({
      ind_data <- indicators_data()
      if (is.null(ind_data)) return(NULL)

      sf_all <- enriched_sf()
      if (is.null(sf_all) || !inherits(sf_all, "sf")) return(NULL)

      matched <- setdiff(names(ind_data),
                         c("ug_id", "label", "groupe", "cadastral_refs",
                           "surface_m2", "surface_sig_m2", "n_tenements"))
      keep <- intersect(c("ug_id", "label", "groupe", "cadastral_refs",
                          matched, attr(sf_all, "sf_column") %||% "geometry"),
                        names(sf_all))
      sf_all[, keep, drop = FALSE]
    })

    # ================================================================
    # OUTPUT: Dynamic maps row - adapts to number of indicators
    # ================================================================
    output$maps_row <- shiny::renderUI({
      ns <- session$ns
      i18n <- get_i18n(app_state$language)
      sf_data <- indicators_sf()

      if (is.null(sf_data)) {
        return(bslib::layout_columns(
          col_widths = c(12),
          bslib::card(
            bslib::card_body(
              htmltools::div(
                class = "text-muted text-center p-4",
                i18n$t("no_data")
              )
            )
          )
        ))
      }

      ind_cols <- get_indicator_cols(sf_data)
      n <- length(ind_cols)
      if (n == 0) {
        return(bslib::layout_columns(
          col_widths = c(12),
          bslib::card(
            bslib::card_body(
              htmltools::div(
                class = "text-muted text-center p-4",
                i18n$t("no_data")
              )
            )
          )
        ))
      }

      # Toutes les cartes indicateurs de la famille sur UNE seule ligne :
      # flexbox a largeurs egales (`flex: 1 1 0`) + `flex-nowrap`. Le grid
      # Bootstrap 12 colonnes ne repartit pas 5 cartes egalement (12/5 non
      # entier) : avec R5, la famille Risques & Resilience (5 indicateurs)
      # debordait sur 2 lignes (4 + 1). Le flex gere n'importe quel n (1..5)
      # sur une ligne, cartes de largeur egale. `min-width: 0` laisse la carte
      # Leaflet retrecir sous la largeur de son contenu (sinon overflow).
      map_cols <- lapply(seq_len(n), function(i) {
        map_id <- paste0("map", i)
        htmltools::div(
          style = "flex: 1 1 0; min-width: 0;",
          htmltools::div(
            class = "family-map-wrapper",
            leaflet::leafletOutput(ns(map_id), height = "400px")
          ),
          # Sous la carte grise : la raison, quand le coeur l'a nommee.
          indicator_na_banner(sf_data, ind_cols[i], i18n),
          # P2 / E1 en mode IFN (spec 054) : echelon, RSE, et ce que la valeur
          # n'est PAS. Lu sur l'sf enrichi, qui porte la valeur brute et les
          # colonnes annexes que la vue filtree ne garde pas.
          production_ifn_banner(enriched_sf(), ind_cols[i], i18n),
          # T2 mesure sur FORMS-T (spec 060) : un T2 de 92 se lit "8 % du
          # couvert perdu". Memes colonnes annexes, meme sf enrichi.
          t2_forms_t_banner(enriched_sf(), ind_cols[i], i18n),
          t3_source_banner(enriched_sf(), ind_cols[i], i18n,
                           app_state$current_project$metadata),
          # T4 vitalite dynamique (spec 068) : accroissement observe / attendu
          # et la reference sur laquelle le score est centre.
          t4_vitalite_banner(enriched_sf(), ind_cols[i], i18n),
          # B4 / L3 (spec 064) : la methode qui a produit la valeur, a lire
          # avant de la comparer.
          methode_banner(enriched_sf(), ind_cols[i], i18n),
          # N5 (spec 064) : l'annee de l'embedding AlphaEarth lu.
          n5_annee_banner(sf_data, ind_cols[i],
                          aef_annee(app_state$current_project$path), i18n),
          # N5 calcule sur une reference RELATIVE (mission 299b) : a dire.
          n5_reference_banner(enriched_sf(), ind_cols[i], i18n)
        )
      })

      htmltools::div(
        class = "d-flex flex-nowrap gap-2 mb-3",
        map_cols
      )
    })

    # ================================================================
    # OUTPUT: Production du massif + ratios de prelevement (famille P,
    # spec 054 S3 bis). Calcules par le worker de calcul quand P2 est en
    # mode IFN ; rien a montrer sinon.
    # ================================================================
    output$production_ifn_panel <- shiny::renderUI({
      if (!identical(toupper(family_code), "P")) return(NULL)
      sf_all <- enriched_sf()
      if (is.null(sf_all) ||
          is.null(.production_display_mode(sf_all, "indicateur_p2_station"))) {
        return(NULL)
      }
      production_ifn_panel(
        read_production_ifn_summary(app_state$current_project$path),
        get_i18n(app_state$language))
    })

    # ================================================================
    # OUTPUT: P4, rendement net du risque (famille P, spec 072). Calcule par
    # le coeur via service_p4.R ; vide sans vocation declaree.
    # ================================================================
    output$p4_panel <- shiny::renderUI({
      if (!identical(toupper(family_code), "P")) return(NULL)
      project <- app_state$current_project
      p4_panel(p4_res(), get_i18n(app_state$language))
    })

    # Render maps dynamically
    shiny::observe({
      sf_data <- indicators_sf()
      if (is.null(sf_data)) return()

      i18n <- get_i18n(app_state$language)
      ind_cols <- get_indicator_cols(sf_data)
      full_sf <- enriched_sf()

      lapply(seq_along(ind_cols), function(i) {
        map_id <- paste0("map", i)
        output[[map_id]] <- leaflet::renderLeaflet({
          make_indicator_leaflet(sf_data, ind_cols[i],
                                 indicator_display_label(full_sf, ind_cols[i], i18n))
        })
      })
    })

    # ================================================================
    # OUTPUT: Indicator data table
    # ================================================================
    output$indicator_table <- DT::renderDataTable({
      ind_data <- indicators_data()
      if (is.null(ind_data)) return(NULL)

      # Drop geometry if present
      if (inherits(ind_data, "sf")) {
        ind_data <- sf::st_drop_geometry(ind_data)
      }

      # Keep only: label (UGF), groupe, and indicator values.
      # Indicator columns are everything numeric that's not UGF /
      # parcel metadata (same rule as get_indicator_cols()).
      ind_cols <- get_indicator_cols(ind_data)
      keep <- intersect(c("label", "groupe", ind_cols), names(ind_data))
      coupes <- if (any(sub("_norm$", "", ind_cols) %in% .CHM_INDICATEURS)) {
        chm_coupes_libelles(app_state$current_project$metadata,
                            .chm_ids(ind_data),
                            get_i18n(app_state$language))
      }
      ind_data <- ind_data[, keep, drop = FALSE]

      # Round numeric columns
      num_cols <- vapply(ind_data, is.numeric, logical(1))
      ind_data[num_cols] <- lapply(ind_data[num_cols], round, digits = 3)

      # Clean column names: use short codes (B1, B2, C1, etc.) for
      # indicators; keep Label / Groupe headers in plain French.
      i18n <- get_i18n(app_state$language)
      clean_names <- vapply(names(ind_data), function(col) {
        if (col == "label")  return("Label UGF")
        if (col == "groupe") return(get_groupes_field_label(
          app_state$current_project$metadata$groupes_profile,
          lang = app_state$language %||% "fr"
        ))
        base <- sub("_norm$", "", col)
        for (fam in INDICATOR_FAMILIES) {
          if (!is.null(fam$column_names) && base %in% fam$column_names) {
            idx <- which(fam$column_names == base)
            if (idx <= length(fam$indicators)) return(fam$indicators[idx])
          }
        }
        base
      }, character(1))
      names(ind_data) <- clean_names
      if (!is.null(coupes) && any(nzchar(coupes))) {
        ind_data[[get_i18n(app_state$language)$t("chm_coupes_colonne")]] <- coupes
      }

      DT::datatable(ind_data,
                     selection = "single",
                     rownames = TRUE,
                     options = list(
                       pageLength = 10,
                       scrollX = TRUE,
                       autoWidth = FALSE,
                       columnDefs = list(
                         list(width = "80px", targets = "_all")
                       ),
                       language = list(
                         url = if (identical(app_state$language, "fr"))
                           "//cdn.datatables.net/plug-ins/1.13.7/i18n/fr-FR.json"
                         else ""
                       )
                     ),
                     class = "table table-striped table-hover table-bordered")
    })

    # ================================================================
    # OBSERVER: Click on table row -> zoom to parcel on maps
    # ================================================================
    shiny::observeEvent(input$indicator_table_rows_selected, {
      row_idx <- input$indicator_table_rows_selected
      if (is.null(row_idx) || length(row_idx) == 0) return()

      sf_data <- indicators_sf()
      if (is.null(sf_data)) return()

      # Resolve selected parcel via ID (not row index, which changes after sort)
      ind_data <- indicators_data()
      if (is.null(ind_data) || row_idx > nrow(ind_data)) return()

      # Rows are keyed by ug_id - resolve selection through it, not
      # by row index (which changes after sort / search in DataTables).
      if ("ug_id" %in% names(ind_data) && "ug_id" %in% names(sf_data)) {
        selected_id <- ind_data[["ug_id"]][row_idx]
        sf_match <- which(sf_data[["ug_id"]] == selected_id)
        if (length(sf_match) == 0) return()
        selected <- sf_data[sf_match[1], ]
      } else {
        if (row_idx > nrow(sf_data)) return()
        selected <- sf_data[row_idx, ]
      }
      selected_wgs84 <- sf::st_transform(selected, 4326)
      bbox <- sf::st_bbox(selected_wgs84)

      # Expand bbox by 20% in each direction for comfortable view
      dx <- (bbox[["xmax"]] - bbox[["xmin"]]) * 0.2
      dy <- (bbox[["ymax"]] - bbox[["ymin"]]) * 0.2
      # Ensure a minimum padding for very small parcels
      dx <- max(dx, 0.001)
      dy <- max(dy, 0.001)

      lng1 <- bbox[["xmin"]] - dx
      lat1 <- bbox[["ymin"]] - dy
      lng2 <- bbox[["xmax"]] + dx
      lat2 <- bbox[["ymax"]] + dy

      # Compute popup content and centroid
      i18n <- get_i18n(app_state$language)
      centroid <- sf::st_coordinates(suppressWarnings(sf::st_centroid(selected_wgs84)))
      popup_lng <- centroid[1, 1]
      popup_lat <- centroid[1, 2]

      ind_cols <- get_indicator_cols(sf_data)
      # Popup header: the UGF label (user-assigned, e.g. "TSF-Sud"),
      # with ug_id as fallback and row index as last resort.
      ug_label <- if ("label" %in% names(sf_data)) {
        as.character(selected_wgs84[["label"]])
      } else if ("ug_id" %in% names(sf_data)) {
        as.character(selected_wgs84[["ug_id"]])
      } else {
        as.character(row_idx)
      }
      dropped <- sf::st_drop_geometry(selected_wgs84)

      full_sf <- enriched_sf()
      popup_lines <- vapply(ind_cols, function(col) {
        label <- indicator_display_label(full_sf, col, i18n)
        val <- dropped[[col]]
        # B4 / L3 : la methode de calcul a cote de la valeur (rien si absente).
        meth <- .methode_pour_unite(full_sf, dropped, col, i18n)
        # N5 : l'annee de l'embedding AlphaEarth (cache du projet).
        if (!nzchar(meth)) {
          meth <- .n5_annee_etiquette(
            col, aef_annee(app_state$current_project$path), i18n)
        }
        sprintf("%s: %s%s", label, if (is.na(val)) "NA" else round(val, 3),
                if (nzchar(meth)) paste0(" (", meth, ")") else "")
      }, character(1))
      # Le libelle d'UGF est une saisie de l'utilisateur : echappe.
      popup_html <- paste0("<strong>", htmltools::htmlEscape(ug_label),
                           "</strong><br/>",
                           paste(popup_lines, collapse = "<br/>"))
      # Coupe posterieure a la mesure de hauteur (mission 365).
      if (any(family_config$column_names %in% .CHM_INDICATEURS)) {
        coupe <- chm_coupes_libelles(app_state$current_project$metadata,
                                     .chm_ids(dropped)[1L], i18n)
        if (length(coupe) == 1L && nzchar(coupe)) {
          popup_html <- paste0(popup_html, "<br/><em>",
                               htmltools::htmlEscape(coupe), "</em>")
        }
      }
      # B5 (spec 067) : profil vertical et densite dans la fiche de l'UGF, dans
      # la famille qui porte B5 seulement. Les colonnes `.b5_*` ne sont que
      # dans l'sf enrichi, d'ou la recherche par ug_id.
      if ("indicateur_b5_stratification" %in%
          c(family_config$indicators, family_config$column_names) &&
          is.data.frame(full_sf) && ".b5_status" %in% names(full_sf)) {
        ligne_b5 <- if ("ug_id" %in% names(full_sf) &&
                        "ug_id" %in% names(dropped)) {
          full_sf[full_sf[["ug_id"]] %in% dropped[["ug_id"]], , drop = FALSE]
        } else {
          NULL
        }
        b5_tag <- b5_profil_tag(
          if (!is.null(ligne_b5)) sf::st_drop_geometry(ligne_b5) else NULL,
          i18n)
        if (!is.null(b5_tag)) {
          popup_html <- paste0(popup_html, as.character(b5_tag))
        }
      }

      # Zoom all maps and show popup
      for (i in seq_along(ind_cols)) {
        local({
          map_id <- paste0("map", i)
          leaflet::leafletProxy(map_id, session) |>
            leaflet::fitBounds(lng1 = lng1, lat1 = lat1, lng2 = lng2, lat2 = lat2) |>
            leaflet::clearPopups() |>
            leaflet::addPopups(lng = popup_lng, lat = popup_lat, popup = popup_html)
        })
      }
    })

    # ================================================================
    # OUTPUT: Analysis - descriptive statistics + alerts
    # ================================================================
    output$analysis_stats <- shiny::renderUI({
      i18n <- get_i18n(app_state$language)
      ind_data <- indicators_data()
      if (is.null(ind_data)) return(NULL)

      if (inherits(ind_data, "sf")) {
        ind_data <- sf::st_drop_geometry(ind_data)
      }

      ind_cols <- get_indicator_cols(ind_data)
      if (length(ind_cols) == 0) return(NULL)
      full_sf <- enriched_sf()

      # Build stats table for each indicator
      stats_rows <- lapply(ind_cols, function(col) {
        vals <- ind_data[[col]]
        n_total <- length(vals)
        n_na <- sum(is.na(vals))
        vals_clean <- vals[!is.na(vals)]
        n <- length(vals_clean)

        if (n == 0) return(NULL)

        mn <- min(vals_clean)
        mx <- max(vals_clean)
        avg <- mean(vals_clean)
        med <- stats::median(vals_clean)
        sd_val <- if (n > 1) stats::sd(vals_clean) else 0
        cv <- if (avg != 0) abs(sd_val / avg) * 100 else 0

        label <- indicator_display_label(full_sf, col, i18n)
        tooltip_text <- get_indicator_tooltip(col, app_state$language)
        doc_row <- get_indicator_doc(col, app_state$language)

        # Alerts
        alerts <- list()
        if (cv > 50) {
          alerts <- c(alerts, list(htmltools::div(
            class = "text-warning small",
            shiny::icon("exclamation-triangle"),
            " ", i18n$t("alert_high_variability")
          )))
        }
        if (n_na > 0) {
          msg <- gsub("\\{n\\}", n_na, gsub("\\{total\\}", n_total,
                       i18n$t("alert_many_na")))
          alerts <- c(alerts, list(htmltools::div(
            class = "text-danger small",
            shiny::icon("exclamation-circle"),
            " ", msg
          )))
        }

        # Build label with tooltip if available, then the fact-sheet link.
        # Les deux affordances sont independantes : un indicateur peut avoir une
        # infobulle sans fiche (le cas general) ou l'inverse. `tagList` laisse
        # tomber les NULL, il n'y a donc pas de branche a ecrire pour chaque
        # combinaison.
        label_element <- htmltools::tagList(
          htmltools::tags$strong(label),
          if (!is.null(tooltip_text)) {
            bslib::tooltip(
              htmltools::tags$span(
                class = "ms-1 text-info",
                style = "cursor: help;",
                shiny::icon("circle-info", class = "fa-sm")
              ),
              tooltip_text
            )
          },
          doc_icon(doc_row, app_state$language, i18n)
        )

        htmltools::div(
          class = "mb-3",
          label_element,
          htmltools::tags$table(
            class = "table table-sm table-borderless mb-1",
            style = "font-size: 0.85em;",
            htmltools::tags$tbody(
              htmltools::tags$tr(
                htmltools::tags$td(i18n$t("stat_n")),
                htmltools::tags$td(class = "text-end", n),
                htmltools::tags$td(i18n$t("stat_min")),
                htmltools::tags$td(class = "text-end", round(mn, 3))
              ),
              htmltools::tags$tr(
                htmltools::tags$td(i18n$t("stat_max")),
                htmltools::tags$td(class = "text-end", round(mx, 3)),
                htmltools::tags$td(i18n$t("stat_mean")),
                htmltools::tags$td(class = "text-end", round(avg, 3))
              ),
              htmltools::tags$tr(
                htmltools::tags$td(i18n$t("stat_median")),
                htmltools::tags$td(class = "text-end", round(med, 3)),
                htmltools::tags$td(i18n$t("stat_sd")),
                htmltools::tags$td(class = "text-end", round(sd_val, 3))
              )
            )
          ),
          if (length(alerts) > 0) htmltools::tagList(alerts)
        )
      })

      htmltools::div(
        htmltools::tagList(stats_rows)
      )
    })

    # ================================================================
    # AI ANALYSIS: Generate analysis via ellmer/Claude
    # ================================================================
    shiny::observeEvent(input$ai_generate, {
      if (deny_if_readonly(app_state)) return()
      i18n <- get_i18n(app_state$language)

      # Check API key for providers that require one
      provider <- get_app_config("llm_provider", "anthropic")
      key_var <- get_llm_api_key_var(provider)
      if (!is.null(key_var) && nchar(Sys.getenv(key_var)) == 0) {
        msg <- gsub("\\{key_var\\}", key_var, i18n$t("ai_no_api_key"))
        shiny::showNotification(
          msg,
          type = "warning",
          duration = 8
        )
        return()
      }

      ind_data <- indicators_data()
      if (is.null(ind_data)) return()

      # Disable button during call
      shiny::updateActionButton(session, "ai_generate",
                                label = i18n$t("ai_generating"),
                                icon = shiny::icon("spinner", class = "fa-spin"))

      # Show notification while AI is thinking
      notif_id <- shiny::showNotification(
        htmltools::div(
          shiny::icon("spinner", class = "fa-spin me-2"),
          i18n$t("ai_generating")
        ),
        type = "message",
        duration = NULL
      )

      language <- if (identical(app_state$language, "fr")) "fran\u00e7ais" else "English"
      prompt <- build_analysis_prompt(family_config, ind_data, language)
      expert <- input$expert_profile %||% "generalist"
      system_prompt <- build_system_prompt(language, expert = expert)

      # Appel LLM HORS de la boucle Shiny (10 a 60 s) : il gelait toutes les
      # sessions. La reponse est appliquee par l'observateur de `ai_task`.
      ai_ctx$notif <- notif_id
      ai_ctx$pid <- shiny::isolate(app_state$project_id)
      ai_task$invoke(system_prompt, prompt)
    })

    ai_ctx <- new.env(parent = emptyenv())
    ai_task <- shiny::ExtendedTask$new(function(system_prompt, prompt) {
      llm_chat_async(system_prompt, prompt)
    })
    shiny::observeEvent(ai_task$status(), {
      st <- ai_task$status()
      if (!st %in% c("success", "error")) return()
      i18n <- get_i18n(app_state$language)
      if (!is.null(ai_ctx$notif)) shiny::removeNotification(ai_ctx$notif)
      # Restore button. L'icone doit etre celle de l'accent IA : la restaurer
      # en " robot " reviendrait a defaire l'accent des la premiere generation.
      shiny::updateActionButton(session, "ai_generate",
                                label = i18n$t("ai_generate"),
                                icon = bsicons::bs_icon("stars"))
      # Projet change entre-temps : ne pas ecrire ce commentaire dans l'autre.
      if (!identical(shiny::isolate(app_state$project_id), ai_ctx$pid)) return()
      if (identical(st, "success")) {
        shiny::updateTextAreaInput(session, "analysis_comments",
                                   value = ai_task$result())
      } else {
        err <- tryCatch(ai_task$result(), error = function(e) conditionMessage(e))
        shiny::showNotification(
          paste(i18n$t("ai_error"), ":", strip_ansi(as.character(err))),
          type = "error", duration = 8)
      }
    })

    # ================================================================
    # OUTPUT: Missing indicators warning
    # ================================================================
    output$missing_warning <- shiny::renderUI({
      i18n <- get_i18n(app_state$language)
      project <- app_state$current_project

      if (is.null(project) || is.null(project$indicators)) {
        return(htmltools::div(
          class = "alert alert-info",
          shiny::icon("info-circle"),
          " ", i18n$t("no_data")
        ))
      }

      df <- project$indicators
      # Colonnes calculees a la demande (R5, R6/R7, P4) : lues sur la table
      # enrichie pour ne pas les declarer manquantes alors qu'elles existent.
      enr <- enriched_sf()
      if (!is.null(enr)) {
        df <- tryCatch(sf::st_drop_geometry(enr), error = function(e) df)
      }
      all_cols <- names(df)

      # Check both short codes and long-form column names
      candidates <- c(family_config$indicators, family_config$column_names)

      # Check which indicators are missing entirely
      missing <- character(0)
      all_na <- character(0)
      # Check in pairs: short code + long-form name
      for (i in seq_along(family_config$indicators)) {
        code <- family_config$indicators[i]
        long_name <- if (!is.null(family_config$column_names) &&
                         i <= length(family_config$column_names)) {
          family_config$column_names[i]
        } else {
          NULL
        }
        # Check if any form exists
        found_col <- NULL
        for (col in c(paste0(code, "_norm"), code,
                      if (!is.null(long_name)) c(paste0(long_name, "_norm"), long_name))) {
          if (col %in% all_cols) { found_col <- col; break }
        }
        if (is.null(found_col)) {
          missing <- c(missing, code)
        } else if (all(is.na(df[[found_col]]))) {
          all_na <- c(all_na, code)
        }
      }

      warnings <- list()
      # P4 est calcule a la demande : s'il manque, dire pourquoi en une phrase
      # plutot que de le ranger parmi les "sources manquantes".
      if ("P4" %in% c(missing, all_na) && identical(toupper(family_code), "P")) {
        res <- p4_res()
        cle <- .p4_cle_non_calcule(res)
        warnings <- c(warnings, list(htmltools::p(
          class = "mb-1", shiny::icon("exclamation-triangle"),
          " ", i18n$t(cle))))
        missing <- setdiff(missing, "P4")
        all_na <- setdiff(all_na, "P4")
      }
      if (length(missing) > 0) {
        warnings <- c(warnings, list(htmltools::p(
          class = "mb-1",
          shiny::icon("exclamation-triangle"),
          sprintf(" %s: %s", i18n$t("missing_data"), paste(missing, collapse = ", "))
        )))
      }
      if (length(all_na) > 0) {
        warnings <- c(warnings, list(htmltools::p(
          class = "mb-1",
          shiny::icon("exclamation-triangle"),
          sprintf(" %s: %s", i18n$t("no_data"), paste(all_na, collapse = ", "))
        )))
      }

      if (length(warnings) == 0) return(NULL)

      htmltools::div(
        class = "alert alert-warning mt-2",
        warnings
      )
    })

    # ================================================================
    # OBSERVER: Save comments to app_state when changed
    # ================================================================
    # Sauvegarde differee (1 s apres la derniere frappe) : un textarea
    # declenchait une ecriture de comments.json a CHAQUE caractere.
    analysis_comments_d <- shiny::debounce(
      shiny::reactive(input$analysis_comments), 1000)
    shiny::observeEvent(analysis_comments_d(), {
      # Lecture seule : ne rien ecrire. Sinon la session ecrasait le
      # comments.json du detenteur du verrou, a chaque frappe.
      if (.comments_readonly(app_state, session)) return()
      # Initialize family_comments list if not exists
      if (is.null(app_state$family_comments)) {
        app_state$family_comments <- list()
      }
      # Save comment for this family
      app_state$family_comments[[family_code]] <- input$analysis_comments

      # Persist to disk
      project_id <- app_state$project_id
      if (!is.null(project_id)) {
        save_comments(project_id,
                      synthesis = NULL,
                      families = app_state$family_comments)
        # v0.52.9 - signaler la modif aux consommateurs (mod_action_plan).
        app_state$comments_refresh <- (app_state$comments_refresh %||% 0L) + 1L
      }
    }, ignoreInit = TRUE)

    # ================================================================
    # OBSERVER: Load saved comments when module initializes
    # ================================================================
    shiny::observe({
      # Only run once when module is first accessed
      shiny::isolate({
        if (!is.null(app_state$family_comments) &&
            !is.null(app_state$family_comments[[family_code]])) {
          saved_comment <- app_state$family_comments[[family_code]]
          if (nchar(saved_comment) > 0) {
            shiny::updateTextAreaInput(session, "analysis_comments", value = saved_comment)
          }
        }
      })
    }) |> shiny::bindEvent(app_state$current_project, once = TRUE)

    # ================================================================
    # OBSERVER: Reload comment from app_state (after fill-all from synthesis)
    # ================================================================
    shiny::observeEvent(app_state$refresh_family_comments, {
      comment <- app_state$family_comments[[family_code]]
      shiny::updateTextAreaInput(session, "analysis_comments",
                                 value = if (!is.null(comment)) comment else "")
    }, ignoreInit = TRUE)

    # ================================================================
    # OBSERVER: Clear comment when commune/department changes
    # ================================================================
    shiny::observeEvent(app_state$clear_all_comments, {
      shiny::updateTextAreaInput(session, "analysis_comments", value = "")
    }, ignoreInit = TRUE)

    # ================================================================
    # OUTPUT: " Sources documentaires " de la famille
    # Affiche, sous le commentaire, les sources documentaires citees
    # par ce commentaire (memes donnees RAG que la synthese, persistees
    # dans `synthesis_sources$sources_md`). Vide quand le commentaire ne
    # cite aucune source (ex. perspective generee sans RAG).
    # ================================================================
    output$ai_sources <- shiny::renderUI({
      comment <- input$analysis_comments
      src_md <- app_state$current_project$comments$synthesis_sources$sources_md
      body_md <- .family_sources_md(comment %||% "", src_md %||% "")
      if (!nzchar(body_md)) return(NULL)

      i18n <- get_i18n(app_state$language)
      n <- length(strsplit(body_md, "\n\n", fixed = TRUE)[[1]])
      htmltools::tagList(
        htmltools::tags$hr(),
        htmltools::tags$h5(i18n$t("rag_sources_heading")),
        htmltools::tags$p(
          class = "text-muted small",
          sprintf(i18n$t("rag_sourced_badge"), n)
        ),
        markdown_safe(body_md)
      )
    })

  })
}


# ================================================================
# HELPER FUNCTIONS
# ================================================================

#' Create an LLM chat object based on configured provider
#'
#' @description
#' Factory function that reads `llm_provider` from app config and dispatches
#' to the appropriate `ellmer::chat_*()` constructor.
#'
#' @param system_prompt Character. System prompt for the chat.
#' @return An ellmer chat object.
#' @noRd
create_llm_chat <- function(system_prompt) {
  if (!requireNamespace("ellmer", quietly = TRUE)) {
    stop("Package 'ellmer' is required for AI analysis. Install it with: install.packages('ellmer')",
         call. = FALSE)
  }

  provider <- get_app_config("llm_provider", "anthropic")
  models <- get_app_config("llm_models", list())
  model <- models[[provider]]

  # Le modele est un PARAMETRE du constructeur, pas une constante : le repli
  # rappelle ce meme builder avec un autre id (cf. llm_chat_with_fallback).
  build_chat <- function(m) {
    switch(provider,
      anthropic = ellmer::chat_anthropic(system_prompt = system_prompt, model = m),
      mistral = ellmer::chat_mistral(system_prompt = system_prompt, model = m),
      openai = ellmer::chat_openai(system_prompt = system_prompt, model = m),
      google = ellmer::chat_google_gemini(system_prompt = system_prompt, model = m),
      deepseek = ellmer::chat_deepseek(system_prompt = system_prompt, model = m),
      ollama = ellmer::chat_ollama(system_prompt = system_prompt, model = m),
      stop(sprintf("Unknown LLM provider: '%s'", provider))
    )
  }

  # Un provider inconnu doit echouer TOUT DE SUITE, comme avant : sans cet
  # appel, l'erreur ne surgirait qu'au premier $chat(), loin de sa cause.
  if (!provider %in% c("anthropic", "mistral", "openai", "google",
                       "deepseek", "ollama")) {
    stop(sprintf("Unknown LLM provider: '%s'", provider))
  }

  llm_chat_with_fallback(build_chat, provider, model)
}

#' Get the environment variable name for an LLM provider's API key
#'
#' @param provider Character. Provider name.
#' @return Character. Environment variable name, or NULL for providers without keys.
#' @noRd
get_llm_api_key_var <- function(provider) {
  key_map <- list(
    anthropic = "ANTHROPIC_API_KEY",
    mistral = "MISTRAL_API_KEY",
    openai = "OPENAI_API_KEY",
    google = "GOOGLE_API_KEY",
    deepseek = "DEEPSEEK_API_KEY"
  )
  key_map[[provider]]
}

#' Strip ANSI escape codes from a string
#'
#' Errors from `ellmer`/`cli` can include ANSI color codes intended for the
#' terminal. These codes render as garbage in a Shiny notification, so strip
#' them before display.
#'
#' @param text Character.
#' @return Character with ANSI escape sequences removed.
#' @noRd
strip_ansi <- function(text) {
  gsub("\033\\[[0-9;]*[a-zA-Z]", "", text, perl = TRUE)
}

#' Status column carried alongside an indicator
#'
#' @description
#' `indicateur_a5_rafraichissement` -> `.a5_status`. The core names its status
#' columns `<code>_status`; the app prefixes them with a dot so they cross the
#' parquet without being mistaken for an indicator.
#'
#' @param ind_col Character. Indicator column name.
#'
#' @return Character column name, or `NULL` when the name does not follow the
#'   `indicateur_<code>_` convention.
#'
#' @noRd
.indicator_status_col <- function(ind_col) {
  m <- regmatches(ind_col, regexec("^indicateur_([a-z][0-9]+)_", ind_col))[[1]]
  if (length(m) < 2L) return(NULL)
  paste0(".", m[2], "_status")
}


#' Explain an indicator that is entirely NA
#'
#' @description
#' A blank axis on the radar and a grey map say *that* an indicator is empty,
#' never *why*. When the core shipped a named cause (`a5_status`), translate it;
#' otherwise say plainly that the value is unavailable, which is still more than
#' silence. Returns `NULL` as soon as one value exists - a partially filled
#' indicator needs no banner.
#'
#' @param sf_data sf. Indicator table for the family.
#' @param ind_col Character. Indicator column name.
#' @param i18n Translator object.
#'
#' @return A [htmltools::div] or `NULL`.
#'
#' @noRd
indicator_na_banner <- function(sf_data, ind_col, i18n) {
  vals <- sf_data[[ind_col]]
  if (is.null(vals) || length(vals) == 0L) return(NULL)

  all_na <- all(is.na(vals))

  key <- NULL
  status_col <- .indicator_status_col(ind_col)
  if (!is.null(status_col) && status_col %in% names(sf_data)) {
    st <- unique(as.character(sf_data[[status_col]]))
    st <- st[!is.na(st) & nzchar(st)]
    if (length(st) >= 1L) {
      code <- sub("^\\.", "", sub("_status$", "", status_col))
      # Premier statut TRADUIT, pas premier statut tout court : un melange
      # " methode nominale (sans cle) + repli " doit montrer le repli (R1 :
      # `fire_exp` sur la plupart des unites, `fallback_*` sur une autre).
      # Une cause sans traduction retombe sur le message generique : mieux vaut
      # une phrase vague qu'une cle brute affichee a l'utilisateur.
      # Cause commune a plusieurs indicateurs (`sans_chm`, `sans_mnt`) : une
      # seule cle generique `indicator_<statut>` apres les cles propres.
      for (candidate in c(paste0(code, "_", st), paste0("indicator_", st))) {
        if (isTRUE(i18n$has(candidate))) {
          key <- candidate
          break
        }
      }
    }
  }

  # Deux motifs d'affichage, pas un. Le premier est l'absence de valeur (A5 hors
  # couverture). Le second est une valeur qu'il faut lire avec une reserve : un
  # NDVI derive d'une ortho d'affichage se calcule tres bien, il ne veut
  # simplement pas dire la meme chose qu'une reflectance calibree. Une
  # provenance nominale (`c2_s2_l2a`) n'a pas de cle et n'affiche donc rien -
  # on ne commente que ce qui merite une reserve.
  if (is.null(key) && !all_na) return(NULL)

  txt <- i18n$t(key %||% "indicator_all_na")
  # Indicateur partiellement vide avec une cause nommee : dire QUELLES UGF sont
  # concernees, sinon la phrase laisse chercher sur la carte (brief
  # trois-derniers-points, point 1.3).
  if (!all_na && any(is.na(vals))) {
    txt <- paste0(txt, " ", sprintf(i18n$t("indicator_na_units_fmt"),
                                    .indicator_na_units(sf_data, vals)))
  }

  htmltools::div(
    class = "small text-muted fst-italic px-1 pb-1",
    bsicons::bs_icon("info-circle", class = "me-1"),
    txt
  )
}


#' Methods that can produce a B4 / L3 value
#'
#' @description
#' `b4_methode` / `l3_methode` (spec 064) say which scale a value is on:
#' `biodivmapr` (Sentinel-2 cube) or `embedding` (foundation model). The
#' labels are the app's; the codes are the core's.
#'
#' @noRd
.METHODES_B4_L3 <- c(
  indicateur_b4_div_spectrale = ".b4_methode",
  indicateur_l3_het_spectrale = ".l3_methode"
)


#' Display label of a B4 / L3 method code
#'
#' @param code Character. Method code from the core.
#' @param i18n Translator object.
#' @return Label; an unknown code is returned as is, `NA` / empty gives `""`
#'   (nothing is invented).
#' @noRd
.methode_label <- function(code, i18n) {
  code <- as.character(code)
  if (length(code) != 1L || is.na(code) || !nzchar(code)) return("")
  cle <- paste0("methode_", code)
  if (isTRUE(i18n$has(cle))) i18n$t(cle) else code
}


#' Method of one unit for a B4 / L3 column (`""` otherwise)
#'
#' @param full_sf Enriched sf / data.frame carrying the `.b4_methode` annex.
#' @param unit One-row data.frame of the unit (looked up by `ug_id`).
#' @param ind_col Indicator column (raw or `_norm`).
#' @param i18n Translator object.
#' @noRd
.methode_pour_unite <- function(full_sf, unit, ind_col, i18n) {
  col <- .METHODES_B4_L3[sub("_norm$", "", ind_col)]
  if (is.na(col) || !is.data.frame(full_sf) || !col %in% names(full_sf)) {
    return("")
  }
  ligne <- full_sf
  if ("ug_id" %in% names(full_sf) && "ug_id" %in% names(unit)) {
    ligne <- full_sf[full_sf[["ug_id"]] %in% unit[["ug_id"]], , drop = FALSE]
  }
  if (nrow(ligne) != 1L) return("")
  .methode_label(ligne[[col]][1], i18n)
}


#' Banner naming the method behind a B4 / L3 value
#'
#' @description
#' Under the map of B4 or L3: the method that produced the values, and the
#' reminder that values of different methods do not compare. `NULL` for any
#' other indicator, and when no unit carries a method (nothing is invented).
#'
#' @param data data.frame / sf carrying the `.b4_methode` / `.l3_methode`
#'   annex columns.
#' @param ind_col Character. Indicator column (raw or `_norm`).
#' @param i18n Translator object.
#'
#' @return A [htmltools::div] or `NULL`.
#'
#' @noRd
methode_banner <- function(data, ind_col, i18n) {
  col <- .METHODES_B4_L3[sub("_norm$", "", ind_col)]
  if (is.na(col) || is.null(data) || !col %in% names(data)) return(NULL)
  codes <- .annex_values(data, col)
  if (length(codes) == 0L) return(NULL)

  etiquettes <- vapply(codes, .methode_label, character(1), i18n = i18n,
                       USE.NAMES = FALSE)
  txt <- sprintf(i18n$t("methode_calcul_fmt"), paste(etiquettes, collapse = ", "))
  # Deux methodes dans un meme projet : l'avertissement n'a de sens que la.
  if (length(codes) > 1L) txt <- paste(txt, i18n$t("methode_non_comparable"))

  htmltools::div(
    class = "small text-muted px-1 pb-1",
    bsicons::bs_icon("info-circle", class = "me-1"),
    txt
  )
}


#' Label of the AlphaEarth year next to N5 (`""` for any other indicator)
#'
#' @param ind_col Character. Indicator column (raw or `_norm`).
#' @param annee Integer. Year of the embedding, `NA` when unknown.
#' @param i18n Translator object.
#' @noRd
.n5_annee_etiquette <- function(ind_col, annee, i18n) {
  if (!identical(sub("_norm$", "", ind_col), "indicateur_n5_distance_reference")) {
    return("")
  }
  if (length(annee) != 1L || is.na(annee)) return("")
  sprintf(i18n$t("aef_annee_etiq"), annee)
}


#' Banner naming the AlphaEarth year behind N5
#'
#' @description
#' N5 is read on one yearly embedding; the year is in the project cache
#' (`aef_annee()`). `NULL` for another indicator, when N5 holds no value, and
#' when the year is unknown (nothing is invented).
#'
#' @param data data.frame / sf carrying the indicator column.
#' @param ind_col Character. Indicator column (raw or `_norm`).
#' @param annee Integer. Year of the embedding, `NA` when unknown.
#' @param i18n Translator object.
#' @return A [htmltools::div] or `NULL`.
#' @noRd
n5_annee_banner <- function(data, ind_col, annee, i18n) {
  txt <- .n5_annee_etiquette(ind_col, annee, i18n)
  if (!nzchar(txt) || is.null(data) || !ind_col %in% names(data) ||
      all(is.na(data[[ind_col]]))) {
    return(NULL)
  }
  htmltools::div(
    class = "small text-muted px-1 pb-1",
    bsicons::bs_icon("info-circle", class = "me-1"),
    sprintf(i18n$t("aef_annee_n5"), annee)
  )
}


#' Minimum number of reference units of N5, read from the core
#'
#' @return Integer; the default of `min_reference` in the core, 15 if unreadable.
#' @noRd
.n5_min_reference <- function() {
  v <- tryCatch(
    eval(formals(nemeton::indicateur_n5_distance_reference)$min_reference),
    error = function(e) NULL
  )
  if (length(v) == 1L && is.numeric(v) && is.finite(v)) as.integer(v) else 15L
}


#' Banner saying N5 was measured against a relative reference
#'
#' @description
#' With `n5_reference` = `relative_foret_ancienne` or `relative_massif` the
#' score reads "close to what the massif has least disturbed" and does not
#' compare from one project to another. `NULL` for any other indicator, for
#' `defaut` / `utilisateur`, and when N5 holds no value.
#'
#' @param data data.frame / sf carrying the `.n5_reference` annex column.
#' @param ind_col Character. Indicator column (raw or `_norm`).
#' @param i18n Translator object.
#' @return A [htmltools::div] or `NULL`.
#' @noRd
n5_reference_banner <- function(data, ind_col, i18n) {
  if (!identical(sub("_norm$", "", ind_col), "indicateur_n5_distance_reference") ||
      is.null(data) || !ind_col %in% names(data) ||
      all(is.na(data[[ind_col]]))) {
    return(NULL)
  }
  refs <- .annex_values(data, ".n5_reference")
  cle <- c(relative_foret_ancienne = "n5_reference_foret_ancienne",
           relative_massif = "n5_reference_massif")
  cle <- unname(cle[intersect(names(cle), refs)])
  if (length(cle) == 0L) return(NULL)
  n <- .n5_min_reference()
  txt <- paste(
    vapply(cle, function(k) sprintf(i18n$t(k), n), character(1)),
    i18n$t("n5_reference_non_comparable")
  )
  htmltools::div(
    class = "small text-muted px-1 pb-1",
    bsicons::bs_icon("info-circle", class = "me-1"),
    txt
  )
}


#' Banner reading a T2 measured on FORMS-T
#'
#' @description
#' Measured on the FORMS-T height series (spec 060), T2 is
#' `100 x (1 - share of cover in durable loss)`. The score alone does not say
#' it: this line gives the window read, the lost-cover range over the units and
#' the median growth of the cover without loss (outside the score). `NULL`
#' when T2 was not measured (no FORMS-T annex).
#'
#' @param data data.frame / sf carrying the `.t2_*` annex columns.
#' @param ind_col Character. Indicator column (raw or `_norm`).
#' @param i18n Translator object.
#'
#' @return A [htmltools::div] or `NULL`.
#'
#' @noRd
t2_forms_t_banner <- function(data, ind_col, i18n) {
  if (!identical(sub("_norm$", "", ind_col), "indicateur_t2_changement")) {
    return(NULL)
  }
  if (is.null(data)) return(NULL)
  perte <- suppressWarnings(as.numeric(data[[".t2_perte_pct"]]))
  perte <- perte[!is.na(perte)]
  if (length(perte) == 0L) return(NULL)

  annees <- .annex_values(data, ".t2_annees")
  annees <- if (length(annees)) annees[1] else "FORMS-T"
  txt <- sprintf(i18n$t("t2_forms_t_bandeau"), annees,
                 .fmt_num(min(perte), i18n, 1), .fmt_num(max(perte), i18n, 1))

  croissance <- suppressWarnings(as.numeric(data[[".t2_croissance_m_an"]]))
  croissance <- croissance[!is.na(croissance)]
  if (length(croissance)) {
    txt <- paste(txt, sprintf(i18n$t("t2_croissance_fmt"),
                              .fmt_num(stats::median(croissance), i18n, 2)))
  }

  htmltools::div(
    class = "small text-muted fst-italic px-1 pb-1",
    bsicons::bs_icon("info-circle", class = "me-1"),
    txt
  )
}


#' Banner reading a T4 (dynamic vitality)
#'
#' @description
#' T4 (spec 068) is 50 when the unit grows as the reference expects. The score
#' alone does not say what was compared: this line gives the observed and the
#' expected dominant-height increment (m / 5 years, as a range over the units
#' when they differ), the dominant height and the number of IFN analogue plots,
#' then the fixed mention of the reference (built in Bourgogne-Franche-Comte,
#' 2019-2023 climate). `NULL` when no unit has a T4.
#'
#' @param data data.frame / sf carrying the `.t4_*` annex columns.
#' @param ind_col Character. Indicator column (raw or `_norm`).
#' @param i18n Translator object.
#'
#' @return A [htmltools::div] or `NULL`.
#'
#' @noRd
t4_vitalite_banner <- function(data, ind_col, i18n) {
  if (!identical(sub("_norm$", "", ind_col), "indicateur_t4_vitalite")) {
    return(NULL)
  }
  if (is.null(data)) return(NULL)
  num <- function(col) {
    v <- suppressWarnings(as.numeric(data[[col]]))
    v[!is.na(v)]
  }
  obs <- num(".t4_accroissement_obs")
  att <- num(".t4_accroissement_att")
  if (length(obs) == 0L || length(att) == 0L) return(NULL)

  plage <- function(v, digits) {
    lo <- .fmt_num(min(v), i18n, digits)
    hi <- .fmt_num(max(v), i18n, digits)
    if (identical(lo, hi)) lo else sprintf(i18n$t("t4_bandeau_intervalle"), lo, hi)
  }
  h_dom <- num(".t4_h_dom")
  n_ana <- num(".t4_n_analogues")
  txt <- sprintf(i18n$t("t4_bandeau_accroissement"),
                 plage(obs, 2), plage(att, 2),
                 if (length(h_dom)) plage(h_dom, 1) else "NA",
                 if (length(n_ana)) plage(n_ana, 0) else "NA")

  htmltools::div(
    class = "small text-muted fst-italic px-1 pb-1",
    bsicons::bs_icon("info-circle", class = "me-1"),
    txt, " ", i18n$t("t4_reference_bfc")
  )
}


#' Vertical profile of one unit (B5), for the unit sheet
#'
#' @description
#' B5 (spec 067) is the evenness of the LiDAR returns between five height
#' strata. The score alone does not say how the returns are spread: this block
#' draws the five shares as a small horizontal histogram and gives the density
#' of returns beside it, with the caveat when it is under 10 returns/m2. When
#' the core named a cause instead of a profile (`skipped_*`), the translated
#' status replaces the histogram. Nothing is computed here: shares, density and
#' status are the core's columns, carried as `.b5_*` annex columns.
#'
#' @param row One-row data.frame / sf carrying `.b5_status` and `.b5_s1`...
#'   `.b5_s5` / `.b5_densite`.
#' @param i18n Translator object.
#'
#' @return A [htmltools::div] or `NULL` (no B5 status on this row).
#'
#' @noRd
b5_profil_tag <- function(row, i18n) {
  if (is.null(row) || nrow(row) == 0L || !".b5_status" %in% names(row)) {
    return(NULL)
  }
  statut <- as.character(row[[".b5_status"]][1])
  if (is.na(statut) || !nzchar(statut)) return(NULL)

  if (!identical(statut, "calculated")) {
    cle <- paste0("b5_", statut)
    txt <- if (isTRUE(i18n$has(cle))) i18n$t(cle) else i18n$t("indicator_all_na")
    return(htmltools::div(class = "small text-muted fst-italic", txt))
  }

  parts <- vapply(1:5, function(k) {
    v <- suppressWarnings(as.numeric(row[[paste0(".b5_s", k)]][1]))
    if (length(v) == 0L || is.na(v)) NA_real_ else v
  }, numeric(1))
  if (all(is.na(parts))) return(NULL)

  # Bornes des strates du coeur (0,5-2, 2-5, 5-10, 10-20, > 20 m) ; la
  # virgule decimale suit la langue.
  etiquettes <- c("0,5\u20132", "2\u20135", "5\u201310", "10\u201320", "> 20")
  if (!identical(i18n$language, "fr")) etiquettes[1] <- "0.5\u20132"

  barres <- lapply(5:1, function(k) {  # la strate haute en haut
    pct <- if (is.na(parts[k])) 0 else round(100 * parts[k])
    htmltools::div(
      style = "display:flex; align-items:center; gap:4px; line-height:1.2;",
      htmltools::span(style = "width:64px; text-align:right;",
                      paste(etiquettes[k], "m")),
      htmltools::div(
        style = "flex:1; background:#e9ecef; height:10px;",
        htmltools::div(style = sprintf(
          "width:%d%%; height:10px; background:#1B6B1B;", as.integer(pct)))
      ),
      htmltools::span(style = "width:34px;", paste0(pct, "%"))
    )
  })

  dens <- suppressWarnings(as.numeric(row[[".b5_densite"]][1]))
  densite <- if (length(dens) == 1L && !is.na(dens)) {
    htmltools::div(
      class = "mt-1",
      sprintf(i18n$t("b5_densite_fmt"), .fmt_num(dens, i18n, 1)),
      if (dens < 10) {
        htmltools::div(class = "text-muted fst-italic",
                       i18n$t("b5_densite_faible"))
      }
    )
  }

  htmltools::div(
    class = "small mt-2",
    htmltools::div(class = "fw-semibold", i18n$t("b5_statut_calculated")),
    barres,
    densite
  )
}


#' Name the units an indicator leaves empty
#'
#' @param sf_data sf. Indicator table for the family.
#' @param vals Indicator values, aligned with `sf_data`.
#' @param max_n Integer. Units named before the list is cut.
#'
#' @return Character scalar, e.g. `"UGF 3, UGF 7 (+2)"`.
#'
#' @noRd
.indicator_na_units <- function(sf_data, vals, max_n = 5L) {
  ids <- if ("label" %in% names(sf_data)) {
    as.character(sf_data[["label"]])
  } else if ("ug_id" %in% names(sf_data)) {
    as.character(sf_data[["ug_id"]])
  } else {
    as.character(seq_along(vals))
  }
  ids <- ids[is.na(vals)]
  ids[is.na(ids) | !nzchar(ids)] <- "?"
  out <- paste(utils::head(ids, max_n), collapse = ", ")
  if (length(ids) > max_n) out <- paste0(out, " (+", length(ids) - max_n, ")")
  out
}


#' Create a Leaflet choropleth map for an indicator column
#' @param sf_data An sf object with indicator data and geometries.
#' @param ind_col Character. Column name of the indicator to map.
#' @param title Character. Title for the legend.
#' @return A leaflet map object.
#' @noRd
make_indicator_leaflet <- function(sf_data, ind_col, title) {
  # Transform to WGS84 for Leaflet
  sf_wgs84 <- sf::st_transform(sf_data, 4326)

  vals <- sf_wgs84[[ind_col]]

  # Handle case where all values are NA
  if (all(is.na(vals))) {
    return(leaflet::leaflet(sf_wgs84) |>
      leaflet::addTiles() |>
      leaflet::addPolygons(color = "#999", weight = 1, fillOpacity = 0.3))
  }

  # Auto-scale domain to actual data range for family detail view
  # When all values are identical (or nearly so), expand domain to avoid
  # colorNumeric producing erratic colors from a zero-width range
  val_range <- range(vals, na.rm = TRUE)
  if (isTRUE(val_range[2] - val_range[1] < 1e-6)) {
    # All values identical: center the domain around the value
    mid <- val_range[1]
    val_range <- c(max(0, mid - 1), mid + 1)
  }
  # Palette : YlOrRd (jaune -> rouge) pour les grandeurs de risque BRUTES, ou
  # " haut = plus de risque " ; viridis ailleurs.
  #
  # v0.130.10.9001 (spec 048) - `famille_risque` en est SORTI. Depuis
  # `nemeton 0.181.0`, R1 a R4 sont inverses a la normalisation comme R5 : la
  # valeur agregee de la famille est desormais orientee " haut = bon ". La
  # peindre en YlOrRd colorerait en ROUGE les UGF les MOINS a risque - la carte
  # dirait l'exact inverse de la donnee. Le brief 048 annoncait que les couleurs
  # ne changeaient pas : c'est vrai du radar, pas de cette palette, que
  # l'inversion des valeurs retourne sans que personne y touche.
  #
  # Les codes courts R1..R4 gardent YlOrRd : ce sont les grandeurs brutes, dont
  # le sens n'a pas bouge.
  is_risk <- grepl("^R[1-4]|^risk_", ind_col)
  pal_name <- if (is_risk) "YlOrRd" else "viridis"
  pal <- leaflet::colorNumeric(pal_name, domain = val_range, na.color = "#cccccc")

  # Build hover labels - prefer the user-assigned UGF label, fall
  # back to ug_id, then to row index as last resort.
  ids <- if ("label" %in% names(sf_wgs84)) {
    as.character(sf_wgs84[["label"]])
  } else if ("ug_id" %in% names(sf_wgs84)) {
    as.character(sf_wgs84[["ug_id"]])
  } else {
    as.character(seq_len(nrow(sf_wgs84)))
  }
  # Libelles d'UGF saisis par l'utilisateur : echappes avant le HTML.
  labels <- sprintf("<strong>%s</strong><br/>%s: %s",
                    htmltools::htmlEscape(ids), htmltools::htmlEscape(title),
                    round(vals, 3)) |>
    lapply(htmltools::HTML)

  # Build layerId from the UGF identifier when available (stable
  # across filter/sort in the DataTable); fall back to the display
  # label (also unique within a project).
  layer_ids <- if ("ug_id" %in% names(sf_wgs84)) {
    as.character(sf_wgs84[["ug_id"]])
  } else {
    as.character(ids)
  }

  leaflet::leaflet(sf_wgs84) |>
    leaflet::addTiles() |>
    leaflet::addPolygons(
      fillColor = ~pal(vals),
      weight = 1,
      color = "#333",
      fillOpacity = 0.7,
      layerId = layer_ids,
      highlightOptions = leaflet::highlightOptions(
        weight = 2, color = "#000", fillOpacity = 0.9, bringToFront = TRUE
      ),
      label = labels,
      # Taille laissee a `.leaflet-tooltip` (custom.css), regle unique de l'app :
      # un `textsize` ou un `font-size` inline la surpasserait.
      labelOptions = leaflet::labelOptions(direction = "auto")
    ) |>
    leaflet::addLegend(
      position = "topright",
      pal = pal,
      values = vals,
      title = title,
      opacity = 0.7
    )
}

#' Get indicator columns from an sf/data.frame (exclude id/geometry cols)
#' @noRd
get_indicator_cols <- function(data) {
  all_cols <- names(data)
  exclude <- c(
    # UGF metadata columns injected by ug_build_sf() / load_project()
    "ug_id", "label", "groupe", "cadastral_refs",
    "surface_m2", "surface_sig_m2", "n_tenements",
    # Parcel-compat aliases added by start_computation() so the
    # nemeton::indicateur_* functions accept the UGF sf
    "id", "nemeton_id", "geo_parcelle",
    "contenance", "code_insee", "section", "numero",
    # Generic area column carried by create_test_units() and various
    # sf fixtures - never a valid indicator.
    "area",
    # Geometry
    "geometry", "geom"
  )
  cols <- setdiff(all_cols, exclude)
  # Colonnes prefixees d'un point : annexes d'un indicateur (`.a5_status`,
  # `.p2_rse`, `.e1_mode`...), jamais des indicateurs - meme numeriques.
  cols <- cols[!startsWith(cols, ".")]
  # Extra safety: keep only numeric columns. Any future metadata
  # that slips through won't poison mean/range/sd downstream.
  is_num <- vapply(cols, function(c) is.numeric(data[[c]]), logical(1))
  cols[is_num]
}


#' Clean indicator label for display
#' @noRd
clean_indicator_label <- function(col_name, i18n) {
  # Strip _norm suffix for display
  base <- sub("_norm$", "", col_name)

  # Resolution par la table des familles, qui vient du coeur depuis le de-fork
  # (`.build_indicator_families()`), par la colonne (`indicateur_f2_erosion`)
  # ou par le code court (`C1`, `R5`). Le coeur apparie colonne, code et
  # libelle ligne par ligne : c'est la seule source. Les 40 cles i18n
  # `indicator_<CODE>` qui servaient de repli ont ete retirees (brief
  # indicator-families, etape 4) - une copie locale pouvait diverger sans que
  # rien ne le detecte, et c'est ainsi que F1 et F2 s'etaient croises.
  lang <- i18n$language %||% "fr"
  for (fam in INDICATOR_FAMILIES) {
    idx <- match(base, fam$column_names)
    if (is.na(idx)) idx <- match(base, fam$indicators)
    if (is.na(idx) || idx > length(fam$indicators)) next
    code <- fam$indicators[idx]
    lbl <- fam$indicator_labels[[code]]
    txt <- lbl[[lang]] %||% lbl[["fr"]] %||% lbl[["en"]]
    if (!is.null(txt) && !is.na(txt) && nzchar(txt)) {
      return(paste0(code, " - ", txt))
    }
  }

  # Fallback: humanize the column name
  gsub("_", " ", base)
}


#' Get indicator tooltip for display (T178)
#' @noRd
get_indicator_tooltip <- function(col_name, lang = "fr") {
  # Strip _norm suffix
  base <- sub("_norm$", "", col_name)

  # Search in INDICATOR_FAMILIES config
 for (fam in INDICATOR_FAMILIES) {
    if (!is.null(fam$column_names) && base %in% fam$column_names) {
      idx <- which(fam$column_names == base)
      if (idx <= length(fam$indicators)) {
        code <- fam$indicators[idx]
        if (!is.null(fam$indicator_tooltips) && !is.null(fam$indicator_tooltips[[code]])) {
          tooltip <- fam$indicator_tooltips[[code]][[lang]]
          if (!is.null(tooltip)) return(tooltip)
          # Fallback to English
          return(fam$indicator_tooltips[[code]][["en"]])
        }
      }
    }
    # Also check short codes directly
    if (base %in% fam$indicators) {
      if (!is.null(fam$indicator_tooltips) && !is.null(fam$indicator_tooltips[[base]])) {
        tooltip <- fam$indicator_tooltips[[base]][[lang]]
        if (!is.null(tooltip)) return(tooltip)
        return(fam$indicator_tooltips[[base]][["en"]])
      }
    }
  }

  # No tooltip found
  NULL
}


#' Resolve the fact sheet of an indicator column (spec 052)
#'
#' @description
#' Mirror of [get_indicator_tooltip()] for the long-form fact sheets the core
#' publishes as pkgdown articles. Nothing is hard-coded here - neither the URL,
#' nor the list of documented indicators, nor the language a sheet exists in:
#' all four come from `nemeton::indicator_labels()` through
#' `INDICATOR_FAMILIES$<F>$indicator_docs`. The day the core adds a sheet, the
#' icon appears on its own.
#'
#' @param col_name Character. Column name, short code, with or without the
#'   `_norm` suffix.
#' @param lang Character. Interface language, `"fr"` or `"en"`.
#'
#' @return A list with `doc_url` (absolute) and `doc_lang` (the language
#'   actually served, which may differ from `lang`), or `NULL` when the
#'   indicator has no fact sheet - the normal case, not an error.
#'
#' @noRd
get_indicator_doc <- function(col_name, lang = "fr") {
  base <- sub("_norm$", "", col_name)
  # `NULL` et vecteurs de longueur > 1 compris : `%in%` rend alors `logical(0)`
  # ou un vecteur, qu'un `if` refuse ou tronque.
  if (!isTRUE(lang %in% c("fr", "en"))) lang <- "fr"

  entry_for <- function(fam, code) {
    docs <- fam$indicator_docs
    if (is.null(docs) || !code %in% names(docs)) return(NULL)
    hit <- docs[[code]][[lang]]
    if (is.null(hit)) return(NULL)
    list(doc_url = hit$url, doc_lang = hit$lang)
  }

  for (fam in INDICATOR_FAMILIES) {
    if (!is.null(fam$column_names) && base %in% fam$column_names) {
      idx <- which(fam$column_names == base)[1]
      if (idx <= length(fam$indicators)) {
        hit <- entry_for(fam, fam$indicators[idx])
        if (!is.null(hit)) return(hit)
      }
    }
    # Codes courts (`C1`) aussi bien que colonnes longues, comme l'infobulle.
    if (base %in% fam$indicators) {
      hit <- entry_for(fam, base)
      if (!is.null(hit)) return(hit)
    }
  }

  NULL
}


#' Fact sheet icon, next to the tooltip "i" (spec 052)
#'
#' @description
#' Renders the link only for indicators the core declares as documented. `row`
#' is anything carrying `doc_url` / `doc_lang`: the list returned by
#' [get_indicator_doc()], or a row of `nemeton::indicator_labels()` directly.
#'
#' Two details are not cosmetic:
#'
#' * **New tab, always.** A fact sheet is long; opening it in place would lose
#'   the state of the computation running behind it. `rel="noopener
#'   noreferrer"` goes with `target="_blank"`, without exception.
#' * **The served language is announced.** When the sheet does not exist in the
#'   interface language, the core serves the other one rather than nothing - a
#'   sheet in the wrong language beats no sheet. Saying so in the tooltip is
#'   what keeps that trade honest. The mention disappears by itself the day the
#'   translation lands core-side; nothing to change here.
#'
#' The length test on `doc_url` is NOT about old cores - `Imports:` now requires
#' nemeton >= 0.192.0, so the column always exists. It guards the shape of `row`
#' itself: a zero-row slice (`ind[ind$code == "ZZ", ]`, an unknown code) yields
#' `character(0)`, and `is.na(character(0))` is `logical(0)`, which `if` rejects.
#' That case does not depend on any core version, so the test stays.
#'
#' @param row List or data.frame row with `doc_url` and `doc_lang`, or `NULL`.
#' @param lang Character. Interface language.
#' @param i18n An i18n object from [get_i18n()].
#'
#' @return An `<a>` tag, or `NULL` when the indicator has no fact sheet.
#'
#' @noRd
doc_icon <- function(row, lang, i18n) {
  if (is.null(row)) return(NULL)

  url <- row$doc_url %||% NA_character_
  if (length(url) != 1L || is.na(url) || !nzchar(url)) return(NULL)

  doc_lang <- row$doc_lang %||% NA_character_
  label <- i18n$t("indicateur_fiche_ouvrir")
  if (length(doc_lang) == 1L && !is.na(doc_lang) && !identical(doc_lang, lang)) {
    lang_key <- paste0("langue_", doc_lang)
    if (i18n$has(lang_key)) {
      label <- paste0(label, " ", i18n$t(lang_key))
    }
  }

  htmltools::tags$a(
    href = url,
    target = "_blank",
    rel = "noopener noreferrer",
    class = "ms-1 nmt-doc-link",
    title = label,
    `aria-label` = label,
    # `size` ici et pas en CSS : `bs_icon()` ecrit height/width en style INLINE,
    # qui gagne sur la feuille. 0.875em est la taille du " i " voisin (`fa-sm`).
    bsicons::bs_icon("journal-text", size = "0.875em")
  )
}


#' Cle i18n de la phrase "P4 non calcule" de la famille Production
#'
#' Pas de resultat : aucune vocation. Une erreur precise de `p4_calculer()`
#' (autre que l'absence de source de prix) est dite telle quelle ; sinon les
#' prix manquent.
#' @param res Resultat de `p4_calculer()` ou `NULL`.
#' @noRd
.p4_cle_non_calcule <- function(res) {
  if (is.null(res)) return("p4_non_calcule_vocation")
  e <- res$erreur
  if (is.character(e) && length(e) == 1L && !is.na(e) &&
      !identical(e, "p4_err_sans_source") && !is.null(TRANSLATIONS[[e]])) {
    return(e)
  }
  "p4_non_calcule_prix"
}
