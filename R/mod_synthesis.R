#' Synthesis Module - Server
#'
#' @description
#' Server module for the project synthesis view.
#' Displays radar chart, summary table, and download buttons.
#'
#' @param id Character. Module namespace ID.
#' @param app_state reactiveValues. Application state containing current_project.
#'
#' @return NULL (called for side effects)
#'
#' @noRd
mod_synthesis_server <- function(id, app_state) {
  shiny::moduleServer(id, function(input, output, session) {

    # Effet de la gestion declaree par UGF (mission 067) : sous-module, calcul
    # a la demande seulement.
    mod_effet_gestion_server("effet_gestion", app_state)

    # Ce que les modeles de fondation voient des indicateurs (mission 078).
    mod_sondes_embedding_server("sondes_embedding", app_state)

    # v0.56.0 - RAG context du dernier `ai_generate` (perspective
    # sourcee). Stocke en reactiveVal pour que `output$ai_sources`
    # puisse l'afficher en aval de la generation. NULL tant qu'aucune
    # perspective n'a ete generee dans la session.
    rag_ctx_synthesis <- shiny::reactiveVal(NULL)

    # v0.56.0 - Bloc " Sources documentaires " affiche sous la
    # perspective IA quand le RAG a renvoye >= 1 chunk. Le markdown
    # vient de `nemeton::format_citations()` (titre i18n coeur, FR ou
    # EN selon `app_state$language`). Badge synthetique " Perspective
    # appuyee sur N source(s) " au-dessus du markdown pour signaler
    # explicitement que la reponse est sourcee.
    output$ai_sources <- shiny::renderUI({
      ctx <- rag_ctx_synthesis()
      if (is.null(ctx)) return(NULL)   # aucune perspective generee -> rien
      i18n <- get_i18n(app_state$language)

      # Perspective generee mais corpus muet / indisponible (pas de base
      # PostgreSQL/pgvector, cle d'embedding absente, base locale SQLite...).
      # Au lieu de masquer completement le bloc, on affiche une note
      # explicative a l'emplacement habituel des sources, pour que
      # l'utilisateur comprenne pourquoi aucune source n'est citee.
      if (!nzchar(ctx$sources_md %||% "")) {
        return(htmltools::tagList(
          htmltools::tags$hr(),
          htmltools::tags$p(
            class = "text-muted small fst-italic",
            bsicons::bs_icon("info-circle"), " ",
            i18n$t("rag_no_sources_note")
          )
        ))
      }

      # v0.85.0 - `ctx$sources_md` = "## Sources documentaires\n\n[^1] ...".
      # On separe le TITRE de la LISTE pour rendre, dans cet ordre :
      #   1. " Sources documentaires " (titre)
      #   2. " Perspective appuyee sur N source(s) " - MEME police que le
      #      titre (paragraphe normal, plus le petit gris `text-muted small`)
      #   3. la liste des citations
      md      <- ctx$sources_md
      lines   <- strsplit(md, "\n", fixed = TRUE)[[1]]
      h_idx   <- which(grepl("^#{1,3}\\s+", lines))[1]
      title   <- if (!is.na(h_idx)) sub("^#{1,3}\\s+", "", lines[h_idx])
                 else i18n$t("rag_sources_heading")
      body_md <- if (!is.na(h_idx))
                   paste(lines[seq.int(h_idx + 1L, length(lines))], collapse = "\n")
                 else md

      htmltools::tagList(
        htmltools::tags$hr(),
        htmltools::tags$h5(title),
        if (isTRUE(ctx$n_sources > 0L)) {
          htmltools::tags$p(
            sprintf(i18n$t("rag_sourced_badge"),
                    as.integer(ctx$n_sources))
          )
        },
        markdown_safe(body_md)
      )
    })

    # ================================================================
    # REACTIVE: Project indicators
    # ================================================================
    project_indicators <- shiny::reactive({
      project <- app_state$current_project
      if (is.null(project) || is.null(project$indicators)) return(NULL)

      df <- project$indicators

      # Drop geometry if sf
      if (inherits(df, "sf")) {
        df <- tryCatch(sf::st_drop_geometry(df),
                       error = function(e) {
                         geo_col <- attr(df, "sf_column") %||% "geometry"
                         result <- df[, setdiff(names(df), geo_col), drop = FALSE]
                         class(result) <- "data.frame"
                         result
                       })
      }

      df
    })

    # ================================================================
    # REACTIVE: Indicateurs pour l'analyse IA par famille
    # ================================================================
    # `project$indicators` (R1-R4 + colonnes `_norm`) ENRICHI des indicateurs
    # injectes au rendu : R5 (deperissement, monitoring) et R6/R7 (sensibilite /
    # gel, reGeneration). Sans cet enrichissement, " Generer par IA " ne
    # transmettait au LLM que R1-R4 pour la famille R, alors que la vue Familles
    # et le decompte du recap affichent R5/R6/R7 (incoherence). Jointure par
    # `ug_id` ; on n'ecrase jamais une colonne `_norm` deja presente.
    ai_family_indicators <- shiny::reactive({
      base <- project_indicators()
      if (is.null(base)) return(NULL)
      project <- app_state$current_project
      sf <- tryCatch(project$indicators_sf, error = function(e) NULL)
      if (!inherits(sf, "sf")) return(base)
      enr <- tryCatch(
        add_regen_r_indicators(add_r5_to_indicators(sf, project), project),
        error = function(e) sf)
      enr_df <- tryCatch(sf::st_drop_geometry(enr), error = function(e) NULL)
      if (is.null(enr_df)) return(base)
      extra <- intersect(
        c("indicateur_r5_deperissement", "indicateur_r6_sensibilite",
          "indicateur_r7_gel"),
        setdiff(names(enr_df), names(base)))
      if (length(extra) == 0L || !"ug_id" %in% names(base) ||
          !"ug_id" %in% names(enr_df)) {
        return(base)
      }
      idx <- match(as.character(base$ug_id), as.character(enr_df$ug_id))
      for (col in extra) base[[col]] <- enr_df[[col]][idx]
      base
    })

    # ================================================================
    # REACTIVE: Build sf with family scores (one row per UGF)
    # ================================================================
    family_scores <- shiny::reactive({
      # Corps extrait dans `project_family_scores()` (service_synthesis.R) :
      # le serveur MCP calcule ainsi les memes chiffres que cet onglet.
      project_family_scores(app_state$current_project)
    })

    # Plan d'actions P4 : redaction par IA, validation par l'utilisateur
    # (mission 105). Le calcul reste dans le service et dans le coeur.
    mod_p4_plan_server("p4_plan", app_state, family_scores)

    # ================================================================
    # OUTPUT: P4 a l'echelle de la foret + risque de ruine (spec 072). Vide
    # sans vocation declaree : rien ne change pour les projets existants.
    # ================================================================
    output$p4_synthese <- shiny::renderUI({
      i18n <- get_i18n(app_state$language)
      vide <- function(cle) htmltools::div(class = "alert alert-info", i18n$t(cle))
      if (is.null(app_state$current_project)) return(vide("p4_vide_projet"))
      p4_synthese_panel(
        p4_calculer(app_state$current_project, family_scores()), i18n) %||%
        vide("p4_vide_rendement")
    })

    # ================================================================
    # OUTPUT: Project summary
    # ================================================================
    output$project_summary <- shiny::renderUI({
      i18n <- get_i18n(app_state$language)
      project <- app_state$current_project

      if (is.null(project)) {
        return(htmltools::div(
          class = "text-muted",
          i18n$t("no_project")
        ))
      }

      meta <- project$metadata
      nb_parcels <- if (!is.null(project$parcels)) nrow(project$parcels) else 0L
      nb_ugs <- if (!is.null(project$ugs)) nrow(project$ugs) else 0L

      htmltools::div(
        shiny::h5(meta$name),
        if (!is.null(meta$description) && nzchar(meta$description)) {
          shiny::p(meta$description)
        },
        shiny::p(
          class = "small text-muted",
          sprintf("%s: %s", i18n$t("created_at"), meta$created_at)
        ),
        shiny::p(
          class = "small",
          sprintf("%d UGF / %d %s", nb_ugs, nb_parcels,
                  if (nb_parcels <= 1) i18n$t("parcel") else i18n$t("parcels"))
        ),
        shiny::tags$span(
          class = paste0("badge bg-", if (meta$status == "completed") "success" else "secondary"),
          i18n$t(paste0("status_", meta$status))
        ),

        # Verdict du coeur : ce modele de hauteur ressemble a une prediction
        # ratee plutot qu'a une coupe rase. Sans ce bandeau, l'app affiche un
        # volume bois nul comme s'il s'agissait d'une mesure - et rien ne
        # distingue " il n'y a pas d'arbres " de " le modele n'en a pas vu ".
        # Ne se declenche que faute de repli LiDAR : avec du LiDAR,
        # `resolve_project_chm()` a deja ecarte l'ortho plate en amont.
        if (isTRUE(meta$chm_suspect)) {
          htmltools::div(
            class = "alert alert-warning small mt-2 mb-0 py-2",
            bsicons::bs_icon("exclamation-triangle", class = "me-1"),
            i18n$t("chm_suspect_avertissement"),
            if (!is.null(meta$chm_suspect_max)) {
              htmltools::div(
                class = "text-muted mt-1",
                sprintf(i18n$t("chm_suspect_hauteur_max"),
                        as.numeric(meta$chm_suspect_max))
              )
            }
          )
        }
      )
    })

    # ================================================================
    # OUTPUT: Global score (mean of all family scores)
    # ================================================================
    output$global_score <- shiny::renderUI({
      i18n <- get_i18n(app_state$language)
      sf_data <- family_scores()

      if (is.null(sf_data)) {
        return(htmltools::div(
          class = "text-center text-muted py-4",
          shiny::icon("chart-line", class = "fa-2x"),
          shiny::p(i18n$t("no_data"))
        ))
      }

      family_cols <- grep("^famille_[a-z]", names(sf_data), value = TRUE)
      if (length(family_cols) == 0) {
        return(htmltools::div(class = "text-muted", i18n$t("no_data")))
      }

      # Compute global score: Fibonacci-weighted via NDP system
      # NDP depuis les metadonnees du projet (les attributs sf sont perdus par merge)
      ndp_result <- project_global_index(
        project_family_means(sf_data),
        project_ndp_level(app_state$current_project)
      )
      global <- ndp_result$score
      # Score indisponible (toutes familles NA) : `if (global >= 60)` sur NA
      # faisait planter le rendu de l'onglet.
      if (is.null(global) || length(global) != 1L || !is.finite(global)) {
        return(htmltools::div(class = "text-muted", i18n$t("no_data")))
      }

      # Color based on score
      score_color <- if (global >= 60) "#228B22" else if (global >= 40) "#FF8C00" else "#DC143C"

      htmltools::div(
        class = "text-center py-3",
        htmltools::div(
          class = "d-flex align-items-center justify-content-center gap-2 mb-1",
          shiny::p(class = "text-muted mb-0", i18n$t("global_score")),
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
                  htmltools::HTML("&#9670; "), i18n$t("score_tip_title")
                ),
                htmltools::tags$em(style = "color: #555;", i18n$t("score_tip_subtitle"))
              ),
              # Score display
              htmltools::div(
                class = "text-center",
                style = "margin: 10px 0;",
                htmltools::tags$span(
                  style = paste0("font-size: 2.5rem; font-weight: bold; color: ", score_color, ";"),
                  global
                ),
                htmltools::tags$span(
                  style = "font-size: 1.2rem; color: #888;",
                  "/ 100"
                ),
                htmltools::div(
                  style = "font-size: 0.8rem; color: #888;",
                  i18n$t("score_tip_index_label")
                )
              ),
              # Intro
              htmltools::p(
                style = "margin: 8px 0; text-align: justify;",
                htmltools::HTML(i18n$t("score_tip_intro"))
              ),
              # Section: Ce que l'indice ne dit pas
              htmltools::div(
                style = "background: #eaf1e6; padding: 5px 10px; margin: 10px 0 6px 0; border-radius: 3px; font-weight: bold; color: #3a6330;",
                htmltools::HTML("&#10006; &nbsp;"), i18n$t("score_tip_not_title")
              ),
              htmltools::p(
                style = "margin: 0 0 8px 0; text-align: justify;",
                htmltools::HTML(i18n$t("score_tip_not_text"))
              ),
              # Section: Ce que l'indice dit
              htmltools::div(
                style = "background: #eaf1e6; padding: 5px 10px; margin: 10px 0 6px 0; border-radius: 3px; font-weight: bold; color: #3a6330;",
                htmltools::HTML("&#10004; &nbsp;"), i18n$t("score_tip_yes_title")
              ),
              htmltools::p(
                style = "margin: 0 0 8px 0; text-align: justify;",
                htmltools::HTML(i18n$t("score_tip_yes_text"))
              ),
              # Section: Comment l'utiliser
              htmltools::div(
                style = "background: #eaf1e6; padding: 5px 10px; margin: 10px 0 6px 0; border-radius: 3px; font-weight: bold; color: #3a6330;",
                htmltools::HTML("&#9658; &nbsp;"), i18n$t("score_tip_how_title")
              ),
              htmltools::p(
                style = "margin: 0 0 10px 0; text-align: justify;",
                htmltools::HTML(i18n$t("score_tip_how_text"))
              ),
              # Conclusion
              htmltools::tags$p(
                style = "font-style: italic; color: #555; margin: 10px 0 0 0; padding-top: 8px; border-top: 1px solid #ddd; text-align: justify;",
                htmltools::HTML(i18n$t("score_tip_conclusion"))
              )
            ),
            options = list(customClass = "popover-lg"),
            title = NULL
          ),
          # Valeur du score sur la MEME ligne que " Score global " + info,
          # avec " / 100 (12 familles) " accole : remonte le bloc de deux
          # lignes pour aligner la barre de confiance avec le texte
          # " Taille image... " de la colonne centrale.
          htmltools::tags$span(
            style = paste0(
              "font-size: 4rem; font-weight: bold; color: ", score_color,
              "; line-height: 1;"
            ),
            global
          ),
          htmltools::tags$span(
            class = "text-muted",
            sprintf("/ 100 (%d %s)", length(family_cols),
                    i18n$t("synthese_familles"))
          )
        ),
        # Sources de la hauteur (attributions SPOT / FORMSpoT)
        htmltools::div(
          class = "small text-muted text-center mt-1",
          chm_attribution(app_state$current_project$metadata, i18n),
          htmltools::div(
            class = "text-danger",
            chm_coupes_resume(app_state$current_project$metadata, i18n)),
          htmltools::div(
            chm_age_houppiers(app_state$current_project$metadata, i18n,
                              app_state$current_project$id))
        ),
        # NDP badge + popover info + barre de confiance
        htmltools::div(
          class = "mt-2",
          htmltools::div(
            class = "d-flex align-items-center justify-content-center gap-2",
            ndp_badge(ndp_result$ndp, lang = i18n$language),
            # Augmented NDP flags (spec 005). When the user ran the
            # computation with a CHM source, surface two small badges:
            # - "Hauteur ML" = CHM was consumed by height indicators
            #   (always true when chm_source != "none").
            # - "Inventaire ML" = P1/P3/E1 also ran, meaning
            #   their dbh/density inputs were synthesised from the
            #   CHM via nemeton::ensure_inventory_fields() (Charru
            #   2012 self-thinning). Only shown when at least one of
            #   those indicators produced a value.
            {
              chm_src <- app_state$current_project$metadata$chm_source %||% "none"
              badges <- list()
              hauteur <- chm_badge_info(
                app_state$current_project$metadata, i18n)
              if (!is.null(hauteur)) {
                classe <- switch(hauteur$type,
                                 lidar = "badge text-bg-success",
                                 ancienne = "badge text-bg-warning",
                                 "badge text-bg-info")
                badges <- c(badges, list(
                  bslib::tooltip(
                    htmltools::tags$span(
                      class = classe,
                      style = "font-size: 0.75rem;",
                      htmltools::HTML("&#9889;"), " ", hauteur$label
                    ),
                    hauteur$tooltip
                  )
                ))
                # Synthetic inventory badge: P1/P3/E1 with non-NA
                # values imply ensure_inventory_fields() fired on
                # them (we have no NDP-2 terrain path today).
                synth_cols <- c("indicateur_p1_volume",
                                "indicateur_p3_qualite_bois",
                                "indicateur_e1_bois_energie")
                df <- sf::st_drop_geometry(sf_data)
                has_synth <- any(vapply(
                  intersect(synth_cols, names(df)),
                  function(col) any(!is.na(df[[col]])),
                  logical(1)
                ))
                if (has_synth) {
                  badges <- c(badges, list(
                    bslib::tooltip(
                      htmltools::tags$span(
                        class = "badge text-bg-warning",
                        style = "font-size: 0.75rem;",
                        htmltools::HTML("&#128203;"),
                        " ", i18n$t("augmented_inventory_ml_badge")
                      ),
                      i18n$t("augmented_inventory_ml_tooltip")
                    )
                  ))
                }
              }
              # Embedding de modele de fondation (spec 064) : le drapeau est celui
              # du coeur (`detect_ndp()$augmented`), pas une deduction locale.
              if ("embedding_ml" %in%
                  project_augmented_flags(app_state$current_project)) {
                badges <- c(badges, list(ndp_embedding_badge(i18n)))
              }
              do.call(htmltools::tagList, badges)
            },
            bslib::popover(
              htmltools::tags$span(
                class = "text-info",
                style = "cursor: help;",
                shiny::icon("circle-info", class = "fa-sm")
              ),
              htmltools::div(
                style = "max-height: 450px; overflow-y: auto; font-size: 0.85rem; line-height: 1.5;",
                # Titre
                htmltools::div(
                  style = "border-left: 4px solid #4a7c3f; padding: 10px 12px; background: #f4f8f2; margin-bottom: 10px;",
                  htmltools::tags$div(
                    style = "font-weight: bold; font-size: 1rem; color: #3a6330; margin-bottom: 2px;",
                    htmltools::HTML("&#9670; "), i18n$t("ndp_tip_title")
                  ),
                  htmltools::tags$em(style = "color: #555;", i18n$t("ndp_tip_subtitle"))
                ),
                # Introduction
                htmltools::p(
                  style = "margin: 8px 0; text-align: justify;",
                  htmltools::HTML(i18n$t("ndp_tip_intro"))
                ),
                # Section : Les 5 niveaux
                htmltools::div(
                  style = "background: #eaf1e6; padding: 5px 10px; margin: 10px 0 6px 0; border-radius: 3px; font-weight: bold; color: #3a6330;",
                  i18n$t("ndp_tip_levels_title")
                ),
                htmltools::HTML(i18n$t("ndp_tip_levels")),
                # Section : Ponderation Fibonacci
                htmltools::div(
                  style = "background: #eaf1e6; padding: 5px 10px; margin: 10px 0 6px 0; border-radius: 3px; font-weight: bold; color: #3a6330;",
                  htmltools::HTML("&#9733; &nbsp;"), i18n$t("ndp_tip_fibonacci_title")
                ),
                htmltools::p(
                  style = "margin: 0 0 8px 0; text-align: justify;",
                  i18n$t("ndp_tip_fibonacci_text")
                ),
                # Section : Confiance phi
                htmltools::div(
                  style = "background: #eaf1e6; padding: 5px 10px; margin: 10px 0 6px 0; border-radius: 3px; font-weight: bold; color: #3a6330;",
                  htmltools::HTML("&#966; &nbsp;"), i18n$t("ndp_tip_confidence_title")
                ),
                htmltools::p(
                  style = "margin: 0 0 8px 0; text-align: justify;",
                  i18n$t("ndp_tip_confidence_text")
                ),
                # Conclusion
                htmltools::tags$p(
                  style = "font-style: italic; color: #555; margin: 10px 0 0 0; padding-top: 8px; border-top: 1px solid #ddd; text-align: justify;",
                  i18n$t("ndp_tip_conclusion")
                )
              ),
              options = list(customClass = "popover-lg"),
              title = NULL
            )
          ),
          # Label " Confiance phi " a la taille du libelle " Score global "
          # (text-muted sans `small`) + barre descendue (`mt-2`) pour
          # l'aligner avec le texte " Taille image... " de la colonne centrale.
          ndp_progress_bar(ndp_result$ndp, lang = i18n$language,
                           label_class = "text-muted",
                           bar_class = "progress mt-2")
        )
      )
    })

    # ================================================================
    # OUTPUT: Radar plot
    # ================================================================
    output$radar_plot <- shiny::renderPlot({
      i18n <- get_i18n(app_state$language)
      sf_data <- family_scores()

      if (is.null(sf_data)) {
        plot.new()
        text(0.5, 0.5, i18n$t("no_data"), cex = 1.5, col = "gray50")
        return()
      }

      # Check that family columns exist
      family_cols <- grep("^famille_[a-z]", names(sf_data), value = TRUE)
      if (length(family_cols) == 0) {
        plot.new()
        text(0.5, 0.5, i18n$t("no_data"), cex = 1.5, col = "gray50")
        return()
      }

      ndp_level <- as.integer(app_state$current_project$metadata$ndp_level %||% 0L)
      ndp_info <- nemeton::get_ndp_level(ndp_level)
      confidence_pct <- round(ndp_info$confidence * 100, 1)
      ndp_subtitle <- sprintf("NDP %d \u2013 %s | %s : %s%%",
                               ndp_level, ndp_info$name,
                               i18n$t("ndp_confidence"), confidence_pct)

      # 1. Aggregate to single row (mean per family) - 20 parcels = 20 overlapping polygons
      # Meme agregation que le score global (coeur, ponderee par la surface).
      family_means <- as.data.frame(as.list(project_family_means(sf_data)))

      # 2. Reorder columns to match nemeton_radar axis order (F,A,W,B,N,C,E,P,S,R,T,L)
      radar_axis_order <- c("F", "A", "W", "B", "N", "C", "E", "P", "S", "R", "T", "L")
      ordered_cols <- vapply(radar_axis_order, get_famille_col, character(1))
      ordered_cols <- intersect(ordered_cols, names(family_means))
      family_means <- family_means[, ordered_cols, drop = FALSE]

      # 3. Wrap as sf (nemeton_radar requires sf)
      family_means_sf <- sf::st_as_sf(
        family_means,
        geometry = sf::st_sfc(sf::st_point(c(0, 0)), crs = 4326)
      )

      p <- nemeton_radar(family_means_sf, mode = "family", normalize = FALSE,
                         title = i18n$t("radar_title"))
      p + ggplot2::labs(subtitle = ndp_subtitle) +
        ggplot2::theme(
          plot.subtitle = ggplot2::element_text(
            hjust = 0.5, size = 11, color = "gray40",
            margin = ggplot2::margin(b = 10)
          )
        )
    })

    # ================================================================
    # OUTPUT: Summary table (one row per family)
    # ================================================================
    output$summary_table <- shiny::renderTable({
      i18n <- get_i18n(app_state$language)
      sf_data <- family_scores()

      if (is.null(sf_data)) return(NULL)

      lang <- app_state$language

      # Table partagee avec l'API et le MCP (service_synthesis.R) : memes
      # scores (2 decimales), NDP et nombre d'indicateurs presents.
      tab <- project_family_table(app_state$current_project, sf_data, lang)
      result <- data.frame(
        Family = tab$famille, Code = tab$code, Score = tab$score,
        NDP = tab$ndp, Indicators = tab$n_indicateurs,
        stringsAsFactors = FALSE
      )

      # Rename columns for display
      names(result) <- c(
        get_i18n(lang)$t("rapport_famille"),
        "Code",
        "Score",
        "NDP",
        get_i18n(lang)$t("synthese_nb_indicateurs")
      )

      result
    }, striped = TRUE, hover = TRUE, bordered = TRUE)

    # ================================================================
    # AI ANALYSIS: Generate synthesis analysis via ellmer
    # ================================================================
    # ORCHESTRATION - corps extrait. `profil` permet au lancement enchaine
    # d'imposer le profil choisi dans sa modale sans passer par
    # `updateSelectInput()`, qui ne prendrait effet qu'apres un aller-retour
    # client - donc trop tard pour la generation qu'on declenche dans la
    # foulee. NULL = on garde le selecteur de l'onglet.
    # `remplir_familles` : la case " toutes les familles " de l'onglet est
    # DECOCHEE par defaut (`<input type="checkbox">` sans `checked`). Le
    # lancement enchaine annonce pourtant " synthese + 12 familles " : il doit
    # donc l'imposer, sinon l'etape ne fait pas ce que son libelle promet.
    # NULL = on suit la case, comportement inchange pour le bouton.
    .generer_ia_synthese <- function(profil = NULL, remplir_familles = NULL,
                                     pipeline_req = NULL) {
      i18n <- get_i18n(app_state$language)
      if (deny_if_readonly(app_state, i18n)) return(i18n$t("lock_readonly_action"))

      # Check API key for providers that require one
      provider <- get_app_config("llm_provider", "anthropic")
      key_var <- get_llm_api_key_var(provider)
      if (!is.null(key_var) && nchar(Sys.getenv(key_var)) == 0) {
        msg <- gsub("\\{key_var\\}", key_var, i18n$t("ai_no_api_key"))
        shiny::showNotification(msg, type = "warning", duration = 8)
        # Rendre la RAISON, pas un simple NULL : c'est elle que le rapport du
        # lancement enchaine affiche. " Le lancement a ete refuse (prerequis
        # manquant) " ne permet a personne de savoir quoi corriger.
        return(msg)
      }

      sf_data <- family_scores()
      if (is.null(sf_data)) return(i18n$t("pipeline_skip_no_indicators"))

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
      rag_lang <- if (identical(app_state$language, "fr")) "fr" else "en"
      prompt <- build_synthesis_prompt(sf_data, language,
                                       project_ndp_level(app_state$current_project))
      expert <- profil %||% input$expert_profile %||% "generalist"
      system_prompt <- build_system_prompt(language, expert = expert)

      # v0.56.0 \u2014 R\u00e9cup\u00e9ration RAG (perspective sourc\u00e9e). Le contexte
      # est calcul\u00e9 AVANT l'appel LLM, inject\u00e9 au d\u00e9but du prompt
      # avec une consigne de citation, puis stock\u00e9 dans le
      # reactiveVal pour que `output$ai_sources` affiche le bloc
      # \u00ab Sources documentaires \u00bb sous la perspective.
      #
      # `rag_context()` est non-bloquant : toute erreur (corpus vide,
      # connexion DB indisponible, cl\u00e9 Mistral absente, etc.) renvoie
      # un payload vide \u2192 la perspective est g\u00e9n\u00e9r\u00e9e sans sources.
      app_con <- if (is_db_configured()) get_db_connection() else NULL
      on.exit({
        if (!is.null(app_con)) {
          tryCatch(close_db_connection(app_con), error = function(e) NULL)
        }
      }, add = TRUE)
      situation_text <- build_situation_summary(
        units       = sf_data,
        profile_key = expert,
        lang        = rag_lang
      )
      ctx <- rag_context(
        app_con        = app_con,
        profile_code   = rag_profile_code(expert),
        family_codes   = NULL,   # V1 : pas de filtre famille (cf. spec brief \u00a75.2)
        situation_text = situation_text,
        lang           = rag_lang
      )
      rag_ctx_synthesis(ctx)
      cite_rule <- if (!nzchar(ctx$prompt_block)) "" else if (rag_lang == "fr") {
        paste(
          "Appuie-toi sur les Documents de r\u00e9f\u00e9rence ci-dessus quand ils sont",
          "pertinents et cite-les avec leurs marqueurs [^n]. N'invente jamais",
          "de source ni de num\u00e9ro."
        )
      } else {
        paste(
          "Use the Reference documents above when relevant and cite them with",
          "their [^n] markers. Never invent a source or a number."
        )
      }
      user_prompt <- paste(
        Filter(nzchar, c(ctx$prompt_block, cite_rule, prompt)),
        collapse = "\n\n"
      )

      # Prompts prepares ICI, appels LLM dans un worker (`ia_task`) : les 1 a
      # 13 appels enchaines gelaient la boucle Shiny, donc toutes les sessions.
      prompts <- list(.synthese = user_prompt)
      skipped_families <- character(0)
      fam_names <- character(0)
      if (remplir_familles %||% isTRUE(input$fill_all_comments)) {
        all_indicators <- ai_family_indicators()
        if (!is.null(all_indicators)) {
          for (fc in get_family_codes()) {
            fam_config <- get_family_config(fc)
            fam_name <- if (identical(app_state$language, "fr")) fam_config$name_fr else fam_config$name_en
            # Extract family indicator data (same logic as mod_family.R)
            all_cols <- names(all_indicators)
            candidates <- c(fam_config$indicators, fam_config$column_names)
            matched <- character(0)
            for (col in candidates) {
              norm_col <- paste0(col, "_norm")
              if (norm_col %in% all_cols) matched <- c(matched, norm_col)
              else if (col %in% all_cols) matched <- c(matched, col)
            }
            matched <- unique(matched)
            if (length(matched) == 0) {
              cli::cli_warn("Skipping family {fc} ({fam_name}): no matching indicator columns")
              skipped_families <- c(skipped_families, fam_name)
              next
            }
            meta_cols <- intersect(c("ug_id", "label", "groupe"), all_cols)
            fam_ind_data <- all_indicators[, c(meta_cols, matched), drop = FALSE]
            fam_prompt <- build_analysis_prompt(fam_config, fam_ind_data, language)
            # Meme bloc RAG que la synthese (un seul retrieve, sources coherentes).
            prompts[[fc]] <- paste(
              Filter(nzchar, c(ctx$prompt_block, cite_rule, fam_prompt)),
              collapse = "\n\n")
            fam_names[[fc]] <- fam_name
          }
        }
      }
      # Mission 165 : cle = empreinte des invites REELLEMENT envoyees (scores,
      # contexte RAG, profil, langue), fournisseur et modele ; jamais de cle d'API.
      # Lancement enchaine : memes invites que la derniere generation complete =
      # a jour, aucun appel payant. Le bouton, lui, regenere toujours.
      pp_ia <- app_state$current_project$path
      ia_ctx$cle <- NULL
      if (!is.null(pp_ia)) {
        llm <- .etape_llm_identite()
        cle_ia <- .cle_etape_ia("ia_synthese", system_prompt, prompts,
                                llm$provider, llm$modele)
        date_ok <- if (!is.null(pipeline_req)) {
          com <- tryCatch(load_comments(app_state$project_id), error = function(e) NULL)
          .etape_a_jour(.etape_cache_dir(pp_ia), "ia_synthese", cle_ia,
                        resultat_present = nzchar(com$synthesis %||% ""),
                        forcer = pipeline_req$forcer)
        }
        if (!is.null(date_ok)) {
          shiny::removeNotification(notif_id)
          shiny::updateActionButton(session, "ai_generate",
                                    label = i18n$t("ai_generate"),
                                    icon = bsicons::bs_icon("stars"))
          return(paste0("a_jour|", date_ok))
        }
        .etape_effacer_cle(.etape_cache_dir(pp_ia), "ia_synthese")
        ia_ctx$cle <- list(cle = cle_ia, pp = pp_ia)
      }
      ia_ctx$notif <- notif_id
      # Progression (i/n) : le worker l'ecrit dans ce fichier avant chaque
      # appel, `ia_progression()` la relit (regression de l'audit 1.0, lot 5 :
      # le passage en worker avait fait perdre le "Famille (i/13)").
      ia_ctx$progress_file <- if (length(prompts) > 1L) {
        tempfile("nemeton_ia_", fileext = ".txt")
      }
      ia_ctx$labels <- c(.synthese = i18n$t("tab_synthesis"), unlist(fam_names))
      ia_ctx$pid <- shiny::isolate(app_state$project_id)
      ia_ctx$familles <- length(prompts) > 1L
      ia_ctx$skipped <- skipped_families
      ia_ctx$fam_names <- fam_names
      ia_ctx$fam_base <- as.list(shiny::isolate(app_state$family_comments))
      ia_task$invoke(system_prompt, prompts, ia_ctx$progress_file)
      "en_cours"
    }

    ia_ctx <- new.env(parent = emptyenv())
    ia_task <- shiny::ExtendedTask$new(function(system_prompt, prompts,
                                                progress_file = NULL) {
      llm_batch_async(system_prompt, prompts, retries = 1L,
                      progress_file = progress_file)
    })

    # Relue chaque seconde, et seulement pendant la generation.
    ia_progression <- shiny::reactive({
      if (!identical(ia_task$status(), "running")) return(NULL)
      shiny::invalidateLater(1000)
      .llm_progress_read(ia_ctx$progress_file)
    })
    shiny::observeEvent(ia_progression(), {
      p <- ia_progression()
      if (is.null(ia_ctx$notif)) return()
      i18n <- get_i18n(app_state$language)
      label <- if (p$nom %in% names(ia_ctx$labels)) ia_ctx$labels[[p$nom]] else p$nom
      shiny::showNotification(
        htmltools::div(shiny::icon("spinner", class = "fa-spin me-2"),
                       sprintf(i18n$t("ai_progression_fmt"), label, p$i, p$n)),
        id = ia_ctx$notif, type = "message", duration = NULL)
    })

    # Application du resultat de la generation IA (synthese + familles).
    shiny::observeEvent(ia_task$status(), {
      st <- ia_task$status()
      if (!st %in% c("success", "error")) return()
      i18n <- get_i18n(app_state$language)
      if (!is.null(ia_ctx$notif)) shiny::removeNotification(ia_ctx$notif)
      if (!is.null(ia_ctx$progress_file)) {
        unlink(c(ia_ctx$progress_file, paste0(ia_ctx$progress_file, ".tmp")))
      }
      # Restore button. L'icone doit etre celle de l'accent IA : la restaurer
      # en " robot " reviendrait a defaire l'accent des la premiere generation.
      shiny::updateActionButton(session, "ai_generate",
                                label = i18n$t("ai_generate"),
                                icon = bsicons::bs_icon("stars"))
      req_pipe <- ia_ctx$pipeline_req
      ia_ctx$pipeline_req <- NULL
      repondre <- function(statut, msg = NULL) {
        if (!is.null(req_pipe)) pipeline_answer(app_state, req_pipe, statut, msg)
      }
      # Projet change pendant la generation : ne rien ecrire dans l'autre.
      if (!identical(shiny::isolate(app_state$project_id), ia_ctx$pid)) {
        repondre("skipped", i18n$t("pipeline_skip_not_started"))
        return()
      }
      res <- if (identical(st, "success")) {
        tryCatch(ia_task$result(), error = function(e) NULL)
      }
      synthesis_response <- res$results$.synthese
      if (is.null(synthesis_response)) {
        detail <- res$errors[[".synthese"]] %||%
          tryCatch(ia_task$result(), error = function(e) conditionMessage(e))
        msg_llm <- paste(i18n$t("ai_error"), ":", strip_ansi(as.character(detail)[1]))
        shiny::showNotification(msg_llm, type = "error", duration = 8)
        # L'appel LLM a echoue : la chaine doit le rapporter comme une erreur,
        # pas " reussie " (cf. Couchey : etape verte pour une perspective
        # inexistante). Le message porte le detail, utile pour corriger.
        repondre("error", .strip_ansi(msg_llm))
        return()
      }
      shiny::updateTextAreaInput(session, "synthesis_comments", value = synthesis_response)

      family_comments_local <- ia_ctx$fam_base %||% list()
      if (isTRUE(ia_ctx$familles)) {
        codes_ok <- setdiff(names(res$results), ".synthese")
        for (fc in codes_ok) family_comments_local[[fc]] <- res$results[[fc]]
        failed_families <- unname(ia_ctx$fam_names[setdiff(names(res$errors), ".synthese")])
        skipped_families <- ia_ctx$skipped %||% character(0)
        # Commit all family comments to app_state in a single atomic
        # write (mod_family observers fire once, nothing lost mid-loop).
        app_state$family_comments <- family_comments_local
        app_state$refresh_family_comments <- Sys.time()
        if (length(failed_families) > 0L || length(skipped_families) > 0L) {
          msg_parts <- character(0)
          if (length(failed_families) > 0L) {
            msg_parts <- c(msg_parts, sprintf(i18n$t("ai_familles_echec"),
                                              paste(failed_families, collapse = ", ")))
          }
          if (length(skipped_families) > 0L) {
            msg_parts <- c(msg_parts, sprintf(i18n$t("ai_familles_sans_donnees"),
                                              paste(skipped_families, collapse = ", ")))
          }
          shiny::showNotification(paste(msg_parts, collapse = " \u2014 "),
                                  type = "warning", duration = 12)
        }
      }

      # Save comments to disk using local variables (not reactive values)
      project_id <- app_state$project_id
      if (!is.null(project_id)) {
        # v0.85.0 - persister le contexte RAG (sources_md + n_sources) en
        # meme temps que le commentaire, pour le reafficher au reload et
        # alimenter les notes de bas de page de l'export Quarto.
        ctx_now <- rag_ctx_synthesis()
        save_comments(project_id,
                      synthesis = synthesis_response,
                      families = family_comments_local,
                      synthesis_sources = list(
                        sources_md = ctx_now$sources_md %||% "",
                        n_sources  = as.integer(ctx_now$n_sources %||% 0L)
                      ))
        # v0.52.9 - signal aux autres modules (mod_action_plan).
        app_state$comments_refresh <- (app_state$comments_refresh %||% 0L) + 1L
        # Mission 165 : cle ecrite seulement si TOUT est passe (aucune famille en
        # echec ni sautee) : un resultat partiel recalcule au prochain passage.
        # Une famille SANS colonne d'indicateur (absence structurelle de donnees,
        # `ia_ctx$skipped`) n'est pas un echec : elle n'empeche pas la cle.
        incomplet <- length(setdiff(names(res$errors), ".synthese")) > 0L
        if (!incomplet && !is.null(ia_ctx$cle)) {
          .etape_ecrire_cle(.etape_cache_dir(ia_ctx$cle$pp), "ia_synthese",
                            ia_ctx$cle$cle)
        }
      } else {
        cli::cli_warn("Cannot save comments: project_id is NULL")
      }
      repondre("ok")
    })

    shiny::observeEvent(input$ai_generate, .generer_ia_synthese())

    # --- Lancement enchaine : etape " ia_synthese " --------------------
    # La generation tourne en worker (audit 1.0) : un refus immediat (cle
    # absente, rien a resumer) repond tout de suite ; sinon l'etape repond a
    # l'arrivee du resultat.
    shiny::observeEvent(app_state$pipeline_request, {
      req <- app_state$pipeline_request
      if (!pipeline_targets(req, "ia_synthese")) return()
      i18n <- get_i18n(app_state$language %||% "fr")
      projet <- app_state$current_project
      if (is.null(projet)) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_no_project"))
        return()
      }
      if (!isTRUE(projet$metadata$indicators_computed)) {
        pipeline_answer(app_state, req, "skipped", i18n$t("pipeline_skip_no_indicators"))
        return()
      }
      # `.generer_ia_synthese()` rend TRUE si elle a genere, ou une CHAINE
      # disant pourquoi elle a refuse (cle API absente, aucun indicateur a
      # resumer). On distingue ce refus - un saut, avec sa raison - d'une
      # erreur survenue en cours de generation.
      # PAS de `<<-` ici : le bloc d'un `tryCatch` s'evalue dans le frame
      # APPELANT, donc `<<-` sauterait par-dessus cet observer pour aller
      # chercher `raison` dans le namespace du paquet. Il restait NULL et le
      # rapport affichait " prerequis manquant " a la place de la vraie cause -
      # exactement ce qui a masque l'echec Mistral du run du 2026-08-29. On
      # renvoie donc la raison PAR LA VALEUR.
      ok <- tryCatch({
        res <- .generer_ia_synthese(profil = pipeline_profil(req),
                                    remplir_familles = TRUE,
                                    pipeline_req = req)
        if (isTRUE(res)) TRUE else as.character(res)[1]
      }, error = function(e) {
        cli::cli_warn("pipeline ia_synthese: {conditionMessage(e)}")
        conditionMessage(e)
      })
      if (is.character(ok) && startsWith(ok, "a_jour|")) {
        pipeline_answer(app_state, req, "skipped",
                        sprintf(i18n$t("pipeline_skip_etape_a_jour"),
                                sub("^a_jour\\|", "", ok)))
        return()
      }
      # Generation lancee en worker : l'etape repondra a son arrivee
      # (observateur de `ia_task`), pas maintenant.
      if (identical(ok, "en_cours")) {
        ia_ctx$pipeline_req <- req
        return()
      }
      # Trois issues distinctes, pas deux : `TRUE` = genere, une chaine =
      # message d'erreur, `FALSE` = la generation a refuse de partir (cle
      # API absente, rien a resumer) - c'est un saut, pas un echec.
      pipeline_answer(
        app_state, req,
        if (isTRUE(ok)) "ok" else if (is.character(ok)) "error" else "skipped",
        if (isTRUE(ok)) NULL else if (is.character(ok)) .strip_ansi(as.character(ok))
        else i18n$t("pipeline_skip_not_started"))
    })

    # ================================================================
    # OBSERVER: Save synthesis comment on manual edit (debounced)
    # ================================================================
    synthesis_comments_d <- shiny::debounce(
      shiny::reactive(input$synthesis_comments), 1000)
    shiny::observeEvent(synthesis_comments_d(), {
      if (.comments_readonly(app_state, session)) return()
      project_id <- app_state$project_id
      if (!is.null(project_id)) {
        save_comments(project_id,
                      synthesis = input$synthesis_comments,
                      families = app_state$family_comments)
        # v0.52.9 - symetrique avec l'observer AI : signaler le
        # changement aux modules consommateurs.
        app_state$comments_refresh <- (app_state$comments_refresh %||% 0L) + 1L
      }
    }, ignoreInit = TRUE)

    # ================================================================
    # OBSERVER: Restore comments when project loads
    # ================================================================
    # v0.85.0 - ne reagir qu'a un VRAI changement de projet (id), pas a
    # chaque reassignation de `current_project`. L'attache differee de
    # `indicators_sf` (v0.78.0) re-assigne `current_project` ~0,1 s apres
    # le chargement, avec le MEME id : sans ce garde, l'observer remettait
    # `rag_ctx_synthesis` a NULL et restaurait depuis la copie in-memory
    # (stale, sans `synthesis_sources` fraichement genere) -> le bloc
    # " Sources documentaires " pouvait disparaitre apres une generation.
    # Projet existant (mission 365) : la date du vol LiDAR se relit sans rien
    # recalculer, une fois par projet et par session.
    dates_demandees <- character(0)
    essais <- list()
    relance <- shiny::reactiveVal(0L)
    date_task <- shiny::ExtendedTask$new(function(pid, parcels) {
      promises::then(.lidar_date_vol_async(parcels),
                     function(d) list(id = pid, date = d))
    })
    shiny::observeEvent(list(app_state$current_project, relance()), {
      p <- app_state$current_project
      if (!isTRUE(p$metadata$chm_source %in% c("lidar_hd", "lasr")) ||
          !is.null(p$metadata$chm_info$date_vol) || is.null(p$parcels) ||
          is.null(p$id) || p$id %in% dates_demandees) return()
      dates_demandees <<- c(dates_demandees, p$id)
      date_task$invoke(p$id, p$parcels)
    })
    shiny::observeEvent(date_task$status(), {
      if (!identical(date_task$status(), "success")) return()
      lu <- date_task$result()
      p <- app_state$current_project
      if (isTRUE(attr(lu$date, "panne"))) {
        # Hors ligne : trois reessais au plus, chacun apres un delai.
        n <- (essais[[lu$id]] %||% 0L) + 1L
        essais[[lu$id]] <<- n
        if (n <= 3L) {
          .later_sur(function() {
            dates_demandees <<- setdiff(dates_demandees, lu$id)
            relance(shiny::isolate(relance()) + 1L)
          }, getOption("nemetonshiny.vol_retry_s", 60))
        }
        return()
      }
      if (!identical(p$id, lu$id)) return()
      info <- .chm_info_date_relue(p$metadata, lu$date)
      if (is.null(info)) return()
      if (!project_is_readonly(app_state)) {
        update_project_metadata(
          lu$id, list(chm_info = info, lidar_date_vol = info$date_vol))
      }
      app_state$current_project$metadata$lidar_date_vol <- info$date_vol
      app_state$current_project$metadata$chm_info <- info
    })

    last_loaded_pid <- shiny::reactiveVal(NULL)
    shiny::observeEvent(app_state$current_project, {
      project <- app_state$current_project
      pid <- project$id %||% NA_character_
      if (identical(pid, last_loaded_pid())) return()
      last_loaded_pid(pid)

      # Always reset comments first to avoid stale data from previous project
      shiny::updateTextAreaInput(session, "synthesis_comments", value = "")
      app_state$family_comments <- list()
      # v0.85.0 - reset puis restaure le contexte RAG (sources) persiste,
      # pour que le bloc " Sources documentaires " reapparaisse au reload
      # (et pas seulement apres une nouvelle generation en session).
      rag_ctx_synthesis(NULL)

      # Then restore from new project if available
      if (!is.null(project$comments)) {
        if (!is.null(project$comments$synthesis) &&
            nchar(project$comments$synthesis) > 0) {
          shiny::updateTextAreaInput(session, "synthesis_comments",
                                     value = project$comments$synthesis)
        }
        if (is.list(project$comments$families)) {
          app_state$family_comments <- project$comments$families
        }
        # Restaurer le contexte RAG des qu'une perspective a ete generee
        # (synthese non vide), meme sans sources : ainsi le bloc
        # " Sources documentaires " reapparait au reload, et la note
        # explicative " generee sans sources " aussi quand le corpus
        # etait muet/indisponible au moment de la generation.
        has_synthesis <- !is.null(project$comments$synthesis) &&
          nchar(project$comments$synthesis) > 0
        src <- project$comments$synthesis_sources
        if (!is.null(src) && has_synthesis) {
          rag_ctx_synthesis(list(
            sources_md = as.character(src$sources_md %||% ""),
            n_sources  = suppressWarnings(as.integer(src$n_sources %||% 0L))
          ))
        }
      }

      # Signal family modules to reload (cleared or restored)
      app_state$refresh_family_comments <- Sys.time()
    }, ignoreInit = TRUE)

    # ================================================================
    # OBSERVER: Clear comments when commune/department changes
    # ================================================================
    shiny::observeEvent(app_state$clear_all_comments, {
      shiny::updateTextAreaInput(session, "synthesis_comments", value = "")
    }, ignoreInit = TRUE)

    # ================================================================
    # DOWNLOAD: GeoPackage export
    # ================================================================
    output$download_gpkg <- shiny::downloadHandler(
      filename = function() {
        project <- app_state$current_project
        name <- if (!is.null(project$metadata$name)) {
          gsub("[^a-zA-Z0-9_-]", "_", project$metadata$name)
        } else {
          "nemeton_export"
        }
        paste0(name, ".gpkg")
      },
      content = function(file) {
        sf_data <- family_scores()
        if (is.null(sf_data)) {
          # Write empty file
          writeLines("No data available", file)
          return()
        }

        # Colonnes P4 du coeur quand une vocation est declaree (spec 072).
        # L'export ne depend jamais de P4 : sans P4, il est fait sans ses colonnes.
        sf_data <- p4_colonnes_export(
          sf_data, app_state$current_project,
          on_echec = function() shiny::showNotification(
            get_i18n(app_state$language)$t("p4_export_sans"), type = "warning"))
        sf::st_write(sf_data, file, driver = "GPKG", delete_dsn = TRUE, quiet = TRUE)
      }
    )

    # ================================================================
    # REACTIVE: Cover image path
    # ================================================================
    cover_image_path <- shiny::reactive({
      img <- input$cover_image
      if (is.null(img)) return(NULL)
      img$datapath
    })

    # ================================================================
    # DOWNLOAD: PDF report
    # ================================================================
    output$download_pdf <- shiny::downloadHandler(
      filename = function() {
        project <- app_state$current_project
        name <- if (!is.null(project$metadata$name)) {
          gsub("[^a-zA-Z0-9_-]", "_", project$metadata$name)
        } else {
          "nemeton_report"
        }
        paste0(name, "_report.pdf")
      },
      content = function(file) {
        i18n <- get_i18n(app_state$language)
        sf_data <- family_scores()
        project <- app_state$current_project

        if (is.null(sf_data) || is.null(project)) {
          shiny::showNotification(
            i18n$t("no_data"),
            type = "warning"
          )
          writeLines("No data available", file)
          return()
        }

        # Show progress notification
        notif_id <- shiny::showNotification(
          htmltools::div(
            shiny::icon("spinner", class = "fa-spin me-2"),
            get_i18n(app_state$language)$t("synthese_pdf_en_cours")
          ),
          type = "message",
          duration = NULL
        )

        tryCatch({
          # Get synthesis comments if available
          comments <- input$synthesis_comments
          if (!is.null(comments) && nchar(trimws(comments)) == 0) {
            comments <- NULL
          }
          # v0.84.5 - vraies notes de bas de page dans le rapport Quarto.
          # `.prepare_footnotes()` garde la 1re occurrence de chaque ref
          # [^n] VALIDE comme note, retire les refs orphelines (numeros
          # cites par le LLM au-dela des sources existantes) et les
          # doublons (Pandoc ne sait pas referencer 2x une meme note), et
          # appende les definitions [^n]: derivees des sources persistees.
          # v0.84.9 - utiliser EN PRIORITE le contexte RAG de session
          # (`rag_ctx_synthesis()`), identique a ce qu'affiche le bloc
          # " Sources documentaires ". La copie in-memory
          # `current_project$comments$synthesis_sources` n'est PAS
          # rafraichie apres une generation (seul le disque l'est) :
          # l'utiliser comme source unique donnait des definitions
          # perimees (ou absentes) -> les `[^n]` restaient litteraux dans
          # le PDF alors que l'ecran montrait les bonnes sources.
          # Calcule une seule fois : sert a la synthese ET aux familles.
          src_md <- rag_ctx_synthesis()$sources_md %||%
            app_state$current_project$comments$synthesis_sources$sources_md
          if (!is.null(comments)) {
            comments <- .prepare_footnotes(comments, src_md %||% "")
          }

          # Get cover image if uploaded
          cover_img <- cover_image_path()

          # Collect family comments from app_state
          fam_comments <- app_state$family_comments
          if (!is.null(fam_comments)) {
            # Clean empty comments
            fam_comments <- lapply(fam_comments, function(x) {
              if (is.null(x) || nchar(trimws(x)) == 0) NULL else x
            })
            # Remove NULL entries
            fam_comments <- fam_comments[!vapply(fam_comments, is.null, logical(1))]
            if (length(fam_comments) == 0) fam_comments <- NULL
          }

          # v0.85.x - memes notes de bas de page " une note par source " que
          # la synthese, MAIS par famille : labels namespaces [^C-1] (pas de
          # collision avec la synthese / les autres familles dans le meme PDF)
          # + bloc " Sources documentaires " recapitulatif sous chaque
          # commentaire. Corrige la repetition d'une meme source sous plusieurs
          # numeros dans les pages familles.
          if (!is.null(fam_comments)) {
            fam_codes <- names(fam_comments)
            fam_comments <- stats::setNames(
              lapply(fam_codes, function(code) {
                .prepare_family_footnotes(fam_comments[[code]], src_md %||% "", code)
              }),
              fam_codes
            )
          }

          # Generate PDF
          generate_report_pdf(
            project = project,
            family_scores = sf_data,
            output_file = file,
            language = app_state$language,
            synthesis_comments = comments,
            family_comments = fam_comments,
            cover_image = cover_img,
            use_quarto = TRUE,
            regen_units = app_state$regeneration_result
          )

          # Also save a copy in the project's exports/ directory
          project_path <- project$path
          if (!is.null(project_path) && dir.exists(project_path)) {
            exports_dir <- file.path(project_path, "exports")
            if (!dir.exists(exports_dir)) {
              dir.create(exports_dir, showWarnings = FALSE)
            }
            export_name <- gsub("[^a-zA-Z0-9_-]", "_", project$metadata$name %||% "nemeton_report")
            export_file <- file.path(exports_dir, paste0(export_name, "_report.pdf"))
            file.copy(file, export_file, overwrite = TRUE)
          }

          shiny::removeNotification(notif_id)
          shiny::showNotification(
            get_i18n(app_state$language)$t("synthese_pdf_genere"),
            type = "message",
            duration = 3
          )
        }, error = function(e) {
          shiny::removeNotification(notif_id)
          shiny::showNotification(
            paste(i18n$t("error"), ":", conditionMessage(e)),
            type = "error",
            duration = 8
          )
          writeLines(paste("Error generating report:", conditionMessage(e)), file)
        })
      }
    )

  })
}
