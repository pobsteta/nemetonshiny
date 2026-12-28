#' Export Services
#'
#' @description
#' Functions for exporting nemeton project data and generating reports.
#'
#' @name service_export
#' @keywords internal
NULL


#' Extract footnote definitions (id -> text) from a RAG sources markdown
#'
#' `nemeton::format_citations()` emits source entries as lines
#' `"[^1] author ... p. N. <url>"` (no colon -> not a valid Pandoc footnote
#' definition). Returns a named character vector `id -> text`.
#' @noRd
.parse_source_defs <- function(sources_md) {
  if (is.null(sources_md) || !nzchar(sources_md)) return(character(0))
  lines <- strsplit(as.character(sources_md), "\n", fixed = TRUE)[[1]]
  fn <- grep("^\\s*\\[\\^[0-9]+\\]\\s", lines, value = TRUE)
  if (!length(fn)) return(character(0))
  ids  <- sub("^\\s*\\[\\^([0-9]+)\\].*$", "\\1", fn)
  txts <- sub("^\\s*\\[\\^[0-9]+\\]\\s+", "", fn)
  stats::setNames(txts, ids)
}

#' Make a synthesis comment's `[^n]` references render as REAL footnotes
#'
#' The synthesis perspective carries inline footnote references (`[^1]`,
#' `[^2]`, ...) but the raw text alone gives Pandoc no definitions, so they
#' print as literal `[^2]`. Two real-world complications (observed on
#' generated perspectives) must be handled or the literals remain:
#'
#'  * **Orphan refs** - the LLM sometimes cites a number BEYOND the
#'    available sources (e.g. `[^7]` when only 4 sources exist). Such refs
#'    have no definition -> Pandoc keeps them literal.
#'  * **Duplicate refs** - the same `[^n]` is referenced several times
#'    (body + a " Sources mobilisees " summary). Pandoc does NOT support
#'    referencing one footnote twice -> 2nd+ occurrences stay literal.
#'
#' Strategy: keep the FIRST occurrence of each VALID id (one that has a
#' definition) as a real footnote, and STRIP every orphan / duplicate
#' `[^n]` marker (no more literal eyesores). Footnote definitions are
#' appended for the ids actually used, in numeric order.
#'
#' @param comment Character. The synthesis comment (may carry `[^n]`).
#' @param sources_md Character. The persisted `synthesis_sources$sources_md`.
#' @return The comment with cleaned refs + appended `[^n]: ...` definitions,
#'   ready for Quarto/Pandoc. Unchanged when there is nothing to resolve.
#' @noRd
.prepare_footnotes <- function(comment, sources_md) {
  if (is.null(comment) || !nzchar(comment)) return(comment)
  defs <- .parse_source_defs(sources_md)
  if (!length(defs)) return(comment)

  # v0.84.10 - dedup par CONTENU : une meme source peut apparaitre dans
  # `sources_md` sous plusieurs ids (corpus ingere en plusieurs documents,
  # ou ancienne numerotation par chunk). On veut UNE seule note par source.
  # Pour chaque texte de citation, on retient un id CANONIQUE (le 1er
  # rencontre) et on reecrit toutes les refs vers cet id.
  canon_by_id   <- character(0)   # id source -> id canonique
  canon_text    <- character(0)   # id canonique -> texte
  text_to_canon <- character(0)   # texte -> id canonique
  for (id in names(defs)) {
    txt <- defs[[id]]
    if (txt %in% names(text_to_canon)) {
      canon_by_id[id] <- text_to_canon[[txt]]
    } else {
      text_to_canon[[txt]] <- id
      canon_by_id[id]      <- id
      canon_text[id]       <- txt
    }
  }

  pat     <- "\\[\\^[0-9]+\\]"
  markers <- regmatches(comment, gregexpr(pat, comment, perl = TRUE))[[1]]
  if (!length(markers)) return(comment)  # no refs -> nothing to do
  pieces  <- strsplit(comment, pat, perl = TRUE)[[1]]

  used <- character(0)   # ids canoniques deja emis comme note
  out  <- if (length(pieces)) pieces[1] else ""
  for (i in seq_along(markers)) {
    id    <- sub("\\[\\^([0-9]+)\\]", "\\1", markers[i])
    canon <- if (id %in% names(canon_by_id)) canon_by_id[[id]] else NA_character_
    # garder la 1re ref vers chaque source UNIQUE ; retirer orphelines,
    # doublons d'id ET doublons de SOURCE (meme contenu, id different).
    keep  <- !is.na(canon) && !(canon %in% used)
    tok   <- if (keep) sprintf("[^%s]", canon) else ""
    if (keep) used <- c(used, canon)
    nxt   <- if (i + 1L <= length(pieces)) pieces[i + 1L] else ""
    out   <- paste0(out, tok, nxt)
  }

  # Cosmetic - stripping refs (orphelines / doublons / d'un resume
  # " Sources mobilisees : [^x], [^y] ") laisse des virgules orphelines
  # ("... : , , ."). On les recolle conservativement.
  out <- gsub("\\s*,(\\s*,)+", ",", out, perl = TRUE)  # runs of commas -> one
  out <- gsub(":\\s*,\\s*", ": ", out, perl = TRUE)    # ": ," -> ": "
  out <- gsub(",\\s*([.;])", "\\1", out, perl = TRUE)  # ", ." -> "."
  out <- gsub(":\\s*([.;])", "\\1", out, perl = TRUE)  # ": ." -> "." (empty list)

  if (length(used)) {
    u <- unique(used)
    u <- u[order(as.integer(u))]
    fn_defs <- vapply(u, function(cid) sprintf("[^%s]: %s", cid, canon_text[[cid]]),
                      character(1))
    out <- paste0(out, "\n\n", paste(fn_defs, collapse = "\n"))
  }
  out
}


#' Resolve a family comment's `[^n]` refs into per-family page-bottom footnotes
#'
#' Companion to [.prepare_footnotes()] for the per-family analysis pages. Same
#' content deduplication (one note per UNIQUE source, keep the first reference,
#' strip orphan / duplicate markers), with footnote labels **namespaced per
#' family** (`[^C-1]`, `[^C-2]`, ...) so they never collide with the synthesis
#' footnotes - or another family's - in the same Pandoc/LaTeX document (numeric
#' ids would clash and Pandoc cannot reference one definition twice).
#'
#' Only page-bottom footnotes are emitted; the visible per-family sources list
#' lives in the app UI (see [.family_sources_md()]), not in the PDF body.
#'
#' @param comment Character. The family comment (may carry `[^n]`).
#' @param sources_md Character. The persisted `synthesis_sources$sources_md`.
#' @param code Character. Family code (B, C, ...) used as the label namespace.
#' @return The processed comment, ready for Quarto/Pandoc. Unchanged when there
#'   is nothing to resolve (no comment, no sources, or no markers).
#' @noRd
.prepare_family_footnotes <- function(comment, sources_md, code) {
  if (is.null(comment) || !nzchar(comment)) return(comment)
  defs <- .parse_source_defs(sources_md)
  if (!length(defs)) return(comment)

  # Content dedup: one canonical id per UNIQUE source text (cf. .prepare_footnotes).
  text_to_canon <- character(0)
  canon_by_id   <- character(0)
  canon_text    <- character(0)
  for (id in names(defs)) {
    txt <- defs[[id]]
    if (txt %in% names(text_to_canon)) {
      canon_by_id[id] <- text_to_canon[[txt]]
    } else {
      text_to_canon[[txt]] <- id
      canon_by_id[id]      <- id
      canon_text[id]       <- txt
    }
  }

  pat     <- "\\[\\^[0-9]+\\]"
  markers <- regmatches(comment, gregexpr(pat, comment, perl = TRUE))[[1]]
  if (!length(markers)) return(comment)  # no refs -> nothing to do
  pieces  <- strsplit(comment, pat, perl = TRUE)[[1]]

  used_order <- character(0)   # canonical ids in first-seen order
  label_of   <- character(0)   # canonical id -> "<code>-<k>"
  out <- if (length(pieces)) pieces[1] else ""
  for (i in seq_along(markers)) {
    id    <- sub("\\[\\^([0-9]+)\\]", "\\1", markers[i])
    canon <- if (id %in% names(canon_by_id)) canon_by_id[[id]] else NA_character_
    # keep the FIRST ref to each unique source; strip orphans / duplicates
    # (Pandoc cannot reference one footnote definition twice).
    keep  <- !is.na(canon) && !(canon %in% used_order)
    if (keep) {
      used_order <- c(used_order, canon)
      label_of[canon] <- sprintf("%s-%d", code, length(used_order))
    }
    tok   <- if (keep) sprintf("[^%s]", label_of[[canon]]) else ""
    nxt   <- if (i + 1L <= length(pieces)) pieces[i + 1L] else ""
    out   <- paste0(out, tok, nxt)
  }

  # Recollapse punctuation left by stripped markers (same as .prepare_footnotes).
  out <- gsub("\\s*,(\\s*,)+", ",", out, perl = TRUE)
  out <- gsub(":\\s*,\\s*", ": ", out, perl = TRUE)
  out <- gsub(",\\s*([.;])", "\\1", out, perl = TRUE)
  out <- gsub(":\\s*([.;])", "\\1", out, perl = TRUE)

  if (length(used_order)) {
    # page-bottom footnote definitions (rendered where [^code-k] appears)
    fn_defs <- vapply(used_order, function(cid)
      sprintf("[^%s]: %s", label_of[[cid]], canon_text[[cid]]), character(1))
    out <- paste0(out, "\n\n", paste(fn_defs, collapse = "\n"))
  }
  out
}


#' Distinct documentary sources cited by a family comment (markdown block)
#'
#' Builds the per-family " Sources documentaires " list shown in the app UI
#' under a family's comment. Parses the `[^n]` markers actually cited in the
#' comment, looks their definitions up in the shared RAG `sources_md`, and
#' returns them as a markdown block of distinct sources (deduplicated by
#' content, in first-citation order), each line keeping its original `[^n]`
#' label so it matches the markers shown in the comment textarea.
#'
#' @param comment Character. The family comment (may carry `[^n]`).
#' @param sources_md Character. The shared `synthesis_sources$sources_md`.
#' @return Character. A markdown block (entries separated by blank lines), or
#'   "" when the comment cites no resolvable source.
#' @noRd
.family_sources_md <- function(comment, sources_md) {
  if (is.null(comment) || !nzchar(comment)) return("")
  defs <- .parse_source_defs(sources_md)
  if (!length(defs)) return("")

  markers <- regmatches(comment, gregexpr("\\[\\^[0-9]+\\]", comment, perl = TRUE))[[1]]
  if (!length(markers)) return("")
  ids <- sub("\\[\\^([0-9]+)\\]", "\\1", markers)

  seen_text <- character(0)
  out       <- character(0)
  for (id in ids) {
    if (!(id %in% names(defs))) next            # orphan ref -> skip
    txt <- defs[[id]]
    if (txt %in% seen_text) next                # same source already listed
    seen_text <- c(seen_text, txt)
    out <- c(out, sprintf("[^%s] %s", id, txt))
  }
  if (!length(out)) return("")
  paste(out, collapse = "\n\n")
}


#' Check if Quarto is installed
#'
#' @description
#' Checks if both Quarto CLI and the quarto R package are available and working.
#'
#' @return Logical. TRUE if Quarto is fully available.
#' @noRd
is_quarto_installed <- function() {
  # Check R package first
  if (!requireNamespace("quarto", quietly = TRUE)) {
    return(FALSE)
  }

  # Check CLI exists
  quarto_path <- Sys.which("quarto")
  if (nchar(quarto_path) == 0) {
    return(FALSE)
  }

  # Verify CLI actually works
 tryCatch({
    result <- system2("quarto", "--version", stdout = TRUE, stderr = TRUE)
    return(length(result) > 0 && !any(grepl("error|not found", result, ignore.case = TRUE)))
  }, error = function(e) {
    return(FALSE)
  })
}


#' Ensure Quarto is installed
#'
#' @description
#' Checks if Quarto is installed.
#'
#' @return Logical. TRUE if Quarto is available.
#' @noRd
ensure_quarto_installed <- function() {
  is_quarto_installed()
}


#' Generate PDF report for a project
#'
#' @description
#' Generates a PDF report using Quarto with all project data,
#' including radar chart, family scores, and indicator maps.
#'
#' @param project List. The project object with metadata, parcels, and indicators.
#' @param family_scores sf. Family scores computed by create_family_index().
#' @param output_file Character. Path to output PDF file.
#' @param language Character. Language code ("fr" or "en").
#' @param synthesis_comments Character. Optional synthesis comments to include.
#' @param family_comments Named list. Optional comments per family (keyed by family code).
#' @param cover_image Character. Optional path to cover image for first page.
#'
#' @return Character. Path to generated PDF file, or NULL on failure.
#'
#' @noRd
generate_pdf_report <- function(project,
                                family_scores,
                                output_file,
                                language = "fr",
                                synthesis_comments = NULL,
                                family_comments = NULL,
                                cover_image = NULL,
                                regen_units = NULL) {
  # Check Quarto installation
  if (!ensure_quarto_installed()) {
    stop("Quarto is required for PDF report generation but is not available.",
         call. = FALSE)
  }

  # Create temporary directory for report generation
  temp_dir <- tempfile("nemeton_report_")
  dir.create(temp_dir, recursive = TRUE)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)

  # Copy template to temp directory
  template_path <- system.file("quarto", "report_template.qmd", package = "nemetonshiny")
  if (!file.exists(template_path)) {
    stop("Report template not found. Package may be incomplete.", call. = FALSE)
  }

  report_qmd <- file.path(temp_dir, "report.qmd")
  file.copy(template_path, report_qmd)

  # Set title/subtitle in the copied qmd (inline R in YAML not supported in Quarto 1.8+)
  qmd_content <- readLines(report_qmd, encoding = "UTF-8")
  report_title <- get_i18n(language)$t("rapport_titre")
  report_subtitle <- get_i18n(language)$t("rapport_sous_titre")
  qmd_content <- gsub('^title: "Diagnostic Forestier Nemeton"$',
                       sprintf('title: "%s"', report_title), qmd_content)
  qmd_content <- gsub('^subtitle: "Rapport de synthese"$',
                       sprintf('subtitle: "%s"', report_subtitle), qmd_content)
  report_lang <- if (language == "fr") "fr" else "en"
  qmd_content <- gsub('^lang: en$', sprintf('lang: %s', report_lang), qmd_content)
  writeLines(qmd_content, report_qmd, useBytes = TRUE)

  # Create directory for family maps
  family_maps_dir <- file.path(temp_dir, "family_maps")
  dir.create(family_maps_dir, recursive = TRUE)

  # Generate family map images
  generate_family_maps(family_scores, family_maps_dir, language)

  # Prepare data for the report
  report_data <- prepare_report_data(project, family_scores, language,
                                     synthesis_comments, family_comments,
                                     regen_units = regen_units)

  # Save data as RDS for the template to load
  report_data$hauteur <- chm_report_note(project$metadata, language)
  data_file <- file.path(temp_dir, "report_data.rds")
  saveRDS(report_data, data_file)

  # Generate radar plot as static image
  radar_file <- file.path(temp_dir, "radar_plot.png")
  generate_radar_image(family_scores, radar_file, language,
                       ndp_level = report_data$ndp_level)

  # Handle cover image: copy to temp_dir so relative path works
  cover_image_param <- ""
  if (!is.null(cover_image) && file.exists(cover_image)) {
    ext <- tolower(tools::file_ext(cover_image))
    cover_dest <- file.path(temp_dir, paste0("cover_image.", ext))
    file.copy(cover_image, cover_dest, overwrite = TRUE)
    cover_image_param <- cover_dest
  }

  # Render with Quarto
  # Normalize all paths to forward slashes for LaTeX compatibility on Windows
  tryCatch({
    quarto::quarto_render(
      input = report_qmd,
      output_format = "pdf",
      execute_params = list(
        data_file = normalizePath(data_file, winslash = "/", mustWork = FALSE),
        radar_file = normalizePath(radar_file, winslash = "/", mustWork = FALSE),
        family_maps_dir = normalizePath(family_maps_dir, winslash = "/", mustWork = FALSE),
        language = language,
        cover_image = if (nzchar(cover_image_param)) {
          normalizePath(cover_image_param, winslash = "/", mustWork = FALSE)
        } else ""
      ),
      quiet = FALSE
    )

    # Find and copy output file
    pdf_output <- sub("\\.qmd$", ".pdf", report_qmd)
    if (file.exists(pdf_output)) {
      file.copy(pdf_output, output_file, overwrite = TRUE)
      return(output_file)
    } else {
      stop("PDF file was not generated")
    }
  }, error = function(e) {
    cli::cli_alert_warning("Quarto render error: {conditionMessage(e)}")
    NULL
  })
}


#' Prepare report data structure
#'
#' @description
#' Prepares all data needed for the report template.
#'
#' @param project List. Project object.
#' @param family_scores sf. Family scores.
#' @param language Character. Language code.
#' @param synthesis_comments Character. Optional synthesis comments.
#' @param family_comments Named list. Optional comments per family.
#'
#' @return List with all report data.
#' @noRd
prepare_report_data <- function(project, family_scores, language,
                                synthesis_comments = NULL,
                                family_comments = NULL,
                                regen_units = NULL) {
  i18n <- get_i18n(language)

  # Drop geometry for data processing
  scores_df <- if (inherits(family_scores, "sf")) {
    sf::st_drop_geometry(family_scores)
  } else {
    family_scores
  }

  # Get family columns
  family_cols <- grep("^famille_[a-z]", names(scores_df), value = TRUE)

  # Calculate family statistics. La moyenne est celle du coeur, ponderee par
  # la surface des UGF : la meme que l'onglet Synthese.
  moyennes <- project_family_means(family_scores)
  family_stats <- lapply(family_cols, function(col) {
    code <- get_famille_code(col)
    fam <- INDICATOR_FAMILIES[[code]]
    vals <- scores_df[[col]]

    list(
      code = code,
      name = if (language == "fr") fam$name_fr else fam$name_en,
      mean = round(if (col %in% names(moyennes)) unname(moyennes[[col]])
                   else mean(vals, na.rm = TRUE), 1),
      min = round(min(vals, na.rm = TRUE), 1),
      max = round(max(vals, na.rm = TRUE), 1),
      sd = round(sd(vals, na.rm = TRUE), 1),
      color = fam$color,
      icon = fam$icon
    )
  })
  names(family_stats) <- vapply(family_cols, get_famille_code, character(1))

  # Build family descriptions from INDICATOR_FAMILIES
  family_descriptions <- lapply(names(INDICATOR_FAMILIES), function(code) {
    fam <- INDICATOR_FAMILIES[[code]]
    indicators <- fam$indicators
    indicator_names <- vapply(indicators, function(ind) {
      labels <- fam$indicator_labels[[ind]]
      if (language == "fr") labels$fr else labels$en
    }, character(1))

    if (language == "fr") {
      sprintf("Cette famille regroupe %d indicateurs : %s.",
              length(indicators), paste(indicator_names, collapse = ", "))
    } else {
      sprintf("This family includes %d indicators: %s.",
              length(indicators), paste(indicator_names, collapse = ", "))
    }
  })
  names(family_descriptions) <- names(INDICATOR_FAMILIES)

  # Calculate indicator statistics for each family
  indicator_stats <- lapply(names(INDICATOR_FAMILIES), function(code) {
    fam <- INDICATOR_FAMILIES[[code]]
    # Find indicator columns in data
    ind_data <- data.frame(
      Indicateur = character(),
      Moyenne = numeric(),
      Min = numeric(),
      Max = numeric(),
      stringsAsFactors = FALSE
    )

    for (i in seq_along(fam$indicators)) {
      ind_code <- fam$indicators[i]
      col_name <- fam$column_names[i]

      if (col_name %in% names(scores_df)) {
        vals <- scores_df[[col_name]]
        labels <- fam$indicator_labels[[ind_code]]
        label <- if (language == "fr") labels$fr else labels$en

        ind_data <- rbind(ind_data, data.frame(
          Indicateur = paste0(ind_code, " - ", label),
          Moyenne = round(mean(vals, na.rm = TRUE), 1),
          Min = round(min(vals, na.rm = TRUE), 1),
          Max = round(max(vals, na.rm = TRUE), 1),
          stringsAsFactors = FALSE
        ))
      }
    }

    # Rename columns for language
    if (language == "en") {
      names(ind_data) <- c("Indicator", "Mean", "Min", "Max")
    }

    ind_data
  })
  names(indicator_stats) <- names(INDICATOR_FAMILIES)

  # Metadata
  meta <- project$metadata
  # family_scores is now a UGF-level sf (one row per Unite de Gestion
  # Forestiere); parcel count is the number of cadastral parcels.
  has_ugs <- has_ug_data(project)
  n_ugs <- nrow(family_scores)
  n_parcels <- if (!is.null(project$parcels)) nrow(project$parcels) else n_ugs

  # Ensure family_comments is a named list with all family codes
  if (is.null(family_comments)) {
    family_comments <- stats::setNames(
      rep("", length(INDICATOR_FAMILIES)),
      names(INDICATOR_FAMILIES)
    )
  }

  # Build family colors mapping for template
  family_colors <- vapply(names(INDICATOR_FAMILIES), function(code) {
    INDICATOR_FAMILIES[[code]]$color
  }, character(1))

  # Build per-UGF score data for detailed tables. Prefer the UGF label
  # (assigned by the user - e.g. "TSF-Sud", "Parc 22a") over a
  # truncated ID. Kept under the `parcel_scores` list name for
  # backwards-compat with the existing Quarto template.
  parcel_scores <- list()
  row_labels <- if ("label" %in% names(scores_df)) {
    as.character(scores_df[["label"]])
  } else if ("ug_id" %in% names(scores_df)) {
    ug_ids <- as.character(scores_df[["ug_id"]])
    substr(ug_ids, pmax(1, nchar(ug_ids) - 5), nchar(ug_ids))
  } else if ("id" %in% names(scores_df)) {
    pids <- as.character(scores_df[["id"]])
    substr(pids, pmax(1, nchar(pids) - 5), nchar(pids))
  } else {
    as.character(seq_len(nrow(scores_df)))
  }
  for (code in names(INDICATOR_FAMILIES)) {
    fam_col <- get_famille_col(code)
    if (fam_col %in% names(scores_df)) {
      parcel_scores[[code]] <- data.frame(
        id = row_labels,
        score = round(scores_df[[fam_col]], 1),
        stringsAsFactors = FALSE
      )
    }
  }

  # Calculer les donnees NDP
  # Depuis nemeton v0.16.0, detect_ndp() retourne un ndp_result ; on extrait
  # le niveau entier pour compatibilite avec get_ndp_level/compute_general_index.
  ndp_level <- as.integer(nemeton::detect_ndp(family_scores))
  ndp_info <- nemeton::get_ndp_level(ndp_level)
  ndp_result <- nemeton::compute_general_index(
    vapply(family_stats, `[[`, numeric(1), "mean"),
    ndp = ndp_level
  )

  # Build UG composition table (for cadastral annex)
  ug_composition <- NULL
  if (has_ugs) {
    ug_composition <- tryCatch({
      ugs_df <- project$ugs
      lapply(seq_len(nrow(ugs_df)), function(i) {
        uid <- ugs_df$ug_id[i]
        refs <- ug_cadastral_refs(project, uid)
        list(
          label = ugs_df$label[i],
          groupe = ugs_df$groupe[i],
          surface_ha = round(ug_surface(project, uid) / 10000, 2),
          cadastral_refs = if (nrow(refs) > 0) {
            paste(refs$geo_parcelle, collapse = ", ")
          } else {
            ""
          },
          refs_detail = refs
        )
      })
    }, error = function(e) NULL)
  }

  list(
    # Metadata
    project_name = meta$name,
    project_description = meta$description,
    project_owner = meta$owner,
    created_at = meta$created_at,
    n_parcels = n_parcels,
    n_ugs = n_ugs,
    has_ugs = has_ugs,

    # Scores
    global_score = ndp_result$score,
    family_stats = family_stats,
    family_colors = family_colors,
    parcel_scores = parcel_scores,

    # NDP
    ndp_level = ndp_level,
    ndp_name = ndp_info$name,
    ndp_confidence = ndp_info$confidence,
    ndp_weight = ndp_info$fibonacci,

    # Family details for extended report
    family_descriptions = family_descriptions,
    indicator_stats = indicator_stats,

    # UG data
    ug_composition = ug_composition,

    # Comments (markdown)
    synthesis_comments = synthesis_comments,
    family_comments = family_comments,

    # reGeneration section (spec 027 L6) - NULL when no run is available
    regeneration = .build_regeneration_report_block(regen_units, i18n, language),

    # P4 section (spec 072) - NULL without a declared vocation
    p4 = tryCatch(
      .build_p4_report_block(p4_calculer(project, family_scores), i18n, language),
      error = function(e) NULL),

    # Language
    language = language,

    # Translations
    labels = list(
      title = get_i18n(language)$t("rapport_titre"),
      subtitle = get_i18n(language)$t("rapport_sous_titre"),
      project_info = i18n$t("project_info"),
      project_name = get_i18n(language)$t("rapport_nom_projet"),
      owner = get_i18n(language)$t("rapport_proprietaire"),
      global_score_label = i18n$t("global_score"),
      parcels = if (n_parcels > 1) i18n$t("parcels") else i18n$t("parcel"),
      created_at = i18n$t("created_at"),
      family_scores = get_i18n(language)$t("rapport_scores_famille"),
      radar_title = i18n$t("radar_title"),
      comments_title = i18n$t("comments_title"),
      generated_by = get_i18n(language)$t("rapport_genere_par"),
      ndp_label = get_i18n(language)$t("rapport_niveau_precision"),
      ndp_confidence_label = get_i18n(language)$t("rapport_confiance"),
      ug_section_title = get_i18n(language)$t("rapport_unites_gestion"),
      ug_composition_title = get_i18n(language)$t("rapport_composition_cadastre")
    )
  )
}


#' Generate radar plot as PNG image
#'
#' @param family_scores sf. Family scores data.
#' @param output_file Character. Path to output PNG file.
#' @param language Character. Language code.
#'
#' @return Invisible NULL.
#' @noRd
generate_radar_image <- function(family_scores, output_file, language,
                                 ndp_level = 0L) {
  grDevices::png(output_file, width = 1600, height = 1600, res = 150)
  on.exit(grDevices::dev.off(), add = TRUE)

  i18n <- get_i18n(language)

  # Construire le sous-titre NDP
  ndp_level <- as.integer(ndp_level %||% 0L)
  ndp_info <- nemeton::get_ndp_level(ndp_level)
  confidence_pct <- round(ndp_info$confidence * 100, 1)
  ndp_subtitle <- sprintf("NDP %d \u2013 %s | Confiance \u03c6 : %s%%",
                           ndp_level, ndp_info$name, confidence_pct)

  tryCatch({
    # 1. Aggregate to single row
    df <- if (inherits(family_scores, "sf")) sf::st_drop_geometry(family_scores) else family_scores
    fam_cols <- grep("^famille_[a-z]", names(df), value = TRUE)
    family_means <- as.data.frame(as.list(project_family_means(family_scores)))

    # 2. Reorder to match nemeton_radar axis order
    radar_axis_order <- c("F", "A", "W", "B", "N", "C", "E", "P", "S", "R", "T", "L")
    ordered_cols <- vapply(radar_axis_order, get_famille_col, character(1))
    ordered_cols <- intersect(ordered_cols, names(family_means))
    family_means <- family_means[, ordered_cols, drop = FALSE]

    # 3. Wrap as sf
    family_means_sf <- sf::st_as_sf(
      family_means,
      geometry = sf::st_sfc(sf::st_point(c(0, 0)), crs = 4326)
    )

    p <- nemeton_radar(family_means_sf, mode = "family", normalize = FALSE,
                       title = i18n$t("radar_title"))
    p <- p + ggplot2::labs(subtitle = ndp_subtitle) +
      ggplot2::theme(
        plot.subtitle = ggplot2::element_text(
          hjust = 0.5, size = 11, color = "gray40",
          margin = ggplot2::margin(b = 10)
        )
      )
    print(p)
  }, error = function(e) {
    # Fallback: empty plot with message
    plot.new()
    text(0.5, 0.5, "Radar plot unavailable", cex = 1.5)
  })

  invisible(NULL)
}


#' Generate family map images
#'
#' @description
#' Generates a map image for each indicator family showing
#' the spatial distribution of scores.
#'
#' @param family_scores sf. Family scores with geometry.
#' @param output_dir Character. Directory to save map images.
#' @param language Character. Language code.
#'
#' @return Invisible NULL.
#' @noRd
generate_family_maps <- function(family_scores, output_dir, language) {
  if (!inherits(family_scores, "sf")) {
    return(invisible(NULL))
  }

  # Get family columns present in data
  family_cols <- grep("^famille_[a-z]", names(family_scores), value = TRUE)

  has_maptiles <- requireNamespace("maptiles", quietly = TRUE)

  # Pre-download OSM tiles once (shared across all family maps)
  tiles <- NULL
  data_proj <- NULL
  if (has_maptiles) {
    tryCatch({
      data_wgs84 <- sf::st_transform(family_scores, 4326)
      bbox <- sf::st_bbox(data_wgs84)
      extent_size <- max(bbox["xmax"] - bbox["xmin"], bbox["ymax"] - bbox["ymin"])
      auto_zoom <- min(17, max(13, round(17 - log2(extent_size * 100))))
      tiles <- maptiles::get_tiles(data_wgs84, provider = "OpenTopoMap",
                                   zoom = auto_zoom, crop = TRUE, cachedir = tempdir())
      data_proj <- sf::st_transform(family_scores, sf::st_crs(tiles))
    }, error = function(e) {
      cli::cli_warn("Failed to download OSM tiles: {conditionMessage(e)}")
    })
  }

  for (col in family_cols) {
    code <- get_famille_code(col)
    fam <- INDICATOR_FAMILIES[[code]]

    if (is.null(fam)) next

    # Filename must match what inst/quarto/report_template.qmd looks
    # for: family_<CODE>_map.png (e.g. family_C_map.png). Do not use
    # get_famille_col() - that returns "famille_carbone" which the
    # template does not search for.
    output_file <- file.path(output_dir, paste0("family_", code, "_map.png"))

    tryCatch({
      grDevices::png(output_file, width = 800, height = 600, res = 150)

      # Get family info
      family_name <- if (language == "fr") fam$name_fr else fam$name_en
      family_color <- fam$color
      map_title <- paste0(family_name, " (", code, ")")

      # Create color palette from white to family color
      vals <- family_scores[[col]]
      if (all(is.na(vals))) {
        plot.new()
        graphics::text(0.5, 0.5,
                       get_i18n(language)$t("rapport_donnees_absentes"),
                       cex = 1.2)
        grDevices::dev.off()
        next
      }

      n_breaks <- 5
      breaks <- seq(0, 100, length.out = n_breaks + 1)
      legend_labels <- paste0(utils::head(breaks, -1), "-", utils::tail(breaks, -1))

      if (!is.null(tiles)) {
        # OSM background map
        graphics::par(mar = c(4, 4, 3, 2))
        maptiles::plot_tiles(tiles)

        colors_transparent <- grDevices::colorRampPalette(c(
          grDevices::adjustcolor("#f0f0f0", alpha.f = 0.75),
          grDevices::adjustcolor(family_color, alpha.f = 0.85)
        ))(n_breaks)

        val_class <- cut(vals, breaks = breaks, include.lowest = TRUE, labels = FALSE)
        fill_colors <- colors_transparent[val_class]
        fill_colors[is.na(fill_colors)] <- grDevices::adjustcolor("#cccccc", alpha.f = 0.7)

        plot(sf::st_geometry(data_proj), col = fill_colors, border = "gray20",
             lwd = 1.2, add = TRUE)

        add_parcel_labels(data_proj)
        graphics::title(main = map_title, cex.main = 1.2, font.main = 2)

        # Legend
        colors_opaque <- grDevices::colorRampPalette(c("#f0f0f0", family_color))(n_breaks)
        old_par <- graphics::par(no.readonly = TRUE)
        graphics::par(fig = c(0, 0.25, 0, 0.35), new = TRUE, mar = c(0, 0, 0, 0))
        plot.new()
        graphics::legend("center",
                         legend = legend_labels,
                         fill = colors_opaque,
                         title = "Score",
                         cex = 0.8,
                         bty = "o",
                         bg = "white",
                         box.col = "gray40")
        graphics::par(fig = old_par$fig, new = FALSE, mar = old_par$mar)

        graphics::mtext("(c) OpenTopoMap", side = 1, line = 2, adj = 1, cex = 0.5, col = "gray50")
        graphics::par(mar = c(5.1, 4.1, 4.1, 2.1))
      } else {
        # Fallback: simple sf plot
        colors <- grDevices::colorRampPalette(c("#f0f0f0", family_color))(n_breaks)
        val_class <- cut(vals, breaks = breaks, include.lowest = TRUE, labels = FALSE)
        fill_colors <- colors[val_class]
        fill_colors[is.na(fill_colors)] <- "#cccccc"

        plot(sf::st_geometry(family_scores),
             col = fill_colors,
             border = "gray40",
             lwd = 0.5,
             main = map_title)

        graphics::legend("bottomright",
                         legend = legend_labels,
                         fill = colors,
                         title = "Score",
                         cex = 0.7,
                         bty = "n")
      }

      grDevices::dev.off()

    }, error = function(e) {
      tryCatch(grDevices::dev.off(), error = function(e2) NULL)
      cli::cli_warn("Failed to generate map for family {code}: {conditionMessage(e)}")
    })
  }

  invisible(NULL)
}


#' Export project data to GeoPackage
#'
#' @description
#' Exports the project data with all indicators and family scores
#' to a GeoPackage file.
#'
#' @param family_scores sf. Family scores with geometry.
#' @param output_file Character. Path to output .gpkg file.
#' @param layer_name Character. Layer name in GeoPackage.
#'
#' @return Character. Path to created file.
#'
#' @noRd
export_geopackage <- function(family_scores, output_file, layer_name = "nemeton_results") {
  if (!inherits(family_scores, "sf")) {
    stop("family_scores must be an sf object", call. = FALSE)
  }

  sf::st_write(
    family_scores,
    output_file,
    layer = layer_name,
    driver = "GPKG",
    delete_dsn = TRUE,
    quiet = TRUE
  )

  output_file
}


#' Export a reGeneration result to GeoPackage (spec 027 L6)
#'
#' @description
#' Writes the per-UGF climate-vulnerability result to a GeoPackage, keeping the
#' spec 027 sect.7 column contract (whichever columns are present) plus any UG
#' identifier. No business logic - a plain spatial export of `run_regeneration`
#' output.
#'
#' @param regen_units sf. Enriched UGF from `run_regeneration()`.
#' @param output_file Character. Path to the output `.gpkg`.
#' @param layer_name Character. Layer name (default `"regeneration"`).
#'
#' @return Character. Path to the created file.
#' @noRd
export_regeneration_geopackage <- function(regen_units, output_file,
                                           layer_name = "regeneration") {
  if (!inherits(regen_units, "sf")) {
    stop("regen_units must be an sf object", call. = FALSE)
  }
  id_cols <- intersect(c("ug_id", "id", "code_insee"), names(regen_units))
  keep <- unique(c(id_cols, intersect(REGEN_OUTPUT_COLUMNS, names(regen_units))))
  out <- if (length(keep)) regen_units[, keep] else regen_units
  sf::st_write(out, output_file, layer = layer_name, driver = "GPKG",
               delete_dsn = TRUE, quiet = TRUE)
  output_file
}


#' Build the reGeneration summary table for the Quarto report (spec 027 L6)
#'
#' @description
#' Prepares the data behind the PDF report's "reGeneration" section: the most
#' sensitive UGF ranked by \code{rang_sensibilite} (fallback: descending
#' priority index), with the key spec 027 sect.7 fields. Returns a plain data.frame
#' ready for \code{knitr::kable()} in the `.qmd` - no rendering here, so it is
#' testable without Quarto. Returns \code{NULL} when there is nothing to report.
#'
#' @param regen_units sf/data.frame. Output of \code{run_regeneration()}.
#' @param top_n Integer. Maximum rows to keep (default 10).
#'
#' @return A data.frame, or NULL.
#' @noRd
regeneration_report_summary <- function(regen_units, top_n = 10L) {
  if (is.null(regen_units) || nrow(regen_units) == 0L) return(NULL)
  df <- if (inherits(regen_units, "sf")) sf::st_drop_geometry(regen_units) else as.data.frame(regen_units)

  cols <- intersect(c("ug_id", "rang_sensibilite", "indice_priorite_regen",
    "sensibilite", "njstress", "rew_min", "d_tmax", "couverture_pct"), names(df))
  if (length(cols) == 0L) return(NULL)
  df <- df[, cols, drop = FALSE]

  if ("rang_sensibilite" %in% cols) {
    df <- df[order(df$rang_sensibilite, na.last = TRUE), , drop = FALSE]
  } else if ("indice_priorite_regen" %in% cols) {
    df <- df[order(-df$indice_priorite_regen, na.last = TRUE), , drop = FALSE]
  }
  utils::head(df, top_n)
}


#' Build the reGeneration block for the PDF report data (spec 027 L6)
#'
#' @description
#' Turns the reGeneration run into a ready-to-render block for the Quarto
#' template: a title, a short intro and a data.frame with translated headers
#' (numbers rounded). Returns \code{NULL} when no run is available, so the
#' template section is simply skipped.
#'
#' @param regen_units sf/data.frame or NULL.
#' @param i18n An i18n object from \code{get_i18n()}.
#' @param language Character.
#' @return A list(title, intro, table) or NULL.
#' @noRd
.build_regeneration_report_block <- function(regen_units, i18n, language) {
  summ <- regeneration_report_summary(regen_units)
  if (is.null(summ) || nrow(summ) == 0L) return(NULL)

  # Round numeric columns for a clean table.
  num <- vapply(summ, is.numeric, logical(1))
  summ[num] <- lapply(summ[num], function(x) round(x, 2))

  hdr <- c(
    ug_id                 = get_i18n(language)$t("rapport_ug"),
    rang_sensibilite      = i18n$t("regen_col_rang"),
    indice_priorite_regen = i18n$t("regen_col_indice"),
    sensibilite           = i18n$t("regen_col_sensibilite"),
    njstress              = i18n$t("regen_col_njstress"),
    rew_min               = i18n$t("regen_col_rew_min"),
    d_tmax                = i18n$t("regen_col_dtmax"),
    couverture_pct        = i18n$t("regen_col_couverture")
  )
  nm <- names(summ)
  names(summ) <- ifelse(nm %in% names(hdr), hdr[nm], nm)

  list(
    title = i18n$t("regen_report_section"),
    intro = i18n$t("regen_report_intro"),
    table = summ
  )
}


#' Clean text for PDF output
#'
#' @description
#' Cleans text by replacing problematic Unicode characters with ASCII equivalents.
#' Does NOT strip markdown formatting - use render_markdown_text for that.
#'
#' @param text Character. Text to clean.
#' @return Character. Cleaned text.
#' @noRd
clean_text_for_pdf <- function(text) {
  if (is.null(text) || !nchar(text)) return(text)

  # Replace curly quotes with straight quotes
  text <- gsub("\u2018", "'", text)  # Left single quote
  text <- gsub("\u2019", "'", text)  # Right single quote (apostrophe)
  text <- gsub("\u201C", "\"", text) # Left double quote
  text <- gsub("\u201D", "\"", text) # Right double quote

  # Replace dashes
  text <- gsub("\u2013", "-", text)  # En dash
  text <- gsub("\u2014", "-", text)  # Em dash

  # Replace other common Unicode
  text <- gsub("\u2026", "...", text) # Ellipsis
  text <- gsub("\u00A0", " ", text)   # Non-breaking space

  text
}


#' Render markdown text in base R graphics
#'
#' @description
#' Renders text with markdown formatting in base R graphics.
#' Supports: bold (**), italic (*), strikethrough (~~), inline code (`),
#' bullet lists (-), numbered lists (1.), blockquotes (>), headers (#).
#'
#' @param text Character. Text with markdown formatting.
#' @param x Numeric. X position.
#' @param y Numeric. Starting Y position.
#' @param cex Numeric. Character expansion.
#' @param col Character. Text color.
#' @param adj Numeric. Text adjustment (0 = left, 0.5 = center, 1 = right).
#' @param line_height Numeric. Line height multiplier.
#' @param width Integer. Maximum characters per line for wrapping.
#'
#' @return Numeric. Final Y position after rendering.
#' @noRd
render_markdown_text <- function(text, x, y, cex = 0.7, col = "black",
                                  adj = 0, line_height = 0.025, width = 95) {
  if (is.null(text) || !nchar(text)) return(y)

  # Clean Unicode
  text <- clean_text_for_pdf(text)

  # Clean HTML tags that LLMs sometimes generate
  text <- gsub("<br\\s*/?>", "\n", text, ignore.case = TRUE)
  text <- gsub("-->", " ", text)

  # Pre-process: add space after closing bold/italic markers if followed by non-space
  # This fixes text like "**bold**text" -> "**bold** text"
  # Also handles "**bold**:text" -> "**bold**: text" and "**bold:text" stays as-is
  text <- gsub("\\*\\*([^*]+)\\*\\*([^[:space:]])", "**\\1** \\2", text)
  text <- gsub("(?<!\\*)\\*([^*]+)\\*([^*[:space:]])", "*\\1* \\2", text, perl = TRUE)

  # Split into lines first
  lines <- strsplit(text, "\n")[[1]]

  i <- 1
  while (i <= length(lines)) {
    if (y < 0.05) {
      plot.new()
      y <- 0.92
    }

    line <- lines[i]

    # Skip empty lines (paragraph break)
    if (!nchar(trimws(line))) {
      y <- y - line_height * 0.5
      i <- i + 1
      next
    }

    # Check for markdown headers (# ## ###)
    if (grepl("^#{1,3}\\s*", line) && grepl("^#{1,3}[^#]", line)) {
      level <- nchar(gsub("^(#{1,3}).*", "\\1", line))
      header_text <- gsub("^#{1,3}\\s*", "", line)
      header_text <- strip_markdown_for_display(header_text)
      header_cex <- cex * (1.3 - level * 0.1)
      graphics::text(x, y, header_text, cex = header_cex, col = col, adj = adj, font = 2)
      y <- y - line_height * 1.5
      i <- i + 1
      next
    }

    # Check for markdown table (lines starting with |)
    if (grepl("^\\|", line)) {
      # Collect all consecutive table lines
      table_lines <- character(0)
      while (i <= length(lines) && grepl("^\\|", lines[i])) {
        table_lines <- c(table_lines, lines[i])
        i <- i + 1
      }

      # Filter out separator lines (|---|---|, | :--- | ---: |, etc.)
      is_separator <- grepl("^\\|[\\s:|-]+\\|\\s*$", table_lines, perl = TRUE)
      data_lines <- table_lines[!is_separator]

      if (length(data_lines) > 0) {
        # Parse cells from each line
        parse_row <- function(row_line) {
          # Clean HTML tags: <br>, <br/>, <br />, and --> arrows
          row_line <- gsub("<br\\s*/?>", " ", row_line, ignore.case = TRUE)
          row_line <- gsub("-->", " ", row_line)
          row_line <- gsub("->", " ", row_line)
          cells <- strsplit(row_line, "\\|")[[1]]
          cells <- trimws(cells)
          # Remove empty first/last elements from leading/trailing |
          cells <- cells[nzchar(cells)]
          cells
        }

        header_cells <- parse_row(data_lines[1])
        n_cols <- length(header_cells)

        if (n_cols > 0) {
          # Calculate column layout using actual rendered text widths
          table_width <- 0.90  # available width
          col_gap <- 0.02      # gap between columns
          all_cells <- lapply(data_lines, parse_row)

          # Compute minimum width per column = widest single word (bold)
          # This ensures no word is forced to overflow its column
          min_widths <- rep(0, n_cols)
          for (row_cells in all_cells) {
            for (ci in seq_along(row_cells)) {
              if (ci <= n_cols) {
                cell_text <- strip_markdown_for_display(row_cells[ci])
                words <- strsplit(cell_text, "\\s+")[[1]]
                for (w in words) {
                  ww <- graphics::strwidth(w, cex = cex, font = 2)
                  min_widths[ci] <- max(min_widths[ci], ww)
                }
              }
            }
          }
          # Add small padding to minimum widths
          min_widths <- min_widths + 0.005

          # Available width after gaps
          total_gaps <- col_gap * (n_cols - 1)
          usable_width <- table_width - total_gaps

          # Start with minimum widths, distribute remaining space proportionally
          # based on average content length (character count)
          col_widths <- min_widths
          remaining <- usable_width - sum(min_widths)
          if (remaining > 0) {
            # Weight by average character count per column
            avg_chars <- rep(1, n_cols)
            for (row_cells in all_cells) {
              for (ci in seq_along(row_cells)) {
                if (ci <= n_cols) {
                  avg_chars[ci] <- max(avg_chars[ci], nchar(row_cells[ci]))
                }
              }
            }
            extra <- avg_chars / sum(avg_chars) * remaining
            col_widths <- col_widths + extra
          } else if (remaining < 0) {
            # Proportional shrink but keep minimum viable
            col_widths <- min_widths / sum(min_widths) * usable_width
          }
          col_widths <- pmax(col_widths, 0.05)

          col_starts <- numeric(n_cols)
          col_starts[1] <- x
          if (n_cols > 1) {
            for (ci in 2:n_cols) {
              col_starts[ci] <- col_starts[ci - 1] + col_widths[ci - 1] + col_gap
            }
          }

          # Helper: find wrap width (chars) that fits column using strwidth
          find_wrap_width <- function(col_idx) {
            target_w <- col_widths[col_idx]
            # Binary search for the right character count
            lo <- 4L
            hi <- 120L
            best <- lo
            # Gather all cell texts for this column
            texts <- character(0)
            for (row_cells in all_cells) {
              if (col_idx <= length(row_cells)) {
                texts <- c(texts, strip_markdown_for_display(row_cells[col_idx]))
              }
            }
            while (lo <= hi) {
              mid <- (lo + hi) %/% 2L
              ok <- TRUE
              for (txt in texts) {
                wrapped <- strwrap(txt, width = mid)
                for (wl in wrapped) {
                  if (graphics::strwidth(wl, cex = cex, font = 2) > target_w) {
                    ok <- FALSE
                    break
                  }
                }
                if (!ok) break
              }
              if (ok) {
                best <- mid
                lo <- mid + 1L
              } else {
                hi <- mid - 1L
              }
            }
            best
          }
          col_wrap <- vapply(seq_len(n_cols), find_wrap_width, integer(1))

          # Helper: render table header row with underline, returns new y
          table_end <- col_starts[n_cols] + col_widths[n_cols]
          render_table_header <- function(y) {
            wrapped_cells <- vector("list", n_cols)
            max_lines <- 1L
            for (ci in seq_len(n_cols)) {
              cell_text <- if (ci <= length(header_cells)) {
                strip_markdown_for_display(header_cells[ci])
              } else ""
              wrapped <- strwrap(cell_text, width = col_wrap[ci])
              if (length(wrapped) == 0) wrapped <- ""
              wrapped_cells[[ci]] <- wrapped
              max_lines <- max(max_lines, length(wrapped))
            }
            for (li in seq_len(max_lines)) {
              for (ci in seq_len(n_cols)) {
                txt <- if (li <= length(wrapped_cells[[ci]])) wrapped_cells[[ci]][li] else ""
                graphics::text(col_starts[ci], y, txt,
                               cex = cex, col = col, adj = c(0, 0.5), font = 2)
              }
              y <- y - line_height
            }
            # Draw line under header
            y <- y + line_height * 0.4
            graphics::segments(x, y, table_end, y, col = "gray60", lwd = 0.5)
            y <- y - line_height * 0.4
            y
          }

          # Helper: render a body table row, returns new y
          # Repeats header if a page break occurs
          render_table_row <- function(cells, y) {
            # Wrap each cell and find max lines needed
            wrapped_cells <- vector("list", n_cols)
            max_lines <- 1L
            for (ci in seq_len(n_cols)) {
              cell_text <- if (ci <= length(cells)) {
                strip_markdown_for_display(cells[ci])
              } else ""
              wrapped <- strwrap(cell_text, width = col_wrap[ci])
              if (length(wrapped) == 0) wrapped <- ""
              wrapped_cells[[ci]] <- wrapped
              max_lines <- max(max_lines, length(wrapped))
            }
            # Render line by line
            for (li in seq_len(max_lines)) {
              if (y < 0.05) {
                plot.new()
                y <- 0.92
                # Repeat header on new page
                y <- render_table_header(y)
              }
              for (ci in seq_len(n_cols)) {
                txt <- if (li <= length(wrapped_cells[[ci]])) wrapped_cells[[ci]][li] else ""
                graphics::text(col_starts[ci], y, txt,
                               cex = cex, col = col, adj = c(0, 0.5), font = 1)
              }
              y <- y - line_height
            }
            y
          }

          # Render header row (bold)
          if (y < 0.05) {
            plot.new()
            y <- 0.92
          }
          y <- render_table_header(y)

          # Render body rows
          if (length(data_lines) > 1) {
            for (row_line in data_lines[-1]) {
              row_cells <- parse_row(row_line)
              y <- render_table_row(row_cells, y)
            }
          }

          y <- y - line_height * 0.5  # spacing after table
        }
      }
      next
    }

    # Check for blockquote (>)
    if (grepl("^>\\s*", line)) {
      quote_text <- gsub("^>\\s*", "", line)
      quote_text <- strip_markdown_for_display(quote_text)
      # Draw quote bar
      graphics::segments(x - 0.01, y + line_height * 0.3, x - 0.01, y - line_height * 0.3,
                         col = "gray60", lwd = 2)
      wrapped <- strwrap(quote_text, width = width - 5)
      for (wline in wrapped) {
        if (y < 0.05) {
          plot.new()
          y <- 0.92
        }
        graphics::text(x + 0.02, y, wline, cex = cex, col = "gray40", adj = adj, font = 3)
        y <- y - line_height
      }
      i <- i + 1
      next
    }

    # Check for bullet list (- or *)
    if (grepl("^[-*]\\s+", line)) {
      list_text <- gsub("^[-*]\\s+", "", line)
      # Strip markdown for wrapping calculation
      plain_text <- strip_markdown_for_display(list_text)
      wrapped <- strwrap(plain_text, width = width - 8)
      # Draw bullet on first line
      graphics::points(x + 0.01, y, pch = 16, cex = 0.3, col = col)
      # Render first line
      if (length(wrapped) > 0) {
        graphics::text(x + 0.03, y, wrapped[1], cex = cex, col = col, adj = c(0, 0.5))
        y <- y - line_height
      }
      # Render continuation lines (indented)
      if (length(wrapped) > 1) {
        for (wline in wrapped[-1]) {
          if (y < 0.05) {
            plot.new()
            y <- 0.92
          }
          graphics::text(x + 0.03, y, wline, cex = cex, col = col, adj = c(0, 0.5))
          y <- y - line_height
        }
      }
      i <- i + 1
      next
    }

    # Check for numbered list (1. 2. etc.)
    if (grepl("^[0-9]+\\.\\s+", line)) {
      num <- gsub("^([0-9]+)\\..*", "\\1", line)
      list_text <- gsub("^[0-9]+\\.\\s+", "", line)
      # Strip markdown for wrapping calculation
      plain_text <- strip_markdown_for_display(list_text)
      wrapped <- strwrap(plain_text, width = width - 8)
      # Draw number on first line
      graphics::text(x + 0.01, y, paste0(num, "."), cex = cex, col = col, adj = c(0, 0.5))
      # Render first line
      if (length(wrapped) > 0) {
        graphics::text(x + 0.04, y, wrapped[1], cex = cex, col = col, adj = c(0, 0.5))
        y <- y - line_height
      }
      # Render continuation lines (indented)
      if (length(wrapped) > 1) {
        for (wline in wrapped[-1]) {
          if (y < 0.05) {
            plot.new()
            y <- 0.92
          }
          graphics::text(x + 0.04, y, wline, cex = cex, col = col, adj = c(0, 0.5))
          y <- y - line_height
        }
      }
      i <- i + 1
      next
    }

    # Regular paragraph line - wrap and render with formatting
    wrapped <- strwrap(line, width = width)
    n_wrapped <- length(wrapped)
    for (wi in seq_along(wrapped)) {
      if (y < 0.05) {
        plot.new()
        y <- 0.92
      }
      wline <- wrapped[wi]
      # Justify all lines except the last line of the paragraph
      if (wi < n_wrapped) {
        wline <- justify_text_line(wline, width)
      }
      render_formatted_line(wline, x, y, cex, col, width)
      y <- y - line_height
    }

    i <- i + 1
  }

  return(y)
}


#' Strip markdown markers for plain display
#' @noRd
strip_markdown_for_display <- function(text) {
  # Remove formatting markers but keep text
  text <- gsub("\\*\\*([^*]+)\\*\\*", "\\1", text)  # Bold
text <- gsub("(?<!\\*)\\*([^*]+)\\*(?!\\*)", "\\1", text, perl = TRUE)  # Italic
  text <- gsub("~~([^~]+)~~", "\\1", text)  # Strikethrough
  text <- gsub("`([^`]+)`", "\\1", text)    # Inline code
  text <- gsub("\\[([^]]+)\\]\\([^)]+\\)", "\\1", text)  # Links
  text
}


#' Justify a text line by distributing extra spaces between words
#' @param line Character. The line to justify.
#' @param target_width Integer. Target character width.
#' @return Character. Justified line with extra spaces.
#' @noRd
justify_text_line <- function(line, target_width) {
  words <- strsplit(line, " ")[[1]]
  words <- words[nzchar(words)]
  if (length(words) <= 1) return(line)

  current_len <- sum(nchar(words)) + length(words) - 1
  deficit <- target_width - current_len
  if (deficit <= 0) return(line)

  # Distribute extra spaces evenly between word gaps
  n_gaps <- length(words) - 1
  base_extra <- deficit %/% n_gaps
  remainder <- deficit %% n_gaps

  parts <- character(0)
  for (gi in seq_len(n_gaps)) {
    extra <- base_extra + if (gi <= remainder) 1 else 0
    parts <- c(parts, words[gi], strrep(" ", 1 + extra))
  }
  parts <- c(parts, words[length(words)])
  paste0(parts, collapse = "")
}


#' Render a single line with inline markdown formatting
#' @noRd
render_formatted_line <- function(line, x, y, cex, col, width) {
  # Check if line has any formatting
  has_formatting <- grepl("\\*\\*|(?<!\\*)\\*(?!\\*)|~~|`|\\[.*\\]\\(.*\\)", line, perl = TRUE)

  if (!has_formatting) {
    graphics::text(x, y, line, cex = cex, col = col, adj = c(0, 0.5), font = 1)
    return(invisible(NULL))
  }

  # Parse and render segments with different formatting
  # This is a simplified parser - handles non-nested formatting
  current_x <- x
  remaining <- line

  while (nchar(remaining) > 0) {
    # Find the next formatting marker
    bold_pos <- regexpr("\\*\\*", remaining)
    italic_pos <- regexpr("(?<!\\*)\\*(?!\\*)", remaining, perl = TRUE)
    strike_pos <- regexpr("~~", remaining)
    code_pos <- regexpr("`", remaining)
    link_pos <- regexpr("\\[", remaining)

    positions <- c(
      bold = if (bold_pos > 0) bold_pos else Inf,
      italic = if (italic_pos > 0) italic_pos else Inf,
      strike = if (strike_pos > 0) strike_pos else Inf,
      code = if (code_pos > 0) code_pos else Inf,
      link = if (link_pos > 0) link_pos else Inf
    )

    min_pos <- min(positions)

    if (is.infinite(min_pos)) {
      # No more formatting, render rest as plain text
      graphics::text(current_x, y, remaining, cex = cex, col = col, adj = c(0, 0.5), font = 1)
      break
    }

    # Render text before the marker
    if (min_pos > 1) {
      before <- substr(remaining, 1, min_pos - 1)
      graphics::text(current_x, y, before, cex = cex, col = col, adj = c(0, 0.5), font = 1)
      current_x <- current_x + graphics::strwidth(before, cex = cex)
      remaining <- substr(remaining, min_pos, nchar(remaining))
    }

    # Process the formatting
    marker_type <- names(which.min(positions))

    if (marker_type == "bold" && grepl("^\\*\\*([^*]+)\\*\\*", remaining)) {
      content <- gsub("^\\*\\*([^*]+)\\*\\*.*", "\\1", remaining)
      graphics::text(current_x, y, content, cex = cex, col = col, adj = c(0, 0.5), font = 2)
      current_x <- current_x + graphics::strwidth(content, cex = cex, font = 2)
      remaining <- sub("^\\*\\*[^*]+\\*\\*", "", remaining)
      # Always add explicit space after bold if next char is not whitespace
      if (nchar(remaining) > 0 && !grepl("^[[:space:]]", remaining)) {
        graphics::text(current_x, y, " ", cex = cex, col = col, adj = c(0, 0.5), font = 1)
        current_x <- current_x + graphics::strwidth(" ", cex = cex)
      }

    } else if (marker_type == "italic" && grepl("^\\*([^*]+)\\*", remaining)) {
      content <- gsub("^\\*([^*]+)\\*.*", "\\1", remaining)
      graphics::text(current_x, y, content, cex = cex, col = col, adj = c(0, 0.5), font = 3)
      current_x <- current_x + graphics::strwidth(content, cex = cex, font = 3)
      remaining <- sub("^\\*[^*]+\\*", "", remaining)
      # Always add explicit space after italic if next char is not whitespace
      if (nchar(remaining) > 0 && !grepl("^[[:space:]]", remaining)) {
        graphics::text(current_x, y, " ", cex = cex, col = col, adj = c(0, 0.5), font = 1)
        current_x <- current_x + graphics::strwidth(" ", cex = cex)
      }

    } else if (marker_type == "strike" && grepl("^~~([^~]+)~~", remaining)) {
      content <- gsub("^~~([^~]+)~~.*", "\\1", remaining)
      # Draw text then strikethrough line
      graphics::text(current_x, y, content, cex = cex, col = "gray50", adj = c(0, 0.5), font = 1)
      content_width <- graphics::strwidth(content, cex = cex)
      graphics::segments(current_x, y, current_x + content_width, y, col = "gray50", lwd = 1)
      current_x <- current_x + content_width
      remaining <- sub("^~~[^~]+~~", "", remaining)

    } else if (marker_type == "code" && grepl("^`([^`]+)`", remaining)) {
      content <- gsub("^`([^`]+)`.*", "\\1", remaining)
      # Draw with monospace-like appearance (gray background simulation)
      graphics::text(current_x, y, content, cex = cex * 0.9, col = "#c7254e", adj = c(0, 0.5),
                     family = "mono")
      current_x <- current_x + graphics::strwidth(content, cex = cex * 0.9, family = "mono")
      remaining <- sub("^`[^`]+`", "", remaining)
      # Add explicit space after code if next char is not whitespace
      if (nchar(remaining) > 0 && !grepl("^[[:space:]]", remaining)) {
        graphics::text(current_x, y, " ", cex = cex, col = col, adj = c(0, 0.5), font = 1)
        current_x <- current_x + graphics::strwidth(" ", cex = cex)
      }

    } else if (marker_type == "link" && grepl("^\\[([^]]+)\\]\\(([^)]+)\\)", remaining)) {
      link_text <- gsub("^\\[([^]]+)\\]\\(([^)]+)\\).*", "\\1", remaining)
      # Render link text in blue, underlined
      graphics::text(current_x, y, link_text, cex = cex, col = "#0066cc", adj = c(0, 0.5), font = 1)
      link_width <- graphics::strwidth(link_text, cex = cex)
      # Draw underline with fixed offset
      underline_offset <- graphics::strheight("x", cex = cex) * 0.3
      graphics::segments(current_x, y - underline_offset, current_x + link_width,
                         y - underline_offset, col = "#0066cc", lwd = 0.5)
      current_x <- current_x + link_width
      remaining <- sub("^\\[[^]]+\\]\\([^)]+\\)", "", remaining)

    } else {
      # Marker found but pattern not matched, skip one character
      graphics::text(current_x, y, substr(remaining, 1, 1), cex = cex, col = col,
                     adj = c(0, 0.5), font = 1)
      current_x <- current_x + graphics::strwidth(substr(remaining, 1, 1), cex = cex)
      remaining <- substr(remaining, 2, nchar(remaining))
    }
  }

  invisible(NULL)
}


#' Generate indicator map with OSM background
#'
#' @description
#' Generates a map for a specific indicator column with OSM Topo background.
#' Uses maptiles package if available, otherwise falls back to simple sf plot.
#'
#' @param data sf. Spatial data with indicator values.
#' @param column Character. Column name for the indicator.
#' @param title Character. Map title.
#' @param color Character. Base color for the gradient.
#' @param output_file Character. Path to output PNG file (optional).
#'
#' @return Invisible NULL if output_file provided, otherwise ggplot object.
#' @noRd
generate_indicator_map <- function(data, column, title, color = "#228B22",
                                   output_file = NULL) {
  if (!inherits(data, "sf") || !column %in% names(data)) {
    return(invisible(NULL))
  }

  vals <- data[[column]]
  if (all(is.na(vals))) {
    return(invisible(NULL))
  }

  # Simple sf plot (base R graphics)
  if (!is.null(output_file)) {
    grDevices::png(output_file, width = 800, height = 600, res = 150)
    on.exit(grDevices::dev.off(), add = TRUE)
  }

  # Create color breaks
  n_breaks <- 5
  breaks <- seq(0, 100, length.out = n_breaks + 1)
  colors <- grDevices::colorRampPalette(c("#f0f0f0", color))(n_breaks)

  # Classify values
  val_class <- cut(vals, breaks = breaks, include.lowest = TRUE, labels = FALSE)
  fill_colors <- colors[val_class]
  fill_colors[is.na(fill_colors)] <- "#cccccc"

  # Plot
  plot(sf::st_geometry(data),
       col = fill_colors,
       border = "gray40",
       lwd = 0.5,
       main = title)

  # Add legend
  legend_labels <- paste0(utils::head(breaks, -1), "-", utils::tail(breaks, -1))
  graphics::legend("bottomright",
                   legend = legend_labels,
                   fill = colors,
                   title = "Score",
                   cex = 0.7,
                   bty = "n")

  invisible(NULL)
}


#' Draw parcel table for indicator
#'
#' @description
#' Draws a table showing indicator values per parcel.
#'
#' @param data sf. Data with indicator values.
#' @param column Character. Column name for the indicator.
#' @param parcel_id_col Character. Column name for parcel ID.
#' @param language Character. Language code.
#' @param indicator_title Character. Optional indicator title to display in header.
#'
#' @return Invisible NULL.
#' @noRd
draw_parcel_table <- function(data, column, parcel_id_col = "id", language = "fr",
                              indicator_title = NULL) {
  if (!column %in% names(data)) return(invisible(NULL))

  # Get parcel IDs
  if (parcel_id_col %in% names(data)) {
    ids <- data[[parcel_id_col]]
  } else {
    ids <- seq_len(nrow(data))
  }

  vals <- if (inherits(data, "sf")) {
    sf::st_drop_geometry(data)[[column]]
  } else {
    data[[column]]
  }

  # Start new page for table
  plot.new()

  # Title with indicator name and code
  if (!is.null(indicator_title) && nchar(indicator_title) > 0) {
    # Main title: indicator name
    graphics::text(0.5, 0.96, indicator_title, font = 2, cex = 1.2, col = "gray20")
    # Subtitle
    table_subtitle <- get_i18n(language)$t("rapport_valeurs_parcelle")
    graphics::text(0.5, 0.91, table_subtitle, font = 1, cex = 0.9, col = "gray50")
    y <- 0.84
  } else {
    table_title <- get_i18n(language)$t("rapport_valeurs_parcelle")
    graphics::text(0.5, 0.95, table_title, font = 2, cex = 1.1)
    y <- 0.88
  }

  # Table headers
  graphics::text(0.15, y, get_i18n(language)$t("rapport_parcelle"), font = 2, cex = 0.85, adj = 0)
  graphics::text(0.55, y, "Score", font = 2, cex = 0.85)
  graphics::text(0.8, y, get_i18n(language)$t("rapport_qualite"), font = 2, cex = 0.85)
  graphics::abline(h = y - 0.015, col = "gray70", lwd = 1.5)

  y <- y - 0.04
  max_rows <- 20  # Limit rows per page

  for (i in seq_along(vals)) {
    if (i > max_rows || y < 0.1) break

    val <- vals[i]
    id_str <- as.character(ids[i])

    # Determine quality label and color
    if (is.na(val)) {
      quality <- "N/A"
      col <- "gray50"
    } else if (val >= 80) {
      quality <- get_i18n(language)$t("rapport_qualite_excellent")
      col <- "#228B22"
    } else if (val >= 60) {
      quality <- get_i18n(language)$t("rapport_qualite_bon")
      col <- "#32CD32"
    } else if (val >= 40) {
      quality <- get_i18n(language)$t("rapport_qualite_moyen")
      col <- "#FF8C00"
    } else if (val >= 20) {
      quality <- get_i18n(language)$t("rapport_qualite_faible")
      col <- "#DC143C"
    } else {
      quality <- get_i18n(language)$t("rapport_qualite_tres_faible")
      col <- "#8B0000"
    }

    # Use last 6 characters of parcel ID
    short_id <- substr(id_str, pmax(1, nchar(id_str) - 5), nchar(id_str))
    graphics::text(0.15, y, short_id, cex = 0.75, adj = 0)
    graphics::text(0.55, y, if (is.na(val)) "N/A" else sprintf("%.1f", val), cex = 0.75)
    graphics::text(0.8, y, quality, cex = 0.75, col = col, font = 2)

    y <- y - 0.035
  }

  # Note if more rows exist
  if (length(vals) > max_rows) {
    graphics::text(0.5, y - 0.02,
                   sprintf("... %d %s",
                           length(vals) - max_rows,
                           get_i18n(language)$t("rapport_parcelles_suppl")),
                   cex = 0.7, col = "gray50", font = 3)
  }

  invisible(NULL)
}


#' Draw standard cover page
#'
#' @description
#' Draws the standard cover page without background image.
#'
#' @param report_data List. Report data structure.
#' @param language Character. Language code.
#'
#' @return Invisible NULL.
#' @noRd
draw_standard_cover_page <- function(report_data, language) {
  plot.new()
  graphics::text(0.5, 0.9, report_data$labels$title,
                 cex = 2, font = 2, col = "#2E7D32")
  graphics::text(0.5, 0.85, report_data$labels$subtitle,
                 cex = 1.2, col = "gray50")

  # Project info
  graphics::text(0.5, 0.75, report_data$project_name, cex = 1.5, font = 2)
  if (!is.null(report_data$project_description) && nchar(report_data$project_description) > 0) {
    graphics::text(0.5, 0.70, clean_text_for_pdf(report_data$project_description), cex = 1)
  }

  # Stats
  info_y <- 0.60
  graphics::text(0.5, info_y,
                 sprintf("%s: %d", report_data$labels$parcels, report_data$n_parcels),
                 cex = 1)
  graphics::text(0.5, info_y - 0.05,
                 sprintf("%s: %s", report_data$labels$created_at, report_data$created_at),
                 cex = 1)

  # Global score with color
  score_color <- if (report_data$global_score >= 60) "#228B22"
  else if (report_data$global_score >= 40) "#FF8C00"
  else "#DC143C"

  graphics::text(0.5, 0.40, report_data$labels$global_score_label, cex = 1.2)
  graphics::text(0.5, 0.30, sprintf("%.1f / 100", report_data$global_score),
                 cex = 3, font = 2, col = score_color)

  # Footer
  graphics::text(0.5, 0.05, report_data$labels$generated_by, cex = 0.8, col = "gray50")

  invisible(NULL)
}


#' Generate simple PDF report without Quarto
#'
#' @description
#' Fallback PDF generation using base R graphics when Quarto is not available.
#' Creates a multi-page PDF with project summary, radar chart, family maps,
#' and detailed analysis per family.
#'
#' @param project List. Project object.
#' @param family_scores sf. Family scores.
#' @param output_file Character. Path to output PDF.
#' @param language Character. Language code.
#' @param synthesis_comments Character. Optional comments.
#' @param family_comments Named list. Optional comments per family.
#' @param cover_image Character. Optional path to cover image for first page.
#'
#' @return Character. Path to generated PDF.
#' @noRd
generate_simple_pdf_report <- function(project,
                                       family_scores,
                                       output_file,
                                       language = "fr",
                                       synthesis_comments = NULL,
                                       family_comments = NULL,
                                       cover_image = NULL) {
  i18n <- get_i18n(language)

  # Prepare data
  report_data <- prepare_report_data(project, family_scores, language,
                                     synthesis_comments, family_comments)

  # Family order
  family_order <- nemeton::indicator_families()$code

  # Open PDF device
  grDevices::pdf(output_file, width = 8.27, height = 11.69, paper = "a4")
  on.exit(grDevices::dev.off(), add = TRUE)

  # ==========================================================================
  # Page 1: Cover page with optional background image
  # ==========================================================================
  if (!is.null(cover_image) && file.exists(cover_image)) {
    # Cover page with background image
    tryCatch({
      # Read the image
      img <- NULL
      ext <- tolower(tools::file_ext(cover_image))
      if (ext %in% c("png")) {
        if (requireNamespace("png", quietly = TRUE)) {
          img <- png::readPNG(cover_image)
        }
      } else if (ext %in% c("jpg", "jpeg")) {
        if (requireNamespace("jpeg", quietly = TRUE)) {
          img <- jpeg::readJPEG(cover_image)
        }
      }

      if (!is.null(img)) {
        # Set up plot with no margins
        graphics::par(mar = c(0, 0, 0, 0))
        plot(c(0, 1), c(0, 1), type = "n", xlab = "", ylab = "",
             axes = FALSE, asp = NA)

        # Draw image as background (fill entire page)
        graphics::rasterImage(img, 0, 0, 1, 1)

        # Add semi-transparent overlay for text readability
        graphics::rect(0, 0, 1, 0.35, col = grDevices::adjustcolor("white", alpha.f = 0.85),
                       border = NA)
        graphics::rect(0, 0.75, 1, 1, col = grDevices::adjustcolor("white", alpha.f = 0.85),
                       border = NA)

        # Title at top
        graphics::text(0.5, 0.92, report_data$labels$title,
                       cex = 2.2, font = 2, col = "#2E7D32")
        graphics::text(0.5, 0.85, report_data$labels$subtitle,
                       cex = 1.3, col = "gray40")

        # Project info at bottom
        graphics::text(0.5, 0.28, report_data$project_name, cex = 1.8, font = 2, col = "gray20")

        # Global score
        score_color <- if (report_data$global_score >= 60) "#228B22"
        else if (report_data$global_score >= 40) "#FF8C00"
        else "#DC143C"
        graphics::text(0.5, 0.18, sprintf("Score global: %.1f / 100", report_data$global_score),
                       cex = 1.5, font = 2, col = score_color)

        # Parcels count
        graphics::text(0.5, 0.10, sprintf("%d %s", report_data$n_parcels,
                                          if (report_data$n_parcels > 1) {
                                            get_i18n(language)$t("rapport_parcelles_pluriel")
                                          } else {
                                            get_i18n(language)$t("rapport_parcelle_singulier")
                                          }),
                       cex = 1, col = "gray50")

        # Footer
        graphics::text(0.5, 0.03, report_data$labels$generated_by, cex = 0.7, col = "gray50")

        # Reset margins
        graphics::par(mar = c(5.1, 4.1, 4.1, 2.1))
      } else {
        # Image couldn't be read, fall back to standard cover
        draw_standard_cover_page(report_data, language)
      }
    }, error = function(e) {
      # Error loading image, fall back to standard cover
      draw_standard_cover_page(report_data, language)
    })
  } else {
    # No cover image provided, use standard cover
    draw_standard_cover_page(report_data, language)
  }

  # ==========================================================================
  # Page 2: Table of Contents
  # ==========================================================================
  plot.new()
  toc_title <- get_i18n(language)$t("rapport_table_matieres")
  graphics::text(0.5, 0.95, toc_title, cex = 1.8, font = 2)

  y <- 0.85
  page_num <- 3  # Start counting from page 3

  # TOC entries
  graphics::text(0.1, y, "1.", cex = 0.9, adj = 0)
  graphics::text(0.15, y, report_data$labels$radar_title, cex = 0.9, adj = 0)
  graphics::text(0.9, y, sprintf("p. %d", page_num), cex = 0.9, adj = 1)
  y <- y - 0.04
  page_num <- page_num + 1

  graphics::text(0.1, y, "2.", cex = 0.9, adj = 0)
  graphics::text(0.15, y, report_data$labels$family_scores, cex = 0.9, adj = 0)
  graphics::text(0.9, y, sprintf("p. %d", page_num), cex = 0.9, adj = 1)
  y <- y - 0.04
  page_num <- page_num + 1

  if (!is.null(synthesis_comments) && nchar(synthesis_comments) > 0) {
    graphics::text(0.1, y, "3.", cex = 0.9, adj = 0)
    graphics::text(0.15, y, report_data$labels$comments_title, cex = 0.9, adj = 0)
    graphics::text(0.9, y, sprintf("p. %d", page_num), cex = 0.9, adj = 1)
    y <- y - 0.04
    page_num <- page_num + 1
  }

  # Family sections
  section_num <- if (!is.null(synthesis_comments) && nchar(synthesis_comments) > 0) 4 else 3
  graphics::text(0.1, y, sprintf("%d.", section_num), cex = 0.9, adj = 0)
  detail_title <- get_i18n(language)$t("rapport_detail_famille")
  graphics::text(0.15, y, detail_title, cex = 0.9, adj = 0, font = 2)
  y <- y - 0.05

  for (code in family_order) {
    if (!code %in% names(report_data$family_stats)) next
    fam <- report_data$family_stats[[code]]
    graphics::text(0.18, y, paste0(code, " - ", fam$name), cex = 0.85, adj = 0)
    graphics::text(0.9, y, sprintf("p. %d", page_num), cex = 0.85, adj = 1)
    y <- y - 0.035
    page_num <- page_num + 2  # Each family has 2 pages (info + map)
  }

  # ==========================================================================
  # Page 3: Radar Chart
  # ==========================================================================
  tryCatch({
    nemeton_radar(family_scores, mode = "family", normalize = FALSE,
                  title = report_data$labels$radar_title)
  }, error = function(e) {
    plot.new()
    graphics::text(0.5, 0.5, "Radar plot unavailable", cex = 1.5)
  })

  # ==========================================================================
  # Page 4: Family Scores Table
  # ==========================================================================
  plot.new()
  graphics::text(0.5, 0.95, report_data$labels$family_scores, cex = 1.5, font = 2)

  # Draw table
  y_start <- 0.85
  y_step <- 0.06

  # Header
  graphics::text(0.15, y_start, "Code", font = 2, cex = 0.9)
  graphics::text(0.45, y_start, get_i18n(language)$t("rapport_famille"), font = 2, cex = 0.9)
  graphics::text(0.75, y_start, "Score", font = 2, cex = 0.9)
  graphics::text(0.90, y_start, "Min-Max", font = 2, cex = 0.9)

  graphics::abline(h = y_start - 0.02, col = "gray70")

  # Data rows
  y <- y_start - y_step
  for (fam in report_data$family_stats) {
    graphics::text(0.15, y, fam$code, cex = 0.85)
    graphics::text(0.45, y, fam$name, cex = 0.85)
    graphics::text(0.75, y, sprintf("%.1f", fam$mean), cex = 0.85, col = fam$color, font = 2)
    graphics::text(0.90, y, sprintf("%.0f-%.0f", fam$min, fam$max), cex = 0.75, col = "gray50")
    y <- y - y_step
  }

  # Score interpretation legend
  y <- y - 0.08
  interp_title <- get_i18n(language)$t("rapport_interpretation")
  graphics::text(0.5, y, interp_title, font = 2, cex = 0.9)
  y <- y - 0.04

  interp <- if (language == "fr") {
    c("80-100: Excellent", "60-79: Bon", "40-59: Moyen", "20-39: Faible", "0-19: Tres faible")
  } else {
    c("80-100: Excellent", "60-79: Good", "40-59: Average", "20-39: Low", "0-19: Very low")
  }
  for (line in interp) {
    graphics::text(0.5, y, line, cex = 0.75, col = "gray40")
    y <- y - 0.03
  }

  # ==========================================================================
  # Page 5: Synthesis Comments (if provided) - justified text with markdown
  # ==========================================================================
  if (!is.null(synthesis_comments) && nchar(synthesis_comments) > 0) {
    plot.new()
    graphics::text(0.08, 0.95, report_data$labels$comments_title, cex = 1.5, font = 2, adj = 0)

    # Render with markdown support (bold, headers, etc.)
    render_markdown_text(synthesis_comments, x = 0.08, y = 0.88, cex = 0.75,
                         col = "black", adj = 0, line_height = 0.025, width = 95)
  }

  # ==========================================================================
  # Family Details: Summary + each indicator with map and parcel table
  # ==========================================================================
  for (code in family_order) {
    if (!code %in% names(report_data$family_stats)) next

    fam <- report_data$family_stats[[code]]
    fam_config <- INDICATOR_FAMILIES[[code]]

    # ----- Page A: Family Summary -----
    plot.new()
    # Family header with colored background
    graphics::rect(0, 0.90, 1, 1, col = fam$color, border = NA)
    graphics::text(0.5, 0.95, paste0(fam$name, " (", code, ")"),
                   cex = 1.6, font = 2, col = "white")

    # Score summary
    graphics::text(0.5, 0.82,
                   sprintf("%s: %.1f / 100",
                           get_i18n(language)$t("rapport_score_moyen"),
                           fam$mean),
                   cex = 1.3, font = 2)
    graphics::text(0.5, 0.77,
                   sprintf("(Min: %.1f, Max: %.1f)", fam$min, fam$max),
                   cex = 1, col = "gray50")

    # Indicator summary table
    y <- 0.68
    ind_data <- report_data$indicator_stats[[code]]
    if (!is.null(ind_data) && nrow(ind_data) > 0) {
      ind_title <- get_i18n(language)$t("rapport_resume_indicateurs")
      graphics::text(0.5, y, ind_title, font = 2, cex = 1.1)
      y <- y - 0.04

      # Table header
      graphics::text(0.1, y, get_i18n(language)$t("rapport_indicateur"), font = 2, cex = 0.8, adj = 0)
      graphics::text(0.7, y, get_i18n(language)$t("rapport_moyenne"), font = 2, cex = 0.8)
      graphics::text(0.82, y, "Min", font = 2, cex = 0.8)
      graphics::text(0.92, y, "Max", font = 2, cex = 0.8)
      graphics::abline(h = y - 0.015, col = "gray70")
      y <- y - 0.04

      for (i in seq_len(nrow(ind_data))) {
        graphics::text(0.1, y, ind_data[i, 1], cex = 0.75, adj = 0)
        graphics::text(0.7, y, sprintf("%.1f", ind_data[i, 2]), cex = 0.75)
        graphics::text(0.82, y, sprintf("%.1f", ind_data[i, 3]), cex = 0.75)
        graphics::text(0.92, y, sprintf("%.1f", ind_data[i, 4]), cex = 0.75)
        y <- y - 0.035
      }
    }

    # Family comments if available (justified text with markdown support)
    y <- y - 0.04
    fam_comment <- report_data$family_comments[[code]]
    if (!is.null(fam_comment) && nchar(fam_comment) > 0) {
      analysis_title <- get_i18n(language)$t("rapport_analyse")
      graphics::text(0.08, y, analysis_title, font = 2, cex = 1, adj = 0)
      y <- y - 0.04

      # Render with markdown support (bold, headers, etc.)
      y <- render_markdown_text(fam_comment, x = 0.08, y = y, cex = 0.7,
                                col = "black", adj = 0, line_height = 0.025,
                                width = 95)
    }

    # ----- Page B: Family aggregate map -----
    if (inherits(family_scores, "sf")) {
      col_name <- get_famille_col(code)
      if (col_name %in% names(family_scores)) {
        draw_indicator_map_page(family_scores, col_name, fam$name, fam$color, language)
        # Parcel table for family aggregate with indicator title
        fam_title <- paste0(code, " - ", fam$name)
        draw_parcel_table(family_scores, col_name, "id", language, indicator_title = fam_title)
      }
    }

    # ----- Pages C+: Each indicator in the family -----
    if (!is.null(fam_config) && inherits(family_scores, "sf")) {
      indicators <- fam_config$indicators
      col_names <- fam_config$column_names
      ind_labels <- fam_config$indicator_labels

      for (i in seq_along(indicators)) {
        ind_code <- indicators[i]
        col_name <- col_names[i]

        if (!col_name %in% names(family_scores)) next

        # Get indicator label
        labels <- ind_labels[[ind_code]]
        ind_label <- if (language == "fr") labels$fr else labels$en
        ind_title <- paste0(ind_code, " - ", ind_label)

        # Draw indicator map page
        draw_indicator_map_page(family_scores, col_name, ind_title, fam$color, language)

        # Draw parcel table for this indicator with title
        draw_parcel_table(family_scores, col_name, "id", language, indicator_title = ind_title)
      }
    }
  }

  output_file
}


#' Draw indicator map page
#'
#' @description
#' Helper function to draw a map page for an indicator with OSM background.
#' Includes border around map and visible legend.
#'
#' @param data sf. Spatial data.
#' @param column Character. Column name.
#' @param title Character. Map title.
#' @param color Character. Base color.
#' @param language Character. Language code.
#'
#' @return Invisible NULL.
#' @noRd
draw_indicator_map_page <- function(data, column, title, color, language) {
  if (!column %in% names(data)) {
    plot.new()
    na_msg <- get_i18n(language)$t("rapport_donnees_absentes")
    graphics::text(0.5, 0.5, na_msg, cex = 1.2, col = "gray50")
    return(invisible(NULL))
  }

  vals <- data[[column]]

  if (all(is.na(vals))) {
    plot.new()
    na_msg <- get_i18n(language)$t("rapport_carte_absente")
    graphics::text(0.5, 0.5, na_msg, cex = 1.2, col = "gray50")
    return(invisible(NULL))
  }

  # Create color palette
  n_breaks <- 5
  breaks <- seq(0, 100, length.out = n_breaks + 1)
  legend_labels <- paste0(utils::head(breaks, -1), "-", utils::tail(breaks, -1))

  # Try to use maptiles for OSM background
  has_maptiles <- requireNamespace("maptiles", quietly = TRUE)

  if (has_maptiles) {
    tryCatch({
      # Transform to WGS84 for tile download
      data_wgs84 <- sf::st_transform(data, 4326)

      # Calculate optimal zoom based on extent (higher zoom = better resolution)
      bbox <- sf::st_bbox(data_wgs84)
      extent_size <- max(bbox["xmax"] - bbox["xmin"], bbox["ymax"] - bbox["ymin"])
      # Auto-calculate zoom: smaller extent = higher zoom (max 17 for good detail)
      auto_zoom <- min(17, max(13, round(17 - log2(extent_size * 100))))

      # Download OSM Topo tiles with higher resolution
      tiles <- maptiles::get_tiles(data_wgs84, provider = "OpenTopoMap",
                                   zoom = auto_zoom, crop = TRUE, cachedir = tempdir())

      # Plot tiles first
      graphics::par(mar = c(4, 4, 3, 2))
      maptiles::plot_tiles(tiles)

      # Create semi-transparent colors for overlay
      colors_transparent <- grDevices::colorRampPalette(c(
        grDevices::adjustcolor("#f0f0f0", alpha.f = 0.75),
        grDevices::adjustcolor(color, alpha.f = 0.85)
      ))(n_breaks)

      val_class <- cut(vals, breaks = breaks, include.lowest = TRUE, labels = FALSE)
      fill_colors <- colors_transparent[val_class]
      fill_colors[is.na(fill_colors)] <- grDevices::adjustcolor("#cccccc", alpha.f = 0.7)

      # Transform data to match tiles CRS and overlay
      data_proj <- sf::st_transform(data, sf::st_crs(tiles))
      plot(sf::st_geometry(data_proj), col = fill_colors, border = "gray20",
           lwd = 1.2, add = TRUE)

      # Add parcel labels (last 6 characters of ID)
      add_parcel_labels(data_proj)

      # Add title
      graphics::title(main = title, cex.main = 1.2, font.main = 2)

      # Add legend using figure coordinates (works regardless of map projection)
      colors_opaque <- grDevices::colorRampPalette(c("#f0f0f0", color))(n_breaks)

      # Save current par and use figure coordinates
      old_par <- graphics::par(no.readonly = TRUE)
      graphics::par(fig = c(0, 0.25, 0, 0.35), new = TRUE, mar = c(0, 0, 0, 0))
      plot.new()
      graphics::legend("center",
                       legend = legend_labels,
                       fill = colors_opaque,
                       title = "Score",
                       cex = 0.8,
                       bty = "o",
                       bg = "white",
                       box.col = "gray40")
      graphics::par(fig = old_par$fig, new = FALSE, mar = old_par$mar)

      # Add attribution
      graphics::mtext("(c) OpenTopoMap", side = 1, line = 2, adj = 1, cex = 0.5, col = "gray50")

      # Reset margins
      graphics::par(mar = c(5.1, 4.1, 4.1, 2.1))

      return(invisible(NULL))

    }, error = function(e) {
      # Fall through to simple plot
    })
  }

  # Fallback: simple sf plot without OSM background
  tryCatch({
    # Set margins
    graphics::par(mar = c(4, 4, 3, 2))

    colors <- grDevices::colorRampPalette(c("#f0f0f0", color))(n_breaks)

    # Classify values
    val_class <- cut(vals, breaks = breaks, include.lowest = TRUE, labels = FALSE)
    fill_colors <- colors[val_class]
    fill_colors[is.na(fill_colors)] <- "#cccccc"

    # Plot map
    plot(sf::st_geometry(data),
         col = fill_colors,
         border = "gray40",
         lwd = 0.8,
         main = title)

    # Add parcel labels (last 6 characters of ID)
    add_parcel_labels(data)

    # Add legend using figure coordinates
    old_par <- graphics::par(no.readonly = TRUE)
    graphics::par(fig = c(0, 0.25, 0, 0.35), new = TRUE, mar = c(0, 0, 0, 0))
    plot.new()
    graphics::legend("center",
                     legend = legend_labels,
                     fill = colors,
                     title = "Score",
                     cex = 0.8,
                     bty = "o",
                     bg = "white",
                     box.col = "gray40")
    graphics::par(fig = old_par$fig, new = FALSE, mar = old_par$mar)

    # Reset margins
    graphics::par(mar = c(5.1, 4.1, 4.1, 2.1))

  }, error = function(e) {
    plot.new()
    err_msg <- get_i18n(language)$t("rapport_carte_erreur")
    graphics::text(0.5, 0.5, err_msg, cex = 1, col = "gray50")
  })

  invisible(NULL)
}


#' Add parcel labels to map
#'
#' @description
#' Adds labels showing the last 6 characters of parcel IDs at centroids.
#'
#' @param data sf. Spatial data with parcel geometries.
#' @param id_col Character. Column name for parcel ID. Default "id".
#'
#' @return Invisible NULL.
#' @noRd
add_parcel_labels <- function(data, id_col = "id") {
  if (!inherits(data, "sf")) return(invisible(NULL))

  # Get parcel IDs
  if (id_col %in% names(data)) {
    ids <- as.character(data[[id_col]])
  } else {
    ids <- as.character(seq_len(nrow(data)))
  }

  # Get last 6 characters of each ID
  short_ids <- substr(ids, pmax(1, nchar(ids) - 5), nchar(ids))

  # Calculate centroids for label placement
  centroids <- tryCatch({
    suppressWarnings(sf::st_centroid(sf::st_geometry(data)))
  }, error = function(e) {
    # Fallback to point on surface if centroid fails
    suppressWarnings(sf::st_point_on_surface(sf::st_geometry(data)))
  })

  # Extract coordinates
  coords <- sf::st_coordinates(centroids)

  # Add labels with white halo effect for readability
  for (i in seq_len(nrow(coords))) {
    x <- coords[i, 1]
    y <- coords[i, 2]
    label <- short_ids[i]

    # White outline (halo effect)
    for (dx in c(-0.5, 0, 0.5)) {
      for (dy in c(-0.5, 0, 0.5)) {
        if (dx != 0 || dy != 0) {
          graphics::text(x, y, label, cex = 0.6, col = "white", font = 2,
                         adj = c(0.5 + dx * 0.02, 0.5 + dy * 0.02))
        }
      }
    }
    # Main label in dark color
    graphics::text(x, y, label, cex = 0.6, col = "gray20", font = 2)
  }

  invisible(NULL)
}


#' Generate PDF report (main entry point)
#'
#' @description
#' Generates a PDF report, using Quarto if available or falling back
#' to simple PDF generation.
#'
#' @param project List. Project object.
#' @param family_scores sf. Family scores.
#' @param output_file Character. Path to output PDF.
#' @param language Character. Language code.
#' @param synthesis_comments Character. Optional synthesis comments (supports markdown).
#' @param family_comments Named list. Optional comments per family (keyed by family code, supports markdown).
#' @param cover_image Character. Optional path to cover image for first page.
#' @param use_quarto Logical. Whether to try Quarto first. Default TRUE.
#' @param regen_units sf. Optional reGeneration run output; when provided, a
#'   "reGeneration" section is appended to the Quarto report (spec 027 L6).
#'
#' @return Character. Path to generated PDF.
#' @export
generate_report_pdf <- function(project,
                                family_scores,
                                output_file,
                                language = "fr",
                                synthesis_comments = NULL,
                                family_comments = NULL,
                                cover_image = NULL,
                                use_quarto = TRUE,
                                regen_units = NULL) {
  if (use_quarto && is_quarto_installed()) {
    cli::cli_inform("Generating PDF with Quarto...")
    result <- tryCatch(
      generate_pdf_report(project, family_scores, output_file, language,
                          synthesis_comments, family_comments, cover_image,
                          regen_units = regen_units),
      error = function(e) {
        cli::cli_alert_warning("Quarto report failed, falling back to simple PDF: {conditionMessage(e)}")
        NULL
      }
    )
    if (!is.null(result)) return(result)
  } else {
    cli::cli_inform("Quarto not available, using simple PDF renderer.")
  }

  # Fallback to simple PDF
  cli::cli_inform("Generating PDF with base R graphics (fallback)...")
  generate_simple_pdf_report(project, family_scores, output_file, language,
                             synthesis_comments, family_comments, cover_image)
}


# ===========================================================================
# Action plan exports (S13)
# ===========================================================================
#' Filename-safe slug for a project's display name (export filenames)
#'
#' Resolves the project's human identifier with fallbacks so a download is
#' always prefixed by something meaningful: `metadata$name`, then `name`, then
#' `id`, then `fallback`. NULL, NA and whitespace-only values are skipped (a
#' project whose `metadata$name` is the empty string would otherwise yield a
#' bare `_action_plan.pdf` with no prefix). The result is sanitised to
#' `[A-Za-z0-9_-]` for a safe filename.
#'
#' @param project The current project (list-like, may be NULL).
#' @param fallback Slug used when no identifier is available.
#' @return A filename-safe slug string.
#' @noRd
.project_export_slug <- function(project, fallback = "nemeton") {
  pick <- function(x) {
    if (is.null(x)) return(NULL)
    x <- as.character(x)[1]
    if (is.na(x) || !nzchar(trimws(x))) return(NULL)
    trimws(x)
  }
  nm <- pick(tryCatch(project$metadata$name, error = function(e) NULL)) %||%
        pick(tryCatch(project$name, error = function(e) NULL)) %||%
        pick(tryCatch(project$id, error = function(e) NULL)) %||%
        fallback
  gsub("[^A-Za-z0-9_-]", "_", nm)
}

#' Render a per-UGF satellite (Esri.WorldImagery) PNG for a PDF report
#'
#' Shared by the action-plan and reGeneration PDF exports so both show the same
#' basemap. Best-effort: returns NA when the geometry is not sf, tiles are
#' unavailable (no maptiles / network error) or the produced PNG is unusably
#' small (a 0-byte PNG passed to \includegraphics crashes xelatex). Falls back
#' to a tile-less geometry plot when tiles cannot be fetched.
#'
#' @param geom An sf/sfc geometry (typically one UGF row).
#' @param out_path Destination PNG path.
#' @return `out_path` on success, `NA_character_` otherwise.
#' @noRd
.render_ug_satellite_png <- function(geom, out_path) {
  if (!inherits(geom, "sf") && !inherits(geom, "sfc")) return(NA_character_)
  has_maptiles <- requireNamespace("maptiles", quietly = TRUE)
  result <- tryCatch({
    g_wgs84 <- sf::st_transform(geom, 4326)
    bbox <- sf::st_bbox(g_wgs84)
    extent_size <- max(bbox[["xmax"]] - bbox[["xmin"]],
                       bbox[["ymax"]] - bbox[["ymin"]])
    auto_zoom <- if (is.finite(extent_size) && extent_size > 0) {
      min(17L, max(13L, round(17 - log2(extent_size * 100))))
    } else {
      15L
    }
    tiles <- if (has_maptiles) {
      tryCatch(
        maptiles::get_tiles(g_wgs84, provider = "Esri.WorldImagery",
                            zoom = auto_zoom, crop = TRUE,
                            cachedir = tempdir()),
        error = function(e) {
          cli::cli_alert_info(
            "UGF map: satellite tiles unavailable, drawing geometry only ({conditionMessage(e)})"
          )
          NULL
        }
      )
    } else {
      cli::cli_alert_info("UGF map: `maptiles` not installed, drawing geometry only")
      NULL
    }
    grDevices::png(out_path, width = 800, height = 600, res = 150)
    graphics::par(mar = c(0.5, 0.5, 0.5, 0.5))
    if (!is.null(tiles)) {
      g_proj <- sf::st_transform(geom, sf::st_crs(tiles))
      maptiles::plot_tiles(tiles)
      plot(sf::st_geometry(g_proj),
           col = grDevices::adjustcolor("#1f77b4", alpha.f = 0.25),
           border = "#1f77b4", lwd = 2.5, add = TRUE)
    } else {
      plot(sf::st_geometry(g_wgs84),
           col = grDevices::adjustcolor("#1f77b4", alpha.f = 0.25),
           border = "#1f77b4", lwd = 2.5, axes = FALSE, main = "")
    }
    grDevices::dev.off()
    out_path
  }, error = function(e) {
    if (length(grDevices::dev.list())) {
      tryCatch(grDevices::dev.off(), error = function(e2) NULL)
    }
    cli::cli_warn("UGF map render failed: {conditionMessage(e)}")
    NA_character_
  })
  if (is.na(result) || !file.exists(result) || file.size(result) < 100L) {
    return(NA_character_)
  }
  result
}



#' Translate an action `source$origine` code for the PDF
#'
#' `origine` is a code emitted by the LLM prompt (`synthesis`, `family_C`, ...).
#' A `family_<X>` code is translated with the family names read from the core
#' (`INDICATOR_FAMILIES`); any other code (or an unknown family) is shown as is,
#' so no label is invented.
#'
#' @param origine Character. Source origin code.
#' @param language "fr" or "en".
#' @return Character scalar ("" when `origine` is empty).
#' @noRd
.action_plan_source_label <- function(origine, language = "fr") {
  origine <- as.character(origine %||% "")[1]
  if (is.na(origine) || !nzchar(trimws(origine))) return("")
  origine <- trimws(origine)
  m <- regmatches(origine, regexec("^family_([A-Za-z]+)$", origine))[[1]]
  if (length(m) == 2L) {
    code <- toupper(m[2])
    fam <- tryCatch(INDICATOR_FAMILIES[[code]], error = function(e) NULL)
    nm <- if (is.null(fam)) NULL else
      (if (identical(language, "fr")) fam$name_fr else fam$name_en)
    if (!is.null(nm) && length(nm) == 1L && !is.na(nm) && nzchar(nm)) {
      return(paste0(nm, " (", code, ")"))
    }
  }
  origine
}

#' Build the data list handed to the action plan PDF template
#'
#' Pure (no Quarto, no network): turns the plan + UGF layer into the structure
#' read by `inst/quarto/action_plan_template.qmd`. Per-UGF actions are sorted
#' chronologically (undated last), carry their source (`source_origine`,
#' `source_extrait`, translated `source_label`) and, in `"fiche"` mode, the
#' name and area of the single UGF. Totals, `n_actions` and `n_ugfs` are those
#' of the filtered subset.
#'
#' @param project List. Project (metadata$name, id).
#' @param plan List. Action plan (NULL = empty).
#' @param ug_sf sf/data.frame. UGF layer (`ug_id`, `label`, surface columns).
#' @param filter_ug_ids,filter_action_ids Optional character filters.
#' @param mode "plan" (whole project) or "fiche" (one UGF sheet).
#' @param maps Named list `ug_id -> PNG path` (pre-rendered by the caller).
#' @param language "fr" or "en" (translates the source origin).
#' @return List: project_name, horizon, mode, n_actions, n_ugfs, totals, ugfs,
#'   plus `ug_name` / `ug_surface_ha` in fiche mode.
#' @noRd
.build_action_plan_pdf_data <- function(project, plan, ug_sf,
                                        filter_ug_ids = NULL,
                                        filter_action_ids = NULL,
                                        mode = c("plan", "fiche"),
                                        maps = list(),
                                        language = "fr") {
  mode <- match.arg(mode)
  if (is.null(plan)) plan <- init_empty_action_plan(project$id %||% "p")

  actions <- plan$actions
  if (!is.null(filter_action_ids)) {
    actions <- Filter(function(a) a$id %in% filter_action_ids, actions)
  }
  if (!is.null(filter_ug_ids)) {
    actions <- Filter(function(a) a$ug_id %in% filter_ug_ids, actions)
  }

  ug_sf_df <- if (inherits(ug_sf, "sf")) sf::st_drop_geometry(ug_sf) else ug_sf
  surfaces <- if (!is.null(ug_sf_df$surface_sig_m2)) {
    ug_sf_df$surface_sig_m2 / 10000
  } else if (!is.null(ug_sf_df$surface_m2)) {
    ug_sf_df$surface_m2 / 10000
  } else {
    rep(NA_real_, nrow(ug_sf_df))
  }

  one_chr <- function(x) {
    x <- as.character(x %||% "")[1]
    if (is.na(x)) "" else x
  }

  ug_list <- lapply(seq_len(nrow(ug_sf_df)), function(i) {
    uid <- as.character(ug_sf_df$ug_id[i])
    if (!is.null(filter_ug_ids) && !(uid %in% filter_ug_ids)) return(NULL)
    label <- if (!is.null(ug_sf_df$label) && !is.na(ug_sf_df$label[i]) &&
                 nzchar(ug_sf_df$label[i])) {
      as.character(ug_sf_df$label[i])
    } else uid
    ug_actions <- Filter(function(a) identical(a$ug_id, uid), actions)
    enriched <- lapply(ug_actions, function(a) {
      cout   <- as.numeric(a$quantite$cout_eur   %||% NA_real_)
      revenu <- as.numeric(a$quantite$revenu_eur %||% NA_real_)
      bilan  <- if (is.na(cout) && is.na(revenu)) NA_real_ else
        (if (is.na(revenu)) 0 else revenu) - (if (is.na(cout)) 0 else cout)
      origine <- one_chr(a$source$origine)
      list(
        id = a$id %||% "",
        type = a$type %||% "",
        priorite = a$priorite %||% "",
        statut = a$statut %||% "",
        annee_realisation = action_plan_annee_civile(plan, a$annee_cible %||% NA_integer_),
        objectifs_lies = unlist(a$objectifs_lies %||% character()),
        cout_eur = cout, revenu_eur = revenu, bilan_eur = bilan,
        commentaire = as.character(a$commentaire %||% ""),
        source_origine = origine,
        source_label = .action_plan_source_label(origine, language),
        source_extrait = one_chr(a$source$extrait_texte)
      )
    })
    # Tri chronologique (annee civile), sans annee en dernier, stable.
    if (length(enriched) > 1L) {
      yrs <- vapply(enriched, function(x) {
        y <- suppressWarnings(as.numeric(x$annee_realisation)[1])
        if (is.na(y)) Inf else y
      }, numeric(1))
      enriched <- enriched[order(yrs)]
    }
    cout_sum   <- sum(vapply(enriched, function(x) x$cout_eur,   numeric(1)),
                      na.rm = TRUE)
    revenu_sum <- sum(vapply(enriched, function(x) x$revenu_eur, numeric(1)),
                      na.rm = TRUE)
    list(
      ug_id = uid,
      label = label,
      surface_ha = surfaces[i],
      actions = enriched,
      cout = cout_sum,
      revenu = revenu_sum,
      bilan = revenu_sum - cout_sum,
      map_png = (maps[[uid]] %||% NA_character_)
    )
  })
  ug_list <- Filter(Negate(is.null), ug_list)

  total_cout   <- sum(vapply(ug_list, function(u) u$cout,   numeric(1)),
                      na.rm = TRUE)
  total_revenu <- sum(vapply(ug_list, function(u) u$revenu, numeric(1)),
                      na.rm = TRUE)

  data <- list(
    project_name = project$metadata$name %||% (project$id %||% "Plan"),
    horizon = plan$horizon_annees %||% 20L,
    mode = mode,
    n_actions = length(actions),
    n_ugfs = length(ug_list),
    totals = list(cout = total_cout, revenu = total_revenu,
                  bilan = total_revenu - total_cout),
    ugfs = ug_list
  )
  if (identical(mode, "fiche") && length(ug_list) >= 1L) {
    data$ug_name <- ug_list[[1]]$label
    data$ug_surface_ha <- ug_list[[1]]$surface_ha
  }
  data
}

#' Localise the YAML header of the action plan template
#'
#' The YAML header (`title`, `subtitle`, `lang`, `fancyhead`) cannot read
#' `params`, so the template carries `@@TOKEN@@` placeholders replaced here.
#'
#' @param text Character vector. Template lines.
#' @param language "fr" or "en".
#' @return Character vector.
#' @noRd
.action_plan_qmd_localise <- function(text, language = "fr") {
  fr <- identical(language, "fr")
  rep <- list(
    "@@TITLE@@"    = if (fr) "Plan d'actions Nemeton" else "Nemeton action plan",
    "@@SUBTITLE@@" = if (fr) "Fiche par UGF" else "Sheet per management unit (UGF)",
    "@@HEAD@@"     = if (fr) "Plan d'actions Nemeton" else "Nemeton action plan",
    "@@LANG@@"     = if (fr) "fr" else "en"
  )
  for (tok in names(rep)) text <- gsub(tok, rep[[tok]], text, fixed = TRUE)
  text
}

#' Generate the per-UGF Action Plan PDF
#'
#' @description
#' Renders the action plan as a PDF, one section per UGF, using a small
#' Quarto template (`inst/quarto/action_plan_template.qmd`). The PDF
#' carries a cover with project + global totals and one page per UGF
#' with its actions, costs, revenue and balance.
#'
#' @param project List. Loaded project (with metadata, $ugs).
#' @param plan List. Loaded action plan.
#' @param ug_sf sf. UGF sf (with `ug_id`, `label`, geometry).
#' @param output_file Character. Destination .pdf path.
#' @param language Character. "fr" or "en".
#' @param filter_ug_ids Character. Optional: only include these UGFs.
#' @param filter_action_ids Character. Optional: only include these actions.
#' @param mode "plan" (default) or "fiche" (single-UGF sheet cover).
#' @return Character. The output_file on success, NULL on failure.
#' @noRd
generate_action_plan_pdf <- function(project, plan, ug_sf, output_file,
                                     language = "fr",
                                     filter_ug_ids = NULL,
                                     filter_action_ids = NULL,
                                     mode = "plan") {
  if (!ensure_quarto_installed()) {
    stop("Quarto is required for the action plan PDF report.", call. = FALSE)
  }

  # Per-UGF static PNG maps (satellite). Pre-rendered in R so the qmd stays
  # simple and any network/maptiles error degrades to NA (figure skipped).
  temp_dir <- tempfile("nemeton_actions_")
  dir.create(temp_dir, recursive = TRUE)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)

  maps <- list()
  if (inherits(ug_sf, "sf")) {
    ids <- as.character(ug_sf$ug_id)
    geom <- sf::st_geometry(ug_sf)
    for (i in seq_along(ids)) {
      if (!is.null(filter_ug_ids) && !(ids[i] %in% filter_ug_ids)) next
      if (sf::st_is_empty(geom[i])) next
      maps[[ids[i]]] <- .render_ug_satellite_png(
        ug_sf[i, ],
        file.path(temp_dir, paste0("ug_", ids[i], "_map.png"))
      )
    }
  }

  data <- .build_action_plan_pdf_data(
    project = project, plan = plan, ug_sf = ug_sf,
    filter_ug_ids = filter_ug_ids, filter_action_ids = filter_action_ids,
    mode = mode, maps = maps, language = language
  )

  # Render -----------------------------------------------------------------
  template_path <- system.file("quarto", "action_plan_template.qmd",
                               package = "nemetonshiny")
  if (!file.exists(template_path)) {
    stop("Action plan template not found.", call. = FALSE)
  }

  qmd <- file.path(temp_dir, "action_plan.qmd")
  writeLines(
    .action_plan_qmd_localise(readLines(template_path, warn = FALSE,
                                        encoding = "UTF-8"), language),
    qmd, useBytes = TRUE
  )
  data_file <- file.path(temp_dir, "action_plan_data.rds")
  saveRDS(data, data_file)

  # quiet = FALSE so the underlying quarto / xelatex output is
  # streamed to the R console (diagnosing LaTeX errors otherwise impossible).
  tryCatch({
    quarto::quarto_render(
      input = qmd,
      output_format = "pdf",
      execute_params = list(
        data_file = normalizePath(data_file, winslash = "/", mustWork = FALSE),
        language = language,
        mode = mode
      ),
      quiet = FALSE
    )
    pdf_out <- sub("\\.qmd$", ".pdf", qmd)
    if (file.exists(pdf_out)) {
      file.copy(pdf_out, output_file, overwrite = TRUE)
      return(output_file)
    }
    NULL
  }, error = function(e) {
    cli::cli_warn("Action plan PDF render failed: {e$message}")
    NULL
  })
}

#' Maximum number of UGF sheets per export
#' @noRd
.ACTION_PLAN_SHEETS_MAX <- 30L

#' Unique, file-system-safe stems `fiche_<label>` for UGF sheets
#'
#' `.project_export_slug`-style flattening maps every accented character to
#' `_`, so two distinct labels can collapse to the same name. Colliding stems
#' get the `ug_id` appended, then `make.unique` as a last resort. An empty
#' label falls back to the `ug_id`.
#'
#' @param ug_ids Character. UGF ids.
#' @param labels Character. Labels, same length (NA / "" allowed).
#' @return Character vector of unique stems, same length as `ug_ids`.
#' @noRd
.action_plan_sheet_stems <- function(ug_ids, labels = ug_ids) {
  ug_ids <- as.character(ug_ids)
  labels <- as.character(labels)
  if (length(labels) != length(ug_ids)) labels <- ug_ids
  clean <- function(x) gsub("[^A-Za-z0-9_-]", "_", x)
  base <- ifelse(is.na(labels) | !nzchar(trimws(labels)), ug_ids,
                 trimws(labels))
  stem <- paste0("fiche_", clean(base))
  dup <- stem %in% stem[duplicated(stem)]
  stem[dup] <- paste0(stem[dup], "_", clean(ug_ids[dup]))
  make.unique(stem, sep = "_")
}

#' UGFs targeted by the "UGF sheets" export button
#'
#' Pure. One selected UGF (with visible actions) -> one PDF; several -> a ZIP of
#' the selected ones only; no selection -> a ZIP of every UGF having visible
#' actions. A selected UGF without visible action is ignored. Called by both
#' `filename` and `content` of the download handler so they cannot disagree.
#'
#' @param selected Character. Selected UGF ids (may be empty).
#' @param visible_df data.frame of visible actions (column `ug_id`).
#' @return List: `ug_ids`, `mode` ("pdf", "zip" or "none"), `ignored`.
#' @noRd
.action_plan_sheet_targets <- function(selected, visible_df) {
  with_actions <- character()
  if (!is.null(visible_df) && NROW(visible_df) > 0L &&
      "ug_id" %in% names(visible_df)) {
    with_actions <- unique(as.character(visible_df$ug_id))
    with_actions <- with_actions[!is.na(with_actions) & nzchar(with_actions)]
  }
  selected <- unique(as.character(selected %||% character()))
  selected <- selected[!is.na(selected)]
  if (length(selected) > 0L) {
    ids <- with_actions[with_actions %in% selected]
    ignored <- setdiff(selected, ids)
  } else {
    ids <- with_actions
    ignored <- character()
  }
  mode <- if (length(ids) == 0L) "none" else if (length(ids) == 1L) "pdf" else "zip"
  list(ug_ids = ids, mode = mode, ignored = ignored)
}

#' Labels of UGFs, in the order of `ug_ids` (id when unknown)
#' @noRd
.action_plan_ug_labels <- function(ug_sf, ug_ids) {
  df <- if (inherits(ug_sf, "sf")) sf::st_drop_geometry(ug_sf) else ug_sf
  if (is.null(df) || is.null(df$ug_id) || is.null(df$label)) {
    return(as.character(ug_ids))
  }
  lab <- as.character(df$label[match(as.character(ug_ids), as.character(df$ug_id))])
  ifelse(is.na(lab) | !nzchar(trimws(lab)), as.character(ug_ids), lab)
}

#' Download file name for the UGF sheets export
#'
#' @param project Project (for the slug).
#' @param targets Output of `.action_plan_sheet_targets()`.
#' @param ug_sf sf/data.frame with `ug_id` and `label` (may be NULL).
#' @return Character file name (`.pdf`, `.zip`, or `.txt` when nothing to do).
#' @noRd
.action_plan_sheet_filename <- function(project, targets, ug_sf = NULL) {
  slug <- .project_export_slug(project, "nemeton")
  if (identical(targets$mode, "pdf")) {
    stem <- .action_plan_sheet_stems(
      targets$ug_ids, .action_plan_ug_labels(ug_sf, targets$ug_ids)
    )
    return(paste0(slug, "_", stem, ".pdf"))
  }
  paste0(slug, "_fiches_ugf.",
         if (identical(targets$mode, "zip")) "zip" else "txt")
}

#' Freeze the UGF sheets export at click time
#'
#' Pure. Computes the targets, the final file name and the data the background
#' worker needs, from the selection and the visible actions *at the moment of
#' the click* (later changes of selection or filters do not alter the job).
#'
#' @param project,plan,ug_sf Project, action plan, UGF sf layer.
#' @param selected Character. Selected UGF ids.
#' @param visible_df data.frame of visible actions (`ug_id`, `id`).
#' @param language "fr" or "en".
#' @return List. On refusal: `error` = i18n key (`n` = number of UGFs for the
#'   cap). Otherwise `error = NULL`, `ug_ids`, `mode`, `filename`, `ext`,
#'   `filter_action_ids`, `language`, `project`, `plan`, `ug_sf`.
#' @noRd
.action_plan_sheet_job <- function(project, plan, ug_sf, selected, visible_df,
                                   language = "fr") {
  tg <- .action_plan_sheet_targets(selected, visible_df)
  if (identical(tg$mode, "none")) {
    return(list(error = "action_plan_sheets_none"))
  }
  if (length(tg$ug_ids) > .ACTION_PLAN_SHEETS_MAX) {
    return(list(error = "action_plan_sheets_toomany", n = length(tg$ug_ids)))
  }
  fname <- .action_plan_sheet_filename(project, tg, ug_sf)
  list(
    error = NULL, ug_ids = tg$ug_ids, mode = tg$mode, filename = fname,
    ext = tools::file_ext(fname),
    filter_action_ids = unique(as.character(visible_df$id)),
    language = language, project = project, plan = plan, ug_sf = ug_sf
  )
}

#' Write / read the progress file shared with the background worker
#'
#' The worker cannot call `showNotification`; it writes `i/N` in a small file
#' that the session polls.
#' @noRd
.action_plan_progress_write <- function(path, i, n) {
  tryCatch(writeLines(sprintf("%d/%d", as.integer(i), as.integer(n)), path),
           error = function(e) NULL)
  invisible(NULL)
}

#' @return Integer c(i, n), or NULL when absent / unreadable.
#' @noRd
.action_plan_progress_read <- function(path) {
  if (is.null(path) || !length(path) || is.na(path) || !file.exists(path)) {
    return(NULL)
  }
  x <- tryCatch(readLines(path, n = 1L, warn = FALSE), error = function(e) "")
  m <- regmatches(x, regexec("^([0-9]+)/([0-9]+)$", x))[[1]]
  if (length(m) != 3L) return(NULL)
  as.integer(m[2:3])
}

#' Body of the background task: render the sheets for a frozen job
#'
#' @param job Output of `.action_plan_sheet_job()`.
#' @param out_file Destination (.pdf or .zip) written by the worker.
#' @param progress_file Path of the progress file.
#' @return The result of `generate_action_plan_ug_sheets()`.
#' @noRd
.action_plan_sheets_run <- function(job, out_file, progress_file) {
  generate_action_plan_ug_sheets(
    project = job$project, plan = job$plan, ug_sf = job$ug_sf,
    output_file = out_file, language = job$language, ug_ids = job$ug_ids,
    filter_action_ids = job$filter_action_ids,
    progress = function(i, n) .action_plan_progress_write(progress_file, i, n)
  )
}

#' Generate the per-UGF action plan sheets (one PDF, or a ZIP of PDFs)
#'
#' One UGF -> `output_file` is a PDF. Several -> `output_file` is a ZIP with one
#' PDF per UGF (+ `erreurs.txt` listing the UGFs that failed). Each sheet is a
#' `generate_action_plan_pdf(filter_ug_ids = uid, mode = "fiche")` call. A UGF
#' fails when the render returns NULL or raises. Never produces an empty ZIP:
#' no UGF, or all failing, is an error.
#'
#' @param project,plan,ug_sf,language,filter_action_ids See
#'   `generate_action_plan_pdf()`.
#' @param output_file Destination (.pdf for one UGF, .zip otherwise).
#' @param ug_ids Character. UGFs to export (cap: `.ACTION_PLAN_SHEETS_MAX`).
#' @param progress Optional function(i, n) called before each sheet.
#' @return List: `file`, `type` ("pdf"/"zip"), `n_ok`, `failed` (named
#'   character: ug_id -> message).
#' @noRd
generate_action_plan_ug_sheets <- function(project, plan, ug_sf, output_file,
                                           language = "fr", ug_ids,
                                           filter_action_ids = NULL,
                                           progress = NULL) {
  i18n <- get_i18n(language)
  ug_ids <- unique(as.character(ug_ids %||% character()))
  ug_ids <- ug_ids[!is.na(ug_ids) & nzchar(ug_ids)]
  if (length(ug_ids) == 0L) {
    stop(i18n$t("action_plan_sheets_none"), call. = FALSE)
  }
  if (length(ug_ids) > .ACTION_PLAN_SHEETS_MAX) {
    stop(sprintf(i18n$t("action_plan_sheets_toomany"),
                 length(ug_ids), .ACTION_PLAN_SHEETS_MAX), call. = FALSE)
  }
  # Quarto verifie UNE fois : echec net plutot que N erreurs identiques.
  if (!ensure_quarto_installed()) {
    stop(i18n$t("action_plan_sheets_noquarto"), call. = FALSE)
  }

  labels <- .action_plan_ug_labels(ug_sf, ug_ids)
  stems <- .action_plan_sheet_stems(ug_ids, labels)
  slug <- .project_export_slug(project, "nemeton")
  n <- length(ug_ids)

  render_one <- function(uid, dest) {
    res <- tryCatch(
      generate_action_plan_pdf(
        project = project, plan = plan, ug_sf = ug_sf, output_file = dest,
        language = language, filter_ug_ids = uid,
        filter_action_ids = filter_action_ids, mode = "fiche"
      ),
      error = function(e) structure(conditionMessage(e), class = "sheet_error")
    )
    if (inherits(res, "sheet_error")) return(as.character(res))
    if (is.null(res) || !file.exists(dest)) return("render returned NULL")
    NULL
  }

  if (n == 1L) {
    if (!is.null(progress)) progress(1L, 1L)
    err <- render_one(ug_ids, output_file)
    if (!is.null(err)) {
      stop(paste0(i18n$t("action_plan_sheets_allfail"), ": ", err),
           call. = FALSE)
    }
    return(list(file = output_file, type = "pdf", n_ok = 1L,
                failed = stats::setNames(character(), character())))
  }

  tmp <- tempfile("nemeton_fiches_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  failed <- stats::setNames(character(), character())
  n_ok <- 0L
  for (i in seq_len(n)) {
    if (!is.null(progress)) progress(i, n)
    dest <- file.path(tmp, paste0(slug, "_", stems[i], ".pdf"))
    err <- render_one(ug_ids[i], dest)
    if (is.null(err)) {
      n_ok <- n_ok + 1L
    } else {
      failed[[ug_ids[i]]] <- err
      unlink(dest)
    }
  }
  if (n_ok == 0L) {
    stop(paste0(i18n$t("action_plan_sheets_allfail"), ": ",
                paste(unique(unname(failed)), collapse = " | ")), call. = FALSE)
  }
  if (length(failed) > 0L) {
    lab_of <- stats::setNames(labels, ug_ids)
    writeLines(
      c(i18n$t("action_plan_sheets_errors_hdr"),
        paste0(names(failed), " (", lab_of[names(failed)], ") : ",
               gsub("[\r\n]+", " ", unname(failed)))),
      file.path(tmp, "erreurs.txt"), useBytes = TRUE
    )
  }
  unlink(output_file)
  status <- utils::zip(zipfile = output_file,
                       files = list.files(tmp, full.names = TRUE),
                       flags = "-j6Xq")
  if (!identical(as.integer(status), 0L) || !file.exists(output_file)) {
    stop(i18n$t("action_plan_sheets_failed"), call. = FALSE)
  }
  list(file = output_file, type = "zip", n_ok = n_ok, failed = failed)
}


# ===========================================================================
# reGeneration - export PDF (fiche par UGF, sur le patron du Plan d'actions)
# ===========================================================================

#' Build the per-UGF data list for the reGeneration PDF
#'
#' Pure (no Shiny, no Quarto) so it is unit-testable: turns the reGeneration
#' result (`units`, station conditions), the deterministic species `ranking`
#' and the per-UGF `comments` into the structure consumed by
#' `inst/quarto/regeneration_template.qmd`. Condition labels and the
#' limiting-factor / confidence wording are translated via the app i18n so the
#' template stays language-agnostic.
#'
#' @param project List. Project (metadata$name, id).
#' @param units sf/data.frame. reGeneration result carrying station columns.
#' @param ranking Long ranking data.frame (ug_id, rank, label, suitability,
#'   limiting_factor, confidence) or NULL.
#' @param comments Named list `ug_id -> comment`.
#' @param language "fr" or "en".
#' @param filter_ug_ids Optional character vector to restrict the export.
#' @param maps Named list `ug_id -> PNG path` for the per-UGF satellite map
#'   (pre-rendered by the caller). Missing / NA entries are skipped by the
#'   template. Kept out of this pure builder so it stays unit-testable.
#' @return List with project_name, n_ugfs, generated_on, ugfs (per-UGF blocks).
#' @noRd
.build_regeneration_pdf_data <- function(project, units, ranking = NULL,
                                         comments = list(), language = "fr",
                                         filter_ug_ids = NULL, maps = list()) {
  i18n <- get_i18n(language)
  df <- if (inherits(units, "sf")) sf::st_drop_geometry(units) else units
  project_name <- tryCatch(project$metadata$name, error = function(e) NULL) %||%
    tryCatch(project$id, error = function(e) NULL) %||% "reG\u00e9n\u00e9ration"

  empty <- list(project_name = as.character(project_name), n_ugfs = 0L,
                generated_on = format(Sys.Date()), ugfs = list())
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L ||
      !("ug_id" %in% names(df))) {
    return(empty)
  }

  if (!is.null(filter_ug_ids)) {
    keep <- as.character(df$ug_id) %in% as.character(filter_ug_ids)
    df <- df[keep, , drop = FALSE]
    if (nrow(df) == 0L) return(empty)
  }

  # Champs de station affiches (memes que la fiche parcelle) + cles i18n.
  field_key <- c(indice_priorite_regen = "indice", sensibilite = "sensibilite",
    njstress = "njstress", istress = "istress", deb_stress = "deb_stress",
    rew_min = "rew_min", d_tmax = "dtmax", d_vpd = "dvpd",
    couverture_pct = "couverture", tmin_decennale = "tmin")
  fmt_val <- function(v) {
    if (is.null(v) || length(v) == 0 || is.na(v)) return("--")
    if (is.numeric(v)) format(v, digits = 3, trim = TRUE) else as.character(v)
  }
  lf_label <- function(lf) .regen_lf_label(lf, i18n)
  conf_label <- function(cf) {
    cf <- as.character(cf)
    key <- switch(cf, eleve = "regen_conf_eleve", moyen = "regen_conf_moyen",
      faible = "regen_conf_faible", NA_character_)
    if (is.na(key)) cf else i18n$t(key)
  }

  has_ranking <- is.data.frame(ranking) &&
    all(c("ug_id", "rank", "label", "suitability") %in% names(ranking))

  ugfs <- lapply(seq_len(nrow(df)), function(i) {
    row <- df[i, , drop = FALSE]
    id <- as.character(row$ug_id)
    label <- if ("label" %in% names(row) && nzchar(as.character(row$label))) {
      as.character(row$label)
    } else id

    conditions <- Filter(Negate(is.null), lapply(names(field_key), function(f) {
      if (!f %in% names(row)) return(NULL)
      list(label = i18n$t(paste0("regen_col_", field_key[[f]])),
           value = fmt_val(row[[f]]))
    }))

    species <- list()
    if (has_ranking) {
      sub <- ranking[as.character(ranking$ug_id) == id, , drop = FALSE]
      if (nrow(sub) > 0L) {
        sub <- sub[order(sub$rank), , drop = FALSE]
        species <- lapply(seq_len(nrow(sub)), function(k) {
          s <- sub[k, , drop = FALSE]
          if (is.na(s$rank)) {
            # Ligne `rank = NA` du coeur : aucune essence ne tient le froid
            # (`froid_hiver`) ou pas de donnee. Jamais de "NA/100".
            lf <- if ("limiting_factor" %in% names(s)) s$limiting_factor else NA_character_
            return(list(
              rank = "--",
              label = if (identical(as.character(lf), "froid_hiver"))
                i18n$t("regen_froid_tout_exclu") else "--",
              suitability = "--",
              limiting = if (!is.na(lf)) lf_label(lf) else "--",
              confidence = "--"))
          }
          list(
            rank = as.integer(s$rank),
            label = as.character(s$label),
            suitability = sprintf("%d/100", round(as.numeric(s$suitability))),
            limiting = if ("limiting_factor" %in% names(s) && !is.na(s$limiting_factor))
              lf_label(s$limiting_factor) else "--",
            confidence = if ("confidence" %in% names(s) && !is.na(s$confidence))
              conf_label(s$confidence) else "--")
        })
      }
    }

    map_png <- maps[[id]] %||% NA_character_
    list(id = id, label = label, conditions = conditions, species = species,
         comment = as.character(comments[[id]] %||% ""),
         map_png = if (is.null(map_png)) NA_character_ else map_png)
  })

  list(project_name = as.character(project_name), n_ugfs = length(ugfs),
       generated_on = format(Sys.Date()), ugfs = ugfs)
}

#' Generate the reGeneration PDF report (fiche per UGF)
#'
#' Mirrors `generate_action_plan_pdf`: builds a per-UGF data list (station
#' conditions + deterministic top-N species + per-UGF comment) and renders it
#' through `inst/quarto/regeneration_template.qmd`. The species ranking is
#' recomputed from `units` via `regeneration_species_ranking` (NA/error-safe).
#'
#' @param project List. Project (metadata$name, id).
#' @param units sf. reGeneration result carrying station columns + geometry.
#' @param comments Named list `ug_id -> comment` (from data/regen_comments.json).
#' @param output_file Character. Destination PDF path.
#' @param language "fr" or "en".
#' @param filter_ug_ids Optional character vector to restrict the export.
#' @param top_n Integer. Species per UGF (default 3).
#' @return `output_file` on success, NULL otherwise.
#' @noRd
generate_regeneration_pdf <- function(project, units, comments = list(),
                                      output_file, language = "fr",
                                      filter_ug_ids = NULL, top_n = 3L) {
  if (!ensure_quarto_installed()) {
    stop("Quarto is required for the reG\u00e9n\u00e9ration PDF report.", call. = FALSE)
  }
  ranking <- tryCatch(regeneration_species_ranking(units, top_n = top_n),
                      error = function(e) NULL)

  template_path <- system.file("quarto", "regeneration_template.qmd",
                               package = "nemetonshiny")
  if (!file.exists(template_path)) {
    stop("reG\u00e9n\u00e9ration template not found.", call. = FALSE)
  }

  temp_dir <- tempfile("nemeton_regen_")
  dir.create(temp_dir, recursive = TRUE)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)

  # Cartes satellite par UGF (helper partage avec le Plan d'actions). Pre-rendues
  # ici pour garder le builder pur ; NA -> figure ignoree par le template.
  maps <- list()
  if (inherits(units, "sf")) {
    geom <- sf::st_geometry(units)
    ids <- as.character(units$ug_id)
    keep <- if (is.null(filter_ug_ids)) seq_along(ids) else
      which(ids %in% as.character(filter_ug_ids))
    for (i in keep) {
      if (isTRUE(sf::st_is_empty(geom[i]))) next
      png_path <- .render_ug_satellite_png(
        units[i, ], file.path(temp_dir, paste0("ug_", gsub("[^A-Za-z0-9]", "_", ids[i]), "_map.png")))
      if (!is.na(png_path)) maps[[ids[i]]] <- png_path
    }
  }

  data <- .build_regeneration_pdf_data(project, units, ranking, comments,
                                       language, filter_ug_ids, maps = maps)
  qmd <- file.path(temp_dir, "regeneration.qmd")
  file.copy(template_path, qmd)
  data_file <- file.path(temp_dir, "regeneration_data.rds")
  saveRDS(data, data_file)

  tryCatch({
    quarto::quarto_render(
      input = qmd,
      output_format = "pdf",
      execute_params = list(
        data_file = normalizePath(data_file, winslash = "/", mustWork = FALSE),
        language = language
      ),
      quiet = FALSE
    )
    pdf_out <- sub("\\.qmd$", ".pdf", qmd)
    if (file.exists(pdf_out)) {
      file.copy(pdf_out, output_file, overwrite = TRUE)
      return(output_file)
    }
    NULL
  }, error = function(e) {
    cli::cli_warn("reG\u00e9n\u00e9ration PDF render failed: {e$message}")
    NULL
  })
}
