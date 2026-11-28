# Service synthese : scores de famille et score global d'un projet, hors Shiny.
#
# Extrait de `mod_synthesis.R` pour que l'onglet Synthese et les consommateurs
# sans interface (serveur MCP, cf. specs/BRIEF-pilotage-victor-aigora.md)
# calculent les MEMES chiffres a partir du meme code. Aucune logique metier :
# l'agregation par famille et le score global restent ceux du coeur
# (`create_family_index()`, `nemeton::compute_general_index()`).

#' Family scores of a project (one row per management unit)
#'
#' Enriches `project$indicators_sf` with the conditional R indicators (R5 from
#' the linked monitoring zone, R6/R7 from reGeneration) then aggregates the
#' indicators into the 12 family columns (`famille_*`) via the core.
#'
#' @param project A project list, as returned by [load_project()].
#' @return An sf object with one row per UGF and the `famille_*` columns, or
#'   `NULL` when the project has no indicators or the aggregation fails.
#' @noRd
project_family_scores <- function(project) {
  if (is.null(project)) return(NULL)

  # project$indicators_sf is always built by load_project(): one
  # row per UGF with geometry + indicator columns + label/groupe.
  base_sf <- project$indicators_sf
  if (is.null(base_sf) || !inherits(base_sf, "sf") || nrow(base_sf) == 0) {
    return(NULL)
  }

  # R5 deperissement (32e indicateur, conditionnel) : injecte en direct
  # depuis les alertes de la zone de suivi liee. Best-effort - sans zone
  # / sans alerte, base_sf est inchange et la famille R reste R1-R4.
  base_sf <- add_r5_to_indicators(base_sf, project)

  # R6 (sensibilite 0-100) + R7 (gel) issus de reGeneration. Normalises 0-100
  # par le coeur (>= 0.161.0), ils entrent desormais dans le score de famille R
  # via create_family_index (la famille R passe de R1-R5 a R1-R7). Best-effort :
  # sans cache reGeneration, base_sf est inchange.
  base_sf <- add_regen_r_indicators(base_sf, project)

  # P4 (rendement net du risque, spec 072) : present seulement sur les UGF
  # qui declarent une vocation et ont un P4 calcule ; il entre alors dans
  # `famille_production` par `create_family_index()`, comme P1 a P3. Sans
  # vocation, base_sf est inchange.
  base_sf <- add_p4_to_indicators(base_sf, project)

  # R5-R7, injectes ici, recoivent leur `_norm` comme les indicateurs lus du
  # parquet : `projet_lire()$familles` porte les notes de tous.
  base_sf <- .add_normalized_indicators(base_sf, quiet = TRUE)

  tryCatch(
    create_family_index(base_sf, method = "mean", na.rm = TRUE),
    error = function(e) {
      cli::cli_warn("Failed to compute family index: {conditionMessage(e)}")
      NULL
    }
  )
}

#' Score of each family over the project's management units
#'
#' Aggregated by the core, **weighted by the UGF area** (`surface_m2`):
#' a 0.5 ha unit no longer weighs as much as a 50 ha one. Without a usable
#' area, the core falls back on the simple mean and says so (attribute
#' `"weighting"`). Used by the Synthesis tab (global score, radar, summary
#' table), [projet_etat()] and the MCP server, so they all show the same
#' figures.
#'
#' @param family_sf Output of [project_family_scores()].
#' @param weights `"surface"` (default) or `"none"` (the former simple mean).
#' @return A named numeric vector (names = `famille_*` columns), empty when
#'   `family_sf` is `NULL` or carries no family column.
#' @noRd
project_family_means <- function(family_sf, weights = "surface") {
  if (is.null(family_sf)) return(numeric(0))
  family_cols <- grep("^famille_[a-z]", names(family_sf), value = TRUE)
  if (length(family_cols) == 0) return(numeric(0))
  out <- suppressWarnings(nemeton::aggregate_family_scores(family_sf, weights = weights))
  out[is.nan(out)] <- NA_real_
  out
}

#' NDP level recorded in a project's metadata
#'
#' @param project A project list.
#' @return A single integer (0 when absent).
#' @noRd
project_ndp_level <- function(project) {
  as.integer(project$metadata$ndp_level %||% 0L)
}

#' Augmented-NDP flags of a project (`detect_ndp()$augmented`)
#'
#' @description
#' The flag `embedding_ml` (spec 064) is the core's call: `detect_ndp()` raises
#' it when the data carries an `embedding_source` (`aef`, `maestro`, `forpt`).
#' The app keeps that source in the project metadata, as it does `chm_source`,
#' and hands it to the core on a probe - it never decides the flag itself.
#'
#' @param project A project list.
#' @return Character vector of flags (possibly empty).
#' @noRd
project_augmented_flags <- function(project) {
  src <- project$metadata$embedding_source
  if (!is.character(src) || length(src) != 1L || is.na(src) || !nzchar(src)) {
    return(character(0))
  }
  probe <- data.frame(x = 1)
  attr(probe, "embedding_source") <- src
  as.character(tryCatch(nemeton::detect_ndp(probe)$augmented,
                        error = function(e) character(0)))
}

#' Global score of a project (Fibonacci-weighted via the NDP system)
#'
#' @param family_means Output of [project_family_means()].
#' @param ndp_level Integer NDP level.
#' @return The core's `compute_general_index()` result (list with `score`,
#'   `ndp`, `confidence`, ...), or `NULL` when there is no family score.
#' @noRd
project_global_index <- function(family_means, ndp_level = 0L) {
  if (length(family_means) == 0) return(NULL)
  nemeton::compute_general_index(family_means, ndp = ndp_level)
}

#' Table of the 12 families of a project (single source for screen, API, MCP)
#'
#' One row per family, in the canonical order, with the same figures wherever
#' they are shown: the Synthesis tab summary table, [project_synthesis_summary()]
#' (hence `projet_lire()$synthese`) and the MCP `resume_projet` tool. Scores
#' come from the core ([project_family_means()]), rounded to 2 decimals; no
#' business logic here.
#'
#' `n_indicateurs` counts the indicators actually available for this project
#' (raw or `_norm` column present once R5 from monitoring and R6/R7 from
#' reGeneration are injected), falling back on the configured count when none
#' is detected (also when `project$indicators_sf` is not an sf).
#'
#' @param project A project list, as returned by [load_project()].
#' @param family_sf Output of [project_family_scores()] (may be `NULL`).
#' @param language `"fr"` or `"en"` (anything else gives `"fr"`).
#' @param means Optional output of [project_family_means()] already computed
#'   for `family_sf` (avoids aggregating twice).
#' @return A data.frame: `code`, `famille`, `score` (`NA` without score),
#'   `ndp` (integer, the project's NDP on every row), `n_indicateurs`.
#' @noRd
project_family_table <- function(project, family_sf, language = "fr", means = NULL) {
  fr <- !identical(language, "en")
  means <- means %||% project_family_means(family_sf)
  ndp_level <- project_ndp_level(project)

  enr_names <- tryCatch({
    base_sf <- project$indicators_sf
    if (inherits(base_sf, "sf")) {
      e <- add_regen_r_indicators(add_r5_to_indicators(base_sf, project), project)
      names(sf::st_drop_geometry(e))
    } else character(0)
  }, error = function(e) character(0))

  codes <- names(INDICATOR_FAMILIES)
  out <- data.frame(
    code = codes,
    famille = vapply(codes, function(code) {
      fam <- INDICATOR_FAMILIES[[code]]
      if (fr) fam$name_fr else fam$name_en
    }, character(1), USE.NAMES = FALSE),
    score = vapply(codes, function(code) {
      col <- get_famille_col(code)
      if (col %in% names(means)) round(unname(means[[col]]), 2) else NA_real_
    }, numeric(1), USE.NAMES = FALSE),
    ndp = rep(ndp_level, length(codes)),
    n_indicateurs = vapply(codes, function(code) {
      fam <- INDICATOR_FAMILIES[[code]]
      cn <- fam$column_names %||% fam$indicators
      n <- sum(vapply(cn, function(k)
        k %in% enr_names || paste0(k, "_norm") %in% enr_names, logical(1)))
      as.integer(if (n > 0L) n else length(fam$indicators))
    }, integer(1), USE.NAMES = FALSE),
    stringsAsFactors = FALSE
  )
  out$score[is.nan(out$score)] <- NA_real_
  out
}

#' Number of management units (UGF) of a project
#'
#' Counted from the project itself, not from the indicator scores: `ugs`, else
#' `metadata$ug_count`, else the rows of the family scores, else 0.
#' @noRd
project_ugf_count <- function(project, family_sf = NULL) {
  if (is.data.frame(project$ugs)) return(nrow(project$ugs))
  n <- suppressWarnings(as.integer(unlist(project$metadata$ug_count)[1]))
  if (length(n) == 1L && !is.na(n)) return(n)
  if (is.null(family_sf)) 0L else nrow(family_sf)
}

#' Are the project's indicators set aside (stale)?
#'
#' `TRUE` when `data/indicators.parquet` is missing and at least one
#' `indicators.perime-*.parquet` is present (UGF rewritten since the last
#' computation). `FALSE` otherwise, including when the project has no path.
#' @noRd
project_indicators_stale <- function(project) {
  path <- project$path
  if (is.null(path) || !nzchar(path)) return(FALSE)
  data_dir <- file.path(path, "data")
  if (file.exists(file.path(data_dir, "indicators.parquet"))) return(FALSE)
  length(list.files(data_dir, pattern = "^indicators\\.perime-.*\\.parquet$")) > 0L
}

#' Serialisable synthesis of a project
#'
#' Same figures as the Synthesis tab (global score, 12 family scores, NDP),
#' as plain R values with no geometry, so they can be returned as JSON by a
#' headless consumer.
#'
#' @param project A project list, as returned by [load_project()].
#' @param language `"fr"` or `"en"`, for the family labels.
#' @param family_sf Optional output of [project_family_scores()] already
#'   computed for this project (avoids aggregating twice).
#' @return A list: `project_id`, `name`, `status`, `ndp_level`, `ndp_name`,
#'   `confidence`, `global_score` (`NA` when not computed), `n_ugf` (the
#'   project's management units, whether or not indicators exist),
#'   `n_parcels`, `indicateurs_perimes` (`TRUE` when no `indicators.parquet`
#'   exists but a set-aside `indicators.perime-*.parquet` does: scores must
#'   be recomputed), `updated_at`, and `families`, the data.frame of
#'   [project_family_table()] (`code`, `famille`, `score` to 2 decimals,
#'   `ndp`, `n_indicateurs`), in the canonical family order.
#' @noRd
project_synthesis_summary <- function(project, language = "fr", family_sf = NULL) {
  if (is.null(project)) cli::cli_abort("{.arg project} is NULL.")
  language <- if (identical(language, "en")) "en" else "fr"

  family_sf <- family_sf %||% project_family_scores(project)
  means <- project_family_means(family_sf)
  ndp_level <- project_ndp_level(project)
  index <- project_global_index(means, ndp_level)
  ndp_info <- tryCatch(nemeton::get_ndp_level(ndp_level), error = function(e) NULL)

  families <- project_family_table(project, family_sf, language, means = means)

  meta <- project$metadata %||% list()
  list(
    project_id = project$id %||% meta$id %||% NA_character_,
    name = meta$name %||% NA_character_,
    status = meta$status %||% NA_character_,
    ndp_level = ndp_level,
    ndp_name = ndp_info$name %||% NA_character_,
    confidence = if (is.null(index)) NA_real_ else round(index$confidence, 3),
    global_score = if (is.null(index)) NA_real_ else index$score,
    n_ugf = project_ugf_count(project, family_sf),
    n_parcels = if (is.null(project$parcels)) 0L else nrow(project$parcels),
    indicateurs_perimes = project_indicators_stale(project),
    updated_at = meta$updated_at %||% NA_character_,
    families = families
  )
}


#' Can two B4 / L3 values be compared?
#'
#' @description
#' The two methods are on different scales (spec 064; gap no. 6 of the core's
#' `PLAN.md`): a biodivMapR value and an embedding value never compare. The
#' ban lifts only when **both** sides are `embedding` - the embedding mode has
#' fixed bounds that make two projects comparable. No screen compares projects
#' today; this is the rule such a screen must call.
#'
#' @param a,b Method codes (`"biodivmapr"`, `"embedding"` or `NA`).
#' @return `TRUE` only for `embedding` on both sides.
#' @noRd
methodes_comparables <- function(a, b) {
  identical(as.character(a), "embedding") &&
    identical(as.character(b), "embedding")
}
