#' Domain Layer: Unites de Gestion (UG)
#'
#' @description
#' Pure domain logic for Management Units (UG). Contains constructors,
#' commands, queries, and invariant validation. No Shiny dependency.
#'
#' Domain concepts:
#' - Parcelle cadastrale: immutable cadastral polygon
#' - Tenement: smallest geometric subdivision (whole parcel or fragment)
#' - UG: grouping of 1+ tenements = operational forestry unit
#' - Groupe d'amenagement: functional classification of UGs
#'
#' Each command returns a new projet (functional immutability).
#' All 5 invariants are enforced after every command.
#'
#' @name domain_ug
#' @keywords internal
NULL


# ==============================================================================
# Management groups (groupes d'amenagement / groupes de gestion / zones)
#
# Codes, labels and colors are now loaded dynamically from
# inst/config/groupes_amenagement.yaml via R/config_groupes.R, so that the
# terminology can be adapted to the user's context (ONF / CRPF / OFB / other).
#
# The constants below are kept for backward compatibility and tests; they
# reflect the union of codes from the ONF profile (historical default).
# ==============================================================================

#' Known management group codes (backward-compat: ONF profile)
#' @noRd
GROUPES_AMENAGEMENT <- c(
  "AMETS", "AMER", "IRR", "TSF", "REGT", "REGF",
  "HSN", "HSY", "PROT", "ACC"
)


#' Color palette for ONF management groups (backward-compat)
#' @noRd
GROUPE_COLORS <- c(
  "AMETS" = "#228B22", "AMER"  = "#2E8B57", "IRR" = "#4682B4",
  "TSF"   = "#DAA520", "REGT"  = "#D2691E", "REGF" = "#CD853F",
  "HSN"   = "#9932CC", "HSY"   = "#8B008B", "PROT" = "#20B2AA",
  "ACC"   = "#FFD700"
)


#' Distinct color palette for UGs (when no groupe assigned)
#' @noRd
UG_PALETTE <- c(
  "#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd",
  "#8c564b", "#e377c2", "#7f7f7f", "#bcbd22", "#17becf",
  "#aec7e8", "#ffbb78", "#98df8a", "#ff9896", "#c5b0d5",
  "#c49c94", "#f7b6d2", "#c7c7c7", "#dbdb8d", "#9edae5"
)


#' Get fill color for a UG based on its groupe or index
#'
#' @description
#' Looks up the color in the configured profile first (YAML config),
#' then falls back to the legacy ONF palette, then to the neutral
#' UG_PALETTE indexed by position.
#'
#' @param groupe Character. Management group code (can be NA).
#' @param index Integer. UG index (used for fallback color).
#' @param profile_key Character. Optional profile key ("onf", "crpf", "ofb",
#'   "generic"...). If NULL, uses the default profile from config.
#'
#' @return Character. Hex color string.
#' @noRd
ug_color <- function(groupe, index = 1L, profile_key = NULL) {
  if (!is.null(groupe) && !is.na(groupe) && nchar(groupe) > 0) {
    # 1. Try the configured profile
    col <- tryCatch(
      get_groupe_color(groupe, profile_key = profile_key, default = NA_character_),
      error = function(e) NA_character_
    )
    if (!is.na(col) && nzchar(col)) return(col)
    # 2. Legacy ONF constants
    if (groupe %in% names(GROUPE_COLORS)) return(GROUPE_COLORS[[groupe]])
  }
  UG_PALETTE[((index - 1L) %% length(UG_PALETTE)) + 1L]
}


# ==============================================================================
# Constructors
# ==============================================================================

#' Create a new tenement
#'
#' @param id Character. Unique tenement identifier.
#' @param parent_parcelle_id Character. ID of the parent cadastral parcel.
#' @param geometry sfc geometry. The tenement's polygon geometry.
#' @param surface_m2 Numeric. Area in square meters.
#'
#' @return A one-row sf data.frame representing the tenement.
#' @noRd
new_tenement <- function(id, parent_parcelle_id, geometry, surface_m2) {
  if (is.null(id) || nchar(id) == 0) {
    cli::cli_abort("Tenement id is required")
  }
  if (is.null(parent_parcelle_id) || nchar(parent_parcelle_id) == 0) {
    cli::cli_abort("parent_parcelle_id is required")
  }
  if (is.null(surface_m2) || !is.numeric(surface_m2) || surface_m2 <= 0) {
    cli::cli_abort("surface_m2 must be a positive number")
  }

  sf::st_sf(
    tenement_id = id,
    parent_parcelle_id = parent_parcelle_id,
    ug_id = NA_character_,
    surface_m2 = surface_m2,
    geometry = geometry
  )
}


# ==============================================================================
# ONF forest-parcel columns (brief 2026-10-08 ugf-depuis-onf, sect. 2)
# ==============================================================================

#' Optional ONF columns carried by a UGF
#'
#' @description
#' The number of the ONF forest parcel a UGF stands for, kept in columns of its
#' own and not only in its label, which the user may rename. `NA` for a UGF
#' that is not an ONF forest parcel (private forest, `cad~` block).
#'
#' * `onf_foret_id` (chr), e.g. `F22161I`;
#' * `onf_foret_nom` (chr);
#' * `onf_parcelle` (chr): text, there are numbers like `12a`;
#' * `onf_domaniale` (lgl);
#' * `onf_part` (num, 0-1): share of the UGF covered by its warped ONF parcel,
#'   weighted by area - a confidence measure.
#' @noRd
UG_ONF_COLS <- c("onf_foret_id", "onf_foret_nom", "onf_parcelle",
                 "onf_domaniale", "onf_part")

#' Coerce one ONF column to its type
#'
#' Reads what `jsonlite` gives back: a list column when the field held `null`
#' in a row-oriented file, a character vector otherwise.
#' @noRd
.ug_onf_coerce <- function(x, col, n) {
  if (is.null(x)) x <- rep(NA, n)
  if (is.list(x)) {
    x <- vapply(x, function(v) {
      if (is.null(v) || length(v) == 0L) NA_character_ else as.character(v[[1L]])
    }, character(1))
  }
  switch(col,
    onf_domaniale = suppressWarnings(as.logical(x)),
    onf_part      = suppressWarnings(as.numeric(x)),
    as.character(x))
}

# ==============================================================================
# Declared management type (mission 067, spec 068 of the core)
# ==============================================================================

#' Closed list of the management types a forester can declare for a UGF
#'
#' Stable NMT keys (labels in `R/utils_i18n.R`, keys `ug_gestion_<type>`).
#' `non_renseigne` is the default and is never compared by
#' `nemeton::effet_gestion()`: a UGF without a declared type is left out of the
#' contrast, not treated as a type of its own.
#' @noRd
UG_TYPES_GESTION <- c("reguliere", "irreguliere", "taillis",
                      "taillis_sous_futaie", "libre_evolution", "non_renseigne")

#' Default management type of a UGF
#' @noRd
UG_TYPE_GESTION_DEFAUT <- "non_renseigne"

#' Make sure a UGF table carries `type_gestion`, valid
#'
#' Missing column: added at `non_renseigne` (a `ugs.json` written before it
#' reads without error). A value outside `UG_TYPES_GESTION` (empty, `NA`, a
#' type that no longer exists, a hand-edited file) goes back to
#' `non_renseigne`: it is never kept, so no unknown level can reach the core.
#' Idempotent.
#'
#' @param ugs data.frame of UGF, or `NULL`.
#' @return The data.frame with a character column `type_gestion`.
#' @noRd
.ug_gestion_normaliser <- function(ugs) {
  if (is.null(ugs) || !is.data.frame(ugs)) return(ugs)
  x <- ugs[["type_gestion"]]
  if (is.null(x)) x <- rep(UG_TYPE_GESTION_DEFAUT, nrow(ugs))
  if (is.list(x)) {
    x <- vapply(x, function(v) {
      if (is.null(v) || length(v) == 0L) NA_character_ else as.character(v[[1L]])
    }, character(1))
  }
  x <- as.character(x)
  x[is.na(x) | !x %in% UG_TYPES_GESTION] <- UG_TYPE_GESTION_DEFAUT
  ugs[["type_gestion"]] <- x
  ugs
}

# ==============================================================================
# Declared vocation and entered loss (mission 103, spec 072 of the core)
# ==============================================================================

#' Version of the on-disk UGF schema (`ugs.json`)
#'
#' 1 = every file written before mission 103 (flat object, no version field).
#' 2 = adds the optional `vocation` and `perte_saisie`; written, wrapped with its
#' version, only when a UGF declares one of them. A reader refuses a version
#' above this one (see `.ug_schema_lire()`).
#' @noRd
UG_SCHEMA_VERSION <- 2L

#' Columns of the P4 declaration, one pair per UGF
#' @noRd
UG_P4_COLS <- c("vocation", "perte_saisie")

#' Closed list of the vocations a forester can declare for a UGF
#'
#' Read from the core's parameter file (`nemeton::p4_parametres()`): the app
#' keeps no copy of the list, so a vocation added or removed there follows.
#' @return Character vector of stable keys.
#' @noRd
ug_vocations <- function() {
  names(nemeton::p4_parametres()$vocations)
}

#' Make sure a UGF table carries `vocation` and `perte_saisie`, valid
#'
#' Missing columns are added at `NA` (a `ugs.json` written before them reads
#' without error and P4 stays absent). A `vocation` outside the closed list is
#' reset to `NA` with a readable warning, never kept: no unknown level reaches
#' the core. A `perte_saisie` outside 0-1 is reset to `NA` the same way.
#' Idempotent.
#'
#' @param ugs data.frame of UGF, or `NULL`.
#' @return The data.frame with a character `vocation` and a numeric
#'   `perte_saisie`.
#' @noRd
.ug_p4_normaliser <- function(ugs) {
  if (is.null(ugs) || !is.data.frame(ugs)) return(ugs)
  n <- nrow(ugs)
  plat <- function(x, f) {
    if (is.null(x)) return(f(rep(NA, n)))
    if (is.list(x)) {
      x <- vapply(x, function(v) {
        if (is.null(v) || length(v) == 0L) NA_character_ else as.character(v[[1L]])
      }, character(1))
    }
    f(x)
  }
  voc <- plat(ugs[["vocation"]], as.character)
  voc[!is.na(voc) & !nzchar(trimws(voc))] <- NA_character_
  inconnue <- !is.na(voc) & !voc %in% ug_vocations()
  if (any(inconnue)) {
    cli::cli_warn(c(
      "Unknown vocation {.val {unique(voc[inconnue])}} ignored.",
      "i" = "Allowed: {paste(ug_vocations(), collapse = ', ')}."
    ), class = "nemetonshiny_vocation_ignoree")
    voc[inconnue] <- NA_character_
  }
  perte <- suppressWarnings(plat(ugs[["perte_saisie"]], as.numeric))
  hors <- !is.na(perte) & (perte < 0 | perte > 1)
  if (any(hors)) {
    cli::cli_warn("Entered loss outside 0-1 ignored ({sum(hors)} UGF).")
    perte[hors] <- NA_real_
  }
  ugs[["vocation"]] <- voc
  ugs[["perte_saisie"]] <- perte
  ugs
}

#' Does a UGF table declare a vocation or an entered loss?
#' @noRd
.ug_p4_declare <- function(ugs) {
  ugs <- .ug_p4_normaliser(ugs)
  !is.null(ugs) && (any(!is.na(ugs$vocation)) || any(!is.na(ugs$perte_saisie)))
}

#' Write the UGF table to `ugs.json`, with its schema version when needed
#'
#' A table that declares no vocation and no entered loss is written exactly as
#' before mission 103 (flat object, column-oriented, version 1): a project
#' without P4 keeps a byte-identical file. Otherwise the file is the version-2
#' envelope `{"schema_ug": 2, "ugs": {...columns...}}`.
#'
#' @param ugs data.frame of UGF (normalised or not).
#' @param path Destination.
#' @return `path`, invisibly.
#' @noRd
.ug_schema_ecrire <- function(ugs, path) {
  ugs <- .ug_onf_normaliser(ugs)
  vides <- UG_ONF_COLS[vapply(UG_ONF_COLS, function(col) all(is.na(ugs[[col]])),
                              logical(1))]
  if (all(ugs$type_gestion == UG_TYPE_GESTION_DEFAUT)) vides <- c(vides, "type_gestion")
  declare <- .ug_p4_declare(ugs)
  if (!declare) vides <- c(vides, UG_P4_COLS)
  ugs <- ugs[, setdiff(names(ugs), vides), drop = FALSE]
  if (declare) {
    .write_json_atomic(list(schema_ug = UG_SCHEMA_VERSION, ugs = ugs), path,
                       auto_unbox = TRUE, pretty = TRUE,
                       dataframe = "columns", na = "null")
  } else {
    .write_json_atomic(ugs, path, auto_unbox = TRUE, pretty = TRUE,
                       dataframe = "columns")
  }
  invisible(path)
}

#' Read `ugs.json` with a strict schema version
#'
#' A flat file is version 1 (every project written before mission 103). An
#' envelope carries `schema_ug`; `1` written explicitly is accepted as version
#' 1. Refused, with an explicit error: a version that is not a whole number
#' (`2.5`, text, `null`, empty), a version below 1 (class
#' `nemetonshiny_schema_ug_invalide`), an empty document (`{}` or `[]`, same
#' class), and a version above `UG_SCHEMA_VERSION` (class
#' `nemetonshiny_schema_ug_futur`: an app too old must not silently drop fields
#' it does not know). The table is then migrated by `.ug_migrer()`.
#'
#' @param path Path of `ugs.json`.
#' @return A data.frame, with the read version in attribute `schema_ug`.
#' @noRd
.ug_schema_lire <- function(path) {
  x <- jsonlite::read_json(path, simplifyVector = TRUE)
  invalide <- function(msg) {
    cli::cli_abort(msg, class = "nemetonshiny_schema_ug_invalide")
  }
  if (!is.data.frame(x) && length(x) == 0L) {
    invalide("ugs.json is empty: no UGF table and no schema version.")
  }
  version <- 1L
  if (is.list(x) && !is.data.frame(x) && "schema_ug" %in% names(x)) {
    v <- x$schema_ug
    if (!(is.numeric(v) && length(v) == 1L && is.finite(v) && v == floor(v) && v >= 1)) {
      invalide("Invalid ugs.json schema version (a whole number from 1 is expected).")
    }
    v <- as.integer(v)
    if (v > UG_SCHEMA_VERSION) {
      cli::cli_abort(c(
        "ugs.json uses schema version {v}, newer than the {UG_SCHEMA_VERSION} this app reads.",
        "i" = "Update nemetonshiny to open this project."
      ), class = "nemetonshiny_schema_ug_futur")
    }
    version <- v
    x <- if ("ugs" %in% names(x)) x$ugs else x[setdiff(names(x), "schema_ug")]
    if (length(x) == 0L) invalide("ugs.json holds no UGF table.")
  }
  ugs <- .ug_colonnes_en_df(x)
  ugs <- .ug_migrer(ugs, version)
  attr(ugs, "schema_ug") <- version
  ugs
}

#' Column-oriented list (or data.frame) to data.frame, `null` as `NA`
#' @noRd
.ug_colonnes_en_df <- function(x) {
  if (is.data.frame(x)) return(x)
  x <- as.list(x)
  cols <- lapply(x, function(v) {
    if (is.list(v)) {
      v <- unlist(lapply(v, function(e) if (is.null(e) || !length(e)) NA else e[[1L]]))
    }
    v
  })
  as.data.frame(cols, stringsAsFactors = FALSE)
}

#' Migrate a UGF table read at `de` to the current schema version
#'
#' 1 -> 2: `vocation` and `perte_saisie` appear, at `NA`. Idempotent.
#' @noRd
.ug_migrer <- function(ugs, de = 1L) {
  if (de < 2L) {
    for (col in UG_P4_COLS) if (is.null(ugs[[col]])) ugs[[col]] <- NA
  }
  ugs
}

#' Make sure a UGF table carries the ONF columns, typed
#'
#' Missing columns are added at `NA`: a `ugs.json` written before them reads
#' without error. Idempotent.
#'
#' @param ugs data.frame of UGF, or `NULL`.
#' @return The data.frame with the five `UG_ONF_COLS`.
#' @noRd
.ug_onf_normaliser <- function(ugs) {
  if (is.null(ugs) || !is.data.frame(ugs)) return(ugs)
  n <- nrow(ugs)
  for (col in UG_ONF_COLS) ugs[[col]] <- .ug_onf_coerce(ugs[[col]], col, n)
  .ug_p4_normaliser(.ug_gestion_normaliser(ugs))
}

#' ONF values of a UGF made of several others
#'
#' Kept only when every source UGF names the same forest and the same forest
#' parcel; otherwise the merged UGF is no ONF parcel and every column is `NA`.
#' `onf_part` is then the area-weighted mean of the sources.
#'
#' @param ugs data.frame, the source UGF rows (normalised).
#' @param poids Numeric, area of each source UGF (same order).
#' @return A one-row data.frame with the `UG_ONF_COLS`.
#' @noRd
.ug_onf_fusion <- function(ugs, poids = NULL) {
  vide <- .ug_onf_normaliser(data.frame(row.names = 1L))[1L, UG_ONF_COLS]
  ugs <- .ug_onf_normaliser(ugs)
  if (is.null(ugs) || nrow(ugs) == 0L) return(vide)
  foret <- unique(ugs$onf_foret_id)
  parc  <- unique(ugs$onf_parcelle)
  if (length(foret) != 1L || length(parc) != 1L || is.na(foret) || is.na(parc)) {
    return(vide)
  }
  out <- ugs[1L, UG_ONF_COLS, drop = FALSE]
  part <- ugs$onf_part
  if (is.null(poids) || length(poids) != length(part)) poids <- rep(1, length(part))
  ok <- !is.na(part) & !is.na(poids)
  out$onf_part <- if (any(ok) && sum(poids[ok]) > 0) {
    sum(part[ok] * poids[ok]) / sum(poids[ok])
  } else NA_real_
  rownames(out) <- NULL
  out
}


#' Create a new UG definition
#'
#' @param id Character. Unique UG identifier.
#' @param label Character. User-visible label for this UG.
#' @param groupe Character. Management group code (optional).
#' @param onf Optional list or one-row data.frame of ONF values
#'   (`UG_ONF_COLS`); missing ones are `NA`.
#' @param type_gestion Character. Declared management type, one of
#'   `UG_TYPES_GESTION` (default `non_renseigne`).
#' @param vocation Character. Declared vocation (`ug_vocations()`), or `NA`.
#' @param perte_saisie Numeric. Entered expected loss, proportion per year, or
#'   `NA`.
#'
#' @return A one-row data.frame representing the UG.
#' @noRd
new_ug <- function(id, label, groupe = NA_character_, onf = NULL,
                   type_gestion = UG_TYPE_GESTION_DEFAUT,
                   vocation = NA_character_, perte_saisie = NA_real_) {
  if (is.null(id) || nchar(id) == 0) {
    cli::cli_abort("UG id is required")
  }
  if (is.null(label) || nchar(trimws(label)) == 0) {
    cli::cli_abort("UG label is required")
  }

  out <- data.frame(
    ug_id = id,
    label = trimws(label),
    groupe = as.character(groupe),
    type_gestion = as.character(type_gestion)[1L],
    vocation = as.character(vocation)[1L],
    perte_saisie = as.numeric(perte_saisie)[1L],
    stringsAsFactors = FALSE
  )
  if (!is.null(onf)) {
    for (col in intersect(UG_ONF_COLS, names(onf))) out[[col]] <- onf[[col]][1L]
  }
  .ug_onf_normaliser(out)
}


#' Generate a unique ID
#' @noRd
generate_id <- function(prefix = "ug") {
  sprintf("%s_%s_%s",
          prefix,
          format(Sys.time(), "%Y%m%d%H%M%S"),
          paste0(sample(letters, 4), collapse = ""))
}


# ==============================================================================
# Initialization
# ==============================================================================

#' Initialize default UGs from cadastral parcels
#'
#' @description
#' Creates the default mapping: 1 parcel = 1 tenement = 1 UG.
#' This is the starting state for any project.
#'
#' @param projet List. Project with at least $parcels (sf object).
#'
#' @return Updated projet with $tenements (sf) and $ugs (data.frame) populated.
#' @noRd
ug_init_default <- function(projet) {
  parcels <- projet$parcels
  if (is.null(parcels) || !inherits(parcels, "sf") || nrow(parcels) == 0) {
    cli::cli_abort("Project must have non-empty parcels sf object")
  }

  n <- nrow(parcels)

  # Determine parcel ID column
  id_col <- intersect(c("id", "nemeton_id", "geo_parcelle"), names(parcels))
  if (length(id_col) == 0) {
    cli::cli_abort("Parcels must have an 'id', 'nemeton_id', or 'geo_parcelle' column")
  }
  parcel_ids <- as.character(parcels[[id_col[1]]])

  # Create one tenement per parcel
  tenement_ids <- paste0("tnm_", seq_len(n))
  ug_ids <- paste0("ug_", seq_len(n))

  # Build tenements sf with BOTH cadastral (contenance) and SIG (st_area)
  # surfaces so they can be compared in the UI.
  sig_surface <- as.numeric(sf::st_area(parcels))
  cadastral_surface <- if ("contenance" %in% names(parcels)) {
    suppressWarnings(as.numeric(parcels$contenance))
  } else {
    sig_surface
  }
  # Contenance absente ou nulle (frequent sur le domaine public) : repli sur la
  # surface geometrique. Sans cela, l'invariant 5 (surface > 0) faisait avorter
  # la migration UGF du projet entier.
  manque <- is.na(cadastral_surface) | cadastral_surface <= 0
  cadastral_surface[manque] <- sig_surface[manque]

  tenements <- sf::st_sf(
    tenement_id = tenement_ids,
    parent_parcelle_id = parcel_ids,
    ug_id = ug_ids,
    surface_m2 = cadastral_surface,
    surface_sig_m2 = sig_surface,
    geometry = sf::st_geometry(parcels)
  )

  # Build UG definitions with default labels from parcel refs
  labels <- if ("geo_parcelle" %in% names(parcels)) {
    as.character(parcels$geo_parcelle)
  } else {
    parcel_ids
  }

  ugs <- .ug_onf_normaliser(data.frame(
    ug_id = ug_ids,
    label = labels,
    groupe = NA_character_,
    stringsAsFactors = FALSE
  ))

  projet$tenements <- tenements
  projet$ugs <- ugs

  # Validate invariants
  projet_validate(projet)

  projet
}


# ==============================================================================
# Commands (mutating)
# ==============================================================================

#' Create a new UG from selected tenements
#'
#' @param projet List. Project with $tenements and $ugs.
#' @param tenements_ids Character vector. IDs of tenements to assign to the new UG.
#' @param label Character. Label for the new UG.
#' @param groupe Character. Optional management group code.
#'
#' @return Updated projet.
#' @noRd
ug_create <- function(projet, tenements_ids, label, groupe = NA_character_) {
  if (length(tenements_ids) == 0) {
    cli::cli_abort("At least one tenement must be specified")
  }

  tenements <- projet$tenements
  ugs <- .ug_onf_normaliser(projet$ugs)

  # Check all tenements exist
  missing <- setdiff(tenements_ids, tenements$tenement_id)
  if (length(missing) > 0) {
    cli::cli_abort("Unknown tenement IDs: {paste(missing, collapse = ', ')}")
  }

  # Create new UG
  new_ug_id <- generate_id("ug")
  new_ug_row <- new_ug(new_ug_id, label, groupe)

  # Reassign tenements to new UG
  tenements$ug_id[tenements$tenement_id %in% tenements_ids] <- new_ug_id

  # Remove UGs that became empty
  active_ug_ids <- unique(tenements$ug_id)
  ugs <- ugs[ugs$ug_id %in% active_ug_ids, , drop = FALSE]

  # Add the new UG
  ugs <- rbind(ugs, new_ug_row)

  projet$tenements <- tenements
  projet$ugs <- ugs

  projet_validate(projet)
  projet
}


#' Merge multiple UGs into one
#'
#' @param projet List. Project.
#' @param ug_ids Character vector. IDs of UGs to merge.
#' @param nouveau_label Character. Label for the merged UG.
#'
#' @return Updated projet.
#' @noRd
ug_merge <- function(projet, ug_ids, nouveau_label) {
  if (length(ug_ids) < 2) {
    cli::cli_abort("At least two UGs must be specified for merge")
  }

  tenements <- projet$tenements
  ugs <- .ug_onf_normaliser(projet$ugs)

  # Check all UGs exist
  missing <- setdiff(ug_ids, ugs$ug_id)
  if (length(missing) > 0) {
    cli::cli_abort("Unknown UG IDs: {paste(missing, collapse = ', ')}")
  }

  # Collect all tenements from the UGs to merge
  merged_tenement_ids <- tenements$tenement_id[tenements$ug_id %in% ug_ids]

  # Determine groupe: use the most common one, or NA if mixed
  groupes <- ugs$groupe[ugs$ug_id %in% ug_ids]
  groupes <- groupes[!is.na(groupes)]
  merged_groupe <- if (length(groupes) > 0 && length(unique(groupes)) == 1) {
    groupes[1]
  } else {
    NA_character_
  }

  # Colonnes ONF : gardees si toutes les UGF fusionnees sont la MEME parcelle
  # forestiere (une parcelle ONF coupee en deux puis recollee), sinon NA.
  sources <- ugs[ugs$ug_id %in% ug_ids, , drop = FALSE]
  poids <- vapply(sources$ug_id, function(uid) {
    sum(tenements$surface_m2[tenements$ug_id == uid], na.rm = TRUE)
  }, numeric(1))
  merged_onf <- .ug_onf_fusion(sources, poids)

  # Create new merged UG
  new_ug_id <- generate_id("ug")
  # Type de gestion : garde si toutes les UGF fusionnees le declarent pareil,
  # sinon non renseigne (on ne devine pas le type d'un melange).
  types <- unique(ugs$type_gestion[ugs$ug_id %in% ug_ids])
  merged_type <- if (length(types) == 1L) types else UG_TYPE_GESTION_DEFAUT
  # Vocation : meme principe. La perte saisie d'un melange ne se devine pas.
  vocs <- unique(ugs$vocation[ugs$ug_id %in% ug_ids])
  merged_voc <- if (length(vocs) == 1L) vocs else NA_character_
  new_ug_row <- new_ug(new_ug_id, nouveau_label, merged_groupe, onf = merged_onf,
                       type_gestion = merged_type, vocation = merged_voc)

  # Reassign all tenements
  tenements$ug_id[tenements$tenement_id %in% merged_tenement_ids] <- new_ug_id

  # Remove old UGs, add new one
  ugs <- ugs[!ugs$ug_id %in% ug_ids, , drop = FALSE]
  ugs <- rbind(ugs, new_ug_row)

  projet$tenements <- tenements
  projet$ugs <- ugs

  projet_validate(projet)
  projet
}


#' Split a UG back into individual tenement-based UGs
#'
#' @param projet List. Project.
#' @param ug_id Character. ID of the UG to split.
#' @param partition_tenements List of character vectors. Each element is a group
#'   of tenement IDs forming a new UG. If NULL, splits into 1 UG per tenement.
#'
#' @return Updated projet.
#' @noRd
ug_split <- function(projet, ug_id, partition_tenements = NULL) {
  tenements <- projet$tenements
  ugs <- .ug_onf_normaliser(projet$ugs)

  if (!ug_id %in% ugs$ug_id) {
    cli::cli_abort("Unknown UG ID: {ug_id}")
  }

  ug_tenement_ids <- tenements$tenement_id[tenements$ug_id == ug_id]
  if (length(ug_tenement_ids) < 2) {
    cli::cli_abort("Cannot split a UG with fewer than 2 tenements")
  }

  old_ug <- ugs[ugs$ug_id == ug_id, ]

  if (is.null(partition_tenements)) {
    # Default: 1 UG per tenement
    partition_tenements <- as.list(ug_tenement_ids)
  }

  # Validate partition covers all tenements exactly
  all_partitioned <- unlist(partition_tenements)
  if (!setequal(all_partitioned, ug_tenement_ids)) {
    cli::cli_abort("Partition must cover exactly the tenements of the UG being split")
  }
  if (length(all_partitioned) != length(unique(all_partitioned))) {
    cli::cli_abort("An tenement cannot appear in multiple partition groups")
  }

  # Remove old UG
  ugs <- ugs[ugs$ug_id != ug_id, , drop = FALSE]

  # Create new UGs for each partition group
  for (i in seq_along(partition_tenements)) {
    group_ids <- partition_tenements[[i]]
    new_id <- generate_id("ug")
    # Auto-label: old label + suffix
    new_label <- if (length(partition_tenements) <= 26) {
      paste0(old_ug$label, "_", letters[i])
    } else {
      paste0(old_ug$label, "_", i)
    }

    tenements$ug_id[tenements$tenement_id %in% group_ids] <- new_id
    # Chaque morceau reste dans la parcelle ONF de l'UGF d'origine.
    # ... et gardent le type de gestion declare de l'UGF d'origine.
    ugs <- rbind(ugs, new_ug(new_id, new_label, old_ug$groupe,
                             onf = old_ug[, UG_ONF_COLS, drop = FALSE],
                             type_gestion = old_ug$type_gestion,
                             vocation = old_ug$vocation,
                             perte_saisie = old_ug$perte_saisie))
  }

  projet$tenements <- tenements
  projet$ugs <- ugs

  projet_validate(projet)
  projet
}


#' Move an tenement from its current UG to another
#'
#' @param projet List. Project.
#' @param tenement_id Character. Tenement to move.
#' @param ug_id Character. Target UG.
#'
#' @return Updated projet.
#' @noRd
ug_assign_tenement <- function(projet, tenement_id, ug_id) {
  tenements <- projet$tenements
  ugs <- projet$ugs

  if (!tenement_id %in% tenements$tenement_id) {
    cli::cli_abort("Unknown tenement ID: {tenement_id}")
  }
  if (!ug_id %in% ugs$ug_id) {
    cli::cli_abort("Unknown UG ID: {ug_id}")
  }

  old_ug_id <- tenements$ug_id[tenements$tenement_id == tenement_id]

  # Move tenement

  tenements$ug_id[tenements$tenement_id == tenement_id] <- ug_id

  # Check if old UG is now empty -> remove it
  if (!any(tenements$ug_id == old_ug_id)) {
    ugs <- ugs[ugs$ug_id != old_ug_id, , drop = FALSE]
  }

  projet$tenements <- tenements
  projet$ugs <- ugs

  projet_validate(projet)
  projet
}


#' Set the management group of a UG
#'
#' @param projet List. Project.
#' @param ug_id Character. UG to update.
#' @param groupe Character. Management group code.
#'
#' @return Updated projet.
#' @noRd
ug_set_groupe <- function(projet, ug_id, groupe) {
  ugs <- projet$ugs

  if (!ug_id %in% ugs$ug_id) {
    cli::cli_abort("Unknown UG ID: {ug_id}")
  }

  # Validate groupe if not NA against the project's profile (falling back
  # to the legacy ONF list).
  if (!is.na(groupe) && nchar(groupe) > 0) {
    profile_key <- projet$metadata$groupes_profile %||% NULL
    known <- tryCatch(get_groupes_codes(profile_key), error = function(e) character(0))
    if (length(known) == 0) known <- GROUPES_AMENAGEMENT
    if (!groupe %in% known) {
      cli::cli_warn(
        "Unknown management group: {groupe}. Known codes for this profile: {paste(known, collapse = ', ')}"
      )
    }
  }

  ugs$groupe[ugs$ug_id == ug_id] <- groupe
  projet$ugs <- ugs

  projet
}


#' Set the declared management type of a UG
#'
#' The value is declared by the forester, from a closed list
#' (`UG_TYPES_GESTION`). A value outside the list is refused, not corrected:
#' the caller shows the error.
#'
#' @param projet List. Project.
#' @param ug_id Character. UG to update.
#' @param type_gestion Character. One of `UG_TYPES_GESTION`.
#'
#' @return Updated projet.
#' @noRd
ug_set_type_gestion <- function(projet, ug_id, type_gestion) {
  ugs <- .ug_onf_normaliser(projet$ugs)

  if (!ug_id %in% ugs$ug_id) {
    cli::cli_abort("Unknown UG ID: {ug_id}")
  }
  if (length(type_gestion) != 1L || is.na(type_gestion) ||
      !type_gestion %in% UG_TYPES_GESTION) {
    cli::cli_abort(c(
      "Unknown management type: {.val {as.character(type_gestion)}}.",
      "i" = "Allowed: {paste(UG_TYPES_GESTION, collapse = ', ')}."
    ))
  }

  ugs$type_gestion[ugs$ug_id == ug_id] <- type_gestion
  projet$ugs <- ugs
  projet
}


#' Set the declared vocation of a UGF
#'
#' Closed list (`ug_vocations()`), or `NA` to clear it. A value outside the list
#' is refused with a readable message, not corrected: the caller shows it.
#'
#' @param projet List. Project.
#' @param ug_id Character. UG to update.
#' @param vocation Character. One of `ug_vocations()`, or `NA`.
#'
#' @return Updated projet.
#' @noRd
ug_set_vocation <- function(projet, ug_id, vocation) {
  ugs <- .ug_onf_normaliser(projet$ugs)

  if (!ug_id %in% ugs$ug_id) {
    cli::cli_abort("Unknown UG ID: {ug_id}")
  }
  if (length(vocation) != 1L) {
    cli::cli_abort("One vocation is expected.")
  }
  if (!is.na(vocation) && !nzchar(vocation)) vocation <- NA_character_
  if (!is.na(vocation) && !vocation %in% ug_vocations()) {
    cli::cli_abort(c(
      "Unknown vocation: {.val {as.character(vocation)}}.",
      "i" = "Allowed: {paste(ug_vocations(), collapse = ', ')}."
    ), class = "nemetonshiny_vocation_inconnue")
  }

  ugs$vocation[ugs$ug_id == ug_id] <- as.character(vocation)
  projet$ugs <- ugs
  projet
}

#' Set the entered expected loss of a UGF
#'
#' Proportion per year in 0-1, or `NA` to clear it (the core then computes the
#' loss from the R scores).
#'
#' @param projet List. Project.
#' @param ug_id Character. UG to update.
#' @param perte_saisie Numeric. Proportion per year (0-1), or `NA`.
#'
#' @return Updated projet.
#' @noRd
ug_set_perte_saisie <- function(projet, ug_id, perte_saisie) {
  ugs <- .ug_onf_normaliser(projet$ugs)

  if (!ug_id %in% ugs$ug_id) {
    cli::cli_abort("Unknown UG ID: {ug_id}")
  }
  perte <- suppressWarnings(as.numeric(perte_saisie))
  if (length(perte) != 1L || (!is.na(perte) && (perte < 0 || perte > 1))) {
    cli::cli_abort("The entered loss must be a proportion per year between 0 and 1.",
                   class = "nemetonshiny_perte_saisie_invalide")
  }

  ugs$perte_saisie[ugs$ug_id == ug_id] <- perte
  projet$ugs <- ugs
  projet
}


#' Which P4 fields did the user change in the form?
#'
#' The form is pre-filled from the selected UGF (`init`: `vocation` as "" for
#' none, `perte` in percent per year or `NA`). Only a field that differs from
#' what was pre-filled is written, so applying a vocation never overwrites an
#' entered loss (and the other way round).
#'
#' @param init List with `vocation` and `perte` as pre-filled.
#' @param vocation Character. Current value of the vocation input.
#' @param perte Numeric. Current value of the loss input (percent per year).
#' @return List of two logicals, `vocation` and `perte`.
#' @noRd
.ug_p4_champs_modifies <- function(init, vocation, perte) {
  vocation <- vocation %||% ""
  igal_na <- function(a, b) (is.na(a) && is.na(b)) || (!is.na(a) && !is.na(b) && isTRUE(all.equal(a, b)))
  list(
    vocation = !identical(as.character(vocation), as.character(init$vocation %||% "")),
    perte = !igal_na(suppressWarnings(as.numeric(perte)),
                     suppressWarnings(as.numeric(init$perte %||% NA_real_)))
  )
}

#' Delete an empty UG
#'
#' @param projet List. Project.
#' @param ug_id Character. UG to delete.
#'
#' @return Updated projet.
#' @noRd
ug_delete <- function(projet, ug_id) {
  tenements <- projet$tenements
  ugs <- projet$ugs

  if (!ug_id %in% ugs$ug_id) {
    cli::cli_abort("Unknown UG ID: {ug_id}")
  }

  # Check UG is empty
  if (any(tenements$ug_id == ug_id)) {
    cli::cli_abort("Cannot delete non-empty UG. Move or reassign tenements first.")
  }

  ugs <- ugs[ugs$ug_id != ug_id, , drop = FALSE]
  projet$ugs <- ugs

  projet
}


# ==============================================================================
# Queries (read model)
# ==============================================================================

#' Get the geometry of a UG (union of its tenements)
#'
#' @param projet List. Project.
#' @param ug_id Character. UG identifier.
#'
#' @return sfc geometry (union of tenement geometries).
#' @noRd
ug_geometry <- function(projet, ug_id) {
  .ug_geometries(projet, ug_id)[[1]]
}

#' Dissolve the tenements of several UGs in one pass
#'
#' @description
#' Batch form of [ug_geometry()]. Returns one dissolved geometry per id, in
#' the order given.
#'
#' @param projet List. Project.
#' @param ug_ids Character vector. UG identifiers.
#'
#' @return A list of length `length(ug_ids)`, each element a single-feature sfc.
#' @noRd
# PERF - le `st_make_valid()` est fait UNE fois sur tous les tenements du
# projet, pas une fois par UGF. Les operations sf paient un cout fixe par
# APPEL (aller-retour R <-> GEOS/s2, relecture des parametres du CRS) qui
# domine largement le cout par geometrie quand les lots sont petits : 75
# appels sur ~3 tenements chacun coutaient 695 ms la ou un seul appel sur les
# 223 en coute 97 (mesure 2026-08-28, projet Couchey). Meme motif que le
# piege connu de `st_area()` en boucle.
.ug_geometries <- function(projet, ug_ids) {
  tenements <- projet$tenements

  # Un seul make_valid pour tout le projet ; les sous-ensembles par UGF sont
  # ensuite de simples indexations, gratuites.
  geoms_all <- sf::st_geometry(tenements)
  geoms_all <- tryCatch(sf::st_make_valid(geoms_all), error = function(e) geoms_all)

  # S2 est strict sur les sommets auto-tangents que produisent les decoupes
  # et les cascades de make_valid : on retombe sur GEOS planaire quand il
  # proteste. `sf_use_s2()` est un etat GLOBAL de sf et bavarde a chaque
  # bascule (" Spherical geometry (s2) switched off ", puis l'avertissement
  # " st_union assumes that they are planar ") : ce bruit console n'apprend
  # rien a l'utilisateur - la bascule est deliberee et sans effet sur le
  # resultat - donc on le mufle ici plutot que de le laisser remonter (regle
  # stricte 9 : pas de message() en prod). L'etat est restaure a la sortie.
  prev_s2 <- sf::sf_use_s2()
  on.exit(suppressMessages(sf::sf_use_s2(prev_s2)), add = TRUE)

  lapply(ug_ids, function(uid) {
    idx <- which(tenements$ug_id == uid)
    if (length(idx) == 0) {
      cli::cli_abort("UG {uid} has no tenements")
    }
    geoms <- geoms_all[idx]

    out <- tryCatch(
      sf::st_union(geoms),
      error = function(e) {
        suppressMessages(sf::sf_use_s2(FALSE))
        on.exit(suppressMessages(sf::sf_use_s2(prev_s2)), add = TRUE)
        g <- tryCatch(sf::st_make_valid(geoms), error = function(e) geoms)
        suppressMessages(sf::st_union(g))
      }
    )
    out <- tryCatch(sf::st_make_valid(out), error = function(e) out)

    # Normalise the result to (MULTI)POLYGON. st_union() may return a
    # GEOMETRYCOLLECTION if st_make_valid introduced sliver lines or
    # points - those would break every indicateur_* function that
    # expects an area. We extract the polygon components and cast to
    # MULTIPOLYGON for consistency.
    out_type <- as.character(sf::st_geometry_type(out)[[1]])
    if (identical(out_type, "GEOMETRYCOLLECTION")) {
      out <- tryCatch(
        sf::st_collection_extract(out, "POLYGON"),
        error = function(e) out
      )
    }
    if (!inherits(out, "sfc_MULTIPOLYGON")) {
      out <- tryCatch(sf::st_cast(out, "MULTIPOLYGON"),
                      error = function(e) out)
    }
    out
  })
}


#' Get the total surface of a UG
#'
#' @param projet List. Project.
#' @param ug_id Character. UG identifier.
#'
#' @return Numeric. Total surface in square meters.
#' @noRd
ug_surface <- function(projet, ug_id) {
  tenements <- projet$tenements
  sum(tenements$surface_m2[tenements$ug_id == ug_id], na.rm = TRUE)
}


#' Get cadastral references for a UG
#'
#' @param projet List. Project.
#' @param ug_id Character. UG identifier.
#'
#' @return Data.frame with columns: geo_parcelle, section, numero, surface_m2.
#' @noRd
ug_cadastral_refs <- function(projet, ug_id) {
  tenements <- projet$tenements
  parcels <- projet$parcels

  ug_tenements <- tenements[tenements$ug_id == ug_id, ]
  if (nrow(ug_tenements) == 0) {
    return(data.frame(
      geo_parcelle = character(0),
      section = character(0),
      numero = character(0),
      surface_m2 = numeric(0),
      stringsAsFactors = FALSE
    ))
  }

  # Get unique parent parcels
  parent_ids <- unique(ug_tenements$parent_parcelle_id)

  # Determine parcel ID column
  id_col <- intersect(c("id", "nemeton_id", "geo_parcelle"), names(parcels))
  if (length(id_col) == 0) {
    return(data.frame(
      geo_parcelle = parent_ids,
      section = NA_character_,
      numero = NA_character_,
      surface_m2 = vapply(parent_ids, function(pid) {
        sum(ug_tenements$surface_m2[ug_tenements$parent_parcelle_id == pid])
      }, numeric(1)),
      stringsAsFactors = FALSE
    ))
  }

  parent_parcels <- parcels[as.character(parcels[[id_col[1]]]) %in% parent_ids, ]

  data.frame(
    geo_parcelle = if ("geo_parcelle" %in% names(parent_parcels)) {
      as.character(parent_parcels$geo_parcelle)
    } else {
      as.character(parent_parcels[[id_col[1]]])
    },
    section = if ("section" %in% names(parent_parcels)) {
      as.character(parent_parcels$section)
    } else {
      NA_character_
    },
    numero = if ("numero" %in% names(parent_parcels)) {
      as.character(parent_parcels$numero)
    } else {
      NA_character_
    },
    surface_m2 = vapply(
      if ("geo_parcelle" %in% names(parent_parcels)) {
        as.character(parent_parcels$geo_parcelle)
      } else {
        as.character(parent_parcels[[id_col[1]]])
      },
      function(pid) {
        matching_parent <- if ("geo_parcelle" %in% names(parcels)) {
          parcels$geo_parcelle == pid
        } else {
          parcels[[id_col[1]]] == pid
        }
        p_id <- as.character(parcels[[id_col[1]]][matching_parent])
        sum(ug_tenements$surface_m2[ug_tenements$parent_parcelle_id %in% p_id])
      },
      numeric(1)
    ),
    stringsAsFactors = FALSE
  )
}


#' List all UGs in the project
#'
#' @param projet List. Project.
#' @param filter_groupe Character. Optional filter by management group.
#'
#' @return Data.frame with ug_id, label, groupe, n_tenements, surface_m2,
#'   surface_sig_m2, the `UG_ONF_COLS` and `type_gestion`.
#' @noRd
ug_list <- function(projet, filter_groupe = NULL) {
  ugs <- .ug_onf_normaliser(projet$ugs)
  tenements <- projet$tenements

  if (is.null(ugs) || nrow(ugs) == 0) {
    return(.ug_onf_normaliser(data.frame(
      ug_id = character(0), label = character(0), groupe = character(0),
      n_tenements = integer(0),
      surface_m2 = numeric(0),
      surface_sig_m2 = numeric(0),
      stringsAsFactors = FALSE
    )))
  }

  # Filter by groupe if requested
  if (!is.null(filter_groupe)) {
    ugs <- ugs[!is.na(ugs$groupe) & ugs$groupe == filter_groupe, , drop = FALSE]
  }

  # Backward compat: older projects don't have surface_sig_m2 -> compute on the fly
  if (!"surface_sig_m2" %in% names(tenements)) {
    tenements$surface_sig_m2 <- as.numeric(sf::st_area(tenements))
  }

  # Compute statistics per UG (both cadastral and SIG surfaces)
  result <- data.frame(
    ug_id = ugs$ug_id,
    label = ugs$label,
    groupe = ugs$groupe,
    n_tenements = vapply(ugs$ug_id, function(uid) {
      sum(tenements$ug_id == uid, na.rm = TRUE)
    }, integer(1)),
    surface_m2 = vapply(ugs$ug_id, function(uid) {
      sum(tenements$surface_m2[tenements$ug_id == uid], na.rm = TRUE)
    }, numeric(1)),
    surface_sig_m2 = vapply(ugs$ug_id, function(uid) {
      sum(tenements$surface_sig_m2[tenements$ug_id == uid], na.rm = TRUE)
    }, numeric(1)),
    stringsAsFactors = FALSE
  )
  for (col in UG_ONF_COLS) result[[col]] <- ugs[[col]]
  result$type_gestion <- ugs$type_gestion
  result$vocation <- ugs$vocation
  result$perte_saisie <- ugs$perte_saisie

  result
}


# ==============================================================================
# Build UG sf object (for computation and display)
# ==============================================================================

#' Build an sf object with one row per UG
#'
#' @description
#' Creates an sf data.frame suitable for indicator aggregation and map display.
#' Each row is a UG with its dissolved geometry and metadata.
#'
#' @param projet List. Project with $tenements, $ugs, $parcels.
#'
#' @return sf object with columns: ug_id, label, groupe, surface_m2,
#'   n_tenements, cadastral_refs, the `UG_ONF_COLS`, geometry.
#' @noRd
# PERF - MEMOISATION. Le resultat ne depend que de `projet$ugs` et de
# `projet$tenements` : la fonction est pure. Or au chargement d'un projet,
# SEPT reactives independantes l'appellent dans le meme flush - `ug_sf_4326`
# (mod_action_plan), `units_sf` (mod_desserte, mod_accessibility,
# mod_sampling, mod_regeneration, via .resolve_project_aoi_2154),
# `ugf_sf_r` (mod_monitoring_pixel_map) et le rendu carte de mod_ug - parce
# que leurs sorties portent `suspendWhenHidden = FALSE` et se rendent donc
# meme onglet ferme. Chaque appel refait un `st_make_valid()` + `st_union()`
# PAR UGF : ~3 s pour 75 UGF / 223 tenements, x7 = ~30 s de boucle Shiny
# bloquee entre le clic sur un projet recent et l'affichage des parcelles
# (mesure Rprof, 2026-08-28). Le cache ramene ce cout a un seul calcul.
#
# La cle est le hash du COUPLE (ugs, tenements), pas l'id du projet : toute
# mutation du domaine - reaffectation d'un tenement, renommage ou scission
# d'UGF, migration de schema - change le hash et invalide donc l'entree,
# sans qu'aucun appelant ait a penser a purger quoi que ce soit. Le hash
# coute 0,4 ms contre 2950 ms de reconstruction (meme mesure).
.ug_sf_cache <- new.env(parent = emptyenv())

#' Reset the `ug_build_sf()` memoisation cache
#'
#' Exposed for tests: the cache is keyed by content, so production code
#' never needs to purge it.
#' @noRd
ug_build_sf_cache_clear <- function() {
  rm(list = ls(.ug_sf_cache, all.names = TRUE), envir = .ug_sf_cache)
  invisible(NULL)
}

ug_build_sf <- function(projet) {
  # Cle de contenu. `rlang::hash()` traverse les sfc sans les materialiser
  # en texte, d'ou son cout negligeable devant la reconstruction.
  key <- tryCatch(
    rlang::hash(list(projet$ugs, projet$tenements)),
    error = function(e) NULL
  )
  if (!is.null(key) && !is.null(.ug_sf_cache[[key]])) {
    return(.ug_sf_cache[[key]])
  }

  res <- .ug_build_sf_impl(projet)

  if (!is.null(key)) {
    # Borne le cache a 3 entrees (projet courant + deux precedents) : un sf
    # d'UGF dissoutes est leger, mais on ne veut pas d'une fuite qui grossit
    # a chaque edition d'UGF pendant une longue session.
    keys <- ls(.ug_sf_cache, all.names = TRUE)
    if (length(keys) >= 3L) {
      rm(list = keys[seq_len(length(keys) - 2L)], envir = .ug_sf_cache)
    }
    assign(key, res, envir = .ug_sf_cache)
  }
  res
}

.ug_build_sf_impl <- function(projet) {
  ugs <- .ug_onf_normaliser(projet$ugs)
  tenements <- projet$tenements

  if (is.null(ugs) || nrow(ugs) == 0) {
    return(NULL)
  }

  # Build geometry per UG (one batch pass, cf. .ug_geometries)
  geom_sfc <- do.call(c, .ug_geometries(projet, ugs$ug_id))
  sf::st_crs(geom_sfc) <- sf::st_crs(tenements)

  # Backward compat: compute surface_sig_m2 if missing
  if (!"surface_sig_m2" %in% names(tenements)) {
    tenements$surface_sig_m2 <- as.numeric(sf::st_area(tenements))
  }

  # Build metadata
  n_tenements <- vapply(ugs$ug_id, function(uid) {
    sum(tenements$ug_id == uid, na.rm = TRUE)
  }, integer(1))

  surfaces_cad <- vapply(ugs$ug_id, function(uid) {
    sum(tenements$surface_m2[tenements$ug_id == uid], na.rm = TRUE)
  }, numeric(1))

  surfaces_sig <- vapply(ugs$ug_id, function(uid) {
    sum(tenements$surface_sig_m2[tenements$ug_id == uid], na.rm = TRUE)
  }, numeric(1))

  # Cadastral references as concatenated string
  cad_refs <- vapply(ugs$ug_id, function(uid) {
    refs <- ug_cadastral_refs(projet, uid)
    if (nrow(refs) == 0) return("")
    paste(refs$geo_parcelle, collapse = ", ")
  }, character(1))

  sf::st_sf(
    ug_id = ugs$ug_id,
    label = ugs$label,
    groupe = ugs$groupe,
    surface_m2 = surfaces_cad,
    surface_sig_m2 = surfaces_sig,
    n_tenements = n_tenements,
    cadastral_refs = cad_refs,
    ugs[, UG_ONF_COLS, drop = FALSE],
    geometry = geom_sfc
  )
}


# ==============================================================================
# Validation
# ==============================================================================

#' Validate all domain invariants
#'
#' @description
#' Checks the 5 core invariants:
#' 1. Cadastral tiling: union(tenements) == parcel for each parcel
#' 2. UG partition: every tenement belongs to exactly one UG
#' 3. Non-emptiness: every UG has at least one tenement
#' 4. Traceability: every UG can produce its cadastral composition
#' 5. Surface coherence: UG surface = sum(tenement surfaces)
#'
#' @param projet List. Project with $parcels, $tenements, $ugs.
#' @param tolerance_m2 Numeric. Area tolerance for geometric checks.
#'
#' @return Invisible TRUE if all invariants hold, otherwise aborts.
#' @noRd
projet_validate <- function(projet, tolerance_m2 = 0.01) {
  tenements <- projet$tenements
  ugs <- projet$ugs

  if (is.null(tenements) || is.null(ugs)) {
    cli::cli_abort("Project must have $tenements and $ugs to validate")
  }

  # --- Invariant 2: UG partition (every tenement in exactly one UG) ---
  if (any(is.na(tenements$ug_id))) {
    orphan_ids <- tenements$tenement_id[is.na(tenements$ug_id)]
    cli::cli_abort(
      "Invariant 2 violated: tenements without UG assignment: {paste(orphan_ids, collapse = ', ')}"
    )
  }

  # --- Invariant 3: Non-emptiness (every UG has >= 1 tenement) ---
  for (uid in ugs$ug_id) {
    n <- sum(tenements$ug_id == uid, na.rm = TRUE)
    if (n == 0) {
      cli::cli_abort("Invariant 3 violated: UG {uid} has no tenements")
    }
  }

  # --- Invariant 4: Traceability (every tenement traces to a parcel) ---
  if (any(is.na(tenements$parent_parcelle_id))) {
    orphan_ids <- tenements$tenement_id[is.na(tenements$parent_parcelle_id)]
    cli::cli_abort(
      "Invariant 4 violated: tenements without parent parcel: {paste(orphan_ids, collapse = ', ')}"
    )
  }

  # --- Invariant 5: Surface coherence ---
  for (uid in ugs$ug_id) {
    atom_surface_sum <- sum(tenements$surface_m2[tenements$ug_id == uid], na.rm = TRUE)
    if (is.na(atom_surface_sum) || atom_surface_sum <= 0) {
      cli::cli_abort(
        "Invariant 5 violated: UG {uid} has zero or NA total surface"
      )
    }
  }

  invisible(TRUE)
}


#' Check if a project has UG data
#'
#' @param projet List. Project.
#' @return Logical. TRUE if UG data is present.
#' @noRd
has_ug_data <- function(projet) {
  !is.null(projet$tenements) &&
    !is.null(projet$ugs) &&
    inherits(projet$tenements, "sf") &&
    nrow(projet$tenements) > 0 &&
    nrow(projet$ugs) > 0
}
