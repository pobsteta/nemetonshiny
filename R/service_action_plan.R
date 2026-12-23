#' Action Plan Service for nemetonApp
#'
#' @description
#' Service for managing the silvicultural action plan attached to a project.
#' Each project may carry a `data/action_plan.json` file storing the list of
#' planned actions per UGF, plus an audit trail of every change.
#'
#' Schema (JSON):
#' \preformatted{
#' {
#'   version: 1,
#'   project_id: <chr>,
#'   horizon_annees: 20,
#'   actions: [ <action> ... ],
#'   audit:   [ <audit_entry> ... ]
#' }
#'
#' action: {
#'   id, ug_id,
#'   type, type_libre,
#'   intensite, annee_cible, duree,
#'   priorite, objectifs_lies (vector of family codes),
#'   quantite: { volume_m3, surface_ha, nb_tiges, rdi, cout_eur, revenu_eur },
#'   statut, source: { origine, extrait_texte },
#'   commentaire,
#'   cree_par, cree_le, modifie_par, modifie_le
#' }
#'
#' audit_entry: { ts, user, action_id, op (create|update|delete),
#'                champ, ancien, nouveau }
#' }
#'
#' @name service_action_plan
#' @keywords internal
NULL


# ---- Constants --------------------------------------------------------

#' Predefined action types
#'
#' @description
#' Hybrid typology: predefined keys plus the catch-all `autre` (free text in
#' `type_libre`).
#'
#' @noRd
ACTION_PLAN_TYPES <- c(
  "coupe_rase", "eclaircie", "depressage", "plantation", "regeneration",
  "cloisonnement", "desserte", "observation", "protection", "entretien",
  "autre"
)

#' Allowed action statuses (Kanban workflow)
#' @noRd
ACTION_PLAN_STATUTS <- c(
  "proposee", "validee", "planifiee", "realisee", "abandonnee"
)

#' Allowed action priorities
#' @noRd
ACTION_PLAN_PRIORITES <- c("haute", "moyenne", "basse")

#' Family codes valid in `objectifs_lies`
#' @noRd
# Lu dans le coeur au premier usage (`delayedAssign`, comme
# `INDICATOR_FAMILIES`) : une affectation directe serait evaluee a
# l'installation et figerait une copie de la liste.
delayedAssign("ACTION_PLAN_FAMILY_CODES", nemeton::indicator_families()$code)

#' On-disk schema version
#' @noRd
ACTION_PLAN_SCHEMA_VERSION <- 1L


# ---- File paths -------------------------------------------------------

#' Path to a project's action plan file
#'
#' @param project_id Character. Project ID.
#' @return Character path or NULL if the project does not exist.
#' @noRd
get_action_plan_path <- function(project_id) {
  project_path <- get_project_path(project_id)
  if (is.null(project_path)) {
    return(NULL)
  }
  data_dir <- file.path(project_path, "data")
  if (!dir.exists(data_dir)) {
    dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
  }
  file.path(data_dir, "action_plan.json")
}


# ---- Empty / load / save ----------------------------------------------

#' Build an empty action plan
#'
#' @param project_id Character. Project ID.
#' @param horizon_annees Integer. Planning horizon in years (default 20).
#' @return List representing an empty plan.
#' @noRd
init_empty_action_plan <- function(project_id, horizon_annees = 20L) {
  list(
    version = ACTION_PLAN_SCHEMA_VERSION,
    project_id = project_id,
    horizon_annees = as.integer(horizon_annees),
    annee_base = .annee_courante(),
    actions = list(),
    audit = list()
  )
}


#' Load a project's action plan
#'
#' @param project_id Character. Project ID.
#' @return List with the plan, or NULL if the project is unknown. An empty
#'   plan is returned when the file does not exist yet.
#' @noRd
load_action_plan <- function(project_id) {
  path <- get_action_plan_path(project_id)
  if (is.null(path)) {
    return(NULL)
  }
  if (!file.exists(path)) {
    return(init_empty_action_plan(project_id))
  }
  plan <- tryCatch(
    jsonlite::read_json(path, simplifyVector = FALSE),
    error = function(e) {
      cli::cli_warn("Failed to read action plan: {e$message}")
      NULL
    }
  )
  if (is.null(plan)) {
    # Fichier illisible (synchronisation cloud, edition manuelle) : on repart
    # d'un plan vide, mais APRES en avoir garde une copie. Sans elle, la
    # prochaine sauvegarde ecrasait definitivement toutes les actions et
    # l'audit.
    copie <- file.path(dirname(path), sprintf(
      "action_plan.illisible-%s.json", format(Sys.time(), "%Y%m%d_%H%M%S")))
    if (file.copy(path, copie)) {
      cli::cli_warn(c("Plan d'actions illisible, copie conservee.",
                      i = "{copie}"))
    }
    return(init_empty_action_plan(project_id))
  }
  plan$version        <- plan$version        %||% ACTION_PLAN_SCHEMA_VERSION
  plan$project_id     <- plan$project_id     %||% project_id
  plan$horizon_annees <- plan$horizon_annees %||% 20L
  # Plan anterieur a v0.152.4 : ses decalages etaient comptes depuis l'annee
  # COURANTE. On l'ancre sur l'annee ou il est relu pour la premiere fois -
  # c'est exactement ce que l'utilisateur voit aujourd'hui -, et l'ancre est
  # persistee a la prochaine sauvegarde.
  plan$annee_base     <- plan$annee_base     %||% .annee_courante()
  plan$actions        <- plan$actions        %||% list()
  plan$audit          <- plan$audit          %||% list()
  plan
}


#' Save a project's action plan atomically
#'
#' @param project_id Character. Project ID.
#' @param plan List. Plan structure to persist.
#' @return Logical. TRUE on success.
#' @noRd
save_action_plan <- function(project_id, plan) {
  path <- get_action_plan_path(project_id)
  if (is.null(path)) {
    cli::cli_warn("save_action_plan: unknown project {project_id}")
    return(FALSE)
  }
  tmp <- paste0(path, ".tmp")
  ok <- tryCatch({
    jsonlite::write_json(plan, tmp, auto_unbox = TRUE, pretty = TRUE,
                         null = "null", na = "null")
    .replace_file(tmp, path)
  }, error = function(e) {
    cli::cli_warn("Failed to save action plan: {e$message}")
    if (file.exists(tmp)) file.remove(tmp)
    FALSE
  })
  isTRUE(ok)
}


# ---- Validation -------------------------------------------------------

#' Validate a single action against the schema
#'
#' @param action List. Action to validate.
#' @param ug_ids Character. Allowed UGF identifiers (typically from the
#'   project's `ugs`). Pass NULL to skip the membership check.
#' @param horizon_annees Integer. Planning horizon. Used to bound `annee_cible`.
#' @return List with `valid` (logical) and `errors` (character).
#' @noRd
validate_action <- function(action, ug_ids = NULL, horizon_annees = 20L) {
  errors <- character()

  if (!is.list(action)) {
    return(list(valid = FALSE, errors = "action is not a list"))
  }

  required <- c("ug_id", "type", "annee_cible", "priorite", "statut")
  missing <- setdiff(required, names(action))
  if (length(missing) > 0) {
    errors <- c(errors, sprintf("missing field(s): %s",
                                paste(missing, collapse = ", ")))
  }

  if (!is.null(action$ug_id) && !is.null(ug_ids) &&
      !(action$ug_id %in% ug_ids)) {
    errors <- c(errors, sprintf("unknown ug_id '%s'", action$ug_id))
  }

  if (!is.null(action$type) && !(action$type %in% ACTION_PLAN_TYPES)) {
    errors <- c(errors, sprintf("invalid type '%s'", action$type))
  }
  if (identical(action$type, "autre") &&
      (is.null(action$type_libre) || !nzchar(action$type_libre))) {
    errors <- c(errors, "type='autre' requires non-empty type_libre")
  }

  if (!is.null(action$annee_cible)) {
    annee <- suppressWarnings(as.integer(action$annee_cible))
    if (is.na(annee) || annee < 1L || annee > as.integer(horizon_annees)) {
      errors <- c(errors,
                  sprintf("annee_cible must be in 1..%d", as.integer(horizon_annees)))
    }
  }

  if (!is.null(action$duree)) {
    duree <- suppressWarnings(as.integer(action$duree))
    if (is.na(duree) || duree < 1L) {
      errors <- c(errors, "duree must be a positive integer")
    }
  }

  if (!is.null(action$priorite) &&
      !(action$priorite %in% ACTION_PLAN_PRIORITES)) {
    errors <- c(errors, sprintf("invalid priorite '%s'", action$priorite))
  }

  if (!is.null(action$statut) &&
      !(action$statut %in% ACTION_PLAN_STATUTS)) {
    errors <- c(errors, sprintf("invalid statut '%s'", action$statut))
  }

  if (!is.null(action$objectifs_lies)) {
    bad <- setdiff(unlist(action$objectifs_lies), ACTION_PLAN_FAMILY_CODES)
    if (length(bad) > 0) {
      errors <- c(errors, sprintf("invalid family code(s): %s",
                                  paste(bad, collapse = ", ")))
    }
  }

  list(valid = length(errors) == 0L, errors = errors)
}


#' Allowed Kanban transitions
#'
#' @noRd
ACTION_PLAN_TRANSITIONS <- list(
  proposee   = c("validee", "abandonnee"),
  validee    = c("planifiee", "abandonnee"),
  planifiee  = c("validee", "realisee", "abandonnee"),
  realisee   = character(),
  abandonnee = c("proposee")
)


#' Check whether a status transition is allowed
#'
#' @param from Character. Current status.
#' @param to Character. Target status.
#' @return Logical.
#' @noRd
is_valid_status_transition <- function(from, to) {
  if (identical(from, to)) return(TRUE)
  allowed <- ACTION_PLAN_TRANSITIONS[[from]]
  if (is.null(allowed)) return(FALSE)
  to %in% allowed
}


# ---- CRUD -------------------------------------------------------------

#' Generate a new action ID
#'
#' @noRd
new_action_id <- function() {
  paste0("act_",
         format(Sys.time(), "%Y%m%d%H%M%S"),
         "_",
         paste(sample(c(0:9, letters), 6, replace = TRUE), collapse = ""))
}


#' Build an audit entry
#'
#' @noRd
make_audit_entry <- function(op, action_id, user = NULL,
                             champ = NA_character_,
                             ancien = NULL, nouveau = NULL) {
  list(
    ts = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    user = user %||% Sys.info()[["user"]] %||% "unknown",
    action_id = action_id,
    op = op,
    champ = champ,
    ancien = ancien,
    nouveau = nouveau
  )
}


#' Add a new action to a plan
#'
#' Auto-fills `id`, `cree_par`, `cree_le`. Validates the action against the
#' supplied UGF list and horizon.
#'
#' @param plan List. Existing plan (or NULL to start from scratch).
#' @param action List. Action to add (must contain at least the required
#'   fields - see `validate_action`).
#' @param ug_ids Character. Allowed UGF IDs. Pass NULL to skip.
#' @param user Character. Acting user (audit).
#' @return Updated plan (with action and audit entry appended).
#' @noRd
add_action_to_plan <- function(plan, action, ug_ids = NULL, user = NULL) {
  if (is.null(plan)) {
    cli::cli_abort("add_action_to_plan: plan is NULL")
  }
  horizon <- plan$horizon_annees %||% 20L

  if (is.null(action$id) || !nzchar(as.character(action$id))) {
    action$id <- new_action_id()
  }
  if (is.null(action$statut)) action$statut <- "proposee"
  if (is.null(action$priorite)) action$priorite <- "moyenne"
  action$cree_par   <- action$cree_par   %||% (user %||% Sys.info()[["user"]] %||% "unknown")
  action$cree_le    <- action$cree_le    %||% format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
  action$modifie_par <- NULL
  action$modifie_le  <- NULL

  v <- validate_action(action, ug_ids = ug_ids, horizon_annees = horizon)
  if (!v$valid) {
    cli::cli_abort(c("invalid action",
                     "x" = paste(v$errors, collapse = "; ")))
  }

  plan$actions <- c(plan$actions, list(action))
  plan$audit   <- c(plan$audit,
                    list(make_audit_entry("create", action$id, user = user,
                                          nouveau = action)))
  plan
}


#' Find action index by id
#' @noRd
find_action_index <- function(plan, action_id) {
  if (length(plan$actions) == 0L) return(NA_integer_)
  ids <- vapply(plan$actions,
                function(a) as.character(a$id %||% ""), character(1))
  idx <- match(action_id, ids)
  if (is.na(idx)) return(NA_integer_) else as.integer(idx)
}


#' Get an action by ID
#' @noRd
get_action_by_id <- function(plan, action_id) {
  idx <- find_action_index(plan, action_id)
  if (is.na(idx)) return(NULL)
  plan$actions[[idx]]
}


#' Update fields of an existing action
#'
#' @param plan List. Plan.
#' @param action_id Character. ID of the action to update.
#' @param updates Named list. Fields to overwrite.
#' @param ug_ids Character. Allowed UGF IDs.
#' @param user Character. Acting user.
#' @return Updated plan.
#' @noRd
update_action_in_plan <- function(plan, action_id, updates,
                                  ug_ids = NULL, user = NULL) {
  idx <- find_action_index(plan, action_id)
  if (is.na(idx)) {
    cli::cli_abort("update_action_in_plan: unknown action_id '{action_id}'")
  }
  current <- plan$actions[[idx]]
  horizon <- plan$horizon_annees %||% 20L

  # Status updates only need a known status name - the Kanban allows
  # free movement between columns, so we no longer enforce a DAG of
  # allowed transitions here. `is_valid_status_transition()` and
  # `ACTION_PLAN_TRANSITIONS` are kept for callers that want to
  # surface the natural workflow (e.g. tooltips, defaults), but they
  # no longer gate writes.
  if ("statut" %in% names(updates) &&
      !(updates$statut %in% names(ACTION_PLAN_TRANSITIONS))) {
    cli::cli_abort("unknown status: {updates$statut}")
  }

  audit_entries <- list()
  ts <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
  for (champ in names(updates)) {
    ancien <- current[[champ]]
    nouveau <- updates[[champ]]
    if (!identical(ancien, nouveau)) {
      audit_entries <- c(audit_entries,
                         list(make_audit_entry("update", action_id, user = user,
                                               champ = champ,
                                               ancien = ancien,
                                               nouveau = nouveau)))
      current[[champ]] <- nouveau
    }
  }
  current$modifie_par <- user %||% Sys.info()[["user"]] %||% "unknown"
  current$modifie_le  <- ts

  v <- validate_action(current, ug_ids = ug_ids, horizon_annees = horizon)
  if (!v$valid) {
    cli::cli_abort(c("invalid action after update",
                     "x" = paste(v$errors, collapse = "; ")))
  }

  plan$actions[[idx]] <- current
  plan$audit <- c(plan$audit, audit_entries)
  plan
}


#' Delete an action from a plan
#'
#' @param plan List. Plan.
#' @param action_id Character. ID to remove.
#' @param user Character. Acting user.
#' @return Updated plan.
#' @noRd
delete_action_from_plan <- function(plan, action_id, user = NULL) {
  idx <- find_action_index(plan, action_id)
  if (is.na(idx)) {
    cli::cli_abort("delete_action_from_plan: unknown action_id '{action_id}'")
  }
  removed <- plan$actions[[idx]]
  plan$actions[[idx]] <- NULL
  plan$audit <- c(plan$audit,
                  list(make_audit_entry("delete", action_id, user = user,
                                        ancien = removed)))
  plan
}


#' Delete several actions at once
#'
#' Used by the "delete selection" button of the action table. Each removal
#' goes through [delete_action_from_plan()], so every deleted action leaves
#' its own `"delete"` audit entry, exactly as a one-by-one deletion would.
#' IDs no longer in the plan (e.g. removed meanwhile) are skipped silently
#' rather than aborting the whole batch.
#'
#' @param plan List. Plan.
#' @param action_ids Character. IDs to remove.
#' @param user Character. Acting user.
#' @return List with `plan` (updated plan) and `n_deleted` (integer).
#' @noRd
delete_actions_from_plan <- function(plan, action_ids, user = NULL) {
  n <- 0L
  for (aid in unique(stats::na.omit(as.character(action_ids)))) {
    if (is.na(find_action_index(plan, aid))) next
    plan <- delete_action_from_plan(plan, aid, user = user)
    n <- n + 1L
  }
  list(plan = plan, n_deleted = n)
}


#' Bulk upsert: insert new actions and update existing ones (matched by id)
#'
#' Useful for LLM-generated batches where some actions may already exist.
#'
#' @param plan List. Plan.
#' @param actions List of action lists.
#' @param ug_ids Character. Allowed UGF IDs.
#' @param user Character. Acting user.
#' @return Updated plan.
#' @noRd
bulk_upsert_actions <- function(plan, actions, ug_ids = NULL, user = NULL) {
  for (a in actions) {
    if (!is.null(a$id) && !is.na(find_action_index(plan, a$id))) {
      plan <- update_action_in_plan(plan, a$id, a,
                                    ug_ids = ug_ids, user = user)
    } else {
      plan <- add_action_to_plan(plan, a,
                                 ug_ids = ug_ids, user = user)
    }
  }
  plan
}


# ---- Filtering / accessors --------------------------------------------

#' Filter actions
#'
#' @param plan List. Plan.
#' @param ug_id Character. UGF filter (NULL = no filter).
#' @param annee Integer. Year filter.
#' @param annee_min,annee_max Integer. Year range filter.
#' @param type Character. Action type filter.
#' @param statut Character. Status filter.
#' @param famille Character. Family code filter (action keeps the family in
#'   `objectifs_lies`).
#' @return List of matching actions.
#' @noRd
filter_actions <- function(plan, ug_id = NULL, annee = NULL,
                           annee_min = NULL, annee_max = NULL,
                           type = NULL, statut = NULL,
                           famille = NULL) {
  if (is.null(plan) || length(plan$actions) == 0L) return(list())
  Filter(function(a) {
    if (!is.null(ug_id)   && !(a$ug_id   %in% ug_id))   return(FALSE)
    if (!is.null(type)    && !(a$type    %in% type))    return(FALSE)
    if (!is.null(statut)  && !(a$statut  %in% statut))  return(FALSE)
    if (!is.null(annee)   && !identical(as.integer(a$annee_cible),
                                        as.integer(annee))) return(FALSE)
    if (!is.null(annee_min) &&
        as.integer(a$annee_cible %||% NA_integer_) < as.integer(annee_min)) {
      return(FALSE)
    }
    if (!is.null(annee_max) &&
        as.integer(a$annee_cible %||% NA_integer_) > as.integer(annee_max)) {
      return(FALSE)
    }
    if (!is.null(famille)) {
      fam <- unlist(a$objectifs_lies)
      if (length(intersect(fam, famille)) == 0L) return(FALSE)
    }
    TRUE
  }, plan$actions)
}


#' Get audit entries for a single action
#' @noRd
get_action_audit <- function(plan, action_id) {
  if (length(plan$audit) == 0L) return(list())
  Filter(function(e) identical(e$action_id, action_id), plan$audit)
}


#' Export an action plan to GeoPackage
#'
#' @description
#' Writes the plan's actions as a single layer "actions" with UGF
#' geometries duplicated per row (so the file can be opened directly in
#' QGIS, styled by `type`, `priorite`, etc.). A complementary layer
#' "ugf" carries one row per UGF for join-style use.
#'
#' @param plan List. Loaded action plan.
#' @param ug_sf sf. Project's UGF sf object (with at least `ug_id`,
#'   `label` and geometry).
#' @param file_path Character. Destination path (.gpkg).
#' @param filter_action_ids Character vector. If non-NULL, restrict the
#'   export to actions with these ids (used to honour DT filters).
#' @return Logical. TRUE on success.
#' @noRd
export_action_plan_gpkg <- function(plan, ug_sf, file_path,
                                    filter_action_ids = NULL) {
  if (is.null(plan) || length(plan$actions) == 0L) {
    cli::cli_warn("export_action_plan_gpkg: empty plan")
    return(FALSE)
  }
  if (!inherits(ug_sf, "sf") || nrow(ug_sf) == 0L) {
    cli::cli_warn("export_action_plan_gpkg: missing UGF geometry")
    return(FALSE)
  }
  df <- actions_to_dataframe(plan)
  if (!is.null(filter_action_ids)) {
    df <- df[df$id %in% filter_action_ids, , drop = FALSE]
  }
  if (nrow(df) == 0L) {
    cli::cli_warn("export_action_plan_gpkg: nothing to export after filter")
    return(FALSE)
  }

  # `annee_cible` est un decalage (1..horizon) ancre sur `plan$annee_base` :
  # le GPKG donne l'annee CIVILE, calculee comme partout ailleurs (il
  # retranchait un an, d'ou une action " 2028 " a l'ecran et " 2027 " sur le
  # terrain).
  df$annee_civile <- action_plan_annee_civile(plan, df$annee_cible)
  cols <- names(df)
  insert_at <- match("annee_cible", cols)
  cols <- cols[cols != "annee_civile"]
  cols <- append(cols, "annee_civile", after = insert_at)
  df <- df[, cols, drop = FALSE]

  geom_idx <- match(as.character(df$ug_id), as.character(ug_sf$ug_id))
  ok <- !is.na(geom_idx)
  if (!any(ok)) {
    cli::cli_warn("export_action_plan_gpkg: no UGF geometry matched")
    return(FALSE)
  }
  df <- df[ok, , drop = FALSE]
  geom_idx <- geom_idx[ok]

  actions_sf <- sf::st_sf(
    df,
    geometry = sf::st_geometry(ug_sf)[geom_idx]
  )
  if (file.exists(file_path)) unlink(file_path)
  tryCatch({
    sf::st_write(actions_sf, file_path, layer = "actions",
                 driver = "GPKG", delete_dsn = TRUE, quiet = TRUE)
    sf::st_write(ug_sf, file_path, layer = "ugf",
                 driver = "GPKG", append = TRUE, quiet = TRUE)
    TRUE
  }, error = function(e) {
    cli::cli_warn("Failed to export action plan GPKG: {e$message}")
    FALSE
  })
}


#' Convert a list of audit entries into a tidy data.frame
#'
#' Used by the history modal in `mod_action_plan`.
#'
#' @param audit List of audit entries.
#' @return data.frame.
#' @noRd
audit_to_dataframe <- function(audit) {
  empty <- data.frame(ts = character(), user = character(),
                      op = character(), champ = character(),
                      ancien = character(), nouveau = character(),
                      stringsAsFactors = FALSE)
  if (is.null(audit) || length(audit) == 0L) return(empty)
  shorten <- function(x) {
    if (is.null(x)) return(NA_character_)
    # as.character() strips the `json` class jsonlite::toJSON() stamps
    # on its result - otherwise rbind() propagates it to the whole
    # column and audit_to_dataframe() no longer returns a tidy
    # plain-character data.frame.
    if (is.list(x)) return(as.character(jsonlite::toJSON(
      x, auto_unbox = TRUE, null = "null")))
    paste(as.character(x), collapse = ", ")
  }
  rows <- lapply(audit, function(e) {
    data.frame(
      ts      = as.character(e$ts %||% NA_character_),
      user    = as.character(e$user %||% NA_character_),
      op      = as.character(e$op %||% NA_character_),
      champ   = as.character(e$champ %||% NA_character_),
      ancien  = shorten(e$ancien),
      nouveau = shorten(e$nouveau),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, c(rows, list(make.row.names = FALSE)))
}


#' Convert a plan's actions into a tidy data.frame
#'
#' One row per action, scalar columns for tabular display.
#'
#' @param plan List. Plan.
#' @return data.frame (possibly empty).
#' @noRd
actions_to_dataframe <- function(plan) {
  empty <- data.frame(
    id = character(),
    ug_id = character(),
    type = character(),
    type_libre = character(),
    intensite = character(),
    annee_cible = integer(),
    duree = integer(),
    priorite = character(),
    objectifs_lies = character(),
    volume_m3 = numeric(),
    surface_ha = numeric(),
    nb_tiges = integer(),
    nb_tiges_biodiversite = integer(),
    volume_martele_m3 = numeric(),
    nb_tiges_non_cubees = integer(),
    nb_tiges_volume = integer(),
    version_nemeton = character(),
    rdi = numeric(),
    cout_eur = numeric(),
    revenu_eur = numeric(),
    bilan_eur = numeric(),
    statut = character(),
    source_origine = character(),
    source_extrait = character(),
    commentaire = character(),
    date_martelage = character(),
    cree_par = character(),
    cree_le = character(),
    modifie_par = character(),
    modifie_le = character(),
    stringsAsFactors = FALSE
  )
  if (is.null(plan) || length(plan$actions) == 0L) return(empty)

  rows <- lapply(plan$actions, function(a) {
    cout   <- suppressWarnings(as.numeric(a$quantite$cout_eur   %||% NA_real_))
    revenu <- suppressWarnings(as.numeric(a$quantite$revenu_eur %||% NA_real_))
    # Bilan = revenu - cout. Treat NA as 0 only when at least one of the
    # two has a value, so a totally unknown action stays NA.
    bilan <- if (is.na(cout) && is.na(revenu)) {
      NA_real_
    } else {
      (if (is.na(revenu)) 0 else revenu) - (if (is.na(cout)) 0 else cout)
    }
    data.frame(
      id           = as.character(a$id           %||% NA_character_),
      ug_id        = as.character(a$ug_id        %||% NA_character_),
      type         = as.character(a$type         %||% NA_character_),
      type_libre   = as.character(a$type_libre   %||% NA_character_),
      intensite    = as.character(a$intensite    %||% NA_character_),
      annee_cible  = suppressWarnings(as.integer(a$annee_cible %||% NA_integer_)),
      duree        = suppressWarnings(as.integer(a$duree       %||% NA_integer_)),
      priorite     = as.character(a$priorite     %||% NA_character_),
      objectifs_lies = paste(unlist(a$objectifs_lies %||% character()), collapse = ","),
      volume_m3    = suppressWarnings(as.numeric(a$quantite$volume_m3  %||% NA_real_)),
      surface_ha   = suppressWarnings(as.numeric(a$quantite$surface_ha %||% NA_real_)),
      nb_tiges     = suppressWarnings(as.integer(a$quantite$nb_tiges   %||% NA_integer_)),
      nb_tiges_biodiversite = suppressWarnings(as.integer(
        a$quantite$nb_tiges_biodiversite %||% NA_integer_)),
      volume_martele_m3 = suppressWarnings(as.numeric(
        a$quantite$volume_martele_m3 %||% NA_real_)),
      nb_tiges_non_cubees = suppressWarnings(as.integer(
        a$quantite$nb_tiges_non_cubees %||% NA_integer_)),
      nb_tiges_volume = suppressWarnings(as.integer(
        a$quantite$nb_tiges_volume %||% NA_integer_)),
      version_nemeton = as.character(a$quantite$version_nemeton %||% NA_character_),
      rdi          = suppressWarnings(as.numeric(a$quantite$rdi        %||% NA_real_)),
      cout_eur     = cout,
      revenu_eur   = revenu,
      bilan_eur    = bilan,
      statut       = as.character(a$statut       %||% NA_character_),
      source_origine = as.character(a$source$origine        %||% NA_character_),
      source_extrait = as.character(a$source$extrait_texte  %||% NA_character_),
      commentaire  = as.character(a$commentaire  %||% NA_character_),
      date_martelage = as.character(a$date_martelage %||% NA_character_),
      cree_par     = as.character(a$cree_par     %||% NA_character_),
      cree_le      = as.character(a$cree_le      %||% NA_character_),
      modifie_par  = as.character(a$modifie_par  %||% NA_character_),
      modifie_le   = as.character(a$modifie_le   %||% NA_character_),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, c(rows, list(make.row.names = FALSE)))
}


# ===========================================================================
# Permissions (S15)
# ===========================================================================

#' Decide whether the current user may edit the action plan
#'
#' @description
#' Convention used by the project (Keycloak realm roles):
#'
#' * `proprietaire` or `editeur` -> full read/write access.
#' * `lecteur` -> read-only.
#' * Anonymous (no OAuth configured) -> editor, so the standalone app
#'   stays usable without an identity provider.
#' * An OAuth user without any Nemeton role -> read-only (see
#'   [auth_has_role()]).
#'
#' @param auth_state reactiveValues / list. Object returned by
#'   `mod_auth_server` (or the slice exposed via `app_state$auth`).
#'   May be NULL when the auth module has not initialised yet, in
#'   which case the function returns FALSE to be safe.
#'
#' @return Logical (length 1).
#' @noRd
can_edit_action_plan <- function(auth_state) {
  auth_has_role(auth_state, AUTH_EDITOR_ROLES)
}


# ===========================================================================
# Commentaires par UGF (fiches UGF du Plan d'actions)
# ===========================================================================
#
# Un commentaire libre par UGF, dans un fichier A PART du plan
# (`data/action_plan_ug_comments.json`), sur le modele des commentaires de
# reGeneration. Le plan est reecrit depuis sa copie en memoire par de nombreux
# gestes (edition, Kanban, import Marculus...) : un commentaire range dedans
# pourrait etre ecrase par une copie anterieure, et chaque frappe
# re-rendrait le tableau et les fiches.

#' Path of a project's per-UGF action plan comments
#' @noRd
.ug_comments_path <- function(project_id) {
  path <- tryCatch(get_project_path(project_id), error = function(e) NULL)
  if (is.null(path)) return(NULL)
  file.path(path, "data", "action_plan_ug_comments.json")
}

#' Load the per-UGF comments of an action plan
#'
#' @param project_id Character.
#' @return A named list `ug_id -> text` (empty comments dropped).
#' @noRd
load_ug_comments <- function(project_id) {
  p <- .ug_comments_path(project_id)
  if (is.null(p) || !file.exists(p)) return(list())
  out <- tryCatch(jsonlite::read_json(p, simplifyVector = FALSE),
                  error = function(e) NULL)
  if (!is.list(out) || !length(out)) return(list())
  out <- lapply(out, function(x) as.character(x %||% ""))
  out[nzchar(unlist(out, use.names = FALSE))]
}

#' Save the per-UGF comments of an action plan, atomically
#'
#' @param project_id Character.
#' @param comments Named list `ug_id -> text`.
#' @return Logical.
#' @noRd
save_ug_comments <- function(project_id, comments) {
  p <- .ug_comments_path(project_id)
  if (is.null(p)) return(FALSE)
  comments <- lapply(comments %||% list(), function(x) as.character(x %||% ""))
  comments <- comments[nzchar(unlist(comments, use.names = FALSE))]
  dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(p, ".tmp")
  ok <- tryCatch({
    jsonlite::write_json(if (length(comments)) comments else structure(list(), names = character(0)),
                         tmp, auto_unbox = TRUE, pretty = TRUE)
    file.rename(tmp, p)
  }, error = function(e) {
    cli::cli_warn("Commentaires UGF non sauvegard\u00e9s : {conditionMessage(e)}")
    FALSE
  })
  isTRUE(ok)
}

#' Plain text of an AI chat answer, for a comment
#'
#' The "Affiner le plan" answers may carry a fenced JSON block of proposed
#' actions, meant for the "apply" button: it has nothing to do in a
#' free-text comment.
#'
#' @param txt Character.
#' @return Character, trimmed.
#' @noRd
.texte_conseil_ia <- function(txt) {
  txt <- gsub("(?s)```(json)?\\s*.*?```", "", txt %||% "", perl = TRUE)
  trimws(gsub("\n{3,}", "\n\n", txt))
}


# ===========================================================================
# Annee civile d'une action
# ===========================================================================

#' Current calendar year
#' @noRd
.annee_courante <- function() as.integer(format(Sys.Date(), "%Y"))


#' Reference year of an action plan
#'
#' @description
#' `annee_cible` is an offset (1..horizon). Until v0.152.4 it was counted from
#' the CURRENT year, recomputed at every display: the whole calendar slid by
#' one year every 1 January (a thinning planned for 2030 showed 2031 the next
#' year, in the table, the PDF and the Marculus export). The offset is now
#' anchored on `plan$annee_base`, set when the plan is created.
#'
#' @param plan Action plan list, or NULL.
#' @return Integer year.
#' @noRd
action_plan_annee_base <- function(plan) {
  b <- suppressWarnings(as.integer(plan$annee_base %||% NA_integer_))
  if (length(b) != 1L || is.na(b)) .annee_courante() else b
}


#' Calendar year of one or several target offsets
#'
#' @description
#' The single conversion used by the table, the Kanban, the PDF, the GPKG and
#' the Marculus export (the GPKG used to subtract one year). A value of 1000
#' or more is already a calendar year and passes through.
#'
#' @param plan Action plan list, or NULL.
#' @param annee_cible Integer vector of offsets.
#' @return Integer vector, `NA` where the offset is missing.
#' @noRd
action_plan_annee_civile <- function(plan, annee_cible) {
  a <- suppressWarnings(as.integer(annee_cible))
  if (!length(a)) return(integer(0))
  base <- action_plan_annee_base(plan)
  out <- ifelse(is.na(a), NA_integer_, ifelse(a >= 1000L, a, base + a))
  as.integer(out)
}
