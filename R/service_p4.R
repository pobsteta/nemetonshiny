# Service P4 : rendement net du risque d'un projet, hors Shiny.
#
# Aucune logique metier ici (spec 072 du coeur, mission 103). Ce service
# ASSEMBLE les entrees - vocation et perte saisie des UGF, scores de risque
# normalises par `nemeton::normalize_indicator()` - puis APPELLE le coeur :
# `indicateur_p4_rendement_net()`, `p4_synthese_foret()`, `p4_ruine_foret()`,
# `p4_selectionner_axes()` et `p4_pareto()`. Les chiffres rendus sont ceux du
# coeur, sans recalcul ni arrondi cote app.

#' Alert classes of the core P4 and the i18n key that explains each one
#' @noRd
.P4_AVERTISSEMENTS <- c(
  nemeton_p4_prix_absent       = "p4_av_prix_absent",
  nemeton_p4_capital_invalide  = "p4_av_capital_invalide",
  nemeton_p4_score_manquant    = "p4_av_score_manquant",
  nemeton_p4_p2_indice         = "p4_av_p2_indice"
)

#' Error classes of the core P4 and the i18n key that explains each one
#' @noRd
.P4_ERREURS <- c(
  nemeton_p4_vocation_inconnue = "p4_err_vocation",
  nemeton_p4_norm_incoherent   = "p4_err_norm",
  nemeton_p4_colonne_brute     = "p4_err_norm"
)

#' Column of the project indicators table that carries an indicator code
#'
#' Looked up in `INDICATOR_FAMILIES` (built from the core): the app keeps no
#' code-to-column table of its own.
#'
#' @param code Indicator code (`"R1"`, `"P2"`...).
#' @param noms Column names of the table.
#' @return The column name, or `NA_character_`.
#' @noRd
.p4_colonne_indicateur <- function(code, noms) {
  for (fam in INDICATOR_FAMILIES) {
    i <- match(code, fam$indicators)
    if (!is.na(i)) {
      col <- (fam$column_names %||% fam$indicators)[i]
      if (col %in% noms) return(col)
    }
  }
  if (code %in% noms) code else NA_character_
}

#' Units handed to the core's P4
#'
#' One row per UGF: identifier, label, declared vocation and entered loss,
#' area in hectares, the normalised risk scores `R1_norm` to `R5_norm`
#' (`nemeton::normalize_indicator()` on the raw score, as the rest of the app
#' does - never `normalize_indicators()` by batch), `P1` and `P2` for the
#' capital and the gain, and `capital` / `gain_valeur` / `species` when the
#' table carries them. The 12 `famille_*` columns of `family_sf` are added for
#' the choice of the Pareto axes.
#'
#' @param project A project list (needs `ugs` and `indicators_sf`).
#' @param family_sf Output of [project_family_scores()], or `NULL`.
#' @return A data.frame, or `NULL` when no UGF declares a vocation or the
#'   project has no indicators.
#' @noRd
p4_unites <- function(project, family_sf = NULL) {
  ugs <- .ug_onf_normaliser(project$ugs)
  base <- project$indicators_sf
  if (is.null(ugs) || !is.data.frame(ugs) || all(is.na(ugs$vocation))) return(NULL)
  if (is.null(base) || !is.data.frame(base) || nrow(base) == 0L ||
      !"ug_id" %in% names(base)) {
    return(NULL)
  }
  base <- tryCatch(add_r5_to_indicators(base, project), error = function(e) base)
  df <- sf::st_drop_geometry(base)

  i <- match(as.character(df$ug_id), as.character(ugs$ug_id))
  u <- data.frame(
    ug_id = as.character(df$ug_id),
    label = if ("label" %in% names(df)) as.character(df$label) else as.character(df$ug_id),
    vocation = ugs$vocation[i],
    perte_saisie = ugs$perte_saisie[i],
    stringsAsFactors = FALSE
  )
  u$surface_ha <- if ("surface_m2" %in% names(df)) {
    as.numeric(df$surface_m2) / 1e4
  } else if (inherits(base, "sf")) {
    as.numeric(sf::st_area(base)) / 1e4
  } else NA_real_

  # Scores de risque : brut -> `_norm` par la regle du coeur (haut = bon).
  for (code in paste0("R", 1:5)) {
    col <- .p4_colonne_indicateur(code, names(df))
    if (is.na(col)) next
    u[[paste0(code, "_norm")]] <- as.numeric(
      nemeton::normalize_indicator(code, suppressWarnings(as.numeric(df[[col]]))))
  }
  # Capital et gain : fournis par le projet, sinon le coeur les tire de P1 et P2.
  for (nom in c("capital", "gain_valeur")) {
    if (nom %in% names(df)) u[[nom]] <- as.numeric(df[[nom]])
  }
  if (!all(c("capital", "gain_valeur") %in% names(u))) {
    for (code in c("P1", "P2")) {
      col <- .p4_colonne_indicateur(code, names(df))
      if (!is.na(col)) u[[code]] <- as.numeric(df[[col]])
    }
    st <- .indicator_status_col(.p4_colonne_indicateur("P2", names(df)))
    if (!is.null(st) && !is.na(st) && st %in% names(df)) u$p2_status <- df[[st]]
  }
  if ("species" %in% names(df)) u$species <- as.character(df$species)

  if (!is.null(family_sf) && is.data.frame(family_sf)) {
    fam <- sf::st_drop_geometry(family_sf)
    j <- match(u$ug_id, as.character(fam$ug_id))
    for (cc in grep("^famille_[a-z]", names(fam), value = TRUE)) u[[cc]] <- fam[[cc]][j]
  }
  u
}

#' Parameters of the P4 of a project
#'
#' The core's parameter file, overridden by `metadata$p4_parametres` (prices
#' per species, rates) when the project carries one. `NULL` means the core's
#' defaults.
#' @noRd
p4_parametres_projet <- function(project) {
  sur <- project$metadata$p4_parametres
  if (is.null(sur) || !length(sur)) return(NULL)
  nemeton::p4_parametres(surcharge = sur)
}

#' P4 of a project, forest summary, ruin risk and Pareto status
#'
#' Everything comes from the core; the app only gathers the inputs and keeps
#' the alerts the core raised (as i18n keys, not as English text).
#'
#' @param project A project list, as returned by [load_project()].
#' @param family_sf Output of [project_family_scores()] (for the Pareto axes),
#'   or `NULL`.
#' @return `NULL` when no UGF declares a vocation (P4 absent: nothing changes
#'   for the project). Otherwise a list: `units` (one row per UGF, the core's
#'   `p4_*` columns and `p4_pareto_statut`), `synthese`
#'   (`p4_synthese_foret()`), `ruine` (`p4_ruine_foret()`), `pareto` (axes and
#'   method), `signal_seulement` (logical), `avertissements` (i18n keys) and
#'   `erreur` (an i18n key, or `NULL`).
#' @noRd
p4_calculer <- function(project, family_sf = NULL) {
  u <- p4_unites(project, family_sf)
  if (is.null(u)) return(NULL)

  av <- character(0)
  collecter <- function(w) {
    cl <- intersect(class(w), names(.P4_AVERTISSEMENTS))
    if (length(cl)) {
      av <<- c(av, unname(.P4_AVERTISSEMENTS[cl[1L]]))
      invokeRestart("muffleWarning")
    }
  }
  res <- list(units = u, synthese = NULL, ruine = NULL,
              pareto = list(axes = character(0), methode = NA_character_),
              signal_seulement = TRUE, avertissements = character(0),
              erreur = NULL)

  out <- tryCatch(withCallingHandlers({
    p <- p4_parametres_projet(project)
    r <- nemeton::indicateur_p4_rendement_net(
      u, parametres = p, ndp = project_ndp_level(project))
    list(
      units = r,
      synthese = nemeton::p4_synthese_foret(r, parametres = p),
      ruine = nemeton::p4_ruine_foret(r, id_field = "ug_id", parametres = p),
      parametres = p
    )
  }, warning = collecter),
  error = function(e) {
    cl <- intersect(class(e), names(.P4_ERREURS))
    structure(list(), erreur = if (length(cl)) unname(.P4_ERREURS[cl[1L]]) else "p4_err_generique",
              detail = conditionMessage(e))
  })
  if (!is.null(attr(out, "erreur"))) {
    res$erreur <- attr(out, "erreur")
    res$avertissements <- unique(av)
    return(res)
  }

  r <- out$units
  # Pareto : axes choisis par le coeur ; sans axe exploitable, pas de statut.
  axes <- tryCatch(suppressWarnings(nemeton::p4_selectionner_axes(r)),
                   error = function(e) NULL)
  r$p4_pareto_statut <- NA_character_
  if (!is.null(axes) && length(axes$axes) > 0L) {
    pa <- tryCatch(suppressWarnings(nemeton::p4_pareto(r, axes = axes$axes)),
                   error = function(e) NULL)
    if (!is.null(pa)) r$p4_pareto_statut <- as.character(pa$p4_pareto_statut)
  }

  res$units <- r
  res$synthese <- out$synthese
  res$ruine <- out$ruine
  res$pareto <- list(axes = axes$axes %||% character(0),
                     methode = axes$methode %||% NA_character_)
  res$signal_seulement <- any(r$p4_signal_seulement %in% TRUE | is.na(r$p4_signal_seulement))
  res$avertissements <- unique(av)
  res
}

#' Decision to show for each UGF
#'
#' A UGF whose P4 is flagged "signal only" (NDP below 3) shows no cutting
#' decision: the precision does not allow one (spec 072 section 4). The core
#' keeps the decision in `p4_decision`; the app does not display it then.
#'
#' @param units The `units` of [p4_calculer()].
#' @return Character vector, `NA` where nothing must be shown.
#' @noRd
p4_decision_affichable <- function(units) {
  d <- as.character(units$p4_decision)
  d[units$p4_signal_seulement %in% TRUE | is.na(units$p4_signal_seulement)] <- NA_character_
  d
}

#' Add the P4 columns of the core to a family-score `sf`
#'
#' For the GeoPackage export: the core's columns (`P4`, `P4_norm`,
#' `p4_rendement_brut`, `p4_perte_*`, `p4_pertes_attendues`,
#' `p4_rendement_geometrique`, `p4_taux_exige`, `p4_ecart`, `p4_decision`,
#' `p4_alea_dominant`, `p4_signal_seulement`, `p4_pareto_statut`) joined by
#' `ug_id`, plus `vocation` and `perte_saisie`. Nothing is added when P4 is
#' absent, so the file of an existing project is unchanged. A decision is
#' written only where the P4 is not "signal only".
#'
#' @param family_sf An `sf` with `ug_id`.
#' @param res Output of [p4_calculer()].
#' @return `family_sf`, with the P4 columns when `res` has results.
#' @noRd
p4_ajouter_colonnes <- function(family_sf, res) {
  if (is.null(res) || !is.null(res$erreur) || is.null(res$units$P4) ||
      is.null(family_sf) || !"ug_id" %in% names(family_sf)) {
    return(family_sf)
  }
  u <- res$units
  u$p4_decision <- p4_decision_affichable(u)
  cols <- c("vocation", "perte_saisie",
            grep("^(P4|p4_)", names(u), value = TRUE))
  cols <- setdiff(cols, c("p4_status", "p4_ndp"))
  i <- match(as.character(family_sf$ug_id), as.character(u$ug_id))
  for (cc in cols) family_sf[[cc]] <- u[[cc]][i]
  family_sf
}

#' P4 block of the PDF report
#'
#' @param res Output of [p4_calculer()].
#' @param i18n An i18n object.
#' @param language `"fr"` or `"en"`.
#' @return `NULL` when P4 is absent, else a list (`title`, `note`, `table`,
#'   `forest`, `ruine`) of ready-to-print data frames and strings.
#' @noRd
.build_p4_report_block <- function(res, i18n, language) {
  if (is.null(res) || !is.null(res$erreur) || is.null(res$units$P4)) return(NULL)
  u <- res$units
  dec <- p4_decision_affichable(u)
  signal <- i18n$t("p4_signal_seulement")
  tab <- data.frame(
    u$label,
    .p4_lib("p4_vocation_", u$vocation, i18n),
    .p4_pct(u$p4_rendement_brut, language),
    .p4_pct(u$p4_pertes_attendues, language),
    .p4_pct(u$P4, language),
    .p4_pct(u$p4_rendement_geometrique, language),
    .p4_pct(u$p4_taux_exige, language),
    ifelse(is.na(dec), signal, .p4_lib("p4_decision_", dec, i18n)),
    .p4_lib("p4_alea_", u$p4_alea_dominant, i18n),
    stringsAsFactors = FALSE)
  names(tab) <- c(i18n$t("p4_col_ugf"), i18n$t("p4_col_vocation"),
                  i18n$t("p4_brut"), i18n$t("p4_pertes"), i18n$t("p4_net"),
                  i18n$t("p4_geometrique"), i18n$t("p4_taux_exige"),
                  i18n$t("p4_decision"), i18n$t("p4_alea_dominant"))
  a <- res$ruine$aleas
  ru <- data.frame(
    .p4_lib("p4_alea_", a$alea, i18n),
    .p4_eur(a$perte_sinistre_eur, language),
    .p4_pct(a$part_capital, language, 1L),
    formatC(a$annees_gain_net, format = "f", digits = 1L,
            decimal.mark = if (identical(language, "en")) "." else ","),
    .p4_pct(a$probabilite_horizon, language, 1L),
    ifelse(is.na(a$ugf_concentrante), "\u2014", a$ugf_concentrante),
    stringsAsFactors = FALSE)
  names(ru) <- c(i18n$t("p4_col_alea"), i18n$t("p4_ruine_perte"),
                 i18n$t("p4_ruine_part"), i18n$t("p4_ruine_annees"),
                 i18n$t("p4_ruine_proba"), i18n$t("p4_ruine_concentrante"))
  s <- res$synthese
  list(
    title = i18n$t("p4_titre"),
    note = if (isTRUE(res$signal_seulement)) i18n$t("p4_signal_msg") else i18n$t("p4_explication"),
    table = tab,
    forest = sprintf("%s : %s ; %s : %s ; %s : %s", i18n$t("p4_synth_net"),
                     .p4_pct(s$rendement_net_foret, language),
                     i18n$t("p4_synth_part_neg"),
                     .p4_pct(s$part_capital_ecart_negatif, language, 1L),
                     i18n$t("p4_synth_pertes"),
                     .p4_eur(s$pertes_attendues_eur_an, language, "/an")),
    ruine_title = i18n$t("p4_ruine_titre"),
    ruine = ru
  )
}
