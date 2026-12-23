# Affichage de P4 (rendement net du risque, spec 072) : constructeurs HTML purs.
#
# Aucune logique metier : les chiffres sont ceux du coeur, transmis par
# `p4_calculer()` (service_p4.R), mis en forme ici sans recalcul. Pas d'ambre :
# ce contenu n'est pas genere par l'IA (CLAUDE.md, regle des couleurs).

#' Format a proportion as a percentage
#' @param x Numeric proportion (0.03 for 3 %).
#' @param lang `"fr"` or `"en"`.
#' @param digits Decimals.
#' @noRd
.p4_pct <- function(x, lang = "fr", digits = 2L) {
  ifelse(is.na(x), "\u2014",
         paste0(formatC(100 * x, format = "f", digits = digits,
                        decimal.mark = if (identical(lang, "en")) "." else ","), " %"))
}

#' Format an amount in euros
#' @noRd
.p4_eur <- function(x, lang = "fr", suffixe = "") {
  ifelse(is.na(x), "\u2014",
         paste0(formatC(x, format = "f", digits = 0, big.mark = "\u202f",
                        decimal.mark = if (identical(lang, "en")) "." else ","),
                "\u00a0\u20ac", suffixe))
}

#' Translated label of a P4 key (vocation, decision, hazard)
#' @noRd
.p4_lib <- function(prefixe, cle, i18n) {
  vapply(as.character(cle), function(k) {
    if (is.na(k)) "\u2014" else i18n$t(paste0(prefixe, k))
  }, character(1), USE.NAMES = FALSE)
}

#' Plain HTML table
#' @noRd
.p4_table <- function(entetes, lignes) {
  htmltools::tags$table(
    class = "table table-sm table-striped align-middle mb-2",
    htmltools::tags$thead(htmltools::tags$tr(lapply(entetes, htmltools::tags$th))),
    htmltools::tags$tbody(lapply(lignes, function(l) {
      htmltools::tags$tr(lapply(l, function(c) htmltools::tags$td(c)))
    }))
  )
}

#' Warnings and error of a P4 result, as readable notes
#' @noRd
.p4_notes <- function(res, i18n) {
  notes <- list()
  if (!is.null(res$erreur)) {
    notes <- c(notes, list(htmltools::div(class = "alert alert-warning py-1 mb-2",
                                          i18n$t(res$erreur))))
  }
  pu <- res$prix_ugf
  if (is.data.frame(pu) && any(pu$source == "aucune")) {
    notes <- c(notes, list(htmltools::div(
      class = "text-muted small",
      sprintf(i18n$t("p4_prix_sans_diametre_fmt"), sum(pu$source == "aucune")))))
  }
  for (k in res$avertissements) {
    d <- res$avertissements_detail[[k]]
    if (!is.null(d) && identical(d$n, 0L)) next
    notes <- c(notes, list(htmltools::div(class = "text-muted small",
                                                  .p4_avertissement_texte(
                                                    i18n, k, d))))
  }
  notes
}

#' Text of a P4 warning; the price warning names the tab and the button
#' where prices are entered, read from the i18n (mission 285). With a `detail`
#' (mission 295) the text says for how many UGF the warning holds (and which
#' ones when there are ten or fewer), and for which species when only some UGF
#' lack a price. Species are shown by their readable name.
#' @param detail `list(n, total, labels, essences, sans_essence)` or `NULL`.
#' @noRd
.p4_avertissement_texte <- function(i18n, cle, detail = NULL) {
  liste <- if (!is.null(detail) && length(detail$labels) &&
               length(detail$labels) <= 10L) {
    sprintf(i18n$t("p4_av_ugf_liste"), paste(detail$labels, collapse = ", "))
  }
  if (identical(cle, "p4_av_prix_absent")) {
    ou <- list(i18n$t("tab_selection"), i18n$t("tab_tableau_ug"), i18n$t("p4_prix_ouvrir"))
    partiel <- !is.null(detail) && detail$n > 0L && detail$n < detail$total
    if (!partiel) {
      base <- do.call(sprintf, c(list(i18n$t(cle)), ou))
      # Aucune UGF n'a d'essence : seul cas ou relancer le calcul peut aider.
      if (!is.null(detail) && detail$n > 0L && detail$sans_essence == detail$total) {
        base <- paste(base, sprintf(i18n$t("p4_av_aucune_essence"),
                                    .pipeline_chemin_recalcul(i18n)))
      }
      return(base)
    }
    noms <- vapply(detail$essences, function(e) p4_essence_nom(i18n, e), character(1))
    quoi <- c(if (length(noms)) sprintf(i18n$t("p4_av_essences"), paste(noms, collapse = ", ")),
              if (detail$sans_essence > 0L) sprintf(i18n$t("p4_av_sans_essence"),
                                                    detail$sans_essence),
              liste)
    return(do.call(sprintf, c(list(i18n$t("p4_av_prix_absent_n"), detail$n,
                                   paste(quoi, collapse = " ; ")), ou)))
  }
  if (identical(cle, "p4_av_sans_essence_ugf") && !is.null(detail)) {
    return(sprintf(i18n$t(cle), detail$n,
                   if (is.null(liste)) "" else paste0(" (", liste, ")"),
                   i18n$t("p4_av_essence_bd_vide")))
  }
  if (identical(cle, "p4_av_capital_invalide") && !is.null(detail) && detail$n > 0L) {
    return(sprintf(i18n$t("p4_av_capital_invalide_n"), detail$n,
                   if (is.null(liste)) "" else paste0(" (", liste, ")")))
  }
  i18n$t(cle)
}

#' Column header with its help "i" (mission 295, reprise 1)
#' @param i18n An i18n object.
#' @param cle i18n key of the header; its help is `<cle>_aide`.
#' @noRd
.p4_entete_aide <- function(cle, i18n) {
  htmltools::tagList(i18n$t(cle), " ",
                     info_popover_in_label(i18n$t(paste0(cle, "_aide")), placement = "bottom"))
}

#' P4 detail of the family P: one row per UGF
#'
#' Gross yield split into net yield and expected losses, required rate,
#' decision, dominant hazard, precision flag, and the geometric yield next to
#' the net yield. A UGF flagged "signal only" shows no decision.
#'
#' @param res Output of [p4_calculer()].
#' @param i18n An i18n object.
#' @return An htmltools tag, or `NULL` when P4 is absent.
#' @noRd
p4_panel <- function(res, i18n) {
  if (is.null(res)) return(NULL)
  lang <- i18n$language %||% "fr"
  corps <- if (!is.null(res$erreur) || is.null(res$units$P4)) NULL else {
    u <- res$units
    dec <- p4_decision_affichable(u)
    lignes <- lapply(seq_len(nrow(u)), function(i) {
      list(
        u$label[i],
        if (isTRUE(u$p4_declaree[i])) .p4_lib("p4_vocation_", u$vocation[i], i18n) else "\u2014",
        .p4_pct(u$p4_rendement_brut[i], lang),
        .p4_pct(u$p4_pertes_attendues[i], lang),
        htmltools::strong(.p4_pct(u$P4[i], lang)),
        .p4_pct(u$p4_rendement_geometrique[i], lang),
        .p4_pct(u$p4_taux_exige[i], lang),
        if (!isTRUE(u$p4_declaree[i])) {
          htmltools::span(class = "text-muted", i18n$t("p4_non_declaree"))
        } else if (is.na(dec[i])) {
          htmltools::span(class = "badge text-bg-warning", i18n$t("p4_signal_seulement"))
        } else {
          htmltools::span(class = "badge text-bg-light border",
                          .p4_lib("p4_decision_", dec[i], i18n))
        },
        .p4_lib("p4_alea_", u$p4_alea_dominant[i], i18n),
        if (is.na(u$p4_pareto_statut[i])) "\u2014" else i18n$t(paste0("p4_pareto_", u$p4_pareto_statut[i]))
      )
    })
    .p4_table(
      c(i18n$t("p4_col_ugf"), i18n$t("p4_col_vocation"), i18n$t("p4_brut"),
        i18n$t("p4_pertes"), i18n$t("p4_net"), i18n$t("p4_geometrique"),
        i18n$t("p4_taux_exige"), i18n$t("p4_decision"),
        i18n$t("p4_alea_dominant"), i18n$t("p4_pareto")),
      lignes)
  }
  bslib::card(
    bslib::card_header(i18n$t("p4_titre")),
    bslib::card_body(
      htmltools::p(class = "text-muted small mb-2", i18n$t("p4_explication")),
      if (isTRUE(res$signal_seulement)) {
        htmltools::div(class = "alert alert-warning py-1 mb-2", i18n$t("p4_signal_msg"))
      },
      .p4_notes(res, i18n),
      corps
    )
  )
}

#' P4 in the forest synthesis: summary, ruin risk by hazard
#'
#' @param res Output of [p4_calculer()].
#' @param i18n An i18n object.
#' @return An htmltools tag, or `NULL` when P4 is absent.
#' @noRd
p4_synthese_panel <- function(res, i18n) {
  if (is.null(res)) return(NULL)
  lang <- i18n$language %||% "fr"
  s <- res$synthese
  r <- res$ruine
  if (!is.null(res$erreur) || is.null(s) || is.null(r)) {
    return(bslib::card(fill = FALSE, class = "flex-shrink-0",
                       bslib::card_header(i18n$t("p4_synth_titre")),
                       bslib::card_body(fill = FALSE, .p4_notes(res, i18n))))
  }
  resume <- .p4_table(
    lapply(c("p4_synth_net", "p4_synth_part_neg", "p4_synth_pertes", "p4_synth_alea"),
           .p4_entete_aide, i18n = i18n),
    list(list(
      htmltools::strong(.p4_pct(s$rendement_net_foret, lang)),
      .p4_pct(s$part_capital_ecart_negatif, lang, 1L),
      .p4_eur(s$pertes_attendues_eur_an, lang, "/an"),
      .p4_lib("p4_alea_", s$alea_dominant_foret, i18n)
    )))
  a <- r$aleas
  lignes <- lapply(seq_len(nrow(a)), function(i) {
    list(
      .p4_lib("p4_alea_", a$alea[i], i18n),
      .p4_eur(a$perte_sinistre_eur[i], lang),
      .p4_pct(a$part_capital[i], lang, 1L),
      formatC(a$annees_gain_net[i], format = "f", digits = 1L,
              decimal.mark = if (identical(lang, "en")) "." else ","),
      .p4_pct(a$probabilite_horizon[i], lang, 1L),
      if (is.na(a$ugf_concentrante[i])) "\u2014" else a$ugf_concentrante[i],
      if (isTRUE(a$exposition_depassee[i])) {
        htmltools::span(class = "badge text-bg-warning", i18n$t("p4_ruine_depasse"))
      } else i18n$t("p4_ruine_ok")
    )
  })
  ruine <- .p4_table(
    lapply(c("p4_col_alea", "p4_ruine_perte", "p4_ruine_part", "p4_ruine_annees",
             "p4_ruine_proba", "p4_ruine_concentrante", "p4_ruine_plafond"),
           .p4_entete_aide, i18n = i18n),
    lignes)
  # Mission 306 : ni remplissage ni retrecissement, sinon la carte du plan
  # (plus haute) l'ecrase dans l'onglet.
  bslib::card(
    fill = FALSE, class = "flex-shrink-0",
    bslib::card_header(i18n$t("p4_synth_titre")),
    bslib::card_body(
      fill = FALSE,
      if (isTRUE(res$signal_seulement)) {
        htmltools::div(class = "alert alert-warning py-1 mb-2", i18n$t("p4_signal_msg"))
      },
      .p4_notes(res, i18n),
      resume,
      htmltools::h6(class = "mt-2", i18n$t("p4_ruine_titre")),
      ruine
    )
  )
}
