# Encart "Votre parcelle et la croissance libre" (mission 333), regles de
# l'etude du 2026-12-21 (par. 5) : un ecart, une comparaison, jamais une preuve.

.vr_ecl_num <- function(x, i18n, signe = FALSE) {
  if (.vr_na(x)) return(i18n$t("vr_prod_non_dispo"))
  x <- round(x, 1)
  paste0(if (x < 0) "\u2212" else if (signe && x > 0) "+" else "", .vr_num(abs(x), i18n, 1))
}

.vr_ecl_ou <- function(niveau, i18n) {
  i18n$t(switch(as.character(niveau), ser = "vr_ecl_ou_ser", greco = "vr_ecl_ou_greco",
                "vr_ecl_ou_france"))
}

.vr_ecl_niveau <- function(niveau, i18n) {
  i18n$t(switch(as.character(niveau), ser = "vr_ecl_niv_ser", greco = "vr_ecl_niv_greco",
                "vr_ecl_niv_france"))
}

# Phrase-type d'une UGF ; sans variation lisible, seule la reference est dite.
.vr_ecl_phrase <- function(r, i18n) {
  intervalle <- if (.vr_na(r$croissance_libre_bas) || .vr_na(r$croissance_libre_haut)) {
    i18n$t("vr_ecl_sans_intervalle")
  } else {
    sprintf(i18n$t("vr_ecl_intervalle"), .vr_ecl_num(r$croissance_libre_bas, i18n),
            .vr_ecl_num(r$croissance_libre_haut, i18n))
  }
  v <- r$variation_m3_ha_an
  debut <- if (.vr_na(v)) {
    i18n$t("vr_ecl_variation_inconnue")
  } else {
    sprintf(i18n$t(if (v < 0) "vr_ecl_baisse" else "vr_ecl_hausse"), .vr_ecl_num(abs(v), i18n))
  }
  libre <- if (.vr_na(r$croissance_libre_m3_ha_an)) {
    i18n$t("vr_ecl_reference_inconnue")
  } else {
    sprintf(i18n$t("vr_ecl_libre"), .vr_ecl_ou(r$niveau_utilise, i18n),
            .vr_ecl_num(r$croissance_libre_m3_ha_an, i18n), intervalle)
  }
  paste(debut, libre, i18n$t("vr_ecl_pas_preuve"))
}

.vr_ecl_bloc <- function(r, i18n) {
  ecart <- if (!.vr_na(r$ecart_m3_ha_an)) {
    htmltools::tags$div(sprintf(
      i18n$t("vr_ecl_ecart"), .vr_ecl_num(r$ecart_m3_ha_an, i18n, TRUE),
      .vr_ecl_num(r$ecart_bas, i18n, TRUE), .vr_ecl_num(r$ecart_haut, i18n, TRUE)))
  }
  observee <- if (!.vr_na(r$croissance_observee_m3_ha_an)) {
    htmltools::tags$div(sprintf(i18n$t("vr_ecl_observee"),
                                .vr_ecl_num(r$croissance_observee_m3_ha_an, i18n),
                                .vr_ecl_num(r$prelevements_m3_ha_an, i18n)))
  }
  campagnes <- if (.vr_na(r$campagnes)) i18n$t("vr_prod_non_dispo") else gsub(",\\s*", ", ", r$campagnes)
  htmltools::tags$div(
    class = "mb-3",
    htmltools::tags$h6(r$nom),
    htmltools::tags$p(class = "mb-1", .vr_ecl_phrase(r, i18n)),
    ecart, observee,
    htmltools::tags$div(class = "text-muted small",
      sprintf(i18n$t("vr_ecl_provenance"), .vr_ecl_niveau(r$niveau_utilise, i18n), campagnes)),
    htmltools::tags$div(class = "text-muted small",
      i18n$t(paste0("vr_ecl_st_", r$statut))))
}

#' Encart "your plot and free growth"
#' @param x Result of `service_croissance_libre()` or `NULL` (balance not computed).
#' @param deux_inventaires Whether two inventories are available.
#' @param i18n Translator.
#' @noRd
.vr_ecl_ui <- function(x, deux_inventaires, i18n) {
  corps <- if (is.null(x)) {
    htmltools::tags$p(class = "text-muted",
      i18n$t(if (deux_inventaires) "vr_ecl_calculer" else "vr_ecl_deux_inventaires"))
  } else if (!identical(x$etat, "ok")) {
    htmltools::tags$p(class = "text-muted", i18n$t(switch(x$etat,
      un_inventaire = "vr_ecl_deux_inventaires", coeur_absent = "vr_ecl_coeur_absent",
      "vr_ecl_erreur")))
  } else {
    htmltools::tagList(
      htmltools::tags$p(class = "small", i18n$t("vr_ecl_brute")),
      if (!is.null(x$prelevements_raison)) {
        htmltools::tags$div(class = "alert alert-warning", i18n$t(
          if (x$prelevements_raison == "plusieurs_ugf") "vr_ecl_prel_plusieurs"
          else "vr_ecl_prel_sommier"))
      },
      lapply(seq_len(nrow(x$table)), function(i) .vr_ecl_bloc(x$table[i, , drop = FALSE], i18n)))
  }
  htmltools::tagList(htmltools::tags$h5(i18n$t("vr_ecl_titre")), corps)
}
