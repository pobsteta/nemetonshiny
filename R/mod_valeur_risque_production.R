# Vue "Production de valeur" de l'onglet Valeur & risque (spec 076, lot 2,
# mission 249). Aucune logique metier : on affiche ce que rend
# nemeton::production_valeur() ; rien n'est recalcule (ni delta, ni taux, ni
# part, ni statut). Un champ NA s'affiche "non disponible", jamais 0.

# Montant avec decimales (delta en euros par hectare et par an) ; NA = non disponible.
.vr_prod_eur2 <- function(x, i18n) {
  if (.vr_na(x)) return(i18n$t("vr_prod_non_dispo"))
  paste0(if (x < 0) "\u2212" else "", .vr_num(abs(x), i18n, 2), .vr_nbsp, "\u20ac")
}

.vr_prod_eur_ha_an <- function(x, i18n) {
  if (.vr_na(x)) return(i18n$t("vr_prod_non_dispo"))
  paste0(.vr_prod_eur2(x, i18n), "/", sub("^\u20ac/", "", i18n$t("vr_prod_unite")))
}

.vr_prod_pct <- function(x, i18n) {
  if (.vr_na(x)) return(i18n$t("vr_prod_non_dispo"))
  .vr_pct(x, i18n)
}

# Cle i18n de la raison d'un statut indicatif ; NULL si inconnue (code brut affiche).
.vr_prod_cle_raison <- function(x) {
  prod <- c(part_composition_non_mesurable = "vr_prod_r_comp_non_mes",
            vente_sans_volume = "vr_prod_r_vente_sans_vol",
            tarif_different = "vr_prod_r_tarif_diff",
            precomptage_different = "vr_prod_r_precomptage",
            coupes_apres_inventaire = "vr_prod_r_coupes_apres",
            accroissement_net_negatif = "vr_prod_r_accr_neg",
            recrutement_non_separe = "vr_prod_r_recrutement",
            deflateur_annee_non_publiee = "vr_prod_r_defl_ann",
            gradient_prix_negatif = "vr_prod_r_gradient_neg",
            ecorce_sous_ecorce = "vr_prod_r_ecorce",
            prix_date_apres_t1 = "vr_prod_r_prix_apres_t1",
            essence_nouvelle = "vr_prod_r_ess_nouvelle",
            essence_disparue = "vr_prod_r_ess_disparue",
            tarif_absent = "vr_prod_r_tarif_absent",
            prix_classe_suivante_absent = "vr_prod_r_prix_cl_suiv",
            accroissement_absent = "vr_prod_r_accr_absent")
  lot1 <- c(id_placette_absent = "rais_idplac", surface_placette_absente = "rais_surfpl",
            poids_absent = "rais_poids", moins_de_deux_placettes = "rais_deuxpl",
            fourchette_non_calculable = "rais_fourch",
            ventes_sans_lot_recentes = "rais_ventes", bilan_non_calculable = "rais_nocalc")
  if (x %in% names(prod)) return(unname(prod[[x]]))
  if (x %in% names(lot1)) return(paste0("valeur_risque_", lot1[[x]]))
  NULL
}

# Statut (et raisons traduites) ; un NA n'est jamais presente comme complet.
.vr_prod_statut_texte <- function(r, i18n) {
  st <- as.character(r$statut %||% NA)[1]
  cle <- switch(if (is.na(st)) "" else st,
    complet = "vr_prod_st_complet", indicatif = "vr_prod_st_indicatif",
    sans_second_inventaire = "vr_prod_st_sans_second",
    sans_accroissement = "vr_prod_st_sans_accr",
    croissance_nulle_ou_negative = "vr_prod_st_croiss_nulle", "vr_prod_st_autre")
  txt <- i18n$t(cle)
  rs <- as.character(unlist(r$indicatif_raisons))
  if (identical(st, "indicatif") && length(rs)) {
    lis <- vapply(rs, function(x) {
      k <- .vr_prod_cle_raison(x)
      if (is.null(k)) x else i18n$t(k)
    }, "")
    txt <- paste0(txt, " ", paste(lis, collapse = " ; "))
  } else if (identical(st, "indicatif")) {
    txt <- i18n$t("vr_prod_st_indic_nu")   # indicatif sans raison : pas de tiret seul
  }
  txt
}

# Denominateur du taux de fonctionnement, traduit (code brut seulement si inconnu).
.vr_prod_denominateur <- function(x, i18n) {
  if (.vr_na(x)) return(i18n$t("vr_prod_non_dispo"))
  cle <- switch(as.character(x), capital_moyen = "vr_prod_den_capital_moyen",
                vc_t1 = "vr_prod_den_vc_t1", NULL)
  if (is.null(cle)) as.character(x) else i18n$t(cle)
}

# Taux r : une valeur, ou la fourchette (min - max) quand il varie selon la vocation.
.vr_prod_taux_r <- function(x, i18n) {
  v <- suppressWarnings(as.numeric(unlist(x)))
  v <- v[is.finite(v)]
  if (!length(v)) return(i18n$t("vr_prod_non_dispo"))
  if (length(unique(v)) == 1L) return(.vr_pct(v[1], i18n))
  paste0(.vr_pct(min(v), i18n), " \u2013 ", .vr_pct(max(v), i18n))
}

# Source du taux r, traduite avec les libelles du lot 1.
.vr_prod_source_taux <- function(x, i18n) {
  if (.vr_na(x)) return(i18n$t("vr_prod_non_dispo"))
  cle <- switch(as.character(x), proprietaire = "valeur_risque_taux_prop",
                vocation = "valeur_risque_taux_voc", NULL)
  if (is.null(cle)) as.character(x) else i18n$t(cle)
}

# Avertissements propres au lot 2 : ceux du lot 1 sont relayes par le bilan.
.vr_prod_avertissements <- function(avs) {
  Filter(function(a) any(grepl("^nemeton_vr_prod_", a$classes %||% character(0))), avs %||% list())
}

# Barre empilee volume / composition (parts en valeur absolue, jamais le mot "prix").
.vr_prod_barre <- function(vol, comp, i18n) {
  if (.vr_na(vol) || .vr_na(comp)) return(NULL)
  tot <- abs(vol) + abs(comp)
  if (!is.finite(tot) || tot <= 0) return(NULL)
  seg <- function(w, cls, lib) {
    htmltools::tags$div(class = paste("progress-bar", cls),
      style = sprintf("width:%s%%", format(round(100 * w / tot, 2), nsmall = 0, trim = TRUE)),
      title = lib, lib)
  }
  htmltools::tags$div(class = "progress mb-2", role = "img",
    seg(abs(vol), "bg-success", i18n$t("vr_prod_volume")),
    seg(abs(comp), "bg-warning text-dark", i18n$t("vr_prod_composition")))
}

# Tableau par classe / par UGF : colonnes connues presentes seulement.
.vr_prod_tableau <- function(d, colonnes, i18n) {
  col <- colonnes[names(colonnes) %in% names(d)]
  if (!is.data.frame(d) || !nrow(d) || !length(col)) return(NULL)
  .vr_table(vapply(col, function(k) i18n$t(k), ""),
    lapply(seq_len(nrow(d)), function(i) {
      lapply(names(col), function(n) {
        v <- d[[n]][i]
        if (is.numeric(v) && grepl("eur|delta", n)) .vr_prod_eur2(v, i18n) else .vr_cell(v, i18n)
      })
    }))
}

.vr_prod_niveau <- function(d, i18n) {
  if (!is.data.frame(d) || !"niveau" %in% names(d)) return(NULL)
  n <- unique(stats::na.omit(as.character(d$niveau)))
  m <- if ("methode_passage" %in% names(d)) unique(stats::na.omit(as.character(d$methode_passage))) else character(0)
  htmltools::tags$div(class = "text-muted small",
    if (identical(n, "arbre")) i18n$t("vr_prod_niveau_arbre")
    else i18n$t("vr_prod_niveau_classe"),
    if (identical(m, "log")) paste0(" ", i18n$t("vr_prod_meth_log"))
    else if (identical(m, "passage")) paste0(" ", i18n$t("vr_prod_meth_passage")))
}

#' Vue "Production de valeur" : rend `production_valeur()` tel quel
#' @param r Result of `service_production_valeur()` (or `production_valeur()`).
#' @param i18n Translator.
#' @noRd
.vr_prod_ui <- function(r, i18n) {
  if (is.null(r)) return(NULL)
  p <- r$production %||% list()
  delta <- p$delta_eur_ha_an
  mode <- as.character(r$mode %||% NA)[1]
  mesure <- identical(mode, "mesure")
  titre <- htmltools::tags$h5(i18n$t("vr_prod_titre"),
    " ", info_popover(i18n$t("vr_prod_info_p4")))
  statut <- htmltools::tags$div(class = "text-muted", .vr_prod_statut_texte(r, i18n))
  sommier <- if (identical(r$avec_sommier, FALSE)) {
    htmltools::tags$div(class = "text-muted small", i18n$t("vr_prod_sans_sommier"))
  }
  # Sans resultat : "production non calculable", jamais 0.
  if (.vr_na(delta) && !(mode %in% c("mesure", "reference"))) {
    raison <- if (identical(r$statut, "sans_accroissement")) "vr_prod_non_calc_acc" else "vr_prod_non_calc_un"
    return(htmltools::tagList(titre,
      htmltools::tags$div(class = "alert alert-info",
        htmltools::tags$strong(i18n$t("vr_prod_non_calc")), " ", i18n$t(raison)),
      statut, sommier, .vr_liste_avertissements(.vr_prod_avertissements(r$avertissements), i18n)))
  }
  lib_mode <- if (mesure) i18n$t("vr_prod_mesure") else i18n$t("vr_prod_reference")
  # Le coeur ne rend pas la source de la table d'accroissement : rien a lire ici.
  fo <- r$fourchette$delta_eur_ha_an
  fourch <- if (!is.null(fo) && length(fo) == 2L) {
    meth <- .vr_methode_fourchette(r$fourchette, i18n) %||% ""
    htmltools::tags$div(class = "text-muted small",
      sprintf(i18n$t("vr_prod_fourchette"),
              paste0(.vr_prod_eur2(fo[1], i18n), " \u2013 ", .vr_prod_eur2(fo[2], i18n)), meth))
  }
  # Effet de volume / effet de composition
  non_mes <- "part_composition_non_mesurable" %in% as.character(unlist(r$indicatif_raisons)) ||
    .vr_na(p$part_composition_eur_ha_an)
  effets <- htmltools::tagList(
    htmltools::tags$h6(i18n$t("vr_prod_t_effets")),
    .vr_prod_barre(p$part_volume_eur_ha_an, p$part_composition_eur_ha_an, i18n),
    .vr_ligne(i18n$t("vr_prod_volume"), .vr_prod_eur_ha_an(p$part_volume_eur_ha_an, i18n)),
    if (non_mes) {
      htmltools::tags$div(class = "text-muted", i18n$t("vr_prod_comp_non_mes"))
    } else {
      htmltools::tagList(
        .vr_ligne(i18n$t("vr_prod_composition"),
                  paste0(.vr_prod_eur_ha_an(p$part_composition_eur_ha_an, i18n),
                         " (", .vr_prod_pct(p$part_composition_pct, i18n), ")")),
        if (mesure) htmltools::tags$div(class = "text-muted small",
                                        i18n$t("vr_prod_comp_indic")))
    })
  # Taux de fonctionnement
  tf <- r$taux_fonctionnement
  fonct <- if (!is.null(tf)) htmltools::tagList(
    htmltools::tags$h6(i18n$t("vr_prod_t_taux_fonct")),
    .vr_ligne(i18n$t("vr_prod_t_taux_fonct"), .vr_prod_pct(tf$valeur, i18n)),
    htmltools::tags$div(class = "text-muted small",
      sprintf(i18n$t("vr_prod_taux_denom"), .vr_prod_denominateur(tf$denominateur, i18n),
              .vr_prod_eur2(tf$vc_eur_ha, i18n))),
    htmltools::tags$div(class = "text-muted small",
      sprintf(i18n$t("vr_prod_taux_r"), .vr_prod_taux_r(tf$taux_r, i18n),
              .vr_prod_source_taux(tf$source_taux_r, i18n))),
    if (!.vr_na(tf$ecart)) htmltools::tags$div(class = "text-muted small",
      sprintf(i18n$t("vr_prod_taux_ecart"), .vr_prod_pct(tf$ecart, i18n))),
    htmltools::tags$div(class = "text-muted small fst-italic", i18n$t("vr_prod_avant_risque")))
  # Taux de prelevement
  pr <- r$prelevement
  lecture <- if (is.null(pr) || .vr_na(pr$lecture)) NULL else switch(as.character(pr$lecture),
    stable = i18n$t("vr_prod_prel_stable"), capitalisation = i18n$t("vr_prod_prel_capital"),
    decapitalisation = i18n$t("vr_prod_prel_decap"), as.character(pr$lecture))
  preleve <- if (!is.null(pr)) htmltools::tagList(
    htmltools::tags$h6(i18n$t("vr_prod_t_prelevement")),
    .vr_ligne(i18n$t("vr_prod_prel_vol"), .vr_prod_pct(pr$taux_volume, i18n)),
    .vr_ligne(i18n$t("vr_prod_prel_val"), .vr_prod_pct(pr$taux_valeur, i18n)),
    htmltools::tags$div(class = "text-muted small", i18n$t("vr_prod_prel_repere")),
    if (!is.null(lecture)) htmltools::tags$div(class = "text-muted small", lecture),
    if (!mesure) htmltools::tags$div(class = "text-muted small",
      paste0(i18n$t("vr_prod_prel_ref"), " \u2014 ", i18n$t("vr_prod_prel_nature"))))
  # Ecart reference - mesure (seulement si les deux modes sont calcules)
  ecart <- if (!is.null(r$reference) && !.vr_na(r$ecart_reference_mesure_eur_ha_an)) {
    htmltools::tagList(
      htmltools::tags$h6(i18n$t("vr_prod_t_ecart")),
      .vr_ligne(i18n$t("vr_prod_t_ecart"),
                .vr_prod_eur_ha_an(r$ecart_reference_mesure_eur_ha_an, i18n)),
      if (length(r$ecart_reference_mesure_causes)) {
        htmltools::tags$div(class = "text-muted small", i18n$t("vr_prod_causes"))
      })
  }
  # Effet des cours : pour memoire, hors du calcul
  ev <- r$effet_des_cours$reevaluation_pour_memoire_eur
  cours <- htmltools::tagList(
    htmltools::tags$h6(i18n$t("vr_prod_t_cours")),
    htmltools::tags$div(class = "text-muted",
      if (.vr_na(ev)) i18n$t("vr_prod_cours_non_mes")
      else sprintf(i18n$t("vr_prod_cours_memoire"), .vr_eur(ev, i18n))))
  # Tableaux (mode mesure) ; niveau et methode rappeles
  cl <- if (mesure) .vr_prod_tableau(r$par_classe,
    c(essence = "vr_prod_col_essence", classe_diametre_cm = "vr_prod_col_classe",
      delta_eur_ha_an = "vr_prod_col_delta"), i18n)
  ug <- if (mesure) .vr_prod_tableau(r$par_ugf,
    c(id_ugf = "vr_prod_col_ugf", delta_eur_ha_an = "vr_prod_col_delta",
      variation_capital_eur_ha_an = "vr_prod_col_variation"), i18n)
  tabs <- if (!is.null(cl) || !is.null(ug)) htmltools::tagList(
    if (!is.null(cl)) htmltools::tagList(htmltools::tags$h6(i18n$t("vr_prod_t_classe")),
      .vr_prod_niveau(r$par_classe, i18n), cl),
    if (!is.null(ug)) htmltools::tagList(htmltools::tags$h6(i18n$t("vr_prod_t_ugf")),
      .vr_prod_niveau(r$par_ugf, i18n), ug,
      if ("variation_capital_eur_ha_an" %in% names(r$par_ugf)) {
        htmltools::tags$div(class = "text-muted small", i18n$t("vr_prod_note_ugf_brut"))
      }),
    htmltools::tags$div(class = "text-muted small", i18n$t("vr_prod_note_pas_parts")))
  htmltools::tagList(
    titre,
    htmltools::tags$div(class = "d-flex justify-content-between",
      htmltools::tags$span(lib_mode), htmltools::tags$strong(.vr_prod_eur_ha_an(delta, i18n))),
    fourch,
    # Net de la mortalite : mode mesure seulement ; en reference, brut et arbres sains (D89).
    htmltools::tags$div(class = "text-muted small",
      i18n$t(if (!mesure) "vr_prod_brut_sain" else if (.vr_prod_sinistres_a_part(r)) "vr_prod_net_de"
             else "vr_prod_net_de_sans_sin")),
    if (!.vr_na(delta) && delta < 0) {
      htmltools::tags$div(class = "alert alert-warning", i18n$t("vr_prod_decroissance"))
    },
    if (!.vr_na(p$croissance_valeur_eur)) htmltools::tags$div(class = "text-muted small",
      sprintf(i18n$t("vr_prod_croissance"), .vr_eur(p$croissance_valeur_eur, i18n))),
    statut, sommier, effets, fonct, preleve, ecart, cours, tabs,
    .vr_liste_avertissements(.vr_prod_avertissements(r$avertissements), i18n))
}

# TRUE si le coeur compte les pertes des sinistres exceptionnels a part (fichier de sinistres
# declare complet : `comptes_actifs$pertes_catastrophiques` chiffre) ; sinon elles restent dans delta.
.vr_prod_sinistres_a_part <- function(r) {
  v <- r$comptes_actifs$pertes_catastrophiques
  is.numeric(v) && length(v) == 1L && !is.na(v)
}
