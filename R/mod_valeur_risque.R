# Onglet "Valeur & risque" (spec 076, lot 1, mission 184).
# Aucune logique metier : tout passe par service_valeur_risque().

.vr_nbsp <- "\u00a0"

# Separateurs selon la langue : fr = espace insecable / virgule, en = virgule / point.
.vr_sep <- function(i18n) if (identical(i18n$language, "en")) "," else .vr_nbsp
.vr_dec <- function(i18n) if (identical(i18n$language, "en")) "." else ","

.vr_na <- function(x) is.null(x) || length(x) != 1L || is.na(x)

# Montant en euros ; NA = "inconnu", jamais 0 ni "NA".
.vr_eur <- function(x, i18n) {
  if (.vr_na(x)) return(i18n$t("valeur_risque_inconnu"))
  s <- format(round(abs(x)), big.mark = .vr_sep(i18n), scientific = FALSE, trim = TRUE)
  paste0(if (x < 0) "\u2212" else "", s, .vr_nbsp, "\u20ac")
}

# Nombre quelconque (prix, volume) ; NA = "inconnu".
.vr_num <- function(x, i18n, digits = 2) {
  if (.vr_na(x)) return(i18n$t("valeur_risque_inconnu"))
  format(round(x, digits), big.mark = .vr_sep(i18n), decimal.mark = .vr_dec(i18n),
         scientific = FALSE, trim = TRUE)
}

# Cellule de tableau : NA = "inconnu".
.vr_cell <- function(x, i18n) {
  if (.vr_na(x)) return(i18n$t("valeur_risque_inconnu"))
  as.character(x)
}

# Motif d'un element ecarte : traduit s'il est connu, sinon valeur brute.
.vr_motif_ecarte <- function(x, i18n) {
  cles <- c(hors_ugf = "valeur_risque_mot_hors_ugf",
            ugf_inconnue = "valeur_risque_mot_ugf_inconnue")
  # Le code du coeur reste affiche entre parentheses (reperable, test existant).
  if (!.vr_na(x) && as.character(x) %in% names(cles)) {
    return(paste0(i18n$t(cles[[as.character(x)]]), " (", as.character(x), ")"))
  }
  .vr_cell(x, i18n)
}

# Methode de la fourchette ; NULL si le champ est absent ou inconnu.
.vr_methode_fourchette <- function(f, i18n) {
  m <- tryCatch(as.character(f$methode)[1], error = function(e) NA_character_)
  if (is.null(m) || is.na(m)) return(NULL)
  cle <- switch(m, appariee = "valeur_risque_f_meth_app",
                independante = "valeur_risque_f_meth_ind", NULL)
  if (is.null(cle)) return(NULL)
  i18n$t(cle)
}

.vr_pct <- function(x, i18n) {
  if (.vr_na(x)) return(i18n$t("valeur_risque_inconnu"))
  paste0(format(round(x * 100, 2), decimal.mark = .vr_dec(i18n), trim = TRUE),
         .vr_nbsp, "%")
}

.vr_intervalle <- function(v, i18n) {
  if (is.null(v) || length(v) != 2L) return(i18n$t("valeur_risque_inconnu"))
  paste0(.vr_eur(v[1], i18n), " \u2013 ", .vr_eur(v[2], i18n))
}

.vr_ligne <- function(lib, val) {
  htmltools::tags$div(class = "d-flex justify-content-between",
                      htmltools::tags$span(lib), htmltools::tags$strong(val))
}

.vr_table <- function(entetes, lignes) {
  htmltools::tags$table(
    class = "table table-sm",
    htmltools::tags$thead(htmltools::tags$tr(lapply(entetes, htmltools::tags$th))),
    htmltools::tags$tbody(lapply(lignes, function(l) {
      htmltools::tags$tr(lapply(l, htmltools::tags$td))
    })))
}

.vr_libelle_source <- function(s, i18n) {
  cles <- c(saisie = "valeur_risque_s_saisie", ventes_foret = "valeur_risque_s_ventes",
            reference_ffb = "valeur_risque_s_ffb", reference_onf = "valeur_risque_s_onf")
  s <- as.character(s)
  if (is.na(s)) return(i18n$t("valeur_risque_inconnu"))
  if ( !s %in% names(cles)) return(s)
  i18n$t(cles[[s]])
}

# Statut du calcul, avec les raisons traduites d'un statut indicatif.
.vr_statut_texte <- function(r, i18n) {
  st <- r$statut
  lib <- switch(st, complet = "valeur_risque_st_complet",
                indicatif = "valeur_risque_st_indic",
                sans_flux_en_periode = "valeur_risque_st_nuls",
                "valeur_risque_st_autre")
  txt <- i18n$t(lib)
  rs <- as.character(unlist(r$indicatif_raisons))
  if (st %in% c("indicatif", "sans_second_inventaire") && length(rs)) {
    cles <- c(id_placette_absent = "rais_idplac", surface_placette_absente = "rais_surfpl",
              poids_absent = "rais_poids", moins_de_deux_placettes = "rais_deuxpl",
              fourchette_non_calculable = "rais_fourch",
              ventes_sans_lot_recentes = "rais_ventes", bilan_non_calculable = "rais_nocalc",
              deflateur_annee_non_publiee = "rais_defl")
    lis <- vapply(rs, function(x) {
      if (x %in% names(cles)) i18n$t(paste0("valeur_risque_", cles[[x]])) else x
    }, "")
    txt <- paste0(txt, " ", paste(lis, collapse = " ; "))
  }
  txt
}

# Cle i18n d'un avertissement du coeur, par CLASSE de condition (jamais par
# le texte) ; NULL si la classe n'est pas connue (repli sur le message brut).
.vr_cle_avertissement <- function(classes) {
  table <- c(
    nemeton_vr_flux_non_reparti = "valeur_risque_av_flux",
    nemeton_vr_poste_de_repli = "valeur_risque_av_repli",
    nemeton_vr_arbre_ecarte = "valeur_risque_av_arbres",
    nemeton_vr_plan_inconnu = "valeur_risque_av_plan",
    nemeton_vr_tva_inconnue = "valeur_risque_av_tva",
    nemeton_vr_inventaire_vide = "valeur_risque_av_vide",
    nemeton_vr_flux_hors_periode = "valeur_risque_av_hors_periode",
    nemeton_vr_placette_sans_ugf = "valeur_risque_av_sans_ugf",
    nemeton_vr_placette_sans_surface = "valeur_risque_av_sans_surf",
    nemeton_vr_ugf_flux_inconnue = "valeur_risque_av_ugf_flux",
    nemeton_vr_flux_hors_periode_partiel = "valeur_risque_av_hors_partiel",
    nemeton_vr_placettes_ugf_unique = "valeur_risque_av_ugf_unique",
    nemeton_vr_placette_deplacee = "valeur_risque_av_deplacee",
    nemeton_vr_deflateur_annee_non_publiee = "valeur_risque_av_defl_ann",
    nemeton_vr_contrat_ugf_sans_lien = "valeur_risque_av_sans_lien",
    nemeton_vr_prod_accroissement_absent = "vr_prod_av_acc_absent",
    nemeton_vr_prod_classe_sans_prix = "vr_prod_av_cl_sans_prix",
    nemeton_vr_prod_essence_nouvelle = "vr_prod_av_ess_nouvelle",
    nemeton_vr_prod_essence_hors_inventaire = "vr_prod_av_ess_hors_inv",
    nemeton_vr_prod_precomptage = "vr_prod_av_precomptage")
  k <- intersect(classes, names(table))
  if (length(k)) unname(table[k[1]]) else NULL
}

# Classes dont le message du coeur porte les elements variables (nombres,
# identifiants, annees, montants). Le coeur n'expose aucun champ structure : on
# les LIT dans son message (formats ci-dessous) et on les redit en langue de
# l'utilisateur ; le texte anglais du coeur n'est jamais affiche. Format
# inattendu : traduction seule, sans detail.
.vr_classes_avec_detail <- c("nemeton_vr_ugf_flux_inconnue",
                             "nemeton_vr_flux_hors_periode_partiel",
                             "nemeton_vr_placettes_ugf_unique",
                             "nemeton_vr_placette_deplacee",
                             "nemeton_vr_deflateur_annee_non_publiee",
                             "nemeton_vr_contrat_ugf_sans_lien",
                             "nemeton_vr_poste_de_repli")

# Liste apres le dernier deux-points du message, sans le point final ; NULL si absente.
.vr_liste_apres_deux_points <- function(brut) {
  m <- regmatches(brut, regexec("^.*: ?([^:]+?)\\.?$", brut))[[1]]
  if (length(m) < 2L) return(NULL)
  v <- trimws(strsplit(m[2], ",", fixed = TRUE)[[1]])
  v <- v[nzchar(v)]
  if (length(v)) v else NULL
}

.vr_joindre <- function(v) paste(v, collapse = ", ")

# Detail en francais/anglais d'un avertissement du coeur, ou NULL.
.vr_detail_avertissement <- function(classes, brut, i18n) {
  if (is.na(brut) || !nzchar(brut)) return(NULL)
  num <- function(x) {
    format(as.numeric(x), decimal.mark = .vr_dec(i18n), trim = TRUE)
  }
  if ("nemeton_vr_ugf_flux_inconnue" %in% classes) {
    l <- .vr_liste_apres_deux_points(brut)
    if (is.null(l)) return(NULL)
    return(sprintf(i18n$t("valeur_risque_det_ugf_flux"), .vr_joindre(l)))
  }
  if ("nemeton_vr_flux_hors_periode_partiel" %in% classes) {
    m <- regmatches(brut, regexec(
      "^([0-9]+) flux dated outside the period \\(([^,]+), ([^]]+)\\] .*net amount (-?[0-9.]+) EUR", brut))[[1]]
    if (length(m) < 5L) return(NULL)
    return(sprintf(i18n$t("valeur_risque_det_hors_partiel"), as.integer(m[2]),
                   m[3], m[4], .vr_eur(as.numeric(m[5]), i18n)))
  }
  if ("nemeton_vr_placettes_ugf_unique" %in% classes) {
    m <- regmatches(brut, regexec("^([0-9]+) plot\\(s\\) .* UGF (.+?)\\.?$", brut))[[1]]
    if (length(m) < 3L) return(NULL)
    return(sprintf(i18n$t("valeur_risque_det_ugf_unique"), as.integer(m[2]), m[3]))
  }
  if ("nemeton_vr_placette_deplacee" %in% classes) {
    m <- regmatches(brut, regexec("moved by more than ([0-9.]+) m", brut))[[1]]
    l <- .vr_liste_apres_deux_points(brut)
    if (length(m) < 2L || is.null(l)) return(NULL)
    return(sprintf(i18n$t("valeur_risque_det_deplacee"), num(m[2]), .vr_joindre(l)))
  }
  if ("nemeton_vr_deflateur_annee_non_publiee" %in% classes) {
    m <- regmatches(brut, regexec("last published year ([0-9]{4})", brut))[[1]]
    l <- .vr_liste_apres_deux_points(brut)
    if (length(m) < 2L || is.null(l)) return(NULL)
    return(sprintf(i18n$t("valeur_risque_det_defl_ann"), m[2], .vr_joindre(l)))
  }
  if ("nemeton_vr_contrat_ugf_sans_lien" %in% classes) {
    m <- regmatches(brut, regexec(
      "\\(ug_uuid\\): ([^;]+?)(?:; .*: ([^:]+?))?\\.?$", brut, perl = TRUE))[[1]]
    if (length(m) < 2L || !nzchar(m[2])) return(NULL)
    ids <- if (length(m) >= 3L && nzchar(m[3])) trimws(m[3]) else NULL
    if (is.null(ids)) return(sprintf(i18n$t("valeur_risque_det_sans_lien"), m[2]))
    return(sprintf(i18n$t("valeur_risque_det_lien_ids"), m[2], ids))
  }
  if ("nemeton_vr_poste_de_repli" %in% classes) {
    l <- .vr_liste_apres_deux_points(brut)
    if (is.null(l)) return(NULL)
    # "A -> B" (poste rabattu -> poste de repli), si le coeur le dit ; sinon la liste.
    paires <- regmatches(l, regexec("^(.+?) *(?:->|\u2192) *(.+)$", l, perl = TRUE))
    if (all(lengths(paires) == 3L)) {
      return(paste(vapply(paires, function(p) {
        sprintf(i18n$t("valeur_risque_det_repli_un"), p[2], p[3])
      }, ""), collapse = " ; "))
    }
    return(sprintf(i18n$t("valeur_risque_det_repli"), .vr_joindre(l)))
  }
  NULL
}

# Avertissements `list(classes, message)` -> textes traduits (repli : message brut).
.vr_textes_avertissements <- function(avs, i18n) {
  if (!length(avs)) return(character(0))
  txt <- vapply(avs, function(a) {
    cle <- .vr_cle_avertissement(a$classes)
    brut <- as.character(a$message %||% "")[1]
    if (is.null(cle)) return(brut)
    tr <- i18n$t(cle)
    det <- if (any(a$classes %in% .vr_classes_avec_detail)) {
      .vr_detail_avertissement(a$classes, brut, i18n)
    }
    if (is.null(det)) tr else paste0(tr, " (", det, ")")
  }, character(1))
  unique(txt[nzchar(txt)])
}

# Liste a puces des avertissements, ou NULL.
.vr_liste_avertissements <- function(avs, i18n) {
  txt <- .vr_textes_avertissements(avs, i18n)
  if (!length(txt)) return(NULL)
  htmltools::tags$div(class = "text-warning",
    htmltools::tags$strong(i18n$t("valeur_risque_avert_titre")),
    htmltools::tags$ul(lapply(txt, htmltools::tags$li)))
}

# Cle i18n d'une erreur du coeur, par classe de condition.
.vr_cle_erreur <- function(cl) {
  if ("nemeton_vr_prod_accroissement_colonne" %in% cl) {
    "vr_prod_err_acc_colonne"
  } else if ("nemeton_vr_prod_accroissement_invalide" %in% cl) {
    "vr_prod_err_acc_invalide"
  } else if ("nemeton_vr_prod_tarif_invalide" %in% cl) {
    "vr_prod_err_tarif"
  } else if ("nemeton_vr_taux_invalide" %in% cl) {
    "valeur_risque_err_taux"
  } else if ("nemeton_vr_periode_invalide" %in% cl) {
    "valeur_risque_err_periode"
  } else if ("nemeton_vr_deflateur_manquant" %in% cl) {
    "valeur_risque_err_defl"
  } else if (any(grepl("^nemeton_vr_contrat", cl))) {
    "valeur_risque_err_flux"
  } else if (any(grepl("inventaire_projet_introuvable", cl))) {
    "valeur_risque_err_introuv"
  } else if ("nemeton_vr_inventaire_vide" %in% cl) {
    "valeur_risque_err_vide"
  } else if ("nemeton_vr_inventaire_ambigu" %in% cl) {
    "valeur_risque_err_ambigu"
  } else if (any(grepl("campagne_inconnue|campagne_ordre", cl))) {
    "valeur_risque_err_campagne"
  } else if (any(grepl("surface_ugf_manquante", cl))) {
    "valeur_risque_err_surface"
  } else if (any(grepl("tarif_manquant", cl))) {
    "valeur_risque_err_tarif"
  } else if (any(grepl("^nemeton_vr_inventaire", cl))) {
    "valeur_risque_err_fichier"
  } else if ("vr_coeur_absent" %in% cl) {
    "valeur_risque_err_coeur"
  } else {
    NULL
  }
}

# Texte d'un import refuse : message fixe + CAUSE du coeur (traduite par
# classe, sinon message brut).
.vr_texte_refus <- function(cond, base, i18n) {
  if (is.null(cond)) return(base)
  cle <- .vr_cle_erreur(cond$classes)
  cause <- if (!is.null(cle) && !cle %in% c("valeur_risque_err_fichier", "valeur_risque_err_flux")) {
    i18n$t(cle)
  } else as.character(cond$message %||% "")
  if (nzchar(cause)) paste0(base, " ", i18n$t("valeur_risque_cause"), " ", cause) else base
}

# t0 strictement avant t1 (par date d'inventaire, sinon numero de campagne) ;
# TRUE si l'un des deux manque ou si la campagne est inconnue (le coeur tranchera).
.vr_ordre_campagnes_ok <- function(cp, t0, t1) {
  if (is.null(t0) || is.null(t1) || is.na(t0) || is.na(t1)) return(TRUE)
  if (is.data.frame(cp) && all(c("campagne", "date_inventaire") %in% names(cp)) &&
      all(c(t0, t1) %in% cp$campagne)) {
    return(as.numeric(cp$date_inventaire[match(t0, cp$campagne)]) <
             as.numeric(cp$date_inventaire[match(t1, cp$campagne)]))
  }
  t0 < t1
}

# Libelle d'une campagne : "n (date)".
.vr_choix_campagnes <- function(cp) {
  if (!is.data.frame(cp) || !nrow(cp) || !"campagne" %in% names(cp)) return(NULL)
  stats::setNames(as.character(cp$campagne),
                  sprintf("%s (%s)", cp$campagne, format(cp$date_inventaire)))
}

# Tarif utilise, arbres a verifier (nombre, part du volume), elements ecartes.
.vr_info_inventaire <- function(info, i18n) {
  if (is.null(info)) return(NULL)
  av <- info$a_verifier$t1
  ec <- info$ecartes
  htmltools::tagList(
    .vr_liste_avertissements(info$avertissements, i18n),
    if (!is.null(info$tarif)) {
      tf <- info$tarif
      niv <- if (is.list(tf) && !is.null(tf$ser)) {
        sprintf(i18n$t("valeur_risque_niv_ser"), tf$ser)
      } else if (is.list(tf)) {
        i18n$t("valeur_risque_niv_casc")
      } else {
        as.character(tf)
      }
      htmltools::tags$div(class = "text-muted",
                          sprintf(i18n$t("valeur_risque_tarif"), niv))
    },
    if (!is.null(av) && !.vr_na(av$n_arbres) && av$n_arbres > 0) {
      htmltools::tags$div(class = "text-warning",
        sprintf(i18n$t("valeur_risque_averifier"), av$n_arbres,
                .vr_pct(av$part_volume, i18n)))
    },
    if (is.data.frame(ec) && nrow(ec)) {
      htmltools::tags$details(
        htmltools::tags$summary(sprintf(i18n$t("valeur_risque_ecartes"), nrow(ec))),
        .vr_table(c("type", "id", "motif"),
                  lapply(seq_len(nrow(ec)), function(i) {
                    list(.vr_cell(ec$type[i], i18n), .vr_cell(ec$id[i], i18n),
                         .vr_motif_ecarte(ec$motif[i], i18n))
                  })))
    })
}

#' Module UI: value & risk tab
#' @param id Module id.
#' @noRd
mod_valeur_risque_ui <- function(id) {
  ns <- shiny::NS(id)
  i18n <- get_i18n(get_app_options()$language %||% "fr")
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 320,
      shiny::numericInput(ns("taux_proprietaire"), i18n$t("valeur_risque_taux_lib"),
                          value = NA, min = 0, max = 0.2, step = 0.005),
      shiny::tags$small(class = "text-muted", i18n$t("valeur_risque_aide_prix")),
      shiny::uiOutput(ns("prix_saisie_ui")),
      shiny::uiOutput(ns("campagnes_ui")),
      shiny::selectInput(ns("source_t1"), i18n$t("valeur_risque_src_t1"),
        choices = stats::setNames(c("placettes", "fichier"),
          c(i18n$t("valeur_risque_src_plac"), i18n$t("valeur_risque_src_fich")))),
      shiny::uiOutput(ns("source_t0_ui")),
      bslib::accordion(open = FALSE, bslib::accordion_panel(
        i18n$t("valeur_risque_import"),
        shiny::fileInput(ns("fichier_inventaire"), NULL, accept = ".csv"),
        shiny::radioButtons(ns("import_role"), i18n$t("valeur_risque_imp_role"),
          choices = stats::setNames(c("t1", "t0"),
            c(i18n$t("valeur_risque_src_t1"), i18n$t("valeur_risque_src_t0")))),
        shiny::uiOutput(ns("bouton_importer"))),
        bslib::accordion_panel(
        i18n$t("valeur_risque_sommier"),
        shiny::tags$small(class = "text-muted", i18n$t("valeur_risque_sommier_aide")),
        shiny::tags$small(class = "text-muted", i18n$t("valeur_risque_sommier_zip")),
        shiny::fileInput(ns("fichier_sommier"), NULL, accept = ".zip"),
        shiny::uiOutput(ns("sommier_ro")),
        shiny::uiOutput(ns("bouton_importer_sommier")))),
      shiny::actionButton(ns("calculer"), i18n$t("valeur_risque_calculer"),
                          class = "btn-primary",
                          icon = bsicons::bs_icon("calculator"))
    ),
    shiny::uiOutput(ns("message_erreur")),
    bslib::card(bslib::card_header(i18n$t("valeur_risque_capital")),
                shiny::uiOutput(ns("capital_resume")),
                shiny::uiOutput(ns("taux_affiche")),
                shiny::uiOutput(ns("capital_table"))),
    bslib::card(shiny::uiOutput(ns("bilan_panel")),
                shiny::uiOutput(ns("fourchette_panel")),
                shiny::uiOutput(ns("deflateur_affiche"))),
    bslib::card(shiny::uiOutput(ns("croissance_panel"))),
    bslib::card(shiny::uiOutput(ns("production_panel"))),
    bslib::card(shiny::uiOutput(ns("risque_panel"))),
    bslib::card(
      htmltools::tags$div(class = "d-flex align-items-end gap-3 flex-wrap mb-2",
        shiny::actionButton(ns("sc_simuler"), i18n$t("vr_sc_sim_bouton"), class = "btn-primary",
                            icon = bsicons::bs_icon("play-fill")),
        shiny::numericInput(ns("sc_graine"), i18n$t("vr_sc_sim_graine"), value = NA, min = 1, step = 1, width = "220px"),
        shiny::checkboxInput(ns("sc_fourchette"), i18n$t("vr_sc_sim_fourchette"), value = FALSE),
        .vr_sc_choix_ui(ns, i18n),
        shiny::selectInput(ns("sc_edition"), i18n$t("vr_sc_prix_edition"),
          choices = stats::setNames(c("lbc", "fs_2025", "fs_2019"),
                                    c(i18n$t("vr_sc_ed_lbc"), i18n$t("vr_sc_ed_fs_2025"), i18n$t("vr_sc_ed_fs_2019"))),
          selected = "lbc", width = "260px")),
      shiny::uiOutput(ns("scenarios_panel"))),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(shiny::uiOutput(ns("affouage_panel"))),
      bslib::card(shiny::uiOutput(ns("investissements_panel")))),
    bslib::card(shiny::uiOutput(ns("prix_table"))),
    bslib::card(shiny::uiOutput(ns("qualite_flux_panel")))
  )
}

#' Module server: value & risk tab
#'
#' Outputs: `capital_resume`, `capital_table`, `taux_affiche`, `prix_table`,
#' `deflateur_affiche`, `bilan_panel`, `fourchette_panel`, `affouage_panel`,
#' `investissements_panel`, `qualite_flux_panel`, `message_erreur`. The only
#' trigger of the computation is the `calculer` button.
#'
#' @param id Module id.
#' @param app_state Shared reactiveValues (`current_project`, `language`).
#' @noRd
mod_valeur_risque_server <- function(id, app_state) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    i18n <- shiny::reactive(
      get_i18n(app_state$language %||% get_app_options()$language %||% "fr"))
    resultat <- shiny::reactiveVal(NULL)
    production <- shiny::reactiveVal(NULL)       # production_valeur() (lot 2)
    production_erreur <- shiny::reactiveVal(NULL)
    risque <- shiny::reactiveVal(NULL)           # risque_valeur() + temps de rotation (lot 3)
    risque_erreur <- shiny::reactiveVal(NULL)
    scenarios <- shiny::reactiveVal(NULL)        # lot 4 : climat, crise, regret, bilan elargi (rapides)
    simulation <- shiny::reactiveVal(NULL)       # lot 4 : simulation de la rotation (sur action seulement)
    comparaison <- shiny::reactiveVal(list())
    simulation_erreur <- shiny::reactiveVal(NULL)
    ifn_erreur <- shiny::reactiveVal(NULL)       # dernier echec de lecture de l'IFN
    taux_utilise <- shiny::reactiveVal(NULL)     # taux du dernier calcul du bilan (meme source)
    ifn_version <- shiny::reactiveVal(0L)        # change quand l'IFN vient d'etre chargee
    erreur <- shiny::reactiveVal(NULL)

    maj_import <- shiny::reactiveVal(0L)
    # Le projet porte le choix de source de chaque inventaire (`vr_sources`),
    # pour que lire_inventaire_valeur_risque() et le service le lisent aussi.
    projet_courant <- function() {
      p <- app_state$current_project
      if (is.null(p)) return(NULL)
      num <- function(x) if (is.null(x) || !nzchar(x)) NULL else suppressWarnings(as.integer(x))
      c(p, list(vr_sources = list(t1 = input$source_t1 %||% "placettes",
                                  t0 = input$source_t0 %||% shiny::isolate(t0_defaut())),
                vr_campagnes = list(t0 = num(input$camp_t0), t1 = num(input$camp_t1))))
    }
    # t0 par defaut : "placettes" quand le coeur en rend un, sinon "aucun".
    t0_defaut <- shiny::reactiveVal("aucun")
    # Liste des campagnes memorisee (avec le chemin du projet qui l'a donnee) :
    # les selecteurs restent visibles quand inv_etat() est en erreur.
    camp_mem <- shiny::reactiveVal(NULL)
    campagnes_connues <- shiny::reactive({
      m <- camp_mem()
      if (!is.null(m) && identical(m$path, app_state$current_project$path %||% "")) m$cp
    })
    inv_etat <- shiny::reactive({
      maj_import()
      p <- projet_courant()
      if (is.null(p)) return(NULL)
      # Ordre des campagnes valide AVANT d'appeler le coeur (aucun appel si invalide)
      if (!.vr_ordre_campagnes_ok(shiny::isolate(campagnes_connues()),
                                  p$vr_campagnes$t0, p$vr_campagnes$t1)) {
        e <- structure(class = c("vr_campagne_ordre", "error", "condition"),
                       list(message = "t0 must be earlier than t1", call = NULL))
        return(list(inv = NULL, classes = class(e), erreur = e))
      }
      tryCatch(list(inv = lire_inventaire_valeur_risque(p), classes = character(0)),
               error = function(e) list(inv = NULL, classes = class(e), erreur = e))
    })
    shiny::observe({
      cp <- inv_etat()$inv$info$campagnes
      if (is.data.frame(cp)) {
        camp_mem(list(path = shiny::isolate(app_state$current_project$path) %||% "", cp = cp))
      }
    })
    # Une erreur ne survit pas a un changement de choix ni de projet.
    shiny::observeEvent(list(input$camp_t0, input$camp_t1, app_state$current_project$path), {
      erreur(NULL)
    }, ignoreInit = TRUE)
    inventaire <- shiny::reactive(inv_etat()$inv)

    # Campagnes : le choix de t0 / t1 est transmis au coeur (campagne_t0 /
    # campagne_t1) ; par defaut la derniere campagne et celle d'avant.
    observe_t0 <- shiny::observe({
      info <- inv_etat()$inv$info
      d0 <- info$dates$t0
      cp <- info$campagnes
      a_t0 <- (!is.null(d0) && length(d0) == 1L && !is.na(d0)) ||
        (is.data.frame(cp) && nrow(cp) >= 2L)
      t0_defaut(if (a_t0) "placettes" else "aucun")
    })
    output$source_t0_ui <- shiny::renderUI({
      t <- i18n()
      sel <- shiny::isolate(input$source_t0) %||% t0_defaut()
      shiny::selectInput(ns("source_t0"), t$t("valeur_risque_src_t0"),
        choices = stats::setNames(c("aucun", "placettes", "fichier"),
          c(t$t("valeur_risque_src_aucun"), t$t("valeur_risque_src_plac"),
            t$t("valeur_risque_src_fich"))), selected = sel)
    })
    output$campagnes_ui <- shiny::renderUI({
      info <- inv_etat()$inv$info
      cp <- campagnes_connues()
      if (is.null(info$dates) && is.null(info$campagnes) && is.null(cp)) return(NULL)
      t <- i18n()
      fmt <- function(d) {
        if (is.null(d) || length(d) != 1L || is.na(d)) t$t("valeur_risque_src_aucun")
        else format(d)
      }
      n <- if (is.data.frame(cp)) nrow(cp) else 0L
      ch <- .vr_choix_campagnes(cp)
      sel_t1 <- shiny::isolate(input$camp_t1)
      sel_t0 <- shiny::isolate(input$camp_t0)
      if (is.null(sel_t1) || !sel_t1 %in% ch) sel_t1 <- if (length(ch)) ch[length(ch)] else NULL
      if (is.null(sel_t0) || !sel_t0 %in% ch) sel_t0 <- if (length(ch) > 1L) ch[length(ch) - 1L] else NULL
      htmltools::tagList(
        if (length(ch) > 1L) htmltools::tagList(
          shiny::selectInput(ns("camp_t0"), t$t("valeur_risque_camp_t0"), choices = ch,
                             selected = sel_t0),
          shiny::selectInput(ns("camp_t1"), t$t("valeur_risque_camp_t1"), choices = ch,
                             selected = sel_t1),
          htmltools::tags$small(class = "text-muted",
            sprintf(t$t("valeur_risque_camp_liste"), n,
                    paste(names(ch), collapse = ", ")))),
        if (!is.null(info$dates)) htmltools::tags$small(class = "text-muted",
          sprintf(t$t("valeur_risque_camp_ret"), n, fmt(info$dates$t0), fmt(info$dates$t1))))
    })

    codes <- shiny::reactive({
      t1 <- inventaire()$t1
      if (is.null(t1) || !"essence" %in% names(t1)) return(character(0))
      v <- unique(as.character(t1$essence))
      sort(v[!is.na(v) & nzchar(v)])
    })

    bilan_visible <- shiny::reactive({
      r <- resultat()
      !is.null(r) && r$statut %in% c("complet", "indicatif", "sans_flux_en_periode") &&
        !is.null(r$bilan)
    })

    output$prix_saisie_ui <- shiny::renderUI({
      lapply(codes(), function(c) {
        shiny::numericInput(ns(paste0("prix_", c)), c, value = NA, min = 0)
      })
    })

    # Message i18n par classe de condition : jamais le texte brut du coeur.
    message_pour <- function(e) {
      cl <- class(e)
      cle <- .vr_cle_erreur(cl)
      if ("vr_coeur_absent" %in% cl) {
        cli::cli_alert_warning(conditionMessage(e))   # journal ; muet dans les tests (suppressMessages)
      }
      i18n()$t(cle %||% "valeur_risque_err_autre")
    }

    # Import d'un inventaire CSV (spec 076 section 7), valide par le coeur.
    # Boutons d'import desactives en lecture seule (rendus, pas de shinyjs).
    bouton_import <- function(id) {
      shiny::actionButton(session$ns(id), i18n()$t("valeur_risque_imp_btn"),
        class = "btn-outline-primary",
        disabled = if (project_is_readonly(app_state)) "disabled")
    }
    output$bouton_importer <- shiny::renderUI(bouton_import("importer"))
    output$bouton_importer_sommier <- shiny::renderUI(bouton_import("importer_sommier"))

    # Restes d'un import du sommier interrompu : nettoyes au demarrage de l'onglet.
    shiny::observeEvent(app_state$current_project, {
      p <- app_state$current_project
      if (!is.null(p) && !project_is_readonly(app_state)) nettoyer_imports_sommier(p)
    }, ignoreNULL = TRUE)

    shiny::observeEvent(input$importer, {
      if (deny_if_readonly(app_state, i18n())) return()
      projet <- app_state$current_project
      f <- input$fichier_inventaire
      if (is.null(projet) || is.null(f)) return()
      role <- input$import_role %||% "t1"
      ok <- importer_inventaire_valeur_risque(projet, f$datapath, role)
      if (isTRUE(ok)) {
        maj_import(maj_import() + 1L)
        shiny::updateSelectInput(session, paste0("source_", role), selected = "fichier")
        shiny::showNotification(i18n()$t("valeur_risque_imp_ok"), type = "message")
      } else if (identical(attr(ok, "cause"), "coeur_absent")) {
        shiny::showNotification(i18n()$t("valeur_risque_err_coeur"), type = "error")
      } else {
        shiny::showNotification(
          .vr_texte_refus(attr(ok, "condition"), i18n()$t("valeur_risque_imp_ko"), i18n()),
          type = "error", duration = NULL)
      }
    })

    # Import du paquet de flux de sommieR (.zip), valide par le coeur avant
    # de remplacer <projet>/sommier/ ; un paquet invalide ne change rien.
    output$sommier_ro <- shiny::renderUI({
      if (project_is_readonly(app_state)) {
        shiny::tags$small(class = "text-warning", i18n()$t("valeur_risque_sommier_ro"))
      }
    })
    shiny::observeEvent(input$importer_sommier, {
      if (deny_if_readonly(app_state, i18n())) return()
      projet <- app_state$current_project
      f <- input$fichier_sommier
      if (is.null(projet) || is.null(f)) return()
      ok <- importer_paquet_flux(projet, f$datapath)
      if (isTRUE(ok)) {
        maj_import(maj_import() + 1L)
        shiny::showNotification(i18n()$t("valeur_risque_sommier_ok"), type = "message")
        # Traduits par classe de condition ; repli sur le message brut
        cd <- attr(ok, "conditions")
        av <- if (length(cd)) .vr_textes_avertissements(cd, i18n()) else attr(ok, "avertissements")
        if (length(av)) {
          shiny::showNotification(
            paste0(i18n()$t("valeur_risque_sommier_avert"), " ",
                   paste(av, collapse = " | ")),
            type = "warning", duration = NULL)
        }
      } else if (identical(attr(ok, "cause"), "coeur_absent")) {
        shiny::showNotification(i18n()$t("valeur_risque_err_coeur"), type = "error")
      } else if (identical(attr(ok, "cause"), "ecriture")) {
        shiny::showNotification(i18n()$t("valeur_risque_sommier_ecr"), type = "error")
      } else if (identical(attr(ok, "cause"), "taille")) {
        shiny::showNotification(
          sprintf(i18n()$t("valeur_risque_sommier_gros"),
                  suppressWarnings(as.numeric(getOption("nemetonshiny.sommier_max_mo", 200)))),
          type = "error")
      } else if (identical(attr(ok, "cause"), "lien_symbolique")) {
        shiny::showNotification(i18n()$t("valeur_risque_sommier_lien"), type = "error")
      } else if (identical(attr(ok, "cause"), "dossier")) {
        shiny::showNotification(i18n()$t("valeur_risque_sommier_dossier"), type = "error")
      } else {
        shiny::showNotification(
          .vr_texte_refus(attr(ok, "condition"), i18n()$t("valeur_risque_sommier_ko"), i18n()),
          type = "error", duration = NULL)
      }
    })

    shiny::observeEvent(input$calculer, {
      projet <- projet_courant()
      if (is.null(projet)) return()
      erreur(NULL)
      cs <- codes()
      if (is.null(inventaire()$t1)) {
        resultat(NULL)
        et <- inv_etat()
        erreur(if ("vr_inventaire_coeur_absent" %in% et$classes) {
          i18n()$t("valeur_risque_err_coeur_inv")
        } else if (!is.null(et$erreur)) {
          message_pour(et$erreur)
        } else {
          i18n()$t("valeur_risque_err_inv")
        })
        return()
      }
      taux <- input$taux_proprietaire
      if (is.null(taux) || length(taux) != 1L || is.na(taux)) taux <- NULL
      taux_utilise(taux)
      px <- NULL
      if (length(cs)) {
        v <- vapply(cs, function(c) {
          x <- input[[paste0("prix_", c)]]
          if (is.null(x) || length(x) != 1L || is.na(x)) NA_real_ else as.numeric(x)
        }, numeric(1))
        if (any(!is.na(v))) {
          px <- data.frame(essence = cs[!is.na(v)], prix_eur_m3 = unname(v[!is.na(v)]),
                           stringsAsFactors = FALSE)
        }
      }
      statut <- .vr_statut_foret(projet, cs)
      res <- tryCatch(
        service_valeur_risque(projet, taux_proprietaire = taux, prix = px,
                              statut_foret = statut),
        error = function(e) e)
      if (inherits(res, "error")) {
        resultat(NULL)
        production(NULL)
        production_erreur(NULL)
        risque(NULL)
        risque_erreur(NULL)
        erreur(message_pour(res))
      } else {
        resultat(res)
        # Vue "Production de valeur" : un echec ici ne masque pas le bilan.
        pv <- tryCatch(
          service_production_valeur(projet, taux_proprietaire = taux, prix = px,
                                    statut_foret = statut),
          error = function(e) e)
        if (inherits(pv, "error")) {
          production(NULL)
          if ("vr_coeur_absent" %in% class(pv)) cli::cli_alert_warning(conditionMessage(pv))
          production_erreur(i18n()$t(
            if ("vr_coeur_absent" %in% class(pv)) "vr_prod_err_coeur"
            else .vr_cle_erreur(class(pv)) %||% "vr_prod_err_autre"))
        } else {
          production(pv)
          production_erreur(NULL)
        }
      }
    })

    # Vue "Risque" : un echec ici ne masque ni le bilan ni la production.
    # Un autre projet : l'echec de lecture de l'IFN du precedent ne le concerne pas.
    shiny::observeEvent(app_state$current_project$path, ifn_erreur(NULL), ignoreNULL = FALSE)

    # Clic : si l'IFN est deja charge (meme version du coeur), on demande confirmation avant de relancer.
    shiny::observeEvent(input$ifn_charger, {
      projet <- projet_courant()
      if (is.null(projet)) return()
      if (!is.null(.vr_ifn_libelle(.vr_ifn_tables(projet), i18n()))) {
        shiny::showModal(shiny::modalDialog(
          title = i18n()$t("vr_ri_ifn_recharger_titre"),
          i18n()$t("vr_ri_ifn_recharger_texte"),
          footer = htmltools::tagList(
            shiny::modalButton(i18n()$t("cancel")),
            shiny::actionButton(session$ns("ifn_recharger_oui"), i18n()$t("vr_ri_ifn_recharger_oui"),
                                class = "btn-primary")),
          easyClose = TRUE))
      } else {
        lancer_ifn()
      }
    })
    shiny::observeEvent(input$ifn_recharger_oui, {
      shiny::removeModal()
      lancer_ifn()
    })

    lancer_ifn <- function() {
      projet <- projet_courant()
      if (is.null(projet)) return()
      shiny::showNotification(i18n()$t("vr_ri_ifn_en_cours"), id = "vr_ifn", duration = NULL, type = "message")
      on.exit(shiny::removeNotification("vr_ifn"), add = TRUE)
      res <- service_ifn_charger(projet)
      if (isTRUE(res$ok)) {
        ifn_erreur(NULL)
        shiny::showNotification(i18n()$t("vr_ri_ifn_ok"), type = "message")
      } else {
        ifn_erreur(res$erreur)
      }
      ifn_version(ifn_version() + 1L)
    }

    shiny::observeEvent(list(resultat(), ifn_version(), production()), {
      bilan <- resultat()
      projet <- projet_courant()
      if (is.null(bilan) || is.null(projet)) {
        risque(NULL)
        risque_erreur(NULL)
        return()
      }
      codes_p <- shiny::isolate(codes())
      sr <- tryCatch(service_risque_valeur(projet, bilan = bilan, production = production(),
          taux_proprietaire = shiny::isolate(taux_utilise()),
          statut_foret = .vr_statut_foret(projet, codes_p),
          ifn_erreur = ifn_erreur()),
                     error = function(e) e)
      if (inherits(sr, "error")) {
        risque(NULL)
        risque_erreur(list(cle = .vr_ri_erreur_cle(sr), message = conditionMessage(sr)))
      } else {
        risque(sr)
        risque_erreur(NULL)
      }
    }, ignoreNULL = FALSE)

    # Vue "Scenarios" (lot 4) : les calculs rapides suivent la vue Risque ; la simulation
    # (10 000 histoires) ne part que sur le bouton. Changer l'edition du prix du carbone ne
    # recalcule que le bilan elargi et n'efface pas la simulation.
    shiny::observeEvent(list(risque(), production()), {
      simulation(NULL); simulation_erreur(NULL); comparaison(list())
    }, ignoreNULL = FALSE)

    shiny::observeEvent(list(risque(), production(), input$sc_edition), {
      sr <- risque(); bilan <- resultat()
      if (is.null(sr) || is.null(bilan)) { scenarios(NULL); return() }
      scenarios(service_scenarios_tout(sr, bilan, production(), taux_proprietaire = shiny::isolate(taux_utilise()),
                                       prix_carbone = .vr_sc_prix_edition(input$sc_edition),
                                       projet = projet_courant()))
    }, ignoreNULL = FALSE)

    shiny::observeEvent(input$sc_simuler, {
      sr <- risque()
      if (is.null(sr)) return()
      shiny::showNotification(sprintf(i18n()$t("vr_sc_sim_en_cours"), .vr_sc_fmt_int(.vr_sc_defauts()$n_tirages)),
                              id = "vr_sc_sim", type = "message", duration = NULL)
      shiny::updateActionButton(session, "sc_simuler", disabled = TRUE)
      on.exit({ shiny::removeNotification("vr_sc_sim"); shiny::updateActionButton(session, "sc_simuler", disabled = FALSE) }, add = TRUE)
      g <- suppressWarnings(as.integer(input$sc_graine))
      args <- list(sr, graine = if (length(g) && !is.na(g)) g else NULL,
                   fourchette = isTRUE(input$sc_fourchette))
      # Sans choix, l'appel reste celui d'avant : ni scenario ni multiplicateur.
      if (identical(input$sc_scenario, "aleas_enchaines")) {
        args$scenario <- "aleas_enchaines"
        m <- suppressWarnings(as.numeric(input$sc_mult_p %||% NA))[1]
        if (!is.na(m)) args$mult_p <- m
        args$langue <- i18n()$language
      }
      res <- tryCatch(do.call(service_scenarios_simulation, args), error = function(e) e)
      if (inherits(res, "error")) { simulation(NULL); simulation_erreur(res) }
      else {
        simulation(res); simulation_erreur(NULL)
        cmp <- comparaison()
        cmp[[if (is.null(args$scenario)) "defaut" else "enchaines"]] <- res
        comparaison(cmp)
        # la graine tiree est gardee dans la case : rejouer la meme simulation la redonne
        shiny::updateNumericInput(session, "sc_graine", value = res$graine)
      }
    })

    output$scenarios_panel <- shiny::renderUI({
      sc <- scenarios()
      sr <- risque()
      if (is.null(sc) || is.null(sr)) {
        return(.vr_sc_ui(NULL, NULL, i18n()))
      }
      htmltools::tagList(
        if (!is.null(simulation_erreur())) htmltools::tags$div(class = "text-warning small",
          .vr_sc_erreur_txt(simulation_erreur(), i18n())),
        .vr_sc_ui(sc, simulation(), i18n(), ids = as.character(sr$ugf$id_ugf), signal = sr$signal_seulement,
                  cmp = comparaison()))
    })

    output$risque_panel <- shiny::renderUI({
      m <- risque_erreur()
      if (!is.null(m)) {
        return(htmltools::tagList(
          htmltools::tags$h5(i18n()$t("vr_ri_titre")),
          htmltools::tags$div(class = "alert alert-info", role = "alert",
                              htmltools::tags$strong(i18n()$t("vr_ri_err_titre")), " ", i18n()$t(m$cle),
                              if (identical(m$cle, "vr_ri_err_autre")) paste0(" (", m$message, ")"))))
      }
      htmltools::tagList(
        shiny::actionButton(session$ns("ifn_charger"), i18n()$t("vr_ri_ifn_bouton"),
                            class = "btn-outline-secondary btn-sm",
                            icon = bsicons::bs_icon("cloud-download")),
        htmltools::tags$span(class = "text-muted small ms-2", i18n()$t("vr_ri_ifn_aide")),
        .vr_ifn_etat_ui(projet_courant(), ifn_version(), i18n()),
        .vr_ri_ui(risque(), resultat(), i18n()))
    })

    # Mission 333 : comparaison de chaque UGF a la croissance libre.
    croissance <- shiny::reactive(
      service_croissance_libre(app_state$current_project, resultat()))
    output$croissance_panel <- shiny::renderUI({
      if (is.null(app_state$current_project)) return(NULL)
      x <- croissance()
      deux <- if (is.null(x)) {
        inv <- tryCatch(inventaire(), error = function(e) NULL)
        !is.null(inv$t0) && !is.null(inv$t1)
      } else TRUE
      .vr_ecl_ui(x, deux, i18n())
    })

    output$production_panel <- shiny::renderUI({
      m <- production_erreur()
      if (!is.null(m)) {
        return(htmltools::tagList(
          htmltools::tags$h5(i18n()$t("vr_prod_titre")),
          htmltools::tags$div(class = "alert alert-danger", role = "alert", m)))
      }
      .vr_prod_ui(production(), i18n())
    })

    output$message_erreur <- shiny::renderUI({
      m <- erreur()
      et <- inv_etat()
      if (is.null(m) && "vr_campagne_ordre" %in% et$classes) m <- message_pour(et$erreur)
      if (is.null(m)) return(NULL)
      # Inventaire vide / refus : on montre ce que le coeur a ecarte (et ses
      # avertissements), pour que l'utilisateur sache quoi corriger.
      htmltools::tagList(
        htmltools::tags$div(class = "alert alert-danger", role = "alert", m),
        .vr_info_inventaire(inventaire()$info, i18n()))
    })

    output$capital_resume <- shiny::renderUI({
      r <- resultat()
      if (is.null(r) || is.null(r$capital)) return(NULL)
      t <- i18n()
      cap <- r$capital
      if (is.na(cap$vc_t1_eur) && !is.na(cap$vc_partiel_eur %||% NA)) {
        sans <- paste(cap$essences_sans_prix, collapse = ", ")
        htmltools::tagList(
          .vr_ligne(t$t("valeur_risque_cap_t1"), t$t("valeur_risque_inconnu")),
          htmltools::tags$div(class = "text-warning",
            sprintf(t$t("valeur_risque_cap_part"), sans),
            " : ", .vr_eur(cap$vc_partiel_eur, t)),
          .vr_liste_avertissements(r$avertissements, t),
          .vr_info_inventaire(r$inventaire_info, t))
      } else {
        htmltools::tagList(
          .vr_ligne(t$t("valeur_risque_cap_t0"), .vr_eur(cap$vc_t0_eur, t)),
          .vr_ligne(t$t("valeur_risque_cap_t1"), .vr_eur(cap$vc_t1_eur, t)),
          .vr_liste_avertissements(r$avertissements, t),
          .vr_info_inventaire(r$inventaire_info, t))
      }
    })

    output$capital_table <- shiny::renderUI({
      r <- resultat()
      pc <- r$capital$par_classe
      if (is.null(r) || !is.data.frame(pc) || !nrow(pc)) return(NULL)
      t <- i18n()
      .vr_table(
        c(t$t("valeur_risque_t_inv"), t$t("valeur_risque_t_ugf"),
          t$t("valeur_risque_t_essence"), t$t("valeur_risque_t_classe"),
          t$t("valeur_risque_t_volume"), t$t("valeur_risque_t_valeur")),
        lapply(seq_len(nrow(pc)), function(i) {
          list(.vr_cell(pc$inventaire[i], t), .vr_cell(pc$id_ugf[i], t),
               .vr_cell(pc$essence[i], t), .vr_cell(pc$classe_diametre_cm[i], t),
               .vr_num(pc$volume_m3[i], t, 1), .vr_eur(pc$valeur_eur[i], t))
        }))
    })

    output$taux_affiche <- shiny::renderUI({
      r <- resultat()
      if (is.null(r) || is.null(r$taux)) return(NULL)
      t <- i18n()
      src <- if (identical(r$taux$source, "proprietaire")) {
        t$t("valeur_risque_taux_prop")
      } else {
        t$t("valeur_risque_taux_voc")
      }
      .vr_ligne(paste0(t$t("valeur_risque_taux"), " \u2014 ", src), .vr_pct(r$taux$valeur, t))
    })

    output$prix_table <- shiny::renderUI({
      r <- resultat()
      p <- r$prix
      if (is.null(r) || !is.data.frame(p) || !nrow(p)) return(NULL)
      t <- i18n()
      oui_non <- function(x) {
        if (isTRUE(x)) t$t("valeur_risque_oui") else t$t("valeur_risque_non")
      }
      .vr_table(
        c(t$t("valeur_risque_t_essence"), t$t("valeur_risque_p_prix"),
          t$t("valeur_risque_p_source"), t$t("valeur_risque_p_annee"),
          t$t("valeur_risque_p_estime"), t$t("valeur_risque_p_prov")),
        lapply(seq_len(nrow(p)), function(i) {
          list(.vr_cell(p$essence[i], t), .vr_num(p$prix_eur_m3[i], t),
               .vr_libelle_source(p$source[i], t), .vr_cell(p$annee_prix[i], t),
               oui_non(p$estime[i]), oui_non(p$provisoire[i]))
        }))
    })

    output$deflateur_affiche <- shiny::renderUI({
      d <- resultat()$deflateur
      if (is.null(d)) return(NULL)
      # Annee reellement utilisee : si des annees ont ete ramenees a la derniere
      # publiee, les montants sont en euros de cette annee-la.
      an <- if (length(d$annees_ramenees) && !.vr_na(d$annee_max)) d$annee_max else d$annee_euros
      htmltools::tags$small(class = "text-muted",
        sprintf(i18n()$t("valeur_risque_deflateur"), an,
                d$annee_base_indice, d$serie_id, d$source))
    })

    output$bilan_panel <- shiny::renderUI({
      r <- resultat()
      if (is.null(r)) return(NULL)
      t <- i18n()
      if (isTRUE(bilan_visible())) {
        b <- r$bilan
        ligne3 <- function(lib, a, b2) {
          htmltools::tags$tr(htmltools::tags$td(lib), htmltools::tags$td(a),
                             htmltools::tags$td(b2))
        }
        return(htmltools::tagList(
          htmltools::tags$h5(t$t("valeur_risque_bilan")),
          htmltools::tags$div(class = "text-muted", .vr_statut_texte(r, t)),
          if (identical(r$statut, "indicatif")) {
            htmltools::tags$div(class = "alert alert-warning",
                                t$t("valeur_risque_indicatif"))
          },
          if (identical(r$statut, "sans_flux_en_periode")) {
            htmltools::tags$div(class = "alert alert-info",
                                t$t("valeur_risque_vide_flux_pdt"))
          },
          htmltools::tags$table(class = "table table-sm",
            htmltools::tags$thead(htmltools::tags$tr(
              htmltools::tags$th(""),
              htmltools::tags$th(t$t("valeur_risque_sans_aide")),
              htmltools::tags$th(t$t("valeur_risque_avec_aide")))),
            htmltools::tags$tbody(
              ligne3(t$t("valeur_risque_l_solde"),
                     .vr_eur(b$solde_gestion_sans_aide_eur, t),
                     .vr_eur(b$solde_gestion_avec_aide_eur, t)),
              ligne3(t$t("valeur_risque_l_varcap"),
                     .vr_eur(b$variation_capital_eur, t),
                     .vr_eur(b$variation_capital_eur, t)),
              ligne3(t$t("valeur_risque_l_total"),
                     .vr_eur(b$bilan_sans_aide_eur, t),
                     .vr_eur(b$bilan_avec_aide_eur, t)),
              ligne3(t$t("valeur_risque_l_ha_an"),
                     .vr_eur(b$bilan_sans_aide_eur_ha_an, t),
                     .vr_eur(b$bilan_avec_aide_eur_ha_an, t))))))
      }
      if (identical(r$statut, "sans_second_inventaire")) {
        return(htmltools::tags$div(
          sprintf(t$t("valeur_risque_tresorerie"), .vr_eur(r$solde_tresorerie_eur, t))))
      }
      htmltools::tags$div(class = "text-muted", t$t("valeur_risque_sans_flux"))
    })

    output$fourchette_panel <- shiny::renderUI({
      f <- resultat()$fourchette
      if (is.null(f)) return(NULL)
      t <- i18n()
      un_seul <- is.null(f$vc_t0) || all(is.na(f$vc_t0))  # un seul inventaire : pas de t0, pas de variation
      htmltools::tagList(
        htmltools::tags$h6(t$t("valeur_risque_fourchette")),
        if (un_seul) {
          htmltools::tags$div(class = "text-muted small", t$t("valeur_risque_f_meth_seul"))
        } else if (!is.null(m <- .vr_methode_fourchette(f, t))) {
          htmltools::tags$div(class = "text-muted small", m)
        },
        if (!un_seul) .vr_ligne(t$t("valeur_risque_f_vc_t0"), .vr_intervalle(f$vc_t0, t)),
        .vr_ligne(t$t("valeur_risque_f_vc_t1"), .vr_intervalle(f$vc_t1, t)),
        if (!un_seul) .vr_ligne(t$t("valeur_risque_f_var"), .vr_intervalle(f$variation_capital, t)),
        if (!un_seul) .vr_ligne(t$t("valeur_risque_f_res"), .vr_intervalle(f$bilan_sans_aide, t)))
    })

    output$affouage_panel <- shiny::renderUI({
      if (!isTRUE(bilan_visible())) return(NULL)
      t <- i18n()
      a <- resultat()$bilan$avantage_habitants_eur
      htmltools::tagList(
        htmltools::tags$h6(t$t("valeur_risque_affouage")),
        if (is.null(a) || is.na(a)) {
          t$t("valeur_risque_aff_inconn")
        } else {
          sprintf(t$t("valeur_risque_aff_texte"), .vr_eur(a, t))
        })
    })

    output$investissements_panel <- shiny::renderUI({
      if (!isTRUE(bilan_visible())) return(NULL)
      t <- i18n()
      v <- resultat()$bilan$investissements_durables_eur
      htmltools::tagList(
        htmltools::tags$h6(t$t("valeur_risque_invest")),
        sprintf(t$t("valeur_risque_inv_texte"), .vr_eur(v, t)))
    })

    output$qualite_flux_panel <- shiny::renderUI({
      if (!isTRUE(bilan_visible())) return(NULL)
      q <- resultat()$qualite_flux
      if (!is.data.frame(q) || !nrow(q)) return(NULL)
      t <- i18n()
      ndp <- q$ndp[!is.na(q$ndp)]
      htmltools::tagList(
        htmltools::tags$h6(t$t("valeur_risque_qualite")),
        htmltools::tags$div(sprintf(t$t("valeur_risque_q_reprise"),
                                    sum(q$reprise, na.rm = TRUE), nrow(q))),
        if (length(ndp)) {
          htmltools::tags$div(sprintf(t$t("valeur_risque_q_ndp"), min(ndp), max(ndp)))
        })
    })
  })
}
