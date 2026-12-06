# Onglet "Valeur & risque" (spec 076, lot 1, mission 184).
# Aucune logique metier : tout passe par service_valeur_risque().

.vr_nbsp <- "\u00a0"

# Montant en euros ; NA = "inconnu", jamais 0.
.vr_eur <- function(x, i18n) {
  if (is.null(x) || length(x) != 1L || is.na(x)) return(i18n$t("valeur_risque_inconnu"))
  s <- format(round(abs(x)), big.mark = .vr_nbsp, scientific = FALSE, trim = TRUE)
  paste0(if (x < 0) "\u2212" else "", s, .vr_nbsp, "\u20ac")
}

.vr_pct <- function(x) {
  paste0(format(round(x * 100, 2), decimal.mark = ",", trim = TRUE), .vr_nbsp, "%")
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
  if (is.na(s) || !s %in% names(cles)) return(s)
  i18n$t(cles[[s]])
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
    erreur <- shiny::reactiveVal(NULL)

    inventaire <- shiny::reactive({
      p <- app_state$current_project
      if (is.null(p)) return(NULL)
      tryCatch(lire_inventaire_valeur_risque(p), error = function(e) NULL)
    })
    codes <- shiny::reactive({
      t1 <- inventaire()$t1
      if (is.null(t1) || !"essence" %in% names(t1)) return(character(0))
      v <- unique(as.character(t1$essence))
      sort(v[!is.na(v) & nzchar(v)])
    })

    bilan_visible <- shiny::reactive({
      r <- resultat()
      !is.null(r) && r$statut %in% c("complet", "indicatif") && !is.null(r$bilan)
    })

    output$prix_saisie_ui <- shiny::renderUI({
      lapply(codes(), function(c) {
        shiny::numericInput(ns(paste0("prix_", c)), c, value = NA, min = 0)
      })
    })

    # Message i18n par classe de condition : jamais le texte brut du coeur.
    message_pour <- function(e) {
      cl <- class(e)
      cle <- if ("nemeton_vr_taux_invalide" %in% cl) {
        "valeur_risque_err_taux"
      } else if ("nemeton_vr_periode_invalide" %in% cl) {
        "valeur_risque_err_periode"
      } else if ("nemeton_vr_deflateur_manquant" %in% cl) {
        "valeur_risque_err_defl"
      } else if (any(grepl("^nemeton_vr_contrat", cl))) {
        "valeur_risque_err_flux"
      } else {
        "valeur_risque_err_autre"
      }
      i18n()$t(cle)
    }

    shiny::observeEvent(input$calculer, {
      projet <- app_state$current_project
      if (is.null(projet)) return()
      erreur(NULL)
      cs <- codes()
      if (is.null(inventaire()$t1)) {
        resultat(NULL)
        erreur(i18n()$t("valeur_risque_err_inv"))
        return()
      }
      taux <- input$taux_proprietaire
      if (is.null(taux) || length(taux) != 1L || is.na(taux)) taux <- NULL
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
        erreur(message_pour(res))
      } else {
        resultat(res)
      }
    })

    output$message_erreur <- shiny::renderUI({
      m <- erreur()
      if (is.null(m)) return(NULL)
      htmltools::tags$div(class = "alert alert-danger", role = "alert", m)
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
            " : ", .vr_eur(cap$vc_partiel_eur, t)))
      } else {
        htmltools::tagList(
          .vr_ligne(t$t("valeur_risque_cap_t0"), .vr_eur(cap$vc_t0_eur, t)),
          .vr_ligne(t$t("valeur_risque_cap_t1"), .vr_eur(cap$vc_t1_eur, t)))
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
          list(pc$inventaire[i], pc$id_ugf[i], pc$essence[i],
               pc$classe_diametre_cm[i], round(pc$volume_m3[i], 1),
               .vr_eur(pc$valeur_eur[i], t))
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
      .vr_ligne(paste0(t$t("valeur_risque_taux"), " \u2014 ", src), .vr_pct(r$taux$valeur))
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
          list(p$essence[i], p$prix_eur_m3[i], .vr_libelle_source(p$source[i], t),
               p$annee_prix[i], oui_non(p$estime[i]), oui_non(p$provisoire[i]))
        }))
    })

    output$deflateur_affiche <- shiny::renderUI({
      d <- resultat()$deflateur
      if (is.null(d)) return(NULL)
      htmltools::tags$small(class = "text-muted",
        sprintf(i18n()$t("valeur_risque_deflateur"), d$annee_euros,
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
          if (identical(r$statut, "indicatif")) {
            htmltools::tags$div(class = "alert alert-warning",
                                t$t("valeur_risque_indicatif"))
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
      htmltools::tagList(
        htmltools::tags$h6(t$t("valeur_risque_fourchette")),
        .vr_ligne(t$t("valeur_risque_f_vc_t0"), .vr_intervalle(f$vc_t0, t)),
        .vr_ligne(t$t("valeur_risque_f_vc_t1"), .vr_intervalle(f$vc_t1, t)),
        .vr_ligne(t$t("valeur_risque_f_var"), .vr_intervalle(f$variation_capital, t)),
        .vr_ligne(t$t("valeur_risque_f_res"), .vr_intervalle(f$bilan_sans_aide, t)))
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
      htmltools::tagList(
        htmltools::tags$h6(t$t("valeur_risque_qualite")),
        htmltools::tags$div(sprintf(t$t("valeur_risque_q_reprise"),
                                    sum(q$reprise, na.rm = TRUE), nrow(q))),
        htmltools::tags$div(sprintf(t$t("valeur_risque_q_ndp"),
                                    min(q$ndp, na.rm = TRUE), max(q$ndp, na.rm = TRUE))))
    })
  })
}
