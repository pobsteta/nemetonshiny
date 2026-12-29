# Module Itineraires du plan d'actions (mission 066, specs 065 du coeur).
# Presentation seule : le calcul est dans R/service_itineraires.R, le jugement
# dans nemeton (itineraires_admissibles / comparer_itineraires / profils_poids).

#' Itineraires module UI
#'
#' @param id Character. Module namespace ID.
#' @return Shiny UI elements.
#' @noRd
mod_itineraires_ui <- function(id) {
  ns <- shiny::NS(id)
  lang <- tryCatch(get_app_options()$language, error = function(e) "fr") %||% "fr"
  i18n <- get_i18n(lang)
  choix <- .itin_profils_choix(lang)
  defaut <- if ("profil_gestionnaire_expert" %in% choix) {
    "profil_gestionnaire_expert"
  } else if (length(choix)) unname(choix[1]) else NULL
  htmltools::div(
    class = "itin-page",
    htmltools::div(
      class = "d-flex align-items-center gap-2 flex-wrap mb-2",
      htmltools::tags$label(`for` = ns("profil"), class = "mb-0 fw-semibold",
                            i18n$t("itin_profil_label")),
      shiny::selectInput(ns("profil"), label = NULL, choices = choix,
                         selected = defaut, width = "22rem")
    ),
    # Bandeaux (et messages quand il n'y a rien a montrer).
    shiny::uiOutput(ns("contenu")),
    # Statique : changer de profil garde le sous-onglet ouvert.
    bslib::navset_underline(
      id = ns("vue"),
      bslib::nav_panel(
        title = i18n$t("itin_h_classement"), value = "classement",
        shiny::uiOutput(ns("classement"), class = "itin-zone")),
      bslib::nav_panel(
        title = i18n$t("itin_h_admissibles"), value = "admissibles",
        shiny::uiOutput(ns("admissibles"), class = "itin-zone"))
    )
  )
}


# Une table HTML simple (pas de DT : le contenu est court et testable).
# `infobulles` : liste nommee colonne -> vecteur de textes, poses en `title`
# (infobulle) sur les cellules de cette colonne quand le texte n'est pas vide.
.itin_html_table <- function(df, colonnes, entetes, classes_ligne = NULL,
                             infobulles = list()) {
  tete <- htmltools::tags$tr(lapply(entetes, htmltools::tags$th))
  lignes <- lapply(seq_len(nrow(df)), function(i) {
    htmltools::tags$tr(
      class = if (!is.null(classes_ligne)) classes_ligne[i],
      lapply(colonnes, function(cn) {
        tip <- infobulles[[cn]][i]
        htmltools::tags$td(
          title = if (!is.null(tip) && !is.na(tip) && nzchar(tip)) tip,
          as.character(df[[cn]][i]))
      }))
  })
  htmltools::div(
    class = "itin-defile",
    htmltools::tags$table(class = "table table-sm table-striped align-middle",
                          htmltools::tags$thead(tete),
                          htmltools::tags$tbody(lignes)))
}


# Un bandeau d'une ligne : resume visible, detail au clic.
.itin_bandeau <- function(resume, detail, classe = "alert-warning") {
  htmltools::tags$details(
    class = paste("alert small py-1 px-2 mb-1", classe),
    htmltools::tags$summary(resume),
    htmltools::div(class = "mt-1", detail))
}


# Bandeaux des trois donnees (pente, desserte, aires protegees). Une donnee
# manquante reste visible sans clic, avec la facon de l'obtenir (mission 388) ;
# les donnees fournies se deplient.
.itin_bandeau_donnees <- function(donnees, i18n) {
  if (is.null(donnees)) return(NULL)
  noms <- c(pente = "itin_don_pente", desserte = "itin_don_desserte",
            protection = "itin_don_protection")
  comment <- c(pente = "itin_don_how_pente", desserte = "itin_don_how_desserte",
               protection = "itin_don_how_protect")
  ok <- vapply(names(noms), function(n) isTRUE(donnees[[n]]), logical(1))
  htmltools::tagList(
    lapply(names(noms)[!ok], function(n) {
      htmltools::div(
        class = "alert alert-secondary small py-1 px-2 mb-1",
        htmltools::tags$strong(i18n$t(noms[[n]])), " : ",
        paste(i18n$t("itin_don_manque"), "-", i18n$t(comment[[n]])))
    }),
    if (any(ok)) {
      .itin_bandeau(
        sprintf("%s : %d/%d %s", i18n$t("itin_don_titre"), sum(ok), length(ok),
                i18n$t("itin_don_fournie")),
        htmltools::tags$ul(class = "mb-0", lapply(names(noms)[ok], function(n) {
          htmltools::tags$li(htmltools::tags$strong(i18n$t(noms[[n]])), " : ",
                             i18n$t("itin_don_fournie"))
        })),
        if (all(ok)) "alert-success" else "alert-secondary")
    })
}


# Nom des UGF a la place de l'identifiant ; a defaut de nom, l'identifiant.
.itin_nommer <- function(df, noms) {
  if (is.null(df) || !length(noms)) return(df)
  n <- unname(noms[df$ugf])
  df$ugf <- ifelse(is.na(n) | !nzchar(n), df$ugf, n)
  df
}


# Message quand il n'y a rien a calculer (NULL si le statut est "ok").
.itin_message <- function(res, i18n) {
  if (identical(res$statut, "ok")) return(NULL)
  if (identical(res$statut, "erreur")) {
    return(htmltools::div(class = "alert alert-warning small", i18n$t("itin_erreur")))
  }
  cle <- switch(res$statut, sans_projet = "itin_aucun_projet",
                sans_ugf = "itin_aucune_ugf", noyau_absent = "itin_noyau_absent",
                "itin_aucune_ugf")
  htmltools::div(class = "alert alert-info small mb-2", i18n$t(cle))
}


.itin_bandeaux <- function(res, i18n) {
  if (!identical(res$statut, "ok")) return(.itin_message(res, i18n))
  cat_etat <- .itin_etat_catalogue(res$catalogue)
  htmltools::tagList(
    # Les poids sont provisoires (decision de Pascal, 2026-11-25).
    .itin_bandeau(i18n$t("itin_poids_provisoires_court"), i18n$t("itin_poids_provisoires")),
    if (cat_etat[["a_sourcer"]] > 0L) {
      .itin_bandeau(
        sprintf(i18n$t("itin_catalogue_court"), cat_etat[["a_sourcer"]], cat_etat[["total"]]),
        sprintf(i18n$t("itin_catalogue_sourcage"),
                cat_etat[["a_sourcer"]], cat_etat[["total"]]))
    },
    .itin_bandeau_donnees(res$donnees, i18n)
  )
}


.itin_aucun <- function(i18n) {
  htmltools::div(class = "alert alert-info small mb-2", i18n$t("itin_aucun_comparable"))
}


.itin_bloc_classement <- function(res, i18n, noms = NULL) {
  if (!identical(res$statut, "ok")) return(NULL)
  clas <- .itin_nommer(
    itineraires_table_classement(res$comparaison, res$catalogue, i18n), noms)
  htmltools::tagList(
    htmltools::p(class = "small text-muted my-1", i18n$t("itin_rang_note")),
    if (is.null(clas)) .itin_aucun(i18n) else
      .itin_html_table(clas, c("ugf", "rang", "itineraire", "evaluees", "gagnantes",
                               "perdantes", "pareto"),
                       c(i18n$t("itin_col_ugf"), i18n$t("itin_col_rang"),
                         i18n$t("itin_col_itineraire"), i18n$t("itin_col_evaluees"),
                         i18n$t("itin_col_gagnantes"), i18n$t("itin_col_perdantes"),
                         i18n$t("itin_col_pareto"))))
}


.itin_bloc_admissibles <- function(res, i18n, noms = NULL) {
  if (!identical(res$statut, "ok")) return(NULL)
  adm <- .itin_nommer(
    itineraires_table_admissibles(res$admissibles, res$catalogue, i18n), noms)
  if (is.null(adm)) return(.itin_aucun(i18n))
  cls <- c(admissible = "", exclu = "text-muted", manquant = "table-warning")
  .itin_html_table(adm, c("ugf", "itineraire", "etat", "raison"),
                   c(i18n$t("itin_col_ugf"), i18n$t("itin_col_itineraire"),
                     i18n$t("itin_col_etat"), i18n$t("itin_col_raison")),
                   unname(cls[adm$statut]),
                   infobulles = list(raison = adm$detail))
}


#' Contenu de l'onglet Itineraires
#'
#' Pur (testable hors session) : prend le resultat de [itineraires_calculer()].
#'
#' @param res Sortie de `itineraires_calculer()`.
#' @param i18n Traducteur.
#' @param noms Vecteur nomme ug_id -> nom d'UGF.
#' @return Tag list.
#' @noRd
itineraires_rendre <- function(res, i18n, noms = NULL) {
  htmltools::tagList(.itin_bandeaux(res, i18n),
                     .itin_bloc_classement(res, i18n, noms),
                     .itin_bloc_admissibles(res, i18n, noms))
}


# Noms des UGF du projet (meme source que le tableau des actions).
.itin_noms_ugf <- function(project) {
  if (is.null(project)) return(NULL)
  sf <- tryCatch(ug_build_sf(project), error = function(e) NULL)
  if (is.null(sf) || !nrow(sf) || is.null(sf$label)) return(NULL)
  stats::setNames(as.character(sf$label), as.character(sf$ug_id))
}


#' Itineraires module server
#'
#' @param id Character. Module namespace ID.
#' @param app_state Shared `reactiveValues` (`current_project`, `language`).
#' @noRd
mod_itineraires_server <- function(id, app_state) {
  shiny::moduleServer(id, function(input, output, session) {
    resultat <- shiny::reactive({
      itineraires_calculer(app_state$current_project,
                           input$profil %||% "profil_gestionnaire_expert")
    })
    noms <- shiny::reactive(.itin_noms_ugf(app_state$current_project))
    i18n_r <- shiny::reactive(get_i18n(app_state$language %||% "fr"))
    output$contenu <- shiny::renderUI(.itin_bandeaux(resultat(), i18n_r()))
    output$classement <- shiny::renderUI(
      .itin_bloc_classement(resultat(), i18n_r(), noms()))
    output$admissibles <- shiny::renderUI(
      .itin_bloc_admissibles(resultat(), i18n_r(), noms()))
  })
}
