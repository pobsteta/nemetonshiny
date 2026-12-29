# Module "effet de la gestion" de la Synthese (mission 067, spec 068 du coeur).
#
# Un bouton lance, a la demande, `nemeton::effet_gestion()` (via
# `R/service_effet_gestion.R`) sur le type de gestion declare par UGF ; le
# tableau « ce que la gestion a produit sur ce massif » s'affiche seulement si au
# moins deux types sont renseignes. Aucune logique metier : l'effet, l'intervalle
# a 90 % et le statut viennent du coeur. Le calcul est long (quelques dizaines de
# secondes avec ranger) : `ExtendedTask`, retour immediat, bouton lie a la tache.

#' Effet de la gestion - UI
#' @param id Identifiant du module.
#' @noRd
mod_effet_gestion_ui <- function(id) {
  ns <- shiny::NS(id)
  i18n <- get_i18n(get_app_options()$language)
  action_sidebar_layout(
    ns("actions_collapse"), i18n,
    actions = htmltools::tagList(
      bslib::input_task_button(
        ns("run"), i18n$t("eg_run"),
        icon = shiny::icon("scale-balanced"),
        label_busy = i18n$t("eg_busy"),
        # Bouton a bordure : le PDF reste l'action principale de la Synthese.
        type = "outline-primary",
        class = "w-100 mb-3"
      ),
      shiny::uiOutput(ns("reference"))
    ),
  bslib::card(
    id = ns("carte"),
    bslib::card_header(
      class = "d-flex align-items-center gap-2",
      i18n$t("eg_title"),
      bslib::popover(
        htmltools::tags$span(
          class = "text-info", style = "cursor: help;",
          shiny::icon("circle-info", class = "fa-sm")
        ),
        htmltools::HTML(i18n$t("eg_aide")),
        title = i18n$t("eg_aide_titre")
      )
    ),
    bslib::card_body(
      shiny::uiOutput(ns("intro")),
      shiny::uiOutput(ns("exclues")),
      shiny::uiOutput(ns("bandeau_station")),
      shiny::uiOutput(ns("etat")),
      shiny::tableOutput(ns("tableau")),
      shiny::uiOutput(ns("mention"))
    )
  )
  )
}

#' Signature des types de gestion d'un projet (detecte un resultat perime)
#' @noRd
.eg_signature <- function(ugs) {
  if (is.null(ugs) || !is.data.frame(ugs) || nrow(ugs) == 0L) return("")
  ugs <- .ug_gestion_normaliser(ugs)
  paste(ugs$ug_id, ugs$type_gestion, sep = "=", collapse = ";")
}

#' Effet de la gestion - serveur
#'
#' @param id Identifiant du module.
#' @param app_state reactiveValues de l'application.
#' @return Une liste de reactives : `status` (etat de la tache), `resultat`
#'   (dernier resultat du service, ou `NULL`).
#' @noRd
mod_effet_gestion_server <- function(id, app_state) {
  shiny::moduleServer(id, function(input, output, session) {
    rv <- shiny::reactiveValues(resultat = NULL, pid = NULL, signature = NULL,
                                ref_calc = NULL)

    i18n_r <- shiny::reactive(get_i18n(app_state$language %||% "fr"))
    ugs_r <- shiny::reactive(app_state$current_project$ugs)
    signature_r <- shiny::reactive(.eg_signature(ugs_r()))
    types_r <- shiny::reactive(effet_gestion_types_renseignes(ugs_r()))

    # Tache longue : worker `future` (jamais dans la boucle Shiny).
    .dev_pkg_path <- tryCatch(
      if (isTRUE(pkgload::is_dev_package("nemetonshiny")))
        find.package("nemetonshiny") else NULL,
      error = function(e) NULL)
    task <- shiny::ExtendedTask$new(function(units, reference, dev_path, app_opts) {
      # Tests : execution dans le processus (le coeur est simule), toujours
      # derriere une promesse - meme sequence d'etats que le worker.
      if (isTRUE(getOption("nemetonshiny.effet_gestion_inline"))) {
        return(promises::promise(function(resolve, reject) {
          .later_sur(function() {
            tryCatch(resolve(effet_gestion_calculer(units, reference)),
                     error = function(e) reject(e))
          })
        }))
      }
      if (requireNamespace("future", quietly = TRUE)) {
        plan_classes <- class(future::plan())
        if (!any(c("multisession", "multicore", "cluster") %in% plan_classes)) {
          .ensure_async_plan()
        }
      }
      promises::future_promise({
        on.exit(utils::getFromNamespace(".release_worker_memory", "nemetonshiny")(), add = TRUE)
        if (!is.null(dev_path) && requireNamespace("pkgload", quietly = TRUE)) {
          pkgload::load_all(dev_path, quiet = TRUE)
        } else {
          loadNamespace("nemetonshiny")
        }
        options(nemeton.app_options = app_opts)
        utils::getFromNamespace("effet_gestion_calculer", "nemetonshiny")(units, reference)
      }, seed = TRUE)
    })
    # Le bouton reste grise pendant tout le calcul, meme apres un flush reactif.
    bslib::bind_task_button(task, "run")

    # Reference choisie : l'entree si elle est encore un type renseigne, sinon le
    # plus frequent (le meme que le coeur prendrait).
    reference_r <- shiny::reactive({
      tp <- types_r()
      if (length(tp) < 1L) return(NULL)
      choix <- input$reference
      if (!is.null(choix) && choix %in% names(tp)) choix
      else effet_gestion_reference_defaut(ugs_r())
    })

    # Changer de reference : le tableau calcule sous l'autre reference s'efface.
    shiny::observeEvent(input$reference, {
      if (!identical(input$reference, rv$ref_calc)) rv$resultat <- NULL
    }, ignoreInit = TRUE)

    # Un autre projet, ou d'autres types declares : le resultat n'est plus le bon.
    shiny::observeEvent(list(app_state$project_id, signature_r()), {
      if (!identical(rv$signature, signature_r()) || !identical(rv$pid, app_state$project_id)) {
        rv$resultat <- NULL
      }
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$run, {
      i18n <- i18n_r()
      if (!effet_gestion_calculable(ugs_r())) {
        # Moins de deux types : message de saisie, aucun appel au coeur.
        shiny::showNotification(.eg_chemin_texte(i18n, "eg_need_types"),
                                type = "warning", duration = 8)
        return()
      }
      project <- shiny::isolate(app_state$current_project)
      # Livrable de station importe (mission 314) : hydric / bioclim en
      # covariables d'ajustement ; sans livrable, comportement inchange.
      pid_liv <- shiny::isolate(app_state$project_id %||% project$id)
      livrable <- if (is.null(pid_liv)) NULL else
        tryCatch(livrable_station_actif(get_project_path(pid_liv)), error = function(e) NULL)
      units <- effet_gestion_unites(project_family_scores(project), project$ugs, livrable)
      if (is.null(units)) {
        shiny::showNotification(i18n$t("eg_no_data"), type = "warning", duration = 8)
        return()
      }
      rv$pid <- shiny::isolate(app_state$project_id %||% project$id)
      rv$signature <- shiny::isolate(signature_r())
      reference <- shiny::isolate(reference_r())
      rv$ref_calc <- reference
      rv$resultat <- NULL
      shiny::showNotification(i18n$t("eg_running"), id = session$ns("notif"),
                              type = "message", duration = NULL)
      task$invoke(units, reference, .dev_pkg_path, get_app_options())
    })

    shiny::observeEvent(task$status(), {
      st <- task$status()
      if (!st %in% c("success", "error")) return()
      i18n <- i18n_r()
      shiny::removeNotification(session$ns("notif"))
      if (!.est_projet_courant(app_state, rv$pid)) return()
      res <- if (identical(st, "success")) {
        tryCatch(task$result(),
                 error = function(e) list(erreur = .eg_erreur_code(conditionMessage(e))))
      } else {
        # Erreur de la tache elle-meme (worker) : code lisible, texte brut au journal.
        list(erreur = tryCatch({ task$result(); "calcul_impossible" },
                               error = function(e) .eg_erreur_code(conditionMessage(e))))
      }
      rv$resultat <- res
      if (is.null(res$erreur)) {
        shiny::showNotification(i18n$t("eg_done"), type = "message", duration = 5)
      } else {
        shiny::showNotification(sprintf(i18n$t("eg_error_fmt"), .eg_erreur_lisible(res$erreur, i18n, res$ecartees)),
                                type = "error", duration = 10)
      }
    })

    output$intro <- shiny::renderUI({
      i18n <- i18n_r()
      tp <- types_r()
      htmltools::tagList(
        htmltools::p(class = "text-muted", .eg_chemin_texte(i18n, "eg_intro")),
        if (length(tp) < 2L) {
          htmltools::div(class = "alert alert-info", shiny::icon("circle-info"), " ",
                         .eg_chemin_texte(i18n, "eg_need_types"))
        },
        if (length(tp) > 0L) {
          htmltools::p(class = "small text-muted", sprintf(
            i18n$t("eg_types_fmt"),
            paste(sprintf("%s (%d)", effet_gestion_libelle_type(names(tp), i18n), tp),
                  collapse = ", ")))
        }
      )
    })

    output$reference <- shiny::renderUI({
      i18n <- i18n_r()
      tp <- types_r()
      if (length(tp) < 2L) return(NULL)
      choix <- stats::setNames(
        names(tp), sprintf("%s (%d)", effet_gestion_libelle_type(names(tp), i18n), tp))
      htmltools::div(
        class = "mb-2",
        htmltools::tags$label(`for` = session$ns("reference"), class = "mb-0 fw-semibold",
                              i18n$t("eg_ref_label")),
        shiny::selectInput(session$ns("reference"), label = NULL, choices = choix,
                           selected = shiny::isolate(reference_r()), width = "100%"))
    })

    # UGF sans type declare : laissees hors du contraste, et dit avant le calcul.
    output$exclues <- shiny::renderUI({
      n <- effet_gestion_ugf_exclues(ugs_r())
      if (n < 1L) return(NULL)
      i18n <- i18n_r()
      htmltools::p(class = "small text-muted", shiny::icon("circle-info"), " ",
                   if (n == 1L) i18n$t("eg_exclues_un") else sprintf(i18n$t("eg_exclues_fmt"), n))
    })

    # Le tableau n'existe que si au moins deux types sont renseignes, que le
    # resultat correspond aux types declares maintenant ET a la reference choisie.
    resultat_valide <- shiny::reactive({
      if (!effet_gestion_calculable(ugs_r())) return(NULL)
      res <- rv$resultat
      if (is.null(res) || !identical(rv$signature, signature_r())) return(NULL)
      if (!identical(rv$ref_calc, reference_r())) return(NULL)
      res
    })

    output$etat <- shiny::renderUI({
      i18n <- i18n_r()
      if (!is.null(rv$resultat) && !is.null(rv$signature) &&
          !identical(rv$signature, signature_r()) &&
          effet_gestion_calculable(ugs_r())) {
        return(htmltools::div(class = "alert alert-warning", i18n$t("eg_perime")))
      }
      res <- resultat_valide()
      if (is.null(res)) return(NULL)
      if (!is.null(res$erreur)) {
        return(htmltools::div(class = "alert alert-warning",
                              .eg_erreur_lisible(res$erreur, i18n, res$ecartees)))
      }
      # Trop peu d'unites : renvoi a l'encart de Valeur & risque (mission 333).
      htmltools::tagList(
        .eg_etat_tags(res, i18n),
        if (any(res$resume$statut %in% "trop_peu_unites")) {
          htmltools::p(class = "small", i18n$t("vr_ecl_renvoi"))
        })
    })

    # Meme bandeau de livrable perime que dans Atlas > Station (mission 315).
    output$bandeau_station <- shiny::renderUI({
      pid <- app_state$project_id %||% app_state$current_project$id
      tryCatch(station_bandeau_projet(pid, i18n_r()), error = function(e) NULL)
    })

    output$tableau <- shiny::renderTable({
      res <- resultat_valide()
      if (is.null(res) || !is.null(res$erreur)) return(NULL)
      effet_gestion_tableau(res$resume, i18n_r(), res$ajustement %||% "aipw")
    }, striped = TRUE, hover = TRUE, bordered = TRUE, na = "")

    output$mention <- shiny::renderUI({
      res <- resultat_valide()
      if (is.null(res) || !is.null(res$erreur)) return(NULL)
      htmltools::p(class = "small fst-italic text-muted", i18n_r()$t(
        if (identical(res$ajustement, "aucun")) "eg_mention_non_ajuste" else "eg_mention"))
    })

    list(status = shiny::reactive(task$status()),
         resultat = shiny::reactive(rv$resultat))
  })
}

#' Bandeau, reference et liste des variables ecartees d'un resultat valide
#' @noRd
.eg_etat_tags <- function(res, i18n) {
  ecart <- .eg_ecartees_texte(res$ecartees, i18n)
  htmltools::tagList(
    if (identical(res$ajustement, "aucun")) {
      htmltools::div(class = "alert alert-warning fw-bold", role = "alert",
                     if (isTRUE(res$sans_station)) i18n$t("eg_non_ajuste_sans_station")
                     else .eg_non_ajuste_texte(i18n, ecart, res))
    },
    htmltools::p(class = "small", sprintf(
      i18n$t("eg_ref_fmt"), effet_gestion_libelle_type(res$reference, i18n))),
    .eg_station_tags(res$station, i18n),
    # La liste des variables ecartees n'est montree qu'une fois : le bandeau
    # non ajuste la porte deja (mission 303b).
    if (nzchar(ecart) && !identical(res$ajustement, "aucun")) {
      htmltools::p(class = "small text-muted",
                   sprintf(i18n$t("eg_ecartees_fmt"), ecart))
    })
}

#' Mentions de l'ajustement sur la station (mission 314)
#'
#' « Ajuste sur la station : hydric, bioclim (carte <producteur>, SER <ser>,
#' non validee ; part extrapolee 29,6 %) » et le nombre d'UGF sans valeur de
#' station exclues. Aucune carte ni valeur de gradient : ajustement seulement.
#' @noRd
.eg_station_tags <- function(st, i18n) {
  if (is.null(st)) return(NULL)
  pct <- function(x) format(round(100 * x, 1), nsmall = 1,
                            decimal.mark = if (identical(i18n$language, "fr")) "," else ".")
  noms <- vapply(st$utilisees, function(n) {
    t <- i18n$t(paste0("eg_cov_", n)); if (identical(t, paste0("eg_cov_", n))) n else t
  }, character(1))
  detail <- c(sprintf(i18n$t("eg_station_carte"), st$producteur %||% "-"),
              if (!is.null(st$ser) && !is.na(st$ser)) sprintf(i18n$t("eg_station_ser"), st$ser),
              if (identical(st$statut, "non_valide")) i18n$t("eg_station_non_validee"),
              if (!is.null(st$part_extrapolee) && !is.na(st$part_extrapolee))
                sprintf(i18n$t("eg_station_extrapolee"), pct(st$part_extrapolee)))
  htmltools::tagList(
    if (length(st$utilisees)) htmltools::p(class = "small", sprintf(
      i18n$t("eg_station_ajuste"), paste(noms, collapse = ", "), paste(detail, collapse = ", "))),
    if (isTRUE(st$n_sans_valeur > 0L)) htmltools::p(class = "small text-muted",
      if (st$n_sans_valeur == 1L) i18n$t("eg_station_sans_valeur_un")
      else sprintf(i18n$t("eg_station_sans_valeur"), st$n_sans_valeur)))
}

#' Covariables ecartees, en une phrase (vide si aucune)
#' @noRd
.eg_ecartees_texte <- function(ecartees, i18n) {
  if (is.null(ecartees) || nrow(ecartees) == 0L) return("")
  raison <- vapply(ecartees$raison, function(r) i18n$t(paste0("eg_ecart_", r)), character(1))
  lib <- vapply(ecartees$nom, function(n) {
    cle <- paste0("eg_cov_", n)
    t <- i18n$t(cle)
    if (identical(t, cle)) n else t
  }, character(1))
  paste(sprintf("%s (%s)", lib, raison), collapse = ", ")
}

#' Bandeau comparaison non ajustee (station homogene)
#' @noRd
.eg_non_ajuste_texte <- function(i18n, ecart, res = NULL) {
  # Station ecartee par le plafond ou par l'exclusion d'UGF : jamais « station
  # homogene » (faux) ; phrase propre a la raison (mission 314).
  ec <- res$ecartees
  liv <- if (!is.null(ec) && nrow(ec)) ec[ec$nom %in% EG_COV_LIVRABLE, , drop = FALSE] else NULL
  if (!is.null(liv) && any(liv$raison == "au_dela_nombre_permis")) {
    return(sprintf(i18n$t("eg_non_ajuste_plafond"), res$station$n_comparees %||% 0L,
                   EG_COV_UGF_PAR_COV))
  }
  if (!is.null(liv) && any(liv$raison == "exclusion_ugf")) {
    return(sprintf(i18n$t("eg_non_ajuste_exclusion"), EG_MIN_PAR_TRAITEMENT))
  }
  sprintf(i18n$t("eg_non_ajuste"), if (nzchar(ecart)) ecart else "-")
}

#' Message d'erreur du calcul : jamais de texte brut du coeur
#'
#' @param erreur Code du service ([effet_gestion_calculer()]).
#' @param ecartees data.frame des covariables ecartees, ou `NULL`.
#' @noRd
.eg_erreur_lisible <- function(erreur, i18n, ecartees = NULL) {
  code <- as.character(erreur)
  switch(code,
    sans_unites = i18n$t("eg_no_data"),
    un_seul_type = .eg_chemin_texte(i18n, "eg_need_types"),
    station_homogene = {
      txt <- .eg_ecartees_texte(ecartees, i18n)
      sprintf(i18n$t("eg_station_homogene"), if (nzchar(txt)) txt else "-")
    },
    sprintf(i18n$t("eg_calcul_impossible_fmt"), "calcul_impossible"))
}

#' Texte portant le vrai chemin Selection > Tableau UGF (panneau lateral)
#'
#' Le chemin est construit depuis les libelles i18n des onglets (jamais en dur).
#' @noRd
.eg_chemin_texte <- function(i18n, cle) {
  sprintf(i18n$t(cle), i18n$t("tab_selection"), i18n$t("tab_tableau_ug"),
          i18n$t("ug_gestion"))
}
