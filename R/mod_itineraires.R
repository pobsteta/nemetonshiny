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
        shiny::uiOutput(ns("admissibles"), class = "itin-zone")),
      bslib::nav_panel(
        title = i18n$t("itin_h_essences"), value = "essences",
        # Saisie statique : un recalcul ne vide pas la selection.
        htmltools::div(
          class = "itin-saisie d-flex align-items-end gap-2 flex-wrap my-2",
          shiny::selectizeInput(ns("ess_ugf"), i18n$t("itin_col_ugf"),
                                choices = NULL, multiple = TRUE, width = "22rem"),
          shiny::selectizeInput(ns("ess_code"), i18n$t("itin_col_essence"),
                                choices = NULL, width = "18rem"),
          shiny::actionButton(ns("ess_appliquer"), i18n$t("itin_ess_appliquer"),
                              class = "btn-primary btn-sm mb-3"),
          shiny::actionButton(ns("ess_retirer"), i18n$t("itin_ess_retirer"),
                              class = "btn-outline-secondary btn-sm mb-3"),
          shiny::actionButton(ns("ess_tout"), i18n$t("itin_ess_tout"),
                              class = "btn-outline-primary btn-sm mb-3")),
        shiny::uiOutput(ns("essences"), class = "itin-zone"))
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
                i18n$t(if (sum(ok) > 1L) "itin_don_fournies" else "itin_don_fournie")),
        htmltools::tags$ul(class = "mb-0", lapply(names(noms)[ok], function(n) {
          htmltools::tags$li(htmltools::tags$strong(i18n$t(noms[[n]])), " : ",
                             i18n$t("itin_don_fournie"))
        })),
        if (all(ok)) "alert-success" else "alert-secondary")
    })
}


# L'essence, comptee en UGF : connues (avec provenance), a confirmer, manquantes.
.itin_bandeau_essences <- function(essences, i18n) {
  if (is.null(essences) || !nrow(essences)) return(NULL)
  total <- nrow(essences)
  conf <- if (is.null(essences$a_confirmer)) rep(FALSE, total) else essences$a_confirmer
  connue <- !is.na(essences$essence) & !conf
  n <- sum(connue)
  manque <- sum(is.na(essences$essence))
  sources <- c("bdforet", "projet", "choix", "carte")
  compte <- vapply(sources, function(s) sum(essences$source[connue] %in% s), integer(1))
  texte <- sprintf(i18n$t("itin_ess_compte"), n, total)
  if (n > 0L) {
    texte <- sprintf("%s (%s)", texte, paste(sprintf("%s : %d",
      vapply(paste0("itin_src_", sources[compte > 0L]), i18n$t, character(1)),
      compte[compte > 0L]), collapse = " ; "))
  }
  if (any(conf)) texte <- paste(texte, sprintf(i18n$t("itin_ess_nb_confirmer"), sum(conf)), sep = " ; ")
  if (manque > 0L) texte <- paste(texte, sprintf(i18n$t("itin_ess_nb_manque"), manque), sep = " ; ")
  complet <- n == total
  htmltools::div(
    class = paste("alert small py-1 px-2 mb-1",
                  if (complet) "alert-success" else "alert-secondary"),
    if (complet) texte else paste0(texte, ". ", i18n$t("itin_ess_how")))
}


# Libelle d'une classe (carte ou BD Foret) dans la langue de l'ecran ; inconnu :
# tel quel.
.itin_classe_libelle <- function(libelle, i18n) {
  cles <- grep("^itin_cl_", names(TRANSLATIONS), value = TRUE)
  fr <- vapply(cles, function(k) TRANSLATIONS[[k]]$fr, character(1))
  k <- cles[match(.itin_cle_groupe(libelle), .itin_cle_groupe(fr))]
  if (length(k) != 1L || is.na(k) || identical(i18n$language, "fr")) libelle
  else i18n$t(k)
}


# Les UGF, leur essence, sa source, et la proposition de la carte.
.itin_bloc_essences <- function(res, i18n, noms = NULL, ns = identity) {
  if (!identical(res$statut, "ok") || is.null(res$essences)) return(NULL)
  e <- res$essences
  esp <- .itin_essences_noms()
  nom <- function(code) {
    v <- unname(esp[code])
    ifelse(is.na(v), paste(i18n$t("itin_d_essence_mot"), code), v)
  }
  pct <- function(x) if (is.na(x)) "" else sprintf(" (%.0f %%)", 100 * x)
  bouton <- function(entree, id, texte) {
    htmltools::tags$button(
      type = "button", class = "btn btn-outline-primary btn-sm py-0 ms-2",
      onclick = sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})",
                        ns(entree), jsonlite::toJSON(id, auto_unbox = TRUE)),
      texte)
  }
  ugf <- .itin_nommer(data.frame(ugf = e$unit_id), noms)$ugf
  lignes <- lapply(seq_len(nrow(e)), function(i) {
    codes <- e$carte_codes[[i]]
    retenu <- e$carte_retenu[i]
    conf <- e$a_confirmer[i]
    # Rien a proposer quand l'essence confirmee est deja l'une de la classe.
    a_proposer <- conf || is.na(e$essence[i]) ||
      !(e$source[i] %in% c("choix", "carte", "bdforet") && e$essence[i] %in% codes)
    if (!conf && !e$carte_groupe[i] && identical(codes, e$essence[i])) a_proposer <- FALSE
    carte <- if (!is.na(e$carte_label[i])) {
      htmltools::tagList(
        sprintf("%s%s", .itin_classe_libelle(e$carte_label[i], i18n), pct(e$carte_part[i])),
        if (a_proposer) htmltools::tagList(
          " \u2014 ", htmltools::tags$em(i18n$t("itin_ess_proposee")),
          if (!is.na(retenu)) {
            bouton("ess_accepter", e$unit_id[i],
                   sprintf(i18n$t("itin_ess_accepter"), nom(retenu)))
          },
          if (length(codes) > 1L) {
            bouton("ess_trancher", e$unit_id[i], i18n$t("itin_ess_trancher"))
          }))
    }
    essence <- if (is.na(e$essence[i])) {
      i18n$t("itin_manque_essence")
    } else if (conf) {
      htmltools::tagList(
        sprintf(i18n$t("itin_ess_retenu"),
                .itin_classe_libelle(e$bd_libelle[i], i18n), pct(e$part[i]),
                nom(e$essence[i])),
        bouton("ess_confirmer", e$unit_id[i], i18n$t("itin_ess_confirmer")),
        if (length(e$membres[[i]]) > 1L) {
          bouton("ess_trancher_bd", e$unit_id[i], i18n$t("itin_ess_trancher"))
        })
    } else paste0(nom(e$essence[i]), pct(e$part[i]))
    htmltools::tags$tr(
      class = if (is.na(e$essence[i]) || conf) "itin-manque",
      htmltools::tags$td(ugf[i]),
      htmltools::tags$td(essence),
      htmltools::tags$td(if (conf) i18n$t("itin_src_a_confirmer")
                         else if (!is.na(e$source[i])) i18n$t(paste0("itin_src_", e$source[i]))),
      htmltools::tags$td(carte))
  })
  htmltools::div(
    class = "itin-defile",
    htmltools::tags$table(
      class = "table table-sm table-striped align-middle",
      htmltools::tags$thead(htmltools::tags$tr(lapply(
        c("itin_col_ugf", "itin_col_essence", "itin_col_source", "itin_col_carte"),
        function(k) htmltools::tags$th(i18n$t(k))))),
      htmltools::tags$tbody(lignes)))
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
    .itin_bandeau_donnees(res$donnees, i18n),
    .itin_bandeau_essences(res$essences, i18n)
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
  cls <- c(admissible = "", exclu = "text-muted", manquant = "itin-manque")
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
                     .itin_bloc_admissibles(res, i18n, noms),
                     .itin_bloc_essences(res, i18n, noms))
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
    version <- shiny::reactiveVal(0L)
    arbitrage <- shiny::reactiveVal(NULL)
    resultat <- shiny::reactive({
      version()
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
    output$essences <- shiny::renderUI(
      .itin_bloc_essences(resultat(), i18n_r(), noms(), session$ns))

    # Listes de saisie : remplies a l'ouverture d'un projet, pas a chaque choix.
    saisie <- shiny::reactive({
      u <- .itin_unites(app_state$current_project)$unites
      if (is.null(u)) return(NULL)
      libelles <- .itin_nommer(data.frame(ugf = u$unit_id), noms())$ugf
      stats::setNames(u$unit_id, libelles)
    })
    liste_essences <- function(codes = NULL) {
      esp <- .itin_essences_noms()
      if (!is.null(codes)) esp <- esp[intersect(codes, names(esp))]
      c(stats::setNames("", ""), stats::setNames(names(esp), unname(esp))[order(esp)])
    }
    remplir <- function(ugf = character()) {
      shiny::updateSelectizeInput(session, "ess_ugf", choices = saisie(), selected = ugf)
    }
    # Liste reduite a la classe tant qu'un « Trancher » est en cours, sinon complete.
    choix_essences <- shiny::reactive(liste_essences(arbitrage()$codes))
    shiny::observeEvent(choix_essences(), {
      shiny::updateSelectizeInput(session, "ess_code", choices = choix_essences(),
                                  selected = "")
    })
    shiny::observeEvent(saisie(), {
      arbitrage(NULL)
      remplir()
    })
    shiny::observeEvent(input$ess_ugf, {
      a <- arbitrage()
      if (!is.null(a) && !identical(input$ess_ugf, a$ugf)) arbitrage(NULL)
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    ecrire <- function(ids, espar, origine = "choix") {
      if (deny_if_readonly(app_state, i18n_r())) return(invisible())
      if (.itin_essences_ecrire(app_state$current_project$path, ids, espar, origine)) {
        version(version() + 1L)
      } else {
        shiny::showNotification(i18n_r()$t("itin_ess_echec"), type = "error")
      }
    }
    shiny::observeEvent(input$ess_appliquer, {
      ids <- input$ess_ugf
      code <- input$ess_code %||% ""
      if (!length(ids) || !nzchar(code)) {
        shiny::showNotification(i18n_r()$t("itin_ess_rien"), type = "warning")
        return()
      }
      # « Trancher » une classe = la source (carte ou BD Foret) confirmee.
      a <- arbitrage()
      origine <- if (!is.null(a) && identical(ids, a$ugf) && code %in% a$codes) {
        a$origine
      } else "choix"
      ecrire(ids, code, origine)
      arbitrage(NULL)
    })
    shiny::observeEvent(input$ess_retirer, {
      if (!length(input$ess_ugf)) {
        shiny::showNotification(i18n_r()$t("itin_ess_rien"), type = "warning")
        return()
      }
      ecrire(input$ess_ugf, NULL)
    })
    ligne <- function(id) {
      e <- resultat()$essences
      e[e$unit_id %in% id, , drop = FALSE]
    }
    shiny::observeEvent(input$ess_accepter, {
      l <- ligne(input$ess_accepter)
      if (nrow(l) == 1L && !is.na(l$carte_retenu)) {
        ecrire(l$unit_id, l$carte_retenu, "carte")
      }
    })
    shiny::observeEvent(input$ess_confirmer, {
      l <- ligne(input$ess_confirmer)
      if (nrow(l) == 1L && l$a_confirmer) ecrire(l$unit_id, l$essence, "bdforet")
    })
    trancher <- function(id, colonne, origine) {
      l <- ligne(id)
      if (nrow(l) != 1L) return()
      arbitrage(list(ugf = l$unit_id, codes = l[[colonne]][[1]], origine = origine))
      remplir(l$unit_id)
    }
    shiny::observeEvent(input$ess_trancher,
                        trancher(input$ess_trancher, "carte_codes", "carte"))
    shiny::observeEvent(input$ess_trancher_bd,
                        trancher(input$ess_trancher_bd, "membres", "bdforet"))
    # Tout accepter : les UGF sans essence, hors classes de groupe.
    shiny::observeEvent(input$ess_tout, {
      e <- resultat()$essences
      if (is.null(e)) return()
      e <- e[is.na(e$essence) & !e$carte_groupe & !is.na(e$carte_retenu), , drop = FALSE]
      if (!nrow(e)) {
        shiny::showNotification(i18n_r()$t("itin_ess_rien_tout"), type = "message")
        return()
      }
      for (code in unique(e$carte_retenu)) {
        ecrire(e$unit_id[e$carte_retenu == code], code, "carte")
      }
    })
  })
}
