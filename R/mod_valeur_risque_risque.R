# Vue "Risque" de l'onglet Valeur & risque (spec 076, lot 3, mission 257).
# Aucune logique metier : on affiche ce que rendent nemeton::risque_valeur() et
# nemeton::temps_rotation_capital() ; rien n'est recalcule. Un champ NA s'affiche
# "non disponible" avec sa raison traduite, jamais 0.

.vr_ri_alea_ordre <- c("incendie", "tempete", "secheresse_sanitaire", "abroutissement")

# Traduction d'une cle `vr_ri_<prefixe>_<x>` ; repli lisible si la cle n'existe pas.
.vr_ri_trad <- function(prefixe, x, i18n) {
  x <- as.character(x)[1]
  cle <- paste0("vr_ri_", prefixe, "_", x)
  if (!is.na(x) && !is.null(TRANSLATIONS[[cle]])) return(i18n$t(cle))
  sprintf(i18n$t("vr_ri_raison_inconnue"), if (is.na(x)) "NA" else x)
}

.vr_ri_raisons <- function(r, i18n) {
  rs <- unique(as.character(unlist(r)))
  rs <- rs[!is.na(rs) & nzchar(rs)]
  vapply(rs, function(x) .vr_ri_trad("r", x, i18n), "", USE.NAMES = FALSE)
}

# Pourcentage ; NA = "non disponible".
.vr_ri_pct <- function(x, i18n) {
  if (.vr_na(x)) return(i18n$t("vr_ri_non_dispo"))
  .vr_pct(x, i18n)
}

# Montant ; NA = "non disponible".
.vr_ri_eur <- function(x, i18n) {
  if (.vr_na(x)) return(i18n$t("vr_ri_non_dispo"))
  .vr_eur(x, i18n)
}

# Matrice (UGF x alea) quel que soit le retour du coeur : un vecteur nomme pour une
# seule UGF, une matrice sinon.
.vr_ri_matrice <- function(x, ids) {
  if (is.null(x)) return(NULL)
  m <- if (is.matrix(x)) x else matrix(as.numeric(x), nrow = 1L, dimnames = list(NULL, names(x)))
  if (nrow(m) == length(ids)) rownames(m) <- ids
  m
}

.vr_ri_cell <- function(m, id, alea) {
  if (is.null(m) || !alea %in% colnames(m) || !id %in% rownames(m)) return(NA_real_)
  as.numeric(m[id, alea])
}

.vr_ri_alea_lib <- function(a, i18n) .vr_ri_trad("al", a, i18n)

# Un temps (liste bas / central / haut + raison) : "non disponible (raison)" si aucune valeur.
.vr_ri_temps <- function(t, i18n) {
  v <- c(t$bas, t$central, t$haut)
  if (is.null(t) || length(v) != 3L || all(is.na(v))) {
    rs <- if (!.vr_na(t$raison)) .vr_ri_trad("r", t$raison, i18n) else NULL
    txt <- if (is.null(rs)) i18n$t("vr_ri_non_dispo") else sprintf(i18n$t("vr_ri_non_dispo_raison"), rs)
    return(list(txt, txt, txt))
  }
  lapply(v, function(x) if (is.na(x) || !is.finite(x)) i18n$t("vr_ri_non_dispo") else .vr_num(x, i18n, 1))
}

.vr_ri_t_perte <- function(r, ids, i18n) {
  ph <- .vr_ri_matrice(r$perte_si_sinistre, ids)
  pf <- .vr_ri_matrice(r$perte_si_sinistre_foret, ids)
  portee <- r$portee
  lignes <- list()
  for (id in ids) for (a in .vr_ri_alea_ordre) {
    po <- if (!is.null(portee) && a %in% names(portee)) .vr_ri_trad("portee", portee[[a]], i18n) else i18n$t("vr_ri_non_dispo")
    lignes[[length(lignes) + 1L]] <- list(id, .vr_ri_alea_lib(a, i18n), po,
      .vr_ri_eur(.vr_ri_cell(ph, id, a), i18n), .vr_ri_eur(.vr_ri_cell(pf, id, a), i18n))
  }
  .vr_table(c(i18n$t("vr_ri_col_ugf"), i18n$t("vr_ri_col_alea"), i18n$t("vr_ri_col_portee"),
              i18n$t("vr_ri_col_perte_ha"), i18n$t("vr_ri_col_perte_foret")), lignes)
}

.vr_ri_t_ell <- function(r, ids, i18n) {
  m <- lapply(c("bas", "central", "haut"), function(b) .vr_ri_matrice(r$ell[[b]], ids))
  lignes <- list()
  for (id in ids) for (a in .vr_ri_alea_ordre) {
    lignes[[length(lignes) + 1L]] <- c(list(id, .vr_ri_alea_lib(a, i18n)),
      lapply(m, function(mm) .vr_ri_pct(.vr_ri_cell(mm, id, a), i18n)))
  }
  .vr_table(c(i18n$t("vr_ri_col_ugf"), i18n$t("vr_ri_col_alea"), i18n$t("vr_ri_col_bas"),
              i18n$t("vr_ri_col_central"), i18n$t("vr_ri_col_haut")), lignes)
}

.vr_ri_calage <- function(r, i18n, ifn_erreur = NULL, ifn_version = NULL, ifn_perime = NULL) {
  cal <- r$calage
  src <- as.character(cal$source %||% NA)[1]
  err <- if (!is.null(ifn_erreur)) htmltools::tags$div(class = "text-danger small",
    sprintf(i18n$t(if (is.na(src)) "vr_ri_ifn_echec" else "vr_ri_ifn_echec_conserve"),
            ifn_erreur$message %||% ""))
  if (is.na(src)) {
    perime <- if (!is.null(ifn_perime)) htmltools::tags$div(class = "text-warning small",
      sprintf(i18n$t("vr_ri_ifn_perime"), ifn_perime, .vr_nemeton_version()))
    return(htmltools::tagList(err, perime, if (is.null(err) && is.null(perime))
      htmltools::tags$div(class = "text-muted small", i18n$t("vr_ri_calage_non"))))
  }
  en_cache <- if (!is.null(ifn_version)) htmltools::tags$div(class = "text-muted small",
    sprintf(i18n$t("vr_ri_ifn_cache"), ifn_version))
  htmltools::tagList(err, en_cache, .vr_ri_calage_niveaux(cal, i18n))
}

.vr_ri_calage_niveaux <- function(cal, i18n) {
  niv <- function(x) {
    x <- unique(stats::na.omit(as.character(unlist(x))))
    if (length(x)) paste(x, collapse = ", ") else i18n$t("vr_ri_niveau_inconnu")
  }
  htmltools::tags$div(class = "text-muted small",
    sprintf(i18n$t("vr_ri_calage"), niv(cal$niveau), niv(cal$niveau_fond)))
}

.vr_ri_decision <- function(r, ids, i18n, signal = NULL) {
  d <- r$decision
  lib <- function(x) if (.vr_na(x)) i18n$t("vr_ri_non_dispo") else {
    k <- paste0("p4_decision_", x)
    if (!is.null(TRANSLATIONS[[k]])) i18n$t(k) else sprintf(i18n$t("vr_ri_decision_non_traduite"), as.character(x))
  }
  raisons_nd <- .vr_ri_raisons(setdiff(as.character(unlist(r$indicatif_raisons)),
                                       c("lambda_provisoire", "ifn_mortalite_absente")), i18n)
  mode <- as.character(d$mode_delta %||% NA)[1]
  blocs <- lapply(seq_along(ids), function(i) {
    inc <- d$decision_incertaine[i]
    nd <- .vr_na(inc) || .vr_na(d$affichee[i])
    ec <- d$ecart
    ecart <- if (!is.null(ec)) paste(vapply(c("bas", "central", "haut"), function(b)
      .vr_ri_pct(as.numeric(ec[[b]])[i], i18n), ""), collapse = " / ")
    htmltools::tags$div(class = "mb-2",
      htmltools::tags$strong(sprintf(i18n$t("vr_ri_rot_ugf"), ids[i])), " \u2014 ",
      if (!is.null(signal) && !isFALSE(unname(signal[ids[i]]))) {
        htmltools::tags$span(class = "text-muted", i18n$t("vr_ri_decision_signal"))
      } else if (nd) {
        htmltools::tags$span(sprintf(i18n$t("vr_ri_decision_nd"),
          if (length(raisons_nd)) paste0(" (", paste(raisons_nd, collapse = " ; "), ")") else ""))
      } else htmltools::tagList(
        sprintf(i18n$t("vr_ri_decision_affichee"), lib(d$affichee[i])),
        htmltools::tags$div(class = "small",
          sprintf(i18n$t("vr_ri_decision_fourchette"), lib(d$bas[i]), lib(d$central[i]), lib(d$haut[i]))),
        htmltools::tags$div(class = if (isTRUE(inc)) "small text-warning" else "small text-muted",
          i18n$t(if (isTRUE(inc)) "vr_ri_decision_incertaine" else "vr_ri_decision_stable"))),
      if (!is.null(ecart)) htmltools::tags$div(class = "small text-muted",
        sprintf(i18n$t("vr_ri_decision_ecart"), ecart)))
  })
  htmltools::tagList(
    htmltools::tags$div(class = "text-muted small", .vr_ri_trad("mode", mode, i18n)), blocs)
}

.vr_ri_comptes <- function(bilan, i18n) {
  ca <- bilan$comptes_actifs
  if (is.null(ca)) return(NULL)
  src <- as.character(ca$pertes_naturelles_source %||% NA)[1]
  src_txt <- switch(if (is.na(src)) "aucune" else src, observe = i18n$t("vr_ri_src_observe"),
                    estime_ifn = i18n$t("vr_ri_src_estime_ifn"), aucune = i18n$t("vr_ri_src_aucune"),
                    sprintf(i18n$t("vr_ri_src_code_inconnu"), src))
  m3 <- function(x) if (.vr_na(x)) NULL else
    htmltools::tags$div(class = "text-muted small", sprintf(i18n$t("vr_ri_pertes_m3"), .vr_num(x, i18n, 0)))
  nd <- .vr_na(ca$pertes_catastrophiques) || .vr_na(ca$pertes_naturelles)
  htmltools::tagList(
    .vr_ligne(i18n$t("vr_ri_pertes_cata"), .vr_ri_eur(ca$pertes_catastrophiques, i18n)),
    m3(ca$pertes_catastrophiques_m3),
    .vr_ligne(i18n$t("vr_ri_pertes_nat"), .vr_ri_eur(ca$pertes_naturelles, i18n)),
    m3(ca$pertes_naturelles_m3),
    htmltools::tags$div(class = "text-muted small", sprintf(i18n$t("vr_ri_pertes_source"), src_txt)),
    if (nd) htmltools::tags$div(class = "text-muted small", i18n$t("vr_ri_pertes_nd")),
    htmltools::tags$div(class = "text-muted small", i18n$t("vr_ri_limite_d99")))
}

.vr_ri_rotation_ugf <- function(id, rot, i18n, ifn_erreur = NULL) {
  if (is.null(rot)) return(NULL)
  p4 <- "mortalite_ignoree_mode_p4" %in% as.character(unlist(rot$indicatif_raisons))
  ligne <- function(lib, t) c(list(lib), .vr_ri_temps(t, i18n))
  ent <- c(i18n$t("vr_ri_col_mesure"), i18n$t("vr_ri_col_bas"), i18n$t("vr_ri_col_central"), i18n$t("vr_ri_col_haut"))
  htmltools::tagList(
    htmltools::tags$h6(sprintf(i18n$t("vr_ri_rot_ugf"), id)),
    htmltools::tags$div(class = "small fw-bold", i18n$t("vr_ri_vol")),
    .vr_table(ent, list(ligne(i18n$t("vr_ri_vol_brut"), rot$vol$brut),
                        ligne(i18n$t("vr_ri_vol_net_fond"), rot$vol$net_fond),
                        ligne(i18n$t("vr_ri_vol_net_risque"), rot$vol$net_risque))),
    htmltools::tags$div(class = "small fw-bold", i18n$t("vr_ri_val")),
    .vr_table(ent, list(ligne(i18n$t("vr_ri_val_reference"), rot$val$reference),
                        ligne(i18n$t("vr_ri_val_mesure"), rot$val$mesure),
                        ligne(i18n$t("vr_ri_val_net"), rot$val$net))),
    htmltools::tags$div(class = "text-muted small",
      sprintf(i18n$t("vr_ri_rot_statut"), paste0(.vr_ri_trad("statut", rot$statut %||% NA, i18n),
        if (length(rs <- .vr_ri_raisons(if (is.null(ifn_erreur)) rot$indicatif_raisons else
          setdiff(as.character(unlist(rot$indicatif_raisons)), "ifn_mortalite_absente"), i18n))) paste0(" \u2014 ", paste(rs, collapse = " ; "))))),
    if (!is.na(rot$m_fond %||% NA)) htmltools::tags$div(class = "text-muted small",
      sprintf(i18n$t("vr_ri_rot_mfond"), .vr_pct(rot$m_fond, i18n),
              paste(unique(stats::na.omit(as.character(unlist(rot$niveau)))), collapse = ", "))),
    if (p4) htmltools::tags$div(class = "text-muted small", i18n$t("vr_ri_rot_p4_val")))
}

#' Vue "Risque" : rend `risque_valeur()` et `temps_rotation_capital()` tels quels
#' @param sr Result of `service_risque_valeur()`.
#' @param bilan Result of `service_valeur_risque()` (comptes d'actifs), or `NULL`.
#' @param i18n Translator.
#' @noRd
.vr_ri_ui <- function(sr, bilan, i18n) {
  if (is.null(sr)) return(NULL)
  r <- sr$risque
  ids <- as.character(sr$ugf$id_ugf)
  st <- as.character(r$statut %||% NA)[1]
  sans_cal <- is.na(as.character(r$calage$source %||% NA)[1])
  err_ifn <- if (sans_cal) sr$ifn_erreur else NULL
  raisons <- .vr_ri_raisons(if (is.null(err_ifn)) r$indicatif_raisons else
    c(setdiff(as.character(unlist(r$indicatif_raisons)), "ifn_mortalite_absente"), "ifn_lecture_echec"), i18n)
  statut <- paste0(sprintf(i18n$t("vr_ri_statut"), .vr_ri_trad("statut", st, i18n)),
                   if (length(raisons)) paste0(" ", paste(raisons, collapse = " ; ")))
  p4 <- identical(as.character(r$decision$mode_delta[1] %||% NA), "p4")
  rots <- sr$rotation
  rot_aleas <- unique(unlist(lapply(rots, function(x) x$aleas_rotation)))
  rot_av <- unique(unlist(lapply(rots, function(x) as.character(unlist(x$indicatif_raisons)))))
  prix_cl <- "prix_classe_non_applique" %in% c(rot_av, as.character(unlist(r$indicatif_raisons)))
  rot_html <- lapply(names(rots), function(id) .vr_ri_rotation_ugf(id, rots[[id]], i18n, err_ifn))
  htmltools::tagList(
    htmltools::tags$h5(i18n$t("vr_ri_titre")),
    htmltools::tags$div(class = "fw-bold", i18n$t("vr_ri_indep")),
    if (isTRUE(r$parametres_provisoires)) htmltools::tags$div(class = "text-warning", i18n$t("vr_ri_indicatif")),
    htmltools::tags$div(class = "text-muted", statut),
    htmltools::tags$h6(i18n$t("vr_ri_t_perte")), .vr_ri_t_perte(r, ids, i18n),
    htmltools::tags$h6(i18n$t("vr_ri_t_ell")), .vr_ri_t_ell(r, ids, i18n), .vr_ri_calage(r, i18n, sr$ifn_erreur, sr$ifn_version, sr$ifn_perime),
    if (p4 && !is.na(as.character(r$calage$source %||% NA)[1])) {
      htmltools::tags$div(class = "text-muted small", i18n$t("vr_ri_p4_deux_jeux"))
    },
    .vr_ri_sommier(r$calage_sommier, i18n),
    htmltools::tags$h6(i18n$t("vr_ri_t_decision")), .vr_ri_decision(r, ids, i18n, sr$signal_seulement),
    htmltools::tags$h6(i18n$t("vr_ri_t_comptes")), .vr_ri_comptes(bilan, i18n),
    htmltools::tags$h6(i18n$t("vr_ri_t_rotation"),
      if (length(sr$source_accroissement)) info_popover(sprintf(i18n$t("vr_ri_rot_source_acc"),
        paste(sr$source_accroissement, collapse = " ; ")))),
    htmltools::tags$div(class = "fw-bold small", i18n$t("vr_ri_indep")),
    rot_html,
    .vr_ri_blocs(sr$blocs, i18n, err_ifn),
    if (length(sr$rotation_echecs)) htmltools::tags$div(class = "text-warning small",
      sprintf(i18n$t("vr_ri_err_rotation"),
        paste0(sr$rotation_echecs, " (", sr$rotation_messages[sr$rotation_echecs], ")", collapse = ", "))),
    if (length(rot_aleas)) htmltools::tags$div(class = "text-muted small",
      sprintf(i18n$t("vr_ri_rot_aleas"), paste(vapply(rot_aleas, .vr_ri_alea_lib, "", i18n = i18n), collapse = ", "))),
    htmltools::tags$div(class = "text-muted small", i18n$t(if (p4) "vr_ri_rot_p4_aleas" else "vr_ri_rot_abroutissement")),
    if (prix_cl) htmltools::tags$div(class = "text-muted small", i18n$t("vr_ri_rot_prix_classe")),
    .vr_liste_avertissements(Filter(function(a) any(grepl("^nemeton_vr_", a$classes %||% character(0))),
                                    sr$avertissements), i18n))
}

# Calage sur le sommier : statuts traduits et valeurs principales (rendu, non injecte).
.vr_ri_sommier <- function(cs, i18n) {
  st <- as.character(unlist(cs$statut))
  if (is.null(cs) || !length(st) || identical(st, "absent")) return(NULL)
  htmltools::tagList(
    htmltools::tags$div(class = "text-muted small", i18n$t("vr_ri_sommier")),
    htmltools::tags$div(class = "text-muted small",
      sprintf(i18n$t("vr_ri_cs_statut"), paste(.vr_ri_raisons(st, i18n), collapse = " ; "))),
    if (!.vr_na(cs$n_evenements) && cs$n_evenements > 0) htmltools::tags$div(class = "text-muted small",
      sprintf(i18n$t("vr_ri_cs_valeurs"), .vr_ri_pct(cs$d_obs, i18n), .vr_ri_pct(cs$lambda_obs, i18n),
              as.character(cs$n_evenements))))
}

# Message d'erreur traduit de la vue Risque.
.vr_ri_erreur_cle <- function(e) {
  if (inherits(e, "vr_coeur_absent")) "vr_ri_err_coeur"
  else if (inherits(e, "vr_risque_sans_ugf")) "vr_ri_err_sans_ugf"
  else "vr_ri_err_autre"
}

# Taux saisi du proprietaire : NULL si absent ou invalide (meme regle que le bilan).
.vr_taux_saisi <- function(x) {
  if (is.null(x) || length(x) != 1L || is.na(x)) NULL else x
}

#' "NFI loaded on ..." line next to the load button (nothing without cache)
#' @param projet Project list or `NULL`.
#' @param ifn_version Reactive counter (dependency only).
#' @param i18n i18n object.
#' @noRd
.vr_ifn_etat_ui <- function(projet, ifn_version, i18n) {
  if (is.null(projet)) return(NULL)
  lib <- .vr_ifn_libelle(.vr_ifn_tables(projet), i18n)
  if (is.null(lib)) return(NULL)
  htmltools::tags$div(class = "text-muted small mt-1", id = "vr_ifn_etat", lib)
}

# Libelle d'un bloc dans la langue de l'ecran (le `bloc` du coeur porte les cles de type et
# la langue du coeur) : essence, puis type de gestion, classe CarHab dite, ou type inconnu.
.vr_ri_bloc_lib <- function(essence, type, type_source, i18n) {
  ess <- if (is.na(essence)) i18n$t("vr_ri_bloc_essence_inconnue") else p4_essence_nom(i18n, essence)
  typ <- switch(type_source,
    type = i18n$t(paste0("ug_gestion_", type)),
    carhab = sprintf(i18n$t("vr_ri_bloc_type_carhab"), type),
    i18n$t("vr_ri_bloc_type_inconnu"))
  paste0(ess, " \u2014 ", typ)
}

#' Tableau des temps de rotation par bloc d'UGF (rendu de `service_rotation_blocs()`)
#' @noRd
.vr_ri_blocs <- function(b, i18n, ifn_erreur = NULL) {
  if (is.null(b)) return(NULL)
  note <- function(cle, classe = "text-muted small") htmltools::tags$div(class = classe, i18n$t(cle))
  titre <- htmltools::tags$h6(i18n$t("vr_ri_t_blocs"))
  if (!identical(b$etat, "ok")) {
    return(htmltools::tagList(titre,
      note(if (identical(b$etat, "coeur_absent")) "vr_ri_blocs_coeur" else "vr_ri_blocs_erreur",
           "text-warning small")))
  }
  mesures <- c(vol_brut = "vol", vol_net_fond = "vol", vol_net_risque = "vol",
               val_reference = "val", val_mesure = "val", val_net = "val")
  lignes <- list()
  for (k in seq_len(nrow(b$blocs))) {
    bl <- b$blocs[k, ]
    lib <- .vr_ri_bloc_lib(bl$essence, bl$type, bl$type_source, i18n)
    for (i in which(b$rotation$cle_bloc == bl$cle_bloc)) {
      x <- b$rotation[i, ]
      mes <- paste0(i18n$t(paste0("vr_ri_", mesures[[x$temps]])), " : ",
                    i18n$t(paste0("vr_ri_", x$temps)))
      raisons <- trimws(unlist(strsplit(as.character(x$raison %||% NA), ";")))
      if (!is.null(ifn_erreur)) raisons <- setdiff(raisons, "ifn_mortalite_absente")
      raisons <- .vr_ri_raisons(raisons, i18n)
      temps <- .vr_ri_temps(list(bas = x$bas, central = x$central, haut = x$haut), i18n)
      lignes[[length(lignes) + 1L]] <- c(list(lib,
        sprintf("%d / %d", as.integer(x$n_comptees), as.integer(x$n_ugf)),
        sprintf("%s / %s ha", .vr_num(x$surface_couverte_ha, i18n, 1), .vr_num(x$surface_ha, i18n, 1)),
        mes), temps,
        list(paste0(.vr_ri_trad("statut", x$statut, i18n),
                    if (length(raisons)) paste0(" \u2014 ", paste(raisons, collapse = " ; ")))))
    }
  }
  ent <- vapply(c("vr_ri_col_bloc", "vr_ri_col_ugf_comptees", "vr_ri_col_surface", "vr_ri_col_mesure",
                  "vr_ri_col_bas", "vr_ri_col_central", "vr_ri_col_haut", "vr_ri_col_statut"),
                i18n$t, "", USE.NAMES = FALSE)
  htmltools::tagList(titre,
    htmltools::tags$div(class = "table-responsive", .vr_table(ent, lignes)),
    note("vr_ri_blocs_limite"),
    if (!isTRUE(b$carhab_cache) && "inconnu" %in% b$blocs$type_source) note("vr_ri_blocs_carhab_absent"),
    if (isTRUE(b$carhab_sans_physio) && "inconnu" %in% b$blocs$type_source) note("vr_ri_blocs_carhab_sans_physio"))
}
