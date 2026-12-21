# Vue "Scenarios" de l'onglet Valeur & risque (spec 076, lot 4, mission 263).
# Aucune logique metier : on affiche ce que rendent nemeton::coefficient_climatique(),
# test_de_crise(), simulation_rotation(), tableau_regret() et bilan_elargi(). Un champ NA
# s'affiche "non disponible" avec sa raison traduite, jamais 0 ; la perte physique et
# l'effet des cours restent SEPARES, jamais additionnes.

.vr_sc_t <- function(cle, i18n) i18n$t(paste0("vr_sc_", cle))

# Traduction d'une cle `vr_sc_<prefixe>_<x>` ; repli lisible si la cle n'existe pas.
.vr_sc_trad <- function(prefixe, x, i18n) {
  x <- as.character(x)[1]
  cle <- paste0("vr_sc_", prefixe, "_", x)
  if (!is.na(x) && !is.null(TRANSLATIONS[[cle]])) return(i18n$t(cle))
  # raisons du lot 3 que reprend la simulation : meme traducteur que la vue Risque
  if (identical(prefixe, "r") || identical(prefixe, "st")) {
    c3 <- paste0("vr_ri_", if (identical(prefixe, "r")) "r" else "statut", "_", x)
    if (!is.na(x) && !is.null(TRANSLATIONS[[c3]])) return(i18n$t(c3))
  }
  sprintf(i18n$t("vr_sc_raison_inconnue"), if (is.na(x)) "NA" else x)
}

# Raison du coeur : cle simple, ou motif `entree_manquante:<classe>:<entree>` (gabarit traduit).
.vr_sc_raison <- function(x, i18n) {
  x <- as.character(x)[1]
  if (!is.na(x) && grepl("^entree_manquante:", x)) {
    p <- strsplit(x, ":", fixed = TRUE)[[1]]
    if (length(p) == 3L) return(sprintf(i18n$t("vr_sc_r_entree_manquante"), p[2], p[3]))
  }
  .vr_sc_trad("r", x, i18n)
}

.vr_sc_raisons <- function(r, i18n) {
  rs <- unique(as.character(unlist(r)))
  rs <- rs[!is.na(rs) & nzchar(rs)]
  vapply(rs, .vr_sc_raison, "", i18n = i18n, USE.NAMES = FALSE)
}

.vr_sc_fmt_int <- function(x) formatC(as.integer(x), format = "d", big.mark = "\u00a0")

.vr_sc_nd <- function(i18n, raison = NULL) {
  if (is.null(raison) || !length(raison)) i18n$t("vr_sc_non_dispo")
  else sprintf(i18n$t("vr_sc_non_dispo_raison"), paste(raison, collapse = " ; "))
}

# Nombre / montant / pourcentage ; NA ou non fini = "non disponible", jamais 0.
.vr_sc_n <- function(x, i18n, digits = 1) {
  if (.vr_na(x) || !is.finite(suppressWarnings(as.numeric(x)))) return(i18n$t("vr_sc_non_dispo"))
  .vr_num(as.numeric(x), i18n, digits)
}
.vr_sc_e <- function(x, i18n) {
  if (.vr_na(x) || !is.finite(suppressWarnings(as.numeric(x)))) return(i18n$t("vr_sc_non_dispo"))
  .vr_eur(as.numeric(x), i18n)
}
.vr_sc_p <- function(x, i18n) {
  if (.vr_na(x) || !is.finite(suppressWarnings(as.numeric(x)))) return(i18n$t("vr_sc_non_dispo"))
  .vr_pct(as.numeric(x), i18n)
}
# Duree : "> 100" tel que rendu par le coeur quand elle touche la censure.
.vr_sc_duree <- function(x, libelle, i18n) {
  if (!.vr_na(libelle) && nzchar(libelle)) return(libelle)
  if (!.vr_na(x) && is.infinite(x)) return("> 100")
  .vr_sc_n(x, i18n, 1)
}

.vr_sc_statut <- function(r, i18n) {
  st <- as.character(r$statut %||% NA)[1]
  rs <- .vr_sc_raisons(r$indicatif_raisons, i18n)
  htmltools::tagList(
    if (identical(st, "indicatif")) htmltools::tags$div(class = "text-warning small", .vr_sc_t("indicatif", i18n)),
    htmltools::tags$div(class = "text-muted small",
      paste0(sprintf(.vr_sc_t("statut", i18n), .vr_sc_trad("st", st, i18n)),
             if (length(rs)) paste0(" \u2014 ", paste(rs, collapse = " ; ")))))
}

.vr_sc_hypotheses <- function(r, i18n) {
  h <- unique(as.character(unlist(r$hypotheses)))
  if (!length(h)) return(NULL)
  htmltools::tags$ul(class = "text-muted small", lapply(h, htmltools::tags$li))
}

.vr_sc_decision <- function(x, i18n) {
  if (.vr_na(x)) return(i18n$t("vr_sc_non_dispo"))
  k <- paste0("p4_decision_", x)
  if (!is.null(TRANSLATIONS[[k]])) i18n$t(k) else sprintf(i18n$t("vr_sc_raison_inconnue"), as.character(x))
}

# --- 1. k_climat ----------------------------------------------------------------------------
.vr_sc_climat_ui <- function(cl, ids, i18n, signal = NULL) {
  if (is.null(cl)) return(NULL)
  lignes <- list()
  for (s in c("central", "tendance_observee", "climat_degrade")) {
    v <- cl[[s]]$valeurs
    for (i in seq_along(ids)) {
      at <- function(x) if (length(x) >= i) x[[i]] else NA
      lignes[[length(lignes) + 1L]] <- list(ids[i], .vr_sc_trad("sc", if (s == "central") "central" else s, i18n),
        .vr_sc_n(v$k_climat, i18n, 2), .vr_sc_e(at(v$delta_k), i18n), .vr_sc_p(at(v$ecart), i18n),
        if (!is.null(signal) && !isFALSE(unname(signal[ids[i]]))) i18n$t("vr_ri_decision_signal")
        else .vr_sc_decision(at(v$decision), i18n),
        .vr_sc_n(at(v$T_net), i18n, 1),
        paste(.vr_sc_n(at(v$k_capitaliser), i18n, 2), "/", .vr_sc_n(at(v$k_recolter), i18n, 2)))
    }
  }
  raisons <- lapply(cl, `[[`, "indicatif_raisons")
  htmltools::tagList(
    htmltools::tags$h6(.vr_sc_t("t_climat", i18n)),
    htmltools::tags$div(class = "text-muted small", .vr_sc_t("climat_expl", i18n)),
    .vr_table(c(.vr_sc_t("col_ugf", i18n), .vr_sc_t("col_scenario", i18n), .vr_sc_t("col_k", i18n),
                .vr_sc_t("col_delta_k", i18n), .vr_sc_t("col_ecart", i18n), .vr_sc_t("col_decision", i18n),
                .vr_sc_t("col_tnet", i18n), .vr_sc_t("col_kbascule", i18n)), lignes),
    htmltools::tags$div(class = "text-muted small", sprintf(.vr_sc_t("sc_tendance_aide", i18n),
      .vr_sc_n(cl$tendance_observee$valeurs$k_climat, i18n, 2))),
    htmltools::tags$div(class = "text-muted small", sprintf(.vr_sc_t("sc_degrade_aide", i18n),
      .vr_sc_n(cl$climat_degrade$valeurs$k_climat, i18n, 2))),
    {
      k1 <- cl$central$controle$k_egal_1_redonne_lot3
      if (isTRUE(k1)) htmltools::tags$div(class = "text-muted small", .vr_sc_t("k1_redonne", i18n))
      else if (isFALSE(k1)) htmltools::tags$div(class = "text-warning small", .vr_sc_t("k1_non_redonne", i18n))
    },
    .vr_sc_statut(list(statut = if (any(vapply(cl, function(z) identical(z$statut, "indicatif"), NA))) "indicatif" else "complet",
                       indicatif_raisons = raisons), i18n),
    .vr_sc_hypotheses(cl$central, i18n))
}

# --- 2. test de crise -----------------------------------------------------------------------
.vr_sc_crise_ugf <- function(id, z, i18n) {
  if (inherits(z, "error")) {
    return(htmltools::tags$div(class = "text-warning small",
      sprintf(i18n$t("vr_sc_err_autre"), paste0(id, " : ", conditionMessage(z)))))
  }
  v <- z$valeurs
  carb <- v$carbone
  sens <- v$sensibilite_duree_pi
  sens_l <- if (is.data.frame(sens) && nrow(sens)) lapply(seq_len(nrow(sens)), function(i)
    htmltools::tags$li(sprintf(.vr_sc_t("crise_sens_ligne", i18n), .vr_sc_n(sens[[1]][i], i18n, 0),
                               .vr_sc_e(sens[[ncol(sens)]][i], i18n))))
  htmltools::tagList(
    htmltools::tags$h6(sprintf(i18n$t("vr_ri_rot_ugf"), id)),
    htmltools::tags$div(class = "small", sprintf(.vr_sc_t("crise_alea", i18n),
      .vr_ri_alea_lib(as.character(v$alea %||% NA), i18n),
      .vr_sc_trad("portee", v$portee %||% NA, i18n), .vr_sc_p(v$d, i18n))),
    .vr_ligne(.vr_sc_t("crise_perte_phys", i18n), .vr_sc_e(v$perte_physique, i18n)),
    .vr_ligne(.vr_sc_t("crise_effet_cours", i18n), .vr_sc_e(v$effet_des_cours, i18n)),
    .vr_ligne(.vr_sc_t("crise_pi", i18n), .vr_sc_p(v$pi[1], i18n)),
    .vr_ligne(.vr_sc_t("crise_duree_pi", i18n), .vr_sc_n(v$duree_pi, i18n, 0)),
    .vr_ligne(.vr_sc_t("crise_manque", i18n), .vr_sc_e(v$manque_a_gagner_cours, i18n)),
    .vr_ligne(.vr_sc_t("crise_reconst", i18n), .vr_sc_n(v$T_reconstitution, i18n, 1)),
    if (length(sens_l)) htmltools::tagList(
      htmltools::tags$div(class = "small fw-bold", .vr_sc_t("crise_sens", i18n)),
      htmltools::tags$ul(class = "small", sens_l)),
    if (!is.null(carb)) htmltools::tagList(
      .vr_ligne(.vr_sc_t("crise_carbone", i18n), .vr_sc_n(carb$dC_tCO2_ha, i18n, 1)),
      .vr_ligne(.vr_sc_t("crise_carbone_eur", i18n), .vr_sc_e(carb$valeur_eur_ha, i18n))),
    .vr_sc_statut(z, i18n))
}

.vr_sc_crise_ui <- function(cr, i18n) {
  if (!length(cr)) return(NULL)
  htmltools::tagList(
    htmltools::tags$h6(.vr_sc_t("t_crise", i18n)),
    htmltools::tags$div(class = "fw-bold small", .vr_sc_t("crise_sep", i18n)),
    lapply(names(cr), function(id) .vr_sc_crise_ugf(id, cr[[id]], i18n)),
    .vr_sc_hypotheses(Filter(function(z) !inherits(z, "error"), cr)[[1]] %||% list(), i18n))
}

# --- 3. simulation : histogramme de la traine -------------------------------------------------
.vr_sc_repere <- function(lib, x, libelle, i18n) {
  sprintf(.vr_sc_t("sim_repere_ligne", i18n), lib, .vr_sc_duree(x, libelle, i18n))
}

# Histogramme par tranches de 5 ans ; dernier "70 ans et plus" ; jamais d'axe tronque.
.vr_sc_histogramme <- function(v, i18n) {
  h <- v$histogramme
  if (!is.data.frame(h) || !nrow(h)) return(NULL)
  lib <- as.character(h$libelle)
  lib[length(lib)] <- .vr_sc_t("sim_queue", i18n)
  larg <- 5
  x <- seq_len(nrow(h)) - 1L
  haut <- max(h$n, 1L)
  # position d'un repere sur l'axe des tranches (continu) ; censure (> 100) => bord droit, dit dans la ligne des reperes
  pos <- function(t) if (is.na(t)) NULL else if (!is.finite(t)) nrow(h) - 0.5 else min(t, larg * nrow(h)) / larg - 0.5
  reperes <- list(
    list(.vr_sc_t("sim_repere_sans", i18n), v$T_sans_sinistre, NULL, "#2E7D32"),
    list(.vr_sc_t("sim_repere_mediane", i18n), v$mediane, NULL, "#1565C0"),
    list(.vr_sc_t("sim_repere_prudence", i18n), v$T_prudence$valeur, v$T_prudence$libelle, "#C62828"))
  shapes <- list(); ann <- list()
  for (r in reperes) {
    p <- pos(r[[2]])
    if (!is.null(p)) shapes[[length(shapes) + 1L]] <- list(type = "line", x0 = p, x1 = p, y0 = 0, y1 = haut,
      line = list(color = r[[4]], width = 2, dash = "dash"))
  }
  p <- plotly::plot_ly(x = x, y = h$n, type = "bar", text = lib, hoverinfo = "text+y",
                       marker = list(color = "#8D6E63"), showlegend = FALSE)
  p <- plotly::layout(p, shapes = shapes,
    xaxis = list(title = .vr_sc_t("sim_axe_x", i18n), tickmode = "array", tickvals = x, ticktext = lib,
                 tickangle = -45, range = c(-0.5, nrow(h) - 0.5)),
    yaxis = list(title = .vr_sc_t("sim_axe_y", i18n), range = c(0, haut * 1.05)),
    margin = list(b = 90))
  plotly::config(p, displayModeBar = FALSE)
}

# Volume de la simulation (m3/ha, ans) : toujours rendu a cote de la valeur quand le coeur le calcule.
# Jamais 0 pour un champ absent ; la borne haute (part perdue en volume non mesuree) est dite.
.vr_sc_volume_ui <- function(vo, i18n, raisons_sim = NULL) {
  brut <- c(as.character(unlist(vo$raisons %||% vo$raison)), intersect(as.character(unlist(raisons_sim)), "gain_volume_nul"))
  borne <- identical(as.character(vo$borne %||% "")[1], "part_perdue_borne_haute") ||
    any(c("part_perdue_borne_haute", "part_perdue_volume_absente") %in% brut)
  raisons <- .vr_sc_raisons(setdiff(brut, c("part_perdue_borne_haute", "part_perdue_volume_absente")), i18n)
  htmltools::tagList(
    htmltools::tags$div(class = "small fw-bold", .vr_sc_t("sim_volume_t", i18n)),
    htmltools::tags$div(class = "small", sprintf(.vr_sc_t("sim_volume_perte", i18n),
      .vr_sc_n(vo$perte_annuelle_moyenne_m3_ha, i18n, 2), .vr_sc_p(vo$perte_annuelle_moyenne, i18n),
      .vr_sc_n(vo$capital_m3_ha, i18n, 0))),
    htmltools::tags$div(class = "small fw-bold", paste(
      .vr_sc_repere(.vr_sc_t("sim_repere_sans", i18n), vo$T_sans_sinistre, NULL, i18n), "|",
      .vr_sc_repere(.vr_sc_t("sim_repere_mediane", i18n), vo$mediane, NULL, i18n), "|",
      .vr_sc_repere(.vr_sc_t("sim_repere_prudence", i18n), vo$T_prudence$valeur, vo$T_prudence$libelle, i18n))),
    if (borne) htmltools::tags$div(class = "text-muted small", .vr_sc_t("sim_volume_borne", i18n)),
    if (length(raisons)) htmltools::tags$div(class = "text-muted small", paste(raisons, collapse = " ; ")))
}

.vr_sc_sim_corps <- function(v, statut, i18n, graine = NULL, n = NULL) {
  tab <- v$par_nombre_sinistres
  ws <- v$part_sans_sinistre_systemique
  lignes <- if (is.data.frame(tab)) lapply(seq_len(nrow(tab)), function(i) list(
    as.character(tab$libelle[i]), .vr_sc_p(tab$part[i], i18n), .vr_sc_duree(tab$mediane[i], NA, i18n)))
  vol_nd <- isTRUE(v$volume$volume_non_disponible)
  htmltools::tagList(
    htmltools::tags$div(class = "small", .vr_sc_t("sim_exp1", i18n)),
    htmltools::tags$div(class = "small", .vr_sc_t("sim_exp2", i18n)),
    htmltools::tags$div(class = "small", .vr_sc_t("sim_exp3", i18n)),
    htmltools::tags$div(class = "small fw-bold", paste(
      .vr_sc_repere(.vr_sc_t("sim_repere_sans", i18n), v$T_sans_sinistre, NULL, i18n), "|",
      .vr_sc_repere(.vr_sc_t("sim_repere_mediane", i18n), v$mediane, NULL, i18n), "|",
      .vr_sc_repere(.vr_sc_t("sim_repere_prudence", i18n), v$T_prudence$valeur, v$T_prudence$libelle, i18n))),
    if (!is.null(v$histogramme)) .vr_sc_histogramme(v, i18n),
    htmltools::tags$div(class = "text-muted small",
      sprintf(.vr_sc_t("sim_censure", i18n), .vr_sc_p(v$part_censuree, i18n))),
    if (is.data.frame(tab)) .vr_table(c(.vr_sc_t("col_nb_sin", i18n), .vr_sc_t("col_part", i18n),
                                         .vr_sc_t("col_rot_med", i18n)), lignes),
    if (!is.null(ws)) htmltools::tags$div(class = "text-muted small",
      sprintf(.vr_sc_t("sim_sans_syst", i18n), .vr_sc_p(ws$valeur, i18n), .vr_sc_p(ws$ic_bas, i18n), .vr_sc_p(ws$ic_haut, i18n))),
    if (is.list(v$valeur) && !is.null(v$valeur$perte_annuelle_moyenne_eur)) htmltools::tags$div(class = "small",
      sprintf(.vr_sc_t("sim_valeur", i18n), .vr_sc_e(v$valeur$perte_annuelle_moyenne_eur, i18n),
              .vr_sc_p(v$valeur$perte_annuelle_moyenne, i18n))),
    if (vol_nd) htmltools::tags$div(class = "text-muted small", paste0(.vr_sc_t("sim_volume_nd", i18n),
      " (", paste(.vr_sc_raisons(v$volume$raison %||% "volume_non_disponible", i18n), collapse = " ; "), ")")),
    if (is.list(v$volume) && !vol_nd) .vr_sc_volume_ui(v$volume, i18n, statut$indicatif_raisons),
    if ("mesure_sans_sinistres_non_simule" %in% as.character(unlist(statut$indicatif_raisons))) htmltools::tags$div(
      class = "text-muted small", paste(.vr_sc_t("sim_non_simule", i18n),
        sprintf(.vr_sc_t("sim_borne_fav", i18n), .vr_sc_n(v$T_sans_sinistre, i18n, 1)))))
}

.vr_sc_sim_ui <- function(sim, i18n) {
  if (is.null(sim)) return(htmltools::tags$div(class = "text-muted small", .vr_sc_t("sim_attente", i18n)))
  v <- sim$valeurs
  jeux <- v$fourchette
  ctl <- sim$controle
  graine <- sim$graine %||% ctl$graine
  htmltools::tagList(
    .vr_sc_scen_entete(sim, i18n),
    htmltools::tags$div(class = "text-muted small", sprintf(.vr_sc_t("sim_graine_aff", i18n),
      as.character(graine %||% NA), as.character(ctl$n_tirages %||% NA),
      .vr_sc_n(v$moyenne$erreur, i18n, 2))),
    .vr_sc_sim_corps(v, sim, i18n),
    if (is.list(jeux) && length(jeux)) htmltools::tagList(
      htmltools::tags$div(class = "small fw-bold", .vr_sc_t("sim_fourchette_t", i18n)),
      htmltools::tags$ul(class = "small", lapply(names(jeux), function(b) htmltools::tags$li(
        sprintf(.vr_sc_t("sim_jeu", i18n), .vr_sc_trad("sim_jeu", b, i18n),
                .vr_sc_duree(jeux[[b]]$mediane, NA, i18n),
                .vr_sc_duree(jeux[[b]]$T_prudence$valeur, jeux[[b]]$T_prudence$libelle, i18n)))))),
    .vr_sc_statut(sim, i18n),
    .vr_sc_hypotheses(sim, i18n))
}

# --- 3 bis. scenario "aleas enchaines" (mission 329) ------------------------------------------
# Choix du scenario a cote du bouton. Coeur trop ancien : une phrase, pas de choix.
.vr_sc_choix_ui <- function(ns, i18n) {
  if (!.vr_sc_enchaines_dispo()) {
    return(htmltools::tags$div(class = "text-muted small", .vr_sc_t("scen_indispo", i18n)))
  }
  m <- .vr_sc_mult_p()
  htmltools::tagList(
    shiny::radioButtons(ns("sc_scenario"), .vr_sc_t("scen_choix", i18n),
      choices = stats::setNames(c("independants", "aleas_enchaines"),
                                c(.vr_sc_t("scen_indep", i18n), .vr_sc_t("scen_enchaines", i18n))),
      selected = "independants", inline = TRUE),
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] == 'aleas_enchaines'", ns("sc_scenario")),
      shiny::numericInput(ns("sc_mult_p"),
        sprintf(.vr_sc_t("scen_mult", i18n), m$plage[1], m$plage[2], m$valeur),
        value = NA, min = m$plage[1], max = m$plage[2], step = 0.5, width = "340px")))
}

# Quel scenario est affiche (rien pour le defaut : l'ecran reste celui d'avant).
.vr_sc_scen_entete <- function(sim, i18n) {
  if (is.null(sim$scenario_demande)) return(NULL)
  mult <- sim$mult_p_demande %||% .vr_sc_mult_p()$valeur
  htmltools::tagList(
    htmltools::tags$div(class = "small fw-bold", sprintf(.vr_sc_t("scen_affiche", i18n), .vr_sc_n(mult, i18n, 1))),
    htmltools::tags$div(class = "text-warning small", .vr_sc_t("scen_provisoire", i18n)))
}

# Comparaison cote a cote des deux derniers lancers (`cmp$defaut`, `cmp$enchaines`). Elle
# n'a de sens qu'a graine egale : memes tirages, seul le scenario change.
.vr_sc_comparaison_ui <- function(cmp, i18n) {
  b <- cmp$enchaines
  if (is.null(b)) return(NULL)
  a <- cmp$defaut
  graine <- function(x) suppressWarnings(as.integer(x$graine %||% x$controle$graine %||% NA))[1]
  if (is.null(a) || !isTRUE(graine(a) == graine(b))) {
    return(htmltools::tags$div(class = "text-muted small", .vr_sc_t("scen_cmp_graine", i18n)))
  }
  va <- a$valeurs; vb <- b$valeurs
  num <- function(x) { x <- suppressWarnings(as.numeric(x %||% NA))[1]; if (length(x)) x else NA_real_ }
  ligne <- function(cle, xa, xb, texte, digits = 1, echelle = 1, libelle = .vr_sc_t(cle, i18n)) {
    d <- (num(xb) - num(xa)) * echelle
    ecart <- if (!is.finite(d)) i18n$t("vr_sc_non_dispo") else paste0(if (d > 0) "+" else "", .vr_sc_n(d, i18n, digits))
    list(libelle, texte(va, xa), texte(vb, xb), ecart)
  }
  duree <- function(v, x) .vr_sc_duree(x, NA, i18n)
  prudence <- function(v, x) .vr_sc_duree(x, v$T_prudence$libelle, i18n)
  # une duree au-dela de l'horizon n'a pas d'ecart chiffre
  borne <- function(v) if (nzchar(v$T_prudence$libelle %||% "")) NA_real_ else v$T_prudence$valeur
  pl <- ligne("scen_l_prudence", borne(va), borne(vb), function(v, x) "")
  pl[2:3] <- list(prudence(va, va$T_prudence$valeur), prudence(vb, vb$T_prudence$valeur))
  lignes <- list(
    ligne("scen_l_sinistres", va$sinistres_moyens, vb$sinistres_moyens,
          function(v, x) .vr_sc_n(x, i18n, 2), digits = 2,
          libelle = sprintf(.vr_sc_t("scen_l_sinistres", i18n), as.character(b$controle$horizon_ans %||% NA))),
    ligne("scen_l_mediane", va$mediane, vb$mediane, duree),
    pl,
    ligne("scen_l_censure", va$part_censuree, vb$part_censuree,
          function(v, x) .vr_sc_p(x, i18n), echelle = 100))
  htmltools::tagList(
    htmltools::tags$div(class = "small fw-bold", sprintf(.vr_sc_t("scen_cmp_titre", i18n), graine(b),
      .vr_sc_n(b$mult_p_demande %||% .vr_sc_mult_p()$valeur, i18n, 1))),
    .vr_table(c("", .vr_sc_t("scen_indep", i18n), .vr_sc_t("scen_enchaines", i18n), .vr_sc_t("scen_ecart", i18n)), lignes))
}

# --- 4. tableau de regret ---------------------------------------------------------------------
.vr_sc_option_lib <- function(o, i18n) {
  if (identical(o, "capitaliser")) return(.vr_sc_t("opt_capitaliser", i18n))
  if (identical(o, "recolter_tout")) return(.vr_sc_t("opt_recolter_tout", i18n))
  if (grepl("^recolter_", o)) return(sprintf(.vr_sc_t("opt_recolter", i18n), sub("^recolter_", "", o)))
  if (grepl("^mixte_", o)) return(sprintf(.vr_sc_t("opt_mixte", i18n), sub("^mixte_", "", o)))
  sprintf(i18n$t("vr_sc_raison_inconnue"), o)
}

.vr_sc_matrice_ui <- function(m, i18n, fmt) {
  if (is.null(m)) return(NULL)
  sc <- colnames(m)
  .vr_table(c(.vr_sc_t("col_option", i18n), vapply(sc, .vr_sc_trad, "", prefixe = "sc", i18n = i18n)),
    lapply(rownames(m), function(o) c(list(.vr_sc_option_lib(o, i18n)), lapply(sc, function(s) fmt(m[o, s], i18n)))))
}

.vr_sc_regret_ui <- function(tr, i18n) {
  if (is.null(tr)) return(htmltools::tagList(htmltools::tags$h6(.vr_sc_t("t_regret", i18n)),
    htmltools::tags$div(class = "text-muted small", .vr_sc_t("regret_sans_classes", i18n))))
  v <- tr$valeurs
  rs <- .vr_sc_raisons(tr$indicatif_raisons, i18n)
  nc <- anyNA(v$W) || "regret_non_calculable" %in% as.character(unlist(tr$indicatif_raisons))
  par <- tr$controle$parametres
  htmltools::tagList(
    htmltools::tags$h6(.vr_sc_t("t_regret", i18n)),
    htmltools::tags$div(class = "fw-bold small", .vr_sc_t("regret_info", i18n)),
    htmltools::tags$div(class = "text-muted small", .vr_sc_t("regret_ignore", i18n)),
    if (nc) htmltools::tags$div(class = "text-warning small", sprintf(.vr_sc_t("regret_nc", i18n),
      paste(setdiff(.vr_sc_raisons(tr$indicatif_raisons, i18n),
                    c(.vr_sc_raison("parametres_provisoires", i18n), .vr_sc_raison("pi_provisoire", i18n))), collapse = " ; "))),
    htmltools::tags$div(class = "small", sprintf(.vr_sc_t("regret_h", i18n), .vr_sc_n(tr$controle$horizon_ans, i18n, 0))),
    htmltools::tags$div(class = "small fw-bold", .vr_sc_t("regret_w", i18n)),
    .vr_sc_matrice_ui(v$W, i18n, .vr_sc_e),
    htmltools::tags$div(class = "small fw-bold", .vr_sc_t("regret_r", i18n)),
    .vr_sc_matrice_ui(v$regret, i18n, .vr_sc_e),
    if (!.vr_na(v$option_regret_minimal)) htmltools::tags$div(class = "small",
      sprintf(.vr_sc_t("regret_min", i18n), .vr_sc_option_lib(v$option_regret_minimal, i18n))),
    if (length(v$ex_aequo) > 1L) htmltools::tags$div(class = "small",
      sprintf(.vr_sc_t("regret_ex", i18n), paste(vapply(v$ex_aequo, .vr_sc_option_lib, "", i18n = i18n), collapse = " ; "))),
    htmltools::tags$div(class = "text-muted small", sprintf(.vr_sc_t("regret_hyp", i18n),
      .vr_sc_p(par$r, i18n), .vr_sc_p(par$d, i18n))),
    htmltools::tags$div(class = "text-muted small", .vr_sc_t("regret_alloc", i18n)),
    .vr_sc_statut(tr, i18n),
    .vr_sc_hypotheses(tr, i18n))
}

# --- 5. bilan elargi ---------------------------------------------------------------------------
.vr_sc_bio_table <- function(df, i18n) {
  if (!is.data.frame(df) || !nrow(df)) return(htmltools::tags$div(class = "text-muted small", .vr_sc_t("bio_vide", i18n)))
  .vr_table(c(.vr_sc_t("col_indic", i18n), .vr_sc_t("col_t0", i18n), .vr_sc_t("col_t1", i18n),
              .vr_sc_t("col_diff", i18n), .vr_sc_t("col_sens", i18n), .vr_sc_t("col_raisons", i18n)),
    lapply(seq_len(nrow(df)), function(i) {
      rs <- .vr_sc_raisons(df$raison[[i]], i18n)
      sens <- if (.vr_na(df$sens[i])) i18n$t("vr_sc_non_dispo") else .vr_sc_trad("sens", df$sens[i], i18n)
      list(as.character(df$indicateur[i]), .vr_sc_n(df$t0[i], i18n, 2), .vr_sc_n(df$t1[i], i18n, 2),
           .vr_sc_n(df$difference[i], i18n, 2), sens, paste(rs, collapse = " ; "))
    }))
}

# Valeur de l'action pour le climat : "valeur pour la collectivite", jamais un revenu. Le prix est dit en euros de
# l'annee de l'edition, le montant en euros de l'annee du bilan : chaque annee est nommee, jamais melangees.
# NA = "non disponible" avec la raison traduite (celle de la valeur, sinon celles du bilan, ex. deflateur_manquant).
.vr_sc_vac <- function(v, i18n, annee_bilan = NA, raisons_bilan = NULL) {
  raisons <- unique(c(as.character(unlist(v$raison)),
                      intersect(as.character(unlist(raisons_bilan)), c("annee_absente", "deflateur_manquant"))))
  raisons <- raisons[!is.na(raisons) & nzchar(raisons)]
  txt_r <- function() if (length(raisons)) paste0(" (", paste(.vr_sc_raisons(raisons, i18n), collapse = " ; "), ")") else ""
  if (!is.list(v) || .vr_na(v$valeur_edition)) return(paste0(.vr_sc_t("prix_collectivite_nd", i18n), txt_r()))
  prix <- sprintf(.vr_sc_t("prix_collectivite", i18n), .vr_sc_n(v$valeur_edition, i18n, 0), as.character(v$euros_annee %||% NA))
  if (.vr_na(v$valeur_carbone_eur)) return(paste0(prix, " ", .vr_sc_t("prix_collectivite_montant_nd", i18n), txt_r()))
  if (.vr_na(annee_bilan)) return(paste(prix, sprintf(.vr_sc_t("prix_collectivite_montant_sans_annee", i18n),
                                                       .vr_sc_e(v$valeur_carbone_eur, i18n))))
  paste(prix, sprintf(.vr_sc_t("prix_collectivite_montant", i18n), .vr_sc_e(v$valeur_carbone_eur, i18n),
                      as.character(annee_bilan)))
}

.vr_sc_bilan_ui <- function(be, i18n, bilan_dispo = TRUE) {
  if (is.null(be)) return(htmltools::tagList(htmltools::tags$h6(.vr_sc_t("t_bilan", i18n)),
    htmltools::tags$div(class = "text-muted small", .vr_sc_t("bilan_sans_volumes", i18n))))
  c <- be$carbone
  pr <- c$prix
  res <- c$reservoirs_exclus
  res_l <- if (is.data.frame(res)) paste(vapply(seq_len(nrow(res)), function(i)
    sprintf(.vr_sc_t("res_ligne", i18n), .vr_sc_trad("res", res$reservoir[i], i18n),
            .vr_sc_p(res$part_ecosysteme[i], i18n), .vr_sc_trad("pe", res$perimetre[i], i18n)), ""), collapse = " ; ")
  raisons <- .vr_sc_raisons(c(be$indicatif_raisons, c$raisons), i18n)
  ref <- c$references
  ign <- c$controle_ign
  euros <- .vr_sc_n(c$euros_annee_resultat, i18n, 0)
  htmltools::tagList(
    htmltools::tags$h6(.vr_sc_t("t_bilan", i18n)),
    htmltools::tags$div(class = "text-muted small", .vr_sc_t("bilan_note", i18n)),
    htmltools::tags$div(class = "fw-bold small", .vr_sc_t("carbone_aerien", i18n)),
    htmltools::tags$div(class = "small", if (.vr_na(c$C_t1_tC_ha)) sprintf(.vr_sc_t("carbone_stock_un", i18n),
      .vr_sc_n(c$C_t0_tC_ha, i18n, 1)) else sprintf(.vr_sc_t("carbone_stock", i18n),
      .vr_sc_n(c$C_t0_tC_ha, i18n, 1), .vr_sc_n(c$C_t1_tC_ha, i18n, 1))),
    htmltools::tags$div(class = "small", sprintf(.vr_sc_t("carbone_dc", i18n), .vr_sc_n(c$dC_tCO2, i18n, 1))),
    .vr_ligne(sprintf(.vr_sc_t("carbone_valeur", i18n), euros),
              htmltools::tags$span(title = sprintf(.vr_sc_t("carbone_valeur_info", i18n), .vr_sc_e(c$valeur_avant_deflateur_eur, i18n)),
                                   .vr_sc_e(c$valeur_carbone_eur, i18n))),
    htmltools::tags$div(class = "text-muted small", sprintf(.vr_sc_t("carbone_valeur_info", i18n), .vr_sc_e(c$valeur_avant_deflateur_eur, i18n))),
    if (!.vr_na(ign$rapport)) htmltools::tags$div(class = "text-muted small",
      sprintf(.vr_sc_t("carbone_ign", i18n), .vr_sc_p(ign$rapport, i18n), .vr_sc_n(ign$reference_tC_ha, i18n, 0))),
    htmltools::tags$div(class = "small fw-bold", .vr_sc_t("t_prix", i18n)),
    htmltools::tags$ul(class = "small",
      htmltools::tags$li(if (identical(as.character(pr$edition %||% "lbc")[1], "lbc"))
        sprintf(.vr_sc_t("prix_espere", i18n), .vr_sc_n(pr$valeur_edition, i18n, 0))
      else sprintf(.vr_sc_t("prix_retenu", i18n), .vr_sc_n(pr$valeur_edition, i18n, 0),
                   .vr_sc_trad("ed", pr$edition %||% NA, i18n))),
      htmltools::tags$li(sprintf(.vr_sc_t("prix_lbc", i18n), .vr_sc_n(ref$lbc$valeur, i18n, 0),
        .vr_sc_n(ref$lbc$plage_forestiere[1], i18n, 0), .vr_sc_n(ref$lbc$plage_forestiere[2], i18n, 0))),
      if (!.vr_na(ref$lbc$part_porteur)) htmltools::tags$li(sprintf(.vr_sc_t("prix_porteur", i18n),
        .vr_sc_p(ref$lbc$part_porteur, i18n))),
      htmltools::tags$li(.vr_sc_vac(c$valeur_action_climat, i18n, if (.vr_na(c$euros_annee_resultat)) be$annee_bilan else c$euros_annee_resultat, c$raisons)),
      htmltools::tags$li(sprintf(.vr_sc_t("prix_ets", i18n), as.character(ref$eu_ets$date %||% NA),
        .vr_sc_n(ref$eu_ets$valeur, i18n, 1)))),
    if (length(res_l) && nzchar(res_l)) htmltools::tags$div(class = "text-muted small", sprintf(.vr_sc_t("reservoirs", i18n), res_l)),
    if (length(raisons)) htmltools::tags$div(class = "text-muted small", paste(raisons, collapse = " ; ")),
    htmltools::tags$h6(.vr_sc_t("t_bio", i18n)),
    htmltools::tags$div(class = "fw-bold small", .vr_sc_t("bio_msg", i18n)),
    htmltools::tags$div(class = "small fw-bold", .vr_sc_t("bio_sensibles", i18n)),
    .vr_sc_bio_table(be$biodiversite$sensibles, i18n),
    htmltools::tags$div(class = "small fw-bold", .vr_sc_t("bio_contexte", i18n)),
    .vr_sc_bio_table(be$biodiversite$contexte, i18n))
}

#' Vue "Scenarios" : rend les cinq fonctions du lot 4 telles quelles
#' @param sc List `climat`, `crise`, `regret`, `bilan` (results of the services), `erreurs`.
#' @param sim Result of `simulation_rotation()` or `NULL` (not run yet).
#' @param i18n Translator.
#' @param cmp List `defaut`, `enchaines`: the last run of each kind, for the comparison.
#' @noRd
.vr_sc_ui <- function(sc, sim, i18n, ids = NULL, signal = NULL, cmp = NULL) {
  if (is.null(sc)) return(htmltools::tags$div(class = "text-muted small", .vr_sc_t("sans_risque", i18n)))
  err <- function(e) if (!is.null(e)) htmltools::tags$div(class = "text-warning small",
    paste(.vr_sc_t("err_titre", i18n), .vr_sc_erreur_txt(e, i18n)))
  htmltools::tagList(
    htmltools::tags$h5(.vr_sc_t("titre", i18n)),
    htmltools::tags$div(class = "fw-bold", .vr_sc_t("indep", i18n)),
    htmltools::tags$div(class = "text-muted small", paste(.vr_sc_t("hyp_aerien", i18n), .vr_sc_t("hyp_bio", i18n))),
    err(sc$erreurs$climat), .vr_sc_climat_ui(sc$climat, ids, i18n, signal),
    err(sc$erreurs$crise), .vr_sc_crise_ui(sc$crise, i18n),
    htmltools::tags$h6(.vr_sc_t("t_traine", i18n)),
    .vr_sc_sim_ui(sim, i18n),
    .vr_sc_comparaison_ui(cmp, i18n),
    err(sc$erreurs$regret), .vr_sc_regret_ui(sc$regret, i18n),
    err(sc$erreurs$bilan), .vr_sc_bilan_ui(sc$bilan, i18n))
}

# Erreur typee du coeur : message du coeur, jamais un plantage.
.vr_sc_erreur_txt <- function(e, i18n) {
  if (inherits(e, "vr_coeur_absent")) return(.vr_sc_t("err_coeur", i18n))
  if (inherits(e, "vr_sc_mult_p_bornes")) {
    p <- .vr_sc_mult_p()$plage
    return(sprintf(.vr_sc_t("err_mult_p", i18n), p[1], p[2]))
  }
  sprintf(.vr_sc_t("err_autre", i18n), conditionMessage(e))
}
