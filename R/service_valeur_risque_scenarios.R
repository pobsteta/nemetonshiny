# Vue "Scenarios" de l'onglet Valeur & risque (spec 076, lot 4, mission 263).
# Glue applicative : les entrees viennent de la sortie REELLE de la vue Risque
# (`service_risque_valeur()` : memes UGF, memes reglages que la decision du lot 3) et de
# la production de valeur du lot 2 ; rien n'est calcule ici, tout vient de nemeton.

.vr_sc_f <- function(nom) {
  f <- .vr_coeur(nom)
  if (is.null(f)) .vr_erreur("vr_coeur_absent", sprintf("nemeton::%s() is not available: update nemeton", nom))
  f
}

.vr_sc_num <- function(x, n) {
  x <- suppressWarnings(as.numeric(unlist(x)))
  if (length(x) == n) x else rep(NA_real_, n)
}

# Parametres du coeur (surcharges P4 du projet comprises) : meme source que la vue Risque.
.vr_sc_p4 <- function(sr) {
  sur <- sr$p4_surcharge
  tryCatch(.vr_sc_f("p4_parametres")(surcharge = if (!is.null(sur) && length(sur)) sur else NULL),
           error = function(e) NULL)
}

# Taux exige par UGF : taux du proprietaire, sinon taux de la vocation (parametres P4 du projet).
.vr_sc_taux <- function(sr, taux_proprietaire = sr$taux_proprietaire) {
  u <- sr$ugf; n <- nrow(u)
  if (!is.null(taux_proprietaire) && length(taux_proprietaire) == 1L && !is.na(taux_proprietaire)) {
    return(rep(as.numeric(taux_proprietaire), n))
  }
  p4 <- .vr_sc_p4(sr)
  vapply(as.character(u$vocation), function(v) {
    t <- tryCatch(p4$vocations[[v]]$taux_exige, error = function(e) NULL)
    if (is.null(t)) NA_real_ else as.numeric(t)
  }, numeric(1), USE.NAMES = FALSE)
}

# Lecture de l'ecart negatif par vocation (meme regle que risque_valeur()).
.vr_sc_lecture <- function(sr) {
  p4 <- .vr_sc_p4(sr)
  vapply(as.character(sr$ugf$vocation), function(v) {
    t <- tryCatch(p4$vocations[[v]]$si_ecart_negatif, error = function(e) NULL)
    if (is.null(t)) NA_character_ else as.character(t)
  }, "", USE.NAMES = FALSE)
}

# Valeurs par defaut du coeur (k_climat des deux scenarios, nombre de tirages) : lues dans son
# fichier de parametres, jamais ecrites en dur ; repli sur la valeur de la spec si illisible.
.vr_sc_defauts <- function() {
  d <- list(k_tendance = 0.96, k_degrade = 0.8, n_tirages = 10000L)
  f <- tryCatch(system.file("extdata", "vr_scenarios_parametres.yml", package = "nemeton"), error = function(e) "")
  y <- if (nzchar(f) && requireNamespace("yaml", quietly = TRUE)) tryCatch(yaml::read_yaml(f), error = function(e) NULL)
  v <- function(x) suppressWarnings(as.numeric(x)[1])
  if (is.list(y)) {
    if (!is.na(v(y$k_climat_tendance$valeur))) d$k_tendance <- v(y$k_climat_tendance$valeur)
    if (!is.na(v(y$k_climat_degrade$valeur))) d$k_degrade <- v(y$k_climat_degrade$valeur)
    if (!is.na(v(y$n_tirages))) d$n_tirages <- as.integer(v(y$n_tirages))
  }
  d
}

#' k_climat in three readings (central, observed trend, degraded) for the UGF of the risk view
#'
#' Same inputs as the decision of the risk view: reading of the negative gap and decision
#' threshold of the vocation (P4 overrides of the project included), owner rate, mode of delta.
#' The core checks that `k_climat = 1` gives back the decision of the risk view.
#' @param sr Result of [service_risque_valeur()].
#' @return `list(central, tendance_observee, climat_degrade)`, each a `coefficient_climatique()` result.
#' @noRd
service_scenarios_climat <- function(sr, taux_proprietaire = sr$taux_proprietaire) {
  f <- .vr_sc_f("coefficient_climatique")
  r <- sr$risque; u <- sr$ugf; n <- nrow(u)
  dec <- r$decision
  p4 <- .vr_sc_p4(sr)
  x <- data.frame(
    capital = as.numeric(u$capital), gain_valeur = as.numeric(u$gain_valeur),
    pertes_retirees = .vr_sc_num(r$perte_attendue_annuelle$central, n),
    r = .vr_sc_taux(sr, taux_proprietaire),
    seuil_decision = rep(as.numeric(p4$seuil_decision %||% NA), n),
    lecture = .vr_sc_lecture(sr),
    mode_delta = rep(as.character(dec$mode_delta %||% "p4"), length.out = n),
    stringsAsFactors = FALSE)
  x$decision_lot3 <- rep(as.character(dec$central %||% NA_character_), length.out = n)
  x$ecart_lot3 <- .vr_sc_num(dec$ecart$central, n)
  d <- .vr_sc_defauts()
  list(central = f(x, 1), tendance_observee = f(x, d$k_tendance), climat_degrade = f(x, d$k_degrade))
}

# D112 : code essence P4 de l'UGF -> groupe de baisse des cours pi, lu dans le coeur
# (`nemeton::vr_groupe_pi()`, nemeton >= 2026.12.16). Hors table : NA, le coeur applique alors
# le pi provisoire avec sa raison.
.vr_sc_groupe_pi <- function(code) {
  f <- .vr_sc_f("vr_groupe_pi")
  as.character(f(code))
}

#' Crisis test, one call per UGF (the core takes the species of one unit)
#'
#' The P4 species code is translated into the price-drop group of the core
#' ([.vr_sc_groupe_pi()]) and the P4 overrides of the project are handed over.
#' @return Named list by UGF; a refused UGF holds the condition (typed `nemeton_vr_crise_*`).
#' @noRd
service_scenarios_crise <- function(sr) {
  f <- .vr_sc_f("test_de_crise")
  u <- sr$ugf
  cols <- intersect(c("capital", "gain_valeur", "essence", paste0("R", 1:5, "_norm")), names(u))
  sur <- sr$p4_surcharge
  par <- if (!is.null(sur) && length(sur)) list(p4 = sur) else NULL
  out <- list()
  for (i in seq_len(nrow(u))) {
    id <- as.character(u$id_ugf[i])
    z <- u[i, cols, drop = FALSE]
    if ("essence" %in% names(z)) z$essence <- .vr_sc_groupe_pi(z$essence)
    out[[id]] <- tryCatch(f(z, parametres = par), error = function(e) e)
  }
  out
}

# Mission 329 : le coeur sait-il jouer le scenario "aleas enchaines" (nemeton >= 2026.12.25) ?
.vr_sc_enchaines_dispo <- function() {
  f <- .vr_coeur("simulation_rotation")
  !is.null(f) && all(c("scenario", "mult_p") %in% names(formals(f)))
}

# Multiplicateur du scenario : valeur et plage documentee, lues dans le fichier de parametres du coeur.
.vr_sc_mult_p <- function() {
  d <- list(valeur = 5, plage = c(2, 10))
  f <- tryCatch(system.file("extdata", "vr_scenarios_parametres.yml", package = "nemeton"), error = function(e) "")
  y <- if (nzchar(f) && requireNamespace("yaml", quietly = TRUE)) tryCatch(yaml::read_yaml(f), error = function(e) NULL)
  m <- tryCatch(y$aleas_enchaines$secheresse_sanitaire$mult_p, error = function(e) NULL)
  v <- suppressWarnings(as.numeric(m$valeur)[1])
  p <- suppressWarnings(as.numeric(unlist(m$plage)))
  if (length(v) && !is.na(v)) d$valeur <- v
  if (length(p) == 2L && !anyNA(p)) d$plage <- p
  d
}

# Les lignes de limites du coeur sortent dans SA langue : on l'aligne sur celle de l'ecran le
# temps de l'appel, puis on remet la sienne.
.vr_sc_en_langue <- function(langue, code) {
  lire <- .vr_coeur("get_language"); ecrire <- .vr_coeur("nemeton_set_language")
  if (!is.null(langue) && langue %in% c("fr", "en") && !is.null(lire) && !is.null(ecrire)) {
    avant <- lire()
    suppressMessages(ecrire(langue))
    on.exit(if (length(avant) == 1L && avant %in% c("fr", "en")) suppressMessages(ecrire(avant)), add = TRUE)
  }
  code
}

#' Simulation of the rotation time (heavy: run on request only)
#' @param sr Result of [service_risque_valeur()].
#' @param n_tirages Number of histories.
#' @param graine Integer seed or `NULL` (drawn here, returned by the core and shown).
#' @param fourchette Also run the low, central and high bounds.
#' @param scenario `NULL` (default: nothing is handed to the core) or `"aleas_enchaines"`.
#' @param mult_p `NULL` (the value of the core file) or a multiplier within the documented range,
#'   handed over with `scenario` only.
#' @param langue `"fr"` or `"en"`: language of the limit lines of the scenario.
#' @return The `simulation_rotation()` result without the raw durations, with
#'   `valeurs$sinistres_moyens` (mean systemic disasters per history over the fixed horizon
#'   `controle$horizon_ans`), `scenario_demande` and
#'   `mult_p_demande`.
#' @noRd
service_scenarios_simulation <- function(sr, n_tirages = .vr_sc_defauts()$n_tirages, graine = NULL, fourchette = FALSE,
                                         scenario = NULL, mult_p = NULL, langue = NULL) {
  f <- .vr_sc_f("simulation_rotation")
  if (is.null(graine) || is.na(graine)) graine <- sample.int(1e6, 1L)
  rots <- Filter(Negate(is.null), sr$rotation %||% list())
  rot <- if (length(rots) == 1L && nrow(sr$ugf) == 1L) rots[[1L]] else NULL
  args <- list(sr$risque, rotation = rot, n_tirages = as.integer(n_tirages),
               graine = as.integer(graine), fourchette = isTRUE(fourchette))
  if (!is.null(scenario)) {
    if (!.vr_sc_enchaines_dispo()) .vr_erreur("vr_coeur_absent", "this nemeton has no chained-hazards scenario: update nemeton")
    args$scenario <- scenario
    if (!is.null(mult_p)) {
      p <- .vr_sc_mult_p()$plage
      if (!is.numeric(mult_p) || length(mult_p) != 1L || is.na(mult_p) || mult_p < p[1] || mult_p > p[2]) {
        .vr_erreur("vr_sc_mult_p_bornes", sprintf("mult_p must lie between %g and %g", p[1], p[2]))
      }
      args$mult_p <- mult_p
    }
  }
  res <- if (is.null(scenario)) do.call(f, args) else .vr_sc_en_langue(langue, do.call(f, args))
  # Sinistres comptes sur l'horizon fixe (`N_systemique` s'arrete au retour du capital : l'ecart
  # entre scenarios y melerait frequence et duree).
  nh <- res$controle$N_systemique_horizon
  if (length(nh)) {
    res$valeurs$sinistres_moyens <- mean(nh)
    res$controle$N_systemique_horizon <- res$controle$N_systemique_horizon_volume <- NULL
  }
  # Les 10 000 durees brutes ne servent pas a l'ecran.
  if (is.list(res$valeurs)) { res$valeurs$T <- NULL; if (is.list(res$valeurs$volume)) res$valeurs$volume$T <- NULL }
  if (is.list(res$central)) { res$central$valeurs$T <- NULL; if (is.list(res$central$valeurs$volume)) res$central$valeurs$volume$T <- NULL }
  res$scenario_demande <- scenario
  res$mult_p_demande <- if (!is.null(scenario)) mult_p
  res
}

#' Diameter classes handed to `tableau_regret()` from the value production (lot 2)
#'
#' D113: everything in euros per hectare **of forest**. Capital of a class = value of the
#' last inventory over the forest area; gain of a class = sum over the UGF of
#' `delta_eur_ha_an` x area of the UGF / area of the forest; removed loss of a class = sum over
#' the UGF of (loss rate of the UGF in the risk view x value of the class in the UGF) / forest
#' area. A missing piece stays `NA`: the core then names it.
#' @return A data.frame (`classe`, `capital`, `gain_valeur`, `pertes_retirees`) or `NULL`.
#' @noRd
.vr_sc_classes <- function(production, sr) {
  cap <- production$capital$par_classe
  if (!is.data.frame(cap) || !all(c("classe_diametre_cm", "valeur_eur") %in% names(cap))) return(NULL)
  u <- sr$ugf
  surf_u <- stats::setNames(as.numeric(u$surface_ha), as.character(u$id_ugf))
  # Surface des UGF de la production (meme source que les classes de l'inventaire) si le coeur la rend ;
  # le coeur 2026.12.15 ne rend que `capital$par_classe` : repli sur les surfaces des UGF de la vue Risque.
  pu <- production$capital$par_ugf
  if (is.data.frame(pu) && all(c("id_ugf", "surface_ugf_ha") %in% names(pu))) {
    sp <- stats::setNames(as.numeric(pu$surface_ugf_ha), as.character(pu$id_ugf))
    surf_u[names(surf_u) %in% names(sp)] <- sp[names(surf_u)[names(surf_u) %in% names(sp)]]
  }
  S <- sum(surf_u, na.rm = TRUE)
  if (!is.finite(S) || S <= 0 || anyNA(surf_u)) {
    S <- suppressWarnings(as.numeric(production$capital$surface_ha %||% NA)[1])
    if (is.na(S) || S <= 0) return(NULL)
  }
  if ("inventaire" %in% names(cap)) {
    der <- if ("t1" %in% cap$inventaire) "t1" else utils::tail(unique(cap$inventaire), 1L)
    cap <- cap[cap$inventaire %in% der, , drop = FALSE]
  }
  if (!nrow(cap)) return(NULL)
  if (!"id_ugf" %in% names(cap)) cap$id_ugf <- NA_character_
  n <- nrow(u)
  pa <- .vr_sc_num(sr$risque$perte_attendue_annuelle$central, n)
  vc <- as.numeric(u$capital)
  taux_u <- stats::setNames(ifelse(is.na(pa) | is.na(vc) | vc <= 0, NA_real_, pa / vc), as.character(u$id_ugf))
  cl <- sort(unique(cap$classe_diametre_cm))
  capital <- vapply(cl, function(k) sum(cap$valeur_eur[cap$classe_diametre_cm == k], na.rm = TRUE) / S, 0)
  perte <- vapply(cl, function(k) {
    d <- cap[cap$classe_diametre_cm == k, , drop = FALSE]
    t <- taux_u[as.character(d$id_ugf)]
    if (anyNA(t)) NA_real_ else sum(t * d$valeur_eur, na.rm = TRUE) / S
  }, 0)
  pc <- production$par_classe
  gain <- rep(NA_real_, length(cl))
  if (is.data.frame(pc) && all(c("classe_diametre_cm", "delta_eur_ha_an") %in% names(pc))) {
    if (!"id_ugf" %in% names(pc)) pc$id_ugf <- NA_character_
    cle <- intersect(c("id_ugf", "essence", "classe_diametre_cm"), names(pc))
    pc <- pc[!duplicated(pc[cle]), , drop = FALSE]
    gain <- vapply(cl, function(k) {
      d <- pc[pc$classe_diametre_cm == k, , drop = FALSE]
      w <- surf_u[as.character(d$id_ugf)]
      if (!nrow(d) || anyNA(d$delta_eur_ha_an) || anyNA(w)) NA_real_ else sum(d$delta_eur_ha_an * w) / S
    }, 0)
  }
  data.frame(classe = as.character(cl), capital = capital, gain_valeur = gain,
             pertes_retirees = perte, stringsAsFactors = FALSE)
}

#' Regret table over the diameter classes of the project
#'
#' `r` and `d` are the means of the UGF weighted by their area (D113).
#' @param crise Result of [service_scenarios_crise()] (its `d` is the share lost of the scenario).
#' @return The `tableau_regret()` result, or `NULL` when no class is available.
#' @noRd
service_scenarios_regret <- function(production, sr, taux_proprietaire = sr$taux_proprietaire, crise = NULL) {
  f <- .vr_sc_f("tableau_regret")
  cl <- .vr_sc_classes(production, sr)
  if (is.null(cl)) return(NULL)
  w <- as.numeric(sr$ugf$surface_ha)
  pond <- function(v, w) {
    ok <- !is.na(v) & !is.na(w)
    if (!any(ok)) NULL else sum(v[ok] * w[ok]) / sum(w[ok])
  }
  taux <- .vr_sc_taux(sr, taux_proprietaire)
  ids <- as.character(sr$ugf$id_ugf)
  ds <- vapply(ids, function(id) { z <- crise[[id]]; if (is.null(z) || inherits(z, "error")) NA_real_ else as.numeric(z$valeurs$d[1]) }, 0)
  par <- list(r = pond(taux, w), d = pond(ds, w))
  f(cl, parametres = Filter(Negate(is.null), par))
}

#' Biodiversity indicators the project holds (current values), for `bilan_elargi()`
#'
#' One date only (the project holds no earlier set): `t1` is `NA`, the core then says the
#' evolution is absent with its reason. Value = mean of the indicator over the units, weighted by
#' area when the table has one.
#' @return A data.frame (`indicateur`, `t0`, `t1`, `methode_t0`, `methode_t1`) or `NULL`.
#' @noRd
.vr_sc_biodiversite <- function(projet) {
  ind <- projet$indicators_sf
  if (!is.data.frame(ind)) return(NULL)
  ind <- sf::st_drop_geometry(ind)
  noms <- names(ind)
  codes <- c("B1", "B2", "B3", "B4", "B5", "N1", "N2", "N3", "N5")
  w <- if ("surface_m2" %in% noms) as.numeric(ind$surface_m2) else rep(1, nrow(ind))
  val <- vapply(codes, function(k) {
    col <- .p4_colonne_indicateur(k, noms)
    if (is.na(col)) return(NA_real_)
    v <- suppressWarnings(as.numeric(ind[[col]])); ok <- !is.na(v) & !is.na(w)
    if (any(ok)) sum(v[ok] * w[ok]) / sum(w[ok]) else NA_real_
  }, 0)
  if (all(is.na(val))) return(NULL)
  keep <- !is.na(val)
  data.frame(indicateur = codes[keep], t0 = unname(val[keep]), t1 = NA_real_,
             methode_t0 = "projet", methode_t1 = NA_character_, stringsAsFactors = FALSE)
}

#' Extended balance (carbon in euros, biodiversity without euros)
#' @param prix_carbone `NULL`, a number, or `list(edition =, annee =)`.
#' @param biodiversite `NULL` or a data.frame (`indicateur`, `t0`, `t1`, `methode_t0`, `methode_t1`).
#' @return The `bilan_elargi()` result, or `NULL` when the production gives no volumes.
#' @noRd
service_scenarios_bilan_elargi <- function(bilan, production, prix_carbone = NULL, biodiversite = NULL) {
  f <- .vr_sc_f("bilan_elargi")
  cap <- production$capital$par_classe
  surf <- suppressWarnings(as.numeric(production$capital$surface_ha %||% NA)[1])
  if (!is.data.frame(cap) || !all(c("essence", "volume_m3") %in% names(cap)) || is.na(surf) || surf <= 0) return(NULL)
  vol <- function(d) {
    ag <- stats::aggregate(volume_m3 ~ essence, data = d, FUN = sum)
    data.frame(essence = as.character(ag$essence), volume_m3_ha = ag$volume_m3 / surf, stringsAsFactors = FALSE)
  }
  invs <- if ("inventaire" %in% names(cap)) unique(as.character(cap$inventaire)) else "t1"
  par_inv <- function(k) vol(if ("inventaire" %in% names(cap)) cap[cap$inventaire %in% k, , drop = FALSE] else cap)
  per <- production$periode
  annee <- tryCatch(as.integer(format(per$t1, "%Y")), error = function(e) NA_integer_)
  volumes <- if (all(c("t0", "t1") %in% invs)) {
    list(t0 = par_inv("t0"), t1 = par_inv("t1"))
  } else list(t0 = par_inv(invs[1]), t1 = NULL)
  volumes$surface_ha <- surf
  volumes$duree_ans <- as.numeric(per$duree_ans %||% NA)[1]
  volumes$annee <- annee
  res <- f(bilan, volumes = volumes, biodiversite = biodiversite, prix_carbone = prix_carbone)
  # Le coeur ne rend pas l'annee du bilan quand le prix est pris tel quel (defaut Label bas carbone) alors que
  # `valeur_action_climat$valeur_carbone_eur` est en euros de cette annee : on garde celle transmise au coeur.
  if (is.list(res)) res$annee_bilan <- annee
  res
}

# Edition du prix du carbone choisie a l'ecran : NULL = defaut du coeur (Label bas carbone, 33 EUR/tCO2).
.vr_sc_prix_edition <- function(ed) {
  if (is.null(ed) || length(ed) != 1L || !ed %in% c("fs_2025", "fs_2019")) return(NULL)
  list(edition = ed)
}

#' The quick scenarios of the view, each isolated: one refusal does not hide the others
#' @return List `climat`, `crise`, `regret`, `bilan`, `erreurs` (a typed condition per failure).
#' @noRd
service_scenarios_tout <- function(sr, bilan, production, taux_proprietaire = sr$taux_proprietaire,
                                   prix_carbone = NULL, projet = NULL) {
  err <- list()
  essai <- function(nom, expr) tryCatch(expr, error = function(e) { err[[nom]] <<- e; NULL })
  climat <- essai("climat", service_scenarios_climat(sr, taux_proprietaire))
  crise <- essai("crise", service_scenarios_crise(sr))
  regret <- essai("regret", service_scenarios_regret(production, sr, taux_proprietaire, crise))
  be <- essai("bilan", service_scenarios_bilan_elargi(bilan, production, prix_carbone,
                                                      biodiversite = if (!is.null(projet)) .vr_sc_biodiversite(projet)))
  list(climat = climat, crise = crise, regret = regret, bilan = be, erreurs = err)
}
