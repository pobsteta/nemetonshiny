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

# Taux exige par UGF : taux du proprietaire, sinon taux de la vocation (parametres P4 du coeur).
.vr_sc_taux <- function(sr, taux_proprietaire = NULL) {
  u <- sr$ugf; n <- nrow(u)
  if (!is.null(taux_proprietaire) && length(taux_proprietaire) == 1L && !is.na(taux_proprietaire)) {
    return(rep(as.numeric(taux_proprietaire), n))
  }
  p4 <- tryCatch(.vr_sc_f("p4_parametres")(), error = function(e) NULL)
  vapply(as.character(u$vocation), function(v) {
    t <- tryCatch(p4$vocations[[v]]$taux_exige, error = function(e) NULL)
    if (is.null(t)) NA_real_ else as.numeric(t)
  }, numeric(1), USE.NAMES = FALSE)
}

#' k_climat in three readings (central, observed trend, degraded) for the UGF of the risk view
#' @param sr Result of [service_risque_valeur()].
#' @param taux_proprietaire Owner rate used by the balance, or `NULL`.
#' @return `list(central, tendance_observee, climat_degrade)`, each a `coefficient_climatique()` result.
#' @noRd
service_scenarios_climat <- function(sr, taux_proprietaire = NULL) {
  f <- .vr_sc_f("coefficient_climatique")
  r <- sr$risque; u <- sr$ugf; n <- nrow(u)
  dec <- r$decision
  x <- data.frame(
    capital = as.numeric(u$capital), gain_valeur = as.numeric(u$gain_valeur),
    pertes_retirees = .vr_sc_num(r$perte_attendue_annuelle$central, n),
    r = .vr_sc_taux(sr, taux_proprietaire), seuil_decision = NA_real_,
    mode_delta = rep(as.character(dec$mode_delta %||% "p4"), length.out = n),
    stringsAsFactors = FALSE)
  x$decision_lot3 <- rep(as.character(dec$central %||% NA_character_), length.out = n)
  x$ecart_lot3 <- .vr_sc_num(dec$ecart$central, n)
  list(central = f(x, 1), tendance_observee = f(x, 0.96), climat_degrade = f(x, 0.8))
}

#' Crisis test, one call per UGF (the core takes the species of one unit)
#' @return Named list by UGF; a refused UGF holds the condition (typed `nemeton_vr_crise_*`).
#' @noRd
service_scenarios_crise <- function(sr) {
  f <- .vr_sc_f("test_de_crise")
  u <- sr$ugf
  cols <- intersect(c("capital", "gain_valeur", "essence", paste0("R", 1:5, "_norm")), names(u))
  out <- list()
  for (i in seq_len(nrow(u))) {
    id <- as.character(u$id_ugf[i])
    out[[id]] <- tryCatch(f(u[i, cols, drop = FALSE]), error = function(e) e)
  }
  out
}

#' Simulation of the rotation time (heavy: run on request only)
#' @param graine Integer seed or `NULL` (drawn here, returned by the core and shown).
#' @noRd
service_scenarios_simulation <- function(sr, n_tirages = 10000L, graine = NULL, fourchette = FALSE) {
  f <- .vr_sc_f("simulation_rotation")
  if (is.null(graine) || is.na(graine)) graine <- sample.int(1e6, 1L)
  rots <- Filter(Negate(is.null), sr$rotation %||% list())
  rot <- if (length(rots) == 1L && nrow(sr$ugf) == 1L) rots[[1L]] else NULL
  res <- f(sr$risque, rotation = rot, n_tirages = as.integer(n_tirages),
           graine = as.integer(graine), fourchette = isTRUE(fourchette))
  # Les 10 000 durees brutes ne servent pas a l'ecran.
  if (is.list(res$valeurs)) res$valeurs$T <- NULL
  if (is.list(res$central)) res$central$valeurs$T <- NULL
  res
}

#' Diameter classes handed to `tableau_regret()` from the value production (lot 2)
#'
#' Capital per class = value of the last inventory / area; gain per class =
#' `delta_eur_ha_an` of the production; removed losses = the loss rate of the risk view
#' applied to the capital of the class. A missing piece stays `NA`: the core then names it.
#' @return A data.frame (`classe`, `capital`, `gain_valeur`, `pertes_retirees`) or `NULL`.
#' @noRd
.vr_sc_classes <- function(production, sr) {
  cap <- production$capital$par_classe
  surf <- suppressWarnings(as.numeric(production$capital$surface_ha %||% NA)[1])
  if (!is.data.frame(cap) || !all(c("classe_diametre_cm", "valeur_eur") %in% names(cap)) ||
      is.na(surf) || surf <= 0) return(NULL)
  if ("inventaire" %in% names(cap)) {
    der <- if ("t1" %in% cap$inventaire) "t1" else utils::tail(unique(cap$inventaire), 1L)
    cap <- cap[cap$inventaire %in% der, , drop = FALSE]
  }
  if (!nrow(cap)) return(NULL)
  cl <- sort(unique(cap$classe_diametre_cm))
  capital <- vapply(cl, function(k) sum(cap$valeur_eur[cap$classe_diametre_cm == k], na.rm = TRUE) / surf, 0)
  pc <- production$par_classe
  gain <- rep(NA_real_, length(cl))
  if (is.data.frame(pc) && all(c("classe_diametre_cm", "delta_eur_ha_an") %in% names(pc))) {
    cle <- intersect(c("id_ugf", "essence", "classe_diametre_cm"), names(pc))
    pc <- pc[!duplicated(pc[cle]), , drop = FALSE]
    g <- vapply(cl, function(k) {
      v <- pc$delta_eur_ha_an[pc$classe_diametre_cm == k]
      if (!length(v) || all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE)
    }, 0)
    gain <- g
  }
  u <- sr$ugf; n <- nrow(u)
  pa <- .vr_sc_num(sr$risque$perte_attendue_annuelle$central, n)
  vc <- as.numeric(u$capital)
  taux_perte <- if (anyNA(pa) || anyNA(vc) || sum(vc) <= 0) NA_real_ else sum(pa) / sum(vc)
  data.frame(classe = as.character(cl), capital = capital, gain_valeur = gain,
             pertes_retirees = taux_perte * capital, stringsAsFactors = FALSE)
}

#' Regret table over the diameter classes of the project
#' @param crise Result of [service_scenarios_crise()] (its `d` is the share lost of the scenario).
#' @return The `tableau_regret()` result, or `NULL` when no class is available.
#' @noRd
service_scenarios_regret <- function(production, sr, taux_proprietaire = NULL, crise = NULL) {
  f <- .vr_sc_f("tableau_regret")
  cl <- .vr_sc_classes(production, sr)
  if (is.null(cl)) return(NULL)
  taux <- .vr_sc_taux(sr, taux_proprietaire)
  ds <- unlist(lapply(crise %||% list(), function(z) if (inherits(z, "error")) NULL else z$valeurs$d))
  par <- list(r = if (all(is.na(taux))) NULL else mean(taux, na.rm = TRUE),
              d = if (length(ds)) mean(ds, na.rm = TRUE) else NULL)
  f(cl, parametres = Filter(Negate(is.null), par))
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
  f(bilan, volumes = volumes, biodiversite = biodiversite, prix_carbone = prix_carbone)
}

# Edition du prix du carbone choisie a l'ecran : NULL = defaut du coeur (mars 2025).
.vr_sc_prix_edition <- function(ed) {
  if (is.null(ed) || length(ed) != 1L || !ed %in% c("fs_2025", "fs_2019")) return(NULL)
  list(edition = ed)
}

#' The quick scenarios of the view, each isolated: one refusal does not hide the others
#' @return List `climat`, `crise`, `regret`, `bilan`, `erreurs` (a typed condition per failure).
#' @noRd
service_scenarios_tout <- function(sr, bilan, production, taux_proprietaire = NULL, prix_carbone = NULL) {
  err <- list()
  essai <- function(nom, expr) tryCatch(expr, error = function(e) { err[[nom]] <<- e; NULL })
  climat <- essai("climat", service_scenarios_climat(sr, taux_proprietaire))
  crise <- essai("crise", service_scenarios_crise(sr))
  regret <- essai("regret", service_scenarios_regret(production, sr, taux_proprietaire, crise))
  be <- essai("bilan", service_scenarios_bilan_elargi(bilan, production, prix_carbone))
  list(climat = climat, crise = crise, regret = regret, bilan = be, erreurs = err)
}
