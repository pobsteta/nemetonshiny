# Encart "Votre parcelle et la croissance libre" (mission 333). Aucun calcul de
# reference ici : les volumes viennent du bilan deja calcule, la comparaison de
# nemeton::ecart_croissance_libre().

# Volume total (m3) d'une UGF a une date, lu dans `capital$par_classe` du bilan.
# NA des qu'une ligne est NA ou que l'UGF est absente : jamais 0.
.vr_ecl_volume <- function(par_classe, id, date) {
  d <- par_classe[as.character(par_classe$id_ugf) %in% id &
                    par_classe$inventaire %in% date, , drop = FALSE]
  if (!nrow(d) || anyNA(d$volume_m3)) return(NA_real_)
  sum(d$volume_m3)
}

# Surface (ha) par UGF : celle de l'inventaire (celle qui a servi au volume),
# sinon celle des tenements du projet.
.vr_ecl_surfaces <- function(ids, surfaces, projet_ugf) {
  s <- rep(NA_real_, length(ids))
  for (src in list(surfaces, projet_ugf)) {
    if (!is.data.frame(src) || !all(c("id_ugf", "surface_ugf_ha") %in% names(src))) next
    m <- as.numeric(src$surface_ugf_ha)[match(ids, as.character(src$id_ugf))]
    s[is.na(s)] <- m[is.na(s)]
  }
  s
}

# Volume preleve (m3) du bilan : les ventes sur pied non exploitees sont encore
# debout a t1, elles sont retirees. NA quand le sommier ne dit rien (jamais 0).
.vr_ecl_prelevements <- function(bilan) {
  p <- bilan$comptes_actifs$prelevements_m3
  if (length(p) != 1L || is.na(p) || identical(bilan$statut, "sans_flux")) return(NA_real_)
  if (identical(bilan$statut, "sans_flux_en_periode") && p == 0) return(NA_real_)
  nl <- bilan$lots_non_exploites
  if (is.data.frame(nl) && nrow(nl) && "retrait_m3" %in% names(nl)) p <- p - sum(nl$retrait_m3)
  as.numeric(p)
}

#' Comparison of each unit with free growth, from an already computed balance
#'
#' Harvests are only known for the whole forest: they are given to the unit when
#' the project holds a single one, else they stay unknown (`NA`).
#'
#' @param projet Project list.
#' @param bilan Result of [service_valeur_risque()], or `NULL`.
#' @return `NULL` without a balance, else `list(etat, table, prelevements_raison)`
#'   where `etat` is `"ok"`, `"un_inventaire"`, `"coeur_absent"` or `"erreur"`.
#' @noRd
service_croissance_libre <- function(projet, bilan) {
  if (is.null(bilan)) return(NULL)
  rien <- function(etat) list(etat = etat, table = NULL, prelevements_raison = NULL)
  pc <- bilan$capital$par_classe
  if (identical(bilan$statut, "sans_second_inventaire") || is.null(bilan$periode$t0) ||
      isTRUE(is.na(bilan$periode$t0))) return(rien("un_inventaire"))
  f <- .vr_coeur("ecart_croissance_libre")
  if (is.null(f)) return(rien("coeur_absent"))
  ids <- as.character(bilan$par_ugf$id_ugf)
  if (!length(ids) || !is.data.frame(pc)) return(rien("erreur"))
  pu <- .vr_ugf_projet(projet)
  n_ugf <- max(length(ids), if (is.null(pu)) 0L else nrow(pu))
  s1 <- .vr_ecl_surfaces(ids, bilan$surfaces_ugf$t1, pu)
  s0 <- .vr_ecl_surfaces(ids, bilan$surfaces_ugf$t0, pu)
  v0 <- vapply(ids, .vr_ecl_volume, numeric(1), par_classe = pc, date = "t0") / s0
  v1 <- vapply(ids, .vr_ecl_volume, numeric(1), par_classe = pc, date = "t1") / s1
  raison <- NULL
  prel <- rep(NA_real_, length(ids))
  if (n_ugf > 1L) {
    raison <- "plusieurs_ugf"
  } else {
    prel <- .vr_ecl_prelevements(bilan) / s1
    if (anyNA(prel)) raison <- "sans_sommier"
  }
  tab <- tryCatch(
    f(volume_t0 = unname(v0), volume_t1 = unname(v1), date_t0 = bilan$periode$t0,
      date_t1 = bilan$periode$t1, ser = .vr_ser_par_ugf(projet, ids),
      prelevements = unname(prel), id_ugf = ids),
    error = function(e) {
      cli::cli_warn("ecart_croissance_libre(): {conditionMessage(e)}")
      NULL
    })
  if (is.null(tab)) return(rien("erreur"))
  noms <- projet$ugs$label[match(ids, as.character(projet$ugs$ug_id))]
  tab$nom <- if (length(noms) == length(ids)) ifelse(is.na(noms) | !nzchar(noms), ids, noms) else ids
  list(etat = "ok", table = tab, prelevements_raison = raison)
}
