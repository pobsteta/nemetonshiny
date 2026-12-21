# Temps de rotation du capital par bloc d'UGF (mission 328) : l'app fournit au coeur
# l'essence principale, le type de peuplement (type de gestion de l'UG) et, quand ce type
# manque, la classe CarHab ; nemeton::temps_rotation_blocs() groupe et moyenne. Rien n'est
# recalcule. CarHab reste en affichage seulement pour l'effet de la gestion (ADR 0007).

#' Majority CarHab physiognomy of each UGF, from the project cache only
#'
#' Level used: `nom_physio` (physiognomy), the coarsest named level of CarHab.
#' Never downloads.
#' @return A list `cache` (is there a readable cache), `classes` (character, one per id,
#'   `NA` when the UGF is not covered) and, when the cache gives no physiognomy at all,
#'   `sans_physio = TRUE`.
#' @noRd
.vr_carhab_par_ugf <- function(projet, ids) {
  rien <- rep(NA_character_, length(ids))
  if (is.null(projet$path)) return(list(cache = FALSE, classes = rien))
  ch <- tryCatch(carhab_couche(projet$path, NULL, telecharger = FALSE), error = function(e) NULL)
  if (!isTRUE(ch$ok)) return(list(cache = FALSE, classes = rien))
  d <- ch$sf
  if (is.null(d[["nom_physio"]]) || all(is.na(d$nom_physio) | !nzchar(trimws(d$nom_physio)))) {
    return(list(cache = TRUE, classes = rien, sans_physio = TRUE))
  }
  classes <- tryCatch({
    d <- d[!is.na(d$nom_physio) & nzchar(trimws(d$nom_physio)), "nom_physio"]
    u <- ug_build_sf(projet)
    u <- u[as.character(u$ug_id) %in% ids, "ug_id"]
    d <- sf::st_make_valid(sf::st_transform(d, 2154))
    u <- sf::st_make_valid(sf::st_transform(u, 2154))
    x <- suppressWarnings(sf::st_intersection(u, d))
    a <- as.numeric(sf::st_area(x))
    x <- sf::st_drop_geometry(x)
    vapply(ids, function(id) {
      i <- which(as.character(x$ug_id) == id & a > 1)  # > 1 m2 : bords partages ignores
      if (!length(i)) return(NA_character_)
      s <- tapply(a[i], as.character(x$nom_physio[i]), sum)
      names(s)[which.max(s)]
    }, character(1), USE.NAMES = FALSE)
  }, error = function(e) {
    cli::cli_warn("CarHab: {conditionMessage(e)}")
    rien
  })
  list(cache = TRUE, classes = classes)
}

#' UGF table handed to `temps_rotation_blocs()`
#'
#' `type_peuplement` is the management type of the UG; `non_renseigne` or absent is a
#' missing type, and only then is the CarHab class filled.
#' @param projet Project list.
#' @param ugf UGF table of the risk view (`id_ugf`, `surface_ha`, `essence`).
#' @return A list `ugf`, `carhab_cache` and `carhab_sans_physio`.
#' @noRd
.vr_blocs_ugf <- function(projet, ugf) {
  ids <- as.character(ugf$id_ugf)
  type <- rep(NA_character_, length(ids))
  u <- .ug_gestion_normaliser(projet$ugs)
  if (is.data.frame(u) && "ug_id" %in% names(u)) {
    type <- u$type_gestion[match(ids, as.character(u$ug_id))]
  }
  type[type %in% UG_TYPE_GESTION_DEFAUT] <- NA_character_
  carhab <- rep(NA_character_, length(ids))
  cache <- FALSE
  sans_physio <- FALSE
  if (anyNA(type)) {
    ch <- .vr_carhab_par_ugf(projet, ids[is.na(type)])
    carhab[is.na(type)] <- ch$classes
    cache <- ch$cache
    sans_physio <- isTRUE(ch$sans_physio)
  }
  list(ugf = data.frame(
    id_ugf = ids,
    essence = if (is.null(ugf$essence)) rep(NA_character_, length(ids)) else as.character(ugf$essence),
    type_peuplement = type, carhab = carhab, surface_ha = as.numeric(ugf$surface_ha),
    stringsAsFactors = FALSE), carhab_cache = cache, carhab_sans_physio = sans_physio)
}

#' Rotation time by block of UGF, through the core
#'
#' @param projet Project list.
#' @param ugf UGF table of the risk view.
#' @param rotations Per-UGF results of `temps_rotation_capital()`, named by `id_ugf`
#'   (a failed UGF may be missing or `NULL`).
#' @return A list `etat` (`"ok"`, `"coeur_absent"` or `"erreur"`); when `"ok"`, the core
#'   `blocs` and `rotation` tables, `carhab_cache` and `carhab_sans_physio`.
#' @noRd
service_rotation_blocs <- function(projet, ugf, rotations) {
  f <- .vr_coeur("temps_rotation_blocs")
  if (is.null(f)) return(list(etat = "coeur_absent"))
  tryCatch({
    t <- .vr_blocs_ugf(projet, ugf)
    ids <- t$ugf$id_ugf
    rot <- stats::setNames(lapply(ids, function(i) rotations[[i]]), ids)
    r <- f(t$ugf, rot)
    list(etat = "ok", blocs = r$blocs, rotation = r$rotation, carhab_cache = t$carhab_cache,
         carhab_sans_physio = t$carhab_sans_physio)
  }, error = function(e) list(etat = "erreur", message = conditionMessage(e)))
}
