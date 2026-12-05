#' Mecanisme commun " etape a jour " de Tout calculer
#'
#' @description
#' Une etape de la chaine est SAUTEE quand son resultat sur disque a ete produit
#' avec les memes entrees : emprise du projet, parametres de l'etape, version des
#' paquets moteurs, et cle des etapes amont dont elle depend. La cle est un
#' petit JSON ecrit a cote du resultat (`etape_cle_<etape>.json`), SEULEMENT
#' apres un succes. Le bouton de l'onglet relance toujours (un geste explicite
#' veut dire " recalcule ") ; la case " Forcer " du panneau ignore les cles.
#'
#' Regle d'arret : si une entree ne peut pas etre calculee (empreinte en
#' erreur, amont sans cle), la cle est `NULL` et l'etape recalcule.
#'
#' Modele : `.integrite_a_jour()` (service_desserte.R) et `.zones_a_jour()`
#' (service_monitoring_db.R), dont le comportement n'est pas modifie.
#' @name utils_etape_a_jour
#' @keywords internal
#' @noRd
NULL

#' Empreinte stable d'une emprise (sans horodatage)
#' @param x Objet `sf`/`sfc`, ou NULL.
#' @return Chaine, ou NULL si non calculable.
#' @noRd
.etape_empreinte_emprise <- function(x) {
  if (is.null(x)) return(NULL)
  tryCatch({
    g <- sf::st_geometry(x)
    if (length(g) == 0L) return(NULL)
    rlang::hash(list(sf::st_as_binary(sf::st_union(g)),
                     sf::st_crs(g)$input))
  }, error = function(e) NULL)
}

#' Versions des paquets moteurs entrant dans une cle
#' @noRd
.etape_versions_moteurs <- function(paquets = c("foretaccess", "nemeton")) {
  stats::setNames(lapply(paquets, function(p) {
    tryCatch(as.character(utils::packageVersion(p)),
             error = function(e) "absent")
  }), paquets)
}

#' Fichier de cle d'une etape
#' @noRd
.etape_cle_fichier <- function(cache_dir, etape) {
  file.path(cache_dir, sprintf("etape_cle_%s.json", etape))
}

#' Cle d'une etape : empreinte des entrees + cles amont
#'
#' @param entrees Liste nommee des entrees (emprise, parametres, versions).
#'   Un element `NULL` ou de longueur 0 rend la cle non calculable.
#' @param amont Liste nommee des cles amont (chaines lues par
#'   [.etape_cle_amont()]) ; une cle amont absente rend la cle non calculable.
#' @return Chaine, ou NULL.
#' @noRd
.etape_cle <- function(entrees, amont = list()) {
  vide <- function(l) any(vapply(l, function(v) is.null(v) || length(v) == 0L,
                                 logical(1)))
  if (vide(entrees) || vide(amont)) return(NULL)
  rlang::hash(list(entrees = entrees, amont = amont))
}

#' Lit la cle et la date du dernier calcul reussi d'une etape
#' @return `list(cle, date)` ou NULL.
#' @noRd
.etape_lire_cle <- function(cache_dir, etape) {
  f <- .etape_cle_fichier(cache_dir, etape)
  if (!file.exists(f)) return(NULL)
  x <- tryCatch(jsonlite::read_json(f, simplifyVector = TRUE),
                error = function(e) NULL)
  if (!is.list(x) || is.null(x$cle) || !nzchar(x$cle)) return(NULL)
  x
}

#' Cle amont (chaine) d'une etape deja calculee, ou NULL
#' @noRd
.etape_cle_amont <- function(cache_dir, etape) {
  x <- .etape_lire_cle(cache_dir, etape)
  if (is.null(x)) NULL else x$cle
}

#' Ecrit la cle d'une etape (a appeler APRES un succes seulement)
#' @return Invisiblement TRUE/FALSE.
#' @noRd
.etape_ecrire_cle <- function(cache_dir, etape, cle) {
  if (is.null(cle)) {
    # Pas de cle calculable : l'ancienne ne dit plus rien de vrai.
    unlink(.etape_cle_fichier(cache_dir, etape))
    return(invisible(FALSE))
  }
  ok <- tryCatch({
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
    jsonlite::write_json(
      list(etape = etape, cle = cle, date = format(Sys.time(), "%Y-%m-%d %H:%M")),
      .etape_cle_fichier(cache_dir, etape), auto_unbox = TRUE)
    TRUE
  }, error = function(e) FALSE)
  invisible(ok)
}

#' Le resultat de l'etape est-il a jour pour cette cle ?
#'
#' @param cache_dir Dossier du resultat.
#' @param etape Identifiant d'etape.
#' @param cle Cle courante (NULL = non calculable -> pas a jour).
#' @param resultat_present Le resultat existe-t-il sur disque ?
#' @param forcer `TRUE` ignore les cles (case " Forcer ").
#' @return La date du calcul garde (chaine) si a jour, sinon NULL.
#' @noRd
.etape_a_jour <- function(cache_dir, etape, cle, resultat_present = TRUE,
                          forcer = FALSE) {
  if (isTRUE(forcer) || is.null(cle) || !isTRUE(resultat_present)) return(NULL)
  x <- .etape_lire_cle(cache_dir, etape)
  if (is.null(x) || !identical(x$cle, cle)) return(NULL)
  as.character(x$date %||% "?")
}
