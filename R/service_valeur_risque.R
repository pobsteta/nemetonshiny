#' Value & risk service (spec 076, lot 1)
#'
#' Application-side glue for the "Valeur & risque" tab. No business logic
#' lives here: the project inventory and the ledger flow package are read
#' from disk and handed to `nemeton::bilan_valeur_risque()`.
#'
#' @name service_valeur_risque_doc
#' @keywords internal
#' @noRd
NULL

#' Read the project's inventory tables (spec 076 section 7)
#'
#' Open format: CSV files in `<project>/valeur_risque/` (`inventaire_t1.csv`,
#' optional `inventaire_t0.csv`). A missing file gives `NULL`; the caller shows
#' a message instead of computing.
#'
#' @param projet Project list (`path`).
#' @return `list(t1 = data.frame or NULL, t0 = data.frame or NULL)`.
#' @noRd
lire_inventaire_valeur_risque <- function(projet) {
  dossier <- file.path(projet$path %||% "", "valeur_risque")
  lire <- function(nom) {
    f <- file.path(dossier, nom)
    if (!file.exists(f)) return(NULL)
    x <- tryCatch(utils::read.csv(f, stringsAsFactors = FALSE,
                                  fileEncoding = "UTF-8"),
                  error = function(e) NULL)
    if (is.data.frame(x) && "date_inventaire" %in% names(x)) {
      x$date_inventaire <- as.Date(x$date_inventaire)
    }
    x
  }
  list(t1 = lire("inventaire_t1.csv"), t0 = lire("inventaire_t0.csv"))
}

#' Path of the ledger flow package exported by sommieR, or NULL
#'
#' Transport is settled by mission 16: for now the package is looked up in
#' `<project>/sommier/` (a directory holding `datapackage.json`).
#'
#' @noRd
chemin_paquet_flux <- function(projet) {
  d <- file.path(projet$path %||% "", "sommier")
  if (file.exists(file.path(d, "datapackage.json"))) d else NULL
}

#' Reprise / NDP of each ledger entry, read back from the package
#' @return data.frame(id_flux, reprise, ndp) or NULL
#' @noRd
.vr_qualite_flux <- function(chemin) {
  if (is.null(chemin)) return(NULL)
  f <- get0("lire_paquet_flux", envir = asNamespace("nemeton"), inherits = FALSE)
  if (is.null(f)) return(NULL)
  p <- tryCatch(f(chemin), error = function(e) NULL)
  fl <- if (is.data.frame(p)) p else p$flux
  if (!is.data.frame(fl) || !all(c("id_flux", "reprise", "ndp") %in% names(fl))) {
    return(NULL)
  }
  data.frame(id_flux = fl$id_flux, reprise = as.logical(fl$reprise),
             ndp = as.integer(fl$ndp), stringsAsFactors = FALSE)
}

#' Single call point to `nemeton::bilan_valeur_risque()`
#'
#' @param projet Project list.
#' @param taux_proprietaire Owner rate (proportion per year) or `NULL`.
#' @param prix `data.frame(essence, prix_eur_m3)` or `NULL`.
#' @param statut_foret `"privee"`, `"publique"` or `NULL`.
#' @return The list of `bilan_valeur_risque()` plus `qualite_flux`.
#' @noRd
service_valeur_risque <- function(projet, taux_proprietaire = NULL, prix = NULL,
                                  statut_foret = NULL) {
  inv <- lire_inventaire_valeur_risque(projet)
  chemin <- chemin_paquet_flux(projet)
  args <- list(inventaire_t1 = inv$t1, inventaire_t0 = inv$t0, flux = chemin,
               taux_proprietaire = taux_proprietaire, prix = prix,
               statut_foret = statut_foret)
  if (is.null(inv$t0)) args$date_calcul <- Sys.Date()
  # Lookup a l'appel : la fonction n'existe pas encore dans tous les coeurs
  # publies (R CMD check refuse un `nemeton::` vers un objet absent).
  f <- get("bilan_valeur_risque", envir = asNamespace("nemeton"))
  res <- do.call(f, args)
  if (is.list(res) && is.null(res$qualite_flux)) {
    res$qualite_flux <- .vr_qualite_flux(chemin)
  }
  res
}

#' Funding status of the forest, from the origin of the P4 prices
#'
#' One source of truth (decision of the orchestrator): the origin of the P4
#' prices. Entered or absent prices do not count; mixed origins or none give
#' `NULL` (never guessed).
#' @noRd
.vr_statut_foret <- function(projet, codes) {
  t <- tryCatch(p4_prix_lire(projet, codes), error = function(e) NULL)
  if (!is.data.frame(t) || !"source" %in% names(t)) return(NULL)
  s <- unique(as.character(t$source))
  s <- s[s %in% c("foret_privee", "foret_publique")]
  if (length(s) != 1L) return(NULL)
  if (s == "foret_privee") "privee" else "publique"
}
