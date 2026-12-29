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

#' Exported nemeton function, resolved at run time
#'
#' Same pattern as `.video_coeur()`: the app stays loadable (and testable) with
#' a core that does not export the function yet.
#' @return The function, or `NULL`.
#' @noRd
.vr_coeur <- function(nom) {
  if (!requireNamespace("nemeton", quietly = TRUE)) return(NULL)
  if (!exists(nom, envir = asNamespace("nemeton"), inherits = FALSE)) return(NULL)
  get(nom, envir = asNamespace("nemeton"))
}

.vr_erreur <- function(classe, message) {
  stop(structure(class = c(classe, "error", "condition"),
                 list(message = message, call = NULL)))
}

# Dossier ou l'on range les inventaires importes (format ouvert : CSV).
.vr_dossier <- function(projet) file.path(projet$path %||% "", "valeur_risque")

.vr_lire_fichier <- function(projet, role) {
  f <- file.path(.vr_dossier(projet), sprintf("inventaire_%s.csv", role))
  if (!file.exists(f)) return(NULL)
  x <- tryCatch(utils::read.csv(f, stringsAsFactors = FALSE, fileEncoding = "UTF-8"),
                error = function(e) NULL)
  if (is.data.frame(x) && "date_inventaire" %in% names(x)) {
    x$date_inventaire <- as.Date(x$date_inventaire)
  }
  x
}

#' Inventory tables (spec 076 section 7) of the project
#'
#' Default source: the project's plot inventory (video inventory included),
#' converted by the core (mission 191). Alternative: a CSV imported in
#' `<project>/valeur_risque/inventaire_t{0,1}.csv`. The choice per inventory is
#' carried by `projet$vr_sources` (`t1`: placettes/fichier; `t0`:
#' aucun/placettes/fichier).
#'
#' @param projet Project list (`path`, `vr_sources`).
#' @return `list(t1 = data.frame or NULL, t0 = data.frame or NULL)`.
#' @noRd
lire_inventaire_valeur_risque <- function(projet) {
  src <- projet$vr_sources
  s1 <- src$t1 %||% "placettes"
  s0 <- src$t0 %||% "aucun"
  placettes <- NULL
  if ("placettes" %in% c(s1, s0)) placettes <- .vr_placettes(projet)
  pick <- function(s, role) {
    switch(s, placettes = placettes[[role]], fichier = .vr_lire_fichier(projet, role),
           NULL)
  }
  list(t1 = pick(s1, "t1"), t0 = pick(s0, "t0"),
       info = if (!is.null(placettes)) {
         list(a_verifier = placettes$a_verifier, ecartes = placettes$ecartes,
              campagnes = placettes$campagnes, dates = placettes$dates,
              tarif = placettes$tarif_utilise,
              avertissements = placettes$avertissements)
       })
}

# Cache de la lecture du GeoPackage : cle = chemin + date de modification.
.vr_cache <- new.env(parent = emptyenv())

#' UGF of the project with their surface (ha), from the tenements of the UG model
#'
#' Same source as `domain_ug.R`: `projet$tenements` (`ug_id`, `surface_m2`).
#' Nothing is recomputed from geometry. `NULL` if the project has no tenements
#' (the core then reads layer `ugf` of the GeoPackage).
#' @noRd
.vr_ugf_projet <- function(projet) {
  tn <- projet$tenements
  if (!is.data.frame(tn) || !all(c("ug_id", "surface_m2") %in% names(tn))) return(NULL)
  tn <- as.data.frame(tn)[, c("ug_id", "surface_m2")]
  tn <- tn[!is.na(tn$ug_id) & !is.na(tn$surface_m2), , drop = FALSE]
  if (!nrow(tn)) return(NULL)
  s <- tapply(tn$surface_m2, tn$ug_id, sum)
  data.frame(id_ugf = names(s), surface_ugf_ha = as.numeric(s) / 10000,
             stringsAsFactors = FALSE)
}

#' SER of the project: majority SER of its tenements (as the Marculus tariffs)
#' @return A SER code, or `NULL` (the core then falls back to GRECO, then France).
#' @noRd
.vr_ser_projet <- function(projet) {
  maj <- function(s) {
    s <- s[!is.na(s) & nzchar(s)]
    if (length(s)) names(sort(table(s), decreasing = TRUE))[1] else NULL
  }
  # 1) cache du projet (ensure_ugf_ser(), R/service_production_ifn.R)
  f <- file.path(projet$path %||% "", "data", "ugf_ser.rds")
  if (file.exists(f)) {
    c1 <- tryCatch(readRDS(f), error = function(e) NULL)
    if (is.data.frame(c1) && "ser" %in% names(c1)) {
      r <- maj(as.character(c1$ser))
      if (!is.null(r)) return(r)
    }
  }
  # 2) sinon localiser_ser() du coeur
  loc <- .vr_coeur("localiser_ser")
  g <- projet$tenements
  if (is.null(loc) || !inherits(g, "sf")) return(NULL)
  tryCatch({
    s <- loc(sf::st_transform(g, 2154))$ser
    s <- s[!is.na(s)]
    if (length(s)) names(sort(table(s), decreasing = TRUE))[1] else NULL
  }, error = function(e) NULL)
}

#' Fingerprint of the tenements (ids, surfaces, geometry) for the cache key
#' @noRd
.vr_empreinte_tenements <- function(projet) {
  tn <- projet$tenements
  if (!is.data.frame(tn)) return("sans_tenements")
  rlang::hash(list(as.data.frame(tn)[intersect(c("ug_id", "surface_m2"), names(tn))],
                   if (inherits(tn, "sf")) sf::st_as_binary(sf::st_geometry(tn))))
}

#' GeoPackage handed to the core, with the tenements as layer `ugf`
#'
#' The user's `field_data.gpkg` is NEVER modified: when it has no `ugf` layer
#' and the project carries the tenements geometry, a copy is made in a temporary
#' file and the layer is added there, so the core can join the plots spatially.
#' @return Path of the GeoPackage to read (the original if nothing to add).
#' @noRd
.vr_gpkg_avec_ugf <- function(projet, gpkg) {
  tn <- projet$tenements
  if (!inherits(tn, "sf") || !all(c("ug_id", "surface_m2") %in% names(tn))) return(gpkg)
  # Projet sans inventaire de terrain : rien a lire (et pas d'avis de `sf`).
  if (!file.exists(gpkg)) return(gpkg)
  couches <- tryCatch(sf::st_layers(gpkg)$name, error = function(e) character(0))
  if ("ugf" %in% couches) return(gpkg)
  copie <- tempfile("field_data_ugf_", fileext = ".gpkg")
  if (!isTRUE(file.copy(gpkg, copie))) return(gpkg)
  ok <- tryCatch({
    sf::st_write(tn[, c("ug_id", "surface_m2")], copie, layer = "ugf", quiet = TRUE)
    TRUE
  }, error = function(e) FALSE)
  if (ok) copie else { unlink(copie); gpkg }
}

#' Run `code(gpkg)` with the tenements added, then delete the temporary copy
#' @noRd
.vr_avec_gpkg_ugf <- function(projet, gpkg, code) {
  g <- .vr_gpkg_avec_ugf(projet, gpkg)
  if (!identical(g, gpkg)) on.exit(unlink(g), add = TRUE)
  code(g)
}

#' Run an expression, collecting the warnings of the core by condition class
#' @return `list(valeur, avertissements)`; each warning is `list(classes, message)`.
#' @noRd
.vr_collecter <- function(expr) {
  av <- list()
  val <- withCallingHandlers(expr, warning = function(w) {
    av[[length(av) + 1L]] <<- list(classes = class(w), message = conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  list(valeur = val, avertissements = av)
}

#' Plot inventory of the project, converted by the core
#'
#' `nemeton::inventaire_depuis_projet()` on `<project>/data/field_data.gpkg`;
#' UGF from the project when they carry `id_ugf` and `surface_ugf_ha`; tariff =
#' IFN reference Schaeffer by species and SER (`tarif_schaeffer_ifn()`).
#' `projet$vr_campagnes` (`t0`, `t1`) chooses the campaigns (default: the core's).
#' The cache key holds the file, the tenements fingerprint and the campaigns.
#' @noRd
.vr_placettes <- function(projet) {
  f <- .vr_coeur("inventaire_depuis_projet")
  if (is.null(f)) {
    .vr_erreur("vr_inventaire_coeur_absent",
               "nemeton::inventaire_depuis_projet() is not available")
  }
  gpkg <- file.path(projet$path %||% "", "data", "field_data.gpkg")
  camp <- projet$vr_campagnes
  cle <- paste(gpkg, format(file.mtime(gpkg), "%Y%m%d%H%M%OS3"),
               .vr_empreinte_tenements(projet),
               paste(format(camp$t0 %||% ""), format(camp$t1 %||% ""), sep = "|"))
  if (!is.null(.vr_cache[[cle]])) return(.vr_cache[[cle]])
  ugf <- .vr_ugf_projet(projet)
  ft <- .vr_coeur("tarif_schaeffer_ifn")
  ser <- .vr_ser_projet(projet)
  tarif <- if (!is.null(ft)) ft(ser = ser) else NULL
  args <- list(ugf = ugf, tarif = tarif)
  if (!is.null(camp$t0)) args$campagne_t0 <- camp$t0
  if (!is.null(camp$t1)) args$campagne_t1 <- camp$t1
  # La copie temporaire (couche ugf) est supprimee des que le coeur a lu.
  col <- .vr_avec_gpkg_ugf(projet, gpkg, function(g) {
    .vr_collecter(do.call(f, c(list(projet = g), args)))
  })
  res <- col$valeur
  res$avertissements <- col$avertissements
  res$tarif_utilise <- list(niveau = if (is.null(ser)) "cascade" else "SER", ser = ser)
  .vr_cache[[cle]] <- res
  res
}

#' Import a CSV inventory into the project, validated by the core
#'
#' The module does not validate the content: the core does, when it exports a
#' validator; otherwise the file is stored as is and the core rejects it at
#' computation time.
#' @return `TRUE` if stored, `FALSE` if refused.
#' @noRd
importer_inventaire_valeur_risque <- function(projet, chemin, role = "t1") {
  if (!role %in% c("t0", "t1") || !file.exists(chemin)) return(FALSE)
  x <- tryCatch(utils::read.csv(chemin, stringsAsFactors = FALSE,
                                fileEncoding = "UTF-8"), error = function(e) NULL)
  if (!is.data.frame(x) || !nrow(x)) return(FALSE)
  v <- .vr_coeur("valider_inventaire_vr")
  if (is.null(v)) {   # jamais de CSV range sans validation du coeur
    return(structure(FALSE, cause = "coeur_absent"))
  }
  cond <- NULL
  ok <- tryCatch({ v(x); TRUE }, error = function(e) {
    cond <<- list(classes = class(e), message = conditionMessage(e))
    FALSE
  })
  if (!ok) return(structure(FALSE, cause = "invalide", condition = cond))
  dossier <- .vr_dossier(projet)
  dir.create(dossier, recursive = TRUE, showWarnings = FALSE)
  isTRUE(file.copy(chemin, file.path(dossier, sprintf("inventaire_%s.csv", role)),
                   overwrite = TRUE))
}

#' Path of the ledger flow package exported by sommieR, or NULL
#'
#' Single entry point. The package is looked up in `<project>/sommier/` (a
#' directory holding `datapackage.json`), whether dropped there by hand
#' (transport A) or put there by [importer_paquet_flux()] (transport B).
#'
#' @noRd
chemin_paquet_flux <- function(projet) {
  d <- file.path(projet$path %||% "", "sommier")
  if (file.exists(file.path(d, "datapackage.json"))) d else NULL
}

#' Import a sommieR flow package (.zip) into `<project>/sommier/`
#'
#' The archive is extracted in a staging directory next to the target,
#' validated by `nemeton::lire_paquet_flux()`, and only then replaces the
#' previous package (rename; the previous package is kept as a backup until the
#' swap succeeded). An invalid package changes nothing.
#'
#' The decompressed size is capped (`sum(unzip(list = TRUE)$Length)`, option
#' `nemetonshiny.sommier_max_mo`, 200 MB by default, provisional value to be
#' fixed after the first real sommieR export); macOS entries (`__MACOSX/`,
#' `._*`) are ignored, not refused. Warnings raised by the core while reading
#' the package are collected and returned in attribute `avertissements`.
#'
#' @param projet Project list (`path`).
#' @param zip Path to the `.zip`, or to a dropped directory holding the package
#'   (same validation, same safe replacement).
#' @return `TRUE` (with attribute `avertissements`, a character vector) when
#'   imported; otherwise `FALSE` with attribute `cause` in
#'   `"coeur_absent"`, `"zip"`, `"taille"`, `"invalide"`, `"ecriture"`.
#' @noRd
importer_paquet_flux <- function(projet, zip) {
  ko <- function(cause) structure(FALSE, cause = cause)
  racine <- projet$path %||% ""
  if (!nzchar(racine) || !dir.exists(racine) || !file.exists(zip)) return(ko("zip"))
  lire <- .vr_coeur("lire_paquet_flux")
  if (is.null(lire)) return(ko("coeur_absent"))  # jamais de paquet range sans validation
  # Un dossier depose : meme validation, meme remplacement sur (copie en staging)
  est_dossier <- dir.exists(zip)
  # Cause d'un refus de contenant : "dossier" ou "zip" (jamais "zip" pour un dossier)
  ko_contenant <- function() ko(if (est_dossier) "dossier" else "zip")
  if (est_dossier) {
    # Aucun lien symbolique suivi : un lien pourrait pointer hors du dossier depose
    tous <- list.files(zip, recursive = TRUE, all.files = TRUE, no.. = TRUE,
                       include.dirs = TRUE)
    liens <- Sys.readlink(c(zip, file.path(zip, tous)))
    if (any(!is.na(liens) & nzchar(liens))) return(ko("lien_symbolique"))
  }
  liste <- if (est_dossier) {
    fs <- list.files(zip, recursive = TRUE, all.files = TRUE, no.. = TRUE)
    data.frame(Name = fs, Length = file.size(file.path(zip, fs)), stringsAsFactors = FALSE)
  } else {
    tryCatch(utils::unzip(zip, list = TRUE), error = function(e) NULL)
  }
  noms_tous <- if (is.null(liste)) NULL else liste$Name
  # Archive refaite sous macOS : __MACOSX/ et ._* ignores, pas refuses
  garde <- !is.null(liste) & !(grepl("(^|/)__MACOSX(/|$)", noms_tous) |
                                 grepl("(^|/)[.]_[^/]*$", noms_tous))
  noms <- if (is.null(liste)) NULL else noms_tous[garde]
  # Refus d'une archive qui sortirait du dossier (zip-slip, chemins absolus)
  if (is.null(noms) || !length(noms) ||
      any(grepl("(^|/)[.][.](/|$)|^/|^[A-Za-z]:|[\\]", noms))) return(ko_contenant())
  # Plafond de taille decompressee, avant toute ecriture
  max_mo <- suppressWarnings(as.numeric(getOption("nemetonshiny.sommier_max_mo", 200)))
  if (length(max_mo) != 1L || is.na(max_mo) || max_mo <= 0) max_mo <- 200
  if (sum(as.numeric(liste$Length[garde]), na.rm = TRUE) > max_mo * 1024^2) {
    return(ko("taille"))
  }
  cible <- file.path(racine, "sommier")
  stage <- tempfile(".sommier_import_", tmpdir = racine)
  sauve <- paste0(cible, ".sauvegarde_", format(Sys.time(), "%Y%m%d%H%M%S"))
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  dir.create(stage)
  ok <- tryCatch({
    if (est_dossier) {
      for (n in noms) {
        dir.create(dirname(file.path(stage, n)), recursive = TRUE, showWarnings = FALSE)
        if (!isTRUE(file.copy(file.path(zip, n), file.path(stage, n)))) stop("copie")
      }
    } else {
      utils::unzip(zip, files = noms, exdir = stage)
    }
    TRUE
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!ok) return(ko_contenant())
  # Le paquet est a la racine de l'archive, ou dans un unique sous-dossier
  paquet <- stage
  if (!file.exists(file.path(stage, "datapackage.json"))) {
    sous <- list.dirs(stage, recursive = FALSE)
    if (length(sous) == 1L && file.exists(file.path(sous, "datapackage.json"))) {
      paquet <- sous
    } else {
      return(ko("invalide"))
    }
  }
  avertissements <- character()
  conditions <- list()
  cond <- NULL
  valide <- tryCatch(
    withCallingHandlers({ lire(paquet); TRUE },
      warning = function(w) {
        avertissements <<- c(avertissements, conditionMessage(w))
        conditions[[length(conditions) + 1L]] <<-
          list(classes = class(w), message = conditionMessage(w))
        invokeRestart("muffleWarning")
      }),
    error = function(e) {
      cond <<- list(classes = class(e), message = conditionMessage(e))
      FALSE
    })
  if (!valide) return(structure(FALSE, cause = "invalide", condition = cond))
  avait <- dir.exists(cible)
  if (avait && !isTRUE(file.rename(cible, sauve))) return(ko("ecriture"))
  if (!isTRUE(file.rename(paquet, cible))) {
    if (avait) file.rename(sauve, cible)       # on remet l'ancien paquet
    return(ko("ecriture"))
  }
  if (avait) unlink(sauve, recursive = TRUE)   # reussite : la sauvegarde ne sert plus
  structure(TRUE, avertissements = unique(avertissements), conditions = conditions)
}

#' Remove staging directories left by an interrupted sommier import
#'
#' Only `.sommier_import_*` directories directly under the project folder and
#' older than `age_min` seconds (default 10 min, so a live import in another
#' session is spared).
#' @return Number of directories removed.
#' @noRd
nettoyer_imports_sommier <- function(projet, age_min = 600) {
  racine <- projet$path %||% ""
  if (!nzchar(racine) || !dir.exists(racine)) return(0L)
  d <- list.files(racine, "^[.]sommier_import_", all.files = TRUE,
                  full.names = TRUE, include.dirs = TRUE)
  d <- d[dir.exists(d)]
  vieux <- d[vapply(d, function(x) {
    t <- file.mtime(x)
    !is.na(t) && as.numeric(difftime(Sys.time(), t, units = "secs")) >= age_min
  }, logical(1))]
  for (x in vieux) unlink(x, recursive = TRUE)
  length(vieux)
}

#' Reprise / NDP of each ledger entry, from the package already read
#' (the package is read once, by `.vr_lire_paquet()`)
#' @return data.frame(id_flux, reprise, ndp) or NULL
#' @noRd
.vr_qualite_flux <- function(paquet) {
  if (is.null(paquet)) return(NULL)
  fl <- if (is.data.frame(paquet)) paquet else paquet$flux
  if (!is.data.frame(fl) || !all(c("id_flux", "reprise", "ndp") %in% names(fl))) {
    return(NULL)
  }
  data.frame(id_flux = fl$id_flux, reprise = as.logical(fl$reprise),
             ndp = as.integer(fl$ndp), stringsAsFactors = FALSE)
}

#' Read the flux package once, collecting every warning of the core
#'
#' The result is passed to `bilan_valeur_risque()` (which accepts the result of
#' `lire_paquet_flux()`), so the package is read a single time and no warning
#' reaches the R console.
#' @return `list(paquet, avertissements)`; `paquet` is `NULL` when there is no
#'   package or the core cannot read it (the core then reports it itself, from
#'   the path).
#' @noRd
.vr_lire_paquet <- function(chemin) {
  vide <- list(paquet = NULL, avertissements = list())
  if (is.null(chemin)) return(vide)
  f <- .vr_coeur("lire_paquet_flux")
  if (is.null(f)) return(vide)
  col <- tryCatch(.vr_collecter(f(chemin)), error = function(e) NULL)
  if (is.null(col)) return(vide)
  list(paquet = col$valeur, avertissements = col$avertissements)
}

#' Calculation date of a single-inventory balance
#'
#' 31 December of the last year covered by the core's deflator
#' (`nemeton::lire_deflateur_ipc()`), read from the core, never hard-coded; it
#' makes the `sans_second_inventaire` case reachable. Falls back to today when
#' the core cannot tell.
#' @noRd
.vr_date_calcul <- function() {
  f <- .vr_coeur("lire_deflateur_ipc")
  an <- if (is.null(f)) NULL else tryCatch(max(as.integer(f()$annee), na.rm = TRUE),
                                          error = function(e) NULL, warning = function(w) NULL)
  if (is.null(an) || !is.finite(an)) return(Sys.Date())
  as.Date(sprintf("%d-12-31", an))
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
  lu <- .vr_lire_paquet(chemin)
  # Paquet deja lu : on le passe au coeur ; sinon (illisible) le chemin, le coeur
  # signale lui-meme l'erreur.
  args <- list(inventaire_t1 = inv$t1, inventaire_t0 = inv$t0,
               flux = if (is.null(lu$paquet)) chemin else lu$paquet,
               taux_proprietaire = taux_proprietaire, prix = prix,
               statut_foret = statut_foret)
  if (is.null(inv$t0)) args$date_calcul <- .vr_date_calcul()
  # Lookup a l'appel : la fonction n'existe pas encore dans tous les coeurs
  # publies (R CMD check refuse un `nemeton::` vers un objet absent).
  f <- .vr_coeur("bilan_valeur_risque")
  if (is.null(f)) {
    .vr_erreur("vr_coeur_absent",
               "nemeton::bilan_valeur_risque() is not available: update nemeton")
  }
  col <- .vr_collecter(do.call(f, args))
  res <- col$valeur
  if (is.list(res)) res$avertissements <- c(lu$avertissements, col$avertissements)
  if (is.list(res)) res$inventaire_info <- inv$info
  # Surfaces des inventaires, celles qui ont servi aux volumes (mission 333).
  if (is.list(res)) {
    surf <- function(d) if (all(c("id_ugf", "surface_ugf_ha") %in% names(d))) {
      unique(as.data.frame(d)[, c("id_ugf", "surface_ugf_ha")])
    }
    res$surfaces_ugf <- list(t0 = surf(inv$t0), t1 = surf(inv$t1))
  }
  if (is.list(res) && is.null(res$qualite_flux)) {
    res$qualite_flux <- .vr_qualite_flux(lu$paquet)
  }
  res
}

#' Single call point to `nemeton::production_valeur()` (spec 076, lot 2)
#'
#' Same inputs as [service_valeur_risque()]. The diameter-increment table and
#' the volume tariff are left `NULL` on purpose: the app has no source for them
#' yet (production from the IFN is lot 3) and never invents one.
#' @return The list of `production_valeur()` plus `avertissements` and
#'   `avec_sommier`.
#' @noRd
service_production_valeur <- function(projet, taux_proprietaire = NULL, prix = NULL,
                                      statut_foret = NULL) {
  f <- .vr_coeur("production_valeur")
  if (is.null(f)) {
    .vr_erreur("vr_coeur_absent",
               "nemeton::production_valeur() is not available: update nemeton")
  }
  inv <- lire_inventaire_valeur_risque(projet)
  chemin <- chemin_paquet_flux(projet)
  lu <- .vr_lire_paquet(chemin)
  args <- list(inventaire_t1 = inv$t1, inventaire_t0 = inv$t0,
               flux = if (is.null(lu$paquet)) chemin else lu$paquet,
               accroissement_diametre = NULL, tarif_volume = NULL,
               taux_proprietaire = taux_proprietaire, prix = prix,
               statut_foret = statut_foret)
  if (is.null(inv$t0)) args$date_calcul <- .vr_date_calcul()
  col <- .vr_collecter(do.call(f, args))
  res <- col$valeur
  if (is.list(res)) {
    res$avertissements <- c(lu$avertissements, col$avertissements)
    res$avec_sommier <- !is.null(chemin)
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

# ---------------------------------------------------------------------------
# Vue "Risque" (spec 076, lot 3, mission 257). Le service rassemble les
# entrees et appelle nemeton::risque_valeur() et nemeton::temps_rotation_capital() ;
# aucun calcul de risque ici.
# ---------------------------------------------------------------------------

#' SER of each unit of the project (cache `data/ugf_ser.rds` of the app)
#'
#' One code per unit, read from the cache written by [ensure_ugf_ser()]; a unit
#' missing from the cache takes the majority SER of the project
#' ([.vr_ser_projet()]), `NA` when none is known (never guessed).
#' @noRd
.vr_ser_par_ugf <- function(projet, ids) {
  f <- file.path(projet$path %||% "", "data", "ugf_ser.rds")
  c1 <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL) else NULL
  ser <- rep(NA_character_, length(ids))
  if (is.data.frame(c1) && all(c("ug_id", "ser") %in% names(c1))) {
    ser <- as.character(c1$ser[match(ids, as.character(c1$ug_id))])
  }
  if (anyNA(ser)) {
    d <- tryCatch(.vr_ser_projet(projet), error = function(e) NULL)
    if (!is.null(d)) ser[is.na(ser)] <- d
  }
  ser
}

#' UGF table handed to `risque_valeur()`
#'
#' Built from the P4 units of the project ([p4_calculer()]): identifier, vocation,
#' capital and gain actually used by P4, area, normalised risk scores R1 to R5
#' (the drought-and-health hazard reads `min(R3, R5)`), SER of the unit. A unit
#' without declared vocation is left out.
#' @param projet Project list (as [load_project()]).
#' @return A data.frame (column `signal_seulement` is for the display only and is
#'   removed before the call to the core), or `NULL` when no unit can be handed over.
#' @noRd
.vr_ugf_risque <- function(projet) {
  p4 <- tryCatch(p4_calculer(projet), error = function(e) NULL)
  u <- p4$units
  if (!is.data.frame(u) || !all(c("p4_capital", "p4_gain_valeur") %in% names(u))) return(NULL)
  u <- u[!is.na(u$vocation), , drop = FALSE]
  if (!nrow(u)) return(NULL)
  out <- data.frame(id_ugf = as.character(u$ug_id), vocation = as.character(u$vocation),
                    capital = as.numeric(u$p4_capital), gain_valeur = as.numeric(u$p4_gain_valeur),
                    surface_ha = as.numeric(u$surface_ha), stringsAsFactors = FALSE)
  for (k in paste0("R", 1:5, "_norm")) {
    if (k %in% names(u)) out[[k]] <- as.numeric(u[[k]])
    else if (!identical(k, "R5_norm")) out[[k]] <- NA_real_
  }
  if ("species" %in% names(u)) out$essence <- as.character(u$species)
  out$ser <- .vr_ser_par_ugf(projet, out$id_ugf)
  # Garde-fou de P4 (spec 072 par. 4) : "signal seulement" sous NDP 3 ; NA = signal.
  out$signal_seulement <- if ("p4_signal_seulement" %in% names(u)) {
    u$p4_signal_seulement %in% TRUE | is.na(u$p4_signal_seulement)
  } else rep(TRUE, nrow(out))
  out
}

#' Loader of the IFN tables of the core (indirection for the tests)
#' @param nom `"ifn_mortalite"` or `"ifn_accroissement_diametre"`.
#' @return A function.
#' @noRd
.vr_ifn_fn <- function(nom) getExportedValue("nemeton", nom)

.vr_ifn_cache <- function(projet) file.path(projet$path %||% "", "data", "ifn_tables.rds")

.vr_nemeton_version <- function() as.character(utils::packageVersion("nemeton"))

#' IFN tables cached in the project (read only, never downloads)
#'
#' The cache is valid for the installed version of nemeton only: another version
#' may compute other tables, so the cache is then ignored.
#' @return A list `mortalite`, `accroissement`, `version` (all `NULL` without cache).
#' @noRd
.vr_ifn_tables <- function(projet) {
  vide <- list(mortalite = NULL, accroissement = NULL, version = NULL, perime = NULL)
  f <- .vr_ifn_cache(projet)
  if (!file.exists(f)) return(vide)
  x <- tryCatch(readRDS(f), error = function(e) NULL)
  if (!is.list(x)) return(vide)
  if (!identical(x$version, tryCatch(.vr_nemeton_version(), error = function(e) NA))) {
    vide$perime <- as.character(x$version %||% NA)[1]    # cache d'une autre version : dit, pas utilise
    return(vide)
  }
  x
}

#' One-line label of the IFN cached in the project (Paris time)
#'
#' @param ifn Result of `.vr_ifn_tables()`.
#' @param i18n i18n object.
#' @return A character string, or `NULL` when no usable cache.
#' @noRd
.vr_ifn_libelle <- function(ifn, i18n) {
  if (is.null(ifn$mortalite) && is.null(ifn$accroissement)) return(NULL)
  paris <- function(x, f) {
    if (is.null(x) || length(x) != 1L || is.na(x)) return(NA_character_)
    format(as.POSIXct(x), f, tz = "Europe/Paris")
  }
  camp <- if (length(ifn$campagne) == 1L && !is.na(ifn$campagne)) as.character(ifn$campagne) else NA_character_
  arch <- paris(ifn$date_archive, "%d/%m/%Y")
  charge <- paris(ifn$charge_le, "%d/%m/%Y %H:%M")
  if (is.na(arch) && is.na(charge)) return(i18n$t("vr_ri_ifn_charge_ancien"))
  sprintf(i18n$t("vr_ri_ifn_charge"), if (is.na(arch)) "?" else arch, if (is.na(camp)) "?" else camp,
          if (is.na(charge)) "?" else charge)
}

#' Load the IFN through the core and cache the result in the project
#'
#' Explicit user action only (heavy download). The core reads the IFN export
#' itself: `nemeton::ifn_mortalite()` and `nemeton::ifn_accroissement_diametre()`.
#' An error is never hidden: it comes back as `erreur` (`raison`
#' `ifn_lecture_echec` and the core message).
#' @param projet Project list.
#' @return A list `ok`, `erreur` (`NULL` or `list(raison, message)`), `tables`.
#' @noRd
service_ifn_charger <- function(projet) {
  run <- function(nom) tryCatch(list(v = suppressWarnings(.vr_ifn_fn(nom)())),
                                error = function(e) list(e = conditionMessage(e)))
  m <- run("ifn_mortalite")
  a <- run("ifn_accroissement_diametre")
  if (!is.null(m$e) || !is.null(a$e)) {
    msg <- paste(c(if (!is.null(m$e)) paste0("ifn_mortalite: ", m$e),
                   if (!is.null(a$e)) paste0("ifn_accroissement_diametre: ", a$e)), collapse = " ; ")
    return(list(ok = FALSE, erreur = list(raison = "ifn_lecture_echec", message = msg), tables = NULL))
  }
  # Ce que le coeur dit de l'archive lue (attributs `ifn_*`, nemeton >= 2026.12.22) ; la date du
  # chargement dans le projet est a part (`charge_le`). `hors_ligne` n'est pas expose par le coeur.
  at <- function(nom) { x <- attr(m$v, nom, exact = TRUE); if (is.null(x)) NA else x }
  tab <- list(mortalite = m$v, accroissement = a$v, version = .vr_nemeton_version(),
              charge_le = Sys.time(), campagne = at("ifn_campagne"),
              millesime = at("ifn_millesime"), date_archive = at("ifn_date"))
  f <- .vr_ifn_cache(projet)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  saved <- tryCatch({ saveRDS(tab, f); TRUE }, error = function(e) FALSE)
  list(ok = TRUE, erreur = NULL, tables = tab, en_cache = saved)
}

#' Volume inputs of the core from the real production of the project (mission 265)
#'
#' Adds to the UGF table `volume_m3_ha` (volume of the last inventory of the UGF over its area) and
#' `production_m3_ha_an` (growth in volume of the UGF as the production gives it: the measured net
#' growth in measure mode, the reference growth in reference mode; `delta_volume_m3_ha_an` of the
#' production, summed over the rows of `par_classe` when `par_ugf` lacks it). Nothing is invented: a UGF the production does not cover stays `NA`, and the core
#' then names the reason (`volume_capital_absent`, `production_volume_absente`).
#' @param ugf Data frame of the UGF handed to the core (`id_ugf`, `surface_ha`).
#' @param production Result of [service_production_valeur()] or `NULL`.
#' @return `ugf` with the two columns.
#' @noRd
.vr_volume_entrees <- function(ugf, production = NULL) {
  n <- nrow(ugf)
  ugf$volume_m3_ha <- rep(NA_real_, n)
  ugf$production_m3_ha_an <- rep(NA_real_, n)
  if (is.null(production)) return(ugf)
  ids <- as.character(ugf$id_ugf)
  pu <- production$par_ugf
  surf <- stats::setNames(as.numeric(ugf$surface_ha), ids)
  if (is.data.frame(pu) && all(c("id_ugf", "surface_ugf_ha") %in% names(pu))) {
    sp <- stats::setNames(as.numeric(pu$surface_ugf_ha), as.character(pu$id_ugf))
    k <- intersect(ids, names(sp)); surf[k] <- sp[k]
  }
  cap <- production$capital$par_classe
  if (is.data.frame(cap) && all(c("id_ugf", "volume_m3") %in% names(cap)) && !all(is.na(cap$id_ugf))) {
    if ("inventaire" %in% names(cap)) {
      der <- if ("t1" %in% cap$inventaire) "t1" else utils::tail(unique(cap$inventaire), 1L)
      cap <- cap[cap$inventaire %in% der, , drop = FALSE]
    }
    for (i in seq_len(n)) {
      d <- cap[as.character(cap$id_ugf) %in% ids[i], , drop = FALSE]
      if (nrow(d) && !is.na(surf[ids[i]]) && surf[ids[i]] > 0 && !anyNA(d$volume_m3)) {
        ugf$volume_m3_ha[i] <- sum(d$volume_m3) / surf[ids[i]]
      }
    }
  }
  if (is.data.frame(pu) && all(c("id_ugf", "delta_volume_m3_ha_an") %in% names(pu))) {
    m <- match(ids, as.character(pu$id_ugf))
    ugf$production_m3_ha_an <- as.numeric(pu$delta_volume_m3_ha_an)[m]
  } else {
    # Mode reference : `par_ugf` n'a pas la colonne ; le coeur repartit l'accroissement de reference par ligne
    # de `par_classe` (deja divise par la surface de l'UGF) : la somme des lignes est celle de l'UGF.
    # Une ligne NA rend l'UGF NA, jamais 0.
    pc <- production$par_classe
    if (is.data.frame(pc) && all(c("id_ugf", "delta_volume_m3_ha_an") %in% names(pc))) {
      for (i in seq_len(n)) {
        d <- pc[as.character(pc$id_ugf) %in% ids[i], , drop = FALSE]
        if (nrow(d) && !anyNA(d$delta_volume_m3_ha_an)) ugf$production_m3_ha_an[i] <- sum(d$delta_volume_m3_ha_an)
      }
    }
  }
  ugf
}

#' Risk view of a project: `risque_valeur()` and `temps_rotation_capital()`
#'
#' The owner rate, the funding status and the P4 overrides of the project are
#' handed to the core, so the decision follows the settings of the balance.
#'
#' @param projet Project list.
#' @param bilan Result of [service_valeur_risque()] (its losses feed the core), or `NULL`.
#' @param taux_proprietaire,statut_foret As for [service_valeur_risque()].
#' @param ifn_erreur `NULL` or `list(raison, message)` of the last IFN loading failure.
#' @param production Result of [service_production_valeur()] or `NULL`: it gives the volume inputs of
#'   the core (`volume_m3_ha`, `production_m3_ha_an` per UGF, see [.vr_volume_entrees()]).
#' @return A list: `risque`, `rotation` (named list by UGF; a failed UGF holds
#'   `NULL`), `blocs` ([service_rotation_blocs()]), `rotation_echecs`, `ugf`, `source_accroissement`, `ifn_erreur`,
#'   `avertissements`.
#' @noRd
service_risque_valeur <- function(projet, bilan = NULL, taux_proprietaire = NULL,
                                  statut_foret = NULL, ifn_erreur = NULL, production = NULL) {
  f <- .vr_coeur("risque_valeur"); g <- .vr_coeur("temps_rotation_capital")
  if (is.null(f) || is.null(g)) {
    .vr_erreur("vr_coeur_absent", "nemeton::risque_valeur() is not available: update nemeton")
  }
  ugf_aff <- .vr_ugf_risque(projet)
  if (is.null(ugf_aff)) .vr_erreur("vr_risque_sans_ugf", "no unit can be handed to risque_valeur()")
  signal <- stats::setNames(ugf_aff$signal_seulement %||% rep(TRUE, nrow(ugf_aff)), ugf_aff$id_ugf)
  ugf <- .vr_volume_entrees(ugf_aff[setdiff(names(ugf_aff), "signal_seulement")], production)
  ifn <- .vr_ifn_tables(projet)
  lu <- .vr_lire_paquet(chemin_paquet_flux(projet))
  sur <- projet$metadata$p4_parametres
  parametres <- if (!is.null(sur) && length(sur)) list(p4 = sur) else NULL
  args <- list(ugf = ugf, mortalite = ifn$mortalite, bilan = bilan, parametres = parametres,
               taux_proprietaire = taux_proprietaire, statut_foret = statut_foret)
  if (!is.null(lu$paquet)) args$sinistres <- lu$paquet
  col <- .vr_collecter(do.call(f, args))
  rot <- list(); echecs <- character(); msgs <- character()
  av <- c(lu$avertissements, col$avertissements)
  for (i in seq_len(nrow(ugf))) {
    id <- ugf$id_ugf[i]
    r <- tryCatch(.vr_collecter(g(ugf[i, , drop = FALSE], mortalite = ifn$mortalite,
                                  accroissement_diametre = ifn$accroissement,
                                  parametres = parametres)),
                  error = function(e) e)
    if (inherits(r, "error")) { echecs <- c(echecs, id); msgs[id] <- conditionMessage(r); rot[id] <- list(NULL) }
    else { rot[[id]] <- r$valeur; av <- c(av, r$avertissements) }
  }
  src <- if (is.data.frame(ifn$accroissement) && "source" %in% names(ifn$accroissement)) {
    unique(as.character(ifn$accroissement$source))
  } else character(0)
  blocs <- service_rotation_blocs(projet, ugf, rot)
  list(risque = col$valeur, rotation = rot, rotation_echecs = echecs, ugf = ugf, blocs = blocs,
       p4_surcharge = sur, taux_proprietaire = taux_proprietaire, statut_foret = statut_foret,
       rotation_messages = msgs, signal_seulement = signal, source_accroissement = src,
       ifn_erreur = ifn_erreur, ifn_version = ifn$version, ifn_perime = ifn$perime,
       avertissements = av)
}
