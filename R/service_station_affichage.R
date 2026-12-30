# Couches d'AFFICHAGE de la station (mission 326, ADR 0007 decisions 5 bis et 14).
#
# `type_station.tif` du livrable actif et les habitats CarHab sont montres sur la carte,
# pour lecture seule. Ni l'un ni l'autre n'entre dans un calcul : l'effet de la
# gestion et les indicateurs ne les lisent pas (verrou : test-station_affichage.R).
# CarHab : couche WFS d'affichage de la Geoplateforme IGN, mise en cache DANS le
# projet ; hors ligne ou service en panne, un message, jamais une erreur.

CARHAB_TYPENAME <- "Carhab_habitat:habitats_carhab"
CARHAB_LICENCE <- "Licence Ouverte (Etalab)"
CARHAB_PAGES_MAX <- 20L
CARHAB_FICHE_DATE <- "2025-06-01"
CARHAB_SOURCE <- "Geoplateforme IGN (CarHab)"

#' URL d'une page WFS CarHab (affichage)
#' @param bbox `c(xmin, ymin, xmax, ymax)` en Lambert-93.
#' @noRd
.carhab_url <- function(bbox, start = 0L, count = 500L) {
  bbox <- unname(as.numeric(bbox))
  poly <- sprintf("POLYGON((%s))", paste(c(
    sprintf("%.0f %.0f", bbox[1], bbox[2]), sprintf("%.0f %.0f", bbox[3], bbox[2]),
    sprintf("%.0f %.0f", bbox[3], bbox[4]), sprintf("%.0f %.0f", bbox[1], bbox[4]),
    sprintf("%.0f %.0f", bbox[1], bbox[2])), collapse = ","))
  cql <- sprintf("INTERSECTS(geom,SRID=2154;%s)", poly)
  paste0("https://data.geopf.fr/wfs/ows?SERVICE=WFS&VERSION=2.0.0&REQUEST=GetFeature",
         "&TYPENAMES=", CARHAB_TYPENAME, "&SRSNAME=EPSG:2154",
         "&SORTBY=id_polygone_carhab&COUNT=", as.integer(count),
         "&STARTINDEX=", as.integer(start),
         "&CQL_FILTER=", utils::URLencode(cql, reserved = TRUE))
}

#' Chemins du cache CarHab dans le projet
#' @noRd
.carhab_cache <- function(project_path) {
  d <- file.path(project_path, "station", "affichage")
  list(dir = d, geo = file.path(d, "carhab.geojson"), meta = file.path(d, "carhab.json"))
}

#' Legende des types (`legende_types.csv`, separateur `;`) : data.frame id/type, ou NULL
#' @noRd
.lire_legende_types <- function(dossier) {
  f <- file.path(dossier, "legende_types.csv")
  if (!file.exists(f)) return(NULL)
  l <- tryCatch(utils::read.csv2(f, stringsAsFactors = FALSE, fileEncoding = "UTF-8"),
                error = function(e) NULL)
  if (is.null(l) || !all(c("id", "type") %in% names(l))) return(NULL)
  l
}

#' Couche `type_station.tif` du livrable actif
#'
#' @return `list(ok = TRUE, raster, codes, libelles, res)` ou `list(ok = FALSE, raison)`
#'   avec `raison` parmi `"pas_de_livrable"`, `"pas_de_types"`, `"illisible"`.
#'   `libelles` : un par code, ou `NULL` (legende absente : repli sur les codes).
#' @noRd
station_types_couche <- function(project_path) {
  res <- if (is.null(project_path)) NULL else livrable_station_actif(project_path)
  if (is.null(res)) return(list(ok = FALSE, raison = "pas_de_livrable"))
  f <- file.path(res$dossier, "type_station.tif")
  if (!file.exists(f)) {
    ancien <- file.exists(file.path(res$dossier, "types.tif"))
    return(list(ok = FALSE, raison = if (ancien) "types_ancien_nom" else "pas_de_types"))
  }
  r <- tryCatch(terra::rast(f)[[1]], error = function(e) NULL)
  if (is.null(r)) return(list(ok = FALSE, raison = "illisible"))
  codes <- sort(stats::na.omit(unique(as.integer(terra::values(r)))))
  leg <- .lire_legende_types(res$dossier)
  libelles <- if (is.null(leg)) NULL else {
    m <- leg$type[match(codes, leg$id)]
    ifelse(is.na(m), as.character(codes), m)
  }
  list(ok = TRUE, raster = r, codes = codes, libelles = libelles, res = res)
}

#' Couche `type_peuplement.tif` (bande 1 : le type) du livrable de typopeuplement
#'
#' Legende : `correspondance_types.csv` (virgule ; `valeur`, `code`, `libelle`).
#' @noRd
station_types_peuplement_couche <- function(project_path) {
  res <- if (is.null(project_path)) NULL else livrable_peuplement_actif(project_path)
  if (is.null(res)) return(list(ok = FALSE, raison = "pas_de_peuplement"))
  f <- file.path(res$dossier, "type_peuplement.tif")
  if (!file.exists(f)) {
    return(list(ok = FALSE, raison = "pas_de_types_peuplement"))
  }
  r <- tryCatch(terra::rast(f), error = function(e) NULL)
  if (is.null(r)) return(list(ok = FALSE, raison = "illisible"))
  # La bande `type` par son nom ; la premiere seulement si elle est seule.
  if ("type" %in% names(r)) r <- r[["type"]]
  else if (terra::nlyr(r) > 1L) return(list(ok = FALSE, raison = "pas_de_couche"))
  codes <- sort(stats::na.omit(unique(as.integer(terra::values(r)))))
  if (!length(codes)) return(list(ok = FALSE, raison = "pas_de_couche"))
  l <- file.path(res$dossier, "correspondance_types.csv")
  leg <- if (file.exists(l)) tryCatch(
    utils::read.csv(l, stringsAsFactors = FALSE, fileEncoding = "UTF-8"),
    error = function(e) NULL)
  libelles <- if (!is.null(leg) && all(c("valeur", "libelle") %in% names(leg))) {
    m <- as.character(leg$libelle[match(codes, leg$valeur)])
    ifelse(is.na(m), as.character(codes), m)
  }
  list(ok = TRUE, raster = r, codes = codes, libelles = libelles, res = res)
}

#' Lit (cache) ou telecharge (WFS) CarHab pour une emprise
#'
#' Le cache garde l'emprise demandee (`carhab.json`) : si elle differe de `bbox_2154`
#' (a plus d'un metre), il est refait (`telecharger = TRUE`). `bbox_2154 = NULL` :
#' lecture du cache tel quel, sans comparaison.
#' @param reader Fonction `url -> sf` (injectable pour les tests).
#' @param telecharger `FALSE` : ne lit que le cache, sans reseau.
#' @return `list(ok, sf, millesime, telecharge_le, licence, source, depuis_cache)` ou
#'   `list(ok = FALSE, raison = "pas_en_cache" | "service_indisponible" | "emprise_trop_grande")`.
#' @noRd
carhab_couche <- function(project_path, bbox_2154, reader = sf::read_sf,
                          telecharger = TRUE, taille_page = 500L,
                          pages_max = CARHAB_PAGES_MAX) {
  ch <- .carhab_cache(project_path)
  lire <- function(depuis_cache) {
    meta <- tryCatch(jsonlite::read_json(ch$meta), error = function(e) list())
    list(ok = TRUE, sf = sf::read_sf(ch$geo), millesime = meta$millesime,
         telecharge_le = meta$telecharge_le %||% meta$millesime,
         licence = meta$licence %||% CARHAB_LICENCE,
         source = meta$source %||% CARHAB_SOURCE, depuis_cache = depuis_cache,
         bbox_2154 = unlist(meta$bbox_2154))
  }
  if (file.exists(ch$geo)) {
    r <- tryCatch(lire(TRUE), error = function(e) NULL)
    if (!is.null(r)) {
      meme <- is.null(bbox_2154) || (length(r$bbox_2154) == 4L &&
        all(abs(r$bbox_2154 - as.numeric(bbox_2154)) <= 1))
      if (meme || !isTRUE(telecharger)) return(r)
    }
  }
  if (!isTRUE(telecharger) || is.null(bbox_2154)) return(list(ok = FALSE, raison = "pas_en_cache"))
  pages <- list(); start <- 0L
  repeat {
    if (length(pages) >= pages_max) return(list(ok = FALSE, raison = "emprise_trop_grande"))
    p <- tryCatch(reader(.carhab_url(bbox_2154, start, taille_page)),
                  error = function(e) NULL)
    if (is.null(p) || !"id_polygone_carhab" %in% names(p)) {
      return(list(ok = FALSE, raison = "service_indisponible"))
    }
    # garde-fou : une page sans aucun identifiant nouveau arrete la pagination
    deja <- unlist(lapply(pages, function(q) q$id_polygone_carhab))
    pages[[length(pages) + 1L]] <- p
    if (nrow(p) < taille_page || all(p$id_polygone_carhab %in% deja)) break
    start <- start + as.integer(taille_page)
  }
  out <- do.call(rbind, pages)
  out <- out[!duplicated(out$id_polygone_carhab), ]
  if (is.na(sf::st_crs(out))) out <- sf::st_set_crs(out, 2154)
  out <- sf::st_transform(out, 4326)
  # Projet supprime pendant le telechargement : on ne recree pas son dossier.
  if (!dir.exists(project_path)) return(list(ok = FALSE, raison = "projet_absent"))
  dir.create(ch$dir, recursive = TRUE, showWarnings = FALSE)
  # Ecriture a cote puis renommage : un arret en cours de route ne laisse
  # jamais un cache tronque. L'ancienne fiche part avant la nouvelle couche.
  tmp_geo <- tempfile("carhab_", tmpdir = ch$dir,
                      fileext = paste0(".", tools::file_ext(ch$geo)))
  tmp_meta <- tempfile("carhab_", tmpdir = ch$dir, fileext = ".json")
  on.exit(unlink(c(tmp_geo, tmp_meta)), add = TRUE)
  sf::write_sf(out, tmp_geo, layer = tools::file_path_sans_ext(basename(ch$geo)))
  jsonlite::write_json(list(
    millesime = CARHAB_FICHE_DATE,
    telecharge_le = format(as.POSIXct(Sys.time(), tz = "Europe/Paris"), "%Y-%m-%dT%H:%M:%S%z",
                           tz = "Europe/Paris"),
    licence = CARHAB_LICENCE, source = CARHAB_SOURCE, typename = CARHAB_TYPENAME,
    bbox_2154 = unname(as.numeric(bbox_2154))), tmp_meta, auto_unbox = TRUE)
  unlink(ch$meta)
  if (!file.rename(tmp_geo, ch$geo) || !file.rename(tmp_meta, ch$meta)) {
    cli::cli_abort("Cannot write the CarHab cache in {.path {ch$dir}}.")
  }
  lire(FALSE)
}

# Projets dont CarHab se charge, toutes sessions du processus confondues.
.carhab_chargements <- new.env(parent = emptyenv())

#' Un chargement CarHab est-il en cours pour ce projet ?
#' @noRd
carhab_en_cours <- function(project_path) {
  exists(normalizePath(project_path, mustWork = FALSE), envir = .carhab_chargements,
         inherits = FALSE)
}

#' Charge CarHab hors de la session
#'
#' Point d'entree commun au bouton << Charger CarHab >> et, a venir, a l'etape
#' Station de << Tout calculer >> (mission 415).
#' @return Une promesse de `list(ok, raison)` (voir `carhab_couche()`), ou `NULL`
#'   si ce projet se charge deja.
#' @noRd
carhab_lancer <- function(project_path, bbox_2154) {
  if (carhab_en_cours(project_path)) return(NULL)
  cle <- normalizePath(project_path, mustWork = FALSE)
  assign(cle, TRUE, envir = .carhab_chargements)
  p <- tryCatch(.carhab_worker(project_path, bbox_2154),
                error = function(e) promises::promise_reject(e))
  promises::finally(p, function() rm(list = cle, envir = .carhab_chargements))
}

#' Le telechargement dans un worker `future` (patron de `mod_accessibility`)
#' @noRd
.carhab_worker <- function(project_path, bbox_2154) {
  if (!inherits(future::plan(), c("multisession", "multicore", "cluster"))) {
    .ensure_async_plan()
  }
  dev_path <- tryCatch(
    if (isTRUE(pkgload::is_dev_package("nemetonshiny"))) find.package("nemetonshiny"),
    error = function(e) NULL)
  app_opts <- getOption("nemeton.app_options")
  promises::future_promise({
    if (!is.null(dev_path)) pkgload::load_all(dev_path, quiet = TRUE)
    options(nemeton.app_options = app_opts)
    r <- utils::getFromNamespace("carhab_couche", "nemetonshiny")(project_path, bbox_2154)
    # La couche reste sur disque : seul le compte rendu revient a la session.
    list(ok = r$ok, raison = r$raison)
  }, seed = TRUE)
}

#' Emprise Lambert-93 d'un objet sf/SpatRaster (avec marge)
#' @noRd
.emprise_2154 <- function(x, marge = 200) {
  bb <- if (inherits(x, "SpatRaster")) {
    sf::st_bbox(sf::st_as_sfc(sf::st_bbox(terra::ext(x), crs = sf::st_crs(terra::crs(x)))))
  } else sf::st_bbox(x)
  b <- sf::st_bbox(sf::st_transform(sf::st_as_sfc(bb), 2154))
  unname(c(b[["xmin"]] - marge, b[["ymin"]] - marge, b[["xmax"]] + marge, b[["ymax"]] + marge))
}

#' Raison traduite de l'absence d'une couche
#' @noRd
station_affichage_raison <- function(raison, i18n) {
  cle <- switch(raison,
    pas_de_livrable = "station_aff_pas_livrable",
    pas_de_types = "station_aff_pas_types",
    pas_de_peuplement = "station_aff_pas_peuplement",
    pas_de_types_peuplement = "station_aff_pas_types_peuplement",
    types_ancien_nom = "station_aff_types_ancien_nom",
    pas_de_couche = "station_aff_pas_couche",
    illisible = "station_aff_illisible",
    pas_en_cache = "station_aff_carhab_pas_cache",
    projet_absent = "station_aff_carhab_projet_absent",
    service_indisponible = "station_aff_carhab_hors_ligne",
    emprise_trop_grande = "station_aff_carhab_trop_grande",
    pas_d_ugf = "station_aff_pas_ugf",
    "station_aff_illisible")
  i18n$t(cle)
}

#' Couleur CarHab par grande physionomie (premier caractere de `code_physio`)
#' @noRd
.carhab_palette <- function(sf_carhab) {
  code <- as.character(sf_carhab$code_physio %||% rep(NA_character_, nrow(sf_carhab)))
  grande <- ifelse(is.na(code) | !nzchar(code), "?", toupper(substr(code, 1, 1)))
  niv <- sort(unique(grande))
  pal <- grDevices::hcl.colors(max(length(niv), 2L), "Set 2")[seq_along(niv)]
  # Legende : le code ET le nom des habitats de ce groupe (trois au plus).
  nom <- as.character(sf_carhab$nom_physio %||% rep(NA_character_, nrow(sf_carhab)))
  libelles <- vapply(niv, function(g) {
    n <- sort(unique(stats::na.omit(nom[grande == g & nzchar(nom)])))
    if (!length(n)) return(g)
    paste0(g, " \u2014 ", paste(utils::head(n, 3L), collapse = ", "),
           if (length(n) > 3L) ", \u2026")
  }, character(1), USE.NAMES = FALSE)
  list(grande = grande, niveaux = niv, libelles = libelles, couleurs = pal,
       fill = pal[match(grande, niv)])
}

#' Date de telechargement lisible (heure de Paris)
#' @noRd
.carhab_date_fr <- function(iso) {
  d <- tryCatch(as.POSIXct(iso, format = "%Y-%m-%dT%H:%M:%S%z", tz = "Europe/Paris"),
                error = function(e) NA)
  if (is.na(d)) return(as.character(iso))
  format(d, "%d/%m/%Y", tz = "Europe/Paris")
}

#' Mentions affichees avec les couches
#'
#' `type_station.tif` : carte non validee, accord de cle, affichage seulement, codes en repli ;
#' CarHab : source, licence, millesime en deux parties. Une couche absente donne sa
#' raison (jamais de disparition silencieuse).
#' @return Vecteur de caracteres, une mention par element.
#' @noRd
station_affichage_mentions <- function(types, carhab, i18n) {
  ms <- character(0)
  if (isTRUE(types$ok)) {
    ct <- types$res$contrat
    if (identical(ct$validation$statut, "non_valide")) {
      ms <- c(ms, i18n$t("station_carte_non_validee"))
    }
    ms <- c(ms, .station_mention_accord(ct, i18n))
    ms <- c(ms, i18n$t("station_aff_pas_covariable"))
    if (is.null(types$libelles)) ms <- c(ms, i18n$t("station_aff_types_codes"))
  } else if (!is.null(types$raison)) {
    ms <- c(ms, station_affichage_raison(types$raison, i18n))
  }
  if (isTRUE(carhab$ok)) {
    ms <- c(ms, sprintf(i18n$t("station_aff_carhab_mention"), carhab$source, carhab$licence,
                        CARHAB_FICHE_DATE, .carhab_date_fr(carhab$telecharge_le)))
  } else if (!is.null(carhab$raison)) {
    ms <- c(ms, station_affichage_raison(carhab$raison, i18n))
  }
  ms
}
