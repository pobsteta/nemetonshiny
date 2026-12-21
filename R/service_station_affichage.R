# Couches d'AFFICHAGE de la station (mission 326, ADR 0007 decisions 5 bis et 14).
#
# `types.tif` du livrable actif et les habitats CarHab sont montres sur la carte,
# pour lecture seule. Ni l'un ni l'autre n'entre dans un calcul : l'effet de la
# gestion et les indicateurs ne les lisent pas (verrou : test-station_affichage.R).
# CarHab : couche WFS d'affichage de la Geoplateforme IGN, mise en cache DANS le
# projet ; hors ligne ou service en panne, un message, jamais une erreur.

CARHAB_TYPENAME <- "Carhab_habitat:habitats_carhab"
CARHAB_LICENCE <- "Licence Ouverte 2.0 (Etalab)"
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

#' Couche `types.tif` du livrable actif
#'
#' @return `list(ok = TRUE, raster, codes, mentions)` ou `list(ok = FALSE, raison)`
#'   avec `raison` parmi `"pas_de_livrable"`, `"pas_de_types"`, `"illisible"`.
#' @noRd
station_types_couche <- function(project_path) {
  res <- if (is.null(project_path)) NULL else livrable_station_actif(project_path)
  if (is.null(res)) return(list(ok = FALSE, raison = "pas_de_livrable"))
  f <- file.path(res$dossier, "types.tif")
  if (!file.exists(f)) return(list(ok = FALSE, raison = "pas_de_types"))
  r <- tryCatch(terra::rast(f)[[1]], error = function(e) NULL)
  if (is.null(r)) return(list(ok = FALSE, raison = "illisible"))
  codes <- sort(stats::na.omit(unique(as.integer(terra::values(r)))))
  list(ok = TRUE, raster = r, codes = codes, res = res)
}

#' Lit (cache) ou telecharge (WFS) CarHab pour une emprise
#'
#' @param bbox_2154 Emprise Lambert-93.
#' @param reader Fonction `url -> sf` (injectable pour les tests).
#' @param telecharger `FALSE` : ne lit que le cache, sans reseau.
#' @return `list(ok, sf, millesime, licence, source, depuis_cache)` ou
#'   `list(ok = FALSE, raison = "pas_en_cache" | "service_indisponible")`.
#' @noRd
carhab_couche <- function(project_path, bbox_2154, reader = sf::read_sf,
                          telecharger = TRUE, taille_page = 500L) {
  ch <- .carhab_cache(project_path)
  lire <- function(depuis_cache) {
    meta <- tryCatch(jsonlite::read_json(ch$meta), error = function(e) list())
    list(ok = TRUE, sf = sf::read_sf(ch$geo), millesime = meta$millesime,
         licence = meta$licence %||% CARHAB_LICENCE,
         source = meta$source %||% CARHAB_SOURCE, depuis_cache = depuis_cache)
  }
  if (file.exists(ch$geo)) {
    r <- tryCatch(lire(TRUE), error = function(e) NULL)
    if (!is.null(r)) return(r)
  }
  if (!isTRUE(telecharger)) return(list(ok = FALSE, raison = "pas_en_cache"))
  pages <- list(); start <- 0L
  repeat {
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
  dir.create(ch$dir, recursive = TRUE, showWarnings = FALSE)
  sf::write_sf(out, ch$geo, delete_dsn = TRUE)
  jsonlite::write_json(list(
    millesime = format(Sys.Date(), "%Y-%m-%d"), licence = CARHAB_LICENCE,
    source = CARHAB_SOURCE, typename = CARHAB_TYPENAME,
    bbox_2154 = unname(as.numeric(bbox_2154))), ch$meta, auto_unbox = TRUE)
  lire(FALSE)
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
    illisible = "station_aff_illisible",
    pas_en_cache = "station_aff_carhab_pas_cache",
    service_indisponible = "station_aff_carhab_hors_ligne",
    "station_aff_illisible")
  i18n$t(cle)
}

#' Ajoute les couches d'affichage a un proxy leaflet (cache seul, jamais de reseau)
#'
#' Groupes `station_types` et `station_carhab`, masques par defaut.
#' @return Liste : `types`, `carhab` (resultats des couches) et `groupes`.
#' @noRd
station_affichage_ajoute <- function(proxy, project_path, i18n) {
  types <- station_types_couche(project_path)
  groupes <- character(0)
  if (isTRUE(types$ok)) {
    r <- terra::project(types$raster, "EPSG:3857", method = "near")
    pal <- grDevices::hcl.colors(max(length(types$codes), 2L), "Dark 3")
    proxy <- leaflet::addRasterImage(
      proxy, r, group = "station_types", opacity = 0.6, project = FALSE,
      colors = leaflet::colorFactor(pal, types$codes, na.color = "transparent"))
    proxy <- leaflet::addLegend(
      proxy, position = "bottomright", layerId = "station_types_legende",
      colors = pal[seq_along(types$codes)], labels = as.character(types$codes),
      title = i18n$t("station_aff_types_titre"), opacity = 0.8, group = "station_types")
    groupes <- c(groupes, "station_types")
  }
  carhab <- if (is.null(project_path)) list(ok = FALSE, raison = "pas_de_livrable") else
    carhab_couche(project_path, c(0, 0, 0, 0), telecharger = FALSE)
  if (isTRUE(carhab$ok)) {
    proxy <- leaflet::addPolygons(
      proxy, data = carhab$sf, group = "station_carhab", weight = 1, color = "#555555",
      fillColor = "#9C6B30", fillOpacity = 0.35,
      popup = sprintf("%s : %s", i18n$t("station_aff_carhab_titre"),
                      carhab$sf$id_polygone_carhab))
    groupes <- c(groupes, "station_carhab")
  }
  list(proxy = proxy, types = types, carhab = carhab, groupes = groupes)
}

#' Mentions affichees avec les couches (source, licence, millesime, non valide)
#' @noRd
station_affichage_mentions <- function(types, carhab, i18n) {
  ms <- character(0)
  if (isTRUE(types$ok)) {
    ms <- c(ms, i18n$t("station_aff_types_codes"), i18n$t("station_aff_pas_covariable"),
            station_mentions(types$res, i18n)[grepl("non valid|Unvalidated|Accord|agreement",
              station_mentions(types$res, i18n), ignore.case = TRUE)])
  }
  if (isTRUE(carhab$ok)) {
    ms <- c(ms, sprintf(i18n$t("station_aff_carhab_mention"), carhab$source,
                        carhab$licence, carhab$millesime %||% "?"))
  }
  ms
}
