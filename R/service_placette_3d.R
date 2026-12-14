# service_placette_3d.R - Export des donnees d'une placette pour la vue 3D
# (mission 254). Non-Shiny, testable hors session. Aucune logique metier :
# decoupe de fichiers existants (nuage LiDAR HD, GeoPackage de l'inventaire
# video, rasters) et ecriture de fichiers ouverts (GeoJSON, LAZ, binaire).
# Repere : Lambert-93 (EPSG:2154), altitudes IGN69.

#' Radius of the 3D plot cut-out
#'
#' @param rayon_placette Plot radius in metres.
#' @param marge Margin in metres around the plot.
#' @return Cut-out radius in metres.
#' @noRd
.p3d_rayon_decoupe <- function(rayon_placette, marge = 10) {
  r <- suppressWarnings(as.numeric(rayon_placette))
  if (length(r) != 1L || is.na(r) || r <= 0) {
    cli::cli_abort("Rayon de placette invalide : {rayon_placette}.")
  }
  r + marge
}

#' Find the LiDAR HD tile(s) covering a disc
#'
#' LiDAR HD tiles are named `LHD_FXX_<x km>_<y km>_PTS_LAMB93_IGN69` where
#' (x, y) is the top-left corner in km.
#'
#' @param dossier Folder holding the `.copc.laz` / `.laz` tiles.
#' @param x,y,r Disc centre and radius (Lambert-93, metres).
#' @return Character vector of file paths (possibly empty).
#' @noRd
.p3d_dalles_couvrant <- function(dossier, x, y, r) {
  fichiers <- list.files(dossier, pattern = "^LHD_FXX_[0-9]+_[0-9]+_.*\\.laz$",
                         full.names = TRUE, ignore.case = TRUE)
  if (!length(fichiers)) return(character(0))
  m <- regmatches(basename(fichiers),
                  regexec("^LHD_FXX_([0-9]+)_([0-9]+)_", basename(fichiers)))
  kx <- vapply(m, function(v) as.numeric(v[2]), numeric(1)) * 1000
  ky <- vapply(m, function(v) as.numeric(v[3]), numeric(1)) * 1000
  # dalle de 1 km : x dans [kx, kx + 1000], y dans [ky - 1000, ky]
  touche <- (x + r >= kx) & (x - r <= kx + 1000) &
    (y + r >= ky - 1000) & (y - r <= ky)
  fichiers[touche]
}

#' Convert point cloud coordinates to float32 offsets from the centre
#'
#' @param x,y,z Lambert-93 / IGN69 coordinates.
#' @param classe LAS classification codes.
#' @param centre Numeric (x0, y0, z0).
#' @return List with `xyz` (numeric, interleaved dx, dy, dz) and `classe`.
#' @noRd
.p3d_nuage_local <- function(x, y, z, classe, centre) {
  list(
    xyz = as.vector(rbind(x - centre[1], y - centre[2], z - centre[3])),
    classe = as.integer(classe)
  )
}

#' Write the compact binary point cloud read by the viewer
#'
#' Layout (little endian): uint32 n, then n x 3 float32 (dx, dy, dz in metres
#' from the centre), then n uint8 classes.
#' @noRd
.p3d_ecrire_bin <- function(nuage, fichier) {
  n <- length(nuage$classe)
  con <- file(fichier, "wb")
  on.exit(close(con), add = TRUE)
  writeBin(as.integer(n), con, size = 4L, endian = "little")
  writeBin(nuage$xyz, con, size = 4L, endian = "little")
  writeBin(as.integer(pmin(pmax(nuage$classe, 0L), 255L)), con, size = 1L)
  invisible(fichier)
}

#' Trees of a plot as a plain data frame for the viewer
#'
#' @param arbres sf data frame (layer `arbres`).
#' @param plot_id Plot identifier.
#' @return Data frame: id, x, y, dbh_cm, h_m, h_source, espece, azimut, distance_m.
#' @noRd
.p3d_arbres <- function(arbres, plot_id) {
  vide <- data.frame(id = character(0), x = numeric(0), y = numeric(0),
                     dbh_cm = numeric(0), h_m = numeric(0),
                     h_source = character(0), espece = character(0),
                     azimut = numeric(0), distance_m = numeric(0))
  if (is.null(arbres) || !nrow(arbres)) return(vide)
  a <- arbres[arbres$plot_id %in% plot_id, ]
  if (!nrow(a)) return(vide)
  xy <- sf::st_coordinates(sf::st_zm(a))
  chr <- function(v) { v <- as.character(v); v[is.na(v)] <- ""; v }
  data.frame(
    id = chr(a$tree_id), x = unname(xy[, 1]), y = unname(xy[, 2]),
    dbh_cm = as.numeric(a$dbh_cm), h_m = as.numeric(a$h_m),
    h_source = chr(a$h_source), espece = chr(a$espece),
    azimut = as.numeric(a$azimut), distance_m = as.numeric(a$distance_m),
    stringsAsFactors = FALSE
  )
}

#' Export a plot's data for the 3D viewer
#'
#' Cuts the LiDAR HD point cloud around the measured centre C0 (plot radius +
#' margin) and writes, in `sortie`: `nuage.laz` (open archive), `nuage.bin`
#' (compact, read by the page), `arbres.geojson`, `houppiers.geojson`,
#' `mnt.tif`, `mnh.tif` and `scene.json` (centre, radius, uncertainty,
#' sources, labels). Nothing is published.
#'
#' @param gpkg Path to `inventaire_video.gpkg` (opened read-only).
#' @param plot_id Plot identifier (e.g. `"P067"`).
#' @param dossier_nuage Folder with LiDAR HD `.copc.laz` tiles.
#' @param mnt,mnh Paths to the plot DTM / CHM GeoTIFFs (Lambert-93).
#' @param sortie Output folder (created).
#' @param marge Margin around the plot radius, metres.
#' @param ecart_serveur_m Drift reported by the server, metres (or `NA`).
#' @param date_lidar Date of the LiDAR flight, text, or `NA` if unknown.
#' @param libelles Named list of viewer labels (from i18n).
#' @param i18n Optional i18n object: when given, the labels (honesty banner
#'   included) are built from the written C0 and drift, on the SAME C0 as the
#'   uncertainty circle.
#' @return Invisibly, the list written to `scene.json`.
#' @noRd
.p3d_exporter <- function(gpkg, plot_id, dossier_nuage, mnt, mnh, sortie,
                          marge = 10, ecart_serveur_m = NA_real_,
                          date_lidar = NA_character_, libelles = list(),
                          i18n = NULL) {
  for (p in c("sf", "lidR", "jsonlite")) {
    if (!requireNamespace(p, quietly = TRUE)) {
      cli::cli_abort("Le paquet {.pkg {p}} est requis pour la vue 3D.")
    }
  }
  dir.create(sortie, recursive = TRUE, showWarnings = FALSE)
  lire <- function(couche) {
    sf::st_read(gpkg, couche, quiet = TRUE)
  }
  placettes <- lire("placettes")
  placette <- placettes[placettes$plot_id %in% plot_id, ]
  if (!nrow(placette)) cli::cli_abort("Placette {plot_id} absente du GeoPackage.")
  centres <- lire("centres_mesures")
  c0 <- centres[centres$plot_id %in% plot_id, ]
  if (!nrow(c0)) cli::cli_abort("Centre mesure de {plot_id} absent.")
  # Plusieurs mesures possibles : la plus recente fait foi.
  c0 <- c0[order(as.character(c0$date_mesure), decreasing = TRUE), ][1, ]
  xy0 <- sf::st_coordinates(sf::st_zm(c0))[1, 1:2]
  rayon <- placette$rayon_m[1]
  r_cut <- .p3d_rayon_decoupe(rayon, marge)

  dalles <- .p3d_dalles_couvrant(dossier_nuage, xy0[1], xy0[2], r_cut)
  if (!length(dalles)) cli::cli_abort("Aucune dalle LiDAR HD ne couvre {plot_id}.")
  filtre <- sprintf("-inside_circle %.3f %.3f %.3f", xy0[1], xy0[2], r_cut)
  las <- lidR::readLAS(dalles, filter = filtre)
  if (lidR::is.empty(las)) cli::cli_abort("Nuage vide autour de {plot_id}.")
  d <- las@data
  z0 <- stats::median(d$Z[d$Classification == 2L], na.rm = TRUE)
  if (!is.finite(z0)) z0 <- stats::median(d$Z)
  centre <- c(xy0[1], xy0[2], z0)
  if (is.na(date_lidar)) date_lidar <- .p3d_date_vol(d$gpstime)
  lidR::writeLAS(las, file.path(sortie, "nuage.laz"))
  .p3d_ecrire_bin(.p3d_nuage_local(d$X, d$Y, d$Z, d$Classification, centre),
                  file.path(sortie, "nuage.bin"))

  arb <- .p3d_arbres(lire("arbres"), plot_id)
  .p3d_ecrire_arbres(arb, file.path(sortie, "arbres.geojson"))
  houp <- lire("houppiers")
  houp <- houp[houp$plot_id %in% plot_id, ]
  sf::st_write(houp, file.path(sortie, "houppiers.geojson"), quiet = TRUE,
               delete_dsn = TRUE)
  file.copy(mnt, file.path(sortie, "mnt.tif"), overwrite = TRUE)
  file.copy(mnh, file.path(sortie, "mnh.tif"), overwrite = TRUE)

  precision <- as.numeric(c0$precision_h_m[1])
  if (!is.null(i18n)) {
    libelles <- .p3d_libelles(i18n, plot_id, precision, ecart_serveur_m)
  }
  scene <- list(
    plot_id = plot_id, crs = "EPSG:2154", altitudes = "IGN69",
    langue = if (!is.null(i18n)) i18n$language else "fr",
    centre = list(x = unname(centre[1]), y = unname(centre[2]), z = unname(centre[3])),
    rayon_m = rayon, rayon_decoupe_m = r_cut,
    precision_c0_m = precision,
    qualite_gnss = as.character(c0$qualite_gnss[1]),
    ecart_serveur_m = as.numeric(ecart_serveur_m),
    n_points = nrow(d), n_arbres = nrow(arb),
    sources = list(
      nuage = list(fichiers = basename(dalles), date_vol = date_lidar,
                   licence = "Licence Ouverte 2.0 (IGN)"),
      arbres = "inventaire_video.gpkg (couche arbres)",
      houppiers = "inventaire_video.gpkg (couche houppiers)"
    ),
    libelles = libelles
  )
  jsonlite::write_json(scene, file.path(sortie, "scene.json"), digits = NA,
                       na = "null", auto_unbox = TRUE, pretty = TRUE)
  invisible(scene)
}

#' Trees as GeoJSON (Lambert-93 points, one property per column)
#'
#' Written by hand so that an empty plot still gives a valid, empty
#' FeatureCollection; `NA` becomes `null` (never a made-up value).
#'
#' @param arb Data frame of [.p3d_arbres()].
#' @param fichier Output `.geojson` path.
#' @noRd
.p3d_ecrire_arbres <- function(arb, fichier) {
  props <- setdiff(names(arb), c("x", "y"))
  traits <- lapply(seq_len(nrow(arb)), function(i) {
    list(type = "Feature",
         geometry = list(type = "Point", coordinates = c(arb$x[i], arb$y[i])),
         properties = as.list(arb[i, props, drop = FALSE]))
  })
  jsonlite::write_json(
    list(type = "FeatureCollection",
         crs = list(type = "name", properties = list(name = "urn:ogc:def:crs:EPSG::2154")),
         features = traits),
    fichier, digits = NA, na = "null", auto_unbox = TRUE)
  invisible(fichier)
}

#' Viewer labels (bilingual, from i18n) with the honesty banner filled in
#'
#' Every text of the 3D page comes from here (the page holds none): the page
#' reads them from `scene.json`. The drift is rounded to the decimetre.
#'
#' @param i18n An i18n object from `get_i18n()`.
#' @param plot_id Plot identifier.
#' @param precision_m GNSS precision of C0 in metres (or `NA`).
#' @param ecart_m Drift reported by the server in metres (or `NA`).
#' @return Named list for `.p3d_exporter(libelles = )`.
#' @noRd
.p3d_libelles <- function(i18n, plot_id, precision_m = NA_real_, ecart_m = NA_real_) {
  marque <- if (identical(i18n$language, "fr")) "," else "."
  nb <- function(x) format(x, decimal.mark = marque)
  # Derive au decimetre : la mesure du serveur n'a pas la precision de ses decimales.
  nb_dm <- function(x) format(round(x, 1), nsmall = 1, decimal.mark = marque)
  derive <- if (is.finite(ecart_m)) {
    sprintf(i18n$t("p3d_bandeau_derive"), nb_dm(ecart_m))
  } else {
    i18n$t("p3d_bandeau_derive_nm")
  }
  position <- if (is.finite(precision_m)) {
    sprintf(i18n$t("p3d_bandeau_position"), plot_id, nb(precision_m), derive)
  } else {
    sprintf(i18n$t("p3d_bandeau_position"), plot_id, "?", derive)
  }
  cles <- c("titre_page", "couleur", "mode_hauteur", "mode_classe", "houppiers",
            "mnh", "mesurer", "etat_chargement", "etat_pret", "etat_erreur",
            "mesure_clic", "mesure_resultat", "titre_vue", "sources",
            "date_inconnue", "fiche_arbre", "fiche_diametre", "fiche_hauteur",
            "fiche_hauteur_inconnue", "fiche_origine", "fiche_espece",
            "fiche_azimut", "fiche_distance")
  page <- stats::setNames(lapply(cles, function(k) i18n$t(paste0("p3d_ui_", k))), cles)
  c(list(bandeau_position = position,
         bandeau_hauteur = i18n$t("p3d_bandeau_hauteur"),
         bandeau_role = i18n$t("p3d_bandeau_role")),
    page)
}

#' Plot identifiers of a video-inventory GeoPackage
#' @noRd
.p3d_placettes_ids <- function(gpkg) {
  p <- sf::st_read(gpkg, "placettes", quiet = TRUE)
  sort(unique(as.character(p$plot_id)))
}

#' Locate the plot rasters next to the GeoPackage (`rasters/<plot>_mnt.tif`)
#' @return List(mnt, mnh) of existing paths, or `NULL`.
#' @noRd
.p3d_rasters <- function(gpkg, plot_id) {
  d <- file.path(dirname(gpkg), "rasters")
  mnt <- file.path(d, paste0(plot_id, "_mnt.tif"))
  mnh <- file.path(d, paste0(plot_id, "_mnh.tif"))
  if (file.exists(mnt) && file.exists(mnh)) list(mnt = mnt, mnh = mnh) else NULL
}

#' Drift of the video track reported by the Groma server
#'
#' The server writes `fermeture_boucle_m` (distance between the start and the
#' end of the track) in `<plot>_rapport.json`. Nothing is invented: `NA` when
#' the report or the field is missing.
#'
#' @param rapport Path to the report JSON (or `NA` / empty).
#' @return Numeric scalar (metres) or `NA_real_`.
#' @noRd
.p3d_lire_derive <- function(rapport) {
  if (length(rapport) != 1L || is.na(rapport) || !nzchar(rapport) || !file.exists(rapport)) {
    return(NA_real_)
  }
  r <- tryCatch(jsonlite::fromJSON(rapport, simplifyVector = FALSE), error = function(e) NULL)
  v <- suppressWarnings(as.numeric(r$fermeture_boucle_m %||% NA))
  if (length(v) == 1L && is.finite(v)) v else NA_real_
}

#' Project folder where the import keeps the server reports
#' @param project_path Project directory.
#' @noRd
.p3d_dossier_rapports <- function(project_path) {
  file.path(video_dossier(project_path), "rapports")
}

#' Find the server report of a plot
#'
#' Order: the path typed in the form when it exists, then the copy kept in the
#' project by the video-inventory import
#' (`data/inventaire_video/rapports/<plot>_rapport.json`), then next to the GeoPackage, then its `resultats/` folder.
#' @return Path, or `NA_character_` (nothing is invented).
#' @noRd
.p3d_trouver_rapport <- function(gpkg, plot_id, chemin = "", project_path = NULL) {
  f <- paste0(plot_id, "_rapport.json")
  saisi <- if (length(chemin) == 1L && !is.na(chemin) && nzchar(chemin)) chemin
  cand <- c(
    saisi,
    if (length(project_path) == 1L && !is.na(project_path))
      file.path(.p3d_dossier_rapports(project_path), f),
    file.path(dirname(gpkg), f), file.path(dirname(gpkg), "resultats", f))
  cand <- cand[file.exists(cand)]
  if (length(cand)) cand[1] else NA_character_
}

#' Date(s) of the LiDAR flight from the GPS time of the points
#'
#' LiDAR HD stores Adjusted Standard GPS time (GPS seconds - 1e9). Returns
#' `"AAAA-MM-JJ"` or `"AAAA-MM-JJ / AAAA-MM-JJ"` (first / last day), or `NA`
#' when the values do not look like adjusted GPS time (week seconds).
#' @noRd
.p3d_date_vol <- function(gpstime) {
  g <- suppressWarnings(range(gpstime, na.rm = TRUE))
  if (!length(gpstime) || !all(is.finite(g)) || g[1] < 1e7) return(NA_character_)
  jour <- function(t) format(as.Date(as.POSIXct((t + 1e9) + as.numeric(as.POSIXct("1980-01-06", tz = "UTC")),
                                                origin = "1970-01-01", tz = "UTC")), "%Y-%m-%d")
  j <- unique(jour(g))
  paste(j, collapse = " / ")
}
