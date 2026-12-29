# service_events.R - Carte des evenements (feux, coupes, deperissement).
#
# La carte est calculee ailleurs (alphaearthnemeton, `livrables/evenements/`).
# L'app lit des fichiers : controle, copie dans `<projet>/data/evenements/`,
# surfaces dans les UGF et lecture d'un pixel. Aucun calcul d'evenement ici,
# aucune dependance a alphaearthnemeton.

# Couleurs reprises de `.EVENEMENTS_COULEURS` (alphaearthnemeton/R/events.R).
.EVT_COULEURS <- c("0" = "#d9e8d3", "1" = "#e8a33d", "2" = "#7a3fa0",
                   "3" = "#c8321e", "4" = "#2a6fd0", "5" = "#f08a7a",
                   "6" = "#c39bd8", "9" = "#c9c9c9")
# Gris d'un code que l'app ne connait pas (distinct du gris du code 9).
.EVT_COULEUR_INCONNUE <- "#7f7f7f"

.EVT_COUCHES <- c("essence", "evenement", "date_debut", "date_fin")
.EVT_FICHIERS <- c(tif = "evenements.tif", gpkg = "evenements.gpkg",
                   csv = "zones_radar.csv")

events_dir <- function(project_path) {
  if (is.null(project_path) || !length(project_path) || !nzchar(project_path)) {
    return(NULL)
  }
  file.path(project_path, "data", "evenements")
}

# Chemin du raster importe, NULL si le projet n'a pas de carte.
events_raster_path <- function(project_path) {
  d <- events_dir(project_path)
  if (is.null(d)) return(NULL)
  f <- file.path(d, .EVT_FICHIERS[["tif"]])
  if (file.exists(f)) f else NULL
}

events_fichiers <- function(project_path) {
  d <- events_dir(project_path)
  if (is.null(d)) return(character(0))
  f <- file.path(d, unname(.EVT_FICHIERS))
  f[file.exists(f)]
}

# Metadonnee JSON code -> libelle (`CLASSES`, `EVENEMENTS`), NULL si absente
# ou illisible.
.events_libelles <- function(r, cle) {
  m <- tryCatch(terra::metags(r), error = function(e) NULL)
  if (is.null(m)) return(NULL)
  v <- if (is.data.frame(m)) m$value[m$name == cle] else unname(m[names(m) == cle])
  if (!length(v)) return(NULL)
  j <- tryCatch(jsonlite::fromJSON(v[[1]], simplifyVector = FALSE),
                error = function(e) NULL)
  if (!length(j) || is.null(names(j))) return(NULL)
  vapply(j, function(x) as.character(x)[1], character(1))
}

# Libelle d'un code ; le numero a defaut.
events_libelle <- function(codes, libelles) {
  k <- as.character(codes)
  l <- if (is.null(libelles)) rep(NA_character_, length(k)) else unname(libelles[k])
  l[is.na(l)] <- k[is.na(l)]
  l
}

events_couleurs <- function(codes, couche = c("evenement", "essence")) {
  couche <- match.arg(couche)
  codes <- as.integer(codes)
  if (couche == "evenement") {
    col <- unname(.EVT_COULEURS[as.character(codes)])
    col[is.na(col)] <- .EVT_COULEUR_INCONNUE
    return(col)
  }
  # Essences : teinte stable par code, quelles que soient les classes presentes.
  pal <- grDevices::hcl.colors(24L, "Dark 3")
  pal[(codes * 7L) %% 24L + 1L]
}

# Raster importe + libelles.
events_lire <- function(path) {
  r <- terra::rast(path)
  list(raster = r, classes = .events_libelles(r, "CLASSES"),
       evenements = .events_libelles(r, "EVENEMENTS"))
}

events_codes_presents <- function(r, couche) {
  v <- terra::unique(r[[couche]])[[1]]
  sort(as.integer(v[!is.na(v)]))
}

# Union des UGF dans le CRS du raster.
.events_ugf <- function(ugf, r) {
  if (is.null(ugf) || !inherits(ugf, "sf") || !nrow(ugf)) return(NULL)
  # Reparer APRES la reprojection : un contour qui se croise doit l'etre dans
  # le CRS ou l'union se fait.
  g <- sf::st_make_valid(sf::st_transform(sf::st_geometry(ugf), terra::crs(r)))
  g <- sf::st_union(g)
  terra::vect(g)
}

# Pixels touches par les UGF, avec la part couverte de chacun. `cover = TRUE`
# plutot que `extract(exact = TRUE)` : memes totaux, et 2 s au lieu de 30 a
# 40 s sur une emprise de 400 000 pixels.
.events_dans_ugf <- function(r, ugf) {
  v <- .events_ugf(ugf, r)
  if (is.null(v)) return(NULL)
  part <- terra::rasterize(v, r[[1]], cover = TRUE)
  k <- which(terra::values(part, mat = FALSE) > 0)
  if (!length(k)) return(NULL)
  x <- terra::extract(r, k)
  x$fraction <- terra::values(part, mat = FALSE)[k]
  x
}

# Controle des fichiers choisis. `files` : data.frame `name`, `datapath`
# (forme de `shiny::fileInput`). Rend `list(ok, cle, arg, sources, ignores)` ;
# rien n'est ecrit.
events_controler <- function(files, ugf) {
  refus <- function(cle, arg = NULL) list(ok = FALSE, cle = cle, arg = arg)
  if (is.null(files) || !nrow(files)) return(refus("evt_refus_sans_raster"))
  noms <- tolower(files$name)
  tif <- which(noms == .EVT_FICHIERS[["tif"]])
  if (!length(tif)) tif <- which(grepl("\\.tiff?$", noms))
  if (length(tif) != 1L) return(refus("evt_refus_sans_raster"))
  sources <- c(tif = files$datapath[tif])
  pris <- tif
  for (k in c("gpkg", "csv")) {
    i <- which(noms == .EVT_FICHIERS[[k]])
    if (length(i)) {
      sources[[k]] <- files$datapath[i[1]]
      pris <- c(pris, i[1])
    }
  }

  lu <- tryCatch(events_lire(sources[["tif"]]), error = function(e) NULL)
  if (is.null(lu)) return(refus("evt_refus_illisible", files$name[tif]))
  r <- lu$raster
  manquantes <- setdiff(.EVT_COUCHES, names(r))
  if (length(manquantes)) {
    return(refus("evt_refus_couches", paste(manquantes, collapse = ", ")))
  }
  meta <- c("CLASSES", "EVENEMENTS")[c(is.null(lu$classes),
                                       is.null(lu$evenements))]
  if (length(meta)) return(refus("evt_refus_metadonnees",
                                 paste(meta, collapse = ", ")))
  # Les surfaces supposent des pixels plans et metriques : Lambert-93 seul.
  if (!isTRUE(terra::same.crs(r, "EPSG:2154"))) return(refus("evt_refus_crs"))
  if (is.null(ugf) || !nrow(ugf)) return(refus("evt_refus_sans_ugf"))
  x <- tryCatch(.events_dans_ugf(r[["evenement"]], ugf),
                error = function(e) NULL)
  if (is.null(x) || !any(!is.na(x$evenement))) return(refus("evt_refus_emprise"))

  if ("gpkg" %in% names(sources) &&
      is.null(tryCatch(suppressWarnings(sf::st_layers(sources[["gpkg"]])),
                       error = function(e) NULL))) {
    return(refus("evt_refus_illisible", .EVT_FICHIERS[["gpkg"]]))
  }
  if ("csv" %in% names(sources) &&
      is.null(.events_lire_csv(sources[["csv"]]))) {
    return(refus("evt_refus_illisible", .EVT_FICHIERS[["csv"]]))
  }
  list(ok = TRUE, sources = sources, ignores = files$name[-pris])
}

# Import : controle puis copie. `statut` : "refus" (rien ecrit), "confirmer"
# (une carte existe et `remplacer` est faux, rien ecrit), "ok".
events_importer <- function(files, project_path, ugf, remplacer = FALSE) {
  ctl <- events_controler(files, ugf)
  if (!ctl$ok) return(c(list(statut = "refus"), ctl))
  dest <- events_dir(project_path)
  if (!is.null(events_raster_path(project_path)) && !isTRUE(remplacer)) {
    return(list(statut = "confirmer"))
  }
  # Copie dans un dossier d'attente puis bascule : l'ancienne carte reste
  # entiere tant que la nouvelle n'est pas complete.
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  attente <- tempfile("evenements_", tmpdir = dirname(dest))
  dir.create(attente)
  on.exit(unlink(attente, recursive = TRUE), add = TRUE)
  copie <- file.copy(ctl$sources,
                     file.path(attente, .EVT_FICHIERS[names(ctl$sources)]))
  if (!all(copie)) return(list(statut = "refus", cle = "evt_refus_copie"))
  ancien <- paste0(attente, "_ancien")
  if (dir.exists(dest) && !file.rename(dest, ancien)) {
    return(list(statut = "refus", cle = "evt_refus_copie"))
  }
  if (!file.rename(attente, dest)) {
    if (dir.exists(ancien)) file.rename(ancien, dest)
    return(list(statut = "refus", cle = "evt_refus_copie"))
  }
  unlink(ancien, recursive = TRUE)
  list(statut = "ok", ignores = ctl$ignores)
}

# Surfaces (ha) dans les UGF, par essence et evenement. Chaque pixel compte
# pour la part de lui que les UGF couvrent.
events_surfaces <- function(r, ugf) {
  vide <- data.frame(essence = integer(0), evenement = integer(0),
                     surface_ha = numeric(0))
  x <- .events_dans_ugf(r[[c("essence", "evenement")]], ugf)
  if (is.null(x)) return(vide)
  x <- x[!is.na(x$evenement), , drop = FALSE]
  if (!nrow(x)) return(vide)
  # Essence absente : -1, pour ne pas perdre la surface de l'evenement.
  x$essence[is.na(x$essence)] <- -1
  s <- stats::aggregate(fraction ~ essence + evenement, data = x, FUN = sum)
  data.frame(essence = as.integer(s$essence),
             evenement = as.integer(s$evenement),
             surface_ha = s$fraction * prod(terra::res(r)) / 1e4)
}

# Surface (ha) des UGF sur laquelle la carte ne dit rien (hors de son emprise
# ou hors de sa foret) : surface des UGF moins surface lue.
# Seuil d'alerte "non couvert" : rapporte a la surface (0,02 %), plancher 0,05 ha.
events_seuil_hors <- function(ugf) {
  if (is.null(ugf)) return(0.05)
  max(0.05, 2e-4 * sum(as.numeric(sf::st_area(ugf))) / 1e4)
}

events_hors_carte <- function(r, ugf, surfaces) {
  v <- .events_ugf(ugf, r)
  if (is.null(v)) return(0)
  total <- as.numeric(sf::st_area(sf::st_as_sf(v))) / 1e4
  max(0, sum(total) - sum(surfaces$surface_ha))
}

# Couche d'AFFICHAGE reduite au plus proche voisin quand elle depasse ce que
# `leaflet::addRasterImage` sait envoyer. Surfaces et clic gardent l'original.
events_reduire <- function(r, max_cells = getOption("nemeton.events_max_cells",
                                                    4e6)) {
  n <- terra::ncell(r)
  if (n <= max_cells) return(r)
  f <- sqrt(n / max_cells)
  cible <- terra::rast(terra::ext(r), nrows = max(1, floor(terra::nrow(r) / f)),
                       ncols = max(1, floor(terra::ncol(r) / f)),
                       crs = terra::crs(r))
  terra::resample(r, cible, method = "near")
}

# Des coupes rases sans `zones_radar.csv` : leur source n'est pas connue.
events_source_inconnue <- function(project_path, codes) {
  d <- events_dir(project_path)
  !is.null(d) && 2L %in% codes &&
    !file.exists(file.path(d, .EVT_FICHIERS[["csv"]]))
}

# Nombre AAAAMMJJ -> "JJ/MM/AAAA" ; NA sans date.
events_date <- function(x) {
  if (!length(x) || is.na(x) || x <= 0) return(NA_character_)
  d <- as.Date(sprintf("%.0f", x), "%Y%m%d")
  if (is.na(d)) NA_character_ else format(d, "%d/%m/%Y")
}

# Valeurs d'un clic (lng/lat). NULL hors carte ou hors foret.
events_pixel <- function(r, lng, lat) {
  p <- terra::project(terra::vect(cbind(lng, lat), crs = "EPSG:4326"),
                      terra::crs(r))
  x <- terra::extract(r[[.EVT_COUCHES]], p, ID = FALSE)
  if (!nrow(x) || is.na(x$evenement[1])) return(NULL)
  list(essence = as.integer(x$essence[1]),
       evenement = as.integer(x$evenement[1]),
       date_debut = events_date(x$date_debut[1]),
       date_fin = events_date(x$date_fin[1]))
}

# `zones_radar.csv`, tout en texte. NULL s'il est illisible. Les lignes sont
# relues une a une : une derniere ligne sans saut de ligne est admise.
.events_lire_csv <- function(path) {
  tryCatch({
    octets <- readBin(path, "raw", n = file.size(path))
    if (any(octets == as.raw(0))) return(NULL)
    utils::read.csv(text = readLines(path, warn = FALSE, encoding = "UTF-8"),
                    colClasses = "character", check.names = FALSE)
  }, error = function(e) NULL, warning = function(w) NULL)
}

# Vrai si une LIGNE de zones_radar.csv cite SUFOSAT. L'en-tete porte toujours
# la colonne `part_sufosat` : elle ne compte pas.
events_cite_sufosat <- function(project_path) {
  d <- events_dir(project_path)
  if (is.null(d)) return(FALSE)
  f <- file.path(d, .EVT_FICHIERS[["csv"]])
  if (!file.exists(f)) return(FALSE)
  x <- .events_lire_csv(f)
  if (is.null(x)) return(FALSE)
  any(vapply(x, function(col) any(grepl("sufosat", col, ignore.case = TRUE,
                                        useBytes = TRUE)), logical(1)))
}
