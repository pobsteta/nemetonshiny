# Hauteur des arbres sans LiDAR (mission 364) : SPOT ou FORMSpoT, le plus
# recent des deux. L'ortho IGN n'est plus jamais utilisee.
#
# Ordre : LiDAR HD, lasR (dans `download_layers()`), puis ici :
#   SPOT si l'annee de son image depasse la derniere annee de FORMSpoT ;
#   sinon FORMSpoT ; si FORMSpoT echoue, SPOT quelle que soit son annee ;
#   sinon aucune hauteur.

#' First opencanopy version that downloads SPOT without a link to open
#' @noRd
CHM_SPOT_MIN_VERSION <- "1.1.0"

# Dossier a part : le dossier `opencanopy/` (cartes tirees de l'ortho) reste
# sur le disque mais n'est plus jamais lu.
CHM_SPOT_DIR <- "chm_spot"

# Derniere annee FORMSpoT quand le catalogue ne repond pas.
FORMSPOT_YEAR_DEFAUT <- 2024L

#' Latest FORMSpoT year published in the STAC catalogue
#'
#' `options(nemetonshiny.theia_year)` overrides. Falls back to 2024 when the
#' catalogue does not answer. FORMS-T keeps `theia_compute_year()`.
#'
#' @return Integer year.
#' @noRd
formspot_latest_year <- function() {
  opt <- suppressWarnings(as.integer(getOption("nemetonshiny.theia_year") %||% NA))
  if (!is.na(opt)) return(opt)
  annees <- tryCatch({
    acces <- nemeton::get_data_source(THEIA_CHM_SOURCE, "FR")$access
    ids <- .formspot_catalogue_ids(acces$stac_catalog, acces$stac_collection)
    suppressWarnings(as.integer(sub("^.*-", "", ids)))
  }, error = function(e) integer(0))
  annees <- annees[!is.na(annees)]
  if (length(annees) == 0L) FORMSPOT_YEAR_DEFAUT else max(annees)
}

# Identifiants des items d'une collection STAC (catalogue public, sans cle).
.formspot_catalogue_ids <- function(api, collection) {
  req <- httr2::request(paste0(sub("/+$", "", api), "/search"))
  req <- httr2::req_url_query(req, collections = collection, limit = 100L)
  req <- httr2::req_timeout(req, 20)
  corps <- httr2::resp_body_json(httr2::req_perform(req))
  vapply(corps$features, function(f) as.character(f$id), character(1))
}

# Version d'opencanopy installee, ou NA.
.opencanopy_version <- function() {
  tryCatch(as.character(utils::packageVersion(.OPENCANOPY_PKG)),
           error = function(e) NA_character_)
}

#' Whether the SPOT engine can be used: "ok", "absent" or "ancien"
#' @noRd
spot_engine_status <- function(version = .opencanopy_version()) {
  if (is.na(version)) return("absent")
  if (utils::compareVersion(version, CHM_SPOT_MIN_VERSION) < 0) return("ancien")
  "ok"
}

# Zone d'interet ecrite pour opencanopy : emprise des parcelles + 50 m.
.chm_spot_aoi <- function(parcels, dir) {
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  chemin <- file.path(dir, "aoi.gpkg")
  l93 <- sf::st_transform(parcels, 2154)
  zone <- sf::st_as_sfc(sf::st_bbox(sf::st_buffer(l93, 50)))
  sf::st_write(sf::st_sf(id = 1L, geometry = zone), chemin,
               delete_dsn = TRUE, quiet = TRUE)
  chemin
}

#' Find and download the most recent summer SPOT image over the project
#'
#' Runs in the isolated Open-Canopy process. The THEIA key is read by the
#' child from its environment; it never goes through arguments or logs.
#'
#' @return list(pan, xs, date, nuages, id).
#' @noRd
spot_fetch_image <- function(parcels, cache_dir, progress_callback = NULL,
                             annule = NULL) {
  dir <- file.path(cache_dir, CHM_SPOT_DIR)
  aoi <- .chm_spot_aoi(parcels, dir)
  # Corps auto-suffisant : il traverse une frontiere de processus.
  enfant <- function(aoi_path, output_dir) {
    getExportedValue("opencanopy", "download_spot_for_aoi")(aoi_path, output_dir)
  }
  run_with_python("opencanopy", enfant,
                  args = list(aoi_path = aoi, output_dir = dir),
                  on_line = function(ln) .chm_forward_line(ln, progress_callback),
                  annule = annule)
}

# Prediction dans le processus isole. Rend les avertissements d'opencanopy
# (couleurs hors du domaine d'apprentissage), qui sinon mourraient avec lui.
.run_spot_chm <- function(aoi_path, output_dir, images, progress_callback,
                          annule = NULL) {
  enfant <- function(aoi_path, output_dir, pan, xs) {
    predire <- getExportedValue("opencanopy", "predict_chm_from_spot")
    args <- list(pan = pan, xs = xs, aoi_path = aoi_path,
                 output_dir = output_dir,
                 progress_callback = function(ev) {
                   cat("__CHM_EV__",
                       jsonlite::toJSON(ev, auto_unbox = TRUE, null = "null"),
                       "\n", sep = "")
                 })
    avert <- character(0)
    withCallingHandlers(
      do.call(predire, args),
      warning = function(w) {
        avert <<- c(avert, conditionMessage(w))
        invokeRestart("muffleWarning")
      })
    avert
  }
  run_with_python("opencanopy", enfant,
                  args = list(aoi_path = aoi_path, output_dir = output_dir,
                              pan = images$pan, xs = images$xs),
                  on_line = function(ln) .chm_forward_line(ln, progress_callback),
                  annule = annule)
}

# La carte couvre-t-elle les parcelles ? Compare dans le CRS de la carte : un
# aller-retour par le WGS84 elargit l'emprise de plus que la marge de 50 m.
.chm_spot_couvre <- function(chm_path, parcels) {
  tryCatch({
    r <- terra::rast(chm_path)
    e <- as.vector(terra::ext(r))
    b <- sf::st_bbox(sf::st_transform(parcels, terra::crs(r)))
    tol <- max(terra::res(r))
    e[["xmin"]] <= b[["xmin"]] + tol && e[["xmax"]] >= b[["xmax"]] - tol &&
      e[["ymin"]] <= b[["ymin"]] + tol && e[["ymax"]] >= b[["ymax"]] - tol
  }, error = function(e) FALSE)
}

# Fiche de la carte en cache, si cette carte couvre les parcelles.
.chm_spot_cache <- function(cache_dir, parcels) {
  dir <- file.path(cache_dir, CHM_SPOT_DIR)
  f <- file.path(dir, "fiche.json")
  if (!file.exists(f) ||
      !.chm_spot_couvre(file.path(dir, "chm_spot_1_5m.tif"), parcels)) return(NULL)
  tryCatch(jsonlite::fromJSON(f), error = function(e) NULL)
}

# Panne de reseau (et non de cle) ?
.chm_est_reseau <- function(msg) {
  grepl("resolve host|Could not connect|Failed to (connect|perform)|[Tt]imeout|timed out|Network is unreachable|Connection (refused|reset)|ne r.pond pas|a r.pondu HTTP 5",
        msg)
}

# Avertissement d'opencanopy sur les couleurs de l'image, s'il y en a un.
.chm_avert_couleurs <- function(avert) {
  grep("plus claire|apprentissage", avert, value = TRUE)
}

#' Canopy height predicted from a SPOT image, cached with its record
#'
#' `chm_spot/fiche.json` records the source, image id and date, model and
#' version. The cached map is reused only for the same image and a covered
#' extent.
#'
#' @return list(chm, pct_masked, source = "spot", info).
#' @noRd
download_chm_spot <- function(parcels, cache_dir, images, rasters = list(),
                              vectors = list(), progress_callback = NULL,
                              annule = NULL) {
  dir <- file.path(cache_dir, CHM_SPOT_DIR)
  chm_path <- file.path(dir, "chm_spot_1_5m.tif")
  fiche_path <- file.path(dir, "fiche.json")
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  fiche <- if (file.exists(fiche_path)) {
    tryCatch(jsonlite::fromJSON(fiche_path), error = function(e) NULL)
  }
  # Sans `pan` / `xs` (catalogue muet), la carte en cache sert quelle que soit
  # la version : rien ne permet de la refaire.
  valide <- !is.null(fiche) &&
    identical(fiche$image_id, as.character(images$id)) &&
    .chm_spot_couvre(chm_path, parcels) &&
    (is.null(images$pan) ||
       identical(fiche$version_opencanopy, .opencanopy_version()))
  if (!valide) {
    # Calcul a part : l'ancienne carte et sa fiche restent tant que la
    # nouvelle n'est pas ecrite.
    neuf <- file.path(dir, "nouveau")
    dir.create(neuf, showWarnings = FALSE)
    on.exit(unlink(neuf, recursive = TRUE), add = TRUE)
    avert <- .run_spot_chm(.chm_spot_aoi(parcels, dir), neuf, images,
                           progress_callback, annule = annule)
    if (!file.copy(file.path(neuf, "chm_spot_1_5m.tif"), chm_path,
                   overwrite = TRUE)) stop("chm_spot_1_5m.tif non ecrit")
    fiche <- list(
      source = "spot",
      image_id = as.character(images$id),
      image_date = format(as.Date(images$date), "%Y-%m-%d"),
      modele = "pvtv2",
      version_opencanopy = .opencanopy_version(),
      avertissements = as.list(as.character(avert))
    )
    jsonlite::write_json(fiche, fiche_path, auto_unbox = TRUE, pretty = TRUE)
  }

  cleaned <- nemeton::sanitize_chm(
    terra::rast(chm_path),
    forest_mask = vectors$bdforet,
    buildings   = .masque_ou_null(vectors$buildings),
    water       = .masque_ou_null(vectors$water_surfaces),
    ndvi        = rasters$ndvi
  )
  list(
    chm        = cleaned$chm_clean,
    pct_masked = cleaned$pct_masked,
    source     = "spot",
    info       = list(
      annee = as.integer(format(as.Date(images$date), "%Y")),
      date = format(as.Date(images$date), "%Y-%m-%d"),
      image_id = as.character(images$id),
      methode = paste(fiche$modele, fiche$version_opencanopy),
      avert_couleurs = length(.chm_avert_couleurs(unlist(fiche$avertissements))) > 0L
    )
  )
}

# Avertissement de telechargement, au format de `download_layers()`.
.chm_avertissement <- function(key, args = list(), message, type = "warning",
                               source = "SPOT") {
  list(type = type, source = source, key = key, args = args, message = message,
       time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
}

# L'arret demande par la personne n'est pas un echec de source.
.chm_echec <- function(e) {
  if (inherits(e, "nemeton_arret_utilisateur")) stop(e)
  e
}

#' Choose the canopy height source when LiDAR HD and lasR gave nothing
#'
#' @return list(chm, pct_masked, source, info, warnings) - `chm` is NULL and
#'   `source` "none" when no source worked.
#' @noRd
choose_chm_without_lidar <- function(parcels, cache_dir, rasters = list(),
                                     vectors = list(), progress_callback = NULL,
                                     on_phase = function(current) NULL,
                                     annule = NULL) {
  avert <- list()
  noter <- function(...) avert[[length(avert) + 1L]] <<- .chm_avertissement(...)
  rien <- function() list(chm = NULL, pct_masked = NULL, source = "none",
                          info = NULL, warnings = avert)
  if (identical(getOption("nemetonshiny.chm"), "none")) return(rien())

  formspot_ok <- theia_chm_enabled()
  annee_fs <- if (formspot_ok) formspot_latest_year() else NA_integer_
  reseau <- FALSE

  # SPOT : on cherche l'image d'abord, sa date decide de l'ordre.
  images <- NULL
  if (chm_auto_enabled()) {
    moteur <- spot_engine_status()
    if (identical(moteur, "ancien")) {
      v <- .opencanopy_version()
      noter("dl_spot_version", list(v, CHM_SPOT_MIN_VERSION),
            paste0("SPOT saut\u00e9 : opencanopy ", v, " (", CHM_SPOT_MIN_VERSION,
                   " requis)."))
    } else if (identical(moteur, "ok")) {
      # Recherche impossible : la carte deja calculee reste valable.
      depuis_cache <- function() {
        fiche <- .chm_spot_cache(cache_dir, parcels)
        if (is.null(fiche)) return(NULL)
        noter("dl_spot_cache", list(), "SPOT : carte en cache r\u00e9utilis\u00e9e.")
        list(id = fiche$image_id, date = fiche$image_date)
      }
      on_phase("chm_phase:spot_search")
      images <- tryCatch(
        spot_fetch_image(parcels, cache_dir, progress_callback, annule = annule),
        error = function(e) {
          e <- .chm_echec(e)
          msg <- conditionMessage(e)
          if (grepl("couvre toute la zone", msg)) {
            noter("dl_spot_deux_scenes", list(), paste0(
              "SPOT : aucune image ne couvre toute la zone (\u00e0 cheval sur ",
              "deux sc\u00e8nes ?)."))
            if (formspot_ok) noter("dl_spot_deux_scenes_formspot", list(),
                                   "Passage \u00e0 FORMSpoT.")
            return(NULL)
          }
          cli::cli_warn("SPOT : {msg}")
          if (grepl("TLD_ACCESS_KEY|Cl. THEIA refus|HTTP 40[13]", msg)) {
            noter("dl_spot_cle", list(), "Cl\u00e9 THEIA absente ou refus\u00e9e.")
            return(depuis_cache())
          }
          if (grepl("not found|is required", msg) && grepl("[Pp]ython|conda|env", msg)) {
            noter("dl_spot_python", list(), "SPOT : environnement Python absent.")
            return(depuis_cache())
          }
          reseau <<- reseau || .chm_est_reseau(msg)
          # Catalogue muet.
          carte <- depuis_cache()
          if (is.null(carte)) noter("dl_spot_echec", list(), "SPOT non disponible.")
          carte
        })
    }
  }

  annee_spot <- if (is.null(images)) NA_integer_ else
    as.integer(format(as.Date(images$date), "%Y"))
  ordre <- c(if (formspot_ok) "formspot", if (!is.null(images)) "spot")
  if (!is.null(images) && formspot_ok && annee_spot > annee_fs) ordre <- rev(ordre)

  for (source in ordre) {
    en_echec <- FALSE
    sortie <- if (source == "formspot") {
      on_phase("chm_phase:theia_formspot")
      tryCatch({
        out <- download_chm_theia(parcels, year = annee_fs,
                                  rasters = rasters, vectors = vectors)
        if (!is.null(out)) out$info <- list(annee = annee_fs)
        out
      }, error = function(e) {
        e <- .chm_echec(e)
        reseau <<- reseau || .chm_est_reseau(conditionMessage(e))
        en_echec <<- TRUE
        noter("dl_formspot_echec", list(conditionMessage(e)),
              paste0("CHM Theia FORMSpoT non disponible: ", conditionMessage(e)),
              source = "Theia FORMSpoT")
        NULL
      })
    } else {
      on_phase("chm_inference_opencanopy")
      tryCatch(
        download_chm_spot(parcels, cache_dir, images, rasters, vectors,
                          progress_callback, annule = annule),
        error = function(e) {
          e <- .chm_echec(e)
          cli::cli_warn("SPOT : {conditionMessage(e)}")
          en_echec <<- TRUE
          noter("dl_spot_echec", list(), "SPOT non disponible.")
          NULL
        })
    }
    if (!is.null(sortie) && !is.null(sortie$chm) &&
        .raster_utilisable(sortie$chm, parcels, paste("chm", source))) {
      # Une hauteur est la : les avis permanents ne degradent pas le calcul.
      avert <- lapply(avert, function(w) {
        if (w$key %in% .CHM_AVIS_PERMANENTS) w$permanent <- TRUE
        w
      })
      return(list(chm = sortie$chm, pct_masked = sortie$pct_masked,
                  source = sortie$source, info = sortie$info, warnings = avert))
    }
    # Carte vide ou refusee sans erreur : on le dit aussi.
    if (!en_echec) {
      nom <- if (source == "formspot") "FORMSpoT" else "SPOT"
      noter(paste0("dl_", source, "_vide"), list(),
            paste0(nom, " : aucune carte exploitable sur la zone."), source = nom)
    }
  }

  noter(if (reseau) "dl_chm_absent_reseau" else "dl_chm_absent", list(),
        if (reseau) "Aucune hauteur : le r\u00e9seau ne r\u00e9pond pas. Relancez plus tard."
        else paste0(
          "Aucune hauteur d'arbres disponible. Enregistrez votre cl\u00e9 THEIA et ",
          "installez opencanopy ", CHM_SPOT_MIN_VERSION, " ou plus, puis relancez."),
        type = "info", source = "CHM")
  rien()
}

#' Badge, tooltip and alert describing the height used by a project
#'
#' @param metadata Project metadata.
#' @return NULL when there is no height, else list(type = "lidar", "spot",
#'   "formspot", "autre" or "ancienne", label, tooltip).
#' @noRd
chm_badge_info <- function(metadata, i18n) {
  src <- metadata$chm_source %||% "none"
  if (identical(src, "none")) return(NULL)
  if (identical(src, "opencanopy")) {
    return(list(type = "ancienne", label = i18n$t("chm_ancienne_methode"),
                tooltip = i18n$t("chm_ancienne_methode_aide")))
  }
  if (src %in% c("lidar_hd", "lasr")) {
    label <- i18n$t("augmented_height_lidar_badge")
    aide <- i18n$t("augmented_height_lidar_tooltip")
    date <- .chm_date_vol_connue(metadata)
    if (is.null(date)) {
      aide <- paste(i18n$t("chm_vol_inconnu"), aide)
    } else {
      date <- as.Date(date)
      label <- sprintf(i18n$t("chm_vol_badge"), label, format(date, "%m/%Y"))
      aide <- paste(sprintf(i18n$t("chm_vol_date"), format(date, "%d/%m/%Y")),
                    aide)
      if (.lidar_vol_ancien(date)) aide <- paste(aide, i18n$t("chm_vol_ancien"))
    }
    return(list(type = "lidar", label = label, tooltip = aide))
  }
  info <- metadata$chm_info
  annee <- if (!is.null(info$annee)) paste0(" ", info$annee) else ""
  base <- i18n$t("augmented_height_ml_badge")
  if (identical(src, "spot")) {
    aide <- i18n$t("chm_spot_aide")
    if (isTRUE(info$avert_couleurs)) {
      aide <- paste(aide, i18n$t("chm_spot_couleurs"))
    }
    if (!is.null(info$date)) {
      aide <- paste(sprintf(i18n$t("chm_spot_date"), info$date), aide)
    }
    return(list(type = "spot", label = paste0(base, " : SPOT", annee),
                tooltip = aide))
  }
  if (identical(src, "theia_formspot")) {
    return(list(type = "formspot", label = paste0(base, " : FORMSpoT", annee),
                tooltip = i18n$t("chm_formspot_aide")))
  }
  list(type = "autre", label = base,
       tooltip = i18n$t("augmented_height_ml_tooltip"))
}

# Carte de hauteur tiree de l'ortho (dossier `opencanopy/`) : ecartee.
.chm_est_ortho <- function(r) {
  any(grepl("/cache/layers/opencanopy/", terra::sources(r), fixed = TRUE))
}

# Carte SPOT du projet, que le coeur ne connait pas.
.chm_spot_du_projet <- function(project_path) {
  f <- file.path(project_path, "cache", "layers", CHM_SPOT_DIR, "chm_spot_1_5m.tif")
  if (!file.exists(f) ||
      !file.exists(file.path(dirname(f), "fiche.json"))) return(NULL)
  r <- tryCatch(terra::rast(f), error = function(e) NULL)
  if (is.null(r) || !isTRUE(.chm_exploitable(r))) return(NULL)
  r
}

# Mention des sources de la hauteur utilisee ("" hors SPOT / FORMSpoT).
chm_attribution <- function(metadata, i18n) {
  switch(metadata$chm_source %||% "none",
         spot = i18n$t("chm_attribution_spot"),
         theia_formspot = i18n$t("chm_attribution_formspot"),
         "")
}

# Ligne du rapport PDF : source, annee et attribution de la hauteur.
chm_report_note <- function(metadata, language = "fr") {
  i18n <- get_i18n(language)
  hauteur <- chm_badge_info(metadata, i18n)
  if (is.null(hauteur)) return(NULL)
  trimws(paste(c(paste0(hauteur$label, "."), chm_attribution(metadata, i18n),
                 chm_coupes_resume(metadata, i18n)), collapse = " "))
}

# Indicateurs qui lisent la carte de hauteur (E2 derive de E1).
.CHM_INDICATEURS <- c(
  "indicateur_a3_microclimat", "indicateur_a4_tamponnement",
  "indicateur_b2_structure", "indicateur_c1_biomasse",
  "indicateur_e1_bois_energie", "indicateur_e2_evitement",
  "indicateur_p1_volume", "indicateur_p2_station",
  "indicateur_p3_qualite_bois", "indicateur_r2_tempete",
  "indicateur_r4_abroutissement", "indicateur_w4_vpd")

# Ce qui distingue une carte d'une autre.
.chm_identite <- function(source, info) {
  paste(c(source %||% "none", info$annee, info$image_id, info$methode),
        collapse = "|")
}

#' Record the height source of a computation, dropping stale values first
#'
#' The height indicators saved from another map are emptied on disk BEFORE the
#' new source is written: the badge never names a source the values do not
#' come from, even if the computation is cancelled.
#'
#' @return TRUE when the map changed.
#' @noRd
.chm_basculer <- function(project_id, source, info, demandes = NULL,
                          reseau = FALSE) {
  meta <- load_project_metadata(project_id)
  if (is.null(meta)) return(FALSE)  # projet sans fiche : rien a perimer
  change <- !identical(.chm_identite(meta$chm_source, meta$chm_info),
                       .chm_identite(source, info))
  if (change) {
    valeurs <- load_indicators(project_id)
    motif <- paste0("^(", paste(.CHM_INDICATEURS, collapse = "|"),
                    ")(_norm|_status)?$")
    cols <- grep(motif, names(valeurs), value = TRUE)
    # Calcul partiel, ou reseau coupe : on garde les valeurs ET leur source.
    # L'ortho, elle, ne se garde pas sur une panne.
    pleines <- cols[vapply(cols, function(x) !all(is.na(valeurs[[x]])), logical(1))]
    # A3, A4 et W4 ne se demandent pas : ils ne rendent pas un calcul partiel.
    portees <- intersect(sub("_(norm|status)$", "", pleines),
                         list_available_indicators(meta))
    partiel <- !is.null(demandes) && !all(portees %in% demandes)
    panne <- reseau && identical(source, "none") &&
      !identical(meta$chm_source, "opencanopy")
    if (length(pleines) > 0L && (partiel || panne)) {
      return(structure(FALSE, garde = valeurs[cols]))
    }
    if (length(cols) > 0L) {
      for (col in cols) valeurs[[col]][] <- NA
      save_indicators(project_id, valeurs)
    }
  }
  maj <- list(chm_source = source, chm_info = info)
  # Les coupes notees se rapportaient a l'ancienne mesure.
  if (change) maj <- c(maj, list(chm_coupes = NULL))
  update_project_metadata(project_id, maj)
  change
}

# Hauteur MESUREE (LiDAR HD, lasR, drone), d'apres le libelle du coeur. Une
# carte predite (SPOT, FORMSpoT, ortho) ne decoupe pas les houppiers.
.chm_libelle_mesure <- function(libelle) {
  isTRUE(grepl("^(LiDAR HD|drone)", libelle %||% ""))
}
.chm_mesure <- function(chm) .chm_libelle_mesure(attr(chm, "nemeton_chm_layer"))

# Source du fichier de houppiers, ecrite a cote de lui.
.houppiers_fichier_source <- function(gpkg) paste0(gpkg, ".source")
.houppiers_noter_source <- function(project_id, libelle) {
  p <- .houppiers_cache_path(project_id)
  if (!is.null(p)) writeLines(libelle %||% "", .houppiers_fichier_source(p))
  invisible()
}
.houppiers_source_sure <- function(gpkg, meta = NULL) {
  f <- .houppiers_fichier_source(gpkg)
  if (file.exists(f)) {
    return(.chm_libelle_mesure(readLines(f, n = 1L, warn = FALSE)))
  }
  # Fichier anterieur aux `.source` : la fiche du projet fait foi.
  isTRUE(meta$chm_source %in% c("lidar_hd", "lasr")) &&
    identical(meta$houppiers$statut, "ok")
}

# Avis qui reviendront a chaque calcul tant que le poste ou la zone ne change pas.
.CHM_AVIS_PERMANENTS <- c("dl_spot_deux_scenes", "dl_spot_deux_scenes_formspot",
                          "dl_spot_version", "dl_spot_python")

.chm_avis_degradants <- function(avis) {
  Filter(function(w) !(is.list(w) && isTRUE(w$permanent)), avis)
}
