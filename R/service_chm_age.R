# Age du LiDAR et coupes posterieures a la mesure (mission 365, regle du
# paragraphe 1 de la spec d'opencanopy).

# Au-dela, SPOT et FORMSpoT passent devant le LiDAR.
CHM_LIDAR_AGE_MAX_ANS <- 5L

# Surface coupee (m2) a partir de laquelle une UGF est signalee : environ dix
# pixels SUFOSAT, pour ne pas signaler un bord de coupe voisine.
CHM_COUPE_SURFACE_MIN_M2 <- 1000

#' End date of the oldest LiDAR HD flight over the parcels
#'
#' Read in the IGN metadata layer (`date_fin_acquisition`) BEFORE any tile is
#' downloaded.
#'
#' @return A Date, NA when the layer does not give it.
#' @noRd
lidar_date_vol <- function(parcels) {
  tryCatch({
    zone <- sf::st_bbox(sf::st_buffer(sf::st_transform(parcels, 2154), 50))
    bbox <- sf::st_bbox(sf::st_transform(sf::st_as_sfc(zone), 4326))
    dalles <- query_lidar_wfs(.LIDAR_METADATA_LAYER, bbox)
    fins <- substr(as.character(dalles[["date_fin_acquisition"]]), 1L, 10L)
    fins <- fins[grepl("^\\d{4}-\\d{2}-\\d{2}$", fins)]
    if (length(fins) == 0L) as.Date(NA) else min(as.Date(fins))
  }, error = function(e) as.Date(NA))
}

# Vol de plus de 5 ans a la date du calcul ? Date inconnue : non.
.lidar_vol_ancien <- function(date_vol, aujourdhui = Sys.Date()) {
  if (length(date_vol) != 1L || is.na(date_vol)) return(FALSE)
  limite <- seq(as.Date(date_vol), by = paste(CHM_LIDAR_AGE_MAX_ANS, "years"),
                length.out = 2L)[2L]
  aujourdhui > limite
}

#' Cut date of each parcel
#'
#' The only function that reads the cut source (SUFOSAT today, nemetonsar
#' later). For each parcel, the date is the most recent one since which at
#' least `CHM_COUPE_SURFACE_MIN_M2` has been cut.
#'
#' @param units sf parcels / UGFs.
#' @param coupes list(dates, proba) of SUFOSAT rasters; dates coded YYDDD.
#' @return data.frame(ligne, date_coupe), NA when no cut.
#' @noRd
parcelles_coupes <- function(units, coupes, min_proba = 0.9) {
  r <- coupes$dates[[1]]
  names(r) <- "dates"
  if (!is.null(coupes$proba)) {
    p <- coupes$proba[[1]]
    names(p) <- "proba"
    r <- c(r, p)
  }
  u <- sf::st_transform(sf::st_geometry(units), terra::crs(r))
  aire <- prod(terra::res(r))
  if (terra::is.lonlat(r)) aire <- 100  # pixel SUFOSAT de 10 m
  px <- terra::extract(r, terra::vect(u), exact = TRUE)
  ex <- split(px, factor(px$ID, levels = seq_along(u)))
  dates <- vapply(ex, function(df) {
    ok <- !is.na(df$dates) & df$dates > 0
    if ("proba" %in% names(df)) {
      ok <- ok & !is.na(df$proba) & df$proba >= min_proba * 100
    }
    if (!any(ok)) return(NA_character_)
    code <- as.integer(df$dates[ok])
    o <- order(code, decreasing = TRUE)
    assez <- which(cumsum(df$fraction[ok][o] * aire) >=
                     CHM_COUPE_SURFACE_MIN_M2)
    if (length(assez) == 0L) return(NA_character_)
    d <- code[o][assez[1L]]
    format(as.Date(sprintf("%d-01-01", 2000L + d %/% 1000L)) +
             d %% 1000L - 1L)
  }, character(1))
  data.frame(ligne = seq_along(dates),
             date_coupe = as.Date(unname(dates)))
}

# Date de la mesure qui porte la hauteur, ou NA. FORMSpoT ne donne qu'une
# annee : le debut de l'ete, par prudence (une coupe de l'ete est signalee).
.chm_date_mesure <- function(metadata) {
  info <- metadata$chm_info
  date <- switch(metadata$chm_source %||% "none",
                 lidar_hd = , lasr = info$date_vol,
                 spot = info$date,
                 theia_formspot = if (!is.null(info$annee)) {
                   paste0(info$annee, "-06-01")
                 })
  if (is.null(date)) as.Date(NA) else as.Date(date)
}

# Identifiant des lignes, le meme au calcul et a l'affichage.
.chm_ids <- function(units) {
  as.character(units[["ug_id"]] %||% units[["id"]] %||% seq_len(nrow(units)))
}

#' Which parcels were cut since the height was measured
#'
#' @return list(statut, ids, dates) with statut "ok", "desactivees",
#'   "illisibles" or "date_inconnue".
#' @noRd
chm_coupes_depuis <- function(units, metadata, coupes, active = TRUE) {
  rien <- function(statut) list(statut = statut, ids = list(), dates = list())
  if (!active) return(rien("desactivees"))
  if (is.null(coupes)) return(rien("illisibles"))
  mesure <- .chm_date_mesure(metadata)
  if (is.na(mesure)) return(rien("date_inconnue"))
  lu <- tryCatch(
    parcelles_coupes(units, coupes, metadata$sufosat$min_proba %||% 0.9),
    error = function(e) {
      cli::cli_warn("Coupes : {conditionMessage(e)}")
      NULL
    })
  if (is.null(lu)) return(rien("illisibles"))
  apres <- !is.na(lu$date_coupe) & lu$date_coupe > mesure
  list(statut = "ok", ids = as.list(.chm_ids(units)[apres]),
       dates = as.list(format(lu$date_coupe[apres])))
}

# Ecrit dans la fiche du projet les coupes posterieures a la hauteur retenue.
.chm_noter_coupes <- function(project_id, units, coupes, active) {
  meta <- load_project_metadata(project_id)
  if (is.null(meta) || identical(meta$chm_source %||% "none", "none")) {
    return(invisible())
  }
  update_project_metadata(
    project_id,
    list(chm_coupes = chm_coupes_depuis(units, meta, coupes, active)))
  invisible()
}

#' Cut warning of each row, for the parcel sheet and the tables
#'
#' @return NULL when there is no height, else one string per id ("" when the
#'   cuts were checked and the parcel has none).
#' @noRd
chm_coupes_libelles <- function(metadata, ids, i18n) {
  if (identical(metadata$chm_source %||% "none", "none")) return(NULL)
  coupes <- metadata$chm_coupes
  statut <- coupes$statut %||% "non_verifiees"
  if (!identical(statut, "ok")) {
    return(rep(i18n$t(paste0("chm_coupes_", statut)), length(ids)))
  }
  ifelse(as.character(ids) %in% unlist(coupes$ids),
         i18n$t("chm_coupee"), "")
}

# Resume pour la Synthese et le rapport.
chm_coupes_resume <- function(metadata, i18n) {
  if (identical(metadata$chm_source %||% "none", "none")) return("")
  coupes <- metadata$chm_coupes
  statut <- coupes$statut %||% "non_verifiees"
  if (!identical(statut, "ok")) return(i18n$t(paste0("chm_coupes_", statut)))
  n <- length(unlist(coupes$ids))
  if (n == 0L) "" else sprintf(i18n$t("chm_coupees_nombre"), n)
}

# Projet existant : relire la date du vol sans rien recalculer. Rend le
# `chm_info` complete, ou NULL s'il n'y a rien a relire.
.chm_info_date_relue <- function(metadata, date_vol) {
  if (!isTRUE(metadata$chm_source %in% c("lidar_hd", "lasr")) ||
      !is.null(metadata$chm_info$date_vol) || is.na(date_vol)) return(NULL)
  c(as.list(metadata$chm_info), list(date_vol = format(date_vol)))
}

# Lecture de la date hors du fil de Shiny.
.lidar_date_vol_async <- function(parcels) {
  promises::future_promise({
    lidar_date_vol(parcels)
  }, seed = NULL)
}
