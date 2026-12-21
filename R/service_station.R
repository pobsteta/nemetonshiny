# Import d'un livrable de station (mission 313, ADR 0007 de nemetonplateforme)
#
# Un livrable = un GeoTIFF de gradients + son contrat `station-gradients.json`,
# produit hors de l'app (sylvostation). Ici : validation par le coeur, copie
# DECOUPEE dans le projet (jamais un lien), moyenne par UGF. Aucune logique
# metier : tout calcul passe par `nemeton::valider_station_gradients()` et
# `nemeton::moyenne_station_ugf()`. Rien n'est utilise comme covariable
# (mission 314).

# Tampon (m) autour de l'emprise des UGF pour la copie decoupee (ADR 0007).
STATION_TAMPON_M <- 300

# Couverture minimale d'une UGF pour qu'une moyenne soit gardee (ADR 0007).
STATION_COUVERTURE_MIN <- 0.5

# Seules ces bandes peuvent etre covariables (decision 2 : `trophic` ne l'est pas).
.STATION_BANDES_COVARIABLES <- c("hydric", "bioclim")

#' Erreur d'import de station
#' @param cle Cle i18n du message.
#' @param classe Classe d'erreur (suffixe).
#' @param detail Detail brut (message du coeur), ajoute apres le message traduit.
#' @noRd
.station_abort <- function(cle, classe, detail = NULL, args = list()) {
  stop(structure(
    class = c(paste0("nemetonshiny_station_", classe), "nemetonshiny_station", "error", "condition"),
    list(message = paste(c(cle, detail), collapse = " | "), call = NULL,
         cle = cle, detail = detail, args = args)
  ))
}

#' Message d'erreur d'import en clair (FR/EN)
#'
#' Les classes d'erreur du coeur (`nemeton_station_*`) et celles de l'app
#' (`nemetonshiny_station_*`) sont traduites ; le detail brut du coeur suit.
#' @param e Condition.
#' @param i18n Objet i18n.
#' @return Character(1).
#' @noRd
station_message_erreur <- function(e, i18n) {
  cls <- class(e)
  cle <- NULL
  detail <- NULL
  if (inherits(e, "nemetonshiny_station")) {
    cle <- e$cle
    detail <- e$detail
    txt <- i18n$t(cle)
    if (length(e$args)) txt <- do.call(sprintf, c(list(txt), e$args))
  } else {
    cle <- switch(
      sub("^nemeton_station_", "", cls[grepl("^nemeton_station_", cls)][1L] %||% ""),
      introuvable = "station_err_introuvable",
      json = "station_err_json",
      version = "station_err_version",
      champ = "station_err_champ",
      invalide = "station_err_invalide",
      tif = "station_err_tif",
      grille = "station_err_grille",
      bande = "station_err_bande",
      "station_err_generique"
    )
    txt <- i18n$t(cle)
    detail <- conditionMessage(e)
  }
  if (!is.null(detail) && nzchar(paste(detail, collapse = ""))) {
    txt <- paste0(txt, " (", paste(detail, collapse = " "), ")")
  }
  txt
}

#' Nettoie un nom de producteur pour en faire un nom de dossier
#' @noRd
.station_slug <- function(x) {
  x <- tolower(as.character(x)[1L])
  x <- gsub("[^a-z0-9_-]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  if (is.na(x) || !nzchar(x)) "inconnu" else x
}

#' Contrat -> liste ecrite en JSON (valeurs NULL gardees en `null`)
#' @noRd
.station_ecrire_contrat <- function(contrat, chemin) {
  contrat <- unclass(contrat)
  jsonlite::write_json(contrat, chemin, auto_unbox = TRUE, null = "null",
                       digits = NA, pretty = TRUE)
  invisible(chemin)
}

#' Emprise d'un SpatRaster/ensemble d'UGF -> liste xmin/ymin/xmax/ymax
#' @noRd
.station_emprise <- function(x) {
  e <- as.vector(terra::ext(x))
  list(xmin = unname(e[["xmin"]]), ymin = unname(e[["ymin"]]),
       xmax = unname(e[["xmax"]]), ymax = unname(e[["ymax"]]))
}

#' Importe un livrable de station dans un projet
#'
#' @param contrat Chemin du `station-gradients.json` (le GeoTIFF et les
#'   fichiers optionnels `incertitude.tif`, `types.tif` sont lus a cote).
#' @param ugf `sf` des UGF, avec une colonne identifiant.
#' @param project_path Dossier du projet.
#' @param id Nom de la colonne identifiant de `ugf` (defaut `ug_id`).
#' @param tampon_m Tampon (m) autour de l'emprise des UGF.
#' @param couverture_min Couverture minimale (0-1) d'une UGF.
#'
#' @return Liste : `producteur`, `dossier`, `contrat` (copie, validee),
#'   `moyennes` (data.frame), `exclues` (identifiants), `ancien` (dossier de
#'   l'ancien livrable range, ou NULL), `fichiers`.
#' @noRd
importer_livrable_station <- function(contrat, ugf, project_path, id = "ug_id",
                                      tampon_m = STATION_TAMPON_M,
                                      couverture_min = STATION_COUVERTURE_MIN) {
  # 1. Les fichiers `synth_` (donnees de synthese) sont refuses d'emblee.
  if (any(grepl("^synth_", basename(contrat)))) {
    .station_abort("station_err_synth", "synth", basename(contrat))
  }
  dossier_src <- dirname(contrat)

  # 2. Validation par le coeur (contrat seul, puis avec le GeoTIFF).
  ct <- nemeton::valider_station_gradients(contrat, tif = NA)
  fichier <- ct[["fichier"]] %||% "gradients.tif"
  if (grepl("^synth_", basename(fichier))) {
    .station_abort("station_err_synth", "synth", basename(fichier))
  }
  ct <- nemeton::valider_station_gradients(contrat)
  tif_src <- file.path(dossier_src, fichier)

  if (!inherits(ugf, "sf") || nrow(ugf) == 0L || is.na(sf::st_crs(ugf))) {
    .station_abort("station_err_ugf", "ugf")
  }
  if (!id %in% names(ugf)) .station_abort("station_err_ugf", "ugf")

  producteur <- .station_slug(ct$producteur$nom)
  dossier <- file.path(project_path, "station", producteur)
  r <- terra::rast(tif_src)

  # 3. Decoupage : emprise des UGF (dans le CRS du raster) + tampon, calee
  # sur la grille, bornee a l'emprise du raster.
  u <- sf::st_transform(ugf, sf::st_crs(terra::crs(r)))
  bb <- sf::st_bbox(u)
  zone <- terra::ext(bb[["xmin"]] - tampon_m, bb[["xmax"]] + tampon_m,
                     bb[["ymin"]] - tampon_m, bb[["ymax"]] + tampon_m)
  commun <- terra::intersect(zone, terra::ext(r))
  if (is.null(commun)) {
    .station_abort("station_err_hors_emprise", "hors_emprise")
  }
  coupe <- terra::crop(r, zone, snap = "out")

  # 4. Un import remplace l'actif mais garde l'ancien (sous-dossier date).
  ancien <- NULL
  fichiers_actifs <- c("gradients.tif", "station-gradients.json", "incertitude.tif",
                       "types.tif", "moyennes_ugf.csv")
  if (file.exists(file.path(dossier, "station-gradients.json"))) {
    date_old <- tryCatch(
      jsonlite::read_json(file.path(dossier, "station-gradients.json"))$date_calcul,
      error = function(e) NULL
    )
    stamp <- gsub("[^0-9TZ]", "", as.character(date_old %||% format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC")))
    if (!nzchar(stamp)) stamp <- format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC")
    ancien <- file.path(dossier, "anciens", stamp)
    k <- 1L
    while (dir.exists(ancien)) {
      k <- k + 1L
      ancien <- file.path(dossier, "anciens", paste0(stamp, "-", k))
    }
    dir.create(ancien, recursive = TRUE)
    for (f in fichiers_actifs) {
      p <- file.path(dossier, f)
      if (file.exists(p)) file.rename(p, file.path(ancien, f))
    }
  }
  dir.create(dossier, recursive = TRUE, showWarnings = FALSE)

  # 5. Copie decoupee + contrat mis a jour, puis revalidation par le coeur.
  terra::writeRaster(coupe, file.path(dossier, "gradients.tif"), overwrite = TRUE)
  for (f in c("incertitude.tif", "types.tif")) {
    p <- file.path(dossier_src, f)
    if (file.exists(p)) {
      terra::writeRaster(terra::crop(terra::rast(p), zone, snap = "out"),
                         file.path(dossier, f), overwrite = TRUE,
                         datatype = if (f == "types.tif") "INT4S" else "FLT4S")
    }
  }
  e_new <- .station_emprise(coupe)
  copie <- unclass(ct)
  copie$origine <- list(emprise_calcul = ct$emprise, emprise_decoupage = e_new)
  copie$emprise <- e_new
  copie$fichier <- "gradients.tif"
  copie$grille$nb_colonnes <- terra::ncol(coupe)
  copie$grille$nb_lignes <- terra::nrow(coupe)
  copie$grille$xmin <- e_new$xmin
  copie$grille$ymax <- e_new$ymax
  chemin_copie <- file.path(dossier, "station-gradients.json")
  .station_ecrire_contrat(copie, chemin_copie)
  ct_copie <- nemeton::valider_station_gradients(chemin_copie)

  # 6. Moyenne par UGF sur la copie (UGF reprojetees vers le CRS du raster).
  moy <- nemeton::moyenne_station_ugf(ugf, file.path(dossier, "gradients.tif"),
                                      contrat = ct_copie, couverture_min = couverture_min,
                                      id = id)
  # `trophic` n'est jamais covariable, quel que soit le contrat (decision 2).
  moy$utilisable_covariable <- moy$utilisable_covariable &
    moy$bande %in% .STATION_BANDES_COVARIABLES
  moy$part_extrapolee <- ct_copie$validation$part_extrapolee
  exclues <- vapply(split(moy$moyenne, moy$ugf), function(v) all(is.na(v)), logical(1))
  exclues <- names(exclues)[exclues]
  moy$exclue <- as.character(moy$ugf) %in% exclues
  utils::write.csv(moy, file.path(dossier, "moyennes_ugf.csv"),
                   row.names = FALSE, fileEncoding = "UTF-8")

  list(
    producteur = producteur,
    dossier = dossier,
    contrat = ct_copie,
    moyennes = moy,
    exclues = exclues,
    ancien = ancien,
    fichiers = list.files(dossier, recursive = FALSE)
  )
}

#' Relit le livrable actif d'un projet (copie + moyennes), ou NULL
#' @noRd
lire_livrable_station <- function(project_path, producteur = "sylvostation") {
  dossier <- file.path(project_path, "station", producteur)
  json <- file.path(dossier, "station-gradients.json")
  csv <- file.path(dossier, "moyennes_ugf.csv")
  if (!file.exists(json) || !file.exists(csv)) return(NULL)
  moy <- utils::read.csv(csv, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  list(producteur = producteur, dossier = dossier,
       contrat = nemeton::valider_station_gradients(json, tif = NA),
       moyennes = moy, exclues = unique(as.character(moy$ugf[moy$exclue])))
}

#' Livrable actif d'un projet, quel que soit le producteur (mission 314)
#'
#' Les dossiers `station/<producteur>/` portant `moyennes_ugf.csv` et le contrat
#' sont des candidats (`anciens/` est ignore) ; sans ambiguite on prend le seul,
#' sinon le plus recemment importe. **Un seul livrable par analyse** : jamais de
#' melange.
#' @param project_path Dossier du projet (ou `NULL`).
#' @return Comme [lire_livrable_station()], ou `NULL`.
#' @noRd
livrable_station_actif <- function(project_path) {
  if (is.null(project_path) || !nzchar(project_path)) return(NULL)
  racine <- file.path(project_path, "station")
  if (!dir.exists(racine)) return(NULL)
  prod <- setdiff(list.dirs(racine, full.names = FALSE, recursive = FALSE), c("", "anciens"))
  ok <- prod[file.exists(file.path(racine, prod, "moyennes_ugf.csv")) &
               file.exists(file.path(racine, prod, "station-gradients.json"))]
  if (!length(ok)) return(NULL)
  if (length(ok) > 1L) {
    t <- file.mtime(file.path(racine, ok, "moyennes_ugf.csv"))
    ok <- ok[order(t, decreasing = TRUE)][1L]
  }
  tryCatch(lire_livrable_station(project_path, ok), error = function(e) NULL)
}

#' Mentions affichees avec un livrable de station
#'
#' Producteur, SER, date du calcul (heure de Paris), "carte non validee",
#' accord de cle, part extrapolee, UGF exclues avec leur liste.
#'
#' @param res Resultat de [importer_livrable_station()] ou [lire_livrable_station()].
#' @param i18n Objet i18n.
#' @return Vecteur de caracteres, une mention par element.
#' @noRd
station_mentions <- function(res, i18n) {
  ct <- res$contrat
  pct <- function(x) format(round(100 * x, 1), nsmall = 1, decimal.mark = if (i18n$language == "fr") "," else ".")
  num <- function(x) format(round(x, 3), nsmall = 3, decimal.mark = if (i18n$language == "fr") "," else ".")
  d <- as.POSIXct(ct$date_calcul, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  date_txt <- format(d, "%d/%m/%Y %H:%M", tz = "Europe/Paris")
  ms <- c(
    sprintf(i18n$t("station_producteur"), ct$producteur$nom, ct$producteur$version),
    sprintf(i18n$t("station_ser"), ct$ser),
    sprintf(i18n$t("station_date_calcul"), date_txt)
  )
  if (identical(ct$validation$statut, "non_valide")) {
    ms <- c(ms, i18n$t("station_carte_non_validee"))
  }
  ms <- c(
    ms,
    sprintf(i18n$t("station_accord_cle"), num(ct$validation$accord_cle$valeur),
            num(ct$validation$accord_cle$critere)),
    sprintf(i18n$t("station_part_extrapolee"), pct(ct$validation$part_extrapolee)),
    sprintf(i18n$t("station_ugf_exclues"), length(res$exclues))
  )
  if (length(res$exclues)) {
    ms <- c(ms, sprintf(i18n$t("station_ugf_exclues_liste"),
                        paste(res$exclues, collapse = ", ")))
  }
  ms
}

#' UGF du projet (une geometrie par `ug_id`), pour l'import de station
#' @return `sf` avec une colonne `ug_id`, ou NULL si le projet n'a pas d'UGF.
#' @noRd
.station_ugf_projet <- function(project_id) {
  d <- load_ug_data(project_id)
  if (is.null(d) || is.null(d$tenements) || nrow(d$tenements) == 0L) return(NULL)
  t <- d$tenements
  t <- t[!is.na(t$ug_id) & nzchar(t$ug_id), , drop = FALSE]
  if (nrow(t) == 0L) return(NULL)
  g <- lapply(split(seq_len(nrow(t)), t$ug_id), function(i) sf::st_union(sf::st_geometry(t)[i]))
  sf::st_sf(ug_id = names(g), geometry = do.call(c, unname(g)), crs = sf::st_crs(t))
}
