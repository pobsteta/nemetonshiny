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

# Producteur du groupe "Peuplement" (mission 382) : il a son propre livrable
# actif ; tous les autres producteurs forment le groupe "Station".
STATION_PRODUCTEUR_PEUPLEMENT <- "typopeuplement"

# Bandes de hauteur (m) montrees pour le groupe "Peuplement".
.STATION_BANDES_PEUPLEMENT <- c("h_pot", "h_pot_sd")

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
    # Un coeur trop ancien refuse `accord_cle: null` comme un mauvais type : le
    # contrat n'y est pour rien, c'est nemeton qu'il faut mettre a jour.
    if (grepl("/validation/accord_cle\\b[^\n]*type object attendu",
              paste(detail, collapse = "\n"), perl = TRUE)) {
      return(i18n$t("station_err_nemeton_ancien"))
    }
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

.STATION_FICHIERS_ACTIFS <- c("gradients.tif", "station-gradients.json", "incertitude.tif",
                              "type_station.tif", "types.tif", "legende_types.csv",
                              "type_peuplement.tif", "correspondance_types.csv", "moyennes_ugf.csv", "empreinte_ugf.json")

#' Date du contrat (UTC, fractions de seconde acceptees) -> POSIXct
#' @noRd
.station_date_utc <- function(x) {
  x <- sub("\\.[0-9]+(Z)?$", "Z", as.character(x)[1L])
  as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

#' Nom de dossier horodate (UTC) pour ranger un ancien livrable
#' @noRd
.station_horodatage <- function(date_old) {
  d <- .station_date_utc(date_old %||% NA)
  if (is.na(d)) d <- Sys.time()
  format(d, "%Y%m%dT%H%M%SZ", tz = "UTC")
}

#' Empreinte (hash) de chaque UGF : identifiant -> hash de la geometrie
#' @noRd
.station_empreintes_ugf <- function(ugf, id = "ug_id") {
  g <- sf::st_geometry(ugf)
  ids <- as.character(ugf[[id]])
  h <- vapply(seq_along(g), function(i) rlang::hash(sf::st_as_binary(g[i])), character(1))
  list(crs = sf::st_crs(ugf)$input %||% NA_character_,
       ugf = stats::setNames(as.list(h), ids))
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
#'   fichiers optionnels `incertitude.tif`, `type_station.tif` sont lus a cote).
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

  # 4. Copie decoupee dans un dossier de travail (l'actif n'est pas touche
  # tant que la nouvelle copie n'est pas ecrite, revalidee et moyennee).
  dir.create(file.path(project_path, "station"), recursive = TRUE, showWarnings = FALSE)
  travail <- file.path(project_path, "station", paste0(".import_", producteur))
  unlink(travail, recursive = TRUE)
  dir.create(travail, recursive = TRUE)
  reussi <- FALSE
  on.exit(if (!reussi) unlink(travail, recursive = TRUE), add = TRUE)

  terra::writeRaster(coupe, file.path(travail, "gradients.tif"), overwrite = TRUE)
  # type_peuplement.tif : quatre bandes dont une appartenance decimale -> FLT4S.
  for (f in c("incertitude.tif", "type_station.tif", "type_peuplement.tif")) {
    p <- file.path(dossier_src, f)
    if (file.exists(p)) {
      terra::writeRaster(terra::crop(terra::rast(p), zone, snap = "out"),
                         file.path(travail, f), overwrite = TRUE,
                         datatype = if (f == "type_station.tif") "INT4S" else "FLT4S")
    }
  }
  # Libelles des types (facultatif, mission 326) : copie telle quelle a cote de type_station.tif
  leg <- file.path(dossier_src, "legende_types.csv")
  if (file.exists(leg)) file.copy(leg, file.path(travail, "legende_types.csv"), overwrite = TRUE)
  cor <- file.path(dossier_src, "correspondance_types.csv")
  if (file.exists(cor)) file.copy(cor, file.path(travail, "correspondance_types.csv"), overwrite = TRUE)
  e_new <- .station_emprise(coupe)
  copie <- unclass(ct)
  copie$origine <- list(emprise_calcul = ct$emprise, emprise_decoupage = e_new)
  copie$emprise <- e_new
  copie$fichier <- "gradients.tif"
  copie$grille$nb_colonnes <- terra::ncol(coupe)
  copie$grille$nb_lignes <- terra::nrow(coupe)
  copie$grille$xmin <- e_new$xmin
  copie$grille$ymax <- e_new$ymax
  chemin_copie <- file.path(travail, "station-gradients.json")
  .station_ecrire_contrat(copie, chemin_copie)
  ct_copie <- nemeton::valider_station_gradients(chemin_copie)

  # 5. Moyenne par UGF sur la copie (UGF reprojetees vers le CRS du raster).
  moy <- nemeton::moyenne_station_ugf(ugf, file.path(travail, "gradients.tif"),
                                      contrat = ct_copie, couverture_min = couverture_min,
                                      id = id)
  # `trophic` n'est jamais covariable, quel que soit le contrat (decision 2).
  moy$utilisable_covariable <- moy$utilisable_covariable &
    moy$bande %in% .STATION_BANDES_COVARIABLES
  moy$part_extrapolee <- ct_copie$validation$part_extrapolee
  exclues <- vapply(split(moy$moyenne, moy$ugf), function(v) all(is.na(v)), logical(1))
  exclues <- names(exclues)[exclues]
  moy$exclue <- as.character(moy$ugf) %in% exclues
  utils::write.csv(moy, file.path(travail, "moyennes_ugf.csv"),
                   row.names = FALSE, fileEncoding = "UTF-8")
  # Empreinte des geometries d'UGF a l'import (mission 315) : sert a dire plus
  # tard si les UGF ont change.
  jsonlite::write_json(.station_empreintes_ugf(ugf, id),
                       file.path(travail, "empreinte_ugf.json"),
                       auto_unbox = TRUE, pretty = TRUE)

  # 6. Tout est pret : l'ancien actif est range, puis la nouvelle copie prend sa place.
  ancien <- NULL
  if (file.exists(file.path(dossier, "station-gradients.json"))) {
    date_old <- tryCatch(
      jsonlite::read_json(file.path(dossier, "station-gradients.json"))$date_calcul,
      error = function(e) NULL
    )
    stamp <- .station_horodatage(date_old)
    ancien <- file.path(dossier, "anciens", stamp)
    k <- 1L
    while (dir.exists(ancien)) {
      k <- k + 1L
      ancien <- file.path(dossier, "anciens", paste0(stamp, "-", k))
    }
    dir.create(ancien, recursive = TRUE)
    for (f in .STATION_FICHIERS_ACTIFS) {
      p <- file.path(dossier, f)
      if (file.exists(p)) file.rename(p, file.path(ancien, f))
    }
  }
  dir.create(dossier, recursive = TRUE, showWarnings = FALSE)
  for (f in list.files(travail)) file.rename(file.path(travail, f), file.path(dossier, f))
  unlink(travail, recursive = TRUE)
  reussi <- TRUE
  moy$ugf <- as.character(moy$ugf)

  list(
    producteur = producteur,
    dossier = dossier,
    contrat = ct_copie,
    moyennes = moy,
    exclues = exclues,
    ancien = ancien,
    # Ancien nom seul : non lu (pas de repli), l'interface le dit.
    types_ancien_nom = file.exists(file.path(dossier_src, "types.tif")) &&
      !file.exists(file.path(dossier_src, if (producteur == STATION_PRODUCTEUR_PEUPLEMENT)
        "type_peuplement.tif" else "type_station.tif")),
    fichiers = list.files(dossier, recursive = FALSE)
  )
}

#' Producteur du livrable actif (UNE seule regle, partagee par l'app)
#'
#' Un dossier de `station/` est un livrable actif s'il ne commence pas par un
#' point (dossier de travail d'un import), n'est pas `anciens` et porte le
#' contrat ET les moyennes. Plusieurs : le plus recemment ecrit. Un actif par
#' `groupe` : "station" (tout producteur sauf typopeuplement) ou "peuplement".
#' @noRd
.station_producteur_actif <- function(project_path, groupe = "station") {
  if (is.null(project_path) || !nzchar(project_path)) return(NULL)
  base <- file.path(project_path, "station")
  if (!dir.exists(base)) return(NULL)
  c0 <- list.dirs(base, recursive = FALSE, full.names = FALSE)
  c0 <- c0[!startsWith(c0, ".") & c0 != "anciens"]
  c0 <- c0[(c0 == STATION_PRODUCTEUR_PEUPLEMENT) == (groupe == "peuplement")]
  c0 <- c0[file.exists(file.path(base, c0, "station-gradients.json")) &
             file.exists(file.path(base, c0, "moyennes_ugf.csv"))]
  if (!length(c0)) return(NULL)
  mt <- file.mtime(file.path(base, c0, "moyennes_ugf.csv"))
  c0[order(mt, decreasing = TRUE)][1L]
}

#' Relit le livrable actif d'un projet (copie + moyennes), ou NULL
#'
#' Sans `producteur`, relit celui present sous `station/` (le plus recent s'il y
#' en a plusieurs) : la porte est generique (ADR 0007, decision 1).
#' @noRd
lire_livrable_station <- function(project_path, producteur = NULL) {
  base <- file.path(project_path, "station")
  if (is.null(producteur)) producteur <- .station_producteur_actif(project_path)
  if (is.null(producteur)) return(NULL)
  dossier <- file.path(base, producteur)
  json <- file.path(dossier, "station-gradients.json")
  csv <- file.path(dossier, "moyennes_ugf.csv")
  if (!file.exists(json) || !file.exists(csv)) return(NULL)
  moy <- utils::read.csv(csv, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  emp <- file.path(dossier, "empreinte_ugf.json")
  list(producteur = producteur, dossier = dossier,
       contrat = nemeton::valider_station_gradients(json, tif = NA),
       moyennes = moy, exclues = unique(as.character(moy$ugf[moy$exclue])),
       empreintes = if (file.exists(emp)) jsonlite::read_json(emp) else NULL)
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
  tryCatch(lire_livrable_station(project_path), error = function(e) NULL)
}

#' Livrable actif de typopeuplement (groupe "Peuplement"), ou NULL
#' @noRd
livrable_peuplement_actif <- function(project_path) {
  tryCatch({
    p <- .station_producteur_actif(project_path, "peuplement")
    if (is.null(p)) NULL else lire_livrable_station(project_path, p)
  }, error = function(e) NULL)
}

#' Mention de l'accord de cle ; `null` au contrat : "sans objet" et la raison
#' @noRd
.station_mention_accord <- function(ct, i18n) {
  a <- ct$validation$accord_cle
  if (is.null(a)) {
    raison <- ct$validation$accord_cle_raison
    return(paste(c(i18n$t("station_accord_sans_objet"), as.character(raison)), collapse = " "))
  }
  num <- function(x) format(round(x, 3), nsmall = 3,
                            decimal.mark = if (i18n$language == "fr") "," else ".")
  sprintf(i18n$t("station_accord_cle"), num(a$valeur), num(a$critere))
}

#' Nom affiche d'une bande (memes mots que le selecteur de couches)
#' @noRd
.station_nom_bande <- function(b, i18n) {
  vapply(as.character(b), function(x) {
    if (x %in% c("trophic", "hydric", "bioclim", .STATION_BANDES_PEUPLEMENT)) {
      i18n$t(paste0("station_couche_", x))
    } else x
  }, character(1), USE.NAMES = FALSE)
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
  peuplement <- identical(res$producteur, STATION_PRODUCTEUR_PEUPLEMENT) ||
    identical(ct$producteur$nom, STATION_PRODUCTEUR_PEUPLEMENT)
  d <- .station_date_utc(ct$date_calcul)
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
    .station_mention_accord(ct, i18n),
    sprintf(i18n$t("station_part_extrapolee"), pct(ct$validation$part_extrapolee)),
    sprintf(i18n$t("station_ugf_exclues"), length(res$exclues)),
    i18n$t(if (peuplement) "station_peuplement_pas_covariable" else "station_trophic_pas_covariable"),
    i18n$t("station_commit_non_verifiable")
  )
  if (length(res$exclues)) {
    ms <- c(ms, sprintf(i18n$t("station_ugf_exclues_liste"),
                        paste(res$exclues, collapse = ", ")))
  }
  ms
}

#' Union des tenements d'une UGF
#'
#' L'union directe est gardee telle quelle quand elle aboutit a une geometrie
#' valide : l'empreinte des UGF d'un livrable deja importe ne change pas. Sinon
#' (contour qui se croise, refuse par la geometrie spherique) : Lambert 93,
#' `st_make_valid()`, union, parties surfaciques, puis CRS d'origine.
#' @noRd
.station_union_ugf <- function(g) {
  direct <- tryCatch({
    u <- sf::st_union(g)
    if (all(sf::st_is_valid(u))) u
  }, error = function(e) NULL)
  if (!is.null(direct)) return(direct)
  surfaces <- function(x) {
    if (!all(sf::st_geometry_type(x) %in% c("POLYGON", "MULTIPOLYGON"))) {
      x <- sf::st_union(sf::st_collection_extract(x, "POLYGON"))
    }
    x
  }
  u <- surfaces(sf::st_union(sf::st_make_valid(sf::st_transform(g, 2154))))
  u <- surfaces(sf::st_make_valid(sf::st_transform(u, sf::st_crs(g))))
  if (!length(u) || all(sf::st_is_empty(u))) stop("empty management unit geometry")
  u
}

#' UGF du projet (une geometrie par `ug_id`)
#' @return `sf` avec une colonne `ug_id`, ou NULL si le projet n'a pas d'UGF.
#'   Une lecture qui echoue leve `nemetonshiny_station_lecture_ugf` : ce n'est
#'   jamais « pas d'UGF ».
#' @noRd
.station_ugf_projet <- function(project_id) {
  echec <- function(detail) {
    .station_abort("station_err_lecture_ugf", "lecture_ugf", args = list(detail))
  }
  avis <- NULL
  g <- tryCatch({
    d <- withCallingHandlers(load_ug_data(project_id),
                             warning = function(w) avis <<- conditionMessage(w))
    if (is.null(d)) {
      # `load_ug_data()` rend NULL aussi quand les fichiers sont la mais illisibles.
      pp <- get_project_path(project_id)
      f <- if (!is.null(pp)) file.path(pp, "data", c("tenements.gpkg", "ugs.json"))
      if (length(f) && all(file.exists(f))) stop(avis %||% paste(basename(f), collapse = ", "))
      # Un seul des deux : aucun projet normal (ils sont ecrits ensemble), on
      # nomme le manquant au lieu de dire « pas d'UGF » (mission 388).
      if (length(f) && any(file.exists(f))) {
        stop(paste(basename(f[!file.exists(f)]), collapse = ", "))
      }
      return(NULL)
    }
    if (is.null(d$tenements) || nrow(d$tenements) == 0L) return(NULL)
    t <- d$tenements
    t <- t[!is.na(t$ug_id) & nzchar(t$ug_id), , drop = FALSE]
    if (nrow(t) == 0L) return(NULL)
    u <- lapply(split(seq_len(nrow(t)), t$ug_id),
                function(i) .station_union_ugf(sf::st_geometry(t)[i]))
    sf::st_sf(ug_id = names(u), geometry = do.call(c, unname(u)), crs = sf::st_crs(t))
  }, error = function(e) echec(conditionMessage(e)))
  g
}

# ---------------------------------------------------------------------------
# Livrable perime (mission 315, ADR 0007 decision 9)
# ---------------------------------------------------------------------------

#' Raisons pour lesquelles le livrable actif est perime
#'
#' Ne lance jamais le producteur. (a) geometrie d'UGF changee depuis l'import,
#' ou UGF hors de l'emprise de decoupage ; (b) commit du producteur different de
#' celui d'un livrable plus recent connu (`commit_connu`, NULL = non verifiable
#' sans lancer le producteur) ; (c) couverture d'une UGF sous le minimum.
#'
#' @param res Resultat de [lire_livrable_station()] / [importer_livrable_station()].
#' @param ugf `sf` des UGF actuelles du projet (colonne `id`), ou NULL.
#' @param commit_connu Commit d'un livrable plus recent connu, ou NULL.
#' @return Liste : `raisons` (data.frame `code`, `n`, `ugf`), `commit_verifiable`.
#' @noRd
station_peremption <- function(res, ugf = NULL, commit_connu = NULL, id = "ug_id",
                               couverture_min = STATION_COUVERTURE_MIN) {
  rais <- list()
  ajoute <- function(code, ids) {
    ids <- sort(unique(as.character(ids)))
    if (length(ids)) rais[[length(rais) + 1L]] <<- data.frame(
      code = code, n = length(ids), ugf = paste(ids, collapse = ", "))
  }
  emp_absente <- is.null(res$empreintes)
  if (!emp_absente && !is.null(ugf) && inherits(ugf, "sf") && nrow(ugf) > 0L) {
    ancien <- res$empreintes$ugf
    now <- .station_empreintes_ugf(ugf, id)$ugf
    h <- function(l, i) unlist(l[[i]])
    modif <- intersect(names(ancien), names(now))
    modif <- modif[vapply(modif, function(i) !identical(h(ancien, i), h(now, i)), logical(1))]
    retire <- setdiff(names(ancien), names(now))
    ajout <- setdiff(names(now), names(ancien))
    ajoute("geometrie", c(modif, retire))
    ajoute("ajoutee", ajout)
    # Emprise de decoupage
    e <- res$contrat$origine$emprise_decoupage %||% res$contrat$emprise
    u <- sf::st_transform(ugf, sf::st_crs(res$contrat$grille$crs))
    if (!is.null(e)) {
      dehors <- vapply(seq_len(nrow(u)), function(i) {
        b <- sf::st_bbox(u[i, ])
        b[["xmin"]] < e$xmin || b[["xmax"]] > e$xmax || b[["ymin"]] < e$ymin || b[["ymax"]] > e$ymax
      }, logical(1))
      ajoute("emprise", as.character(u[[id]])[dehors])
    }
    # (c) La couverture ne compte que si elle PASSE sous le minimum apres
    # l'import : UGF modifiee ou ajoutee dont la couverture recalculee est
    # sous le minimum (une UGF deja exclue a l'import n'est pas une peremption).
    tif <- file.path(res$dossier %||% "", "gradients.tif")
    cand <- intersect(c(modif, ajout), as.character(ugf[[id]]))
    if (length(cand) && file.exists(tif)) {
      couv <- tryCatch({
        m <- nemeton::moyenne_station_ugf(ugf[as.character(ugf[[id]]) %in% cand, ], tif,
                                          contrat = res$contrat, couverture_min = couverture_min,
                                          id = id)
        tapply(m$couverture, as.character(m$ugf), min, na.rm = TRUE)
      }, error = function(e) NULL)
      if (!is.null(couv)) ajoute("couverture", names(couv)[is.finite(couv) & couv < couverture_min])
    }
  }
  verif <- !is.null(commit_connu)
  if (verif && !identical(as.character(commit_connu), as.character(res$contrat$producteur$commit))) {
    rais[[length(rais) + 1L]] <- data.frame(code = "commit", n = NA_integer_,
                                            ugf = as.character(commit_connu))
  }
  list(raisons = if (length(rais)) do.call(rbind, rais) else
         data.frame(code = character(), n = integer(), ugf = character()),
       commit_verifiable = verif, empreinte_absente = emp_absente)
}

#' Bandeau "livrable perime" (FR/EN), ou NULL si le livrable est a jour
#'
#' Meme bandeau pour le sous-onglet Station et Effet de la gestion. Aucune
#' action : "Recalculer la station" n'est qu'un texte d'aide (mission 317).
#' @noRd
station_bandeau <- function(res, per, i18n) {
  peuplement <- identical(res$producteur, STATION_PRODUCTEUR_PEUPLEMENT)
  if (is.null(res) || is.null(per)) return(NULL)
  perime <- nrow(per$raisons) > 0L
  if (!perime && !isTRUE(per$empreinte_absente)) return(NULL)
  nb <- function(cle, n) i18n$t(if (n == 1L) paste0(cle, "_un") else cle)
  txt <- vapply(seq_len(nrow(per$raisons)), function(i) {
    r <- per$raisons[i, ]
    switch(r$code,
      geometrie = sprintf(nb("station_per_geometrie", r$n), r$n),
      ajoutee = sprintf(nb("station_per_ajoutee", r$n), r$n),
      emprise = sprintf(nb("station_per_emprise", r$n), r$n),
      couverture = sprintf(nb("station_per_couverture", r$n), r$n),
      commit = sprintf(i18n$t("station_per_commit"), r$ugf, res$contrat$producteur$commit %||% "?"),
      r$code)
  }, character(1))
  htmltools::div(
    class = paste("alert small mt-2 mb-0", if (perime) "alert-warning" else "alert-info"),
    role = "alert",
    if (perime) htmltools::tagList(
      htmltools::tags$strong(i18n$t(if (peuplement) "station_per_titre_peuplement" else "station_per_titre")),
      htmltools::tags$ul(class = "mb-1", lapply(txt, htmltools::tags$li)),
      # Aucune comparaison ne lit le livrable de peuplement.
      if (!peuplement) htmltools::tags$div(i18n$t("station_per_utilisable")),
      if (!per$commit_verifiable) htmltools::tags$div(class = "text-muted", i18n$t("station_per_commit_inconnu")),
      if (!peuplement) htmltools::tags$div(class = "text-muted", i18n$t("station_per_aide"))
    ),
    if (isTRUE(per$empreinte_absente)) htmltools::tags$div(i18n$t("station_per_empreinte_absente"))
  )
}

#' Bandeau du livrable actif d'un projet (lecture + UGF + peremption)
#' @noRd
station_bandeau_projet <- function(project_id, i18n, commit_connu = NULL,
                                   peuplement = FALSE, dire_erreur = TRUE) {
  pp <- if (is.null(project_id)) NULL else get_project_path(project_id)
  if (is.null(pp)) return(NULL)
  res <- if (peuplement) livrable_peuplement_actif(pp) else
    tryCatch(lire_livrable_station(pp), error = function(e) NULL)
  if (is.null(res)) return(NULL)
  erreur <- NULL
  ugf <- tryCatch(.station_ugf_projet(project_id), error = function(e) {
    if (dire_erreur) erreur <<- htmltools::div(class = "alert alert-danger small mt-2 mb-0", role = "alert",
                              station_message_erreur(e, i18n))
    NULL
  })
  bandeau <- station_bandeau(res, station_peremption(res, ugf, commit_connu), i18n)
  if (is.null(erreur)) bandeau else htmltools::tagList(erreur, bandeau)
}

#' Compare le livrable actif au plus recent des anciens (moyennes par UGF)
#'
#' Comparaison affichee uniquement : les deux livrables ne sont jamais melanges.
#' @return data.frame `ugf`, `bande`, `moyenne_actif`, `moyenne_ancien`, `ecart`,
#'   `couverture_actif`, `couverture_ancien` ; NULL sans ancien livrable.
#' @noRd
comparer_livrables_station <- function(project_path, producteur = NULL) {
  act <- lire_livrable_station(project_path, producteur)
  if (is.null(act)) return(NULL)
  anc <- list.dirs(file.path(act$dossier, "anciens"), recursive = FALSE)
  anc <- anc[file.exists(file.path(anc, "moyennes_ugf.csv"))]
  if (!length(anc)) return(NULL)
  # Tri par date puis par rang de collision ("-10" apres "-9").
  nom <- basename(anc)
  d <- sub("-[0-9]+$", "", nom)
  k <- suppressWarnings(as.integer(sub("^.*-([0-9]+)$", "\\1", ifelse(grepl("-[0-9]+$", nom), nom, ""))))
  k[is.na(k)] <- 1L
  anc <- anc[order(d, k, decreasing = TRUE)][1L]
  m0 <- utils::read.csv(file.path(anc, "moyennes_ugf.csv"), stringsAsFactors = FALSE,
                        fileEncoding = "UTF-8")
  m1 <- act$moyennes
  bandes <- if (identical(act$producteur, STATION_PRODUCTEUR_PEUPLEMENT)) {
    .STATION_BANDES_PEUPLEMENT
  } else .STATION_BANDES_COVARIABLES
  m0 <- m0[m0$bande %in% bandes, ]
  m1 <- m1[m1$bande %in% bandes, ]
  d <- merge(m1[, c("ugf", "bande", "moyenne", "couverture")],
             m0[, c("ugf", "bande", "moyenne", "couverture")],
             by = c("ugf", "bande"), all = TRUE, suffixes = c("_actif", "_ancien"))
  d$ecart <- d$moyenne_actif - d$moyenne_ancien
  d <- d[order(d$bande, d$ugf), ]
  rownames(d) <- NULL
  attr(d, "ancien") <- basename(anc)
  d
}

#' Tableau de comparaison actif / ancien (HTML)
#' @noRd
station_comparaison_ui <- function(cmp, i18n) {
  if (is.null(cmp) || !nrow(cmp)) return(NULL)
  f <- function(x) ifelse(is.na(x), "\u2013", format(round(x, 3), nsmall = 3,
                          decimal.mark = if (i18n$language == "fr") "," else "."))
  pc <- function(x) ifelse(is.na(x), "\u2013", paste0(round(100 * x), " %"))
  tete <- c(i18n$t("station_col_ugf"), i18n$t("station_col_bande"), i18n$t("station_col_actif"), i18n$t("station_col_ancien"),
            i18n$t("station_col_ecart"), i18n$t("station_col_couv"))
  htmltools::tagList(
    htmltools::tags$div(class = "fw-semibold mt-3",
                        sprintf(i18n$t("station_comparaison_titre"), attr(cmp, "ancien"))),
    htmltools::tags$table(
      class = "table table-sm small",
      htmltools::tags$thead(htmltools::tags$tr(lapply(tete, htmltools::tags$th))),
      htmltools::tags$tbody(lapply(seq_len(nrow(cmp)), function(i) {
        r <- cmp[i, ]
        htmltools::tags$tr(lapply(
          c(r$ugf, .station_nom_bande(r$bande, i18n), f(r$moyenne_actif), f(r$moyenne_ancien), f(r$ecart),
            paste(pc(r$couverture_actif), "/", pc(r$couverture_ancien))),
          htmltools::tags$td))
      }))
    )
  )
}
