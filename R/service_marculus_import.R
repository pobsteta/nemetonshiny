# service_marculus_import.R - retour du martelage Marculus dans le Plan d'actions
#
# Le telephone partage ses donnees en JSON, sous deux formes au meme schema
# (`marculus/.../SauvegardeRepository.kt`) :
#   * un `.marsync` par contexte (partage de synchronisation) ;
#   * la sauvegarde complete (tous les contextes).
# Racine : `{version, contextes: [...], tiges: [...], configs: [...]}`.
#
# Un contexte exporte par Nemeton porte l'`id` de son ACTION
# (`marculus_context_from_action()`) : c'est la cle d'appariement. Un contexte
# cree a la main sur le telephone n'a pas d'action ici ; il est compte, pas
# applique.
#
# Les tiges forment un journal APPEND-ONLY : un `+` ajoute des tiges, une
# ANNULATION en retire (jamais d'effacement). Le total d'une cellule
# essence x classe est donc sum(PLUS) - sum(ANNULATION)
# (`TotauxMartelage.kt`), et c'est ce total net qui remonte dans l'action.
#
# Le terrain fait foi : statut et date du telephone remplacent ceux de l'app,
# l'audit du plan garde l'ancienne valeur.
#
# Troisieme forme (Marculus v0.48.0, volumes en format 3 ensuite) : le CSV de contexte en
# `FormatCsv;2` (`ExportCsv.kt`), qui porte les memes cles (ContexteId, Uuid,
# Statut, DateMartelage, Modifie) et se lit donc comme un `.marsync`. Un CSV
# sans `FormatCsv` (format 1) n'a ni id ni uuid : il est refuse.
#
# Format 4 (Marculus v0.52.0+, brief du 2026-10-07) : contextes d'affouage.
# Chaque tige porte le `lot` attribue au martelage (jamais recalcule ici), le
# contexte `affouage` et `volumeMaxLotM3`, et le CSV dit son `Journal`
# (`COMPLET`, ou `NET` = etat de comptage sans annulations).
#
# Format 5 (Marculus v0.59.0, brief du 2026-10-15) : part de houppier par
# essence en Schaeffer (`PartHouppier`, reglage du terrain) et volume COMPTE AU
# LOT d'une tige (`AffouageLotM3`) : l'arbre entier s'il n'a pas de houppier,
# son seul houppier sinon (la tige est vendue a part). Ce volume ferme le lot ;
# il est lu, jamais recalcule.


# ---- Lecture ----------------------------------------------------------

#' Statuses of a Marculus context, back to the action plan's
#' @noRd
MARCULUS_STATUTS_RETOUR <- stats::setNames(names(MARCULUS_STATUTS),
                                           unname(MARCULUS_STATUTS))

#' Empty stems table, with every column the import relies on
#' @noRd
.marculus_tiges_vides <- function() {
  data.frame(uuid = character(0), contexteId = character(0),
             essence = character(0), classe = integer(0),
             action = character(0), horodatage = numeric(0),
             quantite = integer(0), hauteurTexte = character(0),
             qualiteArbre = character(0), latitude = numeric(0),
             longitude = numeric(0), operateur = character(0),
             parcelle = character(0), qualiteFix = character(0),
             precisionM = numeric(0), modifie = numeric(0),
             # Volumes calcules sur le telephone (Marculus, format 3) : valeurs
             # UNITAIRES, pour une tige. NA quand le fichier n'en porte pas.
             volumeTigeM3 = numeric(0), volumeHouppierM3 = numeric(0),
             # Bois fort TOTAL (tige + houppier, decoupe 7 cm) : `VolumeTotalM3`
             # jusqu'au format 8, `VolumeBoisFortTotalM3` au format 9 (meme sens).
             volumeBoisFortTotalM3 = numeric(0),
             # Volume aerien total EMERGE sans decoupe (format 9), NA hors EMERGE
             # ou dans un fichier plus ancien : jamais somme avec du Schaeffer.
             volumeAerienTotalM3 = numeric(0),
             surfaceTerriereM2 = numeric(0),
             cubage = character(0),
             # Mode de mesure du CONTEXTE (DIAMETRE / CIRCONFERENCE), recopie
             # sur chaque tige a l'import : il dit comment lire `classe`.
             mode = character(0),
             # Lot d'affouage attribue au martelage (format 4), NA sans lot.
             lot = integer(0),
             # Volume UNITAIRE compte au lot d'affouage (format 5), NA hors
             # affouage ou dans un fichier plus ancien.
             affouageLotM3 = numeric(0),
             # Numero de FormatCsv du fichier d'ou vient la tige (le sens de
             # `affouageLotM3` change au format 8) ; NA = inconnu (.marsync
             # sans `partsLot`, tige stockee avant cette colonne).
             formatCsv = integer(0),
             # Journal d'origine : "NET" pour un CSV d'etat de comptage, qui ne
             # doit jamais remplacer une tige lue dans un journal complet.
             journal = character(0),
             # Tarif NEMETON (format 10) : version du paquet, essence reellement
             # utilisee, niveau de repli, motif du refus et alerte. NA = vide
             # (hors NEMETON, fichier plus ancien, cle absente).
             versionNemeton = character(0), essenceNemeton = character(0),
             niveauRepliNemeton = character(0), motif = character(0),
             alerteNemeton = character(0),
             stringsAsFactors = FALSE)
}

# Reglages de terrain d'un contexte (Marculus v0.52.0+), avec leur defaut.
MARCULUS_REGLAGES_CONTEXTE <- list(
  affouage = FALSE, volumeMaxLotM3 = 0, journal = "COMPLET",
  tarif = NA_character_, tarifNumero = NA_integer_, coefficientForme = NA_real_,
  # Parts de houppier (format 5), encodees `Chene=0.3|Hetre=0.25` comme dans
  # l'en-tete du CSV ; NA = inconnu, "" = aucune part saisie.
  partHouppier = NA_character_,
  # Formats 6 a 8 (briefs Marculus 2026-10-24 et 2026-11-10). Tous gardes pour
  # l'affichage, jamais reemis vers le telephone. Numero de format lu (NA pour
  # un .marsync, qui n'en porte pas), `TarifsEssence` et `PartsLot` encodes
  # comme dans le CSV, `""` = ligne presente mais vide, NA = cle absente.
  formatCsv = NA_integer_, tarifsEssence = NA_character_,
  steresParM3 = NA_real_, communeInsee = NA_character_, ser = NA_character_,
  millesimeTarifs = NA_character_, partsLot = NA_character_)

#' Complete a contexts data.frame with the field settings columns
#'
#' Absent keys take their default (`affouage = FALSE`, `volumeMaxLotM3 = 0`,
#' `journal = "COMPLET"`); `tarif*` stay `NA`, meaning "unknown here".
#' @noRd
.marculus_ctx_completer <- function(d, src = list()) {
  n <- nrow(d)
  for (k in names(MARCULUS_REGLAGES_CONTEXTE)) {
    defaut <- MARCULUS_REGLAGES_CONTEXTE[[k]]
    v <- src[[k]]
    v <- if (is.null(v) || !length(v)) rep(defaut, n) else rep_len(v, n)
    v <- methods::as(v, class(defaut))
    if (!is.na(defaut)) v[is.na(v)] <- defaut
    d[[k]] <- v
  }
  d
}

# Colonnes de volume d'un contexte (totaux NETS calcules sur le telephone).
# `volumeBoisFortTotalM3` est le bois fort total (ancien `volumeTotalM3`) ;
# `volumeAerienTotalM3` et `nbTigesVolumeAerien` (tiges EMERGE sommees) : format 9.
MARCULUS_VOLUMES_CONTEXTE <- c("volumeTigeTotalM3", "volumeBoisFortTotalM3",
                               "surfaceTerriereTotaleM2", "nbTigesNonCubees",
                               # Format 5.
                               "volumeHouppierTotalM3", "affouageLotTotalM3",
                               # Format 9.
                               "volumeAerienTotalM3", "nbTigesVolumeAerien")

# Ancien nom (formats <= 8, `.marsync` anterieurs) -> nom du format 9 : meme
# contenu (bois fort total), jamais le volume aerien.
MARCULUS_ANCIEN_VOLUME_TOTAL <- "volumeTotalM3"

#' Rename the legacy `volumeTotalM3` column to `volumeBoisFortTotalM3`
#'
#' Applied to stored stems (`marculus_tiges.json` written before format 9) and
#' to `.marsync` stems/contexts. The new name wins when both are present.
#' @noRd
.marculus_ancien_volume <- function(df) {
  if (!is.data.frame(df)) return(df)
  ancien <- MARCULUS_ANCIEN_VOLUME_TOTAL
  if (ancien %in% names(df)) {
    if ("volumeBoisFortTotalM3" %in% names(df)) {
      nv <- suppressWarnings(as.numeric(df$volumeBoisFortTotalM3))
      df$volumeBoisFortTotalM3 <- ifelse(is.na(nv),
        suppressWarnings(as.numeric(df[[ancien]])), nv)
    } else {
      df$volumeBoisFortTotalM3 <- df[[ancien]]
    }
    df[[ancien]] <- NULL
  }
  df
}

#' Encode the `partHouppier` object of `.marsync` contexts as the CSV does
#'
#' `jsonlite` turns the per-context object `{"Chene": 0.3}` into a data.frame
#' column (one column per species seen in the file, `NA` where a context has
#' no part). Zero and missing parts are dropped.
#'
#' @param x The `partHouppier` column, a data.frame, a list or `NULL`.
#' @param n Number of contexts.
#' @return Character, one per context: `"Chene=0.3|Hetre=0.25"`, `""` when no
#'   part, `NA` when the key is absent from the file.
#' @noRd
.marculus_parts_encoder <- function(x, n) {
  if (is.null(x)) return(rep(NA_character_, n))
  lignes <- if (is.data.frame(x)) {
    lapply(seq_len(nrow(x)), function(i) unlist(x[i, , drop = FALSE]))
  } else if (is.list(x)) {
    lapply(x, function(v) unlist(v))
  } else {
    return(rep(NA_character_, n))
  }
  out <- vapply(lignes, function(v) {
    if (!length(v)) return("")
    v <- stats::setNames(suppressWarnings(as.numeric(v)), names(v))
    garde <- !is.na(v) & v > 0
    if (!any(garde)) return("")
    paste(paste0(names(v)[garde], "=", as.character(v[garde])), collapse = "|")
  }, character(1))
  rep_len(out, n)
}

#' Decode a `PartHouppier` value into a named list of fractions
#'
#' @param x Character. `"Chene=0.3|Hetre=0.25"`, `""` or `NA`.
#' @return A named list (species -> fraction), empty for `""`, `NULL` for `NA`.
#' @noRd
.marculus_parts_decoder <- function(x) {
  if (length(x) != 1L || is.na(x)) return(NULL)
  morceaux <- strsplit(trimws(x), "|", fixed = TRUE)[[1]]
  morceaux <- morceaux[nzchar(morceaux) & grepl("=", morceaux, fixed = TRUE)]
  if (!length(morceaux)) return(stats::setNames(list(), character(0)))
  nom <- trimws(sub("=[^=]*$", "", morceaux))
  val <- suppressWarnings(as.numeric(sub("^.*=", "", morceaux)))
  garde <- nzchar(nom) & !is.na(val) & val > 0
  as.list(stats::setNames(val[garde], nom[garde]))
}

#' Cells of a nested `.marsync` object, one list per context
#'
#' `jsonlite` turns `{"Chene": {"tige": true}}` per context into a data.frame
#' column per species, itself a data.frame. Returns, for context `i`, a named
#' list species -> named list of the fields set (`NA` fields dropped).
#' @noRd
.marculus_objet_par_ctx <- function(x, n) {
  if (is.null(x)) return(NULL)
  if (is.data.frame(x)) {
    return(lapply(seq_len(nrow(x)), function(i) {
      out <- lapply(names(x), function(e) {
        cel <- x[[e]]
        cel <- if (is.data.frame(cel)) as.list(cel[i, , drop = FALSE]) else NULL
        cel[!vapply(cel, function(v) length(v) != 1L || is.na(v), logical(1))]
      })
      names(out) <- names(x)
      out[vapply(out, length, 1L) > 0L]
    }))
  }
  if (is.list(x)) {
    return(rep_len(list(lapply(x, as.list)), n))
  }
  NULL
}

#' Encode the `tarifsEssence` object of `.marsync` contexts as the CSV does
#'
#' @param x The `tarifsEssence` column (data.frame or list) or `NULL`.
#' @param n Number of contexts.
#' @return Character, one per context: `"Chene=SCHAEFFER_RAPIDE:9|..."`, `""`
#'   when empty, `NA` when the key is absent from the file.
#' @noRd
.marculus_tarifs_encoder <- function(x, n) {
  lignes <- .marculus_objet_par_ctx(x, n)
  if (is.null(lignes)) return(rep(NA_character_, n))
  out <- vapply(lignes, function(o) {
    if (!length(o)) return("")
    paste(vapply(names(o), function(e) {
      t <- as.character(o[[e]]$tarif %||% "AUCUN")
      num <- suppressWarnings(as.integer(o[[e]]$numero %||% 0L))
      paste0(e, "=", t, ":", if (is.na(num)) 0L else num)
    }, ""), collapse = "|")
  }, character(1))
  rep_len(out, n)
}

#' Encode the `partsLot` object of `.marsync` contexts as the CSV does
#'
#' Only the species the phone has set are listed in a `.marsync`; an absent
#' species counts bole and crown. A missing side defaults to checked.
#' @return Character, one per context: `"Chene=tige:1,houppier:0|..."`, `""`
#'   when empty, `NA` when the key is absent from the file.
#' @noRd
.marculus_parts_lot_encoder <- function(x, n) {
  lignes <- .marculus_objet_par_ctx(x, n)
  if (is.null(lignes)) return(rep(NA_character_, n))
  b <- function(v) if (isFALSE(as.logical(v %||% TRUE)) || identical(v, 0)) 0L else 1L
  out <- vapply(lignes, function(o) {
    if (!length(o)) return("")
    paste(vapply(names(o), function(e) {
      sprintf("%s=tige:%d,houppier:%d", e, b(o[[e]]$tige), b(o[[e]]$houppier))
    }, ""), collapse = "|")
  }, character(1))
  rep_len(out, n)
}

#' Decode a `TarifsEssence` value (format 6)
#'
#' The number is meaningless for `AUCUN` and `EMERGE` (a leftover may be
#' there, `Hetre=EMERGE:9`): it is ignored and returned as `NA`.
#' @param x Character. `"Chene=SCHAEFFER_RAPIDE:9|Hetre=EMERGE:9"`, `""`, `NA`.
#' @return Named list species -> `list(tarif, numero)`; empty for `""`, `NULL`
#'   for `NA`. Tariff names are kept as read (new values included).
#' @noRd
.marculus_tarifs_decoder <- function(x) {
  if (length(x) != 1L || is.na(x)) return(NULL)
  morceaux <- strsplit(trimws(x), "|", fixed = TRUE)[[1]]
  morceaux <- morceaux[nzchar(morceaux) & grepl("=", morceaux, fixed = TRUE)]
  out <- list()
  for (m in morceaux) {
    e <- trimws(sub("=[^=]*$", "", m))
    v <- strsplit(sub("^.*=", "", m), ":", fixed = TRUE)[[1]]
    t <- trimws(v[1])
    if (!nzchar(e) || is.na(t) || !nzchar(t)) next
    num <- if (t %in% c("AUCUN", "EMERGE") || length(v) < 2L) NA_integer_ else
      suppressWarnings(as.integer(v[2]))
    out[[e]] <- list(tarif = t, numero = num)
  }
  out
}

#' Decode a `PartsLot` value (format 8)
#'
#' @param x Character. `"Chene=tige:1,houppier:0|Hetre=tige:1,houppier:1"`.
#' @return Named list species -> `list(tige, houppier)` (logicals); empty for
#'   `""`, `NULL` for `NA`.
#' @noRd
.marculus_parts_lot_decoder <- function(x) {
  if (length(x) != 1L || is.na(x)) return(NULL)
  morceaux <- strsplit(trimws(x), "|", fixed = TRUE)[[1]]
  morceaux <- morceaux[nzchar(morceaux) & grepl("=", morceaux, fixed = TRUE)]
  out <- list()
  for (m in morceaux) {
    e <- trimws(sub("=[^=]*$", "", m))
    champs <- trimws(strsplit(sub("^.*=", "", m), ",", fixed = TRUE)[[1]])
    val <- function(cle) {
      h <- champs[startsWith(champs, paste0(cle, ":"))]
      # Une partie non dite compte (regle de Marculus : cochee par defaut).
      if (!length(h)) TRUE else !identical(trimws(sub("^[^:]*:", "", h[1])), "0")
    }
    if (nzchar(e)) out[[e]] <- list(tige = val("tige"), houppier = val("houppier"))
  }
  out
}

# Aligne un data.frame de tiges sur les colonnes attendues (champs optionnels
# absents -> NA), dans l'ordre de `.marculus_tiges_vides()`.
.marculus_tiges_normaliser <- function(df) {
  modele <- .marculus_tiges_vides()
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) return(modele)
  df <- .marculus_ancien_volume(df)
  for (col in names(modele)) {
    if (!col %in% names(df)) df[[col]] <- rep(NA, nrow(df))
    df[[col]] <- methods::as(df[[col]], class(modele[[col]]))
  }
  df$quantite[is.na(df$quantite)] <- 1L
  df$modifie[is.na(df$modifie)] <- 0
  df[, names(modele), drop = FALSE]
}

#' Read one or several Marculus JSON exports
#'
#' @param chemins Character. Paths to `.marsync` files or full backups.
#' @return A list: `contextes` (data.frame: id, nom, statut, dateMartelage,
#'   modifie), `tiges` (see `.marculus_tiges_vides()`), `n_fichiers`,
#'   `illisibles` (basenames that are not Marculus exports).
#' @noRd
marculus_lire_exports <- function(chemins) {
  ctx <- list(); tig <- list(); illisibles <- character()
  csv_anciens <- character(); vides <- character()
  bilans_lots <- character(); nets <- character()
  for (p in chemins) {
    # Un fichier vide arrive tel quel (transfert du telephone interrompu,
    # synchronisation cloud pas encore faite) : le dire, plutot que
    # " illisible ", qui fait chercher un probleme de format.
    if (!file.exists(p) || isTRUE(file.size(p) == 0)) {
      vides <- c(vides, basename(p))
      next
    }
    # Le bilan par lot (onglet "Par lot") est un rapport, pas un echange.
    if (.marculus_est_bilan_lots(p)) {
      bilans_lots <- c(bilans_lots, basename(p))
      next
    }
    if (.marculus_est_csv(p)) {
      lu <- .marculus_lire_csv(p)
      if (identical(lu, "format1")) { csv_anciens <- c(csv_anciens, basename(p)); next }
      if (is.null(lu)) { illisibles <- c(illisibles, basename(p)); next }
      ctx[[length(ctx) + 1L]] <- lu$contexte
      if (identical(lu$contexte$journal, "NET")) nets <- c(nets, basename(p))
      if (nrow(lu$tiges)) tig[[length(tig) + 1L]] <- lu$tiges
      next
    }
    j <- tryCatch(jsonlite::fromJSON(p, simplifyDataFrame = TRUE),
                  error = function(e) NULL)
    if (!is.list(j) || is.null(j$contextes) || !is.data.frame(j$contextes) ||
        !"id" %in% names(j$contextes)) {
      illisibles <- c(illisibles, basename(p))
      next
    }
    c0 <- .marculus_ancien_volume(j$contextes)
    d0 <- data.frame(
      id            = as.character(c0$id),
      nom           = as.character(c0$nom %||% NA_character_),
      statut        = as.character(c0$statut %||% NA_character_),
      dateMartelage = as.numeric(c0$dateMartelage %||% NA_real_),
      modifie       = as.numeric(c0$modifie %||% 0),
      stringsAsFactors = FALSE)
    for (v in MARCULUS_VOLUMES_CONTEXTE) {
      d0[[v]] <- suppressWarnings(as.numeric(c0[[v]] %||% NA_real_))
    }
    # Le `.marsync` est un journal de synchronisation : toujours COMPLET.
    src <- as.list(c0)
    src$journal <- NULL
    src$partHouppier <- .marculus_parts_encoder(c0$partHouppier, nrow(c0))
    src$tarifsEssence <- .marculus_tarifs_encoder(c0$tarifsEssence, nrow(c0))
    src$partsLot <- .marculus_parts_lot_encoder(c0$partsLot, nrow(c0))
    d0 <- .marculus_ctx_completer(d0, src)
    d0$reglages_connus <- "affouage" %in% names(c0)
    ctx[[length(ctx) + 1L]] <- d0
    if (is.data.frame(j$tiges) && nrow(j$tiges) > 0L) {
      t0 <- .marculus_tiges_normaliser(j$tiges)
      modes <- stats::setNames(
        rep_len(as.character(c0$mode %||% NA_character_), nrow(c0)),
        as.character(c0$id))
      t0$mode <- unname(modes[t0$contexteId])
      # `partsLot` n'existe qu'a partir du format 8 : sa presence date le sens.
      f8 <- stats::setNames(
        ifelse(!is.na(d0$partsLot) & nzchar(d0$partsLot), 8L, NA_integer_),
        d0$id)
      t0$formatCsv <- unname(f8[t0$contexteId])
      tig[[length(tig) + 1L]] <- t0
    }
  }
  contextes <- if (length(ctx)) do.call(rbind, ctx) else {
    vide_ctx <- data.frame(id = character(0), nom = character(0),
                           statut = character(0), dateMartelage = numeric(0),
                           modifie = numeric(0))
    for (v in MARCULUS_VOLUMES_CONTEXTE) vide_ctx[[v]] <- numeric(0)
    vide_ctx <- .marculus_ctx_completer(vide_ctx)
    vide_ctx$reglages_connus <- logical(0)
    vide_ctx
  }
  # Un meme contexte partage deux fois : garder sa version la plus recente,
  # et a egalite celle d'un journal COMPLET plutot que NET.
  if (nrow(contextes) > 1L) {
    contextes <- contextes[order(-contextes$modifie,
                                 contextes$journal == "NET"), , drop = FALSE]
    contextes <- contextes[!duplicated(contextes$id), , drop = FALSE]
  }
  tiges <- if (length(tig)) do.call(rbind, tig) else .marculus_tiges_vides()
  list(contextes = contextes, tiges = .marculus_tiges_union(tiges),
       n_fichiers = length(chemins) - length(illisibles) - length(csv_anciens) -
         length(vides) - length(bilans_lots),
       illisibles = illisibles, csv_anciens = csv_anciens, vides = vides,
       bilans_lots = bilans_lots, nets = nets)
}

# Le CSV "bilan par lot" de Marculus (onglet "Par lot") : un rapport a
# lire, sans `FormatCsv`, refuse avec un message qui dit quoi importer.
.marculus_est_bilan_lots <- function(chemin) {
  l1 <- tryCatch(readLines(chemin, n = 1L, warn = FALSE, encoding = "UTF-8"),
                 error = function(e) character(0))
  # Deux en-tetes : celui des rapports deja produits, et celui de Marculus
  # v0.59.0 (volumes tige, houppier et lot).
  length(l1) == 1L && trimws(sub("^\ufeff", "", l1)) %in% c(
    "Lot;Tiges;Volume_m3;Etat",
    "Lot;Tiges;VolumeTige_m3;VolumeHouppier_m3;VolumeLot_m3;Etat")
}

# Un CSV Marculus commence par `Contexte;` ; le JSON par `{`.
.marculus_est_csv <- function(chemin) {
  l1 <- tryCatch(readLines(chemin, n = 1L, warn = FALSE, encoding = "UTF-8"),
                 error = function(e) character(0))
  length(l1) == 1L && startsWith(sub("^\ufeff", "", l1), "Contexte;")
}

# Qualite du fix GNSS : le CSV ecrit le LIBELLE (`QualiteFix.libelle`, " RTK
# fixe "), le `.marsync` le NOM de l'enum (`RTK_FIXE`) - reponse Marculus
# v0.48.0. On ramene tout au nom, pour qu'une meme tige ne revienne pas sous
# deux formes selon le fichier (`FixGnss.kt`).
MARCULUS_QUALITE_FIX <- c(
  "Pas de fix" = "INVALIDE", "Autonome" = "AUTONOME", "DGPS" = "DGPS",
  "PPS" = "PPS", "RTK fixe" = "RTK_FIXE", "RTK flottant" = "RTK_FLOAT",
  "Estim\u00e9" = "ESTIME", "Manuel" = "MANUEL", "Simulation" = "SIMULATION"
)
.marculus_qualite_fix_nom <- function(x) {
  nom <- unname(MARCULUS_QUALITE_FIX[x])
  ifelse(is.na(nom), x, nom)
}

# Millisecondes depuis l'epoque d'un horodatage ISO-8601 (`Instant.toString()`,
# fraction de seconde facultative, suffixe Z).
.marculus_iso_ms <- function(x) {
  t <- as.POSIXct(sub("Z$", "", x), format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
  round(as.numeric(t) * 1000)
}

#' Read a Marculus context CSV in `FormatCsv;2`
#'
#' Layout (`ExportCsv.kt`): `key;value` header lines up to the first blank
#' line, then a `TOTAUX` section (ignored - it is derived) and a `JOURNAL`
#' section whose header names its columns. Fields are escaped the CSV way
#' (double quotes); decimals use a dot.
#'
#' @param chemin Path to the CSV.
#' @return `list(contexte, tiges)` shaped like [marculus_lire_exports()]'s,
#'   `"format1"` for a CSV without `FormatCsv` (no ids: not importable), or
#'   `NULL` when unreadable.
#' @noRd
.marculus_lire_csv <- function(chemin) {
  tryCatch({
    lignes <- readLines(chemin, warn = FALSE, encoding = "UTF-8")
    lignes[1] <- sub("^\ufeff", "", lignes[1])
    fin_entete <- which(!nzchar(trimws(lignes)))[1]
    if (is.na(fin_entete)) fin_entete <- length(lignes) + 1L
    kv <- utils::read.table(text = lignes[seq_len(fin_entete - 1L)], sep = ";",
                            quote = "\"", header = FALSE, fill = TRUE,
                            colClasses = "character", comment.char = "",
                            na.strings = character(0))
    entete <- as.list(stats::setNames(kv[[2]], kv[[1]]))
    # `$` sur une liste rend NULL pour une cle absente (un `[[` sur un vecteur
    # nomme leverait une erreur).
    fmt <- suppressWarnings(as.integer(entete$FormatCsv %||% NA))
    if (is.na(fmt) || fmt < 2L) return("format1")
    if (is.null(entete$ContexteId) || !nzchar(entete$ContexteId)) return(NULL)
    dm <- entete$DateMartelage %||% ""
    contexte <- data.frame(
      id            = entete$ContexteId,
      nom           = entete$Contexte %||% NA_character_,
      statut        = entete$Statut %||% NA_character_,
      dateMartelage = if (nzchar(dm))
        as.numeric(as.POSIXct(dm, tz = "UTC")) * 1000 else NA_real_,
      modifie       = suppressWarnings(as.numeric(entete$Modifie %||% 0)),
      stringsAsFactors = FALSE)
    # Format 3 : totaux nets du telephone ; absents au format 2 (NA).
    for (v in MARCULUS_VOLUMES_CONTEXTE) {
      cle <- paste0(toupper(substr(v, 1, 1)), substring(v, 2))
      contexte[[v]] <- suppressWarnings(as.numeric(entete[[cle]] %||% NA))
    }
    # Formats <= 8 : `VolumeTotalM3` est le bois fort total (jamais l'aerien).
    if (is.na(contexte$volumeBoisFortTotalM3)) {
      contexte$volumeBoisFortTotalM3 <- suppressWarnings(
        as.numeric(entete[["VolumeTotalM3"]] %||% NA))
    }
    # Format 4 : affouage, volume maximal par lot, nature du journal.
    journal <- toupper(trimws(entete$Journal %||% "COMPLET"))
    if (!journal %in% c("COMPLET", "NET")) journal <- "COMPLET"
    contexte <- .marculus_ctx_completer(contexte, list(
      affouage = identical(tolower(trimws(entete$Affouage %||% "")), "true"),
      volumeMaxLotM3 = suppressWarnings(as.numeric(entete$VolumeMaxLotM3 %||% 0)),
      journal = journal,
      tarif = entete$Tarif %||% NA_character_,
      tarifNumero = suppressWarnings(as.integer(entete$TarifNumero %||% NA)),
      coefficientForme = suppressWarnings(as.numeric(entete$CoefficientForme %||% NA)),
      # Format 5 : la ligne existe meme vide (aucune part saisie).
      partHouppier = if (fmt >= 5L) entete$PartHouppier %||% "" else NA_character_,
      # Formats 6 a 8 : lignes toujours ecrites, vides si rien de renseigne.
      formatCsv = fmt,
      tarifsEssence = if (fmt >= 6L) entete$TarifsEssence %||% "" else NA_character_,
      steresParM3 = suppressWarnings(as.numeric(
        if (fmt >= 6L) entete$SteresParM3 %||% NA else NA)),
      communeInsee = if (fmt >= 7L) entete$CommuneInsee %||% "" else NA_character_,
      ser = if (fmt >= 7L) entete$Ser %||% "" else NA_character_,
      millesimeTarifs = if (fmt >= 7L) entete$MillesimeTarifs %||% "" else NA_character_,
      partsLot = if (fmt >= 8L) entete$PartsLot %||% "" else NA_character_))
    # Avant le format 4, l'absence de `Affouage` ne dit rien du telephone.
    contexte$reglages_connus <- fmt >= 4L

    j <- which(trimws(lignes) == "JOURNAL")[1]
    tiges <- .marculus_tiges_vides()
    if (!is.na(j) && j < length(lignes)) {
      corps <- lignes[(j + 1L):length(lignes)]
      corps <- corps[nzchar(trimws(corps))]
      if (length(corps) > 1L) {
        jr <- utils::read.table(text = corps, sep = ";", quote = "\"",
                                header = TRUE, colClasses = "character",
                                comment.char = "", na.strings = "",
                                check.names = FALSE)
        num <- function(x) suppressWarnings(as.numeric(x))
        tiges <- .marculus_tiges_normaliser(data.frame(
          uuid = jr$Uuid, contexteId = contexte$id, essence = jr$Essence,
          classe = as.integer(jr$Classe), action = jr$Action,
          horodatage = .marculus_iso_ms(jr$Horodatage),
          quantite = as.integer(jr$Quantite), hauteurTexte = jr$Hauteur,
          qualiteArbre = jr$QualiteArbre, latitude = num(jr$Latitude),
          longitude = num(jr$Longitude), operateur = jr$Operateur,
          parcelle = jr$Parcelle,
          qualiteFix = .marculus_qualite_fix_nom(jr$QualiteFix),
          precisionM = num(jr$Precision_m), modifie = num(jr$Modifie),
          volumeTigeM3 = num(jr$VolumeTigeM3 %||% NA),
          volumeHouppierM3 = num(jr$VolumeHouppierM3 %||% NA),
          # Lecture par NOM : l'aerien est en derniere colonne au format 9.
          volumeBoisFortTotalM3 = num(
            jr[["VolumeBoisFortTotalM3"]] %||% jr[["VolumeTotalM3"]] %||% NA),
          volumeAerienTotalM3 = num(jr[["VolumeAerienTotalM3"]] %||% NA),
          surfaceTerriereM2 = num(jr$SurfaceTerriereM2 %||% NA),
          cubage = jr$Cubage %||% NA_character_,
          mode = entete$Mode %||% NA_character_,
          lot = suppressWarnings(as.integer(jr$Lot %||% NA)),
          affouageLotM3 = num(jr$AffouageLotM3 %||% NA),
          formatCsv = fmt,
          journal = journal,
          # Format 10 : colonnes ajoutees en fin de ligne, lues par leur nom.
          versionNemeton = jr[["VersionNemeton"]] %||% NA_character_,
          essenceNemeton = jr[["EssenceNemeton"]] %||% NA_character_,
          niveauRepliNemeton = jr[["NiveauRepliNemeton"]] %||% NA_character_,
          motif = jr[["Motif"]] %||% NA_character_,
          alerteNemeton = jr[["AlerteNemeton"]] %||% NA_character_,
          stringsAsFactors = FALSE))
        tiges <- tiges[!is.na(tiges$uuid) & nzchar(tiges$uuid), , drop = FALSE]
      }
    }
    list(contexte = contexte, tiges = tiges)
  }, error = function(e) NULL)
}

#' Union of stems by uuid, keeping each stem's latest version
#'
#' The phone's own merge (`fusionnerJson()`) is a union by uuid; importing the
#' same share twice must not double the counts.
#'
#' @param tiges A stems data.frame.
#' @return The same, one row per uuid.
#' @noRd
.marculus_tiges_union <- function(tiges) {
  tiges <- .marculus_tiges_normaliser(tiges)
  if (nrow(tiges) < 2L) return(tiges)
  # `order()` est stable : a `modifie` egal, la premiere ligne passee gagne.
  # Une tige lue dans un journal COMPLET (ou un `.marsync`) l'emporte toujours
  # sur sa version NET : le NET peut porter une quantite deja diminuee des
  # annulations, que le journal complet retire une seconde fois.
  net <- !is.na(tiges$journal) & tiges$journal == "NET"
  tiges <- tiges[order(net, -tiges$modifie), , drop = FALSE]
  tiges <- tiges[!duplicated(tiges$uuid), , drop = FALSE]
  tiges[order(tiges$horodatage), , drop = FALSE]
}


# ---- Stockage ---------------------------------------------------------

#' Path of a project's imported Marculus stems
#' @noRd
.marculus_tiges_chemin <- function(project_id) {
  path <- get_project_path(project_id)
  if (is.null(path)) return(NULL)
  file.path(path, "data", "marculus_tiges.json")
}

#' Stems already imported into a project
#'
#' @param project_id Character.
#' @return A stems data.frame, possibly empty.
#' @noRd
marculus_charger_tiges <- function(project_id) {
  p <- .marculus_tiges_chemin(project_id)
  if (is.null(p) || !file.exists(p)) return(.marculus_tiges_vides())
  df <- tryCatch(jsonlite::fromJSON(p, simplifyDataFrame = TRUE),
                 error = function(e) NULL)
  .marculus_tiges_normaliser(df)
}

#' Save a project's stems, atomically
#' @noRd
.marculus_sauver_tiges <- function(project_id, tiges) {
  p <- .marculus_tiges_chemin(project_id)
  if (is.null(p)) return(FALSE)
  dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(p, ".tmp")
  jsonlite::write_json(tiges, tmp, na = "null", digits = NA, pretty = FALSE)
  file.rename(tmp, p)
}


# ---- Totaux et application -------------------------------------------

#' Net stem counts per context, species and class
#'
#' Same rule as the phone (`TotauxMartelage.kt`): PLUS adds its quantity,
#' ANNULATION removes it.
#'
#' @param tiges A stems data.frame.
#' @return A data.frame `contexteId, essence, classe, tiges`, zero cells
#'   dropped.
#' @noRd
marculus_totaux <- function(tiges) {
  tiges <- .marculus_tiges_normaliser(tiges)
  vide <- data.frame(contexteId = character(0), essence = character(0),
                     classe = integer(0), tiges = integer(0),
                     volume_m3 = numeric(0), tiges_cubees = integer(0))
  if (nrow(tiges) == 0L) return(vide)
  delta <- ifelse(toupper(tiges$action) == "ANNULATION", -1L, 1L) *
    as.integer(tiges$quantite)
  agg <- stats::aggregate(delta,
                          by = list(contexteId = tiges$contexteId,
                                    essence = tiges$essence,
                                    classe = tiges$classe),
                          FUN = sum)
  names(agg)[4] <- "tiges"
  vol <- .marculus_volumes_nets(tiges)
  agg <- merge(agg, vol, by = c("contexteId", "essence", "classe"),
               all.x = TRUE, sort = FALSE)
  agg <- agg[agg$tiges != 0L, , drop = FALSE]
  agg[order(agg$contexteId, agg$essence, agg$classe), , drop = FALSE]
}

#' Net stem count of each context, cancellations included
#'
#' @param tiges All stems of the project (already merged).
#' @return A named integer vector (names = context ids), zero kept.
#' @noRd
.marculus_net_par_contexte <- function(tiges) {
  if (is.null(tiges) || !nrow(tiges)) return(integer(0))
  delta <- ifelse(toupper(tiges$action) == "ANNULATION", -1L, 1L) *
    as.integer(tiges$quantite)
  n <- tapply(delta, tiges$contexteId, sum)
  stats::setNames(as.integer(n), names(n))
}

#' Net volume of each case (context x species x class), Marculus' rule
#'
#' Same algorithm as `VolumesMartelage.totaux()` on the phone: stems are
#' stacked per case in time order (then uuid), and a cancellation removes the
#' LAST counted stems of its case, with their volume - not the volume of its own
#' entry, which may lack the height EMERGE needs.
#'
#' @param tiges A stems data.frame carrying unit volumes.
#' @return A data.frame `contexteId, essence, classe, volume_m3` (bois fort
#'   tige, net), `NA` when no counted stem of the case carries a volume (an
#'   empty value is never a zero), and `tiges_cubees`, the net number of
#'   stems that do.
#' @noRd
.marculus_volumes_nets <- function(tiges) {
  vide <- data.frame(contexteId = character(0), essence = character(0),
                     classe = integer(0), volume_m3 = numeric(0),
                    tiges_cubees = integer(0))
  if (nrow(tiges) == 0L) return(vide)
  tiges <- tiges[order(tiges$contexteId, tiges$essence, tiges$classe,
                       tiges$horodatage, tiges$uuid), , drop = FALSE]
  cle <- paste(tiges$contexteId, tiges$essence, tiges$classe, sep = "\r")
  res <- lapply(split(seq_len(nrow(tiges)), factor(cle, levels = unique(cle))),
                function(ix) {
    t <- tiges[ix, , drop = FALSE]
    pile_v <- numeric(0); pile_n <- integer(0)
    for (k in seq_len(nrow(t))) {
      n <- as.integer(t$quantite[k])
      if (toupper(t$action[k]) == "ANNULATION") {
        while (n > 0L && length(pile_n)) {
          m <- length(pile_n); r <- min(n, pile_n[m])
          pile_n[m] <- pile_n[m] - r; n <- n - r
          if (pile_n[m] == 0L) { pile_n <- pile_n[-m]; pile_v <- pile_v[-m] }
        }
      } else {
        pile_v <- c(pile_v, t$volumeTigeM3[k]); pile_n <- c(pile_n, n)
      }
    }
    v <- if (all(is.na(pile_v))) NA_real_ else sum(pile_v * pile_n, na.rm = TRUE)
    data.frame(contexteId = t$contexteId[1], essence = t$essence[1],
               classe = t$classe[1], volume_m3 = v,
               tiges_cubees = sum(pile_n[!is.na(pile_v)]))
  })
  do.call(rbind, res)
}

#' Net number of "Biodiversite" stems per context
#'
#' Stems whose tree quality is `Biodiversite` (`Referentiels.QUALITE_BIODIVERSITE`
#' in Marculus: habitat trees, cavities, standing dead wood), net of
#' cancellations carrying the same quality. Accents and case are ignored.
#'
#' @param tiges A stems data.frame.
#' @return A named integer vector (names: context ids), zero entries kept out.
#' @noRd
marculus_nb_biodiversite <- function(tiges) {
  tiges <- .marculus_tiges_normaliser(tiges)
  q <- tolower(iconv(tiges$qualiteArbre, to = "ASCII//TRANSLIT"))
  bio <- tiges[!is.na(q) & q == "biodiversite", , drop = FALSE]
  if (nrow(bio) == 0L) return(stats::setNames(integer(0), character(0)))
  delta <- ifelse(toupper(bio$action) == "ANNULATION", -1L, 1L) *
    as.integer(bio$quantite)
  n <- tapply(delta, bio$contexteId, sum)
  stats::setNames(as.integer(n), names(n))
}

#' Apply returned Marculus contexts to an action plan
#'
#' For each context whose id is an action of the plan: status, marking date
#' (`date_martelage`, `YYYY-MM-DD`), target year when it stays inside the
#' plan's horizon, and the net number of marked stems (`quantite$nb_tiges`).
#' The field wins over the app; every change goes through
#' [update_action_in_plan()] and is audited.
#'
#' @param plan The action plan.
#' @param contextes Contexts from [marculus_lire_exports()].
#' @param tiges All stems of the project (already merged).
#' @param user Character. Acting user, for the audit.
#' @param annee_base Integer. Reference year of the plan (offsets are counted
#'   from it, see [action_plan_annee_base()]).
#' @return A list: `plan`, `n_actions` (updated), `n_orphelins` (contexts
#'   with no matching action), `ids` (updated action ids).
#' @noRd
marculus_appliquer_retour <- function(plan, contextes, tiges, user = NULL,
                                      annee_base = action_plan_annee_base(plan)) {
  contextes <- .marculus_ancien_volume(contextes)
  ids_plan <- vapply(plan$actions %||% list(), function(a) a$id %||% "", "")
  horizon <- as.integer(plan$horizon_annees %||% 20L)
  # Comptes nets par contexte calcules AVANT le filtre des cases nulles de
  # `marculus_totaux()` : un contexte entierement annule (net 0) disparaissait,
  # et `nb_tiges` gardait l'ancienne valeur au lieu de passer a 0.
  n_par_ctx <- .marculus_net_par_contexte(tiges)
  n_biodiv <- marculus_nb_biodiversite(tiges)

  maj <- character(); orphelins <- 0L
  for (i in seq_len(nrow(contextes))) {
    cid <- contextes$id[i]
    if (!cid %in% ids_plan) { orphelins <- orphelins + 1L; next }
    action <- plan$actions[[match(cid, ids_plan)]]
    upd <- list()

    st <- unname(MARCULUS_STATUTS_RETOUR[toupper(contextes$statut[i] %||% "")])
    if (length(st) == 1L && !is.na(st)) upd$statut <- st
    # Des tiges designees = le martelage a eu lieu : l'action passe a
    # " realisee " dans le Kanban, quel que soit le statut laisse sur le
    # telephone (l'operateur y change rarement la colonne du contexte).
    if (isTRUE(n_par_ctx[cid] > 0L)) upd$statut <- "realisee"

    dm <- contextes$dateMartelage[i]
    if (!is.na(dm)) {
      d <- as.Date(as.POSIXct(dm / 1000, origin = "1970-01-01", tz = "UTC"))
      upd$date_martelage <- format(d, "%Y-%m-%d")
      offset <- as.integer(format(d, "%Y")) - annee_base
      if (offset >= 1L && offset <= horizon) upd$annee_cible <- offset
    }

    q_vol <- NULL
    vt <- contextes$volumeTigeTotalM3[i] %||% NA
    if (length(vt) == 1L && !is.na(vt)) {
      # Totaux du telephone, qui font foi : bois fort tige dans `volume_m3`
      # (colonne Volume, bilan), et une copie `volume_martele_m3` pour la
      # fiche, qui ne doit jamais montrer une estimation IA comme un martelage.
      q_vol <- list(
        volume_m3 = round(vt, 4),
        volume_martele_m3 = round(vt, 4),
        # Cle conservee (projets deja enregistres) : c'est le bois fort total.
        volume_total_m3 = round(contextes$volumeBoisFortTotalM3[i], 4),
        surface_terriere_m2 = round(contextes$surfaceTerriereTotaleM2[i], 4),
        nb_tiges_non_cubees = as.integer(contextes$nbTigesNonCubees[i]))
      # Format 5 : n'ajouter que ce que le fichier porte, pour qu'un retour
      # au format 4 laisse la quantite telle qu'avant.
      vh <- contextes$volumeHouppierTotalM3[i] %||% NA
      if (length(vh) == 1L && !is.na(vh)) q_vol$volume_houppier_m3 <- round(vh, 4)
      # Format 9 : aerien EMERGE sans decoupe, sur les seules tiges EMERGE.
      va <- contextes$volumeAerienTotalM3[i] %||% NA
      if (length(va) == 1L && !is.na(va)) {
        q_vol$volume_aerien_total_m3 <- round(va, 4)
        na <- contextes$nbTigesVolumeAerien[i] %||% NA
        if (length(na) == 1L && !is.na(na)) {
          q_vol$nb_tiges_volume_aerien <- as.integer(na)
        }
      }
      vl <- contextes$affouageLotTotalM3[i] %||% NA
      if (isTRUE(contextes$affouage[i]) && length(vl) == 1L && !is.na(vl)) {
        q_vol$volume_lots_affouage_m3 <- round(vl, 4)
      }
    }
    # Tarif NEMETON : le telephone ecrit un total de 0 quand AUCUNE tige n'a
    # de volume (refus, hauteur a saisir). Ce 0 est un vide : il n'est pas
    # repris, et un ancien volume de martelage est retire.
    d <- marculus_tiges_designees(tiges, cid)
    nemeton <- any(d$cubage %in% "NEMETON")
    cles_vides <- character()
    if (nemeton) {
      vide <- function(col) all(is.na(d[[col]]))
      if (vide("volumeTigeM3")) {
        cles_vides <- c("volume_martele_m3", "volume_total_m3")
        q0 <- action$quantite
        if (!is.null(q0$volume_martele_m3) &&
            isTRUE(all.equal(q0$volume_m3, q0$volume_martele_m3))) {
          cles_vides <- c(cles_vides, "volume_m3")
        }
        q_vol$volume_m3 <- q_vol$volume_martele_m3 <- NULL
      }
      if (vide("volumeBoisFortTotalM3")) cles_vides <- c(cles_vides, "volume_total_m3")
      if (vide("volumeHouppierM3")) cles_vides <- c(cles_vides, "volume_houppier_m3")
      if (vide("volumeAerienTotalM3")) {
        cles_vides <- c(cles_vides, "volume_aerien_total_m3", "nb_tiges_volume_aerien")
      }
      if (vide("affouageLotM3")) cles_vides <- c(cles_vides, "volume_lots_affouage_m3")
      for (k in cles_vides) q_vol[[k]] <- NULL
    }
    # " Sur N tiges sur M " : garde seulement quand des tiges manquent au total.
    m <- sum(d$quantite)
    n_vol <- sum(d$quantite[!is.na(d$volumeTigeM3)])
    nb_tiges_volume <- if (n_vol < m && (nemeton || n_vol > 0L)) as.integer(n_vol)
    versions <- unique(d$versionNemeton[!is.na(d$versionNemeton)])
    version_nemeton <- if (length(versions)) paste(versions, collapse = "|")
    maj_q <- cid %in% names(n_par_ctx) || !is.null(q_vol)
    if (maj_q) {
      q <- action$quantite %||% list()
      for (k in cles_vides) q[[k]] <- NULL
      for (k in names(q_vol)) q[[k]] <- q_vol[[k]]
      q$nb_tiges_volume <- nb_tiges_volume
      q$version_nemeton <- version_nemeton
    }
    if (cid %in% names(n_par_ctx)) {
      q$nb_tiges <- as.integer(n_par_ctx[[cid]])
      q$nb_tiges_biodiversite <- as.integer(n_biodiv[cid] %||% 0L)
      if (is.na(q$nb_tiges_biodiversite)) q$nb_tiges_biodiversite <- 0L
    }
    if (maj_q) upd$quantite <- q

    # Reglages de terrain, gardes pour l'affichage (brief Marculus 2026-10-07,
    # 5 bis). Ils ne sont PAS reemis vers le telephone : une cle absente du
    # fichier y laisse le terrain decider, une cle presente l'ecraserait.
    if (isTRUE(contextes$reglages_connus[i])) {
      rt <- list(affouage = isTRUE(contextes$affouage[i]),
                 volume_max_lot_m3 = as.numeric(contextes$volumeMaxLotM3[i]),
                 tarif = contextes$tarif[i],
                 tarif_numero = contextes$tarifNumero[i],
                 coefficient_forme = contextes$coefficientForme[i])
      rt <- rt[!vapply(rt, function(v) length(v) != 1L || is.na(v), logical(1))]
      # Parts de houppier (format 5) : reglage du terrain, garde pour
      # l'affichage et jamais reemis, comme `tarif`.
      ph <- .marculus_parts_decoder(contextes$partHouppier[i] %||% NA_character_)
      if (length(ph)) rt$part_houppier <- ph
      # Formats 6 a 8 : memes regles, garde pour l'affichage, jamais reemis
      # (`communeInsee`, `tarifsEssence`, `steresParM3`, `partsLot` sont au
      # telephone). `ser` et `millesimeTarifs` servent au controle croise.
      rt$format_csv <- contextes$formatCsv[i]
      rt$steres_par_m3 <- contextes$steresParM3[i]
      cles <- c(commune_insee = "communeInsee", ser = "ser",
                millesime_tarifs = "millesimeTarifs")
      for (nom in names(cles)) {
        v <- trimws(contextes[[cles[[nom]]]][i])
        if (!is.na(v) && nzchar(v)) rt[[nom]] <- v
      }
      rt <- rt[!vapply(rt, function(v) length(v) == 1L && is.atomic(v) && is.na(v),
                       logical(1))]
      te <- .marculus_tarifs_decoder(contextes$tarifsEssence[i])
      if (length(te)) rt$tarifs_essence <- te
      pl <- .marculus_parts_lot_decoder(contextes$partsLot[i])
      if (length(pl)) rt$parts_lot <- pl
      upd$reglages_terrain <- rt
    }

    # Ne garder que ce qui change : un reimport identique ne touche a rien.
    upd <- upd[!vapply(names(upd), function(k) identical(action[[k]], upd[[k]]),
                       logical(1))]
    if (length(upd) == 0L) next
    plan <- update_action_in_plan(plan, cid, upd, user = user)
    maj <- c(maj, cid)
  }
  list(plan = plan, n_actions = length(maj), n_orphelins = orphelins,
       ids = maj)
}

#' Import Marculus exports into a project
#'
#' Reads the files, merges their stems with those already imported (union by
#' uuid), saves them, applies the contexts to the plan and saves it.
#'
#' @param project_id Character.
#' @param chemins Character. Uploaded files.
#' @param user Character. Acting user.
#' @return A list: `plan` (updated, or `NULL` when nothing was readable),
#'   `n_actions`, `n_orphelins`, `n_tiges_nouvelles`, `n_tiges`,
#'   `illisibles`, `ids`.
#' @noRd
marculus_importer <- function(project_id, chemins, user = NULL) {
  lu <- marculus_lire_exports(chemins)
  vide <- list(plan = NULL, n_actions = 0L, n_orphelins = 0L,
               n_tiges_nouvelles = 0L, n_tiges = 0L,
               illisibles = lu$illisibles, csv_anciens = lu$csv_anciens,
               vides = lu$vides, bilans_lots = lu$bilans_lots, nets = lu$nets,
               ids = character())
  if (nrow(lu$contextes) == 0L) return(vide)

  avant <- marculus_charger_tiges(project_id)
  # Les tiges TOUT JUSTE lues passent devant : a `modifie` egal (meme tige
  # reexportee), c'est la version importee qui gagne. Dans l'autre ordre, un
  # CSV au format 3 reimporte apres un format 2 laissait les tiges... sans
  # leurs volumes (constate sur " Reconfort ", 2026-09-25).
  tiges <- .marculus_tiges_union(rbind(lu$tiges, avant))
  n_nouvelles <- length(setdiff(tiges$uuid, avant$uuid))

  plan <- load_action_plan(project_id)
  if (is.null(plan)) return(vide)
  res <- marculus_appliquer_retour(plan, lu$contextes, tiges, user = user)

  .marculus_sauver_tiges(project_id, tiges)
  if (res$n_actions > 0L) save_action_plan(project_id, res$plan)

  list(plan = res$plan, n_actions = res$n_actions,
       n_orphelins = res$n_orphelins, n_tiges_nouvelles = n_nouvelles,
       n_tiges = nrow(tiges), illisibles = lu$illisibles,
       cubages_inconnus = marculus_cubages_inconnus(c(
         lu$tiges$cubage, lu$contextes$tarif)),
       csv_anciens = lu$csv_anciens, vides = lu$vides,
       bilans_lots = lu$bilans_lots, nets = lu$nets, ids = res$ids)
}


# ---- Fiche d'une action : tiges designees et categories ------------------

#' Stems still designated after cancellations, for one context
#'
#' Marculus' rule (`VolumesMartelage.totaux()`): per case (species x class),
#' stems are stacked in time order and a cancellation removes the LAST ones.
#' What is left is the list the marker actually designated.
#'
#' @param tiges All stems of the project.
#' @param contexte_id Character. The context (= action) id.
#' @return The PLUS rows still standing, `quantite` reduced when a
#'   cancellation took part of an entry, in time order.
#' @noRd
marculus_tiges_designees <- function(tiges, contexte_id) {
  tiges <- .marculus_tiges_normaliser(tiges)
  t <- tiges[tiges$contexteId == contexte_id, , drop = FALSE]
  if (nrow(t) == 0L) return(t)
  t <- t[order(t$horodatage, t$uuid), , drop = FALSE]
  garde <- integer(0); reste <- integer(0)
  piles <- list()
  for (k in seq_len(nrow(t))) {
    cle <- paste(t$essence[k], t$classe[k], sep = "\r")
    n <- as.integer(t$quantite[k])
    if (toupper(t$action[k]) == "ANNULATION") {
      p <- piles[[cle]] %||% integer(0)
      while (n > 0L && length(p)) {
        i <- p[length(p)]; r <- min(n, reste[i])
        reste[i] <- reste[i] - r; n <- n - r
        if (reste[i] == 0L) p <- p[-length(p)]
      }
      piles[[cle]] <- p
    } else {
      garde <- c(garde, k); reste <- c(reste, n)
      piles[[cle]] <- c(piles[[cle]] %||% integer(0), length(garde))
    }
  }
  out <- t[garde, , drop = FALSE]
  out$quantite <- reste
  out[out$quantite > 0L, , drop = FALSE]
}

#' Firewood lots of an affouage context, net of cancellations
#'
#' The lot is the one recorded on each stem at marking time and is never
#' recomputed. Cancellations follow the volume rule
#' ([marculus_tiges_designees()]): a cancellation carries no lot, it removes
#' the last stem of its case, and that stem's lot loses its volume.
#'
#' @param tiges All stems of the project.
#' @param contexte_id Character. The context (= action) id.
#' @param volume_max Numeric. Maximum volume per lot (m3), for the state.
#' The volume that closes a lot is the one the phone counted for it
#' (`affouageLotM3`, format 5): the whole tree without a crown, the crown only
#' otherwise. A file in format 4 or older has none, and the bole volume
#' (`volumeTigeM3`) stands in, which is what the phone counted then.
#'
#' @return A data.frame `lot` (integer, `NA` = stems without a lot), `tiges`,
#'   `volume_m3` (volume counted in the lot), `volume_tige_m3`,
#'   `volume_houppier_m3`, `tiges_cubees` (stems with a lot volume), `etat`
#'   (`"complet"` when the volume reaches the
#'   maximum, `"incomplet"` otherwise, `"sans_lot"` for the `NA` row), ordered
#'   by lot.
#' @noRd
marculus_bilan_lots <- function(tiges, contexte_id, volume_max = NA_real_) {
  vide <- data.frame(lot = integer(0), tiges = integer(0),
                     volume_m3 = numeric(0), volume_tige_m3 = numeric(0),
                     volume_houppier_m3 = numeric(0),
                     tiges_cubees = integer(0), etat = character(0))
  d <- marculus_tiges_designees(tiges, contexte_id)
  # Refus NEMETON : ni volume ni decompte du lot (regle du telephone, format 10).
  d <- d[is.na(d$motif), , drop = FALSE]
  if (nrow(d) == 0L) return(vide)
  # Sans `affouageLotM3` (format <= 4) la tige compte son volume tige ; jamais
  # pour NEMETON, ou une cellule vide veut dire " pas de volume au lot ".
  v_lot <- ifelse(is.na(d$affouageLotM3) & !d$cubage %in% "NEMETON",
                  d$volumeTigeM3, d$affouageLotM3)
  cle <- ifelse(is.na(d$lot), -1L, d$lot)
  somme <- function(x) {
    as.numeric(tapply(x * d$quantite, cle, function(y)
      if (all(is.na(y))) NA_real_ else sum(y, na.rm = TRUE)))
  }
  n <- tapply(d$quantite, cle, sum)
  lot <- as.integer(names(n))
  out <- data.frame(lot = ifelse(lot < 0L, NA_integer_, lot),
                    tiges = as.integer(n), volume_m3 = somme(v_lot),
                    volume_tige_m3 = somme(d$volumeTigeM3),
                    volume_houppier_m3 = somme(d$volumeHouppierM3),
                    tiges_cubees = as.integer(tapply(
                      d$quantite * !is.na(v_lot), cle, sum)))
  # Egalite = lot clos (regle du telephone).
  out$etat <- ifelse(is.na(out$lot), "sans_lot",
                     ifelse(!is.na(out$volume_m3) & is.finite(volume_max) &
                              volume_max > 0 & out$volume_m3 >= volume_max,
                            "complet", "incomplet"))
  out[order(is.na(out$lot), out$lot), , drop = FALSE]
}

#' Wood size category of a class, as Marculus files it
#'
#' Default thresholds of `SeuilsCategories.DEFAUT` (Marculus), on the
#' DIAMETER: PB < 27.5 cm <= BM < 47.5 <= GB < 67.5 <= TGB. A circumference
#' class is brought back to a diameter first (classe / pi). The phone lets the
#' operator change these thresholds; they are not exported, so the defaults
#' apply here.
#'
#' @param classe Integer class.
#' @param mode `"DIAMETRE"` (default when unknown) or `"CIRCONFERENCE"`.
#' @return Character `PB`, `BM`, `GB` or `TGB`.
#' @noRd
marculus_categorie <- function(classe, mode = "DIAMETRE") {
  mode <- rep_len(as.character(mode), length(classe))
  mode <- ifelse(is.na(mode), "DIAMETRE", toupper(mode))
  d <- ifelse(mode == "CIRCONFERENCE", classe / pi, classe)
  as.character(cut(d, c(-Inf, 27.5, 47.5, 67.5, Inf),
                   labels = c("PB", "BM", "GB", "TGB"), right = FALSE))
}

# ---- Tarif NEMETON ------------------------------------------------------

# Methodes de la colonne `Cubage` (`VolumesMartelage.Methode`) et tarifs de
# `tarifsEssence` : seuls les prefixes comptent (`SCHAEFFER_RAPIDE:9`).
MARCULUS_CUBAGES_CONNUS <- c("AUCUN", "EMERGE", "NON_CUBABLE", "NEMETON", "FORME",
                             "SCHAEFFER_RAPIDE", "SCHAEFFER_INTERMEDIAIRE",
                             "SCHAEFFER_LENT", "SCHAEFFER_TRES_LENT")

#' Cubing methods or tariffs this version does not know
#' @param x Character, `cubage` or tariff names.
#' @return The unknown values, raw and unique.
#' @noRd
marculus_cubages_inconnus <- function(x) {
  x <- unique(x[!is.na(x) & nzchar(x)])
  x[!sub(":.*$", "", x) %in% MARCULUS_CUBAGES_CONNUS]
}

#' Label of a cubing method: NEMETON is translated, an unknown value is kept raw
#' and flagged, the others stay as before
#' @noRd
.marculus_cubage_libelle <- function(x, i18n) {
  vapply(x, function(v) {
    if (is.na(v)) return(NA_character_)
    if (identical(v, "NEMETON")) return(i18n$t("marculus_tarif_nemeton"))
    if (length(marculus_cubages_inconnus(v))) {
      return(sprintf(i18n$t("marculus_tarif_inconnu_fmt"), v))
    }
    v
  }, character(1), USE.NAMES = FALSE)
}

#' " Provisional values " sentence while a NEMETON version says so
#' @param versions Character, package versions (`|`-separated allowed).
#' @return A character, or `NULL`.
#' @noRd
.marculus_mention_provisoire <- function(versions, i18n) {
  v <- unlist(strsplit(as.character(versions[!is.na(versions)]), "|", fixed = TRUE))
  v <- unique(v[grepl("provisoire", v, ignore.case = TRUE)])
  if (!length(v)) return(NULL)
  sprintf(i18n$t("marculus_provisoire_fmt"), paste(v, collapse = ", "))
}
