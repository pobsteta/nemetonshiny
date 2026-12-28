# service_marculus.R - export vers Marculus (martelage sur telephone Android)
#
# Marculus lit UN GeoPackage par contexte de martelage, et c'est le NOM DE LA
# TABLE qui dit le role de chaque couche, pas sa geometrie
# (`marculus/docs/specs/couches-gpkg.md`) :
#
#   `desserte`        -> routes, pistes et chemins, purement informatif
#   `houppier`        -> hauteur des tiges (h_max), non produit ici (cf. plus bas)
#   tout autre nom    -> PARCELLES, avec rattachement spatial des tiges
#
# La regle de repli est un piege autant qu'une commodite : une couche mal nommee
# devient une couche de parcelles, et chacune de ses entites devient candidate
# au rattachement des tiges. D'ou les noms figes en constantes ici plutot
# qu'ecrits au fil de l'eau.
#
# Les contextes eux-memes voyagent en JSON, via le meme format que le partage
# multi-operateurs (`.marsync`). Cote telephone c'est `fusionnerJson()` qui le
# lit : UNION PAR UUID, non destructive et atomique. Un fichier ne portant que
# des `contextes` cree donc les contextes sans toucher aux tiges deja saisies -
# c'est ce qui rend cet export sur : il n'ecrase rien.
#
# NON PRODUIT ICI : la couche `houppier`. Elle demande une segmentation de
# couronnes sur MNH (apex + delimitation), qui est de la LOGIQUE METIER et
# appartient donc a `nemeton` (regle 1). Brief a emettre ; le GPKG produit ici
# est valide sans elle, l'app telephone se contentant de ne pas estimer les
# hauteurs.


# ---- Constantes -------------------------------------------------------

#' Action types that designate stems, and so become a marking context
#'
#' @description
#' The criterion is the operator's gesture, not the silvicultural intent: an
#' action becomes a Marculus context when someone will walk the stand and
#' designate stems one by one. Thinning and clear-cut mark what leaves;
#' respacing marks what stays; an observation covers the inventory rounds,
#' which count stems the same way.
#'
#' Plantation, desserte or protection are deliberately absent: nothing is
#' designated stem by stem there, and an empty context on the phone is worse
#' than no context at all.
#'
#' @noRd
MARCULUS_CONTEXT_ACTION_TYPES <- c(
  "eclaircie", "coupe_rase", "depressage", "observation"
)

#' Table names Marculus recognises
#'
#' Anything not in this list is read as a parcel layer, tenement attachment
#' included. Never write a layer under a name that is not deliberate.
#'
#' @noRd
MARCULUS_LAYER_PARCELLES <- "parcelle"
MARCULUS_LAYER_DESSERTE  <- "desserte"
MARCULUS_LAYER_HOUPPIER  <- "houppier"

#' GDAL options for the bundle's GeoPackages
#'
#' `OGR_SQLITE_SYNCHRONOUS = OFF` : SQLite ne force plus l'ecriture disque a
#' chaque transaction. Ces GeoPackages sont TEMPORAIRES - zippes puis effaces
#' dans la foulee - et la durabilite en cas de coupure n'y sert a rien. Mesure
#' sur " Reconfort " (20 contextes) : ecritures 31,2 s -> 1,4 s.
#'
#' @noRd
MARCULUS_GPKG_CONFIG <- c(OGR_SQLITE_SYNCHRONOUS = "OFF")

#' Field separators of the encoded `essences` column
#'
#' Marculus stores the marking sheet's columns in one string:
#' `nom US argb_fond US argb_texte`, records joined by RS. Same bytes as
#' `MartelageRepository.kt` (RS = 0x1E, US = 0x1F).
#'
#' @noRd
MARCULUS_RS <- "\u001E"
MARCULUS_US <- "\u001F"

#' Kanban states, app side to phone side
#'
#' The two vocabularies coincide exactly - five states, same order, same
#' meaning. Only the case differs (`EtatKanban.name` is upper case), which is
#' the whole of this mapping.
#'
#' @noRd
MARCULUS_STATUTS <- c(
  proposee    = "PROPOSEE",
  validee     = "VALIDEE",
  planifiee   = "PLANIFIEE",
  realisee    = "REALISEE",
  abandonnee  = "ABANDONNEE"
)


# ---- Contextes --------------------------------------------------------

#' Encode marking-sheet columns the way Marculus stores them
#'
#' @param essences Character vector of species labels. Empty is legitimate:
#'   the phone then shows an empty sheet, and the operator adds the columns.
#'   That is the honest default while the project carries no species layer.
#'   Each column gets its BD Foret colour ([.marculus_couleurs_essences()]).
#' @return A length-1 character, `""` for no species.
#' @noRd
.marculus_encode_essences <- function(essences) {
  essences <- essences[!is.na(essences) & nzchar(essences)]
  if (length(essences) == 0L) return("")
  coul <- .marculus_couleurs_essences(essences)
  paste(
    vapply(seq_along(essences), function(i) {
      paste(essences[i], coul$fond[i], coul$texte[i], sep = MARCULUS_US)
    }, character(1)),
    collapse = MARCULUS_RS
  )
}

#' BD Foret V2 colour of a species name, as Marculus picks them
#'
#' @description
#' Marculus colours each column of its marking sheet from the BD Foret V2
#' chromatic reference (`marculus/docs/essences-bdforet-v2.html`,
#' `Referentiels.COULEURS_ESSENCES_DEFAUT`). Until v0.148.0 the export sent
#' every species white on black, so the phone showed a uniform sheet. The name
#' is matched on its family (all oaks share the deciduous-oak blue, all
#' Scots pines the Scots-pine orange...), with Marculus' own deviation: spruce
#' takes the red-orange, to part it from fir, which BD Foret groups with it.
#'
#' @param nom Character. A species name, accents allowed.
#' @return A `#RRGGBB` string, or `NA` when the family is not in the reference.
#' @noRd
.marculus_couleur_bdforet <- function(nom) {
  n <- tolower(iconv(nom, to = "ASCII//TRANSLIT"))
  regles <- list(
    c("chene vert|chene-liege|chene liege|chene kermes", "#AEAD3C"),
    c("chene",                                         "#2A7FA6"),
    c("hetre",                                         "#5061B8"),
    c("chataignier",                                   "#4FA15A"),
    c("robinier",                                      "#86B23F"),
    c("peuplier",                                      "#2FA1B0"),
    c("sapin",                                         "#94304D"),
    c("epicea",                                        "#C2502F"),
    c("douglas",                                       "#B23B39"),
    c("meleze",                                        "#C2502F"),
    c("pin a crochets|pin cembro|cembro",              "#9E3A66"),
    c("pin sylvestre",                                 "#D07A2E"),
    c("laricio|pin noir",                              "#D98E2A"),
    c("pin maritime",                                  "#E0A52C"),
    c("pin d.alep|alep",                               "#E8C234"),
    c("^pin|\\bpin\\b",                              "#C2A877"),
    c("cedre|if\\b|thuya|cypres|tsuga|genevrier|resineux|conifere", "#AE9381")
  )
  for (r in regles) if (grepl(r[1], n)) return(r[2])
  NA_character_
}

#' Background and text colours of the exported species, one per column
#'
#' Each species takes its BD Foret colour ([.marculus_couleur_bdforet()]); a
#' species outside the reference takes "Autre feuillu pur". Species that
#' would then share a colour (sessile and pedunculate oak; ash, maple and
#' hornbeam, all "other broadleaf") get, from the second one on, a NUANCE of
#' that family colour - lighter, then darker, then lighter still: two columns
#' that look alike are columns where a stem lands in the wrong one, but two
#' oaks should still read as oaks. Text is white on a dark background, black
#' on a light one (relative luminance, WCAG).
#'
#' @param essences Character. Species names, in column order.
#' @return A list of two integer vectors, `fond` and `texte`: signed 32-bit
#'   ARGB, as `Color.toArgb()` gives them on Android.
#' @noRd
.marculus_couleurs_essences <- function(essences) {
  famille <- vapply(essences, .marculus_couleur_bdforet, character(1),
                    USE.NAMES = FALSE)
  famille[is.na(famille)] <- "#7E8E9C"
  # Nuance k d'une couleur : melange vers le blanc (k impair) ou le noir
  # (k pair), de plus en plus fort.
  nuance <- function(h, k) {
    if (k == 0L) return(h)
    v <- grDevices::col2rgb(h)[, 1]
    t <- min(0.3 * ceiling(k / 2), 0.75)
    cible <- if (k %% 2L == 1L) 255 else 0
    v <- round(v + (cible - v) * t)
    sprintf("#%02X%02X%02X", v[1], v[2], v[3])
  }
  rang <- stats::ave(seq_along(famille), famille, FUN = seq_along) - 1L
  hex <- mapply(nuance, famille, rang, USE.NAMES = FALSE)
  rgb <- grDevices::col2rgb(hex) / 255
  lin <- ifelse(rgb <= 0.03928, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
  lum <- 0.2126 * lin[1, ] + 0.7152 * lin[2, ] + 0.0722 * lin[3, ]
  argb <- function(h) {
    v <- 0xFF000000 + strtoi(substr(h, 2, 7), 16L)
    as.integer(v - 2^32)
  }
  list(fond  = vapply(hex, argb, integer(1), USE.NAMES = FALSE),
       # Texte au meilleur contraste WCAG : blanc (1,05 / (L + 0,05)) ou noir
       # ((L + 0,05) / 0,05). Un seuil fixe mettait du blanc a 2,6:1 sur le bleu
       # clair du chene pedoncule.
       texte = ifelse((lum + 0.05) / 0.05 > 1.05 / (lum + 0.05),
                      -16777216L, -1L))
}

#' Human designation of a tenement group, for a context name
#'
#' @description
#' `ug_id` is an internal identifier - `ug_1`, or `ug_20260822203555_001` after
#' an ONF crossing. On a phone, a flat list of "Couchey - ug_20260822203555_001
#' - coupe_rase" cannot be navigated: the marker knows their **forest parcel**,
#' not the row it occupies in a table. The label is what the crossing already
#' wrote - "Foret communale de Couchey - parcelle 1".
#'
#' The forest name is dropped when it repeats the project's, which it usually
#' does: "Couchey - Foret communale de Couchey - parcelle 1 - coupe_rase" says
#' Couchey twice for no gain. What is kept is the part that distinguishes one
#' site from the next.
#'
#' Falls back to `ug_id` when the project carries no label - a legacy project
#' whose `ugs` is a bare character vector, or a group the crossing never named.
#' An identifier is poor, an empty middle is worse.
#'
#' @param project The loaded project.
#' @param ug_id Character. Tenement group identifier.
#' @param nom_projet Character. Project name, used to spot the repetition.
#' @return A length-1 character.
#' @noRd
.marculus_ug_label <- function(project, ug_id, nom_projet = NULL) {
  id <- as.character(ug_id %||% "?")
  ugs <- project$ugs
  if (!is.data.frame(ugs) || !all(c("ug_id", "label") %in% names(ugs))) return(id)

  lab <- as.character(ugs$label)[match(id, as.character(ugs$ug_id))]
  if (length(lab) != 1L || is.na(lab) || !nzchar(trimws(lab))) return(id)
  lab <- trimws(lab)

  # " Foret communale de Couchey - parcelle 1 " -> " parcelle 1 " quand le
  # projet s'appelle deja Couchey. Le separateur est le tiret cadratin que pose
  # le croisement ; sans lui, on garde le libelle entier.
  if (!is.null(nom_projet) && nzchar(nom_projet) &&
      grepl(nom_projet, lab, fixed = TRUE)) {
    morceaux <- strsplit(lab, "\u2014|\u2013| - ")[[1]]
    queue <- trimws(morceaux[length(morceaux)])
    if (length(morceaux) > 1L && nzchar(queue)) return(queue)
  }
  lab
}


#' Build the Marculus context of one action plan action
#'
#' @description
#' Every field `versContexte()` reads with a non-optional getter is emitted:
#' `id`, `nom`, `mode`, `classeMin`, `classeMax`, `classePas`, `increment`,
#' `exporte`, `dateCreation`. A missing one makes the phone-side import throw,
#' so they are written unconditionally rather than when convenient.
#'
#' `cheminGpkg` stays absent on purpose. It is a path in the phone's private
#' storage, which this side cannot know: the operator attaches the GeoPackage
#' to the context once, on the device.
#'
#' @param action One action of the plan.
#' @param project The loaded project (names the context, dates it).
#' @param essences Character vector of species for the marking sheet.
#' @param gpkg_nom File name of this context's GeoPackage inside the bundle,
#'   or `NULL`. Emitted as `gpkgNom`, an **unknown key** to every Marculus
#'   released so far - `JSONObject` ignores what it does not read, so the field
#'   is inert until the app learns to open a bundle
#'   (`specs/BRIEF-marculus-import-zip.md`). It is what would let the phone pair
#'   context and file by itself, instead of thirteen manual attachments.
#' @param suffixe Optional text appended to the name, to tell apart two
#'   contexts that would otherwise read the same (see
#'   [.marculus_suffixes_doublons()]).
#' @param tarifs Schaeffer tariff proposal of the project
#'   ([marculus_tarifs_preparer()]), or `NULL`. When given, the context carries
#'   `ser`, `millesimeTarifs` and `tarifsProposes` (forest level only,
#'   restricted to `essences`; key omitted when empty),
#'   keys unknown to Marculus releases before the spec 062 ones, hence inert
#'   there. `tarif`, `tarifNumero` and `tarifNumeroParEssence` are field
#'   settings and are never emitted.
#' @return A named list, ready for `jsonlite::toJSON()`.
#' @noRd
marculus_context_from_action <- function(action, project, essences = character(0),
                                         gpkg_nom = NULL, suffixe = NULL,
                                         annee_base = NULL, tarifs = NULL) {
  nom_projet <- project$metadata$name %||% project$id
  ug <- .marculus_ug_label(project, action$ug_id, nom_projet)
  type <- action$type %||% "autre"
  libelle <- if (identical(type, "autre")) (action$type_libre %||% type) else type

  # Le nom porte l'UGF ET l'action : sur le telephone, la liste des contextes
  # est plate, et " Dabo " repete douze fois ne se navigue pas.
  nom <- sprintf("%s - %s - %s", nom_projet, ug, libelle)
  if (!is.null(suffixe) && nzchar(suffixe)) nom <- paste(nom, suffixe)

  statut <- unname(MARCULUS_STATUTS[action$statut %||% "proposee"])
  if (is.na(statut) || is.null(statut)) statut <- "PROPOSEE"

  # Millisecondes depuis l'epoque : `getLong` cote Kotlin.
  now_ms <- round(as.numeric(Sys.time()) * 1000)

  # L'annee cible devient la date de martelage, faute de mieux : c'est la seule
  # date que porte une action. Un 1er janvier n'est pas une date de chantier -
  # l'operateur la corrigera - mais laisser le champ vide priverait la liste de
  # son tri, qui est par date de martelage decroissante. Decision du
  # 2026-10-02 (option A du brief " date de martelage ") : on garde ce
  # substitut, et l'export DIT combien de contextes le portent
  # (`n_date_annee`, message de fin d'export) - c'est une annee de programme,
  # pas une date saisie.
  #
  # `annee_cible` est un DECALAGE (1..horizon) depuis l'annee en cours, pas une
  # annee civile : le tableau du Plan d'actions affiche `annee + annee_cible`.
  # Jusqu'en v0.145.0 l'export en faisait directement une annee, et Marculus
  # recevait des martelages au 1er janvier de l'an 1, 2, ... 13.
  annee <- .marculus_annee_civile(action$annee_cible,
                                 base = annee_base %||% .annee_courante())
  date_martelage <- if (!is.na(annee)) {
    round(as.numeric(as.POSIXct(sprintf("%d-01-01", annee), tz = "UTC")) * 1000)
  } else NULL
  # Une date revenue du terrain (import Marculus, `date_martelage`) prime sur
  # le 1er janvier deduit de l'annee : l'aller-retour ne la perd pas.
  dm <- suppressWarnings(as.Date(action$date_martelage %||% NA_character_))
  if (length(dm) == 1L && !is.na(dm)) {
    date_martelage <- round(as.numeric(as.POSIXct(format(dm), tz = "UTC")) * 1000)
  }

  # Mesure au DIAMETRE, classes 20 a 90 cm par pas de 5 : les valeurs par
  # defaut d'un contexte cree sur le telephone (`CreationContexteScreen.kt`).
  # Jusqu'en v0.148.1 l'export partait en circonference 20-200, que
  # l'operateur devait corriger chantier par chantier.
  ctx <- list(
    id           = action$id %||% paste0("act-", ug),
    nom          = nom,
    mode         = "DIAMETRE",
    classeMin    = 20L,
    classeMax    = 90L,
    classePas    = 5L,
    essences     = .marculus_encode_essences(essences),
    increment    = 1L,
    exporte      = FALSE,
    dateCreation = now_ms,
    statut       = statut,
    modifie      = now_ms
  )
  cmt <- action$commentaire %||% ""
  if (nzchar(cmt)) ctx$commentaire <- cmt
  if (!is.null(date_martelage)) ctx$dateMartelage <- date_martelage
  # Nom de fichier NU, jamais un chemin : le lot est a plat, et un chemin
  # relatif ouvrirait la porte au zip-slip cote telephone.
  if (!is.null(gpkg_nom) && nzchar(gpkg_nom)) ctx$gpkgNom <- basename(gpkg_nom)
  if (!is.null(tarifs)) {
    if (length(tarifs$ser) == 1L && nzchar(tarifs$ser)) ctx$ser <- tarifs$ser
    # Forme nue `2011-2025`, comme Marculus ; un cache ancien porte "IFN".
    if (length(tarifs$millesime) == 1L && !is.na(tarifs$millesime)) {
      ctx$millesimeTarifs <- .marculus_tarifs_millesime_nu(tarifs$millesime)
    }
    # Cles = libelles EXACTEMENT tels qu'emis dans `essences` ; une essence
    # sans proposition est absente. Seul le niveau foret (numero > 0) est
    # emis : le telephone recalcule les autres. Cle OMISE s'il n'en reste aucune.
    props <- .marculus_tarifs_foret(tarifs$essences)
    props <- props[intersect(essences, names(props))]
    if (length(props)) ctx$tarifsProposes <- props
  }
  ctx
}

#' Serialise contexts into the file the phone merges
#'
#' @description
#' Shaped like `exporterContexteJson()`: `version`, `contextes`, `tiges`,
#' `configs`. The last two are emitted **empty** and that is the point - the
#' phone merges by UUID, so an empty `tiges` adds nothing and removes nothing.
#'
#' `referentiels` is deliberately absent: `fusionnerJson()` ignores it (each
#' device keeps its own), and only `importerJson()` would read it - the
#' destructive entry point, which wipes contexts, stems and configs before
#' inserting. This file must never be handed to that one.
#'
#' @param contexts List of contexts from [marculus_context_from_action()].
#' @return A length-1 JSON character.
#' @noRd
marculus_sync_json <- function(contexts) {
  payload <- list(
    version   = 1L,
    contextes = contexts,
    tiges     = list(),
    configs   = list()
  )
  as.character(jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null",
                                digits = NA, pretty = TRUE))
}


# ---- Couches vectorielles ---------------------------------------------

#' Commune name rather than its INSEE code
#'
#' The parcels carry `commune` filled with the **code** (`48042`), the cadastre
#' being keyed on it. Marculus displays that column as-is, and a five-digit
#' number tells a marker on the ground nothing. `commune_geometry` carries the
#' pair `code` / `nom`, cached at save time: it is the only place in the project
#' where the name lives.
#'
#' Falls back to the code when the name is missing - a legacy project has no
#' `commune_geometry`, and showing the code beats showing nothing.
#'
#' @param project The loaded project.
#' @param codes Character vector of commune codes, one per feature.
#' @return Character vector of the same length.
#' @noRd
.marculus_commune <- function(project, codes) {
  cg <- project$commune_geometry
  if (!inherits(cg, "sf") || !all(c("code", "nom") %in% names(cg))) return(codes)
  noms <- as.character(cg$nom)[match(as.character(codes), as.character(cg$code))]
  ifelse(is.na(noms) | !nzchar(noms), codes, noms)
}


#' Parcel layer of one action, in the shape Marculus reads
#'
#' @description
#' The perimeter is the action's **tenement**, not the whole project: a context
#' is one work site. Attributes follow the column names the phone looks for -
#' `proprietaire`, `foret`, `commune`, `section`, `numero` - taken from the
#' project's metadata and from the cadastral parcel each tenement comes from.
#'
#' Surface is not written: Marculus computes it from the geometry (geodesic
#' area) and reads no surface attribute.
#'
#' @param project The loaded project.
#' @param ug_id Character. The action's tenement group.
#' @return An `sf` of polygons, or `NULL` when the tenement is unknown.
#' @noRd
.marculus_parcelles <- function(project, ug_id) {
  ten <- project$tenements
  if (!inherits(ten, "sf") || nrow(ten) == 0L) return(NULL)
  if (!is.null(ug_id) && "ug_id" %in% names(ten)) {
    ten <- ten[!is.na(ten$ug_id) & ten$ug_id == ug_id, , drop = FALSE]
  }
  if (nrow(ten) == 0L) return(NULL)

  par <- project$parcels
  idx <- if (inherits(par, "sf") && "id" %in% names(par)) {
    match(ten$parent_parcelle_id, par$id)
  } else rep(NA_integer_, nrow(ten))

  pick <- function(col) {
    if (!inherits(par, "sf") || !(col %in% names(par))) return(NA_character_)
    as.character(par[[col]])[idx]
  }

  out <- sf::st_sf(
    proprietaire = project$metadata$owner %||% NA_character_,
    foret        = project$metadata$name  %||% NA_character_,
    commune      = .marculus_commune(project, pick("commune")),
    section      = pick("section"),
    numero       = pick("numero"),
    ug           = as.character(ten$ug_id %||% NA_character_),
    geometry     = sf::st_geometry(ten)
  )
  sf::st_make_valid(out)
}

#' Desserte layer of a project, folded into the single table Marculus reads
#'
#' @description
#' The tab produces four layers - `desserte_existante` (BD TOPO corrected),
#' `reseau_cree` (the tracks the engine designs), `osm_track` and
#' `desserte_detectee`. Marculus reads **one** table named `desserte`, so they
#' are concatenated rather than shipped side by side: on the phone the layer is
#' informative, it carries no calculation, and four ochre layers would say
#' nothing more than one.
#'
#' What survives the fold is the provenance, in `type`: an operator seeing a
#' track on screen needs to know whether it exists on the ground or is a
#' proposal on paper. That distinction is the only one worth a column here.
#'
#' When that tab never ran, the Accessibility run's own `desserte` serves as a
#' fallback - see `.marculus_desserte_accessibilite()`.
#'
#' @param project_id Character. Project identifier.
#' @return An `sf` of lines, or `NULL` when no desserte run left anything.
#' @noRd
.marculus_desserte <- function(project_id) {
  path <- get_project_path(project_id)
  if (is.null(path)) return(NULL)

  morceaux <- .marculus_desserte_onglet(path)
  # Repli sur l'onglet Accessibilite. Un projet peut n'avoir jamais ouvert
  # l'onglet Desserte et porter quand meme son reseau : `run_accessibility()`
  # acquiert la BD TOPO par le meme `foretaccess::acquire_desserte()` et la
  # range dans SON cache. C'est la meme desserte existante, a un repertoire
  # pres - la refuser ne protegeait rien, elle partait juste vide sur le
  # telephone. Repli et non union : quand les deux onglets ont tourne, la
  # couche de l'onglet Desserte redit la meme BD TOPO, corrigee en plus.
  if (length(morceaux) == 0L) morceaux <- .marculus_desserte_accessibilite(path)
  if (length(morceaux) == 0L) return(NULL)

  out <- do.call(rbind, morceaux)
  # Marculus accepte LINESTRING et MULTILINESTRING ; une desserte cartographiee
  # en surface serait contouree cote telephone. On ne lui envoie que des lignes.
  geom_ok <- as.character(sf::st_geometry_type(out)) %in%
    c("LINESTRING", "MULTILINESTRING")
  out <- out[geom_ok, , drop = FALSE]
  if (nrow(out) == 0L) NULL else out
}

#' The four layers the Desserte tab leaves in its own cache
#'
#' @param path Project root.
#' @return A list of `sf`, possibly empty.
#' @noRd
.marculus_desserte_onglet <- function(path) {
  cache <- file.path(path, "cache", "desserte")
  if (!dir.exists(cache)) return(list())

  # Reseau du DERNIER moteur lance (un GeoPackage par moteur depuis l'audit
  # 1.0 ; l'ancien fichier partage reste lu en repli).
  reseau <- basename(.desserte_gpkg_courant(cache))
  sources <- list(
    list(gpkg = reseau,                    layer = "desserte_existante", type = "existante"),
    list(gpkg = reseau,                    layer = "reseau_cree",        type = "piste_creee"),
    list(gpkg = "desserte_osm.gpkg",       layer = "osm_track",          type = "osm"),
    list(gpkg = "desserte_detectee.gpkg",  layer = "desserte_detectee",  type = "detectee")
  )

  morceaux <- list()
  for (s in sources) {
    d <- .marculus_read_desserte(file.path(cache, s$gpkg), s$layer, s$type)
    if (!is.null(d)) morceaux[[length(morceaux) + 1L]] <- d
  }
  morceaux
}

#' The desserte the Accessibility run left behind, used as a fallback
#'
#' Same BD TOPO network, same acquisition, another cache directory. Typed
#' `existante` because that is what it is: acquired from the ground truth, not
#' designed by the engine.
#'
#' @param path Project root.
#' @return A list of at most one `sf`.
#' @noRd
.marculus_desserte_accessibilite <- function(path) {
  gp <- .accessibility_gpkg_path(path)
  d <- .marculus_read_desserte(gp, "desserte", "existante")
  if (is.null(d)) list() else list(d)
}

#' Read one desserte layer and reduce it to what Marculus reads
#'
#' @param gp Path to a GeoPackage, possibly absent or `NULL`.
#' @param layer Layer name.
#' @param type Provenance written into the `type` column.
#' @return An `sf` of `nom`/`type`/geometry in EPSG:4326, or `NULL`.
#' @noRd
.marculus_read_desserte <- function(gp, layer, type) {
  if (is.null(gp) || !file.exists(gp)) return(NULL)
  lyr <- tryCatch(sf::st_layers(gp)$name, error = function(e) character(0))
  if (!(layer %in% lyr)) return(NULL)
  d <- tryCatch(sf::st_read(gp, layer = layer, quiet = TRUE),
                error = function(e) NULL)
  if (!inherits(d, "sf") || nrow(d) == 0L) return(NULL)

  geom <- tryCatch(sf::st_geometry(sf::st_transform(d, 4326)),
                   error = function(e) NULL)
  if (is.null(geom)) return(NULL)

  nom <- if ("nom" %in% names(d)) as.character(d$nom) else NA_character_
  sf::st_sf(nom = nom, type = type, geometry = geom)
}


#' Where a project's segmented crowns live
#'
#' Beside the other cached layers, under their own directory: the crowns are a
#' derived product of the CHM, not a source, and they are rewritten whenever the
#' indicators are recomputed.
#'
#' @param project_id Character. Project identifier.
#' @return A path, or `NULL` when the project is unknown.
#' @noRd
.houppiers_cache_path <- function(project_id) {
  path <- get_project_path(project_id)
  if (is.null(path)) return(NULL)
  file.path(path, "cache", "layers", "houppiers", "houppiers.gpkg")
}

#' Segment the crowns once, at computation time, and cache them
#'
#' @description
#' Called at the end of `start_computation()`. The crowns serve no indicator -
#' they go into the Marculus bundle, where the phone reads `h_max` to pre-fill
#' the height of a marked stem.
#'
#' **Why here and not at download time.** Segmenting cost 173 s on Couchey, and
#' bounding the extent barely helps (162 s without) - the tile is read and
#' re-sampled either way. In a `downloadHandler` that is 173 s of frozen
#' session. Here, we are already inside the memory-capped child, after work that
#' counts in hours, and the CHM has just been produced.
#'
#' Best-effort throughout: a project with no CHM, a core without
#' `segment_houppiers()`, a segmentation that throws - none of these may fail a
#' computation that otherwise succeeded.
#'
#' @param project_id Character. Project identifier.
#' @return Invisibly the number of crowns written, `0` when nothing was. Why
#'   nothing was is recorded by [.persist_houppiers_statut()].
#' @noRd
# Ecrit le verdict " CHM suspect " du coeur dans les metadonnees du projet.
#
# Le coeur (>= 0.191.1) sait dire qu'un modele de hauteur est vraisemblablement
# une prediction ratee se faisant passer pour une coupe rase. Il le disait dans
# le vide : rien cote app ne lisait `chm_suspect`.
#
# Portee reelle du garde-fou : un projet SANS couverture LiDAR. Avec du LiDAR,
# `resolve_project_chm(validate = .chm_exploitable)` a deja ecarte l'ortho
# plate en amont (le projet " Fordead " est en `chm_source: lidar_hd` pour
# cette raison). Sans repli possible, en revanche, l'app affichait un volume
# nul sans rien dire.
.persist_chm_verdict <- function(project_id, hp) {
  v <- attr(hp, "chm_verdict")
  if (is.null(v) && inherits(hp, "chm_suspect_vide")) v <- attr(hp, "verdict")
  if (is.null(v)) return(invisible(FALSE))
  tryCatch({
    update_project_metadata(project_id, list(
      chm_suspect      = isTRUE(v$suspect),
      chm_suspect_max  = if (isTRUE(v$suspect)) v$chm_max else NULL,
      chm_suspect_frac = if (isTRUE(v$suspect)) v$frac_low else NULL
    ))
    if (isTRUE(v$suspect)) {
      cli::cli_warn(c(
        "CHM suspect sur le projet {.val {project_id}}.",
        i = "Le modele de hauteur ressemble a une prediction ratee plutot \\
             qu'a une coupe rase ; le volume bois sera nul a tort.",
        i = "Hauteur maximale du CHM : {.val {v$chm_max}} m."
      ))
    }
    TRUE
  }, error = function(e) {
    cli::cli_warn("Verdict CHM non persiste : {conditionMessage(e)}")
    FALSE
  })
}


precompute_houppiers <- function(project_id) {
  # Chaque sortie laisse sa trace dans les metadonnees (`houppiers`) : le
  # 2026-08-25, un Couchey recalcule n'avait ecrit aucun houppier et rien ne
  # disait pourquoi - cinq chemins rendaient le meme `0` en silence.
  fin <- function(statut, n = 0L, detail = NULL) {
    .persist_houppiers_statut(project_id, statut, n, detail)
    invisible(as.integer(n))
  }
  if (!requireNamespace("nemeton", quietly = TRUE) ||
      !exists("segment_houppiers", envir = asNamespace("nemeton"),
              inherits = FALSE)) {
    return(fin("coeur_ancien"))
  }
  out_path <- .houppiers_cache_path(project_id)
  if (is.null(out_path)) return(fin("projet_absent"))
  res_chm <- .project_chm_detail(project_id)
  if (!is.null(res_chm$erreur)) {
    return(fin("erreur_chm",
               detail = paste0(class(res_chm$erreur)[1], " : ",
                               conditionMessage(res_chm$erreur))))
  }
  chm <- res_chm$chm
  predite <- if (is.null(chm)) {
    isTRUE(load_project_metadata(project_id)$chm_source %in%
             c("spot", "theia_formspot"))
  } else !.chm_mesure(chm)
  # Le LiDAR existe (l'IGN a date son vol) mais n'est pas dans le projet.
  if (predite) {
    existe <- is.null(chm) &&
      !is.null(load_project_metadata(project_id)$lidar_date_vol)
    return(fin(if (existe) "lidar_a_relancer" else "chm_predit"))
  }
  if (is.null(chm)) {
    cli::cli_alert_info(
      "Houppiers : aucun mod\u00e8le de hauteur exploitable dans le cache du \
       projet (pas de LiDAR HD, et le mod\u00e8le Open-Canopy ne porte aucune \
       v\u00e9g\u00e9tation).")
    return(fin("sans_chm"))
  }

  projet <- load_project(project_id)
  aoi <- if (is.null(projet)) NULL else .marculus_aoi(projet)

  hp <- .marculus_segment_houppiers(chm, aoi)

  # Persister le verdict AVANT de sortir : un CHM suspect qui ne rend aucun
  # houppier est precisement le cas ou l'utilisateur doit etre prevenu, et
  # c'est aussi celui ou l'on sortait le plus tot.
  .persist_chm_verdict(project_id, hp)

  if (inherits(hp, "houppiers_erreur")) {
    return(fin("echec_segmentation", detail = attr(hp, "message")))
  }
  if (inherits(hp, "chm_suspect_vide")) return(fin("chm_suspect"))
  if (is.null(hp)) return(fin("vide"))

  ecrit <- tryCatch({
    dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
    unlink(c(out_path, .houppiers_fichier_source(out_path)))
    sf::st_write(hp, out_path, layer = "houppier", quiet = TRUE,
                 driver = "GPKG")
    TRUE
  }, error = function(e) conditionMessage(e))
  if (!isTRUE(ecrit)) return(fin("echec_ecriture", detail = ecrit))
  # Sans sa source, le fichier est ignore a la lecture.
  .houppiers_noter_source(project_id, attr(chm, "nemeton_chm_layer"))

  cli::cli_alert_success("Houppiers : {nrow(hp)} segment\u00e9s et mis en cache.")
  fin("ok", nrow(hp))
}


#' Record why the crown layer was, or was not, produced
#'
#' @description
#' Writes `metadata$houppiers` = `statut`, `nombre`, `date` and, on failure,
#' `detail` (the error message). The status is one of `"ok"`, `"coeur_ancien"`,
#' `"projet_absent"`, `"sans_chm"`, `"erreur_chm"`, `"vide"`, `"chm_suspect"`,
#' `"echec_segmentation"`, `"echec_ecriture"`; each calls for a different action,
#' and the Marculus export names it when it ships a bundle without crowns.
#' Never fails: a project that cannot be found simply keeps no trace.
#'
#' @param project_id Character.
#' @param statut Character status.
#' @param n Integer. Crowns written.
#' @param detail Character or `NULL`.
#' @return `TRUE` when written, invisibly.
#' @noRd
.persist_houppiers_statut <- function(project_id, statut, n = 0L,
                                      detail = NULL) {
  trace <- list(statut = statut, nombre = as.integer(n),
                date = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"))
  if (!is.null(detail)) trace$detail <- as.character(detail)[1]
  if (!identical(statut, "ok")) {
    cli::cli_warn("Houppiers non produits ({statut}){if (!is.null(detail)) paste0(' : ', detail) else ''}.")
  }
  invisible(tryCatch({
    update_project_metadata(project_id, list(houppiers = trace))
    TRUE
  }, error = function(e) FALSE))
}

#' Crown layer of a project, when the core knows how to segment it
#'
#' @description
#' Pre-fills the **height** of a marked stem: on the phone, a point-in-polygon
#' on the GNSS position reads `h_max` and proposes it, modifiable. Without this
#' layer the GeoPackage stays valid - Marculus simply does not estimate.
#'
#' Computed **once per project**, not once per context. The core measured
#' 2 046 crowns in 11 s over 36.4 ha with a ~670 MB peak, so the whole extent is
#' cheaper than thirteen clipped runs, and every context then takes the crowns
#' its parcels cover.
#'
#' No `run_memory_capped()`: ~670 MB is 4 % of the ceiling. The capped child
#' costs an AOI to serialise and a progress channel to thread, and the memory
#' budget does not buy that here - unlike FORDEAD or reGeneration.
#'
#' The export READS this cache, it never segments. A bundle must stay a matter
#' of seconds; the crowns are produced by [precompute_houppiers()] during the
#' indicator computation. A project computed before that existed simply has no
#' crown layer - the GeoPackage remains valid, the phone just does not pre-fill
#' heights.
#'
#' @param project_id Character. Project identifier.
#' @return An `sf` of polygons carrying `h_max`, or `NULL`.
#' @noRd
.marculus_houppiers <- function(project_id) {
  p <- .houppiers_cache_path(project_id)
  if (is.null(p) || !file.exists(p) || 
      !.houppiers_source_sure(p, load_project_metadata(project_id))) return(NULL)
  out <- tryCatch(sf::st_read(p, layer = "houppier", quiet = TRUE),
                  error = function(e) NULL)
  if (!inherits(out, "sf") || nrow(out) == 0L) return(NULL)
  if (!("h_max" %in% names(out))) return(NULL)
  out[, "h_max", drop = FALSE]
}

#' Outline of everything a project covers
#'
#' Union of the tenements, or of the parcels when no tenement exists yet.
#' Buffered by 10 m so a crown standing on the boundary is still segmented -
#' the marker walking the edge sees those trees too.
#'
#' Projected to Lambert-93 and repaired BEFORE the union. In WGS84 the union
#' goes through s2, which rejects a self-crossing ring outright ("Loop 0 is not
#' valid: Edge 0 crosses edge 3"); on "Reconfort" one tenement had such a
#' ring, the union failed, and the AOI silently came back `NULL`.
#'
#' @param project The loaded project.
#' @return An `sf` of one polygon, or `NULL`.
#' @noRd
.marculus_aoi <- function(project) {
  src <- if (inherits(project$tenements, "sf") && nrow(project$tenements) > 0L) {
    project$tenements
  } else if (inherits(project$parcels, "sf") && nrow(project$parcels) > 0L) {
    project$parcels
  } else NULL
  if (is.null(src)) return(NULL)
  tryCatch({
    g <- sf::st_make_valid(sf::st_transform(sf::st_geometry(src), 2154))
    sf::st_sf(geometry = sf::st_buffer(sf::st_union(g), 10))
  }, error = function(e) {
    cli::cli_warn("Emprise des houppiers non calculable : {conditionMessage(e)}")
    NULL
  })
}


#' Segment crowns on a CHM, best-effort
#'
#' @description
#' Bounded by the AOI: the cached height model is a whole LiDAR HD tile, far
#' larger than the project - 1 169 ha of tiles for 637 ha of parcels on
#' "Fordead". The core keeps a boundary crown whole (`emprise = "intersecte"`),
#' so a tree straddling the edge is a tree, not a fraction of one.
#'
#' **A forced `max_cells` lived here from v0.140.0 to v0.141.0**, along with
#' `aoi = NULL`, because that was the only path measured as working: lidR
#' refused a raster left on disk, and shrinking the cell budget forced an
#' aggregation, which `terra` returns in memory. It cost resolution (0.50 m
#' worked at 2 m) and it cost the AOI. `nemeton 0.189.0` materialises the raster
#' itself, so both are given back - the call is a normal one again.
#'
#' @param chm A `SpatRaster`.
#' @param aoi The project outline, or `NULL`.
#' @return An `sf` of crowns carrying `h_max`, in WGS84; `NULL` when the
#'   segmentation is empty; a `houppiers_erreur` object (with a `message`
#'   attribute) when it throws; a `chm_suspect_vide` one when it is empty on a
#'   suspect height model.
#' @noRd
.marculus_segment_houppiers <- function(chm, aoi = NULL) {
  # Appel BORNE, dans le processus. De v0.144.1 a v0.144.1.9001, l'app
  # segmentait sans emprise dans un processus `callr` neuf, puis filtrait
  # elle-meme : lidR (`dalponte2016()`) convertissait le CHM en
  # `raster::raster()` des qu'un plan `future` a 2 workers ou plus etait
  # actif - celui de l'app -, et son CRS PROJ4 ne valait plus EPSG:2154 pour
  # `sf`. `nemeton 0.199.2` passe une copie `stars` a lidR : l'appel borne
  # marche sous le plan de l'app (79 526 houppiers sur " Reconfort ", le coeur
  # gardant ENTIERS ceux qui touchent l'emprise, `emprise = "intersecte"`).
  out <- tryCatch(
    nemeton::segment_houppiers(chm, aoi = aoi),
    error = function(e) {
      cli::cli_warn("Segmentation des houppiers : {conditionMessage(e)}")
      # Une erreur n'est pas un resultat vide : elle ne demande pas la meme
      # action, et `precompute_houppiers()` la consigne comme telle.
      structure(list(), class = "houppiers_erreur",
                message = conditionMessage(e))
    })
  if (inherits(out, "houppiers_erreur")) return(out)
  # `attr(out, "chm_suspect")` est pose par le coeur (>= 0.191.1) : " ce modele
  # de hauteur est vraisemblablement une prediction ratee qui se fait passer
  # pour une coupe rase ". Le sous-ensemble `out[, "h_max"]` ci-dessous DETRUIT
  # les attributs, et le verdict se perdait la - alors que c'est justement le
  # cas VIDE qui a le plus besoin de le porter. On le capture avant, on le
  # remet apres.
  verdict <- list(
    suspect  = isTRUE(attr(out, "chm_suspect")),
    chm_max  = attr(out, "chm_max"),
    frac_low = attr(out, "chm_frac_low")
  )
  if (!inherits(out, "sf") || nrow(out) == 0L) {
    # Zero houppier ET CHM suspect : c'est la combinaison qui doit remonter,
    # pas disparaitre dans un `NULL` muet.
    return(if (verdict$suspect) structure(list(), class = "chm_suspect_vide",
                                          verdict = verdict) else NULL)
  }
  if (!("h_max" %in% names(out))) return(NULL)
  res <- .marculus_to_4326(out[, "h_max", drop = FALSE])
  attr(res, "chm_verdict") <- verdict
  res
}


#' Does this height model actually hold a canopy?
#'
#' @description
#' A model whose tallest pixel stands below `hmin` describes no tree, and
#' `segment_houppiers()` will rightly return nothing from it - after spending
#' minutes finding that out. The project "Fordead" is the case that forced this
#' check: its four Open-Canopy rasters are **flat**, every value between 0 and
#' 0.20 m, while the LiDAR HD height model sitting in the same cache has a
#' median of 20.7 m. Segmentation ran 142 s and returned 0 crowns, silently,
#' at the end of every indicator computation.
#'
#' Sampled rather than read whole: the rasters here run to hundreds of millions
#' of cells, and the question - "is there anything tall in there at all" - does
#' not need every one of them. A false negative costs what we already had (no
#' crowns); a false positive costs the two minutes this check exists to save.
#'
#' Depuis v0.143.7 ce predicat est passe au coeur comme argument `validate`
#' de `resolve_project_chm()` (`nemeton` >= 0.193.0). Deux consequences :
#'
#' * **Son verdict fait foi.** Le `TRUE` rendu dans le doute ne veut plus dire
#'   " on laisse le coeur trancher " - le coeur ne tranche plus apres nous, il
#'   ACCEPTE le candidat. Le choix reste le bon (dans le doute on garde : un
#'   faux positif coute deux minutes, un faux negatif coute la source), mais
#'   il n'est plus delegue.
#' * **Il ne doit jamais lever.** Une erreur ici remonterait au coeur et
#'   arreterait la resolution sur ce candidat au lieu de passer au suivant -
#'   exactement ce que `validate` sert a eviter. D'ou le `tryCatch` global :
#'   `spatSample()` peut echouer, mais aussi rendre un data.frame sans colonne,
#'   sur lequel `v[[1]]` levait.
#'
#' @param r A `SpatRaster`.
#' @param hmin Numeric. Minimum tree height, matching `segment_houppiers()`.
#' @return `TRUE` when at least one sampled cell reaches `hmin`. Never errors.
#' @noRd
.chm_exploitable <- function(r, hmin = 5) {
  if (!inherits(r, "SpatRaster")) return(FALSE)
  tryCatch({
    v <- terra::spatSample(r, 1e5, method = "regular", na.rm = TRUE,
                           warn = FALSE)
    if (is.null(v) || NCOL(v) < 1L) {
      TRUE
    } else {
      vals <- suppressWarnings(as.numeric(v[[1]]))
      vals <- vals[is.finite(vals)]
      length(vals) > 0L && max(vals) >= hmin
    }
  }, error = function(e) TRUE)
}


#' Height model of a project, best source first
#'
#' @description
#' Delegates to `nemeton::resolve_project_chm()`, the canonical resolver - the
#' same one the sampling plan uses. It probes the project cache and **prefers
#' LiDAR HD over Open-Canopy**, which is both the better source and the higher
#' NDP.
#'
#' This function used to look **only** inside `cache/layers/opencanopy/`, taking
#' the first file that existed. On a project holding both, it therefore picked
#' the weaker of the two - and on "Fordead", where the Open-Canopy rasters came
#' out flat, it picked one with no canopy in it at all while twenty LiDAR HD
#' tiles sat unused next door.
#'
#' Sert Marculus (segmentation des houppiers) ET le plan d'echantillonnage :
#' les deux ont besoin du meilleur modele de hauteur disponible. D'ou le nom
#' neutre : ce n'est pas un helper Marculus.
#'
#' **Il ne reste ici aucun chemin en dur** (v0.143.7). Le coeur connait
#' `cache/layers/opencanopy/` depuis `nemeton` v0.192.2, et depuis v0.193.0 il
#' prend le garde de contenu en argument : `validate` recoit le `SpatRaster`
#' tel qu'il serait rendu - le VRT mosaique pour un repertoire de dalles, une
#' seule fois par candidat - et un candidat refuse est **saute**, la recherche
#' continuant a la source suivante.
#'
#' Le repli inter-sources y gagne : il balaie les six candidats CHM du coeur
#' dans leur ordre (LiDAR HD d'abord, ADR-007) au lieu des trois noms de
#' fichiers ecrits a la main qu'il sondait - dont un, `chm.tif`, n'existe pas
#' dans ce repertoire : le temoin s'appelle `chm_1_5m.tif`. La liste etait donc
#' fausse d'un tiers.
#'
#' @param project_id Character. Project identifier.
#' @return A `SpatRaster` - `segment_houppiers()` takes one directly - or
#'   `NULL` when no usable model exists.
#' @noRd
.project_chm <- function(project_id) {
  res <- .project_chm_detail(project_id)
  if (!is.null(res$erreur)) {
    # Une erreur du coeur n'est pas « pas de LiDAR HD » : on dit la vraie cause.
    cli::cli_warn(c(
      "Houppiers : la recherche du mod\u00e8le de hauteur a \u00e9chou\u00e9.",
      x = "{conditionMessage(res$erreur)}",
      i = "Classe : {.cls {class(res$erreur)[1]}}."))
    return(NULL)
  }
  if (inherits(res$chm, "SpatRaster")) return(res$chm)
  if (is.null(res$chemin)) return(NULL)

  cli::cli_alert_info(
    "Houppiers : aucun mod\u00e8le de hauteur exploitable dans le cache du \
     projet (pas de LiDAR HD, et le mod\u00e8le Open-Canopy ne porte aucune \
     v\u00e9g\u00e9tation).")
  NULL
}

# Distingue « rien trouve » (NULL du coeur) de « erreur » (condition levee).
# Rend list(chemin, chm, erreur) : `erreur` est la condition, sinon NULL.
.project_chm_detail <- function(project_id) {
  path <- get_project_path(project_id)
  if (is.null(path)) return(list(chemin = NULL, chm = NULL, erreur = NULL))
  err <- NULL
  # Les cartes tirees de l'ortho (`opencanopy/`) sont refusees ; la carte
  # SPOT, inconnue du coeur, vient apres tout ce qu'il trouve.
  r <- tryCatch(
    nemeton::resolve_project_chm(
      path, validate = function(x) !.chm_est_ortho(x) && .chm_exploitable(x),
      verbose = FALSE,
      # Ortho ecartee : lire la hauteur ne lance pas lasR sans demande.
      try_compute_from_laz = !dir.exists(
        file.path(path, "cache", "layers", "opencanopy"))),
    error = function(e) { err <<- e; NULL })
  if (!inherits(r, "SpatRaster")) r <- NULL
  if (is.null(r) && is.null(err)) r <- .chm_spot_du_projet(path)
  list(chemin = path, chm = r, erreur = err)
}

#' Reproject to WGS84, re-stamping a CRS that carries no authority block
#'
#' @description
#' The CHM of Couchey is named "EPSG:2154" without an authority block:
#' `sf::st_crs(x)$epsg` reads `NA` on anything derived from it. Written as-is,
#' the layer would leave with a CRS the phone cannot resolve - and Marculus
#' reprojects everything to WGS84 on read, so it would have nothing to reproject
#' *from*. The core warned about this: the defect is in the files, not in the
#' function that reads them.
#'
#' Lambert-93 is assumed only when the CRS is projected and metric, which is
#' what every French height model in this cache is.
#'
#' @param x An `sf`.
#' @return The same `sf` in EPSG:4326.
#' @noRd
.marculus_to_4326 <- function(x) {
  crs <- sf::st_crs(x)
  if (is.na(crs$epsg) && !is.na(crs$input) && grepl("2154", crs$input)) {
    sf::st_crs(x) <- 2154
  }
  if (is.na(sf::st_crs(x)$epsg) && is.na(sf::st_crs(x)$input)) return(x)
  tryCatch(sf::st_transform(x, 4326), error = function(e) x)
}


# ---- Ecriture ---------------------------------------------------------

#' Write the GeoPackage of one context
#'
#' @description
#' Vector only - no tile table. Marculus would take the first one as its
#' offline basemap, and the project's orthophotos weigh gigabytes: a basemap
#' that does not fit on the phone is not a basemap.
#'
#' @param project The loaded project.
#' @param action One action of the plan.
#' @param file Destination path.
#' @param desserte Optional `sf` of lines, shared across contexts of the same
#'   project (it is read once, not once per action).
#' @param houppiers Optional `sf` of crowns for the whole project; each context
#'   keeps those its parcels cover.
#' @param houppiers_filtres Logical. `TRUE` when `houppiers` already holds
#'   this context's crowns only - [marculus_export_bundle()] filters every
#'   context in one pass and must not pay the per-context test again.
#' @param ortho Optional path to a cached basemap GeoPackage (one tile table,
#'   see `R/service_marculus_ortho.R`). It becomes the BASE of the context's
#'   GeoPackage, the vector layers being added next to its tiles: Marculus
#'   then offers "Ortho" after OSM and Satellite.
#' @return Invisibly `TRUE` when the parcel layer was written.
#' @noRd
marculus_write_action_gpkg <- function(project, action, file, desserte = NULL,
                                       houppiers = NULL,
                                       houppiers_filtres = FALSE,
                                       ortho = NULL) {
  par <- .marculus_parcelles(project, action$ug_id)
  if (is.null(par)) return(invisible(FALSE))

  if (file.exists(file)) unlink(file)
  # Le fond ortho en cache sert de BASE : copier un fichier de tuiles deja
  # construit coute ~0,1 s, le reconstruire ~40 s par chantier.
  if (is.character(ortho) && length(ortho) == 1L && file.exists(ortho)) {
    file.copy(ortho, file)
  }
  sf::st_write(par, file, layer = MARCULUS_LAYER_PARCELLES, quiet = TRUE,
               driver = "GPKG", config_options = MARCULUS_GPKG_CONFIG)

  if (inherits(desserte, "sf") && nrow(desserte) > 0L) {
    tryCatch(
      sf::st_write(desserte, file, layer = MARCULUS_LAYER_DESSERTE,
                   append = FALSE, quiet = TRUE,
                   config_options = MARCULUS_GPKG_CONFIG),
      error = function(e) {
        cli::cli_warn("Couche desserte non ecrite : {conditionMessage(e)}")
      }
    )
  }

  # Les houppiers du CHANTIER seulement : la couche du projet entier pese pour
  # rien dans les douze autres GeoPackages, et le telephone n'a que faire des
  # arbres d'une parcelle qu'il n'ouvrira pas.
  hp <- if (isTRUE(houppiers_filtres)) houppiers
        else .marculus_clip_houppiers(houppiers, par)
  if (inherits(hp, "sf") && nrow(hp) > 0L) {
    tryCatch(
      sf::st_write(hp, file, layer = MARCULUS_LAYER_HOUPPIER,
                   append = FALSE, quiet = TRUE,
                   config_options = MARCULUS_GPKG_CONFIG),
      error = function(e) {
        cli::cli_warn("Couche houppier non ecrite : {conditionMessage(e)}")
      }
    )
  }
  invisible(TRUE)
}

#' Keep the crowns a context's parcels cover
#'
#' Intersection, not clipping: a crown straddling the boundary keeps its whole
#' outline. Cutting it would move its centroid and shrink the polygon a stem
#' must fall into - the estimate would then miss the very trees at the edge.
#'
#' @param houppiers An `sf` of crowns, or `NULL`.
#' @param parcelles An `sf` of the context's parcels.
#' @return An `sf`, or `NULL`.
#' @noRd
.marculus_clip_houppiers <- function(houppiers, parcelles) {
  .marculus_houppiers_par_zone(houppiers, list(parcelles))[[1L]]
}

#' Split a project's crowns between several zones, in one pass
#'
#' @description
#' The Marculus bundle used to test the 80 982 crowns of "Reconfort" against
#' each of its 20 contexts in turn, in WGS84 - that is, through s2, which
#' rebuilt a spherical geometry for every crown on every call: 81 s of a
#' 122 s export, 96 % of the profile. Here the crowns are projected to
#' Lambert-93 ONCE and tested against every zone in a single planar GEOS
#' `st_intersects()`, the index built on the handful of zones rather than on
#' the crowns: 2.3 s for the whole bundle, the same crowns in every context.
#'
#' Intersection, not clipping - see [.marculus_clip_houppiers()].
#'
#' @param houppiers An `sf` of crowns (any CRS), or `NULL`.
#' @param zones A list of `sf` (one per zone: the parcels of a context).
#' @return A list parallel to `zones`: an `sf` of crowns in `houppiers`' own
#'   CRS, or `NULL` when none (or when the zone is empty or unusable).
#' @noRd
.marculus_houppiers_par_zone <- function(houppiers, zones) {
  vide <- rep(list(NULL), length(zones))
  if (!inherits(houppiers, "sf") || nrow(houppiers) == 0L) return(vide)
  ok <- vapply(zones, function(z) inherits(z, "sf") && nrow(z) > 0L, logical(1))
  if (!any(ok)) return(vide)
  hits <- tryCatch({
    g <- sf::st_transform(sf::st_geometry(houppiers), 2154)
    u <- do.call(c, lapply(zones[ok], function(z) sf::st_union(
      sf::st_make_valid(sf::st_transform(sf::st_geometry(z), 2154)))))
    sf::st_intersects(u, g)
  }, error = function(e) {
    cli::cli_warn("Houppiers non r\u00e9partis par chantier : {conditionMessage(e)}")
    NULL
  })
  if (is.null(hits)) return(vide)
  out <- vide
  out[ok] <- lapply(hits, function(ix) {
    if (length(ix) == 0L) NULL else houppiers[sort(ix), , drop = FALSE]
  })
  out
}

#' Calendar year of an action's target
#'
#' `annee_cible` is an offset from the current year (the action table shows
#' `current year + annee_cible`, `PLAN_BASE_YEAR()` in `mod_action_plan.R`).
#' A value that already looks like a calendar year (>= 1000) is kept as is, so
#' a plan written by another tool with real years is not pushed centuries out.
#'
#' @param annee_cible The action's `annee_cible`.
#' @param base Integer. Reference year, the current one by default.
#' @return Integer calendar year, or `NA`.
#' @noRd
.marculus_annee_civile <- function(annee_cible,
                                   base = as.integer(format(Sys.Date(), "%Y"))) {
  a <- suppressWarnings(as.integer(annee_cible %||% NA))
  if (length(a) != 1L || is.na(a)) return(NA_integer_)
  if (a >= 1000L) a else base + a
}

#' Suffixes telling apart contexts that would share a name
#'
#' Two actions of the same type on the same UGF (two thinnings on parcel 1114,
#' say) produced the same context name, hence the same GeoPackage file name:
#' in the bundle the second file overwrote the first, and the phone listed two
#' indistinguishable contexts. Measured on "Reconfort": 20 contexts, 17 file
#' names. Duplicates now take their calendar year, `(2039)`, then a rank,
#' `(2039 #2)`, when the year does not separate them either. A context with
#' a unique name keeps it unchanged.
#'
#' @param noms Character. The provisional context names, in plan order.
#' @param annees Integer. Calendar year of each action (`NA` allowed).
#' @return Character, parallel to `noms`: `""` or the suffix to append.
#' @noRd
.marculus_suffixes_doublons <- function(noms, annees) {
  out <- rep("", length(noms))
  dup <- duplicated(noms) | duplicated(noms, fromLast = TRUE)
  if (!any(dup)) return(out)
  a <- ifelse(is.na(annees), "", as.character(annees))
  cle <- paste(noms, a, sep = "\r")
  rang <- stats::ave(seq_along(cle), cle, FUN = seq_along)
  multi <- duplicated(cle) | duplicated(cle, fromLast = TRUE)
  out[dup] <- ifelse(multi[dup],
                     sprintf("(%s#%d)", ifelse(nzchar(a[dup]), paste0(a[dup], " "), ""),
                             rang[dup]),
                     sprintf("(%s)", a[dup]))
  out
}

#' Actions of a plan that become marking contexts
#'
#' @param plan The action plan.
#' @return A list of actions, possibly empty.
#' @noRd
marculus_eligible_actions <- function(plan) {
  actions <- plan$actions %||% list()
  Filter(function(a) {
    (a$type %||% "") %in% MARCULUS_CONTEXT_ACTION_TYPES
  }, actions)
}

#' Rows of the Marculus export dialog
#'
#' @param plan The action plan.
#' @param project The project (for the UGF labels), may be `NULL`.
#' @return A data frame: `id`, `ug`, `type`, `annee` (calendar year, `NA`
#'   when unreadable), `statut`; one row per eligible action, in plan order.
#' @noRd
marculus_choix_lignes <- function(plan, project = NULL) {
  actions <- marculus_eligible_actions(plan %||% list())
  base <- action_plan_annee_base(plan)
  chr <- function(f) vapply(actions, f, character(1))
  data.frame(
    id = chr(function(a) as.character(a$id %||% "")),
    ug = chr(function(a) .marculus_ug_label(project, a$ug_id)),
    type = chr(function(a) as.character(a$type %||% "")),
    annee = vapply(actions, function(a)
      .marculus_annee_civile(a$annee_cible, base = base), integer(1)),
    statut = chr(function(a) as.character(a$statut %||% "")),
    stringsAsFactors = FALSE)
}

#' Statuses of an action that is over (nothing left to do on the ground)
#' @noRd
MARCULUS_STATUTS_TERMINES <- c("realisee", "abandonnee")

#' Actions ticked by default in the Marculus export dialog
#'
#' @description
#' The marker only takes to the field what is still to do: the eligible
#' actions of the current year and of the following years, whose status is not
#' over (`realisee`, `abandonnee`). An action whose year cannot be read is
#' kept (ticked): losing it silently would cost more than showing it.
#'
#' @param plan The action plan.
#' @param aujourd_hui Date. "Today", injectable for the tests.
#' @return Character vector of the ids of the actions to tick.
#' @noRd
marculus_selection_defaut <- function(plan, aujourd_hui = Sys.Date()) {
  actions <- marculus_eligible_actions(plan %||% list())
  if (length(actions) == 0L) return(character(0))
  annee_courante <- as.integer(format(as.Date(aujourd_hui), "%Y"))
  base <- action_plan_annee_base(plan)
  garde <- vapply(actions, function(a) {
    if ((a$statut %||% "") %in% MARCULUS_STATUTS_TERMINES) return(FALSE)
    annee <- .marculus_annee_civile(a$annee_cible, base = base)
    is.na(annee) || annee >= annee_courante
  }, logical(1))
  vapply(actions[garde], function(a) as.character(a$id %||% ""), character(1))
}

#' Build the whole Marculus bundle of a project
#'
#' @description
#' One GeoPackage per eligible action plus one `.marsync` carrying every
#' context, zipped together. The stem-designating actions each become a work
#' site; the rest of the plan is not shipped.
#'
#' @param project_id Character. Project identifier.
#' @param file Destination `.zip` handed to the browser.
#' @param essences Character vector of species for the marking sheets. `NULL`
#'   (the default) reads them from the project's group profile.
#' @return Invisibly a list: `n_contexts`, `n_gpkg`, `n_essences`,
#'   `has_desserte`, `n_houppiers`, `houppiers_statut` (from
#'   `metadata$houppiers`), `n_date_annee` (contexts dated by their target
#'   year only), `n_ortho`, `tarifs_statut` (`"ok"`, `"non_calcule"`,
#'   `"echec"`), `tarifs_erreur`, `tarifs_comptes`
#'   ([.marculus_tarifs_comptes()]).
#' @noRd
marculus_export_bundle <- function(project_id, file, essences = NULL) {
  marculus_export_bundle_choix(project_id, file, essences = essences,
                               ids_actions = NULL)
}

#' Keep the actions whose id is in a selection
#'
#' @param actions List of actions.
#' @param ids Character vector of ids, or `NULL` for no filtering.
#' @return The kept actions, in plan order.
#' @noRd
marculus_filtrer_actions <- function(actions, ids) {
  if (is.null(ids)) return(actions)
  Filter(function(a) as.character(a$id %||% "") %in% as.character(ids), actions)
}

#' Build the Marculus bundle of the chosen actions only
#'
#' @description
#' Same bundle as [marculus_export_bundle()], restricted to the actions the
#' user ticked in the export dialog. Kept apart so that the signature of
#' `marculus_export_bundle()`, pinned by the nemetonmcp contract, does not move.
#'
#' @param project_id,file,essences As [marculus_export_bundle()].
#' @param ids_actions Character vector of action ids to export. `NULL` keeps
#'   every eligible action; `character(0)` exports nothing.
#' @return As [marculus_export_bundle()].
#' @noRd
marculus_export_bundle_choix <- function(project_id, file, essences = NULL,
                                         ids_actions = NULL) {
  project <- load_project(project_id)
  plan    <- load_action_plan(project_id)
  vide    <- list(n_contexts = 0L, n_gpkg = 0L, has_desserte = FALSE)
  if (is.null(project) || is.null(plan)) return(invisible(vide))

  # La feuille de martelage part pre-remplie des essences du PROFIL DE GROUPE
  # du projet - ONF, CRPF, OFB ou generique ne martelent pas les memes. Un
  # appelant qui passe sa propre liste garde la main ; `character(0)` reste
  # possible et donne une feuille vide, que l'operateur remplit.
  if (is.null(essences)) {
    essences <- get_groupes_essences(project$metadata$groupes_profile)
  }

  actions <- marculus_eligible_actions(plan)
  actions <- marculus_filtrer_actions(actions, ids_actions)
  if (length(actions) == 0L) return(invisible(vide))
  annee_base <- action_plan_annee_base(plan)

  # Lues UNE fois : desserte et houppiers sont ceux du PROJET, pas de l'action.
  # Les houppiers sont LUS d'un cache produit au calcul des indicateurs - les
  # segmenter ici gelerait la session le temps du telechargement.
  desserte  <- .marculus_desserte(project_id)
  houppiers <- .marculus_houppiers(project_id)
  # Numeros de tarif Schaeffer (spec 062) : LUS du cache que la preparation
  # en tache de fond a ecrit, jamais calcules ici (telechargement IFN).
  tarifs <- tryCatch(marculus_tarifs_pour_export(project, essences),
                     error = function(e) list(tarifs = NULL, statut = "echec",
                                              erreur = conditionMessage(e)))

  tmp <- file.path(tempdir(), paste0("marculus_", project_id))
  unlink(tmp, recursive = TRUE)
  dir.create(tmp, recursive = TRUE, showWarnings = FALSE)
  # Nettoye quoi qu'il arrive : un echec en cours d'export laissait le dossier.
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  # Houppiers de chaque chantier, calcules en UNE passe pour tout le lot
  # (cf. `.marculus_houppiers_par_zone()` : 81 s -> 2,3 s sur " Reconfort ").
  hp_par_action <- .marculus_houppiers_par_zone(
    houppiers,
    lapply(actions, function(a) .marculus_parcelles(project, a$ug_id)))

  # Fonds ortho DEJA en cache, par UGF. L'export ne les construit jamais : la
  # preparation (~40 s par chantier) tourne en tache de fond avant lui
  # (`marculus_ortho_preparer()`, lancee par le module). Un fond absent laisse
  # le GeoPackage sans table de tuiles - Marculus garde OSM et Satellite.
  orthos <- marculus_ortho_travaux(project, actions)
  ortho_par_ug <- stats::setNames(
    lapply(orthos, function(t) .marculus_ortho_reparer(t$chemin)),
    vapply(orthos, function(t) t$ug_id, character(1)))

  # Deux actions du meme type sur la meme UGF portaient le meme nom, donc le
  # meme fichier : le second GeoPackage ecrasait le premier.
  suffixes <- .marculus_suffixes_doublons(
    vapply(actions, function(a) marculus_context_from_action(
      a, project, essences = essences, annee_base = annee_base)$nom, character(1)),
    vapply(actions, function(a) .marculus_annee_civile(a$annee_cible, base = annee_base),
           integer(1)))

  contexts <- list()
  n_gpkg <- 0L
  for (i in seq_along(actions)) {
    a <- actions[[i]]
    # Le nom du fichier se decide AVANT le contexte, puisque le contexte le
    # porte. Lisible - un operateur qui rattache a la main lit le nom du
    # chantier - et sans accent ni espace, pour traverser un ZIP et un systeme
    # de fichiers Android sans surprise.
    provisoire <- marculus_context_from_action(a, project, essences = essences,
                                               suffixe = suffixes[i],
                                               annee_base = annee_base)
    nom_gpkg <- paste0(gsub("[^A-Za-z0-9_-]+", "_", provisoire$nom), ".gpkg")

    ctx <- marculus_context_from_action(a, project, essences = essences,
                                        gpkg_nom = nom_gpkg,
                                        suffixe = suffixes[i],
                                        annee_base = annee_base,
                                        tarifs = tarifs$tarifs)
    contexts[[length(contexts) + 1L]] <- ctx
    ok <- marculus_write_action_gpkg(project, a, file.path(tmp, nom_gpkg),
                                     desserte = desserte,
                                     houppiers = hp_par_action[[i]],
                                     houppiers_filtres = TRUE,
                                     ortho = ortho_par_ug[[a$ug_id %||% ""]])
    if (isTRUE(ok)) n_gpkg <- n_gpkg + 1L
  }

  writeLines(marculus_sync_json(contexts),
             file.path(tmp, paste0(.marculus_nom_fichier(project$metadata$name,
                                                         project_id), ".marsync")))

  # `-6` (niveau par defaut de zip) et non `-9` : 1,7 s au lieu de 6,5 s sur
  # " Reconfort ", pour une archive plus lourde de 0,7 % seulement.
  utils::zip(zipfile = file, files = list.files(tmp, full.names = TRUE),
             flags = "-j6Xq")

  invisible(list(n_contexts = length(contexts), n_gpkg = n_gpkg,
                 n_essences = length(essences),
                 has_desserte = !is.null(desserte),
                 n_houppiers = if (is.null(houppiers)) 0L else nrow(houppiers),
                 lidar_date_vol = .houppiers_date_vol(project_id, project$metadata),
                 houppiers_statut = project$metadata$houppiers$statut %||%
                   NA_character_,
                 n_date_annee = sum(vapply(actions, .marculus_date_depuis_annee,
                                           logical(1), base = annee_base)),
                 n_ortho = sum(!vapply(ortho_par_ug, is.null, logical(1))),
                 tarifs_statut = tarifs$statut,
                 tarifs_erreur = tarifs$erreur %||% NA_character_,
                 tarifs_comptes = if (!is.null(tarifs$tarifs))
                   .marculus_tarifs_comptes(tarifs$tarifs, essences)))
}


#' File-system-safe name for the `.marsync` file
#'
#' The project name is free text: a `/` made the export fail (shown as
#' "no work site"). Transliterated, reduced to `[A-Za-z0-9_-]`, falling back to
#' the project id when nothing is left.
#'
#' @param nom Project name (may be `NULL`).
#' @param repli Fallback (project id).
#' @return A single character string.
#' @noRd
.marculus_nom_fichier <- function(nom, repli) {
  x <- if (is.null(nom) || !length(nom)) "" else as.character(nom[[1]])
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
  if (is.na(x)) x <- ""
  x <- gsub("^_+|_+$", "", gsub("[^A-Za-z0-9_-]+", "_", x))
  if (nzchar(x)) x else as.character(repli)
}


#' Is the exported marking date only the target year's 1 January?
#'
#' @description
#' True when the action carries no date back from the field
#' (`date_martelage`) but has a target year: its context then leaves with
#' 1 January of that year, a programme year rather than a site date.
#'
#' @param action One action of the plan.
#' @return Logical scalar.
#' @noRd
.marculus_date_depuis_annee <- function(action, base = .annee_courante()) {
  dm <- suppressWarnings(as.Date(action$date_martelage %||% NA_character_))
  saisie <- length(dm) == 1L && !is.na(dm)
  !saisie && !is.na(.marculus_annee_civile(action$annee_cible, base = base))
}


#' End-of-export message of a Marculus bundle
#'
#' @description
#' The bundle summary, followed by what it does NOT carry and why: no crown
#' layer (with the reason recorded at computation time, see
#' [.persist_houppiers_statut()]), no road layer (the Desserte tab never ran),
#' and how many contexts carry only their target year as marking date. A
#' missing layer used to leave without a word - it was found by opening the
#' GeoPackage, not when downloading it.
#'
#' @param res List returned by [marculus_export_bundle()].
#' @param i18n Translator.
#' @return list(message = character, type = `"message"` or `"warning"`).
#' @noRd
.marculus_export_notice <- function(res, i18n) {
  parts <- sprintf(i18n$t("marculus_export_ok_fmt"), res$n_contexts,
                   res$n_gpkg, res$n_essences %||% 0L)
  manque <- FALSE
  if (identical(as.integer(res$n_houppiers %||% 0L), 0L)) {
    st <- res$houppiers_statut %||% NA_character_
    cle <- paste0("houppier_", if (is.na(st) || identical(st, "ok")) "non_calcule" else st)
    raison <- if (isTRUE(i18n$has(cle))) i18n$t(cle) else st
    parts <- c(parts, sprintf(i18n$t("marculus_export_sans_houppiers"), raison))
    manque <- TRUE
  }
  if (as.integer(res$n_houppiers %||% 0L) > 0L && !is.null(res$lidar_date_vol)) {
    parts <- c(parts, .chm_texte_houppiers(res$lidar_date_vol, i18n))
  }
  if (!isTRUE(res$has_desserte)) {
    parts <- c(parts, i18n$t("marculus_export_sans_desserte"))
    manque <- TRUE
  }
  n_annee <- as.integer(res$n_date_annee %||% 0L)
  if (n_annee > 0L) {
    parts <- c(parts, sprintf(i18n$t("marculus_export_date_annee"), n_annee))
  }
  # Numeros de tarif Schaeffer proposes (spec 062) : leur absence ne bloque
  # rien (Marculus garde sa table embarquee), mais elle se dit.
  st <- res$tarifs_statut %||% NA_character_
  if (identical(st, "ok")) {
    cpt <- res$tarifs_comptes
    if ((cpt$n %||% 0L) == 0L) {
      parts <- c(parts, sprintf(i18n$t("marculus_export_tarifs_aucun"),
                                res$n_essences %||% 0L))
    } else {
      parts <- c(parts, sprintf(i18n$t("marculus_export_tarifs_fmt"),
                                cpt$n, res$n_essences %||% 0L))
    }
  } else if (identical(st, "echec")) {
    parts <- c(parts, sprintf(i18n$t("marculus_export_tarifs_echec"),
                              res$tarifs_erreur %||% ""))
    manque <- TRUE
  } else if (identical(st, "non_calcule")) {
    parts <- c(parts, i18n$t("marculus_export_tarifs_absents"))
  }
  list(message = paste(parts, collapse = " "),
       type = if (manque) "warning" else "message")
}
