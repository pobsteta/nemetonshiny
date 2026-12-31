# Source des coupes rases pour T3 et l'ICD (mission 373 b) : nemetonsar (defaut
# depuis la mission 426) ou SUFOSAT. Une seule a la fois, jamais de bascule silencieuse de l'une a
# l'autre. La carte radar est celle de l'etape " Evenements" (`.evt_radar()`),
# calculee par le premier qui en a besoin et reprise par les suivants.

#' Clear-cut source of a project: "nemetonsar" (default) or "sufosat"
#' @noRd
project_coupes_source <- function(metadata) {
  if (identical(metadata$coupes_source, "sufosat")) "sufosat" else "nemetonsar"
}

#' @noRd
set_project_coupes_source <- function(project_id, source) {
  source <- match.arg(source, c("sufosat", "nemetonsar"))
  update_project_metadata(project_id, list(coupes_source = source),
                          project_path = get_project_path(project_id))
  invisible(source)
}

# Chemin du `dates.tif` (AAJJJ) de la carte radar du projet, calculee au besoin.
# Erreur (message sans jeton) si nemetonsar est absent ou echoue.
.coupes_nemetonsar_dates <- function(project_path, aoi) {
  ko <- .evt_paquets_manquants()
  if (!is.null(ko) && grepl("nemetonsar", ko, fixed = TRUE)) {
    stop("nemetonsar indisponible / not available: ", ko, call. = FALSE)
  }
  dir <- file.path(events_travail_dir(project_path), "radar")
  tryCatch(.coupes_avec_verrou(project_path,
                               .evt_radar(aoi, dir, forcer = FALSE)),
           error = function(e) {
             stop("Carte nemetonsar en \u00e9chec / nemetonsar map failed: ",
                  .evt_expurger(conditionMessage(e)), call. = FALSE)
           })
  f <- file.path(dir, "dates.tif")
  if (!file.exists(f)) {
    stop("Carte nemetonsar sans dates.tif / no dates.tif.", call. = FALSE)
  }
  f
}

# --- Feux (mission 426) ------------------------------------------------------
# Comme SUFOSAT, un objet brule a 75 % ou plus n'est pas une coupe. La regle
# (seuil, annee de la detection et la precedente) est celle de nemetonsar ; la
# carte radar reste brute pour " Evenements ", T3 et l'ICD lisent une copie.

.FEUX_PANNE <- "feux non retir\u00e9s"

# EFFIS dans un processus a part, tue a son delai : un service muet ne doit ni
# figer ni arreter le processus qui calcule (`setTimeLimit` le tuait).
.coupes_moteur_feux <- function(aoi) {
  callr::r(function(aoi, url) {
    if (is.null(url)) alphaearthnemeton::effis_fires(aoi)
    else alphaearthnemeton::effis_fires(aoi, url = url)
  }, args = list(aoi = aoi, url = getOption("nemetonshiny.effis_url")),
  timeout = getOption("nemetonshiny.effis_delai", 60))
}

.coupes_moteur_feux_sur <- function(aoi) {
  tryCatch(.coupes_moteur_feux(aoi), error = function(e) {
    cli::cli_alert_warning("EFFIS: {(.evt_expurger(conditionMessage(e)))}")
    NULL
  })
}

# Meme cle quelle que soit l'ecriture de l'emprise : Lambert-93, au metre.
.coupes_feux_emprise <- function(aoi) {
  tryCatch({
    g <- sf::st_transform(sf::st_geometry(aoi), 2154)
    rlang::hash(sort(vapply(g, function(x) {
      paste(round(unlist(x, use.names = FALSE)), collapse = " ")
    }, "")))
  }, error = function(e) NULL)
}

.coupes_feux_cache <- function(project_path, cle) {
  if (length(project_path) != 1L || !dir.exists(project_path)) return(NULL)
  f <- file.path(events_travail_dir(project_path), "feux.rds")
  vu <- if (file.exists(f)) tryCatch(readRDS(f), error = function(e) NULL)
  if (identical(vu$cle, cle)) vu
}

# Les derniers feux connus, dates (`connus_au`) si EFFIS est en panne depuis.
.coupes_feux_connus <- function(vu) {
  feux <- vu$feux
  if (!is.null(feux) && !is.null(vu$panne_le)) {
    attr(feux, "connus_au") <- format(vu$recu_le, "%Y-%m-%d")
  }
  feux
}

# Lecture seule, pour la session Shiny : jamais d'appel a EFFIS. NULL : inconnus.
.coupes_feux_lire <- function(project_path, aoi) {
  .coupes_feux_connus(.coupes_feux_cache(project_path,
                                         .coupes_feux_emprise(aoi)))
}

# Pour les calculs : interroge EFFIS au besoin (une heure ; dix minutes apres une
# panne). NULL : en panne et rien de connu. Zero feu n'est pas une panne.
.coupes_feux <- function(project_path, aoi, ttl_s = 3600, ttl_panne_s = 600) {
  if (is.null(aoi)) return(NULL)
  cle <- .coupes_feux_emprise(aoi)
  vu <- .coupes_feux_cache(project_path, cle)
  age <- function(t) as.numeric(difftime(Sys.time(), t, units = "secs"))
  if (!is.null(vu$panne_le)) {
    if (age(vu$panne_le) < ttl_panne_s) return(.coupes_feux_connus(vu))
  } else if (!is.null(vu$recu_le) && age(vu$recu_le) < ttl_s) {
    return(vu$feux)
  }
  feux <- .coupes_moteur_feux_sur(aoi)
  vu <- if (is.null(feux)) {
    list(cle = cle, feux = vu$feux, recu_le = vu$recu_le, panne_le = Sys.time())
  } else {
    list(cle = cle, feux = feux, recu_le = Sys.time())
  }
  if (length(project_path) == 1L && dir.exists(project_path)) {
    dir.create(events_travail_dir(project_path), recursive = TRUE,
               showWarnings = FALSE)
    saveRDS(vu, file.path(events_travail_dir(project_path), "feux.rds"))
  }
  .coupes_feux_connus(vu)
}

# Version de la regle des feux : la changer refait T3 et l'ICD.
.FEUX_REGLE <- "2"

.coupes_feux_empreinte <- function(feux) {
  if (is.null(feux)) return(.FEUX_PANNE)
  if (!nrow(feux)) return("aucun_feu")
  rlang::hash(c(.FEUX_REGLE, sort(paste(
    feux$annee, sf::st_as_text(sf::st_geometry(feux))))))
}

# Entree de cle " a jour " : les derniers feux connus, jamais l'heure ; une panne
# ne change donc rien.
.coupes_feux_cle <- function(project_path, aoi) {
  .coupes_feux_empreinte(.coupes_feux_lire(project_path, aoi))
}

# La carte radar est partagee avec " Evenements " : meme verrou, en attendant.
.coupes_avec_verrou <- function(project_path, code) {
  if (!dir.exists(project_path)) return(code)
  id <- paste0("coupes-", Sys.getpid())
  tenu <- file.path(.evt_verrou(project_path), "id")
  if (file.exists(tenu) && identical(readLines(tenu), id)) return(code)
  attente <- getOption("nemetonshiny.coupes_attente", 1800)
  debut <- Sys.time()
  while (!.evt_reserver(project_path, id = id)) {
    if (difftime(Sys.time(), debut, units = "secs") >= attente) {
      stop("Carte radar occup\u00e9e par un autre calcul, relancez plus tard / ",
           "radar map busy with another run, retry later.", call. = FALSE)
    }
    Sys.sleep(min(2, attente))
  }
  on.exit(.evt_liberer(project_path, id), add = TRUE)
  code
}

# `dates.tif` sans les objets brules ; la carte radar n'est pas modifiee.
.coupes_masquer_feux <- function(dates_path, feux) {
  radar <- dirname(dates_path)
  objets <- file.path(radar, "objets.tif")
  table <- file.path(radar, "objets.gpkg")
  if (!file.exists(table)) return(dates_path)  # aucun objet detecte
  # Fonction interne de nemetonsar : celle que joue `nemetonsar_run(effis = )`.
  run_feu <- utils::getFromNamespace("run_feu", "nemetonsar")
  tab <- as.data.frame(terra::vect(table))
  brules <- terra::vect(feux)
  retirer <- function(t) {
    feu <- run_feu(objets, t, brules, "annee", nemetonsar::parametres_sufosat())
    feu$identifiant[feu$retire]
  }
  # Ecart a la regle de nemetonsar (a porter dans le paquet) : une seconde passe
  # avec l'annee la plus representee parmi les pixels (egalite : la plus
  # recente), la date mediane pouvant preceder le feu.
  an <- terra::values(terra::rast(dates_path))[, 1] %/% 1000
  id <- terra::values(terra::rast(objets))[, 1]
  ok <- !is.na(an) & an > 0 & !is.na(id)
  mode <- tapply(an[ok], id[ok], function(a) {
    n <- tabulate(a)
    max(which(n == max(n)))
  })
  modal <- tab
  i <- match(modal$identifiant, names(mode))
  modal$date_mediane[!is.na(i)] <- mode[i[!is.na(i)]] * 1000 + 1
  retires <- union(retirer(tab), retirer(modal))
  if (!length(retires)) return(dates_path)
  dest <- file.path(dirname(radar), "coupes")
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  o <- terra::classify(terra::rast(objets), cbind(retires, NA))
  tmp <- tempfile(tmpdir = dest, fileext = ".tif")
  terra::mask(terra::rast(dates_path), o, filename = tmp, datatype = "INT4S")
  out <- file.path(dest, "dates_sans_feu.tif")
  file.rename(tmp, out)
  out
}

# Dates des coupes lues par T3 et l'ICD : `list(dates, feux, connus_au)`. Lues
# sous le verrou et copiees, pour survivre a un recalcul de la carte.
# `retirer = FALSE` : carte brute (version " Evenements " de l'ICD).
.coupes_dates_sans_feux <- function(project_path, aoi, retirer = TRUE) {
  feux <- if (retirer) .coupes_feux(project_path, aoi)
  dates <- .coupes_avec_verrou(project_path, {
    brut <- .coupes_nemetonsar_dates(project_path, aoi)
    lu <- if (!is.null(feux) && nrow(feux)) {
      .coupes_masquer_feux(brut, feux)
    } else brut
    if (identical(lu, brut) && basename(dirname(brut)) == "radar") {
      lu <- file.path(dirname(dirname(brut)), "coupes", "dates_brutes.tif")
      dir.create(dirname(lu), recursive = TRUE, showWarnings = FALSE)
      file.copy(brut, lu, overwrite = TRUE)
    }
    lu
  })
  list(dates = dates, feux = .coupes_feux_empreinte(feux),
       connus_au = attr(feux, "connus_au"))
}

# Seconde version de l'ICD, coupes retirees par nemetonsar, pour la seule carte
# " Evenements" : memes images du cache (`ingest = FALSE`), aucune alerte.
.icd_evenements_dir <- function(project_path) {
  file.path(events_travail_dir(project_path), "icd")
}

# La carte radar commence en 2019 (`.EVT_RADAR_DEBUT`).
.coupes_lire_dates <- function(f) terra::rast(f)

# Erreur de la source des coupes, sous la forme lue par le bloc de progression.
.erreur_coupes <- function(message) list(source = "coupes", message = message)

# Le suivi des indicateurs remplace `state$errors` : garder celle des coupes.
.garder_erreurs_coupes <- function(avant, nouvelles) {
  c(Filter(function(e) is.list(e) && identical(e$source, "coupes"), avant),
    nouvelles)
}

# Une ancienne erreur de `state$errors` peut n'etre qu'une chaine.
.erreur_en_liste <- function(e) {
  if (is.list(e)) e else list(message = paste(as.character(e), collapse = " "))
}

# Couche T3 quand nemetonsar est choisi : NULL sinon. `couche` est NULL en
# echec ; `avis` porte l'erreur ou la periode non couverte.
.coupes_couche_t3 <- function(metadata, project_path, parcels,
                              annee = as.integer(format(Sys.Date(), "%Y"))) {
  if (project_coupes_source(metadata) != "nemetonsar") return(NULL)
  fenetre <- as.integer(metadata$sufosat$window_years %||% 5)
  lu <- tryCatch({
    x <- .coupes_dates_sans_feux(project_path, parcels)
    list(dates = .coupes_lire_dates(x$dates), feux = x$feux,
         connus_au = x$connus_au)
  }, error = function(e) e)
  if (inherits(lu, "error")) {
    return(list(couche = NULL, avis = .erreur_coupes(conditionMessage(lu))))
  }
  debut <- as.integer(substr(.EVT_RADAR_DEBUT, 1, 4))
  avis <- c(
    if (annee - fenetre + 1L < debut) sprintf(
      paste0("La carte nemetonsar commence en %d : fen\u00eatre de %d ans non ",
             "couverte / map starts in %d, %d-year window not covered."),
      debut, fenetre, debut, fenetre),
    if (identical(lu$feux, .FEUX_PANNE)) paste0(
      "EFFIS indisponible : feux non retir\u00e9s / EFFIS unavailable: ",
      "fires not removed."),
    if (!is.null(lu$connus_au)) sprintf(paste0(
      "EFFIS indisponible : feux connus au %s / EFFIS unavailable: fires known ",
      "on %s."), lu$connus_au, lu$connus_au))
  list(
    couche = list(dates = lu$dates, window_years = fenetre,
                  reference_year = annee, feux = lu$feux,
                  connus_au = lu$connus_au),
    avis = if (length(avis)) .erreur_coupes(paste(avis, collapse = " ")))
}

.coupes_args_t3 <- function(args, func_args, couche) {
  if (is.null(couche) || !"nemetonsar_dates" %in% func_args) return(args)
  args$nemetonsar_dates <- couche$dates
  if ("window_years" %in% func_args) args$window_years <- couche$window_years
  args$reference_year <- couche$reference_year
  args
}

# Les dates de coupe suivent la version de nemetonsar (mission 431) : un
# resultat d'une autre version, ou sans version notee, est a refaire. nemetonsar
# absent : rien a comparer.
.coupes_version_perimee <- function(notee) {
  actuelle <- .evt_version("nemetonsar")
  !is.na(actuelle) &&
    !identical(unique(stats::na.omit(as.character(unlist(notee)))), actuelle)
}

# T3 calcule avec une autre source que celle choisie, ou avec d'autres feux : a
# refaire. Une source inconnue date d'avant nemetonsar par defaut.
.coupes_stale <- function(results, computed, metadata, project_path = NULL,
                          parcels = NULL) {
  col <- "indicateur_t3_coupes_rases"
  if (!col %in% computed) return(character(0))
  vue <- unique(stats::na.omit(as.character(results[[".t3_source"]])))
  vue <- setdiff(vue, "aucune")
  choisie <- project_coupes_source(metadata)
  perime <- if (length(vue)) !identical(vue, choisie) else choisie == "nemetonsar"
  nsar <- choisie == "nemetonsar" && project_sufosat_enabled(metadata)
  if (!perime && nsar && "nemetonsar" %in% vue) {
    perime <- .coupes_version_perimee(results[[".t3_version"]])
  }
  if (!perime && nsar && !is.null(parcels)) {
    avant <- unique(stats::na.omit(as.character(results[[".t3_feux"]])))
    maintenant <- .coupes_feux_empreinte(.coupes_feux(project_path, parcels))
    # EFFIS en panne sans rien de connu : rien n'est refait.
    perime <- maintenant != .FEUX_PANNE && !identical(avant, maintenant)
  }
  if (perime) col else character(0)
}

# Feux du dernier T3, gardes avec ses valeurs.
.coupes_noter_t3 <- function(results, source, couche) {
  nsar <- identical(source, "nemetonsar")
  results$.t3_feux <- if (nsar) couche$feux
  results$.t3_feux_du <- if (nsar) couche$connus_au
  results$.t3_version <- if (nsar && !is.null(couche)) .evt_version("nemetonsar")
  results
}

# Source de T3, dite sous la carte de l'indicateur.
t3_source_banner <- function(data, ind_col, i18n, metadata = NULL) {
  if (!identical(sub("_norm$", "", ind_col), "indicateur_t3_coupes_rases") ||
      is.null(data)) return(NULL)
  src <- unique(stats::na.omit(as.character(data[[".t3_source"]])))
  noms <- c(sufosat = "SUFOSAT (CC BY-NC 4.0)", nemetonsar = "nemetonsar")
  src <- src[src %in% names(noms)]
  alerte <- function(texte) htmltools::p(class = "small text-warning mb-1",
                                         texte)
  # Source inconnue : T3 calcule par une version qui ne la notait pas.
  inconnue <- is.null(data[[".t3_source"]]) && any(!is.na(data[[ind_col]]))
  refaire <- !is.null(metadata) &&
    project_coupes_source(metadata) == "nemetonsar" &&
    ("sufosat" %in% src || inconnue)
  ameliorees <- !refaire && !is.null(metadata) &&
    project_coupes_source(metadata) == "nemetonsar" &&
    project_sufosat_enabled(metadata) && "nemetonsar" %in% src &&
    .coupes_version_perimee(data[[".t3_version"]])
  if (!length(src) && !refaire) return(NULL)
  du <- unique(stats::na.omit(as.character(data[[".t3_feux_du"]])))
  htmltools::tagList(
    if (length(src)) htmltools::p(
      class = "small text-muted mb-1",
      sprintf(i18n$t("t3_coupes_source"), paste(noms[src], collapse = ", "))),
    if (refaire) alerte(i18n$t("t3_a_refaire")),
    if (ameliorees) alerte(i18n$t("coupes_dates_ameliorees")),
    if (refaire && is.null(metadata$coupes_source))
      alerte(i18n$t("coupes_defaut_nsar")),
    if ("nemetonsar" %in% src && .FEUX_PANNE %in% data[[".t3_feux"]])
      alerte(i18n$t("coupes_feux_non_retires")),
    if ("nemetonsar" %in% src && length(du))
      alerte(sprintf(i18n$t("coupes_feux_connus_au"), du[1])))
}
