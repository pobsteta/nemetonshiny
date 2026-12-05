# Cles des etapes indicateurs, sante et IA de Tout calculer (mission 165)
# -----------------------------------------------------------------------------
# Suite de `utils_etape_a_jour_cles.R` (mecanisme : `utils_etape_a_jour.R`).
# Toutes les cles de ce fichier vivent dans `<projet>/cache/etapes/`.
# Entrees lues dans le code (fichier) :
#   indicateurs     : fichiers de `data/` (parcelles, UGF ; hors resultats
#                     `indicators*`), liste (nom, taille) de `cache/layers/`,
#                     metadonnees lues par `start_computation()` (sufosat,
#                     lst_urbain, foret_ancienne, production_ifn, onf_params),
#                     interrupteurs CHM (`chm_*_enabled()`), versions des moteurs.
#                     Cle ecrite APRES le run (les couches ont pu etre telechargees
#                     pendant) et SEULEMENT si `indicators_failed == 0`. Le cache du
#                     coeur (`skip_cached`) evite deja les re-telechargements ; la
#                     cle evite en plus de relancer les calculs (mod_home.R).
#   sante_fast      : zone, debut de fenetre, FIN EFFECTIVE (min(fin, derniere scene
#                     S2 du rayon), pas la date du jour), derniere scene, source S2,
#                     calibrages FAST (mod_monitoring.R `start_fast_ingest`).
#   sante_fordead   : zone, periodes d'apprentissage et de suivi (fin effective),
#                     seuil d'anomalie, source S2, derniere scene.
#   sante_reconfort : zone, annee S2 (saison CLOSE : pas de nouvelle scene a
#                     attendre, donc pas de recherche STAC), source S2.
#   sante_icd       : zone, poids, BD Foret, couches SUFOSAT lues, source S2,
#                     derniere scene ; AMONT = identite du calcul de `sante_fast`
#                     (l'ICD lit le cache S2 que FAST remplit).
#   ia_synthese / ia_plan : empreinte des invites REELLEMENT envoyees (systeme +
#                     utilisateur, donc scores, contexte RAG, profil, langue),
#                     fournisseur et modele. Aucune cle d'API. Le plan lit les
#                     commentaires de la synthese : s'ils changent, l'invite change.

#' Dossier des cles de ces etapes
#' @noRd
.etape_cache_dir <- function(project_path) {
  file.path(project_path, "cache", "etapes")
}

#' Liste (nom, taille) des fichiers d'un dossier, sans date
#' @noRd
.etape_liste_dossier <- function(dir, exclure = NULL, recursif = FALSE) {
  if (is.null(dir) || !dir.exists(dir)) return("absent")
  f <- sort(list.files(dir, recursive = recursif, full.names = TRUE))
  f <- f[!dir.exists(f)]
  if (!is.null(exclure)) f <- f[!grepl(exclure, basename(f))]
  if (!length(f)) return("vide")
  list(nom = basename(f), taille = file.info(f)$size)
}

#' Un dossier de resultat contient-il au moins un fichier ?
#' @noRd
.etape_dossier_non_vide <- function(dir) {
  !is.null(dir) && dir.exists(dir) &&
    length(list.files(dir, recursive = TRUE)) > 0L
}

#' Derniere scene Sentinel-2 disponible pour une emprise (UNE requete STAC)
#'
#' Cherche sur une fenetre glissante courte avant `fin` (pas tout l'historique :
#' la pagination serait lourde). Aucune scene, erreur ou reseau coupe : NULL, et
#' l'etape recalcule (regle d'arret).
#' @param chercher Fonction de recherche (injectable pour les tests) ; defaut
#'   `nemeton::stac_search_s2`.
#' @return `Date` ou NULL.
#' @noRd
.etape_derniere_scene <- function(aoi, fin = Sys.Date(), jours = 60L,
                                  max_cloud = 20, chercher = NULL) {
  if (is.null(aoi)) return(NULL)
  if (is.null(chercher)) {
    if (!requireNamespace("nemeton", quietly = TRUE)) return(NULL)
    chercher <- nemeton::stac_search_s2
  }
  fin <- as.Date(fin)
  tryCatch({
    setTimeLimit(elapsed = 30, transient = TRUE)
    on.exit(setTimeLimit(elapsed = Inf, transient = TRUE), add = TRUE)
    r <- chercher(aoi, start = fin - jours, end = fin, max_cloud = max_cloud)
    d <- suppressWarnings(as.Date(r$obs_date))
    d <- d[!is.na(d)]
    if (!length(d)) NULL else max(d)
  }, error = function(e) NULL)
}

#' Periode de suivi effective : la fin est bornee par la derniere scene
#'
#' Sans cela la fin par defaut (`Sys.Date()`) changerait la cle chaque jour. Pas
#' de derniere scene connue : NULL (cle non calculable, l'etape recalcule).
#' @return `list(debut, fin)` (chaines ISO) ou NULL.
#' @noRd
.etape_periode_effective <- function(debut, fin, derniere) {
  if (is.null(derniere) || length(debut) != 1L || length(fin) != 1L) return(NULL)
  vers_date <- function(x) tryCatch(as.Date(x), error = function(e) NA)
  d <- vers_date(debut); f <- vers_date(fin)
  if (is.na(d) || is.na(f)) return(NULL)
  list(debut = format(d), fin = format(min(f, as.Date(derniere))))
}

# --- indicateurs --------------------------------------------------------------

.INDICATEURS_FICHIERS_DATA <- c("parcels.parquet", "parcels.gpkg", "ugs.json",
                                "ugf_ser.rds", "field_data.gpkg",
                                "tenements.gpkg", "commune.gpkg")

.INDICATEURS_METADATA_LUES <- c("sufosat", "lst_urbain", "foret_ancienne",
                                "production_ifn", "onf_params")

#' @noRd
.cle_etape_indicateurs <- function(project_path, metadata = list()) {
  if (is.null(project_path) || !dir.exists(project_path)) return(NULL)
  data_dir <- file.path(project_path, "data")
  chm <- tryCatch(suppressMessages(list(auto = chm_auto_enabled(), lidar = chm_lidar_enabled(),
                       lasr = chm_lasr_fallback_enabled(),
                       theia = theia_chm_enabled())),
                  error = function(e) NULL)
  # Liste BLANCHE des entrees de `data/` : les autres fichiers (comments.json,
  # plan, progress...) sont ecrits par d'autres etapes et ne sont pas lus par le
  # calcul des indicateurs. Taille ET date : un fichier reecrit a contenu egal
  # recalcule (cote prudent).
  donnees <- lapply(.INDICATEURS_FICHIERS_DATA, function(f)
    .etape_identite_fichier(file.path(data_dir, f)) %||% "absent")
  .etape_cle(list(
    donnees = donnees,
    # Couches de premier niveau + nuage LiDAR : les sous-dossiers des moteurs
    # sante (`fordead_*`, `icd_*`...) sont des SORTIES d'autres etapes.
    couches = list(
      racine = .etape_liste_dossier(file.path(project_path, "cache", "layers")),
      lidar = .etape_liste_dossier(
        file.path(project_path, "cache", "layers", "lidar_nuage"))),
    metadonnees = metadata[intersect(.INDICATEURS_METADATA_LUES, names(metadata))],
    chm = chm,
    versions = .etape_versions_moteurs(),
    logique = .etape_version_logique("indicateurs")))
}

#' @noRd
.indicateurs_resultat_present <- function(project_path) {
  !is.null(project_path) &&
    file.exists(file.path(project_path, "data", "indicators.parquet"))
}

# --- sante ----------------------------------------------------------------------

#' @noRd
.cle_etape_sante_fast <- function(aoi, zone_id, periode, derniere, source_s2,
                                  params_fast = NULL) {
  if (is.null(periode)) return(NULL)
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi), zone = zone_id,
                  periode = periode, derniere_scene = format(derniere),
                  source_s2 = source_s2 %||% "defaut",
                  params = params_fast %||% "aucun",
                  versions = .etape_versions_moteurs(),
                  logique = .etape_version_logique("sante_fast")))
}

#' @noRd
.cle_etape_sante_fordead <- function(aoi, zone_id, dates_training, periode,
                                     derniere, seuil, source_s2) {
  if (is.null(periode)) return(NULL)
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi), zone = zone_id,
                  apprentissage = as.character(dates_training),
                  suivi = periode, derniere_scene = format(derniere),
                  seuil = seuil, source_s2 = source_s2 %||% "defaut",
                  versions = .etape_versions_moteurs(),
                  logique = .etape_version_logique("sante_fordead")))
}

#' @noRd
.cle_etape_sante_reconfort <- function(aoi, zone_id, s2_year, source_s2) {
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi), zone = zone_id,
                  annee = as.integer(s2_year),
                  source_s2 = source_s2 %||% "defaut",
                  versions = .etape_versions_moteurs(),
                  logique = .etape_version_logique("sante_reconfort")))
}

#' @noRd
.cle_etape_sante_icd <- function(cache_dir, aoi, zone_id, poids, bdforet_path,
                                 sufosat, derniere, source_s2) {
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi), zone = zone_id,
                  poids = poids,
                  bdforet = .etape_identite_fichier(bdforet_path) %||% "absent",
                  sufosat = if (length(sufosat)) lapply(sufosat, function(p)
                    if (is.character(p)) .etape_identite_fichier(p) %||% "absent" else p)
                  else "aucun",
                  derniere_scene = format(derniere),
                  source_s2 = source_s2 %||% "defaut",
                  versions = .etape_versions_moteurs(),
                  logique = .etape_version_logique("sante_icd")),
             amont = list(fast = .etape_cle_amont(cache_dir, "sante_fast")))
}

# --- IA -------------------------------------------------------------------------

#' Cle d'une etape IA : empreinte des invites envoyees, fournisseur, modele
#' @param etape `"ia_synthese"` ou `"ia_plan"`.
#' @param system_prompt,prompts Invites telles qu'envoyees au LLM.
#' @noRd
.cle_etape_ia <- function(etape, system_prompt, prompts, provider, modele) {
  .etape_cle(list(systeme = rlang::hash(system_prompt),
                  invites = rlang::hash(prompts),
                  fournisseur = provider, modele = modele %||% "defaut",
                  logique = .etape_version_logique(etape)))
}

#' Fournisseur et modele LLM courants (jamais la cle d'API)
#' @noRd
.etape_llm_identite <- function() {
  p <- get_app_config("llm_provider", "anthropic")
  list(provider = p,
       modele = tryCatch(as.character(get_app_config("llm_models", list())[[p]])[1],
                         error = function(e) NULL))
}
