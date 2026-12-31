# Cles des quatre etapes (desserte, typage, correction LiDAR, accessibilite)
# -----------------------------------------------------------------------------
# Ce qui entre dans chaque cle est lu dans le code des modules :
#   desserte      : emprise (units_sf), moteur, rayon `buffer_km`, parametres
#                   `.desserte_params_projet()` (mod_desserte.R .lancer_desserte).
#   typage        : emprise + attributs lus (volume P1, essences, ug_id), taux
#                   (voie « saisi » seulement), horizon, voie ; AMONT = identite
#                   du calcul de la desserte + du fichier `reseau_obj_*.rds`
#                   (mod_desserte.R .lancer_typage, run_desserte_typage).
#   correction    : emprise, rayon `buffer_m_r()`, mosaique LiDAR MNT, liste
#                   (nom, taille) des dalles LAZ (service_accessibility.R
#                   run_desserte_lidar_correction).
#   accessibilite : emprise, moteurs, rayon, reseau corrige utilise ou non ;
#                   AMONT (reseau corrige utilise) = identite du calcul de la
#                   correction + du fichier `desserte_corrigee.gpkg`.
# Toutes embarquent la version des paquets moteurs (foretaccess, nemeton) ET la
# version de la logique de calcul de l'etape (`ETAPE_VERSION_LOGIQUE`).
# Voir `utils_etape_a_jour.R` pour le mecanisme.

#' Version de la logique de calcul de chaque etape
#'
#' La version de l'app ne bouge plus (`.9000`) : un correctif qui change un
#' RESULTAT d'etape (pas seulement son affichage) doit incrementer ici la
#' constante de l'etape, sinon les projets deja calcules la garderaient
#' « a jour » sur l'ancien resultat.
#' @noRd
ETAPE_VERSION_LOGIQUE <- list(
  desserte = 1L,
  desserte_typage = 1L,
  accessibilite_correction = 1L,
  accessibilite = 1L,
  regen_annees = 1L,
  regen_gel = 1L,
  regeneration = 1L,
  regen_climat = 1L,
  indicateurs = 4L,  # mission 365 : LiDAR de plus de 5 ans
  sante_fast = 1L,
  sante_fordead = 1L,
  sante_reconfort = 1L,
  sante_icd = 2L,  # mission 373 b : seconde version pour Evenements
  sante_evenements = 1L,
  ia_synthese = 1L,
  ia_plan = 1L
)

#' @noRd
.etape_version_logique <- function(etape) ETAPE_VERSION_LOGIQUE[[etape]]

#' @noRd
.cle_etape_desserte <- function(aoi, engine, buffer_km, params) {
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi), moteur = engine,
                  buffer_km = buffer_km, params = params,
                  versions = .etape_versions_moteurs(),
                  logique = .etape_version_logique("desserte")))
}

# Colonnes de `parcelles` lues par le typage : volume (`P1` / nom persiste),
# essences (`species`) et `ug_id` (resolution de la SER).
.TYPAGE_COLONNES_LUES <- c("P1", "indicateur_p1_volume", "species", "ug_id")

#' @noRd
.cle_etape_typage <- function(cache_dir, aoi, taux, horizon, voie,
                              engine = "glouton", project_path = NULL,
                              parts = DESSERTE_TYPAGE_PARTS) {
  voie <- as.character(voie)[1]
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi),
                  attributs = .etape_empreinte_attributs(aoi, .TYPAGE_COLONNES_LUES),
                  # La voie « ifn » n'utilise pas le taux saisi.
                  # `.typage_preparer_ifn` lit la BD Foret quand `species` est vide.
                  bdforet = .etape_identite_fichier(
                    if (is.null(project_path)) NULL else
                      file.path(project_path, "cache", "layers", "bdforet.gpkg")) %||% "absent",
                  taux = if (identical(voie, "ifn")) "sans" else taux,
                  horizon = horizon, voie = voie,
                  # Parts de longueur : changer une part perime le typage, pas
                  # le reseau (la cle amont du reseau ne les contient pas).
                  parts = as.numeric(parts[c("primaire", "secondaire")]),
                  versions = .etape_versions_moteurs(),
                  logique = .etape_version_logique("desserte_typage")),
             amont = list(
               desserte = .etape_cle_amont(cache_dir, "desserte"),
               reseau = .etape_identite_fichier(
                 file.path(cache_dir, paste0("reseau_obj_", engine, ".rds")))))
}

#' Presence de la mosaique LiDAR MNT et liste (nom, taille) des dalles LAZ
#' @noRd
.etape_entrees_lidar <- function(project_path) {
  mosaique <- .etape_identite_fichier(.lidar_mnt_mosaique_valide(project_path))
  laz_dir <- if (is.null(project_path)) NULL else
    file.path(project_path, "cache", "layers", "lidar_nuage")
  laz <- if (!is.null(laz_dir) && dir.exists(laz_dir)) {
    f <- sort(list.files(laz_dir, pattern = "\\.(copc\\.)?laz$", full.names = TRUE))
    if (length(f)) list(nom = basename(f), taille = file.info(f)$size) else "aucune"
  } else "aucune"
  list(mosaique = mosaique %||% "absente", dalles = laz)
}

#' @noRd
.cle_etape_correction <- function(aoi, buffer_m, project_path = NULL) {
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi), buffer_m = buffer_m,
                  lidar = .etape_entrees_lidar(project_path),
                  versions = .etape_versions_moteurs(),
                  logique = .etape_version_logique("accessibilite_correction")))
}

#' @noRd
.cle_etape_accessibilite <- function(cache_dir, aoi, engines, buffer_m,
                                     use_corrected) {
  amont <- if (isTRUE(use_corrected)) {
    list(correction = .etape_cle_amont(cache_dir, "accessibilite_correction"),
         reseau_corrige = .etape_identite_fichier(.corrected_desserte_path(cache_dir)))
  } else list()
  .etape_cle(list(emprise = .etape_empreinte_emprise(aoi),
                  engines = sort(as.character(engines)), buffer_m = buffer_m,
                  use_corrected = isTRUE(use_corrected),
                  versions = .etape_versions_moteurs(),
                  logique = .etape_version_logique("accessibilite")),
             amont = amont)
}

#' Sort de la cle de la correction LiDAR apres une execution (succes ou echec)
#'
#' @description
#' La cle d'un resultat bon n'est plus effacee au LANCEMENT : `desserte_corrigee.gpkg`
#' n'est reecrit qu'a la fin du calcul (2 a 3 h), donc une relance annulee ou en
#' echec laisse l'ancien resultat intact et l'etape reste a jour sur lui. La cle
#' n'est retiree que quand le fichier est REMPLACE par un resultat qu'on ne
#' declare pas a jour :
#' * succes sans degradation -> nouvelle cle (nouveau `calcul_id`, l'analyse en
#'   aval est donc invalidee) ;
#' * succes degrade (avertissements, OSM bride) -> cle retiree ;
#' * echec d'ECRITURE (`acc_correct_write_failed`) -> cle retiree (le fichier peut
#'   etre tronque) ;
#' * tout autre echec ou annulation -> ancienne cle conservee.
#' @return `"ecrite"`, `"retiree"` ou `"conservee"` (invisible).
#' @noRd
.etape_correction_apres_run <- function(cache_dir, res, cle) {
  etape <- "accessibilite_correction"
  succes <- is.list(res) && identical(res$status, "success")
  if (succes && !.etape_resultat_degrade(res)) {
    ok <- .etape_ecrire_cle(cache_dir, etape, cle,
                            extra = list(fichier = .etape_correction_identite(cache_dir)))
    return(invisible(if (isTRUE(ok)) "ecrite" else "retiree"))
  }
  remplace <- succes ||
    (is.list(res) && identical(res$reason, "acc_correct_write_failed"))
  if (remplace) {
    # Marque SANS `cle` (jamais adoptee : l'adoption refuse tout fichier de cle
    # existant, et `.etape_lire_cle()` rend NULL, donc l'etape recalcule).
    .etape_correction_marquer(cache_dir, if (succes) "degrade" else "ecriture_echouee")
    return(invisible("retiree"))
  }
  invisible("conservee")
}

#' Marque « fichier remplace par un resultat non fiable » (sans `cle`)
#' @noRd
.etape_correction_marquer <- function(cache_dir, motif) {
  tryCatch({
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
    jsonlite::write_json(
      list(etape = "accessibilite_correction", degrade = motif,
           date = format(Sys.time(), "%Y-%m-%d %H:%M")),
      .etape_cle_fichier(cache_dir, "accessibilite_correction"), auto_unbox = TRUE)
  }, error = function(e) .etape_effacer_cle(cache_dir, "accessibilite_correction"))
  invisible(TRUE)
}

#' Un `desserte_corrigee.gpkg` est-il lisible, non vide, avec la colonne `classe` ?
#' @noRd
.corrigee_lisible <- function(path) {
  if (is.null(path) || !file.exists(path)) return(FALSE)
  tryCatch({
    d <- sf::st_read(path, layer = "desserte_corrigee", quiet = TRUE)
    nrow(d) > 0L && "classe" %in% names(d)
  }, error = function(e) FALSE, warning = function(w) FALSE)
}

#' Adopte une fois un resultat de correction deja sur disque, sans cle
#'
#' @description
#' Les corrections calculees avant l'installation du mecanisme de cles (projets
#' de 2026-12-05 et avant) n'ont pas de cle : sans adoption, « Tout calculer »
#' relancerait 2 a 3 h. Si AUCUNE cle n'existe, que le gpkg est lisible avec la
#' colonne `classe` et que la cle courante est calculable, on la pose avec la
#' marque `extra$adoptee = TRUE`. Une cle deja presente (meme differente : les
#' entrees ont change) n'est jamais touchee.
#' @return `TRUE` si la cle vient d'etre adoptee, sinon `FALSE`.
#' @noRd
.etape_correction_adopter <- function(cache_dir, cle) {
  etape <- "accessibilite_correction"
  if (is.null(cle) || !is.null(.etape_lire_cle(cache_dir, etape))) return(FALSE)
  if (file.exists(.etape_cle_fichier(cache_dir, etape))) return(FALSE)
  if (!.corrigee_lisible(.corrected_desserte_path(cache_dir))) return(FALSE)
  isTRUE(.etape_ecrire_cle(
    cache_dir, etape, cle,
    extra = list(adoptee = TRUE, fichier = .etape_correction_identite(cache_dir))))
}

#' Identite (taille + mtime) du `desserte_corrigee.gpkg` sur disque, ou NULL
#' @noRd
.etape_correction_identite <- function(cache_dir) {
  .etape_identite_fichier(.corrected_desserte_path(cache_dir))
}

#' La correction LiDAR est-elle a jour ? (cle ET fichier identique a celui cle)
#'
#' @description
#' La cle ne dit pas a elle seule que le fichier est celui qu'elle a valide : un
#' worker dont la session Shiny est morte peut reecrire `desserte_corrigee.gpkg`
#' (degrade, ou tronque) sans que personne ne retire la cle. La cle porte donc
#' l'identite du fichier au moment ou elle a ete posee (`extra$fichier`) ; si le
#' gpkg sur disque a une autre identite, l'etape n'est PAS a jour. Une cle sans
#' identite n'est pas digne de foi.
#' @return La date du calcul garde (chaine) si a jour, sinon NULL.
#' @noRd
.etape_correction_a_jour <- function(cache_dir, cle, forcer = FALSE) {
  etape <- "accessibilite_correction"
  ident <- .etape_correction_identite(cache_dir)
  date <- .etape_a_jour(cache_dir, etape, cle,
                        resultat_present = !is.null(ident), forcer = forcer)
  if (is.null(date)) return(NULL)
  x <- .etape_lire_cle(cache_dir, etape)
  garde <- tryCatch(as.character(x$extra$fichier)[1], error = function(e) NA_character_)
  if (is.na(garde)) {
    # Cle ecrite avant l'identite (version 79cbc8e) : migration unique si le
    # gpkg n'a pas ete reecrit apres la cle (mtime <= date de la cle + 1 min,
    # la date etant a la minute) et est lisible.
    limite <- tryCatch(as.numeric(as.POSIXct(x$date, format = "%Y-%m-%d %H:%M")) + 60,
                       error = function(e) NA_real_)
    mtime <- file.info(.corrected_desserte_path(cache_dir))$mtime
    if (is.na(limite) || is.na(mtime) || as.numeric(mtime) > limite ||
        !.corrigee_lisible(.corrected_desserte_path(cache_dir))) return(NULL)
    x$extra <- c(as.list(x$extra), list(fichier = ident))
    ok <- tryCatch({
      jsonlite::write_json(x, .etape_cle_fichier(cache_dir, etape), auto_unbox = TRUE)
      TRUE }, error = function(e) FALSE)
    return(if (isTRUE(ok)) date else NULL)
  }
  if (!identical(garde, ident)) return(NULL)
  date
}
