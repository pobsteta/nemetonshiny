# service_source_s2.R - Source Sentinel-2 du suivi sanitaire (missions 099 et 109).
#
# Aucune logique metier ici (regles 1-3) : la resolution de la source par methode
# et son calage sont dans `nemeton::s2_source_resoudre()`, le nom d'un dossier
# de source dans `nemeton::s2_dossier_source()`, la migration dans
# `nemeton::s2_migrer_dossiers_source()` et la disposition dans
# `nemeton::s2_disposition_projet()` (nemeton >= 2026.12.1). Ce fichier ne fait
# que : persister le choix du projet, passer TOUJOURS la source au coeur,
# construire les chemins des dossiers par source, migrer un projet a son
# ouverture, lire les metadonnees du dernier run, deduire "indicatif"
# (calee_sur != source effective) et rendre les avertissements et erreurs du
# coeur lisibles.
#
# Mission 109 : tout projet est range par source (`<dossier>_sen2cor` ou
# `<dossier>_theia`). Plus de branche "projet non migre" : la migration a lieu a
# l'ouverture du projet ; si elle n'aboutit pas, l'app avertit et desactive les
# lancements (jamais d'ecriture dans l'ancienne disposition).
#
# Un choix de source par projet : `NULL` = "par methode" (defaut), `"theia"` ou
# `"sen2cor"`. La source est TOUJOURS passee au coeur : le choix du projet, ou
# a defaut le defaut de la methode (`nemeton::s2_source_resoudre()`).

# --- Choix du projet ----------------------------------------------------------

SOURCE_S2_VALEURS <- c("theia", "sen2cor")

# Valeur du select de l'ecran (`"methode"` = NULL).
.source_s2_vers_choix <- function(source_s2) {
  if (is.null(source_s2) || !length(source_s2)) "methode" else source_s2
}

# Normalise une saisie : NULL, "", "methode" ou toute valeur inconnue -> NULL.
.source_s2_normaliser <- function(x) {
  if (is.null(x) || length(x) != 1L || is.na(x)) return(NULL)
  x <- as.character(x)
  if (x %in% SOURCE_S2_VALEURS) x else NULL
}

# Choix enregistre dans les metadonnees du projet (`metadata$source_s2`).
project_source_s2 <- function(metadata) {
  .source_s2_normaliser(metadata$source_s2)
}

# Enregistre le choix. `NULL` (par methode) retire la cle : le projet redevient
# identique a un projet qui n'a jamais ouvert ce reglage.
set_project_source_s2 <- function(project_id, source_s2 = NULL) {
  project_path <- get_project_path(project_id)
  if (is.null(project_path) || !dir.exists(project_path)) {
    cli::cli_abort("Project not found: {project_id}")
  }
  update_project_metadata(
    project_id, list(source_s2 = .source_s2_normaliser(source_s2)),
    project_path = project_path)
  invisible(TRUE)
}

# Source effective d'une methode : le choix du projet, ou a defaut le defaut de
# la methode (regle du coeur, `nemeton::s2_source_resoudre()`, sans reseau).
.source_s2_declaree <- function(methode, source_s2 = NULL) {
  nemeton::s2_source_resoudre(methode, .source_s2_normaliser(source_s2))$source_s2
}

# L'autre source.
.source_s2_autre <- function(source) setdiff(SOURCE_S2_VALEURS, source)

# Arguments a ajouter a un appel `nemeton::` : TOUJOURS `source_s2` (mission
# 109). Sans cela le coeur ecrirait dans le dossier tel qu'on le lui donne, donc
# dans l'ancienne disposition. `methode` : "fast", "fordead", "reconfort", "icd".
.source_s2_args <- function(source_s2, methode) {
  list(source_s2 = .source_s2_declaree(methode, source_s2))
}

# --- Disposition par source ----------------------------------------------------

# Le coeur ne lit et n'ecrit par source que lorsque l'option
# `nemeton.dossiers_par_source` est allumee. L'app tient tout projet pour range
# par source : elle l'allume LOCALEMENT, le temps de chaque appel, sans toucher
# a l'option du processus.
.S2_OPTION_COEUR <- "nemeton.dossiers_par_source"

# Option a transmettre a un processus enfant ou a un worker (`options =` de
# `nemeton::run_memory_capped()`) : une option du processus principal ne les
# atteint pas.
.s2_options_coeur <- function() stats::setNames(list(TRUE), .S2_OPTION_COEUR)

# Evalue `code` avec l'option allumee, puis la rend a son etat d'avant.
.s2_avec_dossiers <- function(code) {
  avant <- options(.s2_options_coeur())
  on.exit(options(avant), add = TRUE)
  force(code)
}

# --- Dossiers par source -------------------------------------------------------

# Nom de base (sans suffixe de source) de chaque dossier qui depend de la source.
# `fast_alert` (cache du raster continu) et `fast_alert_mask` (masques 0-4) sont
# ceux que l'app donne a FAST ; `reconfort` est la racine des sorties RECONFORT.
S2_NOMS_DOSSIER <- c(fast = "sentinel2", fordead = "fordead", icd = "icd",
                     reconfort = "reconfort", fast_alert = "fast_alert",
                     fast_alert_mask = "fast_alert_mask")

# `<projet>/cache/layers`, ou NULL sans projet.
.source_s2_couches <- function(project_path) {
  if (is.null(project_path) || length(project_path) != 1L ||
      is.na(project_path) || !nzchar(project_path)) return(NULL)
  file.path(project_path, "cache", "layers")
}

# Dossier d'une source pour un dossier de base (cle de `S2_NOMS_DOSSIER`), par la
# regle UNIQUE du coeur. Ne cree rien : lire ne doit jamais fabriquer un dossier
# de source (un dossier vide fausserait la lecture suivante).
.source_s2_dossier_de <- function(project_path, nom, source) {
  couches <- .source_s2_couches(project_path)
  if (is.null(couches)) return(NULL)
  plat <- nemeton::s2_dossier_source(file.path(couches, S2_NOMS_DOSSIER[[nom]]),
                                     source)
  # Mission 189 : un dossier par methode. Les bandes brutes (`sentinel2`) restent
  # a la racine, partagees entre methodes.
  if (!nom %in% names(S2_METHODE_DOSSIER)) return(plat)
  info <- S2_METHODE_DOSSIER[[nom]]
  nouveau <- nemeton::s2_dossier_methode(couches, info[[1]], source,
                                         sous = info[[2]])
  # Meme regle que le coeur : le nouvel emplacement quand le projet est migre
  # (marqueur) ou quand il existe deja ; sinon l'ancien, lisible tant que la
  # migration n'est pas faite (jamais d'ecriture dans l'ancien : cf. blocage des
  # lancements tant que la migration est incomplete).
  if (dir.exists(nouveau) ||
      identical(nemeton::s2_disposition_methode(couches), "par_methode")) {
    nouveau
  } else {
    plat
  }
}

# Cle de `S2_NOMS_DOSSIER` -> (methode, sous-dossier FAST) pour
# `nemeton::s2_dossier_methode()`. `fast` (bandes brutes `sentinel2`) en est absent.
S2_METHODE_DOSSIER <- list(
  fordead = list("fordead", NULL), icd = list("icd", NULL),
  reconfort = list("reconfort", NULL),
  fast_alert = list("fast", "alert"), fast_alert_mask = list("fast", "alert_mask"))

# Dossier de la source d'une methode pour un projet (suffixe). `choix` : le choix
# du projet (`project_source_s2()`), NULL = defaut de la methode.
.source_s2_dossier_methode <- function(methode, project_path, choix = NULL) {
  .source_s2_dossier_de(project_path, methode,
                        .source_s2_declaree(methode, choix))
}

# Dossier `cache_dir` que l'app donne au coeur pour RECONFORT : la racine sans
# suffixe. Le coeur en tire lui-meme `reconfort_<source>`, et y garde ce qui ne
# depend pas de la source (modele, masque OSO).
.reconfort_cache_dir_coeur <- function(project_path) {
  couches <- .source_s2_couches(project_path)
  if (is.null(couches)) return(NULL)
  nemeton::s2_dossier_methode(couches, "reconfort")
}

# Reprise de RECONFORT : le coeur decide si les scenes du dernier run (de cette
# source, de cette annee) sont reutilisables ; l'app ne lit pas son dossier de
# travail. Renvoie TRUE/FALSE ; la raison d'un refus va au journal (cli).
.reconfort_reprise_possible <- function(output_dir, s2_year, source) {
  reprise <- nemeton::reconfort_reprise_possible(
    output_dir, s2_year, source_s2 = source)
  if (!isTRUE(reprise)) {
    raison <- as.character(attr(reprise, "reason") %||% NA_character_)[1L]
    cli::cli_alert_info("reconfort_reprise_possible: {raison}")
  }
  isTRUE(reprise)
}

# Date lisible, heure de Paris : FR "1er septembre 2025 a 10 h 00", EN "1
# September 2025 at 10:00". Les noms de mois passent par l'i18n.
.date_paris_lisible <- function(x, i18n) {
  if (is.null(x) || length(x) != 1L || is.na(x)) return("")
  lt <- as.POSIXlt(as.POSIXct(x), tz = "Europe/Paris")
  fr <- identical(i18n$language, "fr")
  jour <- if (fr && lt$mday == 1L) "1er" else as.character(lt$mday)
  mois <- i18n$t(sprintf("mois_%02d", lt$mon + 1L))
  heure <- if (fr) sprintf("%d h %02d", lt$hour, lt$min)
           else sprintf("%02d:%02d", lt$hour, lt$min)
  sprintf(i18n$t("date_paris_fmt"), jour, mois, lt$year + 1900L, heure)
}

# --- Metadonnees du dernier run -----------------------------------------------

.source_s2_lire_json <- function(f) {
  if (length(f) != 1L || is.na(f) || !file.exists(f)) return(NULL)
  tryCatch(jsonlite::read_json(f, simplifyVector = TRUE),
           error = function(e) NULL)
}

# Le plus recent des fichiers `nom` sous `racine` (recursif), NA sinon.
.source_s2_plus_recent <- function(racine, nom, motif = NULL) {
  if (is.null(racine) || !nzchar(racine) || !dir.exists(racine)) {
    return(NA_character_)
  }
  f <- list.files(racine, pattern = paste0("^", gsub("\\.", "\\\\.", nom), "$"),
                  recursive = TRUE, full.names = TRUE)
  if (!is.null(motif)) f <- f[grepl(motif, f)]
  if (!length(f)) return(NA_character_)
  f[which.max(file.mtime(f))]
}

# Metadonnees du dernier run d'une methode (liste, ou NULL sans run).
#   icd       : `<result_dir>/zone_<id>/meta.json`
#   fordead   : `run_meta.json` du bundle de la zone, sous `<dossier>/zone_<id>`
#   reconfort : `run_meta.json` du dernier run sous le cache RECONFORT
#   fast      : temoin ecrit par l'app a la fin de l'ingestion
.source_s2_meta_run <- function(methode, dossier, zone_id = NULL, run_id = NULL) {
  if (is.null(dossier) || !nzchar(dossier)) return(NULL)
  zid <- if (is.null(zone_id)) NULL else as.character(zone_id)
  # Mission 109 : un run PRECIS de RECONFORT (fenetre " Afficher l'existant ") :
  # ses metadonnees, jamais celles du dernier run.
  if (identical(methode, "reconfort") && !is.null(run_id)) {
    return(.source_s2_meta_run_reconfort(dossier, zid, as.character(run_id)))
  }
  switch(
    methode,
    icd = if (is.null(zid)) NULL else
      .source_s2_lire_json(file.path(dossier, sprintf("zone_%s", zid),
                                     "meta.json")),
    fordead = .source_s2_lire_json(.source_s2_plus_recent(
      if (is.null(zid)) dossier else file.path(dossier, sprintf("zone_%s", zid)),
      "run_meta.json")),
    reconfort = .source_s2_lire_json(.source_s2_plus_recent(
      dossier, "run_meta.json",
      motif = if (is.null(zid)) NULL else sprintf("(zone_?|z)%s([^0-9]|$)", zid))),
    fast = .source_s2_lire_json(file.path(dossier, "app_source_s2_fast.json")),
    NULL)
}

# Metadonnees du run `run_id` de RECONFORT : temoin `reconfort_run_<id>.json` ou
# `run_meta.json` dont le `run_id` correspond ; le plus recent des deux. NULL si
# aucun ne le dit.
.source_s2_meta_run_reconfort <- function(dossier, zid, run_id) {
  if (!dir.exists(dossier)) return(NULL)
  f <- list.files(dossier, pattern = "^(run_meta|reconfort_run_.*)\\.json$",
                  recursive = TRUE, full.names = TRUE)
  if (!is.null(zid)) f <- f[grepl(sprintf("(zone_?|z)%s([^0-9]|$)", zid), f)]
  ok <- vapply(f, function(x) {
    m <- .source_s2_lire_json(x)
    identical(as.character(m$run_id %||% ""), run_id) ||
      identical(basename(x), sprintf("reconfort_run_%s.json", run_id))
  }, logical(1))
  f <- f[ok]
  if (!length(f)) return(NULL)
  .source_s2_lire_json(f[which.max(file.mtime(f))])
}

# Temoin FAST : l'ingestion rend `source_s2` et `repli_sen2cor` ; l'app les range
# a cote du cache pour que la carte les relise sans relancer le calcul.
# Il est invalide au LANCEMENT de chaque ingestion, puis reecrit au succes : sur
# echec ou annulation, il ne decrit jamais un run precedent.
.source_s2_invalider_temoin_fast <- function(cache_dir) {
  if (is.null(cache_dir) || !nzchar(cache_dir)) return(invisible(FALSE))
  f <- file.path(cache_dir, "app_source_s2_fast.json")
  if (file.exists(f)) unlink(f)
  invisible(!file.exists(f))
}

.source_s2_ecrire_temoin_fast <- function(cache_dir, resume, choix = NULL) {
  if (is.null(cache_dir) || !nzchar(cache_dir)) return(invisible(FALSE))
  f <- file.path(cache_dir, "app_source_s2_fast.json")
  # Run "par methode" : le coeur ne dit rien, le temoin d'un run precedent
  # ne doit pas survivre.
  if (is.null(resume$source_s2)) {
    if (file.exists(f)) tryCatch(unlink(f), error = function(e) NULL)
    return(invisible(FALSE))
  }
  info <- tryCatch(nemeton::s2_source_resoudre("fast", resume$source_s2),
                   error = function(e) NULL)
  meta <- list(source_s2 = resume$source_s2,
               source_s2_demandee = choix %||% resume$source_s2,
               calee_sur = info$calee_sur %||% "sen2cor",
               repli_sen2cor = isTRUE(resume$repli_sen2cor))
  if (!is.null(info) && !is.na(info$mention)) meta$mention_source <- info$mention
  tryCatch({
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
    suppressWarnings(writeLines(jsonlite::toJSON(meta, auto_unbox = TRUE), f))
    invisible(TRUE)
  }, error = function(e) {
    cli::cli_warn("FAST source witness not written ({conditionMessage(e)}).")
    invisible(FALSE)
  })
}

# Cause de repli, en une ligne lisible (jamais de pile d'appels).
.source_s2_cause_lisible <- function(cause, i18n = NULL) {
  cause <- paste(as.character(unlist(cause)), collapse = " ; ")
  if (!nzchar(cause) || is.na(cause)) return("")
  .message_erreur_lisible(cause, i18n, max_chars = 200L)
}

# --- Source effective, "indicatif", repli -----------------------------------

#' Source Sentinel-2 effective d'une methode et ce qu'il faut en dire
#'
#' `indicatif` vaut TRUE quand `calee_sur` differe de la source effective (il
#' n'existe pas de champ `validee` : decision de Pascal, 2026-11-27).
#'
#' @param methode `"fast"`, `"fordead"`, `"reconfort"` ou `"icd"`.
#' @param meta Metadonnees du dernier run (liste) ou `NULL`.
#' @return Liste : `source`, `calee_sur`, `indicatif`, `mention`, `repli`,
#'   `repli_vers` (`"sen2cor"` ou `"voie"` : changement de voie d'acquisition
#'   de RECONFORT, THEIA vers GEODES), `cause`. Un run dont les metadonnees ne
#'   disent pas la source (run ancien) est lu sur le defaut de la methode, jamais
#'   sur le choix actuel du projet.
#' @noRd
source_s2_info <- function(methode, meta = NULL) {
  defaut <- nemeton::s2_source_resoudre(methode)
  source <- .source_s2_normaliser(meta$source_s2)
  if (is.null(source) && identical(methode, "reconfort") &&
      identical(meta$source_reflectances, "sen2cor")) {
    source <- "sen2cor"
  }
  source <- source %||% defaut$source_s2
  calee <- .source_s2_normaliser(meta$calee_sur) %||% defaut$calee_sur
  indicatif <- !identical(source, calee)
  mention <- NULL
  if (indicatif) {
    m <- meta$mention_source %||% meta$mention
    if (is.null(m) || !length(m) || is.na(m[[1L]]) || !nzchar(m[[1L]])) {
      m <- nemeton::s2_source_resoudre(methode, source)$mention
    }
    if (!is.na(m)) mention <- as.character(m[[1L]])
  }
  causes <- unlist(meta$causes_repli)
  repli <- isTRUE(meta$repli_sen2cor) || length(causes) > 0L
  cause <- if (!is.null(meta$cause_repli)) meta$cause_repli else causes
  # Repli de RECONFORT sans passage par Sen2Cor : changement de voie.
  vers <- if (identical(source, "sen2cor") || isTRUE(meta$repli_sen2cor) ||
              identical(meta$source_reflectances, "sen2cor")) "sen2cor" else "voie"
  list(source = source, calee_sur = calee, indicatif = indicatif,
       mention = mention, repli = repli,
       repli_vers = if (repli) vers else NA_character_,
       cause = if (repli) paste(as.character(unlist(cause)), collapse = " ; ")
               else NA_character_)
}

# Libelle d'une source.
.source_s2_etiquette <- function(source, i18n) {
  switch(source, theia = i18n$t("s2_src_theia"),
         sen2cor = i18n$t("s2_src_sen2cor"), source)
}

#' Ligne discrete "Source : ..." d'une carte du suivi sanitaire
#'
#' Le badge "indicatif" est un avertissement (`text-bg-warning`), pas du
#' contenu IA : jamais l'ambre `bg-ia`.
#' @param info Resultat de [source_s2_info()].
#' @param i18n Objet i18n.
#' @noRd
.source_s2_ligne_ui <- function(info, i18n) {
  if (is.null(info)) return(NULL)
  badge <- if (isTRUE(info$indicatif)) {
    htmltools::tags$span(
      class = "badge text-bg-warning ms-2",
      title = info$mention %||% i18n$t("s2_indicatif_aide"),
      i18n$t("s2_indicatif"))
  }
  repli <- if (isTRUE(info$repli)) {
    cause <- .source_s2_cause_lisible(info$cause, i18n)
    htmltools::div(
      class = "small text-warning-emphasis",
      # Jamais "repli :" suivi de rien quand la cause n'est pas enregistree.
      if (nzchar(cause)) sprintf(i18n$t("s2_repli_ligne"), cause)
      else i18n$t("s2_repli_sans_cause"))
  }
  htmltools::div(
    class = "small text-muted mb-1",
    sprintf(i18n$t("s2_source_ligne"), .source_s2_libelle_lecture(info, i18n)),
    badge, repli)
}

# Nom d'une source dans les libelles de la mission 109 : le nom deja affiche par
# l'app (`s2_src_theia` = " THEIA (MAJA) ", `s2_src_sen2cor`), decision de Pascal
# du 2026-12-01.
.source_s2_nom <- function(source, i18n) .source_s2_etiquette(source, i18n)

# Libelle de la source d'une ligne. Quand la source LUE n'est pas la source
# declaree : FAST dit les deux (l'etiquette du fichier contredit son dossier,
# sans conclure a une panne), les autres methodes disent que l'autre source est
# indisponible. Sinon, le libelle habituel de la source du run.
.source_s2_libelle_lecture <- function(info, i18n) {
  if (isTRUE(info$lecture_repli) && !is.null(info$lue) && !is.null(info$declaree)) {
    cle <- if (identical(info$methode, "fast")) "s2_lue_declaree" else "s2_lue_repli"
    return(sprintf(i18n$t(cle), .source_s2_nom(info$lue, i18n),
                   .source_s2_nom(info$declaree, i18n)))
  }
  .source_s2_etiquette(info$source, i18n)
}

# --- Avertissements et erreurs du coeur ---------------------------------------

S2_CLASSES_CLES_THEIA <- c(
  "nemeton_s2_theia_refuse", "nemeton_s2_theia_sans_cles",
  "nemeton_reconfort_stac_refuse")

# Un message d'erreur ou une condition parle-t-il des cles THEIA ? La classe
# se perd a la frontiere du process enfant : on lit aussi le texte du coeur.
.source_s2_erreur_cles_theia <- function(x) {
  if (inherits(x, "condition")) {
    if (inherits(x, S2_CLASSES_CLES_THEIA)) return(TRUE)
    x <- conditionMessage(x)
  }
  txt <- paste(as.character(x %||% ""), collapse = "\n")
  grepl(paste0("needs THEIA credentials|THEIA STAC catalogue .{0,200}refused|",
               "THEIA refused the request|STAC catalogue .{0,200}refused"),
        cli::ansi_strip(txt), perl = TRUE)
}

# Message lisible d'une erreur de cles THEIA : renvoie vers Sources & parametres,
# sans pile d'appels. NULL quand l'erreur n'est pas de cette famille.
.source_s2_message_erreur <- function(x, i18n = NULL) {
  if (!.source_s2_erreur_cles_theia(x)) return(NULL)
  i18n <- i18n %||% get_i18n("fr")
  i18n$t("s2_err_cles_theia")
}

# Notifications lisibles de fin de run, deduites des metadonnees (elles
# traversent la frontiere de process, contrairement aux avertissements) : repli
# et resultat indicatif. Rend la liste des textes ; `notifier` les affiche.
.source_s2_notifications <- function(methode, info, i18n) {
  if (is.null(info)) return(character())
  out <- character()
  if (isTRUE(info$repli)) {
    cause <- .source_s2_cause_lisible(info$cause, i18n)
    out <- c(out, if (!nzchar(cause)) {
      i18n$t("s2_repli_sans_cause")
    } else if (identical(info$repli_vers, "voie")) {
      sprintf(i18n$t("s2_notif_repli_voie"), cause)
    } else {
      sprintf(i18n$t("s2_notif_repli"), cause)
    })
  }
  if (isTRUE(info$indicatif)) {
    out <- c(out, sprintf(i18n$t("s2_notif_hors_calage"),
                          toupper(methode),
                          .source_s2_etiquette(info$calee_sur, i18n),
                          .source_s2_etiquette(info$source, i18n)))
  }
  out
}

# --- Raccourcis par projet (utilises par les modules du suivi sanitaire) -------

# Metadonnees du dernier run d'une methode pour un projet : le dossier de la
# source declaree d'abord, puis celui de l'autre source (meme ordre que les
# lecteurs du coeur). Rend `list(meta, lue)` : les metadonnees (ou NULL) et la
# source du dossier ou elles ont ete lues (la source declaree sans run).
.source_s2_meta_projet <- function(methode, project, zone_id = NULL, run_id = NULL) {
  declaree <- .source_s2_declaree(methode, project_source_s2(project$metadata))
  # Mission 187 : avec un `run_id` (resultat en memoire, run affiche), la
  # recherche par run_id decide. Sans run_id, le run le PLUS RECENT de la zone
  # l'emporte, toutes sources confondues (un ancien run de la source declaree ne
  # masque pas un run frais replie sur l'autre) ; a egalite, la declaree.
  trouves <- list()
  for (s in c(declaree, .source_s2_autre(declaree))) {
    d <- .source_s2_dossier_de(project$path, methode, s)
    m <- .source_s2_meta_run(methode, d, zone_id, run_id)
    if (!is.null(m)) {
      # Le plus recent seulement pour RECONFORT et FORDEAD (qui se replient) ;
      # FAST et ICD gardent la declaree des qu'elle a un resultat.
      if (!is.null(run_id) || !methode %in% c("reconfort", "fordead")) {
        return(list(meta = m, lue = s, declaree = declaree))
      }
      trouves[[s]] <- list(meta = m, mtime = .source_s2_mtime_meta(d, zone_id))
    }
  }
  if (length(trouves)) {
    s <- names(trouves)[which.max(vapply(trouves, function(x) x$mtime, numeric(1)))]
    return(list(meta = trouves[[s]]$meta, lue = s, declaree = declaree))
  }
  list(meta = NULL, lue = declaree, declaree = declaree)
}

# Date (numerique) du plus recent fichier de metadonnees de run d'un dossier de
# source, pour la zone si elle est donnee ; 0 sans fichier.
.source_s2_mtime_meta <- function(dossier, zone_id = NULL) {
  if (is.null(dossier) || !dir.exists(dossier)) return(0)
  f <- list.files(dossier, recursive = TRUE, full.names = TRUE,
                  pattern = "^(run_meta|meta|app_source_s2_fast|reconfort_run_.*)\\.json$")
  if (!is.null(zone_id)) {
    f <- f[grepl(sprintf("(zone_?|z)%s([^0-9]|$)", zone_id), f)]
  }
  if (!length(f)) return(0)
  max(as.numeric(file.mtime(f)))
}

# Info d'affichage d'une methode pour un projet (liste de `source_s2_info()`),
# plus `declaree`, `lue` et `lecture_repli` (la source lue n'est pas la source
# declaree). `lecture` : ce que le lecteur du coeur a dit du resultat affiche
# (`.source_s2_lecture()`) ; elle prime sur le dossier ou les metadonnees ont ete
# trouvees. Une source lue inconnue (ancien emplacement) ne fait pas un repli.
.source_s2_info_projet <- function(methode, project, zone_id = NULL,
                                   lecture = NULL, run_id = NULL) {
  m <- .source_s2_meta_projet(methode, project, zone_id, run_id)
  info <- source_s2_info(methode, m$meta)
  lue <- m$lue
  repli <- !identical(m$lue, m$declaree)
  if (!is.null(lecture)) {
    lue <- if (is.na(lecture$source)) m$declaree else lecture$source
    repli <- isTRUE(lecture$repli)
    # Mission 187 : sans metadonnees de run qui disent la source, l'etiquette
    # suit la source LUE (celle de la carte), pas le defaut de la methode.
    if (!is.na(lecture$source) && is.null(.source_s2_normaliser(m$meta$source_s2))) {
      info$source <- lecture$source
      info$indicatif <- !identical(lecture$source, info$calee_sur)
      info$mention <- if (info$indicatif) {
        mm <- nemeton::s2_source_resoudre(methode, lecture$source)$mention
        if (length(mm) && !is.na(mm[[1L]])) as.character(mm[[1L]]) else NULL
      }
    }
  }
  info$declaree <- m$declaree
  info$lue <- lue
  info$lecture_repli <- repli
  info$methode <- methode
  info
}

# Ce que le lecteur du coeur dit d'un resultat : attributs `source_s2` (source
# lue, NA si inconnue) et `source_s2_repli` (TRUE si ce n'est pas la source
# demandee). NULL quand le resultat n'est pas etiquete.
.source_s2_lecture <- function(x) {
  if (is.null(x)) return(NULL)
  src <- attr(x, "source_s2", exact = TRUE)
  repli <- attr(x, "source_s2_repli", exact = TRUE)
  if (is.null(src) && is.null(repli)) return(NULL)
  list(source = if (is.null(src) || length(src) != 1L) NA_character_
                else as.character(src),
       repli = isTRUE(repli))
}

# Choix de source du projet (`metadata$source_s2`) lu dans `metadata.json`, pour
# les services qui n'ont que le chemin du projet. NULL sans fichier ni choix.
.source_s2_choix_projet <- function(project_path) {
  if (is.null(project_path) || length(project_path) != 1L || is.na(project_path)) {
    return(NULL)
  }
  project_source_s2(.source_s2_lire_json(file.path(project_path, "metadata.json")))
}

# Un dossier de bandes Sentinel-2 porte-t-il au moins une scene ?
.source_s2_a_des_scenes <- function(dossier) {
  !is.null(dossier) && dir.exists(dossier) &&
    length(list.dirs(dossier, recursive = FALSE)) > 0L
}

# Cache de bandes FAST a lire, pour les cartes calculees depuis les bandes : celui
# de la source declaree s'il porte des scenes, sinon celui de l'autre source (un
# run THEIA replie sur Sen2Cor a range ses bandes dans `sentinel2_sen2cor`).
# Rend `list(source, dossier, declaree, repli)` ou NULL sans bandes. Le choix
# d'une ENTREE de calcul, pas un test pose devant un lecteur du coeur ; lecture
# seule, aucun dossier cree.
.source_s2_fast_bandes <- function(project_path, choix = NULL) {
  declaree <- .source_s2_declaree("fast", choix)
  for (s in c(declaree, .source_s2_autre(declaree))) {
    d <- .source_s2_dossier_de(project_path, "fast", s)
    if (.source_s2_a_des_scenes(d)) {
      return(list(source = s, dossier = d, declaree = declaree,
                  repli = !identical(s, declaree)))
    }
  }
  NULL
}

# Mission 187 : un graphique lit la MEME source Sentinel-2 que la carte affichee.
# Source de la carte : la source LUE d'apres le coeur (`lecture`, voir
# `.source_s2_lecture()`), a defaut la source declaree.
.source_s2_de_carte <- function(declaree, lecture = NULL) {
  s <- if (is.null(lecture)) NA_character_ else lecture$source
  if (length(s) != 1L || is.na(s)) declaree else as.character(s)
}

# La serie lue est-elle de la source de la carte ? Une source de serie inconnue
# (resultat non etiquete) ne contredit pas la carte. Jamais de bascule : une
# serie d'une autre source est refusee, pas affichee.
.source_s2_serie_conforme <- function(lecture_serie, source_carte) {
  s <- if (is.null(lecture_serie)) NA_character_ else lecture_serie$source
  length(s) != 1L || is.na(s) || identical(as.character(s), source_carte)
}

# Message "pas de serie pour la source X" (aucune bascule sur l'autre source).
.source_s2_message_pas_de_serie <- function(source, i18n) {
  sprintf(i18n$t("s2_pas_de_serie"), .source_s2_nom(source, i18n))
}

# Bandes FAST d'UNE source donnee, sans repli sur l'autre : `list(source,
# dossier)` ou NULL si ce cache ne porte aucune scene. Lecture seule.
.source_s2_bandes_de_source <- function(project_path, source) {
  d <- .source_s2_dossier_de(project_path, "fast", source)
  if (.source_s2_a_des_scenes(d)) list(source = source, dossier = d) else NULL
}

# Lecture (au sens de `.source_s2_lecture()`) d'un cache de bandes FAST : la
# source des bandes lues, `repli` si ce n'est pas la source declaree.
.source_s2_lecture_bandes <- function(bandes) {
  if (is.null(bandes)) return(NULL)
  list(source = bandes$source, repli = isTRUE(bandes$repli))
}

# Ce que le coeur dit du masque FAST `fast_alert_<run_id>.tif` produit : lecture
# du masque (sans zone ni connexion) sur la source declaree, puis l'autre. Le tag
# GeoTIFF du fichier prime sur son dossier : un fichier etiquete autrement que la
# source declaree est signale `repli`. NULL si rien n'est lisible.
.source_s2_lecture_masque_fast <- function(project_path, zone_id, mask_path,
                                           choix = NULL) {
  rid <- sub("^fast_alert_(.+)\\.tif$", "\\1", basename(mask_path))
  if (identical(rid, basename(mask_path))) rid <- NULL
  declaree <- .source_s2_declaree("fast", choix)
  r <- tryCatch(
    .s2_avec_dossiers(nemeton::read_fast_alert_mask(
      NULL, as.integer(zone_id), run_id = rid,
      cache_dir = .source_s2_dossier_de(project_path, "fast_alert_mask", declaree),
      apply_zone_mask = FALSE, source_s2 = declaree)),
    error = function(e) NULL)
  .source_s2_lecture(r)
}

# Notifications de fin de run pour un projet.
.source_s2_notifier_projet <- function(methode, project, zone_id, i18n) {
  m <- .source_s2_meta_projet(methode, project, zone_id)
  if (is.null(m$meta)) return(invisible(character()))
  msgs <- .source_s2_notifications(methode, source_s2_info(methode, m$meta), i18n)
  for (x in msgs) shiny::showNotification(x, type = "warning", duration = 12)
  invisible(msgs)
}

# --- Migration a l'ouverture du projet (mission 109) ---------------------------
#
# Une fois par projet ouvert (pas a chaque reaffectation de `current_project`),
# l'app appelle `nemeton::s2_migrer_dossiers_source()`. Rien n'est supprime ; le
# coeur saute les dossiers occupes ; le marqueur du coeur rend les appels
# suivants sans effet. Si la migration n'aboutit pas (pas de marqueur), l'etat du
# projet est "incomplet" (ou "erreur", "occupe") : avertissement persistant et
# lancements desactives, jamais d'ecriture dans l'ancienne disposition.

# Journal lisible de la migration, relatif au projet.
S2_JOURNAL_MIGRATION <- "cache/layers/migration_source_s2_journal.json"

# Actions du journal qui empechent le coeur d'ecrire son marqueur.
S2_ACTIONS_PROBLEME <- c("conflit", "occupe", "lien", "echec")

# Actions laissees en place sans bloquer le marqueur : a dire, pas a bloquer.
S2_ACTIONS_RESTES <- c("inconnu", "doublon")

# Source du dernier ingest FAST, lue dans le temoin de l'app (ancien emplacement
# `sentinel2`, ou `sentinel2_theia` d'avant la mission 108) : le coeur ne peut
# pas la deviner pour les caches FAST dont les fichiers ne la portent pas.
.source_s2_source_fast_ancienne <- function(couches) {
  for (d in c("sentinel2", "sentinel2_theia")) {
    t <- .source_s2_lire_json(file.path(couches, d, "app_source_s2_fast.json"))
    s <- .source_s2_normaliser(t$source_s2)
    if (!is.null(s)) return(s)
  }
  NULL
}

# Ajoute `j` au journal lisible `f` : les lignes deja ecrites (mission 109 ou
# ouvertures precedentes) restent, celles de cette ouverture s'y ajoutent. Un
# journal existant illisible n'est jamais remplace (l'ecriture echoue).
.source_s2_journal_ajouter <- function(f, j) {
  avant <- if (file.exists(f)) jsonlite::read_json(f, simplifyVector = TRUE) else NULL
  if (!is.null(avant) && !is.data.frame(avant) && length(avant) > 0L) {
    stop("journal illisible")
  }
  tout <- if (!is.data.frame(avant) || !nrow(avant)) j else {
    cols <- union(names(avant), names(j))
    for (k in setdiff(cols, names(avant))) avant[[k]] <- NA
    for (k in setdiff(cols, names(j))) j[[k]] <- NA
    rbind(avant[, cols, drop = FALSE], j[, cols, drop = FALSE])
  }
  jsonlite::write_json(tout, f, pretty = TRUE, na = "null", auto_unbox = TRUE)
  invisible(f)
}

# Migre un projet. Rend `list(etat, n_renomme, n_fusionne, problemes,
# chemin_journal, erreur)` ; `etat` : "ok" (marqueur du coeur present),
# "incomplet" (au moins une ligne conflit / occupe / lien / echec) ou "erreur".
.source_s2_migrer_projet <- function(project_path) {
  res <- list(etat = "erreur", n_renomme = 0L, n_fusionne = 0L, n_restes = 0L,
              problemes = stats::setNames(integer(length(S2_ACTIONS_PROBLEME)),
                                          S2_ACTIONS_PROBLEME),
              chemin_journal = NA_character_, erreur = NA_character_)
  couches <- .source_s2_couches(project_path)
  if (is.null(couches)) return(res)
  # Dossier non inscriptible : migration reportee, pas une erreur. La lecture se
  # fait a l'ancien emplacement (`.source_s2_dossier_de()`).
  cible <- if (dir.exists(couches)) couches else project_path
  if (dir.exists(cible) && file.access(cible, 2L) != 0L) {
    res$etat <- "lecture_seule"
    return(res)
  }
  tryCatch({
    # `cache/layers` n'est pas un dossier de source : le creer ne fausse rien, et
    # un projet neuf recoit son marqueur comme les autres.
    if (!dir.exists(couches)) dir.create(couches, recursive = TRUE,
                                         showWarnings = FALSE)
    j <- .s2_avec_dossiers(nemeton::s2_migrer_dossiers_source(
      couches, source_fast = .source_s2_source_fast_ancienne(couches),
      force = TRUE))
    nouvelles <- !isTRUE(attr(j, "deja_fait"))
    # Mission 189 : puis un dossier par methode, par la fonction du coeur (un
    # deplacement, jamais une copie, journal reprenable). Seulement une fois la
    # migration par source achevee (le coeur la exige).
    if (identical(nemeton::s2_disposition_projet(couches), "par_source")) {
      jm <- .s2_avec_dossiers(nemeton::s2_migrer_dossiers_methode(couches))
      if (!isTRUE(attr(jm, "deja_fait")) && nrow(jm) > 0L) {
        cols <- intersect(names(jm), names(j))
        j <- rbind(j[, cols, drop = FALSE], jm[, cols, drop = FALSE])
        nouvelles <- TRUE
      }
    }
    act <- as.character(j$action)
    res$n_renomme <- sum(act == "renomme")
    res$n_fusionne <- sum(act == "fusionne")
    for (a in S2_ACTIONS_PROBLEME) res$problemes[[a]] <- sum(act == a)
    # Dossiers en conflit : leur ancien contenu reste sur le disque, non affiche.
    cf <- unique(as.character(j$de)[act == "conflit"])
    res$conflits <- vapply(cf, function(x) {
      pre <- paste0(normalizePath(project_path, mustWork = FALSE), "/")
      if (startsWith(x, pre)) substring(x, nchar(pre) + 1L) else x
    }, character(1), USE.NAMES = FALSE)
    # Lignes `inconnu` / `doublon` : laissees en place par le coeur, elles ne
    # bloquent rien mais sont dites (decision de Pascal du 2026-12-01).
    res$n_restes <- length(unique(as.character(j$de)[act %in% S2_ACTIONS_RESTES]))
    if (nrow(j) > 0L && nouvelles) {
      f <- file.path(project_path, S2_JOURNAL_MIGRATION)
      ok <- tryCatch({
        .source_s2_journal_ajouter(f, j)
        TRUE
      }, error = function(e) FALSE)
      if (ok) res$chemin_journal <- S2_JOURNAL_MIGRATION
    }
    res$etat <- if (identical(nemeton::s2_disposition_methode(couches),
                              "par_methode")) "ok" else "incomplet"
  }, error = function(e) {
    res$etat <<- "erreur"
    res$erreur <<- conditionMessage(e)
  })
  res
}

# Les lancements du suivi sanitaire sont-ils interdits pour cet etat ?
.source_s2_lancement_bloque <- function(migration) {
  # lecture_seule (mission 193) : aucun calcul ne pourrait s'ecrire dans un
  # projet non inscriptible, le message le dit deja.
  !is.null(migration) &&
    migration$etat %in% c("incomplet", "erreur", "occupe", "lecture_seule")
}

# Toast de resume : dossiers renommes ou fusionnes, et dossiers laisses en place
# (`inconnu` / `doublon`) avec le chemin du journal. NULL s'il n'y a rien a dire.
.source_s2_migration_resume <- function(res, i18n) {
  if (is.null(res) || !res$etat %in% c("ok", "incomplet")) return(NULL)
  restes <- as.integer(res$n_restes %||% 0L)
  out <- character(0)
  if ((res$n_renomme + res$n_fusionne) > 0L) {
    out <- sprintf(i18n$t("s2_mig_resume"), res$n_renomme, res$n_fusionne)
  }
  if (restes > 0L) {
    chemin <- if (is.na(res$chemin_journal %||% NA_character_)) {
      i18n$t("s2_mig_sans_journal")
    } else res$chemin_journal
    out <- c(out, sprintf(i18n$t("s2_mig_restes"), restes, chemin))
  }
  if (!length(out)) NULL else paste(out, collapse = " ")
}

# Le resume merite-t-il un avertissement (dossiers laisses en place) ?
.source_s2_migration_resume_avertit <- function(res) {
  as.integer(res$n_restes %||% 0L) > 0L
}

# Avertissement (persistant) quand la migration n'a pas abouti : un resume et le
# chemin du journal relatif au projet.
.source_s2_migration_avertissement <- function(res, i18n) {
  if (identical(res$etat, "lecture_seule")) return(i18n$t("s2_mig_lecture_seule"))
  if (!.source_s2_lancement_bloque(res)) return(NULL)
  if (identical(res$etat, "occupe")) return(i18n$t("s2_mig_occupe"))
  if (identical(res$etat, "erreur")) {
    return(sprintf(i18n$t("s2_mig_erreur"), res$erreur %||% ""))
  }
  p <- res$problemes
  chemin <- if (is.na(res$chemin_journal %||% NA_character_)) {
    i18n$t("s2_mig_sans_journal")
  } else res$chemin_journal
  msg <- sprintf(i18n$t("s2_mig_incomplete"), p[["conflit"]], p[["occupe"]],
                 p[["lien"]], p[["echec"]], chemin)
  # Mission 189 : en cas de conflit, l'ancien contenu reste sur le disque, non
  # affiche ; on nomme le dossier.
  if (length(res$conflits)) {
    msg <- paste(msg, sprintf(i18n$t("s2_mig_conflit_reste"),
                              paste(res$conflits, collapse = ", ")))
  }
  msg
}

# Branche la migration a l'ouverture du projet. `migrer` et `vivants` sont
# injectables pour les tests. Une fois par projet OUVERT : la reaffectation de
# `current_project` (rechargement des UGF, des indicateurs...) ne relance rien ;
# fermer le projet puis le rouvrir relance (c'est le moyen de retenter une
# migration incomplete).
# Migration remise a plus tard (etat `occupe`, une methode tourne) : l'app
# surveille les moteurs toutes les `intervalle_ms` et retente d'elle-meme, UNE
# fois, des qu'aucun ne vit plus (decision de Pascal du 2026-12-01). Jamais deux
# tentatives a la fois, jamais pendant qu'une methode tourne.
.source_s2_observer_ouverture <- function(app_state, migrer = .source_s2_migrer_projet,
                                          vivants = .source_s2_moteurs_vivants,
                                          intervalle_ms = 5000) {
  derniere <- NULL
  en_cours <- FALSE
  chemin_r <- shiny::reactive({
    proj <- app_state$current_project
    if (is.null(proj)) NULL else proj$path
  })

  # Une tentative : lecture seule, methode vivante (-> occupe) ou migration.
  tenter <- function(chemin) {
    if (en_cours) return(invisible(NULL))
    en_cours <<- TRUE
    on.exit(en_cours <<- FALSE, add = TRUE)
    shiny::isolate({
      i18n <- get_i18n(app_state$language %||% "fr")
      res <- if (isTRUE(app_state$readonly)) {
        list(etat = "lecture_seule")
      } else if (length(vivants(chemin))) {
        list(etat = "occupe")
      } else {
        migrer(chemin)
      }
      res$path <- chemin
      app_state$source_s2_migration <- res
      m <- .source_s2_migration_resume(res, i18n)
      if (!is.null(m)) {
        shiny::showNotification(
          m, duration = 10,
          type = if (.source_s2_migration_resume_avertit(res)) "warning" else "message")
      }
      w <- .source_s2_migration_avertissement(res, i18n)
      if (!is.null(w)) {
        shiny::showNotification(w, id = "s2_migration_avertissement",
                                type = "warning", duration = NULL)
      } else {
        shiny::removeNotification("s2_migration_avertissement")
      }
    })
    invisible(NULL)
  }

  # Evenement : le CHEMIN du projet (pas tout `current_project`). Le memo `derniere`
  # garde la regle " une fois par projet ouvert " meme si le chemin est relu.
  shiny::observeEvent(chemin_r(), {
    chemin <- chemin_r()
    if (is.null(chemin) || length(chemin) != 1L || is.na(chemin) || !nzchar(chemin)) {
      derniere <<- NULL
      shiny::isolate(app_state$source_s2_migration <- NULL)
      return()
    }
    if (identical(derniere, chemin)) return()
    derniere <<- chemin
    tenter(chemin)
  }, ignoreNULL = FALSE)

  # Attente de la fin de la methode : le minuteur ne bat que tant que l'etat du
  # projet ouvert est `occupe`.
  attente_r <- shiny::reactive({
    m <- app_state$source_s2_migration
    if (!identical(m$etat, "occupe")) return(NULL)
    shiny::invalidateLater(intervalle_ms)
    Sys.time()
  })
  shiny::observeEvent(attente_r(), {
    m <- shiny::isolate(app_state$source_s2_migration)
    chemin <- m$path
    if (!identical(m$etat, "occupe") || !identical(chemin, derniere)) return()
    if (length(vivants(chemin))) return()      # la methode tourne encore
    tenter(chemin)
  })
}

# --- RECONFORT : un resultat existe-t-il deja ? ----------------------------------

# Resultats deja calcules pour une zone, une annee et une source : celui de la
# source demandee, et seulement s'il n'y en a pas, celui de l'autre source. Le
# coeur ne se replie pas ici (`reconfort_resultat_existant()` decide d'un
# recalcul). `meme` / `autre` : data.frame d'une ligne ou NULL.
.reconfort_existant <- function(project_path, zone_id, s2_year, source) {
  cd <- .reconfort_cache_dir_coeur(project_path)
  if (is.null(cd)) return(list(meme = NULL, autre = NULL))
  lire <- function(src) tryCatch(
    .s2_avec_dossiers(nemeton::reconfort_resultat_existant(
      cd, zone_id = zone_id, s2_year = s2_year, source_s2 = src)),
    error = function(e) {
      cli::cli_alert_warning("reconfort_resultat_existant failed: {conditionMessage(e)}")
      NULL
    })
  meme <- lire(source)
  list(meme = meme,
       autre = if (is.null(meme)) lire(.source_s2_autre(source)) else NULL)
}
