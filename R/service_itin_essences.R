# Essence des UGF pour les itineraires (mission 413). Trois provenances, dans
# cet ordre : le choix de l'utilisateur (a la main, ou proposition de la carte
# confirmee), une colonne `essence` deja portee par les UGF, la BD Foret du
# cache. La carte des essences propose seulement. Rien n'est telecharge, aucun
# indicateur n'est modifie ; la conversion en code ESPAR est celle du coeur.

.itin_essences_fichier <- function(project_path) {
  file.path(project_path, "data", "itin_essences.json")
}

# Choix gardes avec le projet : liste nommee ug_id -> list(espar, origine).
.itin_essences_lire <- function(project_path) {
  if (is.null(project_path) || !nzchar(project_path)) return(list())
  f <- .itin_essences_fichier(project_path)
  if (!file.exists(f)) return(list())
  x <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) {
    cli::cli_warn("Unreadable species choices file {.path {f}}: {conditionMessage(e)}")
    NULL
  })
  if (is.list(x)) x else list()
}

# `espar = NULL` retire le choix. TRUE si le fichier a ete ecrit.
.itin_essences_ecrire <- function(project_path, ids, espar, origine = "choix") {
  if (is.null(project_path) || !dir.exists(project_path) || !length(ids)) return(FALSE)
  f <- .itin_essences_fichier(project_path)
  x <- .itin_essences_lire(project_path)
  # Fichier present mais illisible : on le met de cote plutot que de l'ecraser.
  if (!length(x) && file.exists(f) &&
      !isTRUE(tryCatch(jsonlite::validate(paste(readLines(f, warn = FALSE), collapse = "\n")),
                       error = function(e) FALSE))) {
    file.copy(f, paste0(f, ".illisible"), overwrite = TRUE)
  }
  for (id in as.character(ids)) {
    x[[id]] <- if (is.null(espar)) NULL else list(espar = espar, origine = origine)
  }
  tryCatch({
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    tmp <- paste0(f, ".tmp")
    jsonlite::write_json(if (length(x)) x else stats::setNames(list(), character()),
                         tmp, auto_unbox = TRUE, pretty = TRUE)
    file.rename(tmp, f)
  }, error = function(e) {
    cli::cli_warn("Species choices not saved: {conditionMessage(e)}")
    FALSE
  })
}

.itin_espar <- function(libelles, ser) {
  if (!length(libelles)) return(character())
  tryCatch(
    suppressMessages(as.character(nemeton::resoudre_espar_bdforet(libelles, ser = ser))),
    error = function(e) {
      cli::cli_warn("Species resolution to ESPAR failed: {conditionMessage(e)}")
      rep(NA_character_, length(libelles))
    })
}

# Codes ESPAR possibles pour une classe de la carte : celui du coeur s'il en
# donne un ; sinon les especes IFN dont le nom commence par l'une des essences
# reunies (« Sapin ou epicea ») : l'utilisateur tranche.
.itin_essence_candidats <- function(libelle, ser = NA_character_,
                                    noms = .itin_essences_noms()) {
  if (is.na(libelle) || !nzchar(libelle)) return(character())
  code <- .itin_espar(libelle, ser)
  if (length(code) == 1L && !is.na(code)) return(code)
  parties <- tolower(trimws(strsplit(libelle, " ou |, ")[[1]]))
  unique(unlist(lapply(parties, function(p) {
    names(noms)[startsWith(tolower(noms), p)]
  })))
}

# Dans chaque UGF, le groupe de polygones qui couvre la plus grande surface :
# data.frame(i, groupe, part), une ligne par UGF couverte.
.itin_dominant <- function(couche, groupes, ugf) {
  ugf <- sf::st_make_valid(sf::st_transform(sf::st_geometry(ugf), 2154))
  couche <- sf::st_zm(couche, drop = TRUE, what = "ZM")
  couche <- sf::st_make_valid(sf::st_transform(sf::st_geometry(couche), 2154))
  touche <- sf::st_intersects(ugf, couche)
  lapply(seq_along(ugf), function(i) {
    j <- touche[[i]]
    if (!length(j)) return(NULL)
    aires <- vapply(j, function(k) {
      sum(as.numeric(sf::st_area(suppressWarnings(sf::st_intersection(couche[k], ugf[i])))))
    }, numeric(1))
    par_groupe <- tapply(aires, groupes(j, i), sum)
    if (!length(par_groupe) || max(par_groupe) <= 0) return(NULL)
    list(groupe = names(par_groupe)[which.max(par_groupe)],
         part = min(1, max(par_groupe) / as.numeric(sf::st_area(ugf[i]))))
  })
}

.itin_bdforet_fichier <- function(project_path) {
  .itin_premier_fichier(file.path(project_path, "cache", "layers"), "bdforet.gpkg")
}

# Par UGF : list(espar, part). Un libelle generique (« Feuillus », « Mixte »)
# forme son propre groupe : s'il domine, l'UGF n'a pas d'essence.
.itin_essences_bdforet <- function(fichier, ugf, ser) {
  tryCatch({
    bd <- sf::st_read(fichier, quiet = TRUE)
    col <- intersect(c("essence", "tfv", "lib_fv", "libelle"), tolower(names(bd)))[1]
    if (is.na(col) || !nrow(bd)) return(NULL)
    libelles <- as.character(bd[[names(bd)[match(col, tolower(names(bd)))]]])
    codes <- function(j, i) {
      code <- .itin_espar(libelles[j], ser[i])
      ifelse(is.na(code), paste0("~", libelles[j]), code)
    }
    lapply(.itin_dominant(bd, codes, ugf), function(d) {
      if (is.null(d) || startsWith(d$groupe, "~")) list(espar = NA_character_, part = NA_real_)
      else list(espar = d$groupe, part = d$part)
    })
  }, error = function(e) {
    cli::cli_warn("BD For\u00eat species unavailable: {conditionMessage(e)}")
    NULL
  })
}

# Carte des essences (la plus recente), si elle existe.
.itin_carte_fichier <- function(project_path) {
  d <- file.path(project_path, "cache", "evenements", "aef", "essences")
  f <- sort(list.files(d, "^essences_[0-9]{4}_polygones\\.gpkg$", full.names = TRUE),
            decreasing = TRUE)
  if (length(f)) f[1] else NULL
}

# Par UGF : list(label, part) de la classe dominante de la carte.
.itin_essences_carte <- function(fichier, ugf) {
  tryCatch({
    x <- sf::st_read(fichier, quiet = TRUE)
    if (!"essence" %in% names(x) || !nrow(x)) return(NULL)
    libelles <- as.character(x$essence)
    lapply(.itin_dominant(x, function(j, i) libelles[j], ugf), function(d) {
      if (is.null(d)) list(label = NA_character_, part = NA_real_)
      else list(label = d$groupe, part = d$part)
    })
  }, error = function(e) {
    cli::cli_warn("Species map unavailable: {conditionMessage(e)}")
    NULL
  })
}

# Essence retenue par UGF. `bd` et `carte` peuvent venir du cache du projet.
.itin_essences_resoudre <- function(project_path, unites, geom,
                                    bd = NULL, carte = NULL) {
  n <- nrow(unites)
  e <- data.frame(unit_id = unites$unit_id, essence = rep(NA_character_, n),
                  source = rep(NA_character_, n), part = rep(NA_real_, n),
                  carte_label = rep(NA_character_, n), carte_part = rep(NA_real_, n))
  e$carte_codes <- rep(list(character()), n)
  ser <- if ("ser" %in% names(unites)) unites$ser else rep(NA_character_, n)
  a_disque <- !is.null(project_path) && nzchar(project_path) && dir.exists(project_path)
  if (a_disque && !is.null(geom)) {
    if (is.null(bd)) {
      f <- .itin_bdforet_fichier(project_path)
      if (!is.null(f)) bd <- .itin_essences_bdforet(f, geom, ser)
    }
    if (is.null(carte)) {
      f <- .itin_carte_fichier(project_path)
      if (!is.null(f)) carte <- .itin_essences_carte(f, geom)
    }
  }
  poser <- function(i, code, source) {
    e$essence[i] <<- code
    e$source[i] <<- source
  }
  noms <- .itin_essences_noms()
  choix <- if (a_disque) .itin_essences_lire(project_path) else list()
  for (i in seq_len(n)) {
    if (length(bd) == n && !is.na(bd[[i]]$espar)) {
      poser(i, bd[[i]]$espar, "bdforet")
      e$part[i] <- bd[[i]]$part
    }
    if ("essence" %in% names(unites) && !is.na(unites$essence[i]) &&
        nzchar(unites$essence[i])) {
      poser(i, unites$essence[i], "projet")
      e$part[i] <- NA_real_
    }
    c0 <- choix[[e$unit_id[i]]]
    if (!is.null(c0$espar)) {
      poser(i, c0$espar, if (identical(c0$origine, "carte")) "carte" else "choix")
      e$part[i] <- NA_real_
    }
    if (length(carte) == n && !is.na(carte[[i]]$label)) {
      e$carte_label[i] <- carte[[i]]$label
      e$carte_part[i] <- carte[[i]]$part
      e$carte_codes[[i]] <- .itin_essence_candidats(carte[[i]]$label, ser[i], noms)
    }
  }
  e
}
