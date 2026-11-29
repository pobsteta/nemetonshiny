# Service des prix du bois sur pied de P4 (mission 119), hors Shiny.
#
# Aucune logique metier : les prix de reference viennent du coeur
# (`nemeton::p4_prix_reference()`, `nemeton::p4_prix_par_essence()`), ce service
# assemble le tableau des essences du projet, remplit les cases vides et lit /
# ecrit `metadata$p4_parametres$prix`. Un prix n'est jamais applique d'office :
# une essence sans reference reste vide.

#' Origin keys stored in the project (language-neutral)
#' @noRd
.P4_PRIX_SOURCES <- c("foret_privee", "foret_publique", "saisi")

#' Species codes of a project, as handed to P4
#'
#' The `species` column of the indicators table (the one P4 reads), else the one
#' of the parcels.
#' @param project A project list.
#' @return Sorted unique character vector (possibly empty).
#' @noRd
p4_prix_essences_projet <- function(project) {
  for (nom in c("indicators_sf", "parcels")) {
    x <- project[[nom]]
    if (is.data.frame(x) && "species" %in% names(x)) {
      v <- unique(as.character(x$species))
      v <- v[!is.na(v) & nzchar(v)]
      if (length(v)) return(sort(v))
    }
  }
  character(0)
}

#' Correspondence table source key -> P4 code (shipped by the core)
#' @noRd
.p4_prix_correspondance <- function() {
  f <- system.file("extdata", "p4_prix_essences.csv", package = "nemeton")
  if (!nzchar(f)) return(data.frame(essence = character(0), code_p4 = character(0),
                                    stringsAsFactors = FALSE))
  utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character",
                  encoding = "UTF-8")
}

#' Reference rows of a forest type, with the P4 code of each row
#' @noRd
.p4_prix_ref_codes <- function(foret) {
  ref <- nemeton::p4_prix_reference(foret)
  cor <- .p4_prix_correspondance()
  m <- merge(ref, cor[, c("essence", "code_p4")], by = "essence")
  m[order(m$code_p4, m$categorie), , drop = FALSE]
}

#' Categories of the public forest that exist for a species code
#'
#' `total` first, then the diameter classes as the source gives them.
#' @param code P4 species code.
#' @return Character vector (empty when the code has no ONF price).
#' @noRd
p4_prix_categories_onf <- function(code) {
  m <- .p4_prix_ref_codes("publique")
  cat <- m$categorie[m$code_p4 %in% code]
  cat <- unique(cat)
  c(intersect("total", cat), setdiff(cat, "total"))
}

#' All ONF categories offered by the selector
#'
#' The union over the project species (a category is applied only to the species
#' that have it).
#' @param codes Species codes of the project.
#' @noRd
p4_prix_categories_onf_projet <- function(codes) {
  out <- unique(unlist(lapply(codes, p4_prix_categories_onf)))
  if (is.null(out)) out <- character(0)
  c(intersect("total", out), setdiff(out, "total"))
}

#' Empty price table of a project
#'
#' One row per species code: `code`, `libelle`, `prix` (numeric, `NA` = to
#' enter), `source` (`"foret_privee"`, `"foret_publique"`, `"saisi"` or `NA`),
#' `categorie` and `annee`. `libelle` comes from the core's reference table
#' (the code when it has none).
#' @noRd
p4_prix_table_vide <- function(codes) {
  cor <- .p4_prix_correspondance()
  ref <- nemeton::p4_prix_reference()
  lib <- vapply(codes, function(cd) {
    ess <- cor$essence[cor$code_p4 == cd]
    l <- ref$libelle_fr[ref$essence %in% ess]
    if (length(l)) l[1L] else cd
  }, character(1))
  data.frame(code = as.character(codes), libelle = unname(lib),
             prix = rep(NA_real_, length(codes)),
             source = rep(NA_character_, length(codes)),
             categorie = rep(NA_character_, length(codes)),
             annee = rep(NA_integer_, length(codes)),
             stringsAsFactors = FALSE)
}

#' Read the prices stored in a project
#'
#' A project without prices gives the empty table. The stored origin is kept;
#' a price without trace is read as entered by hand (`"saisi"`).
#' @param project A project list.
#' @param codes Species codes (default: those of the project).
#' @noRd
p4_prix_lire <- function(project, codes = p4_prix_essences_projet(project)) {
  t <- p4_prix_table_vide(codes)
  prix <- project$metadata$p4_parametres$prix
  par <- prix$par_essence
  if (!length(par)) return(t)
  org <- prix$origine
  for (i in seq_len(nrow(t))) {
    v <- suppressWarnings(as.numeric(par[[t$code[i]]] %||% NA))
    if (length(v) != 1L || is.na(v)) next
    o <- org[[t$code[i]]]
    s <- as.character(o$source %||% "saisi")
    if (!s %in% .P4_PRIX_SOURCES) s <- "saisi"
    t$prix[i] <- v
    t$source[i] <- s
    t$categorie[i] <- if (s == "saisi") NA_character_ else as.character(o$categorie %||% NA)
    t$annee[i] <- if (s == "saisi") NA_integer_ else suppressWarnings(as.integer(o$annee %||% NA))
  }
  t
}

#' Take the values typed on screen into the table
#'
#' A price that differs from the one held becomes `"saisi"` (no category, no
#' year); an emptied case loses its origin.
#' @param table Table of [p4_prix_table_vide()].
#' @param valeurs Numeric vector aligned on `table$code` (typed values).
#' @noRd
p4_prix_synchroniser <- function(table, valeurs) {
  valeurs <- suppressWarnings(as.numeric(valeurs))
  stopifnot(length(valeurs) == nrow(table))
  for (i in seq_len(nrow(table))) {
    v <- valeurs[i]
    if (is.na(v)) {
      table$prix[i] <- NA_real_
      table$source[i] <- table$categorie[i] <- NA_character_
      table$annee[i] <- NA_integer_
    } else if (is.na(table$prix[i]) || !isTRUE(all.equal(v, table$prix[i]))) {
      table$prix[i] <- v
      table$source[i] <- "saisi"
      table$categorie[i] <- NA_character_
      table$annee[i] <- NA_integer_
    }
  }
  table
}

#' Fill the empty cases from the core's reference (never an entered price)
#'
#' @param table Table of [p4_prix_table_vide()] (already synchronised).
#' @param foret `"privee"` or `"publique"`.
#' @param categorie Category for the public forest (`"total"` by default); a
#'   species without that category stays empty.
#' @return The table; attribute `remplies` = codes just filled.
#' @noRd
p4_prix_preremplir <- function(table, foret = c("privee", "publique"),
                               categorie = "total") {
  foret <- match.arg(foret)
  cat <- if (foret == "privee") "moyenne" else (categorie %||% "total")
  ref <- tryCatch(nemeton::p4_prix_par_essence(foret, categorie = cat),
                  error = function(e) numeric(0))
  lignes <- .p4_prix_ref_codes(foret)
  lignes <- lignes[lignes$categorie == cat, , drop = FALSE]
  remplies <- character(0)
  for (i in which(is.na(table$prix))) {
    cd <- table$code[i]
    if (!cd %in% names(ref)) next
    table$prix[i] <- unname(ref[[cd]])
    table$source[i] <- if (foret == "privee") "foret_privee" else "foret_publique"
    table$categorie[i] <- cat
    table$annee[i] <- lignes$annee_prix[match(cd, lignes$code_p4)]
    remplies <- c(remplies, cd)
  }
  attr(table, "remplies") <- remplies
  table
}

#' Sources and licences shown under the table
#'
#' Read from the core's reference table (`source`, `licence`, `url`).
#' @return A data.frame, one row per forest type (`foret`, `source`,
#'   `licence`, `url`, `annee`).
#' @noRd
p4_prix_sources <- function() {
  ref <- nemeton::p4_prix_reference()
  do.call(rbind, lapply(c("privee", "publique"), function(f) {
    r <- ref[ref$foret == f, , drop = FALSE][1L, ]
    data.frame(foret = f, source = r$source, licence = r$licence, url = r$url,
               annee = r$annee_prix, stringsAsFactors = FALSE)
  }))
}

#' Format stored in `metadata$p4_parametres$prix`
#'
#' `provisoire = TRUE`, `par_essence` (code -> EUR per m3) and `origine` (code
#' -> `source`, `categorie`, `annee`; entered prices carry `source = "saisi"`
#' only). `NULL` when no price is set.
#' @noRd
p4_prix_vers_metadata <- function(table) {
  ok <- !is.na(table$prix)
  if (!any(ok)) return(NULL)
  t <- table[ok, , drop = FALSE]
  par <- stats::setNames(as.list(t$prix), t$code)
  org <- stats::setNames(lapply(seq_len(nrow(t)), function(i) {
    if (identical(t$source[i], "saisi") || is.na(t$source[i])) {
      list(source = "saisi")
    } else {
      list(source = t$source[i], categorie = t$categorie[i], annee = t$annee[i])
    }
  }), t$code)
  list(provisoire = TRUE, par_essence = par, origine = org)
}

#' Save the prices of a project and return the updated project
#'
#' Writes `metadata$p4_parametres$prix` (the other keys of `p4_parametres` are
#' kept; the prices of species not in the table are kept too). The validity is
#' checked by the core's `p4_parametres()` before writing: nothing is written on
#' an invalid price.
#' @param project A project list (needs `metadata$id`).
#' @param table Table of [p4_prix_table_vide()].
#' @return The project with its updated metadata.
#' @noRd
p4_prix_enregistrer <- function(project, table) {
  prix <- p4_prix_vers_metadata(table)
  # Prix d'autres essences deja enregistres : conserves.
  ancien <- project$metadata$p4_parametres$prix
  if (!is.null(ancien$par_essence)) {
    for (cd in setdiff(names(ancien$par_essence), table$code)) {
      if (is.null(prix)) prix <- list(provisoire = TRUE, par_essence = list(), origine = list())
      prix$par_essence[[cd]] <- ancien$par_essence[[cd]]
      if (!is.null(ancien$origine[[cd]])) prix$origine[[cd]] <- ancien$origine[[cd]]
    }
  }
  sur <- project$metadata$p4_parametres %||% list()
  sur$prix <- prix
  if (!length(sur)) sur <- NULL
  if (!is.null(sur)) nemeton::p4_parametres(surcharge = sur)
  update_project_metadata(project$metadata$id, list(p4_parametres = sur))
  project$metadata$p4_parametres <- sur
  project
}
