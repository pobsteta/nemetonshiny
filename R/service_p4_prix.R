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

#' Correspondence table source key -> P4 code (read from the core)
#'
#' The ONLY place where this service reads a file of the core: the table is not
#' exported. A replacement by the core's exported API is planned (mission 122).
#' Everything else (labels, categories, pages, licences, approximation flag) goes
#' through [.p4_prix_ref_codes()].
#'
#' TODO : a remplacer par l'API coeur (mission 122).
#' @noRd
.p4_prix_correspondance <- function() {
  f <- system.file("extdata", "p4_prix_essences.csv", package = "nemeton")
  if (!nzchar(f)) return(data.frame(essence = character(0), code_p4 = character(0),
                                    correspondance = character(0),
                                    stringsAsFactors = FALSE))
  utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character",
                  encoding = "UTF-8")
}

#' Reference rows with the P4 code of each row
#'
#' Same join and same `approchee` rule as `nemeton::p4_prix_par_essence()`:
#' with `approchee = FALSE` only the `"exacte"` correspondences are kept. The
#' column `approchee` (logical) flags the approximate ones.
#' @param foret `"privee"`, `"publique"` or `NULL` (both).
#' @param approchee Keep the approximate correspondences (core default `TRUE`).
#' @noRd
.p4_prix_ref_codes <- function(foret = NULL, approchee = TRUE) {
  ref <- if (is.null(foret)) nemeton::p4_prix_reference() else nemeton::p4_prix_reference(foret)
  cor <- .p4_prix_correspondance()
  if (!isTRUE(approchee)) cor <- cor[cor$correspondance == "exacte", , drop = FALSE]
  m <- merge(ref, cor[, c("essence", "code_p4", "correspondance")], by = "essence")
  m$approchee <- m$correspondance == "approchee"
  m$correspondance <- NULL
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
#' `categorie`, `annee`, `page`, `licence` (as published by the core) and
#' `approchee` (the species code stands for another taxon in the source).
#' `libelle` comes from the core's reference table: `libelle_<lang>` when the
#' core provides it, else `libelle_fr` (the core only ships French labels today),
#' else the code.
#' @param codes Species codes.
#' @param langue `"fr"` or `"en"`.
#' @noRd
p4_prix_table_vide <- function(codes, langue = "fr") {
  ref <- .p4_prix_ref_codes()
  col <- paste0("libelle_", langue)
  if (!col %in% names(ref)) col <- "libelle_fr"
  lib <- vapply(codes, function(cd) {
    l <- ref[[col]][ref$code_p4 == cd]
    if (length(l)) l[1L] else cd
  }, character(1))
  n <- length(codes)
  data.frame(code = as.character(codes), libelle = unname(lib),
             prix = rep(NA_real_, n),
             source = rep(NA_character_, n),
             categorie = rep(NA_character_, n),
             annee = rep(NA_integer_, n),
             page = rep(NA_character_, n),
             licence = rep(NA_character_, n),
             approchee = rep(FALSE, n),
             stringsAsFactors = FALSE)
}

#' Readable name of a species code, shared by the price window and the warnings
#'
#' The core's generic codes (`BROADLEAF_GENUS`, `CONIFER_GENUS`: BD Foret
#' formation without dominant species) get the app's name (`p4_prix_gen_*`);
#' any other code gets the core's label when it has one, else the code itself.
#' @param i18n An i18n object.
#' @param code Species code.
#' @noRd
p4_essence_nom <- function(i18n, code) {
  cle <- switch(as.character(code),
                BROADLEAF_GENUS = "p4_prix_gen_feuillus",
                CONIFER_GENUS = "p4_prix_gen_coniferes",
                NULL)
  if (!is.null(cle)) return(i18n$t(cle))
  lib <- tryCatch(p4_prix_table_vide(as.character(code), i18n$language %||% "fr")$libelle,
                  error = function(e) NULL)
  if (length(lib) && !is.na(lib) && nzchar(lib)) lib else as.character(code)
}

#' Publication details of a price row (page, licence, approximation flag)
#'
#' @param source `"foret_privee"` or `"foret_publique"`.
#' @return A one-row list, or `NULL` when the reference has no such row.
#' @noRd
.p4_prix_detail_ref <- function(source, code, categorie) {
  foret <- switch(as.character(source), foret_privee = "privee",
                  foret_publique = "publique", NULL)
  if (is.null(foret) || is.na(categorie)) return(NULL)
  m <- .p4_prix_ref_codes(foret)
  m <- m[m$code_p4 == code & m$categorie == categorie, , drop = FALSE]
  if (!nrow(m)) return(NULL)
  list(page = m$page[1L], licence = m$licence[1L], approchee = m$approchee[1L],
       annee = m$annee_prix[1L])
}

#' Read the prices stored in a project
#'
#' A project without prices gives the empty table. The stored origin is kept;
#' a price without trace is read as entered by hand (`"saisi"`).
#' @param project A project list.
#' @param codes Species codes (default: those of the project).
#' @param langue `"fr"` or `"en"` (labels).
#' @noRd
p4_prix_lire <- function(project, codes = p4_prix_essences_projet(project),
                         langue = "fr") {
  t <- p4_prix_table_vide(codes, langue)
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
    if (s != "saisi") {
      t$categorie[i] <- as.character(o$categorie %||% NA)
      t$annee[i] <- suppressWarnings(as.integer(o$annee %||% NA))
      d <- .p4_prix_detail_ref(s, t$code[i], t$categorie[i])
      if (!is.null(d)) {
        t$page[i] <- d$page
        t$licence[i] <- d$licence
        t$approchee[i] <- d$approchee
      }
    }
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
      table$page[i] <- table$licence[i] <- NA_character_
      table$approchee[i] <- FALSE
    } else if (is.na(table$prix[i]) || !isTRUE(all.equal(v, table$prix[i]))) {
      table$prix[i] <- v
      table$source[i] <- "saisi"
      table$categorie[i] <- NA_character_
      table$annee[i] <- NA_integer_
      table$page[i] <- table$licence[i] <- NA_character_
      table$approchee[i] <- FALSE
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
#' @param approchee Keep the approximate correspondences, as the core does by
#'   default (`TRUE`); the rows filled that way carry `approchee = TRUE`.
#' @return The table; attribute `remplies` = codes just filled.
#' @noRd
p4_prix_preremplir <- function(table, foret = c("privee", "publique"),
                               categorie = "total", approchee = TRUE) {
  foret <- match.arg(foret)
  cat <- if (foret == "privee") "moyenne" else (categorie %||% "total")
  ref <- tryCatch(nemeton::p4_prix_par_essence(foret, categorie = cat,
                                               approchee = approchee),
                  error = function(e) numeric(0))
  lignes <- .p4_prix_ref_codes(foret, approchee = approchee)
  lignes <- lignes[lignes$categorie == cat, , drop = FALSE]
  remplies <- character(0)
  for (i in which(is.na(table$prix))) {
    cd <- table$code[i]
    if (!cd %in% names(ref)) next
    j <- match(cd, lignes$code_p4)
    table$prix[i] <- unname(ref[[cd]])
    table$source[i] <- if (foret == "privee") "foret_privee" else "foret_publique"
    table$categorie[i] <- cat
    table$annee[i] <- lignes$annee_prix[j]
    table$page[i] <- lignes$page[j]
    table$licence[i] <- lignes$licence[j]
    table$approchee[i] <- isTRUE(lignes$approchee[j])
    remplies <- c(remplies, cd)
  }
  attr(table, "remplies") <- remplies
  table
}

#' Sources and licences shown under the table
#'
#' Read from the core's reference table (`source`, `page`, `licence`, `url`).
#' @return A data.frame, one row per forest type (`foret`, `source`, `pages`
#'   (distinct pages, in order of appearance), `licence`, `url`, `annee`).
#' @noRd
p4_prix_sources <- function() {
  ref <- nemeton::p4_prix_reference()
  do.call(rbind, lapply(c("privee", "publique"), function(f) {
    r <- ref[ref$foret == f, , drop = FALSE]
    pages <- unique(r$page[!is.na(r$page)])
    data.frame(foret = f, source = r$source[1L],
               pages = if (length(pages)) paste(pages, collapse = ", ") else NA_character_,
               licence = r$licence[1L], url = r$url[1L], annee = r$annee_prix[1L],
               stringsAsFactors = FALSE)
  }))
}

#' Input / output id suffix of a species code
#'
#' Injective: every character that is not a letter or a digit (the underscore
#' included) becomes `_xHH_`, so two distinct codes never share an id and an id
#' is always a valid name.
#' @noRd
p4_prix_id <- function(code) {
  vapply(as.character(code), function(cd) {
    ch <- strsplit(cd, "", fixed = TRUE)[[1L]]
    paste0(vapply(ch, function(x) {
      if (grepl("^[A-Za-z0-9]$", x)) x else sprintf("_x%X_", utf8ToInt(x))
    }, character(1)), collapse = "")
  }, character(1), USE.NAMES = FALSE)
}

#' Check typed prices before they reach the core
#'
#' A price is a number, finite, at least 0 (an empty case is not a price).
#' @param valeurs Numeric vector (or anything coercible), `NA` = empty.
#' @return `NULL` when valid, else the i18n key of the refusal.
#' @noRd
p4_prix_valider <- function(valeurs) {
  if (is.list(valeurs)) valeurs <- unlist(valeurs)
  if (is.null(valeurs) || !length(valeurs)) return(NULL)
  if (!is.numeric(valeurs)) {
    n <- suppressWarnings(as.numeric(valeurs))
    if (any(is.na(n) & !is.na(valeurs))) return("p4_prix_err_nombre")
    valeurs <- n
  }
  ok <- valeurs[!is.na(valeurs)]
  if (any(is.nan(valeurs))) return("p4_prix_err_nombre")
  if (any(!is.finite(ok))) return("p4_prix_err_fini")
  if (any(ok < 0)) return("p4_prix_err_negatif")
  NULL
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
#' kept; the prices of species not in the table are kept too). The prices are
#' checked here ([p4_prix_valider()]) and then by the core's `p4_parametres()`
#' before writing: nothing is written on an invalid price.
#'
#' A refusal is an error of class `nemetonshiny_p4_prix_refuse` whose field
#' `cle` is an i18n key (never the core's English text); any other failure of
#' the core is turned into the generic key `p4_prix_err_generique` and the
#' original message is logged.
#' @param project A project list (needs `metadata$id`).
#' @param table Table of [p4_prix_table_vide()].
#' @return The project with its updated metadata.
#' @noRd
p4_prix_enregistrer <- function(project, table) {
  refus <- function(cle) {
    rlang::abort(cle, class = "nemetonshiny_p4_prix_refuse", cle = cle)
  }
  cle <- p4_prix_valider(table$prix)
  if (!is.null(cle)) refus(cle)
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
  if (!is.null(sur)) {
    tryCatch(nemeton::p4_parametres(surcharge = sur), error = function(e) {
      msg <- conditionMessage(e)
      cli::cli_alert_warning("P4 prices refused by the core: {msg}")
      refus("p4_prix_err_generique")
    })
  }
  update_project_metadata(project$metadata$id, list(p4_parametres = sur))
  project$metadata$p4_parametres <- sur
  project
}

#' Message shown when the project carries no species
#'
#' Names the real way to get the species saved: "Run everything" with the
#' "Force recomputing every step" box ticked (full recomputation).
#' @param i18n An i18n object.
#' @noRd
.p4_prix_message_sans_essence <- function(i18n) {
  sprintf(i18n$t("p4_prix_aucune_essence"),
          i18n$t("pipeline_button"), i18n$t("pipeline_forcer"))
}
