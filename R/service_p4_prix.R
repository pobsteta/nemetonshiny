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
      d <- .p4_prix_detail_ref(s, t$code[i],
                               if (identical(t$categorie[i], "diametre_ugf")) "total" else t$categorie[i])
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

#' Category of the ONF price list for a diameter
#'
#' The core's rule (spec 076): ONF categories are classes of 5 cm centred on
#' 25, 30, ... ; the diameter is first put in its 5 cm class
#' (`floor(d / 5 + 0.5) * 5`, so 28 cm is class 30), then in the category that
#' holds the class. No category holds it (or no diameter): `"total"`.
#' @param dg Diameter in cm (one value, may be `NA`).
#' @param categories Categories the species has in the ONF list (see
#'   [p4_prix_categories_onf()]); the species' lists differ.
#' @return A category name (never `NA`).
#' @noRd
p4_categorie_diametre <- function(dg, categories) {
  if (length(dg) != 1L || is.na(dg) || !is.finite(dg) || dg <= 0) return("total")
  f <- .vr_coeur(".vr_onf_categorie")
  if (is.null(f)) return("total")
  cat <- f(setdiff(categories, "total"), p4_classe_diametre(dg))
  if (is.na(cat)) "total" else cat
}

#' Class of 5 cm of a diameter (28 cm is class 30; `NA` without diameter)
#' @noRd
p4_classe_diametre <- function(dg) {
  ifelse(is.na(dg) | !is.finite(dg) | dg <= 0, NA_real_, floor(dg / 5 + 0.5) * 5)
}

#' Minimum measured stems for a species to have its own Dg in a UGF
#'
#' Below it the Dg of the whole UGF is used and the source says so
#' (`"dg_ugf"`). Chosen by delegation (mission 301): 10 stems.
#' @noRd
P4_SEUIL_TIGES_ESSENCE <- 10L

#' Per-hectare weight of every inventoried stem
#'
#' `nb_tiges * 10000 / surface_placette_m2 * poids` (stems per hectare
#' represented by the row, times the statistical weight `poids` of its plot in
#' a stratified inventory; a missing, `NA` or non-positive `poids` counts as 1,
#' i.e. equal weights). When a row has no usable plot surface the weight falls back to
#' `nb_tiges` (per stem) and `ha` is `FALSE` for that row. Variable-radius
#' (relascope) plots are not handled: the core exposes no basal-area factor in
#' the inventory, only `surface_placette_m2`.
#' @param t1 Inventory table of the core (`.vr_placettes()$t1`).
#' @return A list `w` (weights) and `ha` (logical, weight at the hectare).
#' @noRd
.p4_poids_hectare <- function(t1) {
  n <- if ("nb_tiges" %in% names(t1)) suppressWarnings(as.numeric(t1$nb_tiges)) else rep(1, nrow(t1))
  n[is.na(n) | n <= 0] <- 1
  s <- if ("surface_placette_m2" %in% names(t1)) suppressWarnings(as.numeric(t1$surface_placette_m2)) else rep(NA_real_, nrow(t1))
  ha <- !is.na(s) & is.finite(s) & s > 0
  # `poids` du coeur : poids statistique de la placette (inventaire stratifie).
  # Absent, NA, non fini ou <= 0 : 1 (la placette compte pour elle-meme).
  po <- if ("poids" %in% names(t1)) suppressWarnings(as.numeric(t1$poids)) else rep(1, nrow(t1))
  po[is.na(po) | !is.finite(po) | po <= 0] <- 1
  list(w = ifelse(ha, n * 10000 / s, n) * po, ha = ha, n = n)
}

#' Quadratic mean diameter of a set of stems
#' @return A list `dg`, `source` (`"dg"` per hectare, `"dg_par_tige"` when a
#'   weight is per stem, `"moyenne"` when the quadratic mean is not finite).
#' @noRd
.p4_dg <- function(d, w, ha) {
  dg <- sqrt(sum(w * d^2) / sum(w))
  src <- if (all(ha)) "dg" else "dg_par_tige"
  if (!is.finite(dg)) { dg <- sum(w * d) / sum(w); src <- "moyenne" }
  list(dg = dg, source = src)
}

#' Measured groups of the inventory with their weights (or `NULL`)
#'
#' Each row of the core's table is a group of stems (one stem in `plein` mode);
#' `d` is its quadratic mean diameter (`dg_mesure_cm`), `w` its weight at the
#' hectare (`nb_tiges * 10000 / surface_placette_m2`), `n` its number of stems.
#' The Dg of a set of groups is `sqrt(sum(w * d^2) / sum(w))`: exact, because
#' `n * d^2` is the sum of the squared diameters of the group. In `plein` mode
#' the plot surface is `NA`: the weight is then the number of stems (per stem).
#' @noRd
.p4_tiges_inventaire <- function(projet) {
  inv <- tryCatch(suppressWarnings(.vr_placettes(projet)), error = function(e) NULL)
  t1 <- inv$t1
  if (!is.data.frame(t1) || !"id_ugf" %in% names(t1)) return(NULL)
  # Le coeur (>= 2026.12.22) rend `dg_mesure_cm` : Dg quadratique des tiges
  # mesurees du groupe (placette x essence x classe x perche), egal a
  # `diametre_cm` en mode plein. En mode echantillon `diametre_cm` est NA.
  dgm <- if ("dg_mesure_cm" %in% names(t1)) suppressWarnings(as.numeric(t1$dg_mesure_cm)) else rep(NA_real_, nrow(t1))
  if ("diametre_cm" %in% names(t1)) {
    d1 <- suppressWarnings(as.numeric(t1$diametre_cm))
    dgm[is.na(dgm)] <- d1[is.na(dgm)]
  }
  ok <- !is.na(dgm) & dgm > 0 & !is.na(t1$id_ugf)
  if (!any(ok)) return(NULL)
  pw <- .p4_poids_hectare(t1)
  ess <- if ("essence" %in% names(t1)) as.character(t1$essence) else rep(NA_character_, nrow(t1))
  data.frame(id_ugf = as.character(t1$id_ugf)[ok], essence = ess[ok], d = dgm[ok],
             w = pw$w[ok], ha = pw$ha[ok], n = pw$n[ok], stringsAsFactors = FALSE)
}

#' Diameter of every UGF, from the project's plot inventory
#'
#' Quadratic mean diameter (Dg) of the inventoried stems of each UGF, every
#' stem weighted by its number of stems per hectare (`nb_tiges * 10000 /
#' surface_placette_m2`); the number of stems is kept. A stem without plot
#' surface weighs `nb_tiges`: the source then says `"dg_par_tige"`. When the
#' quadratic mean cannot be computed the arithmetic mean is used. Nothing is
#' estimated: a project without inventory (or a UGF without measured stem)
#' gives no row.
#' @param projet A project list.
#' @return A data.frame `id_ugf`, `dg_cm`, `n_tiges`, `source` (`"dg"`,
#'   `"dg_par_tige"` or `"moyenne"`); zero rows when none.
#' @noRd
p4_diametre_ugf <- function(projet) {
  vide <- data.frame(id_ugf = character(0), dg_cm = numeric(0),
                     n_tiges = integer(0), source = character(0),
                     stringsAsFactors = FALSE)
  x <- .p4_tiges_inventaire(projet)
  if (is.null(x)) return(vide)
  do.call(rbind, lapply(unique(x$id_ugf), function(k) {
    i <- x$id_ugf == k
    r <- .p4_dg(x$d[i], x$w[i], x$ha[i])
    data.frame(id_ugf = k, dg_cm = r$dg, n_tiges = as.integer(round(sum(x$n[i]))),
               source = r$source, stringsAsFactors = FALSE)
  }))
}

#' P4 code of an inventory species code
#'
#' The core already returns four-letter P4 codes (`code_p1`, e.g. `QURO`): such
#' a code is kept. A French name is translated only when it has ONE P4 code;
#' `chene` has two (QURO, QUPE), so it is NOT guessed: `NA`, and the species is
#' then left out of the per-species Dg (the UGF Dg applies). Never "first match".
#' @noRd
.p4_code_essence_inventaire <- function(codes) {
  cor <- .p4_prix_correspondance()
  codes <- as.character(codes)
  if (!nrow(cor)) return(codes)
  un <- vapply(codes, function(k) {
    if (is.na(k)) return(NA_character_)
    if (k %in% cor$code_p4) return(k)
    m <- unique(cor$code_p4[cor$essence == k])
    if (length(m) == 1L) m else NA_character_
  }, character(1), USE.NAMES = FALSE)
  # code inconnu de la table et pas un nom : conserve tel quel
  ifelse(is.na(un) & !is.na(codes) & !codes %in% cor$essence, codes, un)
}

#' Diameter of every species of every UGF (Dg per hectare)
#'
#' One row per UGF and P4 species code. A species with fewer than
#' [P4_SEUIL_TIGES_ESSENCE] measured stems in the UGF takes the Dg of the whole
#' UGF (`source = "dg_ugf"`).
#' @param projet A project list.
#' @return A data.frame `id_ugf`, `code_p4`, `dg_cm`, `n_tiges`, `source`
#'   (`"par_essence"`, `"dg_ugf"` or `"par_tige"`); zero rows without inventory.
#' @noRd
p4_diametre_ugf_essence <- function(projet) {
  vide <- data.frame(id_ugf = character(0), code_p4 = character(0), dg_cm = numeric(0),
                     n_tiges = integer(0), source = character(0), stringsAsFactors = FALSE)
  x <- .p4_tiges_inventaire(projet)
  if (is.null(x)) return(vide)
  x$code <- .p4_code_essence_inventaire(x$essence)
  x <- x[!is.na(x$code), , drop = FALSE]
  if (!nrow(x)) return(vide)
  do.call(rbind, lapply(unique(x$id_ugf), function(k) {
    u <- x[x$id_ugf == k, , drop = FALSE]
    r_ugf <- .p4_dg(u$d, u$w, u$ha)
    do.call(rbind, lapply(unique(u$code), function(cd) {
      e <- u[u$code == cd, , drop = FALSE]
      n <- as.integer(round(sum(e$n)))
      if (n < P4_SEUIL_TIGES_ESSENCE) {
        dg <- r_ugf$dg; src <- "dg_ugf"
      } else {
        r <- .p4_dg(e$d, e$w, e$ha)
        dg <- r$dg
        src <- if (identical(r$source, "dg")) "par_essence" else "par_tige"
      }
      data.frame(id_ugf = k, code_p4 = cd, dg_cm = dg, n_tiges = n,
                 source = src, stringsAsFactors = FALSE)
    }))
  }))
}

#' Diameter and 5 cm class of each UGF, for the ONF price
#'
#' The ONF category itself depends on the species (their lists differ): see
#' [p4_categorie_diametre()].
#' @param ug_ids UGF identifiers.
#' @param dg Output of [p4_diametre_ugf()].
#' @return A data.frame `ug_id`, `dg_cm`, `n_tiges`, `source` (`"aucune"` when
#'   no measured diameter) and `classe_cm`.
#' @noRd
p4_categories_ugf <- function(ug_ids, dg) {
  ug_ids <- as.character(ug_ids)
  i <- match(ug_ids, as.character(dg$id_ugf))
  out <- data.frame(ug_id = ug_ids, dg_cm = dg$dg_cm[i], n_tiges = dg$n_tiges[i],
                    source = ifelse(is.na(i), "aucune", dg$source[i]),
                    stringsAsFactors = FALSE)
  out$classe_cm <- p4_classe_diametre(out$dg_cm)
  out
}

#' Diameter class of a species in a UGF (its own Dg, else the UGF's)
#'
#' @param ug_ids,codes Vectors of the same length (UGF, P4 code).
#' @param dg_ugf Output of [p4_diametre_ugf()].
#' @param dg_ess Output of [p4_diametre_ugf_essence()].
#' @return A data.frame `ug_id`, `code_p4`, `dg_cm`, `n_tiges`, `source`
#'   (`"par_essence"`, `"dg_ugf"`, `"par_tige"`, `"dg_ugf_defaut"` when the
#'   species is not in the inventory of the UGF, or `"aucune"`), `classe_cm`.
#' @noRd
p4_categories_essence <- function(ug_ids, codes, dg_ugf, dg_ess) {
  ug_ids <- as.character(ug_ids); codes <- as.character(codes)
  j <- match(paste(ug_ids, codes), paste(dg_ess$id_ugf, dg_ess$code_p4))
  u <- match(ug_ids, as.character(dg_ugf$id_ugf))
  dg <- ifelse(is.na(j), dg_ugf$dg_cm[u], dg_ess$dg_cm[j])
  n <- ifelse(is.na(j), dg_ugf$n_tiges[u], dg_ess$n_tiges[j])
  src <- ifelse(!is.na(j), dg_ess$source[j],
                ifelse(is.na(u), "aucune", "dg_ugf_defaut"))
  out <- data.frame(ug_id = ug_ids, code_p4 = codes, dg_cm = dg, n_tiges = n,
                    source = src, stringsAsFactors = FALSE)
  out$classe_cm <- p4_classe_diametre(out$dg_cm)
  out
}

#' Species whose stored price follows the diameter of each UGF
#' @param project A project list.
#' @return Character vector of species codes (ONF prices not typed by hand).
#' @noRd
.p4_prix_codes_par_diametre <- function(project) {
  org <- project$metadata$p4_parametres$prix$origine
  if (!length(org)) return(character(0))
  ok <- vapply(org, function(o) identical(as.character(o$source %||% ""), "foret_publique") &&
                 identical(as.character(o$categorie %||% ""), "diametre_ugf"), logical(1))
  names(org)[ok]
}

#' Fill the table from the core's reference (never an entered price)
#'
#' A price that came from a reference (`foret_privee` / `foret_publique`)
#' is replaced by the one of the chosen forest; a price typed by hand
#' (`"saisi"`) is kept as is. Public forest: the stored price is the
#' `"diametre_ugf"` one (the all-sizes price, used where a UGF has no measured
#' diameter); the price of each UGF is taken from the category of its own
#' diameter when P4 is computed ([p4_categories_ugf()]).
#' @param table Table of [p4_prix_table_vide()] (already synchronised).
#' @param foret `"privee"` or `"publique"`.
#' @param categorie Public forest only: `"diametre_ugf"` (default, by UGF) or
#'   one fixed ONF category. A species without that category stays as it was.
#' @param approchee Keep the approximate correspondences, as the core does by
#'   default (`TRUE`); the rows filled that way carry `approchee = TRUE`.
#' @return The table; attributes `remplies` (codes added or replaced),
#'   `ajoutes`, `remplaces` and `gardes` (codes of typed prices left alone).
#' @noRd
p4_prix_preremplir <- function(table, foret = c("privee", "publique"),
                               categorie = "diametre_ugf", approchee = TRUE) {
  foret <- match.arg(foret)
  par_ugf <- foret == "publique" && identical(categorie, "diametre_ugf")
  cat <- if (foret == "privee") "moyenne" else if (par_ugf) "total" else (categorie %||% "total")
  ref <- tryCatch(nemeton::p4_prix_par_essence(foret, categorie = cat,
                                               approchee = approchee),
                  error = function(e) numeric(0))
  lignes <- .p4_prix_ref_codes(foret, approchee = approchee)
  lignes <- lignes[lignes$categorie == cat, , drop = FALSE]
  ajoutes <- remplaces <- character(0)
  cible <- is.na(table$prix) | table$source %in% c("foret_privee", "foret_publique")
  for (i in which(cible)) {
    cd <- table$code[i]
    if (!cd %in% names(ref)) next
    j <- match(cd, lignes$code_p4)
    if (is.na(table$prix[i])) ajoutes <- c(ajoutes, cd) else remplaces <- c(remplaces, cd)
    table$prix[i] <- unname(ref[[cd]])
    table$source[i] <- if (foret == "privee") "foret_privee" else "foret_publique"
    table$categorie[i] <- if (par_ugf) "diametre_ugf" else cat
    table$annee[i] <- lignes$annee_prix[j]
    table$page[i] <- lignes$page[j]
    table$licence[i] <- lignes$licence[j]
    table$approchee[i] <- isTRUE(lignes$approchee[j])
  }
  attr(table, "remplies") <- c(ajoutes, remplaces)
  attr(table, "ajoutes") <- ajoutes
  attr(table, "remplaces") <- remplaces
  attr(table, "gardes") <- table$code[which(table$source %in% "saisi" & !is.na(table$prix))]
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
#' Names the real way to get the species saved: "Run everything", ticking only
#' "Indicators", with the "Force" box ticked (full recomputation of indicators).
#' @param i18n An i18n object.
#' @noRd
.p4_prix_message_sans_essence <- function(i18n) {
  sprintf(i18n$t("p4_prix_aucune_essence"), .pipeline_chemin_recalcul(i18n))
}
