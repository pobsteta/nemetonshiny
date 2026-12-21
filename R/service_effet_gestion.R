# Service "effet de la gestion" (mission 067, spec 068 du coeur).
#
# Ce que la gestion declaree a produit sur le massif du projet, calcule par
# `nemeton::effet_gestion()`. Aucune logique metier ici : l'effet, son intervalle
# a 90 % et le statut (`calcule`, `recouvrement_insuffisant`, `trop_peu_unites`)
# viennent du coeur ; ce fichier prepare les unites (type de gestion declare par
# UGF + covariables de station du projet), appelle le coeur et met le resultat
# en forme pour l'ecran. Le resultat est une ASSOCIATION ajustee sur la station,
# jamais une preuve causale : la mention est portee par le module.

#' Colonne du type de gestion passee au coeur
#' @noRd
EG_COLONNE_TRAITEMENT <- "type_gestion"

# Covariables de station venant d'un livrable importe (mission 314) : seules
# `hydric` et `bioclim` (jamais `trophic`, jamais CarHab), en ajustement seulement.
EG_COV_LIVRABLE <- c("hydric", "bioclim")
# Ordre des covariables envoyees au coeur : l'ANCIEN (P2, altitude, pente, ser),
# puis celles du livrable a la fin. Il ne doit pas bouger sans livrable (mission 314).
EG_COV_ORDRE <- c("P2", "altitude", "pente", "ser", "hydric", "bioclim")
# Plafond (decision de l'orchestrateur, mission 314, a presenter au bilan) : il ne
# RETIRE JAMAIS une covariable retenue sans livrable ; il limite seulement l'AJOUT
# de celles du livrable (hydric puis bioclim, dans cet ordre) tant que le total
# retenu reste < min(EG_COV_MAX, floor(n_ugf_comparees / EG_COV_UGF_PAR_COV))
# (etude 288 : 2 ou 3 pour ~50 UGF).
EG_COV_MAX <- 3L
EG_COV_UGF_PAR_COV <- 15L
# Minimum d'UGF par groupe du coeur (`min_par_traitement`, defaut 10).
EG_MIN_PAR_TRAITEMENT <- 10L

#' Types de gestion renseignes d'un projet, avec leur effectif
#'
#' `non_renseigne` ne compte pas : une UGF sans type declare n'est pas un
#' « type » a comparer.
#'
#' @param ugs data.frame des UGF du projet (`projet$ugs`), ou `NULL`.
#' @return Un vecteur entier nomme (noms = types, effectif en UGF), vide sans
#'   type renseigne.
#' @noRd
effet_gestion_types_renseignes <- function(ugs) {
  if (is.null(ugs) || !is.data.frame(ugs) || nrow(ugs) == 0L) return(integer(0))
  ugs <- .ug_gestion_normaliser(ugs)
  x <- ugs$type_gestion[ugs$type_gestion != UG_TYPE_GESTION_DEFAUT]
  tab <- table(factor(x, levels = setdiff(UG_TYPES_GESTION, UG_TYPE_GESTION_DEFAUT)))
  tab <- tab[tab > 0L]
  stats::setNames(as.integer(tab), names(tab))
}

#' Type de reference par defaut : le plus frequent parmi les renseignes
#'
#' Meme regle que le coeur (`reference = NULL`, `names(sort(table(tr),
#' decreasing = TRUE))[1]`) : en cas d'egalite, le premier par ordre
#' alphabetique.
#' @param ugs data.frame des UGF du projet.
#' @return Un type (character scalaire), ou `NA_character_` sans type renseigne.
#' @noRd
effet_gestion_reference_defaut <- function(ugs) {
  tp <- effet_gestion_types_renseignes(ugs)
  if (!length(tp)) return(NA_character_)
  tp <- tp[order(names(tp))]
  names(tp)[which.max(tp)]
}

#' UGF sans type declare (`non_renseigne`), laissees hors du contraste
#' @param ugs data.frame des UGF du projet.
#' @return Un entier (0 sans UGF).
#' @noRd
effet_gestion_ugf_exclues <- function(ugs) {
  if (is.null(ugs) || !is.data.frame(ugs) || nrow(ugs) == 0L) return(0L)
  ugs <- .ug_gestion_normaliser(ugs)
  sum(ugs$type_gestion == UG_TYPE_GESTION_DEFAUT, na.rm = TRUE)
}

#' Le calcul est-il permis ? Au moins deux types renseignes
#' @param ugs data.frame des UGF du projet.
#' @return `TRUE` / `FALSE`.
#' @noRd
effet_gestion_calculable <- function(ugs) {
  length(effet_gestion_types_renseignes(ugs)) >= 2L
}

#' Unites au format attendu par `nemeton::effet_gestion()`
#'
#' Une ligne par UGF : `ug_id`, `type_gestion` (`NA` pour `non_renseigne`, que
#' le coeur laisse alors hors du contraste), les colonnes `famille_*` du projet
#' et les covariables de station que le projet porte : `P2`
#' (`indicateur_p2_station`), `ser` (`.p2_ser`), `altitude`, `pente`
#' (`pente_pct`). Une covariable absente est **laissee absente**, jamais
#' inventee ; le coeur en exige au moins une.
#'
#' @param family_sf Sortie de [project_family_scores()] (sf ou data.frame).
#' @param ugs data.frame des UGF du projet.
#' @return Un data.frame sans geometrie, ou `NULL` sans scores de famille, sans
#'   `ug_id` ou sans UGF.
#' @noRd
effet_gestion_unites <- function(family_sf, ugs, livrable = NULL) {
  if (is.null(family_sf) || !is.data.frame(family_sf) || nrow(family_sf) == 0L ||
      is.null(ugs) || !is.data.frame(ugs) || !"ug_id" %in% names(family_sf)) {
    return(NULL)
  }
  src <- if (inherits(family_sf, "sf")) sf::st_drop_geometry(family_sf) else family_sf
  src <- as.data.frame(src, stringsAsFactors = FALSE)
  fam <- grep("^famille_[a-z]", names(src), value = TRUE)
  if (length(fam) == 0L) return(NULL)

  ugs <- .ug_gestion_normaliser(ugs)
  type <- ugs$type_gestion[match(as.character(src$ug_id), as.character(ugs$ug_id))]
  type[is.na(type) | type == UG_TYPE_GESTION_DEFAUT] <- NA_character_

  u <- data.frame(ug_id = as.character(src$ug_id), stringsAsFactors = FALSE)
  u[[EG_COLONNE_TRAITEMENT]] <- type
  pris <- function(noms) {
    n <- intersect(noms, names(src))[1]
    if (is.na(n)) NULL else src[[n]]
  }
  p2 <- pris(c("P2", "indicateur_p2_station"))
  if (!is.null(p2)) u$P2 <- suppressWarnings(as.numeric(p2))
  ser <- pris(c("ser", ".p2_ser"))
  if (!is.null(ser)) u$ser <- as.character(ser)
  # Provenance de P2 : sert seulement a ecarter P2 quand il vient de la SER.
  prov <- pris(".p2_provenance")
  if (!is.null(prov)) u$p2_provenance <- as.character(prov)
  alt <- pris("altitude")
  if (!is.null(alt)) u$altitude <- suppressWarnings(as.numeric(alt))
  pente <- pris(c("pente", "pente_pct"))
  if (!is.null(pente)) u$pente <- suppressWarnings(as.numeric(pente))
  for (f in fam) u[[f]] <- suppressWarnings(as.numeric(src[[f]]))
  .eg_ajouter_station(u, livrable)
}

#' Ajoute `hydric` / `bioclim` (moyennes par UGF du livrable actif)
#'
#' Ne prend que les bandes `utilisable_covariable = TRUE` ET dans la liste
#' blanche [EG_COV_LIVRABLE] : `trophic`, une bande `avant_traitement: non` ou
#' toute autre bande ne passent jamais. Une UGF sans valeur (couverture < 50 %)
#' reste `NA`. Les mentions du livrable sont gardees dans `attr(, "station")`.
#' @noRd
.eg_ajouter_station <- function(u, livrable) {
  if (is.null(livrable) || is.null(livrable$moyennes)) return(u)
  m <- livrable$moyennes
  ok <- as.logical(m$utilisable_covariable) %in% TRUE & m$bande %in% EG_COV_LIVRABLE
  m <- m[ok, , drop = FALSE]
  if (nrow(m) == 0L) return(u)
  for (b in unique(m$bande)) {
    mb <- m[m$bande == b, , drop = FALSE]
    u[[b]] <- suppressWarnings(as.numeric(mb$moyenne[match(u$ug_id, as.character(mb$ugf))]))
  }
  ct <- livrable$contrat
  attr(u, "station") <- list(
    producteur = ct$producteur$nom %||% livrable$producteur,
    ser = ct$ser %||% NA_character_,
    statut = ct$validation$statut %||% NA_character_,
    part_extrapolee = suppressWarnings(as.numeric(ct$validation$part_extrapolee %||% NA)))
  u
}

#' Covariables de station presentes dans des unites
#' @noRd
.eg_covariables <- function(units) intersect(EG_COV_ORDRE, names(units))

#' Covariables a garder, et celles ecartees avec la raison
#'
#' Ecarte, sur les UGF comparees (type de gestion declare) : une covariable
#' **constante** (un seul niveau ou une seule valeur : aucune information, et un
#' facteur a un niveau fait echouer les contrastes du coeur), **peu renseignee**
#' (au moins la moitie de valeurs absentes), et `P2` quand il vient de la
#' sylvoecoregion (provenance `ifn_prod_*`) : redondant avec `ser`.
#'
#' @param units Sortie de [effet_gestion_unites()].
#' @return Une liste : `retenues` (character), `ecartees` (data.frame `nom`,
#'   `raison` parmi `constante`, `peu_renseignee`, `redondante_ser`).
#' @noRd
.eg_covariables_retenues <- function(units) {
  cand <- .eg_covariables(units)
  comp <- if (EG_COLONNE_TRAITEMENT %in% names(units)) {
    !is.na(units[[EG_COLONNE_TRAITEMENT]])
  } else rep(TRUE, nrow(units))
  noms <- character(0); raisons <- character(0)
  ecarte <- function(nom, raison) {
    noms <<- c(noms, nom); raisons <<- c(raisons, raison)
  }
  for (v in cand) {
    x <- units[[v]][comp]
    ok <- x[!is.na(x)]
    if (identical(v, "P2") && "p2_provenance" %in% names(units)) {
      pv <- units$p2_provenance[comp]
      pv <- pv[!is.na(pv)]
      if (length(pv) && all(grepl("^ifn_prod", pv))) { ecarte(v, "redondante_ser"); next }
    }
    if (length(x) == 0L || mean(is.na(x)) >= 0.5) { ecarte(v, "peu_renseignee"); next }
    varie <- if (is.numeric(ok)) {
      length(ok) > 1L && diff(range(ok)) > 1e-9 * max(1, abs(mean(ok)))
    } else length(unique(ok)) > 1L
    if (!isTRUE(varie)) ecarte(v, "constante")
  }
  list(retenues = setdiff(cand, noms),
       ecartees = data.frame(nom = noms, raison = raisons, stringsAsFactors = FALSE))
}

#' Plafond d'ajout des covariables du livrable et UGF sans valeur (mission 314)
#'
#' Actif seulement quand `units` porte une bande du livrable (`hydric` /
#' `bioclim`) : sans livrable, rien ne change. (1) **Plafond** : les covariables
#' retenues sans livrable ne sont JAMAIS retirees ; `hydric` puis `bioclim` ne sont
#' ajoutees que tant que le total reste < `min(EG_COV_MAX, floor(n_comparees /
#' EG_COV_UGF_PAR_COV))` ; les autres sont ecartees (`au_dela_nombre_permis`).
#' (2) **UGF sans valeur** de station (`NA`) : le coeur les retire de TOUTE la
#' comparaison ; on les compte pour le dire. Si ce retrait ferait passer un groupe
#' de `EG_MIN_PAR_TRAITEMENT` ou plus a moins que ce minimum, les covariables du
#' livrable sont ecartees (`exclusion_ugf`) plutot que de perdre la comparaison.
#'
#' @param units Sortie de [effet_gestion_unites()].
#' @param retenues Covariables retenues par [.eg_covariables_retenues()].
#' @return Liste `retenues`, `ecartees` (data.frame `nom`, `raison`),
#'   `utilisees` (covariables du livrable gardees), `n_sans_valeur`, `n_comparees`.
#' @noRd
.eg_plafonner_station <- function(units, retenues) {
  vide <- data.frame(nom = character(0), raison = character(0), stringsAsFactors = FALSE)
  rien <- list(retenues = retenues, ecartees = vide, utilisees = character(0),
               n_sans_valeur = 0L, n_comparees = NA_integer_)
  if (!any(EG_COV_LIVRABLE %in% names(units))) return(rien)
  tr <- if (EG_COLONNE_TRAITEMENT %in% names(units)) as.character(units[[EG_COLONNE_TRAITEMENT]]) else rep("x", nrow(units))
  comp <- !is.na(tr)
  nom <- character(0); raison <- character(0)
  ecarte <- function(n, r) { nom <<- c(nom, n); raison <<- c(raison, r) }
  base <- setdiff(retenues, EG_COV_LIVRABLE)
  cand <- intersect(EG_COV_LIVRABLE, retenues)
  permis <- min(EG_COV_MAX, sum(comp) %/% EG_COV_UGF_PAR_COV)
  places <- max(0L, permis - length(base))
  liv <- cand[seq_len(min(places, length(cand)))]
  for (n in setdiff(cand, liv)) ecarte(n, "au_dela_nombre_permis")
  sans <- if (length(liv)) {
    comp & Reduce(`|`, lapply(liv, function(v) is.na(units[[v]])))
  } else rep(FALSE, nrow(units))
  if (any(sans)) {
    avant <- table(tr[comp]); apres <- table(tr[comp & !sans])
    apres <- apres[names(avant)]; apres[is.na(apres)] <- 0L
    if (any(avant >= EG_MIN_PAR_TRAITEMENT & apres < EG_MIN_PAR_TRAITEMENT)) {
      for (n in liv) ecarte(n, "exclusion_ugf")
      liv <- character(0); sans[] <- FALSE
    }
  }
  list(retenues = c(base, liv),
       ecartees = data.frame(nom = nom, raison = raison, stringsAsFactors = FALSE),
       utilisees = liv, n_sans_valeur = as.integer(sum(sans)),
       n_comparees = as.integer(sum(comp)))
}

#' Erreur du coeur traduite en code de l'application
#'
#' Les erreurs connues du coeur deviennent un code (traduit a l'ecran) ; une
#' erreur inconnue devient `calcul_impossible`, son texte brut part au journal.
#' @noRd
.eg_erreur_code <- function(message) {
  m <- tolower(strip_ansi(as.character(message)))
  if (grepl("contrasts can be applied only to factors|au moins deux niveaux", m)) {
    return("station_homogene")
  }
  if (grepl("needs at least two levels", m)) return("un_seul_type")
  cli::cli_alert_warning("effet_gestion : erreur du coeur ({message})")
  "calcul_impossible"
}

#' Calcule l'effet de la gestion par le coeur
#'
#' Appelle `nemeton::effet_gestion(units, traitement = "type_gestion",
#' reference = reference, covariables = <retenues>)`. Les covariables sans
#' variation sont ecartees avant l'appel ([.eg_covariables_retenues()]) et
#' rendues dans `ecartees`. S'il n'en reste aucune (station homogene), le coeur est
#' appele avec `covariables = character(0)` : comparaison NON AJUSTEE
#' (`ajustement = "aucun"`). Les erreurs du coeur
#' ne remontent pas : elles sont rendues dans `erreur`, en code.
#'
#' @param units Sortie de [effet_gestion_unites()].
#' @param reference Niveau de reference de `type_gestion`, ou `NULL` (le coeur
#'   prend le plus frequent).
#' @param fn Fonction de calcul, le coeur par defaut (doublure en test).
#' @return Une liste : `resume` (data.frame du coeur, `NULL` si erreur),
#'   `reference`, `ajustement` (`aucun` ou `aipw`), `apprenant`, `covariables`, `ecartees`, `sans_station` (aucune donnee de station), `station` (`NULL` sans livrable utilise ; sinon `utilisees`, `n_sans_valeur`, `producteur`, `ser`, `statut`, `part_extrapolee`), `erreur` (`NULL`, ou un
#'   code : `sans_unites`, `station_homogene`,
#'   `un_seul_type`, `calcul_impossible`).
#' @noRd
effet_gestion_calculer <- function(units, reference = NULL,
                                   fn = nemeton::effet_gestion) {
  ecartees <- data.frame(nom = character(0), raison = character(0))
  rien <- function(erreur) list(resume = NULL, reference = reference,
                                apprenant = NA_character_, covariables = character(0),
                                ecartees = ecartees, erreur = erreur)
  if (is.null(units) || !is.data.frame(units) || nrow(units) == 0L) {
    return(rien("sans_unites"))
  }
  # Aucune donnee de station : comparaison NON AJUSTEE, bandeau prudent
  # (`sans_station`), plus une erreur (mission 303b).
  sans_station <- length(.eg_covariables(units)) == 0L
  tri <- .eg_covariables_retenues(units)
  # Livrable de station : plafond de covariables et UGF sans valeur (mission 314).
  plan <- .eg_plafonner_station(units, tri$retenues)
  tri$retenues <- plan$retenues
  ecartees <- rbind(tri$ecartees, plan$ecartees)
  station <- if (length(plan$utilisees) || plan$n_sans_valeur > 0L ||
                 any(plan$ecartees$nom %in% EG_COV_LIVRABLE)) {
    c(attr(units, "station"), list(utilisees = plan$utilisees,
                                   n_sans_valeur = plan$n_sans_valeur,
                                   n_comparees = plan$n_comparees))
  }
  # Station homogene : comparaison NON AJUSTEE du coeur (>= 2026.12.19),
  # `covariables = character(0)`, au lieu de s'arreter (mission 291b).
  res <- tryCatch(
    fn(units, traitement = EG_COLONNE_TRAITEMENT, reference = reference,
       covariables = tri$retenues),
    error = function(e) e)
  if (inherits(res, "error")) return(rien(.eg_erreur_code(conditionMessage(res))))
  resume <- as.data.frame(res$resume, stringsAsFactors = FALSE)
  ajustement <- if ("ajustement" %in% names(resume) && nrow(resume) > 0L) {
    as.character(resume$ajustement[1])
  } else if (length(tri$retenues) == 0L) "aucun" else "aipw"
  list(resume = resume, ajustement = ajustement,
       reference = res$reference %||% reference,
       apprenant = res$apprenant %||% NA_character_,
       covariables = res$covariables %||% tri$retenues,
       ecartees = ecartees,
       sans_station = sans_station,
       station = station,
       erreur = NULL)
}

#' Libelle d'un type de gestion
#' @param type Vecteur de types (`UG_TYPES_GESTION`).
#' @param i18n Objet i18n.
#' @noRd
effet_gestion_libelle_type <- function(type, i18n) {
  vapply(as.character(type), function(t) {
    if (is.na(t) || !t %in% UG_TYPES_GESTION) return(if (is.na(t)) "" else t)
    i18n$t(paste0("ug_gestion_", t))
  }, character(1), USE.NAMES = FALSE)
}

#' Cle i18n du statut d'un contraste non calcule
#' @noRd
.eg_cle_statut <- function(statut) {
  switch(as.character(statut),
    recouvrement_insuffisant = "eg_st_recouvrement",
    trop_peu_unites = "eg_st_trop_peu",
    sans_variation = "eg_st_sans_variation",
    "eg_st_inconnu")
}

#' Nombre a une decimale, virgule en francais
#' @noRd
.eg_nombre <- function(x, language = "fr") {
  out <- formatC(x, format = "f", digits = 1)
  if (!identical(language, "en")) out <- sub(".", ",", out, fixed = TRUE)
  out[is.na(x)] <- ""
  out
}

#' Libelle de famille depuis la colonne `famille_*`
#' @noRd
.eg_libelle_famille <- function(col, language = "fr") {
  vapply(as.character(col), function(cl) {
    for (code in names(INDICATOR_FAMILIES)) {
      if (identical(get_famille_col(code), cl)) {
        fam <- INDICATOR_FAMILIES[[code]]
        return(if (identical(language, "en")) fam$name_en else fam$name_fr)
      }
    }
    cl
  }, character(1), USE.NAMES = FALSE)
}

#' Tableau a afficher : « ce que la gestion a produit sur ce massif »
#'
#' Une ligne par contraste et par famille calculee ; l'intervalle a 90 %
#' (`ic_bas` - `ic_haut`) est la colonne **avant** l'effet. Un contraste dont le
#' `statut` n'est pas `calcule` tient en UNE ligne : le statut traduit dans la
#' colonne de l'intervalle, rien d'autre (ni effet, ni effectifs), sauf
#' `sans_variation` : une ligne par famille, effet et effectifs affiches, le
#' statut traduit tenant lieu d'intervalle (jamais de « NA »).
#'
#' @param resume Le `resume` rendu par le coeur.
#' @param i18n Objet i18n (la langue en vient : `i18n$language`).
#' @param ajustement `"aucun"` : la colonne d'effet porte « difference de
#'   moyennes (Welch, IC 90 %) » ; sinon « effet moyen ».
#' @return Un data.frame de chaines, colonnes deja titrees, ou `NULL` si `resume`
#'   est vide.
#' @noRd
effet_gestion_tableau <- function(resume, i18n, ajustement = "aipw") {
  if (is.null(resume) || !is.data.frame(resume) || nrow(resume) == 0L) return(NULL)
  lang <- i18n$language %||% "fr"
  tiret <- "\u2013"
  lignes <- list()
  vus <- character(0)
  for (i in seq_len(nrow(resume))) {
    r <- resume[i, , drop = FALSE]
    gestion <- effet_gestion_libelle_type(r$traitement, i18n)
    if (identical(as.character(r$statut), "sans_variation")) {
      # Effet affiche, aucun intervalle (jamais de « NA »), quelle que soit la voie.
      lignes[[length(lignes) + 1L]] <- c(
        gestion, .eg_libelle_famille(r$resultat, lang),
        i18n$t(.eg_cle_statut(r$statut)), .eg_nombre(r$effet_moyen, lang),
        sprintf("%d / %d", as.integer(r$n_traite), as.integer(r$n_reference)))
      next
    }
    if (!identical(as.character(r$statut), "calcule")) {
      cle <- paste(r$traitement, r$statut)
      if (cle %in% vus) next
      vus <- c(vus, cle)
      lignes[[length(lignes) + 1L]] <- c(
        gestion, i18n$t("eg_toutes_familles"), i18n$t(.eg_cle_statut(r$statut)), "", "")
      next
    }
    lignes[[length(lignes) + 1L]] <- c(
      gestion,
      .eg_libelle_famille(r$resultat, lang),
      sprintf("%s %s %s", .eg_nombre(r$ic_bas, lang), tiret, .eg_nombre(r$ic_haut, lang)),
      .eg_nombre(r$effet_moyen, lang),
      sprintf("%d / %d", as.integer(r$n_traite), as.integer(r$n_reference)))
  }
  out <- as.data.frame(do.call(rbind, lignes), stringsAsFactors = FALSE)
  names(out) <- c(i18n$t("eg_col_gestion"), i18n$t("eg_col_famille"),
                  i18n$t("eg_col_ic"),
                  i18n$t(if (identical(ajustement, "aucun")) "eg_col_effet_brut" else "eg_col_effet"), i18n$t("eg_col_n"))
  out
}
