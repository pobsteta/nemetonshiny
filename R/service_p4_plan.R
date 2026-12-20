# Plan d'actions P4 : redaction par le LLM, validation, persistance (hors Shiny).
#
# Aucune logique metier ici (spec 072 du coeur, par. 15 ; mission 105). Le coeur
# fait foi pour tout calcul : candidates, options, `p4_net_apres`, priorite.
# Ce service ASSEMBLE les entrees du coeur (`p4_actions_candidates()`,
# `p4_options()`, `p4_prioriser()`, `p4_contexte_llm()`), demande au LLM de
# CHOISIR une option fournie par UGF et de la REDIGER, valide la sortie contre
# un schema strict, et se replie sur le plan degrade du coeur si la reponse est
# non conforme ou si l'API est absente. Il ne recalcule rien et ne reordonne pas
# les priorites.
#
# Le plan P4 vit dans `data/plan_p4.json`, a cote (et distinct) de
# `data/action_plan.json` : un projet existant se charge a l'identique.

# ---- Constantes -------------------------------------------------------

#' On-disk schema version of the P4 plan
#' @noRd
P4_PLAN_SCHEMA_VERSION <- 1L

#' Tables an action can go to (core vocabulary)
#' @noRd
.P4_PLAN_TABLEAUX <- c("coupes", "travaux", "aucun")

#' Statuses of a P4 plan action (same words as the Kanban action plan)
#' @noRd
.P4_PLAN_STATUTS <- c("proposee", "validee", "abandonnee")

#' Origins of a P4 plan: written by the LLM, or the core's degraded plan
#' @noRd
.P4_PLAN_ORIGINES <- c("llm", "repli")

#' Origins of one action: the LLM, the degraded plan (the user picks the option),
#' or a candidate action of the core for a UGF without option
#' @noRd
.P4_PLAN_ORIGINES_ACTION <- c("llm", "repli", "coeur")

#' Priority lists of the core an action belongs to (`autre`: in none of them;
#' `sans_option`: a candidate of the core for a UGF without option)
#' @noRd
.P4_PLAN_LISTES <- c("principal", "concentrante", "acquisition", "autre", "sans_option")

#' Options an action can carry (the core's options, plus the acquisition)
#' @noRd
.P4_PLAN_OPTIONS <- c("conserver", "intervenir", "convertir", "acquisition")

#' Pseudo-option of a "signal only" UGF: the core's acquisition action
#' @noRd
.P4_OPTION_ACQUISITION <- "acquisition"

#' Exact set of fields of one LLM action (brief B9)
#' @noRd
.P4_PLAN_CHAMPS_LLM <- c("ugf", "option", "tableau", "libelle", "annee",
                         "justification", "arbitrage", "conflit_profils",
                         "statut")

#' Weight of the economic argument, by profile (brief B8)
#' @noRd
.P4_POIDS <- c("fort", "moyen", "faible")

#' Length bounds of the free texts
#' @noRd
.P4_LIBELLE_MAX <- 200L
.P4_TEXTE_MAX <- 2000L


# ---- Profil -----------------------------------------------------------

#' P4 block of an expert profile
#'
#' Rules (FR and EN) and `poids_p4` come from the profile's YAML. A profile
#' without a `p4` block (a user profile written before this version) borrows the
#' generalist's rules and gets the weight `moyen`: never an error.
#'
#' @param profil Profile key.
#' @return `list(regles = list(fr, en), poids = "fort"|"moyen"|"faible")`.
#' @noRd
p4_plan_bloc_profil <- function(profil = "generalist") {
  profils <- get_expert_profiles()
  bloc <- profils[[profil]]$p4
  repli <- profils[["generalist"]]$p4
  regles <- bloc$regles %||% repli$regles
  poids <- as.character(bloc$poids_p4 %||% "moyen")[1L]
  if (!poids %in% .P4_POIDS) poids <- "moyen"
  list(
    regles = list(
      fr = as.character(unlist(regles$fr %||% character(0))),
      en = as.character(unlist(regles$en %||% character(0)))),
    poids = poids)
}

#' `garde_profil` hook of the core, from a profile's alert threshold
#'
#' Brief B6, guard 3: the thresholds of the profiles take precedence over P4
#' and cross to the core through `garde_profil`. A profile may carry
#' `p4: {seuil_p4_net_min: <proportion>}`: an option whose net yield after the
#' action falls below it is set aside (`ecartee_profil`). No shipped profile
#' sets one yet (see the alignment note), so this returns `NULL` unless a user
#' profile does.
#'
#' @param profil Profile key.
#' @return `NULL`, or a function of the options table (one logical per row,
#'   `TRUE` = keep).
#' @noRd
p4_plan_garde_profil <- function(profil = "generalist") {
  seuil <- suppressWarnings(as.numeric(get_expert_profiles()[[profil]]$p4$seuil_p4_net_min))
  if (length(seuil) != 1L || is.na(seuil)) return(NULL)
  function(x) {
    v <- if ("p4_net_apres" %in% names(x)) x$p4_net_apres else rep(NA_real_, nrow(x))
    is.na(v) | v >= seuil
  }
}


# ---- Etages 1 et 2 : appel du coeur -----------------------------------

#' Run an expression with the core's alerts and messages swallowed
#' @noRd
.p4_silencieux <- function(expr) {
  withCallingHandlers(
    suppressMessages(expr),
    warning = function(w) invokeRestart("muffleWarning"))
}

#' Rules of the core, overridden by the project when it carries some
#' @noRd
p4_regles_projet <- function(project) {
  sur <- project$metadata$p4_regles_actions
  if (is.null(sur) || !length(sur)) return(nemeton::p4_regles_actions())
  nemeton::p4_regles_actions(surcharge = sur)
}

#' What the LLM may choose from, for each UGF
#'
#' One row per (UGF, choice): the core's retainable options, plus, for a UGF
#' flagged "signal only", the single acquisition action of the core (`origine`
#' `signal`) under the pseudo-option `acquisition`.
#'
#' @param options Output of `nemeton::p4_options()`.
#' @param candidates Output of `nemeton::p4_actions_candidates()`.
#' @return A data.frame (`ug_id`, `option`, `tableau`, `recolte`, `p4_net_apres`,
#'   `dominee`, `garde`, `arbitrage_axes`, `libelle_coeur`, `acquisition`).
#' @noRd
.p4_plan_choix <- function(options, candidates) {
  ecols <- grep("^effet_", names(options), value = TRUE)
  vide <- data.frame(ug_id = character(0), option = character(0),
                     tableau = character(0), recolte = logical(0),
                     p4_net_apres = numeric(0), delta_p4 = numeric(0),
                     dominee = logical(0), dominee_par = character(0),
                     garde = character(0), arbitrage_axes = character(0),
                     libelle_coeur = character(0), acquisition = logical(0),
                     stringsAsFactors = FALSE)
  for (k in ecols) vide[[k]] <- character(0)
  op <- options[options$statut %in% "retenable", , drop = FALSE]
  a <- if (nrow(op)) {
    d <- data.frame(ug_id = as.character(op$ugf), option = as.character(op$option),
                    tableau = as.character(op$tableau), recolte = as.logical(op$recolte),
                    p4_net_apres = as.numeric(op$p4_net_apres),
                    delta_p4 = as.numeric(op$delta_p4),
                    dominee = as.logical(op$dominee),
                    dominee_par = as.character(op$dominee_par),
                    garde = as.character(op$garde),
                    arbitrage_axes = as.character(op$arbitrage_axes),
                    libelle_coeur = as.character(op$libelle),
                    acquisition = FALSE, stringsAsFactors = FALSE)
    for (k in ecols) d[[k]] <- as.character(op[[k]])
    d
  } else vide
  sig <- candidates[candidates$origine %in% "signal", , drop = FALSE]
  sig <- sig[!duplicated(sig$ugf), , drop = FALSE]
  b <- if (nrow(sig)) {
    d <- data.frame(ug_id = as.character(sig$ugf), option = .P4_OPTION_ACQUISITION,
                    tableau = as.character(sig$tableau), recolte = as.logical(sig$recolte),
                    p4_net_apres = NA_real_, delta_p4 = NA_real_,
                    dominee = FALSE, dominee_par = NA_character_,
                    garde = NA_character_, arbitrage_axes = NA_character_,
                    libelle_coeur = as.character(sig$libelle),
                    acquisition = TRUE, stringsAsFactors = FALSE)
    for (k in ecols) d[[k]] <- NA_character_
    d
  } else vide
  rbind(a, b)
}

#' i18n key of the message for an error raised while preparing the plan
#'
#' Known errors of the core get a precise message; any other falls back to a
#' generic one (the raw text goes to the session log, see `mod_p4_plan`).
#' @param e A condition.
#' @return An i18n key.
#' @noRd
.p4_plan_erreur_cle <- function(e) {
  if (inherits(e, "nemeton_p4_regles_invalides")) return("p4p_err_regles")
  if (inherits(e, "nemeton_p4_parametres_invalides")) return("p4p_err_parametres")
  if (inherits(e, "nemeton_p4_vocation_inconnue")) return("p4p_err_vocation")
  # `.p4_exiger()` du coeur : colonnes requises absentes.
  if (inherits(e, "nemeton_p4_entree_invalide")) return("p4p_err_colonnes")
  "p4p_err_preparation_inconnue"
}

#' Message shown for a preparation error; the raw text goes to the session log
#' @param e A condition.
#' @param i18n An i18n object.
#' @return The translated message.
#' @noRd
.p4_plan_erreur_texte <- function(e, i18n) {
  cli::cli_alert_danger("P4 plan preparation failed: {conditionMessage(e)}")
  i18n$t(.p4_plan_erreur_cle(e))
}

#' Prepare the plan: the core's stages 1 and 2, the context, the prompts
#'
#' @param project A project list.
#' @param res Output of [p4_calculer()] (computed with the family scores, for
#'   the Pareto axes).
#' @param profil Expert profile key.
#' @param language `"fr"` or `"en"`.
#' @param horizon_annees Horizon of the plan, in years.
#' @return `NULL` when P4 is absent or failed (nothing to plan), else a list:
#'   `contexte` (the core's B7 objects, one per UGF, `ugf_<n>` identifiers
#'   only), `correspondance`, `candidates`, `options`, `priorisation`, `choix`,
#'   `ud`, `regles`, `profil`, `language`, `annee_base`, `horizon_annees`,
#'   `system`, `prompt`.
#' @noRd
p4_plan_preparer <- function(project, res, profil = "generalist", language = "fr",
                             horizon_annees = 20L) {
  if (is.null(res) || !is.null(res$erreur) || is.null(res$units$P4)) return(NULL)
  u <- res$units
  # Seules les UGF avec un P4 calcule entrent dans le plan (capital et gain
  # connus : pas de prix, pas de plan pour elles).
  ud <- u[u$p4_declaree %in% TRUE & !is.na(u$P4), , drop = FALSE]
  if (!nrow(ud)) return(NULL)
  rownames(ud) <- NULL
  if (!profil %in% names(get_expert_profiles())) profil <- "generalist"

  regles <- p4_regles_projet(project)
  params <- p4_parametres_projet(project)
  pareto <- as.character(ud$p4_pareto_statut)
  axes <- res$pareto$axes %||% character(0)
  garde <- p4_plan_garde_profil(profil)

  coeur <- .p4_silencieux({
    cand <- nemeton::p4_actions_candidates(ud, pareto, res$ruine, regles, params,
                                           id_field = "ug_id", garde_profil = garde)
    # Le coeur rend le capital et le gain EFFECTIVEMENT utilises (fournis ou
    # tires des prix) dans `p4_capital` / `p4_gain_valeur`, jamais dans
    # `capital` / `gain_valeur` (mission 295).
    opt <- nemeton::p4_options(ud, regles, res$ruine, axes = axes, parametres = params,
                               id_field = "ug_id", garde_profil = garde,
                               capital_field = "p4_capital", gain_field = "p4_gain_valeur")
    pri <- nemeton::p4_prioriser(ud, pareto, res$ruine, params, id_field = "ug_id",
                                 capital_field = "p4_capital")
    ctx <- nemeton::p4_contexte_llm(ud, pareto, res$ruine, regles, axes,
                                    parametres = params, id_field = "ug_id",
                                    priorisation = pri, candidates = cand,
                                    options = opt)
    list(cand = cand, opt = opt, pri = pri, ctx = ctx)
  })
  corr <- attr(coeur$ctx, "correspondance")
  choix <- .p4_plan_choix(coeur$opt, coeur$cand)
  contexte <- .p4_plan_enrichir_contexte(coeur$ctx, corr, choix)

  prep <- list(
    contexte = contexte, correspondance = corr, candidates = coeur$cand,
    options = coeur$opt, priorisation = coeur$pri, choix = choix, ud = ud,
    regles = list(version_regles = regles$version,
                  version_parametres = (params %||% nemeton::p4_parametres())$version,
                  provisoire = isTRUE(regles$provisoire)),
    vocations_recolte = as.character(regles$vocations_recolte),
    profil = profil, language = language,
    annee_base = .annee_courante(), horizon_annees = as.integer(horizon_annees))
  p <- p4_plan_prompts(prep)
  prep$system <- p$system
  prep$prompt <- p$prompt
  prep
}

#' Add to the core's context what the LLM needs to pick coherently
#'
#' For each option, its `tableau` and whether it harvests (closed lists of the
#' core, no free text); for a UGF whose choice is the acquisition, that choice
#' (read from `choix`, the very table the validator uses). The numbers and identifiers of the core are left untouched.
#' @noRd
.p4_plan_enrichir_contexte <- function(ctx, corr, choix) {
  ids <- corr$ugf[match(vapply(ctx, function(x) x$ugf, character(1)), corr$ugf_contexte)]
  for (i in seq_along(ctx)) {
    ch <- choix[choix$ug_id == ids[i], , drop = FALSE]
    # La branche suit ce que le LLM peut CHOISIR (le meme `choix` que le
    # validateur), pas le drapeau `signal_seulement` du coeur.
    if (any(ch$acquisition)) {
      ctx[[i]]$options <- lapply(seq_len(nrow(ch)), function(k) {
        list(id = ch$option[k], tableau = ch$tableau[k], recolte = ch$recolte[k])
      })
    } else if (!length(ctx[[i]]$options) && nrow(ch)) {
      # Mission 306 : le validateur ATTEND une action pour toute UGF qui a un
      # choix ; si le contexte du coeur n'en montre aucune, l'IA lirait
      # "options vide : ne produis aucune action". On lui donne les options
      # du meme `choix` que le validateur.
      ctx[[i]]$options <- lapply(seq_len(nrow(ch)), function(k) {
        list(id = ch$option[k], tableau = ch$tableau[k], recolte = ch$recolte[k])
      })
    } else {
      ctx[[i]]$options <- lapply(ctx[[i]]$options, function(o) {
        k <- match(o$id, ch$option)
        c(o, list(tableau = ch$tableau[k], recolte = ch$recolte[k]))
      })
    }
  }
  attr(ctx, "correspondance") <- corr
  ctx
}


# ---- Prompts ----------------------------------------------------------

#' JSON schema of the answer, as text, for the prompt
#' @noRd
.p4_plan_schema_texte <- function(prep) {
  paste(
    "JSON schema (return ONLY this object, no prose, no extra field):",
    "{",
    '  "actions": [',
    "    {",
    '      "ugf": <an "ugf" identifier of the context>,',
    '      "option": <the id of ONE option listed for that UGF>,',
    '      "tableau": <"coupes" | "travaux" | "aucun">,',
    '      "libelle": <short title of the action>,',
    sprintf('      "annee": <a year between %d and %d, e.g. "%d">,',
            prep$annee_base, prep$annee_base + prep$horizon_annees, prep$annee_base),
    '      "justification": <2 to 4 sentences, P4 figures quoted as given>,',
    '      "arbitrage": <what the option gains and what it costs on the other axes>,',
    sprintf('      "conflit_profils": [<profile keys among %s that would have chosen otherwise, or []>],',
            paste(sprintf('"%s"', .p4_plan_profils_connus()), collapse = ", ")),
    '      "statut": "proposee"',
    "    }",
    "  ]",
    "}",
    sep = "\n")
}

#' Profile keys the LLM may name in `conflit_profils`
#' @noRd
.p4_plan_profils_connus <- function() {
  setdiff(names(get_expert_profiles()), .INTERNAL_EXPERT_KEYS)
}

#' System and user prompts of the P4 plan
#'
#' Two profiles given the same context differ ONLY by the system prompt (the
#' profile's text, its P4 rules and its weight): the user prompt is built from
#' the core's context and the schema alone.
#' @noRd
p4_plan_prompts <- function(prep) {
  fr <- identical(prep$language, "fr")
  lang_param <- if (fr) "fran\u00e7ais" else "English"
  bloc <- p4_plan_bloc_profil(prep$profil)
  regles <- bloc$regles[[if (fr) "fr" else "en"]]
  poids <- if (fr) {
    switch(bloc$poids,
      fort = "Ton profil accorde un poids FORT \u00e0 l'argument \u00e9conomique : \u00e0 diagnostic \u00e9gal, pr\u00e9f\u00e8re l'option qui am\u00e9liore le plus le rendement net.",
      moyen = "Ton profil accorde un poids MOYEN \u00e0 l'argument \u00e9conomique : pond\u00e8re-le avec les effets sur les autres axes.",
      faible = "Ton profil accorde un poids FAIBLE \u00e0 l'argument \u00e9conomique : privil\u00e9gie les effets sur les autres axes tant que l'option reste non domin\u00e9e.")
  } else {
    switch(bloc$poids,
      fort = "Your profile gives the economic argument a STRONG weight: all else equal, prefer the option that improves the net yield most.",
      moyen = "Your profile gives the economic argument a MEDIUM weight: weigh it against the effects on the other axes.",
      faible = "Your profile gives the economic argument a LOW weight: favour the effects on the other axes as long as the option is not dominated.")
  }
  system <- paste(
    c(build_system_prompt(lang_param, expert = prep$profil),
      if (fr) "Tu r\u00e9diges un plan d'actions \u00e0 partir d'un diagnostic P4 d\u00e9j\u00e0 calcul\u00e9. R\u00e8gles :" else
        "You draft an action plan from an already computed P4 diagnosis. Rules:",
      paste0("- ", regles), poids,
      if (fr) sprintf("Ne nomme jamais ton propre profil (\u00ab %s \u00bb) dans conflit_profils.", prep$profil) else
        sprintf("Never name your own profile (\"%s\") in conflit_profils.", prep$profil)),
    collapse = "\n")
  contexte <- prep$contexte
  attributes(contexte) <- NULL
  ctx <- jsonlite::toJSON(contexte, auto_unbox = TRUE, na = "null",
                          null = "null", digits = NA, pretty = TRUE)
  intro <- if (fr) {
    paste0("Contexte P4 (JSON, un objet par UGF ; \u00ab options \u00bb vide : ne produis aucune action pour cette UGF ; ",
           "l'ordre de priorit\u00e9 est fix\u00e9, tu peux le commenter). ",
           "Produis exactement une action par UGF qui a au moins une option.")
  } else {
    paste0("P4 context (JSON, one object per UGF; empty \"options\": produce no action for that UGF; ",
           "the priority order is fixed, you may comment on it). ",
           "Produce exactly one action per UGF that has at least one option.")
  }
  list(system = system,
       prompt = paste(intro, "", as.character(ctx), "", .p4_plan_schema_texte(prep), sep = "\n"))
}


# ---- Etage 3 : validation de la reponse -------------------------------

#' Extract the JSON object of a (possibly noisy) answer
#' @noRd
.p4_plan_extraire_json <- function(texte) {
  if (!is.character(texte) || length(texte) != 1L || is.na(texte) || !nzchar(trimws(texte))) {
    return(NULL)
  }
  essai <- function(x) tryCatch(jsonlite::fromJSON(x, simplifyVector = FALSE), error = function(e) NULL)
  # 1. Un bloc ```json (ou ```) : le premier qui se lit.
  blocs <- regmatches(texte, gregexpr("(?s)```(?:json)?[ \\t]*\\r?\\n?(.*?)```", texte, perl = TRUE))[[1L]]
  for (b in blocs) {
    r <- essai(sub("```$", "", sub("^```(?:json)?[ \\t]*\\r?\\n?", "", b, perl = TRUE)))
    if (is.list(r) && !is.null(names(r))) return(r)
  }
  # 2. Sinon le premier objet `{...}` qui se lit : on essaie chaque accolade
  #    ouvrante avec chaque accolade fermante, de la plus longue a la plus courte.
  ch <- strsplit(texte, "", fixed = TRUE)[[1L]]
  ouv <- which(ch == "{")
  fer <- which(ch == "}")
  n <- 0L
  for (o in ouv) {
    for (f in rev(fer[fer > o])) {
      n <- n + 1L
      if (n > 400L) return(NULL)
      r <- essai(paste(ch[o:f], collapse = ""))
      if (is.list(r) && !is.null(names(r))) return(r)
    }
  }
  NULL
}

#' Is `x` a non-empty single string within a length bound?
#' @noRd
.p4_texte_ok <- function(x, max) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x)) && nchar(x) <= max
}

#' Normalise a year or a period: `"2031"` or `"2031-2033"`, in range
#'
#' @return The normalised string, or `NA_character_` when invalid.
#' @noRd
.p4_annee_normaliser <- function(x, annee_base, horizon_annees) {
  if (is.list(x) || length(x) != 1L || is.na(x)) return(NA_character_)
  if (is.numeric(x)) {
    if (x != round(x)) return(NA_character_)
    x <- as.character(as.integer(x))
  }
  if (!is.character(x)) return(NA_character_)
  x <- trimws(x)
  if (!grepl("^[0-9]{4}(-[0-9]{4})?$", x)) return(NA_character_)
  a <- as.integer(strsplit(x, "-", fixed = TRUE)[[1L]])
  if (any(a < annee_base | a > annee_base + horizon_annees) || a[length(a)] < a[1L]) {
    return(NA_character_)
  }
  x
}

#' Validate the LLM answer against the schema and the core's invariants
#'
#' The whole answer is rejected on the first non-conforming action: one reason
#' per violation, never a partial acceptance. Checked: parsable JSON with an
#' `actions` array; the exact field set; `statut` equal to `proposee`; a known
#' UGF (`ugf_<n>` of the context), once; an option PROVIDED for that UGF (a
#' "signal only" UGF accepts only `acquisition`); a `tableau` in the core's
#' vocabulary and coherent with the core's invariant (harvest if and only if
#' `coupes`); the `tableau` equal to the core's for the chosen option; no cut outside the vocations of the rules; every UGF that has a
#' choice answered; `annee` in range; `conflit_profils` among known profiles other than the current one (deduplicated).
#'
#' @param reponse Raw text of the LLM.
#' @param prep Output of [p4_plan_preparer()].
#' @return `list(ok, actions, rejets)`: `rejets` is a list of
#'   `list(code, ugf)` (`ugf` may be `NA`); `actions` the validated answers
#'   (`NULL` when `ok` is `FALSE`).
#' @noRd
p4_plan_valider_reponse <- function(reponse, prep) {
  rejets <- list()
  rej <- function(code, ugf = NA_character_) {
    rejets[[length(rejets) + 1L]] <<- list(code = code, ugf = ugf)
  }
  parsed <- .p4_plan_extraire_json(reponse)
  if (is.null(parsed) || !is.list(parsed) || is.null(names(parsed)) ||
      !identical(names(parsed), "actions") || !is.list(parsed$actions)) {
    return(list(ok = FALSE, actions = NULL,
                rejets = list(list(code = "reponse_illisible", ugf = NA_character_))))
  }
  corr <- prep$correspondance
  ids_ctx <- corr$ugf_contexte
  ug_de <- function(ugf) corr$ugf[match(ugf, ids_ctx)]
  voc_ug <- stats::setNames(as.character(prep$ud$vocation), prep$ud$ug_id)
  profils <- .p4_plan_profils_connus()

  vus <- character(0)
  actions <- list()
  for (a in parsed$actions) {
    if (!is.list(a) || is.null(names(a))) { rej("action_illisible"); next }
    ugf <- if (.p4_texte_ok(a$ugf, 50L)) a$ugf else NA_character_
    manque <- setdiff(.P4_PLAN_CHAMPS_LLM, names(a))
    en_trop <- setdiff(names(a), .P4_PLAN_CHAMPS_LLM)
    if (length(manque)) { rej("champ_manquant", ugf); next }
    if (length(en_trop)) { rej("champ_en_trop", ugf); next }
    if (is.na(ugf) || !ugf %in% ids_ctx) { rej("ugf_inconnue", ugf); next }
    if (ugf %in% vus) { rej("ugf_doublon", ugf); next }
    vus <- c(vus, ugf)
    ug <- ug_de(ugf)
    ch <- prep$choix[prep$choix$ug_id == ug, , drop = FALSE]
    if (!is.character(a$statut) || !identical(a$statut, "proposee")) {
      rej("statut_invalide", ugf); next
    }
    if (!is.character(a$option) || length(a$option) != 1L || !a$option %in% ch$option) {
      rej(if (any(ch$acquisition)) "signal_hors_acquisition" else "option_inventee", ugf)
      next
    }
    k <- match(a$option, ch$option)
    if (!is.character(a$tableau) || length(a$tableau) != 1L || !a$tableau %in% .P4_PLAN_TABLEAUX) {
      rej("tableau_invalide", ugf); next
    }
    # Invariant du coeur : recolte <=> coupes.
    if (identical(a$tableau, "coupes") != isTRUE(ch$recolte[k])) {
      rej("tableau_incoherent", ugf); next
    }
    if (identical(a$tableau, "coupes") && !voc_ug[[ug]] %in% prep$vocations_recolte) {
      rej("coupe_hors_vocation", ugf); next
    }
    # Le tableau est celui du coeur pour l'option retenue, pas un choix du LLM.
    if (!identical(a$tableau, ch$tableau[k])) { rej("tableau_modifie", ugf); next }
    if (!.p4_texte_ok(a$libelle, .P4_LIBELLE_MAX) || !.p4_texte_ok(a$justification, .P4_TEXTE_MAX) ||
        !.p4_texte_ok(a$arbitrage, .P4_TEXTE_MAX)) {
      rej("texte_invalide", ugf); next
    }
    annee <- .p4_annee_normaliser(a$annee, prep$annee_base, prep$horizon_annees)
    if (is.na(annee)) { rej("annee_invalide", ugf); next }
    cp <- a$conflit_profils
    # Profils connus, jamais le profil courant (il ne diverge pas de lui-meme).
    if (!is.list(cp) || !all(vapply(cp, function(z) is.character(z) && length(z) == 1L &&
                                      z %in% setdiff(profils, prep$profil), logical(1)))) {
      rej("conflit_profils_invalide", ugf); next
    }
    actions[[length(actions) + 1L]] <- list(
      ugf = ugf, ug_id = ug, option = a$option, tableau = a$tableau,
      libelle = trimws(a$libelle), annee = annee,
      justification = trimws(a$justification), arbitrage = trimws(a$arbitrage),
      conflit_profils = unique(as.character(unlist(cp))))
  }
  # Toute UGF qui a un choix doit etre repondue.
  attendues <- corr$ugf_contexte[corr$ugf %in% prep$choix$ug_id]
  if (!length(parsed$actions) && length(attendues)) {
    # Mission 306 : JSON valide mais aucune action (au lieu de N motifs identiques).
    rej("reponse_sans_action")
  } else {
    for (m in setdiff(attendues, vus)) rej("ugf_manquante", m)
  }
  if (length(rejets)) return(list(ok = FALSE, actions = NULL, rejets = rejets))
  list(ok = TRUE, actions = actions, rejets = list())
}


# ---- Plan : construction, repli ---------------------------------------

#' One number, or `NA_real_`
#' @noRd
.p4_num <- function(x) {
  if (is.null(x) || !length(x)) return(NA_real_)
  suppressWarnings(as.numeric(x[[1L]]))
}

#' One string, or `NA_character_`
#' @noRd
.p4_chr <- function(x) {
  if (is.null(x) || !length(x) || is.na(x[[1L]])) return(NA_character_)
  as.character(x[[1L]])
}

#' Priority list of each UGF, from the core's `p4_prioriser()` (never recomputed)
#'
#' One list per action, taken from the three lists of the core: `acquisition`,
#' `principal` (main ranking), `concentrante`; a UGF in none of them is
#' `autre`. The position is the one the core gives inside its own list. No
#' order is composed across lists.
#' @param ordre Order of the UGF of the project, for those in no list.
#' @return `list(liste, position)`, one element per `ug_ids`.
#' @noRd
.p4_plan_liste <- function(ug_ids, priorisation, ordre = ug_ids) {
  pos <- function(tab) {
    if (is.null(tab) || !nrow(tab)) return(rep(NA_integer_, length(ug_ids)))
    tab <- tab[order(tab$rang), , drop = FALSE]
    match(ug_ids, tab$ugf)
  }
  a <- pos(priorisation$acquisitions)
  p <- pos(priorisation$principale)
  cc <- pos(priorisation$concentrantes)
  liste <- ifelse(!is.na(a), "acquisition", ifelse(!is.na(p), "principal",
                  ifelse(!is.na(cc), "concentrante", "autre")))
  position <- ifelse(!is.na(a), a, ifelse(!is.na(p), p, ifelse(!is.na(cc), cc, match(ug_ids, ordre))))
  list(liste = liste, position = position)
}

#' Hazard for which a UGF is in the core's `concentrantes` list, or `NA`
#' @noRd
.p4_plan_alea_concentrante <- function(ug, priorisation) {
  co <- priorisation$concentrantes
  if (is.null(co) || !nrow(co)) return(NA_character_)
  k <- match(ug, co$ugf)
  if (is.na(k)) NA_character_ else as.character(co$alea[k])
}

#' The core's options of a UGF, as stored in the action (what the user picks from)
#' @noRd
.p4_plan_options_ug <- function(prep, ug) {
  ch <- prep$choix[prep$choix$ug_id == ug, , drop = FALSE]
  ecols <- grep("^effet_", names(ch), value = TRUE)
  lapply(seq_len(nrow(ch)), function(k) {
    ef <- vapply(ecols, function(e) as.character(ch[[e]][k]), "")
    ef <- ef[!is.na(ef)]
    names(ef) <- sub("^effet_", "", names(ef))
    list(option = ch$option[k], tableau = ch$tableau[k], recolte = ch$recolte[k],
         p4_net_apres = ch$p4_net_apres[k], delta_p4 = ch$delta_p4[k],
         dominee = isTRUE(ch$dominee[k]), dominee_par = .p4_chr(ch$dominee_par[k]),
         garde = .p4_chr(ch$garde[k]),
         arbitrage_axes = as.character(unlist(strsplit(
           stats::na.omit(ch$arbitrage_axes[k]), ",", fixed = TRUE))),
         effets = ef, libelle_coeur = ch$libelle_coeur[k])
  })
}

#' Fields of an action that do not depend on the choice made
#' @noRd
.p4_plan_action_base <- function(prep, ug, li, pos) {
  ud <- prep$ud
  cand <- prep$candidates
  pri <- prep$priorisation$ugf
  i <- match(ug, ud$ug_id)
  ca <- cand[cand$ugf == ug, , drop = FALSE]
  p <- pri[match(ug, pri$ugf), , drop = FALSE]
  list(ug_id = ug, ugf_nom = as.character(ud$label[i]), liste = li, position = pos,
       alea_concentrante = .p4_plan_alea_concentrante(ug, prep$priorisation),
       regles_candidates = as.character(unique(ca$regle)),
       version_parametres = prep$regles$version_parametres,
       version_regles = prep$regles$version_regles,
       regles_provisoires = isTRUE(prep$regles$provisoire),
       p4 = list(
         rendement_net = .p4_num(ud$P4[i]), ecart = .p4_num(ud$p4_ecart[i]),
         decision = .p4_chr(ud$p4_decision[i]),
         alea_dominant = .p4_chr(ud$p4_alea_dominant[i]),
         ndp = .p4_num(ud$p4_ndp[i]),
         signal_seulement = isTRUE(ud$p4_signal_seulement[i]),
         p4_net_apres = NA_real_,
         rang = if (nrow(p) && !is.na(p$rang)) as.integer(p$rang) else NA_integer_,
         manque_a_gagner_eur_an = if (nrow(p)) .p4_num(p$manque_a_gagner_eur_an) else NA_real_))
}

#' Actions of the UGF that have a choice, from the answers (LLM or degraded)
#'
#' An answer with `option = ""` (degraded plan) leaves the choice to the user: the
#' action carries the core's options and no retained option.
#' @noRd
.p4_plan_actions_choix <- function(reponses, prep, origine) {
  ids <- vapply(reponses, function(r) r$ug_id, character(1))
  lp <- .p4_plan_liste(ids, prep$priorisation, prep$ud$ug_id)
  out <- lapply(seq_along(reponses), function(k) {
    r <- reponses[[k]]
    ug <- r$ug_id
    b <- .p4_plan_action_base(prep, ug, lp$liste[k], lp$position[k])
    ca <- prep$candidates[prep$candidates$ugf == ug, , drop = FALSE]
    principal <- ca[ca$origine %in% c("decision", "signal"), , drop = FALSE]
    ch <- prep$choix[prep$choix$ug_id == ug & prep$choix$option == r$option, , drop = FALSE]
    b$p4$p4_net_apres <- if (nrow(ch)) .p4_num(ch$p4_net_apres) else NA_real_
    c(list(id = paste0("p4_", ug), option = r$option, tableau = r$tableau,
           libelle = r$libelle, annee = r$annee, justification = r$justification,
           arbitrage = r$arbitrage, conflit_profils = r$conflit_profils,
           statut = "proposee", origine = origine, profil = prep$profil,
           modifiee = FALSE, libelle_origine = NA_character_, annee_origine = NA_character_,
           action_id = "",
           regle = if (nrow(principal)) as.character(principal$regle[1L]) else NA_character_,
           garde = .p4_chr(ch$garde),
           arbitrage_axes = as.character(unlist(strsplit(
             stats::na.omit(ch$arbitrage_axes), ",", fixed = TRUE))),
           options = .p4_plan_options_ug(prep, ug)), b)
  })
  out
}

#' One `proposee` action per retained candidate of the core, for each UGF
#' that has no option (no drafting by the LLM)
#'
#' Rule, table, title and P4 values are the candidate's own. A cut stays out of a
#' vocation that does not harvest, as everywhere else.
#' @noRd
.p4_plan_actions_coeur <- function(prep) {
  sans <- setdiff(prep$ud$ug_id, prep$choix$ug_id)
  out <- list()
  for (ug in sans) {
    ca <- prep$candidates[prep$candidates$ugf == ug, , drop = FALSE]
    ca <- ca[!duplicated(ca$action_id), , drop = FALSE]
    voc <- as.character(prep$ud$vocation[match(ug, prep$ud$ug_id)])
    if (nrow(ca)) ca <- ca[!(ca$tableau == "coupes" & !voc %in% prep$vocations_recolte), , drop = FALSE]
    for (k in seq_len(nrow(ca))) {
      b <- .p4_plan_action_base(prep, ug, "sans_option", k)
      b$liste <- "sans_option"
      b$p4$rendement_net <- .p4_num(ca$p4_rendement_net[k])
      b$p4$ecart <- .p4_num(ca$p4_ecart[k])
      b$p4$decision <- .p4_chr(ca$p4_decision[k])
      b$p4$ndp <- .p4_num(ca$p4_ndp[k])
      b$p4$signal_seulement <- isTRUE(ca$p4_signal_seulement[k])
      out[[length(out) + 1L]] <- c(list(
        id = paste0("p4_", ug, "_", ca$action_id[k]), option = "", tableau = as.character(ca$tableau[k]),
        libelle = as.character(ca$libelle[k]), annee = as.character(prep$annee_base),
        justification = "", arbitrage = "", conflit_profils = character(0),
        statut = "proposee", origine = "coeur", profil = prep$profil, modifiee = FALSE,
        libelle_origine = NA_character_, annee_origine = NA_character_,
        action_id = as.character(ca$action_id[k]), regle = as.character(ca$regle[k]),
        garde = NA_character_, arbitrage_axes = character(0), options = list()), b)
    }
  }
  out
}

#' Build the plan actions, in the blocks of the core's lists
#'
#' Blocks: main ranking (core rank), concentrating UGF, acquisitions, the UGF in
#' none of those lists, then the core's own candidates for UGF without option.
#' Inside a block, the core's order; nothing is merged across blocks.
#' @noRd
.p4_plan_actions <- function(reponses, prep, origine) {
  out <- c(.p4_plan_actions_choix(reponses, prep, origine), .p4_plan_actions_coeur(prep))
  bloc <- match(vapply(out, function(a) a$liste, ""), c("principal", "concentrante", "acquisition",
                                                         "autre", "sans_option"))
  pos <- vapply(out, function(a) as.numeric(a$position), 0)
  out <- unname(out[order(bloc, pos)])
  lapply(out, function(a) { a$position <- NULL; a })
}

#' The core's degraded plan: no option retained, the user picks
#'
#' For each UGF that has options, an answer with `option = ""`: nothing is chosen
#' for the user (no ranking of the options by the app), no title, no
#' justification.
#' @return A list of answers, as [p4_plan_valider_reponse()] returns them.
#' @noRd
.p4_plan_repli_reponses <- function(prep) {
  corr <- prep$correspondance
  lapply(unique(prep$choix$ug_id), function(ug) {
    list(ugf = corr$ugf_contexte[match(ug, corr$ugf)], ug_id = ug,
         option = "", tableau = "", libelle = "",
         annee = as.character(prep$annee_base),
         justification = "", arbitrage = "", conflit_profils = character(0))
  })
}

#' Assemble a plan
#' @noRd
.p4_plan_assembler <- function(prep, reponses, origine, rejets = list(), erreur = NA_character_) {
  .p4_plan_normaliser(list(
    version = P4_PLAN_SCHEMA_VERSION,
    genere_le = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    profil = prep$profil, langue = prep$language, origine = origine,
    horizon_annees = prep$horizon_annees, annee_base = prep$annee_base,
    regles = prep$regles, rejets = rejets, erreur = erreur,
    actions = .p4_plan_actions(reponses, prep, origine)))
}

#' Final plan from the LLM's raw answer, or from the failure
#'
#' @param prep Output of [p4_plan_preparer()].
#' @param reponse Raw text of the LLM, or `NULL` when the call failed.
#' @param erreur `NULL`, or the failure of the call (a string or a condition):
#'   the plan is then the degraded one, with `erreur = motif`.
#' @param motif Reason recorded in `plan$erreur` for a failure: `"api"` (no key
#'   or the call failed) or `"erreur"` (an internal error while finalising).
#' @return A plan (`origine` `llm` when the answer conformed, else `repli`,
#'   with the rejection reasons in `rejets`).
#' @noRd
p4_plan_finaliser <- function(prep, reponse = NULL, erreur = NULL, motif = "api") {
  if (!is.null(erreur) || is.null(reponse)) {
    return(.p4_plan_assembler(prep, .p4_plan_repli_reponses(prep), "repli", erreur = motif))
  }
  v <- p4_plan_valider_reponse(reponse, prep)
  if (!v$ok) {
    return(.p4_plan_assembler(prep, .p4_plan_repli_reponses(prep), "repli",
                              rejets = v$rejets, erreur = "reponse_rejetee"))
  }
  .p4_plan_assembler(prep, v$actions, "llm")
}

#' Finalise without ever raising: an internal error gives the degraded plan
#'
#' Last resort: `NULL` when even the degraded plan cannot be built (the caller
#' then reports the failure; nothing is written).
#' @noRd
.p4_plan_finaliser_sur <- function(prep, reponse = NULL, erreur = NULL) {
  tryCatch(
    p4_plan_finaliser(prep, reponse = reponse, erreur = erreur),
    error = function(e) p4_plan_repli_erreur(prep, e))
}

#' Degraded plan after an internal error (`erreur = "erreur"`), or `NULL`
#' @noRd
p4_plan_repli_erreur <- function(prep, e = NULL) {
  tryCatch(p4_plan_finaliser(prep, erreur = e %||% "erreur", motif = "erreur"),
           error = function(e2) NULL)
}

#' Draft the plan: LLM call off the Shiny loop, validation, fallback
#'
#' @param prep Output of [p4_plan_preparer()].
#' @return A promise resolving to a plan, or to `NULL` when even the degraded
#'   plan failed. It never rejects: an API failure or an internal error gives
#'   the degraded plan.
#' @noRd
p4_plan_lancer <- function(prep) {
  lots <- .p4_plan_lots(prep)
  appel <- tryCatch(
    if (length(lots) <= 1L) llm_chat_async(prep$system, prep$prompt)
    else promises::then(
      llm_batch_async(prep$system, lots, retries = 1L, retry_first = TRUE),
      function(r) .p4_plan_fusionner_lots(r)),
    error = function(e) e)
  if (inherits(appel, "error")) {
    return(promises::promise_resolve(.p4_plan_finaliser_sur(prep, erreur = appel)))
  }
  promises::then(appel,
    onFulfilled = function(txt) .p4_plan_finaliser_sur(prep, reponse = txt),
    onRejected = function(e) .p4_plan_finaliser_sur(prep, erreur = e))
}

#' UGF per LLM request (a plan of 50 UGF in one answer is truncated)
#' @noRd
.P4_PLAN_LOT_UGF <- 8L

#' One user prompt per batch of UGF that have an option
#'
#' Mission 306: a single request for a forest of 50 UGF exceeds the output
#' limit of the model, so the answer lacks UGF. The context is cut in batches;
#' the system prompt, the schema and the validation are unchanged.
#' @return A named list of prompts (empty when no UGF has an option).
#' @noRd
.p4_plan_lots <- function(prep, taille = .P4_PLAN_LOT_UGF) {
  ctx <- prep$contexte
  avec <- which(vapply(ctx, function(x) length(x$options) > 0L, logical(1)))
  if (length(avec) <= taille) return(list(tout = prep$prompt))
  groupes <- split(avec, ceiling(seq_along(avec) / taille))
  out <- lapply(groupes, function(idx) {
    p <- prep
    p$contexte <- ctx[idx]
    p4_plan_prompts(p)$prompt
  })
  stats::setNames(out, paste0("lot", seq_along(out)))
}

#' Merge the answers of the batches into one `{"actions": [...]}` text
#'
#' A batch that failed or is unreadable contributes nothing: its UGF are then
#' reported as `ugf_manquante` by the validator, never silently accepted.
#' @param r Output of [.llm_batch_run()].
#' @noRd
.p4_plan_fusionner_lots <- function(r) {
  actions <- list()
  for (txt in r$results) {
    parsed <- .p4_plan_extraire_json(txt)
    if (is.list(parsed) && is.list(parsed$actions)) actions <- c(actions, unname(parsed$actions))
  }
  if (!length(r$results)) stop(r$errors[[1L]] %||% "LLM error", call. = FALSE)
  as.character(jsonlite::toJSON(list(actions = actions), auto_unbox = TRUE, null = "null"))
}


# ---- Plan : format, lecture, ecriture ---------------------------------

#' A free text field: `NULL` and `NA` become `""`
#' @noRd
.p4_txt <- function(x) {
  if (is.null(x) || !length(x) || is.na(x[[1L]])) return("")
  as.character(x[[1L]])
}

#' Put a plan in its canonical types (JSON round trip stable)
#' @noRd
.p4_plan_normaliser <- function(plan) {
  lst <- function(x) if (is.null(x)) list() else unname(as.list(x))
  chr <- function(x) as.character(unlist(x))
  plan$version <- as.integer(plan$version)
  plan$horizon_annees <- as.integer(plan$horizon_annees)
  plan$annee_base <- as.integer(plan$annee_base)
  plan$erreur <- .p4_chr(plan$erreur)
  plan$regles <- list(
    version_regles = .p4_num(plan$regles$version_regles),
    version_parametres = .p4_num(plan$regles$version_parametres),
    provisoire = isTRUE(plan$regles$provisoire))
  plan$rejets <- lapply(lst(plan$rejets), function(r) list(code = .p4_chr(r$code), ugf = .p4_chr(r$ugf)))
  plan$actions <- lapply(lst(plan$actions), function(a) {
    a$conflit_profils <- chr(a$conflit_profils)
    a$regles_candidates <- chr(a$regles_candidates)
    a$arbitrage_axes <- chr(a$arbitrage_axes)
    a$modifiee <- isTRUE(a$modifiee)
    a$regles_provisoires <- isTRUE(a$regles_provisoires)
    for (k in c("libelle_origine", "annee_origine", "regle", "garde", "annee")) a[[k]] <- .p4_chr(a[[k]])
    for (k in c("libelle", "justification", "arbitrage", "ugf_nom", "option", "tableau",
                "liste", "action_id")) a[[k]] <- .p4_txt(a[[k]])
    a$alea_concentrante <- .p4_chr(a$alea_concentrante)
    a$options <- lapply(lst(a$options), function(o) {
      ef <- unlist(o$effets)
      list(option = .p4_txt(o$option), tableau = .p4_txt(o$tableau), recolte = isTRUE(o$recolte),
           p4_net_apres = .p4_num(o$p4_net_apres), delta_p4 = .p4_num(o$delta_p4),
           dominee = isTRUE(o$dominee), dominee_par = .p4_chr(o$dominee_par),
           garde = .p4_chr(o$garde), arbitrage_axes = chr(o$arbitrage_axes),
           effets = if (is.null(ef)) list() else stats::setNames(as.list(as.character(ef)), names(ef)),
           libelle_coeur = .p4_txt(o$libelle_coeur))
    })
    a$version_parametres <- .p4_num(a$version_parametres)
    a$version_regles <- .p4_num(a$version_regles)
    a$p4 <- list(
      rendement_net = .p4_num(a$p4$rendement_net), ecart = .p4_num(a$p4$ecart),
      decision = .p4_chr(a$p4$decision), alea_dominant = .p4_chr(a$p4$alea_dominant),
      ndp = .p4_num(a$p4$ndp), signal_seulement = isTRUE(a$p4$signal_seulement),
      p4_net_apres = .p4_num(a$p4$p4_net_apres),
      rang = if (is.null(a$p4$rang) || is.na(a$p4$rang)) NA_integer_ else as.integer(a$p4$rang),
      manque_a_gagner_eur_an = .p4_num(a$p4$manque_a_gagner_eur_an))
    a
  })
  plan
}

#' Migrations of the P4 plan format, keyed by the version they leave
#'
#' The format is at version 1, the first: nothing to migrate from yet. A future
#' change adds `"1" = function(plan) {...}` here and bumps
#' `P4_PLAN_SCHEMA_VERSION`; reading applies the chain in order.
#' @noRd
.p4_plan_migrations <- function() list()

#' Strict check of a plan at the current version
#'
#' Closed lists for `origine`, `statut`, `tableau` and `option`; a mandatory
#' non-empty `id`, unique. Anything else is an invalid file, never a plan the
#' interface would show with an unknown word.
#' @noRd
.p4_plan_verifier <- function(plan) {
  invalide <- function(quoi) {
    cli::cli_abort("Invalid P4 plan: {quoi}.", class = "nemetonshiny_plan_p4_invalide")
  }
  dans <- function(x, liste) is.character(x) && length(x) == 1L && !is.na(x) && x %in% liste
  if (!dans(plan$origine, .P4_PLAN_ORIGINES)) invalide("origin")
  ids <- character(0)
  for (a in plan$actions) {
    if (!is.list(a) || !is.character(a$id) || length(a$id) != 1L || is.na(a$id) || !nzchar(a$id)) {
      invalide("action without id")
    }
    ids <- c(ids, a$id)
    if (!dans(a$statut, .P4_PLAN_STATUTS)) invalide("status")
    if (!dans(a$origine, .P4_PLAN_ORIGINES_ACTION)) invalide("action origin")
    if (!dans(a$liste, .P4_PLAN_LISTES)) invalide("list")
    # Une option vide : plan degrade que l'utilisateur n'a pas encore tranche
    # (jamais validee), ou action du coeur sans option.
    sans_option <- is.character(a$option) && length(a$option) == 1L && !is.na(a$option) && !nzchar(a$option)
    if (sans_option) {
      ok <- (identical(a$origine, "repli") && !identical(a$statut, "validee")) || identical(a$origine, "coeur")
      if (!ok) invalide("option")
      if (identical(a$origine, "repli")) {
        if (!identical(a$tableau, "")) invalide("table")
      } else if (!dans(a$tableau, .P4_PLAN_TABLEAUX)) invalide("table")
    } else {
      if (!dans(a$option, .P4_PLAN_OPTIONS)) invalide("option")
      if (!dans(a$tableau, .P4_PLAN_TABLEAUX)) invalide("table")
    }
  }
  if (anyDuplicated(ids)) invalide("duplicated action id")
  plan
}

#' Read and migrate a P4 plan list (strict)
#'
#' @param plan The parsed JSON.
#' @return The plan at the current version, canonical types.
#' @noRd
.p4_plan_lire <- function(plan) {
  v <- if (is.list(plan) && !is.null(names(plan))) plan$version else NULL
  if (is.null(v) || length(v) != 1L || !is.numeric(v) || is.na(v) || v != round(v) || v < 1) {
    cli::cli_abort("The P4 plan has no valid {.field version}.",
                   class = "nemetonshiny_plan_p4_invalide")
  }
  if (v > P4_PLAN_SCHEMA_VERSION) {
    cli::cli_abort("The P4 plan is at version {v}, newer than this application ({P4_PLAN_SCHEMA_VERSION}).",
                   class = "nemetonshiny_plan_p4_futur")
  }
  migr <- .p4_plan_migrations()
  while (v < P4_PLAN_SCHEMA_VERSION) {
    f <- migr[[as.character(v)]]
    if (is.null(f)) {
      cli::cli_abort("No migration of the P4 plan from version {v}.",
                     class = "nemetonshiny_plan_p4_invalide")
    }
    plan <- f(plan)
    v <- as.numeric(plan$version)
  }
  .p4_plan_verifier(.p4_plan_normaliser(plan))
}

#' Path of a project's P4 plan file
#' @return The path, or `NULL` when the project is unknown.
#' @noRd
p4_plan_chemin <- function(project_id) {
  pp <- get_project_path(project_id)
  if (is.null(pp)) return(NULL)
  file.path(pp, "data", "plan_p4.json")
}

#' Load a project's P4 plan
#'
#' @return The plan, or `NULL` when there is none (a project that never
#'   generated one is read exactly as before). An unreadable or future file is
#'   set aside (`plan_p4.illisible-<date>.json`) and `NULL` returned, with a
#'   classed warning, so the next save cannot erase it.
#' @noRd
p4_plan_charger <- function(project_id) {
  path <- p4_plan_chemin(project_id)
  if (is.null(path) || !file.exists(path)) return(NULL)
  brut <- tryCatch(jsonlite::read_json(path, simplifyVector = FALSE), error = function(e) NULL)
  plan <- tryCatch(if (!is.null(brut)) .p4_plan_lire(brut), error = function(e) e)
  if (is.null(plan) || inherits(plan, "error")) {
    # Mis de cote par renommage : le fichier n'est plus a la place que la
    # prochaine sauvegarde ecrit.
    copie <- file.path(dirname(path), sprintf("plan_p4.illisible-%s.json",
                                              format(Sys.time(), "%Y%m%d_%H%M%S")))
    k <- 1L
    base <- copie
    while (file.exists(copie)) {
      copie <- sub("\\.json$", sprintf("-%d.json", k), base)
      k <- k + 1L
    }
    if (!isTRUE(file.rename(path, copie))) {
      file.copy(path, copie)
      suppressWarnings(file.remove(path))
    }
    cls <- if (inherits(plan, "nemetonshiny_plan_p4_futur")) "nemetonshiny_plan_p4_futur" else
      "nemetonshiny_plan_p4_invalide"
    cli::cli_warn("P4 plan unreadable, set aside as {.file {copie}}", class = cls)
    return(NULL)
  }
  plan
}

#' Does a plan hold work of the user (a validated or modified action)?
#' @noRd
p4_plan_a_validations <- function(plan) {
  !is.null(plan) && any(vapply(plan$actions, function(a) {
    identical(a$statut, "validee") || isTRUE(a$modifiee)
  }, NA))
}

#' Keep a copy of the saved plan before it is replaced
#'
#' @return The path of the copy `data/plan_p4.<timestamp>.json`, or `NULL` when
#'   there is nothing to keep.
#' @noRd
p4_plan_archiver <- function(project_id) {
  path <- p4_plan_chemin(project_id)
  if (is.null(path) || !file.exists(path)) return(NULL)
  copie <- file.path(dirname(path), sprintf("plan_p4.%s.json", format(Sys.time(), "%Y%m%d_%H%M%S")))
  k <- 1L
  base <- copie
  while (file.exists(copie)) {
    copie <- sub("\\.json$", sprintf("-%d.json", k), base)
    k <- k + 1L
  }
  if (isTRUE(file.copy(path, copie))) copie else NULL
}

#' Save a project's P4 plan atomically
#' @return `TRUE` on success.
#' @noRd
p4_plan_sauver <- function(project_id, plan) {
  path <- p4_plan_chemin(project_id)
  if (is.null(path)) return(FALSE)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".tmp")
  ok <- tryCatch({
    jsonlite::write_json(.p4_plan_normaliser(plan), tmp, auto_unbox = TRUE, pretty = TRUE,
                         null = "null", na = "null", digits = I(17))
    .replace_file(tmp, path)
  }, error = function(e) {
    if (file.exists(tmp)) file.remove(tmp)
    FALSE
  })
  isTRUE(ok)
}


# ---- Etage 4 : validation par l'utilisateur ---------------------------

#' Index of an action of the plan, or an error
#' @noRd
.p4_plan_index <- function(plan, id) {
  i <- match(id, vapply(plan$actions, function(a) a$id, character(1)))
  if (is.na(i)) {
    cli::cli_abort("Unknown P4 plan action {.val {id}}.", class = "nemetonshiny_plan_p4_action_inconnue")
  }
  i
}

#' An action of the degraded plan cannot be validated before an option is chosen
#' @noRd
.p4_plan_exiger_option <- function(a) {
  if (identical(a$origine, "repli") && !nzchar(a$option)) {
    cli::cli_abort("Choose an option before validating this action.",
                   class = "nemetonshiny_plan_p4_option_manquante")
  }
  invisible(a)
}

#' Choose, among the core's options, the one of a degraded-plan action
#'
#' The `option` and the `tableau` come from the core's data stored in the action;
#' the action goes back to `proposee` (a choice is never a validation).
#' @param plan A plan.
#' @param id Action id.
#' @param option Option key, among the action's `options`.
#' @return The updated plan; classed error `nemetonshiny_plan_p4_option_inconnue`.
#' @noRd
p4_plan_choisir <- function(plan, id, option) {
  i <- .p4_plan_index(plan, id)
  a <- plan$actions[[i]]
  k <- if (identical(a$origine, "repli") && is.character(option) && length(option) == 1L) {
    match(option, vapply(a$options, function(o) o$option, ""))
  } else NA_integer_
  if (is.na(k)) {
    cli::cli_abort("Unknown option for this action.", class = "nemetonshiny_plan_p4_option_inconnue")
  }
  o <- a$options[[k]]
  a$option <- o$option
  a$tableau <- o$tableau
  a$garde <- o$garde
  a$arbitrage_axes <- o$arbitrage_axes
  a$p4$p4_net_apres <- o$p4_net_apres
  a$statut <- "proposee"
  plan$actions[[i]] <- a
  plan
}

#' Accept an action
#' @return The updated plan.
#' @noRd
p4_plan_accepter <- function(plan, id) {
  i <- .p4_plan_index(plan, id)
  .p4_plan_exiger_option(plan$actions[[i]])
  plan$actions[[i]]$statut <- "validee"
  plan
}

#' Reject an action (it stays in the plan, status `abandonnee`)
#' @return The updated plan.
#' @noRd
p4_plan_rejeter <- function(plan, id) {
  i <- .p4_plan_index(plan, id)
  plan$actions[[i]]$statut <- "abandonnee"
  plan
}

#' Modify the title and the year of an action; saving it accepts it
#'
#' Only `libelle` and `annee` can change (brief, stage 4). The first
#' modification keeps the drafted values in `libelle_origine` / `annee_origine`.
#' @param plan A plan.
#' @param id Action id.
#' @param libelle New title.
#' @param annee New year (`"2031"`) or period (`"2031-2033"`), in the plan's range.
#' @return The updated plan; classed errors `nemetonshiny_plan_p4_libelle_invalide`
#'   and `nemetonshiny_plan_p4_annee_invalide` leave it untouched.
#' @noRd
p4_plan_modifier <- function(plan, id, libelle, annee) {
  i <- .p4_plan_index(plan, id)
  .p4_plan_exiger_option(plan$actions[[i]])
  if (!.p4_texte_ok(libelle, .P4_LIBELLE_MAX)) {
    cli::cli_abort("Invalid title.", class = "nemetonshiny_plan_p4_libelle_invalide")
  }
  an <- .p4_annee_normaliser(annee, plan$annee_base, plan$horizon_annees)
  if (is.na(an)) {
    cli::cli_abort("Invalid year or period.", class = "nemetonshiny_plan_p4_annee_invalide")
  }
  a <- plan$actions[[i]]
  libelle <- trimws(libelle)
  if (!identical(libelle, a$libelle) || !identical(an, a$annee)) {
    if (!a$modifiee) {
      a$libelle_origine <- a$libelle
      a$annee_origine <- a$annee
    }
    a$libelle <- libelle
    a$annee <- an
    a$modifiee <- TRUE
  }
  a$statut <- "validee"
  plan$actions[[i]] <- a
  plan
}
