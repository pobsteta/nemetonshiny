# Mission 105 : plan d'actions P4 (spec 072 du coeur, partie B du brief).
# Le coeur fait foi pour tout calcul ; ces tests verifient que l'app lui passe
# les bonnes entrees, valide strictement la sortie du LLM (simule), se replie sur
# le plan degrade du coeur, et persiste le plan dans un format versionne.

# ---- Aides -------------------------------------------------------------

.plan_prep <- function(profil = "generalist", ndp = 3L, langue = "fr", projet = NULL) {
  projet <- projet %||% .p4_projet_ref(ndp = ndp)
  res <- suppressWarnings(nemetonshiny:::p4_calculer(projet, projet$indicators_sf))
  nemetonshiny:::p4_plan_preparer(projet, res, profil, langue)
}

# Reponse conforme : une action par UGF qui a un choix, option de `choisir`.
.reponse_json <- function(prep, choisir = function(ch) ch$option[1L], modif = identity) {
  corr <- prep$correspondance
  acts <- lapply(unique(prep$choix$ug_id), function(ug) {
    ch <- prep$choix[prep$choix$ug_id == ug, , drop = FALSE]
    k <- match(choisir(ch), ch$option)
    list(ugf = corr$ugf_contexte[match(ug, corr$ugf)], option = ch$option[k],
         tableau = ch$tableau[k], libelle = paste("Action", ch$option[k]),
         annee = as.character(prep$annee_base + 1L),
         justification = "Le rendement net est de 1,56 % pour un taux exige de 3 %.",
         arbitrage = "Gagne du rendement net, ne coute rien sur les autres axes.",
         conflit_profils = list(), statut = "proposee")
  })
  jsonlite::toJSON(list(actions = modif(acts)), auto_unbox = TRUE)
}

.chat_factice <- function(reponse) {
  force(reponse)
  function(system_prompt) {
    list(chat = function(prompt, echo = FALSE) {
      if (inherits(reponse, "error")) stop(reponse)
      reponse
    })
  }
}

# Lance le plan avec un LLM simule et rend le plan resolu.
.plan_lance <- function(prep, reponse) {
  withr::local_options(nemetonshiny.llm_inline = TRUE)
  testthat::local_mocked_bindings(create_llm_chat = .chat_factice(reponse),
                                  .env = parent.frame())
  out <- NULL
  promises::then(nemetonshiny:::p4_plan_lancer(prep), function(p) out <<- p)
  for (i in 1:40) { later::run_now(0.05); if (!is.null(out)) break }
  out
}

.rejets_codes <- function(plan) vapply(plan$rejets, function(r) r$code, character(1))

# ---- Etages 1 et 2 vus depuis l'app (table « Tests » du brief) ----------

test_that("foret de reference : les etages du coeur arrivent intacts dans le contexte", {
  prep <- .plan_prep()
  ctx <- prep$contexte
  expect_identical(vapply(ctx, function(x) x$ugf, character(1)), paste0("ugf_", 1:5))
  # UGF 3 : recolter et dominee, rang 1, 617 EUR/an, options, aleas secheresse et tempete.
  u3 <- ctx[[3]]
  expect_identical(u3$p4$decision, "recolter")
  expect_identical(u3$priorite$rang, 1L)
  expect_equal(u3$priorite$manque_a_gagner_eur_an, 617.4, tolerance = 0.01)
  expect_true(all(c("conserver", "intervenir") %in% vapply(u3$options, function(o) o$id, "")))
  expect_true(all(c("A_secheresse", "A_tempete") %in%
                    prep$candidates$regle[prep$candidates$ugf == "ug3"]))
  # UGF 1 : capitaliser, concentrante de la tempete.
  expect_identical(ctx[[1]]$p4$decision, "capitaliser")
  expect_identical(ctx[[1]]$concentrante, "tempete")
  # UGF 4 et 5 : aucune coupe ne vient de P4 ; UGF 2 et 4 : aucune option a arbitrer.
  expect_false(any(prep$choix$tableau[prep$choix$ug_id %in% c("ug4", "ug5")] == "coupes"))
  expect_true(all(prep$candidates$garde[prep$candidates$ugf == "ug4" & prep$candidates$recolte] == "vocation"))
  expect_setequal(vapply(nemetonshiny:::.p4_plan_sans_option(prep), function(s) s$ug_id, ""),
                  c("ug2", "ug4"))
})

test_that("le contexte envoye au LLM ne porte que des identifiants ugf_<n>, aucun nom", {
  projet <- .p4_projet_ref()
  projet$indicators_sf$label[3] <- "Pessiere de la Combe-Noire"
  prep <- .plan_prep(projet = projet)
  expect_false(grepl("Pessiere de la Combe-Noire", paste(prep$system, prep$prompt), fixed = TRUE))
  expect_false(grepl("ug[1-5]\\b", prep$prompt))
  expect_true(grepl("ugf_3", prep$prompt, fixed = TRUE))
  # Le nom revient apres la reponse, par la correspondance.
  plan <- nemetonshiny:::p4_plan_finaliser(prep, .reponse_json(prep))
  expect_true("Pessiere de la Combe-Noire" %in% vapply(plan$actions, function(a) a$ugf_nom, ""))
})

test_that("deux profils opposes : meme contexte, seul le prompt systeme change", {
  nat <- .plan_prep("naturaliste")
  ind <- .plan_prep("industrie_bois")
  expect_identical(nat$prompt, ind$prompt)
  expect_false(identical(nat$system, ind$system))
  expect_match(nat$system, "FAIBLE", fixed = TRUE)
  expect_match(ind$system, "FORT", fixed = TRUE)
  expect_identical(nat$contexte, ind$contexte)
  expect_match(.plan_prep("naturaliste", langue = "en")$system, "LOW", fixed = TRUE)
})

# ---- LLM simule : chemin nominal ----------------------------------------

test_that("reponse conforme : plan d'origine llm, ordre du coeur, tracabilite complete", {
  prep <- .plan_prep("industrie_bois")
  plan <- .plan_lance(prep, as.character(.reponse_json(prep)))
  expect_identical(plan$origine, "llm")
  expect_identical(plan$rejets, list())
  expect_identical(vapply(plan$actions, function(a) a$ug_id, ""), c("ug3", "ug1", "ug5"))
  expect_true(all(vapply(plan$actions, function(a) a$statut == "proposee", NA)))
  a3 <- plan$actions[[1]]
  expect_identical(c(a3$regle, a3$profil, a3$origine), c("D3a", "industrie_bois", "llm"))
  expect_identical(a3$version_parametres, 1)
  expect_identical(a3$version_regles, 1)
  expect_true(a3$regles_provisoires)
  expect_equal(a3$p4$manque_a_gagner_eur_an, 617.4, tolerance = 0.01)
  expect_identical(a3$p4$rang, 1L)
  expect_true(all(c("A_tempete", "A_secheresse") %in% a3$regles_candidates))
  expect_identical(plan$regles$version_regles, 1)
})

# ---- Repli : API absente ou en erreur ------------------------------------

test_that("erreur d'API : plan degrade du coeur, option la mieux classee, sans redaction", {
  prep <- .plan_prep()
  plan <- .plan_lance(prep, simpleError("429"))
  expect_identical(c(plan$origine, plan$erreur), c("repli", "api"))
  expect_identical(vapply(plan$actions, function(a) a$option, ""),
                   c("intervenir", "intervenir", "convertir"))
  expect_true(all(vapply(plan$actions, function(a) a$justification == "" && a$origine == "repli", NA)))
  # Les titres sont les noms traduits des options, rien d'invente.
  expect_identical(plan$actions[[1]]$libelle, nemetonshiny:::get_i18n("fr")$t("p4_opt_intervenir"))
})

test_that("sans reponse (cle absente) : meme plan degrade", {
  prep <- .plan_prep()
  plan <- nemetonshiny:::p4_plan_finaliser(prep, erreur = "cle_absente")
  expect_identical(c(plan$origine, plan$erreur), c("repli", "api"))
  expect_length(plan$actions, 3L)
})

# ---- Rejet des sorties non conformes ---------------------------------------

test_that("sortie non conforme : rejetee, remplacee par le repli, motif visible", {
  prep <- .plan_prep()
  cas <- list(
    reponse_illisible = "voici mon plan, sans JSON",
    option_inventee = .reponse_json(prep, modif = function(a) { a[[1]]$option <- "raser"; a }),
    ugf_inconnue = .reponse_json(prep, modif = function(a) { a[[1]]$ugf <- "ugf_9"; a }),
    ugf_doublon = .reponse_json(prep, modif = function(a) c(a, a[1])),
    ugf_manquante = .reponse_json(prep, modif = function(a) a[-1]),
    champ_en_trop = .reponse_json(prep, modif = function(a) { a[[1]]$cout <- 10; a }),
    champ_manquant = .reponse_json(prep, modif = function(a) { a[[1]]$arbitrage <- NULL; a }),
    statut_invalide = .reponse_json(prep, modif = function(a) { a[[1]]$statut <- "validee"; a }),
    tableau_invalide = .reponse_json(prep, modif = function(a) { a[[1]]$tableau <- "ailleurs"; a }),
    annee_invalide = .reponse_json(prep, modif = function(a) { a[[1]]$annee <- "1999"; a }),
    texte_invalide = .reponse_json(prep, modif = function(a) { a[[1]]$justification <- ""; a }),
    conflit_profils_invalide = .reponse_json(prep, modif = function(a) { a[[1]]$conflit_profils <- list("martien"); a }))
  for (code in names(cas)) {
    plan <- nemetonshiny:::p4_plan_finaliser(prep, as.character(cas[[code]]))
    expect_identical(plan$origine, "repli", info = code)
    expect_identical(plan$erreur, "reponse_rejetee", info = code)
    expect_true(code %in% .rejets_codes(plan), info = code)
    expect_length(plan$actions, 3L)
  }
})

test_that("tableau incoherent avec l'invariant du coeur (recolte <=> coupes) : refuse", {
  prep <- .plan_prep()
  sur_ug3 <- function(ch) if (ch$ug_id[1] == "ug3") "intervenir" else ch$option[1L]
  # Ordre des reponses : ug1, ug3, ug5. UGF 3 `intervenir` recolte : tableau `coupes`.
  bon <- .reponse_json(prep, choisir = sur_ug3)
  expect_identical(nemetonshiny:::p4_plan_finaliser(prep, as.character(bon))$origine, "llm")
  # Recolte sans `coupes` : refuse.
  r1 <- .reponse_json(prep, choisir = sur_ug3, modif = function(a) { a[[2]]$tableau <- "travaux"; a })
  expect_true("tableau_incoherent" %in%
                .rejets_codes(nemetonshiny:::p4_plan_finaliser(prep, as.character(r1))))
  # `coupes` sans recolte (UGF 1 : conserver) : refuse.
  r2 <- .reponse_json(prep, modif = function(a) { a[[1]]$tableau <- "coupes"; a })
  expect_true("tableau_incoherent" %in%
                .rejets_codes(nemetonshiny:::p4_plan_finaliser(prep, as.character(r2))))
})

test_that("garde de vocation : une coupe hors production ou mixte est refusee", {
  prep <- .plan_prep()
  # On falsifie le choix du coeur pour atteindre la garde de l'app (le coeur,
  # lui, ne produit jamais cette ligne : voir le test suivant).
  prep$choix$recolte[prep$choix$ug_id == "ug5" & prep$choix$option == "convertir"] <- TRUE
  prep$choix$tableau[prep$choix$ug_id == "ug5" & prep$choix$option == "convertir"] <- "coupes"
  r <- .reponse_json(prep, choisir = function(ch) if ("convertir" %in% ch$option) "convertir" else ch$option[1L])
  plan <- nemetonshiny:::p4_plan_finaliser(prep, as.character(r))
  expect_true("coupe_hors_vocation" %in% .rejets_codes(plan))
})

test_that("aucune coupe hors vocation production ou mixte, ni en repli ni par le LLM", {
  projet <- .p4_projet_ref()
  projet$ugs$vocation <- c("protection", "protection", "protection", "accueil", "naturalite")
  prep <- .plan_prep(projet = projet)
  repli <- nemetonshiny:::p4_plan_finaliser(prep, erreur = "x")
  llm <- nemetonshiny:::p4_plan_finaliser(prep, as.character(.reponse_json(prep)))
  for (p in list(repli, llm)) {
    expect_false(any(vapply(p$actions, function(a) a$tableau == "coupes", NA)))
  }
})

test_that("signal seulement : le choix est l'acquisition, rien d'autre", {
  prep <- .plan_prep(ndp = 2L)
  expect_setequal(prep$choix$option, "acquisition")
  expect_identical(vapply(prep$contexte, function(x) x$options[[1]]$id, ""), rep("acquisition", 5))
  # Le LLM propose une coupe : rejet.
  mauvais <- .reponse_json(prep, modif = function(a) { for (i in seq_along(a)) a[[i]]$option <- "intervenir"; a })
  plan <- nemetonshiny:::p4_plan_finaliser(prep, as.character(mauvais))
  expect_true("signal_hors_acquisition" %in% .rejets_codes(plan))
  expect_true(all(vapply(plan$actions, function(a) a$option == "acquisition" && a$tableau != "coupes", NA)))
  # Le LLM propose l'acquisition : accepte.
  ok <- nemetonshiny:::p4_plan_finaliser(prep, as.character(.reponse_json(prep)))
  expect_identical(ok$origine, "llm")
  expect_true(all(vapply(ok$actions, function(a) a$option == "acquisition", NA)))
})

test_that("option qui degrade un axe protege : arbitrage explicite, jamais en silence", {
  projet <- .p4_projet_ref()
  projet$metadata$p4_regles_actions <- list(axes_proteges_mode = "arbitrage")
  prep <- .plan_prep(projet = projet)
  ch5 <- prep$choix[prep$choix$ug_id == "ug5", ]
  expect_true(any(nzchar(ch5$arbitrage_axes) & !is.na(ch5$arbitrage_axes)))
  r <- .reponse_json(prep, choisir = function(ch) {
    k <- which(nzchar(ch$arbitrage_axes) & !is.na(ch$arbitrage_axes))
    if (length(k)) ch$option[k[1L]] else ch$option[1L]
  })
  plan <- nemetonshiny:::p4_plan_finaliser(prep, as.character(r))
  expect_identical(plan$origine, "llm")
  a5 <- plan$actions[[which(vapply(plan$actions, function(a) a$ug_id, "") == "ug5")]]
  expect_gt(length(a5$arbitrage_axes), 0L)
  expect_true(nzchar(a5$arbitrage))
  # Le panneau le signale.
  html <- as.character(nemetonshiny:::p4_plan_panel(
    plan, nemetonshiny:::get_i18n("fr"), shiny::NS("t"), c(Generaliste = "generalist")))
  expect_match(html, nemetonshiny:::get_i18n("fr")$t("p4p_arbitrage_axe"), fixed = TRUE)
})

test_that("seuil d'alerte d'un profil : passe au coeur par garde_profil", {
  expect_null(nemetonshiny:::p4_plan_garde_profil("generalist"))
  testthat::local_mocked_bindings(
    get_expert_profiles = function() list(generalist = list(p4 = list(seuil_p4_net_min = 0.02))),
    .package = "nemetonshiny")
  g <- nemetonshiny:::p4_plan_garde_profil("generalist")
  expect_identical(g(data.frame(p4_net_apres = c(0.01, 0.03, NA))), c(FALSE, TRUE, TRUE))
})

# ---- Persistance --------------------------------------------------------------

.avec_projet <- function(code) {
  withr::with_tempdir({
    testthat::local_mocked_bindings(
      get_app_options = function() list(project_dir = getwd()), .package = "nemetonshiny")
    pid <- suppressMessages(nemetonshiny:::create_project(name = "Plan P4", parcels = NULL)$id)
    code(pid)
  })
}

test_that("plan : aller-retour a l'identique, format versionne", {
  skip_if_not_installed("sf")
  prep <- .plan_prep()
  .avec_projet(function(pid) {
    expect_null(nemetonshiny:::p4_plan_charger(pid))           # projet sans plan : rien
    for (plan in list(nemetonshiny:::p4_plan_finaliser(prep, as.character(.reponse_json(prep))),
                      nemetonshiny:::p4_plan_finaliser(prep, "n'importe quoi"),
                      nemetonshiny:::p4_plan_finaliser(prep, erreur = "x"))) {
      expect_true(nemetonshiny:::p4_plan_sauver(pid, plan))
      expect_identical(nemetonshiny:::p4_plan_charger(pid), plan)
    }
    brut <- jsonlite::read_json(nemetonshiny:::p4_plan_chemin(pid))
    expect_identical(brut$version, 1L)
    # Le plan d'actions Kanban n'est pas touche.
    expect_false(file.exists(file.path(nemetonshiny:::get_project_path(pid), "data", "action_plan.json")))
    expect_length(nemetonshiny:::load_action_plan(pid)$actions, 0L)
  })
})

test_that("plan : version future ou illisible mise de cote, jamais ecrasee", {
  skip_if_not_installed("sf")
  prep <- .plan_prep()
  .avec_projet(function(pid) {
    plan <- nemetonshiny:::p4_plan_finaliser(prep, erreur = "x")
    nemetonshiny:::p4_plan_sauver(pid, plan)
    f <- nemetonshiny:::p4_plan_chemin(pid)
    futur <- jsonlite::read_json(f); futur$version <- 99L
    jsonlite::write_json(futur, f, auto_unbox = TRUE)
    expect_warning(res <- nemetonshiny:::p4_plan_charger(pid), class = "nemetonshiny_plan_p4_futur")
    expect_null(res)
    expect_length(list.files(dirname(f), "^plan_p4\\.illisible-"), 1L)
    writeLines("{pas du json", f)
    expect_warning(nemetonshiny:::p4_plan_charger(pid), class = "nemetonshiny_plan_p4_invalide")
  })
  expect_error(nemetonshiny:::.p4_plan_lire(list(version = 2.5)), class = "nemetonshiny_plan_p4_invalide")
  expect_error(nemetonshiny:::.p4_plan_lire(list()), class = "nemetonshiny_plan_p4_invalide")
})

test_that("plan : la chaine de migration s'applique dans l'ordre", {
  prep <- .plan_prep()
  plan <- nemetonshiny:::p4_plan_finaliser(prep, erreur = "x")
  ancien <- plan; ancien$version <- 1L; ancien$ancien_champ <- "a migrer"
  testthat::local_mocked_bindings(
    P4_PLAN_SCHEMA_VERSION = 2L,
    .p4_plan_migrations = function() list(`1` = function(p) { p$ancien_champ <- NULL; p$version <- 2L; p }),
    .package = "nemetonshiny")
  lu <- nemetonshiny:::.p4_plan_lire(ancien)
  expect_identical(lu$version, 2L)
  expect_null(lu$ancien_champ)
  expect_error(nemetonshiny:::.p4_plan_lire(list(version = 3L)), class = "nemetonshiny_plan_p4_futur")
})

# ---- Validation par l'utilisateur ---------------------------------------------

test_that("accepter, modifier, rejeter : statuts, modification tracee, bornes", {
  prep <- .plan_prep()
  plan <- nemetonshiny:::p4_plan_finaliser(prep, as.character(.reponse_json(prep)))
  id <- plan$actions[[1]]$id
  lib0 <- plan$actions[[1]]$libelle
  p <- nemetonshiny:::p4_plan_accepter(plan, id)
  expect_identical(p$actions[[1]]$statut, "validee")
  expect_identical(p$actions[[2]]$statut, "proposee")
  p <- nemetonshiny:::p4_plan_modifier(p, id, "Eclaircie legere", as.character(prep$annee_base + 3L))
  a <- p$actions[[1]]
  expect_identical(c(a$libelle, a$statut, a$libelle_origine), c("Eclaircie legere", "validee", lib0))
  expect_true(a$modifiee)
  p2 <- nemetonshiny:::p4_plan_modifier(p, id, "Autre titre", paste0(prep$annee_base + 1L, "-", prep$annee_base + 2L))
  expect_identical(p2$actions[[1]]$libelle_origine, lib0)       # l'origine redigee est conservee
  expect_identical(nemetonshiny:::p4_plan_rejeter(p, id)$actions[[1]]$statut, "abandonnee")
  expect_error(nemetonshiny:::p4_plan_modifier(p, id, "  ", "2030"), class = "nemetonshiny_plan_p4_libelle_invalide")
  expect_error(nemetonshiny:::p4_plan_modifier(p, id, "ok", "1850"), class = "nemetonshiny_plan_p4_annee_invalide")
  expect_error(nemetonshiny:::p4_plan_accepter(p, "p4_inexistante"), class = "nemetonshiny_plan_p4_action_inconnue")
})

# ---- Profils experts --------------------------------------------------------------

test_that("chaque profil porte le bloc p4 (regles FR et EN, poids provisoire)", {
  dir <- chemin_inst("experts")
  fichiers <- list.files(dir, "\\.yml$", full.names = TRUE)
  expect_gte(length(fichiers), 20L)
  for (f in fichiers) {
    p <- yaml::read_yaml(f)
    expect_length(p$p4$regles$fr, 6L)
    expect_length(p$p4$regles$en, 6L)
    expect_true(p$p4$poids_p4 %in% c("fort", "moyen", "faible"), info = basename(f))
  }
  poids <- function(k) yaml::read_yaml(file.path(dir, paste0(k, ".yml")))$p4$poids_p4
  expect_identical(poids("naturaliste"), "faible")
  expect_identical(poids("industrie_bois"), "fort")
  expect_identical(poids("generalist"), "moyen")
  # Un profil utilisateur sans bloc p4 emprunte celui du generaliste.
  testthat::local_mocked_bindings(
    get_expert_profiles = function() list(
      generalist = yaml::read_yaml(file.path(dir, "generalist.yml")),
      perso = list(label = "x", prompt = "y")),
    .package = "nemetonshiny")
  b <- nemetonshiny:::p4_plan_bloc_profil("perso")
  expect_identical(b$poids, "moyen")
  expect_length(b$regles$fr, 6L)
})

# ---- Affichage ----------------------------------------------------------------------

test_that("panneau : ambre pour le contenu IA, pas pour le plan degrade ; motifs visibles", {
  prep <- .plan_prep()
  i18n <- nemetonshiny:::get_i18n("fr")
  ns <- shiny::NS("t")
  ch <- c(Generaliste = "generalist")
  llm <- nemetonshiny:::p4_plan_finaliser(prep, as.character(.reponse_json(prep)))
  rej <- nemetonshiny:::p4_plan_finaliser(prep, as.character(
    .reponse_json(prep, modif = function(a) { a[[1]]$option <- "raser"; a })))
  h_llm <- as.character(nemetonshiny:::p4_plan_panel(llm, i18n, ns, ch))
  h_rej <- as.character(nemetonshiny:::p4_plan_panel(rej, i18n, ns, ch))
  expect_match(h_llm, "bg-ia", fixed = TRUE)
  expect_false(grepl("bg-ia", h_rej, fixed = TRUE))
  expect_match(h_rej, i18n$t("p4p_repli_rejet"), fixed = TRUE)
  expect_match(h_rej, i18n$t("p4r_option_inventee"), fixed = TRUE)
  for (h in c(h_llm, h_rej)) {
    expect_match(h, i18n$t("p4p_accepter"), fixed = TRUE)
    expect_match(h, "btn-outline-danger", fixed = TRUE)
  }
  # Sans P4 : message, ni bouton ni profil.
  vide <- as.character(nemetonshiny:::p4_plan_panel(NULL, i18n, ns, ch, p4_possible = FALSE))
  expect_match(vide, i18n$t("p4p_sans_p4"), fixed = TRUE)
  expect_false(grepl("generer", vide, fixed = TRUE))
})

test_that("cles i18n du plan P4 : FR et EN presentes, cles nouvelles de 30 caracteres au plus", {
  cles <- grep("^(p4p_|p4r_|p4s_|p4t_|p4_opt_)", names(nemetonshiny:::TRANSLATIONS), value = TRUE)
  expect_gt(length(cles), 50L)
  for (k in cles) {
    expect_true(all(nzchar(unlist(nemetonshiny:::TRANSLATIONS[[k]][c("fr", "en")]))), info = k)
    expect_lte(nchar(k), 30L)
  }
  # Tous les motifs de rejet que le service peut produire sont traduits.
  skip_sans_sources(chemin_source("R", "service_p4_plan.R"))
  src <- paste(readLines(chemin_source("R", "service_p4_plan.R"), warn = FALSE), collapse = "\n")
  codes <- unique(regmatches(src, gregexpr('rej\\("[a-z_]+"', src))[[1]])
  codes <- sub('rej\\("', "", sub('"$', "", codes))
  expect_gt(length(codes), 10L)
  expect_true(all(paste0("p4r_", codes) %in% names(nemetonshiny:::TRANSLATIONS)))
})

test_that("le service du plan P4 ne contient aucun caractere non ASCII", {
  skip_sans_sources(chemin_source("R", "service_p4_plan.R"), chemin_source("R", "mod_p4_plan.R"))
  for (f in c("service_p4_plan.R", "mod_p4_plan.R")) {
    l <- readLines(chemin_source("R", f), warn = FALSE, encoding = "UTF-8")
    expect_false(any(grepl("[^\x01-\x7f]", l, perl = TRUE)), info = f)
  }
})

# ---- Module ---------------------------------------------------------------------

.etat_app <- function(projet, pid) {
  shiny::reactiveValues(current_project = projet, project_id = pid, language = "fr")
}

test_that("module : sans cle d'API, le bouton ecrit le plan degrade du coeur", {
  skip_if_not_installed("sf")
  .avec_projet(function(pid) {
    testthat::local_mocked_bindings(get_llm_api_key_var = function(provider) "CLE_P4_ABSENTE",
                                    .package = "nemetonshiny")
    withr::local_envvar(CLE_P4_ABSENTE = "")
    projet <- .p4_projet_ref()
    etat <- .etat_app(projet, pid)
    shiny::testServer(nemetonshiny:::mod_p4_plan_server,
      args = list(app_state = etat, family_scores = shiny::reactive(projet$indicators_sf)), {
        session$setInputs(profil = "naturaliste", generer = 1)
      })
    plan <- nemetonshiny:::p4_plan_charger(pid)
    expect_identical(c(plan$origine, plan$erreur, plan$profil), c("repli", "api", "naturaliste"))
    expect_length(plan$actions, 3L)
  })
})

test_that("module : avec cle, LLM simule, validation puis accepter / modifier / rejeter", {
  skip_if_not_installed("sf")
  withr::local_options(nemetonshiny.llm_inline = TRUE)
  .avec_projet(function(pid) {
    testthat::local_mocked_bindings(get_llm_api_key_var = function(provider) NULL,
                                    .package = "nemetonshiny")
    projet <- .p4_projet_ref()
    prep <- .plan_prep(projet = projet)
    testthat::local_mocked_bindings(create_llm_chat = .chat_factice(as.character(.reponse_json(prep))),
                                    .package = "nemetonshiny")
    etat <- .etat_app(projet, pid)
    shiny::testServer(nemetonshiny:::mod_p4_plan_server,
      args = list(app_state = etat, family_scores = shiny::reactive(projet$indicators_sf)), {
        session$setInputs(profil = "generalist", generer = 1)
        for (i in 1:60) { later::run_now(0.05); session$flushReact()
          if (!is.null(nemetonshiny:::p4_plan_charger(pid))) break }
        plan <- nemetonshiny:::p4_plan_charger(pid)
        expect_identical(plan$origine, "llm")
        id <- plan$actions[[1]]$id
        session$setInputs(accepter = list(id = id))
        expect_identical(nemetonshiny:::p4_plan_charger(pid)$actions[[1]]$statut, "validee")
        session$setInputs(modifier = list(id = id))
        session$setInputs(edit_libelle = "Titre revu", edit_annee = as.character(plan$annee_base + 2L), edit_ok = 1)
        a <- nemetonshiny:::p4_plan_charger(pid)$actions[[1]]
        expect_identical(c(a$libelle, a$modifiee), c("Titre revu", "TRUE"))
        session$setInputs(rejeter = list(id = plan$actions[[2]]$id))
        expect_identical(nemetonshiny:::p4_plan_charger(pid)$actions[[2]]$statut, "abandonnee")
      })
  })
})
