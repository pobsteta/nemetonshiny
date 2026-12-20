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

.avec_projet <- function(code) {
  withr::with_tempdir({
    testthat::local_mocked_bindings(
      get_app_options = function() list(project_dir = getwd()), .package = "nemetonshiny")
    pid <- suppressMessages(nemetonshiny:::create_project(name = "Plan P4", parcels = NULL)$id)
    code(pid)
  })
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
.plan_lance <- function(prep, reponse, attendre_null = FALSE) {
  withr::local_options(nemetonshiny.llm_inline = TRUE)
  testthat::local_mocked_bindings(create_llm_chat = .chat_factice(reponse),
                                  .env = parent.frame())
  out <- NULL
  fini <- FALSE
  promises::then(nemetonshiny:::p4_plan_lancer(prep), function(p) { out <<- p; fini <<- TRUE })
  for (i in 1:40) { later::run_now(0.05); if (fini || (!attendre_null && !is.null(out))) break }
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
  expect_setequal(setdiff(prep$ud$ug_id, prep$choix$ug_id), c("ug2", "ug4"))
})

test_that("foret de reference : UGF 1 a 5, chacune telle que le coeur la calcule", {
  prep <- .plan_prep()
  ctx <- prep$contexte
  ids <- function(i) vapply(ctx[[i]]$options, function(o) o$id, "")
  # UGF 1 : une action de reduction d'exposition parmi ses candidates (regle C1).
  expect_true("reduction_exposition_diversification" %in%
                prep$candidates$action_id[prep$candidates$ugf == "ug1"])
  expect_true(any(prep$candidates$regle[prep$candidates$ugf == "ug1"] == "C1"))
  # UGF 2 : equilibre, priorite nulle, et la candidate de coupe d'accroissement du coeur.
  expect_identical(ctx[[2]]$p4$decision, "equilibre")
  expect_equal(ctx[[2]]$priorite$manque_a_gagner_eur_an, 0)
  expect_true(is.na(ctx[[2]]$priorite$rang))
  expect_true("coupe_accroissement" %in% prep$candidates$action_id[prep$candidates$ugf == "ug2"])
  # UGF 3 : trois options calculees (la convertir est dominee), deux retenables.
  o3 <- prep$options[prep$options$ugf == "ug3", ]
  expect_setequal(o3$option, c("conserver", "intervenir", "convertir"))
  expect_identical(o3$statut[o3$option == "convertir"], "dominee")
  expect_setequal(ids(3), c("conserver", "intervenir"))
  # UGF 4 et 5 : equilibre.
  expect_identical(vapply(ctx[4:5], function(x) x$p4$decision, ""), c("equilibre", "equilibre"))
  expect_length(ctx[[4]]$options, 0L)
  expect_setequal(ids(5), c("conserver", "convertir"))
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
  expect_identical(vapply(plan$actions, function(a) a$ug_id, ""), c("ug3", "ug1", "ug5", "ug2"))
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

test_that("erreur d'API : plan degrade du coeur, aucun choix fait, options du coeur portees", {
  prep <- .plan_prep()
  plan <- .plan_lance(prep, simpleError("429"))
  expect_identical(c(plan$origine, plan$erreur), c("repli", "api"))
  ch <- Filter(function(a) a$origine == "repli", plan$actions)
  expect_length(ch, 3L)
  # Pour chaque UGF qui a des options : aucune option retenue, ni titre, ni justification.
  for (a in ch) {
    expect_identical(c(a$option, a$tableau, a$libelle, a$justification, a$statut),
                     c("", "", "", "", "proposee"))
    expect_identical(a$origine, "repli")
  }
  # Les options du coeur sont portees, avec p4_net_apres, effets, dominee ou non.
  a3 <- ch[[which(vapply(ch, function(a) a$ug_id, "") == "ug3")]]
  expect_setequal(vapply(a3$options, function(o) o$option, ""), c("conserver", "intervenir"))
  o <- a3$options[[which(vapply(a3$options, function(o) o$option, "") == "intervenir")]]
  expect_equal(o$p4_net_apres, 0.01953232, tolerance = 1e-6)
  expect_identical(c(o$tableau, o$recolte, o$dominee), c("coupes", TRUE, FALSE))
  expect_identical(o$effets[["P"]], "+")
  expect_true(a3$options[[which(vapply(a3$options, function(o) o$option, "") == "conserver")]]$dominee)
})

test_that("repli : l'utilisateur choisit, l'option et le tableau viennent du coeur, pas de validation sans choix", {
  prep <- .plan_prep()
  plan <- nemetonshiny:::p4_plan_finaliser(prep, erreur = "x")
  id <- "p4_ug3"
  expect_error(nemetonshiny:::p4_plan_accepter(plan, id), class = "nemetonshiny_plan_p4_option_manquante")
  expect_error(nemetonshiny:::p4_plan_modifier(plan, id, "Titre", as.character(plan$annee_base + 1L)),
               class = "nemetonshiny_plan_p4_option_manquante")
  # Rejeter reste possible sans choix.
  expect_identical(nemetonshiny:::p4_plan_rejeter(plan, id)$actions[[1]]$statut, "abandonnee")
  expect_error(nemetonshiny:::p4_plan_choisir(plan, id, "raser"), class = "nemetonshiny_plan_p4_option_inconnue")
  # Une action du coeur n'a pas d'option a choisir.
  expect_error(nemetonshiny:::p4_plan_choisir(plan, "p4_ug2_coupe_accroissement", "intervenir"),
               class = "nemetonshiny_plan_p4_option_inconnue")
  p <- nemetonshiny:::p4_plan_choisir(plan, id, "intervenir")
  a <- p$actions[[which(vapply(p$actions, function(x) x$id, "") == id)]]
  expect_identical(c(a$option, a$tableau, a$statut), c("intervenir", "coupes", "proposee"))
  expect_equal(a$p4$p4_net_apres, 0.01953232, tolerance = 1e-6)
  # Le choix ne valide rien ; accepter est maintenant permis.
  p <- nemetonshiny:::p4_plan_accepter(p, id)
  expect_identical(p$actions[[which(vapply(p$actions, function(x) x$id, "") == id)]]$statut, "validee")
  # Aller-retour du plan choisi et valide.
  .avec_projet(function(pid) {
    expect_true(nemetonshiny:::p4_plan_sauver(pid, p))
    expect_identical(nemetonshiny:::p4_plan_charger(pid), p)
  })
  # Un fichier qui valide une action sans option est invalide.
  faux <- plan; faux$actions[[1]]$statut <- "validee"
  expect_error(nemetonshiny:::.p4_plan_lire(faux), class = "nemetonshiny_plan_p4_invalide")
  # Option vide hors repli (plan LLM) : invalide.
  llm <- nemetonshiny:::p4_plan_finaliser(prep, as.character(.reponse_json(prep)))
  llm$actions[[1]]$option <- ""
  expect_error(nemetonshiny:::.p4_plan_lire(llm), class = "nemetonshiny_plan_p4_invalide")
})

test_that("trois listes du coeur, separees, chacune dans l'ordre du coeur ; liste dans le plan", {
  prep <- .plan_prep()
  plan <- nemetonshiny:::p4_plan_finaliser(prep, as.character(.reponse_json(prep)))
  liste <- vapply(plan$actions, function(a) a$liste, "")
  ug <- vapply(plan$actions, function(a) a$ug_id, "")
  # Forêt de reference : principal = UGF 3 (rang 1), concentrante = UGF 1, acquisition = aucune.
  expect_identical(ug[liste == "principal"], prep$priorisation$principale$ugf[order(prep$priorisation$principale$rang)])
  expect_identical(ug[liste == "concentrante"], "ug1")
  expect_identical(ug[liste == "acquisition"], character(0))
  expect_identical(ug[liste == "autre"], "ug5")
  expect_identical(ug[liste == "sans_option"], "ug2")
  # Blocs dans l'ordre : principal, concentrante, acquisition, autre, sans_option.
  expect_identical(liste, c("principal", "concentrante", "autre", "sans_option"))
  expect_identical(plan$actions[[1]]$p4$rang, 1L)
  expect_identical(plan$actions[[2]]$alea_concentrante, "tempete")
  # En signal seulement : les acquisitions suivent l'ordre du coeur.
  pa <- .plan_prep(ndp = 2L)
  planA <- nemetonshiny:::p4_plan_finaliser(pa, as.character(.reponse_json(pa)))
  ugA <- vapply(planA$actions, function(a) a$ug_id, "")
  acq <- pa$priorisation$acquisitions
  expect_identical(ugA[vapply(planA$actions, function(a) a$liste, "") == "acquisition"],
                   acq$ugf[order(acq$rang)])
  # Le panneau montre un bloc par liste, avec son titre.
  i18n <- nemetonshiny:::get_i18n("fr")
  h <- as.character(nemetonshiny:::p4_plan_panel(plan, i18n, shiny::NS("t"), c(G = "generalist")))
  for (l in c("principal", "concentrante", "autre", "sans_option")) {
    expect_match(h, i18n$t(paste0("p4p_liste_", l)), fixed = TRUE)
  }
  expect_false(grepl(i18n$t("p4p_liste_acquisition"), h, fixed = TRUE))
  # Liste inconnue a la lecture : invalide.
  plan$actions[[1]]$liste <- "melange"
  expect_error(nemetonshiny:::.p4_plan_lire(plan), class = "nemetonshiny_plan_p4_invalide")
})

test_that("UGF sans option : une action `coeur` par candidate, a valider, sans LLM", {
  prep <- .plan_prep()
  for (plan in list(nemetonshiny:::p4_plan_finaliser(prep, as.character(.reponse_json(prep))),
                    nemetonshiny:::p4_plan_finaliser(prep, erreur = "x"))) {
    co <- Filter(function(a) a$origine == "coeur", plan$actions)
    # UGF 2 : la candidate d'accroissement du coeur ; UGF 4 : le coeur n'en rend aucune.
    expect_identical(vapply(co, function(a) a$ug_id, ""), "ug2")
    a <- co[[1]]
    cand <- prep$candidates[prep$candidates$ugf == "ug2", ]
    expect_identical(c(a$regle, a$tableau, a$action_id, a$statut, a$option, a$justification),
                     c("D2", "coupes", "coupe_accroissement", "proposee", "", ""))
    expect_identical(a$libelle, cand$libelle)
    expect_equal(a$p4$rendement_net, cand$p4_rendement_net)
    expect_identical(a$liste, "sans_option")
    # Elle se valide comme les autres.
    p <- nemetonshiny:::p4_plan_accepter(plan, a$id)
    expect_identical(p$actions[[which(vapply(p$actions, function(x) x$id, "") == a$id)]]$statut, "validee")
    # Aucune coupe pour UGF 4 (protection), ni action du coeur.
    expect_false(any(vapply(plan$actions, function(x) x$ug_id == "ug4", NA)))
  }
  # Le LLM ne la recoit pas a arbitrer et n'a pas a y repondre.
  expect_false(grepl("ugf_2", paste(vapply(prep$contexte[[2]]$options, function(o) o$id, ""), collapse = "")))
  expect_length(prep$contexte[[2]]$options, 0L)
  # Plusieurs candidates sans option : une action par candidate.
  prep2 <- prep
  extra <- prep$candidates[prep$candidates$ugf == "ug2", ][1, ]
  extra$action_id <- "autre_candidate"
  extra$regle <- "D2b"
  prep2$candidates <- rbind(prep$candidates, extra)
  plan2 <- nemetonshiny:::p4_plan_finaliser(prep2, erreur = "x")
  co2 <- Filter(function(a) a$origine == "coeur", plan2$actions)
  expect_identical(vapply(co2, function(a) a$action_id, ""), c("coupe_accroissement", "autre_candidate"))
  expect_identical(length(unique(vapply(co2, function(a) a$id, ""))), 2L)
  # Une coupe du coeur hors vocation production ou mixte n'entre pas au plan.
  prep3 <- prep
  prep3$ud$vocation[prep3$ud$ug_id == "ug2"] <- "protection"
  expect_length(Filter(function(a) a$origine == "coeur", nemetonshiny:::p4_plan_finaliser(prep3, erreur = "x")$actions), 0L)
  # Aller-retour.
  .avec_projet(function(pid) {
    plan <- nemetonshiny:::p4_plan_finaliser(prep2, erreur = "x")
    expect_true(nemetonshiny:::p4_plan_sauver(pid, plan))
    expect_identical(nemetonshiny:::p4_plan_charger(pid), plan)
  })
})

test_that("sans reponse (cle absente) : meme plan degrade", {
  prep <- .plan_prep()
  plan <- nemetonshiny:::p4_plan_finaliser(prep, erreur = "cle_absente")
  expect_identical(c(plan$origine, plan$erreur), c("repli", "api"))
  expect_length(plan$actions, 4L)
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
    expect_length(plan$actions, 4L)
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
  # Plan degrade : rien de retenu, la seule option portee est l'acquisition (jamais une coupe).
  expect_true(all(vapply(plan$actions, function(a) a$option == "" && a$origine == "repli" &&
    all(vapply(a$options, function(o) o$option == "acquisition" && o$tableau != "coupes", NA)), NA)))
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

test_that("tableau : celui du coeur pour l'option retenue, pas un choix du LLM", {
  prep <- .plan_prep()
  # UGF 1 `conserver` : tableau `aucun` ; ni recolte ni coupes dans les deux cas, donc
  # l'invariant recolte <=> coupes ne l'attrape pas : seul `tableau_modifie` le fait.
  r <- .reponse_json(prep, modif = function(a) { a[[1]]$tableau <- "travaux"; a })
  plan <- nemetonshiny:::p4_plan_finaliser(prep, as.character(r))
  expect_true("tableau_modifie" %in% .rejets_codes(plan))
  expect_false("tableau_incoherent" %in% .rejets_codes(plan))
  expect_identical(plan$origine, "repli")
  # Le motif est traduit et visible.
  i18n <- nemetonshiny:::get_i18n("fr")
  h <- as.character(nemetonshiny:::p4_plan_panel(plan, i18n, shiny::NS("t"), c(G = "generalist")))
  expect_match(h, i18n$t("p4r_tableau_modifie"), fixed = TRUE)
})

test_that("ndp_min_decision = 4 avec NDP 3 : le contexte et le validateur disent la meme chose", {
  projet <- .p4_projet_ref(ndp = 3L)
  projet$metadata$p4_regles_actions <- list(ndp_min_decision = 4L)
  prep <- .plan_prep(projet = projet)
  # Le coeur ne marque pas ces UGF « signal seulement », mais leur seul choix est l'acquisition.
  expect_false(any(vapply(prep$contexte, function(x) isTRUE(x$p4$signal_seulement), NA)))
  expect_setequal(prep$choix$option, "acquisition")
  ids <- vapply(prep$contexte, function(x) paste(vapply(x$options, function(o) o$id, ""), collapse = ","), "")
  expect_true(all(ids == "acquisition"))
  # Le validateur accepte l'acquisition et refuse toute autre option.
  ok <- nemetonshiny:::p4_plan_finaliser(prep, as.character(.reponse_json(prep)))
  expect_identical(ok$origine, "llm")
  mauvais <- .reponse_json(prep, modif = function(a) { a[[1]]$option <- "intervenir"; a })
  expect_true("signal_hors_acquisition" %in%
                .rejets_codes(nemetonshiny:::p4_plan_finaliser(prep, as.character(mauvais))))
})

test_that("garde_profil du profil : transmis aussi aux candidates du coeur", {
  vu <- list()
  orig_cand <- nemeton::p4_actions_candidates
  orig_opt <- nemeton::p4_options
  testthat::local_mocked_bindings(
    p4_plan_garde_profil = function(profil) function(x) rep(TRUE, nrow(x)),
    .package = "nemetonshiny")
  testthat::local_mocked_bindings(
    p4_actions_candidates = function(...) { vu$cand <<- list(...)$garde_profil; orig_cand(...) },
    p4_options = function(...) { vu$opt <<- list(...)$garde_profil; orig_opt(...) },
    .package = "nemeton")
  .plan_prep()
  expect_true(is.function(vu$cand))
  expect_true(is.function(vu$opt))
})

test_that("conflit_profils : profil courant refuse, doublons retires, libelles affiches", {
  prep <- .plan_prep("naturaliste")
  conflit <- function(l) .reponse_json(prep, modif = function(a) { a[[1]]$conflit_profils <- as.list(l); a })
  # Le profil courant ne peut pas etre « en conflit » avec lui-meme.
  p <- nemetonshiny:::p4_plan_finaliser(prep, as.character(conflit("naturaliste")))
  expect_true("conflit_profils_invalide" %in% .rejets_codes(p))
  # Doublons retires.
  p <- nemetonshiny:::p4_plan_finaliser(prep, as.character(conflit(c("industrie_bois", "industrie_bois"))))
  expect_identical(p$origine, "llm")
  a <- p$actions[[which(vapply(p$actions, function(x) x$ug_id, "") == "ug1")]]
  expect_identical(a$conflit_profils, "industrie_bois")
  # Le panneau montre le libelle du profil, pas sa cle.
  h <- as.character(nemetonshiny:::p4_plan_panel(p, nemetonshiny:::get_i18n("fr"), shiny::NS("t"),
                                                 c(`Industrie du bois` = "industrie_bois")))
  i18n <- nemetonshiny:::get_i18n("fr")
  expect_match(h, paste0(i18n$t("p4p_conflit"), "[^<]*</strong>[^<]*Industrie du bois"))
  expect_false(grepl("autrement[^<]*</strong>[^<]*industrie_bois", h))
  # Le prompt de l'utilisateur reste identique d'un profil a l'autre : la consigne est dans le systeme.
  expect_match(prep$system, "naturaliste", fixed = TRUE)
})

test_that("extraction du JSON : bloc json d'abord, sinon premier objet qui se lit", {
  ex <- nemetonshiny:::.p4_plan_extraire_json
  # Bloc ```json apres de la prose pleine d'accolades.
  t1 <- paste("Voici {mon} plan, avec des accolades {pas du json} dans la prose.",
              "```json", '{"actions": []}', "```", "Fin {x}.", sep = "\n")
  expect_identical(ex(t1), list(actions = list()))
  # Sans bloc : le premier objet qui se parse, pas du premier `{` au dernier `}`.
  t2 <- 'Note {a} puis la reponse {"actions": [{"ugf": "ugf_1"}]} et un reste {b}.'
  expect_identical(ex(t2)$actions[[1]]$ugf, "ugf_1")
  # Un bloc qui ne se lit pas laisse la place au suivant.
  t3 <- paste("```json", "{pas du json", "```", "```", '{"actions": []}', "```", sep = "\n")
  expect_identical(ex(t3), list(actions = list()))
  expect_null(ex("rien {a} ici"))
  expect_null(ex(NA_character_))
  # Bout en bout : la prose avec accolades ne casse pas la validation.
  prep <- .plan_prep()
  rep <- paste0("Mon analyse {provisoire} :\n```json\n", .reponse_json(prep), "\n```\nCordialement {IA}")
  expect_identical(nemetonshiny:::p4_plan_finaliser(prep, rep)$origine, "llm")
})

test_that("p4_plan_lancer ne rejette jamais : une erreur de finalisation donne le repli, motif erreur", {
  prep <- .plan_prep()
  testthat::local_mocked_bindings(
    p4_plan_valider_reponse = function(...) stop("bug interne"), .package = "nemetonshiny")
  plan <- .plan_lance(prep, as.character(.reponse_json(prep)))
  expect_identical(c(plan$origine, plan$erreur), c("repli", "erreur"))
  expect_length(plan$actions, 4L)
  # Le motif est visible dans le panneau.
  i18n <- nemetonshiny:::get_i18n("fr")
  h <- as.character(nemetonshiny:::p4_plan_panel(plan, i18n, shiny::NS("t"), c(G = "generalist")))
  expect_match(h, i18n$t("p4p_repli_erreur"), fixed = TRUE)
  # Dernier recours : meme le repli echoue -> la promesse se resout (NULL), sans rejet.
  testthat::local_mocked_bindings(
    p4_plan_finaliser = function(...) stop("tout casse"), .package = "nemetonshiny")
  expect_null(.plan_lance(prep, as.character(.reponse_json(prep)), attendre_null = TRUE))
})

# ---- Persistance --------------------------------------------------------------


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

test_that("plan : lecture stricte, fichier invalide mis de cote (renomme), jamais ecrase", {
  skip_if_not_installed("sf")
  prep <- .plan_prep()
  plan0 <- nemetonshiny:::p4_plan_finaliser(prep, as.character(.reponse_json(prep)))
  # Chaque liste fermee et l'identifiant sont exiges, a la lecture.
  casse <- list(
    statut = function(p) { p$actions[[1]]$statut <- "bidule"; p },
    origine_action = function(p) { p$actions[[1]]$origine <- "ia"; p },
    origine_plan = function(p) { p$origine <- "autre"; p },
    tableau = function(p) { p$actions[[1]]$tableau <- "ailleurs"; p },
    option = function(p) { p$actions[[1]]$option <- "raser"; p },
    id_absent = function(p) { p$actions[[1]]$id <- NULL; p },
    id_vide = function(p) { p$actions[[1]]$id <- ""; p },
    id_double = function(p) { p$actions[[2]]$id <- p$actions[[1]]$id; p })
  for (nom in names(casse)) {
    expect_error(nemetonshiny:::.p4_plan_lire(casse[[nom]](plan0)),
                 class = "nemetonshiny_plan_p4_invalide", info = nom)
  }
  expect_identical(nemetonshiny:::.p4_plan_lire(plan0), plan0)
  # Un fichier invalide est renomme : la place est libre, rien n'est ecrase, un avertissement le dit.
  .avec_projet(function(pid) {
    f <- nemetonshiny:::p4_plan_chemin(pid)
    for (nom in c("statut", "tableau", "option", "id_vide")) {
      nemetonshiny:::p4_plan_sauver(pid, plan0)
      brut <- jsonlite::read_json(f)
      brut$actions[[1]] <- jsonlite::parse_json(
        jsonlite::toJSON(casse[[nom]](list(actions = list(plan0$actions[[1]])))$actions[[1]],
                         auto_unbox = TRUE, null = "null", na = "null"))
      jsonlite::write_json(brut, f, auto_unbox = TRUE, null = "null")
      avant <- paste(readLines(f, warn = FALSE), collapse = "\n")
      expect_warning(res <- nemetonshiny:::p4_plan_charger(pid),
                     class = "nemetonshiny_plan_p4_invalide", info = nom)
      expect_null(res)
      expect_false(file.exists(f), info = nom)
      mis <- list.files(dirname(f), "^plan_p4\\.illisible-", full.names = TRUE)
      lus <- vapply(mis, function(m) paste(readLines(m, warn = FALSE), collapse = "\n"), "")
      expect_true(avant %in% lus, info = nom)
    }
    # Plusieurs mises de cote dans la meme seconde ne s'ecrasent pas.
    expect_length(list.files(dirname(f), "^plan_p4\\.illisible-"), 4L)
  })
})

test_that("plan : textes null deviennent vides, label NA aussi, aller-retour a l'identique", {
  skip_if_not_installed("sf")
  projet <- .p4_projet_ref()
  projet$indicators_sf$label[3] <- NA_character_
  projet$ugs$label[3] <- NA_character_
  prep <- .plan_prep(projet = projet)
  plan <- nemetonshiny:::p4_plan_finaliser(prep, erreur = "x")
  a3 <- plan$actions[[which(vapply(plan$actions, function(a) a$ug_id, "") == "ug3")]]
  expect_identical(a3$ugf_nom, "")
  .avec_projet(function(pid) {
    expect_true(nemetonshiny:::p4_plan_sauver(pid, plan))
    expect_identical(nemetonshiny:::p4_plan_charger(pid), plan)
    # Des champs texte `null` dans le fichier : lus comme des chaines vides.
    f <- nemetonshiny:::p4_plan_chemin(pid)
    txt <- paste(readLines(f, warn = FALSE), collapse = "\n")
    txt <- gsub('"justification": ""', '"justification": null', txt, fixed = TRUE)
    txt <- gsub('"arbitrage": ""', '"arbitrage": null', txt, fixed = TRUE)
    txt <- gsub('"ugf_nom": ""', '"ugf_nom": null', txt, fixed = TRUE)
    expect_true(grepl('"ugf_nom": null', txt, fixed = TRUE))
    writeLines(txt, f)
    lu <- nemetonshiny:::p4_plan_charger(pid)
    expect_identical(lu, plan)
  })
  expect_identical(nemetonshiny:::.p4_txt(NULL), "")
  expect_identical(nemetonshiny:::.p4_txt(NA_character_), "")
})

test_that("copie datee du plan avant remplacement, seulement s'il porte du travail de l'utilisateur", {
  skip_if_not_installed("sf")
  prep <- .plan_prep()
  plan <- nemetonshiny:::p4_plan_finaliser(prep, as.character(.reponse_json(prep)))
  expect_false(nemetonshiny:::p4_plan_a_validations(plan))
  expect_false(nemetonshiny:::p4_plan_a_validations(NULL))
  expect_true(nemetonshiny:::p4_plan_a_validations(
    nemetonshiny:::p4_plan_accepter(plan, plan$actions[[1]]$id)))
  expect_false(nemetonshiny:::p4_plan_a_validations(
    nemetonshiny:::p4_plan_rejeter(plan, plan$actions[[1]]$id)))
  .avec_projet(function(pid) {
    expect_null(nemetonshiny:::p4_plan_archiver(pid))             # rien a garder
    nemetonshiny:::p4_plan_sauver(pid, plan)
    c1 <- nemetonshiny:::p4_plan_archiver(pid)
    c2 <- nemetonshiny:::p4_plan_archiver(pid)                    # meme seconde : autre nom
    expect_true(all(file.exists(c(c1, c2))))
    expect_false(identical(c1, c2))
    expect_match(basename(c1), "^plan_p4\\.[0-9]{8}_[0-9]{6}")
    expect_identical(readLines(c1, warn = FALSE), readLines(nemetonshiny:::p4_plan_chemin(pid), warn = FALSE))
  })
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
  # Liste explicite des motifs de rejet : elle doit etre celle des cles `p4r_*`.
  motifs <- c("reponse_illisible", "action_illisible", "champ_manquant", "champ_en_trop",
              "ugf_inconnue", "ugf_doublon", "reponse_sans_action", "ugf_manquante", "statut_invalide",
              "option_inventee", "signal_hors_acquisition", "tableau_invalide",
              "tableau_incoherent", "tableau_modifie", "coupe_hors_vocation",
              "texte_invalide", "annee_invalide", "conflit_profils_invalide")
  cles_motifs <- sub("^p4r_", "", grep("^p4r_", names(nemetonshiny:::TRANSLATIONS), value = TRUE))
  expect_setequal(cles_motifs, motifs)
  # Tout motif que le service ecrit en dur est dans la liste.
  skip_sans_sources(chemin_source("R", "service_p4_plan.R"))
  lignes <- readLines(chemin_source("R", "service_p4_plan.R"), warn = FALSE)
  lignes <- sub("#.*$", "", lignes)
  appels <- grep("\\brej\\(|code = \"", lignes, value = TRUE)
  codes <- unique(gsub('"', "", unlist(regmatches(appels, gregexpr('"[a-z_]+"', appels)))))
  expect_gt(length(codes), 10L)
  expect_true(all(codes %in% motifs), info = paste(setdiff(codes, motifs), collapse = ", "))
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
    expect_length(plan$actions, 4L)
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

# ---- Module : erreurs, confirmation, tache en cours -----------------------------

# Capte les toasts du module (cles i18n, pas de texte fige).
.capter_toasts <- function(env = parent.frame()) {
  vus <- new.env()
  vus$msgs <- character(0)
  testthat::local_mocked_bindings(
    showNotification = function(ui, ..., type = "message") {
      vus$msgs <- c(vus$msgs, if (is.character(ui)) ui else "")
      invisible("id")
    },
    .package = "shiny", .env = env)
  vus
}

test_that("module : une erreur du coeur est attrapee, toast d'erreur, aucun plan ecrit, session intacte", {
  skip_if_not_installed("sf")
  .avec_projet(function(pid) {
    testthat::local_mocked_bindings(get_llm_api_key_var = function(provider) NULL,
                                    .package = "nemetonshiny")
    toasts <- .capter_toasts()
    projet <- .p4_projet_ref()
    # Regles refusees par le validateur du coeur (plancher de 3).
    projet$metadata$p4_regles_actions <- list(ndp_min_decision = 2L)
    etat <- .etat_app(projet, pid)
    shiny::testServer(nemetonshiny:::mod_p4_plan_server,
      args = list(app_state = etat, family_scores = shiny::reactive(projet$indicators_sf)), {
        expect_no_error(session$setInputs(profil = "generalist", generer = 1))
        # La session vit encore : un second clic repasse par la meme erreur, sans fermer.
        expect_no_error(session$setInputs(generer = 2))
      })
    expect_false(file.exists(nemetonshiny:::p4_plan_chemin(pid)))
    # Mission 295 : des regles refusees donnent le message des regles, plus
    # le message generique « regles ou parametres ».
    expect_true(nemetonshiny:::get_i18n("fr")$t("p4p_err_regles") %in% toasts$msgs)
  })
})

test_that("module : plan avec actions validees, Generer demande confirmation et ne remplace rien", {
  skip_if_not_installed("sf")
  .avec_projet(function(pid) {
    testthat::local_mocked_bindings(get_llm_api_key_var = function(provider) "CLE_P4_ABSENTE",
                                    .package = "nemetonshiny")
    withr::local_envvar(CLE_P4_ABSENTE = "")
    projet <- .p4_projet_ref()
    prep <- .plan_prep(projet = projet)
    plan <- nemetonshiny:::p4_plan_finaliser(prep, as.character(.reponse_json(prep)))
    plan <- nemetonshiny:::p4_plan_accepter(plan, plan$actions[[1]]$id)
    nemetonshiny:::p4_plan_sauver(pid, plan)
    avant <- readLines(nemetonshiny:::p4_plan_chemin(pid), warn = FALSE)
    modales <- 0L
    testthat::local_mocked_bindings(
      showModal = function(...) { modales <<- modales + 1L; invisible() },
      .package = "shiny")
    etat <- .etat_app(projet, pid)
    dossier <- dirname(nemetonshiny:::p4_plan_chemin(pid))
    shiny::testServer(nemetonshiny:::mod_p4_plan_server,
      args = list(app_state = etat, family_scores = shiny::reactive(projet$indicators_sf)), {
        session$setInputs(profil = "naturaliste", generer = 1)
        # Modale posee, plan intact, aucune copie.
        expect_identical(modales, 1L)
        expect_identical(readLines(nemetonshiny:::p4_plan_chemin(pid), warn = FALSE), avant)
        expect_length(list.files(dossier, "^plan_p4\\.[0-9]"), 0L)
        # Confirmation : copie datee de l'ancien plan, puis nouveau plan (sans cle : repli).
        session$setInputs(generer_confirme = 1)
        copies <- list.files(dossier, "^plan_p4\\.[0-9]", full.names = TRUE)
        expect_length(copies, 1L)
        expect_identical(readLines(copies, warn = FALSE), avant)
        nouveau <- nemetonshiny:::p4_plan_charger(pid)
        expect_identical(c(nouveau$origine, nouveau$profil), c("repli", "naturaliste"))
      })
  })
})

test_that("module : plan sans travail de l'utilisateur, remplace sans modale ni copie", {
  skip_if_not_installed("sf")
  .avec_projet(function(pid) {
    testthat::local_mocked_bindings(get_llm_api_key_var = function(provider) "CLE_P4_ABSENTE",
                                    .package = "nemetonshiny")
    withr::local_envvar(CLE_P4_ABSENTE = "")
    projet <- .p4_projet_ref()
    prep <- .plan_prep(projet = projet)
    plan <- nemetonshiny:::p4_plan_finaliser(prep, as.character(.reponse_json(prep)))
    plan <- nemetonshiny:::p4_plan_rejeter(plan, plan$actions[[1]]$id)  # rejeter n'est pas valider
    nemetonshiny:::p4_plan_sauver(pid, plan)
    modales <- 0L
    testthat::local_mocked_bindings(
      showModal = function(...) { modales <<- modales + 1L; invisible() }, .package = "shiny")
    shiny::testServer(nemetonshiny:::mod_p4_plan_server,
      args = list(app_state = .etat_app(projet, pid),
                  family_scores = shiny::reactive(projet$indicators_sf)), {
        session$setInputs(profil = "generalist", generer = 1)
      })
    expect_identical(modales, 0L)
    expect_length(list.files(dirname(nemetonshiny:::p4_plan_chemin(pid)), "^plan_p4\\.[0-9]"), 0L)
    expect_identical(nemetonshiny:::p4_plan_charger(pid)$origine, "repli")
  })
})

test_that("module : pendant la redaction, accepter, modifier et rejeter sont sans effet", {
  skip_if_not_installed("sf")
  .avec_projet(function(pid) {
    testthat::local_mocked_bindings(get_llm_api_key_var = function(provider) NULL,
                                    .package = "nemetonshiny")
    # La tache ne se termine jamais : le statut reste « running ».
    testthat::local_mocked_bindings(
      p4_plan_lancer = function(prep) promises::promise(function(resolve, reject) NULL),
      .package = "nemetonshiny")
    modales <- 0L
    testthat::local_mocked_bindings(
      showModal = function(...) { modales <<- modales + 1L; invisible() }, .package = "shiny")
    projet <- .p4_projet_ref()
    prep <- .plan_prep(projet = projet)
    plan <- nemetonshiny:::p4_plan_finaliser(prep, as.character(.reponse_json(prep)))
    nemetonshiny:::p4_plan_sauver(pid, plan)
    avant <- readLines(nemetonshiny:::p4_plan_chemin(pid), warn = FALSE)
    id <- plan$actions[[1]]$id
    shiny::testServer(nemetonshiny:::mod_p4_plan_server,
      args = list(app_state = .etat_app(projet, pid),
                  family_scores = shiny::reactive(projet$indicators_sf)), {
        session$setInputs(profil = "generalist", generer = 1)
        session$flushReact()
        expect_identical(task$status(), "running")
        session$setInputs(accepter = list(id = id))
        session$setInputs(rejeter = list(id = id))
        session$setInputs(modifier = list(id = id))
        session$setInputs(edit_libelle = "X", edit_annee = "2030", edit_ok = 1)
        expect_identical(readLines(nemetonshiny:::p4_plan_chemin(pid), warn = FALSE), avant)
        expect_identical(modales, 0L)
      })
  })
})

test_that("module : tache en erreur -> plan degrade du coeur, origine repli, motif erreur", {
  skip_if_not_installed("sf")
  .avec_projet(function(pid) {
    testthat::local_mocked_bindings(get_llm_api_key_var = function(provider) NULL,
                                    .package = "nemetonshiny")
    testthat::local_mocked_bindings(
      p4_plan_lancer = function(prep) promises::promise_reject("boum"), .package = "nemetonshiny")
    projet <- .p4_projet_ref()
    shiny::testServer(nemetonshiny:::mod_p4_plan_server,
      args = list(app_state = .etat_app(projet, pid),
                  family_scores = shiny::reactive(projet$indicators_sf)), {
        session$setInputs(profil = "generalist", generer = 1)
        # ExtendedTask signale l'erreur par un avertissement : attendu ici.
        suppressWarnings(for (i in 1:60) { later::run_now(0.05); session$flushReact()
          if (!is.null(nemetonshiny:::p4_plan_charger(pid))) break })
        plan <- nemetonshiny:::p4_plan_charger(pid)
        expect_identical(c(plan$origine, plan$erreur), c("repli", "erreur"))
        expect_length(plan$actions, 4L)
      })
  })
})

test_that("panneau : gestes desactives pendant la redaction ; bouton Generer ambre seul", {
  prep <- .plan_prep()
  plan <- nemetonshiny:::p4_plan_finaliser(prep, as.character(.reponse_json(prep)))
  i18n <- nemetonshiny:::get_i18n("fr")
  ch <- c(Generaliste = "generalist")
  libre <- as.character(nemetonshiny:::p4_plan_panel(plan, i18n, shiny::NS("t"), ch))
  occupe <- as.character(nemetonshiny:::p4_plan_panel(plan, i18n, shiny::NS("t"), ch, occupe = TRUE))
  expect_false(grepl("disabled", libre, fixed = TRUE))
  # Trois boutons par action, tous desactives.
  expect_equal(lengths(regmatches(occupe, gregexpr("<button[^>]*disabled", occupe))), 3L * length(plan$actions))
  # Bouton Generer : btn-ia, sans variante « light » ni vert par defaut.
  bouton <- regmatches(libre, regexpr("<button[^>]*generer[^>]*>", libre))
  expect_match(bouton, "btn-ia", fixed = TRUE)
  expect_false(grepl("btn-light|btn-primary", bouton))
})

test_that("aucun litteral /an ni ' : ' dans l'interface du plan", {
  skip_sans_sources(chemin_source("R", "mod_p4_plan.R"))
  l <- readLines(chemin_source("R", "mod_p4_plan.R"), warn = FALSE)
  l <- l[!grepl("^\\s*#", l)]
  expect_false(any(grepl('"/an"|" : "', l)))
  # Le montant annuel passe par i18n.
  i18n_en <- nemetonshiny:::get_i18n("en")
  expect_identical(sprintf(i18n_en$t("p4p_par_an"), "100"), "100/yr")
})

test_that("module : plan degrade, accepter refuse sans option, choisir puis accepter", {
  skip_if_not_installed("sf")
  .avec_projet(function(pid) {
    testthat::local_mocked_bindings(get_llm_api_key_var = function(provider) NULL,
                                    .package = "nemetonshiny")
    toasts <- .capter_toasts()
    projet <- .p4_projet_ref()
    prep <- .plan_prep(projet = projet)
    nemetonshiny:::p4_plan_sauver(pid, nemetonshiny:::p4_plan_finaliser(prep, erreur = "x"))
    shiny::testServer(nemetonshiny:::mod_p4_plan_server,
      args = list(app_state = .etat_app(projet, pid),
                  family_scores = shiny::reactive(projet$indicators_sf)), {
        session$setInputs(accepter = list(id = "p4_ug3"))
        a <- function(id) Filter(function(x) x$id == id, nemetonshiny:::p4_plan_charger(pid)$actions)[[1]]
        expect_identical(c(a("p4_ug3")$statut, a("p4_ug3")$option), c("proposee", ""))
        expect_true(nemetonshiny:::get_i18n("fr")$t("p4p_err_option") %in% toasts$msgs)
        session$setInputs(choisir = list(id = "p4_ug3", option = "intervenir"))
        expect_identical(c(a("p4_ug3")$option, a("p4_ug3")$tableau), c("intervenir", "coupes"))
        session$setInputs(accepter = list(id = "p4_ug3"))
        expect_identical(a("p4_ug3")$statut, "validee")
      })
  })
})

test_that("panneau : plan degrade, options du coeur proposees, accepter et modifier desactives", {
  prep <- .plan_prep()
  plan <- nemetonshiny:::p4_plan_finaliser(prep, erreur = "x")
  i18n <- nemetonshiny:::get_i18n("fr")
  h <- as.character(nemetonshiny:::p4_plan_panel(plan, i18n, shiny::NS("t"), c(G = "generalist")))
  expect_match(h, i18n$t("p4p_choisir_msg"), fixed = TRUE)
  expect_match(h, i18n$t("p4p_dominee"), fixed = TRUE)
  expect_match(h, "t-choisir", fixed = TRUE)
  # Trois actions a choisir : accepter et modifier desactives (2 x 3), rejeter non.
  desactives <- regmatches(h, gregexpr("<button[^>]*disabled[^>]*>[^<]*", h))[[1]]
  expect_equal(sum(grepl(paste0(">", i18n$t("p4p_accepter"), "$"), desactives)), 3L)
  expect_equal(sum(grepl(paste0(">", i18n$t("p4p_rejeter"), "$"), desactives)), 0L)
})

# ---- Mission 306 : plan par lots, rendement toujours visible --------------------

# LLM simule : repond, pour chaque requete, aux seules UGF presentes dans le prompt.
.chat_par_lot <- function(prep, tronquer_apres = Inf) {
  force(prep)
  n_appels <- 0L
  function(system_prompt) {
    list(chat = function(prompt, echo = FALSE) {
      n_appels <<- n_appels + 1L
      tout <- jsonlite::fromJSON(as.character(.reponse_json(prep)), simplifyVector = FALSE)
      pres <- Filter(function(a) grepl(paste0('"', a$ugf, '"'), prompt, fixed = TRUE), tout$actions)
      if (n_appels > tronquer_apres) pres <- list()
      as.character(jsonlite::toJSON(list(actions = pres), auto_unbox = TRUE))
    })
  }
}

test_that("le plan est demande par lots d'UGF et reassemble : aucune UGF manquante", {
  prep <- .plan_prep()
  testthat::local_mocked_bindings(.P4_PLAN_LOT_UGF = 2L, .package = "nemetonshiny")
  lots <- nemetonshiny:::.p4_plan_lots(prep)
  expect_gt(length(lots), 1L)
  withr::local_options(nemetonshiny.llm_inline = TRUE)
  testthat::local_mocked_bindings(create_llm_chat = .chat_par_lot(prep), .env = environment())
  out <- NULL
  promises::then(nemetonshiny:::p4_plan_lancer(prep), function(p) out <<- p)
  for (i in 1:60) { later::run_now(0.05); if (!is.null(out)) break }
  expect_identical(out$origine, "llm")
  expect_length(out$actions, 4L)
  expect_length(out$rejets, 0L)
})

test_that("un lot sans reponse n'est jamais accepte en silence : motif ugf_manquante dit en francais", {
  prep <- .plan_prep()
  testthat::local_mocked_bindings(.P4_PLAN_LOT_UGF = 2L, .package = "nemetonshiny")
  withr::local_options(nemetonshiny.llm_inline = TRUE)
  testthat::local_mocked_bindings(create_llm_chat = .chat_par_lot(prep, tronquer_apres = 1L),
                                  .env = environment())
  out <- NULL
  promises::then(nemetonshiny:::p4_plan_lancer(prep), function(p) out <<- p)
  for (i in 1:60) { later::run_now(0.05); if (!is.null(out)) break }
  expect_identical(out$origine, "repli")
  expect_true("ugf_manquante" %in% .rejets_codes(out))
  expect_match(nemetonshiny:::get_i18n("fr")$t("p4r_ugf_manquante"), "relancer")
})

test_that("une foret de 50 UGF donne 7 requetes, chacune bornee a 8 UGF", {
  ctx <- lapply(1:50, function(i) list(ugf = paste0("ugf_", i), options = list(list(id = "a"))))
  lots <- nemetonshiny:::.p4_plan_lots(list(contexte = ctx, language = "fr", profil = "generalist",
                                            annee_base = 2026L, horizon_annees = 20L))
  expect_length(lots, 7L)
  expect_equal(vapply(lots, function(p) lengths(regmatches(p, gregexpr('"ugf": "ugf_', p))), 1L, USE.NAMES = FALSE),
               c(rep(8L, 6L), 2L))
})

test_that("les cartes du rendement et du plan ne se remplissent ni ne se retrecissent", {
  i18n <- nemetonshiny:::get_i18n("fr")
  h <- as.character(nemetonshiny:::p4_synthese_panel(list(synthese = NULL, ruine = NULL), i18n))
  expect_match(h, "flex-shrink-0", fixed = TRUE)
  expect_false(grepl("html-fill-item", h, fixed = TRUE))
  hp <- as.character(nemetonshiny:::p4_plan_panel(NULL, i18n, shiny::NS("t"), c(G = "generalist")))
  expect_match(hp, "flex-shrink-0", fixed = TRUE)
  expect_false(grepl("html-fill-item", hp, fixed = TRUE))
})

test_that("cliquer sur Rediger ne touche pas a la carte du rendement (current_project inchange)", {
  prep <- .plan_prep()
  projet <- .p4_projet_ref(ndp = 3L)
  h0 <- as.character(nemetonshiny:::p4_synthese_panel(
    suppressWarnings(nemetonshiny:::p4_calculer(projet, projet$indicators_sf)), nemetonshiny:::get_i18n("fr")))
  # L'ecriture du plan passe par `plan_rv`/disque, pas par app_state$current_project.
  f <- testthat::test_path("../../R/mod_p4_plan.R")
  testthat::skip_if_not(file.exists(f), "sources R/ absentes (paquet installe)")
  src <- paste(readLines(f, warn = FALSE), collapse = "\n")
  expect_false(grepl("app_state\\$current_project\\s*<-", src))
  expect_gt(nchar(h0), 500L)
  expect_match(h0, nemetonshiny:::get_i18n("fr")$t("p4_synth_titre"), fixed = TRUE)
})

# ---- Mission 306 (reprise 1) : cause de « UGF sans reponse » + clic simule ------

test_that("UGF attendues = UGF qui ont des options dans le contexte envoye, et une reponse realiste n'a aucun rejet", {
  prep <- .plan_prep()
  corr <- prep$correspondance
  avec <- vapply(prep$contexte, function(x) length(x$options) > 0L, logical(1))
  attendues <- corr$ugf_contexte[corr$ugf %in% prep$choix$ug_id]
  expect_setequal(attendues, vapply(prep$contexte, function(x) x$ugf, character(1))[avec])
  expect_identical(nemetonshiny:::p4_plan_valider_reponse(as.character(.reponse_json(prep)), prep)$rejets, list())
})

test_that("contexte du coeur sans options pour une UGF a choix : les options du choix sont injectees", {
  prep <- .plan_prep()
  ctx <- prep$contexte
  attr(ctx, "correspondance") <- NULL
  for (i in seq_along(ctx)) ctx[[i]]$options <- list()
  ctx2 <- nemetonshiny:::.p4_plan_enrichir_contexte(ctx, prep$correspondance, prep$choix)
  avec <- vapply(ctx2, function(x) length(x$options) > 0L, logical(1))
  attendues <- prep$correspondance$ugf_contexte[prep$correspondance$ugf %in% prep$choix$ug_id]
  expect_setequal(vapply(ctx2, function(x) x$ugf, character(1))[avec], attendues)
})

test_that("JSON valide sans aucune action : un seul motif clair, pas N ugf_manquante", {
  prep <- .plan_prep()
  v <- nemetonshiny:::p4_plan_valider_reponse('{"actions": []}', prep)
  expect_false(v$ok)
  expect_identical(vapply(v$rejets, function(r) r$code, character(1)), "reponse_sans_action")
  expect_match(nemetonshiny:::get_i18n("fr")$t("p4r_reponse_sans_action"), "aucune action")
})

test_that("le premier lot est reessaye comme les autres", {
  appels <- 0L
  testthat::local_mocked_bindings(
    create_llm_chat = function(system_prompt) list(chat = function(prompt, echo = FALSE) {
      appels <<- appels + 1L
      if (appels == 1L) stop("panne") else "ok"
    }), .package = "nemetonshiny")
  r <- nemetonshiny:::.llm_batch_run("s", list(a = "x"), retries = 1L, retry_first = TRUE)
  expect_identical(r$results$a, "ok")
  expect_identical(appels, 2L)
})

test_that("clic sur Rediger : la sortie p4_synthese n'est ni invalidee ni videe (testServer)", {
  projet <- .p4_projet_ref(ndp = 3L)
  testthat::local_mocked_bindings(
    p4_plan_lancer = function(prep) promises::promise(function(resolve, reject) NULL),
    deny_if_readonly = function(...) FALSE,
    get_llm_api_key_var = function(...) NULL,
    .package = "nemetonshiny")
  app_state <- shiny::reactiveValues(current_project = projet, language = "fr",
                                     project_id = "p306", current_user = NULL)
  shiny::testServer(nemetonshiny:::mod_synthesis_server, args = list(app_state = app_state), {
    avant <- as.character(output$p4_synthese$html)
    n_avant <- nchar(avant)
    expect_gt(n_avant, 500L)
    session$setInputs(`p4_plan-generer` = 1L)
    session$flushReact()
    apres <- as.character(output$p4_synthese$html)
    expect_identical(apres, avant)
  })
})
