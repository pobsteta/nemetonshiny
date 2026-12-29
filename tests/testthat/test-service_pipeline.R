# Tests for service_pipeline.R
# Machine a etats du lancement enchaine ("Tout calculer").

test_that("pipeline_new_run impose l'ordre du registre", {
  # L'appelant peut passer les ids dans n'importe quel ordre (cases a cocher
  # d'une modale) : c'est le registre qui decide de l'ordre d'execution, pas
  # l'ordre de selection - sinon l'IA pourrait tourner avant les indicateurs
  # qu'elle resume.
  etat <- nemetonshiny:::pipeline_new_run(
    c("ia_plan", "indicateurs", "desserte"))
  expect_equal(etat$steps, c("indicateurs", "desserte", "ia_plan"))
})

test_that("pipeline_new_run ignore les ids inconnus sans echouer", {
  etat <- nemetonshiny:::pipeline_new_run(c("indicateurs", "moteur_fantome"))
  expect_equal(etat$steps, "indicateurs")
})

test_that("un run parcourt ses etapes dans l'ordre", {
  etat <- nemetonshiny:::pipeline_new_run(c("indicateurs", "desserte"))
  expect_equal(nemetonshiny:::pipeline_current_step(etat), "indicateurs")

  etat <- nemetonshiny:::pipeline_record(etat, "indicateurs", "ok")
  expect_equal(nemetonshiny:::pipeline_current_step(etat), "desserte")

  etat <- nemetonshiny:::pipeline_record(etat, "desserte", "ok")
  expect_null(nemetonshiny:::pipeline_current_step(etat))
  expect_true(nemetonshiny:::pipeline_is_done(etat))
  expect_false(is.null(etat$ended))
})

test_that("une etape en echec n'interrompt pas la chaine", {
  # Decision produit : on continue et on rapporte a la fin. Un run de plusieurs
  # heures ne doit pas s'arreter au bout de dix minutes sur un moteur
  # secondaire.
  etat <- nemetonshiny:::pipeline_new_run(
    c("indicateurs", "desserte", "ia_plan"))
  etat <- nemetonshiny:::pipeline_record(etat, "indicateurs", "error", "boum")
  expect_equal(nemetonshiny:::pipeline_current_step(etat), "desserte")

  etat <- nemetonshiny:::pipeline_record(etat, "desserte", "ok")
  expect_equal(nemetonshiny:::pipeline_current_step(etat), "ia_plan")

  rep <- nemetonshiny:::pipeline_report(etat)
  expect_equal(rep$status[rep$step_id == "indicateurs"], "error")
  expect_equal(rep$message[rep$step_id == "indicateurs"], "boum")
})

test_that("une reponse tardive ne rejoue pas et ne decale pas le curseur", {
  # Un module qui repond deux fois (retry, resultat rejoue apres reconnexion)
  # ecraserait sinon le resultat de l'etape SUIVANTE et ferait sauter une
  # etape - le run se terminerait en silence avec une etape jamais lancee.
  etat <- nemetonshiny:::pipeline_new_run(
    c("indicateurs", "desserte", "ia_plan"))
  etat <- nemetonshiny:::pipeline_record(etat, "indicateurs", "ok")
  etat <- nemetonshiny:::pipeline_record(etat, "indicateurs", "error", "tardif")

  expect_equal(nemetonshiny:::pipeline_current_step(etat), "desserte")
  rep <- nemetonshiny:::pipeline_report(etat)
  expect_equal(rep$status[rep$step_id == "indicateurs"], "ok")
  expect_true(is.na(rep$message[rep$step_id == "indicateurs"]))
})

test_that("une reponse hors du run est ignoree", {
  etat <- nemetonshiny:::pipeline_new_run("indicateurs")
  avant <- etat
  etat <- nemetonshiny:::pipeline_record(etat, "sante_fordead", "ok")
  expect_equal(etat$index, avant$index)
  expect_equal(nemetonshiny:::pipeline_current_step(etat), "indicateurs")
})

test_that("skipped se distingue de error dans le decompte", {
  # « 3 sautees faute de configuration » ne doit pas se lire « 3 en echec » :
  # c'est toute la difference entre un run a corriger et un run nominal sur un
  # projet qui n'a pas de zone monitoring.
  etat <- nemetonshiny:::pipeline_new_run(
    c("indicateurs", "sante_fast", "sante_fordead"))
  etat <- nemetonshiny:::pipeline_record(etat, "indicateurs", "ok")
  etat <- nemetonshiny:::pipeline_record(etat, "sante_fast", "skipped", "pas de zone")
  etat <- nemetonshiny:::pipeline_record(etat, "sante_fordead", "error", "boum")

  compte <- nemetonshiny:::pipeline_tally(etat)
  expect_equal(unname(compte[["ok"]]), 1L)
  expect_equal(unname(compte[["skipped"]]), 1L)
  expect_equal(unname(compte[["error"]]), 1L)
})

test_that("un statut inconnu est traite comme une erreur, jamais accepte tel quel", {
  etat <- nemetonshiny:::pipeline_new_run("indicateurs")
  etat <- nemetonshiny:::pipeline_record(etat, "indicateurs", "n_importe_quoi")
  expect_equal(nemetonshiny:::pipeline_report(etat)$status, "error")
})

test_that("l'annulation tranche tout ce qui n'a pas encore repondu", {
  etat <- nemetonshiny:::pipeline_new_run(
    c("indicateurs", "desserte", "ia_plan"))
  etat <- nemetonshiny:::pipeline_record(etat, "indicateurs", "ok")
  etat <- nemetonshiny:::pipeline_mark_running(etat)
  etat <- nemetonshiny:::pipeline_cancel(etat)

  expect_true(nemetonshiny:::pipeline_is_done(etat))
  rep <- nemetonshiny:::pipeline_report(etat)
  expect_equal(rep$status[rep$step_id == "indicateurs"], "ok")
  expect_equal(rep$status[rep$step_id == "desserte"], "cancelled")
  expect_equal(rep$status[rep$step_id == "ia_plan"], "cancelled")
})

test_that("le rapport porte une ligne par etape, dans l'ordre, avec sa duree", {
  etat <- nemetonshiny:::pipeline_new_run(c("indicateurs", "desserte"))
  etat <- nemetonshiny:::pipeline_mark_running(etat)
  etat <- nemetonshiny:::pipeline_record(etat, "indicateurs", "ok")

  rep <- nemetonshiny:::pipeline_report(etat)
  expect_equal(nrow(rep), 2L)
  expect_equal(rep$step_id, c("indicateurs", "desserte"))
  expect_equal(rep$label[1], "pipeline_step_indicateurs")
  expect_false(is.na(rep$seconds[1]))
  expect_equal(rep$status[2], "pending")
})

test_that("chaque etape du registre porte une cle i18n qui existe", {
  # Une etape sans traduction s'afficherait sous sa cle brute dans le panneau
  # de progression - le genre de defaut qu'on ne voit qu'en production.
  for (s in nemetonshiny:::PIPELINE_STEPS) {
    expect_true(s$label %in% names(nemetonshiny:::TRANSLATIONS),
                info = sprintf("cle i18n absente : %s", s$label))
  }
})

test_that("les ids du registre sont uniques", {
  ids <- nemetonshiny:::pipeline_all_step_ids()
  expect_equal(length(ids), length(unique(ids)))
})

test_that("les prealables reGeneration precedent le moteur dans le registre", {
  # Regression signalee 2026-08-28 : la chaine ne lancait que `engine_task`.
  # Or `eobs_task` DETERMINE les annees moyenne / canicule et les pousse dans
  # les champs que le moteur lit ensuite - lance seul, le moteur tournait sur
  # les valeurs par defaut codees en dur (2018 / 2022), sans que rien ne le
  # signale. L'ordre du registre est donc une contrainte de CORRECTION des
  # resultats, pas de confort de lecture.
  ids <- nemetonshiny:::pipeline_all_step_ids()
  rang <- function(x) which(ids == x)

  expect_true(rang("regen_annees") < rang("regeneration"))
  expect_true(rang("regen_gel") < rang("regeneration"))
  # Les deux fetch E-OBS sont bornes par les annees detectees.
  expect_true(rang("regen_annees") < rang("regen_eobs_rr"))
  expect_true(rang("regen_annees") < rang("regen_eobs_tg"))
})

test_that("l'ingest sante precede les moteurs qui lisent son cache", {
  # FORDEAD et RECONFORT recoivent tous deux `cache_dir = .resolve_s2_cache_dir()`,
  # que seul l'ingest de la surveillance rapide remplit.
  ids <- nemetonshiny:::pipeline_all_step_ids()
  rang <- function(x) which(ids == x)
  expect_true(rang("sante_fast") < rang("sante_fordead"))
  expect_true(rang("sante_fast") < rang("sante_reconfort"))
  # L'ICD lit lui aussi les scenes du cache Sentinel-2.
  expect_true(rang("sante_fast") < rang("sante_icd"))
})

test_that("les indicateurs precedent tout, et les IA ferment la marche", {
  # Les 31 indicateurs alimentent chaque vue ; la perspective IA les resume, et
  # le plan d'actions se construit sur les commentaires qu'elle vient d'ecrire
  # (`plan_llm_context()`).
  ids <- nemetonshiny:::pipeline_all_step_ids()
  expect_equal(ids[1], "indicateurs")
  expect_equal(utils::tail(ids, 2), c("ia_synthese", "ia_plan"))
})

test_that("chaque module cite par le registre repond bien a ses etapes", {
  # Filet contre l'oubli le plus couteux du dispositif : une etape declaree
  # dans le registre que PERSONNE n'ecoute bloque la chaine en silence. On
  # verifie que chaque id apparait dans un `pipeline_targets()` du module
  # annonce.
  fichiers <- c(home = "mod_home.R", accessibility = "mod_accessibility.R",
                desserte = "mod_desserte.R", regeneration = "mod_regeneration.R",
                monitoring = "mod_monitoring.R", synthesis = "mod_synthesis.R",
                action_plan = "mod_action_plan.R")
  for (etape in nemetonshiny:::PIPELINE_STEPS) {
    # « sante_evenements » est ecoutee par le sous-module des evenements.
    fichier <- if (etape$id == "sante_evenements") "mod_monitoring_events.R"
               else fichiers[[etape$module]]
    f <- chemin_source("R", fichier)
    skip_sans_sources(f)
    src <- paste(readLines(f, warn = FALSE), collapse = "\n")
    expect_true(
      grepl(sprintf('pipeline_targets(req, "%s")', etape$id), src, fixed = TRUE),
      info = sprintf("aucun ecouteur pour l'etape %s dans %s",
                     etape$id, fichiers[[etape$module]]))
  }
})

test_that("le typage de la desserte suit immediatement son moteur", {
  # `run_desserte_typage()` lit le cache que le moteur desserte vient de
  # remplir. Le placer ailleurs le ferait travailler sur le cache d'un run
  # precedent, ou sur rien.
  ids <- nemetonshiny:::pipeline_all_step_ids()
  expect_equal(ids[which(ids == "desserte") + 1L], "desserte_typage")
})

test_that("la correction LiDAR precede l'analyse d'accessibilite", {
  # L'analyse consomme le reseau corrige des qu'il existe sur disque. L'ordre
  # inverse produirait une analyse sur reseau brut, puis deux heures de
  # correction dont plus rien ne se servirait dans ce run.
  ids <- nemetonshiny:::pipeline_all_step_ids()
  expect_true(which(ids == "accessibilite_correction") < which(ids == "accessibilite"))
})

test_that("les controles desserte suivent leur moteur", {
  ids <- nemetonshiny:::pipeline_all_step_ids()
  rang <- function(x) which(ids == x)
  expect_true(rang("desserte") < rang("desserte_typage"))
  expect_true(rang("desserte") < rang("desserte_integrite"))
})

test_that("toute lecture d'une memoire de requete pipeline est isolee", {
  # Deux defauts distincts, un seul remede.
  #
  # 1. CONTEXTE. La reponse de l'etape « indicateurs » etait posee depuis
  #    `poll_fn`, un callback `later::later()` qui s'execute HORS contexte
  #    reactif. La lecture y levait « Operation not allowed without an active
  #    reactive context » ; l'erreur remontait, la reponse n'etait jamais posee,
  #    et la chaine restait sur « Indicateurs / En cours » indefiniment - alors
  #    meme que le calcul s'etait termine normalement (Couchey, 2026-08-29).
  #
  # 2. DEPENDANCE PARASITE. Ailleurs les lectures sont en contexte reactif,
  #    donc legales - mais elles abonnent l'observer de statut a la memoire de
  #    requete. Poser la requete le redeclenche alors, et s'il porte encore le
  #    statut « success » d'un run precedent, il repond AVANT que le moteur
  #    n'ait redemarre : l'etape serait rapportee reussie sans avoir tourne.
  #
  # Le test lit les SOURCES : ces defauts sont des contextes d'execution, que
  # ni un testServer ni un appel direct ne reproduisent.
  fichiers <- c("mod_home.R", "mod_accessibility.R", "mod_desserte.R",
                "mod_regeneration.R", "mod_monitoring.R", "mod_synthesis.R",
                "mod_action_plan.R")

  for (nom in fichiers) {
    f <- chemin_source("R", nom)
    skip_sans_sources(f)
    src <- readLines(f, warn = FALSE)
    lectures <- grep("pipeline_req\\(\\)|item\\$rv\\(\\)", src, value = TRUE)
    # Les declarations `xxx <- shiny::reactiveVal(NULL)` ne sont pas des lectures.
    lectures <- grep("reactiveVal", lectures, value = TRUE, invert = TRUE)
    nues <- grep("shiny::isolate\\(", lectures, value = TRUE, invert = TRUE)
    expect_length(nues, 0L)
  }
})

test_that("la creation des zones de suivi precede les moteurs sante", {
  # Premier run reel sur Couchey : les trois moteurs sante se sont sautes,
  # « Aucune zone de suivi enregistree ». Ils exigent tous un `zone_id` ; la
  # chaine cree donc les zones elle-meme, juste avant.
  ids <- nemetonshiny:::pipeline_all_step_ids()
  rang <- function(x) which(ids == x)
  expect_true(rang("sante_zone") < rang("sante_fast"))
  expect_true(rang("sante_zone") < rang("sante_fordead"))
  expect_true(rang("sante_zone") < rang("sante_reconfort"))
  expect_true(rang("sante_zone") < rang("sante_icd"))
})

test_that("les moteurs sante nomment la zone manquante, pas un prerequis vague", {
  # « Le lancement a ete refuse par l'onglet (prerequis manquant) » n'apprend
  # rien : l'utilisateur ne peut pas savoir quoi corriger. Chaque moteur sante
  # doit citer la cle qui nomme la vraie cause.
  f <- chemin_source("R", "mod_monitoring.R")
  skip_sans_sources(f)
  src <- paste(readLines(f, warn = FALSE), collapse = "\n")
  expect_equal(
    length(gregexpr("pipeline_skip_no_zone", src, fixed = TRUE)[[1]]), 4L)
})

test_that("la generation IA impose le remplissage des 12 familles", {
  # Le switch « toutes les familles » de l'onglet est DECOCHE par defaut. Sans
  # forcage, l'etape ne generait que la synthese, alors que son libelle annonce
  # « synthese + 12 familles ».
  f <- chemin_source("R", "mod_synthesis.R")
  skip_sans_sources(f)
  src <- paste(readLines(f, warn = FALSE), collapse = "\n")
  expect_true(grepl("remplir_familles = TRUE", src, fixed = TRUE))
})

test_that("une perspective non generee ne peut pas etre rapportee reussie", {
  # Faux positif constate sur Couchey : etape « Perspective IA » verte en 1 s,
  # pour ce qui demande 13 appels LLM. L'appel avait echoue, `tryCatch` avait
  # rendu NULL, et la fonction continuait jusqu'a `invisible(TRUE)`.
  f <- chemin_source("R", "mod_synthesis.R")
  skip_sans_sources(f)
  src <- paste(readLines(f, warn = FALSE), collapse = "\n")
  expect_true(grepl("if (is.null(synthesis_response)) {", src, fixed = TRUE))
})

test_that("les moteurs sante resolvent leur zone en base, pas dans le menu", {
  # Run Couchey 2026-08-29 : les quatre zones venaient d'etre creees EN BASE,
  # et les trois moteurs se sautaient quand meme sur « Aucune zone de suivi
  # enregistree ». La garde interrogeait `input$zone_id`, un selectInput
  # alimente par `updateSelectInput()` - pas encore remonte du client. C'est la
  # TROISIEME occurrence du meme piege dans cette chaine (annees E-OBS,
  # `use_corrected`, zone de suivi).
  f <- chemin_source("R", "mod_monitoring.R")
  skip_sans_sources(f)
  src <- paste(readLines(f, warn = FALSE), collapse = "\n")
  # Chacune des trois etapes sante resout la zone via la lecture en base.
  expect_equal(
    length(gregexpr("zid_pipeline <- suppressWarnings(as.integer(fordead_zone_id()))",
                    src, fixed = TRUE)[[1]]), 4L)
  # ... et la transmet au moteur, qui la prefere a son menu.
  expect_equal(
    length(gregexpr("zone_id = zid_pipeline", src, fixed = TRUE)[[1]]), 4L)
})

test_that("aucune raison de saut ne transite par un <<- depuis un bloc tryCatch", {
  # Le bloc d'un `tryCatch` s'evalue dans le frame APPELANT : un `<<-` y saute
  # par-dessus l'observer pour chercher la variable dans le namespace du
  # paquet. La raison restait NULL et le rapport affichait « prerequis
  # manquant » au lieu de la vraie cause - ce qui a masque un echec Mistral
  # pendant tout un run (Couchey, 2026-08-29). Un `<<-` dans un HANDLER
  # `error = function(e)` est licite : son enclos est bien le frame de la
  # fonction. Seuls les blocs sont vises ici.
  f <- chemin_source("R", "mod_synthesis.R")
  skip_sans_sources(f)
  src <- readLines(f, warn = FALSE)
  # `raison <<-` etait la formulation fautive ; elle ne doit plus exister.
  expect_length(grep("raison\\s*<<-", src), 0L)
})

test_that("pipeline_task_error extrait le message reel d'une tache en echec", {
  # `task$result()` RE-LEVE l'erreur du worker : c'est le seul endroit ou son
  # message existe encore. Sans cette extraction, le rapport n'affichait qu'un
  # « Erreur » nu - sur des moteurs qui tournent des heures (13 h 40 pour
  # l'ingest FAST, 4 h 10 pour FORDEAD sur Couchey), c'est la seule information
  # exploitable sans tout relancer.
  tache_ko <- list(result = function() stop("connexion refusee par le serveur S2"))
  expect_match(nemetonshiny:::pipeline_task_error(tache_ko),
               "connexion refusee", fixed = TRUE)
})

test_that("pipeline_task_error lit aussi un echec rendu PAR VALEUR", {
  # Plusieurs moteurs de l'app ne levent pas : ils rendent
  # `list(status = "error", reason = ..., detail = ...)`. Ne regarder que les
  # conditions raterait ces cas-la.
  avec_detail <- list(result = function() list(status = "error", detail = "raster illisible"))
  expect_equal(nemetonshiny:::pipeline_task_error(avec_detail), "raster illisible")

  avec_reason <- list(result = function() list(status = "error", reason = "desserte_engine_failed"))
  expect_equal(nemetonshiny:::pipeline_task_error(avec_reason), "desserte_engine_failed")
})

test_that("pipeline_task_error tronque les tracebacks et retombe sur le defaut", {
  # Un traceback Python (FORDEAD via reticulate) tiendrait sur des dizaines de
  # lignes et noierait le rapport.
  long <- paste(rep("ligne de traceback", 60), collapse = "\n")
  out <- nemetonshiny:::pipeline_task_error(list(result = function() stop(long)))
  expect_lte(nchar(out), 320L)
  expect_match(out, "\\[\\.\\.\\.\\]$")
  expect_false(grepl("\n", out, fixed = TRUE))

  # Rien d'extractible -> message de repli, jamais NULL ni NA.
  expect_equal(
    nemetonshiny:::pipeline_task_error(list(result = function() NULL), "Erreur"),
    "Erreur")
})

test_that("pipeline_task_error nomme l'APPEL fautif, pas seulement le message", {
  # Le run Couchey du 2026-08-31 a rendu « objet 'con' introuvable » sur deux
  # moteurs Sante. Le message seul n'a pas suffi : la recherche statique dans
  # les deux paquets n'a rien donne, faute de savoir DANS QUEL appel. Or
  # `conditionCall()` le nomme et traverse la frontiere `future`. Sans lui,
  # localiser coute un run de plusieurs heures de plus.
  tache <- list(result = function() {
    g <- function(zone) stop("objet 'con' introuvable")
    g(42)
  })
  out <- nemetonshiny:::pipeline_task_error(tache)
  expect_match(out, "objet 'con' introuvable", fixed = TRUE)
  expect_match(out, "g(42)", fixed = TRUE)
})

test_that("un message sans appel reste lisible", {
  # `stop()` appele au top-level d'un worker n'a pas de `call` : le message
  # doit sortir seul, sans « dans NULL » ni tiret orphelin.
  out <- nemetonshiny:::pipeline_task_error(
    list(result = function() stop(simpleError("cache S2 illisible"))))
  expect_equal(out, "cache S2 illisible")
})


# ---- Les rejets du curseur ne sont plus muets (2026-09-16) -----------
#
# Le protocole en tete de service_pipeline.R nomme le mode de defaillance :
# un module qui ne repond pas bloque la chaine « sans rien afficher a
# l'utilisateur ». Les trois rejets de `pipeline_record()` etaient dans ce
# cas. Constate sur Aumur le 2026-09-16 : chaine figee sur une etape alors
# que tout le travail avait abouti, et l'etat vivant en memoire, plus rien
# a lire apres coup.

test_that("pipeline_record avertit sur une reponse hors run", {
  st <- nemetonshiny:::pipeline_new_run(c("indicateurs", "desserte"))
  st <- nemetonshiny:::pipeline_mark_running(st)

  expect_warning(
    out <- nemetonshiny:::pipeline_record(st, "etape_inconnue", "ok"),
    "hors run"
  )
  # Etat inchange : ni resultat enregistre, ni curseur deplace.
  expect_identical(nemetonshiny:::pipeline_current_step(out), "indicateurs")
  expect_null(out$results[["etape_inconnue"]])
})


test_that("pipeline_record avertit sur une reponse hors de son tour", {
  st <- nemetonshiny:::pipeline_new_run(c("indicateurs", "desserte", "ia_plan"))
  st <- nemetonshiny:::pipeline_mark_running(st)

  expect_warning(
    out <- nemetonshiny:::pipeline_record(st, "ia_plan", "ok"),
    "hors de son tour"
  )
  # Le resultat EST enregistre - mais le curseur ne bouge pas. C'est tout le
  # piege : la chaine parait avancer alors qu'elle est bloquee.
  expect_identical(out$results[["ia_plan"]]$status, "ok")
  expect_identical(nemetonshiny:::pipeline_current_step(out), "indicateurs")
})


test_that("pipeline_record avertit sur une seconde reponse", {
  st <- nemetonshiny:::pipeline_new_run(c("indicateurs", "desserte"))
  st <- nemetonshiny:::pipeline_mark_running(st)
  st <- nemetonshiny:::pipeline_record(st, "indicateurs", "ok")

  expect_warning(
    out <- nemetonshiny:::pipeline_record(st, "indicateurs", "error"),
    "seconde reponse"
  )
  # La premiere decision tient : une reponse tardive ne rejoue pas.
  expect_identical(out$results[["indicateurs"]]$status, "ok")
})


test_that("une reponse NORMALE reste silencieuse et avance le curseur", {
  st <- nemetonshiny:::pipeline_new_run(c("indicateurs", "desserte"))
  st <- nemetonshiny:::pipeline_mark_running(st)

  # Le silence est la moitie du contrat : un avertissement sur le chemin
  # nominal noierait les trois autres.
  expect_no_warning(
    out <- nemetonshiny:::pipeline_record(st, "indicateurs", "ok")
  )
  expect_identical(nemetonshiny:::pipeline_current_step(out), "desserte")
})


# ---- Persistance de l'etat de run (2026-09-16) -----------------------

test_that("pipeline_state_path rend NULL sans projet exploitable", {
  expect_null(nemetonshiny:::pipeline_state_path(NULL))
  expect_null(nemetonshiny:::pipeline_state_path(list()))
  expect_null(nemetonshiny:::pipeline_state_path(list(path = "")))
})


test_that("pipeline_state_payload nomme l'etape courante et chaque statut", {
  st <- nemetonshiny:::pipeline_new_run(c("indicateurs", "desserte", "ia_plan"),
                                        profil = "generalist")
  st <- nemetonshiny:::pipeline_mark_running(st)
  st <- nemetonshiny:::pipeline_record(st, "indicateurs", "ok")
  st <- nemetonshiny:::pipeline_mark_running(st)

  p <- nemetonshiny:::pipeline_state_payload(st)

  # Ce que le diagnostic du 2026-09-16 n'a PAS pu lire : sur quoi la chaine
  # attend, et ou en est le curseur.
  expect_identical(p$current_step, "desserte")
  expect_identical(p$index, 2L)
  expect_identical(p$total, 3L)
  expect_false(p$done)
  expect_identical(p$profil, "generalist")

  statuts <- vapply(p$steps, function(s) s$status, character(1))
  expect_identical(statuts, c("ok", "running", "pending"))

  # Dates lisibles par un humain, pas des secondes depuis l'epoque.
  expect_match(p$steps[[1]]$ended, "^\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}:\\d{2}$")
  expect_null(p$steps[[3]]$started)
  expect_null(p$ended)          # run non termine
})


test_that("pipeline_state_payload marque un run termine", {
  st <- nemetonshiny:::pipeline_new_run(c("indicateurs"))
  st <- nemetonshiny:::pipeline_mark_running(st)
  st <- nemetonshiny:::pipeline_record(st, "indicateurs", "ok")

  p <- nemetonshiny:::pipeline_state_payload(st)
  expect_true(p$done)
  expect_null(p$current_step)
  expect_false(is.null(p$ended))
})


test_that("save puis read rendent le meme etat", {
  withr::with_tempdir({
    dir.create("data")
    proj <- list(path = getwd())

    st <- nemetonshiny:::pipeline_new_run(c("indicateurs", "desserte"))
    st <- nemetonshiny:::pipeline_mark_running(st)
    st <- nemetonshiny:::pipeline_record(st, "indicateurs", "error", "boum")

    expect_true(nemetonshiny:::pipeline_state_save(st, proj))
    expect_true(file.exists(file.path("data", "pipeline_state.json")))

    relu <- nemetonshiny:::pipeline_state_read(proj)
    expect_identical(relu$run_id, st$run_id)
    expect_identical(relu$current_step, "desserte")
    expect_identical(relu$steps[[1]]$status, "error")
    expect_identical(relu$steps[[1]]$message, "boum")
  })
})


test_that("l'ecriture est best-effort : un echec n'interrompt pas le run", {
  # Un run ne doit pas mourir parce que son journal n'a pas pu s'ecrire.
  st <- nemetonshiny:::pipeline_new_run(c("indicateurs"))

  # Projet sans chemin exploitable -> pas d'ecriture, pas d'erreur.
  expect_false(nemetonshiny:::pipeline_state_save(st, NULL))
  expect_false(nemetonshiny:::pipeline_state_save(st, list(path = "")))

  # Etat NULL -> rien a ecrire, pas d'erreur.
  withr::with_tempdir({
    dir.create("data")
    expect_false(nemetonshiny:::pipeline_state_save(NULL, list(path = getwd())))
  })
})


test_that("un journal corrompu rend NULL au lieu de lever", {
  withr::with_tempdir({
    dir.create("data")
    proj <- list(path = getwd())
    writeLines("{ ceci n'est pas du JSON", file.path("data", "pipeline_state.json"))

    # Un journal illisible ne doit pas devenir un second incident.
    expect_warning(relu <- nemetonshiny:::pipeline_state_read(proj), "illisible")
    expect_null(relu)
  })
})


test_that("un run bloque laisse sur disque de quoi le diagnostiquer", {
  # Le scenario d'Aumur : une etape repond hors de son tour, le curseur
  # reste en place, la chaine parait avancer. Le journal doit nommer
  # l'etape sur laquelle on attend.
  withr::with_tempdir({
    dir.create("data")
    proj <- list(path = getwd())

    st <- nemetonshiny:::pipeline_new_run(c("indicateurs", "desserte", "ia_plan"))
    st <- nemetonshiny:::pipeline_mark_running(st)
    suppressWarnings(
      st <- nemetonshiny:::pipeline_record(st, "ia_plan", "ok")   # hors tour
    )
    nemetonshiny:::pipeline_state_save(st, proj)

    relu <- nemetonshiny:::pipeline_state_read(proj)
    expect_identical(relu$current_step, "indicateurs")   # on attend ICI
    expect_false(relu$done)
    statuts <- vapply(relu$steps, function(s) s$status, character(1))
    expect_identical(statuts, c("running", "pending", "ok"))
  })
})


test_that("toute transition de mod_pipeline passe par le setter persistant", {
  # Quatre transitions ecrivaient `rv$state` en direct. Il a suffi qu'une
  # seule oublie la persistance pour que le journal mente ; le setter la rend
  # non-optionnelle, et ce test empeche de revenir en arriere.
  f <- testthat::test_path("..", "..", "R", "mod_pipeline.R")
  testthat::skip_if_not(file.exists(f), "sources R absentes (package installe)")
  src <- readLines(f, warn = FALSE)
  directes <- grep("rv\\$state <- ", src, value = TRUE)
  expect_length(directes, 1L)                       # celle du setter lui-meme
  expect_match(directes[1], "nouvel_etat", fixed = TRUE)
  expect_true(any(grepl("pipeline_state_save", src, fixed = TRUE)))
})


# ---- Mission 037 : la vraie erreur remonte dans le rapport -----------------

test_that("pipeline_error_message ajoute le detail, sans ANSI", {
  m <- nemetonshiny:::pipeline_error_message(
    "Echec.", "\033[31mcharacter string is not in a standard unambiguous format\033[39m")
  expect_identical(
    m, paste0("Echec. \u2014 character string is not in a standard unambiguous format"))
  expect_false(grepl("\033", m, fixed = TRUE))
})

test_that("pipeline_error_message tronque le detail a 300 caracteres", {
  m <- nemetonshiny:::pipeline_error_message("Echec.", strrep("x", 1000))
  expect_lte(nchar(m), nchar("Echec. \u2014 ") + 301L)
  expect_true(endsWith(m, "\u2026"))
})

test_that("pipeline_error_message sans detail rend la seule traduction", {
  expect_identical(nemetonshiny:::pipeline_error_message("Echec.", NULL), "Echec.")
  expect_identical(nemetonshiny:::pipeline_error_message("Echec.", ""), "Echec.")
  expect_identical(nemetonshiny:::pipeline_error_message("Echec.", character(0)), "Echec.")
  expect_identical(nemetonshiny:::pipeline_error_message("Echec.", NA_character_), "Echec.")
})

test_that("les cles desserte_failed n'accusent plus le reseau d'office", {
  for (k in c("desserte_desserte_failed", "accessibility_desserte_failed")) {
    for (l in c("fr", "en")) {
      expect_false(grepl("r\u00e9seau|network connection", nemetonshiny:::TRANSLATIONS[[k]][[l]]))
    }
  }
  expect_true(all(c("fr", "en") %in% names(nemetonshiny:::TRANSLATIONS$pipeline_skip_desserte_ko)))
})

test_that("pipeline_engine_outcome : succes = ok, sans message ni run a memoriser", {
  i18n <- nemetonshiny:::get_i18n("fr")
  o <- nemetonshiny:::pipeline_engine_outcome(
    list(status = "success"), i18n, "desserte_engine_failed",
    step_id = "desserte", run_id = "r1")
  expect_true(o$ok)
  expect_identical(o$status, "ok")
  expect_null(o$message)
  expect_null(o$ko_run)
})

test_that("pipeline_engine_outcome : echec = traduction + detail, run memorise pour desserte", {
  i18n <- nemetonshiny:::get_i18n("fr")
  res <- list(status = "error", reason = "desserte_desserte_failed",
              detail = "\033[31mcause precise\033[39m")
  o <- nemetonshiny:::pipeline_engine_outcome(
    res, i18n, "desserte_engine_failed", step_id = "desserte", run_id = "r1")
  expect_false(o$ok)
  expect_identical(o$status, "error")
  expect_identical(o$message, paste0(i18n$t("desserte_desserte_failed"),
                                     " \u2014 cause precise"))
  expect_identical(o$ko_run, "r1")
  # une autre etape (accessibilite) ne memorise aucun run
  o2 <- nemetonshiny:::pipeline_engine_outcome(
    res, i18n, "accessibility_engine_failed", step_id = "accessibilite", run_id = "r1")
  expect_null(o2$ko_run)
  expect_match(o2$message, "cause precise", fixed = TRUE)
})

test_that("pipeline_engine_outcome : resultat non liste ou sans motif = motif de repli", {
  i18n <- nemetonshiny:::get_i18n("fr")
  o <- nemetonshiny:::pipeline_engine_outcome(NULL, i18n, "desserte_engine_failed")
  expect_identical(o$status, "error")
  expect_identical(o$message, i18n$t("desserte_engine_failed"))
})

# --- mission 041 : une tache reussie qui rend `status = "error"` ------------

.fausse_tache <- function(st, res = NULL, leve = NULL) {
  list(status = function() st,
       result = function() if (!is.null(leve)) stop(leve) else res)
}

test_that("pipeline_task_outcome : succes sans alerte = ok sans message", {
  i18n <- nemetonshiny:::get_i18n("fr")
  o <- nemetonshiny:::pipeline_task_outcome(
    .fausse_tache("success", list(status = "success")), i18n, "acc_correct_failed")
  expect_identical(o$status, "ok")
  expect_null(o$message)
})

test_that("pipeline_task_outcome : succes avec alerte de tuiles = ok + alerte", {
  i18n <- nemetonshiny:::get_i18n("fr")
  al <- list(list(couche = "mnt", n_perdues = 2L, n_total = 10L))
  res <- list(status = "success", avertissements = al)
  ref <- nemetonshiny:::pipeline_alertes_message(al, i18n)
  skip_if(is.null(ref), "forme d'alerte inconnue")
  o <- nemetonshiny:::pipeline_task_outcome(
    .fausse_tache("success", res), i18n, "acc_correct_failed")
  expect_identical(o$status, "ok")
  expect_identical(o$message, ref)
})

test_that("pipeline_task_outcome : succes rendant status error = erreur + motif + detail", {
  i18n <- nemetonshiny:::get_i18n("fr")
  res <- list(status = "error", reason = "acc_correct_invariant_broken",
              detail = "5 troncons en entree, 3 en sortie")
  o <- nemetonshiny:::pipeline_task_outcome(
    .fausse_tache("success", res), i18n, "acc_correct_failed")
  expect_identical(o$status, "error")
  expect_match(o$message, i18n$t("acc_correct_invariant_broken"), fixed = TRUE)
  expect_match(o$message, "5 troncons en entree", fixed = TRUE)
  expect_false(grepl("acc_correct_invariant_broken", o$message, fixed = TRUE))
})

test_that("pipeline_task_outcome : tache en erreur = erreur avec le message du worker", {
  i18n <- nemetonshiny:::get_i18n("fr")
  o <- nemetonshiny:::pipeline_task_outcome(
    .fausse_tache("error", leve = "boom du worker"), i18n, "acc_correct_failed")
  expect_identical(o$status, "error")
  expect_match(o$message, "boom du worker", fixed = TRUE)
})

test_that("les motifs `reason` des services desserte/accessibilite ont une traduction", {
  dir_r <- testthat::test_path("..", "..", "R")
  fich <- file.path(dir_r, c("service_desserte.R", "service_accessibility.R"))
  skip_if(!all(file.exists(fich)), "sources R absentes (covr / paquet installe)")
  code <- unlist(lapply(fich, readLines, warn = FALSE))
  m <- regmatches(code, gregexpr("reason = \"([a-z0-9_]+)\"", code, perl = TRUE))
  cles <- unique(sub("\"$", "", sub("^reason = \"", "", unlist(m))))
  expect_true("acc_correct_invariant_broken" %in% cles)
  # Convention de mod_accessibility.R (~l.1835) : les motifs `acc_profil_*` se
  # lisent via la cle `profil_*` (prefixe `acc_` retire).
  tr <- names(nemetonshiny:::TRANSLATIONS)
  sans <- cles[!(cles %in% tr | sub("^acc_", "", cles) %in% tr)]
  expect_identical(sans, character(0))
  for (k in c("acc_correct_invariant_broken", "profil_failed")) {
    expect_true(all(c("fr", "en") %in% names(nemetonshiny:::TRANSLATIONS[[k]])))
    expect_lte(nchar(k), 30L)
  }
})

# ---- Mission 040 : le motif precis, pas le libelle generique ------------------

test_that("pipeline_reason_message : motif traduit, detail ajoute, repli sinon", {
  i18n <- nemetonshiny:::get_i18n("fr")
  expect_identical(
    nemetonshiny:::pipeline_reason_message(
      list(status = "error", reason = "desserte_typage_no_volume"), i18n,
      "desserte_typage_failed"),
    i18n$t("desserte_typage_no_volume"))
  expect_identical(
    nemetonshiny:::pipeline_reason_message(
      list(status = "error", reason = "desserte_typage_volume_failed", detail = "boum"),
      i18n, "desserte_typage_failed"),
    paste0(i18n$t("desserte_typage_volume_failed"), " \u2014 boum"))
  expect_identical(
    nemetonshiny:::pipeline_reason_message(list(status = "error"), i18n,
                                           "desserte_typage_failed"),
    i18n$t("desserte_typage_failed"))
  expect_identical(
    nemetonshiny:::pipeline_reason_message(NULL, i18n, "desserte_typage_failed"),
    i18n$t("desserte_typage_failed"))
})

test_that("chaque motif du typage a sa cle i18n FR et EN", {
  motifs <- c("desserte_typage_no_pkg", "desserte_typage_no_reseau",
              "desserte_typage_no_parcelles", "desserte_typage_bad_params",
              "desserte_typage_no_volume",
              "desserte_typage_volume_failed", "desserte_typage_failed",
              "desserte_typage_rien_a_typer", "desserte_integrite_failed",
              "acc_correct_failed")
  for (k in motifs) {
    t <- nemetonshiny:::TRANSLATIONS[[k]]
    expect_true(nzchar(t$fr %||% ""), info = paste(k, "fr"))
    expect_true(nzchar(t$en %||% ""), info = paste(k, "en"))
  }
})
