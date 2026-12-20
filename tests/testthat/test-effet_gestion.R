# Mission 067 : type de gestion declare par UGF + tableau "effet de la gestion"
# de la Synthese (nemeton::effet_gestion, simule : aucun calcul reel ici).

withr::local_options(nemetonshiny.effet_gestion_inline = TRUE,
                     .local_envir = testthat::teardown_env())

.eg_projet <- function() {
  p <- lapply(1:3, function(i) sf::st_polygon(list(matrix(c(
    i - 1, 0, i, 0, i, 1, i - 1, 1, i - 1, 0), ncol = 2, byrow = TRUE))))
  parcels <- sf::st_sf(
    id = c("p1", "p2", "p3"), geo_parcelle = c("R1", "R2", "R3"),
    contenance = c(10000, 10000, 10000),
    geometry = sf::st_sfc(p, crs = 4326))
  nemetonshiny:::ug_init_default(list(parcels = parcels, metadata = list(id = "t")))
}

# --- 1. Saisie : defaut, valeur valide, valeur hors liste -----------------------

test_that("le type de gestion vaut non_renseigne par defaut", {
  projet <- .eg_projet()
  expect_true(all(projet$ugs$type_gestion == "non_renseigne"))
  expect_true(all(nemetonshiny:::ug_list(projet)$type_gestion == "non_renseigne"))
})

test_that("ug_set_type_gestion enregistre une valeur de la liste", {
  projet <- .eg_projet()
  uid <- projet$ugs$ug_id[2]
  projet <- nemetonshiny:::ug_set_type_gestion(projet, uid, "taillis_sous_futaie")
  expect_equal(projet$ugs$type_gestion, c("non_renseigne", "taillis_sous_futaie", "non_renseigne"))
  for (t in nemetonshiny:::UG_TYPES_GESTION) {
    expect_no_error(nemetonshiny:::ug_set_type_gestion(projet, uid, t))
  }
})

test_that("une valeur hors liste est refusee, rien n'est ecrit", {
  projet <- .eg_projet()
  uid <- projet$ugs$ug_id[1]
  for (mauvais in c("futaie", "", NA_character_, "REGULIERE")) {
    expect_error(nemetonshiny:::ug_set_type_gestion(projet, uid, mauvais), "management type")
  }
  expect_error(nemetonshiny:::ug_set_type_gestion(projet, "inconnu", "taillis"), "Unknown UG")
  expect_true(all(projet$ugs$type_gestion == "non_renseigne"))
})

test_that("le type est enregistre avec le projet et relu ; un projet sans type garde son fichier", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    testthat::local_mocked_bindings(
      get_app_options = function() list(project_dir = getwd()),
      .package = "nemetonshiny")
    pid <- suppressMessages(nemetonshiny:::create_project(name = "EG", parcels = NULL)$id)
    projet <- .eg_projet()
    f <- file.path(nemetonshiny:::get_project_path(pid), "data", "ugs.json")

    suppressMessages(nemetonshiny:::save_ug_data(pid, projet))
    expect_false(any(grepl("type_gestion", readLines(f))))
    expect_true(all(nemetonshiny:::load_ug_data(pid)$ugs$type_gestion == "non_renseigne"))

    projet <- nemetonshiny:::ug_set_type_gestion(projet, projet$ugs$ug_id[1], "irreguliere")
    projet <- nemetonshiny:::ug_set_type_gestion(projet, projet$ugs$ug_id[3], "libre_evolution")
    suppressMessages(nemetonshiny:::save_ug_data(pid, projet))
    lu <- nemetonshiny:::load_ug_data(pid)$ugs
    lu <- lu[match(projet$ugs$ug_id, lu$ug_id), ]
    expect_identical(lu$type_gestion, c("irreguliere", "non_renseigne", "libre_evolution"))

    # Fichier edite a la main avec une valeur inconnue : retombe sur le defaut.
    txt <- sub("libre_evolution", "n_importe_quoi", paste(readLines(f), collapse = "\n"))
    writeLines(txt, f)
    lu <- nemetonshiny:::load_ug_data(pid)$ugs
    lu <- lu[match(projet$ugs$ug_id, lu$ug_id), ]
    expect_identical(lu$type_gestion, c("irreguliere", "non_renseigne", "non_renseigne"))
  })
})

test_that("fusion et scission : le type est garde seulement quand il est sans ambiguite", {
  projet <- .eg_projet()
  ids <- projet$ugs$ug_id
  p <- nemetonshiny:::ug_set_type_gestion(projet, ids[1], "taillis")
  p <- nemetonshiny:::ug_set_type_gestion(p, ids[2], "taillis")
  m <- nemetonshiny:::ug_merge(p, ids[1:2], "fusion")
  expect_equal(m$ugs$type_gestion[m$ugs$label == "fusion"], "taillis")

  p2 <- nemetonshiny:::ug_set_type_gestion(projet, ids[1], "taillis")
  p2 <- nemetonshiny:::ug_set_type_gestion(p2, ids[2], "reguliere")
  m2 <- nemetonshiny:::ug_merge(p2, ids[1:2], "melange")
  expect_equal(m2$ugs$type_gestion[m2$ugs$label == "melange"], "non_renseigne")

  s <- nemetonshiny:::ug_split(m, m$ugs$ug_id[m$ugs$label == "fusion"])
  expect_equal(sum(s$ugs$type_gestion == "taillis"), 2L)
})

# --- 2. Service : types renseignes, unites, appel du coeur -----------------------

.eg_ugs <- function(types) {
  data.frame(ug_id = paste0("u", seq_along(types)), label = "x", groupe = NA_character_,
             type_gestion = types, stringsAsFactors = FALSE)
}

test_that("non_renseigne ne compte pas comme un type ; il en faut deux", {
  f <- nemetonshiny:::effet_gestion_calculable
  expect_false(f(.eg_ugs(c("non_renseigne", "non_renseigne"))))
  expect_false(f(.eg_ugs(c("reguliere", "reguliere", "non_renseigne"))))
  expect_true(f(.eg_ugs(c("reguliere", "taillis", "non_renseigne"))))
  expect_false(f(NULL))
  expect_equal(nemetonshiny:::effet_gestion_types_renseignes(.eg_ugs(c("taillis", "taillis", "reguliere"))),
               c(reguliere = 1L, taillis = 2L))
})

.eg_fam <- function(n = 6) {
  data.frame(ug_id = paste0("u", seq_len(n)),
             famille_biodiversite = seq_len(n) * 10,
             famille_production = seq_len(n) * 5,
             indicateur_p2_station = seq_len(n) / 2,
             .p2_ser = "A11", stringsAsFactors = FALSE)
}

test_that("effet_gestion_unites : type NA si non renseigne, covariables du projet", {
  ugs <- .eg_ugs(c("reguliere", "taillis", "non_renseigne", "reguliere", "taillis", "reguliere"))
  u <- nemetonshiny:::effet_gestion_unites(.eg_fam(), ugs)
  expect_equal(u$type_gestion, c("reguliere", "taillis", NA, "reguliere", "taillis", "reguliere"))
  expect_true(all(c("P2", "ser", "famille_biodiversite", "famille_production") %in% names(u)))
  expect_false("altitude" %in% names(u))   # absente du projet : jamais inventee
  expect_null(nemetonshiny:::effet_gestion_unites(NULL, ugs))
})

.eg_resume <- function() {
  data.frame(
    traitement = c("taillis", "taillis", "irreguliere", "libre_evolution", "libre_evolution"),
    reference = "reguliere",
    resultat = c("famille_biodiversite", "famille_production", "famille_biodiversite",
                 "famille_biodiversite", "famille_production"),
    n_traite = c(12L, 12L, 14L, 3L, 3L), n_reference = c(30L, 30L, 30L, 30L, 30L),
    part_support = c(0.9, 0.9, 0.5, NA, NA),
    effet_moyen = c(5.94, -2.5, NA, NA, NA),
    ic_bas = c(2.1, -6.04, NA, NA, NA), ic_haut = c(9.8, 1.2, NA, NA, NA),
    statut = c("calcule", "calcule", "recouvrement_insuffisant", "trop_peu_unites", "trop_peu_unites"),
    stringsAsFactors = FALSE)
}

test_that("le coeur recoit la bonne colonne de traitement et la reference", {
  recu <- NULL
  fn <- function(units, traitement, reference, ...) {
    recu <<- list(units = units, traitement = traitement, reference = reference)
    structure(list(resume = .eg_resume(), reference = "reguliere", apprenant = "ranger",
                   covariables = c("P2", "ser")), class = "effet_gestion")
  }
  ugs <- .eg_ugs(c("reguliere", "taillis", "non_renseigne", "reguliere", "taillis", "reguliere"))
  u <- nemetonshiny:::effet_gestion_unites(.eg_fam(), ugs)
  r <- nemetonshiny:::effet_gestion_calculer(u, reference = "reguliere", fn = fn)
  expect_identical(recu$traitement, "type_gestion")
  expect_identical(recu$reference, "reguliere")
  expect_true("type_gestion" %in% names(recu$units))
  expect_null(r$erreur)
  expect_equal(nrow(r$resume), 5L)
})

test_that("si le coeur echoue : une erreur rendue, pas de plantage", {
  fn <- function(...) stop("boom")
  u <- data.frame(type_gestion = c("a", "b"), famille_x = 1:2)
  u$P2 <- 1:2
  r <- nemetonshiny:::effet_gestion_calculer(u, fn = fn)
  expect_identical(r$erreur, "calcul_impossible")
  expect_null(r$resume)
})

# --- 2b. Mission 287 : covariables sans variation, station homogene, erreurs ------

.eg_u <- function(...) {
  u <- data.frame(ug_id = paste0("u", 1:6),
                  type_gestion = c("reguliere", "taillis", "reguliere", "taillis", "reguliere", NA),
                  famille_x = 1:6 * 1.0, stringsAsFactors = FALSE)
  extra <- list(...)
  for (n in names(extra)) u[[n]] <- extra[[n]]
  u
}
.eg_fn_ok <- function(recu) {
  function(units, traitement, reference, covariables, ...) {
    recu$cov <- covariables
    structure(list(resume = .eg_resume(), reference = "reguliere", apprenant = "lm",
                   covariables = covariables), class = "effet_gestion")
  }
}

test_that("une covariable constante est ecartee, une qui varie est gardee", {
  u <- .eg_u(P2 = 4.32, ser = "C20", altitude = c(300, 400, 350, 500, 420, 100))
  tri <- nemetonshiny:::.eg_covariables_retenues(u)
  expect_identical(tri$retenues, "altitude")
  expect_setequal(tri$ecartees$nom, c("P2", "ser"))
  expect_true(all(tri$ecartees$raison == "constante"))
  # presque tout NA : ecartee ; la valeur de l'UGF sans type ne compte pas
  u2 <- .eg_u(pente = c(NA, NA, NA, 5, 8, 99), altitude = c(1, 2, 3, 4, 5, NA))
  tri2 <- nemetonshiny:::.eg_covariables_retenues(u2)
  expect_identical(tri2$retenues, "altitude")
  expect_identical(tri2$ecartees$raison, "peu_renseignee")
})

test_that("P2 issu de la SER (ifn_prod_*) est ecarte, meme s'il varie", {
  u <- .eg_u(P2 = c(1, 2, 3, 4, 5, 6), p2_provenance = "ifn_prod_ser",
             ser = c("A", "B", "A", "B", "A", "B"))
  tri <- nemetonshiny:::.eg_covariables_retenues(u)
  expect_identical(tri$retenues, "ser")
  expect_identical(tri$ecartees$raison, "redondante_ser")
  u$p2_provenance <- "station"
  expect_setequal(nemetonshiny:::.eg_covariables_retenues(u)$retenues, c("P2", "ser"))
})

test_that("avec deux SER, ser est gardee et passee au coeur", {
  recu <- new.env()
  u <- .eg_u(ser = c("A", "B", "A", "B", "A", "B"), P2 = 4.32)
  r <- nemetonshiny:::effet_gestion_calculer(u, fn = .eg_fn_ok(recu))
  expect_null(r$erreur)
  expect_identical(recu$cov, "ser")
  expect_identical(r$ecartees$nom, "P2")
})

test_that("aucune covariable ne varie : le coeur est appele sans covariable (comparaison non ajustee)", {
  recu <- new.env()
  fn <- function(units, traitement, reference, covariables, ...) {
    recu$cov <- covariables
    r <- .eg_resume(); r$ajustement <- "aucun"; r$part_support <- NA_real_
    structure(list(resume = r, reference = "reguliere", apprenant = "welch",
                   covariables = covariables), class = "effet_gestion")
  }
  u <- .eg_u(P2 = 4.32, ser = "C20")
  r <- nemetonshiny:::effet_gestion_calculer(u, fn = fn)
  expect_identical(recu$cov, character(0))
  expect_null(r$erreur)
  expect_identical(r$ajustement, "aucun")
  expect_setequal(r$ecartees$nom, c("P2", "ser"))
  for (lang in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lang)
    txt <- nemetonshiny:::.eg_non_ajuste_texte(i18n, nemetonshiny:::.eg_ecartees_texte(r$ecartees, i18n))
    expect_false(grepl("%s", txt, fixed = TRUE))
    expect_true(grepl(if (lang == "fr") "Comparaison non ajust" else "Unadjusted comparison", txt))
    expect_true(grepl(i18n$t("eg_cov_P2"), txt, fixed = TRUE))
    tab <- nemetonshiny:::effet_gestion_tableau(r$resume, i18n, r$ajustement)
    expect_true(grepl("Welch", names(tab)[4]))
    expect_false("part_support" %in% names(tab))
    tab2 <- nemetonshiny:::effet_gestion_tableau(r$resume, i18n, "aipw")
    expect_false(grepl("Welch", names(tab2)[4]))
  }
})

test_that("une comparaison ajustee ne porte pas le bandeau non ajuste", {
  r <- nemetonshiny:::effet_gestion_calculer(
    .eg_u(altitude = c(300, 400, 350, 500, 420, 100)), fn = .eg_fn_ok(new.env()))
  expect_identical(r$ajustement, "aipw")
})

test_that("une erreur du coeur est traduite en code, jamais en texte brut", {
  u <- .eg_u(altitude = c(1, 2, 3, 4, 5, 6))
  brut <- "contrasts can be applied only to factors with 2 or more levels"
  r <- nemetonshiny:::effet_gestion_calculer(u, fn = function(...) stop(brut))
  expect_identical(r$erreur, "station_homogene")
  r <- nemetonshiny:::effet_gestion_calculer(u, fn = function(...) stop("boom secret"))
  expect_identical(r$erreur, "calcul_impossible")
  for (lang in c("fr", "en")) {
    txt <- nemetonshiny:::.eg_erreur_lisible(r$erreur, nemetonshiny:::get_i18n(lang))
    expect_true(grepl("calcul_impossible", txt, fixed = TRUE))
    expect_false(grepl("boom|contrasts", txt))
  }
})

test_that("chaque code d'erreur rendu en fr et en est sans %s ni %d, avec libelles lisibles", {
  ec <- data.frame(nom = c("P2", "ser"), raison = c("constante", "constante"))
  for (lang in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lang)
    for (code in c("un_seul_type", "station_homogene", "calcul_impossible",
                   "sans_unites", "inconnu")) {
      txt <- nemetonshiny:::.eg_erreur_lisible(code, i18n, ec)
      expect_false(grepl("%[sd]", txt), info = paste(lang, code))
    }
    txt <- nemetonshiny:::.eg_erreur_lisible("station_homogene", i18n, ec)
    expect_true(grepl(i18n$t("eg_cov_P2"), txt, fixed = TRUE))
    expect_true(grepl(i18n$t("eg_cov_ser"), txt, fixed = TRUE))
  }
})

test_that("le texte d'intro nomme le vrai chemin Selection > Tableau UGF", {
  for (lang in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lang)
    ui <- testthat::with_mocked_bindings(
      get_app_options = function() list(language = lang),
      as.character(nemetonshiny:::app_ui(NULL)), .package = "nemetonshiny")
    for (cle in c("eg_intro", "eg_need_types")) {
      txt <- nemetonshiny:::.eg_chemin_texte(i18n, cle)
      expect_false(grepl("%s", txt, fixed = TRUE))
      for (k in c("tab_selection", "tab_tableau_ug", "ug_gestion")) {
        expect_true(grepl(i18n$t(k), txt, fixed = TRUE))
      }
    }
    for (k in c("tab_selection", "tab_tableau_ug")) {
      expect_true(grepl(paste0("</svg>\\s*", i18n$t(k), "\\s*</a>"), ui))
    }
  }
})

# --- 3. Tableau : IC avant le chiffre, statut seul, mention ----------------------

test_that("le tableau met l'intervalle avant l'effet, avec n traite / n reference", {
  for (lang in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lang)
    tab <- nemetonshiny:::effet_gestion_tableau(.eg_resume(), i18n)
    noms <- names(tab)
    expect_lt(match(i18n$t("eg_col_ic"), noms), match(i18n$t("eg_col_effet"), noms))
    l1 <- tab[tab[[i18n$t("eg_col_famille")]] == "Biodiversité" |
              tab[[i18n$t("eg_col_famille")]] == "Biodiversity", ][1, ]
    expect_match(l1[[i18n$t("eg_col_ic")]], if (lang == "fr") "^2,1 – 9,8$" else "^2\\.1 – 9\\.8$")
    expect_match(l1[[i18n$t("eg_col_effet")]], if (lang == "fr") "^5,9$" else "^5\\.9$")
    expect_equal(l1[[i18n$t("eg_col_n")]], "12 / 30")
  }
})

test_that("statut different de calcule : le statut traduit et rien d'autre", {
  for (lang in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lang)
    tab <- nemetonshiny:::effet_gestion_tableau(.eg_resume(), i18n)
    ge <- tab[[i18n$t("eg_col_gestion")]]
    rec <- tab[ge == nemetonshiny:::effet_gestion_libelle_type("irreguliere", i18n), ]
    tro <- tab[ge == nemetonshiny:::effet_gestion_libelle_type("libre_evolution", i18n), ]
    expect_equal(nrow(rec), 1L)
    expect_equal(nrow(tro), 1L)   # un contraste refuse tient en une ligne
    expect_equal(rec[[i18n$t("eg_col_ic")]], i18n$t("eg_st_recouvrement"))
    expect_equal(tro[[i18n$t("eg_col_ic")]], i18n$t("eg_st_trop_peu"))
    for (l in list(rec, tro)) {
      expect_equal(l[[i18n$t("eg_col_effet")]], "")
      expect_equal(l[[i18n$t("eg_col_n")]], "")
    }
    # jamais le code brut
    expect_false(any(grepl("recouvrement_insuffisant|trop_peu_unites", unlist(tab))))
  }
})

test_that("cles i18n : FR et EN presentes, 30 caracteres au plus, mention de non-causalite", {
  cles <- grep("^(eg_|ug_gestion)", names(nemetonshiny:::TRANSLATIONS), value = TRUE)
  expect_gt(length(cles), 25L)
  expect_true(all(nchar(cles) <= 30L))
  for (k in cles) {
    expect_true(nzchar(nemetonshiny:::get_i18n("fr")$t(k)), info = k)
    expect_true(nzchar(nemetonshiny:::get_i18n("en")$t(k)), info = k)
  }
  expect_match(nemetonshiny:::get_i18n("fr")$t("eg_mention"), "pas une preuve causale")
  expect_match(nemetonshiny:::get_i18n("en")$t("eg_mention"), "not causal proof")
})

# --- 4. Module : bouton, ExtendedTask, notification ------------------------------

.eg_state <- function(types, lang = "fr") {
  projet <- list(id = "p", ugs = .eg_ugs(types))
  shiny::reactiveValues(language = lang, project_id = "p", current_project = projet)
}

.eg_attendre <- function(session, n = 30L) {
  for (i in seq_len(n)) { later::run_now(0.05); session$flushReact() }
}

test_that("moins de deux types : pas de tableau, message de saisie, aucun appel au coeur", {
  appele <- FALSE
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    project_family_scores = function(p) .eg_fam(),
    .package = "nemetonshiny")
  testthat::local_mocked_bindings(
    effet_gestion = function(...) { appele <<- TRUE; stop("ne doit pas etre appele") },
    .package = "nemeton")
  notes <- character(0)
  testthat::local_mocked_bindings(
    showNotification = function(ui, ...) { notes <<- c(notes, as.character(ui)); invisible("id") },
    removeNotification = function(...) invisible(NULL),
    .package = "shiny")
  st <- .eg_state(c("reguliere", "reguliere", "non_renseigne", "non_renseigne", "reguliere", "reguliere"))
  shiny::testServer(nemetonshiny:::mod_effet_gestion_server, args = list(app_state = st), {
    session$setInputs(run = 1L)
    .eg_attendre(session, 5L)
    expect_false(appele)
    attendu <- nemetonshiny:::.eg_chemin_texte(nemetonshiny:::get_i18n("fr"), "eg_need_types")
    expect_true(any(grepl(attendu, notes, fixed = TRUE)))
    expect_match(output$intro$html, attendu, fixed = TRUE)
    expect_null(output$tableau)
    expect_equal(session$returned$status(), "initial")
  })
})

test_that("deux types : calcul par ExtendedTask, notification, tableau avec la mention", {
  recu <- NULL
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    project_family_scores = function(p) .eg_fam(),
    .package = "nemetonshiny")
  testthat::local_mocked_bindings(
    effet_gestion = function(units, traitement, reference, ...) {
      recu <<- list(units = units, traitement = traitement, reference = reference)
      structure(list(resume = .eg_resume(), reference = "reguliere", apprenant = "ranger",
                     covariables = c("P2", "ser")), class = "effet_gestion")
    },
    .package = "nemeton")
  notes <- list()
  testthat::local_mocked_bindings(
    showNotification = function(ui, id = NULL, ...) {
      notes[[length(notes) + 1L]] <<- list(txt = as.character(ui), id = id); invisible("id")
    },
    removeNotification = function(id, ...) { notes[[length(notes) + 1L]] <<- list(txt = "REMOVED", id = id); invisible(NULL) },
    .package = "shiny")
  i18n <- nemetonshiny:::get_i18n("fr")
  st <- .eg_state(c("reguliere", "taillis", "non_renseigne", "reguliere", "taillis", "reguliere"))
  shiny::testServer(nemetonshiny:::mod_effet_gestion_server, args = list(app_state = st), {
    session$setInputs(run = 1L)
    session$flushReact()
    # retour immediat : la tache tourne (le bouton lie est grise), notification posee
    expect_equal(session$returned$status(), "running")
    expect_true(any(vapply(notes, function(n) identical(n$txt, i18n$t("eg_running")), logical(1))))
    .eg_attendre(session)
    expect_equal(session$returned$status(), "success")
    expect_identical(recu$traitement, "type_gestion")
    expect_true(any(vapply(notes, function(n) identical(n$txt, "REMOVED"), logical(1))))
    expect_true(any(vapply(notes, function(n) identical(n$txt, i18n$t("eg_done")), logical(1))))
    html <- output$tableau
    expect_match(html, "2,1 – 9,8", fixed = TRUE)
    expect_match(output$mention$html, "pas une preuve causale", fixed = TRUE)
    expect_match(output$etat$html, i18n$t("eg_ref_fmt") |> sub(pattern = "%s", replacement = "", fixed = TRUE) |> trimws(), fixed = TRUE)
  })
})

test_that("si les types changent apres le calcul, le tableau disparait", {
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    project_family_scores = function(p) .eg_fam(),
    .package = "nemetonshiny")
  testthat::local_mocked_bindings(
    effet_gestion = function(...) structure(list(resume = .eg_resume(), reference = "reguliere"),
                                            class = "effet_gestion"),
    .package = "nemeton")
  testthat::local_mocked_bindings(
    showNotification = function(...) invisible("id"), removeNotification = function(...) invisible(NULL),
    .package = "shiny")
  st <- .eg_state(c("reguliere", "taillis", "non_renseigne", "reguliere", "taillis", "reguliere"))
  shiny::testServer(nemetonshiny:::mod_effet_gestion_server, args = list(app_state = st), {
    session$setInputs(run = 1L)
    .eg_attendre(session)
    expect_match(output$tableau, "2,1", fixed = TRUE)
    p <- app_state$current_project
    p$ugs$type_gestion <- "reguliere"
    app_state$current_project <- p
    session$flushReact()
    expect_null(output$tableau)
  })
})

test_that("l'UI de la synthese porte le bouton de calcul (tache lie) et le selecteur de type l'UGF", {
  skip_if_not_installed("bslib")
  h <- testthat::with_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    as.character(nemetonshiny:::mod_synthesis_ui("syn")),
    .package = "nemetonshiny")
  expect_match(h, "syn-effet_gestion-run", fixed = TRUE)
  expect_match(h, "bslib-task-button", fixed = TRUE)
  ug <- testthat::with_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    as.character(nemetonshiny:::mod_ug_table_actions_bar("ug")),
    .package = "nemetonshiny")
  expect_match(ug, "ug-sel_type_gestion", fixed = TRUE)
  expect_match(ug, "taillis_sous_futaie", fixed = TRUE)
})

# --- Mission 068 : reference, UGF exclues, bouton a bordure ----------------------

.eg_mocks <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    project_family_scores = function(p) .eg_fam(),
    .package = "nemetonshiny", .env = env)
  testthat::local_mocked_bindings(
    showNotification = function(...) invisible("id"), removeNotification = function(...) invisible(NULL),
    .package = "shiny", .env = env)
}

test_that("reference par defaut : le type le plus frequent, hors non_renseigne", {
  f <- nemetonshiny:::effet_gestion_reference_defaut
  expect_equal(f(.eg_ugs(c("taillis", "taillis", "reguliere", "non_renseigne", "non_renseigne", "non_renseigne"))),
               "taillis")
  expect_equal(f(.eg_ugs(c("reguliere", "taillis", "non_renseigne"))), "reguliere")  # egalite : ordre alphabetique, comme le coeur
  expect_equal(f(.eg_ugs(c("reguliere", "irreguliere", "non_renseigne"))), "irreguliere")  # reguliere = irreguliere
  expect_equal(f(.eg_ugs(c("reguliere", "irreguliere", "taillis", "taillis"))), "taillis")
  expect_true(is.na(f(.eg_ugs(c("non_renseigne", "non_renseigne")))))
  expect_equal(nemetonshiny:::effet_gestion_ugf_exclues(.eg_ugs(c("taillis", "non_renseigne", "non_renseigne"))), 2L)
  expect_equal(nemetonshiny:::effet_gestion_ugf_exclues(NULL), 0L)
})

test_that("le coeur recoit la reference choisie ; defaut = le plus frequent ; changer efface le tableau", {
  recu <- list()
  .eg_mocks()
  testthat::local_mocked_bindings(
    effet_gestion = function(units, traitement, reference, ...) {
      recu[[length(recu) + 1L]] <<- reference
      structure(list(resume = .eg_resume(), reference = reference, apprenant = "ranger",
                     covariables = c("P2", "ser")), class = "effet_gestion")
    },
    .package = "nemeton")
  # taillis x3, reguliere x2, irreguliere x1
  st <- .eg_state(c("taillis", "taillis", "taillis", "reguliere", "reguliere", "irreguliere"))
  shiny::testServer(nemetonshiny:::mod_effet_gestion_server, args = list(app_state = st), {
    # le selecteur propose les types renseignes, avec le plus frequent choisi
    sel <- output$reference$html
    expect_match(sel, "syn-test|reference", fixed = FALSE)
    expect_match(sel, "value=\"taillis\" selected", fixed = TRUE)
    expect_false(grepl("non_renseigne", sel, fixed = TRUE))
    session$setInputs(run = 1L)
    .eg_attendre(session)
    expect_identical(recu[[1]], "taillis")                       # defaut
    expect_match(output$tableau, "2,1", fixed = TRUE)
    # un autre choix : le tableau s'efface, le calcul suivant recoit ce choix
    session$setInputs(reference = "reguliere")
    session$flushReact()
    expect_null(output$tableau)
    session$setInputs(run = 2L)
    .eg_attendre(session)
    expect_identical(recu[[2]], "reguliere")
    expect_match(output$tableau, "2,1", fixed = TRUE)
    # revenir sur une autre reference l'efface a nouveau
    session$setInputs(reference = "irreguliere")
    session$flushReact()
    expect_null(output$tableau)
  })
})

test_that("UGF sans type declare : « n UGF ... exclues » si n > 0, rien si 0", {
  .eg_mocks()
  i18n <- nemetonshiny:::get_i18n("fr")
  st3 <- .eg_state(c("reguliere", "taillis", "non_renseigne", "non_renseigne", "non_renseigne", "reguliere"))
  shiny::testServer(nemetonshiny:::mod_effet_gestion_server, args = list(app_state = st3), {
    expect_match(output$exclues$html, sprintf(i18n$t("eg_exclues_fmt"), 3L), fixed = TRUE)
    expect_match(output$exclues$html, "3 UGF sans type", fixed = TRUE)
  })
  st1 <- .eg_state(c("reguliere", "taillis", "non_renseigne", "reguliere", "taillis", "reguliere"))
  shiny::testServer(nemetonshiny:::mod_effet_gestion_server, args = list(app_state = st1), {
    expect_match(output$exclues$html, "1 UGF sans type", fixed = TRUE)
  })
  st0 <- .eg_state(c("reguliere", "taillis", "reguliere", "reguliere", "taillis", "reguliere"))
  shiny::testServer(nemetonshiny:::mod_effet_gestion_server, args = list(app_state = st0), {
    expect_null(output$exclues)
  })
  expect_match(nemetonshiny:::get_i18n("en")$t("eg_exclues_fmt"), "excluded", fixed = TRUE)
})

test_that("le bouton « Calculer l'effet » est a bordure (outline-primary), lie a la tache", {
  h <- testthat::with_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    as.character(nemetonshiny:::mod_effet_gestion_ui("eg")),
    .package = "nemetonshiny")
  expect_match(h, "bslib-task-button", fixed = TRUE)
  expect_match(h, "btn-outline-primary", fixed = TRUE)
  tag <- regmatches(h, regexpr("<button[^>]*eg-run[^>]*>", h))
  expect_length(tag, 1L)
  expect_match(tag, "btn-outline-primary", fixed = TRUE)
  expect_false(grepl("btn-primary", tag, fixed = TRUE))
})

# --- Mission 305 : le « i » de l'en-tete -------------------------------------------

test_that("l'en-tete de la carte porte un popover explicatif, FR et EN, sans code brut", {
  skip_if_not_installed("bslib")
  for (lg in c("fr", "en")) {
    h <- testthat::with_mocked_bindings(
      get_app_options = function() list(language = lg),
      as.character(nemetonshiny:::mod_effet_gestion_ui("eg")),
      .package = "nemetonshiny")
    i18n <- nemetonshiny:::get_i18n(lg)
    entete <- sub("(?s).*?(<div class=\"card-header.*?</div>\\s*<div class=\"card-body).*", "\\1", h, perl = TRUE)
    expect_match(entete, "fa-circle-info", fixed = TRUE, info = lg)
    expect_match(entete, "bslib-popover", fixed = TRUE, info = lg)
    expect_match(entete, i18n$t("eg_title"), fixed = TRUE, info = lg)
    txt <- c(i18n$t("eg_aide"), i18n$t("eg_aide_titre"))
    expect_false(any(grepl("%s|%d|eg_aide", txt)), info = lg)
  }
  fr <- nemetonshiny:::get_i18n("fr")$t("eg_aide")
  expect_match(fr, "au moins 10 UGF", fixed = TRUE)
  expect_match(fr, "90 %", fixed = TRUE)
  expect_match(fr, "pas une preuve", fixed = TRUE)
  expect_match(nemetonshiny:::get_i18n("en")$t("eg_aide"), "At least 10 units", fixed = TRUE)
})

test_that("le seuil de 10 UGF du texte d'aide est celui du coeur", {
  seuil <- formals(nemeton::effet_gestion)$min_par_traitement
  expect_identical(as.integer(seuil), 10L)
})

# --- 303b : sans donnee de station, sans_variation, liste unique ------------------

test_that("sans aucune donnee de station : le coeur est appele sans covariable, bandeau prudent", {
  recu <- new.env()
  fn <- function(units, traitement, reference, covariables, ...) {
    recu$cov <- covariables
    r <- .eg_resume(); r$ajustement <- "aucun"
    structure(list(resume = r, reference = "reguliere", apprenant = "welch",
                   covariables = covariables), class = "effet_gestion")
  }
  r <- nemetonshiny:::effet_gestion_calculer(.eg_u(), fn = fn)
  expect_identical(recu$cov, character(0))
  expect_null(r$erreur)
  expect_identical(r$ajustement, "aucun")
  expect_true(r$sans_station)
  expect_equal(nrow(r$ecartees), 0L)
  for (lang in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lang)
    html <- as.character(nemetonshiny:::.eg_etat_tags(r, i18n))
    expect_true(grepl(i18n$t("eg_non_ajuste_sans_station"), html, fixed = TRUE))
    expect_false(grepl("%s", html, fixed = TRUE))
  }
  expect_true(grepl(
    "Aucune donn\u00e9e de station (P2, altitude, pente ou SER) : la diff\u00e9rence peut venir de la station autant que de la gestion.",
    nemetonshiny:::get_i18n("fr")$t("eg_non_ajuste_sans_station"), fixed = TRUE))
  expect_true(grepl(
    "No site data (P2, elevation, slope or SER): the difference may come from the site as much as from management.",
    nemetonshiny:::get_i18n("en")$t("eg_non_ajuste_sans_station"), fixed = TRUE))
  # distinct du bandeau de la station homogene
  r2 <- nemetonshiny:::effet_gestion_calculer(.eg_u(P2 = 4.32), fn = fn)
  expect_false(isTRUE(r2$sans_station))
  html2 <- as.character(nemetonshiny:::.eg_etat_tags(r2, nemetonshiny:::get_i18n("fr")))
  expect_false(grepl("Aucune donn\u00e9e de station", html2, fixed = TRUE))
})

test_that("sans_variation : effet affiche, aucun intervalle, aucun NA, quelle que soit la voie", {
  r <- .eg_resume()[1, ]
  r$statut <- "sans_variation"; r$ic_bas <- NA_real_; r$ic_haut <- NA_real_
  for (aj in c("aucun", "aipw")) for (lang in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lang)
    tab <- nemetonshiny:::effet_gestion_tableau(r, i18n, aj)
    expect_equal(nrow(tab), 1L)
    expect_equal(tab[[i18n$t("eg_col_ic")]], i18n$t("eg_st_sans_variation"))
    expect_equal(tab[[4]], if (lang == "fr") "5,9" else "5.9")
    expect_equal(tab[[i18n$t("eg_col_n")]], "12 / 30")
    expect_false(any(grepl("NA", unlist(tab), fixed = TRUE)))
    expect_false(grepl("\u2013", tab[[i18n$t("eg_col_ic")]], fixed = TRUE))
  }
})

test_that("la liste des variables ecartees n'est montree qu'une fois", {
  i18n <- nemetonshiny:::get_i18n("fr")
  ec <- data.frame(nom = "P2", raison = "constante")
  base <- list(reference = "reguliere", ecartees = ec)
  n <- function(html) lengths(regmatches(html, gregexpr(i18n$t("eg_cov_P2"), html, fixed = TRUE)))
  h_aucun <- as.character(nemetonshiny:::.eg_etat_tags(c(base, list(ajustement = "aucun")), i18n))
  h_aipw <- as.character(nemetonshiny:::.eg_etat_tags(c(base, list(ajustement = "aipw")), i18n))
  expect_equal(n(h_aucun), 1L)   # bandeau seul
  expect_equal(n(h_aipw), 1L)    # ligne seule
})
