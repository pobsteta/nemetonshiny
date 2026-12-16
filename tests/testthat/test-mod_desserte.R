# Tests testServer du module Desserte (ForêtAccess — création de réseau).
# Le run réel tourne dans un worker `future` (non exécuté sous testServer) : on
# valide ici la résolution des parcelles, les gardes, et le rendu à partir d'un
# résultat posé directement dans `rv`.

.dess_units <- function(n = 2) {
  polys <- lapply(seq_len(n), function(i) {
    x0 <- 6 + i / 1000
    sf::st_polygon(list(rbind(
      c(x0, 46), c(x0 + 0.001, 46), c(x0 + 0.001, 46.001),
      c(x0, 46.001), c(x0, 46))))
  })
  sf::st_sf(ug_id = paste0("U", seq_len(n)),
            geometry = sf::st_sfc(polys, crs = 4326))
}

test_that("parcelles résolues depuis indicators_sf (EPSG:2154)", {
  skip_if_not_installed("sf")
  proj <- list(id = "p1", path = withr::local_tempdir(),
               indicators_sf = .dess_units(2))
  as <- shiny::reactiveValues(current_project = proj)
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"), .package = "nemetonshiny")

  shiny::testServer(
    nemetonshiny:::mod_desserte_server,
    args = list(app_state = as),
    {
      aoi <- units_sf()
      expect_s3_class(aoi, "sf")
      expect_equal(sf::st_crs(aoi)$epsg, 2154L)
      expect_equal(nrow(aoi), 2L)
    })
})

test_that("run sans projet chargé = no-op gardé (aucun worker lancé)", {
  skip_if_not_installed("sf")
  as <- shiny::reactiveValues(current_project = NULL)
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"), .package = "nemetonshiny")

  shiny::testServer(
    nemetonshiny:::mod_desserte_server,
    args = list(app_state = as),
    {
      session$setInputs(engine = "glouton", run = 1)
      expect_false(isTRUE(rv$running))
      expect_null(rv$result)
    })
})

test_that("résultat posé -> badges de bilan rendus", {
  skip_if_not_installed("sf")
  proj <- list(id = "p1", path = withr::local_tempdir(),
               indicators_sf = .dess_units(1))
  as <- shiny::reactiveValues(current_project = proj)
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"), .package = "nemetonshiny")

  shiny::testServer(
    nemetonshiny:::mod_desserte_server,
    args = list(app_state = as),
    {
      # Laisser l'observer de purge (déféré) s'exécuter à l'init AVANT de poser
      # un résultat, sinon il l'écraserait au 1er flush.
      session$flushReact()
      rv$result <- list(
        status = "success", engine = "glouton",
        reseau_path = "/x/reseau_glouton.tif", gpkg_path = NULL,
        cout = 125972, connexe = FALSE, raccorde = TRUE,
        n_desservies = 30L, n_parcelles = 30L)
      session$flushReact()
      # Le panneau de bilan s'affiche une fois un résultat présent.
      expect_false(is.null(output$summary))
    })
})

test_that("les lignes vectorisees ont leur couche ET leur case", {
  # Le resultat du moteur existe sous DEUX formes : le raster (support du
  # calcul) et les lignes (`reseau_cree` du GeoPackage, deja ecrites par
  # `run_desserte()`). Seul le raster etait peint.
  f <- testthat::test_path("..", "..", "R", "mod_desserte.R")
  testthat::skip_if_not(file.exists(f), "sources R absentes (package installe)")
  src <- readLines(f, warn = FALSE)
  code <- src[!grepl("^\\s*#", src)]

  # Declaree dans le controle de couches : un groupe peint sans case est
  # ineteignable — c'est le defaut corrige en 0.122.6 sur la carte voisine.
  ov <- grep("^\\s*overlays <-", code)
  expect_length(ov, 1L)
  bloc <- paste(code[ov:(ov + 5L)], collapse = " ")
  expect_match(bloc, "DESS_GROUPE_LIGNES", fixed = TRUE)

  # Peinte depuis la couche vectorielle, pas re-derivee du raster.
  expect_true(any(grepl('layer = "reseau_cree"', code, fixed = TRUE)))
  expect_true(any(grepl("group = DESS_GROUPE_LIGNES", code, fixed = TRUE)))

  # Au-dessus du raster : sinon la grille en escalier masque le trace.
  expect_true(any(grepl("nemetonDessLignes", code, fixed = TRUE)))
  pane_lignes <- grep('addMapPane\\("nemetonDessLignes", zIndex = ([0-9]+)\\)', code,
                      value = TRUE)
  pane_raster <- grep('addMapPane\\("nemetonDessRaster", zIndex = ([0-9]+)\\)', code,
                      value = TRUE)
  z <- function(x) as.integer(sub('.*zIndex = ([0-9]+).*', "\\1", x))
  expect_gt(z(pane_lignes), z(pane_raster))

  # Etat de la case respecte au re-dessin, lu sous isolate (garde v0.122.4).
  expect_true(any(grepl("hideGroup(proxy, DESS_GROUPE_LIGNES)", code, fixed = TRUE)))
})

test_that("les libelles du controle de couches sont uniformement accentues", {
  # Les deux cartes de l'onglet Terrain affichaient des menus qui se
  # contredisaient : accents sur l'une, pas sur l'autre. Ces noms SONT les
  # libelles leaflet (pas de chaine d'affichage separee), donc ils s'ecrivent
  # accentues, et via des CONSTANTES - un nom present a cinq endroits finit par
  # diverger, c'est ainsi que le relief s'etait retrouve sans case en 0.122.6.
  groupes <- c(nemetonshiny:::DESS_GROUPE_RESEAU,
               nemetonshiny:::DESS_GROUPE_LIGNES,
               nemetonshiny:::DESS_GROUPE_TYPE,
               nemetonshiny:::ACC_ACCESSIBILITE_GROUP,
               nemetonshiny:::ACC_DESSERTE_CORR_GROUP,
               nemetonshiny:::PLACES_DEPOT_GROUP)
  for (g in groupes) {
    expect_true(is.character(g) && nzchar(g))
  }
  expect_identical(nemetonshiny:::DESS_GROUPE_RESEAU, "R\u00e9seau cr\u00e9\u00e9")
  expect_identical(nemetonshiny:::DESS_GROUPE_LIGNES, "Lignes cr\u00e9\u00e9es")
  expect_identical(nemetonshiny:::DESS_GROUPE_TYPE, "R\u00e9seau typ\u00e9")

  # Aucun litteral de ces groupes ne doit subsister dans le module.
  f <- testthat::test_path("..", "..", "R", "mod_desserte.R")
  testthat::skip_if_not(file.exists(f), "sources R absentes (package installe)")
  code <- readLines(f, warn = FALSE)
  code <- code[!grepl("^\\s*#", code)]
  for (litt in c('"Reseau cree"', '"Reseau type"', '"Lignes creees"')) {
    expect_false(any(grepl(litt, code, fixed = TRUE)), info = litt)
  }
})

# --- Sidebar : moins de texte visible, des boutons qui se lisent -------------

.dess_html <- function() as.character(nemetonshiny:::mod_desserte_ui("d"))

test_that("les boutons d'action ne portent qu'UNE classe de couleur", {
  h <- .dess_html()
  b <- regmatches(h, gregexpr("<button[^>]*class=\"[^\"]*btn[^\"]*\"[^>]*>", h))[[1]]
  expect_gt(length(b), 4L)

  # `input_task_button()` n'a pas d'argument `class` pour la COULEUR : il a
  # `type`. Passer `class = "btn-outline-primary"` ajoutait la classe SANS
  # retirer le `btn-primary` que `type` pose par defaut. Les deux presentes,
  # `custom.css` donnait le fond vert (`.btn-primary`, background-color en
  # direct) et Bootstrap la couleur de texte verte (`--bs-btn-color` de
  # `.btn-outline-primary`) : vert sur vert, bouton illisible.
  expect_length(
    grep("btn-primary[^\"]*btn-outline-primary|btn-outline-primary[^\"]*btn-primary",
         b), 0L)

  # Et `type` n'existe pas sur `actionButton` : il y deviendrait un attribut
  # HTML `type="outline-primary"`, un type inconnu que le navigateur traite
  # comme " submit ".
  expect_length(grep("type=\"outline", b), 0L)
})

test_that("aucun i n'est place dans un en-tete qui replie quelque chose", {
  h <- .dess_html()
  # Mesure en navigateur : dans un titre d'accordeon, un " i " replie le panneau
  # qu'on est en train de lire. `stopPropagation()`, `preventDefault()` et un
  # ecouteur en phase de CAPTURE ont tous echoue - Bootstrap enregistre son
  # gestionnaire en premier. Le " i " va donc a cote du bouton d'action.
  titres <- regmatches(
    h, gregexpr("<button class=\"accordion-button(.|\n)*?</button>", h))[[1]]
  expect_gt(length(titres), 3L)
  expect_false(any(grepl("fa-circle-info", titres, fixed = TRUE)))

  i <- regexpr("card-header bg-success", h, fixed = TRUE)
  expect_gt(i, 0L)
  entete <- substr(h, i, i + 900L)   # l'en-tete replie tient largement dedans
  expect_false(grepl("fa-circle-info", entete, fixed = TRUE))
})

test_that("les explications sont repliees, plus etalees sous les champs", {
  h <- .dess_html()
  # La sidebar empilait un paragraphe `text-muted small` - parfois un bloc
  # `alert` entier - sous presque chaque reglage, repoussant " Lancer le calcul "
  # hors de l'ecran. Ces textes vivent desormais dans un " i ".
  expect_false(grepl("text-muted small", h, fixed = TRUE))
  expect_false(grepl("alert alert-warning", h, fixed = TRUE))
  # Ils ne sont pas SUPPRIMES pour autant : autant de " i " que d'explications.
  # v0.127.2.9001 - le seuil descend de 10 a 8 : cinq reglages (tampon,
  # debardage, pente max, tarification, largeur) et leurs " i " ont migre vers
  # Parametres > Sources & parametres, ou ils portent les MEMES textes d'aide.
  expect_gte(length(regmatches(h, gregexpr("fa-circle-info", h))[[1]]), 8L)
})


# ==============================================================================
# Typage : « rien a typer » n'est pas un echec
# ==============================================================================

test_that("un reseau sans route nouvelle rend 'empty', pas une erreur", {
  # Constate sur Couchey : le moteur glouton n'avait AUCUNE route a creer - le
  # reseau existant (17 056 troncons) desservait deja les 76 UGF, cout 0. C'est
  # le meilleur resultat possible. `foretaccess::vectoriser_reseau()` abandonne
  # pourtant sur « Le reseau ne contient aucune route a vectoriser », et
  # l'onglet l'affichait en ROUGE : un bon resultat rapporte comme une panne.
  skip_if_not_installed("terra")
  withr::local_options(nemeton.app_options = list(language = "fr"))

  cache <- withr::local_tempdir()
  # Objet reseau minimal : la seule chose qui compte ici est `lignes` vide.
  reseau <- structure(
    list(lignes = sf::st_sf(id = integer(0),
                            geometry = sf::st_sfc(crs = 2154)),
         reseau = terra::wrap(terra::rast(nrows = 2, ncols = 2, vals = 1))),
    class = "foretaccess_reseau")
  saveRDS(reseau, file.path(cache, "reseau_obj_glouton.rds"))

  parcelles <- sf::st_sf(
    id = "p1", indicateur_p1_volume = 100,
    geometry = sf::st_sfc(sf::st_polygon(list(matrix(
      c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0), ncol = 2, byrow = TRUE))), crs = 2154))

  res <- nemetonshiny:::run_desserte_typage(
    cache, parcelles, taux_prelevement = 0.3, horizon_ans = 10)

  expect_equal(res$status, "empty")
  expect_equal(res$reason, "desserte_typage_rien_a_typer")
  # Et la raison doit etre traduisible - sinon le rapport afficherait la cle.
  expect_true(res$reason %in% names(nemetonshiny:::TRANSLATIONS))
})


# ---- Mission 037 : etape desserte_typage du lancement enchaine --------------

.typage_state <- function(env = parent.frame()) {
  shiny::reactiveValues(
    current_project = list(id = "p1", path = withr::local_tempdir(.local_envir = env),
                           indicators_sf = .dess_units(2)),
    language = "fr", pipeline_request = NULL, pipeline_answer = NULL)
}

test_that("le typage en echec fait remonter le detail dans le rapport du pipeline", {
  skip_if_not_installed("sf")
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    deny_if_readonly = function(...) FALSE,
    run_desserte_typage = function(...) list(
      status = "error", reason = "desserte_typage_failed",
      detail = "\033[31mcharacter string is not in a standard unambiguous format\033[39m"),
    .package = "nemetonshiny")
  as <- .typage_state()
  shiny::testServer(nemetonshiny:::mod_desserte_server, args = list(app_state = as), {
    as$pipeline_request <- list(run_id = "r1", step_id = "desserte_typage", ts = Sys.time())
    session$flushReact()
    rep <- as$pipeline_answer
    expect_identical(rep$status, "error")
    expect_match(rep$message, "character string is not in a standard unambiguous format",
                 fixed = TRUE)
    expect_false(grepl("\033", rep$message, fixed = TRUE))
  })
})

test_that("le typage en echec sans detail dit son MOTIF, pas le libelle generique (mission 040)", {
  skip_if_not_installed("sf")
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    deny_if_readonly = function(...) FALSE,
    run_desserte_typage = function(...) list(
      status = "error", reason = "desserte_typage_no_volume"),
    .package = "nemetonshiny")
  as <- .typage_state()
  shiny::testServer(nemetonshiny:::mod_desserte_server, args = list(app_state = as), {
    as$pipeline_request <- list(run_id = "r1", step_id = "desserte_typage", ts = Sys.time())
    session$flushReact()
    rep <- as$pipeline_answer
    i18n <- nemetonshiny:::get_i18n("fr")
    expect_identical(rep$status, "error")
    expect_identical(rep$message, i18n$t("desserte_typage_no_volume"))
    expect_false(identical(rep$message, i18n$t("desserte_typage_failed")))
  })
})

test_that("desserte en echec dans le meme run : le typage est saute, pas en erreur", {
  skip_if_not_installed("sf")
  appele <- FALSE
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    deny_if_readonly = function(...) FALSE,
    run_desserte_typage = function(...) { appele <<- TRUE; list(status = "success") },
    .package = "nemetonshiny")
  as <- .typage_state()
  shiny::testServer(nemetonshiny:::mod_desserte_server, args = list(app_state = as), {
    dess_ko_run("r1")
    as$pipeline_request <- list(run_id = "r1", step_id = "desserte_typage", ts = Sys.time())
    session$flushReact()
    expect_identical(as$pipeline_answer$status, "skipped")
    expect_false(appele)
  })
})

test_that("desserte en echec dans le meme run : l'integrite est sautee, tache non lancee", {
  skip_if_not_installed("sf")
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    deny_if_readonly = function(...) FALSE,
    .package = "nemetonshiny")
  as <- .typage_state()
  shiny::testServer(nemetonshiny:::mod_desserte_server, args = list(app_state = as), {
    dess_ko_run("r1")
    as$pipeline_request <- list(run_id = "r1", step_id = "desserte_integrite", ts = Sys.time())
    session$flushReact()
    expect_identical(as$pipeline_answer$status, "skipped")
    expect_identical(as$pipeline_answer$message,
                     nemetonshiny:::get_i18n("fr")$t("pipeline_skip_desserte_ko"))
    expect_null(integ_pipeline_req())
    expect_identical(integ_task$status(), "initial")
  })
})

# ---- Mission 271 : parts du typage reglables par projet ----------------------

test_that("le typage recoit les parts DU PROJET et la cle les porte", {
  skip_if_not_installed("sf")
  vu <- new.env()
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    deny_if_readonly = function(...) FALSE,
    run_desserte_typage = function(..., parts_typage = NULL) {
      vu$parts <- parts_typage
      list(status = "error", reason = "desserte_typage_failed")
    },
    .package = "nemetonshiny")
  as <- .typage_state()
  cp <- shiny::isolate(as$current_project)
  cp$metadata <- list(desserte_params = list(
    part_primaire_pct = 5, part_secondaire_pct = 20))
  as$current_project <- cp
  shiny::testServer(nemetonshiny:::mod_desserte_server, args = list(app_state = as), {
    as$pipeline_request <- list(run_id = "r1", step_id = "desserte_typage", ts = Sys.time())
    session$flushReact()
    expect_identical(vu$parts, c(primaire = 5, secondaire = 20))
  })
})

test_that("sans reglage du projet, le typage garde les parts par defaut", {
  skip_if_not_installed("sf")
  vu <- new.env()
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    deny_if_readonly = function(...) FALSE,
    run_desserte_typage = function(..., parts_typage = NULL) {
      vu$parts <- parts_typage
      list(status = "error", reason = "desserte_typage_failed")
    },
    .package = "nemetonshiny")
  as <- .typage_state()
  shiny::testServer(nemetonshiny:::mod_desserte_server, args = list(app_state = as), {
    as$pipeline_request <- list(run_id = "r1", step_id = "desserte_typage", ts = Sys.time())
    session$flushReact()
    expect_identical(vu$parts, nemetonshiny:::DESSERTE_TYPAGE_PARTS)
  })
})

test_that("i18n : les textes des parts existent en fr et en, avec le flux explique", {
  for (k in c("dess_part_secondaire", "dess_part_primaire",
              "dess_part_secondaire_short", "dess_part_primaire_short",
              "dess_part_secondaire_help", "dess_part_primaire_help",
              "dess_typage_col_part", "dess_typage_seuils_deduits")) {
    for (l in c("fr", "en")) {
      expect_true(nzchar(nemetonshiny:::get_i18n(l)$t(k)), info = paste(k, l))
    }
  }
  for (k in c("dess_part_primaire_help", "dess_part_secondaire_help")) {
    expect_match(nemetonshiny:::get_i18n("fr")$t(k), "sans source publi")
    expect_match(nemetonshiny:::get_i18n("fr")$t(k), "relatif")
    expect_match(nemetonshiny:::get_i18n("en")$t(k), "no published source")
    expect_match(nemetonshiny:::get_i18n("en")$t(k), "relative")
  }
})
