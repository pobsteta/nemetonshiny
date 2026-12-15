# Tests for mod_ug.R
# UG (Management Units) Shiny module

# ==============================================================================
# UI tests
# ==============================================================================

test_that("mod_ug_ui returns valid Shiny UI", {
  withr::local_options(nemeton.app_options = list(language = "fr"))
  ui <- nemetonshiny:::mod_ug_ui("ug")
  expect_true(
    inherits(ui, "shiny.tag.list") || inherits(ui, "shiny.tag")
  )
})

test_that("mod_ug_ui contains expected elements", {
  withr::local_options(nemeton.app_options = list(language = "fr"))
  ui_html <- as.character(nemetonshiny:::mod_ug_ui("ug"))

  # Check for key UI elements
  expect_true(grepl("ug-btn_merge", ui_html))
  expect_true(grepl("ug-btn_split", ui_html))
  expect_true(grepl("ug-btn_rename", ui_html))
  expect_true(grepl("ug-sel_groupe", ui_html))
  expect_true(grepl("ug-ug_table", ui_html))

  # Boucle 1: leaflet map and create-from-map button
  expect_true(grepl("ug-ug_map", ui_html))
  expect_true(grepl("ug-btn_create_from_map", ui_html))
})

test_that("mod_ug_ui works in English", {
  withr::local_options(nemeton.app_options = list(language = "en"))
  ui <- nemetonshiny:::mod_ug_ui("ug")
  ui_html <- as.character(ui)

  expect_true(grepl("Management Units|Merge|Split", ui_html))
})


# ==============================================================================
# Integration with domain_ug tests
# ==============================================================================

test_that("GROUPES_AMENAGEMENT is defined", {
  groupes <- nemetonshiny:::GROUPES_AMENAGEMENT
  expect_type(groupes, "character")
  expect_true(length(groupes) >= 8)
  expect_true("TSF" %in% groupes)
  expect_true("HSN" %in% groupes)
  expect_true("REGT" %in% groupes)
})

test_that("GROUPE_COLORS has a color for each known groupe", {
  colors <- nemetonshiny:::GROUPE_COLORS
  groupes <- nemetonshiny:::GROUPES_AMENAGEMENT
  expect_true(all(groupes %in% names(colors)))
  # All values should be valid hex colors
  expect_true(all(grepl("^#[0-9A-Fa-f]{6}$", colors)))
})

test_that("ug_color returns groupe color when available", {
  color_tsf <- nemetonshiny:::ug_color("TSF", 1L)
  expect_equal(color_tsf, nemetonshiny:::GROUPE_COLORS[["TSF"]])

  color_hsn <- nemetonshiny:::ug_color("HSN", 1L)
  expect_equal(color_hsn, nemetonshiny:::GROUPE_COLORS[["HSN"]])
})

test_that("ug_color returns palette color when no groupe", {
  color_na <- nemetonshiny:::ug_color(NA_character_, 1L)
  expect_equal(color_na, nemetonshiny:::UG_PALETTE[1])

  color_empty <- nemetonshiny:::ug_color("", 3L)
  expect_equal(color_empty, nemetonshiny:::UG_PALETTE[3])
})

test_that("ug_color wraps palette index correctly", {
  n <- length(nemetonshiny:::UG_PALETTE)
  # Index beyond palette length should wrap
  color <- nemetonshiny:::ug_color(NA_character_, n + 1L)
  expect_equal(color, nemetonshiny:::UG_PALETTE[1])
})

test_that("has_ug_data works correctly", {
  # No UG data
  projet <- list(parcels = data.frame(id = "p1"))
  expect_false(nemetonshiny:::has_ug_data(projet))

  # With UG data
  p1 <- sf::st_polygon(list(matrix(c(0,0, 1,0, 1,1, 0,1, 0,0), ncol = 2, byrow = TRUE)))
  projet <- list(
    parcels = sf::st_sf(
      id = "p1", contenance = 10000,
      geometry = sf::st_sfc(p1, crs = 4326)
    )
  )
  projet <- nemetonshiny:::ug_init_default(projet)
  expect_true(nemetonshiny:::has_ug_data(projet))
})


# ==============================================================================
# Translation tests for UG keys
# ==============================================================================

test_that("UG translation keys exist in French", {
  withr::local_options(nemeton.app_options = list(language = "fr"))
  i18n <- nemetonshiny:::get_i18n("fr")

  ug_keys <- c(
    "tab_ug", "ug_title", "ug_merge", "ug_split", "ug_rename",
    "ug_group", "ug_composition", "ug_no_data",
    "ug_select_hint", "ug_select_one",
    "ug_map_tab", "ug_table_tab", "ug_map_click_hint",
    "ug_create_from_map", "ug_create_btn", "ug_clear_selection"
  )

  for (key in ug_keys) {
    translated <- i18n$t(key)
    expect_true(
      nchar(translated) > 0 && translated != key,
      info = paste("Missing FR translation for:", key)
    )
  }
})

test_that("UG translation keys exist in English", {
  withr::local_options(nemeton.app_options = list(language = "en"))
  i18n <- nemetonshiny:::get_i18n("en")

  ug_keys <- c(
    "tab_ug", "ug_title", "ug_merge", "ug_split", "ug_rename",
    "ug_group", "ug_composition", "ug_no_data"
  )

  for (key in ug_keys) {
    translated <- i18n$t(key)
    expect_true(
      nchar(translated) > 0 && translated != key,
      info = paste("Missing EN translation for:", key)
    )
  }
})

# ---- Parcellaire forestier ONF (spec 046) ----------------------------------

test_that("la barre d'actions carte porte l'action ONF, et une seule", {
  skip_if_not_installed("bslib")
  h <- with_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    as.character(nemetonshiny:::mod_ug_map_actions_bar("ug"))
  )
  expect_true(grepl("ug-btn_onf_croise", h, fixed = TRUE))
  # Chemin A (spec 058) : action secondaire, en contour, pas un second CTA vert.
  expect_true(grepl('id="ug-btn_onf_creer"', h, fixed = TRUE))
  expect_match(h, 'btn-outline-primary[^"]*"[^>]*id="ug-btn_onf_creer"|id="ug-btn_onf_creer"[^>]*btn-outline-primary')
  # v0.130.0.9001 — un « Importer le parcellaire ONF » a existé, qui REMPLAÇAIT
  # les parcelles du projet. Retiré : même emprise, mêmes UGF, mais la
  # composition cadastrale était perdue — un cas dégradé du croisement, et
  # destructif. Le test le verrouille pour qu'il ne revienne pas par mégarde.
  expect_false(grepl("ug-btn_onf_import", h, fixed = TRUE))
  # La domanialité, la purge et son seuil ont rejoint « Paramètres › Sources &
  # paramètres » : ce sont des calibrages, réglés une fois par massif, alors que
  # le bouton ci-dessus est un geste qu'on répète. Ce qui reste ici est le
  # RAPPEL des valeurs en vigueur — une sidebar qui perd ses réglages sans dire
  # où ils sont partis oblige à les chercher.
  expect_false(grepl("ug-onf_domanialite\"", h))
  expect_true(grepl("ug-onf_params_rappel", h, fixed = TRUE))
  # Le calage sur les limites cadastrales est SYSTÉMATIQUE, sans coche. Il
  # reste annoncé en clair dans le « i » à côté du bouton, avec les valeurs du
  # projet (tolérance, seuil de rattachement) : rendu serveur `onf_note`.
  expect_false(grepl("ug-onf_caler", h, fixed = TRUE))
  expect_true(grepl("ug-onf_note", h, fixed = TRUE))

  i18n <- nemetonshiny:::get_i18n("fr")
  # La note de grain est permanente, pas repliée : lire une UGF comme un
  # peuplement homogène est l'erreur que la spec veut éviter.
  expect_true(grepl(i18n$t("onf_grain_parcelle"), h, fixed = TRUE))
  # Producteur mentionné (ONF, diffusion publique).
  expect_true(grepl(i18n$t("onf_source_note"), h, fixed = TRUE))
})

test_that("le croisement ne passe plus que par construire_ugf_onf()", {
  # Brief 2026-10-08 onf-nouveau-chemin-seul : l'ancienne chaîne (calage
  # « parcelle entière au-delà de 90 % », purge sur la part forestière) est
  # retirée sans option pour y revenir.
  args <- names(formals(nemetonshiny:::onf_projet_croise))
  expect_false(any(c("caler_sur_cadastre", "seuil_calage") %in% args))
  expect_true(all(c("params", "selection") %in% args))
  d <- chemin_source("R"); skip_sans_sources(file.path(d, "service_onf.R"))
  code <- unlist(lapply(list.files(d, "\\.R$", full.names = TRUE), readLines,
                        warn = FALSE))
  code <- code[!grepl("^\\s*#", code)]
  expect_false(any(grepl(
    "croiser_parcelles_onf|caler_sur_cadastre|seuil_calage|seuil_foret|onf_purger_hors_foret|\\.onf_part_foret",
    code)))
  expect_true(any(grepl("nemeton::construire_ugf_onf(", code, fixed = TRUE)))
})

test_that("les actions ONF refusent un projet sans donnees UGF", {
  skip_if_not_installed("sf")
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    .package = "nemetonshiny")

  app_state <- shiny::reactiveValues(language = "fr", current_project = NULL)
  shiny::testServer(
    nemetonshiny:::mod_ug_server,
    args = list(app_state = app_state),
    {
      # Sans projet chargé, aucune des deux actions ne doit appeler le WFS :
      # le garde est en amont de l'appel réseau, pas après.
      appele <- FALSE
      testthat::with_mocked_bindings(
        onf_load_parcelles = function(...) { appele <<- TRUE; list(status = "ok") },
        .package = "nemetonshiny",
        session$setInputs(btn_onf_croise = 1L))
      expect_false(appele)
    })
})

test_that("la couche Parcellaire ONF a une case dans TOUS les controles", {
  skip_if_not_installed("bslib")
  # Régression v0.130.7.9001 : la surcouche était ajoutée par `addPolygons(group
  # = "Parcellaire ONF")` mais absente des `overlayGroups`. Sans case dans le
  # contrôle de couches, elle ne pouvait pas être décochée — elle restait
  # affichée quoi qu'on fasse, et donnait l'impression que la couche « Dessin »
  # peignait des parcelles.
  #
  # Il y a DEUX contrôles (rendu initial + re-création après `clearControls()`
  # à chaque redessin) : en oublier un suffit à faire réapparaître le bug.
  f <- chemin_source("R", "mod_ug.R"); skip_sans_sources(f)
  src <- readLines(f, warn = FALSE)
  ctrl <- grep("overlayGroups = ", src, value = TRUE)
  expect_length(ctrl, 2L)
  expect_true(all(grepl("Parcellaire ONF", ctrl, fixed = TRUE)))
})

test_that("la previsualisation ONF est effacee apres le croisement", {
  # Régression v0.130.7.9001 : `rv$onf_preview` était posé avant le calcul et
  # jamais remis à NULL. La surcouche restait superposée au résultat — d'autant
  # plus trompeuse après une purge, puisqu'elle continuait d'afficher un
  # parcellaire que le projet ne contenait plus.
  f <- chemin_source("R", "mod_ug.R"); skip_sans_sources(f)
  src <- readLines(f, warn = FALSE)
  # Depuis le passage en tâche asynchrone, l'aperçu n'est posé que quand le
  # croisement n'a PAS abouti (ce qui a été trouvé reste visible), et effacé
  # après le commit d'un croisement réussi.
  pose <- grep("rv\\$onf_preview <- out\\$apercu", src)
  # Le chemin A (projet depuis la foret ONF) l'efface aussi : on suit celui du
  # bouton, le premier apres la pose.
  efface <- grep("rv\\$onf_preview <- NULL", src)
  expect_length(pose, 1L)
  efface <- efface[efface > pose][1]
  expect_false(is.na(efface))
  commit <- grep("\\.onf_commit\\(out\\$projet", src)
  expect_gte(length(commit), 1L)
  avant <- commit[commit < efface]
  expect_gte(length(avant), 1L)
  expect_gt(efface, max(avant))
})


# ==============================================================================
# PERF : la carte UGF ne se dessine pas onglet ferme
# ==============================================================================
# Le rendu des tenements passe par `leafletProxy()` dans un `observe()`, donc
# rien ne le suspend quand l'onglet est cache - et leaflet jette silencieusement
# les polygones envoyes a une carte absente du DOM. Ce travail etait paye sur le
# thread unique, dans le flush qui doit afficher les parcelles cadastrales
# (2 x 370 ms au chargement d'un projet recent). Le module redessine deja a
# l'ouverture de l'onglet via `rv$redraw_counter` : ces tests verrouillent les
# deux moities de la garde - muet quand cache, dessine quand visible.

# Session racine simulee : `mod_ug` lit `input$main_nav`, `input$atlas_nav` et
# `input[["home-main_tabs"]]` sur `session$userData$root_session`. `onglet` est
# l'onglet LOGIQUE ("selection", "synthesis" : sous-onglets de l'Atlas).
.fausse_session_racine <- function(onglet, sous_onglet) {
  parent <- nemetonshiny:::.onglet_parent(onglet)
  list(input = list(main_nav = parent,
                    atlas_nav = if (identical(parent, "atlas")) onglet,
                    `home-main_tabs` = sous_onglet))
}

# Projet minimal PORTANT DEJA ses UGF : `has_ug_data()` doit etre vrai, sinon
# l'observer d'init tenterait une migration disque et le test ne testerait plus
# la garde de visibilite.
.projet_ugf_minimal <- function() {
  carre <- function(x) sf::st_polygon(list(matrix(c(
    x, 0, x + 1, 0, x + 1, 1, x, 1, x, 0), ncol = 2, byrow = TRUE)))
  parcels <- sf::st_sf(
    id = c("p1", "p2"),
    geo_parcelle = c("REF001", "REF002"),
    section = c("A", "A"), numero = c("1", "2"),
    contenance = c(10000, 10000),
    geometry = sf::st_sfc(carre(0), carre(1), crs = 4326))
  projet <- nemetonshiny:::ug_init_default(
    list(parcels = parcels, metadata = list(id = "test_ug_visibilite")))
  projet$metadata <- list(id = "test_ug_visibilite", groupes_profile = "onf")
  projet
}

.compte_dessins_carte_ugf <- function(main_nav, sous_onglet) {
  projet <- .projet_ugf_minimal()
  app_state <- shiny::reactiveValues(language = "fr", current_project = projet)

  dessins <- 0L
  shiny::testServer(
    nemetonshiny:::mod_ug_server,
    args = list(app_state = app_state),
    {
      session$userData$root_session <-
        .fausse_session_racine(main_nav, sous_onglet)
      # On compte le SEUL marqueur propre au dessin des tenements - le groupe
      # "Tenements" - et non les appels a `leafletProxy()` : d'autres
      # observers du module en emettent, un compteur global ne distinguerait
      # pas le dessin de la selection ou du zoom.
      testthat::with_mocked_bindings(
        leafletProxy = function(...) structure(list(), class = c("leaflet_proxy", "leaflet")),
        clearGroup = function(map, ...) map,
        addPolygons = function(map, ...) {
          if (identical(list(...)$group, "Tenements")) dessins <<- dessins + 1L
          map
        },
        addLegend = function(map, ...) map,
        clearControls = function(map, ...) map,
        addLayersControl = function(map, ...) map,
        .package = "leaflet",
        {
          session$flushReact()
          rv$redraw_counter <- rv$redraw_counter + 1L
          session$flushReact()
        }
      )
    })
  dessins
}

test_that("la carte UGF ne se dessine pas quand son sous-onglet est cache", {
  skip_if_not_installed("bslib")
  expect_equal(.compte_dessins_carte_ugf("synthesis", "tenements"), 0L)
  expect_equal(.compte_dessins_carte_ugf("selection", "cadastre"), 0L)
})

test_that("la carte UGF se dessine quand son sous-onglet est visible", {
  skip_if_not_installed("bslib")
  expect_gt(.compte_dessins_carte_ugf("selection", "tenements"), 0L)
})


test_that("la carte UGF n'est pas suspendue quand son sous-onglet est cache", {
  skip_if_not_installed("bslib")
  # « Carte UGF » est un sous-onglet NON-DEFAUT. Suspendue, la carte n'existe
  # pas cote client quand l'observer de dessin emet ses `leafletProxy()`, et
  # leaflet jette les messages adresses a une carte absente du DOM : au premier
  # passage sur l'onglet, ni tenements ni UGF n'apparaissaient - il fallait
  # aller sur « Tableau UGF » et revenir.
  #
  # `outputOptions(output, "ug_map")` ne repond rien sous `testServer()` (les
  # outputs n'y sont pas materialises), donc on INTERCEPTE l'appel : le mock
  # delegue a la vraie fonction et se contente d'enregistrer ce qui a ete
  # demande. Un test qui grepperait le fichier source passerait sur un appel
  # commente.
  projet <- .projet_ugf_minimal()
  app_state <- shiny::reactiveValues(language = "fr", current_project = projet)

  vraie <- shiny::outputOptions
  demandes <- list()
  testthat::local_mocked_bindings(
    outputOptions = function(x, name, ...) {
      if (!missing(name)) {
        opts <- list(...)
        if (length(opts)) demandes[[name]] <<- opts
      }
      tryCatch(vraie(x, name, ...), error = function(e) NULL)
    },
    .package = "shiny")

  shiny::testServer(
    nemetonshiny:::mod_ug_server,
    args = list(app_state = app_state),
    { invisible(NULL) })

  expect_true("ug_map" %in% names(demandes))
  expect_false(demandes$ug_map$suspendWhenHidden)
})


# ---- Fond de carte dans le LayersControl (2026-09-14) ----------------

test_that("mod_ug_ui ne porte plus de boutons de fond de carte", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")

  ui_html <- as.character(nemetonshiny:::mod_ug_ui("test"))
  expect_false(grepl("basemap_osm", ui_html))
  expect_false(grepl("basemap_satellite", ui_html))
  expect_false(grepl("basemap-btn", ui_html))
})


test_that("la carte UGF declare OSM et Satellite, au rendu ET apres clearControls", {
  # Les deux appels a addLayersControl doivent porter `baseGroups`. Celui
  # du rafraichissement de legende suit un `clearControls()`, qui emporte
  # le controle initial : l'oublier ferait disparaitre le choix du fond
  # des la premiere mise a jour des couleurs de groupe.
  f <- testthat::test_path("..", "..", "R", "mod_ug.R")
  testthat::skip_if_not(file.exists(f), "sources R absentes (package installe)")
  src <- readLines(f, warn = FALSE)
  idx <- grep("leaflet::addLayersControl\\(", src)
  expect_length(idx, 2L)

  for (i in idx) {
    bloc <- paste(src[i:min(i + 6L, length(src))], collapse = " ")
    expect_match(bloc, 'baseGroups = c\\("OSM", "Satellite"\\)')
  }

  # Et les deux fournisseurs sont bien poses comme groupes.
  plein <- paste(src, collapse = "\n")
  expect_match(plein, 'providers\\$OpenStreetMap,\\s*\n\\s*group = "OSM"')
  expect_match(plein, 'providers\\$Esri\\.WorldImagery,\\s*\n\\s*group = "Satellite"')

  # Plus aucun vestige de l'ancien pilotage par boutons.
  expect_false(any(grepl("toggleBasemapButtons", src)))
  expect_false(any(grepl("rv\\$basemap", src)))
})


test_that("le chemin A ouvre le projet cree sans supprimer le projet courant", {
  skip_if_not_installed("sf")
  withr::with_tempdir({
    with_mocked_bindings(
      get_app_options = function() list(project_dir = getwd()),
      {
        poly <- sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1),
                                          c(0, 1), c(0, 0))))
        parcels <- sf::st_sf(id = "P1", contenance = 1e4,
                             geometry = sf::st_sfc(poly, crs = 2154))
        ancien <- nemetonshiny:::create_project(name = "Ancien", parcels = parcels)$id
        nouveau <- nemetonshiny:::create_project(name = "Nouveau", parcels = parcels)$id
        app_state <- shiny::reactiveValues(
          project_id = ancien,
          current_project = nemetonshiny:::load_project(ancien))
        out <- nemetonshiny:::.remplacer_projet_courant(
          app_state, nemetonshiny:::load_project(nouveau), supprimer_ancien = FALSE)
        expect_identical(out, nouveau)
        expect_true(dir.exists(nemetonshiny:::get_project_path(ancien)))
        expect_identical(shiny::isolate(app_state$project_id), nouveau)
      })
  })
  # Et le chemin A l'appelle bien ainsi : un seul appel, sans suppression.
  f <- chemin_source("R", "mod_ug.R"); skip_sans_sources(f)
  src <- readLines(f, warn = FALSE)
  appels <- grep(".remplacer_projet_courant(app_state, charge", src, fixed = TRUE, value = TRUE)
  expect_length(appels, 2L)
  expect_equal(sum(grepl("supprimer_ancien = FALSE", appels, fixed = TRUE)), 1L)
})

test_that("la modale du chemin A propose la commune du projet ouvert", {
  skip_if_not_installed("sf")
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    get_departments = function() c("21 - C\u00f4te-d'Or" = "21"),
    get_communes_in_department = function(d) data.frame(
      code_insee = c("21610", "21611"), label = c("A (21610)", "Sombernon (21611)")),
    .package = "nemetonshiny")
  p <- list(id = "x", metadata = list(name = "X"),
            parcels = data.frame(code_insee = "21611"))
  app_state <- shiny::reactiveValues(language = "fr", current_project = p)
  shiny::testServer(nemetonshiny:::mod_ug_server, args = list(app_state = app_state), {
    session$setInputs(btn_onf_creer = 1L)
    session$setInputs(onf_creer_dept = "21")
    # Sans commune choisie, rien n'est lance.
    session$setInputs(onf_creer_commune = "", onf_creer_ok = 1L)
    expect_false(identical(onf_creer_task$status(), "running"))
  })
})

# ==============================================================================
# Colonne Vocation du tableau des UGF (mission 107)
# ==============================================================================

test_that(".ug_table_affichage porte la colonne Vocation apres le groupe", {
  listing <- data.frame(
    ug_id = c("a", "b", "c"), label = c("A", "B", "C"),
    groupe = c("G1", NA, "G2"), n_tenements = c(1L, 2L, 3L),
    surface_m2 = c(10000, 20000, 30000), surface_sig_m2 = c(10000, 20000, 30000),
    onf_foret_id = NA_character_, onf_foret_nom = NA_character_,
    onf_parcelle = NA_character_,
    vocation = c("production", NA, "protection"),
    stringsAsFactors = FALSE
  )
  for (lg in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lg)
    df <- nemetonshiny:::.ug_table_affichage(listing, i18n, "Groupe", c("", "", ""))
    expect_equal(names(df)[4], i18n$t("ug_col_vocation"))
    expect_equal(names(df)[2], "Groupe")
    expect_equal(df[[4]], c(i18n$t("p4_vocation_production"), "---",
                            i18n$t("p4_vocation_protection")))
  }
  expect_equal(nemetonshiny:::get_i18n("fr")$t("ug_col_vocation"), "Vocation")
  expect_equal(nemetonshiny:::get_i18n("en")$t("ug_col_vocation"), "Vocation")
})

test_that(".ug_table_affichage garde la colonne sans aucune vocation", {
  listing <- data.frame(
    ug_id = "a", label = "A", groupe = "G", n_tenements = 1L,
    surface_m2 = 10000, onf_foret_id = NA_character_,
    vocation = NA_character_, stringsAsFactors = FALSE
  )
  i18n <- nemetonshiny:::get_i18n("fr")
  df <- nemetonshiny:::.ug_table_affichage(listing, i18n, "Groupe")
  expect_equal(df[["Vocation"]], "---")
})

# ==============================================================================
# Colonnes Type de gestion et Perte saisie + "i" d'information (mission 269)
# ==============================================================================

.ug269_projet <- function() {
  p <- lapply(1:3, function(i) sf::st_polygon(list(matrix(c(
    i - 1, 0, i, 0, i, 1, i - 1, 1, i - 1, 0), ncol = 2, byrow = TRUE))))
  parcels <- sf::st_sf(
    id = c("p1", "p2", "p3"), geo_parcelle = c("R1", "R2", "R3"),
    contenance = c(10000, 10000, 10000),
    geometry = sf::st_sfc(p, crs = 4326))
  nemetonshiny:::ug_init_default(list(parcels = parcels, metadata = list(id = "t")))
}

test_that("le tableau place Type de gestion entre Groupe et Vocation et suit l'application d'un type", {
  projet <- .ug269_projet()
  uid <- projet$ugs$ug_id[2]
  for (lg in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lg)
    df0 <- nemetonshiny:::.ug_table_affichage(nemetonshiny:::ug_list(projet), i18n, "Groupe")
    expect_equal(names(df0)[2:4], c("Groupe", i18n$t("ug_col_gestion"), i18n$t("ug_col_vocation")))
    expect_true(all(df0[[3]] == i18n$t("ug_gestion_non_renseigne")))
    p2 <- nemetonshiny:::ug_set_type_gestion(projet, uid, "taillis_sous_futaie")
    df1 <- nemetonshiny:::.ug_table_affichage(nemetonshiny:::ug_list(p2), i18n, "Groupe")
    expect_equal(df1[[3]][2], i18n$t("ug_gestion_taillis_sous_futaie"))
    expect_equal(df1[[3]][1], i18n$t("ug_gestion_non_renseigne"))
  }
})

test_that("la perte saisie est affichee en % par an (stockee en proportion)", {
  projet <- .ug269_projet()
  uid <- projet$ugs$ug_id[1]
  projet <- nemetonshiny:::ug_set_perte_saisie(projet, uid, 0.01)
  i18n <- nemetonshiny:::get_i18n("fr")
  df <- nemetonshiny:::.ug_table_affichage(nemetonshiny:::ug_list(projet), i18n, "Groupe")
  col <- i18n$t("ug_col_perte")
  expect_true(grepl("% par an", col, fixed = TRUE))
  expect_equal(df[[col]][1], 1)
  expect_true(is.na(df[[col]][2]))
})

test_that("chaque titre porte un i d'information avec son texte, en fr et en", {
  for (lg in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lg)
    for (cle in c("ug_info_groupe", "ug_info_gestion", "ug_info_vocation", "ug_info_perte")) {
      txt <- i18n$t(cle)
      expect_gt(nchar(txt), 80)
      expect_false(identical(txt, cle))
    }
    noms <- c("Label UGF", "Groupe", i18n$t("ug_col_gestion"), i18n$t("ug_col_vocation"),
              i18n$t("ug_col_perte"))
    infos <- stats::setNames(
      list("ug_info_groupe", "ug_info_gestion", "ug_info_vocation", "ug_info_perte"),
      noms[2:5])
    html <- as.character(nemetonshiny:::.ug_table_entete(noms, infos, i18n))
    expect_equal(lengths(regmatches(html, gregexpr("fa-circle-info", html))), 4L)
    # panneau lateral : meme "i" a cote de chaque libelle
    ui <- as.character(nemetonshiny:::mod_ug_ui("ug"))
    expect_gte(lengths(regmatches(ui, gregexpr("fa-circle-info", ui))), 4L)
    # chaque libelle du panneau, reecrit dans la langue, porte son "i" et son texte
    for (cle in c("ug_info_groupe", "ug_info_gestion", "ug_info_vocation", "ug_info_perte")) {
      lab <- as.character(nemetonshiny:::.ug_label_info("Libelle", cle, i18n))
      expect_match(lab, "fa-circle-info", fixed = TRUE)
      expect_match(lab, substr(i18n$t(cle), 1, 30), fixed = TRUE)
    }
  }
  # Pas d'effet invente ; titre exact du sous-onglet de la Synthese.
  for (lg in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lg)
    expect_false(grepl("production indicators|indicateurs de production",
                       i18n$t("ug_info_groupe")))
    expect_true(grepl(i18n$t("eg_title"), i18n$t("ug_info_gestion"), fixed = TRUE))
  }
  # Les mises a jour de libelle (changement de langue) gardent le "i".
  skip_if_not(file.exists(testthat::test_path("../../R/mod_ug.R")), "sources R/ absentes")
  src <- paste(readLines(testthat::test_path("../../R/mod_ug.R"), warn = FALSE), collapse = "\n")
  for (cle in c("ug_info_groupe", "ug_info_gestion", "ug_info_vocation", "ug_info_perte")) {
    # une fois a la creation de l'UI, une fois dans la mise a jour du libelle
    expect_gte(lengths(regmatches(src, gregexpr(paste0('"', cle, '"'), src, fixed = TRUE))), 2L)
  }
  expect_equal(lengths(regmatches(src, gregexpr("update(Select|Numeric)Input\\(", src))) >= 4L, TRUE)
  expect_match(as.character(nemetonshiny:::.ug_table_entete("a", list(a = "ug_info_perte"),
                                                           nemetonshiny:::get_i18n("fr"))),
               "onkeydown", fixed = TRUE)
  # L'unite est dite, avec l'exemple.
  expect_match(nemetonshiny:::get_i18n("fr")$t("ug_info_perte"), "1 = 1 %", fixed = TRUE)
  expect_match(nemetonshiny:::get_i18n("en")$t("ug_info_perte"), "1 = 1 %", fixed = TRUE)
})
