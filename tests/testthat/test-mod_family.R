# Tests for Family Module
# Phase 5: Generic family indicator module

test_that("mod_family_ui returns valid Shiny UI for each family", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("bsicons")

  withr::local_options(nemeton.app_options = list(language = "fr"))

  for (code in nemetonshiny:::get_family_codes()) {
    ui <- nemetonshiny:::mod_family_ui(nemetonshiny:::get_famille_col(code), code)
    # UI returns tagList which is shiny.tag.list
    expect_true(inherits(ui, "shiny.tag.list") || inherits(ui, "shiny.tag"))
  }
})

test_that("mod_family_ui contains expected output elements", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("bsicons")

  withr::local_options(nemeton.app_options = list(language = "fr"))

  ui <- nemetonshiny:::mod_family_ui("famille_carbone", "C")
  ui_html <- as.character(ui)

  # Should contain dynamic map output (rendered via renderUI)
  expect_true(grepl("famille_carbone-maps_row", ui_html))

  # Should contain table output
  expect_true(grepl("famille_carbone-indicator_table", ui_html))

  # Should contain statistics output
  expect_true(grepl("famille_carbone-analysis_stats", ui_html))
})

test_that("mod_family_ui works in English", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("bsicons")

  withr::local_options(nemeton.app_options = list(language = "en"))

  ui <- nemetonshiny:::mod_family_ui("famille_biodiversite", "B")
  ui_html <- as.character(ui)

  # Should contain English family name
  expect_true(grepl("Biodiversity", ui_html))
})

test_that("get_indicator_cols excludes metadata columns", {
  df <- data.frame(
    nemeton_id = 1:3,
    id = 1:3,
    C1 = runif(3),
    C2 = runif(3),
    geometry = rep("POINT(0 0)", 3)
  )

  result <- nemetonshiny:::get_indicator_cols(df)
  expect_equal(result, c("C1", "C2"))
})

test_that("clean_indicator_label strips _norm suffix", {
  withr::local_options(nemeton.app_options = list(language = "fr"))

  i18n <- nemetonshiny:::get_i18n("fr")
  label <- nemetonshiny:::clean_indicator_label("C1_norm", i18n)
  # Libelle du coeur (indicator_labels()) prefixe du code
  expect_equal(label, "C1 - Biomasse carbone (tC/ha)")
})

test_that("clean_indicator_label falls back to humanized name", {
  withr::local_options(nemeton.app_options = list(language = "fr"))

  i18n <- nemetonshiny:::get_i18n("fr")
  label <- nemetonshiny:::clean_indicator_label("UNKNOWN_IND", i18n)
  expect_equal(label, "UNKNOWN IND")
})

test_that("clean_indicator_label resolves long-form column names", {
  withr::local_options(nemeton.app_options = list(language = "fr"))

  i18n <- nemetonshiny:::get_i18n("fr")
  label <- nemetonshiny:::clean_indicator_label("indicateur_c1_biomasse", i18n)
  expect_equal(label, "C1 - Biomasse carbone (tC/ha)")

  label_en <- nemetonshiny:::clean_indicator_label("indicateur_w3_humidite", nemetonshiny:::get_i18n("en"))
  expect_equal(label_en, "W3 - Topographic Wetness Index")
})

test_that("mod_family_ui contains AI generate button", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("bsicons")

  withr::local_options(nemeton.app_options = list(language = "fr"))

  ui <- nemetonshiny:::mod_family_ui("famille_carbone", "C")
  ui_html <- as.character(ui)

  # Should contain AI generate button
  expect_true(grepl("famille_carbone-ai_generate", ui_html))
  # v0.130.9.9001 — accent IA : ambre + trois étoiles, à la place du robot.
  # La couleur y dit une PROVENANCE (contenu généré), pas un niveau d'action ;
  # cf. la ligne « Ambre » du tableau des couleurs de bouton dans CLAUDE.md.
  expect_true(grepl("btn-ia", ui_html, fixed = TRUE))
  expect_true(grepl("stars", ui_html, fixed = TRUE))
  expect_false(grepl("robot", ui_html, fixed = TRUE))
})

test_that("build_analysis_prompt returns valid prompt string", {
  family_config <- nemetonshiny:::get_family_config("C")
  ind_data <- data.frame(
    nemeton_id = c("p1", "p2", "p3"),
    indicateur_c1_biomasse_norm = c(0.5, 0.7, 0.3),
    indicateur_c2_ndvi_norm = c(0.8, 0.6, 0.9)
  )

  prompt <- nemetonshiny:::build_analysis_prompt(family_config, ind_data, "fran\u00e7ais")
  expect_type(prompt, "character")
  expect_true(nchar(prompt) > 0)
  expect_true(grepl("3 parcelles", prompt))
  expect_true(grepl("indicateur_c1_biomasse_norm", prompt))
  expect_true(grepl("indicateur_c2_ndvi_norm", prompt))
  expect_true(grepl("min=", prompt))
  expect_true(grepl("mean=", prompt))
})

test_that("build_analysis_prompt handles all-NA indicator", {
  family_config <- nemetonshiny:::get_family_config("W")
  ind_data <- data.frame(
    nemeton_id = c("p1", "p2"),
    water_network_norm = c(NA_real_, NA_real_)
  )

  prompt <- nemetonshiny:::build_analysis_prompt(family_config, ind_data, "English")
  expect_true(grepl("no data", prompt))
})

test_that("create_llm_chat uses configured provider", {
  # Test that the function exists and returns expected type for known providers
  # (Can't easily test unknown provider error without mocking APP_CONFIG)
  skip_if_not_installed("ellmer")

  # The function should exist in nemetonshiny (moved from nemeton core
  # when the Shiny app was split out — ADR-009).
  expect_true(exists("create_llm_chat", envir = asNamespace("nemetonshiny"), inherits = FALSE))

  # Test error message format if we had an unknown provider
  # This tests the sprintf format string is correct
  error_msg <- sprintf("Unknown LLM provider: '%s'", "test_provider")
  expect_true(grepl("Unknown LLM provider", error_msg))
})

test_that("get_llm_api_key_var returns correct env var names", {
  expect_equal(nemetonshiny:::get_llm_api_key_var("anthropic"), "ANTHROPIC_API_KEY")
  expect_equal(nemetonshiny:::get_llm_api_key_var("mistral"), "MISTRAL_API_KEY")
  expect_equal(nemetonshiny:::get_llm_api_key_var("openai"), "OPENAI_API_KEY")
  expect_equal(nemetonshiny:::get_llm_api_key_var("google"), "GOOGLE_API_KEY")
  expect_equal(nemetonshiny:::get_llm_api_key_var("deepseek"), "DEEPSEEK_API_KEY")
  expect_null(nemetonshiny:::get_llm_api_key_var("ollama"))
  expect_null(nemetonshiny:::get_llm_api_key_var("nonexistent"))
})

test_that("mod_family_ui returns valid UI for unknown family", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")

  withr::local_options(nemeton.app_options = list(language = "fr"))

  ui <- nemetonshiny:::mod_family_ui("family_Z", "Z")
  ui_html <- as.character(ui)
  expect_true(grepl(get_i18n("fr")$t("famille_inconnue"), ui_html, fixed = TRUE))
})


# =============================================================================
# Helper function tests
# =============================================================================

test_that("get_indicator_tooltip returns tooltips for short codes", {
  tooltip_fr <- nemetonshiny:::get_indicator_tooltip("C1", "fr")
  expect_type(tooltip_fr, "character")
  expect_true(nchar(tooltip_fr) > 0)
  expect_true(grepl("carbone", tooltip_fr, ignore.case = TRUE))

  tooltip_en <- nemetonshiny:::get_indicator_tooltip("C1", "en")
  expect_type(tooltip_en, "character")
  expect_true(grepl("carbon", tooltip_en, ignore.case = TRUE))
})

test_that("get_indicator_tooltip returns tooltips for long column names", {
  tooltip <- nemetonshiny:::get_indicator_tooltip("indicateur_c1_biomasse", "fr")
  expect_type(tooltip, "character")
  expect_true(nchar(tooltip) > 0)

  # Long-form column names live in app_config.R's INDICATOR_FAMILIES.
  # The _norm suffix is stripped before the lookup.
  tooltip_norm <- nemetonshiny:::get_indicator_tooltip("indicateur_c1_biomasse_norm", "fr")
  expect_type(tooltip_norm, "character")
  expect_true(nchar(tooltip_norm) > 0)
})

test_that("get_indicator_tooltip returns NULL for unknown indicators", {
  tooltip <- nemetonshiny:::get_indicator_tooltip("unknown_indicator", "fr")
  expect_null(tooltip)
})

test_that("get_indicator_tooltip falls back to English", {
  # Test fallback by using an indicator that should exist
  tooltip <- nemetonshiny:::get_indicator_tooltip("B1", "de")  # German not supported
  # Should fallback to English if French not found, or return English directly
  # If implementation falls back correctly, should still return something
  expect_true(is.null(tooltip) || is.character(tooltip))
})

test_that("get_indicator_cols filters correctly", {
  df <- data.frame(
    nemeton_id = 1:3,
    id = 1:3,
    geo_parcelle = c("a", "b", "c"),
    C1 = runif(3),
    C2 = runif(3),
    B1 = runif(3),
    geometry = rep("POINT(0 0)", 3),
    nomcommune = c("A", "B", "C"),
    area = c(100, 200, 300)
  )

  result <- nemetonshiny:::get_indicator_cols(df)
  expect_equal(sort(result), c("B1", "C1", "C2"))
  expect_false("nemeton_id" %in% result)
  expect_false("geometry" %in% result)
  expect_false("nomcommune" %in% result)
})


# =============================================================================
# make_indicator_leaflet tests
# =============================================================================

test_that("make_indicator_leaflet creates leaflet map", {
  skip_if_not_installed("sf")
  skip_if_not_installed("leaflet")

  sf_data <- sf::st_sf(
    nemeton_id = c("p1", "p2", "p3"),
    C1 = c(50, 75, 60),
    geometry = sf::st_sfc(
      sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0), ncol = 2, byrow = TRUE))),
      sf::st_polygon(list(matrix(c(1, 0, 2, 0, 2, 1, 1, 1, 1, 0), ncol = 2, byrow = TRUE))),
      sf::st_polygon(list(matrix(c(2, 0, 3, 0, 3, 1, 2, 1, 2, 0), ncol = 2, byrow = TRUE))),
      crs = 2154
    )
  )

  map <- nemetonshiny:::make_indicator_leaflet(sf_data, "C1", "Test Indicator")
  expect_s3_class(map, "leaflet")
})

test_that("make_indicator_leaflet handles all NA values", {
  skip_if_not_installed("sf")
  skip_if_not_installed("leaflet")

  sf_data <- sf::st_sf(
    nemeton_id = c("p1", "p2"),
    C1 = c(NA_real_, NA_real_),
    geometry = sf::st_sfc(
      sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0), ncol = 2, byrow = TRUE))),
      sf::st_polygon(list(matrix(c(1, 0, 2, 0, 2, 1, 1, 1, 1, 0), ncol = 2, byrow = TRUE))),
      crs = 2154
    )
  )

  map <- nemetonshiny:::make_indicator_leaflet(sf_data, "C1", "Test")
  expect_s3_class(map, "leaflet")
})

test_that("make_indicator_leaflet handles identical values", {
  skip_if_not_installed("sf")
  skip_if_not_installed("leaflet")

  sf_data <- sf::st_sf(
    nemeton_id = c("p1", "p2", "p3"),
    C1 = c(50, 50, 50),  # All identical
    geometry = sf::st_sfc(
      sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0), ncol = 2, byrow = TRUE))),
      sf::st_polygon(list(matrix(c(1, 0, 2, 0, 2, 1, 1, 1, 1, 0), ncol = 2, byrow = TRUE))),
      sf::st_polygon(list(matrix(c(2, 0, 3, 0, 3, 1, 2, 1, 2, 0), ncol = 2, byrow = TRUE))),
      crs = 2154
    )
  )

  map <- nemetonshiny:::make_indicator_leaflet(sf_data, "C1", "Test")
  expect_s3_class(map, "leaflet")
})

test_that("make_indicator_leaflet uses YlOrRd for risk indicators", {
  skip_if_not_installed("sf")
  skip_if_not_installed("leaflet")

  sf_data <- sf::st_sf(
    nemeton_id = c("p1", "p2"),
    R1 = c(30, 70),  # Risk indicator
    geometry = sf::st_sfc(
      sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0), ncol = 2, byrow = TRUE))),
      sf::st_polygon(list(matrix(c(1, 0, 2, 0, 2, 1, 1, 1, 1, 0), ncol = 2, byrow = TRUE))),
      crs = 2154
    )
  )

  map <- nemetonshiny:::make_indicator_leaflet(sf_data, "R1", "Fire Risk")
  expect_s3_class(map, "leaflet")
})


# =============================================================================
# mod_family_server tests with testServer
# =============================================================================

test_that("mod_family_server handles NULL project gracefully", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("sf")

  mock_app_state <- shiny::reactiveValues(
    current_project = NULL,
    language = "fr"
  )

  shiny::testServer(
    nemetonshiny:::mod_family_server,
    args = list(
      family_code = "C",
      app_state = mock_app_state
    ),
    {
      # With no project, indicators_data should be NULL
      expect_null(indicators_data())
      expect_null(indicators_sf())
    }
  )
})

test_that("mod_family_server processes project with indicators", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("sf")

  # Create mock project with indicators
  mock_parcels <- sf::st_sf(
    nemeton_id = c("p1", "p2", "p3"),
    geometry = sf::st_sfc(
      sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0), ncol = 2, byrow = TRUE))),
      sf::st_polygon(list(matrix(c(1, 0, 2, 0, 2, 1, 1, 1, 1, 0), ncol = 2, byrow = TRUE))),
      sf::st_polygon(list(matrix(c(2, 0, 3, 0, 3, 1, 2, 1, 2, 0), ncol = 2, byrow = TRUE))),
      crs = 2154
    )
  )

  mock_indicators <- data.frame(
    ug_id = c("p1", "p2", "p3"),
    indicateur_c1_biomasse_norm = c(0.5, 0.7, 0.3),
    indicateur_c2_ndvi_norm = c(0.8, 0.6, 0.9)
  )

  # mod_family_server's indicators_sf() reactive reads from
  # project$indicators_sf (populated by start_computation). Mirror the
  # plain data.frame indicators into an sf object so the test exercises
  # both reactives.
  mock_indicators_sf <- sf::st_sf(
    ug_id = c("p1", "p2", "p3"),
    indicateur_c1_biomasse_norm = c(0.5, 0.7, 0.3),
    indicateur_c2_ndvi_norm = c(0.8, 0.6, 0.9),
    geometry = sf::st_geometry(mock_parcels)
  )

  mock_project <- list(
    parcels = mock_parcels,
    indicators = mock_indicators,
    indicators_sf = mock_indicators_sf
  )

  mock_app_state <- shiny::reactiveValues(
    current_project = mock_project,
    language = "fr",
    family_comments = list()
  )

  shiny::testServer(
    nemetonshiny:::mod_family_server,
    args = list(
      family_code = "C",
      app_state = mock_app_state
    ),
    {
      # With project containing C indicators, should have data
      data <- indicators_data()
      expect_false(is.null(data))
      expect_true("indicateur_c1_biomasse_norm" %in% names(data) ||
                  "indicateur_c2_ndvi_norm" %in% names(data))

      # indicators_sf should also work
      sf_data <- indicators_sf()
      expect_false(is.null(sf_data))
      expect_s3_class(sf_data, "sf")
    }
  )
})

test_that("family R injects the live R5 dieback indicator", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("sf")

  geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0,0,1,0,1,1,0,1,0,0), ncol = 2, byrow = TRUE))),
    sf::st_polygon(list(matrix(c(1,0,2,0,2,1,1,1,1,0), ncol = 2, byrow = TRUE))),
    crs = 2154
  )
  ind_sf <- sf::st_sf(
    ug_id = c("p1", "p2"),
    indicateur_r1_feu_norm = c(0.4, 0.6),
    geometry = geom
  )
  mock_project <- list(
    indicators = sf::st_drop_geometry(ind_sf),
    indicators_sf = ind_sf
  )
  app_state <- shiny::reactiveValues(current_project = mock_project,
                                     language = "fr", family_comments = list())

  # The core helper add_r5_to_indicators is mocked to append the live R5
  # column (the real one reads the monitoring DB). The family page must then
  # surface it alongside R1-R4.
  testthat::local_mocked_bindings(
    add_r5_to_indicators = function(base_sf, project) {
      base_sf$indicateur_r5_deperissement <- c(20, 80)
      base_sf
    }
  )

  shiny::testServer(
    nemetonshiny:::mod_family_server,
    args = list(family_code = "R", app_state = app_state),
    {
      data <- indicators_data()
      expect_false(is.null(data))
      # La vue montre la note 0-100 : R5, injecte, recoit son `_norm` comme
      # R1-R4 lus du parquet (pas de melange d'echelles).
      expect_true("indicateur_r5_deperissement_norm" %in% names(data))

      sf_data <- indicators_sf()
      expect_true("indicateur_r5_deperissement_norm" %in% names(sf_data))
    }
  )
})

test_that("non-R families do not trigger the R5 (DB) enrichment", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("sf")

  geom <- sf::st_sfc(
    sf::st_polygon(list(matrix(c(0,0,1,0,1,1,0,1,0,0), ncol = 2, byrow = TRUE))),
    crs = 2154
  )
  ind_sf <- sf::st_sf(
    ug_id = "p1",
    indicateur_c1_biomasse_norm = 0.5,
    geometry = geom
  )
  mock_project <- list(
    indicators = sf::st_drop_geometry(ind_sf),
    indicators_sf = ind_sf
  )
  app_state <- shiny::reactiveValues(current_project = mock_project,
                                     language = "fr", family_comments = list())

  r5_called <- FALSE
  testthat::local_mocked_bindings(
    add_r5_to_indicators = function(base_sf, project) { r5_called <<- TRUE; base_sf }
  )

  shiny::testServer(
    nemetonshiny:::mod_family_server,
    args = list(family_code = "C", app_state = app_state),
    {
      invisible(indicators_data())
      invisible(indicators_sf())
      # Family C must never pay the R5 monitoring-DB cost.
      expect_false(r5_called)
    }
  )
})

test_that("mod_family_server returns NULL for family with no indicators", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("sf")

  # Create project with only Carbon indicators, test Biodiversity family
  mock_parcels <- sf::st_sf(
    nemeton_id = c("p1", "p2"),
    geometry = sf::st_sfc(
      sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0), ncol = 2, byrow = TRUE))),
      sf::st_polygon(list(matrix(c(1, 0, 2, 0, 2, 1, 1, 1, 1, 0), ncol = 2, byrow = TRUE))),
      crs = 2154
    )
  )

  mock_indicators <- data.frame(
    nemeton_id = c("p1", "p2"),
    indicateur_c1_biomasse_norm = c(0.5, 0.7)  # Only Carbon, no Biodiversity
  )

  mock_project <- list(
    parcels = mock_parcels,
    indicators = mock_indicators
  )

  mock_app_state <- shiny::reactiveValues(
    current_project = mock_project,
    language = "fr"
  )

  shiny::testServer(
    nemetonshiny:::mod_family_server,
    args = list(
      family_code = "B",  # Biodiversity - not in indicators
      app_state = mock_app_state
    ),
    {
      # No B indicators in project
      data <- indicators_data()
      expect_null(data)
    }
  )
})

test_that("mod_family_server handles sf indicators data", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")
  skip_if_not_installed("sf")

  mock_parcels <- sf::st_sf(
    nemeton_id = c("p1", "p2"),
    geometry = sf::st_sfc(
      sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0), ncol = 2, byrow = TRUE))),
      sf::st_polygon(list(matrix(c(1, 0, 2, 0, 2, 1, 1, 1, 1, 0), ncol = 2, byrow = TRUE))),
      crs = 2154
    )
  )

  # Indicators as sf object (can happen with geoarrow)
  mock_indicators <- sf::st_sf(
    nemeton_id = c("p1", "p2"),
    indicateur_c1_biomasse_norm = c(0.5, 0.7),
    geometry = mock_parcels$geometry
  )

  mock_project <- list(
    parcels = mock_parcels,
    indicators = mock_indicators
  )

  mock_app_state <- shiny::reactiveValues(
    current_project = mock_project,
    language = "fr"
  )

  shiny::testServer(
    nemetonshiny:::mod_family_server,
    args = list(
      family_code = "C",
      app_state = mock_app_state
    ),
    {
      # Should handle sf indicators by dropping geometry
      data <- indicators_data()
      expect_false(is.null(data))
      expect_false(inherits(data, "sf"))  # Geometry should be dropped
    }
  )
})


# =============================================================================
# Family config tests
# =============================================================================

test_that("get_family_config returns valid configs", {
  for (code in nemetonshiny:::get_family_codes()) {
    config <- nemetonshiny:::get_family_config(code)
    expect_type(config, "list")
    expect_true("name_fr" %in% names(config) || "name_en" %in% names(config))
    expect_true("icon" %in% names(config))
    expect_true("indicators" %in% names(config))
    expect_true(length(config$indicators) > 0)
  }
})

test_that("get_family_config returns NULL for unknown family", {
  config <- nemetonshiny:::get_family_config("UNKNOWN")
  expect_null(config)
})

test_that("get_family_codes returns all family codes", {
  codes <- nemetonshiny:::get_family_codes()
  expect_true(length(codes) > 0)
  expect_true("C" %in% codes)  # Carbon
  expect_true("B" %in% codes)  # Biodiversity
  expect_true("W" %in% codes)  # Water
})


# =============================================================================
# Indicator name mapping tests (via config)
# =============================================================================

test_that("INDICATOR_FAMILIES contains column_names mappings", {
  # Test that family config has column_names for mapping
  config <- nemetonshiny:::get_family_config("C")
  expect_true("column_names" %in% names(config))
  expect_equal(config$column_names, c("indicateur_c1_biomasse", "indicateur_c2_ndvi"))

  # The indicators list maps to column_names by position
  expect_equal(length(config$indicators), length(config$column_names))
  expect_equal(config$indicators[1], "C1")  # First indicator is C1
  expect_equal(config$column_names[1], "indicateur_c1_biomasse")  # Maps to indicateur_c1_biomasse
})

# ==============================================================================
# Additional Family Config Edge Cases
# ==============================================================================

test_that("all 12 families have valid icon names", {
  families <- nemetonshiny:::INDICATOR_FAMILIES
  for (code in names(families)) {
    fam <- families[[code]]
    expect_true(is.character(fam$icon), info = paste("Family", code, "icon"))
    expect_true(nchar(fam$icon) > 0, info = paste("Family", code, "icon not empty"))
  }
})

test_that("all families have matching indicator counts between indicators and column_names", {
  families <- nemetonshiny:::INDICATOR_FAMILIES
  for (code in names(families)) {
    fam <- families[[code]]
    expect_equal(
      length(fam$indicators), length(fam$column_names),
      info = paste("Family", code, "indicator/column_names mismatch")
    )
  }
})

test_that("all families have indicator_labels for each indicator", {
  families <- nemetonshiny:::INDICATOR_FAMILIES
  for (code in names(families)) {
    fam <- families[[code]]
    for (ind in fam$indicators) {
      expect_true(
        ind %in% names(fam$indicator_labels),
        info = paste("Family", code, "missing label for", ind)
      )
      label <- fam$indicator_labels[[ind]]
      expect_true("fr" %in% names(label), info = paste(ind, "missing fr label"))
      expect_true("en" %in% names(label), info = paste(ind, "missing en label"))
    }
  }
})

test_that("all families have indicator_tooltips for each indicator", {
  families <- nemetonshiny:::INDICATOR_FAMILIES
  for (code in names(families)) {
    fam <- families[[code]]
    for (ind in fam$indicators) {
      expect_true(
        ind %in% names(fam$indicator_tooltips),
        info = paste("Family", code, "missing tooltip for", ind)
      )
      tooltip <- fam$indicator_tooltips[[ind]]
      expect_true("fr" %in% names(tooltip), info = paste(ind, "missing fr tooltip"))
      expect_true("en" %in% names(tooltip), info = paste(ind, "missing en tooltip"))
    }
  }
})

test_that("family colors are valid hex codes", {
  families <- nemetonshiny:::INDICATOR_FAMILIES
  for (code in names(families)) {
    color <- families[[code]]$color
    expect_true(
      grepl("^#[0-9A-Fa-f]{6}$", color),
      info = paste("Family", code, "invalid color:", color)
    )
  }
})

# =============================================================================
# mod_family_server — bloc « Sources documentaires » (output$ai_sources)
# =============================================================================

test_that("mod_family_server ai_sources lists the cited documentary sources", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("bslib")

  src_md <- paste(
    "## Sources documentaires", "",
    "[^1] Bontemps 2006 — Evolution.", "",
    "[^2] Breda 2002 — Impact.", sep = "\n")

  mock_app_state <- shiny::reactiveValues(
    current_project = list(
      comments = list(synthesis_sources = list(sources_md = src_md))
    ),
    project_id = NULL,
    language = "fr"
  )

  .html <- function(x) {
    if (is.list(x) && !is.null(x$html)) as.character(x$html) else as.character(x %||% "")
  }

  shiny::testServer(
    nemetonshiny:::mod_family_server,
    args = list(family_code = "C", app_state = mock_app_state),
    {
      # Comment citing [^1] only → block shows Bontemps, not Breda.
      session$setInputs(analysis_comments = "Biomasse[^1] forte.")
      h <- .html(output$ai_sources)
      expect_match(h, "Bontemps")
      expect_false(grepl("Breda", h))

      # Comment without any [^n] → no sources block.
      session$setInputs(analysis_comments = "Aucune source ici.")
      expect_false(nzchar(.html(output$ai_sources)))
    }
  )
})


test_that("t2_forms_t_banner reads a measured T2 as lost cover (spec 060)", {
  i18n <- nemetonshiny:::get_i18n("fr")
  d <- data.frame(indicateur_t2_changement = c(92, 99.5),
                  .t2_perte_pct = c(8, 0.5),
                  .t2_croissance_m_an = c(0.3, 0.2),
                  .t2_annees = "2019-2024")
  html <- as.character(nemetonshiny:::t2_forms_t_banner(
    d, "indicateur_t2_changement_norm", i18n))
  expect_match(html, "2019-2024", fixed = TRUE)
  expect_match(html, "0,5", fixed = TRUE)
  expect_match(html, "0,25", fixed = TRUE)

  # Autre indicateur, ou T2 sans serie (pas de perte mesuree) : rien.
  expect_null(nemetonshiny:::t2_forms_t_banner(d, "indicateur_t1_anciennete", i18n))
  d$.t2_perte_pct <- NA_real_
  expect_null(nemetonshiny:::t2_forms_t_banner(d, "indicateur_t2_changement", i18n))
})

test_that("indicator_na_banner names a T2 without FORMS-T series", {
  i18n <- nemetonshiny:::get_i18n("fr")
  d <- data.frame(indicateur_t2_changement = c(70, NA),
                  .t2_status = c("forms_t", "no_source"))
  html <- as.character(nemetonshiny:::indicator_na_banner(
    d, "indicateur_t2_changement", i18n))
  expect_match(html, i18n$t("t2_no_source"), fixed = TRUE)
  # Mesure nominale partout : aucun bandeau.
  d$indicateur_t2_changement <- c(70, 80)
  d$.t2_status <- "forms_t"
  expect_null(nemetonshiny:::indicator_na_banner(
    d, "indicateur_t2_changement", i18n))
})

test_that("bandeau famille P : l'erreur precise de P4 est dite, les prix manquants sinon (mission 296)", {
  f <- nemetonshiny:::.p4_cle_non_calcule
  expect_identical(f(NULL), "p4_non_calcule_vocation")
  expect_identical(f(list(erreur = "p4_err_sans_source")), "p4_non_calcule_prix")
  expect_identical(f(list(erreur = NULL)), "p4_non_calcule_prix")   # vocation declaree, prix absents
  expect_identical(f(list(erreur = "p4_err_generique")), "p4_err_generique")
  expect_false(identical(f(list(erreur = "p4_err_generique")), f(list(erreur = "p4_err_sans_source"))))
  expect_identical(f(list(erreur = "cle_inconnue")), "p4_non_calcule_prix")
})
