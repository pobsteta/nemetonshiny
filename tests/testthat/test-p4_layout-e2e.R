# Mission 306 : VRAIE mesure, dans un navigateur (shinytest2), de la carte
# « Rendement net de la foret » avant / apres un vrai clic sur « Rediger le
# plan par IA ». Vraie `mod_synthesis_ui()` / `mod_synthesis_server()`, projet
# factice, aucune cle d'API : le clic donne le plan degrade du coeur (aucun
# appel IA). Sur l'ancien code des cartes (rempli par bslib) la carte du
# rendement est ecrasee quand le plan s'affiche.

test_that("cliquer sur Rediger le plan par IA ne reduit pas la carte du rendement", {
  skip_if_not_installed("shinytest2")
  withr::local_envvar(c(NOT_CRAN = "true", NEMETON_DB_LOCAL = "1", ANTHROPIC_API_KEY = NA, MISTRAL_API_KEY = NA,
                        NEMETON_MISTRAL_API_KEY = NA, OPENAI_API_KEY = NA, GOOGLE_API_KEY = NA,
                        GEMINI_API_KEY = NA, DEEPSEEK_API_KEY = NA,
                        OLLAMA_BASE_URL = NA, OLLAMA_HOST = NA))
  projet <- .p4_projet_ref(ndp = 3L)
  # Meme conteneur que l'app : page_navbar(fillable = TRUE), onglet « Synthese ».
  ui <- bslib::page_navbar(
    title = "N", theme = nemeton_theme(), fillable = TRUE,
    header = app_add_external_resources(),
    bslib::nav_panel("Synthese", value = "synthese", mod_synthesis_ui("s")))
  # Le serveur tourne dans un autre processus : il y charge le paquet (source en
  # developpement, paquet installe sous R CMD check).
  dev <- tryCatch(if (pkgload::is_dev_package("nemetonshiny")) find.package("nemetonshiny"),
                  error = function(e) NULL)
  cles <- c("ANTHROPIC_API_KEY", "MISTRAL_API_KEY", "NEMETON_MISTRAL_API_KEY", "OPENAI_API_KEY",
            "GOOGLE_API_KEY", "GEMINI_API_KEY", "DEEPSEEK_API_KEY", "OLLAMA_BASE_URL", "OLLAMA_HOST")
  server <- function(input, output, session) {
    # Le .Renviron du projet repose les cles au demarrage du processus fils :
    # on les retire ICI, avant tout clic. Aucun appel IA ne doit partir.
    Sys.unsetenv(cles)
    if (!is.null(dev)) suppressMessages(pkgload::load_all(dev, quiet = TRUE))
    else loadNamespace("nemetonshiny")
    mod_synthesis_server <- getFromNamespace("mod_synthesis_server", "nemetonshiny")
    app_state <- shiny::reactiveValues(current_project = projet, language = "fr",
                                       project_id = "e2e306", current_user = NULL)
    mod_synthesis_server("s", app_state)
  }
  www <- system.file("app/www", package = "nemetonshiny")
  app_obj <- shiny::shinyApp(ui, server,
    onStart = function() if (nzchar(www)) shiny::addResourcePath("www", www))
  app <- tryCatch(
    shinytest2::AppDriver$new(app_obj, name = "p4-layout", load_timeout = 60 * 1000,
                              width = 1000, height = 450),
    error = function(e) NULL)
  skip_if(is.null(app), "AppDriver n'a pas demarre")
  on.exit(app$stop(), add = TRUE)

  app$run_js("var t=document.querySelector('a[data-value=\"rendement_plan\"]'); if (t) t.click();")
  carte <- "document.querySelector('#s-p4_synthese .card')"
  app$wait_for_js(paste0("!!", carte, " && ", carte, ".getBoundingClientRect().height > 0"), timeout = 30000)
  hauteur <- function() app$get_js(paste0("Math.round(", carte, ".getBoundingClientRect().height)"))
  html_p4 <- function() app$get_js("document.getElementById('s-p4_synthese').innerHTML.length")
  avant <- hauteur()
  html_avant <- html_p4()

  # Mission 388 : le plan est dans son sous-onglet, le rendement dans l'autre.
  app$run_js("document.querySelector('a[data-value=\"plan\"]').click();")
  app$wait_for_js("!!document.querySelector('#s-p4_plan-generer')", timeout = 30000)
  app$run_js("document.getElementById('s-p4_plan-generer').click();")
  app$wait_for_js("!!document.querySelector('#s-p4_plan-generer') && document.querySelectorAll('.card').length > 1 && document.body.innerText.indexOf('Option') >= 0", timeout = 30000)
  app$run_js("document.querySelector('a[data-value=\"rendement\"]').click();")
  Sys.sleep(1)
  apres <- hauteur()

  # Aucune cle : le clic ne lance pas d'appel (pas de toast « appel en cours »).
  expect_false(isTRUE(app$get_js(paste0("document.body.innerText.indexOf(",
    jsonlite::toJSON(nemetonshiny:::get_i18n("fr")$t("p4p_lance"), auto_unbox = TRUE), ") >= 0"))))
  expect_gt(avant, 150)
  expect_gte(apres, avant - 1)
  expect_identical(html_p4(), html_avant)
})
