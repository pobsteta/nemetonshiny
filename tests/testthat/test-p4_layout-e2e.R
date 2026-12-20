# Mission 306 (reprise 1) : le rendement net ne s'ecrase pas quand le plan apparait.
# Mesure en navigateur headless (chromote), vraies cartes p4_synthese_panel() /
# p4_plan_panel() dans un navset_card_tab comme l'onglet reel. Sur origin/main :
# carte du rendement 278 px avant, 35 px apres. Ne contribue pas a covr.

test_that("la carte du rendement garde sa hauteur quand un long plan s'affiche", {
  testthat::skip_if(nzchar(Sys.getenv("CI")), "e2e navigateur : poste local")
  testthat::skip_if_not_installed("chromote")
  testthat::skip_if_not_installed("callr")
  testthat::skip_if(is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)), "pas de Chrome")
  racine <- normalizePath(testthat::test_path("../.."))
  testthat::skip_if_not(file.exists(file.path(racine, "DESCRIPTION")), "sources absentes")
  projet <- .p4_projet_ref(ndp = 3L)
  res <- suppressWarnings(nemetonshiny:::p4_calculer(projet, projet$indicators_sf))
  prep <- nemetonshiny:::p4_plan_preparer(projet, res, "generalist", "fr")
  plan <- nemetonshiny:::p4_plan_finaliser(prep, erreur = "erreur", motif = "erreur")
  plan$actions <- rep(plan$actions, 6L)
  port <- httpuv::randomPort()
  bg <- callr::r_bg(function(root, port, res, plan) {
    suppressMessages(pkgload::load_all(root, quiet = TRUE)); library(shiny)
    i18n <- nemetonshiny:::get_i18n("fr"); ns <- NS("m")
    ui <- bslib::page_fillable(bslib::navset_card_tab(id = "nav",
      bslib::nav_panel("R", value = "rp", fillable = FALSE, uiOutput("syn"), uiOutput("plan"))))
    srv <- function(input, output, session) {
      output$syn <- renderUI(nemetonshiny:::p4_synthese_panel(res, i18n))
      output$plan <- renderUI(nemetonshiny:::p4_plan_panel(
        if (isTRUE(input$go)) plan else NULL, i18n, ns, c(G = "generalist")))
    }
    shiny::runApp(shinyApp(ui, srv), port = port, launch.browser = FALSE)
  }, list(root = racine, port = port, res = res, plan = plan))
  b <- NULL
  on.exit({ if (!is.null(b)) try(b$close(), silent = TRUE); bg$kill() }, add = TRUE)
  b <- chromote::ChromoteSession$new(width = 1000, height = 600)
  js <- function(x) b$Runtime$evaluate(x, returnByValue = TRUE)$result$value
  b$Page$navigate(paste0("http://127.0.0.1:", port))
  for (i in 1:60) { Sys.sleep(1); if (isTRUE(js("!!document.querySelector('#syn .card') && typeof Shiny !== 'undefined'"))) break }
  h <- 'Math.round(document.querySelector("#syn .card").getBoundingClientRect().height)'
  avant <- js(h)
  html_avant <- js('document.getElementById("syn").innerHTML.length')
  js('Shiny.setInputValue("go", true)')
  for (i in 1:20) { Sys.sleep(0.5); if (js('document.querySelectorAll("#plan .card").length') > 0) break }
  Sys.sleep(1)
  apres <- js(h)
  expect_gt(avant, 150)
  expect_equal(apres, avant)
  expect_equal(js('document.getElementById("syn").innerHTML.length'), html_avant)
})
