# Mission 302 : VRAIE mesure du non-recouvrement dans un navigateur (shinytest2).
# Mini-app construite avec la VRAIE UI (`app_add_external_resources()` : pile,
# CSS, custom.js) et le VRAI toast de tache (`mod_progress_ui()`). Le panneau
# de notifications est celui de Shiny, supprime puis recree par Shiny a chaque
# fois que la derniere notification disparait.

test_that("toast de tache et notifications Shiny ne se recouvrent jamais", {
  skip_if_not_installed("shinytest2")
  skip_on_cran()
  www <- system.file("app/www", package = "nemetonshiny")
  skip_if(!nzchar(www), "ressources www introuvables")

  ui <- shiny::fluidPage(
    theme = bslib::bs_theme(version = 5),
    app_add_external_resources(),
    mod_progress_ui("p"),
    htmltools::h3("pile")
  )
  server <- function(input, output, session) {
    shiny::observeEvent(input$toast, {
      session$sendCustomMessage("updateTaskToast", list(
        wrapperId = "p-task_toast", innerId = "p-task_toast_inner",
        textId = "p-task_toast_text", iconId = "p-task_toast_icon",
        visible = TRUE, text = "Initialisation des calculs", type = "initializing",
        duration = 0
      ))
    })
  }
  app_obj <- shiny::shinyApp(ui, server,
    onStart = function() shiny::addResourcePath("www", www))
  app <- tryCatch(
    shinytest2::AppDriver$new(app_obj, name = "pile-messages",
                              load_timeout = 40 * 1000, width = 1000, height = 600),
    error = function(e) NULL)
  skip_if(is.null(app), "AppDriver n'a pas demarre")
  on.exit(app$stop(), add = TRUE)

  # Scenario : une notification affichee puis retiree (Shiny supprime le
  # panneau), puis une nouvelle notification ET le toast de tache.
  app$run_js("Shiny.notifications.show({id:'a', html:'Premiere', duration:null, type:'message'});")
  app$wait_for_js("!!document.querySelector('#shiny-notification-panel .shiny-notification')", timeout = 8000)
  app$run_js("Shiny.notifications.remove('a');")
  app$wait_for_js("!document.getElementById('shiny-notification-panel')", timeout = 8000)
  app$run_js("Shiny.notifications.show({id:'b', html:'Tous les calculs en cours\u2026 sur deux lignes de texte', duration:null, type:'message'});")
  app$run_js("Shiny.notifications.show({id:'c', html:'Seconde', duration:null});")
  app$run_js("Shiny.setInputValue('toast', 1, {priority: 'event'});")
  app$wait_for_js("document.getElementById('p-task_toast').style.display === 'block' && document.querySelectorAll('#shiny-notification-panel .shiny-notification').length === 2", timeout = 8000)

  mesure <- app$get_js("(function(){
    var r = function(e){var b=e.getBoundingClientRect();return {top:b.top,bottom:b.bottom,left:b.left,right:b.right};};
    var pile = document.getElementById('nemeton-pile-messages');
    var panneau = document.getElementById('shiny-notification-panel');
    var toast = document.getElementById('p-task_toast');
    return {panneau_dans_pile: panneau.parentNode === pile, toast_dans_pile: toast.parentNode === pile,
            panneau: r(panneau), toast: r(toast), vw: window.innerWidth};
  })()")

  expect_true(mesure$panneau_dans_pile)
  expect_true(mesure$toast_dans_pile)
  disjoints <- mesure$toast$bottom <= mesure$panneau$top ||
    mesure$panneau$bottom <= mesure$toast$top
  expect_true(disjoints, info = jsonlite::toJSON(mesure, auto_unbox = TRUE))
  # Rien ne sort de l'ecran
  expect_gte(mesure$panneau$left, 0); expect_lte(mesure$panneau$right, mesure$vw)
  expect_gte(mesure$toast$left, 0);   expect_lte(mesure$toast$right, mesure$vw)
})
