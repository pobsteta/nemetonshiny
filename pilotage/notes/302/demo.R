# Capture de la mission 302 avec la VRAIE UI : Rscript demo.R <depot> <sortie.png> [largeur]
# <depot> = racine du paquet (load_all) ; scenario : notification affichee puis
# retiree (Shiny supprime et recree son panneau), puis 2 notifications + toast de tache.
a <- commandArgs(TRUE); depot <- a[1]; out <- a[2]; w <- if (length(a) >= 3) as.integer(a[3]) else 1000L
suppressMessages(pkgload::load_all(depot, quiet = TRUE))
www <- file.path(depot, "inst/app/www")
ui <- shiny::fluidPage(theme = bslib::bs_theme(version = 5),
  app_add_external_resources(), mod_progress_ui("p"), htmltools::h3("Demo"))
server <- function(input, output, session) shiny::observeEvent(input$toast,
  session$sendCustomMessage("updateTaskToast", list(wrapperId = "p-task_toast",
    innerId = "p-task_toast_inner", textId = "p-task_toast_text", iconId = "p-task_toast_icon",
    visible = TRUE, text = "Initialisation des calculs\u2026", type = "initializing", duration = 0)))
app <- shiny::shinyApp(ui, server, onStart = function() shiny::addResourcePath("www", www))
d <- shinytest2::AppDriver$new(app, width = w, height = 600, load_timeout = 40000)
on.exit(d$stop())
d$run_js("Shiny.notifications.show({id:'a',html:'Premiere',duration:null});")
d$wait_for_js("!!document.querySelector('#shiny-notification-panel .shiny-notification')")
d$run_js("Shiny.notifications.remove('a');")
d$wait_for_js("!document.getElementById('shiny-notification-panel')")
d$run_js("Shiny.notifications.show({id:'b',html:'Tous les calculs en cours\u2026',duration:null,type:'message'});Shiny.notifications.show({id:'c',html:'Seconde notification sur deux lignes de texte pour la hauteur.',duration:null});Shiny.setInputValue('toast',1,{priority:'event'});")
d$wait_for_js("document.getElementById('p-task_toast').style.display==='block'&&document.querySelectorAll('#shiny-notification-panel .shiny-notification').length===2")
Sys.sleep(1)
cat(d$get_js("JSON.stringify(['p-task_toast','shiny-notification-panel'].map(function(i){var b=document.getElementById(i).getBoundingClientRect();return [i,b.top,b.bottom]}))"), "\n")
d$get_screenshot(out)
