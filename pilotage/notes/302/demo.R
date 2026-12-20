args <- commandArgs(TRUE); mode <- args[1]; out <- args[2]
suppressMessages(pkgload::load_all(".", quiet = TRUE))
shiny::addResourcePath("www", "inst/app/www")
css_inline <- if (mode == "apres") {
  paste(readLines("/tmp/m302/pile.css"), collapse = "\n")
} else "#shiny-notification-panel { bottom: 13px; right: 13px; }"
toast <- mod_progress_ui("p")
if (mode == "avant") toast <- gsub('class="nemeton-task-toast"', 'class="position-fixed bottom-0 end-0 p-3"', as.character(toast)) |> htmltools::HTML()
pile <- if (mode == "apres") htmltools::div(id = "nemeton-pile-messages", htmltools::div(id = "shiny-notification-panel"))
ui <- shiny::fluidPage(theme = bslib::bs_theme(version = 5),
  htmltools::tags$head(htmltools::tags$style(htmltools::HTML(css_inline)),
    htmltools::tags$link(rel="stylesheet", href="www/css/custom.css"),
    ),
  pile, toast, htmltools::h3("Demo"), htmltools::tags$script(src="www/js/custom.js"), htmltools::tags$script("$(document).on('shiny:connected',function(){setTimeout(function(){Shiny.setInputValue('go',1)},800)})"))
server <- function(input, output, session) {
  shiny::observeEvent(input$go, {
    shiny::showNotification("Tous les calculs en cours\u2026", duration = NULL, type = "message")
    shiny::showNotification("Seconde notification, plus longue, sur deux lignes de texte pour la hauteur.", duration = NULL)
    session$sendCustomMessage("updateTaskToast", list(wrapperId="p-task_toast", innerId="p-task_toast_inner", textId="p-task_toast_text", iconId="p-task_toast_icon", visible=TRUE, text="Initialisation des calculs\u2026", type="initializing", duration=0))
  })
}
app <- shiny::shinyApp(ui, server, onStart = function() shiny::addResourcePath("www", normalizePath("inst/app/www")))
b <- chromote::ChromoteSession$new(width = if (length(args) >= 3) as.integer(args[3]) else 1000L, height = 600)
port <- httpuv::randomPort()
srv <- callr::r_bg(function(app, port) shiny::runApp(app, port = port, launch.browser = FALSE), list(app = app, port = port))
Sys.sleep(8)
b$Page$navigate(sprintf("http://127.0.0.1:%d", port)); Sys.sleep(4)
b$Emulation$setDeviceMetricsOverride(width = if (length(args) >= 3) as.integer(args[3]) else 1000L, height = 600L, deviceScaleFactor = 1, mobile = FALSE); Sys.sleep(1); png <- b$Page$captureScreenshot(format='png')$data; writeBin(jsonlite::base64_dec(png), out)
r <- b$Runtime$evaluate("JSON.stringify(['task_toast','shiny-notification-panel'].map(function(i){var e=document.getElementById(i==='task_toast'?'p-task_toast':i);var r=e.getBoundingClientRect();return [r.top,r.bottom,r.left,r.right]}))")$result$value
cat(mode, r, b$Runtime$evaluate("JSON.stringify([typeof Shiny, !!document.getElementById('p-task_toast_text'), String(Object.keys(Shiny.shinyapp.customMessageHandlers || {}) ), Object.keys(window).filter(function(k){return /nemeton/i.test(k)})])")$result$value, "\n")
