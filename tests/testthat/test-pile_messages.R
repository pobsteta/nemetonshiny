# Mission 302 : une seule pile en bas a droite pour le panneau de notifications
# Shiny et le toast de tache ; jamais deux ancrages independants au meme coin.

.pile_html <- function() {
  r <- htmltools::renderTags(app_add_external_resources())
  paste(r$html, r$head)
}

test_that("le panneau de notifications Shiny vit DANS la pile unique", {
  html <- .pile_html()
  pos_pile <- regexpr('id="nemeton-pile-messages"', html, fixed = TRUE)
  pos_panneau <- regexpr('id="shiny-notification-panel"', html, fixed = TRUE)
  expect_gt(pos_pile, 0)
  expect_gt(pos_panneau, pos_pile)
  # le panneau suit immediatement l'ouverture de la pile (enfant direct)
  expect_match(html, 'id="nemeton-pile-messages">\\s*<div id="shiny-notification-panel"')
})

test_that("la pile est une colonne flex fixee en bas a droite, panneau non ancre", {
  html <- .pile_html()
  expect_match(html, "#nemeton-pile-messages \\{[^}]*position: fixed[^}]*bottom: 13px[^}]*right: 13px")
  expect_match(html, "#nemeton-pile-messages \\{[^}]*display: flex[^}]*flex-direction: column-reverse")
  expect_match(html, "max-width: calc\\(100vw - 26px\\)")  # pas de debordement mobile
  expect_match(html, "#nemeton-pile-messages #shiny-notification-panel \\{[^}]*position: static !important")
  expect_match(html, "#nemeton-pile-messages \\.nemeton-task-toast \\{ position: static; \\}")
})

test_that("le toast de tache n'est plus ancre en propre au coin (position-fixed)", {
  ui <- as.character(mod_progress_ui("p"))
  expect_match(ui, 'id="p-task_toast" class="nemeton-task-toast"')
  expect_no_match(ui, "position-fixed")
  expect_no_match(ui, "bottom-0 end-0")
})

test_that("le CSS statique ne rancre pas le panneau au coin dans la pile", {
  css <- system.file("app/www/css/custom.css", package = "nemetonshiny")
  if (!nzchar(css)) css <- file.path("inst", "app", "www", "css", "custom.css")
  skip_if_not(file.exists(css))
  txt <- paste(readLines(css, warn = FALSE), collapse = "\n")
  expect_match(txt, "#nemeton-pile-messages #shiny-notification-panel \\{\\s*position: static !important")
})

test_that("custom.js range le toast de tache dans la pile avant de l'afficher", {
  js <- system.file("app/www/js/custom.js", package = "nemetonshiny")
  if (!nzchar(js)) js <- file.path("inst", "app", "www", "js", "custom.js")
  skip_if_not(file.exists(js))
  txt <- paste(readLines(js, warn = FALSE), collapse = "\n")
  expect_match(txt, "getElementById\\('nemeton-pile-messages'\\)")
  expect_match(txt, "pile\\.appendChild\\(wrapper\\)")
})
