# Mission 302 : la pile unique des messages (bas droite). Le non-recouvrement
# lui-meme est MESURE dans un navigateur : test-pile_messages-e2e.R.

test_that("la UI pose la pile unique des messages, vide (Shiny y met son panneau)", {
  r <- htmltools::renderTags(app_add_external_resources())
  expect_match(r$html, '<div id="nemeton-pile-messages"></div>', fixed = TRUE)
})

test_that("le toast de tache n'est plus ancre en propre au coin (position-fixed)", {
  ui <- as.character(mod_progress_ui("p"))
  expect_match(ui, 'id="p-task_toast" class="nemeton-task-toast"')
  expect_no_match(ui, "position-fixed")
  expect_no_match(ui, "bottom-0 end-0")
})
