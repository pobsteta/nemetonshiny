# Mission 159 - RECONFORT/FORDEAD : le moteur natif est le defaut, ni Python
# ni conda ne sont des prerequis presentes a l'utilisateur.

.cles_reconfort <- c("monitoring_mode_reconfort_help",
                     "monitoring_reconfort_run_unavailable",
                     "monitoring_reconfort_run_cancel_requested")

test_that("aucun texte RECONFORT ne presente conda/IOTA2 comme prerequis du defaut", {
  for (lg in c("fr", "en")) {
    i18n <- nemetonshiny:::get_i18n(lg)
    aide <- i18n$t("monitoring_mode_reconfort_help")
    expect_false(grepl("opt-in|n\u00e9cessite le bundle|requires the conda",
                       aide, ignore.case = TRUE), info = lg)
    expect_match(aide, "natif|native", ignore.case = TRUE, info = lg)
    # la voie IOTA2 reste annoncee comme option
    expect_match(aide, "IOTA", info = lg)
    for (k in .cles_reconfort) {
      expect_true(nzchar(i18n$t(k)), info = paste(lg, k))
    }
    expect_false(grepl("d\u00e9coupe c\u00f4t\u00e9 Python|chunks on the Python side",
                       i18n$t("monitoring_reconfort_run_cancel_requested")),
                 info = lg)
  }
})

test_that("un lancement par defaut ne verifie ni venv fordead ni bundle conda", {
  p <- file.path(testthat::test_path("..", "..", "R"), "service_monitoring.R")
  if (!file.exists(p)) testthat::skip("sources R/ absentes")
  s <- paste(readLines(p, warn = FALSE), collapse = "\n")
  # aucun pre-controle d'environnement Python avant le lancement
  expect_false(grepl("conda_python|py_module_available|virtualenv_exists|python_env",
                     s))
  # le moteur n'est pas impose : le defaut du coeur (natif) s'applique
  expect_false(grepl("moteur\\s*=\\s*\"(iota2|python)\"", s))
})
