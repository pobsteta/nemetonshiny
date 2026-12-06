# Mission 189 : un dossier par methode dans cache/layers, migration a l'ouverture.

skip_if_not(exists("s2_migrer_dossiers_methode", asNamespace("nemeton")),
            "nemeton >= 2026.12.5 requis")

# Projet fictif aux noms d'avant la 188, deja range par source (mission 108).
.projet_ancien <- function() {
  p <- withr::local_tempdir(.local_envir = parent.frame())
  L <- file.path(p, "cache", "layers")
  for (d in c("fast_alert_sen2cor", "fast_alert_mask_theia", "fordead_theia",
              "reconfort_sen2cor", "icd_theia", "sentinel2_theia", "reconfort")) {
    dir.create(file.path(L, d), recursive = TRUE)
  }
  writeLines("x", file.path(L, "fordead_theia", "zone_1.txt"))
  writeLines("oso", file.path(L, "reconfort", "oso_broadleaf_zone_1.tif"))
  writeLines("run", file.path(L, "reconfort_sen2cor", "run_meta.json"))
  writeLines("{}", file.path(L, ".migration_source_s2.json"))
  list(p = p, L = L)
}

test_that("un projet aux anciens noms est migre par deplacement, avec journal, sans recalcul", {
  a <- .projet_ancien()
  # Lisible a l'ancien emplacement tant que la migration n'est pas faite.
  expect_identical(nemetonshiny:::.source_s2_dossier_de(a$p, "fordead", "theia"),
                   file.path(a$L, "fordead_theia"))
  res <- nemetonshiny:::.source_s2_migrer_projet(a$p)
  expect_identical(res$etat, "ok")
  expect_identical(nemeton::s2_disposition_methode(a$L), "par_methode")
  expect_true(file.exists(file.path(a$L, "fordead", "theia", "zone_1.txt")))
  expect_true(file.exists(file.path(a$L, "reconfort", "sen2cor", "run_meta.json")))
  expect_true(dir.exists(file.path(a$L, "fast", "alert_sen2cor")))
  expect_true(dir.exists(file.path(a$L, "fast", "alert_mask_theia")))
  expect_true(dir.exists(file.path(a$L, "icd", "theia")))
  # Deplacement : rien ne reste a l'ancien emplacement ; communs et bandes en place.
  expect_false(dir.exists(file.path(a$L, "fordead_theia")))
  expect_true(file.exists(file.path(a$L, "reconfort", "oso_broadleaf_zone_1.tif")))
  expect_true(dir.exists(file.path(a$L, "sentinel2_theia")))
  expect_true(file.exists(file.path(a$L, ".migration_methode_journal.json")))
  # Les chemins de l'app sont les nouveaux.
  d <- nemetonshiny:::.source_s2_dossier_de
  expect_identical(d(a$p, "fordead", "theia"), file.path(a$L, "fordead", "theia"))
  expect_identical(d(a$p, "icd", "theia"), file.path(a$L, "icd", "theia"))
  expect_identical(d(a$p, "reconfort", "sen2cor"), file.path(a$L, "reconfort", "sen2cor"))
  expect_identical(d(a$p, "fast_alert", "sen2cor"), file.path(a$L, "fast", "alert_sen2cor"))
  expect_identical(d(a$p, "fast_alert_mask", "theia"), file.path(a$L, "fast", "alert_mask_theia"))
  expect_identical(d(a$p, "fast", "theia"), file.path(a$L, "sentinel2_theia"))
})

test_that("un projet deja migre : rien n'est refait", {
  a <- .projet_ancien()
  nemetonshiny:::.source_s2_migrer_projet(a$p)
  avant <- sort(list.files(a$L, recursive = TRUE, all.files = TRUE))
  again <- nemetonshiny:::.source_s2_migrer_projet(a$p)
  expect_identical(again$etat, "ok")
  expect_equal(again$n_renomme, 0L)
  expect_identical(sort(list.files(a$L, recursive = TRUE, all.files = TRUE)), avant)
})

test_that("un conflit est signale, rien n'est ecrase, lancements bloques", {
  a <- .projet_ancien()
  dir.create(file.path(a$L, "fordead", "theia"), recursive = TRUE)
  writeLines("nouveau", file.path(a$L, "fordead", "theia", "zone_1.txt"))
  res <- nemetonshiny:::.source_s2_migrer_projet(a$p)
  expect_identical(res$etat, "incomplet")
  expect_gte(res$problemes[["conflit"]], 1L)
  expect_true(nemetonshiny:::.source_s2_lancement_bloque(res))
  expect_identical(readLines(file.path(a$L, "fordead", "theia", "zone_1.txt")), "nouveau")
  expect_identical(readLines(file.path(a$L, "fordead_theia", "zone_1.txt")), "x")
  expect_match(nemetonshiny:::.source_s2_migration_avertissement(res, get_i18n("fr")),
               "conflit", fixed = TRUE)
})

test_that("ICD : le dossier effectif suit la disposition par methode", {
  a <- .projet_ancien()
  nemetonshiny:::.source_s2_migrer_projet(a$p)
  rd <- nemetonshiny:::.icd_result_dir(a$p, "theia")
  expect_identical(rd, file.path(a$L, "icd", "theia"))
  expect_identical(
    nemetonshiny:::.icd_dossier_effectif(rd, list(source_s2 = "sen2cor")),
    file.path(a$L, "icd", "sen2cor"))
})
