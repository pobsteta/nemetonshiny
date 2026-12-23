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

# --- Reprise de la relecture ---------------------------------------------------

test_that("le journal lisible de la 109 est preserve, puis complete a chaque ouverture", {
  a <- .projet_ancien()
  f <- file.path(a$p, nemetonshiny:::S2_JOURNAL_MIGRATION)
  ancien <- data.frame(dossier = "sentinel2", de = "/L/sentinel2", vers = "/L/sentinel2_theia",
                       source = "theia", action = "renomme", detail = NA_character_)
  jsonlite::write_json(ancien, f, pretty = TRUE, na = "null", auto_unbox = TRUE)
  res <- nemetonshiny:::.source_s2_migrer_projet(a$p)
  expect_identical(res$etat, "ok")
  j1 <- jsonlite::read_json(f, simplifyVector = TRUE)
  expect_identical(j1$de[1], "/L/sentinel2")       # la ligne de la 109 reste, en tete
  expect_gt(nrow(j1), 1L)                           # celles de cette ouverture s'ajoutent
  expect_true(any(grepl("fordead", j1$de)))
  # Une ouverture suivante (rien a faire) ne retire rien.
  nemetonshiny:::.source_s2_migrer_projet(a$p)
  expect_identical(nrow(jsonlite::read_json(f, simplifyVector = TRUE)), nrow(j1))
})

test_that(".icd_dossier_effectif : par methode dans un projet, comme avant ailleurs", {
  f <- nemetonshiny:::.icd_dossier_effectif
  expect_identical(f("/p/cache/layers/icd/theia", list(source_s2 = "sen2cor")),
                   nemeton::s2_dossier_methode("/p/cache/layers", "icd", "sen2cor"))
  # Hors projet : le comportement d'avant.
  expect_identical(f("/res/icd", list(source_s2 = "theia")),
                   nemeton::s2_dossier_source("/res/icd", "theia"))
  expect_identical(f("/data/res/icd_theia", list(source_s2 = "sen2cor")),
                   nemeton::s2_dossier_source("/data/res/icd", "sen2cor"))
  # `icd/zone` n'est pas un dossier de source : jamais reecrit en `icd/<source>`.
  expect_identical(f("/data/icd/zone", list(source_s2 = "theia")),
                   nemeton::s2_dossier_source("/data/icd/zone", "theia"))
})

test_that("mission 193 : la racine RECONFORT vient de nemeton::s2_dossier_methode()", {
  p <- withr::local_tempdir()
  dir.create(file.path(p, "cache", "layers"), recursive = TRUE)
  couches <- nemetonshiny:::.source_s2_couches(p)
  skip_if(is.null(couches), "pas de dossier couches")
  appels <- list()
  testthat::local_mocked_bindings(
    s2_dossier_methode = function(couches, methode, ...) {
      appels[[length(appels) + 1L]] <<- list(couches, methode)
      "/sentinelle/venue-du-coeur"
    },
    .package = "nemeton")
  expect_identical(nemetonshiny:::.reconfort_cache_dir_coeur(p),
                   "/sentinelle/venue-du-coeur")
  expect_identical(appels[[1L]], list(couches, "reconfort"))
})

test_that("projet en lecture seule : migration reportee, message traduit, lecture a l'ancien emplacement", {
  skip_on_os("windows")
  a <- .projet_ancien()
  Sys.chmod(a$L, "0555")
  withr::defer(Sys.chmod(a$L, "0755"))
  skip_if(file.access(a$L, 2L) == 0L, "dossier inscriptible malgre chmod (root ?)")
  res <- nemetonshiny:::.source_s2_migrer_projet(a$p)
  expect_identical(res$etat, "lecture_seule")
  expect_true(nemetonshiny:::.source_s2_lancement_bloque(res))
  expect_match(nemetonshiny:::.source_s2_migration_avertissement(res, get_i18n("fr")),
               "lecture seule", fixed = TRUE)
  expect_match(nemetonshiny:::.source_s2_migration_avertissement(res, get_i18n("en")),
               "Read-only", fixed = TRUE)
  expect_true(dir.exists(file.path(a$L, "fordead_theia")))   # rien deplace
  expect_identical(nemetonshiny:::.source_s2_dossier_de(a$p, "fordead", "theia"),
                   file.path(a$L, "fordead_theia"))
})

test_that("dossier occupe : reporte, puis repris une fois libere", {
  a <- .projet_ancien()
  writeLines("", file.path(a$L, "fordead_theia", "run.tmp"))
  res <- nemetonshiny:::.source_s2_migrer_projet(a$p)
  expect_identical(res$etat, "incomplet")
  expect_gte(res$problemes[["occupe"]], 1L)
  expect_true(dir.exists(file.path(a$L, "fordead_theia")))
  expect_true(nemetonshiny:::.source_s2_lancement_bloque(res))
  unlink(file.path(a$L, "fordead_theia", "run.tmp"))
  res2 <- nemetonshiny:::.source_s2_migrer_projet(a$p)
  expect_identical(res2$etat, "ok")
  expect_true(file.exists(file.path(a$L, "fordead", "theia", "zone_1.txt")))
  expect_false(dir.exists(file.path(a$L, "fordead_theia")))
})

test_that("un conflit nomme le dossier dont l'ancien contenu reste sur le disque", {
  a <- .projet_ancien()
  dir.create(file.path(a$L, "fordead", "theia"), recursive = TRUE)
  writeLines("nouveau", file.path(a$L, "fordead", "theia", "zone_1.txt"))
  res <- nemetonshiny:::.source_s2_migrer_projet(a$p)
  expect_true(any(grepl("fordead_theia", res$conflits)))
  for (lg in c("fr", "en")) {
    w <- nemetonshiny:::.source_s2_migration_avertissement(res, get_i18n(lg))
    expect_match(w, "fordead_theia", fixed = TRUE)
  }
  expect_match(nemetonshiny:::.source_s2_migration_avertissement(res, get_i18n("fr")),
               "reste sur le disque", fixed = TRUE)
})

test_that("le journal de migration n'entre pas dans la cle de l'etape Indicateurs", {
  a <- .projet_ancien()
  dir.create(file.path(a$p, "data")); writeLines("p", file.path(a$p, "data", "parcels.gpkg"))
  k0 <- nemetonshiny:::.cle_etape_indicateurs(a$p, list(sufosat = list(enabled = TRUE)))
  writeLines("[]", file.path(a$p, nemetonshiny:::S2_JOURNAL_MIGRATION))
  expect_identical(nemetonshiny:::.cle_etape_indicateurs(a$p, list(sufosat = list(enabled = TRUE))), k0)
  writeLines("x", file.path(a$L, "nouvelle.gpkg"))   # une vraie couche, elle, compte
  expect_false(identical(nemetonshiny:::.cle_etape_indicateurs(a$p, list(sufosat = list(enabled = TRUE))), k0))
})

test_that("RECONFORT : racine par le coeur ; ICD et RECONFORT lus apres migration", {
  a <- .projet_ancien()
  dir.create(file.path(a$L, "icd_theia", "zone_5"))
  jsonlite::write_json(list(source_s2 = "theia", marque = "icd-ok"),
                       file.path(a$L, "icd_theia", "zone_5", "meta.json"), auto_unbox = TRUE)
  jsonlite::write_json(list(source_s2 = "sen2cor", marque = "rc-ok"),
                       file.path(a$L, "reconfort_sen2cor", "run_meta.json"), auto_unbox = TRUE)
  expect_identical(nemetonshiny:::.reconfort_cache_dir_coeur(a$p),
                   nemeton::s2_dossier_methode(a$L, "reconfort"))
  nemetonshiny:::.source_s2_migrer_projet(a$p)
  expect_false(dir.exists(file.path(a$L, "icd_theia")))
  m <- nemetonshiny:::.source_s2_meta_run(
    "icd", nemetonshiny:::.source_s2_dossier_de(a$p, "icd", "theia"), zone_id = 5)
  expect_identical(m$marque, "icd-ok")
  r <- nemetonshiny:::.source_s2_meta_run(
    "reconfort", nemetonshiny:::.source_s2_dossier_de(a$p, "reconfort", "sen2cor"))
  expect_identical(r$marque, "rc-ok")
})
