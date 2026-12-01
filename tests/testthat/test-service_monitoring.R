# Tests for service_monitoring.R (E6.b phase 2 — async ingestion task).
#
# We never spawn a real future worker in tests (helper-fixtures.R
# globally short-circuits promises::future_promise). The only thing
# we can verify here is that the wrapper returns a well-formed
# ExtendedTask and that its public API matches what the module
# expects (invoke / result / status methods).

test_that("run_ingestion_async returns a shiny::ExtendedTask", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("promises")

  task <- nemetonshiny:::run_ingestion_async()

  expect_true(inherits(task, "ExtendedTask"))
  expect_true(is.function(task$invoke))
  expect_true(is.function(task$result))
  expect_true(is.function(task$status))
})

test_that("run_ingestion_async fresh task starts in 'initial' status", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("promises")

  task <- nemetonshiny:::run_ingestion_async()

  # status() is a reactive expression — must be called inside a
  # reactive context. Use isolate() to read the current value.
  current <- shiny::isolate(task$status())
  expect_equal(current, "initial")
})

test_that("run_ingestion_async accepts the expected invoke signature", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("promises")

  task <- nemetonshiny:::run_ingestion_async()

  # The internal function passed to ExtendedTask$new is wrapped — we
  # can't inspect its formals directly, but we can verify the
  # invoke() call doesn't error on the canonical argument set
  # (future_promise is mocked to a NULL resolver in tests, so no
  # worker is spawned).
  expect_silent(task$invoke(
    zone_id   = 1L,
    start     = as.Date("2025-06-01"),
    end       = as.Date("2025-06-30"),
    bands     = c("NDVI", "NBR"),
    max_cloud = 20
  ))
})


# ---- ntfy push channel (E6 — out-of-band FORDEAD progress) -----------

test_that(".ntfy_config returns NULL when no topic is set", {
  withr::with_envvar(c(NEMETON_NTFY_TOPIC = NA), {
    expect_null(nemetonshiny:::.ntfy_config())
  })
})

test_that(".ntfy_config resolves url / topic / token from the env", {
  withr::with_envvar(
    c(NEMETON_NTFY_TOPIC = "forest-alerts",
      NEMETON_NTFY_URL   = "https://ntfy.example.org/",
      NEMETON_NTFY_TOKEN = "tk_secret"),
    {
      cfg <- nemetonshiny:::.ntfy_config()
      expect_type(cfg, "list")
      expect_equal(cfg$topic, "forest-alerts")
      # trailing slash trimmed
      expect_equal(cfg$url, "https://ntfy.example.org")
      expect_equal(cfg$token, "tk_secret")
    }
  )
})

test_that(".ntfy_config defaults the server to ntfy.sh", {
  withr::with_envvar(
    c(NEMETON_NTFY_TOPIC = "t", NEMETON_NTFY_URL = NA,
      NEMETON_NTFY_TOKEN = NA),
    {
      cfg <- nemetonshiny:::.ntfy_config()
      expect_equal(cfg$url, "https://ntfy.sh")
      expect_equal(cfg$token, "")
    }
  )
})

test_that(".ntfy_send is a silent no-op when config is NULL", {
  expect_false(nemetonshiny:::.ntfy_send(NULL, "message"))
})

test_that(".resolve_zone_name returns the DB name when the zone exists", {
  # v0.43.2 — used by FAST / FORDEAD workers to emit ntfy messages
  # with the zone name instead of the integer id.
  testthat::local_mocked_bindings(
    dbGetQuery = function(conn, ...) {
      data.frame(name = "villards", stringsAsFactors = FALSE)
    },
    .package = "DBI"
  )
  expect_identical(
    nemetonshiny:::.resolve_zone_name("fake-con", 1L),
    "villards"
  )
})

test_that(".resolve_zone_name falls back to the id when the zone is missing", {
  testthat::local_mocked_bindings(
    dbGetQuery = function(conn, ...) data.frame(),  # 0 rows
    .package = "DBI"
  )
  expect_identical(
    nemetonshiny:::.resolve_zone_name("fake-con", 42L),
    "42"
  )
})

test_that(".resolve_zone_name falls back to the id when DBI errors", {
  testthat::local_mocked_bindings(
    dbGetQuery = function(conn, ...) stop("driver hiccup"),
    .package = "DBI"
  )
  expect_identical(
    nemetonshiny:::.resolve_zone_name("fake-con", 7L),
    "7"
  )
})

test_that(".resolve_zone_name handles NULL con or NULL zone_id silently", {
  expect_identical(nemetonshiny:::.resolve_zone_name(NULL, 1L),   "1")
  expect_identical(nemetonshiny:::.resolve_zone_name("c", NULL),  "?")
  expect_identical(nemetonshiny:::.resolve_zone_name(NULL, NULL), "?")
})


test_that(".ntfy_send accepts a title argument (defaults to 'Nemeton')", {
  # v0.43.1 fix : the Title HTTP header was hard-coded to
  # "Nemeton FORDEAD", mislabelling FAST notifications. The function
  # now takes a `title` parameter (default neutral); FAST callers pass
  # "Nemeton FAST", FORDEAD callers "Nemeton FORDEAD".
  fn <- nemetonshiny:::.ntfy_send
  expect_true("title" %in% names(formals(fn)))
  expect_equal(eval(formals(fn)$title), "Nemeton")
  # Smoke : passing custom title with NULL cfg is still a no-op
  expect_false(fn(NULL, "msg", title = "Nemeton FAST"))
})

test_that(".format_duration_human formats seconds / minutes / hours", {
  expect_equal(nemetonshiny:::.format_duration_human(45), "45 s")
  expect_equal(nemetonshiny:::.format_duration_human(720), "12 min")
  expect_equal(nemetonshiny:::.format_duration_human(49605), "13 h 46 min")
  expect_equal(nemetonshiny:::.format_duration_human(NA), "?")
  expect_equal(nemetonshiny:::.format_duration_human(NULL), "?")
})

test_that(".parse_fordead_mask_timestamp extracts the embedded stamp", {
  expect_equal(
    nemetonshiny:::.parse_fordead_mask_timestamp(
      "dieback_mask_20260520T221320.tif"),
    "2026-05-20 22:13"
  )
  expect_true(is.na(
    nemetonshiny:::.parse_fordead_mask_timestamp("no_timestamp.tif")))
})


# ---- Piste 2 — FORDEAD state reconciliation from disk ----------------

test_that(".reconcile_fordead_state returns NULL without a persisted mask", {
  expect_null(nemetonshiny:::.reconcile_fordead_state(NULL, 2L))
  expect_null(nemetonshiny:::.reconcile_fordead_state(list(path = NULL), 2L))
  withr::with_tempdir({
    proj <- list(path = getwd())
    expect_null(nemetonshiny:::.reconcile_fordead_state(proj, 2L))
    expect_null(nemetonshiny:::.reconcile_fordead_state(proj, NA_integer_))
  })
})

test_that(".reconcile_fordead_state rebuilds a success result from the mask", {
  withr::with_tempdir({
    proj <- list(path = getwd())
    zdir <- file.path(getwd(), "cache", "layers", "fordead_sen2cor", "zone_3")
    dir.create(zdir, recursive = TRUE)
    file.create(file.path(zdir, "dieback_mask_20260101T080000.tif"))
    Sys.sleep(1.1)
    file.create(file.path(zdir, "dieback_mask_20260520T221320.tif"))

    rec <- nemetonshiny:::.reconcile_fordead_state(proj, 3L)
    expect_type(rec, "list")
    expect_equal(rec$status, "success")
    expect_true(isTRUE(rec$reconciled))
    expect_equal(rec$zone_id, 3L)
    # latest mask (by mtime) wins
    expect_match(rec$mask_path, "20260520T221320")
    expect_equal(rec$mask_timestamp, "2026-05-20 22:13")
    expect_true(is.na(rec$n_alerts_inserted))
  })
})


# ---- FORDEAD progress callback (file writer + ntfy compositing) ------

test_that(".build_fordead_progress_callback writes the JSON progress file", {
  withr::with_tempdir({
    ppath <- file.path(getwd(), "fordead_progress.json")
    cb <- nemetonshiny:::.build_fordead_progress_callback(
      ppath, NULL, get_i18n("fr"))
    expect_true(is.function(cb))
    cb(list(current = "fordead:phase", phase_name = "fit",
            completed = 0L, total = 6L))
    expect_true(file.exists(ppath))
    ev <- jsonlite::fromJSON(readLines(ppath, warn = FALSE))
    expect_equal(ev$current, "fordead:phase")
    expect_equal(ev$phase_name, "fit")
  })
})

test_that(".build_fordead_progress_callback tolerates a NULL progress path", {
  cb <- nemetonshiny:::.build_fordead_progress_callback(
    NULL, NULL, get_i18n("fr"))
  expect_silent(cb(list(current = "fordead:phase", phase_name = "predict")))
  expect_silent(cb(list(current = "fordead:complete")))
})

test_that(".build_fordead_ntfy_callback ne touche pas au fichier de progression", {
  # Sous isolation memoire (nemeton::run_memory_capped), c'est l'ENFANT
  # qui ecrit les fichiers ; le parent ne rejoue que la partie ntfy.
  # Si elle ecrivait aussi, chaque event serait duplique.
  withr::with_tempdir({
    ppath <- file.path(getwd(), "fordead_progress.json")
    cb <- nemetonshiny:::.build_fordead_ntfy_callback(NULL, get_i18n("fr"))
    expect_true(is.function(cb))
    expect_silent(cb(list(current = "fordead:phase", phase_name = "fit")))
    expect_false(file.exists(ppath))
    expect_length(list.files(getwd()), 0L)
  })
})

test_that("l'app ne decide plus du plafond FORDEAD", {
  # `.capped_memory_max()` traduisait NEMETON_MEMORY_MAX pour le passer au
  # coeur. Depuis `nemeton 0.183.0` le coeur lit la variable LUI-MEME, et il
  # porte la politique (50 % de MemTotal, plancher 4 Go). L'app qui traduisait
  # produisait un deuxieme plafond a cote de celui du calcul des indicateurs.
  expect_false(exists(".capped_memory_max", envir = asNamespace("nemetonshiny"),
                      inherits = FALSE))
  f <- testthat::test_path("..", "..", "R", "service_monitoring.R")
  testthat::skip_if_not(file.exists(f), "sources R absentes (package installe)")
  code <- readLines(f, warn = FALSE)
  code <- code[!grepl("^\\s*#", code)]   # les commentaires PARLENT du plafond
  expect_false(any(grepl("memory_max\\s*=", code)))
})

test_that(".capture_worker_envvars transmet NEMETON_MEMORY_MAX au worker", {
  # Le plafond est lu DANS le worker (c'est lui qui lance l'enfant) et
  # les workers sont pre-chauffes : sans ce transfert, la variable serait
  # ignoree en silence.
  withr::with_envvar(c(NEMETON_MEMORY_MAX = "16G"), {
    vars <- nemetonshiny:::.capture_worker_envvars()
    expect_identical(unname(vars[["NEMETON_MEMORY_MAX"]]), "16G")
  })
})

test_that(".build_reconfort_progress_callback writes the JSON progress file", {
  withr::with_tempdir({
    ppath <- file.path(getwd(), "reconfort_progress.json")
    cb <- nemetonshiny:::.build_reconfort_progress_callback(
      ppath, NULL, get_i18n("fr"))
    expect_true(is.function(cb))
    cb(list(current = "reconfort:phase", phase_name = "mapprod",
            completed = 6L, total = 10L))
    expect_true(file.exists(ppath))
    ev <- jsonlite::fromJSON(readLines(ppath, warn = FALSE))
    expect_equal(ev$current, "reconfort:phase")
    expect_equal(ev$phase_name, "mapprod")
  })
})

test_that(".build_reconfort_progress_callback tolerates a NULL progress path", {
  cb <- nemetonshiny:::.build_reconfort_progress_callback(
    NULL, NULL, get_i18n("fr"))
  # ntfy = NULL → phase push is a silent no-op
  expect_silent(cb(list(current = "reconfort:phase", phase_name = "ingest")))
  expect_silent(cb(list(current = "reconfort:complete")))
})


# ---- FAST ingestion progress callback (v0.42.1) ----------------------

test_that(".build_ingest_progress_callback writes the JSON progress file", {
  withr::with_tempdir({
    ppath <- file.path(getwd(), "ingest_progress.json")
    cb <- nemetonshiny:::.build_ingest_progress_callback(
      ppath, NULL, get_i18n("fr"))
    expect_true(is.function(cb))
    cb(list(current = "s2:scene", scene_id = "ABC", obs_date = "2024-05-01",
            completed = 0L, total = 12L))
    expect_true(file.exists(ppath))
    ev <- jsonlite::fromJSON(readLines(ppath, warn = FALSE))
    expect_equal(ev$current, "s2:scene")
    expect_equal(ev$scene_id, "ABC")
  })
})

test_that(".build_ingest_progress_callback tolerates a NULL progress path", {
  cb <- nemetonshiny:::.build_ingest_progress_callback(
    NULL, NULL, get_i18n("fr"))
  expect_silent(cb(list(current = "s2:scene", completed = 1L, total = 2L)))
  expect_silent(cb(list(current = "s2:worker_started")))
})


# ---- v0.42.1 — i18n parity for the new FAST ntfy keys -----------------

test_that("v0.42.1 — ntfy_ingest_* keys exist and have FR + EN", {
  translations <- nemetonshiny:::TRANSLATIONS
  keys <- c("monitoring_ntfy_ingest_start",
            "monitoring_ntfy_ingest_scenes",
            "monitoring_ntfy_ingest_complete",
            "monitoring_ntfy_ingest_error")
  for (key in keys) {
    expect_true(key %in% names(translations),
                info = paste("Missing key:", key))
    expect_true(nzchar(translations[[key]]$fr),
                info = paste("Empty FR for:", key))
    expect_true(nzchar(translations[[key]]$en),
                info = paste("Empty EN for:", key))
  }
})

test_that("v0.42.1 — ntfy_ingest sprintf placeholders are well-formed", {
  i18n <- nemetonshiny:::get_i18n("fr")
  # start : %s (zone id)
  expect_silent(sprintf(i18n$t("monitoring_ntfy_ingest_start"), "42"))
  # scenes : %d (count)
  expect_silent(sprintf(i18n$t("monitoring_ntfy_ingest_scenes"), 26L))
  # v0.70.4 — complete : %d %s (n_scenes, duration). Le `%d
  # observations` a été retiré (toujours 0 depuis nemeton@v0.58.0,
  # mention déjà retirée du toast UI en v0.53.1).
  expect_silent(sprintf(i18n$t("monitoring_ntfy_ingest_complete"),
                        26L, "3 min"))
  # error : %s (message)
  expect_silent(sprintf(i18n$t("monitoring_ntfy_ingest_error"),
                        "STAC 504"))
})

# ============================================================
# v0.55.0 — pré-calcul natif côté cœur (spec 018 nemeton@v0.61.0)
# ============================================================
#
# Les 4 tests précédents qui mockaient `.prewarm_fast_alerts()` ont
# été retirés : le helper app est supprimé en v0.55.0 (la logique
# est désormais dans `nemeton::ingest_sentinel2_timeseries()` via
# les params `prewarm_alerts` + `prewarm_mask_cache_dir`).
#
# Ce qu'on teste côté app maintenant :
# 1. Le helper `.fast_alert_cache_dir()` renvoie le bon chemin
#    canonique (cohérence hash D6 entre invoke + lecture).
# 2. Les clés i18n du toast `fast_prewarm_*` ont les bons
#    placeholders sprintf.

test_that("v0.55.0 — .fast_alert_cache_dir renvoie le chemin canonique", {
  expect_equal(
    nemetonshiny:::.fast_alert_cache_dir("/tmp/proj", "sen2cor"),
    file.path("/tmp/proj", "cache", "layers", "fast_alert_sen2cor")
  )
  expect_equal(
    nemetonshiny:::.fast_alert_cache_dir("/tmp/proj", "theia"),
    file.path("/tmp/proj", "cache", "layers", "fast_alert_theia")
  )
  expect_null(nemetonshiny:::.fast_alert_cache_dir(NULL, "theia"))
  expect_null(nemetonshiny:::.fast_alert_cache_dir("", "theia"))
})

test_that("v0.55.0 — clés i18n fast_prewarm_* ont les bons placeholders sprintf", {
  i18n_fr <- nemetonshiny:::get_i18n("fr")
  i18n_en <- nemetonshiny:::get_i18n("en")
  # running / done / failed : 2 placeholders %s (index, mode_label)
  for (key in c("fast_prewarm_running", "fast_prewarm_done",
                "fast_prewarm_failed")) {
    expect_silent(sprintf(i18n_fr$t(key), "NDVI", "Fréquence"))
    expect_silent(sprintf(i18n_en$t(key), "NDVI", "Frequency"))
  }
  # cancelled : pas de placeholder
  expect_silent(i18n_fr$t("fast_prewarm_cancelled"))
  expect_silent(i18n_en$t("fast_prewarm_cancelled"))
})

test_that("v0.55.0 — mode → libellé i18n : count = Fréquence, rolling = Intensité", {
  i18n_fr <- nemetonshiny:::get_i18n("fr")
  i18n_en <- nemetonshiny:::get_i18n("en")
  expect_equal(i18n_fr$t("fast_mode_frequence"), "Fréquence")
  expect_equal(i18n_fr$t("fast_mode_intensite"), "Intensité")
  expect_equal(i18n_en$t("fast_mode_frequence"), "Frequency")
  expect_equal(i18n_en$t("fast_mode_intensite"), "Intensity")
  # Toast assemblé : « Carte NBR Intensité prête. »
  msg_fr <- sprintf(i18n_fr$t("fast_prewarm_done"),
                    "NBR", i18n_fr$t("fast_mode_intensite"))
  expect_equal(msg_fr, "Carte NBR Intensité prête.")
  msg_en <- sprintf(i18n_en$t("fast_prewarm_done"),
                    "NBR", i18n_en$t("fast_mode_intensite"))
  expect_equal(msg_en, "NBR Intensity map ready.")
})

# ============================================================
# v0.57.0 — Mask 0-4 (quartiles, spec 017 D2)
# ============================================================

test_that("v0.57.0 — .fast_alert_mask_cache_dir renvoie le chemin canonique", {
  expect_equal(
    nemetonshiny:::.fast_alert_mask_cache_dir("/tmp/proj", "theia"),
    file.path("/tmp/proj", "cache", "layers", "fast_alert_mask_theia")
  )
  expect_null(nemetonshiny:::.fast_alert_mask_cache_dir(NULL, "theia"))
  expect_null(nemetonshiny:::.fast_alert_mask_cache_dir("", "theia"))
  # Distinct du chemin du raster continu (cache D6).
  expect_false(identical(
    nemetonshiny:::.fast_alert_mask_cache_dir("/tmp/proj", "theia"),
    nemetonshiny:::.fast_alert_cache_dir("/tmp/proj", "theia")
  ))
})

test_that("v0.57.0 — clés i18n fast_alert_class_* + legend title (FR/EN)", {
  i18n_fr <- nemetonshiny:::get_i18n("fr")
  i18n_en <- nemetonshiny:::get_i18n("en")
  # 4 classes 1-4 (la classe 0 sain est transparente, pas de libellé).
  for (k in 1:4) {
    key <- sprintf("fast_alert_class_%d", k)
    expect_true(nzchar(i18n_fr$t(key)), info = paste("FR:", key))
    expect_true(nzchar(i18n_en$t(key)), info = paste("EN:", key))
  }
  # Titre de la légende.
  expect_true(nzchar(i18n_fr$t("fast_alert_legend_title")))
  expect_true(nzchar(i18n_en$t("fast_alert_legend_title")))
  # Cohérence du formatage : "<niveau> — <libellé>"
  expect_match(i18n_fr$t("fast_alert_class_4"), "4")
  expect_match(i18n_fr$t("fast_alert_class_1"), "Faible")
})

# ============================================================
# v0.60.0 — `parallel = TRUE` en dur pour compute_fast_alert_mask
# ============================================================
# Le checkbox UI « Mode rapide (multi-cœur) » introduit en v0.58.0
# (TODO #4) est retiré : le cœur fait déjà un fallback séquentiel
# silencieux si `furrr` est absent, donc l'opt-in n'apportait pas
# de garantie supplémentaire à l'utilisateur. Désormais
# `parallel = TRUE` est passé en dur dans le wiring app.

test_that("v0.60.0 — clé i18n fast_alerts_parallel_label retirée", {
  i18n_fr <- nemetonshiny:::get_i18n("fr")
  # Une clé absente retourne son propre nom + warning (fallback
  # de l'helper). On vérifie les deux pour signaler une éventuelle
  # ré-introduction accidentelle de la clé.
  expect_warning(
    res <- i18n_fr$t("fast_alerts_parallel_label"),
    "Translation key not found"
  )
  expect_identical(res, "fast_alerts_parallel_label")
})

# ============================================================
# v0.59.0 — Modal diagnostic pixel CRSWIR FORDEAD (TODO #3)
# ============================================================

test_that("v0.59.0 — clés i18n FORDEAD pixel modal (FR/EN)", {
  i18n_fr <- nemetonshiny:::get_i18n("fr")
  i18n_en <- nemetonshiny:::get_i18n("en")
  keys <- c(
    "monitoring_fordead_pixel_modal_title_fmt",
    "monitoring_fordead_pixel_observed",
    "monitoring_fordead_pixel_predicted",
    "monitoring_fordead_pixel_first_anomaly",
    "monitoring_fordead_pixel_yaxis",
    "monitoring_fordead_pixel_no_data"
  )
  for (k in keys) {
    expect_true(nzchar(i18n_fr$t(k)), info = paste("FR", k))
    expect_true(nzchar(i18n_en$t(k)), info = paste("EN", k))
    expect_false(identical(i18n_fr$t(k), k), info = paste("FR resolved", k))
    expect_false(identical(i18n_en$t(k), k), info = paste("EN resolved", k))
  }
  # sprintf format string is callable
  expect_match(
    sprintf(i18n_fr$t("monitoring_fordead_pixel_modal_title_fmt"),
            46.71, 6.42),
    "46\\.71000.*6\\.42000"
  )
})

test_that("v0.59.0 — signature read_fordead_pixel_series compatible app", {
  skip_if_not_installed("nemeton")
  # Sanity check : la fonction cœur consommée par mod_monitoring_fordead_map
  # expose bien les arguments nommés que l'app passe (con, zone_id, xy,
  # crs, run_id, cache_dir).
  expect_true(exists("read_fordead_pixel_series",
                     envir = asNamespace("nemeton")))
  f <- get("read_fordead_pixel_series", envir = asNamespace("nemeton"))
  expected <- c("con", "zone_id", "xy", "crs", "run_id", "cache_dir")
  expect_true(all(expected %in% names(formals(f))))
})

# --- spec 008 §4 — rendre la memoire d'un worker persistant ------------------

test_that(".release_worker_memory vide la frame SANS abimer la valeur de retour", {
  # Le piege : on.exit() tourne pendant que la frame vit encore. Si le helper
  # cassait la valeur deja calculee, la tache renverrait n'importe quoi.
  f <- function() {
    on.exit(nemetonshiny:::.release_worker_memory(), add = TRUE)
    gros <- runif(1e5)
    autre <- list(a = 1, b = "x")
    list(n = length(gros), tag = autre$b)   # valeur calculee AVANT le on.exit
  }
  expect_identical(f(), list(n = 100000L, tag = "x"))
})

test_that(".release_worker_memory supprime bien les liaisons de la frame ciblee", {
  env <- new.env(parent = emptyenv())
  assign("gros", runif(1e5), envir = env)
  assign(".cache", 1L, envir = env)          # all.names = TRUE => les points aussi
  expect_length(ls(env, all.names = TRUE), 2L)

  nemetonshiny:::.release_worker_memory(env)
  expect_length(ls(env, all.names = TRUE), 0L)
})

test_that(".release_worker_memory ne leve jamais (un worker ne doit pas mourir du nettoyage)", {
  expect_silent(nemetonshiny:::.release_worker_memory(emptyenv()))
  expect_null(nemetonshiny:::.release_worker_memory(baseenv()))
})

test_that("NEMETON_SCRATCH_DIR atteint le worker (le run tourne LA-BAS)", {
  # Les workers sont pre-chauffes au demarrage : ils figent leur environnement.
  # Une variable posee ensuite ne les atteint QUE si elle est capturee ici.
  # Sans ca, nemeton::scratch_dir() retomberait sur tempdir() dans le worker —
  # parfois un tmpfs (= RAM), ce qui annulerait le streaming sur disque.
  withr::with_envvar(c(NEMETON_SCRATCH_DIR = "/data/scratch"), {
    captured <- nemetonshiny:::.capture_worker_envvars()
    expect_identical(unname(captured[["NEMETON_SCRATCH_DIR"]]), "/data/scratch")
  })
  # Non definie => absente du snapshot (pas de "" qui ecraserait le defaut coeur).
  withr::with_envvar(c(NEMETON_SCRATCH_DIR = NA), {
    captured <- nemetonshiny:::.capture_worker_envvars()
    expect_false("NEMETON_SCRATCH_DIR" %in% names(captured))
  })
})


# ---------------------------------------------------------------------------
# Ordre des handlers `on.exit` dans les workers (run Couchey du 2026-08-31)
# ---------------------------------------------------------------------------

test_that("un handler enregistre APRES la liberation ne voit plus les locales", {
  # Le mecanisme du defaut, isole. Les handlers `on.exit` s'executent dans
  # l'ORDRE D'ENREGISTREMENT, et `.release_worker_memory()` fait
  # `rm(list = ls(envir = env), envir = env)` sur la frame du worker. Un
  # handler enregistre apres elle s'evalue donc sur une frame VIDE.
  #
  # Piege qui a fausse la premiere reproduction : si le handler n'UTILISE pas
  # la locale, l'evaluation paresseuse ne la force jamais et rien ne casse.
  # `force()` ci-dessous est donc essentiel - sans lui le test passerait sur
  # le code fautif.
  utilise <- function(x) { force(x); "ferme" }

  fautif <- function() {
    on.exit(nemetonshiny:::.release_worker_memory(), add = TRUE)
    con <- "CONNEXION"
    on.exit(utilise(con), add = TRUE)
    "corps termine"
  }
  expect_error(fautif(), "con")

  correct <- function() {
    on.exit(nemetonshiny:::.release_worker_memory(), add = TRUE)
    con <- "CONNEXION"
    on.exit(utilise(con), add = TRUE, after = FALSE)
    "corps termine"
  }
  expect_identical(correct(), "corps termine")
})

test_that("les fermetures des trois workers passent devant la liberation", {
  # Garde de source : le defaut est TEMPOREL (la liaison est detruite entre
  # l'enregistrement du handler et son evaluation), pas lexical - aucune
  # analyse statique de liaison ne le voit, et aucun `testServer` ne rejoue
  # un worker `future`. D'ou un test qui lit le fichier.
  f <- testthat::test_path("..", "..", "R", "service_monitoring.R")
  testthat::skip_if_not(file.exists(f), "sources R absentes")
  code <- readLines(f, warn = FALSE)
  code <- code[!grepl("^\\s*#", code)]

  fermetures <- grep("on\\.exit\\(close_monitoring_db_connection\\(con\\)",
                     code, value = TRUE)
  expect_length(fermetures, 3L)                       # FAST, FORDEAD, RECONFORT
  expect_true(all(grepl("after\\s*=\\s*FALSE", fermetures)))

  # La liberation, elle, reste enregistree EN TETE de chaque corps : la
  # deplacer en fin la retirerait des chemins d'echec precoce, ou rendre la
  # memoire compte le plus.
  expect_length(grep("on\\.exit\\(\\.release_worker_memory\\(\\)", code), 3L)
})


# ---------------------------------------------------------------------------
# RECONFORT en enfant plafonne (OOM Couchey du 2026-09-01)
# ---------------------------------------------------------------------------

test_that(".build_reconfort_ntfy_callback ne touche pas au fichier de progression", {
  # Meme raison que pour FORDEAD : sous `run_memory_capped()` c'est l'ENFANT
  # qui ecrit les fichiers. Un parent qui ecrirait aussi doublerait chaque
  # ligne NDJSON - le piege du callback composite, deja paye une fois.
  withr::with_tempdir({
    cb <- nemetonshiny:::.build_reconfort_ntfy_callback(NULL, get_i18n("fr"))
    expect_true(is.function(cb))
    expect_silent(cb(list(current = "reconfort:phase", phase_name = "ingest")))
    expect_length(list.files(getwd()), 0L)
  })
})

test_that("la dedup de phase RECONFORT vit cote PARENT, donc survit a l'enfant", {
  # L'etat `last_phase` est dans la closure du parent : si l'enfant plafonne
  # meurt et redemarre, la phase deja notifiee ne repart pas en push.
  cb <- nemetonshiny:::.build_reconfort_ntfy_callback(NULL, get_i18n("fr"))
  expect_silent(cb(list(current = "reconfort:phase", phase_name = "ingest")))
  expect_silent(cb(list(current = "reconfort:phase", phase_name = "ingest")))
  # Un evenement d'un autre type ne doit pas non plus lever.
  expect_silent(cb(list(current = "reconfort:ingest_item", step = "crop")))
})

test_that("RECONFORT tourne en enfant plafonne, comme FORDEAD", {
  # Le 2026-09-01 sur Couchey, `systemd-oomd` a tue le SCOPE ENTIER (9
  # processus) pendant l'item 82/203 de l'ingestion - pression a 56,87 % sur
  # user@1000.service, scope a 14,5 Go. Aucun evenement d'erreur : le worker
  # n'a pas leve, il a ete tue.
  #
  # Le cœur ne plafonnait QUE le sous-processus Python, au motif que c'est lui
  # le gourmand. Mais la boucle d'ingestion des 203 scenes est du R pur et le
  # run est mort AVANT d'atteindre Python.
  #
  # Test de source : aucun `testServer` ne rejoue un worker `future`, et
  # verifier la vraie mise en cgroup demanderait systemd + des heures de run.
  f <- testthat::test_path("..", "..", "R", "service_monitoring.R")
  testthat::skip_if_not(file.exists(f), "sources R absentes")
  code <- readLines(f, warn = FALSE)
  code <- code[!grepl("^\\s*#", code)]
  src  <- paste(code, collapse = "\n")

  # Le moteur n'est plus appele en direct dans le worker.
  expect_false(grepl("nemeton::run_reconfort_dieback\\(", src))
  # Il passe par le meme mecanisme que FORDEAD. v0.143.16 : l'appel direct a
  # `nemeton::run_memory_capped()` est remplace par `.run_capped()`, le
  # passe-plat qui retire `log_path` sur un coeur < 0.195.0. La propriete
  # verrouillee est inchangee - le moteur tourne dans un enfant plafonne - mais
  # la surface a bouge, donc le motif aussi.
  expect_true(grepl('\\.run_capped\\(\\s*\n?\\s*fun = "run_reconfort_dieback"', src))
  expect_true(grepl('\\.run_capped\\(\\s*\n?\\s*fun = "run_fordead_dieback"', src))
  # Et les deux passent bien un log d'enfant : c'est ce qui manquait le 03/09.
  expect_length(grep("log_path = child_log", code), 2L)   # FORDEAD + RECONFORT
  # Et c'est la moitie ntfy qui est rejouee, pas le composite : sinon chaque
  # ligne NDJSON serait ecrite deux fois.
  expect_length(grep("progress_callback = ntfy_cb", code), 2L)  # FORDEAD + RECONFORT
})

# ---------------------------------------------------------------------------
# Log de l'enfant plafonne (v0.143.16)
# ---------------------------------------------------------------------------
# Le NDJSON dit JUSQU'OU un run est alle, le log de l'enfant dit POURQUOI il
# s'est arrete. Sans `log_path`, la sortie part dans le `/dev/null` du worker
# `future` - un run de 20 h peut echouer sans laisser un mot (Couchey, 03/09).

test_that(".child_log_path pose un nom stable et cree le repertoire au besoin", {
  withr::with_tempdir({
    p <- nemetonshiny:::.child_log_path(file.path(getwd(), "data"), "reconfort")
    expect_true(dir.exists("data"))
    expect_identical(basename(p), "reconfort_child.log")
    # Rien n'est cree tant que l'enfant n'a pas ecrit : on rend un CHEMIN.
    expect_false(file.exists(p))
  })
})

test_that(".child_log_path fait tourner le log du run precedent", {
  withr::with_tempdir({
    dir.create("data")
    writeLines("trace du run precedent", "data/reconfort_child.log")

    p <- nemetonshiny:::.child_log_path(file.path(getwd(), "data"), "reconfort")

    # Le coeur CONSERVE le fichier meme en cas de succes : sans rotation, le run
    # suivant ecraserait la trace du precedent.
    expect_false(file.exists(p))
    prev <- Sys.glob("data/reconfort_child.log.prev-*")
    expect_length(prev, 1L)
    expect_identical(readLines(prev), "trace du run precedent")
  })
})

test_that(".child_log_path borne les rotations a cinq", {
  withr::with_tempdir({
    dir.create("data")
    for (i in 1:7) {
      writeLines("v", sprintf("data/reconfort_child.log.prev-2026090%d-120000", i))
    }
    writeLines("courant", "data/reconfort_child.log")

    nemetonshiny:::.child_log_path(file.path(getwd(), "data"), "reconfort")

    restantes <- sort(Sys.glob("data/reconfort_child.log.prev-*"))
    expect_length(restantes, 5L)
    # La rotation vient d'en ajouter une (datee d'aujourd'hui) : ce sont les
    # cinq plus recentes qui restent, les deux plus vieilles ont saute.
    expect_false(any(grepl("-20260901-|-20260902-", restantes)))
  })
})

test_that(".child_log_path rend NULL sur une entree inexploitable", {
  # Chemin projet non resolu : mieux vaut pas de log qu'un repertoire parasite.
  expect_null(nemetonshiny:::.child_log_path(NULL, "reconfort"))
  expect_null(nemetonshiny:::.child_log_path("", "reconfort"))
  expect_null(nemetonshiny:::.child_log_path(NA_character_, "reconfort"))
})

test_that(".run_capped retire log_path quand le coeur ne le connait pas", {
  vus <- NULL
  # Coeur ANCIEN : la signature ignore `log_path`. Le passer quand meme
  # leverait « unused argument » et casserait un chemin qui marchait.
  testthat::local_mocked_bindings(
    run_memory_capped = function(fun, args = list(), ...) {
      vus <<- names(list(fun = fun, args = args, ...))
      "ok"
    },
    .package = "nemeton"
  )
  testthat::local_mocked_bindings(.capped_accepts_log_path = function() FALSE)

  res <- nemetonshiny:::.run_capped(fun = "f", args = list(),
                                   log_path = "/tmp/x.log")
  expect_identical(res, "ok")
  expect_false("log_path" %in% vus)
})

test_that(".run_capped transmet log_path quand le coeur le connait", {
  vus <- NULL
  testthat::local_mocked_bindings(
    run_memory_capped = function(fun, args = list(), ...) {
      vus <<- list(...)
      "ok"
    },
    .package = "nemeton"
  )
  testthat::local_mocked_bindings(.capped_accepts_log_path = function() TRUE)

  nemetonshiny:::.run_capped(fun = "f", args = list(), log_path = "/tmp/x.log")
  expect_identical(vus$log_path, "/tmp/x.log")
})
