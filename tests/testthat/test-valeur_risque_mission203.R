# Mission 203 : Valeur & risque sur un vrai projet (essai terrain)

.html203 <- function(x) as.character(htmltools::as.tags(x))

# --- (1) un seul inventaire : date de calcul lue dans le deflateur du coeur ---

test_that("date de calcul = 31 decembre de la derniere annee du deflateur", {
  testthat::local_mocked_bindings(.vr_coeur = function(nom) {
    if (identical(nom, "lire_deflateur_ipc")) function() data.frame(annee = c(2020L, 2031L, 2025L))
  }, .package = "nemetonshiny")
  expect_equal(.vr_date_calcul(), as.Date("2031-12-31"))
})

test_that("date de calcul : repli sur Sys.Date() si le coeur ne sait pas", {
  testthat::local_mocked_bindings(.vr_coeur = function(nom) NULL, .package = "nemetonshiny")
  expect_equal(.vr_date_calcul(), Sys.Date())
  testthat::local_mocked_bindings(.vr_coeur = function(nom) function() stop("boom"),
                                  .package = "nemetonshiny")
  expect_equal(.vr_date_calcul(), Sys.Date())
})

test_that("coeur reel : l'annee n'est pas codee en dur", {
  skip_if_not(is.function(.vr_coeur("lire_deflateur_ipc")))
  an <- max(.vr_coeur("lire_deflateur_ipc")()$annee)
  expect_equal(.vr_date_calcul(), as.Date(sprintf("%d-12-31", an)))
})

.service203 <- function(t0, avertir = NULL) {
  vu <- new.env()
  testthat::local_mocked_bindings(
    lire_inventaire_valeur_risque = function(projet) list(t1 = data.frame(x = 1), t0 = t0, info = NULL),
    chemin_paquet_flux = function(projet) NULL,
    .vr_qualite_flux = function(chemin) NULL,
    .vr_coeur = function(nom) {
      if (identical(nom, "lire_deflateur_ipc")) return(function() data.frame(annee = 2030L))
      if (identical(nom, "bilan_valeur_risque")) {
        return(function(...) {
          vu$args <- list(...)
          if (!is.null(avertir)) warning(structure(class = c(avertir, "warning", "condition"),
                                                   list(message = "brut", call = NULL)))
          list(statut = "sans_second_inventaire")
        })
      }
      NULL
    }, .package = "nemetonshiny", .env = parent.frame())
  res <- service_valeur_risque(list(path = "x"))
  list(res = res, args = vu$args)
}

test_that("un seul inventaire : date_calcul = fin de l'annee du deflateur (cas sans_second_inventaire)", {
  r <- .service203(t0 = NULL)
  expect_equal(r$args$date_calcul, as.Date("2030-12-31"))
  expect_equal(r$res$statut, "sans_second_inventaire")
})

test_that("deux inventaires : pas de date_calcul imposee", {
  r <- .service203(t0 = data.frame(x = 0))
  expect_false("date_calcul" %in% names(r$args))
})

test_that("avertissements du bilan recueillis avec leur classe", {
  r <- .service203(t0 = NULL, avertir = "nemeton_vr_flux_non_reparti")
  expect_length(r$res$avertissements, 1L)
  expect_true("nemeton_vr_flux_non_reparti" %in% r$res$avertissements[[1]]$classes)
  expect_equal(r$res$avertissements[[1]]$message, "brut")
})

# --- (2) tenements : couche ugf dans un fichier a part ---

.gpkg203 <- function(dir, avec_ugf = FALSE) {
  f <- file.path(dir, "field_data.gpkg")
  pl <- sf::st_sf(plot_id = "p1", geometry = sf::st_sfc(sf::st_point(c(1, 1)), crs = 2154))
  sf::st_write(pl, f, layer = "placettes", quiet = TRUE)
  if (avec_ugf) {
    sf::st_write(.tenements203(), f, layer = "ugf", quiet = TRUE, append = FALSE)
  }
  f
}
.tenements203 <- function() {
  sf::st_sf(ug_id = "U1", surface_m2 = 40000,
            geometry = sf::st_sfc(sf::st_polygon(list(rbind(c(0, 0), c(0, 2), c(2, 2), c(2, 0), c(0, 0)))),
                                  crs = 2154))
}

test_that("couche ugf ajoutee dans une COPIE, jamais dans field_data.gpkg", {
  withr::with_tempdir({
    f <- .gpkg203(getwd())
    avant <- unname(tools::md5sum(f))
    g <- .vr_gpkg_avec_ugf(list(tenements = .tenements203()), f)
    expect_false(identical(g, f))
    expect_true("ugf" %in% sf::st_layers(g)$name)
    expect_equal(sf::st_read(g, "ugf", quiet = TRUE)$ug_id, "U1")
    expect_equal(unname(tools::md5sum(f)), avant)
    expect_false("ugf" %in% sf::st_layers(f)$name)
  })
})

test_that("pas de copie sans tenements, ou si le gpkg a deja une couche ugf", {
  withr::with_tempdir({
    f <- .gpkg203(getwd())
    expect_identical(.vr_gpkg_avec_ugf(list(), f), f)
    dir.create("b"); f2 <- .gpkg203(file.path(getwd(), "b"), avec_ugf = TRUE)
    expect_identical(.vr_gpkg_avec_ugf(list(tenements = .tenements203()), f2), f2)
  })
})

test_that("la jointure spatiale rend l'ug_id aux placettes (coeur reel)", {
  skip_if_not(is.function(.vr_coeur("inventaire_depuis_projet")))
  withr::with_tempdir({
    f <- file.path(getwd(), "field_data.gpkg")
    pl <- sf::st_sf(plot_id = "p1", date_visite = as.Date("2025-05-01"),
                    geometry = sf::st_sfc(sf::st_point(c(1, 1)), crs = 2154))
    sf::st_write(pl, f, layer = "placettes", quiet = TRUE)
    ar <- data.frame(plot_id = "p1", essence_arbre = "hetre", dbh_cm = 30, volume_m3 = 0.9,
                     date_visite = as.Date("2025-05-01"))
    sf::st_write(sf::st_as_sf(cbind(ar, x = 1, y = 1), coords = c("x", "y"), crs = 2154), f,
                 layer = "arbres", quiet = TRUE)
    g <- .vr_gpkg_avec_ugf(list(tenements = .tenements203()), f)
    r <- suppressWarnings(.vr_coeur("inventaire_depuis_projet")(g, ugf = .vr_ugf_projet(list(tenements = .tenements203())), surface_placette_m2 = 500))
    expect_true(nrow(r$t1) > 0L)
    expect_equal(unique(r$t1$id_ugf), "U1")
  })
})

# --- (3) campagnes + (5) cache ---

.placettes203 <- function(projet, tn = NULL) {
  vu <- new.env(); vu$n <- 0L
  testthat::local_mocked_bindings(
    .vr_coeur = function(nom) {
      if (identical(nom, "inventaire_depuis_projet")) {
        return(function(...) { vu$n <- vu$n + 1L; vu$args <- list(...)
          list(t1 = data.frame(), campagnes = NULL) })
      }
      NULL
    },
    .vr_ser_projet = function(projet) NULL,
    .vr_gpkg_avec_ugf = function(projet, gpkg) gpkg,
    .package = "nemetonshiny", .env = parent.frame())
  vu
}

test_that("campagne_t0 / campagne_t1 transmises au coeur, absentes par defaut", {
  withr::with_tempdir({
    f <- .gpkg203(getwd()); dir.create("data"); file.copy(f, "data/field_data.gpkg")
    rm(list = ls(.vr_cache), envir = .vr_cache)
    vu <- .placettes203()
    .vr_placettes(list(path = getwd()))
    expect_false(any(c("campagne_t0", "campagne_t1") %in% names(vu$args)))
    .vr_placettes(list(path = getwd(), vr_campagnes = list(t0 = 1L, t1 = 3L)))
    expect_equal(vu$args$campagne_t0, 1L)
    expect_equal(vu$args$campagne_t1, 3L)
  })
})

test_that("cle de cache : tenements et campagnes changent la cle", {
  withr::with_tempdir({
    f <- .gpkg203(getwd()); dir.create("data"); file.copy(f, "data/field_data.gpkg")
    rm(list = ls(.vr_cache), envir = .vr_cache)
    vu <- .placettes203()
    p <- list(path = getwd(), tenements = .tenements203())
    .vr_placettes(p); .vr_placettes(p)
    expect_equal(vu$n, 1L)                       # meme cle : cache
    p2 <- p; p2$tenements$surface_m2 <- 50000
    .vr_placettes(p2)
    expect_equal(vu$n, 2L)                       # surface changee
    p3 <- p; p3$tenements <- sf::st_set_geometry(p$tenements, sf::st_sfc(
      sf::st_polygon(list(rbind(c(5, 5), c(5, 7), c(7, 7), c(7, 5), c(5, 5)))), crs = 2154))
    .vr_placettes(p3)
    expect_equal(vu$n, 3L)                       # geometrie changee
    .vr_placettes(c(p, list(vr_campagnes = list(t0 = 1L, t1 = 2L))))
    expect_equal(vu$n, 4L)                       # campagnes changees
  })
})

test_that("choix des campagnes : libelles et cles i18n", {
  cp <- data.frame(campagne = 1:2, date_inventaire = as.Date(c("2024-05-01", "2026-05-01")))
  ch <- .vr_choix_campagnes(cp)
  expect_equal(unname(ch), c("1", "2"))
  expect_equal(names(ch), c("1 (2024-05-01)", "2 (2026-05-01)"))
  expect_null(.vr_choix_campagnes(NULL))
  expect_equal(.vr_cle_erreur(c("nemeton_vr_campagne_inconnue", "error")), "valeur_risque_err_campagne")
  expect_equal(.vr_cle_erreur(c("nemeton_vr_campagne_ordre", "error")), "valeur_risque_err_campagne")
  for (k in c("valeur_risque_camp_t0", "valeur_risque_camp_t1", "valeur_risque_camp_liste",
              "valeur_risque_err_campagne", "valeur_risque_cause", "valeur_risque_avert_titre",
              "valeur_risque_av_flux", "valeur_risque_av_repli", "valeur_risque_av_arbres",
              "valeur_risque_av_plan", "valeur_risque_av_sans_ugf", "valeur_risque_av_sans_surf",
              "valeur_risque_sommier_zip")) {
    for (l in c("fr", "en")) expect_false(identical(get_i18n(l)$t(k), k), info = paste(k, l))
  }
})

# --- (4) avertissements et causes, par classe ---

test_that("avertissements traduits par classe ; repli sur le message brut", {
  i <- get_i18n("fr")
  avs <- list(
    list(classes = c("nemeton_vr_flux_non_reparti", "warning"), message = "raw1"),
    list(classes = c("nemeton_vr_poste_de_repli", "warning"), message = "raw2"),
    list(classes = c("nemeton_vr_arbre_ecarte", "warning"), message = "raw3"),
    list(classes = c("nemeton_vr_plan_inconnu", "warning"), message = "raw4"),
    list(classes = c("nemeton_vr_autre_chose", "warning"), message = "message brut"))
  txt <- .vr_textes_avertissements(avs, i)
  expect_length(txt, 5L)
  expect_false(any(grepl("raw", txt)))
  expect_equal(txt[5], "message brut")
  expect_match(.html203(.vr_liste_avertissements(avs, i)), "<li>")
  expect_null(.vr_liste_avertissements(list(), i))
})

test_that("import CSV refuse : la cause du coeur est rendue avec la classe", {
  withr::with_tempdir({
    projet <- list(path = getwd())
    csv <- file.path(getwd(), "inv.csv"); utils::write.csv(data.frame(a = 1), csv, row.names = FALSE)
    testthat::local_mocked_bindings(.vr_coeur = function(nom) {
      function(x) stop(structure(class = c("nemeton_vr_inventaire_colonne", "error", "condition"),
                                 list(message = "colonne manquante : essence", call = NULL)))
    }, .package = "nemetonshiny")
    r <- importer_inventaire_valeur_risque(projet, csv, "t1")
    expect_false(isTRUE(r))
    expect_equal(attr(r, "cause"), "invalide")
    expect_true("nemeton_vr_inventaire_colonne" %in% attr(r, "condition")$classes)
    txt <- .vr_texte_refus(attr(r, "condition"), "Import refusé.", get_i18n("fr"))
    expect_match(txt, "colonne manquante : essence", fixed = TRUE)   # classe fichier : message brut
    # classe connue : texte traduit
    txt2 <- .vr_texte_refus(list(classes = "nemeton_vr_inventaire_ambigu", message = "raw"),
                            "Import refusé.", get_i18n("fr"))
    expect_false(grepl("raw", txt2)); expect_match(txt2, "Cause")
    expect_equal(.vr_texte_refus(NULL, "base", get_i18n("fr")), "base")
  })
})

test_that("paquet refuse : cause du coeur ; avertissements d'import avec classes", {
  withr::with_tempdir({
    projet <- list(path = file.path(getwd(), "proj")); dir.create(projet$path)
    src <- file.path(getwd(), "src"); dir.create(src); writeLines("{}", file.path(src, "datapackage.json"))
    testthat::local_mocked_bindings(.vr_coeur = function(nom) function(chemin) {
      stop(structure(class = c("nemeton_vr_contrat_colonne_inconnue", "error", "condition"),
                     list(message = "colonne inconnue", call = NULL)))
    }, .package = "nemetonshiny")
    r <- importer_paquet_flux(projet, src)
    expect_false(isTRUE(r)); expect_equal(attr(r, "cause"), "invalide")
    expect_true("nemeton_vr_contrat_colonne_inconnue" %in% attr(r, "condition")$classes)
    expect_false(dir.exists(file.path(projet$path, "sommier")))
    testthat::local_mocked_bindings(.vr_coeur = function(nom) function(chemin) {
      warning(structure(class = c("nemeton_vr_poste_de_repli", "warning", "condition"),
                        list(message = "repli", call = NULL)))
      list()
    }, .package = "nemetonshiny")
    ok <- importer_paquet_flux(projet, src)
    expect_true(isTRUE(ok))
    expect_equal(attr(ok, "avertissements"), "repli")
    expect_true("nemeton_vr_poste_de_repli" %in% attr(ok, "conditions")[[1]]$classes)
  })
})

# --- (6) export de sommieR en dossier ---

test_that("un dossier depose est valide et remplace le paquet comme un .zip", {
  withr::with_tempdir({
    projet <- list(path = file.path(getwd(), "proj")); dir.create(projet$path)
    dossier <- file.path(getwd(), "export"); dir.create(file.path(dossier, "sous"), recursive = TRUE)
    writeLines("{}", file.path(dossier, "datapackage.json"))
    writeLines("id_flux", file.path(dossier, "sous", "flux.csv"))
    testthat::local_mocked_bindings(.vr_coeur = function(nom) function(chemin) {
      stopifnot(file.exists(file.path(chemin, "datapackage.json"))); list()
    }, .package = "nemetonshiny")
    expect_true(isTRUE(importer_paquet_flux(projet, dossier)))
    expect_true(file.exists(file.path(projet$path, "sommier", "datapackage.json")))
    expect_true(file.exists(file.path(projet$path, "sommier", "sous", "flux.csv")))
    expect_equal(length(list.files(projet$path, all.files = TRUE, no.. = TRUE)), 1L)  # pas de staging
    # un dossier invalide ne change rien (l'ancien paquet reste)
    vide <- file.path(getwd(), "vide"); dir.create(vide); writeLines("x", file.path(vide, "a.txt"))
    r <- importer_paquet_flux(projet, vide)
    expect_false(isTRUE(r)); expect_equal(attr(r, "cause"), "invalide")
    expect_true(file.exists(file.path(projet$path, "sommier", "datapackage.json")))
  })
})

# --- (2 bis) elements ecartes visibles quand l'inventaire est vide ---

test_that("la liste des elements ecartes et les avertissements s'affichent", {
  info <- list(ecartes = data.frame(type = "placette", id = "p1", motif = "hors_ugf"),
               avertissements = list(list(classes = "nemeton_vr_placette_sans_ugf", message = "x")))
  h <- .html203(.vr_info_inventaire(info, get_i18n("fr")))
  expect_match(h, "hors_ugf"); expect_match(h, "placette"); expect_match(h, "<li>")
})
