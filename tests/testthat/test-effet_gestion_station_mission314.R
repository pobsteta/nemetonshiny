# Mission 314 : hydric / bioclim (livrable de station) en covariables de
# l'effet de la gestion, en ajustement seulement.

.m314_livrable <- function(ids, hydric = NULL, bioclim = NULL, trophic = NULL,
                           utilisable = c(hydric = TRUE, bioclim = TRUE, trophic = FALSE)) {
  bande <- function(nom, v) if (is.null(v)) NULL else data.frame(
    ugf = ids, bande = nom, moyenne = v, couverture = ifelse(is.na(v), 0.2, 1),
    utilisable_covariable = unname(utilisable[nom]), part_extrapolee = 0.296,
    exclue = FALSE, stringsAsFactors = FALSE)
  list(producteur = "sylvostation",
       contrat = list(producteur = list(nom = "sylvostation"), ser = "C20",
                      validation = list(statut = "non_valide", part_extrapolee = 0.296)),
       moyennes = rbind(bande("hydric", hydric), bande("bioclim", bioclim), bande("trophic", trophic)))
}
.m314_unites <- function(n = 60L, ...) {
  set.seed(314)
  u <- data.frame(ug_id = paste0("u", seq_len(n)),
                  type_gestion = rep(c("reguliere", "taillis"), length.out = n),
                  famille_x = stats::rnorm(n), stringsAsFactors = FALSE)
  ex <- list(...)
  for (k in names(ex)) u[[k]] <- ex[[k]]
  u
}
.m314_resume <- function() data.frame(
  traitement = "taillis", reference = "reguliere", resultat = "famille_x",
  n_traite = 30L, n_reference = 30L, part_support = 0.9, effet_moyen = 1,
  ic_bas = 0, ic_haut = 2, statut = "calcule", ajustement = "aipw", stringsAsFactors = FALSE)
.m314_fn <- function(recu) {
  function(units, traitement, reference, covariables, ...) {
    recu$cov <- covariables; recu$units <- units
    structure(list(resume = .m314_resume(), reference = "reguliere", apprenant = "lm",
                   covariables = covariables), class = "effet_gestion")
  }
}
.m314_fam <- function(n) {
  data.frame(ug_id = paste0("u", seq_len(n)), famille_x = seq_len(n) * 1.0,
             stringsAsFactors = FALSE)
}
.m314_ugs <- function(n) data.frame(ug_id = paste0("u", seq_len(n)),
  type_gestion = rep(c("reguliere", "taillis"), length.out = n), stringsAsFactors = FALSE)

test_that("hydric et bioclim du livrable arrivent dans les unites ; trophic et bande non utilisable jamais", {
  n <- 60L; ids <- paste0("u", seq_len(n)); set.seed(1)
  liv <- .m314_livrable(ids, hydric = stats::rnorm(n), bioclim = stats::rnorm(n),
                        trophic = stats::rnorm(n))
  u <- nemetonshiny:::effet_gestion_unites(.m314_fam(n), .m314_ugs(n), liv)
  expect_true(all(c("hydric", "bioclim") %in% names(u)))
  expect_false("trophic" %in% names(u))
  expect_identical(attr(u, "station")$producteur, "sylvostation")
  # bioclim marque non utilisable (avant_traitement: non) : ignore
  liv2 <- .m314_livrable(ids, hydric = stats::rnorm(n), bioclim = stats::rnorm(n),
                         utilisable = c(hydric = TRUE, bioclim = FALSE, trophic = FALSE))
  u2 <- nemetonshiny:::effet_gestion_unites(.m314_fam(n), .m314_ugs(n), liv2)
  expect_true("hydric" %in% names(u2)); expect_false("bioclim" %in% names(u2))
  # trophic marque utilisable a tort dans le CSV : la liste blanche l'arrete
  liv3 <- .m314_livrable(ids, trophic = stats::rnorm(n), utilisable = c(trophic = TRUE))
  expect_false("trophic" %in% names(nemetonshiny:::effet_gestion_unites(.m314_fam(n), .m314_ugs(n), liv3)))
  # sans livrable : colonnes inchangees, pas d'attribut
  u0 <- nemetonshiny:::effet_gestion_unites(.m314_fam(n), .m314_ugs(n))
  expect_false(any(c("hydric", "bioclim") %in% names(u0)))
  expect_null(attr(u0, "station"))
})

test_that("le coeur recoit hydric et bioclim ; le bandeau dit la station, en FR et EN", {
  n <- 60L; set.seed(2)
  u <- .m314_unites(n, hydric = stats::rnorm(n), bioclim = stats::rnorm(n))
  attr(u, "station") <- list(producteur = "sylvostation", ser = "C20",
                             statut = "non_valide", part_extrapolee = 0.296)
  recu <- new.env()
  r <- nemetonshiny:::effet_gestion_calculer(u, fn = .m314_fn(recu))
  expect_setequal(recu$cov, c("hydric", "bioclim"))
  expect_setequal(r$station$utilisees, c("hydric", "bioclim"))
  html_fr <- as.character(nemetonshiny:::.eg_etat_tags(r, nemetonshiny:::get_i18n("fr")))
  expect_match(html_fr, "Ajust\u00e9 sur la station : hydric, bioclim (carte sylvostation, SER C20, non valid\u00e9e, part extrapol\u00e9e 29,6 %).", fixed = TRUE)
  html_en <- as.character(nemetonshiny:::.eg_etat_tags(r, nemetonshiny:::get_i18n("en")))
  expect_match(html_en, "Adjusted for site: hydric, bioclim (sylvostation map, SER C20, not validated, extrapolated share 29.6 %).", fixed = TRUE)
  expect_false(grepl("%[sd]", html_fr)); expect_false(grepl("%[sd]", html_en))
})

test_that("plafond : 4 candidates et 60 UGF -> 3 gardees, la 4e dite ; 30 UGF -> 2", {
  n <- 60L; set.seed(3)
  u <- .m314_unites(n, hydric = stats::rnorm(n), bioclim = stats::rnorm(n),
                    altitude = stats::rnorm(n, 400, 50), pente = stats::rnorm(n, 10, 3))
  recu <- new.env()
  r <- nemetonshiny:::effet_gestion_calculer(u, fn = .m314_fn(recu))
  expect_identical(recu$cov, c("hydric", "bioclim", "altitude"))
  expect_identical(r$ecartees$nom, "pente")
  expect_identical(r$ecartees$raison, "au_dela_nombre_permis")
  i18n <- nemetonshiny:::get_i18n("fr")
  expect_match(nemetonshiny:::.eg_ecartees_texte(r$ecartees, i18n), "pente (au-del\u00e0 du nombre permis)", fixed = TRUE)
  # 30 UGF : floor(30/15) = 2
  u30 <- .m314_unites(30L, hydric = stats::rnorm(30), bioclim = stats::rnorm(30),
                      altitude = stats::rnorm(30, 400, 50))
  recu30 <- new.env()
  r30 <- nemetonshiny:::effet_gestion_calculer(u30, fn = .m314_fn(recu30))
  expect_identical(recu30$cov, c("hydric", "bioclim"))
  expect_identical(r30$ecartees$nom, "altitude")
  # 24 UGF (Marsannay) : une seule
  u24 <- .m314_unites(24L, hydric = stats::rnorm(24), bioclim = stats::rnorm(24))
  recu24 <- new.env()
  nemetonshiny:::effet_gestion_calculer(u24, fn = .m314_fn(recu24))
  expect_identical(recu24$cov, "hydric")
})

test_that("sans livrable : aucun plafond, comportement inchange", {
  n <- 60L; set.seed(4)
  u <- .m314_unites(n, P2 = stats::rnorm(n), altitude = stats::rnorm(n), pente = stats::rnorm(n),
                    ser = rep(c("A", "B", "C"), length.out = n))
  recu <- new.env()
  r <- nemetonshiny:::effet_gestion_calculer(u, fn = .m314_fn(recu))
  expect_setequal(recu$cov, c("P2", "altitude", "pente", "ser"))
  expect_equal(nrow(r$ecartees), 0L)
  expect_null(r$station)
  expect_false(grepl("Ajust\u00e9 sur la station",
    as.character(nemetonshiny:::.eg_etat_tags(r, nemetonshiny:::get_i18n("fr")))))
})

test_that("UGF sans valeur de station : comptees et dites, groupes assez grands", {
  n <- 60L; set.seed(5)
  h <- stats::rnorm(n); h[c(1, 2, 5)] <- NA
  u <- .m314_unites(n, hydric = h, bioclim = stats::rnorm(n))
  attr(u, "station") <- list(producteur = "sylvostation", ser = "C20", statut = "non_valide",
                             part_extrapolee = 0.296)
  recu <- new.env()
  r <- nemetonshiny:::effet_gestion_calculer(u, fn = .m314_fn(recu))
  expect_identical(r$station$n_sans_valeur, 3L)
  expect_true("hydric" %in% recu$cov)
  expect_match(as.character(nemetonshiny:::.eg_etat_tags(r, nemetonshiny:::get_i18n("fr"))),
               "3 UGF sans valeur de station : exclues de la comparaison ajust\u00e9e.", fixed = TRUE)
  expect_match(as.character(nemetonshiny:::.eg_etat_tags(r, nemetonshiny:::get_i18n("en"))),
               "3 units with no site value: excluded from the adjusted comparison.", fixed = TRUE)
  # au singulier
  h1 <- stats::rnorm(n); h1[1] <- NA
  r1 <- nemetonshiny:::effet_gestion_calculer(.m314_unites(n, hydric = h1, bioclim = stats::rnorm(n)),
                                              fn = .m314_fn(new.env()))
  expect_match(as.character(nemetonshiny:::.eg_etat_tags(r1, nemetonshiny:::get_i18n("fr"))),
               "1 UGF sans valeur de station : exclue", fixed = TRUE)
})

test_that("l'exclusion ferait tomber un groupe sous le minimum : pas d'ajustement sur la station, dit", {
  # 60 UGF : 30 / 30, mais 21 taillis sans valeur -> 9 restantes (< 10)
  n <- 60L; set.seed(6)
  u <- .m314_unites(n, hydric = stats::rnorm(n), bioclim = stats::rnorm(n))
  tai <- which(u$type_gestion == "taillis")
  u$hydric[tai[1:21]] <- NA
  recu <- new.env()
  r <- nemetonshiny:::effet_gestion_calculer(u, fn = .m314_fn(recu))
  expect_false(any(c("hydric", "bioclim") %in% recu$cov))
  expect_true(all(c("hydric", "bioclim") %in% r$ecartees$nom))
  expect_true(all(r$ecartees$raison[r$ecartees$nom %in% c("hydric", "bioclim")] == "exclusion_ugf"))
  expect_identical(r$station$utilisees, character(0))
  expect_equal(r$station$n_sans_valeur, 0L)
  txt <- nemetonshiny:::.eg_ecartees_texte(r$ecartees, nemetonshiny:::get_i18n("fr"))
  expect_match(txt, "laisserait trop peu d'UGF", fixed = TRUE)
  expect_false(grepl("Ajust\u00e9 sur la station",
    as.character(nemetonshiny:::.eg_etat_tags(r, nemetonshiny:::get_i18n("fr")))))
})

test_that("une bande constante ou peu renseignee est ecartee avec sa raison, comme les autres", {
  n <- 60L
  u <- .m314_unites(n, hydric = 2, bioclim = c(rep(NA, 40), stats::rnorm(20)))
  recu <- new.env()
  r <- nemetonshiny:::effet_gestion_calculer(u, fn = .m314_fn(recu))
  expect_identical(recu$cov, character(0))
  expect_setequal(r$ecartees$raison, c("constante", "peu_renseignee"))
})

test_that("livrable_station_actif relit le CSV ecrit par la 313 ; sans livrable NULL", {
  withr::with_tempdir({
    expect_null(nemetonshiny:::livrable_station_actif("."))
    expect_null(nemetonshiny:::livrable_station_actif(NULL))
    d <- file.path("station", "autre-producteur"); dir.create(d, recursive = TRUE)
    n <- 4L; ids <- paste0("u", 1:n)
    liv <- .m314_livrable(ids, hydric = c(1, 2, 3, 4), trophic = c(5, 6, 7, 8))
    utils::write.csv(liv$moyennes, file.path(d, "moyennes_ugf.csv"), row.names = FALSE, fileEncoding = "UTF-8")
    expect_null(nemetonshiny:::livrable_station_actif("."))   # contrat absent
    jsonlite::write_json(list(version_schema = "1", ser = "C20", producteur = list(nom = "autre", version = "1"),
                              date_calcul = "2026-12-21T02:56:06Z"),
                         file.path(d, "station-gradients.json"), auto_unbox = TRUE)
    testthat::local_mocked_bindings(
      valider_station_gradients = function(...) liv$contrat, .package = "nemeton")
    a <- nemetonshiny:::livrable_station_actif(".")
    expect_identical(a$producteur, "autre-producteur")
    u <- nemetonshiny:::effet_gestion_unites(.m314_fam(n), .m314_ugs(n), a)
    expect_true("hydric" %in% names(u)); expect_false("trophic" %in% names(u))
  })
})

test_that("cles i18n de la mission 314 : FR et EN, 30 caracteres au plus", {
  cles <- c("eg_cov_hydric", "eg_cov_bioclim", "eg_ecart_au_dela_nombre_permis",
            "eg_ecart_exclusion_ugf", "eg_station_ajuste", "eg_station_carte", "eg_station_ser",
            "eg_station_non_validee", "eg_station_extrapolee", "eg_station_sans_valeur",
            "eg_station_sans_valeur_un")
  expect_true(all(nchar(cles) <= 30L))
  for (k in cles) for (l in c("fr", "en")) {
    t <- nemetonshiny:::get_i18n(l)$t(k)
    expect_false(identical(t, k), info = paste(k, l))
  }
})
