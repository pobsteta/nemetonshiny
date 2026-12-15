# Mission 263 : vue "Scenarios" (spec 076, lot 4). La vue affiche ce que rendent les cinq
# fonctions du coeur ; elle ne recalcule rien. Fixtures = retours REELS du coeur 2026.12.15
# (fixtures/valeur_risque_lot4/genere.R). Un test ne change un champ que pour isoler un cas.

.reel263 <- function() readRDS(testthat::test_path("fixtures", "valeur_risque_lot4", "retours.rds"))
.html263 <- function(x) paste(as.character(htmltools::as.tags(x)), collapse = " ")
.i263 <- function(l = "fr") get_i18n(l)
.sc263 <- function(x = .reel263(), regret = "regret", bilan = "bilan", crise = c("crise_hetre", "crise_pessiere")) {
  cr <- stats::setNames(x[crise], c("U1", "U2")[seq_along(crise)])
  list(climat = x$climat, crise = cr, regret = x[[regret]], bilan = x[[bilan]], erreurs = list())
}
.garde263 <- function() {
  testthat::skip_if_not_installed("nemeton", "2026.12.15")
  testthat::skip_if_not(exists("risque_valeur", asNamespace("nemeton")), "coeur sans lot 4")
}

test_that("les fixtures sont de vrais retours du coeur 2026.12.15", {
  x <- .reel263()
  expect_true(all(c("valeurs", "statut", "hypotheses") %in% names(x$climat$tendance_observee)))
  expect_equal(x$climat$tendance_observee$valeurs$k_climat, 0.96)
  expect_equal(x$climat$climat_degrade$valeurs$k_climat, 0.8)
  expect_true(all(c("perte_physique", "effet_des_cours") %in% names(x$crise_hetre$valeurs)))
  expect_identical(sum(x$simulation$valeurs$histogramme$n), 10000L)
  expect_identical(x$simulation$graine, 263L)
})

test_that("le module rend la vue sur les echantillons du brief, fr et en, sans plantage", {
  x <- .reel263()
  for (l in c("fr", "en")) {
    h <- .html263(.vr_sc_ui(.sc263(), x$simulation, .i263(l), ids = c("U1", "U2")))
    expect_true(nzchar(h))
    expect_match(h, .i263(l)$t("vr_sc_indep"), fixed = TRUE)
    expect_match(h, .i263(l)$t("vr_sc_regret_info"), fixed = TRUE)
    expect_match(h, .i263(l)$t("vr_sc_bio_msg"), fixed = TRUE)
    expect_match(h, .i263(l)$t("vr_sc_carbone_aerien"), fixed = TRUE)
    expect_false(grepl("vr_sc_", h, fixed = TRUE))   # aucune cle brute
  }
  h1 <- .html263(.vr_sc_ui(.sc263(crise = "crise_hetre", bilan = "bilan_un_inventaire"), NULL, .i263(), ids = c("U1", "U2")))
  expect_match(h1, "non disponible", fixed = TRUE)
  expect_match(h1, .i263()$t("vr_sc_sim_attente"), fixed = TRUE)   # la simulation ne part pas seule
})

test_that("perte physique et effet des cours : separes, jamais additionnes", {
  x <- .reel263(); v <- x$crise_hetre$valeurs
  h <- .html263(.vr_sc_crise_ugf("U1", x$crise_hetre, .i263()))
  expect_match(h, .vr_sc_e(v$perte_physique, .i263()), fixed = TRUE)
  expect_match(h, .vr_sc_e(v$effet_des_cours, .i263()), fixed = TRUE)
  somme <- .vr_sc_e(v$perte_physique + v$effet_des_cours, .i263())
  expect_false(grepl(somme, h, fixed = TRUE))
  expect_false(grepl(.vr_sc_e(x$crise_hetre$controle$perte_instantanee, .i263()), h, fixed = TRUE))
})

test_that("mutation : si la vue additionnait les deux pertes, le test le verrait", {
  x <- .reel263()
  z <- x$crise_hetre
  z$valeurs$perte_physique <- z$valeurs$perte_physique + z$valeurs$effet_des_cours   # defaut simule
  h <- .html263(.vr_sc_crise_ugf("U1", z, .i263()))
  somme <- .vr_sc_e(x$crise_hetre$valeurs$perte_physique + x$crise_hetre$valeurs$effet_des_cours, .i263())
  expect_true(grepl(somme, h, fixed = TRUE))   # le defaut serait donc detecte par le test ci-dessus
})

test_that("traine : histogramme par tranches de 5 ans, derniere tranche, reperes, somme = n_tirages", {
  x <- .reel263(); v <- x$simulation$valeurs
  expect_identical(sum(v$histogramme$n), x$simulation$controle$n_tirages)
  w <- .vr_sc_histogramme(v, .i263())
  expect_s3_class(w, "plotly")
  b <- plotly::plotly_build(w)$x
  expect_equal(sum(b$data[[1]]$y), 10000)
  expect_identical(utils::tail(b$layout$xaxis$ticktext, 1L), .i263()$t("vr_sc_sim_queue"))
  expect_identical(length(b$layout$shapes), 3L)           # sans sinistre, mediane, seuil de prudence
  expect_equal(b$layout$yaxis$range[1], 0)                 # jamais d'axe tronque
  h <- .html263(.vr_sc_sim_ui(x$simulation, .i263()))
  expect_match(h, "263", fixed = TRUE)                     # graine affichee
  expect_match(h, "&gt; 100", fixed = TRUE)                   # le seuil de prudence touche la censure : tel que rendu
  expect_match(h, .i263()$t("vr_sc_sim_exp3"), fixed = TRUE)
  expect_match(h, .i263()$t("vr_sc_col_rot_med"), fixed = TRUE)
})

test_that("volume non disponible : dit, jamais la valeur sous le libelle volume", {
  x <- .reel263()
  expect_true(isTRUE(x$simulation$valeurs$volume$volume_non_disponible))
  h <- .html263(.vr_sc_sim_ui(x$simulation, .i263()))
  expect_match(h, .i263()$t("vr_sc_sim_volume_nd"), fixed = TRUE)
  expect_match(h, .i263()$t("vr_sc_r_part_perdue_volume_absente"), fixed = TRUE)
})

test_that("fourchette : trois jeux montres, pas un seul chiffre", {
  x <- .reel263()
  h <- .html263(.vr_sc_sim_ui(x$simulation_fourchette, .i263()))
  for (k in c("bas", "central", "haut")) expect_match(h, .i263()$t(paste0("vr_sc_sim_jeu_", k)), fixed = TRUE)
})

test_that("regret : information, jamais recommandation ; NA nomme la classe et l'entree", {
  x <- .reel263()
  h <- .html263(.vr_sc_regret_ui(x$regret, .i263()))
  expect_false(grepl("recommand", h, ignore.case = TRUE) && !grepl(.i263()$t("vr_sc_regret_info"), h, fixed = TRUE))
  expect_match(h, "pas une recommandation", fixed = TRUE)
  expect_match(h, .i263()$t("vr_sc_regret_ignore"), fixed = TRUE)
  hn <- .html263(.vr_sc_regret_ui(x$regret_na, .i263()))
  expect_match(hn, sprintf(.i263()$t("vr_sc_r_entree_manquante"), "BM", "gain_valeur"), fixed = TRUE)
  expect_match(hn, "non disponible", fixed = TRUE)
  cellules <- trimws(gsub("[\u00a0\u202f]", " ", regmatches(hn, gregexpr("<td>[^<]*</td>", hn))[[1]]))
  cellules <- sub("</td>$", "", sub("^<td>", "", cellules))
  zero <- grepl("^0([,.]0+)?( ?(\u20ac|%))?$", cellules)
  expect_true(length(cellules) > 0)
  expect_false(any(zero))      # NA jamais 0 : aucune cellule ne vaut 0, 0 EUR ou 0 %
  expect_true(any(cellules == "non disponible"))
  he <- .html263(.vr_sc_regret_ui(x$regret_na, .i263("en")))
  expect_match(he, "class BM", fixed = TRUE)
  expect_match(he, "gain_valeur", fixed = TRUE)
})

test_that("mutation : un NA affiche 0 serait vu", {
  expect_identical(.vr_sc_e(NA_real_, .i263()), "non disponible")
  expect_identical(.vr_sc_n(NA_real_, .i263()), "non disponible")
  expect_identical(.vr_sc_p(NaN, .i263()), "non disponible")
  expect_false(identical(.vr_sc_e(0, .i263()), .vr_sc_e(NA_real_, .i263())))
})

test_that("bilan elargi : trois prix, euros de l'annee, reservoirs exclus, biodiversite sans euro", {
  x <- .reel263()
  h <- .html263(.vr_sc_bilan_ui(x$bilan, .i263()))
  expect_match(h, "Label bas-carbone", fixed = TRUE)
  expect_match(h, "Quota europ", fixed = TRUE)
  expect_match(h, "Valeur de l'action pour le climat", fixed = TRUE)
  expect_match(h, "2025", fixed = TRUE)
  expect_match(h, "sol \\(30 cm\\)", fixed = FALSE)
  expect_match(h, "exclu", fixed = TRUE)
  expect_match(h, .i263()$t("vr_sc_bio_msg"), fixed = TRUE)
  expect_match(h, .i263()$t("vr_sc_r_methode_differente"), fixed = TRUE)   # B4 : raison en colonne-liste, traduite
  expect_false(grepl("total", h, ignore.case = TRUE))
  expect_false(grepl("€", gsub("[^<>]*<th[^>]*>.*?</th>", "", sub(".*Biodiversit", "", h)), fixed = TRUE))
  hu <- .html263(.vr_sc_bilan_ui(x$bilan_un_inventaire, .i263()))
  expect_match(hu, .i263()$t("vr_sc_r_second_inventaire_absent"), fixed = TRUE)
  expect_match(hu, "non disponible", fixed = TRUE)
})

test_that("traductions fr et en pour toutes les raisons, statuts et perimetres du brief", {
  raisons <- c("parametres_provisoires", "pi_provisoire", "duree_pi_provisoire", "k_superieur_a_1", "crise_apres_horizon",
    "d_absent", "r_absent", "delta_absent", "duree_absente", "duree_nulle", "capital_nul", "surface_absente",
    "pertes_retirees_absentes", "gain_nul", "rotation_infinie", "seuil_decision_defaut", "stock_carbone_absent",
    "part_perdue_volume_absente", "part_perdue_volume_absente_d_utilise", "part_perdue_borne_haute",
    "volume_non_disponible", "valeur_non_disponible", "mesure_sans_sinistres_non_simule", "ugf_ecartees", "p4_absent",
    "regret_minimal_ex_aequo", "regret_non_calculable", "une_seule_option", "second_inventaire_absent", "volumes_absents",
    "methode_differente", "lidar_sous_echantillonne", "proxy_teledetection", "indicateur_absent", "deflateur_manquant",
    "annee_absente", "capital_absent", "fraction_par_defaut", "fraction_par_groupe", "annee_hors_trajectoire")
  cles <- c(paste0("vr_sc_r_", raisons), paste0("vr_sc_st_", c("complet", "indicatif", "p4_absent")),
            paste0("vr_sc_pe_", c("part_aerienne_seule_incluse", "exclu")), "vr_sc_r_entree_manquante")
  for (k in cles) {
    expect_false(is.null(TRANSLATIONS[[k]]), info = k)
    expect_true(nzchar(TRANSLATIONS[[k]]$fr) && nzchar(TRANSLATIONS[[k]]$en), info = k)
    expect_false(identical(.i263("fr")$t(k), k), info = k)
  }
  for (k in grep("^vr_sc_", names(TRANSLATIONS), value = TRUE)) {
    expect_true(!is.null(TRANSLATIONS[[k]]$fr) && !is.null(TRANSLATIONS[[k]]$en), info = k)
  }
})

test_that("raison inconnue : repli lisible avec la cle, jamais de plantage", {
  expect_match(.vr_sc_raison("raison_future_du_coeur", .i263()), "raison non traduite (raison_future_du_coeur)", fixed = TRUE)
  expect_match(.vr_sc_raison("raison_future_du_coeur", .i263("en")), "untranslated reason (raison_future_du_coeur)", fixed = TRUE)
  expect_match(.vr_sc_raison(NA, .i263()), "NA", fixed = TRUE)
})

test_that("erreur typee du coeur : texte, pas de plantage", {
  e <- structure(class = c("nemeton_vr_regret_option", "error", "condition"), list(message = "option inconnue", call = NULL))
  expect_match(.vr_sc_erreur_txt(e, .i263()), "option inconnue", fixed = TRUE)
  sc <- .sc263(); sc$erreurs$regret <- e; sc$regret <- NULL
  expect_match(.html263(.vr_sc_ui(sc, NULL, .i263(), ids = c("U1", "U2"))), "option inconnue", fixed = TRUE)
})

test_that("aucune chaine non ASCII dans le code R de la vue (hors fichiers de traduction)", {
  for (f in c("mod_valeur_risque_scenarios.R", "service_valeur_risque_scenarios.R")) {
    p <- testthat::test_path("..", "..", "R", f)
    testthat::skip_if_not(file.exists(p), "sources R/ absentes")
    expect_false(any(grepl("[^\x01-\x7F]", readLines(p, encoding = "UTF-8"), perl = TRUE)), info = f)
  }
})

# --- Vrai chemin projet -> service_risque_valeur() -> coeur, SANS faux ----------------------------
# Petit vrai projet (P4 : capital, R1..R5, essence, surface, SER, vocations, B2 pour la biodiversite).
.vrai_projet263 <- function(ndp = 3L, essences = c("QURO", "FASY", "PIAB", "QURO", "FASY")) {
  p <- .p4_projet_ref(ndp = ndp)
  cols <- unlist(lapply(nemetonshiny:::INDICATOR_FAMILIES, function(f) f$column_names))
  c5 <- nemetonshiny:::.p4_colonne_indicateur("R5", cols)
  if (!is.na(c5)) p$indicators_sf[[c5]] <- 100 - c(60, 50, 70, 40, 55)
  cb2 <- nemetonshiny:::.p4_colonne_indicateur("B2", cols)
  if (!is.na(cb2)) p$indicators_sf[[cb2]] <- c(10, 20, 30, 40, 50)
  p$indicators_sf$species <- essences
  d <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(d, "data"))
  saveRDS(data.frame(ug_id = paste0("ug", 1:5), geom_hash = "x",
                     ser = c("C20", "C20", "B11", "B11", "A10")), file.path(d, "data", "ugf_ser.rds"))
  p$path <- d
  p
}

.sr_reel263 <- function(p = .vrai_projet263(), ...) {
  testthat::local_mocked_bindings(
    .vr_lire_paquet = function(ch) list(paquet = NULL, avertissements = list()),
    .env = parent.frame())
  service_risque_valeur(p, ...)
}

test_that("vrai chemin : k = 1 redonne la decision de la vue Risque, protection a ecart negatif = surveiller", {
  .garde263()
  p <- .vrai_projet263()
  p$indicators_sf$gain_valeur[4] <- 0          # UGF 4 (protection) : gain nul => ecart negatif
  sr <- .sr_reel263(p)
  cl <- service_scenarios_climat(sr)
  expect_equal(cl$tendance_observee$valeurs$k_climat, .vr_sc_defauts()$k_tendance)
  expect_identical(cl$central$valeurs$decision, unname(sr$risque$decision$central))
  expect_true(isTRUE(cl$central$controle$k_egal_1_redonne_lot3))
  prot <- which(sr$ugf$vocation == "protection" & sr$risque$decision$ecart$central < 0)
  expect_true(length(prot) >= 1L)
  expect_true(all(sr$risque$decision$central[prot] == "surveiller"))
  expect_true(all(cl$central$valeurs$decision[prot] == "surveiller"))
  h <- .html263(.vr_sc_climat_ui(cl, as.character(sr$ugf$id_ugf), .i263()))
  expect_match(h, .i263()$t("vr_sc_k1_redonne"), fixed = TRUE)
  cl$central$controle$k_egal_1_redonne_lot3 <- FALSE
  expect_match(.html263(.vr_sc_climat_ui(cl, as.character(sr$ugf$id_ugf), .i263())), .i263()$t("vr_sc_k1_non_redonne"), fixed = TRUE)
})

test_that("vrai chemin : surcharges P4 et taux du proprietaire du projet suivent dans k_climat", {
  .garde263()
  p <- .vrai_projet263()
  p$metadata$p4_parametres <- list(vocations = list(protection = list(si_ecart_negatif = "recolter")))
  sr <- .sr_reel263(p, taux_proprietaire = 0.05)
  expect_identical(sr$taux_proprietaire, 0.05)
  expect_false(is.null(sr$p4_surcharge))
  expect_true(all(.vr_sc_taux(sr) == 0.05))
  expect_true(all(.vr_sc_lecture(sr)[sr$ugf$vocation == "protection"] == "recolter"))
  cl <- service_scenarios_climat(sr)
  expect_identical(cl$central$valeurs$decision, unname(sr$risque$decision$central))
})

test_that("signal seulement (NDP 3) : pas de decision par UGF dans Scenarios", {
  x <- .reel263()
  ids <- c("U1", "U2")
  h <- .html263(.vr_sc_climat_ui(x$climat, ids, .i263(), signal = c(U1 = TRUE, U2 = FALSE)))
  expect_equal(lengths(regmatches(h, gregexpr(.i263()$t("vr_ri_decision_signal"), h, fixed = TRUE))), 3L)
  h2 <- .html263(.vr_sc_climat_ui(x$climat, ids, .i263(), signal = NULL))
  expect_false(grepl(.i263()$t("vr_ri_decision_signal"), h2, fixed = TRUE))
  .garde263()
  sr <- .sr_reel263(.vrai_projet263(ndp = 2L))
  expect_true(all(sr$signal_seulement))
})

test_that("D112 : le code essence P4 donne le groupe pi du coeur (table sourcee)", {
  g <- .vr_sc_groupe_pi(c("PIAB", "ABAL", "FASY", "QUPE", "QURO", "QUPU", "PSME", "PIPI", "PISY", "PINI", "FREX", "CASA", "POSP", NA, "piab"))
  expect_identical(g, c("epicea", "sapin", "hetre", "chene", "chene", "chene", "resineux_autres", "resineux_autres",
                        "resineux_autres", "resineux_autres", NA, NA, NA, NA, "epicea"))
  f <- system.file("extdata", "p4_prix_essences.csv", package = "nemeton")
  testthat::skip_if(!nzchar(f), "referentiel du coeur absent")
  codes <- unique(utils::read.csv(f)$code_p4)
  expect_true(all(codes %in% c(names(.vr_sc_groupes_pi), "FREX", "CASA", "POSP")))
})

test_that("D112, vrai chemin : une pessiere en code P4 obtient pi = 0,22 sans pi_provisoire ; hors table : provisoire", {
  .garde263()
  sr <- .sr_reel263(.vrai_projet263(essences = c("PIAB", "PIAB", "PIAB", "PIAB", "FREX")))
  cr <- service_scenarios_crise(sr)
  expect_false(any(vapply(cr, inherits, NA, "error")))
  expect_equal(unname(cr$ug1$valeurs$pi[1]), 0.22)
  expect_false("pi_provisoire" %in% cr$ug1$indicatif_raisons)
  expect_true("pi_provisoire" %in% cr$ug5$indicatif_raisons)
})

test_that("D112 : les surcharges P4 du projet sont transmises au test de crise", {
  .garde263()
  sr <- .sr_reel263(.vrai_projet263())
  sr$p4_surcharge <- list(seuil_decision = 0.02)
  vu <- new.env(); vu$par <- list()
  testthat::local_mocked_bindings(.vr_coeur = function(nom) function(...) { a <- list(...); vu$par[[length(vu$par) + 1L]] <- a$parametres; list(valeurs = list()) })
  service_scenarios_crise(sr)
  expect_identical(vu$par[[1]], list(p4 = list(seuil_decision = 0.02)))
})

test_that("vrai chemin : simulation depuis service_risque_valeur() ; graine rendue ; defauts lus dans le coeur", {
  .garde263()
  sr <- .sr_reel263()
  sim <- service_scenarios_simulation(sr, n_tirages = 200L, graine = 7L)
  expect_identical(sim$graine, 7L)
  expect_identical(sum(sim$valeurs$histogramme$n), 200L)
  expect_null(sim$valeurs$T)
  expect_true(is.integer(service_scenarios_simulation(sr, n_tirages = 100L)$graine))
  d <- .vr_sc_defauts()
  expect_equal(c(d$k_tendance, d$k_degrade, d$n_tirages), c(0.96, 0.8, 10000))
  h <- .html263(.vr_sc_ui(list(climat = service_scenarios_climat(sr), crise = service_scenarios_crise(sr), erreurs = list()),
                          sim, .i263(), ids = as.character(sr$ugf$id_ugf)))
  expect_match(h, "7", fixed = TRUE)
})

.sr_deux263 <- function() list(
  ugf = data.frame(id_ugf = c("U1", "U2"), capital = c(1000, 600), gain_valeur = c(30, 20),
                   surface_ha = c(10, 5), vocation = "production", stringsAsFactors = FALSE),
  risque = list(perte_attendue_annuelle = list(central = c(20, 30))), taux_proprietaire = 0.02)
.prod_deux263 <- function() list(
  capital = list(surface_ha = 15, par_classe = data.frame(id_ugf = c("U1", "U2"), inventaire = "t1",
                 essence = "X", classe_diametre_cm = 40, valeur_eur = c(10000, 3000))),
  par_classe = data.frame(id_ugf = c("U1", "U2"), essence = "X", classe_diametre_cm = 40, delta_eur_ha_an = c(2, 5)))

test_that("D113 : classes en euros par hectare de foret, ponderees par la surface (2 UGF de surfaces inegales)", {
  sr <- .sr_deux263(); prod <- .prod_deux263()
  cl <- .vr_sc_classes(prod, sr)
  # S = 15 ha ; capital = (10000 + 3000) / 15 ; gain = (2 x 10 + 5 x 5) / 15 = 3 ;
  # taux de perte U1 = 20/1000 = 0,02, U2 = 30/600 = 0,05 ; perte = (0,02 x 10000 + 0,05 x 3000) / 15
  expect_equal(cl$capital, 13000 / 15)
  expect_equal(cl$gain_valeur, 3)
  expect_equal(cl$pertes_retirees, (0.02 * 10000 + 0.05 * 3000) / 15)
  sr$ugf$surface_ha[2] <- NA
  expect_true(is.na(.vr_sc_classes(prod, sr)$gain_valeur))
})

test_that("D113, regret reel : W de 'capitaliser' = capital (1 + g)^h, valeur verifiee a la main", {
  .garde263()
  crise <- list(U1 = list(valeurs = list(d = 0.2)), U2 = list(valeurs = list(d = 0.5)))
  tr <- service_scenarios_regret(.prod_deux263(), .sr_deux263(), crise = crise)
  cap <- 13000 / 15; g <- (3 - (0.02 * 10000 + 0.05 * 3000) / 15) / cap
  expect_equal(tr$controle$parametres$r, 0.02)
  expect_equal(tr$controle$parametres$d, (0.2 * 10 + 0.5 * 5) / 15)
  expect_equal(unname(tr$valeurs$W["capitaliser", "central"]), cap * (1 + g)^20, tolerance = 1e-9)
  expect_equal(unname(tr$valeurs$W["recolter_tout", "central"]), cap * 1.02^20, tolerance = 1e-9)
  expect_match(.html263(.vr_sc_regret_ui(tr, .i263())), .i263()$t("vr_sc_regret_alloc"), fixed = TRUE)
})

test_that("vrai chemin : classes de la production reelle du lot 2 -> regret et bilan elargi", {
  .garde263()
  prod <- readRDS(testthat::test_path("fixtures", "valeur_risque_lot2", "production_valeur.rds"))$reference
  sr <- .sr_reel263()
  sr$ugf$id_ugf <- c("U1", rep("x", 4)); sr$ugf$surface_ha[1] <- 12
  tr <- service_scenarios_regret(prod, sr, crise = service_scenarios_crise(sr))
  expect_true(is.matrix(tr$valeurs$regret))
  be <- service_scenarios_bilan_elargi(list(), prod)
  expect_true(is.list(be$carbone))
  expect_null(service_scenarios_regret(list(), sr))
  expect_match(.html263(.vr_sc_regret_ui(NULL, .i263())), .i263()$t("vr_sc_regret_sans_classes"), fixed = TRUE)
})

test_that("D114 : les indicateurs de biodiversite du projet arrivent au bilan elargi (une date : evolution absente)", {
  .garde263()
  p <- .vrai_projet263()
  bio <- .vr_sc_biodiversite(p)
  expect_true("B2" %in% bio$indicateur)
  expect_equal(bio$t0[bio$indicateur == "B2"], (10 * 12 + 20 * 18 + 30 * 6 + 40 * 3 + 50 * 5) / 44)
  expect_true(all(is.na(bio$t1)))
  prod <- readRDS(testthat::test_path("fixtures", "valeur_risque_lot2", "production_valeur.rds"))$reference
  be <- service_scenarios_bilan_elargi(list(), prod, biodiversite = bio)
  ligne <- be$biodiversite$sensibles[be$biodiversite$sensibles$indicateur == "B2", ]
  expect_equal(ligne$t0, bio$t0[bio$indicateur == "B2"])
  expect_true(is.na(ligne$difference))
  expect_match(.html263(.vr_sc_bilan_ui(be, .i263())), "B2", fixed = TRUE)
  expect_null(.vr_sc_biodiversite(list()))
})

test_that("textes : prix selon l'edition, sans code brut ; inventaire unique etiquete juste", {
  x <- .reel263()
  h25 <- .html263(.vr_sc_bilan_ui(x$bilan, .i263()))
  h19 <- .html263(.vr_sc_bilan_ui(x$bilan_2019, .i263()))
  expect_match(h25, "mars 2025, édition par défaut, provisoire", fixed = TRUE)
  expect_match(h19, "février 2019, alternative historique", fixed = TRUE)
  for (h in c(h25, h19)) { expect_false(grepl("fs_20", h, fixed = TRUE)); expect_false(grepl("[a-z]  [a-z]", h)) }
  hu <- .html263(.vr_sc_bilan_ui(x$bilan_un_inventaire, .i263()))
  expect_match(hu, "inventaire unique", fixed = TRUE)
})

test_that("raisons du lot 3 reprises par la simulation : traduites avec le traducteur de la vue Risque", {
  for (r in c("lambda_provisoire", "mortalite_ignoree_mode_p4", "prix_classe_non_applique")) {
    expect_false(grepl("non traduite", .vr_sc_raison(r, .i263()), fixed = TRUE), info = r)
  }
})

test_that("mesure sans sinistres : forme REELLE du coeur (drapeau borne_favorable, duree T_sans_sinistre)", {
  .garde263()
  u <- data.frame(id_ugf = "U1", vocation = "production", capital = 12000, gain_valeur = 300, surface_ha = 10,
                  R1_norm = 40, R2_norm = 50, R3_norm = 30, R4_norm = 80, essence = "hetre", ser = "C20",
                  mode_delta = "mesure_sans_sinistres", stringsAsFactors = FALSE)
  sim <- nemeton::simulation_rotation(nemeton::risque_valeur(u), n_tirages = 100, graine = 1)
  expect_true(isTRUE(sim$valeurs$borne_favorable))              # un drapeau, pas une duree
  expect_true("mesure_sans_sinistres_non_simule" %in% sim$indicatif_raisons)
  h <- .html263(.vr_sc_sim_ui(sim, .i263()))
  expect_match(h, .i263()$t("vr_sc_sim_non_simule"), fixed = TRUE)
  expect_match(h, .vr_sc_n(sim$valeurs$T_sans_sinistre, .i263(), 1), fixed = TRUE)   # la duree, jamais TRUE / 1
  expect_false(grepl("borne_favorable|TRUE", h))
  expect_false(grepl("non traduite", h, fixed = TRUE))
  expect_false(grepl(.i263()$t("vr_sc_sim_non_simule"), .html263(.vr_sc_sim_ui(.reel263()$simulation, .i263())), fixed = TRUE))
})

test_that("D112 : chaque code essence donne par la BD Foret a un groupe ou un NA voulu", {
  attendu <- c(PSME = "resineux_autres", ABAL = "sapin", PIAB = "epicea", LADE = "resineux_autres", PIPI = "resineux_autres",
               PISY = "resineux_autres", PINI = "resineux_autres", PIHA = "resineux_autres", PIUN = "resineux_autres",
               CONIFER_GENUS = "resineux_autres", BROADLEAF_GENUS = NA, QURO = "chene", QUPU = "chene", QUPE = "chene",
               FASY = "hetre", CASA = NA, POSP = NA)
  expect_identical(.vr_sc_groupe_pi(names(attendu)), unname(attendu))
  regles <- tryCatch(getFromNamespace(".BDFORET_ESSENCE_RULES", "nemeton"), error = function(e) NULL)
  testthat::skip_if(is.null(regles), "regles BD Foret non accessibles")
  codes <- setdiff(unique(vapply(regles, function(r) r[[2]], "")), "-")
  expect_true(all(codes %in% names(attendu)))                   # aucun code du coeur oublie
})

test_that("D113 : les surfaces de la production, si le coeur les rend, ponderent les classes", {
  sr <- .sr_deux263(); prod <- .prod_deux263()
  prod$capital$par_ugf <- data.frame(id_ugf = c("U1", "U2"), surface_ugf_ha = c(20, 10))   # deux fois plus : meme poids relatif
  prod$capital$surface_ha <- 30
  cl <- .vr_sc_classes(prod, sr)
  expect_equal(cl$capital, 13000 / 30)
  expect_equal(cl$gain_valeur, (2 * 20 + 5 * 10) / 30)
})

test_that("carbone du sinistre : champs reels du coeur", {
  .garde263()
  u <- data.frame(capital = 12000, gain_valeur = 300, essence = "epicea", R1_norm = 40, R2_norm = 50, R3_norm = 30, R4_norm = 80)
  z <- nemeton::test_de_crise(u, stock_carbone = 80, prix_carbone = 250)
  h <- .html263(.vr_sc_crise_ugf("U1", z, .i263()))
  expect_match(h, .vr_sc_n(z$valeurs$carbone$dC_tCO2_ha, .i263(), 1), fixed = TRUE)
  expect_match(h, .i263()$t("vr_sc_crise_carbone_eur"), fixed = TRUE)
})

test_that("module : rien ne part sans le bouton ; graine transmise ; l'edition ne change pas la simulation", {
  .garde263()
  testthat::skip_if_not_installed("shiny")
  prod <- readRDS(testthat::test_path("fixtures", "valeur_risque_lot2", "production_valeur.rds"))$reference
  sr <- .sr_reel263()
  appels <- new.env(); appels$sim <- list(); appels$prix <- list()
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    lire_inventaire_valeur_risque = function(projet) list(t1 = data.frame(essence = "CHSE"), t0 = NULL),
    p4_prix_lire = function(project, ...) data.frame(code = "CHSE", prix = NA_real_, source = "foret_privee"),
    service_valeur_risque = function(...) list(statut = "complet"),
    service_production_valeur = function(...) prod,
    service_risque_valeur = function(...) sr,
    service_scenarios_simulation = function(sr, n_tirages = 10L, graine = NULL, fourchette = FALSE) {
      appels$sim[[length(appels$sim) + 1L]] <- list(graine = graine, fourchette = fourchette)
      list(valeurs = list(histogramme = data.frame(borne_inf = 0, borne_sup = Inf, libelle = "x", n = 1L)),
           statut = "indicatif", graine = if (is.null(graine)) 42L else graine, controle = list(n_tirages = 1L))
    },
    service_scenarios_tout = function(sr, bilan, production, taux_proprietaire = NULL, prix_carbone = NULL, projet = NULL) {
      appels$prix[[length(appels$prix) + 1L]] <- prix_carbone
      list(climat = NULL, crise = NULL, regret = NULL, bilan = NULL, erreurs = list())
    })
  as <- shiny::reactiveValues(current_project = list(id = "p", path = tempfile("vr")))
  q <- rlang::quo({
    session$setInputs(calculer = 1)
    expect_length(appels$sim, 0L)
    session$setInputs(sc_graine = NA, sc_fourchette = TRUE, sc_edition = "fs_2025")
    session$setInputs(sc_simuler = 1)
    expect_length(appels$sim, 1L)
    expect_null(appels$sim[[1]]$graine)
    expect_true(appels$sim[[1]]$fourchette)
    session$setInputs(sc_graine = 42, sc_simuler = 2)
    expect_identical(appels$sim[[2]]$graine, 42L)
    n_avant <- length(appels$prix)
    session$setInputs(sc_edition = "fs_2019")
    expect_gt(length(appels$prix), n_avant)
    expect_identical(appels$prix[[length(appels$prix)]], list(edition = "fs_2019"))
    expect_length(appels$sim, 2L)
    expect_false(is.null(simulation()))
  })
  rlang::inject(shiny::testServer(nemetonshiny:::mod_valeur_risque_server, !!q, args = list(app_state = as)))
})
