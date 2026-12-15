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
  expect_false(grepl(">0 &euro;|>0 €|>0,00", hn))      # NA jamais 0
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

# --- Vrai chemin projet -> coeur, SANS faux ---------------------------------------------------
.sr_reel263 <- function() {
  p <- .p4_projet_ref(ndp = 3L)
  p$indicators_sf$species <- c("QURO", "FASY", "PIAB", "QURO", "FASY")
  u <- .vr_ugf_risque(p)
  testthat::skip_if(is.null(u), "aucune UGF a vocation")
  ugf <- u[setdiff(names(u), "signal_seulement")]
  list(risque = nemeton::risque_valeur(ugf), ugf = ugf, rotation = list(), avertissements = list())
}

test_that("vrai chemin : UGF de P4 -> risque_valeur() -> coefficient_climatique(), test_de_crise(), simulation", {
  .garde263()
  sr <- .sr_reel263()
  cl <- service_scenarios_climat(sr)
  expect_equal(cl$tendance_observee$valeurs$k_climat, 0.96)
  expect_length(cl$central$valeurs$delta_k, nrow(sr$ugf))
  # k = 1 redonne la decision de la vue Risque (le coeur le controle ; la vue l'a branche)
  expect_false(identical(cl$central$controle$k_egal_1_redonne_lot3, FALSE))
  cr <- service_scenarios_crise(sr)
  expect_identical(names(cr), as.character(sr$ugf$id_ugf))
  expect_false(any(vapply(cr, inherits, NA, "error")))
  expect_true(all(is.finite(vapply(cr, function(z) z$valeurs$perte_physique, 0))))
  sim <- service_scenarios_simulation(sr, n_tirages = 200L, graine = 7L)
  expect_identical(sim$graine, 7L)
  expect_identical(sum(sim$valeurs$histogramme$n), 200L)
  expect_null(sim$valeurs$T)
  # la graine est tiree et rendue quand elle n'est pas donnee
  expect_true(is.integer(service_scenarios_simulation(sr, n_tirages = 100L)$graine))
  h <- .html263(.vr_sc_ui(list(climat = cl, crise = cr, erreurs = list()), sim, .i263(), ids = as.character(sr$ugf$id_ugf)))
  expect_match(h, "7", fixed = TRUE)
})

test_that("vrai chemin : classes de la production reelle du lot 2 -> tableau_regret() -> bilan_elargi()", {
  .garde263()
  prod <- readRDS(testthat::test_path("fixtures", "valeur_risque_lot2", "production_valeur.rds"))$reference
  sr <- .sr_reel263()
  cl <- .vr_sc_classes(prod, sr)
  expect_true(is.data.frame(cl) && nrow(cl) > 1L)
  expect_true(all(c("classe", "capital", "gain_valeur", "pertes_retirees") %in% names(cl)))
  tr <- service_scenarios_regret(prod, sr, taux_proprietaire = 0.02, crise = service_scenarios_crise(sr))
  expect_true(is.matrix(tr$valeurs$regret))   # matrice, calculee ou NA nommee : jamais une erreur
  expect_false(is.null(tr))
  be <- service_scenarios_bilan_elargi(list(), prod)
  expect_true(is.list(be$carbone))
  expect_null(service_scenarios_regret(list(), sr))        # sans classe : NULL, dit a l'ecran
  expect_match(.html263(.vr_sc_regret_ui(NULL, .i263())), .i263()$t("vr_sc_regret_sans_classes"), fixed = TRUE)
})
