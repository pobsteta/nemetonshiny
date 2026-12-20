# Mission 249 : vue \u00ab Production de valeur \u00bb (spec 076, lot 2). La vue affiche ce
# que rend nemeton::production_valeur() ; elle ne recalcule rien.
#
# Fixtures : retours REELS de nemeton::production_valeur() (nemeton a origin/main,
# 2026.12.11.9000), sur les jeux d'essai du coeur (foret fictive L2-A : 10 ha, chene
# sessile ; 121,37 et 213,91 EUR/ha/an, 10 700 EUR). Produits par
# fixtures/valeur_risque_lot2/genere.R (mode : voir son en-tete), enregistres dans
# fixtures/valeur_risque_lot2/production_valeur.rds. Aucun chiffre ecrit a la main ;
# les tests ne changent un champ que pour isoler un cas, et le disent.

.html249 <- function(x) paste(as.character(htmltools::as.tags(x)), collapse = " ")
.nb <- "\u00a0"

.reel249 <- function() {
  readRDS(testthat::test_path("fixtures", "valeur_risque_lot2", "production_valeur.rds"))
}
# Ajoute ce que le service ajoute autour du retour du coeur.
.cas249 <- function(nom, sommier = TRUE) {
  r <- .reel249()[[nom]]
  r$avertissements <- list()
  r$avec_sommier <- sommier
  r
}
.ref249 <- function() .cas249("reference")
.mes249 <- function() .cas249("mesure")

test_that("les fixtures sont de vrais retours du coeur (pas de chiffre invent\u00e9)", {
  x <- .reel249()
  expect_equal(x$reference$production$delta_eur_ha_an, 121.3681, tolerance = 1e-6)
  expect_equal(x$mesure$production$delta_eur_ha_an, 213.9122, tolerance = 1e-6)
  expect_equal(x$mesure$production$croissance_valeur_eur, 10700)
  expect_true(all(c("statut", "mode", "taux_fonctionnement", "prelevement") %in% names(x$mesure)))
  expect_null(x$reference$source_table)   # le coeur ne rend aucun champ source_table
})

test_that("jeu d'essai du brief : 121,37 et 213,91 \u20ac/ha/an, 10 700 \u20ac (fr, en)", {
  fr <- get_i18n("fr")
  h <- .html249(.vr_prod_ui(.ref249(), fr))
  expect_match(h, paste0("121,37", .nb, "\u20ac"), fixed = TRUE)
  expect_match(h, "Accroissement de r\u00e9f\u00e9rence", fixed = TRUE)
  m <- .html249(.vr_prod_ui(.mes249(), fr))
  expect_match(m, paste0("213,91", .nb, "\u20ac"), fixed = TRUE)
  expect_match(m, paste0("10", .nb, "700", .nb, "\u20ac"), fixed = TRUE)
  expect_match(m, "Accroissement net", fixed = TRUE)
  en <- .html249(.vr_prod_ui(.mes249(), get_i18n("en")))
  expect_match(en, "213.91", fixed = TRUE)
  expect_match(en, "10,700", fixed = TRUE)
})

test_that("libell\u00e9s impos\u00e9s ; jamais le mot \u00ab prix \u00bb pour l'effet de composition", {
  fr <- get_i18n("fr")
  h <- .html249(.vr_prod_ui(.mes249(), fr))
  for (l in c("Effet de volume", "Effet de composition (bois mieux pay\u00e9s)",
              "Taux de fonctionnement", "Taux de pr\u00e9l\u00e8vement", "avant prise en compte du risque"))
    expect_match(h, l, fixed = TRUE)
  expect_match(h, "indicatif (recrutement non s\u00e9par\u00e9)", fixed = TRUE)
  expect_false(grepl("effet prix", h, ignore.case = TRUE))
  expect_false(grepl("effet de prix", h, ignore.case = TRUE))
  for (k in c("vr_prod_volume", "vr_prod_composition", "vr_prod_comp_indic", "vr_prod_comp_non_mes"))
    expect_false(grepl("\\bprix\\b", fr$t(k), ignore.case = TRUE) &&
                 !grepl("grille de prix", fr$t(k)))
})

test_that("fourchette (r\u00e9elle, \u00e9chantillonnage) et info P4", {
  fr <- get_i18n("fr")
  r <- .cas249("mesure_echantillon")
  expect_length(r$fourchette$delta_eur_ha_an, 2)
  h <- .html249(.vr_prod_ui(r, fr))
  expect_match(h, "Fourchette", fixed = TRUE)
  expect_match(h, .vr_prod_eur2(r$fourchette$delta_eur_ha_an[2], fr), fixed = TRUE)
  expect_match(.html249(.vr_prod_ui(.mes249(), fr)), "gain en valeur de l", fixed = TRUE)
})

test_that("\u03b4 < 0 (retour r\u00e9el) : d\u00e9croissance nette", {
  fr <- get_i18n("fr")
  r <- .cas249("mesure_negative")
  expect_lt(r$production$delta_eur_ha_an, 0)
  h <- .html249(.vr_prod_ui(r, fr))
  expect_match(h, "D\u00e9croissance nette", fixed = TRUE)
  expect_match(h, "\u2212111,95", fixed = TRUE)
  expect_false(grepl("D\u00e9croissance nette", .html249(.vr_prod_ui(.mes249(), fr))))
})

test_that("NA : \u00ab non disponible \u00bb, jamais 0 (taux de pr\u00e9l\u00e8vement NA du retour r\u00e9el)", {
  fr <- get_i18n("fr")
  r <- .ref249()
  expect_true(is.na(r$prelevement$taux_volume))
  h <- .html249(.vr_prod_ui(r, fr))
  expect_match(h, "non disponible", fixed = TRUE)
  expect_false(grepl(paste0("0,00", .nb, "\u20ac|0", .nb, "%"), h))
  expect_false(grepl(">NA<|NA ", h))
  expect_equal(.vr_prod_eur2(NA_real_, fr), "non disponible")
})

test_that("composition non mesurable (retour r\u00e9el) : message de la grille, pas 0 %", {
  fr <- get_i18n("fr")
  r <- .cas249("mesure_echantillon")
  expect_true("part_composition_non_mesurable" %in% r$indicatif_raisons)
  expect_true(is.na(r$production$part_composition_eur_ha_an))
  h <- .html249(.vr_prod_ui(r, fr))
  expect_match(h, "n'a pas de classes de diam\u00e8tre", fixed = TRUE)
  expect_false(grepl("0\\s*%", sub("100 %", "", h)))
})

test_that("sans table ni second inventaire (retour r\u00e9el) : production non calculable", {
  fr <- get_i18n("fr")
  r <- .cas249("sans_accroissement")
  h <- .html249(.vr_prod_ui(r, fr))
  expect_match(h, "Production non calcul", fixed = TRUE)
  expect_match(h, "sans table d'accroissement", fixed = TRUE)
  expect_false(grepl("complet", h))
})

test_that("sans sommier : le dit ; tableaux : niveau, m\u00e9thode, variation nette", {
  fr <- get_i18n("fr")
  sans <- .cas249("mesure_sans_sommier", sommier = FALSE)
  expect_match(.html249(.vr_prod_ui(sans, fr)), "Sans sommier", fixed = TRUE)
  expect_false(grepl("Sans sommier", .html249(.vr_prod_ui(.mes249(), fr))))
  h <- .html249(.vr_prod_ui(.mes249(), fr))
  expect_match(h, "Niveau : arbre", fixed = TRUE)
  expect_match(h, "nette du retrait des ventes non exploit\u00e9es", fixed = TRUE)
  expect_match(h, "celle du bilan ci-dessus est brute", fixed = TRUE)
  expect_match(h, "Pas de parts de volume", fixed = TRUE)
  cl <- .mes249()
  cl$par_classe$niveau <- "classe"           # cas isole : on change seulement le niveau
  cl$par_classe$methode_passage <- "passage"
  expect_match(.html249(.vr_prod_ui(cl, fr)), "pas comparable", fixed = TRUE)
})

test_that("effet des cours : pour m\u00e9moire, ou non mesur\u00e9 sans prix_t0 ; \u00e9cart seulement si deux modes", {
  fr <- get_i18n("fr")
  m <- .mes249()
  expect_true(is.na(m$effet_des_cours$reevaluation_pour_memoire_eur))
  expect_match(.html249(.vr_prod_ui(m, fr)), "Non mesur\u00e9", fixed = TRUE)
  m$effet_des_cours$reevaluation_pour_memoire_eur <- 1234   # cas isole : avec prix_t0
  expect_match(.html249(.vr_prod_ui(m, fr)), paste0("1", .nb, "234", .nb, "\u20ac"), fixed = TRUE)
  expect_match(.html249(.vr_prod_ui(m, fr)), "Pour m\u00e9moire", fixed = TRUE)
  expect_false(grepl("R\u00e9f\u00e9rence \u2212 mesur", .html249(.vr_prod_ui(.mes249(), fr))))
  deux <- .cas249("mesure_et_reference")
  expect_length(deux$ecart_reference_mesure_causes, 3)
  h <- .html249(.vr_prod_ui(deux, fr))
  expect_match(h, "\u00c9cart r\u00e9f\u00e9rence \u2212 mesur\u00e9", fixed = TRUE)
  expect_match(h, paste0("\u221292,54", .nb, "\u20ac"), fixed = TRUE)
  expect_match(h, "vigueur des arbres sains", fixed = TRUE)
})

test_that("r\u00e9f\u00e9rence : brut, arbres sains, non comparable \u00e0 l'IFN", {
  fr <- get_i18n("fr")
  expect_match(.html249(.vr_prod_ui(.ref249(), fr)),
               "Brut, arbres sains, non comparable \u00e0 l'IFN", fixed = TRUE)
  expect_false(grepl("non comparable \u00e0 l'IFN", .html249(.vr_prod_ui(.mes249(), fr))))
})

# --- Reprise 1 : points de la relecture --------------------------------------

test_that("1. sans_second_inventaire = mode de r\u00e9f\u00e9rence calcul\u00e9, sans r\u00e9serve (fr, en)", {
  r <- .ref249()
  expect_identical(r$statut, "sans_second_inventaire")
  fr <- .vr_prod_statut_texte(r, get_i18n("fr"))
  expect_match(fr, "sans r\u00e9serve", fixed = TRUE)
  expect_false(grepl("non calculable", fr))
  en <- .vr_prod_statut_texte(r, get_i18n("en"))
  expect_match(en, "without reservation", fixed = TRUE)
  expect_false(grepl("not computable", en))
  expect_false(grepl("Statut : [^<]*non calculable", .html249(.vr_prod_ui(r, get_i18n("fr")))))
})

test_that("2. d\u00e9nominateur et source du taux r traduits, plus de code brut", {
  for (lg in c("fr", "en")) {
    i <- get_i18n(lg)
    hm <- .html249(.vr_prod_ui(.mes249(), i))
    hr <- .html249(.vr_prod_ui(.ref249(), i))
    for (h in c(hm, hr)) {
      expect_false(grepl("capital_moyen", h), info = lg)
      expect_false(grepl("vc_t1", h), info = lg)
    }
    expect_match(hm, i$t("vr_prod_den_capital_moyen"), fixed = TRUE)   # mesure : capital moyen
    expect_match(hr, i$t("vr_prod_den_vc_t1"), fixed = TRUE)           # reference : Vc t1
    expect_false(grepl(i$t("vr_prod_den_capital_moyen"), hr, fixed = TRUE))
    expect_match(hm, i$t("valeur_risque_taux_voc"), fixed = TRUE)      # source : vocation
  }
  prop <- .cas249("reference_taux_proprietaire")
  expect_identical(prop$taux_fonctionnement$source_taux_r, "proprietaire")
  for (lg in c("fr", "en")) {
    i <- get_i18n(lg)
    h <- .html249(.vr_prod_ui(prop, i))
    expect_match(h, i$t("valeur_risque_taux_prop"), fixed = TRUE)
    expect_false(grepl(">proprietaire<|: proprietaire", h))
  }
  # code inconnu : affiche tel quel plut\u00f4t que de le perdre
  expect_equal(.vr_prod_denominateur("autre_code", get_i18n("fr")), "autre_code")
  expect_equal(.vr_prod_denominateur(NA, get_i18n("fr")), "non disponible")
})

test_that("3. taux r par vocation \u00e0 plusieurs valeurs : fourchette min \u2013 max, jamais \u00ab non disponible \u00bb", {
  r <- .cas249("reference_vocations")
  expect_gt(length(unique(r$taux_fonctionnement$taux_r)), 1L)
  fr <- get_i18n("fr")
  attendu <- paste0("1", .nb, "% \u2013 3", .nb, "%")
  expect_equal(.vr_prod_taux_r(r$taux_fonctionnement$taux_r, fr), attendu)
  h <- .html249(.vr_prod_ui(r, fr))
  expect_match(h, paste0("Taux r utilis\u00e9 : ", attendu), fixed = TRUE)
  expect_false(grepl("Taux r utilis\u00e9 : non disponible", h, fixed = TRUE))
  expect_equal(.vr_prod_taux_r(c(U1 = 0.03, U2 = NA), fr), paste0("3", .nb, "%"))   # NA ignore
  expect_equal(.vr_prod_taux_r(c(U1 = NA_real_, U2 = NA), fr), "non disponible")
  expect_equal(.vr_prod_taux_r(0.03, get_i18n("en")), paste0("3", .nb, "%"))
})

test_that("4. D89 : \u00ab net de la mortalit\u00e9 \u00bb en mode mesur\u00e9 seulement ; en r\u00e9f\u00e9rence, brut, arbres sains", {
  for (lg in c("fr", "en")) {
    i <- get_i18n(lg)
    hm <- .html249(.vr_prod_ui(.mes249(), i))
    hr <- .html249(.vr_prod_ui(.ref249(), i))
    expect_match(hm, i$t("vr_prod_net_de_sans_sin"), fixed = TRUE)   # fixture reelle : sans fichier de sinistres
    expect_false(grepl(i$t("vr_prod_net_de"), hr, fixed = TRUE), info = lg)
    expect_false(grepl(i$t("vr_prod_net_de_sans_sin"), hr, fixed = TRUE), info = lg)
    expect_match(hr, i$t("vr_prod_brut_sain"), fixed = TRUE)
    expect_false(grepl(i$t("vr_prod_brut_sain"), hm, fixed = TRUE), info = lg)
  }
  expect_match(.html249(.vr_prod_ui(.ref249(), get_i18n("fr"))),
               "Brut, arbres sains (table de r\u00e9f\u00e9rence)", fixed = TRUE)
  expect_match(.html249(.vr_prod_ui(.ref249(), get_i18n("en"))),
               "Gross, healthy trees (reference table)", fixed = TRUE)
})

test_that("5a. aucune lecture de r$source_table ; 5b. statut indicatif sans raison : pas de tiret seul", {
  fr <- get_i18n("fr")
  r <- .ref249()
  r$source_table <- "ne doit pas etre lu"
  h <- .html249(.vr_prod_ui(r, fr))
  expect_false(grepl("ne doit pas etre lu", h, fixed = TRUE))
  expect_false(grepl("Table d'accroissement", h, fixed = TRUE))
  i <- .cas249("mesure_echantillon")
  i$indicatif_raisons <- character(0)
  t <- .vr_prod_statut_texte(i, fr)
  expect_equal(t, "Statut : indicatif.")
  expect_false(grepl("\u2014\\s*$", t))
  t_en <- .vr_prod_statut_texte(i, get_i18n("en"))
  expect_false(grepl("\u2014\\s*$", t_en))
  # avec raisons : la liste suit le tiret
  expect_match(.vr_prod_statut_texte(.cas249("mesure_negative"), fr), "\u2014 ", fixed = TRUE)
})

test_that("5c. avertissements du lot 1 non relay\u00e9s deux fois : la vue ne montre que nemeton_vr_prod_*", {
  fr <- get_i18n("fr")
  lot1 <- list(classes = c("nemeton_vr_deflateur_annee_non_publiee", "warning", "condition"),
               message = "english lot 1")
  lot2 <- list(classes = c("nemeton_vr_prod_precomptage", "warning", "condition"),
               message = "english lot 2")
  for (cas in c("mesure", "sans_accroissement")) {
    r <- .cas249(cas)
    r$avertissements <- list(lot1, lot2)
    h <- .html249(.vr_prod_ui(r, fr))
    expect_match(h, "pr\u00e9comptage", fixed = TRUE)
    expect_false(grepl(fr$t("valeur_risque_av_defl_ann"), h, fixed = TRUE), info = cas)
    expect_false(grepl("english", h), info = cas)
  }
  expect_length(.vr_prod_avertissements(list(lot1, lot2)), 1L)
  expect_length(.vr_prod_avertissements(NULL), 0L)
})

test_that("statuts et raisons traduits dans les deux langues", {
  raisons <- c("part_composition_non_mesurable", "vente_sans_volume", "tarif_different",
    "precomptage_different", "coupes_apres_inventaire", "accroissement_net_negatif",
    "recrutement_non_separe", "deflateur_annee_non_publiee", "gradient_prix_negatif",
    "ecorce_sous_ecorce", "prix_date_apres_t1", "essence_nouvelle", "essence_disparue",
    "tarif_absent", "prix_classe_suivante_absent", "accroissement_absent",
    "id_placette_absent", "fourchette_non_calculable", "ventes_sans_lot_recentes")
  for (lg in c("fr", "en")) {
    i <- get_i18n(lg)
    for (x in raisons) {
      k <- .vr_prod_cle_raison(x)
      expect_false(is.null(k), info = x)
      expect_false(identical(i$t(k), k), info = paste(lg, x))
    }
    for (st in c("complet", "indicatif", "sans_second_inventaire", "sans_accroissement",
                 "croissance_nulle_ou_negative")) {
      t <- .vr_prod_statut_texte(list(statut = st, indicatif_raisons = raisons[1]), i)
      expect_false(grepl("^vr_prod|^valeur_risque", t), info = st)
    }
  }
  expect_match(.vr_prod_statut_texte(list(statut = "indicatif",
    indicatif_raisons = c("tarif_absent", "inconnue_x")), get_i18n("fr")), "inconnue_x", fixed = TRUE)
})

test_that("cl\u00e9s vr_prod_* : fr et en pr\u00e9sentes, NMT \u2264 30 caract\u00e8res", {
  cles <- grep("^vr_prod_", names(TRANSLATIONS), value = TRUE)
  expect_gt(length(cles), 60)
  for (k in cles) {
    expect_lte(nchar(k), 30)
    expect_true(nzchar(TRANSLATIONS[[k]]$fr) && nzchar(TRANSLATIONS[[k]]$en), info = k)
  }
})

test_that("conditions nemeton_vr_prod_* relay\u00e9es dans la langue de l'utilisateur", {
  w <- function(cl) list(classes = c(cl, "warning", "condition"), message = "english text from core")
  for (cl in c("accroissement_absent", "classe_sans_prix", "essence_nouvelle",
               "essence_hors_inventaire", "precomptage")) {
    for (lg in c("fr", "en")) {
      t <- .vr_textes_avertissements(list(w(paste0("nemeton_vr_prod_", cl))), get_i18n(lg))
      expect_false(grepl("english text", t), info = cl)
    }
  }
  for (cl in c("accroissement_colonne", "accroissement_invalide", "tarif_invalide")) {
    k <- .vr_cle_erreur(c(paste0("nemeton_vr_prod_", cl), "error", "condition"))
    expect_false(is.null(k))
    expect_false(identical(get_i18n("fr")$t(k), k))
  }
  # conditions du lot 1 toujours relay\u00e9es
  expect_equal(.vr_cle_erreur("nemeton_vr_taux_invalide"), "valeur_risque_err_taux")
  expect_equal(.vr_cle_erreur("nemeton_vr_deflateur_manquant"), "valeur_risque_err_defl")
  r <- .mes249()
  r$avertissements <- list(w("nemeton_vr_prod_precomptage"))
  expect_match(.html249(.vr_prod_ui(r, get_i18n("fr"))), "pr\u00e9comptage", fixed = TRUE)
})

test_that("service : appelle production_valeur() sans table d'accroissement ni tarif", {
  vu <- new.env()
  testthat::local_mocked_bindings(
    lire_inventaire_valeur_risque = function(projet) list(t1 = data.frame(x = 1), t0 = NULL, info = NULL),
    chemin_paquet_flux = function(projet) NULL,
    .vr_date_calcul = function() as.Date("2025-12-31"),
    .vr_coeur = function(nom) {
      if (identical(nom, "production_valeur")) {
        return(function(...) {
          vu$args <- list(...)
          rlang::warn("x", class = "nemeton_vr_prod_precomptage")
          list(statut = "complet", mode = "reference")
        })
      }
      NULL
    })
  r <- service_production_valeur(list(path = "p"), taux_proprietaire = 0.02)
  expect_null(vu$args$accroissement_diametre)
  expect_null(vu$args$tarif_volume)
  expect_equal(vu$args$taux_proprietaire, 0.02)
  expect_false(r$avec_sommier)
  expect_true("nemeton_vr_prod_precomptage" %in% r$avertissements[[1]]$classes)
})

test_that("service : c\u0153ur sans production_valeur() -> erreur vr_coeur_absent traduite", {
  testthat::local_mocked_bindings(.vr_coeur = function(nom) NULL)
  e <- tryCatch(service_production_valeur(list(path = "p")), error = function(e) e)
  expect_s3_class(e, "vr_coeur_absent")
  expect_match(get_i18n("fr")$t("vr_prod_err_coeur"), "2026.12.11", fixed = TRUE)
})

test_that("module : le panneau rend la vue apr\u00e8s Calculer, et l'erreur du c\u0153ur n'efface pas le bilan", {
  testthat::local_mocked_bindings(
    service_valeur_risque = function(projet, ...) list(statut = "complet", bilan = NULL),
    lire_inventaire_valeur_risque = function(projet) list(t1 = data.frame(essence = "CHSE"), t0 = NULL, info = NULL),
    service_production_valeur = function(projet, ...) .mes249())
  app_state <- shiny::reactiveValues(current_project = list(path = tempdir()), language = "fr")
  shiny::testServer(mod_valeur_risque_server, args = list(app_state = app_state), {
    session$setInputs(source_t1 = "placettes", source_t0 = "aucun", calculer = 1)
    h <- paste(as.character(output$production_panel$html), collapse = " ")
    expect_match(h, paste0("213,91", .nb, "\u20ac"), fixed = TRUE)
  })
  testthat::local_mocked_bindings(
    service_production_valeur = function(projet, ...) {
      stop(structure(class = c("vr_coeur_absent", "error", "condition"), list(message = "x", call = NULL)))
    })
  shiny::testServer(mod_valeur_risque_server, args = list(app_state = app_state), {
    session$setInputs(source_t1 = "placettes", source_t0 = "aucun", calculer = 1)
    h <- paste(as.character(output$production_panel$html), collapse = " ")
    expect_match(h, "2026.12.11", fixed = TRUE)
    expect_null(output$message_erreur)
  })
})

test_that("le texte \u00ab net de \u00bb suit les pertes catastrophiques du c\u0153ur (sortie r\u00e9elle, comptes_actifs modifi\u00e9s)", {
  r <- .cas249("mesure")                              # retour r\u00e9el du c\u0153ur : sans fichier de sinistres
  expect_null(r$comptes_actifs)
  avec <- r
  avec$comptes_actifs <- list(pertes_catastrophiques = 1200, pertes_catastrophiques_m3 = 30,
                              pertes_naturelles = NA_real_)   # forme du c\u0153ur (vr_bilan.R) avec sinistres complets
  sans_na <- r
  sans_na$comptes_actifs <- list(pertes_catastrophiques = NA_real_)  # fichier non exhaustif : NA
  for (lg in c("fr", "en")) {
    i <- get_i18n(lg)
    h <- function(x) .html249(.vr_prod_ui(x, i))
    expect_match(h(avec), i$t("vr_prod_net_de"), fixed = TRUE)
    expect_false(grepl(i$t("vr_prod_net_de_sans_sin"), h(avec), fixed = TRUE))
    for (x in list(r, sans_na)) {
      expect_match(h(x), i$t("vr_prod_net_de_sans_sin"), fixed = TRUE)
      expect_false(grepl(i$t("vr_prod_net_de"), h(x), fixed = TRUE))
    }
  }
  # contre-\u00e9preuve chiffr\u00e9e : 3 cas x 2 langues = 6 choix de texte ; un choix fixe en rate la moiti\u00e9
  expect_identical(c(.vr_prod_sinistres_a_part(avec), .vr_prod_sinistres_a_part(r),
                     .vr_prod_sinistres_a_part(sans_na)), c(TRUE, FALSE, FALSE))
})
