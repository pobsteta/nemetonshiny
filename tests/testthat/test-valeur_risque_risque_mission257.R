# Mission 257 : vue "Risque" (spec 076, lot 3). La vue affiche ce que rendent
# nemeton::risque_valeur() et nemeton::temps_rotation_capital() ; elle ne recalcule rien.
#
# Fixtures : retours REELS du coeur (nemeton 2026.12.12), produits par
# fixtures/valeur_risque_lot3/genere.R puis enregistres dans retours.rds. Aucun
# chiffre ecrit a la main ; un test ne change un champ que pour isoler un cas, et le dit.


.html257 <- function(x) paste(as.character(htmltools::as.tags(x)), collapse = " ")
.reel257 <- function() readRDS(testthat::test_path("fixtures", "valeur_risque_lot3", "retours.rds"))

# Resultat de service_risque_valeur() a partir d'un retour reel du coeur.
.sr257 <- function(nom_risque, nom_rot, ids) {
  x <- .reel257()
  rot <- stats::setNames(rep(list(x[[nom_rot]]), length(ids)), ids)
  list(risque = x[[nom_risque]], rotation = rot, rotation_echecs = character(),
       ugf = data.frame(id_ugf = ids, stringsAsFactors = FALSE),
       source_accroissement = character(), avertissements = list())
}
.bilan257 <- function(cata = NA_real_, nat = NA_real_, src = NA_character_) {
  list(comptes_actifs = list(pertes_catastrophiques = cata, pertes_naturelles = nat,
                             pertes_naturelles_source = src))
}

test_that("les fixtures sont de vrais retours du coeur", {
  x <- .reel257()
  expect_true(all(c("ell", "perte_si_sinistre", "decision", "calage", "statut") %in% names(x$risque_sans_ifn)))
  expect_identical(names(x$rotation_p4$vol), c("brut", "net_fond", "net_risque"))
  expect_identical(names(x$rotation_p4$val), c("reference", "mesure", "net"))
  expect_identical(dim(x$risque_sans_ifn$ell$central), c(2L, 4L))
})

test_that("libell\u00e9s impos\u00e9s, fr et en : ind\u00e9pendance, indicatif, hypoth\u00e8ses", {
  sr <- .sr257("risque_sans_ifn", "rotation_p4", c("U1", "U2"))
  fr <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(fr, "Les al\u00e9as et les ann\u00e9es sont suppos\u00e9s ind\u00e9pendants", fixed = TRUE)
  expect_match(fr, "Statut indicatif", fixed = TRUE)
  expect_match(fr, "Perte si sinistre", fixed = TRUE)
  en <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("en")))
  expect_match(en, "Hazards and years are assumed independent", fixed = TRUE)
  expect_match(en, "Indicative status", fixed = TRUE)
  expect_false(grepl("al\u00e9as", en, fixed = TRUE))
})

test_that("perte par al\u00e9a et sa port\u00e9e ; \u2113 en fourchette (valeurs du coeur)", {
  x <- .reel257()$risque_sans_ifn
  sr <- .sr257("risque_sans_ifn", "rotation_p4", c("U1", "U2"))
  h <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  nb <- "\u00a0"
  expect_match(h, paste0("5", nb, "760", nb, "\u20ac"), fixed = TRUE)   # perte_si_sinistre incendie U1
  expect_match(h, paste0("57", nb, "600", nb, "\u20ac"), fixed = TRUE)  # pour la for\u00eat
  expect_match(h, "syst\u00e9mique", fixed = TRUE)
  expect_match(h, "localis\u00e9e", fixed = TRUE)
  expect_match(h, "0,24", fixed = TRUE)     # \u2113 bas incendie U1 = 0,0024
  expect_match(h, "0,96", fixed = TRUE)     # \u2113 haut incendie U1 = 0,0096
  expect_equal(x$ell$central[1, "incendie"][[1]], 0.0048)
})

test_that("sans IFN : aucun calage affich\u00e9, raison traduite, jamais de cl\u00e9 brute", {
  sr <- .sr257("risque_sans_ifn", "rotation_p4", c("U1", "U2"))
  h <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(h, "Aucun calage IFN", fixed = TRUE)
  expect_match(h, "table de mortalit\u00e9 IFN absente", fixed = TRUE)
  expect_false(grepl("ifn_mortalite_absente", h, fixed = TRUE))
})

test_that("avec IFN : niveau de calage et du fond affich\u00e9s", {
  sr <- .sr257("risque_calee", "rotation_calee", "U1")
  h <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(h, "niveau ser, niveau du fond ser", fixed = TRUE)
  expect_match(h, "mortalit\u00e9 de fond retir\u00e9e|Mortalit\u00e9 de fond retir\u00e9e")
})

test_that("NA = non disponible avec sa raison, jamais 0 (temps de rotation)", {
  sr <- .sr257("risque_sans_ifn", "rotation_p4", c("U1", "U2"))
  h <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(h, "non disponible (production absente)", fixed = TRUE)
  expect_match(h, "non disponible (pas de table d'accroissement)", fixed = TRUE)
  expect_match(h, "non disponible (un seul inventaire", fixed = TRUE)
  # cas isole : un temps NA pur ne sort jamais comme "0"
  cel <- .vr_ri_temps(list(bas = NA_real_, central = NA_real_, haut = NA_real_, raison = NA_character_),
                      get_i18n("fr"))
  expect_identical(unlist(cel), rep("non disponible", 3))
  # une borne manquante seulement : les deux autres restent des nombres
  part <- .vr_ri_temps(list(bas = 63.7, central = 156, haut = NA_real_, raison = NA_character_),
                       get_i18n("fr"))
  expect_identical(part[[3]], "non disponible")
  expect_identical(part[[1]], "63,7")
})

test_that("pertes du compte d'actifs : NA = non connu, jamais 0 ; sources traduites", {
  sr <- .sr257("risque_sans_ifn", "rotation_p4", "U1")
  fr <- get_i18n("fr")
  h <- .html257(.vr_ri_ui(sr, .bilan257(), fr))
  expect_match(h, "Pertes catastrophiques", fixed = TRUE)
  expect_match(h, "Pertes catastrophiques</span>\\s*<strong>non disponible</strong>")
  expect_match(h, "Pertes naturelles</span>\\s*<strong>non disponible</strong>")
  expect_false(grepl("Pertes catastrophiques</span>\\s*<strong>0", h))
  expect_match(h, "jamais pr\u00e9sent\u00e9 comme z\u00e9ro", fixed = TRUE)
  expect_match(h, "un sinistre sans UGF", fixed = TRUE)   # limite D99
  h2 <- .html257(.vr_ri_ui(sr, .bilan257(1200, 300, "estime_ifn"), fr))
  expect_match(h2, "estim\u00e9es sur l'IFN", fixed = TRUE)
  expect_match(h2, paste0("1", "\u00a0", "200", "\u00a0", "\u20ac"), fixed = TRUE)
  h3 <- .html257(.vr_ri_ui(sr, .bilan257(0, 0, "observe"), fr))
  expect_match(h3, paste0("0", "\u00a0", "\u20ac"), fixed = TRUE)   # un vrai z\u00e9ro reste un z\u00e9ro
})

test_that("mode p4 : deux jeux de \u2113 dits, jamais m\u00e9lang\u00e9s ; tous les al\u00e9as retir\u00e9s", {
  sr <- .sr257("risque_calee", "rotation_p4_calee", "U1")
  sr$risque$decision$mode_delta <- "p4"      # cas isol\u00e9 : le retour r\u00e9el de risque_calee est en reference
  h <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(h, "ci-dessus sont cal\u00e9s sur l'IFN", fixed = TRUE)
  expect_match(h, "deux jeux distincts", fixed = TRUE)
  expect_match(h, "non cal\u00e9s|non cal\u00e9s")
  expect_match(h, "tous les al\u00e9as sont retir\u00e9s", fixed = TRUE)
  expect_match(h, "mortalit\u00e9 ignor\u00e9e en mode p4", fixed = TRUE)
  expect_false(grepl("exclu de la rotation par d\u00e9faut", h, fixed = TRUE))
})

test_that("hors p4 : l'abroutissement est exclu de la rotation par d\u00e9faut, pas de bandeau p4", {
  sr <- .sr257("risque_calee", "rotation_calee", "U1")
  h <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(h, "exclu de la rotation par d\u00e9faut", fixed = TRUE)
  expect_false(grepl("deux jeux distincts", h, fixed = TRUE))
})

test_that("prix de classe non appliqu\u00e9 : le dit (D43)", {
  sr <- .sr257("risque_sans_ifn", "rotation_p4", "U1")
  sr$rotation$U1$indicatif_raisons <- c(sr$rotation$U1$indicatif_raisons, "prix_classe_non_applique")
  h <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(h, "sans le prix pond\u00e9r\u00e9", fixed = TRUE)
})

test_that("raison inconnue : libell\u00e9 de repli, pas de plantage", {
  fr <- get_i18n("fr")
  expect_match(.vr_ri_raisons("raison_future_du_coeur", fr), "raison non traduite (raison_future_du_coeur)", fixed = TRUE)
  expect_length(.vr_ri_raisons(NULL, fr), 0L)
  sr <- .sr257("risque_sans_ifn", "rotation_p4", "U1")
  sr$risque$indicatif_raisons <- c(sr$risque$indicatif_raisons, "raison_future_du_coeur")
  expect_no_error(.html257(.vr_ri_ui(sr, .bilan257(), fr)))
})

test_that("traductions : toutes les raisons et statuts du brief ont une cl\u00e9 fr et en", {
  brief <- c("prix_classe_non_applique", "second_inventaire_absent", "qualite_non_ventilee",
    "table_accroissement_absente", "mercuriale_classe_qualite_absente", "mercuriale_colonnes_absentes",
    "prix_mercuriale_differents", "delta_reference_absent", "donnee_absente", "rotation_infinie",
    "production_absente", "volume_absent", "ugf_sans_volume", "ugf_sans_risque",
    "part_perdue_volume_absente", "production_synthetique", "accroissement_sains_borne_haute",
    "pertes_catastrophiques_dans_delta", "mortalite_ignoree_mode_p4", "ifn_mortalite_absente",
    "lambda_provisoire", "essence_sans_correspondance", "ser_inconnue", "calage_absent",
    "calage_non_injecte_dans_ell", "r_ref_provisoire")
  cles <- c(paste0("vr_ri_r_", brief), "vr_ri_statut_complet", "vr_ri_statut_indicatif")
  for (k in cles) {
    expect_false(is.null(TRANSLATIONS[[k]]), info = k)
    expect_true(nzchar(TRANSLATIONS[[k]]$fr) && nzchar(TRANSLATIONS[[k]]$en), info = k)
    expect_false(identical(TRANSLATIONS[[k]]$fr, TRANSLATIONS[[k]]$en) && !k %in% c("vr_ri_statut_xx"), info = k)
  }
  ri <- grep("^vr_ri_", names(TRANSLATIONS), value = TRUE)
  expect_gt(length(ri), 80)
  for (k in ri) expect_true(all(c("fr", "en") %in% names(TRANSLATIONS[[k]])), info = k)
})

test_that("\u00e9chantillons du brief : chacun rend la vue sans NA litt\u00e9ral ni 0 pour un NA", {
  skip_if_not(is.function(.vr_coeur("risque_valeur")) && is.function(.vr_coeur("temps_rotation_capital")))
  ech <- c(chene_sessile = "03", epicea = "EPC", pin_maritime = "PM", hetre_frene = "HET")
  ugf <- data.frame(id_ugf = names(ech), vocation = "production", capital = c(12000, 9000, 7000, 8000),
    gain_valeur = c(300, 250, 200, 180), surface_ha = c(10, 5, 8, 6), R1_norm = c(40, 60, 20, 55),
    R2_norm = c(50, 55, 60, 45), R3_norm = c(30, 70, 50, 40), R4_norm = c(80, 90, 70, 60),
    essence = unname(ech), stringsAsFactors = FALSE)
  r <- suppressWarnings(nemeton::risque_valeur(ugf))   # sans sinistres.csv : pertes NA
  rot <- stats::setNames(lapply(seq_len(nrow(ugf)), function(i)
    suppressWarnings(nemeton::temps_rotation_capital(ugf[i, ]))), ugf$id_ugf)
  sr <- list(risque = r, rotation = rot, rotation_echecs = character(), ugf = ugf["id_ugf"],
             source_accroissement = character(), avertissements = list())
  for (lg in c("fr", "en")) {
    h <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n(lg)))
    for (id in ugf$id_ugf) expect_match(h, id, fixed = TRUE)
    expect_false(grepl(">NA<|NA %|NA\u00a0", h), info = lg)
    expect_false(grepl("vr_ri_", h, fixed = TRUE), info = lg)
  }
})

test_that("service : c\u0153ur trop ancien et projet sans UGF => erreurs typ\u00e9es traduites", {
  testthat::local_mocked_bindings(.vr_coeur = function(nom) NULL)
  e <- tryCatch(service_risque_valeur(list(path = tempdir())), error = function(e) e)
  expect_s3_class(e, "vr_coeur_absent")
  expect_identical(.vr_ri_erreur_cle(e), "vr_ri_err_coeur")
  testthat::local_mocked_bindings(.vr_coeur = function(nom) function(...) NULL, .vr_ugf_risque = function(p) NULL)
  e2 <- tryCatch(service_risque_valeur(list(path = tempdir())), error = function(e) e)
  expect_s3_class(e2, "vr_risque_sans_ugf")
  expect_identical(.vr_ri_erreur_cle(e2), "vr_ri_err_sans_ugf")
  for (k in c("vr_ri_err_coeur", "vr_ri_err_sans_ugf", "vr_ri_err_autre")) {
    expect_false(identical(get_i18n("fr")$t(k), get_i18n("en")$t(k)))
  }
})

test_that("service : appelle le c\u0153ur par UGF, un \u00e9chec de rotation est isol\u00e9 et dit", {
  ugf <- data.frame(id_ugf = c("A", "B"), stringsAsFactors = FALSE)
  appels <- list()
  testthat::local_mocked_bindings(
    .vr_ugf_risque = function(p) ugf,
    .vr_ifn_tables = function(p) list(mortalite = "MORT", accroissement = NULL),
    .vr_lire_paquet = function(ch) list(paquet = NULL, avertissements = list()),
    chemin_paquet_flux = function(p) NULL,
    .vr_coeur = function(nom) switch(nom,
      risque_valeur = function(ugf, mortalite, bilan, ...) list(statut = "indicatif", ugf = ugf, mortalite = mortalite),
      temps_rotation_capital = function(ugf, mortalite, accroissement_diametre, ...) {
        if (ugf$id_ugf == "B") stop("boum")
        list(vol = "ok", mortalite = mortalite)
      }))
  sr <- service_risque_valeur(list(path = tempdir()), bilan = list(x = 1))
  expect_identical(sr$risque$mortalite, "MORT")
  expect_identical(sr$rotation$A$mortalite, "MORT")
  expect_null(sr$rotation$B)
  expect_identical(sr$rotation_echecs, "B")
  h <- .html257(.vr_ri_ui(modifyList(sr, list(risque = .reel257()$risque_sans_ifn,
        rotation = list(A = .reel257()$rotation_p4, B = NULL))), .bilan257(), get_i18n("fr")))
  expect_match(h, "n'a pas pu \u00eatre calcul\u00e9 pour : B", fixed = TRUE)
})

test_that("module : la carte Risque est dans l'UI", {
  h <- .html257(mod_valeur_risque_ui("vr"))
  expect_match(h, "vr-risque_panel", fixed = TRUE)
})

# --- Reprise 1 -------------------------------------------------------------------------

test_that("d\u00e9cision NA : \u00ab non disponible \u00bb avec la raison du c\u0153ur, jamais \u00ab stable \u00bb", {
  sr <- .sr257("risque_sans_ifn", "rotation_p4", c("U1", "U2"))
  sr$risque$decision$decision_incertaine <- c(NA, FALSE)   # cas isol\u00e9 : U1 sans d\u00e9cision
  sr$risque$decision$affichee <- c(NA, "recolter")
  sr$risque$indicatif_raisons <- c(sr$risque$indicatif_raisons, "delta_absent")
  h <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(h, "D\u00e9cision non disponible (\u03b4 absent)", fixed = TRUE)
  expect_equal(lengths(regmatches(h, gregexpr("ne change pas sur toute la fourchette", h, fixed = TRUE))), 1L)  # U2 seulement
  hn <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("en")))
  expect_match(hn, "Decision not available (", fixed = TRUE)
})

test_that("d\u00e9cision inconnue du c\u0153ur et source de pertes inconnue : repli avec rep\u00e8re", {
  sr <- .sr257("risque_sans_ifn", "rotation_p4", "U1")
  sr$risque$decision$affichee <- "nouvelle_decision"
  h <- .html257(.vr_ri_ui(sr, .bilan257(1, 1, "source_future"), get_i18n("fr")))
  expect_match(h, "d\u00e9cision non traduite (nouvelle_decision)", fixed = TRUE)
  expect_match(h, "source non reconnue (source_future)", fixed = TRUE)
})

test_that("message des deux jeux de \u2113 : seulement avec un calage IFN, sans nom de fonction", {
  p4 <- function(nom_r, nom_rot) {
    sr <- .sr257(nom_r, nom_rot, "U1"); sr$risque$decision$mode_delta <- "p4"
    .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  }
  expect_false(grepl("deux jeux distincts", p4("risque_sans_ifn", "rotation_p4"), fixed = TRUE))
  h <- p4("risque_calee", "rotation_p4_calee")
  expect_match(h, "deux jeux distincts", fixed = TRUE)
  expect_false(grepl("risque_valeur", h, fixed = TRUE))
})

test_that("sortie du chargement IFN en \u00e9chec : raison nomm\u00e9e et message, jamais \u00ab IFN absente \u00bb", {
  sr <- .sr257("risque_sans_ifn", "rotation_p4", "U1")
  sr$ifn_erreur <- list(raison = "ifn_lecture_echec", message = "t\u00e9l\u00e9chargement impossible")
  fr <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(fr, "Lecture de l'IFN en \u00e9chec : t\u00e9l\u00e9chargement impossible", fixed = TRUE)
  expect_match(fr, "t\u00e9l\u00e9chargement impossible", fixed = TRUE)
  expect_match(fr, "lecture de l'IFN en \u00e9chec", fixed = TRUE)
  expect_false(grepl("table de mortalit\u00e9 IFN absente|Aucun calage IFN", fr))
  en <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("en")))
  expect_match(en, "NFI reading failed", fixed = TRUE)
})

test_that("pertes en m\u00b3 et calage du sommier (statut traduit, valeurs principales)", {
  sr <- .sr257("risque_sans_ifn", "rotation_p4", "U1")
  b <- .bilan257(1200, 300, "observe")
  b$comptes_actifs$pertes_naturelles_m3 <- 42; b$comptes_actifs$pertes_catastrophiques_m3 <- 7
  sr$risque$calage_sommier$statut <- c("calage_non_injecte_dans_ell", "sans_sinistres")
  h <- .html257(.vr_ri_ui(sr, b, get_i18n("fr")))
  expect_match(h, "soit 42 m\u00b3", fixed = TRUE)
  expect_match(h, "soit 7 m\u00b3", fixed = TRUE)
  expect_match(h, "aucun sinistre observ\u00e9", fixed = TRUE)
  sr$risque$calage_sommier$n_evenements <- 3L; sr$risque$calage_sommier$d_obs <- 0.4
  sr$risque$calage_sommier$lambda_obs <- 0.02
  h2 <- .html257(.vr_ri_ui(sr, b, get_i18n("fr")))
  expect_match(h2, "gravit\u00e9 40", fixed = TRUE)
  expect_match(h2, "3 \u00e9v\u00e9nement", fixed = TRUE)
})

test_that("texte du temps net : p4 retire tous les al\u00e9as du temps en valeur seulement", {
  sr <- .sr257("risque_calee", "rotation_p4_calee", "U1"); sr$risque$decision$mode_delta <- "p4"
  h <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(h, "temps net en valeur, abroutissement compris", fixed = TRUE)
  expect_match(h, "le temps en volume retire", fixed = TRUE)
})

# Chemin reel projet -> coeur : p4_calculer() simule, tout le reste est reel.
.projet257 <- function(r5 = TRUE, p4_param = NULL) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(d, "data"))
  saveRDS(data.frame(ug_id = c("U1", "U2"), geom_hash = "x", ser = c("C20", "B11")), file.path(d, "data", "ugf_ser.rds"))
  u <- data.frame(ug_id = c("U1", "U2"), vocation = c("production", NA), p4_capital = c(12000, 8000),
    p4_gain_valeur = c(300, 200), surface_ha = c(10, 5), R1_norm = c(40, 60), R2_norm = c(50, 55),
    R3_norm = c(30, 70), R4_norm = c(80, 90), species = c("CHSE", "EPC"), stringsAsFactors = FALSE)
  u$vocation[2] <- "production"
  if (r5) u$R5_norm <- c(5, 5)
  list(path = d, units = u, metadata = list(p4_parametres = p4_param))
}

test_that(".vr_ugf_risque (chemin r\u00e9el) transmet R1..R5, la SER de chaque UGF et ignore les UGF sans vocation", {
  p <- .projet257()
  testthat::local_mocked_bindings(p4_calculer = function(project, ...) list(units = project$units))
  u <- .vr_ugf_risque(p)
  expect_identical(u$id_ugf, c("U1", "U2"))
  expect_true("R5_norm" %in% names(u))
  expect_equal(u$R5_norm, c(5, 5))
  expect_identical(u$ser, c("C20", "B11"))
  expect_equal(u$capital, c(12000, 8000))
  p$units$vocation[2] <- NA
  expect_identical(.vr_ugf_risque(p)$id_ugf, "U1")
  p$units$R5_norm <- NULL
  expect_false("R5_norm" %in% names(.vr_ugf_risque(p)))
})

test_that("R5 change d et \u2113 de la s\u00e9cheresse (retour r\u00e9el du c\u0153ur)", {
  x <- .reel257()
  expect_false(isTRUE(all.equal(x$risque_sans_ifn$ell$central[, "secheresse_sanitaire"],
                                x$risque_avec_r5$ell$central[, "secheresse_sanitaire"])))
  expect_false(isTRUE(all.equal(x$risque_sans_ifn$d[, "secheresse_sanitaire"],
                                x$risque_avec_r5$d[, "secheresse_sanitaire"])))
  expect_equal(x$risque_sans_ifn$ell$central[, "incendie"], x$risque_avec_r5$ell$central[, "incendie"])
})

test_that("service : taux, statut de for\u00eat, surcharges P4 et SER arrivent au c\u0153ur (risque et rotation)", {
  p <- .projet257(p4_param = list(prix = 1))
  vu <- new.env()
  testthat::local_mocked_bindings(
    p4_calculer = function(project, ...) list(units = project$units),
    .vr_lire_paquet = function(ch) list(paquet = NULL, avertissements = list()),
    .vr_coeur = function(nom) switch(nom,
      risque_valeur = function(...) { vu$r <- list(...); list(statut = "x") },
      temps_rotation_capital = function(...) { vu$t <- list(...); list(statut = "x") }))
  service_risque_valeur(p, bilan = NULL, taux_proprietaire = 0.03, statut_foret = "privee")
  expect_equal(vu$r$taux_proprietaire, 0.03)
  expect_identical(vu$r$statut_foret, "privee")
  expect_identical(vu$r$parametres, list(p4 = list(prix = 1)))
  expect_true(all(c("R5_norm", "ser") %in% names(vu$r$ugf)))
  expect_identical(vu$t$parametres, list(p4 = list(prix = 1)))
  expect_identical(vu$t[[1]]$ser, "B11")   # derniere UGF appelee
  service_risque_valeur(.projet257(), bilan = NULL)
  expect_null(vu$r$parametres)
})

test_that("IFN : charg\u00e9e par le c\u0153ur sur action, mise en cache dans le projet, jamais automatique", {
  p <- .projet257()
  expect_null(.vr_ifn_tables(p)$mortalite)                  # rien sans action : pas de t\u00e9l\u00e9chargement
  appels <- character()
  testthat::local_mocked_bindings(
    .vr_ifn_fn = function(nom) function() { appels <<- c(appels, nom); data.frame(m = nom, source = "IFN 2016") },
    .vr_nemeton_version = function() "2026.12.12")
  r <- service_ifn_charger(p)
  expect_true(r$ok)
  expect_setequal(appels, c("ifn_mortalite", "ifn_accroissement_diametre"))
  x <- .vr_ifn_tables(p)
  expect_identical(x$mortalite$m, "ifn_mortalite")
  expect_identical(x$accroissement$m, "ifn_accroissement_diametre")
  expect_file_exists <- file.exists(file.path(p$path, "data", "ifn_tables.rds"))
  expect_true(expect_file_exists)
  expect_false(file.exists(file.path(p$path, "valeur_risque", "ifn_arbres.csv")))
  # un autre nemeton : cache ignor\u00e9
  testthat::local_mocked_bindings(.vr_nemeton_version = function() "2099.1.1")
  expect_null(.vr_ifn_tables(p)$mortalite)
})

test_that("IFN : un \u00e9chec de lecture est nomm\u00e9 avec le message du c\u0153ur et ne cr\u00e9e pas de cache", {
  p <- .projet257()
  testthat::local_mocked_bindings(
    .vr_ifn_fn = function(nom) function() stop("pas de r\u00e9seau"),
    .vr_nemeton_version = function() "2026.12.12")
  r <- service_ifn_charger(p)
  expect_false(r$ok)
  expect_identical(r$erreur$raison, "ifn_lecture_echec")
  expect_match(r$erreur$message, "pas de r\u00e9seau", fixed = TRUE)
  expect_false(file.exists(file.path(p$path, "data", "ifn_tables.rds")))
})

# Module reellement execute (testServer) ; les services sont remplaces par des enregistreurs.
# `rec` recoit ce que le module leur passe. Remplace (mission 273) les anciens tests qui lisaient le texte
# du source du module.
.module257 <- function(rec, sr_fn = NULL, ifn_fn = NULL, env = parent.frame()) {
  testthat::local_mocked_bindings(
    get_app_options = function() list(language = "fr"),
    lire_inventaire_valeur_risque = function(projet) list(t1 = data.frame(essence = "CHSE"), t0 = NULL, info = NULL),
    p4_prix_lire = function(project, ...) data.frame(code = "CHSE", prix = NA_real_, source = "saisi"),
    service_valeur_risque = function(projet, taux_proprietaire = NULL, ...) {
      rec$bilan_taux <- c(rec$bilan_taux, list(taux_proprietaire)); list(statut = "complet", n = length(rec$bilan_taux))   # n : un bilan neuf invalide la vue Risque
    },
    service_production_valeur = function(...) NULL,
    service_ifn_charger = function(projet) { rec$ifn_appels <- (rec$ifn_appels %||% 0L) + 1L; ifn_fn(projet) },
    service_risque_valeur = function(projet, bilan = NULL, ..., taux_proprietaire = NULL, ifn_erreur = NULL) {
      rec$risque_taux <- c(rec$risque_taux, list(taux_proprietaire))
      rec$risque_ifn_erreur <- c(rec$risque_ifn_erreur, list(ifn_erreur))
      sr_fn()
    },
    service_scenarios_tout = function(sr, bilan, production, taux_proprietaire = NULL, ...) {
      rec$sc_taux <- c(rec$sc_taux, list(taux_proprietaire))
      list(climat = NULL, crise = NULL, regret = NULL, bilan = NULL, erreurs = list())
    },
    .package = "nemetonshiny", .env = env)
}
.projet_as257 <- function(chemin = "chemin_A") shiny::reactiveValues(current_project = list(id = "p", path = chemin))
.panel257 <- function(output) paste(as.character(output$risque_panel$html), collapse = " ")

test_that("module : le bouton Charger l'IFN est dans la carte, jamais lanc\u00e9 sans clic", {
  expect_false(is.null(TRANSLATIONS$vr_ri_ifn_bouton))
  rec <- new.env()
  .module257(rec, sr_fn = function() .sr257("risque_sans_ifn", "rotation_p4", "U1"),
             ifn_fn = function(projet) list(ok = TRUE))
  shiny::testServer(mod_valeur_risque_server, args = list(app_state = .projet_as257()), {
    session$setInputs(calculer = 1)
    session$flushReact()
    expect_match(.panel257(output), "<button[^>]*id=\"[^\"]*-ifn_charger\"")   # le bouton est dans la carte
    expect_match(.panel257(output), "Charger l'IFN", fixed = TRUE)
    expect_null(rec$ifn_appels)                                                 # aucun chargement sans clic
    session$setInputs(ifn_charger = 1)
    expect_identical(rec$ifn_appels, 1L)
  })
})

# --- Reprise 2 -------------------------------------------------------------------------

# Vrai petit projet (ugs + indicators_sf), sans faux de p4_calculer() ni de p4_unites().
.vrai_projet257 <- function(ndp = 3L) {
  p <- .p4_projet_ref(ndp = ndp)
  cols <- unlist(lapply(nemetonshiny:::INDICATOR_FAMILIES, function(f) f$column_names))
  c5 <- nemetonshiny:::.p4_colonne_indicateur("R5", cols)
  if (!is.na(c5)) p$indicators_sf[[c5]] <- 100 - c(60, 50, 70, 40, 55)   # R5_norm = 60, 50, ...
  p$indicators_sf$species <- c("QURO", "FASY", "PIAB", "QURO", "FASY")
  d <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(d, "data"))
  saveRDS(data.frame(ug_id = paste0("ug", 1:5), geom_hash = "x",
                     ser = c("C20", "C20", "B11", "B11", "A10")), file.path(d, "data", "ugf_ser.rds"))
  p$path <- d
  p
}

test_that(".vr_ugf_risque sur un vrai projet : capital, R1..R5, essence, surface et SER arrivent", {
  p <- .vrai_projet257()
  u <- .vr_ugf_risque(p)
  expect_identical(u$id_ugf, paste0("ug", 1:5))
  expect_equal(u$capital, c(14000, 9000, 11000, 4000, 12000))
  expect_equal(u$gain_valeur, c(750, 330, 380, 80, 150))
  expect_equal(u$surface_ha, c(12, 18, 6, 3, 5))
  expect_identical(u$essence, c("QURO", "FASY", "PIAB", "QURO", "FASY"))
  expect_identical(u$ser, c("C20", "C20", "B11", "B11", "A10"))
  expect_equal(u$R1_norm, c(70, 85, 75, 95, 85))
  expect_equal(u$R4_norm, c(80, 50, 85, 60, 70))
  expect_true("R5_norm" %in% names(u))
  expect_equal(u$R5_norm, c(60, 50, 70, 40, 55))
  expect_true(all(u$signal_seulement %in% c(TRUE, FALSE)))
})

test_that("service sur un vrai projet : le tableau envoy\u00e9 \u00e0 risque_valeur() est ce tableau, sans la colonne d'affichage", {
  p <- .vrai_projet257()
  vu <- new.env()
  testthat::local_mocked_bindings(
    .vr_lire_paquet = function(ch) list(paquet = NULL, avertissements = list()),
    .vr_coeur = function(nom) switch(nom,
      risque_valeur = function(ugf, ...) { vu$ugf <- ugf; list(statut = "x") },
      temps_rotation_capital = function(...) list(statut = "x")))
  sr <- service_risque_valeur(p)
  expect_identical(vu$ugf$id_ugf, paste0("ug", 1:5))
  expect_true(all(c("capital", "R5_norm", "essence", "surface_ha", "ser") %in% names(vu$ugf)))
  expect_false("signal_seulement" %in% names(vu$ugf))
  expect_identical(names(sr$signal_seulement), paste0("ug", 1:5))
})

test_that("sous NDP 3 : signal seulement, d\u00e9cision non affich\u00e9e et dit pourquoi ; NDP 3 : affich\u00e9e", {
  sr <- .sr257("risque_sans_ifn", "rotation_p4", c("U1", "U2"))
  sr$signal_seulement <- c(U1 = TRUE, U2 = FALSE)
  fr <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(fr, "sous NDP 3, les donn\u00e9es ne donnent qu'un signal", fixed = TRUE)
  expect_equal(lengths(regmatches(fr, gregexpr("D\u00e9cision affich\u00e9e", fr, fixed = TRUE))), 1L)  # U2 seulement
  expect_match(.html257(.vr_ri_ui(sr, .bilan257(), get_i18n("en"))), "only give a signal", fixed = TRUE)
  # le vrai projet : NDP 2 => signal pour toutes les UGF
  testthat::local_mocked_bindings(.vr_lire_paquet = function(ch) list(paquet = NULL, avertissements = list()))
  s2 <- service_risque_valeur(.vrai_projet257(ndp = 2L))
  expect_true(all(s2$signal_seulement))
})

test_that("IFN : \u00e9chec apr\u00e8s un cache valide => tables conserv\u00e9es dites, niveau de calage gard\u00e9", {
  sr <- .sr257("risque_calee", "rotation_calee", "U1")
  sr$ifn_erreur <- list(raison = "ifn_lecture_echec", message = "r\u00e9seau coup\u00e9")
  sr$ifn_version <- "2026.12.12"
  h <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(h, "tables pr\u00e9c\u00e9dentes conserv\u00e9es : r\u00e9seau coup\u00e9", fixed = TRUE)
  expect_match(h, "niveau ser, niveau du fond ser", fixed = TRUE)
  expect_match(h, "Tables IFN en cache dans le projet (nemeton 2026.12.12)", fixed = TRUE)
  expect_false(grepl("lecture de l'IFN en \u00e9chec", h, fixed = TRUE))   # pas de raison substitu\u00e9e : le calage existe
})

test_that("IFN : cache p\u00e9rim\u00e9 (autre version de nemeton) dit, jamais \u00ab Aucun calage \u00bb muet", {
  p <- .projet257()
  saveRDS(list(mortalite = 1, accroissement = 2, version = "2020.1.1"), file.path(p$path, "data", "ifn_tables.rds"))
  testthat::local_mocked_bindings(.vr_nemeton_version = function() "2026.12.12")
  x <- .vr_ifn_tables(p)
  expect_null(x$mortalite)
  expect_identical(x$perime, "2020.1.1")
  sr <- .sr257("risque_sans_ifn", "rotation_p4", "U1"); sr$ifn_perime <- "2020.1.1"
  h <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(h, "vient de nemeton 2020.1.1 (install\u00e9 : 2026.12.12)", fixed = TRUE)
  expect_false(grepl("Aucun calage IFN", h, fixed = TRUE))
})

test_that("messages conserv\u00e9s : \u00e9chec de rotation et erreur du c\u0153ur", {
  p <- .projet257()
  testthat::local_mocked_bindings(
    p4_calculer = function(project, ...) list(units = project$units),
    .vr_lire_paquet = function(ch) list(paquet = NULL, avertissements = list()),
    .vr_coeur = function(nom) switch(nom, risque_valeur = function(...) list(statut = "x"),
      temps_rotation_capital = function(ugf, ...) stop("table absente")))
  sr <- service_risque_valeur(p)
  expect_identical(unname(sr$rotation_messages[["U1"]]), "table absente")
  sr2 <- modifyList(sr, list(risque = .reel257()$risque_sans_ifn, rotation = list(U1 = NULL, U2 = NULL),
                             rotation_echecs = c("U1", "U2")))
  h <- .html257(.vr_ri_ui(sr2, .bilan257(), get_i18n("fr")))
  expect_match(h, "U1 (table absente)", fixed = TRUE)
})

test_that("module : l'erreur de service_risque_valeur() est dite avec son message, bilan non masqu\u00e9", {
  rec <- new.env()
  .module257(rec, sr_fn = function() stop("table absente du c\u0153ur"))
  shiny::testServer(mod_valeur_risque_server, args = list(app_state = .projet_as257()), {
    session$setInputs(calculer = 1)
    session$flushReact()
    expect_match(.panel257(output), "(table absente du c\u0153ur)", fixed = TRUE)
    expect_false(is.null(resultat()))                       # le bilan reste affich\u00e9
  })
})

test_that("module : erreur d'IFN remise \u00e0 z\u00e9ro au changement de projet ; taux du bilan r\u00e9utilis\u00e9", {
  rec <- new.env()
  # Un objet DIFFERENT a chaque appel (champ `n`) : un reactiveVal ignore une valeur identique, sinon
  # ni la vue Risque ni l'observateur Scenarios ne repartiraient et les assertions seraient vacantes.
  .module257(rec, sr_fn = function() {
               rec$n_sr <- (rec$n_sr %||% 0L) + 1L
               modifyList(.sr257("risque_sans_ifn", "rotation_p4", "U1"), list(n = rec$n_sr))
             },
             ifn_fn = function(projet) list(ok = FALSE, erreur = list(raison = "ifn_lecture_echec", message = "reseau coupe")))
  as <- .projet_as257("chemin_A")
  shiny::testServer(mod_valeur_risque_server, args = list(app_state = as), {
    session$setInputs(taux_proprietaire = 0.03, calculer = 1)
    session$flushReact()
    session$setInputs(ifn_charger = 1)                     # echec de lecture de l'IFN
    expect_identical(rec$risque_ifn_erreur[[length(rec$risque_ifn_erreur)]]$message, "reseau coupe")
    # taux du bilan reutilise : modifier la saisie sans recalculer ne change pas le taux envoye
    session$setInputs(taux_proprietaire = 0.07)
    n_sc <- length(rec$sc_taux)
    session$setInputs(ifn_charger = 2)
    expect_gt(length(rec$sc_taux), n_sc)                   # l'observateur Scenarios est bien reparti
    expect_identical(rec$risque_taux[[length(rec$risque_taux)]], 0.03)
    expect_identical(rec$sc_taux[[length(rec$sc_taux)]], 0.03)
    expect_identical(rec$bilan_taux[[1]], 0.03)
    # autre projet : l'echec du precedent est oublie, puis un nouveau calcul ne le transmet plus
    as$current_project <- list(id = "p", path = "chemin_B")
    session$flushReact()
    session$setInputs(calculer = 2)
    session$flushReact()
    expect_null(rec$risque_ifn_erreur[[length(rec$risque_ifn_erreur)]])
  })
})
