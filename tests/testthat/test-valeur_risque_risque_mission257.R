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

test_that("libellés imposés, fr et en : indépendance, indicatif, hypothèses", {
  sr <- .sr257("risque_sans_ifn", "rotation_p4", c("U1", "U2"))
  fr <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(fr, "Les aléas et les années sont supposés indépendants", fixed = TRUE)
  expect_match(fr, "Statut indicatif", fixed = TRUE)
  expect_match(fr, "Perte si sinistre", fixed = TRUE)
  en <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("en")))
  expect_match(en, "Hazards and years are assumed independent", fixed = TRUE)
  expect_match(en, "Indicative status", fixed = TRUE)
  expect_false(grepl("aléas", en, fixed = TRUE))
})

test_that("perte par aléa et sa portée ; ℓ en fourchette (valeurs du coeur)", {
  x <- .reel257()$risque_sans_ifn
  sr <- .sr257("risque_sans_ifn", "rotation_p4", c("U1", "U2"))
  h <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  nb <- " "
  expect_match(h, paste0("5", nb, "760", nb, "€"), fixed = TRUE)   # perte_si_sinistre incendie U1
  expect_match(h, paste0("57", nb, "600", nb, "€"), fixed = TRUE)  # pour la forêt
  expect_match(h, "systémique", fixed = TRUE)
  expect_match(h, "localisée", fixed = TRUE)
  expect_match(h, "0,24", fixed = TRUE)     # ℓ bas incendie U1 = 0,0024
  expect_match(h, "0,96", fixed = TRUE)     # ℓ haut incendie U1 = 0,0096
  expect_equal(x$ell$central[1, "incendie"][[1]], 0.0048)
})

test_that("sans IFN : aucun calage affiché, raison traduite, jamais de clé brute", {
  sr <- .sr257("risque_sans_ifn", "rotation_p4", c("U1", "U2"))
  h <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(h, "Aucun calage IFN", fixed = TRUE)
  expect_match(h, "table de mortalité IFN absente", fixed = TRUE)
  expect_false(grepl("ifn_mortalite_absente", h, fixed = TRUE))
})

test_that("avec IFN : niveau de calage et du fond affichés", {
  sr <- .sr257("risque_calee", "rotation_calee", "U1")
  h <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(h, "niveau SER, niveau du fond SER", fixed = TRUE)
  expect_match(h, "mortalité de fond retirée|Mortalité de fond retirée")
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
  expect_match(h, "jamais présenté comme zéro", fixed = TRUE)
  expect_match(h, "un sinistre sans UGF", fixed = TRUE)   # limite D99
  h2 <- .html257(.vr_ri_ui(sr, .bilan257(1200, 300, "estime_ifn"), fr))
  expect_match(h2, "estimées sur l'IFN", fixed = TRUE)
  expect_match(h2, paste0("1", " ", "200", " ", "€"), fixed = TRUE)
  h3 <- .html257(.vr_ri_ui(sr, .bilan257(0, 0, "observe"), fr))
  expect_match(h3, paste0("0", " ", "€"), fixed = TRUE)   # un vrai zéro reste un zéro
})

test_that("mode p4 : deux jeux de ℓ dits, jamais mélangés ; tous les aléas retirés", {
  sr <- .sr257("risque_calee", "rotation_p4_calee", "U1")
  sr$risque$decision$mode_delta <- "p4"      # cas isolé : le retour réel de risque_calee est en reference
  h <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(h, "risque_valeur() cale toujours", fixed = TRUE)
  expect_match(h, "deux jeux distincts", fixed = TRUE)
  expect_match(h, "non calés|non calés")
  expect_match(h, "tous les aléas sont retirés", fixed = TRUE)
  expect_match(h, "mortalité ignorée en mode p4", fixed = TRUE)
  expect_false(grepl("exclu de la rotation par défaut", h, fixed = TRUE))
})

test_that("hors p4 : l'abroutissement est exclu de la rotation par défaut, pas de bandeau p4", {
  sr <- .sr257("risque_calee", "rotation_calee", "U1")
  h <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(h, "exclu de la rotation par défaut", fixed = TRUE)
  expect_false(grepl("deux jeux distincts", h, fixed = TRUE))
})

test_that("prix de classe non appliqué : le dit (D43)", {
  sr <- .sr257("risque_sans_ifn", "rotation_p4", "U1")
  sr$rotation$U1$indicatif_raisons <- c(sr$rotation$U1$indicatif_raisons, "prix_classe_non_applique")
  h <- .html257(.vr_ri_ui(sr, .bilan257(), get_i18n("fr")))
  expect_match(h, "sans le prix pondéré", fixed = TRUE)
})

test_that("raison inconnue : libellé de repli, pas de plantage", {
  fr <- get_i18n("fr")
  expect_match(.vr_ri_raisons("raison_future_du_coeur", fr), "raison non traduite (raison_future_du_coeur)", fixed = TRUE)
  expect_length(.vr_ri_raisons(NULL, fr), 0L)
  sr <- .sr257("risque_sans_ifn", "rotation_p4", "U1")
  sr$risque$indicatif_raisons <- c(sr$risque$indicatif_raisons, "raison_future_du_coeur")
  expect_no_error(.html257(.vr_ri_ui(sr, .bilan257(), fr)))
})

test_that("traductions : toutes les raisons et statuts du brief ont une clé fr et en", {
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

test_that("échantillons du brief : chacun rend la vue sans NA littéral ni 0 pour un NA", {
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
    expect_false(grepl(">NA<|NA %|NA ", h), info = lg)
    expect_false(grepl("vr_ri_", h, fixed = TRUE), info = lg)
  }
})

test_that("service : cœur trop ancien et projet sans UGF => erreurs typées traduites", {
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

test_that("service : appelle le cœur par UGF, un échec de rotation est isolé et dit", {
  ugf <- data.frame(id_ugf = c("A", "B"), stringsAsFactors = FALSE)
  appels <- list()
  testthat::local_mocked_bindings(
    .vr_ugf_risque = function(p) ugf,
    .vr_ifn_tables = function(p) list(mortalite = "MORT", accroissement = NULL),
    .vr_lire_paquet = function(ch) list(paquet = NULL, avertissements = list()),
    chemin_paquet_flux = function(p) NULL,
    .vr_coeur = function(nom) switch(nom,
      risque_valeur = function(ugf, mortalite, bilan) list(statut = "indicatif", ugf = ugf, mortalite = mortalite),
      temps_rotation_capital = function(ugf, mortalite, accroissement_diametre) {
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
  expect_match(h, "n'a pas pu être calculé pour : B", fixed = TRUE)
})

test_that("tables IFN : sans export, rien ; avec export, mortalité lue par le cœur et mise en cache", {
  d <- withr::local_tempdir()
  p <- list(path = d)
  expect_null(.vr_ifn_tables(p)$mortalite)
  dir.create(file.path(d, "valeur_risque"))
  utils::write.csv(data.frame(a = 1), file.path(d, "valeur_risque", "ifn_arbres.csv"), row.names = FALSE)
  n <- 0L
  testthat::local_mocked_bindings(.vr_coeur = function(nom) function(arbres) { n <<- n + 1L; data.frame(m = nom) })
  x <- .vr_ifn_tables(p)
  expect_identical(x$mortalite$m, "ifn_mortalite")
  expect_identical(x$accroissement$m, "ifn_accroissement_diametre")
  .vr_ifn_tables(p)
  expect_identical(n, 2L)   # deuxième appel : lu dans le cache
})

test_that("module : la carte Risque est dans l'UI", {
  h <- .html257(mod_valeur_risque_ui("vr"))
  expect_match(h, "vr-risque_panel", fixed = TRUE)
})
