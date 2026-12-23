# Import Marculus : FormatCsv;10 et tarif NEMETON (mission 336 ; brief
# 2026-12-19-marculus-format-10-nemeton). Fichiers ecrits a la main d'apres le
# KDoc de `ExportCsv.FORMAT`. Cinq tiges : normale (u1), refusee (u2), hors
# domaine (u3), sans hauteur (u4), Houx sans biomasse (u5). Vide n'est jamais 0.

.fr <- nemetonshiny:::get_i18n("fr")
.COLS10 <- "Horodatage;Essence;Classe;Action;Quantite;Hauteur;QualiteArbre;Latitude;Longitude;Operateur;QualiteFix;Precision_m;Uuid;Parcelle;Modifie;VolumeTigeM3;VolumeHouppierM3;VolumeBoisFortTotalM3;SurfaceTerriereM2;Cubage;Lot;AffouageLotM3;VolumeAerienTotalM3;VersionNemeton;EssenceNemeton;NiveauRepliNemeton;Motif;AlerteNemeton"
.V <- "0.5.1-provisoire"

.ligne <- function(i, essence, classe, hauteur, uuid, vt = "", vh = "", vb = "",
                   lot = 1, al = "", va = "", version = .V, ess_n = essence,
                   repli = "essence", motif = "", alerte = "") {
  if (!nzchar(version)) { ess_n <- ""; repli <- "" }
  paste(sprintf("2027-10-15T08:0%d:00Z", i), essence, classe, "PLUS", 1, hauteur,
        "", "", "", "PO", "", "", uuid, "", 1, vt, vh, vb, "0.125664", "NEMETON",
        lot, al, va, version, ess_n, repli, motif, alerte, sep = ";")
}
.tiges10 <- function() c(
  .ligne(0, "Chene", 40, "18", "u1", 1.2, 0.3, 1.5, al = 1.5, va = 1.7),
  .ligne(1, "Chene", 40, "18", "u2", motif = "\"essence hors table ; refus\""),
  .ligne(2, "Chene", 45, "19", "u3", 2.0, 0.5, 2.5, al = 2.5, va = 2.9,
         alerte = "hors domaine"),
  .ligne(3, "Hetre", 40, "", "u4", lot = 2, version = ""),
  .ligne(4, "Houx", 20, "8", "u5", 0.1, 0.02, 0.12, lot = 2, al = 0.12,
         ess_n = "Autres_feuillus", repli = "classe"))

.csv10 <- function(lignes = .tiges10(), tige = "3.3000", bft = "4.1200",
                   houp = "0.8200", aer = "4.6000", nb_aer = 2, lots = "4.1200",
                   non_cub = 1) {
  f <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "f.csv")
  writeLines(c("Contexte;Coupe", "FormatCsv;10", "ContexteId;a1", "Statut;REALISEE",
    "DateMartelage;2027-10-15", "Modifie;1790000000000", "Tarif;NEMETON",
    "TarifNumero;0", paste0("VolumeTigeTotalM3;", tige),
    paste0("VolumeBoisFortTotalM3;", bft), "SurfaceTerriereTotaleM2;0.6283",
    paste0("NbTigesNonCubees;", non_cub), "Mode;DIAMETRE", "Affouage;true",
    "VolumeMaxLotM3;5", paste0("VolumeHouppierTotalM3;", houp),
    paste0("AffouageLotTotalM3;", lots), "TarifsEssence;Chene=NEMETON:0",
    paste0("VolumeAerienTotalM3;", aer), paste0("NbTigesVolumeAerien;", nb_aer),
    "Journal;COMPLET", "", "JOURNAL", .COLS10, lignes), f, useBytes = TRUE)
  f
}

# Le `.marsync` du meme contexte : une cle absente veut dire " vide ".
.marsync10 <- function() {
  base <- function(uuid, essence, classe, lot, i) list(
    uuid = uuid, contexteId = "a1", essence = essence, classe = classe,
    action = "PLUS", horodatage = 1823587200000 + i * 60000, quantite = 1,
    modifie = 1, lot = lot, surfaceTerriereM2 = 0.125664, cubage = "NEMETON")
  nem <- function(ess, repli = "essence") list(versionNemeton = .V,
    essenceNemeton = ess, niveauRepliNemeton = repli)
  vol <- function(t, h, b) list(volumeTigeM3 = t, volumeHouppierM3 = h,
                                volumeBoisFortTotalM3 = b, affouageLotM3 = b)
  tiges <- list(
    c(base("u1", "Chene", 40, 1, 0), nem("Chene"), vol(1.2, 0.3, 1.5)),
    c(base("u2", "Chene", 40, 1, 1), nem("Chene"),
      list(motif = "essence hors table ; refus")),
    c(base("u3", "Chene", 45, 1, 2), nem("Chene"), vol(2.0, 0.5, 2.5),
      list(alerteNemeton = "hors domaine")),
    base("u4", "Hetre", 40, 2, 3),
    c(base("u5", "Houx", 20, 2, 4), nem("Autres_feuillus", "classe"),
      vol(0.1, 0.02, 0.12)))
  f <- file.path(withr::local_tempdir(.local_envir = parent.frame()), "t.marsync")
  jsonlite::write_json(list(version = 3, contextes = list(list(
      id = "a1", nom = "Coupe", mode = "DIAMETRE", statut = "REALISEE",
      modifie = 1790000000000, affouage = TRUE, volumeMaxLotM3 = 5, tarif = "NEMETON",
      volumeTigeTotalM3 = 3.3, volumeBoisFortTotalM3 = 4.12,
      volumeHouppierTotalM3 = 0.82, surfaceTerriereTotaleM2 = 0.6283,
      nbTigesNonCubees = 1, affouageLotTotalM3 = 4.12, versionNemeton = .V)),
    tiges = tiges, configs = list()), f, auto_unbox = TRUE, digits = NA)
  f
}

.lire <- function(f) nemetonshiny:::marculus_lire_exports(f)
.plan <- function(q = NULL) {
  a <- list(id = "a1", ug_id = "ug_1", type = "eclaircie", annee_cible = 3L,
            priorite = "moyenne", statut = "proposee")
  a$quantite <- q
  nemetonshiny:::add_action_to_plan(nemetonshiny:::init_empty_action_plan("p"), a)
}
.appliquer <- function(l, q = NULL) {
  nemetonshiny:::marculus_appliquer_retour(.plan(q), l$contextes, l$tiges,
                                           annee_base = 2026L)$plan$actions[[1]]
}
.html <- function(x) as.character(htmltools::renderTags(x)$html)

test_that("CSV 10 et .marsync : memes volumes, les vides restent vides", {
  for (l in list(.lire(.csv10()), .lire(.marsync10()))) {
    t <- l$tiges
    expect_equal(t$uuid, paste0("u", 1:5))
    expect_equal(t$volumeTigeM3, c(1.2, NA, 2.0, NA, 0.1))
    expect_equal(t$volumeHouppierM3, c(0.3, NA, 0.5, NA, 0.02))
    expect_equal(t$volumeBoisFortTotalM3, c(1.5, NA, 2.5, NA, 0.12))
    expect_equal(t$affouageLotM3, c(1.5, NA, 2.5, NA, 0.12))
    expect_equal(t$versionNemeton, c(.V, .V, .V, NA, .V))
    expect_equal(t$motif, c(NA, "essence hors table ; refus", NA, NA, NA))
    expect_equal(t$alerteNemeton, c(NA, NA, "hors domaine", NA, NA))
    expect_equal(t$essenceNemeton[5], "Autres_feuillus")
    expect_equal(t$niveauRepliNemeton[5], "classe")
    # Les 23 premieres colonnes ne sont pas decalees.
    expect_equal(t$classe, c(40L, 40L, 45L, 40L, 20L))
    expect_equal(t$cubage, rep("NEMETON", 5))
    expect_equal(t$lot, c(1L, 1L, 1L, 2L, 2L))
  }
})

test_that("totaux : une tige sans volume sort du total, sur 3 tiges sur 5", {
  for (l in list(.lire(.csv10()), .lire(.marsync10()))) {
    tot <- nemetonshiny:::marculus_totaux(l$tiges)
    expect_equal(sum(tot$tiges), 5L)
    expect_equal(sum(tot$tiges_cubees), 3L)
    expect_equal(sum(tot$volume_m3, na.rm = TRUE), 3.3)
    # La case dont aucune tige n'a de volume n'a pas 0, elle n'a rien.
    expect_true(is.na(tot$volume_m3[tot$essence == "Hetre"]))
    a <- .appliquer(l)
    expect_equal(a$quantite$volume_m3, 3.3)
    expect_equal(a$quantite$nb_tiges, 5L)
    expect_equal(a$quantite$nb_tiges_volume, 3L)
    expect_equal(a$quantite$version_nemeton, .V)
  }
})

test_that("une annulation ne transforme pas un volume restant vide en 0", {
  l <- .lire(.csv10(c(
    .ligne(0, "Chene", 40, "18", "r1", motif = "refus"),
    .ligne(1, "Chene", 40, "18", "r2", 1.2, 0.3, 1.5, al = 1.5),
    sub(";PLUS;", ";ANNULATION;", .ligne(2, "Chene", 40, "18", "r3")))))
  tot <- nemetonshiny:::marculus_totaux(l$tiges)
  expect_equal(tot$tiges, 1L)
  expect_true(is.na(tot$volume_m3))
  expect_equal(tot$tiges_cubees, 0L)
})

test_that("lots : la tige refusee sort du volume et du decompte du lot", {
  for (l in list(.lire(.csv10()), .lire(.marsync10()))) {
    b <- nemetonshiny:::marculus_bilan_lots(l$tiges, "a1", 5)
    expect_equal(b$lot, c(1L, 2L))
    expect_equal(b$tiges, c(2L, 2L))
    expect_equal(b$tiges_cubees, c(2L, 1L))
    expect_equal(b$volume_m3, c(4.0, 0.12))
  }
  # Cellule AffouageLotM3 vide : jamais remplacee par le volume tige.
  l <- .lire(.csv10(.ligne(0, "Chene", 40, "18", "v1", 1.2)))
  b <- nemetonshiny:::marculus_bilan_lots(l$tiges, "a1", 5)
  expect_true(is.na(b$volume_m3))
  expect_equal(b$tiges_cubees, 0L)
})

test_that("aucune tige cubee : le 0 du telephone n'est pas un volume", {
  l <- .lire(.csv10(c(
    .ligne(0, "Chene", 40, "18", "u2", motif = "refus"),
    .ligne(1, "Hetre", 40, "", "u4", version = "")),
    tige = "0.0000", bft = "0.0000", houp = "0.0000", aer = "0.0000",
    nb_aer = 0, lots = "0.0000"))
  # Ancien martelage deja importe : retire ; la surface terriere reste.
  a <- .appliquer(l, list(volume_m3 = 7, volume_martele_m3 = 7, volume_total_m3 = 8))
  q <- a$quantite
  for (k in c("volume_m3", "volume_martele_m3", "volume_total_m3",
              "volume_houppier_m3", "volume_aerien_total_m3",
              "volume_lots_affouage_m3")) expect_null(q[[k]], info = k)
  expect_equal(q$surface_terriere_m2, 0.6283)
  expect_equal(q$nb_tiges_volume, 0L)
  # Une estimation anterieure (pas un martelage) n'est pas effacee.
  expect_equal(.appliquer(l, list(volume_m3 = 12))$quantite$volume_m3, 12)
})

test_that("format 11 : les colonnes en plus sont ignorees sans decalage", {
  lignes <- readLines(.csv10(), encoding = "UTF-8")
  i <- which(lignes == "JOURNAL")
  lignes[i + 1L] <- paste0(lignes[i + 1L], ";MenuBoisM3;BiomasseAerienneT;CarboneAerienT")
  k <- seq(i + 2L, length(lignes))
  lignes[k] <- paste0(lignes[k], ";0.1;;")
  lignes[2] <- "FormatCsv;11"
  f <- file.path(withr::local_tempdir(), "f.csv")
  writeLines(lignes, f)
  expect_equal(.lire(f)$tiges$volumeTigeM3, c(1.2, NA, 2.0, NA, 0.1))
  expect_equal(.lire(f)$tiges$alerteNemeton[3], "hors domaine")
})

test_that("tarif NEMETON libelle en FR et EN ; inconnu : brut et averti", {
  lib <- nemetonshiny:::.marculus_cubage_libelle
  expect_equal(lib("NEMETON", .fr), "Tarif : NEMETON")
  expect_equal(lib("NEMETON", nemetonshiny:::get_i18n("en")), "Tariff: NEMETON")
  expect_equal(lib("FUTUR:3", .fr), "FUTUR:3 (tarif inconnu)")
  expect_equal(lib(c("SCHAEFFER_RAPIDE:9", "FORME:0.5", "EMERGE"), .fr),
               c("SCHAEFFER_RAPIDE:9", "FORME:0.5", "EMERGE"))
  expect_equal(nemetonshiny:::marculus_cubages_inconnus(
    c("NEMETON", "FUTUR:3", NA, "", "NON_CUBABLE")), "FUTUR:3")
  l <- .lire(.csv10(sub(";NEMETON;", ";FUTUR;", .tiges10())))
  expect_equal(l$tiges$cubage, rep("FUTUR", 5))
})

test_that("ecran : sur N tiges sur M, provisoire, lots, motif", {
  l <- .lire(.csv10())
  a <- .appliquer(l)
  expect_match(nemetonshiny:::.marculus_mention_provisoire(l$tiges$versionNemeton, .fr),
               "Valeurs provisoires (NEMETON 0.5.1-provisoire)", fixed = TRUE)
  expect_null(nemetonshiny:::.marculus_mention_provisoire(c("1.0.0", NA), .fr))

  row <- nemetonshiny:::actions_to_dataframe(.plan(a$quantite))
  k <- .html(nemetonshiny:::.kanban_ligne_martelage(row, .fr))
  expect_match(k, "(sur 3 tiges sur 5)", fixed = TRUE)
  expect_match(k, "Valeurs provisoires", fixed = TRUE)

  bloc <- .html(nemetonshiny:::.marculus_lots_bloc(l$tiges, a, .fr))
  expect_match(bloc, "Volume des lots sur 3 tiges sur 4.", fixed = TRUE)

  tab <- .html(nemetonshiny:::.marculus_synthese_table(
    nemetonshiny:::marculus_totaux(l$tiges), .fr))
  expect_no_match(tab, "0,00", fixed = TRUE)

  d <- nemetonshiny:::marculus_tiges_designees(l$tiges, "a1")
  fiche <- .html(nemetonshiny:::.marculus_fiche_martelage(d, NULL, .fr))
  expect_match(fiche, "essence hors table", fixed = TRUE)
  expect_match(fiche, "Valeurs provisoires", fixed = TRUE)
})
