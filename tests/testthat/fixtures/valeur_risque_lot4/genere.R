# Regenere les retours REELS des cinq fonctions du lot 4 de nemeton (coeur >= 2026.12.15).
# A lancer a la main depuis la racine du depot :
#   Rscript tests/testthat/fixtures/valeur_risque_lot4/genere.R
# Ecrit retours.rds (jamais un autre fichier). Seuls les intrants sont inventes (petits
# projets) ; aucun chiffre de sortie n'est ecrit a la main. Les classes viennent de la
# fixture de production du lot 2 (retour reel de production_valeur()).
library(nemeton)
ugf <- data.frame(id_ugf = c("U1", "U2"), vocation = "production", capital = c(12000, 8000),
  gain_valeur = c(300, 200), surface_ha = c(10, 5), R1_norm = c(40, 60), R2_norm = c(50, 55),
  R3_norm = c(30, 70), R4_norm = c(80, 90), volume_m3_ha = c(280, 240), production_m3_ha_an = c(6, 5), essence = c("hetre", "epicea"), ser = c("C20", "C20"),
  stringsAsFactors = FALSE)
r <- risque_valeur(ugf)
x <- data.frame(capital = ugf$capital, gain_valeur = ugf$gain_valeur, pertes_retirees = c(20, 10),
                r = 0.02, seuil_decision = NA_real_, mode_delta = "p4", stringsAsFactors = FALSE)
cl <- data.frame(classe = c("PB", "BM", "GB"), capital = c(3000, 5000, 4000),
                 gain_valeur = c(150, 120, 60), pertes_retirees = c(20, 30, 25))
vol <- list(t0 = data.frame(essence = "03", volume_m3_ha = 200), t1 = data.frame(essence = "03", volume_m3_ha = 220),
            surface_ha = 10, duree_ans = 5, annee = 2025)
bio <- data.frame(indicateur = c("B2", "B1", "B4"), t0 = c(1, 2, 3), t1 = c(2, 2, 4),
                  methode_t0 = "a", methode_t1 = c("a", "a", "b"))
out <- list(
  ugf = ugf, risque = r,
  climat = lapply(c(central = 1, tendance_observee = 0.96, climat_degrade = 0.8), function(k) coefficient_climatique(x, k)),
  crise_hetre = test_de_crise(ugf[1, c("capital", "gain_valeur", "essence", paste0("R", 1:4, "_norm"))]),
  crise_pessiere = test_de_crise(ugf[2, c("capital", "gain_valeur", "essence", paste0("R", 1:4, "_norm"))], pi = c(epicea = 0.22)),
  simulation = simulation_rotation(r, n_tirages = 10000, graine = 263),
  simulation_fourchette = simulation_rotation(r, n_tirages = 1000, graine = 263, fourchette = TRUE),
  regret = tableau_regret(cl, parametres = list(r = 0.02, d = 0.1)),
  regret_na = tableau_regret(transform(cl, gain_valeur = c(150, NA, 60)), parametres = list(r = 0.02, d = 0.1)),
  bilan = bilan_elargi(list(), volumes = vol, biodiversite = bio),
  bilan_un_inventaire = bilan_elargi(list(), volumes = replace(vol, "t1", list(NULL)), biodiversite = bio),
  simulation_sans_volume = simulation_rotation(risque_valeur(ugf[setdiff(names(ugf), c("volume_m3_ha", "production_m3_ha_an"))]),
                                               n_tirages = 1000, graine = 263),
  bilan_fs2025 = bilan_elargi(list(), volumes = vol, prix_carbone = list(edition = "fs_2025")),
  bilan_2019 = bilan_elargi(list(), volumes = vol, prix_carbone = list(edition = "fs_2019")))
out$simulation$valeurs$T <- NULL
args <- commandArgs(trailingOnly = FALSE)
f <- sub("--file=", "", grep("--file=", args, value = TRUE))
saveRDS(out, file.path(dirname(f), "retours.rds"))
