# Regenere les retours REELS de nemeton::risque_valeur() / temps_rotation_capital()
# (coeur >= 2026.12.12). A lancer a la main depuis la racine du depot :
#   Rscript tests/testthat/fixtures/valeur_risque_lot3/genere.R
# Ecrit retours.rds (jamais un autre fichier). La table de mortalite d'entree est
# produite par nemeton::ifn_mortalite() sur un export ARBRE synthetique ; seuls les
# arbres sont inventes.
library(nemeton)
set.seed(257)
n <- 40
arbres <- do.call(rbind, lapply(c("2016", "2019"), function(camp) data.frame(
  IDP = paste0(camp, rep(seq_len(n), each = 5)), A = rep(1:5, n), ESPAR = "03", SER = "C20",
  VEGET = "0", VEGET5 = sample(c("0", "0", "0", "M", "1"), n * 5, TRUE), V = 1, W = 10,
  CAMPAGNE = camp, stringsAsFactors = FALSE)))
mort <- ifn_mortalite(arbres = arbres, min_plac = 5)

ugf <- data.frame(id_ugf = c("U1", "U2"), vocation = "production", capital = c(12000, 8000),
  gain_valeur = c(300, 200), surface_ha = c(10, 5), R1_norm = c(40, 60), R2_norm = c(50, 55),
  R3_norm = c(30, 70), R4_norm = c(80, 90), essence = c("CHSE", "EPC"), ser = c("C20", "C20"),
  stringsAsFactors = FALSE)
u1 <- ugf[1, ]; u1$essence <- "03"; u1$volume_m3_ha <- 200; u1$mode_delta <- "reference"
prod <- list(central = 5, bas = 4, haut = 6, nature = "mesuree")
ugf_r5 <- ugf; ugf_r5$R5_norm <- c(5, 5)

out <- list(
  risque_sans_ifn = risque_valeur(ugf),
  risque_une_ugf = risque_valeur(ugf[1, ]),
  rotation_p4 = temps_rotation_capital(ugf[1, ]),
  risque_calee = risque_valeur(u1, mortalite = mort),
  rotation_calee = temps_rotation_capital(u1, production = prod, mortalite = mort),
  rotation_p4_calee = temps_rotation_capital(transform(u1, mode_delta = "p4"), production = prod, mortalite = mort),
  risque_avec_r5 = risque_valeur(ugf_r5),
  mortalite = mort)
args <- commandArgs(trailingOnly = FALSE)
f <- sub("--file=", "", grep("--file=", args, value = TRUE))
saveRDS(out, file.path(dirname(f), "retours.rds"))
