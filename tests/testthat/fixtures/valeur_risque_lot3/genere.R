# Regenere les retours reels de nemeton::risque_valeur() / temps_rotation_capital()
# (cœur >= 2026.12.12) ; a lancer a la main : Rscript genere.R
library(nemeton)
ugf <- data.frame(id_ugf = c("U1", "U2"), vocation = "production", capital = c(12000, 8000),
  gain_valeur = c(300, 200), surface_ha = c(10, 5), R1_norm = c(40, 60), R2_norm = c(50, 55),
  R3_norm = c(30, 70), R4_norm = c(80, 90), essence = c("CHSE", "EPC"), ser = c("C20", "C20"),
  stringsAsFactors = FALSE)
r_sans <- risque_valeur(ugf)
r_sans1 <- risque_valeur(ugf[1, ])
rot <- temps_rotation_capital(ugf[1, ])
saveRDS(list(risque_sans_ifn = r_sans, risque_une_ugf = r_sans1, rotation_p4 = rot),
        file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(), value = TRUE))), "retours.rds"))

# Avec une mortalite IFN (table synthetique au format de ifn_mortalite()) et une production
mort <- data.frame(essence = "03", ser = "C20", m_fond = 0.004, m_cata = 0.002, m_cata_ic_bas = 0.001,
  m_cata_ic_haut = 0.004, n_placettes = 40L, niveau = "SER", niveau_fond = "SER", r_ref = 50,
  stringsAsFactors = FALSE)
u1 <- ugf[1, ]; u1$essence <- "03"; u1$volume_m3_ha <- 200; u1$mode_delta <- "reference"
r_cal <- risque_valeur(u1, mortalite = mort)
prod <- list(central = 5, bas = 4, haut = 6, nature = "mesuree")
rot_cal <- temps_rotation_capital(u1, production = prod, mortalite = mort)
rot_ref <- temps_rotation_capital(transform(u1, mode_delta = "p4"), production = prod, mortalite = mort)
saveRDS(list(risque_sans_ifn = r_sans, risque_une_ugf = r_sans1, rotation_p4 = rot,
             risque_calee = r_cal, rotation_calee = rot_cal, rotation_p4_calee = rot_ref, mortalite = mort),
        file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(), value = TRUE))), "retours.rds"))
