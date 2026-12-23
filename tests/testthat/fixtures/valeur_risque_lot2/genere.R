# Retours REELS de nemeton::production_valeur() (nemeton a origin/main, 2026.12.11.9000), enregistres
# comme fixtures de la vue "Production de valeur" (mission 249). Jeux d'essai du coeur :
# tests/testthat/fixtures/valeur_risque/outils-lot2.R (foret fictive L2-A : 10 ha, chene sessile,
# classes 40 et 45 cm ; accroissement 0,4 et 0,3 cm/an ; lot de 30 m3 vendu 2 100 EUR en L2-T5).
# Aucun chiffre n'est ecrit a la main : ce script appelle production_valeur() et enregistre le retour.
# Reproduire (sans installer nemeton) :
#   git -C ~/dev/nemeton archive origin/main | tar -x -C <dossier-vide>/
#   Rscript genere.R <dossier-vide> production_valeur.rds    # pkgload::load_all() sur la copie
# Usage : Rscript genere.R <copie de nemeton a origin/main> <sortie.rds>
a <- commandArgs(TRUE)
a[1] <- normalizePath(a[1]); a[2] <- normalizePath(a[2], mustWork = FALSE)
suppressMessages(pkgload::load_all(a[1], quiet = TRUE))
library(testthat)
setwd(a[1])   # test_path() des outils du coeur cherche tests/testthat depuis la racine
source(file.path(a[1], "tests/testthat/fixtures/valeur_risque/outils-lot2.R"), local = TRUE)
vide <- function(x) suppressWarnings(x)
env <- environment()
g <- vr_g()
# deux UGF de vocations differentes (taux r par vocation a deux valeurs)
t1_2 <- rbind(vr_t1_l2a(), transform(vr_inv_arbres(VR_T1, c(`40` = 100)), id_ugf = "U2", vocation = "protection"))
out <- list(
  version_coeur = as.character(utils::packageVersion("nemeton")),
  reference = vide(vr_prod(g = g)),
  reference_taux_proprietaire = vide(vr_prod(g = g, taux_proprietaire = 0.02)),
  reference_prelevement = vide(vr_prod(g = g, flux = vr_paquet_2027(env = env),
                                       date_calcul = as.Date("2030-01-01"),
                                       deflateur = vr_deflateur_plat(2027L))),
  reference_vocations = vide(vr_prod(t1 = t1_2, g = g)),
  mesure = vide(vr_prod(t1 = vr_t1_l2a(), t0 = vr_t0_l2a(), flux = vr_paquet_t5(env = env))),
  mesure_sans_sommier = vide(vr_prod(t1 = vr_t1_l2a(), t0 = vr_t0_l2a())),
  mesure_et_reference = vide(vr_prod(t1 = vr_t1_l2a(), t0 = vr_t0_l2a(), g = g,
                                     flux = vr_paquet_t5(env = env))),
  sans_accroissement = vide(vr_prod(g = NULL)),
  mesure_negative = vide(vr_prod(t1 = vr_inv_arbres(VR_T1, c(`40` = 200, `45` = 60)), t0 = vr_t0_l2a())),
  mesure_echantillon = vide(vr_prod(
    t1 = vr_inv_echantillon(VR_T1),
    t0 = vr_inv_arbres(VR_T0, c(`40` = 1500), id_ugf = "U2", surf = 20),
    flux = vr_paquet(list(vr_recette("bois_sur_pied", "2022-06-01", 800, quantite = 10, unite = "m3",
                                     essence = "CHSE", ug = "U2", id = vr_id(1))),
                     prelevements = vr_lot("L1", volume = 10, id_flux = vr_id(1), classe = 40, ug = "U2",
                                           date_exploitation = "2022-06-01"), env = env),
    prix = vr_prix(80)))
)
saveRDS(out, a[2], version = 2)
for (n in setdiff(names(out), "version_coeur")) {
  x <- out[[n]]
  cat(n, ":", x$statut, x$mode, "|", x$production$delta_eur_ha_an, "|",
      paste(x$indicatif_raisons, collapse = ","), "| denom", x$taux_fonctionnement$denominateur,
      "| r", paste(x$taux_fonctionnement$taux_r, collapse = "/"), x$taux_fonctionnement$source_taux_r,
      "| prel", x$prelevement$nature, x$prelevement$lecture, "\n")
}
