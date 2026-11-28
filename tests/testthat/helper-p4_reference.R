# Projet de reference de la spec 072 (section 10) : cinq UGF, scores de risque
# normalises, capital et gain fournis. Partage par test-p4_exposition.R et test-p4_plan.R.

.p4_projet_ref <- function(ndp = 3L, vocations = TRUE, capital = TRUE, p1p2 = FALSE) {
  noms <- paste("UGF", 1:5)
  ids <- paste0("ug", 1:5)
  norm <- list(R1 = c(70, 85, 75, 95, 85), R2 = c(40, 75, 30, 70, 60),
               R3 = c(45, 70, 20, 60, 50), R4 = c(80, 50, 85, 60, 70))
  ind <- data.frame(ug_id = ids, label = noms,
                    surface_m2 = c(12, 18, 6, 3, 5) * 1e4,
                    capital = c(14000, 9000, 11000, 4000, 12000),
                    gain_valeur = c(750, 330, 380, 80, 150),
                    stringsAsFactors = FALSE)
  if (!capital) ind$capital <- ind$gain_valeur <- NULL
  if (p1p2) {
    ind$indicateur_p1_volume <- c(250, 180, 300, 150, 200)
    ind$indicateur_p2_station <- c(9, 5, 10, 3, 4)
  }
  for (code in names(norm)) {
    col <- nemetonshiny:::.p4_colonne_indicateur(code, unlist(lapply(
      nemetonshiny:::INDICATOR_FAMILIES, function(f) f$column_names)))
    # `Ri_norm = 100 - Ri` (spec 048) : on stocke la valeur brute.
    ind[[col]] <- 100 - norm[[code]]
  }
  geom <- sf::st_sfc(lapply(1:5, function(i) sf::st_polygon(list(rbind(
    c(i, 0), c(i + .5, 0), c(i + .5, .5), c(i, .5), c(i, 0))))), crs = 2154)
  sfd <- sf::st_sf(ind, geometry = geom)
  for (f in nemeton::indicator_families()$family_column) sfd[[f]] <- c(35, 65, 30, 80, 90)
  ugs <- data.frame(ug_id = ids, label = noms, groupe = NA_character_,
                    stringsAsFactors = FALSE)
  if (vocations) {
    ugs$vocation <- c("production", "production", "production", "protection", "naturalite")
  }
  list(ugs = nemetonshiny:::.ug_onf_normaliser(ugs), indicators_sf = sfd,
       metadata = list(ndp_level = ndp))
}
