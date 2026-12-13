# Jeu synthetique d'une placette (GeoPackage, nuage LAZ avec gpstime, rasters) pour la vue 3D.
.p3d_jeu_synthetique <- function(d) {
  gpkg <- file.path(d, "inventaire_video.gpkg")
  pt <- function(x, y) sf::st_sfc(sf::st_point(c(x, y)), crs = 2154)
  sf::st_write(sf::st_sf(plot_id = "P1", rayon_m = 15, geometry = pt(849500, 6689500)),
               gpkg, "placettes", quiet = TRUE)
  # deux mesures de C0 : la plus recente (precision 3,79) fait foi
  sf::st_write(sf::st_sf(plot_id = c("P1", "P1"), qualite_gnss = "telephone",
                         precision_h_m = c(9.5, 3.79),
                         date_mesure = c("2026-11-19", "2026-11-20"),
                         geometry = c(pt(849490, 6689490), pt(849500, 6689500))),
               gpkg, "centres_mesures", quiet = TRUE)
  sf::st_write(sf::st_sf(plot_id = "P1", tree_id = "1", dbh_cm = 20, h_m = NA_real_,
                         h_source = "aucune", espece = NA_character_, azimut = 0,
                         distance_m = 3, geometry = pt(849503, 6689500)),
               gpkg, "arbres", quiet = TRUE)
  sf::st_write(sf::st_sf(plot_id = "P1", houppier_id = 1L, h_max = 10, surface_m2 = 5,
                         x_sommet = 849500, y_sommet = 6689500,
                         geometry = sf::st_sfc(sf::st_buffer(sf::st_point(c(849500, 6689500)), 2), crs = 2154)),
               gpkg, "houppiers", quiet = TRUE)
  set.seed(1)
  n <- 400
  data <- data.frame(X = round(849500 + stats::runif(n, -20, 20), 2),
                     Y = round(6689500 + stats::runif(n, -20, 20), 2),
                     Z = round(300 + stats::runif(n, 0, 20), 2),
                     Classification = rep(c(2L, 5L), length.out = n),
                     # temps GPS ajuste : 2024-06-10 environ
                     gpstime = as.numeric(difftime(as.POSIXct("2024-06-10 12:00:00", tz = "UTC"),
                                                   as.POSIXct("1980-01-06", tz = "UTC"), units = "secs")) -
                       1e9 + stats::runif(n, 0, 3600))
  data$Z[data$Classification == 2L] <- 300
  dn <- file.path(d, "cache", "layers", "lidar_nuage"); dir.create(dn, recursive = TRUE)
  h <- rlas::header_create(data[c("X", "Y", "Z")])
  h[["Point Data Format ID"]] <- 1L
  rlas::write.las(file.path(dn, "LHD_FXX_0849_6690_PTS_LAMB93_IGN69.laz"), h, data)
  dir.create(file.path(d, "rasters"))
  for (f in c("P1_mnt.tif", "P1_mnh.tif")) {
    terra::writeRaster(terra::rast(nrows = 2, ncols = 2, xmin = 849475, xmax = 849525,
                                   ymin = 6689475, ymax = 6689525, crs = "EPSG:2154", vals = 300),
                       file.path(d, "rasters", f))
  }
  list(gpkg = gpkg, nuage = dn, mnt = file.path(d, "rasters", "P1_mnt.tif"),
       mnh = file.path(d, "rasters", "P1_mnh.tif"), projet = d)
}
