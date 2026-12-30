# Carte du sous-onglet Station (mission 380) : liste des couches, lecture,
# dessin et valeur au point. Affichage seul, aucune valeur transformee.

# Registre : `groupe` separe les familles de couches (un second groupe
# "Peuplement" pourra s'ajouter sans toucher au selecteur).
.STATION_COUCHES <- list(
  list(id = "types", groupe = "station", cle = "station_aff_types_titre"),
  list(id = "hydric", groupe = "station", cle = "station_couche_hydric"),
  list(id = "bioclim", groupe = "station", cle = "station_couche_bioclim"),
  list(id = "incertitude", groupe = "station", cle = "station_couche_incertitude"),
  list(id = "carhab", groupe = "station", cle = "station_aff_carhab_titre"),
  list(id = "h_pot", groupe = "peuplement", cle = "station_couche_h_pot"),
  list(id = "h_pot_sd", groupe = "peuplement", cle = "station_couche_h_pot_sd"),
  list(id = "type_peuplement", groupe = "peuplement", cle = "station_couche_type_peuplement")
)

.station_groupe_couche <- function(id) {
  g <- Filter(function(x) identical(x$id, id), .STATION_COUCHES)
  if (length(g)) g[[1]]$groupe else "station"
}

station_couche_donnees <- function(project_path, id) {
  if (is.null(project_path)) return(list(ok = FALSE, raison = "pas_de_livrable", id = id))
  if (id == "types") return(c(station_types_couche(project_path), id = id))
  if (id == "carhab") {
    return(c(carhab_couche(project_path, NULL, telecharger = FALSE), id = id))
  }
  peuplement <- .station_groupe_couche(id) == "peuplement"
  if (id == "type_peuplement") return(c(station_types_peuplement_couche(project_path), id = id))
  res <- if (peuplement) livrable_peuplement_actif(project_path) else
    livrable_station_actif(project_path)
  if (is.null(res)) return(list(ok = FALSE, id = id,
    raison = if (peuplement) "pas_de_peuplement" else "pas_de_livrable"))
  f <- file.path(res$dossier,
                 if (id == "incertitude") "incertitude.tif" else "gradients.tif")
  if (!file.exists(f)) return(list(ok = FALSE, raison = "pas_de_couche", id = id))
  r <- tryCatch(terra::rast(f), error = function(e) NULL)
  if (is.null(r)) return(list(ok = FALSE, raison = "illisible", id = id))
  # Incertitude : ecart-type du gradient trophique (sinon premiere bande).
  bande <- if (id == "incertitude") {
    if ("sd_cv_trophic" %in% names(r)) "sd_cv_trophic" else names(r)[[1]]
  } else id
  if (!bande %in% names(r)) return(list(ok = FALSE, raison = "pas_de_couche", id = id))
  r <- r[[bande]]
  if (all(is.na(terra::values(r)))) return(list(ok = FALSE, raison = "pas_de_couche", id = id))
  b <- Filter(function(x) identical(x$nom, id), res$contrat$bandes)
  list(ok = TRUE, raster = r, bande = bande, id = id,
       sens = if (length(b)) b[[1]]$sens else NULL)
}

# Cle du titre d'une couche : "trophique" seulement si c'est bien cette bande.
.station_cle_couche <- function(d) {
  if (d$id == "incertitude" && !identical(d$bande, "sd_cv_trophic")) {
    "station_couche_incertitude_autre"
  } else paste0("station_couche_", d$id)
}

station_couches <- function(project_path) {
  lapply(.STATION_COUCHES, function(c0) {
    d <- station_couche_donnees(project_path, c0$id)
    raison <- if (isTRUE(d$ok)) NULL else d$raison
    # CarHab ne depend pas du livrable.
    if (c0$id == "carhab" && identical(raison, "pas_de_livrable")) raison <- "pas_en_cache"
    if (isTRUE(d$ok) && c0$id == "incertitude") c0$cle <- .station_cle_couche(d)
    c(c0, list(ok = isTRUE(d$ok), raison = raison))
  })
}

station_selecteur_ui <- function(id, couches, choisie, i18n) {
  groupes <- unique(vapply(couches, function(x) x$groupe, character(1)))
  radio <- function(x) {
    input <- htmltools::tags$input(type = "radio", name = id, value = x$id)
    if (identical(x$id, choisie)) input <- htmltools::tagAppendAttributes(input, checked = "checked")
    if (!x$ok) input <- htmltools::tagAppendAttributes(input, disabled = "disabled")
    htmltools::div(
      class = if (x$ok) "radio" else "radio text-muted",
      htmltools::tags$label(input, htmltools::tags$span(paste0(" ", i18n$t(x$cle)))),
      if (!x$ok) htmltools::tags$small(class = "d-block text-muted ms-4 mb-1",
                                       station_affichage_raison(x$raison, i18n)))
  }
  htmltools::div(
    id = id, role = "radiogroup",
    class = "form-group shiny-input-radiogroup shiny-input-container",
    htmltools::tags$label(class = "control-label fw-semibold", i18n$t("evt_couche_lbl")),
    htmltools::div(class = "shiny-options-group", lapply(groupes, function(g) {
      htmltools::tagList(
        if (length(groupes) > 1L) htmltools::tags$h6(i18n$t(paste0("station_groupe_", g))),
        lapply(Filter(function(x) x$groupe == g, couches), radio))
    })))
}

# Sens d'un gradient LU dans le contrat : libelles des deux bouts de la legende.
# NULL si la phrase n'est pas reconnue (on affiche alors la phrase seule).
station_bouts_gradient <- function(sens, i18n) {
  if (is.null(sens)) return(NULL)
  paires <- list(c("humide", "sec"), c("sec", "humide"),
                 c("chaud", "froid"), c("froid", "chaud"))
  for (p in paires) {
    if (grepl(paste0("^\\s*plus haut = plus ", p[[1]], "\\b"), sens, perl = TRUE)) {
      return(list(bas = i18n$t(paste0("station_bout_", p[[2]])),
                  haut = i18n$t(paste0("station_bout_", p[[1]]))))
    }
  }
  NULL
}

.station_nombre <- function(v, i18n, digits = 3L) {
  formatC(v, format = "f", digits = digits,
          decimal.mark = if (identical(i18n$language, "fr")) "," else ".")
}

.station_rampe <- function(id) {
  switch(id,
    hydric = c("#a6611a", "#dfc27d", "#f5f5f5", "#80cdc1", "#018571"),
    bioclim = c("#2166ac", "#92c5de", "#f7f7f7", "#f4a582", "#b2182b"),
    c("#ffffcc", "#fd8d3c", "#800026"))
}

# Couleur d'une couche de valeur constante : le milieu de la rampe.
.station_couleur_unique <- function(id) {
  rampe <- .station_rampe(id)
  rampe[[ceiling(length(rampe) / 2)]]
}

.station_legende_gradient <- function(d, bornes, i18n) {
  bouts <- station_bouts_gradient(d$sens, i18n)
  titre <- i18n$t(.station_cle_couche(d))
  constante <- isTRUE(bornes[[1]] == bornes[[2]])
  bout <- function(v, mot) {
    paste0(.station_nombre(v, i18n), if (!is.null(mot)) paste0(" (", mot, ")"))
  }
  htmltools::div(
    class = "info legend station-legende", style = "max-width: 240px;",
    htmltools::strong(titre),
    if (constante) htmltools::div(
      htmltools::span(style = sprintf(
        "display: inline-block; width: 12px; height: 12px; margin-right: 6px; background: %s;",
        .station_couleur_unique(d$id))),
      htmltools::span(.station_nombre(bornes[[1]], i18n)))
    else htmltools::tagList(
      htmltools::div(style = sprintf(
        "height: 12px; width: 200px; background: linear-gradient(to right, %s);",
        paste(.station_rampe(d$id), collapse = ", "))),
      htmltools::div(class = "d-flex justify-content-between", style = "width: 200px;",
                     htmltools::span(bout(bornes[[1]], bouts$bas)),
                     htmltools::span(bout(bornes[[2]], bouts$haut)))),
    # La phrase du contrat est en francais : jamais dans une legende anglaise.
    if (!is.null(d$sens) && identical(i18n$language, "fr")) htmltools::div(class = "small", d$sens),
    if (d$id == "incertitude") htmltools::div(
      class = "small", sprintf(i18n$t(if (identical(d$bande, "sd_cv_trophic"))
        "station_incertitude_bande" else "station_incertitude_bande_autre"), d$bande)))
}

# Pose LA couche choisie (groupe "station") sur une carte ou un proxy.
station_couche_sur_carte <- function(map, d, opacite, i18n) {
  if (is.null(d) || !isTRUE(d$ok)) return(map)
  tryCatch({
    if (d$id == "carhab") {
      s <- d$sf
      pal <- .carhab_palette(s)
      m <- leaflet::addPolygons(
        map, data = s, group = "station", weight = 1, color = "#555555",
        fillColor = pal$fill, fillOpacity = opacite,
        # Sous les UGF (overlayPane, 400) : meme panneau que les rasters.
        options = leaflet::pathOptions(interactive = FALSE, pane = "nemetonRaster"))
      return(leaflet::addLegend(
        m, position = "bottomright", layerId = "station_legende",
        colors = pal$couleurs, labels = htmltools::htmlEscape(pal$libelles),
        title = i18n$t("station_aff_carhab_legende"), opacity = 1))
    }
    r <- terra::project(d$raster, "EPSG:3857", method = "near")
    if (!is.null(d$codes)) {
      cols <- grDevices::hcl.colors(max(length(d$codes), 2L), "Dark 3")
      pal <- leaflet::colorFactor(cols, d$codes, na.color = "transparent")
    } else {
      bornes <- range(terra::values(d$raster), na.rm = TRUE)
      pal <- if (bornes[[1]] == bornes[[2]]) {
        teinte <- .station_couleur_unique(d$id)
        function(x) ifelse(is.na(x), "#00000000", teinte)
      } else {
        leaflet::colorNumeric(.station_rampe(d$id), bornes, na.color = "transparent")
      }
    }
    m <- leaflet::addRasterImage(
      map, r, group = "station", opacity = opacite, project = FALSE, colors = pal,
      options = leaflet::gridOptions(pane = "nemetonRaster"))
    if (!is.null(d$codes)) {
      etiq <- if (is.null(d$libelles)) as.character(d$codes) else d$libelles
      leaflet::addLegend(
        m, position = "bottomright", layerId = "station_legende",
        colors = cols[seq_along(d$codes)], labels = unname(htmltools::htmlEscape(etiq)),
        title = i18n$t(if (d$id == "types") "station_aff_types_titre" else
          "station_couche_type_peuplement"), opacity = 1)
    } else {
      leaflet::addControl(m, position = "bottomright", layerId = "station_legende",
                          html = as.character(.station_legende_gradient(d, bornes, i18n)))
    }
  }, error = function(e) {
    cli::cli_alert_warning("Station layer not displayed: {conditionMessage(e)}")
    map
  })
}

station_valeur_au_point <- function(d, ugf, lng, lat) {
  if (is.null(d) || !isTRUE(d$ok)) return(NULL)
  pt <- sf::st_sfc(sf::st_point(c(lng, lat)), crs = 4326)
  nom_ugf <- NA_character_
  if (!is.null(ugf)) {
    i <- which(lengths(sf::st_intersects(sf::st_transform(ugf, 4326), pt)) > 0)
    if (length(i)) nom_ugf <- as.character(ugf$libelle %||% ugf$ug_id)[[i[[1]]]]
  }
  valeur <- if (d$id == "carhab") {
    i <- which(lengths(sf::st_intersects(sf::st_transform(d$sf, 4326), pt)) > 0)
    if (length(i)) paste(stats::na.omit(c(as.character(d$sf$nom_physio[i[[1]]]),
                                          as.character(d$sf$cd_hab[i[[1]]]),
                                          as.character(d$sf$code_physio[i[[1]]]))),
                         collapse = " \u2014 ") else NA_character_
  } else {
    p <- sf::st_coordinates(sf::st_transform(pt, sf::st_crs(terra::crs(d$raster))))
    v <- terra::extract(d$raster, p)[[1]]
    if (!is.null(d$codes) && !is.na(v)) {
      k <- match(v, d$codes)
      if (is.null(d$libelles) || is.na(k)) as.character(v) else d$libelles[[k]]
    } else v
  }
  list(valeur = valeur, ugf = nom_ugf)
}

station_clic_ui <- function(p, d, i18n) {
  v <- p$valeur
  if (!length(v) || is.na(v[[1]])) v <- "\u2014"
  else if (is.numeric(v)) {
    v <- paste0(.station_nombre(v, i18n), if (d$id %in% .STATION_BANDES_PEUPLEMENT) " m")
  }
  ligne <- function(titre, x) htmltools::div(htmltools::tags$strong(titre), " : ", x)
  cle <- switch(d$id, types = "station_aff_types_titre", carhab = "station_aff_carhab_titre",
                .station_cle_couche(d))
  htmltools::div(
    class = "border rounded p-2 mb-2",
    ligne(i18n$t(cle), v),
    ligne(i18n$t("station_ugf"), if (is.na(p$ugf)) "\u2014" else p$ugf))
}

# Libelles des UGF (repli : identifiant).
.station_libelles_ugf <- function(projet, ids) {
  g <- tryCatch(ug_build_sf(projet), error = function(e) NULL)
  lib <- if (is.null(g) || is.null(g$label)) rep(NA_character_, length(ids)) else
    as.character(g$label)[match(ids, g$ug_id)]
  ifelse(is.na(lib) | !nzchar(lib), as.character(ids), lib)
}

# Licence : lue dans le contrat si le producteur la dit, jamais supposee.
station_licence_mention <- function(res, i18n) {
  l <- res$contrat$producteur$licence
  sprintf(i18n$t("station_licence"), l %||% i18n$t("station_licence_absente"))
}

# Moyennes par UGF deja calculees a l'import : une ligne par UGF, une colonne
# par bande. Aucun recalcul.
station_tableau_ui <- function(res, ugf, i18n) {
  m <- res$moyennes
  if (is.null(m) || !nrow(m)) return(NULL)
  ids <- unique(as.character(m$ugf))
  bandes <- unique(as.character(m$bande))
  if (identical(res$producteur, STATION_PRODUCTEUR_PEUPLEMENT)) {
    bandes <- intersect(bandes, .STATION_BANDES_PEUPLEMENT)
    if (!length(bandes)) return(NULL)
  }
  noms <- ids
  if (!is.null(ugf$libelle)) {
    k <- match(ids, as.character(ugf$ug_id))
    noms <- ifelse(is.na(k), ids, ugf$libelle[k])
  }
  cellule <- function(u, b) {
    v <- m$moyenne[as.character(m$ugf) == u & m$bande == b]
    htmltools::tags$td(class = "text-end",
                       if (!length(v) || is.na(v[[1]])) "\u2014" else .station_nombre(v[[1]], i18n))
  }
  htmltools::div(
    class = "table-responsive mt-2",
    htmltools::tags$h6(i18n$t("station_tableau_titre")),
    htmltools::tags$table(
      class = "table table-sm table-bordered w-auto station-moyennes",
      htmltools::tags$thead(htmltools::tags$tr(
        htmltools::tags$th(i18n$t("station_ugf")),
        lapply(.station_nom_bande(bandes, i18n), htmltools::tags$th))),
      htmltools::tags$tbody(lapply(seq_along(ids), function(i) {
        htmltools::tags$tr(htmltools::tags$th(noms[[i]]),
                           lapply(bandes, function(b) cellule(ids[[i]], b)))
      }))))
}
