#' Internationalization (i18n) for nemetonApp
#'
#' @description
#' Translation system for the nemetonApp Shiny application.
#' Supports French (fr) and English (en).
#'
#' @name utils_i18n
#' @keywords internal
NULL


#' Translation dictionary
#'
#' @description
#' Complete translation dictionary for all UI strings.
#'
#' @noRd
TRANSLATIONS <- list(
  # ============================================================
  # Application
  # ============================================================
  app_title = list(
    fr = "N\u00e9m\u00e9ton - Diagnostic Forestier",
    en = "N\u00e9m\u00e9ton - Forest Diagnostic"
  ),

  # ============================================================
  # Textes sortis du code (mission 412)
  # ============================================================
  sampling_tfv_contexte = list(
    fr = " \u2014 %.2f ha, contexte : %s%s",
    en = " \u2014 %.2f ha, context: %s%s"
  ),
  bdforet_gpkg_illisible = list(
    fr = "BD For\u00eat GPKG illisible",
    en = "Unreadable BD For\u00eat GPKG"
  ),
  parcelles_non_spatiales = list(
    fr = "Erreur : les parcelles ne sont pas au format spatial",
    en = "Error: the parcels are not in a spatial format"
  ),
  tfv_colonne_absente = list(
    fr = "Colonne TFV introuvable. Colonnes pr\u00e9sentes : %s",
    en = "TFV column not found. Columns present: %s"
  ),
  ug_surface_totale = list(
    fr = "Surface totale : %s ha",
    en = "Total area: %s ha"
  ),

  # ============================================================
  # Navigation
  # ============================================================
  tab_atlas = list(fr = "Atlas", en = "Atlas"),
  tab_selection = list(fr = "S\u00e9lection", en = "Selection"),
  tab_synthesis = list(fr = "Synth\u00e8se", en = "Synthesis"),
  tab_families = list(fr = "Familles d'indicateurs", en = "Indicator Families"),
  tab_carte_cadastrale = list(fr = "Carte cadastrale", en = "Cadastral map"),
  tab_carte_tenements = list(fr = "Carte UGF", en = "UGF Map"),
  tab_tableau_ug = list(fr = "Tableau UGF", en = "UGF Table"),
  tab_sampling = list(fr = "Terrain accessible", en = "Accessible field"),
  tab_terrain_export = list(fr = "Export terrain",   en = "Field export"),
  tab_terrain_import = list(fr = "Import terrain",   en = "Field import"),
  tab_action_plan = list(fr = "Plan d'actions", en = "Action Plan"),

  # ============================================================
  # Accessibilit\u00e9 foresti\u00e8re (For\u00eatAccess \u2014 onglet Terrain)
  # ============================================================
  tab_terrain_desserte = list(fr = "Desserte", en = "Road network"),
  tab_terrain_video = list(fr = "Inventaire vid\u00e9o", en = "Video inventory"),
  tab_terrain_3d = list(fr = "Placette en 3D", en = "Plot in 3D"),
  p3d_intro = list(
    fr = "Montre en 3D une placette de l'inventaire vid\u00e9o (nuage LiDAR HD, relief, arbres, houppiers, MNH). La vue montre ; elle ne valide pas l'inventaire.",
    en = "Shows a video-inventory plot in 3D (LiDAR HD cloud, terrain, trees, crowns, CHM). The view shows; it does not validate the inventory."),
  p3d_gpkg = list(fr = "GeoPackage de l'inventaire vid\u00e9o", en = "Video inventory GeoPackage"),
  p3d_placette = list(fr = "Placette", en = "Plot"),
  p3d_preparer = list(fr = "Pr\u00e9parer la vue 3D", en = "Prepare the 3D view"),
  p3d_en_cours = list(fr = "Pr\u00e9paration de la vue 3D\u2026", en = "Preparing the 3D view\u2026"),
  p3d_pret = list(fr = "Vue 3D pr\u00eate.", en = "3D view ready."),
  p3d_erreur = list(fr = "Vue 3D impossible : %s", en = "3D view failed: %s"),
  p3d_sans_projet = list(fr = "Ouvrez un projet pour y chercher le nuage LiDAR.", en = "Open a project to look up its LiDAR cloud."),
  p3d_sans_nuage = list(fr = "Aucun nuage LiDAR HD dans le projet (cache/layers/lidar_nuage).", en = "No LiDAR HD cloud in the project (cache/layers/lidar_nuage)."),
  p3d_sans_raster = list(fr = "MNT ou MNH de la placette introuvable (dossier rasters/ \u00e0 c\u00f4t\u00e9 du GeoPackage).", en = "Plot DTM or CHM not found (rasters/ folder next to the GeoPackage)."),
  p3d_bandeau_position = list(
    fr = "Position de %s impr\u00e9cise : centre relev\u00e9 au t\u00e9l\u00e9phone (\u00b1 %s m)%s.",
    en = "Position of %s is imprecise: centre taken with the phone (\u00b1 %s m)%s."),
  p3d_bandeau_derive = list(
    fr = ", d\u00e9rive de %s m relev\u00e9e par le serveur Groma",
    en = ", drift of %s m reported by the Groma server"),
  p3d_bandeau_derive_nm = list(fr = ", d\u00e9rive non mesur\u00e9e", en = ", drift not measured"),
  p3d_rapport = list(fr = "Rapport du serveur (facultatif)", en = "Server report (optional)"),
  p3d_bandeau_hauteur = list(
    fr = "La hauteur des arbres \u00ab mnh \u00bb vient du m\u00eame nuage LiDAR que celui affich\u00e9.",
    en = "The height of \u201cmnh\u201d trees comes from the same LiDAR cloud as the one displayed."),
  p3d_ui_titre_page = list(fr = "Placette en 3D", en = "Plot in 3D"),
  p3d_ui_couleur = list(fr = "Couleur", en = "Colour"),
  p3d_ui_mode_hauteur = list(fr = "hauteur", en = "height"),
  p3d_ui_mode_classe = list(fr = "classe", en = "class"),
  p3d_ui_houppiers = list(fr = "Houppiers", en = "Crowns"),
  p3d_ui_mnh = list(fr = "MNH", en = "CHM"),
  p3d_ui_mesurer = list(fr = "Mesurer une hauteur", en = "Measure a height"),
  p3d_ui_etat_chargement = list(fr = "chargement\u2026", en = "loading\u2026"),
  p3d_ui_etat_pret = list(fr = "pr\u00eat", en = "ready"),
  p3d_ui_etat_erreur = list(fr = "erreur", en = "error"),
  p3d_ui_mesure_clic = list(fr = "Cliquez deux points\u2026", en = "Click two points\u2026"),
  p3d_ui_mesure_resultat = list(fr = "Hauteur : %s m \u2014 horizontale : %s m \u2014 oblique : %s m", en = "Height: %s m \u2014 horizontal: %s m \u2014 slope: %s m"),
  p3d_ui_titre_vue = list(fr = "%s \u2014 %s points, %s arbres", en = "%s \u2014 %s points, %s trees"),
  p3d_ui_sources = list(fr = "Nuage : %s (vol : %s), %s. %s, altitudes %s.", en = "Cloud: %s (flight: %s), %s. %s, elevations %s."),
  p3d_ui_date_inconnue = list(fr = "date non renseign\u00e9e", en = "date not provided"),
  p3d_ui_fiche_arbre = list(fr = "Arbre", en = "Tree"),
  p3d_ui_fiche_diametre = list(fr = "Diam\u00e8tre (cm)", en = "Diameter (cm)"),
  p3d_ui_fiche_hauteur = list(fr = "Hauteur (m)", en = "Height (m)"),
  p3d_ui_fiche_hauteur_inconnue = list(fr = "inconnue", en = "unknown"),
  p3d_ui_fiche_origine = list(fr = "Origine hauteur", en = "Height source"),
  p3d_ui_fiche_espece = list(fr = "Esp\u00e8ce", en = "Species"),
  p3d_ui_fiche_azimut = list(fr = "Azimut (\u00b0)", en = "Azimuth (\u00b0)"),
  p3d_ui_fiche_distance = list(fr = "Distance au centre (m)", en = "Distance to centre (m)"),
  p3d_ph_gpkg = list(fr = "/chemin/vers/inventaire_video.gpkg", en = "/path/to/inventaire_video.gpkg"),
  p3d_ph_rapport = list(fr = "P067_rapport.json", en = "P067_rapport.json"),
  p3d_rapport_introuvable = list(fr = "Rapport du serveur introuvable : %s. La d\u00e9rive est cherch\u00e9e dans le projet, sinon elle reste non mesur\u00e9e.", en = "Server report not found: %s. The drift is looked up in the project, otherwise it stays not measured."),
  p3d_bandeau_role = list(fr = "La vue montre ; elle ne valide pas l'inventaire.", en = "The view shows; it does not validate the inventory."),

  # Infobulle d'une route creee (couche vectorielle " Lignes creees ").
  dess_ligne_label_fmt = list(
    fr = "Route %d \u2014 %.0f m, co\u00fbt %.0f",
    en = "Road %d \u2014 %.0f m, cost %.0f"),
  dess_ligne_label_court = list(fr = "Route cr\u00e9\u00e9e", en = "Created road"),
  tab_terrain_accessibilite = list(fr = "Accessibilit\u00e9", en = "Accessibility"),
  acc_intro = list(fr = "Cartographie de l'accessibilit\u00e9 d'exploitation (d\u00e9bardage tracteur, porteur, d\u00e9fense incendie DFCI) \u00e0 partir du MNT IGN RGE ALTI 5 m, de la desserte IGN BD TOPO et du masque for\u00eat IGN BD For\u00eat V2, acquis et mis en cache pour l'emprise du projet \u00e9largie de la zone tampon.", en = "Maps harvesting accessibility (tractor skidding, forwarder, DFCI fire defence) from the IGN RGE ALTI 5 m DEM, the IGN BD TOPO road network and the IGN BD For\u00eat V2 forest mask, acquired and cached for the buffered project area."),
  acc_engines_label = list(fr = "Moteurs d'exploitation", en = "Harvesting engines"),
  acc_buffer = list(fr = "Zone tampon autour de la for\u00eat (m)", en = "Buffer around the forest (m)"),
  acc_buffer_help = list(fr = "\u00c9largit l'emprise du MNT et de la desserte au-del\u00e0 de la for\u00eat : l'acc\u00e8s vient des routes ext\u00e9rieures. 0 = emprise for\u00eat seule.", en = "Widens the DEM and road-network extent beyond the forest: access comes from outside roads. 0 = forest extent only."),
  acc_opacity = list(fr = "Opacit\u00e9 du raster", en = "Raster opacity"),
  acc_no_result_yet = list(fr = "Aucun raster calcul\u00e9. Lancez l'analyse pour afficher les couches.", en = "No raster computed yet. Run the analysis to display the layers."),
  acc_cache_loaded_fmt = list(fr = "R\u00e9sultats d'accessibilit\u00e9 pr\u00e9c\u00e9dents charg\u00e9s (%d couche(s)).", en = "Previous accessibility results loaded (%d layer(s))."),
  acc_engine_skidder = list(fr = "D\u00e9busqueur (skidder)", en = "Skidder"),
  acc_engine_porteur = list(fr = "Porteur", en = "Forwarder"),
  acc_engine_dfci = list(fr = "Camion DFCI", en = "DFCI truck"),
  acc_engine_cable = list(fr = "C\u00e2ble-m\u00e2t", en = "Cable crane"),
  acc_correct_section = list(fr = "Desserte LiDAR (NDP 1)", en = "LiDAR road network (NDP 1)"),
  acc_correct_run = list(fr = "Corriger la desserte au LiDAR", en = "Correct the road network with LiDAR"),
  acc_correct_running = list(fr = "Correction LiDAR de la desserte en cours\u2026", en = "LiDAR road-network correction running\u2026"),
  acc_correct_busy = list(fr = "Correction LiDAR en cours \u2014 patientez avant de lancer l'analyse.", en = "LiDAR correction running \u2014 wait before launching the analysis."),
  acc_analysis_busy = list(fr = "Analyse en cours \u2014 patientez avant de corriger la desserte.", en = "Analysis running \u2014 wait before correcting the road network."),
  acc_ndp1_duration_note = list(fr = "Calcul long (~2-3 h) et gourmand en m\u00e9moire : la desserte est recal\u00e9e sur sa vraie position LiDAR, les tron\u00e7ons fant\u00f4mes retir\u00e9s et la largeur mesur\u00e9e. Fait UNE fois, puis r\u00e9utilis\u00e9 par les runs moteurs (case ci-dessous). Le r\u00e9sultat est \u00e9crit sur disque m\u00eame si le navigateur se ferme.", en = "Long (~2-3 h) and memory-heavy: the network is re-aligned to its true LiDAR position, phantom segments removed and width measured. Done ONCE, then reused by engine runs (checkbox below). The result is written to disk even if the browser closes."),
  acc_correct_done_fmt = list(fr = "Desserte corrig\u00e9e : %d tron\u00e7ons (%d BD TOPO conserv\u00e9s + %d ajout\u00e9s d'OSM).", en = "Corrected network: %d segments (%d BD TOPO kept + %d added from OSM)."),
  acc_correct_osm_indispo = list(fr = "OSM indisponible : desserte BD TOPO seule, sans compl\u00e9ment.", en = "OSM unavailable: BD TOPO network only, no complement."),
  acc_source_bdtopo = list(fr = "BD TOPO", en = "BD TOPO"),
  acc_source_osm = list(fr = "Ajout\u00e9 depuis OSM", en = "Added from OSM"),
  acc_source_detectee = list(fr = "Ajout\u00e9 par d\u00e9tection LiDAR", en = "Added by LiDAR detection"),
  # Titre de la legende de la couche corrigee (au-dessus de la BD TOPO). Il
  # nommait la VARIABLE (la source du troncon) alors qu'elle n'a le plus souvent
  # qu'une modalite, "BD TOPO" : tant qu'aucun ajout OSM ni detection LiDAR
  # n'apporte de troncon, la couche corrigee EST la BD TOPO, et la legende
  # n'apprenait rien. Il nomme desormais la COUCHE. La cle garde son nom : elle
  # designe toujours la meme legende, dont la palette reste par source.
  acc_compare_legend_source = list(fr = "Tron\u00e7on corrig\u00e9",
                                   en = "Corrected segment"),
  acc_correct_none = list(fr = "Aucune desserte corrig\u00e9e. Lancez la correction pour pouvoir l'utiliser dans les moteurs.", en = "No corrected network yet. Run the correction to use it in the engines."),
  acc_use_corrected = list(fr = "Utiliser la desserte corrig\u00e9e LiDAR", en = "Use the LiDAR-corrected road network"),
  acc_correct_failed = list(fr = "La correction LiDAR a \u00e9chou\u00e9.", en = "LiDAR correction failed."),
  acc_correct_no_lidar = list(fr = "Aucun nuage LiDAR HD dans le projet : correction impossible.", en = "No LiDAR HD point cloud in the project: correction not possible."),
  acc_correct_memory_guard = list(fr = "Correction LiDAR annul\u00e9e : la d\u00e9rivation du MNT lirait tout le nuage de points et d\u00e9passerait la m\u00e9moire disponible.", en = "LiDAR correction cancelled: deriving the DTM would read the whole point cloud and exceed available memory."),
  acc_layer_desserte_comparee = list(fr = "Desserte BD TOPO / corrig\u00e9e", en = "BD TOPO / corrected roads"),
  acc_compare_hint = list(fr = "Desserte BD TOPO color\u00e9e par classe, surcharg\u00e9e du statut de correction LiDAR l\u00e0 o\u00f9 la qualification a pu mesurer le tron\u00e7on.", en = "BD TOPO road network coloured by class, overlaid with the LiDAR correction status where qualification could measure the segment."),
  acc_compare_relief_vat = list(fr = "Fond : VAT (relief arch\u00e9o, rvt-py).", en = "Background: VAT (archaeological relief, rvt-py)."),
  acc_compare_relief_cvat = list(fr = "Fond : CVAT (relief arch\u00e9o combin\u00e9, RVT).", en = "Background: CVAT (combined archaeological relief, RVT)."),
  acc_compare_relief_hillshade = list(fr = "Fond : relief ombr\u00e9 multi-directionnel.", en = "Background: multi-directional shaded relief."),
  acc_cvat_prebuild_running = list(fr = "Fond relief CVAT : calcul unique sur l'emprise (~1 min)", en = "CVAT relief background: one-off computation over the extent (~1 min)"),
  acc_cvat_prebuild_done = list(fr = "Fond relief CVAT pr\u00eat.", en = "CVAT relief background ready."),
  acc_cvat_prebuild_failed = list(fr = "Fond relief CVAT indisponible (calcul\u00e9 \u00e0 la demande).", en = "CVAT relief background unavailable (computed on demand)."),
  acc_compare_building_relief = list(fr = "Calcul du fond relief en cours\u2026", en = "Computing the relief background\u2026"),
  acc_compare_legend_origine = list(fr = "BD TOPO (classe)", en = "BD TOPO (class)"),
  acc_compare_legend_corrigee = list(fr = "Correction LiDAR", en = "LiDAR correction"),
  acc_compare_non_mesure = list(fr = "Non mesur\u00e9 (hors couverture LiDAR)", en = "Not measured (outside LiDAR coverage)"),
  acc_desserte_route = list(fr = "Route", en = "Road"),
  acc_desserte_piste = list(fr = "Piste", en = "Track"),
  acc_desserte_reseau_public = list(fr = "R\u00e9seau public", en = "Public network"),
  acc_desserte_hors = list(fr = "Hors desserte", en = "Outside road network"),
  acc_desserte_en_service = list(fr = "En service", en = "In service"),
  acc_desserte_trouee = list(fr = "Trou\u00e9e sans route", en = "Clearing without road"),
  acc_desserte_abandonnee = list(fr = "Abandonn\u00e9e (recolonis\u00e9e)", en = "Abandoned (recolonised)"),
  acc_desserte_sans_signal = list(fr = "Aucun signal mesur\u00e9", en = "No signal measured"),
  acc_correct_attrs_lost = list(fr = "La qualification LiDAR a perdu la colonne 'classe' : desserte corrig\u00e9e inutilisable.", en = "LiDAR qualification dropped the 'classe' column: corrected network unusable."),
  acc_correct_invariant_broken = list(fr = "La correction LiDAR a perdu des tron\u00e7ons : correction refus\u00e9e.", en = "LiDAR correction dropped road segments: correction rejected."),
  acc_correct_write_failed = list(fr = "\u00c9chec d'\u00e9criture de la desserte corrig\u00e9e.", en = "Failed to write the corrected road network."),
  acc_desserte_ndp1_badge = list(fr = "Desserte corrig\u00e9e au LiDAR (g\u00e9om\u00e9trie recal\u00e9e, largeurs mesur\u00e9es) \u2014 entr\u00e9e de tous les moteurs.", en = "LiDAR-corrected road network (re-aligned geometry, measured widths) \u2014 input to all engines."),
  acc_desserte_ndp0_badge = list(fr = "Desserte corrig\u00e9e demand\u00e9e mais absente : repli sur la desserte brute.", en = "Corrected network requested but missing: fell back to the raw network."),
  acc_cable_departs_fmt = list(fr = "(%d places de d\u00e9p\u00f4t)", en = "(%d landings)"),
  acc_class_accessible_cable = list(fr = "Accessible au c\u00e2ble", en = "Cable-accessible"),
  # Libell\u00e9s de classes d'accessibilit\u00e9 (l\u00e9gende), communs aux moteurs
  acc_class_parcourable = list(fr = "Parcourable (engin)", en = "Traversable (machine)"),
  acc_class_accessible = list(fr = "Accessible", en = "Accessible"),
  acc_class_non_accessible = list(fr = "Non accessible", en = "Not accessible"),
  acc_class_inexploitable = list(fr = "Inexploitable", en = "Not workable"),
  acc_run = list(fr = "Lancer l'analyse", en = "Run analysis"),
  acc_running = list(fr = "Analyse d'accessibilit\u00e9 en cours\u2026", en = "Computing accessibility\u2026"),
  acc_busy_already = list(fr = "Une analyse d'accessibilit\u00e9 est d\u00e9j\u00e0 en cours.", en = "An accessibility analysis is already running."),
  acc_need_project = list(fr = "Chargez un projet avec une g\u00e9om\u00e9trie (UGF ou parcelles) avant de lancer l'analyse.", en = "Load a project with geometry (management units or parcels) before running."),
  acc_need_engine = list(fr = "S\u00e9lectionnez au moins un moteur d'exploitation.", en = "Select at least one harvesting engine."),
  acc_no_mnt = list(fr = "Aucun MNT disponible pour ce projet. Calculez d'abord les indicateurs (l'analyse r\u00e9utilise le MNT LiDAR du projet).", en = "No DEM available for this project. Compute the indicators first (the analysis reuses the project LiDAR DEM)."),
  acc_layer_label = list(fr = "Couche affich\u00e9e", en = "Displayed layer"),
  acc_layer_debardage = list(fr = "Classes de d\u00e9bardage", en = "Skidding distance classes"),
  acc_layer_debardage_accessfor = list(fr = "Classes de d\u00e9bardage/ACCESSFOR (IGN)", en = "Skidding classes/ACCESSFOR (IGN)"),
  acc_places_depot = list(fr = "Places de d\u00e9p\u00f4t", en = "Landing sites"),

  # Contenu des " i " du selecteur " Couche affichee ". Les seuils sont injectes
  # depuis foretaccess_config() par .acc_layer_info() (meme principe que la
  # legende DFCI) : ils ne doivent pas etre recopies en dur ici, sinon ils
  # divergeraient silencieusement du moteur le jour ou la config change.
  acc_layer_info_skidder = list(
    fr = "Zones exploitables au d\u00e9busqueur depuis la desserte : pente franchissable jusqu'\u00e0 %d %%, treuillage %d m en amont et %d m en aval. Les classes affich\u00e9es vont de \u00ab parcourable \u00bb \u00e0 \u00ab non accessible \u00bb.",
    en = "Areas workable by skidder from the road network: slope up to %d%%, winching %d m upslope and %d m downslope. Classes range from \"traversable\" to \"not accessible\"."),
  acc_layer_info_porteur = list(
    fr = "Zones exploitables au porteur : pente maximale %d %% en travers, %d %% en mont\u00e9e et %d %% en descente ; port\u00e9e de grue %d m depuis la piste.",
    en = "Areas workable by forwarder: maximum slope %d%% sidehill, %d%% uphill and %d%% downhill; %d m crane reach from the track."),
  acc_layer_info_dfci = list(
    fr = "D\u00e9fendabilit\u00e9 incendie depuis les voies DFCI : bandes de distance jusqu'\u00e0 %d m, et \u00ab non d\u00e9fendable \u00bb au-del\u00e0 de %d %% de pente. La provenance des voies (OSM tagu\u00e9 ou estim\u00e9es) est indiqu\u00e9e par le bandeau au-dessus de la carte.",
    en = "Fire defendability from DFCI roads: distance bands up to %d m, and \"not defendable\" beyond %d%% slope. The badge above the map states where the roads come from (tagged OSM or estimated)."),
  acc_layer_info_cable = list(
    fr = "D\u00e9bardage par c\u00e2ble-m\u00e2t : port\u00e9e jusqu'\u00e0 %d m depuis la ligne. Cette couche n'existe que si le moteur \u00ab C\u00e2ble-m\u00e2t \u00bb a \u00e9t\u00e9 coch\u00e9 avant l'analyse (balayage angulaire, calcul long).",
    en = "Cable-crane extraction: reach up to %d m from the line. This layer exists only if the \"Cable crane\" engine was ticked before the run (angular sweep, slow computation)."),
  acc_layer_info_debardage = list(
    fr = "Distance de d\u00e9bardage class\u00e9e depuis la desserte, tous moteurs coch\u00e9s confondus. Quand le raster national ACCESSFOR de l'IGN est disponible, la couche s'affiche en volet comparatif : le calcul \u00e0 gauche, la r\u00e9f\u00e9rence IGN \u00e0 droite, curseur d\u00e9pla\u00e7able.",
    en = "Skidding distance classes from the road network, across the ticked engines. When IGN's national ACCESSFOR raster is available, the layer is shown as a swipe comparison: this computation on the left, the IGN reference on the right."),
  acc_map_title = list(fr = "Carte d'accessibilit\u00e9", en = "Accessibility map"),

  # Profil en travers au clic (spec 030 cote foretaccess). Les libelles de bords
  # traduisent le vocabulaire TECHNIQUE rendu par le coeur (`bords$type`) : ne
  # pas renommer les cles, elles sont construites par concatenation.
  profil_titre = list(fr = "Profil en travers du tron\u00e7on",
                      en = "Road segment cross-section"),
  profil_calcul = list(fr = "Lecture du nuage LiDAR et coupe du tron\u00e7on\u2026",
                       en = "Reading the LiDAR cloud and cutting the section\u2026"),
  profil_axe_x = list(fr = "Distance \u00e0 l'axe (m)", en = "Distance from axis (m)"),
  profil_axe_y = list(fr = "Hauteur / sol (m)", en = "Height above ground (m)"),
  profil_legend_hauteur = list(fr = "Hauteur (m)", en = "Height (m)"),
  profil_serie_vegetation = list(fr = "Points hors sol", en = "Above-ground points"),
  profil_serie_sol = list(fr = "Points sol", en = "Ground points"),
  profil_serie_terrain = list(fr = "Profil du terrain", en = "Ground profile"),
  profil_serie_chaussee = list(fr = "Chauss\u00e9e ajust\u00e9e", en = "Fitted crown"),
  profil_serie_axe = list(fr = "Axe du tron\u00e7on", en = "Segment axis"),
  profil_bord_drivable = list(fr = "Chauss\u00e9e roulable", en = "Drivable"),
  profil_bord_road = list(fr = "Plateforme", en = "Road"),
  profil_bord_rescue = list(fr = "Bande de secours", en = "Rescue"),
  profil_bord_right_of_way = list(fr = "Emprise", en = "Right of way"),
  profil_bord_shoulder = list(fr = "Accotement", en = "Shoulder"),
  profil_station_fmt = list(fr = "Cha\u00eenage %.0f m sur le tron\u00e7on \u2014 %d points LiDAR",
                            en = "Chainage %.0f m along the segment \u2014 %d LiDAR points"),
  profil_no_project = list(fr = "Aucun projet ouvert.", en = "No project open."),
  profil_no_desserte = list(fr = "Aucune desserte corrig\u00e9e : lancez d'abord la correction LiDAR.",
                            en = "No corrected road network: run the LiDAR correction first."),
  profil_no_lidar = list(fr = "Aucun nuage LiDAR dans le projet : le profil en travers en a besoin.",
                         en = "No LiDAR cloud in the project: the cross-section needs one."),
  profil_no_mnt = list(fr = "Aucun MNT disponible pour ce projet.",
                       en = "No DTM available for this project."),
  profil_no_segment = list(fr = "Aucun tron\u00e7on \u00e0 moins de 25 m du point cliqu\u00e9.",
                           en = "No segment within 25 m of the clicked point."),
  profil_failed = list(fr = "Le calcul du profil en travers a \u00e9chou\u00e9.",
                       en = "The cross-section computation failed."),
  profil_bad_point = list(fr = "Point cliqu\u00e9 illisible.", en = "Unreadable clicked point."),
  acc_legend_title = list(fr = "Classe d'accessibilit\u00e9", en = "Accessibility class"),
  acc_dfci_heuristic_badge = list(fr = "Aucune desserte tagu\u00e9e DFCI (ref:FR:DFCI) sur l'emprise \u2014 sources DFCI estim\u00e9es (routes et pistes foresti\u00e8res).", en = "No road tagged DFCI (ref:FR:DFCI) in the area \u2014 DFCI sources estimated (forest roads and tracks)."),
  acc_dfci_osm_badge = list(fr = "R\u00e9seau DFCI OpenStreetMap (ref:FR:DFCI).", en = "OpenStreetMap DFCI network (ref:FR:DFCI)."),
  acc_dfci_defendable_fmt = list(fr = "%d \u00e0 %d m d\u00e9fendable", en = "%d\u2013%d m defendable"),
  acc_dfci_inaccessible = list(fr = "Inaccessible", en = "Inaccessible"),
  acc_dfci_non_defendable_pente = list(fr = "Non d\u00e9fendable (pente)", en = "Not defendable (slope)"),
  acc_download_gpkg = list(fr = "T\u00e9l\u00e9charger le GeoPackage", en = "Download GeoPackage"),
  acc_export_empty = list(fr = "Aucun r\u00e9sultat d'accessibilit\u00e9 \u00e0 exporter.", en = "No accessibility result to export."),
  acc_done_fmt = list(fr = "Accessibilit\u00e9 calcul\u00e9e (%d moteur(s)).", en = "Accessibility computed (%d engine(s))."),
  accessibility_no_foretaccess = list(fr = "Le paquet 'foretaccess' n'est pas install\u00e9.", en = "The 'foretaccess' package is not installed."),
  accessibility_need_project = list(fr = "Chargez un projet avec une g\u00e9om\u00e9trie avant de lancer l'analyse.", en = "Load a project with geometry before running."),
  accessibility_need_engine = list(fr = "S\u00e9lectionnez au moins un moteur.", en = "Select at least one engine."),
  accessibility_desserte_failed = list(fr = "\u00c9chec de l'acquisition de la desserte (OpenStreetMap).", en = "Road network acquisition failed (OpenStreetMap)."),
  accessibility_mnt_failed = list(fr = "\u00c9chec de l'acquisition du MNT IGN RGE ALTI 5 m. V\u00e9rifiez la connexion r\u00e9seau.", en = "IGN RGE ALTI 5 m DEM acquisition failed. Check the network connection."),
  accessibility_desserte_empty = list(fr = "Aucune desserte trouv\u00e9e sur l'emprise du projet.", en = "No road network found over the project area."),
  accessibility_preprocess_failed = list(fr = "\u00c9chec du pr\u00e9traitement (MNT / desserte / for\u00eat).", en = "Preprocessing failed (DEM / roads / forest)."),
  accessibility_engine_failed = list(fr = "\u00c9chec d'un moteur d'accessibilit\u00e9.", en = "An accessibility engine failed."),
  accessibility_cable_departs_failed = list(fr = "\u00c9chec du calcul des places de d\u00e9p\u00f4t (c\u00e2ble).", en = "Landing-sites computation failed (cable)."),

  # ============================================================
  # Validation ACCESSFOR (r\u00e9f\u00e9rence IGN)
  # ============================================================
  accessfor_no_layer = list(fr = "Aucune couche \u00ab classes de d\u00e9bardage \u00bb : lancez d'abord un calcul d\u00e9busqueur.", en = "No skidding-classes layer: run a skidder analysis first."),
  accessfor_no_foretaccess = list(fr = "Le paquet 'foretaccess' n'est pas install\u00e9.", en = "The 'foretaccess' package is not installed."),
  accessfor_no_happign = list(fr = "Le paquet 'happign' (WFS IGN) n'est pas install\u00e9.", en = "The 'happign' package (IGN WFS) is not installed."),
  accessfor_bad_engine = list(fr = "Moteur non support\u00e9 par ACCESSFOR.", en = "Engine not supported by ACCESSFOR."),
  accessfor_no_crosswalk = list(fr = "Table de correspondance ACCESSFOR indisponible (foretaccess).", en = "ACCESSFOR correspondence table unavailable (foretaccess)."),
  accessfor_wfs_failed = list(fr = "\u00c9chec de la r\u00e9cup\u00e9ration de la couche ACCESSFOR (WFS IGN). V\u00e9rifiez la connexion r\u00e9seau.", en = "ACCESSFOR layer fetch failed (IGN WFS). Check the network connection."),
  accessfor_wfs_empty = list(fr = "Aucune donn\u00e9e ACCESSFOR sur l'emprise du projet.", en = "No ACCESSFOR data over the project area."),
  accessfor_reclass_failed = list(fr = "\u00c9chec de la reclassification vers les codes ACCESSFOR.", en = "Reclassification to ACCESSFOR codes failed."),
  accessfor_rasterize_failed = list(fr = "\u00c9chec de la rasterisation de la couche ACCESSFOR.", en = "ACCESSFOR layer rasterization failed."),
  accessfor_no_overlap = list(fr = "Aucune cellule commune entre le calcul et ACCESSFOR sur l'emprise.", en = "No common cell between the computation and ACCESSFOR over the area."),

  # ============================================================
  # Desserte \u2014 cr\u00e9ation de r\u00e9seau (For\u00eatAccess \u2014 onglet Terrain)
  # ============================================================
  dess_intro = list(fr = "Conception d'un r\u00e9seau de desserte foresti\u00e8re reliant les parcelles au r\u00e9seau existant, au moindre co\u00fbt de construction, \u00e0 partir du MNT IGN RGE ALTI 5 m, de la desserte IGN BD TOPO et du masque for\u00eat IGN BD For\u00eat V2.", en = "Designs a forest-road network connecting the parcels to the existing network at least construction cost, from the IGN RGE ALTI 5 m DEM, the IGN BD TOPO road network and the IGN BD For\u00eat V2 forest mask."),
  dess_engine_label = list(fr = "Moteur de cr\u00e9ation", en = "Creation engine"),
  dess_engine_glouton = list(fr = "Glouton (MTAP)", en = "Greedy (MTAP)"),
  dess_engine_steiner = list(fr = "Steiner (arbre couvrant) \u2014 bien moins cher, bien plus long", en = "Steiner (spanning tree) \u2014 far cheaper, far slower"),
  dess_slow_help = list(fr = "Calcul tr\u00e8s long : le glouton trace une route par parcelle sur une grille \u00e0 5 m. Le temps d\u00e9pend de la SURFACE de l'emprise (parcelles + tampon), pas du nombre de parcelles : comptez ~10 min pour 300 000 cellules, et plusieurs dizaines de minutes au-del\u00e0 du million. Le calcul continue en arri\u00e8re-plan si vous changez d'onglet.", en = "Very long computation: greedy traces one road per parcel on a 5 m grid. Time depends on the AREA of the extent (parcels + buffer), not on the parcel count: allow ~10 min for 300,000 cells, and several tens of minutes beyond one million. The computation keeps running in the background if you switch tabs."),
  dess_phase_mnt = list(fr = "Acquisition du MNT", en = "Fetching the DEM"),
  dess_phase_desserte = list(fr = "Acquisition de la desserte existante", en = "Fetching the existing road network"),
  dess_phase_foret = list(fr = "Acquisition du masque for\u00eat", en = "Fetching the forest mask"),
  dess_phase_preprocess = list(fr = "Pr\u00e9traitement (pente, franchissabilit\u00e9)", en = "Preprocessing (slope, trafficability)"),
  dess_phase_cout = list(fr = "Surface de co\u00fbt de construction", en = "Construction-cost surface"),
  dess_phase_moteur = list(fr = "Moteur glouton (\u00e9tape la plus longue)", en = "Greedy engine (longest step)"),
  dess_buffer = list(fr = "Zone tampon autour des parcelles (km)", en = "Buffer around the parcels (km)"),
  dess_buffer_help = list(fr = "\u00c9largit l'emprise du MNT et de la desserte : le raccordement vient des routes ext\u00e9rieures. 0 = emprise parcelles seule.", en = "Widens the DEM and road-network extent: the connection comes from outside roads. 0 = parcel extent only."),
  dess_skidding = list(fr = "Distance de d\u00e9bardage (m)", en = "Skidding distance (m)"),
  desserte_core_trop_ancien = list(fr = "Le c\u0153ur foretaccess install\u00e9 ne sait pas tarifer le terrassement ni plafonner la pente constructible (spec 029). Mettre \u00e0 jour foretaccess, ou revenir au bar\u00e8me avec le plafond par d\u00e9faut.", en = "The installed foretaccess core cannot price earthwork nor cap the constructible slope (spec 029). Update foretaccess, or fall back to the step scale with the default ceiling."),
  dess_methode_pente = list(fr = "Tarification de la pente", en = "Slope pricing"),
  dess_methode_bareme = list(fr = "Bar\u00e8me", en = "Step scale"),
  dess_methode_terrassement = list(fr = "Terrassement", en = "Earthwork"),
  dess_methode_pente_help = list(fr = "Le terrassement chiffre un volume de terre ; le bar\u00e8me applique une grille par classe de pente. Les deux donnent des co\u00fbts m\u00e9dians comparables, mais des trac\u00e9s diff\u00e9rents \u00e0 plus de la moiti\u00e9. Le bar\u00e8me est aveugle \u00e0 la largeur de plateforme.", en = "Earthwork prices a volume of soil; the step scale applies a grid by slope class. Both yield comparable median costs, but more than half of the routes differ. The step scale is blind to platform width."),
  dess_largeur = list(fr = "Largeur de plateforme (m)", en = "Platform width (m)"),
  dess_largeur_help = list(fr = "Largeur vis\u00e9e par le gestionnaire. Sans effet avec le bar\u00e8me : le volume terrass\u00e9 cro\u00eet comme son carr\u00e9, ce que le bar\u00e8me ne sait pas repr\u00e9senter.", en = "Width targeted by the manager. No effect with the step scale: earthwork volume grows as its square, which the step scale cannot represent."),
  dess_pente_max = list(fr = "Pente maximale constructible (%)", en = "Maximum constructible slope (%)"),
  dess_pente_max_help = list(fr = "Au-del\u00e0 de ce seuil, aucune route n\u2019est trac\u00e9e. L\u2019augmenter ouvre du terrain que le bar\u00e8me refusait : le co\u00fbt y est tr\u00e8s \u00e9lev\u00e9 mais FINI, donc dissuasif et non interdit \u2014 dans un corridor sans alternative, le solveur le prendra.", en = "Above this threshold no road is traced. Raising it opens terrain the step scale refused: the cost there is very high but FINITE, hence deterrent rather than forbidden \u2014 in a corridor with no alternative, the solver will take it."),
  dess_skidding_help = list(fr = "Une zone \u00e0 moins de cette distance d'une route est consid\u00e9r\u00e9e comme DESSERVIE : aucune route n'y sera cr\u00e9\u00e9e. Ce param\u00e8tre change le r\u00e9sultat, pas seulement la dur\u00e9e \u2014 plus il est grand, moins il y a de routes \u00e0 construire. \u00c0 0, le moteur trace depuis chaque cellule de parcelle : r\u00e9seau sur-connect\u00e9 et calcul interminable.", en = "An area within this distance of a road counts as SERVED: no road will be created there. This parameter changes the result, not just the duration \u2014 the larger it is, the fewer roads to build. At 0 the engine traces from every parcel cell: over-connected network and endless computation."),
  dess_run = list(fr = "G\u00e9n\u00e9rer la desserte", en = "Generate the network"),
  dess_running = list(fr = "Cr\u00e9ation de la desserte en cours\u2026", en = "Creating the road network\u2026"),
  dess_map_title = list(fr = "Carte de desserte", en = "Road-network map"),
  dess_summary_title = list(fr = "R\u00e9seau cr\u00e9\u00e9", en = "Created network"),
  dess_opacity = list(fr = "Opacit\u00e9 du r\u00e9seau", en = "Network opacity"),
  dess_no_result_yet = list(fr = "Aucun r\u00e9seau calcul\u00e9. Lancez la g\u00e9n\u00e9ration pour l'afficher.", en = "No network computed yet. Run the generation to display it."),
  dess_cache_loaded = list(fr = "R\u00e9seau de desserte pr\u00e9c\u00e9dent charg\u00e9.", en = "Previous road network loaded."),
  dess_badge_desservies = list(fr = "Parcelles desservies", en = "Parcels served"),
  dess_badge_connexe = list(fr = "R\u00e9seau connexe", en = "Connected network"),
  dess_badge_raccorde = list(fr = "Routes raccord\u00e9es", en = "Roads connected"),
  dess_badge_routes = list(fr = "Routes cr\u00e9\u00e9es", en = "Roads created"),
  dess_badge_integrite = list(fr = "Int\u00e9grit\u00e9 du r\u00e9seau", en = "Network integrity"),
  dess_badge_infractions = list(fr = "Infractions", en = "Violations"),
  dess_badge_orphelins = list(fr = "Composants orphelins", en = "Orphan components"),

  # Contenu des " i " des badges de resultat (sous-onglet Desserte). Chaque
  # texte dit ce que le chiffre MESURE et comment le lire - pas ce qu'il vaut.
  dess_badge_info_desservies = list(
    fr = "Parcelles atteintes par le r\u00e9seau obtenu, sur le total de la zone, \u00e0 la distance de d\u00e9bardage retenue. Augmenter cette distance dessert plus de parcelles sans construire davantage.",
    en = "Parcels reached by the resulting network, out of the total, at the chosen skidding distance. Increasing that distance serves more parcels without building more."),
  dess_badge_info_raccorde = list(
    fr = "Toutes les routes cr\u00e9\u00e9es sont-elles rattach\u00e9es au r\u00e9seau existant ? C'est l'indicateur de qualit\u00e9 du trac\u00e9. Il remplace \u00ab r\u00e9seau connexe \u00bb, presque toujours faux parce que domin\u00e9 par la fragmentation du r\u00e9seau existant, donc trompeur.",
    en = "Are all created roads attached to the existing network? This is the quality indicator of the layout. It replaces \"connected network\", almost always false because dominated by the fragmentation of the existing network."),
  dess_badge_info_routes = list(
    fr = "Nombre de routes cr\u00e9\u00e9es par le moteur. Z\u00e9ro n'est pas un \u00e9chec : le r\u00e9seau existant suffit d\u00e9j\u00e0 pour la distance de d\u00e9bardage retenue.",
    en = "Number of roads created by the engine. Zero is not a failure: the existing network already suffices at the chosen skidding distance."),
  dess_badge_info_cout = list(
    fr = "Co\u00fbt cumul\u00e9 des routes cr\u00e9\u00e9es, dans l'unit\u00e9 du raster de co\u00fbt (pente, franchissabilit\u00e9, terrassement selon la m\u00e9thode choisie). Il sert \u00e0 comparer deux trac\u00e9s, pas \u00e0 chiffrer un devis.",
    en = "Cumulated cost of the created roads, in the unit of the cost raster (slope, trafficability, earthworks depending on the chosen method). Use it to compare two layouts, not as a quote."),
  dess_badge_info_integrite = list(
    fr = "Contr\u00f4le d'int\u00e9grit\u00e9 indisponible : `dessertR` est injoignable. Ce n'est PAS \u00ab aucune infraction \u00bb, c'est \u00ab on ne sait pas \u00bb.",
    en = "Integrity check unavailable: `dessertR` is unreachable. This is NOT \"no violation\", it is \"unknown\"."),
  dess_badge_info_infractions = list(
    fr = "Tron\u00e7ons violant l'une des deux contraintes de l'annexe ACCESSFOR (rapport DSF f\u00e9vrier 2025) : une piste doit \u00eatre connect\u00e9e \u00e0 une route foresti\u00e8re ou au r\u00e9seau public, une route foresti\u00e8re au r\u00e9seau public. Ils sont signal\u00e9s, jamais retir\u00e9s.",
    en = "Segments violating either ACCESSFOR annex constraint (DSF report, February 2025): a track must connect to a forest road or the public network, a forest road to the public network. They are flagged, never removed."),
  dess_badge_info_orphelins = list(
    fr = "Composants du r\u00e9seau obtenu qui ne rejoignent pas le r\u00e9seau public, sur le nombre total de composants. Un massif tr\u00e8s fragment\u00e9 en compte beaucoup sans que le trac\u00e9 propos\u00e9 y soit pour rien.",
    en = "Components of the resulting network that do not reach the public network, out of the total. A heavily fragmented massif has many, regardless of the proposed layout."),
  dess_integrite_na = list(fr = "Non contr\u00f4l\u00e9e", en = "Not checked"),
  dess_integrite_title = list(fr = "Int\u00e9grit\u00e9 du r\u00e9seau", en = "Network integrity"),
  dess_integrite_intro = list(fr = "V\u00e9rifie la coh\u00e9rence du r\u00e9seau obtenu (existant + cr\u00e9\u00e9) : infractions de connectivit\u00e9 et composants isol\u00e9s. Calcul long \u2014 plusieurs minutes sur une grande emprise \u2014 d'o\u00f9 une action s\u00e9par\u00e9e du calcul de desserte.", en = "Checks the coherence of the resulting network (existing + created): connectivity violations and isolated components. Long computation \u2014 several minutes on a large extent \u2014 hence a separate action from the network creation."),
  dess_integrite_run = list(fr = "Contr\u00f4ler l'int\u00e9grit\u00e9", en = "Check integrity"),
  dess_integrite_running = list(fr = "Contr\u00f4le d'int\u00e9grit\u00e9 du r\u00e9seau\u2026", en = "Checking network integrity\u2026"),
  dess_integrite_done = list(fr = "Contr\u00f4le d'int\u00e9grit\u00e9 termin\u00e9.", en = "Integrity check complete."),
  dess_integrite_hint = list(fr = "Lancez le contr\u00f4le pour afficher les infractions et les composants isol\u00e9s.", en = "Run the check to display violations and isolated components."),
  desserte_integrite_no_dessertr = list(fr = "Paquet dessertR absent : contr\u00f4le d'int\u00e9grit\u00e9 indisponible.", en = "dessertR package missing: integrity check unavailable."),
  desserte_integrite_no_reseau = list(fr = "Aucun r\u00e9seau \u00e0 contr\u00f4ler : lancez d'abord la g\u00e9n\u00e9ration de la desserte.", en = "No network to check: run the road-network generation first."),
  desserte_integrite_failed = list(fr = "Le contr\u00f4le d'int\u00e9grit\u00e9 a \u00e9chou\u00e9.", en = "The integrity check failed."),
  dess_optim_title = list(fr = "Optimisation du r\u00e9seau", en = "Network optimisation"),
  dess_optim_intro = list(fr = "Rejoue plusieurs constructions et retient la moins co\u00fbteuse. Chaque essai est une construction compl\u00e8te : comptez un peu plus que le calcul de desserte lui-m\u00eame, pour un gain de l'ordre de 10 % sur le co\u00fbt.", en = "Replays several builds and keeps the cheapest. Each trial is a full build: allow slightly more than the network creation itself, for a cost gain of around 10%."),
  dess_optim_strategie = list(fr = "Strat\u00e9gie", en = "Strategy"),
  dess_optim_multistart = list(fr = "Multi-d\u00e9parts", en = "Multistart"),
  dess_optim_recuit = list(fr = "Recuit simul\u00e9", en = "Simulated annealing"),
  dess_optim_riprute = list(fr = "Rip-up & reroute", en = "Rip-up & reroute"),
  dess_optim_n_start = list(fr = "Nombre d'essais", en = "Number of trials"),
  dess_optim_run = list(fr = "Optimiser le r\u00e9seau", en = "Optimise the network"),
  dess_optim_running = list(fr = "Optimisation du r\u00e9seau en cours\u2026", en = "Optimising the network\u2026"),
  dess_optim_done = list(fr = "Optimisation termin\u00e9e.", en = "Optimisation complete."),
  dess_optim_hint = list(fr = "Lancez l'optimisation pour comparer son co\u00fbt \u00e0 celui du r\u00e9seau courant.", en = "Run the optimisation to compare its cost with the current network."),
  desserte_optim_bad_strategie = list(fr = "Strat\u00e9gie d'optimisation inconnue.", en = "Unknown optimisation strategy."),
  desserte_optim_no_entrees = list(fr = "Entr\u00e9es terrain indisponibles pour l'optimisation.", en = "Terrain inputs unavailable for the optimisation."),
  desserte_optim_failed = list(fr = "L'optimisation du r\u00e9seau a \u00e9chou\u00e9.", en = "The network optimisation failed."),
  dess_osm_title = list(fr = "Compl\u00e9ment OpenStreetMap", en = "OpenStreetMap complement"),
  dess_osm_intro = list(fr = "Recherche dans OpenStreetMap les pistes absentes de la BD TOPO, puis les recoupe avec le r\u00e9seau existant. Le recoupement demande une \u00e0 deux minutes ; l'acquisition d\u00e9pend du serveur OpenStreetMap, qui limite le d\u00e9bit et peut faire patienter plusieurs minutes aux heures charg\u00e9es. Le calcul continue en arri\u00e8re-plan.", en = "Looks for tracks missing from BD TOPO in OpenStreetMap, then cross-checks them against the existing network. The cross-check takes a minute or two; acquisition depends on the OpenStreetMap server, which rate-limits and may keep you waiting several minutes at busy times. The computation keeps running in the background."),
  dess_osm_run = list(fr = "Comparer \u00e0 OpenStreetMap", en = "Compare with OpenStreetMap"),
  dess_osm_running = list(fr = "Comparaison OpenStreetMap en cours\u2026", en = "Comparing with OpenStreetMap\u2026"),
  dess_osm_done_fmt = list(fr = "%d tron\u00e7ons OpenStreetMap analys\u00e9s.", en = "%d OpenStreetMap segments analysed."),
  dess_osm_hint = list(fr = "Lancez la comparaison pour rep\u00e9rer les pistes absentes de la BD TOPO.", en = "Run the comparison to spot tracks missing from BD TOPO."),
  desserte_osm_failed = list(fr = "La comparaison OpenStreetMap a \u00e9chou\u00e9.", en = "The OpenStreetMap comparison failed."),
  desserte_osm_empty = list(fr = "Aucune piste OpenStreetMap sur cette emprise.", en = "No OpenStreetMap track on this extent."),
  dess_detect_title = list(fr = "D\u00e9tection de routes non cartographi\u00e9es", en = "Detection of unmapped roads"),
  dess_detect_intro = list(fr = "Cherche dans le relief, et dans le nuage LiDAR quand il est disponible, des routes absentes de la BD TOPO.", en = "Looks for roads missing from BD TOPO in the terrain, and in the LiDAR point cloud when available."),
  dess_detect_warn = list(fr = "Traitement le plus lourd de l'onglet : comptez plusieurs minutes et jusqu'\u00e0 8 Go de m\u00e9moire sur une emprise de ~1 800 ha, davantage avec le nuage LiDAR. Le calcul est refus\u00e9 si la m\u00e9moire disponible est insuffisante.", en = "The heaviest processing in this tab: allow several minutes and up to 8 GB of memory on a ~1,800 ha extent, more with the LiDAR cloud. The run is refused if available memory is insufficient."),
  dess_detect_lidar = list(fr = "Utiliser le nuage LiDAR (plus s\u00fbr, plus lent)", en = "Use the LiDAR point cloud (safer, slower)"),
  dess_detect_run = list(fr = "D\u00e9tecter les routes", en = "Detect roads"),
  dess_detect_running = list(fr = "D\u00e9tection de routes en cours\u2026", en = "Detecting roads\u2026"),
  dess_detect_done_fmt = list(fr = "%d route(s) d\u00e9tect\u00e9e(s) hors BD TOPO.", en = "%d road(s) detected outside BD TOPO."),
  dess_detect_hint = list(fr = "Lancez la d\u00e9tection pour rechercher des routes absentes de la BD TOPO.", en = "Run the detection to look for roads missing from BD TOPO."),
  dess_detect_sans_lidar = list(fr = "D\u00e9tection men\u00e9e sans canal de surface : le c\u0153ur la signale comme nettement moins s\u00fbre. Une absence de d\u00e9tection ne vaut pas constat d'absence de route.", en = "Detection run without the surface channel: the core flags it as markedly less reliable. No detection does not mean no road."),
  dess_detect_conf_fmt = list(fr = "Confiance moyenne du classement : %.0f %% des crit\u00e8res renseign\u00e9s. Les crit\u00e8res foss\u00e9s et NDVI ne sont pas encore fournis par l'application.", en = "Mean classification confidence: %.0f%% of criteria filled. The ditch and NDVI criteria are not yet supplied by the application."),
  dess_detect_osm_fmt = list(fr = "%d tron\u00e7on(s) portent une proposition de balisage OpenStreetMap, export\u00e9e dans le GeoPackage. C'est une PROPOSITION \u00e0 valider : rien n'est t\u00e9l\u00e9vers\u00e9 vers OpenStreetMap.", en = "%d segment(s) carry an OpenStreetMap tagging proposal, exported to the GeoPackage. It is a PROPOSAL to review: nothing is uploaded to OpenStreetMap."),
  dess_osm_layer = list(fr = "Piste OpenStreetMap absente de la BD TOPO", en = "OpenStreetMap track missing from BD TOPO"),
  dess_osm_layer_note = list(fr = "Partie du tron\u00e7on OSM situ\u00e9e \u00e0 plus de %s m de la BD TOPO : desserte potentiellement manquante, \u00e0 v\u00e9rifier sur le terrain.", en = "Part of the OSM segment more than %s m away from BD TOPO: potentially missing access, to be checked on the ground."),
  dess_detect_popup_conf = list(fr = "Confiance du classement :", en = "Classification confidence:"),
  dess_detect_popup_motif = list(fr = "Crit\u00e8res :", en = "Criteria:"),
  dess_detect_popup_osm = list(fr = "Balisage OpenStreetMap propos\u00e9 :", en = "Proposed OpenStreetMap tagging:"),
  dess_detect_popup_osm_note = list(fr = "Proposition \u00e0 valider : rien n'est t\u00e9l\u00e9vers\u00e9.", en = "Proposal to review: nothing is uploaded."),
  dess_detect_classe_route_forestiere = list(fr = "Route foresti\u00e8re", en = "Forest road"),
  dess_detect_classe_piste_forestiere = list(fr = "Piste foresti\u00e8re", en = "Forest track"),
  dess_detect_classe_desserte = list(fr = "Desserte (nature ind\u00e9termin\u00e9e)", en = "Access route (undetermined kind)"),
  dess_detect_classe_cloisonnement_exploitation = list(fr = "Cloisonnement d'exploitation", en = "Extraction rack"),
  dess_detect_classe_layon_parcellaire = list(fr = "Layon parcellaire", en = "Boundary ride"),
  dess_detect_classe_pare_feu = list(fr = "Pare-feu", en = "Firebreak"),
  dess_detect_classe_indetermine = list(fr = "Ind\u00e9termin\u00e9", en = "Undetermined"),
  desserte_detect_no_dessertr = list(fr = "Paquet dessertR absent : d\u00e9tection indisponible.", en = "dessertR package missing: detection unavailable."),
  desserte_detect_no_entrees = list(fr = "Entr\u00e9es terrain indisponibles pour la d\u00e9tection.", en = "Terrain inputs unavailable for the detection."),
  desserte_detect_failed = list(fr = "La d\u00e9tection de routes a \u00e9chou\u00e9.", en = "The road detection failed."),
  dess_badge_cout = list(fr = "Co\u00fbt total", en = "Total cost"),
  dess_done_none_fmt = list(fr = "Aucune route \u00e0 construire : le r\u00e9seau existant dessert d\u00e9j\u00e0 toutes les parcelles \u00e0 %.0f m de d\u00e9bardage.", en = "No road to build: the existing network already serves every parcel within %.0f m of skidding."),
  dess_no_road_needed = list(fr = "Le r\u00e9seau existant suffit pour la distance de d\u00e9bardage retenue. R\u00e9duisez cette distance pour voir quelles routes seraient n\u00e9cessaires.", en = "The existing network is sufficient for the chosen skidding distance. Lower that distance to see which roads would be needed."),
  dess_yes = list(fr = "Oui", en = "Yes"),
  dess_no = list(fr = "Non", en = "No"),
  dess_download_gpkg = list(fr = "T\u00e9l\u00e9charger le GeoPackage", en = "Download GeoPackage"),
  dess_download_gpkg_note = list(fr = "Contient aussi le r\u00e9seau typ\u00e9, les pistes OpenStreetMap et les routes d\u00e9tect\u00e9es, pour les actions qui ont tourn\u00e9.", en = "Also contains the typed network, the OpenStreetMap tracks and the detected roads, for whichever actions have run."),
  dess_cache_path = list(fr = "Couches du projet :", en = "Project layers:"),
  dess_export_empty = list(fr = "Aucun r\u00e9seau de desserte \u00e0 exporter.", en = "No road network to export."),
  dess_busy_already = list(fr = "Une g\u00e9n\u00e9ration de desserte est d\u00e9j\u00e0 en cours.", en = "A road-network generation is already running."),
  dess_need_project = list(fr = "Chargez un projet avec une g\u00e9om\u00e9trie (UGF ou parcelles) avant de lancer la g\u00e9n\u00e9ration.", en = "Load a project with geometry (management units or parcels) before running."),
  dess_need_engine = list(fr = "S\u00e9lectionnez un moteur de cr\u00e9ation.", en = "Select a creation engine."),
  dess_done_fmt = list(fr = "Desserte cr\u00e9\u00e9e (%d/%d parcelles desservies).", en = "Road network created (%d/%d parcels served)."),
  desserte_no_foretaccess = list(fr = "Le paquet 'foretaccess' n'est pas install\u00e9.", en = "The 'foretaccess' package is not installed."),
  desserte_need_project = list(fr = "Chargez un projet avec une g\u00e9om\u00e9trie avant de lancer la g\u00e9n\u00e9ration.", en = "Load a project with geometry before running."),
  desserte_need_engine = list(fr = "S\u00e9lectionnez un moteur de cr\u00e9ation.", en = "Select a creation engine."),
  desserte_desserte_failed = list(fr = "\u00c9chec de l'acquisition de la desserte existante (IGN BD TOPO).", en = "Existing road-network acquisition failed (IGN BD TOPO)."),
  desserte_desserte_empty = list(fr = "Aucune desserte existante trouv\u00e9e sur l'emprise du projet.", en = "No existing road network found over the project area."),
  desserte_mnt_failed = list(fr = "\u00c9chec de l'acquisition du MNT IGN RGE ALTI 5 m. V\u00e9rifiez la connexion r\u00e9seau.", en = "IGN RGE ALTI 5 m DEM acquisition failed. Check the network connection."),
  desserte_preprocess_failed = list(fr = "\u00c9chec du pr\u00e9traitement (MNT / desserte / for\u00eat).", en = "Preprocessing failed (DEM / roads / forest)."),
  desserte_cout_failed = list(fr = "\u00c9chec du calcul de la surface de co\u00fbt de construction.", en = "Construction-cost surface computation failed."),
  desserte_engine_failed = list(fr = "\u00c9chec du moteur de cr\u00e9ation de desserte.", en = "Road-network creation engine failed."),
  desserte_memory_guard = list(fr = "Emprise trop grande pour la m\u00e9moire disponible : le moteur glouton d\u00e9passerait la RAM et ferait tomber la machine. R\u00e9duisez la zone tampon.", en = "Extent too large for the available memory: the greedy engine would exceed RAM and bring the machine down. Reduce the buffer."),
  dess_mem_estimate_fmt = list(fr = "Emprise \u00e0 5 m : %s cellules \u2014 pic m\u00e9moire estim\u00e9 %s Go (RAM libre %s Go).", en = "Extent at 5 m: %s cells \u2014 estimated memory peak %s GB (free RAM %s GB)."),
  dess_mem_ok = list(fr = "Empreinte m\u00e9moire compatible avec cette machine.", en = "Memory footprint fits this machine."),
  dess_mem_risk = list(fr = "Empreinte m\u00e9moire trop \u00e9lev\u00e9e : r\u00e9duisez la zone tampon avant de lancer.", en = "Memory footprint too high: reduce the buffer before running."),

  # Typage du r\u00e9seau (flux de bois mobilis\u00e9)
  dess_typage_title = list(fr = "Typage du r\u00e9seau", en = "Network typing"),
  dess_typage_intro = list(fr = "Classe les tron\u00e7ons cr\u00e9\u00e9s (primaire / secondaire / tertiaire) selon le flux de bois mobilis\u00e9. N\u00e9cessite un r\u00e9seau g\u00e9n\u00e9r\u00e9 et le volume P1 des parcelles.", en = "Classifies the created tron\u00e7ons (primary / secondary / tertiary) by mobilised wood flux. Requires a generated network and the parcels' P1 volume."),
  dess_typage_taux = list(fr = "Taux de pr\u00e9l\u00e8vement (par an)", en = "Removal rate (per year)"),
  dess_typage_voie = list(fr = "Taux de pr\u00e9l\u00e8vement", en = "Removal rate"),
  dess_typage_voie_saisi = list(fr = "Saisi", en = "Typed in"),
  dess_typage_voie_ifn = list(fr = "R\u00e9f\u00e9rentiel IFN (pr\u00e9l\u00e8vement du domaine)", en = "IFN reference (stand-level harvest)"),
  dess_typage_taux_regional = list(fr = "Taux IFN r\u00e9gional (SER %s)", en = "Regional IFN rate (SER %s)"),
  dess_typage_taux_mixte = list(fr = "Taux IFN r\u00e9gional pour %d parcelles sur %d", en = "Regional IFN rate for %d parcels out of %d"),
  dess_typage_taux_domaine = list(fr = "Le taux est le pr\u00e9l\u00e8vement moyen du domaine, toutes essences (pas celui de l'essence de la parcelle).", en = "The rate is the mean removal of the domain, all species (not that of the parcel's species)."),
  dess_typage_taux_national = list(fr = "Taux IFN national (pas de r\u00e9f\u00e9rence r\u00e9gionale)", en = "National IFN rate (no regional reference)"),
  dess_typage_volume_ifn = list(fr = "Volume sur pied : r\u00e9f\u00e9rence IFN r\u00e9gionale pour %d parcelles sur %d (pas de mesure).", en = "Standing volume: IFN regional reference for %d parcels out of %d (no measurement)."),
  dess_typage_essences_nr = list(fr = "%d parcelles portent une essence non reconnue par l'IFN : leur volume mobilis\u00e9 reste vide.", en = "%d parcels carry a species the IFN does not recognise: their mobilised volume stays empty."),
  dess_typage_horizon = list(fr = "Horizon (ann\u00e9es)", en = "Horizon (years)"),
  dess_typage_run = list(fr = "Typer le r\u00e9seau", en = "Type the network"),
  dess_typage_running = list(fr = "Typage du r\u00e9seau (flux mobilis\u00e9) en cours\u2026", en = "Typing the network (mobilised flux)\u2026"),
  dess_typage_hint = list(fr = "G\u00e9n\u00e9rez d'abord une desserte, puis typez son r\u00e9seau.", en = "Generate a road network first, then type it."),
  dess_typage_col_type = list(fr = "Classe", en = "Class"),
  dess_typage_col_long = list(fr = "Longueur", en = "Length"),
  desserte_typage_no_pkg = list(fr = "Les paquets 'nemeton' / 'foretaccess' ne sont pas install\u00e9s.", en = "The 'nemeton' / 'foretaccess' packages are not installed."),
  desserte_typage_no_reseau = list(fr = "Aucun r\u00e9seau \u00e0 typer : g\u00e9n\u00e9rez d'abord une desserte.", en = "No network to type: generate a road network first."),
  desserte_typage_no_parcelles = list(fr = "Chargez un projet avec des parcelles avant de typer.", en = "Load a project with parcels before typing."),
  desserte_typage_no_volume = list(fr = "Volume P1 absent des parcelles : calculez d'abord l'indicateur P1 (volume bois).", en = "P1 volume missing from parcels: compute the P1 indicator (wood volume) first."),
  desserte_typage_bad_params = list(fr = "Taux de pr\u00e9l\u00e8vement et horizon doivent \u00eatre des nombres positifs.", en = "Removal rate and horizon must be positive numbers."),
  desserte_typage_volume_failed = list(fr = "\u00c9chec du calcul du volume mobilisable (nemeton).", en = "Mobilisable-volume computation failed (nemeton)."),
  desserte_typage_failed = list(fr = "\u00c9chec du typage du r\u00e9seau de desserte.", en = "Road-network typing failed."),

  # ============================================================
  # Action Plan tab (S3 skeleton)
  # ============================================================
  action_plan_filters_title = list(fr = "Filtres", en = "Filters"),
  action_plan_horizon = list(fr = "Horizon (ann\u00e9es)", en = "Horizon (years)"),
  action_plan_type = list(fr = "Type d'action", en = "Action type"),
  action_plan_statut = list(fr = "Statut", en = "Status"),
  action_plan_famille = list(fr = "Famille d'objectifs", en = "Objective family"),
  action_plan_ug = list(fr = "UGF", en = "UGF"),
  action_plan_reset_filters = list(fr = "R\u00e9initialiser", en = "Reset"),
  action_plan_view_map_table = list(fr = "Carte + Tableau", en = "Map + Table"),
  action_plan_view_kanban = list(fr = "Kanban", en = "Kanban"),
  action_plan_kanban_empty_col = list(
    fr = "Aucune action.",
    en = "No action."
  ),
  action_plan_kanban_moved_fmt = list(
    fr = "Action d\u00e9plac\u00e9e vers : %s.",
    en = "Action moved to: %s."
  ),
  action_plan_kanban_card_hint = list(
    fr = "Double-clic pour \u00e9diter la fiche.",
    en = "Double-click to edit the card."
  ),
  action_plan_kanban_edit_title = list(
    fr = "\u00c9diter la fiche action",
    en = "Edit action card"
  ),
  action_plan_kanban_edit_save = list(
    fr = "Enregistrer",
    en = "Save"
  ),
  action_plan_kanban_edit_saved = list(
    fr = "Fiche enregistr\u00e9e.",
    en = "Card saved."
  ),
  action_plan_map_title = list(fr = "Carte des actions", en = "Action map"),
  action_plan_table_title = list(fr = "Tableau des actions", en = "Action table"),
  action_plan_color_year = list(fr = "Ann\u00e9e", en = "Year"),
  action_plan_color_type = list(fr = "Type", en = "Type"),
  action_plan_color_priority = list(fr = "Priorit\u00e9", en = "Priority"),
  action_plan_generate_all = list(fr = "G\u00e9n\u00e9rer les actions (IA)", en = "Generate actions (AI)"),
  action_plan_add = list(fr = "Ajouter une action", en = "Add action"),
  action_plan_map_layer = list(fr = "Couche affich\u00e9e", en = "Displayed layer"),
  action_plan_ug_sheets_title = list(fr = "Fiches UGF s\u00e9lectionn\u00e9es", en = "Selected unit sheets"),
  action_plan_ug_select_hint = list(
    fr = "S\u00e9lectionnez une UGF dans le tableau ou sur la carte.",
    en = "Select a unit in the table or on the map."
  ),
  action_plan_ug_no_action = list(fr = "Aucune action sur cette UGF.", en = "No action on this unit."),
  action_plan_ug_comment_label = list(fr = "Commentaire de l'UGF", en = "Unit comment"),
  action_plan_ug_comment_ph = list(
    fr = "Notes, consignes, conseil IA ins\u00e9r\u00e9\u2026",
    en = "Notes, instructions, inserted AI advice\u2026"
  ),
  action_plan_ug_insert_ai = list(
    fr = "Ins\u00e9rer le conseil IA dans les UGF s\u00e9lectionn\u00e9es",
    en = "Insert AI advice into selected units"
  ),
  action_plan_ug_no_advice = list(
    fr = "Aucun conseil IA : posez d'abord une question dans \u00ab Affiner le plan avec l'IA \u00bb.",
    en = "No AI advice yet: ask a question in \u201cRefine the plan with AI\u201d first."
  ),
  action_plan_ug_inserted_fmt = list(
    fr = "Conseil IA ins\u00e9r\u00e9 dans %d UGF.",
    en = "AI advice inserted into %d unit(s)."
  ),
  action_plan_color_year_info = list(
    fr = "Chaque UGF prend la couleur de sa prochaine \u00e9ch\u00e9ance : l'ann\u00e9e de r\u00e9alisation la plus proche parmi ses actions (clair = proche, fonc\u00e9 = lointaine). Gris : aucune action dat\u00e9e. Survolez une UGF pour toutes ses ann\u00e9es.",
    en = "Each unit takes the colour of its next deadline: the nearest year among its actions (light = near, dark = far). Grey: no dated action. Hover a unit for all its years."
  ),
  action_plan_color_type_info = list(
    fr = "Couleur du type d'action de l'UGF. Si elle en porte plusieurs, c'est le premier par ordre alphab\u00e9tique qui colore : survolez l'UGF pour la liste compl\u00e8te. Gris : aucune action.",
    en = "Colour of the unit's action type. When it has several, the first in alphabetical order is used: hover the unit for the full list. Grey: no action."
  ),
  action_plan_color_priority_info = list(
    fr = "Couleur de la priorit\u00e9 la plus haute parmi les actions de l'UGF : rouge = haute, orange = moyenne, vert = basse. Gris : aucune priorit\u00e9 renseign\u00e9e.",
    en = "Colour of the highest priority among the unit's actions: red = high, orange = medium, green = low. Grey: no priority set."
  ),
  action_plan_delete_selected = list(fr = "Supprimer la s\u00e9lection", en = "Delete selection"),
  action_plan_delete_pick = list(
    fr = "S\u00e9lectionnez au moins une action dans le tableau.",
    en = "Select at least one row in the table."
  ),
  action_plan_delete_title_fmt = list(
    fr = "Supprimer %d action(s) ?",
    en = "Delete %d action(s)?"
  ),
  action_plan_delete_body = list(
    fr = "Les actions suivantes seront retir\u00e9es du plan. Chaque suppression reste trac\u00e9e dans l'historique du plan.",
    en = "The following actions will be removed from the plan. Each deletion stays recorded in the plan history."
  ),
  action_plan_delete_more_fmt = list(
    fr = "\u2026 et %d autre(s).",
    en = "\u2026 and %d more."
  ),
  action_plan_delete_run = list(fr = "Supprimer", en = "Delete"),
  action_plan_delete_ok_fmt = list(
    fr = "%d action(s) supprim\u00e9e(s).",
    en = "%d action(s) deleted."
  ),
  action_plan_map_pending = list(
    fr = "La carte interactive sera disponible avec la story S4.",
    en = "The interactive map will be available with story S4."
  ),
  action_plan_table_pending = list(
    fr = "Le tableau interactif sera disponible avec la story S5.",
    en = "The interactive table will be available with story S5."
  ),
  action_plan_table_count_fmt = list(
    fr = "%d action(s) apr\u00e8s filtres.",
    en = "%d action(s) after filtering."
  ),
  action_plan_generate_pending = list(
    fr = "G\u00e9n\u00e9ration IA disponible avec la story S7.",
    en = "AI generation will be available with story S7."
  ),
  action_plan_add_pending = list(
    fr = "Ajout manuel disponible avec la story S5.",
    en = "Manual add will be available with story S5."
  ),
  action_plan_table_empty = list(
    fr = "Aucune action dans le plan pour le moment.",
    en = "No action in the plan yet."
  ),
  action_plan_clear_selection = list(
    fr = "Effacer la s\u00e9lection",
    en = "Clear selection"
  ),

  # ----- Action sidebar sections (right-hand toolbar) ---------------
  action_plan_actions_title = list(fr = "Tableau des actions",
                                   en = "Action board"),
  action_plan_section_selection = list(
    fr = "S\u00e9lection", en = "Selection"
  ),
  action_plan_section_ia = list(fr = "IA", en = "AI"),
  action_plan_section_manual = list(fr = "Saisie manuelle", en = "Manual entry"),
  action_plan_section_exports = list(fr = "Exports", en = "Exports"),
  action_plan_readonly_banner = list(
    fr = "Mode lecture seule (votre r\u00f4le ne permet pas l'\u00e9dition).",
    en = "Read-only mode (your role does not allow editing)."
  ),
  action_plan_readonly_locked = list(
    fr = "Action interdite : votre r\u00f4le est en lecture seule.",
    en = "Action denied: your role is read-only."
  ),

  # ----- Localised table column headers -----------------------------
  action_plan_col_id          = list(fr = "id",            en = "id"),
  action_plan_col_ug_id       = list(fr = "ug_id",         en = "ug_id"),
  action_plan_col_ug_label    = list(fr = "UGF",           en = "UGF"),
  action_plan_col_annee_offset = list(fr = "D\u00e9calage", en = "Offset"),
  action_plan_invalid_year = list(
    fr = "Ann\u00e9e invalide.",
    en = "Invalid year."
  ),
  action_plan_col_annee       = list(fr = "Ann\u00e9e",         en = "Year"),
  action_plan_col_type        = list(fr = "Type",          en = "Type"),
  action_plan_col_type_libre  = list(fr = "Type libre",    en = "Free type"),
  action_plan_col_intensite   = list(fr = "Intensit\u00e9",     en = "Intensity"),
  action_plan_col_priorite    = list(fr = "Priorit\u00e9",      en = "Priority"),
  action_plan_col_statut      = list(fr = "Statut",        en = "Status"),
  action_plan_col_objectifs   = list(fr = "Objectifs",     en = "Objectives"),
  action_plan_col_volume      = list(fr = "Volume (m\u00b3)",   en = "Volume (m\u00b3)"),
  action_plan_col_surface     = list(fr = "Surface (ha)",  en = "Area (ha)"),
  action_plan_col_tiges       = list(fr = "Tiges",         en = "Stems"),
  action_plan_col_rdi         = list(fr = "RDI",           en = "RDI"),
  action_plan_col_cout        = list(fr = "Co\u00fbt (\u20ac)",      en = "Cost (\u20ac)"),
  action_plan_col_revenu      = list(fr = "Revenu (\u20ac)",    en = "Revenue (\u20ac)"),
  action_plan_col_bilan       = list(fr = "Bilan (\u20ac)",     en = "Balance (\u20ac)"),
  action_plan_balance_empty = list(
    fr = "Aucune action chiffr\u00e9e. Le bilan appara\u00eetra d\u00e8s que vous saisirez co\u00fbt ou revenu.",
    en = "No costed action yet. Balance appears once cost or revenue is entered."
  ),
  action_plan_total_surface = list(fr = "Surface totale", en = "Total area"),
  action_plan_total_cout = list(fr = "Co\u00fbt total", en = "Total cost"),
  action_plan_total_revenu = list(fr = "Revenu total", en = "Total revenue"),
  action_plan_total_bilan = list(fr = "Bilan", en = "Balance"),
  action_plan_export_terrain = list(
    fr = "Envoyer vers Terrain",
    en = "Send to Field"
  ),
  action_plan_export_terrain_empty = list(
    fr = "Le plan est vide.",
    en = "Plan is empty."
  ),
  action_plan_export_terrain_no_obs = list(
    fr = "Aucune action de type 'observation' \u00e0 exporter.",
    en = "No 'observation' action to export."
  ),
  action_plan_export_terrain_ok_fmt = list(
    fr = "%d point(s) d'observation envoy\u00e9s vers l'onglet Terrain.",
    en = "%d observation point(s) sent to the Field tab."
  ),
  action_plan_export_terrain_failed = list(
    fr = "\u00c9chec de l'\u00e9criture des points d'observation.",
    en = "Failed to write observation points."
  ),
  action_plan_field_realised_fmt = list(
    fr = "Import terrain : %d action(s) d'observation pass\u00e9es en 'r\u00e9alis\u00e9e'.",
    en = "Field import: %d observation action(s) flipped to 'done'."
  ),
  action_plan_download_gpkg = list(
    fr = "T\u00e9l\u00e9charger le GeoPackage",
    en = "Download GeoPackage"
  ),
  action_plan_download_pdf = list(
    fr = "T\u00e9l\u00e9charger le PDF",
    en = "Download PDF"
  ),
  action_plan_persist_empty = list(fr = "Plan vide : rien \u00e0 enregistrer en base.", en = "Empty plan: nothing to save to the database."),
  action_plan_db_unavailable = list(fr = "Base de donn\u00e9es non configur\u00e9e.", en = "Database not configured."),
  action_plan_persisted_fmt = list(fr = "Plan d'actions enregistr\u00e9 en base (version %d).", en = "Action plan saved to database (version %d)."),
  action_plan_export_running_gpkg = list(
    fr = "Export GeoPackage en cours\u2026",
    en = "Exporting GeoPackage\u2026"
  ),
  action_plan_export_running_pdf = list(
    fr = "G\u00e9n\u00e9ration du rapport PDF\u2026",
    en = "Generating PDF report\u2026"
  ),
  action_plan_download_marculus = list(
    fr = "T\u00e9l\u00e9charger vers Marculus",
    en = "Download for Marculus"
  ),
  action_plan_export_running_marculus = list(
    fr = "Pr\u00e9paration des contextes de martelage\u2026",
    en = "Preparing marking contexts\u2026"
  ),
  marculus_export_ok_fmt = list(
    fr = "%d contexte(s) de martelage, %d GeoPackage(s), feuille pr\u00e9-remplie de %d essences. Ouvrir le .marsync sur le t\u00e9l\u00e9phone, puis rattacher un GeoPackage \u00e0 chaque contexte.",
    en = "%d marking context(s), %d GeoPackage(s), sheet pre-filled with %d species. Open the .marsync on the phone, then attach a GeoPackage to each context."
  ),
  marculus_export_sans_houppiers = list(
    fr = "Sans couche houppiers : le t\u00e9l\u00e9phone ne pr\u00e9-remplira pas les hauteurs (%s).",
    en = "No crown layer: the phone will not pre-fill heights (%s)."
  ),
  marculus_export_sans_desserte = list(
    fr = "Sans couche desserte : lancez l'onglet Desserte pour la produire.",
    en = "No road layer: run the Roads tab to produce it."
  ),
  # Numeros de tarif Schaeffer proposes (spec 062 du coeur).
  marculus_export_tarifs_fmt = list(
    fr = "Num\u00e9ros de tarif propos\u00e9s au niveau for\u00eat pour %d essences sur %d ; les autres niveaux sont calcul\u00e9s sur le t\u00e9l\u00e9phone.",
    en = "Tariff numbers proposed at forest level for %d species out of %d; the other levels are computed on the phone."
  ),
  marculus_export_tarifs_aucun = list(
    fr = "Aucun num\u00e9ro de tarif propos\u00e9 au niveau for\u00eat (%d essences examin\u00e9es) ; Marculus calcule les tarifs sur le t\u00e9l\u00e9phone.",
    en = "No forest-level tariff number proposed (%d species checked); the phone computes the tariffs."
  ),
  marculus_export_tarifs_echec = list(
    fr = "Sans num\u00e9ros de tarif propos\u00e9s : le calcul IFN a \u00e9chou\u00e9 (%s). Marculus garde sa table embarqu\u00e9e ; relancez la pr\u00e9paration pour r\u00e9essayer.",
    en = "No proposed tariff numbers: the IFN computation failed (%s). Marculus keeps its embedded table; run the preparation again to retry."
  ),
  marculus_export_tarifs_absents = list(
    fr = "Sans num\u00e9ros de tarif propos\u00e9s : pas encore calcul\u00e9s pour ce p\u00e9rim\u00e8tre et ces essences.",
    en = "No proposed tariff numbers: not computed yet for this extent and these species."
  ),
  marculus_tarifs_running = list(
    fr = "Calcul des num\u00e9ros de tarif Schaeffer sur les placettes IFN de la for\u00eat\u2026",
    en = "Computing Schaeffer tariff numbers on the forest's IFN plots\u2026"
  ),
  marculus_export_date_annee = list(
    fr = "%d contexte(s) non encore martel\u00e9(s) portent le 1er janvier de leur ann\u00e9e cible : c'est une ann\u00e9e de programme, pas une date de chantier, \u00e0 corriger dans Marculus au martelage.",
    en = "%d context(s) not yet marked carry 1 January of their target year: a programme year, not a site date, to be corrected in Marculus when marking."
  ),
  houppier_non_calcule = list(
    fr = "pas encore calcul\u00e9s : relancez le calcul des indicateurs",
    en = "not computed yet: rerun the indicator computation"
  ),
  houppier_coeur_ancien = list(
    fr = "version de nemeton sans segmentation des houppiers",
    en = "nemeton version without crown segmentation"
  ),
  houppier_projet_absent = list(
    fr = "dossier du projet introuvable au calcul",
    en = "project folder not found at computation time"
  ),
  houppier_sans_chm = list(
    fr = "aucun mod\u00e8le de hauteur exploitable",
    en = "no usable canopy height model"
  ),
  houppier_chm_predit = list(
    fr = "la carte de hauteur pr\u00e9dite ne permet pas de d\u00e9couper les houppiers : il faut le LiDAR HD",
    en = "a predicted height map cannot delineate tree crowns: LiDAR HD is required"),
  houppier_erreur_chm = list(
    fr = "la recherche du mod\u00e8le de hauteur a \u00e9chou\u00e9 au dernier calcul",
    en = "the canopy height model lookup failed at the last computation"
  ),
  houppier_vide = list(
    fr = "la segmentation n'a trouv\u00e9 aucun houppier",
    en = "the segmentation found no crown"
  ),
  houppier_chm_suspect = list(
    fr = "mod\u00e8le de hauteur suspect, sans arbre",
    en = "suspect canopy height model, no tree"
  ),
  houppier_echec_segmentation = list(
    fr = "la segmentation a \u00e9chou\u00e9 au dernier calcul",
    en = "the segmentation failed at the last computation"
  ),
  houppier_echec_ecriture = list(
    fr = "le cache n'a pas pu \u00eatre \u00e9crit au dernier calcul",
    en = "the cache could not be written at the last computation"
  ),
  action_plan_import_marculus = list(
    fr = "Importer de Marculus",
    en = "Import from Marculus"
  ),
  # Tournee de travaux (Surculus / sommieR)
  action_plan_dl_programme = list(
    fr = "Programme de travaux (sommieR)",
    en = "Works programme (sommieR)"
  ),
  action_plan_import_realise = list(
    fr = "Relire le r\u00e9alis\u00e9 (sommieR)",
    en = "Read back completed works (sommieR)"
  ),
  tournee_export_en_cours = list(
    fr = "Export du programme de travaux\u2026",
    en = "Exporting the works programme\u2026"
  ),
  tournee_export_vide = list(
    fr = "Aucune action de travaux valid\u00e9e ou planifi\u00e9e \u00e0 exporter (les coupes et les observations vont \u00e0 Marculus).",
    en = "No validated or planned works action to export (cuts and observations go to Marculus)."
  ),
  tournee_import_titre = list(
    fr = "Relire le r\u00e9alis\u00e9 de sommieR",
    en = "Read back completed works from sommieR"
  ),
  tournee_import_aide = list(
    fr = "CSV \u00e9crit par sommieR (sommier_actions_realisees()). Seul ce fichier fait passer une action en \u00ab R\u00e9alis\u00e9e \u00bb : sommieR a valid\u00e9 l'import, les saisies du t\u00e9l\u00e9phone ne suffisent pas. Chaque passage est propos\u00e9, puis confirm\u00e9.",
    en = "CSV written by sommieR (sommier_actions_realisees()). Only this file marks an action as \"Done\": sommieR validated the import, phone entries are not enough. Each change is proposed, then confirmed."
  ),
  tournee_import_fichier = list(
    fr = "Actions r\u00e9alis\u00e9es (CSV)",
    en = "Completed actions (CSV)"
  ),
  tournee_import_lire = list(fr = "Lire", en = "Read"),
  tournee_csv_invalide = list(
    fr = "Fichier illisible : ce n'est pas un CSV d'actions r\u00e9alis\u00e9es de sommieR (colonnes action_id, travaux_id, code_travaux, date_reception, quantite, unite).",
    en = "Unreadable file: not a sommieR completed-actions CSV (columns action_id, travaux_id, code_travaux, date_reception, quantite, unite)."
  ),
  tournee_propose_titre_fmt = list(
    fr = "%d action(s) \u00e0 passer en \u00ab R\u00e9alis\u00e9e \u00bb",
    en = "%d action(s) to mark as \"Done\""
  ),
  tournee_propose_aucune = list(
    fr = "Aucune action du fichier ne peut passer en \u00ab R\u00e9alis\u00e9e \u00bb.",
    en = "No action in the file can be marked as \"Done\"."
  ),
  tournee_ignore_inconnue_fmt = list(
    fr = "%d action(s) inconnue(s) dans ce projet : ignor\u00e9e(s).",
    en = "%d action(s) unknown in this project: ignored."
  ),
  tournee_ignore_deja_fmt = list(
    fr = "%d action(s) d\u00e9j\u00e0 r\u00e9alis\u00e9e(s).",
    en = "%d action(s) already done."
  ),
  tournee_ignore_invalide_fmt = list(
    fr = "%d action(s) propos\u00e9e(s) ou abandonn\u00e9e(s) : leur statut interdit le passage en \u00ab R\u00e9alis\u00e9e \u00bb.",
    en = "%d proposed or abandoned action(s): their status forbids marking them as \"Done\"."
  ),
  tournee_travaux_fmt = list(fr = "%d travaux", en = "%d works"),
  tournee_appliquer = list(
    fr = "Passer en \u00ab R\u00e9alis\u00e9e \u00bb",
    en = "Mark as \"Done\""
  ),
  tournee_appliquer_ok_fmt = list(
    fr = "%d action(s) pass\u00e9e(s) en \u00ab R\u00e9alis\u00e9e \u00bb.",
    en = "%d action(s) marked as \"Done\"."
  ),
  marculus_import_title = list(
    fr = "Importer le martelage Marculus",
    en = "Import Marculus marking"
  ),
  marculus_import_help = list(
    fr = "Fichiers .marsync partag\u00e9s depuis le t\u00e9l\u00e9phone, sauvegarde compl\u00e8te (JSON) ou CSV de contexte au format 2 ou sup\u00e9rieur (FormatCsv;2 \u00e0 9). Plusieurs fichiers possibles ; un nouvel import n'ajoute que les tiges nouvelles. Le terrain fait foi : statut et date de martelage remplacent ceux du plan.",
    en = ".marsync files shared from the phone, a full backup (JSON) or context CSV files in format 2 or later (FormatCsv;2 to 9). Several files allowed; a new import only adds new stems. The field wins: status and marking date replace those of the plan."
  ),
  marculus_import_fichiers = list(fr = "Fichiers Marculus", en = "Marculus files"),
  marculus_import_run = list(fr = "Importer", en = "Import"),
  marculus_import_ok_fmt = list(
    fr = "Import Marculus : %d action(s) mise(s) \u00e0 jour, %d tige(s) nouvelle(s) (%d au total).",
    en = "Marculus import: %d action(s) updated, %d new stem(s) (%d in total)."
  ),
  marculus_import_orphelins_fmt = list(
    fr = "%d contexte(s) sans action correspondante dans ce projet : ignor\u00e9(s).",
    en = "%d context(s) with no matching action in this project: ignored."
  ),
  marculus_import_erreur = list(
    fr = "Fichier illisible : ce n'est pas un export Marculus (.marsync, sauvegarde JSON ou CSV de contexte au format 2 ou sup\u00e9rieur).",
    en = "Unreadable file: not a Marculus export (.marsync, JSON backup or context CSV in format 2 or later)."
  ),
  marculus_import_csv_ancien = list(
    fr = "CSV de l'ancien format (sans identifiants), non importable : r\u00e9exportez-le depuis une version de Marculus qui \u00e9crit FormatCsv;2, ou partagez le .marsync :",
    en = "Old-format CSV (no identifiers), not importable: re-export it from a Marculus version that writes FormatCsv;2, or share the .marsync:"
  ),
  marculus_import_vide_fichier = list(
    fr = "Fichier vide (0 octet), rien \u00e0 importer : v\u00e9rifiez qu'il a bien \u00e9t\u00e9 copi\u00e9 depuis le t\u00e9l\u00e9phone (synchronisation termin\u00e9e) :",
    en = "Empty file (0 bytes), nothing to import: check it was fully copied from the phone (sync finished):"
  ),
  marculus_import_vide = list(
    fr = "Aucun contexte de ce projet dans les fichiers import\u00e9s.",
    en = "No context of this project in the imported files."
  ),
  marculus_import_bilan_lots = list(
    fr = "Bilan par lot d'affouage (rapport) : importez le .marsync ou le CSV de contexte. Fichier ignor\u00e9 :",
    en = "Affouage lot summary (report): import the .marsync or the context CSV. File ignored:"
  ),
  marculus_import_net = list(
    fr = "CSV \u00ab tiges \u00e0 comptabiliser \u00bb (Journal;NET) : c'est un \u00e9tat de comptage, sans les annulations, pas un journal de synchronisation. Il ne remplace jamais une tige d\u00e9j\u00e0 import\u00e9e d'un journal complet ou d'un .marsync. Fichier(s) :",
    en = "\u201cStems to count\u201d CSV (Journal;NET): a count snapshot without cancellations, not a synchronisation log. It never replaces a stem already imported from a full log or a .marsync. File(s):"
  ),
  marculus_lots_titre_fmt = list(
    fr = "Affouage : lots de %s maximum",
    en = "Affouage: lots of at most %s"
  ),
  marculus_col_lot = list(fr = "Lot", en = "Lot"),
  # Format 5 (Marculus v0.59.0) : volume compte au lot, tige et houppier.
  marculus_col_volume_tige = list(fr = "Tige (m\u00b3)", en = "Bole (m\u00b3)"),
  marculus_col_volume_houppier = list(fr = "Houppier (m\u00b3)", en = "Crown (m\u00b3)"),
  marculus_col_volume_lot = list(fr = "Au lot (m\u00b3)", en = "In the lot (m\u00b3)"),
  marculus_part_houppier_fmt = list(
    fr = "Part de houppier (terrain) : %s",
    en = "Crown share (field): %s"
  ),
  # Formats 6 a 8 : parties comptees au lot, controle croise SER / millesime.
  marculus_parts_lot_fmt = list(
    fr = "Parties compt\u00e9es au lot : %s",
    en = "Parts counted in the lot: %s"
  ),
  marculus_part_tige_houppier = list(fr = "tige + houppier", en = "bole + crown"),
  marculus_part_tige = list(fr = "tige", en = "bole"),
  marculus_part_houppier = list(fr = "houppier", en = "crown"),
  marculus_part_aucune = list(fr = "aucune partie", en = "no part"),
  marculus_parts_autres = list(
    fr = "autres essences : tige + houppier",
    en = "other species: bole + crown"
  ),
  marculus_lot_ancienne_regle = list(
    fr = "Volume au lot (fichier avant le format 8) : houppier seul s'il existe, sinon la tige.",
    en = "Lot volume (file before format 8): crown alone when there is one, otherwise the bole."
  ),
  marculus_lot_formats_mixtes = list(
    fr = "Volumes au lot de formats diff\u00e9rents : r\u00e9exportez tout le contexte depuis Marculus.",
    en = "Lot volumes from different formats: re-export the whole context from Marculus."
  ),
  marculus_ctrl_ser_fmt = list(
    fr = "SER relue du t\u00e9l\u00e9phone : %s, \u00e9mise par l'application : %s.",
    en = "SER read back from the phone: %s, emitted by the app: %s."
  ),
  marculus_ctrl_millesime_fmt = list(
    fr = "Mill\u00e9sime des tarifs relu du t\u00e9l\u00e9phone : %s, \u00e9mis par l'application : %s.",
    en = "Tariff vintage read back from the phone: %s, emitted by the app: %s."
  ),
  marculus_col_etat = list(fr = "\u00c9tat", en = "State"),
  marculus_lot_complet = list(fr = "complet", en = "complete"),
  marculus_lot_incomplet = list(fr = "incomplet", en = "incomplete"),
  marculus_lot_sans_lot = list(fr = "sans lot", en = "no lot"),
  # Inventaire video Groma (Terrain > Inventaire video, brief 2026-10-12).
  video_bloc_preparer = list(fr = "Pr\u00e9parer", en = "Prepare"),
  video_bloc_suivre = list(fr = "Suivre", en = "Track"),
  video_bloc_integrer = list(fr = "Int\u00e9grer", en = "Integrate"),
  video_placettes = list(fr = "Placettes du plan", en = "Sampling plots"),
  video_rayon = list(fr = "Rayon de placette (m)", en = "Plot radius (m)"),
  video_seuil_diam = list(
    fr = "Diam\u00e8tre minimal (cm)",
    en = "Minimum diameter (cm)"
  ),
  video_unite_azimut = list(fr = "Unit\u00e9 d'azimut", en = "Azimuth unit"),
  video_degres = list(fr = "Degr\u00e9s", en = "Degrees"),
  video_grades = list(fr = "Grades", en = "Gradians"),
  video_declinaison = list(
    fr = "D\u00e9clinaison magn\u00e9tique (\u00b0, est positive)",
    en = "Magnetic declination (\u00b0, east positive)"
  ),
  video_declinaison_aide = list(
    fr = "Facultatif. Laisser vide : Groma la calcule \u00e0 chaque placette avec le mod\u00e8le WMM2025. Une valeur saisie reste prioritaire.",
    en = "Optional. Leave empty: Groma computes it at each plot with the WMM2025 model. A value typed in takes precedence."
  ),
  video_carte_titre = list(fr = "Carte des placettes", en = "Plot map"),
  video_carte_aide = list(
    fr = "Point vert plein : placette s\u00e9lectionn\u00e9e. Point gris creux : d\u00e9s\u00e9lectionn\u00e9e. Un clic sur un point bascule sa s\u00e9lection.",
    en = "Solid green dot: selected plot. Hollow grey dot: deselected plot. Click a dot to toggle its selection."
  ),
  video_params_section = list(
    fr = "Inventaire vid\u00e9o : param\u00e8tres de g\u00e9n\u00e9ration",
    en = "Video inventory: generation settings"
  ),
  video_params_hint = list(
    fr = "R\u00e9gl\u00e9s une fois par massif ; la vue Inventaire vid\u00e9o les rappelle.",
    en = "Set once per massif; the Video inventory view shows them as a reminder."
  ),
  video_params_remplaces = list(
    fr = "Valeur hors bornes remplac\u00e9e par le d\u00e9faut : %s.",
    en = "Out-of-range value replaced by the default: %s."
  ),
  video_params_save = list(fr = "Enregistrer", en = "Save"),
  video_params_saved = list(
    fr = "Param\u00e8tres de l'inventaire vid\u00e9o enregistr\u00e9s.",
    en = "Video inventory settings saved."
  ),
  video_params_rappel = list(
    fr = "Rayon %s m, diam\u00e8tre minimal %s cm, azimuts en %s, d\u00e9clinaison : %s.",
    en = "Radius %s m, minimum diameter %s cm, azimuths in %s, declination: %s."
  ),
  video_decl_auto = list(fr = "WMM2025 par placette", en = "WMM2025 per plot"),
  video_params_modifier = list(
    fr = "\u00c0 modifier dans Param\u00e8tres \u203a Sources & param\u00e8tres.",
    en = "Change them in Settings \u203a Sources & parameters."
  ),
  video_cvat_joint = list(
    fr = "Relief CVAT : joint au projet",
    en = "CVAT relief: included in the project"
  ),
  video_cvat_encours = list(
    fr = "Relief CVAT : calcul en cours \u2014 un projet g\u00e9n\u00e9r\u00e9 maintenant part sans relief.",
    en = "CVAT relief: computing \u2014 a project generated now goes without relief."
  ),
  video_cvat_absent = list(
    fr = "Relief CVAT : absent \u2014 %s",
    en = "CVAT relief: missing \u2014 %s"
  ),
  video_cvat_attente = list(
    fr = "le calcul part \u00e0 l'ouverture de cette vue, ou se lance dans Accessibilit\u00e9.",
    en = "the computation starts when this view opens, or can be run in Accessibility."
  ),
  video_cvat_sans_mnt = list(
    fr = "pas de MNT dans le projet ; le calculer dans Accessibilit\u00e9 apr\u00e8s avoir acquis le LiDAR.",
    en = "no DTM in the project; compute it in Accessibility once the LiDAR is acquired."
  ),
  video_cvat_mnt_wms = list(
    fr = "le MNT du projet vient du WMS, pas du LiDAR HD (le relief y serait faussement ray\u00e9).",
    en = "the project DTM comes from the WMS, not from LiDAR HD (the relief would show false stripes)."
  ),
  video_cvat_sans_outil = list(
    fr = "le moteur de relief (vat_combined) manque dans le paquet foretaccess install\u00e9.",
    en = "the relief engine (vat_combined) is missing from the installed foretaccess package."
  ),
  video_cvat_echec = list(
    fr = "le dernier calcul a \u00e9chou\u00e9 ; le relancer dans Accessibilit\u00e9.",
    en = "the last computation failed; run it again in Accessibility."
  ),
  video_cvat_codage = list(
    fr = "codage du fichier non reconnu",
    en = "file encoding not recognised"
  ),
  video_cvat_codage_avert = list(
    fr = "Le relief CVAT du projet n'a pas un codage reconnu : le projet QField est g\u00e9n\u00e9r\u00e9 sans relief.",
    en = "The project's CVAT relief has an unrecognised encoding: the QField project was generated without relief."
  ),
  video_cvat_toast = list(
    fr = "Relief CVAT : calcul en cours (quelques minutes).",
    en = "CVAT relief: computing (a few minutes)."
  ),
  video_cvat_pret = list(fr = "Relief CVAT pr\u00eat.", en = "CVAT relief ready."),
  video_infos_validation = list(fr = "Informations", en = "Information"),
  # Envoi du projet au telephone via le serveur Groma (brief 2026-10-17).
  video_envoyer_telephone = list(fr = "Envoyer au t\u00e9l\u00e9phone", en = "Send to phone"),
  video_envoi_en_cours = list(fr = "Envoi en cours\u2026", en = "Sending\u2026"),
  video_envoi_ok = list(
    fr = "Projet envoy\u00e9 au serveur Groma (version %s). Sur le t\u00e9l\u00e9phone : Groma \u2192 \u22ee \u2192 Projets du serveur\u2026",
    en = "Project sent to the Groma server (version %s). On the phone: Groma \u2192 \u22ee \u2192 Server projects\u2026"
  ),
  video_envoi_sans_serveur = list(
    fr = "Renseigner l'adresse et le jeton du serveur Groma",
    en = "Set the Groma server address and token"
  ),
  video_envoi_coeur_absent = list(
    fr = "La version install\u00e9e de nemeton ne sait pas encore envoyer le projet au serveur Groma (groma_envoyer_projet).",
    en = "The installed nemeton cannot send the project to the Groma server yet (groma_envoyer_projet)."
  ),
  video_envoi_jeton_refuse = list(
    fr = "Le serveur Groma a refus\u00e9 le jeton (HTTP %s). V\u00e9rifier GROMA_JETON.",
    en = "The Groma server refused the token (HTTP %s). Check GROMA_JETON."
  ),
  video_envoi_trop_gros = list(
    fr = "Projet trop volumineux pour le serveur Groma (HTTP 413).",
    en = "Project too large for the Groma server (HTTP 413)."
  ),
  video_envoi_altere = list(
    fr = "Un fichier a \u00e9t\u00e9 alt\u00e9r\u00e9 pendant l'envoi : l'empreinte du serveur diff\u00e8re (HTTP 422). Relancer l'envoi.",
    en = "A file was altered during the upload: the server's checksum differs (HTTP 422). Send again."
  ),
  video_envoi_injoignable = list(
    fr = "Serveur Groma injoignable (%s).",
    en = "Groma server unreachable (%s)."
  ),
  video_avec_lidar = list(
    fr = "Inclure MNT, MNH et houppiers",
    en = "Include DTM, CHM and crowns"
  ),
  video_lidar_absent = list(
    fr = "Aucun MNH dans le projet : hauteurs non pr\u00e9-remplies",
    en = "No CHM in the project: heights not pre-filled"
  ),
  video_generer = list(
    fr = "G\u00e9n\u00e9rer le projet QField",
    en = "Build the QField project"
  ),
  video_en_cours = list(
    fr = "G\u00e9n\u00e9ration du projet QField de l'inventaire vid\u00e9o\u2026",
    en = "Building the video inventory QField project\u2026"
  ),
  video_pg_ligne = list(
    fr = "%s \u2014 %s \u00e9coul\u00e9es",
    en = "%s \u2014 %s elapsed"
  ),
  video_pg_attente = list(
    fr = "En attente d'un processus libre",
    en = "Waiting for a free process"
  ),
  video_pg_sources = list(
    fr = "Lecture des sources du projet",
    en = "Reading the project sources"
  ),
  video_pg_placettes = list(
    fr = "Rasters et topographie des placettes",
    en = "Plot rasters and topography"
  ),
  video_pg_dalles_mnt = list(
    fr = "Dalles du MNT",
    en = "DTM tiles"
  ),
  video_pg_houppiers = list(
    fr = "Segmentation des houppiers",
    en = "Crown segmentation"
  ),
  video_pg_cvat = list(
    fr = "Relief CVAT",
    en = "CVAT relief"
  ),
  video_pg_geopackage = list(
    fr = "\u00c9criture du GeoPackage",
    en = "Writing the GeoPackage"
  ),
  video_pg_qgz = list(
    fr = "Assemblage du projet QField",
    en = "Assembling the QField project"
  ),
  video_telecharger = list(
    fr = "T\u00e9l\u00e9charger le projet QField (.qgz + plugin Groma, zip)",
    en = "Download the QField project (.qgz + Groma plugin, zip)"
  ),
  video_sans_plan = list(
    fr = "Aucun plan d'\u00e9chantillonnage dans le projet : tirez d'abord les placettes (Terrain > Export).",
    en = "No sampling plan in the project: draw the plots first (Field > Export)."
  ),
  video_coeur_absent = list(
    fr = "La version install\u00e9e de nemeton ne fournit pas encore l'inventaire vid\u00e9o.",
    en = "The installed nemeton version does not provide the video inventory yet."
  ),
  video_serveur = list(fr = "Serveur Groma", en = "Groma server"),
  video_serveur_absent = list(
    fr = "Serveur Groma non configur\u00e9 : renseignez GROMA_URL et GROMA_JETON dans .Renviron.",
    en = "Groma server not configured: set GROMA_URL and GROMA_JETON in .Renviron."
  ),
  video_erreur_serveur = list(
    fr = "Serveur Groma injoignable : %s",
    en = "Groma server unreachable: %s"
  ),
  video_actualiser = list(fr = "Actualiser", en = "Refresh"),
  video_col_placette = list(fr = "Placette", en = "Plot"),
  video_col_etat = list(fr = "\u00c9tat", en = "State"),
  video_col_date = list(fr = "Date", en = "Date"),
  video_col_verdict = list(fr = "Verdict", en = "Verdict"),
  video_col_arbres = list(fr = "Arbres", en = "Trees"),
  video_col_alertes = list(fr = "Alertes", en = "Alerts"),
  video_etat_a_faire = list(fr = "\u00c0 faire", en = "To do"),
  video_etat_provisoire = list(fr = "Provisoire", en = "Provisional"),
  video_etat_envoye = list(fr = "Envoy\u00e9e", en = "Uploaded"),
  video_etat_definitif = list(fr = "D\u00e9finitive", en = "Final"),
  video_verdict_conforme = list(fr = "Conforme", en = "Compliant"),
  video_verdict_a_verifier = list(fr = "\u00c0 v\u00e9rifier", en = "To check"),
  video_rapport = list(fr = "Rapport de qualit\u00e9", en = "Quality report"),
  video_rapport_absent = list(
    fr = "Aucun rapport d\u00e9finitif pour cette placette.",
    en = "No final report for this plot."
  ),
  video_gpkg_terrain = list(
    fr = "GeoPackage revenu du terrain (facultatif si la saisie est dans Groma)",
    en = "GeoPackage back from the field (optional if the entry is in Groma)"
  ),
  video_etat_sans_paquet = list(
    fr = "Saisie re\u00e7ue, sans vid\u00e9o",
    en = "Field entry received, no video"
  ),
  video_col_terrain = list(fr = "Terrain", en = "Field data"),
  video_terrain_recu = list(
    fr = "Terrain re\u00e7u le %s",
    en = "Field data received on %s"
  ),
  video_saisie_groma = list(
    fr = "Saisie de Groma (terrain.zip)",
    en = "Groma field entry (terrain.zip)"
  ),
  video_alertes_import = list(fr = "Alertes d'import", en = "Import alerts"),
  video_col_motif = list(fr = "Motif", en = "Reason"),
  video_col_detail = list(fr = "D\u00e9tail", en = "Detail"),
  video_motif_autre = list(fr = "Autre alerte : %s", en = "Other alert: %s"),
  video_motif_serveur_pref = list(
    fr = "Copie de QField remplac\u00e9e par la saisie de Groma",
    en = "QField copy replaced by the Groma entry"
  ),
  video_motif_saisie_ignoree = list(
    fr = "Valeur saisie seulement dans QField, ignor\u00e9e",
    en = "Value entered only in QField, ignored"
  ),
  video_motif_centre_tel = list(
    fr = "Centre mesur\u00e9 au GNSS du t\u00e9l\u00e9phone : la placette peut \u00eatre d\u00e9cal\u00e9e de quelques m\u00e8tres",
    en = "Centre measured with the phone GNSS: the plot may be shifted by a few metres"
  ),
  video_motif_cal_non_close = list(
    fr = "Placette de calibration non cl\u00f4tur\u00e9e dans Groma : exclue de la calibration",
    en = "Calibration plot not closed in Groma: excluded from the calibration"
  ),
  video_motif_cal_coupe_rec = list(
    fr = "Placette de calibration avec coupe r\u00e9cente : exclue de la calibration",
    en = "Calibration plot with a recent cut: excluded from the calibration"
  ),
  video_cal_case = list(
    fr = "Campagne de calibration du LiDAR",
    en = "LiDAR calibration campaign"
  ),
  video_cal_type = list(
    fr = "Types de peuplement (GeoTIFF)",
    en = "Stand types (GeoTIFF)"
  ),
  video_cal_hauteur = list(
    fr = "Hauteur, en m (GeoTIFF)",
    en = "Height, in m (GeoTIFF)"
  ),
  video_cal_hauteur_projet = list(
    fr = "Sans fichier, le mod\u00e8le de hauteur du projet est utilis\u00e9.",
    en = "Without a file, the project's height model is used."
  ),
  video_cal_h_pot = list(
    fr = "Hauteur potentielle, en m (GeoTIFF, facultatif)",
    en = "Potential height, in m (GeoTIFF, optional)"
  ),
  video_cal_n_strate = list(
    fr = "Placettes par strate",
    en = "Plots per stratum"
  ),
  video_cal_bornes = list(
    fr = "Bornes des classes de hauteur, en m (a;b;c)",
    en = "Height class bounds, in m (a;b;c)"
  ),
  video_cal_provisoire = list(
    fr = "Valeurs provisoires : \u00e0 r\u00e9gler selon votre campagne.",
    en = "Provisional values: adjust them to your campaign."
  ),
  video_cal_generer = list(
    fr = "Tirer le plan de calibration et cr\u00e9er le projet QField",
    en = "Draw the calibration plan and build the QField project"
  ),
  video_cal_en_cours = list(
    fr = "Tirage du plan de calibration en cours\u2026",
    en = "Drawing the calibration plan\u2026"
  ),
  video_cal_defauts_rappel = list(
    fr = "R\u00e9glages provisoires utilis\u00e9s : %s. \u00c0 confirmer.",
    en = "Provisional settings used: %s. To be confirmed."
  ),
  video_cal_coeur_absent = list(
    fr = "La version install\u00e9e de nemeton ne fournit pas encore le plan de calibration du LiDAR.",
    en = "The installed nemeton version does not provide the LiDAR calibration plan yet."
  ),
  video_cal_sans_zone = list(
    fr = "Le projet n'a pas de parcelles : la zone d'\u00e9tude est inconnue.",
    en = "The project has no parcels: the study area is unknown."
  ),
  video_cal_sans_raster = list(
    fr = "Il manque le raster des types de peuplement ou celui de la hauteur.",
    en = "The stand type raster or the height raster is missing."
  ),
  video_cal_bornes_inv = list(
    fr = "Bornes de hauteur illisibles : des nombres croissants s\u00e9par\u00e9s par des points-virgules (ex. 15;25).",
    en = "Unreadable height bounds: increasing numbers separated by semicolons (e.g. 15;25)."
  ),
  video_cal_n_inv = list(
    fr = "Le nombre de placettes par strate doit \u00eatre un entier positif.",
    en = "The number of plots per stratum must be a positive integer."
  ),
  video_recuperer_resultats = list(
    fr = "R\u00e9cup\u00e9rer les r\u00e9sultats d\u00e9finitifs",
    en = "Fetch the final results"
  ),
  video_aucun_definitif = list(
    fr = "Aucune placette d\u00e9finitive ni saisie re\u00e7ue sur le serveur.",
    en = "No final plot nor field entry on the server."
  ),
  video_renvoyer = list(
    fr = "Renvoyer sur le terrain",
    en = "Send back to the field"
  ),
  video_renvoi_aide = list(
    fr = "Cr\u00e9e un nouveau projet QField avec les placettes dont des arbres restent \u00e0 compl\u00e9ter ou \u00e0 v\u00e9rifier.",
    en = "Builds a new QField project with the plots that still hold trees to complete or to check."
  ),
  video_renvoi_pret = list(
    fr = "Projet de retour terrain pr\u00eat : %d arbre(s) sur %d placette(s).",
    en = "Field return project ready: %d tree(s) on %d plot(s)."
  ),
  video_renvoi_telecharger = list(
    fr = "T\u00e9l\u00e9charger le projet de retour (.qgz + plugin Groma, zip)",
    en = "Download the return project (.qgz + Groma plugin, zip)"
  ),
  video_resultats_serveur = list(
    fr = "R\u00e9sultats du serveur (.gpkg)",
    en = "Server results (.gpkg)"
  ),
  video_integrer = list(fr = "Int\u00e9grer", en = "Integrate"),
  video_a_completer = list(
    fr = "Arbres \u00e0 compl\u00e9ter",
    en = "Trees to complete"
  ),
  video_a_verifier = list(
    fr = "Arbres \u00e0 v\u00e9rifier",
    en = "Trees to check"
  ),
  video_numeros_modifies = list(
    fr = "Num\u00e9ros modifi\u00e9s",
    en = "Changed numbers"
  ),
  video_fusion_classique = list(
    fr = "Inventaire classique conserv\u00e9 pour %d placette(s)",
    en = "Classic inventory kept for %d plot(s)"
  ),
  video_part_ruban = list(
    fr = "%d arbres sur %d mesur\u00e9s au ruban",
    en = "%d trees out of %d measured with a tape"
  ),
  video_integration_ok = list(
    fr = "Inventaire vid\u00e9o int\u00e9gr\u00e9",
    en = "Video inventory integrated"
  ),
  # Nuage de points drone (spec 059, Terrain > Import).
  nuage_onglet = list(fr = "Nuage de points drone", en = "Drone point cloud"),
  nuage_intro = list(
    fr = "D\u00e9posez le nuage d'un vol de drone (.las, .laz, .copc.laz). Il est rang\u00e9 dans le projet puis trait\u00e9 : classification du sol et du bruit, MNT, MNS et MNH. Les produits du drone passent avant ceux du LiDAR HD pour les indicateurs, et le projet passe en NDP 2.",
    en = "Drop the point cloud of a drone flight (.las, .laz, .copc.laz). It is stored in the project, then processed: ground and noise classification, DTM, DSM and CHM. Drone products take precedence over LiDAR HD for the indicators, and the project moves to NDP 2."
  ),
  nuage_fichiers = list(fr = "Fichiers du nuage", en = "Point cloud files"),
  nuage_type = list(fr = "Type d'acquisition", en = "Acquisition type"),
  nuage_type_lidar = list(fr = "LiDAR drone", en = "Drone LiDAR"),
  nuage_type_photo = list(fr = "Photogramm\u00e9trie drone", en = "Drone photogrammetry"),
  nuage_photo_aide = list(
    fr = "La photogramm\u00e9trie ne voit pas le sol sous le couvert : son MNT vient du LiDAR HD du projet (ou de la BD ALTI), et son d\u00e9calage vertical est mesur\u00e9 sur le sol nu. Calculez d'abord le projet.",
    en = "Photogrammetry does not see the ground under the canopy: its DTM comes from the project's LiDAR HD (or BD ALTI), and its vertical shift is measured on bare ground. Compute the project first."
  ),
  nuage_traiter = list(fr = "Traiter le nuage", en = "Process the cloud"),
  nuage_en_cours = list(
    fr = "Traitement du nuage en cours (environ 2 min par km\u00b2)\u2026",
    en = "Processing the point cloud (about 2 min per km\u00b2)\u2026"
  ),
  nuage_ok = list(fr = "Nuage trait\u00e9 : MNT, MNS et MNH pr\u00eats.", en = "Cloud processed: DTM, DSM and CHM ready."),
  nuage_sans_projet = list(fr = "Ouvrez d'abord un projet.", en = "Open a project first."),
  nuage_sans_nuage = list(fr = "Aucun nuage de points dans le projet : d\u00e9posez des fichiers .las ou .laz.", en = "No point cloud in the project: drop .las or .laz files."),
  nuage_sans_mnt = list(
    fr = "Photogramm\u00e9trie impossible : le projet n'a aucun MNT (LiDAR HD ou BD ALTI). Calculez d'abord le projet.",
    en = "Photogrammetry not possible: the project has no DTM (LiDAR HD or BD ALTI). Compute the project first."
  ),
  nuage_refuses = list(fr = "Fichiers ignor\u00e9s (ni .las ni .laz) :", en = "Files ignored (neither .las nor .laz):"),
  nuage_aucun = list(fr = "Aucun nuage trait\u00e9 pour ce projet.", en = "No point cloud processed for this project."),
  nuage_ndp2 = list(
    fr = "Produits drone disponibles : ils sont utilis\u00e9s en priorit\u00e9 au prochain calcul, et le projet passe en NDP 2. Un vol qui ne couvre qu'une partie du projet n'est utilis\u00e9 que l\u00e0 o\u00f9 il couvre.",
    en = "Drone products available: they are used first at the next computation, and the project moves to NDP 2. A flight covering only part of the project is used only where it covers."
  ),
  nuage_points = list(fr = "Points", en = "Points"),
  nuage_densite = list(fr = "Densit\u00e9 (points/m\u00b2)", en = "Density (points/m\u00b2)"),
  nuage_part_sol = list(fr = "Part de sol", en = "Ground share"),
  nuage_part_bruit = list(fr = "Part de bruit", en = "Noise share"),
  nuage_mnh_negatif = list(fr = "MNH sous \u22120,5 m (\u00e9cr\u00eat\u00e9)", en = "CHM below \u22120.5 m (clamped)"),
  nuage_decalage = list(fr = "D\u00e9calage vertical retir\u00e9 (m)", en = "Vertical shift removed (m)"),
  nuage_decalage_iqr = list(fr = "\u00c9cart interquartile du sol nu (m)", en = "Bare-ground interquartile range (m)"),
  nuage_sol_nu = list(fr = "Pixels de sol nu", en = "Bare-ground cells"),
  nuage_avertissements = list(fr = "Avertissements du traitement :", en = "Processing warnings:"),
  nuage_couche_mnh = list(fr = "MNH (hauteur)", en = "CHM (height)"),
  nuage_couche_mns = list(fr = "MNS (surface)", en = "DSM (surface)"),
  nuage_couche_mnt = list(fr = "MNT (sol)", en = "DTM (ground)"),
  marculus_synthese_title = list(fr = "Synth\u00e8se du martelage", en = "Marking summary"),
  marculus_synthese_total_fmt = list(fr = "%d tige(s)", en = "%d stem(s)"),
  marculus_col_essence = list(fr = "Essence", en = "Species"),
  marculus_col_classe = list(fr = "Classe", en = "Class"),
  marculus_col_tiges = list(fr = "Tiges", en = "Stems"),
  marculus_col_total = list(fr = "Total", en = "Total"),
  marculus_col_hauteur = list(fr = "Hauteur", en = "Height"),
  marculus_col_qualite = list(fr = "Qualit\u00e9", en = "Quality"),
  marculus_fiche_date_fmt = list(fr = "Martelage du %s", en = "Marked on %s"),
  marculus_fiche_tiges_fmt = list(
    fr = "%d tige(s) d\u00e9sign\u00e9e(s)",
    en = "%d stem(s) designated"
  ),
  marculus_fiche_volume_fmt = list(fr = "%s bois fort", en = "%s merchantable"),
  marculus_col_volume = list(fr = "Volume (m\u00b3)", en = "Volume (m\u00b3)"),
  marculus_non_cubees_fmt = list(
    fr = "%d tige(s) non cub\u00e9e(s) (EMERGE sans hauteur saisie) : volume sous-estim\u00e9.",
    en = "%d stem(s) not measured for volume (EMERGE with no height entered): volume underestimated."
  ),
  marculus_tarif_nemeton = list(
    fr = "Tarif : NEMETON",
    en = "Tariff: NEMETON"
  ),
  marculus_tarif_inconnu_fmt = list(
    fr = "%s (tarif inconnu)",
    en = "%s (unknown tariff)"
  ),
  marculus_import_tarif_inconnu_fmt = list(
    fr = "Tarif inconnu de cette version : %s. Les valeurs du fichier sont gard\u00e9es telles quelles.",
    en = "Tariff unknown to this version: %s. The file's values are kept as they are."
  ),
  marculus_provisoire_fmt = list(
    fr = "Valeurs provisoires (NEMETON %s).",
    en = "Provisional values (NEMETON %s)."
  ),
  marculus_sur_n_fmt = list(
    fr = "(sur %d tiges sur %d)",
    en = "(on %d of %d stems)"
  ),
  marculus_lots_sur_n_fmt = list(
    fr = "Volume des lots sur %d tiges sur %d.",
    en = "Lot volume on %d of %d stems."
  ),
  marculus_non_cubees_nemeton_fmt = list(
    fr = "%d tige(s) non cub\u00e9e(s) : volume absent du total.",
    en = "%d stem(s) without volume: left out of the total."
  ),
  marculus_col_motif = list(
    fr = "Motif du refus",
    en = "Refusal reason"
  ),
  marculus_col_alerte = list(
    fr = "Alerte",
    en = "Warning"
  ),
  marculus_fiche_biodiv_fmt = list(
    fr = "dont %d Biodiversit\u00e9",
    en = "incl. %d Biodiversity"
  ),
  marculus_fiche_titre = list(fr = "Martelage", en = "Marking"),
  marculus_plan_situation = list(fr = "Plan de situation", en = "Location map"),
  marculus_graph_classes = list(
    fr = "Tiges par essence et par classe",
    en = "Stems by species and class"
  ),
  marculus_tableau_tiges = list(fr = "Tiges d\u00e9sign\u00e9es", en = "Designated stems"),
  marculus_seuils_note = list(
    fr = "Annulations d\u00e9duites. Cat\u00e9gories aux seuils par d\u00e9faut de Marculus (diam\u00e8tre) : PB < 27,5 cm \u2264 BM < 47,5 \u2264 GB < 67,5 \u2264 TGB.",
    en = "Cancellations applied. Categories at Marculus' default thresholds (diameter): PB < 27.5 cm \u2264 BM < 47.5 \u2264 GB < 67.5 \u2264 TGB."
  ),
  marculus_fond_satellite = list(fr = "Satellite", en = "Satellite"),
  marculus_dt_info = list(
    fr = "Tiges _START_ \u00e0 _END_ sur _TOTAL_",
    en = "Stems _START_ to _END_ of _TOTAL_"
  ),
  marculus_col_date = list(fr = "Date", en = "Date"),
  marculus_col_categorie = list(fr = "Cat\u00e9gorie", en = "Category"),
  marculus_col_parcelle = list(fr = "Parcelle", en = "Parcel"),
  marculus_col_fix = list(fr = "Fix GNSS", en = "GNSS fix"),
  marculus_couche_tiges = list(fr = "Tiges martel\u00e9es", en = "Marked stems"),
  marculus_ortho_running_fmt = list(
    fr = "Pr\u00e9paration du fond ortho 20 cm de %d chantier(s)\u2026 Le t\u00e9l\u00e9chargement partira seul \u00e0 la fin.",
    en = "Preparing the 20 cm orthophoto basemap of %d work site(s)\u2026 The download will start on its own when done."
  ),
  marculus_ortho_partiel_fmt = list(
    fr = "Fond ortho pr\u00e9par\u00e9 pour %d chantier(s) sur %d : les autres partent sans ortho (OSM et Satellite restent disponibles).",
    en = "Orthophoto basemap prepared for %d of %d work site(s): the others ship without it (OSM and Satellite remain available)."
  ),
  marculus_export_empty = list(
    fr = "Aucune action ne d\u00e9signe de tiges (\u00e9claircie, coupe rase, d\u00e9pressage, observation) : rien \u00e0 envoyer.",
    en = "No action designates stems (thinning, clear-cut, respacing, observation): nothing to send."
  ),
  marculus_choix_title = list(
    fr = "Actions \u00e0 envoyer vers Marculus",
    en = "Actions to send to Marculus"
  ),
  marculus_choix_help = list(
    fr = "Cochez les actions que le marteleur emporte sur le terrain. Par d\u00e9faut : celles de l'ann\u00e9e en cours et des suivantes qui ne sont pas termin\u00e9es.",
    en = "Tick the actions the marker takes into the field. By default: those of the current year and later that are not finished."
  ),
  marculus_choix_rien = list(
    fr = "Aucune action choisie : cliquez sur \u00ab T\u00e9l\u00e9charger vers Marculus \u00bb et cochez les actions \u00e0 envoyer.",
    en = "No action chosen: click \"Download for Marculus\" and tick the actions to send."
  ),
  marculus_choix_tout = list(fr = "Tout cocher", en = "Tick all"),
  marculus_choix_aucun = list(fr = "Tout d\u00e9cocher", en = "Untick all"),
  marculus_choix_export = list(fr = "Exporter", en = "Export"),
  action_plan_sheets_download = list(
    fr = "Fiches PDF par UGF",
    en = "PDF sheets per UGF"
  ),
  action_plan_sheets_busy = list(
    fr = "Une g\u00e9n\u00e9ration de fiches est d\u00e9j\u00e0 en cours.",
    en = "A sheets generation is already running."
  ),
  action_plan_sheets_running = list(
    fr = "G\u00e9n\u00e9ration des fiches PDF\u2026",
    en = "Generating PDF sheets\u2026"
  ),
  action_plan_sheets_none = list(
    fr = "Aucune UGF avec des actions visibles : rien \u00e0 exporter.",
    en = "No UGF with visible actions: nothing to export."
  ),
  action_plan_sheets_toomany = list(
    fr = "Trop d'UGF (%d) : l'export est limit\u00e9 \u00e0 %d fiches. S\u00e9lectionnez-en moins.",
    en = "Too many UGFs (%d): export is limited to %d sheets. Select fewer."
  ),
  action_plan_sheets_noquarto = list(
    fr = "Quarto est requis pour g\u00e9n\u00e9rer les fiches PDF.",
    en = "Quarto is required to generate the PDF sheets."
  ),
  action_plan_sheets_failed = list(
    fr = "\u00c9chec de la g\u00e9n\u00e9ration des fiches PDF",
    en = "PDF sheets generation failed"
  ),
  action_plan_sheets_allfail = list(
    fr = "Aucune fiche n'a pu \u00eatre g\u00e9n\u00e9r\u00e9e",
    en = "No sheet could be generated"
  ),
  action_plan_sheets_partial = list(
    fr = "%d fiche(s) en \u00e9chec, list\u00e9e(s) dans erreurs.txt.",
    en = "%d sheet(s) failed, listed in erreurs.txt."
  ),
  action_plan_sheets_progress = list(
    fr = "Fiche %d sur %d\u2026",
    en = "Sheet %d of %d\u2026"
  ),
  action_plan_sheets_errors_hdr = list(
    fr = "UGF non g\u00e9n\u00e9r\u00e9es :",
    en = "UGFs not generated:"
  ),
  action_plan_pdf_failed = list(
    fr = "\u00c9chec de la g\u00e9n\u00e9ration du PDF",
    en = "PDF generation failed"
  ),
  action_plan_col_commentaire = list(fr = "Commentaire",   en = "Comment"),
  action_plan_col_source      = list(fr = "Source",        en = "Source"),

  # ----- Lot 3 (S7 IA + S8 Kanban) ----------------------------------
  action_plan_no_ug = list(
    fr = "Le projet ne contient aucune UGF.",
    en = "The project has no UGF."
  ),
  action_plan_generate_title = list(
    fr = "G\u00e9n\u00e9rer un plan d'actions (IA)",
    en = "Generate action plan (AI)"
  ),
  action_plan_generate_help = list(
    fr = "L'IA produit un plan \u00e0 partir des commentaires de synth\u00e8se + des familles enregistr\u00e9s dans le projet. Les actions arrivent en statut 'propos\u00e9e'.",
    en = "The LLM produces a plan from the synthesis + family comments saved on the project. Actions land with status 'proposed'."
  ),
  action_plan_generate_scope = list(fr = "Port\u00e9e", en = "Scope"),
  action_plan_generate_scope_all = list(
    fr = "Toutes les UGF du projet",
    en = "All project UGFs"
  ),
  action_plan_generate_scope_sel_fmt = list(
    fr = "UGF s\u00e9lectionn\u00e9es (%d)",
    en = "Selected UGFs (%d)"
  ),
  action_plan_generate_scope_sel_none = list(
    fr = "UGF s\u00e9lectionn\u00e9es (aucune pour l'instant)",
    en = "Selected UGFs (none yet)"
  ),
  action_plan_generate_overwrite = list(
    fr = "Remplacer les actions existantes pour ces UGF",
    en = "Overwrite existing actions for these UGFs"
  ),
  action_plan_generate_run = list(fr = "G\u00e9n\u00e9rer", en = "Generate"),
  action_plan_generating = list(
    fr = "G\u00e9n\u00e9ration du plan en cours...",
    en = "Generating plan..."
  ),
  action_plan_generate_no_comments = list(
    fr = "Aucun commentaire (synth\u00e8se / famille) \u00e0 exploiter. G\u00e9n\u00e8re d'abord la synth\u00e8se IA dans l'onglet 'Synth\u00e8se'.",
    en = "No comments (synthesis / family) to work from. Generate the AI synthesis from the 'Synthesis' tab first."
  ),
  action_plan_generate_no_actions = list(
    fr = "Le LLM n'a renvoy\u00e9 aucune action exploitable.",
    en = "The LLM returned no usable action."
  ),
  action_plan_generate_ok_fmt = list(
    fr = "%d action(s) ajout\u00e9e(s) ; %d \u00e9cart\u00e9e(s).",
    en = "%d action(s) added; %d discarded."
  ),
  action_plan_show_history = list(fr = "Historique", en = "History"),
  action_plan_history_pick_one = list(
    fr = "S\u00e9lectionnez exactement une action dans le tableau.",
    en = "Select exactly one row in the table."
  ),
  action_plan_history_title_fmt = list(
    fr = "Historique de l'action %s",
    en = "History of action %s"
  ),
  action_plan_history_empty = list(
    fr = "Aucun changement enregistr\u00e9 pour cette action.",
    en = "No change recorded for this action yet."
  ),
  action_plan_no_selection = list(
    fr = "Aucune ligne s\u00e9lectionn\u00e9e dans le tableau.",
    en = "No row selected in the table."
  ),
  action_plan_status_proposee  = list(fr = "Propos\u00e9e",  en = "Proposed"),
  action_plan_status_validee   = list(fr = "Valid\u00e9e",   en = "Validated"),
  action_plan_status_planifiee = list(fr = "Planifi\u00e9e", en = "Planned"),
  action_plan_status_realisee  = list(fr = "R\u00e9alis\u00e9e",  en = "Done"),
  action_plan_status_abandonnee = list(fr = "Abandonn\u00e9e", en = "Abandoned"),
  action_plan_chat_title = list(
    fr = "Affiner le plan avec l'IA",
    en = "Refine the plan with AI"
  ),
  action_plan_chat_placeholder = list(
    fr = "Ex. : Ajoute une \u00e9claircie en ann\u00e9e 5 sur les UGF du nord.",
    en = "E.g. Add a thinning in year 5 on the northern UGFs."
  ),
  action_plan_chat_send = list(fr = "Envoyer", en = "Send"),
  action_plan_chat_clear = list(fr = "Effacer", en = "Clear"),
  action_plan_chat_thinking = list(
    fr = "L'IA r\u00e9fl\u00e9chit\u2026",
    en = "AI is thinking\u2026"
  ),
  action_plan_chat_role_user = list(
    fr = "Vous",
    en = "You"
  ),
  action_plan_chat_role_assistant = list(
    fr = "Assistant",
    en = "Assistant"
  ),
  action_plan_chat_scope_sel = list(
    fr = "S\u00e9lection courante",
    en = "Current selection"
  ),
  action_plan_chat_apply_overwrite_warn_fmt = list(
    fr = "\u26a0 Les actions existantes des %d UGF cibl\u00e9es seront remplac\u00e9es.",
    en = "\u26a0 Existing actions for the %d targeted UGFs will be replaced."
  ),
  action_plan_chat_empty = list(
    fr = "Posez une premi\u00e8re question pour d\u00e9marrer.",
    en = "Ask a first question to start."
  ),
  action_plan_chat_apply_title = list(
    fr = "Appliquer les modifications propos\u00e9es ?",
    en = "Apply proposed changes?"
  ),
  action_plan_chat_apply_fmt = list(
    fr = "L'IA propose %d action(s). Les ajouter au plan ?",
    en = "The AI proposes %d action(s). Add them to the plan?"
  ),
  action_plan_chat_apply_btn = list(fr = "Appliquer", en = "Apply"),
  action_plan_chat_applied_fmt = list(
    fr = "%d action(s) appliqu\u00e9e(s).",
    en = "%d action(s) applied."
  ),
  action_plan_add_title = list(fr = "Nouvelle action", en = "New action"),
  action_plan_add_run = list(fr = "Cr\u00e9er", en = "Create"),
  action_plan_add_ok = list(fr = "Action ajout\u00e9e.", en = "Action added."),
  action_plan_year = list(fr = "Ann\u00e9e cible", en = "Target year"),
  action_plan_comment = list(fr = "Commentaire", en = "Comment"),
  ug_map_card_title = list(fr = "Carte des unit\u00e9s de gestion foresti\u00e8re", en = "Forest Management Units Map"),
  ug_map_summary_count = list(fr = "%d t\u00e8nement(s)", en = "%d tenement(s)"),
  ug_map_summary_surface = list(fr = "Surface cadastrale : %s ha | Surface SIG : %s ha", en = "Cadastral area: %s ha | SIG area: %s ha"),

  # ============================================================
  # Station (import d'un livrable GeoTIFF, mission 313)
  # ============================================================
  station_titre = list(fr = "Carte de station (livrable import\u00e9)", en = "Site map (imported deliverable)"),
  tab_station = list(fr = "Station", en = "Station"),
  station_renvoi = list(fr = "La station foresti\u00e8re (livrable, recalcul, CarHab, carte) se g\u00e8re dans Atlas > Station.", en = "The forest site (deliverable, recompute, CarHab, map) is managed in Atlas > Station."),
  station_aff_types_ancien_nom = list(fr = "Le livrable porte types.tif : le nom attendu est type_station.tif. Les types de station ne sont pas lus ; le reste est import\u00e9.", en = "The deliverable has types.tif: the expected name is type_station.tif. Station types are not read; the rest is imported."),
  station_aff_pas_couche = list(fr = "Le livrable ne contient pas cette couche.", en = "The deliverable does not contain this layer."),
  station_couche_hydric = list(fr = "Gradient hydrique", en = "Water gradient"),
  station_couche_bioclim = list(fr = "Gradient bioclimatique", en = "Bioclimatic gradient"),
  station_couche_incertitude = list(fr = "Incertitude du gradient trophique", en = "Trophic gradient uncertainty"),
  station_incertitude_bande = list(fr = "Bande %s : incertitude du gradient trophique (qui n\u2019est pas propos\u00e9 en carte), et non de l\u2019hydrique ou du bioclimatique ; plus haut = moins s\u00fbr.", en = "Band %s: uncertainty of the trophic gradient (not offered as a map), not of the hydric or bioclimatic ones; higher = less certain."),
  station_bout_sec = list(fr = "sec", en = "dry"),
  station_bout_humide = list(fr = "humide", en = "wet"),
  station_bout_froid = list(fr = "froid", en = "cold"),
  station_bout_chaud = list(fr = "chaud", en = "warm"),
  station_ugf = list(fr = "UGF", en = "Management unit"),
  station_licence = list(fr = "Licence du livrable : %s.", en = "Deliverable licence: %s."),
  station_licence_absente = list(fr = "non indiqu\u00e9e dans le contrat", en = "not stated in the contract"),
  station_tableau_titre = list(fr = "Moyennes par UGF (calcul\u00e9es \u00e0 l\u2019import)", en = "Means per management unit (computed at import)"),
  station_tab_sans_livrable = list(fr = "Aucun livrable de station : importez-le avec le panneau de droite.", en = "No station deliverable: import it from the right panel."),
  station_tab_lecture_seule = list(fr = "Projet en lecture seule : consultation seulement, ni import ni recalcul.", en = "Read-only project: view only, no import or recompute."),
  station_tab_clic_aide = list(fr = "Cliquez sur la carte pour lire la valeur au point et l\u2019UGF.", en = "Click the map to read the value at that point and the management unit."),
  station_aide = list(fr = "S\u00e9lectionnez le contrat station-gradients.json, son GeoTIFF et les fichiers du producteur. Pour sylvostation : gradients.tif ; incertitude.tif, type_station.tif et legende_types.csv facultatifs. Pour typopeuplement : variables.tif ; type_peuplement.tif et correspondance_types.csv facultatifs. Le livrable est copi\u00e9 et d\u00e9coup\u00e9 dans le projet.", en = "Select the station-gradients.json contract, its GeoTIFF and the producer files. For sylvostation: gradients.tif; incertitude.tif, type_station.tif and legende_types.csv are optional. For typopeuplement: variables.tif; type_peuplement.tif and correspondance_types.csv are optional. The deliverable is copied and clipped into the project."),
  station_fichiers = list(fr = "Fichiers du livrable", en = "Deliverable files"),
  station_importer = list(fr = "Importer le livrable", en = "Import deliverable"),
  station_import_ok = list(fr = "Livrable de station import\u00e9.", en = "Site deliverable imported."),
  station_import_ancien = list(fr = "L'ancien livrable a \u00e9t\u00e9 gard\u00e9 dans un sous-dossier dat\u00e9.", en = "The previous deliverable was kept in a dated subfolder."),
  station_pas_de_contrat = list(fr = "Aucun fichier station-gradients.json s\u00e9lectionn\u00e9.", en = "No station-gradients.json file selected."),
  station_pas_d_ugf = list(fr = "Le projet n'a pas encore d'UGF : cr\u00e9ez-les avant d'importer un livrable.", en = "The project has no management units yet: create them before importing a deliverable."),
  station_producteur = list(fr = "Producteur : %s (version %s)", en = "Producer: %s (version %s)"),
  station_ser = list(fr = "Sylvo\u00e9cor\u00e9gion (SER) : %s", en = "Sylvo-ecoregion (SER): %s"),
  station_date_calcul = list(fr = "Calcul\u00e9 le %s (heure de Paris)", en = "Computed on %s (Paris time)"),
  station_aff_pas_livrable = list(fr = "Aucun livrable de station import\u00e9 : couche non propos\u00e9e.", en = "No station deliverable imported: layer not offered."),
  station_aff_pas_types = list(fr = "Le livrable ne contient pas de type_station.tif : couche non propos\u00e9e.", en = "The deliverable has no type_station.tif: layer not offered."),
  station_aff_illisible = list(fr = "Couche illisible : non propos\u00e9e.", en = "Unreadable layer: not offered."),
  station_aff_carhab_pas_cache = list(fr = "CarHab n'est pas encore charg\u00e9 pour ce projet.", en = "CarHab is not loaded for this project yet."),
  station_aff_carhab_hors_ligne = list(fr = "CarHab indisponible (hors ligne ou service en panne) : r\u00e9essayez plus tard.", en = "CarHab unavailable (offline or service down): try again later."),
  station_aff_carhab_trop_grande = list(fr = "Emprise trop grande pour l'affichage CarHab.", en = "Extent too large for the CarHab display."),
  station_aff_pas_ugf = list(fr = "Le projet n'a pas d'UGF : l'emprise CarHab est inconnue.", en = "The project has no UGF: the CarHab extent is unknown."),
  station_aff_carhab_legende = list(fr = "CarHab : grande physionomie", en = "CarHab: main physiognomy"),
  station_aff_types_titre = list(fr = "Types de station", en = "Station types"),
  station_aff_types_codes = list(fr = "L\u00e9gende des types : libell\u00e9s absents du livrable (legende_types.csv), la l\u00e9gende donne les codes.", en = "Type legend: labels missing from the deliverable (legende_types.csv), the legend shows codes."),
  station_aff_pas_covariable = list(fr = "Types de station : affichage seulement, jamais utilis\u00e9s dans un calcul.", en = "Station types: display only, never used in a computation."),
  station_aff_carhab_titre = list(fr = "Habitat CarHab", en = "CarHab habitat"),
  station_aff_carhab_mention = list(fr = "CarHab \u2014 source : %s ; licence : %s ; mill\u00e9sime : fiche de m\u00e9tadonn\u00e9es du %s (livrables d\u00e9partementaux de juin 2024, \u00e9tude 309), t\u00e9l\u00e9charg\u00e9 le %s (heure de Paris). Affichage seulement, jamais utilis\u00e9 dans un calcul.", en = "CarHab \u2014 source: %s; licence: %s; vintage: metadata record of %s (departmental deliveries of June 2024, study 309), downloaded on %s (Paris time). Display only, never used in a computation."),
  station_aff_charger_carhab = list(fr = "Charger CarHab", en = "Load CarHab"),
  station_aff_carhab_chargement = list(fr = "Chargement\u2026", en = "Loading\u2026"),
  station_aff_carhab_en_cours = list(fr = "Chargement de CarHab en cours\u2026",
                                     en = "Loading CarHab\u2026"),
  station_aff_carhab_projet_absent = list(
    fr = "Le projet n'existe plus : CarHab n'a pas \u00e9t\u00e9 enregistr\u00e9.",
    en = "The project no longer exists: CarHab was not saved."),
  station_aff_carhab_deja = list(
    fr = "CarHab est d\u00e9j\u00e0 en cours de chargement pour ce projet.",
    en = "CarHab is already loading for this project."),
  station_aff_carhab_charge = list(fr = "CarHab charg\u00e9 et mis en cache dans le projet.", en = "CarHab loaded and cached in the project."),
  station_carte_non_validee = list(fr = "Carte non valid\u00e9e", en = "Unvalidated map"),
  station_groupe_station = list(fr = "Station", en = "Site"),
  station_groupe_peuplement = list(fr = "Peuplement", en = "Stand"),
  station_couche_trophic = list(fr = "Gradient trophique", en = "Trophic gradient"),
  station_couche_incertitude_autre = list(fr = "Incertitude", en = "Uncertainty"),
  station_incertitude_bande_autre = list(fr = "Bande %s du fichier d\u2019incertitude ; plus haut = moins s\u00fbr.", en = "Band %s of the uncertainty file; higher = less certain."),
  station_err_nemeton_ancien = list(fr = "Ce contrat demande une version de nemeton plus r\u00e9cente que la 2026.12.27 : mettez nemeton \u00e0 jour, puis r\u00e9importez le livrable.", en = "This contract needs a nemeton version newer than 2026.12.27: update nemeton, then import the deliverable again."),
  station_per_titre_peuplement = list(fr = "Livrable de peuplement p\u00e9rim\u00e9 :", en = "Outdated stand deliverable:"),
  station_couche_h_pot = list(fr = "Hauteur potentielle (m)", en = "Potential height (m)"),
  station_couche_h_pot_sd = list(fr = "Incertitude de la hauteur potentielle (m)", en = "Potential height uncertainty (m)"),
  station_couche_type_peuplement = list(fr = "Types de peuplement", en = "Stand types"),
  station_aff_pas_peuplement = list(fr = "Aucun livrable de typopeuplement import\u00e9.", en = "No typopeuplement deliverable imported."),
  station_aff_pas_types_peuplement = list(fr = "Le livrable ne contient pas de type_peuplement.tif : couche non propos\u00e9e.", en = "The deliverable has no type_peuplement.tif: layer not offered."),
  station_aff_types_ancien_nom_peuplement = list(fr = "Le livrable porte types.tif : le nom attendu est type_peuplement.tif. Les types de peuplement ne sont pas lus ; le reste est import\u00e9.", en = "The deliverable has types.tif: the expected name is type_peuplement.tif. Stand types are not read; the rest is imported."),
  station_aff_types_codes_peuplement = list(fr = "L\u00e9gende des types : libell\u00e9s absents du livrable (correspondance_types.csv), la l\u00e9gende donne les codes.", en = "Type legend: no labels in the deliverable (correspondance_types.csv), the legend gives the codes."),
  station_accord_sans_objet = list(fr = "Accord de cl\u00e9 : sans objet.", en = "Key agreement: not applicable."),
  station_peuplement_pas_covariable = list(fr = "Affichage seulement : aucune bande de peuplement n\u2019est une covariable de l\u2019effet de la gestion.", en = "Display only: no stand band is a covariate of the management effect."),
  station_accord_cle = list(fr = "Accord de cl\u00e9 : %s (crit\u00e8re : %s)", en = "Key agreement: %s (criterion: %s)"),
  station_part_extrapolee = list(fr = "Part extrapol\u00e9e : %s %%", en = "Extrapolated share: %s %%"),
  station_ugf_exclues = list(fr = "UGF exclues (couverture < 50 %%) : %d", en = "Excluded units (coverage < 50 %%): %d"),
  station_ugf_exclues_liste = list(fr = "UGF exclues : %s", en = "Excluded units: %s"),
  station_err_synth = list(fr = "Les fichiers de synth\u00e8se (synth_) ne sont pas des livrables de station : import refus\u00e9.", en = "Synthetic files (synth_) are not site deliverables: import refused."),
  station_err_ugf = list(fr = "Import impossible : UGF absentes, sans identifiant ou sans syst\u00e8me de coordonn\u00e9es.", en = "Import impossible: management units missing, without identifier or without coordinate system."),
  station_err_hors_emprise = list(fr = "Aucune UGF du projet ne se trouve dans l'emprise du livrable (tampon de 300 m compris) : import refus\u00e9.", en = "No management unit of the project lies within the deliverable extent (300 m buffer included): import refused."),
  station_err_introuvable = list(fr = "Contrat introuvable.", en = "Contract not found."),
  station_err_json = list(fr = "Contrat illisible (JSON invalide).", en = "Unreadable contract (invalid JSON)."),
  station_err_version = list(fr = "Version de contrat inconnue : mettez nemeton \u00e0 jour ou demandez au producteur un contrat compatible.", en = "Unknown contract version: update nemeton or ask the producer for a compatible contract."),
  station_err_lecture_ugf = list(fr = "Les UGF du projet n'ont pas pu \u00eatre lues : %s", en = "The project management units could not be read: %s"),
  station_err_champ = list(fr = "Contrat invalide : champ obligatoire manquant.", en = "Invalid contract: required field missing."),
  station_err_invalide = list(fr = "Contrat invalide : il ne respecte pas le sch\u00e9ma station-gradients.", en = "Invalid contract: it does not follow the station-gradients schema."),
  station_err_tif = list(fr = "GeoTIFF introuvable ou illisible \u00e0 c\u00f4t\u00e9 du contrat.", en = "GeoTIFF missing or unreadable next to the contract."),
  station_err_grille = list(fr = "La grille du contrat ne concorde pas avec le GeoTIFF.", en = "The contract grid does not match the GeoTIFF."),
  station_err_bande = list(fr = "Une bande d\u00e9clar\u00e9e dans le contrat est absente du GeoTIFF.", en = "A band declared in the contract is missing from the GeoTIFF."),
  station_err_generique = list(fr = "Livrable de station refus\u00e9.", en = "Site deliverable refused."),
  station_trophic_pas_covariable = list(fr = "La bande trophic n'est pas une covariable : elle est affich\u00e9e, jamais utilis\u00e9e comme covariable.", en = "The trophic band is not a covariate: it is displayed, never used as a covariate."),
  station_per_titre = list(fr = "Livrable de station p\u00e9rim\u00e9 :", en = "Outdated site deliverable:"),
  station_per_geometrie = list(fr = "G\u00e9om\u00e9trie modifi\u00e9e depuis l'import : %d UGF.", en = "Geometry changed since the import: %d units."),
  station_per_ajoutee = list(fr = "UGF ajout\u00e9e depuis l'import : %d UGF.", en = "Units added since the import: %d units."),
  station_per_ajoutee_un = list(fr = "UGF ajout\u00e9e depuis l'import : %d UGF.", en = "Unit added since the import: %d unit."),
  station_per_geometrie_un = list(fr = "G\u00e9om\u00e9trie modifi\u00e9e depuis l'import : %d UGF.", en = "Geometry changed since the import: %d unit."),
  station_per_emprise = list(fr = "Hors de l'emprise de d\u00e9coupage du livrable : %d UGF.", en = "Outside the deliverable's clipping extent: %d units."),
  station_per_emprise_un = list(fr = "Hors de l'emprise de d\u00e9coupage du livrable : %d UGF.", en = "Outside the deliverable's clipping extent: %d unit."),
  station_per_couverture = list(fr = "Couverture pass\u00e9e sous 50 %% apr\u00e8s l'import : %d UGF.", en = "Coverage dropped below 50 %% since the import: %d units."),
  station_per_couverture_un = list(fr = "Couverture pass\u00e9e sous 50 %% apr\u00e8s l'import : %d UGF.", en = "Coverage dropped below 50 %% since the import: %d unit."),
  station_per_commit = list(fr = "Un livrable plus r\u00e9cent existe (version du producteur %s ; celui import\u00e9 : %s).", en = "A more recent deliverable exists (producer commit %s; the imported one: %s)."),
  station_per_utilisable = list(fr = "La comparaison utilise un livrable p\u00e9rim\u00e9 : les r\u00e9sultats restent utilisables, mais ils ne refl\u00e8tent peut-\u00eatre plus les UGF actuelles.", en = "The comparison uses an outdated deliverable: the results remain usable, but may no longer reflect the current management units."),
  station_per_commit_inconnu = list(fr = "La version la plus r\u00e9cente du producteur ne peut pas \u00eatre connue sans lancer le producteur : seules les UGF et la couverture sont compar\u00e9es.", en = "The producer's latest version cannot be known without running the producer: only the units and the coverage are compared."),
  station_per_aide = list(fr = "Pour mettre \u00e0 jour : bouton \u00ab Recalculer la station \u00bb (Atlas > Station). Rien n'est recalcul\u00e9 automatiquement.", en = "To update: use the \u00ab Recompute the site map \u00bb button (Atlas > Station). Nothing is recomputed automatically."),
  station_recalculer = list(fr = "Recalculer la station", en = "Recompute the site map"),
  station_rel_titre = list(fr = "Recalculer la station ?", en = "Recompute the site map?"),
  station_rel_confirm = list(fr = "Le calcul de sylvostation est long (Marsannay : 61 dalles \u00e0 traiter) et la machine sera occup\u00e9e pendant ce temps. Il tourne en priorit\u00e9 basse, dans un processus s\u00e9par\u00e9 ; vous pouvez l'annuler. Le livrable actuel n'est remplac\u00e9 qu'\u00e0 la fin, s'il est valide ; l'ancien est gard\u00e9 pour la comparaison.", en = "The sylvostation computation is long (Marsannay: 61 tiles to process) and the machine will be busy meanwhile. It runs at low priority in a separate process; you can cancel it. The current deliverable is replaced only at the end, if valid; the old one is kept for comparison."),
  station_rel_lancer = list(fr = "Lancer le calcul", en = "Start the computation"),
  station_rel_lance = list(fr = "Calcul de la station lanc\u00e9.", en = "Site map computation started."),
  station_rel_progres = list(fr = "Calcul de la station : %d cibles termin\u00e9es sur %d.", en = "Site map computation: %d of %d targets done."),
  station_rel_arreter = list(fr = "Annuler le calcul", en = "Cancel the computation"),
  station_rel_annule = list(fr = "Calcul de la station annul\u00e9. Le livrable actif n'a pas \u00e9t\u00e9 modifi\u00e9.", en = "Site map computation cancelled. The active deliverable was not changed."),
  station_rel_fini = list(fr = "Calcul termin\u00e9 : livrable import\u00e9.", en = "Computation finished: deliverable imported."),
  station_rel_echec = list(fr = "Le calcul de la station a \u00e9chou\u00e9 : %s Le livrable actif n'a pas \u00e9t\u00e9 modifi\u00e9.", en = "The site map computation failed: %s The active deliverable was not changed."),
  station_rel_perdu = list(fr = "Le processus de calcul n'est plus suivi (application red\u00e9marr\u00e9e).", en = "The computation process is no longer tracked (application restarted)."),
  station_rel_sans_contrat = list(fr = "Le calcul n'a pas produit de contrat de livrable.", en = "The computation produced no deliverable contract."),
  station_rel_journal = list(fr = "Journal du calcul", en = "Computation log"),
  station_rel_pre_occupe = list(fr = "Un calcul est d\u00e9j\u00e0 en cours pour ce projet.", en = "A computation is already running for this project."),
  station_rel_pre_paquet = list(fr = "Le paquet sylvostation n'est pas install\u00e9 : le recalcul est indisponible (l'import d'un livrable existant fonctionne).", en = "The sylvostation package is not installed: recomputation is unavailable (importing an existing deliverable still works)."),
  station_rel_pre_depot_inconnu = list(fr = "Le dossier du d\u00e9p\u00f4t sylvostation est inconnu : r\u00e9glez l'option nemetonshiny.sylvostation_depot ou la variable SYLVOSTATION_DEPOT.", en = "The sylvostation repository folder is unknown: set the option nemetonshiny.sylvostation_depot or the SYLVOSTATION_DEPOT variable."),
  station_rel_pre_depot = list(fr = "D\u00e9p\u00f4t sylvostation introuvable. %s", en = "sylvostation repository not found. %s"),
  station_rel_pre_script = list(fr = "Le d\u00e9p\u00f4t sylvostation n'a pas son script de pipeline. %s", en = "The sylvostation repository has no pipeline script. %s"),
  station_rel_pre_config = list(fr = "Configuration de sylvostation introuvable ou illisible. %s", en = "sylvostation configuration missing or unreadable. %s"),
  station_rel_pre_sylvigenese = list(fr = "La variable SYLVIGENESE_DIR manque ou ne d\u00e9signe pas un dossier. %s", en = "The SYLVIGENESE_DIR variable is missing or is not a folder. %s"),
  station_rel_pre_targets = list(fr = "Le paquet targets n'est pas install\u00e9. %s", en = "The targets package is not installed. %s"),
  station_rel_pre_autre = list(fr = "Pr\u00e9requis non satisfait : %s", en = "Unmet prerequisite: %s"),
  station_rel_config = list(fr = "Configuration de sylvostation", en = "sylvostation configuration"),
  station_rel_l_depot = list(fr = "D\u00e9p\u00f4t : %s", en = "Repository: %s"),
  station_rel_l_config = list(fr = "Configuration : %s", en = "Configuration: %s"),
  station_rel_l_ser = list(fr = "SER calcul\u00e9e : %s", en = "SER computed: %s"),
  station_rel_l_store = list(fr = "Magasin des \u00e9tapes : %s", en = "Step store: %s"),
  station_rel_fermer = list(fr = "Fermer l'application arr\u00eate le calcul ; les \u00e9tapes d\u00e9j\u00e0 faites sont gard\u00e9es et une relance reprend l\u00e0 o\u00f9 il s'est arr\u00eat\u00e9.", en = "Closing the application stops the computation; steps already done are kept and a new run resumes where it stopped."),
  station_rel_pre_os = list(fr = "Le recalcul n'est disponible que sous Linux et macOS (priorit\u00e9 basse par nice).", en = "Recomputation is only available on Linux and macOS (low priority through nice)."),
  station_rel_pre_ser = list(fr = "La configuration %s calcule la SER %s, le livrable du projet est en %s.", en = "Configuration %s computes SER %s, the project deliverable is in %s."),
  station_commit_non_verifiable = list(fr = "La version la plus r\u00e9cente du producteur ne peut pas \u00eatre connue sans le lancer : seules les UGF et la couverture sont v\u00e9rifi\u00e9es.", en = "The producer's latest version cannot be known without running it: only the units and the coverage are checked."),
  station_per_empreinte_absente = list(fr = "Empreinte des UGF absente (import ant\u00e9rieur) : r\u00e9importer le livrable pour v\u00e9rifier la g\u00e9om\u00e9trie.", en = "UGF fingerprint missing (earlier import): re-import the deliverable to check the geometry."),
  station_comparaison_titre = list(fr = "Comparaison avec l'ancien livrable (%s)", en = "Comparison with the previous deliverable (%s)"),
  station_col_ugf = list(fr = "UGF", en = "Unit"),
  station_col_bande = list(fr = "Bande", en = "Band"),
  station_col_actif = list(fr = "Moyenne actif", en = "Active mean"),
  station_col_ancien = list(fr = "Moyenne ancien", en = "Previous mean"),
  station_col_ecart = list(fr = "\u00c9cart", en = "Difference"),
  station_col_couv = list(fr = "Couverture actif / ancien", en = "Coverage active / previous"),
  station_pas_de_projet = list(fr = "Chargez ou cr\u00e9ez un projet pour importer un livrable de station.", en = "Load or create a project to import a site deliverable."),

  # ============================================================
  # Search & Selection
  # ============================================================
  search_title = list(fr = "Recherche", en = "Search"),
  department = list(fr = "D\u00e9partement", en = "Department"),
  select_department = list(fr = "-- S\u00e9lectionnez --", en = "-- Select --"),
  commune = list(fr = "Commune", en = "Municipality"),
  search_commune = list(fr = "Rechercher une commune...", en = "Search for a municipality..."),
  postal_code = list(fr = "Code postal", en = "Postal code"),

  # ============================================================
  # Map
  # ============================================================
  map_title = list(fr = "Carte des parcelles cadastrales", en = "Cadastral Parcels Map"),
  basemap_osm = list(fr = "OSM", en = "OSM"),
  basemap_satellite = list(fr = "Satellite", en = "Satellite"),
  loading_parcels = list(fr = "Chargement des parcelles...", en = "Loading parcels..."),
  rendering_parcels = list(fr = "Affichage des parcelles sur la carte...", en = "Rendering parcels on map..."),
  loading_commune = list(fr = "Chargement de la commune...", en = "Loading commune..."),
  connecting_api = list(fr = "Connexion \u00e0 l'API...", en = "Connecting to API..."),
  downloading_data = list(fr = "T\u00e9l\u00e9chargement des donn\u00e9es...", en = "Downloading data..."),
  processing_data = list(fr = "Traitement des donn\u00e9es...", en = "Processing data..."),
  click_to_select = list(fr = "Cliquez pour s\u00e9lectionner", en = "Click to select"),

  # ============================================================
  # Selection
  # ============================================================
  selected_parcels = list(fr = "Parcelles s\u00e9lectionn\u00e9es", en = "Selected Parcels"),
  parcels_selected = list(fr = "parcelles", en = "parcels"),
  no_selection = list(fr = "Aucune parcelle s\u00e9lectionn\u00e9e", en = "No parcel selected"),
  max_parcels_warning = list(
    fr = "Limite de {max} parcelles atteinte",
    en = "Maximum {max} parcels reached"
  ),
  clear_selection = list(fr = "Tout d\u00e9s\u00e9lectionner", en = "Clear selection"),
  selection_blocked_during_computation = list(
    fr = "La s\u00e9lection des parcelles est bloqu\u00e9e pendant les calculs",
    en = "Parcel selection is blocked during computation"
  ),
  selection_cleared = list(
    fr = "S\u00e9lection effac\u00e9e",
    en = "Selection cleared"
  ),

  # ============================================================
  # Project
  # ============================================================
  project_info = list(fr = "Informations projet", en = "Project Information"),
  project_name = list(fr = "Nom du projet", en = "Project name"),
  project_name_placeholder = list(fr = "Mon projet forestier", en = "My forest project"),
  project_description = list(fr = "Description", en = "Description"),
  project_description_placeholder = list(
    fr = "Description optionnelle...",
    en = "Optional description..."
  ),
  project_owner = list(fr = "Propri\u00e9taire / Gestionnaire", en = "Owner / Manager"),
  project_owner_placeholder = list(fr = "Nom du propri\u00e9taire", en = "Owner name"),
  project_groupes_profile = list(
    fr = "Profil de classement UGF",
    en = "UGF classification profile"
  ),
  project_groupes_profile_help = list(
    fr = "D\u00e9termine les libell\u00e9s et codes de la liste d\u00e9roulante 'groupe/zone' des UGF (ONF, CRPF, OFB, autre).",
    en = "Defines the labels and codes of the UGF 'group/zone' dropdown (ONF, CRPF, OFB, other)."
  ),
  sufosat_enable = list(
    fr = "Activer les coupes rases dans T3",
    en = "Enable clear-cuts in T3"
  ),
  sufosat_window = list(
    fr = "Fen\u00eatre de r\u00e9cence (ann\u00e9es)",
    en = "Recency window (years)"
  ),
  sufosat_min_proba = list(fr = "Seuil de probabilit\u00e9", en = "Probability threshold"),
  sufosat_save = list(fr = "Enregistrer", en = "Save"),
  sufosat_saved = list(
    fr = "Coupes rases : pr\u00e9f\u00e9rence enregistr\u00e9e",
    en = "Clear-cuts: preference saved"
  ),
  sufosat_need_theia = list(
    fr = "Configurez vos identifiants Theia (cl\u00e9s API) pour activer cette source.",
    en = "Configure your Theia credentials (API keys) to enable this source."
  ),
  sufosat_active = list(
    fr = "Activ\u00e9 \u2014 T3 sur le radar de la famille T",
    en = "Enabled \u2014 T3 on the T family radar"
  ),
  sufosat_none = list(
    fr = "Non activ\u00e9 \u2014 famille T sur T1/T2",
    en = "Not enabled \u2014 T family on T1/T2"
  ),
  # Rafra\u00eechissement urbain \u2192 A5 (LST Theia/Thermocity, spec 032)
  lst_section = list(fr = "Rafra\u00eechissement urbain (LST)", en = "Urban cooling (LST)"),
  lst_enable = list(
    fr = "Activer le rafra\u00eechissement urbain (A5)",
    en = "Enable urban cooling (A5)"
  ),
  lst_buffer = list(
    fr = "Rayon de l'anneau de r\u00e9f\u00e9rence (m)",
    en = "Reference-ring radius (m)"
  ),
  lst_hint = list(
    fr = "Fra\u00eecheur de surface (LST, Theia/Thermocity) de l'arbre en ville vs son environnement. Disponible en zone urbaine / m\u00e9tropole uniquement (hors couverture, l'indicateur reste vide). Sens direct : plus frais = meilleur.",
    en = "Surface coolness (LST, Theia/Thermocity) of the urban tree vs its surroundings. Available in urban / metropolitan areas only (outside coverage, the indicator stays empty). Direct sense: cooler = better."
  ),
  lst_save = list(fr = "Enregistrer", en = "Save"),
  lst_saved = list(
    fr = "Rafra\u00eechissement urbain : pr\u00e9f\u00e9rence enregistr\u00e9e",
    en = "Urban cooling: preference saved"
  ),
  lst_need_theia = list(
    fr = "Configurez vos identifiants Theia (cl\u00e9s API) pour activer cette source.",
    en = "Configure your Theia credentials (API keys) to enable this source."
  ),
  lst_active = list(
    fr = "Activ\u00e9 \u2014 A5 sur le radar de la famille A",
    en = "Enabled \u2014 A5 on the A family radar"
  ),
  lst_none = list(
    fr = "Non activ\u00e9 \u2014 famille A sur A1-A4",
    en = "Not enabled \u2014 A family on A1-A4"
  ),
  # Statut r\u00e9el de la source LST (spec 032, brief A5). \u00ab Activ\u00e9 \u00bb disait
  # l'intention ; ces trois cl\u00e9s disent l'\u00e9tat. Le %d est le nombre de sc\u00e8nes
  # rendu par nemeton::theia_source_status(), le %s la cause technique.
  lst_status_ok = list(
    fr = "Couverture disponible (%d sc\u00e8ne\u00b7s sur l'emprise).",
    en = "Coverage available (%d scene(s) over the area)."
  ),
  lst_status_ok_nocount = list(
    fr = "Couverture disponible sur l'emprise.",
    en = "Coverage available over the area."
  ),
  lst_status_no_coverage = list(
    fr = paste0(
      "Activ\u00e9, mais aucune sc\u00e8ne LST sur cette emprise : Thermocity ne couvre ",
      "que quelques m\u00e9tropoles. A5 restera vide \u2014 ce n'est pas une erreur."
    ),
    en = paste0(
      "Enabled, but no LST scene over this area: Thermocity only covers a few ",
      "metropolitan areas. A5 will stay empty \u2014 this is not an error."
    )
  ),
  lst_status_error = list(
    fr = "La source LST n'a pas pu \u00eatre interrog\u00e9e (%s).",
    en = "The LST source could not be queried (%s)."
  ),
  # Cause nomm\u00e9e d'un C2 vide : la provenance du NDVI, decidee a
  # l'acquisition. `wms_irc` = repli sur l'ortho d'affichage, donc pas de C2.
  c2_wms_irc = list(
    fr = paste0(
      "Aucune s\u00e9rie Sentinel-2 en cache pour ce projet. Le seul NDVI ",
      "disponible viendrait de l'orthophoto IRC du WMS IGN \u2014 une image ",
      "8 bits \u00e9tir\u00e9e pour l'affichage, pas des r\u00e9flectances : ",
      "elle donne un NDVI cr\u00e9dible et faux. C2 est donc laiss\u00e9 vide ",
      "plut\u00f4t que calcul\u00e9 sur cette source."
    ),
    en = paste0(
      "No Sentinel-2 series cached for this project. The only available NDVI ",
      "would come from the IGN WMS IRC orthophoto \u2014 an 8-bit image ",
      "stretched for display, not reflectance: it yields a credible, wrong ",
      "NDVI. C2 is therefore left empty rather than computed on that source."
    )
  ),
  # Cause nomm\u00e9e d'un A5 vide, rendue par le c\u0153ur dans `a5_status`.
  a5_skipped_no_lst = list(
    fr = paste0(
      "Aucune donn\u00e9e de temp\u00e9rature de surface sur cette emprise : ",
      "Thermocity ne couvre que quelques m\u00e9tropoles."
    ),
    en = paste0(
      "No land-surface-temperature data over this area: Thermocity only ",
      "covers a few metropolitan areas."
    )
  ),
  # Raster LST fourni, mais aucune unite notable (hors emprise, ou pas
  # d'anneau de reference autour) : `a5_status = "skipped_no_reference"`.
  a5_skipped_no_reference = list(
    fr = paste0(
      "Temp\u00e9rature de surface disponible, mais aucune unit\u00e9 n'a pu \u00eatre ",
      "compar\u00e9e \u00e0 son voisinage (hors emprise de la sc\u00e8ne, ou pas ",
      "d'anneau de r\u00e9f\u00e9rence exploitable)."
    ),
    en = paste0(
      "Land-surface temperature is available, but no unit could be compared ",
      "with its surroundings (outside the scene, or no usable reference ring)."
    )
  ),
  # Repli quand aucune cause n'est disponible : dire \u00ab indisponible \u00bb reste
  # plus honn\u00eate qu'une carte grise sans l\u00e9gende.
  # R1 : methode de calcul (`r1_status`, nemeton >= 0.212.0). La methode
  # nominale (`fire_exp`) n'a pas de cle : on ne commente que les replis.
  r1_fallback_no_fireexposur = list(
    fr = paste0(
      "R1 calcul\u00e9 par la m\u00e9thode de repli (pente, inflammabilit\u00e9 ",
      "des essences, s\u00e9cheresse climatique) : le paquet fireexposuR ",
      "n'est pas install\u00e9."
    ),
    en = paste0(
      "R1 computed with the fallback method (slope, species flammability, ",
      "climatic dryness): the fireexposuR package is not installed."
    )
  ),
  r1_fallback_no_bdforet = list(
    fr = paste0(
      "R1 calcul\u00e9 par la m\u00e9thode de repli (pente, inflammabilit\u00e9 ",
      "des essences, s\u00e9cheresse climatique) : la BD For\u00eat, n\u00e9cessaire ",
      "\u00e0 l'exposition au feu, est indisponible."
    ),
    en = paste0(
      "R1 computed with the fallback method (slope, species flammability, ",
      "climatic dryness): BD For\u00eat, needed for fire exposure, is unavailable."
    )
  ),
  r1_fallback_fire_exp_failed = list(
    fr = paste0(
      "R1 calcul\u00e9 par la m\u00e9thode de repli (pente, inflammabilit\u00e9 ",
      "des essences, s\u00e9cheresse climatique) : le calcul d'exposition au ",
      "feu (fireexposuR) a \u00e9chou\u00e9 pour au moins une unit\u00e9."
    ),
    en = paste0(
      "R1 computed with the fallback method (slope, species flammability, ",
      "climatic dryness): the fire exposure computation (fireexposuR) failed ",
      "for at least one unit."
    )
  ),
  r1_skipped_no_dem = list(
    fr = "R1 non calcul\u00e9 : aucun mod\u00e8le num\u00e9rique de terrain disponible.",
    en = "R1 not computed: no digital elevation model available."
  ),
  r1_skipped_no_component = list(
    fr = paste0(
      "R1 non calcul\u00e9 : aucune composante du risque d'incendie ",
      "(exposition, pente, essence, climat) n'a pu \u00eatre \u00e9valu\u00e9e."
    ),
    en = paste0(
      "R1 not computed: no fire-risk component (exposure, slope, species, ",
      "climate) could be assessed."
    )
  ),
  marculus_export_echec = list(
    fr = "\u00c9chec de l'export Marculus : %s",
    en = "Marculus export failed: %s"
  ),
  action_plan_save_failed = list(
    fr = "Le plan d'actions n'a pas pu \u00eatre enregistr\u00e9 : la modification est annul\u00e9e.",
    en = "The action plan could not be saved: the change is cancelled."
  ),
  zones_bloquees_calcul = list(
    fr = "Un diagnostic sanitaire tourne : les zones ne peuvent pas \u00eatre recr\u00e9\u00e9es avant sa fin.",
    en = "A health diagnosis is running: zones cannot be recreated until it ends."
  ),
  pipeline_skip_resineux = list(
    fr = "Part de r\u00e9sineux insuffisante pour FORDEAD (garde-fou G3) : lancer depuis l'onglet Suivi pour confirmer.",
    en = "Conifer share too low for FORDEAD (safeguard G3): run it from the Monitoring tab to confirm."
  ),
  pipeline_warn_hors_calib = list(
    fr = "Hors zone de calibration ONF/DSF : classes extrapol\u00e9es.",
    en = "Outside the ONF/DSF calibration zone: classes are extrapolated."
  ),
  monitoring_run_precedent_actif = list(
    fr = "Le run pr\u00e9c\u00e9dent n'est pas encore termin\u00e9 (il finit son \u00e9tape apr\u00e8s une annulation) : relancer une fois qu'il s'est arr\u00eat\u00e9.",
    en = "The previous run has not finished yet (it completes its step after a cancellation): relaunch once it has stopped."
  ),
  monitoring_fast_annule = list(
    fr = "Ingestion FAST annul\u00e9e : les sc\u00e8nes d\u00e9j\u00e0 ing\u00e9r\u00e9es sont conserv\u00e9es.",
    en = "FAST ingestion cancelled: scenes already ingested are kept."
  ),
  monitoring_fordead_annule = list(
    fr = "Diagnostic FORDEAD annul\u00e9 : aucun r\u00e9sultat nouveau.",
    en = "FORDEAD diagnosis cancelled: no new result."
  ),
  validation_export_sans_plan = list(
    fr = "G\u00e9n\u00e9rez d'abord un plan de validation.",
    en = "Generate a validation plan first."
  ),
  ai_familles_echec = list(fr = "\u00c9chec IA : %s", en = "AI failed: %s"),
  ai_familles_sans_donnees = list(fr = "Sans donn\u00e9es : %s", en = "No data: %s"),
  pipeline_step_timeout = list(
    fr = "Pas de r\u00e9ponse du module apr\u00e8s %s : \u00e9tape abandonn\u00e9e.",
    en = "No answer from the module after %s: step abandoned."
  ),
  ug_sauvegarde_echec = list(
    fr = "Les unit\u00e9s de gestion n'ont pas pu \u00eatre enregistr\u00e9es : %s",
    en = "The management units could not be saved: %s"
  ),
  ug_renommee_fmt = list(fr = "UG renomm\u00e9e : %s", en = "Management unit renamed: %s"),
  ug_groupe_maj_fmt = list(fr = "Groupe mis \u00e0 jour pour %d UG",
                           en = "Group updated for %d management units"),
  ug_import_rejetes_fmt = list(
    fr = "%d \u00e9l\u00e9ment(s) hors des parcelles du projet ignor\u00e9(s).",
    en = "%d feature(s) outside the project's parcels ignored."
  ),
  ndp_niveau_0 = list(fr = "D\u00e9couverte", en = "Discovery"),
  ndp_niveau_1 = list(fr = "Observation", en = "Observation"),
  ndp_niveau_2 = list(fr = "Exploration", en = "Exploration"),
  ndp_niveau_3 = list(fr = "Diagnostic", en = "Diagnostic"),
  ndp_niveau_4 = list(fr = "Jumeau num\u00e9rique", en = "Digital twin"),
  ndp_confiance_fmt = list(fr = "Confiance \u03c6 : %s%%", en = "Confidence \u03c6: %s%%"),
  annonce_selection_fmt = list(fr = "%d parcelles s\u00e9lectionn\u00e9es sur %d",
                               en = "%d parcels selected out of %d"),
  image_couverture = list(fr = "Image de couverture", en = "Cover image"),
  aucune_image = list(fr = "Aucune image", en = "No image"),
  image_couverture_limite = list(fr = "Taille image Max 5 Mo, PNG/JPG", en = "Max 5 MB, PNG/JPG"),
  famille_inconnue = list(fr = "Famille inconnue", en = "Unknown family"),
  dl_oso_echec_manuel = list(
    fr = "Le t\u00e9l\u00e9chargement OSO a \u00e9chou\u00e9 (fichier de 6 Go). T\u00e9l\u00e9chargez manuellement depuis https://entrepot.recherche.data.gouv.fr/dataset.xhtml?persistentId=doi:10.57745/UZ2NJ7 et placez oso.tif dans : %s",
    en = "The OSO download failed (6 GB file). Download it manually from https://entrepot.recherche.data.gouv.fr/dataset.xhtml?persistentId=doi:10.57745/UZ2NJ7 and put oso.tif in: %s"
  ),
  dl_oso_echec_err = list(
    fr = "Le t\u00e9l\u00e9chargement OSO a \u00e9chou\u00e9 : %s. T\u00e9l\u00e9chargez manuellement depuis https://entrepot.recherche.data.gouv.fr/dataset.xhtml?persistentId=doi:10.57745/UZ2NJ7 et placez oso.tif dans : %s",
    en = "The OSO download failed: %s. Download it manually from https://entrepot.recherche.data.gouv.fr/dataset.xhtml?persistentId=doi:10.57745/UZ2NJ7 and put oso.tif in: %s"
  ),
  dl_lidar_absent_alt = list(
    fr = "Aucune dalle LiDAR HD %s disponible pour cette zone. La couverture LiDAR HD de l'IGN est progressive et ne couvre pas encore tout le territoire. Les indicateurs concern\u00e9s utiliseront des donn\u00e9es alternatives (NDVI, BD ALTI).",
    en = "No LiDAR HD %s tile available for this area. IGN's LiDAR HD coverage is progressive and does not yet cover the whole country. The indicators concerned will use alternative data (NDVI, BD ALTI)."
  ),
  dl_lidar_absent_nuage = list(
    fr = "Aucune dalle LiDAR HD %s (nuages de points) disponible pour cette zone. La couverture LiDAR HD de l'IGN est progressive et ne couvre pas encore tout le territoire.",
    en = "No LiDAR HD %s tile (point clouds) available for this area. IGN's LiDAR HD coverage is progressive and does not yet cover the whole country."
  ),
  dl_source_vide = list(
    fr = "Aucune donn\u00e9e trouv\u00e9e pour %s dans cette zone. Les indicateurs concern\u00e9s utiliseront des donn\u00e9es alternatives ou retourneront NA.",
    en = "No data found for %s in this area. The indicators concerned will use alternative data or return NA."
  ),
  dl_w1_sources_absentes = list(
    fr = "Sources non t\u00e9l\u00e9charg\u00e9es : W1 est calcul\u00e9 sur le seul r\u00e9seau de surface.",
    en = "Springs not downloaded: W1 is computed on the surface network only."
  ),
  dl_lasr_echec = list(fr = "D\u00e9rivation CHM via lasR \u00e9chou\u00e9e : %s", en = "CHM derivation with lasR failed: %s"),
  dl_formspot_echec = list(fr = "CHM Theia FORMSpoT non disponible : %s", en = "Theia FORMSpoT CHM unavailable: %s"),
  dl_spot_echec = list(
    fr = "Hauteur SPOT non disponible (d\u00e9tail dans le journal).",
    en = "SPOT canopy height unavailable (details in the log)."),
  dl_spot_version = list(
    fr = "SPOT saut\u00e9 : opencanopy %s est install\u00e9, la version %s ou plus est requise.",
    en = "SPOT skipped: opencanopy %s is installed, version %s or later is required."),
  dl_spot_deux_scenes = list(
    fr = "SPOT : aucune image ne couvre toute la zone (for\u00eat \u00e0 cheval sur deux sc\u00e8nes ?).",
    en = "SPOT: no single image covers the whole area (forest straddling two scenes?)."),
  dl_spot_deux_scenes_formspot = list(
    fr = "Passage \u00e0 FORMSpoT.",
    en = "Falling back to FORMSpoT."),
  dl_spot_cache = list(
    fr = "SPOT : recherche impossible, la carte d\u00e9j\u00e0 calcul\u00e9e est r\u00e9utilis\u00e9e.",
    en = "SPOT: search failed, the map already computed is reused."),
  dl_spot_cle = list(
    fr = "Cl\u00e9 THEIA absente ou refus\u00e9e : enregistrez une cl\u00e9 valide (menu de configuration), puis relancez le calcul.",
    en = "THEIA key missing or refused: save a valid key (settings menu), then recompute."),
  dl_spot_python = list(
    fr = "SPOT : l'environnement Python d'opencanopy est absent sur ce poste.",
    en = "SPOT: the opencanopy Python environment is missing on this computer."),
  dl_spot_vide = list(
    fr = "SPOT : aucune carte exploitable sur la zone.",
    en = "SPOT: no usable map over the area."),
  dl_formspot_vide = list(
    fr = "FORMSpoT : aucune carte exploitable sur la zone.",
    en = "FORMSpoT: no usable map over the area."),
  dl_chm_absent_reseau = list(
    fr = "Aucune hauteur d'arbres : le r\u00e9seau ne r\u00e9pond pas. V\u00e9rifiez la connexion, puis relancez le calcul.",
    en = "No tree height: the network is not responding. Check your connection, then recompute."),
  chm_vol_badge = list(
    fr = "%s, vol %s",
    en = "%s, flown %s"),
  chm_vol_date = list(
    fr = "Vol LiDAR du %s.",
    en = "LiDAR flight of %s."),
  chm_vol_inconnu = list(
    fr = "Date du vol inconnue.",
    en = "Flight date unknown."),
  chm_vol_ancien = list(
    fr = "Ce vol a plus de 5 ans.",
    en = "This flight is more than 5 years old."),
  dl_lidar_ancien = list(
    fr = "Hauteur LiDAR d'un vol du %s (plus de 5 ans) : aucune source plus r\u00e9cente n'a r\u00e9pondu.",
    en = "LiDAR height from a flight of %s (more than 5 years old): no more recent source answered."),
  dl_chm_gardees = list(
    fr = "Les hauteurs du calcul pr\u00e9c\u00e9dent sont conserv\u00e9es.",
    en = "Heights from the previous run are kept."),
  dl_chm_calcul_complet = list(
    fr = "La carte de hauteur a chang\u00e9, les indicateurs de hauteur restent ceux de l'ancienne : lancez le calcul complet.",
    en = "The height map has changed, height indicators still come from the previous one: run the full computation."),
  chm_coupee = list(
    fr = "Coup\u00e9e depuis la mesure, hauteur \u00e0 revoir",
    en = "Cut since the measurement, height to be checked"),
  chm_coupes_colonne = list(
    fr = "Coupe",
    en = "Felling"),
  chm_coupees_nombre = list(
    fr = "%d UGF coup\u00e9es depuis la mesure, hauteur \u00e0 revoir.",
    en = "%d management units cut since the measurement, height to be checked."),
  chm_coupes_desactivees = list(
    fr = "Coupes non v\u00e9rifi\u00e9es (source des coupes d\u00e9sactiv\u00e9e).",
    en = "Felling not checked (felling source disabled)."),
  chm_coupes_illisibles = list(
    fr = "Coupes non v\u00e9rifi\u00e9es (donn\u00e9es de coupes illisibles).",
    en = "Felling not checked (felling data unreadable)."),
  chm_coupes_date_inconnue = list(
    fr = "Coupes non compar\u00e9es (date de la mesure inconnue).",
    en = "Felling not compared (measurement date unknown)."),
  chm_coupes_non_verifiees = list(
    fr = "Coupes non v\u00e9rifi\u00e9es : relancez le calcul.",
    en = "Felling not checked: recompute."),
  chm_houppiers_vol = list(
    fr = "houppiers mesur\u00e9s en %s",
    en = "crowns measured in %s"),
  houppier_lidar_a_relancer = list(
    fr = "le LiDAR HD existe mais n'est pas dans le projet : relancez le calcul",
    en = "LiDAR HD exists but is not in the project: recompute"),
  dl_lidar_age_non_verifie = list(
    fr = "L'IGN ne r\u00e9pond pas, \u00e2ge du vol non v\u00e9rifi\u00e9. Relancez le calcul plus tard.",
    en = "IGN is not responding, flight age not checked. Recompute later."),
  chm_coupees_une = list(
    fr = "1 UGF coup\u00e9e depuis la mesure, hauteur \u00e0 revoir.",
    en = "1 management unit cut since the measurement, height to be checked."),
  chm_coupes_hors_donnees = list(
    fr = "Coupes non v\u00e9rifi\u00e9es (pas de donn\u00e9es de coupes sur cette zone).",
    en = "Felling not checked (no felling data over this area)."),
  chm_ancienne_methode = list(
    fr = "Hauteur calcul\u00e9e avec une ancienne m\u00e9thode, \u00e0 recalculer",
    en = "Height computed with an old method, to be recomputed"),
  chm_ancienne_methode_aide = list(
    fr = "Cette hauteur vient d'une ancienne m\u00e9thode, peu fiable. Rien n'est relanc\u00e9 sans votre accord : relancez le calcul quand vous le souhaitez.",
    en = "This height comes from an old, unreliable method. Nothing is rerun without your consent: recompute when you wish."),
  chm_spot_date = list(
    fr = "Image SPOT 6-7 du %s.",
    en = "SPOT 6-7 image of %s."),
  chm_spot_aide = list(
    fr = "Hauteur pr\u00e9dite par Open-Canopy. Erreur typique d'environ 2,3 m (\u00e0 10 m, six for\u00eats) ; les arbres de plus de 20 m sont sous-estim\u00e9s.",
    en = "Height predicted by Open-Canopy. Typical error about 2.3 m (at 10 m, six forests); trees over 20 m are underestimated."),
  chm_spot_couleurs = list(
    fr = "Attention : la v\u00e9g\u00e9tation de cette image est bien plus claire que celle de l'apprentissage, les hauteurs ne sont pas fiables en valeur absolue.",
    en = "Warning: vegetation in this image is much brighter than in the training data; absolute heights are not reliable."),
  chm_formspot_aide = list(
    fr = "Hauteur FORMSpoT (THEIA), tir\u00e9e d'images SPOT. Erreur typique d'environ 2,3 m (\u00e0 10 m) ; les arbres de plus de 20 m sont sous-estim\u00e9s.",
    en = "FORMSpoT height (THEIA), derived from SPOT images. Typical error about 2.3 m (at 10 m); trees over 20 m are underestimated."),
  chm_phase_spot_search = list(
    fr = "Recherche d'une image SPOT...",
    en = "Searching for a SPOT image..."),
  chm_attribution_spot = list(
    fr = "Hauteur : images SPOT 6-7 du catalogue ouvert DINAMIS (Etalab 2.0) ; mod\u00e8le Open-Canopy, Fogel et al. 2024 (licence du mod\u00e8le \u00e0 confirmer) ; calcul opencanopy.",
    en = "Height: SPOT 6-7 images from the DINAMIS open catalogue (Etalab 2.0); Open-Canopy model, Fogel et al. 2024 (model licence to be confirmed); computed with opencanopy."),
  chm_attribution_formspot = list(
    fr = "Hauteur : FORMSpoT, THEIA (CC BY-NC 4.0).",
    en = "Height: FORMSpoT, THEIA (CC BY-NC 4.0)."),
  dl_chm_absent = list(
    fr = "Aucune hauteur d'arbres disponible : les indicateurs de production (P1 \u00e0 P3) et E1 ne seront pas calcul\u00e9s. Enregistrez votre cl\u00e9 THEIA (menu de configuration), installez opencanopy 1.1.0 ou plus avec son environnement Python, puis relancez le calcul.",
    en = "No tree height available: production indicators (P1 to P3) and E1 will not be computed. Save your THEIA key (settings menu), install opencanopy 1.1.0 or later with its Python environment, then recompute."),
  rapport_titre = list(fr = "Diagnostic Forestier N\u00e9meton", en = "N\u00e9meton Forest Diagnostic"),
  rapport_sous_titre = list(fr = "Rapport de synth\u00e8se", en = "Synthesis Report"),
  rapport_nom_projet = list(fr = "Nom du projet", en = "Project name"),
  rapport_proprietaire = list(fr = "Propri\u00e9taire", en = "Owner"),
  rapport_scores_famille = list(fr = "Scores par famille", en = "Scores by family"),
  rapport_genere_par = list(fr = "G\u00e9n\u00e9r\u00e9 par nemeton", en = "Generated by nemeton"),
  rapport_niveau_precision = list(fr = "Niveau de Pr\u00e9cision", en = "Precision Level"),
  rapport_confiance = list(fr = "Confiance \u03c6", en = "Confidence \u03c6"),
  rapport_unites_gestion = list(fr = "Unit\u00e9s de Gestion", en = "Management Units"),
  rapport_composition_cadastre = list(fr = "Composition cadastrale", en = "Cadastral Composition"),
  rapport_donnees_absentes = list(fr = "Donn\u00e9es non disponibles", en = "Data not available"),
  rapport_ug = list(fr = "UG", en = "Unit"),
  rapport_valeurs_parcelle = list(fr = "Valeurs par parcelle", en = "Values per parcel"),
  rapport_parcelle = list(fr = "Parcelle", en = "Parcel"),
  rapport_qualite = list(fr = "Qualit\u00e9", en = "Quality"),
  rapport_qualite_excellent = list(fr = "Excellent", en = "Excellent"),
  rapport_qualite_bon = list(fr = "Bon", en = "Good"),
  rapport_qualite_moyen = list(fr = "Moyen", en = "Average"),
  rapport_qualite_faible = list(fr = "Faible", en = "Low"),
  rapport_qualite_tres_faible = list(fr = "Tr\u00e8s faible", en = "Very low"),
  rapport_parcelles_suppl = list(fr = "parcelles suppl\u00e9mentaires", en = "additional parcels"),
  rapport_parcelles_pluriel = list(fr = "parcelles", en = "parcels"),
  rapport_parcelle_singulier = list(fr = "parcelle", en = "parcel"),
  rapport_table_matieres = list(fr = "Table des mati\u00e8res", en = "Table of Contents"),
  rapport_detail_famille = list(fr = "D\u00e9tail par famille d'indicateurs", en = "Detail by indicator family"),
  rapport_famille = list(fr = "Famille", en = "Family"),
  rapport_interpretation = list(fr = "Interpr\u00e9tation des scores", en = "Score interpretation"),
  rapport_score_moyen = list(fr = "Score moyen", en = "Mean score"),
  rapport_resume_indicateurs = list(fr = "R\u00e9sum\u00e9 des indicateurs", en = "Indicator summary"),
  rapport_indicateur = list(fr = "Indicateur", en = "Indicator"),
  rapport_moyenne = list(fr = "Moyenne", en = "Mean"),
  rapport_analyse = list(fr = "Analyse", en = "Analysis"),
  rapport_carte_absente = list(fr = "Carte non disponible", en = "Map not available"),
  rapport_carte_erreur = list(fr = "Erreur lors de la g\u00e9n\u00e9ration de la carte", en = "Error generating map"),
  synthese_familles = list(fr = "familles", en = "families"),
  synthese_nb_indicateurs = list(fr = "Nb indicateurs", en = "Nb indicators"),
  synthese_pdf_en_cours = list(fr = "G\u00e9n\u00e9ration du rapport PDF...", en = "Generating PDF report..."),
  synthese_pdf_genere = list(fr = "Rapport PDF g\u00e9n\u00e9r\u00e9 avec succ\u00e8s", en = "PDF report generated successfully"),
  groupe_categorie = list(fr = "Cat\u00e9gorie", en = "Category"),
  projet_synchro_postgis_fmt = list(fr = "Projet synchronis\u00e9 avec la base PostGIS \u2014 %s",
                                    en = "Project synced to PostGIS database \u2014 %s"),
  unites_gestion_label = list(fr = "Unit\u00e9s de Gestion Foresti\u00e8res", en = "Forest management units"),
  ug_creee_fmt = list(fr = "UG \u00ab %s \u00bb cr\u00e9\u00e9e avec %d t\u00e8nement(s)",
                      en = "Management unit \u201c%s\u201d created with %d tenement(s)"),
  ug_aucune_reference = list(fr = "Aucune r\u00e9f\u00e9rence", en = "No reference"),
  ug_selectionnees_fmt = list(fr = "%d UG s\u00e9lectionn\u00e9es", en = "%d management units selected"),
  ug_dissociee_fmt = list(fr = "UG dissoci\u00e9e en %d UG", en = "Management unit split into %d units"),
  sampling_cv_non_calculable = list(
    fr = "CV non calculable. Colonne utilis\u00e9e : %s. Codes non mapp\u00e9s (%d uniques) : %s.",
    en = "CV cannot be computed. Column used: %s. Unmapped codes (%d unique): %s."
  ),
  sampling_aucune_valeur = list(fr = "(aucune valeur)", en = "(no value)"),
  monitoring_db_legacy_schema = list(
    fr = "Cette base de suivi a \u00e9t\u00e9 cr\u00e9\u00e9e avant nemeton 1.0.0, qui ne la reprend pas : la recr\u00e9er (nouveau fichier SQLite, ou base PostgreSQL vide).",
    en = "This monitoring database was created before nemeton 1.0.0, which does not take it over: recreate it (a new SQLite file, or an empty PostgreSQL database)."
  ),
  # Statuts des indicateurs (nemeton 1.0.0, spec 056) : cle `<code>_<statut>`.
  p2_sans_age = list(
    fr = "P2 non calcul\u00e9 : l'indice de station a besoin de l'\u00e2ge r\u00e9el du peuplement, que la BD For\u00eat ne fournit pas. Saisir ou mesurer l'\u00e2ge (inventaire, terrain), ou passer P2 en mode IFN.",
    en = "P2 not computed: the site index needs the real stand age, which BD For\u00eat does not provide. Enter or measure the age (inventory, field), or switch P2 to IFN mode."
  ),
  p2_hors_courbe = list(
    fr = "P2 vide sur certaines unit\u00e9s : la hauteur dominante sort des courbes de station \u00e0 l'\u00e2ge observ\u00e9 (plut\u00f4t qu'une classe extr\u00eame invent\u00e9e).",
    en = "P2 empty on some units: the dominant height falls outside the site-index curves at the observed age (rather than an invented extreme class)."
  ),
  c1_ndvi_sans_age = list(
    fr = "C1 estim\u00e9 \u00e0 partir du NDVI : sans \u00e2ge ni densit\u00e9 r\u00e9els, ni mod\u00e8le de canop\u00e9e LiDAR, le mod\u00e8le allom\u00e9trique ne s'applique pas. Valeur indicative.",
    en = "C1 estimated from the NDVI: without real age and density, nor a LiDAR canopy model, the allometric model does not apply. Indicative value."
  ),
  p3_diametre_seul = list(
    fr = "P3 sur le seul diam\u00e8tre : forme et d\u00e9fauts n'ont pas \u00e9t\u00e9 relev\u00e9s sur le terrain (ils ne sont plus suppos\u00e9s).",
    en = "P3 from diameter only: stem form and defects were not recorded in the field (they are no longer assumed)."
  ),
  p3_diametre_forme = list(
    fr = "P3 sur le diam\u00e8tre et la forme : les d\u00e9fauts n'ont pas \u00e9t\u00e9 relev\u00e9s.",
    en = "P3 from diameter and stem form: defects were not recorded."
  ),
  p3_diametre_defauts = list(
    fr = "P3 sur le diam\u00e8tre et les d\u00e9fauts : la forme n'a pas \u00e9t\u00e9 relev\u00e9e.",
    en = "P3 from diameter and defects: stem form was not recorded."
  ),
  a3_skipped_no_micro = list(fr = "A3 non calcul\u00e9 : le moteur microclimatique n'est pas disponible.",
                             en = "A3 not computed: the microclimate engine is not available."),
  a4_skipped_no_micro = list(fr = "A4 non calcul\u00e9 : le moteur microclimatique n'est pas disponible.",
                             en = "A4 not computed: the microclimate engine is not available."),
  w4_skipped_no_micro = list(fr = "W4 non calcul\u00e9 : le moteur microclimatique n'est pas disponible.",
                             en = "W4 not computed: the microclimate engine is not available."),
  r6_skipped_no_micro = list(fr = "R6 non calcul\u00e9 : le moteur microclimatique n'est pas disponible (reG\u00e9n\u00e9ration).",
                             en = "R6 not computed: the microclimate engine is not available (reGeneration)."),
  t3_skipped_no_sufosat = list(fr = "T3 non calcul\u00e9 : la source des coupes rases choisie (SUFOSAT ou nemetonsar) n'est pas disponible.",
                               en = "T3 not computed: the chosen clear-cut source (SUFOSAT or nemetonsar) is not available."),
  # T2 mesure sur FORMS-T (spec 060) : `forms_t` est la mesure nominale, sans
  # cle (rien a nuancer) ; la lecture du score passe par t2_forms_t_bandeau.
  t2_no_source = list(
    fr = "T2 non calcul\u00e9 : la s\u00e9rie FORMS-T des hauteurs de canop\u00e9e n'est pas disponible pour cette unit\u00e9.",
    en = "T2 not computed: the FORMS-T canopy-height series is not available for this unit."
  ),
  t2_forms_t_bandeau = list(
    fr = "T2 mesur\u00e9 sur la s\u00e9rie FORMS-T %s : de %s \u00e0 %s %% du couvert en perte durable (\u2265 5 m) selon les unit\u00e9s.",
    en = "T2 measured on the FORMS-T series %s: %s to %s %% of the cover in durable loss (\u2265 5 m) across units."
  ),
  t2_croissance_fmt = list(
    fr = "Croissance m\u00e9diane du couvert sans perte : %s m/an (hors score).",
    en = "Median growth of the cover without loss: %s m/yr (not scored)."
  ),
  # T4 vitalite dynamique (spec 068, nemeton >= 2026.11.28) : un statut par
  # cause de NA (`t4_<statut>` ; `calculated` n'a pas de cle, rien a nuancer).
  t4_skipped_no_forms_t = list(
    fr = "T4 non calcul\u00e9 : la s\u00e9rie FORMS-T des hauteurs de canop\u00e9e n'est pas disponible.",
    en = "T4 not computed: the FORMS-T canopy-height series is not available."
  ),
  t4_skipped_no_coverage = list(
    fr = "T4 non calcul\u00e9 : la s\u00e9rie FORMS-T ne couvre pas assez cette unit\u00e9 (moins de 0,5 ha de couvert).",
    en = "T4 not computed: the FORMS-T series does not cover this unit enough (under 0.5 ha of canopy)."
  ),
  t4_skipped_cut = list(
    fr = "T4 non calcul\u00e9 : une coupe a \u00e9t\u00e9 d\u00e9tect\u00e9e sur la p\u00e9riode, ce n'est pas un d\u00e9faut de vitalit\u00e9.",
    en = "T4 not computed: a cut was detected over the period, which is not a vitality defect."
  ),
  t4_skipped_drop = list(
    fr = "T4 non calcul\u00e9 : la hauteur dominante a chut\u00e9 de plus de 3 m d'une ann\u00e9e \u00e0 l'autre (coupe ou perturbation).",
    en = "T4 not computed: the dominant height fell by more than 3 m from one year to the next (cut or disturbance)."
  ),
  t4_skipped_no_essence = list(
    fr = "T4 non calcul\u00e9 : l'essence dominante n'est pas connue en code IFN (ESPAR) pour cette unit\u00e9.",
    en = "T4 not computed: the dominant species is not known as an IFN code (ESPAR) for this unit."
  ),
  t4_skipped_no_analogues = list(
    fr = "T4 non calcul\u00e9 : pas assez de placettes IFN comparables (peuplements de plus de 33 m en particulier).",
    en = "T4 not computed: not enough comparable IFN plots (stands over 33 m in particular)."
  ),
  t4_bandeau_accroissement = list(
    fr = "T4 : accroissement de la hauteur dominante observ\u00e9 %s m / 5 ans, attendu %s m / 5 ans (hauteur dominante %s m, %s placettes analogues).",
    en = "T4: observed dominant-height increment %s m / 5 yr, expected %s m / 5 yr (dominant height %s m, %s analogue plots)."
  ),
  t4_bandeau_intervalle = list(
    fr = "%s \u00e0 %s",
    en = "%s to %s"
  ),
  t4_reference_bfc = list(
    fr = "R\u00e9f\u00e9rence construite en Bourgogne-Franche-Comt\u00e9, climat 2019-2023.",
    en = "Reference built in Bourgogne-Franche-Comt\u00e9, 2019-2023 climate."
  ),
  # Itineraires sylvicoles du plan d'actions (mission 066, specs 065 du coeur) :
  # raisons d'exclusion `itin_r_<code>` (codes fermes du coeur), mentions
  # « poids provisoires » et « catalogue en cours de sourcage ».
  itin_titre = list(
    fr = "Itin\u00e9raires",
    en = "Itineraries"
  ),
  itin_profil_label = list(
    fr = "Profil d'acteur :",
    en = "Actor profile:"
  ),
  itin_poids_provisoires = list(
    fr = "Poids provisoires : les poids des familles de chaque profil sont un point de d\u00e9part (familles prioritaires = 3, les autres = 1), pas une calibration. Le classement est un rang d'effets qualitatifs sourc\u00e9s, pas une mesure.",
    en = "Provisional weights: each profile's family weights are a starting point (priority families = 3, others = 1), not a calibration. The ranking is an order of sourced qualitative effects, not a measurement."
  ),
  itin_catalogue_sourcage = list(
    fr = "Catalogue en cours de sour\u00e7age : %d itin\u00e9raire(s) sur %d n'ont pas encore leurs sources et restent exclus.",
    en = "Catalogue being sourced: %d of %d itineraries do not have their sources yet and stay excluded."
  ),
  itin_don_titre = list(
    fr = "Donn\u00e9es de terrain fournies aux itin\u00e9raires",
    en = "Field data supplied to the itineraries"
  ),
  itin_don_pente = list(
    fr = "Pente moyenne de l'UGF",
    en = "Mean slope of the UGF"
  ),
  itin_don_desserte = list(
    fr = "Distance de desserte",
    en = "Skidding distance"
  ),
  itin_don_protection = list(
    fr = "Aires prot\u00e9g\u00e9es",
    en = "Protected areas"
  ),
  itin_don_fournie = list(
    fr = "fournie",
    en = "supplied"
  ),
  itin_don_fournies = list(
    fr = "fournies",
    en = "supplied"
  ),
  itin_h_essences = list(
    fr = "Essences des UGF",
    en = "UGF species"
  ),
  itin_col_essence = list(
    fr = "Essence",
    en = "Species"
  ),
  itin_col_source = list(
    fr = "Source",
    en = "Source"
  ),
  itin_col_carte = list(
    fr = "Carte des essences",
    en = "Species map"
  ),
  itin_src_bdforet = list(
    fr = "BD For\u00eat",
    en = "BD For\u00eat"
  ),
  itin_src_projet = list(
    fr = "projet",
    en = "project"
  ),
  itin_src_choix = list(
    fr = "choix",
    en = "your choice"
  ),
  itin_src_carte = list(
    fr = "carte confirm\u00e9e",
    en = "confirmed map"
  ),
  itin_ess_compte = list(
    fr = "Essence : %d UGF sur %d",
    en = "Species: %d of %d UGFs"
  ),
  itin_ess_how = list(
    fr = "Choisissez les autres dans \u00ab Essences des UGF \u00bb",
    en = "Choose the others under \"UGF species\""
  ),
  itin_ess_proposee = list(
    fr = "propos\u00e9e par la carte des essences, \u00e0 confirmer",
    en = "suggested by the species map, to be confirmed"
  ),
  itin_ess_accepter = list(
    fr = "Accepter : %s",
    en = "Accept: %s"
  ),
  itin_ess_trancher = list(
    fr = "Trancher",
    en = "Decide"
  ),
  itin_ess_appliquer = list(
    fr = "Appliquer l\u2019essence",
    en = "Apply species"
  ),
  itin_ess_retirer = list(
    fr = "Retirer mon choix",
    en = "Remove my choice"
  ),
  itin_ess_tout = list(
    fr = "Accepter toutes les propositions",
    en = "Accept all suggestions"
  ),
  itin_ess_rien = list(
    fr = "S\u00e9lectionnez au moins une UGF, et une essence pour l\u2019appliquer.",
    en = "Select at least one UGF, and a species to apply it."
  ),
  itin_ess_rien_tout = list(
    fr = "Aucune proposition \u00e0 accepter pour les UGF sans essence.",
    en = "No suggestion to accept for UGFs without a species."
  ),
  itin_ess_echec = list(
    fr = "Le choix n\u2019a pas pu \u00eatre enregistr\u00e9 dans le projet.",
    en = "The choice could not be saved in the project."
  ),
  itin_manque_essence = list(
    fr = "Essence manquante",
    en = "Species missing"
  ),
  itin_manque_P2 = list(
    fr = "Station (P2) manquante",
    en = "Site index (P2) missing"
  ),
  itin_manque_ser = list(
    fr = "Sylvo\u00e9cor\u00e9gion manquante",
    en = "Sylvoecoregion missing"
  ),
  itin_manque_pente = list(
    fr = "Pente manquante",
    en = "Slope missing"
  ),
  itin_manque_desserte = list(
    fr = "Distance de desserte manquante",
    en = "Skidding distance missing"
  ),
  itin_manque_protected_areas = list(
    fr = "Aires prot\u00e9g\u00e9es manquantes",
    en = "Protected areas missing"
  ),
  itin_ess_confirmer = list(
    fr = "Confirmer",
    en = "Confirm"
  ),
  itin_ess_retenu = list(
    fr = "%s%s \u00b7 BD For\u00eat, retenu : %s, \u00e0 confirmer",
    en = "%s%s \u00b7 BD For\u00eat, assumed: %s, to be confirmed"
  ),
  itin_ess_nb_confirmer = list(
    fr = "\u00e0 confirmer : %d",
    en = "to be confirmed: %d"
  ),
  itin_ess_nb_manque = list(
    fr = "manquante : %d",
    en = "missing: %d"
  ),
  itin_src_a_confirmer = list(
    fr = "\u00e0 confirmer",
    en = "to be confirmed"
  ),
  itin_etat_trancher = list(
    fr = "\u00c0 trancher",
    en = "To be decided"
  ),
  itin_r_a_trancher = list(
    fr = "D\u00e9pend de l\u2019essence, \u00e0 confirmer",
    en = "Depends on the species, to be confirmed"
  ),
  itin_d_a_trancher = list(
    fr = "Accept\u00e9 pour : %s",
    en = "Accepted for: %s"
  ),
  itin_cl_arbousier = list(
    fr = "Arbousier",
    en = "Strawberry tree"
  ),
  itin_cl_aulne = list(
    fr = "Aulne",
    en = "Alder"
  ),
  itin_cl_bouleau = list(
    fr = "Bouleau",
    en = "Birch"
  ),
  itin_cl_cedre = list(
    fr = "C\u00e8dre",
    en = "Cedar"
  ),
  itin_cl_charme = list(
    fr = "Charme",
    en = "Hornbeam"
  ),
  itin_cl_chataignier = list(
    fr = "Ch\u00e2taignier",
    en = "Sweet chestnut"
  ),
  itin_cl_chenes_decidus = list(
    fr = "Ch\u00eanes d\u00e9cidus",
    en = "Deciduous oaks"
  ),
  itin_cl_chenes_verts = list(
    fr = "Ch\u00eanes sempervirents",
    en = "Evergreen oaks"
  ),
  itin_cl_douglas = list(
    fr = "Douglas",
    en = "Douglas fir"
  ),
  itin_cl_frene = list(
    fr = "Fr\u00eane",
    en = "Ash"
  ),
  itin_cl_hetre = list(
    fr = "H\u00eatre",
    en = "Beech"
  ),
  itin_cl_meleze = list(
    fr = "M\u00e9l\u00e8ze",
    en = "Larch"
  ),
  itin_cl_peupleraie = list(
    fr = "Peupleraie",
    en = "Poplar plantation"
  ),
  itin_cl_peuplier = list(
    fr = "Peuplier",
    en = "Poplar"
  ),
  itin_cl_pin_crochets = list(
    fr = "Pin \u00e0 crochets ou pin cembro",
    en = "Mountain pine or Swiss stone pine"
  ),
  itin_cl_pin_alep = list(
    fr = "Pin d'Alep",
    en = "Aleppo pine"
  ),
  itin_cl_pin_laricio = list(
    fr = "Pin laricio ou pin noir",
    en = "Corsican or black pine"
  ),
  itin_cl_pin_maritime = list(
    fr = "Pin maritime",
    en = "Maritime pine"
  ),
  itin_cl_pin_sylvestre = list(
    fr = "Pin sylvestre",
    en = "Scots pine"
  ),
  itin_cl_robinier = list(
    fr = "Robinier",
    en = "Black locust"
  ),
  itin_cl_sapin_epicea = list(
    fr = "Sapin ou \u00e9pic\u00e9a",
    en = "Fir or spruce"
  ),
  itin_cl_saule = list(
    fr = "Saule",
    en = "Willow"
  ),
  itin_don_manque = list(
    fr = "manquante (les itin\u00e9raires qui l'exigent restent en \u00ab donn\u00e9e manquante \u00bb)",
    en = "missing (itineraries that require it stay as missing data)"
  ),
  itin_don_how_pente = list(
    fr = "lancez le calcul des indicateurs du projet pour t\u00e9l\u00e9charger le MNT",
    en = "run the project's indicator computation to download the DEM"
  ),
  itin_don_how_desserte = list(
    fr = "lancez le calcul de la vue Desserte (r\u00e9seau existant)",
    en = "run the Road network view (existing network)"
  ),
  itin_don_how_protect = list(
    fr = "lancez le calcul des indicateurs du projet (zonages de B1)",
    en = "run the project's indicator computation (B1 zonings)"
  ),
  itin_aucun_projet = list(
    fr = "Ouvrez un projet pour voir les itin\u00e9raires sylvicoles de ses UGF.",
    en = "Open a project to see the silvicultural itineraries of its UGFs."
  ),
  itin_aucune_ugf = list(
    fr = "Ce projet n'a pas encore d'UGF calcul\u00e9e : calculez les indicateurs pour voir les itin\u00e9raires.",
    en = "This project has no computed UGF yet: compute the indicators to see the itineraries."
  ),
  itin_noyau_absent = list(
    fr = "Le c\u0153ur nemeton install\u00e9 ne propose pas encore les itin\u00e9raires sylvicoles : mettez-le \u00e0 jour.",
    en = "The installed nemeton core does not provide silvicultural itineraries yet: please update it."
  ),
  itin_erreur = list(
    fr = "Les itin\u00e9raires n'ont pas pu \u00eatre calcul\u00e9s pour ce projet.",
    en = "The itineraries could not be computed for this project."
  ),
  itin_aucun_comparable = list(
    fr = "Aucun itin\u00e9raire admissible \u00e0 comparer.",
    en = "No admissible itinerary to compare."
  ),
  itin_h_classement = list(
    fr = "Classement sous le profil choisi",
    en = "Ranking under the chosen profile"
  ),
  itin_h_admissibles = list(
    fr = "Itin\u00e9raires admissibles et exclus, par UGF",
    en = "Admissible and excluded itineraries, per UGF"
  ),
  itin_rang_note = list(
    fr = "Le rang ordonne les itin\u00e9raires d'une UGF (1 = le mieux plac\u00e9). Ce n'est pas une note.",
    en = "The rank orders the itineraries of a UGF (1 = best placed). It is not a score."
  ),
  itin_col_ugf = list(
    fr = "UGF",
    en = "UGF"
  ),
  itin_col_itineraire = list(
    fr = "Itin\u00e9raire",
    en = "Itinerary"
  ),
  itin_col_etat = list(
    fr = "\u00c9tat",
    en = "Status"
  ),
  itin_col_raison = list(
    fr = "Raison",
    en = "Reason"
  ),
  itin_col_rang = list(
    fr = "Rang",
    en = "Rank"
  ),
  itin_col_evaluees = list(
    fr = "Familles \u00e9valu\u00e9es",
    en = "Families assessed"
  ),
  itin_col_gagnantes = list(
    fr = "Familles gagnantes",
    en = "Winning families"
  ),
  itin_col_perdantes = list(
    fr = "Familles perdantes",
    en = "Losing families"
  ),
  itin_col_pareto = list(
    fr = "Front de Pareto",
    en = "Pareto front"
  ),
  itin_etat_adm = list(
    fr = "Admissible",
    en = "Admissible"
  ),
  itin_etat_exclu = list(
    fr = "Exclu",
    en = "Excluded"
  ),
  itin_etat_manque = list(
    fr = "Donn\u00e9e manquante",
    en = "Missing data"
  ),
  itin_oui = list(
    fr = "Oui",
    en = "Yes"
  ),
  itin_non = list(
    fr = "Non",
    en = "No"
  ),
  itin_r_station_insuffisante = list(
    fr = "Station insuffisante pour cet itin\u00e9raire",
    en = "Site quality too low for this itinerary"
  ),
  itin_r_hors_ser = list(
    fr = "Hors des sylvo\u00e9cor\u00e9gions de cet itin\u00e9raire",
    en = "Outside the sylvoecoregions of this itinerary"
  ),
  itin_r_essence_absente = list(
    fr = "Essence de l'UGF absente des essences de l'itin\u00e9raire",
    en = "UGF species not among the itinerary's species"
  ),
  itin_r_pente = list(
    fr = "Pente trop forte pour cet itin\u00e9raire",
    en = "Slope too steep for this itinerary"
  ),
  itin_r_desserte = list(
    fr = "Desserte trop \u00e9loign\u00e9e ou absente",
    en = "Skidding distance too long or no road access"
  ),
  itin_r_statut_protection = list(
    fr = "Statut de protection incompatible",
    en = "Incompatible protection status"
  ),
  itin_r_source_manquante = list(
    fr = "Itin\u00e9raire sans source publi\u00e9e dans le catalogue",
    en = "Itinerary without a published source in the catalogue"
  ),
  itin_r_donnee_manquante = list(
    fr = "Donn\u00e9e manquante pour trancher",
    en = "Data missing to decide"
  ),
  # Noms complets des 15 profils du selecteur des itineraires (mission 068).
  itin_prof_proprietaire_prive = list(
    fr = "Propri\u00e9taire priv\u00e9",
    en = "Private owner"
  ),
  itin_prof_proprietaire_public = list(
    fr = "Propri\u00e9taire public",
    en = "Public owner"
  ),
  itin_prof_gestionnaire_onf = list(
    fr = "Gestionnaire ONF",
    en = "ONF manager"
  ),
  itin_prof_gestionnaire_coop = list(
    fr = "Gestionnaire coop\u00e9rative",
    en = "Cooperative manager"
  ),
  itin_prof_gestionnaire_expert = list(
    fr = "Gestionnaire expert",
    en = "Expert manager"
  ),
  itin_prof_technicien = list(
    fr = "Technicien terrain",
    en = "Field technician"
  ),
  itin_prof_naturaliste = list(
    fr = "Naturaliste",
    en = "Naturalist"
  ),
  itin_prof_elu_local = list(
    fr = "\u00c9lu local",
    en = "Local elected official"
  ),
  itin_prof_elu_regional = list(
    fr = "\u00c9lu r\u00e9gional",
    en = "Regional elected official"
  ),
  itin_prof_chasseur = list(
    fr = "Chasseur",
    en = "Hunter"
  ),
  itin_prof_industrie_bois = list(
    fr = "Industrie bois",
    en = "Timber industry"
  ),
  itin_prof_bucheron = list(
    fr = "B\u00fbcheron / ETF",
    en = "Logger / forest contractor"
  ),
  itin_prof_chercheur = list(
    fr = "Chercheur",
    en = "Researcher"
  ),
  itin_prof_citoyen = list(
    fr = "Citoyen",
    en = "Citizen"
  ),
  itin_prof_investisseur = list(
    fr = "Investisseur",
    en = "Investor"
  ),
  # Detail des exclusions, traduit (mission 068) : valeur observee contre seuil.
  itin_d_p2_min = list(
    fr = "P2 observ\u00e9 : %s, inf\u00e9rieur au seuil minimal de %s.",
    en = "Observed P2: %s, below the minimum threshold of %s."
  ),
  itin_d_p2_max = list(
    fr = "P2 observ\u00e9 : %s, sup\u00e9rieur au seuil maximal de %s.",
    en = "Observed P2: %s, above the maximum threshold of %s."
  ),
  itin_d_ser = list(
    fr = "Sylvo\u00e9cor\u00e9gion de l'UGF : %s ; sylvo\u00e9cor\u00e9gions de l'itin\u00e9raire : %s.",
    en = "UGF sylvoecoregion: %s; itinerary sylvoecoregions: %s."
  ),
  itin_d_essence = list(
    fr = "Essence de l'UGF : %s ; essences de l'itin\u00e9raire : %s.",
    en = "UGF species: %s; itinerary species: %s."
  ),
  itin_d_essence_mot = list(
    fr = "essence",
    en = "species"
  ),
  itin_d_pente = list(
    fr = "Pente observ\u00e9e : %s %%, sup\u00e9rieure au maximum de %s %%.",
    en = "Observed slope: %s %%, above the maximum of %s %%."
  ),
  itin_d_desserte = list(
    fr = "Distance de d\u00e9bardage observ\u00e9e : %s m, sup\u00e9rieure au maximum de %s m.",
    en = "Observed skidding distance: %s m, above the maximum of %s m."
  ),
  itin_d_protection = list(
    fr = "Statuts de protection qui excluent l'itin\u00e9raire : %s.",
    en = "Protection statuses that exclude the itinerary: %s."
  ),
  itin_d_source = list(
    fr = "Itin\u00e9raire encore \u00e0 sourcer dans le catalogue.",
    en = "Itinerary still to be sourced in the catalogue."
  ),
  itin_d_manque = list(
    fr = "Donn\u00e9e manquante : %s.",
    en = "Missing data: %s."
  ),
  itin_q_P2 = list(
    fr = "l'indicateur P2 (station)",
    en = "the P2 indicator (site)"
  ),
  itin_q_ser = list(
    fr = "la sylvo\u00e9cor\u00e9gion",
    en = "the sylvoecoregion"
  ),
  itin_q_essence = list(
    fr = "l'essence",
    en = "the species"
  ),
  itin_q_pente = list(
    fr = "la pente",
    en = "the slope"
  ),
  itin_q_desserte = list(
    fr = "la distance de desserte",
    en = "the skidding distance"
  ),
  itin_q_protected_areas = list(
    fr = "les aires prot\u00e9g\u00e9es",
    en = "the protected areas"
  ),
  itin_prot_rnn = list(
    fr = "R\u00e9serve naturelle nationale",
    en = "National nature reserve"
  ),
  itin_prot_rnr = list(
    fr = "R\u00e9serve naturelle r\u00e9gionale",
    en = "Regional nature reserve"
  ),
  itin_prot_apb = list(
    fr = "Arr\u00eat\u00e9 de protection de biotope",
    en = "Biotope protection order"
  ),
  itin_prot_rb = list(
    fr = "R\u00e9serve biologique",
    en = "Biological reserve"
  ),
  itin_prot_coeur = list(
    fr = "C\u0153ur de parc national",
    en = "National park core zone"
  ),
  itin_prot_natura = list(
    fr = "Natura 2000",
    en = "Natura 2000"
  ),
  itin_r_inconnue = list(
    fr = "Raison d'exclusion non reconnue",
    en = "Unrecognised exclusion reason"
  ),
  # B5 stratification verticale (spec 067, nemeton >= 2026.11.5) : un statut
  # par cause de NA (`b5_skipped_*`), `b5_statut_calculated` pour le cas nominal
  # (legende de l'histogramme : pas de cle `b5_calculated`, qui ferait afficher
  # le bandeau d'un indicateur pourtant calcule).
  b5_skipped_no_lidar = list(
    fr = "B5 non calcul\u00e9 : aucun nuage de points LiDAR n'est disponible pour ce projet.",
    en = "B5 not computed: no LiDAR point cloud is available for this project."
  ),
  b5_skipped_no_coverage = list(
    fr = "B5 non calcul\u00e9 : le nuage de points ne couvre pas cette unit\u00e9.",
    en = "B5 not computed: the point cloud does not cover this unit."
  ),
  b5_skipped_low_density = list(
    fr = "B5 non calcul\u00e9 : trop peu de points LiDAR dans cette unit\u00e9.",
    en = "B5 not computed: too few LiDAR points in this unit."
  ),
  b5_statut_calculated = list(
    fr = "Profil vertical : part des retours LiDAR par strate de hauteur",
    en = "Vertical profile: share of LiDAR returns by height stratum"
  ),
  b5_densite_fmt = list(
    fr = "Densit\u00e9 : %s retours/m\u00b2",
    en = "Density: %s returns/m\u00b2"
  ),
  b5_densite_faible = list(
    fr = "Sous ~10 retours/m\u00b2, les sous-\u00e9tages des peuplements ferm\u00e9s sont sous-estim\u00e9s.",
    en = "Below ~10 returns/m\u00b2, the understorey of closed stands is underestimated."
  ),
  b4_skipped_no_spectral = list(fr = "B4 non calcul\u00e9 : pas de donn\u00e9es spectrales pour la diversit\u00e9 (Sentinel-2).",
                                en = "B4 not computed: no spectral data for diversity (Sentinel-2)."),
  l3_skipped_no_spectral = list(fr = "L3 non calcul\u00e9 : pas de donn\u00e9es spectrales pour la diversit\u00e9 (Sentinel-2).",
                                en = "L3 not computed: no spectral data for diversity (Sentinel-2)."),
  a3_skipped_no_coverage = list(fr = "A3 vide : la source ne couvre pas cette zone.", en = "A3 empty: the source does not cover this area."),
  a4_skipped_no_coverage = list(fr = "A4 vide : la source ne couvre pas cette zone.", en = "A4 empty: the source does not cover this area."),
  w4_skipped_no_coverage = list(fr = "W4 vide : la source ne couvre pas cette zone.", en = "W4 empty: the source does not cover this area."),
  r6_skipped_no_coverage = list(fr = "R6 vide : la source ne couvre pas cette zone.", en = "R6 empty: the source does not cover this area."),
  t3_skipped_no_coverage = list(fr = "T3 vide : la source ne couvre pas cette zone.", en = "T3 empty: the source does not cover this area."),
  b4_skipped_no_coverage = list(fr = "B4 vide : les donn\u00e9es spectrales ne couvrent pas cette zone.", en = "B4 empty: spectral data do not cover this area."),
  l3_skipped_no_coverage = list(fr = "L3 vide : les donn\u00e9es spectrales ne couvrent pas cette zone.", en = "L3 empty: spectral data do not cover this area."),
  projet_ancien_format = list(fr = "Ant\u00e9rieur \u00e0 la 1.0", en = "Pre-1.0 project"),
  projet_ancien_titre = list(fr = "Projet ant\u00e9rieur \u00e0 la version 1.0",
                             en = "Project from before version 1.0"),
  projet_ancien_confirm = list(
    fr = "Ce projet a \u00e9t\u00e9 cr\u00e9\u00e9 avec une version ant\u00e9rieure \u00e0 la 1.0, qui n'est pas reprise : recr\u00e9ez-le avec les m\u00eames parcelles. Voulez-vous supprimer l'ancien dossier d\u00e9finitivement ?",
    en = "This project was created with a version older than 1.0, which is not taken over: recreate it with the same parcels. Do you want to delete the old folder permanently?"
  ),
  lien_profond_invalide = list(
    fr = "Lien : projet ou onglet inconnu, ignor\u00e9.",
    en = "Link: unknown project or tab, ignored."
  ),
  indicator_na_units_fmt = list(
    fr = "UGF concern\u00e9es : %s.",
    en = "Units concerned: %s."
  ),
  indicator_sans_chm = list(
    fr = "Indicateur non calcul\u00e9 : aucun mod\u00e8le de hauteur de canop\u00e9e (CHM) utilisable sur cette emprise (LiDAR HD non encore publi\u00e9, ou sources de repli indisponibles).",
    en = "Indicator not computed: no usable canopy height model (CHM) over this area (LiDAR HD not yet published, or fallback sources unavailable)."
  ),
  indicator_sans_mnt = list(
    fr = "Indicateur non calcul\u00e9 : aucun mod\u00e8le num\u00e9rique de terrain utilisable sur cette emprise.",
    en = "Indicator not computed: no usable digital terrain model over this area."
  ),
  indicator_all_na = list(
    fr = "Indicateur non disponible sur cette emprise.",
    en = "Indicator not available over this area."
  ),
  # Fiche longue d'un indicateur (spec 052). La fiche elle-meme est une vignette
  # du coeur, publiee par pkgdown : seul le libelle du lien vit ici. Les deux
  # cles `langue_*` servent a dire dans quelle langue la fiche est REELLEMENT
  # servie quand elle n'existe pas dans la langue courante - le coeur rend
  # l'autre langue plutot que rien, et l'interface le signale plutot que d'ouvrir
  # du francais sans prevenir.
  indicateur_fiche_ouvrir = list(
    fr = "Ouvrir la fiche d\u00e9taill\u00e9e (nouvel onglet)",
    en = "Open the detailed fact sheet (new tab)"
  ),
  langue_fr = list(fr = "(en fran\u00e7ais)", en = "(in French)"),
  langue_en = list(fr = "(en anglais)", en = "(in English)"),
  # Verdicts d'applicabilite (coeur v0.175.0). Cles stables cote coeur,
  # traduction ici. `%d sur %d` est ajoute par `applicabilite_message()`.
  appl_count_fmt = list(
    fr = "(%d UGF sur %d)",
    en = "(%d of %d units)"
  ),
  r5_appl_eligible_fordead = list(
    fr = "D\u00e9p\u00e9rissement \u00e9valuable par FORDEAD sur ce peuplement.",
    en = "Dieback assessable by FORDEAD on this stand."
  ),
  r5_appl_eligible_fordead_out_of_calibration = list(
    fr = paste0(
      "\u00c9valuable par FORDEAD, mais hors de la zone de validation ONF/DSF ",
      "(Vosges, Jura, Ain, Savoie, Haute-Savoie) : le calcul tourne et le ",
      "signal reste exploitable, seules les classes de confiance sont ",
      "extrapol\u00e9es."
    ),
    en = paste0(
      "Assessable by FORDEAD, but outside the ONF/DSF validation area ",
      "(Vosges, Jura, Ain, Savoie, Haute-Savoie): the computation runs and the ",
      "signal remains usable, only the confidence classes are extrapolated."
    )
  ),
  r5_appl_eligible_reconfort = list(
    fr = "D\u00e9p\u00e9rissement \u00e9valuable par RECONFORT (peuplement feuillu).",
    en = "Dieback assessable by RECONFORT (broadleaf stand)."
  ),
  r5_appl_no_species = list(
    fr = paste0(
      "Essence inconnue sur ce peuplement : ni FORDEAD ni RECONFORT ne peut ",
      "\u00eatre choisi. Renseignez l'essence ou activez la BD For\u00eat."
    ),
    en = paste0(
      "Unknown species on this stand: neither FORDEAD nor RECONFORT can be ",
      "selected. Set the species or enable BD For\u00eat."
    )
  ),
  r5_appl_not_applicable = list(
    fr = "R5 ne s'applique pas \u00e0 ce peuplement \u2014 ce n'est pas une erreur.",
    en = "R5 does not apply to this stand \u2014 this is not an error."
  ),
  r5_appl_error = list(
    fr = "L'applicabilit\u00e9 de R5 n'a pas pu \u00eatre \u00e9valu\u00e9e.",
    en = "R5 applicability could not be assessed."
  ),
  a5_appl_eligible = list(
    fr = "Couverture LST disponible sur l'emprise.",
    en = "LST coverage available over the area."
  ),
  a5_appl_eligible_partial = list(
    fr = "Couverture LST partielle : certaines UGF resteront sans valeur.",
    en = "Partial LST coverage: some units will stay without a value."
  ),
  a5_appl_no_coverage = list(
    fr = paste0(
      "Aucune sc\u00e8ne LST sur cette emprise : Thermocity ne couvre que ",
      "quelques m\u00e9tropoles. A5 restera vide \u2014 ce n'est pas une erreur."
    ),
    en = paste0(
      "No LST scene over this area: Thermocity only covers a few metropolitan ",
      "areas. A5 will stay empty \u2014 this is not an error."
    )
  ),
  a5_appl_no_reference = list(
    fr = paste0(
      "Pas d'anneau de r\u00e9f\u00e9rence exploitable autour des UGF : A5 compare ",
      "la temp\u00e9rature de l'unit\u00e9 \u00e0 son voisinage."
    ),
    en = paste0(
      "No usable reference ring around the units: A5 compares a unit's ",
      "temperature with its surroundings."
    )
  ),
  a5_appl_no_credentials = list(
    fr = "Configurez vos identifiants Theia pour \u00e9valuer la couverture LST.",
    en = "Configure your Theia credentials to assess LST coverage."
  ),
  a5_appl_error = list(
    fr = "L'applicabilit\u00e9 de A5 n'a pas pu \u00eatre \u00e9valu\u00e9e.",
    en = "A5 applicability could not be assessed."
  ),
  # N5, distance a la reference (spec 064) : causes nommees d'un N5 vide
  # (`n5_status`), meme mecanique que `r5_skipped_*` (cle `<code>_<statut>`).
  n5_skipped_no_embedding = list(
    fr = "Aucune signature de mod\u00e8le de fondation fournie : N5 n'a pas pu \u00eatre calcul\u00e9.",
    en = "No foundation-model signature supplied: N5 could not be computed."
  ),
  n5_skipped_no_reference = list(
    fr = "Aucune r\u00e9f\u00e9rence peu perturb\u00e9e disponible sur cette emprise : N5 n'a pas pu \u00eatre calcul\u00e9.",
    en = "No low-disturbance reference available over this area: N5 could not be computed."
  ),
  # Le 15 est celui de `min_reference` du coeur (defaut) ; la cle n est pas
  # formatee par l appelant (`<code>_<statut>`), il est donc ecrit en dur ici.
  n5_skipped_reference_too_small = list(
    fr = "Moins de 15 UGF couvertes par la signature : la r\u00e9f\u00e9rence est trop petite et N5 n'a pas pu \u00eatre calcul\u00e9.",
    en = "Fewer than 15 units covered by the signature: the reference is too small and N5 could not be computed."
  ),
  # N5 : reference relative (mission 299b), `%d` = min_reference lu du coeur.
  n5_reference_foret_ancienne = list(
    fr = "R\u00e9f\u00e9rence relative au massif : les %d UGF au plus fort N1 en for\u00eat ancienne.",
    en = "Reference relative to the massif: the %d units with the highest N1 in ancient forest."
  ),
  n5_reference_massif = list(
    fr = "R\u00e9f\u00e9rence relative au massif : les %d UGF au plus fort N1 du projet.",
    en = "Reference relative to the massif: the %d units with the highest N1 in the project."
  ),
  n5_reference_non_comparable = list(
    fr = "Note non comparable d'un projet \u00e0 l'autre.",
    en = "Score not comparable from one project to another."
  ),
  n5_skipped_no_coverage = list(
    fr = "La signature ne couvre pas ces unit\u00e9s : N5 n'a pas pu \u00eatre calcul\u00e9.",
    en = "The signature does not cover these units: N5 could not be computed."
  ),
  n5_skipped_reference_unusable = list(
    fr = "La couche \u00ab for\u00eat ancienne \u00bb est inutilisable sur cette emprise (g\u00e9om\u00e9trie invalide) : N5 n'a pas pu \u00eatre calcul\u00e9.",
    en = "The \"ancient forest\" layer is unusable over this area (invalid geometry): N5 could not be computed."
  ),
  # N5 calcule : la famille N compte un indicateur de plus que sans embedding.
  n5_calculated = list(
    fr = "N5 est calcul\u00e9 \u00e0 partir d'une signature : la famille N compte un indicateur de plus, son score peut donc diff\u00e9rer d'un calcul fait sans signature.",
    en = "N5 is computed from a signature: the N family counts one more indicator, so its score may differ from a run made without a signature."
  ),
  # B4 / L3 : methode de calcul, affichee a cote de la valeur (spec 064).
  methode_calcul_fmt = list(
    fr = "M\u00e9thode : %s",
    en = "Method: %s"
  ),
  methode_biodivmapr = list(
    fr = "biodivMapR (Sentinel-2)",
    en = "biodivMapR (Sentinel-2)"
  ),
  methode_embedding = list(
    fr = "AlphaEarth (mod\u00e8le de fondation)",
    en = "AlphaEarth (foundation model)"
  ),
  methode_non_comparable = list(
    fr = "Les valeurs issues de m\u00e9thodes diff\u00e9rentes ne se comparent pas entre elles.",
    en = "Values from different methods are not comparable with each other."
  ),
  # Badge NDP augmente : embedding de modele de fondation (`embedding_ml`).
  augmented_embedding_ml_badge = list(
    fr = "Signature ML",
    en = "ML signature"
  ),
  augmented_embedding_ml_tooltip = list(
    fr = "ML = Machine Learning. Une signature de mod\u00e8le de fondation (AlphaEarth, MAESTRO ou ForPT) a \u00e9t\u00e9 fournie : B4, L3 et N5 peuvent \u00eatre calcul\u00e9s \u00e0 partir d'elle. NDP augment\u00e9 par rapport aux donn\u00e9es publiques de base.",
    en = "ML = Machine Learning. A foundation-model signature (AlphaEarth, MAESTRO or ForPT) was supplied: B4, L3 and N5 can be computed from it. Augmented NDP compared to baseline public data."
  ),
  # Causes nommees d'un R5 vide (`r5_status`, spec 008). Meme mecanique que
  # `a5_skipped_no_lst` : la cle est `<code>_<status>`.
  r5_skipped_no_fordead = list(
    fr = paste0(
      "Aucun diagnostic FORDEAD disponible : lancez-le depuis l'onglet Suivi ",
      "sanitaire, ou rattachez une zone de suivi \u00e0 ce projet."
    ),
    en = paste0(
      "No FORDEAD diagnosis available: run one from the Health monitoring tab, ",
      "or attach a monitoring zone to this project."
    )
  ),
  r5_skipped_no_reconfort = list(
    fr = paste0(
      "Aucune alerte RECONFORT sur cette emprise : le d\u00e9p\u00e9rissement des ",
      "feuillus n'a pas pu \u00eatre \u00e9valu\u00e9."
    ),
    en = paste0(
      "No RECONFORT alert over this area: broadleaf dieback could not be ",
      "assessed."
    )
  ),
  r5_skipped_no_method = list(
    fr = paste0(
      "Ni FORDEAD ni RECONFORT ne s'appliquent \u00e0 ce peuplement : R5 reste ",
      "vide, ce n'est pas une erreur."
    ),
    en = paste0(
      "Neither FORDEAD nor RECONFORT applies to this stand: R5 stays empty, ",
      "this is not an error."
    )
  ),
  project_date = list(fr = "Date de cr\u00e9ation", en = "Creation date"),
  project_path_label = list(fr = "R\u00e9pertoire de sauvegarde", en = "Storage directory"),
  created_at = list(fr = "Cr\u00e9\u00e9 le", en = "Created on"),
  auto_generated = list(fr = "G\u00e9n\u00e9r\u00e9 automatiquement", en = "Auto-generated"),
  create_project = list(fr = "Cr\u00e9er le projet", en = "Create project"),
  update_project = list(fr = "Mettre \u00e0 jour", en = "Update"),
  project_updated = list(fr = "Projet mis \u00e0 jour", en = "Project updated"),
  field_required = list(fr = "Ce champ est obligatoire", en = "This field is required"),
  max_chars = list(fr = "Maximum", en = "Maximum"),
  characters = list(fr = "caract\u00e8res", en = "characters"),
  name_required = list(fr = "Le nom du projet est obligatoire", en = "Project name is required"),
  name_too_long = list(fr = "Le nom ne doit pas d\u00e9passer 100 caract\u00e8res", en = "Name must not exceed 100 characters"),
  description_too_long = list(fr = "La description ne doit pas d\u00e9passer 500 caract\u00e8res", en = "Description must not exceed 500 characters"),
  owner_too_long = list(fr = "Le propri\u00e9taire ne doit pas d\u00e9passer 100 caract\u00e8res", en = "Owner must not exceed 100 characters"),
  no_parcels_selected = list(fr = "Veuillez s\u00e9lectionner au moins une parcelle", en = "Please select at least one parcel"),
  project_created = list(fr = "Projet cr\u00e9\u00e9", en = "Project created"),
  project_loading = list(fr = "Chargement du projet", en = "Loading project"),
  project_loaded = list(fr = "Projet charg\u00e9", en = "Project loaded"),
  project_not_found = list(fr = "Projet non trouv\u00e9", en = "Project not found"),
  project_deleted = list(fr = "Projet supprim\u00e9", en = "Project deleted"),

  # Recent projects
  recent_projects = list(fr = "Projets r\u00e9cents", en = "Recent projects"),
  no_recent_projects = list(fr = "Aucun projet r\u00e9cent", en = "No recent projects"),

  # Project status
  status_draft = list(fr = "Brouillon", en = "Draft"),
  status_downloading = list(fr = "T\u00e9l\u00e9chargement", en = "Downloading"),
  status_computing = list(fr = "Calcul en cours", en = "Computing"),
  status_completed = list(fr = "Termin\u00e9", en = "Completed"),
  status_error = list(fr = "Erreur", en = "Error"),
  status_unknown = list(fr = "Inconnu", en = "Unknown"),
  active = list(fr = "Actif", en = "Active"),
  corrupted = list(fr = "Corrompu", en = "Corrupted"),

  # Delete corrupted projects
  delete_corrupted_project = list(fr = "Supprimer le projet corrompu", en = "Delete corrupted project"),
  delete_corrupted_confirm = list(
    fr = "Ce projet est corrompu et ne peut pas \u00eatre ouvert. Voulez-vous le supprimer d\u00e9finitivement ?",
    en = "This project is corrupted and cannot be opened. Do you want to delete it permanently?"
  ),

  # Parcels
  parcel = list(fr = "parcelle", en = "parcel"),
  parcels = list(fr = "parcelles", en = "parcels"),
  created = list(fr = "Cr\u00e9\u00e9", en = "Created"),
  parcels_loaded = list(fr = "parcelles charg\u00e9es", en = "parcels loaded"),
  error_loading_parcels = list(fr = "Erreur chargement parcelles", en = "Error loading parcels"),

  # General
  error = list(fr = "Erreur", en = "Error"),

  # ============================================================
  # Computation
  # ============================================================
  augmented_height_lidar_badge = list(
    fr = "Hauteur LiDAR HD",
    en = "LiDAR HD height"
  ),
  augmented_height_lidar_tooltip = list(
    fr = "Les indicateurs de hauteur (P1, P2, C1, B2, R2) ont \u00e9t\u00e9 calcul\u00e9s \u00e0 partir du Mod\u00e8le Num\u00e9rique de Hauteur LiDAR HD (IGN, campagne a\u00e9rienne nationale). Mesure directe (pr\u00e9cision nominale ~0.5 m), pas de pr\u00e9diction ML. NDP 2.",
    en = "Height indicators (P1, P2, C1, B2, R2) were computed from the IGN LiDAR HD Canopy Height Model (national airborne campaign). Direct measurement (~0.5 m nominal accuracy), not an ML prediction. NDP 2."
  ),
  augmented_height_ml_badge = list(
    fr = "Hauteur ML",
    en = "ML height"
  ),
  augmented_height_ml_tooltip = list(
    fr = "ML = Machine Learning (apprentissage automatique). Les indicateurs de hauteur (P1, P2, C1, B2, R2) ont \u00e9t\u00e9 calcul\u00e9s \u00e0 partir d'un mod\u00e8le num\u00e9rique de hauteur de canop\u00e9e (CHM) pr\u00e9dit par apprentissage automatique (Open-Canopy, sur image satellite). NDP augment\u00e9 par rapport aux donn\u00e9es publiques de base.",
    en = "ML = Machine Learning. Height indicators (P1, P2, C1, B2, R2) were computed from a Canopy Height Model predicted by machine learning (Open-Canopy, from satellite imagery). Augmented NDP compared to baseline public data."
  ),
  augmented_inventory_ml_badge = list(
    fr = "Inventaire ML",
    en = "ML inventory"
  ),
  augmented_inventory_ml_tooltip = list(
    fr = "ML = Machine Learning (apprentissage automatique). Les indicateurs d'inventaire dendrom\u00e9trique (P1 volume, P3 qualit\u00e9, E1 bois-\u00e9nergie) ont \u00e9t\u00e9 calcul\u00e9s \u00e0 partir d'un diam\u00e8tre moyen (D_g) et d'une densit\u00e9 (tiges/ha) estim\u00e9s depuis le CHM par self-thinning de Charru 2012 (NDP 1 synth\u00e9tique). Moins fiable qu'un inventaire terrain (\u00b120-25 %) ; \u00e0 valider sur placette pour un usage d\u00e9cisionnel.",
    en = "ML = Machine Learning. Dendrometric inventory indicators (P1 volume, P3 quality, E1 fuelwood) were estimated from a quadratic mean diameter (D_g) and stand density (stems/ha) derived from the CHM via the Charru 2012 self-thinning law (synthetic NDP 1). Less reliable than a terrain inventory (\u00b120-25 %); validate on plots before operational use."
  ),
  parcels_count = list(fr = "Nombre de parcelles", en = "Number of parcels"),
  computing = list(fr = "Calcul en cours...", en = "Computing..."),
  computing_indicator = list(
    fr = "Calcul de l'indicateur {indicator}...",
    en = "Computing indicator {indicator}..."
  ),
  computation_complete = list(fr = "Calculs termin\u00e9s", en = "Calculations complete"),
  computation_cancelled = list(fr = "Calculs annul\u00e9s", en = "Calculations cancelled"),
  recomputing = list(fr = "Relance du calcul en cours\u2026", en = "Restarting computation\u2026"),
  computation_error = list(fr = "Erreur lors du calcul", en = "Computation error"),

  # Progress module
  progress_overall = list(fr = "Progression globale", en = "Overall progress"),
  completed = list(fr = "termin\u00e9s", en = "completed"),
  failed = list(fr = "\u00e9chou\u00e9s", en = "failed"),
  pending = list(fr = "en attente", en = "pending"),
  phase_init = list(fr = "Initialisation...", en = "Initializing..."),
  phase_downloading = list(fr = "T\u00e9l\u00e9chargement des donn\u00e9es...", en = "Downloading data..."),
  phase_computing = list(fr = "Calcul des indicateurs...", en = "Computing indicators..."),
  phase_complete = list(fr = "Termin\u00e9", en = "Complete"),
  task_initializing = list(fr = "Initialisation des calculs\u2026",
                            en = "Initializing computation\u2026"),
  task_download_start = list(fr = "D\u00e9marrage du t\u00e9l\u00e9chargement", en = "Starting download"),
  task_compute_start = list(fr = "D\u00e9marrage des calculs", en = "Starting calculations"),
  task_complete = list(fr = "Traitement termin\u00e9", en = "Processing complete"),
  task_error = list(fr = "Erreur de traitement", en = "Processing error"),
  compute_error_fmt = list(fr = "Erreur de calcul : %s", en = "Computation error: %s"),
  compute_error_oom = list(
    fr = paste0(
      "Le calcul a <strong>d\u00e9pass\u00e9 son plafond m\u00e9moire</strong> et son ",
      "processus a \u00e9t\u00e9 tu\u00e9. La session, elle, est intacte \u2014 c'est ce ",
      "que le plafond prot\u00e8ge. Relever <code>NEMETON_MEMORY_MAX</code> ",
      "(accepte <code>none</code>) ou calculer sur une emprise plus petite."
    ),
    en = paste0(
      "The computation <strong>exceeded its memory ceiling</strong> and its ",
      "process was killed. The session itself is intact \u2014 that is what the ",
      "ceiling protects. Raise <code>NEMETON_MEMORY_MAX</code> ",
      "(accepts <code>none</code>) or compute on a smaller extent."
    )
  ),
  compute_error_killed = list(
    fr = paste0(
      "Le processus de calcul a \u00e9t\u00e9 tu\u00e9, sans que la cause ait pu ",
      "\u00eatre \u00e9tablie ; le <strong>plafond m\u00e9moire</strong> en est la cause ",
      "habituelle. La session, elle, est intacte. Relever ",
      "<code>NEMETON_MEMORY_MAX</code> (accepte <code>none</code>) ou calculer ",
      "sur une emprise plus petite."
    ),
    en = paste0(
      "The computation process was killed, without the cause being established; ",
      "the <strong>memory ceiling</strong> is the usual one. The session itself ",
      "is intact. Raise <code>NEMETON_MEMORY_MAX</code> (accepts ",
      "<code>none</code>) or compute on a smaller extent."
    )
  ),
  compute_error_ceiling_fmt = list(
    fr = "Plafond en vigueur : <code>%s</code>.",
    en = "Ceiling in force: <code>%s</code>."
  ),
  task_resuming = list(fr = "Reprise des calculs...", en = "Resuming calculations..."),
  task_spectral_diversity = list(fr = "Diversit\u00e9 spectrale (B4/L3) : analyse biodivMapR sur Sentinel-2...", en = "Spectral diversity (B4/L3): biodivMapR analysis on Sentinel-2..."),
  elapsed_time = list(fr = "Temps \u00e9coul\u00e9", en = "Elapsed time"),
  errors_title = list(fr = "Erreurs rencontr\u00e9es :", en = "Errors encountered:"),
  computation_summary = list(
    fr = "%d indicateur(s) calcul\u00e9(s) sur %d",
    en = "%d indicator(s) computed out of %d"
  ),
  computation_duration = list(
    fr = "Dur\u00e9e du calcul : %s",
    en = "Computation time: %s"
  ),
  computation_failed = list(
    fr = "%d en \u00e9chec",
    en = "%d failed"
  ),
  unknown_error = list(fr = "Erreur inconnue", en = "Unknown error"),
  and_n_more_errors = list(fr = "Et %d autre(s) erreur(s)...", en = "And %d more error(s)..."),
  view_results = list(fr = "Voir les r\u00e9sultats", en = "View results"),
  computation_error_relancer = list(
    fr = "Pour reprendre, relancez \u00ab %s \u00bb : les \u00e9tapes d\u00e9j\u00e0 faites et \u00e0 jour ne sont pas refaites.",
    en = "To resume, run \u00ab %s \u00bb again: steps already done and up to date are not redone."
  ),
  resuming_computation = list(
    fr = "Reprise du calcul - %d indicateur(s) d\u00e9j\u00e0 calcul\u00e9(s)",
    en = "Resuming computation - %d indicator(s) already computed"
  ),
  skipped_indicators = list(
    fr = "%d indicateur(s) saut\u00e9(s) (d\u00e9j\u00e0 calcul\u00e9s)",
    en = "%d indicator(s) skipped (already computed)"
  ),
  indicator_column = list(fr = "Indicateur", en = "Indicator"),
  status_column = list(fr = "Statut", en = "Status"),
  status_ok = list(fr = "Calcul\u00e9", en = "Computed"),
  status_not_computed = list(fr = "Non calcul\u00e9", en = "Not computed"),

  # ============================================================
  # Synthesis
  # ============================================================
  synthesis_title = list(fr = "Synth\u00e8se du projet", en = "Project Synthesis"),
  synthese_sous_projet = list(fr = "Synth\u00e8se du projet", en = "Project summary"),
  radar_title = list(fr = "Radar des 12 familles", en = "12 Families Radar"),
  radar_tip_title = list(
    fr = "LIRE LE RADAR N\u00c9M\u00c9TON",
    en = "READING THE N\u00c9M\u00c9TON RADAR"
  ),
  radar_tip_subtitle = list(
    fr = "Une boussole foresti\u00e8re, pas un classement",
    en = "A forest compass, not a ranking"
  ),
  radar_tip_intro = list(
    fr = paste0(
      "Le graphique radar N\u00e9m\u00e9ton repr\u00e9sente les ",
      "<strong>12 familles d\u2019indicateurs forestiers</strong>, ",
      "chacune exprim\u00e9e sur une \u00e9chelle de 0 \u00e0 100. Mais cette ",
      "repr\u00e9sentation ne doit pas \u00eatre lue comme un bulletin de notes."
    ),
    en = paste0(
      "The N\u00e9m\u00e9ton radar chart represents the ",
      "<strong>12 families of forest indicators</strong>, ",
      "each expressed on a scale from 0 to 100. But this representation ",
      "should not be read as a report card."
    )
  ),
  radar_tip_not_title = list(
    fr = "Ce que le radar ne dit pas",
    en = "What the radar does NOT say"
  ),
  radar_tip_not_text = list(
    fr = paste0(
      "Qu\u2019une for\u00eat \u00e0 75 est \u00ab meilleure \u00bb qu\u2019une for\u00eat \u00e0 45 sur un ",
      "indicateur donn\u00e9. Deux for\u00eats aux contextes diff\u00e9rents \u2014 essence, ",
      "sol, climat, altitude, histoire sylvicole \u2014 ne peuvent pas \u00eatre ",
      "compar\u00e9es sur la seule base de ces valeurs num\u00e9riques. Un score de ",
      "40 en diversit\u00e9 structurale dans une ch\u00eanaie de plaine et un score ",
      "de 80 dans une h\u00eatraie de montagne ne racontent pas la m\u00eame histoire."
    ),
    en = paste0(
      "That a forest scoring 75 is \u2018better\u2019 than one scoring 45 on a given ",
      "indicator. Two forests with different contexts \u2014 species, soil, climate, ",
      "altitude, silvicultural history \u2014 cannot be compared solely on these ",
      "numerical values."
    )
  ),
  radar_tip_yes_title = list(
    fr = "Ce que le radar dit",
    en = "What the radar DOES say"
  ),
  radar_tip_yes_text = list(
    fr = paste0(
      "Il r\u00e9v\u00e8le le <strong>profil</strong> d\u2019une for\u00eat, sa physionomie ",
      "syst\u00e9mique. Comme une <strong>rose des vents</strong>, il indique des ",
      "directions \u2014 les axes vers lesquels la for\u00eat \u00ab tire \u00bb, ceux o\u00f9 elle ",
      "semble en retrait. La <strong>forme du polygone</strong> qui se dessine ",
      "est plus parlante que chaque valeur prise isol\u00e9ment."
    ),
    en = paste0(
      "It reveals a forest\u2019s <strong>profile</strong>, its systemic physiognomy. ",
      "Like a <strong>compass rose</strong>, it shows directions \u2014 the axes toward ",
      "which the forest \u2018pulls\u2019, those where it seems to retreat. The ",
      "<strong>shape of the polygon</strong> is more meaningful than any single value."
    )
  ),
  radar_tip_how_title = list(
    fr = "Comment l\u2019utiliser",
    en = "How to use it"
  ),
  radar_tip_how_text = list(
    fr = paste0(
      "L\u2019int\u00e9r\u00eat du radar est <strong>diachronique</strong> plut\u00f4t que ",
      "comparatif : c\u2019est en observant l\u2019\u00e9volution du profil d\u2019une m\u00eame ",
      "for\u00eat dans le temps qu\u2019il prend tout son sens. D\u2019un passage \u00e0 ",
      "l\u2019autre, le polygone se d\u00e9forme, se r\u00e9\u00e9quilibre, se d\u00e9ploie \u2014 ",
      "et c\u2019est cette <strong>trajectoire</strong> qui guide le forestier ",
      "dans ses choix de gestion patrimoniale."
    ),
    en = paste0(
      "The radar\u2019s value is <strong>diachronic</strong> rather than comparative: ",
      "it is by observing the evolution of the same forest\u2019s profile over time ",
      "that it becomes most meaningful. From one survey to the next, the polygon ",
      "shifts, rebalances, expands \u2014 and this <strong>trajectory</strong> guides ",
      "the forester in heritage management choices."
    )
  ),
  radar_tip_conclusion = list(
    fr = paste0(
      "Le radar N\u00e9m\u00e9ton ne mesure pas la \u00ab qualit\u00e9 \u00bb d\u2019une for\u00eat sur ",
      "une \u00e9chelle universelle. Il en dessine le temp\u00e9rament, et offre au ",
      "gestionnaire une boussole pour accompagner la for\u00eat dans sa direction."
    ),
    en = paste0(
      "The N\u00e9m\u00e9ton radar does not measure a forest\u2019s \u2018quality\u2019 on a ",
      "universal scale. It sketches its temperament, offering the manager ",
      "a compass to accompany the forest in its direction."
    )
  ),
  score_tip_title = list(
    fr = "LIRE L\u2019INDICE G\u00c9N\u00c9RAL N\u00c9M\u00c9TON",
    en = "READING THE N\u00c9M\u00c9TON GENERAL INDEX"
  ),
  score_tip_subtitle = list(
    fr = "Un rep\u00e8re, pas une note",
    en = "A benchmark, not a grade"
  ),
  score_tip_intro = list(
    fr = paste0(
      "L\u2019indice g\u00e9n\u00e9ral N\u00e9m\u00e9ton synth\u00e9tise les 12 familles d\u2019indicateurs ",
      "en une valeur unique sur 100. Il repr\u00e9sente la <strong>moyenne ",
      "pond\u00e9r\u00e9e</strong> de l\u2019ensemble des axes du radar. Mais cette valeur ",
      "appelle une lecture prudente."
    ),
    en = paste0(
      "The N\u00e9m\u00e9ton general index synthesises the 12 indicator families into ",
      "a single value out of 100. It represents the <strong>weighted mean</strong> ",
      "of all radar axes. But this value calls for a cautious reading."
    )
  ),
  score_tip_not_title = list(
    fr = "Ce que l\u2019indice ne dit pas",
    en = "What the index does NOT say"
  ),
  score_tip_not_text = list(
    fr = paste0(
      "Qu\u2019une for\u00eat \u00e0 65 est en meilleure sant\u00e9 qu\u2019une for\u00eat \u00e0 41. ",
      "Deux for\u00eats de contextes diff\u00e9rents \u2014 essences, sols, climat, altitude, ",
      "historique de gestion \u2014 peuvent afficher des indices tr\u00e8s diff\u00e9rents ",
      "tout en \u00e9tant chacune dans un \u00e9tat coh\u00e9rent avec leur milieu. ",
      "<strong>L\u2019indice n\u2019est pas un outil de classement entre for\u00eats.</strong>"
    ),
    en = paste0(
      "That a forest at 65 is healthier than one at 41. Two forests with ",
      "different contexts \u2014 species, soils, climate, altitude, management ",
      "history \u2014 may display very different indices while each being in a ",
      "state consistent with their environment. ",
      "<strong>The index is not a tool for ranking forests.</strong>"
    )
  ),
  score_tip_yes_title = list(
    fr = "Ce que l\u2019indice dit",
    en = "What the index DOES say"
  ),
  score_tip_yes_text = list(
    fr = paste0(
      "Il donne un <strong>rep\u00e8re synth\u00e9tique</strong> de la situation d\u2019une ",
      "for\u00eat \u00e0 un instant donn\u00e9. C\u2019est un <strong>point de d\u00e9part</strong> qui ",
      "invite \u00e0 regarder le d\u00e9tail du radar pour comprendre quels axes tirent ",
      "la valeur vers le haut ou vers le bas. Seul, il est un signal ; ",
      "associ\u00e9 au radar, il devient une information."
    ),
    en = paste0(
      "It provides a <strong>synthetic benchmark</strong> of a forest\u2019s situation ",
      "at a given point in time. It is a <strong>starting point</strong> that invites ",
      "looking at the radar detail to understand which axes pull the value up or ",
      "down. Alone, it is a signal; combined with the radar, it becomes information."
    )
  ),
  score_tip_how_title = list(
    fr = "Comment l\u2019utiliser",
    en = "How to use it"
  ),
  score_tip_how_text = list(
    fr = paste0(
      "La vraie puissance de l\u2019indice g\u00e9n\u00e9ral est <strong>diachronique</strong> : ",
      "c\u2019est en suivant son \u00e9volution pour une m\u00eame for\u00eat au fil du temps qu\u2019il ",
      "prend tout son sens. Un indice qui passe de 41 \u00e0 52 en cinq ans signale ",
      "une dynamique positive. Un indice stable peut refl\u00e9ter un \u00e9quilibre ",
      "atteint \u2014 ou une stagnation qu\u2019il convient d\u2019interroger en consultant ",
      "le d\u00e9tail des 12 familles."
    ),
    en = paste0(
      "The true power of the general index is <strong>diachronic</strong>: it is by ",
      "tracking its evolution for the same forest over time that it becomes most ",
      "meaningful. An index rising from 41 to 52 in five years signals a positive ",
      "dynamic. A stable index may reflect an achieved balance \u2014 or a stagnation ",
      "worth investigating by consulting the detail of the 12 families."
    )
  ),
  score_tip_conclusion = list(
    fr = paste0(
      "L\u2019indice g\u00e9n\u00e9ral N\u00e9m\u00e9ton est un thermom\u00e8tre, pas un diagnostic. ",
      "Il indique une temp\u00e9rature ; c\u2019est le radar qui r\u00e9v\u00e8le o\u00f9 se situe ",
      "la fi\u00e8vre ou la vitalit\u00e9."
    ),
    en = paste0(
      "The N\u00e9m\u00e9ton general index is a thermometer, not a diagnosis. ",
      "It indicates a temperature; it is the radar that reveals where the ",
      "fever or vitality lies."
    )
  ),
  score_tip_index_label = list(
    fr = "Indice g\u00e9n\u00e9ral N\u00e9m\u00e9ton",
    en = "N\u00e9m\u00e9ton General Index"
  ),
  summary_table_title = list(fr = "R\u00e9capitulatif par famille", en = "Summary by Family"),
  summary_tip_title = list(
    fr = "Les 12 dimensions de N\u00e9m\u00e9ton",
    en = "The 12 dimensions of N\u00e9m\u00e9ton"
  ),
  summary_tip_subtitle = list(
    fr = "Traduire la for\u00eat en signes \u2014 Chapitre 17",
    en = "Translating the forest into signs \u2014 Chapter 17"
  ),
  summary_tip_intro = list(
    fr = paste0(
      "Les 12 dimensions organisent la complexit\u00e9 de la for\u00eat sans la mutiler. ",
      "Elles se r\u00e9partissent en trois cercles autour du triangle <b>Produire \u2013 Prot\u00e9ger \u2013 Partager</b>."
    ),
    en = paste0(
      "The 12 dimensions organize the complexity of the forest without diminishing it. ",
      "They are arranged in three circles around the triangle <b>Produce \u2013 Protect \u2013 Share</b>."
    )
  ),
  summary_tip_base_title = list(
    fr = "Carr\u00e9 de base : C, B, W, A",
    en = "Core square: C, B, W, A"
  ),
  summary_tip_base_text = list(
    fr = "<b>C</b>arbone \u00b7 <b>B</b>iodiversit\u00e9 \u00b7 <b>W</b>ater (eau) \u00b7 <b>A</b>ir (microclimat)",
    en = "<b>C</b>arbon \u00b7 <b>B</b>iodiversity \u00b7 <b>W</b>ater \u00b7 <b>A</b>ir (microclimate)"
  ),
  summary_tip_support_title = list(
    fr = "Supports du vivant : F, L, T, R",
    en = "Life supports: F, L, T, R"
  ),
  summary_tip_support_text = list(
    fr = "<b>F</b>ertilit\u00e9 des sols \u00b7 <b>L</b>andscape (paysage) \u00b7 <b>T</b>rame \u00e9cologique \u00b7 <b>R</b>\u00e9silience",
    en = "<b>F</b>ertility \u00b7 <b>L</b>andscape \u00b7 Ecological <b>T</b>rame \u00b7 <b>R</b>esilience"
  ),
  summary_tip_human_title = list(
    fr = "Dimensions humaines : S, P, E, N",
    en = "Human dimensions: S, P, E, N"
  ),
  summary_tip_human_text = list(
    fr = "<b>S</b>ant\u00e9 \u00b7 <b>P</b>atrimoine \u00b7 <b>E</b>ducation \u00b7 <b>N</b>uit",
    en = "<b>S</b>(health) \u00b7 <b>P</b>atrimony \u00b7 <b>E</b>ducation \u00b7 <b>N</b>ight"
  ),
  summary_tip_acrostic_title = list(
    fr = "L'acrostiche VIVREENFORET",
    en = "The VIVREENFORET acrostic"
  ),
  summary_tip_acrostic = list(
    fr = paste0(
      "<b>V</b> comme <i>Vaporeuse</i> : la brume qui s'\u00e9l\u00e8ve au petit matin<br>",
      "<b>I</b> comme <i>Infiltrante</i> : l'eau qui dispara\u00eet nourrissant les nappes<br>",
      "<b>V</b> comme <i>Vivante</i> : bact\u00e9ries, champignons, insectes que nul inventaire ne pourra \u00e9puiser<br>",
      "<b>R</b> comme <i>Racinaire</i> : le r\u00e9seau souterrain qui tient la pente et \u00e9change<br>",
      "<b>E</b> comme <i>\u00c9ponge</i> : absorber les chocs, les pluies, les vents, les exc\u00e8s<br>",
      "<b>E</b> comme <i>\u00c9missive</i> : oxyg\u00e8ne, odeurs de r\u00e9sine, particules qui ensemencent les nuages<br>",
      "<b>N</b> comme <i>Nocturne</i> : le ciel qui r\u00e9appara\u00eet entre les cimes<br>",
      "<b>F</b> comme <i>Foresti\u00e8re</i> : ce sentiment d'\u00eatre \u00ab en for\u00eat \u00bb, entour\u00e9, prot\u00e9g\u00e9<br>",
      "<b>O</b> comme <i>Oscillante</i> : les cycles, les chablis, les renaissances<br>",
      "<b>R</b> comme <i>R\u00e9sonnante</i> : la for\u00eat r\u00e9pond \u00e0 ce qu'on lui fait<br>",
      "<b>E</b> comme <i>\u00c9toil\u00e9e</i> : chaque feuille capte une lumi\u00e8re venue de l'infini<br>",
      "<b>T</b> comme <i>Tellurique</i> : l'ancrage dans la roche et le sol profond"
    ),
    en = paste0(
      "<b>V</b> for <i>Vaporous</i>: the mist rising at dawn as the soil returns moisture to the air<br>",
      "<b>I</b> for <i>Infiltrating</i>: water silently seeping down to feed invisible aquifers<br>",
      "<b>V</b> for <i>Vivid</i>: bacteria, fungi, insects that no inventory can exhaust<br>",
      "<b>R</b> for <i>Root-bound</i>: the underground network holding slopes, exchanging<br>",
      "<b>E</b> for <i>absorbEnt</i>: absorbing shocks, rains, winds, excesses<br>",
      "<b>E</b> for <i>Emissive</i>: oxygen, resin scents, particles seeding the clouds<br>",
      "<b>N</b> for <i>Nocturnal</i>: the sky reappearing between canopy tops<br>",
      "<b>F</b> for <i>Forested</i>: the simple feeling of being 'in the forest', surrounded<br>",
      "<b>O</b> for <i>Oscillating</i>: cycles, windthrows, rebirths<br>",
      "<b>R</b> for <i>Resonant</i>: the forest responds to what we do to it<br>",
      "<b>E</b> for <i>starlit (Etoil\u00e9e)</i>: each leaf captures light from infinitely far<br>",
      "<b>T</b> for <i>Telluric</i>: anchored in rock and deep soil"
    )
  ),
  summary_tip_conclusion = list(
    fr = "Un contrepoint po\u00e9tique \u00e0 la rigueur de la m\u00e9thode : derri\u00e8re chaque score, il y a une for\u00eat vaporeuse, infiltrante, vivante, racinaire, \u00e9ponge, \u00e9missive, nocturne, foresti\u00e8re, oscillante, r\u00e9sonnante, \u00e9toil\u00e9e, tellurique.",
    en = "A poetic counterpoint to the rigor of the method: behind each score lies a vaporous, infiltrating, vivid, root-bound, absorbent, emissive, nocturnal, forested, oscillating, resonant, starlit, telluric forest."
  ),
  download_pdf = list(fr = "T\u00e9l\u00e9charger le rapport PDF", en = "Download PDF Report"),
  download_gpkg = list(fr = "T\u00e9l\u00e9charger le GeoPackage", en = "Download GeoPackage"),
  generating_pdf = list(fr = "G\u00e9n\u00e9ration du rapport PDF...", en = "Generating PDF report..."),
  pdf_generated = list(fr = "Rapport PDF g\u00e9n\u00e9r\u00e9 avec succ\u00e8s", en = "PDF report generated successfully"),
  owner = list(fr = "Propri\u00e9taire", en = "Owner"),
  global_score = list(fr = "Score global", en = "Global Score"),
  no_project = list(fr = "Aucun projet charg\u00e9", en = "No project loaded"),
  no_data = list(fr = "Pas de donn\u00e9es", en = "No data"),

  # ============================================================
  # Indicator Families
  # ============================================================
  famille_carbone = list(fr = "Carbone & Vitalit\u00e9", en = "Carbon & Vitality"),
  famille_biodiversite = list(fr = "Biodiversit\u00e9", en = "Biodiversity"),
  famille_eau = list(fr = "Eau", en = "Water"),
  famille_air = list(fr = "Air & Microclimat", en = "Air & Microclimate"),
  famille_sol = list(fr = "Fertilit\u00e9 des Sols", en = "Soil Fertility"),
  famille_paysage = list(fr = "Paysage", en = "Landscape"),
  famille_temporel = list(fr = "Dynamique Temporelle", en = "Temporal Dynamics"),
  famille_risque = list(fr = "Risques & R\u00e9silience", en = "Risks & Resilience"),
  # Sens de lecture de la colonne Score du tableau de synthese. Ecrit sous le
  # tableau, pas dans un " i " : c'est la cle de lecture des douze lignes, pas
  # une precision facultative.
  #
  # Il devient indispensable depuis que R1-R4 sont inverses a la normalisation
  # (spec 048, nemeton 0.181.0). " Risques & Resilience " avec un score eleve
  # se lit spontanement " beaucoup de risque " ; c'est l'inverse. Le nom de la
  # famille vient du coeur et reste juste dans l'onglet Famille, ou l'on voit
  # les grandeurs BRUTES (R1 = 100 = fort risque incendie). Ici on compare des
  # scores, la-bas on examine des mesures - d'ou cette note plutot qu'un
  # renommage qui aurait rendu l'onglet Famille faux a son tour.
  summary_score_direction = list(
    fr = paste0(
      "Score : plus il est \u00e9lev\u00e9, plus la situation est favorable ",
      "\u2014 pour les douze familles. La famille R comprise : un score haut ",
      "y signifie une bonne r\u00e9silience, donc peu de risque."
    ),
    en = paste0(
      "Score: the higher, the more favourable the situation - for all twelve ",
      "families. Family R included: a high score there means good resilience, ",
      "hence low risk."
    )
  ),

  famille_social = list(fr = "Social & R\u00e9cr\u00e9atif", en = "Social & Recreational"),
  famille_production = list(fr = "Production", en = "Production"),
  famille_energie = list(fr = "\u00c9nergie & Climat", en = "Energy & Climate"),
  famille_naturalite = list(fr = "Naturalit\u00e9", en = "Naturalness"),

  # Family descriptions
  famille_carbone_desc = list(
    fr = "Stockage de carbone et vitalit\u00e9 de la v\u00e9g\u00e9tation (biomasse, NDVI)",
    en = "Carbon storage and vegetation vitality (biomass, NDVI)"
  ),
  famille_biodiversite_desc = list(
    fr = paste0(
      "Protection r\u00e9glementaire, diversit\u00e9 structurale, ",
      "connectivit\u00e9 \u00e9cologique, diversit\u00e9 spectrale ",
      "et stratification verticale"
    ),
    en = paste0(
      "Regulatory protection, structural diversity, ",
      "ecological connectivity, spectral diversity ",
      "and vertical stratification"
    )
  ),
  famille_eau_desc = list(
    fr = paste0(
      "R\u00e9seau hydrographique, zones humides, indice topographique ",
      "d'humidit\u00e9 et d\u00e9ficit hydrique sous couvert"
    ),
    en = paste0(
      "Water network, wetlands, topographic wetness index ",
      "and under-canopy water deficit"
    )
  ),
  famille_air_desc = list(
    fr = paste0(
      "Tampon forestier, qualit\u00e9 de l'air, microclimat sous couvert ",
      "et rafra\u00eechissement urbain"
    ),
    en = paste0(
      "Forest buffer, air quality, under-canopy microclimate ",
      "and urban cooling"
    )
  ),
  famille_sol_desc = list(
    fr = "Fertilit\u00e9 des sols et risque d'\u00e9rosion",
    en = "Soil fertility and erosion risk"
  ),
  famille_paysage_desc = list(
    fr = paste0(
      "Sylvosph\u00e8re (effet lisi\u00e8re), fragmentation paysag\u00e8re ",
      "et h\u00e9t\u00e9rog\u00e9n\u00e9it\u00e9 spectrale"
    ),
    en = paste0(
      "Sylvosphere (edge effect), landscape fragmentation ",
      "and spectral heterogeneity"
    )
  ),
  famille_temporel_desc = list(
    fr = "Anciennet\u00e9 foresti\u00e8re, taux de changement, pression de coupe rase et vitalit\u00e9 dynamique",
    en = "Forest age, change rate, clear-cut pressure and dynamic vitality"
  ),
  famille_risque_desc = list(
    fr = paste0(
      "Risques feu, temp\u00eate, s\u00e9cheresse, abroutissement, ",
      "d\u00e9p\u00e9rissement, sensibilit\u00e9 microclimatique et gel tardif"
    ),
    en = paste0(
      "Fire, storm, drought, browsing, dieback, ",
      "microclimate sensitivity and late-frost risks"
    )
  ),
  famille_social_desc = list(
    fr = "Distance aux routes et aux b\u00e2timents, proximit\u00e9 de la population",
    en = "Distance to roads and buildings, population proximity"
  ),
  famille_production_desc = list(
    fr = "Volume de bois, productivit\u00e9 de la station et qualit\u00e9 du bois",
    en = "Timber volume, site productivity and timber quality"
  ),
  famille_energie_desc = list(
    fr = "Potentiel bois-\u00e9nergie et \u00e9vitement de CO2",
    en = "Wood energy potential and CO2 avoidance"
  ),
  famille_naturalite_desc = list(
    fr = paste0(
      "\u00c9loignement des infrastructures, continuit\u00e9 foresti\u00e8re ",
      "et score de naturalit\u00e9"
    ),
    en = "Infrastructure remoteness, forest continuity and naturalness score"
  ),

  # Missing indicators
  missing_indicators_title = list(
    fr = "Indicateurs manquants",
    en = "Missing indicators"
  ),

  # ============================================================
  # Data Table
  # ============================================================
  data_table = list(fr = "Tableau des donn\u00e9es", en = "Data Table"),
  statistics_title = list(fr = "Statistiques", en = "Statistics"),
  comments_title = list(fr = "Commentaires", en = "Comments"),
  comments_markdown_tooltip_title = list(
    fr = "Format Markdown Quarto",
    en = "Quarto Markdown Format"
  ),
  comments_markdown_tooltip = list(
    fr = paste0(
      "Le texte saisi est au format <b>Markdown Quarto</b> et sera int\u00e9gr\u00e9 tel quel dans le rapport PDF.<br><br>",
      "<b>Syntaxe disponible :</b><br>",
      "\u2022 <code>**gras**</code> \u2192 <b>gras</b><br>",
      "\u2022 <code>*italique*</code> \u2192 <i>italique</i><br>",
      "\u2022 <code># Titre</code>, <code>## Sous-titre</code><br>",
      "\u2022 <code>- liste</code> pour les listes \u00e0 puces<br>",
      "\u2022 <code>1. liste</code> pour les listes num\u00e9rot\u00e9es<br>",
      "\u2022 <code>[texte](url)</code> pour les liens<br><br>",
      "<b>Astuce :</b> utilisez les titres pour structurer votre analyse par th\u00e8me (ex. biodiversit\u00e9, production, risques)."
    ),
    en = paste0(
      "Text is in <b>Quarto Markdown</b> format and will be included as-is in the PDF report.<br><br>",
      "<b>Available syntax:</b><br>",
      "\u2022 <code>**bold**</code> \u2192 <b>bold</b><br>",
      "\u2022 <code>*italic*</code> \u2192 <i>italic</i><br>",
      "\u2022 <code># Heading</code>, <code>## Subheading</code><br>",
      "\u2022 <code>- item</code> for bullet lists<br>",
      "\u2022 <code>1. item</code> for numbered lists<br>",
      "\u2022 <code>[text](url)</code> for links<br><br>",
      "<b>Tip:</b> use headings to structure your analysis by theme (e.g. biodiversity, production, risks)."
    )
  ),

  # Analysis
  analysis = list(fr = "Analyse", en = "Analysis"),
  analysis_stats = list(fr = "Statistiques descriptives", en = "Descriptive Statistics"),
  analysis_comments = list(fr = "Observations et critiques", en = "Observations and Critiques"),
  analysis_comments_placeholder = list(
    fr = "Saisissez vos observations sur les r\u00e9sultats...",
    en = "Enter your observations on the results..."
  ),
  synthesis_comments_placeholder = list(
    fr = "Saisissez vos observations sur la synth\u00e8se globale du projet...",
    en = "Enter your observations on the overall project synthesis..."
  ),
  fill_all_label = list(fr = "Tout", en = "All"),
  fill_all_tooltip = list(
    fr = "Cocher pour g\u00e9n\u00e9rer aussi les commentaires des 12 familles d'indicateurs",
    en = "Check to also generate comments for all 12 indicator families"
  ),
  ai_generating_families = list(
    fr = "G\u00e9n\u00e9ration commentaires famille", en = "Generating family comments"
  ),
  stat_min = list(fr = "Min", en = "Min"),
  stat_max = list(fr = "Max", en = "Max"),
  stat_mean = list(fr = "Moyenne", en = "Mean"),
  stat_median = list(fr = "M\u00e9diane", en = "Median"),
  stat_sd = list(fr = "\u00c9cart-type", en = "Std Dev"),
  stat_n = list(fr = "Parcelles", en = "Parcels"),
  stat_na = list(fr = "Valeurs manquantes", en = "Missing values"),
  alert_high_variability = list(
    fr = "Forte variabilit\u00e9 d\u00e9tect\u00e9e (CV > 50%)",
    en = "High variability detected (CV > 50%)"
  ),
  alert_many_na = list(
    fr = "Attention : {n} valeurs manquantes sur {total}",
    en = "Warning: {n} missing values out of {total}"
  ),
  ai_generate = list(fr = "G\u00e9n\u00e9rer par IA", en = "Generate by AI"),
  ai_generating = list(fr = "Analyse en cours...", en = "Analyzing..."),
  ai_progression_fmt = list(fr = "Analyse en cours : %s (%d/%d)...", en = "Analyzing: %s (%d/%d)..."),
  ai_error = list(fr = "Erreur lors de l'analyse IA", en = "AI analysis error"),
  ai_no_api_key = list(
    fr = "Cl\u00e9 API non configur\u00e9e. D\u00e9finissez la variable d'environnement {key_var}.",
    en = "API key not configured. Set the {key_var} environment variable."
  ),
  # Repli de mod\u00e8le LLM (cf. .llm_notify_fallback dans service_llm.R).
  # Cl\u00e9 en convention NMT (snake_case fran\u00e7ais sans accent).
  ia_modele_repli = list(
    fr = "Analyse g\u00e9n\u00e9r\u00e9e avec un mod\u00e8le de repli (%s) : le mod\u00e8le principal est indisponible.",
    en = "Analysis generated with a fallback model (%s): the primary model is unavailable."
  ),
  # Verdict " CHM suspect " du coeur (>= 0.191.1), enfin consomme par l'app.
  chm_suspect_avertissement = list(
    fr = "Mod\u00e8le de hauteur suspect : il ressemble \u00e0 une pr\u00e9diction rat\u00e9e plut\u00f4t qu'\u00e0 une coupe rase. Le volume de bois (P1) est probablement nul \u00e0 tort \u2014 v\u00e9rifiez avant de conclure \u00ab absence d'arbres \u00bb.",
    en = "Suspicious height model: it looks like a failed prediction rather than a clear-cut. Timber volume (P1) is likely zero by mistake \u2014 check before reading it as \u00ab no trees \u00bb."
  ),
  chm_suspect_hauteur_max = list(
    fr = "Hauteur maximale du mod\u00e8le : %.2f m.",
    en = "Height model maximum: %.2f m."
  ),
  # Invalidation des indicateurs apres un changement d'echelle ou de sens
  # (spec 048). Dire POURQUOI le projet repasse en brouillon, et que les
  # scores d'avant et d'apres ne sont pas comparables.
  # Projet venu de la version de sens 1 : il a subi les DEUX corrections,
  # l'inversion des Risques (v2) comprise.
  cles_serveur_admin = list(
    fr = "Seul un administrateur peut modifier les cl\u00e9s d'acc\u00e8s du serveur.",
    en = "Only an administrator can change the server's access keys."
  ),
  ugf_reinitialisees = list(
    fr = "Les parcelles ont chang\u00e9 : le d\u00e9coupage en UGF repart d'une UGF par parcelle et les indicateurs sont \u00e0 recalculer. L'ancien d\u00e9coupage est conserv\u00e9 dans le dossier data/ du projet.",
    en = "The parcels changed: the management units restart from one unit per parcel and the indicators must be recomputed. The previous layout is kept in the project's data/ folder."
  ),
  db_not_configured = list(
    fr = "Base de donn\u00e9es non configur\u00e9e \u2014 stockage local des projets (parquet).",
    en = "Database not configured \u2014 projects stored locally (parquet)."
  ),
  # v0.56.0 \u2014 RAG \u00ab perspectives IA sourc\u00e9es \u00bb (cf. brief 2026-06-02,
  # nemeton@v0.62.0). Le titre du bloc \u00ab Sources documentaires \u00bb est
  # rendu par `nemeton::format_citations(lang=)` c\u00f4t\u00e9 c\u0153ur \u2014 ne pas
  # le red\u00e9finir ici. `rag_sourced_badge` : phrase au-dessus du
  # markdown des citations, signale explicitement la nature sourc\u00e9e
  # de la perspective. `rag_toggle_label` r\u00e9serv\u00e9 pour un futur
  # checkbox UI (V2 \u2014 V1 n'expose pas de toggle utilisateur).
  rag_sourced_badge = list(
    fr = "Perspective appuy\u00e9e sur %d source(s) documentaire(s).",
    en = "Perspective backed by %d documentary source(s)."
  ),
  rag_sources_heading = list(
    fr = "Sources documentaires",
    en = "Documentary sources"
  ),
  rag_no_sources_note = list(
    fr = "Perspective g\u00e9n\u00e9r\u00e9e sans sources documentaires : le corpus de connaissances est indisponible ou vide (base PostgreSQL/pgvector non configur\u00e9e ou cl\u00e9 Mistral pour les signatures absente \u2014 le RAG n'est pas disponible sur une base locale SQLite).",
    en = "Perspective generated without documentary sources: the knowledge corpus is unavailable or empty (no PostgreSQL/pgvector database configured or no Mistral key for text signatures \u2014 the RAG is not available on a local SQLite database)."
  ),
  rag_toggle_label = list(
    fr = "Inclure les sources documentaires",
    en = "Include documentary sources"
  ),

  # Expert profiles
  expert_label = list(fr = "Point de vue", en = "Perspective"),

  # ============================================================
  # Missing Indicators
  # ============================================================
  missing_indicator = list(
    fr = "Indicateur non disponible : {reason}",
    en = "Indicator not available: {reason}"
  ),
  missing_lidar = list(fr = "Donn\u00e9es LiDAR non disponibles", en = "LiDAR data not available"),
  missing_connection = list(
    fr = "Connexion au serveur impossible",
    en = "Unable to connect to server"
  ),
  p4_non_calcule_vocation = list(
    fr = "P4 non calcul\u00e9 : aucune vocation d\u00e9clar\u00e9e sur les UGF.",
    en = "P4 not computed: no vocation declared on the UGF."),
  p4_non_calcule_prix = list(
    fr = "P4 non calcul\u00e9 : prix non saisis ou essences inconnues.",
    en = "P4 not computed: prices not entered or species unknown."),
  missing_data = list(fr = "Donn\u00e9es source manquantes", en = "Source data missing"),

  # ============================================================
  # Help & Tour
  # ============================================================
  help = list(fr = "Aide", en = "Help"),
  help_title = list(fr = "Guide d'utilisation", en = "User Guide"),
  help_versions = list(fr = "Versions : nemetonshiny %s \u00b7 nemeton %s", en = "Versions: nemetonshiny %s \u00b7 nemeton %s"),
  version_unknown = list(fr = "inconnue", en = "unknown"),
  help_intro = list(
    fr = "N\u00e9m\u00e9ton vous permet d'analyser des parcelles foresti\u00e8res selon 12 familles d'indicateurs.",
    en = "N\u00e9m\u00e9ton allows you to analyze forest parcels across 12 indicator families."
  ),
  help_steps_title = list(fr = "\u00c9tapes d'utilisation", en = "Usage Steps"),
  help_step1 = list(
    fr = "S\u00e9lectionnez un d\u00e9partement puis une commune",
    en = "Select a department then a municipality"
  ),
  help_step2 = list(
    fr = "Cliquez sur les parcelles \u00e0 analyser (max 20)",
    en = "Click on parcels to analyze (max 20)"
  ),
  help_step3 = list(
    fr = "Renseignez les informations du projet",
    en = "Fill in project information"
  ),
  help_step4 = list(
    fr = "Lancez les calculs et attendez la fin",
    en = "Start calculations and wait for completion"
  ),
  help_step5 = list(
    fr = "Consultez les r\u00e9sultats et t\u00e9l\u00e9chargez le rapport",
    en = "View results and download the report"
  ),
  tour_restart = list(fr = "Relancer le tour guid\u00e9", en = "Restart guided tour"),
  documentation_link = list(
    fr = "Consulter la documentation compl\u00e8te",
    en = "View full documentation"
  ),
  close = list(fr = "Fermer", en = "Close"),

  # Tour steps
  tour_search_title = list(fr = "Recherche de commune", en = "Municipality Search"),
  tour_search_desc = list(
    fr = "S\u00e9lectionnez d'abord un d\u00e9partement, puis recherchez votre commune par nom ou code postal.",
    en = "First select a department, then search for your municipality by name or postal code."
  ),
  tour_map_title = list(fr = "S\u00e9lection des parcelles", en = "Parcel Selection"),
  tour_map_desc = list(
    fr = "Cliquez sur les parcelles cadastrales pour les s\u00e9lectionner. Un second clic les d\u00e9s\u00e9lectionne. Maximum {max} parcelles.",
    en = "Click on cadastral parcels to select them. A second click deselects them. Maximum {max} parcels."
  ),
  tour_project_title = list(fr = "Nom du projet", en = "Project Name"),
  tour_project_desc = list(
    fr = "Donnez un nom \u00e0 votre projet. Ce champ est obligatoire.",
    en = "Give your project a name. This field is required."
  ),
  tour_description_title = list(fr = "Description", en = "Description"),
  tour_description_desc = list(
    fr = "Ajoutez une description optionnelle pour mieux identifier votre projet.",
    en = "Add an optional description to better identify your project."
  ),
  tour_owner_title = list(fr = "Propri\u00e9taire", en = "Owner"),
  tour_owner_desc = list(
    fr = "Indiquez le nom du propri\u00e9taire ou gestionnaire (optionnel).",
    en = "Enter the name of the owner or manager (optional)."
  ),
  tour_create_title = list(fr = "Cr\u00e9er le projet", en = "Create Project"),
  tour_create_desc = list(
    fr = "Cliquez sur ce bouton pour cr\u00e9er votre projet et passer \u00e0 l'\u00e9tape suivante.",
    en = "Click this button to create your project and proceed to the next step."
  ),
  tour_compute_title = list(fr = "Lancement des calculs", en = "Start Calculations"),
  tour_compute_desc = list(
    fr = "Une fois vos parcelles s\u00e9lectionn\u00e9es et le projet nomm\u00e9, lancez les calculs. Ils s'ex\u00e9cutent en arri\u00e8re-plan.",
    en = "Once parcels are selected and project named, start calculations. They run in the background."
  ),

  # ----- Tour : 1 step cle par onglet (spec tour v2) -----
  tour_synthesis_title = list(fr = "Synth\u00e8se", en = "Synthesis"),
  tour_synthesis_desc = list(
    fr = "Le score global, le radar des 12 familles et la perspective IA par profil expert. G\u00e9n\u00e9rez une analyse adapt\u00e9e \u00e0 votre m\u00e9tier.",
    en = "The overall score, the 12-family radar and the AI perspective per expert profile. Generate an analysis tailored to your role."
  ),
  tour_action_plan_title = list(fr = "Plan d'action", en = "Action plan"),
  tour_action_plan_desc = list(
    fr = "\u00c0 partir du diagnostic, l'assistant propose des actions sylvicoles prioris\u00e9es et un \u00e9change conversationnel pour les affiner.",
    en = "From the diagnosis, the assistant proposes prioritised silvicultural actions and a conversational thread to refine them."
  ),
  tour_terrain_title = list(fr = "Terrain", en = "Field"),
  tour_terrain_desc = list(
    fr = "Pr\u00e9parez un plan d'\u00e9chantillonnage (GRTS / TSP) export\u00e9 vers QGIS / QField, puis r\u00e9importez les observations terrain.",
    en = "Prepare a sampling plan (GRTS / TSP) exported to QGIS / QField, then re-import the field observations."
  ),
  tour_monitoring_title = list(fr = "Suivi sanitaire", en = "Health monitoring"),
  tour_monitoring_desc = list(
    fr = "Trois modes de d\u00e9tection du d\u00e9p\u00e9rissement : FAST (chocs r\u00e9cents), FORDEAD (r\u00e9sineux / scolyte) et RECONFORT (feuillus). Chaque mode a son sous-onglet.",
    en = "Three dieback-detection modes: FAST (recent shocks), FORDEAD (conifers / bark beetle) and RECONFORT (broadleaves). Each mode has its own sub-tab."
  ),
  tour_families_title = list(fr = "Familles d'indicateurs", en = "Indicator families"),
  tour_families_desc = list(
    fr = "Chaque famille (Carbone, Biodiversit\u00e9, Eau\u2026) d\u00e9taille ses indicateurs, ses cartes et ses statistiques. Explorez-les depuis ce menu.",
    en = "Each family (Carbon, Biodiversity, Water\u2026) details its indicators, maps and statistics. Browse them from this menu."
  ),

  # ============================================================
  # ============================================================
  # Errors
  # ============================================================
  error_api_cadastre = list(
    fr = "API Cadastre indisponible, utilisation de la source alternative...",
    en = "Cadastre API unavailable, using fallback source..."
  ),
  error_no_parcels = list(
    fr = "Aucune parcelle trouv\u00e9e pour cette commune",
    en = "No parcels found for this municipality"
  ),
  error_invalid_postal = list(
    fr = "Code postal invalide (5 chiffres requis)",
    en = "Invalid postal code (5 digits required)"
  ),
  error_computation = list(
    fr = "Erreur lors du calcul des indicateurs",
    en = "Error computing indicators"
  ),
  error_no_internet = list(
    fr = "Pas de connexion internet. V\u00e9rifiez votre connexion et r\u00e9essayez.",
    en = "No internet connection. Check your connection and try again."
  ),
  error_loading_communes = list(
    fr = "Erreur lors du chargement des communes : ",
    en = "Error loading municipalities: "
  ),

  # ============================================================
  # Corrupted Projects
  # ============================================================
  project_corrupted_title = list(fr = "Projet corrompu", en = "Corrupted Project"),
  project_corrupted_message = list(
    fr = "Ce projet est corrompu ou incomplet. Voulez-vous le supprimer ?",
    en = "This project is corrupted or incomplete. Do you want to delete it?"
  ),
  delete = list(fr = "Supprimer", en = "Delete"),
  delete_project = list(fr = "Supprimer le projet", en = "Delete project"),
  confirm_delete_project = list(
    fr = "Voulez-vous vraiment supprimer le projet",
    en = "Are you sure you want to delete the project"
  ),
  delete_project_warning = list(
    fr = "Cette action est irr\u00e9versible. Toutes les donn\u00e9es du projet seront perdues.",
    en = "This action cannot be undone. All project data will be lost."
  ),
  cancel = list(fr = "Annuler", en = "Cancel"),
  confirm = list(fr = "Confirmer", en = "Confirm"),

  # ============================================================
  # Progress Messages - Data Sources
  # ============================================================
  downloading_source = list(
    fr = "T\u00e9l\u00e9chargement : {source}",
    en = "Downloading: {source}"
  ),
  computing_indicator_name = list(
    fr = "Calcul de l'indicateur : {indicator}",
    en = "Computing indicator: {indicator}"
  ),
  download_complete = list(
    fr = "T\u00e9l\u00e9chargement termin\u00e9",
    en = "Download complete"
  ),

  # Data source names
  source_ndvi = list(fr = "NDVI (IRC IGN)", en = "NDVI (IGN IRC)"),
  source_dem = list(fr = "Mod\u00e8le Num\u00e9rique de Terrain", en = "Digital Elevation Model"),
  source_forest_cover = list(fr = "Occupation du sol (OSO Theia/CESBIO)", en = "Land Cover (OSO Theia/CESBIO)"),
  source_protected_areas = list(fr = "Aires prot\u00e9g\u00e9es (INPN)", en = "Protected Areas (INPN)"),
  source_water_network = list(fr = "R\u00e9seau hydrographique (IGN)", en = "Water Network (IGN)"),
  source_water_points = list(fr = "Sources et r\u00e9surgences (IGN)", en = "Springs (IGN)"),
  source_water_surfaces = list(fr = "Surfaces hydrographiques (IGN)", en = "Water Surfaces (IGN)"),
  source_roads = list(fr = "R\u00e9seau routier (IGN)", en = "Road Network (IGN)"),
  source_buildings = list(fr = "B\u00e2timents (BD TOPO)", en = "Buildings (BD TOPO)"),
  source_bdforet = list(fr = "BD For\u00eat V2 - Formations v\u00e9g\u00e9tales (IGN)", en = "BD For\u00eat V2 - Vegetation Formations (IGN)"),
  source_population = list(fr = "Carroyage de population Filosofi 2021 (INSEE)", en = "Filosofi 2021 population grid (INSEE)"),
  source_lidar_mnh = list(fr = "Hauteur de canop\u00e9e LiDAR HD (IGN)", en = "Canopy Height Model LiDAR HD (IGN)"),
  source_lidar_mnt = list(fr = "Mod\u00e8le Num\u00e9rique de Terrain LiDAR HD (IGN)", en = "Digital Terrain Model LiDAR HD (IGN)"),
  source_lidar_copc = list(fr = "Nuages de points LiDAR HD (IGN)", en = "LiDAR HD Point Clouds (IGN)"),
  chm_inference_opencanopy = list(
    fr = "Inf\u00e9rence CHM Open-Canopy (peut prendre plusieurs minutes)\u2026",
    en = "Open-Canopy CHM inference (may take several minutes)\u2026"
  ),
  chm_tile_start = list(
    fr = "T\u00e9l\u00e9chargement ortho IGN {type} : {n} tuile(s)\u2026",
    en = "Downloading IGN {type} ortho: {n} tile(s)\u2026"
  ),
  chm_tile = list(
    fr = "T\u00e9l\u00e9chargement ortho IGN {type} : tuile {idx}/{n}\u2026",
    en = "Downloading IGN {type} ortho: tile {idx}/{n}\u2026"
  ),
  # Open-Canopy pipeline phases - 5 steps
  chm_phase_load_aoi = list(
    fr = "\u00c9tape 1/5 : chargement de l'AOI\u2026",
    en = "Step 1/5: loading AOI\u2026"
  ),
  chm_phase_download_ortho = list(
    fr = "\u00c9tape 2/5 : t\u00e9l\u00e9chargement ortho IGN\u2026",
    en = "Step 2/5: downloading IGN ortho\u2026"
  ),
  chm_phase_setup_python = list(
    fr = "\u00c9tape 3/5 : configuration Python\u2026",
    en = "Step 3/5: Python setup\u2026"
  ),
  chm_phase_download_model = list(
    fr = "\u00c9tape 3/5 : t\u00e9l\u00e9chargement mod\u00e8le {model}\u2026",
    en = "Step 3/5: downloading model {model}\u2026"
  ),
  chm_phase_inference = list(
    fr = "\u00c9tape 4/5 : inf\u00e9rence du mod\u00e8le {model}\u2026",
    en = "Step 4/5: running model {model}\u2026"
  ),
  chm_phase_export = list(
    fr = "\u00c9tape 5/5 : export des r\u00e9sultats\u2026",
    en = "Step 5/5: exporting results\u2026"
  ),
  chm_phase_lidar_hd_download = list(
    fr = "T\u00e9l\u00e9chargement CHM LiDAR HD (IGN)\u2026",
    en = "Downloading LiDAR HD CHM (IGN)\u2026"
  ),
  chm_phase_theia_formspot = list(
    fr = "T\u00e9l\u00e9chargement CHM Theia FORMSpoT\u2026",
    en = "Downloading Theia FORMSpoT CHM\u2026"
  ),
  chm_inference_start = list(
    fr = "Inf\u00e9rence CHM : {n} tuile(s)\u2026",
    en = "CHM inference: {n} tile(s)\u2026"
  ),
  chm_inference_tile = list(
    fr = "Inf\u00e9rence CHM : tuile {idx}/{n}\u2026",
    en = "CHM inference: tile {idx}/{n}\u2026"
  ),
  chm_phase_lasr_fallback = list(
    fr = "D\u00e9rivation CHM via lasR depuis les nuages LiDAR HD locaux\u2026",
    en = "Deriving CHM via lasR from cached LiDAR HD point clouds\u2026"
  ),
  chm_fallback_lasr_start = list(
    fr = "Bascule sur lasR pour d\u00e9river le CHM depuis {n} dalle(s) LiDAR HD locale(s)\u2026",
    en = "Falling back to lasR to derive the CHM from {n} cached LiDAR HD tile(s)\u2026"
  ),
  chm_fallback_lasr_success = list(
    fr = "CHM d\u00e9riv\u00e9 depuis le nuage de points LiDAR HD en {sec}s.",
    en = "CHM derived from LiDAR HD point cloud in {sec}s."
  ),
  chm_fallback_lasr_skip_no_tiles = list(
    fr = "Aucune dalle .laz locale, pas de fallback lasR.",
    en = "No local .laz tile, lasR fallback skipped."
  ),
  chm_fallback_lasr_skip_no_pkg = list(
    fr = "Package lasR non install\u00e9, pas de fallback lasR. Installer : install.packages('lasR', repos = 'https://r-lidar.r-universe.dev')",
    en = "Package lasR is not installed, lasR fallback skipped. Install with: install.packages('lasR', repos = 'https://r-lidar.r-universe.dev')"
  ),

  # ============================================================
  # External API keys configuration (Theia + LLM, tabbed modal)
  # ============================================================
  api_keys_config_open = list(
    fr = "Configuration des cl\u00e9s API externes",
    en = "External API keys configuration"
  ),
  api_keys_config_title = list(
    fr = "Param\u00e8tres : cl\u00e9s API & corpus RAG",
    en = "Settings: API keys & RAG corpus"
  ),
  api_keys_config_intro = list(
    fr = "Configurez ici les services externes de l'application : Theia / DATA TERRA pour le CHM FORMSpoT, un fournisseur LLM (Mistral, Anthropic ou OpenAI) pour les perspectives d'expert, et le corpus RAG de connaissances qui source ces perspectives.",
    en = "Configure here the application's external services: Theia / DATA TERRA for the FORMSpoT CHM, an LLM provider (Mistral, Anthropic or OpenAI) for the expert perspectives, and the RAG knowledge corpus that sources those perspectives."
  ),
  api_keys_tab_theia = list(
    fr = "Theia / DATA TERRA",
    en = "Theia / DATA TERRA"
  ),
  api_keys_tab_llm = list(
    fr = "Fournisseur LLM",
    en = "LLM provider"
  ),
  api_keys_tab_rag = list(
    fr = "Corpus RAG",
    en = "RAG corpus"
  ),
  # v0.126.2 - "Sources optionnelles" devenait faux : l'onglet accueille
  # aussi les calibrages du Suivi sanitaire, qui ne sont pas des sources.
  api_keys_tab_sources = list(
    fr = "Sources & param\u00e8tres",
    en = "Sources & settings"
  ),
  # Calibrages FAST (spec 013), deplaces du sidebar Suivi sanitaire.
  fast_params_section = list(
    fr = "Suivi sanitaire \u2014 seuils de d\u00e9tection",
    en = "Health monitoring \u2014 detection thresholds"
  ),
  fast_params_hint = list(
    fr = paste0(
      "Un pixel est en alerte quand son indice tombe SOUS le seuil. ",
      "Une for\u00eat saine a un NDVI de 0,6 \u00e0 0,8 et un NBR de 0,4 \u00e0 0,6 ; ",
      "le NDMI est plus bas sous couvert. R\u00e9gl\u00e9s une fois par massif, ",
      "conserv\u00e9s avec le projet."
    ),
    en = paste0(
      "A pixel alerts when its index falls BELOW the threshold. A healthy ",
      "forest has an NDVI of 0.6-0.8 and an NBR of 0.4-0.6; NDMI runs lower ",
      "under canopy. Set once per forest, stored with the project."
    )
  ),
  fast_params_save = list(
    fr = "Enregistrer les seuils",
    en = "Save thresholds"
  ),
  s2_source_titre = list(
    fr = "Source Sentinel-2 du suivi sanitaire",
    en = "Sentinel-2 source for health monitoring"
  ),
  s2_source_aide = list(
    fr = "RECONFORT est cal\u00e9 sur THEIA (MAJA) ; FAST, FORDEAD et l'ICD sont cal\u00e9s sur Sen2Cor. Un r\u00e9sultat obtenu hors de la source de calage est indicatif. Si THEIA est en panne, la s\u00e9rie enti\u00e8re est refaite sur Sen2Cor.",
    en = "RECONFORT is calibrated on THEIA (MAJA); FAST, FORDEAD and the ICD on Sen2Cor. A result obtained off its calibration source is indicative. If THEIA is down, the whole series is redone on Sen2Cor."
  ),
  s2_choix_methode = list(
    fr = "Par m\u00e9thode (recommand\u00e9)",
    en = "Per method (recommended)"
  ),
  s2_choix_theia = list(
    fr = "THEIA (MAJA)",
    en = "THEIA (MAJA)"
  ),
  s2_choix_sen2cor = list(
    fr = "Sen2Cor (Planetary Computer)",
    en = "Sen2Cor (Planetary Computer)"
  ),
  s2_source_save = list(
    fr = "Enregistrer la source",
    en = "Save source"
  ),
  s2_source_saved = list(
    fr = "Source Sentinel-2 enregistr\u00e9e",
    en = "Sentinel-2 source saved"
  ),
  s2_src_theia = list(
    fr = "THEIA (MAJA)",
    en = "THEIA (MAJA)"
  ),
  s2_src_sen2cor = list(
    fr = "Sen2Cor",
    en = "Sen2Cor"
  ),
  s2_source_ligne = list(
    fr = "Source : %s",
    en = "Source: %s"
  ),
  s2_indicatif = list(
    fr = "indicatif",
    en = "indicative"
  ),
  s2_indicatif_aide = list(
    fr = "M\u00e9thode lanc\u00e9e hors de sa source de calage : seuils \u00e0 revoir.",
    en = "Method run off its calibration source: thresholds to be revisited."
  ),
  s2_repli_ligne = list(
    fr = "repli : %s",
    en = "fallback: %s"
  ),
  s2_repli_sans_cause = list(
    fr = "repli sur Sen2Cor (cause non enregistr\u00e9e)",
    en = "fallback to Sen2Cor (cause not recorded)"
  ),
  s2_pas_de_serie = list(
    fr = "Pas de s\u00e9rie pour la source %s : le graphique suit la source de la carte et ne bascule pas sur l'autre.",
    en = "No series for source %s: the chart follows the map source and does not switch to the other one."
  ),
  s2_notif_repli = list(
    fr = "THEIA indisponible : la s\u00e9rie enti\u00e8re a \u00e9t\u00e9 refaite sur Sen2Cor (%s).",
    en = "THEIA unavailable: the whole series was redone on Sen2Cor (%s)."
  ),
  s2_notif_repli_voie = list(
    fr = "RECONFORT : changement de voie d'acquisition (%s).",
    en = "RECONFORT: acquisition route changed (%s)."
  ),
  s2_notif_hors_calage = list(
    fr = "%s est cal\u00e9 sur %s mais a tourn\u00e9 sur %s : r\u00e9sultat indicatif.",
    en = "%s is calibrated on %s but ran on %s: indicative result."
  ),
  s2_err_cles_theia = list(
    fr = "THEIA a refus\u00e9 la requ\u00eate : v\u00e9rifier les cl\u00e9s THEIA (TLD_ACCESS_KEY et TLD_SECRET_KEY) dans Sources & param\u00e8tres.",
    en = "THEIA refused the request: check the THEIA keys (TLD_ACCESS_KEY and TLD_SECRET_KEY) in Sources & settings."
  ),
  mois_01 = list(
    fr = "janvier",
    en = "January"
  ),
  mois_02 = list(
    fr = "f\u00e9vrier",
    en = "February"
  ),
  mois_03 = list(
    fr = "mars",
    en = "March"
  ),
  mois_04 = list(
    fr = "avril",
    en = "April"
  ),
  mois_05 = list(
    fr = "mai",
    en = "May"
  ),
  mois_06 = list(
    fr = "juin",
    en = "June"
  ),
  mois_07 = list(
    fr = "juillet",
    en = "July"
  ),
  mois_08 = list(
    fr = "ao\u00fbt",
    en = "August"
  ),
  mois_09 = list(
    fr = "septembre",
    en = "September"
  ),
  mois_10 = list(
    fr = "octobre",
    en = "October"
  ),
  mois_11 = list(
    fr = "novembre",
    en = "November"
  ),
  mois_12 = list(
    fr = "d\u00e9cembre",
    en = "December"
  ),
  date_paris_fmt = list(
    fr = "%s %s %d \u00e0 %s, heure de Paris",
    en = "%s %s %d at %s, Paris time"
  ),
  s2_lue_repli = list(
    fr = "%s \u2014 repli : %s indisponible",
    en = "%s \u2014 fallback: %s unavailable"
  ),
  s2_lue_declaree = list(
    fr = "%s \u2014 source d\u00e9clar\u00e9e : %s",
    en = "%s \u2014 declared source: %s"
  ),
  s2_mig_resume = list(
    fr = "Dossiers du suivi sanitaire rang\u00e9s par source : %d renomm\u00e9(s), %d fusionn\u00e9(s).",
    en = "Health-monitoring folders arranged by source: %d renamed, %d merged."
  ),
  s2_mig_occupe = list(
    fr = "Une m\u00e9thode du suivi sanitaire tourne encore sur ce projet : la migration des dossiers par source sera relanc\u00e9e d\u00e8s qu'elle se termine. Les lancements sont d\u00e9sactiv\u00e9s jusque-l\u00e0.",
    en = "A health-monitoring method is still running on this project: the per-source folder migration will be retried as soon as it ends. Launches are disabled until then."
  ),
  s2_mig_erreur = list(
    fr = "La migration des dossiers par source n'a pas pu s'ex\u00e9cuter (%s). Les lancements du suivi sanitaire sont d\u00e9sactiv\u00e9s ; rouvrir le projet pour r\u00e9essayer.",
    en = "The per-source folder migration could not run (%s). Health-monitoring launches are disabled; reopen the project to retry."
  ),
  s2_mig_lecture_seule = list(
    fr = "Projet en lecture seule : migration des dossiers par m\u00e9thode report\u00e9e. Les r\u00e9sultats sont lus \u00e0 l'ancien emplacement ; les lancements du suivi sanitaire sont d\u00e9sactiv\u00e9s.",
    en = "Read-only project: per-method folder migration postponed. Results are read from the old location; health-monitoring launches are disabled."
  ),
  s2_mig_conflit_reste = list(
    fr = "L'ancien contenu reste sur le disque, sans \u00eatre affich\u00e9 : %s.",
    en = "The old content stays on disk, not displayed: %s."
  ),
  s2_mig_sans_journal = list(
    fr = "(journal non \u00e9crit)",
    en = "(journal not written)"
  ),
  s2_mig_incomplete = list(
    fr = "Migration des dossiers par source incompl\u00e8te : %d conflit(s), %d dossier(s) occup\u00e9(s), %d lien(s), %d \u00e9chec(s). Journal : %s. Les lancements du suivi sanitaire sont d\u00e9sactiv\u00e9s ; rien n'a \u00e9t\u00e9 supprim\u00e9, rouvrir le projet apr\u00e8s correction.",
    en = "Per-source folder migration incomplete: %d conflict(s), %d busy folder(s), %d link(s), %d failure(s). Journal: %s. Health-monitoring launches are disabled; nothing was deleted, reopen the project after fixing."
  ),
  s2_mig_restes = list(
    fr = "%d dossier(s) laiss\u00e9(s) en place (source illisible ou copie identique d\u00e9j\u00e0 rang\u00e9e), rien n'a \u00e9t\u00e9 supprim\u00e9. Journal : %s.",
    en = "%d folder(s) left in place (unreadable source or identical copy already arranged); nothing was deleted. Journal: %s."
  ),
  s2_mig_lancements_bloques = list(
    fr = "Lancement refus\u00e9 : la migration des dossiers par source n'a pas abouti (voir l'avertissement du suivi sanitaire).",
    en = "Launch refused: the per-source folder migration did not complete (see the health-monitoring warning)."
  ),
  reconfort_existant_titre = list(
    fr = "Un r\u00e9sultat RECONFORT existe d\u00e9j\u00e0",
    en = "A RECONFORT result already exists"
  ),
  reconfort_existant_texte = list(
    fr = "Un r\u00e9sultat existe pour cette zone, l'ann\u00e9e %d et la source %s, calcul\u00e9 le %s.",
    en = "A result exists for this zone, year %d and source %s, computed on %s."
  ),
  reconfort_existant_autre = list(
    fr = "Aucun r\u00e9sultat %s pour cette zone et cette ann\u00e9e ; un r\u00e9sultat %s existe.",
    en = "No %s result for this zone and year; a %s result exists."
  ),
  reconfort_btn_afficher = list(
    fr = "Afficher l'existant",
    en = "Show the existing result"
  ),
  reconfort_btn_relancer = list(
    fr = "Relancer",
    en = "Run again"
  ),
  reconfort_btn_lancer_en = list(
    fr = "Lancer en %s",
    en = "Run with %s"
  ),
  reconfort_existant_affiche = list(
    fr = "R\u00e9sultat existant affich\u00e9.",
    en = "Existing result shown."
  ),
  fast_params_saved = list(
    fr = "Suivi sanitaire : seuils enregistr\u00e9s",
    en = "Health monitoring: thresholds saved"
  ),
  fast_params_where = list(
    fr = "\u00c0 modifier dans Param\u00e8tres \u203a Sources & param\u00e8tres.",
    en = "Change them in Settings \u203a Sources & settings."
  ),
  # Seuil d'anomalie FORDEAD (spec 008), deplace du sidebar Suivi sanitaire
  # vers " Sources & parametres " : meme nature de calibrage que les seuils
  # FAST, mais semantique inverse (au-DESSUS du seuil = anomalie).
  fordead_params_hint = list(
    fr = paste0(
      "Diagnostic FORDEAD : un pixel est en anomalie quand son CRSWIR ",
      "d\u00e9passe la valeur mod\u00e9lis\u00e9e de plus que ce seuil. ",
      "0,16 est le calibrage ONF/DSF 2024 ; baisser d\u00e9tecte plus t\u00f4t ",
      "au prix de faux positifs. Appliqu\u00e9 au prochain diagnostic."
    ),
    en = paste0(
      "FORDEAD diagnosis: a pixel is anomalous when its CRSWIR exceeds the ",
      "modelled value by more than this threshold. 0.16 is the ONF/DSF 2024 ",
      "calibration; lowering it detects earlier at the cost of false ",
      "positives. Applied to the next diagnosis."
    )
  ),
  # Zone tampon de l'Accessibilite, deplacee du sidebar droit de la carte.
  acc_params_section = list(
    fr = "Accessibilit\u00e9 \u2014 emprise acquise",
    en = "Accessibility \u2014 acquired extent"
  ),
  acc_params_save = list(
    fr = "Enregistrer l'emprise",
    en = "Save extent"
  ),
  acc_params_saved = list(
    fr = "Accessibilit\u00e9 : zone tampon enregistr\u00e9e",
    en = "Accessibility: buffer saved"
  ),
  # ---- Production IFN par sylvoecoregion (spec 054) ----
  prod_ifn_section = list(
    fr = "Production IFN par sylvo\u00e9cor\u00e9gion (P2 / E1)",
    en = "IFN production by sylvoecoregion (P2 / E1)"
  ),
  prod_ifn_hint = list(
    fr = "Modes optionnels : P2 lit la production biologique mesur\u00e9e par l'IFN dans la sylvo\u00e9cor\u00e9gion (estimation Fay-Herriot, avec son incertitude) au lieu de l'indice de station issu du mod\u00e8le de hauteur ; E1 peut alors suivre cette production. Aucun mod\u00e8le de hauteur n'est requis dans ces modes. Relancer le calcul apr\u00e8s modification.",
    en = "Optional modes: P2 reads the biological production measured by the IFN in the sylvoecoregion (Fay-Herriot estimate, with its uncertainty) instead of the site index derived from the canopy height model; E1 can then follow that production. No canopy height model is needed in these modes. Rerun the computation after a change."
  ),
  prod_ifn_p2_source = list(fr = "Source de P2", en = "P2 source"),
  prod_ifn_p2_chm = list(
    fr = "Indice de station (mod\u00e8le de hauteur)",
    en = "Site index (canopy height model)"
  ),
  prod_ifn_e1_mode = list(fr = "Mode de E1", en = "E1 mode"),
  prod_ifn_e1_stock = list(
    fr = "Stock : 2 % du volume sur pied r\u00e9colt\u00e9 par an",
    en = "Stock: 2 % of the standing volume harvested per year"
  ),
  prod_ifn_e1_flux = list(
    fr = "Flux : la r\u00e9colte suit la production (P2)",
    en = "Flux: the harvest follows the production (P2)"
  ),
  prod_ifn_taux_type = list(
    fr = "Part de la production r\u00e9colt\u00e9e",
    en = "Share of the production harvested"
  ),
  prod_ifn_taux_fixe = list(fr = "Part choisie", en = "Chosen share"),
  prod_ifn_taux_ifn_ser = list(
    fr = "Taux observ\u00e9 par l'IFN dans la SER",
    en = "Rate observed by the IFN in the SER"
  ),
  prod_ifn_taux = list(
    fr = "Part r\u00e9colt\u00e9e (0 \u00e0 1)",
    en = "Harvested share (0 to 1)"
  ),
  prod_ifn_recolte_avert = list(
    fr = "Avec P2 en mode IFN, ce choix donne la r\u00e9colte actuelle observ\u00e9e dans la sylvo\u00e9cor\u00e9gion, identique pour toutes les UGF : E1 n'est alors plus un potentiel.",
    en = "With P2 in IFN mode, this choice yields the current harvest observed in the sylvoecoregion, the same for every UGF: E1 is then no longer a potential."
  ),
  prod_ifn_save = list(fr = "Enregistrer les modes", en = "Save modes"),
  prod_ifn_saved = list(
    fr = "Modes de production enregistr\u00e9s : relancez le calcul pour mettre \u00e0 jour P2 et E1.",
    en = "Production modes saved: rerun the computation to update P2 and E1."
  ),
  task_forms_t = list(
    fr = "T2 : chargement de la s\u00e9rie FORMS-T des hauteurs de canop\u00e9e...",
    en = "T2: loading the FORMS-T canopy-height series..."
  ),
  task_aef_embedding = list(
    fr = "AlphaEarth : r\u00e9cup\u00e9ration de la signature annuelle (N5, B4, L3)...",
    en = "AlphaEarth: fetching the annual signature (N5, B4, L3)..."
  ),
  aef_section = list(
    fr = "Signature AlphaEarth (N5, B4, L3)",
    en = "AlphaEarth signature (N5, B4, L3)"
  ),
  aef_enable = list(
    fr = "R\u00e9cup\u00e9rer la signature AlphaEarth au calcul",
    en = "Fetch the AlphaEarth signature at computation"
  ),
  aef_hint = list(
    fr = "Mod\u00e8le de fondation (Google DeepMind, 64 dimensions, 10 m), ann\u00e9e la plus r\u00e9cente disponible sur l'emprise. Active N5 (distance \u00e0 la r\u00e9f\u00e9rence) et le mode signature de B4 et L3 (si Sentinel-2 / biodivMapR n'est pas disponible). T\u00e9l\u00e9chargement d'environ 1 Mo par km\u00b2 (mesur\u00e9 : 15 Mo et 20 s pour 18 km\u00b2), gard\u00e9 dans le projet.",
    en = "Foundation model (Google DeepMind, 64 dimensions, 10 m), latest year available over the extent. Enables N5 (distance to reference) and the signature mode of B4 and L3 (when Sentinel-2 / biodivMapR is unavailable). Download of about 1 MB per km\u00b2 (measured: 15 MB and 20 s for 18 km\u00b2), kept in the project."
  ),
  aef_save = list(fr = "Enregistrer", en = "Save"),
  aef_saved = list(
    fr = "AlphaEarth : pr\u00e9f\u00e9rence enregistr\u00e9e, relancez le calcul",
    en = "AlphaEarth: preference saved, rerun the computation"
  ),
  aef_need_pkg = list(
    fr = "N5 demande AlphaEarth : installez le paquet alphaearthnemeton (pobsteta/alphaearthnemeton) pour activer cette source.",
    en = "N5 needs AlphaEarth: install the alphaearthnemeton package (pobsteta/alphaearthnemeton) to enable this source."
  ),
  aef_active = list(
    fr = "Activ\u00e9 \u2014 N5 calcul\u00e9, B4 et L3 en mode signature si Sentinel-2 est absent",
    en = "Enabled \u2014 N5 computed, B4 and L3 in signature mode if Sentinel-2 is absent"
  ),
  aef_none = list(
    fr = "Non activ\u00e9 \u2014 N5 absent, B4 et L3 inchang\u00e9s",
    en = "Not enabled \u2014 N5 absent, B4 and L3 unchanged"
  ),
  aef_taille_avertissement = list(
    fr = "AlphaEarth : l'emprise des UGF couvre %s km\u00b2 (au-del\u00e0 de %s km\u00b2). Le t\u00e9l\u00e9chargement est estim\u00e9 \u00e0 environ %s Mo et peut \u00eatre long.",
    en = "AlphaEarth: the extent of the units covers %s km\u00b2 (above %s km\u00b2). The download is estimated at about %s MB and may take a while."
  ),
  aef_annee_utilisee = list(
    fr = "Ann\u00e9e AlphaEarth utilis\u00e9e : %s",
    en = "AlphaEarth year used: %s"
  ),
  aef_annee_n5 = list(
    fr = "N5 : signature AlphaEarth de l'ann\u00e9e %s.",
    en = "N5: AlphaEarth signature of year %s."
  ),
  aef_annee_etiq = list(
    fr = "AlphaEarth %s",
    en = "AlphaEarth %s"
  ),
  aef_fetch_echec = list(
    fr = "Signature AlphaEarth non disponible, N5 non calcul\u00e9 : %s",
    en = "AlphaEarth signature unavailable, N5 not computed: %s"
  ),
  task_production_ifn = list(
    fr = "Production IFN : localisation des sylvo\u00e9cor\u00e9gions et production du massif...",
    en = "IFN production: locating sylvoecoregions and massif production..."
  ),
  p2_ifn_label = list(
    fr = "Production de la sylvo\u00e9cor\u00e9gion (IFN)",
    en = "Production of the sylvoecoregion (IFN)"
  ),
  p2_ifn_unit = list(fr = "m\u00b3/ha/an", en = "m\u00b3/ha/yr"),
  p2_ifn_rse = list(fr = "RSE", en = "RSE"),
  p2_ifn_echelon = list(fr = "\u00e9chelon", en = "level"),
  p2_echelon_ser = list(fr = "sylvo\u00e9cor\u00e9gion", en = "sylvoecoregion"),
  p2_echelon_greco = list(
    fr = "grande r\u00e9gion \u00e9cologique (GRECO)",
    en = "large ecological region (GRECO)"
  ),
  p2_echelon_national = list(fr = "national", en = "national"),
  p2_nature_fay_herriot = list(
    fr = "valeur mod\u00e9lis\u00e9e (IFN + t\u00e9l\u00e9d\u00e9tection, Fay-Herriot)",
    en = "modelled value (IFN + remote sensing, Fay-Herriot)"
  ),
  p2_nature_direct = list(fr = "moyenne IFN brute", en = "raw IFN mean"),
  p2_ifn_not_station = list(
    fr = "Ce n'est pas la productivit\u00e9 de la station de l'UGF : toutes les UGF d'une m\u00eame sylvo\u00e9cor\u00e9gion re\u00e7oivent la m\u00eame valeur.",
    en = "This is not the site productivity of the UGF: every UGF in the same sylvoecoregion gets the same value."
  ),
  e1_flux_label = list(
    fr = "Bois-\u00e9nergie de la production r\u00e9colt\u00e9e",
    en = "Fuelwood from the harvested production"
  ),
  e1_mode_ressource_flux = list(
    fr = "E1 en mode flux : la r\u00e9colte suit la production de la sylvo\u00e9cor\u00e9gion (part r\u00e9colt\u00e9e : {taux}).",
    en = "E1 in flux mode: the harvest follows the production of the sylvoecoregion (harvested share: {taux})."
  ),
  e1_mode_recolte_observee = list(
    fr = "Bois-\u00e9nergie issu de la r\u00e9colte actuelle de la SER",
    en = "Fuelwood from the current harvest of the SER"
  ),
  e1_recolte_observee_avert = list(
    fr = "Ce n'est pas un potentiel : production IFN \u00d7 taux de pr\u00e9l\u00e8vement IFN de la sylvo\u00e9cor\u00e9gion = r\u00e9colte observ\u00e9e, identique pour toutes les UGF.",
    en = "This is not a potential: IFN production \u00d7 IFN harvest rate of the sylvoecoregion = observed harvest, the same for every UGF."
  ),
  prod_massif_title = list(
    fr = "Production du massif (IFN)",
    en = "Production of the massif (IFN)"
  ),
  prod_massif_valeur = list(fr = "Production", en = "Production"),
  prod_massif_surface = list(fr = "Surface", en = "Area"),
  prod_massif_placettes = list(fr = "Placettes IFN", en = "IFN plots"),
  prod_massif_poids_direct = list(
    fr = "Poids des placettes du massif",
    en = "Weight of the massif's plots"
  ),
  prod_massif_bordure = list(
    fr = "Part en bordure (flou IFN de 700 m)",
    en = "Edge share (700 m IFN blurring)"
  ),
  prod_massif_poids_faible = list(
    fr = "Poids des placettes inf\u00e9rieur \u00e0 0,2 : la valeur est essentiellement celle de la sylvo\u00e9cor\u00e9gion, pas une mesure propre au massif.",
    en = "Plot weight below 0.2: the value is essentially the sylvoecoregion's, not a measurement of the massif itself."
  ),
  prod_massif_bordure_elevee = list(
    fr = "Part en bordure \u00e9lev\u00e9e : le massif est petit au regard du floutage des coordonn\u00e9es publiques de l'IFN.",
    en = "High edge share: the massif is small compared with the blurring of the public IFN coordinates."
  ),
  prod_massif_petit = list(
    fr = "Sous quelques milliers d'hectares, pr\u00e9f\u00e9rez la valeur de la sylvo\u00e9cor\u00e9gion (P2).",
    en = "Below a few thousand hectares, prefer the sylvoecoregion value (P2)."
  ),
  prod_massif_predicteur = list(
    fr = "Pr\u00e9vision de r\u00e9f\u00e9rence",
    en = "Reference prediction"
  ),
  prod_predicteur_ser = list(
    fr = "Sylvo\u00e9cor\u00e9gion",
    en = "Sylvoecoregion"
  ),
  prod_predicteur_hybride = list(
    fr = "Sylvo\u00e9cor\u00e9gion corrig\u00e9e par la hauteur FORMS-T %s et l'altitude du massif",
    en = "Sylvoecoregion corrected by the FORMS-T %s height and the altitude of the massif"
  ),
  prod_massif_hors_calibrage = list(
    fr = "Surface hors de la plage calibr\u00e9e (22 500 \u00e0 1 000 000 ha) : la variance est extrapol\u00e9e, la RSE est indicative.",
    en = "Area outside the calibrated range (22,500 to 1,000,000 ha): the variance is extrapolated, the RSE is indicative."
  ),
  prod_massif_sans_placette = list(
    fr = "Aucune placette IFN dans le massif : la valeur est une pr\u00e9vision, pas une mesure.",
    en = "No IFN plot in the massif: the value is a prediction, not a measurement."
  ),
  prod_ratio_title = list(
    fr = "Ratio pr\u00e9l\u00e8vement / production",
    en = "Harvest / production ratio"
  ),
  prod_ratio_col_ser = list(fr = "SER", en = "SER"),
  prod_ratio_col_def = list(fr = "D\u00e9finition", en = "Definition"),
  prod_ratio_col_ratio = list(fr = "Ratio", en = "Ratio"),
  prod_ratio_def_ign = list(
    fr = "IGN (tous les arbres coup\u00e9s)",
    en = "IGN (all felled trees)"
  ),
  prod_ratio_def_vidange = list(
    fr = "Vidange (coup\u00e9s et sortis)",
    en = "Extraction (felled and taken out)"
  ),
  prod_ratio_avert = list(
    fr = "Biais connu d'environ +10 % (0,68 au niveau national contre 0,61 publi\u00e9 par l'IGN) : un ratio l\u00e9g\u00e8rement sup\u00e9rieur \u00e0 1 ne prouve pas une d\u00e9capitalisation.",
    en = "Known bias of about +10 % (0.68 nationally against 0.61 published by IGN): a ratio slightly above 1 does not prove decapitalisation."
  ),
  acc_params_where = list(
    fr = "\u00c0 modifier dans Param\u00e8tres \u203a Sources & param\u00e8tres.",
    en = "Change it in Settings \u203a Sources & settings."
  ),
  acc_export_gpkg_busy = list(
    fr = "G\u00e9n\u00e9ration du GeoPackage\u2026",
    en = "Generating the GeoPackage\u2026"
  ),
  # Calibrages de la Desserte, deplaces du sidebar de la Carte de desserte.
  dess_params_section = list(
    fr = "Desserte \u2014 emprise et co\u00fbt",
    en = "Road network \u2014 extent and cost"
  ),
  dess_params_hint = list(
    fr = paste0(
      "Ce que l'on acquiert (tampon), ce que l'on consid\u00e8re desservi ",
      "(distance de d\u00e9bardage) et jusqu'o\u00f9 l'on construit (pente ",
      "maximale). R\u00e9gl\u00e9s une fois par massif, conserv\u00e9s avec ",
      "le projet ; seul le choix du moteur reste dans l'onglet Desserte."
    ),
    en = paste0(
      "What gets acquired (buffer), what counts as served (skidding ",
      "distance) and how far one builds (maximum slope). Set once per forest ",
      "and stored with the project; only the engine choice stays in the Road ",
      "network tab."
    )
  ),
  dess_params_save = list(
    fr = "Enregistrer les param\u00e8tres",
    en = "Save settings"
  ),
  dess_params_saved = list(
    fr = "Desserte : param\u00e8tres enregistr\u00e9s",
    en = "Road network: settings saved"
  ),
  dess_params_where = list(
    fr = "\u00c0 modifier dans Param\u00e8tres \u203a Sources & param\u00e8tres.",
    en = "Change them in Settings \u203a Sources & settings."
  ),
  dess_export_gpkg_busy = list(
    fr = "G\u00e9n\u00e9ration du GeoPackage\u2026",
    en = "Generating the GeoPackage\u2026"
  ),
  # Libelles courts du rappel de sidebar : les libelles complets portent leur
  # unite entre parentheses, illisibles cote a cote sur une seule ligne.
  dess_buffer_short = list(fr = "Tampon", en = "Buffer"),
  dess_skidding_short = list(fr = "D\u00e9bardage", en = "Skidding"),
  dess_pente_max_short = list(fr = "Pente max", en = "Max slope"),
  dess_part_primaire_short = list(fr = "Part primaire", en = "Primary share"),
  dess_part_secondaire_short = list(fr = "Part secondaire", en = "Secondary share"),
  dess_part_primaire = list(fr = "Part primaire (% de la longueur)", en = "Primary share (% of length)"),
  dess_part_secondaire = list(fr = "Part secondaire (% de la longueur)", en = "Secondary share (% of length)"),
  dess_part_primaire_help = list(
    fr = "Le flux d\u2019un tron\u00e7on est le volume total mobilisable cumul\u00e9 de l\u2019amont jusqu\u2019\u00e0 la sortie du massif, sur l\u2019horizon du typage. Les tron\u00e7ons au flux le plus fort, qui cumulent cette part de la longueur du r\u00e9seau, deviennent primaires. Le classement est relatif au r\u00e9seau du projet : il ne d\u00e9pend ni du taux de pr\u00e9l\u00e8vement ni de l\u2019horizon. La valeur par d\u00e9faut (10 %) est un exemple provisoire, sans source publi\u00e9e.",
    en = "A segment\u2019s flux is the total mobilisable volume accumulated from upstream down to the massif outlet, over the typing horizon. The segments with the highest flux, together making up this share of the network length, become primary. The ranking is relative to the project\u2019s network: it does not depend on the harvest rate or the horizon. The default (10 %) is a provisional example with no published source."),
  dess_part_secondaire_help = list(
    fr = "Part de la longueur du r\u00e9seau qui devient secondaire : les tron\u00e7ons au flux le plus fort juste apr\u00e8s les primaires (le reste est tertiaire). Primaire + secondaire ne doivent pas d\u00e9passer 100 %. Le classement est relatif au r\u00e9seau du projet, ind\u00e9pendant du taux et de l\u2019horizon. La valeur par d\u00e9faut (30 %) est un exemple provisoire, sans source publi\u00e9e. Des flux \u00e9gaux re\u00e7oivent la m\u00eame classe : les parts obtenues, affich\u00e9es apr\u00e8s le typage, peuvent donc s\u2019\u00e9carter des parts demand\u00e9es.",
    en = "Share of the network length that becomes secondary: the segments with the highest flux just after the primary ones (the rest is tertiary). Primary + secondary must not exceed 100 %. The ranking is relative to the project\u2019s network, independent of the rate and the horizon. The default (30 %) is a provisional example with no published source. Equal fluxes get the same class: the obtained shares, shown after typing, can therefore differ from the requested ones."),
  dess_typage_aucun_flux = list(
    fr = "Aucun tron\u00e7on ne porte de flux de bois : tout le r\u00e9seau reste tertiaire.",
    en = "No segment carries any wood flux: the whole network stays tertiary."),
  dess_typage_aucun_flux_classe = list(
    fr = "Aucun tron\u00e7on class\u00e9 ne porte de flux de bois : tout le r\u00e9seau class\u00e9 reste tertiaire.",
    en = "No classified segment carries any wood flux: the whole classified network stays tertiary."),
  dess_typage_parts_nulles_classe = list(
    fr = "Parts demand\u00e9es : primaire %s %%, secondaire %s %% : aucun tron\u00e7on primaire ni secondaire, tout le r\u00e9seau class\u00e9 reste tertiaire.",
    en = "Requested shares: primary %s %%, secondary %s %%: no primary or secondary segment, the whole classified network stays tertiary."),
  dess_typage_legende_primaire = list(fr = "Primaire", en = "Primary"),
  dess_typage_legende_secondaire = list(fr = "Secondaire", en = "Secondary"),
  dess_typage_legende_tertiaire = list(fr = "Tertiaire", en = "Tertiary"),
  dess_typage_legende_indetermine = list(fr = "Ind\u00e9termin\u00e9", en = "Undetermined"),
  dess_typage_col_part = list(fr = "Part", en = "Share"),
  dess_typage_seuils_deduits = list(
    fr = "Parts demand\u00e9es : primaire %s %%, secondaire %s %%. Seuils de flux d\u00e9duits : secondaire \u2265 %s m\u00b3, primaire \u2265 %s m\u00b3.",
    en = "Requested shares: primary %s %%, secondary %s %%. Derived flux thresholds: secondary \u2265 %s m\u00b3, primary \u2265 %s m\u00b3."),
  dess_typage_indetermine = list(
    fr = "Ind\u00e9termin\u00e9",
    en = "Undetermined"
  ),
  dess_typage_indetermine_note = list(
    fr = "Parts calcul\u00e9es sur la seule longueur class\u00e9e. Ind\u00e9termin\u00e9 : le volume d'une parcelle manque.",
    en = "Shares computed on the classified length only. Undetermined: a parcel volume is missing."
  ),
  dess_typage_parts_nulles = list(
    fr = "Parts demand\u00e9es : primaire %s %%, secondaire %s %% : aucun tron\u00e7on primaire ni secondaire, tout le r\u00e9seau reste tertiaire.",
    en = "Requested shares: primary %s %%, secondary %s %%: no primary or secondary segment, the whole network stays tertiary."),
  dess_typage_seuils_sans_primaire = list(
    fr = "Parts demand\u00e9es : primaire %s %%, secondaire %s %%. Seuil de flux d\u00e9duit : secondaire \u2265 %s m\u00b3 ; aucun tron\u00e7on primaire.",
    en = "Requested shares: primary %s %%, secondary %s %%. Derived flux threshold: secondary \u2265 %s m\u00b3; no primary segment."),
  dess_typage_seuils_sans_secondaire = list(
    fr = "Parts demand\u00e9es : primaire %s %%, secondaire %s %%. Seuil de flux d\u00e9duit : primaire \u2265 %s m\u00b3 ; aucun tron\u00e7on secondaire.",
    en = "Requested shares: primary %s %%, secondary %s %%. Derived flux threshold: primary \u2265 %s m\u00b3; no secondary segment."),
  # Calibrages de la reGeneration, deplaces du sidebar de l'onglet.
  regen_params_section = list(
    fr = "reG\u00e9n\u00e9ration \u2014 ph\u00e9nologie et for\u00e7age",
    en = "reGeneration \u2014 phenology and forcing"
  ),
  regen_params_save = list(
    fr = "Enregistrer les param\u00e8tres",
    en = "Save settings"
  ),
  regen_params_saved = list(
    fr = "reG\u00e9n\u00e9ration : param\u00e8tres enregistr\u00e9s",
    en = "reGeneration: settings saved"
  ),
  regen_params_where = list(
    fr = "\u00c0 modifier dans Param\u00e8tres \u203a Sources & param\u00e8tres.",
    en = "Change them in Settings \u203a Sources & settings."
  ),
  # Etat normal d'un override vide : la valeur est DERIVEE de la donnee
  # (PAI LiDAR / SoilGrids). Ne jamais l'afficher comme un blanc ou un zero.
  regen_param_derived = list(fr = "d\u00e9riv\u00e9", en = "derived"),
  regen_params_hint = list(
    fr = paste0(
      "Ph\u00e9nologie du massif, param\u00e8tres experts, for\u00e7age ",
      "m\u00e9t\u00e9o et finesse du microclimat. R\u00e9gl\u00e9s une fois ",
      "par massif, conserv\u00e9s avec le projet ; appliqu\u00e9s au prochain ",
      "calcul. Le d\u00e9bourrement et la chute des feuilles ne concernent que ",
      "les peuplements feuillus."
    ),
    en = paste0(
      "Forest phenology, expert parameters, weather forcing and microclimate ",
      "resolution. Set once per forest and stored with the project; applied to ",
      "the next run. Budburst and leaf fall only concern deciduous stands."
    )
  ),
  sources_config_intro = list(
    fr = "Sources optionnelles du projet courant. Les sources Theia demandent des identifiants Theia valides (pas nemetonsar) ; hors couverture, l'indicateur correspondant reste vide sans faire \u00e9chouer le calcul.",
    en = "Optional sources for the current project. Theia sources require valid Theia credentials (nemetonsar does not); outside coverage the matching indicator stays empty without failing the computation."
  ),
  sources_need_project = list(
    fr = "Ouvrez ou cr\u00e9ez un projet pour configurer ces sources.",
    en = "Open or create a project to configure these sources."
  ),
  api_keys_fullscreen = list(
    fr = "Plein \u00e9cran",
    en = "Fullscreen"
  ),
  # LLM tab
  llm_config_intro = list(
    fr = "S\u00e9lectionnez le fournisseur LLM puis enregistrez sa cl\u00e9 API. Une seule cl\u00e9 par fournisseur ; les autres restent inchang\u00e9es.",
    en = "Pick the LLM provider then store its API key. One key per provider; the other ones stay untouched."
  ),
  llm_provider_label = list(
    fr = "Fournisseur",
    en = "Provider"
  ),
  llm_status_label = list(
    fr = "Cl\u00e9 API LLM",
    en = "LLM API key"
  ),
  # v0.51.8 - ligne resume au-dessus du selectInput (vue d'ensemble
  # " N/3 configures : Mistral, OpenAI ").
  llm_summary_configured_fmt = list(
    fr = "%d / %d fournisseurs configur\u00e9s : %s.",
    en = "%d of %d providers configured: %s."
  ),
  llm_summary_none_configured = list(
    fr = "Aucun fournisseur configur\u00e9.",
    en = "No provider configured yet."
  ),
  llm_status_ok = list(
    fr = "Configur\u00e9e pour %s.",
    en = "Configured for %s."
  ),
  llm_status_ko = list(
    fr = "Aucune cl\u00e9 configur\u00e9e pour %s.",
    en = "No key configured for %s."
  ),
  llm_status_source_env = list(
    fr = "Source : variable d'environnement %s.",
    en = "Source: environment variable %s."
  ),
  llm_status_source_file = list(
    fr = "Source : ~/.config/nemetonshiny/llm.json.",
    en = "Source: ~/.config/nemetonshiny/llm.json."
  ),
  llm_key_label = list(
    fr = "Cl\u00e9 API",
    en = "API key"
  ),
  llm_key_help = list(
    fr = "Stock\u00e9e dans ~/.config/nemetonshiny/llm.json (chmod 0600) et expos\u00e9e comme variable d'environnement dans la session R en cours.",
    en = "Stored in ~/.config/nemetonshiny/llm.json (chmod 0600) and exposed as an environment variable in the running R session."
  ),
  llm_key_save = list(
    fr = "Enregistrer la cl\u00e9",
    en = "Save key"
  ),
  llm_key_saved = list(
    fr = "Cl\u00e9 LLM enregistr\u00e9e.",
    en = "LLM key saved."
  ),
  llm_key_save_failed = list(
    fr = "\u00c9chec de l'enregistrement de la cl\u00e9 LLM.",
    en = "Failed to save the LLM key."
  ),
  llm_key_missing = list(
    fr = "Renseignez une cl\u00e9 API.",
    en = "Enter an API key."
  ),
  llm_key_configured_hint = list(
    fr = "Cl\u00e9 enregistr\u00e9e. Tu peux la modifier ou la supprimer.",
    en = "Key stored. You can edit or delete it."
  ),
  llm_key_edit = list(
    fr = "Modifier la cl\u00e9",
    en = "Edit key"
  ),
  llm_key_delete = list(
    fr = "Supprimer la cl\u00e9",
    en = "Delete key"
  ),
  llm_key_deleted = list(
    fr = "Cl\u00e9 LLM supprim\u00e9e.",
    en = "LLM key deleted."
  ),

  # Theia / DATA TERRA configuration (legacy keys preserved)
  # ============================================================
  theia_config_open = list(
    fr = "Configuration Theia / DATA TERRA",
    en = "Theia / DATA TERRA settings"
  ),
  theia_config_title = list(
    fr = "Sources de donn\u00e9es Theia / DATA TERRA",
    en = "Theia / DATA TERRA data sources"
  ),
  theia_config_intro = list(
    fr = "Theia / DATA TERRA fournit des donn\u00e9es satellitaires publiques (FORMSpoT, biophysique, sols, neige\u2026) utilis\u00e9es pour calculer les indicateurs en NDP 0.",
    en = "Theia / DATA TERRA provides public satellite data (FORMSpoT, biophysical, soil, snow\u2026) used to compute the indicators at NDP 0."
  ),
  theia_python_status_label = list(
    fr = "Pr\u00e9-requis Python / reticulate",
    en = "Python / reticulate prerequisite"
  ),
  theia_key_status_label = list(
    fr = "Cl\u00e9 API Theia",
    en = "Theia API key"
  ),
  theia_status_ready = list(
    fr = "Theia est pr\u00eat : les sources satellitaires sont accessibles.",
    en = "Theia is ready: satellite sources are accessible."
  ),
  theia_error_reticulate = list(
    fr = "Le paquet R 'reticulate' est absent. Installez-le pour acc\u00e9der aux sources Theia.",
    en = "The R package 'reticulate' is missing. Install it to access Theia sources."
  ),
  theia_error_python_modules = list(
    fr = "Modules Python 'teledetection' / 'pystac_client' indisponibles. Ils sont d\u00e9clar\u00e9s automatiquement par reticulate::py_require().",
    en = "Python modules 'teledetection' / 'pystac_client' unavailable. They are declared automatically by reticulate::py_require()."
  ),
  theia_error_no_key = list(
    fr = "Aucune cl\u00e9 API Theia configur\u00e9e. Renseignez-la ci-dessous.",
    en = "No Theia API key configured. Enter it below."
  ),
  # v0.46.4 - wording honnete du panel Theia config. theia_python_ok
  # remplace l'ancienne reutilisation de theia_status_ready qui
  # mentait sur la dispo des modules Python (cf. fix
  # theia_python_ready : on ne probe plus py_module_available, donc
  # " Python ok " signifie juste " reticulate installe ").
  theia_python_ok = list(
    fr = "reticulate est install\u00e9. Les modules Python (teledetection, pystac_client) sont provisionn\u00e9s automatiquement au premier acc\u00e8s Theia.",
    en = "reticulate is installed. The Python modules (teledetection, pystac_client) are provisioned automatically on first Theia access."
  ),
  theia_key_ok = list(
    fr = "Cl\u00e9 API Theia configur\u00e9e.",
    en = "Theia API key configured."
  ),
  # v0.46.4 - message diagnostic quand toute la config Theia est OK
  # (reticulate + cle) mais load_theia_source() echoue a l'execution.
  # Distinct de theia_error_no_key / theia_error_reticulate.
  theia_chm_load_failed = list(
    fr = "La cl\u00e9 API Theia est configur\u00e9e mais le chargement du CHM FORMSpoT a \u00e9chou\u00e9 (r\u00e9seau, environnement Python, ou aucune donn\u00e9e FORMSpoT pour cette zone). Voir les avertissements de t\u00e9l\u00e9chargement pour le d\u00e9tail.",
    en = "The Theia API key is configured but the FORMSpoT CHM download failed (network, Python environment, or no FORMSpoT data for this area). See the download warnings for details."
  ),
  theia_key_label_access = list(fr = "Cl\u00e9 d'acc\u00e8s (access key)", en = "Access key"),
  theia_key_label_secret = list(fr = "Cl\u00e9 secr\u00e8te (secret key)", en = "Secret key"),
  theia_key_help = list(
    fr = "Cr\u00e9ez une cl\u00e9 API sur https://gate.stac.teledetection.fr",
    en = "Create an API key at https://gate.stac.teledetection.fr"
  ),
  theia_key_save = list(fr = "Enregistrer la cl\u00e9", en = "Save key"),
  theia_key_saved = list(
    fr = "Cl\u00e9 API Theia enregistr\u00e9e.",
    en = "Theia API key saved."
  ),
  theia_key_save_failed = list(
    fr = "\u00c9chec de l'enregistrement de la cl\u00e9 API Theia.",
    en = "Failed to save the Theia API key."
  ),
  theia_key_missing = list(
    fr = "Renseignez la cl\u00e9 d'acc\u00e8s et la cl\u00e9 secr\u00e8te.",
    en = "Enter both the access key and the secret key."
  ),
  # v0.51.6 - sous-section "cle deja configuree" : Modifier / Supprimer.
  theia_key_configured_hint = list(
    fr = "Cl\u00e9 enregistr\u00e9e dans ~/.config/teledetection/.apikey (chmod 0600). Tu peux la modifier ou la supprimer.",
    en = "Key stored in ~/.config/teledetection/.apikey (chmod 0600). You can edit or delete it."
  ),
  theia_key_edit = list(
    fr = "Modifier la cl\u00e9",
    en = "Edit key"
  ),
  theia_key_delete = list(
    fr = "Supprimer la cl\u00e9",
    en = "Delete key"
  ),
  theia_key_deleted = list(
    fr = "Cl\u00e9 API Theia supprim\u00e9e.",
    en = "Theia API key deleted."
  ),
  theia_provenance_title = list(
    fr = "Provenance et licence des sources Theia",
    en = "Theia source provenance and licensing"
  ),
  theia_provenance_empty = list(
    fr = "M\u00e9tadonn\u00e9es de provenance indisponibles.",
    en = "Provenance metadata unavailable."
  ),
  theia_col_source = list(fr = "Source", en = "Source"),
  theia_col_provenance = list(fr = "Provenance", en = "Provenance"),
  theia_col_consumed_by = list(fr = "Indicateurs", en = "Consumed by"),
  theia_col_license = list(fr = "Licence", en = "License"),
  theia_chm_unavailable = list(
    fr = "CHM Theia FORMSpoT indisponible : pr\u00e9-requis Python ou cl\u00e9 API Theia manquant.",
    en = "Theia FORMSpoT CHM unavailable: missing Python prerequisite or Theia API key."
  ),
  compute_chm_required = list(
    fr = "Mod\u00e8le de hauteur de canop\u00e9e (CHM) indisponible. Les indicateurs Production (P1/P2/P3) et Bois-\u00e9nergie (E1) n\u00e9cessitent un CHM (Theia FORMSpoT, LiDAR HD ou Open-Canopy). Configurez la cl\u00e9 API Theia via le menu de configuration.",
    en = "Canopy height model (CHM) unavailable. The Production indicators (P1/P2/P3) and Wood energy (E1) require a CHM (Theia FORMSpoT, LiDAR HD or Open-Canopy). Configure the Theia API key via the settings menu."
  ),


  # ============================================================
  # NDP (Niveau De Precision)
  # ============================================================
  ndp_label = list(fr = "Niveau de Pr\u00e9cision", en = "Precision Level"),
  ndp_confidence = list(fr = "Confiance \u03c6", en = "Confidence \u03c6"),
  ndp_decouverte = list(fr = "D\u00e9couverte", en = "Discovery"),
  ndp_observation = list(fr = "Observation", en = "Observation"),
  ndp_exploration = list(fr = "Exploration", en = "Exploration"),
  ndp_diagnostic = list(fr = "Diagnostic", en = "Diagnostic"),
  ndp_jumeau = list(fr = "Jumeau num\u00e9rique", en = "Digital Twin"),
  ndp_tip_title = list(fr = "Niveau De Pr\u00e9cision (NDP)", en = "Precision Level (NDP)"),
  ndp_tip_subtitle = list(
    fr = "Mesure la qualit\u00e9 des donn\u00e9es d'entr\u00e9e, pas la compl\u00e9tude de l'analyse",
    en = "Measures input data quality, not analysis completeness"
  ),
  ndp_tip_intro = list(
    fr = "Le NDP \u00e9value la fiabilit\u00e9 des donn\u00e9es utilis\u00e9es pour calculer les indicateurs. Toutes les familles sont <strong>toujours</strong> calcul\u00e9es, mais avec une pr\u00e9cision croissante selon les sources disponibles.",
    en = "The NDP evaluates the reliability of data used to compute the indicators. All families are <strong>always</strong> calculated, but with increasing precision as better data sources become available."
  ),
  ndp_tip_levels_title = list(fr = "Les 5 niveaux", en = "The 5 levels"),
  ndp_tip_levels = list(
    fr = "<table style='width:100%; border-collapse:collapse; margin:6px 0; font-size:0.82rem;'><tr style='background:#e8f0e4;'><th style='padding:4px 6px; text-align:left;'>NDP</th><th style='padding:4px 6px; text-align:left;'>Nom</th><th style='padding:4px 6px; text-align:center;'>Poids</th><th style='padding:4px 6px; text-align:center;'>\u03c6</th></tr><tr><td style='padding:3px 6px;'><strong>0</strong></td><td>D\u00e9couverte</td><td style='text-align:center;'>1</td><td style='text-align:center;'>8.3%</td></tr><tr style='background:#f8f8f8;'><td style='padding:3px 6px;'><strong>1</strong></td><td>Observation</td><td style='text-align:center;'>1</td><td style='text-align:center;'>16.7%</td></tr><tr><td style='padding:3px 6px;'><strong>2</strong></td><td>Exploration</td><td style='text-align:center;'>2</td><td style='text-align:center;'>33.3%</td></tr><tr style='background:#f8f8f8;'><td style='padding:3px 6px;'><strong>3</strong></td><td>Diagnostic</td><td style='text-align:center;'>3</td><td style='text-align:center;'>58.3%</td></tr><tr><td style='padding:3px 6px;'><strong>4</strong></td><td>Jumeau</td><td style='text-align:center;'>5</td><td style='text-align:center;'>100%</td></tr></table>",
    en = "<table style='width:100%; border-collapse:collapse; margin:6px 0; font-size:0.82rem;'><tr style='background:#e8f0e4;'><th style='padding:4px 6px; text-align:left;'>NDP</th><th style='padding:4px 6px; text-align:left;'>Name</th><th style='padding:4px 6px; text-align:center;'>Weight</th><th style='padding:4px 6px; text-align:center;'>\u03c6</th></tr><tr><td style='padding:3px 6px;'><strong>0</strong></td><td>Discovery</td><td style='text-align:center;'>1</td><td style='text-align:center;'>8.3%</td></tr><tr style='background:#f8f8f8;'><td style='padding:3px 6px;'><strong>1</strong></td><td>Observation</td><td style='text-align:center;'>1</td><td style='text-align:center;'>16.7%</td></tr><tr><td style='padding:3px 6px;'><strong>2</strong></td><td>Exploration</td><td style='text-align:center;'>2</td><td style='text-align:center;'>33.3%</td></tr><tr style='background:#f8f8f8;'><td style='padding:3px 6px;'><strong>3</strong></td><td>Diagnostic</td><td style='text-align:center;'>3</td><td style='text-align:center;'>58.3%</td></tr><tr><td style='padding:3px 6px;'><strong>4</strong></td><td>Digital Twin</td><td style='text-align:center;'>5</td><td style='text-align:center;'>100%</td></tr></table>"
  ),
  ndp_tip_fibonacci_title = list(fr = "Pond\u00e9ration Fibonacci", en = "Fibonacci Weighting"),
  ndp_tip_fibonacci_text = list(
    fr = "L'indice g\u00e9n\u00e9ral est une moyenne pond\u00e9r\u00e9e par les poids de Fibonacci (1, 1, 2, 3, 5). Plus le NDP est \u00e9lev\u00e9, plus les indicateurs p\u00e8sent dans le score final. La suite de Fibonacci refl\u00e8te la croissance naturelle \u2014 chaque niveau apporte autant que les deux pr\u00e9c\u00e9dents combin\u00e9s.",
    en = "The general index is a weighted mean using Fibonacci weights (1, 1, 2, 3, 5). The higher the NDP, the more weight indicators carry in the final score. The Fibonacci sequence reflects natural growth \u2014 each level contributes as much as the two previous levels combined."
  ),
  ndp_tip_confidence_title = list(fr = "Confiance \u03c6 (nombre d'or)", en = "Confidence \u03c6 (golden ratio)"),
  ndp_tip_confidence_text = list(
    fr = "Le ratio \u03c6 exprime la confiance cumul\u00e9e : rapport du poids Fibonacci cumul\u00e9 sur le total (12). \u00c0 NDP 0 : 8.3% de confiance \u2014 \u00e0 NDP 4 : 100%. Ce ratio est affich\u00e9 sous le score global dans la barre de progression.",
    en = "The \u03c6 ratio expresses cumulative confidence: the ratio of cumulative Fibonacci weight to the total (12). At NDP 0: 8.3% confidence \u2014 at NDP 4: 100%. This ratio is displayed below the global score in the progress bar."
  ),
  ndp_tip_conclusion = list(
    fr = "L'application utilise des donn\u00e9es publiques (Sentinel-2, BD TOPO, LiDAR HD IGN). Le NDP augmente automatiquement lorsque des sources de meilleure r\u00e9solution sont disponibles (drone, inventaire terrain, scanner 3D).",
    en = "The application uses public data (Sentinel-2, BD TOPO, IGN LiDAR HD). The NDP increases automatically when higher-resolution data sources become available (drone, field inventory, 3D scanner)."
  ),

  # ============================================================
  # Authentication
  # ============================================================
  auth_anonymous = list(fr = "Anonyme", en = "Anonymous"),
  auth_login = list(fr = "Se connecter", en = "Sign in"),
  auth_logout = list(fr = "Se d\u00e9connecter", en = "Sign out"),
  auth_logged_as = list(fr = "Connect\u00e9 en tant que", en = "Signed in as"),

  # UG (Management Units) translations
  tab_ug = list(fr = "Unit\u00e9s de Gestion Foresti\u00e8res", en = "Forest Management Units"),
  ug_sidebar_title = list(fr = "Carte UGF", en = "UGF Map"),
  ug_table_sidebar_title = list(fr = "Tableau UGF", en = "UGF Table"),
  ug_title = list(fr = "Unit\u00e9s de Gestion Foresti\u00e8res (UGF)", en = "Forest Management Units (UGF)"),
  ug_table_title = list(fr = "Tableau des unit\u00e9s de gestion foresti\u00e8re", en = "Table of forest management units"),
  ug_merge = list(fr = "Regrouper", en = "Merge"),
  ug_split = list(fr = "Dissocier", en = "Split"),
  ug_rename = list(fr = "Renommer", en = "Rename"),
  ug_group = list(fr = "Groupe d'am\u00e9nagement", en = "Management group"),
  ug_apply_group = list(fr = "Appliquer le groupe", en = "Apply group"),
  # --- Type de gestion declare par UGF + effet de la gestion (mission 067) ---
  ug_gestion = list(fr = "Type de gestion", en = "Management type"),
  ug_gestion_apply = list(fr = "Appliquer le type de gestion", en = "Apply management type"),
  ug_gestion_maj_fmt = list(fr = "Type de gestion mis \u00e0 jour pour %d UG",
                            en = "Management type updated for %d management units"),
  ug_gestion_refuse = list(fr = "Type de gestion inconnu : il doit venir de la liste.",
                           en = "Unknown management type: it must come from the list."),
  ug_gestion_reguliere = list(fr = "R\u00e9guli\u00e8re", en = "Even-aged (regular)"),
  ug_gestion_irreguliere = list(fr = "Irr\u00e9guli\u00e8re (futaie jardin\u00e9e / continue)",
                                en = "Uneven-aged (selection / continuous cover)"),
  ug_gestion_taillis = list(fr = "Taillis", en = "Coppice"),
  ug_gestion_taillis_sous_futaie = list(fr = "Taillis sous futaie", en = "Coppice with standards"),
  ug_gestion_libre_evolution = list(fr = "Libre \u00e9volution", en = "Free evolution (no management)"),
  ug_gestion_non_renseigne = list(fr = "Non renseign\u00e9", en = "Not stated"),
  ug_vocation = list(fr = "Vocation (P4)",
    en = "Vocation (P4)"),
  ug_vocation_aucune = list(fr = "Non renseign\u00e9e",
    en = "Not stated"),
  ug_vocation_apply = list(fr = "Appliquer vocation et perte saisie",
    en = "Apply vocation and entered loss"),
  ug_vocation_maj_fmt = list(fr = "Vocation mise \u00e0 jour pour %d UG",
    en = "Vocation updated for %d UG"),
  ug_vocation_refuse = list(fr = "Vocation inconnue : elle doit venir de la liste.",
    en = "Unknown vocation: it must come from the list."),
  ug_perte_saisie = list(fr = "Perte saisie (% par an, facultatif)",
    en = "Entered loss (% per year, optional)"),
  ug_perte_saisie_refuse = list(fr = "Perte saisie invalide : elle doit \u00eatre comprise entre 0 et 100 % par an.",
    en = "Invalid entered loss: it must be between 0 and 100 % per year."),
  p4_prix_ouvrir = list(fr = "Prix du bois sur pied (P4)",
    en = "Standing timber prices (P4)"),
  p4_prix_titre = list(fr = "Prix du bois sur pied (P4)",
    en = "Standing timber prices (P4)"),
  p4_prix_provisoire = list(fr = "Prix provisoires, en \u20ac/m\u00b3 : ils servent \u00e0 calculer P4 et ne sont jamais appliqu\u00e9s d'office. Une essence sans prix de r\u00e9f\u00e9rence reste \u00e0 saisir.",
    en = "Provisional prices, in EUR/m\u00b3: they feed P4 and are never applied by default. A species with no reference price stays to be entered."),
  p4_prix_aucune_essence = list(fr = "Aucune essence enregistr\u00e9e avec ce projet. Lancez %s : c'est un recalcul complet de tous les indicateurs, qui enregistre l'essence de la BD For\u00eat.",
    en = "No species saved with this project. Run %s: this is a full recomputation of all indicators, which saves the BD For\u00eat species."),
  p4_prix_prerempli_depuis = list(fr = "Pr\u00e9-remplir depuis",
    en = "Pre-fill from"),
  p4_prix_foret_privee = list(fr = "For\u00eat priv\u00e9e",
    en = "Private forest"),
  p4_prix_foret_publique = list(fr = "For\u00eat publique (ONF)",
    en = "Public forest (ONF)"),
  p4_prix_categorie_onf = list(fr = "Cat\u00e9gorie (ONF)",
    en = "Category (ONF)"),
  p4_prix_gen_feuillus = list(fr = "Feuillus (sans essence dominante)",
    en = "Broadleaves (no dominant species)"),
  p4_prix_gen_coniferes = list(fr = "Conif\u00e8res (sans essence dominante)",
    en = "Conifers (no dominant species)"),
  p4_prix_gen_aide = list(fr = "Formation BD For\u00eat sans essence dominante : prix \u00e0 saisir.",
    en = "BD For\u00eat formation with no dominant species: price to be entered."),
  p4_prix_prerempli = list(fr = "Pr\u00e9-remplir",
    en = "Pre-fill"),
  p4_prix_prerempli_fmt = list(fr = "Pr\u00e9-remplissage fait : %d prix ajout\u00e9s, %d remplac\u00e9s (venus d'une r\u00e9f\u00e9rence), %d gard\u00e9s (saisis par vous, non modifi\u00e9s).",
    en = "Pre-fill done: %d prices added, %d replaced (they came from a reference), %d kept (typed by you, not changed)."),
  p4_prix_cat_diametre_ugf = list(fr = "selon le diam\u00e8tre de l'UGF",
    en = "by UGF diameter"),
  p4_prix_regle_onf = list(
    fr = "For\u00eat publique : le prix ONF de chaque UGF est celui de la classe de diam\u00e8tre de l'UGF (diam\u00e8tre moyen quadratique des tiges de l'inventaire). Sans diam\u00e8tre mesur\u00e9, le prix toutes grosseurs s'applique. For\u00eat priv\u00e9e : une seule cat\u00e9gorie est publi\u00e9e (moyenne), rien ne change. Un prix saisi \u00e0 la main l'emporte toujours et vaut pour toutes les UGF.",
    en = "Public forest: the ONF price of each UGF is that of the UGF's diameter class (quadratic mean diameter of the inventoried stems). Without a measured diameter the all-sizes price applies. Private forest: a single category is published (average), nothing changes. A price typed by hand always wins and holds for every UGF."),
  p4_prix_sans_diametre_fmt = list(
    fr = "Prix toutes grosseurs : pas de diam\u00e8tre mesur\u00e9 pour %d UGF.",
    en = "All-sizes price: no measured diameter for %d UGF."),
  p4_prix_ugf_titre = list(fr = "Diam\u00e8tre et cat\u00e9gorie de prix par UGF (essence qui fixe le prix)",
    en = "Diameter and price category per UGF (species that sets the price)"),
  p4_prix_ugf_col_ugf = list(fr = "UGF", en = "UGF"),
  p4_prix_ugf_fixe = list(fr = "%d UGF garde son prix enregistr\u00e9, ind\u00e9pendant du diam\u00e8tre.",
    en = "%d UGF keeps its recorded price, independent of diameter."),
  p4_prix_ugf_fixes = list(fr = "%d UGF gardent leur prix enregistr\u00e9, ind\u00e9pendant du diam\u00e8tre.",
    en = "%d UGF keep their recorded price, independent of diameter."),
  p4_prix_ugf_col_diametre = list(fr = "Diam\u00e8tre (cm)", en = "Diameter (cm)"),
  p4_prix_ugf_col_source = list(fr = "Source du diam\u00e8tre", en = "Diameter source"),
  p4_prix_ugf_src_dg = list(fr = "inventaire, Dg \u00e0 l'hectare de %d tiges",
    en = "inventory, per-hectare Dg of %d stems"),
  p4_prix_ugf_src_dg_par_tige = list(fr = "inventaire en plein, Dg par tige de %d tiges",
    en = "full inventory, per-stem Dg of %d stems"),
  p4_prix_ugf_src_par_essence = list(fr = "Dg de l'essence \u00e0 l'hectare, %d tiges",
    en = "species per-hectare Dg, %d stems"),
  p4_prix_ugf_src_par_tige = list(fr = "Dg de l'essence par tige, inventaire en plein, %d tiges",
    en = "species per-stem Dg, full inventory, %d stems"),
  p4_prix_ugf_src_dg_ugf = list(fr = "trop peu de tiges de l'essence (%d) : Dg de toute l'UGF",
    en = "too few stems of the species (%d): Dg of the whole UGF"),
  p4_prix_ugf_src_dg_ugf_defaut = list(fr = "essence absente de l'inventaire (%d tiges dans l'UGF) : Dg de l'UGF",
    en = "species not in the inventory (%d stems in the UGF): UGF Dg"),
  p4_prix_ugf_src_moyenne = list(fr = "inventaire, moyenne de %d tiges",
    en = "inventory, mean of %d stems"),
  p4_prix_ugf_src_aucune = list(fr = "aucun diam\u00e8tre mesur\u00e9",
    en = "no measured diameter"),
  p4_prix_ugf_col_classe = list(fr = "Classe de prix", en = "Price class"),
  p4_prix_ugf_classe_fmt = list(fr = "classe %d cm", en = "%d cm class"),
  p4_prix_ugf_vide = list(fr = "Aucun inventaire dans ce projet : toutes les UGF prennent le prix toutes grosseurs.",
    en = "No inventory in this project: every UGF takes the all-sizes price."),
  p4_prix_col_essence = list(fr = "Essence",
    en = "Species"),
  p4_prix_col_code = list(fr = "Code",
    en = "Code"),
  p4_prix_col_prix = list(fr = "Prix (\u20ac/m\u00b3)",
    en = "Price (EUR/m\u00b3)"),
  p4_prix_col_categorie = list(fr = "Cat\u00e9gorie",
    en = "Category"),
  p4_prix_col_source = list(fr = "Source",
    en = "Source"),
  p4_prix_col_annee = list(fr = "Ann\u00e9e",
    en = "Year"),
  p4_prix_col_licence = list(fr = "Licence",
    en = "Licence"),
  p4_prix_a_saisir = list(fr = "\u00e0 saisir",
    en = "to enter"),
  p4_prix_src_saisi = list(fr = "saisi",
    en = "entered"),
  p4_prix_src_privee_fmt = list(fr = "France Bois For\u00eat %s",
    en = "France Bois For\u00eat %s"),
  p4_prix_src_onf_fmt = list(fr = "ONF automne %s",
    en = "ONF autumn %s"),
  p4_prix_approchee = list(fr = "correspondance approch\u00e9e",
    en = "approximate match"),
  p4_prix_lic_autorisee = list(fr = "r\u00e9utilisation autoris\u00e9e",
    en = "reuse authorised"),
  p4_prix_pages_fmt = list(fr = "p. %s",
    en = "p. %s"),
  p4_prix_cat_moyenne = list(fr = "moyenne",
    en = "average"),
  p4_prix_cat_total = list(fr = "total",
    en = "total"),
  p4_prix_cat_50_et_plus = list(fr = "50 cm et plus",
    en = "50 cm and over"),
  p4_prix_cat_40_et_plus = list(fr = "40 cm et plus",
    en = "40 cm and over"),
  p4_prix_cat_30_45 = list(fr = "30 \u00e0 45 cm",
    en = "30 to 45 cm"),
  p4_prix_cat_30_35 = list(fr = "30 \u00e0 35 cm",
    en = "30 to 35 cm"),
  p4_prix_cat_25_et_plus = list(fr = "25 cm et plus",
    en = "25 cm and over"),
  p4_prix_cat_25_et_moins = list(fr = "25 cm et moins",
    en = "25 cm and under"),
  p4_prix_cat_20_et_moins = list(fr = "20 cm et moins",
    en = "20 cm and under"),
  p4_prix_err_nombre = list(fr = "un prix doit \u00eatre un nombre.",
    en = "a price must be a number."),
  p4_prix_err_fini = list(fr = "un prix doit \u00eatre un nombre fini.",
    en = "a price must be a finite number."),
  p4_prix_err_negatif = list(fr = "un prix ne peut pas \u00eatre n\u00e9gatif.",
    en = "a price cannot be negative."),
  p4_prix_err_generique = list(fr = "valeurs refus\u00e9es par le calcul de P4, v\u00e9rifiez les prix saisis.",
    en = "values refused by the P4 computation, check the entered prices."),
  p4_prix_sources_titre = list(fr = "Sources et licences :",
    en = "Sources and licences:"),
  p4_prix_enregistrer = list(fr = "Enregistrer",
    en = "Save"),
  p4_prix_annuler = list(fr = "Annuler",
    en = "Cancel"),
  p4_prix_enregistrement = list(fr = "Enregistrement des prix, P4 se recalcule...",
    en = "Saving prices, P4 is being recomputed..."),
  p4_prix_enregistre = list(fr = "Prix enregistr\u00e9s : P4 est recalcul\u00e9.",
    en = "Prices saved: P4 recomputed."),
  p4_prix_echec_fmt = list(fr = "Prix non enregistr\u00e9s : %s",
    en = "Prices not saved: %s"),
  p4_titre = list(fr = "Rendement net du risque (P4)",
    en = "Net yield after hazards (P4)"),
  p4_explication = list(fr = "Rendement brut = rendement net + pertes attendues. Valeurs provisoires du c\u0153ur (spec 072).",
    en = "Gross yield = net yield + expected losses. Provisional core values (spec 072)."),
  p4_vocation_production = list(fr = "Production",
    en = "Production"),
  p4_vocation_mixte = list(fr = "Mixte",
    en = "Mixed"),
  p4_vocation_protection = list(fr = "Protection",
    en = "Protection"),
  p4_vocation_accueil = list(fr = "Accueil du public",
    en = "Public access"),
  p4_vocation_naturalite = list(fr = "Naturalit\u00e9",
    en = "Naturalness"),
  p4_decision_capitaliser = list(fr = "Capitaliser",
    en = "Build up capital"),
  p4_decision_equilibre = list(fr = "\u00c9quilibre",
    en = "Balance"),
  p4_decision_recolter = list(fr = "R\u00e9colter",
    en = "Harvest"),
  p4_decision_surveiller = list(fr = "Surveiller",
    en = "Monitor"),
  p4_alea_incendie = list(fr = "Incendie",
    en = "Fire"),
  p4_alea_tempete = list(fr = "Temp\u00eate",
    en = "Storm"),
  p4_alea_secheresse_sanitaire = list(fr = "S\u00e9cheresse et sanitaire",
    en = "Drought and health"),
  p4_alea_abroutissement = list(fr = "Abroutissement",
    en = "Browsing"),
  p4_col_ugf = list(fr = "UGF",
    en = "UGF"),
  p4_col_vocation = list(fr = "Vocation",
    en = "Vocation"),
  p4_col_alea = list(fr = "Al\u00e9a",
    en = "Hazard"),
  p4_brut = list(fr = "Rendement brut",
    en = "Gross yield"),
  p4_pertes = list(fr = "Pertes attendues",
    en = "Expected losses"),
  p4_net = list(fr = "Rendement net",
    en = "Net yield"),
  p4_geometrique = list(fr = "Rendement g\u00e9om\u00e9trique",
    en = "Geometric yield"),
  p4_taux_exige = list(fr = "Taux exig\u00e9",
    en = "Required rate"),
  p4_decision = list(fr = "D\u00e9cision",
    en = "Decision"),
  p4_alea_dominant = list(fr = "Al\u00e9a dominant",
    en = "Dominant hazard"),
  p4_pareto = list(fr = "Pareto",
    en = "Pareto"),
  p4_pareto_domine = list(fr = "Domin\u00e9e",
    en = "Dominated"),
  p4_pareto_non_domine = list(fr = "Non domin\u00e9e",
    en = "Not dominated"),
  p4_signal_seulement = list(fr = "Signal seulement",
    en = "Signal only"),
  p4_signal_msg = list(fr = "Pr\u00e9cision insuffisante (NDP inf\u00e9rieur \u00e0 3) : P4 est un signal, pas une d\u00e9cision. Aucune d\u00e9cision de coupe n'est affich\u00e9e ; mesurer d'abord.",
    en = "Insufficient precision (NDP below 3): P4 is a signal, not a decision. No cutting decision is shown; measure first."),
  p4_synth_titre = list(fr = "Rendement net de la for\u00eat et risque de ruine",
    en = "Forest net yield and ruin risk"),
  p4_synth_net = list(fr = "Rendement net de la for\u00eat",
    en = "Forest net yield"),
  p4_synth_part_neg = list(fr = "Part du capital \u00e0 \u00e9cart n\u00e9gatif",
    en = "Share of capital below required rate"),
  p4_synth_pertes = list(fr = "Pertes attendues",
    en = "Expected losses"),
  p4_synth_alea = list(fr = "Al\u00e9a dominant",
    en = "Dominant hazard"),
  p4_ruine_titre = list(fr = "Risque de ruine, par al\u00e9a",
    en = "Ruin risk, by hazard"),
  p4_ruine_perte = list(fr = "Perte en cas de sinistre majeur",
    en = "Loss in a major event"),
  p4_ruine_part = list(fr = "Part du capital",
    en = "Share of capital"),
  p4_ruine_annees = list(fr = "Ann\u00e9es de gain net",
    en = "Years of net gain"),
  p4_ruine_proba = list(fr = "Probabilit\u00e9 sur l'horizon",
    en = "Probability over the horizon"),
  p4_ruine_concentrante = list(fr = "UGF concentrante",
    en = "Concentrating UGF"),
  p4_ruine_plafond = list(fr = "Plafond d'exposition",
    en = "Exposure ceiling"),
  p4_ruine_depasse = list(fr = "D\u00e9pass\u00e9",
    en = "Exceeded"),
  p4_ruine_ok = list(fr = "Respect\u00e9",
    en = "Respected"),
  p4_av_prix_absent = list(fr = "Prix du bois absents : capital et gain non calcul\u00e9s (\u00e0 renseigner dans %s \u203a %s, panneau lat\u00e9ral, bouton \u00ab %s \u00bb).",
    en = "No timber prices: capital and gain not computed (set them in %s \u203a %s, side panel, \"%s\" button)."),
  p4_av_prix_absent_n = list(fr = "Prix du bois absents pour %d UGF (%s) : capital et gain non calcul\u00e9s pour elles (\u00e0 renseigner dans %s \u203a %s, panneau lat\u00e9ral, bouton \u00ab %s \u00bb).",
    en = "No timber prices for %d UGF (%s): capital and gain not computed for them (set them in %s \u203a %s, side panel, \"%s\" button)."),
  p4_av_essences = list(fr = "essences : %s",
    en = "species: %s"),
  p4_av_sans_essence = list(fr = "%d sans essence",
    en = "%d without species"),
  p4_av_capital_invalide_n = list(fr = "Capital nul ou manquant sur %d UGF%s : P4 non calcul\u00e9 pour elles.",
    en = "Missing or zero capital on %d UGF%s: P4 not computed for them."),
  p4_av_ugf_liste = list(fr = "UGF : %s",
    en = "UGF: %s"),
  p4_av_sans_essence_ugf = list(fr = "P4 non calcul\u00e9 pour %d UGF sans essence connue%s : capital et gain non calcul\u00e9s pour elles. %s",
    en = "P4 not computed for %d UGF with no known species%s: capital and gain not computed for them. %s"),
  p4_av_aucune_essence = list(fr = "Aucune UGF n'a d'essence : pour enregistrer l'essence de la BD For\u00eat, lancez %s.",
    en = "No UGF has a species: to save the BD For\u00eat species, run %s."),
  p4_av_essence_bd_vide = list(fr = "La BD For\u00eat ne donne pas d'essence pour ces UGF : P4 ne peut pas y \u00eatre calcul\u00e9.",
    en = "The BD For\u00eat gives no species for these UGF: P4 cannot be computed for them."),
  p4p_err_colonnes = list(fr = "Le plan n'a pas pu \u00eatre pr\u00e9par\u00e9 : le capital et le gain de P4 manquent. Recalculez P4. Rien n'a \u00e9t\u00e9 \u00e9crit.",
    en = "The plan could not be prepared: the capital and gain of P4 are missing. Recompute P4. Nothing was written."),
  p4p_err_regles = list(fr = "Le c\u0153ur a refus\u00e9 les r\u00e8gles du projet. Rien n'a \u00e9t\u00e9 \u00e9crit.",
    en = "The core rejected the project rules. Nothing was written."),
  p4p_err_parametres = list(fr = "Le c\u0153ur a refus\u00e9 les param\u00e8tres P4 du projet. Rien n'a \u00e9t\u00e9 \u00e9crit.",
    en = "The core rejected the project P4 parameters. Nothing was written."),
  p4p_err_vocation = list(fr = "Une vocation de la gestion est inconnue du c\u0153ur. Rien n'a \u00e9t\u00e9 \u00e9crit.",
    en = "A management vocation is unknown to the core. Nothing was written."),
  p4p_err_preparation_inconnue = list(fr = "Le plan n'a pas pu \u00eatre pr\u00e9par\u00e9 (erreur inattendue, d\u00e9tail dans le journal de la session). Rien n'a \u00e9t\u00e9 \u00e9crit.",
    en = "The plan could not be prepared (unexpected error, details in the session log). Nothing was written."),
  p4_synth_net_aide = list(fr = "Rendement annuel net de la for\u00eat : gain de valeur moins pertes attendues, rapport\u00e9 au capital, pond\u00e9r\u00e9 par le capital de chaque UGF (surface x capital par hectare).",
    en = "Net yearly yield of the forest: value gain minus expected losses, relative to capital, weighted by each UGF's capital (area x capital per hectare)."),
  p4_synth_part_neg_aide = list(fr = "Part du capital de la for\u00eat port\u00e9e par les UGF dont le rendement net est inf\u00e9rieur au taux exig\u00e9 par leur vocation, au-del\u00e0 du seuil de d\u00e9cision.",
    en = "Share of the forest's capital held by UGF whose net yield is below the rate required by their vocation, beyond the decision threshold."),
  p4_synth_pertes_aide = list(fr = "Pertes annuelles attendues dues aux al\u00e9as, en euros par an, somm\u00e9es sur les UGF (taux de perte x capital).",
    en = "Expected yearly losses due to hazards, in euros per year, summed over UGF (loss rate x capital)."),
  p4_synth_alea_aide = list(fr = "Al\u00e9a qui pr\u00e9l\u00e8ve la plus grande part des pertes attendues de la for\u00eat.",
    en = "Hazard taking the largest share of the forest's expected losses."),
  p4_col_alea_aide = list(fr = "Al\u00e9a consid\u00e9r\u00e9 ; chaque ligne est un al\u00e9a, de port\u00e9e syst\u00e9mique ou localis\u00e9e.",
    en = "Hazard considered; each row is a hazard, systemic or localised in scope."),
  p4_ruine_perte_aide = list(fr = "Perte en euros si l'al\u00e9a frappe en grand : somme sur les UGF pour un al\u00e9a syst\u00e9mique, valeur de la plus touch\u00e9e pour un al\u00e9a localis\u00e9.",
    en = "Loss in euros if the hazard strikes hard: sum over UGF for a systemic hazard, the most affected one for a localised hazard."),
  p4_ruine_part_aide = list(fr = "Cette perte rapport\u00e9e au capital total de la for\u00eat.",
    en = "This loss relative to the forest's total capital."),
  p4_ruine_annees_aide = list(fr = "Nombre d'ann\u00e9es de gain net n\u00e9cessaires pour compenser cette perte ; vide quand le gain net est nul ou n\u00e9gatif.",
    en = "Number of years of net gain needed to make up for this loss; empty when the net gain is zero or negative."),
  p4_ruine_proba_aide = list(fr = "Probabilit\u00e9 que l'al\u00e9a survienne au moins une fois sur l'horizon de calcul.",
    en = "Probability that the hazard occurs at least once over the computation horizon."),
  p4_ruine_concentrante_aide = list(fr = "UGF qui porte la plus grande part de la perte, indiqu\u00e9e seulement quand le plafond d'exposition est d\u00e9pass\u00e9.",
    en = "UGF carrying the largest share of the loss, shown only when the exposure ceiling is exceeded."),
  p4_ruine_plafond_aide = list(fr = "Compare la part du capital expos\u00e9e \u00e0 la limite fix\u00e9e par les param\u00e8tres : \u00ab D\u00e9pass\u00e9 \u00bb si elle la franchit.",
    en = "Compares the share of capital exposed with the limit set in the parameters: \u201cExceeded\u201d if it is crossed."),
  p4_av_capital_invalide = list(fr = "Capital nul ou manquant sur certaines UGF : P4 non calcul\u00e9 pour elles.",
    en = "Missing or zero capital on some UGF: P4 not computed for them."),
  p4_av_score_manquant = list(fr = "Scores de risque manquants sur certaines UGF : P4 non calcul\u00e9 pour elles.",
    en = "Missing risk scores on some UGF: P4 not computed for them."),
  p4_av_p2_indice = list(fr = "P2 est un indice de station en m\u00e8tres, pas un accroissement : gain non calcul\u00e9.",
    en = "P2 is a site index in metres, not an increment: gain not computed."),
  p4_err_vocation = list(fr = "Vocation inconnue du fichier de param\u00e8tres du c\u0153ur.",
    en = "Vocation unknown to the core parameter file."),
  p4_err_norm = list(fr = "Scores de risque incoh\u00e9rents : ils doivent venir de la normalisation du c\u0153ur.",
    en = "Inconsistent risk scores: they must come from the core normalisation."),
  p4_non_declaree = list(fr = "Vocation non d\u00e9clar\u00e9e",
    en = "Vocation not declared"),
  p4_err_sans_source = list(fr = "P4 n'est pas calcul\u00e9 : les prix du bois ou le capital et le gain par UGF sont \u00e0 fournir.",
    en = "P4 is not computed: timber prices, or capital and gain per UGF, must be provided."),
  p4_export_sans = list(fr = "L'export est fait sans les colonnes P4 (P4 n'a pas pu \u00eatre calcul\u00e9).",
    en = "The export was made without the P4 columns (P4 could not be computed)."),
  ug_schema_futur = list(fr = "Les donn\u00e9es des UGF ont \u00e9t\u00e9 cr\u00e9\u00e9es par une version plus r\u00e9cente de l'application : mettez l'application \u00e0 jour. Le fichier est mis de c\u00f4t\u00e9, non effac\u00e9.",
    en = "The UGF data were created by a newer version of the application: please update it. The file was set aside, not deleted."),
  p4_err_generique = list(fr = "P4 n'a pas pu \u00eatre calcul\u00e9.",
    en = "P4 could not be computed."),
  p4p_titre = list(fr = "Plan d'actions P4",
    en = "P4 action plan"),
  p4p_explication = list(fr = "Le c\u0153ur calcule les options et les priorit\u00e9s ; l'IA choisit une option par UGF et r\u00e9dige. Rien n'est inscrit sans votre validation. R\u00e8gles provisoires du c\u0153ur (spec 072).",
    en = "The core computes the options and priorities; the AI picks one option per UGF and drafts. Nothing is recorded without your validation. Provisional core rules (spec 072)."),
  p4p_profil = list(fr = "Profil d'acteur",
    en = "Actor profile"),
  p4p_generer = list(fr = "R\u00e9diger le plan par IA",
    en = "Draft the plan with AI"),
  p4p_en_cours = list(fr = "R\u00e9daction en cours\u2026",
    en = "Drafting\u2026"),
  p4p_lance = list(fr = "R\u00e9daction du plan d'actions P4 lanc\u00e9e\u2026",
    en = "P4 action plan drafting started\u2026"),
  p4p_aucun = list(fr = "Aucun plan r\u00e9dig\u00e9 pour l'instant.",
    en = "No plan drafted yet."),
  p4p_sans_p4 = list(fr = "Le plan n'est pas disponible : P4 n'est pas calcul\u00e9 pour ce projet.",
    en = "The plan is unavailable: P4 is not computed for this project."),
  p4p_origine_llm = list(fr = "R\u00e9dig\u00e9 par l'IA",
    en = "Drafted by the AI"),
  p4p_origine_repli = list(fr = "Plan d\u00e9grad\u00e9 du c\u0153ur (sans r\u00e9daction)",
    en = "Degraded core plan (no drafting)"),
  p4p_repli_api = list(fr = "L'IA n'a pas r\u00e9pondu (cl\u00e9 absente ou erreur) : plan d\u00e9grad\u00e9 du c\u0153ur, sans r\u00e9daction.",
    en = "The AI did not answer (missing key or error): degraded core plan, no drafting."),
  p4p_repli_rejet = list(fr = "La r\u00e9ponse de l'IA n'a pas \u00e9t\u00e9 retenue (non conforme) : plan d\u00e9grad\u00e9 du c\u0153ur, sans r\u00e9daction.",
    en = "The AI's answer was not kept (non-conforming): degraded core plan, no drafting."),
  p4p_motifs = list(fr = "Motifs du rejet",
    en = "Reasons for the rejection"),
  p4r_reponse_illisible = list(fr = "r\u00e9ponse illisible",
    en = "unreadable answer"),
  p4r_action_illisible = list(fr = "action illisible",
    en = "unreadable action"),
  p4r_champ_manquant = list(fr = "champ manquant",
    en = "missing field"),
  p4r_champ_en_trop = list(fr = "champ non pr\u00e9vu",
    en = "unexpected field"),
  p4r_ugf_inconnue = list(fr = "UGF inconnue",
    en = "unknown UGF"),
  p4r_ugf_doublon = list(fr = "UGF r\u00e9pondue deux fois",
    en = "UGF answered twice"),
  p4r_reponse_sans_action = list(fr = "l'IA a r\u00e9pondu sans aucune action : relancer la r\u00e9daction",
    en = "the AI answered with no action at all: run the drafting again"),
  p4r_ugf_manquante = list(fr = "UGF sans r\u00e9ponse de l'IA (r\u00e9ponse incompl\u00e8te) : relancer la r\u00e9daction",
    en = "UGF without an answer from the AI (incomplete answer): run the drafting again"),
  p4r_statut_invalide = list(fr = "statut diff\u00e9rent de \u00ab proposee \u00bb",
    en = "status other than \"proposee\""),
  p4r_option_inventee = list(fr = "option non fournie pour cette UGF",
    en = "option not offered for this UGF"),
  p4r_signal_hors_acquisition = list(fr = "signal seulement : seule l'acquisition est permise",
    en = "signal only: only acquisition is allowed"),
  p4r_tableau_invalide = list(fr = "tableau inconnu",
    en = "unknown table"),
  p4r_tableau_incoherent = list(fr = "tableau incoh\u00e9rent (r\u00e9colte et coupes vont ensemble)",
    en = "incoherent table (harvest and cuts go together)"),
  p4r_coupe_hors_vocation = list(fr = "coupe hors vocation production ou mixte",
    en = "cut outside the production or mixed vocation"),
  p4r_texte_invalide = list(fr = "texte vide ou trop long",
    en = "empty or too long text"),
  p4r_annee_invalide = list(fr = "ann\u00e9e hors de l'horizon",
    en = "year outside the horizon"),
  p4r_conflit_profils_invalide = list(fr = "profils en conflit inconnus",
    en = "unknown conflicting profiles"),
  p4_opt_conserver = list(fr = "Conserver (statu quo)",
    en = "Keep (status quo)"),
  p4_opt_intervenir = list(fr = "Intervenir",
    en = "Intervene"),
  p4_opt_convertir = list(fr = "Convertir",
    en = "Convert"),
  p4_opt_acquisition = list(fr = "Acqu\u00e9rir des donn\u00e9es (inventaire de terrain)",
    en = "Acquire data (field inventory)"),
  p4t_coupes = list(fr = "Coupes",
    en = "Cuts"),
  p4t_travaux = list(fr = "Travaux",
    en = "Works"),
  p4t_aucun = list(fr = "Aucun",
    en = "None"),
  p4s_proposee = list(fr = "Propos\u00e9e",
    en = "Proposed"),
  p4s_validee = list(fr = "Accept\u00e9e",
    en = "Accepted"),
  p4s_abandonnee = list(fr = "Rejet\u00e9e",
    en = "Rejected"),
  p4p_accepter = list(fr = "Accepter",
    en = "Accept"),
  p4p_modifier = list(fr = "Modifier",
    en = "Edit"),
  p4p_rejeter = list(fr = "Rejeter",
    en = "Reject"),
  p4p_enregistrer = list(fr = "Enregistrer",
    en = "Save"),
  p4p_annuler = list(fr = "Annuler",
    en = "Cancel"),
  p4p_libelle = list(fr = "Intitul\u00e9",
    en = "Title"),
  p4p_annee = list(fr = "Ann\u00e9e ou p\u00e9riode (AAAA ou AAAA-AAAA)",
    en = "Year or period (YYYY or YYYY-YYYY)"),
  p4p_modifiee = list(fr = "Modifi\u00e9e",
    en = "Edited"),
  p4p_err_libelle = list(fr = "Intitul\u00e9 vide ou trop long.",
    en = "Empty or too long title."),
  p4p_err_annee = list(fr = "Ann\u00e9e ou p\u00e9riode hors de l'horizon du plan.",
    en = "Year or period outside the plan horizon."),
  p4p_err_sauvegarde = list(fr = "Le plan n'a pas pu \u00eatre enregistr\u00e9.",
    en = "The plan could not be saved."),
  p4p_plan_illisible = list(fr = "Le plan P4 enregistr\u00e9 est illisible ou d'une version plus r\u00e9cente : il est mis de c\u00f4t\u00e9, non effac\u00e9.",
    en = "The saved P4 plan is unreadable or from a newer version: it was set aside, not deleted."),
  p4p_justification = list(fr = "Justification",
    en = "Justification"),
  p4p_arbitrage = list(fr = "Arbitrage",
    en = "Trade-off"),
  p4p_conflit = list(fr = "Profils qui auraient choisi autrement",
    en = "Profiles that would have chosen otherwise"),
  p4p_regle = list(fr = "R\u00e8gle",
    en = "Rule"),
  p4p_garde = list(fr = "Garde-fou appliqu\u00e9",
    en = "Guard applied"),
  p4p_net_apres = list(fr = "P4 net apr\u00e8s l'option",
    en = "Net P4 after the option"),
  p4p_rang = list(fr = "Rang",
    en = "Rank"),
  p4p_manque = list(fr = "Manque \u00e0 gagner",
    en = "Shortfall"),
  p4p_arbitrage_axe = list(fr = "Arbitrage explicite : un axe prot\u00e9g\u00e9 est d\u00e9grad\u00e9",
    en = "Explicit trade-off: a protected axis is degraded"),
  p4p_liste_principal = list(fr = "Classement principal (ordre du c\u0153ur : rang et manque \u00e0 gagner)",
    en = "Main ranking (core order: rank and shortfall)"),
  p4p_liste_concentrante = list(fr = "UGF concentrant un al\u00e9a",
    en = "UGF concentrating a hazard"),
  p4p_liste_acquisition = list(fr = "Acquisitions de donn\u00e9es",
    en = "Data acquisitions"),
  p4p_liste_autre = list(fr = "Autres UGF (hors des listes de priorit\u00e9 du c\u0153ur)",
    en = "Other UGF (outside the core's priority lists)"),
  p4p_liste_sans_option = list(fr = "UGF sans option : actions candidates du c\u0153ur, \u00e0 valider",
    en = "UGF without option: the core's candidate actions, to be validated"),
  p4p_origine_coeur = list(fr = "Action du c\u0153ur",
    en = "Core action"),
  p4p_sans_choix = list(fr = "Option \u00e0 choisir",
    en = "Option to choose"),
  p4p_choisir_msg = list(fr = "Choisissez une option parmi celles du c\u0153ur avant d'accepter ou de modifier cette action.",
    en = "Choose one of the core's options before accepting or editing this action."),
  p4p_choisir = list(fr = "Choisir",
    en = "Choose"),
  p4p_choisie = list(fr = "Option choisie",
    en = "Chosen option"),
  p4p_dominee = list(fr = "domin\u00e9e",
    en = "dominated"),
  p4p_non_dominee = list(fr = "non domin\u00e9e",
    en = "not dominated"),
  p4p_effets = list(fr = "effets",
    en = "effects"),
  p4p_gain = list(fr = "gain de P4",
    en = "P4 gain"),
  p4p_err_option = list(fr = "Choisissez d'abord une option pour cette action.",
    en = "Choose an option for this action first."),
  p4p_concentrante = list(fr = "Concentre l'al\u00e9a",
    en = "Concentrates the hazard"),
  p4p_provisoire = list(fr = "R\u00e8gles et param\u00e8tres provisoires du c\u0153ur, \u00e0 relire par un forestier.",
    en = "Provisional core rules and parameters, to be reviewed by a forester."),
  p4p_versions = list(fr = "Param\u00e8tres v%s, r\u00e8gles v%s",
    en = "Parameters v%s, rules v%s"),
  p4p_sans_redaction = list(fr = "Sans r\u00e9daction : le c\u0153ur n'a pas calcul\u00e9 de justification.",
    en = "No drafting: the core computes no justification."),
  p4r_tableau_modifie = list(fr = "tableau diff\u00e9rent de celui du c\u0153ur pour cette option",
    en = "table different from the core's for this option"),
  p4p_repli_erreur = list(fr = "Une erreur est survenue pendant la r\u00e9daction : plan d\u00e9grad\u00e9 du c\u0153ur, sans r\u00e9daction.",
    en = "An error occurred while drafting: degraded core plan, without drafting."),
  p4p_err_generation = list(fr = "Le plan n'a pas pu \u00eatre g\u00e9n\u00e9r\u00e9. Rien n'a \u00e9t\u00e9 \u00e9crit.",
    en = "The plan could not be generated. Nothing was written."),
  p4p_err_preparation = list(fr = "Le c\u0153ur n'a pas pu pr\u00e9parer le plan (r\u00e8gles ou param\u00e8tres du projet refus\u00e9s). Rien n'a \u00e9t\u00e9 \u00e9crit.",
    en = "The core could not prepare the plan (project rules or parameters rejected). Nothing was written."),
  p4p_remplacer_titre = list(fr = "Remplacer le plan ?",
    en = "Replace the plan?"),
  p4p_remplacer_texte = list(fr = "Le plan courant contient des actions valid\u00e9es ou modifi\u00e9es. Une copie en sera gard\u00e9e dans le dossier data du projet avant de le remplacer.",
    en = "The current plan holds validated or modified actions. A copy is kept in the project's data folder before it is replaced."),
  p4p_remplacer = list(fr = "Remplacer le plan",
    en = "Replace the plan"),
  p4p_champ = list(fr = "%s : %s",
    en = "%s: %s"),
  p4p_par_an = list(fr = "%s/an",
    en = "%s/yr"),
  reconfort_emprise_base = list(fr = "Base de suivi injoignable : couche RECONFORT non affich\u00e9e.",
    en = "Monitoring database unreachable: RECONFORT layer not shown."),
  reconfort_emprise_manquante = list(fr = "Emprise de la zone de suivi introuvable : couche RECONFORT non affich\u00e9e.",
    en = "Monitoring zone footprint not found: RECONFORT layer not shown."),
  p4_onglet_rendement = list(fr = "Rendement net et risque de ruine",
    en = "Net yield and ruin risk"),
  p4_vide_projet = list(fr = "Ouvrez un projet pour voir son rendement P4 et son plan.",
    en = "Open a project to see its P4 yield and plan."),
  p4_vide_rendement = list(fr = "Rien \u00e0 montrer : P4 n'est pas calcul\u00e9. D\u00e9clarez la vocation des UGF (onglet \u00ab Tableau UGF \u00bb), puis lancez le calcul des indicateurs.",
    en = "Nothing to show: P4 is not computed. Declare the vocation of the management units (\"UGF Table\" tab), then compute the indicators."),
  p4_vide_plan = list(fr = "Pas encore de plan : P4 n'est pas calcul\u00e9. D\u00e9clarez la vocation des UGF (onglet \u00ab Tableau UGF \u00bb), calculez les indicateurs, puis revenez ici r\u00e9diger le plan.",
    en = "No plan yet: P4 is not computed. Declare the vocation of the management units (\"UGF Table\" tab), compute the indicators, then come back to draft the plan."),
  p4p_actions_sans_p4 = list(fr = "Les actions apparaissent quand P4 est calcul\u00e9.",
    en = "Actions appear once P4 is computed."),
  itin_poids_provisoires_court = list(fr = "Poids provisoires (d\u00e9tail)",
    en = "Provisional weights (details)"),
  itin_catalogue_court = list(fr = "Catalogue : %d itin\u00e9raire(s) sur %d \u00e0 sourcer (d\u00e9tail)",
    en = "Catalogue: %d of %d pathway(s) still to be sourced (details)"),
  rendement_plan_titre = list(fr = "Rendement et plan d'actions",
    en = "Yield and action plan"),
  eg_title = list(fr = "Ce que la gestion a produit sur ce massif",
                  en = "What management has produced on this forest"),
  eg_aide_titre = list(fr = "Que montre ce tableau ?", en = "What does this table show?"),
  eg_aide = list(
    fr = paste0(
      "<p><b>Ce qui est compar\u00e9.</b> Pour chaque famille d'indicateurs, la moyenne des UGF d'un type de gestion d\u00e9clar\u00e9 (S\u00e9lection \u203a Tableau UGF \u203a \u00ab Type de gestion \u00bb) face \u00e0 celle du type choisi comme r\u00e9f\u00e9rence.</p>",
      "<p><b>Comment.</b> \u00c0 station comparable quand des donn\u00e9es de station varient (production P2, altitude, pente, sylvo\u00e9cor\u00e9gion) ; sinon, comparaison non ajust\u00e9e, ce que le bandeau indique.</p>",
      "<p><b>Comment lire.</b> L'effet est la diff\u00e9rence de score avec la r\u00e9f\u00e9rence : positive, le type de gestion a un meilleur score que la r\u00e9f\u00e9rence. L'intervalle \u00e0 90 % dit la marge d'incertitude : s'il contient 0, aucune diff\u00e9rence n'est \u00e9tablie.</p>",
      "<p><b>Limite.</b> C'est une association observ\u00e9e sur ce massif, pas une preuve que la gestion en est la cause. Il faut au moins 10 UGF par type pour conclure.</p>"),
    en = paste0(
      "<p><b>What is compared.</b> For each indicator family, the mean of the units of a declared management type (Selection \u203a UGF table \u203a \"Management type\") against that of the type chosen as reference.</p>",
      "<p><b>How.</b> On a comparable site when site data vary (production P2, elevation, slope, forest ecoregion); otherwise an unadjusted comparison, which the banner states.</p>",
      "<p><b>How to read it.</b> The effect is the score difference from the reference: positive means the management type scores better than the reference. The 90 % interval gives the uncertainty: if it contains 0, no difference is established.</p>",
      "<p><b>Limit.</b> This is an association observed on this forest, not proof that management is the cause. At least 10 units per type are needed to conclude.</p>")),
  eg_intro = list(
    fr = "Compare, famille par famille, les UGF selon le type de gestion que vous avez d\u00e9clar\u00e9 (%s \u203a %s, panneau lat\u00e9ral, \u00ab %s \u00bb), \u00e0 station comparable. Calcul \u00e0 la demande : il peut prendre quelques dizaines de secondes.",
    en = "Compares management units family by family according to the management type you declared (%s \u203a %s, side panel, \"%s\"), on a comparable site. Computed on request: it may take a few dozen seconds."),
  eg_run = list(fr = "Calculer l'effet de la gestion", en = "Compute the effect of management"),
  eg_busy = list(fr = "Calcul en cours...", en = "Computing..."),
  eg_need_types = list(
    fr = "Renseignez le type de gestion d'au moins deux types diff\u00e9rents (%s \u203a %s, panneau lat\u00e9ral, \u00ab %s \u00bb) pour comparer. Les UGF \u00ab non renseign\u00e9 \u00bb ne comptent pas.",
    en = "State the management type for at least two different types (%s \u203a %s, side panel, \"%s\") to compare. Units marked \"not stated\" do not count."),
  eg_types_fmt = list(fr = "Types renseign\u00e9s : %s.", en = "Types stated: %s."),
  eg_running = list(fr = "Calcul de l'effet de la gestion en cours...",
                    en = "Computing the effect of management..."),
  eg_done = list(fr = "Effet de la gestion calcul\u00e9.", en = "Effect of management computed."),
  eg_error_fmt = list(fr = "Calcul impossible : %s", en = "Computation failed: %s"),
  eg_no_data = list(fr = "Aucun indicateur calcul\u00e9 pour ce projet : rien \u00e0 comparer.",
                    en = "No computed indicators for this project: nothing to compare."),
  eg_ref_fmt = list(fr = "R\u00e9f\u00e9rence de la comparaison : %s", en = "Comparison reference: %s"),
  eg_col_gestion = list(fr = "Type de gestion", en = "Management type"),
  eg_col_famille = list(fr = "Famille", en = "Family"),
  eg_col_ic = list(fr = "Intervalle \u00e0 90 %", en = "90 % interval"),
  eg_col_effet = list(fr = "Effet moyen", en = "Mean effect"),
  eg_col_n = list(fr = "UGF trait\u00e9es / r\u00e9f\u00e9rence", en = "Treated / reference units"),
  eg_toutes_familles = list(fr = "Toutes les familles", en = "All families"),
  eg_st_recouvrement = list(
    fr = "Recouvrement insuffisant : trop peu d'UGF comparables \u00e0 station \u00e9gale, pas de conclusion.",
    en = "Insufficient overlap: too few units comparable on site, no conclusion."),
  eg_st_trop_peu = list(
    fr = "Trop peu d'UGF pour ce type de gestion : pas de conclusion.",
    en = "Too few units for this management type: no conclusion."),
  eg_st_sans_variation = list(
    fr = "Aucune variation dans les deux groupes : diff\u00e9rence sans incertitude mesurable.",
    en = "No variation in either group: difference with no measurable uncertainty."),
  eg_st_inconnu = list(fr = "Calcul refus\u00e9 par le c\u0153ur.", en = "Computation refused by the core."),
  eg_ref_label = list(
    fr = "R\u00e9f\u00e9rence de la comparaison :",
    en = "Comparison reference:"
  ),
  eg_exclues_fmt = list(
    fr = "%d UGF sans type d\u00e9clar\u00e9, exclues.",
    en = "%d UGF with no declared type, excluded."
  ),
  eg_exclues_un = list(
    fr = "1 UGF sans type d\u00e9clar\u00e9, exclue.",
    en = "1 UGF with no declared type, excluded."
  ),
  eg_mention = list(fr = "Association ajust\u00e9e sur la station, pas une preuve causale.",
                    en = "Association adjusted for site, not causal proof."),
  eg_station_homogene = list(
    fr = "Station homog\u00e8ne selon les donn\u00e9es disponibles (covariables \u00e9cart\u00e9es : %s) : le calcul n'a pas de quoi comparer.",
    en = "Homogeneous site according to the available data (covariates dropped: %s): the computation has nothing to compare."),
  eg_non_ajuste = list(
    fr = "Comparaison non ajust\u00e9e : station homog\u00e8ne selon les donn\u00e9es disponibles (variables \u00e9cart\u00e9es : %s). Une diff\u00e9rence peut venir d'autre chose que la gestion.",
    en = "Unadjusted comparison: homogeneous site according to the available data (variables dropped: %s). A difference may come from something other than management."),
  eg_non_ajuste_sans_station = list(
    fr = "Comparaison non ajust\u00e9e. Aucune donn\u00e9e de station (P2, altitude, pente ou SER) : la diff\u00e9rence peut venir de la station autant que de la gestion.",
    en = "Unadjusted comparison. No site data (P2, elevation, slope or SER): the difference may come from the site as much as from management."),
  eg_non_ajuste_plafond = list(
    fr = "Comparaison non ajust\u00e9e sur la station : trop peu d'UGF compar\u00e9es pour ajouter les gradients de station (%d UGF, une covariable par %d UGF).",
    en = "Comparison not adjusted for site: too few units compared to add the site gradients (%d units, one covariate per %d units)."),
  eg_non_ajuste_exclusion = list(
    fr = "Comparaison non ajust\u00e9e sur la station : des UGF sans valeur de station feraient tomber un groupe sous %d UGF.",
    en = "Comparison not adjusted for site: units with no site value would bring a group below %d units."),
  eg_col_effet_brut = list(fr = "Diff\u00e9rence de moyennes (Welch, IC 90 %)",
                           en = "Difference in means (Welch, 90 % CI)"),
  eg_mention_non_ajuste = list(
    fr = "Diff\u00e9rence de moyennes brute, non ajust\u00e9e sur la station : pas une preuve causale.",
    en = "Raw difference in means, not adjusted for site: not causal proof."),
  eg_calcul_impossible_fmt = list(fr = "Calcul impossible (code : %s). Le d\u00e9tail est dans le journal.",
    en = "Computation failed (code: %s). Details are in the log."),
  eg_ecartees_fmt = list(fr = "Covariables de station \u00e9cart\u00e9es : %s.",
    en = "Site covariates dropped: %s."),
  eg_cov_hydric = list(fr = "hydric", en = "hydric"),
  eg_cov_bioclim = list(fr = "bioclim", en = "bioclim"),
  eg_ecart_au_dela_nombre_permis = list(fr = "au-del\u00e0 du nombre permis", en = "beyond the allowed number"),
  eg_ecart_exclusion_ugf = list(fr = "l'exclusion des UGF sans valeur laisserait trop peu d'UGF dans un groupe",
    en = "excluding units with no value would leave too few units in a group"),
  eg_station_ajuste = list(fr = "Ajust\u00e9 sur la station : %s (%s).",
    en = "Adjusted for site: %s (%s)."),
  eg_station_carte = list(fr = "carte %s", en = "%s map"),
  eg_station_ser = list(fr = "SER %s", en = "SER %s"),
  eg_station_non_validee = list(fr = "non valid\u00e9e", en = "not validated"),
  eg_station_extrapolee = list(fr = "part extrapol\u00e9e %s %%", en = "extrapolated share %s %%"),
  eg_station_sans_valeur = list(fr = "%d UGF sans valeur de station : exclues de la comparaison ajust\u00e9e.",
    en = "%d units with no site value: excluded from the adjusted comparison."),
  eg_station_sans_valeur_un = list(fr = "1 UGF sans valeur de station : exclue de la comparaison ajust\u00e9e.",
    en = "1 unit with no site value: excluded from the adjusted comparison."),
  eg_cov_P2 = list(fr = "production de la station (P2)", en = "site production (P2)"),
  eg_cov_ser = list(fr = "sylvo\u00e9cor\u00e9gion (SER)", en = "forest ecoregion (SER)"),
  eg_cov_altitude = list(fr = "altitude", en = "elevation"),
  eg_cov_pente = list(fr = "pente", en = "slope"),
  eg_ecart_constante = list(fr = "identique sur toutes les UGF", en = "same on every unit"),
  eg_ecart_peu_renseignee = list(fr = "trop peu renseign\u00e9e", en = "mostly missing"),
  eg_ecart_redondante_ser = list(fr = "production de la sylvo\u00e9cor\u00e9gion, redondante avec la SER",
    en = "ecoregion-level production, redundant with the SER"),
  eg_perime = list(fr = "Les types de gestion ont chang\u00e9 depuis le calcul : relancez-le.",
                   en = "Management types changed since the computation: run it again."),
  sd_title = list(fr = "Ce que les mod\u00e8les voient",
                  en = "What the models see"),
  sd_intro = list(
    fr = "Pour chaque indicateur d\u00e9j\u00e0 calcul\u00e9, mesure ce qu'un mod\u00e8le de fondation (AlphaEarth) en retrouve, par une r\u00e9gression de la signature moyenne de chaque UGF vers l'indicateur, lue en validation crois\u00e9e spatiale. Calcul \u00e0 la demande, sur la signature d\u00e9j\u00e0 acquise au dernier calcul : rien n'est t\u00e9l\u00e9charg\u00e9.",
    en = "For each indicator already computed, measures how much a foundation model (AlphaEarth) recovers of it, by regressing the mean signature of each unit on the indicator, read with spatial cross-validation. Computed on request, on the signature already acquired by the last computation: nothing is downloaded."),
  sd_run = list(fr = "Sonder les indicateurs", en = "Probe the indicators"),
  sd_busy = list(fr = "Calcul en cours...", en = "Computing..."),
  sd_running = list(fr = "Sondes des indicateurs en cours...", en = "Probing the indicators..."),
  sd_done = list(fr = "Sondes calcul\u00e9es.", en = "Probes computed."),
  sd_error_fmt = list(fr = "Sonder les indicateurs a \u00e9chou\u00e9 : %s", en = "Probing the indicators failed: %s"),
  sd_error_phrase_fmt = list(fr = "Sonder les indicateurs est impossible. %s", en = "Probing the indicators is not possible. %s"),
  sd_err_blocs = list(
    fr = "Validation crois\u00e9e spatiale impossible : les unit\u00e9s tiennent dans un seul bloc, la taille de bloc est trop grande pour cette emprise.",
    en = "Spatial cross-validation impossible: the units fall in a single block, the block size is too large for this area."),
  sd_err_inconnue = list(
    fr = "cause inattendue du calcul (le d\u00e9tail est au journal de l'application).",
    en = "unexpected cause (details are in the application log)."),
  sd_no_data = list(fr = "Aucun indicateur calcul\u00e9 pour ce projet : rien \u00e0 sonder.",
                    en = "No computed indicators for this project: nothing to probe."),
  sd_no_embedding = list(
    fr = "Aucune signature AlphaEarth pour ce projet : activez la source dans Sources & param\u00e8tres, puis relancez le calcul des indicateurs.",
    en = "No AlphaEarth signature for this project: switch the source on in Sources & parameters, then run the indicator computation again."),
  sd_source_fmt = list(fr = "Signature utilis\u00e9e : AlphaEarth, ann\u00e9e %s.",
                       en = "Signature used: AlphaEarth, year %s."),
  sd_perime = list(fr = "Les indicateurs ou la signature ont chang\u00e9 depuis le calcul : relancez-le.",
                   en = "The indicators or the signature changed since the computation: run it again."),
  sd_col_indicateur = list(fr = "Indicateur", en = "Indicator"),
  sd_col_famille = list(fr = "Famille", en = "Family"),
  sd_col_n = list(fr = "UGF", en = "Units"),
  sd_col_r2 = list(fr = "R\u00b2 (validation crois\u00e9e)", en = "R\u00b2 (cross-validated)"),
  sd_col_rmse = list(fr = "Erreur (RMSE, points sur 0-100)", en = "Error (RMSE, points on 0-100)"),
  sd_aef_eteint = list(fr = "Activez AlphaEarth dans Sources & param\u00e8tres pour sonder les indicateurs.", en = "Switch AlphaEarth on in Sources & parameters to probe the indicators."),
  sd_reponse_inattendue = list(fr = "R\u00e9ponse inattendue du c\u0153ur.", en = "Unexpected answer from the core."),
  sd_col_lecture = list(fr = "Lecture", en = "Reading"),
  sd_col_commune = list(fr = "Source commune", en = "Shared source"),
  sd_commune_oui = list(fr = "Oui : le R\u00b2 ne prouve rien", en = "Yes: the R\u00b2 proves nothing"),
  sd_lect_voit = list(fr = "Le mod\u00e8le le voit", en = "The model sees it"),
  sd_lect_partiel = list(fr = "Le mod\u00e8le le voit en partie", en = "The model sees it partly"),
  sd_lect_angle = list(fr = "Angle mort du mod\u00e8le", en = "Blind spot of the model"),
  sd_st_trop_peu = list(fr = "Trop peu d'UGF : pas de sonde.", en = "Too few units: no probe."),
  sd_st_variance = list(fr = "Aucune variation dans le projet : pas de sonde.",
                        en = "No variation in the project: no probe."),
  sd_st_absent = list(fr = "Indicateur absent du projet.", en = "Indicator absent from the project."),
  sd_st_inconnu = list(fr = "Sonde refus\u00e9e par le c\u0153ur.", en = "Probe refused by the core."),
  sd_seuils = list(
    fr = "Lecture (conventions, pas des lois) : le mod\u00e8le le voit si R\u00b2 \u2265 0,5 ; en partie de 0,2 \u00e0 0,5 ; angle mort sous 0,2. \u00ab Source commune \u00bb : l'indicateur est calcul\u00e9 \u00e0 partir de Sentinel-2, comme AlphaEarth ; un R\u00b2 \u00e9lev\u00e9 peut venir de cette entr\u00e9e commune, pas d'une compr\u00e9hension foresti\u00e8re.",
    en = "Reading (conventions, not laws): the model sees it if R\u00b2 \u2265 0.5; partly from 0.2 to 0.5; blind spot below 0.2. \"Shared source\": the indicator is computed from Sentinel-2, as AlphaEarth is; a high R\u00b2 may come from this shared input, not from forestry understanding."),
  sd_mention = list(
    fr = "Mesur\u00e9 sur ce projet seulement. Une sonde est un diagnostic, pas un estimateur : un bon R\u00b2 ne permet pas de remplacer l'indicateur par sa pr\u00e9diction.",
    en = "Measured on this project only. A probe is a diagnostic, not an estimator: a good R\u00b2 does not allow replacing the indicator by its prediction."),
  ug_surface = list(fr = "Surface", en = "Area"),
  ug_tenements = list(fr = "T\u00e8nements", en = "Tenements"),
  ug_cadastral_refs = list(fr = "R\u00e9f\u00e9rences cadastrales", en = "Cadastral references"),
  ug_composition = list(fr = "Composition cadastrale", en = "Cadastral composition"),
  ug_confirm_merge = list(fr = "Fusionner les %d UG s\u00e9lectionn\u00e9es ?", en = "Merge %d selected UGs?"),
  ug_label_prompt = list(fr = "Nom de la nouvelle UG", en = "New UG name"),
  ug_label_required = list(fr = "Le nom de l'UG est requis", en = "UG name is required"),
  ug_no_data = list(fr = "Aucune UG d\u00e9finie. Chargez un projet pour commencer.", en = "No UG defined. Load a project to start."),
  ug_select_hint = list(fr = "S\u00e9lectionnez une UG dans le tableau pour voir ses d\u00e9tails.", en = "Select a UG in the table to see its details."),
  ug_select_one = list(fr = "S\u00e9lectionnez une seule UG.", en = "Select exactly one UG."),
  ug_select_one_to_split = list(fr = "S\u00e9lectionnez une seule UG \u00e0 dissocier.", en = "Select exactly one UG to split."),
  ug_select_at_least_2 = list(fr = "S\u00e9lectionnez au moins 2 UG \u00e0 regrouper.", en = "Select at least 2 UGs to merge."),
  ug_cannot_split_single = list(fr = "Impossible de dissocier une UG avec un seul t\u00e8nement.", en = "Cannot split a UG with only one tenement."),
  ug_section_title = list(fr = "Unit\u00e9s de Gestion Foresti\u00e8res", en = "Forest Management Units"),
  ug_composition_title = list(fr = "Composition cadastrale", en = "Cadastral Composition"),
  ug_map_tab = list(fr = "Carte", en = "Map"),
  ug_table_tab = list(fr = "Tableau", en = "Table"),
  ug_map_click_hint = list(fr = "Cliquez sur les t\u00e8nements de la carte pour les s\u00e9lectionner, puis cr\u00e9ez une UG.", en = "Click on tenements on the map to select them, then create a UG."),
  ug_create_from_map = list(fr = "Cr\u00e9er une UGF depuis la s\u00e9lection", en = "Create UGF from selection"),
  ug_create_btn = list(fr = "Cr\u00e9er l'UG", en = "Create UG"),
  ug_create_confirm = list(fr = "Cr\u00e9er une UG avec %d t\u00e8nement(s) s\u00e9lectionn\u00e9(s) ?", en = "Create a UG with %d selected tenement(s)?"),
  ug_map_select_tenements_first = list(fr = "S\u00e9lectionnez des t\u00e8nements sur la carte d'abord.", en = "Select tenements on the map first."),
  ug_clear_selection = list(fr = "Effacer la s\u00e9lection", en = "Clear selection"),
  ug_import_split = list(fr = "Importer un d\u00e9coupage", en = "Import subdivision"),
  ug_export_split = list(fr = "Exporter le d\u00e9coupage", en = "Export subdivision"),
  ug_undo_split = list(fr = "Annuler le d\u00e9coupage", en = "Undo subdivision"),

  # ---- Import d'une liste de parcelles cadastrales (CSV) --------------------
  csv_import_btn = list(
    fr = "Importer un CSV de parcelles",
    en = "Import a parcel CSV"
  ),
  csv_import_replace_warn = list(
    fr = paste0(
      "Le projet courant \u00ab %s \u00bb sera <strong>supprim\u00e9</strong> ",
      "et remplac\u00e9 : parcelles, UGF, indicateurs, commentaires et exports. ",
      "Cette action est irr\u00e9versible."
    ),
    en = paste0(
      "The current project \u00ab %s \u00bb will be <strong>deleted</strong> ",
      "and replaced: parcels, UGFs, indicators, comments and exports. This ",
      "cannot be undone."
    )
  ),
  csv_import_scope_hint = list(
    fr = paste0(
      "Remplace le projet courant \u2014 n'agit pas sur la s\u00e9lection ",
      "du tableau."
    ),
    en = "Replaces the current project \u2014 not tied to the table selection."
  ),
  csv_import_title = list(
    fr = "Cr\u00e9er un projet depuis une liste de parcelles",
    en = "Create a project from a parcel list"
  ),
  csv_import_help = list(
    fr = paste0(
      "Fichier <code>commune-code_insee.csv</code> (ex. ",
      "<code>couchey-21200.csv</code>) contenant les r\u00e9f\u00e9rences ",
      "cadastrales s\u00e9par\u00e9es par des points-virgules : ",
      "<code>A1;A2;AO212</code>. La commune est lue dans le NOM du fichier \u2014 ",
      "son contenu n'en porte aucune trace, et <code>A1</code> existe dans ",
      "presque toutes les communes de France."
    ),
    en = paste0(
      "A <code>commune-insee_code.csv</code> file (e.g. ",
      "<code>couchey-21200.csv</code>) holding semicolon-separated cadastral ",
      "references: <code>A1;A2;AO212</code>. The commune is read from the FILE ",
      "NAME - the content carries none, and <code>A1</code> exists in almost ",
      "every French commune."
    )
  ),
  csv_import_file = list(fr = "Fichier CSV", en = "CSV file"),
  csv_import_apply = list(fr = "Cr\u00e9er le projet", en = "Create the project"),
  csv_import_cross = list(
    fr = "Croiser avec le parcellaire ONF apr\u00e8s cr\u00e9ation",
    en = "Cross with the ONF forest parcels after creation"
  ),
  csv_import_running = list(
    fr = "Import du CSV et cr\u00e9ation du projet",
    en = "Importing the CSV and creating the project"
  ),
  csv_import_no_file = list(
    fr = "S\u00e9lectionnez un fichier CSV.",
    en = "Select a CSV file."
  ),
  # Quatre echecs distincts : les confondre laisserait l'utilisateur sans piste.
  csv_err_bad_name = list(
    fr = paste0(
      "Nom de fichier hors convention. Attendu : ",
      "commune-code_insee.csv (ex. couchey-21200.csv)."
    ),
    en = paste0(
      "File name does not follow the convention. Expected: ",
      "commune-insee_code.csv (e.g. couchey-21200.csv)."
    )
  ),
  csv_err_no_refs = list(
    fr = "Le fichier ne contient aucune r\u00e9f\u00e9rence cadastrale.",
    en = "The file holds no cadastral reference."
  ),
  csv_err_cadastre = list(
    fr = "Cadastre indisponible pour le code INSEE %s.",
    en = "Cadastre unavailable for INSEE code %s."
  ),
  csv_err_no_match = list(
    fr = paste0(
      "Aucune des r\u00e9f\u00e9rences n'existe dans la commune %s (%s). ",
      "V\u00e9rifiez que le code INSEE du nom de fichier correspond bien \u00e0 ",
      "la liste."
    ),
    en = paste0(
      "None of the references exists in commune %s (%s). Check that the INSEE ",
      "code in the file name matches the list."
    )
  ),
  csv_import_ok_fmt = list(
    fr = "Projet %s cr\u00e9\u00e9 : %d parcelle(s), %.1f ha.",
    en = "Project %s created: %d parcel(s), %.1f ha."
  ),
  csv_import_absentes_fmt = list(
    fr = "%d r\u00e9f\u00e9rence(s) introuvable(s) dans la commune : %s",
    en = "%d reference(s) not found in the commune: %s"
  ),

  # ---- Parcellaire forestier ONF (spec 046) --------------------------------
  # En foret publique, la parcelle CADASTRALE n'est pas l'unite de gestion : la
  # parcelle FORESTIERE l'est. UNE action : croiser, qui GARDE les parcelles du
  # projet. Un " Importer " qui les remplacait a existe jusqu'en v0.130.0.9001 -
  # meme emprise, memes UGF, mais la composition cadastrale etait perdue.
  onf_croise_btn = list(
    fr = "Cr\u00e9er les UGF avec le parcellaire ONF",
    en = "Create the UGF from the ONF forest parcels"
  ),
  onf_section = list(
    fr = "Parcellaire forestier ONF",
    en = "ONF forest parcels"
  ),
  onf_domanialite = list(
    fr = "Domanialit\u00e9 retenue",
    en = "Ownership retained"
  ),
  # Aucune des deux cochee : le calcul n'a pas d'objet. On le dit plutot que de
  # lancer une requete qui ne rendrait rien.
  onf_need_domanialite = list(
    fr = "Cochez au moins une domanialit\u00e9.",
    en = "Tick at least one ownership type."
  ),
  # Retour de l'auto-selection : combien de parcelles du projet touchent
  # reellement la foret publique retenue. Sans ce chiffre, l'utilisateur ne sait
  # pas sur quoi le calcul a porte.
  # Le bouton n'exige AUCUNE selection prealable : il determine lui-meme les
  # parcelles concernees. Le dire, sinon l'utilisateur cherche une etape qui
  # n'existe pas (la note du bas de sidebar, elle, parle de l'autre bouton).
  onf_auto_select_note = list(
    fr = "Aucune s\u00e9lection pr\u00e9alable n'est n\u00e9cessaire : le calcul part des parcelles cadastrales du projet et du parcellaire forestier ONF. Il ne cr\u00e9e jamais de parcelle.",
    en = "No prior selection is needed: the computation starts from the project's cadastral parcels and the ONF forest parcels. It never adds a parcel."
  ),
  # Purge optionnelle, DECOCHEE par defaut : elle retire des parcelles du projet,
  # ce qui oblige a repasser par Selection pour les recuperer.
  onf_params_section = list(
    fr = "Parcellaire ONF (croisement)",
    en = "ONF forest parcels (crossing)"
  ),
  onf_params_hint = list(
    fr = "Ces r\u00e9glages se posent une fois par massif. Le croisement lui-m\u00eame reste dans Carte UGF.",
    en = "These settings are made once per massif. The crossing itself stays in the UGF map."
  ),
  onf_clip_cadastre = list(
    fr = "Masquer le parcellaire ONF hors des parcelles cadastrales (aper\u00e7u et export)",
    en = "Hide the ONF forest parcels outside the cadastral parcels (preview and export)"
  ),
  onf_clip_cadastre_tip = list(
    fr = "Le service WFS r\u00e9pond sur une emprise rectangulaire : il rend de la for\u00eat bien au-del\u00e0 des parcelles du projet. Ce r\u00e9glage ne concerne que l'affichage et l'export : le croisement re\u00e7oit toujours le parcellaire brut, dont il a besoin pour le recaler sur le cadastre.",
    en = "The WFS answers on a rectangular extent: it returns forest well beyond the project's parcels. This setting only affects the display and the export: the crossing always receives the raw parcels, which it needs to warp onto the cadastre."
  ),
  onf_params_save = list(
    fr = "Enregistrer les param\u00e8tres ONF",
    en = "Save ONF settings"
  ),
  onf_params_saved = list(
    fr = "Param\u00e8tres du parcellaire ONF enregistr\u00e9s.",
    en = "ONF parcel settings saved."
  ),
  onf_rappel_domanialite = list(
    fr = "Domanialit\u00e9 retenue : <strong>%s</strong>",
    en = "Ownership kept: <strong>%s</strong>"
  ),
  onf_rappel_purge = list(
    fr = "Retrait des parcelles hors r\u00e9gime forestier : %s (couverture minimale %d %%)",
    en = "Removal of parcels outside the forest regime: %s (minimum cover %d %%)"
  ),
  onf_rappel_ou = list(
    fr = "\u00c0 changer dans Param\u00e8tres \u203a Sources & param\u00e8tres.",
    en = "Change them in Settings \u203a Sources & parameters."
  ),
  onf_purge_hors = list(
    fr = "Retirer les parcelles hors r\u00e9gime forestier (priv\u00e9es, ou trop peu couvertes par l'ONF)",
    en = "Remove parcels outside the forest regime (private, or too little covered by the ONF layer)"
  ),
  onf_purge_hors_tip = list(
    fr = "Une parcelle est gard\u00e9e si la DGFiP la donne \u00e0 une personne publique et si le parcellaire ONF, recal\u00e9 sur le cadastre, la couvre au moins au seuil indiqu\u00e9. Les parcelles retir\u00e9es sont list\u00e9es \u00e0 la fin du croisement. C'est une approximation du r\u00e9gime forestier, dont l'arr\u00eat\u00e9 n'est pas publi\u00e9 parcelle par parcelle.",
    en = "A parcel is kept when the DGFiP file gives it to a public owner and the ONF layer, warped onto the cadastre, covers it at least at the given threshold. Removed parcels are listed at the end of the crossing. This approximates the forest regime, whose decree is not published parcel by parcel."
  ),
  # Une parcelle cadastrale que le parcellaire ONF ne numerote pas garde son
  # UGF : elle est dans le CSV, donc dans la foret. Elle est nommee par la
  # seule reference qu'elle possede - la sienne.
  onf_ugf_cadastrale_fmt = list(
    fr = "Parcelle cadastrale %s",
    en = "Cadastral parcel %s"
  ),
  onf_auto_select_fmt = list(
    fr = "%d parcelle(s) cadastrale(s) sur %d gard\u00e9e(s) dans le projet.",
    en = "%d of %d cadastral parcels kept in the project."
  ),
  onf_domanialite_domaniale = list(fr = "Domaniales", en = "State-owned"),
  onf_domanialite_autre = list(
    fr = "Communales et autres",
    en = "Municipal and other"
  ),
  # Le grain est la parcelle, PAS la sous-parcelle : le dire evite de lire une
  # UGF comme un peuplement homogene.
  onf_grain_parcelle = list(
    fr = paste0(
      "Grain = parcelle foresti\u00e8re ONF, pas sous-parcelle : une parcelle ",
      "peut m\u00e9langer plusieurs peuplements."
    ),
    en = paste0(
      "Granularity = ONF forest parcel, not sub-parcel: one parcel may mix ",
      "several stands."
    )
  ),
  # Le calage sur les limites cadastrales n'est plus une coche : il est
  # systematique depuis v0.130.1.9001. Reste a le DIRE, sans quoi une UGF dont
  # le bord suit le cadastre plutot que le trace ONF serait incomprehensible.
  onf_caler_note = list(
    fr = "Le parcellaire ONF est recal\u00e9 sur les limites cadastrales (le cadastre n'est jamais d\u00e9form\u00e9), puis chaque parcelle cadastrale est d\u00e9coup\u00e9e selon les parcelles foresti\u00e8res. Les lani\u00e8res de moins de %s m et les morceaux de moins de %s ha rejoignent l'UGF voisine.",
    en = "The ONF forest parcels are warped onto the cadastral boundaries (the cadastre is never distorted), then each cadastral parcel is cut along the forest parcels. Strips narrower than %s m and pieces under %s ha join the neighbouring UGF."
  ),
  onf_need_aoi = list(
    fr = "Ouvrez un projet avec des parcelles pour d\u00e9finir l'emprise.",
    en = "Open a project with parcels to define the area."
  ),
  onf_need_selection = list(
    fr = "Aucune parcelle cadastrale dans le projet.",
    en = "No cadastral parcel in the project."
  ),
  onf_no_public_forest = list(
    fr = "Aucune for\u00eat publique sur cette emprise.",
    en = "No public forest in this area."
  ),
  onf_unavailable = list(
    fr = "Service ONF indisponible \u2014 utiliser la s\u00e9lection cadastrale.",
    en = "ONF service unavailable - use the cadastral selection instead."
  ),
  onf_no_overlap = list(
    fr = "Aucun recoupement entre le parcellaire ONF et vos parcelles.",
    en = "No overlap between the ONF parcels and your parcels."
  ),
  onf_running = list(
    fr = "Croisement avec le parcellaire ONF (environ 15 s par commune ; le premier appel t\u00e9l\u00e9charge le fichier DGFiP, 376 Mo)",
    en = "Crossing with the ONF forest parcels (about 15 s per commune; the first call downloads the DGFiP file, 376 MB)"
  ),
  onf_croise_success_fmt = list(
    fr = "%d UGF cr\u00e9\u00e9es \u00e0 partir de %d parcelles cadastrales.",
    en = "%d UGF created from %d cadastral parcels."
  ),
  onf_croise_multi_fmt = list(
    fr = "%d UGF \u00e0 cheval sur plusieurs de vos parcelles.",
    en = "%d UGF straddle several of your parcels."
  ),
  # Le premier bouton REMPLACE les parcelles du projet : le dire avant, pas apres.
  # Reglages du croisement par construire_ugf_onf() (brief 2026-10-08
  # onf-nouveau-chemin-seul, sect. 4).
  onf_seuil_couverture = list(
    fr = "Couverture ONF minimale d'une parcelle (%)",
    en = "Minimum ONF cover of a parcel (%)"
  ),
  onf_reglages_avances = list(
    fr = "R\u00e9glages avanc\u00e9s",
    en = "Advanced settings"
  ),
  onf_tol = list(
    fr = "Tol\u00e9rance d'accrochage aux limites cadastrales (m)",
    en = "Snapping tolerance to cadastral boundaries (m)"
  ),
  onf_tol_tip = list(
    fr = "Les limites ONF \u00e0 moins de cette distance d'une limite cadastrale sont ramen\u00e9es sur celle-ci, ce qui \u00e9vite les lani\u00e8res.",
    en = "ONF boundaries closer than this to a cadastral boundary are pulled onto it, which avoids slivers."
  ),
  onf_larg_hors = list(
    fr = "Largeur minimale d'une UGF hors ONF (m)",
    en = "Minimum width of a UGF outside the ONF parcels (m)"
  ),
  onf_seuil = list(
    fr = "Surface sous laquelle un morceau ou une UGF est rattach\u00e9 \u00e0 sa voisine (ha)",
    en = "Area under which a piece or a UGF joins its neighbour (ha)"
  ),
  onf_seuil_tip = list(
    fr = "Un morceau plus petit rejoint l'UGF voisine. C'est celle qui partage avec lui la plus longue limite, ou la seule UGF voisine.",
    en = "A smaller piece joins the neighbouring UGF: the one sharing the longest boundary with it, or the only neighbouring UGF."
  ),
  onf_seuil_hors = list(
    fr = "Surface minimale d'une UGF hors ONF (ha)",
    en = "Minimum area of a UGF outside the ONF parcels (ha)"
  ),
  onf_params_defaut = list(
    fr = "Valeurs par d\u00e9faut",
    en = "Default values"
  ),
  onf_rappel_avances = list(
    fr = "R\u00e9glages avanc\u00e9s modifi\u00e9s.",
    en = "Advanced settings changed."
  ),
  # Parcelles retirees par la selection " foret " : listees avec leur raison
  # et leur proprietaire DGFiP, pour pouvoir les reintegrer depuis la carte.
  # ----- Chemin A (spec 058) : projet depuis la foret publique d'une commune -----
  onf_creer_btn = list(
    fr = "Nouveau projet depuis la for\u00eat ONF",
    en = "New project from the ONF forest"
  ),
  onf_creer_titre = list(
    fr = "Cr\u00e9er un projet depuis la for\u00eat publique d'une commune",
    en = "Create a project from a commune's public forest"
  ),
  onf_creer_aide = list(
    fr = "L'application retient les parcelles cadastrales de la commune qui appartiennent \u00e0 une personne publique (fichier DGFiP) et que le parcellaire ONF, recal\u00e9 sur le cadastre, couvre au moins au seuil des param\u00e8tres. Elle les d\u00e9coupe en UGF num\u00e9rot\u00e9es d'apr\u00e8s les parcelles foresti\u00e8res.",
    en = "The application keeps the commune's cadastral parcels owned by a public person (DGFiP file) and covered, at least at the threshold of the settings, by the ONF forest parcels warped onto the cadastre. It cuts them into UGF numbered after the forest parcels."
  ),
  onf_creer_dept = list(fr = "D\u00e9partement", en = "Department"),
  onf_creer_commune = list(fr = "Commune", en = "Commune"),
  onf_creer_note = list(
    fr = "Un nouveau projet est cr\u00e9\u00e9 et ouvert ; le projet courant est conserv\u00e9. Comptez 15 \u00e0 40 s, davantage au premier appel (t\u00e9l\u00e9chargement du fichier DGFiP).",
    en = "A new project is created and opened; the current project is kept. Allow 15 to 40 s, more on the first call (DGFiP file download)."
  ),
  onf_creer_lancer = list(fr = "Cr\u00e9er le projet", en = "Create the project"),
  onf_creer_sans_commune = list(
    fr = "Choisissez une commune.",
    en = "Choose a commune."
  ),
  onf_creer_en_cours = list(
    fr = "Construction des UGF depuis le parcellaire ONF",
    en = "Building the UGF from the ONF forest parcels"
  ),
  onf_creer_ok_fmt = list(
    fr = "Projet \u00ab %s \u00bb cr\u00e9\u00e9 : %d parcelles (%s ha), %d UGF.",
    en = "Project \u201c%s\u201d created: %d parcels (%s ha), %d UGF."
  ),
  onf_creer_ecartees_fmt = list(
    fr = "%d parcelle(s) touchant le parcellaire ONF non retenue(s), de la plus couverte \u00e0 la moins couverte : %s. Pour en ajouter, les s\u00e9lectionner dans Atlas \u203a S\u00e9lection puis relancer le croisement.",
    en = "%d parcel(s) touching the ONF forest parcels not kept, from most to least covered: %s. To add some, select them in Atlas \u203a Selection then run the crossing again."
  ),
  onf_ecartees_fmt = list(
    fr = "%d parcelle(s) retir\u00e9e(s) du projet : %s. Pour en r\u00e9int\u00e9grer, les res\u00e9lectionner dans Atlas \u203a S\u00e9lection.",
    en = "%d parcel(s) removed from the project: %s. To take some back, select them again in Atlas \u203a Selection."
  ),
  onf_raison_privee = list(
    fr = "priv\u00e9e",
    en = "private"
  ),
  onf_raison_couverture = list(
    fr = "couverture ONF %d %%",
    en = "ONF cover %d %%"
  ),
  onf_raison_hors_onf = list(
    fr = "hors parcellaire ONF",
    en = "outside the ONF parcels"
  ),
  onf_croise_cad_fmt = list(
    fr = "%d UGF hors parcellaire ONF (bloc d'au moins 1 ha hors r\u00e9gime forestier).",
    en = "%d UGF outside the ONF parcels (block of at least 1 ha outside the forest regime)."
  ),
  onf_calage_fmt = list(
    fr = "Calage du parcellaire ONF sur le cadastre : \u00e9cart m\u00e9dian %s m.",
    en = "ONF parcels warped onto the cadastre: median gap %s m."
  ),
  onf_projet_change = list(
    fr = "Le projet a chang\u00e9 pendant le croisement ONF : r\u00e9sultat ignor\u00e9.",
    en = "The project changed during the ONF crossing: result discarded."
  ),
  # Colonnes ONF des UGF (tableau, fiche, infobulle de la carte).
  ug_col_onf_foret = list(
    fr = "For\u00eat ONF",
    en = "ONF forest"
  ),
  ug_col_gestion = list(fr = "Type de gestion", en = "Management type"),
  ug_col_perte = list(fr = "Perte saisie (% par an)", en = "Entered loss (% per year)"),
  ug_info_groupe = list(
    fr = "Classement de l'UGF dans la liste du profil choisi (ONF, CRPF, OFB ou g\u00e9n\u00e9rique) ; le libell\u00e9 du champ suit le profil. Il colore l'UGF sur la carte et dans le tableau.",
    en = "Class of the UGF in the list of the chosen profile (ONF, CRPF, OFB or generic); the field label follows the profile. It colours the UGF on the map and in the table."),
  ug_info_gestion = list(
    fr = "Mode de gestion d\u00e9clar\u00e9 pour l'UGF : r\u00e9guli\u00e8re, irr\u00e9guli\u00e8re, taillis, taillis sous futaie ou libre \u00e9volution. Il alimente le tableau du sous-onglet \u00ab Ce que la gestion a produit sur ce massif \u00bb de la Synth\u00e8se (UGF compar\u00e9es par type). \u00ab Non renseign\u00e9 \u00bb reste hors de cette comparaison.",
    en = "Management mode declared for the UGF: even-aged, uneven-aged, coppice, coppice with standards or free evolution. It feeds the table of the Synthesis sub-tab \"What management has produced on this forest\" (UGFs compared by type). \"Not stated\" is left out of that comparison."),
  ug_info_vocation = list(
    fr = "Vocation d\u00e9clar\u00e9e de l'UGF : production, mixte, protection, accueil du public ou naturalit\u00e9. Chacune fixe un taux de rendement exig\u00e9 ; quand le rendement net du risque est en dessous de ce taux (au-del\u00e0 d'une marge), l'application propose de r\u00e9colter ou de surveiller. P4 (le score) n'est calcul\u00e9 que si la vocation est d\u00e9clar\u00e9e.",
    en = "Declared vocation of the UGF: production, mixed, protection, public access or naturalness. Each sets a required rate of return; when the risk-adjusted net return is below that rate (beyond a margin), the application suggests harvesting or monitoring. P4 (the score) is only computed when the vocation is declared."),
  ug_info_perte = list(
    fr = "Part du capital que le gestionnaire s'attend \u00e0 perdre chaque ann\u00e9e \u00e0 cause des al\u00e9as, en % par an (1 = 1 % du capital perdu par an ; enregistr\u00e9e en proportion de 0 \u00e0 1). Facultative : quand elle est renseign\u00e9e, elle remplace les pertes calcul\u00e9es \u00e0 partir des scores de risque R1 \u00e0 R5 dans P4.",
    en = "Share of the capital the manager expects to lose each year to hazards, in % per year (1 = 1 % of the capital lost per year; stored as a proportion from 0 to 1). Optional: when filled in, it replaces the losses computed from the R1 to R5 risk scores in P4."),
  ug_col_vocation = list(
    fr = "Vocation",
    en = "Vocation"
  ),
  ug_col_onf_parcelle = list(
    fr = "Parcelle ONF",
    en = "ONF parcel"
  ),
  ug_onf_popup_fmt = list(
    fr = "Parcelle ONF %s \u2014 %s",
    en = "ONF parcel %s \u2014 %s"
  ),
  ug_onf_part_fmt = list(
    fr = "couverte \u00e0 %d %% par la parcelle ONF recal\u00e9e",
    en = "%d %% covered by the warped ONF parcel"
  ),
  onf_source_note = list(
    fr = "Parcellaire forestier : ONF (diffusion publique).",
    en = "Forest parcels: ONF (public distribution)."
  ),
  ug_split_select_parcel = list(fr = "Parcelle \u00e0 d\u00e9couper", en = "Parcel to subdivide"),
  ug_split_file = list(fr = "Fichier de d\u00e9coupage", en = "Subdivision file"),
  ug_split_hint = list(fr = "Importez un fichier GeoJSON, Shapefile ou GeoPackage contenant les polygones du d\u00e9coupage. Ajoutez une colonne <code>label_ugf</code> pour nommer chaque UGF ; les polygones partageant la m\u00eame valeur sont regroup\u00e9s dans la m\u00eame UGF (les valeurs vides retombent sur le comportement par recouvrement).", en = "Import a GeoJSON, Shapefile or GeoPackage containing the layout polygons. Add a <code>label_ugf</code> column to name each UGF; polygons sharing the same value are grouped into the same UGF (blank values fall back to overlap-inherited UGF)."),
  ug_split_apply = list(fr = "Appliquer le d\u00e9coupage", en = "Apply subdivision"),
  ug_split_no_file = list(fr = "Veuillez s\u00e9lectionner un fichier.", en = "Please select a file."),
  ug_split_empty_file = list(fr = "Le fichier import\u00e9 ne contient aucun polygone.", en = "The imported file contains no polygons."),
  ug_split_success = list(fr = "Parcelle %s d\u00e9coup\u00e9e en %d t\u00e8nements", en = "Parcel %s subdivided into %d tenements"),
  ug_split_error = list(fr = "Erreur lors du d\u00e9coupage :", en = "Subdivision error:"),
  ug_import_running = list(fr = "Import du d\u00e9coupage en cours", en = "Import in progress"),
  ug_no_split_to_undo = list(fr = "Aucune parcelle n'a \u00e9t\u00e9 d\u00e9coup\u00e9e.", en = "No parcel has been subdivided."),
  ug_undo_split_hint = list(fr = "Cette action restaure un t\u00e8nement unique pour la parcelle s\u00e9lectionn\u00e9e.", en = "This action restores a single tenement for the selected parcel."),
  ug_undo_split_success = list(fr = "D\u00e9coupage annul\u00e9 pour la parcelle %s", en = "Subdivision undone for parcel %s"),
  ug_draw_split_title = list(fr = "D\u00e9couper avec les formes dessin\u00e9es", en = "Split using drawn shapes"),
  ug_draw_split_desc = list(fr = "Vous avez dessin\u00e9 %d forme(s) sur la carte. S\u00e9lectionnez la parcelle \u00e0 d\u00e9couper.", en = "You drew %d shape(s) on the map. Select the parcel to subdivide."),
  ug_line_split_no_hit = list(fr = "La ligne dessin\u00e9e ne traverse aucun t\u00e8nement.", en = "The drawn line does not cross any tenement."),
  ug_line_split_title = list(fr = "D\u00e9couper les t\u00e8nements travers\u00e9s par la ligne", en = "Split tenements crossed by the drawn line"),
  ug_line_split_desc = list(fr = "La ligne dessin\u00e9e traverse %d t\u00e8nement(s). Chaque t\u00e8nement sera coup\u00e9 le long de la ligne.", en = "The drawn line crosses %d tenement(s). Each will be cut along the line."),
  ug_line_split_success = list(fr = "T\u00e8nements d\u00e9coup\u00e9s avec succ\u00e8s", en = "Tenements successfully split"),
  ug_poly_split_title = list(fr = "D\u00e9couper les t\u00e8nements travers\u00e9s", en = "Split tenements crossed by polygon"),
  ug_poly_split_desc = list(fr = "Le polygone dessin\u00e9 traverse %d t\u00e8nement(s). Chaque t\u00e8nement sera d\u00e9coup\u00e9 en parties \u00ab dedans \u00bb et \u00ab dehors \u00bb du polygone.", en = "The drawn polygon crosses %d tenement(s). Each will be split into 'inside' and 'outside' parts."),
  ug_poly_split_no_hit = list(fr = "Le polygone dessin\u00e9 ne traverse aucun t\u00e8nement.", en = "The drawn polygon does not intersect any tenement."),
  ug_poly_split_success = list(fr = "T\u00e8nements d\u00e9coup\u00e9s avec succ\u00e8s", en = "Tenements successfully split"),
  ug_move_to = list(fr = "D\u00e9placer la s\u00e9lection vers une UGF", en = "Move selection to a UGF"),
  ug_move_desc = list(fr = "D\u00e9placer %d t\u00e8nement(s) s\u00e9lectionn\u00e9(s) vers une UG existante.", en = "Move %d selected tenement(s) to an existing UG."),
  ug_move_target = list(fr = "UG de destination", en = "Target UG"),
  ug_move_confirm = list(fr = "D\u00e9placer", en = "Move"),
  ug_move_success = list(fr = "%d t\u00e8nement(s) d\u00e9plac\u00e9(s) vers l'UG \u00ab %s \u00bb", en = "%d tenement(s) moved to UG '%s'"),

  # ============================================================
  # Sampling / QField (E5.a)
  # ============================================================
  sampling_title = list(
    fr = "Plan d'\u00e9chantillonnage terrain",
    en = "Field sampling plan"
  ),
  sampling_subtitle = list(
    fr = "G\u00e9n\u00e9rez des placettes dans la zone courante, puis t\u00e9l\u00e9chargez le projet QField pour la saisie terrain.",
    en = "Generate sampling plots within the current area, then download the QField project for field capture."
  ),
  sampling_no_project = list(
    fr = "S\u00e9lectionnez d'abord un projet (Atlas \u203a S\u00e9lection).",
    en = "Select a project first (Atlas \u203a Selection)."
  ),
  sampling_dem_resolved_fmt = list(
    fr = "MNT : %s",
    en = "DEM: %s"
  ),
  sampling_no_dem_found_fmt = list(
    fr = "Aucun MNT trouv\u00e9 dans %s. T\u00e9l\u00e9chargez via `opencanopynemeton` (dtm.tif) ou IGN BD ALTI / RGE ALTI avant de lancer le plan d'\u00e9chantillonnage.",
    en = "No DEM found in %s. Download via `opencanopynemeton` (dtm.tif) or IGN BD ALTI / RGE ALTI before running the sampling plan."
  ),
  sampling_chm_missing = list(
    fr = "CHM non trouv\u00e9 \u2014 stratification sans hauteur.",
    en = "No CHM found \u2014 stratification without height."
  ),
  sampling_n_base = list(fr = "Nombre de placettes base", en = "Number of base plots"),
  sampling_n_over = list(fr = "Nombre de placettes de remplacement", en = "Number of replacement plots"),
  sampling_seed = list(fr = "Graine al\u00e9atoire", en = "Random seed"),
  sampling_region = list(fr = "R\u00e9gion biog\u00e9ographique (esp\u00e8ces)", en = "Biogeographic region (species)"),
  sampling_generate = list(fr = "G\u00e9n\u00e9rer les placettes", en = "Generate plots"),
  sampling_map_title = list(fr = "Carte des placettes", en = "Plot map"),
  sampling_empty = list(
    fr = "Aucune placette g\u00e9n\u00e9r\u00e9e. Configurez les param\u00e8tres et cliquez sur G\u00e9n\u00e9rer.",
    en = "No plots yet. Configure the parameters and click Generate."
  ),
  sampling_generating = list(
    fr = "G\u00e9n\u00e9ration du plan d'\u00e9chantillonnage (n = %d + %d)\u2026",
    en = "Generating sampling plan (n = %d + %d)\u2026"
  ),
  sampling_generated_count = list(
    fr = "%d placettes g\u00e9n\u00e9r\u00e9es (%d base, %d remplacement)",
    en = "%d plots generated (%d base, %d replacement)"
  ),
  sampling_persist_failed = list(
    fr = "Impossible d'enregistrer le plan d'\u00e9chantillonnage sur disque : %s.",
    en = "Failed to persist the sampling plan to disk: %s."
  ),
  sampling_method_note = list(
    fr = "Candidats tir\u00e9s sur une grille r\u00e9guli\u00e8re (50 m par d\u00e9faut) filtr\u00e9e par le masque for\u00eat (BD For\u00eat v2 \u2014 couverture \u2265 70 %). M\u00e9thode de s\u00e9lection, dans l'ordre : GRTS stratifi\u00e9 (CHM + MNT + BD For\u00eat requis), sinon LPM2 spatialement \u00e9quilibr\u00e9 (BalancedSampling), sinon tirage al\u00e9atoire.",
    en = "Candidates drawn on a regular grid (50 m default), filtered by the forest mask (BD For\u00eat v2, cover \u2265 70 %). Selection method, in order: stratified GRTS (needs CHM + DEM + BD For\u00eat), else spatially-balanced LPM2 (BalancedSampling), else random."
  ),

  # Sizing by target error + CV (E5.c)
  sampling_sizing_mode = list(fr = "Mode de dimensionnement",
                              en = "Sizing mode"),
  sampling_mode_fixed  = list(fr = "Taille fixe",
                              en = "Fixed size"),
  sampling_mode_error  = list(fr = "Erreur cible (Cochran)",
                              en = "Target error (Cochran)"),
  sampling_target_error_label = list(
    fr = "Erreur relative cible (%)",
    en = "Target relative error (%)"
  ),
  sampling_alpha_label = list(
    fr = "Risque alpha (%) \u2014 d\u00e9faut 5 %",
    en = "Alpha risk (%) \u2014 default 5 %"
  ),
  sampling_over_ratio_label = list(
    fr = "Ratio de r\u00e9serve (%)",
    en = "Over-sample ratio (%)"
  ),
  sampling_cv_source_label = list(fr = "Source du CV",
                                  en = "CV source"),
  sampling_cv_source_manual  = list(fr = "Manuel",
                                    en = "Manual"),
  sampling_cv_source_bdforet = list(fr = "BD For\u00eat v2 (auto)",
                                    en = "BD For\u00eat v2 (auto)"),
  sampling_cv_manual_label = list(fr = "CV (%)", en = "CV (%)"),
  sampling_cv_position = list(
    fr = "Position dans la fourchette de CV",
    en = "Position in the CV range"
  ),
  sampling_cv_position_low  = list(fr = "Basse (optimiste)",
                                   en = "Low (optimistic)"),
  sampling_cv_position_mid  = list(fr = "M\u00e9diane",
                                   en = "Mid"),
  sampling_cv_position_high = list(fr = "Haute (conservatrice)",
                                   en = "High (conservative)"),
  sampling_cv_compute = list(fr = "Calculer le CV",
                             en = "Compute CV"),
  sampling_cv_bdforet_hint = list(
    fr = "BD For\u00eat v2 est charg\u00e9e lors du premier calcul du projet (cache). Lancez le calcul du projet au moins une fois pour activer le mode auto.",
    en = "BD For\u00eat v2 is fetched during the project's first compute run (cache). Run the project compute at least once to enable auto mode."
  ),
  sampling_cv_bdforet_missing = list(
    fr = "BD For\u00eat v2 indisponible dans le cache du projet. Lancez le calcul du projet ou utilisez le mode manuel.",
    en = "BD For\u00eat v2 unavailable in the project cache. Run compute or fall back to manual mode."
  ),
  sampling_cv_computed = list(
    fr = "CV calcul\u00e9 : %s %% (couverture %s %%)",
    en = "Computed CV: %s %% (coverage %s %%)"
  ),
  sampling_cv_ambiguous = list(
    fr = "%d code(s) TFV ambigu(s) \u2014 revoir bdforet_v2_mapping.csv si besoin.",
    en = "%d ambiguous TFV code(s) \u2014 review bdforet_v2_mapping.csv if needed."
  ),
  sampling_cv_unmapped = list(
    fr = "%d code(s) TFV inconnu(s) du mapping (ignor\u00e9(s)).",
    en = "%d TFV code(s) not in the mapping (ignored)."
  ),
  sampling_n_computed = list(
    fr = "Taille calcul\u00e9e : n = %d placettes (t = %.2f, df = %d).",
    en = "Computed size: n = %d plots (t = %.2f, df = %d)."
  ),
  sampling_n_computed_missing = list(
    fr = "Fournissez une erreur cible et un CV pour calculer n.",
    en = "Provide a target error and a CV to compute n."
  ),

  # Tooltips on the sampling form (Export terrain)
  sampling_tt_target_error = list(
    fr = "Erreur relative accept\u00e9e sur la moyenne de la variable cible (surface terri\u00e8re G/ha). Ex. 10 % signifie \u00b110 %. Plus c'est serr\u00e9, plus n est grand (n ~ 1 / E\u00b2).",
    en = "Acceptable relative error on the mean of the target variable (basal area G/ha). E.g. 10 % means \u00b110 %. The tighter, the larger n (n ~ 1 / E\u00b2)."
  ),
  sampling_tt_alpha = list(
    fr = "Risque de 1\u00e8re esp\u00e8ce (\u03b1) : probabilit\u00e9 d'accepter \u00e0 tort une erreur plus grande que la cible. Conventionnel \u00e0 5 % (intervalle de confiance 95 %).",
    en = "Type-I error risk (\u03b1): probability of accepting a larger error than the target by chance. Standard 5 % (95 % confidence interval)."
  ),
  sampling_tt_over_ratio = list(
    fr = "Placettes de remplacement en plus des Base, en % de n_base. Utilis\u00e9es si une placette Base est inaccessible sur le terrain. 20 % est un compromis courant.",
    en = "Replacement plots added on top of n_base, as a % of n_base. Used when a Base plot turns out to be inaccessible. 20 % is a common compromise."
  ),
  sampling_tt_cv_position = list(
    fr = "Borne de la fourchette de CV (issue de la typologie) \u00e0 utiliser. Basse = optimiste (n plus faible), Haute = conservatrice (n plus grand), M\u00e9diane = d\u00e9faut.",
    en = "Which bound of the CV range (from the typology) to use. Low = optimistic (smaller n), High = conservative (larger n), Mid = default."
  ),
  sampling_tt_seed = list(
    fr = "Graine du g\u00e9n\u00e9rateur al\u00e9atoire. Garantit la reproductibilit\u00e9 : avec la m\u00eame graine et les m\u00eames param\u00e8tres, le tirage est identique.",
    en = "Random number generator seed. Guarantees reproducibility: same seed + same parameters = identical draw."
  ),
  sampling_tt_cv_source = list(
    fr = "Source du coefficient de variation utilis\u00e9 par la formule de Cochran. \"Manuel\" : vous fournissez le CV en %. \"BD For\u00eat v2 (auto)\" : le CV est d\u00e9riv\u00e9 automatiquement du cache BD For\u00eat v2 du projet (moyenne pond\u00e9r\u00e9e par surface des CV typiques par contexte sylvicole). Ce choix n'affecte PAS la m\u00e9thode de tirage (GRTS / LPM2 / al\u00e9atoire), seulement la valeur de CV.",
    en = "Source of the coefficient of variation fed to the Cochran formula. \"Manual\": you set the CV in %. \"BD For\u00eat v2 (auto)\": the CV is derived from the project's cached BD For\u00eat v2 (area-weighted mean of the typical CV per silvicultural context). This choice does NOT affect the draw method (GRTS / LPM2 / random), only the CV value."
  ),
  sampling_tt_region = list(
    fr = "R\u00e9gion biog\u00e9ographique utilis\u00e9e pour le domaine des esp\u00e8ces (liste d\u00e9roulante dans QGIS). Ex. BFC = Bourgogne-Franche-Comt\u00e9, EU = domaine europ\u00e9en g\u00e9n\u00e9rique.",
    en = "Biogeographic region used for the species domain (dropdown in QGIS). E.g. BFC = Bourgogne-Franche-Comt\u00e9, EU = generic European domain."
  ),

  # TSP map legend
  sampling_legend_tsp_title   = list(fr = "Parcours",        en = "Route"),
  sampling_legend_tsp_start   = list(fr = "D\u00e9part",          en = "Start"),
  sampling_legend_tsp_end     = list(fr = "Arriv\u00e9e",         en = "Finish"),
  sampling_legend_tsp_line    = list(fr = "Ordre de visite", en = "Visit order"),
  sampling_legend_plots_title = list(fr = "Placettes",       en = "Plots"),
  qfield_download = list(
    fr = "T\u00e9l\u00e9charger le projet QGIS",
    en = "Download QGIS project"
  ),
  qfield_project_name = list(fr = "Nom du projet", en = "Project name"),
  qfield_ready = list(
    fr = "Projet QField pr\u00eat au t\u00e9l\u00e9chargement.",
    en = "QField project ready for download."
  ),

  # ============================================================
  # Field Ingest (E5.b \u2014 QField return path)
  # ============================================================
  field_ingest_title = list(
    fr = "Ingestion des donn\u00e9es de terrain",
    en = "Field data ingest"
  ),
  field_ingest_accordion_title = list(
    fr = "Import des donn\u00e9es terrain",
    en = "Field data import"
  ),
  field_ingest_subtitle = list(
    fr = "D\u00e9poser le GeoPackage renvoy\u00e9 par QField pour valider et rattacher les placettes au projet.",
    en = "Drop the GeoPackage returned by QField to validate and attach placettes to the project."
  ),
  field_ingest_upload = list(
    fr = "D\u00e9poser un GeoPackage (.gpkg)",
    en = "Drop a GeoPackage (.gpkg)"
  ),
  field_ingest_browse  = list(fr = "Parcourir...",     en = "Browse..."),
  field_ingest_placeholder = list(fr = "Aucun fichier s\u00e9lectionn\u00e9",
                                  en = "No file selected"),
  field_ingest_validate = list(fr = "Valider",         en = "Validate"),
  field_ingest_attach   = list(fr = "Rattacher au projet", en = "Attach to project"),
  field_ingest_note = list(
    fr = "Le rattachement persiste le GPKG dans le projet et met \u00e0 jour le NDP. Les indicateurs (P1, P2, B2, C1, R2) seront recalcul\u00e9s au prochain lancement de calcul.",
    en = "Attaching persists the GPKG to the project and updates the NDP level. Indicators (P1, P2, B2, C1, R2) will be recomputed on the next compute run."
  ),
  field_ingest_waiting = list(
    fr = "En attente d'un GeoPackage \u00e0 valider.",
    en = "Waiting for a GeoPackage to validate."
  ),
  field_ingest_loaded = list(
    fr = "Import\u00e9 : %d placettes, %d arbres.",
    en = "Imported: %d plots, %d trees."
  ),
  field_ingest_validated = list(
    fr = "Validation OK : %d placettes, %d arbres. Pr\u00eat \u00e0 rattacher.",
    en = "Validation OK: %d plots, %d trees. Ready to attach."
  ),
  field_ingest_errors = list(
    fr = "Validation KO : %d erreur(s). Corrigez le GeoPackage avant de rattacher.",
    en = "Validation failed: %d error(s). Fix the GeoPackage before attaching."
  ),
  field_ingest_no_file = list(
    fr = "Veuillez d\u00e9poser un fichier GeoPackage.",
    en = "Please drop a GeoPackage file."
  ),
  field_ingest_no_project = list(
    fr = "Aucun projet actif. Chargez un projet avant d'ingerer des donn\u00e9es terrain.",
    en = "No active project. Load a project before ingesting field data."
  ),
  field_ingest_no_units = list(
    fr = "Le projet ne contient pas d'unit\u00e9s de gestion foresti\u00e8re exploitable.",
    en = "The active project has no usable forest management units."
  ),
  field_ingest_not_validated = list(
    fr = "Validez d'abord le GeoPackage avant de rattacher.",
    en = "Validate the GeoPackage before attaching."
  ),
  field_ingest_persist_failed = list(
    fr = "\u00c9chec de la persistance du GeoPackage terrain.",
    en = "Failed to persist the field GeoPackage."
  ),
  field_ingest_attached = list(
    fr = "Donn\u00e9es terrain rattach\u00e9es. NDP projet mis \u00e0 jour : %d.",
    en = "Field data attached. Project NDP updated to: %d."
  ),
  field_ingest_ndp_before = list(fr = "NDP actuel",  en = "Current NDP"),
  field_ingest_ndp_after  = list(fr = "NDP apr\u00e8s ingestion",
                                  en = "NDP after ingest"),
  field_ingest_report_header = list(
    fr = "%d erreur(s), %d avertissement(s).",
    en = "%d error(s), %d warning(s)."
  ),
  field_ingest_report_errors   = list(fr = "Erreurs",       en = "Errors"),
  field_ingest_report_warnings = list(fr = "Avertissements", en = "Warnings"),

  # ============================================================
  # Monitoring (E6.b - Sentinel-2 NDVI/NBR continuous monitoring)
  # E6.c.5 (spec 008) - FORDEAD diagnostic mode
  # ============================================================
  tab_monitoring = list(fr = "Suivi sanitaire", en = "Forest health monitoring"),
  monitoring_accordion_title = list(
    fr = "Suivi continu Sentinel-2",
    en = "Continuous Sentinel-2 monitoring"
  ),
  # v0.106.6 - " sur les placettes enregistrees " retire : le suivi sanitaire est
  # 100 % raster (FAST, FORDEAD puis RECONFORT), il n'y a plus de placettes.
  monitoring_subtitle = list(
    fr = "D\u00e9tection des baisses NDVI / NBR sur la zone de suivi.",
    en = "Detect NDVI / NBR drops over the monitoring zone."
  ),
  monitoring_zone_label = list(
    fr = "Zone de suivi",
    en = "Monitoring zone"
  ),
  icd_pixel_plein_ecran = list(
    fr = "Plein \u00e9cran",
    en = "Full screen"
  ),
  zone_liste_surf_tot = list(
    fr = "Surface totale",
    en = "Total area"
  ),
  zone_liste_surf_mix = list(
    fr = "Surface mixte",
    en = "Mixed area"
  ),
  zone_liste_surf_feu = list(
    fr = "Surface feuillus",
    en = "Broadleaved area"
  ),
  zone_liste_surf_res = list(
    fr = "Surface r\u00e9sineux",
    en = "Coniferous area"
  ),
  zone_liste_fast = list(
    fr = "Strate (plan de validation)",
    en = "Stratum (validation plan)"
  ),
  zone_liste_fordead = list(
    fr = "Zone de suivi FORDEAD",
    en = "FORDEAD monitoring zone"
  ),
  zone_liste_reconfort = list(
    fr = "Zone de suivi RECONFORT",
    en = "RECONFORT monitoring zone"
  ),
  zone_liste_icd = list(
    fr = "Zone de suivi ICD",
    en = "ICD monitoring zone"
  ),
  monitoring_zone_none = list(
    fr = "Aucune zone enregistr\u00e9e dans la base de suivi.",
    en = "No monitoring zone registered yet."
  ),
  monitoring_zone_register_hint = list(
    fr = "Enregistrez une zone via R : nemeton::register_monitoring_zone(con, ...).",
    en = "Register a zone from R: nemeton::register_monitoring_zone(con, ...)."
  ),
  # v0.52.5 - Etat " orphelin " : la base contient des zones mais
  # aucune n'est rattachee au projet charge. Symptome typique :
  # `helper-monitoring.R` cote coeur a wipe + recree une stub
  # (incident villards 2026-05-31, cf. brief coeur v0.54.0).
  monitoring_zone_orphan_title = list(
    fr = "Zones pr\u00e9sentes \u2014 mais aucune ne correspond \u00e0 ce projet",
    en = "Zones present \u2014 but none matches this project"
  ),
  monitoring_zone_orphan_body = list(
    fr = "La base contient %d zone(s), mais aucune n'est rattach\u00e9e au projet charg\u00e9. Sympt\u00f4me typique d'un wipe par les tests c\u0153ur (incident villards 2026-05-31). Clique sur \u00ab G\u00e9n\u00e9rer les zones de suivi \u00bb dans la barre lat\u00e9rale pour recr\u00e9er la zone de suivi en un clic.",
    en = "The monitoring DB contains %d zone(s), but none is linked to the loaded project. Typical symptom of a wipe by core tests (villards incident 2026-05-31). Click \u00ab Generate monitoring zones \u00bb in the sidebar to recreate the monitoring zone in one click."
  ),
  monitoring_date_range = list(
    fr = "P\u00e9riode d'observation",
    en = "Observation period"
  ),
  # v0.61.0 - Cle `monitoring_bands` retiree. NDVI + NBR sont
  # systematiquement telecharges lors du Diagnostic FAST (cablage
  # en dur dans `fast_task$invoke()`), donc le choix utilisateur
  # n'a plus lieu d'etre. Les radios NDVI/NBR des sidebars droits
  # des onglets pilotent l'AFFICHAGE, pas le telechargement.
  # v0.52.13 - Label du radio mono-index (spec 017 nemeton@v0.55.0).
  # L'utilisateur choisit l'indice spectral utilise pour le raster
  # d'alerte FAST (NDMI / NDVI / NBR / NDRE en count/rolling). Le seuil
  # correspondant est pilote par les sliders
  # monitoring_threshold_{ndvi,nbr,ndmi,ndre}.
  monitoring_fast_index_label = list(
    fr = "Indice FAST",
    en = "FAST index"
  ),
  monitoring_threshold_ndvi = list(
    fr = "Seuil minimum NDVI",
    en = "Minimum NDVI threshold"
  ),
  monitoring_threshold_nbr = list(
    fr = "Seuil minimum NBR",
    en = "Minimum NBR threshold"
  ),
  monitoring_threshold_ndmi = list(
    fr = "Seuil minimum NDMI",
    en = "Minimum NDMI threshold"
  ),
  monitoring_window_days = list(
    fr = "Fen\u00eatre roulante (jours)",
    en = "Rolling window (days)"
  ),
  monitoring_run_btn = list(
    fr = "Lancer le diagnostic FAST",
    en = "Run FAST diagnosis"
  ),
  # v0.52.0 - Vrai cancel cooperatif (nemeton@v0.53.0+). Le clic ecrit
  # `<projet>/data/{fast,fordead}_cancel.flag`. Le worker poll ce
  # fichier entre tuiles (FAST) / entre phases reticulate (FORDEAD)
  # et sort proprement au prochain checkpoint. Le libelle reflete ce
  # vrai cancel ; le toast explique le mecanisme (tuile/phase courante
  # finit, puis stop ; INSERT idempotents conserves).
  monitoring_run_cancel_btn = list(
    fr = "Annuler le diagnostic",
    en = "Cancel the diagnostic"
  ),
  monitoring_run_cancel_done = list(
    fr = "Annulation demand\u00e9e. Le worker termine la tuile (FAST) / la phase (FORDEAD) en cours puis s'arr\u00eate proprement. Les INSERT d\u00e9j\u00e0 commit\u00e9s en base sont conserv\u00e9s (ON CONFLICT DO NOTHING \u2014 relance sans risque).",
    en = "Cancellation requested. The worker finishes the current tile (FAST) / phase (FORDEAD) then exits cleanly. Already-committed DB rows are kept (ON CONFLICT DO NOTHING \u2014 safe to relaunch)."
  ),
  # v0.73.0 (spec 020) - Wording bouton + messages reorientes
  # " zones de suivi " (pluriel : 4 strates `_tot/_feu/_res/_mix`).
  monitoring_register_btn = list(
    fr = "G\u00e9n\u00e9rer les zones de suivi",
    en = "Generate monitoring zones"
  ),
  monitoring_register_no_project = list(
    fr = "Chargez un projet avant de g\u00e9n\u00e9rer les zones de suivi.",
    en = "Load a project before generating monitoring zones."
  ),
  monitoring_register_no_samples = list(
    fr = "Aucune UGF dans ce projet. D\u00e9finissez d'abord les UGFs (onglet UGF).",
    en = "No forestry units in this project. Define UGFs first (UGF tab)."
  ),
  monitoring_register_no_db = list(
    fr = "Base de suivi non configur\u00e9e \u2014 impossible de g\u00e9n\u00e9rer les zones.",
    en = "Monitoring database not configured \u2014 cannot generate zones."
  ),
  monitoring_register_running = list(
    fr = "G\u00e9n\u00e9ration des zones de suivi en cours (intersections sf)\u2026",
    en = "Generating monitoring zones (sf intersections)\u2026"
  ),
  # v0.73.0 - Anciennes cles `monitoring_register_success` et
  # `_already` (singulier, n_plots) remplacees par
  # `zones_build_success_fmt` (cf. plus bas).
  monitoring_register_error = list(
    fr = "\u00c9chec de la g\u00e9n\u00e9ration des zones",
    en = "Zone generation failed"
  ),
  # v0.73.0 (spec 020) - Cles specifiques aux 4 strates.
  zones_build_success_fmt = list(
    fr = "%d zone(s) de suivi g\u00e9n\u00e9r\u00e9e(s) : %s.",
    en = "%d monitoring zone(s) generated: %s."
  ),
  zones_bdforet_missing = list(
    fr = "BD For\u00eat manquante (`cache/layers/bdforet.gpkg`). Lancez d'abord le calcul du projet (Atlas \u203a Synth\u00e8se) pour la t\u00e9l\u00e9charger.",
    en = "BD For\u00eat missing (`cache/layers/bdforet.gpkg`). Run the project computation first (Atlas \u203a Synthesis) to download it."
  ),
  zone_tot = list(
    fr = "Toutes essences",
    en = "All species"
  ),
  zone_feu = list(
    fr = "Feuillus",
    en = "Deciduous"
  ),
  zone_res = list(
    fr = "R\u00e9sineux",
    en = "Coniferous"
  ),
  zone_mix = list(
    fr = "Mixte",
    en = "Mixed"
  ),
  # v0.77.0 - Bandeau " Surfaces des zones de suivi " (mode FAST) :
  # rappelle la surface (ha) et la part (%) des 4 strates projet
  # `_tot/_feu/_res/_mix` dans la barre laterale du Suivi sanitaire.
  monitoring_fast_surfaces_title = list(
    fr = "Surfaces des zones de suivi",
    en = "Monitoring zone surfaces"
  ),
  # Format d'un segment : " Feuillus : 12.3 ha (45 %) ". %s = label
  # strate, %.1f = hectares, %.0f = pourcentage relatif a la strate
  # `_tot` (toutes essences).
  monitoring_fast_surf_item = list(
    fr = "%s : %.1f ha (%.0f %%)",
    en = "%s: %.1f ha (%.0f%%)"
  ),
  # Variante sans pourcentage (strate `_tot`, reference 100 %).
  monitoring_fast_surf_item_tot = list(
    fr = "%s : %.1f ha",
    en = "%s: %.1f ha"
  ),
  monitoring_validate_zone = list(
    fr = "S\u00e9lectionnez une zone de suivi avant de lancer le t\u00e9l\u00e9chargement.",
    en = "Select a monitoring zone before starting the download."
  ),
  # v0.61.0 \u2014 Cl\u00e9 `monitoring_validate_bands` retir\u00e9e (validation
  # devenue impossible : NDVI + NBR c\u00e2bl\u00e9s en dur).
  monitoring_validate_dates = list(
    fr = "P\u00e9riode d'observation invalide.",
    en = "Invalid observation period."
  ),
  monitoring_ingest_starting = list(
    fr = "T\u00e9l\u00e9chargement Sentinel-2 en cours\u2026 cela peut prendre quelques minutes.",
    en = "Sentinel-2 download running\u2026 this can take a few minutes."
  ),
  # v0.85.2.9000 \u2014 Reprise d'ingestion : bandeaux affich\u00e9s au
  # (re)chargement quand une ingestion lanc\u00e9e dans une session
  # ant\u00e9rieure est encore en cours (worker vivant) ou a \u00e9t\u00e9
  # interrompue (worker mort). `%s` = suffixe \u00ab (X/Y) \u00bb optionnel.
  monitoring_ingest_running_banner = list(
    fr = "Ingestion Sentinel-2 en cours en arri\u00e8re-plan%s\u2026",
    en = "Sentinel-2 ingestion running in the background%s\u2026"
  ),
  monitoring_ingest_interrupted_banner = list(
    fr = "Une ingestion Sentinel-2 a \u00e9t\u00e9 interrompue%s. Reprendre l\u00e0 o\u00f9 elle s'est arr\u00eat\u00e9e ?",
    en = "A Sentinel-2 ingestion was interrupted%s. Resume where it left off?"
  ),
  monitoring_ingest_resume_btn = list(
    fr = "Reprendre l'ingestion",
    en = "Resume ingestion"
  ),
  monitoring_resume_no_state = list(
    fr = "Aucune ingestion \u00e0 reprendre (sentinelle introuvable ou incompl\u00e8te).",
    en = "No ingestion to resume (sentinel missing or incomplete)."
  ),
  # Verrou crois\u00e9 FAST <-> FORDEAD : les deux diagnostics partagent le
  # cache de bandes Sentinel-2 du projet, les lancer en parall\u00e8le ferait
  # courir deux workers sur le m\u00eame fichier <bande>.tif.tmp.
  monitoring_busy_fordead = list(
    fr = "Un diagnostic FORDEAD est en cours. Attendez sa fin avant de lancer une analyse FAST (cache Sentinel-2 partag\u00e9).",
    en = "A FORDEAD diagnosis is running. Wait for it to finish before starting a FAST analysis (shared Sentinel-2 cache)."
  ),
  monitoring_busy_fast = list(
    fr = "Une analyse FAST est en cours. Attendez sa fin avant de lancer un diagnostic FORDEAD (cache Sentinel-2 partag\u00e9).",
    en = "A FAST analysis is running. Wait for it to finish before starting a FORDEAD diagnosis (shared Sentinel-2 cache)."
  ),
  # v0.53.1 \u2014 message simplifi\u00e9 : depuis nemeton@v0.58.0 (drop
  # obs_pixel insertion) le compteur `n_obs_inserted` est TOUJOURS 0,
  # donc on l'a retir\u00e9 du toast. Le nombre de sc\u00e8nes (= bandes COG
  # mises en cache) reste la m\u00e9trique pertinente.
  monitoring_ingest_success = list(
    fr = "Diagnostic FAST termin\u00e9 : %d sc\u00e8ne(s) en cache.",
    en = "FAST diagnostic done: %d scene(s) cached."
  ),
  monitoring_ingest_error = list(
    fr = "\u00c9chec du t\u00e9l\u00e9chargement",
    en = "Download failed"
  ),
  monitoring_stac_search = list(
    fr = "Recherche des sc\u00e8nes Sentinel-2 disponibles\u2026",
    en = "Searching for available Sentinel-2 scenes\u2026"
  ),
  monitoring_stac_search_with_count_fmt = list(
    fr = "Pr\u00e9paration du t\u00e9l\u00e9chargement : %d sc\u00e8ne(s) trouv\u00e9e(s)\u2026",
    en = "Preparing download: %d scene(s) found\u2026"
  ),
  monitoring_ingest_zero_fmt = list(
    fr = "Aucune sc\u00e8ne Sentinel-2 trouv\u00e9e pour la zone et la p\u00e9riode demand\u00e9es. %s",
    en = "No Sentinel-2 scene found for the requested zone and period. %s"
  ),
  monitoring_ingest_zero_default = list(
    fr = "\u00c9largis la fen\u00eatre temporelle ou tol\u00e8re plus de nuages, puis r\u00e9essaie.",
    en = "Widen the time window or allow more clouds, then try again."
  ),
  monitoring_ingest_warns_fmt = list(
    fr = "Avertissement(s) du backend : %s",
    en = "Backend warning(s): %s"
  ),
  monitoring_ingest_progress_fmt = list(
    fr = "Tuile Sentinel-2 t\u00e9l\u00e9charg\u00e9e (%d/%d)",
    en = "Sentinel-2 tile downloaded (%d/%d)"
  ),
  monitoring_ingest_progress_named_fmt = list(
    fr = "Tuile Sentinel-2 %s (%d/%d)",
    en = "Sentinel-2 tile %s (%d/%d)"
  ),
  monitoring_ingest_cache_lookup_fmt = list(
    fr = "Cache DB : %d sc\u00e8nes d\u00e9j\u00e0 ing\u00e9r\u00e9es (skip), %d \u00e0 compl\u00e9ter",
    en = "DB cache: %d scenes already ingested (skip), %d to complete"
  ),
  # v0.70.3 \u2014 Toast initial \u00e9mis \u00e0 `s2:search_done` (avant le 1er
  # `s2:scene`). Garantit que `(1/N)` appara\u00eet au moins une fois
  # m\u00eame si le polling 500 ms rate les 1\u02b3\u1d49\u02e2 sc\u00e8nes. Les 2 `%d`
  # sont (1, total_scenes).
  monitoring_ingest_search_done_fmt = list(
    fr = "Tuile (%d/%d) \u2014 d\u00e9marrage du t\u00e9l\u00e9chargement\u2026",
    en = "Tile (%d/%d) \u2014 starting download\u2026"
  ),
  monitoring_ingest_band_failed_fmt = list(
    fr = "\u00c9chec bande %s : %s",
    en = "Band %s failed: %s"
  ),
  monitoring_ingest_token_refreshed = list(
    fr = "Token SAS Planetary Computer rafra\u00eechi",
    en = "Planetary Computer SAS token refreshed"
  ),
  monitoring_cache_active_fmt = list(
    fr = "Cache COG actif : %s",
    en = "COG cache active: %s"
  ),
  monitoring_ingest_worker_event_fmt = list(
    fr = "Worker : \u00e9tape %s",
    en = "Worker: step %s"
  ),
  monitoring_ingest_fatal_title = list(
    fr = "Erreur fatale dans le worker d'ingestion",
    en = "Fatal error in the ingestion worker"
  ),
  monitoring_reprime_cache_label = list(
    fr = "R\u00e9amorcer le cache COG (fen\u00eatre de dates)",
    en = "Reset COG cache (date window)"
  ),
  monitoring_reprime_cache_help = list(
    fr = "<strong>D\u00e9coch\u00e9</strong> (d\u00e9faut) : nemeton v\u00e9rifie le cache disque et ne t\u00e9l\u00e9charge que les bandes manquantes. INSERTs DB idempotents (<code>ON CONFLICT DO NOTHING</code>).<br><br><strong>Coch\u00e9</strong> : vide puis re-t\u00e9l\u00e9charge <strong>uniquement</strong> les sc\u00e8nes de la fen\u00eatre de dates FAST. Les sc\u00e8nes hors fen\u00eatre (p\u00e9riode d'apprentissage FORDEAD \u2014 cache S2 partag\u00e9) sont <strong>pr\u00e9serv\u00e9es</strong>.",
    en = "<strong>Unchecked</strong> (default): nemeton checks the disk cache and only downloads missing bands. DB INSERTs are idempotent (<code>ON CONFLICT DO NOTHING</code>).<br><br><strong>Checked</strong>: wipes then re-downloads <strong>only</strong> the scenes within the FAST date window. Out-of-window scenes (FORDEAD training period \u2014 shared S2 cache) are <strong>preserved</strong>."
  ),
  monitoring_db_unavailable = list(
    fr = "Base de suivi non configur\u00e9e.",
    en = "Monitoring database not configured."
  ),
  monitoring_db_check_env = list(
    fr = "Renseignez NEMETON_DB_URL ou les variables NEMETON_DB_HOST/_PORT/_NAME/_USER/_PASSWORD, ou ouvrez un projet pour utiliser le mode local (SQLite).",
    en = "Set NEMETON_DB_URL or the NEMETON_DB_HOST/_PORT/_NAME/_USER/_PASSWORD variables, or open a project to use the local mode (SQLite)."
  ),
  monitoring_db_connected = list(
    fr = "Base de suivi connect\u00e9e \u2014 %d zone(s) disponible(s).",
    en = "Monitoring database connected \u2014 %d zone(s) available."
  ),
  monitoring_db_local = list(
    fr = "Mode local (SQLite) \u2014 base de suivi monoposte stock\u00e9e dans le projet.",
    en = "Local mode (SQLite) \u2014 single-user monitoring database stored in the project."
  ),
  monitoring_db_local_hint = list(
    fr = "Pour partager le suivi entre plusieurs utilisateurs, configurez Postgres+TimescaleDB via NEMETON_DB_URL.",
    en = "To share monitoring between multiple users, configure Postgres+TimescaleDB via NEMETON_DB_URL."
  ),
  monitoring_db_local_pkg_missing = list(
    fr = "Le paquet R RSQLite n'est pas install\u00e9, le mode local n'est pas disponible. Installez avec install.packages(\"RSQLite\") ou configurez Postgres.",
    en = "The R package RSQLite is not installed; local mode is unavailable. Run install.packages(\"RSQLite\") or configure Postgres."
  ),
  monitoring_db_no_project = list(
    fr = "Aucun projet charg\u00e9. S\u00e9lectionnez ou cr\u00e9ez un projet dans Atlas \u203a S\u00e9lection pour activer le mode local (SQLite).",
    en = "No project loaded. Pick or create a project in Atlas \u203a Selection to enable local mode (SQLite)."
  ),
  monitoring_db_connecting = list(
    fr = "Tentative de connexion \u00e0 la base de suivi\u2026",
    en = "Connecting to the monitoring database\u2026"
  ),
  monitoring_db_local_creating = list(
    fr = "Cr\u00e9ation de la base locale (SQLite) dans le projet\u2026",
    en = "Creating the local SQLite database in the project\u2026"
  ),
  monitoring_db_local_ready = list(
    fr = "Base locale (SQLite) pr\u00eate.",
    en = "Local database (SQLite) ready."
  ),
  monitoring_db_remote_ready = list(
    fr = "Base de suivi distante connect\u00e9e.",
    en = "Remote monitoring database connected."
  ),
  monitoring_db_loading_hint = list(
    fr = "Migration du sch\u00e9ma en cours, cela peut prendre quelques secondes au premier d\u00e9marrage\u2026",
    en = "Schema migration in progress, this can take a few seconds on first start\u2026"
  ),
  date_range_separator = list(
    fr = "au",
    en = "to"
  ),
  monitoring_timeseries_title = list(
    fr = "S\u00e9rie temporelle NDVI / NBR",
    en = "NDVI / NBR time series"
  ),
  monitoring_timeseries_no_data = list(
    fr = "Aucune observation pour les filtres courants. Lancez une ingestion ou \u00e9largissez la fen\u00eatre.",
    en = "No observations for the current filters. Run an ingestion or widen the window."
  ),
  monitoring_timeseries_xaxis = list(
    fr = "Date d'observation",
    en = "Observation date"
  ),
  monitoring_timeseries_yaxis = list(
    fr = "Valeur de l'indice",
    en = "Index value"
  ),
  monitoring_alerts_title = list(
    fr = "Alertes d\u00e9tect\u00e9es",
    en = "Detected alerts"
  ),

  # ----- Sub-tab labels (v0.28.0) -----
  monitoring_subtab_alerts = list(
    fr = "Alertes",
    en = "Alerts"
  ),
  monitoring_subtab_pixel_map = list(
    fr = "Carte pixel",
    en = "Pixel map"
  ),
  # v0.34.0 - sous-onglets de carte pixel separes par mode :
  # FAST (NDVI/NBR raster, mode quick) vs FORDEAD (mask classifie de
  # deperissement, mode health). Visibilite pilotee cote server par
  # un observe mode-driven.
  monitoring_subtab_pixel_map_fast = list(
    fr = "Carte FAST",
    en = "FAST map"
  ),
  # v0.106.4 - ex-" Alertes FORDEAD " : ce sous-onglet rend la CARTE raster
  # (le sous-onglet vectoriel homonyme a ete supprime en v0.92.x). Renomm\u00e9
  # " Carte FORDEAD " pour la parit\u00e9 avec " Carte FAST " / " Carte RECONFORT ".
  monitoring_subtab_pixel_map_fordead = list(
    fr = "Carte FORDEAD",
    en = "FORDEAD map"
  ),
  # v0.35.0 - sous-onglets Alertes separes par mode, symetriques aux
  # cartes : Alertes FAST (pixels au-dessus du seuil NDVI/NBR
  # rolling-window) vs Alertes FORDEAD (placettes flaguees par
  # run_fordead_dieback). Visibilite pilotee par input$mode.
  monitoring_subtab_alerts_fast = list(
    fr = "Alertes FAST",
    en = "FAST alerts"
  ),
  # v0.36.0 - Alertes FAST module (nemeton::list_fast_alerts_for_zone)
  # Severity buckets : critical (ratio < 0.5), warning ([0.5, 1)),
  # info ([1, 1.1) - corridor d'avertissement).
  monitoring_fast_severity_critical = list(
    fr = "Critique",
    en = "Critical"
  ),
  monitoring_fast_severity_warning = list(
    fr = "Alerte",
    en = "Warning"
  ),
  monitoring_fast_severity_info = list(
    fr = "Vigilance",
    en = "Info"
  ),
  monitoring_fast_total = list(
    fr = "Total placettes",
    en = "Total plots"
  ),
  # Mission 022 - strate sans alerte alors que la zone entiere (_tot) en compte.
  sante_strate_sans_alerte_titre = list(
    fr = "Aucune alerte dans cette strate",
    en = "No alert in this stratum"
  ),
  sante_strate_rappel_tot = list(
    fr = "La zone enti\u00e8re (_tot) compte %s pixels en alerte (\u2248 %s ha).",
    en = "The whole zone (_tot) has %s alert pixels (\u2248 %s ha)."
  ),
  monitoring_fast_alerts_empty_title = list(
    fr = "Aucune alerte FAST sur la fen\u00eatre",
    en = "No FAST alerts in window"
  ),
  # v0.53.0 - bandeau d'erreur distinct de " zone saine " : affiche
  # quand `read_fast_alert_raster()` leve une exception OU renvoie
  # NULL (typiquement cache S2 incomplet pour l'indice choisi -
  # courant pour NBR si B12 manque sur beaucoup de scenes).
  monitoring_fast_alerts_error_title = list(
    fr = "Raster d'alerte non calculable",
    en = "Alert raster could not be computed"
  ),
  monitoring_fast_alerts_empty_body = list(
    fr = "Aucun pixel n'a d\u00e9clench\u00e9 d'alerte sur la fen\u00eatre choisie. \u00c9largir la fen\u00eatre, relever le seuil ou changer la zone pour explorer d'autres sc\u00e9narios.",
    en = "No pixel triggered an alert in the chosen window. Widen the window, raise the threshold, or change zone to explore further."
  ),
  # v0.68.0 - Message NULL specifique a " aucune scene cachee ne
  # porte les bandes de cet indice dans la fenetre " (brief FAST 6
  # cartes nemeton@v0.65.0). Cas typique : NDMI demande B08+B11,
  # une zone sans B11 produit NULL pour NDMI sur cette periode.
  # Le `%s` recoit le nom de l'indice (NDVI/NBR/NDMI).
  monitoring_fast_alerts_no_scene = list(
    fr = "%s : aucune sc\u00e8ne cach\u00e9e ne porte les bandes de cet indice dans la fen\u00eatre (cache S2 vide ou incomplet pour les bandes requises).",
    en = "%s: no cached scene carries the required bands for this index in the window (S2 cache empty or missing required bands)."
  ),
  # v0.41.1 - popup_plot renamed to popup_coords : FAST alerts are
  # moving from per-placette markers to a pixel raster (cf. spec
  # validation-sampling). The popup row anchors the user on a *position*
  # rather than a logical plot, hence "Coordonnees" / "Coordinates".
  monitoring_fast_alert_popup_coords = list(
    fr = "Coordonn\u00e9es",
    en = "Coordinates"
  ),
  # v0.41.1 - "Severite" est conserve le temps que
  # nemeton::read_fast_alert_raster() tranche entre un score continu et
  # des classes discretes. Si score continu : reformuler en
  # monitoring_fast_alerts_legend_title ("Score d'alerte"). Si classes :
  # garder ce libelle.
  monitoring_fast_alert_popup_severity = list(
    fr = "S\u00e9v\u00e9rit\u00e9",
    en = "Severity"
  ),
  monitoring_fast_alert_popup_ndvi = list(
    fr = "NDVI",
    en = "NDVI"
  ),
  monitoring_fast_alert_popup_nbr = list(
    fr = "NBR",
    en = "NBR"
  ),
  monitoring_fast_alert_popup_last_obs = list(
    fr = "Derni\u00e8re observation",
    en = "Last observation"
  ),
  # v0.42.0 - wiring raster d'alerte FAST (spec 013, nemeton 0.46.0).
  # mod_monitoring_fast_alerts bascule de la liste markers per-placette
  # a addRasterImage(read_fast_alert_raster()). Le module expose un
  # toggle compte / rolling : `count` retourne un entier par pixel
  # (nombre de dates en alerte), `rolling` un continu (magnitude).
  # `legend_title` est utilise pour le mode rolling, `legend_count_title`
  # pour le mode count.
  # v0.45.0 - libelles revus apres tests user villards. "Compte" et
  # "Magnitude" etaient abstraits ; "Frequence" / "Intensite" parlent
  # davantage du sens metier (jours en alerte vs intensite du deficit
  # NDVI/NBR sur la fenetre roulante).
  monitoring_fast_alerts_mode_label = list(
    fr = "Mode du raster",
    en = "Raster mode"
  ),
  monitoring_fast_alerts_mode_count = list(
    fr = "Fr\u00e9quence",
    en = "Frequency"
  ),
  monitoring_fast_alerts_mode_rolling = list(
    fr = "Intensit\u00e9",
    en = "Intensity"
  ),
  monitoring_fast_alerts_mode_trend = list(
    fr = "Tendance",
    en = "Trend"
  ),
  monitoring_fast_alerts_badge_count = list(
    fr = "Alertes FAST \u2014 fr\u00e9quence des d\u00e9passements de seuil %s, \u00e0 la r\u00e9solution Sentinel-2 (10 m)",
    en = "FAST alerts \u2014 threshold-breach frequency for %s, at Sentinel-2 resolution (10 m)"
  ),
  monitoring_fast_alerts_badge_rolling = list(
    fr = "Alertes FAST \u2014 intensit\u00e9 du d\u00e9ficit %s sur fen\u00eatre roulante, \u00e0 la r\u00e9solution Sentinel-2 (10 m)",
    en = "FAST alerts \u2014 %s deficit intensity over a rolling window, at Sentinel-2 resolution (10 m)"
  ),
  monitoring_fast_alerts_badge_trend = list(
    fr = "Alertes FAST \u2014 tendance pluriannuelle du d\u00e9clin %s (Theil-Sen + Mann-Kendall), \u00e0 la r\u00e9solution Sentinel-2 (10 m)",
    en = "FAST alerts \u2014 multi-year decline trend for %s (Theil-Sen + Mann-Kendall), at Sentinel-2 resolution (10 m)"
  ),
  monitoring_trend_months = list(
    fr = "Mois du composite saisonnier",
    en = "Seasonal composite months"
  ),
  monitoring_trend_min_years = list(
    fr = "Ann\u00e9es minimum",
    en = "Minimum years"
  ),
  monitoring_trend_alpha = list(
    fr = "Seuil de significativit\u00e9 (alpha)",
    en = "Significance threshold (alpha)"
  ),
  index_ndmi = list(
    fr = "NDMI (humidit\u00e9)",
    en = "NDMI (moisture)"
  ),
  # v0.70.5 \u2014 Cl\u00e9s `monitoring_fast_ndmi_hint` et
  # `monitoring_fast_ndmi_b11_note` retir\u00e9es avec le helper
  # `.fast_ndmi_note()` (mod_monitoring_fast_alerts.R +
  # mod_monitoring_pixel_map.R). L'avertissement B11 \u00e9tait
  # obsol\u00e8te depuis le plancher c\u0153ur `nemeton (>= 0.65.1)`
  # (v0.69.1 app) : B11 cach\u00e9e syst\u00e9matiquement en best-effort
  # par `ingest_sentinel2_timeseries()` (spec 019 D3), donc le
  # message \u00ab r\u00e9-ingestion sans cache pour activer NDMI \u00bb ne
  # s'applique plus aux installations r\u00e9centes. Le hint
  # descriptif (\u00ab baisse sous stress hydrique \u00bb) est retir\u00e9
  # avec \u2014 \u00e9pure l'UI des sidebars FAST.
  # v0.55.0 - Cles utilisees par les toasts `fast_prewarm:*` emis par
  # le coeur (spec 018 nemeton@v0.61.0) consommes par l'observer
  # ingest_progress de mod_monitoring.R. Les noms `fast_mode_*` sont
  # courts car reutilisables hors du contexte " alerts " (Carte FAST
  # pourrait aussi vouloir afficher le libelle du mode si besoin).
  fast_mode_frequence = list(
    fr = "Fr\u00e9quence",
    en = "Frequency"
  ),
  fast_mode_intensite = list(
    fr = "Intensit\u00e9",
    en = "Intensity"
  ),
  fast_mode_trend = list(
    fr = "Tendance",
    en = "Trend"
  ),
  fast_prewarm_running = list(
    fr = "Pr\u00e9-calcul carte %s %s en cours\u2026",
    en = "Pre-computing %s %s map\u2026"
  ),
  fast_prewarm_done = list(
    fr = "Carte %s %s pr\u00eate.",
    en = "%s %s map ready."
  ),
  fast_prewarm_failed = list(
    fr = "Carte %s %s non calculable.",
    en = "%s %s map unavailable."
  ),
  fast_prewarm_cancelled = list(
    fr = "Pr\u00e9-calcul des cartes FAST annul\u00e9.",
    en = "FAST map pre-computation cancelled."
  ),
  # v0.70.1 - Toast court (4 s) emis a `fast_prewarm:complete` pour
  # signaler la fin du Diagnostic FAST cote UX. Le toast running
  # `fast_prewarm_progress` (persistent) est retire juste avant.
  # Sans ce signal, l'utilisateur ne savait pas si l'application
  # etait de nouveau disponible (le bouton " Lancer le diagnostic
  # FAST " se reactive automatiquement via l'observer status() mais
  # un signal explicite cote UI rassure).
  monitoring_fast_diagnostic_complete = list(
    fr = "Diagnostic FAST termin\u00e9 \u2014 application disponible.",
    en = "FAST diagnostic complete \u2014 application available."
  ),
  monitoring_fast_alerts_legend_title = list(
    fr = "Intensit\u00e9 du d\u00e9ficit",
    en = "Deficit intensity"
  ),
  monitoring_fast_alerts_legend_count_title = list(
    fr = "Jours en alerte",
    en = "Alert days"
  ),
  # v0.57.0 - Affichage du mask FAST en quartiles 0-4 (spec 017 D2
  # nemeton@v0.55.0+). Le mask categoriel sort de
  # `nemeton::compute_fast_alert_mask()`. La classe 0 (sain) est
  # rendue transparente - pas de libelle i18n necessaire pour elle.
  fast_alert_legend_title = list(
    fr = "S\u00e9v\u00e9rit\u00e9 de l'alerte (%s)",
    en = "Alert severity (%s)"
  ),
  fast_alert_class_1 = list(
    fr = "1 \u2014 Faible",
    en = "1 \u2014 Low"
  ),
  fast_alert_class_2 = list(
    fr = "2 \u2014 Mod\u00e9r\u00e9",
    en = "2 \u2014 Moderate"
  ),
  fast_alert_class_3 = list(
    fr = "3 \u2014 Fort",
    en = "3 \u2014 High"
  ),
  fast_alert_class_4 = list(
    fr = "4 \u2014 S\u00e9v\u00e8re",
    en = "4 \u2014 Severe"
  ),
  monitoring_fast_alerts_opacity_label = list(
    fr = "Opacit\u00e9 du raster",
    en = "Raster opacity"
  ),
  # v0.61.0 - Cle `monitoring_fast_alerts_raster_visible` retiree.
  # Visibilite du raster d'alerte pilotee par le LayersControl
  # Leaflet (entree " Alertes " sous " UGF ").
  monitoring_fast_alerts_threshold_label = list(
    fr = "Masquer en dessous du seuil",
    en = "Hide below threshold"
  ),
  # v0.42.0 - annotation des lignes horizontales de seuil sur le plot
  # modal pixel de Carte FAST (Livrable 3 spec 013). Format : %s recoit
  # le nom de la bande ("NDVI" / "NBR"), %.2f la valeur du seuil.
  monitoring_pixel_plot_threshold_fmt = list(
    fr = "seuil %s %.2f",
    en = "%s threshold %.2f"
  ),

  # v0.36.0 - Carte FORDEAD module (nemeton::read_fordead_dieback_mask)
  # Empty state shown tant que le writer coeur n'a pas shippe.
  monitoring_fordead_map_empty_title = list(
    fr = "Aucun masque FORDEAD disponible",
    en = "No FORDEAD mask available"
  ),
  monitoring_fordead_map_empty_body = list(
    fr = "Lancer un diagnostic FORDEAD pour cette zone (mode Sant\u00e9). Le masque classifi\u00e9 0..4 du d\u00e9p\u00e9rissement s'affichera ici d\u00e8s que le c\u0153ur Nemeton aura persist\u00e9 le r\u00e9sultat sur disque (postprocess hook pr\u00e9vu dans une release ult\u00e9rieure).",
    en = "Run a FORDEAD diagnostic for this zone (Health mode). The 0..4 classified dieback mask will appear here once the Nemeton core persists the run output on disk (postprocess hook scheduled for a later release)."
  ),
  monitoring_fordead_class_title = list(
    fr = "Classe de d\u00e9p\u00e9rissement",
    en = "Dieback class"
  ),
  # Partie B - selecteur de couche pixel de la Carte FORDEAD.
  monitoring_fordead_layer_label = list(
    fr = "Couche",
    en = "Layer"
  ),
  monitoring_fordead_date_label = list(
    fr = "D\u00e9tect\u00e9 jusqu'au",
    en = "Detected up to"
  ),
  monitoring_fordead_layer_severity = list(
    fr = "S\u00e9v\u00e9rit\u00e9 (0-4)",
    en = "Severity (0-4)"
  ),
  monitoring_fordead_layer_first_detection = list(
    fr = "Date de 1re d\u00e9tection",
    en = "First detection date"
  ),
  monitoring_fordead_layer_anomaly_index = list(
    fr = "Indice d'anomalie",
    en = "Anomaly index"
  ),
  monitoring_fordead_layer_confidence = list(
    fr = "Zone mod\u00e9lis\u00e9e",
    en = "Modelled area"
  ),
  monitoring_fordead_layer_modelled_yes = list(
    fr = "Mod\u00e9lis\u00e9",
    en = "Modelled"
  ),
  monitoring_fordead_layer_modelled_no = list(
    fr = "Non mod\u00e9lis\u00e9",
    en = "Not modelled"
  ),
  monitoring_fordead_layer_legend_date = list(
    fr = "Date de 1re d\u00e9tection",
    en = "First detection date"
  ),
  monitoring_fordead_layer_legend_index = list(
    fr = "Indice d'anomalie",
    en = "Anomaly index"
  ),
  monitoring_fordead_layer_unavailable = list(
    fr = "Couche indisponible pour ce diagnostic (relancer un run FORDEAD r\u00e9cent pour la g\u00e9n\u00e9rer).",
    en = "Layer unavailable for this run (re-run a recent FORDEAD diagnosis to generate it)."
  ),
  # Explications (bouton " i ") de chaque couche pixel FORDEAD.
  monitoring_fordead_layer_info_severity = list(
    fr = "Classe de d\u00e9p\u00e9rissement par pixel (0 = sain, 1 = faible, 2 = moyenne, 3 = forte, 4 = sol nu). Les pixels sains (0) sont transparents : seuls les pixels affect\u00e9s sont peints.",
    en = "Per-pixel dieback class (0 = healthy, 1 = low, 2 = moderate, 3 = high, 4 = bare soil). Healthy pixels (0) are transparent: only affected pixels are painted."
  ),
  monitoring_fordead_layer_info_first_detection = list(
    fr = "Date de la 1re anomalie de d\u00e9p\u00e9rissement d\u00e9tect\u00e9e pour chaque pixel (du plus ancien au plus r\u00e9cent). Utile pour rep\u00e9rer la progression dans le temps.",
    en = "Date of the first detected dieback anomaly for each pixel (oldest to most recent). Useful to track progression over time."
  ),
  monitoring_fordead_layer_info_anomaly_index = list(
    fr = "Intensit\u00e9 continue de l'anomalie au dernier \u00e9tat (dernier indice d'anomalie CRSWIR). Plus la valeur est \u00e9lev\u00e9e, plus l'\u00e9cart au mod\u00e8le sain est marqu\u00e9.",
    en = "Continuous anomaly intensity at the latest state (last CRSWIR anomaly index). Higher values mean a stronger departure from the healthy model."
  ),
  monitoring_fordead_layer_info_confidence = list(
    fr = "Pixels pour lesquels FORDEAD a pu calibrer un mod\u00e8le exploitable (zone mod\u00e9lis\u00e9e). Hors de cette zone, le diagnostic n'est pas fiable.",
    en = "Pixels for which FORDEAD could calibrate a usable model (modelled area). Outside this area the diagnosis is not reliable."
  ),
  monitoring_fordead_class_0 = list(
    fr = "sain",
    en = "healthy"
  ),
  monitoring_fordead_class_1 = list(
    fr = "faible",
    en = "low"
  ),
  monitoring_fordead_class_2 = list(
    fr = "moyenne",
    en = "medium"
  ),
  monitoring_fordead_class_3 = list(
    fr = "forte",
    en = "high"
  ),
  monitoring_fordead_class_4 = list(
    fr = "sol nu",
    en = "bare soil"
  ),

  # v0.59.0 (TODO #3) - Modal diagnostic pixel CRSWIR au clic sur la
  # carte FORDEAD. Affiche la serie CRSWIR observee vs la prediction
  # harmonique du modele FORDEAD, avec marqueur vertical sur la
  # date de 1re anomalie detectee.
  monitoring_fordead_pixel_modal_title_fmt = list(
    fr = "Pixel CRSWIR FORDEAD \u2014 %.5f, %.5f",
    en = "FORDEAD CRSWIR pixel \u2014 %.5f, %.5f"
  ),
  monitoring_fordead_pixel_observed = list(
    fr = "Observ\u00e9",
    en = "Observed"
  ),
  monitoring_fordead_pixel_predicted = list(
    fr = "Pr\u00e9dit (harmonique)",
    en = "Predicted (harmonic)"
  ),
  monitoring_fordead_pixel_first_anomaly = list(
    fr = "1re anomalie",
    en = "First anomaly"
  ),
  monitoring_fordead_pixel_yaxis = list(
    fr = "Indice",
    en = "Index"
  ),
  # v0.72.0 \u2014 Wording plus explicite : la cause principale du NULL
  # est un clic hors zone mod\u00e9lis\u00e9e (extent du bundle FORDEAD plus
  # petit que l'AOI rendue sur la carte). On donne une instruction
  # actionnable. Duration toast bump\u00e9e \u00e0 8 s c\u00f4t\u00e9 handler.
  monitoring_fordead_pixel_no_data = list(
    fr = "Aucune s\u00e9rie CRSWIR disponible pour ce pixel. Cliquez DANS la zone d'alerte color\u00e9e du raster (extent mod\u00e9lis\u00e9 plus petit que l'AOI).",
    en = "No CRSWIR series available for this pixel. Click WITHIN the coloured alert zone of the raster (modelled extent smaller than the AOI)."
  ),
  # v0.72.0 \u2014 Nouvelles courbes/annotations du modal CRSWIR
  # enrichi (consume `seuil_haut`, `anomalie`, `dans_zone_validite`
  # du dataframe `nemeton::read_fordead_pixel_series()`).
  monitoring_fordead_pixel_threshold = list(
    fr = "Seuil de d\u00e9tection (pr\u00e9dit + \u0394)",
    en = "Detection threshold (predicted + \u0394)"
  ),
  monitoring_fordead_pixel_anomaly = list(
    fr = "Anomalie d\u00e9tect\u00e9e",
    en = "Detected anomaly"
  ),
  # Cat\u00e9gories de points du graphique pixel FORDEAD (rendu canonique
  # FORDEAD : training / healthy / anomaly / confirmed anomaly).
  monitoring_fordead_pixel_training = list(
    fr = "Entra\u00eenement",
    en = "Training"
  ),
  monitoring_fordead_pixel_healthy = list(
    fr = "Sain",
    en = "Healthy"
  ),
  monitoring_fordead_pixel_confirmed = list(
    fr = "Anomalie confirm\u00e9e",
    en = "Confirmed anomaly"
  ),
  monitoring_fordead_pixel_outside_validity = list(
    fr = "Pixel hors zone de validit\u00e9 (essence non calibr\u00e9e)",
    en = "Pixel outside calibration validity (uncalibrated species)"
  ),

  # ----- Pixel map sub-tab (spec 010) -----
  monitoring_pixel_map_title = list(
    fr = "Carte pixel \u2014 NDVI / NBR / NDMI \u00e0 la r\u00e9solution Sentinel-2 (10 m)",
    en = "Pixel map \u2014 NDVI / NBR / NDMI at Sentinel-2 native resolution (10 m)"
  ),
  monitoring_pixel_map_index = list(
    fr = "Indice spectral",
    en = "Spectral index"
  ),
  monitoring_pixel_map_date = list(
    fr = "Date d'observation",
    en = "Observation date"
  ),
  # v0.61.0 - Cle `monitoring_pixel_map_raster_visible` retiree.
  # Visibilite du raster pilotee par le LayersControl Leaflet
  # (entree `"NDVI/NBR"`). Seul le slider d'opacite reste.
  monitoring_pixel_map_raster_opacity = list(
    fr = "Opacit\u00e9 du raster",
    en = "Raster opacity"
  ),
  monitoring_pixel_map_click_hint = list(
    fr = "Clique sur un pixel pour voir sa s\u00e9rie compl\u00e8te (NDMI + NDVI + NBR).",
    en = "Click a pixel for its full series (NDMI + NDVI + NBR)."
  ),
  monitoring_pixel_map_modal_title_fmt = list(
    fr = "Pixel \u00e0 (lat: %.5f, lon: %.5f)",
    en = "Pixel at (lat: %.5f, lon: %.5f)"
  ),
  # v0.52.16 \u2014 cl\u00e9s i18n `monitoring_pixel_map_placette_modal_title_fmt`
  # et `monitoring_pixel_map_no_placette_data` retir\u00e9es : la modale
  # \u00ab clic marqueur placette \u00bb n'existe plus (FAST = pure raster
  # per-pixel, sans contact avec les placettes Terrain).
  monitoring_pixel_map_no_cache = list(
    fr = "Pas de cache disque disponible. Lance le diagnostic FAST pour peupler le cache COG.",
    en = "No disk cache available. Run a FAST diagnosis to populate the COG cache."
  ),
  # v0.44.0 - diagnostic empty-states pour Carte FAST. Distingue le cas
  # "cache absent" (existant) de "cache present mais 0 obs en DB"
  # (typique 403 SAS-token-expiry sur ingest long) et "build_index_stack
  # KO" (extents incoherents entre scenes, multi-tuile MGRS).
  monitoring_pixel_map_cache_no_obs_fmt = list(
    fr = "Cache COG pr\u00e9sent (%d sc\u00e8nes sur disque) mais aucune observation extraite en base. C\u2019est probablement d\u00fb \u00e0 des erreurs HTTP 403 pendant la phase de crop (tokens SAS Azure expir\u00e9s sur ingest long). Relance le diagnostic FAST.",
    en = "COG cache present (%d scenes on disk) but no observation extracted to the database. Typically caused by HTTP 403 errors during the crop phase (Azure SAS tokens expiring on long ingestions). Re-run the FAST diagnosis."
  ),
  monitoring_pixel_map_stack_failed_fmt = list(
    fr = "Empilement raster \u00e9chou\u00e9 : %s. Probablement des extents incoh\u00e9rents entre sc\u00e8nes (multi-tuile MGRS ou re-fetch partiel du cache).",
    en = "Raster stacking failed: %s. Likely extent mismatch between scenes (multi-tile MGRS or partial cache re-fetch)."
  ),
  monitoring_pixel_map_loading = list(
    fr = "Construction du stack d'indices\u2026",
    en = "Building index stack\u2026"
  ),
  monitoring_pixel_map_no_pixel = list(
    fr = "Aucune donn\u00e9e pour ce pixel (hors emprise ou bandes manquantes).",
    en = "No data for this pixel (out of bounds or missing bands)."
  ),
  monitoring_pixel_map_computing = list(
    fr = "Calcul du graphique pixel en cours\u2026",
    en = "Computing the pixel chart\u2026"
  ),
  monitoring_pixel_map_fullscreen = list(
    fr = "Plein \u00e9cran",
    en = "Fullscreen"
  ),
  monitoring_fast_raster_computing = list(
    fr = "Calcul du raster d'alerte en cours\u2026",
    en = "Computing the alert raster\u2026"
  ),
  # Indicateur unique bas-droite affiche des l'arrivee sur l'onglet Suivi
  # sanitaire, maintenu tant qu'un calcul lourd tourne (raster d'alerte FAST
  # ou build_index_stack du pixel map). Evite la fenetre sans feedback ou
  # l'utilisateur pouvait cliquer dans le vide pendant le scan a froid.
  monitoring_computing = list(
    fr = "Calcul en cours\u2026",
    en = "Computing\u2026"
  ),
  # --- Lissage d'affichage de la s\u00e9rie pixel (spec 026) -----------------
  monitoring_pixel_smooth_win_label = list(
    fr = "Lissage (jours)",
    en = "Smoothing (days)"
  ),
  monitoring_pixel_smooth_method_label = list(
    fr = "M\u00e9thode de lissage",
    en = "Smoothing method"
  ),
  monitoring_pixel_smooth_rolling = list(
    fr = "M\u00e9diane glissante",
    en = "Rolling median"
  ),
  monitoring_pixel_smooth_loess = list(
    fr = "LOESS",
    en = "LOESS"
  ),
  monitoring_pixel_smooth_harmonic = list(
    fr = "Harmonique",
    en = "Harmonic"
  ),
  monitoring_pixel_smooth_nharm_label = list(
    fr = "Harmoniques (cycles annuels)",
    en = "Harmonics (annual cycles)"
  ),
  monitoring_pixel_smooth_hover = list(
    fr = "liss\u00e9",
    en = "smoothed"
  ),
  # --- Graphe de tendance par pixel (Alertes FAST, mode Tendance) -------
  yes = list(fr = "oui", en = "yes"),
  no  = list(fr = "non", en = "no"),
  fast_trend_pixel_computing = list(
    fr = "Calcul du graphique de tendance en cours\u2026",
    en = "Computing the trend chart\u2026"
  ),
  fast_trend_pixel_no_data = list(
    fr = "Aucune donn\u00e9e de tendance pour ce pixel (hors emprise, bandes manquantes ou ann\u00e9es insuffisantes).",
    en = "No trend data for this pixel (out of bounds, missing bands or not enough years)."
  ),
  fast_trend_pixel_title_fmt = list(
    fr = "Tendance %s \u2014 pixel (%s, %s)",
    en = "%s trend \u2014 pixel (%s, %s)"
  ),
  fast_trend_pixel_xaxis = list(fr = "Ann\u00e9e", en = "Year"),
  fast_trend_pixel_yaxis = list(
    fr = "%s composite estival",
    en = "%s summer composite"
  ),
  fast_trend_pixel_theilsen = list(
    fr = "Tendance Theil-Sen",
    en = "Theil-Sen trend"
  ),
  fast_trend_pixel_slope_fmt = list(
    fr = "Pente : %s /an",
    en = "Slope: %s /yr"
  ),
  fast_trend_pixel_pvalue_fmt = list(
    fr = "p (Mann-Kendall) : %s",
    en = "p (Mann-Kendall): %s"
  ),
  fast_trend_pixel_signif_fmt = list(
    fr = "D\u00e9clin significatif : %s",
    en = "Significant decline: %s"
  ),
  fast_trend_pixel_nyears_fmt = list(
    fr = "Ann\u00e9es valides : %s",
    en = "Valid years: %s"
  ),
  fast_trend_pixel_severity_fmt = list(
    fr = "Classe de s\u00e9v\u00e9rit\u00e9 : %s",
    en = "Severity class: %s"
  ),
  fast_trend_pixel_fullscreen = list(
    fr = "Plein \u00e9cran",
    en = "Fullscreen"
  ),
  monitoring_pixel_map_scene_count_fmt = list(
    fr = "%d sc\u00e8nes disponibles dans le cache.",
    en = "%d scenes available in the cache."
  ),
  # v0.36.5 \u2014 card \u00ab Zone saine \u00bb (Carte FORDEAD, overlay) quand un run
  # se termine sans pixel affect\u00e9. \u00c9vite que l'utilisateur confonde
  # \u00ab pas encore lanc\u00e9 \u00bb / \u00ab run en cours \u00bb / \u00ab 0 anomalie \u00bb.
  # v0.92.x \u2014 `monitoring_alerts_placeholder` + les variantes meta de la
  # card sont retir\u00e9es avec le sous-onglet \u00ab Alertes FORDEAD \u00bb (doublon
  # de la Carte FORDEAD). L'overlay du sous-module n'affiche que titre+body.
  monitoring_fordead_no_alerts_title = list(
    fr = "Zone saine \u2014 aucune anomalie d\u00e9tect\u00e9e",
    en = "Healthy zone \u2014 no anomaly detected"
  ),
  monitoring_fordead_no_alerts_body = list(
    fr = "Aucun pixel ne d\u00e9passe le seuil d'anomalie de d\u00e9p\u00e9rissement sur la p\u00e9riode. Le diagnostic FORDEAD s'est termin\u00e9 sans d\u00e9tecter de zone affect\u00e9e.",
    en = "No pixel exceeds the dieback anomaly threshold over the period. The FORDEAD diagnosis completed without detecting any affected area."
  ),

  # ----- Sous-onglets de mode (FAST / FORDEAD / RECONFORT) -----
  # Acronymes de methode, identiques en FR et EN.
  monitoring_onglet_fast = list(fr = "FAST", en = "FAST"),
  monitoring_onglet_fordead = list(fr = "FORDEAD", en = "FORDEAD"),
  monitoring_onglet_reconfort = list(fr = "RECONFORT", en = "RECONFORT"),
  monitoring_mode_quick_help = list(
    fr = "D\u00e9tection de chocs r\u00e9cents (coupe, chablis, incendie) via NDMI/NDVI/NBR rolling-window + trend.",
    en = "Detect recent shocks (cut, windthrow, fire) using NDMI/NDVI/NBR rolling-window + trend."
  ),
  monitoring_mode_health_help = list(
    fr = "D\u00e9tection de d\u00e9p\u00e9rissement progressif (scolyte, s\u00e9cheresse) via FORDEAD.",
    en = "Detect progressive dieback (bark beetle, drought) using FORDEAD."
  ),

  # ----- FORDEAD parameters -----
  monitoring_dates_training_label = list(
    fr = "P\u00e9riode d'entra\u00eenement (saine)",
    en = "Training period (healthy reference)"
  ),
  monitoring_dates_monitoring_label = list(
    fr = "P\u00e9riode de suivi",
    en = "Monitoring period"
  ),
  monitoring_dates_observation_label = list(
    fr = "P\u00e9riode d'observation",
    en = "Observation period"
  ),
  monitoring_threshold_anomaly = list(
    fr = "Seuil d'anomalie (CRSWIR)",
    en = "Anomaly threshold (CRSWIR)"
  ),
  monitoring_vegetation_index = list(
    fr = "Indice de v\u00e9g\u00e9tation",
    en = "Vegetation index"
  ),
  monitoring_run_health_btn = list(
    fr = "Lancer le diagnostic FORDEAD",
    en = "Run FORDEAD diagnosis"
  ),
  monitoring_health_starting = list(
    fr = "Diagnostic FORDEAD lanc\u00e9. Premier calcul : plusieurs heures \u00e0 un jour si toutes les dates ne sont pas d\u00e9j\u00e0 t\u00e9l\u00e9charg\u00e9es par le Diagnostic FAST ; nettement plus rapide ensuite.",
    en = "FORDEAD diagnosis started. First run: several hours to a day if not all dates have already been downloaded by FAST; much faster afterwards."
  ),
  monitoring_health_success = list(
    fr = "Diagnostic termin\u00e9 : %d alertes ins\u00e9r\u00e9es en %.0f s.",
    en = "Diagnosis completed: %d alerts inserted in %.0f s."
  ),
  # Phase A (spec 008 \u00a715, D2) \u2014 le c\u0153ur ne renvoie plus de d\u00e9compte
  # d'alertes (n_alerts_inserted = NA ; \u00ab zone saine \u00bb se d\u00e9cide sur le
  # raster, pas sur un compte DB). La notif de fin n'annonce donc plus
  # \u00ab N alertes \u00bb \u2014 uniquement la dur\u00e9e. Le verdict sain/affect\u00e9 est lu
  # sur la carte FORDEAD (raster masqu\u00e9 par strate).
  # spec 008 sect.5 - La duree est FORMATEE par l'appelant (format_elapsed) avant
  # d'arriver ici : " 13 min 39 s ", plus " 819 s ". D'ou %s et non %.0f.
  monitoring_health_success_done = list(
    fr = "Diagnostic FORDEAD termin\u00e9 en %s.",
    en = "FORDEAD diagnosis completed in %s."
  ),
  # spec 008 sect.3 - Un job tue par le plafond memoire (cgroup MemoryMax pose par
  # le coeur) sort en SIGKILL -> exit 137. Le message brut (" ... failed for zone 3
  # (exit 137) ") ne dit rien a l'utilisateur : on lui substitue une consigne.
  monitoring_error_oom = list(
    fr = "Le calcul a d\u00e9pass\u00e9 la m\u00e9moire disponible et a \u00e9t\u00e9 arr\u00eat\u00e9. Fermez les autres applications, ou r\u00e9duisez l'emprise de la zone, puis relancez.",
    en = "The computation ran out of memory and was stopped. Close other applications, or reduce the zone extent, then run again."
  ),
  monitoring_error_oom_short = list(
    fr = "M\u00e9moire insuffisante",
    en = "Out of memory"
  ),
  monitoring_health_error = list(
    fr = "Erreur lors du diagnostic FORDEAD",
    en = "FORDEAD diagnosis error"
  ),
  monitoring_health_phase_fmt = list(
    fr = "FORDEAD \u2014 phase %s (%d/%d)",
    en = "FORDEAD \u2014 phase %s (%d/%d)"
  ),
  monitoring_health_phase_simple_fmt = list(
    fr = "FORDEAD \u2014 phase %s",
    en = "FORDEAD \u2014 phase %s"
  ),

  # ----- FORDEAD phase toasts (v0.32.0) ---------------------------------
  # Templates use glue-style {placeholder} args because get_i18n()$t()
  # runs glue::glue() on the result. The fordead:* dispatcher in
  # R/mod_monitoring.R passes named args matching these placeholders.
  # Per-phase labels are resolved by .fordead_phase_label() - when a
  # future nemeton release emits a phase_name with no matching key
  # here, a Title-Cased version of the raw name is used as fallback.
  #
  # Accents are encoded as \uXXXX per the convention enforced in this
  # file (utils_i18n.R, ~360 keys - see CLAUDE.md i18n rule 4).
  monitoring_fordead_phase_progress = list(
    fr = "Phase {n}/{total} \u2014 {label}",
    en = "Phase {n}/{total} \u2014 {label}"
  ),
  monitoring_fordead_phase_done = list(
    fr = "\u2713 {label}",
    en = "\u2713 {label}"
  ),
  monitoring_fordead_complete = list(
    fr = "FORDEAD termin\u00e9 \u00b7 {n} alertes \u00b7 {duree}",
    en = "FORDEAD complete \u00b7 {n} alerts \u00b7 {duree}"
  ),
  monitoring_fordead_error = list(
    fr = "FORDEAD \u00e9chec en {phase} : {msg}",
    en = "FORDEAD failed at {phase}: {msg}"
  ),

  # ----- RECONFORT (L6, spec 021) ---------------------------------------
  # 3e mode de Suivi sanitaire : deperissement des feuillus via RECONFORT
  # (CRSWIR + CRre, pas de modele harmonique). Accents en \uXXXX (rule 4).
  # v0.106.6 - " Quelques minutes " retire : c'etait FAUX. Un run RECONFORT peut
  # durer des heures, voire des jours (l'emprise et le nombre de dates S2
  # gouvernent tout). Ne plus annoncer AUCUNE duree : le chrono sous le bouton
  # dit la verite pendant le run, une promesse figee dans l'aide ne peut que
  # mentir. Depuis nemeton 2026.12.4 le moteur NATIF R est le defaut (aucun
  # Python) ; la voie conda IOTA2/GEODES reste une option du coeur.
  monitoring_mode_reconfort_help = list(
    fr = "D\u00e9tection du d\u00e9p\u00e9rissement des feuillus (ch\u00eane, ch\u00e2taignier) via RECONFORT (CRSWIR + CRre). Moteur natif R par d\u00e9faut (aucun environnement Python requis) ; la voie IOTA\u00b2 reste disponible en option.",
    en = "Detect broadleaf dieback (oak, chestnut) using RECONFORT (CRSWIR + CRre). Native R engine by default (no Python environment required); the IOTA\u00b2 route remains available as an option."
  ),
  # " Carte RECONFORT " : l'onglet affiche les RASTERS du run (score, classes de
  # sante, probabilite) + le clic-pixel. La couche vectorielle d'alertes a ete
  # supprimee en v0.106.4 (nom de cle conserve, legacy).
  monitoring_subtab_pixel_map_reconfort = list(
    fr = "Alertes RECONFORT",
    en = "RECONFORT alerts"
  ),
  monitoring_reconfort_outside_validity = list(
    fr = "Zone hors domaine de calibration RECONFORT \u2014 r\u00e9sultats indicatifs (avertissement, non bloquant).",
    en = "Zone outside the RECONFORT calibration domain \u2014 results are indicative (advisory, non-blocking)."
  ),
  monitoring_reconfort_outside_validity_title = list(
    fr = "Zone hors domaine de calibration RECONFORT",
    en = "Area outside the RECONFORT calibration domain"
  ),
  # v0.106.4 - Bandeau " composition d'essences " RECONFORT, symetrique du
  # bandeau FORDEAD (monitoring_warning_species_*). RECONFORT est calibre sur
  # les FEUILLUS : chene, chataignier, pin sylvestre.
  monitoring_reconfort_species_title = list(
    fr = "Composition d'essences hors domaine valid\u00e9",
    en = "Species composition outside validated domain"
  ),
  monitoring_reconfort_species_body = list(
    fr = "Seulement %.0f %% de ch\u00eane + ch\u00e2taignier + pin sylvestre selon BD For\u00eat v2. RECONFORT n'est calibr\u00e9 que sur ces essences.",
    en = "Only %.0f%% of oak + chestnut + Scots pine according to BD For\u00eat v2. RECONFORT is only calibrated on these species."
  ),
  monitoring_reconfort_year_incomplete = list(
    fr = "Ann\u00e9e Sentinel-2 incompl\u00e8te : la saison n'est pas termin\u00e9e. Choisissez au plus la derni\u00e8re ann\u00e9e compl\u00e8te.",
    en = "Incomplete Sentinel-2 year: the season is not over yet. Pick at most the latest complete year."
  ),
  # --- Planche pixel deperissement 4 panneaux (Partie B) ---
  pixel_planche_title = list(fr = "Pixel \u2014 s\u00e9ries pluriannuelles des deux indices (fond orange = \u00e9t\u00e9)", en = "Pixel \u2014 multi-year series of both indices (orange band = summer)"),
  pixel_title_of_species = list(fr = "Pixel de %s", en = "%s pixel"),
  pixel_title_bare = list(fr = "Pixel", en = "Pixel"),
  pixel_title_suffix = list(fr = " \u2014 s\u00e9ries pluriannuelles des deux indices (fond orange = \u00e9t\u00e9)", en = " \u2014 multi-year series of both indices (orange band = summer)"),
  pixel_title_coords_fmt = list(fr = "lat : %.5f, lon : %.5f", en = "lat: %.5f, lon: %.5f"),
  pixel_smooth_label = list(fr = "Lissage", en = "Smoothing"),
  pixel_points_label = list(fr = "Observations brutes",
                            en = "Raw observations"),
  pixel_trough_swir = list(fr = "Trajectoire du creux estival CRswir", en = "Summer CRswir trough trajectory"),
  pixel_peak_re = list(fr = "Trajectoire du pic estival CRre", en = "Summer CRre peak trajectory"),
  pixel_centroids = list(fr = "Centro\u00efdes annuels", en = "Annual centroids"),
  pixel_doy_axis = list(fr = "Jour de l'ann\u00e9e", en = "Day of year"),
  pixel_cycles_swir = list(fr = "CRswir : cycles annuels repli\u00e9s", en = "CRswir: folded annual cycles"),
  pixel_cycles_re = list(fr = "CRre : cycles annuels repli\u00e9s", en = "CRre: folded annual cycles"),
  pixel_state_space = list(fr = "Espace CRswir \u00d7 CRre (\u00e9t\u00e9)", en = "CRswir \u00d7 CRre space (summer)"),
  pixel_year = list(fr = "Ann\u00e9e", en = "Year"),
  pixel_legend_crswir = list(fr = "CRswir (lissage l\u00e9ger)", en = "CRswir (light smoothing)"),
  pixel_legend_crre = list(fr = "CRre (lissage l\u00e9ger)", en = "CRre (light smoothing)"),
  pixel_axis_crswir = list(fr = "CRswir (\u2191 = plus d'eau)", en = "CRswir (\u2191 = more water)"),
  pixel_axis_crre = list(fr = "CRre (\u2191 = plus de chlorophylle)", en = "CRre (\u2191 = more chlorophyll)"),
  pixel_axis_crswir_water = list(fr = "CRswir (eau)", en = "CRswir (water)"),
  pixel_axis_crre_chloro = list(fr = "CRre (chlorophylle)", en = "CRre (chlorophyll)"),
  pixel_annot_trough = list(fr = "creux estival qui s'enfonce", en = "deepening summer trough"),
  pixel_annot_peak = list(fr = "pic plus faible = s\u00e9nescence pr\u00e9coce", en = "lower peak = early senescence"),
  pixel_annot_drift = list(fr = "d\u00e9rive vers eau ET chloro. basses", en = "drift toward low water AND chlorophyll"),
  pixel_smooth_none = list(fr = "Aucun", en = "None"),
  pixel_smooth_light = list(fr = "L\u00e9ger", en = "Light"),
  pixel_table_label = list(fr = "Table des donn\u00e9es (s\u00e9rie pixel)",
                           en = "Data table (pixel series)"),
  pixel_plot_alt = list(
    fr = "Planche 4 panneaux du suivi pluriannuel du pixel : s\u00e9ries CRswir/CRre \u00e0 double axe, cycles annuels repli\u00e9s et espace d'\u00e9tat.",
    en = "4-panel plate of multi-year pixel monitoring: dual-axis CRswir/CRre series, folded annual cycles and state space."
  ),
  monitoring_reconfort_outside_validity_body = list(
    fr = "R\u00e9sultats indicatifs (avertissement, non bloquant).",
    en = "Results are indicative (advisory, non-blocking)."
  ),
  # v0.106.4 - la carte est 100 % raster : l'etat vide ne parle plus d'" alertes "
  # mais de l'absence de RUN (rien a afficher tant qu'aucun diagnostic n'a tourne).
  monitoring_reconfort_map_empty_title = list(
    fr = "Aucun run RECONFORT",
    en = "No RECONFORT run"
  ),
  monitoring_reconfort_map_empty_body = list(
    fr = "Lancez un diagnostic RECONFORT ou s\u00e9lectionnez une zone disposant d'un run pour afficher les cartes (score, classes de sant\u00e9, probabilit\u00e9).",
    en = "Run a RECONFORT diagnosis or pick a zone with an existing run to display the maps (score, health classes, probability)."
  ),
  monitoring_reconfort_pixel_no_data = list(
    fr = "Diagnostic pixel indisponible \u00e0 cet emplacement (aucun run RECONFORT, ou pixel hors emprise mod\u00e9lis\u00e9e).",
    en = "Pixel diagnosis unavailable here (no RECONFORT run, or pixel outside the modelled extent)."
  ),
  monitoring_reconfort_crswir = list(
    fr = "CRSWIR observ\u00e9",
    en = "Observed CRSWIR"
  ),
  monitoring_reconfort_crre = list(
    fr = "CRre observ\u00e9",
    en = "Observed CRre"
  ),
  monitoring_reconfort_species = list(fr = "Essence", en = "Species"),
  monitoring_reconfort_model = list(fr = "Mod\u00e8le", en = "Model"),
  monitoring_reconfort_pixel_yaxis = list(
    fr = "Indice spectral",
    en = "Spectral index"
  ),
  monitoring_reconfort_pixel_modal_title_fmt = list(
    fr = "Diagnostic pixel RECONFORT (%.5f, %.5f)",
    en = "RECONFORT pixel diagnosis (%.5f, %.5f)"
  ),
  monitoring_reconfort_s2_year = list(
    fr = "Ann\u00e9e Sentinel-2",
    en = "Sentinel-2 year"
  ),
  # ----- RECONFORT couches carte (toggles + opacit\u00e9) -----
  # Libell\u00e9s \u00e9mis par le manifeste c\u0153ur (reconfort_layer_manifest$label_key).
  reconfort_couches = list(
    fr = "Couches",
    en = "Layers"
  ),
  reconfort_opacite = list(
    fr = "Opacit\u00e9 du raster",
    en = "Raster opacity"
  ),
  reconfort_couche_score = list(
    fr = "Score de d\u00e9p\u00e9rissement",
    en = "Dieback score"
  ),
  reconfort_couche_classes = list(
    fr = "Classes de sant\u00e9",
    en = "Health classes"
  ),
  # nemeton >= 0.199.0 : la couche `probability` est P(atteinte) =
  # P(deperissant) + P(tres deperissant), une bande, 0-1000, haut = mauvais.
  reconfort_couche_proba = list(
    fr = "Probabilit\u00e9 d'atteinte",
    en = "Probability of dieback"
  ),
  # Info-bulles " i " par couche (parite FORDEAD).
  reconfort_couche_score_info = list(
    fr = "Score continu de d\u00e9p\u00e9rissement issu du mod\u00e8le RECONFORT. Plus la valeur est \u00e9lev\u00e9e, plus le d\u00e9p\u00e9rissement est s\u00e9v\u00e8re. \u00c9chelle de couleur par quantiles (pleine intensit\u00e9).",
    en = "Continuous dieback score from the RECONFORT model. Higher means more severe dieback. Quantile colour scale (full contrast)."
  ),
  reconfort_couche_classes_info = list(
    fr = "Classification en classes de sant\u00e9 (1-sain transparent, 2-d\u00e9p\u00e9rissant, 3-tr\u00e8s d\u00e9p\u00e9rissant). Seuls les pixels affect\u00e9s sont peints.",
    en = "Health-class classification (1-healthy transparent, 2-declining, 3-severely declining). Only affected pixels are painted."
  ),
  reconfort_couche_proba_info = list(
    fr = "Probabilit\u00e9 que le pixel soit d\u00e9p\u00e9rissant ou tr\u00e8s d\u00e9p\u00e9rissant (somme des deux classes), de 0 \u00e0 1000 ; plus c'est haut, plus c'est grave. \u00c9chelle de couleur par quantiles.",
    en = "Probability that the pixel is declining or severely declining (sum of both classes), 0 to 1000; higher is worse. Quantile colour scale."
  ),
  monitoring_run_reconfort_btn = list(
    fr = "Lancer le diagnostic RECONFORT",
    en = "Run RECONFORT diagnosis"
  ),
  monitoring_reconfort_run_unavailable = list(
    fr = "Lancement RECONFORT indisponible. Le moteur natif n\u2019a pas besoin de Python ; seule la voie IOTA\u00b2 (option) exige l\u2019environnement conda IOTA\u00b2/GEODES. La carte et le diagnostic restent accessibles sur les runs d\u00e9j\u00e0 produits.",
    en = "RECONFORT run unavailable. The native engine needs no Python; only the IOTA\u00b2 route (optional) requires the IOTA\u00b2/GEODES conda environment. The map and pixel diagnosis remain available on existing runs."
  ),
  monitoring_reconfort_starting = list(
    fr = "Diagnostic RECONFORT lanc\u00e9. Premier calcul \u00e0 froid : plusieurs heures ; nettement plus rapide ensuite.",
    en = "RECONFORT diagnosis started. First cold run: several hours; much faster afterwards."
  ),
  monitoring_reconfort_success = list(
    fr = "Diagnostic RECONFORT termin\u00e9 : %d alertes ins\u00e9r\u00e9es en %s.",
    en = "RECONFORT diagnosis completed: %d alerts inserted in %s."
  ),
  monitoring_reconfort_error = list(
    fr = "Erreur lors du diagnostic RECONFORT",
    en = "RECONFORT diagnosis error"
  ),
  monitoring_reconfort_phase_progress = list(
    fr = "Phase {n}/{total} \u2014 {label}",
    en = "Phase {n}/{total} \u2014 {label}"
  ),
  monitoring_reconfort_phase_done = list(
    fr = "\u2713 {label}",
    en = "\u2713 {label}"
  ),
  monitoring_reconfort_ingest_listed = list(
    fr = "Ingestion S2 \u00b7 {total} sc\u00e8ne(s) \u00e0 traiter",
    en = "S2 ingestion \u00b7 {total} scene(s) to process"
  ),
  monitoring_reconfort_ingest_item = list(
    fr = "Sc\u00e8ne {n}/{total} \u2014 {detail}",
    en = "Scene {n}/{total} \u2014 {detail}"
  ),
  monitoring_reconfort_step_download = list(
    fr = "t\u00e9l\u00e9chargement",
    en = "downloading"
  ),
  monitoring_reconfort_step_crop = list(
    fr = "extraction + recadrage AOI",
    en = "extracting + cropping to AOI"
  ),
  monitoring_reconfort_step_done = list(
    fr = "recadr\u00e9e",
    en = "cropped"
  ),
  monitoring_reconfort_step_cached = list(
    fr = "d\u00e9j\u00e0 en cache",
    en = "already cached"
  ),
  monitoring_reconfort_step_failed = list(
    fr = "\u00e9chec, ignor\u00e9e",
    en = "failed, skipped"
  ),
  monitoring_reconfort_complete = list(
    fr = "RECONFORT termin\u00e9 \u00b7 {n} alertes \u00b7 {duree}",
    en = "RECONFORT complete \u00b7 {n} alerts \u00b7 {duree}"
  ),
  monitoring_reconfort_phase_env = list(
    fr = "Pr\u00e9paration de l'environnement",
    en = "Environment setup"
  ),
  monitoring_reconfort_phase_model = list(
    fr = "Chargement du mod\u00e8le",
    en = "Model loading"
  ),
  monitoring_reconfort_phase_ingest = list(
    fr = "Ingestion Sentinel-2",
    en = "Sentinel-2 ingestion"
  ),
  monitoring_reconfort_phase_mapprod = list(
    fr = "Production des cartes",
    en = "Map production"
  ),
  monitoring_reconfort_phase_postprocess = list(
    fr = "Post-traitement",
    en = "Post-processing"
  ),
  monitoring_reconfort_phase_persist = list(
    fr = "Persistance des r\u00e9sultats",
    en = "Persisting results"
  ),
  monitoring_reconfort_phase_mask = list(
    fr = "Masque forestier",
    en = "Forest mask"
  ),
  monitoring_reconfort_phase_tiles = list(
    fr = "Tuiles",
    en = "Tiles"
  ),
  monitoring_reconfort_phase_stage = list(
    fr = "Pr\u00e9paration",
    en = "Staging"
  ),
  monitoring_reconfort_phase_collect = list(
    fr = "Collecte des r\u00e9sultats",
    en = "Collecting results"
  ),

  # ----- ntfy push messages (E6 \u2014 out-of-band FORDEAD progress) ------
  # Sent worker-side by .ntfy_send() so a FORDEAD run that outlives
  # its Shiny session still notifies the user. These strings are
  # consumed via sprintf() (NOT glue) \u2014 hence %s / %d placeholders,
  # which glue::glue() leaves untouched. Opt-in: no-op unless
  # NEMETON_NTFY_TOPIC is set. Cf. service_monitoring.R.
  monitoring_ntfy_fordead_start = list(
    fr = "Diagnostic FORDEAD d\u00e9marr\u00e9 (zone %s).",
    en = "FORDEAD diagnosis started (zone %s)."
  ),
  monitoring_ntfy_fordead_phase = list(
    fr = "\u00c9tape en cours : %s",
    en = "Current step: %s"
  ),
  monitoring_ntfy_fordead_complete = list(
    fr = "Diagnostic FORDEAD termin\u00e9 : %d alerte(s) en %s.",
    en = "FORDEAD diagnosis complete: %d alert(s) in %s."
  ),
  monitoring_ntfy_fordead_error = list(
    fr = "\u00c9chec du diagnostic FORDEAD : %s",
    en = "FORDEAD diagnosis failed: %s"
  ),

  # ntfy push messages for RECONFORT (spec 021) \u2014 sym\u00e9trique avec
  # FORDEAD ci-dessus. M\u00eame opt-in via NEMETON_NTFY_TOPIC ; sprintf
  # placeholders (i18n$t() rendu brut puis sprintf). \u00c9mis worker-side
  # par run_reconfort_async() : start avant l'appel n\u00e9meton, phase \u00e0
  # chaque nouvelle \u00e9tape (de-dup via .build_reconfort_progress_callback),
  # complete/error en sortie.
  monitoring_ntfy_reconfort_start = list(
    fr = "Diagnostic RECONFORT d\u00e9marr\u00e9 (zone %s).",
    en = "RECONFORT diagnosis started (zone %s)."
  ),
  monitoring_ntfy_reconfort_phase = list(
    fr = "\u00c9tape en cours : %s",
    en = "Current step: %s"
  ),
  monitoring_ntfy_reconfort_complete = list(
    fr = "Diagnostic RECONFORT termin\u00e9 : %d alerte(s) en %s.",
    en = "RECONFORT diagnosis complete: %d alert(s) in %s."
  ),
  monitoring_ntfy_reconfort_error = list(
    fr = "\u00c9chec du diagnostic RECONFORT : %s",
    en = "RECONFORT diagnosis failed: %s"
  ),

  # v0.42.1 \u2014 ntfy push messages for FAST ingestion (sym\u00e9trique avec
  # FORDEAD ci-dessus). M\u00eame opt-in via NEMETON_NTFY_TOPIC ; sprintf
  # placeholders. Sent worker-side par run_ingestion_async() : start
  # avant l'appel n\u00e9meton, scenes (one-shot) \u00e0 la premi\u00e8re event
  # s2:scene, complete/error en sortie.
  # v0.71.1 \u2014 Wording align\u00e9 sur le toast UI et le push complete
  # (\u00ab Diagnostic FAST termin\u00e9 \u00bb). Coh\u00e9rence end-to-end : d\u00e9marrage
  # = \u00ab Diagnostic FAST d\u00e9marr\u00e9 \u00bb, fin = \u00ab Diagnostic FAST termin\u00e9 \u00bb.
  monitoring_ntfy_ingest_start = list(
    fr = "Diagnostic FAST d\u00e9marr\u00e9 (zone %s).",
    en = "FAST diagnostic started (zone %s)."
  ),
  monitoring_ntfy_ingest_scenes = list(
    fr = "T\u00e9l\u00e9chargement Sentinel-2 : %d sc\u00e8nes \u00e0 traiter.",
    en = "Sentinel-2 download: %d scenes to process."
  ),
  # v0.70.4 \u2014 Wording align\u00e9 sur le toast UI
  # (`monitoring_ingest_success` = \u00ab Diagnostic FAST termin\u00e9 \u00bb).
  # Retrait du `%d observations` : toujours 0 depuis `nemeton@v0.58.0`
  # (drop obs_pixel insertion) \u2014 cf. commentaire `mod_monitoring.R:2049`
  # qui l'avait d\u00e9j\u00e0 retir\u00e9 c\u00f4t\u00e9 toast UI. ntfy l'affichait toujours
  # \u00e0 0, source de confusion. Les 2 `%d %s` du nouveau format sont
  # `(n_scenes, duration)` \u2014 l'appelant `service_monitoring.R:303`
  # doit retirer l'argument `n_obs_inserted` du `sprintf`.
  monitoring_ntfy_ingest_complete = list(
    fr = "Diagnostic FAST termin\u00e9 : %d sc\u00e8ne(s) en cache (%s).",
    en = "FAST diagnostic done: %d scene(s) cached (%s)."
  ),
  monitoring_ntfy_ingest_error = list(
    fr = "\u00c9chec de l'ingestion FAST : %s",
    en = "FAST ingestion failed: %s"
  ),

  # v0.43.0 \u2014 Plan de validation terrain (spec 014). Sous-onglet
  # \u00ab Plan de validation \u00bb de Suivi sanitaire, encapsule
  # nemeton::create_validation_sampling_plan(). Voir
  # mod_validation_sampling.R + service_validation_sampling.R.
  validation_sampling_title = list(
    fr = "Plan de validation",
    en = "Validation plan"
  ),
  # v0.43.3 - split du sous-onglet validation en 2 instances mode-driven
  # (symetriques avec Alertes FAST/FORDEAD et Carte FAST/FORDEAD).
  # Source figee par onglet, plus de radio a choisir.
  validation_sampling_title_fast = list(
    fr = "Plan de validation FAST",
    en = "FAST validation plan"
  ),
  validation_sampling_title_fordead = list(
    fr = "Plan de validation FORDEAD",
    en = "FORDEAD validation plan"
  ),
  validation_source_label = list(
    fr = "Source d'alerte",
    en = "Alert source"
  ),
  validation_n_validation_label = list(
    fr = "Placettes de validation",
    en = "Validation plots"
  ),
  validation_n_control_label = list(
    fr = "Placettes t\u00e9moins",
    en = "Control plots"
  ),
  validation_classes_label = list(
    fr = "Classes d'alerte retenues",
    en = "Retained alert classes"
  ),
  # Spec control_classes (v0.51.0) - selection des classes servant a
  # tirer les placettes temoins + aide au choix (distribution du raster).
  validation_control_classes_label = list(
    fr = "Classes consid\u00e9r\u00e9es comme t\u00e9moins",
    en = "Classes used as controls"
  ),
  validation_class_distribution_fmt = list(
    fr = "Distribution du raster : %s",
    en = "Raster distribution: %s"
  ),
  validation_no_healthy_pixel_hint = list(
    fr = "Aucun pixel sain (classe 0). Cochez une classe plus haute pour tirer des t\u00e9moins (ex. 3).",
    en = "No healthy pixel (class 0). Tick a higher class to draw controls (e.g. 3)."
  ),
  validation_control_auto_relaxed = list(
    fr = "Aucun pixel sain \u2014 t\u00e9moins tir\u00e9s en classe %s (la plus saine disponible).",
    en = "No healthy pixel \u2014 controls drawn from class %s (the healthiest available)."
  ),
  validation_no_control_warning = list(
    fr = "Aucune placette t\u00e9moin g\u00e9n\u00e9r\u00e9e : aucune cellule dans les classes t\u00e9moins choisies.",
    en = "No control plot generated: no cell in the chosen control classes."
  ),
  # Libelles de classes du Plan de validation FORDEAD, lus par
  # .fordead_class_labels(). FAST (trend) n'a pas de cases `classes`.
  # FORDEAD : libelles biologiques fixes (mapping coeur du masque
  # categoriel produit par run_fordead_dieback()).
  validation_class_fordead_1 = list(
    fr = "1 \u2014 faible (moins fiable)",
    en = "1 \u2014 low (less reliable)"
  ),
  validation_class_fordead_2 = list(
    fr = "2 \u2014 moyenne (moins fiable)",
    en = "2 \u2014 medium (less reliable)"
  ),
  validation_class_fordead_3 = list(
    fr = "3 \u2014 forte",
    en = "3 \u2014 high"
  ),
  validation_class_fordead_4 = list(
    fr = "4 \u2014 sol nu",
    en = "4 \u2014 bare soil"
  ),
  # ----- ICD validation (mission 116) -----
  validation_sampling_title_icd = list(
    fr = "Plan de validation ICD",
    en = "ICD validation plan"
  ),
  validation_icd_annee_fmt = list(
    fr = "Ann\u00e9e de l'ICD (onglet ICD) : %d",
    en = "ICD year (ICD tab): %d"
  ),
  validation_no_icd_title = list(
    fr = "Pas d'ICD pour cette zone et cette ann\u00e9e",
    en = "No ICD for this zone and year"
  ),
  validation_no_icd_body = list(
    fr = "Lancez d'abord le calcul de l'ICD (mode ICD), puis choisissez l'ann\u00e9e dans l'onglet ICD.",
    en = "Run the ICD computation first (ICD mode), then pick the year in the ICD tab."
  ),
  # ----- RECONFORT validation (spec 021 G4) -----
  validation_sampling_title_reconfort = list(
    fr = "Plan de validation RECONFORT",
    en = "RECONFORT validation plan"
  ),
  reconfort_class_label_1 = list(fr = "1 \u2014 sain", en = "1 \u2014 healthy"),
  reconfort_class_label_2 = list(
    fr = "2 \u2014 d\u00e9p\u00e9rissant",
    en = "2 \u2014 declining"
  ),
  reconfort_class_label_3 = list(
    fr = "3 \u2014 tr\u00e8s d\u00e9p\u00e9rissant",
    en = "3 \u2014 severely declining"
  ),
  validation_buffer_label = list(
    fr = "Tampon (m) autour des alertes",
    en = "Buffer (m) around alerts"
  ),
  validation_seed_label = list(
    fr = "Graine al\u00e9atoire",
    en = "Random seed"
  ),
  # --- Pond\u00e9ration continue du tirage (spec 014, FORDEAD/RECONFORT) -------
  validation_weighting_label = list(
    fr = "Pond\u00e9ration du tirage",
    en = "Draw weighting"
  ),
  validation_weighting_continuous = list(
    fr = "Par s\u00e9v\u00e9rit\u00e9 (continu)",
    en = "By severity (continuous)"
  ),
  validation_weighting_uniform = list(
    fr = "Par classe (uniforme)",
    en = "By class (uniform)"
  ),
  validation_alert_weight_col = list(
    fr = "S\u00e9v\u00e9rit\u00e9",
    en = "Severity"
  ),
  validation_weight_mismatch_title = list(
    fr = "Couche de s\u00e9v\u00e9rit\u00e9 inexploitable",
    en = "Severity layer unusable"
  ),
  validation_weight_mismatch_msg = list(
    fr = "Couche de s\u00e9v\u00e9rit\u00e9 non g\u00e9or\u00e9f\u00e9renc\u00e9e : tirage impossible.",
    en = "Severity layer not georeferenced: cannot draw."
  ),
  validation_generate_btn = list(
    fr = "G\u00e9n\u00e9rer plan de validation",
    en = "Generate validation plan"
  ),
  validation_persist_btn = list(
    fr = "Persister dans samples.gpkg",
    en = "Persist to samples.gpkg"
  ),
  validation_export_qgis_btn = list(
    fr = "Exporter pour QGIS",
    en = "Export for QGIS"
  ),
  validation_idle_hint = list(
    fr = "Configurer les param\u00e8tres puis cliquer \u00ab G\u00e9n\u00e9rer plan de validation \u00bb.",
    en = "Configure parameters then click \"Generate validation plan\"."
  ),
  validation_generating = list(
    fr = "G\u00e9n\u00e9ration du plan en cours\u2026",
    en = "Generating the plan\u2026"
  ),
  validation_empty_mask_title = list(
    fr = "Zone saine",
    en = "Healthy zone"
  ),
  # --- Plan de validation FAST branche sur le trend (spec 025) ----------
  validation_source_fast_trend = list(
    fr = "Tendance FAST (NDRE)",
    en = "FAST trend (NDRE)"
  ),
  validation_trend_index_label = list(
    fr = "Indice",
    en = "Index"
  ),
  validation_trend_window_label = list(
    fr = "Fen\u00eatre d'analyse",
    en = "Analysis window"
  ),
  validation_trend_n_plots_label = list(
    fr = "Placettes sanitaires",
    en = "Sanitary plots"
  ),
  validation_trend_n_control_label = list(
    fr = "Placettes t\u00e9moins",
    en = "Control plots"
  ),
  validation_trend_advanced_label = list(
    fr = "Param\u00e8tres avanc\u00e9s",
    en = "Advanced parameters"
  ),
  validation_trend_params_note = list(
    fr = "Mois de saison, ann\u00e9es min. et seuil \u03b1 sont repris de l'onglet \u00ab Alertes FAST \u00bb (mode Tendance).",
    en = "Season months, min. years and \u03b1 threshold are taken from the \"FAST alerts\" tab (Trend mode)."
  ),
  validation_trend_min_obs_label = list(
    fr = "Observations min. / an",
    en = "Min. observations / year"
  ),
  validation_trend_generate_btn = list(
    fr = "G\u00e9n\u00e9rer le plan sanitaire",
    en = "Generate sanitary plan"
  ),
  validation_trend_legend_title = list(
    fr = "S\u00e9v\u00e9rit\u00e9 du d\u00e9clin (|pente| %s/an)",
    en = "Decline severity (|slope| %s/yr)"
  ),
  validation_empty_trend_title = list(
    fr = "Aucun d\u00e9clin significatif",
    en = "No significant decline"
  ),
  validation_empty_trend_body = list(
    fr = "Aucun d\u00e9clin pluriannuel significatif sur la fen\u00eatre d'analyse \u2014 rien \u00e0 valider.",
    en = "No significant pluriannual decline on the analysis window \u2014 nothing to validate."
  ),
  validation_empty_mask_body = list(
    fr = "Aucune cellule d'alerte dans les classes retenues sur la fen\u00eatre courante \u2014 rien \u00e0 valider.",
    en = "No alert cell in the retained classes on the current window \u2014 nothing to validate."
  ),
  validation_no_mask_title = list(
    fr = "Mask d'alerte indisponible",
    en = "Alert mask unavailable"
  ),
  validation_no_mask_body = list(
    fr = "Aucun mask FORDEAD/FAST n'a \u00e9t\u00e9 produit pour cette zone. Lance d'abord le diagnostic.",
    en = "No FORDEAD/FAST mask has been produced for this zone. Run the diagnostic first."
  ),
  validation_persisted_toast = list(
    fr = "%d placettes enregistr\u00e9es dans samples.gpkg.",
    en = "%d plots saved to samples.gpkg."
  ),
  validation_qgis_exported_toast = list(
    fr = "Projet QGIS export\u00e9 : %s",
    en = "QGIS project exported: %s"
  ),
  validation_legend_validation = list(
    fr = "Validation",
    en = "Validation"
  ),
  validation_legend_temoin = list(
    fr = "T\u00e9moin",
    en = "Control"
  ),

  # Per-phase labels \u2014 current 1.x sequence (nemeton@v0.22.5)
  # Phase 0 ingest (nemeton@v0.24.0): downloads missing S2 bands
  # (B02/B05/B8A/B11) reusing FAST's cached B04/B12.
  monitoring_fordead_phase_ingest = list(
    fr = "T\u00e9l\u00e9chargement des bandes manquantes\u2026",
    en = "Downloading missing bands\u2026"
  ),
  monitoring_fordead_phase_vegetation_index = list(
    fr = "Indice de v\u00e9g\u00e9tation",
    en = "Vegetation index"
  ),
  monitoring_fordead_phase_train_model = list(
    fr = "Entra\u00eenement du mod\u00e8le",
    en = "Model training"
  ),
  monitoring_fordead_phase_forest_mask = list(
    fr = "Masque forestier",
    en = "Forest mask"
  ),
  monitoring_fordead_phase_dieback_detection = list(
    fr = "D\u00e9tection de d\u00e9p\u00e9rissement",
    en = "Dieback detection"
  ),
  monitoring_fordead_phase_export_results = list(
    fr = "Export des r\u00e9sultats",
    en = "Results export"
  ),
  monitoring_fordead_phase_postprocess = list(
    fr = "Post-traitement",
    en = "Post-processing"
  ),
  monitoring_fordead_phase_persist = list(
    fr = "Enregistrement DB",
    en = "Database persistence"
  ),

  # Anticipated for nemeton@v0.23.0 (4-5 phase STAC pipeline). Pre-shipped
  # so a future c\u0153ur bump consumes these labels without an app release.
  monitoring_fordead_phase_stac_assembly = list(
    fr = "Assemblage STAC",
    en = "STAC assembly"
  ),
  monitoring_fordead_phase_fit = list(
    fr = "Entra\u00eenement (fit)",
    en = "Training (fit)"
  ),
  monitoring_fordead_phase_predict = list(
    fr = "D\u00e9tection (predict)",
    en = "Detection (predict)"
  ),

  # ----- G3 banners (geographic + species validity) -----
  monitoring_warning_geo_title = list(
    fr = "Zone hors domaine de validation FORDEAD",
    en = "Area outside FORDEAD validation domain"
  ),
  monitoring_warning_geo_body = list(
    fr = "La zone d'\u00e9tude n'intersecte les d\u00e9partements valid\u00e9s (88, 39, 01, 73, 74) qu'\u00e0 %.0f %%. Calibration ONF/DSF 2024 non garantie.",
    en = "The study area only overlaps validated departments (88, 39, 01, 73, 74) by %.0f%%. ONF/DSF 2024 calibration not guaranteed."
  ),
  monitoring_warning_species_title = list(
    fr = "Composition d'essences hors domaine valid\u00e9",
    en = "Species composition outside validated domain"
  ),
  monitoring_warning_species_body = list(
    fr = "Seulement %.0f %% d'\u00e9pic\u00e9a + sapin pectin\u00e9 selon BD For\u00eat v2. FORDEAD n'est calibr\u00e9 que sur ces deux essences.",
    en = "Only %.0f%% of Norway spruce + silver fir according to BD For\u00eat v2. FORDEAD is only calibrated on these two species."
  ),
  monitoring_warning_low_classes = list(
    fr = "Inclure les classes faible/moyenne entra\u00eene jusqu'\u00e0 50 % de faux positifs (rapport ONF/DSF 2024).",
    en = "Including low/medium classes yields up to 50% false positives (ONF/DSF 2024 report)."
  ),
  monitoring_confirm_invalid_title = list(
    fr = "Lancer FORDEAD hors zone de validit\u00e9 ?",
    en = "Run FORDEAD outside validity domain?"
  ),
  monitoring_confirm_invalid_body = list(
    fr = "La zone et/ou les essences ne respectent pas les seuils ONF/DSF. Les r\u00e9sultats sont \u00e0 interpr\u00e9ter avec circonspection. Continuer ?",
    en = "The area and/or species do not meet ONF/DSF thresholds. Results should be interpreted with caution. Continue?"
  ),
  monitoring_confirm_yes = list(fr = "Lancer quand m\u00eame", en = "Run anyway"),
  monitoring_confirm_no  = list(fr = "Annuler",            en = "Cancel"),

  # ----- Alert classes (leaflet legend + popups) -----
  monitoring_class_1 = list(fr = "1 - faible",   en = "1 - low"),
  monitoring_class_2 = list(fr = "2 - moyenne",  en = "2 - medium"),
  monitoring_class_3 = list(fr = "3 - forte",    en = "3 - strong"),
  monitoring_class_4 = list(fr = "4 - sol nu",   en = "4 - bare soil"),
  monitoring_include_low = list(
    fr = "Inclure les classes faible et moyenne",
    en = "Include low and medium classes"
  ),
  monitoring_alert_popup_class       = list(fr = "Classe",        en = "Class"),
  monitoring_alert_popup_stress      = list(fr = "Indice de stress",  en = "Stress index"),
  monitoring_alert_popup_date        = list(fr = "Date",          en = "Date"),
  monitoring_alert_popup_status      = list(fr = "Statut",        en = "Status"),
  monitoring_alert_popup_disturbance = list(fr = "Type",          en = "Type"),
  monitoring_alert_validate          = list(fr = "Valider",       en = "Confirm"),
  monitoring_alert_false_positive    = list(fr = "Faux positif",  en = "False positive"),

  # ----- QGIS health validation workflow -----
  # v0.88.2 \u2014 cl\u00e9s du g\u00e9n\u00e9rateur QGIS legacy (monitoring_qgis_*) retir\u00e9es
  # avec le panneau Alertes FORDEAD correspondant (doublon de \u00ab Plan de
  # validation FORDEAD \u00bb).

  # ----- Health validation tab (mod_field_ingest) -----
  health_validation_tab_title = list(
    fr = "Validation sanitaire",
    en = "Health validation"
  ),
  health_validation_subtitle = list(
    fr = "Importer un GPKG de placettes saisies sur le terrain pour mettre \u00e0 jour le statut des alertes FORDEAD.",
    en = "Import a GPKG of field-collected plots to update FORDEAD alert statuses."
  ),
  health_validation_zone_label = list(
    fr = "Zone de suivi cible",
    en = "Target monitoring zone"
  ),
  health_validation_snap_label = list(
    fr = "Distance de rattachement (m)",
    en = "Snap distance (m)"
  ),
  health_validation_run_btn = list(
    fr = "Ing\u00e9rer la validation",
    en = "Ingest validation"
  ),
  # Motifs du rapport d'import des validations (`details$reason`,
  # nemeton::ingest_health_validation(), >= 0.209.0 pour `unknown_stade`).
  hv_motif_ok = list(fr = "Valid\u00e9e", en = "Validated"),
  hv_motif_missing_stade = list(
    fr = "Stade non renseign\u00e9", en = "Stage not filled in"),
  hv_motif_unknown_stade = list(
    fr = "Stade non reconnu (valeur hors liste)",
    en = "Unrecognised stage (value not in the list)"),
  hv_motif_no_alert_within_snap = list(
    fr = "Aucune alerte \u00e0 proximit\u00e9 (distance d'appariement)",
    en = "No alert nearby (matching distance)"),
  health_validation_report_title = list(
    fr = "Rapport d'ingestion",
    en = "Ingestion report"
  ),
  health_validation_report_summary = list(
    fr = "%d alertes mises \u00e0 jour : %d confirm\u00e9es, %d faux positifs, %d sans correspondance.",
    en = "%d alerts updated: %d confirmed, %d false positives, %d unmatched."
  ),
  health_validation_no_file = list(
    fr = "S\u00e9lectionnez d'abord un GeoPackage.",
    en = "Select a GeoPackage first."
  ),
  health_validation_error = list(
    fr = "Erreur lors de l'ingestion : %s",
    en = "Ingestion error: %s"
  ),

  # ============================================================
  # RAG / Knowledge corpus admin (spec 009.2 \u2014 onglet du modal Param\u00e8tres)
  # ============================================================
  rag_tab_title = list(
    fr = "RAG / Corpus de connaissances",
    en = "RAG / Knowledge corpus"
  ),
  rag_manifest_section = list(
    fr = "Manifeste du corpus",
    en = "Corpus manifest"
  ),
  rag_validation_section = list(
    fr = "Validation du manifeste",
    en = "Manifest validation"
  ),
  rag_report_section = list(
    fr = "Bilan de l'import",
    en = "Import report"
  ),
  rag_inventory_section = list(
    fr = "Inventaire en base",
    en = "Database inventory"
  ),
  rag_btn_save = list(fr = "Enregistrer", en = "Save"),
  rag_btn_preview = list(fr = "Pr\u00e9visualiser le plan", en = "Preview plan"),
  rag_btn_import = list(fr = "Importer", en = "Import"),
  rag_btn_add_row = list(fr = "Ajouter une ligne", en = "Add row"),
  rag_btn_delete_row = list(fr = "Supprimer la ligne", en = "Delete row"),
  rag_btn_delete = list(fr = "Supprimer le document", en = "Delete document"),
  rag_btn_refresh = list(fr = "Rafra\u00eechir", en = "Refresh"),
  rag_btn_import_csv = list(fr = "Importer un CSV", en = "Import CSV"),
  rag_btn_export_csv = list(fr = "Exporter (CSV)", en = "Export (CSV)"),
  rag_reset_corpus = list(
    fr = "R\u00e9initialiser depuis le corpus du package",
    en = "Reset from package corpus"
  ),
  rag_reset_corpus_title = list(
    fr = "R\u00e9initialiser le corpus ?",
    en = "Reset the corpus?"
  ),
  rag_reset_corpus_warn = list(
    fr = "\u00c9crase votre copie \u00e9ditable par le corpus livr\u00e9 avec le package. Vos modifications non export\u00e9es seront perdues.",
    en = "Overwrites your editable copy with the corpus shipped in the package. Your unexported changes will be lost."
  ),
  rag_reset_corpus_done = list(
    fr = "Corpus r\u00e9initialis\u00e9 depuis le package.",
    en = "Corpus reset from the package."
  ),
  rag_import_csv_placeholder = list(fr = "Aucun fichier", en = "No file"),
  rag_import_csv_ok = list(
    fr = "Manifeste import\u00e9 (%d documents). V\u00e9rifiez puis Enregistrer.",
    en = "Manifest imported (%d documents). Review then Save."
  ),
  rag_import_csv_error = list(
    fr = "Import impossible : %s",
    en = "Import failed: %s"
  ),
  rag_opt_include_tbc = list(
    fr = "Inclure les documents \u00e0 confirmer (avertissement licence D5)",
    en = "Include to-confirm documents (D5 licence warning)"
  ),
  rag_opt_fresh = list(
    fr = "Reconstruire le corpus (fresh)",
    en = "Rebuild corpus (fresh)"
  ),
  rag_fresh_confirm_title = list(
    fr = "Reconstruction compl\u00e8te",
    en = "Full rebuild"
  ),
  rag_fresh_confirm = list(
    fr = "La reconstruction supprime les signatures existantes avant de r\u00e9-ing\u00e9rer le corpus. Confirmer ?",
    en = "Rebuilding deletes existing signatures before re-ingesting the corpus. Confirm?"
  ),
  rag_fresh_confirm_yes = list(fr = "Reconstruire", en = "Rebuild"),
  rag_fresh_confirm_cancel = list(fr = "Annuler", en = "Cancel"),
  rag_progress = list(fr = "Import en cours", en = "Import running"),
  rag_progress_idle = list(
    fr = "Aucun import en cours.",
    en = "No import running."
  ),
  rag_no_api_key = list(
    fr = "Cl\u00e9 Mistral pour les signatures absente (NEMETON_MISTRAL_API_KEY). L'import est d\u00e9sactiv\u00e9.",
    en = "Mistral key for text signatures missing (NEMETON_MISTRAL_API_KEY). Import is disabled."
  ),
  rag_api_key_console = list(
    fr = "Obtenir une cl\u00e9 sur la console Mistral",
    en = "Get a key from the Mistral console"
  ),
  rag_no_db = list(
    fr = "Aucune base de connaissances configur\u00e9e (NEMETON_KNOWLEDGE_DB_URL ou NEMETON_DB_URL).",
    en = "No knowledge database configured (NEMETON_KNOWLEDGE_DB_URL or NEMETON_DB_URL)."
  ),
  rag_no_manifest = list(
    fr = "Manifeste inscriptible indisponible.",
    en = "Writable manifest unavailable."
  ),
  rag_saved_ok = list(fr = "Manifeste enregistr\u00e9.", en = "Manifest saved."),
  rag_save_blocked = list(
    fr = "Enregistrement refus\u00e9 :",
    en = "Save refused:"
  ),
  rag_preview_done = list(
    fr = "Plan pr\u00e9visualis\u00e9 (dry-run).",
    en = "Plan previewed (dry-run)."
  ),
  rag_import_done = list(fr = "Import termin\u00e9.", en = "Import done."),
  rag_import_error = list(fr = "Erreur :", en = "Error:"),
  rag_delete_done = list(fr = "Document supprim\u00e9.", en = "Document deleted."),
  rag_delete_select_first = list(
    fr = "S\u00e9lectionnez d'abord une ligne.",
    en = "Select a row first."
  ),
  rag_enum_invalid = list(
    fr = "%s : valeur invalide. Valeurs admises : %s",
    en = "%s: invalid value. Allowed values: %s"
  ),
  rag_unauthorized = list(
    fr = "Acc\u00e8s r\u00e9serv\u00e9 aux administrateurs.",
    en = "Administrator access only."
  ),
  rag_inventory_empty = list(
    fr = "Aucun document en base.",
    en = "No document in database."
  ),
  # Column / field labels (manifest + report + issues)
  rag_col_doc_id = list(fr = "Identifiant", en = "ID"),
  rag_col_title = list(fr = "Titre", en = "Title"),
  rag_col_author = list(fr = "Auteur", en = "Author"),
  rag_col_publisher = list(fr = "\u00c9diteur", en = "Publisher"),
  rag_col_pub_date = list(fr = "Date", en = "Date"),
  rag_col_lang = list(fr = "Langue", en = "Language"),
  rag_col_doc_type = list(fr = "Type", en = "Type"),
  rag_col_source_url = list(fr = "URL source", en = "Source URL"),
  rag_col_license = list(fr = "Licence", en = "Licence"),
  rag_col_license_commercial_ok = list(
    fr = "Usage commercial",
    en = "Commercial use"
  ),
  rag_col_family_codes = list(fr = "Familles", en = "Families"),
  rag_col_profile_codes = list(fr = "Profils", en = "Profiles"),
  rag_col_ingest_strategy = list(fr = "Strat\u00e9gie", en = "Strategy"),
  rag_col_local_path = list(fr = "Chemin local", en = "Local path"),
  rag_col_status = list(fr = "Statut", en = "Status"),
  rag_col_notes = list(fr = "Notes", en = "Notes"),
  rag_col_row = list(fr = "Ligne", en = "Row"),
  rag_col_severity = list(fr = "S\u00e9v\u00e9rit\u00e9", en = "Severity"),
  rag_col_field = list(fr = "Champ", en = "Field"),
  rag_col_message = list(fr = "Message", en = "Message"),
  rag_col_action = list(fr = "Action", en = "Action"),
  rag_col_reason = list(fr = "Raison", en = "Reason"),
  rag_col_mode = list(fr = "Mode", en = "Mode"),
  rag_col_n_chunks = list(fr = "Fragments", en = "Chunks"),
  rag_col_document_id = list(fr = "ID document", en = "Document ID"),
  rag_col_duration_sec = list(fr = "Dur\u00e9e (s)", en = "Duration (s)"),

  # ============================================================
  # reG\u00e9n\u00e9ration \u2014 vuln\u00e9rabilit\u00e9 climatique (spec 027, L4)
  # ============================================================
  # --- Verrou de projet (serveur multi-utilisateurs) ---
  lock_readonly_notice = list(
    fr = "Projet ouvert en \u00e9dition par %s \u2014 vous \u00eates en lecture seule.",
    en = "Project open for editing by %s \u2014 you are read-only."
  ),
  lock_readonly_banner = list(
    fr = "Projet ouvert en \u00e9dition par %s \u2014 lecture seule.",
    en = "Project open for editing by %s \u2014 read-only."
  ),
  lock_anonymous_banner = list(
    fr = "Connectez-vous pour \u00e9diter ce projet \u2014 lecture seule.",
    en = "Sign in to edit this project \u2014 read-only."
  ),
  lock_role_banner = list(
    fr = "Votre r\u00f4le est en lecture seule pour ce projet.",
    en = "Your role is read-only for this project."
  ),
  lock_stolen_notice = list(
    fr = "Le verrou pr\u00e9c\u00e9dent avait expir\u00e9 ; vous \u00e9ditez ce projet.",
    en = "The previous lock had expired; you are now editing this project."
  ),
  lock_lost_notice = list(
    fr = "Verrou perdu \u2014 passage en lecture seule.",
    en = "Lock lost \u2014 switching to read-only."
  ),
  lock_readonly_action = list(
    fr = "Action indisponible : projet en lecture seule.",
    en = "Action unavailable: project is read-only."
  ),
  regen_tab_title = list(fr = "reG\u00e9n\u00e9ration", en = "reGeneration"),
  regen_intro = list(
    fr = "Lecture de vuln\u00e9rabilit\u00e9 climatique (exposition microclimatique \u00d7 stress hydrique du sol) pour prioriser les interventions de r\u00e9g\u00e9n\u00e9ration.",
    en = "Climate-vulnerability read (microclimatic exposure \u00d7 soil water stress) to prioritise regeneration interventions."
  ),
  regen_config_section = list(fr = "Configuration", en = "Configuration"),
  regen_years_section = list(fr = "Ann\u00e9es de r\u00e9f\u00e9rence", en = "Reference years"),
  regen_year_moyenne = list(fr = "Ann\u00e9e moyenne", en = "Average year"),
  regen_year_canicule = list(fr = "Ann\u00e9e caniculaire", en = "Heatwave year"),
  regen_year_auto = list(fr = "Auto (E-OBS)", en = "Auto (E-OBS)"),
  regen_eobs_index = list(fr = "Indice E-OBS", en = "E-OBS index"),
  regen_stand_section = list(fr = "Peuplement", en = "Stand"),
  regen_forest_type = list(fr = "Type de peuplement", en = "Stand type"),
  regen_forest_type_tip = list(
    fr = "Ph\u00e9nologie du peuplement dans le bilan hydrique du sol (BILJOU). Un feuillu caduc (interception/transpiration saisonni\u00e8res) et un r\u00e9sineux sempervirent (toute l'ann\u00e9e) donnent des jours de stress hydrique diff\u00e9rents, donc une sensibilit\u00e9 et une priorit\u00e9 diff\u00e9rentes. Agit en amont : n\u00e9cessite de relancer l'analyse (contrairement \u00e0 l'essence cible, live).",
    en = "Stand phenology in the soil water balance (BILJOU). A deciduous broadleaf (seasonal interception/transpiration) and an evergreen conifer (year-round) yield different water-stress days, hence different sensitivity and priority. Applied upstream: requires re-running the analysis (unlike the target species, which is live)."),
  regen_forest_feuillu = list(fr = "Feuillu", en = "Broadleaf"),
  regen_forest_resineux = list(fr = "R\u00e9sineux", en = "Conifer"),
  regen_budburst = list(fr = "D\u00e9bourrement (jour julien)", en = "Budburst (day of year)"),
  regen_leaf_fall = list(fr = "Chute des feuilles (jour julien)", en = "Leaf fall (day of year)"),
  regen_lai_max = list(fr = "LAI max", en = "Max LAI"),
  regen_ewm = list(fr = "Eau extractible (mm)", en = "Extractable water (mm)"),
  regen_ewm_hint = list(
    fr = "Laisser vide pour d\u00e9river la r\u00e9serve utile par UGF depuis SoilGrids (250 m). Saisir une valeur force un sol uniforme sur tout le massif.",
    en = "Leave empty to derive per-unit extractable water from SoilGrids (250 m). Entering a value forces a uniform soil across the whole area."
  ),
  regen_rooting_depth = list(fr = "Profondeur d'enracinement (cm)", en = "Rooting depth (cm)"),
  regen_rooting_depth_hint = list(
    fr = "Profondeur sur laquelle SoilGrids int\u00e8gre la r\u00e9serve utile. Sans effet si l'eau extractible est saisie \u00e0 la main.",
    en = "Depth over which SoilGrids integrates extractable water. No effect when extractable water is entered manually."
  ),
  regen_canopy_pai_lidar = list(
    fr = "LAI max du bilan hydrique d\u00e9riv\u00e9 du PAI LiDAR",
    en = "Water-balance max LAI derived from the LiDAR PAI"
  ),
  regen_roots = list(fr = "Fractions racinaires", en = "Root fractions"),
  regen_forcing = list(fr = "For\u00e7age m\u00e9t\u00e9o", en = "Weather forcing"),
  regen_forcing_safran = list(fr = "SAFRAN (d\u00e9faut)", en = "SAFRAN (default)"),
  regen_forcing_era5 = list(fr = "ERA5", en = "ERA5"),
  # Infobulle \u00ab i \u00bb du radio For\u00e7age (brief 035 \u00a77) : contenu v\u00e9rifi\u00e9 contre
  # nemeton::load_biljou_forcing (SAFRAN = OGC API-EDR G\u00e9oSAS, France seule, ETP
  # fournie, sans cl\u00e9 ; ERA5 = mcera5 global, ETP Penman recalcul\u00e9e, cl\u00e9 CDS).
  regen_forcing_tip = list(
    fr = paste0(
      "SAFRAN (d\u00e9faut) : r\u00e9analyse M\u00e9t\u00e9o-France assimilant le r\u00e9seau ",
      "d'observation fran\u00e7ais, journali\u00e8re, ETP officielle fournie, sans cl\u00e9. ",
      "France uniquement \u2014 le plus pr\u00e9cis en m\u00e9tropole, y compris en montagne. ",
      "ERA5 : r\u00e9analyse globale ECMWF, non recal\u00e9e sur les stations ",
      "fran\u00e7aises, ETP reconstruite, cl\u00e9 CDS requise. \u00c0 r\u00e9server aux zones hors ",
      "France ou si SAFRAN est indisponible."),
    en = paste0(
      "SAFRAN (default): M\u00e9t\u00e9o-France reanalysis assimilating the French ",
      "observation network, daily, official PET provided, no key. France only \u2014 ",
      "most accurate in mainland France, including mountains. ",
      "ERA5: global ECMWF reanalysis, not bias-corrected to French ",
      "stations, PET recomputed, CDS key required. Use only outside France or ",
      "when SAFRAN is unavailable.")),
  regen_resolution = list(fr = "R\u00e9solution microclimat", en = "Microclimate resolution"),
  regen_res_2m = list(fr = "2 m (d\u00e9faut)", en = "2 m (default)"),
  regen_res_5m = list(fr = "5 m", en = "5 m"),
  regen_species_target = list(
    fr = "Essence \u00e0 tester",
    en = "Species to test"
  ),
  regen_species_generic = list(
    fr = "Sans essence pr\u00e9cise (d\u00e9faut)",
    en = "No particular species (default)"
  ),
  regen_run = list(fr = "Lancer l'analyse", en = "Run analysis"),
  regen_running = list(fr = "Analyse reG\u00e9n\u00e9ration en cours\u2026", en = "reGeneration analysis running\u2026"),
  regen_restore_loading = list(fr = "Chargement des cartes reG\u00e9n\u00e9ration\u2026", en = "Loading reGeneration maps\u2026"),
  # Moteur \u00ab risque de gel tardif \u00bb (R7) \u2014 meteoland Tmin -> indicateur_r7_gel.
  regen_frost_section = list(fr = "Risque de gel tardif (R7)", en = "Late-frost risk (R7)"),
  regen_frost_run = list(fr = "Risque de gel (meteoland)", en = "Frost risk (meteoland)"),
  regen_frost_tip = list(
    fr = "Interpole la temp\u00e9rature minimale journali\u00e8re (SAFRAN \u2192 MNT, via meteoland) sur la fen\u00eatre de d\u00e9bourrement, puis compte les gel\u00e9es tardives (indicateur R7). Contexte r\u00e9gional NDP 1 \u2014 gradient topographique, PAS l'effet tampon sous couvert (microclimf). Opt-in, co\u00fbteux, r\u00e9sultat cach\u00e9.",
    en = "Interpolates daily minimum temperature (SAFRAN \u2192 DEM, via meteoland) over the budburst window, then counts late frosts (indicator R7). Regional NDP-1 context \u2014 topographic gradient, NOT the below-canopy buffering (microclimf). Opt-in, costly, result cached."),
  regen_frost_running_short = list(fr = "Gel\u2026", en = "Frost\u2026"),
  regen_frost_running = list(fr = "Interpolation gel (meteoland)\u2026", en = "Frost interpolation (meteoland)\u2026"),
  regen_frost_done = list(fr = "Risque de gel calcul\u00e9 (R7).", en = "Frost risk computed (R7)."),
  regen_frost_skipped = list(
    fr = "Risque de gel non calcul\u00e9 : Tmin indisponible (meteoland/SAFRAN). R7 absent du radar.",
    en = "Frost risk not computed: Tmin unavailable (meteoland/SAFRAN). R7 absent from the radar."),
  regen_frost_unavailable = list(
    fr = "meteoland n'est pas install\u00e9 : le risque de gel (R7) est indisponible.",
    en = "meteoland is not installed: frost risk (R7) is unavailable."),
  # Message persistant sous le bouton gel, en fin de calcul (retour UX). Le cas
  # \u00ab aucun gel \u00bb est le plus important : sans lui, un calcul r\u00e9ussi sans g\u00e9l\u00e9e
  # tardive semblait n'avoir rien produit.
  regen_frost_none_detected = list(
    fr = "Calcul termin\u00e9 : aucun jour de gel tardif d\u00e9tect\u00e9 apr\u00e8s d\u00e9bourrement.",
    en = "Done: no late-frost day detected after budburst."),
  regen_frost_detected_stats = list(
    fr = "Gel tardif : m\u00e9diane %s j/an (min %s / max %s) sur %s UGF.",
    en = "Late frost: median %s d/yr (min %s / max %s) across %s units."),
  regen_map_gel = list(fr = "Gel\u00e9es tardives (R7)", en = "Late frosts (R7)"),
  regen_map_gel_info = list(
    fr = "Nombre moyen de gel\u00e9es tardives par an apr\u00e8s d\u00e9bourrement (indicateur R7). Rouge = beaucoup de gel\u00e9es = critique.",
    en = "Mean number of late frosts per year after budburst (indicator R7). Red = many frosts = critical."),
  regen_run_done = list(fr = "Analyse reG\u00e9n\u00e9ration termin\u00e9e", en = "reGeneration analysis complete"),
  regen_run_done_warn = list(fr = "Analyse termin\u00e9e avec %d avertissement(s) \u2014 voir le bandeau.", en = "Analysis complete with %d warning(s) \u2014 see the banner."),
  regen_guard_sensibilite = list(fr = "Sensibilit\u00e9 microclimatique non calcul\u00e9e : fournissez une sortie microclimf via le cache du projet (precomputed), ou activez le moteur (entr\u00e9es LiDAR).", en = "Microclimatic sensitivity not computed: provide a microclimf output via the project cache (precomputed), or enable the engine (LiDAR inputs)."),
  regen_guard_hydrique = list(fr = "Bilan hydrique non calcul\u00e9 : fournissez une sortie BILJOU via le cache du projet (precomputed), ou activez le moteur (entr\u00e9es m\u00e9t\u00e9o/sol).", en = "Water balance not computed: provide a BILJOU output via the project cache (precomputed), or enable the engine (weather/soil inputs)."),
  regen_engine_section = list(fr = "Moteur microclimf r\u00e9el", en = "Real microclimf engine"),
  regen_engine_run = list(fr = "Lancer le moteur r\u00e9el", en = "Run the real engine"),
  regen_engine_tip = list(fr = "Lance le vrai mod\u00e8le microclimf (structure LiDAR HD + for\u00e7age ERA5) pour calculer la sensibilit\u00e9 microclimatique. Co\u00fbteux : quelques minutes par ann\u00e9e et par point au premier calcul (jusqu'\u00e0 4 requ\u00eates au CDS) ; les t\u00e9l\u00e9chargements d\u00e9j\u00e0 faits sont r\u00e9utilis\u00e9s (cache partag\u00e9), mais le calcul sur la grille est refait, sans dur\u00e9e annonc\u00e9e. S'ex\u00e9cute en arri\u00e8re-plan sans bloquer l'application.", en = "Runs the real microclimf model (LiDAR HD structure + ERA5 forcing) to compute microclimatic sensitivity. Expensive: a few minutes per year and per point on the first run (up to 4 requests to the CDS); downloads already made are reused (shared cache), but the grid computation is run again, with no announced duration. Runs in the background without blocking the app."),
  regen_engine_running = list(fr = "Moteur microclimf en cours (LiDAR HD + ERA5) \u2014 cela peut prendre plusieurs minutes\u2026", en = "microclimf engine running (LiDAR HD + ERA5) \u2014 this can take several minutes\u2026"),
  regen_moteur_precedent_arrete = list(
    fr = "Un calcul reG\u00e9n\u00e9ration pr\u00e9c\u00e9dent tournait encore sur ce projet : il a \u00e9t\u00e9 arr\u00eat\u00e9.",
    en = "A previous reGeneration run was still running on this project: it has been stopped."
  ),
  regen_engine_running_short = list(fr = "Moteur en cours\u2026", en = "Engine running\u2026"),
  regen_auto_running_short = list(fr = "D\u00e9tection E-OBS\u2026", en = "E-OBS detection\u2026"),
  # Verrou d'exclusion mutuelle des calculs (brief 035 verrou-boutons). Libell\u00e9
  # \u00ab occup\u00e9 \u00bb g\u00e9n\u00e9rique : un task button gris\u00e9 par ricochet affiche SON label_busy,
  # donc il doit \u00eatre vrai quel que soit le calcul actif.
  regen_busy_generic = list(fr = "Calcul en cours\u2026", en = "Computing\u2026"),
  regen_busy_already = list(
    fr = "Un calcul est d\u00e9j\u00e0 en cours \u2014 attendez qu'il se termine.",
    en = "A computation is already running \u2014 wait for it to finish."),
  regen_engine_done = list(fr = "Moteur microclimf termin\u00e9 \u2014 sensibilit\u00e9 mise \u00e0 jour et mise en cache.", en = "microclimf engine finished \u2014 sensitivity updated and cached."),
  regen_engine_ready = list(fr = "Pr\u00e9requis r\u00e9unis (grille LiDAR HD + identifiants CDS).", en = "Prerequisites met (LiDAR HD grid + CDS credentials)."),
  regen_engine_prereq_core = list(fr = "Moteur indisponible : nemeton::regen_sensibilite absent (mettez \u00e0 jour le c\u0153ur).", en = "Engine unavailable: nemeton::regen_sensibilite missing (update the core)."),
  regen_engine_prereq_lidar = list(fr = "Grille LiDAR HD absente : calculez d'abord les indices avec la source CHM \u00ab LiDAR HD \u00bb pour ce projet.", en = "LiDAR HD grid missing: first compute the indices with the \u201cLiDAR HD\u201d CHM source for this project."),
  regen_engine_prereq_cds = list(fr = "Identifiants Copernicus CDS non configur\u00e9s (ecmwfr::wf_set_key) \u2014 requis pour le for\u00e7age ERA5.", en = "Copernicus CDS credentials not configured (ecmwfr::wf_set_key) \u2014 required for the ERA5 forcing."),
  regen_engine_no_vegetation_structure = list(fr = "Sensibilit\u00e9 microclimatique : aucune structure de v\u00e9g\u00e9tation disponible (ni nuage LiDAR, ni LAI Sentinel-2).", en = "Microclimatic sensitivity: no vegetation structure available (neither LiDAR point cloud nor Sentinel-2 LAI)."),
  regen_engine_era5_interrupted = list(fr = "Acquisition ERA5 interrompue \u2014 relancez \u00ab Lancer le moteur r\u00e9el \u00bb pour reprendre depuis le cache.", en = "ERA5 acquisition interrupted \u2014 click \u201cRun the real engine\u201d again to resume from cache."),
  # Notifications ntfy du moteur reG\u00e9n\u00e9ration (jalons + granularit\u00e9 fine).
  regen_ntfy_start = list(fr = "Moteur reG\u00e9n\u00e9ration lanc\u00e9 (microclimf + BILJOU)\u2026", en = "Regeneration engine started (microclimf + BILJOU)\u2026"),
  regen_ntfy_micro_start = list(fr = "microclimf : acquisition ERA5 + exposition en cours\u2026", en = "microclimf: ERA5 acquisition + exposure running\u2026"),
  regen_ntfy_micro_done = list(fr = "microclimf : sensibilit\u00e9 microclimatique calcul\u00e9e \u2713", en = "microclimf: microclimatic sensitivity computed \u2713"),
  regen_ntfy_micro_skip = list(fr = "microclimf : non calcul\u00e9 (structure de v\u00e9g\u00e9tation ou CDS manquants)", en = "microclimf: not computed (missing vegetation structure or CDS)"),
  regen_ntfy_biljou_start = list(fr = "BILJOU : bilan hydrique en cours\u2026", en = "BILJOU: water balance running\u2026"),
  regen_ntfy_biljou_done = list(fr = "BILJOU : bilan hydrique calcul\u00e9 \u2713", en = "BILJOU: water balance computed \u2713"),
  regen_ntfy_done = list(fr = "Moteur reG\u00e9n\u00e9ration termin\u00e9 : %s", en = "Regeneration engine finished: %s"),
  regen_ntfy_done_empty = list(fr = "Moteur reG\u00e9n\u00e9ration termin\u00e9 : aucune sortie produite", en = "Regeneration engine finished: no output produced"),
  regen_ntfy_era5 = list(fr = "ERA5 %d (%s) [%d/%d]\u2026", en = "ERA5 %d (%s) [%d/%d]\u2026"),
  regen_ntfy_micro_cat = list(fr = "microclimf : \u00e9t\u00e9 %s\u2026", en = "microclimf: %s summer\u2026"),
  regen_ntfy_biljou_pts = list(fr = "BILJOU : %d points\u2026", en = "BILJOU: %d points\u2026"),
  # --- Phase en cours du moteur reG\u00e9n\u00e9ration (notif bas-droite, spec 027 / brief engine-phase-status) ---
  regen_phase_grille = list(fr = "Pr\u00e9paration grille LiDAR HD\u2026", en = "Preparing LiDAR-HD grid\u2026"),
  regen_phase_pai = list(fr = "Structure de v\u00e9g\u00e9tation (PAI %s)\u2026", en = "Vegetation structure (PAI %s)\u2026"),
  regen_phase_pai_lidar = list(fr = "LiDAR", en = "LiDAR"),
  regen_phase_pai_raster = list(fr = "satellite", en = "satellite"),
  regen_phase_pai_cache = list(fr = "cache", en = "cache"),
  regen_pai_recompute = list(fr = "Recalculer le PAI", en = "Recompute PAI"),
  regen_pai_recompute_tip = list(fr = "Supprime le cache PAI (cache/regeneration/pai.tif). Utile si le nuage LiDAR a \u00e9t\u00e9 remplac\u00e9 \u00e0 emprise constante : la structure de v\u00e9g\u00e9tation sera recalcul\u00e9e au prochain run.", en = "Deletes the PAI cache (cache/regeneration/pai.tif). Useful when the LiDAR cloud was replaced at constant extent: vegetation structure will be recomputed on the next run."),
  regen_pai_cache_cleared = list(fr = "Cache PAI supprim\u00e9 \u2014 recalcul au prochain run.", en = "PAI cache cleared \u2014 recomputed on next run."),
  regen_phase_micro_moy = list(fr = "Microclimat \u2014 \u00e9t\u00e9s moyens", en = "Microclimate \u2014 average summers"),
  regen_phase_micro_can = list(fr = "Microclimat \u2014 \u00e9t\u00e9s canicule", en = "Microclimate \u2014 heatwave summers"),
  regen_phase_exposition = list(fr = "Agr\u00e9gation de l'exposition\u2026", en = "Aggregating exposure\u2026"),
  regen_phase_ewm = list(fr = "R\u00e9serve utile (SoilGrids)", en = "Extractable water (SoilGrids)"),
  regen_engine_log = list(fr = "Journal du moteur", en = "Engine log"),
  regen_expert_section = list(
    fr = "Param\u00e8tres experts (d\u00e9riv\u00e9s automatiquement si vides)",
    en = "Expert parameters (auto-derived when empty)"
  ),
  regen_expert_hint = list(
    fr = "Laisser vide : la valeur est d\u00e9riv\u00e9e de la donn\u00e9e (PAI LiDAR, SoilGrids). Renseigner un champ force la valeur sur toutes les UGF et court-circuite la d\u00e9rivation.",
    en = "Leave empty: the value is derived from the data (LiDAR PAI, SoilGrids). Filling a field forces the value on every unit and bypasses the derivation."
  ),
  regen_override_badge = list(fr = "forc\u00e9", en = "forced"),
  regen_lai_derived_stats = list(
    fr = "LAI d\u00e9riv\u00e9 : %s [%s \u2013 %s] sur %d UGF",
    en = "Derived LAI: %s [%s \u2013 %s] across %d units"
  ),
  regen_ewm_derived_stats = list(
    fr = "R\u00e9serve utile d\u00e9riv\u00e9e (SoilGrids) : %s [%s \u2013 %s] mm sur %d UGF",
    en = "Derived extractable water (SoilGrids): %s [%s \u2013 %s] mm across %d units"
  ),
  regen_ewm_fallback_uniform = list(
    fr = "SoilGrids injoignable : repli sur un sol uniforme (%s mm) \u2014 le bilan hydrique n'est plus spatialis\u00e9 par le sol.",
    en = "SoilGrids unreachable: falling back to a uniform soil (%s mm) \u2014 the water balance is no longer spatialised by soil."
  ),
  regen_log_ntfy_failed = list(
    fr = "Notification ntfy non envoy\u00e9e (canal indisponible) \u2014 les diagnostics restent dans ce journal.",
    en = "ntfy notification not sent (channel unavailable) \u2014 diagnostics remain in this log."
  ),
  regen_phase_biljou = list(fr = "Bilan hydrique du sol (BILJOU)\u2026", en = "Soil water balance (BILJOU)\u2026"),
  regen_phase_micro_skip = list(fr = "Exposition microclimf ignor\u00e9e : %s", en = "microclimf exposure skipped: %s"),
  regen_phase_silence = list(fr = " \u2014 dernier signe de vie il y a %d min", en = " \u2014 last sign of life %d min ago"),
  regen_phase_era5_lot = list(fr = "T\u00e9l\u00e9chargement ERA5 (Copernicus)", en = "ERA5 download (Copernicus)"),
  regen_cds_file = list(fr = " \u2014 en file CDS depuis %s", en = " \u2014 queued at CDS for %s"),
  regen_cds_cours = list(fr = " \u2014 en cours au CDS", en = " \u2014 running at CDS"),
  regen_cds_duree_hm = list(fr = "%d h %02d", en = "%d h %02d min"),
  regen_cds_duree_min = list(fr = "%d min", en = "%d min"),
  regen_phase_micro_requetes = list(fr = " \u2014 requ\u00eates %d/%d", en = " \u2014 requests %d/%d"),
  regen_phase_skip_reason_cds = list(fr = "cl\u00e9 CDS/ERA5 absente", en = "no CDS/ERA5 key"),
  # Distincte de `..._structure` : sans grille, microclimf ne demarre meme pas,
  # et le repli LAI Sentinel-2 - qui ne vit qu'a l'INTERIEUR du bloc grille -
  # n'est jamais atteint. Afficher " structure de vegetation manquante " dans ce
  # cas designait la consequence et cachait la cause : c'est le MNT/MNH LiDAR HD
  # qui manque, pas la vegetation.
  regen_phase_skip_reason_lidar = list(
    fr = "grille LiDAR HD manquante (MNT/MNH non t\u00e9l\u00e9charg\u00e9s)",
    en = "missing LiDAR HD grid (DTM/CHM not downloaded)"
  ),
  regen_phase_skip_reason_lidar_cds = list(
    fr = "grille LiDAR HD manquante et cl\u00e9 CDS/ERA5 absente",
    en = "missing LiDAR HD grid and no CDS/ERA5 key"
  ),
  regen_phase_skip_reason_structure = list(fr = "structure de v\u00e9g\u00e9tation manquante", en = "missing vegetation structure"),
  regen_guard_biljou = list(fr = "Bilan hydrique r\u00e9el indisponible : for\u00e7age m\u00e9t\u00e9o (SAFRAN/ERA5) ou donn\u00e9es sol non r\u00e9cup\u00e9r\u00e9s pour cette zone.", en = "Real water balance unavailable: weather forcing (SAFRAN/ERA5) or soil data could not be retrieved for this area."),
  regen_engine_status_micro = list(fr = "microclimf : grille LiDAR HD + identifiants CDS requis.", en = "microclimf: LiDAR HD grid + CDS credentials required."),
  regen_engine_status_biljou_era5 = list(fr = "BILJOU (ERA5) : identifiants CDS requis.", en = "BILJOU (ERA5): CDS credentials required."),
  regen_engine_ready_micro = list(fr = "microclimf pr\u00eat (LiDAR HD + CDS).", en = "microclimf ready (LiDAR HD + CDS)."),
  regen_engine_ready_biljou = list(fr = "BILJOU pr\u00eat (for\u00e7age m\u00e9t\u00e9o).", en = "BILJOU ready (weather forcing)."),
  # Etapes de l'acquisition E-OBS (brief 034 sect.2.1), sous le bouton Auto.
  regen_eobs_dl_request = list(fr = "Requ\u00eate E-OBS au CDS\u2026", en = "Requesting E-OBS from the CDS\u2026"),
  regen_eobs_dl_done = list(fr = "T\u00e9l\u00e9chargement E-OBS termin\u00e9", en = "E-OBS download complete"),
  regen_eobs_unzip = list(fr = "D\u00e9compression de l'archive E-OBS\u2026", en = "Unpacking the E-OBS archive\u2026"),
  regen_eobs_read = list(fr = "Lecture du netCDF E-OBS\u2026", en = "Reading the E-OBS netCDF\u2026"),
  regen_eobs_reduce = list(fr = "R\u00e9duction estivale par ann\u00e9e\u2026", en = "Summer reduction per year\u2026"),
  regen_eobs_complete = list(fr = "E-OBS pr\u00eat (%s ann\u00e9es), d\u00e9tection des ann\u00e9es de r\u00e9f\u00e9rence\u2026", en = "E-OBS ready (%s years), detecting the reference years\u2026"),
  regen_biljou_safran = list(fr = "Bilan hydrique : for\u00e7age SAFRAN par unit\u00e9", en = "Water balance: SAFRAN forcing per unit"),
  regen_biljou_era5 = list(fr = "Bilan hydrique : t\u00e9l\u00e9chargement ERA5 par unit\u00e9", en = "Water balance: ERA5 download per unit"),
  regen_eobs_attribution = list(
    fr = paste0("Donn\u00e9es E-OBS : ECA&D (European Climate Assessment & Dataset), ",
                "diffus\u00e9es par le Copernicus Climate Change Service. Licence ",
                "r\u00e9serv\u00e9e \u00e0 la recherche et \u00e0 l'enseignement, usage commercial exclu."),
    en = paste0("E-OBS data: ECA&D (European Climate Assessment & Dataset), ",
                "distributed by the Copernicus Climate Change Service. Licensed for ",
                "research and education only, no commercial use.")),
  regen_canopee_lidar = list(fr = "Canop\u00e9e : LiDAR HD", en = "Canopy: LiDAR HD"),
  regen_canopee_satellite = list(fr = "Canop\u00e9e : satellite (repli)", en = "Canopy: satellite (fallback)"),
  regen_canopee_chm = list(fr = "Canop\u00e9e : hauteur pr\u00e9dite par un mod\u00e8le", en = "Canopy: model-predicted height"),
  regen_canopee_chm_spot = list(fr = "Canop\u00e9e : hauteur pr\u00e9dite (SPOT)", en = "Canopy: predicted height (SPOT)"),
  regen_canopee_chm_formspot = list(fr = "Canop\u00e9e : hauteur pr\u00e9dite (FORMSpoT)", en = "Canopy: predicted height (FORMSpoT)"),
  regen_canopee_chm_info = list(fr = "Hauteur de canop\u00e9e pr\u00e9dite par un mod\u00e8le \u00e0 partir d'images, en l'absence de LiDAR HD. Proxy de la structure ; pr\u00e9cision moindre que le LiDAR.", en = "Canopy height predicted by a model from imagery, without LiDAR HD. Structure proxy; less accurate than LiDAR."),
  regen_canopee_satellite_info = list(fr = "Repli NDP 0 : LAI Sentinel-2 (inversion PROSAIL) en l'absence de LiDAR HD. Proxy d\u00e9grad\u00e9 de la structure de canop\u00e9e (LAI \u2260 PAI) ; pr\u00e9cision moindre.", en = "NDP-0 fallback: Sentinel-2 LAI (PROSAIL inversion) without LiDAR HD. Degraded proxy of canopy structure (LAI \u2260 PAI); lower accuracy."),
  regen_year_auto_tip = list(fr = "D\u00e9tecte l'ann\u00e9e moyenne et l'ann\u00e9e caniculaire repr\u00e9sentatives \u00e0 partir des donn\u00e9es climatiques E-OBS sur la zone du projet, et pr\u00e9-remplit les deux champs.", en = "Detects the representative average and heatwave years from E-OBS climate data over the project area, and fills both fields."),
  regen_auto_done = list(fr = "Ann\u00e9es E-OBS d\u00e9tect\u00e9es : moyenne %s / caniculaire %s.", en = "E-OBS years detected: average %s / heatwave %s."),
  regen_auto_none = list(fr = "D\u00e9tection E-OBS indisponible \u2014 saisir les ann\u00e9es manuellement.", en = "E-OBS detection unavailable \u2014 enter the years manually."),
  regen_auto_running = list(fr = "D\u00e9tection E-OBS en cours (t\u00e9l\u00e9chargement CDS) \u2014 cela peut prendre un moment\u2026", en = "E-OBS detection running (CDS download) \u2014 this can take a while\u2026"),
  regen_lai_tip = list(fr = "Laisser vide : le LAI max est estim\u00e9 automatiquement depuis le PAI du nuage LiDAR HD. Renseigner une valeur pour forcer.", en = "Leave empty: max LAI is auto-estimated from the HD LiDAR point-cloud PAI. Set a value to override."),
  regen_species_aide_usage_titre = list(
    fr = "O\u00f9 cette essence serait-elle le plus en difficult\u00e9 ?",
    en = "Where would this species struggle most?"
  ),
  regen_species_aide_usage = list(
    fr = "Choisissez une essence : la carte montre les UGF o\u00f9 son installation serait la plus menac\u00e9e. La liste ne conseille pas d'essence.",
    en = "Pick a species: the map shows the management units where establishing it would be most at risk. The list does not recommend any species."
  ),
  regen_species_aide_sans_titre = list(
    fr = "Sans essence pr\u00e9cise :",
    en = "No particular species:"
  ),
  regen_species_aide_sans = list(
    fr = "l'indice r\u00e9unit l'exposition \u00e0 la chaleur et le manque d'eau.",
    en = "the index combines heat exposure and water shortage."
  ),
  regen_species_aide_avec_titre = list(
    fr = "Avec une essence :",
    en = "With a species:"
  ),
  regen_species_aide_avec = list(
    fr = "l'indice monte l\u00e0 o\u00f9 la chaleur ou la s\u00e9cheresse de l'air, en canicule, d\u00e9passe ce qu'elle supporte. Il ne baisse jamais. Le choix s'applique \u00e0 toutes les UGF du projet.",
    en = "the index rises where heatwave temperature or air dryness exceeds what it can stand. It never goes down. The choice applies to every management unit of the project."
  ),
  regen_species_aide_carte_titre = list(
    fr = "Lire la carte :",
    en = "Reading the map:"
  ),
  regen_species_aide_carte = list(
    fr = "de 0 \u00e0 100. Vert : peu menac\u00e9e ; rouge : tr\u00e8s menac\u00e9e. L'\u00e9chelle est la m\u00eame pour toutes les essences et tous les projets : les cartes se comparent.",
    en = "from 0 to 100. Green: little at risk; red: highly at risk. The scale is the same for every species and every project, so maps can be compared."
  ),
  regen_species_aide_exclu_titre = list(
    fr = "Non compt\u00e9 dans la tol\u00e9rance de l'essence :",
    en = "Not counted in the species tolerance:"
  ),
  regen_species_aide_exclu = list(
    fr = "le sol, le froid et le gibier.",
    en = "soil, cold and game browsing."
  ),
  regen_species_group_present = list(
    fr = "M\u00eame groupe que les peuplements en place",
    en = "Same group as the current stands"
  ),
  regen_species_group_adaptation = list(fr = "Essences d'adaptation", en = "Adaptation species"),
  regen_report_section = list(fr = "reG\u00e9n\u00e9ration \u2014 vuln\u00e9rabilit\u00e9 climatique", en = "reGeneration \u2014 climate vulnerability"),
  regen_report_intro = list(fr = "Unit\u00e9s de gestion les plus sensibles au stress climatique (exposition microclimatique \u00d7 stress hydrique), class\u00e9es par rang de sensibilit\u00e9. Indices mod\u00e9lis\u00e9s : prudents en valeur absolue, fiables en classement relatif.", en = "Management units most sensitive to climate stress (microclimatic exposure by water stress), ranked by sensitivity. Modelled indices: cautious in absolute value, reliable in relative ranking."),
  regen_resume_cache = list(fr = "Reprise depuis le cache", en = "Resumed from cache"),
  regen_need_project = list(
    fr = "Chargez un projet avec des UGF pour lancer l'analyse reG\u00e9n\u00e9ration.",
    en = "Load a project with UGF units to run the reGeneration analysis."
  ),
  regen_engine_missing = list(
    fr = "Moteur ou donn\u00e9e manquant : %s. Fournissez des sorties pr\u00e9calcul\u00e9es ou installez le moteur.",
    en = "Missing engine or data: %s. Provide precomputed outputs or install the engine."
  ),
  regen_results_section = list(fr = "R\u00e9sultats", en = "Results"),
  regen_tab_map = list(fr = "Carte", en = "Map"),
  regen_select_ug = list(fr = "S\u00e9lectionnez une UG dans le tableau.", en = "Select a unit in the table."),
  regen_download_gpkg = list(fr = "T\u00e9l\u00e9charger le GeoPackage", en = "Download GeoPackage"),
  regen_export_gpkg_busy = list(fr = "G\u00e9n\u00e9ration du GeoPackage\u2026", en = "Generating the GeoPackage\u2026"),
  save_to_db_button = list(fr = "Enregistrer en base DB", en = "Save to database"),
  save_to_db_busy = list(fr = "Enregistrement en base en cours\u2026", en = "Saving to database\u2026"),
  send_to_field_busy = list(fr = "Envoi vers le terrain en cours\u2026", en = "Sending to the field\u2026"),
  regen_persisted = list(fr = "\u00c9tat reG\u00e9n\u00e9ration enregistr\u00e9 (version %d).", en = "reGeneration state saved (version %d)."),
  regen_export_empty = list(fr = "Aucun r\u00e9sultat \u00e0 exporter.", en = "No result to export."),
  regen_export_terrain = list(fr = "Envoyer vers Terrain", en = "Send to Field"),
  regen_export_terrain_empty = list(fr = "Aucune UGF \u00e0 envoyer (lancez d'abord l'analyse reG\u00e9n\u00e9ration).", en = "No unit to send (run the regeneration analysis first)."),
  regen_export_terrain_ok_fmt = list(fr = "%d UGF envoy\u00e9es vers le terrain (couche \u00ab regeneration \u00bb).", en = "%d units sent to the field (layer \"regeneration\")."),
  regen_export_terrain_failed = list(fr = "\u00c9chec de l'envoi vers le terrain.", en = "Failed to send to the field."),
  regen_download_pdf = list(fr = "T\u00e9l\u00e9charger le PDF", en = "Download PDF"),
  regen_export_no_quarto = list(fr = "Quarto est requis pour l'export PDF.", en = "Quarto is required for the PDF export."),
  regen_export_pdf_busy = list(fr = "G\u00e9n\u00e9ration du PDF reG\u00e9n\u00e9ration\u2026", en = "Generating the regeneration PDF\u2026"),
  regen_export_pdf_failed = list(fr = "\u00c9chec de la g\u00e9n\u00e9ration du PDF.", en = "PDF generation failed."),
  regen_db_unavailable = list(fr = "Base de donn\u00e9es non configur\u00e9e.", en = "Database not configured."),
  regen_map_layer = list(fr = "Couche affich\u00e9e", en = "Displayed layer"),
  regen_map_priorite = list(fr = "Indice de priorit\u00e9", en = "Priority index"),
  regen_map_sensibilite = list(fr = "Sensibilit\u00e9 microclimatique", en = "Microclimatic sensitivity"),
  regen_map_njstress = list(fr = "Jours de stress hydrique", en = "Water-stress days"),
  regen_map_bivariee = list(fr = "\u0394T\u00b0max \u00d7 \u0394VPD", en = "\u0394T\u00b0max \u00d7 \u0394VPD"),
  regen_map_bivariee_sub = list(fr = "(terciles des UGF du projet)", en = "(terciles of the project's units)"),
  regen_map_bivariee_info = list(fr = "Croise l'\u00e9cart de temp\u00e9rature maximale et l'\u00e9cart de d\u00e9ficit de pression de vapeur sous couvert. Chaque axe est d\u00e9coup\u00e9 en terciles des UGF du projet : le coin brun fonc\u00e9 (haut-droite) r\u00e9unit les UGF les plus chaudes ET les plus s\u00e8ches, \u00e0 l'inverse du gris clair. Lecture relative, propre au projet.", en = "Crosses the sub-canopy maximum-temperature and vapour-pressure-deficit gaps. Each axis is split into terciles of the project's units: the dark brown corner (top right) gathers the hottest AND driest units, the light grey the opposite. Relative reading, specific to the project."),
  regen_map_essence = list(fr = "Meilleure essence", en = "Best species"),
  regen_map_essence_info = list(fr = "Essence class\u00e9e premi\u00e8re pour chaque UGF par le classement d\u00e9terministe du c\u0153ur (tol\u00e9rances \u00e9cologiques face \u00e0 la chaleur, la s\u00e9cheresse et au gel de la station). Le d\u00e9tail du top 3 est dans la fiche parcelle.", en = "Species ranked first for each unit by the core's deterministic ranking (ecological tolerances against the site's heat, drought and frost). The top-3 detail is in the unit sheet."),
  regen_map_essence_aucune = list(fr = "Pas de recommandation (donn\u00e9es de station manquantes)", en = "No recommendation (missing site data)"),
  regen_map_dtmax = list(fr = "\u0394T\u00b0max sous couvert", en = "Sub-canopy \u0394T\u00b0max"),
  regen_map_bivariate = list(fr = "\u0394T\u00b0max \u00d7 \u0394VPD (parcellaire)", en = "\u0394T\u00b0max \u00d7 \u0394VPD (per unit)"),
  # --- Contexte climatique estival sur un cercle (spec 063) ---
  regen_climat = list(fr = "Contexte climatique", en = "Climate context"),
  regen_climat_onglet_eobs = list(fr = "Tendances E-OBS (0,1\u00b0)", en = "E-OBS trends (0.1\u00b0)"),
  regen_climat_onglet_chelsa = list(fr = "Tendances CHELSA (1 km)", en = "CHELSA trends (1 km)"),
  regen_climat_onglet_safran = list(fr = "Tendances SAFRAN (8 km)", en = "SAFRAN trends (8 km)"),
  regen_climat_onglet_nuages = list(fr = "Nuages annuels", en = "Yearly clouds"),
  regen_climat_rayon = list(fr = "Rayon autour du projet (km)", en = "Radius around the project (km)"),
  regen_climat_periode = list(fr = "P\u00e9riode", en = "Period"),
  regen_climat_periode_complete = list(fr = "Compl\u00e8te", en = "Full"),
  regen_climat_periode_libre = list(fr = "Choix des ann\u00e9es", en = "Chosen years"),
  regen_climat_periode_utilisee = list(fr = "P\u00e9riode utilis\u00e9e : %d-%d (%d \u00e9t\u00e9s)", en = "Period used: %d-%d (%d summers)"),
  regen_climat_nuages_source = list(fr = "Source", en = "Source"),
  regen_climat_nuages_mode = list(fr = "Lecture", en = "Reading"),
  regen_climat_mode_anomalie = list(fr = "\u00c9cart \u00e0 1981-2010", en = "Departure from 1981-2010"),
  regen_climat_mode_tendance = list(fr = "Tendance cumul\u00e9e", en = "Cumulative trend"),
  regen_climat_opacite = list(fr = "Opacit\u00e9", en = "Opacity"),
  regen_climat_calculer = list(fr = "Calculer", en = "Compute"),
  regen_climat_recalculer = list(fr = "Recalculer cette carte", en = "Recompute this map"),
  regen_climat_recalcul_lance = list(fr = "Cache de la carte supprim\u00e9 : relance du calcul.", en = "Map cache removed: computing again."),
  regen_climat_a_calculer = list(
    fr = "Cette carte n'est pas encore calcul\u00e9e pour ce rayon et cette p\u00e9riode. Cliquez sur \u00ab Calculer \u00bb.",
    en = "This map is not computed yet for this radius and period. Click \u201cCompute\u201d."),
  regen_climat_nuages_a_calculer = list(
    fr = "Ces nuages ne sont pas encore calcul\u00e9s pour cette source et ce rayon. Cliquez sur \u00ab Calculer \u00bb.",
    en = "These clouds are not computed yet for this source and radius. Click \u201cCompute\u201d."),
  regen_climat_eobs_1er_usage = list(
    fr = "Premier usage d'E-OBS sur ce poste : t\u00e9l\u00e9chargement de 8 Go, puis quelques minutes de pr\u00e9paration. Les projets suivants ne prennent que quelques secondes.",
    en = "First use of E-OBS on this machine: an 8 GB download, then a few minutes of preparation. Later projects take only a few seconds."),
  regen_climat_en_cours = list(fr = "Contexte climatique", en = "Climate context"),
  regen_climat_etape_dl = list(fr = "T\u00e9l\u00e9chargement E-OBS (%s)\u2026", en = "Downloading E-OBS (%s)\u2026"),
  regen_climat_etape_mensuel = list(fr = "Pr\u00e9paration E-OBS : ann\u00e9e %d (%d/%d)", en = "Preparing E-OBS: year %d (%d/%d)"),
  regen_climat_etape_annee = list(fr = "%s : ann\u00e9e %d (%d/%d)", en = "%s: year %d (%d/%d)"),
  regen_climat_etape_cache = list(fr = "Lecture du cache", en = "Reading the cache"),
  regen_climat_termine = list(fr = "Contexte climatique calcul\u00e9.", en = "Climate context computed."),
  regen_climat_echec = list(fr = "Le calcul du contexte climatique a \u00e9chou\u00e9 : %s", en = "The climate-context computation failed: %s"),
  regen_climat_hors_couverture = list(
    fr = "Hors couverture : SAFRAN ne couvre que la France m\u00e9tropolitaine, l'agr\u00e9gat E-OBS que la France m\u00e9tropolitaine et la Corse.",
    en = "Out of coverage: SAFRAN covers metropolitan France only, the E-OBS aggregate metropolitan France and Corsica."),
  regen_climat_indisponible = list(fr = "Donn\u00e9es indisponibles", en = "Data unavailable"),
  regen_climat_insuffisant = list(fr = "Donn\u00e9es insuffisantes", en = "Not enough data"),
  # Bilan par source de l'etape " regen_climat " de " Tout calculer ".
  regen_climat_bilan_ok = list(fr = "calcul\u00e9e", en = "computed"),
  regen_climat_bilan_cache = list(fr = "d\u00e9j\u00e0 en cache", en = "already cached"),
  regen_climat_bilan_hors = list(fr = "hors couverture", en = "out of coverage"),
  regen_climat_bilan_echec = list(fr = "\u00e9chec (%s)", en = "failed (%s)"),
  regen_climat_axe_precip = list(fr = "\u0394 pr\u00e9cipitations (mm)", en = "\u0394 precipitation (mm)"),
  regen_climat_axe_tmax = list(fr = "\u0394 T\u00b0max (\u00b0C)", en = "\u0394 T\u00b0max (\u00b0C)"),
  regen_climat_legende_titre = list(fr = "Tendances estivales mai-sept.", en = "Summer trends May-Sept."),
  regen_climat_bornes_france = list(fr = "bornes France", en = "France bounds"),
  regen_climat_bornes_emprise = list(fr = "bornes du cercle", en = "circle bounds"),
  regen_climat_bornes_relatives = list(
    fr = "Couleurs relatives au cercle : pr\u00e9parer d'abord E-OBS pour des couleurs comparables entre projets.",
    en = "Colours relative to the circle: prepare E-OBS first for colours comparable across projects."),
  regen_climat_cercle = list(fr = "Cercle", en = "Circle"),
  regen_climat_couche = list(fr = "Tendances", en = "Trends"),
  regen_climat_nuages_x_anomalie = list(fr = "\u00c9cart des pr\u00e9cipitations d'\u00e9t\u00e9 \u00e0 1981-2010 (mm)", en = "Summer precipitation departure from 1981-2010 (mm)"),
  regen_climat_nuages_y_anomalie = list(fr = "\u00c9cart de la T\u00b0max d'\u00e9t\u00e9 \u00e0 1981-2010 (\u00b0C)", en = "Summer T\u00b0max departure from 1981-2010 (\u00b0C)"),
  regen_climat_nuages_x_tendance = list(fr = "Tendance des pr\u00e9cipitations d'\u00e9t\u00e9 depuis %d (mm)", en = "Summer precipitation trend since %d (mm)"),
  regen_climat_nuages_y_tendance = list(fr = "Tendance de la T\u00b0max d'\u00e9t\u00e9 depuis %d (\u00b0C)", en = "Summer T\u00b0max trend since %d (\u00b0C)"),
  regen_climat_nuages_moyenne = list(fr = "Moyenne du cercle", en = "Circle mean"),
  regen_climat_nuages_mailles = list(fr = "Mailles", en = "Cells"),
  regen_climat_nuages_legende = list(
    fr = "%s \u00b7 %d mailles dans le cercle, jusqu'\u00e0 4 000 tir\u00e9es par ann\u00e9e \u00b7 point blanc : moyenne du cercle",
    en = "%s \u00b7 %d cells in the circle, up to 4,000 sampled per year \u00b7 white dot: circle mean"),
  regen_climat_unite_totale = list(fr = "variation totale sur la p\u00e9riode", en = "total change over the period"),
  # S\u00e9ries CDS du projet (diagramme ombrothermique du clic, onglet E-OBS).
  regen_eobs_rr_fetch = list(
    fr = "T\u00e9l\u00e9charger les pr\u00e9cipitations (~4,3 Go au premier t\u00e9l\u00e9chargement, puis partag\u00e9 entre projets)",
    en = "Download precipitation (~4.3 GB on first download, then shared between projects)"
  ),
  regen_eobs_rr_running = list(
    fr = "T\u00e9l\u00e9chargement de la s\u00e9rie E-OBS de pr\u00e9cipitations (Copernicus CDS) \u2014 plusieurs minutes, en arri\u00e8re-plan.",
    en = "Downloading the E-OBS precipitation series (Copernicus CDS) \u2014 several minutes, in the background."
  ),
  regen_eobs_rr_running_short = list(fr = "T\u00e9l\u00e9chargement\u2026", en = "Downloading\u2026"),
  regen_eobs_rr_done = list(
    fr = "S\u00e9rie de pr\u00e9cipitations t\u00e9l\u00e9charg\u00e9e \u2014 carte de contexte r\u00e9gional disponible.",
    en = "Precipitation series downloaded \u2014 regional context map available."
  ),
  regen_eobs_rr_failed = list(
    fr = "T\u00e9l\u00e9chargement des pr\u00e9cipitations impossible (identifiants CDS ou r\u00e9seau).",
    en = "Precipitation download failed (CDS credentials or network)."
  ),
  # --- Graphiques au clic sur la maille E-OBS (spec 036) -------------------
  regen_ctx_cell_title = list(
    fr = "Maille E-OBS \u2014 %.4f, %.4f", en = "E-OBS cell \u2014 %.4f, %.4f"
  ),
  regen_ctx_computing = list(
    fr = "Calcul du graphique en cours\u2026", en = "Computing the chart\u2026"
  ),
  regen_ctx_fullscreen = list(fr = "Plein \u00e9cran", en = "Full screen"),
  regen_ctx_series = list(fr = "S\u00e9rie + tendance", en = "Series + trend"),
  regen_ctx_anomaly = list(fr = "Anomalies", en = "Anomalies"),
  regen_ctx_distrib = list(fr = "Distribution r\u00e9gionale", en = "Regional distribution"),
  regen_ctx_ombro = list(fr = "Ombrothermique", en = "Ombrothermic"),
  regen_ctx_trend = list(fr = "Tendance", en = "Trend"),
  regen_ctx_year = list(fr = "Ann\u00e9e", en = "Year"),
  regen_ctx_count = list(fr = "Effectif", en = "Count"),
  regen_ctx_this_cell = list(fr = "Maille cliqu\u00e9e", en = "Clicked cell"),
  regen_ctx_percentile = list(
    fr = "Percentile r\u00e9gional : %d %%", en = "Regional percentile: %d %%"
  ),
  regen_ctx_series_tx = list(fr = "T\u00b0max estivale (\u00b0C)", en = "Summer max-T (\u00b0C)"),
  regen_ctx_series_rr = list(fr = "Pr\u00e9cipitations estivales (mm)", en = "Summer precipitation (mm)"),
  regen_ctx_unit_tx = list(fr = "\u00b0C/d\u00e9c", en = "\u00b0C/dec"),
  regen_ctx_unit_rr = list(fr = "mm/d\u00e9c", en = "mm/dec"),
  regen_ctx_axis_temp = list(fr = "Temp\u00e9rature (\u00b0C)", en = "Temperature (\u00b0C)"),
  regen_ctx_axis_precip = list(fr = "Pr\u00e9cipitations (mm)", en = "Precipitation (mm)"),
  regen_ctx_dry_months = list(fr = "Mois secs (Gaussen)", en = "Dry months (Gaussen)"),
  regen_ctx_demartonne = list(fr = "Indice de De Martonne", en = "De Martonne index"),
  regen_ctx_ombro_tg = list(
    fr = "Diagramme ombrothermique \u2014 T\u00b0 moyenne (tg)",
    en = "Ombrothermic diagram \u2014 mean temperature (tg)"
  ),
  regen_ctx_ombro_proxy_tx = list(
    fr = "Diagramme ombrothermique \u2014 bas\u00e9 sur T\u00b0max (tg indisponible) \u2014 saison s\u00e8che major\u00e9e",
    en = "Ombrothermic diagram \u2014 based on max-T (tg unavailable) \u2014 dry season overstated"
  ),
  regen_ctx_out_of_coverage = list(
    fr = "Maille hors couverture E-OBS (s\u00e9rie vide \u00e0 ce point).",
    en = "Cell outside E-OBS coverage (empty series at this point)."
  ),
  regen_ctx_distrib_na = list(
    fr = "Distribution indisponible pour cette vue (s\u00e9lectionner T\u00b0max ou pr\u00e9cipitations).",
    en = "Distribution unavailable for this view (select max-T or precipitation)."
  ),
  regen_ctx_ombro_need_temp = list(
    fr = "Diagramme ombrothermique indisponible : acqu\u00e9rir la temp\u00e9rature E-OBS.",
    en = "Ombrothermic diagram unavailable: acquire the E-OBS temperature series."
  ),
  regen_fetch_tg = list(
    fr = "T\u00e9l\u00e9charger la T\u00b0 moyenne (Gaussen, ~4,3 Go au premier t\u00e9l\u00e9chargement, puis partag\u00e9 entre projets)",
    en = "Download mean temperature (Gaussen, ~4.3 GB on first download, then shared between projects)"
  ),
  regen_fetch_tg_running = list(
    fr = "T\u00e9l\u00e9chargement de la s\u00e9rie E-OBS de temp\u00e9rature moyenne (Copernicus CDS) \u2014 plusieurs minutes, en arri\u00e8re-plan.",
    en = "Downloading the E-OBS mean-temperature series (Copernicus CDS) \u2014 several minutes, in the background."
  ),
  regen_fetch_tg_done = list(
    fr = "S\u00e9rie de temp\u00e9rature moyenne t\u00e9l\u00e9charg\u00e9e \u2014 diagramme ombrothermique disponible.",
    en = "Mean-temperature series downloaded \u2014 ombrothermic diagram available."
  ),
  regen_fetch_tg_failed = list(
    fr = "T\u00e9l\u00e9chargement de la temp\u00e9rature moyenne impossible (identifiants CDS ou r\u00e9seau).",
    en = "Mean-temperature download failed (CDS credentials or network)."
  ),
  regen_map_priorite_info = list(
    fr = "Indice composite 0\u2013100 croisant l'exposition microclimatique (microclimf) et le stress hydrique du sol (BILJOU). Valeur \u00e9lev\u00e9e = unit\u00e9 la plus vuln\u00e9rable, \u00e0 accompagner en priorit\u00e9 pour la r\u00e9g\u00e9n\u00e9ration.",
    en = "Composite 0\u2013100 index crossing microclimatic exposure (microclimf) with soil water stress (BILJOU). High value = most vulnerable unit, to prioritise for regeneration."
  ),
  regen_map_sensibilite_info = list(
    fr = "Somme des \u00e9carts normalis\u00e9s (z-scores) de \u0394T\u00b0max et \u0394VPD entre \u00e9t\u00e9s caniculaires et \u00e9t\u00e9s moyens. Score relatif sans unit\u00e9, centr\u00e9 sur la moyenne des unit\u00e9s du projet : positif = couvert qui tamponne mal la canicule. Sert au rang de sensibilit\u00e9.",
    en = "Sum of the normalised deviations (z-scores) of \u0394T\u00b0max and \u0394VPD between heatwave and average summers. Unitless relative score, centred on the project's unit mean: positive = canopy buffering the heatwave poorly. Drives the sensitivity rank."
  ),
  regen_map_njstress_info = list(
    fr = "Nombre moyen de jours d'\u00e9t\u00e9 o\u00f9 la r\u00e9serve en eau du sol (REW) passe sous le seuil de stress, mod\u00e8le BILJOU forc\u00e9 par SAFRAN (ou ERA5). Valeur \u00e9lev\u00e9e = s\u00e9cheresse \u00e9daphique prolong\u00e9e.",
    en = "Mean number of summer days when soil relative extractable water (REW) drops below the stress threshold, BILJOU model forced by SAFRAN (or ERA5). High value = prolonged soil drought."
  ),
  regen_map_dtmax_info = list(
    fr = "\u00c9cart de temp\u00e9rature maximale sous couvert (\u00e0 0,5 m du sol) entre les \u00e9t\u00e9s caniculaires et les \u00e9t\u00e9s moyens, en \u00b0C (mod\u00e8le microclimf, structure LiDAR HD). Valeur \u00e9lev\u00e9e = la canop\u00e9e prot\u00e8ge mal les semis pendant la canicule.",
    en = "Difference in maximum sub-canopy temperature (0.5 m above ground) between heatwave and average summers, in \u00b0C (microclimf model, LiDAR HD structure). High value = canopy poorly protecting seedlings during heatwaves."
  ),
  regen_map_legend_fixe = list(
    fr = "L\u00e9gende (en bas \u00e0 droite de la carte) : de 0 \u00e0 100, vert = UGF peu menac\u00e9e, rouge = UGF tr\u00e8s menac\u00e9e. L'\u00e9chelle est fixe : les cartes se comparent d'une essence et d'un projet \u00e0 l'autre.",
    en = "Legend (bottom-right of the map): from 0 to 100, green = management unit little at risk, red = highly at risk. The scale is fixed: maps can be compared across species and projects."
  ),
  regen_map_legend_scale = list(
    fr = "L\u00e9gende (en bas \u00e0 droite de la carte) : rouge = valeur \u00e9lev\u00e9e, donc situation critique ; vert = situation favorable. Le d\u00e9grad\u00e9 est born\u00e9 aux valeurs minimale et maximale des unit\u00e9s affich\u00e9es \u2014 les couleurs sont relatives au projet, pas absolues.",
    en = "Legend (bottom-right of the map): red = high value, hence a critical situation; green = favourable. The ramp is bounded by the minimum and maximum of the displayed units \u2014 colours are relative to the project, not absolute."
  ),
  regen_table_section = list(fr = "Tableau des UGF", en = "UGF table"),
  regen_parcel_sheet = list(fr = "Fiche parcelle", en = "Unit sheet"),
  regen_map_table_view = list(fr = "Carte + Tableau", en = "Map + Table"),
  regen_map_card_title = list(fr = "Carte", en = "Map"),
  regen_table_card_title = list(fr = "UGF", en = "UGF"),
  regen_table_title = list(fr = "Tableau des actions", en = "Actions table"),
  regen_selected_sheets = list(fr = "Fiches parcelles s\u00e9lectionn\u00e9es", en = "Selected unit sheets"),
  regen_clear_selection = list(fr = "Effacer la s\u00e9lection", en = "Clear selection"),
  regen_rew_chronicle = list(fr = "Chronique REW (r\u00e9serve en eau)", en = "REW chronicle (water reserve)"),
  regen_col_ugid = list(fr = "UGF", en = "Unit"),
  regen_dt_search = list(
    fr = "Rechercher (regex, ex. parcelle 11|haute) :",
    en = "Search (regex, e.g. parcel 11|high):"
  ),
  regen_dt_info = list(fr = "_TOTAL_ UGF", en = "_TOTAL_ unit(s)"),
  regen_dt_info_empty = list(fr = "0 UGF", en = "0 units"),
  regen_dt_length = list(fr = "Afficher _MENU_", en = "Show _MENU_"),
  regen_dt_zero = list(fr = "Aucune UGF ne correspond.", en = "No matching unit."),
  regen_dt_prev = list(fr = "Pr\u00e9c.", en = "Prev."),
  regen_dt_next = list(fr = "Suiv.", en = "Next"),
  regen_dt_all = list(fr = "Toutes", en = "All"),
  regen_col_priorite = list(fr = "Priorit\u00e9", en = "Priority"),
  regen_col_indice = list(fr = "Indice priorit\u00e9", en = "Priority index"),
  regen_col_sensibilite = list(fr = "Sensibilit\u00e9", en = "Sensitivity"),
  regen_col_rang = list(fr = "Rang", en = "Rank"),
  regen_col_njstress = list(fr = "Jours stress", en = "Stress days"),
  regen_col_istress = list(fr = "Intensit\u00e9 stress", en = "Stress intensity"),
  regen_col_deb_stress = list(fr = "D\u00e9but stress", en = "Stress onset"),
  regen_col_rew_min = list(fr = "REW min", en = "Min REW"),
  regen_col_dtmax = list(fr = "\u0394T\u00b0max", en = "\u0394T\u00b0max"),
  regen_col_dvpd = list(fr = "\u0394VPD", en = "\u0394VPD"),
  regen_col_couverture = list(fr = "Couverture (%)", en = "Coverage (%)"),
  regen_species_ranking_title = list(fr = "Essences recommand\u00e9es (top 3)", en = "Recommended species (top 3)"),
  regen_species_limiting = list(fr = "facteur limitant", en = "limiting factor"),
  regen_limit_secheresse = list(fr = "s\u00e9cheresse", en = "drought"),
  regen_limit_gel = list(fr = "gel", en = "frost"),
  regen_limit_chaleur = list(fr = "chaleur", en = "heat"),
  regen_limit_ombre = list(fr = "ombre", en = "shade"),
  regen_limit_froid_hiver = list(fr = "froid d'hiver", en = "winter cold"),
  regen_col_tmin = list(fr = "Hiver d\u00e9cennal (\u00b0C)", en = "Ten-year winter minimum (\u00b0C)"),
  regen_tmin_decennale = list(fr = "hiver d\u00e9cennal : %s \u00b0C", en = "ten-year winter: %s \u00b0C"),
  regen_froid_ecartees = list(fr = "essences \u00e9cart\u00e9es pour le froid : %d", en = "species excluded for cold: %d"),
  regen_froid_tout_exclu = list(fr = "Aucune essence ne tient le froid d'hiver de cette station.", en = "No species withstands the winter cold of this site."),
  regen_tmin_running = list(fr = "Froid d'hiver de la station en cours de calcul (jusqu'\u00e0 15 min la premi\u00e8re fois)\u2026", en = "Computing the site's winter cold (up to 15 min the first time)\u2026"),
  regen_tmin_done = list(fr = "Froid d'hiver calcul\u00e9 : le classement des essences en tient compte.", en = "Winter cold computed: the species ranking now accounts for it."),
  regen_tmin_skipped = list(fr = "Froid d'hiver indisponible (E-OBS) : le classement des essences est inchang\u00e9.", en = "Winter cold unavailable (E-OBS): the species ranking is unchanged."),
  regen_conf_eleve = list(fr = "confiance \u00e9lev\u00e9e", en = "high confidence"),
  regen_conf_moyen = list(fr = "confiance moyenne", en = "medium confidence"),
  regen_conf_faible = list(fr = "confiance faible", en = "low confidence"),
  regen_ai_panel_title = list(fr = "Affiner la reG\u00e9n\u00e9ration avec l'IA", en = "Refine regeneration with AI"),
  regen_ai_panel_help = list(fr = "Conseil narratif bas\u00e9 sur le classement top-3 des essences et les conditions de station. Pose une consigne, choisis la port\u00e9e, envoie.", en = "Narrative advice from the top-3 species ranking and site conditions. Enter an instruction, pick a scope, send."),
  regen_ai_scope = list(fr = "Port\u00e9e", en = "Scope"),
  regen_ai_scope_all = list(fr = "Toutes les UGF du projet", en = "All project UGFs"),
  regen_ai_scope_sel = list(fr = "S\u00e9lection courante", en = "Current selection"),
  regen_ai_replace = list(fr = "Remplacer le conseil pr\u00e9c\u00e9dent", en = "Replace previous advice"),
  regen_ai_placeholder = list(fr = "Ex. : Quelles essences privil\u00e9gier sur les UGF les plus s\u00e9chardes, et avec quel m\u00e9lange ?", en = "E.g.: Which species to favour on the driest UGFs, and with what mixing?"),
  regen_ai_send = list(fr = "Envoyer", en = "Send"),
  regen_ai_clear = list(fr = "Effacer", en = "Clear"),
  regen_ai_need_selection = list(fr = "Port\u00e9e \u00ab S\u00e9lection courante \u00bb : s\u00e9lectionne au moins une UGF sur la carte ou le tableau.", en = "Scope \"Current selection\": select at least one UGF on the map or table."),
  regen_ai_need_ranking = list(fr = "Lancez d'abord l'analyse reG\u00e9n\u00e9ration (un classement d'essences est requis).", en = "Run the regeneration analysis first (a species ranking is required)."),
  regen_ai_advice_empty = list(fr = "Le conseil IA s'affichera ici apr\u00e8s g\u00e9n\u00e9ration.", en = "The AI advice will appear here after generation."),
  regen_comment_label = list(fr = "Commentaire", en = "Comment"),
  regen_comment_placeholder = list(fr = "Notes de r\u00e9g\u00e9n\u00e9ration, pr\u00e9conisations, conseil IA ins\u00e9r\u00e9\u2026", en = "Regeneration notes, recommendations, inserted AI advice\u2026"),
  regen_comment_insert_ai = list(fr = "Ins\u00e9rer le conseil IA dans les UGF s\u00e9lectionn\u00e9es", en = "Insert AI advice into selected UGFs"),
  regen_comment_no_advice = list(fr = "G\u00e9n\u00e9rez d'abord un conseil IA (panneau \u00ab Affiner la reG\u00e9n\u00e9ration avec l'IA \u00bb).", en = "Generate an AI advice first (\u00ab Refine regeneration with AI \u00bb panel)."),
  regen_comment_inserted_fmt = list(fr = "Conseil IA ins\u00e9r\u00e9 dans %d UGF.", en = "AI advice inserted into %d UGF(s)."),
  regen_ndp_model = list(
    fr = "Indices mod\u00e9lis\u00e9s (mod\u00e8le m\u00e9caniste, non mesur\u00e9s terrain) : fiables en classement relatif, prudents en valeur absolue.",
    en = "Modelled indices (mechanistic model, not field-measured): reliable for relative ranking, cautious in absolute value."
  ),
  regen_biljou_warn = list(
    fr = "Bilan hydrique BILJOU : r\u00e9impl\u00e9mentation non cautionn\u00e9e par l'INRAE.",
    en = "BILJOU water balance: reimplementation not endorsed by INRAE."
  ),
  regen_coverage_warn = list(
    fr = "%d UG \u00e0 couverture faible exclues par d\u00e9faut.",
    en = "%d low-coverage units excluded by default."
  ),

  # --- Serveur MCP : erreurs marqu\u00e9es, class\u00e9es, bilingues (mission 003) ---
  mcp_err_projet_introuvable = list(
    fr = "Aucun projet ne correspond \u00e0 '{projet}'.",
    en = "No project matches '{projet}'."
  ),
  mcp_err_projet_ambigu = list(
    fr = "Plusieurs projets correspondent \u00e0 '{projet}' ; aucun n'a \u00e9t\u00e9 choisi.",
    en = "Several projects match '{projet}'; none was chosen."
  ),
  mcp_err_projet_verrouille = list(
    fr = "Projet en cours d'\u00e9dition dans l'application par {detenteur}.",
    en = "Project being edited in the application by {detenteur}."
  ),
  mcp_err_projet_ancien = list(
    fr = "Projet cr\u00e9\u00e9 avant la version 1.0.0 : il n'est pas repris, rien n'a \u00e9t\u00e9 modifi\u00e9.",
    en = "Project created before version 1.0.0: it is not taken over, nothing was modified."
  ),
  mcp_err_calcul_en_cours = list(
    fr = "Un calcul est d\u00e9j\u00e0 en cours pour ce projet.",
    en = "A computation is already running for this project."
  ),
  mcp_err_calcul_echec = list(
    fr = "Le calcul a \u00e9chou\u00e9.",
    en = "The computation failed."
  ),
  mcp_err_sans_indicateurs = list(
    fr = "Ce projet n'a pas encore d'indicateurs calcul\u00e9s.",
    en = "This project has no computed indicators yet."
  ),
  mcp_err_fichier_invalide = list(
    fr = "Fichier d'unit\u00e9s de gestion introuvable ou invalide ; le projet n'a pas \u00e9t\u00e9 modifi\u00e9.",
    en = "Management units file missing or invalid; the project was not modified."
  ),
  mcp_err_idu_inconnu = list(
    fr = "Des IDU du fichier sont absents du projet ; le projet n'a pas \u00e9t\u00e9 modifi\u00e9.",
    en = "Some IDUs of the file are not in the project; the project was not modified."
  ),
  mcp_err_pavage_invalide = list(
    fr = "Le pavage des parcelles par les t\u00e8nements est inexact ; le projet n'a pas \u00e9t\u00e9 modifi\u00e9.",
    en = "The tiling of parcels by tenements is inexact; the project was not modified."
  ),
  mcp_err_onf_echec = list(
    fr = "Le croisement avec le parcellaire ONF a \u00e9chou\u00e9 ; le projet n'a pas \u00e9t\u00e9 modifi\u00e9.",
    en = "The crossing with the ONF parcels failed; the project was not modified."
  ),
  mcp_err_parcelles_introuvables = list(
    fr = "Parcelles introuvables pour ce projet.",
    en = "Parcels not found for this project."
  ),
  # Confirmation des ecritures par jeton (ADR 0002, mission 010)
  mcp_err_confirmation_requise = list(
    fr = "Confirmation requise : rien n'a encore \u00e9t\u00e9 \u00e9crit dans le projet {projet}. L'aper\u00e7u dit ce qui changera.",
    en = "Confirmation required: nothing has been written yet to the project {projet}. The preview says what will change."
  ),
  mcp_err_jeton_invalide = list(
    fr = "Jeton de confirmation refus\u00e9 (inconnu, p\u00e9rim\u00e9, d\u00e9j\u00e0 utilis\u00e9 ou d\u00e9livr\u00e9 pour d'autres param\u00e8tres) ; rien n'a \u00e9t\u00e9 \u00e9crit.",
    en = "Confirmation token refused (unknown, expired, already used or issued for other parameters); nothing was written."
  ),
  mcp_err_erreur = list(
    fr = "L'op\u00e9ration a \u00e9chou\u00e9.",
    en = "The operation failed."
  ),
  mcp_err_erreur_inconnue = list(
    fr = "Erreur inattendue.",
    en = "Unexpected error."
  ),
  mcp_act_lister = list(
    fr = "Appeler lister_projets, puis proposer \u00e0 l'utilisateur les projets dont le nom ressemble.",
    en = "Call lister_projets, then offer the user the projects whose name looks alike."
  ),
  mcp_act_choisir = list(
    fr = "Demander \u00e0 l'utilisateur lequel des candidats il veut, sans choisir \u00e0 sa place.",
    en = "Ask the user which candidate they mean; do not choose for them."
  ),
  mcp_act_verrou = list(
    fr = "Attendre la fin de l'\u00e9dition de {detenteur}, ou le pr\u00e9venir ; ne pas r\u00e9essayer en boucle.",
    en = "Wait for {detenteur} to finish editing, or warn them; do not retry in a loop."
  ),
  mcp_act_recreer = list(
    fr = "Recr\u00e9er le projet dans l'application (m\u00eames parcelles) ; rien n'a \u00e9t\u00e9 modifi\u00e9.",
    en = "Recreate the project in the application (same parcels); nothing was modified."
  ),
  mcp_act_suivre = list(
    fr = "Appeler etat_calcul pour suivre le calcul (statut, progression, journal).",
    en = "Call etat_calcul to follow the computation (status, progress, log)."
  ),
  mcp_act_calculer = list(
    fr = "Proposer \u00e0 l'utilisateur de lancer le calcul (lancer_calcul) avant de r\u00e9essayer.",
    en = "Offer the user to start the computation (lancer_calcul) before retrying."
  ),
  mcp_act_fichier = list(
    fr = "Dire \u00e0 l'utilisateur ce qui cloche dans le fichier et lui demander un fichier corrig\u00e9.",
    en = "Tell the user what is wrong with the file and ask for a corrected one."
  ),
  mcp_act_reessayer = list(
    fr = "Proposer de r\u00e9essayer plus tard (service externe injoignable) ; le projet est intact.",
    en = "Offer to retry later (external service unreachable); the project is intact."
  ),
  mcp_act_signaler = list(
    fr = "Dire l'erreur \u00e0 l'utilisateur telle quelle et lui demander comment poursuivre.",
    en = "Report the error to the user as is and ask how to proceed."
  ),
  mcp_act_confirmer = list(
    fr = "Lire l'aper\u00e7u \u00e0 l'utilisateur et lui demander de confirmer ; seulement s'il confirme, rappeler le m\u00eame outil avec les m\u00eames param\u00e8tres et ce jeton, avant expire_a.",
    en = "Read the preview to the user and ask them to confirm; only if they do, call the same tool again with the same parameters and this token, before expire_a."
  ),
  mcp_act_redemander = list(
    fr = "Rappeler l'outil sans jeton pour un nouvel aper\u00e7u, le lire \u00e0 l'utilisateur, puis confirmer avec le nouveau jeton.",
    en = "Call the tool again without a token for a new preview, read it to the user, then confirm with the new token."
  ),

  # --- Lancement encha\u00een\u00e9 (pipeline "Tout calculer") ------------------
  pipeline_button = list(
    fr = "Tout calculer",
    en = "Run everything"
  ),
  # Titre du BLOC de la sidebar, distinct du libelle du bouton qu'il contient.
  # L'entete repetait "Tout calculer" a l'identique du bouton juste dessous ;
  # le bloc nomme ce qu'il regroupe (les actions lancables), le bouton nomme
  # l'action. Cle propre plutot que reemploi de `action_plan_actions_title`
  # (meme texte FR, autre onglet, autre cycle de vie).
  pipeline_section_title = list(
    fr = "Tableau des actions",
    en = "Action board"
  ),
  # Toast persistant pendant toute la chaine - retire par `.cloturer()`.
  pipeline_running_toast = list(
    fr = "Tous les calculs en cours...",
    en = "All computations running..."
  ),
  pipeline_title = list(
    fr = "Lancer tous les calculs",
    en = "Run every computation"
  ),
  pipeline_help = list(
    fr = "Les moteurs s'ex\u00e9cutent les uns apr\u00e8s les autres, puis les g\u00e9n\u00e9rations IA. Une \u00e9tape en \u00e9chec n'interrompt pas la cha\u00eene : le rapport final indique ce qui a r\u00e9ussi, \u00e9chou\u00e9 ou \u00e9t\u00e9 saut\u00e9.",
    en = "Engines run one after another, then the AI generations. A failing step does not stop the chain: the final report lists what succeeded, failed or was skipped."
  ),
  pipeline_duration_warning = list(
    fr = "Un lancement complet peut durer plusieurs heures. Laissez l'onglet ouvert.",
    en = "A full run can take several hours. Keep the tab open."
  ),
  pipeline_selection_warning = list(
    fr = "Pendant \u00ab Tout calculer \u00bb, la s\u00e9lection des parcelles est bloqu\u00e9e.",
    en = "While \"Run everything\" is running, parcel selection is blocked."
  ),
  pipeline_scope = list(
    fr = "\u00c9tapes \u00e0 ex\u00e9cuter",
    en = "Steps to run"
  ),
  pipeline_profil = list(
    fr = "Profil de l'analyste (perspectives IA)",
    en = "Analyst profile (AI perspectives)"
  ),
  pipeline_run = list(
    fr = "Lancer la cha\u00eene",
    en = "Start the chain"
  ),
  pipeline_cancel = list(
    fr = "Arr\u00eater la cha\u00eene",
    en = "Stop the chain"
  ),
  pipeline_running_fmt = list(
    fr = "\u00c9tape %d/%d : %s",
    en = "Step %d/%d: %s"
  ),
  pipeline_no_project = list(
    fr = "Chargez un projet avant de lancer les calculs.",
    en = "Load a project before starting the computations."
  ),
  pipeline_projet_change = list(
    fr = "Lancement encha\u00een\u00e9 arr\u00eat\u00e9 : un autre projet a \u00e9t\u00e9 ouvert. Les \u00e9tapes d\u00e9j\u00e0 faites sont conserv\u00e9es.",
    en = "Chained run stopped: another project was opened. Steps already done are kept."
  ),
  pipeline_no_step = list(
    fr = "S\u00e9lectionnez au moins une \u00e9tape.",
    en = "Select at least one step."
  ),
  pipeline_report_title = list(
    fr = "Rapport du lancement",
    en = "Run report"
  ),
  pipeline_report_summary_fmt = list(
    fr = "%d r\u00e9ussie(s), %d en \u00e9chec, %d saut\u00e9e(s) \u2014 dur\u00e9e totale %s",
    en = "%d succeeded, %d failed, %d skipped \u2014 total duration %s"
  ),
  pipeline_col_step = list(fr = "\u00c9tape", en = "Step"),
  pipeline_col_status = list(fr = "R\u00e9sultat", en = "Outcome"),
  pipeline_col_duration = list(fr = "Dur\u00e9e", en = "Duration"),
  pipeline_col_detail = list(fr = "D\u00e9tail", en = "Detail"),
  pipeline_status_ok = list(fr = "R\u00e9ussie", en = "Succeeded"),
  pipeline_status_error = list(fr = "\u00c9chec", en = "Failed"),
  pipeline_status_skipped = list(fr = "Saut\u00e9e", en = "Skipped"),
  pipeline_status_cancelled = list(fr = "Annul\u00e9e", en = "Cancelled"),
  pipeline_status_running = list(fr = "En cours", en = "Running"),
  pipeline_status_pending = list(fr = "En attente", en = "Pending"),
  pipeline_done = list(
    fr = "Lancement termin\u00e9",
    en = "Run finished"
  ),
  pipeline_cancelled_notice = list(
    fr = "Cha\u00eene arr\u00eat\u00e9e. Les \u00e9tapes en cours ou \u00e0 venir sont annul\u00e9es.",
    en = "Chain stopped. Running and upcoming steps are cancelled."
  ),
  pipeline_step_indicateurs = list(
    fr = "Indicateurs",
    en = "Indicators"
  ),
  pipeline_b5_sans_nuage = list(
    fr = "B5 non calculable : pas de nuage de points",
    en = "B5 not computable: no point cloud"
  ),
  pipeline_ind_indicateur_un = list(fr = "%d indicateur", en = "%d indicator"),
  pipeline_ind_indicateur_n = list(fr = "%d indicateurs", en = "%d indicators"),
  pipeline_ind_famille_un = list(fr = "%d famille", en = "%d family"),
  pipeline_ind_famille_n = list(fr = "%d familles", en = "%d families"),
  pipeline_step_accessibilite_correction = list(
    fr = "Terrain accessible \u2014 correction LiDAR du r\u00e9seau",
    en = "Accessible terrain \u2014 LiDAR network correction"
  ),
  pipeline_step_accessibilite = list(
    fr = "Terrain accessible",
    en = "Accessible terrain"
  ),
  pipeline_step_desserte = list(
    fr = "Desserte foresti\u00e8re",
    en = "Forest road network"
  ),
  pipeline_step_desserte_typage = list(
    fr = "Desserte \u2014 typage du r\u00e9seau",
    en = "Forest roads \u2014 network typing"
  ),
  pipeline_step_desserte_integrite = list(
    fr = "Desserte \u2014 contr\u00f4le d'int\u00e9grit\u00e9",
    en = "Forest roads \u2014 integrity check"
  ),
  pipeline_step_regen_annees = list(
    fr = "reG\u00e9n\u00e9ration \u2014 ann\u00e9es moyenne / canicule (E-OBS)",
    en = "Regeneration \u2014 average / heatwave years (E-OBS)"
  ),
  pipeline_step_regen_eobs_rr = list(
    fr = "reG\u00e9n\u00e9ration \u2014 pr\u00e9cipitations E-OBS",
    en = "Regeneration \u2014 E-OBS precipitation"
  ),
  pipeline_step_regen_eobs_tg = list(
    fr = "reG\u00e9n\u00e9ration \u2014 temp\u00e9rature moyenne E-OBS",
    en = "Regeneration \u2014 E-OBS mean temperature"
  ),
  pipeline_gel_sans_meteo = list(
    fr = "Serveur m\u00e9t\u00e9o indisponible : gel non calcul\u00e9, \u00e0 relancer",
    en = "Weather server unavailable: frost not computed, run again"
  ),
  pipeline_gel_vide = list(
    fr = "Gel non calcul\u00e9, \u00e0 relancer",
    en = "Frost not computed, run again"
  ),
  pipeline_bilan_vide = list(
    fr = "Donn\u00e9es m\u00e9t\u00e9o indisponibles : bilan hydrique non calcul\u00e9, \u00e0 relancer",
    en = "Weather data unavailable: water balance not computed, run again"
  ),
  pipeline_climat_vide = list(
    fr = "Carte climatique non calcul\u00e9e en entier, \u00e0 relancer",
    en = "Climate map not fully computed, run again"
  ),
  pipeline_step_regen_gel = list(
    fr = "reG\u00e9n\u00e9ration \u2014 risque de gel tardif (R7)",
    en = "Regeneration \u2014 late frost risk (R7)"
  ),
  pipeline_step_regeneration = list(
    fr = "reG\u00e9n\u00e9ration",
    en = "Regeneration"
  ),
  pipeline_step_regen_climat = list(
    fr = "reG\u00e9n\u00e9ration \u2014 contexte climatique (E-OBS, CHELSA, SAFRAN)",
    en = "Regeneration \u2014 climate context (E-OBS, CHELSA, SAFRAN)"
  ),
  pipeline_step_sante_zone = list(
    fr = "Sant\u00e9 \u2014 cr\u00e9ation des zones de suivi",
    en = "Health \u2014 monitoring zones creation"
  ),
  pipeline_step_sante_fast = list(
    fr = "Sant\u00e9 \u2014 FAST",
    en = "Health \u2014 FAST"
  ),
  pipeline_step_sante_fordead = list(
    fr = "Sant\u00e9 \u2014 FORDEAD",
    en = "Health \u2014 FORDEAD"
  ),
  # Arret RECONFORT (c\u0153ur >= 0.196.0). DEUX moments distincts : " arret
  # demande " au clic - le worker termine son etape en cours - puis " arrete "
  # a l'arrivee de l'evenement ou du resultat. Les confondre reproduirait en
  # plus discret le bouton menteur que ce correctif supprime.
  monitoring_reconfort_run_cancel_requested = list(
    fr = "Arr\u00eat demand\u00e9. RECONFORT termine l'\u00e9tape en cours puis s'arr\u00eate : l'arr\u00eat est pris en compte aux fronti\u00e8res d'\u00e9tape (avec le moteur natif, entre deux blocs de la carte ; avec IOTA\u00b2, apr\u00e8s la classification en cours, qui peut durer plusieurs dizaines de minutes). Ce qui a d\u00e9j\u00e0 \u00e9t\u00e9 produit (sc\u00e8nes ing\u00e9r\u00e9es, sorties) est conserv\u00e9 et relu par une relance.",
    en = "Stop requested. RECONFORT finishes the current step then exits: the stop is honoured at step boundaries (native engine: between map blocks; IOTA\u00b2: after the running classification, which can take tens of minutes). Whatever was already produced (ingested scenes, outputs) is kept and re-read on a relaunch."
  ),
  erreur_journal_prefixe = list(
    fr = "Journal\u00a0:",
    en = "Log:"
  ),
  monitoring_reconfort_verrou = list(
    fr = "Un calcul RECONFORT tourne encore sur ce projet\u00a0: attendez sa fin ou arr\u00eatez-le.",
    en = "A RECONFORT run is still running on this project: wait for it to finish or stop it."
  ),
  monitoring_fordead_verrou = list(
    fr = "Un calcul FORDEAD tourne encore sur ce projet\u00a0: attendez sa fin ou arr\u00eatez-le.",
    en = "A FORDEAD run is still running on this project: wait for it to finish or stop it."
  ),
  monitoring_moteur_arreter = list(
    fr = "Arr\u00eater ce calcul",
    en = "Stop this run"
  ),
  monitoring_moteur_arrete = list(
    fr = "Calcul arr\u00eat\u00e9 : le processus a \u00e9t\u00e9 tu\u00e9, vous pouvez relancer.",
    en = "Run stopped: the process was killed, you can relaunch."
  ),
  monitoring_reconfort_cancelled = list(
    fr = "RECONFORT arr\u00eat\u00e9 apr\u00e8s l'\u00e9tape \u00ab {label} \u00bb. Les sorties de cette \u00e9tape et des pr\u00e9c\u00e9dentes sont conserv\u00e9es.",
    en = "RECONFORT stopped after the \u201c{label}\u201d step. That step's outputs and the earlier ones are kept."
  ),
  pipeline_step_sante_reconfort = list(
    fr = "Sant\u00e9 \u2014 RECONFORT",
    en = "Health \u2014 RECONFORT"
  ),
  pipeline_step_ia_synthese = list(
    fr = "Perspective IA (synth\u00e8se + 12 familles)",
    en = "AI perspective (synthesis + 12 families)"
  ),
  pipeline_step_ia_plan = list(
    fr = "Plan d'actions IA",
    en = "AI action plan"
  ),
  pipeline_skip_no_engine = list(
    fr = "Aucun moteur s\u00e9lectionn\u00e9 dans l'onglet.",
    en = "No engine selected in the tab."
  ),
  pipeline_skip_no_zone = list(
    fr = "Aucune zone de suivi enregistr\u00e9e pour ce projet.",
    en = "No monitoring zone registered for this project."
  ),
  pipeline_skip_no_indicators = list(
    fr = "Indicateurs non calcul\u00e9s.",
    en = "Indicators not computed."
  ),
  pipeline_regen_annees_defaut = list(
    fr = "Ann\u00e9es non d\u00e9tect\u00e9es : lanc\u00e9 sur %s (moyenne) et %s (canicule), valeurs des champs.",
    en = "Years not detected: run on %s (average) and %s (heatwave), the form's values."
  ),
  pipeline_skip_zones_a_jour = list(
    fr = "Zones de suivi d\u00e9j\u00e0 \u00e0 jour : les recr\u00e9er changerait leurs identifiants et invaliderait les caches.",
    en = "Monitoring zones already up to date: recreating them would change their ids and invalidate the caches."
  ),
  pipeline_skip_integrite_a_jour = list(
    fr = "D\u00e9j\u00e0 \u00e0 jour : le r\u00e9seau n'a pas chang\u00e9 depuis le dernier contr\u00f4le.",
    en = "Already up to date: the network has not changed since the last check."
  ),
  pipeline_skip_etape_a_jour = list(
    fr = "D\u00e9j\u00e0 \u00e0 jour (calcul du %s) : m\u00eames entr\u00e9es, r\u00e9sultat conserv\u00e9.",
    en = "Already up to date (computed %s): same inputs, result kept."
  ),
  pipeline_forcer = list(
    fr = "Forcer le recalcul des \u00e9tapes coch\u00e9es",
    en = "Force recomputing the ticked steps"
  ),
  pipeline_scope_aide = list(
    fr = "D\u00e9cochez les \u00e9tapes \u00e0 ne pas refaire : seules les \u00e9tapes coch\u00e9es sont lanc\u00e9es, et \u00ab Forcer le recalcul des \u00e9tapes coch\u00e9es \u00bb ne s'applique qu'\u00e0 elles.",
    en = "Untick the steps you do not want to redo: only the ticked steps run, and \u201cForce recomputing the ticked steps\u201d applies to them only."
  ),
  pipeline_indicateurs_seuls = list(
    fr = "Indicateurs seulement",
    en = "Indicators only"
  ),
  pipeline_chemin_recalcul = list(
    fr = "\u00ab %s \u00bb \u203a ne cocher que \u00ab %s \u00bb \u203a \u00ab %s \u00bb (ou le raccourci \u00ab %s \u00bb)",
    en = "\u201c%s\u201d \u203a tick only \u201c%s\u201d \u203a \u201c%s\u201d (or the \u201c%s\u201d shortcut)"
  ),
  desserte_typage_rien_a_typer = list(
    fr = "Aucune route nouvelle \u00e0 typer : le r\u00e9seau existant dessert d\u00e9j\u00e0 toutes les parcelles.",
    en = "No new road to type: the existing network already serves every parcel."
  ),
  tuiles_en_echec = list(
    fr = "Couche IGN incompl\u00e8te : des tuiles n'ont pas pu \u00eatre t\u00e9l\u00e9charg\u00e9es, le r\u00e9seau peut manquer sur une partie de l'emprise.",
    en = "Incomplete IGN layer: some tiles could not be downloaded, the network may be missing over part of the extent."
  ),
  pipeline_skip_not_started = list(
    fr = "Le lancement a \u00e9t\u00e9 refus\u00e9 par l'onglet (pr\u00e9requis manquant).",
    en = "The tab declined to start (missing prerequisite)."
  ),
  pipeline_skip_busy = list(
    fr = "Moteur d\u00e9j\u00e0 en cours d'ex\u00e9cution.",
    en = "Engine already running."
  ),
  pipeline_skip_desserte_ko = list(
    fr = "Desserte indisponible : l'\u00e9tape pr\u00e9c\u00e9dente a \u00e9chou\u00e9.",
    en = "Road network unavailable: the previous step failed."
  ),
  # --- Suivi sanitaire : onglet Evenements (mission 362) ---
  evt_onglet = list(
    fr = "\u00c9v\u00e9nements",
    en = "Events"
  ),
  evt_calculer = list(
    fr = "Calculer",
    en = "Compute"
  ),
  evt_calculer_aide = list(
    fr = "La carte est aussi calcul\u00e9e par \u00ab Tout calculer \u00bb. Un premier calcul t\u00e9l\u00e9charge environ un gigaoctet d'images radar et peut durer plus de vingt minutes ; les images radar ne sont pas conserv\u00e9es d'un jour \u00e0 l'autre.",
    en = "The map is also computed by \"Run everything\". A first run downloads about one gigabyte of radar images and can take more than twenty minutes; radar images are not kept from one day to the next."
  ),
  evt_sans_carte = list(
    fr = "Pas encore de carte des \u00e9v\u00e9nements : lancez \u00ab Calculer \u00bb ou \u00ab Tout calculer \u00bb.",
    en = "No event map yet: run \"Compute\" or \"Run everything\"."
  ),
  evt_paquet_absent = list(
    fr = "Carte des \u00e9v\u00e9nements non calcul\u00e9e : paquet absent ou trop ancien \u2014 %s.",
    en = "Event map not computed: missing or outdated package \u2014 %s."
  ),
  evt_sans_emprise = list(
    fr = "Carte des \u00e9v\u00e9nements non calcul\u00e9e : le projet n'a pas de parcelles.",
    en = "Event map not computed: the project has no parcels."
  ),
  evt_modele_absent = list(
    fr = "Carte des \u00e9v\u00e9nements non calcul\u00e9e : le mod\u00e8le des essences n'est pas encore diffus\u00e9 (ou n'a pas pu \u00eatre t\u00e9l\u00e9charg\u00e9).",
    en = "Event map not computed: the tree species model is not released yet (or could not be downloaded)."
  ),
  evt_sans_foret = list(
    fr = "Aucune for\u00eat de la BD For\u00eat sur l'emprise : pas de carte des \u00e9v\u00e9nements.",
    en = "No BD For\u00eat forest over the area: no event map."
  ),
  evt_publication = list(
    fr = "La nouvelle carte n'a pas pu \u00eatre enregistr\u00e9e ; l'ancienne est conserv\u00e9e.",
    en = "The new map could not be saved; the previous one is kept."
  ),
  evt_calcule = list(
    fr = "Carte des \u00e9v\u00e9nements calcul\u00e9e.",
    en = "Event map computed."
  ),
  evt_arrete = list(
    fr = "Calcul de la carte arr\u00eat\u00e9 ; l'ancienne carte est conserv\u00e9e.",
    en = "Map computation stopped; the previous map is kept."
  ),
  evt_arreter = list(
    fr = "Arr\u00eater",
    en = "Stop"
  ),
  evt_en_cours = list(
    fr = "Calcul en cours depuis %s",
    en = "Running for %s"
  ),
  evt_etape = list(
    fr = "\u00c9tape : %s (depuis %s)",
    en = "Step: %s (for %s)"
  ),
  evt_autre_projet = list(
    fr = "Le calcul en cours porte sur un autre projet.",
    en = "The running computation belongs to another project."
  ),
  evt_calculee_le = list(
    fr = "Carte calcul\u00e9e le %s.",
    en = "Map computed on %s."
  ),
  evt_bascule = list(
    fr = "Le radar Sentinel-1 a chang\u00e9 de satellite le %s : %d zone(s) vue(s) au radar depuis cette date sont \u00e0 prendre avec plus de prudence.",
    en = "The Sentinel-1 radar changed satellite on %s: treat the %d radar zone(s) dated since then with more caution."
  ),
  evt_etape_modele = list(
    fr = "mod\u00e8le des essences",
    en = "tree species model"
  ),
  evt_etape_radar = list(
    fr = "images et coupes radar",
    en = "radar images and cuts"
  ),
  evt_etape_bdforet = list(
    fr = "BD For\u00eat",
    en = "BD For\u00eat"
  ),
  evt_etape_voisinage = list(
    fr = "for\u00eats du voisinage",
    en = "surrounding forests"
  ),
  evt_etape_signatures = list(
    fr = "signatures AlphaEarth",
    en = "AlphaEarth signatures"
  ),
  evt_etape_essences = list(
    fr = "carte des essences",
    en = "tree species map"
  ),
  evt_etape_feux = list(
    fr = "feux connus (EFFIS)",
    en = "known fires (EFFIS)"
  ),
  evt_etape_evenements = list(
    fr = "croisement des \u00e9v\u00e9nements",
    en = "event crossing"
  ),
  evt_src_signatures = list(
    fr = "Signatures AlphaEarth",
    en = "AlphaEarth signatures"
  ),
  evt_src_sentinel2 = list(
    fr = "Images Sentinel-2",
    en = "Sentinel-2 images"
  ),
  evt_src_bdforet = list(
    fr = "BD For\u00eat",
    en = "BD For\u00eat"
  ),
  evt_src_voisinage = list(
    fr = "For\u00eats du voisinage",
    en = "Surrounding forests"
  ),
  evt_src_feux = list(
    fr = "Feux connus (EFFIS)",
    en = "Known fires (EFFIS)"
  ),
  evt_src_radar = list(
    fr = "Radar",
    en = "Radar"
  ),
  evt_src_icd = list(
    fr = "D\u00e9p\u00e9rissement (ICD)",
    en = "Dieback (ICD)"
  ),
  evt_code_non_fourni = list(
    fr = "source absente.",
    en = "source missing."
  ),
  evt_code_panne = list(
    fr = "source en \u00e9chec.",
    en = "source failed."
  ),
  evt_code_illisible = list(
    fr = "fichier illisible.",
    en = "unreadable file."
  ),
  evt_code_ecartee = list(
    fr = "source \u00e9cart\u00e9e du croisement.",
    en = "source left out of the crossing."
  ),
  evt_code_anciens = list(
    fr = "service en panne, derni\u00e8re lecture reprise : les feux d\u00e9clar\u00e9s depuis cette date ne sont pas vus.",
    en = "service down, last reading reused: fires reported since that date are not seen."
  ),
  evt_code_sans_foret = list(
    fr = "aucune for\u00eat.",
    en = "no forest."
  ),
  evt_sans_signatures = list(
    fr = "",
    en = ""
  ),
  evt_sans_bdforet = list(
    fr = "Pas de masque for\u00eat : des pixels hors for\u00eat re\u00e7oivent une essence, et les essences sont moins s\u00fbres.",
    en = "No forest mask: non-forest pixels get a species, and species are less reliable."
  ),
  evt_sans_voisinage = list(
    fr = "Essences moins s\u00fbres.",
    en = "Species are less reliable."
  ),
  evt_sans_feux = list(
    fr = "Sans les feux connus, un feu peut \u00eatre pris pour une coupe.",
    en = "Without known fires, a fire can be mistaken for a cut."
  ),
  evt_sans_radar = list(
    fr = "Des coupes rases manquent ou restent \u00ab coupe probable \u00bb.",
    en = "Some clear-cuts are missing or remain \"probable cut\"."
  ),
  evt_sans_icd = list(
    fr = "Le d\u00e9p\u00e9rissement n'est pas signal\u00e9.",
    en = "Dieback is not reported."
  ),
  pipeline_step_sante_evenements = list(
    fr = "Carte des \u00e9v\u00e9nements",
    en = "Event map"
  ),
  evt_sans_sentinel2 = list(
    fr = "Carte des \u00e9v\u00e9nements non calcul\u00e9e : aucune image Sentinel-2 en cache. Lancez d'abord la veille sanitaire rapide.",
    en = "Event map not computed: no Sentinel-2 image in cache. Run the rapid health monitoring first."
  ),
  evt_parcourir = list(
    fr = "Parcourir",
    en = "Browse"
  ),
  evt_aucun_fichier = list(
    fr = "Aucun fichier",
    en = "No file"
  ),
  evt_verrou = list(
    fr = "Un calcul de la carte des \u00e9v\u00e9nements tourne encore sur ce projet : attendez sa fin ou arr\u00eatez-le.",
    en = "An event map computation is still running on this project: wait for it to finish or stop it."
  ),
  evt_pipeline_en_cours = list(
    fr = "\u00ab Tout calculer \u00bb est en cours : la carte des \u00e9v\u00e9nements sera calcul\u00e9e \u00e0 son tour.",
    en = "\"Run everything\" is running: the event map will be computed in its turn."
  ),
  evt_moteur_sante = list(
    fr = "Un moteur de suivi sanitaire tourne sur ce projet : attendez sa fin.",
    en = "A health monitoring engine is running on this project: wait for it to finish."
  ),
  evt_attributions = list(
    fr = "Sources et licences :",
    en = "Sources and licences:"
  ),
  evt_code_sufosat = list(
    fr = "\u00e9cart\u00e9 (coupes retir\u00e9es avec SUFOSAT). Relancez le calcul de l'ICD, puis \u00ab Calculer \u00bb.",
    en = "left out (clear-cuts removed with SUFOSAT). Run the ICD again, then \"Compute\"."
  ),
  evt_rien_sans_icd = list(
    fr = "Coupe et feu : rien signal\u00e9 ; d\u00e9p\u00e9rissement non suivi",
    en = "Cuts and fire: nothing reported; dieback not monitored"
  ),
  evt_sans_projet = list(
    fr = "Ouvrez d'abord un projet, puis calculez sa carte des \u00e9v\u00e9nements.",
    en = "Open a project first, then compute its event map."
  ),
  evt_couche_lbl = list(
    fr = "Carte affich\u00e9e",
    en = "Displayed map"
  ),
  evt_couche_evenements = list(
    fr = "\u00c9v\u00e9nements",
    en = "Events"
  ),
  evt_couche_essences = list(
    fr = "Essences",
    en = "Species"
  ),
  evt_opacite = list(
    fr = "Opacit\u00e9",
    en = "Opacity"
  ),
  evt_exporter = list(
    fr = "T\u00e9l\u00e9charger les fichiers",
    en = "Download the files"
  ),
  evt_clic_aide = list(
    fr = "Cliquez sur la carte pour lire l'essence, l'\u00e9v\u00e9nement et ses dates.",
    en = "Click the map to read the species, the event and its dates."
  ),
  evt_essence = list(
    fr = "Essence",
    en = "Species"
  ),
  evt_essence_inconnue = list(
    fr = "Essence inconnue",
    en = "Unknown species"
  ),
  evt_evenement = list(
    fr = "\u00c9v\u00e9nement",
    en = "Event"
  ),
  evt_date_debut = list(
    fr = "Date de d\u00e9but",
    en = "Start date"
  ),
  evt_date_fin = list(
    fr = "Date de fin",
    en = "End date"
  ),
  evt_non_verifie = list(
    fr = "Carte issue de la t\u00e9l\u00e9d\u00e9tection : rien n'a \u00e9t\u00e9 v\u00e9rifi\u00e9 sur le terrain.",
    en = "Remote sensing map: nothing has been checked in the field."
  ),
  evt_reserves = list(
    fr = "\u00ab Coupe probable \u00bb et \u00ab \u00e0 v\u00e9rifier \u00bb ne sont pas compt\u00e9es avec les coupes rases. \u00ab D\u00e9p\u00e9rissement non suivi \u00bb ne veut pas dire \u00ab rien signal\u00e9 \u00bb.",
    en = "\u201cProbable cut\u201d and \u201cto be checked\u201d are not counted with clear cuts. \u201cDieback not monitored\u201d does not mean \u201cnothing reported\u201d."
  ),
  coupes_defaut_nsar = list(
    fr = "La source par d\u00e9faut est d\u00e9sormais nemetonsar (SUFOSAT ne couvre pas 2026).",
    en = "The default source is now nemetonsar (SUFOSAT does not cover 2026)."
  ),
  coupes_feux_connus_au = list(
    fr = "EFFIS indisponible : feux connus au %s.",
    en = "EFFIS unavailable: fires known on %s."
  ),
  icd_coupes_malgre_decoche = list(
    fr = "Les coupes de nemetonsar sont retir\u00e9es de l'ICD, m\u00eame avec \u00ab Activer les coupes rases dans T3 \u00bb d\u00e9coch\u00e9e.",
    en = "The nemetonsar cuts are removed from the ICD even with 'Enable clear-cuts in T3' unchecked."
  ),
  coupes_section = list(
    fr = "Coupes (T3 et ICD)",
    en = "Clear-cuts (T3 and ICD)"
  ),
  coupes_hint = list(
    fr = "D\u00e9tection des coupes rases par radar Sentinel-1. T3 est invers\u00e9 : plus de coupe = score plus bas.",
    en = "Clear-cut detection from Sentinel-1 radar. T3 is inverted: more cutting = lower score."
  ),
  coupes_enable_hint = list(
    fr = "D\u00e9coch\u00e9e : T3 n'est pas calcul\u00e9. Avec SUFOSAT, l'ICD ne retire alors plus les coupes ; avec nemetonsar, il les retire toujours.",
    en = "Unchecked: T3 is not computed. With SUFOSAT the ICD then no longer removes cuts; with nemetonsar it still does."
  ),
  coupes_feux_non_retires = list(
    fr = "Feux non retir\u00e9s (EFFIS indisponible) : relancez le calcul.",
    en = "Fires not removed (EFFIS unavailable): run the computation again."
  ),
  t3_a_refaire = list(
    fr = "\u00c0 refaire : ces valeurs ne tiennent pas compte des coupes de nemetonsar. Relancez le calcul.",
    en = "To redo: these values do not use the nemetonsar cuts. Run the computation again."
  ),
  coupes_dates_ameliorees = list(
    fr = "\u00c0 refaire : dates de coupe am\u00e9lior\u00e9es (nemetonsar mis \u00e0 jour). Relancez le calcul.",
    en = "To redo: improved cut dates (nemetonsar was updated). Run the computation again."
  ),
  icd_a_refaire = list(
    fr = "\u00c0 refaire : cet ICD ne retire pas les coupes de nemetonsar. Relancez l'ICD.",
    en = "To redo: this ICD does not remove the nemetonsar cuts. Run the ICD again."
  ),
  coupes_source = list(
    fr = "Source des coupes",
    en = "Clear-cut source"
  ),
  coupes_source_feu = list(
    fr = "nemetonsar commence en 2019 ; le premier calcul prend quelques minutes par projet, avec t\u00e9l\u00e9chargement. Les objets br\u00fbl\u00e9s \u00e0 75 % ou plus d'apr\u00e8s EFFIS (ann\u00e9e de la d\u00e9tection ou pr\u00e9c\u00e9dente) ne sont pas compt\u00e9s comme coupes, comme dans SUFOSAT ; un objet br\u00fbl\u00e9 l'est aussi quand l'ann\u00e9e la plus repr\u00e9sent\u00e9e parmi ses pixels est celle du feu ou la suivante, m\u00eame si sa date m\u00e9diane la pr\u00e9c\u00e8de (\u00e9cart \u00e0 la r\u00e8gle de nemetonsar). EFFIS ne recense que les feux d'une certaine taille : un petit feu peut encore passer pour une coupe. Une surface br\u00fbl\u00e9e non compt\u00e9e comme coupe reste dans l'ICD, o\u00f9 elle peut ressortir comme fortement d\u00e9color\u00e9e.",
    en = "nemetonsar starts in 2019; the first run takes a few minutes per project, with downloads. Objects burnt over 75% or more according to EFFIS (detection year or the year before) are not counted as clear-cuts, as in SUFOSAT; a burnt object is also left out when the most frequent year among its pixels is the fire year or the next one, even if its median date is earlier (a departure from the nemetonsar rule). EFFIS only records fires above a certain size: a small fire may still pass for a clear-cut. A burnt area not counted as a cut stays in the ICD, where it may show as strongly discoloured."
  ),
  evt_attr_coupes_icd = list(
    fr = "D\u00e9p\u00e9rissement (ICD) : coupes retir\u00e9es d'apr\u00e8s %s",
    en = "Dieback (ICD): clear-cuts removed using %s"
  ),
  coupes_source_sufosat = list(
    fr = "SUFOSAT \u2014 CC BY-NC 4.0",
    en = "SUFOSAT \u2014 CC BY-NC 4.0"
  ),
  t3_coupes_source = list(
    fr = "Source des coupes : %s",
    en = "Clear-cut source: %s"
  ),
  icd_coupes_source = list(
    fr = "Coupes retir\u00e9es d'apr\u00e8s : %s",
    en = "Clear-cuts removed using: %s"
  ),
  evt_onglet_carte = list(fr = "Carte", en = "Map"),
  evt_onglet_tableau = list(fr = "Tableau", en = "Table"),
  evt_licence_sufosat = list(
    fr = "SUFOSAT, CC BY-NC 4.0 : usage non commercial",
    en = "SUFOSAT, CC BY-NC 4.0: non-commercial use only"
  ),
  evt_tableau_titre = list(
    fr = "Surfaces dans les UGF (ha)",
    en = "Areas within management units (ha)"
  ),
  evt_tableau_vide = list(
    fr = "Aucune surface de la carte dans les UGF du projet.",
    en = "No map area within the project's management units."
  ),
  evt_total = list(
    fr = "Total",
    en = "Total"
  ),
  evt_hors_carte = list(
    fr = "%s ha de vos UGF ne sont pas couverts par cette carte (hors emprise ou hors for\u00eat).",
    en = "%s ha of your management units are not covered by this map (outside its extent or outside forest)."
  ),
  evt_reduit = list(
    fr = "Affichage r\u00e9duit \u00e0 des pixels de %s m ; les surfaces et le clic gardent la r\u00e9solution d'origine.",
    en = "Display reduced to %s m pixels; areas and clicks keep the original resolution."
  ),
  evt_affichage_impossible = list(
    fr = "La carte est trop grande pour \u00eatre affich\u00e9e ; le tableau des surfaces reste disponible.",
    en = "The map is too large to be displayed; the area table remains available."
  ),
  evt_source_coupes = list(
    fr = "Sans zones_radar.csv, la source des coupes rases n'est pas connue : elle peut comprendre SUFOSAT (CC BY-NC 4.0, usage non commercial).",
    en = "Without zones_radar.csv, the source of the clear cuts is unknown: it may include SUFOSAT (CC BY-NC 4.0, non-commercial use only)."
  ),
  # --- ICD : indicateur composite de decoloration (spec 071) ---
  icd_onglet = list(
    fr = "ICD",
    en = "ICD"
  ),
  icd_onglet_info = list(
    fr = "Indicateur composite de d\u00e9coloration du feuillage (Sentinel-2, 5 indices)",
    en = "Composite foliage discoloration indicator (Sentinel-2, 5 indices)"
  ),
  icd_subtab_carte = list(
    fr = "Carte ICD",
    en = "ICD map"
  ),
  icd_mode_help = list(
    fr = "Suivi de la d\u00e9coloration anormale du feuillage : cinq indices spectraux combin\u00e9s en un indicateur par pixel, pour ch\u00eane, h\u00eatre, sapin/\u00e9pic\u00e9a et douglas purs. Compl\u00e8te FAST, sans le remplacer.",
    en = "Monitoring of abnormal foliage discoloration: five spectral indices combined into one indicator per pixel, for pure oak, beech, fir/spruce and Douglas stands. Complements FAST, does not replace it."
  ),
  icd_lancer_btn = list(
    fr = "Calculer l'ICD",
    en = "Compute the ICD"
  ),
  icd_en_cours = list(
    fr = "Calcul de l'ICD en cours",
    en = "ICD computation running"
  ),
  icd_starting = list(
    fr = "D\u00e9marrage du calcul de l'ICD\u2026",
    en = "Starting the ICD computation\u2026"
  ),
  icd_phase_scenes = list(
    fr = "Images Sentinel-2 {n}/{total}",
    en = "Sentinel-2 scenes {n}/{total}"
  ),
  icd_phase_composites = list(
    fr = "Composites mensuels {n}/{total}",
    en = "Monthly composites {n}/{total}"
  ),
  icd_phase_anomalies = list(
    fr = "Anomalies standardis\u00e9es et ICD",
    en = "Standardised anomalies and ICD"
  ),
  icd_phase_annuel = list(
    fr = "Classe et niveau de l'ann\u00e9e {annee}",
    en = "Class and level of year {annee}"
  ),
  icd_phase_alertes = list(
    fr = "Enregistrement des alertes",
    en = "Writing alerts"
  ),
  icd_complete = list(
    fr = "ICD calcul\u00e9 : %d pixels avec ICD, en %s.",
    en = "ICD computed: %d pixels with ICD, in %s."
  ),
  icd_cancelled = list(
    fr = "Calcul de l'ICD arr\u00eat\u00e9. Ce qui est d\u00e9j\u00e0 \u00e9crit reste valide.",
    en = "ICD computation stopped. What is already written stays valid."
  ),
  icd_arret_demande = list(
    fr = "Arr\u00eat demand\u00e9 : le calcul s'arr\u00eate avant la prochaine sc\u00e8ne ou le prochain mois.",
    en = "Stop requested: the computation stops before the next scene or month."
  ),
  icd_error = list(
    fr = "Erreur lors du calcul de l'ICD",
    en = "Error during the ICD computation"
  ),
  icd_bdforet_absente = list(
    fr = "L'ICD a besoin de la BD For\u00eat V2 du projet (les essences) : calculez d'abord les indicateurs du projet.",
    en = "The ICD needs the project's BD For\u00eat V2 (species): compute the project indicators first."
  ),
  icd_poids_refuses = list(
    fr = "Poids de l'ICD refus\u00e9s :",
    en = "ICD weights refused:"
  ),
  icd_poids_ou = list(
    fr = "Les poids de la formule se r\u00e8glent dans Param\u00e8tres, onglet Sources & param\u00e8tres.",
    en = "The formula weights are set in Settings, Sources & parameters tab."
  ),
  icd_annee_lbl = list(
    fr = "Ann\u00e9e",
    en = "Year"
  ),
  icd_provisoire = list(
    fr = "provisoire",
    en = "provisional"
  ),
  icd_opacite = list(
    fr = "Opacit\u00e9",
    en = "Opacity"
  ),
  icd_carte_vide_titre = list(
    fr = "Aucun r\u00e9sultat ICD",
    en = "No ICD result"
  ),
  icd_carte_vide_corps = list(
    fr = "Lancez \u00ab Calculer l'ICD \u00bb pour produire la carte de la zone.",
    en = "Run \u201cCompute the ICD\u201d to produce the zone map."
  ),
  icd_poids_modifies = list(
    fr = "Poids modifi\u00e9s depuis ce calcul : la carte est celle du dernier calcul, relancez le calcul de l'ICD.",
    en = "Weights changed since this computation: the map is that of the last run, run the ICD again."
  ),
  icd_legende_titre = list(
    fr = "Niveau ICD",
    en = "ICD level"
  ),
  icd_niv_0 = list(
    fr = "0 \u00b7 normal",
    en = "0 \u00b7 normal"
  ),
  icd_niv_1 = list(
    fr = "1 \u00b7 surveillance",
    en = "1 \u00b7 watch"
  ),
  icd_niv_2 = list(
    fr = "2 \u00b7 alerte",
    en = "2 \u00b7 alert"
  ),
  icd_niv_3 = list(
    fr = "3 \u00b7 alerte forte",
    en = "3 \u00b7 strong alert"
  ),
  icd_niv_4 = list(
    fr = "4 \u00b7 alerte r\u00e9p\u00e9t\u00e9e",
    en = "4 \u00b7 repeated alert"
  ),
  icd_sans_icd = list(
    fr = "%s pixels sans ICD sur %s : hors des quatre peuplements purs (ch\u00eane, h\u00eatre, sapin/\u00e9pic\u00e9a, douglas), on n'invente aucune valeur.",
    en = "%s pixels without ICD out of %s: outside the four pure stands (oak, beech, fir/spruce, Douglas), no value is invented."
  ),
  icd_pixel_hors_grille = list(
    fr = "Ce point est hors de la grille de calcul de l'ICD.",
    en = "This point is outside the ICD computation grid."
  ),
  icd_modal_titre = list(
    fr = "ICD du pixel (%s, %s)",
    en = "Pixel ICD (%s, %s)"
  ),
  icd_pas_icd = list(
    fr = "Ce pixel n'a pas d'ICD : il est hors des quatre peuplements purs (ch\u00eane, h\u00eatre, sapin/\u00e9pic\u00e9a, douglas).",
    en = "This pixel has no ICD: it is outside the four pure stands (oak, beech, fir/spruce, Douglas)."
  ),
  icd_entete_essence = list(
    fr = "Essence",
    en = "Species"
  ),
  icd_entete_poids = list(
    fr = "Poids utilis\u00e9s",
    en = "Weights used"
  ),
  icd_entete_annee = list(
    fr = "Ann\u00e9e",
    en = "Year"
  ),
  icd_entete_niveau = list(
    fr = "niveau",
    en = "level"
  ),
  icd_entete_alerte = list(
    fr = "Date d'alerte",
    en = "Alert date"
  ),
  icd_val_lbl = list(
    fr = "Valeurs",
    en = "Values"
  ),
  icd_val_z = list(
    fr = "Anomalies z",
    en = "z anomalies"
  ),
  icd_val_brut = list(
    fr = "Valeurs brutes",
    en = "Raw values"
  ),
  icd_g1_titre = list(
    fr = "Les indices, par mois et par ann\u00e9e (mois sensibles en gris)",
    en = "Indices by month and year (sensitive months in grey)"
  ),
  icd_g2_titre = list(
    fr = "ICD mensuel et seuils",
    en = "Monthly ICD and thresholds"
  ),
  icd_axe_z = list(
    fr = "Anomalie z",
    en = "z anomaly"
  ),
  icd_axe_brut = list(
    fr = "Valeur brute",
    en = "Raw value"
  ),
  icd_axe_icd = list(
    fr = "ICD",
    en = "ICD"
  ),
  icd_mois_alerte = list(
    fr = "Mois d'alerte",
    en = "Alert month"
  ),
  icd_seuil_surv = list(
    fr = "surveillance",
    en = "watch"
  ),
  icd_seuil_alerte = list(
    fr = "alerte",
    en = "alert"
  ),
  icd_seuil_forte = list(
    fr = "alerte forte",
    en = "strong alert"
  ),
  icd_cls_0 = list(
    fr = "normal",
    en = "normal"
  ),
  icd_cls_1 = list(
    fr = "surveillance",
    en = "watch"
  ),
  icd_cls_2 = list(
    fr = "alerte",
    en = "alert"
  ),
  icd_ess_chene = list(
    fr = "Ch\u00eane",
    en = "Oak"
  ),
  icd_ess_hetre = list(
    fr = "H\u00eatre",
    en = "Beech"
  ),
  icd_ess_sapin_epicea = list(
    fr = "Sapin / \u00e9pic\u00e9a",
    en = "Fir / spruce"
  ),
  icd_ess_douglas = list(
    fr = "Douglas",
    en = "Douglas fir"
  ),
  icd_cmp_btn = list(
    fr = "Comparer avec FAST",
    en = "Compare with FAST"
  ),
  icd_carte_chargement = list(
    fr = "Chargement de la carte ICD\u2026",
    en = "Loading the ICD map\u2026"
  ),
  icd_cmp_calcul = list(
    fr = "Comparaison avec FAST en cours\u2026",
    en = "Comparing with FAST\u2026"
  ),
  icd_cmp_sans_scene = list(
    fr = "Comparaison impossible : aucune sc\u00e8ne Sentinel-2 dans la source %s, celle de la carte ICD. L'autre source n'est pas utilis\u00e9e.",
    en = "Comparison impossible: no Sentinel-2 scene in source %s, the one of the ICD map. The other source is not used."
  ),
  icd_cmp_surface_totale = list(
    fr = "Calcul\u00e9e sur la surface totale.",
    en = "Computed on the total area."
  ),
  icd_strate_sans_pixel_titre = list(
    fr = "Aucun pixel ICD sur cette surface",
    en = "No ICD pixel on this area"
  ),
  icd_strate_sans_pixel_corps = list(
    fr = "Cette surface ne contient aucun pixel d'ICD ; choisissez la surface totale pour voir la carte.",
    en = "This area has no ICD pixel; pick the total area to see the map."
  ),
  icd_clic_hors_strate = list(
    fr = "Ce point est hors de la surface affich\u00e9e.",
    en = "This point is outside the displayed area."
  ),
  icd_cmp_titre = list(
    fr = "Comparaison avec FAST",
    en = "Comparison with FAST"
  ),
  icd_cmp_fast_icd = list(
    fr = "Surfaces (ha)",
    en = "Areas (ha)"
  ),
  icd_cmp_fast_absent = list(
    fr = "FAST n'a pas tourn\u00e9 sur cette zone : aucune comparaison possible.",
    en = "FAST has not run on this zone: no comparison possible."
  ),
  icd_cmp_icd_absent = list(
    fr = "L'ICD n'est pas calcul\u00e9 pour cette ann\u00e9e.",
    en = "The ICD is not computed for this year."
  ),
  icd_cmp_sans_pixel_commun = list(
    fr = "FAST et l'ICD n'ont aucun pixel en commun sur cette zone.",
    en = "FAST and the ICD share no pixel on this zone."
  ),
  icd_cmp_accord = list(
    fr = "Accord global : %s ; kappa : %s.",
    en = "Overall agreement: %s; kappa: %s."
  ),
  icd_cmp_kappa_note = list(
    fr = "Le kappa est un indicateur, pas une validation : les deux m\u00e9thodes ont leurs erreurs.",
    en = "Kappa is an indicator, not a validation: both methods have their own errors."
  ),
  icd_cmp_egale_titre = list(
    fr = "\u00c0 surface alert\u00e9e \u00e9gale",
    en = "At equal alerted area"
  ),
  icd_cmp_egale = list(
    fr = "Part alert\u00e9e %s (ICD niveau 2 ou plus) ; accord %s ; kappa %s.",
    en = "Alerted share %s (ICD level 2 or more); agreement %s; kappa %s."
  ),
  icd_cmp_egale_ha = list(
    fr = "Alerte des deux : %s ha ; FAST seul : %s ha ; ICD seul : %s ha.",
    en = "Alert in both: %s ha; FAST only: %s ha; ICD only: %s ha."
  ),
  icd_poids_section = list(
    fr = "ICD \u2014 poids de la formule",
    en = "ICD \u2014 formula weights"
  ),
  icd_poids_hint = list(
    fr = "Seuls les poids se r\u00e8glent ; les seuils et les mois sont ceux de la note de m\u00e9thode. Une somme diff\u00e9rente de 1 est ramen\u00e9e \u00e0 1 au calcul.",
    en = "Only the weights can be set; thresholds and months are those of the method note. A sum other than 1 is rescaled to 1 at computation."
  ),
  icd_poids_formule = list(
    fr = "ICD = w1\u00b7z(GRVI) + w2\u00b7z(CIre) \u2212 w3\u00b7z(CRSWIR) \u2212 w4\u00b7z(CRre) + w5\u00b7z(NDVI). Un ICD n\u00e9gatif signale une d\u00e9coloration (CRSWIR et CRre entrent avec un signe moins). CRre ne sert qu'aux feuillus.",
    en = "ICD = w1\u00b7z(GRVI) + w2\u00b7z(CIre) \u2212 w3\u00b7z(CRSWIR) \u2212 w4\u00b7z(CRre) + w5\u00b7z(NDVI). A negative ICD flags discoloration (CRSWIR and CRre enter with a minus sign). CRre is for broadleaves only."
  ),
  icd_poids_essence = list(
    fr = "Essence",
    en = "Species"
  ),
  icd_poids_somme = list(
    fr = "%s : somme saisie %s",
    en = "%s: entered sum %s"
  ),
  icd_poids_utilises = list(
    fr = "\u2192 poids utilis\u00e9s : %s",
    en = "\u2192 weights used: %s"
  ),
  icd_poids_defaut = list(
    fr = "Valeurs par d\u00e9faut",
    en = "Default values"
  ),
  icd_poids_save = list(
    fr = "Enregistrer",
    en = "Save"
  ),
  icd_poids_saved = list(
    fr = "Poids de l'ICD enregistr\u00e9s. Relancez le calcul pour en tenir compte.",
    en = "ICD weights saved. Run the ICD again to apply them."
  ),
  icd_cls_na = list(
    fr = "sans classe",
    en = "no class"
  ),
  icd_cmp_ent_fast = list(
    fr = "FAST %s",
    en = "FAST %s"
  ),
  icd_cmp_ent_icd = list(
    fr = "ICD %s",
    en = "ICD %s"
  ),
  icd_coupes_non_retirees = list(
    fr = "Aucune coupe n'a \u00e9t\u00e9 retir\u00e9e de cet ICD.",
    en = "No clear-cut was removed from this ICD."
  ),
  icd_repli_lbl = list(
    fr = "Compl\u00e9ter la normale avec les pixels voisins",
    en = "Complete the normal with neighbouring pixels"
  ),
  icd_repli_aide = list(
    fr = "Pour les pixels qui ont moins de 4 ann\u00e9es de r\u00e9f\u00e9rence : normale tir\u00e9e d'au moins 20 pixels de la m\u00eame essence \u00e0 moins de 300 m. Le plus souvent sans effet si le projet a au moins 4 ann\u00e9es d'images. Cette r\u00e8gle n'est pas dans la note de m\u00e9thode.",
    en = "For pixels with fewer than 4 reference years: normal drawn from at least 20 pixels of the same species within 300 m. Usually no effect if the project has at least 4 years of images. This rule is not in the method note."
  ),
  icd_repli_modifie = list(
    fr = "Option \u00ab Compl\u00e9ter la normale avec les pixels voisins \u00bb modifi\u00e9e depuis ce calcul : la carte est celle du dernier calcul, relancez le calcul de l'ICD.",
    en = "\u201cComplete the normal with neighbouring pixels\u201d option changed since this computation: the map is that of the last run, run the ICD again."
  ),
  icd_normale_voisins = list(
    fr = "Normale tir\u00e9e des pixels voisins (r\u00e8gle hors note de m\u00e9thode)",
    en = "Normal drawn from neighbouring pixels (rule not in the method note)"
  ),
  icd_voisins_legende = list(
    fr = "Normale tir\u00e9e des voisins",
    en = "Normal drawn from neighbours"
  ),
  icd_voisins_compte = list(
    fr = "Normale tir\u00e9e des voisins pour %s pixels (contour violet).",
    en = "Normal drawn from neighbours for %s pixels (purple outline)."
  ),
  icd_mois_incomplet = list(
    fr = "Mois %02d/%d incomplet : %d sc\u00e8nes sur %d n'ont pas pu \u00eatre lues. Il sera refait au prochain calcul.",
    en = "Month %02d/%d incomplete: %d of %d scenes could not be read. It will be redone at the next run."
  ),
  monitoring_icd_verrou = list(
    fr = "Un calcul de l'ICD tourne d\u00e9j\u00e0 sur ce projet (processus actif).",
    en = "An ICD computation is already running on this project (active process)."
  ),
  pipeline_step_sante_icd = list(
    fr = "Sant\u00e9 \u2014 ICD",
    en = "Health \u2014 ICD"
  ),

  # ============================================================
  # Valeur & risque (spec 076, lot 1)
  # ============================================================
  tab_valeur_risque = list(fr = "Valeur & risque", en = "Value & risk"),
  valeur_risque_calculer = list(fr = "Calculer", en = "Compute"),
  valeur_risque_aide_prix = list(
    fr = "Prix saisis (\u20ac/m\u00b3) \u2014 laissez vide pour utiliser la grille de r\u00e9f\u00e9rence",
    en = "Entered prices (\u20ac/m\u00b3) \u2014 leave blank to use the reference grid"
  ),
  valeur_risque_taux_lib = list(
    fr = "Taux du propri\u00e9taire (proportion par an, 0 \u00e0 0,20) \u2014 vide : taux de la vocation",
    en = "Owner rate (proportion per year, 0 to 0.20) \u2014 blank: rate of the forest's vocation"
  ),
  valeur_risque_capital = list(fr = "Capital", en = "Capital"),
  valeur_risque_cap_t0 = list(fr = "Valeur au d\u00e9but de la p\u00e9riode", en = "Value at start of period"),
  valeur_risque_cap_t1 = list(fr = "Valeur \u00e0 la fin de la p\u00e9riode", en = "Value at end of period"),
  valeur_risque_cap_part = list(
    fr = "Valeur partielle (total inconnu), essences sans prix : %s",
    en = "Partial value (total unknown), species without price: %s"
  ),
  valeur_risque_inconnu = list(fr = "inconnu", en = "unknown"),
  valeur_risque_t_ugf = list(fr = "UGF", en = "UGF"),
  valeur_risque_t_essence = list(fr = "Essence", en = "Species"),
  valeur_risque_t_classe = list(fr = "Classe de diam\u00e8tre (cm)", en = "Diameter class (cm)"),
  valeur_risque_t_volume = list(fr = "Volume (m\u00b3)", en = "Volume (m\u00b3)"),
  valeur_risque_t_valeur = list(fr = "Valeur", en = "Value"),
  valeur_risque_t_inv = list(fr = "Inventaire", en = "Inventory"),
  valeur_risque_taux = list(fr = "Taux", en = "Rate"),
  valeur_risque_taux_voc = list(fr = "Taux exig\u00e9 par la vocation", en = "Rate required by the vocation"),
  valeur_risque_taux_prop = list(fr = "Taux du propri\u00e9taire", en = "Owner's rate"),
  valeur_risque_p_prix = list(fr = "Prix (\u20ac/m\u00b3)", en = "Price (\u20ac/m\u00b3)"),
  valeur_risque_p_source = list(fr = "Source", en = "Source"),
  valeur_risque_p_annee = list(fr = "Ann\u00e9e du prix", en = "Price year"),
  valeur_risque_p_estime = list(fr = "Prix r\u00e9el estim\u00e9", en = "Estimated actual price"),
  valeur_risque_p_prov = list(fr = "Provisoire", en = "Provisional"),
  valeur_risque_s_saisie = list(fr = "Prix saisi", en = "Entered price"),
  valeur_risque_s_ventes = list(fr = "Ventes de la for\u00eat", en = "Forest's own sales"),
  valeur_risque_s_ffb = list(fr = "R\u00e9f\u00e9rence FFB", en = "FFB reference"),
  valeur_risque_s_onf = list(fr = "R\u00e9f\u00e9rence ONF", en = "ONF reference"),
  valeur_risque_oui = list(fr = "oui", en = "yes"),
  valeur_risque_non = list(fr = "non", en = "no"),
  valeur_risque_bilan = list(fr = "Bilan de la p\u00e9riode", en = "Period balance"),
  valeur_risque_indicatif = list(
    fr = "Bilan indicatif : donn\u00e9es incompl\u00e8tes, \u00e0 lire avec prudence.",
    en = "Indicative balance: incomplete data, read with caution."
  ),
  valeur_risque_sans_aide = list(fr = "Sans aide (subventions exclues)", en = "Without aid (subsidies excluded)"),
  valeur_risque_avec_aide = list(fr = "Avec aide (subventions incluses)", en = "With aid (subsidies included)"),
  valeur_risque_l_solde = list(fr = "Solde de gestion", en = "Management balance"),
  valeur_risque_l_varcap = list(fr = "Variation du capital", en = "Change in capital"),
  valeur_risque_l_total = list(fr = "R\u00e9sultat de la p\u00e9riode", en = "Result of the period"),
  valeur_risque_l_ha_an = list(fr = "par hectare et par an", en = "per hectare per year"),
  valeur_risque_tresorerie = list(
    fr = "Solde de tr\u00e9sorerie depuis l'inventaire : %s (un seul inventaire, pas de variation du capital)",
    en = "Cash balance since the inventory: %s (single inventory, no change in capital)"
  ),
  valeur_risque_sans_flux = list(
    fr = "Pas de sommier li\u00e9 au projet : seule la vue Capital est disponible.",
    en = "No ledger linked to the project: only the Capital view is available."
  ),
  valeur_risque_fourchette = list(
    fr = "Fourchette \u00e0 95 % (inventaire par \u00e9chantillonnage)",
    en = "95 % range (sample-based inventory)"
  ),
  valeur_risque_f_vc_t0 = list(fr = "Valeur au d\u00e9but", en = "Value at start"),
  valeur_risque_f_vc_t1 = list(fr = "Valeur \u00e0 la fin", en = "Value at end"),
  valeur_risque_f_var = list(fr = "Variation du capital", en = "Change in capital"),
  valeur_risque_f_res = list(fr = "R\u00e9sultat sans aide", en = "Result without aid"),
  valeur_risque_deflateur = list(
    fr = "Euros constants de %s (indice base 100 en %s) \u2014 s\u00e9rie %s, source %s",
    en = "Constant %s euros (base-100 index in %s) \u2014 series %s, source %s"
  ),
  valeur_risque_affouage = list(fr = "Affouage \u2014 avantage aux habitants", en = "Firewood \u2014 benefit to residents"),
  valeur_risque_aff_texte = list(
    fr = "Avantage aux habitants : %s (hors du r\u00e9sultat de gestion)",
    en = "Benefit to residents: %s (outside the management result)"
  ),
  valeur_risque_aff_inconn = list(
    fr = "Volume d'affouage non renseign\u00e9 : avantage inconnu.",
    en = "Firewood volume not provided: benefit unknown."
  ),
  valeur_risque_invest = list(fr = "Investissements durables", en = "Durable investments"),
  valeur_risque_inv_texte = list(
    fr = "Investissements durables : %s (hors du r\u00e9sultat de gestion)",
    en = "Durable investments: %s (outside the management result)"
  ),
  valeur_risque_qualite = list(fr = "Qualit\u00e9 des donn\u00e9es du sommier", en = "Ledger data quality"),
  valeur_risque_q_reprise = list(
    fr = "%d sur %d entr\u00e9es reprises (transcrites) d'un registre ant\u00e9rieur",
    en = "%d of %d entries carried over (transcribed) from an earlier register"
  ),
  valeur_risque_q_ndp = list(
    fr = "Niveau de pr\u00e9cision (NDP) des entr\u00e9es : de %s \u00e0 %s",
    en = "Precision level (NDP) of entries: from %s to %s"
  ),
  valeur_risque_err_taux = list(
    fr = "Le taux saisi est invalide : il doit \u00eatre compris entre 0 et 0,20 par an.",
    en = "The rate entered is invalid: it must be between 0 and 0.20 per year."
  ),
  valeur_risque_err_periode = list(
    fr = "La p\u00e9riode entre les deux inventaires est invalide.",
    en = "The period between the two inventories is invalid."
  ),
  valeur_risque_err_defl = list(
    fr = "Le d\u00e9flateur (euros constants) est indisponible pour cette p\u00e9riode.",
    en = "The deflator (constant euros) is unavailable for this period."
  ),
  valeur_risque_err_flux = list(
    fr = "Le paquet de flux du sommier est invalide ou illisible.",
    en = "The ledger flow package is invalid or unreadable."
  ),
  valeur_risque_err_inv = list(
    fr = "Aucun inventaire exploitable n'est rattach\u00e9 au projet.",
    en = "No usable inventory is attached to the project."
  ),
  valeur_risque_vide_flux_pdt = list(
    fr = "Aucun flux dans la p\u00e9riode : le r\u00e9sultat est calcul\u00e9 sur des flux nuls.",
    en = "No flows in the period: the result is computed on zero flows."
  ),
  valeur_risque_err_coeur = list(
    fr = "Cette fonction demande une version plus r\u00e9cente de nemeton : mettez \u00e0 jour le paquet nemeton.",
    en = "This feature needs a more recent version of nemeton: update the nemeton package."
  ),
  valeur_risque_err_coeur_inv = list(
    fr = "L'inventaire de placettes du projet n'est pas encore disponible dans cette version de nemeton : mettez \u00e0 jour nemeton ou importez un fichier CSV.",
    en = "The project's plot inventory is not yet available in this version of nemeton: update nemeton or import a CSV file."
  ),
  valeur_risque_err_fichier = list(
    fr = "Le fichier d'inventaire est invalide ou illisible.",
    en = "The inventory file is invalid or unreadable."
  ),
  valeur_risque_src_t1 = list(
    fr = "Inventaire final (t1)",
    en = "Final inventory (t1)"
  ),
  valeur_risque_src_t0 = list(
    fr = "Inventaire initial (t0)",
    en = "Initial inventory (t0)"
  ),
  valeur_risque_src_plac = list(
    fr = "Placettes du projet",
    en = "Project plots"
  ),
  valeur_risque_src_fich = list(
    fr = "Fichier import\u00e9",
    en = "Imported file"
  ),
  valeur_risque_src_aucun = list(
    fr = "Aucun",
    en = "None"
  ),
  valeur_risque_import = list(
    fr = "Importer un inventaire (CSV, spec 076 \u00a7 7)",
    en = "Import an inventory (CSV, spec 076 \u00a7 7)"
  ),
  valeur_risque_imp_role = list(
    fr = "Importer comme",
    en = "Import as"
  ),
  valeur_risque_imp_btn = list(
    fr = "Importer",
    en = "Import"
  ),
  valeur_risque_imp_ok = list(
    fr = "Inventaire import\u00e9.",
    en = "Inventory imported."
  ),
  valeur_risque_sommier = list(
    fr = "Importer le sommier (paquet .zip de sommieR)",
    en = "Import the ledger (sommieR .zip package)"
  ),
  valeur_risque_sommier_aide = list(
    fr = "Le paquet est valid\u00e9 avant de remplacer le sommier du projet ; s'il est invalide, rien n'est modifi\u00e9.",
    en = "The package is validated before it replaces the project ledger; if invalid, nothing is changed."
  ),
  valeur_risque_sommier_ok = list(
    fr = "Sommier import\u00e9.",
    en = "Ledger imported."
  ),
  valeur_risque_sommier_ko = list(
    fr = "Import refus\u00e9 : le paquet du sommier n'est pas valide. Le sommier du projet est inchang\u00e9.",
    en = "Import refused: the ledger package is not valid. The project ledger is unchanged."
  ),
  valeur_risque_sommier_ecr = list(
    fr = "Import impossible : \u00e9criture dans le dossier du projet refus\u00e9e. Le sommier du projet est inchang\u00e9.",
    en = "Import impossible: writing to the project folder failed. The project ledger is unchanged."
  ),
  valeur_risque_sommier_ro = list(
    fr = "Projet en lecture seule : l'import du sommier est d\u00e9sactiv\u00e9.",
    en = "Read-only project: ledger import is disabled."
  ),
  valeur_risque_sommier_gros = list(
    fr = "Import refus\u00e9 : le paquet d\u00e9compress\u00e9 d\u00e9passe %s Mo. Le sommier du projet est inchang\u00e9.",
    en = "Import refused: the decompressed package exceeds %s MB. The project ledger is unchanged."
  ),
  valeur_risque_sommier_avert = list(
    fr = "Sommier import\u00e9, avec des avertissements du c\u0153ur :",
    en = "Ledger imported, with warnings from the core:"
  ),
  valeur_risque_imp_ko = list(
    fr = "Import refus\u00e9 : le fichier n'est pas valide.",
    en = "Import refused: the file is not valid."
  ),
  valeur_risque_err_vide = list(
    fr = "L'inventaire du projet est vide : aucune placette exploitable.",
    en = "The project inventory is empty: no usable plot."
  ),
  valeur_risque_err_ambigu = list(
    fr = "Les dates ne permettent pas de s\u00e9parer deux campagnes d'inventaire : renseignez la date de visite des arbres.",
    en = "Dates cannot separate two inventory campaigns: provide the visit date of the trees."
  ),
  valeur_risque_err_surface = list(
    fr = "La surface d'une UGF est manquante : renseignez-la avant de calculer.",
    en = "A management unit has no surface: provide it before computing."
  ),
  valeur_risque_err_tarif = list(
    fr = "Aucun tarif de cubage n'est disponible pour ces essences.",
    en = "No volume tariff is available for these species."
  ),
  valeur_risque_tarif = list(
    fr = "Tarif utilis\u00e9 : %s",
    en = "Tariff used: %s"
  ),
  valeur_risque_averifier = list(
    fr = "Arbres \u00e0 v\u00e9rifier : %d (%s du volume)",
    en = "Trees to check: %d (%s of the volume)"
  ),
  valeur_risque_ecartes = list(
    fr = "\u00c9l\u00e9ments \u00e9cart\u00e9s : %d",
    en = "Items set aside: %d"
  ),
  valeur_risque_niv_ser = list(
    fr = "SER %s",
    en = "SER %s"
  ),
  valeur_risque_niv_casc = list(
    fr = "niveau France (SER inconnue)",
    en = "France level (SER unknown)"
  ),
  valeur_risque_st_complet = list(
    fr = "Statut : complet.",
    en = "Status: complete."
  ),
  valeur_risque_st_indic = list(
    fr = "Statut : indicatif \u2014",
    en = "Status: indicative \u2014"
  ),
  valeur_risque_st_nuls = list(
    fr = "Statut : aucun flux dans la p\u00e9riode.",
    en = "Status: no flows in the period."
  ),
  valeur_risque_st_autre = list(
    fr = "Statut : \u00e0 interpr\u00e9ter avec prudence.",
    en = "Status: read with caution."
  ),
  valeur_risque_rais_idplac = list(
    fr = "identifiant de placette absent",
    en = "plot identifier missing"
  ),
  valeur_risque_rais_surfpl = list(
    fr = "surface de placette absente",
    en = "plot surface missing"
  ),
  valeur_risque_rais_poids = list(
    fr = "poids de placette absent",
    en = "plot weight missing"
  ),
  valeur_risque_rais_deuxpl = list(
    fr = "moins de deux placettes",
    en = "fewer than two plots"
  ),
  valeur_risque_rais_fourch = list(
    fr = "fourchette non calculable",
    en = "range cannot be computed"
  ),
  valeur_risque_rais_ventes = list(
    fr = "vente sur pied r\u00e9cente sans lot",
    en = "recent standing-timber sale without lot"
  ),
  valeur_risque_rais_nocalc = list(
    fr = "r\u00e9sultat non calculable",
    en = "result cannot be computed"
  ),
  s2_mig_lancements_ro = list(
    fr = "Projet en lecture seule : migration report\u00e9e, lancements d\u00e9sactiv\u00e9s.",
    en = "Project is read-only: migration postponed, launches disabled."
  ),
  valeur_risque_camp_t0 = list(
    fr = "Campagne t0",
    en = "Campaign t0"
  ),
  valeur_risque_camp_t1 = list(
    fr = "Campagne t1",
    en = "Campaign t1"
  ),
  valeur_risque_camp_liste = list(
    fr = "Campagnes disponibles (%d) : %s",
    en = "Available campaigns (%d): %s"
  ),
  valeur_risque_err_campagne = list(
    fr = "Campagne inconnue, ou t0 pas ant\u00e9rieure \u00e0 t1 : choisissez deux campagnes de la liste, t0 avant t1.",
    en = "Unknown campaign, or t0 not earlier than t1: pick two campaigns from the list, t0 before t1."
  ),
  valeur_risque_cause = list(
    fr = "Cause :",
    en = "Cause:"
  ),
  valeur_risque_avert_titre = list(
    fr = "Avertissements du c\u0153ur :",
    en = "Warnings from the core:"
  ),
  valeur_risque_av_flux = list(
    fr = "Des flux du sommier n'ont pas pu \u00eatre r\u00e9partis entre les unit\u00e9s de gestion.",
    en = "Some ledger flows could not be allocated among the management units."
  ),
  valeur_risque_av_repli = list(
    fr = "Des flux du sommier n'ont pas de poste d\u00e9di\u00e9 : ils ont \u00e9t\u00e9 rabattus sur un poste existant.",
    en = "Some ledger flows have no dedicated item: they were mapped onto an existing item."
  ),
  valeur_risque_av_arbres = list(
    fr = "Des arbres ont \u00e9t\u00e9 \u00e9cart\u00e9s de l'inventaire.",
    en = "Some trees were set aside from the inventory."
  ),
  valeur_risque_av_plan = list(
    fr = "Le plan de gestion du sommier est inconnu.",
    en = "The management plan in the ledger is unknown."
  ),
  valeur_risque_av_sans_ugf = list(
    fr = "Des placettes sans unit\u00e9 de gestion connue ont \u00e9t\u00e9 \u00e9cart\u00e9es.",
    en = "Plots without a known management unit were set aside."
  ),
  valeur_risque_av_sans_surf = list(
    fr = "Des placettes sans surface ont \u00e9t\u00e9 \u00e9cart\u00e9es.",
    en = "Plots without a surface were set aside."
  ),
  valeur_risque_av_tva = list(
    fr = "Le r\u00e9gime de TVA de certains flux est inconnu.",
    en = "The VAT regime of some flows is unknown."
  ),
  valeur_risque_av_vide = list(
    fr = "L'inventaire du projet est vide.",
    en = "The project inventory is empty."
  ),
  valeur_risque_av_ugf_flux = list(
    fr = "Des flux du sommier portent une unit\u00e9 de gestion inconnue de l'inventaire ; ils sont compt\u00e9s parmi les flux non r\u00e9partis.",
    en = "Some ledger flows carry a management unit unknown to the inventory; they are counted as unallocated flows."
  ),
  valeur_risque_av_hors_partiel = list(
    fr = "Une partie des flux du sommier tombe hors de la p\u00e9riode du bilan et n'est pas compt\u00e9e.",
    en = "Some ledger flows fall outside the balance period and are not counted."
  ),
  valeur_risque_av_ugf_unique = list(
    fr = "Des placettes sans unit\u00e9 de gestion ont \u00e9t\u00e9 rattach\u00e9es \u00e0 l'unit\u00e9 de gestion unique du projet.",
    en = "Plots without a management unit were attached to the project's only management unit."
  ),
  valeur_risque_av_deplacee = list(
    fr = "Une placette commune aux deux campagnes s'est d\u00e9plac\u00e9e : la fourchette est calcul\u00e9e sur deux \u00e9chantillons ind\u00e9pendants.",
    en = "A plot common to both campaigns has moved: the range is computed on two independent samples."
  ),
  valeur_risque_av_defl_ann = list(
    fr = "Des ann\u00e9es absentes de l'indice des prix ont \u00e9t\u00e9 ramen\u00e9es \u00e0 la derni\u00e8re ann\u00e9e publi\u00e9e.",
    en = "Years missing from the price index were brought back to the last published year."
  ),
  valeur_risque_av_sans_lien = list(
    fr = "Le sommier contient des unit\u00e9s non reli\u00e9es au projet.",
    en = "The ledger contains units not linked to the project."
  ),
  valeur_risque_rais_defl = list(
    fr = "des ann\u00e9es ont \u00e9t\u00e9 ramen\u00e9es \u00e0 la derni\u00e8re ann\u00e9e publi\u00e9e de l'indice des prix.",
    en = "some years were brought back to the last published year of the price index."
  ),
  valeur_risque_mot_hors_ugf = list(
    fr = "hors des unit\u00e9s de gestion",
    en = "outside the management units"
  ),
  valeur_risque_mot_ugf_inconnue = list(
    fr = "unit\u00e9 de gestion inconnue de l'inventaire",
    en = "management unit unknown to the inventory"
  ),
  valeur_risque_det_repli = list(
    fr = "postes concern\u00e9s : %s",
    en = "items concerned: %s"
  ),
  valeur_risque_det_repli_un = list(
    fr = "%s rabattu sur %s",
    en = "%s mapped onto %s"
  ),
  valeur_risque_det_ugf_flux = list(
    fr = "unit\u00e9s : %s",
    en = "units: %s"
  ),
  valeur_risque_det_hors_partiel = list(
    fr = "%d flux dat\u00e9s hors de la p\u00e9riode ]%s ; %s], montant net %s, non d\u00e9flat\u00e9",
    en = "%d flows dated outside the period (%s, %s], net amount %s, not deflated"
  ),
  valeur_risque_det_ugf_unique = list(
    fr = "%d placettes rattach\u00e9es \u00e0 l'unit\u00e9 %s",
    en = "%d plots attached to unit %s"
  ),
  valeur_risque_det_deplacee = list(
    fr = "d\u00e9placement de plus de %s m ; placettes : %s",
    en = "moved by more than %s m; plots: %s"
  ),
  valeur_risque_det_defl_ann = list(
    fr = "derni\u00e8re ann\u00e9e publi\u00e9e : %s ; ann\u00e9es ramen\u00e9es : %s",
    en = "last published year: %s; years brought back: %s"
  ),
  valeur_risque_det_sans_lien = list(
    fr = "identifiants du sommier : %s",
    en = "ledger identifiers: %s"
  ),
  valeur_risque_det_lien_ids = list(
    fr = "identifiants du sommier : %s ; num\u00e9ros d'unit\u00e9 correspondants : %s",
    en = "ledger identifiers: %s; matching unit numbers: %s"
  ),
  valeur_risque_f_meth_seul = list(
    fr = "Fourchette du capital \u00e0 la fin, calcul\u00e9e sur l'inventaire unique (pas de variation sans second inventaire).",
    en = "Range of the capital at the end, computed on the single inventory (no change without a second inventory)."
  ),
  valeur_risque_f_meth_app = list(
    fr = "Fourchette calcul\u00e9e sur les \u00e9carts par placette (m\u00eames placettes aux deux dates).",
    en = "Range computed on per-plot differences (same plots on both dates)."
  ),
  valeur_risque_f_meth_ind = list(
    fr = "Fourchette calcul\u00e9e sur deux \u00e9chantillons ind\u00e9pendants.",
    en = "Range computed on two independent samples."
  ),
  valeur_risque_av_hors_periode = list(
    fr = "Des flux du sommier sont hors de la p\u00e9riode du bilan et ne sont pas compt\u00e9s.",
    en = "Some ledger flows fall outside the balance period and are not counted."
  ),
  valeur_risque_sommier_lien = list(
    fr = "Import refus\u00e9 : le dossier contient un lien symbolique. Zippez le dossier ou retirez le lien.",
    en = "Import refused: the folder contains a symbolic link. Zip the folder or remove the link."
  ),
  valeur_risque_sommier_dossier = list(
    fr = "Import refus\u00e9 : le dossier n'a pas pu \u00eatre lu. V\u00e9rifiez son contenu, ou zippez-le.",
    en = "Import refused: the folder could not be read. Check its content, or zip it."
  ),
  valeur_risque_sommier_zip = list(
    fr = "Un dossier d'export sommieR doit \u00eatre zipp\u00e9 avant d'\u00eatre d\u00e9pos\u00e9 ici (.zip).",
    en = "A sommieR export folder must be zipped before it is dropped here (.zip)."
  ),
  valeur_risque_camp_ret = list(
    fr = "Campagnes retenues par le c\u0153ur (%d trouv\u00e9es) : t0 = %s, t1 = %s",
    en = "Campaigns kept by the core (%d found): t0 = %s, t1 = %s"
  ),
  valeur_risque_err_introuv = list(
    fr = "Le dossier d'inventaire du projet est introuvable.",
    en = "The project inventory file is missing."
  ),
  valeur_risque_err_autre = list(
    fr = "Le calcul a \u00e9chou\u00e9. Consultez les journaux de l'application.",
    en = "The computation failed. Check the application logs."
  ),
  # Mission 333 : encart \u00ab Votre parcelle et la croissance libre \u00bb.
  vr_ecl_titre = list(
    fr = "Votre parcelle et la croissance libre",
    en = "Your plot and free growth"
  ),
  vr_ecl_deux_inventaires = list(
    fr = "Il faut deux inventaires (t0 et t1) pour comparer une parcelle \u00e0 la croissance libre.",
    en = "Two inventories (t0 and t1) are needed to compare a plot with free growth."
  ),
  vr_ecl_calculer = list(
    fr = "Lancez le calcul du bilan pour comparer chaque UGF \u00e0 la croissance libre.",
    en = "Run the balance computation to compare each unit with free growth."
  ),
  vr_ecl_coeur_absent = list(
    fr = "La version install\u00e9e de nemeton ne sait pas encore faire cette comparaison : mettez nemeton \u00e0 jour.",
    en = "The installed nemeton version cannot make this comparison yet: update nemeton."
  ),
  vr_ecl_erreur = list(
    fr = "La comparaison n'a pas pu \u00eatre calcul\u00e9e.",
    en = "The comparison could not be computed."
  ),
  vr_ecl_brute = list(
    fr = "La r\u00e9f\u00e9rence est brute : la mortalit\u00e9 naturelle n'est pas retir\u00e9e. C'est une borne haute de la croissance libre.",
    en = "The reference is gross: natural mortality is not removed. It is an upper bound of free growth."
  ),
  vr_ecl_hausse = list(
    fr = "Entre vos deux inventaires, le volume a augment\u00e9 de %s m\u00b3/ha/an ;",
    en = "Between your two inventories, volume increased by %s m\u00b3/ha/yr;"
  ),
  vr_ecl_baisse = list(
    fr = "Entre vos deux inventaires, le volume a diminu\u00e9 de %s m\u00b3/ha/an ;",
    en = "Between your two inventories, volume decreased by %s m\u00b3/ha/yr;"
  ),
  vr_ecl_variation_inconnue = list(
    fr = "La variation de volume entre vos deux inventaires n'est pas disponible ;",
    en = "The volume change between your two inventories is not available;"
  ),
  vr_ecl_libre = list(
    fr = "en croissance libre, une parcelle %s gagnerait %s m\u00b3/ha/an (%s).",
    en = "in free growth, a plot %s would gain %s m\u00b3/ha/yr (%s)."
  ),
  vr_ecl_reference_inconnue = list(
    fr = "la croissance libre de r\u00e9f\u00e9rence n'est pas disponible.",
    en = "the free-growth reference is not available."
  ),
  vr_ecl_intervalle = list(
    fr = "de %s \u00e0 %s",
    en = "from %s to %s"
  ),
  vr_ecl_sans_intervalle = list(
    fr = "intervalle non disponible",
    en = "interval not available"
  ),
  vr_ecl_pas_preuve = list(
    fr = "Ceci est une comparaison, pas une preuve.",
    en = "This is a comparison, not a proof."
  ),
  vr_ecl_ou_ser = list(
    fr = "de cette r\u00e9gion foresti\u00e8re",
    en = "of this forest region"
  ),
  vr_ecl_ou_greco = list(
    fr = "de cette grande r\u00e9gion \u00e9cologique",
    en = "of this major ecological region"
  ),
  vr_ecl_ou_france = list(
    fr = "moyenne en France",
    en = "of average French forest"
  ),
  vr_ecl_niv_ser = list(
    fr = "la r\u00e9gion foresti\u00e8re (SER)",
    en = "the forest region (SER)"
  ),
  vr_ecl_niv_greco = list(
    fr = "la grande r\u00e9gion \u00e9cologique (GRECO)",
    en = "the major ecological region (GRECO)"
  ),
  vr_ecl_niv_france = list(
    fr = "la France enti\u00e8re",
    en = "the whole of France"
  ),
  vr_ecl_provenance = list(
    fr = "R\u00e9f\u00e9rence : inventaire forestier national (IFN), niveau utilis\u00e9 : %s ; campagnes : %s.",
    en = "Reference: French national forest inventory (IFN), level used: %s; campaigns: %s."
  ),
  vr_ecl_ecart = list(
    fr = "\u00c9cart (variation du volume moins croissance libre) : %s m\u00b3/ha/an (de %s \u00e0 %s ; incertitude de la seule r\u00e9f\u00e9rence).",
    en = "Gap (volume change minus free growth): %s m\u00b3/ha/yr (from %s to %s; uncertainty of the reference only)."
  ),
  vr_ecl_observee = list(
    fr = "Croissance observ\u00e9e, pr\u00e9l\u00e8vements compris : %s m\u00b3/ha/an (pr\u00e9l\u00e8vements : %s m\u00b3/ha/an).",
    en = "Observed growth, harvest included: %s m\u00b3/ha/yr (harvest: %s m\u00b3/ha/yr)."
  ),
  vr_ecl_prel_plusieurs = list(
    fr = "Pr\u00e9l\u00e8vements inconnus par UGF : le sommier ne les donne ici que pour la for\u00eat enti\u00e8re. La croissance observ\u00e9e n'est donc pas calcul\u00e9e.",
    en = "Harvest unknown per unit: the ledger only gives it here for the whole forest. Observed growth is therefore not computed."
  ),
  vr_ecl_prel_sommier = list(
    fr = "Pr\u00e9l\u00e8vements inconnus : aucune donn\u00e9e de sommier sur la p\u00e9riode. La croissance observ\u00e9e n'est donc pas calcul\u00e9e.",
    en = "Harvest unknown: no ledger data over the period. Observed growth is therefore not computed."
  ),
  vr_ecl_st_ok = list(
    fr = "Statut : r\u00e9f\u00e9rence de la r\u00e9gion foresti\u00e8re.",
    en = "Status: forest-region reference."
  ),
  vr_ecl_st_indicatif = list(
    fr = "Statut : indicatif (r\u00e9f\u00e9rence de repli ou synth\u00e9tique).",
    en = "Status: indicative (fallback or synthetic reference)."
  ),
  vr_ecl_st_ser_inconnue = list(
    fr = "Statut : r\u00e9gion foresti\u00e8re inconnue, la r\u00e9f\u00e9rence est prise \u00e0 un niveau plus large.",
    en = "Status: forest region unknown, the reference is taken at a broader level."
  ),
  vr_ecl_st_periode_trop_courte = list(
    fr = "Statut : moins d'un an entre les deux inventaires, p\u00e9riode trop courte.",
    en = "Status: less than one year between the two inventories, period too short."
  ),
  vr_ecl_st_donnees_manquantes = list(
    fr = "Statut : donn\u00e9es manquantes (volume, date, surface ou r\u00e9f\u00e9rence).",
    en = "Status: missing data (volume, date, area or reference)."
  ),
  vr_ecl_renvoi = list(
    fr = "Avec trop peu d'unit\u00e9s \u00e0 comparer, voyez \u00ab Votre parcelle et la croissance libre \u00bb dans Valeur & risque (il faut deux inventaires).",
    en = "With too few units to compare, see \u201cYour plot and free growth\u201d in Value & risk (two inventories are needed)."
  ),
  vr_prod_titre = list(
    fr = "Production de valeur",
    en = "Value production"
  ),
  vr_prod_mesure = list(
    fr = "Accroissement net",
    en = "Net increment"
  ),
  vr_prod_reference = list(
    fr = "Accroissement de r\u00e9f\u00e9rence",
    en = "Reference increment"
  ),
  vr_prod_brut_sain = list(
    fr = "Brut, arbres sains (table de r\u00e9f\u00e9rence).",
    en = "Gross, healthy trees (reference table)."
  ),
  vr_prod_delta = list(
    fr = "Production de valeur \u03b4",
    en = "Value production \u03b4"
  ),
  vr_prod_unite = list(
    fr = "\u20ac/ha/an",
    en = "\u20ac/ha/yr"
  ),
  vr_prod_net_de = list(
    fr = "Net de la mortalit\u00e9 naturelle constat\u00e9e entre les deux inventaires. Les pertes des sinistres exceptionnels d\u00e9clar\u00e9s n'en sont pas retir\u00e9es : elles sont compt\u00e9es \u00e0 part (pertes catastrophiques).",
    en = "Net of the natural mortality observed between the two inventories. The losses from declared exceptional disasters are not removed from it: they are counted separately (catastrophic losses)."
  ),
  vr_prod_net_de_sans_sin = list(
    fr = "Net de la mortalit\u00e9 naturelle constat\u00e9e entre les deux inventaires, et des pertes des sinistres exceptionnels, qui ne peuvent pas en \u00eatre s\u00e9par\u00e9es sans fichier de sinistres.",
    en = "Net of the natural mortality observed between the two inventories, and of the losses from exceptional disasters, which cannot be separated from it without a disasters file."
  ),
  vr_prod_decroissance = list(
    fr = "D\u00e9croissance nette : la valeur du capital diminue.",
    en = "Net decline: the capital value is decreasing."
  ),
  vr_prod_fourchette = list(
    fr = "Fourchette : %s (m\u00e9thode %s)",
    en = "Range: %s (%s method)"
  ),
  vr_prod_non_calc = list(
    fr = "Production non calculable",
    en = "Production not computable"
  ),
  vr_prod_non_calc_acc = list(
    fr = "Production de r\u00e9f\u00e9rence non calculable sans table d'accroissement.",
    en = "Reference production not computable without an increment table."
  ),
  vr_prod_non_calc_un = list(
    fr = "Un seul inventaire : seul le capital est calcul\u00e9.",
    en = "A single inventory: only the capital is computed."
  ),
  vr_prod_non_dispo = list(
    fr = "non disponible",
    en = "not available"
  ),
  vr_prod_sans_sommier = list(
    fr = "Sans sommier : \u03b4 est affich\u00e9 ; le taux de pr\u00e9l\u00e8vement mesur\u00e9 et les ventes sans lot d\u00e9pendent du sommier.",
    en = "Without a ledger: \u03b4 is shown; the measured removal rate and sales without a lot depend on the ledger."
  ),
  vr_prod_info_p4 = list(
    fr = "\u03b4 ne remplace pas le gain en valeur de l'indicateur P4 (rendement net).",
    en = "\u03b4 does not replace the value gain of the P4 indicator (net yield)."
  ),
  vr_prod_st_complet = list(
    fr = "Statut : complet.",
    en = "Status: complete."
  ),
  vr_prod_st_indicatif = list(
    fr = "Statut : indicatif \u2014",
    en = "Status: indicative \u2014"
  ),
  vr_prod_st_sans_second = list(
    fr = "Statut : mode de r\u00e9f\u00e9rence calcul\u00e9, sans r\u00e9serve.",
    en = "Status: reference mode computed, without reservation."
  ),
  vr_prod_st_indic_nu = list(
    fr = "Statut : indicatif.",
    en = "Status: indicative."
  ),
  vr_prod_st_sans_accr = list(
    fr = "Statut : sans table d'accroissement, production non calculable.",
    en = "Status: no increment table, production not computable."
  ),
  vr_prod_st_croiss_nulle = list(
    fr = "Statut : croissance nulle ou n\u00e9gative.",
    en = "Status: zero or negative growth."
  ),
  vr_prod_st_autre = list(
    fr = "Statut : non calculable.",
    en = "Status: not computable."
  ),
  vr_prod_r_comp_non_mes = list(
    fr = "la grille de prix n'a pas de classes de diam\u00e8tre",
    en = "the price grid has no diameter classes"
  ),
  vr_prod_r_vente_sans_vol = list(
    fr = "des ventes n'ont pas de volume",
    en = "some sales have no volume"
  ),
  vr_prod_r_tarif_diff = list(
    fr = "le tarif de cubage diff\u00e8re entre t0 et t1",
    en = "the volume tariff differs between t0 and t1"
  ),
  vr_prod_r_precomptage = list(
    fr = "le pr\u00e9comptage diff\u00e8re entre t0 et t1",
    en = "the pre-count threshold differs between t0 and t1"
  ),
  vr_prod_r_coupes_apres = list(
    fr = "des coupes ont eu lieu apr\u00e8s l'inventaire",
    en = "cuts took place after the inventory"
  ),
  vr_prod_r_accr_neg = list(
    fr = "l'accroissement net est n\u00e9gatif",
    en = "the net increment is negative"
  ),
  vr_prod_r_recrutement = list(
    fr = "recrutement non s\u00e9par\u00e9",
    en = "recruitment not separated"
  ),
  vr_prod_r_defl_ann = list(
    fr = "ann\u00e9e du d\u00e9flateur non publi\u00e9e",
    en = "deflator year not published"
  ),
  vr_prod_r_gradient_neg = list(
    fr = "le gradient de prix est n\u00e9gatif",
    en = "the price gradient is negative"
  ),
  vr_prod_r_ecorce = list(
    fr = "accroissement mesur\u00e9 sous \u00e9corce",
    en = "increment measured under bark"
  ),
  vr_prod_r_prix_apres_t1 = list(
    fr = "des prix sont dat\u00e9s apr\u00e8s t1",
    en = "some prices are dated after t1"
  ),
  vr_prod_r_ess_nouvelle = list(
    fr = "une essence est nouvelle depuis t0",
    en = "a species is new since t0"
  ),
  vr_prod_r_ess_disparue = list(
    fr = "une essence a disparu depuis t0",
    en = "a species has disappeared since t0"
  ),
  vr_prod_r_tarif_absent = list(
    fr = "tarif de cubage absent pour une essence",
    en = "volume tariff missing for a species"
  ),
  vr_prod_r_prix_cl_suiv = list(
    fr = "prix de la classe suivante absent",
    en = "price of the next class missing"
  ),
  vr_prod_r_accr_absent = list(
    fr = "accroissement absent pour une essence ou une classe",
    en = "increment missing for a species or a class"
  ),
  vr_prod_t_effets = list(
    fr = "Effet de volume et effet de composition",
    en = "Volume effect and composition effect"
  ),
  vr_prod_volume = list(
    fr = "Effet de volume",
    en = "Volume effect"
  ),
  vr_prod_composition = list(
    fr = "Effet de composition (bois mieux pay\u00e9s)",
    en = "Composition effect (better-paid timber)"
  ),
  vr_prod_comp_indic = list(
    fr = "indicatif (recrutement non s\u00e9par\u00e9)",
    en = "indicative (recruitment not separated)"
  ),
  vr_prod_comp_non_mes = list(
    fr = "La grille de prix n'a pas de classes de diam\u00e8tre : l'effet de composition n'est pas mesurable.",
    en = "The price grid has no diameter classes: the composition effect cannot be measured."
  ),
  vr_prod_croissance = list(
    fr = "Croissance de la valeur sur la p\u00e9riode : %s",
    en = "Value growth over the period: %s"
  ),
  vr_prod_t_taux_fonct = list(
    fr = "Taux de fonctionnement",
    en = "Operating rate"
  ),
  vr_prod_taux_denom = list(
    fr = "D\u00e9nominateur : %s (%s par hectare)",
    en = "Denominator: %s (%s per hectare)"
  ),
  vr_prod_den_capital_moyen = list(
    fr = "capital moyen de la for\u00eat",
    en = "mean capital of the forest"
  ),
  vr_prod_den_vc_t1 = list(
    fr = "capital \u00e0 la date de l'inventaire",
    en = "capital at the inventory date"
  ),
  vr_prod_taux_r = list(
    fr = "Taux r utilis\u00e9 : %s (source : %s)",
    en = "Rate r used: %s (source: %s)"
  ),
  vr_prod_taux_ecart = list(
    fr = "\u00c9cart : %s",
    en = "Gap: %s"
  ),
  vr_prod_avant_risque = list(
    fr = "avant prise en compte du risque",
    en = "before taking risk into account"
  ),
  vr_prod_t_prelevement = list(
    fr = "Taux de pr\u00e9l\u00e8vement",
    en = "Removal rate"
  ),
  vr_prod_prel_vol = list(
    fr = "en volume",
    en = "by volume"
  ),
  vr_prod_prel_val = list(
    fr = "en valeur",
    en = "by value"
  ),
  vr_prod_prel_repere = list(
    fr = "rep\u00e8re : 100 %",
    en = "benchmark: 100 %"
  ),
  vr_prod_prel_stable = list(
    fr = "lecture : stable",
    en = "reading: stable"
  ),
  vr_prod_prel_capital = list(
    fr = "lecture : capitalisation",
    en = "reading: capital build-up"
  ),
  vr_prod_prel_decap = list(
    fr = "lecture : d\u00e9capitalisation",
    en = "reading: capital depletion"
  ),
  vr_prod_prel_nature = list(
    fr = "Brut, arbres sains, non comparable \u00e0 l'IFN.",
    en = "Gross, healthy trees, not comparable to the NFI."
  ),
  vr_prod_prel_ref = list(
    fr = "de r\u00e9f\u00e9rence",
    en = "reference"
  ),
  vr_prod_t_ecart = list(
    fr = "\u00c9cart r\u00e9f\u00e9rence \u2212 mesur\u00e9",
    en = "Reference \u2212 measured gap"
  ),
  vr_prod_causes = list(
    fr = "Causes : vigueur des arbres sains ; recrutement ; mortalit\u00e9.",
    en = "Causes: vigour of healthy trees; recruitment; mortality."
  ),
  vr_prod_t_cours = list(
    fr = "Effet des cours",
    en = "Effect of price changes"
  ),
  vr_prod_cours_memoire = list(
    fr = "Pour m\u00e9moire, hors du calcul : %s",
    en = "For the record, outside the computation: %s"
  ),
  vr_prod_cours_non_mes = list(
    fr = "Non mesur\u00e9 : pas de prix \u00e0 t0.",
    en = "Not measured: no price at t0."
  ),
  vr_prod_t_classe = list(
    fr = "Par classe de diam\u00e8tre",
    en = "By diameter class"
  ),
  vr_prod_t_ugf = list(
    fr = "Par unit\u00e9 de gestion",
    en = "By management unit"
  ),
  vr_prod_niveau_arbre = list(
    fr = "Niveau : arbre.",
    en = "Level: tree."
  ),
  vr_prod_niveau_classe = list(
    fr = "Niveau : classe de diam\u00e8tre ; ce \u03b4 n'est pas comparable \u00e0 un \u03b4 calcul\u00e9 \u00e0 l'arbre.",
    en = "Level: diameter class; this \u03b4 is not comparable to a \u03b4 computed at tree level."
  ),
  vr_prod_meth_log = list(
    fr = "M\u00e9thode : logarithmique.",
    en = "Method: logarithmic."
  ),
  vr_prod_meth_passage = list(
    fr = "M\u00e9thode : passage \u00e0 la classe.",
    en = "Method: class transition."
  ),
  vr_prod_col_essence = list(
    fr = "Essence",
    en = "Species"
  ),
  vr_prod_col_classe = list(
    fr = "Classe (cm)",
    en = "Class (cm)"
  ),
  vr_prod_col_ugf = list(
    fr = "UGF",
    en = "UGF"
  ),
  vr_prod_col_delta = list(
    fr = "\u03b4 (\u20ac/ha/an)",
    en = "\u03b4 (\u20ac/ha/yr)"
  ),
  vr_prod_col_variation = list(
    fr = "Variation du capital, nette du retrait des ventes non exploit\u00e9es (\u20ac/ha/an)",
    en = "Capital change, net of the removal of unharvested sales (\u20ac/ha/yr)"
  ),
  vr_prod_note_ugf_brut = list(
    fr = "Cette variation est nette ; celle du bilan ci-dessus est brute.",
    en = "This change is net; the one in the balance above is gross."
  ),
  vr_prod_note_pas_parts = list(
    fr = "Pas de parts de volume ni de composition par classe ni par unit\u00e9.",
    en = "No volume or composition shares by class or by unit."
  ),
  vr_ri_r_sans_sinistres = list(
    fr = "aucun sinistre observ\u00e9 (calage du sommier sans objet)",
    en = "no observed claim (ledger calibration not applicable)"
  ),
  vr_ri_r_bilan_absent = list(
    fr = "bilan absent pour le calage du sommier",
    en = "balance missing for the ledger calibration"
  ),
  vr_ri_r_foret_assuree = list(
    fr = "for\u00eat assur\u00e9e : pertes nettes de l'indemnit\u00e9",
    en = "insured forest: losses net of compensation"
  ),
  vr_ri_r_absent = list(
    fr = "pas de calage du sommier",
    en = "no ledger calibration"
  ),
  vr_ri_r_ifn_lecture_echec = list(
    fr = "lecture de l'IFN en \u00e9chec",
    en = "NFI reading failed"
  ),
  vr_ri_decision_nd = list(
    fr = "D\u00e9cision non disponible%s.",
    en = "Decision not available%s."
  ),
  vr_ri_decision_non_traduite = list(
    fr = "d\u00e9cision non traduite (%s)",
    en = "untranslated decision (%s)"
  ),
  vr_ri_src_code_inconnu = list(
    fr = "source non reconnue (%s)",
    en = "unrecognised source (%s)"
  ),
  vr_ri_cs_valeurs = list(
    fr = "Sinistres observ\u00e9s : gravit\u00e9 %s, fr\u00e9quence %s, %s \u00e9v\u00e9nement(s).",
    en = "Observed claims: severity %s, frequency %s, %s event(s)."
  ),
  vr_ri_cs_statut = list(
    fr = "Calage sur le sommier : %s.",
    en = "Ledger calibration: %s."
  ),
  vr_ri_pertes_m3 = list(
    fr = "soit %s m\u00b3",
    en = "i.e. %s m\u00b3"
  ),
  vr_ri_ifn_bouton = list(
    fr = "Charger l'IFN",
    en = "Load the NFI"
  ),
  vr_ri_ifn_aide = list(
    fr = "T\u00e9l\u00e9charge l'export de l'IFN (archive volumineuse) pour caler \u2113 sur la mortalit\u00e9 observ\u00e9e ; jamais lanc\u00e9 automatiquement.",
    en = "Downloads the NFI export (large archive) to calibrate \u2113 on observed mortality; never started automatically."
  ),
  vr_ri_ifn_en_cours = list(
    fr = "Chargement de l'IFN en cours (t\u00e9l\u00e9chargement volumineux)\u2026",
    en = "Loading the NFI (large download)\u2026"
  ),
  vr_ri_ifn_ok = list(
    fr = "IFN charg\u00e9e : mortalit\u00e9 et accroissement mis en cache dans le projet.",
    en = "NFI loaded: mortality and increment cached in the project."
  ),
  vr_ri_ifn_echec = list(
    fr = "Lecture de l'IFN en \u00e9chec : %s",
    en = "NFI reading failed: %s"
  ),
  vr_ri_ifn_charge = list(
    fr = "IFN charg\u00e9 : archive du %s, campagne %s (mis en cache dans le projet le %s, heure de Paris).",
    en = "NFI loaded: archive of %s, campaign %s (cached in the project on %s, Paris time)."
  ),
  vr_ri_ifn_charge_ancien = list(
    fr = "IFN charg\u00e9 (date et campagne inconnues : cache ant\u00e9rieur \u00e0 leur enregistrement).",
    en = "NFI loaded (date and campaign unknown: cache older than their recording)."
  ),
  vr_ri_ifn_recharger_titre = list(
    fr = "Recharger l'IFN ?",
    en = "Reload the NFI?"
  ),
  vr_ri_ifn_recharger_texte = list(
    fr = "L'IFN est d\u00e9j\u00e0 charg\u00e9 pour ce projet. Le recharger relit l'archive (longue, plusieurs minutes) et remplace les tables en cache.",
    en = "The NFI is already loaded for this project. Reloading reads the archive again (long, several minutes) and replaces the cached tables."
  ),
  vr_ri_ifn_recharger_oui = list(
    fr = "Recharger",
    en = "Reload"
  ),
  vr_ri_ifn_cache = list(
    fr = "Tables IFN en cache dans le projet (nemeton %s).",
    en = "NFI tables cached in the project (nemeton %s)."
  ),
  vr_ri_decision_signal = list(
    fr = "D\u00e9cision non affich\u00e9e : sous NDP 3, les donn\u00e9es ne donnent qu'un signal (m\u00eame garde-fou que P4).",
    en = "Decision not shown: below NDP 3 the data only give a signal (same safeguard as P4)."
  ),
  vr_ri_ifn_echec_conserve = list(
    fr = "Rechargement de l'IFN en \u00e9chec, tables pr\u00e9c\u00e9dentes conserv\u00e9es : %s",
    en = "NFI reload failed, previous tables kept: %s"
  ),
  vr_ri_ifn_perime = list(
    fr = "Le cache IFN du projet vient de nemeton %s (install\u00e9 : %s) : il n'est pas utilis\u00e9, rechargez l'IFN.",
    en = "The project's NFI cache comes from nemeton %s (installed: %s): it is not used, reload the NFI."
  ),
  vr_ri_rot_statut = list(
    fr = "Temps de rotation \u2014 statut : %s.",
    en = "Turnover time \u2014 status: %s."
  ),
  vr_ri_titre = list(
    fr = "Risque",
    en = "Risk"
  ),
  vr_ri_indep = list(
    fr = "Les al\u00e9as et les ann\u00e9es sont suppos\u00e9s ind\u00e9pendants.",
    en = "Hazards and years are assumed independent."
  ),
  vr_ri_indicatif = list(
    fr = "Statut indicatif tant que les param\u00e8tres de risque sont provisoires.",
    en = "Indicative status while the risk parameters are provisional."
  ),
  vr_ri_statut = list(
    fr = "Statut du risque : %s.",
    en = "Risk status: %s."
  ),
  vr_ri_statut_complet = list(
    fr = "complet",
    en = "complete"
  ),
  vr_ri_statut_indicatif = list(
    fr = "indicatif",
    en = "indicative"
  ),
  vr_ri_statut_autre = list(
    fr = "autre",
    en = "other"
  ),
  vr_ri_non_dispo = list(
    fr = "non disponible",
    en = "not available"
  ),
  vr_ri_non_dispo_raison = list(
    fr = "non disponible (%s)",
    en = "not available (%s)"
  ),
  vr_ri_t_perte = list(
    fr = "Perte si sinistre",
    en = "Loss if a claim occurs"
  ),
  vr_ri_t_ell = list(
    fr = "Part du capital perdue par an (\u2113), en fourchette",
    en = "Share of capital lost per year (\u2113), as a range"
  ),
  vr_ri_t_decision = list(
    fr = "D\u00e9cision et son incertitude",
    en = "Decision and its uncertainty"
  ),
  vr_ri_t_comptes = list(
    fr = "Pertes du compte d'actifs",
    en = "Losses in the asset account"
  ),
  vr_ri_t_rotation = list(
    fr = "Temps de rotation du capital",
    en = "Capital turnover time"
  ),
  vr_ri_col_ugf = list(
    fr = "UGF",
    en = "Unit"
  ),
  vr_ri_col_alea = list(
    fr = "Al\u00e9a",
    en = "Hazard"
  ),
  vr_ri_col_portee = list(
    fr = "Port\u00e9e",
    en = "Scope"
  ),
  vr_ri_col_perte_ha = list(
    fr = "Perte (\u20ac/ha)",
    en = "Loss (\u20ac/ha)"
  ),
  vr_ri_col_perte_foret = list(
    fr = "Perte pour la for\u00eat (\u20ac)",
    en = "Loss for the forest (\u20ac)"
  ),
  vr_ri_col_bas = list(
    fr = "Bas",
    en = "Low"
  ),
  vr_ri_col_central = list(
    fr = "Central",
    en = "Central"
  ),
  vr_ri_col_haut = list(
    fr = "Haut",
    en = "High"
  ),
  vr_ri_col_mesure = list(
    fr = "Temps",
    en = "Time"
  ),
  vr_ri_al_incendie = list(
    fr = "Incendie",
    en = "Fire"
  ),
  vr_ri_al_tempete = list(
    fr = "Temp\u00eate",
    en = "Storm"
  ),
  vr_ri_al_secheresse_sanitaire = list(
    fr = "S\u00e9cheresse et sanitaire",
    en = "Drought and health"
  ),
  vr_ri_al_abroutissement = list(
    fr = "Abroutissement",
    en = "Browsing"
  ),
  vr_ri_portee_systemique = list(
    fr = "syst\u00e9mique (toute la for\u00eat)",
    en = "systemic (whole forest)"
  ),
  vr_ri_portee_localisee = list(
    fr = "localis\u00e9e (une UGF)",
    en = "localised (one unit)"
  ),
  vr_ri_calage = list(
    fr = "Calage IFN : niveau %s, niveau du fond %s.",
    en = "NFI calibration: level %s, background level %s."
  ),
  vr_ri_calage_non = list(
    fr = "Aucun calage IFN : \u2113 non cal\u00e9 sur la mortalit\u00e9 observ\u00e9e.",
    en = "No NFI calibration: \u2113 is not calibrated on observed mortality."
  ),
  vr_ri_niveau_inconnu = list(
    fr = "non pr\u00e9cis\u00e9",
    en = "not stated"
  ),
  vr_ri_sommier = list(
    fr = "Calage sur le sommier rendu \u00e0 c\u00f4t\u00e9, non inject\u00e9 dans \u2113 ni dans la d\u00e9cision.",
    en = "Ledger calibration returned alongside, not injected into \u2113 nor the decision."
  ),
  vr_ri_p4_deux_jeux = list(
    fr = "En mode p4, les \u2113 ci-dessus sont cal\u00e9s sur l'IFN ; ceux du temps net en valeur (ci-dessous) ne le sont pas. Ce sont deux jeux distincts, \u00e0 ne pas m\u00e9langer.",
    en = "In p4 mode, the \u2113 above are calibrated on the NFI; those of the net time in value (below) are not. They are two separate sets, not to be mixed."
  ),
  vr_ri_decision_affichee = list(
    fr = "D\u00e9cision affich\u00e9e : %s.",
    en = "Decision shown: %s."
  ),
  vr_ri_decision_fourchette = list(
    fr = "Selon \u2113 bas / central / haut : %s / %s / %s.",
    en = "With \u2113 low / central / high: %s / %s / %s."
  ),
  vr_ri_decision_incertaine = list(
    fr = "La d\u00e9cision change selon \u2113 : elle est incertaine.",
    en = "The decision changes with \u2113: it is uncertain."
  ),
  vr_ri_decision_stable = list(
    fr = "La d\u00e9cision ne change pas sur toute la fourchette de \u2113.",
    en = "The decision does not change over the whole range of \u2113."
  ),
  vr_ri_decision_ecart = list(
    fr = "\u00c9cart de rendement net par rapport au taux exig\u00e9 (bas / central / haut) : %s.",
    en = "Net yield gap to the required rate (low / central / high): %s."
  ),
  vr_ri_mode_p4 = list(
    fr = "Mode de \u03b4 : p4 (gain de P4).",
    en = "Mode of \u03b4: p4 (P4 gain)."
  ),
  vr_ri_mode_reference = list(
    fr = "Mode de \u03b4 : r\u00e9f\u00e9rence (table d'accroissement).",
    en = "Mode of \u03b4: reference (increment table)."
  ),
  vr_ri_mode_mesure_avec_sinistres = list(
    fr = "Mode de \u03b4 : mesur\u00e9, sinistres compris dans le flux.",
    en = "Mode of \u03b4: measured, claims included in the flow."
  ),
  vr_ri_mode_mesure_sans_sinistres = list(
    fr = "Mode de \u03b4 : mesur\u00e9, sans fichier de sinistres (borne favorable).",
    en = "Mode of \u03b4: measured, without a claims file (favourable bound)."
  ),
  vr_ri_pertes_cata = list(
    fr = "Pertes catastrophiques",
    en = "Catastrophic losses"
  ),
  vr_ri_pertes_nat = list(
    fr = "Pertes naturelles",
    en = "Natural losses"
  ),
  vr_ri_pertes_source = list(
    fr = "Source des pertes naturelles : %s.",
    en = "Source of natural losses: %s."
  ),
  vr_ri_src_observe = list(
    fr = "observ\u00e9es (sinistres)",
    en = "observed (claims)"
  ),
  vr_ri_src_estime_ifn = list(
    fr = "estim\u00e9es sur l'IFN",
    en = "estimated from the NFI"
  ),
  vr_ri_src_aucune = list(
    fr = "non connue",
    en = "unknown"
  ),
  vr_ri_pertes_nd = list(
    fr = "Non connu : jamais pr\u00e9sent\u00e9 comme z\u00e9ro.",
    en = "Unknown: never shown as zero."
  ),
  vr_ri_limite_d99 = list(
    fr = "Limite connue : un sinistre sans UGF rend la croissance de chaque UGF non disponible.",
    en = "Known limit: a claim without a unit makes the growth of each unit not available."
  ),
  vr_ri_vol = list(
    fr = "En volume (ans)",
    en = "In volume (years)"
  ),
  vr_ri_val = list(
    fr = "En valeur (ans)",
    en = "In value (years)"
  ),
  vr_ri_vol_brut = list(
    fr = "Brut",
    en = "Gross"
  ),
  vr_ri_vol_net_fond = list(
    fr = "Net du fond",
    en = "Net of background mortality"
  ),
  vr_ri_vol_net_risque = list(
    fr = "Net du risque",
    en = "Net of risk"
  ),
  vr_ri_val_reference = list(
    fr = "R\u00e9f\u00e9rence",
    en = "Reference"
  ),
  vr_ri_val_mesure = list(
    fr = "Mesur\u00e9",
    en = "Measured"
  ),
  vr_ri_val_net = list(
    fr = "Net du risque",
    en = "Net of risk"
  ),
  vr_ri_rot_ugf = list(
    fr = "UGF %s",
    en = "Unit %s"
  ),
  vr_ri_rot_aleas = list(
    fr = "Al\u00e9as retir\u00e9s du temps de rotation : %s.",
    en = "Hazards withdrawn from the turnover time: %s."
  ),
  vr_ri_t_blocs = list(
    fr = "Temps de rotation par bloc d'UGF",
    en = "Turnover time by block of management units"
  ),
  vr_ri_col_bloc = list(
    fr = "Bloc (essence principale et type de peuplement)",
    en = "Block (main species and stand type)"
  ),
  vr_ri_col_ugf_comptees = list(
    fr = "UGF compt\u00e9es / total",
    en = "Units counted / total"
  ),
  vr_ri_col_surface = list(
    fr = "Surface couverte / totale",
    en = "Area covered / total"
  ),
  vr_ri_col_statut = list(
    fr = "Statut et raisons",
    en = "Status and reasons"
  ),
  vr_ri_bloc_essence_inconnue = list(
    fr = "essence inconnue",
    en = "unknown species"
  ),
  vr_ri_bloc_type_carhab = list(
    fr = "%s (type d'apr\u00e8s la carte CarHab, non saisi)",
    en = "%s (type taken from the CarHab map, not entered)"
  ),
  vr_ri_bloc_type_inconnu = list(
    fr = "type inconnu",
    en = "unknown type"
  ),
  vr_ri_blocs_limite = list(
    fr = "Chaque temps est une moyenne pond\u00e9r\u00e9e par la surface : un bloc qui m\u00eale 20 et 80 ans \u00e0 surfaces \u00e9gales donne 50.",
    en = "Each time is an area-weighted average: a block mixing 20 and 80 years over equal areas gives 50."
  ),
  vr_ri_blocs_carhab_absent = list(
    fr = "Pour compl\u00e9ter les types manquants, chargez CarHab dans Atlas > Station (bouton \u00ab Charger CarHab \u00bb).",
    en = "To fill the missing types, load CarHab in Atlas > Station (\"Load CarHab\" button)."
  ),
  vr_ri_blocs_carhab_sans_physio = list(
    fr = "La carte CarHab charg\u00e9e ne donne pas de physionomie (for\u00eat, lande, etc.) : les types non saisis restent inconnus.",
    en = "The loaded CarHab map gives no physiognomy (forest, heath, etc.): stand types not entered remain unknown."
  ),
  vr_ri_blocs_coeur = list(
    fr = "Le temps de rotation par bloc demande une version plus r\u00e9cente du paquet nemeton.",
    en = "The turnover time by block needs a newer version of the nemeton package."
  ),
  vr_ri_blocs_erreur = list(
    fr = "Le temps de rotation par bloc n'a pas pu \u00eatre calcul\u00e9.",
    en = "The turnover time by block could not be computed."
  ),
  vr_ri_r_ugf_exclues = list(
    fr = "certaines UGF du bloc ne sont pas compt\u00e9es",
    en = "some units of the block are not counted"
  ),
  vr_ri_r_aucune_ugf_comptee = list(
    fr = "aucune UGF du bloc n'a pu \u00eatre compt\u00e9e",
    en = "no unit of the block could be counted"
  ),
  vr_ri_rot_abroutissement = list(
    fr = "Hors mode p4, l'abroutissement est exclu de la rotation par d\u00e9faut.",
    en = "Outside p4 mode, browsing is excluded from the turnover by default."
  ),
  vr_ri_rot_p4_aleas = list(
    fr = "En mode p4, tous les al\u00e9as sont retir\u00e9s du temps net en valeur, abroutissement compris ; le temps en volume retire les al\u00e9as de la rotation (sans l'abroutissement par d\u00e9faut).",
    en = "In p4 mode, all hazards are withdrawn from the net time in value, browsing included; the time in volume withdraws the rotation hazards (browsing excluded by default)."
  ),
  vr_ri_rot_p4_val = list(
    fr = "En mode p4, la part du capital perdue par an (\u2113) utilis\u00e9e pour le temps net en valeur n'est pas cal\u00e9e, m\u00eame si l'IFN est fournie ; le temps en volume, la mortalit\u00e9 de fond et le niveau restent cal\u00e9s.",
    en = "In p4 mode, the share of capital lost per year (\u2113) used for the net time in value is not calibrated, even if the NFI is supplied; the time in volume, the background mortality and the level stay calibrated."
  ),
  vr_ri_rot_mfond = list(
    fr = "Mortalit\u00e9 de fond retir\u00e9e : %s par an (niveau %s).",
    en = "Background mortality withdrawn: %s per year (level %s)."
  ),
  vr_ri_rot_prix_classe = list(
    fr = "Prix de classe par qualit\u00e9 non appliqu\u00e9 : le temps de r\u00e9f\u00e9rence est calcul\u00e9 au delta et au capital de l'UGF, sans le prix pond\u00e9r\u00e9.",
    en = "Class price by quality not applied: the reference time is computed at the unit's delta and capital, without the weighted price."
  ),
  vr_ri_rot_source_acc = list(
    fr = "Table d'accroissement : %s.",
    en = "Increment table: %s."
  ),
  vr_ri_err_titre = list(
    fr = "Risque non calculable",
    en = "Risk not computable"
  ),
  vr_ri_err_coeur = list(
    fr = "Le c\u0153ur nemeton install\u00e9 est trop ancien pour le risque (il faut nemeton >= 2026.12.12) : mettez-le \u00e0 jour.",
    en = "The installed nemeton core is too old for risk (nemeton >= 2026.12.12 is needed): update it."
  ),
  vr_ri_err_sans_ugf = list(
    fr = "Aucune UGF ne d\u00e9clare de vocation avec un capital et un gain : le risque n'est pas calculable.",
    en = "No unit declares a vocation with a capital and a gain: risk is not computable."
  ),
  vr_ri_err_autre = list(
    fr = "Le calcul du risque a \u00e9chou\u00e9.",
    en = "The risk computation failed."
  ),
  vr_ri_err_rotation = list(
    fr = "Le temps de rotation n'a pas pu \u00eatre calcul\u00e9 pour : %s.",
    en = "The turnover time could not be computed for: %s."
  ),
  vr_ri_raison_inconnue = list(
    fr = "raison non traduite (%s)",
    en = "untranslated reason (%s)"
  ),
  vr_ri_r_prix_classe_non_applique = list(
    fr = "prix de classe par qualit\u00e9 non appliqu\u00e9",
    en = "class price by quality not applied"
  ),
  vr_ri_r_second_inventaire_absent = list(
    fr = "un seul inventaire : pas de temps mesur\u00e9",
    en = "only one inventory: no measured time"
  ),
  vr_ri_r_qualite_non_ventilee = list(
    fr = "volumes non ventil\u00e9s par qualit\u00e9",
    en = "volumes not split by quality"
  ),
  vr_ri_r_table_accroissement_absente = list(
    fr = "pas de table d'accroissement",
    en = "no increment table"
  ),
  vr_ri_r_mercuriale_classe_qualite_absente = list(
    fr = "mercuriale par classe et qualit\u00e9 absente",
    en = "price list by class and quality missing"
  ),
  vr_ri_r_mercuriale_colonnes_absentes = list(
    fr = "colonnes de la mercuriale absentes",
    en = "price list columns missing"
  ),
  vr_ri_r_prix_mercuriale_differents = list(
    fr = "prix de la mercuriale diff\u00e9rents de ceux de la production",
    en = "price list differs from the production prices"
  ),
  vr_ri_r_delta_reference_absent = list(
    fr = "\u03b4 de r\u00e9f\u00e9rence absent",
    en = "reference \u03b4 missing"
  ),
  vr_ri_r_donnee_absente = list(
    fr = "donn\u00e9e absente",
    en = "missing data"
  ),
  vr_ri_r_rotation_infinie = list(
    fr = "rotation infinie (flux nul)",
    en = "infinite turnover (zero flow)"
  ),
  vr_ri_r_production_absente = list(
    fr = "production absente",
    en = "production missing"
  ),
  vr_ri_r_volume_absent = list(
    fr = "volume absent",
    en = "volume missing"
  ),
  vr_ri_r_ugf_sans_volume = list(
    fr = "UGF sans volume",
    en = "unit without volume"
  ),
  vr_ri_r_ugf_sans_risque = list(
    fr = "UGF sans risque calcul\u00e9",
    en = "unit without computed risk"
  ),
  vr_ri_r_part_perdue_volume_absente = list(
    fr = "part perdue en volume absente (la part en valeur sert de borne haute)",
    en = "loss share in volume missing (the share in value is an upper bound)"
  ),
  vr_ri_r_production_synthetique = list(
    fr = "production synth\u00e9tique",
    en = "synthetic production"
  ),
  vr_ri_r_accroissement_sains_borne_haute = list(
    fr = "accroissement des arbres sains : borne haute",
    en = "increment of healthy trees: upper bound"
  ),
  vr_ri_r_pertes_catastrophiques_dans_delta = list(
    fr = "pertes catastrophiques d\u00e9j\u00e0 dans \u03b4",
    en = "catastrophic losses already in \u03b4"
  ),
  vr_ri_r_mortalite_ignoree_mode_p4 = list(
    fr = "mortalit\u00e9 ignor\u00e9e en mode p4 (\u2113 du temps net en valeur non cal\u00e9s)",
    en = "mortality ignored in p4 mode (\u2113 of the net time in value not calibrated)"
  ),
  vr_ri_r_ifn_mortalite_absente = list(
    fr = "table de mortalit\u00e9 IFN absente",
    en = "NFI mortality table missing"
  ),
  vr_ri_r_lambda_provisoire = list(
    fr = "fr\u00e9quences \u03bb provisoires",
    en = "provisional frequencies \u03bb"
  ),
  vr_ri_r_essence_sans_correspondance = list(
    fr = "essence sans correspondance ESPAR",
    en = "species without ESPAR match"
  ),
  vr_ri_r_ser_inconnue = list(
    fr = "SER inconnue",
    en = "unknown SER"
  ),
  vr_ri_r_calage_absent = list(
    fr = "calage absent",
    en = "calibration missing"
  ),
  vr_ri_r_calage_non_injecte_dans_ell = list(
    fr = "calage du sommier non inject\u00e9 dans \u2113",
    en = "ledger calibration not injected into \u2113"
  ),
  vr_ri_r_r_ref_provisoire = list(
    fr = "vuln\u00e9rabilit\u00e9 de r\u00e9f\u00e9rence provisoire (R_ref = 50)",
    en = "provisional reference vulnerability (R_ref = 50)"
  ),
  vr_ri_r_delta_reference_brut = list(
    fr = "\u03b4 de r\u00e9f\u00e9rence brut",
    en = "gross reference \u03b4"
  ),
  vr_ri_r_delta_absent = list(
    fr = "\u03b4 absent",
    en = "\u03b4 missing"
  ),
  vr_ri_r_periode_observation_absente = list(
    fr = "p\u00e9riode d'observation absente",
    en = "observation period missing"
  ),
  vr_ri_r_fichier_non_exhaustif = list(
    fr = "fichier de sinistres non exhaustif",
    en = "claims file not exhaustive"
  ),
  vr_prod_av_acc_absent = list(
    fr = "L'accroissement manque pour une essence ou une classe : le r\u00e9sultat correspondant n'est pas disponible.",
    en = "The increment is missing for a species or a class: the matching result is not available."
  ),
  vr_prod_av_cl_sans_prix = list(
    fr = "Des classes de diam\u00e8tre n'ont pas de prix.",
    en = "Some diameter classes have no price."
  ),
  vr_prod_av_ess_nouvelle = list(
    fr = "Une essence est nouvelle depuis t0.",
    en = "A species is new since t0."
  ),
  vr_prod_av_ess_hors_inv = list(
    fr = "La table d'accroissement porte sur une essence absente de l'inventaire.",
    en = "The increment table covers a species absent from the inventory."
  ),
  vr_prod_av_precomptage = list(
    fr = "Le seuil de pr\u00e9comptage diff\u00e8re entre les deux inventaires.",
    en = "The pre-count threshold differs between the two inventories."
  ),
  vr_prod_err_acc_colonne = list(
    fr = "La table d'accroissement n'a pas toutes les colonnes obligatoires.",
    en = "The increment table lacks some mandatory columns."
  ),
  vr_prod_err_acc_invalide = list(
    fr = "La table d'accroissement contient une valeur n\u00e9gative, non finie ou hors \u00e9num\u00e9ration.",
    en = "The increment table contains a negative, non-finite or out-of-list value."
  ),
  vr_prod_err_tarif = list(
    fr = "Le tarif de cubage est invalide.",
    en = "The volume tariff is invalid."
  ),
  vr_prod_err_coeur = list(
    fr = "La production de valeur demande une version plus r\u00e9cente de nemeton (>= 2026.12.11).",
    en = "Value production needs a newer version of nemeton (>= 2026.12.11)."
  ),
  vr_prod_err_autre = list(
    fr = "Le calcul de la production de valeur a \u00e9chou\u00e9.",
    en = "The value production computation failed."
  ),
  # --- Valeur & risque : vue Scenarios (spec 076 lot 4, mission 263) ---
  vr_sc_titre = list(
    fr = "Sc\u00e9narios",
    en = "Scenarios"
  ),
  vr_sc_indep = list(
    fr = "Les al\u00e9as et les ann\u00e9es sont suppos\u00e9s ind\u00e9pendants, y compris vis-\u00e0-vis du climat.",
    en = "Hazards and years are assumed independent, including with respect to climate."
  ),
  vr_sc_indicatif = list(
    fr = "Statut indicatif : les param\u00e8tres du sc\u00e9nario sont provisoires.",
    en = "Indicative status: the scenario parameters are provisional."
  ),
  vr_sc_statut = list(
    fr = "Statut : %s.",
    en = "Status: %s."
  ),
  vr_sc_non_dispo = list(
    fr = "non disponible",
    en = "not available"
  ),
  vr_sc_non_dispo_raison = list(
    fr = "non disponible (%s)",
    en = "not available (%s)"
  ),
  vr_sc_raison_inconnue = list(
    fr = "raison non traduite (%s)",
    en = "untranslated reason (%s)"
  ),
  vr_sc_sans_risque = list(
    fr = "Les sc\u00e9narios partent de la vue Risque : calculez d'abord le bilan et le risque.",
    en = "Scenarios start from the Risk view: compute the balance and the risk first."
  ),
  vr_sc_err_titre = list(
    fr = "Sc\u00e9nario non calculable.",
    en = "Scenario not computable."
  ),
  vr_sc_err_coeur = list(
    fr = "Le c\u0153ur nemeton install\u00e9 est trop ancien (2026.12.15 requis).",
    en = "The installed nemeton core is too old (2026.12.15 required)."
  ),
  vr_sc_err_autre = list(
    fr = "Le c\u0153ur a refus\u00e9 l'entr\u00e9e : %s",
    en = "The core rejected the input: %s"
  ),
  vr_sc_col_ugf = list(
    fr = "UGF",
    en = "Unit"
  ),
  vr_sc_col_mesure = list(
    fr = "Mesure",
    en = "Measure"
  ),
  vr_sc_col_valeur = list(
    fr = "Valeur",
    en = "Value"
  ),
  vr_sc_t_climat = list(
    fr = "Climat : coefficient climatique en deux sc\u00e9narios",
    en = "Climate: climate coefficient in two scenarios"
  ),
  vr_sc_climat_expl = list(
    fr = "Le coefficient climatique ne touche que la croissance : ni les prix, ni la fr\u00e9quence des al\u00e9as, ni leur gravit\u00e9.",
    en = "The climate coefficient only affects growth: neither prices, nor hazard frequency, nor severity."
  ),
  vr_sc_sc_central = list(
    fr = "central (k = 1)",
    en = "central (k = 1)"
  ),
  vr_sc_sc_tendance_observee = list(
    fr = "tendance observ\u00e9e",
    en = "observed trend"
  ),
  vr_sc_sc_climat_degrade = list(
    fr = "climat d\u00e9grad\u00e9",
    en = "degraded climate"
  ),
  vr_sc_sc_crise = list(
    fr = "crise",
    en = "crisis"
  ),
  vr_sc_sc_tendance_aide = list(
    fr = "Tendance observ\u00e9e (k = %s) : d\u00e9riv\u00e9e de deux communiqu\u00e9s de l'IGN (2023 et 2024), m\u00eame producteur, donc pas deux sources ind\u00e9pendantes ; valeur nationale, toutes essences.",
    en = "Observed trend (k = %s): derived from two IGN releases (2023 and 2024), same producer, hence not two independent sources; national value, all species."
  ),
  vr_sc_sc_degrade_aide = list(
    fr = "Climat d\u00e9grad\u00e9 (k = %s) : provisoire, sans source, r\u00e9glable.",
    en = "Degraded climate (k = %s): provisional, unsourced, adjustable."
  ),
  vr_sc_col_scenario = list(
    fr = "Sc\u00e9nario",
    en = "Scenario"
  ),
  vr_sc_col_k = list(
    fr = "Coefficient climatique",
    en = "Climate coefficient"
  ),
  vr_sc_col_delta_k = list(
    fr = "Gain \u00d7 k (\u20ac/ha/an)",
    en = "Gain \u00d7 k (\u20ac/ha/yr)"
  ),
  vr_sc_col_ecart = list(
    fr = "\u00c9cart",
    en = "Gap"
  ),
  vr_sc_col_decision = list(
    fr = "D\u00e9cision",
    en = "Decision"
  ),
  vr_sc_col_tnet = list(
    fr = "Temps net (ans)",
    en = "Net time (yrs)"
  ),
  vr_sc_col_kbascule = list(
    fr = "k de bascule (capitaliser / r\u00e9colter)",
    en = "Switch k (capitalise / harvest)"
  ),
  vr_sc_t_crise = list(
    fr = "Test de crise : sinistre et baisse des cours",
    en = "Crisis test: disaster and price drop"
  ),
  vr_sc_crise_sep = list(
    fr = "La perte physique et l'effet des cours sont s\u00e9par\u00e9s et ne s'additionnent jamais.",
    en = "The physical loss and the effect of prices are separate and never added."
  ),
  vr_sc_crise_alea = list(
    fr = "Al\u00e9a retenu : %s (%s), part emport\u00e9e d = %s.",
    en = "Hazard used: %s (%s), share lost d = %s."
  ),
  vr_sc_crise_perte_phys = list(
    fr = "Perte physique (bois emport\u00e9, \u20ac/ha)",
    en = "Physical loss (wood lost, \u20ac/ha)"
  ),
  vr_sc_crise_effet_cours = list(
    fr = "Effet des cours (bois sain restant, temporaire, \u20ac/ha)",
    en = "Effect of prices (sound wood left, temporary, \u20ac/ha)"
  ),
  vr_sc_crise_pi = list(
    fr = "Baisse des cours \u03c0",
    en = "Price drop \u03c0"
  ),
  vr_sc_crise_duree_pi = list(
    fr = "Dur\u00e9e de la baisse (ans)",
    en = "Duration of the drop (yrs)"
  ),
  vr_sc_crise_manque = list(
    fr = "Manque \u00e0 gagner sur la croissance (\u20ac/ha)",
    en = "Growth shortfall (\u20ac/ha)"
  ),
  vr_sc_crise_reconst = list(
    fr = "Temps de reconstitution (ans)",
    en = "Reconstitution time (yrs)"
  ),
  vr_sc_crise_sens = list(
    fr = "Sensibilit\u00e9 \u00e0 la dur\u00e9e de la baisse",
    en = "Sensitivity to the duration of the drop"
  ),
  vr_sc_crise_sens_ligne = list(
    fr = "%s ans : manque \u00e0 gagner %s",
    en = "%s yrs: shortfall %s"
  ),
  vr_sc_crise_carbone = list(
    fr = "Carbone du sinistre (tCO\u2082/ha)",
    en = "Disaster carbon (tCO\u2082/ha)"
  ),
  vr_sc_portee_systemique = list(
    fr = "syst\u00e9mique",
    en = "systemic"
  ),
  vr_sc_portee_localisee = list(
    fr = "localis\u00e9e",
    en = "localised"
  ),
  vr_sc_t_traine = list(
    fr = "Dur\u00e9e de rotation simul\u00e9e : la tra\u00eene",
    en = "Simulated rotation time: the tail"
  ),
  vr_sc_sim_bouton = list(
    fr = "Lancer la simulation",
    en = "Run the simulation"
  ),
  vr_sc_sim_en_cours = list(
    fr = "Simulation en cours (%s histoires)\u2026",
    en = "Simulation running (%s histories)\u2026"
  ),
  vr_sc_sim_graine = list(
    fr = "Graine (vide = tir\u00e9e au hasard)",
    en = "Seed (empty = random)"
  ),
  vr_sc_sim_fourchette = list(
    fr = "Fourchette bas / central / haut",
    en = "Low / central / high range"
  ),
  vr_sc_r_scenario_aleas_enchaines = list(
    fr = "Al\u00e9as encha\u00een\u00e9s : apr\u00e8s une temp\u00eate ou une s\u00e9cheresse, le risque de d\u00e9p\u00e9rissement par la s\u00e9cheresse est relev\u00e9 pendant quelques ann\u00e9es.",
    en = "Chained hazards: after a storm or a drought, the risk of drought dieback is raised for a few years."
  ),
  vr_sc_r_scenario_sans_cible = list(
    fr = "Le sc\u00e9nario ne change rien ici : aucun risque de d\u00e9p\u00e9rissement par la s\u00e9cheresse n'est tir\u00e9 pour ce peuplement.",
    en = "The scenario changes nothing here: no drought dieback risk is drawn for this stand."
  ),
  vr_sc_scen_choix = list(
    fr = "Encha\u00eenement des sinistres",
    en = "Chaining of disasters"
  ),
  vr_sc_scen_indep = list(
    fr = "Ind\u00e9pendants (d\u00e9faut)",
    en = "Independent (default)"
  ),
  vr_sc_scen_enchaines = list(
    fr = "Al\u00e9as encha\u00een\u00e9s",
    en = "Chained hazards"
  ),
  vr_sc_scen_mult = list(
    fr = "Sensibilit\u00e9 : multiplicateur du risque, de %g \u00e0 %g (vide = %g)",
    en = "Sensitivity: risk multiplier, %g to %g (empty = %g)"
  ),
  vr_sc_scen_indispo = list(
    fr = "Le sc\u00e9nario \u00ab al\u00e9as encha\u00een\u00e9s \u00bb n'est pas disponible avec la version install\u00e9e de nemeton : mettez-la \u00e0 jour.",
    en = "The \u201cchained hazards\u201d scenario is not available with the installed version of nemeton: update it."
  ),
  vr_sc_scen_affiche = list(
    fr = "Sc\u00e9nario affich\u00e9 : al\u00e9as encha\u00een\u00e9s (multiplicateur %s).",
    en = "Scenario shown: chained hazards (multiplier %s)."
  ),
  vr_sc_scen_provisoire = list(
    fr = "Param\u00e8tres provisoires : cal\u00e9s sur trois \u00e9v\u00e9nements, sur l'\u00e9pic\u00e9a.",
    en = "Provisional parameters: calibrated on three events, on spruce."
  ),
  vr_sc_scen_cmp_titre = list(
    fr = "Ce que change l'encha\u00eenement (m\u00eame graine : %d ; multiplicateur %s)",
    en = "What chaining changes (same seed: %d; multiplier %s)"
  ),
  vr_sc_scen_cmp_graine = list(
    fr = "Pour comparer, lancez la simulation avec chacun des deux choix en gardant la m\u00eame graine.",
    en = "To compare, run the simulation with each of the two choices, keeping the same seed."
  ),
  vr_sc_scen_ecart = list(
    fr = "\u00c9cart",
    en = "Difference"
  ),
  vr_sc_scen_l_sinistres = list(
    fr = "Sinistres touchant toute la for\u00eat sur %s ans (moyenne par histoire)",
    en = "Forest-wide disasters over %s years (mean per history)"
  ),
  vr_sc_scen_l_mediane = list(
    fr = "Dur\u00e9e m\u00e9diane de rotation (ans)",
    en = "Median rotation time (yrs)"
  ),
  vr_sc_scen_l_prudence = list(
    fr = "Seuil de prudence (ans)",
    en = "Prudence threshold (yrs)"
  ),
  vr_sc_scen_l_censure = list(
    fr = "Histoires au-del\u00e0 de l'horizon (%, \u00e9cart en points)",
    en = "Histories beyond the horizon (%, difference in points)"
  ),
  vr_sc_err_mult_p = list(
    fr = "Le multiplicateur doit \u00eatre compris entre %g et %g.",
    en = "The multiplier must be between %g and %g."
  ),
  vr_sc_sim_attente = list(
    fr = "La simulation ne part pas seule : lancez-la avec le bouton.",
    en = "The simulation does not start by itself: run it with the button."
  ),
  vr_sc_sim_graine_aff = list(
    fr = "Graine : %s \u2014 %s histoires \u2014 erreur de Monte-Carlo sur la moyenne : %s ans.",
    en = "Seed: %s \u2014 %s histories \u2014 Monte Carlo error on the mean: %s yrs."
  ),
  vr_sc_sim_exp1 = list(
    fr = "Chaque histoire tire les sinistres ann\u00e9e apr\u00e8s ann\u00e9e.",
    en = "Each history draws disasters year after year."
  ),
  vr_sc_sim_exp2 = list(
    fr = "La m\u00e9diane est la dur\u00e9e atteinte une fois sur deux ; le seuil de prudence est la dur\u00e9e tenue neuf fois sur dix.",
    en = "The median is the duration reached one time in two; the prudence threshold is the duration held nine times in ten."
  ),
  vr_sc_sim_exp3 = list(
    fr = "La queue \u00e0 droite, ce sont les histoires aux sinistres r\u00e9p\u00e9t\u00e9s.",
    en = "The right-hand tail is the histories with repeated disasters."
  ),
  vr_sc_sim_axe_x = list(
    fr = "Dur\u00e9e de rotation (ans)",
    en = "Rotation time (yrs)"
  ),
  vr_sc_sim_axe_y = list(
    fr = "Histoires",
    en = "Histories"
  ),
  vr_sc_sim_repere_sans = list(
    fr = "sans sinistre",
    en = "no disaster"
  ),
  vr_sc_sim_repere_mediane = list(
    fr = "m\u00e9diane",
    en = "median"
  ),
  vr_sc_sim_repere_prudence = list(
    fr = "seuil de prudence (9 fois sur 10)",
    en = "prudence threshold (9 times in 10)"
  ),
  vr_sc_sim_repere_ligne = list(
    fr = "%s : %s ans",
    en = "%s: %s yrs"
  ),
  vr_sc_sim_queue = list(
    fr = "70 ans et plus",
    en = "70 years and over"
  ),
  vr_sc_sim_censure = list(
    fr = "Part des histoires sans rotation avant l'horizon : %s.",
    en = "Share of histories without rotation before the horizon: %s."
  ),
  vr_sc_sim_sans_syst = list(
    fr = "Part sans sinistre syst\u00e9mique : %s (intervalle de Wilson %s \u2013 %s).",
    en = "Share without systemic disaster: %s (Wilson interval %s \u2013 %s)."
  ),
  vr_sc_col_nb_sin = list(
    fr = "Nombre de sinistres",
    en = "Number of disasters"
  ),
  vr_sc_col_part = list(
    fr = "Part des histoires",
    en = "Share of histories"
  ),
  vr_sc_col_rot_med = list(
    fr = "Rotation m\u00e9diane (ans)",
    en = "Median rotation (yrs)"
  ),
  vr_sc_sim_valeur = list(
    fr = "Valeur : perte annuelle moyenne %s (%s du capital par an).",
    en = "Value: mean annual loss %s (%s of capital per year)."
  ),
  vr_sc_sim_volume_nd = list(
    fr = "Volume non disponible : la valeur n'est jamais pr\u00e9sent\u00e9e sous le libell\u00e9 volume.",
    en = "Volume not available: the value is never shown under the volume label."
  ),
  vr_sc_sim_borne_fav = list(
    fr = "Seule la borne favorable T = K/G est rendue : %s ans.",
    en = "Only the favourable bound T = K/G is returned: %s yrs."
  ),
  vr_sc_sim_non_simule = list(
    fr = "Mesure sans sinistres : non simul\u00e9e.",
    en = "Measure without disasters: not simulated."
  ),
  vr_sc_sim_fourchette_t = list(
    fr = "Fourchette (\u00e9cart des jeux bas / central / haut)",
    en = "Range (low / central / high sets)"
  ),
  vr_sc_sim_jeu = list(
    fr = "Jeu %s : m\u00e9diane %s, seuil de prudence %s",
    en = "Set %s: median %s, prudence threshold %s"
  ),
  vr_sc_sim_jeu_bas = list(
    fr = "bas",
    en = "low"
  ),
  vr_sc_sim_jeu_central = list(
    fr = "central",
    en = "central"
  ),
  vr_sc_sim_jeu_haut = list(
    fr = "haut",
    en = "high"
  ),
  vr_sc_t_regret = list(
    fr = "Tableau de regret",
    en = "Regret table"
  ),
  vr_sc_regret_info = list(
    fr = "Le regret est une information, pas une recommandation. Le minimax d\u00e9pend des options propos\u00e9es : ajouter une option peut changer le classement des autres.",
    en = "Regret is information, not a recommendation. The minimax depends on the options proposed: adding an option can change the ranking of the others."
  ),
  vr_sc_regret_ignore = list(
    fr = "Frais de vente, imp\u00f4ts, reboisement et am\u00e9nit\u00e9s sont ignor\u00e9s.",
    en = "Selling costs, taxes, reforestation and amenities are ignored."
  ),
  vr_sc_regret_h = list(
    fr = "Richesse \u00e0 l'horizon de %s ans (\u20ac/ha) ; regret = ce que l'on perd par rapport \u00e0 la meilleure option du sc\u00e9nario.",
    en = "Wealth at the %s-year horizon (\u20ac/ha); regret = what is lost against the best option of the scenario."
  ),
  vr_sc_regret_w = list(
    fr = "Richesse W",
    en = "Wealth W"
  ),
  vr_sc_regret_r = list(
    fr = "Regret",
    en = "Regret"
  ),
  vr_sc_col_option = list(
    fr = "Option",
    en = "Option"
  ),
  vr_sc_col_regret_max = list(
    fr = "Regret maximal",
    en = "Maximum regret"
  ),
  vr_sc_regret_min = list(
    fr = "Option de regret maximal le plus faible : %s.",
    en = "Option with the lowest maximum regret: %s."
  ),
  vr_sc_regret_ex = list(
    fr = "Ex \u00e6quo : %s.",
    en = "Tie: %s."
  ),
  vr_sc_regret_nc = list(
    fr = "Matrice non calculable : toute la matrice est non disponible (%s).",
    en = "Matrix not computable: the whole matrix is not available (%s)."
  ),
  vr_sc_regret_sans_classes = list(
    fr = "Aucune classe de diam\u00e8tre avec capital dans la production de valeur : tableau non calculable.",
    en = "No diameter class with capital in the value production: table not computable."
  ),
  vr_sc_regret_hyp = list(
    fr = "Hypoth\u00e8ses : taux r = %s, part emport\u00e9e par le sinistre d = %s.",
    en = "Assumptions: rate r = %s, share lost to the disaster d = %s."
  ),
  vr_sc_opt_capitaliser = list(
    fr = "tout garder (capitaliser)",
    en = "keep everything (capitalise)"
  ),
  vr_sc_opt_recolter_tout = list(
    fr = "tout r\u00e9colter",
    en = "harvest everything"
  ),
  vr_sc_opt_recolter = list(
    fr = "r\u00e9colter la classe %s",
    en = "harvest class %s"
  ),
  vr_sc_opt_mixte = list(
    fr = "mixte (part r\u00e9colt\u00e9e %s)",
    en = "mixed (harvested share %s)"
  ),
  vr_sc_t_bilan = list(
    fr = "Bilan \u00e9largi : carbone et biodiversit\u00e9",
    en = "Extended balance: carbon and biodiversity"
  ),
  vr_sc_bilan_note = list(
    fr = "Le bilan bois ne change pas ; le carbone et la biodiversit\u00e9 ne s'additionnent \u00e0 rien.",
    en = "The timber balance is unchanged; carbon and biodiversity add up to nothing."
  ),
  vr_sc_carbone_aerien = list(
    fr = "Carbone a\u00e9rien seul : sol, lani\u00e8re et racines exclus ; les arbres vivants ne font que 45 % du carbone de l'\u00e9cosyst\u00e8me.",
    en = "Above-ground carbon only: soil, litter and roots excluded; living trees are only 45% of ecosystem carbon."
  ),
  vr_sc_carbone_stock = list(
    fr = "Stock a\u00e9rien : %s tC/ha au d\u00e9but, %s tC/ha \u00e0 la fin.",
    en = "Above-ground stock: %s tC/ha at start, %s tC/ha at end."
  ),
  vr_sc_carbone_dc = list(
    fr = "Variation \u0394C : %s tCO\u2082.",
    en = "Change \u0394C: %s tCO\u2082."
  ),
  vr_sc_carbone_valeur = list(
    fr = "Valeur de r\u00e9f\u00e9rence en euros de %s.",
    en = "Reference value in %s euros."
  ),
  vr_sc_carbone_valeur_info = list(
    fr = "Valeur avant d\u00e9flateur : %s. Ce n'est pas un revenu.",
    en = "Value before deflator: %s. This is not income."
  ),
  vr_sc_carbone_ign = list(
    fr = "Contr\u00f4le IGN : %s du stock de r\u00e9f\u00e9rence de %s tC/ha (jamais bloquant).",
    en = "IGN check: %s of the reference stock of %s tC/ha (never blocking)."
  ),
  vr_sc_t_prix = list(
    fr = "Trois prix du carbone, trois sens",
    en = "Three carbon prices, three meanings"
  ),
  vr_sc_prix_lbc = list(
    fr = "Label bas-carbone : %s \u20ac/tCO\u2082 en moyenne, de %s \u00e0 %s en for\u00eat.",
    en = "Low-carbon label: %s \u20ac/tCO\u2082 on average, %s to %s in forests."
  ),
  vr_sc_prix_ets = list(
    fr = "Quota europ\u00e9en (observation du %s) : %s \u20ac/tCO\u2082, pour m\u00e9moire : la for\u00eat est hors march\u00e9.",
    en = "EU quota (observation of %s): %s \u20ac/tCO\u2082, for reference: forests are outside the market."
  ),
  vr_sc_prix_edition = list(
    fr = "\u00c9dition du prix du carbone",
    en = "Carbon price edition"
  ),
  vr_sc_ed_lbc = list(
    fr = "Label bas-carbone (par d\u00e9faut)",
    en = "Low-carbon label (default)"
  ),
  vr_sc_prix_espere = list(
    fr = "Ce que le propri\u00e9taire peut esp\u00e9rer toucher : %s \u20ac/tCO\u2082 (Label bas-carbone, prix retenu par d\u00e9faut).",
    en = "What the owner can hope to receive: %s \u20ac/tCO\u2082 (low-carbon label, default price)."
  ),
  vr_sc_prix_retenu = list(
    fr = "Prix retenu : %s \u20ac/tCO\u2082 (%s), choisi \u00e0 l'\u00e9cran.",
    en = "Price used: %s \u20ac/tCO\u2082 (%s), chosen on screen."
  ),
  vr_sc_prix_porteur = list(
    fr = "Part qui revient au porteur de projet : %s du prix du Label bas-carbone.",
    en = "Share going to the project holder: %s of the low-carbon label price."
  ),
  vr_sc_prix_collectivite = list(
    fr = "Valeur pour la collectivit\u00e9 (action pour le climat) : %s \u20ac/tCO\u2082, en euros de %s.",
    en = "Value for the community (climate action): %s \u20ac/tCO\u2082, in %s euros."
  ),
  vr_sc_prix_collectivite_nd = list(
    fr = "Valeur pour la collectivit\u00e9 (action pour le climat) : non disponible",
    en = "Value for the community (climate action): not available"
  ),
  vr_sc_sim_volume_t = list(
    fr = "En volume (m\u00b3/ha, ann\u00e9es)",
    en = "In volume (m\u00b3/ha, years)"
  ),
  vr_sc_sim_volume_perte = list(
    fr = "Perte annuelle moyenne : %s m\u00b3/ha/an (%s du capital en volume, %s m\u00b3/ha).",
    en = "Mean annual loss: %s m\u00b3/ha/yr (%s of the volume capital, %s m\u00b3/ha)."
  ),
  vr_sc_sim_volume_borne = list(
    fr = "Borne haute : la part perdue en volume n'est pas mesur\u00e9e, la part perdue en valeur est utilis\u00e9e.",
    en = "Upper bound: the share lost in volume is not measured, the share lost in value is used."
  ),
  vr_sc_r_volume_capital_absent = list(
    fr = "volume sur pied de l'UGF absent",
    en = "standing volume of the unit missing"
  ),
  vr_sc_r_production_volume_absente = list(
    fr = "production en volume absente",
    en = "production in volume missing"
  ),
  vr_sc_r_gain_volume_nul = list(
    fr = "gain en volume nul ou n\u00e9gatif : rotation infinie",
    en = "zero or negative volume gain: infinite rotation"
  ),
  vr_sc_prix_collectivite_montant = list(
    fr = "Sur la p\u00e9riode : %s, en euros de %s. Ce n'est pas un revenu du propri\u00e9taire.",
    en = "Over the period: %s, in %s euros. Not an income for the owner."
  ),
  vr_sc_prix_collectivite_montant_nd = list(
    fr = "Montant sur la p\u00e9riode : non disponible.",
    en = "Amount over the period: not available."
  ),
  vr_sc_prix_collectivite_montant_sans_annee = list(
    fr = "Sur la p\u00e9riode : %s (ann\u00e9e des euros non connue). Ce n'est pas un revenu du propri\u00e9taire.",
    en = "Over the period: %s (year of the euros not known). Not an income for the owner."
  ),
  vr_sc_ed_fs_2025 = list(
    fr = "France Strat\u00e9gie, mars 2025",
    en = "France Strat\u00e9gie, March 2025"
  ),
  vr_sc_ed_fs_2019 = list(
    fr = "France Strat\u00e9gie, f\u00e9vrier 2019",
    en = "France Strat\u00e9gie, February 2019"
  ),
  vr_sc_reservoirs = list(
    fr = "R\u00e9servoirs : %s.",
    en = "Pools: %s."
  ),
  vr_sc_res_arbres_vivants = list(
    fr = "arbres vivants",
    en = "living trees"
  ),
  vr_sc_res_arbres_morts = list(
    fr = "arbres morts",
    en = "dead trees"
  ),
  vr_sc_res_litiere = list(
    fr = "lani\u00e8re",
    en = "litter"
  ),
  vr_sc_res_sol_30_cm = list(
    fr = "sol (30 cm)",
    en = "soil (30 cm)"
  ),
  vr_sc_res_ligne = list(
    fr = "%s %s (%s)",
    en = "%s %s (%s)"
  ),
  vr_sc_pe_part_aerienne_seule_incluse = list(
    fr = "inclus (part a\u00e9rienne seule)",
    en = "included (above-ground share only)"
  ),
  vr_sc_pe_exclu = list(
    fr = "exclu",
    en = "excluded"
  ),
  vr_sc_t_bio = list(
    fr = "Biodiversit\u00e9 (non mon\u00e9tis\u00e9e)",
    en = "Biodiversity (not monetised)"
  ),
  vr_sc_bio_msg = list(
    fr = "La biodiversit\u00e9 n'est pas mon\u00e9tis\u00e9e ; elle ne s'ajoute ni au bilan bois ni au carbone.",
    en = "Biodiversity is not monetised; it adds to neither the timber balance nor carbon."
  ),
  vr_sc_bio_sensibles = list(
    fr = "Sensibles \u00e0 la gestion",
    en = "Sensitive to management"
  ),
  vr_sc_bio_contexte = list(
    fr = "Contexte",
    en = "Context"
  ),
  vr_sc_col_indic = list(
    fr = "Indicateur",
    en = "Indicator"
  ),
  vr_sc_col_t0 = list(
    fr = "D\u00e9but",
    en = "Start"
  ),
  vr_sc_col_t1 = list(
    fr = "Fin",
    en = "End"
  ),
  vr_sc_col_diff = list(
    fr = "Diff\u00e9rence",
    en = "Difference"
  ),
  vr_sc_col_sens = list(
    fr = "Sens",
    en = "Direction"
  ),
  vr_sc_col_raisons = list(
    fr = "Raisons",
    en = "Reasons"
  ),
  vr_sc_sens_hausse = list(
    fr = "hausse",
    en = "increase"
  ),
  vr_sc_sens_baisse = list(
    fr = "baisse",
    en = "decrease"
  ),
  vr_sc_sens_stable = list(
    fr = "stable",
    en = "stable"
  ),
  vr_sc_bio_vide = list(
    fr = "Aucun indicateur de biodiversit\u00e9 fourni \u00e0 cette vue.",
    en = "No biodiversity indicator provided to this view."
  ),
  vr_sc_bilan_sans_volumes = list(
    fr = "Bilan \u00e9largi non calculable : volumes par essence absents de la production de valeur.",
    en = "Extended balance not computable: volumes per species missing from the value production."
  ),
  vr_sc_st_complet = list(
    fr = "complet",
    en = "complete"
  ),
  vr_sc_st_indicatif = list(
    fr = "indicatif",
    en = "indicative"
  ),
  vr_sc_st_p4_absent = list(
    fr = "P4 absent",
    en = "P4 absent"
  ),
  vr_sc_hyp_titre = list(
    fr = "Hypoth\u00e8ses",
    en = "Assumptions"
  ),
  vr_sc_hyp_aerien = list(
    fr = "Carbone a\u00e9rien seul.",
    en = "Above-ground carbon only."
  ),
  vr_sc_hyp_bio = list(
    fr = "La biodiversit\u00e9 n'est pas mon\u00e9tis\u00e9e.",
    en = "Biodiversity is not monetised."
  ),
  vr_sc_r_parametres_provisoires = list(
    fr = "param\u00e8tres provisoires",
    en = "provisional parameters"
  ),
  vr_sc_r_pi_provisoire = list(
    fr = "baisse des cours \u03c0 provisoire",
    en = "provisional price drop \u03c0"
  ),
  vr_sc_r_duree_pi_provisoire = list(
    fr = "dur\u00e9e de la baisse provisoire",
    en = "provisional duration of the drop"
  ),
  vr_sc_r_k_superieur_a_1 = list(
    fr = "Coefficient climatique sup\u00e9rieur \u00e0 1 (accept\u00e9)",
    en = "Climate coefficient above 1 (accepted)"
  ),
  vr_sc_r_crise_apres_horizon = list(
    fr = "crise apr\u00e8s l'horizon",
    en = "crisis after the horizon"
  ),
  vr_sc_r_d_absent = list(
    fr = "part emport\u00e9e d absente",
    en = "share lost d missing"
  ),
  vr_sc_r_r_absent = list(
    fr = "taux r absent",
    en = "rate r missing"
  ),
  vr_sc_r_delta_absent = list(
    fr = "gain en valeur absent",
    en = "value gain missing"
  ),
  vr_sc_r_duree_absente = list(
    fr = "dur\u00e9e absente",
    en = "duration missing"
  ),
  vr_sc_r_duree_nulle = list(
    fr = "dur\u00e9e nulle",
    en = "zero duration"
  ),
  vr_sc_r_capital_nul = list(
    fr = "capital nul",
    en = "zero capital"
  ),
  vr_sc_r_surface_absente = list(
    fr = "surface absente",
    en = "area missing"
  ),
  vr_sc_r_pertes_retirees_absentes = list(
    fr = "pertes retir\u00e9es absentes",
    en = "removed losses missing"
  ),
  vr_sc_r_gain_nul = list(
    fr = "gain nul",
    en = "zero gain"
  ),
  vr_sc_r_rotation_infinie = list(
    fr = "rotation infinie (jamais atteinte)",
    en = "infinite rotation (never reached)"
  ),
  vr_sc_r_seuil_decision_defaut = list(
    fr = "seuil de d\u00e9cision par d\u00e9faut",
    en = "default decision threshold"
  ),
  vr_sc_r_stock_carbone_absent = list(
    fr = "stock de carbone absent",
    en = "carbon stock missing"
  ),
  vr_sc_r_part_perdue_volume_absente = list(
    fr = "part perdue en volume absente",
    en = "share lost in volume missing"
  ),
  vr_sc_r_part_perdue_volume_absente_d_utilise = list(
    fr = "part perdue en volume absente : d utilis\u00e9 (borne haute)",
    en = "share lost in volume missing: d used (upper bound)"
  ),
  vr_sc_r_part_perdue_borne_haute = list(
    fr = "part perdue : borne haute",
    en = "share lost: upper bound"
  ),
  vr_sc_r_volume_non_disponible = list(
    fr = "volume non disponible",
    en = "volume not available"
  ),
  vr_sc_r_valeur_non_disponible = list(
    fr = "valeur non disponible",
    en = "value not available"
  ),
  vr_sc_r_mesure_sans_sinistres_non_simule = list(
    fr = "mesure sans sinistres : non simul\u00e9e",
    en = "measure without disasters: not simulated"
  ),
  vr_sc_r_ugf_ecartees = list(
    fr = "UGF \u00e9cart\u00e9es",
    en = "units set aside"
  ),
  vr_sc_r_p4_absent = list(
    fr = "P4 absent",
    en = "P4 absent"
  ),
  vr_sc_r_regret_minimal_ex_aequo = list(
    fr = "regret minimal ex \u00e6quo",
    en = "tie for minimal regret"
  ),
  vr_sc_r_regret_non_calculable = list(
    fr = "regret non calculable",
    en = "regret not computable"
  ),
  vr_sc_r_une_seule_option = list(
    fr = "une seule option",
    en = "a single option"
  ),
  vr_sc_r_entree_manquante = list(
    fr = "entr\u00e9e manquante : classe %s, entr\u00e9e %s",
    en = "missing input: class %s, input %s"
  ),
  vr_sc_r_second_inventaire_absent = list(
    fr = "un seul inventaire : variation du carbone non disponible",
    en = "single inventory: carbon change not available"
  ),
  vr_sc_r_volumes_absents = list(
    fr = "volumes absents",
    en = "volumes missing"
  ),
  vr_sc_r_methode_differente = list(
    fr = "m\u00e9thode diff\u00e9rente entre les deux inventaires",
    en = "method differs between the two inventories"
  ),
  vr_sc_r_lidar_sous_echantillonne = list(
    fr = "LiDAR : sous-\u00e9tage sous-\u00e9chantillonn\u00e9",
    en = "LiDAR: understorey under-sampled"
  ),
  vr_sc_r_proxy_teledetection = list(
    fr = "indicateur de t\u00e9l\u00e9d\u00e9tection (proxy)",
    en = "remote-sensing indicator (proxy)"
  ),
  vr_sc_r_indicateur_absent = list(
    fr = "indicateur absent",
    en = "indicator missing"
  ),
  vr_sc_r_deflateur_manquant = list(
    fr = "indice de prix absent : valeur non disponible",
    en = "price index missing: value not available"
  ),
  vr_sc_r_annee_absente = list(
    fr = "ann\u00e9e absente",
    en = "year missing"
  ),
  vr_sc_r_capital_absent = list(
    fr = "capital absent",
    en = "capital missing"
  ),
  vr_sc_r_fraction_par_defaut = list(
    fr = "fraction de carbone par d\u00e9faut",
    en = "default carbon fraction"
  ),
  vr_sc_r_fraction_par_groupe = list(
    fr = "fraction de carbone par groupe d'essences",
    en = "carbon fraction per species group"
  ),
  vr_sc_r_annee_hors_trajectoire = list(
    fr = "ann\u00e9e hors de la trajectoire publi\u00e9e",
    en = "year outside the published trajectory"
  ),
  vr_sc_r_lambda_provisoire = list(
    fr = "fr\u00e9quence des al\u00e9as provisoire",
    en = "provisional hazard frequency"
  ),
  vr_sc_r_ifn_mortalite_absente = list(
    fr = "mortalit\u00e9 IFN absente",
    en = "NFI mortality missing"
  ),
  vr_sc_k1_redonne = list(
    fr = "\u00c0 k = 1, la d\u00e9cision redonne celle de la vue Risque (contr\u00f4le du c\u0153ur).",
    en = "At k = 1, the decision gives back that of the Risk view (core check)."
  ),
  vr_sc_k1_non_redonne = list(
    fr = "Attention : \u00e0 k = 1, la d\u00e9cision ne redonne PAS celle de la vue Risque (contr\u00f4le du c\u0153ur).",
    en = "Warning: at k = 1, the decision does NOT give back that of the Risk view (core check)."
  ),
  vr_sc_crise_carbone_eur = list(
    fr = "Carbone du sinistre, valeur (\u20ac/ha)",
    en = "Disaster carbon, value (\u20ac/ha)"
  ),
  vr_sc_regret_alloc = list(
    fr = "Allocation : tout est en \u20ac par hectare de for\u00eat ; gain et perte retir\u00e9e d'une classe = somme sur les UGF pond\u00e9r\u00e9e par la surface ; r et d = moyennes des UGF pond\u00e9r\u00e9es par la surface.",
    en = "Allocation: everything is in \u20ac per hectare of forest; gain and removed loss of a class = sum over the units weighted by area; r and d = means of the units weighted by area."
  ),
  vr_sc_carbone_stock_un = list(
    fr = "Stock a\u00e9rien (inventaire unique) : %s tC/ha.",
    en = "Above-ground stock (single inventory): %s tC/ha."
  )
)


#' Cache for the merged runtime dictionary
#'
#' @noRd
.i18n_cache <- new.env(parent = emptyenv())


#' Family labels read back from the core package
#'
#' @description
#' Family names and descriptions are core domain data, not app copy: `nemeton`
#' owns which indicators a family aggregates, so it owns the sentence that
#' enumerates them. Restating them here is how they went stale - the static
#' `famille_*_desc` entries below still described four risks when the core had
#' moved to seven, and credited S with "trail density" when S1/S2/S3 measure
#' roads, buildings and population.
#'
#' The static entries survive as a **fallback** for a core too old to expose
#' the accessor, or for a call that fails; `test-utils_i18n_families.R` asserts
#' they still match the core, so a divergence fails CI instead of reaching a
#' user's screen.
#'
#' @return Named list shaped like `TRANSLATIONS` (`list(fr = , en = )`).
#'   Empty when the core cannot answer - the caller then keeps the fallback.
#'
#' @noRd
.core_family_translations <- function() {
  fams <- tryCatch(nemeton::indicator_families(), error = function(e) NULL)

  if (!is.data.frame(fams) || nrow(fams) == 0L) {
    return(list())
  }

  needed <- c(
    "family_column", "name_fr", "name_en",
    "description_fr", "description_en"
  )
  if (!all(needed %in% names(fams))) {
    return(list())
  }

  # Un libelle vide ou NA cote coeur ne doit pas ecraser le repli : mieux vaut
  # une description datee qu'une case blanche dans l'interface.
  usable <- function(x) !is.na(x) && nzchar(x)

  out <- list()
  for (i in seq_len(nrow(fams))) {
    key <- fams$family_column[i]
    if (is.na(key) || !nzchar(key)) next

    if (usable(fams$name_fr[i]) && usable(fams$name_en[i])) {
      out[[key]] <- list(fr = fams$name_fr[i], en = fams$name_en[i])
    }
    if (usable(fams$description_fr[i]) && usable(fams$description_en[i])) {
      out[[paste0(key, "_desc")]] <- list(
        fr = fams$description_fr[i],
        en = fams$description_en[i]
      )
    }
  }

  out
}


#' Runtime translation dictionary
#'
#' @description
#' `TRANSLATIONS` overlaid with the family labels owned by the core. Memoised
#' for the session: the core's family list is fixed once the package is loaded.
#'
#' @return Named list of `list(fr = , en = )` entries.
#'
#' @noRd
.translations <- function() {
  if (is.null(.i18n_cache$dict)) {
    dict <- TRANSLATIONS
    overlay <- .core_family_translations()
    for (key in names(overlay)) {
      dict[[key]] <- overlay[[key]]
    }
    .i18n_cache$dict <- dict
  }

  .i18n_cache$dict
}


#' Drop the memoised dictionary
#'
#' @description
#' Only needed by tests that mock [nemeton::indicator_families()].
#'
#' @return Invisible NULL.
#'
#' @noRd
.reset_i18n_cache <- function() {
  .i18n_cache$dict <- NULL
  invisible(NULL)
}


#' Get translation object
#'
#' @description
#' Returns a translation object for the specified language.
#'
#' @param language Character. Language code ("fr" or "en").
#'
#' @return A list with a $t() method for translation.
#'
#' @noRd
get_i18n <- function(language = "fr") {
  lang <- match.arg(language, c("fr", "en"))
  dict <- .translations()

  # Create translator object
  translator <- list(
    language = lang,

    # Translation function
    t = function(key, ...) {
      if (!key %in% names(dict)) {
        cli::cli_warn("Translation key not found: {key}")
        return(key)
      }

      text <- dict[[key]][[lang]]

      if (is.null(text)) {
        # Fallback to English
        text <- dict[[key]][["en"]]
      }

      if (is.null(text)) {
        return(key)
      }

      # Handle string interpolation
      args <- list(...)
      if (length(args) > 0) {
        text <- glue::glue(text, .envir = as.environment(args))
      }

      as.character(text)
    },

    # Get all keys
    keys = function() {
      names(dict)
    },

    # Check if key exists
    has = function(key) {
      key %in% names(dict)
    }
  )

  class(translator) <- c("nemeton_i18n", "list")
  translator
}


#' Print method for i18n object
#'
#' @param x i18n object
#' @param ... Additional arguments (ignored)
#' @exportS3Method print nemeton_i18n
#' @noRd
print.nemeton_i18n <- function(x, ...) {
  cat(sprintf("nemeton i18n translator [%s]\n", x$language))
  cat(sprintf("  %d translation keys available\n", length(x$keys())))
  invisible(x)
}


#' Get available languages
#'
#' @return Character vector of language codes
#' @noRd
get_available_languages <- function() {
  c("fr", "en")
}


#' Export translations to JSON files
#'
#' @description
#' Exports the translation dictionary to JSON files for external translators
#' or external i18n tooling. The R list `TRANSLATIONS` remains the single
#' source of truth consumed at runtime by `get_i18n()`.
#'
#' @param output_dir Directory to write JSON files.
#'
#' @return Invisible NULL. Creates fr.json and en.json files.
#'
#' @noRd
export_translations_json <- function(output_dir = "inst/app/i18n") {
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }

  dict <- .translations()

  for (lang in get_available_languages()) {
    translations <- lapply(dict, function(t) t[[lang]])
    json_path <- file.path(output_dir, paste0(lang, ".json"))

    jsonlite::write_json(
      translations,
      json_path,
      auto_unbox = TRUE,
      pretty = TRUE
    )

    cli::cli_alert_success("Exported {lang}.json to {json_path}")
  }

  invisible(NULL)
}


#' Translate task message for progress display
#'
#' @description
#' Translates a task message from the computation progress callback.
#' Handles the special format "download:source_key" and "compute:indicator_key".
#'
#' @param task Character. The task identifier from progress callback.
#' @param i18n The i18n translator object.
#'
#' @return Character. The translated message.
#'
#' @noRd
translate_task_message <- function(task, i18n) {
  if (is.null(task) || task == "") {
    return("")
  }

  # Handle special task keywords
  if (task %in% c("initializing", "download_start", "compute_start",
                  "complete", "error", "resuming")) {
    return(i18n$t(paste0("task_", task)))
  }

  # Handle download_complete
  if (task == "download_complete") {
    return(i18n$t("download_complete"))
  }

  # Spectral diversity (B4/L3) - biodivMapR run, spec 028
  if (task == "spectral_diversity") {
    return(i18n$t("task_spectral_diversity"))
  }

  # Production IFN par SER (spec 054) - localisation SER + production du massif
  if (task == "production_ifn") {
    return(i18n$t("task_production_ifn"))
  }

  # Embedding AlphaEarth (N5, B4/L3 ; mission 080)
  if (task == "aef_embedding") {
    return(i18n$t("task_aef_embedding"))
  }

  # Serie FORMS-T de T2 (spec 060)
  if (task == "forms_t") {
    return(i18n$t("task_forms_t"))
  }

  # OSO raster download progress "download_oso_progress:42"
  if (grepl("^download_oso_progress:", task)) {
    pct <- sub("^download_oso_progress:", "", task)
    return(paste0(i18n$t("downloading_source",
                         source = i18n$t("source_forest_cover")),
                  " : ", pct, " %"))
  }

  # LiDAR HD per-tile download "download_lidar:mnh:20/500"
  if (grepl("^download_lidar:", task)) {
    parts <- strsplit(sub("^download_lidar:", "", task), ":", fixed = TRUE)[[1]]
    product <- tolower(parts[1] %||% "mnh")
    progress <- parts[2] %||% ""
    lidar_key_map <- c(mnh = "source_lidar_mnh",
                       mnt = "source_lidar_mnt",
                       nuage = "source_lidar_copc")
    source_key <- if (product %in% names(lidar_key_map)) lidar_key_map[[product]]
                  else paste0("source_lidar_", product)
    return(paste0(i18n$t("downloading_source", source = i18n$t(source_key)),
                  " (", progress, ")"))
  }

  # CHM inference (Open-Canopy ML pipeline, spec 005 phase 6).
  # Not a download - handled separately so the UI does not mislabel
  # a multi-minute ML run as a "Telechargement".
  if (task == "chm_inference_opencanopy") {
    return(i18n$t("chm_inference_opencanopy"))
  }

  # Backward-compat: pre-e74bdcc progress state files used
  # "download:source_chm_opencanopy" for the same event. Migrate
  # silently so resuming an old project doesn't spit a "key not
  # found" warning.
  if (task == "download:source_chm_opencanopy") {
    return(i18n$t("chm_inference_opencanopy"))
  }

  # Open-Canopy pipeline phases (5 steps).
  #   "chm_phase:load_aoi"                   -> "Etape 1/5 : chargement de l'AOI..."
  #   "chm_phase:download_ortho"             -> "Etape 2/5 : telechargement ortho IGN..."
  #   "chm_phase:setup_python"               -> "Etape 3/5 : configuration Python..."
  #   "chm_phase:download_model:pvtv2"       -> "Etape 3/5 : telechargement modele pvtv2..."
  #   "chm_phase:inference:pvtv2"            -> "Etape 4/5 : inference modele pvtv2..."
  #   "chm_phase:export"                     -> "Etape 5/5 : export des resultats..."
  if (grepl("^chm_phase:", task)) {
    parts <- strsplit(sub("^chm_phase:", "", task), ":", fixed = TRUE)[[1]]
    step <- parts[1] %||% ""
    model <- parts[2] %||% NA_character_
    key <- paste0("chm_phase_", step)
    if (i18n$has(key)) {
      if (!is.na(model) && nzchar(model)) {
        return(i18n$t(key, model = model))
      }
      return(i18n$t(key))
    }
    return(task)
  }

  # Per-tile IGN ortho download inside the CHM pipeline.
  #   "chm_tile_start:rvb:28"  -> "Telechargement RVB : 28 tuiles..."
  #   "chm_tile:rvb:5:28"      -> "Telechargement RVB : tuile 5/28 ..."
  if (grepl("^chm_tile_start:", task)) {
    parts <- strsplit(sub("^chm_tile_start:", "", task), ":", fixed = TRUE)[[1]]
    type_label <- toupper(parts[1] %||% "ortho")
    n_tiles <- suppressWarnings(as.integer(parts[2] %||% "0"))
    return(i18n$t("chm_tile_start", type = type_label, n = n_tiles))
  }
  if (grepl("^chm_tile:", task)) {
    parts <- strsplit(sub("^chm_tile:", "", task), ":", fixed = TRUE)[[1]]
    type_label <- toupper(parts[1] %||% "ortho")
    idx <- suppressWarnings(as.integer(parts[2] %||% "0"))
    n_tiles <- suppressWarnings(as.integer(parts[3] %||% "0"))
    return(i18n$t("chm_tile", type = type_label, idx = idx, n = n_tiles))
  }

  # Per-inference-tile progress during the ML step.
  #   "chm_inference_start:3"       -> "Inference : 3 tuile(s)..."
  #   "chm_inference_tile:2:3"      -> "Inference tuile 2/3..."
  if (grepl("^chm_inference_start:", task)) {
    n_tiles <- suppressWarnings(
      as.integer(sub("^chm_inference_start:", "", task))
    )
    return(i18n$t("chm_inference_start", n = n_tiles))
  }
  if (grepl("^chm_inference_tile:", task)) {
    parts <- strsplit(sub("^chm_inference_tile:", "", task), ":", fixed = TRUE)[[1]]
    idx <- suppressWarnings(as.integer(parts[1] %||% "0"))
    n_tiles <- suppressWarnings(as.integer(parts[2] %||% "0"))
    return(i18n$t("chm_inference_tile", idx = idx, n = n_tiles))
  }

  # Handle new format: "download:source_key"
  if (grepl("^download:", task)) {
    source_key <- sub("^download:", "", task)
    source_name <- i18n$t(source_key)
    return(i18n$t("downloading_source", source = source_name))
  }

  # Handle new format: "compute:indicator_key"
  #
  # Le libelle vient du coeur, pas d'une table locale indexee par nom de
  # colonne : une colonne porte le nom de la FONCTION qui la remplit, et ce nom
  # a contredit le code (`F1` -> `indicateur_f2_erosion`) jusqu'au decroisement
  # de F en v0.182.0. Une table locale suit le slug et s'inverse au premier
  # renommage ; `indicator_labels()` apparie colonne et libelle ligne par
  # ligne. Repli sur la cle i18n pour ce que le coeur ne connait pas.
  if (grepl("^compute:", task)) {
    indicator_key <- sub("^compute:", "", task)
    indicator_name <- indicator_label_by_column(indicator_key, i18n$language) %||%
      i18n$t(indicator_key)
    return(i18n$t("computing_indicator_name", indicator = indicator_name))
  }

  # Fallback: return task as-is
  task
}
