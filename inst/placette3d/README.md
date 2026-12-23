# Vue 3D d'une placette (Giro3D) — mission 254

Page web servie par nemetonshiny (onglet Terrain > « Placette en 3D »). Elle montre, en
Lambert-93 (EPSG:2154, altitudes IGN69), le nuage LiDAR HD découpé autour du centre C0, le MNT,
les arbres de l'inventaire vidéo (cylindres), les **houppiers** (contours, masquables), la **couche MNH** (hauteur de canopée, masquable), le centre et son cercle d'incertitude GNSS, avec
fiche d'arbre au clic et mesure d'une hauteur (`DrawTool`). Les dossiers temporaires `p3d_<jeton>` écrits par l'application sont supprimés à la fin de la session Shiny. **La vue montre ; elle ne valide
pas** (un bandeau le dit, avec l'imprécision de C0 et la dérive relevée par le serveur Groma).

## Reconstruire (un successeur n'a besoin que de ceci)

```bash
cd inst/placette3d
npm ci            # versions figées par package-lock.json (Node >= 22)
npm test          # logique pure, node --test
npm run build     # écrit dist/ (placette3d.js + index.html), déterministe
```

`dist/` est **livré avec le dépôt** : le gestionnaire n'installe rien. La CI reconstruit la page
et échoue si `dist/` diffère de ce qui est commité.

## Données (écrites par `R/service_placette_3d.R`, en R)

`scene.json` (centre, rayon, précision C0, sources, libellés), `arbres.geojson` (points Lambert-93), `houppiers.geojson`,
`mnt.tif`, `mnh.tif` (couche MNH de la page), `nuage.laz` (archive ouverte) et `nuage.bin` (lu par la page : uint32 n,
n × 3 float32 en mètres depuis C0, n × uint8 classe). **Aucun texte n'est écrit dans la page** : tous les libellés (fr/en) viennent de l'i18n de l'application et sont lus dans `scene.json` (`libelles`, `langue`). La page lit `?donnees=<url>/` (sinon `./data/`).
Pour essayer hors Shiny : `node scripts/serveur.mjs <dossier de données> 8765`, puis
`http://127.0.0.1:8765/?sans_ortho` (`sans_ortho` : pas d'orthophoto IGN).

## Licences

Les avis et textes de licence de **chaque paquet embarqué** sont livrés dans
`dist/LICENCES-TIERCES.txt` (généré par `scripts/build.mjs` ; les avis `/*! … */` du bundle sont
dans `dist/placette3d.js.LEGAL.txt`). Licences présentes : MIT (Giro3D, three.js, proj4js, geotiff,
wkt-parser, mgrs, quick-lru, @petamoriken/float16), BSD-2-Clause (OpenLayers), ISC (earcut, lru-cache),
Apache-2.0 (lerc, web-worker ; `lerc` ne livre pas son texte : `scripts/build.mjs` joint l'avis Esri et le texte standard de la licence), Zlib + MIT (pako), BSD-3-Clause + MIT (zstddec), CC0-1.0 (xml-utils) ;
esbuild (MIT) n'est qu'un outil de construction. Données LiDAR HD : Licence Ouverte 2.0 (IGN).
Orthophoto : service public IGN (Géoplateforme), chargée à l'affichage ; rien n'est publié.
