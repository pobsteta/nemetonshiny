# Vue 3D d'une placette (Giro3D) — mission 254

Page web servie par nemetonshiny (onglet Terrain > « Placette en 3D »). Elle montre, en
Lambert-93 (EPSG:2154, altitudes IGN69), le nuage LiDAR HD découpé autour du centre C0, le MNT,
les arbres de l'inventaire vidéo (cylindres), le centre et son cercle d'incertitude GNSS, avec
fiche d'arbre au clic et mesure d'une hauteur (`DrawTool`). **La vue montre ; elle ne valide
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

`scene.json` (centre, rayon, précision C0, sources, libellés), `arbres.json`, `houppiers.geojson`,
`mnt.tif`, `mnh.tif`, `nuage.laz` (archive ouverte) et `nuage.bin` (lu par la page : uint32 n,
n × 3 float32 en mètres depuis C0, n × uint8 classe). La page lit `?donnees=<url>/` (sinon `./data/`).
Pour essayer hors Shiny : `node scripts/serveur.mjs <dossier de données> 8765`, puis
`http://127.0.0.1:8765/?sans_ortho` (`sans_ortho` : pas d'orthophoto IGN).

## Licences

Giro3D (MIT), three.js (MIT), OpenLayers (BSD-2-Clause), proj4js (MIT), esbuild (MIT, outil de
construction). Données LiDAR HD : Licence Ouverte 2.0 (IGN). Orthophoto : service public IGN
(Géoplateforme), chargée à l'affichage ; rien n'est publié.
