// main.mjs - vue 3D d'une placette avec Giro3D (mission 254).
// Repere : Lambert-93 (EPSG:2154), altitudes IGN69. Les objets 3D sont poses
// dans un groupe place en C0 (coordonnees locales en metres).
import {
  Color, AmbientLight, BufferAttribute, BufferGeometry, CylinderGeometry, DirectionalLight,
  Box3, Group, Line, LineBasicMaterial, Mesh, MeshLambertMaterial, Points, PointsMaterial,
  Raycaster, Vector2, Vector3,
} from "three";
import { OrbitControls } from "three/examples/jsm/controls/OrbitControls.js";
import CoordinateSystem from "@giro3d/giro3d/core/geographic/CoordinateSystem.js";
import Extent from "@giro3d/giro3d/core/geographic/Extent.js";
import Instance from "@giro3d/giro3d/core/Instance.js";
import Map from "@giro3d/giro3d/entities/Map.js";
import ElevationLayer from "@giro3d/giro3d/core/layer/ElevationLayer.js";
import ColorLayer from "@giro3d/giro3d/core/layer/ColorLayer.js";
import ColorMap from "@giro3d/giro3d/core/ColorMap.js";
import ColorMapMode from "@giro3d/giro3d/core/ColorMapMode.js";
import GeoTIFFSource from "@giro3d/giro3d/sources/GeoTIFFSource.js";
import WmsSource from "@giro3d/giro3d/sources/WmsSource.js";
import DrawTool from "@giro3d/giro3d/interactions/DrawTool.js";
import {
  lireNuage, colorierNuage, couleurArbre, hauteurArbre, rayonArbre, positionLocale,
  cercle, mesure, texteBandeau, ficheArbre, grilleSol, libelle, formater, nombre, lireArbres, contoursHouppiers, centreAnneau, cercleIncertitude,
} from "./logique.mjs";

const WKT_2154 = 'PROJCS["RGF93 v1 / Lambert-93",GEOGCS["RGF93 v1",DATUM["Reseau_Geodesique_Francais_1993_v1",SPHEROID["GRS 1980",6378137,298.257222101]],PRIMEM["Greenwich",0],UNIT["degree",0.0174532925199433]],PROJECTION["Lambert_Conformal_Conic_2SP"],PARAMETER["latitude_of_origin",46.5],PARAMETER["central_meridian",3],PARAMETER["standard_parallel_1",49],PARAMETER["standard_parallel_2",44],PARAMETER["false_easting",700000],PARAMETER["false_northing",6600000],UNIT["metre",1],AXIS["Easting",EAST],AXIS["Northing",NORTH],AUTHORITY["EPSG","2154"]]';

// Dossier des donnees : ?donnees=<url> (l'application Shiny), sinon ./data/.
const base = new URL(new URLSearchParams(location.search).get("donnees") ?? "./data/", document.baseURI).href.replace(/\/?$/, "/");
const $ = (id) => document.getElementById(id);

async function charger() {
  const scene = await (await fetch(base + "scene.json")).json();
  const arbres = lireArbres(await (await fetch(base + "arbres.geojson")).json());
  const houppiers = await (await fetch(base + "houppiers.geojson")).json().catch(() => null);
  const nuage = lireNuage(await (await fetch(base + "nuage.bin")).arrayBuffer());
  return { scene, arbres, nuage, houppiers };
}

function ligne(points, couleur) {
  const g = new BufferGeometry().setFromPoints(points);
  return new Line(g, new LineBasicMaterial({ color: couleur }));
}

async function demarrer() {
  const { scene: S, arbres, nuage, houppiers } = await charger();
  const c = S.centre;
  const t = (cle) => libelle(S, cle);
  const langue = S.langue ?? "fr";
  // Tous les textes de la page viennent de R (i18n de l'application) via scene.json.
  document.documentElement.lang = langue;
  document.title = t("titre_page");
  $("lib_couleur").textContent = t("couleur");
  $("opt_hauteur").textContent = t("mode_hauteur");
  $("opt_classe").textContent = t("mode_classe");
  $("lib_houppiers").textContent = t("houppiers");
  $("lib_mnh").textContent = t("mnh");
  $("mesurer").textContent = t("mesurer");
  $("etat").textContent = t("etat_chargement");
  $("etat").dataset.erreur = t("etat_erreur");
  $("bandeau").textContent = texteBandeau(S);
  $("titre").textContent = formater(t("titre_vue"), S.plot_id, nombre(S.n_points, langue), S.n_arbres);
  $("sources").textContent = formater(t("sources"), [].concat(S.sources.nuage.fichiers).join(", "),
    S.sources.nuage.date_vol ?? t("date_inconnue"), S.sources.nuage.licence, S.crs, S.altitudes);

  const crs = CoordinateSystem.register(S.crs, WKT_2154);
  const instance = new Instance({ target: $("vue"), crs, backgroundColor: 0xdfe8f0 });
  const demi = S.rayon_decoupe_m + 15;
  const extent = new Extent(crs, c.x - demi, c.x + demi, c.y - demi, c.y + demi);

  // MNT (relief) : GeoTIFF Lambert-93 de la placette.
  // Le GeoTIFF est relu depuis un blob : aucune requete Range n'est exigee du serveur
  // (httpuv / shiny ne la garantissent pas).
  const mntBlob = URL.createObjectURL(await (await fetch(base + "mnt.tif")).blob());
  const mnt = new GeoTIFFSource({ url: mntBlob, crs });
  const map = new Map({ extent, backgroundColor: 0x8a8a7a, terrain: { enabled: true } });
  await instance.add(map);
  await map.addLayer(new ElevationLayer({ name: "mnt", extent, source: mnt }));
  // MNH (hauteur de la canopee) : couche affichable / masquable.
  const mnhBlob = URL.createObjectURL(await (await fetch(base + "mnh.tif")).blob());
  const mnhLayer = new ColorLayer({
    name: "mnh", extent, visible: false, opacity: 0.8,
    source: new GeoTIFFSource({ url: mnhBlob, crs }),
    colorMap: new ColorMap({
      colors: [new Color(0xf7fcb9), new Color(0x78c679), new Color(0x238443), new Color(0x004529)],
      min: 0, max: 30, mode: ColorMapMode.Elevation,
    }),
  });
  await map.addLayer(mnhLayer);
  mnhLayer.visible = false;
  // Orthophoto IGN (WMS public) ; facultative : le relief reste visible sans reseau.
  if (!new URLSearchParams(location.search).has("sans_ortho")) {
    const ortho = new WmsSource({
      url: "https://data.geopf.fr/wms-r", projection: S.crs,
      layer: "HR.ORTHOIMAGERY.ORTHOPHOTOS", imageFormat: "image/jpeg", version: "1.3.0",
    });
    map.addLayer(new ColorLayer({ name: "ortho", extent, source: ortho })).catch(() => {});
  }

  // Groupe local centre en C0 (altitude z0).
  const g = new Group();
  g.position.set(c.x, c.y, c.z);
  g.updateMatrixWorld(true);
  await instance.add(g);

  const geo = new BufferGeometry();
  geo.setAttribute("position", new BufferAttribute(nuage.xyz, 3));
  geo.setAttribute("color", new BufferAttribute(colorierNuage(nuage, "hauteur"), 3));
  const points = new Points(geo, new PointsMaterial({ size: 2, sizeAttenuation: false, vertexColors: true }));
  points.frustumCulled = false;
  g.add(points);
  $("mode").addEventListener("change", (e) => {
    geo.setAttribute("color", new BufferAttribute(colorierNuage(nuage, e.target.value), 3));
    instance.notifyChange();
  });

  // Arbres : cylindres (diametre et hauteur de l'inventaire).
  g.add(new AmbientLight(0xffffff, 1.2));
  const sol = new Raycaster();
  const grille = grilleSol(nuage);
  const groupeArbres = new Group();
  g.add(groupeArbres);
  for (const a of arbres) {
    const { h, connue } = hauteurArbre(a);
    const [r, v, b] = couleurArbre(a.h_source);
    const m = new Mesh(
      new CylinderGeometry(rayonArbre(a.dbh_cm), rayonArbre(a.dbh_cm), h, 12).rotateX(Math.PI / 2),
      new MeshLambertMaterial({ color: (Math.round(r * 255) << 16) | (Math.round(v * 255) << 8) | Math.round(b * 255), transparent: !connue, opacity: connue ? 1 : 0.6 }),
    );
    const p = positionLocale(a, c);
    // pied de l'arbre : sol (classe 2) le plus proche a moins de 1,5 m (grille)
    const zp = grille.sol(p.x, p.y) ?? 0;
    m.position.set(p.x, p.y, zp + h / 2);
    m.userData.arbre = a;
    groupeArbres.add(m);
  }

  // Houppiers : contours a la hauteur h_max au-dessus du sol (masquables).
  const groupeHouppiers = new Group();
  for (const h of contoursHouppiers(houppiers, c)) {
    const [cx, cy] = centreAnneau(h.ring);
    const zs = grille.sol(cx, cy, 3) ?? 0;
    groupeHouppiers.add(ligne(h.ring.map(([x, y]) => new Vector3(x, y, zs + (h.h ?? 0))), 0x00e5ff));
  }
  g.add(groupeHouppiers);

  // Centre C0 et cercles : incertitude GNSS (rouge, si connue) et rayon de la placette (blanc).
  const z0 = 0.2;
  const inc = cercleIncertitude(S.precision_c0_m);
  if (inc) g.add(ligne(inc.map(([x, y]) => new Vector3(x, y, z0)), 0xd02020));
  g.add(ligne(cercle(S.rayon_m).map(([x, y]) => new Vector3(x, y, z0)), 0xffffff));
  g.add(ligne([new Vector3(0, 0, 0), new Vector3(0, 0, 30)], 0xd02020));
  $("houppiers").addEventListener("change", (e) => { groupeHouppiers.visible = e.target.checked; instance.notifyChange(); });
  $("mnh").addEventListener("change", (e) => { mnhLayer.visible = e.target.checked; instance.notifyChange(map); });

  // Giro3D ne remet pas a jour les matrices des objets three.js ajoutes a la main.
  g.updateMatrixWorld(true);
  // Camera et navigation.
  const cam = instance.view.camera;
  cam.position.set(c.x + 25, c.y - 35, c.z + 28);
  cam.up.set(0, 0, 1);
  const cible = new Vector3(c.x, c.y, c.z + 8);
  cam.lookAt(cible);
  const controls = new OrbitControls(cam, instance.domElement);
  controls.target.copy(cible);
  controls.addEventListener("change", () => instance.notifyChange(cam));
  controls.update();

  // Fiche d'un arbre au clic (rayon contre les cylindres).
  const ray = new Raycaster();
  instance.domElement.addEventListener("click", (e) => {
    if (mesurant) return;
    const r = instance.domElement.getBoundingClientRect();
    ray.setFromCamera(new Vector2(((e.clientX - r.left) / r.width) * 2 - 1, -((e.clientY - r.top) / r.height) * 2 + 1), cam);
    const hit = ray.intersectObjects(groupeArbres.children, false)[0];
    const fiche = $("fiche");
    if (!hit) { fiche.hidden = true; return; }
    fiche.hidden = false;
    fiche.replaceChildren(...ficheArbre(hit.object.userData.arbre, S).map(([k, v]) => {
      const d = document.createElement("div"); d.textContent = `${k} : ${v}`; return d;
    }));
  });

  // Mesure d'une hauteur entre deux points (DrawTool).
  let mesurant = false;
  const outil = new DrawTool({ instance });
  $("mesurer").addEventListener("click", async () => {
    mesurant = true; controls.enabled = false;
    $("mesure").textContent = t("mesure_clic");
    const forme = await outil.createVerticalMeasure();
    mesurant = false; controls.enabled = true;
    if (forme && forme.points.length > 1) {
      const [a, b] = forme.points;
      const m = mesure(a, b);
      $("mesure").textContent = formater(t("mesure_resultat"), m.dz.toFixed(2), m.dh.toFixed(2), m.d3.toFixed(2));
    } else $("mesure").textContent = "";
  });

  window.__placette3d = { instance, houppiers: groupeHouppiers.children.length, mnh: mnhLayer, groupeHouppiers, nuage: nuage.n, arbres: arbres.length, pret: true };
  instance.notifyChange(cam);
  $("etat").textContent = t("etat_pret");
}

demarrer().catch((e) => { $("etat").textContent = `${$("etat").dataset.erreur ?? "error"} : ${e.message}`; console.error(e); });
