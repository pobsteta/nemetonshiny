import { test } from "node:test";
import assert from "node:assert/strict";
import {
  lireNuage, couleurHauteur, couleurClasse, colorierNuage, couleurArbre,
  grilleSol, contoursHouppiers, centreAnneau, cercleIncertitude,
  hauteurArbre, rayonArbre, positionLocale, cercle, mesure, texteBandeau, ficheArbre,
} from "../src/logique.mjs";

function fabriquerNuage(points) {
  const n = points.length;
  const buf = new ArrayBuffer(4 + 13 * n);
  const dv = new DataView(buf);
  dv.setUint32(0, n, true);
  points.forEach(([x, y, z, c], i) => {
    dv.setFloat32(4 + 12 * i, x, true);
    dv.setFloat32(8 + 12 * i, y, true);
    dv.setFloat32(12 + 12 * i, z, true);
    dv.setUint8(4 + 12 * n + i, c);
  });
  return buf;
}

test("lireNuage relit ce que R ecrit", () => {
  const n = lireNuage(fabriquerNuage([[1, 2, 3, 2], [-1.5, 0, 20, 5]]));
  assert.equal(n.n, 2);
  assert.deepEqual([...n.xyz], [1, 2, 3, -1.5, 0, 20]);
  assert.deepEqual([...n.classe], [2, 5]);
});

test("lireNuage refuse un fichier tronque", () => {
  const b = fabriquerNuage([[0, 0, 0, 1]]).slice(0, 10);
  assert.throws(() => lireNuage(b), /invalide/);
});

test("couleurHauteur : bornes et monotonie du rouge vers le haut", () => {
  assert.deepEqual(couleurHauteur(-5), couleurHauteur(0));
  assert.deepEqual(couleurHauteur(99), couleurHauteur(30));
  assert.ok(couleurHauteur(30)[0] > couleurHauteur(10)[0]);
});

test("colorierNuage : une couleur par point, mode classe", () => {
  const n = lireNuage(fabriquerNuage([[0, 0, 0, 2], [0, 0, 10, 5]]));
  const rgb = colorierNuage(n, "classe");
  assert.equal(rgb.length, 6);
  assert.deepEqual([...rgb.slice(0, 3)].map((v) => +v.toFixed(2)), couleurClasse(2).map((v) => +v.toFixed(2)));
});

test("hauteur inconnue jamais presentee comme mesuree", () => {
  assert.equal(hauteurArbre({ h_m: null }).connue, false);
  assert.equal(hauteurArbre({ h_m: 18.5 }).connue, true);
  assert.notDeepEqual(couleurArbre("aucune"), couleurArbre("mnh"));
  assert.notDeepEqual(couleurArbre("mnh"), couleurArbre("mesuree"));
});

test("rayon, position, cercle, mesure", () => {
  assert.equal(rayonArbre(24), 0.12);
  assert.equal(rayonArbre(null), 0.05);
  assert.deepEqual(positionLocale({ x: 10, y: 5 }, { x: 4, y: 1 }), { x: 6, y: 4 });
  const c = cercle(3.79);
  assert.ok(c.every(([x, y]) => Math.abs(Math.hypot(x, y) - 3.79) < 1e-9));
  assert.ok(Math.hypot(c[0][0] - c.at(-1)[0], c[0][1] - c.at(-1)[1]) < 1e-9);
  const m = mesure({ x: 0, y: 0, z: 0 }, { x: 3, y: 4, z: 12 });
  assert.equal(m.dz, 12); assert.equal(m.dh, 5); assert.equal(m.d3, 13);
});

test("le bandeau dit l'imprecision, la derive et que la vue ne valide pas", () => {
  const t = texteBandeau({ plot_id: "P067", precision_c0_m: 3.79, ecart_serveur_m: 7.7 });
  assert.match(t, /imprécise/);
  assert.match(t, /3,79/);
  assert.match(t, /7,7/);
  assert.match(t, /mnh/);
  assert.match(t, /ne valide pas/);
});

test("fiche d'arbre", () => {
  const f = Object.fromEntries(ficheArbre({ id: "1", dbh_cm: 24, h_m: null, h_source: "aucune" }));
  assert.equal(f["Hauteur (m)"], "inconnue");
  assert.equal(f["Diamètre (cm)"], 24);
});

test("grilleSol retrouve le pied d'un arbre comme un parcours complet", () => {
  const pts = [];
  for (let i = 0; i < 400; i++) pts.push([Math.cos(i) * 20, Math.sin(i * 1.3) * 20, i % 7 === 0 ? 5 : 0.01 * i, i % 3 === 0 ? 5 : 2]);
  const n = lireNuage(fabriquerNuage(pts));
  const g = grilleSol(n, 1);
  for (const [x, y] of [[0, 0], [5, -3], [-12, 8], [19, 19]]) {
    let ref = null, dmin = 1.5;
    for (let k = 0; k < n.n; k++) {
      if (n.classe[k] !== 2) continue;
      const d = Math.hypot(n.xyz[3 * k] - x, n.xyz[3 * k + 1] - y);
      if (d < dmin) { dmin = d; ref = n.xyz[3 * k + 2]; }
    }
    assert.equal(g.sol(x, y), ref);
  }
  assert.equal(g.sol(500, 500), null);
});

test("contours des houppiers en repere local, polygones et multipolygones", () => {
  const gj = { features: [
    { properties: { houppier_id: 3, h_max: 18.5 }, geometry: { type: "Polygon", coordinates: [[[110, 205], [112, 205], [112, 207], [110, 205]]] } },
    { properties: { houppier_id: 4 }, geometry: { type: "MultiPolygon", coordinates: [[[[100, 200], [101, 200], [101, 201], [100, 200]]], [[[103, 200], [104, 200], [104, 201], [103, 200]]]] } },
    { properties: {}, geometry: null },
  ] };
  const c = contoursHouppiers(gj, { x: 100, y: 200 });
  assert.equal(c.length, 3);
  assert.deepEqual(c[0].ring[0], [10, 5]);
  assert.equal(c[0].h, 18.5);
  assert.equal(c[1].h, null);
  assert.deepEqual(centreAnneau([[0, 0], [2, 0], [2, 2], [0, 2]]), [1, 1]);
  assert.deepEqual(contoursHouppiers(null, { x: 0, y: 0 }), []);
});

test("pas de cercle d'incertitude sans precision valide", () => {
  assert.equal(cercleIncertitude(NaN), null);
  assert.equal(cercleIncertitude(null), null);
  assert.equal(cercleIncertitude(0), null);
  assert.ok(cercleIncertitude(3.79).length > 10);
});

test("bandeau : derive absente = non mesuree, jamais inventee", () => {
  const t = texteBandeau({ plot_id: "P067", precision_c0_m: 3.79, ecart_serveur_m: null });
  assert.match(t, /d\u00e9rive non mesur\u00e9e/);
  assert.doesNotMatch(t, /7,7/);
});
