// logique.mjs - fonctions pures de la vue 3D (testees en Node, sans navigateur).
// Repere local : metres depuis le centre C0 (x est, y nord, z altitude IGN69 - z0).

/** Lit nuage.bin : uint32 n, n x 3 float32 (dx, dy, dz), n x uint8 (classe). */
export function lireNuage(buffer) {
  const dv = new DataView(buffer);
  const n = dv.getUint32(0, true);
  if (buffer.byteLength !== 4 + 13 * n) {
    throw new Error(`nuage.bin invalide : ${buffer.byteLength} octets pour ${n} points`);
  }
  // Copie alignee (le decalage 4 est aligne sur 4 octets).
  const xyz = new Float32Array(buffer, 4, n * 3);
  const classe = new Uint8Array(buffer, 4 + 12 * n, n);
  return { n, xyz, classe };
}

/** Palette hauteur (m au-dessus du sol local) -> [r, g, b] 0..1. */
export function couleurHauteur(h, hMax = 30) {
  const t = Math.min(Math.max(h / hMax, 0), 1);
  const pts = [[0.55, 0.40, 0.20], [0.20, 0.55, 0.20], [0.85, 0.85, 0.20], [0.85, 0.20, 0.15]];
  const f = t * (pts.length - 1);
  const i = Math.min(Math.floor(f), pts.length - 2);
  const u = f - i;
  return pts[i].map((v, k) => v + (pts[i + 1][k] - v) * u);
}

const COULEURS_CLASSE = {
  1: [0.6, 0.6, 0.6], 2: [0.55, 0.40, 0.20], 3: [0.55, 0.8, 0.4],
  4: [0.25, 0.65, 0.25], 5: [0.1, 0.45, 0.15], 6: [0.8, 0.3, 0.3], 9: [0.2, 0.4, 0.9],
};
export function couleurClasse(c) {
  return COULEURS_CLASSE[c] ?? [0.7, 0.7, 0.7];
}

/** Couleurs des colonnes de points. mode = "hauteur" | "classe". Renvoie Float32Array rgb. */
export function colorierNuage(nuage, mode, zSol = 0) {
  const rgb = new Float32Array(nuage.n * 3);
  for (let i = 0; i < nuage.n; i++) {
    const c = mode === "classe"
      ? couleurClasse(nuage.classe[i])
      : couleurHauteur(nuage.xyz[3 * i + 2] - zSol);
    rgb[3 * i] = c[0]; rgb[3 * i + 1] = c[1]; rgb[3 * i + 2] = c[2];
  }
  return rgb;
}

/** Couleur d'un arbre selon l'origine de sa hauteur. */
export function couleurArbre(hSource) {
  if (hSource === "mesuree") return [0.10, 0.45, 0.85];
  if (hSource === "mnh") return [0.95, 0.60, 0.10];
  return [0.55, 0.55, 0.55]; // aucune / inconnue : gris, jamais presentee comme une mesure
}

/** Hauteur d'affichage d'un arbre : sa hauteur si connue, sinon un fut court signale. */
export const HAUTEUR_INCONNUE_M = 3;
export function hauteurArbre(arbre) {
  const h = arbre.h_m;
  return typeof h === "number" && Number.isFinite(h) && h > 0
    ? { h, connue: true } : { h: HAUTEUR_INCONNUE_M, connue: false };
}

/** Rayon du fut (m) depuis le diametre a 1,30 m en cm. */
export function rayonArbre(dbhCm) {
  return typeof dbhCm === "number" && dbhCm > 0 ? dbhCm / 200 : 0.05;
}

/** Position locale d'un arbre (m depuis C0). */
export function positionLocale(arbre, centre) {
  return { x: arbre.x - centre.x, y: arbre.y - centre.y };
}

/** Anneau (lon/lat locaux) d'un cercle de rayon r, n segments. */
export function cercle(r, n = 96) {
  const out = [];
  for (let i = 0; i <= n; i++) {
    const a = (2 * Math.PI * i) / n;
    out.push([r * Math.cos(a), r * Math.sin(a)]);
  }
  return out;
}

/** Hauteur entre deux points (m) et distance horizontale. */
export function mesure(p0, p1) {
  const dz = Math.abs(p1.z - p0.z);
  const dh = Math.hypot(p1.x - p0.x, p1.y - p0.y);
  return { dz, dh, d3: Math.hypot(dh, dz) };
}

/** Libelle de la vue (fournis par R/i18n dans scene.json) ; la cle si absent, jamais un texte en dur. */
export function libelle(scene, cle) {
  return scene?.libelles?.[cle] ?? cle;
}

/** Remplace les %s d'un gabarit, dans l'ordre. */
export function formater(gabarit, ...valeurs) {
  let i = 0;
  return String(gabarit).replace(/%s/g, () => String(valeurs[i++] ?? ""));
}

/** Nombre a la locale de la scene (fr / en), sans separateur de milliers force. */
export function nombre(valeur, langue = "fr") {
  return Number(valeur).toLocaleString(langue === "en" ? "en-GB" : "fr-FR");
}

/** Texte du bandeau d'honnetete : trois phrases construites par R (i18n), jamais de texte en dur. */
export function texteBandeau(scene) {
  const l = scene.libelles ?? {};
  return [l.bandeau_position, l.bandeau_hauteur, l.bandeau_role].filter(Boolean).join(" ");
}

/** Arbres de arbres.geojson (Lambert-93) : { id, x, y, ...proprietes }. */
export function lireArbres(geojson) {
  const out = [];
  for (const f of geojson?.features ?? []) {
    const c = f.geometry?.type === "Point" ? f.geometry.coordinates : null;
    if (!c || !Number.isFinite(c[0]) || !Number.isFinite(c[1])) continue;
    out.push({ ...f.properties, x: c[0], y: c[1] });
  }
  return out;
}

/** Fiche d'un arbre : lignes [libelle, valeur], libelles venus de la scene. */
export function ficheArbre(arbre, scene = {}) {
  const { h, connue } = hauteurArbre(arbre);
  const t = (cle) => libelle(scene, cle);
  return [
    [t("fiche_arbre"), arbre.id],
    [t("fiche_diametre"), arbre.dbh_cm ?? "\u2014"],
    [t("fiche_hauteur"), connue ? h : t("fiche_hauteur_inconnue")],
    [t("fiche_origine"), arbre.h_source || "\u2014"],
    [t("fiche_espece"), arbre.espece || "\u2014"],
    [t("fiche_azimut"), arbre.azimut ?? "\u2014"],
    [t("fiche_distance"), arbre.distance_m ?? "\u2014"],
  ];
}

/**
 * Grille de sol (classe 2) : la plus basse altitude par cellule, pour retrouver le pied d'un
 * arbre sans parcourir tout le nuage. Renvoie { sol(x, y, rayon) -> z | null }.
 */
export function grilleSol(nuage, pas = 1) {
  const cellules = new Map();
  const cle = (i, j) => i * 100003 + j;
  for (let k = 0; k < nuage.n; k++) {
    if (nuage.classe[k] !== 2) continue;
    const x = nuage.xyz[3 * k], y = nuage.xyz[3 * k + 1], z = nuage.xyz[3 * k + 2];
    const c = cle(Math.floor(x / pas), Math.floor(y / pas));
    const l = cellules.get(c);
    if (l) l.push(x, y, z); else cellules.set(c, [x, y, z]);
  }
  return {
    cellules: cellules.size,
    sol(x, y, rayon = 1.5) {
      const i0 = Math.floor((x - rayon) / pas), i1 = Math.floor((x + rayon) / pas);
      const j0 = Math.floor((y - rayon) / pas), j1 = Math.floor((y + rayon) / pas);
      let best = null, dmin = rayon;
      for (let i = i0; i <= i1; i++) for (let j = j0; j <= j1; j++) {
        const l = cellules.get(cle(i, j));
        if (!l) continue;
        for (let k = 0; k < l.length; k += 3) {
          const d = Math.hypot(l[k] - x, l[k + 1] - y);
          if (d < dmin) { dmin = d; best = l[k + 2]; }
        }
      }
      return best;
    },
  };
}

/** Contours des houppiers (GeoJSON Lambert-93) en repere local, hauteur h_max. */
export function contoursHouppiers(geojson, centre) {
  const out = [];
  for (const f of geojson?.features ?? []) {
    const g = f.geometry;
    if (!g) continue;
    const polys = g.type === "Polygon" ? [g.coordinates] : g.type === "MultiPolygon" ? g.coordinates : [];
    for (const p of polys) {
      const ring = p[0].map(([x, y]) => [x - centre.x, y - centre.y]);
      const h = Number(f.properties?.h_max);
      out.push({ id: f.properties?.houppier_id ?? null, h: Number.isFinite(h) ? h : null, ring });
    }
  }
  return out;
}

/** Centre d'un anneau (moyenne des sommets). */
export function centreAnneau(ring) {
  const n = ring.length;
  return [ring.reduce((s, p) => s + p[0], 0) / n, ring.reduce((s, p) => s + p[1], 0) / n];
}

/** Cercle d'incertitude : seulement si la precision est un nombre positif. */
export function cercleIncertitude(precision) {
  return Number.isFinite(precision) && precision > 0 ? cercle(precision) : null;
}
