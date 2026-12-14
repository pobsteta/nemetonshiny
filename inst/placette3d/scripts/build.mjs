// Construit dist/ (page livree avec le depot). Reproductible : versions figees par package-lock.json.
// Ecrit aussi dist/LICENCES-TIERCES.txt : avis et texte de licence de chaque paquet embarque dans le bundle.
import { build } from "esbuild";
import { copyFileSync, mkdirSync, readFileSync, readdirSync, writeFileSync, existsSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const racine = join(dirname(fileURLToPath(import.meta.url)), "..");
mkdirSync(join(racine, "dist"), { recursive: true });
const res = await build({
  entryPoints: [join(racine, "src/main.mjs")],
  bundle: true, format: "esm", minify: true, target: "es2022", sourcemap: false,
  outfile: join(racine, "dist/placette3d.js"), legalComments: "linked", metafile: true, logLevel: "info",
});
copyFileSync(join(racine, "src/index.html"), join(racine, "dist/index.html"));

// Paquets embarques : racine node_modules/<nom> (ou @portee/<nom>) de chaque entree du bundle.
const paquets = new Set();
for (const entree of Object.keys(res.metafile.inputs)) {
  const m = entree.match(/node_modules\/((?:@[^/]+\/)?[^/]+)\//g);
  if (m) paquets.add(m.at(-1).replace(/^node_modules\//, "").replace(/\/$/, ""));
}
const lireLicence = (nom) => {
  const dossier = join(racine, "node_modules", nom);
  const pkg = JSON.parse(readFileSync(join(dossier, "package.json"), "utf8"));
  const fichier = readdirSync(dossier).find((f) => /^(licen[cs]e|copying|notice)(\.|$)/i.test(f));
  const lic = typeof pkg.license === "string" ? pkg.license : JSON.stringify(pkg.license ?? pkg.licenses);
  return { pkg, lic, texte: fichier ? readFileSync(join(dossier, fichier), "utf8").trim() : null };
};
// Paquets qui ne livrent pas leur texte de licence : avis de droits d'auteur (en-tete de leur source)
// + texte standard de la licence declaree, repris d'un autre paquet embarque qui le livre.
const AVIS_DROITS = { lerc: "Copyright 2015-2021 Esri (avis en tete de LercDecode.js)" };
const infos = Object.fromEntries([...paquets].map((nom) => [nom, lireLicence(nom)]));
const blocs = [...paquets].sort().map((nom) => {
  const { pkg, lic, texte } = infos[nom];
  let corps = texte;
  if (!corps) {
    const autre = Object.values(infos).find((i) => i.texte && i.lic === lic);
    if (!autre || !AVIS_DROITS[nom]) throw new Error(`Aucun texte de licence ${lic} pour ${nom} : l'ajouter a scripts/build.mjs`);
    corps = `${AVIS_DROITS[nom]}\n\nTexte de la licence ${lic} (le paquet ne le livre pas ; texte standard) :\n\n${autre.texte}`;
  }
  return `==== ${nom} ${pkg.version} — ${lic}\n\n${corps}\n`;
});
writeFileSync(join(racine, "dist/LICENCES-TIERCES.txt"),
  `Licences des paquets embarques dans placette3d.js (genere par scripts/build.mjs).\n\n${blocs.join("\n")}`);
