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
const blocs = [...paquets].sort().map((nom) => {
  const dossier = join(racine, "node_modules", nom);
  const pkg = JSON.parse(readFileSync(join(dossier, "package.json"), "utf8"));
  const fichier = readdirSync(dossier).find((f) => /^(licen[cs]e|copying|notice)(\.|$)/i.test(f));
  const texte = fichier ? readFileSync(join(dossier, fichier), "utf8").trim() : "(aucun fichier de licence dans le paquet ; licence declaree ci-dessus)";
  const lic = typeof pkg.license === "string" ? pkg.license : JSON.stringify(pkg.license ?? pkg.licenses);
  return `==== ${nom} ${pkg.version} — ${lic}\n\n${texte}\n`;
});
writeFileSync(join(racine, "dist/LICENCES-TIERCES.txt"),
  `Licences des paquets embarques dans placette3d.js (genere par scripts/build.mjs).\n\n${blocs.join("\n")}`);
