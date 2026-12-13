// Construit dist/ (page livree avec le depot). Reproductible : versions figees par package-lock.json.
import { build } from "esbuild";
import { copyFileSync, mkdirSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

const racine = join(dirname(fileURLToPath(import.meta.url)), "..");
mkdirSync(join(racine, "dist"), { recursive: true });
await build({
  entryPoints: [join(racine, "src/main.mjs")],
  bundle: true, format: "esm", minify: true, target: "es2022", sourcemap: false,
  outfile: join(racine, "dist/placette3d.js"), legalComments: "none", logLevel: "info",
});
copyFileSync(join(racine, "src/index.html"), join(racine, "dist/index.html"));
