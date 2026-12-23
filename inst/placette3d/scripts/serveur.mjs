// Petit serveur statique : dist/ + un dossier de donnees sous /data/ (pour la capture et les essais).
import { createServer } from "node:http";
import { readFile } from "node:fs/promises";
import { dirname, join, normalize } from "node:path";
import { fileURLToPath } from "node:url";

const racine = join(dirname(fileURLToPath(import.meta.url)), "..", "dist");
const donnees = process.argv[2];
const port = Number(process.argv[3] ?? 8765);
const types = { ".html": "text/html", ".js": "text/javascript", ".json": "application/json", ".tif": "image/tiff", ".bin": "application/octet-stream" };
createServer(async (req, res) => {
  const url = new URL(req.url, "http://x").pathname;
  const dossier = url.startsWith("/data/") ? donnees : racine;
  const rel = normalize(url.startsWith("/data/") ? url.slice(6) : url === "/" ? "index.html" : url.slice(1));
  if (rel.startsWith("..")) { res.writeHead(403).end(); return; }
  try {
    const buf = await readFile(join(dossier, rel));
    const ext = rel.slice(rel.lastIndexOf("."));
    res.writeHead(200, { "content-type": types[ext] ?? "application/octet-stream", "accept-ranges": "none" }).end(buf);
  } catch { res.writeHead(404).end(); }
}).listen(port, "127.0.0.1", () => console.log(`http://127.0.0.1:${port}/`));
