// A static file server for the demo, with nothing to install:
//
//   node samples/web/serve.mjs [SITE_DIR] [PORT]
//
// SITE_DIR defaults to target/web/site (what setup.sh writes), PORT to
// 8765. It listens on 127.0.0.1 only. Any static server does, as long as
// it sends `application/wasm` for the kernel, and this one sends nothing
// a plain static host does not: no cross-origin isolation headers, which
// the page does not need (unkernel's worker and multi-CPU modes would),
// so what runs here runs on GitHub Pages.
import fs from "node:fs";
import http from "node:http";
import path from "node:path";
import { fileURLToPath } from "node:url";

const here = path.dirname(fileURLToPath(import.meta.url));
const root = path.resolve(process.argv[2] ?? path.join(here, "../../target/web/site"));
const port = Number(process.argv[3] ?? 8765);
const types = {
  ".html": "text/html; charset=utf-8",
  ".mjs": "text/javascript",
  ".js": "text/javascript",
  ".json": "application/json",
  ".wasm": "application/wasm",
  ".gz": "application/gzip",
  ".rb": "text/plain; charset=utf-8",
  ".txt": "text/plain; charset=utf-8",
  ".md": "text/plain; charset=utf-8",
  ".copyright": "text/plain; charset=utf-8",
};

if (!fs.existsSync(path.join(root, "index.html"))) {
  console.error(`${root} has no index.html; run samples/web/setup.sh first`);
  process.exit(1);
}

http
  .createServer((req, res) => {
    let file = path.join(root, decodeURIComponent(new URL(req.url, "http://localhost").pathname));
    if (file.endsWith(path.sep)) file = path.join(file, "index.html");
    if (!file.startsWith(root + path.sep) || !fs.existsSync(file) || !fs.statSync(file).isFile()) {
      res.writeHead(404, { "content-type": "text/plain" });
      res.end("not found\n");
      return;
    }
    res.writeHead(200, {
      "content-type": types[path.extname(file)] ?? "application/octet-stream",
      "content-length": fs.statSync(file).size,
    });
    fs.createReadStream(file).pipe(res);
  })
  .listen(port, "127.0.0.1", () => console.log(`serving ${root} at http://127.0.0.1:${port}/`));
