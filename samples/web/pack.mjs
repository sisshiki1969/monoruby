// Pack a directory into one file the page can fetch:
//
//   node pack.mjs TREE OUT_DIR [NAME]
//
// writes OUT_DIR/NAME.bundle.gz (every file's bytes, back to back, then
// gzip: a static host does not compress a file of no type it knows, and
// the tree shrinks to a third) and OUT_DIR/NAME.index.json ([path,
// offset, size, mode] per file, and [path, target] per symbolic link);
// NAME is "monoruby" unless given. The page inflates the bundle and
// slices it into an in-memory file system (index.html).
import fs from "node:fs";
import path from "node:path";
import zlib from "node:zlib";

const [tree, outDir, name = "monoruby"] = process.argv.slice(2);
if (!tree || !outDir) {
  console.error("usage: node pack.mjs TREE OUT_DIR [NAME]");
  process.exit(1);
}

const files = [];
const links = [];
const chunks = [];
let offset = 0;
const walk = (dir) => {
  for (const name of fs.readdirSync(dir).sort()) {
    const full = path.join(dir, name);
    const rel = path.relative(tree, full).split(path.sep).join("/");
    const stat = fs.lstatSync(full);
    if (stat.isSymbolicLink()) {
      links.push([rel, fs.readlinkSync(full)]);
    } else if (stat.isDirectory()) {
      walk(full);
    } else if (stat.isFile()) {
      const bytes = fs.readFileSync(full);
      files.push([rel, offset, bytes.length, stat.mode & 0o777]);
      chunks.push(bytes);
      offset += bytes.length;
    }
  }
};
walk(tree);

fs.mkdirSync(outDir, { recursive: true });
// The same tree packs to the same bytes (zlib writes no time stamp), so a
// bundle that did not change is not a new file to whoever publishes it.
const packed = zlib.gzipSync(Buffer.concat(chunks), { level: 9 });
fs.writeFileSync(path.join(outDir, `${name}.bundle.gz`), packed);
fs.writeFileSync(path.join(outDir, `${name}.index.json`), JSON.stringify({ files, links }));
const mib = (n) => (n / 2 ** 20).toFixed(1);
console.log(`${files.length} files, ${links.length} links, ${mib(offset)} MiB, ${mib(packed.length)} MiB packed`);
