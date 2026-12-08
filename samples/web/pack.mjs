// Pack a directory into one file the page can fetch:
//
//   node pack.mjs TREE OUT_DIR [NAME]
//
// writes OUT_DIR/NAME.bundle (every file's bytes, back to back) and
// OUT_DIR/NAME.index.json ([path, offset, size, mode] per file, and
// [path, target] per symbolic link); NAME is "monoruby" unless given. The
// page slices the bundle into an in-memory file system (index.html).
import fs from "node:fs";
import path from "node:path";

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
fs.writeFileSync(path.join(outDir, `${name}.bundle`), Buffer.concat(chunks));
fs.writeFileSync(path.join(outDir, `${name}.index.json`), JSON.stringify({ files, links }));
console.log(`${files.length} files, ${links.length} links, ${(offset / 2 ** 20).toFixed(1)} MiB`);
