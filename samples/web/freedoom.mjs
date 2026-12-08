// Fetch a Freedoom release and take files out of it:
//
//   node freedoom.mjs VERSION DEST_DIR FILE...
//
// downloads freedoom-VERSION.zip from the project's GitHub releases and
// writes the named files of it (say freedoom1.wad COPYING.txt) into
// DEST_DIR. Freedoom's levels, graphics and sounds are BSD-licensed
// (https://freedoom.github.io); the Doom example of the page plays them.
// setup.sh calls this.
import fs from "node:fs";
import path from "node:path";
import zlib from "node:zlib";

const [version, dest, ...wanted] = process.argv.slice(2);
if (!version || !dest || !wanted.length) {
  console.error("usage: node freedoom.mjs VERSION DEST_DIR FILE...");
  process.exit(1);
}

const url = `https://github.com/freedoom/freedoom/releases/download/v${version}/freedoom-${version}.zip`;
const res = await fetch(url);
if (!res.ok) throw new Error(`${url}: HTTP ${res.status}`);
const zip = Buffer.from(await res.arrayBuffer());

// The central directory, found from the end-of-central-directory record
// at the end of the file (there is no ZIP64 or encryption in this one).
const eocd = zip.lastIndexOf(Buffer.from("PK\x05\x06", "latin1"));
if (eocd < 0) throw new Error(`${url}: not a zip file`);
let at = zip.readUInt32LE(eocd + 16);
for (let left = zip.readUInt16LE(eocd + 10); left > 0; left--) {
  if (zip.readUInt32LE(at) !== 0x02014b50) throw new Error(`${url}: bad central directory`);
  const method = zip.readUInt16LE(at + 10);
  const packed = zip.readUInt32LE(at + 20);
  const nameLength = zip.readUInt16LE(at + 28);
  const local = zip.readUInt32LE(at + 42);
  const name = zip.toString("utf8", at + 46, at + 46 + nameLength);
  const file = name.split("/").pop();
  if (wanted.includes(file)) {
    const data = local + 30 + zip.readUInt16LE(local + 26) + zip.readUInt16LE(local + 28);
    const bytes = zip.subarray(data, data + packed);
    if (method !== 0 && method !== 8) throw new Error(`${name}: compression method ${method}`);
    fs.mkdirSync(dest, { recursive: true });
    fs.writeFileSync(path.join(dest, file), method === 8 ? zlib.inflateRawSync(bytes) : bytes);
    wanted.splice(wanted.indexOf(file), 1);
  }
  at += 46 + nameLength + zip.readUInt16LE(at + 30) + zip.readUInt16LE(at + 32);
}
if (wanted.length) throw new Error(`${url}: no ${wanted.join(", ")} in it`);
