// Run every example of the page in headless Chromium and report:
//
//   node samples/web/smoke.mjs [SITE_DIR | URL]
//
// Starts serve.mjs on a free port (or, given a URL, uses the site that is
// already there), opens the page, runs each example with
// the JIT and one again with --no-jit, and fails unless each exits 0
// with some output (for an image: every row or a frame drawn, and not
// blank). An example that takes keys runs without a keyboard, which the
// Doom one answers with a short walk; it is skipped if setup.sh left it
// out (DOOM=0). With SCREENSHOT=DIR it saves the page after each image
// example as DIR/<example>.png. Needs the `playwright` package (resolved
// the CommonJS way, so a global install on NODE_PATH does) and its
// Chromium.
import { spawn } from "node:child_process";
import { createRequire } from "node:module";
import net from "node:net";
import path from "node:path";
import { fileURLToPath } from "node:url";

const here = path.dirname(fileURLToPath(import.meta.url));
const { chromium } = createRequire(import.meta.url)("playwright");

let url = process.argv[2];
let server = null;
if (!/^https?:/.test(url ?? "")) {
  const site = path.resolve(url ?? path.join(here, "../../target/web/site"));
  const port = await new Promise((resolve) => {
    const probe = net.createServer().listen(0, "127.0.0.1", () => {
      const { port } = probe.address();
      probe.close(() => resolve(port));
    });
  });
  server = spawn(process.execPath, [path.join(here, "serve.mjs"), site, String(port)], { stdio: ["ignore", "pipe", "inherit"] });
  await new Promise((resolve, reject) => {
    server.stdout.once("data", resolve);
    server.once("exit", (code) => reject(new Error(`serve.mjs exited with ${code}`)));
  });
  url = `http://127.0.0.1:${port}/`;
}

let failed = 0;
const browser = await chromium.launch();
try {
  const page = await browser.newPage();
  page.on("pageerror", (e) => console.log("page error:", String(e)));
  await page.goto(url);
  await page.waitForFunction(() => window.monoruby?.ready || window.monoruby?.error, null, { timeout: 120_000 });
  const error = await page.evaluate(() => window.monoruby.error);
  if (error) throw new Error(`the page did not start: ${error}`);
  console.log(await page.textContent("#status"));
  await page.evaluate(() => { window.monoruby.noKeys = true; });

  const run = async (label) => {
    await page.click("#run");
    await page.waitForFunction(() => !document.getElementById("run").disabled, null, { timeout: 600_000 });
    const last = await page.evaluate(() => window.monoruby.last);
    // An image must be complete and not blank: some pixels dark, some not.
    let ink = null;
    if (last.image) {
      ink = await page.evaluate(() => {
        const canvas = document.getElementById("image");
        const { data } = canvas.getContext("2d").getImageData(0, 0, canvas.width, canvas.height);
        let dark = 0;
        for (let i = 0; i < data.length; i += 4) if (data[i] + data[i + 1] + data[i + 2] < 384) dark++;
        return { dark, pixels: data.length / 4 };
      });
    }
    const drawn = last.image && (last.image.frames ?? 0) + (last.image.rows === last.image.height ? 1 : 0) > 0;
    const produced = last.image ? drawn && ink.dark > 0 && ink.dark < ink.pixels : (last.output ?? "").trim() !== "";
    const ok = last.end?.type === "exit" && last.end.code === 0 && produced;
    if (!ok) failed++;
    console.log(`\n== ${label}: ${ok ? "ok" : "FAILED"} (${await page.textContent("#status")})`);
    if (last.image) console.log(`${JSON.stringify(last.image)}, ${ink.dark} of ${ink.pixels} pixels dark`);
    console.log((last.output ?? last.error).trimEnd());
    if (last.image && process.env.SCREENSHOT) {
      const file = label.toLowerCase().replace(/[^a-z0-9]+/g, "_").replace(/^_|_$/g, "") + ".png";
      await page.screenshot({ path: path.join(process.env.SCREENSHOT, file), fullPage: true });
    }
  };
  const examples = await page.$$eval("#example option", (options) => options.map((o) => o.value));
  for (const name of examples) {
    if (name.startsWith("Doom") && !(await page.evaluate(async () => (await fetch("doom.index.json")).ok))) {
      console.log(`\n== ${name}: skipped (no doom bundle)`);
      continue;
    }
    await page.selectOption("#example", name);
    await run(name);
  }
  await page.selectOption("#example", examples[1]);
  await page.check("#nojit");
  await run(`${examples[1]}, --no-jit`);
} finally {
  await browser.close();
  server?.kill();
}
process.exit(failed ? 1 : 0);
