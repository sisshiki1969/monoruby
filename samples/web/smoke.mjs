// Run every example of the page in headless Chromium and report:
//
//   node samples/web/smoke.mjs [SITE_DIR]
//
// Starts serve.mjs on a free port, opens the page, runs each example with
// the JIT and the first one again with --no-jit, and fails unless each
// exits 0 with some output. Needs the `playwright` package (resolved the
// CommonJS way, so a global install on NODE_PATH does) and its Chromium.
import { spawn } from "node:child_process";
import { createRequire } from "node:module";
import net from "node:net";
import path from "node:path";
import { fileURLToPath } from "node:url";

const here = path.dirname(fileURLToPath(import.meta.url));
const site = path.resolve(process.argv[2] ?? path.join(here, "../../target/web/site"));
const { chromium } = createRequire(import.meta.url)("playwright");

const port = await new Promise((resolve) => {
  const probe = net.createServer().listen(0, "127.0.0.1", () => {
    const { port } = probe.address();
    probe.close(() => resolve(port));
  });
});
const server = spawn(process.execPath, [path.join(here, "serve.mjs"), site, String(port)], { stdio: ["ignore", "pipe", "inherit"] });
await new Promise((resolve, reject) => {
  server.stdout.once("data", resolve);
  server.once("exit", (code) => reject(new Error(`serve.mjs exited with ${code}`)));
});

let failed = 0;
const browser = await chromium.launch();
try {
  const page = await browser.newPage();
  page.on("pageerror", (e) => console.log("page error:", String(e)));
  await page.goto(`http://127.0.0.1:${port}/`);
  await page.waitForFunction(() => window.monoruby?.ready || window.monoruby?.error, null, { timeout: 120_000 });
  const error = await page.evaluate(() => window.monoruby.error);
  if (error) throw new Error(`the page did not start: ${error}`);
  console.log(await page.textContent("#status"));

  const run = async (label) => {
    await page.click("#run");
    await page.waitForFunction(() => !document.getElementById("run").disabled, null, { timeout: 300_000 });
    const last = await page.evaluate(() => window.monoruby.last);
    const ok = last.end?.type === "exit" && last.end.code === 0 && last.output.trim() !== "";
    if (!ok) failed++;
    console.log(`\n== ${label}: ${ok ? "ok" : "FAILED"} (${await page.textContent("#status")})`);
    console.log((last.output ?? last.error).trimEnd());
  };
  const examples = await page.$$eval("#example option", (options) => options.map((o) => o.value));
  for (const name of examples) {
    await page.selectOption("#example", name);
    await run(name);
  }
  await page.selectOption("#example", examples[1]);
  await page.check("#nojit");
  await run(`${examples[1]}, --no-jit`);
  if (process.env.SCREENSHOT) await page.screenshot({ path: process.env.SCREENSHOT, fullPage: true });
} finally {
  await browser.close();
  server.kill();
}
process.exit(failed ? 1 : 0);
