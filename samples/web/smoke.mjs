// Run every example of the page in headless Chromium and report:
//
//   node samples/web/smoke.mjs [SITE_DIR | URL]
//
// Starts serve.mjs on a free port (or, given a URL, uses the site that is
// already there), opens the page, checks that it became cross-origin
// isolated and booted on several CPUs, runs each example with
// the JIT and one again with --no-jit and with the JIT log (unless
// setup.sh left that build out, JITLOG=0), and fails unless each exits 0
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
  // The page loads itself again once, through its service worker, to
  // become cross-origin isolated: ask until an answer comes back.
  let start = null;
  for (const deadline = Date.now() + 120_000; !start && Date.now() < deadline; ) {
    start = await page
      .evaluate(() => {
        const { ready, error, cpus, isolated } = window.monoruby ?? {};
        return ready || error ? { error, cpus, isolated } : null;
      })
      .catch(() => null); // navigating
    if (!start) await page.waitForTimeout(200);
  }
  if (!start) throw new Error("the page did not start in two minutes");
  if (start.error) throw new Error(`the page did not start: ${start.error}`);
  console.log(await page.textContent("#status"));
  // Chromium can always be isolated; a machine with fewer than four
  // threads is given one CPU without it (`?cpus=1` asks for that too).
  const threads = await page.evaluate(() => navigator.hardwareConcurrency);
  if (!new URL(page.url()).searchParams.has("cpus") && threads >= 4 && !(start.isolated && start.cpus > 1)) {
    failed++;
    console.log(`FAILED: ${threads} threads, but the guest has ${start.cpus} CPU and the page is ${start.isolated ? "" : "not "}isolated`);
  }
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
    // With more than one CPU, Doom draws its frames in forked processes
    // once the first few are out, and says so when it ends.
    if (name.startsWith("Doom") && start.cpus > 1) {
      const output = (await page.evaluate(() => window.monoruby.last.output)) ?? "";
      if (!/drawn by \d+ forked processes/.test(output)) {
        failed++;
        console.log(`FAILED: ${start.cpus} CPUs, but no frame was drawn by a forked process`);
      }
    }
  }
  await page.selectOption("#example", examples[1]);
  await page.check("#nojit");
  await run(`${examples[1]}, --no-jit`);
  await page.uncheck("#nojit");
  // The build that logs what the JIT compiles, when setup.sh made one
  // (JITLOG=0 leaves it out): the log goes to its own pane, and the
  // program's output stays what it was.
  if (await page.isVisible("#jitlog")) {
    await page.check("#jitlog");
    await run(`${examples[1]}, JIT log`);
    const log = (await page.evaluate(() => window.monoruby.last.log)) ?? "";
    const units = log.split("\n").filter((line) => line.startsWith("==> start")).length;
    console.log(`${log.length} bytes of log, ${units} compilations`);
    if (!units || !(await page.isVisible("#log"))) {
      failed++;
      console.log("FAILED: the JIT log pane did not show a compilation");
    }
    await page.uncheck("#jitlog");
  } else {
    console.log("\n== JIT log: skipped (no jitlog bundle)");
  }
} finally {
  await browser.close();
  server?.kill();
}
process.exit(failed ? 1 : 0);
