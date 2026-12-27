// Measures rendering performance in headless Chrome. Run with make perf (run make build first).
// Opens perf/rows, presses the same operations as js-framework-benchmark, and prints the median time from the press until the DOM is rendered (through layout).
// Setup operations also wait until rendered. Set the Chrome path with the CHROME environment variable
import { spawn } from "node:child_process";
import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

const chrome = process.env.CHROME ?? "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome";
const port = 8092;
const debugPort = 9335;
const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));

// The file server and Chrome. Stopped at the end
// Serves _build/default and opens /perf/rows/
const server = spawn("_build/default/examples/serve.exe", [], {
  env: { ...process.env, PORT: String(port), ROOT: "_build/default" },
  stdio: "ignore",
});
const profile = mkdtempSync(join(tmpdir(), "uuu-chrome-"));
const browser = spawn(chrome, ["--headless=new", `--remote-debugging-port=${debugPort}`, `--user-data-dir=${profile}`, "about:blank"], { stdio: "ignore" });
// Removes the profile after Chrome exits (Chrome writes to it until then)
const stop = async () => {
  server.kill();
  const exited = new Promise((resolve) => browser.once("exit", resolve));
  browser.kill();
  await exited;
  rmSync(profile, { recursive: true, force: true, maxRetries: 20, retryDelay: 100 });
};

// Waits for Chrome to start, then connects to the page
let page;
for (let i = 0; i < 50 && !page; i++) {
  await sleep(100);
  try {
    const targets = await (await fetch(`http://127.0.0.1:${debugPort}/json`)).json();
    page = targets.find((target) => target.type === "page");
  } catch {}
}
const ws = new WebSocket(page.webSocketDebuggerUrl);
await new Promise((resolve) => ws.addEventListener("open", resolve));
let id = 0;
const waits = new Map();
const errors = [];
ws.addEventListener("message", (message) => {
  const data = JSON.parse(message.data);
  if (data.id && waits.has(data.id)) {
    waits.get(data.id)(data.result);
    waits.delete(data.id);
  }
  if (data.method === "Runtime.exceptionThrown") errors.push(data.params.exceptionDetails.text);
  if (data.method === "Runtime.consoleAPICalled" && data.params.type === "error")
    errors.push(data.params.args.map((arg) => arg.value ?? arg.description).join(" "));
});
const send = (method, params = {}) =>
  new Promise((resolve) => {
    const i = ++id;
    waits.set(i, resolve);
    ws.send(JSON.stringify({ id: i, method, params }));
  });
const evaluate = async (expression) => (await send("Runtime.evaluate", { expression, returnByValue: true })).result.value;
await send("Runtime.enable");

// Presses, then measures the time until the condition holds (an expression on the current table; before is the table before the press). Checks on every DOM change; once it holds, forces layout and stops
const table = `(() => {
  const rows = document.querySelectorAll('tbody tr');
  return { count: rows.length, first: rows[0]?.cells[0].textContent, second: rows[1]?.cells[0].textContent, label: rows[0]?.cells[1].textContent };
})()`;
const measure = async (click, condition) => {
  const result = await send("Runtime.evaluate", {
    awaitPromise: true,
    returnByValue: true,
    expression: `new Promise((resolve, reject) => {
      const before = ${table};
      const done = () => { const now = ${table}; return ${condition}; };
      const start = performance.now();
      const finish = () => { document.body.offsetHeight; resolve(performance.now() - start); };
      const observer = new MutationObserver(() => { if (done()) { observer.disconnect(); finish(); } });
      observer.observe(document.body, { subtree: true, childList: true, attributes: true, characterData: true });
      setTimeout(() => { observer.disconnect(); reject(new Error('timed out: ' + ${JSON.stringify(condition)})); }, 10000);
      ${click};
    })`,
  });
  if (result.exceptionDetails) throw new Error(result.exceptionDetails.exception?.description ?? result.exceptionDetails.text);
  return result.result.value;
};
const press = (id) => `document.querySelector('#${id}').click()`;

// The same operations as js-framework-benchmark. setup prepares the table, then run is measured
const cases = [
  { name: "create: 1,000 rows", setup: [[press("clear"), "now.count === 0"]], run: [press("run"), "now.count === 1000"] },
  { name: "replace: 1,000 rows with 1,000 new rows", setup: [[press("run"), "now.count === 1000 && now.first !== before.first"]], run: [press("run"), "now.count === 1000 && now.first !== before.first"] },
  { name: "partial update: every 10th of 1,000 rows", setup: [[press("run"), "now.count === 1000 && now.first !== before.first"]], run: [press("update"), "now.label !== before.label"] },
  { name: "select: highlight 1 row", setup: [[press("run"), "now.count === 1000 && now.first !== before.first"]], run: ["document.querySelectorAll('tbody tr')[1].cells[1].firstChild.click()", "document.querySelectorAll('tbody tr')[1].className === 'danger'"] },
  { name: "swap: rows 2 and 999", setup: [[press("run"), "now.count === 1000 && now.first !== before.first"]], run: [press("swaprows"), "now.second !== before.second"] },
  { name: "remove: 1 row", setup: [[press("run"), "now.count === 1000 && now.first !== before.first"]], run: ["document.querySelectorAll('tbody tr')[4].cells[2].firstChild.click()", "now.count === 999"] },
  { name: "create: 10,000 rows", setup: [[press("clear"), "now.count === 0"]], run: [press("runlots"), "now.count === 10000"] },
  { name: "append: 1,000 rows to 1,000 rows", setup: [[press("run"), "now.count === 1000 && now.first !== before.first"]], run: [press("add"), "now.count === 2000"] },
  { name: "clear: 1,000 rows", setup: [[press("run"), "now.count === 1000 && now.first !== before.first"]], run: [press("clear"), "now.count === 0"] },
];

// The first few runs warm up the JIT and are discarded
const warmup = 3;
const repeat = 10;
let failed = false;
for (const { name, setup, run } of cases) {
  await send("Page.navigate", { url: `http://127.0.0.1:${port}/perf/rows/` });
  await sleep(500);
  const times = [];
  try {
    for (let i = 0; i < warmup + repeat; i++) {
      for (const [click, condition] of setup) {
        // Skips setup that already holds before the press, such as clearing an empty table
        if (!(await evaluate(`(() => { const now = ${table}; const before = now; return ${condition}; })()`))) await measure(click, condition);
      }
      const time = await measure(...run);
      if (i >= warmup) times.push(time);
    }
    times.sort((a, b) => a - b);
    const median = times[Math.floor(times.length / 2)];
    console.log(`${median.toFixed(1).padStart(8)} ms  ${name} (${times[0].toFixed(1)}-${times.at(-1).toFixed(1)} ms)`);
  } catch (e) {
    failed = true;
    console.log(`FAIL ${name}: ${e.message}`);
  }
}
if (errors.length > 0) {
  failed = true;
  console.log(`Exceptions or errors: ${errors.join(" / ")}`);
}

ws.close();
await stop();
if (failed) process.exit(1);
