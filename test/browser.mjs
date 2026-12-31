// Checks the examples in headless Chrome. Run with make test-browser (after make build).
// Starts the server and Chrome, clicks and types through the DevTools Protocol, and reads the screen. Set CHROME to change the Chrome path
import { spawn } from "node:child_process";
import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

const chrome = process.env.CHROME ?? "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome";
const port = 8091;
const debugPort = 9334;
const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms));

// The server and Chrome. Stopped at the end
// Serves _build/default: examples at /examples/<name>/, test pages at /test/pages/<name>/
const server = spawn("_build/default/examples/serve.exe", [], {
  env: { ...process.env, PORT: String(port), ROOT: "_build/default" },
  stdio: "ignore",
});
const profile = mkdtempSync(join(tmpdir(), "uuu-chrome-"));
const browser = spawn(chrome, ["--headless=new", `--remote-debugging-port=${debugPort}`, `--user-data-dir=${profile}`, "about:blank"], { stdio: "ignore" });
// Remove the profile after Chrome exits (it writes to it until then)
const stop = async () => {
  server.kill();
  const exited = new Promise((resolve) => browser.once("exit", resolve));
  browser.kill();
  await exited;
  rmSync(profile, { recursive: true, force: true, maxRetries: 20, retryDelay: 100 });
};

// Wait for Chrome to start, then connect to the page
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

// Screen text (newlines become " | "), click a button, type into an input
const text = () => evaluate("document.body.innerText.replace(/\\n+/g, ' | ')");
const click = (label, n = 0) =>
  evaluate(`[...document.querySelectorAll('button')].filter((b) => b.textContent === ${JSON.stringify(label)})[${n}].click()`);
const type = (selector, value) =>
  evaluate(`(() => { const el = document.querySelector(${JSON.stringify(selector)}); el.focus(); el.value = ${JSON.stringify(value)}; el.dispatchEvent(new Event('input', { bubbles: true })); })()`);
const open = async (path) => {
  await send("Page.navigate", { url: `http://127.0.0.1:${port}/${path}/` });
  await sleep(300);
};
// Wait until a condition holds (for async atoms)
const until = async (condition) => {
  for (let i = 0; i < 40; i++) {
    if (await condition()) return true;
    await sleep(50);
  }
  return false;
};

let failures = 0;
const check = (name, ok, detail = "") => {
  if (!ok) failures++;
  console.log(`${ok ? "ok  " : "FAIL"} ${name}${ok ? "" : ` (${detail})`}`);
};

// 01_simple
await open("examples/01_simple");
await click("+1");
await click("+1");
await click("-1");
await sleep(50);
check("01_simple: +1 +1 -1 gives 1", (await text()).includes(" 1 "), await text());

// 02_react todo: adding, checking and deleting do not recreate the other li
await open("examples/02_react");
for (const title of ["a", "b", "c"]) {
  await type("input[type=text]", title);
  await click("Add");
  await sleep(50);
}
check("todo: adds 3 items (submitting the form does not navigate)", (await text()).includes("3 left"), await text());
check("todo: form reset clears the input after adding", (await evaluate("document.querySelector('input[type=text]').value")) === "");
await evaluate("window.items = [...document.querySelectorAll('li')]");
await evaluate("document.querySelectorAll('li input')[1].click()");
await sleep(50);
check(
  "todo: checking does not recreate li",
  await evaluate("[...document.querySelectorAll('li')].every((li, i) => li === window.items[i])"),
);
await click("Delete", 0);
await sleep(50);
check(
  "todo: deleting keeps the remaining li and their checks",
  await evaluate(
    "[...document.querySelectorAll('li')].every((li, i) => li === window.items[i + 1]) && document.querySelectorAll('li input')[0].checked",
  ),
);
check("todo: keeps focus on the input being typed in", await evaluate("document.activeElement.type === 'text'"));

// 02_react tabs: changed in a transition, so the previous content stays while loading. The content is swapped in a view transition
// On each startViewTransition call, record the named elements (class attribute:name class) at the old snapshot and after the update, and whether the browser ran it
await evaluate(`(() => {
  window.viewTransitions = [];
  const start = document.startViewTransition.bind(document);
  document.startViewTransition = (update) => {
    const named = () => [...document.querySelectorAll('*')].filter((el) => el.style.viewTransitionName).map((el) => el.className + ':' + el.style.viewTransitionName + ' ' + el.style.viewTransitionClass);
    const record = { old: named(), types: [...(update.types ?? [])] };
    window.viewTransitions.push(record);
    const transition = start(update);
    transition.updateCallbackDone.then(() => (record.new = named()));
    // On duplicate names etc., the browser skips the view transition and rejects ready
    transition.ready.then(() => (record.ready = true), (e) => (record.error = String(e)));
    return transition;
  };
})()`);
check("tabs: shows loading first, then the content", await until(async () => (await text()).includes("A new version is out")), await text());
await click("Usage");
await sleep(50);
check(
  "tabs: keeps the previous content while loading, without showing loading",
  (await text()).includes("A new version is out") && !(await text()).includes("loading"),
  await text(),
);
check("tabs: transition pending is true while loading", (await text()).includes("Switching"), await text());
check("tabs: swaps in the next content once loaded", await until(async () => (await text()).includes("Click a tab")), await text());
check("tabs: pending goes back to false after rendering", !(await text()).includes("Switching"), await text());
const viewTransitions = await evaluate("window.viewTransitions");
check("tabs: a transition swaps the content inside a view transition, with a name and class", viewTransitions.length === 1 && viewTransitions[0].old.some((entry) => /^tab-content:uuu-\d+ tab-content$/.test(entry)), JSON.stringify(viewTransitions));
check("tabs: going forward passes the transition type forward", JSON.stringify(viewTransitions[0].types) === '["forward"]', JSON.stringify(viewTransitions[0]));
check("tabs: the browser runs the view transition without skipping it", await until(() => evaluate("window.viewTransitions[0].ready === true")), await evaluate("String(window.viewTransitions[0].error)"));
check("tabs: restores the element style after the view transition", await until(() => evaluate("document.querySelector('.tab-content').getAttribute('style') === null || document.querySelector('.tab-content').getAttribute('style') === ''")));
await type("input[type=text]", "urgent");
await click("Add");
await sleep(50);
check("tabs: urgent updates do not use a view transition", (await evaluate("window.viewTransitions.length")) === 1);
check(
  "tabs: marks the selected tab with aria-pressed",
  await evaluate("[...document.querySelectorAll('button[aria-pressed=true]')].map((button) => button.textContent).join() === 'Usage'"),
);

// 02_react lazy: loads only on first open
await click("Open settings");
await sleep(50);
check("lazy: shows the suspense fallback while loading", (await text()).includes("loading"), await text());
check("lazy: renders with the loaded view function", await until(async () => (await text()).includes("Settings for uuu")), await text());
check("lazy: when suspense swaps loading for the content, it does so inside a view transition (React's reveal)", (await evaluate("window.viewTransitions.length")) === 2, await evaluate("JSON.stringify(window.viewTransitions)"));
await click("Close settings");
await sleep(50);
await click("Open settings");
await sleep(50);
check("lazy: once loaded, reopening does not load again", (await text()).includes("Settings for uuu") && !(await text()).includes("loading"), await text());
check("lazy: no view transition when rendered without the fallback", (await evaluate("window.viewTransitions.length")) === 2, await evaluate("JSON.stringify(window.viewTransitions)"));

// 02_react cards: the list card and the open card share a name, so the browser moves them as one element (React's ViewTransition share)
await click("Eio");
check("cards: opens inside a transition", await until(async () => (await text()).includes("Back to list")), await text());
await until(() => evaluate("window.viewTransitions[2]?.ready !== undefined || window.viewTransitions[2]?.error !== undefined"));
const opened = await evaluate("window.viewTransitions[2]");
check(
  "cards: the list card in the old view and the open card share a name, and the open card's class is share",
  opened.old.includes("card:card-2 ") && opened.new.includes("card:card-2 card") && opened.ready === true,
  JSON.stringify(opened),
);
await click("Back to list");
check("cards: goes back to the list", await until(async () => (await text()).includes("OCaml") && !(await text()).includes("Back to list")), await text());
await until(() => evaluate("window.viewTransitions[3]?.ready !== undefined || window.viewTransitions[3]?.error !== undefined"));
const closed = await evaluate("window.viewTransitions[3]");
check(
  "cards: going back, the list card is share and the other cards are enter (no class, as none is given)",
  closed.new.includes("card:card-2 card") && closed.new.includes("card:card-1 ") && closed.ready === true,
  JSON.stringify(closed),
);

// 03_react_jotai: list, detail, edit and save
await open("examples/03_react_jotai");
check("notes: shows the list", await until(async () => (await text()).includes("Reading list")), await text());
check("notes: shows the count derived from the list", (await text()).includes("2 notes"), await text());
await click("Reading list");
check("notes: shows the selected note", await until(async () => (await text()).includes("Real World OCaml")), await text());
await click("Edit");
await sleep(50);
check("notes: counts from 0 s when editing starts", (await text()).includes("Editing for 0 s"), await text());
check("notes: counts up every second while the form is mounted", await until(async () => (await text()).includes("Editing for 1 s")), await text());
await type("#title", "");
await click("Save");
await sleep(50);
check(
  "notes: cannot type or click while saving (fieldset disabled)",
  await evaluate("['#title', '#body', 'button[type=button]'].every((selector) => document.querySelector('form ' + selector).matches(':disabled')) && document.querySelector('form button').textContent === 'Saving'"),
);
check("notes: shows the save failure", await until(async () => (await text()).includes("Title is empty")), await text());
check("notes: the form keeps its content after a failure", (await evaluate("document.querySelector('#body').value")) === "Real World OCaml");
await type("#title", "Finished book");
await type("#body", "A book about OCaml");
await click("Save");
check(
  "notes: refetches the list and detail after saving",
  await until(
    async () =>
      (await text()).includes("Finished book") &&
      (await text()).includes("A book about OCaml") &&
      (await evaluate("[...document.querySelectorAll('button')].some((b) => b.textContent === 'Edit')")),
  ),
  await text(),
);

// 04_effect: loading while fetching, no refetch when going back
await open("examples/04_effect");
check("04_effect: shows the first account", await until(async () => (await text()).includes("account 1")), await text());
await click("Next");
await sleep(50);
check("04_effect: loading while fetching", (await text()).includes("loading"), await text());
check("04_effect: shows the next account", await until(async () => (await text()).includes("account 2")), await text());
await click("Previous");
await sleep(50);
check("04_effect: does not refetch an account already fetched", (await text()).includes("account 1"), await text());
for (let i = 0; i < 3; i++) await click("Next");
check("04_effect: a failed fetch shows in the suspense error", await until(async () => (await text()).includes("account 4 not found")), await text());
await click("Previous");
check("04_effect: changing the ID recreates the suspense and fetches again", await until(async () => (await text()).includes("account 3:")), await text());

// 04_effect: ?fake swaps in the fake handler
await send("Page.navigate", { url: `http://127.0.0.1:${port}/examples/04_effect/?fake` });
await sleep(300);
check("04_effect: ?fake fetches with the fake handler", await until(async () => (await text()).includes("account 1: fake 1")), await text());

// 05_verified: a shop whose cart and checkout are proved in Rocq
await open("examples/05_verified");
const disabled = () => evaluate("[...document.querySelectorAll('button')].map((b) => b.disabled)");
check("05_verified: an empty cart cannot be paid", (await text()).includes("pay $0") && (await disabled()).at(-1), await text());
await click("add coffee");
await click("add cake");
check("05_verified: the cart shows what was added", (await text()).includes("remove coffee") && (await text()).includes("remove cake") && (await text()).includes("pay $8"), await text());
await click("pay $8");
await click("paying...");
await sleep(50);
check("05_verified: while paying, every button is disabled", (await text()).includes("paying...") && (await disabled()).every((d) => d), await disabled());
check("05_verified: a paid cart becomes an order and the cart empties", await until(async () => (await text()).includes("order 1: coffee, cake ($8), receipt R-001") && (await text()).includes("pay $0")), await text());
check("05_verified: clicking the disabled paying button charges nothing more", !(await text()).includes("order 2"), await text());
await click("add cake");
await click("add cake");
await click("add cake");
await click("pay $15");
check("05_verified: a declined payment keeps the cart", await until(async () => (await text()).includes("declined: over the card limit") && (await text()).includes("pay $15")), await text());
await click("remove cake");
await click("pay $10");
check("05_verified: after a decline the cart can be changed and paid", await until(async () => (await text()).includes("order 2: cake, cake ($10), receipt R-002")), await text());
check("05_verified: earlier orders are kept", (await text()).includes("order 1: coffee, cake ($8)"), await text());

// 06_net: a guestbook whose client and server (serve.exe) share a specification proved in Rocq, over a network that
// may lose and repeat messages
await open("examples/06_net");
const notes = () => evaluate("[...document.querySelectorAll('li')].map((li) => li.textContent)");
const idle = () => evaluate("!document.querySelector('button').disabled");
// Wait longer than until: a request sent again waits up to 3 s
const eventually = async (condition) => {
  for (let i = 0; i < 100; i++) {
    if (await condition()) return true;
    await sleep(100);
  }
  return false;
};
check("06_net: loads the notes from the server", await until(idle), await text());
await type("input[name=note]", 'a "quoted" note (with 括弧)');
await click("Post");
check("06_net: a posted note comes back from the server", await until(async () => (await notes()).at(-1) === '1. a "quoted" note (with 括弧)' && (await idle())), await notes());
// The server cannot be reached: the post waits in the outbox, and the page is reloaded
await send("Network.enable");
await send("Network.setBlockedURLs", { urls: ["*/06_net/api"] });
await type("input[name=note]", "sent while offline");
await click("Post");
await sleep(300);
check("06_net: while the server cannot be reached, the post waits", !(await idle()) && (await evaluate("localStorage.length")) === 1, await text());
await open("examples/06_net");
await send("Network.setBlockedURLs", { urls: [] });
check("06_net: after a reload, the post in the outbox is sent and shown once", await eventually(async () => (await idle()) && JSON.stringify(await notes()) === JSON.stringify(['1. a "quoted" note (with 括弧)', "2. sent while offline"])), await notes());
check("06_net: the outbox is empty again", (await evaluate("localStorage.getItem('uuu.net.outbox /06_net/api')")) === "[]", await evaluate("JSON.stringify(localStorage)"));

// regions: the order of the places that rerender
await open("test/pages/regions");
const mounts = () => evaluate("window.mounts");
check("regions: draws first", await until(async () => (await text()).includes("slow 0 later 0")), await text());
check("regions: an exception inside memo shows in the outer suspense error", (await text()).includes("broken error"), await text());
await click("bump");
await sleep(50);
check("regions: while a rerender waits, atoms read after the wait are not unmounted", (await mounts()) === 1, await mounts());
check("regions: draws the rerendered result", await until(async () => (await text()).includes("slow 1 later 0")), await text());
check("regions: does not remount after rendering", (await mounts()) === 1, await mounts());
await click("transition");
await sleep(50);
check("regions: an update inside start_transition keeps the previous content while waiting", (await text()).includes("slow 1 later 0") && !(await text()).includes("loading"), await text());
check("regions: an update inside start_transition changes outside the suspense too (unchanged while waiting)", (await text()).includes("count 1") && (await text()).includes("memo 1"), await text());
check("regions: draws the new result after start_transition", await until(async () => (await text()).includes("slow 2 later 0")), await text());
check("regions: after start_transition, everything updates together", (await text()).includes("count 2") && (await text()).includes("memo 2"), await text());
await evaluate("window.kept = document.querySelector('#kept'); window.kept.value = 'typed'; window.refs.length = 0");
await click("bump");
await sleep(20);
check("regions: other updates show the fallback while waiting", (await text()).includes(" loading"), await text());
check("regions: hides the previous content while waiting instead of discarding it", await evaluate("document.querySelector('#kept') === window.kept && document.querySelector('#slow').style.display === 'none'"));
check("regions: refs in hidden content get their cleanup called (as in React's Suspense)", (await evaluate("window.refs.at(-1)")) === "detach", await evaluate("JSON.stringify(window.refs)"));
check("regions: waiting inside a fallback shows the outer suspense fallback", (await text()).includes("outer loading"), await text());
check("regions: waiting inside memo shows the outer suspense fallback", (await text()).includes("memo loading"), await text());
check("regions: after waiting, restores the hidden content with its typed value",
  await until(() => evaluate("document.querySelector('#kept') === window.kept && document.querySelector('#slow').style.display === '' && window.kept.value === 'typed'")));
check("regions: refs in restored content are called again once visible",
  (await evaluate("JSON.stringify(window.refs)")) === JSON.stringify(["detach", "attach "]),
  await evaluate("JSON.stringify(window.refs)"));
check("regions: when restored content has a new inline ref, only the new one is called, and the old cleanup is not lost",
  await evaluate("(() => { const r = window.inlineRefs; const n = (p) => r.filter((x) => x.startsWith(p)).length; return n('attach') - n('detach') === 1 && r.at(-1).startsWith('attach'); })()"),
  await evaluate("JSON.stringify(window.inlineRefs)"));
await click("fix");
await sleep(50);
check("regions: a suspense that caught an exception stays in error until recreated (as in React's ErrorBoundary)", (await text()).includes("broken error"), await text());
await click("toggle");
await sleep(400);
check("regions: does not draw later into a place removed while waiting", !(await text()).includes("slow"), await text());
await click("toggle");
check("regions: draws the new value when shown again", await until(async () => (await text()).includes("slow 3")), await text());
check("regions: the first reveal of a suspense shows its content", await until(async () => (await text()).includes("reveal 0")), await text());
await click("reveal");
await sleep(50);
check("regions: after the first reveal, waiting in the content shows this suspense's fallback (the content does not take over a memo of the fallback)",
  (await text()).includes("reveal loading") && !(await text()).includes("reveal outer loading"), await text());
check("regions: then the new content", await until(async () => (await text()).includes("reveal 1")), await text());
check("regions: on the first reveal, the fallback is removed and the content is new (it does not reuse the fallback's elements)",
  await evaluate("window.fallbackEl !== undefined && document.querySelector('#first') !== window.fallbackEl && !window.fallbackEl.isConnected"),
  await evaluate("String(window.fallbackEl && window.fallbackEl.id)"));
check("regions: a suspense in error shows its error", (await text()).includes("swap error"), await text());
await click("swap");
await sleep(50);
check("regions: a memo put where a suspense in error was is drawn (it does not keep the suspense's state)",
  (await text()).includes("swapped") && !(await text()).includes("swap error"), await text());

// dom: whether the DOM matches what the HTML syntax would give
await open("test/pages/dom");
const dom = (expression) => evaluate(`(() => { ${expression} })()`);
// A node added by a script outside uuu
await dom("const li = document.createElement('li'); li.id = 'foreign'; document.querySelector('#list').prepend(li)");
await dom(`window.moved = 0; window.firstText = document.querySelector('#splice').childNodes[1];
  new MutationObserver((records) => records.forEach((r) => (window.moved += r.addedNodes.length))).observe(document.querySelector('#list'), { childList: true })`);
check("dom: ref is called after insertion into the DOM and can touch the element (moves focus)",
  (await dom("return JSON.stringify(window.log) === '[\"attach connected\"]' && document.activeElement.id === 'ref'")), await dom("return JSON.stringify(window.log)"));
await dom("document.querySelector('#list li input').focus()");
await click("rotate");
await sleep(50);
check("dom: moving keyed children keeps the focus inside (moveBefore)", await dom("return document.activeElement === document.querySelector('#list li:last-child input')"));
check("dom: the same ref function is not called again on rerender", (await dom("return window.log.length")) === 1, await dom("return JSON.stringify(window.log)"));
await click("hide");
await sleep(50);
check("dom: removing the element calls the ref cleanup", (await dom("return window.log.at(-1)")) === "detach", await dom("return JSON.stringify(window.log)"));
await dom("window.log = []");
await click("inner");
await click("inner");
await sleep(50);
check("dom: At.on capture runs before children, preventDefault has no effect when passive, once runs only once",
  (await dom("return JSON.stringify(window.log)")) === JSON.stringify(["capture", "bubble false", "once", "capture", "bubble false"]),
  await dom("return JSON.stringify(window.log)"));
check("dom: does not remove nodes uuu did not insert", await dom("return document.querySelector('#foreign') !== null"));
check("dom: does not add uuu properties to elements", await dom("return [...document.querySelectorAll('*')].every((el) => !Object.keys(el).some((key) => key.startsWith('uuu')))"));
check("dom: moving the first to the end moves only one node", (await dom("return window.moved")) === 1, await dom("return window.moved"));
check("dom: keyed splices are paired too",
  await dom("const s = document.querySelector('#splice'); return s.textContent === 'b1b2c1c2d1d2e1e2a1a2' && [...s.childNodes].includes(window.firstText)"),
  await dom("return document.querySelector('#splice').textContent"));
check("dom: option selected selects it", (await dom("return document.querySelector('#select').value")) === "b");
await click("dup");
await click("target");
await sleep(50);
check("dom: calls every handler of the same event, and currentTarget is readable in the immediate part",
  (await dom("return document.querySelector('#state').textContent")) === "clicks 2 target target",
  await dom("return document.querySelector('#state').textContent"));
check("dom: unsafe_raw inside svg is parsed as svg", await dom("return document.querySelector('#c').namespaceURI === 'http://www.w3.org/2000/svg'"));
check("dom: xlink:href inside svg is in the xlink namespace", await dom("return document.querySelector('#svg use').getAttributeNS('http://www.w3.org/1999/xlink', 'href') === '#c'"));
check("dom: template children go into content", await dom("const t = document.querySelector('#template'); return t.childNodes.length === 0 && t.content.querySelector('span') !== null"));
check("dom: tr written directly in table is wrapped in tbody", await dom("return document.querySelector('#table > tbody > tr > td') !== null"));
check("dom: video muted also sets the property", await dom("return document.querySelector('#video').muted"));
check("dom: element names in HTML are lowercase", await dom("return document.querySelector('#upper').localName === 'div'"));
check("dom: img src is set last", await dom("const n = document.querySelector('#img').getAttributeNames(); return n.indexOf('src') > n.indexOf('loading')"));
await dom("document.querySelector('#details').open = false; document.querySelector('#typed').value = 'typed'; window.slotInputs = [document.querySelector('#after-void'), document.querySelector('#after-splice')]");
await click("tick");
await sleep(50);
check("dom: memo compares shallowly as React does, so a tuple built on each render with the same contents does not rerender", (await dom("return window.pairRenders")) === 1, await dom("return window.pairRenders"));
check(
  "dom: toggling earlier children or changing their count does not recreate later unkeyed children (as in React)",
  await dom("return document.querySelector('#slots span')?.textContent === 'odd' && document.querySelector('#after-void') === window.slotInputs[0] && document.querySelector('#after-splice') === window.slotInputs[1]"),
);
check("dom: a closed details stays closed on rerender (as in HTML)", await dom("return !document.querySelector('#details').open"));
check("dom: a typed input keeps its current value on rerender; only the value attribute changes",
  await dom("const el = document.querySelector('#typed'); return el.value === 'typed' && el.getAttribute('value') === 'tick 1'"));

// view_transition: per-case class and callback, transition types
await open("test/pages/view_transition");
await evaluate(`(() => {
  window.records = [];
  const start = document.startViewTransition.bind(document);
  document.startViewTransition = (update) => {
    const transition = start(update);
    const record = { types: [...(transition.types ?? [])] };
    window.records.push(record);
    transition.updateCallbackDone.then(() => (record.classes = [...document.querySelectorAll('*')].filter((el) => el.style.viewTransitionName).map((el) => el.style.viewTransitionName + ' ' + el.style.viewTransitionClass)));
    return transition;
  };
})()`);
await click("toggle");
await until(() => evaluate("(window.calls ?? []).filter((call) => call.startsWith('cleanup')).length === 4"));
const vtRecord = await evaluate("window.records[0]");
const vtCalls = await evaluate("window.calls ?? []");
check("view_transition: passes the add_transition_type types to startViewTransition", JSON.stringify(vtRecord?.types) === '["toggle"]', JSON.stringify(vtRecord));
check(
  "view_transition: after the update, changed elements are update, new ones enter, ones moved under the same name share, unchanged ones have no class",
  ["kept kept", "entered ", "shared morph", "still "].every((entry) => vtRecord?.classes?.includes(entry)),
  JSON.stringify(vtRecord),
);
check(
  "view_transition: when the animation starts, calls the per-case callback with the name and types (not for unchanged elements)",
  ["update kept toggle", "enter entered toggle", "exit exited toggle", "share shared toggle"].every((call) => vtCalls.includes(call)) && !vtCalls.some((call) => call.includes("still")),
  JSON.stringify(vtCalls),
);
check(
  "view_transition: when done, calls the callback cleanups and restores the style",
  ["cleanup update kept", "cleanup enter entered", "cleanup exit exited", "cleanup share shared"].every((call) => vtCalls.includes(call)) &&
    (await evaluate("[...document.querySelectorAll('*')].every((el) => !el.style.viewTransitionName)")),
  JSON.stringify(vtCalls),
);
await click("urgent");
await sleep(100);
check("view_transition: not used for updates outside a transition", (await evaluate("window.records.length")) === 1, await evaluate("window.records.length"));

check("no exceptions or errors", errors.length === 0, errors.join(" / "));

ws.close();
await stop();
if (failures > 0) {
  console.log(`${failures} failed`);
  process.exit(1);
}
