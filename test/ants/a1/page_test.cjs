const {test} = require("node:test");
const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const {chromium} = require("playwright");

const project = path.resolve(__dirname, "../../..");
const read = file => fs.readFileSync(path.join(project, file), "utf8");
const rows = [1, 2].map(n => JSON.parse(read(`test/resources/ants/a1/row-seed24-round${n}.json`)));
const changedRows = Object.fromEntries([["0/1", "0"], ["1/4", "1-4"]].map(([value, name]) =>
  [value, [1, 2].map(n => JSON.parse(read(`test/resources/ants/a1/row-seed24-stop-${name}-round${n}.json`)))]));
const settings = JSON.parse(read("test/resources/ants/a1/settings.json"));
const defaults = Object.fromEntries(settings.map(entry => [entry.key, entry.default]));
const baseline = {seed: 24, run: "initial", "started-at": "2027-01-01T00:00:00Z",
  engine: rows[0].engine, settings: defaults, changed: [], limit: 2};
const css = read("resources/ants/a1/a1.css");
const script = read("target/worker/a1.js");
const html = read("resources/ants/a1/a1.html");
const stopped = {...baseline, run: "stopped", state: "stopped",
  reason: "independent-check-failed", limit: 6, rounds: [{round: 1, status: "invalid",
    reason: "independent-check-failed", steps: [], events: [],
    check: {parts: {chains: {status: "failed", reason: "outgoing-counts"}}}}]};

async function open(browser, width, failed = false, host = null, initialRows = rows) {
  const page = await browser.newPage({viewport: {width, height: 1100}});
  const errors = [];
  page.on("pageerror", e => errors.push(e.message));
  await page.addInitScript(({rows, failed, stopped, settings, baseline}) => {
    window.requests = [];
    window.turns = [];
    window.links = [];
    window.queue = [];
    document.addEventListener("ants:turn", e => window.turns.push(e.detail));
    document.addEventListener("ants:variable", e => {
      window.links.push({key: e.detail.key, cancelable: e.cancelable});
      e.preventDefault();
    });
    window.fetch = async url => {
      window.requests.push(url);
      if (url.endsWith("a1/settings")) return Response.json(settings);
      const next = window.queue.shift();
      if (next) {
        if (next.hold) await new Promise(resolve => { window.release = resolve; });
        return Response.json(next.body, {status: next.status || 200});
      }
      const params = new URL(url, location.href).searchParams;
      if (failed || params.get("seed") === "7") return Response.json({...stopped, seed: failed ? 24 : 7});
      if (params.has("seed")) return Response.json({...baseline, state: "complete", rounds: rows});
      const first = !params.has("run");
      return Response.json({...baseline, state: first ? "running" : "complete", rounds: [rows[first ? 0 : 1]]});
    };
  }, {rows: initialRows, failed, stopped, settings, baseline: {...baseline, engine: initialRows[0].engine}});
  const assets = {"/a1": ["text/html", html], "/a1.css": ["text/css", css],
    "/a1.js": ["text/javascript", script]};
  await page.route("**/*", route => {
    const file = assets[new URL(route.request().url()).pathname];
    return file ? route.fulfill({contentType: file[0], body: file[1]}) : route.abort();
  });
  if (host) {
    assets["/a1"] = ["text/html", `<!doctype html><meta charset="utf-8">${host}
      <link rel="stylesheet" href="a1.css"><section id="wm-variables">
      <div class="ants-mount"></div></section><script src="a1.js"></script>`];
  }
  await page.goto("http://localhost/a1");
  if (host) {
    assert.equal(await page.evaluate(() => window.requests.length), 0);
    await page.evaluate(() => ants.a1.page.mount(document.querySelector(".ants-mount"), "/wip/"));
  }
  await page.locator(failed ? ".failure" : ".timeline [aria-current]").waitFor({timeout: 5000});
  assert.deepEqual(errors, []);
  page.on("pageerror", e => { throw e; });
  return page;
}

async function browserTest(fn) {
  const browser = await chromium.launch({executablePath: process.env.CHROMIUM || undefined});
  try { await fn(browser); } finally { await browser.close(); }
}

test("the mounted timeline preserves every observation and event detail", () => browserTest(async browser => {
  const page = await open(browser, 1440);
  assert.equal(await page.locator("[id]").count(), 0);
  assert.equal(await page.locator(".ants-a1").count(), 1);
  assert.equal(await page.locator(".timeline button").count(), 8);
  const a = page.locator(".observation a").first();
  assert.equal(await a.getAttribute("href"), "/wip/wm-lean-supplement.html#o");
  await a.click();
  assert.deepEqual(await page.evaluate(() => window.links), [{key: "o", cancelable: true}]);
  assert.equal(page.url(), "http://localhost/a1");
  const expected = [];
  for (const row of rows) {
    if (row.round === 2) await page.locator(".next-round").click();
    assert.equal(await page.locator(".timeline button").count(), row.steps.length);
    for (const [i, step] of row.steps.entries()) {
      if (i) await page.locator(".next-step").click();
      assert.equal(await page.locator(".timeline button[aria-current]").count(), 1);
      assert.equal(await page.locator(".timeline button").nth(i).getAttribute("aria-current"), "step");
      expected.push({seed: 24, round: row.round, name: "Alice", ...step});
      const actual = await page.evaluate(() => window.turns.at(-1));
      assert.deepEqual(actual, expected.at(-1));
      assert.equal(await page.locator(".learning").isVisible(), Boolean(step.variables.a));
    }
  }
  assert.deepEqual(await page.evaluate(() => window.turns), expected);
  assert.deepEqual(await page.evaluate(() => window.requests),
    ["a1/settings", "a1/rounds", "a1/rounds?run=initial&from=1"]);
  assert.match(await page.locator(".where").innerText(), /Below ground, empty-jawed/);
  assert.match(await page.locator(".nursery").innerText(), /2 stored/);
  assert.equal(await page.locator(".checks li").count(), 6);
  assert.equal(await page.locator(".events li").count(), rows[1].events.length);
  assert.equal(await page.locator(".policies .chosen").count(), 0);
  assert.equal(await page.locator(".previous-round").isEnabled(), true);
  await page.locator(".previous-round").click();
  assert.equal(await page.locator(".policies .chosen").count(), 2);
  assert.equal(await page.locator(".scores .number").first().getAttribute("title"),
    rows[0].steps[0].variables.policies[0].F.lo + " to " + rows[0].steps[0].variables.policies[0].F.hi);
  await page.locator(".next-step").click();
  await page.locator(".new-run").click();
  await page.waitForFunction(() => window.turns.at(-1)?.t === 0);
  assert.equal(await page.locator(".timeline button").first().getAttribute("aria-current"), "step");
  assert.equal(await page.evaluate(() => window.requests.at(-1)), "a1/rounds?seed=24");
  await page.locator(".seed").fill("7");
  await page.locator(".new-run").click();
  await page.locator(".failure").waitFor();
  assert.equal(await page.evaluate(() => window.requests.at(-1)), "a1/rounds?seed=7");
  assert.equal(await page.locator(".timeline button").count(), 0);
  const selectors = await page.evaluate(() => {
    const walk = rules => [...rules].flatMap(rule => rule.selectorText
      ? rule.selectorText.split(",").map(s => s.trim()) : walk(rule.cssRules));
    return walk(document.styleSheets[0].cssRules);
  });
  assert.ok(selectors.length > 0 && selectors.every(s => s.startsWith(".ants-a1")));
}));

test("plots have the same observation axis and point values as the held rows", () => browserTest(async browser => {
  const page = await open(browser, 1440);
  const axis = page.locator(".plot-axis .axis-point");
  await axis.nth(19).waitFor();
  assert.equal(await axis.count(), 20);
  const steps = rows.flatMap(row => row.steps);
  const lower = page.locator('.plot[data-key="Q(s)"][data-level="lower"]');
  const upper = page.locator('.plot[data-key="Q(s)"][data-level="upper"]');
  for (const index of [0, 5, 17]) {
    const chart = steps[index].level === "lower" ? lower : upper;
    const values = await chart.locator(`.plot-point[data-index="${index}"]`)
      .evaluateAll(points => points.map(p => +p.dataset.value));
    assert.deepEqual(values, steps[index].variables["Q(s)"].map(v => v.value));
  }
  assert.equal(await lower.locator('.plot-point[data-index="2"]').count(), 0);
  assert.equal(await upper.locator('.plot-point[data-index="0"]').count(), 0);
  const value = async (key, index, series = 0) => +(await page.locator(
    `.plot[data-key="${key}"] .plot-point[data-index="${index}"][data-series="${series}"]`
  ).getAttribute("data-value"));
  const first = steps[0].variables;
  const supporting = first.policies.filter(p => p.action.startsWith(first.u + " → "));
  assert.equal(await value("Q(π)", 0), supporting.reduce((sum, p) => sum + p["Q(π)"].value, 0));
  assert.equal(await value("G", 0), supporting.sort((a, b) => b["Q(π)"].value - a["Q(π)"].value)[0].G.value);
  assert.equal(await value("a", 1), steps[1].variables.a.changed.reduce((sum, cell) => sum + (cell.after - cell.before), 0));
  assert.equal(await value("world", 19, 1), rows[1].after.store);
  assert.equal(await page.locator('.plot[data-key="G"] .plot-point[data-index="7"]').count(), 0);
  const stops = await page.locator('.plot[data-key="stop"] .stop-point')
    .evaluateAll(points => points.map(p => +p.dataset.index));
  assert.deepEqual(stops, [1, 4, 6, 10, 14, 18]);
  const point = lower.locator('.plot-point[data-index="17"][data-series="2"]');
  await point.click();
  const turn = await page.evaluate(() => window.turns.at(-1));
  assert.deepEqual(turn, {seed: 24, round: 2, name: "Alice", ...steps[17]});
  assert.equal(await axis.nth(17).getAttribute("aria-current"), "step");
  const cursors = await page.locator(".plot-cursor").evaluateAll(lines => lines.map(e => e.getAttribute("x1")));
  assert.equal(new Set(cursors).size, 1);
  assert.equal(cursors.length, await page.locator(".plot").count());
  assert.equal(await page.locator(".plot svg[aria-label] > title").count(), cursors.length);
  await page.locator('.plot[data-key="G.information"] a').click();
  assert.deepEqual(await page.evaluate(() => window.links.at(-1)), {key: "G.information", cancelable: true});
  assert.equal(await page.locator("[id]").count(), 0);
  await page.locator(".over-time summary").click();
  assert.equal(await axis.first().isVisible(), false);
  assert.equal(await page.locator(".reading").isVisible(), true);
}));

test("a stopped run exposes the reason without inventing steps", () => browserTest(async browser => {
  const page = await open(browser, 900, true);
  assert.match(await page.locator(".failure").innerText(), /independent check failed/);
  assert.match(await page.locator(".failure").innerText(), /outgoing counts/);
  assert.equal(await page.locator(".timeline").isVisible(), false);
  assert.equal(await page.locator(".timeline button").count(), 0);
  assert.deepEqual(await page.evaluate(() => window.turns), []);
  assert.deepEqual(await page.evaluate(() => window.requests), ["a1/settings", "a1/rounds"]);
}));

async function openSettings(page) {
  await page.locator(".plot-axis .axis-point").nth(19).waitFor();
  await page.locator(".settings-toggle").click();
  await page.locator(".setting").last().waitFor();
}

test("the ordered settings are keyboard drafts until New run", () => browserTest(async browser => {
  const page = await open(browser, 900);
  await openSettings(page);
  const cards = page.locator(".setting");
  assert.deepEqual(await cards.evaluateAll(els => els.map(el => el.dataset.key)), settings.map(e => e.key));
  const before = await page.evaluate(() => window.requests.length);
  for (const [i, entry] of settings.entries()) {
    const card = cards.nth(i);
    const input = card.locator("input");
    assert.equal(await input.getAttribute("aria-valuetext"), entry.default);
    assert.equal(await card.locator("output").innerText(), entry.default);
    assert.equal(await card.locator(".setting-default").innerText(), "Default " + entry.default);
    assert.equal(await card.locator(".setting-explanation").innerText(), entry.sentence);
    assert.equal(await card.locator("a").getAttribute("href"), "/wip/wm-lean-supplement.html#" + entry.id);
    await input.press("Home");
    await input.press("ArrowLeft");
    for (const value of entry.positions) {
      assert.equal(await input.getAttribute("aria-valuetext"), value);
      assert.equal(await card.locator("output").innerText(), value);
      await input.press("ArrowRight");
    }
    assert.equal(await input.getAttribute("aria-valuetext"), entry.positions.at(-1));
    await page.locator(".defaults").click();
  }
  await cards.nth(1).locator("a").click();
  assert.deepEqual(await page.evaluate(() => window.links.at(-1)), {key: "β0", cancelable: true});
  await cards.nth(0).locator("input").press("End");
  assert.match(await page.locator(".active-model").innerText(), /^Default model · Seed 24 · Engine/);
  assert.equal(await page.locator(".draft-status").innerText(), "Draft not yet run");
  await cards.nth(1).locator("input").press("ArrowLeft");
  assert.equal(await cards.nth(0).locator("output").innerText(), "1/8");
  assert.match(await page.locator(".setting-note").innerText(), /one setting at a time for now/i);
  await page.locator(".defaults").click();
  assert.equal(await page.locator(".draft-status").innerText(), "");
  assert.equal(await page.evaluate(() => window.requests.length), before);
  assert.equal(await page.locator("[id]").count(), 0);
}));

test("each control submits its exact fraction with only the seed", () => browserTest(async browser => {
  const page = await open(browser, 1440);
  await openSettings(page);
  const options = ["1/4", "1/2", "4/1", "4/1", "3/1", "8/1", "1/1", "0/1"];
  const before = await page.evaluate(() => window.requests.length);
  for (const [i, entry] of settings.entries()) {
    const actual = options[i];
    const input = page.locator(".setting-range").nth(i);
    await input.press(actual === entry.positions[0] ? "Home" : "End");
    const changed = [{key: entry.key, default: entry.default, actual}];
    await page.evaluate(body => window.queue.push({body}), {...baseline,
      run: "model-" + i, settings: {...defaults, [entry.key]: actual}, changed,
      rounds: [], state: "complete"});
    await page.locator(".new-run").click();
    await page.waitForFunction(label => document.querySelector(".active-model").textContent.includes(label),
      entry.label);
    assert.equal(await page.locator(".draft-status").innerText(), "");
  }
  const requests = await page.evaluate(n => window.requests.slice(n), before);
  assert.deepEqual(requests, settings.map((entry, i) =>
    "a1/rounds?seed=24&" + encodeURIComponent(entry.key) + "=" + encodeURIComponent(options[i])));
  console.log("settings requests", requests);
  assert.equal(await page.evaluate(() => window.requests.filter(url => url.endsWith("a1/settings")).length), 1);
}));

test("a replacement clears the old timeline before the first new row", () => browserTest(async browser => {
  const page = await open(browser, 1440);
  await openSettings(page);
  const changed = {...baseline, run: "new", settings: {...defaults, stop: "1/4"},
    changed: [{key: "stop", default: "1/8", actual: "1/4"}]};
  await page.evaluate(({changed, stopped, row}) => {
    window.queue.push({hold: true, body: {...changed, state: "running", rounds: []}},
      {hold: true, body: {...changed, run: "newer", state: "stopped", reason: stopped.reason,
        rounds: [row, {...stopped.rounds[0], round: 2}]}});
  }, {changed, stopped, row: rows[0]});
  const before = await page.evaluate(() => window.requests.length);
  await page.locator(".setting-range").first().press("End");
  await page.locator(".new-run").press("Enter");
  await page.waitForFunction(() => window.release);
  assert.deepEqual(await page.evaluate(n => window.requests.slice(n), before), ["a1/rounds?seed=24&stop=1%2F4"]);
  assert.match(await page.locator(".active-model").innerText(), /Replaced · Default model/);
  assert.match(await page.locator(".progress").innerText(), /Waiting for the server to finish the round in progress/);
  await page.evaluate(() => {window.release(); window.release = null;});
  await page.waitForFunction(() => document.querySelector(".active-model").textContent.startsWith("Changed model"));
  assert.match(await page.locator(".active-model").innerText(), /When to stop local work 1\/8 → 1\/4/);
  assert.equal(await page.locator(".timeline button").count(), 0);
  assert.equal(await page.locator(".plot-axis .axis-point").count(), 0);
  assert.equal(await page.locator(".reading").isVisible(), false);
  await page.waitForFunction(() => window.release);
  assert.equal(await page.evaluate(() => window.requests.at(-1)), "a1/rounds?run=new&from=0");
  await page.evaluate(() => window.release());
  await page.locator(".failure").waitFor();
  assert.match(await page.locator(".failure").innerText(), /independent check failed/);
  assert.equal(await page.locator(".timeline button").count(), 8);
  assert.equal(await page.locator(".timeline [aria-current]").innerText(), "Upper · 2");
  assert.equal(await page.locator(".plot-axis .axis-point").count(), 8);
}));

test("a refused setting leaves the current model and observations in place", () => browserTest(async browser => {
  const page = await open(browser, 900);
  await openSettings(page);
  await page.locator(".setting-range").first().press("End");
  await page.locator(".next-step").click();
  const before = await page.locator(".active-model, .timeline, .progress").allTextContents();
  await page.evaluate(() => window.queue.push({status: 400,
    body: {error: "invalid-setting", key: "stop", reason: "value is outside the allowed positions"}}));
  await page.locator(".new-run").click();
  await page.waitForFunction(() => document.querySelector(".setting-error").textContent.length > 0);
  assert.equal(await page.locator(".setting-error").first().innerText(), "value is outside the allowed positions");
  assert.deepEqual(await page.locator(".active-model, .timeline, .progress").allTextContents(), before);
  assert.equal(await page.locator(".timeline [aria-current]").innerText(), "Lower 0 · 1");
  assert.equal(await page.locator(".plot-axis .axis-point").count(), 20);
  assert.equal(await page.locator(".draft-status").innerText(), "Draft not yet run");
}));

function changedPage(value, extras = {}) {
  return {...baseline, run: "changed-" + value, state: "complete", rounds: changedRows[value],
    changed: [{key: "stop", default: "1/8", actual: value}], settings: {...defaults, stop: value}, ...extras};
}

async function submitChanged(page, value, extras) {
  await page.evaluate(body => window.queue.push({body}), changedPage(value, extras));
  await page.locator(".setting-range").first().press(value === "0/1" ? "Home" : "End");
  await page.locator(".new-run").click();
  await page.waitForFunction(() => document.querySelector(".active-model").textContent.startsWith("Changed model"));
}

function firstDifference(base, changed) {
  const sameReading = (a, b) => a.level === b.level && a.run === b.run && a.t === b.t;
  for (const [i, row] of base.entries()) {
    for (const a of row.steps) {
      const b = changed[i].steps.find(step => sameReading(a, step));
      if (!b || a.variables.u !== b.variables.u ||
          a.variables.stop?.stopped !== b.variables.stop?.stopped ||
          a.variables.o?.name !== b.variables.o?.name) {
        return {round: row.round, level: a.level, run: a.run, t: a.t};
      }
    }
  }
}

test("the first divergence and the gaps come from the aligned readings", () => browserTest(async browser => {
  for (const [value, reading] of [["0/1", 1], ["1/4", 0]]) {
    const page = await open(browser, 1440);
    await openSettings(page);
    await submitChanged(page, value);
    const expected = firstDifference(rows, changedRows[value]);
    assert.deepEqual(expected, {round: 1, level: "lower", run: 0, t: reading});
    const comparison = page.locator(".comparison");
    const divergence = comparison.locator(".divergence-text");
    assert.match(await divergence.innerText(), new RegExp(`Round 1, lower run 0, reading ${reading}\\.`));
    console.log("divergence", value, await divergence.innerText());
    await comparison.locator(".show-divergence").click();
    const {round, level, run, t} = await page.evaluate(() => window.turns.at(-1));
    assert.deepEqual({round, level, run, t}, expected);
    const sides = side => comparison.locator(`[data-side="${side}"] .plot[data-key="Q(s)"]`);
    const present = value === "0/1" ? "changed" : "default";
    const missing = present === "changed" ? "default" : "changed";
    const slot = value === "0/1" ? 2 : 1;
    assert.equal(await sides(present).locator(`circle[data-index="${slot}"]`).count(), 4);
    assert.equal(await sides(missing).locator(`circle[data-index="${slot}"]`).count(), 0);
    const nextUpper = value === "0/1" ? 3 : 2;
    const afterGap = side => sides(side).locator(`circle[data-index="${nextUpper}"]`).first();
    assert.equal(await afterGap("default").getAttribute("cx"), await afterGap("changed").getAttribute("cx"));
    assert.equal(await comparison.locator("svg[aria-label] > title").count(), 8);
    assert.equal(await comparison.locator(".comparison-summary tbody tr").count(), 2);
    const [left, right] = await comparison.locator(".comparison-summary tbody tr").first().locator("td")
      .evaluateAll(cells => cells.map(cell => [...cell.children].map(line => line.textContent)));
    assert.deepEqual(left, ["0 stored · 0 deliveries", "4 actions", "Lower stops 1, 1, 0"]);
    assert.deepEqual(right, value === "0/1" ? ["1 stored · 1 delivery", "8 actions", "Lower stops 2, 2, 2"]
                                           : ["0 stored · 0 deliveries", "4 actions", "Lower stops 0, 2, 0"]);
    assert.deepEqual(await page.evaluate(() => window.requests),
      ["a1/settings", "a1/rounds", "a1/rounds?run=initial&from=1",
        "a1/rounds?seed=24&stop=" + encodeURIComponent(value)]);
    assert.equal(await page.locator("[id]").count(), 0);
    await page.close();
  }
}));

test("a new seed or engine drops the saved default until the visitor runs one", () => browserTest(async browser => {
  for (const change of [{seed: 25}, {engine: "new-engine"}]) {
    const page = await open(browser, 900);
    await openSettings(page);
    if (change.seed) await page.locator(".seed").fill(String(change.seed));
    await submitChanged(page, "0/1", change);
    const offer = page.locator(".run-default");
    await offer.waitFor();
    assert.equal(await page.locator(".comparison-pair").count(), 0);
    assert.equal(await page.evaluate(() => window.requests.length), 4);
    const seed = change.seed || baseline.seed;
    await page.evaluate(body => window.queue.push({body}),
      {...baseline, ...change, run: "fresh-default", state: "complete", rounds: rows});
    await offer.click();
    await page.waitForFunction(() => document.querySelector(".active-model").textContent.startsWith("Default model"));
    assert.deepEqual(await page.evaluate(() => window.requests.slice(3)),
      [`a1/rounds?seed=${seed}&stop=0%2F1`, `a1/rounds?seed=${seed}`]);
    assert.equal(await page.locator(".comparison").isVisible(), false);
    assert.equal(await page.locator(".draft-status").innerText(), "Draft not yet run");
    await page.close();
  }
}));

test("supplement layout and standalone screenshots", {skip: !process.env.A1_SUPPLEMENT},
  () => browserTest(async browser => {
    const styles = fs.readFileSync(process.env.A1_SUPPLEMENT, "utf8").match(/<style\b[^>]*>[\s\S]*?<\/style>/gi);
    assert.ok(styles.length);
    for (const width of [1440, 900]) {
      const page = await open(browser, width, false, styles.join("\n"));
      await openSettings(page);
      const ranges = await page.locator(".setting-range").evaluateAll(inputs => inputs.map(input =>
        [input.getBoundingClientRect().width, input.closest(".setting").getBoundingClientRect().width]));
      assert.equal(ranges.length, 8);
      assert.ok(ranges.every(([w, parent]) => w > 150 && w > parent * 0.6));
      console.log(width, "slider widths", ranges);
      assert.equal(await page.evaluate(() => window.requests[0]), "/wip/a1/settings");
      await page.locator(".next-step").click();
      await page.locator(".model summary").click();
      const cells = await page.locator(".ants-a1 table").evaluateAll(tables => tables.map(table => {
        const cell = table.querySelector(".cue-name, tbody th");
        const {width, height} = cell.getBoundingClientRect();
        return [table.className, Math.round(width), Math.round(height)];
      }));
      console.log(width, cells);
      assert.ok(cells.length > 10 && cells.every(([, w, h]) => w > h && h > 0));
      assert.equal(await page.locator(".ants-a1 [id]").count(), 0);
      await page.locator(".plot-axis .axis-point").nth(19).waitFor();
      const plots = await page.locator(".plot svg").evaluateAll(svgs => svgs.map(svg => ({
        width: svg.getBoundingClientRect().width, parent: svg.parentElement.getBoundingClientRect().width
      })));
      assert.ok(plots.every(({width, parent}) => width > 260 && width > parent * 0.9));
      console.log(width, "plot widths", [...new Set(plots.map(p => Math.round(p.width)))]);
      await page.close();
    }
    if (process.env.A1_SCREENSHOTS) {
      for (const width of [390, 900, 1440]) {
        const screenshotRows = process.env.A1_DEFAULT_ROWS
          ? [1, 2].map(n => JSON.parse(fs.readFileSync(path.join(process.env.A1_DEFAULT_ROWS, `default-${n}.json`)))) : rows;
        const page = await open(browser, width, false, null, screenshotRows);
        await openSettings(page);
        await submitChanged(page, "0/1", {engine: screenshotRows[0].engine});
        await page.locator(".comparison-pair").first().waitFor();
        const columns = await page.locator(".plot-grid").evaluate(el => getComputedStyle(el).gridTemplateColumns.split(" ").length);
        if (width === 390) assert.equal(columns, 1);
        if (width === 1440) assert.ok(columns === 2 || columns === 3);
        const pairColumns = await page.locator(".comparison-pair").first()
          .evaluate(el => getComputedStyle(el).gridTemplateColumns.split(" ").length);
        assert.equal(pairColumns, width === 390 ? 1 : 2);
        await page.screenshot({path: path.join(process.env.A1_SCREENSHOTS, `alice-${width}.png`),
          fullPage: true, timeout: 15000});
        await page.close();
      }
    }
  }));
