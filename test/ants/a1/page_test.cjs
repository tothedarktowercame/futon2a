const {test} = require("node:test");
const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const {chromium} = require("playwright");

const project = path.resolve(__dirname, "../../..");
const read = file => fs.readFileSync(path.join(project, file), "utf8");
const rows = [1, 2].map(n => JSON.parse(read(`test/resources/ants/a1/row-seed24-round${n}.json`)));
const css = read("resources/ants/a1/a1.css");
const script = read("target/worker/a1.js");
const html = read("resources/ants/a1/a1.html");
const stopped = {seed: 24, "started-at": "2027-01-01T00:00:00Z", state: "stopped",
  reason: "independent-check-failed", limit: 6, rounds: [{round: 1, status: "invalid",
    reason: "independent-check-failed", steps: [], events: [],
    check: {parts: {chains: {status: "failed", reason: "outgoing-counts"}}}}]};

async function open(browser, width, failed = false, host = null) {
  const page = await browser.newPage({viewport: {width, height: 1100}});
  const errors = [];
  page.on("pageerror", e => errors.push(e.message));
  await page.addInitScript(({rows, failed, stopped}) => {
    window.requests = [];
    window.turns = [];
    window.links = [];
    document.addEventListener("ants:turn", e => window.turns.push(e.detail));
    document.addEventListener("ants:variable", e => {
      window.links.push({key: e.detail.key, cancelable: e.cancelable});
      e.preventDefault();
    });
    window.fetch = async url => {
      window.requests.push(url);
      const n = window.requests.length;
      const data = failed || n > 2 ? {...stopped, seed: n > 2 ? 7 : 24} : {seed: 24, "started-at": "2027-01-01T00:00:00Z",
        limit: 2, state: n === 1 ? "running" : "complete", rounds: [rows[n - 1]]};
      return new Response(JSON.stringify(data), {status: 200});
    };
  }, {rows, failed, stopped});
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
  assert.deepEqual(await page.evaluate(() => window.requests), ["a1/rounds", "a1/rounds?from=1"]);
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
  assert.equal(await page.locator(".timeline button").first().getAttribute("aria-current"), "step");
  assert.equal(await page.evaluate(() => window.requests.length), 2);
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

test("a stopped run exposes the reason without inventing steps", () => browserTest(async browser => {
  const page = await open(browser, 900, true);
  assert.match(await page.locator(".failure").innerText(), /independent check failed/);
  assert.match(await page.locator(".failure").innerText(), /outgoing counts/);
  assert.equal(await page.locator(".timeline").isVisible(), false);
  assert.equal(await page.locator(".timeline button").count(), 0);
  assert.deepEqual(await page.evaluate(() => window.turns), []);
  assert.deepEqual(await page.evaluate(() => window.requests), ["a1/rounds"]);
}));

test("supplement layout and standalone screenshots", {skip: !process.env.A1_SUPPLEMENT},
  () => browserTest(async browser => {
    const styles = fs.readFileSync(process.env.A1_SUPPLEMENT, "utf8").match(/<style\b[^>]*>[\s\S]*?<\/style>/gi);
    assert.ok(styles.length);
    for (const width of [1440, 900]) {
      const page = await open(browser, width, false, styles.join("\n"));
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
    }
    if (process.env.A1_SCREENSHOTS) {
      for (const width of [390, 900, 1440]) {
        const page = await open(browser, width);
        await page.locator(".next-round").waitFor({state: "attached"});
        await page.waitForFunction(() => window.requests.length === 2);
        await page.screenshot({path: path.join(process.env.A1_SCREENSHOTS, `alice-${width}.png`), fullPage: true});
      }
    }
  }));
