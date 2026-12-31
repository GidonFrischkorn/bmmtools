// The page part of the card's script, run by `node --test` against the few parts of a browser it
// uses. A node here keeps what it is given and lays nothing out.
import { test } from "node:test";
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";

const read = (name) => readFileSync(new URL(`../${name}`, import.meta.url), "utf8");
const script = read("card-core.mjs") + read("card-page.js");

class FakeNode {
  constructor(name, more = {}) {
    Object.assign(this, { name, children: [], attributes: {}, dataset: {}, style: {}, on: {}, found: {} });
    Object.assign(this, { hidden: false, clientWidth: 0 }, more);
    this.classList = { add: (c) => { this[`.${c}`] = true; }, remove: (c) => { this[`.${c}`] = false; } };
  }
  setAttribute(key, value) { this.attributes[key] = value; }
  addEventListener(type, run) { this.on[type] = run; }
  append(...nodes) { this.children.push(...nodes); }
  after() {}
  remove() {}
  replaceChildren(...nodes) { this.children = nodes; }
  replaceWith(node) { this.replacedBy = node; }
  cloneNode() { return new FakeNode("the page as written"); }
  querySelector(what) { return this.found[what] || null; }
  querySelectorAll(what) { return this.found[what] || []; }
  closest(what) { return this.found[what] || null; }
  getBoundingClientRect() { return { width: 0, height: 0 }; }
  getContext() { return { measureText: (text) => ({ width: 6 * text.length }) }; }
  // every node below this one
  get all() { return this.children.flatMap((c) => (c instanceof FakeNode ? [c, ...c.all] : [])); }
  get words() { return this.children.map((c) => c.words ?? c).join("") || this.textContent || ""; }
}

let pages = 0;
// One parameter at two numbers of subjects by one of trials, a data set each; a page with the
// filter, the chart of its estimates, the design chart, and the two tables of one fold
function cardPage(change = {}) {
  const data = {
    designs: ["20", "50"].map((n) => (
      { key: `${n} x 30`, short: `${n}×30`, long: `${n} subjects, 30 trials`, subjects: n, trials: "30" }
    )),
    subjects: ["20", "50"], trials: ["30"], terms: ["kappa"], levels: { population: "Population means" },
    metrics: { bias: { name: "Bias", note: "mean difference", ideal: 0, ideal_text: "0" } }, curves: null,
    change: {
      level: ["population", "population"], term: ["kappa", "kappa"], design: ["20 x 30", "50 x 30"],
      metric: ["bias", "bias"], value: [-1, 0.5], error: [0, 0], text: ["-1", "0.5"]
    },
    fits: [{
      level: "population", term: "kappa", truth: [8, 8], truth_text: ["8", "8"],
      sets: {
        design: [0, 1], set: ["1", "1"], estimate: [7, 8], low: [6, 7], high: [7.5, 9], covered: [0, 1],
        text: ["7 (6 to 7.5)", "8 (7 to 9)"]
      }
    }],
    ...change
  };
  const plot = new FakeNode("plot", { dataset: { alt: "kappa: true value 8" } });
  const overAll = new FakeNode("over-all", { textContent: " (all designs)" });
  const box = new FakeNode("returned", {
    dataset: { level: "population", term: "kappa" }, found: { ".plot": plot, ".over-all": overAll }
  });
  const title = new FakeNode("title", { textContent: "Table (4 rows)" });
  const fold = new FakeNode("fold", { found: { "summary span:last-child": title, "tbody tr": [] } });
  const tables = [0, 1].map(() => {
    const cells = [new FakeNode("th", { textContent: "Design" })];
    const rows = data.designs.map((d) => new FakeNode("tr", { dataset: { design: d.key }, cells }));
    fold.found["tbody tr"].push(...rows);
    return new FakeNode("table", {
      tHead: { rows: [{ cells }] }, tBodies: [{ rows }],
      found: { "details.plain": fold, ".scroll": new FakeNode("area") }
    });
  });
  const ids = {
    "card-data": new FakeNode("data", { textContent: JSON.stringify(data) }),
    filter: new FakeNode("filter"), "returned-controls": new FakeNode("controls"),
    "change-plots": new FakeNode("plots"), "change-controls": new FakeNode("controls"),
    "change-legend": new FakeNode("legend"), "change-note": new FakeNode("note")
  };
  const root = new FakeNode("html");
  const main = new FakeNode("main");
  const body = new FakeNode("body");
  const watched = [];
  Object.assign(globalThis, {
    document: {
      documentElement: root, body,
      createElement: (name) => new FakeNode(name), createElementNS: (_, name) => new FakeNode(name),
      getElementById: (id) => ids[id] || null, querySelector: () => main,
      querySelectorAll: (what) => ({ ".returned": [box], "table[data-filter]": tables }[what] || [])
    },
    getComputedStyle: () => ({ fontFamily: "sans-serif" }),
    ResizeObserver: class {
      constructor(run) { this.run = run; }
      observe(target) {
        watched.push(() => {
          target.clientWidth = 600;
          this.run([{ target }]);
        });
      }
    },
    addEventListener: () => {}, location: { hash: "" }, innerWidth: 1280
  });
  return {
    root, main, body, ids, plot, title,
    // node runs a module once, so each page's script is one of its own
    run: () => import(`data:text/javascript;base64,${
      Buffer.from(`${script}\n// page ${++pages}`).toString("base64")}`),
    // the browser gives the boxes their width once the script's view shows
    layOut: () => watched.forEach((show) => show())
  };
}
const written = (page) => [page.root[".js"], page.main.replacedBy?.name];

test("a page that is built shows the script's view and draws its charts", async () => {
  const page = cardPage();
  await page.run();
  assert.deepEqual(written(page), [true, undefined]);
  page.layOut();
  const drawn = (name) => page.plot.all.filter((n) => n.name === name);
  // the first interval misses the true value and has the cross, the second contains it
  assert.deepEqual(drawn("circle").map((n) => n.attributes.fill), ["var(--bad)", "var(--accent)"]);
  assert.equal(drawn("path").length, 1);
  const said = drawn("rect").map((area) => {
    area.on.pointermove({ clientX: 0, clientY: 0 });
    return page.body.children[0].children.map((n) => n.words);
  });
  assert.deepEqual(said, [
    ["kappa, 20 subjects, 30 trials, data set 1", "7 (6 to 7.5)", "misses the true value 8"],
    ["kappa, 50 subjects, 30 trials, data set 1", "8 (7 to 9)", "contains the true value 8"]
  ]);
});

test("after an error the page stands as the template wrote it", async () => {
  // the filter cannot be built
  let page = cardPage({ terms: null });
  await assert.rejects(page.run(), TypeError);
  assert.notEqual(page.root[".js"], true);
  assert.equal(page.main.replacedBy?.name, "the page as written");
  // a chart cannot be drawn, which shows only once its box has a width
  page = cardPage();
  await page.run();
  page.plot.dataset = null;
  assert.throws(page.layOut, TypeError);
  assert.deepEqual(written(page), [false, "the page as written"]);
});

test("a press in the filter reaches the charts and the tables", async () => {
  const page = cardPage();
  await page.run();
  page.layOut();
  const chart = () => page.plot.children[0];
  const before = page.ids["change-plots"].all.find((n) => n.name === "svg");
  assert.match(before.attributes["aria-label"], /-1 at 20, 0[.]5 at 50$/);
  assert.equal(chart().attributes["aria-label"], "kappa: true value 8");
  assert.equal(page.title.textContent, "Table (4 rows)");
  page.ids.filter.all.find((n) => n.name === "button" && n.words === "50").on.click();
  assert.equal(page.plot.all.filter((n) => n.name === "circle").length, 1);
  assert.match(chart().words, /50 subjects, 30 trials/);
  assert.doesNotMatch(chart().words, /20 subjects/);
  const change = page.ids["change-plots"].all.find((n) => n.name === "svg");
  assert.match(change.attributes["aria-label"], /^Bias of kappa by subjects.*: 0[.]5 at 50$/);
  // the counts in the chart's name are over every design, as in the caption
  assert.equal(chart().attributes["aria-label"], "kappa: true value 8 (all designs)");
  // the title counts the rows of both tables of the fold
  assert.equal(page.title.textContent, "Table (4 rows), 2 shown");
});
