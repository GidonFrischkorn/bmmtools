// The pure part of the card's script, run by `node --test`.
import { test } from "node:test";
import assert from "node:assert/strict";
import {
  rowsOf, shownDesigns, shownTerms, drawnFits, drawnChange, ticks, extent, lines, chartAxes,
  lineColour, marker
} from "../card-core.mjs";

const designs = [["20", "30"], ["50", "30"], ["20", "100"], ["50", "100"]]
  .map(([subjects, trials]) => ({ key: `${subjects} x ${trials}`, subjects, trials }));
const all = { term: null, subjects: null, trials: null };
const texts = (list) => list.map((t) => t.text);

test("a table stored by column gives its rows as objects, those that are kept", () => {
  const table = { term: ["a", "b", "a"], value: [1, 2, 3] };
  assert.deepEqual(rowsOf(table), [
    { term: "a", value: 1 }, { term: "b", value: 2 }, { term: "a", value: 3 }
  ]);
  assert.deepEqual(rowsOf(table, (r) => r.term === "a").map((r) => r.value), [1, 3]);
  // a card without a recovery has no table
  assert.deepEqual(rowsOf(null), []);
  assert.deepEqual(rowsOf({}), []);
});

test("the filter leaves the designs that match both choices", () => {
  const keys = (choice) => shownDesigns(designs, { ...all, ...choice }).map((d) => d.key);
  assert.equal(keys({}).length, 4);
  assert.deepEqual(keys({ subjects: "50" }), ["50 x 30", "50 x 100"]);
  assert.deepEqual(keys({ trials: "30" }), ["20 x 30", "50 x 30"]);
  assert.deepEqual(keys({ subjects: "20", trials: "100" }), ["20 x 100"]);
});

test("a row stays when it is about the parameter chosen, or about none", () => {
  const chosen = { ...all, term: "kappa" };
  assert.equal(shownTerms(["kappa"], chosen), true);
  assert.equal(shownTerms(["thetat"], chosen), false);
  // a correlation is about both of its parameters
  assert.equal(shownTerms(["thetat", "kappa"], chosen), true);
  assert.equal(shownTerms([], chosen), true);
  assert.equal(shownTerms(["thetat"], all), true);
});

test("a chart of estimates draws the data sets of the designs the filter leaves", () => {
  // two data sets of the first two designs, one of the third, none of the fourth
  const entry = {
    truth: [8, 8, 7, 8], truth_text: ["8", "8", "7", "8"],
    sets: {
      design: [0, 0, 1, 1, 2], set: ["1", "2", "1", "2", "1"], estimate: [9, 7, 8.5, 8.1, 6.9],
      low: [8, 6, 8, 7, 6], high: [10, 8, 9, 9, 7.5]
    }
  };
  const drawn = (choice) => drawnFits({ designs }, entry, { ...all, ...choice })
    .map((g) => [g.design.key, g.truth.text, g.sets.map((s) => [s.set, s.low, s.estimate, s.high])]);
  const first = ["20 x 30", "8", [["2", 6, 7, 8], ["1", 8, 9, 10]]];
  const second = ["50 x 30", "8", [["2", 7, 8.1, 9], ["1", 8, 8.5, 9]]];
  const third = ["20 x 100", "7", [["1", 6, 6.9, 7.5]]];
  const cases = [
    [{}, [first, second, third]], [{ subjects: "50" }, [second]], [{ trials: "30" }, [first, second]],
    [{ subjects: "20", trials: "100" }, [third]], [{ subjects: "50", trials: "100" }, []]
  ];
  for (const [choice, expected] of cases) {
    assert.deepEqual(drawn(choice), expected, JSON.stringify(choice));
  }
});

test("a design chart draws one measure of the designs and parameters the filter leaves", () => {
  const change = { level: [], metric: [], term: [], design: [], value: [] };
  // every combination once, its value its place
  for (const level of ["population", "sd"]) for (const metric of ["bias", "rmse"]) {
    for (const term of ["kappa", "thetat"]) for (const { key } of designs) {
      const row = { level, metric, term, design: key, value: change.value.length };
      for (const column of Object.keys(change)) change[column].push(row[column]);
    }
  }
  const drawn = (now, choice) => drawnChange({ designs, change }, now, { ...all, ...choice })
    .map((r) => [r.term, r.design.subjects, r.design.trials, r.value]);
  const now = { level: "sd", metric: "bias" };
  assert.equal(drawn(now, {}).length, 8);
  assert.deepEqual(drawn(now, { term: "thetat", subjects: "50" }),
    [["thetat", "50", "30", 21], ["thetat", "50", "100", 23]]);
  assert.deepEqual(drawn({ level: "population", metric: "rmse" }, { trials: "30" }),
    [["kappa", "20", "30", 8], ["kappa", "50", "30", 9], ["thetat", "20", "30", 12], ["thetat", "50", "30", 13]]);
});

test("ticks stand at round steps inside the range, with one precision", () => {
  assert.deepEqual(texts(ticks(0.71, 1.04, 5)), ["0.8", "0.9", "1.0"]);
  assert.deepEqual(texts(ticks(-0.12, 0.12, 4)), ["-0.1", "0", "0.1"]);
  assert.deepEqual(texts(ticks(0, 100000, 5)), ["0", "20000", "40000", "60000", "80000", "100000"]);
  assert.deepEqual(texts(ticks(0.000088, 0.000112, 4)), ["0.00009", "0.00010", "0.00011"]);
  assert.deepEqual(texts(ticks(0, 0.0000004, 4)), ["0", "1e-7", "2e-7", "3e-7", "4e-7"]);
  for (const [low, high] of [[0.65, 0.853], [-3, 17], [5.4, 14.3], [1e-5, 3e-5]]) {
    const steps = ticks(low, high, 5);
    assert.ok(steps.length >= 2 && steps.length <= 6, `${low} to ${high}`);
    assert.ok(steps.every((t) => t.value >= low - 1e-9 && t.value <= high + 1e-9));
    assert.equal(new Set(texts(steps)).size, steps.length, `doubled text, ${low} to ${high}`);
  }
});

test("a range without a width has one tick", () => {
  assert.deepEqual(texts(ticks(2, 2, 5)), ["2.00"]);
  assert.deepEqual(texts(ticks(0, 0, 5)), ["0"]);
});

test("an axis holds its values, starts at zero and stops at one where it has to", () => {
  const [low, high] = extent([2, 4]);
  assert.ok(low < 2 && high > 4);
  assert.equal(extent([0.2, 0.4], { fromZero: true })[0], 0);
  // error bars reach past one; the axis of a share stops there, but for its room
  const [, top] = extent([0.8, 1.09], { share: true, room: 0.1 });
  assert.ok(Math.abs(top - (1 + 0.1 * (1 - 0.8))) < 1e-12);
  // one value, and a value of zero, still get a range
  for (const value of [3, 0]) {
    const [from, to] = extent([value]);
    assert.ok(from < value && to > value, String(value));
  }
});

test("designs wrap into lines of equal length, in order", () => {
  const six = ["a", "b", "c", "d", "e", "f"];
  assert.deepEqual(lines(six, 600, 100), [six]);
  assert.deepEqual(lines(six, 350, 100), [["a", "b", "c"], ["d", "e", "f"]]);
  // five would fit, but the sixth would stand alone
  assert.deepEqual(lines(six, 500, 100), [["a", "b", "c"], ["d", "e", "f"]]);
  assert.deepEqual(lines(["a"], 50, 100), [["a"]]);
});

test("trials stand along the axis unless the plan has one number of them", () => {
  assert.equal(chartAxes(["20", "50"], ["30", "100"]).along, "trials");
  assert.equal(chartAxes(["20"], ["30", "100"]).along, "trials");
  const turned = chartAxes(["20", "50"], ["100"]);
  assert.deepEqual([turned.along, turned.line], ["subjects", "trials"]);
});

test("two lines differ in hue, more are steps of one scale, all differ in shape", () => {
  assert.deepEqual([lineColour(0, 2), lineColour(1, 2)], ["var(--series-1)", "var(--series-2)"]);
  const scale = [0, 1, 2, 3].map((i) => lineColour(i, 4));
  assert.equal(new Set(scale).size, 4);
  assert.match(scale[0], /--order-high\) 0%/);
  assert.match(scale[3], /--order-high\) 100%/);
  assert.equal(new Set([0, 1, 2, 3].map(marker)).size, 4);
  assert.equal(marker(4), marker(0));
});
