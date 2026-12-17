// The pure functions of the cell explorer on a hand-made data object of three designs. Every
// expected value is written out from the object below.
import { test } from "node:test";
import assert from "node:assert/strict";
import {
  tableLength, designValues, conditionOf, levelsOf, termsOf, cellFits, cellSummary,
  metricsOf, profileSeries, markedPoint, lineRuns, profileAxes,
} from "../explorer-core.mjs";

// Three designs: 10 x 30, 20 x 30, 10 x 100 (no 20 x 100). Design row-2 has no subject rows.
const data = {
  schema_version: "1",
  design: {
    columns: ["n_subjects", "n_trials"],
    rows: { condition: ["row-1", "row-2", "row-3"], n_subjects: [10, 20, 10], n_trials: [30, 30, 100] },
  },
  terms: { population: ["b", "a"], subject: ["b", "a"], correlation: ["a__b"] },
  summary: {
    condition: ["row-1", "row-1", "row-2", "row-3"],
    level: ["population", "population", "population", "population"],
    term: ["b", "a", "b", "b"],
    bias: [0.1, 0.2, 0.3, null],
  },
  profiles: {
    level: ["population", "population", "population", "population", "population", "cells", "cells"],
    n_subjects: [10, 20, 10, 10, 10, 10, 20],
    n_trials: [100, 30, 30, 30, 100, 30, 30],
    term: ["b", "b", "b", "b", "b", null, null],
    metric: ["bias", "bias", "bias", "rmse", "rmse", "pass_rate", "pass_rate"],
    value: [0.05, 0.3, 0.1, 0.4, null, 0.5, 1],
    lower: [0.01, 0.2, 0.0, null, null, 0.2, 0.7],
    upper: [0.09, 0.4, 0.2, null, null, 0.8, 1],
  },
  fits: {
    condition: ["row-1", "row-1", "row-1", "row-2", "row-3"],
    replication: [1, 2, 1, 1, 1],
    level: ["population", "population", "subject", "population", "population"],
    term: ["b", "b", "b", "b", "a"],
    id: [null, null, "1", null, null],
    true_value: [1, 1, 0.5, 1, 2],
    estimate: [1.1, 0.9, 0.4, 1.2, 2.1],
    ci_low: [0.8, 0.6, null, 0.9, 1.9],
    ci_high: [1.4, 1.2, null, 1.5, 2.3],
    covered: [true, true, null, true, true],
  },
  correlations: {
    condition: ["row-1", "row-3"], replication: [1, 1], term: ["a__b", "a__b"],
    true_value: [0.4, 0.4], estimate: [0.3, 0.5], ci_low: [0, 0.1], ci_high: [0.6, 0.9],
    covered: [true, true],
  },
  cells: { condition: [], replication: [], converged: [], failed: [], fit_seconds: [] },
};

test("a table stored by column has the length of its columns, 0 when empty", () => {
  assert.equal(tableLength(data.fits), 5);
  assert.equal(tableLength(data.cells), 0);
  assert.equal(tableLength(null), 0);
});

test("the design values are sorted and the levels and terms keep their order", () => {
  assert.deepEqual(designValues(data, "n_trials"), [30, 100]);
  assert.deepEqual(designValues(data, "n_subjects"), [10, 20]);
  assert.deepEqual(levelsOf(data), ["population", "subject", "correlation"]);
  assert.deepEqual(termsOf(data, "population"), ["b", "a"]);
  assert.deepEqual(termsOf(data, "sd"), []);
});

test("a choice of design values finds its condition, or null when the grid lacks it", () => {
  const cases = [
    { choice: { n_subjects: 10, n_trials: 30 }, condition: "row-1" },
    { choice: { n_subjects: 20, n_trials: 30 }, condition: "row-2" },
    { choice: { n_subjects: 10, n_trials: 100 }, condition: "row-3" },
    { choice: { n_subjects: 20, n_trials: 100 }, condition: null },
  ];
  for (const c of cases) {
    assert.equal(conditionOf(data, c.choice), c.condition, JSON.stringify(c.choice));
  }
});

test("the fits of a cell are the rows of its condition, level and term", () => {
  const cases = [
    { name: "two replications", args: ["row-1", "population", "b"], estimates: [1.1, 0.9] },
    { name: "subject level", args: ["row-1", "subject", "b"], estimates: [0.4] },
    { name: "other term", args: ["row-3", "population", "a"], estimates: [2.1] },
    { name: "no rows", args: ["row-2", "subject", "b"], estimates: [] },
    { name: "correlations", args: ["row-3", "correlation", "a__b"], estimates: [0.5] },
  ];
  for (const c of cases) {
    const fits = cellFits(data, ...c.args);
    assert.deepEqual(fits.map((f) => f.estimate), c.estimates, c.name);
  }
  assert.deepEqual(cellFits({ ...data, correlations: null }, "row-1", "correlation", "a__b"), []);
});

test("a fit with no interval keeps its nulls", () => {
  const [fit] = cellFits(data, "row-1", "subject", "b");
  assert.equal(fit.ci_low, null);
  assert.equal(fit.covered, null);
});

test("the summary row of a cell, or null when there is none", () => {
  assert.equal(cellSummary(data, "row-1", "population", "a").bias, 0.2);
  assert.equal(cellSummary(data, "row-3", "population", "b").bias, null);
  assert.equal(cellSummary(data, "row-2", "population", "a"), null);
});

test("the metrics of a level keep the order they were written in", () => {
  assert.deepEqual(metricsOf(data, "population"), ["bias", "rmse"]);
  assert.deepEqual(metricsOf(data, "cells"), ["pass_rate"]);
  assert.deepEqual(metricsOf(data, "sd"), []);
});

test("a profile is a series per group, its points in increasing x", () => {
  const series = profileSeries(data, "population", "b", "bias", "n_trials", "n_subjects");
  assert.deepEqual(series, [
    { group: 10, points: [{ x: 30, value: 0.1, lower: 0.0, upper: 0.2 }, { x: 100, value: 0.05, lower: 0.01, upper: 0.09 }] },
    { group: 20, points: [{ x: 30, value: 0.3, lower: 0.2, upper: 0.4 }] },
  ]);
  const cells = profileSeries(data, "cells", null, "pass_rate", "n_trials", "n_subjects");
  assert.deepEqual(cells.map((s) => s.group), [10, 20]);
  assert.deepEqual(profileSeries(data, "population", "a", "bias", "n_trials", "n_subjects"), []);
});

test("the chosen design is marked, and a design the profile lacks marks nothing", () => {
  const series = profileSeries(data, "population", "b", "bias", "n_trials", "n_subjects");
  const cases = [
    { choice: { n_subjects: 10, n_trials: 100 }, value: 0.05 },
    { choice: { n_subjects: 20, n_trials: 30 }, value: 0.3 },
    { choice: { n_subjects: 20, n_trials: 100 }, value: undefined },
  ];
  for (const c of cases) {
    const point = markedPoint(series, c.choice, "n_trials", "n_subjects");
    assert.equal(point === null ? undefined : point.value, c.value, JSON.stringify(c.choice));
  }
});

test("a null value is a gap in the line, not a zero", () => {
  const [ten] = profileSeries(data, "population", "b", "rmse", "n_trials", "n_subjects");
  assert.deepEqual(ten.points.map((p) => p.value), [0.4, null]);
  assert.deepEqual(lineRuns(ten.points).map((run) => run.map((p) => p.x)), [[30]]);
  const points = [1, null, 2, 3, null].map((value, x) => ({ x, value }));
  assert.deepEqual(lineRuns(points).map((run) => run.map((p) => p.x)), [[0], [2, 3]]);
});

test("the profile's axis is trials and its lines subjects, else the first design columns", () => {
  assert.deepEqual(profileAxes(data), { x: "n_trials", group: "n_subjects" });
  const other = { design: { columns: ["set_size", "n_trials"], rows: {} } };
  assert.deepEqual(profileAxes(other), { x: "n_trials", group: "set_size" });
  const neither = { design: { columns: ["a", "b"], rows: {} } };
  assert.deepEqual(profileAxes(neither), { x: "a", group: "b" });
});
