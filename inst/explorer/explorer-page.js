// The page part of the cell explorer. It runs in one module script after explorer-core.mjs, whose
// functions it calls by name, and draws into the element with the id "bmmtools-explorer" from
// the JSON in the script element "bmmtools-explorer-data". No file is fetched.

const SVG = "http://www.w3.org/2000/svg";
const SERIES = ["#0072B2", "#D55E00", "#009E73", "#CC79A7", "#56B4E9", "#E69F00", "#F0E442", "#000000"];

function seriesColour(i) {
  return `var(--bmmtools-series-${i + 1}, ${SERIES[i % SERIES.length]})`;
}

function el(name, attributes = {}, text = null) {
  const node = name.startsWith("svg:")
    ? document.createElementNS(SVG, name.slice(4))
    : document.createElement(name);
  for (const [key, value] of Object.entries(attributes)) node.setAttribute(key, value);
  if (text !== null) node.textContent = text;
  return node;
}

function format(value) {
  if (value === null || value === undefined) return "–";
  if (typeof value !== "number") return String(value);
  return Number.isInteger(value) ? String(value) : value.toPrecision(3);
}

function select(label, values, current, onChange) {
  const wrap = el("label", { class: "bmmtools-explorer-control" }, `${label} `);
  const box = el("select");
  for (const value of values) {
    const option = el("option", { value: String(value) }, String(value));
    if (value === current) option.selected = true;
    box.appendChild(option);
  }
  box.addEventListener("change", () => onChange(values[box.selectedIndex]));
  wrap.appendChild(box);
  return wrap;
}

// A linear or log scale onto pixels, padded by 5 % of the range.
function scale(values, from, to, log = false) {
  const finite = values.filter((v) => v !== null && v !== undefined && Number.isFinite(v));
  const t = (v) => (log ? Math.log10(v) : v);
  let lo = Math.min(...finite.map(t));
  let hi = Math.max(...finite.map(t));
  if (!Number.isFinite(lo)) [lo, hi] = [0, 1];
  if (lo === hi) [lo, hi] = [lo - 0.5, hi + 0.5];
  const pad = (hi - lo) * 0.05;
  lo -= pad;
  hi += pad;
  const f = (v) => from + ((t(v) - lo) / (hi - lo)) * (to - from);
  f.domain = [lo, hi];
  return f;
}

function scatter(fits, level, term) {
  const width = 360;
  const height = 320;
  const m = { left: 48, right: 12, top: 12, bottom: 40 };
  const svg = el("svg:svg", {
    viewBox: `0 0 ${width} ${height}`, width, height, role: "img",
    "aria-label": `Estimate against truth, ${level} ${term}`,
  });
  if (fits.length === 0) {
    svg.appendChild(el("svg:text", { x: width / 2, y: height / 2, "text-anchor": "middle" },
      "No fits of this design, level and term."));
    return svg;
  }
  const all = fits.flatMap((f) => [f.true_value, f.estimate]);
  const x = scale(all, m.left, width - m.right);
  const y = scale(all.concat(fits.flatMap((f) => [f.ci_low, f.ci_high])), height - m.bottom, m.top);
  const [lo, hi] = x.domain;
  svg.appendChild(el("svg:line", {
    x1: x(lo), y1: y(lo), x2: x(hi), y2: y(hi),
    stroke: "var(--bmmtools-reference, #666666)", "stroke-dasharray": "4 3",
  }));
  for (const f of fits) {
    if (f.true_value === null || f.estimate === null) continue;
    const colour = f.covered === false
      ? "var(--bmmtools-missed, #D55E00)"
      : "var(--bmmtools-covered, #0072B2)";
    if (f.ci_low !== null && f.ci_high !== null) {
      svg.appendChild(el("svg:line", {
        x1: x(f.true_value), x2: x(f.true_value), y1: y(f.ci_low), y2: y(f.ci_high),
        stroke: colour, "stroke-opacity": 0.35,
      }));
    }
    svg.appendChild(el("svg:circle", { cx: x(f.true_value), cy: y(f.estimate), r: 3, fill: colour }));
  }
  svg.appendChild(el("svg:text", { x: (m.left + width - m.right) / 2, y: height - 8, "text-anchor": "middle" }, "Generating value"));
  svg.appendChild(el("svg:text", {
    x: 12, y: (m.top + height - m.bottom) / 2, "text-anchor": "middle",
    transform: `rotate(-90 12 ${(m.top + height - m.bottom) / 2})`,
  }, "Estimate"));
  return svg;
}

function profilePanel(series, mark, metric) {
  const width = 260;
  const height = 180;
  const m = { left: 44, right: 10, top: 22, bottom: 30 };
  const svg = el("svg:svg", { viewBox: `0 0 ${width} ${height}`, width, height, role: "img", "aria-label": `Profile of ${metric}` });
  svg.appendChild(el("svg:text", { x: m.left, y: 14 }, metric));
  const points = series.flatMap((s) => s.points);
  const xs = points.map((p) => p.x);
  const log = xs.every((v) => v > 0);
  const x = scale(xs, m.left, width - m.right, log);
  const y = scale(points.flatMap((p) => [p.value, p.lower, p.upper]), height - m.bottom, m.top);
  for (const v of [...new Set(xs)]) {
    svg.appendChild(el("svg:text", { x: x(v), y: height - 10, "text-anchor": "middle", "font-size": 10 }, String(v)));
  }
  series.forEach((s, i) => {
    const colour = seriesColour(i);
    for (const run of lineRuns(s.points)) {
      svg.appendChild(el("svg:polyline", {
        points: run.map((p) => `${x(p.x)},${y(p.value)}`).join(" "), fill: "none", stroke: colour,
      }));
    }
    for (const p of s.points) {
      if (p.value === null) continue;
      if (p.lower !== null && p.upper !== null) {
        svg.appendChild(el("svg:line", { x1: x(p.x), x2: x(p.x), y1: y(p.lower), y2: y(p.upper), stroke: colour }));
      }
      svg.appendChild(el("svg:circle", { cx: x(p.x), cy: y(p.value), r: 2.5, fill: colour }));
    }
  });
  if (mark && mark.value !== null) {
    svg.appendChild(el("svg:circle", {
      cx: x(mark.x), cy: y(mark.value), r: 7, fill: "none",
      stroke: "var(--bmmtools-mark, #000000)", "stroke-width": 2,
    }));
  }
  return svg;
}

function legend(series, group) {
  const wrap = el("p", { class: "bmmtools-explorer-legend" }, `${group}: `);
  series.forEach((s, i) => {
    wrap.appendChild(el("span", { style: `color: ${seriesColour(i)}` }, `● ${s.group} `));
  });
  return wrap;
}

function numbers(data, condition, level, term, choice, axes) {
  const table = el("table", { class: "table bmmtools-explorer-numbers" });
  const head = el("tr");
  for (const h of ["Metric", "Value", "Bar"]) head.appendChild(el("th", {}, h));
  table.appendChild(head);
  for (const metric of metricsOf(data, level)) {
    const series = profileSeries(data, level, term, metric, axes.x, axes.group);
    const p = markedPoint(series, choice, axes.x, axes.group);
    const row = el("tr");
    row.appendChild(el("td", {}, metric));
    row.appendChild(el("td", {}, format(p && p.value)));
    row.appendChild(el("td", {}, p && p.lower !== null ? `${format(p.lower)} to ${format(p.upper)}` : "–"));
    table.appendChild(row);
  }
  const s = cellSummary(data, condition, level, term);
  if (s) {
    for (const column of ["n_replications", "n_converged", "mae", "coverage_50", "contraction"]) {
      if (!(column in s)) continue;
      const row = el("tr");
      row.appendChild(el("td", {}, column));
      row.appendChild(el("td", {}, format(s[column])));
      row.appendChild(el("td", {}, "–"));
      table.appendChild(row);
    }
  }
  return table;
}

function render(root, data, state) {
  root.replaceChildren();
  const axes = profileAxes(data);
  const controls = el("div", { class: "bmmtools-explorer-controls" });
  for (const column of data.design.columns) {
    controls.appendChild(select(column, designValues(data, column), state.choice[column], (v) => {
      state.choice[column] = v;
      render(root, data, state);
    }));
  }
  controls.appendChild(select("level", levelsOf(data), state.level, (v) => {
    state.level = v;
    state.term = termsOf(data, v)[0];
    render(root, data, state);
  }));
  controls.appendChild(select("term", termsOf(data, state.level), state.term, (v) => {
    state.term = v;
    render(root, data, state);
  }));
  root.appendChild(controls);

  const condition = conditionOf(data, state.choice);
  if (condition === null) {
    root.appendChild(el("p", {}, "The grid has no design with these values."));
    return;
  }
  const cell = el("div", { class: "bmmtools-explorer-cell" });
  cell.appendChild(scatter(cellFits(data, condition, state.level, state.term), state.level, state.term));
  cell.appendChild(numbers(data, condition, state.level, state.term, state.choice, axes));
  root.appendChild(cell);

  const panels = el("div", { class: "bmmtools-explorer-profiles" });
  let first = null;
  for (const metric of metricsOf(data, state.level)) {
    const series = profileSeries(data, state.level, state.term, metric, axes.x, axes.group);
    first = first || series;
    panels.appendChild(profilePanel(series, markedPoint(series, state.choice, axes.x, axes.group), metric));
  }
  for (const metric of metricsOf(data, "cells")) {
    const series = profileSeries(data, "cells", null, metric, axes.x, axes.group);
    panels.appendChild(profilePanel(series, markedPoint(series, state.choice, axes.x, axes.group), metric));
  }
  if (first) root.appendChild(legend(first, axes.group));
  root.appendChild(panels);
}

function start() {
  const root = document.getElementById("bmmtools-explorer");
  const source = document.getElementById("bmmtools-explorer-data");
  if (!root || !source) return;
  const data = JSON.parse(source.textContent);
  const choice = {};
  for (const column of data.design.columns) choice[column] = designValues(data, column)[0];
  const level = levelsOf(data)[0];
  render(root, data, { choice, level, term: termsOf(data, level)[0] });
}

start();
