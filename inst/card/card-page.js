// The page part of the validation card. It runs in one module script after card-core.mjs, whose
// functions it calls by name. The template has written the page; this adds the filter, the buttons
// and the charts, from the JSON in the script element "card-data". Every value it shows is a text
// of that JSON; only the ticks of an axis are its own.

const data = JSON.parse(document.getElementById("card-data").textContent);
const byId = (id) => document.getElementById(id);
const SVG = "http://www.w3.org/2000/svg";

function el(name, attributes = {}, ...children) {
  const node = name.startsWith("svg:")
    ? document.createElementNS(SVG, name.slice(4))
    : document.createElement(name);
  for (const [key, value] of Object.entries(attributes)) node.setAttribute(key, value);
  node.append(...children);
  return node;
}

const measure = document.createElement("canvas").getContext("2d");
measure.font = `12px ${getComputedStyle(document.body).fontFamily}`;
const widthOf = (text) => measure.measureText(text).width;

const choice = { term: null, subjects: null, trials: null };
const designsLeft = () => shownDesigns(data.designs, choice);
const updates = [];
const refresh = () => updates.forEach((update) => update());

// ---- buttons ----

const group = (label, buttons) =>
  el("div", { class: "choice", role: "group", "aria-label": label },
    el("span", { "aria-hidden": "true" }, label), el("span", { class: "segments" }, ...buttons));

function chip(text, press) {
  const button = el("button", { type: "button", class: "chip" }, text);
  button.addEventListener("click", () => {
    press();
    refresh();
  });
  return button;
}

// One of several: buttons, or a list where they would fill the line
function chooser(label, options, get, set) {
  const wide = options.length > 7 || options.reduce((n, o) => n + o.text.length, 0) > 60;
  if (wide) {
    const box = el("select");
    options.forEach((o, i) => box.append(el("option", { value: String(i) }, o.text)));
    box.addEventListener("change", () => {
      set(options[box.selectedIndex].value);
      refresh();
    });
    updates.push(() => { box.selectedIndex = options.findIndex((o) => o.value === get()); });
    return el("label", { class: "choice" }, label, box);
  }
  const buttons = options.map((o) => chip(o.text, () => set(o.value)));
  updates.push(() => options.forEach((o, i) => {
    buttons[i].setAttribute("aria-pressed", String(get() === o.value));
    buttons[i].hidden = Boolean(o.absent && o.absent());
  }));
  return group(label, buttons);
}

function filterBar() {
  const box = byId("filter");
  if (!box) return;
  const parts = [["Parameter", "term", data.terms], ["Subjects", "subjects", data.subjects],
    ["Trials", "trials", data.trials]].filter(([, , values]) => values.length > 1);
  if (parts.length === 0) {
    box.remove();
    byId("filter-note").remove();
    return;
  }
  const live = el("span", { class: "live", role: "status" });
  for (const [label, key, values] of parts) {
    const options = [{ value: null, text: "All" }, ...values.map((v) => ({ value: v, text: v }))];
    box.append(chooser(label, options, () => choice[key], (v) => { choice[key] = v; }));
  }
  box.append(live);
  updates.push(() => {
    const designs = designsLeft().length;
    const terms = data.terms.filter((t) => shownTerms([t], choice)).length;
    live.textContent = `Showing ${designs} of ${data.designs.length} designs, ` +
      `${terms} of ${data.terms.length} parameters`;
  });
}

// ---- tables ----

const termsOf = (node) => (node.dataset.terms || node.dataset.term || "").split(" ").filter(Boolean);

// Rows and columns that name a design, a parameter or a level follow the filter; a table with
// columns to choose from gets a button for each
function filterTable(table) {
  const heads = [...table.tHead.rows[0].cells];
  const rows = [...table.tBodies[0].rows];
  const fold = table.closest("details.plain");
  const area = table.closest(".scroll");
  const metrics = heads.filter((h) => h.dataset.metric);
  const off = new Set(metrics.filter((h) => "off" in h.dataset));
  const levels = [...new Map(rows.filter((r) => r.dataset.level)
    .map((r) => [r.dataset.level, r.cells[1].textContent])).entries()];
  let level = null;
  const empty = new Set();

  const none = el("p", { class: "note", hidden: "" }, "Nothing here matches the filter.");
  area.after(none);
  const title = fold && fold.querySelector("summary span:last-child");
  const words = title && title.textContent;

  updates.push(() => {
    const designs = new Set(designsLeft().map((d) => d.key));
    const keeps = (node) => (!node.dataset.design || designs.has(node.dataset.design)) &&
      shownTerms(termsOf(node), choice);
    let shown = 0;
    for (const row of rows) {
      row.hidden = !keeps(row) || (level !== null && row.dataset.level !== level);
      if (!row.hidden) shown++;
    }
    heads.forEach((head, i) => {
      // a measure that no row left has a value for says nothing
      if (head.dataset.metric) {
        const some = rows.some((row) => !row.hidden && row.cells[i].textContent !== "–");
        if (some) empty.delete(head);
        else empty.add(head);
      }
      const hide = !keeps(head) || off.has(head) || empty.has(head);
      if (head.hidden !== hide) for (const row of [table.tHead.rows[0], ...rows]) row.cells[i].hidden = hide;
    });
    area.hidden = shown === 0;
    none.hidden = shown > 0;
    if (title && fold.querySelectorAll("table").length === 1) {
      title.textContent = shown === rows.length ? words : `${words}, ${shown} shown`;
    }
  });

  if (metrics.length === 0) return;
  const controls = el("div", { class: "controls" });
  if (levels.length > 1) {
    controls.append(chooser("Estimate", [{ value: null, text: "All" },
      ...levels.map(([value, text]) => ({ value, text }))], () => level, (v) => { level = v; }));
  }
  const switches = metrics.map((head) => {
    const button = chip(head.textContent, () => {
      if (!off.delete(head)) off.add(head);
    });
    updates.push(() => {
      button.setAttribute("aria-pressed", String(!off.has(head)));
      button.hidden = empty.has(head);
    });
    return button;
  });
  controls.append(group("Columns", switches));
  area.before(controls);
}

// ---- charts ----

const tip = el("div", { class: "tip", "aria-hidden": "true", hidden: "" });
document.body.append(tip);

function showTip(event, texts) {
  tip.replaceChildren(...texts.map((t) => el("div", {}, t)));
  tip.hidden = false;
  const box = tip.getBoundingClientRect();
  tip.style.left = `${Math.max(8, Math.min(event.clientX + 12, innerWidth - box.width - 8))}px`;
  tip.style.top = `${Math.max(8, event.clientY - box.height - 12)}px`;
}
function hover(area, texts) {
  area.addEventListener("pointermove", (event) => showTip(event, texts));
  area.addEventListener("pointerdown", (event) => showTip(event, texts));
  area.addEventListener("pointerleave", () => { tip.hidden = true; });
}

// A chart is drawn at the width its box has, so its text keeps its size, and again when the width
// changes; a box in a closed fold has none and is drawn when the fold opens
const drawn = new Map();
const sizes = new ResizeObserver((entries) => entries.forEach((e) => draw(e.target)));
function draw(box, force = false) {
  const chart = drawn.get(box);
  const width = Math.floor(box.clientWidth);
  if (!chart || width === 0 || (!force && chart.width === width)) return;
  chart.width = width;
  box.replaceChildren(...chart.make(width));
}
function chart(box, make) {
  drawn.set(box, { make, width: 0 });
  sizes.observe(box);
}

function svg(width, height, label) {
  return el("svg:svg", {
    viewBox: `0 0 ${width} ${height}`, width, height, role: "img", "aria-label": label
  });
}
const line = (x1, y1, x2, y2, attributes) => el("svg:line", { x1, y1, x2, y2, ...attributes });
const write = (x, y, words, anchor = "middle") => el("svg:text", { x, y, "text-anchor": anchor }, words);

function shape(kind, x, y, r, attributes) {
  if (kind === "circle") return el("svg:circle", { cx: x, cy: y, r, ...attributes });
  const points = {
    square: [[-1, -1], [1, -1], [1, 1], [-1, 1]].map(([a, b]) => [a * r * 0.9, b * r * 0.9]),
    triangle: [[0, -1.2], [1.1, 0.8], [-1.1, 0.8]].map(([a, b]) => [a * r, b * r]),
    diamond: [[0, -1.3], [1.3, 0], [0, 1.3], [-1.3, 0]].map(([a, b]) => [a * r, b * r])
  }[kind];
  return el("svg:polygon", { points: points.map(([a, b]) => `${x + a},${y + b}`).join(" "), ...attributes });
}

// The estimates of one parameter: a group per design, a line per data set
function returnedChart(entry, rows, label, width) {
  const designs = designsLeft().filter((d) => rows.some((r) => r.design === d.key));
  if (designs.length === 0) return [el("p", { class: "note" }, "Nothing here matches the filter.")];
  const height = 152;
  const top = 12;
  const floor = height - 28;
  const inRange = rows.filter((r) => designs.some((d) => d.key === r.design));
  const truthOf = (design) => {
    const i = data.designs.indexOf(design);
    return { value: entry.truth[i], text: entry.truth_text[i] };
  };
  const values = [...inRange.flatMap((r) => [r.low, r.high, r.estimate]),
    ...designs.map((d) => truthOf(d).value)].filter((v) => v !== null);
  const [low, high] = extent(values, { room: 0.04 });
  const y = (v) => top + ((high - v) / (high - low)) * (floor - top);
  const steps = ticks(low, high, 5);
  const left = Math.ceil(Math.max(...steps.map((t) => widthOf(t.text)))) + 16;
  const most = Math.max(...designs.map((d) => inRange.filter((r) => r.design === d.key).length));
  const names = (d, room) => (widthOf(d.long) + 16 <= room ? d.long : d.short);
  const least = Math.max(3 * most + 16, ...designs.map((d) => widthOf(d.short) + 8));

  return lines(designs, width - left, Math.min(least, width - left)).map((group, g) => {
    const part = svg(width, height, g === 0 ? label : `${label}, continued`);
    for (const t of steps) {
      part.append(write(left - 12, y(t.value) + 4, t.text, "end"),
        line(left, y(t.value), width, y(t.value), { stroke: "var(--grid)" }));
    }
    const room = (width - left) / group.length;
    group.forEach((design, i) => {
      const x0 = left + i * room;
      const sets = inRange.filter((r) => r.design === design.key).sort((a, b) => a.estimate - b.estimate);
      const step = Math.min(12, (room - 16) / Math.max(1, sets.length));
      const first = x0 + (room - step * (sets.length - 1)) / 2;
      const thin = step < 7;
      const truth = truthOf(design);
      if (i > 0) part.append(line(x0, top, x0, floor + 8, { stroke: "var(--grid)" }));
      part.append(write(x0 + room / 2, height - 8, names(design, room)));
      sets.forEach((set, k) => {
        const x = first + k * step;
        const missed = set.covered === 0;
        const colour = missed ? "var(--bad)" : "var(--accent)";
        if (set.low !== null && set.high !== null) {
          part.append(line(x, y(set.low), x, y(set.high), {
            stroke: missed ? colour : "var(--accent-soft)", "stroke-linecap": "round",
            "stroke-width": thin ? 1.5 : missed ? 2.5 : 2
          }));
          if (missed) {
            const c = Math.max(4, y(set.high) - 6);
            const r = thin ? 2 : 3;
            part.append(el("svg:path", {
              d: `M${x - r} ${c - r}l${2 * r} ${2 * r}m0 ${-2 * r}l${-2 * r} ${2 * r}`,
              stroke: colour, "stroke-width": 1.5, fill: "none"
            }));
          }
        }
        part.append(el("svg:circle", { cx: x, cy: y(set.estimate), r: thin ? 1.75 : 2.75, fill: colour }));
        const area = el("svg:rect", {
          x: x - step / 2, y: 0, width: step, height: floor, fill: "transparent"
        });
        hover(area, [`${entry.term}, ${design.long}, data set ${set.set}`, set.text,
          ...(set.covered === null ? [] : [`${missed ? "misses" : "contains"} the true value ${truth.text}`])]);
        part.append(area);
      });
      if (truth.value !== null) {
        part.append(line(x0, y(truth.value), x0 + room, y(truth.value), {
          stroke: "var(--ink)", "stroke-width": 1.5, "stroke-dasharray": "6 4", "pointer-events": "none"
        }));
      }
    });
    return part;
  });
}

function returned() {
  const boxes = [...document.querySelectorAll(".returned")];
  if (boxes.length === 0) return;
  const levels = [...new Set(boxes.map((b) => b.dataset.level))];
  let level = levels[0];
  if (levels.length > 1) {
    byId("returned-controls").append(chooser("Estimate",
      levels.map((value) => ({ value, text: data.levels[value] })), () => level, (v) => { level = v; }));
  }
  byId("returned-controls").classList.add("controls");
  for (const box of boxes) {
    const plot = box.querySelector(".plot");
    const entry = data.fits.find((f) => f.level === box.dataset.level && f.term === box.dataset.term);
    const rows = rowsOf(entry.sets).map((r) => ({ ...r, design: data.designs[r.design].key }));
    chart(plot, (width) => returnedChart(entry, rows, plot.dataset.alt, width));
    updates.push(() => {
      box.hidden = box.dataset.level !== level || !shownTerms([box.dataset.term], choice);
      box.querySelector(".over-all").hidden =
        designsLeft().length === data.designs.length;
      draw(plot, true);
    });
  }
}

// One measure of one parameter by design
function changeChart(rows, all, term, metric, width) {
  const axes = chartAxes(data.subjects, data.trials);
  const ofLine = data[axes.line];
  const shown = designsLeft();
  const along = data[axes.along].filter((v) => shown.some((d) => d[axes.along] === v));
  const each = ofLine.filter((v) => shown.some((d) => d[axes.line] === v));
  const ends = (metric.share ? all : rows).flatMap((r) => [r.value - r.error, r.value + r.error]);
  const [low, high] = extent(metric.ideal === null ? ends : [...ends, metric.ideal],
    { fromZero: metric.from_zero, share: metric.share });
  const height = 216;
  const top = 12;
  const floor = height - 44;
  const y = (v) => top + ((high - v) / (high - low)) * (floor - top);
  const steps = ticks(low, high, 5).filter((t) => !metric.share || t.value <= 1);
  const left = Math.ceil(Math.max(...steps.map((t) => widthOf(t.text)))) + 12;
  const room = (width - left - 8) / along.length;
  const x = (i) => left + (i + 0.5) * room;
  const apart = Math.min(12, (room - 8) / Math.max(1, each.length));
  const at = (lineValue, alongValue) => {
    const design = shown.find((d) => d[axes.line] === lineValue && d[axes.along] === alongValue);
    return design && rows.find((r) => r.design === design.key);
  };
  const say = (value, kind) => `${value} ${kind === "trials" ? "trials" : "subjects"}`;
  const label = `${metric.name} of ${term} by ${axes.title}. ` + each.map((v) =>
    `${say(v, axes.line)}: ` + along.map((a) => {
      const r = at(v, a);
      return r ? `${r.text} at ${a}` : `none at ${a}`;
    }).join(", ")).join("; ");

  const part = svg(width, height, label);
  for (const t of steps) {
    part.append(line(left, y(t.value), width - 8, y(t.value), { stroke: "var(--grid)" }),
      write(left - 8, y(t.value) + 4, t.text, "end"));
  }
  if (metric.ideal !== null) {
    part.append(line(left, y(metric.ideal), width - 8, y(metric.ideal), {
      stroke: "var(--ink-2)", "stroke-width": 1.5, "stroke-dasharray": "6 4"
    }));
  }
  // every second name where they would touch
  const skip = Math.ceil((Math.max(...along.map(widthOf)) + 8) / room);
  along.forEach((v, i) => { if (i % skip === 0) part.append(write(x(i), floor + 20, v)); });
  part.append(write((left + width) / 2, height - 4, axes.title));

  each.forEach((v, k) => {
    const i = ofLine.indexOf(v);
    const colour = lineColour(i, ofLine.length);
    const points = along.map((a, j) => {
      const row = at(v, a);
      return row && { x: x(j) + (k - (each.length - 1) / 2) * apart, row };
    }).filter(Boolean);
    part.append(el("svg:polyline", {
      points: points.map((p) => `${p.x},${y(p.row.value)}`).join(" "), fill: "none",
      stroke: colour, "stroke-width": 2, "stroke-linejoin": "round"
    }));
    for (const p of points) {
      if (p.row.error > 0) {
        const cap = metric.share ? 1 : Infinity;
        part.append(line(p.x, y(p.row.value - p.row.error), p.x, y(Math.min(cap, p.row.value + p.row.error)),
          { stroke: colour, "stroke-width": 1.5 }));
      }
      part.append(shape(marker(i), p.x, y(p.row.value), 4.5,
        { fill: colour, stroke: "var(--surface)", "stroke-width": 1.5 }));
    }
  });
  along.forEach((a, i) => {
    const area = el("svg:rect", { x: x(i) - room / 2, y: 0, width: room, height: floor, fill: "transparent" });
    hover(area, [`${term}, ${say(a, axes.along)}`, ...each.map((v) => {
      const row = at(v, a);
      return `${say(v, axes.line)}: ${row ? row.text : "–"}`;
    })]);
    part.append(area);
  });
  return [part];
}

function change() {
  const plots = byId("change-plots");
  if (!plots) return;
  const all = rowsOf(data.change);
  const terms = data.terms.filter((t) => all.some((r) => r.term === t));
  // one design has nothing to compare: the table holds its numbers
  if (data.designs.length < 2 || terms.length === 0) {
    for (const id of ["change-plots", "change-controls", "change-legend", "change-note"]) byId(id).remove();
    return;
  }
  const has = (level, metric) => all.some((r) => r.level === level && r.metric === metric);
  const levels = Object.keys(data.levels).filter((l) => all.some((r) => r.level === l));
  const metrics = Object.keys(data.metrics).filter((m) => all.some((r) => r.metric === m));
  const now = { level: levels[0], metric: metrics.find((m) => has(levels[0], m)) };
  updates.push(() => { if (!has(now.level, now.metric)) now.metric = metrics.find((m) => has(now.level, m)); });
  const controls = byId("change-controls");
  controls.classList.add("controls");
  if (levels.length > 1) {
    controls.append(chooser("Estimate", levels.map((value) => ({ value, text: data.levels[value] })),
      () => now.level, (v) => { now.level = v; }));
  }
  controls.append(chooser("Measure", metrics.map((value) => ({
    value, text: data.metrics[value].name, absent: () => !has(now.level, value)
  })), () => now.metric, (v) => { now.metric = v; }));

  const axes = chartAxes(data.subjects, data.trials);
  if (data[axes.line].length > 1) {
    data[axes.line].forEach((v, i, every) => {
      const mark = el("svg:svg", { viewBox: "0 0 24 12", width: 24, height: 12, "aria-hidden": "true" },
        line(0, 6, 24, 6, { stroke: lineColour(i, every.length), "stroke-width": 2 }),
        shape(marker(i), 12, 6, 4.5, { fill: lineColour(i, every.length) }));
      const item = el("span", {}, mark, `${v} ${axes.line}`);
      byId("change-legend").append(item);
      updates.push(() => {
        item.hidden = !designsLeft().some((d) => d[axes.line] === v);
      });
    });
  } else {
    byId("change-legend").remove();
  }
  const chosen = (r) => r.level === now.level && r.metric === now.metric;
  const keep = (r) => chosen(r) && designsLeft().some((d) => d.key === r.design);
  for (const term of terms) {
    const plot = el("div", { class: "plot" });
    const box = el("div", { class: "facet" }, el("h4", {}, term), plot);
    plots.append(box);
    chart(plot, (width) => {
      const same = all.filter((r) => keep(r) && shownTerms([r.term], choice));
      return changeChart(same.filter((r) => r.term === term), same, term, data.metrics[now.metric], width);
    });
    updates.push(() => {
      box.hidden = !shownTerms([term], choice) || !all.some((r) => keep(r) && r.term === term);
      draw(plot, true);
    });
  }
  updates.push(() => {
    const m = data.metrics[now.metric];
    const errors = all.some((r) => chosen(r) && r.error > 0);
    byId("change-note").textContent = `${m.name}: ${m.note}.` +
      (errors ? " Vertical lines are ± one Monte Carlo standard error." : "") +
      (m.ideal === null ? "" : ` The dashed line is the ideal value, ${m.ideal_text}.`);
  });
}

// The calibration's curve in its expected range, both as the difference from an even spread
function curveChart(curve, width) {
  const height = 172;
  const top = 8;
  const floor = height - 28;
  const known = curve.low.map((v, i) => i).filter((i) => curve.low[i] !== null && curve.high[i] !== null);
  const reach = Math.max(...curve.line.map(Math.abs), ...known.flatMap((i) => [-curve.low[i], curve.high[i]])) * 1.05;
  const steps = ticks(-reach, reach, 4);
  const left = Math.ceil(Math.max(...steps.map((t) => widthOf(t.text)))) + 12;
  const x = (v) => left + v * (width - left - 8);
  const y = (v) => top + ((reach - v) / (2 * reach)) * (floor - top);
  const part = svg(width, height,
    `${curve.name}: the line ${curve.outside ? "leaves" : "stays inside"} the expected range`);
  part.append(el("svg:polygon", {
    points: [...known.map((i) => [i, curve.high[i]]), ...known.map((i) => [i, curve.low[i]]).reverse()]
      .map(([i, v]) => `${x(curve.z[i])},${y(v)}`).join(" "),
    fill: "var(--band)"
  }));
  part.append(line(x(0), y(0), x(1), y(0), { stroke: "var(--axis)" }));
  for (const t of steps) part.append(write(left - 8, y(t.value) + 4, t.text, "end"));
  part.append(write(x(0), height - 8, "rank: low", "start"), write(x(0.5), height - 8, "middle"),
    write(x(1), height - 8, "high", "end"));
  part.append(el("svg:polyline", {
    points: curve.line.map((v, i) => `${x(curve.z[i])},${y(v)}`).join(" "), fill: "none",
    stroke: curve.outside ? "var(--bad)" : "var(--ink-2)", "stroke-width": 2, "stroke-linejoin": "round"
  }));
  return [part];
}

// ---- the page ----

document.documentElement.classList.add("js");
filterBar();
returned();
change();
document.querySelectorAll("table[data-filter]").forEach(filterTable);
document.querySelectorAll(".plot[data-curve]").forEach((box) => {
  chart(box, (width) => curveChart(data.curves[box.dataset.curve], width));
});
document.querySelectorAll(".units > [data-design]").forEach((box) => updates.push(() => {
  box.hidden = !designsLeft().some((d) => d.key === box.dataset.design);
}));
refresh();

// a link to a fold opens it
function openTarget() {
  const target = location.hash && byId(decodeURIComponent(location.hash.slice(1)));
  if (target && target.tagName === "DETAILS") target.open = true;
}
addEventListener("hashchange", openTarget);
openTarget();

// print shows every fold, and leaves the page as it was
let opened = [];
addEventListener("beforeprint", () => {
  opened = [...document.querySelectorAll("details:not([open])")];
  opened.forEach((fold) => { fold.open = true; });
  drawn.forEach((_, box) => draw(box, true));
});
addEventListener("afterprint", () => opened.forEach((fold) => { fold.open = false; }));
