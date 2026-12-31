// The pure part of the validation card's script: it reads the data the template embeds and returns
// plain values, touching no page, so that node --test can run it. A table is stored by column; row
// i is element i of each column.

// The rows of a table stored by column that satisfy `keep`, as objects.
export function rowsOf(table, keep = () => true) {
  if (!table) return [];
  const columns = Object.keys(table);
  const n = columns.length === 0 ? 0 : table[columns[0]].length;
  const out = [];
  for (let i = 0; i < n; i++) {
    const row = {};
    for (const column of columns) row[column] = table[column][i];
    if (keep(row)) out.push(row);
  }
  return out;
}

// The designs the filter leaves. A choice of null is "all".
export function shownDesigns(designs, choice) {
  return designs.filter((d) =>
    (choice.subjects === null || d.subjects === choice.subjects) &&
    (choice.trials === null || d.trials === choice.trials)
  );
}

// Whether the filter leaves a row about these parameters. A row about none, or about a parameter
// the filter does not know, stays: nothing chosen speaks against it.
export function shownTerms(terms, choice) {
  return choice.term === null || terms.length === 0 || terms.includes(choice.term);
}

// What the chart of one parameter's estimates draws: the designs the filter leaves, each with its
// true value and its data sets, by size of the estimate. `entry` is an element of data.fits, which
// names a design by its place in data.designs.
export function drawnFits(data, entry, choice) {
  const left = shownDesigns(data.designs, choice);
  return data.designs.map((design, i) => ({
    design, truth: { value: entry.truth[i], text: entry.truth_text[i] },
    sets: rowsOf(entry.sets, (r) => r.design === i).sort((a, b) => a.estimate - b.estimate)
  })).filter((group) => left.includes(group.design) && group.sets.length > 0);
}

// What the design charts draw: the rows of one kind of estimate and one measure, as `now` names
// them, that the filter leaves, each with its design.
export function drawnChange(data, now, choice) {
  const left = shownDesigns(data.designs, choice);
  return rowsOf(data.change, (r) =>
    r.level === now.level && r.metric === now.metric && shownTerms([r.term], choice)
  ).map((r) => ({ ...r, design: left.find((d) => d.key === r.design) })).filter((r) => r.design);
}

// Ticks at round steps, at most `most` of them, with the text of each. The only numbers the script
// writes itself.
export function ticks(low, high, most) {
  const span = high - low;
  if (!(span > 0) || !Number.isFinite(span)) return [{ value: low, text: tickText(low, 0) }];
  const power = Math.pow(10, Math.floor(Math.log10(span / most)));
  const step = [1, 2, 5, 10].map((m) => m * power).find((s) => span / s <= most) || 10 * power;
  const out = [];
  for (let k = Math.ceil(low / step - 1e-9); k * step <= high + step * 1e-9; k++) {
    out.push({ value: k * step, text: tickText(k * step, step) });
  }
  return out;
}

function tickText(value, step) {
  if (value === 0) return "0";
  const decimals = step > 0 ? Math.max(0, -Math.floor(Math.log10(step) + 1e-9)) : 2;
  if (Math.abs(value) >= 1e7 || decimals > 6) {
    return value.toExponential(2).replace(/\.?0+e/, "e").replace("e+", "e");
  }
  return value.toFixed(decimals).replace(/^-(0(?:\.0*)?)$/, "$1");
}

// The range of a chart's axis around its values: from 0 where the measure starts there, never
// above 1 for a share, else with some room at both ends. One value gets a range too.
export function extent(values, { fromZero = false, share = false, room = 0.08 } = {}) {
  let low = Math.min(...values);
  let high = Math.max(...values);
  if (fromZero) low = Math.min(0, low);
  if (share) high = Math.min(1, high);
  const pad = (high - low) * room || Math.abs(high) * room || 0.05;
  return [fromZero && low === 0 ? 0 : low - pad, high + pad];
}

// A line of designs wraps where a design would get less than `least` pixels.
export function lines(designs, width, least) {
  const fit = Math.max(1, Math.floor(width / Math.max(1, least)));
  const count = Math.ceil(designs.length / fit);
  // lines of equal length, so that the last one is not a single wide design
  const each = Math.ceil(designs.length / Math.max(1, count));
  const out = [];
  for (let i = 0; i < designs.length; i += each) out.push(designs.slice(i, i + each));
  return out;
}

// What the axis and the lines of the design chart are: trials along the axis with a line per
// number of subjects, or subjects along it when the plan has one number of trials.
export function chartAxes(subjects, trials) {
  if (trials.length === 1 && subjects.length > 1) {
    return { along: "subjects", line: "trials", title: "subjects" };
  }
  return { along: "trials", line: "subjects", title: "trials per person" };
}

// The colour of line i of n. Two are told apart by hue; more are an ordered scale of one hue.
export function lineColour(i, n) {
  if (n <= 2) return `var(--series-${i + 1})`;
  const share = Math.round((100 * i) / (n - 1));
  return `color-mix(in oklab, var(--order-high) ${share}%, var(--order-low))`;
}

// The shape of its points, which tells the lines apart without colour.
export function marker(i) {
  return ["circle", "square", "triangle", "diamond"][i % 4];
}
