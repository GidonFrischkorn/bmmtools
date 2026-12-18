// The pure part of the cell explorer: it reads the object write_explorer_data() writes and
// returns plain values, touching no page, so that node --test can run it. Every table of that
// object is stored by column; row i is element i of each column.

// The number of rows of a table stored by column.
export function tableLength(table) {
  if (!table) return 0;
  const columns = Object.keys(table);
  return columns.length === 0 ? 0 : table[columns[0]].length;
}

// Row i of a table stored by column, as an object.
export function tableRow(table, i) {
  const row = {};
  for (const column of Object.keys(table)) row[column] = table[column][i];
  return row;
}

// The rows of a table that satisfy `keep`, as objects.
export function filterRows(table, keep) {
  const out = [];
  const n = tableLength(table);
  for (let i = 0; i < n; i++) {
    const row = tableRow(table, i);
    if (keep(row)) out.push(row);
  }
  return out;
}

// The values a design column takes, smallest first.
export function designValues(data, column) {
  const values = data.design.rows[column] || [];
  return [...new Set(values)].sort((a, b) => (a < b ? -1 : a > b ? 1 : 0));
}

// The condition of the design whose columns hold the chosen values, or null when the grid has
// no such design.
export function conditionOf(data, choice) {
  const rows = filterRows(data.design.rows, (row) =>
    data.design.columns.every((column) => row[column] === choice[column])
  );
  return rows.length === 1 ? rows[0].condition : null;
}

// The levels the data has, in the order of its `terms`.
export function levelsOf(data) {
  return Object.keys(data.terms || {});
}

// The terms of a level, in the model's order.
export function termsOf(data, level) {
  return (data.terms && data.terms[level]) || [];
}

// The fits of one design, level and term: estimate against truth with the interval. The model
// correlations sit in their own table. An empty array when the design has no such rows.
export function cellFits(data, condition, level, term) {
  if (level === "correlation") {
    if (!data.correlations) return [];
    return filterRows(
      data.correlations,
      (row) => row.condition === condition && row.term === term
    );
  }
  return filterRows(
    data.fits,
    (row) => row.condition === condition && row.level === level && row.term === term
  );
}

// The summary row of one design, level and term, or null. The summary holds no model
// correlations.
export function cellSummary(data, condition, level, term) {
  const rows = filterRows(
    data.summary,
    (row) => row.condition === condition && row.level === level && row.term === term
  );
  return rows.length > 0 ? rows[0] : null;
}

// The metrics drawn for a level, in the order they were written.
export function metricsOf(data, level) {
  const metrics = [];
  const n = tableLength(data.profiles);
  for (let i = 0; i < n; i++) {
    if (data.profiles.level[i] !== level) continue;
    const metric = data.profiles.metric[i];
    if (!metrics.includes(metric)) metrics.push(metric);
  }
  return metrics;
}

// The profile of one metric: a series per value of `group`, smallest first, each with its points
// in increasing `x`. A term of null selects the rows without a term (the cell metrics). A value
// of null stays null, a gap in the line, not a zero.
export function profileSeries(data, level, term, metric, x, group) {
  const rows = filterRows(
    data.profiles,
    (row) => row.level === level && row.term === term && row.metric === metric
  );
  const groups = [...new Set(rows.map((row) => row[group]))].sort((a, b) => a - b);
  return groups.map((value) => ({
    group: value,
    points: rows
      .filter((row) => row[group] === value)
      .map((row) => ({ x: row[x], value: row.value, lower: row.lower, upper: row.upper }))
      .sort((a, b) => a.x - b.x),
  }));
}

// The point of the chosen design in a profile, or null when the profile has none for it.
export function markedPoint(series, choice, x, group) {
  for (const s of series) {
    if (s.group !== choice[group]) continue;
    for (const point of s.points) {
      if (point.x === choice[x]) return { group: s.group, ...point };
    }
  }
  return null;
}

// The runs of consecutive points whose value is not null: the pieces a line is drawn in.
export function lineRuns(points) {
  const runs = [];
  let run = [];
  for (const point of points) {
    if (point.value === null || point.value === undefined) {
      if (run.length > 0) runs.push(run);
      run = [];
    } else {
      run.push(point);
    }
  }
  if (run.length > 0) runs.push(run);
  return runs;
}

// The design columns that make the profile's axis and its lines: trials and subjects where the
// grid has them, otherwise its first two design columns.
export function profileAxes(data) {
  const columns = data.design.columns;
  const x = columns.includes("n_trials") ? "n_trials" : columns[0];
  const others = columns.filter((column) => column !== x);
  const group = others.includes("n_subjects") ? "n_subjects" : others[0];
  return { x, group };
}
