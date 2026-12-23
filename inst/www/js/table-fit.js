// How many rows of a paged table fit in the space it has, so that a modal
// that shows one (the metadata, the taxonomy) never scrolls: the table's
// page is made as long as fits (`serverTable({ fit: true })`, js/tables.js).
// Pure functions, without the page, so that they can be tested alone.

/**
 * The rows that fit: the space for the table, less its header, in rows of
 * this height; at least `min` (on a very short window, the table's own box
 * then scrolls, not the modal).
 *
 * @param {number} space   The height of the table's box, in pixels.
 * @param {number} header  The height of the table's header.
 * @param {number} row     The height of one row.
 * @param {number} min     The fewest rows on a page.
 */
export function rowsThatFit(space, header, row, min = 3) {
  const s = Number(space), hd = Number(header), r = Number(row);
  if (!(s > 0) || !(r > 0)) return min;
  return Math.max(min, Math.floor((s - (hd > 0 ? hd : 0)) / r));
}

/**
 * Where a page starts after the page length changes: the page of the new
 * length that holds the row the old page started with, so that row stays
 * in view.
 */
export function pageStart(start, length) {
  const s = Math.max(0, Math.floor(Number(start) || 0)), n = Math.max(1, Math.floor(Number(length) || 1));
  return Math.floor(s / n) * n;
}

/**
 * Which of a result's tables the Table tab shows: the one chosen last on
 * this page (`remembered`, "step|title"), if the result has it; else the
 * first of the step whose plot is shown; else the first. -1 for none.
 *
 * @param {Array<{step, title}>} tables
 * @param {string|null} remembered
 * @param {string|null} plotStep
 */
export function chooseTable(tables, remembered = null, plotStep = null) {
  const list = tables || [];
  if (!list.length) return -1;
  const key = t => `${t.step}|${t.title}`;
  const kept = remembered ? list.findIndex(t => key(t) === remembered) : -1;
  if (kept >= 0) return kept;
  const shown = plotStep ? list.findIndex(t => t.step === plotStep) : -1;
  return shown >= 0 ? shown : 0;
}

/** What a table is remembered by: "step|title". */
export const tableKey = t => `${t.step}|${t.title}`;

/**
 * What a result's tables are called on the buttons that choose one. The
 * parts of one result are named after it ("Detrended Correspondence
 * Analysis: axes", ": scores"), which a button would cut before the part:
 * where one result has several parts, they are called by the part alone
 * (the button's tooltip has all of it).
 */
export function tableLabels(tables) {
  const split = t => { const i = String(t.title).lastIndexOf(': '); return i < 0 ? [null, t.title] : [t.title.slice(0, i), t.title.slice(i + 2)]; };
  const parts = tables.map(split);
  const count = {};
  for (const [of] of parts) if (of !== null) count[of] = (count[of] || 0) + 1;
  const several = Object.keys(count).filter(of => count[of] > 1);
  if (several.length !== 1) return tables.map(t => t.title);
  return parts.map(([of, part], i) => (of === several[0] ? part.charAt(0).toUpperCase() + part.slice(1) : tables[i].title));
}

/**
 * Is a column one of p-values of which some are only known to be below a
 * bound ("< 0.001", `bounds_shown()` in `R/worker-page.R`)? It is then text,
 * all of it numbers but for those, and is aligned and sorted as numbers.
 */
export function isBounded(values) {
  return values.some(v => typeof v === 'string' && v.startsWith('< ')) &&
    values.every(v => v === null || v === undefined || Number.isFinite(boundedValue(v)));
}

/** The number a value of such a column is sorted by: just under its bound, for one below it. */
export function boundedValue(v) {
  if (v === null || v === undefined) return v;
  const s = String(v);
  return s.startsWith('< ') ? Number(s.slice(2)) * (1 - 1e-9) : s.trim() === '' ? NaN : Number(s);
}
