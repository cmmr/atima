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
