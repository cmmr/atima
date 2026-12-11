// The size of a plot set by hand (`pages/analysis.js`): by dragging the
// figure's corner, by a ratio, or in the Size dialog, in CSS pixels on
// screen (its physical size at 96 to the inch), with a scale of its text
// (1 is as it is; 2 doubles the text and symbols against the same size). Once set, it is
// every plot's size, on every page, until the user fits the plots to their
// box again; a bookmark that carries a size of its own keeps it. The parts
// here are pure but the user's choice kept in this browser, so that the
// tests can run them.

/** Where the browser keeps the size every plot takes. */
export const SIZE_KEY = 'atima.plotSize';

/** The smallest a dragged plot gets; the most any side can be. */
export const MIN_DRAG = 200;
export const MIN_SIDE = 150;
export const MAX_SIDE = 4000;

/** The ratios offered, width to height. */
export const RATIOS = [[1, 1], [4, 3], [3, 2], [16, 9], [3, 4]];

/** CSS pixels in one of each unit, at 96 to the inch. */
export const UNITS = { px: 1, in: 96, cm: 96 / 2.54, mm: 96 / 25.4 };

/** The text scale the Size dialog offers. */
export const MIN_SCALE = 0.5, MAX_SCALE = 3;

/** Journal widths, in millimetres: the height follows the ratio. */
export const JOURNAL = [{ label: '1 column, 89 mm', mm: 89 }, { label: '2 columns, 183 mm', mm: 183 }];

/** A journal width's size: `mm` wide, at the ratio of `now` ({w, h}). */
export function journalSize(mm, now) {
  const w = Math.round(mm * UNITS.mm);
  return { w, h: Math.round(w * (now.h / now.w)) };
}

/**
 * The size of the text in points at a text scale, whatever the figure's
 * physical size: R draws text at 12 pt x cex (its pointsize), and the
 * scale multiplies it. mieco's axis text is at cex 1 and its legends and
 * smaller labels at 0.8 (measured in an SVG of a scatter plot).
 */
export function textPoints(scale) {
  const r = v => Math.round(v * 10) / 10;
  return { axis: r(12 * scale), small: r(9.6 * scale) };
}

/**
 * A size as it is kept, `{w, h, z}` (CSS pixels and zoom), or null for
 * none (or one out of bounds).
 */
export function cleanSize(x) {
  if (!x || typeof x !== 'object') return null;
  const w = Number(x.w), h = Number(x.h), z = x.z === undefined || x.z === null ? 1 : Number(x.z);
  if (![w, h, z].every(Number.isFinite)) return null;
  if (w < MIN_SIDE || h < MIN_SIDE || w > MAX_SIDE || h > MAX_SIDE || z < 0.25 || z > 4) return null;
  return { w: Math.round(w), h: Math.round(h), z: Math.round(z * 100) / 100 };
}

export const sameSize = (a, b) => JSON.stringify(cleanSize(a)) === JSON.stringify(cleanSize(b));

/**
 * The size while the corner is dragged by `dx`, `dy` from `start`: the
 * opposite corner moves as much the other way, so that the plot stays in
 * the middle of its box (twice the pointer's move); never smaller than
 * MIN_DRAG, nor larger than the box's own size (`box`). With `lock`, the
 * ratio of `start` holds.
 */
export function dragSize(start, dx, dy, box, lock = false) {
  const clamp = (v, hi) => Math.max(MIN_DRAG, Math.min(hi, v));
  let w = clamp(start.w + 2 * dx, box.w);
  let h = clamp(start.h + 2 * dy, box.h);
  if (lock && start.w > 0 && start.h > 0) {
    const r = start.w / start.h;
    // The side the pointer moved more leads; the other follows, within the box.
    if (Math.abs(2 * dx) >= Math.abs(2 * dy) * r) h = w / r; else w = h * r;
    if (w > box.w) { w = box.w; h = w / r; }
    if (h > box.h) { h = box.h; w = h * r; }
    if (w < MIN_DRAG) { w = MIN_DRAG; h = w / r; }
    if (h < MIN_DRAG) { h = MIN_DRAG; w = h * r; }
  }
  return { w: Math.round(w), h: Math.round(h) };
}

/** The largest size of the ratio `rw`:`rh` that fits in the box. */
export function ratioSize(rw, rh, box) {
  const w = Math.min(box.w, box.h * rw / rh);
  return { w: Math.round(w), h: Math.round(w * rh / rw) };
}

/** A length in a unit, from CSS pixels, to two decimals (pixels whole). */
export function toUnit(px, unit) {
  const v = px / (UNITS[unit] || 1);
  return unit === 'px' ? Math.round(v) : Math.round(v * 100) / 100;
}

/** CSS pixels from a length in a unit. */
export function fromUnit(v, unit) { return Math.round(Number(v) * (UNITS[unit] || 1)); }

/** The size every plot takes, as this browser keeps it, or null: fitted to the box. */
export function readSize() {
  try { return cleanSize(JSON.parse(window.localStorage.getItem(SIZE_KEY))); } catch { return null; }
}

/** Keep the size every plot takes; null fits them to their box again. */
export function writeSize(size) {
  try {
    const s = cleanSize(size);
    if (s) window.localStorage.setItem(SIZE_KEY, JSON.stringify(s)); else window.localStorage.removeItem(SIZE_KEY);
  } catch { /* not remembered */ }
}
