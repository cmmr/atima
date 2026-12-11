// The colors of a categorical field's groups as figures draw them (the
// editor is `js/palette.js`): saved for the project, every figure colored
// by the field uses them (`R/colors.R`); "Only this page" keeps them as the
// plot's own. A group with no color of its own has the default palette's
// (`palette`, mieco's: Okabe-Ito, then "Dark 3" for 9 groups or more).


/** The color a group is drawn in when it has none of its own. */
function paletteOf(f) {
  const own = Array.isArray(f.palette) ? f.palette : [];
  return f.levels.map((_, i) => own[i] || '#999999');
}

/** A field's colors as a figure draws them: its own, else the palette's; by group. */
export function groupColorsOf(f, page = null) {
  const own = f.colors || {}, dflt = paletteOf(f);
  return Object.fromEntries(f.levels.map((level, i) => [level, String((page && page[level]) || own[level] || dflt[i]).slice(0, 7).toLowerCase()]));
}

const hex = c => String(c || '').slice(0, 7).toUpperCase();

/** Which groups share a color with another, by position (marked in the palette dialog). */
export function sharedColors(colors) {
  const seen = new Map();
  colors.forEach((c, i) => { const k = hex(c); seen.set(k, [...(seen.get(k) || []), i]); });
  return colors.map(c => (seen.get(hex(c)) || []).length > 1);
}

/**
 * A palette's colors for `n` groups, in order. A palette with fewer colors
 * than groups starts again from its first (the dialog then marks the
 * groups that share one).
 */
export function paletteFor(colors, n) {
  return Array.from({ length: n }, (_, i) => colors.length ? colors[i % colors.length] : '#999999');
}
