// What a figure is for and how to read it, above the figure: the page's
// description of the plot (`R/plot-descriptions.R`) with the choices on
// screen put in. It is one line by default, cut with an ellipsis; its "^"
// shows it all, its "v" folds it away to nothing but the "^", as the bar
// of recent pages under the page does. How much shows is the user's
// choice, kept in this browser for every page. The parts here are pure (no
// page, no imports), so the tests can run them; `pages/analysis.js` draws it.

/** Where the browser keeps how much of the description shows. */
export const ABOUT_KEY = 'atima.plotAbout';

/** How much shows: 0, only the "^"; 1, one line (the default); 2, all of it. */
export function aboutState(stored) {
  const n = Number(stored);
  return stored !== null && stored !== undefined && Number.isInteger(n) && n >= 0 && n <= 2 ? n : 1;
}

/** A value for the text: words, or null for none (nothing, an empty list, "undefined"). */
function word(v) {
  if (v === null || v === undefined || typeof v === 'boolean') return null;
  if (Array.isArray(v)) { const all = v.map(word).filter(Boolean); return all.length ? all.join(' and ') : null; }
  if (typeof v === 'number') return Number.isFinite(v) ? String(v) : null;
  const s = String(v).trim();
  return s && s !== 'undefined' && s !== 'null' && s !== 'NaN' ? s : null;
}

const NAME = /\{([.A-Za-z_][.\w]*)\}/g;

/**
 * The description with the choices put in. `{name}` is a control's value
 * (`value(name)`, null for none); a part in `[...]` is left out whole when
 * a value it names has none. Spaces and punctuation are tidied where a part
 * was left out.
 * @param {string} text
 * @param {function} value  A value by name: words, a list of them, or null.
 */
export function fillDescription(text, value) {
  const get = name => { try { return word(value(name)); } catch { return null; } };
  let out = String(text || '').replace(/\[([^[\]]*)\]/g, (_, part) => {
    const names = [...part.matchAll(NAME)].map(m => m[1]);
    if (names.some(n => get(n) === null)) return '';
    return part.replace(NAME, (__, n) => get(n));
  });
  out = out.replace(NAME, (_, n) => get(n) ?? '');
  return out.replace(/\(\s*\)/g, '').replace(/\s+/g, ' ').replace(/\s+([,.;:)])/g, '$1').replace(/\(\s+/g, '(').replace(/,\s*,/g, ',').trim();
}
