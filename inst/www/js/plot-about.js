// What a figure is for and how to read it, above the figure: the page's
// description of the plot (`R/plot-descriptions.R`) with the choices on
// screen put in. It is one line by default, cut with an ellipsis and
// followed by "more...", which shows it all, followed by "less". How much
// shows is the user's choice, kept in this browser for every page. The parts here are pure (no
// page, no imports), so the tests can run them; `pages/analysis.js` draws it.

/** Where the browser keeps how much of the description shows. */
export const ABOUT_KEY = 'plot_about';

/**
 * How much shows: 1, one line (the default); 2, all of it. (A 0 kept from
 * when the text could be folded away to nothing is one line now.)
 */
export function aboutState(stored) {
  const n = Number(stored);
  return stored !== null && stored !== undefined && n === 2 ? 2 : 1;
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

/** A part's condition: `name=value` or `name!=value`, several joined by `&`, before a question mark. */
const WHEN = /^((?:[A-Za-z_]\w*!?=[^?&=\s]*&?)+)\?/;

/**
 * The description with the choices put in. `{name}` is a control's value
 * (`value(name)`, null for none); a part in `[...]` is left out whole when
 * a value it names has none, or when its condition does not hold
 * (`[layout=proportional? ...]`). Spaces and punctuation are tidied where a part
 * was left out.
 * @param {string} text
 * @param {function} value  A value by name: words, a list of them, or null.
 * @param {function} [raw]  The value a control sends, by name, for the conditions.
 */
export function fillDescription(text, value, raw = () => null) {
  const get = name => { try { return word(value(name)); } catch { return null; } };
  const met = one => { const [, name, not, v] = one.match(/^(\w+)(!?)=(.*)$/); return (String(raw(name)) === v) === !not; };
  let out = String(text || '').replace(/\[([^[\]]*)\]/g, (_, whole) => {
    const when = whole.match(WHEN);
    if (when && !when[1].split('&').every(met)) return '';
    const part  = when ? whole.slice(when[0].length) : whole;
    const names = [...part.matchAll(NAME)].map(m => m[1]);
    if (names.some(n => get(n) === null)) return '';
    return part.replace(NAME, (__, n) => get(n));
  });
  out = out.replace(NAME, (_, n) => get(n) ?? '');
  return out.replace(/\(\s*\)/g, '').replace(/\s+/g, ' ').replace(/\s+([,.;:)])/g, '$1').replace(/\(\s+/g, '(').replace(/,\s*,/g, ',').trim();
}
