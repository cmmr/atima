// The Methods paragraph in parts, for showing it: plain text, the calls
// it names (`hill_extrapolation(q = c(0, 1, 2))`, shown as code), and its
// citations ("Chao et al. 2014", shown quietly, each tied to its entry in
// the list of references). It is pure (no page, no imports), so the tests
// can run it; `results.js` draws it. The server marks up the Report's copy
// the same way (`methods_html()` in R/methods-text.R).

// A name followed at once by "(": a call, when its parentheses close.
const CALL = /[A-Za-z_.][A-Za-z0-9_.]*\(/g;

// A citation, between "(" or "; " and ")" or ";": names (capitalised),
// maybe "et al." or "& <name>", then a year with its letter.
const CITE = /(\(|; )((?:[A-Z][A-Za-z\u00C0-\u024F'\u2019-]*)(?: [A-Z][A-Za-z\u00C0-\u024F'\u2019-]*)*(?: et al\.)?(?: (?:&|and) [A-Z][A-Za-z\u00C0-\u024F'\u2019-]*)?) ((?:1[5-9]|20)\d\d[a-z]?)(?=\)|;)/g;

/** Where the parenthesis opened at `open` closes, quotes skipped; -1 if it does not. */
function closing(text, open) {
  let depth = 0, quote = null;
  for (let i = open; i < text.length; i++) {
    const c = text[i];
    if (quote) { if (c === quote) quote = null; continue; }
    if (c === "'" || c === '"') quote = c;
    else if (c === '(') depth++;
    else if (c === ')' && --depth === 0) return i;
  }
  return -1;
}

/**
 * The reference a citation names: the first whose authors start with the
 * citation's first name and whose year is the citation's. -1 if none.
 * @param {string} names  "Chao et al.", "Bray & Curtis", "R Core Team".
 */
export function citedRef(names, year, refs) {
  const first = names.split(/ et al\.| & | and /)[0];
  return (refs || []).findIndex(r => String(r).startsWith(first) && String(r).includes(`(${year})`));
}

/**
 * The paragraph's parts, in order: `{kind: 'text'|'code'|'cite', text}`,
 * a citation with `ref`, the index of its reference (-1 if none). The
 * parts' texts joined are the paragraph as it was.
 * @param {string} text
 * @param {string[]} refs  The references, as the list shows them.
 */
export function methodsParts(text, refs = []) {
  const out  = [];
  // The citations in a stretch of text between calls.
  const said = s => {
    if (!s) return;
    let at = 0;
    for (const m of s.matchAll(CITE)) {
      const start = m.index + m[1].length;
      if (start > at) out.push({ kind: 'text', text: s.slice(at, start) });
      out.push({ kind: 'cite', text: `${m[2]} ${m[3]}`, ref: citedRef(m[2], m[3], refs) });
      at = start + m[2].length + 1 + m[3].length;
    }
    if (at < s.length) out.push({ kind: 'text', text: s.slice(at) });
  };

  text = String(text || '');
  let at = 0;
  for (const m of text.matchAll(CALL)) {
    if (m.index < at) continue;
    // A name inside a word is no call's; nor is one without a small letter.
    if (m.index > 0 && /[A-Za-z0-9_.]/.test(text[m.index - 1])) continue;
    if (!/[a-z]/.test(m[0])) continue;
    const end = closing(text, m.index + m[0].length - 1);
    if (end < 0) continue;
    said(text.slice(at, m.index));
    out.push({ kind: 'code', text: text.slice(m.index, end + 1) });
    at = end + 1;
  }
  said(text.slice(at));
  return out;
}
