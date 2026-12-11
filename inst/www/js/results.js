// The parts of an analysis page's result that are text: the R code and
// the Methods paragraph. Every part is inserted as text, but for the code,
// which highlight.js escapes.

import { h, copyButton, serverHtml } from './dom.js';
import { copyText } from './actions.js';
import { methodsParts } from './methods.js';

/** A block of highlighted R code, with its Copy button above it on the right. */
export function codeBlock(text) {
  const code = h('code.language-r');
  serverHtml(code, window.hljs.highlight(text, { language: 'r' }).value);
  return h('div.code-block',
    h('div.code-head', copyButton(() => copyText(text, 'Code copied.'), { title: 'Copy the R code' })),
    h('pre', code));
}

/**
 * The Methods paragraph of a result: mieco's text for a manuscript, with
 * the references it cites, and a button that copies both as plain text.
 * The calls it names are shown as code; its citations quietly, each a
 * button that brings its reference into view (`methodsParts()`).
 * @param {{text: string, references: string[]}|undefined} methods  From the server.
 */
export function methodsBlock(methods) {
  if (!methods || !methods.text) return h('p.empty', 'No methods text is available for this result.');
  const refs  = methods.references || [];
  // The plain text writes the calls in backticks, as Markdown writes code.
  const parts0 = methodsParts(methods.text, refs);
  const text   = parts0.map(p => (p.kind === 'code' ? `\`${p.text}\`` : p.text)).join('');
  const plain  = [text, ...(refs.length ? ['', 'References', ...refs] : [])].join('\n');
  const items = refs.map(ref => h('li', { tabindex: -1 }, ref));
  const show  = i => {
    const li = items[i];
    li.scrollIntoView({ block: 'nearest', behavior: 'smooth' });
    li.focus({ preventScroll: true });
    li.classList.remove('shown');
    void li.offsetWidth;
    li.classList.add('shown');
  };
  const parts = parts0.map(p =>
    p.kind === 'code' ? h('code.methods-call', p.text)
    : p.kind === 'cite' && p.ref >= 0 ? h('button.cite', { type: 'button', title: refs[p.ref], onclick: () => show(p.ref) }, p.text)
    : p.kind === 'cite' ? h('span.cite', p.text)
    : p.text);
  return h('div.methods',
    h('div.methods-head', copyButton(() => copyText(plain, 'Methods copied.'), { title: 'Copy the paragraph and its references as plain text' })),
    h('p.methods-text', parts),
    refs.length ? [h('h3', 'References'), h('ol.methods-refs', items)] : null);
}

/** A result table from the server (`{title, columns, rows, n_rows}`) as rows of objects. */
export function tableRows(table) {
  return (table.rows || []).map(row => Object.fromEntries((table.columns || []).map((c, i) => [c || 'row', row[i]])));
}
