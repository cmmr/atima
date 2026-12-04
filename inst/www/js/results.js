// The parts of an analysis page's result that are text: the R code and
// the Methods paragraph. Every part is inserted as text, but for the code,
// which highlight.js escapes.

import { h, button, serverHtml } from './dom.js';
import { copyText } from './actions.js';

/** A block of highlighted R code with a copy button. */
export function codeBlock(text) {
  const code = h('code.language-r');
  serverHtml(code, window.hljs.highlight(text, { language: 'r' }).value);
  return h('div.code-block',
    button('Copy', () => copyText(text, 'Code copied.'), { icon: 'copy' }),
    h('pre', code));
}

/**
 * The Methods paragraph of a result: mieco's text for a manuscript, with
 * the references it cites, and a button that copies both as plain text.
 * @param {{text: string, references: string[]}|undefined} methods  From the server.
 */
export function methodsBlock(methods) {
  if (!methods || !methods.text) return h('p.empty', 'No methods text is available for this result.');
  const refs  = methods.references || [];
  const plain = [methods.text, ...(refs.length ? ['', 'References', ...refs] : [])].join('\n');
  return h('div.methods',
    h('div.methods-head',
      h('p.hint', 'A paragraph for the methods section of a manuscript: how this was made, with the references it cites. ',
        'Add how the samples were collected and sequenced.'),
      button('Copy', () => copyText(plain, 'Methods copied.'), { icon: 'copy' })),
    h('p.methods-text', methods.text),
    refs.length ? [h('h3', 'References'), h('ul.methods-refs', refs.map(ref => h('li', ref)))] : null);
}

/** A result table from the server (`{title, columns, rows, n_rows}`) as rows of objects. */
export function tableRows(table) {
  return (table.rows || []).map(row => Object.fromEntries((table.columns || []).map((c, i) => [c || 'row', row[i]])));
}
