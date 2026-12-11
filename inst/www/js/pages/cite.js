// How to cite: the wording for ATIMA and for mieco, with the versions this
// server runs, ready to copy. The methods text beside a result cites ATIMA
// in the same words (`atima_reference()`, R/methods-text.R).

import { h, fill, copyButton } from '../dom.js';
import { copyText } from '../actions.js';

const SITES = {
  atima: 'https://github.com/cmmr/atima',
  mieco: 'https://github.com/cmmr/mieco',
};

function reference(text) {
  return h('div.reference', h('p', text), copyButton(() => copyText(text, 'Citation copied.'), { title: 'Copy the citation' }));
}

export function show(container) {

  // The page's shell carries the versions (`index.html`).
  const { atima = '', mieco = '' } = (document.querySelector('.nav-foot') || { dataset: {} }).dataset;
  const year = new Date().getFullYear();

  fill(container, h('div.page.narrow.terms',

    h('h1', 'How to cite'),

    h('p', 'If ATIMA helped with work you publish, please cite it and mieco, the R package that does its calculations. ',
      'Citations are how the use of research software is counted, and what keeps it maintained.'),

    h('section.card',
      h('h2', 'ATIMA'),
      reference(`Smith DP (${year}). ATIMA: Agile Toolkit for Incisive Microbial Analyses. Version ${atima}. ${SITES.atima}`)),

    h('section.card',
      h('h2', 'mieco'),
      reference(`Smith DP (${year}). mieco: Parallel and Memory-Efficient Microbial Ecology Analysis. R package version ${mieco}. ${SITES.mieco}`)),

    h('section.card',
      h('h2', 'In your methods'),
      h('p', `Name the versions you used: ATIMA ${atima} with mieco ${mieco}. `,
        'The "Methods" tab of every analysis page has a paragraph to start from: which samples were kept, how they were rarefied, the methods and tests, the software versions, and the references for the published methods it rests on. ',
        'The "R code" tab has the mieco code that reproduces the result.'))));

  return { onBiom() {} };
}
