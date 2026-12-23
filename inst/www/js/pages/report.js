// The project's Report: the results kept from its pages ("Keep for the
// report"), in the order the user chooses, each with a caption and a note;
// one Methods paragraph and one R script for them all; and what else was
// tried (the visit log's entries that were not kept, failures too), which
// can be switched off. The server makes each result again from its kept
// settings (`/api/report/view`) and makes the downloads: a page that stands
// alone, a zip of everything, and a Word document.

import { h, fill, icon, button, downloadButton, download } from '../dom.js';
import { call } from '../api.js';
import { getPref, setPref } from '../prefs.js';
import { notify, showError, spinner, confirm } from '../widgets.js';
import { codeBlock, methodsBlock } from '../results.js';

// Whether the results tried and not kept show: a preference (js/prefs.js).
const TRIED_KEY = 'report_tried';

function readTried() { return getPref(TRIED_KEY, true) !== false; }

function saveTried(on) { setPref(TRIED_KEY, !!on); }

export function show(container) {

  let gone  = false;
  let items = [];
  let tried = readTried();
  let seq   = 0;

  const body = h('div.report-body');

  const triedBox = h('input', { type: 'checkbox', checked: tried, onchange: e => { tried = e.target.checked; saveTried(tried); load(); } });
  const tools = h('div.report-tools',
    h('label.inline.report-tried', { title: 'List the settings that were run on these pages and not kept, failures too' },
      triedBox, 'Include what else was tried'),
    h('span.report-downloads',
      downloadButton(() => save('html'), { format: 'HTML', title: 'The report: one HTML file with the figures in it' }),
      downloadButton(() => save('docx'), { format: 'Word', title: 'The report as a Word document, made by pandoc' }),
      downloadButton(() => save('zip'), { format: 'zip', title: 'Everything: the page, each figure as PNG, SVG and PDF, the tables as CSV, the Methods and one R script' })));

  fill(container, h('div.page.report-page',
    h('div.report-head', h('h1', 'Report'), tools),
    h('p.hint', 'The results kept from the analysis pages, made again from their settings. Put them in order, give each a caption and a note, ',
      'and download the report. It is saved with the project.'),
    body));

  async function save(format) {
    const note = notify('Preparing the report...', 'info', { ms: 0 });
    note.classList.add('working');
    try {
      const resp = await call('/api/report/download', { format, tried });
      download(resp.download_url, resp.filename);
    }
    catch (err) { showError(err); }
    finally { note.remove(); }
  }

  async function load() {
    const mine = ++seq;
    fill(body, spinner('Making the report...'));
    let list, view;
    try {
      list = await call('/api/report/list');
      if (gone || mine !== seq) return;
      items = list.items || [];
      if (!items.length) { drawEmpty(); return; }
      view = await call('/api/report/view', { tried });
    }
    catch (err) {
      if (gone || mine !== seq || err.superseded) return;
      fill(body, h('p.warning', icon('triangle-exclamation'), ' ', err.message));
      return;
    }
    if (gone || mine !== seq) return;
    draw(view);
  }

  function drawEmpty() {
    for (const b of tools.querySelectorAll('.report-downloads button')) b.disabled = true;
    fill(body, h('div.card.report-empty',
      h('p', icon('bookmark'), ' Nothing is kept for the report yet.'),
      h('p.hint', 'On any analysis page, run a result you want to keep and click the bookmark above its figure.')));
  }

  function draw(view) {
    for (const b of tools.querySelectorAll('.report-downloads button')) b.disabled = false;
    const made = view.items || [];

    const cards = made.map((it, i) => {
      const caption = h('input.report-caption', { type: 'text', value: it.caption || '', placeholder: it.label, maxlength: 300,
        'aria-label': `Caption of result ${i + 1}`, onchange: e => update(it.item_id, { caption: e.target.value }) });
      const note = h('textarea.report-note', { rows: 2, maxlength: 5000, placeholder: 'A note for this result (optional)',
        'aria-label': `Note on result ${i + 1}`, onchange: e => update(it.item_id, { note: e.target.value }) }, it.note || '');
      return h('section.card.report-item', { dataset: { item: it.item_id } },
        h('div.report-item-head',
          h('span.report-number', String(i + 1)),
          caption,
          h('span.report-item-tools',
            button('', () => move(i, -1), { icon: 'arrow-up', title: 'Move up', disabled: i === 0 }),
            button('', () => move(i, 1), { icon: 'arrow-down', title: 'Move down', disabled: i === made.length - 1 }),
            button('', () => remove(it), { icon: 'trash', title: 'Take this result out of the report' }))),
        h('p.report-from', h('a', { href: `#/page/${it.page}` }, it.label), ' · ', it.summary || 'the page’s defaults'),
        it.workflow_label ? h('p.report-workflow', icon('route'), ' From ', it.workflow_label) : null,
        it.data_changed ? h('p.report-changed', icon('circle-info'), ' ', it.data_changed) : null,
        it.error
          ? h('p.warning', icon('triangle-exclamation'), ' This result could not be made again: ', it.error)
          : [h('img.report-figure', { src: it.image_url, alt: `${it.caption || it.label}.` }),
             (it.notes || []).length ? h('p.hint.report-said', it.notes.join(' ')) : null,
             (it.warnings || []).length ? h('div.page-warnings', it.warnings.map(w => h('p', icon('triangle-exclamation'), ' ', w))) : null],
        note);
    });

    const triedList = tried && (view.tried || []).length
      ? h('section.card.report-tried-list',
          h('h2', 'What else was tried'),
          h('p.hint', 'Settings run on these pages and not kept, the most recent first.'),
          h('ul', view.tried.map(t => h('li', { class: t.outcome === 'failed' ? 'failed' : '' },
            h('b', t.label), ': ', t.summary || 'the page’s defaults', '. ',
            t.outcome === 'failed' ? h('span.report-failed', `Failed: ${t.message}`) : 'Ran.',
            h('span.hint', ` ${t.last_utc} UTC${t.who ? `, ${t.who}` : ''}${t.n_runs > 1 ? `, ${t.n_runs} runs` : ''}`)))))
      : null;

    // The guided workflows the results were kept from, by name.
    const flows = [...new Set(items.map(it => it.workflow_title).filter(Boolean))];
    const flowLine = flows.length
      ? h('p.report-workflows', icon('route'), ` Results kept while following the guided workflow${flows.length > 1 ? 's' : ''} `,
          flows.map((t, i) => [i ? '; ' : '', h('strong', t)]), '.')
      : null;

    fill(body,
      flowLine,
      cards,
      h('section.card', h('h2', 'Methods'), methodsBlock(view.methods)),
      h('section.card', h('h2', 'R script'),
        h('p.hint', 'One script that makes every result again, in this order.'), codeBlock(view.code || '')),
      triedList);
  }

  async function update(itemId, change) {
    try { await call('/api/report/update', { item_id: itemId, ...change }); }
    catch (err) { showError(err); }
    if ('caption' in change) load();
  }

  async function move(i, by) {
    const ids = items.map(it => it.item_id);
    const j = i + by;
    if (j < 0 || j >= ids.length) return;
    [ids[i], ids[j]] = [ids[j], ids[i]];
    try { await call('/api/report/order', { item_ids: ids }); }
    catch (err) { showError(err); return; }
    load();
  }

  async function remove(it) {
    if (!await confirm('Take this result out?', `"${it.caption || it.label}" leaves the report. Its settings stay in the visit log.`, { ok: 'Take it out', danger: true })) return;
    try { await call('/api/report/remove', { item_id: it.item_id }); }
    catch (err) { showError(err); return; }
    notify('Taken out of the report.');
    load();
  }

  load();

  return {
    onBiom() { if (!gone) load(); },
    destroy() { gone = true; },
  };
}
