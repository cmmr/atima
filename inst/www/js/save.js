// The save button in the top bar, beside the project's title and cog: one
// control in two parts. The left saves the project: its working copy, with
// the changes made since it was saved, becomes the saved project
// (`/api/project/save`, for its editors). Someone who cannot change the
// project saves a copy of their own instead (`saveCopy()`). It is disabled
// when there is nothing to save, enabled when there is, highlighted when
// there is and the user is signed in and an editor of the project, and
// shows a tick for a moment once saved. The menu is always there. The right opens a menu: "Save as"
// (a copy, `saveCopy()`), "Export" (a file of the working copy,
// `openExport()`) and "Report" (the Report window, `openPart('report')`).

import { h, icon, download } from './dom.js';
import { call } from './api.js';
import { dialog, menu } from './widgets.js';
import { saveProject, saveCopy, busy } from './actions.js';
import { openPart } from './modals.js';
import * as store from './store.js';

// When the project was last saved from here, for the tick.
let savedAt = 0;
const TICK_MS = 1600;

/**
 * The save control for the open project.
 * @param {object} biom
 * @param {function} redraw  Draws the top bar again (the tick goes).
 */
export function saveControl(biom, redraw) {

  const unsaved = !biom.is_saved;
  const ticked  = Date.now() - savedAt < TICK_MS;
  // Highlighted for whom saving is the thing to do: a signed-in editor.
  const urgent  = unsaved && biom.is_editor && store.hasAccount();
  const said = ticked ? 'Saved'
    : !unsaved ? 'Saved: nothing to save'
    : biom.is_editor ? 'Save: your working copy has changes that are not saved'
    : 'Save a copy: your working copy has changes, and only this project\'s editors can save it';

  const save = h('button.save-main', {
    type: 'button', class: urgent ? 'unsaved' : null, title: said, 'aria-label': said,
    disabled: !unsaved || ticked,
    onclick: async () => {
      const done = biom.is_editor ? await saveProject() : await saveCopy();
      if (!done) return;
      savedAt = Date.now();
      redraw();
      setTimeout(redraw, TICK_MS + 50);
    } }, icon(ticked ? 'check' : 'floppy-disk'));

  const more = menu({
    face: null, label: 'Save as, export, report', kind: 'save-more',
    items: [
      { label: 'Save as\u2026', icon: 'copy', onclick: () => saveCopy() },
      { label: 'Export\u2026', icon: 'file-export', onclick: () => openExport() },
      { label: 'Report\u2026', icon: 'file-lines', onclick: () => openPart('report') } ] });

  return h('div.save-split', { role: 'group', 'aria-label': 'Save' }, save, more);
}


//_____________________________________________________________________________
// Export

/**
 * What Export offers, by group: each a file of the working copy that the
 * server makes (`/api/project/export`, `what` and `format`), if this
 * server can (`schema.exports`). `needs` names a part the project may not
 * have.
 */
export const EXPORTS = [
  { group: 'The whole project', items: [
    { id: 'biom-hdf5', what: 'biom', format: 'hdf5', label: 'BIOM (HDF5)', note: 'BIOM version 2' },
    { id: 'biom-json', what: 'biom', format: 'json', label: 'BIOM (JSON)', note: 'BIOM version 1' },
    { id: 'biom-tab',  what: 'biom', format: 'tab',  label: 'BIOM (tab-separated)', note: 'a table of counts with the taxonomy' },
    { id: 'xlsx',      what: 'xlsx',   label: 'Excel workbook', note: 'counts, rarefied counts, metadata and taxonomy' },
    { id: 'qiime2',    what: 'qiime2', label: 'QIIME 2', note: 'a zip of the files it imports' },
    { id: 'mothur',    what: 'mothur', label: 'mothur', note: 'a zip of the files it reads' } ] },
  { group: 'One part', items: [
    { id: 'counts',   what: 'counts',   label: 'Counts', note: 'tab-separated, a feature to a row' },
    { id: 'metadata', what: 'metadata', format: 'tab', label: 'Sample metadata', note: 'tab-separated', needs: 'metadata' },
    { id: 'taxonomy', what: 'taxonomy', format: 'tab', label: 'Taxonomy', note: 'tab-separated', needs: 'taxonomy' },
    { id: 'tree',     what: 'tree',     label: 'Phylogenetic tree', note: 'Newick', needs: 'tree' } ] },
  { group: 'For R', items: [
    { id: 'phyloseq', what: 'phyloseq', label: 'phyloseq', note: '.rds' },
    { id: 'se',       what: 'se',       label: 'SummarizedExperiment', note: '.rds' },
    { id: 'tse',      what: 'tse',      label: 'TreeSummarizedExperiment', note: '.rds' } ] } ];

/** Why the project cannot be exported as `item`, or null when it can. */
export function exportMissing(item, biom) {
  if (item.needs === 'metadata' && !(biom.fields || []).some(f => f.name !== '.sample')) return 'This project has no sample metadata.';
  if (item.needs === 'taxonomy' && !(biom.ranks || []).some(r => r !== '.otu')) return 'This project has no taxonomy.';
  if (item.needs === 'tree' && !biom.tree) return 'This project has no phylogenetic tree.';
  return null;
}

const EXPORT_KEY = 'atima.export';

/**
 * The Export window: one file of the working copy, unsaved changes and
 * all, chosen from what this server makes; those the project lacks a part
 * for are shown, disabled, with why.
 */
export async function openExport() {

  const biom   = store.get('biom');
  const can    = new Set(((store.get('schema') || {}).exports || []).map(String));
  const groups = EXPORTS.map(g => ({ ...g, items: g.items.filter(it => can.has(it.what)) })).filter(g => g.items.length);
  let   chosen = null;
  try { chosen = window.localStorage.getItem(EXPORT_KEY); } catch { /* none */ }
  const usable = groups.flatMap(g => g.items).filter(it => !exportMissing(it, biom));
  if (!usable.some(it => it.id === chosen)) chosen = (usable[0] || {}).id || null;

  const name = 'export-choice';
  const body = h('div.export-dialog',
    h('p.hint', 'A file of the project as it is here, unsaved changes and all.'),
    groups.map(g => h('fieldset.export-group',
      h('legend', g.group),
      g.items.map(it => {
        const why = exportMissing(it, biom);
        return h('label.choice.export-choice', { class: why ? 'disabled' : null, title: why },
          h('input', { type: 'radio', name, value: it.id, checked: it.id === chosen, disabled: !!why,
            onchange: () => { chosen = it.id; } }),
          h('span.export-label', it.label),
          h('span.export-note', why || it.note));
      }))));

  const ok = await dialog({
    title: 'Export', wide: true, body,
    buttons: [{ label: 'Cancel', value: false }, { label: 'Export', value: true, kind: 'primary',
      validate: () => (chosen ? null : 'Choose what to export.') }] });
  if (!ok || !chosen) return;

  try { window.localStorage.setItem(EXPORT_KEY, chosen); } catch { /* not remembered */ }
  const it   = groups.flatMap(g => g.items).find(x => x.id === chosen);
  const args = { what: it.what, source: 'copy', ...(it.format ? { format: it.format } : {}) };
  const done = await busy('Preparing the file...', () => call('/api/project/export', args));
  if (done) download(done.download_url);
}
