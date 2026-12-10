// The open project in brief: its title, which an editor changes here, its
// description, its public address and its BIOM file. What else there is to
// do with a project has its own place: the metadata, taxonomy and tree
// under their buttons beside this one, saving in the bar's "unsaved" tag,
// a copy of it in the Projects, publishing and the share link under
// Sharing, the data type and roles under Roles.

import { h, fill, icon, button, serverHtml, download, newId } from '../dom.js';
import { call } from '../api.js';
import { notify } from '../widgets.js';
import { saveProject, copyText, projectUrl, busy } from '../actions.js';
import * as store from '../store.js';

/**
 * Give the open project another title. Its node in the tree is renamed,
 * which changes the saved project's title and nothing else: unsaved
 * changes in the working copy stay unsaved. Everything that shows the
 * title follows the project (`store`).
 * @return {Promise<boolean>} whether it was renamed.
 */
export async function renameProject(title) {
  const biom = store.get('biom');
  const done = await busy('Renaming...', () => call('/api/tree/rename', { node_id: biom.node_id, text: title }));
  if (!done) return false;
  const tree = store.get('tree');
  store.set('tree', { ...tree, private: tree.private.map(n => (n.id === biom.node_id ? { ...n, text: title } : n)) });
  store.set('biom', { ...store.get('biom'), title: done.title || title });
  notify('Renamed.', 'ok');
  return true;
}

export function show(container) {

  let format = 'json';

  async function exportBiom() {
    const done = await busy('Preparing the file...', () => call('/api/project/export', { what: 'biom', format }));
    if (done) download(done.download_url);
  }

  function draw() {

    const biom = store.get('biom');
    // The project's own node (`P...`), which its editors can rename.
    const mine = biom.is_editor && String(biom.node_id).startsWith('P');

    //_________________________________________________________________________
    // The title

    const id    = newId('title');
    const input = h('input', { id, type: 'text', maxLength: 100, value: biom.title, autocomplete: 'off' });
    const save  = button('Save', async () => {
      const title = input.value.trim();
      if (title.length < 3) { notify('The title needs at least 3 characters.', 'error'); return; }
      if (title === biom.title) return;
      save.disabled = true;
      if (!(await renameProject(title))) save.disabled = false;
    }, { icon: 'check', kind: 'primary', title: 'Save the new title' });
    save.disabled = true;
    input.addEventListener('input', () => { save.disabled = input.value.trim() === biom.title; });
    input.addEventListener('keydown', e => { if (e.key === 'Enter') { e.preventDefault(); save.click(); } });

    const titleCard = h('div.card',
      h('h2', 'Title'),
      mine
        ? h('div.summary-title', h('label.sr-only', { for: id }, 'Title'), input, save)
        : [h('p.summary-title-text', biom.title),
           h('p.hint', 'Only its editors can change this project\'s title. Save a copy (under Projects) to have one of your own.')]);

    //_________________________________________________________________________

    fill(container, h('div.page.summary',

      titleCard,

      h('div.card',
        h('div.card-head',
          h('h2', 'Description'),
          biom.is_editor
            ? button('Edit', () => saveProject({ details: true }), { icon: 'pen', title: 'Edit this project\'s title and description' })
            : h('span.hint', { title: 'Save a copy to give it a description of your own.' }, 'view only')),
        serverHtml(h('div.description'), biom.description || '<p><em>No description.</em></p>')),

      biom.is_public ? h('div.card',
        h('h2', 'Public address'),
        h('div.link-row',
          h('code', projectUrl(biom.public_key)),
          button('', () => copyText(projectUrl(biom.public_key), 'Link copied.'), { icon: 'copy', title: 'Copy' }),
          h('p.hint', 'Anyone can open this project here.'))) : null,

      h('div.card',
        h('h2', 'BIOM file'),
        h('p.hint', 'Everything in the project, in one file: the counts, the sample metadata, the taxonomy and the tree. ',
          'It is made from the saved project', biom.is_saved ? '.' : ', not from the unsaved changes in your working copy.'),
        h('div.download-row',
          h('select', { 'aria-label': 'BIOM format', onchange: e => { format = e.target.value; } },
            h('option', { value: 'json' }, 'JSON (BIOM 1.0)'), h('option', { value: 'hdf5' }, 'HDF5 (BIOM 2.1)'), h('option', { value: 'tab' }, 'Tab-separated')),
          button('Download', exportBiom, { icon: 'download' })))));
  }

  draw();
  return { onBiom: draw };
}
