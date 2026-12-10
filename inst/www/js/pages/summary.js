// The open project at a glance: what it holds, its data type, roles and
// preparation, saving, links, publishing, and downloads of its data.

import { h, fill, icon, button, serverHtml, download } from '../dom.js';
import { call } from '../api.js';
import { saveProject, publishProject, newShareLink, uploadComponent, copyText, projectUrl, busy, go, confirmDue } from '../actions.js';
import { openRoles } from './confirm.js';
import { openPart } from '../modals.js';
import * as store from '../store.js';

export function show(container) {

  async function exportFile(body) {
    const done = await busy('Preparing the file...', () => call('/api/project/export', body));
    if (done) download(done.download_url);
  }

  function draw() {

    const biom   = store.get('biom');
    const schema = store.get('schema');
    const conf   = store.get('conf');
    const fields = (biom.fields || []).filter(f => f.name !== '.sample');
    const ranks  = (biom.ranks || []).filter(r => r !== '.otu');

    //_________________________________________________________________________
    // Saving and sharing

    const actions = h('div.card-actions',
      biom.is_editor ? button('Save', () => saveProject(), { icon: 'floppy-disk', kind: biom.is_saved ? '' : 'primary' }) : null,
      button('Save a copy', () => saveProject({ copy: true }), { icon: 'copy', kind: !biom.is_editor && !biom.is_saved ? 'primary' : '' }),
      biom.is_editor && !conf.is_guest
        ? button(biom.is_public ? 'Public settings' : 'Publish', publishProject, { icon: 'earth-americas' }) : null);

    const links = [];
    if (biom.is_public)
      links.push(linkRow('Public address', projectUrl(biom.public_key), 'Anyone can open this project here.'));
    if (biom.access_key)
      links.push(linkRow('Share link', projectUrl(biom.access_key),
        'Anyone who has this link can open and download the saved project.',
        biom.is_editor ? button('New link', newShareLink, { icon: 'rotate', title: 'Replace the link; older links stop working' }) : null));

    //_________________________________________________________________________
    // Downloads

    let format = 'json';

    // Some downloads need a package the server may not have. The schema
    // lists the ones it can make.
    const can = what => (schema.exports || []).includes(what);
    const programs = [
      { what: 'qiime2',   label: 'QIIME 2 (zip)' },
      { what: 'mothur',   label: 'mothur (zip)' },
      { what: 'phyloseq', label: 'phyloseq (rds)' }].filter(p => can(p.what));
    let program = programs.length ? programs[0].what : null;

    const downloads = h('div.downloads',
      h('p.hint', 'Downloads are made from the saved project', biom.is_saved ? '.' : ', not from the unsaved changes in your working copy.'),
      can('xlsx') ? h('div.download-row', h('span.download-name', 'Everything, as an Excel workbook'),
        button('Excel', () => exportFile({ what: 'xlsx' }), { icon: 'file-excel' })) : null,
      h('div.download-row', h('span.download-name', 'BIOM file'),
        h('select', { 'aria-label': 'BIOM format', onchange: e => { format = e.target.value; } },
          h('option', { value: 'json' }, 'JSON (BIOM 1.0)'), h('option', { value: 'hdf5' }, 'HDF5 (BIOM 2.1)'), h('option', { value: 'tab' }, 'Tab-separated')),
        button('BIOM', () => exportFile({ what: 'biom', format }), { icon: 'download' })),
      programs.length ? h('div.download-row', h('span.download-name', { title: 'Counts, metadata, taxonomy and tree, as that program reads them' }, 'For another program'),
        h('select', { 'aria-label': 'Program', onchange: e => { program = e.target.value; } },
          programs.map(p => h('option', { value: p.what }, p.label))),
        button('Download', () => exportFile({ what: program }), { icon: 'download' })) : null,
      h('div.download-row', h('span.download-name', 'Sample metadata'),
        button('CSV', () => exportFile({ what: 'metadata' }), { icon: 'download' })),
      h('div.download-row', h('span.download-name', 'Taxonomy'),
        button('CSV', () => exportFile({ what: 'taxonomy' }), { icon: 'download' })),
      biom.tree ? h('div.download-row', h('span.download-name', 'Phylogenetic tree'),
        button('Newick', () => exportFile({ what: 'tree' }), { icon: 'download' })) : null);

    //_________________________________________________________________________

    // The project in numbers. Names and values come from the user's file: text.
    const state = biom.state || {};
    const types = { counts: 'counts', proportions: 'relative abundances', abundances: 'abundances' };
    const tile  = (value, label, title = null) => h('div.tile', { title }, h('strong', value), h('span', label));
    const tiles = h('div.tiles',
      tile(Number(biom.n_samples).toLocaleString(), 'samples'),
      tile(Number(biom.n_features).toLocaleString(), 'features', 'OTUs, ASVs or other features, as uploaded'),
      tile(types[state.data_type] || 'counts', 'in the table', 'The kind of values the table holds. Change it under Roles.'),
      tile(String(fields.length), fields.length === 1 ? 'metadata field' : 'metadata fields'),
      tile(String(ranks.length), ranks.length === 1 ? 'taxonomic rank' : 'taxonomic ranks'),
      tile(biom.tree ? 'Yes' : 'No', 'phylogenetic tree', biom.tree ? null : 'UniFrac and Faith\'s PD need a tree'));

    const chip = (name, note) => h('span.field-chip', { title: `${name} (${note})` }, h('b', name), h('i', note));

    fill(container, h('div.page.summary',

      h('div.summary-head',
        h('h1', biom.title),
        h('div.tags',
          biom.is_public ? h('span.tag', 'public') : h('span.tag', 'private'),
          h('span.tag', biom.is_editor ? 'you can edit' : 'view only'),
          biom.is_saved ? null : h('span.tag.warn', 'unsaved changes')),
        actions),

      biom.is_saved ? null : h('p.warning', icon('triangle-exclamation'),
        ' Your working copy differs from the saved project. Save it, or save a copy, to keep the changes.'),

      tiles,

      // Not sure where to start: a workflow walks through the pages.
      h('div.card.guided-invite',
        h('div', h('h2', icon('route'), ' Guided Analysis'),
          h('p.hint', 'Answer a few questions about your study and go through a complete analysis step by step, keeping the results you want for the report.')),
        button('Guided Analysis', () => go('#/guided'), { icon: 'route', kind: 'primary' })),

      h('div.card.prep-card',
        h('div.card-head',
          h('h2', 'Data type and roles'),
          button(confirmDue(biom) ? 'Check' : 'Change', openRoles, { icon: 'tags', title: 'The kind of values the table holds, and what the metadata columns are' })),
        h('p', icon('filter'), ' ', biom.preparation),
        rolesLine(state.roles || {})),

      h('div.summary-grid',

        h('div.summary-col',
          h('div.card',
            h('div.card-head',
              h('h2', 'Description'),
              biom.is_editor
                ? button('Edit', () => saveProject({ details: true }), { icon: 'pen', title: 'Edit this project\'s title and description' })
                : h('span.hint', { title: 'Save a copy to give it a title and description of your own.' }, 'view only')),
            serverHtml(h('div.description'), biom.description || '<p><em>No description.</em></p>')),

          h('div.card',
            h('div.card-head',
              h('h2', 'Data'),
              h('div.card-actions',
                button('Metadata', () => openPart('metadata'), { icon: 'table', title: 'See and replace the sample metadata' }),
                button('Taxonomy', () => openPart('taxonomy'), { icon: 'sitemap', title: 'See and replace the taxonomy' }),
                button(biom.tree ? 'Replace tree' : 'Add a tree', () => uploadComponent('tree'), { icon: 'upload', title: 'Upload a phylogenetic tree: a Newick file or a QIIME 2 phylogeny artifact (.qza), with a tip for every OTU of this project' }))),
            h('h3', 'Metadata fields'),
            fields.length
              ? h('div.fields', fields.map(f => chip(f.name, f.class === 'numeric' ? 'numeric' : `${f.levels.length} groups`)))
              : h('p.hint', 'This project has no sample metadata.'),
            h('h3', 'Taxonomic ranks'),
            ranks.length
              ? h('div.fields', ranks.map(r => chip(r, `${((biom.taxa || {})[r] || []).length.toLocaleString()} taxa`)))
              : h('p.hint', 'This project has no taxonomy.')),

          links.length ? h('div.card', h('h2', 'Links'), h('div.links', links)) : null),

        h('div.summary-col',
          h('div.card', h('h2', 'Downloads'), downloads)))));
  }

  /** The roles, in a line: "Sample groups: Body Site. Subject: Subject." */
  function rolesLine(roles) {
    const words = { group: 'Sample groups', subject: 'Subject', time: 'Time', batch: 'Batch', control: 'Controls', covariates: 'Covariates' };
    const parts = Object.entries(roles).map(([role, v]) => {
      const what = Array.isArray(v) ? v.join(', ') : (v && typeof v === 'object' ? `${v.column} (${(v.levels || []).join(', ')})` : v);
      return `${words[role] || role}: ${what}.`;
    });
    return h('p.hint', parts.length ? parts.join(' ') : 'No roles are set. Pages that compare groups ask for the column to use.');
  }

  function linkRow(label, url, hint, extra = null) {
    return h('div.link-row',
      h('span.link-label', label),
      h('code', url),
      button('', () => copyText(url, 'Link copied.'), { icon: 'copy', title: 'Copy' }),
      extra,
      h('p.hint', hint));
  }

  draw();
  return { onBiom: draw };
}
