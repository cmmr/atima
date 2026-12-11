// The open project's settings, in one window over the page (`openPart(
// 'settings')` in `js/modals.js`), which the project's title and its cog
// in the top bar open: a tab each for its Description (the title and the
// description), Counts (what the values are, rarefying), Metadata,
// Taxonomy, Tree, Roles and Sharing. Each tab is
// drawn the first time it is chosen, and kept while the window is open, so
// that what is typed in one is still there after a look at another.
//
// Every tab applies a change at once, and has no Save button:
//   Description  the title and the description, in the working copy
//                (`/api/project/details`), for an editor only; the header's
//                Save writes them into the project.
//   Counts       the data type, rarefying, in the working copy.
//   Metadata, Taxonomy, Tree
//                a column's class, the order and colors of groups, a
//                replacement file, in the working copy.
//   Roles        the roles, in the working copy (`/api/project/state`); a
//                project never confirmed takes the guesses shown when the
//                window closes.
//   Sharing      access, publishing, the link, on the server.
// The page behind follows once, when the window closes (js/main.js).

import { h, fill, icon, newId, serverHtml, debounce } from './dom.js';
import { call } from './api.js';
import { showError } from './widgets.js';
import { descriptionEditor, confirmDue } from './actions.js';
import { inTurn, saveState, savedNote, messageOf } from './autosave.js';
import { rolesEditor } from './pages/confirm.js';
import { roleChoice, setRoleChoice, ROLE_CHOICES } from './roles.js';
import * as datatable from './pages/datatable.js';
import * as tree      from './pages/tree.js';
import * as sharing   from './pages/sharing.js';
import { countsTab } from './counts.js';
import * as store from './store.js';

/** The tabs, in order. */
export const SETTINGS_TABS = [
  { id: 'description', label: 'Description', icon: 'align-left' },
  { id: 'counts',      label: 'Counts',      icon: 'hashtag' },
  { id: 'metadata',    label: 'Metadata',    icon: 'table' },
  { id: 'taxonomy',    label: 'Taxonomy',    icon: 'sitemap' },
  { id: 'tree',        label: 'Tree',        icon: 'code-branch' },
  { id: 'roles',       label: 'Roles',       icon: 'tags' },
  { id: 'sharing',     label: 'Sharing',     icon: 'share-nodes' } ];

/**
 * Is there a Sharing tab? On a server with accounts, always (the people
 * who have the project, its link; or signing in). Without accounts there
 * is nothing to share but a public project's address: the tab is there
 * only for a public project.
 */
export function hasSharing(biom) {
  return store.hasAccounts() || !!(biom && biom.is_public);
}

/**
 * Draw the settings in `container` (the window's body), on `tab`.
 * @return {{showTab(id), canClose(), onBiom(biom, before), destroy()}}
 */
export function show(container, { tab = 'description' } = {}) {

  const bar    = h('div.tabs.settings-tabs', { role: 'tablist', 'aria-label': 'Project settings' });
  const panes  = h('div.settings-panes');
  const built  = {};      // id: {pane, api}
  let   now    = null;

  fill(container, h('div.settings', bar, panes));

  const tabs = () => SETTINGS_TABS.filter(t => t.id !== 'sharing' || hasSharing(store.get('biom')));

  function drawBar() {
    fill(bar, tabs().map(t => h('button', {
      type: 'button', role: 'tab', id: `settings-tab-${t.id}`, 'aria-controls': `settings-pane-${t.id}`,
      'aria-selected': String(t.id === now), tabindex: t.id === now ? 0 : -1,
      onclick: () => showTab(t.id),
      onkeydown: e => {
        const all = tabs(), at = all.findIndex(x => x.id === t.id);
        const to = e.key === 'ArrowRight' ? all[(at + 1) % all.length] : e.key === 'ArrowLeft' ? all[(at - 1 + all.length) % all.length]
          : e.key === 'Home' ? all[0] : e.key === 'End' ? all[all.length - 1] : null;
        if (!to) return;
        e.preventDefault();
        showTab(to.id);
        bar.querySelector(`#settings-tab-${to.id}`).focus();
      } }, icon(t.icon), h('span', t.label))));
  }

  /** Show a tab, drawing it the first time. */
  function showTab(id) {
    if (!tabs().some(t => t.id === id)) id = 'description';
    now = id;
    if (!built[id]) {
      const pane = h('div.settings-pane', { id: `settings-pane-${id}`, role: 'tabpanel', 'aria-labelledby': `settings-tab-${id}`, class: `settings-${id}` });
      panes.append(pane);
      let api = {};
      try { api = draw(id, pane) || {}; }
      catch (err) { fill(pane, h('p.empty', 'This could not be shown.')); showError(err); }
      built[id] = { pane, api };
    }
    for (const [key, b] of Object.entries(built)) b.pane.hidden = key !== id;
    drawBar();
  }

  function draw(id, pane) {
    if (id === 'description') return descriptionTab(pane);
    if (id === 'counts') return countsTab(pane);
    if (id === 'metadata' || id === 'taxonomy') return datatable.show(pane, id);
    if (id === 'tree') return tree.show(pane);
    if (id === 'roles') return rolesTab(pane);
    if (id === 'sharing') return sharing.show(pane);
    return null;
  }

  showTab(tab);

  return {
    showTab,
    onBiom(biom, before) {
      drawBar();
      for (const b of Object.values(built)) if (b.api.onBiom) b.api.onBiom(biom, before);
      if (!tabs().some(t => t.id === now)) showTab('description');
    },
    destroy() { for (const b of Object.values(built)) if (b.api.destroy) b.api.destroy(); },
  };
}


//_____________________________________________________________________________
// Description: the title and the description

function descriptionTab(pane) {

  let typing = false;

  function drawIt() {
    const biom = store.get('biom');
    if (!biom.is_editor) {
      fill(pane, h('div.page.narrow.settings-page',
        h('h2.settings-title', biom.title),
        serverHtml(h('div.description'), biom.description || '<p><em>No description.</em></p>'),
        h('p.hint', 'Only its editors can change these. Save as (the arrow beside the save button) makes a copy of your own.')));
      return;
    }
    const id    = newId('title');
    const title = h('input', { id, type: 'text', maxLength: 100, value: biom.title });
    const desc  = descriptionEditor(biom.description);
    const titleNote = savedNote(), descNote = savedNote();
    let titleNow = biom.title, descNow = desc.html();

    // Applied after a pause in the typing, or on leaving the field; an
    // empty or short title is refused and the old one comes back on leaving.
    const applyTitle = async leaving => {
      const t = title.value.trim();
      if (t === titleNow) { if (leaving) title.value = titleNow; return; }
      if (t.length < 3) {
        titleNote.failed('At least 3 characters');
        if (leaving) { title.value = titleNow; setTimeout(() => titleNote.clear(), 2500); }
        return;
      }
      try { await inTurn(() => call('/api/project/details', { title: t })); titleNow = t; titleNote.saved(); }
      catch (err) { titleNote.failed(messageOf(err)); }
    };
    const applyDesc = async () => {
      const d = desc.html();
      if (d === descNow) return;
      try { await inTurn(() => call('/api/project/details', { description: d })); descNow = d; descNote.saved(); }
      catch (err) { descNote.failed(messageOf(err)); }
    };
    const titleLater = debounce(() => applyTitle(false), 800);
    const descLater  = debounce(applyDesc, 800);
    title.addEventListener('input', () => { typing = true; titleNote.clear(); titleLater(); });
    title.addEventListener('blur', () => { typing = false; applyTitle(true); });
    title.addEventListener('keydown', e => { if (e.key === 'Enter') { e.preventDefault(); applyTitle(true); } });
    desc.el.addEventListener('input', () => { typing = true; descLater(); });
    desc.el.addEventListener('focusout', e => { if (!desc.el.contains(e.relatedTarget)) { typing = false; applyDesc(); } });

    fill(pane, h('div.page.narrow.settings-page',
      h('div.label-line', h('label', { for: id }, 'Title'), titleNote), title,
      h('div.label-line', h('label', 'Description'), descNote), desc.el));
  }

  drawIt();

  return {
    // Another project, or this one saved: drawn again, unless the user is typing.
    onBiom(biom, before) {
      if (typing && before && biom.node_id === before.node_id) return;
      drawIt();
    },
  };
}


//_____________________________________________________________________________
// Roles: the roles of the metadata columns, and what a page does with a
// column chosen there for a role

function rolesTab(pane) {

  let ed = null;

  function drawIt() {
    const biom = store.get('biom');
    // Each change applies at once; a role with values to choose waits for them.
    ed = rolesEditor(biom, { onchange: (role, note) => apply(note) });
    const askId = newId('role-ask');
    const askNote = savedNote();
    const ask = h('div.role-ask',
      h('label', { for: askId, title: 'When you choose another column for a role on a page' }, 'A column chosen on a page'),
      h('select', { id: askId, onchange: e => { setRoleChoice(e.target.value); askNote.saved(); } },
        ROLE_CHOICES.map(c => h('option', { value: c.id, selected: c.id === roleChoice() }, c.label))),
      askNote);
    fill(pane, h('div.page.settings-page.confirm.roles-dialog',
      ed.fresh ? h('p.notice-line', icon('circle-info'), ' ', 'Guessed from the columns: change any that are wrong.') : null,
      ed.rolesSection, ask));
  }

  async function apply(note) {
    note.textContent = '';
    const problem = ed.problem();
    if (problem) { fill(note, ' \u00b7 ', h('span.autosave-note', 'Choose the values')); return; }
    const mark = savedNote();
    fill(note, ' ', mark);
    try {
      await saveState(state => ({ ...state, confirmed: true, roles: ed.stateFor(true).roles }));
      mark.saved();
    }
    catch (err) {
      // Refused: back to the roles in force, with what was wrong.
      showError(err);
      drawIt();
    }
  }

  drawIt();

  return {
    // The roles changed elsewhere, a column changed, or another project:
    // drawn again, unless the user is in the middle of choosing.
    onBiom(biom, before) {
      const same = before && biom.node_id === before.node_id;
      if (same && pane.contains(document.activeElement)) return;
      // What this tab applied: the rows stay, with their ticks.
      const cols = b => JSON.stringify((b.fields || []).map(f => [f.name, f.class, f.levels]));
      if (same && ed && JSON.stringify((biom.state || {}).roles || {}) === JSON.stringify(ed.stateFor(true).roles) && cols(biom) === cols(before)) return;
      drawIt();
    },
    // A project never confirmed takes the roles shown (the guesses) when the
    // settings close, as Save did: what was shown is what is in force.
    destroy() {
      const biom = store.get('biom');
      if (ed && ed.fresh && biom && confirmDue(biom))
        saveState(state => ({ ...state, confirmed: true, roles: ed.problem() ? {} : ed.stateFor(true).roles })).catch(() => {});
    },
  };
}
