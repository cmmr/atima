// A new project from the user's files, step by step, in a window over the
// page (REVAMP.md, "Upload"): the counts, then the sample metadata, the
// taxonomy and a tree if the user has them, the project's name, the kind
// of values the table holds, and the rarefying depth and the roles of the
// metadata columns; then the project is made and opens.
//
// The server reads the files as soon as they are chosen, so that the
// later steps can say what it found: "Next" on the first step uploads the
// counts (`/api/project/upload`), which makes the project and opens it in
// this tab; the first step takes one file, which may hold the metadata,
// taxonomy and tree as well. The second says which of those the project
// has, and from where (`partStatus()`, js/upload-parts.js), and uploads a
// file the moment it is chosen into the working copy
// (`/api/project/upload_component`). What a file was refused for is
// shown on the step that sent it, in the server's words. Going back and
// forth sends nothing again; a file changed or taken away makes the
// project again from the counts, so that nothing of the old file stays.
// "Create project" stores the choices (`/api/project/state`) and saves the
// working copy under its name (`/api/project/save`).
//
// Until then the page behind does not follow the new project (main.js
// holds it while `wizard` is set). Cancelling opens the project that was
// open before, from where it was last saved, and gives up the new one
// (`/api/tree/leave`): a project nobody has is erased (R/cleanup.R).

import { h, fill, icon, button, newId, debounce } from './dom.js';
import { call, startSession } from './api.js';
import { modal, dialog, notify, showError, errorText } from './widgets.js';
import { chooseFile, uploadHelp, sizeProblem, refusalLines, go, landing } from './actions.js';
import { TYPES, rolesEditor } from './pages/confirm.js';
import { depthControl } from './preparation.js';
import { ROLES } from './roles.js';
import { partStatus, partsPresent, statusLine } from './upload-parts.js';
import * as store from './store.js';

const STEPS = [
  { id: 'file',  label: 'Counts' },
  { id: 'more',  label: 'More files' },
  { id: 'name',  label: 'Name' },
  { id: 'type',  label: 'Values' },
  { id: 'prep',  label: 'Depth and roles' },
  { id: 'done',  label: 'Finish' } ];

// The files that can come with the counts, in the order they are sent:
// the taxonomy and the tree name the features the counts have, and the
// metadata the samples.
// `help` is the button's tooltip: what such a file is.
const PARTS = [
  { id: 'metadata', label: 'Sample metadata', template: 'metadata-template.csv',
    help: 'A table with the sample names in the first column, as CSV or tab-separated text. Samples it does not list leave the project.' },
  { id: 'taxonomy', label: 'Taxonomy',
    help: 'A table with the feature (OTU) names in the first column and a column for each rank, or one column of lineages ("Bacteria; Firmicutes; ..."). Features it does not list leave the project.' },
  { id: 'tree', label: 'Phylogenetic tree',
    help: 'A Newick file with a tip for every feature.' } ];

// Said when several files are dropped or chosen on the first step.
const ONE_FILE = 'Choose one file here: the counts. Add the sample metadata, the taxonomy or a tree on the next step.';

const size = bytes => (bytes < 1024 * 1024 ? `${Math.max(1, Math.round(bytes / 1024)).toLocaleString()} KB`
  : `${(bytes / 1024 / 1024).toFixed(1)} MB`);

let opened = null;   // the wizard on screen, if any

/**
 * Open the steps; with a file (one dropped on the page), that file is the
 * counts. Several files dropped are none: the first step says to choose
 * one. Only one wizard at a time: a second call brings the first to the
 * front.
 */
export function openUpload(file = null) {
  const files = file instanceof File ? [file] : file && typeof file.length === 'number' ? [...file] : [];
  if (opened) { opened.chooseFiles(files); return; }
  try { opened = wizard(files.length === 1 ? files[0] : null, files.length > 1); }
  catch (err) { opened = null; store.set('wizard', false); throw err; }
}


function wizard(firstFile, several = false) {

  const before  = store.get('biom');
  const backTo  = before ? before.node_id : null;   // the project to go back to on Cancel

  let at       = 0;                                   // the step on screen
  let working  = null;                                // what the server is doing, in words
  let made     = null;                                // the node of the project these steps made
  const chosen  = { counts: firstFile, metadata: null, taxonomy: null, tree: null };
  const applied = { counts: null, metadata: null, taxonomy: null, tree: null };   // the File each is the project's from
  const notes   = { counts: [], metadata: [], taxonomy: [], tree: [] };
  const problem = { file: several ? { title: 'One file at a time', lines: [ONE_FILE] } : null, more: null };   // {title, lines, id, err} of a refused file
  let fromFile = {};                                // what the counts file holds besides the counts (`partsPresent()`)
  let version  = 0;                                 // goes up when the project's data changes

  let name = '', named = false;                       // the name, and whether the user typed it
  let type = 'auto';                                  // the kind of values; 'auto' is what was detected
  let roles = null, rolesFor = -1;                    // the roles editor, and the version it was made for
  let depth = null, depthFor = '';                    // the depth control, and what it was made for

  // The page behind stays as it is until the steps end (main.js).
  store.set('wizard', true);

  const m = modal({ title: 'New project', size: 'medium', className: 'upload-wizard', canClose: () => { cancel(); return false; } });

  const stepper = h('ol.wizard-steps');
  const status  = h('div.wizard-status', { role: 'status', 'aria-live': 'polite' });
  const content = h('div.wizard-content');
  fill(m.body, stepper, content, status);

  const cancelBtn = button('Cancel', () => cancel(), { title: 'Stop, and keep nothing of these files' });
  const backBtn   = button('Back', () => show(at - 1), { icon: 'arrow-left' });
  const nextBtn   = button('Next', () => next(), { kind: 'primary' });
  m.foot.hidden = false;
  fill(m.foot, cancelBtn, h('span.wizard-gap'), backBtn, nextBtn);

  // A file dropped on the steps is the counts, on the first step; it
  // never reaches the page behind, which would take it for an upload.
  m.el.addEventListener('dragover', e => { e.preventDefault(); e.stopPropagation(); });
  m.el.addEventListener('drop', e => {
    e.preventDefault(); e.stopPropagation();
    if (STEPS[at].id === 'file' && !working && e.dataTransfer) chooseFiles([...e.dataTransfer.files]);
  });

  //___________________________________________________________________________
  // Drawing

  function drawStepper() {
    fill(stepper, STEPS.map((s, i) => {
      const done = i < at;
      const inner = [h('span.wizard-num', done ? icon('check') : String(i + 1)), h('span.wizard-label', s.label)];
      return h('li', { class: i === at ? 'on' : done ? 'done' : '', 'aria-current': i === at ? 'step' : null },
        done && !working
          ? h('button', { type: 'button', title: `Back to "${s.label}"`, onclick: () => show(i) }, inner)
          : h('span', inner));
    }));
  }

  function drawButtons() {
    const id = STEPS[at].id;
    backBtn.hidden = at === 0;
    const label = id === 'more' && !PARTS.some(p => chosen[p.id]) && !PARTS.some(p => applied[p.id]) ? 'Skip'
      : id === 'done' ? 'Create project' : 'Next';
    fill(nextBtn, id === 'done' ? icon('check') : null, h('span', label), id !== 'done' ? icon('arrow-right') : null);
    nextBtn.title = label === 'Skip' ? 'Go on without these files; they can be added later' : '';
    nextBtn.disabled = !!working || (id === 'file' && !chosen.counts);
    backBtn.disabled = !!working;
    cancelBtn.disabled = false;
  }

  function drawStatus() {
    fill(status, working ? [h('i.spin'), h('span', working)] : null);
    status.hidden = !working;
  }

  function draw() {
    drawStepper();
    const id = STEPS[at].id;
    fill(content, ({ file: drawFile, more: drawMore, name: drawName, type: drawType, prep: drawPrep, done: drawDone })[id]());
    drawButtons();
    drawStatus();
  }

  function show(i) {
    if (working || i < 0 || i >= STEPS.length) return;
    at = i;
    draw();
    // The step's first control, for the keyboard; on the first step with a
    // file chosen, Next.
    const first = STEPS[at].id === 'file' && chosen.counts ? null : content.querySelector('input:not([type="hidden"]), select, button');
    (first || nextBtn).focus();
  }

  /** A file the server refused, in its words, under the step that sent it. */
  function refusal(p) {
    if (!p) return null;
    return h('div.wizard-error', { role: 'alert' },
      h('p', h('strong', icon('triangle-exclamation'), ' ', p.title)),
      p.lines.map(line => h('p', line)),
      p.id ? h('p.hint', `Error id: ${p.id}`) : null);
  }

  /** What the server noted about a file it took, such as samples it left out. */
  function noted(list, title) {
    return list && list.length ? h('div.wizard-notes', h('p', h('strong', icon('circle-info'), ' ', title)), list.map(line => h('p', line))) : null;
  }

  // A file chosen; "read" once the server has it.
  const fileLine = (file, onremove, why = null) => h('div.wizard-file',
    icon('file-lines'), h('span.wizard-file-name', file.name), h('span.hint', size(file.size)),
    Object.values(applied).includes(file) ? h('span.wizard-read', icon('check'), ' read') : null,
    onremove ? h('button.chip-x', { type: 'button', title: why || `Take "${file.name}" away`, 'aria-label': `Take "${file.name}" away`, onclick: onremove }, icon('xmark')) : null);

  //___________________________________________________________________________
  // 1. The counts

  function choose(file) {
    if (working) return;
    if (STEPS[at].id !== 'file') show(0);
    const big = sizeProblem(file);
    problem.file = big ? { title: `"${file.name}" is too large`, lines: big } : null;
    chosen.counts = big ? chosen.counts : file;
    draw();
  }

  /** Files dropped or chosen: one is the counts, replacing any chosen before; several are refused. */
  function chooseFiles(files) {
    if (working || !files.length) return;
    if (files.length === 1) { choose(files[0]); return; }
    if (STEPS[at].id !== 'file') show(0);
    problem.file = { title: `${files.length} files: one at a time`, lines: [ONE_FILE] };
    draw();
  }

  function drawFile() {
    const pick = async () => { const f = await chooseFile(); if (f) choose(f); };
    const zone = h('div.wizard-drop', { onclick: e => { if (!e.target.closest('button')) pick(); } },
      icon('cloud-arrow-up', 'wizard-drop-icon'),
      h('p', h('strong', 'Drop a file here'), ' or ', button('Choose a file', pick, { icon: 'folder-open' })),
      chosen.counts ? fileLine(chosen.counts, () => { chosen.counts = null; problem.file = null; draw(); }) : h('p.hint', 'No file chosen yet.'));
    return [
      h('p', 'A file of the counts the project starts from: a BIOM file (which can hold the sample metadata, the taxonomy and a tree as well), or the counts as tab-separated text, with the taxa in rows and the samples in columns.'),
      zone,
      uploadHelp(),
      before && !before.is_saved ? h('p.warning', icon('triangle-exclamation'),
        ` "${before.title}" has changes that are not saved. The new project opens in their place: save them first if you want to keep them.`) : null,
      refusal(problem.file),
      chosen.counts && chosen.counts === applied.counts ? noted(notes.counts, `"${applied.counts.name}" was read. Please note:`) : null ];
  }

  //___________________________________________________________________________
  // 2. The other files

  // A file chosen here, or one taken away, is sent at once, so that each
  // part's status is the project's (`sendParts()`).
  async function changeParts() { await sendParts(); draw(); }

  function drawMore() {
    const biom = store.get('biom') || {};
    return [
      h('p', 'What the project has besides the counts. Add or replace any of these now, or later from Metadata, Taxonomy and Tree.'),
      h('div.wizard-parts', PARTS.map(p => {
        const file  = applied[p.id] && applied[p.id] === chosen[p.id] ? applied[p.id] : null;
        const s     = partStatus(p.id, biom, fromFile, file ? file.name : null);
        const pick  = async () => { const f = await chooseFile(); if (!f) return; const big = sizeProblem(f);
          if (big) { problem.more = { title: `"${f.name}" is too large`, lines: big }; draw(); return; }
          chosen[p.id] = f; problem.more = null; await changeParts(); };
        const action = s.action === 'Add\u2026' ? `Add ${p.id === 'tree' ? 'a tree' : p.id === 'metadata' ? 'metadata' : 'a taxonomy'}\u2026`
          : `Replace\u2026`;
        return h('section.wizard-part', { dataset: { part: p.id }, class: s.present ? 'present' : 'absent' },
          h('div.wizard-part-head',
            h('h3', p.label),
            h('span.wizard-part-status', { class: s.present ? 'present' : 'absent' },
              icon(s.present ? 'circle-check' : 'circle-minus'), ' ', statusLine(s, file ? `"${file.name}"` : null)),
            button(action, pick, { icon: s.present ? 'arrows-rotate' : 'plus', kind: 'small', title: p.help })),
          s.need ? h('p.hint', s.need, p.template ? [' ', h('a', { href: `/www/templates/${p.template}`, download: p.template }, 'A file to start from'), '.'] : null) : null,
          file ? fileLine(file, async () => { chosen[p.id] = null; await changeParts(); },
            fromFile[p.id] ? 'Take it away: the counts file\u2019s own comes back' : 'Take it away') : null,
          file ? noted(notes[p.id], `"${file.name}" was added. Please note:`) : null);
      })),
      refusal(problem.more) ];
  }

  //___________________________________________________________________________
  // 3. The name

  function drawName() {
    const id = newId('name');
    const input = h('input', { id, type: 'text', maxLength: 100, value: name, autocomplete: 'off',
      oninput: e => { name = e.target.value; named = true; } });
    input.addEventListener('keydown', e => { if (e.key === 'Enter') { e.preventDefault(); next(); } });
    return [
      h('label', { for: id }, 'Project name'), input,
      h('p.hint', 'From the file\'s name; change it if you like. It can be changed later too, from the title above the page. 3 to 100 characters.') ];
  }

  //___________________________________________________________________________
  // 4. The kind of values

  function drawType() {
    const biom = store.get('biom');
    const detected = (biom.detected || {}).data_type || 'counts';
    const label = t => (TYPES.find(x => x.id === t) || TYPES[0]).label;
    const id = newId('type');
    const help = h('p.hint.wizard-type-help');
    const sayHelp = () => fill(help, (TYPES.find(x => x.id === (type === 'auto' ? detected : type)) || TYPES[0]).help);
    const select = h('select', { id, onchange: e => { type = e.target.value; sayHelp(); } },
      h('option', { value: 'auto', selected: type === 'auto' }, `auto: ${label(detected).toLowerCase()}`),
      TYPES.map(t => {
        const off = t.id === 'counts' && detected !== 'counts';
        return h('option', { value: t.id, selected: type === t.id, disabled: off,
          title: off ? 'Some values are not whole numbers, so they are not counts.' : null }, t.label);
      }));
    sayHelp();
    return [
      h('p', `The table has ${Number(biom.n_samples).toLocaleString()} samples and ${Number(biom.n_features).toLocaleString()} features. `,
        'atima looked at its values to tell what they are: "auto" is what it found.'),
      h('div.wizard-row', h('label', { for: id }, 'The table holds'), select),
      help ];
  }

  /** The kind of values chosen, with "auto" as what was detected. */
  const typeNow = () => (type === 'auto' ? ((store.get('biom').detected || {}).data_type || 'counts') : type);

  //___________________________________________________________________________
  // 5. The depth and the roles

  function drawPrep() {
    const biom = store.get('biom');
    // Made again only when the project or the kind of values changed, so
    // that going back and forth keeps what was chosen.
    if (!roles || rolesFor !== version) { roles = rolesEditor(biom); rolesFor = version; }
    const counts = typeNow() === 'counts';
    const key = `${version}/${counts}`;
    if (counts && (!depth || depthFor !== key)) {
      // The depth atima suggests, when it found one, filled in: continuing
      // with it, or with another, is the user's choice. Else the counts as
      // they are.
      const auto = (biom.detected || {}).depth;
      // The samples the suggestion is made from: those that are not the
      // controls named below, as the server's default leaves them out.
      const control = () => (roles.stateFor(true).roles || {}).control;
      const samples = () => {
        const c = control();
        return c && c.column && (c.levels || []).length ? { [c.column]: { values: c.levels, invert: true } } : {};
      };
      depth = depthControl({ biom, depth: auto ? { route: 'rarefy', depth: Number(auto), seed: 0 } : { route: 'as_is' }, counts: true, suggest: true, samples });
      depthFor = key;
      depth.askKept();
      depth.sayKept();
      // Asked again when the controls change.
      let said = JSON.stringify(samples());
      const again = debounce(() => { const now = JSON.stringify(samples()); if (now !== said) { said = now; depth.askKept(); } }, 300);
      for (const ev of ['change', 'click', 'input']) roles.rolesSection.addEventListener(ev, again);
    }
    return [
      h('section', h('h2', { id: 'wizard-rarefying' }, 'Rarefying'),
        counts
          ? [h('div.prep-row', { role: 'group', 'aria-labelledby': 'wizard-rarefying' }, depth.line), depth.dropped,
             h('p.hint', 'The depth filled in is the one atima suggests, from the reads of the samples that are not negative controls (name them below). ',
               'Every analysis page starts from it, and it can be changed later, above any figure.')]
          : h('p.hint', 'The values are not counts, so they are used as they are, without rarefying.')),
      h('div.confirm', roles.rolesSection) ];
  }

  //___________________________________________________________________________
  // 6. Finish

  function drawDone() {
    const biom = store.get('biom');
    const kind = (TYPES.find(x => x.id === typeNow()) || TYPES[0]).label.toLowerCase();
    const d = typeNow() === 'counts' && depth ? depth.read() : { route: 'as_is' };
    const set = roles ? Object.entries(roles.stateFor(true).roles) : [];
    const roleName = r => (ROLES.find(x => x.id === r) || { label: r }).label;
    const files = [applied.counts, ...PARTS.map(p => applied[p.id])].filter(Boolean);
    return [
      h('p', 'Ready to make the project:'),
      h('dl.facts.wizard-facts',
        h('dt', 'Name'), h('dd', name.trim()),
        h('dt', 'Files'), h('dd', files.map(f => f.name).join(', ')),
        h('dt', 'Data'), h('dd', `${Number(biom.n_samples).toLocaleString()} samples, ${Number(biom.n_features).toLocaleString()} features`,
          biom.tree ? ', with a tree' : ''),
        h('dt', 'Values'), h('dd', kind),
        h('dt', 'Rarefying'), h('dd', d && d.route === 'rarefy' ? `${d.depth.toLocaleString()} reads` : 'none: the values as they are'),
        h('dt', 'Roles'), h('dd', set.length ? set.map(([r, v]) => `${roleName(r)}: ${Array.isArray(v) ? v.join(', ') : v && typeof v === 'object' ? v.column : v}`).join('; ') : 'none')),
      h('p.hint', 'The project is saved among your projects and opens on its first analysis page.') ];
  }

  //___________________________________________________________________________
  // Moving on

  async function next() {
    if (working) return;
    const id = STEPS[at].id;
    // A file the server noted something about: the step shows the notes
    // before moving on.
    if (id === 'file') { const sent = await sendCounts(); if (sent) show(sent === 'sent' && notes.counts.length ? at : at + 1); return; }
    if (id === 'more') { const fresh = await sendParts(); if (fresh !== null) show(fresh ? at : at + 1); return; }
    if (id === 'name') {
      const n = name.trim();
      if (n.length < 3 || n.length > 100) { fill(status, h('p.dialog-problem', 'The name needs 3 to 100 characters.')); status.hidden = false; return; }
    }
    if (id === 'prep') {
      const why = (typeNow() === 'counts' && depth && depth.check()) || (roles && roles.problem());
      if (why) { fill(status, h('p.dialog-problem', why)); status.hidden = false; return; }
    }
    if (id === 'done') { await finish(); return; }
    show(at + 1);
  }

  /** Run a request, saying what is going on; the buttons wait for it. */
  async function busy(message, work) {
    working = message;
    drawButtons(); drawStatus(); drawStepper();
    try { return await work(); }
    finally { working = null; drawButtons(); drawStatus(); drawStepper(); }
  }

  /**
   * Make the project from the counts, unless it was made from this file
   * already (`force`: the files sent with it changed). Resolves to 'sent'
   * or 'kept' when the project is ready, false when the file was refused.
   */
  async function sendCounts({ force = false } = {}) {
    const file = chosen.counts;
    if (!file) return false;
    if (!force && applied.counts === file) return 'kept';
    problem.file = null;
    const form = new FormData();
    form.append('biom_file', file, file.name);
    try {
      const done = await busy(`Uploading and reading "${file.name}"...`, () => call('/api/project/upload', {}, { form }));
      const old = made;
      made = store.get('biom').node_id;
      if (old && old !== made) await leave(old);
      applied.counts = file;
      for (const p of PARTS) applied[p.id] = null;
      for (const k of Object.keys(notes)) notes[k] = [];
      notes.counts = (done.notes || []).map(String);
      fromFile = partsPresent(store.get('biom'));
      version++;
      type = 'auto';
      if (!named) name = store.get('biom').title || '';
      return 'sent';
    }
    catch (err) { problem.file = refused(`"${file.name}" was not imported`, err); draw(); return false; }
  }

  /**
   * Send the other files the user chose. Resolves to true when the server
   * noted something about them (the step shows it before moving on), false
   * when there was nothing to say, null when a file was refused.
   */
  async function sendParts() {
    problem.more = null;
    // A file replaced or taken away: start again from the counts.
    if (PARTS.some(p => applied[p.id] && applied[p.id] !== chosen[p.id])) {
      if (!(await sendCounts({ force: true }))) { show(0); return null; }
    }
    let said = false;
    for (const p of PARTS) {
      const file = chosen[p.id];
      if (!file || applied[p.id] === file) continue;
      const form = new FormData();
      form.append('component', p.id);
      form.append('component_file', file, file.name);
      try {
        const done = await busy(`Uploading and reading "${file.name}"...`, () => call('/api/project/upload_component', {}, { form }));
        applied[p.id] = file;
        notes[p.id] = (done.notes || []).map(String);
        if (notes[p.id].length) said = true;
        version++;
      }
      catch (err) { problem.more = refused(`"${file.name}" could not be used as the ${p.label.toLowerCase()}`, err); draw(); return null; }
    }
    return said;
  }

  /** A refused file, for the step; what was not a refusal goes to `showError()` as well. */
  function refused(title, err) {
    const lines = refusalLines(err);
    if (!lines) { showError(err); return { title, lines: [errorText(err)], id: err && err.id }; }
    return { title, lines, id: err.id };
  }

  async function finish() {
    const biom  = store.get('biom');
    const state = roles ? roles.stateFor(true) : { confirmed: true, roles: {}, columns: {}, preparation: {} };
    const kind  = typeNow();
    state.data_type = kind;
    const prep = { ...(state.preparation || {}) };
    delete prep.depth;
    if (kind !== 'counts') prep.depth = { route: 'as_is' };
    else { const d = depth ? depth.read() : undefined; if (d) prep.depth = d; }
    state.preparation = prep;
    const title = name.trim();
    try {
      await busy('Making the project...', async () => {
        await call('/api/project/state', { state });
        await call('/api/project/save', { title, description: biom.description || '' });
      });
    }
    catch (err) { showError(err); return; }
    // The list of projects has it under its new name.
    const tree = store.get('tree'), saved = store.get('biom');
    store.set('tree', { ...tree, private: tree.private.map(n => (n.id === saved.node_id ? { ...n, text: saved.title } : n)) });
    made = null;
    end();
    go(landing());
    store.set('wizard', false);
    notify(`"${title}" is ready.`, 'ok');
  }

  //___________________________________________________________________________
  // Cancelling

  async function leave(node) {
    try { await call('/api/tree/leave', { node_id: node }); }
    catch (err) { showError(err); return; }
    const tree = store.get('tree');
    store.set('tree', { ...tree, private: tree.private.filter(n => n.id !== node) });
  }

  let cancelling = false;
  async function cancel() {
    if (cancelling) return;
    if (!made) { if (working) return; end(); store.set('wizard', false); return; }
    cancelling = true;
    try {
      const sure = await dialog({
        title: 'Discard the new project?',
        body: h('p', 'The files you sent are not kept, and the project that was open before opens again.'),
        buttons: [{ label: 'Keep going', value: false }, { label: 'Discard it', value: true, kind: 'danger' }] });
      if (!sure || working) return;
      const node = made;
      await busy('Going back...', async () => {
        // Back to the project that was open; then the new one goes.
        let back = false;
        if (backTo) { try { await call('/api/tree/select', { node_id: backTo }); back = true; } catch { back = false; } }
        if (!back) { try { await startSession(); } catch (err) { showError(err); } }
        await leave(node);
      });
      made = null;
      end();
      store.set('wizard', false);
      notify('Cancelled. Nothing of those files was kept.', 'info');
    }
    finally { cancelling = false; }
  }

  function end() {
    opened = null;
    m.close();
  }

  show(0);
  return { choose, chooseFiles };
}
