// The one page type every analysis is shown on (REVAMP.md, "Pages"): the
// preparation line, the figure with a tab for each way of drawing the
// result, and Table, Methods and R code tabs in the middle; on the right,
// each step's controls and the controls of the plot on screen.
//
// Everything on it comes from the page schema (`/api/page/schema`, built
// from the page registry and mieco's own descriptions); nothing here knows
// a particular page. As the user changes a control, mieco says which
// controls are in force and required and which choices the data rule out
// (`/api/page/resolve`), and the controls follow; a run waits for that
// answer, so that it sends what mieco said. Settings are kept in the
// address (`address.js`), so that a reload or a bookmark comes back to the
// same result.
//
// A guided workflow's stepper (`pages/guided.js`) shows the same page,
// embedded: its settings start from the step's (the suggested ones, or the
// user's changes to them) and go to the stepper rather than to the address,
// "Reset" goes back to the suggested settings, and each run and kept result
// says which workflow and step it came from.

import { h, fill, icon, button, downloadButton, debounce, download, newId } from '../dom.js';
import { call, abortJobs } from '../api.js';
import { notify, showError, spinner, dialog, menu, picker, bugReport, errorText, isFailure } from '../widgets.js';
import { controlList, controlRow, selector, UNSET } from '../controls.js';
import { localTable } from '../tables.js';
import { chooseTable, tableKey, tableLabels } from '../table-fit.js';
import { codeBlock, methodsBlock, tableRows } from '../results.js';
import { prepLine, editPreparation, savePreparation } from '../preparation.js';
import { followChoice, confirmRole, closeOffer } from '../roles.js';
import { recentBar, viewedPlot, lastPlot } from '../recent.js';
import { editPalette } from '../palette.js';
import { openSettings } from '../modals.js';
import * as S from '../schema.js';
import * as A from '../address.js';
import { ABOUT_KEY, aboutState, fillDescription } from '../plot-about.js';
import * as R from '../render.js';
import * as store from '../store.js';
import { plotStarred, togglePlot, STAR_TIP } from '../stars.js';
import { openingPlot, plotsStarredFirst } from '../stars-model.js';
import * as Z from '../plot-size.js';
import { getPref, setPref } from '../prefs.js';

// What a step is called in the controls: its title in the registry, else
// by its name in the chain.
const STEP_TITLES = { dist: 'Distances', ord: 'Ordination', test: 'Statistical test' };
const stepTitle = step => step.title || STEP_TITLES[step.name] || step.name.charAt(0).toUpperCase() + step.name.slice(1);

/** A button that is only an icon; what it does is its tooltip and its name. */
const iconButton = (ico, label, onclick) => h('button.btn.icon-only', { type: 'button', title: label, 'aria-label': label, onclick }, icon(ico));

// The figure's download format and, for a PNG or TIFF, its resolution: a
// preference of the person's (js/prefs.js), PNG at 300 dpi until chosen.
const DOWNLOAD_KEY = 'download';
const FORMATS = ['png', 'svg', 'pdf', 'tiff'];
const RASTER  = ['png', 'tiff'];
const DPIS    = [300, 600];
// The rows of the download's menu, in order.
const DOWNLOAD_CHOICES = [
  { format: 'png', dpi: 300, label: 'png - 300 dpi' }, { format: 'png', dpi: 600, label: 'png - 600 dpi' },
  { format: 'tiff', dpi: 300, label: 'tiff - 300 dpi' }, { format: 'tiff', dpi: 600, label: 'tiff - 600 dpi' },
  { format: 'svg', label: 'svg' }, { format: 'pdf', label: 'pdf' } ];
// The most pixels a PNG or TIFF may have (`image_max_pixels`, R/schema.R).
const MAX_PIXELS = 50e6;

function downloadPrefs() {
  let saved = getPref(DOWNLOAD_KEY, {});
  saved = saved && typeof saved === 'object' ? saved : {};
  return { format: FORMATS.includes(saved.format) ? saved.format : 'png', dpi: DPIS.includes(saved.dpi) ? saved.dpi : 300 };
}

/** The format a figure downloads in. */
export const downloadFormat = () => downloadPrefs().format;
/** The resolution of a PNG or TIFF download, in dots per inch. */
export const downloadDpi = () => downloadPrefs().dpi;

function setDownloadPrefs(change) {
  setPref(DOWNLOAD_KEY, { ...downloadPrefs(), ...change });
}

/** A fresh set of settings. */
const blank = () => ({ values: {}, on: {}, plot: null, plotValues: {}, preparation: null, second: null, split: null, size: null });


/**
 * @param {HTMLElement} container
 * @param {string} id               The page's id, from the address.
 * @param {string|null} settings    Its settings, from the address.
 * @param {object} [embed]          Embedded in a guided workflow's step:
 *   `initial` and `suggested`, settings in `cleanState()`'s shape (the
 *   step's as the user left them, and the workflow's); `workflow` and
 *   `step`, said with each run and kept result; `onChange({stored,
 *   changed})` when the settings change (`changed`: from the suggested
 *   ones); `onKeep({kept, ready})` when the result is kept or taken out,
 *   or can or cannot be kept.
 */
export function show(container, id, settings = null, embed = null) {

  let schema = null;      // the page schema for the open project
  let st     = blank();   // the page's settings
  let gone   = false;

  // The suggested settings of a workflow's step, as they suit the page.
  let suggested = embed ? { ...blank(), ...(embed.suggested || {}) } : null;

  if (embed) st = { ...blank(), ...(embed.initial || embed.suggested || {}) };
  else {
    const saved = store.get('pages')[id];
    const fromAddress = settings ? A.cleanState(A.decodeState(settings)) : null;
    st = { ...blank(), ...(fromAddress || saved || {}) };
    // A size the address carries is the page's own only when it is not
    // the size every plot takes now (`js/plot-size.js`).
    if (st.size && Z.sameSize(st.size, Z.readSize(getPref(Z.SIZE_KEY)))) st = { ...st, size: null };
  }
  // What a run and a kept result say of where they came from.
  const from = embed && embed.workflow ? { workflow: embed.workflow, workflow_step: embed.step } : {};

  fill(container, spinner('Loading the page...'));

  //___________________________________________________________________________
  // Middle: preparation, tabs, figure, table, methods, code

  const prepBox   = h('div.prep-box');
  const img       = h('img.figure', { alt: '', hidden: true });
  const message   = h('div.figure-message', { hidden: true, role: 'status' });
  const spin      = h('i.spin');
  const heading   = h('span.render-heading');
  const hint      = h('p.hint', { hidden: true });
  // A quiet clock that counts up from the request, and the cores the run
  // uses once the server says (`progress()` in js/render.js).
  const detail    = h('span.render-detail', { 'aria-live': 'off' });
  const stopBtn   = button('Stop', stop, { icon: 'stop', kind: 'danger', title: 'Stop this analysis' });
  const overlay   = h('div.figure-overlay', { hidden: true },
    h('div.render-box', { role: 'group', 'aria-label': 'Running the analysis' },
      h('div.render-status', { role: 'status' }, spin, heading), detail, hint, h('div.render-actions', stopBtn)));
  const figureBox = h('div.figure-box', img, message);
  const warnings  = h('div.page-warnings', { hidden: true, role: 'status' });
  // By "step/argument", the value mieco chose in the last run, and the
  // request that run was of: a value is shown only for those very settings.
  let autoChosen  = {}, autoKey = null, resultLeft = {};
  // What the preparation says (samples left out by rarefying): shown in the
  // Preparation dialog, not over the figure.
  let prepNotes   = [];
  // What the result on screen says of itself (`result_notes()`).
  let resultNotes = [];
  // The plot the server drew last, when the user has not chosen one: a
  // result's own first plot can depend on the result.
  let shown = null;
  // The pages visited lately, under the figure; not in a workflow's step.
  // A starred plot's tab there, of this page, shows that plot here.
  const recent    = embed ? null : recentBar(id, {
    plot: () => (shown ? `${shown.step}/${shown.type}` : null),
    choose: key => { const [step, type] = key.split('/'); if (schema && available({ step, type })) choosePlot({ step, type }); } });
  const tableBody = h('div.table-body'), methodsBody = h('div'), codeBody = h('div');

  // What the figure is for and how to read it (`js/plot-about.js`): above
  // the figure, under its warnings, on the left of the row the figure's
  // tools end; one line with "more..." when it does not fit, or all of it
  // with "less", as the user last chose on any page.
  const aboutId   = newId('about');
  const aboutText = h('span.plot-about-text', { id: aboutId });
  const aboutMore = h('button.plot-about-link', { type: 'button', 'aria-controls': aboutId, 'aria-expanded': 'false',
    title: 'Show all of the description', onclick: () => setAbout(2) }, 'more\u2026');
  const aboutLess = h('button.plot-about-link', { type: 'button', 'aria-controls': aboutId, 'aria-expanded': 'true',
    title: 'Show one line of the description', onclick: () => setAbout(1) }, 'less');
  const about     = h('div.plot-about', { hidden: true, role: 'note', 'aria-label': 'About this figure' }, aboutText, ' ', aboutMore, aboutLess);
  // The row over the figure: the description, and the figure's tools on
  // the right (`plotTools`, below). Its height is the tools' whether or not
  // there is a description or a result, so that the figure's box keeps its
  // size when a result comes (a new size would draw it again).
  const figureHead = h('div.figure-head', about);
  // One line: "more..." only when the line is cut short.
  new ResizeObserver(() => fitAbout()).observe(about);

  const panes = {
    figure:  h('div.pane.figure-pane', warnings, figureHead, figureBox),
    table:   h('div.pane.table-pane', tableBody),
    methods: h('div.pane', methodsBody),
    code:    h('div.pane', codeBody) };
  const tabBar = h('div.tabs', { role: 'tablist' });
  new ResizeObserver(() => fitTabs()).observe(tabBar);
  let   tab    = 'figure';

  // The figure's download: one click, in the format chosen last (the arrow
  // beside it: PNG, SVG, PDF or TIFF, and for a PNG or TIFF 300 or 600 dpi,
  // kept in this browser), the picture on screen at its physical size (the
  // box's, or the one set by hand, with its text scale).
  const downloadBtn = iconButton('download', '', downloadFigure);
  downloadBtn.disabled = true;
  const sayFormat = () => {
    const f = downloadFormat();
    const said = `Download (${f.toUpperCase()}${RASTER.includes(f) ? `, ${downloadDpi()} dpi` : ''})`;
    downloadBtn.title = said;
    downloadBtn.setAttribute('aria-label', said);
  };
  sayFormat();
  // One row for each choice, a raster's resolution with it: one tick.
  const formatMenu = menu({ face: null, label: 'Download format', kind: 'download-more',
    items: DOWNLOAD_CHOICES.map(c => ({ label: c.label,
      get checked() { const p = downloadPrefs(); return p.format === c.format && (!c.dpi || p.dpi === c.dpi); },
      onclick: () => { setDownloadPrefs(c.dpi ? { format: c.format, dpi: c.dpi } : { format: c.format }); sayFormat(); } })) });
  const downloadSplit = h('div.download-split', { role: 'group', 'aria-label': 'Download the figure' }, downloadBtn, formatMenu);
  // Keeping the result for the project's Report.
  let keptId = null, visitId = null;
  const keepBtn = iconButton('bookmark', 'Keep this result, with its settings, for the project\'s Report', toggleKeep);
  keepBtn.disabled = true;
  // The plot's size by hand (the Size dialog; its corner is dragged too).
  const sizeBtn = iconButton('ruler-combined', 'Size', () => openSizer());
  // The figure's tools, over it on the right: they are the figure's, not
  // the Table's, Methods' or R code's, which have their own CSV and Copy.
  // (Keeping keeps the whole result, its settings: from the figure's tab,
  // where a page opens.)
  figureHead.append(h('div.plot-tools', embed ? null : keepBtn, sizeBtn, downloadSplit));

  //___________________________________________________________________________
  // Right: controls

  const aside = h('aside.plot-controls');
  // Every control back to its default (in a workflow's step, to the
  // suggested settings): a small button at the end of the preparation's
  // line, at the top of the controls.
  const resetBtn = embed
    ? button('', resetSettings, { icon: 'rotate-left', kind: 'reset-all', title: 'Put every control back to the suggested settings' })
    : button('', () => { st = { ...blank(), preparation: st.preparation, second: st.second }; shown = null; drawControls(); changed(); },
      { icon: 'rotate-left', kind: 'reset-all', title: 'Put every control of this page back to its default' });

  //___________________________________________________________________________
  // Settings

  function keep() {
    if (gone) return;
    if (embed) {
      if (embed.onChange) embed.onChange({ stored: A.storedState(st), changed: !!schema && !A.sameState(st, suggested) });
      return;
    }
    store.set('pages', { ...store.get('pages'), [id]: st });
    // A bookmark carries the plot's size, when it was set by hand.
    const hash = A.buildHash('page', id, A.encodeState({
      b: st.second ? st.second.project : null, f: st.split,
      v: st.values, o: st.on, p: st.plot, q: st.plotValues, r: st.preparation, s: manualSize() }));
    if (window.location.hash !== hash)
      window.history.replaceState(null, '', window.location.pathname + window.location.search + hash);
  }

  function setValue(step, name, value) {
    const mine = { ...(st.values[step] || {}) };
    if (value === UNSET) delete mine[name]; else mine[name] = value;
    // A value the method now chosen does not offer (the last method's
    // `norm`) is dropped: its control shows its default (`prune()`).
    st = S.prune(schema, { ...st, values: { ...st.values, [step]: mine } }, store.get('biom'));
    drawControls();
    changed();
    followRole(name, value);
  }

  function setPlotValue(key, name, value) {
    // Letters over the boxes come from the test's pairwise comparisons:
    // asking for them turns those on too, where the test has them.
    if (name === 'letters' && value === true) pairsFor(key);
    setPlotValues(key, { [name]: value });
    followRole(name, value);
  }

  /** The plot's step compares the groups in pairs (its method's `pairwise`), if it can. */
  function pairsFor(key) {
    const step = key.split('/')[0];
    const s    = (schema.steps || []).find(x => x.name === step);
    if (!s) return;
    const values = st.values[step] || {};
    const ch     = S.chosen(s, values);
    const params = [...s.params, ...(ch && s.methods ? s.methods[ch.id] || [] : [])];
    if (!params.some(p => p.name === 'pairwise') || values.pairwise === true) return;
    st = { ...st, values: { ...st.values, [step]: { ...values, pairwise: true } } };
  }

  /** Several of a plot's values at once (UNSET takes one away): one run. */
  function setPlotValues(key, values) {
    const mine = { ...(st.plotValues[key] || {}) };
    for (const [name, value] of Object.entries(values)) { if (value === UNSET) delete mine[name]; else mine[name] = value; }
    st = { ...st, plotValues: { ...st.plotValues, [key]: mine } };
    drawControls();
    changed();
  }

  /**
   * A column chosen for a control a role gives its default (Groups, say)
   * is offered to the role (`roles.js`). When the role takes it, the
   * controls that hold it are back at their default, which is now that
   * column; the project's state changed, and the page follows (`onBiom`).
   */
  async function followRole(name, value) {
    // A box still offering another choice goes, as its "x" would.
    closeOffer();
    if (!schema || value === UNSET || value === null) return;
    // The column of a role atima guessed, picked: that role is the user's
    // now, for every page (the page keeps the pick as its own setting).
    const all = schema.steps.flatMap(s => [...s.params, ...Object.values(s.methods || {}).flat()])
      .concat((schema.plots || []).flatMap(pl => pl.params));
    const guess = all.find(p => p.name === name && p.wired_from && p.wired_from.from === 'guessed' && S.same(p.default, value));
    if (guess) { await confirmRole(guess.wired_from.role, value); return; }
    // The box that asks points at the control's label (not modal: the run
    // of the new value does not wait for it).
    const label = () => (gone ? null : [...aside.querySelectorAll(`.control[data-param="${CSS.escape(name)}"] .control-label`)].find(l => l.offsetParent) || null);
    if (!(await followChoice(schema, name, value, label)) || gone) return;
    const strip = byKey => Object.fromEntries(Object.entries(byKey).map(([key, mine]) => {
      if (!S.same(mine[name], value)) return [key, mine];
      const rest = { ...mine };
      delete rest[name];
      return [key, rest];
    }));
    st = { ...st, values: strip(st.values), plotValues: strip(st.plotValues) };
    keep();
  }


  //___________________________________________________________________________
  // What mieco says of the settings (`/api/page/resolve`): the latest
  // answer, with the settings it was for (`key`). It is `fresh` while the
  // settings are those; until a new answer comes, the controls' own `when`
  // says which are in force (`js/schema.js`).

  let answer = null, inflight = null, resolveSeq = 0, lostKey = null;

  const settingsKey = () => JSON.stringify([st.values, st.on, askedPlot(), st.plotValues, st.preparation, st.second, st.split]);

  /**
   * The answer, marked fresh when it was for the settings on screen; or
   * null. One for the settings before is `held` while the answer for these
   * is on its way, so that the controls do not move until it comes; not
   * once that answer failed to come (`lostKey`).
   */
  function said() {
    if (!answer) return null;
    const key = settingsKey();
    return { ...answer, fresh: answer.key === key, held: answer.key !== key && lostKey !== key };
  }

  /** Ask mieco about the settings on screen, unless it has answered for them; the latest answer wins. */
  function resolve() {
    scheduleResolve.cancel();
    if (gone || !schema || schema.unmet) return Promise.resolve();
    const key = settingsKey();
    if (answer && answer.key === key) return Promise.resolve();
    if (inflight && inflight.key === key) return inflight.promise;
    const mine = ++resolveSeq;
    const by   = (st.split || {}).by;
    const promise = (async () => {
      let resp = null;
      // A failure is the run's to report: the controls keep their `when`.
      try { resp = await call('/api/page/resolve', { page: id, request: S.request(schema, { ...st, plot: askedPlot() }) }); }
      catch { /* see above */ }
      if (inflight && inflight.key === key) inflight = null;
      // No answer for the settings on screen: the one held for them goes.
      if (!resp && !gone && mine === resolveSeq && key === settingsKey()) { lostKey = key; drawControls(); }
      if (!resp || gone || mine !== resolveSeq) return;
      answer = { ...resp, key, by };
      if (key === settingsKey()) drawControls();
    })();
    inflight = { key, promise };
    return promise;
  }

  const scheduleResolve = debounce(resolve, 150);

  /** The id of the method a step has chosen, or null. */
  function plotMethod(stepName) {
    const step = schema.steps.find(s => s.name === stepName);
    const ch   = step ? S.chosen(step, st.values[step.name] || {}) : null;
    return ch ? ch.id : null;
  }

  /**
   * Is a plot one the schema offers, and can the result of the method its
   * step has chosen have it? A plot that only some methods' results have
   * names them (`methods`); the server draws such a result's first plot.
   */
  function available(pl) {
    const p = pl && S.plotFor(schema, pl.step, pl.type);
    if (!p) return false;
    // Of a split result, those that can show every level (`R/split.R`).
    if (!S.plotCan(p, plotMethod(pl.step), S.showsLevels(schema, st, pl.step))) return false;
    // A plot that only a switch makes (LEfSe's cladogram, of every clade).
    return !p.switch || switchOn(pl.step, p.switch);
  }

  /** Is a step's switch on: the user's choice, else its default (off when the project cannot have it). */
  function switchOn(stepName, name) {
    const step = schema.steps.find(s => s.name === stepName);
    if (!step) return false;
    const m = plotMethod(stepName);
    const p = [...(step.params || []), ...((step.methods || {})[m] || [])].find(q => q.name === name && q.switch);
    if (!p || p.off) return false;
    const v = (st.values[stepName] || {})[name];
    return v === undefined ? p.default === true : v === true;
  }

  /** A plot's name, for its tab: by its type, and the kind of result it draws. */
  function plotName(step, type) {
    return S.plotLabel(type, (S.plotFor(schema, step, type) || {}).kind);
  }

  /**
   * The plot to ask for: the user's (or the address's), else the one last
   * drawn, when the result can have them; else the page's first starred
   * plot that it can draw; else the one last viewed on this page (in this
   * browser, kept with the recent pages); else none: the result's own
   * first (`result_types()` on the server: LEfSe's cladogram before its
   * bars).
   */
  function askedPlot() {
    if (available(st.plot)) return st.plot;
    if (available(shown)) return shown;
    const starred = openingPlot(store.get('stars') || { pages: [], plots: [] }, id, schema ? schema.plots : [], null, available);
    if (starred) return starred;
    const last = embed ? null : lastPlot(id);
    return available(last) ? last : null;
  }

  function currentPlot() {
    const asked = askedPlot();
    if (asked) return asked;
    const first = (schema.plots || []).find(p => p.step === schema.result && available(p));
    return first ? { step: first.step, type: first.type } : null;
  }

  //___________________________________________________________________________
  // Drawing the page

  // What the last run said of the preparation: in full, and in a few words
  // with the number of samples it kept. Until a run says, the schema's.
  let prepSaid = null;

  function drawPrep(text = null, short = null, facts = null) {
    if (text) prepSaid = { text, short, facts };
    else if (!prepSaid) prepSaid = { text: schema.preparation, short: schema.preparation_short, facts: schema.preparation_facts };
    fill(prepBox, prepLine(prepSaid.text, changePreparation, { short: prepSaid.short, own: !!st.preparation, notes: prepNotes.length, facts: prepSaid.facts }), resetBtn);
  }

  /** The tabs: one for each plot the last result has, then Table, Methods and R code. */
  function drawTabs(plots) {
    const now = currentPlot();
    // The starred plots' tabs first, each kind in its own order.
    const plotTabs = plotsStarredFirst(store.get('stars') || { pages: [], plots: [] }, id,
      plots.length ? plots : (now ? [{ step: now.step, type: now.type, title: '' }] : []));
    // Its name is its label too: a tab that shows only its icon (`fitTabs()`) keeps it.
    const tabButton = (key, label, ico, onclick, on, title = null) => h('button', {
      type: 'button', role: 'tab', 'aria-selected': String(on), 'aria-label': label, title: title || label, onclick }, ico ? icon(ico) : null, h('span', label));
    // A plot's tab: its icon is the plot's star, a button of its own beside
    // the tab (`plotTab()`).
    const plotTab = pl => {
      const key = `${pl.step}/${pl.type}`, label = tabLabel(pl);
      const on  = tab === 'figure' && now && pl.step === now.step && pl.type === now.type;
      return h('div.plot-tab', { role: 'presentation', class: on ? 'active' : null },
        starButton(key, label, plotStarred(id, key)),
        tabButton(key, label, null, () => choosePlot(pl), on, pl.title || null));
    };
    // A plot of a step other than the result is named with the step too, so
    // that two steps' plots of one kind are told apart.
    const tabLabel = pl => {
      const step = pl.step !== schema.result && schema.steps.find(s => s.name === pl.step);
      return step ? `${plotName(pl.step, pl.type)} · ${stepTitle(step)}` : plotName(pl.step, pl.type);
    };
    fill(tabBar,
      plotTabs.map(plotTab),
      tabButton('table', 'Table', 'table', () => showTab('table'), tab === 'table'),
      tabButton('methods', 'Methods', 'book-open', () => showTab('methods'), tab === 'methods'),
      tabButton('code', 'R code', 'code', () => showTab('code'), tab === 'code'));
    fitTabs();
    for (const [key, pane] of Object.entries(panes)) pane.hidden = key !== tab;
  }

  /**
   * A plot tab's icon, which stars the plot: this page opens on it, in every
   * project. Not starred, it is the chart, and an outlined star while the
   * pointer is on the tab or the keyboard on the icon (and on the open
   * tab, for screens without a pointer); starred, a filled star. A click
   * stars or unstars the plot without choosing its tab.
   */
  function starButton(key, label, on) {
    const said = `${on ? 'Unstar' : 'Star'} the ${label} plot`;
    return h('button.tab-star', {
      type: 'button', class: on ? 'on' : null, 'aria-pressed': String(on), 'aria-label': said,
      title: STAR_TIP,
      onclick: e => { e.stopPropagation(); togglePlot(id, key); } },
      icon('chart-simple'), icon('star'));
  }

  let lastPlots = [];
  // The choices of plot controls that are in the result drawn (mieco's
  // `choices_in`), by step, from the last run.
  let resultChoices = {};
  // The plot's controls that have nothing to choose in the result drawn
  // (the metric of a test of one metric), as mieco said of it: left out.
  let resultIdle = { key: null, params: {} };

  function showTab(key) { tab = key; drawTabs(lastPlots); if (key === 'table') refitTable(); }
  // The table, paged to fit the pane now that it is shown: a hidden pane has no height.
  function refitTable() {
    const wrap = tableBody.querySelector('.table-wrap.fit');
    if (wrap && wrap.refit && !panes.table.hidden) wrap.refit();
  }

  function choosePlot(pl) {
    tab = 'figure';
    const now = currentPlot();
    st = { ...st, plot: { step: pl.step, type: pl.type } };
    drawTabs(lastPlots);
    drawControls();
    if (!now || now.step !== pl.step || now.type !== pl.type) changed();
  }

  // The boxes whose "More options" the user opened, by step (".plot" for
  // the plot's), kept open as the controls are drawn again.
  const opened = new Set();
  const folded = key => ({ open: opened.has(key), onToggle: open => { if (open) opened.add(key); else opened.delete(key); } });

  //___________________________________________________________________________
  // What the figure is for

  function aboutNow() {
    return aboutState(getPref(ABOUT_KEY, 1));
  }

  function setAbout(n) {
    setPref(ABOUT_KEY, aboutState(n));
    drawAbout();
    (n === 2 ? aboutLess : aboutMore.hidden ? aboutLess : aboutMore).focus();
  }

  /**
   * A control's value as the description says it: the plot's control of
   * that name, else the first step's that is on and has a value
   * (`step.name` names the step); a method's or metric's name, a column's; a value chosen
   * automatically, once known. `.rank` is the preparation's rank.
   */
  /**
   * The rank in force: this page's own, else the project's; atima's when
   * neither chose one, which is what the page says "auto" is here (the
   * features on a diversity page: `schema.auto_rank`). Null for the features.
   */
  function rankNow() {
    // A diversity page always uses the features.
    if ((schema || {}).rank_fixed) return null;
    const biom = store.get('biom');
    const own  = (st.preparation || {}).rank;
    const kept = ((biom.stored || {}).preparation || {}).rank;
    const r    = own || (kept ? ((biom.state || {}).preparation || {}).rank : ((schema || {}).auto_rank ?? ((biom.state || {}).preparation || {}).rank));
    return r && r !== '.otu' ? r : null;
  }

  function wordOf(name) {
    if (name === '.rank') return rankNow();
    if (name === '.split') return st.split ? st.split.by : null;
    const [only, param] = name.includes('.') ? name.split('.') : [null, name];
    const now  = currentPlot();
    const pl   = now && S.plotFor(schema, now.step, now.type);
    const look = [];
    if (!only && pl) look.push({ box: 'plot', params: pl.params, values: st.plotValues[`${pl.step}/${pl.type}`] || {} });
    // The step drawn first: its groups, and not another's (or none, of a split
    // that leaves them out).
    const at    = now && now.step;
    const steps = schema.steps.map(x => S.withSplit(S.withSecond(x, S.borrows(schema, st)), schema, st));
    for (const s of [...steps.filter(x => x.name === at), ...steps.filter(x => x.name !== at)]) {
      if ((only && s.name !== only) || !S.isOn(s, st.on)) continue;
      const values = st.values[s.name] || {};
      const ch = S.chosen(s, values);
      look.push({ box: s.name, params: [...s.params, ...(ch && s.methods ? s.methods[ch.id] || [] : [])], values });
    }
    for (const { box, params, values } of look) {
      const p = params.find(q => q.name === param);
      if (!p) continue;
      const mine = Object.prototype.hasOwnProperty.call(values, p.name);
      let v = S.valueOf(p, values);
      if (!mine && S.isAuto(p)) v = autoValueOf(box, p) ?? (v === 'auto' ? null : v);
      if (box === at && param === 'groups' && v === null) return null;
      // No value here (the plot's metric left to the result): the next has it.
      if (v === null || v === undefined || (Array.isArray(v) && !v.length)) continue;
      // "none" (no arrows) is no value: the part of the text that names it goes.
      if (v === 'none') return null;
      const c = (p.choices || []).find(x => x !== null && typeof x === 'object' && S.choiceId(x) === v);
      return c ? (c.name || c.short || c.id) : (p.word_labels || {})[v] || v;
    }
    return null;
  }

  /** What a control of the plot on screen sends, by name, for the parts of its description that depend on it. */
  function plotValue(name) {
    const now = currentPlot();
    const pl  = now && S.plotFor(schema, now.step, now.type);
    const p   = pl && pl.params.find(q => q.name === name);
    return p ? S.valueOf(p, st.plotValues[`${pl.step}/${pl.type}`]) : null;
  }

  function drawAbout() {
    const now  = currentPlot();
    const pl   = now && S.plotFor(schema, now.step, now.type);
    // One method's figure may have a text of its own (`describe_by`).
    // (And one of every level of a split together, `describe_all`.)
    const all  = !!(pl && pl.split && S.showsLevels(schema, st, pl.step));
    const mine = pl && ((all && pl.split.describe_all) || (pl.describe_by || {})[plotMethod(pl.step)] || pl.describe);
    // How the levels of a split are shown comes first.
    const levels = all ? `${(splitSaid && splitSaid.by === st.split.by && splitSaid.describe) || pl.split.describe} ` : '';
    // (And what tests of each level do not say of the levels, at the end.)
    const last = levels && schema.split.adjust && S.splitAdjusts(schema, st) ? ` ${schema.split.adjust.note}` : '';
    const text = mine || levels ? fillDescription(levels + (mine || '') + last, wordOf, plotValue) : '';
    about.hidden = !text;
    if (!text) return;
    const n = aboutNow();
    // First what the result on screen says that its figure does not show
    // (the gradient lengths of a DCA): in this line, whose height is kept,
    // so that the figure is not drawn again for it.
    fill(aboutText, resultNotes.length ? [h('strong.plot-said', resultNotes.join(' ')), ' '] : null, text);
    about.dataset.show = n === 2 ? 'all' : 'line';
    aboutLess.hidden = n !== 2;
    fitAbout();
  }

  /** One line: "more..." when the line is cut short, none when all of it fits. */
  function fitAbout() {
    if (about.hidden || about.dataset.show === 'all') { aboutMore.hidden = about.dataset.show === 'all'; return; }
    aboutMore.hidden = false;
    aboutMore.hidden = aboutText.scrollWidth <= aboutText.clientWidth;
  }

  /**
   * The tabs stay on one line: when they do not fit, the tabs not chosen
   * keep only their icons (their names are their tooltips), as a narrow
   * window has them; when even that does not fit, the row scrolls.
   */
  function fitTabs() {
    tabBar.classList.remove('compact');
    if (tabBar.scrollWidth > tabBar.clientWidth + 1) tabBar.classList.add('compact');
  }

  /**
   * The groups the plot is colored by, for its "Colors" control: the
   * plot's groups, else its step's, when they are a categorical column;
   * with the editor of the Sample metadata page (`js/group-colors.js`).
   * Null for a plot whose colors are not the groups' (a stack of taxa).
   */
  function groupColorsFor(pl, pv) {
    if (!pl.params.some(p => p.name === 'col')) return null;
    const own  = pl.params.find(p => p.name === 'groups');
    const step = schema.steps.find(s => s.name === pl.step);
    const of   = step && step.params.find(p => p.name === 'groups');
    const col  = (own && S.valueOf(own, pv)) || (of && S.valueOf(of, st.values[step.name] || {}));
    const f    = typeof col === 'string' && ((store.get('biom') || {}).fields || []).find(x => x.name === col && x.class === 'categorical');
    if (!f || !(f.levels || []).length) return null;
    return { field: f, edit: page => editPalette(f, { allowPage: true, page }) };
  }

  /**
   * The colors and order of a column (the palette button beside a control
   * that picks one): "Only this page" gives them to the plot on screen (its
   * `col`: a color by group, or a gradient for a scatter plot colored by
   * a numeric column); "Save" is the project's (the page follows it); "Use
   * the project's" takes the page's own away. One run follows, no more.
   */
  async function openPalette(col) {
    const f  = ((store.get('biom') || {}).fields || []).find(x => x.name === col);
    if (!f || !schema) return;
    const pl = currentPlot();
    const p  = pl && S.plotFor(schema, pl.step, pl.type);
    const cp = p && (p.params || []).find(q => q.name === 'col' && q.from !== 'gradients');
    const key = pl ? `${pl.step}/${pl.type}` : null;
    const mine = key ? (st.plotValues[key] || {}) : {};
    const own = mine.col, ownSymbols = mine.pch;
    // Symbols are the plot's where it takes them (its "Symbols" switch).
    const symbolsOk = !!p && (p.params || []).some(q => q.name === 'use_symbols');
    const pageOk = !!cp && (f.class !== 'numeric' || p.fn === 'plot_scatter');
    const page = !pageOk ? null : f.class === 'numeric' ? own ?? null
      : (own || ownSymbols ? { colors: own || null, symbols: ownSymbols || null } : null);
    const got = await editPalette(f, { allowPage: pageOk, page });
    if (!got || gone || !key) return;
    if (got.scope === 'page') {
      if (f.class === 'numeric') { setPlotValue(key, 'col', got.gradient); return; }
      // The page's own colors, and its symbols, shown at once (Symbols on).
      setPlotValues(key, { col: got.colors, pch: symbolsOk && got.symbols ? got.symbols : UNSET,
        ...(symbolsOk && got.symbols ? { use_symbols: true } : {}) });
    }
    else {
      const drop = {};
      if (own !== undefined) drop.col = UNSET;
      if (ownSymbols !== undefined) drop.pch = UNSET;
      if (Object.keys(drop).length) setPlotValues(key, drop);
    }
  }

  //___________________________________________________________________________
  // A second project, whose table the page borrows (`R/second-project.R`)

  // What the last run said of it: how many samples match, which are left
  // out, and how it was prepared.
  let secondSaid = null;

  function chooseSecond(project) {
    st = { ...st, second: project ? { project } : null };
    secondSaid = null;
    drawControls();
    changed();
  }

  /**
   * The box that picks the second project, among those the user can open;
   * or, where the page can do without one, this project's metadata. Null
   * for a page that takes none.
   */
  function secondBox() {
    const takes = schema.second;
    if (!takes) return null;
    const now  = st.second ? st.second.project : null;
    const list = S.otherProjects(store.get('tree'), store.get('biom').node_id);
    const options = [
      takes.required ? null : { value: null, label: 'This project\u2019s metadata' },
      ...list.map(p => ({ value: p.project, label: p.title, desc: `${Number(p.samples).toLocaleString()} samples`, group: p.mine ? 'My projects' : 'Public projects' })),
      // One in a bookmark, or kept from before, that the user cannot open.
      now && !list.some(p => p.project === now) ? { value: now, label: 'Not available to you', group: 'Chosen before' } : null ].filter(Boolean);
    const id  = 'second-project';
    const row = controlRow({ id, label: takes.required ? 'Project' : 'Variables from', help: takes.help });
    row.el.dataset.param = 'project';
    row.body.append(picker({ id, options, wide: true, value: now, placeholder: takes.required ? 'Choose a project\u2026' : 'This project\u2019s metadata', onchange: chooseSecond }));
    row.describe();
    const said = secondSaid && secondSaid.project === now ? secondSaid : null;
    if (!options.some(o => o.value)) row.more.append(h('p.hint', 'You have no other project to choose, and there is no public one. Upload the second table as a project of its own first, with the same sample names.'));
    else if (said) row.more.append(h('ul.second-facts', said.facts.map(f => h('li', f))));
    return h('div.step', { dataset: { step: '.second' } }, h('div.step-head', h('h3', 'Second project')), h('div.controls', row.el));
  }

  //___________________________________________________________________________
  // The page's split: its analyses run once within each level of a column,
  // and a panel for each (`R/split.R`)

  // What the last run said of it: its levels, and why one was not analysed.
  let splitSaid = null;

  function setSplit(change) {
    const was  = st.split || {};
    const next = S.splitOf({ ...was, ...change });
    // The levels chosen for the panels, and one shown, are of one column.
    if ((next || {}).by !== was.by) {
      if (next) delete next.level;
      const drop = byKey => Object.fromEntries(Object.entries(byKey).map(([key, mine]) => { const { panels, ...rest } = mine; return [key, rest]; }));
      st = { ...st, values: drop(st.values), plotValues: drop(st.plotValues) };
      splitSaid = null;
    }
    st = { ...st, split: next };
    drawControls();
    changed();
  }

  /** The levels of the column split by: as the last run found them, else as the project has them. */
  function splitLevels() {
    if (!st.split || !schema.split) return [];
    if (splitSaid && splitSaid.by === st.split.by) return splitSaid.levels.map(l => ({ name: l.name, n: l.n_samples, reason: l.tested ? null : l.reason || 'It could not be analysed.' }));
    const col = schema.split.columns.find(c => c.name === st.split.by);
    return ((col && col.levels) || []).map(l => ({ name: String(l), n: null, reason: null }));
  }

  /** The box that splits the page, or null for a page none of whose analyses can be. */
  function splitBox() {
    const of = schema.split;
    if (!of) return null;
    const now  = st.split;
    const rows = [];
    const row  = (param, id, label, help, el, more = null) => {
      const r = controlRow({ id, label, help });
      r.el.dataset.param = param;
      r.body.append(el);
      if (more) r.more.append(...[].concat(more));
      r.describe();
      rows.push(r.el);
    };

    const levelsOf = c => (c.n_levels === null || c.n_levels === undefined ? '' : `${c.n_levels} ${c.class === 'numeric' ? 'values' : 'levels'}`);
    const listed   = of.columns.map(c => ({ value: c.name, label: c.name, note: levelsOf(c), disabled: c.disabled || null, group: c.class === 'numeric' ? 'Numbers' : 'Categories' }));
    // One of an address or a tool that the list leaves out.
    if (now && !listed.some(o => o.value === now.by)) listed.push({ value: now.by, label: now.by, group: 'Other' });
    row('by', 'split-by', of.labels.by, of.help, picker({ id: 'split-by', wide: true, value: now ? now.by : null, placeholder: 'None', label: of.labels.by,
      options: [{ value: null, label: 'None' }, ...listed], onchange: v => setSplit({ by: v }) }));

    if (now) {
      const is     = S.splitSteps(schema, st);
      const levels = splitLevels();
      const shown  = now.level && !levels.some(l => l.name === now.level) ? [...levels, { name: now.level, n: null, reason: null }] : levels;
      const failed = levels.filter(l => l.reason);
      const drawn  = splitSaid && splitSaid.by === now.by && !now.level ? splitSaid.first : null;
      const left   = drawn && drawn < levels.length ? drawn : null;
      // The figures that show one level at a time (the run says which its
      // result has), and what is not split.
      const single = splitSaid && splitSaid.by === now.by && !now.level
        ? [...new Set((splitSaid.single || []).filter(p => is.has(p.step)).map(p => (p.step === schema.result ? plotName(p.step, p.type)
          : `${plotName(p.step, p.type)} (${stepTitle(schema.steps.find(s => s.name === p.step))})`)))] : [];
      const whole  = S.wholeSteps(schema, st).map(stepTitle);
      const facts = [
        now.level ? null : single.length ? `${single.length > 1 ? `${single.slice(0, -1).join(', ')} and ${single[single.length - 1]}` : single[0]}: for one level at a time. Choose it here.` : null,
        now.level ? null : failed.length ? `Not analysed: ${failed.slice(0, 4).map(l => `${l.name} (${l.n} sample${l.n === 1 ? '' : 's'})`).join(', ')}${failed.length > 4 ? `, and ${failed.length - 4} more` : ''}. The table of the levels says why.` : null,
        // The panels left out, which the caption says at the foot of a tall figure.
        // Those that will have none, before a run says so; and those that
        // another step's method cannot do.
        ...(now.level || (answer || {}).by !== now.by ? [] : S.splitNotes(answer.notes, failed.map(l => l.name), !!splitSaid && splitSaid.by === now.by)),
        left ? `The figure shows the first ${left} of ${levels.length} levels. Choose others under Levels shown, or more under More options.` : null,
        ...(splitSaid && splitSaid.by === now.by ? [].concat(splitSaid.remarks || []) : []),
        whole.length && is.size ? `Not split, but of all the samples: ${whole.join(', ')}.` : null ].filter(Boolean);
      row('level', 'split-level', of.labels.level, of.level_help, picker({ id: 'split-level', wide: true, value: now.level || null, placeholder: 'All levels', label: of.labels.level,
        options: [{ value: null, label: `All levels${levels.length ? ` (${levels.length})` : ''}` },
          ...shown.map(l => ({ value: l.name, label: l.name, note: l.n === null ? null : `${l.n} sample${l.n === 1 ? '' : 's'}`, disabled: l.reason }))],
        onchange: v => setSplit({ level: v }) }), facts.length ? h('ul.split-facts', facts.map(f => h('li', f))) : null);

      if (of.adjust && !now.level && S.splitAdjusts(schema, st)) {
        // What only decides within each level (mieco's rules say which, with
        // the other settings): when that is every test there is no choice.
        const ruled = (said() || {}).split || {};
        const own   = [].concat(ruled.boxes || []);
        const only  = own.length > 0 && !!ruled.every;
        const why   = [].concat(ruled.why || []).join(' ');
        const a  = of.adjust, chosen = a.choices.find(c => c.id === (only ? 'level' : now.adjust || a.default));
        const el = h('select', { id: 'split-adjust', disabled: only, title: only ? why : null, onchange: e => setSplit({ adjust: e.target.value }) },
          a.choices.map(c => h('option', { value: c.id, selected: c.id === chosen.id }, c.name)));
        row('adjust', 'split-adjust', of.labels.adjust, a.help, el,
          h('p.hint.control-hint', only ? why
            : own.length ? `${chosen.says} Not of ${own.join(' and ')}, which adjust${own.length === 1 ? 's' : ''} within each level.` : chosen.says));
      }
    }
    return h('div.step', { dataset: { step: '.split' } }, h('div.step-head', h('h3', 'Split')), h('div.controls', rows));
  }

  function drawControls() {
    // The figure's box keeps room for a scroll bar while its figure can be
    // taller than it (the panels of a split).
    figureBox.classList.toggle('tall', !!(schema.split && st.split && !st.split.level));
    drawAbout();
    const biom = store.get('biom');
    const rank = rankNow() || '.otu';
    const env  = { biom, features: (biom.taxa || {})[rank] || [], ranks: S.coarserRanks(biom, rank), palette: openPalette, splitLevels: splitLevels() };
    const ans  = said();

    const steps = schema.steps.map(whole => {
      const plain  = S.withSplit(S.withSecond(whole, S.borrows(schema, st)), schema, st);
      const values = st.values[plain.name] || {};
      const told   = S.saidFor(ans, plain.name);
      const step   = S.withSaid(plain, told);
      const on     = S.isOn(step, st.on);
      const used   = S.isUsed(schema, step, st.on);
      const sel    = step.selector ? step.params.find(p => p.name === step.selector) : null;
      // A step the project cannot run is shown, off, with the reason; a step
      // with nothing to set is not shown; a step only another step that is
      // off takes its input from, without its controls.
      if (step.optional && step.unmet)
        return h('div.step.off',
          h('div.step-head', h('h3', stepTitle(step)), h('label.inline.step-toggle', { title: step.unmet },
            h('input', { type: 'checkbox', checked: false, disabled: true }), 'Run')),
          h('p.hint', step.unmet));
      if (!step.optional && !step.params.length) return null;
      if (!step.optional && !used)
        return h('div.step.off', h('div.step-head', h('h3', stepTitle(step))),
          h('p.hint', 'Used by a step that is off.'));
      const toggle = step.optional ? h('label.inline.step-toggle', { title: on ? 'Leave this step out' : 'Run this step too' },
        h('input', { type: 'checkbox', checked: on, onchange: e => {
          st = { ...st, on: { ...st.on, [step.name]: e.target.checked } };
          if (!e.target.checked && st.plot && st.plot.step === step.name) st = { ...st, plot: null };
          // A step turned on to see it shows its own plot, if it has one;
          // the result's plot stays a tab away.
          const own = e.target.checked && (schema.plots || []).find(p => p.step === step.name && available(p));
          if (own) { st = { ...st, plot: { step: own.step, type: own.type } }; tab = 'figure'; }
          drawControls(); changed();
        } }), 'Run') : null;
      return h('div.step', { class: on ? '' : 'off', dataset: { step: step.name } },
        h('div.step-head', h('h3', stepTitle(step)), toggle),
        // A step that can take minutes says so, and what makes it quicker.
        on && step.slow ? h('p.hint.step-slow', icon('clock'), ' ', step.slow) : null,
        on ? controlList(S.stepControls(step, values, told), values, (name, v) => setValue(step.name, name, v), { ...env, value: S.stepValue(step, values), autoValue: p => autoValueOf(step.name, p), leftOut: leftOut(step.name) }, {
          skip: step.selector, ...folded(step.name),
          lead: sel ? selector(sel, { value: values[sel.name], set: v => setValue(step.name, sel.name, v), env: { autoValue: p => autoValueOf(step.name, p) } }) : null }) : null);
    });

    const now = currentPlot();
    const def = now && S.plotFor(schema, now.step, now.type);
    // The plot's choices a rule refuses with the other settings, marked.
    const pl  = def && { ...def, params: S.withRuled(def.params, (S.saidOfPlot(ans, def) || {}).choices) };
    const key = pl ? `${pl.step}/${pl.type}` : null;
    const pv      = key ? S.plotValuesOf(pl, st.plotValues[key], plotMethod(pl.step)) : {};
    const plotBox = pl && pl.params.length
      ? h('div.step', { dataset: { step: '.plot' } }, h('div.step-head', h('h3', `Plot: ${plotName(pl.step, pl.type)}`)),
          controlList(S.plotControls(pl, pv, plotMethod(pl.step), S.saidOfPlot(ans, pl), S.showsLevels(schema, st, pl.step)).map(it =>
            resultIdle.key === key && resultIdle.params[it.p.name] ? { ...it, active: false, why: resultIdle.params[it.p.name].why || 'Nothing to choose in this result.' } : it),
            pv, (name, v) => setPlotValue(key, name, v),
            { ...env, choices: resultChoices[pl.step] || {}, autoValue: p => autoValueOf('plot', p), value: name => { const q = pl.params.find(x => x.name === name); return q ? S.valueOf(q, pv) : null; },
              groupColors: groupColorsFor(pl, pv) },
            folded('.plot')))
      : null;

    // The control in use keeps the focus (and the panel its place) through
    // the redraw, so a value can be stepped or typed without a break.
    const at   = document.activeElement && aside.contains(document.activeElement) ? document.activeElement : null;
    const held = at && at.closest('.control[data-param]');
    const where = held ? { step: (held.closest('.step[data-step]') || { dataset: {} }).dataset.step, param: held.dataset.param,
      tag: at.tagName, nth: [...held.querySelectorAll(at.tagName)].indexOf(at) } : null;
    const top  = aside.scrollTop;
    fill(aside,
      // The preparation first, level with the tabs beside it.
      prepBox, secondBox(), splitBox(),
      steps, plotBox);
    aside.scrollTop = top;
    if (where && where.step) {
      const box = aside.querySelector(`.step[data-step="${CSS.escape(where.step)}"] .control[data-param="${CSS.escape(where.param)}"]`);
      const el  = box && box.querySelectorAll(where.tag)[where.nth];
      if (el && !el.disabled) el.focus({ preventScroll: true });
    }
    markNeeds();
  }

  //___________________________________________________________________________
  // Running

  let seq = 0, controller = null, busy = false, since = 0, status = null, lastSize = '';

  function imageArgs(fmt = 'png') {
    const ratio = Math.min(4, Math.max(1, window.devicePixelRatio || 1));
    const m = manualSize();
    if (m) return { format: fmt, width: m.w, height: m.h, ratio, zoom: m.z };
    const box = boxSize();
    // The panels of a split may need more height than the box has: the server
    // knows how many there are, and says the size it made (`split_grow()`).
    return { format: fmt, width: box.w, height: box.h, ratio, ...(figureBox.classList.contains('tall') ? { grow: true } : {}) };
  }

  /** The size the figure's box gives a plot: what fills it, the default. */
  function boxSize() {
    const clamp = n => Math.max(Z.MIN_SIDE, Math.min(Z.MAX_SIDE, Math.floor(n)));
    return { w: clamp(figureBox.clientWidth - 2), h: clamp(figureBox.clientHeight - 2) };
  }

  /** The plot's size set by hand: this page's own (a bookmark's), else every plot's; null to fill the box. */
  function manualSize() { return st.size || Z.readSize(getPref(Z.SIZE_KEY)); }

  /**
   * The image settings of a download: what is on screen (`imageArgs()`),
   * the same physical size and text scale; a PNG or TIFF at the resolution
   * chosen (its `ratio`: dpi / 96 pixels to each CSS pixel), whatever the
   * screen's.
   */
  function downloadImage(fmt) {
    const img = imageArgs(fmt);
    return { ...img, ratio: RASTER.includes(fmt) ? downloadDpi() / 96 : 1 };
  }

  //___________________________________________________________________________
  // The plot's size by hand: its lower-right corner dragged (the upper-left
  // follows, so the plot stays in the middle), never larger than the box;
  // a ratio; or the Size dialog, which may make it larger (the box then
  // scrolls), and sets the zoom of its text. While dragging, the image on
  // screen is scaled; one run follows the release. The bar of sizes sits
  // under the plot, in the middle; where there is no room under it, over
  // its bottom, and it goes after a moment without the pointer.

  const grip     = h('div.size-grip', { title: 'Drag to change the plot\'s size', 'aria-hidden': 'true' });
  const readout  = h('span.size-readout');
  let   lockOn   = false;
  const lockBtn  = h('button.size-lock', { type: 'button', 'aria-pressed': 'false', title: 'Keep the ratio of width to height while dragging',
    onclick: () => { lockOn = !lockOn; drawLock(); } }, icon('lock-open'));
  const ratioBtns = Z.RATIOS.map(([a, b]) => h('button.size-btn', { type: 'button', title: `The largest ${a}:${b} plot that fits`,
    onclick: () => applySize({ ...Z.ratioSize(a, b, boxSize()), z: (manualSize() || {}).z || 1 }) }, `${a}:${b}`));
  const sizeBar  = h('div.size-bar', { hidden: true, role: 'group', 'aria-label': 'Plot size' },
    readout, lockBtn, ratioBtns,
    h('button.size-btn', { type: 'button', title: 'Width, height, units, journal widths and text scale', onclick: () => openSizer() }, 'Custom\u2026'),
    h('button.size-btn', { type: 'button', title: 'Fill the box again, as every plot does by default', onclick: () => applySize(null) }, 'Fit'));
  figureBox.append(grip, sizeBar);
  let dragging = null, barTimer = null, barHover = false;

  function drawLock() {
    lockBtn.setAttribute('aria-pressed', String(lockOn));
    lockBtn.classList.toggle('on', lockOn);
    fill(lockBtn, icon(lockOn ? 'lock' : 'lock-open'));
  }

  /** The grip at the plot's lower-right corner, the bar under it, as the plot is now. */
  function placeSizer(w = img.offsetWidth, ht = img.offsetHeight) {
    const drawn = !img.hidden && w > 0;
    grip.hidden = !drawn;
    figureBox.classList.toggle('manual', !!manualSize());
    if (!drawn) { sizeBar.hidden = true; return; }
    // The plot is in the middle of the box, scrolled with it when larger.
    const left = Math.max(0, (figureBox.clientWidth - w) / 2), top = Math.max(0, (figureBox.clientHeight - ht) / 2);
    Object.assign(grip.style, { left: `${left + w - 14}px`, top: `${top + ht - 14}px` });
    const m = manualSize() || {};
    fill(readout, `${Math.round(w)} \u00d7 ${Math.round(ht)}`, m.z && m.z !== 1 ? h('span.size-dpi', ` \u00b7 text \u00d7${m.z}`) : null);
    const barH = sizeBar.offsetHeight || 30;
    const room = figureBox.clientHeight - (top + ht) >= barH + 8;
    sizeBar.classList.toggle('over', !room);
    const barTop = room ? top + ht + 6 : top + ht - barH - 6;
    Object.assign(sizeBar.style, { top: `${Math.max(0, barTop)}px`, left: `${left + w / 2}px` });
    // Shown while dragging; under the plot while its size is set by hand;
    // over it only for a moment after the last use.
    if (dragging) showBar(false);
    else if (room && manualSize()) showBar(false);
    else if (!room && !barHover && !sizeBar.hidden) hideBarSoon();
    else if (!manualSize() && !barHover) hideBarSoon();
  }

  function showBar(soon = true) {
    sizeBar.hidden = false;
    clearTimeout(barTimer);
    if (soon) hideBarSoon();
  }

  function hideBarSoon() {
    clearTimeout(barTimer);
    barTimer = setTimeout(() => { if (!dragging && !barHover) sizeBar.hidden = true; }, 2500);
  }

  sizeBar.addEventListener('mouseenter', () => { barHover = true; clearTimeout(barTimer); });
  sizeBar.addEventListener('mouseleave', () => { barHover = false; placeSizer(); });
  sizeBar.addEventListener('focusin', () => { barHover = true; clearTimeout(barTimer); });
  sizeBar.addEventListener('focusout', () => { barHover = false; placeSizer(); });

  grip.addEventListener('pointerdown', e => {
    if (e.button !== 0 || img.hidden) return;
    e.preventDefault();
    grip.setPointerCapture(e.pointerId);
    dragging = { x: e.clientX, y: e.clientY, w: img.offsetWidth, h: img.offsetHeight, box: boxSize() };
    figureBox.classList.add('sizing');
    showBar(false);
  });
  grip.addEventListener('pointermove', e => {
    if (!dragging) return;
    const s = Z.dragSize(dragging, e.clientX - dragging.x, e.clientY - dragging.y, dragging.box, lockOn);
    dragging.now = s;
    img.style.width = `${s.w}px`;
    img.style.height = `${s.h}px`;
    placeSizer(s.w, s.h);
  });
  const release = () => {
    if (!dragging) return;
    const s = dragging.now;
    dragging = null;
    figureBox.classList.remove('sizing');
    if (s) applySize({ ...s, z: (manualSize() || {}).z || 1 });
    else placeSizer();
  };
  grip.addEventListener('pointerup', release);
  grip.addEventListener('pointercancel', release);

  /**
   * A size set by hand, or null to fill the box again: every plot's from
   * now on (this page's own, from a bookmark, gives way); one run, when
   * the image changes.
   */
  function applySize(size) {
    setPref(Z.SIZE_KEY, Z.cleanSize(size));
    st = { ...st, size: null };
    keep();
    placeSizer();
    const image = imageArgs();
    const same = `${image.width}x${image.height}` === lastSize && (image.zoom || 1) === lastZoom;
    if (!same) run(); else showResult0();
  }

  // What the image on screen was drawn at, beside its size (`lastSize`).
  let lastZoom = 1;
  // The size it was made at, which the panels of a split can make taller.
  let drawnAt = null;
  // Back to the image as drawn: a drag that ended where it began.
  function showResult0() {
    const [w, hgt] = drawnAt || [];
    if (w && hgt) { img.style.width = `${w}px`; img.style.height = `${hgt}px`; }
    placeSizer();
  }

  /**
   * The Size dialog: width and height in a unit (px, in, cm, mm: 96 px to
   * the inch), a lock of their ratio, the journals' widths, and the text's
   * scale, with the size of the text in points that it gives (the same at
   * any physical size).
   */
  async function openSizer() {
    const now  = manualSize() || { ...boxSize(), z: 1 };
    let unit   = 'px', lock = true, ratio = now.h / now.w;
    const wId = newId('size-w'), hId = newId('size-h'), uId = newId('size-u'), sId = newId('size-scale');
    const wIn  = h('input', { id: wId, type: 'number', min: 0, step: 'any', value: Z.toUnit(now.w, unit) });
    const hIn  = h('input', { id: hId, type: 'number', min: 0, step: 'any', value: Z.toUnit(now.h, unit) });
    const px   = el => Z.fromUnit(el.value, unit);
    wIn.addEventListener('input', () => { if (lock && px(wIn) > 0) hIn.value = Z.toUnit(Math.round(px(wIn) * ratio), unit); });
    hIn.addEventListener('input', () => { if (lock && px(hIn) > 0) wIn.value = Z.toUnit(Math.round(px(hIn) / ratio), unit); });
    const lockBox = h('input', { type: 'checkbox', checked: lock, onchange: e => { lock = e.target.checked; if (lock && px(wIn) > 0) ratio = px(hIn) / px(wIn); } });
    const setUnit = u => {
      const w = px(wIn), hh = px(hIn);
      unit = u; uSel.value = u;
      wIn.value = Z.toUnit(w, unit); hIn.value = Z.toUnit(hh, unit);
    };
    const uSel = h('select', { id: uId, onchange: () => setUnit(uSel.value) }, Object.keys(Z.UNITS).map(u => h('option', { value: u }, u)));
    // A journal's width, in mm; the height keeps the ratio.
    const journals = Z.JOURNAL.map(j => h('button.size-btn', { type: 'button', title: `${j.mm} mm wide; the height keeps the ratio`, onclick: () => {
      const s = Z.journalSize(j.mm, { w: px(wIn) || now.w, h: px(hIn) || now.h });
      setUnit('mm');
      wIn.value = Z.toUnit(s.w, 'mm'); hIn.value = Z.toUnit(s.h, 'mm');
    } }, j.label));
    const sIn  = h('input', { id: sId, type: 'number', min: Z.MIN_SCALE, max: Z.MAX_SCALE, step: 0.05, value: now.z || 1 });
    const pts  = h('span.size-points', { role: 'status', 'aria-live': 'polite' });
    const sayPts = () => {
      const p = Z.textPoints(Number(sIn.value) || 1);
      pts.textContent = `axis text \u2248 ${p.axis} pt, smaller labels \u2248 ${p.small} pt`;
    };
    sIn.addEventListener('input', sayPts);
    sayPts();
    const read = () => {
      const z = Number(sIn.value);
      if (!(z >= Z.MIN_SCALE && z <= Z.MAX_SCALE)) return null;
      return Z.cleanSize({ w: px(wIn), h: px(hIn), z });
    };
    const box  = boxSize();
    const choice = await dialog({
      title: 'Plot size',
      body: h('div.size-dialog',
        h('div.size-fields',
          h('label', { for: wId }, 'Width'), wIn,
          h('label', { for: hId }, 'Height'), hIn,
          h('label', { for: uId }, 'Units'), uSel,
          h('span'), h('label.inline', lockBox, 'Keep the ratio'),
          h('span', 'Journal'), h('div.size-journals', journals),
          h('label', { for: sId }, 'Text scale'), h('div.size-scale', sIn, pts)),
        h('p.hint', `On screen at 96 px to the inch; the box is ${box.w} \u00d7 ${box.h} px, and a larger plot scrolls. Every plot takes this size until fitted again.`)),
      buttons: [
        { label: 'Fit to the box', value: 'fit' },
        { label: 'Cancel', value: null },
        { label: 'Apply', value: 'apply', kind: 'primary',
          validate: () => (read() ? null : `Width and height between ${Z.MIN_SIDE} and ${Z.MAX_SIDE} px, and a text scale between ${Z.MIN_SCALE} and ${Z.MAX_SCALE}.`) } ] });
    if (choice === 'fit') applySize(null);
    else if (choice === 'apply') applySize(read());
  }

  // The clock ticks each second while a result is on its way.
  let ticker = null;

  function setBusy(on) {
    busy = on;
    overlay.hidden = !on;
    figureBox.classList.toggle('busy', on);
    clearInterval(ticker);
    ticker = on ? setInterval(refreshStatus, 1000) : null;
    refreshStatus();
  }

  /** What the slow steps in use say of their time (`step(slow)`), or null. */
  function slowNote() {
    const said = schema.steps.filter(s => S.isOn(s, st.on) && S.isUsed(schema, s, st.on)).flatMap(s => {
      const values = st.values[s.name] || {};
      return [s.slow, ...S.stepControls(s, values, null).filter(c => c.active).map(c => S.slowValue(c.p, S.valueOf(c.p, values)))];
    }).filter(Boolean);
    return said.length ? said.join(' ') : null;
  }

  /** What a split costs, for a run that took too long, or null. */
  function splitNote() {
    if (!st.split || !S.splitSteps(schema, st).size) return null;
    const n = splitLevels().length;
    return `The analysis is run once in each ${n ? `of the ${n} levels` : 'level'} of "${st.split.by}": without the split, or by a column with fewer levels, it is quicker.`;
  }

  function refreshStatus() {
    if (!busy || gone) { clearInterval(ticker); ticker = null; return; }
    const said = R.progress(schema.title || schema.label, status, (Date.now() - since) / 1000, slowNote());
    heading.textContent = said.heading;
    hint.textContent = said.hint;
    hint.hidden = !said.hint;
    detail.textContent = said.detail;
  }

  // `bug`: the error that stopped the run, when it may be ATIMA's: the
  // message then says where to report it. `change`: what to change on the
  // page, of a run that took too long (its slow steps' own words).
  function showMessage(text, { id: errId = null, retry = false, bug = null, change = null } = {}) {
    message.hidden = !text;
    message.classList.remove('needs');
    if (text) fill(message, icon('triangle-exclamation'), h('p', text),
      change ? h('p', change) : null,
      errId && !bug ? h('p.hint', `Error id: ${errId}`) : null,
      bug ? bugReport(bug) : null,
      retry ? button('Try again', () => run(), { icon: 'rotate-right' }) : null);
    img.classList.toggle('stale', !!text);
  }

  // What the controls still need before the figure can be made: not an
  // error, a list of what to set, each naming its control, which is marked.
  let needs = [];

  // (A need of the figure, `plot`, is of the plot's own box.)
  function needControl(n) {
    return aside.querySelector(`.step[data-step="${CSS.escape(n.step === 'plot' ? '.plot' : n.step)}"] .control[data-param="${CSS.escape(n.param || '')}"]`);
  }

  // The needs marked are mieco's for the settings on screen, once it has
  // said, and those of the last run while its message is on screen (what
  // only the run finds, from the data as prepared, mieco cannot say of the
  // settings alone); until mieco has said, those of the last run.
  function markNeeds() {
    for (const el of aside.querySelectorAll('.control.needed')) el.classList.remove('needed');
    const ans = said();
    const ran = !message.hidden && message.classList.contains('needs');
    for (const n of ans && ans.fresh ? [...(ans.needs || []), ...(ran ? needs : [])] : needs) {
      const el = n.param && needControl(n);
      if (!el) continue;
      el.classList.add('needed');
      // A control folded under "More options" is shown.
      const fold = el.closest('details.more-options');
      if (fold) fold.open = true;
    }
  }

  function needsBlock() {
    return h('div.needs-box',
      h('p.needs-head', icon('circle-info'), ' ', needs.length > 1 ? 'To make this figure, set these first:' : 'To make this figure, set this first:'),
      h('ul.needs-list', needs.map(n => h('li',
        h('span', n.message),
        n.param && needControl(n) ? [' ', h('button.link-button', { type: 'button', onclick: () => {
          const el = needControl(n);
          el.scrollIntoView({ block: 'center', behavior: 'smooth' });
          const input = el.querySelector('select, input, button');
          if (input) input.focus();
          // The control is often in view already and a button focused by code
          // shows no ring, so the row itself is lit for a moment.
          el.classList.remove('shown');
          void el.offsetWidth;
          el.classList.add('shown');
          setTimeout(() => el.classList.remove('shown'), 1800);
        } }, 'Show me')] : null))));
  }

  /** What a result has for the figure's controls to offer, said although the figure could not be made. */
  function sayChoices(choices) {
    if (!choices || S.same(choices, resultChoices)) return;
    resultChoices = choices;
    drawControls();
  }

  function showNeeds(list) {
    needs = list || [];
    message.hidden = !needs.length;
    message.classList.toggle('needs', needs.length > 0);
    img.hidden = needs.length > 0 || !img.src;
    if (needs.length) fill(message, needsBlock());
    for (const body of [tableBody, methodsBody, codeBody]) if (needs.length) fill(body, needsBlock());
    markNeeds();
    downloadBtn.disabled = keepBtn.disabled = needs.length > 0;
    tellKeep();
  }

  async function run() {

    schedule.cancel();
    if (gone || !schema || schema.unmet) return;
    if (controller) controller.abort();
    controller = new AbortController();
    const mine  = ++seq;
    const image = imageArgs();
    lastSize = `${image.width}x${image.height}`;

    showMessage(null);
    since = Date.now(); status = null;
    setBusy(true);
    // What mieco says of these settings decides what the run sends.
    await resolve();
    if (mine !== seq) return;

    const watch = setInterval(async () => {
      let heard = null;
      try { heard = await call('/api/page/status'); } catch { /* the run's own request says what is wrong */ }
      if (mine !== seq || !busy) return;
      status = heard;
      refreshStatus();
    }, R.ASK_SECONDS * 1000);

    try {
      const sent = S.request(schema, { ...st, plot: askedPlot() }, said());
      const resp = await call('/api/page/run', { page: id, request: sent, image, ...from },
        { signal: controller.signal });
      if (mine !== seq) return;
      if (resp.needs && resp.needs.length) { prepNotes = []; resultNotes = []; drawAbout(); saySecond(null); sayChoices(resp.choices); showNeeds(resp.needs); drawPrep(resp.preparation, resp.preparation_short); }
      else showResult(resp, image, sent);
    }
    catch (err) {
      if (mine !== seq || err.superseded) return;
      // A method can refuse the data (400), which may still be ATIMA asking
      // it for the wrong thing; a run that failed (500) is ATIMA's.
      if (err.status === 400) showMessage(err.message, { bug: err });
      else if (err.status === 503 || err.status === 504 || err.status === -1) showMessage(err.message, { retry: true, change: err.status === 504 ? [splitNote(), slowNote()].filter(Boolean).join(' ') || null : null });
      else { showMessage(errorText(err), { id: err.id, retry: true, bug: err }); console.error(err); }
      downloadBtn.disabled = keepBtn.disabled = true;
      tellKeep();
    }
    finally {
      clearInterval(watch);
      if (mine === seq) { setBusy(false); controller = null; }
    }
  }

  const schedule = debounce(run, 350);

  function changed() { keep(); scheduleResolve(); schedule(); }

  function stop() {
    seq++;
    if (controller) controller.abort();
    controller = null;
    setBusy(false);
    abortJobs();
    showMessage('Stopped. Change a setting to run it again.', { retry: true });
  }

  /** What a run said of the split's levels, which its controls list. */
  function saySplit(said) {
    if (S.same(said, splitSaid)) return;
    splitSaid = said;
    drawControls();
  }

  /** What a run said of the second project, shown under its choice. */
  function saySecond(said) {
    if (S.same(said, secondSaid)) return;
    secondSaid = said;
    drawControls();
  }

  function showResult(resp, image, sent) {

    showNeeds([]);
    saySecond(resp.second || null);
    saySplit(resp.split || null);
    img.hidden = false;
    // A run of the same settings that left before a Keep answers without
    // it: the item kept meanwhile still stands.
    keptId  = resp.kept || (resp.visit_id && resp.visit_id === visitId ? keptId : null);
    visitId = resp.visit_id || null;
    drawKeep();
    img.src = resp.image_url;
    drawnAt = [(resp.image || image).width, (resp.image || image).height];
    img.style.width = `${drawnAt[0]}px`;
    img.style.height = `${drawnAt[1]}px`;
    lastZoom = image.zoom || 1;
    placeSizer(...drawnAt);
    figureBox.classList.add('fitted');
    downloadBtn.disabled = false;

    // The plot drawn: the result's own first, or another than was asked
    // for when the result does not have that one.
    const was = currentPlot();
    shown = { step: resp.plot.step, type: resp.plot.type };
    if (st.plot && (st.plot.step !== shown.step || st.plot.type !== shown.type)) { st = { ...st, plot: shown }; keep(); }
    noteViewed();
    const choices = Object.fromEntries((resp.plots || []).map(p => [p.step, p.choices || {}]));
    const idle    = { key: `${shown.step}/${shown.type}`, params: resp.plot_idle || {} };
    const fresh   = !S.same(choices, resultChoices) || !S.same(idle, resultIdle);
    resultChoices = choices;
    resultIdle    = idle;
    if (!was || was.step !== shown.step || was.type !== shown.type || fresh) drawControls();

    resultNotes = resp.notes || [];
    lastPlots = (resp.plots || []).flatMap(p => (p.types || []).map(type => ({ step: p.step, type, title: p.title })));
    img.alt = `${plotName(resp.plot.step, resp.plot.type)} of ${(lastPlots.find(p => p.step === resp.plot.step) || {}).title || schema.label}.`;
    drawTabs(lastPlots);
    prepNotes = resp.prep_warnings || [];
    drawPrep(resp.preparation, resp.preparation_short, resp.preparation_facts);

    warnings.hidden = !(resp.warnings || []).length;
    fill(warnings, (resp.warnings || []).map(w => h('p', icon('triangle-exclamation'), ' ', w)));
    drawAuto(resp, sent);

    drawTable(resp.tables || [], resp.plot && resp.plot.step);
    fill(methodsBody, methodsBlock(resp.methods));
    fill(codeBody, codeBlock(resp.code));
  }

  /**
   * The Table tab: one of the result's tables at a time, as long as fits in
   * the pane, which never scrolls (`localTable({ fit: true })`). With
   * several, their titles are a choice in the tab's top row, beside the
   * search, and its download at the right: buttons, or a list when there are more than four. The table
   * chosen is remembered for the page (`chooseTable()`); else the plotted
   * step's. Its CSV button downloads it whole.
   */
  const TABLE_KEY = `atima.table.${id}`;
  function drawTable(tables, plotStep) {
    if (!tables.length) { fill(tableBody, h('p.empty', 'This result has no table.')); return; }
    let remembered = null;
    try { remembered = window.localStorage.getItem(TABLE_KEY); } catch { /* none */ }
    let at = chooseTable(tables, remembered, plotStep);
    const labels = tableLabels(tables);
    const pick = i => {
      at = i;
      try { window.localStorage.setItem(TABLE_KEY, tableKey(tables[i])); } catch { /* not remembered */ }
      show();
    };
    const switcher = () => {
      if (tables.length === 1) return h('h3.table-title', { title: tables[0].title }, tables[0].title);
      if (tables.length > 4)
        return h('select.table-choice', { 'aria-label': 'Table', onchange: e => pick(Number(e.target.value)) },
          tables.map((t, i) => h('option', { value: i, selected: i === at }, t.title)));
      return h('div.table-switch', { role: 'group', 'aria-label': 'Table' }, tables.map((t, i) =>
        h('button', { type: 'button', 'aria-pressed': String(i === at), class: i === at ? 'on' : null, title: t.title, onclick: () => pick(i) }, labels[i])));
    };
    const show = () => {
      const t = tables[at];
      // Its download: the whole table as CSV, at the right end of the top row.
      const csv = downloadButton(() => downloadPart('table', at + 1), { format: 'CSV', title: 'Download this table, all its rows, as CSV' });
      fill(tableBody, localTable(tableRows(t), { fit: true, lead: switcher(), tools: csv, total: t.n_rows > (t.rows || []).length ? t.n_rows : null }));
      refitTable();
    };
    show();
  }

  /**
   * After a run: what mieco chose, kept for the controls ("auto: 5") with
   * the request it was chosen for.
   * @param {object} sent  The request of the run.
   */
  function drawAuto(resp, sent) {
    const auto = resp.auto || [];
    const was  = JSON.stringify([autoChosen, autoKey, resultLeft]);
    autoChosen = Object.fromEntries(auto.filter(a => a.value !== '').map(a => [`${a.step}/${a.arg}`, a.value]));
    autoKey    = JSON.stringify(sent);
    resultLeft = resp.left_out || {};
    // The values chosen automatically are known now: the description says them.
    drawAbout();
    if (JSON.stringify([autoChosen, autoKey, resultLeft]) !== was) drawControls();
  }

  /** The columns a step left out by itself in the last run (`left_out`), if that run was of these settings; else null. */
  function leftOut(step) {
    return resultLeft[step] && autoKey === JSON.stringify(S.request(schema, { ...st, plot: askedPlot() }, said())) ? resultLeft[step] : null;
  }

  /**
   * What a control left to atima or mieco shows after "auto: ": the column
   * atima chose from a role it guessed or fell back on (known at once), or
   * what mieco chose in the last run, if that run was of these settings.
   */
  function autoValueOf(box, p) {
    if (p.wired_from && ['guessed', 'fallback'].includes(p.wired_from.from)) return p.default;
    if (!p.auto || autoKey !== JSON.stringify(S.request(schema, { ...st, plot: askedPlot() }, said()))) return null;
    return autoChosen[`${box}/${p.name}`] ?? null;
  }

  async function downloadFigure() {
    const fmt  = downloadFormat();
    const img  = downloadImage(fmt);
    // A raster too large to make is said here, not left to the server.
    if (RASTER.includes(fmt) && img.width * (drawnAt && img.grow ? drawnAt[1] : img.height) * img.ratio ** 2 > MAX_PIXELS) {
      notify(`At ${downloadDpi()} dpi this figure would be more than ${MAX_PIXELS / 1e6} million pixels. Choose 300 dpi, or a smaller size.`, 'error');
      return;
    }
    const note = notify(`Preparing the ${fmt.toUpperCase()} file...`, 'info', { ms: 0 });
    note.classList.add('working');
    try {
      const resp = await call('/api/page/run', { page: id, request: S.request(schema, { ...st, plot: askedPlot() }, said()), image: img });
      const pl = resp.plot || {};
      download(resp.image_url, `${resp.filename || id}_${pl.type || 'figure'}.${fmt}`);
    }
    catch (err) { showError(err); }
    finally { note.remove(); }
  }

  /** The request for the settings on screen, with the size of the figure. */
  const current = (fmt = 'png') => ({ page: id, request: S.request(schema, { ...st, plot: askedPlot() }, said()), image: imageArgs(fmt) });

  /** A table of the result (`table`, from 1), whole, as CSV: the server makes it from the same settings. */
  async function downloadPart(what, table = null) {
    const names = { table: 'table' };
    const note = notify(`Preparing the ${names[what]}...`, 'info', { ms: 0 });
    note.classList.add('working');
    try {
      const args = { ...current(), image: downloadImage('png'), what };
      if (table) args.table = table;
      const resp = await call('/api/page/download', args);
      if (resp.needs && resp.needs.length) { showNeeds(resp.needs); return; }
      download(resp.download_url, resp.filename);
    }
    catch (err) { showError(err); }
    finally { note.remove(); }
  }

  function drawKeep() {
    keepBtn.disabled = !visitId && !keptId;
    keepBtn.classList.toggle('on', !!keptId);
    keepBtn.setAttribute('aria-pressed', String(!!keptId));
    const said = keptId ? 'Kept in the project\'s Report: click to take it out' : 'Keep this result, with its settings, for the project\'s Report';
    keepBtn.title = said;
    keepBtn.setAttribute('aria-label', said);
    tellKeep();
  }

  /** Tell a workflow's stepper whether the result is kept, and whether it can be. */
  function tellKeep() {
    if (embed && embed.onKeep) embed.onKeep({ kept: !!keptId, ready: !keepBtn.disabled });
  }

  /** Back to a workflow step's suggested settings. */
  function resetSettings() {
    if (!schema) return;
    st = { ...suggested };
    shown = null;
    prepSaid = null;
    drawControls(); drawPrep(null);
    changed();
  }

  async function toggleKeep() {
    try {
      if (keptId) {
        await call('/api/report/remove', { item_id: keptId });
        keptId = null;
        notify('Taken out of the report.');
      } else {
        const resp = await call('/api/report/keep', { ...current(), visit_id: visitId, ...from });
        keptId = resp.item_id;
        notify(`Kept for the report (${resp.n_items} result${resp.n_items === 1 ? '' : 's'}).`, 'info', { detail: null });
      }
      drawKeep();
    }
    catch (err) { showError(err); }
  }

  async function changePreparation() {
    const biom = store.get('biom');
    // This page's own parts over the project's (a page's preparation that
    // leaves out the depth takes the project's).
    const now  = { ...((biom.state || {}).preparation || {}), ...(st.preparation || {}) };
    // The depth is atima's when neither this page nor the project sets one.
    const autoDepth = !(st.preparation && st.preparation.depth) && !(((biom.stored || {}).preparation || {}).depth) &&
      (now.depth || {}).route === 'rarefy';
    // The rank is atima's when neither this page nor the project chose one.
    const autoRank = !(st.preparation && st.preparation.rank) && !(((biom.stored || {}).preparation || {}).rank);
    now.rank = rankNow();
    const done = await editPreparation(now, { notes: prepNotes, autoDepth, autoRank, autoRankName: (schema || {}).auto_rank, rankFixed: !!(schema || {}).rank_fixed,
      allTaxa: (schema || {}).all_taxa || null });
    if (!done || gone) return;
    if (done.scope === 'page') { st = { ...st, preparation: done.preparation }; prepSaid = null; drawPrep(null); changed(); return; }
    st = { ...st, preparation: null };
    keep();
    // The project's state changes; the page follows (`onBiom`).
    await savePreparation(done.preparation);
  }

  //___________________________________________________________________________
  // Loading

  async function load() {
    let resp;
    try { resp = await call('/api/page/schema', { page: id }); }
    catch (err) {
      if (gone) return;
      fill(container, h('div.page.narrow', h('h1', 'This page could not be opened'), h('p', errorText(err)),
        isFailure(err) ? bugReport(err) : err.id ? h('p.hint', `Error id: ${err.id}`) : null));
      return;
    }
    if (gone) return;
    schema = resp.page;
    answer = null;

    if (schema.unmet) {
      fill(container, h('div.unmet-page',
        h('div.page.narrow',
          h('h1', schema.title || schema.label),
          h('p.warning', icon('circle-info'), ' ', schema.unmet),
          button('Set the roles', () => openSettings('roles'), { icon: 'tags', kind: 'primary' })),
        recent ? recent.el : null));
      return;
    }

    st = S.prune(schema, st, store.get('biom'));
    if (embed) suggested = S.prune(schema, { ...blank(), ...(embed.suggested || {}) }, store.get('biom'));

    fill(container, h('div.plot-page.analysis',
      // The overlay of a run under way covers whichever tab is shown: the
      // table, the Methods and the R code are being made again too.
      h('section.plot-main', h('div.tabbed', tabBar, h('div.pane-area', Object.values(panes), overlay)), recent ? recent.el : null),
      aside));

    prepSaid = null;
    autoChosen = {}; autoKey = null;
    drawPrep(null);
    drawTabs([]);
    drawControls();
    keep();
    // After the page is laid out, so that the figure fits its box.
    setTimeout(run, 0);
  }

  const resized = debounce(() => {
    if (!schema || gone || figureBox.clientWidth === 0 || tab !== 'figure') return;
    placeSizer();
    const image = imageArgs();
    if (`${image.width}x${image.height}` !== lastSize) run();
  }, 400);
  const watcher = new ResizeObserver(resized);
  watcher.observe(figureBox);

  // A plot starred or unstarred, here or elsewhere: the tabs' stars follow.
  // A project shared, uploaded or gone: the choice of a second project follows.
  const offTree  = store.on('tree', () => { if (schema && schema.second && !gone && !schema.unmet) drawControls(); });
  const offStars = store.on('stars', () => { if (schema && !gone) { drawTabs(lastPlots); noteViewed(); } });

  /**
   * The plot shown, for the recent pages: this page opens on it next time,
   * and a starred one has its own tab in the bar. (Not in a workflow's step.)
   */
  function noteViewed() {
    if (embed || !shown || !schema) return;
    const step = shown.step !== schema.result && schema.steps.find(s => s.name === shown.step);
    viewedPlot(id, `${shown.step}/${shown.type}`, step ? `${plotName(shown.step, shown.type)} \u00b7 ${stepTitle(step)}` : plotName(shown.step, shown.type));
  }

  load();

  return {
    // The project changed: its state (a new preparation, new roles), or
    // another project altogether. The schema depends on both.
    onBiom(biom, before) {
      if (before && biom.node_id !== before.node_id) { st = blank(); shown = null; }
      load();
    },
    destroy() {
      gone = true;
      seq++;
      closeOffer();
      offStars();
      offTree();
      schedule.cancel(); scheduleResolve.cancel(); resized.cancel();
      watcher.disconnect();
      if (recent) recent.destroy();
      if (controller) { controller.abort(); abortJobs(); }
    },
    // For a workflow's stepper: its own "Keep for the report" and "Reset to
    // suggested", and the settings on screen.
    toggleKeep() { if (!keepBtn.disabled) toggleKeep(); },
    reset: resetSettings,
    stored: () => A.storedState(st),
  };
}
