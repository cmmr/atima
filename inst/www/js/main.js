// The application: starts the tab's one session, builds the navigation
// from the schema, and shows the page the address names.
//
// The address is "/<project key>#/<page>/<argument>": the path says which
// project is open and the part after # which page, e.g. "/hmp50#/page/ordination".
// An analysis page adds its settings as a third part (`address.js`), so
// that a reload or a bookmark comes back to the same result.

import { h, fill, icon, button } from './dom.js';
import { startSession, loadSchema, startHeartbeat, call } from './api.js';
import { showError, showCrash, bugReport, errorText, isFailure, menu } from './widgets.js';
import { signIn, signOut, afterSignIn, followSignIns } from './actions.js';
import { openUpload } from './upload.js';
import { ROLES } from './roles.js';
import { openPart, openSettings } from './modals.js';
import { saveControl } from './save.js';
import { startSearch } from './search.js';
import { loadStars, pageStarred, areaStarred, togglePage, unstarArea, STAR_TIP } from './stars.js';
import * as A from './address.js';
import * as store from './store.js';

import * as home      from './pages/home.js';
import * as analysis  from './pages/analysis.js';
import * as legacy    from './pages/legacy.js';
import * as privacy   from './pages/privacy.js';
import * as cite      from './pages/cite.js';
import * as apps      from './pages/apps.js';
import * as usage     from './pages/usage.js';
import * as errors    from './pages/errors.js';
import * as guided    from './pages/guided.js';
import { watchLabels } from './label-align.js';
import { visited } from './recent.js';

// The pages. The open project's settings (its description, metadata,
// taxonomy, tree, roles and sharing), its Report and the Projects are not
// pages: they open over the page on screen, from the bar across the top
// (`modals.js`).
const pages = {
  home:     { show: home.show },
  page:     { show: analysis.show },
  legacy:   { show: legacy.show },
  privacy:  { show: privacy.show },
  cite:     { show: cite.show },
  apps:     { show: apps.show },
  usage:    { show: usage.show },
  errors:   { show: errors.show },
  guided:   { show: guided.show },
};

// Where the documentation (its guides for people who use ATIMA, which
// lead to the others) and the source code are.
const DOCS_URL   = 'https://cmmr.github.io/atima/articles/getting-started.html';
const SOURCE_URL = 'https://github.com/cmmr/atima';

const main    = document.getElementById('main');
const nav     = document.getElementById('nav-links');
// Guided Analysis: its own row under the search box, as high as an
// analysis page's tabs beside it, outside the links that scroll.
const guide   = document.getElementById('nav-guided');
// The whole sidebar: the links, and Guided Analysis above them.
const sidebar = document.getElementById('nav');
const topbar  = document.getElementById('topbar');
let   current = null;     // what the page on screen returned: {onBiom, destroy}


//_____________________________________________________________________________
// Navigation

// A link's label is short (NAV_LABEL_MAX characters at most, which a test
// checks); the page's full name is its tooltip and the page's own heading.
function navLink(hash, label, ico, title = null) {
  return h('a.nav-link', { href: hash, title, dataset: { hash } }, ico ? icon(ico) : null, h('span', label));
}

/** A link that leaves the app: it opens in a new tab and says so. */
function navOutside(url, label, title) {
  return h('a.nav-link', { href: url, title, target: '_blank', rel: 'noopener noreferrer' },
    h('span', label), icon('arrow-up-right-from-square', 'nav-outside'));
}

/**
 * Why a page cannot be used with the open project, or null when it can.
 * The page itself says so in more words (`/api/page/schema`).
 */
function unmet(page, biom) {
  const needs = page.needs || {};
  const state = (biom && biom.state) || {};
  const types = needs.data_type || [];
  if (types.length && !types.includes(state.data_type)) return `Needs ${types.join(' or ')}.`;
  if (needs.tree && !(biom && biom.tree)) return 'Needs a phylogenetic tree.';
  const roles = (needs.roles || []).filter(r => !(state.roles || {})[r]);
  // Roles by what the Roles screen calls them ("negative controls").
  // (A role may come as a one-element array.)
  const named = ids => ids.map(String).map(r => ((ROLES.find(x => x.id === r) || {}).label || r).replace(/^[A-Z](?=[a-z])/, c => c.toLowerCase()));
  if (roles.length) return `Needs the ${named(roles).join(' and ')} role${roles.length > 1 ? 's' : ''}: set it under Settings \u203a Roles.`;
  const any = needs.any_roles || [];
  if (any.length && !any.some(r => (state.roles || {})[r])) return `Needs the ${named(any).join(' or ')} role: set one under Settings \u203a Roles.`;
  return null;
}

function buildNav() {

  const schema = store.get('schema');
  const conf   = store.get('conf');
  const biom   = store.get('biom');

  // The ten areas, each with its pages. A page that is not built yet is
  // listed, greyed out, so that the whole plan is in view.
  // A page's star is a button of its own beside its link (`markStars()`
  // says which are on); an area's, in its heading, only unstars its pages.
  const noToggle = fn => e => { e.preventDefault(); e.stopPropagation(); fn(); };
  const groups = (schema.areas || []).map(area => h('details.nav-group', { dataset: { area: area.id } },
    h('summary', icon(area.icon || 'chart-simple'), h('span', { title: area.label }, area.label),
      h('button.nav-area-star', { type: 'button', hidden: true, dataset: { area: area.id },
        onclick: noToggle(() => unstarArea(area.id, area.pages.map(p => p.id))) }, icon('star')),
      icon('chevron-down', 'nav-arrow')),
    area.pages.map(page => {
      if (!page.built) return h('span.nav-link.off', { title: `${page.label}: not available yet`, 'aria-disabled': 'true' }, h('span', page.label));
      const why = unmet(page, biom);
      const a = navLink(`#/page/${page.id}`, page.label, null, why ? `${page.label}. ${why}` : page.label);
      if (why) a.classList.add('unmet');
      return h('div.nav-row', a,
        h('button.nav-star', { type: 'button', dataset: { page: page.id, label: page.label }, onclick: noToggle(() => togglePage(page.id)) }, icon('star')));
    })));

  // Guided Analysis walks through the pages, one workflow at a time: a
  // section of its own, under the search box, a link like an area's.
  fill(guide, navLink('#/guided', 'Guided Analysis', 'route', 'Workflows that walk you through an analysis, step by step'));

  // The analysis, and nothing else: the project's own settings and the
  // Projects are in the bar across the top.
  fill(nav,
    // Explore: the analysis pages, chosen by the user.
    h('div.nav-heading', h('span', 'Explore')),
    groups,
    // (Importing from an older atima is in the account's menu, and offered
    // at sign-in: `legacy.offerImport()`.)
    // About the software: what it is (the Home page), how to use it, how to
    // cite it, where its code is, and what this copy keeps and on what
    // terms it is used.
    h('details.nav-group',
      h('summary', icon('circle-info'), h('span', 'About'), icon('chevron-down', 'nav-arrow')),
      navLink('#/home', 'Home', null, 'What ATIMA is, and the ways in'),
      navOutside(DOCS_URL, 'Docs', 'Guides to using ATIMA (opens in a new tab)'),
      navLink('#/cite', 'Cite', null, 'How to cite ATIMA and mieco'),
      navOutside(SOURCE_URL, 'GitHub', 'Source code and issue tracker (opens in a new tab)'),
      navLink('#/privacy', 'Privacy', null, 'Privacy and terms'),
      // For the administrators of a server that records its use.
      conf.is_admin && conf.usage ? navLink('#/usage', 'Usage', null, 'Usage of this server (administrators only)') : null,
      conf.is_admin && conf.usage ? navLink('#/errors', 'Errors', null, 'Errors on this server, newest first (administrators only)') : null));

  markStars();

  // One group is open at a time: opening one closes the others.
  const all = [...nav.querySelectorAll('details.nav-group')];
  for (const group of all)
    group.addEventListener('toggle', () => {
      if (group.open) for (const other of all) if (other !== group) other.open = false;
    });
}

/** The stars beside the pages and in the areas' headings, as the user has them. */
function markStars() {
  for (const b of nav.querySelectorAll('.nav-star')) {
    const on = pageStarred(b.dataset.page);
    b.classList.toggle('on', on);
    b.setAttribute('aria-pressed', String(on));
    b.title = STAR_TIP;
    b.setAttribute('aria-label', `${on ? 'Unstar' : 'Star'} ${b.dataset.label}`);
  }
  for (const b of nav.querySelectorAll('.nav-area-star')) {
    const group = b.closest('details.nav-group');
    const pages = [...group.querySelectorAll('.nav-star')].map(x => x.dataset.page);
    b.hidden = !areaStarred(pages);
    b.title = STAR_TIP;
    b.setAttribute('aria-label', `Unstar every page of ${group.querySelector('summary > span').textContent}`);
  }
}

// The button in the top bar folds the navigation away. A narrow window has
// no room to keep it open: there it starts folded, opens over the page, and
// closes again once a link is followed.
const narrow = window.matchMedia('(max-width: 1099px)');

function navIsOpen() {
  return narrow.matches ? document.body.classList.contains('nav-open') : !document.body.classList.contains('nav-closed');
}

function setNav(open) {
  document.body.classList.toggle(narrow.matches ? 'nav-open' : 'nav-closed', narrow.matches ? open : !open);
  if (!narrow.matches) { try { window.localStorage.setItem('atima.nav', open ? 'open' : 'closed'); } catch { /* no storage: not remembered */ } }
  const toggle = topbar.querySelector('.nav-toggle');
  if (toggle) toggle.setAttribute('aria-expanded', String(navIsOpen()));
  // Opened over the page, it is where the keyboard goes next; closed, back to the button.
  if (narrow.matches) (open ? sidebar.querySelector('#nav-guided a.active, #nav-links a.active, #nav-guided a') : toggle)?.focus();
}

function startNav() {
  let stored = null;
  try { stored = window.localStorage.getItem('atima.nav'); } catch { /* no storage */ }
  document.body.classList.toggle('nav-closed', stored === 'closed');
  document.getElementById('nav-backdrop').addEventListener('click', () => setNav(false));
  sidebar.addEventListener('click', e => { if (narrow.matches && e.target.closest('#nav-guided a, #nav-links a')) setNav(false); });
  window.addEventListener('keydown', e => { if (e.key === 'Escape' && narrow.matches && navIsOpen()) setNav(false); });
  narrow.addEventListener('change', () => { document.body.classList.remove('nav-open'); setNav(navIsOpen()); });
}

function markNav() {
  // The page, whatever settings the address carries after it.
  const { page, arg } = A.parseHash(window.location.hash);
  const here = A.buildHash(page, arg);
  // A guided workflow's questions and steps are under Guided Analysis.
  const top  = page === 'guided' ? A.buildHash(page) : here;
  for (const a of sidebar.querySelectorAll('a.nav-link')) {
    const on = a.dataset.hash === here || a.dataset.hash === top;
    a.classList.toggle('active', on);
    if (on) { a.setAttribute('aria-current', 'page'); const group = a.closest('details'); if (group) group.open = true; }
    else a.removeAttribute('aria-current');
  }
}


//_____________________________________________________________________________
// The account, in the top right corner: "Sign in" for a visitor, and for
// someone signed in their name, which opens a menu. A copy without
// accounts says so in the same place.

/** A person's initials, for the round mark beside their name. */
function initials(name) {
  const words = String(name || '').trim().split(/\s+/).filter(Boolean);
  return ((words[0] || '?')[0] + (words.length > 1 ? words[words.length - 1][0] : '')).toUpperCase();
}

function accountControl(conf) {

  const places = [
    { label: 'My projects', icon: 'folder-open', onclick: () => openPart('projects') },
    conf.legacy && store.hasAccount() ? { label: 'Import older projects', icon: 'file-import', href: '#/legacy' } : null,
    // The AI apps that use ATIMA for this person, and what they changed.
    { label: conf.auth === 'oidc' ? 'Connected apps' : 'AI apps', icon: 'plug', href: '#/apps' },
    { label: 'Privacy and terms', icon: 'shield-halved', href: '#/privacy' } ];

  // No accounts: this copy has one user, the person at this computer.
  if (conf.auth !== 'oidc')
    return menu({
      label: 'This copy of ATIMA', kind: 'account-button',
      face: [h('span.avatar', icon('laptop')), h('span.account-name', 'Local')],
      header: [h('strong', 'This computer only'),
        h('span', 'This copy of ATIMA runs on your computer and has no accounts. Your projects stay here.')],
      items: places });

  // A visitor. Signing in is also how an account is made: the first time,
  // the sign-in provider's details become the account.
  if (conf.is_guest)
    return h('div.account',
      button('Sign in', signIn, { icon: 'right-to-bracket', kind: 'signin',
        title: 'Sign in, or create an account, with your institution or ORCID' }));

  // Signed in. The name comes from the identity provider: text, never HTML.
  // The rest of what the server knows about the person is fetched when the
  // menu first opens.
  let details = null;
  const about = h('div.account-about');
  const showAbout = () => fill(about, details ? [
    details.email ? h('span', details.email) : null,
    details.affiliation ? h('span', details.affiliation) : null,
    details.issuer ? h('span.hint', `Signed in through ${String(details.issuer).replace(/^https?:\/\//, '').replace(/\/.*$/, '')}`) : null ] : null);

  return menu({
    label: `Account: ${conf.full_name}`, kind: 'account-button',
    face: [h('span.avatar', initials(conf.full_name)), h('span.account-name', conf.full_name)],
    header: () => {
      if (!details) call('/api/account/details').then(d => { details = d; showAbout(); }).catch(() => {});
      showAbout();
      return [h('strong', conf.full_name), conf.is_admin ? h('span.tag', 'Administrator') : null, about];
    },
    items: [...places, 'divider', { label: 'Sign out', icon: 'right-from-bracket', onclick: signOut }] });
}


//_____________________________________________________________________________
// The bar across the top: the open project and the account.

function buildTopbar() {

  const biom = shownBiom();
  const conf = store.get('conf');

  const account = accountControl(conf);

  fill(topbar,
    h('button.nav-toggle', { type: 'button', title: 'Show or hide the navigation', 'aria-label': 'Navigation',
      'aria-controls': 'nav', 'aria-expanded': String(navIsOpen()), onclick: () => setNav(!navIsOpen()) }, icon('bars')),
    // The open project: its title and a cog, one button that opens its
    // settings (`settings.js`), framed while the pointer or the keyboard is
    // on it; then the save button and its menu (`save.js`).
    biom ? h('div.topbar-project',
      h('button.project-settings', { type: 'button', title: `${biom.title}: project settings`, 'aria-label': `Project settings: ${biom.title}`,
        onclick: () => openSettings() }, h('span.project-title', biom.title), icon('gear', 'project-cog')),
      saveControl(biom, buildTopbar)) : h('span.topbar-project', h('span.project-title', 'No project is open')),
    h('span.topbar-space'),
    button('Upload', () => openUpload(), { icon: 'upload', kind: 'on-dark', title: 'Make a new project from your files' }),
    button('Projects', () => openPart('projects'), { icon: 'folder-open', kind: 'on-dark', title: 'Your projects and the public ones' }),
    account);
}


//_____________________________________________________________________________
// Showing pages

function showPage() {
  const route = A.parseHash(window.location.hash);
  const page  = pages[route.page] || pages.home;
  if (current && current.destroy) current.destroy();
  store.set('route', { page: route.page, arg: route.arg });
  if (route.page === 'page' && route.arg) visited(route.arg);
  main.scrollTop = 0;
  fill(main);
  main.dataset.page = route.page;
  try { current = page.show(main, route.arg, route.state) || {}; }
  catch (err) { current = {}; fill(main, h('p.empty', 'This page could not be shown.')); showError(err); }
  markNav();
}

// While a new project is being made from the user's files (`upload.js`),
// the session's project is the new one, but the page, the bar and the
// address stay with the one that was open, until the steps end: then they
// follow whichever project is open.
let held = null;   // {before, hash}: the project and the address when the steps began

/** The project the bar shows: the one that was open while the steps hold it. */
function shownBiom() { return held ? held.before : store.get('biom'); }

function holdPage(on) {
  if (on) { if (!held) held = { before: store.get('biom'), hash: window.location.hash }; return; }
  if (!held) return;
  const { before, hash } = held;
  held = null;
  // The steps sent the tab to another page (the new project's first): it
  // is shown with the project, and the page that was there need not follow.
  projectChanged(store.get('biom'), before, { page: window.location.hash === hash });
}

/** The project changed: keep the address, the bar, the navigation and the page in step. */
function projectChanged(biom, before, { page = true } = {}) {

  if (!biom || held) return;

  // The address names the open project, by a key that is safe to show.
  const path = `/${biom.project_key}`;
  if (window.location.pathname !== path)
    window.history.replaceState(null, '', path + window.location.hash);
  document.title = `${biom.title} | ATIMA`;

  // The navigation says which pages the project can use.
  if (store.get('schema')) { buildNav(); markNav(); }

  if (!current) return;
  buildTopbar();
  if (!page) return;
  // While the settings are open, the page behind waits, and follows once
  // when they close (`pageHeld()`), however many changes were made there.
  if (store.get('pageHold')) { if (!pending) pending = { before }; return; }
  if (current.onBiom) current.onBiom(biom, before); else showPage();
}

let pending = null;   // {before}: the project before the first change the page has not followed

/** The settings closed: the page follows what changed while they were open, once. */
function pageHeld(on) {
  if (on || !pending) return;
  const { before } = pending;
  pending = null;
  const biom = store.get('biom');
  if (!current || !biom || held) return;
  if (current.onBiom) current.onBiom(biom, before); else showPage();
}


//_____________________________________________________________________________
// Start

// Errors in the page's own code, and failed requests that nothing caught,
// would only reach the console: show them, with where to report them.
// Errors from other scripts (a browser extension's) are not ours to show.
window.addEventListener('error', e => {
  if (!e.filename || !e.filename.startsWith(`${window.location.origin}/www/`)) return;
  showCrash(e.error || e.message);
});
window.addEventListener('unhandledrejection', e => showCrash(e.reason));

async function start() {
  let session;
  try {
    [session] = await Promise.all([startSession(), loadSchema()]);
  } catch (err) {
    fill(main, h('div.page.narrow', h('h1', 'ATIMA could not start'),
      h('p', isFailure(err) ? errorText(err) : err.message || 'The server did not answer.'),
      isFailure(err) ? bugReport(err) : err.id ? h('p.hint', `Error id: ${err.id}`) : null,
      button('Try again', () => window.location.reload(), { icon: 'rotate-right', kind: 'primary' })));
    return;
  }

  store.on('biom', projectChanged);
  store.on('wizard', holdPage);
  store.on('pageHold', pageHeld);
  store.on('conf', () => { buildNav(); buildTopbar(); markNav(); loadStars(); });
  store.on('stars', markStars);

  // Back from signing in: the page this tab showed, and what was kept.
  afterSignIn(session);
  followSignIns();

  // The user's stars, before a page opens on a starred plot.
  await loadStars();

  buildNav();
  startNav();
  // The search box above the navigation. Its shortcut opens the navigation
  // when it is folded away; on a narrow screen, it closes again once a
  // result is chosen, as it does after a link.
  startSearch(document.getElementById('nav-search'), {
    openNav: () => { if (!navIsOpen()) setNav(true); },
    onGo:    () => { if (narrow.matches) setNav(false); } });
  current = {};
  // With a project open, this shows the page as well; showing it twice
  // would send an analysis page's requests twice (`pages/analysis.js`).
  projectChanged(store.get('biom'), null);
  if (!store.get('biom')) showPage();

  window.addEventListener('hashchange', showPage);
  startHeartbeat();

  // An import from an older atima may be running on the server, started
  // from this tab or another: follow it from whichever page is open.
  if (store.get('conf').legacy && store.hasAccount()) legacy.watchImport();

  // Just signed in, with an address that had projects in an older
  // installation: offer to bring them over, once.
  if (store.get('conf').legacy_offer && store.hasAccount()) legacy.offerImport();

  // A file dropped anywhere on the page starts a new project with it
  // (`upload.js`). Over a dialog it is not taken, nor opened by the browser.
  const hasFile = e => e.dataTransfer && [...e.dataTransfer.types].includes('Files');
  window.addEventListener('dragover', e => { if (hasFile(e)) { e.preventDefault(); document.body.classList.add('dropping'); } });
  window.addEventListener('dragleave', e => { if (!e.relatedTarget) document.body.classList.remove('dropping'); });
  window.addEventListener('drop', e => {
    document.body.classList.remove('dropping');
    if (!hasFile(e)) return;
    e.preventDefault();
    if (document.querySelector('dialog[open]')) return;
    if (e.dataTransfer.files.length) openUpload(e.dataTransfer.files);   // several: the first step says to choose one
  });
}

start();
watchLabels();
