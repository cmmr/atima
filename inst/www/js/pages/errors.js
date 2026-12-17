// "Errors": the errors that were ATIMA's own on this server, newest first,
// for its administrators (`POST /api/errors/list`, R/errors-record.R): the
// server's internal errors and the errors in the browser's own code. Each
// says who it happened to, the project they had open and where, and opens
// to everything the server kept: the report the user was shown, the calls,
// the SQL, the request's arguments and the project's state.
//
// Search finds an error by the id a user quotes, or the errors of someone
// who writes that ATIMA is broken, by their email address or name.
//
// Everything in a row came from users and their data: it is inserted as text.

import { h, fill, button, icon, debounce } from '../dom.js';
import { call } from '../api.js';
import { showError, spinner } from '../widgets.js';
import * as store from '../store.js';

function when(at) {
  const d = new Date(String(at).replace(' ', 'T') + (String(at).endsWith('Z') ? '' : 'Z'));
  return Number.isNaN(d.getTime()) ? String(at) : d.toLocaleString();
}

function pretty(text) {
  try { return JSON.stringify(JSON.parse(text), null, 2); } catch { return String(text ?? ''); }
}

/** One error, folded: a summary line that opens to all of it. */
function errorRow(e) {
  const who   = e.email || e.full_name || (e.user_id !== null && e.user_id !== undefined ? `user ${e.user_id}` : 'nobody signed in');
  const where = e.source === 'browser' ? `browser, ${e.page || 'no page'}` : (e.route || 'server');
  let details = {};
  try { details = JSON.parse(e.details || '{}') || {}; } catch { details = {}; }
  const { report, ...rest } = details;
  return h('details.error-entry',
    h('summary',
      h('span.error-when', when(e.at_utc)),
      h('code.error-id', e.error_id),
      h('span.error-who', who),
      h('span.error-where', where),
      h('span.error-message', e.message)),
    h('dl.error-facts',
      h('dt', 'Who'), h('dd', [e.full_name, e.email, e.user_id !== null && e.user_id !== undefined ? `(user ${e.user_id})` : null].filter(Boolean).join(' ') || 'Nobody signed in'),
      h('dt', 'Project'), h('dd', e.project ? `${e.project}${e.project_id ? ` (project ${e.project_id})` : ''}` : 'None open'),
      e.file ? [h('dt', 'Stored file'), h('dd', e.file)] : null,
      h('dt', 'Where'), h('dd', where),
      e.status ? [h('dt', 'Status'), h('dd', String(e.status))] : null,
      e.user_agent ? [h('dt', 'Browser'), h('dd', e.user_agent)] : null,
      h('dt', 'Message'), h('dd', e.message)),
    report ? [h('h3', 'The report the user was shown'), h('pre.error-text', report)] : null,
    h('h3', 'Everything kept'),
    h('pre.error-text', pretty(JSON.stringify(rest))));
}

export function show(container) {

  const conf = store.get('conf');

  if (conf.auth !== 'accounts' || !conf.usage || !conf.is_admin) {
    fill(container, h('div.page.narrow', h('h1', 'Errors'),
      h('p.empty', conf.auth !== 'accounts'
        ? 'This copy of ATIMA runs on your own computer. It keeps no record of errors: they are in its log.'
        : !conf.usage ? 'This server does not keep a record of errors.' : 'This page is for the administrators of this server.')));
    return {};
  }

  const search = h('input', { type: 'search', placeholder: 'Error id, email, name, project or message', 'aria-label': 'Search the errors' });
  const list   = h('div.error-list');
  const status = h('p.table-status');
  const more   = button('Older errors', () => load(true), { icon: 'chevron-down' });
  more.hidden  = true;

  let last = null, seq = 0, gone = false;

  async function load(older = false) {
    const mine = ++seq;
    if (!older) { fill(list, spinner('Loading the errors')); last = null; }
    more.disabled = true;
    let resp;
    try { resp = await call('/api/errors/list', { search: search.value.trim() || undefined, before: older ? last : undefined }); }
    catch (err) { if (!gone && mine === seq) { showError(err); fill(list, h('p.empty', 'The errors could not be loaded.')); } return; }
    finally { more.disabled = false; }
    if (gone || mine !== seq) return;
    const rows = resp.errors || [];
    if (!older) fill(list);
    list.append(...rows.map(errorRow));
    if (rows.length) last = rows[rows.length - 1].error_id;
    more.hidden = !resp.more;
    const n = list.querySelectorAll('.error-entry').length;
    status.textContent = n === 0
      ? (search.value.trim() ? 'No error matches.' : 'No errors have been recorded.')
      : `${n} error${n === 1 ? '' : 's'}${resp.more ? ' shown; there are older ones' : ''}.`;
  }

  const again = debounce(() => load(), 300);
  search.addEventListener('input', again);

  fill(container, h('div.page.errors-page',
    h('h1', 'Errors'),
    h('p.hint', 'The errors that were ATIMA\'s own on this server: failures of the server and of the page in the browser. ',
      'Each holds who it happened to, the project they had open and everything the server knew. ',
      `They are deleted after ${conf.usage_months || 25} months.`),
    h('div.table-tools', search, button('Refresh', () => load(), { icon: 'rotate-right' })),
    status, list, more));

  load();

  return { destroy() { gone = true; again.cancel(); } };
}
