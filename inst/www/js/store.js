// The application's state, in one place. Nothing else keeps a copy of what
// the server said: pages read from here and subscribe to the keys they show.
//
//   conf        who the browser is: {auth, user_id, full_name, is_guest, is_admin,
//               legacy}; on a shared server also {session_hours, guest_days}
//               and, when set, {operator, contact}
//   biom        the open project: title, keys, permissions, its state (`state`,
//               in force; `stored`, as confirmed; `preparation`, in words)
//               and the summary of its data (fields, ranks, taxa, tree,
//               depths, detected)
//   tree        the project tree: {public: [nodes], private: [nodes]}
//   schema      the answer of /api/schema, fetched once per page load: the
//               areas and their pages, and the versions
//   sessionKey  this tab's session key
//   pages       each analysis page's settings, by page id, as `pages/analysis.js`
//               keeps them: {values, on, plot, plotValues, preparation, second, split}
//   route       the page on screen: {page, arg}
//   stars       the pages and plots the user starred (`stars.js`):
//               {pages: [page id], plots: ["page|step/type"]}
//   wizard      true while a new project is being made from the user's files
//               (`upload.js`): the page on screen stays with the project
//               that was open until then (main.js)
//   prefs       the person's preferences, as the session brought them
//               (`js/prefs.js`, R/prefs.R): {key: value}
//   pageHold    true while the settings are open: the page behind follows
//               their changes once, when they close (main.js)

const state = {
  conf: null, biom: null, tree: { public: [], private: [] }, schema: null, sessionKey: null,
  pages: {}, route: { page: 'home', arg: null }, wizard: false, pageHold: false, prefs: null, stars: { pages: [], plots: [], choices: [] },
};

const listeners = new Map();   // key -> Set of functions

/** Read a value. */
export function get(key) { return state[key]; }

/** Replace a value and tell whoever subscribed to it. */
export function set(key, value) {
  if (!(key in state)) throw new Error(`Unknown state key: ${key}`);
  const before = state[key];
  state[key] = value;
  for (const fn of [...(listeners.get(key) || [])]) fn(value, before);
}

/**
 * Subscribe to changes of one or more keys.
 * @return {function} Call it to unsubscribe.
 */
export function on(keys, fn) {
  keys = [].concat(keys);
  for (const key of keys) {
    if (!listeners.has(key)) listeners.set(key, new Set());
    listeners.get(key).add(fn);
  }
  return () => keys.forEach(key => listeners.get(key).delete(fn));
}

/** May the caller do things only people with an account can? */
export function hasAccount() { return !!state.conf && !state.conf.is_guest; }

/** Does this server have accounts at all? */
export function hasAccounts() { return !!state.conf && state.conf.auth === 'accounts'; }


/**
 * The project's state in force, to send back changed (`/api/project/state`):
 * without the rank when it is atima's choice (the stored state has none),
 * so that it stays atima's (R/project-state.R, `auto_rank()`).
 */
export function stateToSend(biom = state.biom) {
  const out  = structuredClone((biom && biom.state) || {});
  const kept = ((biom && biom.stored) || {}).preparation || {};
  if (out.preparation && !kept.rank) delete out.preparation.rank;
  return out;
}
