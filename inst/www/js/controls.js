// The one renderer of an analysis page's controls. It reads a control's
// description from the page schema (mieco's own, `schema.js`) and builds
// an editor for it by `type`; nothing here knows any particular mieco
// function or argument.
//
// A control is one line: its label on the left, its value on the right,
// with mieco's description as the tooltip of a help icon. It takes more
// lines only while it holds several values. An editor reports the value
// to send, or UNSET when the user is back at the default, in which case
// the argument is left out of the request. A control that has no effect
// for the other settings stays visible, dimmed, saying why.

import { h, icon, newId } from './dom.js';
import { picker } from './widgets.js';
import * as S from './schema.js';

export const UNSET = undefined;
const noDot = text => S.plain(text).replace(/\.$/, '');


//_____________________________________________________________________________
// The row every control is built on

/**
 * One control: a line with the label on the left, the editor on the right
 * and room for a reset button at the edge; under it, whatever needs lines
 * of its own (`more`).
 * @return {{el, body, more}}
 */
export function controlRow({ id, label, help = null, reset = null }) {
  const row = {
    body: h('div.control-body'),
    more: h('div.control-more'),
  };
  row.el = h('div.control',
    h('div.control-row',
      h('div.control-name',
        h('label.control-label', { for: id, id: `${id}-label`, title: label }, label),
        help ? h('span.control-help', { title: help, tabindex: 0, role: 'img', 'aria-label': help }, icon('circle-question')) : null),
      row.body,
      reset ? h('button.control-reset', { type: 'button', title: reset.title, onclick: reset.onclick }, icon('rotate-left')) : null),
    row.more);
  return row;
}


//_____________________________________________________________________________
// Editors, by type. Each is called as `editor(p, env, value, emit, id)`,
// where `value` is what the user set (or UNSET) and `env` has the open
// project (`biom`), the features the page's rank has (`features`) and the
// value of another control of the same list (`sibling(name)`). It
// returns an element, or `{inline, below}`, or null for a control the
// browser cannot set.

/** A native drop-down over options `{value, label, title, disabled, group}`. */
// Choices that are in the result drawn (mieco's `choices_in`), once a run
// has said what they are (`env.choices`): one, or several where mieco takes
// several. `null` until then, and the control is the plain one.
function fromResult(p, env, value, emit, id) {
  const listed = p.choices_in && env.choices ? env.choices[p.name] : null;
  if (!Array.isArray(listed) || !listed.length) return null;
  const def = S.defaultOf(p);
  if (p.max_n === 1) {
    const opts = [{ value: def, label: describe(p, def), title: p.null ? noDot(p.null) : null }]
      .concat(listed.filter(c => !S.same(c, def)).map(c => ({ value: c, label: String(c) })));
    return dropdown(opts, value === UNSET ? def : value, v => emit(S.same(v, def) ? UNSET : v), id);
  }
  const el = picker({
    id, multiple: true, placeholder: p.null ? noDot(p.null) : 'None',
    options: listed.map(c => ({ value: c, label: String(c) })),
    value: Array.isArray(value) ? value : (value === UNSET || value === null ? [] : [value]),
    onchange: v => emit(v.length ? v : UNSET) });
  return { inline: el, below: el.chips };
}

function dropdown(options, value, onchange, id) {
  const el = h('select', { id, onchange: () => onchange(options[el.selectedIndex].value) });
  let group = null, parent = el;
  for (const o of options) {
    if ((o.group || null) !== group) {
      group  = o.group || null;
      parent = group ? el.appendChild(h('optgroup', { label: group })) : el;
    }
    parent.append(h('option', { title: o.title || null, disabled: !!o.disabled }, o.label));
  }
  el.selectedIndex = Math.max(0, options.findIndex(o => S.same(o.value, value)));
  el.title = options.length ? (options[el.selectedIndex].title || options[el.selectedIndex].label) : '';
  return el;
}

/**
 * What a default reads as, short. mieco's null text "Allowed." (its word
 * when the help says nothing of what NULL does) reads as "Default".
 */
function describe(p, v) {
  if (v === null || v === undefined) {
    if (!p.null) return 'None';
    const text = noDot(p.null);
    return text === 'Allowed' ? 'Default' : (text.length <= 18 ? text : 'None');
  }
  if (v === true) return 'Yes';
  if (v === false) return 'No';
  if (Array.isArray(v)) return v.join(', ');
  const c = (p.choices || []).find(x => S.choiceId(x) === v);
  return c && typeof c === 'object' ? c.name : String(v);
}

/** A number box: empty is the default. */
function numberBox(p, value, emit, id, integer) {
  const def = S.defaultOf(p);
  const el  = h('input', {
    id, type: 'number', min: p.min, max: p.max, step: integer ? 1 : 'any',
    value: typeof value === 'number' ? value : '',
    placeholder: def === null ? '' : String(def),
    oninput: () => {
      const text = el.value.trim(), n = Number(text);
      const bad = text !== '' && (!Number.isFinite(n) || (integer && !Number.isInteger(n)) ||
        (p.min !== undefined && (p.exclusive_min ? n <= p.min : n < p.min)) ||
        (p.max !== undefined && (p.exclusive_max ? n >= p.max : n > p.max)));
      el.classList.toggle('invalid', bad);
      el.setAttribute('aria-invalid', String(bad));
      if (!bad) emit(text === '' || n === def ? UNSET : n);
    } });
  return el;
}

/**
 * A text box for several numbers, "1, 2". A default of several numbers is
 * shown as the text, so that an empty box means none (sent as null).
 */
function numbersBox(p, value, emit, id, integer) {
  const def  = S.defaultOf(p);
  const many = Array.isArray(def) && def.length > 0;
  const el   = h('input', {
    id, type: 'text', value: Array.isArray(value) ? value.join(', ') : (value === UNSET && many ? def.join(', ') : ''),
    placeholder: value === null || many ? 'None' : (def === null ? '' : String(def)),
    oninput: () => {
      const text = el.value.trim();
      const ns   = text === '' ? [] : text.split(/[\s,]+/).map(Number);
      const bad  = ns.some(n => !Number.isFinite(n) || (integer && !Number.isInteger(n)) || (p.min !== undefined && n < p.min));
      el.classList.toggle('invalid', bad);
      if (bad) return;
      if (ns.length === 0) emit(many ? null : UNSET);
      else emit(S.same(ns, def) ? UNSET : ns);
    } });
  return el;
}

const editors = {

  choice(p, env, value, emit, id) {
    const def = S.defaultOf(p);
    // A plain list of words, which may also take a yes/no (`spiders`).
    const opts = (p.choices || []).map(c => ({ value: S.choiceId(c), label: typeof c === 'object' ? c.name : String(c) }));
    if (!opts.some(o => S.same(o.value, def)))
      opts.unshift({ value: def, label: describe(p, def), title: p.null ? noDot(p.null) : null });
    if (p.null !== undefined && def !== null) opts.push({ value: null, label: describe(p, null), title: noDot(p.null) });
    return dropdown(opts, value === UNSET ? def : value, v => emit(S.same(v, def) ? UNSET : v), id);
  },

  logical(p, env, value, emit, id) {
    const def = S.defaultOf(p);
    return h('input', { id, type: 'checkbox', checked: value === UNSET ? def === true : value === true,
      onchange: e => emit(e.target.checked === (def === true) ? UNSET : e.target.checked) });
  },

  // One number, or several where mieco takes several (no `max_n` of 1).
  number(p, env, value, emit, id) {
    const listed = fromResult(p, env, value, emit, id);
    if (listed) return listed;
    if (p.max_n === 1) return numberBox(p, value, emit, id, false);
    return numbersBox(p, value, emit, id, false);
  },

  // One number, or several where mieco takes several (no `max_n` of 1).
  integer(p, env, value, emit, id) {
    if (p.max_n === 1) return numberBox(p, value, emit, id, true);
    return numbersBox(p, value, emit, id, true);
  },

  string(p, env, value, emit, id) {
    const def = S.defaultOf(p);
    const listed = fromResult(p, env, value, emit, id);
    if (listed) return listed;
    return h('input', { id, type: 'text', value: typeof value === 'string' ? value : '',
      placeholder: def === null ? (p.null ? 'auto' : '') : String(def), title: p.note ? noDot(p.note) : null,
      oninput: e => { const v = e.target.value.trim(); emit(v === '' ? UNSET : v); } });
  },

  // One metadata column.
  samples(p, env, value, emit, id) {
    const def  = S.defaultOf(p);
    const cols = S.columns(env.biom, p.class || 'any');
    // A column the step cannot do without has no "None": it asks for one,
    // and until one is chosen the page says what to set (`needs`).
    const opts = [p.required
      ? { value: null, label: 'Choose a column…', title: 'Choose a column: this step needs one.' }
      : { value: null, label: 'None', title: p.null ? noDot(p.null) : null }]
      .concat(cols.map(c => ({ value: c.name, label: c.name, title: `${c.name} (${c.cls})` })));
    const shown = value === UNSET ? def : value;
    // A column a role gives (time points as numbers, say) is shown even when
    // its class is not the one the control asks for.
    const other = typeof shown === 'string' && !cols.some(c => c.name === shown)
      ? S.columns(env.biom).find(c => c.name === shown) : null;
    if (other) opts.push({ value: other.name, label: other.name, title: `${other.name} (${other.cls})` });
    return dropdown(opts, shown, v => emit(S.same(v, def) ? UNSET : v), id);
  },

  // Values of the column another control of the step names (`of`, such as
  // the control group among the groups): one, or several where mieco takes
  // several. Until that column is chosen there is nothing to choose from.
  // A value the column does not have (the column was changed since) is
  // still shown, and the server says what to change.
  levels(p, env, value, emit, id) {
    const def    = S.defaultOf(p);
    const column = env.sibling ? env.sibling(p.of) : null;
    const col    = typeof column === 'string' ? S.columns(env.biom).find(c => c.name === column) : null;
    const levels = col ? col.levels.map(String) : [];
    const shown  = value === UNSET ? def : value;
    if (p.max_n === 1) {
      const first = def === null && p.required
        ? { value: null, label: col ? 'Choose a value…' : 'Choose a column first', title: col ? `Choose one of the values of ${column}.` : `Choose a column under the control '${p.of}' first.` }
        : { value: def, label: describe(p, def), title: p.null ? noDot(p.null) : null };
      const opts = [first].concat(levels.filter(l => !S.same(l, def)).map(l => ({ value: l, label: l })));
      if (typeof shown === 'string' && !opts.some(o => S.same(o.value, shown)))
        opts.push({ value: shown, label: shown, title: `${column || p.of} has no value ${shown}` });
      return dropdown(opts, shown, v => emit(S.same(v, def) ? UNSET : v), id);
    }
    const el = picker({
      id, multiple: true, placeholder: col ? 'None' : 'Choose a column first',
      options: levels.map(l => ({ value: l, label: l })),
      value: Array.isArray(shown) ? shown : [],
      onchange: v => emit(v.length ? v : UNSET) });
    return { inline: el, below: el.chips };
  },

  // Several metadata columns. A default (from the roles) is shown; clearing
  // it sends none.
  columns(p, env, value, emit, id) {
    const cols = S.columns(env.biom, p.class || 'any');
    const def  = [].concat(S.defaultOf(p) ?? []);
    const el = picker({
      id, multiple: true, placeholder: 'None',
      options: cols.map(c => ({ value: c.name, label: c.name, note: c.cls })),
      value: Array.isArray(value) ? value : (value === null ? [] : def),
      onchange: v => emit(S.same(v, def) ? UNSET : (v.length ? v : (def.length ? null : UNSET))) });
    return { inline: el, below: el.chips };
  },

  // Features, at the page's rank.
  features(p, env, value, emit, id) {
    const el = picker({
      id, multiple: true, placeholder: p.placeholder || 'None',
      options: (env.features || []).map(f => ({ value: f, label: f })),
      value: Array.isArray(value) ? value : [],
      onchange: v => emit(v.length ? v : UNSET) });
    return { inline: el, below: el.chips };
  },

  // A rank of the project's taxonomy coarser than the page's (`env.ranks`).
  rank(p, env, value, emit, id) {
    const def  = S.defaultOf(p);
    const opts = [{ value: null, label: describe(p, null), title: p.null ? noDot(p.null) : null }]
      .concat((env.ranks || []).map(r => ({ value: r, label: r })));
    return dropdown(opts, value === UNSET ? def : value, v => emit(S.same(v, def) ? UNSET : v), id);
  },

  // Named sets of metadata columns, one picker for each set (at most
  // `max_n`); each set is named by its columns. A set left empty is not
  // sent, and mieco says how many it needs.
  column_sets(p, env, value, emit, id) {
    const cols = S.columns(env.biom, p.class || 'any');
    const sets = value && typeof value === 'object' && !Array.isArray(value) ? Object.values(value).map(s => [].concat(s)) : [];
    while (sets.length < (p.max_n || 4)) sets.push([]);
    const send = () => {
      const out = {};
      for (const s of sets.filter(x => x.length)) {
        let name = s.join(' + ');
        while (Object.prototype.hasOwnProperty.call(out, name)) name += '′';
        out[name] = s;
      }
      emit(Object.keys(out).length ? out : UNSET);
    };
    const rows = sets.map((s, i) => {
      const el = picker({
        id: i === 0 ? id : newId('set'), multiple: true, placeholder: `Set ${i + 1}: none`, label: `Set ${i + 1}`,
        options: cols.map(c => ({ value: c.name, label: c.name, note: c.cls })),
        value: s, onchange: v => { sets[i] = v; send(); } });
      return h('div.column-set', h('span.column-set-label', `Set ${i + 1}`), el, el.chips);
    });
    return { inline: h('span.hint', `${sets.filter(s => s.length).length} chosen`), below: h('div.column-sets', rows) };
  },

  // A model of the samples, as a formula over the columns.
  model(p, env, value, emit, id) {
    return h('input', { id, type: 'text', value: typeof value === 'string' ? value : '', placeholder: '~ a + b',
      title: 'A formula over the metadata columns, such as ~ treatment + age. Names with spaces go in backticks.',
      oninput: e => { const v = e.target.value.trim(); emit(v === '' || v === '~' ? UNSET : v); } });
  },
};


//_____________________________________________________________________________
// Controls

/**
 * One control.
 * @param {object} p        The control's description.
 * @param {object} opts     `value` (the user's, or UNSET), `set(value)`,
 *                          `active`, `why` (when it has no effect), `env`.
 * @return {HTMLElement|null} null for a control the browser cannot set.
 */
export function control(p, { value, set, active = true, why = null, env }) {
  const editor = editors[p.type];
  if (!editor) return null;
  const id   = newId('ctl');
  const help = [noDot(p.desc), p.wired ? 'Its default comes from the project\'s roles.' : null,
    p.wired_note ? noDot(p.wired_note) : null, why].filter(Boolean).join('. ');
  const row  = controlRow({
    id, label: p.label || p.name, help: help ? `${help}.` : null,
    reset: value === UNSET ? null : { title: 'Back to the default', onclick: () => set(UNSET) } });
  const ed = editor(p, env, value, set, id);
  if (ed === null) return null;
  if (ed instanceof Node) row.body.append(ed);
  else { row.body.append(ed.inline); if (ed.below) row.more.append(ed.below); }
  if (!active) row.el.classList.add('inactive');
  row.el.dataset.param = p.name;
  return row.el;
}

/**
 * The selector of a step: mieco's methods, metrics or tests, recommended
 * first, those this project cannot use disabled with the reason as their
 * tooltip. Under it, what the chosen one is for (`use_when`) and, if the
 * preparation makes it doubtful, the warning.
 */
export function selector(p, { value, set }) {
  const id     = newId('sel');
  const groups = S.choiceGroups(p);
  const opts   = groups.flatMap(g => g.choices.map(c => ({
    value: c.id, group: g.label, disabled: !!c.disabled,
    label: c.disabled ? `${c.name} (not available)` : c.warn ? `${c.name} ⚠` : c.name,
    title: c.disabled || c.warn || c.help || c.name })));
  const def    = S.defaultOf(p);
  const now    = value === UNSET ? def : value;
  const choice = groups.flatMap(g => g.choices).find(c => c.id === now);
  // A selector that also takes NULL (mieco's `null`) offers it as one more
  // choice, which mieco's note describes.
  if (p.null !== undefined) {
    const text = noDot(p.null).replace(/^Default:?\s*(\(NULL\):?)?\s*/, '');
    opts.unshift({ value: null, label: text.length <= 18 ? text : 'Automatic', title: noDot(p.null) });
  }
  const row    = controlRow({ id, label: p.label, help: `${noDot(p.desc)}.`,
    reset: value === UNSET ? null : { title: 'Back to the default', onclick: () => set(UNSET) } });
  row.body.append(dropdown(opts, now, v => set(v === def ? UNSET : v), id));
  if (choice && choice.help) row.more.append(h('p.control-note', choice.help));
  if (choice && choice.warn) row.more.append(h('p.control-warn', icon('triangle-exclamation'), ' ', choice.warn));
  const off = groups.flatMap(g => g.choices).filter(c => c.disabled);
  if (off.length) row.more.append(h('p.control-note.dim', { title: [...new Set(off.map(c => c.disabled))].join(' ') },
    `${off.length} not available for this project (hover to see why).`));
  row.el.classList.add('selector');
  row.el.dataset.param = p.name;
  return row.el;
}

/**
 * A list of controls, with the ones that have no effect last, under
 * "Not used with these settings".
 * @param {Array<{p, active, why}>} items  From `stepControls()` or `plotControls()`.
 * @param {object} values   The user's values, by control.
 * @param {function} set    `set(name, value)`.
 * @param {object} env      As for `control()`.
 * @param {string|null} skip  A control not to draw here (the selector).
 */
export function controlList(items, values, set, env, skip = null) {
  const on = [], off = [];
  // The value of another control of the same list (a column whose values a
  // `levels` control offers).
  const sibling = name => { const it = items.find(i => i.p.name === name); return it ? S.valueOf(it.p, values) : null; };
  for (const { p, active, why } of items) {
    if (p.name === skip) continue;
    const el = control(p, { value: values[p.name], set: v => set(p.name, v), active, why, env: { ...env, sibling } });
    if (el) (active ? on : off).push(el);
  }
  return h('div.controls', on,
    off.length ? h('details.inactive-list', h('summary', `Not used with these settings (${off.length})`), off) : null);
}

