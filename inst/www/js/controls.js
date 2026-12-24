// The one renderer of an analysis page's controls. It reads a control's
// description from the page schema (mieco's own, `schema.js`) and builds
// an editor for it by `type`; nothing here knows any particular mieco
// function or argument.
//
// A control is one line: its label on the left, its value on the right.
// The label is the control's short name (atima's, `R/controls.R`), and its
// tooltip says what the control does. It takes more lines only while it
// holds several values. An editor reports the value to send, or UNSET
// when the user is back at the default, in which case the argument is left
// out of the request. A control that has no effect with the other settings
// is not shown; those seldom changed are folded under "More options".

import { h, icon, newId } from './dom.js';
import { picker, tip } from './widgets.js';
import * as S from './schema.js';
import { modelProblem } from './model.js';
import { choiceStarred, toggleChoice } from './stars.js';

/**
 * A control's stars: its tests, methods or metrics (`choiceOption()`)
 * are starred by the control's name, in every page that has it.
 */
const starsOf = p => ({ on: v => choiceStarred(p.name, v), toggle: v => toggleChoice(p.name, v) });

export const UNSET = undefined;
const noDot = text => S.plain(text).replace(/\.$/, '');


//_____________________________________________________________________________
// The row every control is built on

/**
 * One control: a line with the label on the left, the editor on the right
 * and room for a reset button at the edge; under it, whatever needs lines
 * of its own (`more`). The label's tooltip is `help`, which screen readers
 * read as the description of the editor once it is in place (`describe()`,
 * for the element that has the `id`).
 * @return {{el, body, more, describe}}
 */
export function controlRow({ id, label, help = null, reset = null }) {
  const row = {
    body: h('div.control-body'),
    more: h('div.control-more'),
  };
  const name = h('label.control-label', { for: id, id: `${id}-label` }, label);
  if (help) tip(name, help);
  row.el = h('div.control',
    h('div.control-row',
      h('div.control-name', name, help ? h('span.sr-only', { id: `${id}-help` }, help) : null),
      row.body,
      reset ? h('button.control-reset', { type: 'button', title: reset.title, 'aria-label': reset.title, onclick: reset.onclick }, icon('rotate-left')) : null),
    row.more);
  row.describe = () => {
    const el = help ? row.el.querySelector(`[id="${CSS.escape(id)}"]`) : null;
    if (el) el.setAttribute('aria-describedby', `${id}-help`);
  };
  return row;
}


//_____________________________________________________________________________
// A control whose value atima or mieco chooses when the user does not
// (`S.isAuto()`) reads "auto", or "auto: <value>" once the value is known
// (`env.autoValue(p)`: a column from a role atima guessed or fell back on,
// at once; what mieco chose, once a run of these very settings says so).
// Picking a value, even the one chosen, makes it the user's, shown plainly;
// the "auto" choice, or an emptied box, gives it back.
const AUTO = '\u0000auto';
function autoText(p, env) {
  const v = env && env.autoValue ? env.autoValue(p) : null;
  return v === null || v === undefined || v === '' ? 'auto' : `auto: ${Array.isArray(v) ? v.join(', ') : v}`;
}

// Editors, by type. Each is called as `editor(p, env, value, emit, id)`,
// where `value` is what the user set (or UNSET) and `env` has the open
// project (`biom`), the features the page's rank has (`features`) and the
// value of each of the box's other controls (`value(name)`). It returns an
// element, or `{inline, below}`, or null for a control the browser cannot
// set.

// Choices that are in the result drawn, once a run has said what they are
// (`env.choices`): the values of a column of its table (mieco's
// `choices_in`), its columns (`choices_not`) or the names of one of its
// attributes (`choices_attr`, the settings a sensitivity analysis varied).
// One, or several where mieco takes several. `null` until then, and the
// control is the plain one.
function fromResult(p, env, value, emit, id) {
  const listed = (p.choices_in || p.choices_not || p.choices_attr) && env.choices ? env.choices[p.name] : null;
  if (!Array.isArray(listed) || !listed.length) return null;
  const def = S.defaultOf(p);
  if (p.max_n === 1) {
    // Nothing chosen is the result's own choice (the covariate of the groups);
    // or, where it must be chosen, asks for one.
    const own  = describe(p, def, env);
    const opts = [{ value: def, label: own !== 'None' ? own : p.null ? 'Automatic' : p.required ? 'Choose one\u2026' : own, title: p.null ? noDot(p.null) : null }]
      .concat(listed.filter(c => !S.same(c, def)).map(c => ({ value: c, label: String(c) })));
    const now  = value === UNSET ? def : value;
    const set  = v => emit(S.same(v, def) ? UNSET : v);
    // (A long list, of features, is one to search in.)
    return opts.length > 30 ? picker({ id, options: opts, value: now, onchange: set }) : dropdown(opts, now, set, id);
  }
  const el = picker({
    id, multiple: true, placeholder: p.null ? noDot(p.null) : 'None',
    options: listed.map(c => ({ value: c, label: String(c) })),
    value: Array.isArray(value) ? value : (value === UNSET || value === null ? [] : [value]),
    onchange: v => emit(v.length ? v : UNSET) });
  return { inline: el, below: el.chips };
}

/** A native drop-down over options `{value, label, title, disabled, group}`. */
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
function describe(p, v, env = null) {
  if (p.auto && v === 'auto') return autoText(p, env);
  if (v === null || v === undefined) {
    if (!p.null) return 'None';
    const text = noDot(p.null);
    return text === 'Allowed' ? 'Default' : (text.length <= 18 ? text : 'None');
  }
  if (v === true) return 'Yes';
  if (v === false) return 'No';
  if (Array.isArray(v)) return v.join(', ');
  const c = (p.choices || []).find(x => S.choiceId(x) === v);
  return c && typeof c === 'object' ? (c.short || c.name) : wordFor(p, v);
}

/** What a choice of plain words is called: atima's word for it (`word_labels`, `R/controls.R`), else mieco's. */
const wordFor = (p, v) => (p.word_labels || {})[v] || String(v);

/** A number box: empty is the default. */
function numberBox(p, value, emit, id, integer, env = null) {
  const def = S.defaultOf(p);
  const el  = h('input', {
    id, type: 'number', min: p.min, max: p.max, step: integer ? 1 : 'any', class: S.isAuto(p) ? 'auto' : '',
    value: typeof value === 'number' ? value : '',
    placeholder: def === null ? '' : describe(p, def, env),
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

/** The words a number control also takes (mieco's `choices` of a number), other than "auto". */
const wordsOf = p => (p.choices || []).filter(c => typeof c === 'string' && c !== 'auto');

/**
 * A number, or one of the words it may also be: a list of "Value" and the
 * words (named by `p.word_labels`, the server's), and the number box while
 * "Value" is chosen. Choosing a word sends it; "Value" with the box empty
 * is the default.
 */
function numberOrWord(p, value, emit, id, env = null) {
  const words  = wordsOf(p);
  const isWord = typeof value === 'string' && words.includes(value);
  const labels = p.word_labels || {};
  const opts   = [{ value: '', label: 'Value', title: 'A number' }]
    .concat(words.map(w => ({ value: w, label: labels[w] || w, title: p.note ? noDot(p.note) : null })));
  const select = dropdown(opts, isWord ? value : '', v => emit(v === '' ? UNSET : v), isWord ? id : newId('ctl'));
  if (isWord) return select;
  return h('span.number-or-word', numberBox(p, typeof value === 'number' ? value : UNSET, emit, id, false, env), select);
}

/**
 * A text box for several numbers, "1, 2". A default of several numbers is
 * shown as the text, so that an empty box means none (sent as null).
 */
function numbersBox(p, value, emit, id, integer, env = null) {
  const def  = S.defaultOf(p);
  const many = Array.isArray(def) && def.length > 0;
  const el   = h('input', {
    id, type: 'text', class: S.isAuto(p) ? 'auto' : '', value: Array.isArray(value) ? value.join(', ') : (value === UNSET && many ? def.join(', ') : ''),
    placeholder: value === null || many ? 'None' : (def === null ? '' : describe(p, def, env)),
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
    if (p.from === 'gradients') return gradientPicker(p, value, emit, id);
    // Several choices where mieco takes several and starts with several
    // (the patterns of an order-restricted test).
    if (p.vary || (p.max_n !== 1 && Array.isArray(S.defaultOf(p)))) return severalChoices(p, value, emit, id);
    const listed = fromResult(p, env, value, emit, id);
    if (listed) return listed;
    const def = S.defaultOf(p);
    // Choices from one of mieco's registries (a transform, say) have names
    // and say what they are for: a picker shows the short name, and in the
    // open list the long one and what it is for. A choice a rule refuses
    // with the other settings (`ruled`) is disabled, with mieco's reason.
    const ruled = c => (p.ruled && typeof S.choiceId(c) === 'string' && p.ruled[S.choiceId(c)]) || null;
    if ((p.choices || []).some(c => c !== null && typeof c === 'object')) {
      // An "auto" among named choices (the arrows' rank) says what it came to.
      const opts = p.choices.map(c => ({ ...(c !== null && typeof c === 'object'
        ? (S.choiceId(c) === 'auto' && p.auto ? { ...choiceOption(c), label: autoText(p, env) } : choiceOption(c))
        : { value: c, label: c === 'auto' && p.auto ? autoText(p, env) : String(c) }),
        ...(ruled(c) ? { disabled: ruled(c) } : {}) }));
      if (!opts.some(o => S.same(o.value, def)))
        opts.unshift({ value: def, label: describe(p, def, env), desc: p.auto ? noDot(p.auto) : p.null ? noDot(p.null) : null });
      if (p.null !== undefined && def !== null && !p.auto) opts.push({ value: null, label: describe(p, null), desc: noDot(p.null) });
      return picker({ id, wide: true, options: opts, value: value === UNSET ? def : value, star: starsOf(p),
        onchange: v => emit(S.same(v, def) ? UNSET : v) });
    }
    // A plain list of words, which may also take a yes/no (`spiders`).
    // "auto" among the words (t-SNE's gradient) reads as the others do.
    const opts = (p.choices || []).map(c => ({ value: c, label: c === 'auto' && p.auto ? autoText(p, env) : wordFor(p, c),
      disabled: !!ruled(c), title: ruled(c) ? `Not available: ${ruled(c)}` : null }));
    if (!opts.some(o => S.same(o.value, def)))
      opts.unshift({ value: def, label: describe(p, def, env), title: p.auto ? noDot(p.auto) : p.null ? noDot(p.null) : null });
    if (p.null !== undefined && def !== null && !p.auto) opts.push({ value: null, label: describe(p, null), title: noDot(p.null) });
    return dropdown(opts, value === UNSET ? def : value, v => emit(S.same(v, def) ? UNSET : v), id);
  },

  // A switch the project or the preparation cannot have on (`off`, the
  // server's reason) is shown off, and cannot be changed.
  logical(p, env, value, emit, id) {
    const def = S.defaultOf(p);
    return h('input', { id, type: 'checkbox', checked: p.off ? false : value === UNSET ? def === true : value === true, disabled: !!p.off,
      onchange: e => emit(e.target.checked === (def === true) ? UNSET : e.target.checked) });
  },

  // One number, or several where mieco takes several (no `max_n` of 1).
  // A number that may also be a word (`assoc_network()`'s threshold, which
  // takes "rmt") has the words beside the box.
  number(p, env, value, emit, id) {
    const listed = fromResult(p, env, value, emit, id);
    if (listed) return listed;
    if (p.max_n === 1 && wordsOf(p).length) return numberOrWord(p, value, emit, id, env);
    if (p.max_n === 1) return numberBox(p, value, emit, id, false, env);
    return numbersBox(p, value, emit, id, false, env);
  },

  // One number, or several where mieco takes several (no `max_n` of 1).
  integer(p, env, value, emit, id) {
    if (p.max_n === 1) return numberBox(p, value, emit, id, true, env);
    return numbersBox(p, value, emit, id, true, env);
  },

  string(p, env, value, emit, id) {
    // A plot's colors, when it is colored by a categorical column: set with
    // the palette button beside that column's control, not here.
    if (p.name === 'col' && env.groupColors) return null;
    const def = S.defaultOf(p);
    const listed = fromResult(p, env, value, emit, id);
    if (listed) return listed;
    return h('input', { id, type: 'text', value: typeof value === 'string' ? value : '', class: S.isAuto(p) ? 'auto' : '',
      placeholder: def === null ? (p.null ? 'auto' : '') : describe(p, def, env), title: p.note ? noDot(p.note) : null,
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
    // A column atima chose (a guessed role's, a fallback) reads "auto:
    // <column>"; the same column picked is the user's.
    const auto  = S.isAuto(p);
    if (auto) opts.unshift({ value: AUTO, label: autoText(p, env), title: 'Chosen automatically: pick a column to choose it yourself.' });
    const shown = value === UNSET ? (auto ? AUTO : def) : value;
    // A column a role gives (time points as numbers, say) is shown even when
    // its class is not the one the control asks for.
    const other = typeof shown === 'string' && shown !== AUTO && !cols.some(c => c.name === shown)
      ? S.columns(env.biom).find(c => c.name === shown) : null;
    if (other) opts.push({ value: other.name, label: other.name, title: `${other.name} (${other.cls})` });
    const select = dropdown(opts, shown, v => emit(v === AUTO ? UNSET : (!auto && S.same(v, def)) ? UNSET : v), id);
    if (!env.palette) return select;
    // Its colors and order (`js/palette.js`), for the column chosen: a
    // button of its own, which does not open the list.
    const col = shown === AUTO ? def : shown;
    const has = typeof col === 'string' && S.columns(env.biom).some(c => c.name === col);
    return h('span.with-palette', select,
      h('button.palette-btn', { type: 'button', disabled: !has, title: has ? `Colors and order of "${col}"` : 'Choose a column first',
        'aria-label': has ? `Colors and order of "${col}"` : 'Colors and order: choose a column first',
        onclick: e => { e.preventDefault(); e.stopPropagation(); if (has) env.palette(col); } }, icon('palette')));
  },

  // Levels of the page's split to draw (`panels`): those the last run found,
  // else the column's (`env.splitLevels`).
  split_levels(p, env, value, emit, id) {
    const el = picker({
      id, multiple: true, placeholder: p.null ? noDot(p.null) : 'All',
      options: (env.splitLevels || []).map(l => ({ value: l.name, label: l.name, note: l.note || null })),
      value: [].concat(value === UNSET || value === null ? [] : value).map(String),
      onchange: v => emit(v.length ? v : UNSET) });
    return { inline: el, below: el.chips };
  },

  // Several metadata columns. A default (from the roles) is shown; clearing
  // it sends none.
  columns(p, env, value, emit, id) {
    const cols = S.columns(env.biom, p.class || 'any');
    const def  = [].concat(S.defaultOf(p) ?? []);
    // Columns atima chose read "auto: <columns>" until some are picked.
    if (S.isAuto(p)) {
      const el = picker({
        id, multiple: true, placeholder: autoText(p, env),
        options: cols.map(c => ({ value: c.name, label: c.name, note: c.cls })),
        value: Array.isArray(value) ? value : [],
        onchange: v => emit(v.length ? v : UNSET) });
      return { inline: el, below: el.chips };
    }
    // What none chosen does, where it is not "None" (`step(columns)`: every
    // numeric column). A model of no columns (`constant`) is an option of
    // its own, sent as its formula, and lets go of the columns; choosing a
    // column lets go of it.
    // (So is a model given as a formula, by an app or an address.)
    const typed = typeof value === 'string' && value.startsWith('~') && !(p.constant && value === p.constant.value) ? { value, label: value } : null;
    const none1 = [typed, p.constant].filter(Boolean);
    const was   = Array.isArray(value) ? value : (value === null ? [] : none1.some(x => x.value === value) ? [value] : def);
    const el = picker({
      id, multiple: true, placeholder: p.none || 'None',
      options: none1.concat(cols.map(c => ({ value: c.name, label: c.name, note: c.cls }))),
      value: was,
      onchange: v => {
        const model = v.find(x => none1.some(n => n.value === x) && !was.includes(x));
        if (model !== undefined) return emit(model);
        const of = v.filter(x => !none1.some(n => n.value === x));
        emit(S.same(of, def) ? UNSET : (of.length ? of : (def.length ? null : UNSET)));
      } });
    return { inline: el, below: el.chips };
  },

  // Features, at the page's rank.
  features(p, env, value, emit, id) {
    // (Those of the result drawn, where a plot's argument picks among them.)
    const listed = fromResult(p, env, value, emit, id);
    if (listed) return listed;
    const el = picker({
      id, multiple: true, placeholder: p.placeholder || 'None',
      options: (env.features || []).map(f => ({ value: f, label: f })),
      value: Array.isArray(value) ? value : [],
      onchange: v => emit(v.length ? v : UNSET) });
    return { inline: el, below: el.chips };
  },

  // Levels of the column another control of the box names (`of`, such as
  // the groups of a contrast), at most as many as mieco takes (`max_n`):
  // choosing one more lets go of the first chosen.
  levels(p, env, value, emit, id) {
    const levels = S.levelsOf(p, env.biom, env.value || (() => null));
    if (!levels.length) return h('span.hint', { id }, 'None: choose the column first.');
    const max = p.max_n || Infinity;
    const el = picker({
      id, multiple: true, placeholder: p.null ? noDot(p.null) : 'None',
      options: levels.map(l => ({ value: l, label: String(l) })),
      value: [].concat(value === UNSET || value === null ? [] : value).filter(v => levels.includes(v)),
      onchange: v => {
        const kept = v.slice(-max);
        emit(kept.length ? (max === 1 ? kept[0] : kept) : UNSET);
      } });
    return { inline: el, below: el.chips };
  },

  // The levels of the column a step tests in their order, lowest first
  // (`R/level-order.R`): a list to arrange with its buttons, the keyboard
  // or by dragging. Until the user arranges it, it is the project's order;
  // an alphabetical one, which nobody chose, asks to be confirmed.
  level_order(p, env, value, emit, id) {
    const at  = env.value || (() => null);
    const col = S.orderColumn(at);
    if (!col) return h('span.hint', { id }, 'Choose the groups first.');
    const from   = (p.orders || {})[col];
    const levels = S.levelsOf(p, env.biom, at).map(String);
    if (from === 'numeric' || !levels.length) return h('span.hint', { id }, 'In numeric order.');
    const order = Array.isArray(value) ? value.map(String) : levels;
    const move  = (i, j) => {
      if (j < 0 || j >= order.length || i === j) return;
      const out = [...order];
      out.splice(j, 0, ...out.splice(i, 1));
      const to = document.activeElement && document.activeElement.dataset ? document.activeElement.dataset.move : null;
      emit(out);
      // The controls are drawn again: the focus follows the level moved.
      const row = document.querySelectorAll('.level-order > li')[j];
      const btn = to && row && (row.querySelector(`[data-move="${to}"]:not(:disabled)`) || row.querySelector('[data-move]:not(:disabled)'));
      if (btn) btn.focus({ preventScroll: true });
    };
    let held = null;
    const list = h('ol.level-order', { id, 'aria-label': `Levels of "${col}", lowest first` }, order.map((l, i) => {
      const name = l === '' ? '(empty)' : l;
      const step = (d, ico, say) => h('button.level-move', { type: 'button', dataset: { move: d < 0 ? 'up' : 'down' }, disabled: i + d < 0 || i + d >= order.length,
        title: say, 'aria-label': `${say}: ${name}`, onclick: () => move(i, i + d) }, icon(ico));
      const li = h('li', { draggable: 'true',
        ondragstart: e => { held = i; e.dataTransfer.effectAllowed = 'move'; e.dataTransfer.setData('text/plain', name); },
        ondragover: e => { if (held !== null) { e.preventDefault(); li.classList.add('over'); } },
        ondragleave: () => li.classList.remove('over'),
        ondrop: e => { e.preventDefault(); li.classList.remove('over'); if (held !== null) move(held, i); held = null; },
        ondragend: () => { held = null; } },
        h('span.level-name', { title: name }, name), step(-1, 'arrow-up', 'Move up'), step(1, 'arrow-down', 'Move down'));
      return li;
    }));
    const unsure = value === UNSET && from === 'sorted';
    return {
      inline: h('span.hint', value === UNSET ? (unsure ? 'Alphabetical' : 'The project\u2019s') : 'Yours'),
      below:  h('div.level-order-box', { class: unsure ? 'unsure' : null },
        unsure ? h('p.hint', 'Nobody has said that this is their order. Put the lowest first, or ',
          h('button.link-button', { type: 'button', onclick: () => emit([...order]) }, 'confirm it'), '.') : h('p.hint', 'Lowest first.'),
        list) };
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
    // Room for one more set than are chosen, and at least two, up to as
    // many as mieco takes: four for varpart(), twenty for
    // varpart_hierarchical(), whose rows would not fit.
    const max  = p.max_n || 4;
    const room = () => Math.min(max, Math.max(2, sets.filter(x => x.length).length + 1));
    while (sets.length < room()) sets.push([]);
    const send = () => {
      const out = {};
      for (const s of sets.filter(x => x.length)) {
        let name = s.join(' + ');
        while (Object.prototype.hasOwnProperty.call(out, name)) name += '′';
        out[name] = s;
      }
      emit(Object.keys(out).length ? out : UNSET);
    };
    const box  = h('div.column-sets');
    // What mieco says of the sets (one set of several columns, each on its own).
    const note = p.note ? h('p.hint.column-sets-note', p.note) : null;
    const add  = el => (note ? box.insertBefore(el, note) : box.appendChild(el));
    const hint = h('span.hint');
    const said = () => { hint.textContent = `${sets.filter(x => x.length).length} chosen`; };
    const row  = i => {
      const el = picker({
        id: i === 0 ? id : newId('set'), multiple: true, placeholder: `Set ${i + 1}: none`, label: `Set ${i + 1}`,
        options: cols.map(c => ({ value: c.name, label: c.name, note: c.cls })),
        value: sets[i], onchange: v => {
          sets[i] = v;
          // A row for the next set, once the last is chosen.
          while (sets.length < room()) { sets.push([]); add(row(sets.length - 1)); }
          said();
          send();
        } });
      return h('div.column-set', h('span.column-set-label', `Set ${i + 1}`), el, el.chips);
    };
    if (note) box.appendChild(note);
    sets.forEach((_, i) => add(row(i)));
    said();
    return { inline: hint, below: box };
  },

  // A model of the samples, as a formula over the columns.
  // One the server would refuse is not sent: what is wrong is said here.
  model(p, env, value, emit, id) {
    const said = h('p.hint.problem', { role: 'status' });
    const say  = v => { said.textContent = modelProblem(v) || ''; said.hidden = !said.textContent; return !said.hidden; };
    const now  = typeof value === 'string' ? value : '';
    say(now);
    return { below: said, inline: h('input', { id, type: 'text', value: now, placeholder: '~ a + b',
      title: 'A formula over the metadata columns, such as ~ treatment + age. Names with spaces go in backticks.',
      oninput: e => { const v = e.target.value.trim(); if (!say(v)) emit(v === '' || v === '~' ? UNSET : v); } }) };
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
  const help = [p.tip || (p.desc ? `${noDot(p.desc)}.` : null), why, p.off].filter(Boolean).join(' ');
  const row  = controlRow({
    id, label: p.label || p.name, help: help || null,
    reset: value === UNSET ? null : { title: 'Back to the default', onclick: () => set(UNSET) } });
  const ed = editor(p, env, value, set, id);
  if (ed === null) return null;
  if (ed instanceof Node) row.body.append(ed);
  else { row.body.append(ed.inline); if (ed.below) row.more.append(ed.below); }
  // A value that a rule refuses with the other settings stays chosen,
  // marked, with mieco's reason: the user changes it, not the page (the
  // page lists it among what to set).
  const refused = S.ruledOut(p, value === UNSET ? S.defaultOf(p) : value);
  if (refused) row.body.append(tip(h('span.control-warn-mark.off', { tabindex: 0, role: 'img', 'aria-label': `Not available: ${refused}` },
    icon('ban')), `Not available: ${refused}`));
  // A value that can take minutes says so (`control_fn_slow`).
  const slow = active ? S.slowValue(p, value === UNSET ? S.defaultOf(p) : value) : null;
  if (slow) row.more.append(h('p.hint.step-slow', icon('clock'), ' ', slow));
  // What it takes while nothing is chosen (the columns a model stands for).
  const takes = value === UNSET && active ? S.takesText(p.takes, env.leftOut) : null;
  if (takes) row.more.append(h('p.hint.control-hint', takes));
  // What must be known before choosing (`control_fn_hints`).
  if (p.hint) row.more.append(h('p.hint.control-hint', p.hint));
  row.describe();
  if (!active) row.el.classList.add('inactive');
  row.el.dataset.param = p.name;
  return row.el;
}

/**
 * A registry row (a method, metric, test or transform) as a picker's
 * option: its short name on the control; in the open list its long name
 * and what it is for, or why it cannot be chosen, or what makes it doubtful.
 */
/**
 * A setting that a sensitivity analysis varies (`vary`): several choices
 * vary it, one is the base run's. The default, one value, is shown chosen;
 * left as it is, or emptied, nothing is sent.
 */
function severalChoices(p, value, emit, id) {
  const def  = S.defaultOf(p);
  const base = def === null || def === undefined ? [] : [].concat(def);
  const el = picker({
    id, multiple: true, wide: true, placeholder: p.null ? noDot(p.null) : 'None',
    options: (p.choices || []).map(c => ({ ...(c !== null && typeof c === 'object' ? choiceOption(c) : { value: c, label: String(c) }),
      ...(p.ruled && p.ruled[S.choiceId(c)] ? { disabled: p.ruled[S.choiceId(c)] } : {}) })),
    value: Array.isArray(value) ? value : (value === UNSET || value === null ? base : [value]),
    onchange: v => emit(v.length && !S.same(v, base) ? v : UNSET) });
  return { inline: el, below: el.chips };
}

/**
 * A colour gradient, of mieco's (`from = "gradients"`: a heat map's, a
 * tree's): each choice with a strip of its colours and its name, grouped
 * Sequential, then Diverging; first "Default", the plot's own gradient.
 */
function gradientPicker(p, value, emit, id) {
  const def   = S.defaultOf(p);
  const kinds = ['sequential', 'diverging'];
  const named = { sequential: 'Sequential', diverging: 'Diverging' };
  const grads = (p.choices || []).filter(c => c && typeof c === 'object' && typeof c.id === 'string')
    .map((c, i) => ({ c, i, k: kinds.includes(c.kind) ? kinds.indexOf(c.kind) : kinds.length }))
    .sort((a, b) => a.k - b.k || a.i - b.i).map(({ c }) => c);
  const opts = [{ value: null, label: 'Default', title: p.null ? noDot(p.null) : 'The plot\u2019s own gradient' },
    ...grads.map(c => ({ value: c.id, label: c.name || c.id, group: named[c.kind] || 'Other',
      gradient: (c.colors || []).length ? `linear-gradient(to right, ${c.colors.join(', ')})` : null }))];
  return picker({ id, options: opts, value: value === UNSET ? def : value, label: p.label || p.name, placeholder: 'Default',
    onchange: v => emit(S.same(v, def) ? UNSET : v) });
}

function choiceOption(c, group = null) {
  return { value: c.id, label: `${c.name || c.id}${c.says ? ` (${c.says})` : ''}`, short: c.short || null, group,
    desc: c.use_when || c.help || null, disabled: c.disabled || null, warn: c.warn || null,
    // A registry's choice can be starred (by an id the server takes).
    star: typeof c.id === 'string' && /^[A-Za-z0-9_.+-]{1,80}$/.test(c.id) };
}

/**
 * The selector of a step: mieco's methods, metrics or tests, recommended
 * first. The control shows the chosen one's short name ("PCoA"); the open
 * list shows each one's long name and what it is for, and those this
 * project cannot use, disabled, with the reason. A mark beside a choice
 * the preparation makes doubtful says why in its tooltip; a choice that
 * the data or the other settings rule out stays chosen, marked, with
 * mieco's reason: the user changes it, not the page.
 */
export function selector(p, { value, set, env = null }) {
  const id     = newId('sel');
  const groups = S.choiceGroups(p);
  const opts   = groups.flatMap(g => g.choices.map(c => choiceOption(c, groups.length > 1 ? g.label : null)));
  const def    = S.defaultOf(p);
  const now    = value === UNSET ? def : value;
  const choice = groups.flatMap(g => g.choices).find(c => c.id === now);
  // A selector that also takes NULL (mieco's `null`) offers it as one more
  // choice, which mieco's note describes.
  if (p.auto) opts.unshift({ value: 'auto', label: autoText(p, env), desc: noDot(p.auto) });
  else if (p.null !== undefined) {
    const text = noDot(p.null).replace(/^Default:?\s*(\(NULL\):?)?\s*/, '');
    opts.unshift({ value: null, label: text.length <= 18 ? text : 'Automatic', desc: noDot(p.null) });
  }
  const row    = controlRow({ id, label: p.label, help: p.tip || `${noDot(p.desc)}.`,
    reset: value === UNSET ? null : { title: 'Back to the default', onclick: () => set(UNSET) } });
  row.body.append(picker({ id, wide: true, options: opts, value: now, star: starsOf(p), onchange: v => set(v === def ? UNSET : v) }));
  if (choice && choice.disabled)
    row.body.append(tip(h('span.control-warn-mark.off', { tabindex: 0, role: 'img', 'aria-label': `Not available: ${choice.disabled}` },
      icon('ban')), `Not available: ${choice.disabled}`));
  else if (choice && choice.warn)
    row.body.append(tip(h('span.control-warn-mark', { tabindex: 0, role: 'img', 'aria-label': choice.warn },
      icon('triangle-exclamation')), choice.warn));
  // What the method is for, where its name would mislead (`choice_notes`).
  if (choice && choice.note) row.more.append(h('p.hint.control-hint', choice.note));
  row.describe();
  row.el.classList.add('selector');
  row.el.dataset.param = p.name;
  return row.el;
}

/**
 * A list of controls, in atima's order (`order`): those on show (`tier`
 * "main", and any the step cannot do without), then the others folded
 * under "More options", which says how many of them the user changed.
 * Controls that have no effect with the other settings are not shown.
 * @param {Array<{p, active, why}>} items  From `stepControls()` or `plotControls()`.
 * @param {object} values   The user's values, by control.
 * @param {function} set    `set(name, value)`.
 * @param {object} env      As for `control()`.
 * @param {object} [opts]   `skip`, a control not to draw here (the
 *   selector); `lead`, an element to put first (the selector, drawn by
 *   `selector()`); `open`, whether "More options" is open; `onToggle(open)`,
 *   called when the user opens or closes it.
 */
export function controlList(items, values, set, env, { skip = null, lead = null, open = false, onToggle = null } = {}) {
  const has  = name => Object.prototype.hasOwnProperty.call(values, name);
  const rank = p => (typeof p.order === 'number' ? p.order : 50);
  const list = items.map((it, i) => ({ ...it, i }))
    // A control the server keeps for values set elsewhere (`hidden`: a
    // plot's colors and symbols, which the palette button sets) is not shown.
    .filter(({ p, active }) => active && p.name !== skip && !p.hidden)
    .sort((a, b) => rank(a.p) - rank(b.p) || a.i - b.i);
  const main = [], more = [];
  let changed = 0;
  for (const { p, active, why } of list) {
    const el = control(p, { value: values[p.name], set: v => set(p.name, v), active, why, env });
    if (!el) continue;
    if (p.required || p.tier !== 'more') main.push(el);
    else { more.push(el); if (has(p.name)) changed++; }
  }
  const fold = more.length
    ? h('details.more-options', { open: !!open, ontoggle: e => { if (onToggle) onToggle(e.target.open); } },
        h('summary', icon('chevron-right', 'more-arrow'), h('span', 'More options'),
          changed ? h('span.more-changed', `${changed} changed`) : null),
        h('div.controls', more))
    : null;
  return h('div.controls', lead, main, fold);
}
