// What an analysis page's controls mean: the page schema the server sends
// (`/api/page/schema`, built from mieco's own descriptions) and the values
// the user set, turned into the request `/api/page/run` takes.
//
// A page is a chain of steps. Each step has its function's controls
// (`params`); a step whose function is a wrapper (`dist_ord()`) has a
// selector (`method`, `metric` or `test`) whose choices are mieco's
// registry rows, and the chosen method's own controls (`methods[id]`).
// The user's values are kept per step, and only those that have an effect
// are sent.
//
// Which controls have an effect, which are required and which choices the
// data rule out, mieco says (`/api/page/resolve`, `page_resolve()` in
// `R/schema.R`): what it said of the settings on screen wins. Until it
// answers for new settings, a control has an effect where its `when`
// conditions hold (`holds()`, which reads them as mieco does: the tests
// run mieco's own cases through it).
//
// This file is pure (no page, no imports), so the tests can run it.

/** Two JSON values are the same. */
export const same = (a, b) => JSON.stringify(a) === JSON.stringify(b);

/** A control's default: what the server fills in when the value is left out. */
export function defaultOf(p) {
  return p.default === undefined ? null : p.default;
}

/** A control's value: the user's, else its default. */
export function valueOf(p, values) {
  return values && Object.prototype.hasOwnProperty.call(values, p.name) ? values[p.name] : defaultOf(p);
}

/**
 * What a control says of the time its value takes (`slow`,
 * `control_fn_slow` in `R/controls.R`): of a number, only above its default
 * (bootstrap draws, where the default is none); of a yes/no, while it is on
 * (`rademu()`'s score tests); else null.
 */
export function slowValue(p, value) {
  return p && p.slow && (value === true || (typeof value === 'number' && value > (defaultOf(p) || 0))) ? p.slow : null;
}

/**
 * Is a control's value chosen for the user when the user does not choose
 * it: one mieco chooses from the data (`auto`), or a column from a role
 * atima guessed or fell back on (`wired_from`)?
 */
export function isAuto(p) {
  return !!(p && (p.auto || (p.wired_from && ['guessed', 'fallback'].includes(p.wired_from.from))));
}

/** The id of a registry row, or a plain choice as it is. */
export function choiceId(choice) {
  return choice !== null && typeof choice === 'object' ? choice.id : choice;
}

/** The registry row a step's selector has chosen, or null for a step without one. */
export function chosen(step, values) {
  if (!step.selector) return null;
  const p  = step.params.find(q => q.name === step.selector);
  const id = valueOf(p, values);
  return (p.choices || []).find(c => choiceId(c) === id) || null;
}

/**
 * Does one of mieco's conditions hold for a value? `is` (one value, which
 * is one of these), `not` (not one value that is one of these), `some` and
 * `none` (of an argument of several values: at least one of them, or none, is
 * one of these), `not_null`, `is_null`, `min` and `max` (a number within
 * them), or `above` (a number more than another argument's: one that has no
 * number, such as "auto", holds); `ordered`, a column
 * that is numeric or whose levels have an order (a factor), and
 * `constant_within`, columns (or the terms a formula tests) that are the same
 * in all the samples of each value of another argument's column, as far as
 * `data` says (what is not known holds). Any other condition about
 * the data (a column's levels, its class, missing values) is the server's
 * to judge, and holds here. A condition `any` (several, any one of which
 * will do) is `holds()`'s.
 * @param {object|null} data  `{columns: {<name>: {class, factor, constant}}}`, as
 *   mieco describes data (`mieco_data()`).
 * @param {function(string)} value  The other arguments' values, by name.
 */
export function condHolds(c, v, data = null, value = () => null) {
  const none = v === null || v === undefined;
  const any  = of => !none && [].concat(v).some(x => [].concat(of).some(y => same(x, y)));
  if (c.some !== undefined) return any(c.some);
  if (c.none !== undefined) return !any(c.none);
  if (c.above !== undefined) {
    const o = value(c.above);
    return typeof v !== 'number' || typeof o !== 'number' || v > o;
  }
  if (c.ordered) {
    if (none) return true;
    if (Array.isArray(v)) return v.every(x => x === null || typeof x === 'number');
    const col = ((data && data.columns) || {})[v];
    return !col || col.class === 'numeric' || col.factor !== false;
  }
  if (c.constant_within !== undefined) return !changesWithin(c, v, data, value(c.constant_within));
  if (c.not_null) return !none;
  if (c.is_null) return none;
  if (c.is !== undefined) return [].concat(c.is).some(x => same(x, v));
  if (c.not !== undefined) return !(!none && [].concat(c.not).some(x => same(x, v)));
  if (c.min !== undefined || c.max !== undefined) {
    if (typeof v !== 'number') return false;
    if (c.min !== undefined && (c.exclusive_min ? v <= c.min : v < c.min)) return false;
    if (c.max !== undefined && (c.exclusive_max ? v >= c.max : v > c.max)) return false;
    return true;
  }
  return true;
}

/**
 * Does what an argument tests change within the values of the column `by`:
 * one of its columns, or, of a formula, a term whose variables all do
 * (treatment:time does not, where the treatment stays the same)? As far as
 * `by`'s `constant` in the data says.
 */
function changesWithin(c, v, data, by) {
  const cols  = (data && data.columns) || {};
  const known = typeof by === 'string' && cols[by] ? cols[by].constant : null;
  if (!known || v === null || v === undefined) return false;
  const changes = x => x !== by && !!cols[x] && !known.includes(x);
  if (c.param !== 'formula') return [].concat(v).some(changes);
  return (formulaTerms(v) || []).some(t => t.length > 0 && t.every(changes));
}

/**
 * The terms a formula tests, each as the names of its variables, with `*`,
 * `/`, `^` and `%in%` written out as R does; not those in `Condition()`.
 * Null for one it cannot read.
 */
export function formulaTerms(text) {
  if (typeof text !== 'string') return null;
  const tokens = text.replace(/^[^~]*~/, '').match(/`[^`]+`|"[^"]*"|'[^']*'|%in%|[A-Za-z.\u0080-\uffff][\w.\u0080-\uffff]*|[0-9.]+|[<>=!]=|\S/g) || [];
  let at = 0;
  const next  = () => tokens[at];
  const take  = t => { if (tokens[at] !== t) throw new Error(`no ${t}`); at++; };
  const key   = t => t.map(f => f.text).sort().join(':');
  const once  = ts => ts.filter((t, i) => ts.findIndex(u => key(u) === key(t)) === i);
  const join  = (a, b) => [...a, ...b.filter(f => !a.some(g => g.text === f.text))];
  const cross = (as, bs) => once(as.flatMap(a => bs.map(b => join(a, b))));
  const isName = t => /^[`A-Za-z.\u0080-\uffff]/.test(t || '') && !/^\.?[0-9]/.test(t);

  // One factor: everything up to the bracket that closes it, its variables
  // the names in it that are no function's and no argument's.
  const inside = head => {
    const from = at, vars = [];
    for (let depth = 1; depth > 0; at++) {
      const t = next();
      if (t === undefined) throw new Error('no )');
      if (t === '(') depth++;
      else if (t === ')') depth--;
      else if (isName(t) && tokens[at + 1] !== '(' && tokens[at + 1] !== '=') vars.push(t.replace(/`/g, ''));
    }
    return [[{ text: head + tokens.slice(from - 1, at).join(''), vars, condition: head === 'Condition' }]];
  };
  const atom = () => {
    const t = next();
    at++;
    if (t === '(') {
      // A random effect, `(1 | subject)`, is one factor.
      let depth = 1, bar = false;
      for (let i = at; i < tokens.length && depth > 0; i++) {
        if (tokens[i] === '(') depth++; else if (tokens[i] === ')') depth--; else if (tokens[i] === '|') bar = true;
      }
      if (bar) return inside('');
      const ts = sum();
      take(')');
      return ts;
    }
    if (/^[0-9.]+$/.test(t || '')) return [];
    if (!isName(t)) throw new Error('no name');
    if (next() === '(') { at++; return inside(t); }
    return [[{ text: t.replace(/`/g, ''), vars: [t.replace(/`/g, '')] }]];
  };
  const power = () => {
    const base = atom();
    if (next() !== '^') return base;
    at++;
    let out = base;
    for (let n = Math.min(10, Number(tokens[at++])); n > 1; n--) out = once([...out, ...cross(out, base)]);
    return out;
  };
  const chain = (ops, below, make) => () => {
    // (A sign that starts a sum: `~ -1 + a`.)
    let out = ops.includes('-') && ops.includes(next()) ? [] : below();
    while (ops.includes(next())) { const op = tokens[at++]; out = make(op, out, below()); }
    return out;
  };
  const colon = chain([':'], power, (op, a, b) => cross(a, b));
  const nest  = chain(['%in%'], colon, (op, a, b) => cross(a, b));
  const star  = chain(['*', '/'], nest, (op, a, b) => once(op === '*' ? [...a, ...b, ...cross(a, b)] : [...a, ...cross([a.reduce(join, [])], b)]));
  function sum() {
    return chain(['+', '-'], star, (op, a, b) => (op === '+' ? once([...a, ...b]) : a.filter(t => !b.some(u => key(u) === key(t)))))();
  }

  try {
    const ts = sum();
    if (at < tokens.length) return null;
    return ts.filter(t => !t.some(f => f.condition)).map(t => [...new Set(t.flatMap(f => f.vars))]);
  } catch { return null; }
}

/**
 * Do a control's conditions hold? Each condition names another control of
 * the same step (`condHolds()`). All of them must hold.
 */
export function holds(p, value, data = null) {
  const one = c => (c.any ? c.any.some(one) : condHolds(c, value(c.param), data, value));
  return (p.when || []).every(one);
}

/**
 * What mieco said of one step's controls, or of the plot's, for the
 * settings on screen: `{params, choices, fresh}`, `params` by control
 * (`{active, why, required}`), `choices` by control, then by choice, why
 * it cannot be used (every choice of the selector, null for one that can
 * be; of the other controls, those a rule refuses with the other
 * settings); `fresh` when it was said of these very settings. Null when
 * mieco has said nothing of it.
 * @param {object|null} answer  `/api/page/resolve`'s answer, with `fresh`.
 * @param {string} name  A step's name, or '.plot'.
 */
export function saidFor(answer, name) {
  if (!answer) return null;
  const part = name === '.plot' ? answer.plot : (answer.steps || {})[name];
  return part ? { params: part.params || {}, choices: part.choices || null, fresh: !!answer.fresh, held: !!answer.held } : null;
}

/**
 * Controls in force: as mieco said, where it said so of these settings,
 * or of the last ones while its answer for these is on its way (`held`:
 * the controls then stay where they are until it comes, rather than fall
 * back to their `when` and move twice); else as their `when` says. A control mieco requires now (a method's own,
 * the groups of a test of groups) is required.
 */
function inForce(params, value, said) {
  return params.map(q => {
    const s = said && said.params ? said.params[q.name] : null;
    const r = s && s.required && !q.required ? { ...q, required: true } : q;
    // What a model not given stands for (`takes`), of these settings.
    const p = s && s.takes && (said.fresh || said.held) ? { ...r, takes: s.takes } : r;
    if (s && (said.fresh || said.held)) return s.active ? { p, active: true, why: null } : { p, active: false, why: s.why || whenText(p) };
    if (!holds(p, value)) return { p, active: false, why: whenText(p) };
    return { p, active: true, why: null };
  });
}

/**
 * A step's controls in force for the values: the function's own and the
 * chosen method's, less those that have no effect.
 * @param {object|null} said  What mieco said of the step (`saidFor()`).
 * @return {Array<{p, active, why}>}  `why` says why an inactive control has no effect.
 */
export function stepControls(step, values, said = null) {
  const choice = chosen(step, values);
  const own    = choice && step.methods ? (step.methods[choice.id] || []) : [];
  const all    = [...step.params, ...own];
  // (The page's split is an argument of the step too: `withSplit()`.)
  const value  = name => { const p = all.find(q => q.name === name); return p ? valueOf(p, values) : name === 'split' ? step.split_by || null : null; };
  return withPanels(inForce(all, value, said), !!step.split_by && !step.split_level);
}

/** Controls in force, those of a split's panels (`split`) only while there are panels. */
function withPanels(items, panels) {
  return items.map(it => (it.p.split && !panels ? { p: it.p, active: false, why: 'Only used when every level of a split is shown.' } : it));
}

/**
 * What a control left empty takes, in a sentence: the columns a model not
 * given stands for, and those left out, by why (`columns_taken()`).
 * @param {{columns: Array<string>, left_out: Array<{name, why}>}} takes
 * @param {Array<{name, why}>} ran  The columns the last run of these very
 *   settings left out, which knows every sample.
 */
export function takesText(takes, ran = null) {
  if (!takes) return null;
  const left  = [...(ran || []), ...(takes.left_out || []).filter(x => !(ran || []).some(r => r.name === x.name))];
  const cols  = [].concat(takes.columns || []).filter(c => !left.some(x => x.name === c && !/ in \d+ of \d+ levels$/.test(x.why)));
  const words = (list, most) => (list.length > most ? `${list.slice(0, most - 1).join(', ')} and ${list.length - most + 1} more`
    : list.length > 1 ? `${list.slice(0, -1).join(', ')} and ${list[list.length - 1]}` : list.join(''));
  const whys  = [...new Set(left.map(x => x.why))];
  const gone  = whys.map(why => `${words(left.filter(x => x.why === why).map(x => x.name), 5)} (${why})`).join('; ');
  return `${cols.length ? `Uses ${words(cols, 12)}.` : 'No column can be used.'}${gone ? ` Left out: ${gone}.` : ''}`;
}

/**
 * The levels of a split that will have no result (`split_notes()`), in
 * sentences, before a run and for what the last run did not say itself.
 * @param {Array<{boxes, main, levels}>} notes
 * @param {Array<string>} known  The levels already said not to be analysed.
 * @param {boolean} ran          Has a run said so of the page's own result?
 */
export function splitNotes(notes, known = [], ran = false) {
  return (notes || []).filter(n => !(ran && n.main)).map(n => ({ ...n, levels: n.levels.filter(l => !known.includes(l.name)) })).filter(n => n.levels.length).map(n => {
    const whys = [...new Set(n.levels.map(l => l.why))].map(why => {
      const names = n.levels.filter(l => l.why === why).map(l => l.name);
      return `${names.slice(0, 4).join(', ')}${names.length > 4 ? ` and ${names.length - 4} more` : ''} (${why.replace(/\.$/, '').replace(/^It /, 'it ')})`;
    });
    return `${n.main ? 'Will have no result' : `No ${n.boxes.join(' or ')} result`}: ${whys.join('; ')}.`;
  });
}

/**
 * A step whose controls' choices carry the reasons mieco gave why they
 * cannot be used with the settings on screen (`said`): the selector's in
 * place of those the page schema has for the page's default settings, and
 * the other controls' as `ruled` (`withRuled()`), the method's own among
 * them.
 */
export function withSaid(step, said) {
  const by = said && said.choices && typeof said.choices === 'object' && !Array.isArray(said.choices) ? said.choices : null;
  if (!by) return step;
  const mine = (step.selector && by[step.selector]) || null;
  const params = withRuled(step.params, by).map(p => p.name !== step.selector || !mine ? p : {
    ...p, choices: (p.choices || []).map(c => {
      if (!c || typeof c !== 'object' || !Object.prototype.hasOwnProperty.call(mine, c.id)) return c;
      const out = { ...c };
      if (mine[c.id]) out.disabled = mine[c.id]; else delete out.disabled;
      return out;
    }) });
  const methods = step.methods ? Object.fromEntries(Object.entries(step.methods).map(([id, ps]) => [id, withRuled(ps, by)])) : step.methods;
  return { ...step, params, methods };
}

/**
 * Controls whose choices mieco rules out with the other settings carry
 * them as `ruled`: by choice, the reason. A control of choices that mieco
 * said nothing of has none. (A selector's are its choices' `disabled`.)
 * @param {Array} params
 * @param {object|null} by  What mieco said, by control (`saidFor()`'s `choices`).
 */
export function withRuled(params, by) {
  return params.map(p => {
    if (p.type !== 'choice' || !p.choices) return p;
    const ruled = by && by[p.name] && typeof by[p.name] === 'object' && !Array.isArray(by[p.name]) ? by[p.name] : null;
    if (!ruled && !p.ruled) return p;
    const out = { ...p };
    if (ruled) out.ruled = ruled; else delete out.ruled;
    return out;
  });
}

/** Why a control's value is ruled out (`withRuled()`), or null. A selector's chosen method is the selector's to show. */
export function ruledOut(p, value) {
  if (!p.ruled) return null;
  for (const v of [].concat(value ?? [])) {
    const why = typeof v === 'string' ? p.ruled[v] : null;
    if (why) return why;
  }
  return null;
}

/** Why a control's conditions leave it without effect, in words. */
export function whenText(p) {
  const words = c => {
    if (c.not_null) return `${c.param} is set`;
    if (c.is_null) return `${c.param} is not set`;
    if (c.some !== undefined) return `${c.param} has ${[].concat(c.some).join(' or ')}`;
    if (c.none !== undefined) return `${c.param} has no ${[].concat(c.none).join(' or ')}`;
    if (c.above !== undefined) return `${c.param} is more than ${c.above}`;
    if (c.constant_within !== undefined) return `${c.param} is the same in all the samples of each of ${c.constant_within}`;
    if (c.is !== undefined) return `${c.param} is ${[].concat(c.is).join(' or ')}`;
    if (c.not !== undefined) return `${c.param} is not ${[].concat(c.not).join(' or ')}`;
    const range = [c.min !== undefined ? `at least ${c.min}` : null, c.max !== undefined ? `at most ${c.max}` : null].filter(Boolean);
    return range.length ? `${c.param} is ${range.join(' and ')}` : null;
  };
  const either = c => (c.any ? c.any.map(either).filter(Boolean).join(' or ') : words(c));
  const parts = (p.when || []).map(either).filter(Boolean);
  return parts.length ? `Only used when ${parts.join(' and ')}.` : '';
}

/**
 * The arguments to send for a step: the selector, always, and every other
 * value the user set that has an effect. What is left out takes atima's
 * or mieco's default on the server, including those from the roles.
 */
export function stepArgs(step, values, said = null) {
  const args = {};
  for (const { p, active } of stepControls(step, values, said)) {
    if (p.name === step.selector) { args[p.name] = valueOf(p, values); continue; }
    if (!active || !values || !Object.prototype.hasOwnProperty.call(values, p.name)) continue;
    args[p.name] = values[p.name];
  }
  return args;
}

/**
 * A plot's controls in force, as for a step's. A control that only the
 * results of some of the step's methods take (`methods`, by id) has no
 * effect for the others.
 * @param {string|null} method  The id of the method the step has chosen.
 * @param {object|null} said    What mieco said of the plot (`saidFor()`).
 * @param {boolean} panels      Does it show every level of a split (`showsLevels()`)?
 */
export function plotControls(plot, values, method = null, said = null, panels = false) {
  const value = name => { const p = plot.params.find(q => q.name === name); return p ? valueOf(p, values) : null; };
  return withPanels(inForce(plot.params, value, said), panels).map(it => (method && it.p.methods && !it.p.methods.includes(method))
    ? { p: it.p, active: false, why: 'Not used for the result of this method.' } : { ...it, p: choicesOf(it.p, method) });
}

/** A control whose choices differ from method to method (`choices_by`), with those of one. */
function choicesOf(p, method) {
  const mine = method && p.choices_by ? p.choices_by[method] : null;
  return mine ? { ...p, choices: mine } : p;
}

/**
 * The values set for a plot, without a choice that only another method's
 * result has (`choices_by`): kept for when that method is chosen again, but
 * neither shown nor sent.
 */
export function plotValuesOf(plot, values, method = null) {
  return Object.fromEntries(Object.entries(values || {}).filter(([name, v]) => {
    const p = plot.params.find(q => q.name === name);
    return !p || !p.choices_by || [].concat(v).every(x => choicesOf(p, method).choices.includes(x));
  }));
}

/** What mieco said of a plot, if it said it of this one. */
export function saidOfPlot(answer, pl) {
  return answer && answer.plot && pl && answer.plot.step === pl.step && answer.plot.type === pl.type ? saidFor(answer, '.plot') : null;
}

/** The plot description in the schema for a step and type, or null. */
export function plotFor(schema, step, type) {
  return (schema.plots || []).find(pl => pl.step === step && pl.type === type) || null;
}

/** Is an optional step switched on? One the project cannot run (`unmet`) is not. */
export function isOn(step, on) {
  if (step.optional && step.unmet) return false;
  return !step.optional || (on && Object.prototype.hasOwnProperty.call(on, step.name) ? !!on[step.name] : !!step.on);
}

/**
 * Is a step's result used, for the settings? The page's result and the
 * steps it draws that are not optional are; an optional step is when it
 * is on; any other step when a step that is used takes its input from it.
 * (The server also leaves out a step whose input the chosen method does
 * not take; the controls of such a step are still shown.)
 */
export function isUsed(schema, step, on) {
  const used = new Set();
  const visit = s => {
    if (!s || used.has(s.name)) return;
    used.add(s.name);
    for (const from of Object.values(s.inputs || {})) visit(schema.steps.find(x => x.name === from));
  };
  for (const s of schema.steps)
    if (s.name === schema.result || (s.optional ? isOn(s, on) : (schema.draw || []).includes(s.name))) visit(s);
  return used.has(step.name);
}

/**
 * Is a second project's table borrowed (`schema.second`,
 * `R/second-project.R`): one is chosen, or the page cannot do without?
 */
export function borrows(schema, st) {
  return !!(schema.second && (schema.second.required || (st.second && st.second.project)));
}

/** A step as it is with a second project's table: without the controls that table takes the place of. */
export function withSecond(step, borrowed) {
  if (!borrowed || !step.second) return step;
  const own = params => params.filter(p => !step.second.includes(p.name));
  return { ...step, params: own(step.params),
    methods: step.methods ? Object.fromEntries(Object.entries(step.methods).map(([id, ps]) => [id, own(ps)])) : step.methods };
}

/**
 * The steps that the page's split splits (`R/split.R`), for the settings: of
 * those that are on, each whose function, with the method chosen, can be
 * split or follows a step that is; but not one whose result another of them
 * takes without following it (or taking its values: `values`), or has its
 * defaults worked out from.
 * @return {Set<string>}  Their names; none without a column to split by.
 */
export function splitSteps(schema, st) {
  if (!schema.split || !st.split || !st.split.by) return new Set();
  const on  = schema.steps.filter(s => isOn(s, st.on));
  const can = s => {
    if (!s.split) return false;
    const c = chosen(s, (st.values || {})[s.name]);
    return !c || !s.split.methods || s.split.methods.includes(c.id);
  };
  const out = new Set();
  for (;;) {
    const is = new Set();
    for (const s of on) if (!out.has(s.name) && can(s) && (!s.split.follows || is.has(s.split.follows))) is.add(s.name);
    const bad = on.flatMap(s => [...Object.values(s.inputs || {}).filter(from => !(s.split && (s.split.follows === from || s.split.values === from))), s.defaults_from].filter(from => is.has(from)));
    if (!bad.length) return is;
    for (const name of bad) out.add(name);
  }
}

/** Has a step's result every level of the split to show, and not one of them? */
export function showsLevels(schema, st, step) {
  return !(st.split || {}).level && splitSteps(schema, st).has(step);
}

/** Does the split adjust p-values over its levels: has one of the steps it splits any? */
export function splitAdjusts(schema, st) {
  const is = splitSteps(schema, st);
  return schema.steps.some(s => {
    if (!is.has(s.name) || !s.split.adjust) return false;
    const c = chosen(s, (st.values || {})[s.name]);
    return !c || !s.split.adjust_methods || s.split.adjust_methods.includes(c.id);
  });
}

/**
 * A step with the column it is split by, if it is, for the conditions of its
 * controls that ask; its controls with the defaults they have then: the
 * column is not one of the covariates to adjust for, and some take none
 * (`without`), as the server has them (`split_wired()`).
 */
export function withSplit(step, schema, st) {
  if (!splitSteps(schema, st).has(step.name)) return step;
  const by  = st.split.by, none = step.split.without || [];
  const own = params => params.map(p => {
    if (!p.wired) return p;
    if (none.includes(p.name)) { const { wired_from, ...rest } = p; return { ...rest, default: null }; }
    const cols = [].concat(p.default ?? []);
    if (p.name !== 'given' || !cols.includes(by)) return p;
    const left = cols.filter(c => c !== by);
    return { ...p, default: left.length ? left : null };
  });
  return { ...step, split_by: by, split_level: st.split.level || null, params: own(step.params),
    methods: step.methods ? Object.fromEntries(Object.entries(step.methods).map(([id, ps]) => [id, own(ps)])) : step.methods };
}

/**
 * The results shown that are of all the samples on a page that is split
 * (`split_whole()`): not those a split step starts from, such as the
 * diversity of each sample, which is the same either way.
 * @return {Array<object>}  Their steps.
 */
export function wholeSteps(schema, st) {
  const is = splitSteps(schema, st);
  if (!is.size) return [];
  const used = new Set(schema.steps.filter(s => is.has(s.name)).flatMap(s => Object.values(s.inputs || {})));
  return schema.steps.filter(s => (schema.draw || []).includes(s.name) && isOn(s, st.on) && isUsed(schema, s, st.on) && !is.has(s.name) && !used.has(s.name));
}

/**
 * Can a plot be of the result of a step's method: every level of a split
 * (`levels`), for the plots that say so (`split`), or an ordinary one, for
 * all but those that only a split result has (`split_only`)?
 */
export function plotCan(p, method, levels) {
  const of = levels ? p.split : p.split_only ? null : p;
  return !!of && (!method || !of.methods || of.methods.includes(method));
}

/**
 * The split sent with a request, or kept: `{by}`, with `adjust` only when it
 * is not the default and `level` only for one; null for none.
 */
export function splitOf(x) {
  if (!x || typeof x !== 'object' || typeof x.by !== 'string' || !x.by) return null;
  return { by: x.by, ...(x.adjust === 'level' ? { adjust: 'level' } : {}), ...(typeof x.level === 'string' && x.level ? { level: x.level } : {}) };
}

/**
 * The projects a page may borrow the table of: every one in the tree (the
 * user's own and shared ones, then the public ones), each once, but the
 * open one.
 * @param {object} tree  `{private, public}`, lists of nodes (`store.js`).
 * @param {string} open  The open project's node.
 * @return {Array<{project, title, mine, samples}>}
 */
export function otherProjects(tree, open) {
  const nodes = kind => ((tree && tree[kind]) || []).filter(n => n.info && n.info.project_id);
  const all   = [...nodes('private').map(n => ({ n, mine: true })), ...nodes('public').map(n => ({ n, mine: false }))];
  const now   = all.find(x => x.n.id === open);
  const seen  = new Set(now ? [now.n.info.project_id] : []);
  const out   = [];
  for (const { n, mine } of all) {
    if (seen.has(n.info.project_id)) continue;
    seen.add(n.info.project_id);
    out.push({ project: n.info.project_id, title: n.text, mine, samples: n.info.n_samples });
  }
  const by = (a, b) => (b.mine - a.mine) || String(a.title).localeCompare(String(b.title), undefined, { numeric: true });
  return out.sort(by);
}

/**
 * The request for `/api/page/run`.
 * @param {object} schema  The page schema.
 * @param {object} st      The page's settings: `values` (by step, then
 *   by control), `on` (by optional step), `plot` ({step, type}),
 *   `plotValues` (by "step/type", then by control) and `preparation`
 *   (a preparation for this page only, or null), `second`, the second
 *   project whose table the page borrows (`{project}`, or null), and `split`,
 *   the column its analyses are run within each level of (`splitOf()`).
 * @param {object|null} answer  What mieco said of the settings
 *   (`/api/page/resolve`, with `fresh`); null for the controls' `when`.
 */
export function request(schema, st, answer = null) {
  const steps = {}, borrowed = borrows(schema, st);
  for (const step of schema.steps.map(s => withSplit(withSecond(s, borrowed), schema, st)))
    steps[step.name] = isOn(step, st.on) ? stepArgs(step, (st.values || {})[step.name], saidFor(answer, step.name)) : false;

  const out = { steps };

  const pl = st.plot && plotFor(schema, st.plot.step, st.plot.type);
  if (pl && isOn(schema.steps.find(s => s.name === pl.step), st.on)) {
    const args = {};
    const step = schema.steps.find(s => s.name === pl.step);
    const ch   = step ? chosen(step, (st.values || {})[step.name]) : null;
    const values = plotValuesOf(pl, (st.plotValues || {})[`${pl.step}/${pl.type}`], ch ? ch.id : null);
    for (const { p, active } of plotControls(pl, values, ch ? ch.id : null, saidOfPlot(answer, pl), showsLevels(schema, st, pl.step)))
      if (active && Object.prototype.hasOwnProperty.call(values, p.name)) args[p.name] = values[p.name];
    out.plot = { step: pl.step, type: pl.type, args };
  }

  if (st.preparation) out.preparation = st.preparation;
  if (schema.second && st.second && st.second.project) out.second = { project: st.second.project };
  const split = schema.split ? splitOf(st.split) : null;
  if (split) out.split = split;
  return out;
}

/**
 * A selector's choices in the order and groups a drop-down shows them:
 * mieco's tiers, recommended first, each choice with its short name
 * (atima's), whether it can be chosen and what to say about it.
 * @return {Array<{label, choices: Array<{id, name, short, disabled, warn, help}>}>}
 */
export function choiceGroups(p) {
  const labels = { recommended: 'Recommended', standard: 'Standard', specialist: 'Specialist' };
  const groups = [];
  for (const c of p.choices || []) {
    const tier  = c.tier || 'standard';
    const label = labels[tier] || 'Other';
    let g = groups.find(x => x.label === label);
    if (!g) groups.push(g = { label, choices: [] });
    g.choices.push({ id: c.id, name: c.name || c.id, short: c.short || c.name || c.id,
      disabled: c.disabled || null, warn: c.warn || null, help: c.use_when || null,
      ...(c.says ? { says: c.says } : {}), ...(c.note ? { note: c.note } : {}) });
  }
  return groups;
}

/**
 * The project's metadata columns a control may name: those the user did
 * not mark to ignore, with the class the user confirmed.
 * @param {string} cls  "any", "categorical" or "numeric".
 */
export function columns(biom, cls = 'any') {
  const classes = ((biom && biom.state) || {}).columns || {};
  return ((biom && biom.fields) || [])
    .filter(f => f.name !== '.sample')
    .map(f => ({ name: f.name, cls: classes[f.name] || f.class, levels: f.levels || [] }))
    .filter(f => f.cls !== 'ignore' && (cls === 'any' || !cls || f.cls === cls));
}

/**
 * The levels of the column another control of the step names (a `levels`
 * control's `of`): those the project's summary lists for it, or none.
 * @param {function} value  A control's value, by name.
 */
export function levelsOf(p, biom, value) {
  const col = p.of ? value(p.of) || (p.of === 'groups' ? orderColumn(value) : null) : null;
  if (typeof col !== 'string') return [];
  const f = ((biom && biom.fields) || []).find(x => x.name === col);
  return f && Array.isArray(f.levels) ? f.levels : [];
}

/**
 * The column whose levels a step tests in their order (`ordered_column()`
 * in `R/level-order.R`): its groups; or, of a model the user wrote, the
 * term named, else the first variable.
 */
export function orderColumn(value) {
  for (const name of ['groups', 'term']) { const v = value(name); if (typeof v === 'string' && v) return v; }
  const model = value('formula');
  const first = typeof model === 'string' ? model.replace(/^[^~]*~/, '').match(/`([^`]+)`|[A-Za-z.][A-Za-z0-9._]*/) : null;
  return first ? first[1] || first[0] : null;
}

/** A function that gives a control's value by name, among a step's controls in force for the values. */
export function stepValue(step, values) {
  const choice = chosen(step, values);
  const all    = [...step.params, ...(choice && step.methods ? (step.methods[choice.id] || []) : [])];
  return name => { const p = all.find(q => q.name === name); return p ? valueOf(p, values) : null; };
}

/**
 * The ranks of the project's taxonomy that group the features of a rank
 * (`.otu` for the features as uploaded): those coarser than it, as the
 * server's check has them (`taxonomy_ranks()`).
 */
export function coarserRanks(biom, rank = '.otu') {
  const ranks = ((biom && biom.ranks) || []).filter(r => r !== '.otu');
  if (!rank || rank === '.otu') return ranks;
  const at = ranks.indexOf(rank);
  return at < 0 ? [] : ranks.slice(0, at);
}

/** Arguments mieco renamed, old name to new (`args_renamed` in R/schema.R). */
const RENAMED = { colors: 'col' };

/** Settings by an argument's old name (`colors`) are the new one's (`col`), where the controls have the new one only. */
export function renamedArgs(values, params) {
  const has = name => params.some(q => q.name === name);
  return Object.fromEntries(Object.entries(values).map(([name, v]) =>
    (RENAMED[name] && !has(name) && has(RENAMED[name]) && !(RENAMED[name] in values) ? [RENAMED[name], v] : [name, v])));
}

/**
 * Settings that no longer suit the page or the project are dropped: values
 * of controls the schema does not have, choices it does not offer, columns
 * the project does not have. The control then shows its default. A
 * choice is judged by the control of the method chosen: a method's `norm`
 * that the next method chosen does not offer is dropped (the page prunes
 * its settings as they change too). A value of a method's own control that
 * the method chosen does not have is kept, for when it is chosen again, if
 * a method offers it. A choice the data or the other settings rule out is
 * kept: it is shown, disabled, with mieco's reason, for the user to change.
 */
export function prune(schema, st, biom) {
  const names = new Set(columns(biom).map(c => c.name));
  const keep  = (p, v) => {
    if (p.type === 'samples' && typeof v === 'string') return names.has(v);
    if (p.type === 'columns' && Array.isArray(v)) return v.every(x => names.has(x));
    if (p.type === 'column_sets' && v && typeof v === 'object')
      return Object.values(v).every(set => [].concat(set).every(x => names.has(x)));
    if (p.type === 'choice' && p.choices && p.choices.length && (typeof v === 'string' || Array.isArray(v)))
      return [].concat(v).every(x => typeof x !== 'string' || (x === 'auto' && !!p.auto) || p.choices.some(c => choiceId(c) === x));
    return true;
  };

  const values = {};
  for (const step of schema.steps) {
    const all   = [...step.params, ...Object.values(step.methods || {}).flat()];
    const mine  = renamedArgs((st.values || {})[step.name] || {}, all);
    const out   = {};
    for (const [name, v] of Object.entries(mine)) {
      const p = step.params.find(q => q.name === name);
      if (p && keep(p, v)) out[name] = v;
    }
    const choice = chosen(step, out);
    const own    = choice && step.methods ? step.methods[choice.id] || [] : [];
    const others = Object.values(step.methods || {}).flat();
    for (const [name, v] of Object.entries(mine)) {
      if (step.params.some(q => q.name === name)) continue;
      const p = own.find(q => q.name === name);
      if (p ? keep(p, v) : others.some(q => q.name === name && keep(q, v))) out[name] = v;
    }
    // An order of levels is of one column: it goes when another is chosen.
    if (Array.isArray(out.level_order)) {
      const mine2  = stepValue(step, out);
      const levels = levelsOf({ of: 'groups' }, biom, mine2).map(String);
      if (out.level_order.length !== levels.length || !out.level_order.every(l => levels.includes(l))) delete out.level_order;
    }
    values[step.name] = out;
  }

  const plotValues = {};
  for (const [key, mine] of Object.entries(st.plotValues || {})) {
    const [step, type] = key.split('/');
    const pl = plotFor(schema, step, type);
    if (!pl) continue;
    const renamed = renamedArgs(mine, pl.params);
    plotValues[key] = Object.fromEntries(Object.entries(renamed).filter(([name, v]) => {
      const p = pl.params.find(q => q.name === name);
      return p && keep(p, v);
    }));
  }

  const plot = st.plot && plotFor(schema, st.plot.step, st.plot.type) ? st.plot : null;
  // A split by a column the project has; a level, of those known of it.
  let split = schema.split ? splitOf(st.split) : null;
  if (split && !names.has(split.by)) split = null;
  if (split && split.level) {
    const known = ((schema.split.columns.find(c => c.name === split.by) || {}).levels || []).map(String);
    if (known.length && !known.includes(split.level)) split = splitOf({ ...split, level: null });
  }
  return { ...st, values, plotValues, plot, split, second: schema.second && st.second && st.second.project ? st.second : null };
}

/**
 * A plot type's name, for its tab: "scatter" -> "Scatter". The rank plot
 * of an ordination (`kind` "ord") ranks its loadings; of other results,
 * their features. The curves of one (`ctf()`) are its subjects' trajectories.
 */
export function plotLabel(type, kind = null) {
  const words = {
    null: 'Null distribution', rank: kind === 'ord' ? 'Loadings' : 'Ranks', ...(kind === 'ord' ? { curve: 'Trajectories' } : {}), scatter: 'Scatter', ma: 'MA',
    prc: 'Response curves', roc: 'ROC', pr: 'Precision-recall', cv: 'Cross-validation' };
  return words[type] || String(type).charAt(0).toUpperCase() + String(type).slice(1).replace(/_/g, ' ');
}

/** Text without the backticks of mieco's descriptions. */
export function plain(text) { return String(text || '').replace(/`/g, ''); }
