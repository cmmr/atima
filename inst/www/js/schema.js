// What an analysis page's controls mean: the page schema the server sends
// (`/api/page/schema`, built from mieco's own descriptions) and the values
// the user set, turned into the request `/api/page/run` takes.
//
// A page is a chain of steps. Each step has its function's controls
// (`params`); a step whose function is a wrapper (`dist_ord()`) has a
// selector (`method`, `metric` or `test`) whose choices are mieco's
// registry rows, and the chosen method's own controls (`methods[id]`).
// A control has an effect only where its `when` conditions hold, and the
// controls a step names in `design` only for a method with a model of
// the samples. The user's values are kept per step, and only those that
// have an effect are sent.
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
 * Does one of mieco's conditions hold for a value? `is` (a value, or a
 * list of values any of which will do), `not` (none of these), `not_null`,
 * `is_null`, or `min` and `max` (a number within them). A condition of
 * another kind (on a column's levels) is left to the server's check. A
 * condition `any` (several, any one of which will do) is `holds()`'s.
 */
export function condHolds(c, v) {
  const none = v === null || v === undefined;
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
 * Do a control's conditions hold? Each condition names another control of
 * the same step (`condHolds()`). All of them must hold.
 */
export function holds(p, value) {
  const one = c => (c.any ? c.any.some(one) : condHolds(c, value(c.param)));
  return (p.when || []).every(one);
}

/**
 * A step's controls in force for the values: the function's own and the
 * chosen method's, less those that have no effect.
 * @return {Array<{p, active, why}>}  `why` says why an inactive control has no effect.
 */
export function stepControls(step, values) {

  const choice = chosen(step, values);
  const own    = choice && step.methods ? (step.methods[choice.id] || []) : [];
  const all    = [...step.params, ...own];
  const value  = name => { const p = all.find(q => q.name === name); return p ? valueOf(p, values) : null; };
  // What the chosen method cannot do without is asked for, not optional.
  const needs  = choice && step.requires ? (step.requires[choice.id] || []) : [];

  return all.map(q => {
    const p = needs.includes(q.name) && !q.required ? { ...q, required: true } : q;
    if (choice && (step.design || []).includes(p.name) && choice.design === 'none')
      return { p, active: false, why: `${choice.name} has no model of the samples.` };
    if (choice && (step.covariates || []).includes(p.name) && choice.design === 'groups')
      return { p, active: false, why: `${choice.name} compares one grouping, with no covariates.` };
    if (!holds(p, value))
      return { p, active: false, why: whenText(p) };
    return { p, active: true, why: null };
  });
}

/** Why a control's conditions leave it without effect, in words. */
export function whenText(p) {
  const words = c => {
    if (c.not_null) return `${c.param} is set`;
    if (c.is_null) return `${c.param} is not set`;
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
export function stepArgs(step, values) {
  const args = {};
  for (const { p, active } of stepControls(step, values)) {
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
 */
export function plotControls(plot, values, method = null) {
  const value = name => { const p = plot.params.find(q => q.name === name); return p ? valueOf(p, values) : null; };
  return plot.params.map(p => {
    if (method && p.methods && !p.methods.includes(method))
      return { p, active: false, why: 'Not used for the result of this method.' };
    return holds(p, value) ? { p, active: true, why: null } : { p, active: false, why: whenText(p) };
  });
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
 * The request for `/api/page/run`.
 * @param {object} schema  The page schema.
 * @param {object} st      The page's settings: `values` (by step, then
 *   by control), `on` (by optional step), `plot` ({step, type}),
 *   `plotValues` (by "step/type", then by control) and `preparation`
 *   (a preparation for this page only, or null).
 */
export function request(schema, st) {
  const steps = {};
  for (const step of schema.steps)
    steps[step.name] = isOn(step, st.on) ? stepArgs(step, (st.values || {})[step.name]) : false;

  const out = { steps };

  const pl = st.plot && plotFor(schema, st.plot.step, st.plot.type);
  if (pl && isOn(schema.steps.find(s => s.name === pl.step), st.on)) {
    const values = (st.plotValues || {})[`${pl.step}/${pl.type}`] || {};
    const args = {};
    const step = schema.steps.find(s => s.name === pl.step);
    const ch   = step ? chosen(step, (st.values || {})[step.name]) : null;
    for (const { p, active } of plotControls(pl, values, ch ? ch.id : null))
      if (active && Object.prototype.hasOwnProperty.call(values, p.name)) args[p.name] = values[p.name];
    out.plot = { step: pl.step, type: pl.type, args };
  }

  if (st.preparation) out.preparation = st.preparation;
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
      disabled: c.disabled || null, warn: c.warn || null, help: c.use_when || null });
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

/**
 * Settings that no longer suit the page or the project are dropped: values
 * of controls the schema does not have, choices it does not offer, columns
 * the project does not have.
 */
export function prune(schema, st, biom) {
  const names = new Set(columns(biom).map(c => c.name));
  const keep  = (p, v) => {
    if (p.type === 'samples' && typeof v === 'string') return names.has(v);
    if (p.type === 'columns' && Array.isArray(v)) return v.every(x => names.has(x));
    if (p.type === 'column_sets' && v && typeof v === 'object')
      return Object.values(v).every(set => [].concat(set).every(x => names.has(x)));
    if (p.type === 'choice' && p.choices && p.choices.length && typeof v === 'string') {
      const c = p.choices.find(x => choiceId(x) === v);
      return !!c && !c.disabled;
    }
    return true;
  };

  const values = {};
  for (const step of schema.steps) {
    const mine = (st.values || {})[step.name] || {};
    const all  = [...step.params, ...Object.values(step.methods || {}).flat()];
    const out  = {};
    for (const [name, v] of Object.entries(mine)) {
      const p = all.find(q => q.name === name);
      if (p && keep(p, v)) out[name] = v;
    }
    values[step.name] = out;
  }

  const plotValues = {};
  for (const [key, mine] of Object.entries(st.plotValues || {})) {
    const [step, type] = key.split('/');
    const pl = plotFor(schema, step, type);
    if (!pl) continue;
    plotValues[key] = Object.fromEntries(Object.entries(mine).filter(([name, v]) => {
      const p = pl.params.find(q => q.name === name);
      return p && keep(p, v);
    }));
  }

  const plot = st.plot && plotFor(schema, st.plot.step, st.plot.type) ? st.plot : null;
  return { ...st, values, plotValues, plot };
}

/**
 * A plot type's name, for its tab: "scatter" -> "Scatter". The rank plot
 * of an ordination (`kind` "ord") ranks its loadings; of other results,
 * their features.
 */
export function plotLabel(type, kind = null) {
  const words = {
    null: 'Null distribution', rank: kind === 'ord' ? 'Loadings' : 'Ranks', scatter: 'Scatter', ma: 'MA',
    prc: 'Response curves', roc: 'ROC', cv: 'Cross-validation' };
  return words[type] || String(type).charAt(0).toUpperCase() + String(type).slice(1).replace(/_/g, ' ');
}

/** Text without the backticks of mieco's descriptions. */
export function plain(text) { return String(text || '').replace(/`/g, ''); }
