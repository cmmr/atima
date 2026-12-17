// The Preparation dialog's pure parts (`preparation.js` draws it): the
// conditions that choose samples by their metadata, read from and written
// to the preparation's `samples` (`R/prep-samples.R` says the shapes), and
// the depth's step from one sample's reads to the next. No page and no
// imports, so the tests can run it.

/**
 * The conditions of a preparation's `samples`, in order: `{col, kind:
 * 'levels', values, invert}` for a categorical column, `{col, kind:
 * 'range', min, max, invert}` for a numeric one. A list of values (the
 * shape stored preparations and bookmarks have) keeps those values.
 * Conditions on columns the project does not have are left out.
 * @param {object} samples  The preparation's `samples`.
 * @param {Array} fields    The project's metadata fields (`biom.fields`).
 */
export function readConditions(samples, fields) {
  const out = [];
  for (const [col, x] of Object.entries(samples || {})) {
    const f = (fields || []).find(g => g.name === col);
    if (!f) continue;
    const named = x && typeof x === 'object' && !Array.isArray(x);
    if (named && ('min' in x || 'max' in x))
      out.push({ col, kind: 'range', min: num(x.min), max: num(x.max), invert: !!x.invert });
    else if (named)
      out.push({ col, kind: 'levels', values: [].concat(x.values ?? []).map(String), invert: !!x.invert });
    else
      out.push({ col, kind: 'levels', values: [].concat(x ?? []).map(String), invert: false });
  }
  return out;
}

const num = v => (typeof v === 'number' && Number.isFinite(v) ? v : (v === null || v === undefined || v === '' ? null : (Number.isFinite(Number(v)) ? Number(v) : null)));

/** A new condition on a field: every value, the whole range. */
export function newCondition(field) {
  return field.class === 'numeric'
    ? { col: field.name, kind: 'range', min: num(field.min), max: num(field.max), invert: false }
    : { col: field.name, kind: 'levels', values: [], invert: false };
}

/**
 * Does a condition choose any samples out? One with no values chosen, or a
 * range that is the whole of its column's and not inverted, does not, and
 * is not kept.
 */
export function restricts(c, field) {
  if (c.kind === 'levels') return c.values.length > 0;
  if (c.min === null && c.max === null) return false;
  if (c.invert) return true;
  const lo = num(field && field.min), hi = num(field && field.max);
  return !((c.min === null || (lo !== null && c.min <= lo)) && (c.max === null || (hi !== null && c.max >= hi)));
}

/**
 * The preparation's `samples` for the conditions that choose samples: the
 * values to keep as a list (as before), the others as `{values, invert}`
 * or `{min, max, invert}`.
 */
export function writeConditions(conds, fields) {
  const out = {};
  for (const c of conds) {
    const f = (fields || []).find(g => g.name === c.col);
    if (!restricts(c, f)) continue;
    if (c.kind === 'range') {
      const r = {};
      if (c.min !== null) r.min = c.min;
      if (c.max !== null) r.max = c.max;
      if (c.invert) r.invert = true;
      out[c.col] = r;
    } else {
      out[c.col] = c.invert ? { values: [...c.values], invert: true } : [...c.values];
    }
  }
  return out;
}

/**
 * The depth one step up (`dir` 1) or down (-1) from `value`: the next
 * sample's reads above it, or the last below it, among `depths` (the
 * samples the conditions select); `value` itself when there is none.
 */
export function stepDepth(value, depths, dir) {
  const v = Number(value);
  const all = [...new Set((depths || []).map(Number).filter(Number.isFinite))].sort((a, b) => a - b);
  if (!all.length || !Number.isFinite(v)) return all.length ? (dir > 0 ? all[0] : all[all.length - 1]) : value;
  if (dir > 0) { const up = all.find(d => d > v); return up === undefined ? v : up; }
  const down = all.filter(d => d < v);
  return down.length ? down[down.length - 1] : v;
}

/**
 * The depth atima suggests for these samples' totals: the lowest that keeps
 * at least a tenth of all their reads, as `default_depth()` in
 * R/project-state.R (and mieco's `rarefy(depth = "auto")`) choose it; null
 * when no sample has a read.
 */
export function suggestedDepth(depths) {
  const s = (depths || []).map(Number).filter(d => Number.isFinite(d) && d > 0).sort((a, b) => a - b);
  const total = s.reduce((a, b) => a + b, 0);
  for (let i = 0; i < s.length; i++) if (s[i] * (s.length - i) >= 0.1 * total) return Math.round(s[i]);
  return null;
}

/** A number as the dialog writes it: as it is, short ("12.5", "1,183"). */
export function bound(v) {
  if (v === null || v === undefined) return '';
  return Number.isInteger(v) ? v.toLocaleString('en-US') : String(Number(v.toPrecision(6)));
}

//_____________________________________________________________________________
// The filter of the taxa (`filterControl()` in preparation.js).

const tidy = x => Number(Number(x).toPrecision(10));

/** The server's `{detection, prevalence}` as the dialog's numbers and units; none: what it starts with. */
export function readFilter(filter) {
  const prev = filter ? filter.prevalence : 0, det = Number((filter || {}).detection) || 0;
  const on   = prev === 'all' || Number(prev) > 0;
  const nPct = !on || prev === 'all' || Number(prev) < 1;
  const aPct = det < 1;
  return { on,
    n: !on ? 10 : prev === 'all' ? 100 : nPct ? tidy(100 * prev) : Number(prev), nUnit: nPct ? '%' : 'n',
    a: aPct ? tidy(100 * det) : det, aUnit: aPct ? '%' : 'n' };
}

/** The dialog's numbers and units as the server takes them. */
export function writeFilter({ n, nUnit, a, aUnit }) {
  const N = Number(n), A = Number(a) || 0;
  return { detection: aUnit === '%' ? tidy(A / 100) : A, prevalence: nUnit === '%' ? (N >= 100 ? 'all' : tidy(N / 100)) : N };
}

/** What is wrong with them, or null. */
export function filterProblem({ n, nUnit, a, aUnit }, { counts = true, nSamples = Infinity } = {}) {
  const N = Number(n), A = Number(a || 0);
  if (String(n).trim() === '' || !Number.isFinite(N) || N <= 0) return 'Enter how many samples a taxon must be found in.';
  if (nUnit === '%' && N > 100) return 'A taxon cannot be found in more than 100% of the samples.';
  if (nUnit === 'n' && !Number.isInteger(N)) return 'Enter a whole number of samples.';
  if (nUnit === 'n' && N > nSamples) return `This project has ${Number(nSamples).toLocaleString()} samples.`;
  if (!Number.isFinite(A) || A < 0) return 'Enter the least a taxon must have in a sample, or 0 for any amount.';
  if (aUnit === '%' && A >= 100) return 'A taxon\u2019s share of a sample must be below 100%.';
  if (aUnit === 'n' && counts && !Number.isInteger(A)) return 'Enter a whole number of reads.';
  if (aUnit === 'n' && A > 0 && A < 1) return 'Enter 1 or more, or give a percent of the sample.';
  return null;
}
