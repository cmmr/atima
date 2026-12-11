// The rules of Settings > Counts (js/counts.js), apart from the page: how
// its numbers are written, the ticks and bar heights of its histogram, and
// what the values say of their kind. No imports, so that the tests can run
// it as it is.

/** A number short: 1,234 -> "1.2k", 0.001 -> "0.001", 2e-5 -> "2e-5". */
export function shortNumber(v) {
  const n = Number(v);
  if (!Number.isFinite(n)) return '';
  const a = Math.abs(n);
  if (a === 0) return '0';
  if (a >= 1e9) return `${+(n / 1e9).toPrecision(2)}G`;
  if (a >= 1e6) return `${+(n / 1e6).toPrecision(2)}M`;
  if (a >= 1e4) return `${+(n / 1e3).toPrecision(3)}k`;
  if (a >= 1)   return String(+n.toPrecision(4));
  if (a >= 1e-3) return String(+n.toPrecision(2));
  return n.toExponential(0);
}

/** Ticks along the histogram's values: the powers of ten on a log scale, else about five. */
export function xTicks(hist) {
  const b = hist.breaks || [];
  if (b.length < 2) return [];
  const lo = b[0], hi = b[b.length - 1];
  if (hist.scale === 'log') {
    const out = [];
    for (let e = Math.ceil(Math.log10(lo) - 1e-9); e <= Math.floor(Math.log10(hi) + 1e-9); e++) out.push(10 ** e);
    return out;
  }
  const span = hi - lo, pow = 10 ** Math.floor(Math.log10(span || 1));
  const step = [0.1, 0.2, 0.25, 0.5, 1, 2, 2.5, 5, 10].map(m => m * pow).find(st => span / st <= 5) || pow;
  const out = [];
  for (let v = Math.ceil(lo / step) * step; v <= hi + step / 1e6; v += step) out.push(+v.toPrecision(10));
  return out;
}

/** Where a value falls along the histogram, 0 to 1. */
export function xAt(hist, v) {
  const b = hist.breaks, lo = b[0], hi = b[b.length - 1];
  if (hist.scale === 'log') return (Math.log10(v) - Math.log10(lo)) / (Math.log10(hi) - Math.log10(lo));
  return hi === lo ? 0.5 : (v - lo) / (hi - lo);
}

/** A bar's height, 0 to 1, of `count` among bars up to `max`: on a log scale (of count + 1) or a linear one. */
export function barHeight(count, max, scale) {
  if (!(max > 0) || !(count > 0)) return 0;
  return scale === 'log' ? Math.log10(1 + count) / Math.log10(1 + max) : count / max;
}

/**
 * What the values say of their kind, for the tiles, and the type they
 * point to: whole numbers are counts; each sample summing to 1 (or 100)
 * proportions (percentages); anything else other abundances.
 * @return {{kind: 'counts'|'proportions'|'abundances', why: string}}
 */
export function valuesKind(p) {
  if (!p || !p.n_nonzero) return { kind: 'abundances', why: 'No values' };
  if (p.n_negative > 0) return { kind: 'abundances', why: 'Some are negative' };
  if (p.integers) return { kind: 'counts', why: 'Whole numbers' };
  if (p.totals && p.totals.ones) return { kind: 'proportions', why: 'Each sample sums to 1' };
  if (p.totals && p.totals.hundreds) return { kind: 'proportions', why: 'Each sample sums to 100' };
  if (p.unit) return { kind: 'proportions', why: 'All between 0 and 1' };
  return { kind: 'abundances', why: 'Not whole numbers' };
}
