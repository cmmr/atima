// What an analysis page says while its result is on its way: that it is
// being worked out or, when every worker of the server is busy, its place
// in the queue; and, with the result, what mieco chose for the settings
// left to it ("auto"). It is pure (no page, no imports), so the tests can
// run it; `pages/analysis.js` does the drawing.

/**
 * What mieco chose for the settings left to it ("auto"), as one quiet
 * line: each choice by the control's label, its value, and mieco's reason
 * ("Folds = 2 (the smallest class has 2 samples)"); the first `max` on
 * the line, the rest behind "+N more". Expected behaviour, not a warning.
 * @param {Array<{label, arg, value, reason}>} auto  The run's `auto`.
 * @return {{shown: string[], more: string[]}}
 */
export function autoSummary(auto, max = 3) {
  const seen = new Set();
  const all  = [];
  for (const a of auto || []) {
    const text = a.value === '' || a.value === undefined || a.value === null
      ? a.reason || a.message || ''
      : `${a.label || a.arg} = ${a.value}${a.reason ? ` (${a.reason})` : ''}`;
    if (!text) continue;
    if (!seen.has(text)) { seen.add(text); all.push(text); }
  }
  return { shown: all.slice(0, max), more: all.slice(max) };
}

/** While a result is on its way the server is asked where it stands, this often. */
export const ASK_SECONDS = 2;

/** After this many seconds a result is slow, and the box says what the user can do meanwhile. */
export const SLOW_SECONDS = 8;

const LEAVE = 'The address of this page keeps these settings. You can leave, or bookmark it, and come back: the result is then worked out again.';

/**
 * What the box over the figure says while a result is on its way.
 *
 * @param {string} label         the page's name
 * @param {object|null} status   the server's word on the request (/api/page/status):
 *                               {state: 'queued', place, waiting}, {state: 'running'}
 *                               or {state: 'none'}; null before it was asked
 * @param {number} seconds       how long the result has been waited for
 * @return {{heading, hint}}
 */
export function progress(label, status, seconds) {
  const queued = !!status && status.state === 'queued' && Number.isInteger(status.place) && status.place >= 1;
  if (queued) {
    const of = Math.max(status.place, Number.isInteger(status.waiting) ? status.waiting : 0);
    return {
      heading: `Waiting: place ${status.place} of ${of} in the queue`,
      hint: `The server is working on other results first. ${LEAVE}` };
  }
  return { heading: `Calculating: ${label}`, hint: seconds >= SLOW_SECONDS ? LEAVE : '' };
}
