// What an analysis page says while its result is on its way: that it is
// being worked out or, when every worker of the server is busy, its place
// in the queue; and, with the result, which settings were chosen
// automatically. It is pure (no page, no imports), so the tests can
// run it; `pages/analysis.js` does the drawing.

/**
 * The note under the figure: which controls were chosen automatically, by
 * their labels in lower case in a natural list ("Groups, rarefaction depth
 * and number of folds were selected automatically."); then mieco's own
 * sentences about what it chose that are no control's value (the columns
 * it left out). The values are in the controls. '' when there is none.
 * @param {string[]} labels     The labels of the controls.
 * @param {string[]} sentences  mieco's sentences.
 */
export function autoSentence(labels, sentences = []) {
  const seen = [];
  for (const l of labels || []) {
    const t = String(l || '').trim().toLowerCase();
    if (t && !seen.includes(t)) seen.push(t);
  }
  let out = '';
  if (seen.length) {
    const list = seen.length === 1 ? seen[0] : `${seen.slice(0, -1).join(', ')} and ${seen[seen.length - 1]}`;
    out = `${list.charAt(0).toUpperCase()}${list.slice(1)} ${seen.length === 1 ? 'was' : 'were'} selected automatically.`;
  }
  for (const x of sentences || []) if (x) out += `${out ? ' ' : ''}${String(x).replace(/\.?$/, '.')}`;
  return out;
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
