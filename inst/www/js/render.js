// What an analysis page says while its result is on its way: that it is
// being worked out or, when every worker of the server is busy, its place
// in the queue. It is pure (no page, no imports), so the tests can run it;
// `pages/analysis.js` does the drawing.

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
  return { heading: `Working out: ${label}`, hint: seconds >= SLOW_SECONDS ? LEAVE : '' };
}
