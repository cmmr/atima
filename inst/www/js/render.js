// What an analysis page says while its result is on its way: that it is
// being worked out or, when every worker of the server is busy, its place
// in the queue. It is pure (no page, no imports), so the tests can
// run it; `pages/analysis.js` does the drawing.

/** While a result is on its way the server is asked where it stands, this often. */
export const ASK_SECONDS = 2;

/** Seconds as a clock that counts up: "0:07", "12:40", "1:02:05". */
export function clock(seconds) {
  const s = Math.max(0, Math.floor(Number(seconds) || 0));
  const two = n => String(n).padStart(2, '0');
  const h = Math.floor(s / 3600), m = Math.floor(s / 60) % 60;
  return h ? `${h}:${two(m)}:${two(s % 60)}` : `${m}:${two(s % 60)}`;
}

/**
 * What the box over the figure says while a result is on its way.
 *
 * @param {string} label         the page's name
 * @param {object|null} status   the server's word on the request (/api/page/status):
 *                               {state: 'queued', place, waiting}, {state: 'running', cpus}
 *                               or {state: 'none'}; null before it was asked
 * @param {number} seconds       how long the result has been waited for: the heading does
 *                               not change with it (a slow result keeps its first message);
 *                               the quiet line under it counts it up
 * @param {string|null} slow    what the slow steps in use say of their time (`step(slow)`
 *                               in R/pages.R): the hint while the result is calculated
 * @return {{heading, hint, detail}}  `detail`: the cores a running result uses, once the
 *                               server says, and the time since the request was made
 */
export function progress(label, status, seconds, slow = null) {
  const queued = !!status && status.state === 'queued' && Number.isInteger(status.place) && status.place >= 1;
  const time   = clock(seconds);
  if (queued) {
    const of = Math.max(status.place, Number.isInteger(status.waiting) ? status.waiting : 0);
    return {
      heading: `Waiting: place ${status.place} of ${of} in the queue`,
      hint: 'The server is working on other results first.',
      detail: time };
  }
  const cpus = status && status.state === 'running' && Number.isInteger(status.cpus) && status.cpus >= 1 ? status.cpus : null;
  return { heading: `Calculating: ${label}`, hint: slow || '', detail: cpus ? `${cpus} ${cpus === 1 ? 'core' : 'cores'} \u00b7 ${time}` : time };
}
