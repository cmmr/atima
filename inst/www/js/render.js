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
 * @return {{heading, hint, detail}}  `detail`: the time since the request was made, and
 *                               the cores a running result uses, once the server says
 */
export function progress(label, status, seconds) {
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
  return { heading: `Calculating: ${label}`, hint: '', detail: cpus ? `${time} \u00b7 ${cpus} ${cpus === 1 ? 'core' : 'cores'}` : time };
}
