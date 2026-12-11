// What a new project has besides its counts, for the second of the New
// project steps (js/upload.js): for each part (the sample metadata, the
// taxonomy, the tree), whether the project has it, where from (the counts
// file, or a file added on that step), a short fact, what it is needed for
// when it is missing, and what its button does. Pure functions of the
// project's summary (the `BIOM` the server sends), so that they can be
// tested alone.

/** The parts, in the order they are shown and sent. */
export const PART_IDS = ['metadata', 'taxonomy', 'tree'];

const big = n => Number(n || 0).toLocaleString('en-US');
const plural = (n, one, many) => `${big(n)} ${Number(n) === 1 ? one : many}`;

/**
 * What the project has of each part, by part: `true` or `false`, from its
 * summary: metadata columns besides the sample names, ranks besides the
 * features themselves, a tree.
 */
export function partsPresent(biom) {
  const b = biom || {};
  const fields = (b.fields || []).filter(f => f && f.name !== '.sample');
  const ranks  = (b.ranks || []).filter(r => r !== '.otu');
  return { metadata: fields.length > 0, taxonomy: ranks.length > 0, tree: !!b.tree };
}

/**
 * One part's status, in words.
 *
 * @param {string} id        'metadata', 'taxonomy' or 'tree'.
 * @param {object} biom      The project's summary now.
 * @param {object} fromFile  `partsPresent()` of the project as the counts file made it.
 * @param {string|null} added  The name of the file added for it on the step, if any.
 * @return {{present, source, fact, need, action}}  `source`: 'added', 'file' or null;
 *   `fact`: what it holds ("50 samples × 12 columns"); `need`: what a missing part
 *   is needed for, or ''; `action`: 'Replace…' or 'Add…'.
 */
export function partStatus(id, biom, fromFile = {}, added = null) {
  const b = biom || {};
  const present = !!partsPresent(b)[id];
  const source = !present ? null : added ? 'added' : fromFile[id] ? 'file' : null;
  let fact = '';
  if (present && id === 'metadata') {
    const cols = (b.fields || []).filter(f => f && f.name !== '.sample').length;
    fact = `${plural(b.n_samples, 'sample', 'samples')} × ${plural(cols, 'column', 'columns')}`;
  }
  if (present && id === 'taxonomy') {
    const ranks = (b.ranks || []).filter(r => r !== '.otu');
    fact = `${plural(ranks.length, 'rank', 'ranks')}: ${ranks.length > 3 ? `${ranks[0]} to ${ranks[ranks.length - 1]}` : ranks.join(', ')}`;
  }
  if (present && id === 'tree') fact = `a tip for each of the ${plural(b.n_features, 'feature', 'features')}`;
  const need = present ? '' : ({
    metadata: 'Needed to compare groups of samples.',
    taxonomy: 'Needed to sum the features to a rank, such as genus.',
    tree:     'UniFrac and Faith’s PD need one.' })[id] || '';
  return { present, source, fact, need, action: present ? 'Replace…' : 'Add…' };
}

/** A part's status as one line: "In your file: 50 samples × 12 columns", "None yet". */
export function statusLine(s, added = null) {
  if (!s.present) return 'None yet';
  const where = s.source === 'added' ? `From ${added}` : s.source === 'file' ? 'In your file' : 'In the project';
  return s.fact ? `${where}: ${s.fact}` : where;
}
