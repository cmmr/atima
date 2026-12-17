// The home page: what atima is, and the ways in. Under the hero, the
// features, each with a figure: one at a time on a stage, fading from one
// to the next as the page is scrolled (`js/stage.js`), or, where they would
// not fit, one above the other. They and what is under them fade in as the
// page is scrolled to them (`js/scroll-in.js`).
//
// The pictures (img/home) are this version's own figures of the example
// project, hmp50, drawn at the size they are shown, so that their text is
// as large as the page's; a phone gets a narrower drawing of its own.

import { h, fill, icon, button, serverHtml } from '../dom.js';
import { openUpload } from '../upload.js';
import { openPart } from '../modals.js';
import { buildHash, encodeState } from '../address.js';
import { scrollIn } from '../scroll-in.js';
import { startStage } from '../stage.js';
import * as store from '../store.js';

const CENTER = 'https://www.bcm.edu/research/centers/metagenomics-and-microbiome-research';

// The public project the pictures are made from (`db_seed()`, R/db.R).
const DEMO = 'hmp50';

/** An analysis page with a method chosen: its settings as the address has them (`address.js`). */
const at = (page, step = null, arg = null, value = null, plot = null, args = null) => buildHash('page', page, encodeState({
  v: step ? { [step]: { [arg]: value } } : {}, p: plot ? { step: plot[0], type: plot[1] } : {}, q: args ? { [plot.join('/')]: args } : {} }));

// The methods people come looking for, most used in papers first within
// each kind, each a link to its page with the method chosen. Above them,
// how many the pages offer (a test counts them).
const METHODS = [
  ['LEfSe',         at('da-test', 'test', 'test', 'lefse', ['test', 'tree'])],
  ['DESeq2',        at('da-test', 'test', 'test', 'deseq2')],
  ['MaAsLin 2',     at('da-test', 'test', 'test', 'maaslin2')],
  ['ANCOM-BC2',     at('da-test', 'test', 'test', 'ancombc2')],
  ['edgeR',         at('da-test', 'test', 'test', 'edger')],
  ['metagenomeSeq', at('da-test', 'test', 'test', 'metagenomeseq_zig')],
  ['UniFrac',       at('ordination', 'dist', 'metric', 'weighted_unifrac')],
  ['PERMANOVA',     at('group-tests', 'test', 'test', 'permanova')],
  ['Random forest', at('random-forest')],
  ['SparCC',        at('network', 'assoc', 'method', 'sparcc')],
  ['SPIEC-EASI',    at('network', 'assoc', 'method', 'spiec_easi_mb')],
  ['SourceTracker', at('source-tracking')],
];

const FEATURES = [
  { area: 'Guided Analysis', icon: 'route', title: 'Start from a question',
    text: 'Choose what you want to know: whether groups differ, how subjects change over time, which taxa are contaminants. Answer a few questions about your study, and each step opens with suitable settings and says what to look for in the result.',
    image: 'guided', size: [578, 404], small: [336, 498], alt: 'Guided Analysis asks which column holds the sample groups, whether individuals were sampled more than once, and whether to test each taxon.',
    open: ['Try a guided analysis', buildHash('guided', 'compare-groups')] },
  { area: 'Composition', icon: 'chart-column', title: 'See what each sample is made of',
    text: 'Stacked bars and clustered heat maps show the most abundant taxa at any rank. Find the core taxa and the ones that groups share, or sort samples into enterotypes, Dirichlet-multinomial types or VALENCIA community state types.',
    image: 'composition', size: [613, 334], small: [320, 274], alt: 'Stacked bars of the genera in 49 samples, by body site: Lactobacillus fills the vaginal samples, Streptococcus leads in the buccal mucosa and Bacteroides in stool.',
    note: 'Genera in each sample of the Human Microbiome Project demo',
    open: ['Open this figure', at('stacked-bars')] },
  { area: 'Alpha and beta diversity', icon: 'circle-nodes', title: 'Compare whole communities',
    text: 'Measure diversity within samples, from Shannon to Faith\'s PD, and between them, with UniFrac, Bray-Curtis or Aitchison distances. Map the samples with PCoA, NMDS, t-SNE or UMAP, and test the groups with PERMANOVA.',
    image: 'ordination', size: [596, 382], small: [318, 320], alt: 'Principal coordinates of weighted UniFrac distances: samples cluster by body site, with stool far from the rest.',
    note: 'Weighted UniFrac PCoA of the same samples',
    open: ['Open this figure', at('ordination', 'dist', 'metric', 'weighted_unifrac', ['ord', 'scatter'], { ellipses: 'data_t' })] },
  { area: 'Differential abundance', icon: 'scale-unbalanced', title: 'Find the taxa that differ',
    text: 'Run LEfSe, with its cladogram, on the same page as DESeq2, edgeR, MaAsLin 2 and 3, ANCOM-BC2, LinDA and metagenomeSeq. The Sensitivity page then shows which taxa hold up when a test\'s settings change.',
    image: 'lefse', size: [624, 486], small: [320, 300], alt: 'LEfSe results by body site, over the taxonomy: Bacteroidetes marks stool, Actinobacteria the nose and Firmicutes the vagina.',
    note: 'LEfSe by body site, on the same samples',
    open: ['Open this figure', at('da-test', 'test', 'test', 'lefse', ['test', 'tree'])] },
  { area: 'Associations, prediction and ecology', icon: 'diagram-project', title: 'Go past the standard figures',
    text: 'Build co-occurrence networks with SparCC or SPIEC-EASI. Predict an outcome with random forests. Trace where a community came from with SourceTracker, and test whether chance or selection assembled it.',
    image: 'network', size: [440, 440], alt: 'A network of genera drawn as a circle, with lines between the genera that occur together or avoid each other.',
    note: 'SparCC network of genera: red where two rise together, blue where one falls as the other rises',
    open: ['Open this network', at('network', 'assoc', 'method', 'sparcc')] },
];

// More kinds of figure, small enough for three beside each other.
const FIGURES = [
  { title: 'Heat map', image: 'heatmap', size: [314, 292],
    text: 'The most abundant genera, clustered by which samples they share.',
    alt: 'Heat map of nine genera in 49 samples grouped by body site, with a tree that joins similar genera.',
    open: at('heat-map', 'heatmap', 'n_features', 9) },
  { title: 'Accumulation curves', image: 'accumulation', size: [336, 242],
    text: 'How many taxa turn up as more samples are added.',
    alt: 'Species accumulation curves with shaded bands, one for each body site: stool rises highest and the vagina stays lowest.',
    open: at('richness', null, null, null, ['accum', 'curve']) },
  { title: 'Volcano plot', image: 'volcano', size: [320, 266],
    text: 'Size of change against evidence for it, here with MaAsLin 2.',
    alt: 'Volcano plot: genera that differ between two body sites in red, the others in grey.',
    open: at('da-test', 'test', 'test', 'maaslin2', ['test', 'volcano']) },
  { title: 'Correlation matrix', image: 'correlations', size: [292, 256],
    text: 'Which taxa rise and fall together, here with SparCC.',
    alt: 'Matrix of SparCC correlations between 179 genera, with red blocks of genera that rise together and blue ones that do not.',
    open: at('pairs', 'assoc', 'method', 'sparcc', ['assoc', 'heatmap']) },
  { title: 'Forest plot', image: 'forest', size: [307, 256],
    text: 'Each effect with its confidence interval, here with LinDA.',
    alt: 'Forest plot of twelve genera, each a line for its confidence interval: eight are higher in the buccal mucosa and four in the nose.',
    open: at('da-test', 'test', 'test', 'linda', ['test', 'forest']) },
  { title: 'Distance matrix', image: 'distances', size: [330, 264],
    text: 'How far every sample is from every other, here by Bray-Curtis.',
    alt: 'Matrix of Bray-Curtis distances between 49 samples: samples of one body site are close, and saliva is close to the buccal mucosa.',
    open: at('distances', 'dist', 'metric', 'bray', ['dist', 'heatmap']) },
];

// What ATIMA writes for the ordination above: the start of its Methods
// paragraph, and its R code (the address is this server's).
const METHODS_TEXT = 'Each sample\'s counts were rarefied to 1,183 reads, which left out 1 sample with fewer reads. Dissimilarities between samples were measured by Weighted UniFrac (Lozupone et al. 2007). Samples were ordinated by Principal Coordinates Analysis (Gower 1966).';
const rCode = () => `library(mieco)

biom <- rbiom::read_biom("${window.location.origin}/${DEMO}/full.hdf5")
biom <- rbiom::rarefy(biom, depth = 1183)

dist <- weighted_unifrac(biom)
ord  <- pcoa(dist, n_axes = 2)

plot_scatter(ord, groups = "Body Site",
             ellipses = "data_t", data = biom)`;

const outside = (href, text) => h('a', { href, target: '_blank', rel: 'noopener noreferrer' }, text);

/** Is the example project on this server? An administrator can remove it. */
const hasDemo = () => ((store.get('tree') || {}).public || []).some(n => n.info && n.info.access_key === DEMO);

/**
 * A link to a page with the open project or, when none is open, with the
 * example; `demo`: always with the example, in a tab of its own, so that
 * the project open here stays open.
 */
function link(text, hash, { demo = false, kind = '' } = {}) {
  const there = hasDemo() && (demo || !store.get('biom'));
  return h('a', { class: kind, href: there ? `/${DEMO}${hash}` : hash, ...(there && demo ? { target: '_blank', rel: 'noopener' } : {}) }, text);
}

function picture(f) {
  const src = `/www/img/home/${f.image}`;
  const img = h('img', { src: `${src}.png`, alt: f.alt, width: f.size[0], height: f.size[1], decoding: 'async' });
  return h('picture',
    f.small ? h('source', { media: '(max-width: 600px)', srcset: `${src}-small.png`, width: f.small[0], height: f.small[1] }) : null, img);
}

function feature(f) {
  return h('section.feature', { 'aria-label': f.title },
    h('div.feature-text',
      h('p.feature-area', icon(f.icon), f.area),
      h('h2', f.title),
      h('p', f.text)),
    h('figure.feature-figure', f.body || picture(f),
      h('figcaption', h('span', f.note || 'Human Microbiome Project demo'), hasDemo() && f.open ? link(f.open[0], f.open[1], { demo: true }) : null)));
}

/** The small figures, each a link to the figure in the example. */
function gallery() {
  return h('section.feature-gallery', { 'aria-label': 'More figures' },
    h('div',
      h('h2', 'A figure for every question'),
      h('p', 'Dozens of kinds, each redrawn as you change a setting, in the colors, the size and the format you need.')),
    h('ul', FIGURES.map(f => h('li', h('figure',
      picture(f),
      h('figcaption', h('h3', hasDemo() ? link(f.title, f.open, { demo: true }) : f.title), h('p', f.text)))))));
}

/** The Methods and the R code are text, as they are in the app, not pictures of it. */
function writtenOut() {
  const code = h('code');
  serverHtml(code, window.hljs.highlight(rCode(), { language: 'r' }).value);
  return h('div.feature-written',
    h('h3', icon('book-open'), 'Methods'), h('p', METHODS_TEXT),
    h('h3', icon('code'), 'R code'), h('pre', { tabIndex: 0, 'aria-label': 'R code' }, code));
}

/** The last section: the Report, sharing (or privacy, on your own computer) and AI apps. */
function cards(local) {
  const card = (ico, title, ...text) => h('div.feature-card', h('h3', icon(ico), title), h('p', ...text));
  return h('section.feature-cards',
    h('h2', 'Keep it, share it, automate it'),
    h('div',
      card('bookmark', 'Report', 'Keep the results that matter, add captions and notes, and download them as a web page, a Word document, or a zip with every figure, table and one R script.'),
      local
        ? card('lock', 'Private', 'This copy of ATIMA runs on your computer, and your data stays on it.')
        : card('share-nodes', 'Sharing', 'Give colleagues a link, share with them by name, or publish a project for everyone.'),
      card('plug', 'AI apps', 'Ask an AI app such as Claude in plain words, and it runs the same analyses here. The app sees the results it asks for: ',
        outside(local ? 'https://cmmr.github.io/atima/articles/ai-apps.html' : 'https://cmmr.github.io/atima/articles/using-ai-apps.html', 'how to connect one, and where your data goes'), '.')));
}

export function show(container) {

  const local   = store.get('conf').auth === 'none';
  const methods = h('ul');
  const aim     = () => fill(methods, METHODS.map(([name, hash]) => h('li', link(name, hash))));
  aim();

  // On the stage.
  const shown = [...FEATURES,
    { area: 'Every page', icon: 'file-lines', title: 'Take the methods and the code with you',
      text: 'Each result comes with its tables, a Methods paragraph with references, and the mieco R code that makes it again on your own computer. Figures download as PNG, TIFF, SVG or PDF.',
      body: writtenOut(), note: 'Written by ATIMA for the UniFrac ordination above' }];
  const features = shown.map(feature);
  const dots     = h('nav.stage-nav', { 'aria-label': 'Features' });
  const stage    = h('div.stage', dots, features.map(f => h('div.stage-part', h('div.stage-place', f))));
  // After it.
  const after    = [gallery(), cards(local)];

  fill(container, h('div.page.home',
    h('section.hero',
      h('h1', 'Explore your microbiome data'),
      h('p', 'Upload your counts as a BIOM file or a plain table. Get figures, statistics and methods for your paper, right in your browser.'),
      h('div.hero-actions',
        button('Upload a file', () => openUpload(), { icon: 'upload', kind: 'primary large' }),
        button('Browse projects', () => openPart('projects'), { icon: 'folder-open', kind: 'large' }))),

    h('nav.home-methods', { 'aria-label': 'Methods' }, h('p', 'Over 200 open-source methods, free to run in your browser'), methods),

    stage,
    after,

    h('footer.home-about',
      h('a', { href: CENTER, target: '_blank', rel: 'noopener noreferrer' },
        h('img', { src: '/www/img/home/cmmr-bcm.png', alt: 'Baylor College of Medicine, Alkek Center for Metagenomics and Microbiome Research', width: 520, height: 241 })),
      h('p', 'ATIMA, the Agile Toolkit for Incisive Microbial Analyses, is developed at the Alkek Center for Metagenomics and Microbiome Research at Baylor College of Medicine. It is a web interface to the ',
        outside('https://github.com/cmmr/mieco', 'mieco'), ' R package. ', h('a', { href: '#/cite' }, 'How to cite ATIMA'), '.'))));

  // The small figures come in one after the other, not all at once with
  // their section.
  const stop = scrollIn([...features, ...after].flatMap(s => (s.matches('.feature-gallery') ? [s.firstChild, ...s.querySelectorAll('li')] : s)), container);

  const down = startStage(stage, container, dots, shown.map(f => f.area), h);

  return {
    // The page stays as it is (and where it is scrolled to); only where the
    // methods' links lead depends on whether a project is open.
    onBiom: aim,
    destroy() { down(); stop(); } };
}
