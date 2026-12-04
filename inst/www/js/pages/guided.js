// Guided Analysis (REVAMP.md, "Guided Analysis"): workflows that walk the
// user through an analysis, one Explore page at a time.
//
//   #/guided              the workflows, each by the question it answers;
//                         those the project cannot run, with what it lacks
//   #/guided/<id>         a workflow's questions (about intent only), with
//                         the project's data type and roles to confirm
//   #/guided/<id>/<n>     its step n: what the step says, then the same
//                         analysis page as in Explore (`pages/analysis.js`),
//                         with the step's settings and every control open
//
// The workflows, their questions and each step's settings for the open
// project come from the server (`/api/workflow/*`, `R/workflows.R`); where
// the user stands, and the settings they changed on each step, are saved
// with the project (`/api/workflow/progress`). The last step leads to the
// Report, which names the workflow its results were kept from.

import { h, fill, icon, button, debounce } from '../dom.js';
import { call } from '../api.js';
import { notify, showError, spinner } from '../widgets.js';
import { go } from '../actions.js';
import * as A from '../address.js';
import * as store from '../store.js';
import * as analysis from './analysis.js';


/**
 * @param {HTMLElement} container
 * @param {string|null} id    The workflow, from the address.
 * @param {string|null} part  The step's number, or null for the questions.
 */
export function show(container, id = null, part = null) {
  if (!store.get('biom')) { fill(container, h('p.empty', 'No project is open.')); return {}; }
  if (!id) return showList(container);
  if (part && /^\d+$/.test(part)) return showStep(container, id, Number(part));
  return showQuestions(container, id);
}


//_____________________________________________________________________________
// The workflows

/** Where a run stands, in words. */
export function runWords(run, nSteps) {
  if (!run) return null;
  if (run.finished) return 'Finished';
  return `On step ${run.step} of ${nSteps}`;
}

function showList(container) {

  let gone = false;

  async function load() {
    fill(container, spinner('Loading the workflows...'));
    let resp;
    try { resp = await call('/api/workflow/list'); }
    catch (err) {
      if (!gone) fill(container, h('div.page.narrow', h('h1', 'Guided Analysis'), h('p.warning', icon('triangle-exclamation'), ' ', err.message)));
      return;
    }
    if (gone) return;
    draw(resp);
  }

  function draw(resp) {
    const all  = resp.workflows || [];
    const can  = all.filter(w => w.met);
    const cant = all.filter(w => !w.met);

    const card = w => {
      const words = runWords(w.run, w.n_steps);
      return h('section.card.guided-card', { dataset: { workflow: w.id } },
        h('p.guided-question', w.question),
        h('h2', w.title),
        h('p.hint', w.description),
        h('div.guided-card-foot',
          words ? h('span.tag', words) : h('span.hint', `${w.n_steps} steps, ${w.n_asks} questions`),
          w.run && !w.run.finished
            ? button('Continue', () => go(`#/guided/${w.id}/${w.run.step}`), { icon: 'play', kind: 'primary' })
            : null,
          button(w.run ? 'Start again' : 'Start', () => go(`#/guided/${w.id}`),
            { icon: w.run ? 'rotate-left' : 'route', kind: w.run && !w.run.finished ? '' : 'primary' })));
    };

    fill(container, h('div.page.guided-list',
      h('div.page-head', h('h1', icon('route'), ' Guided Analysis'),
        button('Explore on your own', () => go('#/summary'), { icon: 'compass', title: 'Choose analysis pages yourself, from the navigation' })),
      h('p', 'Pick the question you want to answer. A few questions about your study set up each step; ',
        'every step is an Explore page with its settings chosen for you, which you can change, and the results you keep make the Report.'),
      h('div.guided-cards', can.map(card)),
      cant.length ? h('section.card.guided-missing',
        h('h2', 'Not available for this project'),
        h('ul', cant.map(w => h('li', { dataset: { workflow: w.id } },
          h('strong', w.title), ': ', w.question,
          h('ul', (w.missing || []).map(m => h('li', `Needs ${m.what}. `, h('span.hint', m.how)))))))) : null));
  }

  load();
  return {
    onBiom() { if (!gone) load(); },
    destroy() { gone = true; },
  };
}


//_____________________________________________________________________________
// The questions

function showQuestions(container, id) {

  let gone = false;

  async function load() {
    fill(container, spinner('Loading the questions...'));
    let resp;
    try { resp = await call('/api/workflow/questions', { workflow: id }); }
    catch (err) {
      if (!gone) fill(container, h('div.page.narrow', h('h1', 'Guided Analysis'), h('p.warning', icon('triangle-exclamation'), ' ', err.message),
        button('All workflows', () => go('#/guided'), { icon: 'arrow-left' })));
      return;
    }
    if (gone) return;
    draw(resp);
  }

  function draw(resp) {

    const wf      = resp.workflow;
    const project = resp.project || {};
    const answers = {};

    // One question: a column (with "None" when it may be left out), a
    // column and some of its values, or one of a few choices.
    const ask = a => {
      const box = h('div.guided-ask', { dataset: { ask: a.id } });
      const label = h('label.guided-ask-text', { for: `ask-${a.id}` }, a.text);
      const help  = h('p.hint', a.help);

      if (a.kind === 'choice') {
        answers[a.id] = a.value ?? a.default;
        return fill(box, h('fieldset.choice-list', h('legend', a.text),
          (a.choices || []).map(c => h('label.choice',
            h('input', { type: 'radio', name: `ask-${a.id}`, value: c.id, checked: answers[a.id] === c.id,
              onchange: () => { answers[a.id] = c.id; } }),
            h('span', h('strong', c.label))))), help);
      }

      const options = a.options || [];
      const current = a.value && typeof a.value === 'object' ? a.value.column : a.value;
      const levelsBox = h('div.guided-levels');
      let column = current || (a.optional ? '' : (options[0] || {}).name || '');
      let chosen = a.value && typeof a.value === 'object' ? [...(a.value.levels || [])] : [];

      const setAnswer = () => {
        if (!column) { answers[a.id] = null; return; }
        answers[a.id] = a.levels ? { column, levels: chosen } : column;
      };

      const drawLevels = () => {
        if (!a.levels || !column) { fill(levelsBox); return; }
        const col = options.find(o => o.name === column) || {};
        fill(levelsBox, h('p.hint', 'Which of its values?'),
          (col.levels || []).map(l => h('label.inline',
            h('input', { type: 'checkbox', checked: chosen.includes(l), onchange: e => {
              chosen = e.target.checked ? [...chosen, l] : chosen.filter(x => x !== l);
              setAnswer();
            } }), l)));
      };

      const select = h('select', { id: `ask-${a.id}`, onchange: e => {
        column = e.target.value; chosen = []; setAnswer(); drawLevels();
      } },
        a.optional ? h('option', { value: '', selected: !column }, 'None') : null,
        options.map(o => h('option', { value: o.name, selected: o.name === column },
          o.class === 'numeric' ? `${o.name} (numbers)` : `${o.name} (${(o.levels || []).length} values)`)));

      setAnswer();
      drawLevels();
      return fill(box, label, help, select, levelsBox);
    };

    const missing = resp.missing || [];
    const startBtn = button(resp.run ? 'Start again with these answers' : 'Start', start, { icon: 'play', kind: 'primary', disabled: missing.length > 0 });

    async function start() {
      startBtn.disabled = true;
      try {
        const done = await call('/api/workflow/start', { workflow: id, answers });
        if (gone) return;
        const first = (done.steps || [])[0];
        go(`#/guided/${id}/${first ? first.number : 1}`);
      }
      catch (err) { showError(err); startBtn.disabled = false; }
    }

    fill(container, h('div.page.narrow.guided-questions',
      h('p.guided-crumbs', h('a', { href: '#/guided' }, 'Guided Analysis'), ' / ', wf.title),
      h('h1', wf.question),
      h('p.hint', wf.description),

      h('section.card.guided-project',
        h('div.card-head', h('h2', 'Your data'),
          button('Correct', () => go('#/confirm'), { icon: 'tags', title: 'Change the data type or the roles of the columns' })),
        h('ul.guided-facts',
          h('li', `${Number(project.n_samples).toLocaleString()} samples of ${project.data_words}.`),
          h('li', project.tree ? 'With a phylogenetic tree.' : 'No phylogenetic tree, so methods that need one are not suggested.'),
          h('li', project.roles && project.roles.length ? `Roles: ${project.roles.join('; ')}.` : 'No roles are set yet; the questions below set the ones this workflow uses.'),
          h('li', project.preparation))),

      missing.length ? h('section.card.guided-missing',
        h('h2', 'This project cannot run this workflow yet'),
        h('ul', missing.map(m => h('li', `It needs ${m.what}. `, h('span.hint', m.how))))) : null,

      missing.length ? null : h('section.card.guided-asks',
        h('h2', 'A few questions about your study'),
        (resp.asks || []).map(ask)),

      h('div.guided-actions',
        button('All workflows', () => go('#/guided'), { icon: 'arrow-left' }),
        resp.run && !resp.run.finished ? button(`Continue at step ${resp.run.step}`, () => go(`#/guided/${id}/${resp.run.step}`), { icon: 'forward' }) : null,
        startBtn)));
  }

  load();
  return {
    onBiom() { if (!gone) load(); },
    destroy() { gone = true; },
  };
}


//_____________________________________________________________________________
// A step

function showStep(container, id, number) {

  let gone   = false;
  let page   = null;     // what the embedded analysis page returned
  let wf     = null, run = null, steps = [], step = null;
  let stored = null;     // the step's settings on screen, as kept
  let kept   = new Set(); // the steps with a result kept for the report
  let keep   = { kept: false, ready: false };

  const head    = h('header.guided-head');
  const pageBox = h('div.guided-page');
  const keepBtn = button('Keep for the report', () => page && page.toggleKeep(), { icon: 'bookmark', kind: 'primary keep-big', disabled: true });
  const changedBox = h('span.guided-changed', { role: 'status' });

  // The settings the user changed on this step are saved with the project,
  // a moment after the last change; back at the suggested ones, forgotten.
  const save = debounce(async (changed) => {
    try {
      const body = changed
        ? { workflow: id, step: number, of: number, settings: JSON.stringify(stored) }
        : { workflow: id, step: number, of: number, reset: true };
      const resp = await call('/api/workflow/progress', body);
      run = resp.run;
    }
    catch (err) { if (!gone) showError(err); }
  }, 600);

  async function load() {
    fill(container, spinner('Loading the step...'));
    let resp, report;
    try {
      [resp, report] = await Promise.all([call('/api/workflow/steps', { workflow: id }), call('/api/report/list')]);
    }
    catch (err) {
      if (!gone) fill(container, h('div.page.narrow', h('h1', 'Guided Analysis'), h('p.warning', icon('triangle-exclamation'), ' ', err.message),
        button('All workflows', () => go('#/guided'), { icon: 'arrow-left' })));
      return;
    }
    if (gone) return;
    wf = resp.workflow; run = resp.run; steps = resp.steps || [];
    if (!run) { go(`#/guided/${id}`); return; }
    kept = new Set((report.items || []).filter(it => it.workflow === id).map(it => it.workflow_step));

    // A step whose conditions do not hold for these answers: the next one that does.
    step = steps.find(s => s.number === number) || steps.find(s => s.number > number) || steps[steps.length - 1];
    if (!step) { go(`#/guided/${id}`); return; }
    if (step.number !== number) { window.history.replaceState(null, '', window.location.pathname + `#/guided/${id}/${step.number}`); number = step.number; }

    // Where the user stands.
    if (run.step !== number) call('/api/workflow/progress', { workflow: id, step: number }).then(r => { run = r.run; }).catch(() => {});

    const mine = (run.settings || {})[String(number)];
    stored = mine || step.settings;
    draw(!!mine);
  }

  function index() { return steps.indexOf(step); }

  function move(to) {
    flush({ step: to.number }).catch(() => {});
    go(`#/guided/${id}/${to.number}`);
  }

  // Leaving the step: its changes not yet saved, saved now, with where the
  // user goes next.
  function flush(extra = {}) {
    save.cancel();
    const changed = !A.sameState(A.cleanState(stored), A.cleanState(step.settings));
    const body = changed
      ? { workflow: id, step: number, of: number, settings: JSON.stringify(stored), ...extra }
      : { workflow: id, step: number, of: number, reset: true, ...extra };
    return call('/api/workflow/progress', body).then(r => { run = r.run; return r; });
  }

  async function finish() {
    try { await flush({ finished: true }); }
    catch (err) { showError(err); return; }
    go('#/report');
  }

  function drawChanged(changed) {
    fill(changedBox, changed
      ? [icon('pen'), ' Changed from the suggested settings ',
         h('button.link-button', { type: 'button', onclick: () => page && page.reset() }, 'Reset to suggested')]
      : [icon('check'), ' The suggested settings']);
    changedBox.classList.toggle('on', changed);
  }

  function drawKeep() {
    keepBtn.disabled = !keep.ready && !keep.kept;
    keepBtn.classList.toggle('on', keep.kept);
    keepBtn.setAttribute('aria-pressed', String(keep.kept));
    fill(keepBtn, icon(keep.kept ? 'circle-check' : 'bookmark'), h('span', keep.kept ? 'Kept for the report' : 'Keep for the report'));
    keepBtn.title = keep.kept ? 'This result is in the Report. Click to take it out.' : 'Keep this result, with its settings, for the Report';
    if (keep.kept) kept.add(number); else kept.delete(number);
    drawDots();
  }

  const dots = h('ol.guided-dots', { 'aria-label': 'Steps' });

  function drawDots() {
    fill(dots, steps.map((s, i) => h('li', { class: [s === step ? 'here' : '', kept.has(s.number) ? 'kept' : ''].join(' ').trim() },
      h('button', { type: 'button', title: `Step ${i + 1}: ${s.title}${kept.has(s.number) ? ' (kept)' : ''}`,
        'aria-current': s === step ? 'step' : null, onclick: () => { if (s !== step) move(s); } },
        kept.has(s.number) ? icon('check') : String(i + 1)))));
  }

  function draw(changed) {

    const i     = index();
    const last  = i === steps.length - 1;
    const prev  = i > 0 ? steps[i - 1] : null;
    const next  = last ? null : steps[i + 1];

    const nav = h('div.guided-nav',
      button('Back', () => move(prev), { icon: 'arrow-left', disabled: !prev, title: prev ? `Step ${i}: ${prev.title}` : null }),
      last ? null : button('Skip', () => move(next), { icon: 'forward', title: 'Go on without keeping this result' }),
      last
        ? button('Finish: open the Report', finish, { icon: 'file-lines', kind: 'primary' })
        : button('Next', () => move(next), { icon: 'arrow-right', kind: 'primary', title: `Step ${i + 2}: ${next.title}` }));

    const explore = button('Open in Explore', () => {
      flush().catch(() => {});
      go(A.buildHash('page', step.page, A.encodeState(stored || {})));
    }, { icon: 'arrow-up-right-from-square', title: `Open the ${step.label} page with these settings, outside the workflow` });

    fill(head,
      h('div.guided-bar',
        h('p.guided-crumbs', h('a', { href: '#/guided' }, 'Guided Analysis'), ' / ',
          h('a', { href: `#/guided/${id}`, title: 'The questions, and starting again' }, wf.title)),
        dots,
        h('span.guided-count', `Step ${i + 1} of ${steps.length}`),
        nav),
      h('div.guided-say',
        h('div.guided-text',
          h('h1', step.title),
          h('p', step.say),
          (step.notes || []).map(n => h('p.hint', icon('circle-info'), ' ', n)),
          step.status === 'unmet' || step.status === 'error' ? h('p.warning', icon('triangle-exclamation'), ' ', step.message) : null),
        h('div.guided-keep', keepBtn, changedBox, explore)));

    fill(container, h('div.guided', head, pageBox));
    drawDots();
    drawChanged(changed);
    keep = { kept: false, ready: false };
    drawKeep();

    if (page && page.destroy) page.destroy();
    page = null;
    if (step.status === 'unmet') {
      fill(pageBox, h('div.page.narrow', h('p', 'This step cannot run on this project. Skip it, or set what it needs and come back.')));
      return;
    }
    page = analysis.show(pageBox, step.page, null, {
      initial:   A.cleanState(stored),
      suggested: A.cleanState(step.settings),
      workflow:  id,
      step:      number,
      onChange({ stored: now, changed: diff }) {
        if (gone) return;
        const was = JSON.stringify(A.canonical(stored));
        stored = now;
        drawChanged(diff);
        if (JSON.stringify(A.canonical(now)) !== was) save(diff);
      },
      onKeep(k) {
        if (gone) return;
        if (k.kept && !keep.kept) notify(`Kept for the report: step ${index() + 1} of "${wf.title}".`);
        keep = k;
        drawKeep();
      },
    });
  }

  load();

  return {
    // The project's state changed (a role set, a preparation saved for the
    // project): the steps are worked out again.
    onBiom(biom, before) {
      if (gone) return;
      if (before && biom.node_id !== before.node_id) { go('#/guided'); return; }
      load();
    },
    destroy() {
      gone = true;
      save.cancel();
      if (page && page.destroy) page.destroy();
    },
  };
}
