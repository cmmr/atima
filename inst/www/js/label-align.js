// Where a control's value starts. A value starts right after its label,
// so one long label does not cramp every other row. Rows next to each
// other whose labels are of about one width share the widest of them
// (`--label-w` on the row), so their values line up.

const NEAR = 36;   // px: labels this close in width count as one width

/** Set `--label-w` on the rows of every `.controls` under `root`. */
export function alignLabels(root = document) {
  const rows = [...root.querySelectorAll('.control-row')];
  for (const row of rows) row.style.removeProperty('--label-w');

  // Runs of rows in sight, next to each other under one parent.
  const runs = [];
  let run = null, last = null;
  for (const row of rows) {
    const name = row.firstElementChild;
    const w    = name ? name.getBoundingClientRect().width : 0;
    if (!w) continue;                                   // hidden
    const ctl  = row.parentElement;
    const next = last && ctl.parentElement === last.parentElement && between(last, ctl);
    if (run && next && Math.max(run.max, w) - Math.min(run.min, w) <= NEAR) {
      run.rows.push(row); run.max = Math.max(run.max, w); run.min = Math.min(run.min, w);
    } else {
      run = { rows: [row], max: w, min: w };
      runs.push(run);
    }
    last = ctl;
  }
  for (const r of runs)
    if (r.rows.length > 1)
      for (const row of r.rows) row.style.setProperty('--label-w', `${Math.ceil(r.max)}px`);
}

/** Is `b` the next control in sight after `a` (only hidden ones between)? */
function between(a, b) {
  for (let el = a.nextElementSibling; el; el = el.nextElementSibling) {
    if (el === b) return true;
    if (el.getClientRects().length) return false;
  }
  return false;
}

/** Keep the rows aligned as controls are drawn, shown and hidden. */
export function watchLabels() {
  let due = false;
  const later = () => {
    if (due) return;
    due = true;
    requestAnimationFrame(() => { due = false; alignLabels(); });
  };
  new MutationObserver(later).observe(document.body,
    { childList: true, subtree: true, attributes: true, attributeFilter: ['open', 'hidden', 'class'] });
  window.addEventListener('resize', later);
  if (document.fonts && document.fonts.ready) document.fonts.ready.then(later);
  later();
}
