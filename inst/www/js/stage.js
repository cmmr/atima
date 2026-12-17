// A stage (the home page): sections shown one at a time, in one place, that
// fade from one to the next as the page is scrolled.
//
// The scrolling itself is the browser's: nothing here handles the wheel, a
// finger or a key, or changes how far or how fast the page goes. Each
// section has a stretch of the page to itself, in which it stays in place
// (`position: sticky`, css/app.css); the stretches overlap, so that one is
// still in place while the next fades in over it. All this does is say
// which one is shown (`.on`). After a jump the browser makes (to what its
// search found, or a screen reader reads, or the end of the page), which
// lands a section near its place but not in it, the section shown is moved
// into its place once the page is still; never while a pointer is down (on
// the scroll bar).
//
// Where a section would not fit the window, in a narrow one, for someone
// who asked for less motion, and in print, there is no stage: the sections
// are one above the other, as they are without this script.

/** No stage in a window narrower than this. */
export const MIN_WIDTH = 760;
/** A section's stretch, as a share of the height: Page Down (7/8 of it) never skips one. */
export const STRETCH = 0.9;
/** How much of the height the next section is in place for before it is shown. */
export const OVERLAP = 0.15;
/** How near its place the browser's search brings a section, in heights: what it finds goes to the middle. */
const NEAR = 0.3;
/** What a section leaves free of the height at least, for the dots. */
const ROOM = 64;
/** How much smaller than drawn a figure may be on the stage: its text stays readable. */
const SHRINK = 0.85;

/**
 * Which section is shown.
 * @param {number} y     How far the stage's top is above the window's, in heights of it.
 * @param {number} n     How many sections there are.
 * @param {number} jump  How far it went at once, in heights, when that is more
 *   than scrolling does: a match of the browser's search, or what a screen
 *   reader reads. That brings a section near its place, not into its stretch,
 *   so the one that came in on the side it went to is shown.
 */
export function shownAt(y, n, jump = 0) {
  const i = jump > 0.3 ? Math.floor((y + NEAR) / STRETCH)
    : jump < -0.3 ? Math.ceil((y - NEAR - OVERLAP * 2) / STRETCH) - 1
    : Math.floor((y - OVERLAP) / STRETCH);
  return Math.max(0, Math.min(n - 1, i));
}

/** Where a section is in place, with none of the others' fades near: in heights from the stage's top. */
export function placeOf(i) { return i === 0 ? 0 : i * STRETCH + OVERLAP + 0.1; }

/**
 * @param {Element} stage   Holds a `.stage-part` for each section, in order, and
 *   `nav`; in each, a `.stage-place`, which stays in place, with the section.
 * @param {Element} root    The element that scrolls (`#main`, not the window).
 * @param {Element} nav     Where the dots go.
 * @param {string[]} names  What each section is called, for its dot.
 * @param {function} h      The page's `h()` (dom.js), so that this file has no imports
 *   and the tests can run `shownAt()`.
 * @return {function} Takes the stage down.
 */
export function startStage(stage, root, nav, names, h) {

  // An old browser has the sections one above the other.
  if (!('ResizeObserver' in window)) return () => {};

  const parts    = [...stage.querySelectorAll('.stage-part')];
  const sections = parts.map(p => p.firstElementChild.firstElementChild);
  const still = window.matchMedia('(prefers-reduced-motion: reduce)');
  let   on = -1, last = 0, frame = 0, jumped = false, held = false, settle = 0;

  const up   = () => stage.classList.contains('staged');
  const high = () => root.clientHeight || 1;
  const y    = () => (root.getBoundingClientRect().top - stage.getBoundingClientRect().top) / high();

  // Going back shows the earlier section at once: its fade was seen.
  function show(i) {
    if (i === on) return;
    stage.classList.toggle('back', i < on);
    on = i;
    parts.forEach((p, k) => p.classList.toggle('on', k === i));
    dots.forEach((d, k) => { if (k === i) d.setAttribute('aria-current', 'true'); else d.removeAttribute('aria-current'); });
    next.classList.toggle('last', i === parts.length - 1);
  }

  // The dots are there while the stage is, not as it comes or goes.
  const here = at => stage.classList.toggle('here', at > -0.05 && at < (parts.length - 1) * STRETCH + 0.75);

  function go(i) {
    show(i);
    root.scrollTop += (placeOf(i) - y()) * high();
    last = y();
  }

  const dots = names.map((name, i) => h('button.stage-dot', { type: 'button', title: name, 'aria-label': name, onclick: () => go(i) }));
  const next = h('button.stage-next', { type: 'button', title: 'Next', 'aria-label': 'Next',
    onclick: () => (on < parts.length - 1 ? go(on + 1) : stage.nextElementSibling?.scrollIntoView({ behavior: 'smooth' })) },
    h('i', { class: 'fa-solid fa-chevron-down', 'aria-hidden': 'true' }));
  nav.replaceChildren(h('div', ...dots, next));

  function scrolled() {
    frame = 0;
    if (!up()) return;
    const now = y();
    if (Math.abs(now - last) > 0.3) jumped = true;
    show(shownAt(now, parts.length, now - last));
    here(now);
    last = now;
    clearTimeout(settle);
    settle = setTimeout(settled, 160);
  }
  // Still, after a jump: the section shown, in its place, where it is on the stage.
  function settled() {
    if (!jumped || held || !up()) return;
    jumped = false;
    const now = y();
    if (now > -0.05 && now < (parts.length - 1) * STRETCH + 0.75) go(on);
  }
  const press   = () => { held = true; };
  const release = () => { held = false; settle = setTimeout(settled, 160); };
  const onScroll = () => { if (!frame) frame = requestAnimationFrame(scrolled); };

  // The keyboard (or a screen reader) reached something in a section.
  const onFocus = e => {
    const i = parts.findIndex(p => p.contains(e.target));
    if (up() && i >= 0 && i !== on) go(i);
  };

  // The stage is up where every section fits. When that changes, the
  // section on screen stays on screen.
  function fit() {
    const was = up(), now = y();
    const mid = root.getBoundingClientRect().top + high() / 2;
    const at  = was ? (now >= 0 ? on : -1) : sections.findIndex(s => { const r = s.getBoundingClientRect(); return r.top <= mid && r.bottom >= mid; });
    stage.style.setProperty('--stage', `${high()}px`);
    let is = !still.matches && root.clientWidth >= MIN_WIDTH;
    if (is) {
      stage.classList.add('staged');
      is = sections.every(s => s.offsetHeight <= high() - ROOM) &&
        [...stage.querySelectorAll('.feature-figure img')].every(i => i.offsetHeight >= SHRINK * Number(i.getAttribute('height')));
    }
    stage.classList.toggle('staged', is);
    if (is !== was && at > 0) { if (is) go(at); else sections[at].scrollIntoView({ block: 'center' }); }
    last = y();
    if (is) { show(shownAt(last, parts.length)); here(last); }
  }

  const sizes = new ResizeObserver(fit);
  sizes.observe(root);
  root.addEventListener('scroll', onScroll, { passive: true });
  root.addEventListener('pointerdown', press, { passive: true });
  window.addEventListener('pointerup', release, { passive: true });
  stage.addEventListener('focusin', onFocus);
  still.addEventListener('change', fit);
  fit();

  return () => {
    sizes.disconnect();
    if (frame) cancelAnimationFrame(frame);
    clearTimeout(settle);
    root.removeEventListener('scroll', onScroll);
    root.removeEventListener('pointerdown', press);
    window.removeEventListener('pointerup', release);
    still.removeEventListener('change', fit);
  };
}
