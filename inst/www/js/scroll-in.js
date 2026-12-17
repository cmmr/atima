// Sections that come in as they are scrolled to, one at a time (the home
// page). A section waits out of sight (`.scroll-in`, css/app.css) until it
// reaches the lower part of the scrolling area, and then stays.
//
// Nothing depends on it: without IntersectionObserver, or for someone who
// asked for less motion, the sections are simply there, and they are shown
// when the observer does not answer, when the keyboard reaches one, and in
// print.

/** If the observer has said nothing after this long, every section is shown. */
export const PATIENCE = 1500;

/**
 * @param {Element[]} sections  The sections, in order.
 * @param {Element} root        The element that scrolls (`#main`, not the window).
 * @return {function} Stops watching, and shows what is still waiting.
 */
export function scrollIn(sections, root) {

  const still = !('IntersectionObserver' in window) || window.matchMedia('(prefers-reduced-motion: reduce)').matches;
  if (still) return () => {};

  const show  = el => el.classList.add('shown');
  let   heard = false, timer = null;

  const observer = new IntersectionObserver(entries => {
    heard = true;
    for (const e of entries) if (e.isIntersecting) { show(e.target); observer.unobserve(e.target); }
  }, { root, rootMargin: '0px 0px -15% 0px' });

  for (const el of sections) {
    el.classList.add('scroll-in');
    el.addEventListener('focusin', () => show(el), { once: true });
    observer.observe(el);
  }

  const stop = () => { clearTimeout(timer); observer.disconnect(); sections.forEach(show); };
  // A tab in the background draws nothing and its observer waits: so does this.
  const check = () => { if (heard) return; if (document.hidden) timer = setTimeout(check, PATIENCE); else stop(); };
  timer = setTimeout(check, PATIENCE);

  return stop;
}
