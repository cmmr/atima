// A person's initials, for the round mark beside their name in the top bar
// (`accountControl()` in `main.js`). Pure (no page, no imports), so that the
// tests can run it.

/**
 * The first name's initial, then the last name's. The server keeps every
 * name as "Daniel Patrick Smith" (`person_name()` in `R/auth-oidc.R`); only
 * a suffix or a degree comes after a comma ("Daniel Smith, PhD").
 */
export function initials(name) {
  const words = String(name || '').split(',')[0].trim().split(/\s+/).filter(Boolean);
  return ((words[0] || '?')[0] + (words.length > 1 ? words[words.length - 1][0] : '')).toUpperCase();
}
