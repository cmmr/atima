// A person's initials, for the round mark beside their name in the top bar
// (`accountControl()` in `main.js`). Pure (no page, no imports), so that the
// tests can run it.

// What can follow a comma and is not a given name.
const SUFFIX = /^(jr|sr|ii|iii|iv|md|phd|pharmd|dvm|ms|msc|mph|mba)$/i;

/**
 * The given name's initial, then the family name's. The name is as the
 * identity provider sent it: "Daniel Patrick Smith", or, from some
 * institutions, "Smith, Daniel Patrick". A comma can also come before a
 * suffix or a degree ("Daniel Smith, PhD"), which is left out.
 */
export function initials(name) {
  const parts = String(name || '').split(',').map(part => part.trim())
    .filter(part => part && !SUFFIX.test(part.replace(/[.\s]/g, '')));
  const words = (parts[0] || '?').split(/\s+/);
  const pair  = parts.length > 1 ? [parts[1], words[0]] : words.length > 1 ? [words[0], words[words.length - 1]] : words;
  return pair.map(word => word[0]).join('').toUpperCase();
}
