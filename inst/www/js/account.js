// Signing in, registering and asking for a new password: the three forms, in
// a window over the page (`openSignIn()`) or on a page of their own
// (`accountForms()`, used by `pages/signin.js`).
//
// The server answers alike whether or not an address has an account, so
// these forms never say that it has or has not. After signing in the page
// loads again: the server has moved this browser's tabs, with their working
// copies and unsaved changes, to the account, and this tab takes its own
// session up again (`rememberForSignIn()` in `api.js`).

import { h, fill, icon, newId } from './dom.js';
import { call, rememberForSignIn } from './api.js';
import { modal, showError } from './widgets.js';
import * as store from './store.js';

// As `password_min` in `R/accounts.R`, which is what decides.
export const PASSWORD_MIN = 8;

/** A button that looks like a link, for going from one form to another. */
export function linkButton(label, onclick) { return h('button.link-button', { type: 'button', onclick }, label); }

/** A password box with a button that shows what is typed. `{el, input}`. */
export function passwordField({ id, autocomplete }) {
  const input = h('input', { id, type: 'password', autocomplete, required: true, maxlength: 200, spellcheck: false, autocapitalize: 'none' });
  const eye   = h('button.password-eye', { type: 'button', title: 'Show the password', 'aria-label': 'Show the password', 'aria-pressed': 'false',
    onclick: () => {
      const shown = input.type === 'text';
      input.type = shown ? 'password' : 'text';
      eye.setAttribute('aria-pressed', String(!shown));
      fill(eye, icon(shown ? 'eye' : 'eye-slash'));
    } }, icon('eye'));
  return { el: h('div.password-field', input, eye), input };
}

/**
 * One form: labelled boxes one under the other, a place for what is wrong,
 * and a row with the way elsewhere at the left and the button at the right.
 *
 * @param {object} opts  `fields`: a list of `{label, el, input, hint}`;
 *   `ok`: the button's label; `submit()`: called when every required box is
 *   filled in. What the server refuses is said in the form. `start` goes at
 *   the left of the button; `before` and `after`, around the form.
 */
export function formOf({ fields, ok, submit, start = null, before = null, after = null }) {

  const problem = h('p.form-problem', { hidden: true, role: 'alert' });
  const button  = h('button.btn.primary', { type: 'submit' }, ok);
  const say     = text => { problem.textContent = text || ''; problem.hidden = !text; };
  let   busy    = false;

  const onsubmit = async e => {
    e.preventDefault();
    if (busy) return;
    const empty = fields.find(f => !f.input.readOnly && !f.input.value.trim());
    if (empty) { say(`Please enter ${empty.ask || 'your ' + empty.label.toLowerCase()}.`); empty.input.focus(); return; }
    say('');
    busy = true;
    button.disabled = true;
    try { await submit(say); }
    catch (err) {
      // What the person can put right is said here; the rest as any error.
      if ([400, 404, 409, 429].includes(err.status)) say(err.message); else showError(err);
    } finally { busy = false; button.disabled = false; }
  };

  // The browser's own checks are off, so that every refusal looks the same.
  return h('div.account-form', before,
    h('form', { onsubmit, novalidate: true },
      fields.map(f => h('div.field', h('label', { for: f.input.id }, f.label), f.el || f.input, f.hint ? h('p.hint', f.hint) : null)),
      problem,
      h('div.dialog-buttons', h('div.dialog-buttons-start', start), h('div.dialog-buttons-end', button))),
    after);
}

/** "We sent a message": what the register and forgot forms end in. */
function sentNote(email, ...text) {
  return h('div.account-form', { role: 'status' },
    h('p', h('strong', 'Check your email.')), text.map(t => h('p', t)),
    h('p.hint', `It can take a few minutes, and may be in your spam folder. The address you gave is ${email}.`));
}

/**
 * This browser is signed in now: load the page again as the account.
 * @param {string} [hash]  The page to show, if not the one on screen.
 */
export function arrive(hash = null) {
  const conf = store.get('conf');
  if (hash) window.history.replaceState(null, '', window.location.pathname + hash);
  rememberForSignIn(conf && conf.is_guest);
  window.location.reload();
}

/**
 * Show the forms in a place, starting with 'signin', 'register' or 'forgot'.
 * @param {object} opts  `setTitle(text)`: says which form is on screen;
 *   `done()`: called once somebody has signed in.
 */
export function accountForms(container, { view = 'signin', setTitle = () => {}, done = () => arrive() } = {}) {

  // What was typed goes along from form to form.
  const kept = { email: '' };

  const emailField = () => {
    const input = h('input', { id: newId('account'), type: 'email', autocomplete: 'username', maxlength: 254, spellcheck: false,
      autocapitalize: 'none', value: kept.email, oninput: () => { kept.email = input.value.trim(); } });
    return { label: 'Email address', input };
  };

  const go = to => { views[to](); container.querySelector('input')?.focus(); };

  const views = {

    signin() {
      const email    = emailField();
      const password = passwordField({ id: newId('account'), autocomplete: 'current-password' });
      const older    = store.get('conf').legacy_label;
      setTitle('Sign in');
      fill(container, formOf({
        before: older ? h('p.notice-line', `Had an account in ${older}? Sign in with the email address and password you used there. Your account and projects come over by themselves.`) : null,
        fields: [email, { label: 'Password', ...password }],
        ok: 'Sign in',
        start: linkButton('Forgot your password?', () => go('forgot')),
        submit: async () => {
          await call('/api/account/sign_in', { email: email.input.value.trim(), password: password.input.value });
          done();
        },
        after: h('p.account-other', 'New here? ', linkButton('Create an account', () => go('register'))) }));
      // The address is there already: the password is what is missing.
      if (kept.email) password.input.focus();
    },

    register() {
      const email    = emailField();
      const name     = h('input', { id: newId('account'), type: 'text', autocomplete: 'name', maxlength: 100 });
      const place    = h('input', { id: newId('account'), type: 'text', autocomplete: 'organization', maxlength: 100 });
      const password = passwordField({ id: newId('account'), autocomplete: 'new-password' });
      setTitle('Create an account');
      fill(container, formOf({
        fields: [email,
          { label: 'Full name', input: name },
          { label: 'Institution', input: place },
          { label: 'Password', ...password, ask: 'a password', hint: `At least ${PASSWORD_MIN} characters.` }],
        ok: 'Create account',
        start: linkButton('Sign in instead', () => go('signin')),
        submit: async () => {
          await call('/api/account/register', { email: email.input.value.trim(), full_name: name.value, affiliation: place.value, password: password.input.value });
          setTitle('Almost done');
          fill(container, sentNote(kept.email, 'We sent you a link. Open it and enter your password once more to finish your account.'));
        },
        after: h('p.hint', 'Other people on this server can find you by your name and institution, to share projects with you. ',
          h('a', { href: '#/privacy', target: '_blank', rel: 'noopener' }, 'Privacy and terms')) }));
    },

    forgot() {
      const email = emailField();
      setTitle('Choose a new password');
      fill(container, formOf({
        before: h('p', 'Enter your email address. If it has an account, we send a link with which you can choose a new password.'),
        fields: [email],
        ok: 'Send the link',
        start: linkButton('Back to signing in', () => go('signin')),
        submit: async () => {
          await call('/api/account/forgot', { email: email.input.value.trim() });
          fill(container, sentNote(kept.email, 'If that address has an account, a link is on its way. It works for one hour.'));
        } }));
    },
  };

  go(view);
}

/** The forms in a window over the page. */
export function openSignIn(view = 'signin') {
  const m = modal({ title: 'Sign in', size: 'small', className: 'account-dialog' });
  accountForms(m.body, { view, setTitle: m.setTitle });
}
