// The pages that people are sent to from elsewhere to sign in or to use a
// link from an email:
//
//   #/signin/<request>   an AI app sent the person here to be approved, and
//                        they have to sign in first (`R/oauth.R`). The
//                        request's name leads back to the approval page.
//   #/verify/<token>     finish registering, or confirm a new address
//   #/reset/<token>      choose a new password
//
// The token is behind the #, so it is in no request for a page, no log and
// no referrer. Nothing happens until the person presses the button: mail
// scanners open links too.

import { h, fill, newId } from '../dom.js';
import { call } from '../api.js';
import { showError, spinner } from '../widgets.js';
import { accountForms, formOf, passwordField, linkButton, arrive, openSignIn, PASSWORD_MIN } from '../account.js';
import * as store from '../store.js';

/** A heading over one card. Returns `{setTitle, card}`. */
function page(container, title) {
  const heading = h('h1', title);
  const card    = h('div.card');
  fill(container, h('div.page.account-page', heading, card));
  return { setTitle: text => { heading.textContent = text; }, card };
}

const notFound = card => fill(card,
  h('p', 'This link has expired, was used already, or was replaced by a newer one.'),
  h('p', linkButton('Ask for a new link', () => openSignIn('forgot')), ' to choose a password, or ',
    linkButton('register again', () => openSignIn('register')), '.'));

/** Ask what a link is for, then draw its page. */
async function withLink(card, token, purposes, draw) {
  fill(card, spinner('One moment...'));
  try {
    const link = await call('/api/account/link', { token: token || '-' });
    if (purposes.includes(link.purpose)) draw(link); else notFound(card);
  } catch (err) {
    if (err.code === 'link_expired') notFound(card);
    else { fill(card, h('p.empty', 'This could not be shown.')); showError(err); }
  }
}

/** The address, to see and for the browser's password manager; not to change. */
function addressField(email) {
  return { label: 'Email address', input: h('input', { id: newId('account'), type: 'email', autocomplete: 'username', readonly: true, value: email }) };
}

export function showSignin(container, request) {

  // Only the name of a request goes into the address, so that nobody can
  // be sent anywhere but to this server's own approval page.
  const known = /^[A-Za-z0-9]{43}$/.test(request || '');
  const next  = () => window.location.assign(known ? `/oauth/authorize?request=${request}` : '/');

  if (store.hasAccount() || !store.hasAccounts()) { next(); return {}; }

  const { setTitle, card } = page(container, 'Sign in');
  const forms = h('div');
  fill(card, known ? h('p', 'An app asks to use ATIMA for you. Sign in first; you then decide what it may do.') : null, forms);
  accountForms(forms, { setTitle, done: next });

  // Registered or signed in in another tab meanwhile: go on from here too.
  const off = store.on('conf', () => { if (store.hasAccount()) next(); });
  return { onBiom: () => {}, destroy: off };
}

export function showVerify(container, token) {

  const { setTitle, card } = page(container, 'Confirm your email address');

  withLink(card, token, ['register', 'email'], link => {

    if (link.purpose === 'email') {
      fill(card, formOf({
        before: h('p', 'Use this address for your ATIMA account from now on?'),
        fields: [addressField(link.email)],
        ok: 'Confirm',
        submit: async () => {
          const { email } = await call('/api/account/verify_email', { token });
          window.history.replaceState(null, '', window.location.pathname + '#/home');
          fill(card, h('p', { role: 'status' }, `Your account's email address is now ${email}. Sign in with it from now on.`),
            h('div.card-actions', h('a.btn.primary', { href: store.hasAccount() ? '#/account' : '#/home' }, 'Continue')));
        } }));
      return;
    }

    setTitle('Finish your account');
    const password = passwordField({ id: newId('account'), autocomplete: 'current-password' });
    fill(card, formOf({
      before: h('p', 'Enter the password you chose when you registered.'),
      fields: [addressField(link.email), { label: 'Password', ...password }],
      ok: 'Finish',
      start: linkButton('Register again', () => openSignIn('register')),
      submit: async () => {
        await call('/api/account/verify', { token, password: password.input.value });
        arrive('#/home');
      } }));
    password.input.focus();
  });

  return { onBiom: () => {} };
}

export function showReset(container, token) {

  const { card } = page(container, 'Choose a new password');

  withLink(card, token, ['reset'], link => {
    const password = passwordField({ id: newId('account'), autocomplete: 'new-password' });
    fill(card, formOf({
      fields: [addressField(link.email),
        { label: 'New password', ...password, ask: 'a new password', hint: `At least ${PASSWORD_MIN} characters.` }],
      ok: 'Save and sign in',
      submit: async () => {
        await call('/api/account/reset', { token, password: password.input.value });
        arrive('#/home');
      },
      after: h('p.hint', 'You are signed out everywhere else, and AI apps you connected have to be connected again.') }));
    password.input.focus();
  });

  return { onBiom: () => {} };
}
