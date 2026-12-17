// "My account": the signed-in person's name and institution, their email
// address and their password, each changed by itself. The address and the
// password ask for the current password; a new address is used only once the
// link sent to it was opened.

import { h, fill, button, newId } from '../dom.js';
import { call, startSession } from '../api.js';
import { notify, showError, spinner } from '../widgets.js';
import { formOf, passwordField, openSignIn, PASSWORD_MIN } from '../account.js';
import * as store from '../store.js';

const textInput = (value, attrs) => h('input', { id: newId('account'), type: 'text', maxlength: 100, value: value || '', ...attrs });

export function show(container) {

  if (!store.hasAccount() || !store.hasAccounts()) {
    fill(container, h('div.page.narrow', h('h1', 'My account'), h('div.card',
      store.hasAccounts()
        ? [h('p', 'Sign in to see and change your account.'),
           h('div.card-actions', button('Sign in', () => openSignIn(), { icon: 'right-to-bracket', kind: 'primary' }))]
        : h('p.empty', 'This copy of ATIMA runs on your own computer and has no accounts.'))));
    return {};
  }

  const cards = h('div', spinner('One moment...'));
  fill(container, h('div.page.narrow', h('h1', 'My account'), cards));

  function detailsCard(me) {
    const name  = textInput(me.full_name, { autocomplete: 'name' });
    const place = textInput(me.affiliation, { autocomplete: 'organization' });
    return h('section.card', h('h2', 'Details'), formOf({
      fields: [{ label: 'Full name', input: name }, { label: 'Institution', input: place }],
      ok: 'Save',
      submit: async () => {
        draw(await call('/api/account/update', { full_name: name.value, affiliation: place.value }));
        notify('Your details were saved.', 'ok');
        // The bar shows the name: take the session up again, which says it.
        startSession({ resume: store.get('sessionKey') }).catch(showError);
      } }));
  }

  function emailCard(me) {
    const email    = h('input', { id: newId('account'), type: 'email', autocomplete: 'off', maxlength: 254, spellcheck: false });
    const password = passwordField({ id: newId('account'), autocomplete: 'current-password' });
    const card     = h('section.card', h('h2', 'Email address'),
      h('p', 'You sign in with ', h('strong', me.email), '.'),
      formOf({
        fields: [{ label: 'New email address', input: email, ask: 'the new email address' },
          { label: 'Current password', ...password }],
        ok: 'Change address',
        submit: async () => {
          const to = email.value.trim();
          await call('/api/account/email', { email: to, password: password.input.value });
          fill(card, h('h2', 'Email address'), h('p', { role: 'status' }, `We sent a link to ${to}. Your address changes when you open it; until then you sign in with ${me.email}.`));
        } }));
    return card;
  }

  function passwordCard(me) {

    // An account from before atima kept passwords.
    if (!me.has_password) {
      const card = h('section.card', h('h2', 'Password'),
        h('p', 'This account has no password yet. You need one to sign in from now on.'),
        h('div.card-actions', button('Email me a link to choose one', () => call('/api/account/forgot', { email: me.email })
          .then(() => fill(card, h('h2', 'Password'), h('p', { role: 'status' }, `We sent a link to ${me.email}. It works for one hour.`)))
          .catch(showError), { icon: 'envelope', kind: 'primary' })));
      return card;
    }

    const now  = passwordField({ id: newId('account'), autocomplete: 'current-password' });
    const next = passwordField({ id: newId('account'), autocomplete: 'new-password' });
    return h('section.card', h('h2', 'Password'), formOf({
      fields: [{ label: 'Current password', ...now },
        { label: 'New password', ...next, ask: 'a new password', hint: `At least ${PASSWORD_MIN} characters.` }],
      ok: 'Change password',
      submit: async () => {
        await call('/api/account/password', { password: now.input.value, new_password: next.input.value });
        now.input.value = next.input.value = '';
        notify('Your password was changed, and your other browsers were signed out.', 'ok');
      } }));
  }

  const draw = me => fill(cards, detailsCard(me), me.has_password ? emailCard(me) : null, passwordCard(me));

  call('/api/account/details').then(draw).catch(err => { fill(cards, h('p.empty', 'Your account could not be shown.')); showError(err); });

  return { onBiom: () => {} };
}
