-- Schema version 20.
--
--  * atima keeps its own accounts: an email address and a password. Signing
--    in through an OpenID Connect provider is gone, and with it the columns
--    `issuer` and `sub`. An account is found by its email address, which is
--    unique again and kept in lower case.
--  * users.password holds a bcrypt hash. NULL: no password was ever kept
--    here (a guest, the local owner, an account of atima 5.0.x). '!': an
--    account that was made by signing in through a provider, which has no
--    password yet. Either kind of account gets one through "Forgot your
--    password?", which proves the email address.
--  * Two accounts may have shared an address (one person, two providers).
--    The one used last keeps the address, and gets the projects and
--    collections of the others.
--  * users.is_local marks the one implicit owner of `auth = "none"`, who
--    was (issuer 'local', sub 'owner').
--  * account_tokens holds the one-use links that were sent by email, as
--    SHA-256 only. `purpose` is 'register' (an account waiting for its
--    address to be confirmed, with the details it will have), 'reset' (a
--    new password) or 'email' (a new address for `user_id`).
--  * legacy_attempts becomes `attempts`: one row per try that is counted
--    against a limit (a password, an email sent), whatever it was for.
--  * legacy_seen remembers which projects of an older atima were already
--    brought over for a person, so that what they delete here afterwards
--    is not imported again the next time they sign in.


-- users ----------------------------------------------------------------------

ALTER TABLE users ADD COLUMN password TEXT NULL DEFAULT NULL;
ALTER TABLE users ADD COLUMN is_local INTEGER NOT NULL DEFAULT 0;

UPDATE users SET is_local = 1 WHERE issuer = 'local' AND sub = 'owner';
UPDATE users SET password = '!' WHERE issuer IS NOT NULL AND is_local = 0;
UPDATE users SET email = NULL WHERE is_guest = 1 OR trim(email) = '';
UPDATE users SET email = lower(trim(email)) WHERE email IS NOT NULL;

CREATE TABLE same_email AS
SELECT u.user_id AS old_id,
       (SELECT k.user_id FROM users k WHERE k.email = u.email
         ORDER BY k.seen_utc DESC, k.user_id DESC LIMIT 1) AS new_id
  FROM users u
 WHERE u.email IS NOT NULL;

DELETE FROM same_email WHERE old_id = new_id;

UPDATE permissions SET is_editor = 1
 WHERE is_editor = 0 AND EXISTS (
   SELECT 1 FROM same_email s JOIN permissions p ON p.user_id = s.old_id
    WHERE s.new_id = permissions.user_id
      AND p.project_id = permissions.project_id AND p.is_editor = 1);

UPDATE OR IGNORE permissions
   SET user_id = (SELECT new_id FROM same_email WHERE old_id = permissions.user_id)
 WHERE user_id IN (SELECT old_id FROM same_email);

UPDATE collections
   SET user_id = (SELECT new_id FROM same_email WHERE old_id = collections.user_id)
 WHERE user_id IN (SELECT old_id FROM same_email);

UPDATE users SET email = NULL WHERE user_id IN (SELECT old_id FROM same_email);

DROP TABLE same_email;

DROP INDEX users_identity;
DROP INDEX users_email;

ALTER TABLE users DROP COLUMN issuer;
ALTER TABLE users DROP COLUMN sub;

CREATE UNIQUE INDEX users_email ON users (email);


-- account_tokens -------------------------------------------------------------

CREATE TABLE account_tokens (
  account_token_id INTEGER  PRIMARY KEY,
  token_sha        TEXT     NOT NULL,
  purpose          TEXT     NOT NULL,
  email            TEXT     NOT NULL,
  user_id          INTEGER      NULL DEFAULT NULL,
  full_name        TEXT         NULL DEFAULT NULL,
  affiliation      TEXT         NULL DEFAULT NULL,
  password         TEXT         NULL DEFAULT NULL,
  expires_utc      DATETIME NOT NULL,

  FOREIGN KEY (user_id) REFERENCES users (user_id) ON DELETE CASCADE
);

CREATE UNIQUE INDEX account_tokens_sha     ON account_tokens (token_sha);
CREATE        INDEX account_tokens_email   ON account_tokens (email);
CREATE        INDEX account_tokens_user    ON account_tokens (user_id);
CREATE        INDEX account_tokens_expires ON account_tokens (expires_utc);


-- attempts -------------------------------------------------------------------

DROP INDEX legacy_attempts_subject;

ALTER TABLE legacy_attempts RENAME TO attempts;
ALTER TABLE attempts RENAME COLUMN legacy_attempt_id TO attempt_id;

CREATE INDEX attempts_subject ON attempts (subject, attempt_utc);


-- legacy_seen ----------------------------------------------------------------

CREATE TABLE legacy_seen (
  legacy_seen_id INTEGER  PRIMARY KEY,
  user_id        INTEGER  NOT NULL,
  source         TEXT     NOT NULL,
  old_project    TEXT     NOT NULL,
  seen_utc       DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,

  FOREIGN KEY (user_id) REFERENCES users (user_id) ON DELETE CASCADE
);

CREATE UNIQUE INDEX legacy_seen_project ON legacy_seen (user_id, source, old_project);

INSERT OR IGNORE INTO legacy_seen (user_id, source, old_project)
SELECT user_id, source, old_project FROM legacy_imports WHERE user_id IS NOT NULL;
