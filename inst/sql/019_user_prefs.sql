-- Schema version 19.
--
-- A person's preferences (`R/prefs.R`): how the app behaves for them,
-- kept with their account (a guest's too) so that a new session, on any
-- browser, starts with them. One row a preference, its value as JSON,
-- checked against the preference's rules when it is written and again
-- when it is read.

CREATE TABLE user_prefs (
  user_id     INTEGER  NOT NULL
    REFERENCES users (user_id) ON DELETE CASCADE,
  key         TEXT     NOT NULL,
  value       TEXT     NOT NULL,
  updated_utc DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
  PRIMARY KEY (user_id, key)
);
