-- Schema version 15.
--
-- The errors that were ATIMA's own (`R/errors.R`), kept on a shared server
-- for its administrators to look up: the server's internal errors, and the
-- errors in the browser's own code that the page sends (`POST /api/error`).
-- A person who writes "it is broken" can be found by their email address,
-- and an error by the id they were shown.
--
--  * error_id: the id the browser was given.
--  * user_id: the row of `users` at the time, deliberately not a foreign
--    key, so that the record outlasts a guest. email and full_name are as
--    they were then.
--  * project_id, project and file: the project the session had open, its
--    title and the stored BIOM file of its working copy.
--  * details: JSON, everything the log has: the error's class, detail,
--    SQL and parameters, the calls, the project's state, a browser's stack
--    and settings.
--
-- Rows are deleted after `usage_months`.

CREATE TABLE errors (
  error_id   TEXT     PRIMARY KEY,
  at_utc     DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
  source     TEXT     NOT NULL,
  status     INTEGER      NULL DEFAULT NULL,
  route      TEXT         NULL DEFAULT NULL,
  user_id    INTEGER      NULL DEFAULT NULL,
  email      TEXT         NULL DEFAULT NULL,
  full_name  TEXT         NULL DEFAULT NULL,
  project_id INTEGER      NULL DEFAULT NULL,
  project    TEXT         NULL DEFAULT NULL,
  file       TEXT         NULL DEFAULT NULL,
  page       TEXT         NULL DEFAULT NULL,
  user_agent TEXT         NULL DEFAULT NULL,
  message    TEXT     NOT NULL,
  details    TEXT     NOT NULL DEFAULT '{}'
);

CREATE INDEX errors_at    ON errors (at_utc);
CREATE INDEX errors_email ON errors (email);
CREATE INDEX errors_user  ON errors (user_id);
