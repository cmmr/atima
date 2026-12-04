-- Schema version 14.
--
-- Sessions for AI apps, and a limit on new guests (`R/mcp-session.R`).
--
--  * mcp_sessions holds the sessions of AI apps that speak a revision of
--    MCP with sessions (2025-03-26 to 2025-11-25): the server gives one in
--    the `Mcp-Session-Id` header of its answer to `initialize`, and the
--    app sends it with every request after. For an app that has not signed
--    in it does what a browser's auth cookie does: it names the guest the
--    app works as (`user_id`, set when the app first needs one, NULL
--    before). For an app that has signed in, `user_id` is the account, and
--    the id alone opens nothing: the app's access token says who it is.
--    The id is a bearer secret, kept as SHA-256 only, like an auth token.
--    It expires `guest_days` after its last use. Ending the session, or
--    its expiry, ends the guest with it.
--
--  * guest_starts records when a guest was made, and from which address,
--    for the limit on new guests per address and hour (`guests_per_hour`),
--    which applies to browsers and AI apps alike. Rows are removed after
--    an hour.
--
--  * app_grants.carried: what a guest's session brought to the account
--    when the app signed in (projects and working copies, as JSON), until
--    the app's next tool result has told it; then NULL.

CREATE TABLE mcp_sessions (
  mcp_session_id INTEGER  PRIMARY KEY,
  session_sha    TEXT     NOT NULL,
  user_id        INTEGER      NULL DEFAULT NULL,
  ip_address     TEXT     NOT NULL DEFAULT '',
  created_utc    DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP,
  expires_utc    DATETIME NOT NULL,

  FOREIGN KEY (user_id) REFERENCES users (user_id) ON DELETE CASCADE
);

CREATE UNIQUE INDEX mcp_sessions_sha     ON mcp_sessions (session_sha);
CREATE        INDEX mcp_sessions_user    ON mcp_sessions (user_id);
CREATE        INDEX mcp_sessions_expires ON mcp_sessions (expires_utc);


CREATE TABLE guest_starts (
  address  TEXT     NOT NULL,
  made_utc DATETIME NOT NULL DEFAULT CURRENT_TIMESTAMP
);

CREATE INDEX guest_starts_address ON guest_starts (address, made_utc);


ALTER TABLE app_grants ADD COLUMN carried TEXT NULL DEFAULT NULL;
