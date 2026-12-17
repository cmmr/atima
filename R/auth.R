#______________________________________________________________________________
# Who is asking: authentication modes, auth tokens and the auth cookie.
#
# `run(auth = )` chooses one of two modes.
#
#   "none"  For one person on their own computer. The server only listens on
#           the loopback interface and only answers requests addressed to
#           it by a loopback name. There are no accounts: every session
#           belongs to one implicit owner.
#   "accounts"  For a shared server. Visitors start as guests, and register
#           or sign in with an email address and a password
#           (`R/accounts.R`).
#
# Either way a browser is recognised by one cookie, `auth_token`: a random
# string of which the database keeps only the SHA-256. Tokens expire, and
# are replaced when the browser signs in or out. Each browser tab also has
# a session key, sent in the `x-session-key` header (`R/sessions.r`).
#
# An AI app is recognised differently: on a shared server by a bearer token
# that its user approved (`R/oauth.R`), and only at `/mcp`.
#
# What a signed-in user or a guest may do is not decided here; see
# `R/access.R`.
#______________________________________________________________________________


auth_modes <- c("none", "accounts")


#______________________________________________________________________________
#' Is `host` an address that only this computer can reach?
#' @noRd
is_loopback_host <- function (host) {
  if (!is_scalar_character(host) || is.na(host)) return (FALSE)
  host <- tolower(host)
  host %in% c("localhost", "::1", "[::1]") ||
    grepl("^127\\.[0-9]{1,3}\\.[0-9]{1,3}\\.[0-9]{1,3}$", host)
}


#______________________________________________________________________________
#' The host name in a request's `Host` header, without the port.
#' @noRd
host_name <- function (host_header) {
  if (!is_scalar_character(host_header) || is.na(host_header)) return (NA_character_)
  if (startsWith(host_header, "["))
    return (sub("^(\\[[^]]*\\]).*$", "\\1", host_header))
  sub(":[0-9]*$", "", host_header)
}


#______________________________________________________________________________
#' Stop unless a request may be answered at all in the current mode.
#'
#' Without accounts, the only thing that keeps a web page on some other
#' site from reading the local data is that the browser treats it as a
#' different origin. A page can get around that by pointing its own domain
#' name at 127.0.0.1 ("DNS rebinding"), but its requests then still carry
#' that domain in the `Host` header, so those are refused.
#' @noRd
check_host <- function (REQ, request) {

  if (!identical(REQ[['CONFIG']][['auth']], "none")) return (invisible(TRUE))

  if (!is_loopback_host(host_name(request[['HTTP_HOST']])))
    stop_forbidden("This server only answers requests made to localhost.")

  invisible(TRUE)
}


#______________________________________________________________________________
#' Stop a POST (or DELETE) that another web site made the browser send.
#'
#' Most API calls cannot be made from another site, because they need the
#' `x-session-key` header. Starting a session needs nothing, and its answer
#' sets the auth cookie, so a form on another site could replace a
#' visitor's cookie with a new guest's. Browsers say where a request comes
#' from (`Sec-Fetch-Site`, and `Origin` on every cross-origin POST); a POST
#' that says it comes from elsewhere is refused. Requests that say nothing,
#' such as those from scripts and command-line tools, are let through.
#' @noRd
check_origin <- function (REQ, request) {

  if (!isTRUE(request[['REQUEST_METHOD']] %in% c("POST", "DELETE"))) return (invisible(TRUE))

  header <- function (name) {
    value <- unname(request[['HEADERS']][name])
    if (length(value) != 1 || is.na(value)) NULL else tolower(trimws(value))
  }

  if (isTRUE(header("sec-fetch-site") %in% c("cross-site", "same-site")))
    stop_forbidden("This request came from another web site.")

  origin <- header("origin")

  if (!is.null(origin)) {
    host    <- tolower(request[['HTTP_HOST']] %||% "")
    allowed <- c(paste0("http://", host), paste0("https://", host), tolower(REQ[['CONFIG']][['public_url']]))
    if (!(origin %in% allowed))
      stop_forbidden("This request came from another web site.")
  }

  invisible(TRUE)
}


#______________________________________________________________________________
#' The state the auth code keeps while the server runs.
#'
#' @param mode    `"none"` or `"accounts"`.
#' @param mail    For `"accounts"`: the mail server's settings
#'                (`mail_settings()`), or `NULL`. Its password lives only
#'                here, never in the configuration.
#' @param admins  The administrators' email addresses, or `NULL`.
#' @return An environment.
#' @noRd
auth_new <- function (mode = "none", mail = NULL, admins = NULL) {
  stopifnot(is_one_of(mode, auth_modes))
  as.environment(list(
    mode   = mode,
    mail   = mail,
    admins = admins,
    # AI apps that are in the middle of being connected (`R/oauth.R`).
    oauth  = oauth_state() ))
}


#______________________________________________________________________________
#' The implicit owner of everything in `auth = "none"` mode. The row is made
#' the first time it is needed. The owner is an ordinary user, not a guest
#' (so cleanup never removes them) and not an administrator.
#'
#' A local install has one user, so whatever guests and the accounts of
#' atima 5.0.x left in the database (from before an upgrade) is that user's
#' own work, and the owner takes it over. Accounts with a password are left
#' alone: a database with those came from a shared server.
#' @return A user_id.
#' @noRd
local_owner <- function (DB) {

  sql     <- "SELECT user_id FROM users WHERE is_local = 1"
  user_id <- db_query(DB, sql, "LOwn1")

  if (is.null(user_id))
    user_id <- db_insert(
      DB = DB, table = "users", err_code = "LOwn2",
      full_name = "Local user", is_local = TRUE, is_guest = FALSE )

  user_id <- as.integer(user_id)

  earlier <- db_query(DB, "SELECT user_id FROM users WHERE is_local = 0 AND password IS NULL", "LOwn3")

  for (other in earlier) {
    db_update(DB, "users", other, "LOwn4", is_guest = TRUE)
    adopt_guest(DB, other, user_id)
  }

  if (length(earlier) > 0)
    log_event("info", "local_owner_adopted", users = length(earlier))

  user_id
}


#______________________________________________________________________________
#' Make a new guest: a user who has not signed in, for a browser that comes
#' without a cookie (`api_init_session()`) or an AI app's session that
#' first needs one (`tool_new_guest()`).
#'
#' One address may make only `guests_per_hour` guests an hour, browsers and
#' apps together: every guest has its own job limit, change limit and
#' upload tickets, so new guests without end would get around them. A
#' lecture room, or a hosted AI app's servers, share one address, so the
#' limit is a setting.
#'
#' @return The new guest's user_id.
#' @noRd
guest_new <- function (REQ) {

  DB      <- REQ[['DB']]
  address <- REQ[['CLIENT']][['ip_address']] %||% ""
  cap     <- REQ[['CONFIG']][['guests_per_hour']] %||% guests_per_hour_default

  sql  <- "SELECT COUNT(*) FROM guest_starts WHERE address = ? AND made_utc > ?"
  made <- db_query(DB, sql, "GNew1", list(address, sql_time(Sys.time() - 3600)))

  if (made >= cap) {
    log_event("warn", "guest_cap", made = made)
    stop_http(429L, paste(
      "Too many people have started to use this server from your network in the last hour without signing in.",
      "Sign in, or try again later." ))
  }

  db_insert(DB, "guest_starts", "GNew2", address = address, made_utc = sql_time(Sys.time()))

  user_id <- db_query(DB, "INSERT INTO users DEFAULT VALUES", "GNew3")
  db_update(DB, "users", user_id, "GNew4", full_name = sprintf("Guest %i", user_id))
  # Seen now, so that the cleanup keeps them for `guest_ttl` even after
  # their working copies are gone, with what they saved.
  db_query(DB, "UPDATE users SET seen_utc = CURRENT_TIMESTAMP WHERE user_id = ?", "GNew5", list(user_id))

  as.integer(user_id)
}

# The most guests one address may make in an hour, unless `run()` was
# given `guests_per_hour`.
guests_per_hour_default <- 100L


#______________________________________________________________________________
#' Issue a new auth token for a user.
#'
#' @param ttl  Seconds until it expires.
#' @return `list(auth_token, auth_token_id)`. The token itself is not kept.
#' @noRd
auth_token_new <- function (DB, user_id, ttl) {

  auth_token <- bearer_new()

  auth_token_id <- db_insert(
    DB             = DB,
    table          = "auth_tokens",
    err_code       = "ATNew1",
    user_id        = user_id,
    auth_token_sha = bearer_sha(auth_token),
    expires_utc    = sql_time(Sys.time() + ttl) )

  list(auth_token = auth_token, auth_token_id = as.integer(auth_token_id))
}


#______________________________________________________________________________
#' A new secret that names a browser or an AI app's session to the server
#' (an auth cookie, an `Mcp-Session-Id`): 64 random letters and digits, of
#' which the database keeps only the SHA-256 (`bearer_sha()`).
#' @noRd
bearer_new <- function () random_string(64)

#' What the database keeps of a secret from `bearer_new()`; `NULL` for
#' anything that cannot be one.
#' @noRd
bearer_sha <- function (value) {
  if (!isTRUE(grepl("^[a-zA-Z0-9]{64}$", value))) return (NULL)
  as.character(sha256(value))
}


#______________________________________________________________________________
#' Look up the auth token a request carries.
#'
#' @return `list(auth_token_id, user_id, is_guest, expires_utc)`, or `NULL`
#'         if there is no such token or it has expired.
#' @noRd
auth_token_find <- function (DB, auth_token) {

  sha <- bearer_sha(auth_token)
  if (is.null(sha)) return (NULL)

  sql <- paste0(
    "SELECT auth_token_id, user_id, is_guest, expires_utc",
    " FROM auth_tokens JOIN users USING (user_id)",
    " WHERE auth_token_sha = ? AND expires_utc > ?" )

  db_query(DB, sql, "ATFind1", list(sha, sql_time(Sys.time())))
}


#______________________________________________________________________________
#' Revoke an auth token and close the sessions (browser tabs) that use it.
#' @noRd
auth_token_revoke <- function (DB, auth_token_id) {

  sql <- "UPDATE sessions SET logout_utc = CURRENT_TIMESTAMP, auth_token_id = NULL WHERE auth_token_id = ?"
  db_query(DB, sql, "ATRev1", list(auth_token_id))

  sql <- "DELETE FROM auth_tokens WHERE auth_token_id = ?"
  db_query(DB, sql, "ATRev2", list(auth_token_id))

  invisible(NULL)
}


#______________________________________________________________________________
#' The `Set-Cookie` header for an auth token.
#'
#' `HttpOnly` keeps it from scripts, `SameSite=Lax` keeps it out of requests
#' that other sites make (except a plain link to atima), and `Secure` is
#' added whenever the browser reached atima over HTTPS.
#'
#' @param auth_token  The token, or `NULL` to remove the cookie.
#' @param max_age     Seconds the browser should keep it.
#' @noRd
auth_cookie <- function (REQ, auth_token, max_age = 0) {
  cookie(
    name      = "auth_token",
    value     = auth_token %||% "deleted",
    max_age   = if (is.null(auth_token)) 0L else max(1L, as.integer(max_age)),
    path      = "/",
    same_site = "Lax",
    secure    = isTRUE(REQ[['CLIENT']][['https']]),
    http_only = TRUE )
}


#______________________________________________________________________________
#' Did this request reach atima over HTTPS?
#'
#' httpuv itself only speaks HTTP, so HTTPS means a reverse proxy in front.
#' The answer is yes when `public_url` says the site is served over HTTPS, or
#' when the header named by `forwarded_proto_header` (which must be one the
#' proxy sets itself, such as `X-Forwarded-Proto`) says this request was.
#' @noRd
request_is_https <- function (request, config) {

  if (isTRUE(startsWith(config[['public_url']] %||% "", "https://"))) return (TRUE)

  name <- config[['forwarded_proto_header']]
  if (is.null(name)) return (FALSE)

  value <- unname(request[['HEADERS']][tolower(name)])
  isTRUE(tolower(trimws(strsplit(value %||% "", ",", fixed = TRUE)[[1]][1])) == "https")
}


#______________________________________________________________________________
#' Give the browser of a person who has proved who they are a new auth
#' token.
#'
#' If the browser was a guest until this moment, everything the guest had
#' becomes the user's. With a list of administrators (`run(admins = )`), the
#' list decides, at every sign-in, whether the user is one.
#'
#' @return `list(auth_token, auth_token_id, user_id)`.
#' @noRd
sign_in <- function (REQ, user_id) {

  DB      <- REQ[['DB']]
  user_id <- as.integer(user_id)
  admins  <- REQ[['AUTH']][['admins']]

  if (!is.null(admins)) {
    email <- db_query(DB, "SELECT email FROM users WHERE user_id = ?", "SIn1", list(user_id))
    db_update(DB, "users", user_id, "SIn2", is_admin = is_one_of(email, admins))
  }

  token <- auth_token_new(DB, user_id, REQ[['CONFIG']][['signin_ttl']])

  # Whoever this browser was before, it is not any more. A guest's tabs (or
  # the same person's, signing in again) go on under the new token, with
  # their working copies as they are, unsaved changes included: the guest's
  # work becomes the user's (`adopt_guest()`), and the tab takes its session
  # up again when its page has loaded anew (`api_init_session()`'s
  # `resume`). Another person's tabs are closed.
  previous <- auth_token_find(DB, REQ[['CLIENT']][['auth_token']])

  if (!is.null(previous)) {
    carry <- previous[['is_guest']] || identical(as.integer(previous[['user_id']]), user_id)
    if (carry) {
      sql <- "UPDATE sessions SET auth_token_id = ? WHERE auth_token_id = ? AND logout_utc IS NULL AND for_tools = 0"
      db_query(DB, sql, "SIn5", list(token[['auth_token_id']], previous[['auth_token_id']]))
    }
    auth_token_revoke(DB, previous[['auth_token_id']])
    if (previous[['is_guest']] && !identical(as.integer(previous[['user_id']]), user_id))
      adopt_guest(DB, previous[['user_id']], user_id)
  }

  # Whoever the request was from, the log and the record of use count it as
  # this person's.
  REQ[['SESSION']][['user_id']] <- user_id
  log_event("info", "sign_in", user_id = user_id)

  list(auth_token = token[['auth_token']], auth_token_id = token[['auth_token_id']], user_id = user_id)
}


#______________________________________________________________________________
#' Give everything a guest has to a user, then delete the guest: the one
#' function that signing in uses, from a browser or from an AI app.
#'
#' Collections and grants move over. Where both have a grant on the same
#' project the user keeps theirs, raised to editor if the guest was one.
#' So do the guest's working copies, with their unsaved changes (state,
#' Report items, visit log, workflow progress): a browser tab's
#' (`sessions` with a session key, which `sign_in()` also moves to the new
#' auth token, so that the tab goes on as it was) and an AI app's
#' (`for_tools`). The rule where the account has its own copy of the same
#' project: the guest's copy is kept as it is, and nothing is merged into
#' it. A tab is a copy of its own, as two tabs of one person are, so the
#' account's other tabs keep theirs; an app has one copy per project, so
#' the account's own is dropped, and returned for the app to be told. And
#' what an AI app did as the guest (`R/mcp-session.R`): its uploads, its
#' record of changes and its guest ids and sessions, which from then on
#' open nothing without the user's access token.
#' @return `list(replaced)`, invisibly: the account's own app copies that
#'         gave way (`tool_copies_described()`).
#' @noRd
adopt_guest <- function (DB, guest_id, user_id) {

  # What the guest did counts as the user's from here on (`R/usage.R`).
  usage_adopt(DB, guest_id, user_id)

  db_query(DB, "UPDATE collections SET user_id = ? WHERE user_id = ?", "AGst1", list(user_id, guest_id))

  sql <- paste0(
    "UPDATE permissions SET is_editor = 1",
    " WHERE user_id = ? AND project_id IN (",
    "   SELECT project_id FROM permissions WHERE user_id = ? AND is_editor = 1)" )
  db_query(DB, sql, "AGst2", list(user_id, guest_id))

  sql <- paste0(
    "UPDATE permissions SET user_id = ?",
    " WHERE user_id = ? AND project_id NOT IN (",
    "   SELECT project_id FROM permissions WHERE user_id = ?)" )
  db_query(DB, sql, "AGst3", list(user_id, guest_id, user_id))

  sql <- paste0(
    "UPDATE last_access SET user_id = ?",
    " WHERE user_id = ? AND project_id NOT IN (",
    "   SELECT project_id FROM last_access WHERE user_id = ?)" )
  db_query(DB, sql, "AGst4", list(user_id, guest_id, user_id))

  sql <- paste0(
    "SELECT s.session_id, s.draft_id FROM sessions s JOIN drafts d USING (draft_id)",
    " WHERE s.for_tools = 1 AND s.user_id = ? AND d.project_id IN (",
    "   SELECT d2.project_id FROM sessions s2 JOIN drafts d2 USING (draft_id)",
    "    WHERE s2.for_tools = 1 AND s2.user_id = ?)" )
  older    <- db_query(DB, sql, "AGst6", list(user_id, guest_id), simplify = FALSE)
  replaced <- if (nrow(older) > 0) tool_copies_described(DB, user_id, older[['session_id']]) else list()
  for (i in seq_len(nrow(older)))
    tool_copy_drop(DB, older[['session_id']][[i]], older[['draft_id']][[i]])

  # Browser tabs and app copies alike.
  db_query(DB, "UPDATE sessions SET user_id = ? WHERE user_id = ?", "AGst7", list(user_id, guest_id))
  db_query(DB, "UPDATE app_uploads SET user_id = ? WHERE user_id = ?", "AGst8", list(user_id, guest_id))
  db_query(DB, "UPDATE app_changes SET user_id = ? WHERE user_id = ?", "AGst9", list(user_id, guest_id))
  db_query(DB, "UPDATE mcp_sessions SET user_id = ? WHERE user_id = ?", "AGst10", list(user_id, guest_id))

  # What is left of the guest (duplicate grants, tokens) goes with the row.
  db_query(DB, "DELETE FROM users WHERE user_id = ? AND is_guest = 1", "AGst5", list(guest_id))

  invisible(list(replaced = replaced))
}


#______________________________________________________________________________
#' Sign out: revoke the browser's auth token, which also closes every tab
#' that was using it, and remove the cookie. The page then starts again as
#' a guest.
#' @return list(signed_out = TRUE), with the cookie removed.
#' @noRd
api_sign_out <- function (REQ) {

  session <- REQ[['SESSION']]

  auth_token_revoke(REQ[['DB']], session[['auth_token_id']])

  pool <- REQ[['POOL']]
  if (!is.null(pool)) pool_cancel_session(pool, session[['session_id']])

  unlink(session[['server_temp']], recursive = TRUE, expand = FALSE)

  log_event("info", "sign_out", user_id = session[['user_id']])

  response(list(signed_out = unbox(TRUE)), auth_cookie(REQ, NULL))
}
