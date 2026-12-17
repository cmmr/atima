#______________________________________________________________________________
# Guests of AI apps: the `Mcp-Session-Id` header and the `guest_id`
# argument, which are to an app that has not signed in what the auth
# cookie is to a browser.
#
# Everyone who has not signed in is a guest (`users.is_guest`), named by a
# secret: a browser by its auth cookie (`R/auth.R`), an app by an id kept
# here, in `mcp_sessions`. What a guest has (working copies with their
# unsaved changes, kept results, visit log, workflow progress, projects,
# uploads) hangs off the guest's user, and is found by it however the id
# came. An app's id comes in one of two carriers, by the revision of MCP
# it speaks:
#
#   * The revisions with an `initialize` handshake (2025-03-26 to
#     2025-11-25) let a server give each app a session: the server puts an
#     id in the `Mcp-Session-Id` header of its answer to `initialize`, the
#     app sends it with every request after, a request without it is
#     answered 400, an id the server does not know (or no longer knows)
#     404, after which the app starts a new session, and `DELETE /mcp`
#     with the header ends one.
#   * Revision 2026-07-28 has no sessions, and any session header it
#     carries is ignored, as that revision asks. It recommends that state a
#     server keeps be named by a handle the server makes and the app passes
#     as a tool argument. Here that is `guest_id`: the first call that
#     needs a guest makes one with a new id, its result gives the id with a
#     sentence that says to send it with every later call, every result
#     for the guest repeats both, and every tool takes it
#     (`tool_definition()`). An id that is unknown, has expired or does not
#     name a guest is refused with one answer, which says to call again
#     without it (`mcp_guest_id_refusal()`).
#
# `mcp_resolve_caller()` reads both carriers, and the access token, and
# says who the caller is; its rules decide when more than one comes. A
# server without accounts has no guests: every caller is its one user.
#
# On a server with accounts:
#
#   * An app that has not signed in is someone who has not signed in, as a
#     browser is before it signs in. Its id names the guest it works as,
#     made when it first needs one (a change to a working copy, Save as, an
#     upload, a copy), inside that call's transaction (`tool_new_guest()`);
#     a browser's guest is made with its cookie, since a tab always has a
#     working copy. The id is a bearer secret like the auth cookie: random,
#     kept as SHA-256 only (`bearer_new()`, `bearer_sha()`), and kept for
#     `guest_days` after its last use, as a browser guest's cookie is. One
#     id is one guest: when it ends (`DELETE /mcp` for a session, or
#     `guest_days` without use), the guest ends with it, and what it had,
#     saved or not, cannot be reached again.
#   * An app that has signed in is who its access token says; a session id
#     is only the protocol's bookkeeping. It is tied to the account, and
#     opens nothing by itself: a request with it and no token is answered
#     with the 401 that makes an app sign in, and one with another person's
#     token as an unknown session (404).
#   * Signing in keeps what the guest did (`mcp_session_upgrade()`). The
#     first request that carries both a valid access token and a guest's
#     id (in either carrier) gives the guest's working copies, uploads and
#     projects to the token's user, through the function that does it when
#     a browser guest signs in (`adopt_guest()`), and from then on the id
#     is the account's, which opens nothing without the token. For an app
#     that only brings its token, the sign-in request a guest is answered
#     with (`oauth_challenge()`) asks for a scope `guest:<code>`, which
#     apps send on in their authorization request: a code that works once,
#     for ten minutes, for that guest. The authorization request that
#     first brings it holds it (`oauth_link_claim()`); the approval page
#     says the guest's work will move; and the move is made when that
#     authorization's code is exchanged for a token, which only the app
#     that asked can do (PKCE). Either way, the app's next tool result
#     says what came over (`signed_in`).
#______________________________________________________________________________


# The header, as httpuv names it (lower case), and as it is sent.
mcp_session_header <- "mcp-session-id"


#______________________________________________________________________________
#' The session an `Mcp-Session-Id` names, if it is one that is still kept.
#' @return `list(mcp_session_id, user_id, is_guest)`: `user_id` is `NA` for a
#'         session that has no guest yet, and `is_guest` is `TRUE` for one
#'         that has none or a guest. Or `NULL`.
#' @noRd
mcp_session_find <- function (DB, value) {

  sha <- bearer_sha(value)
  if (is.null(sha)) return (NULL)

  sql <- paste(
    "SELECT m.mcp_session_id, m.user_id, u.is_guest FROM mcp_sessions m LEFT JOIN users u USING (user_id)",
    "WHERE m.session_sha = ? AND m.expires_utc > ?" )
  row <- db_query(DB, sql, "MSFind1", list(sha, sql_time(Sys.time())))
  if (is.null(row)) return (NULL)

  list(
    mcp_session_id = as.integer(row[['mcp_session_id']]),
    user_id        = as.integer(row[['user_id']]),
    is_guest       = is.na(row[['user_id']]) || isTRUE(as.logical(row[['is_guest']])) )
}


#' Start a session: an id for the app to send, kept as SHA-256 only.
#' @param user_id  The account of an app that has signed in, else `NULL`.
#' @return The id.
#' @noRd
mcp_session_new <- function (REQ, user_id = NULL) {

  value <- bearer_new()

  db_insert(
    DB          = REQ[['DB']],
    table       = "mcp_sessions",
    err_code    = "MSNew1",
    session_sha = bearer_sha(value),
    user_id     = user_id,
    ip_address  = REQ[['CLIENT']][['ip_address']] %||% "",
    expires_utc = sql_time(Sys.time() + mcp_session_ttl(REQ[['CONFIG']])) )

  value
}


#' How long a session is kept after its last use: as long as a guest's
#' auth cookie.
#' @noRd
mcp_session_ttl <- function (config) config[['guest_ttl']] %||% (30 * 86400)


#' A session in use is kept for another `guest_days`, and so is its guest.
#' @noRd
mcp_session_touch <- function (REQ, found) {
  DB <- REQ[['DB']]
  db_update(DB, "mcp_sessions", found[['mcp_session_id']], "MSTch1", expires_utc = sql_time(Sys.time() + mcp_session_ttl(REQ[['CONFIG']])))
  if (!is.na(found[['user_id']]))
    db_query(DB, "UPDATE users SET seen_utc = CURRENT_TIMESTAMP WHERE user_id = ?", "MSTch2", list(found[['user_id']]))
  invisible(NULL)
}


#______________________________________________________________________________
#' Settle who a request to `/mcp` comes from: the one place where the
#' carriers of a guest id are read.
#'
#' Called once the message has been read, since what a session means
#' depends on the revision the app speaks and on the method, and the
#' `guest_id` argument is in the message. After it, a caller is a caller,
#' however they were found: an account (`grant_id` set), a guest
#' (`anonymous`, with `user_id`), or someone who has not signed in and is
#' not a guest yet (`anonymous`, no `user_id`).
#'
#' The rules, in order:
#'
#'   1. A valid access token decides (`caller` from `mcp_identify()`). A
#'      guest carrier that comes with it only names a guest to bring along:
#'      a guest's session id (2025 revisions) or guest id argument (any
#'      revision) moves that guest's work to the account
#'      (`mcp_session_upgrade()`). A session id that names nothing is the
#'      protocol's 404; a `guest_id` that names nothing is left aside, and
#'      the result says to stop sending it.
#'   2. Without a token, on a revision with sessions, the `Mcp-Session-Id`
#'      names the guest. A `guest_id` argument as well must name the same
#'      session, or the call is refused as an unknown guest id is.
#'   3. Without a token, on revision 2026-07-28, the `guest_id` argument
#'      names the guest; a session header is ignored, as that revision
#'      asks.
#'   4. An id that names an account (a signed-in app's session) opens
#'      nothing without that account's token; one that is unknown, expired,
#'      ended, malformed or of another kind (an auth cookie, an access
#'      token) gets one answer, whatever it is. The browser's auth cookie is
#'      never read here (`mcp_identify()`).
#'
#' An app's ids are one kind of secret, kept in `mcp_sessions`: the one a
#' 2025 app is given in the header can be sent as the argument and the
#' other way round, and either names the same guest.
#'
#' @param caller    From `mcp_identify()`.
#' @param msg       The message (`mcp_message()`); `id` is `NULL` for a
#'                  notification.
#' @param legacy    Is the app of the handshake era (`mcp_check_request()`)?
#' @param guest_id  The `guest_id` argument of a tool call, as it came, if
#'                  it had one (`mcp_take_guest_id()`).
#' @return `caller`, for an app that has not signed in with its guest's
#'         `user_id` (or none yet); or a response to send instead (the 401
#'         for a signed-in session's id without its token, the refusal of
#'         an unknown `guest_id`). Stops with a JSON-RPC error for a
#'         missing (400) or unknown (404) session. `REQ$MCP_SESSION` is the
#'         row that names the guest, if there is one; `REQ$GUEST_ID` the
#'         guest id to give back in results (revision 2026-07-28); after
#'         `initialize`, `REQ$MCP_SESSION_ISSUED` is the new session's id.
#' @noRd
mcp_resolve_caller <- function (REQ, caller, msg, legacy, headers, guest_id = NULL) {

  # Guests are for a server with accounts only.
  if (!identical(REQ[['CONFIG']][['auth']], "accounts")) return (caller)

  DB        <- REQ[['DB']]
  signed_in <- !isTRUE(caller[['anonymous']])

  if (isTRUE(legacy)) {
    caller <- mcp_session_resolve(REQ, caller, msg, headers)
    if (inherits(caller, "response")) return (caller)
  }

  if (is.null(guest_id)) return (caller)

  value <- if (is_scalar_character(guest_id) && !is.na(guest_id)) trimws(guest_id)
  found <- if (!is.null(value)) mcp_session_find(DB, value)

  # Rule 1: with a token, a guest's id brings the guest along; anything
  # else is left aside.
  if (signed_in) {
    if (!is.null(found) && found[['is_guest']] && !is.na(found[['user_id']]))
      mcp_session_upgrade(REQ, found, caller, how = "argument")
    else
      REQ[['GUEST_ID_LEFT']] <- TRUE
    return (caller)
  }

  known <- !is.null(found) && found[['is_guest']]
  # Rule 2: the session already says who the guest is.
  if (isTRUE(legacy))
    known <- known && identical(found[['mcp_session_id']], REQ[['MCP_SESSION']][['mcp_session_id']])

  if (!known) return (mcp_guest_id_refusal(msg))

  if (!isTRUE(legacy)) {
    mcp_session_touch(REQ, found)
    REQ[['MCP_SESSION']] <- found
    REQ[['GUEST_ID']]    <- value
    if (!is.na(found[['user_id']])) caller[['user_id']] <- found[['user_id']]
  }

  caller
}


#' The answer to a `guest_id` this server does not know, or that does not
#' name a guest: the same whatever it is, so that it says nothing about
#' ids that were never given. A tool result, so that the model reads it
#' and calls again.
#' @noRd
mcp_guest_id_refusal <- function (msg) {
  mcp_result(msg, list(
    isError = TRUE,
    content = list(list(type = "text", text = paste(
      "Unknown guest_id: this server does not know it, or it has expired or ended. Call the tool again without",
      "guest_id; if it needs a guest, its result gives you a new guest_id to send from then on. What was kept",
      "under the old guest_id cannot be reached any more." ))) ))
}


#' Take the `guest_id` argument out of a tool call, so that the tool's own
#' arguments are checked without it.
#' @return `list(msg, guest_id)`: `guest_id` is `NULL` if the call had none.
#' @noRd
mcp_take_guest_id <- function (msg) {
  args <- msg[['arguments']]
  if (!identical(msg[['method']], "tools/call") || !is.list(args) || is.data.frame(args) || !("guest_id" %in% names(args)))
    return (list(msg = msg, guest_id = NULL))
  guest_id <- args[['guest_id']] %||% NA
  msg[['arguments']] <- args[setdiff(names(args), "guest_id")]
  if (length(msg[['arguments']]) == 0) msg[['arguments']] <- json_object()
  list(msg = msg, guest_id = guest_id)
}


#' The session of a request of the handshake era (rule 2 of
#' `mcp_resolve_caller()`, and the session of a signed-in app).
#' @return `caller`, with its session's guest; or a response to send
#'         instead. Stops with a JSON-RPC error for a missing (400) or
#'         unknown (404) session.
#' @noRd
mcp_session_resolve <- function (REQ, caller, msg, headers) {

  DB        <- REQ[['DB']]
  value     <- unname(headers[mcp_session_header])
  value     <- if (length(value) == 1 && !is.na(value) && nzchar(value)) trimws(value)
  found     <- if (!is.null(value)) mcp_session_find(DB, value)
  signed_in <- !isTRUE(caller[['anonymous']])
  opening   <- identical(msg[['method']], "initialize")

  unknown <- function () mcp_stop(
    code    = -32001L,
    status  = 404L,
    message = paste(
      "Session not found: the Mcp-Session-Id is unknown, has expired or was ended. Start a new session with",
      "initialize. What an app that had not signed in did in the old session cannot be reached any more." ))

  # An access token with a guest's session id: the guest signs in. An app
  # may also bring its old session id with the handshake of a new session.
  if (!is.null(found) && found[['is_guest']] && signed_in) {
    mcp_session_upgrade(REQ, found, caller)
    found[['user_id']]  <- caller[['user_id']]
    found[['is_guest']] <- FALSE
  }

  # The handshake starts a new session, whatever else came with it.
  if (opening) {
    REQ[['MCP_SESSION_ISSUED']] <- mcp_session_new(REQ, if (signed_in) caller[['user_id']])
    return (caller)
  }

  if (is.null(value)) {
    # A notification needs no session.
    if (is.null(msg[['id']])) return (caller)
    mcp_stop(-32600L, paste(
      "Bad request: the Mcp-Session-Id header is missing. This server gives a session in its answer to",
      "initialize, and every later request must send it." ))
  }

  if (is.null(found)) unknown()

  # The id of a signed-in app's session opens nothing by itself, and is
  # nobody else's.
  if (!found[['is_guest']]) {
    if (!signed_in)
      return (oauth_challenge(REQ, description = "This session has signed in: send its access token with every request.", scope = "read"))
    if (!identical(found[['user_id']], caller[['user_id']]))
      unknown()
  }

  mcp_session_touch(REQ, found)
  REQ[['MCP_SESSION']] <- found

  if (!signed_in && !is.na(found[['user_id']]))
    caller[['user_id']] <- found[['user_id']]

  caller
}


#______________________________________________________________________________
#' A guest's session has signed in: everything the guest had becomes the
#' account's (`adopt_guest()`), the session is the account's from now on,
#' and the app's next tool result says what came over (`mcp_carried_add()`).
#'
#' @param found   The session (`mcp_session_find()`), a guest's or one with
#'                no guest yet.
#' @param caller  The signed-in caller (`oauth_caller()`).
#' @noRd
mcp_session_upgrade <- function (REQ, found, caller, how = "session") {

  DB <- REQ[['DB']]

  db_transaction(DB, {

    if (is.na(found[['user_id']])) {
      db_update(DB, "mcp_sessions", found[['mcp_session_id']], "MSUpg1", user_id = caller[['user_id']])
    } else {
      held <- guest_holdings(DB, found[['user_id']])
      held[['replaced']] <- adopt_guest(DB, found[['user_id']], caller[['user_id']])[['replaced']]
      mcp_carried_add(DB, caller[['grant_id']], held)
    }
  })

  log_event("info", "app_guest_signed_in", user_id = caller[['user_id']], grant_id = caller[['grant_id']], how = how)
  invisible(NULL)
}


#' What a guest has that an account would take over: the projects in its
#' tree and its working copies, by key and title.
#' @return `list(projects, working_copies)`, each a list of
#'         `list(project, title)`; a working copy also says which `unsaved`
#'         parts it has.
#' @noRd
guest_holdings <- function (DB, guest_id) {

  key <- function (rows, i) if (is.na(rows[['public_key']][[i]])) rows[['access_key']][[i]] else rows[['public_key']][[i]]

  sql <- paste(
    "SELECT p.title, p.access_key, p.public_key FROM permissions m JOIN projects p USING (project_id)",
    "WHERE m.user_id = ? AND p.deleted_utc IS NULL ORDER BY p.project_id" )
  rows     <- db_query(DB, sql, "GHold1", list(guest_id), simplify = FALSE)
  projects <- lapply(seq_len(nrow(rows)), function (i) list(project = key(rows, i), title = rows[['title']][[i]]))

  list(projects = projects, working_copies = tool_copies_described(DB, guest_id))
}


#' A caller's working copies (an app's: one per project), by key and title,
#' with the parts each has unsaved.
#' @param session_ids  Only these copies; `NULL` for all.
#' @return A list of `list(project, title, unsaved)`.
#' @noRd
tool_copies_described <- function (DB, user_id, session_ids = NULL) {

  sql <- paste(
    "SELECT s.session_id, d.draft_id, p.title, p.access_key, p.public_key FROM sessions s JOIN drafts d USING (draft_id)",
    "JOIN projects p ON p.project_id = d.project_id",
    "WHERE s.for_tools = 1 AND s.user_id = ? AND p.deleted_utc IS NULL ORDER BY s.session_id" )
  rows <- db_query(DB, sql, "GHold2", list(user_id), simplify = FALSE)
  if (!is.null(session_ids)) rows <- rows[rows[['session_id']] %in% session_ids, , drop = FALSE]

  lapply(seq_len(nrow(rows)), function (i) list(
    project = if (is.na(rows[['public_key']][[i]])) rows[['access_key']][[i]] else rows[['public_key']][[i]],
    title   = rows[['title']][[i]],
    unsaved = as.list(tool_copy_parts(DB, rows[['draft_id']][[i]])) ))
}


#' Note on an app's connection what a guest brought to the account, for its
#' next tool result (`tool_signed_in_result()`).
#' @noRd
mcp_carried_add <- function (DB, grant_id, held) {

  if (is.null(grant_id)) return (invisible(NULL))

  before <- db_query(DB, "SELECT carried FROM app_grants WHERE grant_id = ?", "MCarr1", list(grant_id))
  if (!is.null(before) && !is.na(before)) {
    before <- fromJSON(before, simplifyVector = FALSE)
    held   <- list(
      projects       = c(before[['projects']], held[['projects']]),
      working_copies = c(before[['working_copies']], held[['working_copies']]),
      replaced       = c(before[['replaced']], held[['replaced']]) )
  }

  db_update(DB, "app_grants", grant_id, "MCarr2", carried = as.character(mcp_json(held)))
  invisible(NULL)
}


#' Add what a guest brought to the account to the first tool result after
#' the app signed in, once.
#' @noRd
tool_signed_in_result <- function (REQ, out) {

  grant_id <- REQ[['CALLER']][['grant_id']]
  if (is.null(grant_id) || !is.list(out[['data']]) || is.null(names(out[['data']]))) return (out)

  DB      <- REQ[['DB']]
  carried <- db_query(DB, "SELECT carried FROM app_grants WHERE grant_id = ?", "TSIn1", list(grant_id))
  if (is.null(carried) || is.na(carried)) return (out)

  db_update(DB, "app_grants", grant_id, "TSIn2", carried = NULL)

  held <- fromJSON(carried, simplifyVector = FALSE)
  name <- db_query(DB, "SELECT full_name FROM users WHERE user_id = ?", "TSIn3", list(REQ[['CALLER']][['user_id']]))

  replaced <- held[['replaced']] %||% list()

  out[['data']][['signed_in']] <- c(
    list(
      note = paste(c(
        sprintf("This app has signed in, as %s.", name %||% "a user of this server"),
        "What it did before as a guest is now this account's: the projects listed here, and its working copies with",
        "their unsaved changes, under the same project keys. Go on with the project you were using;",
        "save_project_as or save_project keeps a working copy for good.",
        if (length(replaced) > 0) paste(
          "The account already had working copies of its own of some of these projects (`replaced`): the guest's",
          "copy is the one kept, and the account's own was dropped with its unsaved changes." ),
        "Leave guest_id out of later calls: the access token says who you are." ), collapse = " "),
      projects       = held[['projects']] %||% list(),
      working_copies = held[['working_copies']] %||% list() ),
    if (length(replaced) > 0) list(replaced = replaced) )

  out
}


#______________________________________________________________________________
#' Make the caller of a tool who has not signed in a guest, the first time
#' they need one (a working copy, Save as, an upload, a copy), inside the
#' call's transaction: a call that fails makes nobody. An app of the
#' handshake era has a session, and the guest is the session's from then
#' on. An app of revision 2026-07-28 has none: the guest gets a new guest
#' id, which this call's result gives the app (`tool_guest_result()`) to
#' send as the `guest_id` argument of every later call.
#' @noRd
tool_new_guest <- function (REQ, caller) {

  DB      <- REQ[['DB']]
  session <- REQ[['MCP_SESSION']]
  user_id <- guest_new(REQ)

  if (!is.null(session)) {
    db_update(DB, "mcp_sessions", session[['mcp_session_id']], "TGst1", user_id = user_id)
    session[['user_id']] <- user_id
    REQ[['MCP_SESSION']] <- session
  } else {
    value                <- mcp_session_new(REQ, user_id)
    REQ[['MCP_SESSION']] <- mcp_session_find(DB, value)
    REQ[['GUEST_ID']]    <- value
  }

  caller[['user_id']]   <- user_id
  caller[['new_guest']] <- TRUE
  caller
}


#______________________________________________________________________________
#' The sentence every result for a guest of revision 2026-07-28 carries
#' next to its guest id: models do what a result says to do next.
#' @noRd
guest_id_sentence <- function (value) {
  sprintf(
    'Send "guest_id": "%s" with every later tool call in this conversation, unchanged; without it this server cannot find your work.',
    value )
}


#' Give a guest of revision 2026-07-28 its guest id back, at the head of
#' every result, with the sentence that says to send it; tell an app that
#' signed in to stop sending one.
#' @noRd
tool_guest_result <- function (REQ, out) {

  if (!is.list(out[['data']]) || is.null(names(out[['data']]))) return (out)

  value <- REQ[['GUEST_ID']]

  if (!is.null(value) && isTRUE(REQ[['CALLER']][['anonymous']]))
    out[['data']] <- c(list(guest_id = value, guest_id_note = guest_id_sentence(value)), out[['data']][setdiff(names(out[['data']]), c("guest_id", "guest_id_note"))])
  else if (isTRUE(REQ[['GUEST_ID_LEFT']]))
    out[['data']][['guest_id_note']] <- "This app has signed in: leave guest_id out of later calls; the access token says who you are."

  out
}


#' The text a failed call of a guest of revision 2026-07-28 ends with: its
#' guest id, if the guest still exists (a guest made by a call whose
#' changes were undone does not).
#' @noRd
tool_guest_failed <- function (REQ) {
  value <- REQ[['GUEST_ID']]
  if (is.null(value) || !isTRUE(REQ[['CALLER']][['anonymous']]) || is.null(mcp_session_find(REQ[['DB']], value))) return (NULL)
  guest_id_sentence(value)
}


#______________________________________________________________________________
#' `DELETE /mcp`: the app ends its session. A guest's session takes the
#' guest with it: its working copies and anything it saved, which nothing
#' could reach any more. A signed-in app's session needs its token, and
#' ending it changes nothing of the account.
#' @noRd
mcp_delete <- function (REQ, body, headers) {

  if (!identical(REQ[['CONFIG']][['auth']], "accounts"))
    return (response(
      body    = list(error = list(message = unbox("This server has no sessions to end."))),
      status  = 405L,
      headers = list(Allow = "POST") ))

  value <- unname(headers[mcp_session_header])
  if (length(value) != 1 || is.na(value) || !nzchar(value))
    return (response(list(error = list(message = unbox("The Mcp-Session-Id header is missing."))), 400L))

  DB    <- REQ[['DB']]
  found <- mcp_session_find(DB, trimws(value))

  if (is.null(found))
    return (response(list(error = list(message = unbox("Session not found."))), 404L))

  if (!found[['is_guest']]) {
    caller <- mcp_identify(REQ, headers)
    if (inherits(caller, "response")) return (caller)
    if (isTRUE(caller[['anonymous']]))
      return (oauth_challenge(REQ, description = "This session has signed in: send its access token to end it.", scope = "read"))
    if (!identical(caller[['user_id']], found[['user_id']]))
      return (response(list(error = list(message = unbox("Session not found."))), 404L))
  }

  db_query(DB, "DELETE FROM mcp_sessions WHERE mcp_session_id = ?", "MSDel1", list(found[['mcp_session_id']]))

  if (found[['is_guest']] && !is.na(found[['user_id']])) {
    copies <- db_query(DB, "SELECT session_id, draft_id FROM sessions WHERE for_tools = 1 AND user_id = ?", "MSDel2", list(found[['user_id']]), simplify = FALSE)
    for (i in seq_len(nrow(copies)))
      tool_copy_drop(DB, copies[['session_id']][[i]], copies[['draft_id']][[i]])
    db_query(DB, "DELETE FROM users WHERE user_id = ? AND is_guest = 1", "MSDel3", list(found[['user_id']]))
  }

  log_event("info", "mcp_session_ended", user_id = if (found[['is_guest']]) NULL else found[['user_id']])

  response(status = 204L)
}


#______________________________________________________________________________
# Signing in from a guest's session: the link code (`guest:<code>` in the
# scope of the sign-in request).
#______________________________________________________________________________


#' The scope that links a sign-in to the guest's session of this request,
#' if it has one: a new code, which replaces any earlier one of the same
#' session.
#' @return `"guest:<code>"`, or `NULL`.
#' @noRd
mcp_link_scope <- function (REQ) {

  session <- REQ[['MCP_SESSION']]
  if (is.null(session) || !isTRUE(session[['is_guest']]) || !isTRUE(REQ[['CALLER']][['anonymous']])) return (NULL)

  links <- REQ[['AUTH']][['oauth']][['links']]
  if (is.null(links)) return (NULL)

  oauth_sweep(links, oauth_pending_ttl)
  for (key in ls(links))
    if (identical(links[[key]][['mcp_session_id']], session[['mcp_session_id']])) rm(list = key, envir = links)

  code <- random_string(43)
  links[[as.character(sha256(code))]] <- list(created = Sys.time(), mcp_session_id = session[['mcp_session_id']])

  paste0("guest:", code)
}


#' The link code in an authorization request's scope, as the key it is kept
#' under; `NULL` if there is none.
#' @noRd
oauth_link_key <- function (scope) {
  found <- grep("^guest:[A-Za-z0-9]{43}$", oauth_scope_list(scope), value = TRUE)
  if (length(found) != 1) return (NULL)
  as.character(sha256(sub("^guest:", "", found)))
}


#' Is a link held by an authorization that is still under way?
#' @noRd
oauth_link_held <- function (oauth, link) {
  if (!is.null(link[['code_sha']]))
    return (!is.null(oauth_take(oauth[['codes']], link[['code_sha']], oauth_code_ttl, keep = TRUE)))
  if (!is.null(link[['request']]))
    return (!is.null(oauth_take(oauth[['requests']], link[['request']], oauth_pending_ttl, keep = TRUE)))
  FALSE
}


#' An authorization request brings a link code: it holds the link, unless
#' another authorization under way does, or one by another app did.
#' @param request  The name the authorization request is kept under.
#' @return The link's key, or `NULL`.
#' @noRd
oauth_link_claim <- function (REQ, scope, client_id, request) {

  oauth <- REQ[['AUTH']][['oauth']]
  key   <- oauth_link_key(scope)
  link  <- if (!is.null(key)) oauth_take(oauth[['links']], key, oauth_pending_ttl, keep = TRUE)
  if (is.null(link)) return (NULL)

  if (oauth_link_held(oauth, link)) return (NULL)
  if (!is.null(link[['client_id']]) && !identical(link[['client_id']], client_id)) return (NULL)

  link[['client_id']] <- client_id
  link[['request']]   <- request
  link[['code_sha']]  <- NULL
  oauth[['links']][[key]] <- link
  key
}


#' The person approved: the link goes with the authorization code, and with
#' nothing else. Cancelled: the link can be held again.
#' @param code_sha  The SHA-256 of the code, or `NULL` when cancelled.
#' @noRd
oauth_link_answer <- function (REQ, key, request, code_sha = NULL) {

  links <- REQ[['AUTH']][['oauth']][['links']]
  link  <- if (!is.null(key)) oauth_take(links, key, oauth_pending_ttl, keep = TRUE)
  if (is.null(link) || !identical(link[['request']], request)) return (invisible(NULL))

  link[['request']]  <- NULL
  link[['code_sha']] <- code_sha
  links[[key]]       <- link
  invisible(NULL)
}


#' The code of an authorization that held a link has been exchanged for a
#' token: the guest of the linked session signs in, as when an app brings
#' its session with the token (`mcp_session_upgrade()`). The link is used
#' up.
#' @noRd
oauth_link_use <- function (REQ, key, code_sha, user_id, grant_id) {

  links <- REQ[['AUTH']][['oauth']][['links']]
  link  <- if (!is.null(key)) oauth_take(links, key, oauth_pending_ttl)
  if (is.null(link) || !identical(link[['code_sha']], code_sha)) return (invisible(NULL))

  DB  <- REQ[['DB']]
  sql <- "SELECT m.mcp_session_id, m.user_id, u.is_guest FROM mcp_sessions m LEFT JOIN users u USING (user_id) WHERE m.mcp_session_id = ? AND m.expires_utc > ?"
  row <- db_query(DB, sql, "OLUse1", list(link[['mcp_session_id']], sql_time(Sys.time())))
  if (is.null(row)) return (invisible(NULL))

  guest_id <- as.integer(row[['user_id']])
  if (!is.na(guest_id) && !isTRUE(as.logical(row[['is_guest']]))) return (invisible(NULL))

  if (is.na(guest_id)) {
    db_update(DB, "mcp_sessions", row[['mcp_session_id']], "OLUse2", user_id = user_id)
  } else {
    held <- guest_holdings(DB, guest_id)
    held[['replaced']] <- adopt_guest(DB, guest_id, user_id)[['replaced']]
    mcp_carried_add(DB, grant_id, held)
  }

  log_event("info", "app_guest_signed_in", user_id = user_id, grant_id = grant_id, how = "link")
  invisible(NULL)
}
