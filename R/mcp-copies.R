#______________________________________________________________________________
# Working copies for AI apps, and callers who have not signed in.
#
# A browser tab works on a draft of its project: its own copy of the
# project's state, visit log, Report and workflow runs, which Save writes
# into the project (for an editor) and Save as into a new project of the
# user's (for anyone). An AI app gets the same, so that it can do through
# tools what its person could do in a tab, at the same access level.
#
# The working copy of a caller (a user, or a guest) on one project is a
# `sessions` row with `for_tools = 1` and a draft, made the first time the
# caller changes something of the project (`tool(copy = "make")`) and
# found again by user and project on later calls, from any connection of
# theirs. It has no session key and no cookie: nothing outside this server
# can name it, and a caller reaches only their own. It always has the
# saved project's stored file (tools change files only of saved projects,
# as an editor), and if that file changes it takes the saved project's
# file and state again (`tool_copy_open()`). It goes, like a tab's draft,
# when it has not been used for `session_ttl` (`R/cleanup.R`), or when the
# caller discards it.
#
# Tools that read use the caller's working copy if they have one, else the
# saved project (`copy = "use"`): what they read is what the caller would
# see in their tab. Every tool that uses a copy says in its result where
# the copy stands (`working_copy`): whether it has changes the project
# does not, which, and whether this caller can save them.
#
# Save (`save_project`, editors) and Save as (`save_project_as`, anyone
# who can read the project) are the browser's (`save_copy()`,
# `save_copy_as()`); Save writes what the copy changed and leaves what
# others saved meanwhile (`report_merge()`).
#
# A caller who has not signed in, on a server with accounts, is what a
# browser is before it signs in: they can read public projects and work on
# a copy of them, and are a guest (`users.is_guest`) from the first change
# they make. The guest is named by their MCP session or by the `guest_id`
# argument, as a browser's is by its auth cookie (`R/mcp-session.R`): the
# id names the guest on every later call, and when it ends, so does the
# guest. Such a caller
# can do what a guest can in a tab, and no more: no tool that needs the
# `write` scope is offered to them except those a guest may use
# (`guests`: Save as, Save into a project the guest saved as theirs,
# uploads and copies), and one that is asked for is answered with the 401
# that makes an app sign in. Their jobs count against their guest, or,
# before they have one, their address (`tool_job_user()`).
#______________________________________________________________________________


#______________________________________________________________________________
#' The caller's working copy of a project, if they have one that is still
#' kept. One that has not been used for `session_ttl` is gone, as a tab's
#' draft is, even before the cleanup timer has removed it.
#' @return `list(session_id, draft_id, made = FALSE)` or `NULL`.
#' @noRd
tool_copy_find <- function (DB, user_id, project_id, ttl = NULL) {

  sql <- paste(
    "SELECT s.session_id, s.draft_id, s.heartbeat_utc FROM sessions s JOIN drafts d USING (draft_id)",
    "WHERE s.for_tools = 1 AND s.user_id = ? AND d.project_id = ? AND s.logout_utc IS NULL",
    "ORDER BY s.session_id DESC LIMIT 1" )
  row <- db_query(DB, sql, "WCopy1", list(user_id, project_id))
  if (is.null(row)) return (NULL)

  if (!is.null(ttl) && row[['heartbeat_utc']] < Sys.time() - ttl) {
    tool_copy_drop(DB, row[['session_id']], row[['draft_id']])
    return (NULL)
  }

  list(session_id = as.integer(row[['session_id']]), draft_id = as.integer(row[['draft_id']]), made = FALSE)
}


#' Make the caller's working copy of a project: a draft of it, as a tab
#' opening it makes one, held by a session of the caller's that has no key.
#' @noRd
tool_copy_make <- function (REQ, user_id, project_id) {

  DB       <- REQ[['DB']]
  draft_id <- create_draft(DB, project_id)

  session_id <- db_insert(
    DB         = DB,
    table      = "sessions",
    err_code   = "WCopy2",
    user_id    = user_id,
    draft_id   = draft_id,
    ip_address = REQ[['CLIENT']][['ip_address']] %||% "",
    for_tools  = 1L )

  list(session_id = as.integer(session_id), draft_id = as.integer(draft_id), made = TRUE)
}


#' Remove a working copy: its session, then its draft and what belongs to
#' it.
#' @noRd
tool_copy_drop <- function (DB, session_id, draft_id) {
  db_query(DB, "DELETE FROM sessions WHERE session_id = ? AND for_tools = 1", "WCopy3", list(session_id))
  db_query(DB, "DELETE FROM drafts WHERE draft_id = ? AND draft_id NOT IN (SELECT draft_id FROM sessions WHERE draft_id IS NOT NULL)", "WCopy4", list(draft_id))
  invisible(NULL)
}


#' The session of a tool call on its caller's working copy: the saved
#' project's session (`tool_session()`), with the copy's draft and state,
#' as a tab's session has them. The copy is marked as used now.
#'
#' A copy whose stored file is no longer the project's (the project's data
#' was changed since, by an editor) takes the project's file and state;
#' its visit log, Report and workflow runs stay. The result says so.
#' @noRd
tool_copy_open <- function (REQ, session, found) {

  DB    <- REQ[['DB']]
  draft <- db_query(DB, "SELECT bf_id, state FROM drafts WHERE draft_id = ?", "WCopy5", list(found[['draft_id']]), req1 = TRUE)
  note  <- NULL

  if (!identical(as.integer(draft[['bf_id']]), as.integer(session[['bf_id']]))) {
    db_update(DB, "drafts", found[['draft_id']], "WCopy6", bf_id = session[['bf_id']], state = session[['state']])
    draft_base_settings(DB, found[['draft_id']], session[['bf_id']], session[['state']])
    draft[['state']] <- session[['state']]
    note <- paste(
      "The project's data was changed since your working copy was made. The copy now has the saved project's",
      "data and settings; the results it kept, its visit log and its workflows stay." )
  }

  db_query(DB, "UPDATE sessions SET heartbeat_utc = CURRENT_TIMESTAMP WHERE session_id = ?", "WCopy7", list(found[['session_id']]))

  session[['proj_bf_id']] <- session[['bf_id']]
  session[['proj_state']] <- session[['state']]
  session[['state']]      <- draft[['state']]
  session[['draft_id']]   <- found[['draft_id']]
  session[['saved_copy']] <- FALSE
  session[['log_visits']] <- TRUE
  session[['is_saved']]   <- identical(state_parse(draft[['state']]), state_parse(session[['proj_state']]))
  session[['copy']]       <- c(found, list(note = note))
  session
}


#______________________________________________________________________________
#' Add where the caller's working copy stands to the result of a tool that
#' uses one (`tool_copy_status()`).
#' @noRd
tool_copy_result <- function (REQ, tool, out) {
  if (identical(tool[['copy']], "none") || is.null(REQ[['SESSION']][['project_id']]) ||
      !is.list(out[['data']]) || is.null(names(out[['data']])))
    return (out)
  out[['data']][['working_copy']] <- tool_copy_status(REQ)
  out
}


#' Where the working copy of the call's caller and project stands.
#'
#' @return `list(exists, unsaved, parts, can_save, can_save_as,
#'         expires_utc, note)`, and `guest_note` for a caller who has not
#'         signed in: how long what they do is kept, and how to keep it.
#' @noRd
tool_copy_status <- function (REQ) {

  DB      <- REQ[['DB']]
  session <- REQ[['SESSION']]
  caller  <- REQ[['CALLER']]
  copy    <- session[['copy']]
  tools   <- names(mcp_tools(REQ[['CONFIG']], caller))

  can_save    <- "save_project" %in% tools && identical(session[['access']], "editor")
  # Save as makes a caller who has not signed in a guest.
  can_save_as <- "save_project_as" %in% tools

  row <- if (!is.null(copy)) db_query(DB, paste(
    "SELECT s.heartbeat_utc, d.state, p.state AS proj_state FROM sessions s",
    "JOIN drafts d USING (draft_id) JOIN projects p ON p.project_id = d.project_id WHERE s.session_id = ?" ),
    "WCopy8", list(copy[['session_id']]))

  guest <- if (isTRUE(caller[['anonymous']])) list(guest_note = tool_guest_note(REQ))

  if (is.null(row))
    return (c(list(
      exists      = FALSE,
      unsaved     = FALSE,
      parts       = list(),
      can_save    = can_save,
      can_save_as = can_save_as,
      note        = paste(
        "You have no working copy of this project: tools read the saved project. The first change you make",
        "(set_project_state, start_workflow, keep_result, ...) makes one, which only you see." )), guest))

  parts <- tool_copy_parts(DB, copy[['draft_id']], row)

  ttl     <- REQ[['CONFIG']][['session_ttl']] %||% 86400
  expires <- format(row[['heartbeat_utc']] + ttl, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  hours   <- round(ttl / 3600)

  said <- if (length(parts) == 0) "Your working copy has nothing that the saved project does not."
    else if (can_save) "Your working copy has changes that the saved project does not: save_project saves them into it, save_project_as as a new project of yours, discard_changes drops them."
    else if (can_save_as) "Your working copy has changes that the saved project does not. You cannot change this project; save_project_as saves them as a new project of yours, discard_changes drops them."
    else "Your working copy has changes that the saved project does not. This app cannot save them; discard_changes drops them."

  c(
    list(
      exists      = TRUE,
      unsaved     = length(parts) > 0,
      parts       = as.list(parts),
      can_save    = can_save,
      can_save_as = can_save_as,
      expires_utc = expires,
      note        = paste(c(
        copy[['note']], said,
        sprintf("Only you see it. It is kept for %s after its last use, then dropped with its changes.", if (hours == 1) "an hour" else sprintf("%i hours", as.integer(hours))) ),
        collapse = " ") ),
    guest )
}


#' What a working copy has that its saved project does not: `"state"`,
#' `"visit_log"`, `"report"`, `"workflows"`.
#' @param row  The copy's and the project's state, if already read.
#' @noRd
tool_copy_parts <- function (DB, draft_id, row = NULL) {

  if (is.null(row))
    row <- db_query(DB, "SELECT d.state, p.state AS proj_state FROM drafts d JOIN projects p USING (project_id) WHERE d.draft_id = ?",
      "WCopy9", list(draft_id), req1 = TRUE)

  labels <- c(page_visits = "visit_log", report_items = "report", workflow_runs = "workflows")
  c(
    if (!identical(state_parse(row[['state']]), state_parse(row[['proj_state']]))) "state",
    unname(labels[names(which(report_unsaved(DB, draft_id)))]) )
}


#' What a caller who has not signed in is told about keeping their work:
#' the same for both carriers of a guest id, but for how the guest is
#' named and how it ends.
#' @noRd
tool_guest_note <- function (REQ) {

  days  <- round(mcp_session_ttl(REQ[['CONFIG']]) / 86400)
  hours <- round((REQ[['CONFIG']][['session_ttl']] %||% 86400) / 3600)
  span  <- function (n, unit) if (n == 1) paste("a", unit) else sprintf("%i %ss", as.integer(n), unit)
  kept  <- paste(
    sprintf("Unsaved changes in a working copy are dropped after %s without use;", span(hours, "hour")),
    "save_project_as keeps them as a project of the guest's." )
  keep  <- "To keep them for good, call sign_in: they then become the account's, unsaved changes included."

  # A session (2025 revisions) names the guest.
  if (!is.null(REQ[['MCP_SESSION']]) && is.null(REQ[['GUEST_ID']]))
    return (paste(
      "This app has not signed in, so it works as a guest of this MCP session only.", kept,
      "That project, and any project uploaded or copied, last as long as the session: when it ends (the app ends it,",
      sprintf("or does not use it for %s), they are deleted, and nobody can reach them again, this app included.", span(days, "day")),
      keep ))

  # Revision 2026-07-28: the guest id argument names the guest.
  if (is.null(REQ[['GUEST_ID']]))
    return (paste(
      "This app has not signed in and is not a guest yet: tools read the saved projects. The first change you make",
      "(keep_result, set_project_state, save_project_as, an upload, ...) makes you a guest, and its result gives you",
      "a guest_id: send it with every later call in this conversation, and this server keeps your work under it.",
      "Or call sign_in to use your own projects." ))

  paste(
    "This app has not signed in, so it works as the guest its guest_id names: send guest_id with every call.", kept,
    sprintf("What the guest has is kept for %s after the guest_id was last used, then deleted.", span(days, "day")),
    keep )
}


#______________________________________________________________________________
# The tools of the working copy.
#______________________________________________________________________________


#' @noRd
mcp_copy_tools <- function (project) {

  title <- tool_arg(
    spec        = arg_string(min = 1L, max = 200L),
    description = "The new project's title.",
    json        = list(type = "string", minLength = 1L, maxLength = 200L) )

  description <- tool_arg(
    spec        = arg_string(max = 5000L, optional = TRUE),
    description = "The new project's description. Without it, the project's own.",
    json        = list(type = "string", maxLength = 5000L) )

  list(

    tool(
      name        = "order_results",
      title       = "Put the Report's results in order",
      description = paste(
        "Put the results kept for the Report in the order given: every kept result's id (list_report gives them)",
        "once. This changes your working copy." ),
      permission  = "viewer",
      scope       = "read",
      read_only   = FALSE,
      idempotent  = TRUE,
      copy        = "make",
      args        = list(
        project  = project,
        item_ids = tool_arg(
          spec        = arg_json(),
          description = "The kept results' ids, in the order wanted.",
          json        = list(type = "array", items = list(type = "integer", minimum = 1L), minItems = 1L, maxItems = report_max) ))),

    tool(
      name        = "save_project",
      title       = "Save the working copy into the project",
      description = paste(
        "Save your working copy into the project, as Save does in the browser: the project takes the copy's",
        "state (data type, roles, preparation), and the results, visit log entries and workflow progress the copy",
        "added, changed or removed. What others saved meanwhile and your copy did not touch stays. Only for",
        "someone who can edit the project. The working copy then matches the project; ids from list_report change." ),
      permission  = "editor",
      read_only   = FALSE,
      destructive = TRUE,
      idempotent  = TRUE,
      copy        = "use",
      guests      = TRUE,
      args        = list(project = project) ),

    tool(
      name        = "save_project_as",
      title       = "Save the working copy as a new project",
      description = paste(
        "Save your working copy as a new private project of yours, as Save as does in the browser: the project's",
        "data with the copy's state, its kept results, visit log and workflow progress. The project it came from is",
        "not changed. The result's `project` is the new project's key, and the working copy is now that project's." ),
      permission  = "viewer",
      read_only   = FALSE,
      copy        = "make",
      guests      = TRUE,
      args        = list(project = project, title = title, description = description) ),

    tool(
      name        = "discard_changes",
      title       = "Drop the working copy",
      description = paste(
        "Drop your working copy of a project with every change in it that was not saved. Tools then read the saved",
        "project again." ),
      permission  = "viewer",
      scope       = "read",
      read_only   = FALSE,
      destructive = TRUE,
      idempotent  = TRUE,
      copy        = "use",
      args        = list(project = project) ),

    tool(
      name        = "sign_in",
      title       = "Sign in",
      description = paste(
        "Sign in to this server, to use your own projects and those shared with you, and to keep your work. An app",
        "that has not signed in works as a guest, which is deleted after a while unused; signing in moves what the",
        "guest had (working copies with their unsaved changes, projects it saved or uploaded) to the account, under",
        "the same project keys, and the next result lists it under `signed_in`. Send guest_id with this call if you",
        "have one. Calling this asks the app to sign in: it answers with the server's sign-in request, which the app",
        "takes the person through." ),
      permission  = "session",
      modes       = "accounts" ) )
}


#______________________________________________________________________________
#' Put the Report's results in order: `/api/report/order`.
#' @noRd
tool_order_results <- function (REQ, project, item_ids) {
  out <- api_report_order(REQ, item_ids)
  changed(REQ, "The Report's results were put in a new order in your working copy.", items = out[['items']])
}


#______________________________________________________________________________
#' Save: `/api/project/save`, for the caller's working copy.
#' @noRd
tool_save_project <- function (REQ, project) {

  DB      <- REQ[['DB']]
  session <- REQ[['SESSION']]

  if (is.null(session[['copy']]))
    return (list(data = list(project = session[['project_key']], changed = FALSE,
      note = "There is nothing to save: you have no working copy of this project.")))

  row <- db_query(DB, "SELECT title, description, n_samples, n_taxa, has_tree, meta_colnames FROM projects WHERE project_id = ?",
    "TSave1", list(session[['project_id']]), req1 = TRUE)

  save_copy(REQ, row[['title']], row[['description']], row[c("n_samples", "n_taxa", "has_tree", "meta_colnames")])

  changed(REQ, sprintf("Saved the working copy into \"%s\".", session[['title']]))
}


#______________________________________________________________________________
#' Save as: `/api/project/save_as`, for the caller's working copy.
#' @noRd
tool_save_project_as <- function (REQ, project, title, description = NULL) {

  DB      <- REQ[['DB']]
  session <- REQ[['SESSION']]
  from    <- session[['title']]

  row <- db_query(DB, "SELECT description, n_samples, n_taxa, has_tree, meta_colnames FROM projects WHERE project_id = ?",
    "TSvAs1", list(session[['project_id']]), req1 = TRUE)

  new <- save_copy_as(REQ, title, description %||% row[['description']], row[c("n_samples", "n_taxa", "has_tree", "meta_colnames")])
  new <- db_query(DB, "SELECT project_id, access_key FROM projects WHERE project_id = ?", "TSvAs2", list(new[['project_id']]), req1 = TRUE)

  # The copy is now the new project's.
  REQ[['SESSION']][['project_id']]  <- new[['project_id']]
  REQ[['SESSION']][['project_key']] <- new[['access_key']]
  REQ[['SESSION']][['access']]      <- "editor"

  out <- changed(
    REQ, project_id = new[['project_id']],
    change = sprintf("Saved the working copy of \"%s\" as the new project \"%s\".", from, title),
    copied_from = session[['project_key']] )
  out[['data']][['project']] <- new[['access_key']]
  out
}


#______________________________________________________________________________
#' Drop the caller's working copy.
#' @noRd
tool_discard_changes <- function (REQ, project) {

  copy <- REQ[['SESSION']][['copy']]

  if (is.null(copy))
    return (list(data = list(project = REQ[['SESSION']][['project_key']], changed = FALSE,
      note = "You have no working copy of this project, so there was nothing to drop.")))

  tool_copy_drop(REQ[['DB']], copy[['session_id']], copy[['draft_id']])
  REQ[['SESSION']][['copy']] <- NULL

  changed(REQ, "Your working copy was dropped, with the changes in it that were not saved.")
}


#______________________________________________________________________________
#' Sign in. A caller who has not signed in never gets here: their call is
#' answered with the sign-in request (`mcp_call_tool()`).
#' @noRd
tool_sign_in <- function (REQ) {
  name <- REQ[['SESSION']][['full_name']] %||% "a user of this server"
  list(data = list(signed_in = TRUE, note = sprintf("This app is already signed in, as %s.", name)))
}
