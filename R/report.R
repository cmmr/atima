#______________________________________________________________________________
# What was tried with a project, and what was kept for its Report
# (`inst/sql/010_report.sql`).
#
# The visit log has one entry per page and settings: the steps' functions
# and arguments as checked, and the preparation in force (not the plot, its
# size or its colours). Running the same settings again updates the entry:
# when, by whom, whether it ran or failed and why. A request whose controls
# are not yet enough (`R/needs.R`) is no entry at all.
#
# Both the log and the Report's items, and where each guided workflow
# stands (`R/workflows.R`), belong to the session's working copy (draft)
# and travel with it: a draft starts with a copy of its project's
# rows, Save copies the draft's rows over the project's, Save as gives the
# new project a copy (`report_copy()`). Nothing here goes into the usage
# record.
#
# `workflow` and `workflow_step` say which step of a guided workflow a row
# came from (R7); the page sends them, or leaves them out.
#______________________________________________________________________________


# The most entries the visit log keeps for a draft or project: the oldest
# go first.
visit_log_max <- 200L

# The most results a Report holds.
report_max <- 50L


#______________________________________________________________________________
#' The working copy whose visit log, Report and workflow progress a request
#' reads and writes: the session's draft; or, for a tool call through the
#' MCP endpoint, which has no draft and works on the saved project
#' (`R/mcp-tools.R`), the project itself.
#'
#' @param session  `REQ$SESSION`.
#' @return `list(col, id)`: the column that names the owner in
#'         `page_visits`, `report_items` and `workflow_runs`, and its value;
#'         or `NULL` when there is none.
#' @noRd
working_copy <- function (session) {
  one <- function (x) length(x) == 1 && !is.na(x)
  if (one(session[['draft_id']]))
    return (list(col = "draft_id", id = as.integer(session[['draft_id']])))
  if (isTRUE(session[['saved_copy']]) && one(session[['project_id']]))
    return (list(col = "project_id", id = as.integer(session[['project_id']])))
  NULL
}


#' A query on one owner's rows: `sql` with `{owner}` standing for the
#' owner's column.
#' @noRd
owner_sql <- function (sql, owner) gsub("{owner}", owner[['col']], sql, fixed = TRUE)


#______________________________________________________________________________
#' The settings of a page run that tell one visit from another: the steps
#' that ran, with their functions and arguments as checked, and the
#' preparation in force.
#'
#' @param page     The page's id.
#' @param request  From `check_page_request()`.
#' @param state    The project's state in force.
#' @return `list(key, settings, summary)`: a hash, the settings as JSON,
#'         and one line that says what they were.
#' @noRd
visit_settings <- function (page, request, state) {

  def   <- page_def(page)
  steps <- lapply(request[['steps']][request[['needed']]], function (s) list(fn = s[['fn']], args = s[['args']]))
  prep  <- page_preparation(def, state, request[['preparation']])

  settings <- list(page = page, steps = steps, preparation = prep)

  summary <- vapply(names(steps), FUN.VALUE = "", function (name) {
    s <- steps[[name]]
    sprintf("%s: %s", step_box_title(name, def[['chain']][[name]]), methods_call(s[['fn']], s[['args']]))
  })

  list(
    key      = hash_key("visit", settings),
    settings = settings_json(settings),
    summary  = log_truncate(paste(summary, collapse = "; "), 1000L) )
}


#' Settings as JSON, for the database.
#' @noRd
settings_json <- function (x) {
  as.character(toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA, force = TRUE))
}


#' The settings of a request that was not checked (the project's summary
#' was not in memory and the worker failed before it could say): the
#' request as the browser sent it.
#' @noRd
visit_settings_raw <- function (page, request) {
  raw <- request[['raw']] %||% request
  raw[['plot']] <- NULL
  list(
    key      = hash_key("visit", list(page = page, raw = raw)),
    settings = settings_json(list(page = page, request = raw)),
    summary  = "" )
}


#______________________________________________________________________________
#' Note a page run in the session's visit log: a new entry for settings not
#' run before, else the entry updated.
#'
#' @param visit    From `visit_settings()`.
#' @param request  The request as the browser sent it (to run it again).
#' @param outcome  `"ran"` or `"failed"`.
#' @param message  Why it failed, on one line.
#' @param workflow,workflow_step  The guided workflow and step it came
#'                 from, if any.
#' @return The entry's id.
#' @noRd
log_visit <- function (REQ, page, visit, request, outcome, message = "", workflow = NULL, workflow_step = NULL) {

  DB      <- REQ[['DB']]
  session <- REQ[['SESSION']]
  owner   <- working_copy(session)
  # A tool call that may not change the project leaves no entry in its log.
  if (is.null(owner) || isFALSE(session[['log_visits']])) return (NULL)

  user_id <- session[['user_id']]
  if (length(user_id) != 1 || is.na(user_id)) user_id <- NULL
  who     <- as.character(session[['full_name']] %||% "")
  message <- log_truncate(gsub("[[:space:]]+", " ", as.character(message %||% "")), 300L)
  request <- settings_json(request)

  db_transaction(DB, {

    sql <- owner_sql("SELECT visit_id FROM page_visits WHERE {owner} = ? AND page = ? AND settings_key = ?", owner)
    id  <- db_query(DB, sql, "LVis1", list(owner[['id']], page, visit[['key']]))

    if (is.null(id)) {
      id <- do.call(db_insert, c(
        list(DB = DB, table = "page_visits", err_code = "LVis2"),
        stats::setNames(list(owner[['id']]), owner[['col']]),
        list(page = page, settings_key = visit[['key']], settings = visit[['settings']],
        request = request, summary = visit[['summary']], outcome = outcome, message = message,
        user_id = user_id, who = who, workflow = workflow, workflow_step = workflow_step )))
    } else {
      sql <- paste(
        "UPDATE page_visits SET outcome = ?, message = ?, request = ?, n_runs = n_runs + 1,",
        "last_utc = CURRENT_TIMESTAMP, user_id = ?, who = ?,",
        "workflow = COALESCE(?, workflow), workflow_step = COALESCE(?, workflow_step)",
        "WHERE visit_id = ?" )
      db_query(DB, sql, "LVis3", list(outcome, message, request, user_id %||% NA, who, workflow %||% NA, workflow_step %||% NA, id))
    }

    # The cap: the entries run longest ago go first.
    sql <- owner_sql(owner = owner, paste(
      "DELETE FROM page_visits WHERE {owner} = ? AND visit_id NOT IN",
      "(SELECT visit_id FROM page_visits WHERE {owner} = ? ORDER BY last_utc DESC, visit_id DESC LIMIT ?)" ))
    db_query(DB, sql, "LVis4", list(owner[['id']], owner[['id']], visit_log_max))
  })

  as.integer(id)
}


#' Should a failed page run be in the visit log? A run the user's settings
#' or the server failed (400, 500, a time-out), not one that was replaced,
#' cancelled or turned away because the server was busy.
#' @noRd
visit_failure <- function (e) {
  status <- if (inherits(e, "atima_http_error")) as.integer(e[['status']]) else 500L
  if (!status %in% c(400L, 500L, 504L)) return (NULL)
  if (status == 500L) return ("An internal error.")
  sub("^Argument '[a-z_]+' ", "The request ", plain_message(e))
}


#' The Report item of the session's working copy made from a page and
#' settings, or `NULL`.
#' @noRd
kept_item <- function (REQ, page, key) {
  owner <- working_copy(REQ[['SESSION']])
  if (is.null(owner) || is.null(key)) return (NULL)
  sql <- owner_sql("SELECT MIN(item_id) FROM report_items WHERE {owner} = ? AND page = ? AND settings_key = ?", owner)
  id  <- db_query(REQ[['DB']], sql, "KItem1", list(owner[['id']], page, key))
  if (is.null(id) || is.na(id)) NULL else as.integer(id)
}


#______________________________________________________________________________
#' The visit log of the open project's working copy, newest first, each
#' entry saying whether its result is kept for the Report.
#' @return list(visits)
#' @noRd
api_visits <- function (REQ) {
  session <- REQ[['SESSION']]
  list(visits = visits_json(visit_rows(REQ[['DB']], working_copy(session)), names = shows_names(session)))
}


#' Whether the people who ran and kept results are named, in the visit log,
#' the Report and a workflow's run: only to someone who can edit the
#' project. Others are sent no names at all.
#' @noRd
shows_names <- function (session) identical(session[['access']], "editor")


#' Forget the names of everyone but `user_id` in the visit logs, Reports and
#' workflow runs of some working copies: for a copy that someone who was
#' not shown the names now edits (Save as).
#' @param owners  `list(project_id = , draft_id = )`, either or both.
#' @noRd
report_hide_names <- function (DB, owners, user_id) {
  for (table in c("page_visits", "report_items", "workflow_runs"))
    for (col in names(owners)) {
      sql <- sprintf("UPDATE %s SET who = '' WHERE %s = ? AND user_id IS NOT ?", table, col)
      db_query(DB, sql, "RHide1", list(as.integer(owners[[col]]), user_id %||% NA_integer_))
    }
  invisible(NULL)
}


#' The visit log of a working copy (`working_copy()`), newest first, with
#' `kept`: the Report item made from the same page and settings, or `NA`.
#' @noRd
visit_rows <- function (DB, owner) {
  if (is.null(owner)) owner <- list(col = "draft_id", id = NA_integer_)
  sql <- owner_sql(owner = owner, paste(
    "SELECT v.*, (SELECT MIN(r.item_id) FROM report_items r WHERE r.{owner} = v.{owner}",
    "AND r.page = v.page AND r.settings_key = v.settings_key) AS kept",
    "FROM page_visits v WHERE v.{owner} = ? ORDER BY v.last_utc DESC, v.visit_id DESC" ))
  db_query(DB, sql, "VRows1", list(owner[['id']]), simplify = FALSE)
}


#' Visit rows for the browser; `who` only with `names` (`shows_names()`).
#' @noRd
visits_json <- function (rows, names = FALSE) {
  if (nrow(rows) == 0) return (list())
  label <- function (page) page_def(page)[['label']] %||% page
  lapply(seq_len(nrow(rows)), function (i) {
    r <- rows[i, ]
    out <- list(
      visit_id      = unbox(r$visit_id),
      page          = unbox(r$page),
      label         = unbox(if (r$page %in% built_pages()) label(r$page) else r$page),
      summary       = unbox(r$summary),
      outcome       = unbox(r$outcome),
      message       = unbox(r$message),
      n_runs        = unbox(r$n_runs),
      first_utc     = unbox(format(r$first_utc, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")),
      last_utc      = unbox(format(r$last_utc, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")),
      who           = unbox(r$who),
      kept          = unbox(!is.na(r$kept)),
      workflow      = if (!is.na(r$workflow)) unbox(r$workflow),
      workflow_step = if (!is.na(r$workflow_step)) unbox(r$workflow_step) )
    if (!names) out[['who']] <- NULL
    out
  })
}


#______________________________________________________________________________
#' Copy the visit log and Report items from one owner to another: a
#' project's to a new draft, a draft's to its project on Save (replacing
#' what the project had), or to a new project on Save as.
#'
#' @param from,to  `list(draft_id = )` or `list(project_id = )`.
#' @param replace  Remove the rows `to` had first?
#' @noRd
report_copy <- function (DB, from, to, replace = FALSE) {

  owner <- function (x) if (!is.null(x[['draft_id']])) c("draft_id", x[['draft_id']]) else c("project_id", x[['project_id']])
  src   <- owner(from)
  dst   <- owner(to)
  other <- setdiff(c("draft_id", "project_id"), dst[[1]])

  copy <- function (table, id_col, cols) {
    if (replace) db_query(DB, sprintf("DELETE FROM %s WHERE %s = ?", table, dst[[1]]), "RCopy1", list(as.integer(dst[[2]])))
    sql <- sprintf(
      "INSERT INTO %s (%s, %s, %s) SELECT ?, NULL, %s FROM %s WHERE %s = ? ORDER BY %s",
      table, dst[[1]], other, paste(cols, collapse = ", "), paste(cols, collapse = ", "), table, src[[1]], id_col )
    db_query(DB, sql, "RCopy2", list(as.integer(dst[[2]]), as.integer(src[[2]])))
  }

  copy("page_visits", "visit_id", c(
    "page", "settings_key", "settings", "request", "summary", "outcome", "message", "n_runs",
    "first_utc", "last_utc", "user_id", "who", "workflow", "workflow_step" ))
  copy("report_items", "position", c(
    "position", "page", "settings_key", "summary", "request", "image", "state", "caption", "note",
    "kept_utc", "user_id", "who", "workflow", "workflow_step", "made_from" ))
  # Where each guided workflow stands (`R/workflows.R`).
  copy("workflow_runs", "run_id", c(
    "workflow", "answers", "step", "settings", "started_utc", "updated_utc", "finished_utc", "user_id", "who" ))

  invisible(NULL)
}
