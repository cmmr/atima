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

  DB       <- REQ[['DB']]
  session  <- REQ[['SESSION']]
  draft_id <- session[['draft_id']]
  if (is.null(draft_id)) return (NULL)

  user_id <- session[['user_id']]
  if (length(user_id) != 1 || is.na(user_id)) user_id <- NULL
  who     <- as.character(session[['full_name']] %||% "")
  message <- log_truncate(gsub("[[:space:]]+", " ", as.character(message %||% "")), 300L)
  request <- settings_json(request)

  db_transaction(DB, {

    sql <- "SELECT visit_id FROM page_visits WHERE draft_id = ? AND page = ? AND settings_key = ?"
    id  <- db_query(DB, sql, "LVis1", list(draft_id, page, visit[['key']]))

    if (is.null(id)) {
      id <- db_insert(
        DB = DB, table = "page_visits", err_code = "LVis2",
        draft_id = draft_id, page = page, settings_key = visit[['key']], settings = visit[['settings']],
        request = request, summary = visit[['summary']], outcome = outcome, message = message,
        user_id = user_id, who = who, workflow = workflow, workflow_step = workflow_step )
    } else {
      sql <- paste(
        "UPDATE page_visits SET outcome = ?, message = ?, request = ?, n_runs = n_runs + 1,",
        "last_utc = CURRENT_TIMESTAMP, user_id = ?, who = ?,",
        "workflow = COALESCE(?, workflow), workflow_step = COALESCE(?, workflow_step)",
        "WHERE visit_id = ?" )
      db_query(DB, sql, "LVis3", list(outcome, message, request, user_id %||% NA, who, workflow %||% NA, workflow_step %||% NA, id))
    }

    # The cap: the entries run longest ago go first.
    sql <- paste(
      "DELETE FROM page_visits WHERE draft_id = ? AND visit_id NOT IN",
      "(SELECT visit_id FROM page_visits WHERE draft_id = ? ORDER BY last_utc DESC, visit_id DESC LIMIT ?)" )
    db_query(DB, sql, "LVis4", list(draft_id, draft_id, visit_log_max))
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


#' The Report item of the session's draft made from a page and settings,
#' or `NULL`.
#' @noRd
kept_item <- function (REQ, page, key) {
  draft_id <- REQ[['SESSION']][['draft_id']]
  if (is.null(draft_id) || is.null(key)) return (NULL)
  sql <- "SELECT MIN(item_id) FROM report_items WHERE draft_id = ? AND page = ? AND settings_key = ?"
  id  <- db_query(REQ[['DB']], sql, "KItem1", list(draft_id, page, key))
  if (is.null(id) || is.na(id)) NULL else as.integer(id)
}


#______________________________________________________________________________
#' The visit log of the open project's working copy, newest first, each
#' entry saying whether its result is kept for the Report.
#' @return list(visits)
#' @noRd
api_visits <- function (REQ) {
  list(visits = visits_json(visit_rows(REQ[['DB']], REQ[['SESSION']][['draft_id']])))
}


#' The visit log of a draft, newest first, with `kept`: the Report item
#' made from the same page and settings, or `NA`.
#' @noRd
visit_rows <- function (DB, draft_id) {
  sql <- paste(
    "SELECT v.*, (SELECT MIN(r.item_id) FROM report_items r WHERE r.draft_id = v.draft_id",
    "AND r.page = v.page AND r.settings_key = v.settings_key) AS kept",
    "FROM page_visits v WHERE v.draft_id = ? ORDER BY v.last_utc DESC, v.visit_id DESC" )
  db_query(DB, sql, "VRows1", list(draft_id), simplify = FALSE)
}


#' Visit rows for the browser.
#' @noRd
visits_json <- function (rows) {
  if (nrow(rows) == 0) return (list())
  label <- function (page) page_def(page)[['label']] %||% page
  lapply(seq_len(nrow(rows)), function (i) {
    r <- rows[i, ]
    list(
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
    "kept_utc", "user_id", "who", "workflow", "workflow_step" ))
  # Where each guided workflow stands (`R/workflows.R`).
  copy("workflow_runs", "run_id", c(
    "workflow", "answers", "step", "settings", "started_utc", "updated_utc", "finished_utc", "user_id", "who" ))

  invisible(NULL)
}
