#______________________________________________________________________________
# What was tried with a project, and what was kept for its Report
# (`inst/sql/010_report.sql`).
#
# The visit log has one entry per page and settings: the steps' functions
# and arguments as checked, and the preparation in force (not the plot, its
# size or its colors). Running the same settings again updates the entry:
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
  if (isTRUE(request[['tree_rank']])) state <- state_features(state)
  steps <- lapply(request[['steps']][request[['needed']]], function (s) c(
    list(fn = s[['fn']], args = s[['args']]),
    if (identical(s[['order']][['from']], "given")) list(order = s[['order']][['levels']]) ))
  prep  <- page_preparation(def, state, request[['preparation']])

  # The second project by its number alone: who may see this project may
  # not be able to see that one (`R/second-project.R`).
  second   <- request[['second']][['project']]
  # The one level of a split that is shown; the split itself is among the
  # steps' arguments.
  split    <- request[['split']]
  settings <- c(list(page = page, steps = steps, preparation = prep), if (!is.null(second)) list(second = second),
                if (!is.null(split[['level']])) list(split = split[c("by", "level")]))

  summary <- vapply(names(steps), FUN.VALUE = "", function (name) {
    s <- steps[[name]]
    sprintf("%s: %s%s", step_box_title(name, def[['chain']][[name]]), methods_call(s[['fn']], s[['args']]),
      if (!is.null(s[['order']])) sprintf(", in the order %s", paste(s[['order']], collapse = ", ")) else "")
  })

  list(
    key      = hash_key("visit", settings),
    settings = settings_json(settings),
    summary  = log_truncate(paste(c(if (!is.null(second)) "With the table of a second project",
      if (!is.null(split[['level']])) sprintf("The level '%s' of '%s'", split[['level']], split[['by']]), summary), collapse = "; "), 1000L) )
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
        "UPDATE page_visits SET outcome = ?, message = ?, request = ?, n_runs = n_runs + 1, changed = 1,",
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
#' @param second  Did it borrow a second project's table? What went wrong is
#'                then not kept, since the words could name what is in it,
#'                and others who see this project can read the log.
#' @noRd
visit_failure <- function (e, second = FALSE) {
  status <- if (inherits(e, "atima_http_error")) as.integer(e[['status']]) else 500L
  if (!status %in% c(400L, 500L, 504L)) return (NULL)
  if (status == 500L) return ("An internal error.")
  if (second) return ("The two projects' tables could not be analysed together with these settings.")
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
#' The tables that belong to a working copy and travel with it: each with
#' its id column, the columns that tell one row from another within an
#' owner (its key), and the columns copied.
#' @noRd
report_tables <- list(
  page_visits = list(id = "visit_id", key = c("page", "settings_key"), cols = c(
    "page", "settings_key", "settings", "request", "summary", "outcome", "message", "n_runs",
    "first_utc", "last_utc", "user_id", "who", "workflow", "workflow_step" )),
  report_items = list(id = "item_id", key = c("page", "settings_key"), cols = c(
    "position", "page", "settings_key", "summary", "request", "image", "state", "caption", "note",
    "kept_utc", "user_id", "who", "workflow", "workflow_step", "made_from" )),
  # Where each guided workflow stands (`R/workflows.R`).
  workflow_runs = list(id = "run_id", key = "workflow", cols = c(
    "workflow", "answers", "step", "settings", "started_utc", "updated_utc", "finished_utc", "user_id", "who" )) )


#' The keys of a data frame's rows (`report_tables`), as strings.
#' @noRd
row_keys <- function (rows, key) {
  if (nrow(rows) == 0) return (character(0))
  do.call(paste, c(lapply(key, function (k) as.character(rows[[k]])), sep = "\t"))
}


#______________________________________________________________________________
#' Copy the visit log, the Report's items and the workflow runs from one
#' owner to another: a project's to a draft (a new one, or one whose
#' changes were just saved), or a draft's to a new project on Save as.
#'
#' A draft filled from its project remembers what it started from
#' (`drafts.copied`), and its rows are marked as not changed, so that Save
#' can tell what the draft did from what it was given (`report_merge()`).
#'
#' @param from,to  `list(draft_id = )` or `list(project_id = )`.
#' @param replace  Remove the rows `to` had first?
#' @noRd
report_copy <- function (DB, from, to, replace = FALSE) {

  owner <- function (x) if (!is.null(x[['draft_id']])) c("draft_id", x[['draft_id']]) else c("project_id", x[['project_id']])
  src   <- owner(from)
  dst   <- owner(to)
  other <- setdiff(c("draft_id", "project_id"), dst[[1]])
  base  <- list()

  for (table in names(report_tables)) {
    t    <- report_tables[[table]]
    cols <- paste(t[['cols']], collapse = ", ")
    if (replace) db_query(DB, sprintf("DELETE FROM %s WHERE %s = ?", table, dst[[1]]), "RCopy1", list(as.integer(dst[[2]])))
    sql <- sprintf(
      "INSERT INTO %s (%s, %s, changed, %s) SELECT ?, NULL, 0, %s FROM %s WHERE %s = ? ORDER BY %s",
      table, dst[[1]], other, cols, cols, table, src[[1]], if (table == "report_items") "position, item_id" else t[['id']] )
    db_query(DB, sql, "RCopy2", list(as.integer(dst[[2]]), as.integer(src[[2]])))
    if (dst[[1]] == "draft_id") {
      sql <- sprintf("SELECT %s FROM %s WHERE draft_id = ?", paste(t[['key']], collapse = ", "), table)
      base[[table]] <- as.list(row_keys(db_query(DB, sql, "RCopy3", list(as.integer(dst[[2]])), simplify = FALSE), t[['key']]))
    }
  }

  # A draft filled from a project starts from it: its rows, its stored
  # file and its state, so that Save writes the file and the state only if
  # the draft changed them (`save_copy()`).
  if (dst[[1]] == "draft_id" && src[[1]] == "project_id") {
    project <- db_query(DB, "SELECT bf_id, state FROM projects WHERE project_id = ?", "RCopy5", list(as.integer(src[[2]])), req1 = TRUE)
    base[['bf_id']] <- list(as.integer(project[['bf_id']]))
    base[['state']] <- list(project[['state']])
    db_update(DB, "drafts", as.integer(dst[[2]]), "RCopy4", copied = as.character(toJSON(base, auto_unbox = FALSE)))
  }

  invisible(NULL)
}


#______________________________________________________________________________
#' Save a draft's visit log, Report items and workflow runs into its
#' project, without losing what the project gained from elsewhere
#' meanwhile (another tab's Save, an AI app's).
#'
#' The rule: Save writes what this copy changed, and nothing else.
#'
#'   * A row the draft added or changed is written to the project's row
#'     with the same key (page and settings, or workflow), or added. For a
#'     Report item, a caption or note the draft leaves empty keeps the one
#'     the project has.
#'   * A row the draft started with and no longer has is removed from the
#'     project.
#'   * Any other row of the project is left as it is, whether the draft
#'     never saw it or saw it unchanged.
#'   * The Report's order is the draft's, with the project's other items
#'     after them in their own order.
#'
#' Two copies that change the same row: the later Save wins, as it does for
#' the project's state and file when both changed them. The draft is then filled again from the
#' project, so that it starts from what was saved.
#'
#' @noRd
report_merge <- function (DB, draft_id, project_id) {

  draft_id   <- as.integer(draft_id)
  project_id <- as.integer(project_id)

  base <- draft_base(DB, draft_id)

  rows <- function (table, col, id) db_query(DB, sprintf("SELECT * FROM %s WHERE %s = ?", table, col), "RMerg2", list(id), simplify = FALSE)

  for (table in names(report_tables)) {

    t     <- report_tables[[table]]
    mine  <- rows(table, "draft_id", draft_id)
    theirs <- rows(table, "project_id", project_id)
    mk    <- row_keys(mine, t[['key']])
    tk    <- row_keys(theirs, t[['key']])

    # Removed by this copy.
    gone <- setdiff(as.character(unlist(base[[table]])), mk)
    for (id in theirs[[t[['id']]]][tk %in% gone])
      db_query(DB, sprintf("DELETE FROM %s WHERE %s = ?", table, t[['id']]), "RMerg3", list(id))

    # Added or changed by this copy.
    for (i in which(mine[['changed']] %in% 1L)) {
      at   <- match(mk[[i]], tk)
      cols <- setdiff(t[['cols']], "position")
      vals <- lapply(cols, function (col) {
        v <- mine[[col]][[i]]
        if (inherits(mine[[col]], "POSIXct")) v <- sql_time(v)
        if (table == "report_items" && col %in% c("caption", "note") && !is.na(at) && !nzchar(v %||% ""))
          v <- theirs[[col]][[at]]
        if (length(v) == 0 || is.na(v)) NA else v
      })
      if (is.na(at)) {
        # A new Report item's place is set with the order, below.
        if ("position" %in% t[['cols']]) { cols <- c(cols, "position"); vals <- c(vals, list(0L)) }
        sql <- sprintf("INSERT INTO %s (project_id, changed, %s) VALUES (?, 0, %s)",
          table, paste(cols, collapse = ", "), paste(rep("?", length(cols)), collapse = ", "))
        db_query(DB, sql, "RMerg4", c(list(project_id), vals))
      } else {
        sql <- sprintf("UPDATE %s SET %s WHERE %s = ?", table, paste0(cols, " = ?", collapse = ", "), t[['id']])
        db_query(DB, sql, "RMerg5", c(vals, list(theirs[[t[['id']]]][[at]])))
      }
    }
  }

  # The Report's order: the draft's, then the project's other items.
  mine   <- rows("report_items", "draft_id", draft_id)
  mine   <- mine[order(mine[['position']], mine[['item_id']]), , drop = FALSE]
  theirs <- rows("report_items", "project_id", project_id)
  theirs <- theirs[order(theirs[['position']], theirs[['item_id']]), , drop = FALSE]
  tk     <- row_keys(theirs, report_tables[['report_items']][['key']])
  first  <- match(row_keys(mine, report_tables[['report_items']][['key']]), tk)
  order  <- c(first[!is.na(first)], setdiff(seq_along(tk), first))
  for (i in seq_along(order))
    db_query(DB, "UPDATE report_items SET position = ? WHERE item_id = ?", "RMerg6", list(i, theirs[['item_id']][[order[[i]]]]))

  # The visit log's cap, as for a run.
  sql <- paste(
    "DELETE FROM page_visits WHERE project_id = ? AND visit_id NOT IN",
    "(SELECT visit_id FROM page_visits WHERE project_id = ? ORDER BY last_utc DESC, visit_id DESC LIMIT ?)" )
  db_query(DB, sql, "RMerg7", list(project_id, project_id, visit_log_max))

  report_copy(DB, list(project_id = project_id), list(draft_id = draft_id), replace = TRUE)
  invisible(NULL)
}


#' What a draft started from (`report_copy()`): the keys of its rows by
#' table, and `bf_id` and `state`. Empty for a draft from before this was
#' kept, all of whose rows and settings then count as changed.
#' @noRd
draft_base <- function (DB, draft_id) {
  base <- tryCatch(
    fromJSON(db_query(DB, "SELECT copied FROM drafts WHERE draft_id = ?", "RBase1", list(draft_id)) %||% "{}", simplifyVector = FALSE),
    error = function (e) list() )
  if (!is.list(base)) base <- list()
  base[['bf_id']] <- unlist(base[['bf_id']])
  base[['state']] <- unlist(base[['state']])
  base
}


#' Record that a draft now has its project's stored file and state, as
#' when it was filled from it.
#' @noRd
draft_base_settings <- function (DB, draft_id, bf_id, state) {
  base <- draft_base(DB, draft_id)
  base[['bf_id']] <- list(as.integer(bf_id))
  base[['state']] <- list(state)
  db_update(DB, "drafts", draft_id, "RBase2", copied = as.character(toJSON(base, auto_unbox = FALSE)))
  invisible(NULL)
}


#' Does a draft have changes that its project does not: rows it added or
#' changed, or rows it started with and removed? By table.
#' @return A named logical vector, by table of `report_tables`.
#' @noRd
report_unsaved <- function (DB, draft_id) {
  base <- draft_base(DB, draft_id)
  vapply(names(report_tables), FUN.VALUE = logical(1), function (table) {
    t    <- report_tables[[table]]
    sql  <- sprintf("SELECT %s, changed FROM %s WHERE draft_id = ?", paste(t[['key']], collapse = ", "), table)
    rows <- db_query(DB, sql, "RUnsa2", list(draft_id), simplify = FALSE)
    any(rows[['changed']] %in% 1L) || length(setdiff(as.character(unlist(base[[table]])), row_keys(rows, t[['key']]))) > 0
  })
}
