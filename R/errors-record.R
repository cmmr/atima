#______________________________________________________________________________
# The record of ATIMA's own errors on a shared server (the `errors` table,
# `inst/sql/015_errors.sql`), for its administrators.
#
# What the browser is shown of an internal error is a plain sentence and a
# report that leaves out the user's data (`error_details()`). The record
# keeps all of it, with who it happened to and the project they had open,
# so that an administrator can find it from an email that says "ATIMA is
# broken" as well as from an error id:
#
#  * the server's internal errors, as `error_report()` makes them;
#  * errors in the browser's own code, which the page sends to
#    `POST /api/error` (`api_error_report()`);
#
# and `POST /api/errors/list` lists them for the administrators' Errors
# page. A local install records none: its user has the report, and its own
# log.
#______________________________________________________________________________


# Errors a session may send from the browser in an hour; more are not kept.
error_browser_per_hour <- 30L


#______________________________________________________________________________
#' Does this server keep a record of errors? The servers that record their
#' use do (`usage_on()`).
#' @noRd
error_record_on <- function (config) usage_on(config)


#' Who the request was for, and the project they had open.
#' @return `list(user_id, email, full_name, project_id, project, file)`;
#'         `NULL` for what is not known.
#' @noRd
error_who <- function (REQ) {

  session <- REQ[['SESSION']]
  out     <- list(user_id = session[['user_id']])

  if (is_row_id(out[['user_id']])) {
    row <- db_query(REQ[['DB']], "SELECT email, full_name FROM users WHERE user_id = ?", "ERec1", list(as.integer(out[['user_id']])), simplify = FALSE)
    if (nrow(row) == 1) out <- c(out, list(email = row$email[[1]], full_name = row$full_name[[1]]))
  }

  if (is_row_id(session[['draft_id']])) {
    row <- db_query(REQ[['DB']], paste(
      "SELECT p.project_id, p.title, b.file FROM drafts d JOIN projects p ON p.project_id = d.project_id",
      "LEFT JOIN biom_files b ON b.biom_file_id = d.bf_id WHERE d.draft_id = ?"), "ERec2", list(as.integer(session[['draft_id']])), simplify = FALSE)
    if (nrow(row) == 1) out <- c(out, list(project_id = row$project_id[[1]], project = row$title[[1]], file = row$file[[1]]))
  }

  lapply(out, function (x) if (length(x) == 1 && !is.na(x)) x else NULL)
}


# A single number, as a row id is.
is_row_id <- function (x) length(x) == 1 && is.numeric(x) && !is.na(x)


#' Keep one error in the record. Never fails: a record that cannot be
#' written is logged.
#'
#' @param REQ      The request environment.
#' @param id       The error id the browser was given.
#' @param source   `"server"` or `"browser"`.
#' @param message  The error's own message.
#' @param details  A list, kept as JSON.
#' @param status   The HTTP status, for a server error.
#' @param page     The page the browser showed, for a browser error.
#' @return `TRUE` if it was kept.
#' @noRd
error_record <- function (REQ, id, source, message, details = list(), status = NULL, page = NULL) {

  if (is.null(REQ) || is.null(REQ[['DB']]) || !error_record_on(REQ[['CONFIG']])) return (FALSE)

  tryCatch(
    expr = {
      who  <- error_who(REQ)
      json <- as.character(toJSON(details, auto_unbox = TRUE, null = "null", na = "null", force = TRUE, digits = NA))
      if (nchar(json) > 100000L) json <- as.character(toJSON(list(truncated = substr(json, 1L, 100000L)), auto_unbox = TRUE))
      route <- REQ[['ROUTE']][['path']] %||% REQ[['PATH']]
      db_query(REQ[['DB']], paste(
        "INSERT INTO errors (error_id, source, status, route, user_id, email, full_name, project_id, project, file,",
        "page, user_agent, message, details) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"), "ERec3", list(
          id, source, status %||% NA_integer_,
          if (is.null(route)) NA_character_ else paste(REQ[['METHOD']] %||% "", route),
          who[['user_id']] %||% NA_integer_, who[['email']] %||% NA_character_, who[['full_name']] %||% NA_character_,
          who[['project_id']] %||% NA_integer_, who[['project']] %||% NA_character_, who[['file']] %||% NA_character_,
          page %||% NA_character_, REQ[['CLIENT']][['user_agent']] %||% NA_character_,
          log_truncate(message, 2000L), json ))
      TRUE
    },
    error = function (e) {
      log_event("error", "error_record_failed", id = id, message = log_truncate(conditionMessage(e), 2000L))
      FALSE
    })
}


#' Everything about a server error, for its record.
#' @noRd
error_record_details <- function (e, REQ, calls, report) {
  list(
    class    = class(e),
    detail   = e[['detail']],
    err_code = e[['err_code']],
    sql      = e[['sql']],
    params   = if (!is.null(e[['params']])) lapply(unname(as.list(e[['params']])), log_param, max = 2000L),
    calls    = format_calls(e[['stack']] %||% calls, n = 40L),
    # What must not be seen (`secret()`) is not kept either.
    args     = lapply(REQ[['ARGS']], function (x) if (inherits(x, "atima_secret")) "(not recorded)" else x),
    state    = REQ[['SESSION']][['state']],
    report   = report )
}


#______________________________________________________________________________
#' `POST /api/error`: an error in the browser's own code, for the record.
#'
#' @param message   The error's message.
#' @param stack     Its stack, if the browser had one.
#' @param page      The page shown: its route ("#/page/da-test").
#' @param settings  The page's settings, as the address holds them.
#' @return `list(id, recorded)`: the id to show, and whether it was kept.
#' @noRd
api_error_report <- function (REQ, message, stack = NULL, page = NULL, settings = NULL) {

  id      <- random_string(8)
  user_id <- REQ[['SESSION']][['user_id']]

  # A page that fails over and over sends the same error again and again.
  recent <- if (is_row_id(user_id)) db_query(REQ[['DB']], paste(
    "SELECT COUNT(*) AS n FROM errors WHERE source = 'browser' AND user_id = ? AND at_utc > datetime('now', '-1 hour')"),
    "ERec4", list(as.integer(user_id)), simplify = FALSE)$n[[1]] else 0L

  log_event("error", "browser_error", id = id, user_id = user_id, page = page, message = log_truncate(message, 2000L))

  recorded <- recent < error_browser_per_hour && error_record(REQ, id, "browser", message, page = page,
    details = list(stack = stack, settings = settings, state = REQ[['SESSION']][['state']]))

  list(id = unbox(id), recorded = unbox(recorded))
}


#______________________________________________________________________________
#' `POST /api/errors/list`: the errors kept, newest first, for the
#' administrators' Errors page.
#'
#' @param search  Only those whose id, email, name, project or message
#'                holds this text.
#' @param before  Only those before this one (an error id), for the next
#'                page of the list.
#' @return `list(errors, more)`: up to 50 rows, and whether there are more.
#' @noRd
api_errors_list <- function (REQ, search = NULL, before = NULL) {

  if (!error_record_on(REQ[['CONFIG']]))
    stop_not_found("This server does not keep a record of errors.")

  where  <- character(0)
  params <- list()

  if (!is.null(search) && nzchar(search)) {
    like   <- paste0("%", gsub("([%_\\\\])", "\\\\\\1", search), "%")
    where  <- c(where, paste0("(", paste(sprintf("%s LIKE ? ESCAPE '\\'",
      c("error_id", "email", "full_name", "project", "message", "page", "route")), collapse = " OR "), ")"))
    params <- c(params, rep(list(like), 7L))
  }

  if (!is.null(before)) {
    where  <- c(where, "rowid < (SELECT rowid FROM errors WHERE error_id = ?)")
    params <- c(params, list(before))
  }

  sql <- paste(
    "SELECT error_id, at_utc, source, status, route, user_id, email, full_name, project_id, project, file,",
    "page, user_agent, message, details FROM errors",
    if (length(where)) paste("WHERE", paste(where, collapse = " AND ")),
    "ORDER BY rowid DESC LIMIT 51")

  rows <- db_query(REQ[["DB"]], sql, "ERec5", if (length(params)) params, simplify = FALSE)
  more <- nrow(rows) > 50L
  rows <- utils::head(rows, 50L)

  list(errors = rows, more = unbox(more))
}


#______________________________________________________________________________
#' Delete the errors older than `months`.
#' @return How many were deleted.
#' @noRd
cleanup_errors <- function (DB, now, months) {
  cutoff <- now - as.difftime(months * 30.44, units = "days")
  delete_where(DB, "errors", "at_utc < ?", list(sql_time(cutoff)))
}
