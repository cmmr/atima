#______________________________________________________________________________
# Errors.
#
# Two kinds of error reach the router:
#
#  * An `atima_http_error`, raised with `stop_http()` or one of its shorthands.
#    Its message was written for the user and is sent to the browser with the
#    given HTTP status.
#  * Anything else. The browser is told "Internal error" and nothing more.
#
# Either way the browser also gets a random error id, and the full details
# (original message, SQL, parameters, call stack) are written to the server
# log under that id.
#______________________________________________________________________________


#______________________________________________________________________________
#' Stop with a message that is safe to show to the user.
#'
#' @param status  The HTTP status code for the response.
#' @param ...     Pasted together to make the message.
#' @param detail  More about the cause, for the server log only.
#' @param code    A fixed word the browser can act on, for the few errors it
#'                answers with something other than showing the message. It
#'                is sent as `error.code`.
#' @noRd
stop_http <- function (status, ..., detail = NULL, code = NULL) {
  stop(http_condition(status, paste0(...), detail, code))
}

#' The condition `stop_http()` raises, for code that needs to pass one on
#' instead of stopping.
#' @noRd
http_condition <- function (status, message, detail = NULL, code = NULL) {
  structure(
    class = c("atima_http_error", "error", "condition"),
    list(message = message, call = NULL, status = as.integer(status), detail = detail, code = code) )
}

#' The request itself is wrong: a bad argument or an impossible action.
#' @noRd
stop_user <- function (...) stop_http(400L, ...)

#' There is no valid session.
#' @noRd
stop_unauthorized <- function (...) stop_http(401L, ...)

#' There is a session, but it may not do this.
#' @noRd
stop_forbidden <- function (...) stop_http(403L, ...)

#' The thing asked for does not exist.
#' @noRd
stop_not_found <- function (...) stop_http(404L, ...)


#______________________________________________________________________________
#' Run code whose failures are the user's to fix.
#'
#' rbiom stops with messages written for the person who chose the data and
#' the options ("Invalid `md` option(s): ..."). Wrapped in this, such an
#' error becomes a 400 instead of an anonymous "Internal error".
#'
#' @param message  What to tell the user went wrong.
#' @param code     The code to run.
#' @param detail   Append the original error message? Leave it out when the
#'                 message could name server files; it then travels with
#'                 the condition and is written to the log only.
#' @return The value of `code`.
#' @noRd
with_user_errors <- function (message, code, detail = TRUE) {
  tryCatch(
    expr  = code,
    error = function (e) {

      if (inherits(e, "atima_http_error")) stop(e)

      original <- gsub("\033\\[[0-9;]*[A-Za-z]", "", conditionMessage(e))

      if (detail) stop_user(message, " ", log_truncate(original, 500L))

      stop_http(400L, message, detail = log_truncate(original, 2000L))
    })
}


#______________________________________________________________________________
#' Stop because a database statement failed.
#'
#' The SQL and its parameters travel with the condition so that they can be
#' logged, but they are not part of the message.
#' @noRd
stop_db <- function (err_code, parent, sql = NULL, params = NULL) {
  stop(structure(
    class = c("atima_db_error", "error", "condition"),
    list(
      message  = sprintf("Database error (%s).", err_code),
      call     = NULL,
      err_code = err_code,
      detail   = conditionMessage(parent),
      sql      = sql,
      params   = params )))
}


#______________________________________________________________________________
#' Log an error, and work out what its caller may be told about it.
#'
#' @param e      The condition that was caught.
#' @param REQ    The request environment, if one had been built.
#' @param calls  The call stack at the point of the error, from
#'               `sys.calls()`.
#' @return `list(status, message, id, code, report)`: the HTTP status, the
#'         message that is safe to show (the error's own if it was written
#'         for the user, else "Internal error ..."), the id the details were
#'         logged under, the error's `code` or `NULL`, and for an internal
#'         error the report for the user to send with a bug report
#'         (`error_details()`), else `NULL`; and `recorded`, whether the
#'         error was kept in the server's record (`error_record()`).
#' @noRd
error_report <- function (e, REQ = NULL, calls = NULL) {

  id <- random_string(8)

  if (inherits(e, "atima_http_error")) {
    status  <- e[['status']]
    message <- conditionMessage(e)
    level   <- "info"
  } else {
    status  <- 500L
    message <- "Internal error. If it happens again, please report the error id."
    level   <- "error"
  }

  params <- e[['params']]
  if (!is.null(params))
    params <- lapply(unname(as.list(params)), log_truncate, max = 200L)

  log_event(
    level    = level,
    event    = "error",
    id       = id,
    status   = status,
    method   = REQ[['METHOD']],
    path     = REQ[['ROUTE']][['path']] %||% REQ[['PATH']],
    user_id  = REQ[['SESSION']][['user_id']],
    message  = log_truncate(conditionMessage(e), 2000L),
    class    = class(e)[[1]],
    err_code = e[['err_code']],
    detail   = if (!is.null(e[['detail']])) log_truncate(e[['detail']], 2000L),
    sql      = if (!is.null(e[['sql']]))    log_truncate(e[['sql']],    2000L),
    params   = params,
    calls    = if (status >= 500L) format_calls(e[['stack']] %||% calls) )

  internal <- status >= 500L && !inherits(e, "atima_http_error")
  report   <- if (internal) error_details(e, REQ, calls, id)

  # On a shared server, kept for its administrators with everything the log
  # has and who it happened to (`R/errors-record.R`).
  recorded <- internal && error_record(REQ, id, "server", conditionMessage(e), status = status,
    details = error_record_details(e, REQ, calls, report))

  list(
    status   = status,
    message  = message,
    id       = id,
    code     = if (inherits(e, "atima_http_error") && is_scalar_character(e[['code']])) e[['code']],
    report   = report,
    recorded = recorded )
}


#______________________________________________________________________________
#' What an internal error was, for the user to send with a bug report: the
#' error's own message, where it happened (the route and the innermost
#' calls), and the versions. The browser shows it folded away, under the
#' plain message.
#'
#' It leaves out what the log keeps for the server's administrator alone: a
#' database statement's parameters, the server's folders (`scrub_report()`)
#' and anything that looks like a key or a token.
#'
#' @param e,REQ,calls  As for `error_report()`.
#' @param id           The error id.
#' @return A string.
#' @noRd
error_details <- function (e, REQ, calls, id) {

  clean <- function (x, max) scrub_report(gsub("\033\\[[0-9;]*[A-Za-z]", "", log_truncate(x, max)), REQ)

  # The functions called, without their arguments: a call's arguments can
  # hold the user's data and a query's parameters, which stay in the log.
  stack <- call_names(e[['stack']] %||% calls)

  pkg_version <- function (pkg) tryCatch(as.character(utils::packageVersion(pkg)), error = function (e) "not installed")

  lines <- c(
    paste("Error id:", id),
    paste("Time:", format(Sys.time(), "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")),
    if (!is.null(REQ)) paste("Request:", REQ[['METHOD']] %||% "", REQ[['ROUTE']][['path']] %||% REQ[['PATH']] %||% ""),
    paste("Class:", paste(class(e), collapse = ", ")),
    paste("Message:", clean(conditionMessage(e), 1000L)),
    if (!is.null(e[['err_code']])) paste("Database error code:", e[['err_code']]),
    if (!is.null(e[['detail']]))   paste("Detail:", clean(e[['detail']], 2000L)),
    if (!is.null(e[['sql']]))      paste("SQL:", clean(e[['sql']], 1000L)),
    if (length(stack)) paste("Calls, innermost last:", paste(stack, collapse = " > ")),
    sprintf("Versions: atima %s, mieco %s, rbiom %s, %s on %s",
      pkg_version("atima"), pkg_version("mieco"), pkg_version("rbiom"),
      R.version.string, utils::sessionInfo()[['running']] %||% R.version[['platform']] ))

  paste(lines, collapse = "\n")
}


#' The names of the innermost functions of a call stack (`sys.calls()`, or
#' a worker's stack trace as text), without the condition-handling frames
#' and with no arguments.
#' @noRd
call_names <- function (calls, n = 15L) {
  if (length(calls) == 0) return (character(0))
  names <- vapply(calls, FUN.VALUE = character(1), function (call) {
    head <- if (is.call(call)) call[[1]] else NULL
    text <- if (is.symbol(head) || (is.call(head) && identical(head[[1]], as.name("::"))))
              paste(deparse(head), collapse = "")
            else if (is.call(call)) "<anonymous>"
            else sub("\\(.*$", "", trimws(paste(as.character(call), collapse = " ")))
    if (!grepl("^[A-Za-z.][A-Za-z0-9._:]*$|^<anonymous>$", text)) "<anonymous>" else text })
  drop <- names %in% c("stop", ".handleSimpleError", "h", "withCallingHandlers", "tryCatch", "tryCatchList",
    "tryCatchOne", "doTryCatch", "withRestarts", "withOneRestart", "doWithOneRestart", "eval", "force",
    "withVisible") | grepl("^stop_", names)
  tail(names[!drop], n)
}


#' Take out of a report what is the server's own: its folders (the data
#' directory, the temporary directories, R's libraries and home) and
#' anything that looks like a key, a token or a session's key.
#' @noRd
scrub_report <- function (text, REQ = NULL) {

  dirs <- c(REQ[['CONFIG']][['data_dir']], tempdir(), dirname(tempdir()), .libPaths(), R.home(), path.expand("~"))
  dirs <- unique(unlist(lapply(dirs[nzchar(dirs)], function (d) {
    d <- c(d, tryCatch(normalizePath(d, winslash = "/", mustWork = FALSE), error = function (e) d))
    c(d, gsub("/", "\\\\", d), gsub("\\\\", "/", d)) })))
  dirs <- dirs[nchar(dirs) > 3L]
  for (d in dirs[order(-nchar(dirs))]) text <- gsub(d, "<dir>", text, fixed = TRUE)

  key  <- REQ[['SESSION']][['session_key']]
  if (is_scalar_character(key) && nzchar(key)) text <- gsub(key, "<key>", text, fixed = TRUE)
  gsub("[A-Za-z0-9_-]{24,}", "<redacted>", text)
}


#______________________________________________________________________________
#' Turn an error into the response for the browser, and log the details.
#'
#' @param e,REQ,calls  As for `error_report()`.
#' @return A `response()` whose body is
#'         `{"error": {"message": <string>, "id": <string>}}`, with a
#'         `code` as well if the error has one.
#' @noRd
error_response <- function (e, REQ = NULL, calls = NULL) {

  report  <- error_report(e, REQ, calls)
  status  <- report[['status']]
  message <- report[['message']]
  id      <- report[['id']]

  # A page that a person is looking at gets something readable.
  if (isTRUE(REQ[['ROUTE']][['html']]))
    return (response(status = status, body = paste0(
      '<!DOCTYPE html><html lang="en"><head><meta charset="utf-8"><title>ATIMA</title>',
      '<meta name="viewport" content="width=device-width, initial-scale=1">',
      '<link rel="stylesheet" href="/www/css/app.css"></head><body class="plain">',
      '<main class="page narrow"><div class="card">',
      '<h1>That did not work</h1>',
      '<p>', html_escape(message), '</p>',
      '<p class="hint">Error id: ', html_escape(id), '</p>',
      '<p><a class="btn primary" href="/">Back to ATIMA</a></p>',
      '</div></main></body></html>' )))

  code <- if (!is.null(report[['code']])) list(code = unbox(report[['code']]))

  details <- c(
    if (!is.null(report[['report']])) list(report = unbox(report[['report']])),
    if (isTRUE(report[['recorded']]))  list(recorded = unbox(TRUE)) )

  response(
    body   = list(error = c(list(message = unbox(message), id = unbox(id)), code, details)),
    status = status )
}


#______________________________________________________________________________
#' The innermost calls of a call stack, one short string each.
#' @noRd
format_calls <- function (calls, n = 15L) {

  if (length(calls) == 0) return (NULL)

  calls <- vapply(calls, FUN.VALUE = character(1), function (call) {
    log_truncate(deparse(call, width.cutoff = 200L, nlines = 1L), 200L) })

  # Drop the condition-handling frames that sit below the failing call.
  drop  <- grepl("^(stop|stop_[a-z]+|\\.handleSimpleError|h|withCallingHandlers|tryCatch|tryCatchList|tryCatchOne|doTryCatch|value\\[\\[3L\\]\\])\\(", calls)
  calls <- calls[!drop]

  tail(calls, n)
}
