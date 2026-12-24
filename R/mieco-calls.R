#______________________________________________________________________________
# The one way from a request to mieco (REVAMP.md, "Models are checked, not
# trusted").
#
# mieco reads text as R code in more places than its `formula` arguments:
# looking for what an argument stands for, it parses and evaluates any text
# with a `~` in it, whatever the argument is, and its checks
# (`mieco_resolve()`) do so in the main process. So what a request holds goes
# to mieco through this file and nowhere else (`test-model-text.R` looks for
# other ways):
#
#  * `mieco_judge()` is `mieco_resolve()`, for the main process's checks and
#    the worker's;
#  * `mieco_call()` calls one of its functions, in a worker.
#
# Both first check the arguments (`mieco_args()`), each time, whether or not
# somebody did before: a request stored before there was a check, a value
# worked out from an upload and a caller written next year are all checked
# the same. An argument that takes a model is checked as one
# (`model_text()`) and replaced by what was read in it. Any other text with
# a `~` is refused: only a model has one.
#______________________________________________________________________________


#' The arguments of mieco's functions that take a model, by what else they
#' take: `model`, a model or its parts (text without a `~` is a model too);
#' `columns`, columns, or a model with its `~`; `sets`, named sets of either.
#' By name, whichever function has it: a model is checked for one that
#' takes none as well, and is then mieco's to refuse.
#' @noRd
model_args <- function () {
  schema_once("model_args", {
    out <- list(model = character(0), columns = character(0), sets = character(0))
    for (entry in mieco_schema())
      for (p in c(entry[["params"]], unlist(lapply(entry[["kinds"]], function (k) c(k[["args"]], k[["split"]][["args"]])), recursive = FALSE))) {
        how <- if (p[["type"]] %in% c("model", "formula")) "model"
               else if (identical(p[["type"]], "column_sets")) "sets"
               else if (any(c("model", "formula") %in% unlist(p[["forms"]]))) "columns"
        if (!is.null(how)) out[[how]] <- union(out[[how]], p[["name"]])
      }
    out[["columns"]] <- setdiff(out[["columns"]], out[["model"]])
    out
  })
}


#' The condition of an argument that cannot go to mieco: a need of its
#' control (`needs_condition()`), so that the page says it there.
#' @param code  Was it something R would run? The log has those
#'              (`log_refused()`).
#' @param more  What could be used instead, for after the message.
#' @noRd
stop_refused <- function (arg, message, code = TRUE, more = NULL) {
  cond <- needs_condition(list(list(param = arg, message = message, refused = isTRUE(code), more = more)))
  class(cond) <- c("atima_refused", class(cond))
  stop(cond)
}


#______________________________________________________________________________
#' Arguments for one of mieco's functions, checked; stops with
#' `stop_refused()` for one that cannot be passed.
#'
#' A value may be numbers, `TRUE` and `FALSE`, text, or a list of those, and
#' nothing else. Not a table of text either, which the JSON of a request
#' becomes when it has an array of arrays: mieco would read the one cell of
#' `[["..."]]` as it reads text.
#'
#' @param args     The arguments, by name.
#' @param columns  The names of the metadata's columns, or `NULL` when they
#'                 are not known.
#' @return `args`, the models in it as they were read.
#' @noRd
mieco_args <- function (args, columns = NULL) {
  takes <- model_args()
  if (length(args) == 0) return (args)
  known <- names(args) %||% rep("", length(args))
  for (i in seq_along(args)) {
    v    <- args[[i]]
    name <- known[[i]]
    if (is.null(v)) next
    # R takes the start of an argument's name for the argument (`form`), and
    # `x$form` the argument that starts so.
    near <- Find(function (m) name != m && nzchar(name) && (startsWith(name, m) || startsWith(m, name)), unlist(takes))
    if (!is.null(near) && !name %in% unlist(takes)) stop_refused(name, sprintf("There is no argument '%s' here", model_said(name)))
    new  <- if (name %in% takes[["model"]]) mieco_model(v, name, columns)
            else if (name %in% takes[["sets"]] && is.list(v)) { mieco_strings(v, name); lapply(v, mieco_model_or_columns, arg = name, columns = columns) }
            else if (name %in% takes[["columns"]]) mieco_model_or_columns(v, name, columns)
            else mieco_plain(v, name)
    if (!identical(new, v)) args[[i]] <- new
  }
  args
}


#' An argument that takes a model: its text, or its parts (names of
#' columns, in lists by what they are of the model).
#' @noRd
mieco_model <- function (v, arg, columns = NULL) {
  mieco_strings(v, arg)
  if (is.character(v) && length(v) == 1) return (mieco_model_text(v, arg, columns))
  mieco_names(v, arg, columns)
}

mieco_model_text <- function (v, arg, columns) {
  tryCatch(model_text(v, columns), atima_model_error = function (e) stop_refused(arg, e[["said"]], isTRUE(e[["code"]]), e[["rules"]]))
}

#' An argument that takes columns, or a model written with its `~`.
#' @noRd
mieco_model_or_columns <- function (v, arg, columns = NULL) {
  text <- mieco_strings(v, arg)
  if (length(text) == 1 && length(v) == 1 && grepl("~", text, fixed = TRUE, useBytes = TRUE)) return (mieco_model_text(text, arg, columns))
  mieco_names(v, arg, columns)
}


#' Columns named where mieco writes a model from them: each is one of the
#' project's, when those are known, and none has a character that could end
#' its name there.
#' @noRd
mieco_names <- function (v, arg, columns = NULL) {
  names <- mieco_strings(v, arg)
  names <- names[!is.na(names)]
  bad   <- names[column_unsafe(names)]
  if (length(bad) > 0) stop_refused(arg, sprintf("'%s' cannot be used in a model here: %s", model_said(bad[[1]]), column_unsafe_why))
  if (!is.null(columns) && length(bad <- setdiff(names, columns)) > 0)
    stop_refused(arg, sprintf("The project has no column '%s' to use here", model_said(bad[[1]])), code = FALSE)
  v
}


#' Any other value: its text has no `~`.
#' @noRd
mieco_plain <- function (v, arg) {
  bad <- mieco_strings(v, arg)
  bad <- bad[!is.na(bad) & grepl("~", bad, fixed = TRUE, useBytes = TRUE)]
  if (length(bad) > 0) stop_refused(arg, sprintf(
    "'%s' has a ~ in it, which only a model can have. If it is a name in the project's data, rename it there to use it here", model_said(bad[[1]]) ))
  v
}


#' All the text in a value, which is refused when it is anything but
#' numbers, `TRUE` and `FALSE`, text and lists of those. (The names of its
#' parts are no text that mieco reads.)
#' @noRd
mieco_strings <- function (v, arg, depth = 1L) {
  no <- function () stop_refused(arg, "This is not a value that can be used here: it takes text, numbers, or a list of them")
  if (is.null(v)) return (character(0))
  if (depth > 10L) no()
  # Numbers of any kind (distances stand in for a step's result) are no code.
  if ((is.numeric(v) && !is.factor(v)) || inherits(v, "dist")) return (character(0))
  if (is.object(v) || !is.null(dim(v))) no()
  if (is.list(v)) return (as.character(unlist(lapply(unname(v), mieco_strings, arg = arg, depth = depth + 1L))))
  if (is.character(v)) return (unname(v))
  if (is.logical(v)) return (character(0))
  no()
}


#______________________________________________________________________________
#' `mieco::mieco_resolve()`, of arguments that were checked.
#' @param args  The arguments, from a request, the project's roles or the
#'              page.
#' @param data  From `check_data()` or `mieco_data()`.
#' @noRd
mieco_judge <- function (fn, args, data, ...) {
  columns <- if (!is.null(data[["columns"]])) names(data[["columns"]]) %||% character(0)
  mieco_resolve(fn, mieco_args(args, columns), data, ...)
}


#' Call one of mieco's functions with arguments that were checked.
#' @param fn       The function's name.
#' @param args     Its arguments. One without a name is a result or a table.
#' @param columns  The names of the columns of the metadata it is given.
#' @param made     The names of the arguments that the worker made and no
#'                 request gave: tables, results, a value for each sample or
#'                 feature. Those are data, whatever they say; but a single
#'                 piece of text is still one that mieco could read.
#' @noRd
mieco_call <- function (fn, args, columns = NULL, made = "data") {
  stopifnot(is_scalar_character(fn), fn %in% getNamespaceExports("mieco"))
  ours <- (names(args) %||% rep("", length(args))) %in% c("", made)
  ours <- ours & !vapply(args, function (v) is.character(v) && length(v) == 1, logical(1))
  args[!ours] <- mieco_args(args[!ours], columns)
  do.call(getExportedValue("mieco", fn), args)
}


#______________________________________________________________________________
#' Look at a request whose project's summary is not in memory, before a
#' worker is started to check it: what in it no project could use. The
#' columns are for the worker to check.
#' @param x  The request as it was sent.
#' @return The needs, as `check_page_request()` returns them; none, usually.
#' @noRd
request_refused <- function (page, x) {
  def  <- page_def(page)
  look <- function (name, args) {
    if (!is.list(args) || length(args) == 0) return (list())
    tryCatch(
      expr          = { mieco_args(columns_not_model(def[["chain"]][[name]], args)); list() },
      # (Not a slip: that may be the name of a column, which is not known here.)
      atima_refused = function (e) lapply(Filter(function (n) isTRUE(n[["refused"]]), e[["needs"]]), function (n) need_entry(def, name, n)) )
  }
  if (!is.list(x)) return (list())
  steps <- if (is.list(x[["steps"]])) x[["steps"]][intersect(names(x[["steps"]]), names(def[["chain"]]))] else list()
  c(unlist(recursive = FALSE, unname(lapply(names(steps), function (name) look(name, steps[[name]])))),
    if (is.list(x[["plot"]])) look("plot", x[["plot"]][["args"]]))
}


#' Note in the server's log what was refused of a request, with who sent it:
#' the text R would have run, not the slips of the pen. A guest is a user
#' here too, with an id of their own.
#' @param needs  The needs of the answer.
#' @noRd
log_refused <- function (REQ, page, needs) {
  for (n in Filter(function (n) isTRUE(attr(n, "refused")), needs))
    log_event("warn", "model_refused",
      user_id    = REQ[["SESSION"]][["user_id"]],
      is_guest   = if (!is.null(REQ[["SESSION"]][["is_guest"]])) !isFALSE(REQ[["SESSION"]][["is_guest"]]),
      session_id = REQ[["SESSION"]][["session_id"]],
      project_id = REQ[["SESSION"]][["project_id"]],
      page       = page,
      step       = n[["step"]],
      param      = n[["param"]],
      message    = log_truncate(sub(paste0(" ", model_rules(), "."), "", n[["message"]], fixed = TRUE), 200L) )
  invisible(NULL)
}


#' Run a part of a step in a worker; what it finds that cannot go to mieco is
#' a need of that step (`work_page()` takes one without a step for the
#' figure's).
#' @noRd
refused_in <- function (def, name, code) {
  tryCatch(code, atima_refused = function (e) {
    e[["needs"]] <- lapply(e[["needs"]], function (n) need_entry(def, name, n))
    stop(e)
  })
}
