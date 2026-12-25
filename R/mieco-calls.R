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
#' @param columns  The names of the metadata's columns (`columns_known()`); none
#'                 for a function that is given no metadata.
#' @return `args`, the models in it as they were read.
#' @noRd
mieco_args <- function (args, columns) {
  stopifnot(is.character(columns))
  mieco_args_with(args, columns, function (text) model_text(text, columns), known = TRUE)
}


#' Look at arguments when the project's columns are not known, for what no
#' project could use (`request_refused()`): it stops as `mieco_args()` does, or
#' answers nothing, so that nobody can take these arguments for checked.
#' @noRd
mieco_looked <- function (args) {
  mieco_args_with(args, character(0), function (text) { model_looked(text); text }, known = FALSE)
  invisible(NULL)
}


#' The check itself.
#' @param model  What makes a model's text the text for mieco.
#' @param known  Are `columns` the project's?
#' @noRd
mieco_args_with <- function (args, columns, model, known) {
  takes <- model_args()
  if (length(args) == 0) return (args)
  arg_names_checked(args)

  text_of <- function (v, arg) tryCatch(model(v), atima_model_error = function (e) stop_refused(arg, e[["said"]], isTRUE(e[["code"]]), e[["rules"]]))
  names_of <- function (v, arg) mieco_names(v, arg, columns, known)
  either  <- function (v, arg) {
    text <- mieco_strings(v, arg)
    if (length(text) == 1 && length(v) == 1 && grepl("~", text, fixed = TRUE, useBytes = TRUE)) text_of(text, arg) else names_of(v, arg)
  }

  for (i in seq_along(args)) {
    v    <- args[[i]]
    name <- names(args)[[i]]
    if (is.null(v)) next
    # R takes the start of an argument's name for the argument (`form`), and
    # `x$form` the argument that starts so.
    near <- Find(function (m) startsWith(name, m) || startsWith(m, name), unlist(takes))
    if (!is.null(near) && !name %in% unlist(takes)) stop_refused(name, sprintf("There is no argument '%s' here", model_said(name)))
    text <- mieco_strings(v, name)
    new  <- if (name %in% takes[["model"]]) {
              if (is.character(v) && length(v) == 1) text_of(v, name)
              else {
                if (is.list(v) && !is.null(names(v))) model_parts_checked(v, name, columns, known)
                names_of(v, name)
              }
            }
            else if (name %in% takes[["sets"]] && is.list(v)) lapply(v, either, arg = name)
            else if (name %in% takes[["columns"]]) either(v, name)
            else mieco_plain(v, name, text)
    if (!identical(new, v)) args[[i]] <- new
  }
  args
}


#' Has every argument a name, and a plain one? A `...` or `..1` would be
#' R's own to R, and an argument without a name the next one of the
#' function's. Asked where a request's arguments are first seen
#' (`request_step_args()`), too: some ways to take a part of a list lose a
#' part that has no name.
#' @noRd
arg_names_checked <- function (args) {
  known <- names(args)
  bad   <- if (is.null(known)) rep(TRUE, length(args)) else is.na(known) | !grepl("^[A-Za-z][A-Za-z0-9._]*$", known, useBytes = TRUE)
  if (!any(bad)) return (invisible(args))
  name <- if (!is.null(known)) known[bad][[1]]
  stop(if (is.null(name) || is.na(name) || !nzchar(name)) "gives an argument without a name"
       else paste0("has an argument '", model_said(name), "', which is not the name of one"), call. = FALSE)
}


#' A model given as its parts, checked for how each part is made and, as one
#' given as text is, for how large it is:
#'
#'     list(terms = c("status", "age"), interactions = list(c("status", "age")),
#'          splines = list(list(var = "day", df = 3)),
#'          random = list(group = "subject", slope = "day", correlated = TRUE),
#'          condition = "batch")
#'
#' mieco takes them as they are; what it says of one that is not made so is
#' for people who write R.
#' @noRd
model_parts_checked <- function (v, arg, columns, known) {

  no    <- function (...) stop_refused(arg, paste0(...), code = FALSE)
  # Names of columns: in an array, or one alone.
  names_in <- function (x) {
    if (is.list(x) && is.null(names(x)) && all(vapply(x, is_scalar_character, logical(1)))) x <- as.character(unlist(x))
    if (is.character(x) && !anyNA(x) && all(nzchar(x))) mieco_names(x, arg, columns, known)
  }
  one   <- function (x) { x <- names_in(x); if (length(x) == 1) x }
  only  <- function (x, names, what) {
    if (!is.list(x) || (length(x) > 0 && is.null(names(x)))) no("The model's ", what)
    if (length(odd <- setdiff(names(x), names)) > 0) no("A model has no part '", model_said(odd[[1]]), "' here")
  }

  parts <- c("terms", "interactions", "splines", "random", "condition")
  if (length(odd <- setdiff(names(v), parts)) > 0) no("A model has no part '", model_said(odd[[1]]), "'. Its parts are ", paste(parts, collapse = ", "))

  sum   <- list()
  add   <- function (e) sum[[length(sum) + 1L]] <<- e
  for (part in c("terms", "condition")) if (!is.null(v[[part]])) {
    x <- names_in(v[[part]])
    if (is.null(x)) no("The model's ", part, " are the names of columns, such as [\"age\", \"sex\"]")
    for (name in x) add(as.name(name))
  }

  if (!is.null(x <- v[["interactions"]])) {
    if (!is.list(x) || !is.null(names(x))) no("The model's interactions are lists of two or more columns, such as [[\"age\", \"sex\"]]")
    for (i in x) {
      i <- names_in(i)
      if (length(i) < 2) no("An interaction in the model joins two or more columns, such as [\"age\", \"sex\"]")
      add(Reduce(function (a, b) call(":", a, b), lapply(i, as.name)))
    }
  }

  if (!is.null(x <- v[["splines"]])) {
    if (!is.list(x) || !is.null(names(x))) no("The model's splines are a list, with a column (var) and its degrees of freedom (df) each")
    for (s in x) {
      only(s, c("var", "df"), "splines are a list, with a column (var) and its degrees of freedom (df) each")
      if (is.null(one(s[["var"]]))) no("A spline in the model is of one column, its var")
      df <- s[["df"]] %||% 3
      if (!is.numeric(df) || length(df) != 1 || !df %in% 1:50) no("The degrees of freedom (df) of a spline in the model are one whole number from 1 to 50")
      add(as.call(list(quote(splines::ns), as.name(one(s[["var"]])), df = df)))
    }
  }

  if (length(x <- v[["random"]]) > 0) {
    only(x, c("group", "slope", "correlated"), "random effect has a group, and may have a slope")
    if (is.null(one(x[["group"]]))) no("The random effect in the model needs one column as its group")
    if (!is.null(x[["slope"]]) && is.null(one(x[["slope"]]))) no("The slope of the random effect in the model is of one column")
    if (!is.null(x[["correlated"]]) && !isTRUE(x[["correlated"]]) && !isFALSE(x[["correlated"]])) no("Whether the random effect in the model is correlated is TRUE or FALSE")
    slope <- one(x[["slope"]])
    add(call("(", call("|", if (is.null(slope)) 1 else as.name(slope), as.name(one(x[["group"]])))))
  }

  if (length(sum) > model_most[["nodes"]]) no("The model has too many parts")
  if (length(sum) > 0) tryCatch(
    expr = model_size_checked(Reduce(function (a, b) call("+", a, b), sum), columns),
    atima_model_error = function (e) stop_refused(arg, e[["said"]], isTRUE(e[["code"]]), e[["rules"]]) )
  invisible(NULL)
}



#' Columns named where mieco writes a model from them: each is one of the
#' project's, when those are known, and none has a character that could end
#' its name there. (A model's parts are such names too, in lists by what they
#' are of the model.)
#' @noRd
mieco_names <- function (v, arg, columns, known = TRUE) {
  names <- mieco_strings(v, arg)
  names <- names[!is.na(names)]
  bad   <- names[column_unsafe(names)]
  if (length(bad) > 0) stop_refused(arg, sprintf("'%s' cannot be used in a model here: %s", model_said(bad[[1]]), column_unsafe_why))
  if (known && length(bad <- setdiff(names, columns)) > 0)
    stop_refused(arg, sprintf("The project has no column '%s' to use here", model_said(bad[[1]])), code = FALSE)
  v
}


#' Any other value: its text has no `~`.
#' @noRd
mieco_plain <- function (v, arg, text = mieco_strings(v, arg)) {
  bad <- text[!is.na(text) & grepl("~", text, fixed = TRUE, useBytes = TRUE)]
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
  mieco_resolve(fn, mieco_args(args, columns_known(data[["columns"]])), data, ...)
}


#' Call one of mieco's functions with arguments that were checked.
#' @param fn       The function's name.
#' @param args     Its arguments. One without a name is a result or a table.
#' @param columns  The columns of the metadata it is given (`columns_known()`);
#'                 none when it is given none, or no column can be named.
#' @param made     The names of the arguments that the worker made and no
#'                 request gave: tables, results, a value for each sample or
#'                 feature. Those are data, whatever they say; but a single
#'                 piece of text is still one that mieco could read.
#' @noRd
mieco_call <- function (fn, args, columns, made = "data") {
  stopifnot(is_scalar_character(fn), fn %in% getNamespaceExports("mieco"))
  ours <- (names(args) %||% rep("", length(args))) %in% c("", made)
  ours <- ours & !vapply(args, function (v) is.character(v) && length(v) == 1, logical(1))
  # (Not by the name: an argument without one is taken as given.)
  if (!all(ours)) args[!ours] <- mieco_args(args[!ours], columns)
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
      expr          = { arg_names_checked(args); mieco_looked(columns_not_model(def[["chain"]][[name]], args)); list() },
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
#'
#' Of one person's in an hour the first few are a line each, then every
#' hundredth, so that nobody can fill the log; `count` says how many there
#' have been.
#' @param needs  The needs of the answer.
#' @noRd
log_refused <- function (REQ, page, needs) {
  session <- REQ[["SESSION"]]
  who     <- paste0("u", session[["user_id"]] %||% paste0("s", session[["session_id"]]))
  for (n in Filter(function (n) isTRUE(attr(n, "refused")), needs)) {
    count <- refused_count(who)
    if (count > refused_logged && count %% 100L != 0L) next
    log_event("warn", "model_refused",
      user_id    = session[["user_id"]],
      is_guest   = if (!is.null(session[["is_guest"]])) !isFALSE(session[["is_guest"]]),
      session_id = session[["session_id"]],
      project_id = session[["project_id"]],
      page       = page,
      step       = n[["step"]],
      param      = n[["param"]],
      count      = count,
      message    = log_truncate(sub(paste0(" ", model_rules(), "."), "", n[["message"]], fixed = TRUE), 200L) )
  }
  invisible(NULL)
}

# How many of one person's refusals in an hour are logged each.
refused_logged <- 5L
refused_seen   <- new.env(parent = emptyenv())

#' Count one more refusal of somebody's.
#' @return How many there have been in the hour since the first.
#' @noRd
refused_count <- function (who, now = as.numeric(Sys.time())) {
  # (Those whose hour is over, now and then, so that the list stays short.)
  if (length(refused_seen) > 1000L)
    for (name in ls(refused_seen)) if (now - refused_seen[[name]][["since"]] > 3600) rm(list = name, envir = refused_seen)
  had <- refused_seen[[who]]
  if (is.null(had) || now - had[["since"]] > 3600) had <- list(since = now, n = 0L)
  had[["n"]] <- had[["n"]] + 1L
  assign(who, had, envir = refused_seen)
  had[["n"]]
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
