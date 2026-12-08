#______________________________________________________________________________
# What a page's controls still need before it can make its figure.
#
# A request whose settings are not yet enough is not an error: the answer
# says what to set, and names each control by its label and box. Two kinds
# of need are found when the request is checked (`check_page_request()`),
# so that no worker is used:
#
#  * an argument mieco requires that has no value (the groups of a test of
#    groups when the project has no group role, the outcome of a random
#    forest), of the step's function or of the method it runs, or that one
#    of mieco's rules requires given the other arguments;
#  * a setting `mieco_check()` refuses (`mieco_input_error`), in mieco's
#    words.
#
# A worker can find a third kind: a step or a plot that mieco refuses with
# an input error when it runs (a test of two groups given more, a ternary
# plot of other than three groups). See `work_page()`.
#
# The answer is a 200 with `needs`, a list of `list(step, param, label,
# box, message)` (REVAMP.md, "R6 notes").
#______________________________________________________________________________


#' A condition that carries what a step still needs.
#' @param needs  A list of `list(param, message)`; a `NULL` message is
#'               written from the control's label (`need_entry()`), with
#'               `fns` and `why` to help it.
#' @noRd
needs_condition <- function (needs) {
  structure(
    class = c("atima_needs", "error", "condition"),
    list(message = "needs settings before it can run", call = NULL, needs = needs) )
}


#' A mieco input error as a need: mieco's message, and the argument it is
#' about when that is one of the controls.
#' @param shown  The arguments that are controls, or `NULL` when any may be.
#' @noRd
need_from_input_error <- function (e, shown = NULL) {
  arg <- if (is_scalar_character(e[['arg']])) e[['arg']]
  if (!is.null(shown) && !isTRUE(arg %in% shown)) arg <- NULL
  list(param = arg, message = step_failure(e))
}


#' Does an argument have a value?
#' @noRd
has_value <- function (v) {
  if (is.null(v) || length(v) == 0) return (FALSE)
  if (is.character(v)) return (any(!is.na(v) & nzchar(v)))
  if (is.list(v)) return (length(v) > 0)
  !all(is.na(v))
}


#' The arguments a step requires that have no value: those mieco marks as
#' required, of the step's function and of the method it runs, that the
#' page shows; those one of mieco's rules requires given the others (a
#' requirement that is a condition, such as three levels of `groups`, is
#' `mieco_check()`'s); of a rule that wants one of `...` and other
#' arguments, the first of the others the page shows, since a page never
#' gives `...` (`mantel_regression()`'s `formula`, `varpart()`'s `sets`);
#' and of a rule that wants one of some arguments, some of which the others
#' rule out (`rules_forbid()`), the first of the rest.
#'
#' @param fns    The functions whose arguments these are: the step's, and
#'               the method's own (`NA` and `NULL` are skipped).
#' @param args   The arguments as checked so far (defaults from the step
#'               and the roles in).
#' @param shown  The arguments the page shows as controls.
#' @param data   From `check_data()`, for conditions on a column's levels.
#' @return A character vector of argument names.
#' @noRd
missing_required <- function (fns, args, shown, data = list()) {
  out <- character(0)
  for (f in fns) {
    if (is.null(f) || is.na(f)) next
    entry <- mieco_entry(f)
    for (p in entry[['params']])
      if (isTRUE(p[['required']]) && !isTRUE(p[['r_only']]) && is.null(p[['default']]) &&
          p[['name']] %in% shown && !has_value(args[[p[['name']]]]))
        out <- c(out, p[['name']])
    for (rule in entry[['rules']]) {
      if (!all(vapply(rule[['when']], function (cond) cond_holds(cond, arg_value(entry, args, cond[['param']]), data), logical(1))))
        next
      if (length(rule[['when']]) > 0)
        for (arg in intersect(unlist(Filter(is.character, rule[['requires']])), shown))
          if (!has_value(args[[arg]])) out <- c(out, arg)
      for (key in c("any_of", "one_of")) {
        set <- unlist(Filter(is.character, rule[[key]]))
        if ("..." %in% set) {
          can <- intersect(setdiff(set, "..."), shown)
        } else {
          # Otherwise only where the others leave some of the set in force
          # (with MaAsLin 2, of `da_sensitivity()`'s settings to vary, only
          # `zeros`): the first of those is what to set.
          can <- intersect(setdiff(set, rules_forbid(f, args, data)), shown)
          if (length(can) == length(intersect(set, shown))) next
        }
        if (length(can) > 0 && !any(vapply(can, function (arg) has_value(args[[arg]]), logical(1))))
          out <- c(out, can[[1]])
      }
    }
  }
  unique(out)
}


#' The arguments of a step that are controls on the page: its function's,
#' and those of the method it runs that the wrapper passes on.
#' @noRd
step_shown <- function (step, fn, own = NULL) {
  shown <- names(offered_params(mieco_entry(fn)[['params']], c(step[['hide']], names(step[['fixed']]))))
  if (!is.null(own) && !is.na(own) && passes_dots(fn))
    shown <- c(shown, names(offered_params(mieco_entry(own)[['params']], step[['hide']])))
  unique(shown)
}


#' What a step's box is called in the controls (as `stepTitle()` in
#' `js/pages/analysis.js` has it).
#' @noRd
step_box_title <- function (name, step) {
  titles <- c(dist = "Distances", ord = "Ordination", test = "Statistical test")
  if (!is.null(step[['title']])) return (step[['title']])
  if (name %in% names(titles)) return (titles[[name]])
  paste0(toupper(substr(name, 1, 1)), substring(name, 2))
}


#' One need, for the browser: the step and argument, the control's label
#' and box, and what to do, with a hint at the role that fills it in on
#' every page where there is one.
#'
#' @param def      The page.
#' @param name     The step's name, or `"plot"` for the figure's own
#'                 controls.
#' @param need     `list(param, message, fns, why)` (`needs_condition()`):
#'                 for a missing argument, the functions that may describe
#'                 it and what needs it (a method's name), or `NULL`.
#' @return `list(step, param, label, box, message)`.
#' @noRd
need_entry <- function (def, name, need) {

  step  <- def[['chain']][[name]]
  param <- need[['param']]
  label <- if (!is.null(param)) step[['labels']][[param]] %||% param_label(param)
  box   <- if (identical(name, "plot")) "Figure" else step_box_title(name, step)
  msg   <- need[['message']]

  if (is.null(msg)) {
    why   <- need[['why']]
    type  <- NULL
    for (f in need[['fns']]) if (is.null(type) && !is.na(f))
      type <- Filter(function (p) identical(p[['name']], param), mieco_entry(f)[['params']])[1][[1]][['type']]
    multi <- identical(type, "columns") || identical(type, "features")
    what  <- switch(type %||% "",
      samples  = "Choose a column under '%s' in the %s box",
      columns  = "Choose one or more columns under '%s' in the %s box",
      features = "Choose features under '%s' in the %s box",
      choice   = "Choose one under '%s' in the %s box",
      "Fill in '%s' in the %s box" )
    msg <- sprintf(what, label, box)
    msg <- paste0(msg, if (!is.null(why)) sprintf(": %s needs %s.", why, if (multi) "them" else "it") else ".")

    r <- def[['wired']][[param]]
    if (inherits(r, "page_role")) {
      roles <- paste(state_role_labels[r[['role']]], collapse = " and ")
      col   <- if (identical(r[['class']], "numeric")) "a numeric column" else "a column"
      msg   <- paste0(msg, sprintf(" Marking %s as the project's %s fills this in on every page.", col, roles))
    }
  } else if (!is.null(label)) {
    msg <- sprintf("%s ('%s' in the %s box).", sub("[.]$", "", msg), label, box)
  } else if (!grepl("[.!?]$", msg)) {
    msg <- paste0(msg, ".")
  }

  list(step = name, param = param, label = label, box = box, message = msg)
}


#' On a project with no metadata columns (a table of counts uploaded
#' alone), a need for a column cannot be met by choosing one: say so.
#' @param data  From `check_data()`.
#' @noRd
needs_no_metadata <- function (needs, data) {
  if (length(data[['columns']]) > 0) return (needs)
  lapply(needs, function (n) {
    if (grepl("column|variable", n[["message"]]))
      n[['message']] <- paste(n[['message']], "This project has no sample metadata: add a metadata table to it first.")
    n
  })
}


#' A method's name for a need's message: the registry's name of the method
#' a step runs, if it has one.
#' @noRd
need_why <- function (step, own) {
  if (is.null(own) || is.na(own)) return (NULL)
  for (ch in step_choices(step)) if (identical(ch[['fn']], own) && !is.null(ch[['name']])) return (paste("the", ch[['name']]))
  NULL
}


#' The needs of a page request as JSON for the browser.
#' @noRd
needs_json <- function (needs) {
  lapply(needs, function (n) Filter(Negate(is.null), lapply(n, function (v) if (!is.null(v)) unbox(v))))
}
