#______________________________________________________________________________
# What a page's controls still need before it can make its figure.
#
# A request whose settings are not yet enough is not an error: the answer
# says what to set, and names each control by its label and box. Every
# problem `mieco::mieco_resolve()` finds with a step's call or the plot's
# is one (`step_needs()` in `R/schema.R`), found when the request is
# checked (`check_page_request()`), so that no worker is used:
#
#  * an argument that has no value and that mieco requires, of the step's
#    function or of the method it runs, or that one of mieco's rules or the
#    method's design requires given the other arguments (the groups of a
#    test of groups when the project has no group role, the outcome of a
#    random forest);
#  * a setting mieco refuses, in mieco's words;
#  * a need of the data that the settings run into (two groups for a
#    two-group test, whole-number counts, a tree, no missing values).
#
# The worker judges the call again with the data it has prepared
# (`mieco::mieco_data()`), which the main process knows only in summary,
# and answers with the same needs. It can still find one more: a step or a
# plot that mieco refuses with an input error when it runs. See
# `work_page()`.
#
# The answer is a 200 with `needs`, a list of `list(step, param, label,
# box, message)` (REVAMP.md, "R6 notes"), and with what the results made
# have for the figure's controls to offer (`choices`), when they were made.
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


#' A sentence of mieco's with the arguments it names in backticks under the
#' labels of the page's controls. `mieco_resolve()` writes its messages with
#' them (`mieco_labels()`); an error or a warning of a step or a plot that runs, which
#' knows no labels, names the arguments ("runs with `variability` turned
#' on"). Only those that are controls of the page: `data` stays.
#' @param name  The step's name; for any other (`"plot"`), every step's
#'              labels are looked through.
#' @param fns   The functions that may describe the arguments, whose labels
#'              win.
#' @noRd
need_labelled <- function (def, name, msg, fns = NULL) {
  found <- unique(regmatches(msg, gregexpr("`[A-Za-z_.]+`", msg))[[1]])
  if (length(found) == 0) return (msg)
  steps <- if (name %in% names(def[['chain']])) def[['chain']][name] else def[['chain']]
  known <- function (fn) is_scalar_character(fn) && !is.na(fn) && fn %in% schema_once("mieco_names", names(mieco_schema()))
  for (tick in found) for (s in steps) {
    arg <- gsub("`", "", tick)
    of  <- Filter(function (fn) known(fn) && arg %in% step_shown(s, fn), c(s[['fn']], lapply(step_choices(s), `[[`, "fn"), fns))
    # An argument the page sets itself has a label where its step gives one.
    label <- if (length(of) > 0) step_labels(s, of)[[arg]] else if (arg %in% names(s[['fixed']])) s[['labels']][[arg]]
    if (is.null(label)) next
    msg   <- gsub(tick, sprintf("'%s'", if (is.list(label)) label[['label']] else label), msg, fixed = TRUE)
    break
  }
  gsub("`split`", sprintf("'%s'", split_box[['by']]), msg, fixed = TRUE)
}


#' One need, for the browser: the step and argument, the control's label
#' and box, and what to do, with a hint at the role that fills it in on
#' every page where there is one.
#'
#' @param def      The page.
#' @param name     The step's name, or `"plot"` for the figure's own
#'                 controls.
#' @param need     `list(param, message, fns, why, more)` (`needs_condition()`;
#'                 `more`, a sentence for after the message):
#'                 for a missing argument, the functions that may describe
#'                 it and what needs it (a method's name), or `NULL`.
#' @return `list(step, param, label, box, message)`; with attribute `refused`
#'         for a value that cannot go to mieco (`stop_refused()`), `TRUE` when
#'         it was something R would run.
#' @noRd
need_entry <- function (def, name, need) {

  step  <- def[['chain']][[name]]
  param <- need[['param']]
  # A need about the page's split is of its own box (`R/split.R`).
  if (isTRUE(param %in% c(split_params, "level"))) {
    out <- split_need_entry(need, need_labelled(def, name, need[['message']], need[['fns']]))
    # (What only a step beside the page's own needs is no fault of the page's.)
    if (isTRUE(step[['optional']]))
      out[['message']] <- sprintf("%s This is of the box '%s': turn it off to split the rest.", out[['message']], step_box_title(name, step))
    return (structure(out, refused = need[['refused']]))
  }
  # The control's label is the one of the function that has it: the
  # method's own (MaAsLin 2's `norm` is its "Normalization").
  fn    <- Find(function (f) is_scalar_character(f) && !is.na(f), rev(need[['fns']]))
  label <- if (!is.null(param)) step[['labels']][[param]] %||% param_label(param, fn)
  box   <- if (identical(name, "plot")) "Figure" else step_box_title(name, step)
  msg   <- need[['message']]
  if (!is.null(msg)) msg <- need_labelled(def, name, msg, need[['fns']])
  # (A figure's own control, which no step has.)
  if (!is.null(msg) && !is.null(param) && identical(name, "plot")) msg <- gsub(sprintf("`%s`", param), sprintf("'%s'", label), msg, fixed = TRUE)

  if (is.null(msg)) {
    why   <- need[['why']]
    desc  <- NULL
    for (f in need[['fns']]) if (is.null(desc) && !is.na(f))
      desc <- Filter(function (p) identical(p[['name']], param), mieco_entry(f)[['params']])[1][[1]]
    type  <- if (param %in% names(step[['columns']])) "columns" else desc[['type']]
    if (identical(type, "levels") && !identical(as.numeric(desc[['max_n']]), 1)) type <- "values"
    multi <- isTRUE(type %in% c("columns", "features", "values"))
    what  <- switch(type %||% "",
      samples  = "Choose a column under '%s' in the %s box",
      columns  = "Choose one or more columns under '%s' in the %s box",
      features = "Choose features under '%s' in the %s box",
      choice   = "Choose one under '%s' in the %s box",
      levels   = "Choose a value under '%s' in the %s box",
      values   = "Choose values under '%s' in the %s box",
      "Fill in '%s' in the %s box" )
    msg <- sprintf(what, label, box)
    msg <- paste0(msg, if (!is.null(why)) sprintf(": %s needs %s.", why, if (multi) "them" else "it") else ".")

    r <- def[['wired']][[param]]
    if (inherits(r, "page_role")) {
      roles <- paste(state_role_labels[r[['role']]], collapse = " and ")
      col   <- if (identical(r[['class']], "numeric")) "a numeric column" else "a column"
      msg   <- paste0(msg, sprintf(" Marking %s as the project's %s fills this in on every page.", col, roles))
    }
  } else if (!is.null(label) && grepl(label, msg, fixed = TRUE)) {
    # mieco wrote it with the control's label: the box is said only where
    # the page has several.
    msg <- sprintf("%s%s.", sub("[.]$", "", msg), if (length(def[['chain']]) > 1 || identical(name, "plot")) sprintf(" (in the %s box)", box) else "")
  } else if (!is.null(label)) {
    msg <- sprintf("%s ('%s' in the %s box).", sub("[.]$", "", msg), label, box)
  } else if (!grepl("[.!?]$", msg)) {
    msg <- paste0(msg, ".")
  }

  if (!is.null(need[['more']])) msg <- paste0(msg, " ", need[['more']], ".")
  structure(list(step = name, param = param, label = label, box = box, message = msg), refused = need[['refused']])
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
