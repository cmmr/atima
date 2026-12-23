#______________________________________________________________________________
# The order of a column's levels, for a method that tests one (does
# diversity rise from the lowest dose to the highest?).
#
# mieco says which functions need it: a rule that requires a column to be
# `ordered` (numeric, or a factor, whose levels are then in the order
# tested), as `alpha_clme()`'s of its groups. Every such function gets a
# control of atima's, "Level order" (`level_order`): the levels of the
# column, lowest first, which the user puts in order. It is no argument of
# mieco's: the page's copy of the metadata gets the column as an ordered
# factor in that order (`rbiom::mutate()`, `role_edits()`), and so does the
# R code. The project's own order, which every figure follows, is set with
# the palette button beside the column or on the Sample metadata page, and
# is not changed.
#
# Until the user gives one, the order is the project's (`level_orders()`):
#
#  * numeric values, in numeric order;
#  * categories in an order that someone gave them (the project's, or a
#    factor's in the file);
#  * categories in alphabetical order, which is what a column has when
#    nobody gave it one. rbiom keeps every categorical column as a factor,
#    so mieco cannot tell this from an order that means something: atima
#    does, and says so (the control, which has a button to confirm it, and a
#    warning with the result).
#______________________________________________________________________________


level_order_param <- "level_order"


#' The arguments of a mieco function that name a column whose levels must
#' be in order: those its rules require to be `ordered`.
#' @noRd
ordered_args <- function (fn) {
  if (!is_scalar_character(fn) || is.na(fn) || !fn %in% schema_once("mieco_names", names(mieco_schema()))) return (character(0))
  schema_once(paste0("ordered_", fn), {
    conds <- unlist(recursive = FALSE, lapply(mieco_entry(fn)[['rules']], function (r) Filter(is.list, as.list(r[['requires']]))))
    unique(as.character(unlist(lapply(Filter(function (c) isTRUE(c[['ordered']]), conds), `[[`, "param"))))
  })
}


#' Does a step's call test an order: its function, or the method it runs?
#' @noRd
tests_order <- function (fn, own = NULL) length(ordered_args(fn)) > 0 || length(ordered_args(own)) > 0


#' The control, in the form `offered_params()` gives. `of` names the
#' argument that names the column (`ordered_column()`, and `orderColumn()`
#' in `js/schema.js`, where a model may name it instead).
#' @noRd
level_order_control <- function (fn) {
  list(
    name = level_order_param, label = param_label(level_order_param), type = "level_order", atima = TRUE, show = 2L,
    of   = intersect(c("groups", ordered_args(fn)), ordered_args(fn))[[1]],
    desc = "The groups in the order to test, lowest first, as doses or stages have one; this page's only (the palette button beside the column sets the project's). A list of the names of all the column's levels; numeric values are tested in numeric order.",
    null = "The project's order of the levels." )
}


#' The column whose order a step tests: its groups, or, with a model of the
#' user's, the term of interest: the one named (`term`), else the first.
#' @param args  The step's arguments.
#' @return The column's name, or `NULL`.
#' @noRd
ordered_column <- function (args) {
  for (arg in c("groups", "term"))
    if (is_scalar_character(args[[arg]]) && !is.na(args[[arg]])) return (args[[arg]])
  vars <- model_columns(args[['formula']])
  if (length(vars) > 0) vars[[1]]
}


#' What is known of the order of each of a project's columns: `from`,
#' `"numeric"`, `"set"` (someone gave it) or `"sorted"` (alphabetical), and
#' the `levels`, of a categorical column.
#' @param summary  The project's summary.
#' @param classes  The columns' classes in force.
#' @param made     The columns the page makes (`role_columns()`).
#' @noRd
level_orders <- function (summary, classes, made = list()) {
  fields <- summary_fields(summary)
  out    <- lapply(stats::setNames(nm = setdiff(names(fields), ".sample")), function (name) {
    own <- as.character(fields[[name]][['class']])
    if (!identical(as.character(classes[[name]] %||% own), "categorical") || identical(own, "numeric")) return (list(from = "numeric"))
    order_said(as.character(unlist(fields[[name]][['levels']])))
  })
  for (name in names(made)) out[[name]] <- order_said(as.character(unlist(made[[name]][['levels']])))
  out
}

#' Levels are in alphabetical order if they are as R sorts them, in this
#' locale or in none.
#' @noRd
order_said <- function (levels) {
  sorted <- identical(levels, sort(levels)) || identical(levels, sort(levels, method = "radix"))
  list(from = if (sorted) "sorted" else "set", levels = levels)
}


#' A page's controls with, for each level order, what is known of each
#' column's (`orders`, by column: `level_orders()`'s `from`), for the browser
#' to say whether it is one to confirm.
#' @param steps  `step_schema()` of each step.
#' @noRd
said_orders <- function (steps, data) {
  from <- lapply(attr(data, "orders"), `[[`, "from")
  say  <- function (params) lapply(params, function (p) {
    if (identical(p[['type']], "level_order") && length(from) > 0) p[['orders']] <- from
    p
  })
  lapply(steps, function (s) {
    s[['params']] <- say(s[['params']])
    if (!is.null(s[['methods']])) s[['methods']] <- lapply(s[['methods']], say)
    s
  })
}


#' The order a step's call tests.
#' @param given  The order the user gave, or `NULL`.
#' @param args   The step's arguments.
#' @param data   From `check_data()`.
#' @return `list(column, from, levels, need)`, or `NULL` when no column is
#'         named yet. `levels` is the user's order, when it is in force:
#'         `from` is then `"given"`; `need`, what is wrong with it.
#' @noRd
step_order <- function (given, args, data) {
  column <- ordered_column(args)
  if (is.null(column)) return (NULL)
  known <- attr(data, "orders")[[column]] %||% list(from = "unknown")
  if (length(given) == 0 || identical(known[['from']], "numeric")) return (list(column = column, from = known[['from']]))
  given <- as.character(unlist(given))
  bad   <- order_problem(given, column, all = known[['levels']], present = data[['columns']][[column]][['levels']])
  list(column = column, from = "given", levels = given, need = if (!is.null(bad)) list(param = level_order_param, message = bad))
}


#' What is wrong with an order given for a column's levels, or `NULL`.
#' @param all      The column's levels, where known.
#' @param present  Those among the samples analysed, where known: each must
#'                 have a place.
#' @noRd
order_problem <- function (given, column, all = NULL, present = NULL) {
  name <- function (x) paste0("'", log_truncate(x, 60L), "'")
  if (anyNA(given) || anyDuplicated(given))
    return (sprintf("The order names %s twice. Name each level of %s once", name(given[duplicated(given)][1]), name(column)))
  if (!is.null(all) && length(unknown <- setdiff(given, all)) > 0)
    return (sprintf("The order names %s, which %s does not have. Put the levels of %s in order again", name(unknown[[1]]), name(column), name(column)))
  if (length(left <- setdiff(present, given)) > 0)
    return (sprintf("The order leaves out %s. Give every level of %s a place", name(left[[1]]), name(column)))
  NULL
}


#' The columns whose levels a request's steps put in order, as columns the
#' page makes (`role_columns()`'s shape, `made` `"order"`): the worker and
#' the R code put them in the metadata.
#' @param steps  Checked steps.
#' @noRd
order_columns <- function (steps) {
  out <- list()
  for (s in steps)
    if (identical(s[['order']][['from']], "given"))
      out[[s[['order']][['column']]]] <- list(column = s[['order']][['column']], levels = s[['order']][['levels']], made = "order")
  out
}


#' The columns a page makes, with the orders cut to the levels the prepared
#' samples have (a level without samples would be a group without values);
#' a need if one of those has no place in the order.
#' @param made      A checked request's `made`.
#' @param metadata  The prepared object's metadata.
#' @noRd
orders_present <- function (def, request, metadata) {
  made <- request[['made']]
  for (name in names(made)) {
    if (!identical(made[[name]][['made']], "order")) next
    x       <- metadata[[name]]
    present <- unique(as.character(x[!is.na(x)]))
    if (!is.null(bad <- order_problem(made[[name]][['levels']], name, present = present))) {
      step <- Find(function (s) identical(request[['steps']][[s]][['order']][['column']], name), names(request[['steps']]))
      stop(needs_condition(list(need_entry(def, step, list(param = level_order_param, message = bad)))))
    }
    made[[name]][['levels']] <- intersect(made[[name]][['levels']], present)
  }
  made
}


#' What a result's Methods and warnings say of the orders tested: every
#' level in its order, and that nobody chose it, if so.
#' @param steps     The checked steps that ran.
#' @param metadata  The metadata they were given.
#' @return `list(methods, warnings)`.
#' @noRd
orders_said <- function (steps, metadata) {
  methods <- warnings <- character(0)
  for (s in steps) {
    o <- s[['order']]
    x <- if (!is.null(o)) metadata[[o[['column']]]]
    if (is.null(x)) next
    if (is.numeric(x)) { methods <- c(methods, sprintf("The values of %s were tested in numeric order.", o[['column']])); next }
    levels  <- levels(droplevels(as.factor(x)))
    methods <- c(methods, sprintf("The levels of %s were tested in this order: %s.", o[['column']], paste(levels, collapse = ", ")))
    if (identical(o[['from']], "sorted"))
      warnings <- c(warnings, sprintf(
        "The levels of '%s' were tested in alphabetical order (%s), which nobody has confirmed as their order. Arrange or confirm them under '%s'.",
        o[['column']], log_truncate(paste(levels, collapse = ", "), 300L), param_label(level_order_param) ))
  }
  list(methods = unique(methods), warnings = unique(warnings))
}
