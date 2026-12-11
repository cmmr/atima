#______________________________________________________________________________
# Switches: arguments that only an R caller can give (mieco's `r_only`)
# but that also take `TRUE` (mieco's "logical" form), which then means
# "what the data you gave holds". A page offers each as a yes/no, on by
# default where the project and the preparation have what it needs; the
# browser never sends the argument to mieco: atima passes `TRUE` itself
# (`switch_args()`), and the R code shows it so.
#
# Today there is one: lefse()'s `taxonomy`, which tests every clade of the
# taxonomy held in the rbiom object (LEfSe's own way, with its cladogram,
# the "tree" plot) instead of the features at the page's rank. It is in
# force only on the features as they are (no rank): a table summed to a
# rank holds no taxonomy, and every clade covers the ranks anyway.
#______________________________________________________________________________


#' Is a mieco argument a switch?
#' @noRd
is_switch <- function (p) {
  isTRUE(p[['r_only']]) && "logical" %in% as.character(unlist(p[['forms']]))
}


# What a switch's control says, in place of mieco's words for an R caller.
switch_tips <- c(
  taxonomy = paste(
    "Test every clade of the project's taxonomy (each phylum, each class, and so on to the last rank),",
    "as LEfSe does, and draw LEfSe's cladogram. Off, the features at the page's rank are tested." ) )


#' A switch as a page's control: a yes/no, on by default.
#' @noRd
as_switch <- function (p) {
  p <- p[setdiff(names(p), c("r_only", "forms", "null"))]
  p[['type']]    <- "logical"
  p[['default']] <- TRUE
  p[['switch']]  <- TRUE
  if (p[['name']] %in% names(switch_tips)) p[['tip']] <- switch_tips[[p[['name']]]]
  p
}


#' The names of every switch of mieco's functions.
#' @noRd
switch_names <- function () {
  schema_once("switch_names", unique(unlist(lapply(mieco_schema(), function (entry)
    vapply(Filter(is_switch, entry[['params']]), `[[`, "", "name") ))))
}


#' Why a switch cannot be on for this project and preparation, or `NULL`
#' when it can.
#' @param data  From `check_data()`, with the preparation's rank as its
#'              `rank` attribute.
#' @noRd
switch_off <- function (name, data) {
  rank <- attr(data, "rank") %||% ".otu"
  if (identical(name, "taxonomy")) {
    # A rank of atima's choosing gives way to the features (`request_needs_tree()`).
    if (!identical(rank, ".otu") && !isTRUE(attr(data, "rank_auto")))
      return (sprintf(paste(
        "Every clade is summed from the features as they are, and the features are summed to %s here:",
        "set the rank to the features themselves to test every clade." ), rank))
    if (length(data[['ranks']]) == 0)
      return ("This project has no taxonomy to take the clades from.")
  }
  NULL
}


#' The switches a step passes: `TRUE` for each switch of its function and
#' its method that is on (the user's choice, else on by default) and in
#' force, and that the step does not hide.
#' @param call   From `step_call()`.
#' @param given  The step's arguments as the browser sent them.
#' @noRd
switch_args <- function (step, call, given, data) {
  out <- list()
  for (fn in unique(c(call[['fn']], call[['own']]))) {
    if (!is_scalar_character(fn) || is.na(fn)) next
    for (p in Filter(is_switch, mieco_entry(fn)[['params']])) {
      name <- p[['name']]
      if (name %in% c(step[['hide']], page_hidden)) next
      on <- if (name %in% names(given)) isTRUE(as.logical(given[[name]])) else TRUE
      if (on && is.null(switch_off(name, data))) out[[name]] <- TRUE
    }
  }
  out
}


# The plots that only a switch makes: LEfSe's cladogram, of every clade.
switch_plots <- c(tree = "taxonomy")


#' The plots with the switch each needs, if any (`switch_plots`), for the
#' browser not to ask for one the switch's being off rules out.
#' @noRd
said_plot_switches <- function (plots) {
  lapply(plots, function (p) {
    if (p[['type']] %in% names(switch_plots) && "lefse" %in% unlist(p[['methods']])) p[['switch']] <- switch_plots[[p[['type']]]]
    p
  })
}


#' A page's controls with each switch said: off, with why, where the
#' project or the preparation cannot have it on.
#' @param steps  `step_schema()` of each step.
#' @noRd
said_switches <- function (steps, data) {
  say <- function (params) lapply(params, function (p) {
    if (!isTRUE(p[['switch']])) return (p)
    why <- switch_off(p[['name']], data)
    if (!is.null(why)) { p[['default']] <- FALSE; p[['off']] <- why }
    p
  })
  lapply(steps, function (s) {
    s[['params']] <- say(s[['params']])
    if (!is.null(s[['methods']])) s[['methods']] <- lapply(s[['methods']], say)
    s
  })
}
