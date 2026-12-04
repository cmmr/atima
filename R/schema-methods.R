#______________________________________________________________________________
# What the method a step's selector chose changes about the step, beyond
# its arguments (`R/schema.R`):
#
#  * its plots: a wrapper that returns its method's result unchanged
#    (`da_test()`) has the plots of that result, which differ by method
#    (a volcano for LinDA, a dot chart for ANCOM, bars for LEfSe);
#  * its design: a method that compares one grouping takes no covariates,
#    and a method with random effects takes the project's subjects as one,
#    in a model built from parts (mieco's `model` type);
#  * the arguments of the method that a wrapper passes on through its
#    `...`, which take their defaults from the roles as the wrapper's own
#    arguments do.
#
# And what mieco says when it refuses to transform a table twice
# (`mieco_norm_error`), in words for the page rather than for an R user.
#______________________________________________________________________________


#' Does a wrapper return the result of the method it chose, unchanged? Then
#' its plots are that result's. mieco describes such a wrapper's result by
#' one of its methods' (`da_test()` returns `kind` "da_lm"); a wrapper that
#' makes a result of its own (`da_sensitivity()`, `dist_ord()`) has a kind
#' of its own.
#' @noRd
returns_method <- function (fn) {
  returns <- mieco_entry(fn)[['returns']]
  if (!isTRUE(returns[['plots_depend']])) return (FALSE)
  sel <- selector_of(fn)
  if (is.null(sel)) return (FALSE)
  p    <- Filter(function (p) identical(p[['name']], sel), mieco_entry(fn)[['params']])[[1]]
  fns  <- unlist(lapply(p[['choices']], function (ch) ch[['fn']]))
  isTRUE(as.character(unlist(returns[['kind']]))[[1]] %in% fns)
}


#' What a step's results can be: for each function of the step, its own
#' `returns`, or, for a wrapper that returns its method's result, the
#' `returns` of each method's function, the default method's first.
#' @return A list of mieco `returns` descriptions.
#' @noRd
step_returns <- function (step) {
  out <- list()
  for (fn in step[['fn']]) {
    if (!returns_method(fn)) { out <- c(out, list(mieco_entry(fn)[['returns']])); next }
    fns <- unique(unlist(lapply(Filter(function (ch) identical(ch[['wrapper']], fn), step_choices(step)), function (ch) ch[['fn']])))
    def <- step_method(step, step[['defaults']][[selector_of(fn)]] %||% NA_character_)
    if (!is.null(def)) fns <- unique(c(def[['choice']][['fn']], fns))
    out <- c(out, lapply(fns, function (f) mieco_entry(f)[['returns']]))
  }
  out
}


#' The `returns` of what one checked step gives: its method's, for a
#' wrapper that returns its method's result.
#' @param s  A checked step, `list(fn, own, args)`.
#' @noRd
checked_returns <- function (s) {
  own <- s[['own']]
  if (is_scalar_character(own) && !is.na(own) && returns_method(s[['fn']])) return (mieco_entry(own)[['returns']])
  mieco_entry(s[['fn']])[['returns']]
}


#______________________________________________________________________________
#' The arguments a wrapper passes on to the method it chose, which take
#' their defaults from the roles too: those of the method's function that
#' the wrapper does not have itself, and that the page offers.
#' @noRd
method_own_params <- function (step, choice, offered) {
  if (is.na(choice[['fn']] %||% NA) || !any(vapply(step[['fn']], passes_dots, logical(1)))) return (character(0))
  setdiff(names(offered_params(mieco_entry(choice[['fn']])[['params']], step[['hide']])), offered)
}


#' The design of the samples, finished for the chosen method.
#'
#' The page wires the groups to compare (`groups`), the covariates to adjust
#' for (`given`) and the subjects each sample came from (`random`, which is
#' no argument of any function: it becomes a random intercept). What the
#' method can use of them depends on its registry row:
#'
#'  * a method that compares one grouping (`design` "groups") takes no
#'    covariates and no model, so the covariates from the roles are dropped;
#'  * a method with a model (`design` "model") takes the covariates as
#'    `given`, or, when it takes random effects (`random` other than
#'    "none") and the subjects are known, or when the step's function has no
#'    `given` (`da_sensitivity()`), a model built from parts: the groups and
#'    the covariates as terms, and the subjects as a random intercept, with
#'    `groups` its term of interest.
#'
#' Nothing is done when the user gave a model or covariates of their own.
#'
#' @param args        The step's arguments so far.
#' @param choice      The chosen method's registry row.
#' @param wired       The page's defaults from the roles, by name.
#' @param wired_here  The names of the arguments in `args` that came from the
#'                    roles.
#' @param given       The arguments the user gave.
#' @param takes       The names of the arguments the step's function and its
#'                    method take.
#' @return The arguments.
#' @noRd
finish_design <- function (args, choice, wired, wired_here, given, takes) {

  design <- choice[['design']] %||% "none"

  if (identical(design, "groups"))
    return (args[setdiff(names(args), intersect(wired_here, c("given", "formula")))])

  # The user's own model replaces the covariates from the roles.
  if ("formula" %in% names(given))
    return (args[setdiff(names(args), intersect(wired_here, "given"))])

  if (!identical(design, "model") || "given" %in% names(given) || !"formula" %in% takes)
    return (args)

  groups  <- args[['groups']]
  covs    <- setdiff(as.character(wired[['given']]), groups)
  subject <- wired[['random']]
  random  <- !is.null(subject) && !identical(choice[['random']] %||% "none", "none") && !subject %in% c(groups, covs)

  if (!is_scalar_character(groups) || (!random && ("given" %in% takes || length(covs) == 0)))
    return (args)

  parts <- list(terms = c(groups, covs))
  if (random) parts[['random']] <- list(group = subject)
  args[['given']]   <- NULL
  args[['formula']] <- parts
  args
}


#' The note on a step's model control when the page builds a model from the
#' roles for some methods.
#' @noRd
design_note <- function (wired) {
  if (is.null(wired[['random']])) return (NULL)
  sprintf(
    "For a method that takes random effects, the model is built from the groups, the covariates and a random intercept for each %s, unless you give one.",
    wired[['random']] )
}


#______________________________________________________________________________
#' A step's failure, in words for the page. mieco's refusal to transform a
#' table twice (`mieco_norm_error`) tells an R user how to drop the record
#' that made it refuse; on a page, the way out is a transformation of
#' "none" or another preparation.
#' @param error  The condition, or its message.
#' @return A message.
#' @noRd
step_failure <- function (error) {
  msg <- if (inherits(error, "condition")) plain_message(error) else as.character(error)
  if (!inherits(error, "mieco_norm_error")) return (msg)
  msg <- sub("\\. Start from the untransformed table.*$", "", msg)
  paste0(msg, ". Choose \"none\" as the method's transformation, or another preparation for this page")
}


#______________________________________________________________________________
#' A result's history, with what the call was given through `...` when the
#' function recorded only its named arguments (`da_sensitivity()` records
#' `test` and `pseudocounts`, not the `groups` and `data` of the base run it
#' passes on), so that the R code written from it runs. A function that
#' recorded the method it called (`da_test()` records `linda()`) is left as
#' it is.
#'
#' @param x     The step's result.
#' @param fn    The function the step called.
#' @param args  The arguments it was given, as checked (without the data).
#' @param data  Was it given the metadata?
#' @return `x`, with its history completed.
#' @noRd
complete_history <- function (x, fn, args, data = FALSE) {
  info <- attr(x, ".mieco", exact = TRUE)
  n    <- length(info[['history']])
  if (!is.list(info) || n == 0 || !identical(info[['history']][[n]][['fn']], fn)) return (x)
  entry   <- info[['history']][[n]]
  missing <- setdiff(names(args), c(names(entry[['args']]), names(formals(getExportedValue("mieco", fn)))))
  if (length(missing) == 0 && (!data || "data" %in% unlist(entry[['omitted']]))) return (x)
  entry[['args']] <- c(entry[['args']], args[missing])
  if (data && !"data" %in% unlist(entry[['omitted']]))
    entry[['omitted']] <- c(unlist(entry[['omitted']]), "data")
  info[['history']][[n]] <- entry
  attr(x, ".mieco") <- info
  x
}


#' The results a Methods paragraph describes, for the results a page drew:
#' a result made of several fits of one method (`da_sensitivity()`'s
#' `fits`, the base run first) is described after its base run, whose
#' paragraph names the method and its references.
#' @noRd
methods_results <- function (results) {
  unname(unlist(recursive = FALSE, lapply(results, function (x) {
    fits <- attr(x, "fits", exact = TRUE)
    if (is.list(fits) && length(fits) > 0 && !is.null(attr(fits[[1]], ".mieco", exact = TRUE))) list(fits[[1]], x) else list(x)
  })))
}


#' Does a step's call take the metadata: its function, or the method its
#' function passes its `...` on to (`da_sensitivity()`'s base run)?
#' @param s  A checked step, `list(fn, own, args)`.
#' @noRd
step_takes_data <- function (s) {
  takes <- names(formals(getExportedValue("mieco", s[['fn']])))
  if ("data" %in% takes) return (TRUE)
  own <- s[['own']]
  "..." %in% takes && is_scalar_character(own) && !is.na(own) && own %in% getNamespaceExports("mieco") &&
    "data" %in% names(formals(getExportedValue("mieco", own)))
}
