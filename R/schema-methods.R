#______________________________________________________________________________
# What the method a step's selector chose changes about the step, beyond
# its arguments (`R/schema.R`):
#
#  * its plots: a wrapper that returns its method's result unchanged
#    (`da_test()`) has the plots of that result, which differ by method
#    (a volcano for LinDA, a dot chart for ANCOM, bars for LEfSe): that is
#    `step_returns()` and `checked_returns()`, in `R/schema.R` with the
#    rest of the selector (`step_selector()`);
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
#'    covariates and no model, so the covariates from the roles are dropped,
#'    and so are the groups when the user gives a formula of one variable;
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

  # A method of one variable takes it as `groups` or, given by the user, as
  # a formula of it, not both.
  if (identical(design, "groups"))
    return (args[setdiff(names(args), intersect(wired_here, c("given", "formula", if ("formula" %in% names(given)) "groups")))])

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


#' Does a step's call take a data argument (the metadata, the tree): its
#' function, or the method its function passes its `...` on to
#' (`da_sensitivity()`'s base run, the tree of `count_ord()`'s DPCoA)?
#' @param s    A checked step, `list(fn, own, args)`.
#' @param arg  The argument's name.
#' @noRd
step_takes <- function (s, arg) {
  takes <- names(formals(getExportedValue("mieco", s[['fn']])))
  if (arg %in% takes) return (TRUE)
  own <- s[['own']]
  "..." %in% takes && is_scalar_character(own) && !is.na(own) && own %in% getNamespaceExports("mieco") &&
    arg %in% names(formals(getExportedValue("mieco", own)))
}


#______________________________________________________________________________
# Arguments whose default is worked out from another step's result: the
# numerator and the denominator of a log ratio from the two ends of a
# differential abundance ranking (`log_ratio_features()`), unless the user
# chose them.

#' Defaults worked out from another step's result.
#' @param step   The step whose result is used.
#' @param fn     The mieco function called on it.
#' @param parts  The arguments taken from what it returns, by name.
#' @param ...    Further arguments for `fn`.
#' @param fewer  An argument of `fn` that says how many it takes from the
#'               result (`log_ratio_features()`'s `n`, of each end of the
#'               ranking): when the result has too few for it (a project
#'               of five features), the most it has, down to one.
#' @noRd
from_result <- function (step, fn, parts, ..., fewer = NULL) {
  stopifnot(is_scalar_character(step), fn %in% getNamespaceExports("mieco"), is.character(parts))
  stopifnot(is.null(fewer) || (is_scalar_character(fewer) && fewer %in% names(formals(getExportedValue("mieco", fn)))))
  structure(list(step = step, fn = fn, parts = parts, args = list(...), fewer = fewer), class = "page_from_result")
}

#' The step's controls of such arguments say where their default comes from.
#' @noRd
derived_params <- function (step, params) {
  d <- step[['defaults_from']]
  if (is.null(d)) return (params)
  for (arg in intersect(d[['parts']], names(params))) {
    params[[arg]][['wired_note']] <- sprintf(
      "Left empty, it is worked out from the result of the step '%s', by mieco's %s()", d[['step']], d[['fn']] )
    params[[arg]][['placeholder']] <- sprintf("From the %s", d[['step']])
  }
  params
}

#' The arguments to work out, of those the user did not give.
#' @noRd
derived_pending <- function (step, given) {
  d <- step[['defaults_from']]
  if (is.null(d)) return (character(0))
  setdiff(d[['parts']], names(Filter(Negate(is.null), given)))
}

#' Stand-ins for the arguments to work out, for `mieco_check()`: distinct
#' features of the project that the arguments given do not name.
#' @noRd
derived_stand_ins <- function (pending, args, data) {
  if (length(pending) == 0) return (list())
  free <- setdiff(data[['features']], unlist(args))
  if (length(free) < length(pending)) stop("The project has too few features for this step")
  stats::setNames(as.list(free[seq_along(pending)]), pending)
}

#' Work out the arguments of a step from another step's result: those the
#' user gave are kept, and a feature the user put on one side is left out
#' of the other.
#' @param d        The step's `defaults_from`.
#' @param pending  The arguments to work out.
#' @param result   The other step's result.
#' @param args     The step's arguments.
#' @return The step's arguments, completed. When mieco refuses to work
#'         them out from this result (one feature ranked), what the user
#'         must choose instead, as an `atima_needs` condition whose needs
#'         name no step.
#' @noRd
derive_args <- function (d, pending, result, args) {
  if (length(pending) == 0) return (args)

  # The page's arguments; then, while mieco says the result has too few
  # for the count asked of it (`from_result(fewer)`), one fewer each time.
  tries <- list(d[['args']])
  if (!is.null(f <- d[['fewer']])) {
    most  <- as.integer(d[['args']][[f]] %||% mieco_resolve(d[['fn']])[['params']][[f]][['default']])
    tries <- c(tries, lapply(rev(seq_len(max(0L, most - 1L))), function (k) utils::modifyList(d[['args']], stats::setNames(list(k), f))))
  }
  for (a in tries) {
    got <- tryCatch(do.call(getExportedValue("mieco", d[['fn']]), c(list(result), a)), error = function (e) e)
    if (!inherits(got, "error") || !inherits(got, "mieco_input_error") || !identical(got[['arg']], d[['fewer']])) break
  }

  if (inherits(got, "error")) {
    msg <- sprintf(
      "The %s could not be worked out from the step '%s' (%s): %s. Choose them yourself",
      paste(pending, collapse = " and "), d[['step']], d[['fn']], step_failure(got) )
    if (inherits(got, "mieco_input_error")) stop(needs_condition(list(list(param = pending[[1]], message = paste0(msg, ".")))))
    stop_user(msg, ".")
  }

  for (part in pending) args[[part]] <- setdiff(got[[part]], unlist(args[setdiff(d[['parts']], part)]))
  args
}
