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
    choices <- Filter(function (ch) identical(ch[['wrapper']], fn), step_choices(step))
    fns <- unique(unlist(lapply(choices, function (ch) ch[['fn']])))
    def <- step_method(step, step[['defaults']][[selector_of(fn)]] %||% NA_character_)
    if (!is.null(def)) fns <- unique(c(def[['choice']][['fn']], fns))
    # Each with the ids of the methods whose result it describes.
    out <- c(out, lapply(fns, function (f) c(mieco_entry(f)[['returns']], list(
      methods = unlist(lapply(Filter(function (ch) identical(ch[['fn']], f), choices), function (ch) ch[['id']])) ))))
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


#______________________________________________________________________________
# A step of several functions none of which chooses a method from a
# registry (`log_ratio()` and `balance()`): atima offers the functions
# themselves as the step's methods, named and explained as mieco's own help
# pages name and describe them. The selector is atima's, and no argument of
# either function.

fn_selector <- "method"

#' Does atima choose the step's function itself?
#' @noRd
fn_selected <- function (step) {
  length(step[['fn']]) > 1 && all(vapply(step[['fn']], function (fn) is.null(selector_of(fn)), logical(1)))
}

#' The argument that chooses a step's method: its function's own selector,
#' or atima's choice of function.
#' @noRd
step_selector <- function (step) {
  if (fn_selected(step)) return (fn_selector)
  selector_of(step[['fn']][[1]])
}

#' The title and the first sentence of the description of a mieco function's
#' help page, from the installed package's help.
#' @noRd
fn_help <- function (fn) {
  db <- schema_once("mieco_rd", tools::Rd_db("mieco"))
  text <- function (rd, tag) {
    hit <- Filter(function (x) identical(attr(x, "Rd_tag"), tag), rd)
    if (length(hit) == 0) return ("")
    trimws(gsub("[[:space:]]+", " ", paste(unlist(hit[[1]]), collapse = "")))
  }
  for (rd in db) {
    aliases <- vapply(Filter(function (x) identical(attr(x, "Rd_tag"), "\\alias"), rd), function (x) paste(unlist(x), collapse = ""), "")
    if (!fn %in% trimws(aliases)) next
    desc <- text(rd, "\\description")
    return (list(title = text(rd, "\\title"), use_when = split_sentences(desc)[1] %||% ""))
  }
  list(title = fn, use_when = "")
}

#' The step's functions as choices, as a registry row would describe them.
#' @noRd
fn_choices <- function (step) {
  lapply(step[['fn']], function (fn) {
    help <- fn_help(fn)
    e    <- mieco_entry(fn)
    input <- e[['count_values']] %||% e[['input']]
    list(id = fn, name = help[['title']], input = if (input %in% c("counts", "proportions", "abundances")) input,
         use_when = help[['use_when']], fn = fn, wrapper = fn)
  })
}

#' atima's selector of a step's function, as a control.
#' @noRd
fn_selector_param <- function (step) {
  list(name = fn_selector, label = param_label(fn_selector), type = "choice",
       desc = "Which of mieco's functions computes the result.", required = TRUE, max_n = 1L,
       default = step[['defaults']][[fn_selector]] %||% step[['fn']][[1]])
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
#' @noRd
from_result <- function (step, fn, parts, ...) {
  stopifnot(is_scalar_character(step), fn %in% getNamespaceExports("mieco"), is.character(parts))
  structure(list(step = step, fn = fn, parts = parts, args = list(...)), class = "page_from_result")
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
#' @return The step's arguments, completed.
#' @noRd
derive_args <- function (d, pending, result, args) {
  if (length(pending) == 0) return (args)
  got <- tryCatch(
    expr  = do.call(getExportedValue("mieco", d[['fn']]), c(list(result), d[['args']])),
    error = function (e) stop_user(sprintf(
      "The %s could not be worked out from the step '%s' (%s): %s. Choose them yourself.",
      paste(pending, collapse = " and "), d[['step']], d[['fn']], step_failure(e) )))
  for (part in pending) args[[part]] <- setdiff(got[[part]], unlist(args[setdiff(d[['parts']], part)]))
  args
}
