#______________________________________________________________________________
# What a result says that its figure does not show, and that the user came
# for: a sentence or two above the figure (`notes`, beside the warnings),
# in a tool's answer and in the Report. Numbers of the result itself,
# never advice that holds for every result (that is the figure's
# description, `R/plot-descriptions.R`).
#______________________________________________________________________________


#' The notes on a drawn step's result, or none.
#' @param x         The result.
#' @param metadata  The metadata the step was given.
#' @param args      The step's arguments.
#' @noRd
result_notes <- function (x, metadata = NULL, args = list()) {
  method <- as.character(attr(x, "method", exact = TRUE) %||% "")[1]
  if (identical(method, "dca")) return (gradient_note(attr(x, "axis_lengths", exact = TRUE), args[['n_rescales']]))
  if ("source" %in% as.character(unlist(attr(x, ".mieco", exact = TRUE)[['kind']]))) return (sources_note(x, metadata, args))
  character(0)
}


#' The gradient lengths of a DCA, and what the rule of thumb makes of the
#' longest (Leps & Smilauer 2003, `?mieco::dca`).
#' @param lengths     The axes' lengths, `NA` for one that only separates
#'                    samples that share no features (mieco warns of it).
#' @param n_rescales  With 0, the axes are not in units of turnover.
#' @noRd
gradient_note <- function (lengths, n_rescales = NULL) {
  has <- lengths[!is.na(lengths)]
  if (length(has) == 0) return (character(0))
  said <- sprintf("Gradient lengths: %s.", words_and(sprintf("%s %s SD", names(has), format(round(unname(has), 2), nsmall = 2, trim = TRUE))))
  if (identical(as.numeric(n_rescales %||% 4), 0))
    return (sprintf("%s The axes were not rescaled, so these are not units of species turnover and the rule of 3 and 4 SD does not hold.", gsub(" SD", "", said)))
  top  <- format(round(max(has), 2), nsmall = 2, trim = TRUE)
  rule <- if (max(has) > 4) "over 4 SD: taxa come and go along the gradient, so a unimodal method (CCA, CA) suits these counts"
          else if (max(has) < 3) "under 3 SD: taxa mostly just increase or decrease, so a linear method (RDA, PCA) suits these counts"
          else "between 3 and 4 SD, where a linear method (RDA, PCA) and a unimodal one (CCA, CA) will both do"
  sprintf("%s The longest, %s SD, is %s. This is a rule of thumb, not a test.", said, top, rule)
}


#' How many samples are sources, of which environments, and how many are
#' sinks; and the sinks whose fit did not converge (`feast()`).
#' @noRd
sources_note <- function (x, metadata, args) {
  out <- character(0)
  src <- if (is_scalar_character(args[['sources']])) metadata[[args[['sources']]]]
  if (!is.null(src)) {
    n <- table(as.character(src[!is.na(src)]))
    out <- sprintf("%s source %s (%s)%s.",
      format(sum(n), big.mark = ","), if (sum(n) == 1) "sample" else "samples", paste(sprintf("%s: %d", names(n), n), collapse = ", "),
      # Leaving one source out in turn, there are no sinks.
      if (isTRUE(args[['loo']])) "" else sprintf(" and %s %s", format(nrow(x), big.mark = ","), if (nrow(x) == 1) "sink" else "sinks"))
  }
  done <- attr(x, "converged", exact = TRUE)
  if (is.logical(done) && any(!done))
    out <- c(out, sprintf("The estimates of %d of %d sinks had not settled after the most iterations allowed (the column \"converged\" of the table of the fit). Raise %s, or pool the samples of each source.",
                          sum(!done), length(done), param_label("max_iters")))
  out
}


#' What the project's roles must change before a step can trace sinks to
#' sources: a role that makes every sample a source, or none, or calls one
#' "Unknown", which is what the methods call the source they do not know. In
#' the page's words: mieco's are about a vector the user never sees.
#' @param step      The step (`step()`), whose `sources` are a role's values.
#' @param metadata  The prepared object's, with the page's columns.
#' @return A need (`needs_condition()`), or `NULL`.
#' @noRd
sources_need <- function (step, args, metadata) {
  r <- step[['fixed']][['sources']]
  if (!inherits(r, "page_role")) return (NULL)
  x    <- metadata[[role_column_name(r[['role']], r[['made']])]]
  kept <- unique(as.character(x[!is.na(x)]))
  said <- "in the project's roles (Source samples)"
  if (length(kept) == 0)
    return (list(param = NULL, message = sprintf("None of the samples analysed is a source. Name the values of the source samples %s, or keep those samples in the preparation", said)))
  if (!anyNA(x) && !isTRUE(args[['loo']]))
    return (list(param = NULL, message = sprintf("Every sample analysed is a source, so there is no sink to trace. Name fewer values as sources %s", said)))
  if (any(tolower(kept) == "unknown"))
    return (list(param = NULL, message = "A source is called 'Unknown', the name of the source that is not known in the result. Rename that value in the metadata, or leave it out of the sources"))
  NULL
}


#' What must change before whole subjects can be permuted
#' (`permanova(plots = )`): a variable that changes within them is not one of
#' the subjects, and the test would answer another question (mieco runs it,
#' and gives a p-value that means nothing).
#' @return A need, as `sources_need()`'s, or `NULL`.
#' @noRd
plots_need <- function (step, args, metadata) {
  if (!"plots" %in% names(step[['fixed']])) return (NULL)
  subject <- if (is_scalar_character(args[['plots']]))  metadata[[args[['plots']]]]
  x       <- if (is_scalar_character(args[['groups']])) metadata[[args[['groups']]]]
  # Never without the subjects: samples permuted freely find differences
  # between groups of subjects that are not there.
  if (is.null(subject)) return (list(param = NULL, message = "The test exchanges whole subjects, and none are named. Choose the column of the subjects"))
  if (is.null(x)) return (NULL)
  has <- !is.na(x) & !is.na(subject)
  n   <- vapply(split(as.character(x[has]), as.character(subject[has])), function (v) length(unique(v)), 0L)
  if (!any(n > 1)) return (NULL)
  list(param = "groups", message = sprintf(
    "The test exchanges whole subjects, and '%s' changes within %d of the %d subjects: it can only test what is the same in all of a subject's samples. Choose a variable of the subjects, such as their treatment",
    args[['groups']], sum(n > 1), length(n) ))
}
