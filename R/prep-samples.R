#______________________________________________________________________________
# The samples a preparation keeps, by their metadata (REVAMP.md, "Project
# state"): conditions on columns, all of which a sample must meet.
#
# A condition is kept in the preparation's `samples`, by column, in one of
# three shapes:
#
#  * the values of a categorical column to keep: a list of them (the shape
#    every stored preparation and bookmark had before conditions could be
#    inverted or numeric, and still the shape of this kind);
#  * `list(values, invert = TRUE)`: the samples without those values;
#  * `list(min, max, invert)`: a numeric column's range, its ends included
#    (either end may be left out); inverted, the samples outside it.
#
# A sample without a value in the column is left out by a range, inverted
# or not, and by a list of values to keep; an inverted list keeps it, as
# the R code's `!x %in% values` does. The worker (`kept_samples()`), the
# R code (`prep_condition_r()`) and the words (`prep_condition_words()`)
# read the same conditions.
#______________________________________________________________________________


#' One condition, read from any of its stored shapes.
#' @return `list(kind = "levels", values, invert)` or `list(kind = "range",
#'         min, max, invert)`.
#' @noRd
prep_condition <- function (x) {
  named <- is.list(x) && !is.null(names(x)) && all(nzchar(names(x)))
  if (named && any(c("min", "max") %in% names(x)))
    return (list(kind = "range", min = prep_bound(x[['min']]), max = prep_bound(x[['max']]), invert = isTRUE(x[['invert']])))
  if (named && "values" %in% names(x))
    return (list(kind = "levels", values = as.character(unlist(x[['values']])), invert = isTRUE(x[['invert']])))
  list(kind = "levels", values = as.character(unlist(x)), invert = FALSE)
}

prep_bound <- function (v) if (is.null(v) || length(v) == 0 || (length(v) == 1 && is.na(v))) NULL else as.numeric(unlist(v))[[1]]


#' A condition in the shape it is stored in: the values to keep as a list,
#' as before conditions could be anything else.
#' @noRd
prep_condition_stored <- function (cond) {
  if (identical(cond[['kind']], "range"))
    return (c(list(min = cond[['min']], max = cond[['max']]), if (isTRUE(cond[['invert']])) list(invert = TRUE)))
  if (isTRUE(cond[['invert']])) return (list(values = unique(cond[['values']]), invert = TRUE))
  unique(cond[['values']])
}


#' A condition for JSON: values stay a list, single values are unboxed.
#' @noRd
prep_condition_json <- function (x) {
  cond <- prep_condition(x)
  if (identical(cond[['kind']], "range"))
    return (c(list(min = if (!is.null(cond[['min']])) unbox(cond[['min']]), max = if (!is.null(cond[['max']])) unbox(cond[['max']])),
              if (cond[['invert']]) list(invert = unbox(TRUE))))
  if (cond[['invert']]) return (list(values = as.character(cond[['values']]), invert = unbox(TRUE)))
  as.character(cond[['values']])
}


#' Check one condition against the project's column.
#' @param field  The column's field of the summary.
#' @param shown  A function that shortens a name for a message.
#' @return The condition as stored (`prep_condition_stored()`).
#' @noRd
check_prep_condition <- function (col, x, field, shown = identity) {

  if (is.null(field)) stop("keeps samples by a column, '", shown(col), "', that this project does not have")
  class <- as.character(field[['class']])
  named <- is.list(x) && !is.null(names(x))
  if (named && length(setdiff(names(x), c("values", "min", "max", "invert"))) > 0)
    stop("keeps samples by '", shown(col), "' in a way it does not know")
  if (named && !is.null(x[['invert']]) && !(is.logical(x[['invert']]) && length(x[['invert']]) == 1 && !is.na(x[['invert']])))
    stop("inverts the samples kept by '", shown(col), "' with something that is not true or false")
  if (named) for (end in intersect(c("min", "max"), names(x))) {
    v <- unlist(x[[end]])
    if (!is.null(v) && !(is.numeric(v) && length(v) == 1 && is.finite(v)))
      stop("keeps samples by a range of '", shown(col), "' whose ", end, " is not a number")
  }
  cond <- prep_condition(x)

  if (identical(cond[['kind']], "range")) {
    if (!identical(class, "numeric")) stop("keeps samples by a range of '", shown(col), "', which is not a numeric column")
    if (is.null(cond[['min']]) && is.null(cond[['max']])) stop("keeps samples by a range of '", shown(col), "' with no ends")
    if (!is.null(cond[['min']]) && !is.null(cond[['max']]) && cond[['min']] > cond[['max']])
      stop("keeps samples by a range of '", shown(col), "' whose min is above its max")
    return (prep_condition_stored(cond))
  }

  if (!identical(class, "categorical"))
    stop("keeps samples by a column, '", shown(col), "', that is not a categorical column of this project")
  if (length(cond[['values']]) == 0) stop("keeps no values of '", shown(col), "'")
  unknown <- setdiff(cond[['values']], as.character(unlist(field[['levels']])))
  if (length(unknown) > 0) stop("keeps a value, '", shown(unknown[[1]]), "', that '", shown(col), "' does not have")
  prep_condition_stored(cond)
}


#' Which samples meet every condition.
#' @param metadata  The metadata, with the column classes the state sets.
#' @return A logical vector, by row.
#' @noRd
prep_keep <- function (metadata, samples) {
  keep <- rep(TRUE, nrow(metadata))
  for (col in names(samples)) {
    cond <- prep_condition(samples[[col]])
    x    <- metadata[[col]]
    k    <- if (identical(cond[['kind']], "range")) {
      v <- suppressWarnings(as.numeric(as.character(x)))
      (if (is.null(cond[['min']])) TRUE else v >= cond[['min']]) & (if (is.null(cond[['max']])) TRUE else v <= cond[['max']])
    } else {
      as.character(x) %in% cond[['values']]
    }
    if (cond[['invert']]) k <- !k
    keep <- keep & !is.na(k) & k
  }
  keep
}


#' A condition as R code, over `metadata` (`R/code.R`): `NA` where a sample
#' has no value in a range's column, which the code leaves out.
#' @noRd
prep_condition_r <- function (col, x) {
  cond <- prep_condition(x)
  ref  <- sprintf("metadata[[%s]]", r_literal(col))
  if (identical(cond[['kind']], "range")) {
    parts <- c(if (!is.null(cond[['min']])) sprintf("%s >= %s", ref, r_literal(cond[['min']])),
               if (!is.null(cond[['max']])) sprintf("%s <= %s", ref, r_literal(cond[['max']])))
    expr  <- paste(parts, collapse = " & ")
    return (if (cond[['invert']]) sprintf("!(%s)", expr) else if (length(parts) > 1) sprintf("(%s)", expr) else expr)
  }
  sprintf("%s%s %%in%% %s", if (cond[['invert']]) "!" else "", ref, r_literal(cond[['values']]))
}


#' A number as the conditions write it: as it is, with no exponent.
#' @noRd
prep_bound_text <- function (v) format(v, scientific = FALSE, trim = TRUE, drop0trailing = TRUE, digits = 15)


#' A condition in a few words, for the preparation's line and facts:
#' "stool or saliva", "not stool", "Age 20 to 40", "Age not 20 to 40",
#' "Age at least 20".
#' @param many  Say "3 values of Body Site" for more than two values.
#' @noRd
prep_condition_short <- function (col, x, many = TRUE) {
  cond <- prep_condition(x)
  if (identical(cond[['kind']], "range")) {
    lo <- cond[['min']]; hi <- cond[['max']]
    span <- if (!is.null(lo) && !is.null(hi)) sprintf("%s to %s", prep_bound_text(lo), prep_bound_text(hi))
            else if (!is.null(lo)) sprintf("at least %s", prep_bound_text(lo))
            else sprintf("at most %s", prep_bound_text(hi))
    return (sprintf("%s %s%s", col, if (cond[['invert']]) "not " else "", span))
  }
  values <- cond[['values']]
  what   <- if (many && length(values) > 2) sprintf("%i values of %s", length(values), col) else paste(values, collapse = " and ")
  if (cond[['invert']]) paste("not", what) else what
}


#' A condition as a fact, for the preparation box's tooltip: "Body Site is
#' Stool or Saliva", "Body Site is not Stool or Saliva", "Age 20 to 40".
#' @noRd
prep_condition_fact <- function (col, x) {
  cond <- prep_condition(x)
  if (identical(cond[['kind']], "range")) return (prep_condition_short(col, x))
  sprintf("%s is %s%s", col, if (cond[['invert']]) "not " else "", words_or(cond[['values']]))
}


#' A condition in words, for the Methods: "whose Body Site was 'stool' or
#' 'saliva'", "whose Age was between 20 and 40", "whose Body Site was not
#' 'stool'".
#' @noRd
prep_condition_words <- function (col, x) {
  cond <- prep_condition(x)
  if (identical(cond[['kind']], "range")) {
    lo <- cond[['min']]; hi <- cond[['max']]
    span <- if (!is.null(lo) && !is.null(hi)) sprintf("between %s and %s", prep_bound_text(lo), prep_bound_text(hi))
            else if (!is.null(lo)) sprintf("at least %s", prep_bound_text(lo))
            else sprintf("at most %s", prep_bound_text(hi))
    return (sprintf("whose %s was %s%s", col, if (cond[['invert']]) "not " else "", span))
  }
  values <- sprintf("'%s'", cond[['values']])
  if (cond[['invert']]) sprintf("whose %s was not %s", col, paste(values, collapse = " or "))
  else sprintf("whose %s was %s", col, words_or(values))
}
