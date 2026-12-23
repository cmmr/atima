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
# A sample without a value in the column is left out by a list of values
# or a range to keep, and kept by an inverted one, which leaves out only
# the samples it selects, as `rbiom::subset_samples()`'s `drop` does. The
# worker, the dialog's count and the R code call `subset_samples()` with
# the same conditions (`prep_keep_drop()`, `prepare_samples()`); the words
# (`prep_condition_words()`) read them too.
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


#' The conditions as `rbiom::subset_samples()` takes them, with the
#' control samples left out: `list(keep, drop)`, each a list by column
#' (`NULL` for none). A condition keeps its values or range; inverted, it
#' drops them (a sample without a value is not dropped). The R code calls
#' it so (`R/code.R`), and so does the worker (`prepare_samples()`).
#' @param control  The control role (`list(column, levels)`), or `NULL`
#'                 when the controls are kept.
#' @noRd
prep_keep_drop <- function (samples, control = NULL) {
  keep <- list(); drop <- list()
  for (col in names(samples)) {
    cond <- prep_condition(samples[[col]])
    what <- if (identical(cond[['kind']], "range")) c(if (!is.null(cond[['min']])) list(min = cond[['min']]), if (!is.null(cond[['max']])) list(max = cond[['max']]))
            else cond[['values']]
    if (cond[['invert']]) drop[col] <- list(what) else keep[col] <- list(what)
  }
  if (!is.null(control)) {
    col <- as.character(control[['column']])
    drop[col] <- list(unique(c(if (is.character(drop[[col]])) drop[[col]], as.character(unlist(control[['levels']])))))
  }
  list(keep = if (length(keep) > 0) keep, drop = if (length(drop) > 0) drop)
}


#' The samples a page is about, where that is what some roles name (the
#' sources and the sinks of source tracking): by column, the values that
#' any of the roles names. `NULL`, for every sample, unless all of the roles
#' are set: with the sources alone, every other sample is a sink.
#' @param roles  From `prep_instead(only = )`.
#' @noRd
prep_only <- function (roles, state) {
  if (length(roles) == 0) return (NULL)
  out <- list()
  for (r in roles) {
    value <- state[['roles']][[r]]
    if (length(value) == 0) return (NULL)
    col        <- as.character(value[['column']])
    out[[col]] <- unique(c(out[[col]], as.character(unlist(value[['levels']]))))
  }
  out
}


#' The samples of `prep_only()` as `rbiom::subset_samples()`'s expression:
#' `Env %in% c("Soil", "Skin") | Kind %in% "Sink"`.
#' @noRd
prep_only_call <- function (only) {
  Reduce(function (a, b) call("|", a, b), lapply(names(only), function (col) call("%in%", as.name(col), only[[col]])))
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
