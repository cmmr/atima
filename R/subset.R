#______________________________________________________________________________
# A filter of samples by their metadata, as the AI apps' tool that copies
# part of a project gives it (`copy_project`), and keeping only those
# samples in an rbiom object. (A page's preparation keeps samples by the
# values of categorical columns; see `R/project-state.R`.)
#______________________________________________________________________________


#______________________________________________________________________________
#' Check a sample filter against a project.
#'
#' @param args     `list(cat = list(<field> = <values>), num = list(<field>
#'                 = c(lowest, highest)))`.
#' @param summary  The project's summary, or `NULL` to check the shape only.
#' @return `list(cat, num)` with only the parts that were given.
#' @noRd
check_subset_args <- function (args, summary = NULL) {

  if (is.null(args) || (is.list(args) && length(args) == 0)) return (list())

  if (!is.list(args) || is.data.frame(args) || is.null(names(args)) || anyDuplicated(names(args)) || !all(names(args) %in% c("cat", "num")))
    stop("must have only the parts 'cat' and 'num'")

  fields <- NULL
  if (!is.null(summary)) {
    fields        <- summary[['fields']]
    names(fields) <- vapply(fields, function (f) as.character(f[['name']]), character(1))
  }

  clean <- list()

  for (part in names(args)) {

    values <- args[[part]]
    if (is.null(values) || (is.list(values) && length(values) == 0)) next

    if (!is.list(values) || is.data.frame(values) || is.null(names(values)) || !all(nzchar(names(values))) || anyDuplicated(names(values)))
      stop("must name a metadata field for each filter")

    if (length(values) > 200L)
      stop("has too many filters")

    for (field in names(values)) {

      value <- values[[field]]
      shown <- log_truncate(field, 60L)

      if (!is.null(fields)) {
        if (!field %in% names(fields))
          stop("names a metadata field, '", shown, "', that this project does not have")
        kind <- as.character(fields[[field]][['class']])
        if (part == "cat" && kind != "categorical") stop("filters '", shown, "' by value, but it is numeric")
        if (part == "num" && kind != "numeric")     stop("filters '", shown, "' by range, but it is not numeric")
      }

      if (part == "cat") {

        if (is.list(value) && all(vapply(value, is_scalar_character, logical(1)))) value <- unlist(value)

        if (!is.character(value) || length(value) == 0 || length(value) > 5000L || anyNA(value) || anyDuplicated(value))
          stop("has unusable values for '", shown, "'")

        if (!is.null(fields) && !all(value %in% as.character(unlist(fields[[field]][['levels']]))))
          stop("has a value for '", shown, "' that is not in the data")

        value <- unname(value)

      } else {

        if (is.list(value) && all(vapply(value, function (v) is.numeric(v) && length(v) == 1, logical(1)))) value <- unlist(value)

        if (!is.numeric(value) || length(value) != 2 || !all(is.finite(value)) || value[[1]] > value[[2]])
          stop("needs a lowest and a highest value for '", shown, "'")

        value <- as.numeric(unname(value))
      }

      clean[[part]][[field]] <- value
    }
  }

  clean
}


#______________________________________________________________________________
#' Keep only the samples whose metadata matches, as the pages keep them
#' (`rbiom::subset_samples()` with conditions as data); a categorical
#' field's values then come in the order given.
#'
#' @param biom         An rbiom object.
#' @param subset_args  `cat`: for each categorical field, the values to
#'                     keep, in the order to show them. `num`: for each
#'                     numeric field, the lowest and highest value to keep.
#' @return The rbiom object with fewer samples. None matching is an error
#'         for the user.
#' @noRd
subset_biom <- function (biom, subset_args) {

  cat_args <- subset_args[['cat']]
  num_args <- subset_args[['num']]
  keep     <- list()

  for (col_name in names(cat_args)) {
    col_values <- cat_args[[col_name]]
    if (!is_one_of(col_name, biom$fields))
      stop_user("Unknown metadata field in subset.")
    if (!is.character(col_values) || length(col_values) == 0 || !is.null(names(col_values)))
      stop_user("Invalid subset values for '", col_name, "'.")
    keep[[col_name]] <- col_values
  }

  for (col_name in names(num_args)) {
    col_range <- num_args[[col_name]]
    if (!is_one_of(col_name, biom$fields))
      stop_user("Unknown metadata field in subset.")
    if (!is.numeric(col_range) || length(col_range) != 2 || anyNA(col_range) || !is.null(names(col_range)))
      stop_user("Invalid subset range for '", col_name, "'.")
    keep[[col_name]] <- list(min = col_range[[1]], max = col_range[[2]])
  }

  if (length(keep) == 0) return (biom)
  biom <- tryCatch(
    expr  = rbiom::subset_samples(biom, keep = keep),
    error = function (e) {
      if (grepl("No samples meet", conditionMessage(e), fixed = TRUE))
        stop_user("No samples match `samples`, so there is nothing to copy.")
      stop(e)
    })

  if (length(cat_args) > 0 && biom$n_samples > 0) {
    md <- biom$metadata
    for (col_name in names(cat_args))
      md[[col_name]] <- factor(as.character(md[[col_name]]), levels = intersect(cat_args[[col_name]], as.character(md[[col_name]])))
    biom$metadata <- md
  }

  biom
}
