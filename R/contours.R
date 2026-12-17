#______________________________________________________________________________
# Contours on an ordination: a numeric column of the samples, fitted as a
# smooth surface over the ordination's first two axes (mieco's
# `ord_surface()`, vegan's `ordisurf()`), drawn over its samples
# (`plot_contour(add = TRUE)`). Like the arrows (`R/arrows.R`), they are
# fitted to the finished ordination and do not change it.
#
# The control ("Contours", `contours`) is atima's, on every plot that takes
# the arrows `ord_biplot()` makes, which is the scatter plot of an
# ordination: "none", or one of the project's numeric columns.
#______________________________________________________________________________

contours_params <- "contours"

# The contours' labels, larger than `graphics::contour()`'s 0.6 so that they
# can be read at the figure's size.
contour_labcex <- 0.8


#' atima's control of the contours, in the form `offered_params()` gives;
#' the columns are added for the project (`contours_columns_in()`).
#' @noRd
contours_control <- function () {
  list(contours = list(
    name = "contours", label = "Contours", type = "choice", atima = TRUE,
    desc = "A numeric column fitted as a smooth surface over the ordination (`ord_surface()`), drawn as contours: where in the ordination its values are high or low. They do not change the ordination.",
    tip  = "A numeric column as a smooth surface over the ordination: where its values are high or low.",
    default = "none", choices = contours_choices(), max_n = 1L, tier = "main", order = 41L ))
}


#' The Contours control's choices: none, then the numeric columns.
#' @param columns  The names of the project's numeric columns.
#' @noRd
contours_choices <- function (columns = character(0)) {
  c(list(list(id = "none", name = "None")), lapply(as.character(columns), function (col) list(id = col, name = col)))
}


#' The numeric columns of a project that are not ignored, by the classes in
#' force.
#' @noRd
numeric_columns <- function (summary, state) {
  fields  <- summary_fields(summary)
  classes <- state[['columns']] %||% list()
  names(Filter(Negate(is.null), lapply(stats::setNames(nm = setdiff(names(fields), ".sample")), function (col) {
    class <- as.character(unlist(classes[[col]] %||% fields[[col]][['class']]))
    if (identical(class, "numeric")) col
  })))
}


#' The plots of a page schema, the Contours control's choices the project's
#' numeric columns.
#' @noRd
contours_columns_in <- function (plots, summary, state) {
  cols <- numeric_columns(summary, state)
  for (i in seq_along(plots)) for (j in seq_along(plots[[i]][['params']]))
    if (identical(plots[[i]][['params']][[j]][['name']], "contours"))
      plots[[i]][['params']][[j]][['choices']] <- contours_choices(cols)
  plots
}


#' The contours a checked plot draws: `list(y, labcex)`, the column and the
#' labels' size (in the figure's key, so that a new size draws it again);
#' or NULL for none.
#' @param given  The plot's arguments as sent.
#' @param data   From `check_data()`: the columns and their classes.
#' @noRd
contours_resolve <- function (given, data) {
  y <- given[['contours']] %||% "none"
  if (identical(y, "none")) return (NULL)
  if (!is_scalar_character(y) || !identical(as.character(data[['columns']][[y]][['class']]), "numeric"))
    stop("has contours of a column, '", log_truncate(as.character(y)[1], 40L), "', that is not a numeric column of this project")
  list(y = y, labcex = contour_labcex)
}
