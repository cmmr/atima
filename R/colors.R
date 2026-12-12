#______________________________________________________________________________
# A color for each group of a categorical metadata field, kept with the
# project, so that every figure colors the same group the same way.
#
# Where they are kept: in the project's stored BIOM files themselves, as one
# attribute of the HDF5 file's root, `atima-colors`, holding JSON:
# `{"<field>": {"<group>": "#RRGGBB", ...}, ...}`. rbiom and other BIOM
# readers ignore an attribute they do not know. So the colors go wherever
# the files go: into a saved project and every copy of it, through a reload
# and through rarefying, and into a downloaded HDF5 BIOM file, from which a
# new project uploaded to atima takes them again. A project that cannot be
# stored as HDF5 (`hdf5_problem()`) cannot keep colors, as it cannot keep
# an order of levels.
#
# The colors are keyed by the group's name, never by its position, so that
# putting a field's levels in another order (`work_level_order()`) leaves
# each group its color. A field keeps its colors when it is made numeric
# and categorical again, and when the metadata is replaced; colors for
# groups a field no longer has are kept but never used.
#
# A figure colored by a field that has colors of its own is given them,
# each group the field has its own color or else the default palette's
# (`plot_group_colors()`), unless the page's own "Colors" are set. The
# default palette is mieco's (`default_group_colors()`), which the Sample
# metadata page and the Colors dialog start from too.
# Validation (`check_group_colors()`) runs in the main process; the rest
# runs in a worker.
#______________________________________________________________________________


# The name of the HDF5 attribute.
colors_attr <- "atima-colors"

# The most groups that one call may give a color, and that one field keeps.
colors_max_n <- 1000L


#______________________________________________________________________________
#' The colors of `k` groups that have none of their own, as mieco's plots
#' give them: the Okabe-Ito palette, which stays distinct for most kinds of
#' color blindness, yellow and black last, for up to 8 groups; for 9 or
#' more (no palette of so many is distinct to everyone), `hcl.colors()`'s
#' "Dark 3", even hues at one lightness.
#' @noRd
default_group_colors <- function (k) {
  okabe_ito <- c("#E69F00", "#56B4E9", "#009E73", "#0072B2", "#D55E00", "#CC79A7", "#F0E442", "#000000")
  if (k <= length(okabe_ito)) return (okabe_ito[seq_len(k)])
  grDevices::hcl.colors(k, "Dark 3")
}


#' The colors to give a figure colored by a field's groups: each group its
#' own color, or else the default palette's color at its place among the
#' field's groups, so that a group keeps its color whichever others have
#' one. `NULL` when none of the groups has a color of its own.
#' @param colors  The project's colors (`read_colors()`).
#' @param values  The field's values, as the figure has them.
#' @noRd
plot_group_colors <- function (colors, field, values) {
  own <- field_colors(colors, field, values)
  if (is.null(own)) return (NULL)
  levels <- if (is.factor(values)) levels(values)[levels(values) %in% values] else sort(unique(as.character(values[!is.na(values)])))
  out    <- stats::setNames(default_group_colors(length(levels)), levels)
  out[names(own)] <- own
  out
}


#______________________________________________________________________________
#' A color as atima stores it: `"#RRGGBB"` in capitals, or `"#RRGGBBAA"`
#' when it is not opaque. Accepted are hex codes of 3, 6 or 8 digits and
#' R's color names (`grDevices::colors()`), in any case and with or
#' without spaces, as R reads them (`"Dark Red"` is `"darkred"`). Numbers,
#' which R would read as positions in its palette, and `"transparent"` are
#' not.
#' @param x  A character vector.
#' @return A character vector as long as `x`: `NA` where a value is not a
#'         color.
#' @noRd
as_hex_color <- function (x) {
  vapply(x, FUN.VALUE = character(1), USE.NAMES = FALSE, function (col) {

    if (!is_scalar_character(col) || is.na(col) || nchar(col) > 40L) return (NA_character_)

    hex  <- grepl("^#([0-9A-Fa-f]{3}|[0-9A-Fa-f]{6}|[0-9A-Fa-f]{8})$", col)
    name <- tolower(gsub(" ", "", col, fixed = TRUE)) %in% colors()
    if (!hex && !name) return (NA_character_)

    rgba <- col2rgb(col, alpha = TRUE)[, 1]
    paste0(
      sprintf("#%02X%02X%02X", rgba[[1]], rgba[[2]], rgba[[3]]),
      if (rgba[[4]] < 255) sprintf("%02X", rgba[[4]]) )
  })
}


#______________________________________________________________________________
#' Check the colors a request gives the groups of a field.
#'
#' @param x  A JSON object of group name to color: a named list of strings
#'           or a named character vector. Empty is allowed.
#' @return A named character vector of colors as `as_hex_color()` writes
#'         them, in the order given.
#' @noRd
check_group_colors <- function (x) {

  if (is.null(x) || length(x) == 0) return (stats::setNames(character(0), character(0)))

  if (is.list(x) && !is.data.frame(x)) {
    if (!all(vapply(x, function (v) is.character(v) && length(v) == 1 && !is.na(v), logical(1))))
      stop("must give each group one color, as a string")
    x <- unlist(x)
  }

  groups <- names(x)

  if (!is.character(x) || is.null(groups) || anyNA(groups))
    stop("must name the group of each color")
  if (!all(nzchar(groups)))
    stop("has a color for a group with no name, which cannot be given one")
  if (anyDuplicated(groups))
    stop("names the group '", log_truncate(groups[duplicated(groups)][[1]], 60L), "' twice")
  if (any(nchar(groups) > 500L))
    stop("has a group name longer than 500 characters")
  if (length(x) > colors_max_n)
    stop("must have at most ", colors_max_n, " colors")

  hex <- as_hex_color(unname(x))

  if (anyNA(hex)) {
    i <- which(is.na(hex))[[1]]
    stop(sprintf(
      "has '%s' for '%s', which is neither a hex code (\"#1B9E77\") nor one of R's color names (\"steelblue\")",
      log_truncate(x[[i]], 40L), log_truncate(groups[[i]], 60L) ))
  }

  stats::setNames(hex, groups)
}


#______________________________________________________________________________
#' Is a file HDF5? (Its first eight bytes are HDF5's signature.)
#' @noRd
is_hdf5_file <- function (path) {
  if (!is_scalar_character(path) || !file.exists(path)) return (FALSE)
  sig <- tryCatch(readBin(path, "raw", 8L), error = function (e) raw(0))
  identical(sig, as.raw(c(0x89, 0x48, 0x44, 0x46, 0x0d, 0x0a, 0x1a, 0x0a)))
}


#______________________________________________________________________________
#' The group colors kept in a BIOM file.
#'
#' The file may have come from anywhere (an upload), so what is read is
#' checked as a request would be, and whatever is not a field's colors by
#' that check is left out.
#'
#' @param path  A BIOM file. A JSON or text file has none.
#' @return A named list, one entry per field, each a named character vector
#'         of colors (group name to `"#RRGGBB"`). Empty if there are none.
#' @noRd
read_colors <- function (path) {

  if (!is_hdf5_file(path)) return (list())

  json <- tryCatch(
    expr  = if (colors_attr %in% h5_attr_names(path, "/")) h5_read(path, "/", attr = colors_attr),
    error = function (e) NULL )
  if (!is_scalar_character(json) || is.na(json)) return (list())

  x <- tryCatch(fromJSON(json, simplifyVector = FALSE), error = function (e) NULL)
  if (!is.list(x) || is.null(names(x))) return (list())

  x <- x[nzchar(names(x)) & !duplicated(names(x))]
  # The gradients of numeric fields, by field (`gradients_key`), are kept
  # with the colors: a gradient's id each.
  grads <- check_field_gradients(x[[gradients_key]])
  # The symbols of a categorical field's groups (`symbols_key`), by field.
  syms  <- lapply(x[[symbols_key]] %||% list(), function (s) tryCatch(check_group_symbols(s), error = function (e) NULL))
  syms  <- Filter(length, syms[nzchar(names(syms))])
  x <- x[setdiff(names(x), c(gradients_key, symbols_key))]
  x <- lapply(x, function (cols) tryCatch(check_group_colors(cols), error = function (e) NULL))
  x <- Filter(length, x)
  if (length(grads) > 0) x[[gradients_key]] <- grads
  if (length(syms) > 0) x[[symbols_key]] <- syms
  x
}


# Where the colors keep the symbols of categorical fields' groups.
symbols_key <- ".symbols"

# The symbols a group can be drawn with: R's plotting symbols (`pch`),
# those of one colour (0 to 18), as the palette dialog draws them.
symbols_allowed <- 0:18


#' A field's symbols as kept: group name to a plotting symbol (`pch`).
#' @noRd
check_group_symbols <- function (x) {
  if (is.null(x) || length(x) == 0) return (stats::setNames(integer(0), character(0)))
  if (is.list(x)) {
    if (!all(vapply(x, function (v) is.numeric(v) && length(v) == 1 && !is.na(v), logical(1))))
      stop("must give each group one symbol, as a number")
    x <- unlist(x)
  }
  groups <- names(x)
  if (!is.numeric(x) || is.null(groups) || anyNA(groups) || !all(nzchar(groups))) stop("must name the group of each symbol")
  if (anyDuplicated(groups)) stop("names a group twice")
  if (length(x) > colors_max_n) stop("must have at most ", colors_max_n, " symbols")
  if (!all(x %in% symbols_allowed)) stop("has a symbol that is not one of 0 to 18")
  stats::setNames(as.integer(x), groups)
}


#' A field's symbols of the project's, by group, or NULL.
#' @noRd
field_symbols <- function (colors, field) {
  s <- colors[[symbols_key]][[field]]
  if (length(s) > 0) s
}


# The symbols the groups are drawn with when they have none of their own,
# in order: filled circle, triangle, square and diamond, then open ones.
default_group_symbols <- function (n) rep_len(c(16L, 17L, 15L, 18L, 1L, 2L, 0L, 5L, 6L, 3L, 4L, 8L), n)


#' The symbols of a field's groups as a plot takes them: one for each of
#' its levels, in their order (mieco reads them by position), named for
#' the reader; the given ones (`own`, by group) over the defaults.
#' @noRd
plot_group_symbols <- function (own, values) {
  levels <- if (is.factor(values)) levels(values) else sort(unique(as.character(values[!is.na(values)])))
  out <- stats::setNames(default_group_symbols(length(levels)), levels)
  hit <- intersect(names(own), levels)
  out[hit] <- as.integer(own[hit])
  out
}


# Where the colors keep the gradients of numeric fields: no field's name,
# which cannot start with a dot.
gradients_key <- ".gradients"


#' The gradients of numeric fields as kept: a named character vector of
#' gradient ids (mieco's `list_gradients()`), the bad ones left out.
#' @noRd
check_field_gradients <- function (x) {
  if (is.null(x) || length(x) == 0 || is.null(names(x))) return (character(0))
  x <- unlist(lapply(x, function (v) if (is_scalar_character(v)) v else NA_character_))
  x[!is.na(x) & grepl("^[a-z0-9_]{1,40}$", x) & nzchar(names(x))]
}


#' A numeric field's gradient, as kept (`read_colors()`), or NULL.
#' @noRd
field_gradient <- function (colors, field) {
  g <- colors[[gradients_key]][field]
  if (length(g) == 1 && !is.na(g)) unname(g) else NULL
}


#______________________________________________________________________________
#' Write group colors into an HDF5 BIOM file, as `read_colors()` reads
#' them. Nothing is written into a file that is not HDF5, or when there are
#' no colors.
#' @param colors  As from `read_colors()`.
#' @return `TRUE` if they were written.
#' @noRd
write_colors <- function (path, colors) {

  colors <- Filter(length, colors)
  if (length(colors) == 0 || !is_hdf5_file(path)) return (invisible(FALSE))

  # Each field's colors by group; the symbols by field, then by group.
  out  <- lapply(colors, function (cols) as.list(cols))
  if (!is.null(colors[[symbols_key]])) out[[symbols_key]] <- lapply(colors[[symbols_key]], as.list)
  json <- as.character(toJSON(out, auto_unbox = TRUE))
  h5_write(I(enc2utf8(json)), path, name = "/", attr = colors_attr)

  invisible(TRUE)
}


#______________________________________________________________________________
#' The colors of a field's groups that are among its values.
#'
#' @param colors  As from `read_colors()`.
#' @param field   The field's name.
#' @param values  The field's values: a factor (its levels in use, in their
#'                order) or a character vector (its values, sorted).
#' @return A named character vector in the order of the field's levels, or
#'         `NULL` when the field is not categorical or none of its groups
#'         has a color.
#' @noRd
field_colors <- function (colors, field, values) {

  if (!is_scalar_character(field) || is.na(field)) return (NULL)

  cols <- colors[[field]]
  if (length(cols) == 0 || is.null(values) || is.numeric(values)) return (NULL)

  levels <- if (is.factor(values)) levels(values)[levels(values) %in% values] else sort(unique(as.character(values)))
  cols   <- cols[intersect(levels, names(cols))]

  if (length(cols) == 0) NULL else cols
}


#______________________________________________________________________________
#' The palettes a field's groups can be given (the palette dialog): R's own
#' (`grDevices::palette.colors()`), Okabe-Ito first, as mieco's default is.
#' @return A list of `list(id, name, colors)`.
#' @noRd
discrete_palettes <- function () {
  schema_once("discrete_palettes", {
    ids <- intersect(c("Okabe-Ito", "Tableau 10", "Set 2", "Dark 2", "Set 1", "Paired", "Set 3", "Pastel 1", "Accent",
                       "R4", "Classic Tableau", "Alphabet", "Polychrome 36"), grDevices::palette.pals())
    lapply(ids, function (id) list(
      id     = unbox(id),
      name   = unbox(id),
      colors = toupper(substr(unname(grDevices::palette.colors(palette = id)), 1, 7)) ))
  })
}


#' The gradients a numeric field can be given: mieco's, as its heat maps
#' offer them (`from = "gradients"`); none with a mieco that has none.
#' @return A list of `list(id, name, kind, colors)`.
#' @noRd
gradient_choices <- function () {
  schema_once("gradient_choices", {
    p <- Find(function (p) identical(p[['name']], "colors") && identical(p[['from']], "gradients"),
              tryCatch(mieco_entry("plot_abundance")[['params']], error = function (e) list()))
    lapply(Filter(function (ch) is.list(ch) && is_scalar_character(ch[['id']]), p[['choices']] %||% list()), function (ch)
      list(id = unbox(ch[['id']]), name = unbox(ch[['name']] %||% ch[['id']]), kind = unbox(ch[['kind']] %||% "sequential"),
           colors = as.character(unlist(ch[['colors']]))) )
  })
}
