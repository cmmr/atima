#______________________________________________________________________________
# The R code that reproduces a page's result (in a worker).
#
# Written from what mieco recorded (each result's `history`: the functions
# it was made with, the arguments given to each, and the names of the data
# arguments it left out), not from what atima asked for: so the code names
# the method functions that ran (`bray()`, `pcoa()`), not the wrappers that
# chose them. atima writes the lines mieco never saw: reading the file, and
# keeping some of the samples.
#______________________________________________________________________________


#' The R code of a page's result.
#'
#' @param file     The BIOM file's address, for `rbiom::read_biom()`.
#' @param prep     The preparation used.
#' @param state    The project's state in force.
#' @param retyped  The columns whose class the state changed, by column
#'                 (`"categorical"` or `"numeric"`).
#' @param prepared The prepared table's history (`attr(, ".mieco")$history`
#'                 of the counts), which is the start of every step's.
#' @param steps    For each step that ran, in order, by name:
#'                 `list(result, input)`, where `input` is the name of the
#'                 step it took its first argument from, or `NULL` for the
#'                 prepared table.
#' @param plot     `list(fn, step, args)`: the plot drawn.
#' @return A string.
#' @noRd
page_code <- function (file, prep, state, retyped, prepared, steps, plot) {

  lines <- c(
    "library(mieco)",
    "",
    sprintf("biom     <- rbiom::read_biom(%s)", r_literal(file)),
    "counts   <- Matrix::t(biom$counts)  # samples in rows",
    "metadata <- as.data.frame(biom$metadata)",
    "rownames(metadata) <- metadata$.sample",
    "metadata$.sample <- NULL",
    "tree     <- biom$tree" )

  # Columns the user chose to ignore, which a step that reads every column
  # (`envfit()`) must not see either.
  for (col in names(Filter(function (k) identical(k, "ignore"), state[['columns']] %||% list())))
    lines <- c(lines, sprintf("metadata[[%s]] <- NULL", r_literal(col)))

  # Column classes the user changed from the file's.
  for (col in names(retyped))
    lines <- c(lines, sprintf(
      "metadata[[%s]] <- %s(metadata[[%s]])", r_literal(col),
      if (identical(retyped[[col]], "numeric")) "as.numeric" else "factor", r_literal(col) ))

  # Samples kept.
  keep <- character(0)
  for (col in names(prep[['samples']]))
    keep <- c(keep, sprintf("metadata[[%s]] %%in%% %s", r_literal(col), r_literal(prep[['samples']][[col]])))
  control <- state[['roles']][['control']]
  if (!is.null(control) && identical(prep[['controls']], "keep"))
    lines <- c(lines, sprintf(
      "metadata[[%s]] <- metadata[[%s]] %%in%% %s", r_literal(flag_column("control")),
      r_literal(control[['column']]), r_literal(control[['levels']]) ))
  else if (!is.null(control))
    keep <- c(keep, sprintf("!metadata[[%s]] %%in%% %s", r_literal(control[['column']]), r_literal(control[['levels']])))
  if (length(keep) > 0)
    lines <- c(lines, "",
      sprintf("keep     <- %s", paste(keep, collapse = " & ")),
      "keep     <- rownames(metadata)[!is.na(keep) & keep]",
      "counts   <- counts[keep, , drop = FALSE]",
      "metadata <- droplevels(metadata[keep, , drop = FALSE])" )

  # Features none of the samples kept has any of, left out before mieco's
  # first step as atima does (`prepare_table()`).
  lines <- c(lines, "", "counts   <- counts[, Matrix::colSums(counts) > 0, drop = FALSE]")

  # The preparation mieco did (rolling up to a rank, rarefying).
  if (!is.null(prep[['rank']]))
    lines <- c(lines,
      sprintf("taxa     <- as.character(biom$taxonomy[[%s]][match(colnames(counts), biom$taxonomy$.otu)])", r_literal(prep[['rank']])),
      sprintf("taxa[is.na(taxa) | taxa == ''] <- %s", r_literal(feature_unclassified)) )

  prep_lines <- history_lines(prepared, "counts", "counts", taxa = !is.null(prep[['rank']]))
  if (length(prep_lines) > 0) {
    lines <- c(lines, prep_lines)
    lines <- c(lines, "metadata <- droplevels(metadata[rownames(counts), , drop = FALSE])")
  }

  # The steps.
  if (length(steps) > 0) lines <- c(lines, "")
  for (name in names(steps)) {
    s     <- steps[[name]]
    input <- s[['input']]
    start <- if (is.null(input)) prepared else attr(steps[[input]][['result']], ".mieco")[['history']]
    own   <- history_tail(attr(s[['result']], ".mieco")[['history']], start)
    lines <- c(lines, history_lines(own, input %||% "counts", name))
  }

  # The figure. An argument that names a column of a plot that does not
  # take the metadata is given the column's values.
  args <- plot[['args']]
  for (arg in plot[['columns']]) args[[arg]] <- structure(sprintf("metadata[[%s]]", r_literal(args[[arg]])), class = "r_code")
  lines <- c(lines, "", call_line(plot[['fn']], plot[['step']], args, data = plot[['data']]))

  paste(lines, collapse = "\n")
}


#' The entries of a history after those of the history it started from.
#' @noRd
history_tail <- function (history, start) {
  n <- length(start)
  if (n > 0 && length(history) >= n && identical(lapply(history[seq_len(n)], `[[`, "fn"), lapply(start, `[[`, "fn")))
    return (history[-seq_len(n)])
  utils::tail(history, 1)
}


#' Lines of code for history entries: the first takes `input` as its
#' first argument, each next one the one before; the last is assigned to
#' `output`.
#' @param taxa  Pass `taxa` to `count_rollup()`'s `feature_groups`.
#' @noRd
history_lines <- function (entries, input, output, taxa = FALSE) {
  out <- character(0)
  for (i in seq_along(entries)) {
    e   <- entries[[i]]
    to  <- if (i == length(entries)) output else paste0(output, "_", i)
    out <- c(out, sprintf("%s <- %s", format(to, width = 8), history_call(e, input, taxa)))
    input <- to
  }
  out
}


#' One history entry as a call.
#' @noRd
history_call <- function (entry, input, taxa = FALSE) {

  args    <- entry[['args']] %||% list()
  omitted <- as.character(unlist(entry[['omitted']]))
  extra   <- character(0)

  # The prepared table given beside another input (`enterotype(dist,
  # counts = )`): mieco records it under `inputs`, with its own history, or
  # as omitted.
  first <- tryCatch(names(formals(getExportedValue("mieco", entry[['fn']])))[[1]], error = function (e) "counts")
  if (!identical(first, "counts") && "counts" %in% c(names(entry[['inputs']]), omitted))
    extra <- c(extra, "counts = counts")

  if ("data" %in% omitted)    extra <- c(extra, "data = metadata")
  if ("tree" %in% omitted)    extra <- c(extra, "tree = tree")
  if (identical(entry[['fn']], "count_rollup") && taxa && !"feature_groups" %in% names(args))
    extra <- c(extra, "feature_groups = taxa")

  call_text(entry[['fn']], input, args, extra)
}


#' A call of a plot function.
#' @param data  Does the plot take the metadata?
#' @noRd
call_line <- function (fn, input, args, data = FALSE) {
  call_text(fn, input, args, if (isTRUE(data)) "data = metadata")
}


#' `fn(input, a = 1, b = "x", ...)`, wrapped at 80 characters.
#' @noRd
call_text <- function (fn, input, args, extra = character(0)) {

  parts <- c(input, vapply(names(args), function (n) paste(n, "=", r_literal(args[[n]])), character(1)), extra)
  one   <- sprintf("%s(%s)", fn, paste(parts, collapse = ", "))
  if (nchar(one) <= 70) return (one)

  indent <- strrep(" ", nchar(fn) + 12)
  sprintf("%s(%s)", fn, paste(parts, collapse = paste0(",\n", indent)))
}


#' A value as R code.
#' @noRd
r_literal <- function (x) {
  if (is.null(x)) return ("NULL")
  if (inherits(x, "r_code")) return (unclass(x))
  if (is.list(x)) {
    inner <- vapply(seq_along(x), function (i) {
      n <- names(x)[i]
      paste0(if (!is.null(n) && nzchar(n)) paste0(n, " = "), r_literal(x[[i]]))
    }, character(1))
    return (sprintf("list(%s)", paste(inner, collapse = ", ")))
  }
  text <- paste(deparse(unname(x), width.cutoff = 500L, control = c("keepNA", "niceNames")), collapse = "")
  if (is.integer(x) && length(x) == 1 && !is.na(x)) text <- sub("L$", "", text)
  text
}
