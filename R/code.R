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
#'                 `list(result, inputs, args)`, where `inputs` names, by
#'                 argument, the step each input came from, or `"counts"`
#'                 for the prepared table, and `args` are the arguments
#'                 atima gave it.
#' @param plot     `list(fn, step, args, data, columns)`: the plot drawn;
#'                 `step` is the name of what it draws; `columns` what it
#'                 is given from the project, by argument (`check_plot()`).
#' @param made     The columns made from the project's roles
#'                 (`role_columns()`).
#' @param parts    Did `mieco::object_parts()` take the file apart (it
#'                 refuses a taxonomy without ranks)?
#' @return A string, with attribute `sections`: `list(head, prep, body)`,
#'         the lines that read the file, those that prepare the table
#'         from it, and those of the steps and the figure; a Report's
#'         script (`report_code()`) reads the file once and prepares the
#'         table again only when the next result's preparation differs.
#' @noRd
page_code <- function (file, prep, state, retyped, prepared, steps, plot, made = list(), parts = TRUE) {

  head <- c(
    "library(mieco)",
    "",
    sprintf("biom     <- rbiom::read_biom(%s)", r_literal(file)) )

  # The file's parts: the counts (samples in rows), the metadata (samples
  # as row names), the tree and the taxonomy (`mieco::object_parts()`).
  # A file with no ranks in its taxonomy, which `object_parts()` refuses, is
  # taken apart by hand, the same way (`file_parts()`).
  lines <- if (parts) c(
    "parts    <- object_parts(biom)",
    "metadata <- parts$data",
    "tree     <- parts$tree" )
  else c(
    "parts    <- list(counts = Matrix::t(biom$counts), tree = biom$tree)",
    "metadata <- as.data.frame(biom$metadata)",
    "rownames(metadata) <- metadata$.sample",
    "metadata$.sample <- NULL",
    "tree     <- parts$tree" )

  # Columns the user chose to ignore, which a step that reads every column
  # (`envfit()`) must not see either.
  for (col in names(Filter(function (k) identical(k, "ignore"), state[['columns']] %||% list())))
    lines <- c(lines, sprintf("metadata[[%s]] <- NULL", r_literal(col)))

  # Column classes the user changed from the file's.
  for (col in names(retyped))
    lines <- c(lines, sprintf(
      "metadata[[%s]] <- %s(metadata[[%s]])", r_literal(col),
      if (identical(retyped[[col]], "numeric")) "as.numeric" else "factor", r_literal(col) ))

  # Then the preparation as it ran (`prepare_table()`): the samples kept,
  # and the features none of them has left out (`keep_samples()`); the
  # features summed to a rank; rarefying. mieco's functions match the
  # metadata to the samples by row name, so it is not subset.
  lines <- c(lines, "")
  input <- "parts$counts"
  for (entry in prepared) {
    call <- switch(entry[['fn']],
      keep_samples = keep_samples_call(input, prep, state),
      count_rollup = if (!is.null(prep[['rank']]))
        sprintf("count_rollup(%s, feature_rank(parts$taxonomy, %s, missing = %s))", input, r_literal(prep[['rank']]), r_literal(feature_unclassified)),
      NULL )
    lines <- c(lines, if (!is.null(call)) paste("counts   <-", call) else history_lines(list(entry), input, "counts"))
    input <- "counts"
  }
  if (identical(input, "parts$counts")) lines <- c(lines, "counts   <- parts$counts")
  # mieco matches the metadata to the samples by row name, but not
  # everywhere yet: a group that no sample kept is still a level of its
  # column (`plot_ternary()` counts it), and a value per sample is matched
  # to `data` by position (`moran_i()`'s `x`). Where samples were left out,
  # the metadata is that of the samples kept, as the worker gives it.
  left_out <- length(prep[['samples']]) > 0 || (!is.null(state[['roles']][['control']]) && !identical(prep[['controls']], "keep")) ||
              any(vapply(prepared, function (e) identical(e[['fn']], "rarefy"), logical(1)))
  if (left_out) lines <- c(lines, "metadata <- droplevels(metadata[rownames(counts), , drop = FALSE])")

  prep_part <- lines
  lines     <- character(0)

  # Columns made from the roles (`role_columns()`): a flag of the samples
  # that have one of the role's values, or those values and `NA`.
  for (name in names(made)) {
    m <- made[[name]]
    col <- sprintf("metadata[[%s]]", r_literal(m[['column']]))
    lines <- c(lines, if (identical(m[['made']], "flag"))
      sprintf("metadata[[%s]] <- %s %%in%% %s", r_literal(name), col, r_literal(m[['levels']]))
    else
      sprintf("metadata[[%s]] <- factor(ifelse(%s %%in%% %s, as.character(%s), NA), levels = %s)",
        r_literal(name), col, r_literal(m[['levels']]), col, r_literal(m[['levels']])) )
  }

  # The steps. Each continues the history of one of its inputs (the base),
  # which is its first argument; the others are named.
  if (length(steps) > 0 && length(lines) > 0) lines <- c(lines, "")
  for (name in names(steps)) {
    s       <- steps[[name]]
    history <- attr(s[['result']], ".mieco")[['history']]
    inputs  <- s[['inputs']] %||% list()
    starts  <- lapply(inputs, function (v) if (identical(v, "counts")) prepared else attr(steps[[v]][['result']], ".mieco")[['history']])
    base    <- history_base(history, starts)
    own     <- history_tail(history, if (is.null(base)) list() else starts[[base]])
    others  <- inputs[setdiff(names(inputs), base)]
    extra   <- vapply(names(others), function (arg) paste(arg, "=", others[[arg]]), character(1))
    # An argument atima gave that mieco keeps no value of, since it is not
    # small (`varpart()`'s `sets`, a list): it is written as atima gave it.
    given   <- s[['args']] %||% list()
    unkept  <- if (length(own) > 0) intersect(setdiff(as.character(unlist(own[[length(own)]][['omitted']])), c("counts", "data", "tree", names(inputs))), names(given))
    extra   <- c(extra, vapply(unkept, function (arg) paste(arg, "=", r_literal(given[[arg]])), character(1)))
    lines   <- c(lines, history_lines(own, if (!is.null(base)) inputs[[base]], name, extra = unname(extra)))
  }

  # The figure. An argument given columns of the metadata is given them as
  # the worker does: a data frame of them, or one column's values. One
  # given each feature's group at a rank of the taxonomy is given them as a
  # vector, made first (`mieco::feature_rank()`).
  args   <- plot[['args']]
  # Colors by group keep their groups' names.
  if (is.character(args[['colors']]) && !is.null(names(args[['colors']])))
    args[['colors']] <- structure(r_named(args[['colors']]), class = "r_code")
  extra  <- character(0)
  groups <- character(0)
  for (arg in names(plot[['columns']])) {
    cl   <- plot[['columns']][[arg]]
    if (!is.null(cl[['rank']])) {
      groups <- c(groups, sprintf("%s <- feature_rank(parts$taxonomy, %s, colnames(%s)%s, missing = %s)",
        arg, r_literal(cl[['rank']]), plot[['step']],
        if (!is.null(prep[['rank']])) paste0(", by = ", r_literal(prep[['rank']])) else "", r_literal(feature_unclassified)))
      code <- arg
    }
    else
      code <- if (isTRUE(cl[['frame']])) sprintf("metadata[, %s, drop = FALSE]", r_literal(cl[['of']]))
              else sprintf("metadata[[%s]]", r_literal(cl[['of']]))
    if (arg %in% names(args)) args[[arg]] <- structure(code, class = "r_code")
    else extra <- c(extra, paste(arg, "=", code))
  }
  if (length(groups) > 0) lines <- c(lines, if (length(lines) > 0) "", groups)
  if (length(lines) > 0) lines <- c(lines, "")
  body <- c(lines, call_line(plot[['fn']], plot[['step']], args, data = plot[['data']], extra = extra))

  # The tree, where a call takes it.
  if (!any(grepl("tree = tree", body, fixed = TRUE)) && !any(grepl("tree = tree", prep_part, fixed = TRUE)))
    prep_part <- prep_part[!startsWith(prep_part, "tree     <- ")]

  sections <- list(head = head, prep = prep_part, body = body)
  structure(paste(c(head, prep_part, "", body), collapse = "\n"), sections = sections)
}


#' The call that keeps the samples a preparation keeps, as the worker made
#' it (`prepare_table()`): `keep_samples(<input>, metadata, keep = , drop =
#' )`, conditions on the metadata (`prep_keep_drop()`), the controls among
#' those dropped; with none, it only leaves out the features no sample has.
#' @noRd
keep_samples_call <- function (input, prep, state) {
  control <- state[['roles']][['control']]
  kd      <- prep_keep_drop(prep[['samples']], if (!is.null(control) && !identical(prep[['controls']], "keep")) control)
  args    <- c(input, if (!is.null(kd[['keep']]) || !is.null(kd[['drop']])) "metadata",
    if (!is.null(kd[['keep']])) paste("keep =", r_literal(kd[['keep']])),
    if (!is.null(kd[['drop']])) paste("drop =", r_literal(kd[['drop']])) )
  one <- sprintf("keep_samples(%s)", paste(args, collapse = ", "))
  if (nchar(one) + 12 <= 80) return (one)
  sprintf("keep_samples(%s)", paste(args, collapse = paste0(",\n", strrep(" ", 12 + nchar("keep_samples(")))))
}


#' Which of a step's inputs (by argument) its history continues: the one
#' whose history is the longest start of it, or `NULL` for none.
#' @noRd
history_base <- function (history, starts) {
  fns  <- vapply(history, `[[`, "", "fn")
  best <- NULL
  size <- -1L
  for (arg in names(starts)) {
    start <- vapply(starts[[arg]], `[[`, "", "fn")
    n     <- length(start)
    if (n <= length(fns) && identical(fns[seq_len(n)], start) && n > size) {
      best <- arg
      size <- n
    }
  }
  best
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
#' first argument (none if `NULL`), each next one the one before; the last
#' is assigned to `output`.
#' @param taxa   Pass `taxa` to `count_rollup()`'s `feature_groups`.
#' @param extra  Further arguments of the last call, as code (`"x = assoc"`).
#' @noRd
history_lines <- function (entries, input, output, taxa = FALSE, extra = character(0)) {
  out <- character(0)
  for (i in seq_along(entries)) {
    e   <- entries[[i]]
    to  <- if (i == length(entries)) output else paste0(output, "_", i)
    lhs <- sprintf("%s <- ", format(to, width = 8))
    out <- c(out, paste0(lhs, history_call(e, input, taxa, if (i == length(entries)) extra, prefix = nchar(lhs))))
    input <- to
  }
  out
}


#' One history entry as a call.
#' @noRd
history_call <- function (entry, input, taxa = FALSE, extra = character(0), prefix = 0L) {

  args    <- entry[['args']] %||% list()
  omitted <- as.character(unlist(entry[['omitted']]))

  if ("data" %in% omitted)    extra <- c(extra, "data = metadata")
  if ("tree" %in% omitted)    extra <- c(extra, "tree = tree")
  if (identical(entry[['fn']], "count_rollup") && taxa && !"feature_groups" %in% names(args))
    extra <- c(extra, "feature_groups = taxa")

  call_text(entry[['fn']], input, args, extra, prefix = prefix)
}


#' A call of a plot function.
#' @param data  Does the plot take the metadata?
#' @noRd
call_line <- function (fn, input, args, data = FALSE, extra = character(0)) {
  call_text(fn, input, args, c(if (isTRUE(data)) "data = metadata", extra))
}


#' `fn(input, a = 1, b = "x", ...)`, wrapped at 80 characters, each
#' argument under the first.
#' @param prefix  How many characters precede the call on its line
#'                (`"dist     <- "`).
#' @noRd
call_text <- function (fn, input, args, extra = character(0), prefix = 0L) {

  parts <- c(input, vapply(names(args), function (n) paste(n, "=", r_literal(args[[n]])), character(1)), extra)
  one   <- sprintf("%s(%s)", fn, paste(parts, collapse = ", "))
  if (prefix + nchar(one) <= 80) return (one)

  indent <- strrep(" ", prefix + nchar(fn) + 1)
  sprintf("%s(%s)", fn, paste(parts, collapse = paste0(",\n", indent)))
}


#' A named vector as R code, with its names: `c(a = "x", `b c` = "y")`.
#' @noRd
r_named <- function (x) {
  n <- names(x)
  n <- ifelse(make.names(n) == n, n, paste0("`", gsub("([`\\\\])", "\\\\\\1", n), "`"))
  sprintf("c(%s)", paste(paste(n, "=", vapply(unname(x), r_literal, "")), collapse = ", "))
}


#' A value as R code.
#' @noRd
r_literal <- function (x) {
  if (is.null(x)) return ("NULL")
  if (inherits(x, "r_code")) return (unclass(x))
  if (is.list(x)) {
    inner <- vapply(seq_along(x), function (i) {
      n <- names(x)[i]
      if (!is.null(n) && nzchar(n) && !identical(make.names(n), n)) n <- paste0("`", gsub("([`\\\\])", "\\\\\\1", n), "`")
      paste0(if (!is.null(n) && nzchar(n)) paste0(n, " = "), r_literal(x[[i]]))
    }, character(1))
    return (sprintf("list(%s)", paste(inner, collapse = ", ")))
  }
  text <- paste(deparse(unname(x), width.cutoff = 500L, control = c("keepNA", "niceNames")), collapse = "")
  if (is.integer(x) && length(x) == 1 && !is.na(x)) text <- sub("L$", "", text)
  text
}
