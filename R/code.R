#______________________________________________________________________________
# The R code that reproduces a page's result (in a worker).
#
# The data are prepared with rbiom, as the worker prepares them
# (`prepare_table()`): the file read, the column classes set, the samples
# kept, rarefied; then, with a rank chosen, the features summed to it with
# mieco. The steps are written from what mieco recorded (each result's
# `history`: the functions it was made with, the arguments given to each,
# and the data arguments it left out or took from another input), not from
# what atima asked for: so the code names the method functions that ran
# (`bray()`, `pcoa()`), not the wrappers that chose them. Every step is
# given the rbiom object as `data`.
#______________________________________________________________________________


#' The R code of a page's result.
#'
#' @param file     The BIOM file's address, for `rbiom::read_biom()`.
#' @param calls    The preparation's calls, as the worker made them
#'                 (`prepare_table()`): `list(select, edits, keep, drop,
#'                 rarefy, rank, filter)`.
#' @param history  The prepared table's history (`attr(, ".mieco")$history`
#'                 of its counts), which is the start of every step's.
#' @param steps    For each step that ran, in order, by name:
#'                 `list(result, inputs, args)`, where `inputs` names, by
#'                 argument, the step each input came from, or `"counts"`
#'                 for the prepared table, `args` are the arguments atima
#'                 gave it, and `data` whether it was given the metadata.
#' @param plot     `list(fn, step, args, data, columns)`: the plot drawn;
#'                 `step` is the name of what it draws (`"counts"`, the
#'                 prepared table); `columns` what it is given from the
#'                 project, by argument (`check_plot()`).
#' @param made     The columns made from the project's roles, as
#'                 `rbiom::mutate()` makes them (`role_edits()`).
#' @return A string, with attribute `sections`: `list(head, prep, body)`,
#'         the lines that read the file, those that prepare the data from
#'         it, and those of the steps and the figure; a Report's script
#'         (`report_code()`) reads the file again and prepares the data
#'         again only when the next result's preparation differs.
#' @noRd
page_code <- function (file, calls, history, steps, plot, made = list()) {

  head <- c(
    "library(mieco)",
    "",
    sprintf("biom <- rbiom::read_biom(%s)", r_literal(file)) )

  # The preparation as it ran (`prepare_table()`): the columns kept (those
  # not ignored) and their classes; the samples kept, the controls among those left
  # out; rarefying, which rbiom does with mieco, so that mieco's history
  # starts with it; and the features summed to a rank.
  prep <- character(0)
  if (!is.null(calls[['select']]))
    prep <- c(prep, prep_line("rbiom::select", vapply(calls[['select']], r_name, "", USE.NAMES = FALSE)))
  if (length(calls[['edits']]) > 0)
    prep <- c(prep, prep_line("rbiom::mutate", edits_code(calls[['edits']])))
  if (!is.null(calls[['keep']]) || !is.null(calls[['drop']]))
    prep <- c(prep, prep_line("rbiom::subset_samples", c(
      if (!is.null(calls[['keep']])) paste("keep =", r_literal(calls[['keep']])),
      if (!is.null(calls[['drop']])) paste("drop =", r_literal(calls[['drop']])) )))
  if (!is.null(r <- calls[['rarefy']]))
    prep <- c(prep, prep_line("rbiom::rarefy", c(
      paste("depth =", r_literal(as.integer(r[['depth']]))),
      if (!identical(as.integer(r[['seed']] %||% 0L), 0L)) paste("seed =", r_literal(as.integer(r[['seed']]))) )))

  input <- "biom"
  if (!is.null(calls[['rank']])) {
    input <- rank_variable(calls[['rank']], names(steps))
    prep  <- c(prep, "", sprintf("%s <- count_rollup(biom, %s)", input, r_literal(calls[['rank']])))
  }
  # The taxa found in enough samples. Of the rbiom object, by name, so that
  # it stays one, with its taxonomy and tree.
  if (length(calls[['filter']]) > 0) {
    args <- paste(names(calls[['filter']]), "=", vapply(calls[['filter']], r_literal, ""))
    prep <- c(prep, "", if (identical(input, "biom"))
      c(prep_filter_line("keep", "biom", c(args, "value = \"names\"")), "biom <- rbiom::subset_taxa(biom, .otu %in% keep)")
    else prep_filter_line(input, input, args))
  }
  var <- function (v) { v <- unname(as.character(v)); if (identical(v, "counts")) input else v }

  # Columns made from the roles (`role_edits()`), on the object the steps
  # are given as `data`.
  lines <- character(0)
  if (length(made) > 0) lines <- c(lines, prep_line("rbiom::mutate", edits_code(made)))

  # The steps. Each continues the history of one of its inputs (the base),
  # which is its first argument; the others are named.
  plan <- list()
  for (name in names(steps)) {
    s       <- steps[[name]]
    hist    <- attr(s[['result']], ".mieco")[['history']]
    inputs  <- s[['inputs']] %||% list()
    starts  <- lapply(inputs, function (v) if (identical(v, "counts")) history else attr(steps[[v]][['result']], ".mieco")[['history']])
    base    <- history_base(hist, starts)
    own     <- history_tail(hist, if (is.null(base)) list() else starts[[base]])
    others  <- inputs[setdiff(names(inputs), base)]
    extra   <- vapply(names(others), function (arg) paste(arg, "=", var(others[[arg]])), character(1))
    # An argument atima gave that mieco keeps no value of, since it is not
    # small (`varpart()`'s `sets`, a list): it is written as atima gave it.
    given   <- s[['args']] %||% list()
    unkept  <- if (length(own) > 0) intersect(setdiff(as.character(unlist(own[[length(own)]][['omitted']])), c("counts", "data", "tree", names(inputs))), names(given))
    extra   <- c(extra, vapply(unkept, function (arg) paste(arg, "=", r_literal(given[[arg]])), character(1)))
    # The metadata, where the worker gave it to the function that ran: an
    # rbiom object with a history of its own is no input mieco records for
    # a function that takes no counts (`dbmem()`), but the start of its
    # history.
    fn <- if (length(own) > 0) own[[length(own)]][['fn']]
    if (isTRUE(s[['data']]) && is_scalar_character(fn) && "data" %in% names(formals(getExportedValue("mieco", fn))))
      extra <- c(extra, "data = biom")
    plan[[name]] <- list(own = own, input = if (!is.null(base)) var(inputs[[base]]), extra = unname(extra))
  }

  # The figure. An argument given columns of the metadata is given them as
  # the worker does: a data frame of them, or one column's values, by
  # sample. One given each feature's group at a rank of the taxonomy is the
  # rank's name, where the plot draws the rbiom object; else the features'
  # groups looked up in its taxonomy, made first (`feature_groups_value()`).
  drawn  <- var(plot[['step']])
  args   <- plot[['args']]
  # Colors and symbols by group keep their groups' names.
  if (is.character(args[['col']]) && !is.null(names(args[['col']])))
    args[['col']] <- structure(r_named(args[['col']]), class = "r_code")
  if (is.numeric(args[['pch']]) && !is.null(names(args[['pch']])))
    args[['pch']] <- structure(r_named(args[['pch']]), class = "r_code")
  extra  <- character(0)
  groups <- list()
  for (arg in names(plot[['columns']])) {
    cl <- plot[['columns']][[arg]]
    if (!is.null(cl[['rank']])) {
      if (identical(drawn, "biom")) code <- r_literal(cl[['rank']])
      else {
        groups[[arg]] <- sprintf("as.character(%s)[match(colnames(%s), %s)]",
          taxonomy_code(cl[['rank']]), drawn, taxonomy_code(calls[['rank']] %||% ".otu"))
        code <- arg
      }
    }
    else
      code <- if (isTRUE(cl[['frame']])) sprintf("biom$metadata[%s]", r_literal(cl[['of']]))
              else sprintf("rbiom::pull(biom, %s)", r_literal(cl[['of']]))
    if (arg %in% names(args)) args[[arg]] <- structure(code, class = "r_code")
    else extra <- c(extra, paste(arg, "=", code))
  }

  # Names assigned in the body, aligned.
  assigned <- c(names(groups), unlist(lapply(names(plan), function (name)
    if (length(plan[[name]][['own']]) > 1) paste0(name, "_", seq_along(plan[[name]][['own']])) else name)))
  width <- max(c(0L, nchar(assigned)))

  if (length(plan) > 0 && length(lines) > 0) lines <- c(lines, "")
  for (name in names(plan)) {
    p     <- plan[[name]]
    lines <- c(lines, history_lines(p[['own']], p[['input']], name, extra = p[['extra']], width = width))
  }
  if (length(groups) > 0) lines <- c(lines, if (length(lines) > 0) "",
    vapply(names(groups), function (g) sprintf("%s <- %s", format(g, width = width), groups[[g]]), ""))
  # Arrows fitted to the ordination (`R/arrows.R`): its table, summed to
  # their rank, then `ord_biplot()`.
  if (!is.null(a <- plot[['arrows']])) {
    tab <- if (identical(a[['rank']], ".otu")) "biom"
           else if (identical(a[['rank']], calls[['rank']])) input
           else rank_variable(a[['rank']], c(names(steps), input))
    lines <- c(lines, if (length(lines) > 0) "",
      if (!tab %in% c("biom", input)) sprintf("%s <- count_rollup(biom, %s)", tab, r_literal(a[['rank']])),
      sprintf("arrows <- ord_biplot(%s, %s, norm = %s)", drawn, tab, r_literal(a[['norm']])))
    extra <- c(extra, "arrows = arrows")
  }
  # Contours of a column, fitted to the ordination and drawn over it
  # (`R/contours.R`).
  if (!is.null(k <- plot[['contours']]))
    lines <- c(lines, if (length(lines) > 0) "", sprintf("surface <- ord_surface(%s, %s, data = biom)", drawn, r_literal(k[['y']])))
  if (length(lines) > 0) lines <- c(lines, "")
  body <- c(lines, call_line(plot[['fn']], drawn, args, data = plot[['data']], extra = extra),
            if (!is.null(plot[['contours']])) sprintf("plot_contour(surface, add = TRUE, labcex = %s)", plot[['contours']][['labcex']]))

  sections <- list(head = head, prep = prep, body = body)
  structure(paste(c(head, prep, "", body), collapse = "\n"), sections = sections)
}


#' `biom <- fn(biom, ...)`: one line, or, longer than 80 characters, each
#' further argument on its own line, indented.
#' @param args  The arguments after `biom`, as code.
#' @noRd
prep_line <- function (fn, args) {
  one <- sprintf("biom <- %s(%s)", fn, paste(c("biom", args), collapse = ", "))
  if (nchar(one) <= 80 || length(args) == 0) return (one)
  sprintf("biom <- %s(biom,\n%s)", fn, paste0(strrep(" ", 10), args, collapse = ",\n"))
}


#' `genera <- filter_features(genera, ...)`, broken over lines as
#' `prep_line()` breaks them.
#' @param to,from  The names of the result and of the table filtered.
#' @noRd
prep_filter_line <- function (to, from, args) {
  one <- sprintf("%s <- filter_features(%s)", to, paste(c(from, args), collapse = ", "))
  if (nchar(one) <= 80) return (one)
  sprintf("%s <- filter_features(%s,\n%s)", to, from, paste0(strrep(" ", nchar(to) + 20), args, collapse = ",\n"))
}


#' Edits of the metadata (`column_edits()`, `role_edits()`) as the
#' arguments of `rbiom::mutate()`: `Age = as.numeric(Age)`.
#' @noRd
edits_code <- function (edits) {
  vapply(names(edits), FUN.VALUE = "", USE.NAMES = FALSE, function (n) paste(r_name(n), "=",
    if (is.null(edits[[n]])) "NULL" else paste(deparse(edits[[n]], width.cutoff = 500L, backtick = TRUE), collapse = " ")))
}


#' A name as R code: as it is, or in backticks.
#' @noRd
r_name <- function (n) if (identical(make.names(n), n)) n else paste0("`", gsub("([`\\\\])", "\\\\\\1", n), "`")


#' A rank of the rbiom object's taxonomy as R code: `biom$taxonomy$Phylum`.
#' @noRd
taxonomy_code <- function (rank) paste0("biom$taxonomy$", r_name(rank))


#' What the table summed to a rank is called in the R code: the rank's
#' plural for the usual ranks (`genera`), else `counts`; never the name of
#' one of the page's steps.
#' @noRd
rank_variable <- function (rank, taken = character(0)) {
  plurals <- c(kingdom = "kingdoms", domain = "domains", phylum = "phyla", class = "classes", order = "orders",
               family = "families", genus = "genera", species = "species")
  v <- unname(plurals[tolower(rank)])
  for (name in c(if (!is.na(v)) v, "counts", "table"))
    if (!name %in% c(taken, "biom")) return (name)
  "counts_table"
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
#' @param extra  Further arguments of the last call, as code (`"x = assoc"`).
#' @param width  The width the names assigned are padded to, to align the
#'               arrows.
#' @noRd
history_lines <- function (entries, input, output, extra = character(0), width = 0L) {
  out <- character(0)
  for (i in seq_along(entries)) {
    e   <- entries[[i]]
    to  <- if (i == length(entries)) output else paste0(output, "_", i)
    lhs <- sprintf("%s <- ", format(to, width = width))
    out <- c(out, paste0(lhs, history_call(e, input, if (i == length(entries)) extra, prefix = nchar(lhs))))
    input <- to
  }
  out
}


#' One history entry as a call. The metadata a step was given (an input
#' mieco left out of the call, or one whose own history it kept: the
#' rarefied rbiom object) is the rbiom object; the tree it was given, the
#' object's.
#' @noRd
history_call <- function (entry, input, extra = character(0), prefix = 0L) {

  args    <- entry[['args']] %||% list()
  omitted <- as.character(unlist(entry[['omitted']]))

  if ("data" %in% c(omitted, names(entry[['inputs']])) && !"data = biom" %in% extra) extra <- c(extra, "data = biom")
  if ("tree" %in% omitted) extra <- c(extra, "tree = biom$tree")

  call_text(entry[['fn']], input, args, extra, prefix = prefix)
}


#' A call of a plot function.
#' @param data  Does the plot take the metadata?
#' @noRd
call_line <- function (fn, input, args, data = FALSE, extra = character(0)) {
  call_text(fn, input, args, c(if (isTRUE(data)) "data = biom", extra))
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
  n <- vapply(names(x), r_name, "", USE.NAMES = FALSE)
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
      if (!is.null(n) && nzchar(n)) n <- r_name(n)
      paste0(if (!is.null(n) && nzchar(n)) paste0(n, " = "), r_literal(x[[i]]))
    }, character(1))
    return (sprintf("list(%s)", paste(inner, collapse = ", ")))
  }
  text <- paste(deparse(unname(x), width.cutoff = 500L, control = c("keepNA", "niceNames")), collapse = "")
  if (is.integer(x) && length(x) == 1 && !is.na(x)) text <- sub("L$", "", text)
  text
}
