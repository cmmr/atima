#______________________________________________________________________________
# The chain runner: one analysis page's request, run in a worker.
#
# A request has been checked against the page registry and mieco's
# descriptions (`check_page_request()` in `R/schema.R`) before it gets here.
# The worker:
#
#  1. prepares the table every step starts from, as the page's preparation
#     says (`prepare_table()`): the column classes the user confirmed, the
#     samples kept, controls left out, features summed to a rank
#     (`mieco::count_rollup()`), and rarefied (`mieco::rarefy()`) or not;
#  2. runs each step the request needs, in chain order, giving it the
#     prepared table or the result of the step it names, the metadata and
#     the tree where it takes them;
#  3. draws the requested plot of one of the results (`R/figures.R`), and
#     returns that file with the results' tables, Methods paragraph
#     (`R/methods-text.R`), R code (`R/code.R`) and warnings.
#
# The prepared table is cached under a hash of the stored file and the
# preparation; each step's result under a hash of its function, its
# arguments and its inputs' keys. So a second page that computes the same
# distances reuses them, a new plot type or size redraws from the cache,
# and only a step whose arguments changed is run again. Keys include a hash
# of mieco's own description, so that a new mieco computes afresh.
#______________________________________________________________________________


#' Run a page request.
#'
#' @param ctx      From `worker_ctx()`.
#' @param file     The stored file.
#' @param out_dir  Where to write the figure (the session's temporary
#'                 directory).
#' @param page     The page's id.
#' @param request  From `check_page_request()`, or as the browser sent it
#'                 when `checked` is `FALSE`.
#' @param state    The project's state in force, or the stored state when
#'                 `checked` is `FALSE`.
#' @param image    From `check_image()`, or as sent when not `checked`.
#' @param checked  Were `request` and `image` checked in the main process?
#'                 They are not when it did not have the project's summary;
#'                 the worker makes the summary, then the checks.
#' @return `list(file, image, plots, tables, methods, code, warnings,
#'         preparation, data)`; `data` is the summary, when it was made
#'         here.
#' @noRd
work_page <- function (ctx, file, out_dir, page, request, state, image, checked = TRUE, code_file = "full.hdf5") {

  worker_init(ctx)

  data <- NULL
  if (!checked) {
    data    <- cached_summary(ctx, file)
    state   <- state_effective(state, data[['detected']])
    request <- tryCatch(check_page_request(page, request, data, state), error = function (e) stop_arg("request", e))
    image   <- tryCatch(check_image(image), error = function (e) stop_arg("image", e))
  }

  def      <- page_def(page)
  prep     <- page_preparation(def, state, request[['preparation']])
  cache    <- worker_cache(ctx)
  warnings <- character(0)

  prepared <- prepare_table(ctx, file, state, prep)
  warnings <- c(warnings, prepared[['warnings']])

  # The steps.
  results <- list()
  keys    <- list()
  inputs  <- list()

  for (name in request[['needed']]) {

    s     <- request[['steps']][[name]]
    takes <- names(formals(getExportedValue("mieco", s[['fn']])))
    given <- def[['chain']][[name]][['inputs']]
    from  <- given[names(given) %in% takes]

    call_args <- s[['args']]
    in_keys   <- list(prepared[['key']])
    inputs[[name]] <- NULL

    for (arg in names(from)) {
      call_args[[arg]] <- results[[from[[arg]]]]
      in_keys          <- c(in_keys, keys[[from[[arg]]]])
      inputs[[name]]   <- from[[arg]]
    }
    gives <- setdiff(takes, c(def[['chain']][[name]][['omit']], rules_forbid(s[['fn']], s[['args']])))
    if ("counts" %in% gives && !"counts" %in% names(from)) call_args[['counts']] <- prepared[['counts']]
    if ("data" %in% gives) call_args[['data']] <- prepared[['metadata']]
    if ("tree" %in% gives && !is.null(prepared[['tree']])) call_args[['tree']] <- prepared[['tree']]

    keys[[name]] <- hash_key("step", list(mieco_schema_hash(), s[['fn']], s[['args']], in_keys))

    out <- with_cache(cache, keys[[name]], run_captured(function () with_cpus(ctx, getExportedValue("mieco", s[['fn']]), call_args)))
    if (!is.null(out[['error']])) stop_user(sprintf("Step '%s' (%s) failed: %s", name, s[['fn']], out[['error']]))

    results[[name]] <- out[['value']]
    warnings        <- c(warnings, out[['warnings']])
  }

  # The plots each drawn result has.
  drawn  <- intersect(def[['draw']], names(results))
  titles <- lapply(stats::setNames(nm = drawn), function (name) result_title(def, name, request[['steps']][[name]], results[[name]]))
  plots  <- lapply(drawn, function (name) list(
    step  = unbox(name),
    title = unbox(titles[[name]]),
    types = as.character(unlist(attr(results[[name]], ".mieco")[['plots']])) ))

  # The figure.
  plot <- plot_available(request[['plot']], results[[request[['plot']][['step']] %||% def[['result']]]])
  step <- plot[['step']] %||% def[['result']]
  fig  <- draw_page_plot(out_dir, keys[[step]], results[[step]], plot, prepared[['metadata']], image)
  warnings <- c(warnings, fig[['warnings']])

  # Tables, Methods, code.
  tables <- lapply(drawn, function (name) result_table(name, results[[name]], titles[[name]], def[['chain']][[name]][['table']]))

  n       <- list(start = prepared[['n_start']], kept = prepared[['n_kept']] %||% nrow(prepared[['counts']]), rarefied = nrow(prepared[['counts']]))
  methods <- page_methods(results[drawn], prep_methods(prep, state, n))

  code <- page_code(
    file     = code_file,
    prep     = prep,
    state    = state,
    retyped  = prepared[['retyped']],
    prepared = attr(prepared[['counts']], ".mieco")[['history']],
    steps    = lapply(stats::setNames(nm = names(results)), function (name) list(result = results[[name]], input = inputs[[name]])),
    plot     = list(fn = plot[['fn']], step = step, args = plot[['args']], data = plot_takes_data(plot), columns = plot_columns(plot)) )

  list(
    file        = fig[['file']],
    image       = image,
    plot        = list(step = step, type = plot[['type']]),
    plots       = plots,
    tables      = tables,
    methods     = methods,
    code        = code,
    warnings    = unique(warnings),
    preparation = page_preparation_text(def, state, request[['preparation']]),
    data        = data )
}


#______________________________________________________________________________
#' The table every step of a page starts from.
#'
#' @return `list(key, counts, metadata, tree, n_start, n_kept, retyped,
#'         warnings)`:
#'         the
#'         prepared counts (a matrix, samples in rows, carrying mieco's
#'         history of what was done to them), the metadata of the samples
#'         kept, in the same order, with the column classes the user set,
#'         the tree, the number of samples before anything was left out,
#'         the columns whose class the state changed from the file's
#'         (`"categorical"` or `"numeric"`, by column), and warnings for the
#'         user.
#' @noRd
prepare_table <- function (ctx, file, state, prep) {

  key <- hash_key("prep", list(
    mieco_schema_hash(), basename(file), prep,
    state[['columns']], state[['roles']][['control']] ))

  with_cache(worker_cache(ctx), key, {

    parts    <- biom_parts(read_biom(ctx, stored_path(ctx, file)))
    counts   <- as.matrix(parts[['counts']])
    metadata <- apply_columns(parts[['metadata']], state[['columns']])
    retyped  <- Filter(Negate(is.null), lapply(stats::setNames(nm = names(metadata)), function (col) {
      before <- parts[['metadata']][[col]]
      if (is.numeric(before) && is.factor(metadata[[col]])) return ("categorical")
      if (!is.numeric(before) && is.numeric(metadata[[col]])) return ("numeric")
      NULL
    }))
    n_start  <- nrow(counts)
    warnings <- character(0)

    # Samples kept, and controls left out.
    keep <- rep(TRUE, nrow(metadata))
    for (col in names(prep[['samples']]))
      keep <- keep & as.character(metadata[[col]]) %in% prep[['samples']][[col]]
    control <- state[['roles']][['control']]
    if (!is.null(control) && control[['column']] %in% names(metadata))
      keep <- keep & !as.character(metadata[[control[['column']]]]) %in% control[['levels']]
    samples <- rownames(metadata)[keep]
    n_kept  <- length(samples)
    if (length(samples) < 2)
      stop_user("The preparation keeps fewer than two samples. Choose other samples to keep.")
    counts <- counts[samples, , drop = FALSE]

    # Features summed to a rank.
    if (!is.null(prep[['rank']])) {
      tax    <- parts[['taxonomy']]
      groups <- as.character(tax[[prep[['rank']]]][match(colnames(counts), tax[['.otu']])])
      groups[is.na(groups) | !nzchar(groups)] <- feature_unclassified
      counts <- count_rollup(counts, feature_groups = groups, cpus = as.integer(ctx[['cpus']]))
    }

    # Features none of the samples kept has any of are left out (before
    # rarefying: subsetting a matrix drops the history mieco keeps on it).
    counts <- counts[, colSums(counts) > 0, drop = FALSE]

    # Rarefied, or as is.
    depth <- prep[['depth']]
    if (identical(depth[['route']], "rarefy")) {
      before <- nrow(counts)
      counts <- rarefy(counts, depth = depth[['depth']], seed = depth[['seed']] %||% 0L, cpus = as.integer(ctx[['cpus']]))
      lost   <- before - nrow(counts)
      if (lost > 0)
        warnings <- c(warnings, sprintf(
          "%i of %i samples had fewer than %s reads and were left out by rarefying.",
          lost, before, format(depth[['depth']], big.mark = ",") ))
      if (nrow(counts) < 2)
        stop_user("Fewer than two samples have enough reads to rarefy to that depth. Choose a lower depth.")
    }

    list(
      key      = key,
      counts   = counts,
      metadata = metadata[rownames(counts), , drop = FALSE],
      tree     = parts[['tree']],
      n_start  = n_start,
      n_kept   = n_kept,
      retyped  = retyped,
      warnings = warnings )
  })
}


#' The metadata with the column classes the user set: categorical columns
#' as factors (keeping the order of levels a factor already had), numeric
#' ones as numbers, and those to ignore left out. `.sample` is left out:
#' the sample names are the row names.
#' @noRd
apply_columns <- function (metadata, columns) {
  for (col in names(columns)) {
    if (!col %in% names(metadata)) next
    kind <- columns[[col]]
    if (identical(kind, "ignore"))      metadata[[col]] <- NULL
    else if (identical(kind, "numeric")) metadata[[col]] <- suppressWarnings(as.numeric(as.character(metadata[[col]])))
    else if (identical(kind, "categorical") && !is.factor(metadata[[col]])) metadata[[col]] <- factor(as.character(metadata[[col]]))
  }
  for (col in names(metadata))
    if (is.character(metadata[[col]])) metadata[[col]] <- factor(metadata[[col]])
  metadata[['.sample']] <- NULL
  metadata
}


#______________________________________________________________________________
#' Call a function, keeping its warnings and messages, and its error as a
#' message rather than raising it, so that what happened can be cached and
#' reported.
#' @return `list(value, warnings, error)`.
#' @noRd
run_captured <- function (fn) {

  warnings <- character(0)

  value <- tryCatch(
    expr = withCallingHandlers(
      expr    = fn(),
      warning = function (w) {
        warnings <<- c(warnings, plain_message(w))
        invokeRestart("muffleWarning")
      },
      message = function (m) {
        if (!inherits(m, "mieco_plot_note")) warnings <<- c(warnings, plain_message(m))
        invokeRestart("muffleMessage")
      }),
    atima_http_error = function (e) stop(e),
    error = function (e) structure(list(message = plain_message(e)), class = "captured_error") )

  if (inherits(value, "captured_error"))
    return (list(value = NULL, warnings = warnings, error = value[['message']]))

  list(value = value, warnings = warnings, error = NULL)
}


#' A cache key: a prefix and the hash of some values.
#' @noRd
hash_key <- function (prefix, values) {
  paste0(prefix, "_", substr(as.character(sha256(serialize(values, NULL, version = 3L))), 1, 32))
}


#______________________________________________________________________________
#' Does a plot function take the metadata, for the kind of result drawn?
#' @noRd
plot_takes_data <- function (plot) {
  args <- mieco_entry(plot[['fn']])[['kinds']][[plot[['kind']]]][['args']]
  any(vapply(args, function (a) identical(a[['name']], "data"), logical(1)))
}


#' The plot asked for, or the result's first own plot when the result
#' cannot have it: what a function's description lists is what any of its
#' methods can draw (a box plot of an alpha diversity test), and the
#' result's own list is what this one can (a correlation test has only a
#' scatter plot). The arguments the other plot does not take are dropped.
#' @noRd
plot_available <- function (plot, result) {
  own <- as.character(unlist(attr(result, ".mieco")[['plots']]))
  if (length(own) == 0 || plot[['type']] %in% own) return (plot)
  type  <- own[[1]]
  fn    <- paste0("plot_", type)
  kinds <- mieco_entry(fn)[['kinds']]
  kind  <- intersect(as.character(unlist(attr(result, ".mieco")[['kind']])), names(kinds))
  if (length(kind) == 0) return (plot)
  takes <- names(offered_params(kinds[[kind[[1]]]][['args']]))
  plot[['args']] <- plot[['args']][intersect(names(plot[['args']]), takes)]
  plot[['type']] <- type
  plot[['fn']]   <- fn
  plot[['kind']] <- kind[[1]]
  plot
}


#' The arguments of a plot that name a column of the metadata although the
#' plot does not take the metadata (`groups` of the scatter plot of
#' `beta_partition()`, which takes one value per sample): atima gives them
#' the column's values, in the samples' order.
#' @noRd
plot_columns <- function (plot) {
  if (plot_takes_data(plot)) return (character(0))
  args <- mieco_entry(plot[['fn']])[['kinds']][[plot[['kind']]]][['args']]
  out  <- character(0)
  for (a in args)
    if (identical(a[['type']], "samples") && is_scalar_character(plot[['args']][[a[['name']]]]))
      out <- c(out, a[['name']])
  out
}


#' Draw a plot of a result to a file in the session's temporary directory.
#' The file's name is a hash of the result's key, the plot and the image
#' settings, so the same figure is drawn once.
#' @return `list(file, warnings)`: the file's name in `out_dir`.
#' @noRd
draw_page_plot <- function (out_dir, key, result, plot, metadata, image) {

  name <- paste0(hash_key("fig", list(key, plot, image, figure_font())), ".", image[['format']])
  path <- file.path(out_dir, name)
  if (file.exists(path) && file.size(path) > 0) return (list(file = name, warnings = character(0)))

  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

  args <- c(list(result), plot[['args']])
  if (plot_takes_data(plot)) args[['data']] <- metadata
  for (arg in plot_columns(plot)) args[[arg]] <- metadata[[args[[arg]]]]

  out <- run_captured(function () draw_figure(path, image, function () {
    do.call(getExportedValue("mieco", plot[['fn']]), args)
    invisible(NULL)
  }))

  if (!is.null(out[['error']])) {
    unlink(path)
    stop_user("The plot could not be drawn: ", out[['error']])
  }

  list(file = name, warnings = out[['warnings']])
}


#______________________________________________________________________________
#' What a result is called: mieco's title, else the name of the method that
#' ran, else the step's title, else its name.
#' @param s  The step as checked: `list(fn, args)`.
#' @noRd
result_title <- function (def, name, s, x) {
  title <- attr(x, ".mieco")[['title']]
  if (is_scalar_character(title) && nzchar(title)) return (title)
  step <- def[['chain']][[name]]
  sel  <- selector_of(s[['fn']])
  if (!is.null(sel) && !is.null(s[['args']][[sel]])) {
    method <- step_method(step, s[['args']][[sel]])
    if (!is.null(method[['choice']][['name']])) return (method[['choice']][['name']])
  }
  step[['title']] %||% name
}


#' A result as a table for the browser: `as.data.frame()` of it, or its
#' matrix (an ordination's coordinates) with the row names as a column.
#' Distances are a matrix of every pair of samples; several distance
#' matrices of the same samples (the parts of `beta_partition()`), a row
#' for each pair of samples and a column for each.
#'
#' @param title  What the result is called (`result_title()`).
#' @param part   The component of the result that is its table, if any.
#' @return `list(step, title, columns, rows, n_rows)`; at most
#'         `table_max_rows` rows are sent.
#' @noRd
result_table <- function (name, x, title = name, part = NULL) {

  if (!is.null(part)) x <- x[[part]]

  df <- NULL
  if (inherits(x, "dist")) {
    x  <- as.matrix(x)
  } else if (is.list(x) && length(x) > 0 && !is.data.frame(x) && all(vapply(x, inherits, logical(1), "dist"))) {
    df <- dist_pairs(x)
  }

  # A value for each sample (alpha diversity), whose `as.data.frame()`
  # names its column after mieco's internals: named after the method.
  if (is.null(df) && is.atomic(x) && is.null(dim(x)) && !is.null(names(x))) {
    df <- stats::setNames(data.frame(as.vector(unclass(x)), row.names = names(x)), attr(x, ".mieco")[['fn']] %||% "value")
  }

  if (is.null(df)) df <- tryCatch(as.data.frame(x), error = function (e) NULL)
  if (is.null(df) && is.matrix(x)) df <- as.data.frame(unclass(x))
  if (is.null(df)) df <- data.frame()

  if (!is.null(rownames(df)) && !identical(rownames(df), as.character(seq_len(nrow(df))))) {
    df <- cbind(data.frame(.row = rownames(df), check.names = FALSE), df)
    names(df)[1] <- if (is.matrix(x)) "sample" else ""
  }
  rownames(df) <- NULL

  n  <- nrow(df)
  df <- utils::head(df, table_max_rows)

  list(
    step    = unbox(name),
    title   = unbox(title),
    columns = names(df),
    rows    = unname(lapply(seq_len(nrow(df)), function (i) unname(lapply(df[i, , drop = FALSE], function (v) {
      v <- v[[1]]
      if (is.factor(v)) v <- as.character(v)
      if (is.numeric(v) && !is.na(v)) v <- signif(v, 6)
      if (length(v) != 1) v <- paste(format(v), collapse = ", ")
      unbox(v)
    })))),
    n_rows  = unbox(n) )
}

# The most rows of a result table sent to the browser.
table_max_rows <- 5000L


#' Several distance matrices of the same samples as one table: the two
#' samples of each pair, and each matrix's distance.
#' @noRd
dist_pairs <- function (x) {
  labels <- attr(x[[1]], "Labels") %||% as.character(seq_len(attr(x[[1]], "Size")))
  ij     <- which(lower.tri(matrix(0, length(labels), length(labels))), arr.ind = TRUE)
  df     <- data.frame(labels[ij[, 2]], labels[ij[, 1]], check.names = FALSE, stringsAsFactors = FALSE)
  names(df) <- c("sample 1", "sample 2")
  for (n in names(x)) df[[n]] <- as.vector(x[[n]])
  df
}
