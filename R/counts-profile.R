# What the values of a project's table look like (Settings > Counts): how
# many are not zero, whether they are whole numbers or all between 0 and
# 1, what the samples' totals are, a histogram of the values that are not
# zero, and the first 20 of the first sample's. It helps the user tell
# counts from proportions and other abundances. Read from the sparse table
# (only its non-zero values), so it is quick for a large one, and cached
# for each stored file.


#______________________________________________________________________________
#' The profile of the values of the working copy's table.
#' @return list(profile)
#' @noRd
api_project_counts <- function (REQ) {
  job("work_counts_profile", list(
    ctx  = worker_ctx(REQ[['CONFIG']]),
    file = biom_path(REQ, REQ[['SESSION']][['bf_id']]) ))
}


#' @noRd
work_counts_profile <- function (ctx, file) {
  worker_init(ctx)
  key <- sprintf("counts1_%s", sub("\\.biom$", "", basename(file)))
  list(profile = with_cache(worker_cache(ctx), key, {
    biom <- read_biom(ctx, file)
    counts_profile(biom$counts)
  }))
}


#______________________________________________________________________________
#' The profile of a table of values, features by samples.
#'
#' @param x  A matrix, or a sparse one (`Matrix::dgCMatrix`, as rbiom keeps
#'           it).
#' @param n_first  How many of the first sample's values to give.
#' @return list(n_samples, n_features, n_cells, n_nonzero, n_negative,
#'         integers, unit (all in 0..1), min, max, median, totals = list(min,
#'         max, ones, hundreds), hist = list(scale, breaks, counts), first =
#'         list(sample, values, features)).
#' @noRd
counts_profile <- function (x, n_first = 20L) {

  if (!inherits(x, "dgCMatrix")) x <- methods::as(Matrix::Matrix(as.matrix(x), sparse = TRUE), "CsparseMatrix")
  x <- Matrix::drop0(x)
  v <- x@x
  v <- v[is.finite(v)]

  totals <- Matrix::colSums(x)
  near   <- function (a, b) length(a) > 0 && all(abs(a - b) < 1e-6 * max(1, b))

  # The first sample's values that are not zero, in the table's order.
  first <- NULL
  if (ncol(x) > 0) {
    at <- seq_len(x@p[2] - x@p[1])
    at <- at[seq_len(min(length(at), n_first))]
    first <- list(
      sample   = unbox(colnames(x)[[1]] %||% "1"),
      values   = x@x[at],
      features = (rownames(x) %||% as.character(x@i[at] + 1L))[x@i[at] + 1L] )
  }

  list(
    n_samples  = unbox(ncol(x)),
    n_features = unbox(nrow(x)),
    n_cells    = unbox(as.numeric(nrow(x)) * ncol(x)),
    n_nonzero  = unbox(length(v)),
    n_negative = unbox(sum(v < 0)),
    integers   = unbox(length(v) > 0 && all(v == round(v))),
    unit       = unbox(length(v) > 0 && all(v >= 0 & v <= 1)),
    min        = unbox(if (length(v)) min(v) else NA),
    max        = unbox(if (length(v)) max(v) else NA),
    median     = unbox(if (length(v)) stats::median(v) else NA),
    totals     = list(
      min      = unbox(if (length(totals)) min(totals) else NA),
      max      = unbox(if (length(totals)) max(totals) else NA),
      ones     = unbox(near(totals, 1)),
      hundreds = unbox(near(totals, 100)) ),
    hist       = value_histogram(v),
    first      = first )
}


#' A histogram of the values: on a log scale (four bins to a power of ten)
#' when all are above zero and they span more than one, else on a linear
#' one (30 bins).
#' @return list(scale, breaks, counts)
#' @noRd
value_histogram <- function (v) {
  if (length(v) == 0) return (list(scale = unbox("linear"), breaks = numeric(0), counts = integer(0)))
  lo <- min(v); hi <- max(v)
  if (lo > 0 && hi / lo > 10) {
    a <- floor(log10(lo) * 4) / 4
    b <- ceiling(log10(hi) * 4 + 1e-9) / 4
    breaks <- 10 ^ seq(a, b, by = 0.25)
    scale  <- "log"
  } else {
    breaks <- if (lo == hi) c(lo - 0.5, hi + 0.5) else seq(lo, hi, length.out = 31L)
    scale  <- "linear"
  }
  counts <- tabulate(findInterval(v, breaks, rightmost.closed = TRUE, all.inside = TRUE), nbins = length(breaks) - 1L)
  list(scale = unbox(scale), breaks = signif(breaks, 6), counts = as.integer(counts))
}
