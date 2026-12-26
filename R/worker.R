#______________________________________________________________________________
# Work done in worker processes.
#
# Everything in this file runs in a worker (see `R/jobs.R`), never in the
# main process. These functions take a context, file paths and arguments the
# router has already validated; they read and write files (with rbiom), run
# analyses (with mieco, `R/worker-page.R`), and return small results. They
# never see the database: the main process turns database ids into paths
# before a job starts and records new files after it ends.
#
# The context (`ctx`, from `worker_ctx()`) is
# `list(files_dir, cache_dir, cache_size, cpus)`; `cpus` is the number of
# cores the pool granted this job.
#
# An error raised with `stop_user()` here reaches the browser as a 400, as it
# would from a handler.
#______________________________________________________________________________


#______________________________________________________________________________
#' Run one job. This is the function a worker process is asked to call.
#'
#' @param fn      The name of a function in this package.
#' @param args    Its arguments.
#' @param marker  A file that is there for as long as the job runs. It lets
#'                the main process see when an interrupted job has really
#'                stopped. (This process's id is in it, for a person to read.)
#' @param claim   The path of the job's claim (`job_claim()`; the head of
#'                `R/jobs.R` has the whole of it). No work is done on a job
#'                that this process could not claim: the pool has stopped it.
#' @return `list(value = <result>)`, or
#'         `list(error = list(status, message, detail, code))` for an error
#'         meant for the user. Any other error is left to propagate.
#' @noRd
worker_run <- function (fn, args, marker = NULL, claim = NULL) {

  job_step("received")

  # The marker comes first, so that a job this process has claimed has one,
  # with the process's id in it, for as long as its work goes on.
  if (!is.null(marker)) {
    mark <- Sys.getenv("ATIMA_WORKER")
    # Processes that the job started and that are still there go with it.
    on.exit({ job_step("worked"); worker_end_started(mark, marker); unlink(marker) }, add = TRUE)
    writeLines(as.character(Sys.getpid()), marker)
  }
  job_step("marked")

  if (!is.null(claim) && !job_claim(claim))
    return (list(error = list(status = 409L, message = "This request was cancelled.")))
  job_step("claimed")

  options(h5lite_closed)

  withCallingHandlers(
    expr = tryCatch(
      expr = list(value = do.call(job_function(fn), args)),
      atima_http_error = function (e) list(error = list(
        status  = e[['status']],
        message = conditionMessage(e),
        detail  = e[['detail']],
        code    = e[['code']] )),
      # (An upload that names other files was refused with words of its own.)
      rbiom_external_error  = stored_elsewhere,
      h5lite_external_error = stored_elsewhere ),
    error = worker_error_worded )
}


#' What a job ends with when a file in the store names other files. atima writes
#' no such file: somebody put it there.
#' @noRd
stored_elsewhere <- function (e) list(error = list(
  status  = 500L,
  message = "This project's file on the server takes some of its data from other files, which atima does not open. Please tell whoever runs the server.",
  detail  = log_truncate(cnd_words(e), 2000L) ))


#' The function a job names: one of atima's own that do a worker's work,
#' `work_*()`, and nothing that R would find elsewhere by the name.
#' @noRd
job_function <- function (fn) {
  ns <- asNamespace("atima")
  if (!is_scalar_character(fn) || !startsWith(fn, "work_") || !exists(fn, envir = ns, mode = "function", inherits = FALSE))
    stop("There is no job '", log_truncate(as.character(fn), 40L), "'.")
  get(fn, envir = ns, mode = "function", inherits = FALSE)
}


#' A calling handler for an error that leaves a job. mirai words the error
#' the main process gets (`job_done()`) from the condition's `message`
#' alone, but rlang words a message only when asked: the errors of vctrs and
#' tibble keep theirs in methods and leave `message` empty, so the record of
#' the error would say where it happened and not what it was. Such an error
#' is signalled again, as a simple error with all its words.
#' @noRd
worker_error_worded <- function (e) {

  text <- tryCatch(cnd_words(e), error = function (e2) NULL)

  if (!is_scalar_character(text) || is.na(text) || identical(text, .subset2(e, "message")))
    return (invisible(NULL))

  stop(simpleError(text, call = conditionCall(e)))
}


#' A condition's whole message, in whole lines and without color, whatever
#' the server's locale; as `import_try()` asks for one.
#' @noRd
cnd_words <- function (e) {
  old <- options(cli.width = 1000L, cli.unicode = TRUE, cli.num_colors = 1L)
  on.exit(options(old), add = TRUE)
  conditionMessage(e)
}


#______________________________________________________________________________
#' Settings every job needs before it does any work: caps the number of
#' cores that packages using parallelly will use. mieco's functions take a
#' `cpus` argument, which the jobs set (`with_cpus()`).
#' @noRd
worker_init <- function (ctx) {
  cpus <- as.integer(ctx[['cpus']])
  options(parallelly.availableCores.custom = function () cpus, mieco.plot_note = FALSE)
  invisible(NULL)
}


#' atima's cache directory.
#' @noRd
worker_cache <- function (ctx) {
  cache_at(file.path(ctx[['cache_dir']], "atima"), ctx[['cache_size']])
}


#' A function's arguments with `cpus` pinned, if it takes that argument.
#' @noRd
with_cpus <- function (ctx, fn, args) {
  if ("cpus" %in% names(formals(fn)))
    args[['cpus']] <- as.integer(ctx[['cpus']])
  args
}


#______________________________________________________________________________
#' Read a stored BIOM file, keeping the parsed object in the cache.
#' @noRd
read_biom <- function (ctx, file) {
  key <- paste0("biom_", sub("\\.biom$", "", basename(file)))
  with_cache(worker_cache(ctx), key, read_levels(read_stored_biom(file), file))
}


#' rbiom 3.1.0 writes a tree's tip names without quotes, and reads an
#' unquoted underscore as a space, as Newick says to. So a project whose
#' OTU names have underscores comes back with a tree that does not fit its
#' own OTUs; such a file is read again with underscores kept.
#' @noRd
read_stored_biom <- function (file) {
  tryCatch(
    expr  = as_rbiom(biom = file),
    error = function (e) tryCatch(as_rbiom(biom = file, underscores = TRUE), error = function (e2) stop(e)) )
}


#______________________________________________________________________________
#' The order of each categorical field's levels, kept in an HDF5 BIOM file
#' as one attribute of its root, `atima-levels`, holding JSON:
#' `{"<field>": ["<level>", ...], ...}`. rbiom 3.1.0 writes a factor's
#' values but not its levels, and reads every categorical field back in
#' alphabetical order; `work_level_order()` needs the order kept. Like the
#' group colors (`R/colors.R`), it goes wherever the file goes.
#' @noRd
levels_attr <- "atima-levels"


#' Write the order of the levels of `biom`'s factor fields into the HDF5
#' file at `path`. Nothing is written into a file that is not HDF5.
#'
#' A field with no name (rbiom before it named them, for a column with
#' values under a blank header cell) has no place in the JSON object, and
#' the metadata table will not select it by name, so it is left out.
#' @noRd
write_levels <- function (path, biom) {

  md <- as.list(biom$metadata)
  md <- md[!(names(md) %in% c("", ".sample")) & !is.na(names(md))]
  lv <- lapply(Filter(is.factor, md), levels)
  if (length(lv) == 0 || !is_hdf5_file(path)) return (invisible(FALSE))

  h5_write(I(enc2utf8(as.character(toJSON(lv)))), path, name = "/", attr = levels_attr)
  invisible(TRUE)
}


#' Put the levels of `biom`'s categorical fields in the order the file at
#' `path` keeps, as `write_levels()` wrote it. Values the kept order does
#' not have follow it, sorted; an order that is not a list of names is
#' ignored.
#' @return `biom`.
#' @noRd
read_levels <- function (biom, path) {

  if (!is_hdf5_file(path)) return (biom)

  json <- tryCatch(
    expr  = if (levels_attr %in% h5_attr_names(path, "/")) h5_read(path, "/", attr = levels_attr),
    error = function (e) NULL )
  if (!is_scalar_character(json) || is.na(json)) return (biom)

  kept <- tryCatch(json_read(json, vectors = FALSE), error = function (e) NULL)
  if (!is.list(kept) || is.null(names(kept))) return (biom)

  md <- biom$metadata
  for (field in intersect(names(kept), setdiff(colnames(md), c("", ".sample")))) {
    values <- md[[field]]
    if (!(is.factor(values) || is.character(values))) next
    order  <- unique(as.character(unlist(kept[[field]])))
    values <- as.character(values)
    md[[field]] <- factor(values, levels = c(order, setdiff(sort(unique(values[!is.na(values)])), order)))
  }
  biom$metadata <- md

  biom
}


#______________________________________________________________________________
#' Write an rbiom object into the file store.
#'
#' Stored files are BIOM 2.1 (HDF5), which has a place for the group
#' colors (`R/colors.R`) and for the order of a categorical field's levels
#' (`write_levels()`). A project whose
#' metadata has a
#' field name HDF5 cannot hold (see `hdf5_problem()`) is stored as
#' bzip2-compressed JSON instead, as every project was before HDF5.
#' `read_biom()` reads either: rbiom tells them apart by their content, so
#' the name in the store, `<sha256>.biom`, does not say which.
#'
#' HDF5 files carry the time each part was written, so the same object
#' stored twice gives two files with different hashes.
#'
#' @param colors  The project's group colors, as from `read_colors()`,
#'                which go into the file with the data (`R/colors.R`). Every
#'                job that writes a new file from an old one passes on the
#'                old file's colors.
#' @return `list(file, hash)`, as from `store_file()`.
#' @noRd
store_biom <- function (ctx, biom, colors) {

  hdf5  <- is.null(hdf5_problem(biom))
  tfile <- tempfile(fileext = if (hdf5) ".h5" else ".json.bz2")
  on.exit(unlink(tfile), add = TRUE)

  write_biom(biom, file = tfile, format = if (hdf5) "hdf5" else "json")
  write_colors(tfile, colors)
  write_levels(tfile, biom)
  entry <- store_file(ctx[['files_dir']], tfile)

  # It is likely to be read again soon.
  cache_put(worker_cache(ctx), paste0("biom_", entry[['hash']]), biom)

  entry
}


#' Why a project cannot be stored as HDF5, or `NULL` if it can. The HDF5
#' BIOM format names each metadata field in a path, so a field name may not
#' hold a `/`; rbiom refuses to write one.
#' @noRd
hdf5_problem <- function (biom) {
  bad <- grep("/", colnames(biom$metadata), fixed = TRUE, value = TRUE)
  if (length(bad) == 0) return (NULL)
  sprintf(paste(
    "atima cannot keep an order of levels or colors in this project, because the name of its metadata field '%s'",
    "has a '/' in it. Replace the metadata with a file in which that field has another name." ), bad[[1]])
}


#______________________________________________________________________________
#' Summary information for the `projects` table.
#' @return list(title, description, n_samples, ...)
#' @noRd
biom_to_details <- function (biom) {

  list(
    title         = biom$id,
    # (The upload's own words: reduced to what a description may have.)
    description   = sanitize_html(pandoc_convert(text = biom$comment, to = 'html', args = '--wrap=none')),
    n_samples     = biom$n_samples,
    n_taxa        = biom$n_otus,
    has_tree      = !is.null(biom$tree),
    meta_colnames = biom$fields )
}


#______________________________________________________________________________
#' A project's data as mieco takes it: counts with samples in rows, the
#' metadata as a data frame with the sample names as row names, the
#' taxonomy and the tree.
#' @return list(counts, metadata, taxonomy, tree)
#' @noRd
biom_parts <- function (biom) {

  metadata <- as.data.frame(biom$metadata, stringsAsFactors = FALSE)
  rownames(metadata) <- as.character(metadata[['.sample']])

  list(
    counts   = Matrix::t(biom$counts),
    metadata = metadata,
    taxonomy = as.data.frame(biom$taxonomy, stringsAsFactors = FALSE),
    tree     = biom$tree )
}


#______________________________________________________________________________
#' What the browser, and the checks in the main process, need to know about
#' a project's data. This is the BIOM-derived part of the front end's
#' `BIOM` variable; `session_biom()` adds the rest in the main process,
#' including the project's state.
#'
#' The lists a control offers that do not depend on the data (metrics,
#' ordination methods, tests) are in the page schema, not here. The names
#' and values in a summary come from the user's file: they are sent as JSON
#' text and must be treated as text by whatever shows them.
#'
#' @return
#' \describe{
#'   \item{`tree`}{Does the project have a phylogenetic tree?}
#'   \item{`n_samples`, `n_features`}{The size of the table.}
#'   \item{`depths`}{Each sample's total, sorted and without repeats: the
#'     depths that would each keep a different set of samples.}
#'   \item{`fields`}{The metadata fields in column order, each
#'     `list(name, class = "categorical", levels, n, n_missing)` or
#'     `list(name, class = "numeric", min, max, n_missing, n_distinct)`:
#'     `n`, the samples of each level; `n_missing`, those without a value;
#'     `n_distinct`, the values a numeric column has; `depth_max`, the
#'     reads of each level's deepest sample; `constant`, the other fields
#'     that are the same in all the samples of each of its values, where it has
#'     repeated ones (`mieco_data()`'s). A categorical field whose
#'     groups have colors of their own also has `colors`, group name to
#'     color, for the groups among `levels` (`R/colors.R`).}
#'   \item{`ranks`}{The taxonomic ranks.}
#'   \item{`taxa`}{For each rank, its taxa, most abundant first.}
#'   \item{`n_taxa`}{For each rank, how many of its taxa some sample has.}
#'   \item{`detected`}{What the data say about themselves: the data type,
#'     the columns' classes, guesses at the roles, a default depth
#'     (`detect_project()`).}
#' }
#' @noRd
biom_summary <- function (biom, colors = list()) {

  D     <- list()
  parts <- biom_parts(biom)
  sums  <- Matrix_row_sums(parts[['counts']])

  D[['tree']]       <- unbox(!is.null(biom$tree))
  D[['n_samples']]  <- unbox(biom$n_samples)
  D[['n_features']] <- unbox(biom$n_otus)
  D[['depths']]     <- sort(unique(as.numeric(sums)))

  # Metadata fields, with their values or range.
  metadata <- biom$metadata
  # Each sample's total, in the metadata's order, for the deepest sample
  # of each level (`depth_max`).
  totals   <- stats::setNames(as.numeric(sums), rownames(parts[['counts']]))
  totals   <- if (".sample" %in% names(metadata)) unname(totals[as.character(metadata[['.sample']])]) else unname(totals)
  if (anyNA(totals)) totals <- NULL

  constant <- lapply(mieco_data(data = metadata)[['columns']], `[[`, "constant")

  D[['fields']] <- lapply(colnames(metadata), function (name) {

    values  <- metadata[[name]]
    missing <- sum(is.na(values))

    if (is.numeric(values)) {
      values <- values[is.finite(values)]
      grad <- field_gradient(colors, name)
      return (c(list(
        name      = unbox(name),
        class     = unbox("numeric"),
        min       = unbox(if (length(values) > 0) min(values) else NA),
        max       = unbox(if (length(values) > 0) max(values) else NA),
        n_missing = unbox(missing),
        n_distinct = unbox(length(unique(values))) ),
        if (!is.null(constant[[name]])) list(constant = constant[[name]]),
        # Its gradient of the project's, where a figure colors by it.
        if (!is.null(grad)) list(gradient = unbox(grad)) ))
    }

    cols   <- field_colors(colors, name, values)
    levels <- if (is.factor(values)) levels(values) else sort(unique(as.character(values[!is.na(values)])))

    # The samples of each level and those without a value, which mieco's
    # rules on a column read (`check_data()`), and the reads of each
    # level's deepest sample: a level that rarefying to a depth keeps.
    in_level <- factor(as.character(values), levels = levels)
    c(
      list(
        name      = unbox(name),
        class     = unbox("categorical"),
        levels    = levels,
        n         = as.integer(table(in_level[!is.na(in_level)])),
        n_missing = unbox(missing),
        depth_max = if (!is.null(totals) && length(totals) == length(values)) as.numeric(vapply(levels, function (l) max(c(-1, totals[which(in_level == l)])), 0)) ),
      if (!is.null(constant[[name]])) list(constant = constant[[name]]),
      # The colors a group without its own is drawn in (`default_group_colors()`).
      list(palette = default_group_colors(length(levels))),
      if (!is.null(cols)) list(colors = lapply(as.list(cols), unbox)),
      # Its groups' symbols of the project's, and those a group without its own is drawn with.
      list(default_symbols = default_group_symbols(length(levels))),
      if (!is.null(sy <- field_symbols(colors, name))) list(symbols = lapply(as.list(sy[intersect(levels, names(sy))]), unbox)) )
  })

  # taxa = list(Phylum = c(...), .otu = c(...), ...), most abundant first.
  D[['ranks']] <- biom$ranks
  D[['taxa']]  <- list()
  rel <- Matrix::colSums(parts[['counts']] / pmax(sums, 1e-300))
  for (rank in biom$ranks) {
    groups <- if (rank == ".otu") names(rel) else as.character(parts[['taxonomy']][[rank]][match(names(rel), parts[['taxonomy']][['.otu']])])
    groups[is.na(groups) | !nzchar(groups)] <- feature_unclassified
    D[['taxa']][[rank]] <- names(sort(tapply(rel, groups, sum), decreasing = TRUE))
    # How many of them some sample has: the features a preparation that
    # keeps every sample, as they are, has at that rank.
    D[['n_taxa']][[rank]] <- unbox(sum(tapply(rel, groups, sum) > 0))
  }

  detected <- detect_project(parts[['counts']], parts[['metadata']])
  D[['detected']] <- list(
    # The rank the features are summed to by default (`auto_rank()`).
    rank      = if (!is.null(r <- auto_rank(parts[['taxonomy']], biom$ranks))) unbox(r),
    data_type = unbox(detected[['data_type']]),
    columns   = lapply(detected[['columns']], unbox),
    roles     = lapply(detected[['roles']], function (x) if (is.list(x)) list(column = unbox(x[['column']]), levels = as.character(x[['levels']])) else as.character(x)),
    depth     = if (!is.null(detected[['depth']])) unbox(detected[['depth']]),
    # For the server only (`state_default_depth()`).
    depths_by = detected[['depths_by']] )
  if (length(D[['detected']][['roles']]) == 0) D[['detected']][['roles']] <- structure(list(), names = character(0))

  return (D)
}

# What a feature with no name at a rank is grouped under: the name
# `mieco::count_rollup()` gives that group, so that the summary's taxa are
# the features of the table summed to a rank.
feature_unclassified <- "Unassigned"


#' The rank the features are summed to by default: of the taxonomy's ranks
#' other than the features themselves, the one with the most distinct
#' values (missing and empty ones not counted); between two with as many,
#' the finer (the later). NULL when the taxonomy has no rank but the
#' features.
#' @param taxonomy  The taxonomy, a data frame with `.otu` and a column a rank.
#' @param ranks     The ranks, coarsest first (`.otu` among them).
#' @noRd
auto_rank <- function (taxonomy, ranks) {
  ranks <- setdiff(intersect(as.character(ranks), names(taxonomy)), ".otu")
  if (length(ranks) == 0) return (NULL)
  n <- vapply(ranks, function (r) {
    v <- as.character(taxonomy[[r]])
    length(unique(v[!is.na(v) & nzchar(trimws(v))]))
  }, numeric(1))
  if (max(n) < 1) return (NULL)
  ranks[[max(which(n == max(n)))]]
}


#' The cached summary of a stored file. The number in the key is the
#' version of the summary's layout; change it when `biom_summary()` returns
#' something different.
#' @param file  The stored file: its path or its name in the store.
#' @noRd
cached_summary <- function (ctx, file, biom = NULL, colors = NULL) {
  key <- sprintf("data16_%s", sub("\\.biom$", "", basename(file)))
  with_cache(worker_cache(ctx), key, biom_summary(
    biom   = biom %||% read_biom(ctx, stored_path(ctx, file)),
    colors = colors %||% read_colors(stored_path(ctx, file)) ))
}


#' The path of a stored file, given its path or its name in the store.
#' @noRd
stored_path <- function (ctx, file) {
  if (file.exists(file)) file else file.path(ctx[['files_dir']], basename(file))
}


#' Store a changed project and summarise it: the common ending of every job
#' that changes a project's data.
#' @param colors  The group colors the file keeps; see `store_biom()`.
#' @return list(file, data)
#' @noRd
store_project <- function (ctx, biom, colors) {
  file <- store_biom(ctx, biom, colors)
  list(
    file = file,
    data = cached_summary(ctx, file[['file']], biom, colors) )
}


#______________________________________________________________________________
# Jobs. Each `work_*()` function is one kind of job.
#______________________________________________________________________________


#' The summary of a project's data.
#' @return list(data)
#' @noRd
work_summary <- function (ctx, file) {
  worker_init(ctx)
  list(data = cached_summary(ctx, file))
}


#' The summary plus the values for the `projects` table, for saving.
#' @return list(data, details)
#' @noRd
work_details <- function (ctx, file) {
  worker_init(ctx)
  list(
    data    = cached_summary(ctx, file),
    details = biom_to_details(read_biom(ctx, file)) )
}


#______________________________________________________________________________
#' Turn an uploaded file into a project's stored file.
#'
#' What the file may be, how it is read and what the user is told when it
#' cannot be: see `R/import.R`. Counts that are not whole numbers are kept
#' as they are: the project's data type says what they are
#' (`R/project-state.R`).
#'
#' @param infile    The uploaded file.
#' @param title     A title to use instead of the one inside the file.
#' @param filename  The name the file had on the user's computer, for
#'                  messages about it.
#' @return list(file, data, details, depth, notes). `notes` is what the
#'         user should know about a file that was read: columns that were
#'         ignored, a tree that was left out.
#' @noRd
work_import <- function (ctx, infile, title = NULL, filename = NULL) {

  worker_init(ctx)

  read <- read_upload(infile, import_cleaner(ctx, infile, filename))

  c(
    import_biom(ctx, read[['biom']], infile, title),
    list(notes = read[['notes']]) )
}


#______________________________________________________________________________
#' Turn a dataset that has just been read into the stored file of a new
#' project. `work_import()` does this for an upload; the legacy import does
#' it for a project rebuilt from an older atima's database.
#'
#' @param biom   The dataset, an rbiom object.
#' @param orig   The file it came from, for the group colors an HDF5 file
#'               that atima wrote keeps.
#' @param depth  A rarefaction depth the project was kept at before, for
#'               its preparation. A depth no sample reaches is dropped.
#' @return `list(file, data, details, depth)`: `depth` is `depth` if the
#'         data can be rarefied to it, else `NULL`.
#' @noRd
import_biom <- function (ctx, biom, orig, title = NULL, depth = NULL) {

  biom$sequences <- NULL
  if (!is.null(title)) biom$id <- title

  if (biom$n_samples == 0 || biom$n_otus == 0)
    stop_user("This file has no counts: it needs at least one sample and one feature.")

  colors <- read_colors(orig)
  colors <- colors[intersect(names(colors), biom$fields)]

  stored <- store_project(ctx, biom, colors)

  if (!is.null(depth)) {
    whole <- identical(as.character(stored[['data']][['detected']][['data_type']]), "counts")
    if (!whole || depth < 1 || depth > max(stored[['data']][['depths']])) depth <- NULL
  }

  c(stored, list(details = biom_to_details(biom), depth = if (!is.null(depth)) as.integer(depth)))
}


#' Import one of the BIOM files that come with atima (`db_seed()`). A copy
#' is read, so that the installed file is never touched.
#' @noRd
work_bundled <- function (ctx, file) {

  stopifnot(is_scalar_character(file), endsWith(file, ".biom"), file.exists(file))

  infile <- tempfile(fileext = ".biom")
  on.exit(unlink(infile), add = TRUE)
  stopifnot(file.copy(file, infile))

  work_import(ctx, infile, filename = basename(file))
}


#______________________________________________________________________________
#' Replace a project's metadata, taxonomy or tree with an uploaded file.
#'
#' Samples the new metadata does not list, and OTUs the new taxonomy does
#' not list, leave the project; the notes say which. The colors of fields
#' the new metadata does not have go with them.
#'
#' @param filename  The name the file had on the user's computer, for
#'                  messages about it.
#' @param check     Only say what the file would change (`component_changes()`),
#'                  storing nothing.
#' @return list(file, data, notes); with `check`, list(changes, had): `had`,
#'         whether the project had this part before.
#' @noRd
work_component <- function (ctx, file, component, infile, filename = NULL, check = FALSE) {

  worker_init(ctx)

  # A copy, so that a file that is refused leaves the cached object alone.
  before <- read_biom(ctx, file)
  biom   <- before$clone()
  notes  <- replace_component(biom, component, infile, import_cleaner(ctx, infile, filename))

  if (isTRUE(check))
    return (list(changes = component_changes(before, biom, component), had = component_had(before, component)))

  colors <- read_colors(file)
  colors <- colors[names(colors) %in% names(biom$metadata)]

  c(store_project(ctx, biom, colors), list(notes = notes))
}


#' Did a dataset have this part: metadata columns besides the sample
#' names, a taxonomy of more than the OTU names, a tree?
#' @noRd
component_had <- function (biom, component) {
  switch(
    EXPR     = component,
    metadata = ncol(biom$metadata) > 1,
    taxonomy = ncol(biom$taxonomy) > 1,
    tree     = !is.null(biom$tree) )
}


#' What replacing a part of a dataset took away: the samples and features
#' it no longer has (the first ten of each, and how many), and the
#' metadata columns or taxonomic ranks it no longer has.
#' @param before,after  The dataset before and after (rbiom objects).
#' @noRd
component_changes <- function (before, after, component) {

  lost_samples  <- setdiff(before$samples, after$samples)
  lost_features <- setdiff(before$otus, after$otus)
  cols <- switch(
    EXPR     = component,
    metadata = setdiff(names(before$metadata), c(".sample", names(after$metadata))),
    taxonomy = setdiff(names(before$taxonomy), c(".otu", names(after$taxonomy))),
    character(0) )

  list(
    n_samples_before  = unbox(length(before$samples)),
    n_samples_after   = unbox(length(after$samples)),
    n_samples_lost    = unbox(length(lost_samples)),
    samples_lost      = utils::head(lost_samples, 10),
    n_features_before = unbox(length(before$otus)),
    n_features_after  = unbox(length(after$otus)),
    n_features_lost   = unbox(length(lost_features)),
    features_lost     = utils::head(lost_features, 10),
    columns_lost      = as.character(cols) )
}


#______________________________________________________________________________
#' Draw a project's tree with mieco's `plot_tree()`, as a PNG.
#'
#' A rectangular layout with every tip's name grows tall enough for the
#' names to be read; the others are square.
#' @param type    One of mieco's layouts (`tree_types()`).
#' @param labels  `auto`, `all` or `none` (`plot_tree()`'s `labels`: `NULL`,
#'                `TRUE`, `FALSE`).
#' @return list(n_tips)
#' @noRd
work_tree_plot <- function (ctx, src, dest, type, labels) {

  worker_init(ctx)

  biom <- read_biom(ctx, src)
  tree <- biom$tree
  if (is.null(tree)) stop_user("This project has no phylogenetic tree.")

  n     <- length(tree$tip.label)
  named <- labels == "all" || (labels == "auto" && n <= 60)
  wide  <- type %in% c("phylogram", "cladogram", "slanted")
  tall  <- type == "dendrogram"
  size  <- list(width = 1100, height = 900)
  if (named && wide) size[['height']] <- min(max(900, 14 * n), 12000)
  if (named && tall) size[['width']]  <- min(max(1100, 14 * n), 12000)
  if (type %in% c("circular", "radial", "unrooted")) size <- list(width = 1000, height = 1000)

  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  # mieco's own error (a tree it cannot draw so) is the user's to read, as
  # a page's step's is (`run_captured()`); not a server error.
  atomic_write(dest, function (tmp) draw_figure(tmp, c(list(format = "png", ratio = 1), size), function () {
    out <- run_captured(function () mieco::plot_tree(tree, type = type, labels = switch(labels, auto = NULL, all = TRUE, none = FALSE)))
    if (!is.null(out[['error']])) stop_user("The tree could not be drawn: ", out[['error']])
  }))
  writeLines(as.character(n), paste0(dest, ".tips"))

  list(n_tips = n)
}


#______________________________________________________________________________
#' Switch a metadata column between numeric and categorical.
#' @return list(file, data)
#' @noRd
work_change_class <- function (ctx, file, col_num) {

  worker_init(ctx)

  biom <- read_biom(ctx, file)$clone()
  md   <- biom$metadata

  if (col_num > ncol(md))
    stop_user("There is no metadata column ", col_num, ".")

  if (is.numeric(md[[col_num]])) {
    md[[col_num]] <- as_categories(md[[col_num]])
  } else {
    md[[col_num]] <- as.numeric(as.character(md[[col_num]]))
  }

  biom$metadata <- md

  store_project(ctx, biom, read_colors(file))
}


#______________________________________________________________________________
#' A project as a phyloseq object, built from its parts: the counts (taxa in
#' rows), the sample metadata, the taxonomy under its own rank names, and
#' the tree and sequences where the project has them.
#'
#' Built here rather than through a BIOM file, which loses the rank names
#' (they come back as Rank1, Rank2, ...) and needs more packages to read.
#'
#' @param biom  An rbiom object.
#' @return A phyloseq object.
#' @noRd
as_phyloseq <- function (biom) {

  ps  <- function (name) utils::getFromNamespace(name, "phyloseq")
  ids <- biom$otus

  parts <- list(ps("otu_table")(as.matrix(biom$counts)[ids, , drop = FALSE], taxa_are_rows = TRUE))

  metadata <- as.data.frame(biom$metadata, stringsAsFactors = FALSE)
  if (ncol(metadata) > 1) {
    rownames(metadata) <- metadata[['.sample']]
    parts <- c(parts, list(ps("sample_data")(metadata[, setdiff(colnames(metadata), ".sample"), drop = FALSE])))
  }

  taxonomy <- as.data.frame(biom$taxonomy, stringsAsFactors = FALSE)
  ranks    <- setdiff(colnames(taxonomy), ".otu")
  if (length(ranks) > 0) {
    taxa <- as.matrix(taxonomy[match(ids, taxonomy[['.otu']]), ranks, drop = FALSE])
    storage.mode(taxa) <- "character"
    dimnames(taxa)     <- list(ids, ranks)
    parts <- c(parts, list(ps("tax_table")(taxa)))
  }

  if (!is.null(biom$tree)) parts <- c(parts, list(biom$tree))

  if (!is.null(biom$sequences) && requireNamespace("Biostrings", quietly = TRUE)) {
    seqs  <- biom$sequences
    parts <- c(parts, list(utils::getFromNamespace("DNAStringSet", "Biostrings")(seqs[intersect(ids, names(seqs))])))
  }

  do.call(ps("phyloseq"), parts)
}


#______________________________________________________________________________
#' Write part of a project to a file the browser can download.
#'
#' @param src    The stored BIOM file to export from.
#' @param dest   The file to write.
#' @param what,format  See `api_export()`.
#' @param title,description  Written into an exported BIOM file.
#' @param depth  For `xlsx`: the depth of the workbook's rarefied sheets,
#'               the project's preparation depth or its default.
#' @return `NULL`
#' @noRd
work_export <- function (ctx, src, dest, what, format, title, description, depth = NULL) {

  worker_init(ctx)

  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)

  biom <- read_biom(ctx, src)

  if (what == "tree" && is.null(biom$tree))
    stop_user("This project has no phylogenetic tree.")

  # What rbiom refuses is reported in its own words.
  with_user_errors("The export could not be made.", atomic_write(dest, function (tmp) switch(
    EXPR     = what,
    metadata = write_table(biom$metadata, tmp, format),
    taxonomy = write_table(biom$taxonomy, tmp, format),
    tree     = write_tree(biom$tree, tmp),
    biom     = write_biom_colors(annotate_biom(biom, title, description), tmp, format, read_colors(src)),
    xlsx     = export_xlsx(annotate_biom(biom, title, description), tmp, depth),
    qiime2   = export_zip(biom, tmp, what, title),
    mothur   = export_zip(biom, tmp, what, title),
    counts   = rbiom::write_counts(biom, tmp, col.names = NA),
    phyloseq = saveRDS(as_phyloseq(biom), tmp),
    se       = saveRDS(rbiom::convert_to_SE(biom), tmp),
    tse      = saveRDS(rbiom::convert_to_TSE(biom), tmp) )))

  NULL
}


#' A table as CSV, or with `format` `"tab"` as tab-separated text (no
#' quotes, as an upload of a replacement reads it).
#' @noRd
write_table <- function (x, file, format = "csv") {
  if (identical(format, "tab")) utils::write.table(x, file, sep = "\t", quote = FALSE, row.names = FALSE, na = "")
  else utils::write.csv(x, file, row.names = FALSE)
}


#______________________________________________________________________________
#' Write a project as the set of files QIIME 2 or mothur reads, in one zip
#' file, with a note that says what each file is.
#'
#' rbiom writes text files: counts always; metadata, taxonomy, a tree and
#' sequences where the data has them. (A stored project has no sequences:
#' `import_biom()` does not keep them.)
#' @param file   The zip file to write. It need not end in `.zip`.
#' @param kind   `"qiime2"` or `"mothur"`.
#' @param title  The project's title, for the note.
#' @noRd
export_zip <- function (biom, file, kind, title) {

  dir <- tempfile(pattern = paste0(kind, "_"))
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)

  prefix <- paste0(kind, "_")
  writer <- if (kind == "qiime2") write_qiime2 else write_mothur
  writer(biom, dir, prefix)
  if (kind == "mothur") mothur_taxonomy_names(dir, prefix)

  writeLines(
    text     = export_readme(kind, title, prefix, list.files(dir)),
    con      = file.path(dir, paste0(prefix, "README.txt")),
    useBytes = TRUE )

  # The files alone, without the directory they were written in.
  zip::zip(file, list.files(dir), root = dir, mode = "cherry-pick")
}


#' rbiom 3.1.0 numbers the OTUs of a mothur taxonomy file (1, 2, ...)
#' where the count table names them, and leaves out the semicolon mothur
#' ends each taxonomy with. The rows are in the count table's order, so
#' the names are taken from there.
#' @noRd
mothur_taxonomy_names <- function (dir, prefix) {

  tax_file    <- file.path(dir, paste0(prefix, "taxonomy.tsv"))
  counts_file <- file.path(dir, paste0(prefix, "counts.tsv"))
  if (!file.exists(tax_file) || !file.exists(counts_file)) return (invisible())

  read <- function (f) utils::read.delim(f, check.names = FALSE, colClasses = "character", quote = "", na.strings = character(0))
  tax  <- read(tax_file)
  otus <- read(counts_file)[[1]]
  if (nrow(tax) != length(otus) || !all(tax[['OTU']] == as.character(seq_along(otus)))) return (invisible())

  tax[['OTU']]      <- otus
  tax[['Taxonomy']] <- ifelse(endsWith(tax[['Taxonomy']], ";"), tax[['Taxonomy']], paste0(tax[['Taxonomy']], ";"))
  utils::write.table(tax, tax_file, sep = "\t", quote = FALSE, row.names = FALSE, fileEncoding = "UTF-8")
  invisible()
}


#' The note that goes into an `export_zip()` file.
#' @param files  The names of the files rbiom wrote.
#' @return Lines of text.
#' @noRd
export_readme <- function (kind, title, prefix, files) {

  about <- switch(
    EXPR   = kind,
    qiime2 = c(
      counts.tsv   = "Counts: one row for each OTU, one column for each sample.",
      metadata.tsv = "Sample metadata, with the '#q2:types' line that says which columns are numbers.",
      taxonomy.tsv = "The taxonomy of each OTU ('Feature ID', 'Taxon', 'Confidence').",
      tree.nwk     = "The phylogenetic tree, in Newick format.",
      seqs.fna     = "The sequence of each OTU, in FASTA format." ),
    mothur = c(
      counts.tsv   = "A count table: one row for each OTU, its total, then one column for each sample.",
      metadata.tsv = "Sample metadata. The first column, 'group', holds the sample names.",
      taxonomy.tsv = "The taxonomy of each OTU ('OTU', 'Size', 'Taxonomy').",
      tree.nwk     = "The phylogenetic tree, in Newick format.",
      seqs.fna     = "The sequence of each OTU, in FASTA format." ))

  names(about) <- paste0(prefix, names(about))
  about        <- about[names(about) %in% files]

  # QIIME 2 keeps data in artifacts (.qza), which only QIIME 2 can make.
  steps <- c(
    counts.tsv = paste0(
      "  biom convert -i ", prefix, "counts.tsv -o ", prefix, "counts.biom --table-type \"OTU table\" --to-hdf5\n",
      "  qiime tools import --type 'FeatureTable[Frequency]' --input-format BIOMV210Format",
      " --input-path ", prefix, "counts.biom --output-path table.qza" ),
    taxonomy.tsv = paste0(
      "  qiime tools import --type 'FeatureData[Taxonomy]' --input-format TSVTaxonomyFormat",
      " --input-path ", prefix, "taxonomy.tsv --output-path taxonomy.qza" ),
    tree.nwk = paste0(
      "  qiime tools import --type 'Phylogeny[Rooted]'",
      " --input-path ", prefix, "tree.nwk --output-path tree.qza" ),
    seqs.fna = paste0(
      "  qiime tools import --type 'FeatureData[Sequence]'",
      " --input-path ", prefix, "seqs.fna --output-path seqs.qza" ))
  steps <- steps[paste0(prefix, names(steps)) %in% files]

  enc2utf8(c(
    paste0(title, ": files for ", if (kind == "qiime2") "QIIME 2" else "mothur"),
    paste0("Written by atima with rbiom ", as.character(packageVersion("rbiom")), "."),
    "",
    paste0(format(names(about)), "  ", about),
    if (kind == "qiime2") c(
      "",
      "QIIME 2 reads the metadata file as it is. The others become QIIME 2",
      "artifacts with these commands, run where QIIME 2 is installed:",
      "",
      unname(steps) )))
}


#' Write a project as an Excel workbook: counts, rarefied counts, metadata,
#' alpha diversity, taxonomy, and abundances at each rank.
#' @param file   The file to write. It need not end in `.xlsx`.
#' @param depth  The rarefaction depth for the rarefied sheets, or `NULL`
#'               for none.
#' @noRd
export_xlsx <- function (biom, file, depth) {

  # openxlsx picks the format from the file's extension.
  xlsx <- tempfile(fileext = ".xlsx")
  on.exit(unlink(xlsx), add = TRUE)

  write_xlsx(biom, xlsx, depth = depth)
  file.copy(xlsx, file, overwrite = TRUE)
}


#' Put a project's current title and description into its BIOM object.
#'
#' The description was reduced to harmless formatting when it was saved. It is
#' again here, since pandoc fetches the address of an `<iframe>` in the HTML
#' that it reads.
#' @noRd
annotate_biom <- function (biom, title, description) {
  biom$id      <- title
  biom$comment <- paste0(collapse = '\n', pandoc_convert(
    text = sanitize_html(description), from = 'html', to = 'markdown' ))
  biom
}


#______________________________________________________________________________
#' Write a project's BIOM file in the format a download asked for.
#'
#' @param src   The stored BIOM file.
#' @param dir   A directory for the result.
#' @param file  `full.<tab|json|hdf5>[.gz|.bz2]`.
#' @return list(path)
#' @noRd
work_download <- function (ctx, src, dir, file, title, description) {

  worker_init(ctx)

  format <- strsplit(file, ".", fixed = TRUE)[[1]][[2]]
  biom   <- annotate_biom(read_biom(ctx, src), title, description)

  # The extension tells rbiom which compression to use.
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  path <- tempfile(pattern = "download_", tmpdir = dir, fileext = sub("^[a-z]+", "", file))
  with_user_errors("The file could not be written.", write_biom_colors(biom, path, format, read_colors(src)))

  list(path = path)
}


#' Write a BIOM file for the user, with the project's group colors if it
#' is HDF5 and not compressed: atima reads them again when the file is
#' uploaded as a new project (`import_biom()`).
#' @param colors  As from `read_colors()`.
#' @noRd
write_biom_colors <- function (biom, path, format, colors) {
  write_biom(biom, path, format = format)
  write_colors(path, colors)
  write_levels(path, biom)
}


#______________________________________________________________________________
#' One page of a project's metadata or taxonomy table.
#' @return list(draw, recordsTotal, recordsFiltered, data)
#' @noRd
work_table_page <- function (ctx, src, what, draw, start, length, search, order) {
  worker_init(ctx)
  dt_page(read_biom(ctx, src)[[what]], draw, start, length, search, order)
}


#' The header rows of a project's metadata or taxonomy table.
#' @return list(html)
#' @noRd
work_table_head <- function (ctx, src, what) {
  worker_init(ctx)
  df <- read_biom(ctx, src)[[what]]
  list(html = unbox(if (what == "metadata") metadata_thead(df) else taxonomy_thead(df)))
}






#______________________________________________________________________________
#' Make a metadata field numeric or categorical, by name.
#'
#' A field can only become numeric if every value it has is a number, which
#' is the rule the browser's metadata table applies before it offers the
#' choice.
#'
#' @param field  The field's name.
#' @param type   `"numeric"` or `"categorical"`.
#' @return list(file, data)
#' @noRd
work_field_type <- function (ctx, file, field, type) {

  worker_init(ctx)

  biom <- read_biom(ctx, file)$clone()
  md   <- biom$metadata

  if (!is_one_of(field, setdiff(colnames(md), ".sample")))
    stop_user("This project has no metadata field called '", log_truncate(field, 60L), "'.")

  values <- md[[field]]

  if (identical(type, "numeric") == is.numeric(values))
    stop_user("The field '", field, "' is ", type, " already.")

  if (type == "numeric") {
    text <- as.character(values)
    if (!all(is.na(text) | grepl("^[+-]?([0-9]+[.]?[0-9]*|[.][0-9]+)$", text)))
      stop_user("The field '", field, "' has values that are not numbers, so it cannot be numeric.")
    md[[field]] <- as.numeric(text)
  } else {
    md[[field]] <- as_categories(values)
  }

  biom$metadata <- md

  store_project(ctx, biom, read_colors(file))
}


#' Numbers made categories, in the order of the numbers: "2" before "10",
#' where the alphabet would put "10" first.
#' @noRd
as_categories <- function (values) {
  factor(as.character(values), levels = unique(as.character(sort(unique(values)))))
}


#______________________________________________________________________________
#' Set the order of a categorical metadata field's levels. Every figure
#' follows it: the groups along an axis, in a legend, in facets.
#'
#' The order is kept in the stored HDF5 file (`write_levels()`).
#'
#' @param field   The field's name.
#' @param levels  The levels in the order wanted. Levels left out follow
#'                the ones given, in the order they had.
#' @return list(file, data, levels): `levels` is the new order.
#' @noRd
work_level_order <- function (ctx, file, field, levels) {

  worker_init(ctx)

  biom <- read_biom(ctx, file)$clone()
  md   <- biom$metadata

  if (!is_one_of(field, setdiff(colnames(md), ".sample")))
    stop_user("This project has no metadata field called '", log_truncate(field, 60L), "'.")

  values <- md[[field]]

  if (is.numeric(values))
    stop_user("The field '", field, "' is numeric. Make it categorical first; then its values can be put in order.")

  if (!is.null(why <- hdf5_problem(biom)))
    stop_user(why)

  before  <- levels(as.factor(values))
  unknown <- setdiff(levels, before)

  if (length(unknown) > 0)
    stop_user("The field '", field, "' has no value '", log_truncate(unknown[[1]], 60L), "'.")

  after <- c(levels, setdiff(before, levels))

  if (identical(after, before))
    stop_user("The values of '", field, "' are in this order already.")

  md[[field]]   <- factor(as.character(values), levels = after)
  biom$metadata <- md

  c(store_project(ctx, biom, read_colors(file)), list(levels = after))
}


#______________________________________________________________________________
#' Give the groups of a categorical metadata field colors of their own,
#' which figures colored by that field then use. They are keyed by the
#' group's name, so the order of the levels does not matter; see
#' `R/colors.R` for where they are kept.
#'
#' Only the colors change: the file is written again with the same data.
#'
#' @param field   The field's name.
#' @param colors  Group name to color, as from `check_group_colors()`.
#'                Groups left out keep the color they had, if any.
#' @param reset   Remove the field's colors first.
#' @return list(file, data, colors): `colors` is what the field's groups
#'         now have, in the order of its levels.
#' @noRd
work_group_colors <- function (ctx, file, field, colors = character(0), reset = FALSE, gradient = NULL, symbols = NULL) {

  worker_init(ctx)

  biom <- read_biom(ctx, file)
  md   <- biom$metadata

  if (!is_one_of(field, setdiff(colnames(md), ".sample")))
    stop_user("This project has no metadata field called '", log_truncate(field, 60L), "'.")

  values <- md[[field]]

  # A numeric field's gradient ("" takes it away): kept with the colors.
  if (!is.null(gradient)) {
    if (!is.numeric(values))
      stop_user("The field '", field, "' is categorical: its groups are given colors, not a gradient.")
    if (!is.null(why <- hdf5_problem(biom))) stop_user(why)
    known <- vapply(gradient_choices(), function (g) as.character(g[['id']]), "")
    if (nzchar(gradient) && !gradient %in% known)
      stop_user("There is no gradient called '", log_truncate(gradient, 40L), "'.")
    all_colors <- read_colors(file)
    grads      <- all_colors[[gradients_key]] %||% character(0)
    grads      <- grads[setdiff(names(grads), field)]
    if (nzchar(gradient)) grads[[field]] <- gradient
    all_colors[[gradients_key]] <- if (length(grads) > 0) grads
    return (c(store_project(ctx, biom, all_colors), list(gradient = if (nzchar(gradient)) gradient)))
  }

  if (is.numeric(values))
    stop_user("The field '", field, "' is numeric. Make it categorical first; then its groups can be given colors.")

  # Its groups' symbols (none: take them away), kept with the colors.
  if (!is.null(symbols)) {
    if (!is.null(why <- hdf5_problem(biom))) stop_user(why)
    groups <- if (is.factor(values)) levels(values) else sort(unique(as.character(values[!is.na(values)])))
    if (length(unknown <- setdiff(names(symbols), groups)) > 0)
      stop_user("The field '", field, "' has no value '", log_truncate(unknown[[1]], 60L), "'.")
    all_colors <- read_colors(file)
    syms <- all_colors[[symbols_key]] %||% list()
    syms[[field]] <- if (length(symbols) > 0) symbols
    all_colors[[symbols_key]] <- if (length(Filter(length, syms)) > 0) Filter(length, syms)
    return (c(store_project(ctx, biom, all_colors), list(symbols = symbols)))
  }

  if (!is.null(why <- hdf5_problem(biom)))
    stop_user(why)

  groups  <- if (is.factor(values)) levels(values) else sort(unique(as.character(values[!is.na(values)])))
  unknown <- setdiff(names(colors), groups)

  if (length(unknown) > 0)
    stop_user("The field '", field, "' has no value '", log_truncate(unknown[[1]], 60L), "'.")

  if (length(colors) == 0 && !isTRUE(reset))
    stop_user("Give a color for at least one group of '", field, "', or reset its colors.")

  all_colors <- read_colors(file)
  before     <- all_colors[[field]] %||% character(0)
  after      <- if (isTRUE(reset)) character(0) else before
  after[names(colors)] <- unname(colors)
  after      <- after[c(intersect(groups, names(after)), setdiff(names(after), groups))]

  same <- length(after) == length(before) && all(names(after) %in% names(before)) &&
    identical(unname(after), unname(before[names(after)]))

  if (same)
    stop_user(
      if (length(after) == 0) paste0("The groups of '", field, "' have no colors of their own to remove.")
      else paste0("The groups of '", field, "' have these colors already.") )

  all_colors[[field]] <- if (length(after) > 0) after

  c(store_project(ctx, biom, all_colors), list(colors = after))
}


#______________________________________________________________________________
#' The stored file of a project that holds only some of another project's
#' samples.
#'
#' @param subset_args  The samples to keep; see `subset_biom()`.
#' @param checked      Was `subset_args` checked against the project in the
#'                     main process?
#' @return list(file, data)
#' @noRd
work_subset <- function (ctx, file, subset_args, checked = TRUE) {

  worker_init(ctx)

  if (!isTRUE(checked))
    subset_args <- tryCatch(
      expr  = check_subset_args(subset_args, cached_summary(ctx, file)),
      error = function (e) stop_arg("samples", e) )

  biom <- subset_biom(read_biom(ctx, file), subset_args)

  if (biom$n_samples == 0)
    stop_user("No samples match `samples`, so there is nothing to copy.")

  store_project(ctx, biom, read_colors(file))
}


#______________________________________________________________________________
#' Change a saved project's data, for a tool an AI app called.
#'
#' The browser changes a working copy and saves it later; a tool changes
#' the saved project in one go. So besides the new file this returns the
#' values the `projects` table keeps about it.
#'
#' @param what  `"field_type"`, `"levels"`, `"colors"`, `"component"` or
#'              `"subset"`.
#' @param args  The arguments of that change, by name.
#' @return `list(file, data, details)`.
#' @noRd
work_edit <- function (ctx, file, what, args = list()) {

  worker_init(ctx)

  out <- switch(
    EXPR       = what,
    field_type = work_field_type(ctx, file, args[['field']], args[['type']]),
    levels     = work_level_order(ctx, file, args[['field']], args[['levels']]),
    colors     = work_group_colors(ctx, file, args[['field']], args[['colors']], args[['reset']]),
    component  = work_component(ctx, file, args[['component']], args[['infile']], args[['filename']]),
    subset     = work_subset(ctx, file, args[['subset_args']], args[['checked']]),
    stop("Unknown kind of edit: ", what) )

  out[['details']] <- biom_to_details(read_biom(ctx, file.path(ctx[['files_dir']], out[['file']][['file']])))
  out
}
