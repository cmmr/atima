# What every file of data-raw/public_projects/ uses. See ../public_projects.r.

library(rbiom)
options(timeout = max(3600, getOption('timeout')))

out_dir <- file.path('inst', 'projects')
stopifnot(dir.exists('R'), file.exists('DESCRIPTION'))
dir.create(out_dir, showWarnings = FALSE)

cc_by <- '[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)'
doi   <- function (x) sprintf('[doi:%s](https://doi.org/%s)', x, x)
bioproject <- function (x)
  sprintf('NCBI SRA BioProject [%s](https://www.ncbi.nlm.nih.gov/bioproject/%s)', x, x)
mieco_case <- function (name, title) sprintf(
  'the mieco case study [%s](https://cmmr.github.io/mieco/articles/%s.html) repeats the paper\'s analyses step by step',
  title, name )


# A project's description, in Markdown: what the data are, then the credits.
# Each argument is one piece of text; NULL leaves its line out.
describe <- function (about, publication = NULL, data = NULL, reads = NULL, reproduced = NULL) {
  item <- function (label, text)
    if (!is.null(text)) sprintf('- **%s:** %s', label, paste(text, collapse = ' '))
  paste(
    paste(about, collapse = ' '),
    paste(c(
      item('Publication', publication),
      item('Data',        data),
      item('Raw reads',   reads),
      item('Reproduced',  reproduced) ), collapse = '\n'),
    sep = '\n\n' )
}


# Download a file, check it, and return its local path. figshare sends
# its downloads on to Amazon S3, which now and then refuses a connection.
# With the environment variable ATIMA_PROJECTS_CACHE set to a directory,
# a file is downloaded once and kept there.
fetch <- function (url, md5 = NULL) {
  cache <- Sys.getenv('ATIMA_PROJECTS_CACHE')
  path  <- if (nzchar(cache)) {
    dir.create(cache, showWarnings = FALSE, recursive = TRUE)
    file.path(cache, paste0(rlang::hash(url), '-', gsub('[^A-Za-z0-9._-]', '_', sub('\\?.*$', '', basename(url)))))
  } else tempfile()
  if (!file.exists(path)) {
    part <- paste0(path, '.part')
    for (try in 1:3) {
      ok <- tryCatch(download.file(url, part, mode = 'wb', quiet = TRUE) == 0, error = function (e) FALSE)
      if (ok) break
      if (try == 3) stop('Could not download ', url)
      Sys.sleep(5)
    }
    file.rename(part, path)
  }
  if (!is.null(md5)) stopifnot(identical(unname(tools::md5sum(path)), md5))
  path
}


# Write a project's file. `counts` has features in rows and samples in
# columns; `metadata` has the sample names as row names. Features with no
# reads in the samples kept are left out. `folder` is the public collection
# to list it in: 'Soil' or, nested, 'Soil/Panama', with underscores for
# spaces.
save_project <- function (key, counts, metadata, id, comment, taxonomy = NULL, tree = NULL, folder = NULL) {

  stopifnot(grepl('^[a-z0-9][a-z0-9\\-]{2,18}[a-z0-9]$', key), nchar(id) <= 100)
  stopifnot(setequal(colnames(counts), rownames(metadata)))

  counts <- counts[rowSums(counts) > 0, , drop = FALSE]
  if (!is.null(taxonomy)) taxonomy <- taxonomy[rownames(counts), , drop = FALSE]

  metadata <- data.frame(
    .sample = rownames(metadata), metadata,
    check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL )

  biom <- as_rbiom(list(
    counts   = counts,
    metadata = metadata,
    taxonomy = if (!is.null(taxonomy)) cbind(.otu = rownames(taxonomy), taxonomy),
    tree     = tree,
    id       = id,
    comment  = comment ))

  # rbiom drops the tips of features that are not in the table.
  if (!is.null(tree)) stopifnot(!is.null(biom$tree))

  write_project(key, biom, folder)
}

write_project <- function (key, biom, folder = NULL) {
  dir  <- if (is.null(folder)) out_dir else file.path(out_dir, folder)
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  file <- file.path(dir, paste0(key, '.biom'))
  write_biom(biom, file, format = 'hdf5', overwrite = TRUE)
  message(sprintf('%-18s %4d samples %6d features%s  %5.0f KB',
    key, biom$n_samples, biom$n_otus, if (is.null(biom$tree)) '' else ' + tree',
    file.size(file) / 1024 ))
  invisible(biom)
}


# List every project file in inst/projects/index.tsv: its path there, its
# size in bytes and its MD5. A server that is asked to (`public_projects =
# TRUE`) reads this list from atima's GitHub repository and downloads the
# files it has not had (`remote_projects()` in R/db.R).
write_index <- function () {
  rel   <- sort(list.files(out_dir, pattern = '\\.biom$', recursive = TRUE))
  index <- data.frame(
    path  = rel,
    bytes = file.size(file.path(out_dir, rel)),
    md5   = unname(tools::md5sum(file.path(out_dir, rel))) )
  con <- file(file.path(out_dir, 'index.tsv'), 'wb')
  on.exit(close(con))
  write.table(index, con, sep = '\t', quote = FALSE, row.names = FALSE, eol = '\n')
  message(sprintf('index.tsv: %d projects, %.1f MB', nrow(index), sum(index$bytes) / 1024^2))
}
