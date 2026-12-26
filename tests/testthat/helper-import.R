# Uploads of every kind, for test-import.R.

# A QIIME 2 artifact kept in git; see fixtures/uploads/make.R.
upload_fixture <- function (name) testthat::test_path("fixtures", "uploads", name)


# The dataset the artifacts were made from: eight samples, thirty OTUs, a
# tree, four metadata fields.
upload_biom <- function () {
  biom <- rbiom::hmp50[1:8]$clone()
  keep <- names(sort(rowSums(as.matrix(biom$counts)), decreasing = TRUE))[1:30]
  biom$counts <- biom$counts[keep, ]
  biom
}


# What a worker needs to import files, in a temporary directory, and
# shorthands for the jobs. A file is handed over as the server keeps an
# upload: under a random name with no extension.
local_import <- function (env = parent.frame()) {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  dir <- withr::local_tempdir(pattern = "atima_import_", .local_envir = env)
  for (sub in c("files", "cache", "temp")) dir.create(file.path(dir, sub))

  ctx <- list(files_dir = file.path(dir, "files"), cache_dir = file.path(dir, "cache"), cache_size = 1e8, cpus = 1L)

  upload <- function (file) {
    infile <- tempfile(pattern = "upload_", tmpdir = file.path(dir, "temp"))
    stopifnot(file.copy(file, infile))
    infile
  }

  # A file made on the spot from lines of text.
  written <- function (lines) {
    file <- tempfile(tmpdir = file.path(dir, "temp"))
    writeLines(lines, file)
    file
  }

  stored <- function (entry) file.path(ctx$files_dir, entry$file)

  list(
    ctx     = ctx,
    dir     = dir,
    upload  = upload,
    written = written,
    stored  = stored,
    import  = function (file, name = basename(file), ...) work_import(ctx, upload(file), filename = name, ...),
    replace = function (project, component, file, name = basename(file)) {
      work_component(ctx, stored(project$file), component, upload(file), name)
    })
}


# The error a file is refused with: a 400 written for the user.
refusal <- function (code) {
  e <- tryCatch({ code; NULL }, error = function (e) e)
  expect_s3_class(e, "atima_http_error")
  expect_identical(e$status, 400L)
  e
}


# Nothing in a text that was made for the user says where the server keeps
# its files.
expect_no_server_path <- function (text, im = NULL) {
  text <- paste(text, collapse = "\n")
  dirs <- c(tempdir(), im$dir, dirname(tempdir()))
  dirs <- unique(c(dirs, normalizePath(dirs, winslash = "/"), normalizePath(dirs, winslash = "\\")))
  for (dir in dirs) expect_false(grepl(tolower(dir), tolower(text), fixed = TRUE), info = text)
  expect_no_match(text, "upload_[0-9a-f]{6}")
  expect_no_match(text, "Rtmp|atima_import_|atima_test_|atima_temp_")
  expect_no_match(text, "[A-Za-z]:[\\\\/]")
}


# Does a message say each of these? Each is a regular expression, matched
# without regard to case, so that rbiom can reword a message (name the
# file, end a sentence differently, add a line) without failing a test that
# only cares what the message is about.
expect_says <- function (text, ...) {
  for (pattern in c(...)) testthat::expect_match(text, pattern, ignore.case = TRUE, perl = TRUE, all = FALSE)
  invisible(text)
}


# A copy of the HDF5 fixtures in a directory of their own, which is also the
# working directory: they name `other.biom` and `secret.txt` beside them, as they
# could name any file by its whole path.
#   storage-*  values in secret.txt         link-*, group-*  links to other.biom
#   virtual-*  a virtual dataset of it      own-*, other     all of their own
hdf5_naming_others <- c("storage-earliest", "storage-latest", "link-earliest", "link-latest", "group-earliest", "group-latest", "virtual-latest")
hdf5_canary        <- "TOPSE|priv[1-4]"   # (storage is read in pieces)

local_hdf5_fixtures <- function (env = parent.frame()) {
  dir <- withr::local_tempdir(pattern = "atima_import_", .local_envir = env)
  file.copy(list.files(testthat::test_path("fixtures", "hdf5"), full.names = TRUE), dir)
  withr::local_dir(dir, .local_envir = env)
  dir
}


# Named pipes in place of the files that the fixtures name, to see whether
# something opens them, whatever it does with them then. Each has a process that
# waits to write to it, which it can when something opens it to read; it then
# leaves a file that says so. Returns a function that takes the pipes away and
# says which of them were opened. Unix only.
make_pipes <- function (paths) {
  testthat::skip_if(.Platform$OS.type != "unix" || !nzchar(Sys.which("mkfifo")), "needs named pipes")
  unlink(paths)
  marks <- replicate(length(paths), tempfile("atima_pipe_"))
  for (i in seq_along(paths)) {
    p <- shQuote(paths[[i]]); m <- shQuote(marks[[i]])
    system(sprintf("mkfifo %s && { (while [ ! -e %s.done ]; do : > %s; touch %s.opened; done) > /dev/null 2>&1 & }", p, m, p, m))
  }
  function () {
    Sys.sleep(0.3)
    opened <- paths[file.exists(paste0(marks, ".opened"))]
    file.create(paste0(marks, ".done"))
    for (p in paths) system(sprintf("cat %s > /dev/null 2>&1 &", shQuote(p)))
    Sys.sleep(0.3)
    unlink(c(paths, outer(marks, c(".opened", ".done"), paste0)))
    opened
  }
}


# Is this text anywhere in the files of a directory?
files_with <- function (dir, pattern) {
  files <- list.files(dir, recursive = TRUE, full.names = TRUE, all.files = TRUE)
  Filter(function (f) length(grepRaw(pattern, tryCatch(read_file_raw(f), error = function (e) raw(0)))) > 0, files)
}
