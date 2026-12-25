#______________________________________________________________________________
# Reading an uploaded file, and saying what was wrong with it.
#
# Everything here runs in a worker. rbiom reads the file: a BIOM file (JSON
# or HDF5) or a table in delimited text. It tells them apart by their
# content, so the upload's temporary name does not matter. rbiom 3.1.0 does
# not read QIIME 2 artifacts (`.qza`) or mothur `.shared` files; they are
# recognised and refused with what to upload instead (`unread_kind()`).
#
# rbiom's errors and warnings say what is wrong with a file ("Sample column
# "A" of 'counts.tsv' looks like it has decimal commas"), and they name the
# file by its path. The path is the server's, so before a message is shown
# the path is replaced by the name the file had on the user's computer, and
# a message that still holds one of the server's directories is not shown
# at all (`import_text()`).
#______________________________________________________________________________


# What an upload can be, for the message of a file nothing could be said
# about.
upload_kinds <- "It can be a BIOM file, or a table of counts as tab- or comma-separated text."


#______________________________________________________________________________
#' A kind of file rbiom 3.1.0 does not read, told by its first bytes: a
#' QIIME 2 artifact or visualization (a zip archive) or a mothur `.shared`
#' file (a table whose header starts "label, Group, numOtus").
#' @return `"qiime2"`, `"mothur"` or `NULL`.
#' @noRd
unread_kind <- function (infile) {
  head <- tryCatch(readBin(infile, "raw", 4L), error = function (e) raw(0))
  if (identical(head, as.raw(c(0x50, 0x4B, 0x03, 0x04)))) return ("qiime2")
  first <- tryCatch(readLines(infile, n = 1L, warn = FALSE), error = function (e) character(0))
  if (length(first) == 1 && grepl("^label\tGroup\tnumOtus(\t|$)", first, useBytes = TRUE)) return ("mothur")
  NULL
}


#' Refuse a file of a kind `unread_kind()` found, saying what to upload
#' instead.
#' @param part  `"project"` for a new project, else the part being replaced.
#' @noRd
refuse_unread <- function (kind, part = "project") {

  what <- switch(
    EXPR = kind,
    qiime2 = "QIIME 2 artifacts (.qza) cannot be read on this server yet.",
    mothur = "mothur .shared files cannot be read on this server yet." )

  instead <- switch(
    EXPR     = paste(kind, part),
    "qiime2 project"  = "Export the feature table with \"qiime tools export\" and upload the feature-table.biom file it writes.",
    "mothur project"  = "Convert it with mothur's make.biom command and upload the BIOM file it writes.",
    "qiime2 taxonomy" = "Export the taxonomy with \"qiime tools export\" and upload the taxonomy.tsv file it writes.",
    "qiime2 tree"     = "Export the tree with \"qiime tools export\" and upload the tree.nwk file it writes.",
    "Upload a table as CSV or tab-separated text." )

  first <- if (part == "project") "This file could not be imported." else sprintf("That file could not be used as the project's %s.", part)
  last  <- if (part != "project") sprintf("The %s was not changed.", part)

  stop_user(paste(c(first, paste(what, instead), last), collapse = "\n"))
}


#______________________________________________________________________________
#' Does an HDF5 file take its data from other files?
#'
#' HDF5 lets a file name others, by any path, as the place of a dataset's
#' values (external storage), of part of them (a virtual dataset), or of an
#' object (an external link), and its library opens what is named, whoever
#' made the file. An upload could so have the server show any file that it
#' can read. h5lite does not say of a dataset where its values are, so this
#' looks at the file's bytes for what each of the three has to have, wherever
#' it is, rather than follow the file's structure, which could be made to look
#' different here than to the library:
#'
#' * external storage: version 1, and 8 bytes on, the address of a local heap;
#' * a virtual dataset: a version, class 3, and the address of a global heap;
#' * an external link: version 1, flags with a link type, type 64, and after
#'   the link's name a 0 and the name of a file.
#'
#' None of these is ever compressed, but for links in a group whose heap has
#' a filter, which no program is known to write; such a file counts as one.
#' So does one whose addresses are not plain ones (8 bytes, from the start of
#' the file).
#' @return `TRUE` or `FALSE`; `FALSE` for a file that is not HDF5. Stops for one
#'         that cannot be read (`file_whole()`).
#' @noRd
hdf5_elsewhere <- function (path) {

  x    <- file_whole(path)
  size <- length(x)

  # The number in the bytes that start at each of `at`, the lowest first.
  number <- function (at, bytes) {
    n <- numeric(length(at))
    for (i in seq_len(bytes)) n <- n + as.integer(x[at + i - 1]) * 256^(i - 1)
    n
  }

  # Is it HDF5 at all? The library takes a file for that when its signature is
  # at the start, or after a user's block, whose size is a multiple of 512;
  # rbiom goes by the first four bytes, or the ending of the name.
  if (!identical(x[1:4], hdf5_signature[1:4])) {
    after <- grepRaw(hdf5_signature, x, fixed = TRUE, all = TRUE) - 1
    return (any(after %% 512 == 0) || grepl("[.](hdf|hdf5|h5)([.](gz|bz2))?$", tolower(path)))
  }

  if (size < 48 || !identical(x[5:8], hdf5_signature[5:8])) return (TRUE)

  version <- as.integer(x[[9]])
  sizes   <- switch(as.character(version), '0' = , '1' = 14L, '2' = , '3' = 10L)
  base    <- switch(as.character(version), '0' = 25L, '1' = 29L, '2' = , '3' = 13L)
  if (is.null(sizes) || !identical(x[sizes], as.raw(8L)) || number(base, 8) != 0) return (TRUE)

  has    <- function (name) length(grepRaw(charToRaw(name), x, fixed = TRUE)) > 0
  local  <- has("HEAP")
  global <- has("GCOL")
  # Is any of these addresses, which count from 0, that of a block so named?
  leads  <- function (to, name) {
    to <- to[to + 4 <= size]
    for (i in 1:4) to <- to[x[to + i] == charToRaw(name)[[i]]]
    length(to) > 0
  }

  # In parts, since a test of every byte takes many times its memory.
  part <- 2^19
  for (from in seq(1, size, by = part)) {

    here <- x[from:min(size, from + part - 1)]

    # A group's links in a heap with a filter. (One that starts in this part.)
    at <- from - 1 + grepRaw(charToRaw("FRHP"), x[from:min(size, from + part + 2)], fixed = TRUE, all = TRUE)
    at <- at[at + 8 <= size]
    if (any(x[at + 4] == 0 & number(at + 7, 2) != 0)) return (TRUE)

    if (local) {
      at <- from - 1 + which(here == as.raw(1))
      at <- at[at + 15 <= size]
      if (leads(number(at + 8, 8), "HEAP")) return (TRUE)
    }

    if (global) {
      at <- from - 1 + which(here == as.raw(3))
      at <- at[at > 1 & at + 8 <= size]
      at <- at[x[at - 1] >= as.raw(3) & x[at - 1] < as.raw(16)]
      if (leads(number(at + 1, 8), "GCOL")) return (TRUE)
    }

    at <- from - 1 + which(here == as.raw(0x40))
    at <- at[at > 2]
    at <- at[x[at - 2] == as.raw(1) & x[at - 1] < as.raw(32) & (x[at - 1] & as.raw(8)) != 0]
    if (length(at) > 10000) return (TRUE)
    for (p in at) if (hdf5_link_out(x, p, size, number)) return (TRUE)
  }

  FALSE
}

hdf5_signature <- as.raw(c(0x89, 0x48, 0x44, 0x46, 0x0D, 0x0A, 0x1A, 0x0A))


#' All the bytes of an uploaded file. One that cannot be read whole is refused:
#' what is in the rest is not known, and another program might read it.
#' @noRd
file_whole <- function (path) {
  size <- file.size(path)
  x    <- tryCatch(suppressWarnings(readBin(path, "raw", size)), error = function (e) NULL)
  if (is.na(size) || is.null(x) || length(x) != size) stop_user("This file could not be read by the server. Please upload it again.")
  x
}


#' Do the bytes after the type of what may be a link name a file?
#' @param x     The file.
#' @param p     Where the type is; the flags are before it.
#' @param number  Of `hdf5_elsewhere()`.
#' @noRd
hdf5_link_out <- function (x, p, size, number) {

  flags <- as.integer(x[[p - 1]])
  # The order it was made in, and its name's encoding, if there; its name.
  p     <- p + 1 + (if (bitwAnd(flags, 4L) > 0) 8 else 0) + (if (bitwAnd(flags, 16L) > 0) 1 else 0)
  wide  <- 2^bitwAnd(flags, 3L)
  if (p + wide > size) return (FALSE)
  p     <- p + wide + number(p, wide)
  if (p + 4 > size) return (FALSE)

  # How long the rest is, a 0, the file's name, a 0, the name of what is in it.
  long  <- number(p, 2)
  if (long < 3 || x[[p + 2]] != 0) return (FALSE)
  name  <- x[(p + 3):min(size, p + 1 + long)]
  end   <- match(as.raw(0), name)
  !is.na(end) && end > 1 && all(name[seq_len(end - 1)] >= as.raw(0x20))
}


#' Refuse an upload that takes its data from other files.
#' @param part  As for `refuse_unread()`.
#' @noRd
refuse_elsewhere <- function (infile, part = "project") {
  if (!hdf5_elsewhere(infile)) return (invisible(NULL))
  stop_user(paste(c(
    if (part == "project") "This file could not be imported." else sprintf("That file could not be used as the project's %s.", part),
    "It is an HDF5 file that takes some of its data from other files (an external link, external storage or a virtual dataset). Save it with all of its data in it, and upload that.",
    if (part != "project") sprintf("The %s was not changed.", part) ), collapse = "\n"))
}


#______________________________________________________________________________
#' The columns of a delimited table that rbiom left out without a word:
#' rbiom 3.1.0 reads only the columns of numbers as samples (and a column
#' of lineages as the taxonomy), so a sample with a stray word or decimal
#' commas in its column is lost. A note names them.
#'
#' @param infile  The uploaded file.
#' @param biom    What rbiom read from it.
#' @return The note, worded with the server's name for the file (which
#'         `import_notes()` puts right), or `NULL`.
#' @noRd
ignored_columns_note <- function (infile, biom) {

  head <- tryCatch(readBin(infile, "raw", 4L), error = function (e) raw(0))
  if (identical(head, as.raw(c(0x89, 0x48, 0x44, 0x46)))) return (NULL)

  lines <- tryCatch(readLines(infile, n = 50L, warn = FALSE), error = function (e) character(0))
  lines <- lines[nzchar(trimws(lines)) & !grepl("^#\\s", lines)]
  if (length(lines) == 0 || grepl("^\\s*[{\\[]", lines[[1]])) return (NULL)

  header <- lines[[1]]
  sep    <- if (grepl("\t", header, fixed = TRUE)) "\t" else ","
  cols   <- trimws(gsub('^"|"$', "", strsplit(header, sep, fixed = TRUE)[[1]][-1]))
  cols   <- cols[nzchar(cols) & !grepl("^(taxonomy|lineage|taxon|consensus|tax)", cols, ignore.case = TRUE)]
  left   <- setdiff(cols, biom$samples)
  if (length(left) == 0) return (NULL)

  sprintf(
    "Ignoring non-numeric column%s in '%s': %s.",
    if (length(left) == 1) "" else "s", basename(infile),
    paste0('"', utils::head(left, 10), '"', collapse = ", ") )
}


#______________________________________________________________________________
#' An uploaded file's own name, for use in a message: without directories
#' and control characters, and not too long.
#' @return The name, or `NULL` if there is nothing left of it.
#' @noRd
upload_name <- function (filename) {

  if (!is_scalar_character(filename) || is.na(filename)) return (NULL)

  name <- sub("^.*[/\\\\]", "", filename)
  name <- trimws(gsub("[[:cntrl:]]+", " ", name))

  if (!nzchar(name)) return (NULL)

  substr(name, 1, 100)
}


#______________________________________________________________________________
#' Every way a path might be written in a message: as given and in full,
#' with either kind of slash.
#' @noRd
path_spellings <- function (paths) {

  paths <- paths[!is.na(paths) & nzchar(paths)]
  full  <- suppressWarnings(normalizePath(paths, winslash = "/", mustWork = FALSE))
  both  <- unique(c(paths, full))
  both  <- unique(c(both, gsub("/", "\\", both, fixed = TRUE), gsub("\\", "/", both, fixed = TRUE)))

  both[order(nchar(both), decreasing = TRUE)]
}


#______________________________________________________________________________
#' Make one of rbiom's messages about an uploaded file fit to show.
#'
#' Removes color codes, the line breaks and bullets that the cli package
#' adds, and advice that only makes sense at an R prompt. Puts the file's
#' own name where its path on the server was.
#'
#' @param text    The condition's message.
#' @param infile  The uploaded file on the server.
#' @param name    The name the file had on the user's computer, or `NULL`.
#' @param dirs    Directories of the server. A message that still names one
#'                of them is withheld.
#' @return One line of text for each of the message's points, joined by
#'         line breaks; or `NULL` if the message cannot be shown.
#' @noRd
import_text <- function (text, infile, name = NULL, dirs = character(0)) {

  text <- paste(text, collapse = "\n")
  text <- gsub("\033\\[[0-9;]*[A-Za-z]", "", text)
  text <- gsub("\r", "", text, fixed = TRUE)

  # The file, however it was spelled. A long path is cut to its last part
  # by rbiom, so that goes too.
  called <- if (is.null(name)) "the uploaded file" else paste0("'", name, "'")

  for (path in c(path_spellings(infile), basename(infile))) {
    text <- gsub(paste0("'", path, "'"), called, text, fixed = TRUE)
    text <- gsub(path, called, text, fixed = TRUE)
  }

  # Each point of a message starts with a bullet. cli breaks long lines,
  # so a line without a bullet carries on the one before.
  bullet <- intToUtf8(c(0x2716, 0x2139, 0x2022, 0x2714, 0x2192), multiple = TRUE)
  bullet <- paste0("(", paste(c(bullet, "!"), collapse = "|"), ")[ \t]+")
  lines  <- trimws(strsplit(text, "\n", fixed = TRUE)[[1]])
  lines  <- lines[nzchar(lines)]
  starts <- grepl(paste0("^", bullet), lines)
  if (length(lines) > 0) starts[[1]] <- TRUE
  lines  <- vapply(split(lines, cumsum(starts)), paste, character(1), collapse = " ")
  lines  <- trimws(sub(paste0("^", bullet), "", unname(lines)))

  # atima reads a tree both ways before it gives up, and an object in R's
  # memory is the project here.
  lines <- lines[!grepl("`underscores", lines, fixed = TRUE)]
  lines <- gsub("(from|in) biom object", "\\1 the project", lines)

  lines <- lines[nzchar(lines)]
  if (length(lines) == 0) return (NULL)

  ends <- grepl("[.!?:;,]$|[.!?][\"')]$", lines)
  lines[!ends] <- paste0(lines[!ends], ".")
  text <- paste(lines, collapse = "\n")

  # Anything that still points into the server is not for the user.
  where <- path_spellings(c(dirs, tempdir(), dirname(infile)))
  where <- where[nchar(where) > 3]
  for (dir in where)
    if (grepl(tolower(dir), tolower(text), fixed = TRUE))
      return (NULL)

  if (nchar(text) > 1500) text <- paste0(substr(text, 1, 1500), "...")

  text
}


#______________________________________________________________________________
#' What turns rbiom's messages about one upload into text to show.
#' @return A function of a message that returns text or `NULL`; see
#'         `import_text()`.
#' @noRd
import_cleaner <- function (ctx, infile, filename = NULL) {
  name <- upload_name(filename)
  dirs <- c(ctx[['files_dir']], ctx[['cache_dir']])
  function (text) import_text(text, infile, name, dirs)
}


#______________________________________________________________________________
#' Run code that reads an upload, keeping what rbiom has to say about it.
#'
#' @param code  The code to run.
#' @return `list(value, warnings)`, or `list(error, warnings)` when it
#'         stopped: a condition that holds the message, and the messages of
#'         the warnings raised on the way.
#' @noRd
import_try <- function (code) {

  # Whole lines, and the same bullets whatever the server's locale.
  old <- options(cli.width = 1000L, cli.unicode = TRUE, cli.num_colors = 1L)
  on.exit(options(old), add = TRUE)

  warnings <- character(0)

  value <- withCallingHandlers(
    expr    = tryCatch(code, error = function (e) {
      # rlang words a message when it is asked for, so ask now, while the
      # options above hold.
      if (inherits(e, "atima_http_error")) e else simpleError(conditionMessage(e))
    }),
    warning = function (w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })

  if (inherits(value, "error")) return (list(error = value, warnings = warnings))

  list(value = value, warnings = warnings)
}


#______________________________________________________________________________
#' Stop because an upload could not be read, saying why if that can be
#' shown. The whole of rbiom's message goes to the server log either way.
#'
#' @param message  What could not be done, in a sentence.
#' @param error    The condition from rbiom.
#' @param clean    From `import_cleaner()`.
#' @param after    Sentences to add after rbiom's.
#' @param instead  What to say after `message` when rbiom's own words cannot
#'                 be shown.
#' @noRd
import_stop <- function (message, error, clean, after = NULL, instead = NULL) {

  if (inherits(error, "atima_http_error")) stop(error)

  original <- conditionMessage(error)
  text     <- clean(original)

  # rbiom reads some kinds of file with packages it only suggests, and
  # says how to install the one it lacks. That is for whoever runs the
  # server, who finds it in the log.
  needs <- regmatches(original, regexec("The ([A-Za-z0-9.]+) R package is required", original))[[1]]
  if (length(needs) == 2)
    text <- sprintf("This server cannot read that kind of file: the %s package is not installed.", needs[[2]])

  stop_http(
    status = 400L,
    paste(c(message, if (is.null(text)) instead else text, after), collapse = "\n"),
    detail = log_truncate(gsub("\033\\[[0-9;]*[A-Za-z]", "", original), 2000L) )
}


#______________________________________________________________________________
#' The warnings of an upload that was read, as notes for the user: what
#' rbiom left out or changed on the way in.
#' @return A character vector, at most five long.
#' @noRd
import_notes <- function (warnings, clean) {

  # Rows of a table for samples or OTUs the project does not have are
  # passed over. Nothing is lost by that, so nothing is said.
  warnings <- warnings[!grepl("Ignoring (metadata|taxonomy)\\b.* not currently in ", gsub("[[:space:]]+", " ", warnings))]

  notes <- unlist(lapply(unique(warnings), function (w) {
    text <- clean(w)
    if (!is.null(text)) gsub("\n", " ", text, fixed = TRUE)
  }))

  # One note once: rbiom now says itself what `ignored_columns_note()` says
  # for the versions that did not.
  notes <- unique(as.character(notes))

  if (length(notes) > 5)
    notes <- c(notes[1:4], sprintf("And %i more notes of this kind.", length(notes) - 4L))

  vapply(notes, log_truncate, character(1), max = 600L, USE.NAMES = FALSE)
}


#______________________________________________________________________________
#' Read an uploaded file as a dataset.
#'
#' A file can carry a phylogenetic tree, and rbiom refuses the whole file
#' when the tree lacks one of the OTUs. Often the names differ only by
#' underscores, which a Newick tree may use for spaces: the file is then
#' read again with underscores kept. If the tree still does not fit, the
#' dataset is read without it and a note says so. A project with a tree
#' that does not cover its OTUs is never made.
#'
#' @param infile  The uploaded file.
#' @param clean   From `import_cleaner()`.
#' @return `list(biom, notes)`.
#' @noRd
read_upload <- function (infile, clean) {

  if (!is.null(kind <- unread_kind(infile))) refuse_unread(kind)
  refuse_elsewhere(infile)

  first <- import_try(as_rbiom(infile))

  # A file atima wrote keeps the order of its categorical fields' levels.
  if (is.null(first[['error']])) {
    biom <- read_levels(first[['value']], infile)
    return (list(biom = biom, notes = import_notes(c(first[['warnings']], ignored_columns_note(infile, biom)), clean)))
  }

  # Only a complaint about the tree is worth a second reading.
  if (grepl("tree", conditionMessage(first[['error']]), ignore.case = TRUE)) {

    kept <- import_try(as_rbiom(infile, underscores = TRUE))

    if (is.null(kept[['error']]))
      return (list(biom = kept[['value']], notes = import_notes(kept[['warnings']], clean)))

    bare <- import_try(as_rbiom(infile, tree = NULL))

    if (is.null(bare[['error']])) {

      why <- clean(conditionMessage(first[['error']]))

      note <- paste(c(
        "The phylogenetic tree in this file does not match its counts, so the project was made without a tree.",
        if (!is.null(why)) gsub("\n", " ", why, fixed = TRUE),
        "UniFrac and the other metrics that need a tree are not offered until a matching tree is added to the project." ),
        collapse = " ")

      return (list(biom = bare[['value']], notes = c(note, import_notes(bare[['warnings']], clean))))
    }
  }

  import_stop(
    message = "This file could not be imported.",
    error   = first[['error']],
    clean   = clean,
    instead = upload_kinds )
}


#______________________________________________________________________________
#' Replace a dataset's metadata, taxonomy or tree with an uploaded file.
#'
#' @param biom       The dataset, an rbiom object. It is changed in place.
#' @param component  `"metadata"`, `"taxonomy"` or `"tree"`.
#' @param infile     The uploaded file.
#' @param clean      From `import_cleaner()`.
#' @return The notes: what rbiom left out or dropped.
#' @noRd
replace_component <- function (biom, component, infile, clean) {

  if (!is.null(kind <- unread_kind(infile))) refuse_unread(kind, component)
  refuse_elsewhere(infile, component)

  if (component == "tree") return (replace_tree(biom, infile, clean))

  done <- import_try(biom[[component]] <- infile)

  if (!is.null(done[['error']]))
    import_stop(
      message = sprintf("That file could not be used as the project's %s.", component),
      error   = done[['error']],
      clean   = clean,
      after   = sprintf("The %s was not changed.", component),
      instead = switch(
        EXPR     = component,
        metadata = "It should be a table (CSV or tab-separated text) with a row for each sample and the sample names in the first column.",
        taxonomy = "It should be a table with a row for each OTU and the OTU names in the first column." ))

  import_notes(done[['warnings']], clean)
}


#' The tree's part of `replace_component()`. The file is read as Newick
#' says to (an underscore outside quotes is a space) and, if its tips then
#' do not cover the OTUs, with underscores kept.
#' @noRd
replace_tree <- function (biom, infile, clean) {

  refuse <- function (error, after = NULL) import_stop(
    message = "That file could not be used as the project's tree.",
    error   = error,
    clean   = clean,
    after   = c(after, "The tree was not changed."),
    instead = "It should be a tree in Newick format." )

  tree <- import_try(rbiom::read_tree(infile))
  if (!is.null(tree[['error']])) refuse(tree[['error']])

  done <- import_try(biom$tree <- tree[['value']])

  if (!is.null(done[['error']])) {

    kept <- import_try(rbiom::read_tree(infile, underscores = TRUE))
    if (is.null(kept[['error']])) {
      again <- import_try(biom$tree <- kept[['value']])
      if (is.null(again[['error']])) return (import_notes(c(kept[['warnings']], again[['warnings']]), clean))
    }

    refuse(done[['error']], after = paste(
      "Use the tree that was built from this project's own OTUs, with the same names.",
      "Tips the project does not have are fine; they are left out." ))
  }

  import_notes(c(tree[['warnings']], done[['warnings']]), clean)
}
