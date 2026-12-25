# Uploads (R/import.R, `work_import()`, `work_component()`): the kinds of
# file that are accepted, and what the user is told about a file that is
# not, or that lost something on the way in.


# Messages -------------------------------------------------------------------

test_that("an uploaded file's name is made fit for a message", {

  expect_identical(upload_name("gut study.biom"), "gut study.biom")
  expect_identical(upload_name("C:\\Users\\me\\Desktop\\table.qza"), "table.qza")
  expect_identical(upload_name("/home/me/data/table.qza"), "table.qza")
  expect_identical(upload_name("a\tb\nc.tsv"), "a b c.tsv")
  expect_identical(nchar(upload_name(strrep("a", 300))), 100L)

  expect_null(upload_name(""))
  expect_null(upload_name("dir/"))
  expect_null(upload_name(NULL))
  expect_null(upload_name(NA_character_))
})


test_that("rbiom's message is unwrapped, and the file is called by its own name", {

  dir    <- withr::local_tempdir(pattern = "atima_import_")
  infile <- file.path(dir, "upload_1a2b3c4d5e")
  writeLines("x", infile)
  full   <- normalizePath(infile, winslash = "/")

  cross <- intToUtf8(0x2716)
  info  <- intToUtf8(0x2139)
  dot   <- intToUtf8(0x2022)

  # Bullets, a wrapped line, color codes.
  text <- paste0(
    cross, " Sample column \"A\" of '", full, "' looks like it has decimal\n",
    "  commas, e.g. \"0,5\".\n",
    info, " Re-export the file with \033[34m\".\"\033[39m as the decimal mark" )

  expect_identical(
    import_text(text, infile, "counts.tsv"),
    paste(sep = "\n",
      "Sample column \"A\" of 'counts.tsv' looks like it has decimal commas, e.g. \"0,5\".",
      "Re-export the file with \".\" as the decimal mark." ))

  # A path too long for the line is put on a line of its own, without a
  # bullet. With backslashes, without quotes, and cut to its last part.
  expect_identical(import_text(paste0("No data found in\n'", full, "'."), infile, "empty.txt"), "No data found in 'empty.txt'.")
  expect_identical(import_text(paste0("Can't read ", gsub("/", "\\", full, fixed = TRUE), ": bad"), infile, "a.txt"), "Can't read 'a.txt': bad.")
  expect_identical(import_text("'upload_1a2b3c4d5e' is a binary file", infile, "a.bin"), "'a.bin' is a binary file.")
  expect_identical(import_text("'upload_1a2b3c4d5e' is a binary file", infile, NULL), "the uploaded file is a binary file.")

  # Lists stay one to a line; R's object is the project; advice about an
  # argument of rbiom's is left out.
  text <- paste(sep = "\n",
    paste(info, "Dropping 2 samples from biom object since they are not in the new metadata."),
    paste(dot, "Expected: \"A\" and \"B\""),
    paste(info, "Unquoted underscores are read as spaces unless `underscores = TRUE`.") )
  expect_identical(
    import_text(text, infile),
    "Dropping 2 samples from the project since they are not in the new metadata.\nExpected: \"A\" and \"B\"." )

  # A message that names any other place on the server is not shown.
  expect_null(import_text(paste0("cannot open file '", dir, "/other'"), infile, "a.txt"))
  expect_null(import_text(paste0("cannot open ", file.path(tempdir(), "qza123", "feature-table.biom")), infile, "a.txt"))
  expect_null(import_text(paste0("bad file in ", toupper(gsub("/", "\\", dirname(full), fixed = TRUE))), infile, "a.txt"))
  expect_null(import_text("in /srv/atima/files/ab/cdef.biom", infile, "a.txt", dirs = "/srv/atima/files"))
  expect_null(import_text("", infile))

  # Never longer than a screen can show.
  expect_lte(nchar(import_text(strrep("word ", 2000), infile)), 1503L)
})


test_that("import_try keeps the error and the warnings, worded while its options hold", {

  out <- import_try({ warning("first"); warning("second"); 42 })
  expect_identical(out, list(value = 42, warnings = c("first", "second")))

  out <- import_try({ warning("first"); stop("no good") })
  expect_identical(conditionMessage(out$error), "no good")
  expect_identical(out$warnings, "first")

  # rlang words a cli message when it is asked for. Asked inside, a long
  # line is not broken.
  long <- paste(rep("word", 60), collapse = " ")
  out  <- import_try(rlang::abort(c(x = long, i = "more")))
  expect_identical(conditionMessage(out$error), paste0(intToUtf8(0x2716), " ", long, "\n", intToUtf8(0x2139), " more"))

  # An error that is already the user's passes through as it is.
  out <- import_try(stop_user("as it is"))
  expect_s3_class(out$error, "atima_http_error")
  expect_error(import_stop("x", out$error, identity), "^as it is$", class = "atima_http_error")
})


test_that("a file that needs a package the server lacks says so, not how to install it", {

  cli_text <- paste0(
    intToUtf8(0x2716), " The h5lite R package is required to read HDF5 formatted BIOM files.\n",
    intToUtf8(0x2139), " To install h5lite, run:\n",
    intToUtf8(0x2192), " pak::pkg_install('h5lite')" )

  e <- refusal(import_stop("This file could not be imported.", simpleError(cli_text), function (text) text))
  expect_identical(
    conditionMessage(e),
    "This file could not be imported.\nThis server cannot read that kind of file: the h5lite package is not installed." )
  expect_match(e$detail, "pkg_install")
})


# New projects ---------------------------------------------------------------

test_that("a BIOM file is imported, as JSON and as HDF5", {

  im   <- local_import()
  biom <- upload_biom()

  json <- withr::local_tempfile(fileext = ".biom")
  rbiom::write_biom(biom, json, format = "json")

  out <- im$import(json, "gut.biom", title = "Gut")
  expect_named(out, c("file", "data", "details", "depth", "notes"))
  expect_identical(out$details[c("title", "n_samples", "n_taxa", "has_tree")], list(title = "Gut", n_samples = 8L, n_taxa = 30L, has_tree = TRUE))
  expect_identical(out$notes, character(0))

  hdf5 <- withr::local_tempfile(fileext = ".biom")
  rbiom::write_biom(biom, hdf5, format = "hdf5")

  out <- im$import(hdf5, "gut.h5")
  expect_identical(out$details[c("n_samples", "n_taxa", "has_tree")], list(n_samples = 8L, n_taxa = 30L, has_tree = TRUE))
  expect_identical(out$notes, character(0))
})


test_that("QIIME 2 artifacts and mothur files are refused, saying what to upload instead", {

  # rbiom 3.1.0, which reads uploads, reads neither.
  im      <- local_import()
  biom    <- upload_biom()
  project <- im$import({ f <- withr::local_tempfile(fileext = ".biom"); rbiom::write_biom(biom, f, format = "json"); f }, "gut.biom")

  e <- refusal(im$import(upload_fixture("table.qza"), "table.qza"))
  expect_identical(conditionMessage(e), paste(sep = "\n",
    "This file could not be imported.",
    "QIIME 2 artifacts (.qza) cannot be read on this server yet. Export the feature table with \"qiime tools export\" and upload the feature-table.biom file it writes." ))
  expect_match(conditionMessage(refusal(im$import(upload_fixture("visualization.qzv"), "table.qzv"))), "QIIME 2 artifacts (.qza) cannot be read", fixed = TRUE)

  e <- refusal(im$replace(project, "taxonomy", upload_fixture("taxonomy.qza")))
  expect_match(conditionMessage(e), "^That file could not be used as the project's taxonomy\\.\nQIIME 2 artifacts .* upload the taxonomy\\.tsv file it writes\\.\nThe taxonomy was not changed\\.$")
  e <- refusal(im$replace(project, "tree", upload_fixture("tree.qza")))
  expect_match(conditionMessage(e), "upload the tree.nwk file it writes.\nThe tree was not changed.", fixed = TRUE)

  counts <- as.matrix(biom$counts)
  shared <- data.frame(label = "0.03", Group = colnames(counts), numOtus = nrow(counts), t(counts), check.names = FALSE)
  file   <- withr::local_tempfile(fileext = ".shared")
  utils::write.table(shared, file, sep = "\t", quote = FALSE, row.names = FALSE)
  e <- refusal(im$import(file, "stability.opti_mcc.shared"))
  expect_match(conditionMessage(e), "mothur .shared files cannot be read on this server yet. Convert it with mothur's make.biom command", fixed = TRUE)

  # Nothing was stored for any of them but the project.
  expect_length(list.files(im$ctx$files_dir, recursive = TRUE), 1L)
})


test_that("a table of counts is imported, and columns that are not counts are named", {

  im     <- local_import()
  counts <- as.matrix(upload_biom()$counts)

  # A table with a taxonomy column. A column of text is left out, and a
  # note says so.
  table <- data.frame("#OTU ID" = rownames(counts), counts, Notes = "seen before", taxonomy = "Bacteria; Firmicutes", check.names = FALSE)
  csv   <- withr::local_tempfile(fileext = ".csv")
  utils::write.table(table, csv, sep = "\t", quote = FALSE, row.names = FALSE)

  out <- im$import(csv, "table.csv")
  expect_identical(out$details[c("n_samples", "n_taxa")], list(n_samples = 8L, n_taxa = 30L))
  expect_identical(out$data$ranks, c(".otu", "Level.1", "Level.2"))
  expect_length(out$notes, 1)
  expect_says(out$notes, "non-numeric column", "\"Notes\"")

  # A sample with a word among its counts: rbiom refuses the file, and
  # says which value of which sample.
  table <- data.frame("#OTU ID" = rownames(counts), counts, check.names = FALSE)
  table[3, 2] <- "n/a"
  tsv <- withr::local_tempfile(fileext = ".tsv")
  utils::write.table(table, tsv, sep = "\t", quote = FALSE, row.names = FALSE)
  e <- refusal(im$import(tsv, "counts.tsv"))
  expect_says(conditionMessage(e), "^This file could not be imported", "n/a", "HMP01")
  expect_no_server_path(conditionMessage(e), im)

  # Comma-separated, unquoted, and quoted as R's write.csv() and
  # spreadsheets write it (which rbiom 3.1.0 did not read).
  table <- data.frame("#OTU ID" = rownames(counts), counts, check.names = FALSE)
  utils::write.csv(table, csv, row.names = FALSE, quote = FALSE)
  expect_identical(im$import(csv, "counts.csv")$details$n_samples, 8L)
  utils::write.csv(table, csv, row.names = FALSE)
  expect_identical(im$import(csv, "counts.csv")$details$n_samples, 8L)

  # Decimal commas: rbiom refuses the file, naming the column and what to
  # do about it.
  table <- data.frame("#OTU ID" = rownames(counts), counts, check.names = FALSE)
  table[[2]] <- paste0(table[[2]], ",5")
  utils::write.table(table, tsv, sep = "\t", quote = FALSE, row.names = FALSE)
  e <- refusal(im$import(tsv, "counts.tsv"))
  expect_says(conditionMessage(e), "^This file could not be imported", "HMP01", "decimal comma")
  expect_no_server_path(conditionMessage(e), im)
})


test_that("the templates beside the upload button are files atima reads", {

  im <- local_import()

  counts   <- system.file("www", "templates", "counts-template.tsv", package = "atima")
  metadata <- system.file("www", "templates", "metadata-template.csv", package = "atima")
  expect_true(nzchar(counts) && nzchar(metadata))

  out <- im$import(counts, "counts-template.tsv")
  expect_identical(out$details[c("n_samples", "n_taxa")], list(n_samples = 6L, n_taxa = 6L))
  expect_identical(out$data$ranks, c(".otu", "Kingdom", "Phylum", "Class", "Order", "Family", "Genus"))
  expect_identical(out$notes, character(0))

  out <- im$replace(out, "metadata", metadata, "metadata-template.csv")
  expect_identical(out$notes, character(0))
  expect_identical(
    lapply(out$data$fields, function (f) f[c("name", "class")]),
    list(
      list(name = unbox(".sample"), class = unbox("categorical")),
      list(name = unbox("Group"),   class = unbox("categorical")),
      list(name = unbox("Age"),     class = unbox("numeric")),
      list(name = unbox("Sex"),     class = unbox("categorical")) ))
  expect_identical(read_stored_biom(im$stored(out$file))$n_samples, 6L)
})


test_that("a file that cannot be imported is refused with the reason, and no server path", {

  im     <- local_import()
  counts <- as.matrix(upload_biom()$counts)
  table  <- data.frame("#OTU ID" = rownames(counts), counts, check.names = FALSE)

  refused <- function (file, name, ...) {
    e <- refusal(im$import(file, name))
    expect_match(conditionMessage(e), "^This file could not be imported\\.\n")
    expect_says(conditionMessage(e), ...)
    expect_no_server_path(conditionMessage(e), im)
    invisible(e)
  }

  file <- withr::local_tempfile()

  # Not a table at all, nothing at all, and bytes, in rbiom's words.
  refused(im$written("this is not a biom file"), "junk.biom", "no abundance counts")
  refused(im$written(""), "empty.txt", "empty|no data")
  writeBin(as.raw(rep(c(0, 200, 7, 255), 500)), file)
  refused(file, "photo.png", "empty|binary")

  # JSON that is not BIOM.
  refused(im$written('{"a": 1}'), "settings.json", "BIOM file is missing")

  # An Excel workbook (the old format's first bytes are enough to tell).
  writeBin(c(as.raw(c(0xD0, 0xCF, 0x11, 0xE0, 0xA1, 0xB1, 0x1A, 0xE1)), raw(600)), file)
  # rbiom 3.1.0's reason for it depends on the locale, so it is not checked.
  refused(file, "counts.xls")

  # QIIME 2 files of any kind.
  refused(upload_fixture("taxonomy.qza"), "taxonomy.qza", "QIIME 2 artifacts \\(\\.qza\\) cannot be read on this server yet")

  # A file whose name was not sent.
  e <- refusal(work_import(im$ctx, im$upload(im$written("")), filename = NULL))
  expect_says(conditionMessage(e), "^This file could not be imported\\.\n", "empty|no data")
  expect_no_server_path(conditionMessage(e), im)

  # Nothing was stored for any of them.
  expect_length(list.files(im$ctx$files_dir, recursive = TRUE), 0)
})


test_that("a message that would name a server file gives way to a list of what is accepted", {

  im <- local_import()

  # As rbiom would word a failure inside an artifact it had unpacked.
  local_mocked_bindings(as_rbiom = function (biom, ...) stop("Can't read JSON file '", file.path(tempdir(), "qza1f2e", "feature-table.biom"), "': bad"))

  e <- refusal(im$import(im$written("x"), "table.qza"))
  expect_identical(conditionMessage(e), paste0("This file could not be imported.\n", upload_kinds))
  expect_match(e$detail, "feature-table.biom", fixed = TRUE)
})


test_that("a file whose tree does not match its counts becomes a project without a tree", {

  im   <- local_import()
  biom <- upload_biom()

  with_tree <- function (newick) {
    file <- withr::local_tempfile(.local_envir = parent.frame())
    rbiom::write_biom(biom, file, format = "json")
    json <- jsonlite::read_json(file)
    json$phylogeny <- newick
    jsonlite::write_json(json, file, auto_unbox = TRUE, null = "null")
    file
  }

  out <- im$import(with_tree("((A:1,B:2):1,C:3);"), "gut.biom")
  expect_false(out$details$has_tree)
  expect_false(out$data$tree)
  expect_identical(out$details$n_taxa, 30L)
  expect_null(read_stored_biom(im$stored(out$file))$tree)

  expect_length(out$notes, 1)
  expect_match(out$notes, "^The phylogenetic tree in this file does not match its counts, so the project was made without a tree\\.")
  expect_says(out$notes, "OTUs missing from tree: .*Unc[0-9a-z]+")
  expect_match(out$notes, "not offered until a matching tree is added to the project\\.$")
  expect_no_server_path(out$notes, im)

  # A file that is wrong in another way is not read three times over.
  reads <- 0L
  local_mocked_bindings(as_rbiom = function (biom, ...) { reads <<- reads + 1L; stop("No abundance counts.") })
  refusal(im$import(im$written("x"), "x.txt"))
  expect_identical(reads, 1L)
})


test_that("underscores in a tree's names are kept when that is what makes it fit", {

  im   <- local_import()
  biom <- upload_biom()

  # OTU_1, OTU_2, ...: by Newick's rules an unquoted OTU_1 is "OTU 1".
  names  <- paste0("OTU_", seq_len(biom$n_otus))
  counts <- as.matrix(biom$counts)
  tree   <- biom$tree
  tree$tip.label <- names[match(tree$tip.label, rownames(counts))]
  rownames(counts) <- names

  newick <- gsub("'", "", rbiom::write_tree(tree), fixed = TRUE)
  expect_match(newick, "OTU_1:", fixed = TRUE)

  # Inside a BIOM file.
  file <- withr::local_tempfile()
  rbiom::write_biom(rbiom::as_rbiom(counts), file, format = "json")
  json <- jsonlite::read_json(file)
  json$phylogeny <- newick
  jsonlite::write_json(json, file, auto_unbox = TRUE, null = "null")

  out <- im$import(file, "underscores.biom")
  expect_true(out$details$has_tree)
  expect_identical(out$notes, character(0))
  expect_setequal(read_stored_biom(im$stored(out$file))$tree$tip.label, names)

  # As a tree file for a project that has none.
  file <- withr::local_tempfile()
  rbiom::write_biom(rbiom::as_rbiom(counts), file, format = "json")
  bare <- im$import(file, "bare.biom")
  expect_false(bare$details$has_tree)

  out <- im$replace(bare, "tree", im$written(newick), "tree.nwk")
  expect_true(out$data$tree)
  expect_identical(out$notes, character(0))
  expect_setequal(read_stored_biom(im$stored(out$file))$tree$tip.label, names)
})


# Replacing a part -----------------------------------------------------------

test_that("new metadata must name the project's samples; samples it leaves out are dropped with a note", {

  im   <- local_import()
  biom <- upload_biom()
  file <- withr::local_tempfile(fileext = ".biom")
  rbiom::write_biom(biom, file, format = "json")
  project <- im$import(file, "gut.biom")

  md  <- as.data.frame(biom$metadata)
  csv <- withr::local_tempfile(fileext = ".csv")

  refused <- function (file, name, ...) {
    e <- refusal(im$replace(project, "metadata", file, name))
    expect_match(conditionMessage(e), "^That file could not be used as the project's metadata\\.\n")
    expect_match(conditionMessage(e), "\nThe metadata was not changed\\.$")
    expect_says(conditionMessage(e), ...)
    expect_no_server_path(conditionMessage(e), im)
  }

  # Other samples altogether.
  other <- md
  other$.sample <- paste0("S", seq_len(nrow(md)))
  utils::write.csv(other, csv, row.names = FALSE)
  refused(csv, "samples.csv", "no matching sample names", "\"HMP01\", \"HMP02\"", "\"S1\", \"S2\"")

  # The same names in another case.
  lower <- md
  lower$.sample <- tolower(md$.sample)
  utils::write.csv(lower, csv, row.names = FALSE)
  refused(csv, "samples.csv", "no matching sample names", "\"hmp01\"")

  # Files of another kind.
  refused(upload_fixture("table.qza"), "table.qza", "QIIME 2 artifacts \\(\\.qza\\) cannot be read on this server yet")
  refused(im$written(""), "empty.csv", "row names or a '\\.sample' column|empty|no data")

  # A refused file leaves the dataset as it was, also the copy a worker
  # keeps in memory.
  again <- work_summary(im$ctx, im$stored(project$file))
  expect_identical(again$data, project$data)
  expect_identical(read_biom(im$ctx, im$stored(project$file))$n_samples, 8L)

  # Rows for samples the project does not have are passed over, and
  # nothing is said: nothing was lost.
  more <- rbind(md, transform(md[1:2, ], .sample = c("Other1", "Other2")))
  utils::write.csv(more, csv, row.names = FALSE)
  out <- im$replace(project, "metadata", csv, "more.csv")
  expect_identical(out$notes, character(0))
  expect_identical(read_stored_biom(im$stored(out$file))$n_samples, 8L)

  # Five of the eight samples, with a column of decimal commas.
  part <- md[1:5, ]
  part$Dose <- c("1,5", "2,5", "0,5", "3", "4,25")
  utils::write.csv(part, csv, row.names = FALSE)

  out <- im$replace(project, "metadata", csv, "five.csv")
  expect_identical(read_stored_biom(im$stored(out$file))$n_samples, 5L)
  expect_identical(out$data$fields[[6]][c("name", "class")], list(name = unbox("Dose"), class = unbox("categorical")))

  # rbiom may add its own notes (about the decimal commas, say); one of
  # them names the samples dropped.
  dropped <- grep("^Dropping 3 samples", out$notes, value = TRUE)
  expect_length(dropped, 1)
  expect_says(dropped, "not in the new metadata", "\"HMP06\", \"HMP07\",? and \"HMP08\"")
  expect_no_server_path(out$notes, im)
})


test_that("new metadata with values under a blank header cell keeps them, named, and says so", {

  im   <- local_import()
  biom <- upload_biom()
  file <- withr::local_tempfile(fileext = ".biom")
  rbiom::write_biom(biom, file, format = "json")
  project <- im$import(file, "gut.biom")

  # As a spreadsheet saves it: the header ends with a comma, and two
  # samples have a word in that last column.
  flags <- c("", "contam", "", "", "", "", "", "blank")
  csv   <- im$written(c("Sample,Patient,", paste0(biom$samples, ",", seq_along(flags), ",", flags)))

  out <- im$replace(project, "metadata", csv, "basic metadata.csv")
  expect_identical(
    lapply(out$data$fields, function (f) f[c("name", "class")]),
    list(
      list(name = unbox(".sample"), class = unbox("categorical")),
      list(name = unbox("Patient"), class = unbox("numeric")),
      list(name = unbox("Unnamed"), class = unbox("categorical")) ))

  expect_length(out$notes, 1)
  expect_says(out$notes, "unnamed metadata column", "basic metadata\\.csv", "\"Unnamed\"")
  expect_no_server_path(out$notes, im)

  stored <- read_stored_biom(im$stored(out$file))
  expect_identical(as.character(stored$metadata$Unnamed), replace(flags, flags == "", NA))
})


test_that("new taxonomy drops the OTUs it leaves out, and says so", {

  im   <- local_import()
  biom <- upload_biom()
  file <- withr::local_tempfile(fileext = ".biom")
  rbiom::write_biom(biom, file, format = "json")
  project <- im$import(file, "gut.biom")

  # A table that is not about these OTUs.
  e <- refusal(im$replace(project, "taxonomy", system.file("www", "templates", "metadata-template.csv", package = "atima"), "metadata.csv"))
  expect_match(conditionMessage(e), "^That file could not be used as the project's taxonomy\\.\n")
  expect_says(conditionMessage(e), "must have row names or an? [\"']\\.otu[\"'] column")
  expect_match(conditionMessage(e), "\nThe taxonomy was not changed\\.$")

  # Only the five rarest OTUs: no sample reaches the old depth any more.
  rare5 <- names(sort(rowSums(as.matrix(biom$counts))))[1:5]
  table <- as.data.frame(biom$taxonomy)
  table <- table[table$.otu %in% rare5, ]
  csv   <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(table, csv, row.names = FALSE)

  out <- im$replace(project, "taxonomy", csv, "five.csv")
  expect_identical(read_stored_biom(im$stored(out$file))$n_otus, 5L)
  expect_lt(out$data$detected$depth, project$data$detected$depth)

  # The depth a confirmed state rarefies to follows on the server's side
  # (`state_fit()`, test-project-state.R).
  expect_length(out$notes, 1)
  expect_match(out$notes[[1]], "^Dropping 25 OTUs from the project since they are not in the new taxonomy: ")
})


test_that("a tree that does not cover the project's OTUs is refused, with what to do", {

  im   <- local_import()
  biom <- upload_biom()
  file <- withr::local_tempfile(fileext = ".biom")
  rbiom::write_biom(biom, file, format = "json")
  project <- im$import(file, "gut.biom")

  refused <- function (file, name, ...) {
    e <- refusal(im$replace(project, "tree", file, name))
    expect_match(conditionMessage(e), "^That file could not be used as the project's tree\\.\n")
    expect_match(conditionMessage(e), "\nThe tree was not changed\\.$")
    expect_says(conditionMessage(e), ...)
    expect_no_server_path(conditionMessage(e), im)
    invisible(e)
  }

  # The tree of other OTUs.
  other <- biom$tree
  other$tip.label <- paste0("T", seq_along(other$tip.label))
  refused(im$written(rbiom::write_tree(other)), "other.nwk",
    "OTUs missing from tree: .*Unc",
    "Use the tree that was built from this project's own OTUs, with the same names",
    "Tips the project does not have are fine; they are left out" )

  # Not Newick.
  e <- refused(im$written(c("#NEXUS", "begin trees;", "end;")), "tree.nex", "newick")
  expect_no_match(conditionMessage(e), "Use the tree that was built")
  refused(im$written("not a tree"), "notes.txt", "newick")
  refused(upload_fixture("taxonomy.qza"), "taxonomy.qza", "QIIME 2 artifacts \\(\\.qza\\) cannot be read on this server yet")

  # The project still has its tree.
  expect_true(work_summary(im$ctx, im$stored(project$file))$data$tree)

  # A tree with more tips than the project has OTUs is fine.
  whole <- im$replace(project, "tree", im$written(rbiom::write_tree(rbiom::hmp50$tree)), "hmp50.nwk")
  expect_true(whole$data$tree)
  expect_identical(whole$notes, character(0))
  expect_setequal(read_stored_biom(im$stored(whole$file))$tree$tip.label, biom$otus)
})


# Through the server ---------------------------------------------------------

test_that("the upload routes return the notes, and the reason a file was refused", {

  s    <- local_open_project()
  biom <- upload_biom()

  # The browser is told the largest upload.
  expect_identical(max_upload_mb(list()), 50L)
  expect_identical(max_upload_mb(list(max_upload_mb = 200)), 200L)
  resp <- handle_request(fake_request("POST", "/api/session/init", list(), session = s$session), s$app)
  expect_identical(response_json(resp)$CONF$max_upload_mb, 50L)

  # A new project from a file whose tree does not fit.
  file <- withr::local_tempfile(fileext = ".biom")
  rbiom::write_biom(biom, file, format = "json")
  json <- jsonlite::read_json(file)
  json$phylogeny <- "((A:1,B:2):1,C:3);"
  jsonlite::write_json(json, file, auto_unbox = TRUE, null = "null")

  resp <- s$upload(file, "C:\\data\\gut study.biom")
  expect_identical(resp$status, 200L)
  body <- response_json(resp)
  expect_identical(body$BIOM$title, "gut study")
  expect_false(body$BIOM$tree)
  expect_length(body$notes, 1)
  expect_match(body$notes[[1]], "the project was made without a tree")

  # One note is still a list.
  expect_match(resp$body, '"notes":["The phylogenetic tree', fixed = TRUE)

  # A file that is refused: the reason, the file's own name, no path.
  table <- data.frame("#OTU ID" = biom$otus, as.matrix(biom$counts), check.names = FALSE)
  table[[2]] <- "n/a"
  table[1, 3:9] <- "-"
  tsv <- withr::local_tempfile(fileext = ".tsv")
  utils::write.table(table, tsv, sep = "\t", quote = FALSE, row.names = FALSE)

  read_log <- local_log()
  resp <- s$upload(tsv, "counts.tsv")
  expect_identical(resp$status, 400L)
  message <- response_json(resp)$error$message
  expect_match(message, "^This file could not be imported\\.\n")
  expect_no_server_path(resp$body)

  entry <- log_errors(read_log())[[1]]
  expect_identical(entry$level, "info")
  # rbiom's own reason, whichever problem it found first.
  expect_says(entry$detail, "non-numeric value|no abundance counts")

  # Replacing the metadata of the working copy with a file that lists
  # fewer samples.
  csv <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(as.data.frame(biom$metadata)[1:6, ], csv, row.names = FALSE)
  form <- multipart_body(list(component = "metadata", component_file = list(filename = "six.csv", value = read_file_raw(csv))))
  resp <- handle_request(fake_request("POST", "/api/project/upload_component", form$body, s$session, content_type = form$content_type), s$app)
  expect_identical(resp$status, 200L)
  body <- response_json(resp)
  expect_length(body$notes, 1)
  expect_says(body$notes[[1]], "^Dropping 2 samples", "not in the new metadata", "\"HMP07\" and \"HMP08\"")
  expect_false(body$BIOM$is_saved)

  # Nothing to note: an empty list, not a missing one.
  utils::write.csv(as.data.frame(biom$metadata)[1:6, ], csv, row.names = FALSE)
  form <- multipart_body(list(component = "metadata", component_file = list(filename = "six.csv", value = read_file_raw(csv))))
  resp <- handle_request(fake_request("POST", "/api/project/upload_component", form$body, s$session, content_type = form$content_type), s$app)
  expect_identical(response_json(resp)$notes, list())

  # A tree that does not fit.
  form <- multipart_body(list(component = "tree", component_file = list(filename = "other.nwk", value = charToRaw("((A:1,B:2):1,C:3);"))))
  resp <- handle_request(fake_request("POST", "/api/project/upload_component", form$body, s$session, content_type = form$content_type), s$app)
  expect_identical(resp$status, 400L)
  expect_match(response_json(resp)$error$message, "OTUs missing from tree: ")
  expect_match(response_json(resp)$error$message, "The tree was not changed\\.$")
  expect_no_server_path(resp$body)

  # No upload was left behind.
  expect_length(list.files(s$temp, pattern = "^upload_"), 0)
})


# What a file names is not opened ----------------------------------------------

test_that("an HDF5 file that takes its data from another file is refused", {

  # In the files' own directory, since they name `other.biom` and `secret.txt`
  # beside them (as they could name any file by its whole path).
  dir <- withr::local_tempdir()
  file.copy(list.files(test_path("fixtures", "hdf5"), full.names = TRUE), dir)
  withr::local_dir(dir)
  clean <- function (text) text

  out <- c("storage-earliest", "storage-latest", "link-earliest", "link-latest", "group-earliest", "group-latest", "virtual-latest")
  for (name in paste0(out, ".biom")) {
    # rbiom would read what they name.
    leak <- unlist(lapply(as_rbiom(name)$metadata, as.character))
    expect_true(any(grepl("^priv[1-4]$|TOPSEC", leak)), info = name)
    expect_true(hdf5_elsewhere(name), info = name)
    expect_error(read_upload(name, clean), "takes some of its data from other files", class = "atima_http_error", info = name)
    for (part in c("metadata", "taxonomy", "tree"))
      expect_error(replace_component(rbiom::hmp50$clone(), part, name, clean), sprintf("The %s was not changed", part), class = "atima_http_error", info = name)
  }
  for (name in paste0(c("own-earliest", "own-latest", "other"), ".biom")) {
    expect_false(hdf5_elsewhere(name), info = name)
    expect_length(read_upload(name, clean)$biom$samples, 4L)
  }

  # Files that atima and rbiom write have none of it, however many columns
  # they have; nor has one that is no HDF5.
  biom <- rbiom::hmp50$clone()
  md   <- biom$metadata
  for (i in 1:60) md[[paste("Column", i)]] <- seq_len(nrow(md))
  biom$metadata <- md
  write_biom(biom, "many.biom", format = "hdf5")
  expect_false(hdf5_elsewhere("many.biom"))
  for (f in bundled_projects()$file) expect_false(hdf5_elsewhere(f), info = f)
  writeLines("a\tb", "table.txt")
  expect_false(hdf5_elsewhere("table.txt"))
  # One that cannot be read, or not whole, is not taken for something else.
  expect_error(hdf5_elsewhere("none"), "could not be read by the server", class = "atima_http_error")
  expect_error(hdf5_elsewhere("."), "could not be read by the server", class = "atima_http_error")
  local({
    local_mocked_bindings(file.size = function (...) 1e6, .package = "base")
    expect_error(hdf5_elsewhere("table.txt"), "could not be read by the server", class = "atima_http_error")
    expect_error(replace_component(biom, "metadata", "table.txt", clean), "could not be read by the server", class = "atima_http_error")
  })
  local({
    local_mocked_bindings(readBin = function (...) stop("cannot allocate vector"), .package = "base")
    expect_error(read_upload("link-latest.biom", clean), "could not be read by the server", class = "atima_http_error")
  })

  # What cannot be told is refused: no whole signature, a user's block before
  # the data, addresses of another size, a heap with a filter, the end missing.
  bytes  <- readBin("own-latest.biom", "raw", 1e6)
  change <- function (at, to) { x <- bytes; x[at] <- as.raw(to); writeBin(x, "odd.biom"); hdf5_elsewhere("odd.biom") }
  expect_false(change(1, 0x89))
  expect_true(change(5, 0))
  expect_true(change(9, 9))
  expect_true(change(10, 4))
  expect_true(change(13, 1))
  expect_true(change(length(bytes) + 1:9, c(charToRaw("FRHP"), as.raw(c(0, 7, 0, 5, 0)))))
  writeBin(bytes[1:20], "odd.biom")
  expect_true(hdf5_elsewhere("odd.biom"))
  for (block in c(512, 1024, 1536, 2^20)) {
    writeBin(c(charToRaw(strrep("a\t", block / 2)), bytes), "odd.biom")
    expect_true(hdf5_elsewhere("odd.biom"), info = block)
    expect_error(read_upload("odd.biom", clean), "takes some of its data", class = "atima_http_error", info = block)
  }
  writeBin(c(raw(100), bytes), "odd.biom")
  expect_false(hdf5_elsewhere("odd.biom"))
  for (name in c("t.h5", "t.HDF5.gz", "t.hdf.bz2")) { writeLines("a\tb", name); expect_true(hdf5_elsewhere(name), info = name) }

  # A reference is found wherever it is: also across the parts that are read.
  link <- readBin("link-latest.biom", "raw", 1e6)
  end  <- grepRaw(charToRaw("other.biom"), link, fixed = TRUE)
  mine <- link[(end - 30):(end + 60)]
  for (shift in c(-70, -45, -31, -20, 0)) {
    x <- c(bytes, raw(2^19 + shift - length(bytes)), mine, raw(100))
    writeBin(x, "odd.biom")
    expect_true(hdf5_elsewhere("odd.biom"), info = shift)
  }

  # As the browser sends it.
  s    <- local_open_project()
  resp <- s$upload(file.path(dir, "storage-latest.biom"), "mine.biom")
  expect_identical(resp$status, 400L)
  expect_match(response_json(resp)$error$message, "takes some of its data from other files", fixed = TRUE)
})


test_that("an upload is stored under a name of atima's own, with no ending", {

  # rbiom takes a file for HDF5 by the ending of its name too (`x.h5.gz`).
  s    <- local_open_project()
  seen <- list()
  local_mocked_bindings(job = function (fn, args, ...) { seen[[length(seen) + 1L]] <<- args$infile; stop_user("seen") })
  file <- withr::local_tempfile(fileext = ".h5.gz")
  writeLines("a\tb", file)
  for (name in c("x.h5.gz", "x.hdf5", "../../x.h5", "/etc/x.biom")) {
    s$upload(file, name)
    form <- multipart_body(list(component = "metadata", component_file = list(filename = name, value = charToRaw("a,b"))))
    handle_request(fake_request("POST", "/api/project/upload_component", form$body, s$session, content_type = form$content_type), s$app)
    try(upload_inline(s$REQ, "a\tb", filename = name), silent = TRUE)
  }
  expect_length(seen, 12L)
  for (path in seen) expect_match(basename(path), "^upload_[0-9a-f]+$")
  # And from the page that an app sends people to.
  expect_match(paste(deparse(body(api_upload_ticket)), collapse = " "), 'tempfile(pattern = "upload_", tmpdir = dir)', fixed = TRUE)
})


test_that("no upload has an address or a file opened that its text names", {

  heard <- local_listener()
  withr::local_options(timeout = 2)
  dir   <- withr::local_tempdir()
  file  <- file.path(dir, "secret.tsv")
  writeLines(c("#OTU ID\tMARKER1\tMARKER2", "MARKER3\t1\t2"), file)
  biom  <- rbiom::hmp50$clone()
  clean <- function (text) text
  at    <- sprintf("http://127.0.0.1:%i/x.biom", heard$port)

  names <- c(at, file, paste0("file://", file), paste("cat", file), paste0("|cat ", file), paste0("ftp://127.0.0.1:", heard$port, "/x"))
  texts <- unlist(lapply(names, function (x) c(
    x, paste0(x, "\n"), paste0("\n", x), paste0(x, "\t", x, "\n", x, "\t", x), paste0("#OTU ID\t", x, "\n", x, "\t5\n"), paste0(".sample,", x, "\nHMP01,", x, "\n"),
    paste0(">", x, "\n", x), paste0("(", x, ":1,b:2);"), paste0("#NEXUS\n", x),
    as.character(jsonlite::toJSON(x)), as.character(jsonlite::toJSON(x, auto_unbox = TRUE)),
    # A BIOM file of JSON with it wherever there is text.
    as.character(jsonlite::toJSON(auto_unbox = TRUE, null = "null", list(
      id = x, comment = x, format = x, format_url = x, type = "OTU table", generated_by = x, date = x, matrix_type = "sparse", matrix_element_type = "int", shape = c(2, 2),
      phylogeny = x, data = list(c(0, 0, 5), c(1, 1, 3), c(0, 1, 2)),
      rows    = list(list(id = "o1", metadata = list(taxonomy = I(x), sequence = x)), list(id = "o2", metadata = list(taxonomy = I(x), sequence = x))),
      columns = list(list(id = "s1", metadata = list(a = x)), list(id = "s2", metadata = list(a = x))) ))))))
  # One feature, whose sequence is then one text.
  texts <- c(texts, vapply(names, function (x) as.character(jsonlite::toJSON(auto_unbox = TRUE, list(
    matrix_type = "dense", matrix_element_type = "int", shape = c(1, 2), data = list(c(5, 3)), phylogeny = x,
    rows = list(list(id = x, metadata = list(sequence = x))), columns = list(list(id = "s1"), list(id = "s2")) ))), ""))

  read <- 0L
  for (text in texts) for (end in c("", ".txt", ".biom", ".json")) {
    infile <- file.path(dir, paste0("upload_1", end))
    writeLines(text, infile, sep = "")
    out <- list(tryCatch({ b <- read_upload(infile, clean)$biom; read <- read + 1L; list(b$metadata, b$taxonomy, b$samples, b$otus, b$sequences) }, error = conditionMessage))
    if (end == "") for (part in c("metadata", "taxonomy", "tree"))
      out[[part]] <- tryCatch({ b <- biom$clone(); replace_component(b, part, infile, clean); as.list(b[[part]]) }, error = conditionMessage)
    expect_false(any(grepl("MARKER", unlist(out), fixed = TRUE)), info = text)
    expect_false(heard$anyone(), info = text)
  }
  expect_gt(read, 10L)
})


test_that("pandoc is given no address to fetch", {

  heard <- local_listener()
  at    <- sprintf("http://127.0.0.1:%i/x", heard$port)
  # A description that was stored before there was a check, or by a hand.
  html  <- sprintf('<p>Mine</p><iframe src="%s"></iframe><img src="%s"><object data="%s"></object><a href="https://example.org/">a link</a>', at, at, at)
  biom  <- annotate_biom(rbiom::hmp50$clone(), "Title", html)
  expect_false(heard$anyone())
  expect_match(biom$comment, "Mine", fixed = TRUE)
  expect_match(biom$comment, "[a link](https://example.org/)", fixed = TRUE)

  # The other way, from what an upload says of itself.
  biom$comment <- sprintf("---\nbibliography: %s\n---\n\n![x](%s) <iframe src=\"%s\"></iframe>\n\n%s", at, at, at, html)
  said <- biom_to_details(biom)$description
  expect_false(heard$anyone())
  expect_no_match(said, "iframe|<img|<object")
})
