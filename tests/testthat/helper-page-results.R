# What every built analysis page must give back when it runs (REVAMP.md,
# "Pages"): a figure in the format asked for, a table for each result it
# shows, a Methods paragraph with references, and R code that runs on its
# own, on the same file, to the same results.

# mieco's plots take their colours as `col` (b2285fe). One given as
# `colors` would be ignored without a word, so no R code may give one.
expect_no_old_col <- function (code) {
  if (is.character(code)) expect_no_match(paste(code, collapse = "\n"), "\\bcolors\\s*=", perl = TRUE)
  invisible(code)
}

# A page run through the route; stops unless it answered 200.
page_run <- function (op, page, request = list(), image = NULL) {
  args <- list(page = page, request = request)
  if (!is.null(image)) args$image <- image
  resp <- op$post("/api/page/run", args)
  body <- response_json(resp)
  if (resp$status != 200L) stop("page run answered ", resp$status, ": ", body$error$message)
  expect_no_old_col(body$code)
  body
}

# The page's schema for the open project.
page_schema_of <- function (op, page) {
  resp <- op$post("/api/page/schema", list(page = page))
  expect_identical(resp$status, 200L)
  response_json(resp)$page
}

# Confirm roles for the open project.
set_roles <- function (op, roles) {
  resp <- op$post("/api/project/state", list(state = list(confirmed = TRUE, roles = roles)))
  expect_identical(resp$status, 200L)
  invisible(resp)
}

# The stored file the open session's draft holds.
page_stored_file <- function (op) {
  row <- DBI::dbGetQuery(op$DB, paste(
    "SELECT b.file FROM sessions s JOIN drafts d ON d.draft_id = s.draft_id",
    "JOIN biom_files b ON b.biom_file_id = d.bf_id WHERE s.session_key = ?"), params = list(op$session$session_key))
  file.path(op$REQ$CONFIG$data_dir, "files", row$file)
}

# A table's rows as the browser gets them, for comparing two tables.
table_rows <- function (rows) {
  if (!inherits(rows, "json")) rows <- jsonlite::toJSON(rows, digits = NA, null = "null")
  jsonlite::fromJSON(rows, simplifyVector = FALSE)
}


# Check what a page run gave back, and that its R code reproduces it.
#
# @param op     From `local_open_project()`.
# @param page   The page's id.
# @param body   The run's answer.
# @param steps  The steps whose tables are expected, in order.
# @param words  Patterns the Methods paragraph must match.
# @param calls  Fixed strings the R code must contain.
# @param refs   The fewest references (atima's own is one).
expect_page_result <- function (op, page, body, steps, words = character(0), calls = character(0), refs = 2) {

  label <- sprintf("page '%s'", page)

  # The figure.
  file <- file.path(op$temp, basename(body$image_url))
  expect_true(file.exists(file), label = label)
  expect_gt(file.size(file), 2000, label = label)
  expect_true(all(vapply(body$plots, function (p) is.character(p$title) && nzchar(p$title), logical(1))), label = label)

  # The tables, one per result shown, each with a title.
  expect_identical(vapply(body$tables, function (t) t$step, ""), steps, label = label)
  for (t in body$tables) {
    expect_true(nzchar(t$title), label = paste(label, t$step))
    expect_gt(length(t$columns), 0, label = paste(label, t$step))
    expect_gt(t$n_rows, 0, label = paste(label, t$step))
  }

  # Methods, with references and without repeats.
  text <- body$methods$text
  for (w in words) expect_match(text, w, ignore.case = TRUE, label = label)
  expect_identical(anyDuplicated(split_sentences(text)), 0L, label = label)
  expect_gte(length(body$methods$references), refs, label = label)

  # The R code: mieco's own functions, from the file at its address.
  code <- body$code
  expect_match(code, "library(mieco)", fixed = TRUE)
  for (cl in calls) expect_match(code, cl, fixed = TRUE, label = paste(label, cl))

  # It runs on its own, on the same file, to the same tables.
  code <- sub("rbiom::read_biom\\(\"[^\"]+\"\\)", sprintf("rbiom::read_biom(%s)", deparse(page_stored_file(op))), code)
  env  <- new.env(parent = globalenv())
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  withCallingHandlers(eval(parse(text = code), envir = env), warning = function (w) {
    # rbiom 3.1.0 warns about the encoding of the path of an HDF5 file it reads.
    if (grepl("native encoding|translated to UTF-8", conditionMessage(w))) invokeRestart("muffleWarning") })

  def <- page_def(page)
  for (t in body$tables) {
    expect_true(exists(t$step, envir = env, inherits = FALSE), label = paste(label, "code makes", t$step))
    # The part of a step of several tables is the one its title ends with.
    parts <- def$chain[[t$step]]$table
    part  <- if (length(parts) == 1) parts else Find(function (p) endsWith(t$title, paste0(": ", gsub("_", " ", p))), parts)
    mine <- result_table(t$step, get(t$step, envir = env), title = t$title, part = part)
    expect_identical(unlist(mine$columns), unlist(t$columns), label = paste(label, t$step, "columns"))
    expect_equal(table_rows(mine$rows), t$rows, tolerance = 1e-5, label = paste(label, t$step, "rows"))
  }

  invisible(code)
}


# The same figure drawn as SVG and PDF, from the cache.
expect_page_formats <- function (op, page, request = list()) {
  for (fmt in c("svg", "pdf")) {
    body <- page_run(op, page, request, image = list(format = fmt, width = 600, height = 480))
    expect_match(body$image_url, paste0("\\.", fmt, "$"))
    file <- file.path(op$temp, basename(body$image_url))
    if (fmt == "svg") expect_match(paste(readLines(file, warn = FALSE), collapse = ""), "<svg")
    else expect_identical(rawToChar(readBin(file, "raw", 5)), "%PDF-")
  }
}


# A page's schema is valid: every step's controls are arguments of its
# functions, none is R-only, selectors' choices carry mieco's tiers in
# order, and every plot is a plot function of mieco's.
expect_page_schema <- function (schema, steps) {
  expect_null(schema$unmet)
  expect_identical(vapply(schema$steps, function (s) s$name, ""), steps)
  for (step in schema$steps) {
    fn_args <- unique(unlist(lapply(step$fns, function (fn) names(formals(getExportedValue("mieco", fn))))))
    for (p in step$params) {
      # atima's own choice among a step's functions (`fn_selector`) too.
      expect_true(p$name %in% c(fn_args, if (length(step$fns) > 1 && identical(step$selector, "method")) "method"), info = paste(step$name, p$name))
      expect_false(isTRUE(p$r_only), info = paste(step$name, p$name))
      expect_true(is.character(p$label) && nzchar(p$label), info = paste(step$name, p$name))
    }
    for (p in unlist(step$methods, recursive = FALSE)) expect_false(isTRUE(p$r_only), info = paste(step$name, p$name))
    expect_false(any(c("counts", "tree", "data", "dm", "x", "ord") %in% vapply(step$params, function (p) p$name, "")), info = step$name)
    if (!is.null(step$selector)) {
      sel   <- Filter(function (p) p$name == step$selector, step$params)[[1]]
      tiers <- vapply(sel$choices, function (ch) ch$tier, "")
      expect_identical(tiers, tiers[order(match(tiers, choice_tiers))], info = step$name)
      expect_true(all(vapply(sel$choices, function (ch) nzchar(ch$use_when), logical(1))), info = step$name)
    }
  }
  for (p in schema$plots) expect_true(p$fn %in% getNamespaceExports("mieco"), info = p$fn)
}
