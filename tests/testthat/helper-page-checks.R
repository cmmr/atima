# Checks every built page must pass (REVAMP.md, "Pages"), as
# `test-page-run.R` checks Ordination: it runs on the demo project, draws
# PNG, SVG and PDF, gives a table, a Methods paragraph and R code, and the
# code runs on its own to the same result.

# Run a page through the route; stop with the server's message if it fails.
page_check_run <- function (op, page, request = list(), image = NULL) {
  args <- list(page = page, request = request)
  if (!is.null(image)) args$image <- image
  resp <- op$post("/api/page/run", args)
  body <- response_json(resp)
  if (resp$status != 200L) stop("page '", page, "' answered ", resp$status, ": ", body$error$message)
  expect_no_old_col(body$code)
  body
}


# Set the open project's state (roles, preparation), as the browser does.
page_check_state <- function (op, ...) {
  resp <- op$post("/api/project/state", list(state = c(list(confirmed = TRUE), list(...))))
  if (resp$status != 200L) stop("the state was refused: ", response_json(resp)$error$message)
  invisible(response_json(resp)$BIOM)
}


# The stored file of the open session's project.
page_check_file <- function (op) {
  row <- DBI::dbGetQuery(op$DB, paste(
    "SELECT b.file FROM sessions s JOIN drafts d ON d.draft_id = s.draft_id",
    "JOIN biom_files b ON b.biom_file_id = d.bf_id WHERE s.session_key = ?"), params = list(op$session$session_key))
  file.path(op$REQ$CONFIG$data_dir, "files", row$file)
}


# Evaluate a page's R code on the stored file, in a new environment.
# Returns the environment, with `.value` the value of the last line (the
# figure's call: what a plot function returns).
page_check_eval <- function (op, code) {
  code <- sub("rbiom::read_biom\\(\"[^\"]+\"\\)", sprintf("rbiom::read_biom(%s)", deparse(page_check_file(op))), code)
  env  <- new.env(parent = globalenv())
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  # rbiom 3.1.0 warns about the encoding of the path of an HDF5 file it reads.
  value <- withCallingHandlers(
    expr    = { v <- NULL; for (e in parse(text = code)) v <- eval(e, envir = env); v },
    warning = function (w) invokeRestart("muffleWarning"),
    message = function (m) invokeRestart("muffleMessage") )
  assign(".value", value, envir = env)
  env
}


# A table as the browser gets it, from an R object (as `result_table()`
# makes it, through JSON).
page_check_table <- function (step, x, part = NULL, title = NULL) {
  jsonlite::fromJSON(jsonlite::toJSON(result_table(step, x, title = title, part = part), null = "null", digits = NA, json_verbatim = TRUE), simplifyVector = FALSE)
}


# Two tables are the same: their columns, rows and values (numbers to six
# significant digits).
page_check_same_table <- function (got, want, info = NULL) {
  expect_identical(unlist(got$columns), unlist(want$columns), info = info)
  expect_identical(got$n_rows, want$n_rows, info = info)
  flat <- function (t) unlist(lapply(t$rows, function (r) vapply(r, function (v) if (is.null(v)) NA_character_ else as.character(v), "")))
  g <- flat(got); w <- flat(want)
  num <- !is.na(suppressWarnings(as.numeric(g))) & !is.na(suppressWarnings(as.numeric(w)))
  expect_identical(g[!num], w[!num], info = info)
  expect_equal(as.numeric(g[num]), as.numeric(w[num]), tolerance = 1e-5, info = info)
}


#' Run a built page and check all it gives.
#'
#' @param op       From `local_open_project()`.
#' @param page     The page's id.
#' @param request  Its request.
#' @param text     Patterns the Methods paragraph must match.
#' @param code     Patterns (fixed) the R code must have.
#' @param formats  The figure formats to draw.
#' @return The response to the PNG request.
page_check <- function (op, page, request = list(), text = character(0), code = character(0), formats = c("png", "svg", "pdf")) {

  info <- paste(page, jsonlite::toJSON(request, auto_unbox = TRUE))
  def  <- page_def(page)
  body <- page_check_run(op, page, request, image = list(format = "png", width = 640, height = 480))

  # The figure, on each device.
  expect_match(body$image_url, "\\.png$", info = info)
  expect_gt(file.size(file.path(op$temp, basename(body$image_url))), 3000)
  for (fmt in setdiff(formats, "png")) {
    other <- page_check_run(op, page, request, image = list(format = fmt, width = 640, height = 480))
    file  <- file.path(op$temp, basename(other$image_url))
    expect_match(other$image_url, paste0("\\.", fmt, "$"), info = info)
    expect_gt(file.size(file), 1000)
    if (fmt == "svg") expect_match(paste(readLines(file, warn = FALSE), collapse = ""), "<svg", info = info)
    if (fmt == "pdf") expect_identical(rawToChar(readBin(file, "raw", 5)), "%PDF-", info = info)
    expect_identical(other$code, body$code, info = info)
    expect_identical(other$tables, body$tables, info = info)
  }

  # The plots each drawn step has, and a table for each.
  expect_true(body$plot$step %in% def$draw, info = info)
  expect_gt(length(body$plots), 0)
  expect_gt(length(body$tables), 0)
  for (t in body$tables) {
    expect_true(is.character(t$title) && nzchar(t$title), info = info)
    expect_gt(length(t$columns), 0)
    expect_gt(t$n_rows, 0)
  }

  # Methods: one paragraph, each sentence once, ending with atima's.
  sentences <- split_sentences(body$methods$text)
  expect_identical(anyDuplicated(sentences), 0L, info = info)
  expect_match(body$methods$text, "ATIMA", fixed = TRUE, info = info)
  for (pattern in text) expect_match(body$methods$text, pattern, info = info)

  # The R code: mieco's functions as they ran.
  expect_match(body$code, "library(mieco)", fixed = TRUE, info = info)
  expect_match(body$code, paste0(body$plot$type, "("), fixed = TRUE, info = info)
  for (pattern in code) expect_match(body$code, pattern, fixed = TRUE, info = info)

  # The code runs on its own, to the same result: the table of the step
  # drawn is the table of what the code made.
  env  <- page_check_eval(op, body$code)
  step <- body$plot$step
  got  <- Filter(function (t) identical(t$step, step), body$tables)[[1]]
  obj  <- if (draws_itself(def$chain[[step]]$fn)) env$.value else get(step, envir = env)
  page_check_same_table(got, page_check_table(step, obj, def$chain[[step]]$table, got$title), info = info)

  body
}
