# Helpers for the tests of the pages of the areas Longitudinal,
# Associations, Prediction, Ecology and Planning.


# hmp50 with columns that the demo projects do not have: a subject sampled
# five times (`Subject`, `Day`), the arm of a trial (`Arm`), coordinates
# (`Latitude`, `Longitude`) and an environment for source tracking (`Env`,
# the body site for most samples and "Sink" for the stool samples). Written
# as a BIOM file; returns its path.
r5_biom_file <- function (env = parent.frame()) {

  biom <- withCallingHandlers(rbiom::hmp50$clone(), warning = function (w) {
    if (grepl("native encoding|translated to UTF-8", conditionMessage(w))) invokeRestart("muffleWarning") })

  md <- as.data.frame(biom$metadata)
  n  <- nrow(md)
  withr::with_seed(1, {
    md$Subject   <- sprintf("P%02d", rep(seq_len(ceiling(n / 5)), each = 5))[seq_len(n)]
    md$Day       <- rep(c(0, 7, 14, 21, 28), length.out = n)
    md$Arm       <- ifelse(rep(seq_len(ceiling(n / 5)), each = 5)[seq_len(n)] %% 2 == 0, "treated", "control")
    md$Latitude  <- round(29 + as.integer(factor(md[['Body Site']])) / 5 + stats::runif(n, 0, 0.2), 4)
    md$Longitude <- round(-95 - stats::runif(n, 0, 1), 4)
  })
  md$Env <- ifelse(md[['Body Site']] == "Stool", "Sink", as.character(md[['Body Site']]))
  biom$metadata <- md

  file <- withr::local_tempfile(fileext = ".biom", .local_envir = env)
  rbiom::write_biom(biom, file, format = "json")
  file
}


# A session on that project, with these roles confirmed (and any other
# changes to the state).
local_r5_project <- function (roles = list(), ..., env = parent.frame()) {
  op   <- local_open_project(env)
  resp <- op$upload(r5_biom_file(env), "r5.biom")
  if (resp$status != 200L) stop("upload answered ", resp$status, ": ", response_json(resp)$error$message)
  r5_set_state(op, list(confirmed = TRUE, roles = roles, ...))
  op
}


# Change the open project's state.
r5_set_state <- function (op, state) {
  resp <- op$post("/api/project/state", list(state = state))
  if (resp$status != 200L) stop("state answered ", resp$status, ": ", response_json(resp)$error$message)
  invisible(response_json(resp)$BIOM)
}


# One page's run, as the browser asks for it.
r5_run <- function (op, page, request = list(), image = NULL) {
  args <- list(page = page, request = request)
  if (!is.null(image)) args$image <- image
  resp <- op$post("/api/page/run", args)
  body <- response_json(resp)
  if (resp$status != 200L) stop("page run answered ", resp$status, ": ", body$error$message)
  expect_no_old_col(body$code)
  body
}


# The stored file of the open session's project.
r5_stored_file <- function (op) {
  row <- DBI::dbGetQuery(op$DB, paste(
    "SELECT b.file FROM sessions s JOIN drafts d ON d.draft_id = s.draft_id",
    "JOIN biom_files b ON b.biom_file_id = d.bf_id WHERE s.session_key = ?"), params = list(op$session$session_key))
  file.path(op$REQ$CONFIG$data_dir, "files", row$file)
}


# Run a page's R code on the stored file, in a new environment.
r5_eval_code <- function (op, code) {
  # Every read of the file: a Report's items each read it.
  code <- gsub("rbiom::read_biom\\(\"[^\"]+\"\\)", sprintf("rbiom::read_biom(%s)", deparse(r5_stored_file(op))), code)
  env  <- new.env(parent = globalenv())   # helpers live in package:atima, below what library() attaches
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  suppressMessages(withCallingHandlers(eval(parse(text = code), envir = env), warning = function (w) invokeRestart("muffleWarning")))
  env
}


# The table rows of a result table as a data frame of characters and
# numbers, for comparing.
r5_rows <- function (t) {
  rows <- table_row_list(t)
  if (length(rows) == 0) return (data.frame())
  cols <- lapply(seq_along(t$columns), function (j) {
    v <- lapply(rows, function (r) r[[j]])
    v <- lapply(v, function (x) if (is.null(x)) NA else x)
    utils::type.convert(as.character(unlist(v)), as.is = TRUE, na.strings = "NA")
  })
  names(cols) <- make.names(t$columns, unique = TRUE)
  as.data.frame(cols, stringsAsFactors = FALSE)
}


# Everything a built page must do, on the open project: its schema has
# controls for each step, it runs with `request` (the defaults when empty),
# draws PNG, SVG and PDF, gives a table for each drawn step that has one, a
# Methods paragraph and R code that runs on its own to the same tables.
# Returns the PNG run's body.
expect_page_works <- function (op, page, request = list(), plots = TRUE) {

  # The schema.
  resp   <- op$post("/api/page/schema", list(page = page))
  expect_identical(resp$status, 200L, label = page)
  schema <- response_json(resp)$page
  expect_null(schema$unmet, label = page)
  expect_gt(length(schema$steps), 0)
  for (step in schema$steps) {
    expect_true(is.character(step$name) && nzchar(step$title %||% step$name), info = page)
    fn_args <- unique(unlist(lapply(step$fns, function (fn) names(formals(getExportedValue("mieco", fn))))))
    # atima's own choice among a step's functions (`fn_selector`) too.
    if (length(step$fns) > 1) fn_args <- c(fn_args, "method")
    for (p in step$params) {
      expect_true(p$name %in% fn_args, info = paste(page, step$name, p$name))
      expect_false(isTRUE(p$r_only), info = paste(page, step$name, p$name))
      expect_true(nzchar(p$label), info = paste(page, step$name, p$name))
    }
    expect_false(any(c("counts", "tree", "data") %in% vapply(step$params, `[[`, "", "name")), info = paste(page, step$name))
  }
  expect_gt(length(schema$plots), 0)

  # The run, and the figure in three formats.
  body <- r5_run(op, page, request)
  png  <- file.path(op$temp, basename(body$image_url))
  expect_true(file.exists(png), label = page)
  expect_gt(file.size(png), 3000)
  for (fmt in c("svg", "pdf")) {
    other <- r5_run(op, page, request, image = list(format = fmt, width = 640, height = 480))
    f     <- file.path(op$temp, basename(other$image_url))
    expect_match(f, paste0("\\.", fmt, "$"))
    expect_gt(file.size(f), 1000)
    expect_identical(other$code, body$code)
  }

  # Every plot tab draws.
  if (isTRUE(plots))
    for (p in body$plots) for (type in unlist(p$types)) {
      req <- utils::modifyList(request, list(plot = list(step = p$step, type = type)))
      b   <- r5_run(op, page, req)
      expect_gt(file.size(file.path(op$temp, basename(b$image_url))), 3000, label = paste(page, p$step, type))
    }

  # Tables, Methods, code.
  expect_gt(length(body$tables), 0)
  for (t in body$tables) {
    expect_true(nzchar(t$title), info = paste(page, t$step))
    expect_gt(t$n_rows, 0, label = paste(page, t$step, t$title))
    expect_gt(length(t$columns), 0)
  }
  expect_gt(nchar(body$methods$text), 100)
  expect_match(body$methods$text, "ATIMA", fixed = TRUE)
  expect_identical(anyDuplicated(split_sentences(body$methods$text)), 0L)
  expect_match(body$code, "library(mieco)", fixed = TRUE)

  # The code runs, and gives the same tables.
  env <- r5_eval_code(op, body$code)
  def <- page_def(page)
  for (t in body$tables) {
    expect_true(exists(t$step, envir = env, inherits = FALSE), info = paste(page, t$step))
    # Which parts can depend on the method (`step(table_by)`).
    parts <- def$chain[[t$step]]$table_by[[as.character(attr(env[[t$step]], "method") %||% "")[1]]] %||% def$chain[[t$step]]$table
    # A table of an attribute of the result (`step(attrs)`) is that attribute's.
    attrs <- def$chain[[t$step]]$attrs
    attr1 <- names(attrs)[vapply(attrs, function (a) endsWith(t$title, a), logical(1))]
    part  <- if (is.character(parts) && length(attr1) == 0) parts[[which.max(vapply(parts, function (p) if (endsWith(t$title, gsub("_", " ", p))) nchar(p) else 0L, integer(1)))]]
    mine  <- if (length(attr1) > 0) table_json(t$step, t$title, step_attr_frames(list(attrs = attrs[attr1]), env[[t$step]], "")[[1]]$df)
             else result_table(t$step, env[[t$step]], part = part, title = t$title)
    mine  <- jsonlite::fromJSON(jsonlite::toJSON(mine, auto_unbox = TRUE, null = "null", na = "null", digits = NA), simplifyVector = FALSE)
    expect_identical(mine$n_rows, t$n_rows, label = paste(page, t$title))
    expect_identical(unlist(mine$columns), unlist(t$columns))
    expect_equal(r5_rows(mine), r5_rows(t), tolerance = 1e-5, label = paste(page, t$title))
  }

  invisible(body)
}
