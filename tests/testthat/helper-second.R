# Helpers for the tests of pages that borrow a second project's table
# (`R/second-project.R`).


# A small table of simulated metabolites for the samples of rbiom's hmp50
# (all but the first two, and three samples it does not have), written as a
# BIOM file; returns its path. Not whole numbers, no taxonomy and no tree:
# the first five follow the reads of a genus, the others are noise.
#
#   rename  a function of the samples' names, to spoil them
#   names   the features' names, for features of the same name as taxa
second_biom_file <- function (rename = identity, names = sprintf("M%02d", 1:20), env = parent.frame()) {

  biom <- rbiom::hmp50
  gen  <- as.matrix(mieco::count_rollup(biom, "Genus"))
  ids  <- rownames(gen)[-(1:2)]
  top  <- names(sort(colSums(gen), decreasing = TRUE))[1:5]

  m <- withr::with_seed(7, vapply(seq_along(names), FUN.VALUE = numeric(length(ids) + 3), function (k) {
    signal <- if (k <= 5) c(log1p(gen[ids, top[[k]]]), 1, 1, 1) else 0
    round(exp(1 + signal / 4 + stats::rnorm(length(ids) + 3, 0, 0.3)), 3)
  }))
  dimnames(m) <- list(rename(c(ids, "X01", "X02", "X03")), names)

  file <- withr::local_tempfile(fileext = ".biom", .local_envir = env)
  rbiom::write_biom(rbiom::as_rbiom(list(counts = t(m))), file, format = "json")
  file
}


# Add a project to the database, as saved, and return its id: its stored
# file, its summary's numbers and its state. Nobody has a grant on it unless
# given one.
#   grants  by user id (names), "view" or "edit"
stored_project <- function (REQ, file, title, state = "{}", grants = list(), public_key = NULL) {

  DB   <- REQ$DB
  ctx  <- worker_ctx(REQ$CONFIG)
  made <- work_import(ctx, file, basename(file))
  id   <- db_insert(DB, "projects", "TAddP1",
    title = title, bf_id = register_biom_file(DB, made$file), access_key = random_string(24), state = state,
    n_samples = made$details$n_samples, n_taxa = made$details$n_taxa,
    meta_colnames = as.character(jsonlite::toJSON(made$details$meta_colnames)))
  if (!is.null(public_key)) db_update(DB, "projects", id, "TAddP2", public_key = public_key)
  for (u in names(grants)) update_permissions(DB, as.integer(u), id, grants[[u]])
  as.integer(id)
}


# A server with accounts, the two demo projects, and people:
#
#   ada    has an account and two projects of her own: `gut` (hmp50's file,
#          private, with a column that splits the samples for training) and
#          `mets` (`second_biom_file()`, private)
#   bob    has an account; Ada shares with him what a test says
#   guest  has not signed in
#
# Each is a `test_browser()`, open on hmp50 until told otherwise.
local_second <- function (mets = second_biom_file(env = env), mets_state = "{}", env = parent.frame()) {

  testthat::skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  REQ <- local_test_req(env)
  REQ$CONFIG$base_url <- "http://localhost:8080"
  test_seed(REQ$DB, REQ$CONFIG)
  app <- test_app(REQ)

  ada <- add_test_account(REQ$DB, "Ada Lovelace", "ada@example.org")
  bob <- add_test_account(REQ$DB, "Bob Boole", "bob@example.org")

  gut <- rbiom::hmp50$clone()
  md  <- as.data.frame(gut$metadata)
  md$Split <- rep(c("train", "train", "test", "train"), length.out = nrow(md))
  gut$metadata <- md
  file <- withr::local_tempfile(fileext = ".biom", .local_envir = env)
  suppressWarnings(rbiom::write_biom(gut, file, format = "json"))

  own  <- stats::setNames(list("edit"), ada)
  s <- list(
    REQ = REQ, DB = REQ$DB, app = app, ada_id = ada, bob_id = bob,
    gut   = stored_project(REQ, file, "Ada's gut study", state = '{"confirmed":true,"roles":{"group":["Body Site"]}}', grants = own),
    mets  = stored_project(REQ, mets, "Secret metabolites", state = mets_state, grants = own),
    hmp50 = db_query(REQ$DB, "SELECT project_id FROM projects WHERE public_key = 'hmp50'", "TSec1"),
    gems  = db_query(REQ$DB, "SELECT project_id FROM projects WHERE public_key = 'gems'", "TSec2") )

  sign_in <- function (email) {
    b    <- test_browser(app)
    resp <- b$sign_in(email)
    if (resp$status != 200L) stop("could not sign in: ", resp$body)
    b$open()
    b
  }
  s$ada   <- sign_in("ada@example.org")
  s$bob   <- sign_in("bob@example.org")
  s$guest <- test_browser(app)
  s
}

# Open a project in a browser's tab.
second_go <- function (s, b, project) {
  key <- db_query(s$DB, "SELECT access_key, public_key FROM projects WHERE project_id = ?", "TSec3", list(project))
  b$open(list(access_key = if (is.na(key$public_key)) key$access_key else key$public_key))
  invisible(b)
}

# Run a page that borrows a project; stops unless answered 200.
second_run <- function (b, page, project = NULL, request = list(), ...) {
  if (!is.null(project)) request$second <- list(project = project)
  resp <- b$post("/api/page/run", list(page = page, request = request, ...))
  if (resp$status != 200L) stop("page run answered ", resp$status, ": ", resp$body)
  response_json(resp)
}

# The stored file of the project at an address in the R code.
second_file <- function (s, url) {
  key  <- strsplit(sub("^http://localhost:8080/", "", url), "/", fixed = TRUE)[[1]][[1]]
  file <- db_query(s$DB, "SELECT file FROM projects JOIN biom_files ON biom_file_id = bf_id WHERE access_key = ? OR public_key = ?", "TSec4", list(key, key))
  if (is.null(file)) stop("no project is at ", url)
  file.path(s$REQ$CONFIG$data_dir, "files", file)
}

# Run a page's (or a Report's) R code with each file read from where the
# server keeps it; returns the environment.
second_eval <- function (s, code) {
  urls <- unique(regmatches(code, gregexpr("(?<=read_biom\\(\")[^\"]+", code, perl = TRUE))[[1]])
  for (u in urls) code <- gsub(sprintf("\"%s\"", u), deparse(second_file(s, u)), code, fixed = TRUE)
  env <- new.env(parent = globalenv())
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  suppressMessages(suppressWarnings(eval(parse(text = code), envir = env)))
  env
}

# A run's R code, on its own, makes the run's tables.
expect_second_code <- function (s, page, body) {
  env <- second_eval(s, body$code)
  def <- page_def(page)
  for (t in body$tables) {
    step  <- def$chain[[t$step]]
    attr1 <- names(step$attrs)[vapply(step$attrs, function (a) endsWith(t$title, a), logical(1))]
    part  <- if (is.character(step$table) && length(attr1) == 0) step$table[endsWith(t$title, paste0(": ", gsub("_", " ", step$table)))][[1]]
    mine  <- if (length(attr1) > 0) table_json(t$step, t$title, result_frame(attr(env[[t$step]], attr1)))
             else result_table(t$step, env[[t$step]], part = part, title = t$title)
    mine  <- jsonlite::fromJSON(jsonlite::toJSON(mine, auto_unbox = TRUE, null = "null", na = "null", digits = NA), simplifyVector = FALSE)
    testthat::expect_identical(mine$n_rows, t$n_rows, label = paste(page, t$title))
    testthat::expect_identical(unlist(mine$columns), unlist(t$columns), label = paste(page, t$title))
    testthat::expect_equal(r5_rows(mine), r5_rows(t), tolerance = 1e-5, label = paste(page, t$title))
  }
  invisible(env)
}
