# The demo projects, seeded into a test's database (`db_seed()`): only
# hmp50 and gems of the bundled projects (`demo_projects`). Their import
# (`work_bundled()`, about 3 s for the two) is made once per test run, and
# each test after the first gets a copy of the stored files and cached
# summaries it made, under the same names, and rows of its own. Only for a
# seed in the test process (no pool): a pool's workers import for real.
seed_store    <- new.env()

# The package as built for CRAN has hmp50.biom alone (`.Rbuildignore`); there
# gems is written from rbiom's copy of it.
demo_projects <- function () {
  files <- bundled_projects()
  if (!"gems" %in% rownames(files)) {
    if (is.null(seed_store$gems_file)) {
      dir <- tempfile("atima_demo_")
      dir.create(dir)
      rbiom::write_biom(rbiom::gems, file.path(dir, "gems.biom"), format = "hdf5")
      seed_store$gems_file <- file.path(dir, "gems.biom")
    }
    files <- rbind(files, data.frame(row.names = "gems", file = seed_store$gems_file, folder = "", stringsAsFactors = FALSE))
  }
  # At the top of the public tree, whichever collection gems is listed in.
  files <- files[c("hmp50", "gems"), ]
  files$folder <- ""
  files
}

seed_real     <- get("work_bundled", asNamespace("atima"))

cached_work_bundled <- function (ctx, file) {
  root    <- dirname(ctx[['files_dir']])
  dataset <- basename(file)
  hit     <- seed_store[[dataset]]
  if (is.null(hit)) {
    list_made <- function () list.files(root, recursive = TRUE, all.files = TRUE)
    before <- list_made()
    res    <- seed_real(ctx, file)
    made   <- grep("^(files|cache)/", setdiff(list_made(), before), value = TRUE)
    keep   <- file.path(tempfile(paste0("atima_seed_", dataset, "_")))
    for (f in made) { dir.create(dirname(file.path(keep, f)), recursive = TRUE, showWarnings = FALSE); file.copy(file.path(root, f), file.path(keep, f)) }
    hit <- seed_store[[dataset]] <- list(res = res, keep = keep, made = made)
  } else {
    for (f in hit$made) { dir.create(dirname(file.path(root, f)), recursive = TRUE, showWarnings = FALSE); file.copy(file.path(hit$keep, f), file.path(root, f)) }
  }
  hit$res
}

# `db_seed()` of the demo projects, with the import made once per run (above).
test_seed <- function (DB, config) {
  testthat::local_mocked_bindings(work_bundled = cached_work_bundled, .package = "atima")
  db_seed(DB, config, files = demo_projects())
}


# A new, fully migrated atima database in a temporary data directory, wrapped
# in the `REQ` environment that request handlers expect. Everything is
# removed when the calling test finishes.
local_test_req <- function (env = parent.frame(), auth = "accounts") {

  data_dir <- withr::local_tempdir(pattern = "atima_test_", .local_envir = env)
  temp_dir <- withr::local_tempdir(pattern = "atima_temp_", .local_envir = env)
  dir.create(file.path(data_dir, "files"))
  dir.create(file.path(data_dir, "cache"))

  DB <- db_open(data_dir)
  withr::defer(db_close(DB), envir = env)

  as.environment(list(
    DB      = DB,
    CONFIG  = list(
      data_dir    = normalizePath(data_dir, winslash = "/"),
      temp_dir    = normalizePath(temp_dir, winslash = "/"),
      cache_size  = 1e8,
      session_ttl = 24 * 3600,
      guest_ttl   = 30 * 86400,
      signin_ttl  = 30 * 86400,
      trash_ttl   = 30 * 86400,
      app_ttl     = 30 * 86400,
      mcp_writes  = TRUE,
      app_changes_per_hour = 60L,
      public_url  = if (auth == "accounts") "http://localhost:8080",
      base_url    = if (auth == "accounts") "http://localhost:8080" else "http://127.0.0.1:8080",
      auth        = auth ),
    MEMO    = memo_new(),
    LEGACY  = legacy_state(),
    AUTH    = auth_new(auth),
    SESSION = list() ))
}


# The `app` argument of handle_request() for a test REQ. Without a `pool`,
# jobs run in the test process.
test_app <- function (REQ, pool = NULL) {
  list(db = REQ$DB, config = REQ$CONFIG, pool = pool, memo = REQ$MEMO, auth = REQ$AUTH, legacy = REQ$LEGACY)
}


# atima's `job_function()`, which takes a job's name for one of its `work_*()`
# functions only, and three names of the tests' own: "eval", an expression to
# run, "list", its arguments as they came, and "store_file".
names_to_job <- function (real) {
  out <- function (fn) {
    if (identical(fn, "eval")) return (eval)
    if (identical(fn, "list")) return (list)
    if (identical(fn, "store_file")) return (get("store_file", envir = asNamespace("atima")))
    real(fn)
  }
  environment(out) <- list2env(list(real = real), parent = baseenv())
  structure(out, tests = TRUE)
}
environment(names_to_job) <- baseenv()   # it is sent to the workers

test_job_function <- function () names_to_job(get("job_function", envir = asNamespace("atima")))


# A worker pool with a compute profile of its own. Called at the top of a
# test file, it serves every test in the file and is stopped when the file
# ends. Under devtools::test() the workers load atima from source, as the
# test process did; under R CMD check they use the installed package.
# `step` takes the place of the workers' job_step(), to hold a job up on its
# way (it is sent to them, so it finds only what its environment has).
local_test_pool <- function (workers = 2L, time_limit = 5, grace = 1, ..., step = NULL, env = parent.frame()) {

  profile <- paste0("atima-test-", random_string(8))

  testthat::skip_on_cran()

  init <- NULL

  if (pkgload::is_dev_package("atima")) {
    init <- function () {
      if (!isNamespaceLoaded("atima"))
        pkgload::load_all(path, quiet = TRUE, attach = FALSE, helpers = FALSE, attach_testthat = FALSE)
    }
    environment(init) <- list2env(list(path = pkgload::pkg_path()), parent = baseenv())
  }

  # The tests' own jobs, in the workers too.
  local({
    load <- init
    init <<- function () {
      if (is.function(load)) load()
      ns <- asNamespace("atima")
      if (!is.null(attr(ns$job_function, "tests"))) return ()
      made <- names_to_job(ns$job_function)
      unlockBinding("job_function", ns)
      assign("job_function", made, envir = ns)
    }
    environment(init) <<- list2env(list(load = load, names_to_job = names_to_job), parent = baseenv())
  })

  if (!is.null(step)) {
    load <- init
    init <- function () {
      if (is.function(load)) load()
      ns <- asNamespace("atima")
      if (identical(ns$job_step, step)) return ()
      unlockBinding("job_step", ns)
      assign("job_step", step, envir = ns)
    }
    environment(init) <- list2env(list(load = load, step = step), parent = baseenv())
  }

  pool <- pool_start(workers = workers, time_limit = time_limit, grace = grace, init = init, profile = profile, ...)
  withr::defer(pool_stop(pool), envir = env)

  pool
}


# Wait for a promise, keeping the event loop turning. Returns
# list(value = ) or list(error = ), or fails if it takes too long.
await <- function (promise, seconds = 60) {

  result <- NULL

  promises::then(
    promise,
    onFulfilled = function (value) result <<- list(value = value),
    onRejected  = function (error) result <<- list(error = error) )

  deadline <- Sys.time() + seconds
  while (is.null(result) && Sys.time() < deadline) later::run_now(timeoutSecs = 0.05)

  if (is.null(result)) stop("The promise did not settle within ", seconds, " seconds.")

  result
}


# Wait until `condition()` is TRUE, keeping the event loop turning.
wait_until <- function (condition, seconds = 30) {
  deadline <- Sys.time() + seconds
  repeat {
    if (condition()) return (TRUE)
    if (Sys.time() > deadline) return (FALSE)
    later::run_now(timeoutSecs = 0.05)
  }
}


# Run all that is put off for later, or some of it, but not for ever: something
# that puts itself off again and again would keep a test here.
run_all_later <- function (until = function () FALSE, seconds = 60) {
  deadline <- Sys.time() + seconds
  while (!later::loop_empty() && !until()) {
    if (Sys.time() > deadline) stop("Something still waits to run after ", seconds, " seconds.")
    later::run_now(timeoutSecs = 0.05)
  }
}


# A job for a worker that evaluates `expr` there. `eval` is found from the
# package namespace like any worker function, so tests need no hook in the
# package to run something slow, something that fails, or something that
# takes the worker down.
eval_job <- function (expr, finish = function (result) result) {
  job("eval", list(expr = expr), finish)
}


# Add a registered (non-guest) or guest user; returns the user_id.
add_test_user <- function (DB, full_name, is_guest = FALSE, is_admin = FALSE) {
  db_insert(DB, "users", "TUser", full_name = full_name, is_guest = is_guest, is_admin = is_admin)
}


# Add a row to biom_files that points at no real file; returns its id.
add_test_biom_file <- function (DB) {
  db_insert(DB, "biom_files", "TFile", file = paste0(random_string(10), ".biom"), hash = random_string(10))
}


# Add a project row whose BIOM files are placeholders. With a `user_id`, that
# user becomes its editor or viewer. Returns list(project_id, permission_id).
add_test_project <- function (
    DB, user_id = NULL, title = "Test project", is_editor = TRUE,
    collection_id = NULL, is_public = FALSE ) {

  bf_id <- add_test_biom_file(DB)

  project_id <- db_insert(
    DB = DB, table = "projects", err_code = "TProj1",
    title      = title,
    bf_id      = bf_id,
    access_key = random_key(12),
    public_key = if (is_public) random_key(8) )

  permission_id <- NULL
  if (!is.null(user_id))
    permission_id <- db_insert(
      DB = DB, table = "permissions", err_code = "TProj2",
      user_id = user_id, project_id = project_id,
      collection_id = collection_id, is_editor = is_editor )

  list(project_id = project_id, permission_id = permission_id)
}


# Open a session for `user_id` on `project_id`, the way api_init_session()
# does. Returns the credentials a browser would hold.
add_test_session <- function (DB, user_id, project_id) {

  token      <- auth_token_new(DB, user_id, ttl = 3600)
  auth_token <- token$auth_token

  session_key <- random_string(12)

  session_id <- db_insert(
    DB = DB, table = "sessions", err_code = "TSess2",
    auth_token_id = token$auth_token_id, user_id = user_id,
    draft_id      = create_draft(DB, project_id),
    ip_address    = "127.0.0.1", session_key = session_key )

  list(auth_token = auth_token, session_key = session_key, session_id = session_id)
}


# Let sessions open on test projects whose BIOM files are placeholders: the
# summary a worker would compute from the files is left empty.
local_fake_biom <- function (env = parent.frame()) {
  testthat::local_mocked_bindings(
    with_biom_data = function (REQ, then) then(session_biom(REQ, list())),
    .env = env )
}


# The credentials a response from /api/session/init hands to the browser.
session_from <- function (resp) {
  list(
    auth_token  = sub("^auth_token=([A-Za-z0-9]+);.*$", "\\1", resp$headers[['Set-Cookie']]),
    session_key = resp$headers[['x-session-key']] )
}


# A request as httpuv would hand it to the app.
#   body     a named list (sent as JSON), or a raw vector with `content_type`
#   session  from add_test_session(), or NULL for a visitor with no session
fake_request <- function (
    method, path, body = NULL, session = NULL, query = "",
    content_type = "application/json" ) {

  if (is.list(body))
    body <- charToRaw(as.character(jsonlite::toJSON(body, auto_unbox = TRUE)))

  list(
    REQUEST_METHOD = method,
    PATH_INFO      = path,
    QUERY_STRING   = query,
    CONTENT_TYPE   = content_type,
    HTTP_HOST      = "127.0.0.1:8080",
    REMOTE_ADDR    = "127.0.0.1",
    HTTP_COOKIE    = if (!is.null(session)) paste0("auth_token=", session$auth_token),
    HEADERS        = if (!is.null(session)) c('x-session-key' = session$session_key) else character(0),
    rook.input     = list(read = function () body) )
}


# A multipart/form-data body. `fields` is a named list of strings and of
# list(filename, value = <raw>) for files.
# Returns list(body = <raw>, content_type).
multipart_body <- function (fields) {

  boundary <- "----atimatestboundary"
  body     <- raw(0)

  for (name in names(fields)) {
    field <- fields[[name]]
    head  <- sprintf('--%s\r\nContent-Disposition: form-data; name="%s"', boundary, name)
    if (is.list(field)) {
      head  <- paste0(head, sprintf('; filename="%s"\r\nContent-Type: application/octet-stream', field$filename))
      value <- field$value
    } else {
      value <- charToRaw(field)
    }
    body <- c(body, charToRaw(paste0(head, "\r\n\r\n")), value, charToRaw("\r\n"))
  }

  body <- c(body, charToRaw(sprintf("--%s--\r\n", boundary)))

  list(body = body, content_type = paste0("multipart/form-data; boundary=", boundary))
}


# The parsed JSON body of a response.
response_json <- function (resp) {
  jsonlite::fromJSON(resp$body, simplifyVector = FALSE)
}


# What a database's schema says, independent of how the CREATE statements
# were formatted: columns, foreign keys and indexes of every table.
db_schema_summary <- function (DB) {

  tables <- sort(DBI::dbListTables(DB))
  tables <- tables[!startsWith(tables, "sqlite_")]

  lapply(stats::setNames(nm = tables), function (table) {

    columns <- DBI::dbGetQuery(DB, sprintf("PRAGMA table_info(%s)", table))
    columns <- columns[order(columns$name), c("name", "type", "notnull", "dflt_value", "pk")]

    fkeys <- DBI::dbGetQuery(DB, sprintf("PRAGMA foreign_key_list(%s)", table))
    fkeys <- fkeys[order(fkeys$from), c("table", "from", "to", "on_update", "on_delete")]

    indexes <- DBI::dbGetQuery(DB, sprintf("PRAGMA index_list(%s)", table))
    indexes <- indexes[order(indexes$name), c("name", "unique")]
    indexes$columns <- vapply(indexes$name, FUN.VALUE = character(1), function (index) {
      paste(DBI::dbGetQuery(DB, sprintf("PRAGMA index_info(%s)", index))$name, collapse = ",") })

    rownames(columns) <- rownames(fkeys) <- rownames(indexes) <- NULL

    list(columns = columns, foreign_keys = fkeys, indexes = indexes)
  })
}


# Send the server log to a file for the rest of the calling test, and return
# a function that reads it back as a list of entries.
local_log <- function (env = parent.frame()) {
  file <- withr::local_tempfile(.local_envir = env)
  withr::local_options(atima.log = file, .local_envir = env)
  function () {
    if (!file.exists(file)) return (list())
    lapply(readLines(file), jsonlite::fromJSON, simplifyVector = FALSE)
  }
}

log_errors <- function (entries) Filter(function (e) e$event == "error", entries)


# The names of the metadata fields in a `BIOM` reply.
field_names <- function (BIOM) vapply(BIOM$fields, function (f) f$name, character(1))


# A seeded database and a guest session on hmp50. Jobs run in the test
# process.
local_open_project <- function (env = parent.frame()) {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  REQ <- local_test_req(env)
  test_seed(REQ$DB, REQ$CONFIG)

  app  <- test_app(REQ)
  resp <- handle_request(fake_request("POST", "/api/session/init", list()), app)

  session <- list(
    auth_token  = sub("^auth_token=([A-Za-z0-9]+);.*$", "\\1", resp$headers[['Set-Cookie']]),
    session_key = resp$headers[['x-session-key']] )

  list(
    REQ     = REQ,
    DB      = REQ$DB,
    app     = app,
    session = session,
    BIOM    = response_json(resp)$BIOM,
    post    = function (path, args = list()) handle_request(fake_request("POST", path, args, session), app),
    upload  = function (file, name, ...) {
      form <- multipart_body(list(biom_file = list(filename = name, value = read_file_raw(file)), ...))
      handle_request(fake_request("POST", "/api/project/upload", form$body, session, content_type = form$content_type), app)
    },
    temp    = file.path(REQ$CONFIG$temp_dir, session$session_key) )
}


# Something that listens on this computer, to see whether code under test
# connects to an address that it was given. `anyone()` says whether somebody has
# since it was last asked, and hangs up on them.
local_listener <- function (env = parent.frame()) {
  for (try in 1:20) {
    port   <- withr::with_preserve_seed({ set.seed(NULL); sample(20000:60000, 1) })
    listen <- tryCatch(suppressWarnings(serverSocket(port)), error = function (e) NULL)
    if (!is.null(listen)) break
  }
  withr::defer(close(listen), envir = env)
  list(port = port, anyone = function () {
    met <- FALSE
    while (isTRUE(socketSelect(list(listen), timeout = 0))) { close(socketAccept(listen, timeout = 2)); met <- TRUE }
    met
  })
}
