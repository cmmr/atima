# Requests whose work goes to worker processes: handle_request() answers
# with a promise, the server stays responsive, and superseded, cancelled and
# overdue requests get their status codes.


pool <- local_test_pool(workers = 2L, time_limit = 60, grace = 1)

# A database with a user, a project and a session, served through the pool.
local_async_app <- function (env = parent.frame()) {
  REQ     <- local_test_req(env)
  user    <- add_test_user(REQ$DB, "Ada Lovelace")
  project <- add_test_project(REQ$DB, user)$project_id
  list(
    REQ     = REQ,
    DB      = REQ$DB,
    app     = test_app(REQ, pool),
    user    = user,
    project = project,
    session = add_test_session(REQ$DB, user, project) )
}

# The response a request ends in, whether or not it went through a worker.
response_of <- function (x) {
  if (inherits(x, "response")) return (x)
  result <- await(x)
  if (!is.null(result$error)) stop("handle_request() rejected its promise")
  result$value
}

# Make the handlers of these routes return the given jobs instead.
local_handlers <- function (handlers, env = parent.frame()) {
  real <- call_handler
  local_mocked_bindings(.env = env, call_handler = function (route, REQ, args) {
    handler <- handlers[[route$path]]
    if (is.null(handler)) real(route, REQ, args) else handler(REQ, args)
  })
}

pool_idle <- function () wait_until(function () pool$busy == 0L && length(pool$jobs) == 0L)


test_that("a compute request is answered through a worker with a promise", {

  s <- local_async_app()

  local_handlers(list(
    "/api/metadata/change_class" = function (REQ, args) eval_job(
      expr   = bquote(list(pid = Sys.getpid(), depth = .(args$col_num))),
      finish = function (result) list(pid = unbox(result$pid), depth = unbox(result$depth), user = unbox(REQ$SESSION$user_id)) )))

  out <- handle_request(fake_request("POST", "/api/metadata/change_class", list(col_num = 123), s$session), s$app)
  expect_true(promises::is.promise(out))

  resp <- response_of(out)
  expect_s3_class(resp, "response")
  expect_identical(resp$status, 200L)

  body <- response_json(resp)
  expect_identical(body$depth, 123L)
  expect_identical(body$user, s$user)
  expect_false(identical(body$pid, Sys.getpid()))

  # A fast route never becomes a promise.
  expect_s3_class(handle_request(fake_request("POST", "/api/session/heartbeat", list(), s$session), s$app), "response")
})


test_that("no transaction is open while a job runs, and each half is all-or-nothing", {

  s     <- local_async_app()
  title <- function () db_query(s$DB, "SELECT title FROM projects WHERE project_id = ?", "T1", list(s$project))
  set   <- function (REQ, value) db_query(REQ$DB, "UPDATE projects SET title = ? WHERE project_id = ?", "T2", list(value, s$project))

  local_handlers(list(
    "/api/metadata/change_class" = function (REQ, args) {
      set(REQ, "set by prepare")
      eval_job(quote({ Sys.sleep(1); "ok" }), finish = function (result) {
        set(REQ, "set by finish")
        if (args$col_num == 3) stop("finish failed")
        list()
      })
    }))

  out <- handle_request(fake_request("POST", "/api/metadata/change_class", list(col_num = 2), s$session), s$app)

  # The handler's work is committed and visible to a second connection
  # while the job is still running; another connection can write, too.
  other <- DBI::dbConnect(RSQLite::SQLite(), file.path(s$REQ$CONFIG$data_dir, "sqlite.db"))
  withr::defer(DBI::dbDisconnect(other))
  expect_identical(DBI::dbGetQuery(other, "SELECT title FROM projects")[[1]], "set by prepare")
  expect_identical(DBI::dbExecute(other, "UPDATE users SET affiliation = 'elsewhere'"), 1L)

  expect_identical(response_of(out)$status, 200L)
  expect_identical(title(), "set by finish")

  # A finish step that fails changes nothing, and the handler's own work stays.
  set(s$REQ, "before")
  resp <- response_of(handle_request(fake_request("POST", "/api/metadata/change_class", list(col_num = 3), s$session), s$app))
  expect_identical(resp$status, 500L)
  expect_identical(title(), "set by prepare")
})


test_that("a new request to a superseding route cancels the session's running one", {

  s      <- local_async_app()
  marker <- withr::local_tempfile()

  local_handlers(list(
    "/api/page/run" = function (REQ, args) eval_job(
      expr   = if (args$request$raw$tag == 1) bquote(local({ on.exit(writeLines("stopped", .(marker))); writeLines("running", .(marker)); Sys.sleep(30) })) else quote("drawn"),
      finish = function (result) list(result = unbox(result)) ),
    "/api/project/export" = function (REQ, args) eval_job(quote({ Sys.sleep(1); "exported" }), function (result) list(result = unbox(result))) ))

  plot <- function (depth, session = s$session) handle_request(
    fake_request("POST", "/api/page/run", list(page = "ordination", request = list(tag = depth)), session), s$app )

  first  <- plot(1)
  expect_true(wait_until(function () length(list.files(pool$marker_dir)) == 1L))
  expect_true(wait_until(function () file.exists(marker)))   # it is running, not just handed over

  # Another session's plot, and this session's export, are left alone.
  other_session <- add_test_session(s$DB, s$user, s$project)
  theirs <- handle_request(fake_request("POST", "/api/page/run", list(page = "ordination", request = list(tag = 3)), other_session), s$app)
  export <- handle_request(fake_request("POST", "/api/project/export", list(what = "metadata"), s$session), s$app)

  second <- plot(2)

  resp <- response_of(first)
  expect_identical(resp$status, 409L)
  expect_named(response_json(resp)$error, c("message", "id"))
  expect_match(response_json(resp)$error$message, "replaced by a newer one")

  expect_identical(response_json(response_of(second))$result, "drawn")
  expect_identical(response_json(response_of(theirs))$result, "drawn")
  expect_identical(response_json(response_of(export))$result, "exported")

  # The superseded job was really stopped.
  expect_true(pool_idle())
  expect_identical(readLines(marker), "stopped")
})


test_that("/api/session/abort cancels the session's jobs", {

  s <- local_async_app()

  local_handlers(list(
    "/api/page/run"           = function (REQ, args) eval_job(quote(Sys.sleep(30))),
    "/api/project/export" = function (REQ, args) eval_job(quote(Sys.sleep(30))) ))

  plot   <- handle_request(fake_request("POST", "/api/page/run", list(page = "ordination", request = list(tag = 1)), s$session), s$app)
  export <- handle_request(fake_request("POST", "/api/project/export", list(what = "metadata"), s$session), s$app)

  resp <- handle_request(fake_request("POST", "/api/session/abort", list(), s$session), s$app)
  expect_identical(resp$status, 200L)
  expect_identical(response_json(resp)$cancelled, 2L)

  expect_identical(response_of(plot)$status, 409L)
  expect_identical(response_of(export)$status, 409L)
  expect_true(pool_idle())

  # With nothing running, and with no pool, it is a harmless no-op.
  expect_identical(response_json(handle_request(fake_request("POST", "/api/session/abort", list(), s$session), s$app))$cancelled, 0L)
  expect_identical(response_json(handle_request(fake_request("POST", "/api/session/abort", list(), s$session), test_app(s$REQ)))$cancelled, 0L)
})


test_that("a session can ask where its plot stands: its place in the queue, or being drawn", {

  s <- local_async_app()

  local_handlers(list(
    "/api/page/run" = function (REQ, args) eval_job(
      expr   = if (args$request$raw$tag == 1) quote(Sys.sleep(30)) else quote("drawn"),
      finish = function (result) list(result = unbox(result)) )))

  session <- function () add_test_session(s$DB, s$user, s$project)
  plot    <- function (session, depth) handle_request(
    fake_request("POST", "/api/page/run", list(page = "ordination", request = list(tag = depth)), session), s$app )
  status  <- function (session, app = s$app) {
    resp <- handle_request(fake_request("POST", "/api/page/status", list(), session), app)
    expect_s3_class(resp, "response")          # answered at once, never through a worker
    expect_identical(resp$status, 200L)
    response_json(resp)
  }

  # Nothing asked for yet.
  expect_identical(status(s$session), list(state = "none"))

  # Two slow plots take the two workers; two more sessions wait.
  slow   <- list(session(), session())
  first  <- session()
  second <- session()
  busy   <- lapply(slow, plot, depth = 1)
  expect_true(wait_until(function () pool$busy == 2L))
  queued <- list(plot(first, 2), plot(second, 2))

  expect_identical(status(slow[[1]]), list(state = "running", cpus = 1L))           # with the cores it was granted
  expect_identical(status(first),  list(state = "queued", place = 1L, waiting = 2L))
  expect_identical(status(second), list(state = "queued", place = 2L, waiting = 2L))

  # Another session is told nothing of them, and no session, nothing at all.
  expect_identical(status(s$session), list(state = "none"))
  expect_identical(handle_request(fake_request("POST", "/api/page/status", list()), s$app)$status, 401L)

  # A worker comes free: the queue moves up, and the answer follows.
  handle_request(fake_request("POST", "/api/session/abort", list(), slow[[1]]), s$app)
  expect_identical(response_json(response_of(queued[[1]]))$result, "drawn")
  expect_identical(response_json(response_of(queued[[2]]))$result, "drawn")
  expect_identical(status(first), list(state = "none"))

  handle_request(fake_request("POST", "/api/session/abort", list(), slow[[2]]), s$app)
  for (b in busy) expect_identical(response_of(b)$status, 409L)
  expect_true(pool_idle())

  # A server that runs its jobs in its own process has no queue.
  expect_identical(status(s$session, test_app(s$REQ)), list(state = "none"))
})


test_that("a request over the time limit is answered 504, a crashed worker 500", {

  s        <- local_async_app()
  log_file <- withr::local_tempfile()
  withr::local_options(atima.log = log_file)

  withr::defer(pool$time_limit <- 60)
  pool$time_limit <- 4

  local_handlers(list(
    "/api/project/export" = function (REQ, args) eval_job(switch(
      args$what,
      metadata = quote(Sys.sleep(30)),
      taxonomy = quote(quit(save = "no")),
      tree     = quote(stop("a secret internal detail")) ))))

  export <- function (what) response_of(handle_request(fake_request("POST", "/api/project/export", list(what = what), s$session), s$app))

  resp <- export("metadata")
  expect_identical(resp$status, 504L)
  expect_match(response_json(resp)$error$message, "longer than the 4 seconds allowed")

  resp <- export("taxonomy")
  expect_identical(resp$status, 500L)
  expect_match(response_json(resp)$error$message, "^Internal error")

  resp <- export("tree")
  expect_identical(resp$status, 500L)
  expect_no_match(response_json(resp)$error$message, "secret")
  expect_match(response_json(resp)$error$report, "a secret internal detail", fixed = TRUE)

  # The details are in the log under the id the browser was given.
  entries <- lapply(readLines(log_file), jsonlite::fromJSON, simplifyVector = FALSE)
  entry   <- Filter(function (e) identical(e$id, response_json(resp)$error$id), entries)[[1]]
  expect_match(entry$detail, "a secret internal detail")

  expect_true(pool_idle())
  expect_true(wait_until(function () pool_connections(pool) == 2L))
})


test_that("a file whose reading never ends, or ends the worker, costs its sender an answer and nobody else anything", {

  # What a damaged HDF5 file can do in HDF5's own code: loop where R cannot
  # interrupt it, or crash. Stand-ins for both, in the function that reads.
  reading <- function (step) {
    if (step != "claimed") return ()
    imports <- parent.env(asNamespace("atima"))
    if (!is.null(attr(imports$as_rbiom, "tests"))) return ()
    real <- imports$as_rbiom
    made <- function (biom, ...) {
      first <- readLines(biom, n = 1L, warn = FALSE)
      if (first == "#LOOP")  suspendInterrupts(repeat NULL)
      if (first == "#CRASH") { tools::pskill(Sys.getpid(), if (.Platform$OS.type == "windows") 15L else 11L); Sys.sleep(30) }
      real(biom, ...)
    }
    unlockBinding("as_rbiom", imports)
    assign("as_rbiom", structure(made, tests = TRUE), envir = imports)
  }
  environment(reading) <- baseenv()

  pool <- local_test_pool(workers = 2L, time_limit = 60, grace = 1, step = reading)
  s    <- local_open_project()
  log  <- local_log()
  app  <- test_app(s$REQ, pool)
  pids <- function () vapply(pool$slots, function (w) if (worker_known(w)) w$pid else NA_integer_, 1L)
  idle <- function () wait_until(function () pool$busy == 0L && length(pool$jobs) == 0L && pool_connections(pool) == 2L && !anyNA(pids()))
  n    <- function () db_query(s$DB, "SELECT COUNT(*) FROM projects", "T1")
  events <- function () vapply(log(), function (e) e$event, "")

  upload <- function (text, name = "mine.biom") {
    form <- multipart_body(list(biom_file = list(filename = name, value = charToRaw(text))))
    handle_request(fake_request("POST", "/api/project/upload", form$body, s$session, content_type = form$content_type), app)
  }
  table <- "#OTU ID\tA\tB\tC\nOTU1\t5\t3\t2\nOTU2\t4\t0\t7\n"
  # Both workers have loaded what they need, which is not what is measured.
  # (One after the other: a session that has moved on drops what it asked for.)
  warm  <- function () for (i in 1:2) await(pool_submit(pool, "eval", list(expr = quote({ loadNamespace("rbiom"); Sys.sleep(1) }))))
  warm()
  expect_identical(response_of(upload(table))$status, 200L)
  expect_true(idle())
  had   <- n()
  first <- pids()
  procs <- lapply(pool$slots, function (w) w$handle)

  # It never ends: the time limit ends it, from outside. Meanwhile the other
  # worker, and this process, serve others.
  pool$time_limit <- 5
  stuck <- upload("#LOOP\n1\t2\n")
  other <- upload(table)
  expect_identical(response_of(other)$status, 200L)
  expect_true(pool$busy >= 1L)
  resp  <- response_of(stuck)
  expect_identical(resp$status, 504L)
  expect_match(response_json(resp)$error$message, "longer than the 5 seconds allowed")
  pool$time_limit <- 60
  expect_true(idle())
  expect_true("worker_killed" %in% events())
  second <- pids()
  expect_length(intersect(first, second), 1L)
  expect_true(proc_gone(procs[[which(!first %in% second)]]))

  # It crashes: said to be the file's fault, with no "internal error".
  resp <- response_of(upload("#CRASH\n1\t2\n"))
  expect_identical(resp$status, 400L)
  expect_match(response_json(resp)$error$message, "the process that was reading it ended. The file may be damaged. Nothing was changed.", fixed = TRUE)
  expect_true(idle())
  expect_true("worker_lost" %in% events())
  expect_length(intersect(second, pids()), 1L)

  # Nothing came of either, nothing is left of them, and both places have a worker.
  expect_identical(n(), had + 1L)
  expect_length(list.files(s$temp, pattern = "^upload_"), 0L)
  for (i in 1:2) expect_identical(response_of(upload(table))$status, 200L)
})


test_that("a job's result is dropped if the session moved to another project meanwhile", {

  s <- local_async_app()

  local_handlers(list(
    "/api/metadata/change_class" = function (REQ, args) eval_job(quote({ Sys.sleep(1); "late" }), function (result) stop("finish ran"))))

  out <- handle_request(fake_request("POST", "/api/metadata/change_class", list(col_num = 2), s$session), s$app)

  # Meanwhile the session opens a different project.
  other <- add_test_project(s$DB, s$user)$project_id
  db_query(s$DB, "UPDATE sessions SET draft_id = ? WHERE session_id = ?", "T1", list(create_draft(s$DB, other), s$session$session_id))

  resp <- response_of(out)
  expect_identical(resp$status, 409L)
  expect_match(response_json(resp)$error$message, "project changed")

  # And if the session is gone altogether, the answer is 401.
  out <- handle_request(fake_request("POST", "/api/metadata/change_class", list(col_num = 2), s$session), s$app)
  db_query(s$DB, "DELETE FROM sessions WHERE session_id = ?", "T2", list(s$session$session_id))
  expect_identical(response_of(out)$status, 401L)
})


test_that("real routes give the same answers through workers as in-process", {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")

  REQ <- local_test_req()
  db_seed(REQ$DB, REQ$CONFIG, pool, demo_projects())
  app <- test_app(REQ, pool)

  # Seeding went through a worker and filled the content-addressed store.
  files <- db_query(REQ$DB, "SELECT file, hash FROM biom_files", "T1")
  expect_identical(nrow(files), 2L)
  expect_true(all(files$file == paste0(files$hash, ".biom")))
  expect_setequal(list.files(file.path(REQ$CONFIG$data_dir, "files")), files$file)

  resp <- response_of(handle_request(fake_request("POST", "/api/session/init", list()), app))
  expect_identical(resp$status, 200L)
  session <- list(
    auth_token  = sub("^auth_token=([A-Za-z0-9]+);.*$", "\\1", resp$headers[['Set-Cookie']]),
    session_key = resp$headers[['x-session-key']] )
  expect_identical(response_json(resp)$BIOM$detected$depth, 1183L)

  post <- function (path, args = list()) response_of(handle_request(fake_request("POST", path, args, session), app))

  resp <- post("/api/page/run", list(page = "ordination", request = list(), image = list(width = 1600, height = 1200)))
  expect_identical(resp$status, 200L)
  body  <- response_json(resp)
  image <- file.path(REQ$CONFIG$temp_dir, sub("^/tmp/", "", body$image_url))
  expect_identical(readBin(image, "raw", 4), as.raw(c(0x89, 0x50, 0x4e, 0x47)))
  expect_match(body$code, "library(mieco)", fixed = TRUE)

  # A request is checked against mieco's descriptions in this process; a
  # bad option never gets to a worker.
  resp <- post("/api/page/run", list(page = "ordination", request = list(steps = list(dist = list(metric = "no_such_metric")))))
  expect_identical(resp$status, 400L)

  resp <- post("/api/project/state", list(state = list(confirmed = TRUE, preparation = list(depth = list(route = "rarefy", depth = 1000)))))
  expect_identical(response_json(resp)$BIOM$state$preparation$depth$depth, 1000L)

  expect_identical(response_json(post("/api/metadata/table", list(length = 5)))$recordsTotal, 50L)

  resp <- response_of(handle_request(fake_request("GET", paste0("/unsaved/", session$session_key, "/full.json")), app))
  expect_identical(resp$status, 200L)
  expect_type(resp$body, "raw")

  # The workers used atima's cache; rbiom no longer keeps one.
  cache_dir <- file.path(REQ$CONFIG$data_dir, "cache")
  expect_identical(list.dirs(cache_dir, full.names = FALSE, recursive = FALSE), "atima")
  expect_true(any(grepl("^biom_[0-9a-f]{64}\\.rds$", list.files(file.path(cache_dir, "atima")))))
  expect_length(list.files(cache_dir, pattern = "\\.tmp$", recursive = TRUE), 0)
})


test_that("the heartbeat is answered promptly over HTTP while a slow job runs", {

  skip_if_not_installed("curl")

  s <- local_async_app()

  local_handlers(list(
    "/api/metadata/change_class" = function (REQ, args) eval_job(quote({ Sys.sleep(5); "slow" }), function (result) list(result = unbox(result)))))

  server <- httpuv::startServer("127.0.0.1", httpuv::randomPort(), list(call = function (req) handle_request(req, s$app)))
  withr::defer(httpuv::stopServer(server))

  # Two browsers' worth of requests, each sent from a process of its own so
  # that this process is free to be the server. Each returns, per request,
  # its status, when it was answered and how long that took.
  client <- function (path, body, n) mirai::mirai(
    .expr = lapply(seq_len(n), function (i) {
      handle <- curl::new_handle(post = TRUE, postfields = body)
      curl::handle_setheaders(handle, "Content-Type" = "application/json", "Cookie" = cookie, "x-session-key" = key)
      sent <- Sys.time()
      res  <- curl::curl_fetch_memory(paste0(base, path), handle)
      list(status = res$status_code, answered = Sys.time(), seconds = as.numeric(difftime(Sys.time(), sent, units = "secs")), body = rawToChar(res$content))
    }),
    .args = list(
      path = path, body = body, n = n,
      base   = paste0("http://127.0.0.1:", server$getPort()),
      cookie = paste0("auth_token=", s$session$auth_token),
      key    = s$session$session_key ))

  slow <- client("/api/metadata/change_class", '{"col_num": 2}', 1)
  expect_true(wait_until(function () pool$busy == 1L))

  beats <- client("/api/session/heartbeat", "{}", 5)
  expect_true(wait_until(function () !mirai::unresolved(beats) && !mirai::unresolved(slow), seconds = 60))

  slow  <- slow$data[[1]]
  beats <- beats$data

  expect_identical(slow$status, 200L)
  expect_identical(jsonlite::fromJSON(slow$body)$result, "slow")
  expect_gte(slow$seconds, 4.5)

  # All five heartbeats were answered while the slow request was still
  # waiting for its worker, each in a fraction of the job's five seconds.
  expect_identical(vapply(beats, function (b) b$status, 1L), rep(200L, 5))
  expect_lt(max(vapply(beats, function (b) b$seconds, 1)), 1)
  expect_true(all(vapply(beats, function (b) b$answered < slow$answered, NA)))
})


test_that("a user with too many jobs at once is told to wait, and others are served", {

  s <- local_async_app()

  pool$max_user <- 2
  withr::defer(pool$max_user <- Inf)

  local_handlers(list(
    "/api/project/export" = function (REQ, args) eval_job(quote({ Sys.sleep(1); "exported" }), function (result) list(result = unbox(result))) ))

  export <- function (session) handle_request(fake_request("POST", "/api/project/export", list(what = "metadata"), session), s$app)

  # The same person in two tabs is one user.
  other_tab <- add_test_session(s$DB, s$user, s$project)
  first     <- export(s$session)
  second    <- export(other_tab)
  third     <- export(s$session)

  resp <- response_of(third)
  expect_identical(resp$status, 429L)
  expect_named(response_json(resp)$error, c("message", "id"))
  expect_match(response_json(resp)$error$message, "Too many of your requests")

  # Somebody else is not affected.
  them    <- add_test_user(s$DB, "Grace Hopper")
  grant   <- db_insert(s$DB, "permissions", "T1", user_id = them, project_id = s$project, is_editor = FALSE)
  theirs  <- export(add_test_session(s$DB, them, s$project))

  expect_identical(response_json(response_of(first))$result,  "exported")
  expect_identical(response_json(response_of(second))$result, "exported")
  expect_identical(response_json(response_of(theirs))$result, "exported")

  # With those done there is room again.
  expect_identical(response_of(export(s$session))$status, 200L)
  expect_true(pool_idle())
})


test_that("a response says how long its job waited and ran", {

  s <- local_async_app()

  # Each job waits for the gate to open, then runs for half a second: so
  # however long the requests take to send, the third has to wait for a
  # worker for at least that half second.
  gate <- withr::local_tempfile()
  local_handlers(list(
    "/api/project/export" = function (REQ, args) eval_job(
      bquote({ while (!file.exists(.(gate))) Sys.sleep(0.05); Sys.sleep(0.5); "exported" }),
      function (result) list(result = unbox(result)) )))

  export <- function () handle_request(fake_request("POST", "/api/project/export", list(what = "metadata"), s$session), s$app)

  # Three jobs for two workers: the third waits for one of the others.
  jobs <- list(export(), export(), export())
  writeLines("open", gate)
  resps  <- lapply(jobs, response_of)
  timing <- lapply(resps, function (resp) {
    expect_match(resp$headers[['Server-Timing']], "^queue;dur=[0-9.]+, job;dur=[0-9.]+$")
    as.numeric(regmatches(resp$headers[['Server-Timing']], gregexpr("[0-9.]+", resp$headers[['Server-Timing']]))[[1]])
  })

  expect_lt(timing[[1]][[1]], 300)
  expect_gte(timing[[3]][[1]], 300)
  for (t in timing) expect_gte(t[[2]], 450)

  # A request that needed no worker, or whose job failed, has no such header.
  expect_null(handle_request(fake_request("POST", "/api/session/heartbeat", list(), s$session), s$app)$headers[['Server-Timing']])
  expect_true(pool_idle())
})
