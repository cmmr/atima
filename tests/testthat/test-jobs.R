# The worker pool: dispatch, cancellation, time limit, lost and stuck workers.
#
# Note for expressions run with `eval` in a worker: a bare `on.exit()` there
# would replace worker_run()'s own, so wrap such code in `local()`.
#
# One pool of two workers serves the whole file. Jobs here call `eval` in
# the worker (see eval_job() in helper-db.R), which stands in for a slow,
# failing or crashing `work_*()` function.


pool <- local_test_pool(workers = 2L, time_limit = 3, grace = 1, max_queue = 3L)

# A rejection may come before the test looks at the promise; the empty
# handler keeps promises from reporting it as unhandled.
quiet <- function (promise) {
  promises::catch(promise, function (error) NULL)
  promise
}

# Jobs here get a minute, not the pool's three seconds, unless a test is
# about the time limit: on a busy machine a job that does nothing can take
# longer than three seconds to come back from a worker that has only just
# been interrupted.
submit <- function (expr, ..., time_limit = 60) quiet(pool_submit(pool, "eval", list(expr = expr), ..., time_limit = time_limit))

# What a settled promise's job returned.
value_of <- function (promise, ...) {
  result <- await(promise, ...)
  if (!is.null(result$error)) stop("job failed: ", conditionMessage(result$error), " ", result$error$detail)
  job_value(result$value)
}

# The condition a promise was rejected with.
error_of <- function (promise, ...) {
  result <- await(promise, ...)
  if (is.null(result$error)) stop("job did not fail")
  result$error
}

# Wait until every worker is free, every core is back in the budget and
# nothing is queued.
pool_idle <- function () wait_until(function () pool$busy == 0L && pool$used == 0L && length(pool$jobs) == 0L)

# The process ids of the pool's workers. A worker that has only just
# connected, or is still unwinding a job that was stopped, may not answer a
# roll call (or answers with an error value), so call until both do.
worker_pids <- function () {
  pids <- integer(0)
  wait_until(seconds = 10, condition = function () {
    answers <- pool_everywhere(pool, quote(Sys.getpid()))
    answers <- Filter(function (x) !mirai::is_error_value(x), answers)
    pids   <<- sort(unlist(answers))
    length(pids) == 2L
  })
  pids
}

connections <- function () pool_connections(pool)

# Blocks until interrupted, as R code does; then stops.
sleep_30 <- quote(Sys.sleep(30))

# Ignores interrupts, as compiled code can. On Unix the interrupt is a
# SIGINT, which R ignores while it waits for a child process.
deaf_30 <- if (.Platform$OS.type == "windows") {
  quote(suspendInterrupts({
    until <- Sys.time() + 30
    while (Sys.time() < until) Sys.sleep(0.2)
  }))
} else {
  quote(system("sleep 30"))
}


test_that("a job runs in a worker process, not in the main process", {

  pid <- value_of(submit(quote(Sys.getpid())))

  expect_false(identical(pid, Sys.getpid()))
  expect_true(pid %in% worker_pids())
  expect_length(worker_pids(), 2L)

  # The worker has atima and rbiom loaded and waiting.
  expect_true(value_of(submit(quote(all(c("atima", "rbiom") %in% loadedNamespaces())))))

  # A real worker function, by name, with its result brought back.
  dir   <- withr::local_tempdir()
  file  <- file.path(dir, "in.txt")
  writeLines("content", file)
  entry <- value_of(pool_submit(pool, "store_file", list(files_dir = dir, file = file)))
  expect_identical(entry$hash, file_sha256(file))
  expect_true(file.exists(file.path(dir, entry$file)))

  expect_true(pool_idle())
})


test_that("two workers run two jobs at the same time, and more jobs wait their turn", {

  # The first two jobs wait for each other, so they finish only if they run
  # at the same time; each job says when it started and ended.
  dir  <- withr::local_tempdir()
  meet <- function (i) bquote({
    start <- Sys.time()
    writeLines("here", file.path(.(dir), .(i)))
    until <- Sys.time() + 30
    while (length(list.files(.(dir))) < 2L && Sys.time() < until) Sys.sleep(0.05)
    Sys.sleep(0.5)
    list(pid = Sys.getpid(), met = length(list.files(.(dir))) == 2L, start = start, end = Sys.time())
  })
  wait <- quote({ start <- Sys.time(); Sys.sleep(0.5); list(pid = Sys.getpid(), start = start, end = Sys.time()) })

  jobs <- c(lapply(1:2, function (i) submit(meet(i))), lapply(3:4, function (i) submit(wait)))

  expect_identical(pool$busy, 2L)
  expect_length(pool$queue, 2L)

  out <- lapply(jobs, value_of)

  expect_true(out[[1]]$met)
  expect_true(out[[2]]$met)
  expect_length(unique(vapply(out, function (x) x$pid, integer(1))), 2L)

  # The other two started only when a worker was free.
  first_end <- min(out[[1]]$end, out[[2]]$end)
  expect_true(out[[3]]$start >= first_end)
  expect_true(out[[4]]$start >= first_end)
  expect_true(pool_idle())
})


test_that("the core limit is pinned in the worker, and mieco's plot notes are off", {

  out <- value_of(submit(quote({
    asNamespace("atima")$worker_init(list(cache_dir = tempdir(), cache_size = 1e6, cpus = 1L))
    list(parallelly::availableCores(), getOption("mieco.plot_note"))
  })))
  expect_identical(unname(out[[1]]), 1L)
  expect_false(out[[2]])
})


test_that("errors come back: the user's as a status, the rest as a worker error", {

  outcome <- await(submit(quote(asNamespace("atima")$stop_user("No such field."))))$value
  expect_identical(outcome$error$status, 400L)
  err <- expect_error(job_value(outcome), "No such field.", class = "atima_http_error")
  expect_identical(err$status, 400L)

  # Detail meant for the log travels with it.
  outcome <- await(submit(quote(asNamespace("atima")$with_user_errors("Unreadable.", detail = FALSE, stop("secret path")))))$value
  err     <- expect_error(job_value(outcome), "^Unreadable\\.$", class = "atima_http_error")
  expect_match(err$detail, "secret path")

  err <- error_of(submit(quote(stop("something internal"))))
  expect_s3_class(err, "atima_worker_error")
  expect_no_match(conditionMessage(err), "something internal")
  expect_match(err$detail, "something internal")

  # An error that rlang words only when asked, as vctrs' and tibble's are,
  # comes back with all its words; and its stack innermost last, as from
  # sys.calls().
  err <- error_of(submit(quote(local({
    pick  <- function (md) md[, names(md), drop = FALSE]
    outer <- function () { md <- tibble::tibble(a = 1, b = 2); names(md)[[2]] <- ""; pick(md) }
    outer() }))))
  expect_s3_class(err, "atima_worker_error")
  expect_match(err$detail, "^Error in md\\[, names\\(md\\), drop = FALSE\\]: \\S")
  expect_match(err$detail, "can't contain the empty string", fixed = TRUE)
  calls <- call_names(err$stack, n = 100L)
  expect_lt(match("outer", calls), match("pick", calls))

  expect_true(pool_idle())
})


test_that("a newer job with the same key cancels the running one", {

  marker <- withr::local_tempfile()

  first  <- submit(bquote(local({ on.exit(writeLines("stopped", .(marker))); writeLines("running", .(marker)); Sys.sleep(30) })), session_id = 1L, key = "1 /api/plot")
  expect_true(wait_until(function () length(list.files(pool$marker_dir)) == 1L))
  expect_true(wait_until(function () file.exists(marker)))   # it is running, not just handed over

  second <- submit(quote("second result"), session_id = 1L, key = "1 /api/plot")

  err <- error_of(first)
  expect_s3_class(err, "atima_http_error")
  expect_identical(err$status, 409L)
  expect_match(conditionMessage(err), "replaced by a newer one")

  expect_identical(value_of(second), "second result")

  # The first job really stopped: its worker is free long before 30 seconds.
  expect_true(pool_idle())
  expect_identical(readLines(marker), "stopped")
  expect_length(list.files(pool$marker_dir), 0L)

  # A different key, or none, leaves other jobs alone.
  a <- submit(quote({ Sys.sleep(0.5); "a" }), session_id = 1L, key = "1 /api/plot")
  b <- submit(quote("b"), session_id = 1L, key = "1 /api/project/rarefy")
  c <- submit(quote("c"), session_id = 1L)
  expect_identical(c(value_of(a), value_of(b), value_of(c)), c("a", "b", "c"))
})


test_that("a queued job that is superseded never starts", {

  ran <- withr::local_tempfile()

  busy   <- list(submit(sleep_30, session_id = 5L), submit(sleep_30, session_id = 5L))
  # Both running (each has written its marker) before they are cancelled.
  expect_true(wait_until(function () length(list.files(pool$marker_dir)) == 2L))
  queued <- submit(bquote(writeLines("ran", .(ran))), key = "k")
  expect_length(pool$queue, 1L)

  newer <- submit(quote("newer"), key = "k")
  expect_identical(error_of(queued)$status, 409L)

  expect_identical(pool_cancel_session(pool, 5L), 2L)
  for (j in busy) expect_identical(error_of(j)$status, 409L)

  expect_identical(value_of(newer), "newer")
  expect_true(pool_idle())
  expect_false(file.exists(ran))
})


test_that("a job's place in the queue can be read, and reading it changes nothing", {

  expect_identical(pool_place(pool, "s1 /api/plot"), list(state = "none"))

  # Two jobs fill the two workers; three more wait, in the order they came.
  busy  <- list(submit(sleep_30, session_id = 60L, key = "run"), submit(sleep_30, session_id = 60L))
  first <- submit(quote("first"),  session_id = 6L, key = "s1 /api/plot")
  mid   <- submit(quote("middle"), session_id = 6L)
  last  <- submit(quote("last"),   session_id = 6L, key = "s2 /api/plot")

  # A running job says how many cores it was granted.
  expect_identical(pool_place(pool, "run"), list(state = "running", cpus = 1L))
  expect_identical(pool_place(pool, "s1 /api/plot"), list(state = "queued", place = 1L, waiting = 3L))
  expect_identical(pool_place(pool, "s2 /api/plot"), list(state = "queued", place = 3L, waiting = 3L))
  expect_identical(pool_place(pool, "s3 /api/plot"), list(state = "none"))

  # Asking leaves the queue as it was.
  queue <- pool$queue
  for (i in 1:5) pool_place(pool, "s2 /api/plot")
  expect_identical(pool$queue, queue)
  expect_identical(pool$busy, 2L)

  # A job ahead goes: the ones behind move up.
  newer <- submit(quote("newer"), session_id = 6L, key = "s1 /api/plot")
  expect_identical(error_of(first)$status, 409L)
  expect_identical(pool_place(pool, "s2 /api/plot"), list(state = "queued", place = 2L, waiting = 3L))
  expect_identical(pool_place(pool, "s1 /api/plot"), list(state = "queued", place = 3L, waiting = 3L))

  # The workers come free: every waiting job runs, and is then forgotten.
  expect_identical(pool_cancel_session(pool, 60L), 2L)
  for (j in busy) expect_identical(error_of(j)$status, 409L)
  expect_identical(c(value_of(mid), value_of(last), value_of(newer)), c("middle", "last", "newer"))
  expect_true(pool_idle())
  expect_identical(pool_place(pool, "s2 /api/plot"), list(state = "none"))
})


test_that("all of a session's jobs can be cancelled at once", {

  mine   <- list(submit(sleep_30, session_id = 7L), submit(sleep_30, session_id = 7L), submit(sleep_30, session_id = 7L))
  theirs <- submit(quote("theirs"), session_id = 8L)

  expect_identical(pool_cancel_session(pool, 7L), 3L)

  for (j in mine) {
    err <- error_of(j)
    expect_identical(err$status, 409L)
    expect_match(conditionMessage(err), "cancelled")
  }

  expect_identical(value_of(theirs), "theirs")
  expect_identical(pool_cancel_session(pool, 7L), 0L)
  expect_true(pool_idle())
})


# Jobs that say when they begin, and end only once a gate is open: opened
# when every worker is free, a job that is still at it anywhere ends then,
# and is found out. No job can have ended before it was stopped, however long
# this process took to stop it.
local_gated <- function (env = parent.frame()) {
  dir  <- withr::local_tempdir(.local_envir = env)
  gate <- file.path(dir, "gate")
  list(
    expr  = function (i) bquote({
      file.create(.(file.path(dir, paste0("began-", i))))
      while (!file.exists(.(gate))) Sys.sleep(0.01)
      file.create(.(file.path(dir, paste0("ended-", i)))) }),
    began = function (i) file.exists(file.path(dir, paste0("began-", i))),
    open  = function () { file.create(gate); Sys.sleep(1) },
    ended = function () list.files(dir, pattern = "^ended") )
}

# Submit a gated job, stop it after `delay`, and return the pool's record of it.
submit_stopped <- function (pool, gated, i, delay = 0) {
  promise <- quiet(pool_submit(pool, "eval", list(expr = gated$expr(i)), session_id = 9L, time_limit = 60))
  j       <- pool$jobs[[as.character(pool$next_id)]]
  Sys.sleep(delay)
  expect_identical(pool_cancel_session(pool, 9L), 1L)
  expect_identical(error_of(promise)$status, 409L)
  j
}

free <- function (pool, ...) wait_until(function () pool$busy == 0L && length(pool$held) == 0L, ...)


test_that("of the worker and the pool, one claims a job, never both", {

  # Two processes go through the same claims as fast as they can, from
  # opposite ends of each block so that they meet in it.
  dir   <- withr::local_tempdir()
  ready <- file.path(dir, "ready")
  paths <- file.path(dir, 1:3000)
  blocks <- split(paths, rep(1:300, each = 10))
  theirs <- submit(bquote({
    file.create(.(ready))
    unlist(lapply(.(unname(blocks)), function (b) rev(vapply(rev(b), asNamespace("atima")$job_claim, NA)))) }))
  expect_true(wait_until(function () file.exists(ready)))
  ours   <- unlist(lapply(unname(blocks), function (b) vapply(b, job_claim, NA)))
  theirs <- value_of(theirs)
  expect_true(all(xor(ours, theirs)))

  # Once claimed, always; and there is none in a pool that is gone.
  expect_false(job_claim(paths[[1]]))
  expect_false(job_claim(file.path(dir, "gone", "1")))
  expect_silent(job_claim(paths[[1]]))
})


test_that("a job stopped as it is handed to a worker does no work there", {

  gated <- local_gated()
  jobs  <- list()
  for (i in 1:40) {
    jobs[[i]] <- submit_stopped(pool, gated, i, delay = sample(c(0, 0, 0.001, 0.002, 0.005), 1))
    if (i %% 2 == 0) expect_true(pool_idle())
  }
  gated$open()

  # A job the pool claimed never began; one the worker had claimed began, or
  # was about to, and was stopped at it.
  expect_identical(Filter(function (i) gated$began(i) && !isTRUE(jobs[[i]]$started), seq_along(jobs)), integer(0))
  expect_identical(gated$ended(), character(0))

  # Nothing is left of the hand-overs.
  expect_length(list.files(pool$claim_dir), 0L)
  expect_length(list.files(pool$marker_dir), 0L)

  # The worker's side: a job that is claimed already is not run, and leaves
  # no marker; one that is not is claimed, run, and leaves none either.
  dir <- withr::local_tempdir()
  at  <- function (x) file.path(dir, x)
  run <- function (claim) worker_run("eval", list(expr = bquote({ file.create(.(at("ran"))); readLines(.(at("marker"))) })), at("marker"), claim)
  expect_true(job_claim(at("claim")))
  expect_identical(run(at("claim"))$error$status, 409L)
  expect_identical(list.files(dir), "claim")
  expect_identical(run(at("other"))$value, as.character(Sys.getpid()))
  expect_setequal(list.files(dir), c("claim", "other", "ran"))
})


test_that("wherever a job is on its way to a worker when it is stopped, it does not begin, or it is ended", {

  # A worker that says which step it has come to and waits there while a
  # file holds it: every order of the two sides, not just the likely ones.
  dir  <- withr::local_tempdir()
  step <- function (step) {
    file.create(file.path(dir, paste0("at-", step)))
    while (file.exists(file.path(dir, paste0("hold-", step)))) Sys.sleep(0.01)
  }
  environment(step) <- list2env(list(dir = dir), parent = baseenv())
  held  <- local_test_pool(workers = 1L, time_limit = 60, grace = 0.5, step = step)
  hold  <- function (step) { unlink(list.files(dir, pattern = "^at-", full.names = TRUE)); file.create(file.path(dir, paste0("hold-", step))) }
  let   <- function (step) unlink(file.path(dir, paste0("hold-", step)))
  there <- function (step) wait_until(function () file.exists(file.path(dir, paste0("at-", step))))
  gated <- local_gated()
  put   <- function (i, ...) quiet(pool_submit(held, "eval", list(expr = gated$expr(i)), session_id = 9L, ...))
  last  <- function () held$jobs[[as.character(held$next_id)]]
  pid   <- function () { x <- await(quiet(pool_submit(held, "eval", list(expr = quote(Sys.getpid())))))$value$value; expect_true(free(held)); x }
  first <- pid()

  # Not claimed yet: the pool has it. The caller is told at once; the worker
  # is not given another job until it has come to this one and left it.
  for (s in c("received", "marked")) {
    hold(s)
    promise <- put(s)
    j       <- last()
    expect_true(there(s))
    pool_cancel_session(held, 9L)
    expect_false(j$started, info = s)
    expect_identical(error_of(promise)$status, 409L)
    expect_false(free(held, seconds = 1))       # past the grace period, too
    let(s)
    expect_true(free(held))
    expect_false(gated$began(s), info = s)
  }

  # The same for a job that ran out of time on its way.
  hold("marked")
  promise <- put("late", time_limit = 0.5)
  expect_true(there("marked"))
  expect_identical(error_of(promise)$status, 504L)
  let("marked")
  expect_true(free(held))
  expect_false(gated$began("late"))
  expect_identical(pid(), first)                # nor was it ended for any of it

  # Claimed, and its work not begun, begun, or done with: interrupted.
  for (s in c("claimed", "began", "worked")) {
    if (s != "began") hold(s)
    promise <- if (s == "worked") quiet(pool_submit(held, "eval", list(expr = 1), session_id = 9L)) else put(s)
    j       <- last()
    expect_true(if (s == "began") wait_until(function () gated$began(s)) else there(s))
    pool_cancel_session(held, 9L)
    expect_true(j$started, info = s)
    expect_identical(error_of(promise)$status, 409L)
    expect_true(free(held))
    let(s)
  }
  expect_false(gated$began("claimed"))

  # No word of it reaches the worker (mirai drops a cancellation that comes
  # too early): the pool ends the process, and counts on no answer.
  before <- pid()
  local({
    local_mocked_bindings(stop_mirai = function (x) FALSE, .package = "mirai")
    promise <- put("unheard")
    j       <- last()
    expect_true(wait_until(function () gated$began("unheard")))
    pool_cancel_session(held, 9L)
    expect_true(j$started)
    expect_identical(error_of(promise)$status, 409L)
    expect_true(free(held))
  })
  expect_false(identical(pid(), before))

  # Nor does a job begin in a pool that is stopped while it is on its way.
  hold("marked")
  promise <- put("shutdown")
  expect_true(there("marked"))
  pool_stop(held)
  expect_identical(error_of(promise)$status, 503L)
  let("marked")
  gated$open()
  expect_false(gated$began("shutdown"))
  expect_identical(gated$ended(), character(0))
})


test_that("jobs stopped at random moments, with every step of the way slowed at random, never do what was stopped", {

  pause <- function (step) Sys.sleep(sample(c(0, 0, 0.001, 0.003, 0.01, 0.03), 1L))
  environment(pause) <- baseenv()
  storm <- local_test_pool(workers = 2L, time_limit = 60, grace = 2, step = pause)
  local_mocked_bindings(job_step = pause)
  gated <- local_gated()

  jobs <- list()
  for (i in 1:150) {
    jobs[[i]] <- submit_stopped(storm, gated, i, delay = sample(c(0, 0, 0.002, 0.005, 0.01, 0.02, 0.05), 1))
    if (i %% 5 == 0) expect_true(free(storm))
  }
  expect_true(free(storm))
  gated$open()

  # (One stopped while it was still queued has no worker to have started it.)
  started <- vapply(jobs, function (j) isTRUE(j$started), NA)
  began   <- vapply(seq_along(jobs), gated$began, NA)
  expect_identical(which(began & !started), integer(0))
  expect_identical(gated$ended(), character(0))
  # How many had started when they were stopped is the machine's business: on
  # a slow runner none may have, on a fast one all. Both outcomes of every
  # step are forced in the test above, so nothing is asserted about it here.
  expect_length(list.files(storm$claim_dir), 0L)

  # The pool still has its two workers, and both do what they are given.
  expect_identical(pool_connections(storm), 2L)
  both <- lapply(1:4, function (i) quiet(pool_submit(storm, "eval", list(expr = quote({ Sys.sleep(0.3); Sys.getpid() })))))
  expect_length(unique(vapply(both, value_of, 1L)), 2L)
})


test_that("a full queue turns new jobs away", {

  jobs <- lapply(1:5, function (i) submit(sleep_30, session_id = 9L))
  expect_identical(pool$busy, 2L)
  expect_length(pool$queue, 3L)

  err <- error_of(submit(quote("one too many")))
  expect_identical(err$status, 503L)

  pool_cancel_session(pool, 9L)
  for (j in jobs) expect_identical(error_of(j)$status, 409L)
  expect_true(pool_idle())
})


test_that("one user's jobs are capped, and other users are not held up by it", {

  pool$max_user <- 3
  withr::defer(pool$max_user <- Inf)

  # Two run and one waits: that is this user's three.
  mine <- lapply(1:3, function (i) submit(sleep_30, session_id = 11L, user_id = 1L))
  expect_identical(pool_user_jobs(pool, "1"), 3L)

  err <- error_of(submit(quote("one too many"), user_id = 1L))
  expect_s3_class(err, "atima_http_error")
  expect_identical(err$status, 429L)
  expect_match(conditionMessage(err), "wait for some of them to finish")

  # The same user, known by a number of another type, is still that user.
  expect_identical(error_of(submit(quote("still too many"), user_id = 1))$status, 429L)

  # Someone else still gets in the queue.
  theirs <- submit(quote("theirs"), user_id = 2L)
  expect_length(pool$queue, 2L)

  # A job that was told to stop no longer counts against its user, even
  # while its worker is still stopping.
  running <- Filter(function (j) identical(j$state, "running"), pool$jobs)
  pool_cancel(pool, running[[1]], http_condition(409L, "This request was cancelled."))
  expect_identical(pool_user_jobs(pool, "1"), 2L)

  again <- submit(quote("room again"), user_id = 1L)

  expect_identical(error_of(submit(quote("and full again"), user_id = 1L))$status, 429L)

  pool_cancel_session(pool, 11L)
  for (j in mine) expect_identical(error_of(j)$status, 409L)

  expect_identical(value_of(theirs), "theirs")
  expect_identical(value_of(again), "room again")
  expect_true(pool_idle())
  expect_identical(pool_user_jobs(pool, "1"), 0L)

  # Work that belongs to nobody is not counted.
  pool$max_user <- 1
  nobodys <- lapply(1:3, function (i) submit(quote("nobody's")))
  expect_identical(pool_user_jobs(pool, NULL), 0L)
  for (j in nobodys) expect_identical(value_of(j), "nobody's")
})


test_that("a job that runs past the time limit is stopped", {

  before  <- worker_pids()
  started <- Sys.time()

  err     <- error_of(submit(sleep_30, time_limit = pool$time_limit))
  elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))

  expect_s3_class(err, "atima_http_error")
  expect_identical(err$status, 504L)
  expect_match(conditionMessage(err), "longer than the 3 seconds allowed")
  expect_gte(elapsed, 2.5)
  expect_lt(elapsed, 6)

  # An interruptible job stops by itself: the same workers carry on.
  expect_true(pool_idle())
  expect_identical(value_of(submit(quote("after timeout"))), "after timeout")
  expect_identical(worker_pids(), before)
})


test_that("the time limit counts running time, not time spent in the queue", {

  withr::defer(pool$time_limit <- 3)
  pool$time_limit <- 60

  # Both workers are busy for eight seconds. A third job, allowed only six
  # seconds, waits longer than that for a worker and still succeeds, because
  # its own run is short.
  busy   <- lapply(1:2, function (i) submit(quote({ Sys.sleep(8); "done" })))
  queued <- quiet(pool_submit(pool, "eval", list(expr = quote("quick")), time_limit = 6))
  expect_length(pool$queue, 1L)

  started <- Sys.time()
  expect_identical(value_of(queued), "quick")
  expect_gte(as.numeric(difftime(Sys.time(), started, units = "secs")), 6.5)

  expect_identical(vapply(busy, value_of, ""), rep("done", 2))
  expect_true(pool_idle())
})


test_that("a job that ignores the interrupt has its worker ended and replaced", {

  log_file <- withr::local_tempfile()
  withr::local_options(atima.log = log_file)

  before <- worker_pids()

  stuck <- submit(deaf_30, key = "stuck")
  expect_true(wait_until(function () length(list.files(pool$marker_dir)) == 1L))
  stuck_pid <- as.integer(readLines(list.files(pool$marker_dir, full.names = TRUE))[[1]])

  newer <- submit(quote(Sys.getpid()), key = "stuck")
  expect_identical(error_of(stuck)$status, 409L)
  expect_false(identical(value_of(newer), stuck_pid))

  # After the grace period the stuck worker is gone and another has joined.
  expect_true(pool_idle())
  expect_true(wait_until(function () connections() == 2L))

  # (A worker that has only just connected may not answer the first roll
  # call, so ask until both do.)
  expect_true(wait_until(function () length(worker_pids()) == 2L))
  after <- worker_pids()
  expect_length(after, 2L)
  expect_false(stuck_pid %in% after)
  expect_identical(length(intersect(before, after)), 1L)

  events <- vapply(readLines(log_file), function (line) jsonlite::fromJSON(line)$event, "")
  expect_true("worker_killed" %in% events)

  # The same for a job that ignores its time limit.
  err <- error_of(submit(deaf_30, time_limit = pool$time_limit))
  expect_identical(err$status, 504L)
  expect_true(pool_idle())
  expect_true(wait_until(function () connections() == 2L))

  # (A new worker has to load the package before its first job, which can
  # take longer than this pool's limit.)
  withr::defer(pool$time_limit <- 3)
  pool$time_limit <- 60
  expect_identical(value_of(submit(quote("still serving"))), "still serving")
  expect_length(worker_pids(), 2L)
})


test_that("a worker that crashes is replaced, and its job fails cleanly", {

  log_file <- withr::local_tempfile()
  withr::local_options(atima.log = log_file)

  worker_dirs <- function () list.files(pool$worker_dir, pattern = "^Rtmp")
  before <- worker_pids()
  dirs   <- worker_dirs()

  err <- error_of(submit(quote(quit(save = "no"))))
  expect_s3_class(err, "atima_worker_error")
  expect_match(conditionMessage(err), "stopped unexpectedly")

  expect_true(pool_idle())
  expect_true(wait_until(function () connections() == 2L))

  # (A worker that has only just connected may not answer the first roll
  # call, so ask until both do.)
  expect_true(wait_until(function () length(worker_pids()) == 2L))
  after <- worker_pids()
  expect_length(after, 2L)
  expect_identical(length(setdiff(after, before)), 1L)

  # The new worker keeps its temporary files where the pool looks for them
  # when it stops, without having been asked: it has run no job yet.
  expect_length(setdiff(worker_dirs(), dirs), 1L)

  # Both workers, the new one included, do real work. (The new one has to
  # load the package first, which can take longer than this pool's limit.)
  withr::defer(pool$time_limit <- 3)
  pool$time_limit <- 60
  pids <- vapply(lapply(1:2, function (i) submit(quote({ Sys.sleep(0.5); loadNamespace("rbiom"); Sys.getpid() }))), value_of, 1L)
  expect_setequal(pids, after)

  events <- vapply(readLines(log_file), function (line) jsonlite::fromJSON(line)$event, "")
  expect_true("worker_lost" %in% events)
})


test_that("pool_call waits for a job, and stopping the pool ends everything", {

  expect_identical(pool_call(pool, "eval", list(expr = quote(1 + 1))), 2)

  # The server's own work is not held to the users' time limit (3 seconds
  # here), but it does have one.
  expect_identical(pool_call(pool, "eval", list(expr = quote({ Sys.sleep(4); "seeded" }))), "seeded")
  expect_error(pool_call(pool, "eval", list(expr = sleep_30), time_limit = 1), "longer than the 1 seconds allowed")
  expect_true(pool_idle())

  expect_error(pool_call(pool, "eval", list(expr = quote(stop("seed failed")))), "seed failed")
  expect_error(pool_call(pool, "eval", list(expr = quote(asNamespace("atima")$stop_user("Bad file.")))), "Bad file.", class = "atima_http_error")

  # Without a pool the job runs here, and this process's options survive.
  withr::local_options(rbiom.cache_dir = "untouched")
  expect_identical(pool_call(NULL, "eval", list(expr = quote(Sys.getpid()))), Sys.getpid())
  expect_identical(getOption("rbiom.cache_dir"), "untouched")

  # A second pool, stopped with work in hand.
  other   <- local_test_pool(workers = 1L)
  running <- quiet(pool_submit(other, "eval", list(expr = sleep_30)))
  queued  <- quiet(pool_submit(other, "eval", list(expr = sleep_30)))
  expect_true(wait_until(function () length(list.files(other$marker_dir)) == 1L))

  pool_stop(other)

  expect_identical(error_of(running)$status, 503L)
  expect_identical(error_of(queued)$status, 503L)
  expect_identical(error_of(pool_submit(other, "eval", list(expr = 1)))$status, 503L)
  expect_false(dir.exists(other$marker_dir))
  expect_false(dir.exists(other$claim_dir))
  expect_false(dir.exists(other$worker_dir))
  expect_identical(pool_stop(other), NULL)
})


test_that("a stopped pool leaves nothing behind, whatever became of its workers", {

  # What R and Rscript write for each worker is in the pool's directory, not
  # in the shared temporary one, and this process's own is as it was.
  tmpdir <- Sys.getenv("TMPDIR", unset = NA)
  other  <- local_test_pool(workers = 2L)
  expect_identical(Sys.getenv("TMPDIR", unset = NA), tmpdir)
  expect_gte(length(list.files(other$worker_dir, pattern = "^Rtmp")), 2L)

  # One worker lost, its replacement perhaps still starting; the other in a
  # job that ignores interrupts, which stopping ends rather than orphans.
  deaf <- quiet(pool_submit(other, "eval", list(expr = deaf_30)))
  expect_true(wait_until(function () length(list.files(other$marker_dir)) == 1L))
  pid  <- as.integer(readLines(list.files(other$marker_dir, full.names = TRUE)))[[1]]
  expect_s3_class(error_of(quiet(pool_submit(other, "eval", list(expr = quote(quit(save = "no")))))), "atima_worker_error")

  pool_stop(other)
  expect_identical(error_of(deaf)$status, 503L)
  expect_true(wait_until(function () !pid %in% ps::ps_pids()))
  expect_false(dir.exists(other$worker_dir))
})


test_that("a pool without a time limit lets a job run, and a shared pool says where there is none", {

  # No limit: a job longer than the other pool's 3 seconds finishes, and so
  # does the server's own work.
  free <- local_test_pool(workers = 1L, time_limit = Inf)
  done <- await(quiet(pool_submit(free, "eval", list(expr = quote({ Sys.sleep(4); "finished" })))), seconds = 60)
  expect_identical(job_value(done$value), "finished")
  expect_identical(pool_call(free, "eval", list(expr = quote(1 + 1))), 2)

  # A limit, with the note a shared server adds to the message.
  shared <- local_test_pool(workers = 1L, time_limit = 1, timeout_note = timeout_note_shared)
  late   <- await(quiet(pool_submit(shared, "eval", list(expr = quote(Sys.sleep(20))))), seconds = 60)
  expect_match(conditionMessage(late$error), "longer than the 1 seconds allowed")
  expect_match(conditionMessage(late$error), "no time limit when atima runs on your own computer")
})


# A process that a job starts and does not wait for: it says its id in
# `file`, and lives for a minute unless it is ended. `how`: a plain child; one
# in a session of its own whose parent is gone (what a process group would
# not reach); a fork of the worker; one that no longer has the worker's mark
# in its environment, or has nothing in it; one with neither and a session of
# its own, that is known only by its parent, which has the mark (`below`) or
# the worker's session (`beneath`).
stray <- function (file, how = "child") switch(how,
  child  = bquote(system(paste("sh -c 'echo $$ >", .(file), "; exec sleep 60' &"))),
  escape = bquote(system(paste("(setsid sh -c 'echo $$ >", .(file), "; exec sleep 60' >/dev/null 2>&1 &)"))),
  unmarked = bquote({ local({ was <- Sys.getenv("ATIMA_WORKER"); Sys.unsetenv(c("ATIMA_WORKER", was)); on.exit(do.call(Sys.setenv, stats::setNames(list(was, "YES"), c("ATIMA_WORKER", was))))
    system(paste("sh -c 'echo $$ >", .(file), "; exec sleep 60' &")) }) }),
  cleared = bquote(system(paste("env -i /bin/sh -c 'echo $$ >", .(file), "; exec sleep 60' &"))),
  below   = bquote(system(paste0("(setsid /bin/sh -c 'env -i setsid /bin/sh -c \"echo \\$\\$ > ", .(file), "; exec sleep 60\" & wait' >/dev/null 2>&1 &)"))),
  beneath = bquote(system(paste0("(env -i /bin/sh -c 'setsid /bin/sh -c \"echo \\$\\$ > ", .(file), "; exec sleep 60\" & wait' >/dev/null 2>&1 &)"))),
  fork   = bquote({ parallel::mcparallel({ writeLines(as.character(Sys.getpid()), .(file)); Sys.sleep(60) }, detached = TRUE); NULL }) )

stray_pid <- function (file) {
  expect_true(wait_until(function () file.exists(file) && length(readLines(file)) == 1L))
  as.integer(readLines(file))
}
is_gone <- function (pid) wait_until(seconds = 10, condition = function ()
  # (No handle: it went after the list was made.)
  !pid %in% ps::ps_pids() || tryCatch(identical(ps::ps_status(ps::ps_handle(pid)), "zombie"), error = function (e) TRUE))


# With what there is, if it is not.
expect_gone <- function (pid, how) {
  gone <- is_gone(pid)
  expect_true(gone, info = if (gone) how else paste(c(how, pid, tryCatch(system("ps -eo pid,ppid,sid,pgid,stat,etimes,args", intern = TRUE), error = function (e) "")), collapse = "\n"))
}


test_that("what a job started is ended with it: done, stopped, out of time, or its worker lost", {

  skip_on_os("windows")
  dir   <- withr::local_tempdir()
  other <- local_test_pool(workers = 1L, time_limit = 60)
  go    <- function (expr, ...) quiet(pool_submit(other, "eval", list(expr = expr), ...))
  # (Without the mark, a process is still the worker's by its session or its parent.)
  hows  <- c("child", "fork", if (nzchar(Sys.which("setsid"))) c("escape", "unmarked", "cleared", "below", "beneath"))

  for (how in hows) {

    file <- function (what) file.path(dir, paste(what, how, sep = "-"))

    # A job that is done.
    value_of(go(bquote({ .(stray(file("done"), how)); while (!file.exists(.(file("done")))) Sys.sleep(0.05); "done" })))
    expect_true(is_gone(stray_pid(file("done"))), info = how)

    # One that is stopped, and hears it.
    job <- go(bquote({ .(stray(file("stopped"), how)); Sys.sleep(30) }), key = "k")
    pid <- stray_pid(file("stopped"))
    expect_false(is.na(pid))
    go(quote("next"), key = "k")
    expect_identical(error_of(job)$status, 409L)
    expect_gone(pid, how)

    # One that does not hear it, and has its worker ended.
    job <- go(bquote({ .(stray(file("deaf"), how)); .(deaf_30) }), key = "k")
    pid <- stray_pid(file("deaf"))
    go(quote("next"), key = "k")
    expect_identical(error_of(job)$status, 409L)
    expect_gone(pid, how)

    # One out of time.
    job <- go(bquote({ .(stray(file("late"), how)); .(deaf_30) }), time_limit = 2)
    pid <- stray_pid(file("late"))
    expect_identical(error_of(job)$status, 504L)
    expect_gone(pid, how)
    expect_true(wait_until(function () other$busy == 0L))

    # One whose worker dies.
    job <- go(bquote({ .(stray(file("lost"), how)); while (!file.exists(.(file("lost")))) Sys.sleep(0.05); tools::pskill(Sys.getpid(), 9L); Sys.sleep(5) }), time_limit = 30)
    pid <- stray_pid(file("lost"))
    # (Also when a fork of it holds the worker's connection open.)
    expect_match(class(error_of(job))[[1]], "atima_worker_error", info = how)
    expect_gone(pid, how)
    expect_true(wait_until(function () other$busy == 0L))
  }

  # And the server's end, with a job in hand.
  last <- go(bquote({ .(stray(file.path(dir, "last"), "child")); .(deaf_30) }))
  pid  <- stray_pid(file.path(dir, "last"))
  pool_stop(other)
  expect_identical(error_of(last)$status, 503L)
  expect_true(is_gone(pid))

  # Only a worker's own: another's mark, or none, ends nothing.
  expect_identical(worker_end_tree(NULL), 0L)
  expect_identical(worker_end_tree(NA_character_), 0L)
  expect_identical(worker_end_tree("PATH"), 0L)
  expect_identical(worker_end_tree("PS0000000000_0"), 0L)
  expect_identical(worker_end_tree("PS0000000000_0", 2^22 + 1L, TRUE), 0L)
})


test_that("a worker has none of the server's settings in its environment", {

  withr::local_envvar(
    ATIMA_SMTP_PASSWORD = "the mail password", ATIMA_DATA_DIR = "/var/lib/atima", GITHUB_PAT = "a token", AWS_SECRET_ACCESS_KEY = "a key",
    DATABASE_URL = "postgres://", HTTPS_PROXY = Sys.getenv("HTTPS_PROXY", "http://user:pw@proxy"), OMP_NUM_THREADS = "2", LC_TIME = "C" )
  before <- Sys.getenv()
  other  <- local_test_pool(workers = 1L)

  # The server's own is as it was.
  expect_identical(Sys.getenv(), before)

  seen <- value_of(quiet(pool_submit(other, "eval", list(expr = quote(as.list(Sys.getenv()))))))
  expect_length(intersect(names(seen), c("ATIMA_SMTP_PASSWORD", "ATIMA_DATA_DIR", "GITHUB_PAT", "AWS_SECRET_ACCESS_KEY", "DATABASE_URL", "HTTPS_PROXY")), 0L)
  expect_identical(unname(unlist(seen[c("OMP_NUM_THREADS", "LC_TIME")])), c("2", "C"))
  expect_true(all(c("PATH", "TMPDIR", "ATIMA_WORKER") %in% names(seen)))
  # By name, not by how one begins.
  expect_identical(worker_env_kept(c("R_LIBS", "R_SMTP_PASSWORD", "R_", "LC_ALL", "LC_SECRET", "XDG_TOKEN", "LD_PRELOAD", "TESTTHAT_KEY", "PS", "PSAA_1", "PS_TOKEN", "Path")),
                   c(TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE, TRUE))
  expect_length(Filter(function (n) !worker_env_kept(n), names(seen)), 0L)
  expect_false(any(grepl("the mail password", unlist(seen), fixed = TRUE)))

  # Nor in what the system keeps of the environment it was started with.
  if (file.exists("/proc/self/environ")) {
    first <- value_of(quiet(pool_submit(other, "eval", list(expr = quote(readBin("/proc/self/environ", "raw", 1e6))))))
    expect_length(grepRaw("the mail password", first, fixed = TRUE), 0L)
  }

  # What R reads from a file as it starts goes too.
  value_of(quiet(pool_submit(other, "eval", list(expr = quote({ Sys.setenv(ATIMA_SMTP_PASSWORD = "from .Renviron"); asNamespace("atima")$worker_env_clean() })))))
  expect_identical(value_of(quiet(pool_submit(other, "eval", list(expr = quote(Sys.getenv("ATIMA_SMTP_PASSWORD")))))), "")

  # A replacement is started the same way.
  expect_s3_class(error_of(quiet(pool_submit(other, "eval", list(expr = quote(quit(save = "no")))))), "atima_worker_error")
  expect_identical(value_of(quiet(pool_submit(other, "eval", list(expr = quote(Sys.getenv("ATIMA_SMTP_PASSWORD"))), time_limit = 60))), "")
})


test_that("no job lets h5lite open what a file names, whatever the server's settings say", {

  # What R runs as a worker starts.
  profile <- withr::local_tempfile(lines = "options(h5lite.external = TRUE, h5lite.plugins = TRUE, atima.test_profile = 'read')")
  withr::local_envvar(R_PROFILE_USER = profile, HDF5_PLUGIN_PATH = "/plugins", HDF5_DRIVER = "sec2", HDF5_VOL_CONNECTOR = "x")
  other <- local_test_pool(workers = 1L)
  ask   <- function (expr) value_of(quiet(pool_submit(other, "eval", list(expr = expr), time_limit = 60)))

  expect_identical(ask(quote(getOption("atima.test_profile"))), "read")
  seen <- quote(list(getOption("h5lite.external"), getOption("h5lite.plugins"), names(Sys.getenv())))
  now  <- ask(seen)
  expect_identical(now[1:2], list(FALSE, FALSE))
  expect_length(grep("^HDF5_", now[[3]]), 0L)

  # Nor what a job before it did.
  ask(quote({ options(h5lite.external = TRUE, h5lite.plugins = TRUE); 1 }))
  expect_identical(ask(seen)[1:2], list(FALSE, FALSE))
})


# A marker file is written by a worker, and a job could write it again.
test_that("the pool ends the workers it launched, whatever a marker file says", {

  skip_on_os("windows")
  log     <- local_log()
  other   <- local_test_pool(workers = 2L, time_limit = 60)
  expect_length(other$slots, 2L)
  pid_of  <- function () vapply(other$slots, function (w) w$pid, 1L)
  pids    <- pid_of()
  expect_false(anyNA(pids))
  expect_false(Sys.getpid() %in% pids)
  expect_length(Filter(function (e) e$event == "worker_tree_unsupported", log()), 0L)

  # Somebody else's processes: a plain one, and one with the mark of a worker.
  decoys <- lapply(1:3, function (i) { f <- withr::local_tempfile(.local_envir = parent.frame(2)); system(paste("sh -c 'echo $$ >", f, "; exec sleep 60' &")); stray_pid(f) })
  withr::defer(tools::pskill(unlist(decoys), 9L))
  alive  <- function (pid) isTRUE(tryCatch(ps::ps_is_running(ps::ps_handle(as.integer(pid))), error = function (e) FALSE))

  forged <- list(
    late  = list(wait = 1, lines = as.character(decoys[[1]])),                                # once the pool has seen whose it is
    early = list(wait = 0, lines = as.character(decoys[[2]])),                                # at once
    mark  = list(wait = 0, lines = c(as.character(decoys[[3]]), "PSAAAAAAAAAAAAAAAA_1")),      # a mark that is not the pool's
    self  = list(wait = 0, lines = c(as.character(Sys.getpid()), "")),                        # the server's own process
    empty = list(wait = 0, lines = character(0)) )
  for (name in names(forged)) {
    x    <- forged[[name]]
    said <- withr::local_tempfile()
    job  <- quiet(pool_submit(other, "eval", list(expr = bquote({
      f <- list.files(.(other$marker_dir), full.names = TRUE)[[1]]
      Sys.sleep(.(x$wait))
      writeLines(.(x$lines), f)
      writeLines(as.character(Sys.getpid()), .(said))
      .(deaf_30) })), time_limit = 3))
    real <- stray_pid(said)
    expect_true(real %in% pid_of(), info = name)
    expect_identical(error_of(job)$status, 504L)
    expect_true(is_gone(real), info = name)
    expect_true(all(vapply(decoys, alive, NA)), info = name)
    expect_true(wait_until(function () other$busy == 0L), info = name)
    # As many workers as before, and they work.
    expect_true(wait_until(function () pool_connections(other) == 2L), info = name)
    expect_identical(value_of(quiet(pool_submit(other, "eval", list(expr = quote("works")))), seconds = 60), "works")
  }

  # Another worker, busy with a job of its own, is not ended for this one.
  said  <- withr::local_tempfile()
  good  <- quiet(pool_submit(other, "eval", list(expr = bquote({ writeLines(as.character(Sys.getpid()), .(said)); Sys.sleep(8); "mine" }))))
  busy  <- stray_pid(said)
  expect_identical(other$held[[1]]$worker$pid, busy)
  mark  <- other$held[[1]]$worker$mark
  liar  <- quiet(pool_submit(other, "eval", list(expr = bquote({
    for (f in list.files(.(other$marker_dir), full.names = TRUE)) if (readLines(f, n = 1L) == Sys.getpid()) writeLines(c(.(as.character(busy)), .(mark)), f)
    .(deaf_30) })), time_limit = 2))
  expect_identical(error_of(liar)$status, 504L)
  expect_identical(value_of(good, seconds = 60), "mine")
  expect_true(alive(busy))

  # Nor when a job writes the busy worker's mark over every marker at once,
  # its own and the other's, or removes them. The one that ends is its own.
  for (how in c("over", "gone")) {
    # (Both workers there, and with atima loaded: the liar has 2 seconds.)
    expect_true(wait_until(function () other$busy == 0L && pool_connections(other) == 2L, seconds = 60), info = how)
    for (job in lapply(1:2, function (i) quiet(pool_submit(other, "eval", list(expr = quote({ Sys.sleep(1); "here" })))))) expect_identical(value_of(job, seconds = 60), "here")
    said  <- withr::local_tempfile()
    hers  <- withr::local_tempfile()
    good  <- quiet(pool_submit(other, "eval", list(expr = bquote({ writeLines(as.character(Sys.getpid()), .(said)); Sys.sleep(8); "mine" }))))
    busy  <- stray_pid(said)
    mark  <- other$held[[1]]$worker$mark
    liar  <- quiet(pool_submit(other, "eval", list(expr = bquote({
      files <- list.files(.(other$marker_dir), full.names = TRUE)
      if (.(how) == "over") for (f in files) writeLines(c(.(as.character(busy)), .(mark)), f) else unlink(files)
      writeLines(as.character(Sys.getpid()), .(hers))
      .(deaf_30) })), time_limit = 2))
    false <- stray_pid(hers)
    expect_identical(error_of(liar)$status, 504L)
    expect_true(is_gone(false), info = how)
    expect_identical(value_of(good, seconds = 60), "mine")
    expect_true(alive(busy), info = how)
  }

  # Its own process is never one to end, by whatever name.
  expect_identical(as.integer(procs_end(Sys.getpid())), 0L)
})


test_that("nobody waits for a worker that is not coming, or that nobody can end", {

  log   <- local_log()
  other <- local_test_pool(workers = 1L, time_limit = Inf, grace = 1)
  w     <- other$slots[[1]]
  go    <- function (expr) quiet(pool_submit(other, "eval", list(expr = expr)))
  said  <- function (event) length(Filter(function (e) e$event == event, log()))

  # It died with no job, and the next job has another started.
  first <- w$pid
  tools::pskill(first, 9L)
  expect_true(is_gone(first))
  expect_identical(value_of(go(quote("works")), seconds = 60), "works")
  expect_false(w$pid == first)

  # It dies as a job is on its way to it, with no time limit.
  local({
    local_mocked_bindings(pool_slot = function (pool) { tools::pskill(w$pid, 9L); is_gone(w$pid); w })
    job <- go(quote("never"))
    expect_s3_class(error_of(job, seconds = 60), "atima_worker_error")
  })
  expect_identical(value_of(go(quote("works")), seconds = 60), "works")

  # None can be started: the job is told so when the time for it is over.
  local({
    local_mocked_bindings(worker_patience = 3)
    local_mocked_bindings(worker_launch = function (pool, w) { w$mark <- "PSNONE_1"; w$since <- Sys.time(); invisible(NULL) })
    tools::pskill(w$pid, 9L)
    expect_true(is_gone(w$pid))
    expect_s3_class(error_of(go(quote("never")), seconds = 60), "atima_worker_error")
    expect_true(wait_until(function () said("worker_not_started") > 0L))
    expect_true(wait_until(function () other$busy == 0L))
  })
  worker_replace(other, w)
  expect_identical(value_of(go(quote("works")), seconds = 60), "works")

  # The system does not say which process it is, or lets nobody end it: the job
  # is over for who asked, the log has it, and another worker takes the place.
  skip_on_os("windows")
  expect_true(wait_until(function () worker_known(w)))
  real <- w$pid
  withr::defer(tools::pskill(real, 9L))
  w$handle <- NULL; w$pid <- NA_integer_
  local({
    local_mocked_bindings(worker_started = function (...) integer(0))
    job <- quiet(pool_submit(other, "eval", list(expr = deaf_30), time_limit = 1))
    expect_identical(error_of(job, seconds = 60)$status, 504L)
    expect_true(wait_until(function () other$busy == 0L))
  })
  expect_identical(said("worker_not_ended"), 1L)
  expect_identical(value_of(go(quote("works")), seconds = 60), "works")

  # A new worker is started at once, not when something runs that was put off
  # for later: who waits for its answer lets nothing run. (Asking all workers
  # after one was ended waited for ever.)
  worker_replace(other, w)
  expect_identical(unlist(pool_everywhere(other, quote("here"), seconds = 60)), "here")

  # One that does not answer when all are asked.
  expect_identical(as.integer(pool_everywhere(other, quote(Sys.sleep(5)), seconds = 0.5)[[1]]), 5L)
})


test_that("a pool whose directories were deleted makes them again", {

  log   <- local_log()
  other <- local_test_pool(workers = 2L, time_limit = 60, grace = 1)
  go    <- function (expr, ...) quiet(pool_submit(other, "eval", list(expr = expr), ...))
  dirs  <- c(other$marker_dir, other$claim_dir)
  said  <- withr::local_tempfile()

  # One job is running, and another deletes them.
  slow  <- go(bquote({ writeLines("here", .(said)); .(deaf_30) }), key = "slow")
  expect_true(wait_until(function () file.exists(said)))
  gone  <- go(bquote({ unlink(.(dirs), recursive = TRUE); "deleted" }))
  expect_identical(value_of(gone, seconds = 60), "deleted")
  expect_false(any(dir.exists(dirs)))

  for (i in 1:2) expect_identical(value_of(go(quote("works")), seconds = 60), "works")
  expect_true(all(dir.exists(dirs)))
  expect_length(Filter(function (e) e$event == "pool_dirs_missing", log()), 1L)

  # The one that was running can still be stopped, and gives its worker back.
  expect_identical(value_of(go(quote("next"), key = "slow"), seconds = 60), "next")
  expect_identical(error_of(slow)$status, 409L)
  expect_true(wait_until(function () other$busy == 0L))
  expect_true(wait_until(function () pool_connections(other) == 2L))
  for (job in lapply(1:2, function (i) go(quote({ Sys.sleep(1); "works" })))) expect_identical(value_of(job, seconds = 60), "works")
})


test_that("what the system does not say of a process is not taken for an answer", {

  h     <- ps::ps_handle()
  wrong <- function (class) function (...) stop(structure(class = c(class, "ps_error", "error", "condition"), list(message = class, call = NULL)))
  with_ps <- function (code, running = TRUE, status = "sleeping") {
    fun <- function (x) if (is.function(x)) x else function (...) x
    local_mocked_bindings(ps_is_running = fun(running), ps_status = fun(status), .package = "ps")
    code
  }

  # Is it gone?
  expect_false(with_ps(proc_gone(h)))
  expect_false(with_ps(proc_gone(h), status = "running"))
  for (state in c("zombie", "dead")) expect_true(with_ps(proc_gone(h), status = state))
  for (state in list(NA, NA_character_, "zombie", character(0), wrong("access_denied"))) expect_true(with_ps(proc_gone(h), running = FALSE, status = state))
  for (state in list(NA, NA_character_, character(0), NULL, wrong("access_denied"))) expect_identical(with_ps(proc_gone(h), status = state), NA)
  expect_true(with_ps(proc_gone(h), status = wrong("no_such_process")))
  expect_true(with_ps(proc_gone(h), status = wrong("zombie_process")))
  expect_true(with_ps(proc_gone(h), running = wrong("no_such_process")))
  for (runs in list(NA, logical(0), wrong("access_denied"))) {
    expect_identical(with_ps(proc_gone(h), running = runs), NA)
    expect_true(with_ps(proc_gone(h), running = runs, status = "zombie"))
  }

  # Is the worker? When the system does not say, if it is not connected.
  w <- list2env(list(profile = "atima-none", mark = "PSAA_1", asked = NULL, since = Sys.time(), handle = h, pid = 1L, session = FALSE, job = NULL))
  dead <- function (connected, ...) { local_mocked_bindings(worker_connected = function (w) connected); with_ps(worker_dead(w), ...) }
  expect_false(dead(1L, status = NA_character_))
  expect_true(dead(0L, status = NA_character_))
  expect_false(dead(0L))
  expect_true(dead(1L, running = FALSE, status = NA_character_))
  expect_false(dead(1L, running = NA))
  expect_true(dead(0L, running = wrong("access_denied")))
  w$since <- Sys.time() - 2 * worker_patience
  expect_true(dead(0L))
  expect_false(dead(1L))

  # How many are connected is a number, whatever mirai says.
  expect_identical(worker_connected(w), 0L)
  for (n in list(NA, NULL, integer(0), 3)) {
    local_mocked_bindings(status = function (...) list(connections = n), .package = "mirai")
    expect_identical(worker_connected(w), if (identical(n, 3)) 3L else 0L)
  }

  # A worker that did not say its id: mirai's error is a number, but not that.
  for (said in list(structure(19L, class = "errorValue"), NA_integer_, NULL, "12", 1:2, Sys.getpid())) {
    w$handle <- NULL; w$pid <- NA_integer_; w$asked <- list(data = said)
    local_mocked_bindings(unresolved = function (...) FALSE, .package = "mirai")
    expect_false(worker_known(w))
    expect_identical(w$pid, NA_integer_)
  }

  # What is ended: not what has no id, nor what has stopped; what may be running
  # is sent the signal, and that it is gone is no failure.
  sent <- 0L
  ends <- function (pid = 5L, send = function (...) sent <<- sent + 1L, ...) {
    sent <<- 0L
    local_mocked_bindings(ps_pid = function (...) pid, ps_send_signal = send, ps_kill = send, .package = "ps")
    out <- with_ps(procs_end(list(h)), ...)
    c(as.integer(out), sent, length(attr(out, "failed")))
  }
  expect_identical(ends(), c(1L, 1L, 0L))
  expect_identical(ends(running = NA), c(1L, 1L, 0L))
  expect_identical(ends(running = FALSE), c(0L, 0L, 0L))
  expect_identical(ends(pid = NA_integer_), c(0L, 0L, 0L))
  expect_identical(ends(pid = Sys.getpid()), c(0L, 0L, 0L))
  expect_identical(ends(running = NA, send = wrong("no_such_process")), c(0L, 0L, 0L))
  expect_identical(ends(send = wrong("access_denied")), c(0L, 0L, 1L))

  # Without Linux's /proc: the processes with the mark and their children, and
  # none whose id is not known.
  local({
    local_mocked_bindings(proc_table = function () NULL)
    local_mocked_bindings(ps_find_tree = function (...) list(11L, NA_integer_), ps_pid = function (p) p, ps_handle = function (p, ...) p,
                          ps_children = function (p, ...) if (identical(p, 7L)) list(8L, NA_integer_) else if (identical(p, 11L)) list(12L) else stop("gone"), .package = "ps")
    expect_setequal(worker_started("PSAA_1", 7L), c(8L, 11L, 12L))
    expect_setequal(worker_started("PSAA_1", NA_integer_), c(11L, 12L))
  })
})


test_that("a pool works where there is no /proc and no setsid", {

  # As on a Mac: the workers are launched as mirai does it, lead no session, and
  # what they start is found by its mark and its parents.
  skip_on_os("windows")
  # (In this process. A worker here still ends what it started as on Linux.)
  local_mocked_bindings(proc_table = function () NULL, setsid_path = function () "")
  log   <- local_log()
  other <- local_test_pool(workers = 1L, time_limit = 60, grace = 1)
  dir   <- withr::local_tempdir()
  w     <- other$slots[[1]]
  expect_false(w$session)
  expect_length(Filter(function (e) e$event == "worker_tree_unsupported", log()), 0L)
  go    <- function (expr, ...) quiet(pool_submit(other, "eval", list(expr = expr), ...))
  for (how in c("child", "fork")) {
    late <- go(bquote({ .(stray(file.path(dir, paste0("late", how)), how)); .(deaf_30) }), time_limit = 2)
    pid  <- stray_pid(file.path(dir, paste0("late", how)))
    expect_identical(error_of(late)$status, 504L)
    expect_gone(pid, how)
    lost <- go(bquote({ .(stray(file.path(dir, paste0("lost", how)), how)); Sys.sleep(0.5); tools::pskill(Sys.getpid(), 9L); Sys.sleep(5) }))
    pid  <- stray_pid(file.path(dir, paste0("lost", how)))
    expect_match(class(error_of(lost, seconds = 60))[[1]], "atima_worker_error", info = how)
    expect_gone(pid, how)
    expect_identical(value_of(go(quote("works")), seconds = 60), "works")
  }
})


test_that("a tree that cannot be ended is said in the log", {

  log   <- local_log()
  # Something else than that it is gone.
  local_mocked_bindings(worker_started = function (...) stop("the environment of a process cannot be read"))
  other <- new.env()
  expect_identical(worker_end(list2env(list(mark = "PSAA_1", handle = NULL, pid = NA_integer_, session = FALSE))), NA_integer_)
  said  <- Filter(function (e) e$event == "worker_tree_failed", log())
  expect_length(said, 1L)
  expect_match(said[[1]]$message, "cannot be read")

  # In a worker, which has no log: beside the job's marker, for the pool.
  marker <- withr::local_tempfile()
  worker_end_started("PSAA_1", marker)
  expect_match(readLines(paste0(marker, ".failed")), "cannot be read")
  j <- list(id = "1", marker = marker, claim = withr::local_tempfile())
  local_mocked_bindings(pool_dispatch = function (pool) NULL)
  jj <- list2env(j)
  other$held <- list(`1` = jj); other$busy <- 1L; other$peak_used <- 0L
  worker_released(other, jj)
  expect_length(Filter(function (e) e$event == "worker_tree_failed", log()), 2L)
  expect_false(file.exists(paste0(marker, ".failed")))
})
