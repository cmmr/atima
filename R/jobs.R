#______________________________________________________________________________
# Jobs and the worker pool.
#
# The main R process never reads a BIOM file or runs an analysis. A handler for a `compute` route
# returns a `job()`: the name of a function in `R/worker.R`, its arguments,
# and a `finish` function. The router commits the handler's database work,
# hands the job to the pool, and answers the request with a promise. When
# the job is done, `finish` runs in the main process, in a new transaction,
# and builds the response.
#
# The pool is a set of persistent `mirai` daemons, each with a compute profile
# of its own (`pool$slots`), so that the pool says which worker gets a job and
# need not be told. The main process keeps its own queue and only hands over a
# job when a worker is free, so that a job's time limit measures running time, a
# queued job can be dropped without ever starting, and the queue has a
# length limit.
#
# The pool also keeps to a budget of CPU cores (`pool$cores`), which covers
# the web server's own process as well as the workers. A job says how many
# cores it could use (`cpus`: `Inf` if it runs mieco functions, which take
# `cpus`, else 1) and the pool tells the worker how many it may use
# when the job starts (`pool_grant()`). Those cores are reserved for the
# job until its worker is free again: the pool counts what it has handed
# out and does not measure what a job uses. A mieco function that takes
# `cpus` is expected to keep that many cores busy for the whole call, and
# to start no threads beyond them.
#
# Whether a job starts is settled once, by a claim. Each job that is handed
# to a worker has the path of a directory that does not exist yet
# (`j$claim`); making a directory either succeeds or finds it there, as one
# act of the file system, so of two processes that try, one wins. The worker
# tries just before it does the job's work, the pool when it stops the job
# (`job_stop()`). The invariant:
#
#  * A worker does a job's work only after it has claimed the job, and a
#    claim is never given back while the job could still reach a worker. So a
#    job the pool has claimed never starts, however late the worker comes to
#    it, and whatever becomes of any message between the two.
#  * A job the worker has claimed has started, and has a marker file with the
#    worker's process id from before the claim until its work is over. So the
#    pool, having lost the claim, knows that the job runs or has run, which
#    process runs it, and when it is over.
#  * The worker of a stopped job is given another only when it answered (it
#    found the job claimed), when the marker is gone, or when the process was
#    ended.
#
# Stopping a job (because it was superseded, cancelled or ran out of time)
# is therefore one of two things. If the pool wins the claim there is nothing
# to stop. If not, the job is interrupted; compiled code may ignore that, and
# mirai promises no more than to try, so if the marker is still there after a
# grace period, that worker process is ended and a new one is started in its
# place. Nothing here depends on mirai saying that a job was cancelled: it
# drops a cancellation that comes before the task has reached its dispatcher,
# and a worker drops one that comes before it starts to evaluate the task.
#
# A job takes with it what it started (`worker_started()`). Each worker is
# launched with an environment variable of its own (`worker_launch()`), its
# mark, which the processes that it starts have too; on Linux it also leads a
# session of its own, and the processes it is the ancestor of are known. What
# is found in any of these ways when a job's work is over is ended by the
# worker (`worker_run()`), and with a worker that is ended or lost, by the
# pool. A process that has left all three, with an environment that was cleared
# and a session of its own and no parent left, is not found: only a cgroup or
# a container for each worker would hold it. (A parent that was itself found
# in one of these ways is enough.)
#
# The pool ends processes that it launched itself, and no others. It knows each
# worker by the process id that it gave when it was launched, before it had a
# job (`worker_known()`), and gave the job to that worker itself. A job's
# marker file says that it is running, by being there. A worker writes it, so
# nothing in it is read, and that it is gone is not believed on its own.
#______________________________________________________________________________


#______________________________________________________________________________
#' Describe work for a worker process, and what to do with its result.
#'
#' @param fn      The name of a `work_*()` function.
#' @param args    Its arguments: a context, paths and validated values.
#'                Nothing that needs the database.
#' @param finish  A function of the job's result that returns the handler's
#'                response. It runs in the main process inside a database
#'                transaction, after the router has reloaded the session.
#' @param failed  A function of the error a failed job ended with (a 400
#'                from the worker, a time-out, a full queue, a crash) that
#'                returns the response to send instead. Without one the
#'                router answers as it does for any error. For callers that
#'                report errors in a form of their own (`R/mcp.R`).
#' @param cpus    The most CPU cores the work can use: 1, or `Inf` for as
#'                many as there are (a page run, whose mieco functions take
#'                `cpus`). The pool tells the worker to use that many or
#'                fewer.
#' @param urgent  Go to the head of the queue? For work that is over in an
#'                instant and that somebody waits for, such as checking a
#'                password, so that it does not stand behind analyses.
#' @return An object of class `job`, for a handler to return.
#' @noRd
job <- function (fn, args = list(), finish = function (result) result, failed = NULL, cpus = 1L, urgent = FALSE) {
  stopifnot(is_scalar_character(fn), is.list(args), is.function(finish), is.null(failed) || is.function(failed))
  stopifnot(is.numeric(cpus), length(cpus) == 1, !is.na(cpus), cpus >= 1)
  structure(list(fn = fn, args = args, finish = finish, failed = failed, cpus = cpus, urgent = isTRUE(urgent)), class = "job")
}


#______________________________________________________________________________
#' Describe something a handler has to wait for that needs no worker, such
#' as an answer from another server, and what to do with it.
#'
#' The router treats it as it does a `job()`: it commits the handler's
#' database work, answers the request with a promise, and when the wait is
#' over runs `finish` in the main process, in a new transaction. Any route
#' may return one, whatever its lane.
#'
#' @param start   A function with no arguments that starts the waiting and
#'                returns a promise of its result.
#' @param finish  A function of that result that returns the handler's
#'                response.
#' @return An object of class `waiting`, for a handler to return.
#' @noRd
waiting <- function (start, finish) {
  stopifnot(is.function(start), is.function(finish))
  structure(list(start = start, finish = finish, failed = NULL), class = c("waiting", "job"))
}


#______________________________________________________________________________
#' The context every `work_*()` function takes as its first argument.
#'
#' `cpus` is the number of cores the job may use. It is 1 here; the pool
#' puts in what it grants when the job starts (`pool_dispatch()`). A job
#' that runs without a pool has one core.
#' @noRd
worker_ctx <- function (config) {
  list(
    files_dir  = file.path(config[['data_dir']], "files"),
    cache_dir  = file.path(config[['data_dir']], "cache"),
    cache_size = config[['cache_size']],
    cpus       = 1L )
}


#______________________________________________________________________________
#' Turn what `worker_run()` returned into a value or an error.
#' @noRd
job_value <- function (outcome) {

  error <- outcome[['error']]

  if (!is.null(error))
    stop(structure(
      class = c("atima_http_error", "error", "condition"),
      list(
        message = error[['message']],
        call    = NULL,
        status  = as.integer(error[['status']]),
        detail  = error[['detail']],
        code    = error[['code']] )))

  outcome[['value']]
}


#______________________________________________________________________________
# What a worker process is asked to evaluate. Kept as quoted code because it
# runs there, with `libs`, `init`, `fn`, `args`, `marker` and `claim` supplied by
# mirai. `libs` is the main process's library search path: a worker is a new
# R process and would not otherwise know of a library that was added after R
# started (by `.libPaths()`, renv and the like).
worker_load_expr <- quote({
  .libPaths(libs)
  if (is.function(init)) init()
  (get("worker_env_clean", envir = asNamespace("atima"), mode = "function"))()
  (get("check_h5lite", envir = asNamespace("atima"), mode = "function"))()
  is.environment(asNamespace("atima"))
})

worker_job_expr <- quote({
  .libPaths(libs)
  if (is.function(init)) init()
  (get("worker_run", envir = asNamespace("atima"), mode = "function"))(fn, args, marker, claim)
})


#______________________________________________________________________________
#' Start the worker pool.
#'
#' @param workers     Number of worker processes: the most jobs that run at
#'                    the same time.
#' @param cores       The budget: CPU cores the server may use, its own
#'                    process included.
#' @param server      Cores of the budget kept for the web server's process.
#' @param most        The largest part of the free cores that one job is
#'                    given when nothing else is waiting: 1 where the
#'                    computer has one user, 0.5 on a shared server, so
#'                    that the next job to arrive finds cores free.
#' @param time_limit  Longest a job may run, in seconds.
#' @param grace       Seconds an interrupted job gets to stop before its
#'                    process is ended.
#' @param max_queue   Most jobs that may wait for a worker.
#' @param max_user    Most jobs one user may have waiting or running at the
#'                    same time. `Inf` for no limit.
#' @param init        A function with no arguments to call in a worker before
#'                    each job, or `NULL`. Tests use it to load the package
#'                    from source.
#' @param profile     What the workers' mirai compute profiles are called,
#'                    each with its number after it.
#' @return The pool, an environment.
#' @noRd
pool_start <- function (
    workers, time_limit = 60, grace = 5, max_queue = 10L * workers,
    max_user = Inf, init = NULL, profile = "atima", timeout_note = NULL,
    cores = workers, server = 0L, most = 1 ) {

  stopifnot(workers >= 1, cores >= 1, server >= 0, cores > server, most > 0, most <= 1)
  stopifnot(time_limit > 0, grace >= 0, max_user >= 1)

  pool <- new.env(parent = emptyenv())

  pool$profile    <- profile
  pool$workers    <- as.integer(workers)
  pool$cores      <- as.integer(cores)
  pool$server     <- as.integer(server)
  pool$most       <- most
  pool$time_limit <- time_limit
  pool$timeout_note <- timeout_note
  pool$grace      <- grace
  pool$max_queue  <- as.integer(max_queue)
  pool$max_user   <- max_user
  pool$init       <- init
  pool$jobs       <- list()          # every queued or running job, by id
  pool$queue      <- character(0)    # ids waiting for a worker, oldest first
  pool$busy       <- 0L              # workers that may be running something
  pool$held       <- list()          # the jobs those workers have, by id
  pool$used       <- 0L              # cores reserved for those jobs: the sum of their grants
  pool$next_id    <- 0L
  # The most cores reserved and jobs waiting since usage monitoring last
  # looked (`usage_sample()`), which resets them.
  pool$peak_used  <- 0L
  pool$peak_queue <- 0L
  pool$stopped    <- FALSE
  pool$marker_dir <- tempfile("atima_jobs_")
  pool$claim_dir  <- tempfile("atima_claims_")
  pool$worker_dir <- tempfile("atima_workers_")   # the workers' temporary files
  # A place for each worker: its profile, the worker in it now
  # (`worker_launch()`), and the id of the job that it has, or `NULL`.
  pool$slots      <- lapply(seq_len(pool$workers), function (i)
    list2env(list(profile = paste0(profile, "-", i), mark = NULL, asked = NULL, since = Sys.time(), handle = NULL, pid = NA_integer_, session = FALSE, job = NULL)))

  dir.create(pool$marker_dir)
  dir.create(pool$claim_dir)
  dir.create(pool$worker_dir)

  for (w in pool$slots) {
    mirai::daemons(url = mirai::local_url(), dispatcher = TRUE, .compute = w$profile)
    worker_launch(pool, w)
  }
  patience <- Sys.time() + worker_patience
  while (pool_connections(pool) < pool$workers) {
    if (Sys.time() > patience) {
      pool_stop(pool)
      stop("The worker processes did not start.", call. = FALSE)
    }
    Sys.sleep(0.05)
  }
  # Load atima (and with it mieco and rbiom) in every worker now, so that the first request does
  # not pay for it, and so that a broken installation stops the server here.
  loaded <- pool_everywhere(pool, worker_load_expr, list(libs = .libPaths(), init = init))

  failed <- Filter(mirai::is_error_value, loaded)
  if (length(failed) > 0) {
    pool_stop(pool)
    stop("The worker processes could not load atima: ", as.character(failed[[1]]), call. = FALSE)
  }

  if (!all(vapply(pool$slots, worker_known, logical(1)))) log_event("warn", "worker_tree_unsupported",
    message = "The worker processes are not known to the system: what a job starts, and a worker that does not stop, may not be ended.")

  log_event("info", "pool_start", workers = pool$workers, cores = pool$cores, time_limit = time_limit)

  return (pool)
}


#' How many of the pool's workers are connected.
#' @noRd
pool_connections <- function (pool) {
  sum(vapply(pool$slots, worker_connected, 1L))
}


#' Evaluate an expression once in every worker, and wait for the answers, but
#' no longer than `seconds`.
#' @return A list of what each gave, or of mirai's error values (5, "Timed
#'         out", for one that did not answer).
#' @noRd
pool_everywhere <- function (pool, expr, args = list(), seconds = worker_patience) {
  # (In braces, so that it is a call: mirai takes a constant here for a name.)
  expr  <- call("{", expr)
  asked <- lapply(pool$slots, function (w) mirai::mirai(.expr = expr, .args = args, .timeout = seconds * 1000, .compute = w$profile))
  lapply(asked, function (m) mirai::collect_mirai(m))
}


#______________________________________________________________________________
#' Stop the pool: cancel every job and end the worker processes.
#' @noRd
pool_stop <- function (pool) {

  if (isTRUE(pool$stopped)) return (invisible(NULL))
  pool$stopped <- TRUE

  stopping <- http_condition(503L, "The server is shutting down.")

  # A job handed over and not started never does, nor does one that finds
  # the directory of the claims gone.
  for (j in pool$jobs) {
    if (!is.null(j$mirai) && !job_claim(j$claim)) try(silent = TRUE, mirai::stop_mirai(j$mirai))
    job_settle(pool, j, error = stopping)
  }

  pool$queue <- character(0)

  for (w in pool$slots) try(silent = TRUE, mirai::daemons(0, .compute = w$profile))
  # Give the workers a moment to exit, and end one whose job does not hear
  # it. Then remove what they left behind; Windows deletes no file that a
  # process still has open, so try until the last of them is gone.
  Sys.sleep(0.5)
  for (w in pool$slots) worker_end(w)

  deadline <- Sys.time() + 5
  repeat {
    unlink(pool$worker_dir, recursive = TRUE)
    if (!dir.exists(pool$worker_dir) || Sys.time() > deadline) break
    Sys.sleep(0.1)
  }
  unlink(c(pool$marker_dir, pool$claim_dir), recursive = TRUE)

  log_event("info", "pool_stop")

  invisible(NULL)
}


# Seconds the worker processes have to start in.
worker_patience <- 120


#______________________________________________________________________________
#' Start a worker process, with its own mark, its temporary files in the
#' pool's directory, and of the server's environment only what R needs; on
#' Linux as the leader of a session of its own, by `setsid` where it is there.
#'
#' The mark (`ATIMA_WORKER`, and a variable it names, which is what
#' `ps::ps_find_tree()` looks for) is how the processes that the worker
#' starts are told from others, and how the pool knows the worker.
#' @param w  The worker's place in the pool, an environment (`pool$slots`).
#' @noRd
worker_launch <- function (pool, w) {
  # As `ps::ps_mark_tree()` makes one, without using R's random numbers.
  mark   <- paste0("PS", toupper(paste(as.character(openssl::rand_bytes(8)), collapse = "")), "_", as.integer(Sys.time()))
  setsid <- setsid_path()
  with_worker_dir(pool, with_worker_env(mark, {
    if (nzchar(setsid)) mirai::launch_remote(1L, .compute = w$profile, remote = mirai::remote_config(
      command = setsid, args = ".", rscript = shQuote(file.path(R.home("bin"), "Rscript")) ))
    else mirai::launch_local(1L, .compute = w$profile)
  }))
  list2env(list(mark = mark, since = Sys.time(), handle = NULL, pid = NA_integer_, session = FALSE), envir = w)
  # The first thing that it is given to do.
  w$asked <- mirai::mirai(Sys.getpid(), .compute = w$profile)
  invisible(NULL)
}


#' The program that starts another as the leader of a session: `setsid`, on
#' Linux. `""` elsewhere: a Mac has no such program, and Windows no sessions, so
#' there mirai launches a worker as it does by itself, and what the worker
#' starts is found by its mark and its parents alone.
#' @noRd
setsid_path <- function () if (dir.exists("/proc/self")) unname(Sys.which("setsid")) else ""


#' Is the process of a worker known? The worker is asked for it as it is
#' launched (`worker_launch()`), before it has any job, so it is the worker
#' itself that answers. Kept in its place are `handle`, `pid`, and `session`,
#' whether it leads one. Nothing here waits.
#' @noRd
worker_known <- function (w) {
  if (!is.null(w$handle)) return (TRUE)
  if (is.null(w$asked) || mirai::unresolved(w$asked)) return (FALSE)
  pid     <- w$asked$data
  w$asked <- NULL
  # (Its number, and not one of mirai's errors, which are whole numbers too.)
  if (mirai::is_error_value(pid) || !is.integer(pid) || length(pid) != 1 || is.na(pid) || pid == Sys.getpid()) return (FALSE)
  w$pid     <- pid
  w$handle  <- tryCatch(ps::ps_handle(pid), error = function (e) NULL)
  t <- proc_table()
  w$session <- isTRUE(t[["session"]][match(pid, t[["pid"]])] == pid)
  !is.null(w$handle)
}


#' Is a process gone: ended, or a "zombie", for whose end its parent has not
#' asked?
#' @return `TRUE`, `FALSE`, or `NA` when the system does not say. macOS has no
#'         state for a process that is just ending, for one.
#' @noRd
proc_gone <- function (handle) {
  runs  <- tryCatch(ps::ps_is_running(handle), no_such_process = function (e) FALSE, error = function (e) NA)
  if (isFALSE(runs)) return (TRUE)
  state <- tryCatch(ps::ps_status(handle), no_such_process = function (e) "dead", zombie_process = function (e) "zombie", error = function (e) NA)
  if (isTRUE(state %in% c("zombie", "dead"))) return (TRUE)
  if (isTRUE(runs) && is_string(state)) FALSE else NA
}


#' Is a worker gone? Its process is; or the system does not say, and it is not
#' connected any more; or it was launched `worker_patience` ago and is not
#' connected: it never started, or its process is not known and it left.
#' @return `TRUE` or `FALSE`. Who asks looks again (`job_watch()`).
#' @noRd
worker_dead <- function (w) {
  gone <- if (worker_known(w)) proc_gone(w$handle) else FALSE
  if (isTRUE(gone)) return (TRUE)
  (is.na(gone) || Sys.time() > w$since + worker_patience) && worker_connected(w) == 0L
}

#' How many processes are connected as this worker: one, if it is there.
#' @noRd
worker_connected <- function (w) {
  n <- tryCatch(as.integer(mirai::status(.compute = w$profile)[["connections"]]), error = function (e) 0L)
  if (length(n) == 1 && !is.na(n)) n else 0L
}


#' Has mirai given a worker something that it has not answered yet? (It has,
#' until the worker answers, for a job that was cancelled too.)
#' @noRd
worker_executing <- function (w) {
  isTRUE(tryCatch(mirai::status(.compute = w$profile)[["mirai"]][["executing"]] > 0, error = function (e) FALSE))
}


#' Every process there is, with its parent and its session, on Linux;
#' `NULL` elsewhere. The dead that nobody asked after are left out.
#' @noRd
proc_table <- function () {
  pids <- if (dir.exists("/proc/self")) list.files("/proc", pattern = "^[0-9]+$")
  if (length(pids) == 0) return (NULL)
  stat <- vapply(pids, function (p) tryCatch(suppressWarnings(readLines(file.path("/proc", p, "stat"), n = 1L, warn = FALSE))[1], error = function (e) NA_character_), "")
  # After the program's name, which is in brackets and can hold anything.
  rest <- strsplit(sub("^.*[)] ", "", stat), " ", fixed = TRUE)
  at   <- function (i) vapply(rest, function (x) x[i], "")
  out  <- data.frame(pid = as.integer(pids), state = at(1), parent = suppressWarnings(as.integer(at(2))), session = suppressWarnings(as.integer(at(4))))
  out[!is.na(stat) & !out[["state"]] %in% c("Z", "X"), , drop = FALSE]
}


#' The processes a worker started: those with its mark, those of its session,
#' and the descendants of any of these and of the worker itself.
#' @param pid      The worker's process id.
#' @param session  Does it lead a session?
#' @return Process ids; never the worker's own, nor this process's.
#' @noRd
worker_started <- function (mark, pid, session = FALSE) {
  found <- if (is_worker_mark(mark)) vapply(ps::ps_find_tree(mark), ps::ps_pid, 1L)
  t     <- proc_table()
  if (is.null(t)) {
    below <- function (p) tryCatch(vapply(ps::ps_children(ps::ps_handle(p), recursive = TRUE), ps::ps_pid, 1L), error = function (e) integer(0))
    found <- c(found, unlist(lapply(c(pid[!is.na(pid)], found), below)))
  } else {
    found <- intersect(c(found, if (session) t[["pid"]][which(t[["session"]] == pid)]), t[["pid"]])
    of    <- c(pid[!is.na(pid)], found)
    # (Not by way of this process, whose children are others' too.)
    while (length(of) > 0) {
      of    <- setdiff(t[["pid"]][t[["parent"]] %in% setdiff(of, if (isTRUE(pid != Sys.getpid())) Sys.getpid())], c(found, pid))
      found <- c(found, of)
    }
  }
  setdiff(as.integer(found), c(pid, Sys.getpid(), NA))
}

is_worker_mark <- function (mark) is_scalar_character(mark) && !is.na(mark) && grepl("^PS[0-9A-Z]+_[0-9]+$", mark)


#' End processes. What cannot be ended, for another reason than that it is
#' gone, is said: `failed`, an attribute of the answer.
#' @param procs  Process ids, or `ps` handles, which know when their process
#'               started, so that another one of the same id is let be.
#' @return How many were ended.
#' @noRd
procs_end <- function (procs) {
  n <- 0L; failed <- character(0)
  for (p in procs) tryCatch({
      h <- if (inherits(p, "ps_handle")) p else ps::ps_handle(p)
      # (Not one whose id is not known. One that may be running or not is sent
      # it: that is refused where the process is another by now.)
      if (isTRUE(ps::ps_pid(h) != Sys.getpid()) && !isFALSE(ps::ps_is_running(h))) {
        if (.Platform$OS.type == "windows") ps::ps_kill(h) else ps::ps_send_signal(h, tools::SIGKILL)
        n <- n + 1L
      }
    },
    no_such_process = function (e) NULL, zombie_process = function (e) NULL,
    error = function (e) failed <<- c(failed, conditionMessage(e)))
  structure(n, failed = if (length(failed) > 0) unique(failed))
}


#' End every process a worker started, those that they start meanwhile too.
#' @return How many, with `failed` as `procs_end()` has it.
#' @noRd
worker_end_tree <- function (mark, pid = NA_integer_, session = FALSE) {
  n <- 0L; failed <- NULL
  for (i in 1:5) {
    pids <- tryCatch(worker_started(mark, pid, session), error = function (e) { failed <<- c(failed, conditionMessage(e)); integer(0) })
    if (length(pids) == 0) { if (i > length(failed)) break else { Sys.sleep(0.01); next } }   # (none, or it could not be told: once more)
    done   <- procs_end(pids)
    n      <- n + as.integer(done)
    failed <- c(failed, attr(done, "failed"))
    if (done == 0) break
    Sys.sleep(0.01)
  }
  structure(n, failed = unique(failed))
}


#' In a worker, when a job's work is over: end what the job started. A worker
#' has no log, so what went wrong is left beside the job's marker for the pool
#' to find (`worker_released()`).
#' @noRd
worker_end_started <- function (mark, marker) {
  if (!is_worker_mark(mark)) return (invisible(0L))
  me  <- Sys.getpid()
  t   <- proc_table()
  out <- worker_end_tree(mark, me, isTRUE(t[["session"]][match(me, t[["pid"]])] == me))
  if (!is.null(attr(out, "failed"))) try(silent = TRUE, writeLines(attr(out, "failed"), paste0(marker, ".failed")))
  invisible(out)
}


#' End one of the pool's workers and all that it started, and forget it.
#' @return Its process id, whether it was still there or not; `NA` if no
#'         process of it was ever found.
#' @noRd
worker_end <- function (w) {
  if (is.null(w$mark)) return (NA_integer_)
  worker_known(w)
  # Found first: once the worker is gone, its children have another parent.
  kin   <- tryCatch(lapply(worker_started(w$mark, w$pid, w$session), function (p) tryCatch(ps::ps_handle(p), error = function (e) NULL)), error = function (e) list())
  own   <- if (!is.null(w$handle)) procs_end(list(w$handle))
  kin   <- procs_end(Filter(Negate(is.null), kin))
  rest  <- worker_end_tree(w$mark, w$pid, w$session)
  log_tree_failed(c(attr(own, "failed"), attr(kin, "failed"), attr(rest, "failed")))
  pid   <- w$pid
  list2env(list(mark = NULL, asked = NULL, handle = NULL, pid = NA_integer_, session = FALSE), envir = w)
  pid
}


#' @noRd
log_tree_failed <- function (failed) {
  if (length(failed) > 0) log_event("warn", "worker_tree_failed", message = log_truncate(paste(unique(failed), collapse = "; "), 500L))
}


#' Run code with none of the process's environment variables but those a
#' worker is given, which the processes that the code starts inherit. A
#' server's settings are in its environment, the mail server's password
#' among them (`ATIMA_SMTP_PASSWORD`), and no job needs one.
#' @param mark  The new worker's mark.
#' @noRd
with_worker_env <- function (mark, code) {
  had  <- unclass(Sys.getenv())
  away <- names(had)[!worker_env_kept(names(had))]
  on.exit({
    Sys.unsetenv(c("ATIMA_WORKER", mark))
    if (length(away) > 0) do.call(Sys.setenv, as.list(had[away]))
  })
  Sys.unsetenv(away)
  do.call(Sys.setenv, stats::setNames(list(mark, "YES"), c("ATIMA_WORKER", mark)))
  force(code)
}


# The environment variables a worker is given, by name: what R, its packages
# and the libraries under them read. Anything else is the server's. (Not
# `LD_PRELOAD`: nothing atima needs is loaded so, and it would load a library
# into every worker. A server that replaces its memory allocator that way
# does it for its own process only.)
worker_env_names <- c(
  "PATH", "HOME", "USER", "LOGNAME", "SHELL", "TERM", "PWD", "TMPDIR", "TMP", "TEMP", "DISPLAY",
  "LANG", "LANGUAGE", "LC_ALL", "LC_ADDRESS", "LC_COLLATE", "LC_CTYPE", "LC_IDENTIFICATION", "LC_MEASUREMENT", "LC_MESSAGES",
  "LC_MONETARY", "LC_NAME", "LC_NUMERIC", "LC_PAPER", "LC_TELEPHONE", "LC_TIME", "TZ", "TZDIR",
  "LD_LIBRARY_PATH", "DYLD_LIBRARY_PATH", "DYLD_FALLBACK_LIBRARY_PATH", "R_LD_LIBRARY_PATH",
  # R: where it is, its libraries and settings, and what its own start-up sets.
  "R_HOME", "R_ARCH", "R_LIBS", "R_LIBS_USER", "R_LIBS_SITE", "R_DOC_DIR", "R_INCLUDE_DIR", "R_SHARE_DIR", "R_SESSION_TMPDIR",
  "R_ENVIRON", "R_ENVIRON_USER", "R_PROFILE", "R_PROFILE_USER", "R_DEFAULT_PACKAGES", "R_PLATFORM", "R_STRIP_SHARED_LIB",
  "R_STRIP_STATIC_LIB", "R_SYSTEM_ABI", "R_PAPERSIZE", "R_PAPERSIZE_USER", "R_BROWSER", "R_PDFVIEWER", "R_PRINTCMD", "R_RD4PDF", "R_TEXI2DVICMD",
  "R_UNZIPCMD", "R_ZIPCMD", "R_BZIPCMD", "R_GZIPCMD", "R_COMPILE_PKGS", "R_ENABLE_JIT", "R_MAX_NUM_DLLS", "R_MAX_VSIZE", "R_COVR", "R_TESTS",
  "EDITOR", "PAGER", "MC_CORES", "NOT_CRAN", "TESTTHAT", "TESTTHAT_PKG", "TESTTHAT_IS_CHECKING", "TESTTHAT_IS_SNAPSHOT",
  # Threads.
  "OMP_NUM_THREADS", "OMP_THREAD_LIMIT", "OMP_DYNAMIC", "OMP_PROC_BIND", "OMP_PLACES", "OMP_WAIT_POLICY", "OPENBLAS_NUM_THREADS",
  "GOTO_NUM_THREADS", "MKL_NUM_THREADS", "BLIS_NUM_THREADS", "VECLIB_MAXIMUM_THREADS", "RCPP_PARALLEL_NUM_THREADS",
  # Fonts, and pandoc.
  "FONTCONFIG_FILE", "FONTCONFIG_PATH", "XDG_CACHE_HOME", "XDG_CONFIG_HOME", "XDG_DATA_HOME", "XDG_DATA_DIRS", "RSTUDIO_PANDOC",
  # Windows.
  "SYSTEMROOT", "SYSTEMDRIVE", "WINDIR", "COMSPEC", "PATHEXT", "OS", "USERPROFILE", "USERNAME", "HOMEDRIVE", "HOMEPATH", "APPDATA",
  "LOCALAPPDATA", "PROGRAMDATA", "PROGRAMFILES", "PROGRAMFILES(X86)", "PROGRAMW6432", "COMMONPROGRAMFILES", "ALLUSERSPROFILE", "PUBLIC",
  "NUMBER_OF_PROCESSORS", "PROCESSOR_ARCHITECTURE", "R_USER",
  # The worker's own (`worker_launch()`).
  "ATIMA_WORKER" )

#' Is a variable one a worker is given? The worker's mark is a name too.
#' @noRd
worker_env_kept <- function (names) toupper(names) %in% worker_env_names | grepl("^PS[0-9A-Z]+_[0-9]+$", names)


#' In a worker: leave out the variables that R read from a file of its own
#' as it started (`.Renviron`), which `with_worker_env()` did not see.
#' @noRd
worker_env_clean <- function () {
  if (!nzchar(Sys.getenv("ATIMA_WORKER"))) return (invisible(NULL))
  names <- names(Sys.getenv())
  Sys.unsetenv(names[!worker_env_kept(names)])
  invisible(NULL)
}


#______________________________________________________________________________
#' Start worker processes whose temporary files go into the pool's own
#' directory (`pool$worker_dir`).
#'
#' A worker that is ended rather than asked to quit cannot remove its
#' temporary directory, nor, on Windows, the `Rscript...` file R makes of the
#' expression it was started with. R puts both where `TMPDIR` says when it
#' starts, so the pool knows where every worker's are, a replacement's that
#' has not answered yet too, without asking it.
#'
#' @param code  Starts the processes, which inherit the variable.
#' @noRd
with_worker_dir <- function (pool, code) {
  old <- Sys.getenv("TMPDIR", unset = NA)
  on.exit(if (is.na(old)) Sys.unsetenv("TMPDIR") else Sys.setenv(TMPDIR = old))
  Sys.setenv(TMPDIR = pool$worker_dir)
  force(code)
}


#______________________________________________________________________________
#' Give a job to the pool.
#'
#' @param pool        The pool.
#' @param fn,args     The worker function's name and arguments.
#' @param session_id  The session the job belongs to, if any.
#' @param user_id     The user the job is for, if any. One user may have
#'                    `pool$max_user` jobs waiting or running; the next is
#'                    refused, so that one person's tabs, or one AI app
#'                    calling many tools at once, cannot fill the queue for
#'                    everyone. Jobs without a user are not counted.
#' @param key         Jobs with the same non-`NULL` key replace each other:
#'                    submitting one cancels any other that is queued or
#'                    running.
#' @param time_limit  Longest the job may run, in seconds.
#' @param cpus        The most CPU cores the job can use; see `job()`.
#' @param urgent      Put it at the head of the queue; see `job()`.
#' @return A promise. It is fulfilled with what `worker_run()` returned. It
#'         is rejected with an `atima_http_error` if the job was superseded
#'         or cancelled (409), ran out of time (504), found the queue full
#'         (503) or is one too many for its user (429), and with an ordinary
#'         error if the worker failed.
#' @noRd
pool_submit <- function (pool, fn, args, session_id = NULL, key = NULL, time_limit = pool$time_limit, user_id = NULL, cpus = 1L, urgent = FALSE) {

  if (isTRUE(pool$stopped))
    return (promises::promise_reject(http_condition(503L, "The server is shutting down.")))

  if (!is.null(key))
    for (j in pool$jobs)
      if (identical(j$key, key))
        pool_cancel(pool, j, http_condition(409L, "This request was replaced by a newer one."))

  # Ids are compared as text: the database may hand out integers or doubles.
  if (!is.null(user_id)) user_id <- as.character(user_id)

  if (pool_user_jobs(pool, user_id) >= pool$max_user)
    return (promises::promise_reject(http_condition(429L, paste(
      "Too many of your requests are waiting or running at once.",
      "Please wait for some of them to finish, then try again." ))))

  if (length(pool$queue) >= pool$max_queue)
    return (promises::promise_reject(http_condition(503L, "The server is busy. Please try again in a moment.")))

  pool$next_id <- pool$next_id + 1L

  j            <- new.env(parent = emptyenv())
  j$id         <- as.character(pool$next_id)
  j$fn         <- fn
  j$args       <- args
  j$key        <- key
  j$session_id <- session_id
  j$user_id    <- user_id
  j$time_limit <- time_limit
  j$need       <- cpus
  j$cpus       <- 0L                 # cores granted; none until it starts
  j$state      <- "queued"
  j$queued_at  <- Sys.time()
  j$marker     <- file.path(pool$marker_dir, j$id)
  j$claim      <- file.path(pool$claim_dir, j$id)

  promise <- promises::promise(function (resolve, reject) {
    j$resolve <- resolve
    j$reject  <- reject
  })

  pool$jobs[[j$id]] <- j
  pool$queue        <- if (urgent) c(j$id, pool$queue) else c(pool$queue, j$id)

  pool_dispatch(pool)

  pool$peak_queue <- max(pool$peak_queue, length(pool$queue))

  return (promise)
}


#______________________________________________________________________________
#' How many jobs a user has waiting or running. A job that was stopped
#' (replaced or cancelled) is not among the pool's `jobs` any more, although
#' its worker may need a moment to be free again.
#' @noRd
pool_user_jobs <- function (pool, user_id) {

  if (is.null(user_id)) return (0L)

  sum(vapply(pool$jobs, FUN.VALUE = logical(1), function (j) {
    identical(j$user_id, user_id) }))
}


#______________________________________________________________________________
#' Where the job with a key stands, for telling its owner. It only reads:
#' nothing about when a job starts depends on it.
#'
#' @param key  The key the job was submitted with; see `pool_submit()`.
#' @return `list(state)`: `"queued"`, `"running"`, or `"none"` if there is
#'         no such job (it is done, or was never there). For a queued job
#'         also `place`, its place in the queue (1 is next), and `waiting`,
#'         how many jobs are waiting in all; for a running job, `cpus`,
#'         the cores it was granted (`pool_grant()`).
#' @noRd
pool_place <- function (pool, key) {

  for (j in pool$jobs) {

    if (!identical(j$key, key)) next

    if (identical(j$state, "queued"))
      return (list(state = "queued", place = match(j$id, pool$queue), waiting = length(pool$queue)))

    if (identical(j$state, "running"))
      return (list(state = "running", cpus = as.integer(j$cpus)))
  }

  list(state = "none")
}


#______________________________________________________________________________
#' Cancel every job that belongs to a session.
#' @return The number of jobs cancelled.
#' @noRd
pool_cancel_session <- function (pool, session_id) {

  n <- 0L

  for (j in pool$jobs)
    if (identical(j$session_id, session_id)) {
      pool_cancel(pool, j, http_condition(409L, "This request was cancelled."))
      n <- n + 1L
    }

  return (n)
}


#______________________________________________________________________________
#' Cancel one job. Its promise is rejected with `reason`.
#' @noRd
pool_cancel <- function (pool, j, reason) {

  if (identical(j$state, "queued")) {
    pool$queue <- setdiff(pool$queue, j$id)
    job_settle(pool, j, error = reason)

  } else if (identical(j$state, "running")) {
    job_stop(pool, j, reason)
  }

  invisible(NULL)
}


#______________________________________________________________________________
#' Claim a job: for the worker, to do its work, or for the pool, so that no
#' worker does. The first to claim it has it, for good: making a directory
#' is one act of the file system, which fails if it is there. It also fails
#' where it cannot be made, as in a pool that was stopped, and then the job
#' is not this process's either.
#' @param claim  The path of the job's claim.
#' @return Is it this process's?
#' @noRd
job_claim <- function (claim) {
  dir.create(claim, showWarnings = FALSE)
}


#______________________________________________________________________________
#' The steps by which a job goes to a worker, or is stopped on its way. It
#' does nothing; tests put delays here, in either process, to try every
#' order of the two (`test-jobs.R`).
#' @param step  In the worker (`worker_run()`): `"received"`, `"marked"`,
#'              `"claimed"`, `"worked"`. In the pool (`job_stop()`):
#'              `"stopping"`, `"stopped"`.
#' @noRd
job_step <- function (step) invisible(NULL)


#______________________________________________________________________________
#' Stop a job that was handed to a worker. Its promise is rejected with
#' `reason` now; its worker is given another job when it is free.
#'
#' If the pool claims the job, it has not started and never will: the worker
#' says so when it comes to it (`job_done()`), and is not interrupted, which
#' could only hit what it does next. If the worker has claimed it, the job is
#' interrupted, and its worker waited for (`worker_await()`).
#' @noRd
job_stop <- function (pool, j, reason) {

  job_step("stopping")
  j$started <- isTRUE(j$claimed) || !job_claim(j$claim)
  job_step("stopped")

  job_settle(pool, j, error = reason)

  if (j$started) {
    mirai::stop_mirai(j$mirai)
    worker_await(pool, j)
  }

  invisible(NULL)
}


#' Stop a job that has run for as long as it may.
#' @noRd
job_timeout <- function (pool, j) {
  if (isTRUE(pool$stopped) || !identical(j$state, "running")) return (invisible(NULL))
  log_event("warn", "job_timeout", fn = j$fn, seconds = j$time_limit)
  job_stop(pool, j, http_condition(504L, paste(c(
    sprintf("That took longer than the %i seconds allowed, and was stopped.", as.integer(j$time_limit)),
    pool$timeout_note ), collapse = " ")))
}


#______________________________________________________________________________
#' How many cores the job at the head of the queue is told it may use.
#'
#' The cores that are free are shared out among that job and the jobs
#' waiting behind it. The job gets its share, but no more than it can use
#' (`need`), no more than `pool$most` of what is free, and never less than
#' one. So on a quiet server a job that can use many cores gets many, and
#' under load every new job gets one.
#'
#' @param need  The most cores the job can use.
#' @return A whole number, at least 1.
#' @noRd
pool_grant <- function (pool, need) {
  free  <- pool_free(pool)
  share <- min(free %/% (length(pool$queue) + 1L), ceiling(free * pool$most))
  as.integer(max(1, min(need, share)))
}


#' Cores of the budget that are not reserved: not for the web server, which
#' has `pool$server` cores kept for it, and not for a job that has a worker.
#' @noRd
pool_free <- function (pool) {
  pool$cores - pool$server - pool$used
}


#______________________________________________________________________________
#' Start queued jobs, oldest first, while a worker and a core are free.
#' @noRd
pool_dispatch <- function (pool) {

  while (!pool$stopped && pool$busy < pool$workers && pool_free(pool) >= 1 && length(pool$queue) > 0) {

    pool_dirs(pool)

    j          <- pool$jobs[[pool$queue[[1]]]]
    pool$queue <- pool$queue[-1]
    j$cpus     <- pool_grant(pool, j$need)
    j$state    <- "running"
    j$started_at <- Sys.time()

    pool$busy  <- pool$busy + 1L
    pool$held[[j$id]] <- j
    j$worker     <- pool_slot(pool)
    j$worker$job <- j$id
    pool_account(pool)

    # Tell the worker what it was given.
    if (is.list(j$args[['ctx']]))
      j$args[['ctx']][['cpus']] <- j$cpus

    j$mirai <- mirai::mirai(
      .expr    = worker_job_expr,
      .args    = list(libs = .libPaths(), init = pool$init, fn = j$fn, args = j$args, marker = j$marker, claim = j$claim),
      .compute = j$worker$profile )
    job_watch(pool, j)

    local({
      j <- j
      promises::then(
        promise     = j$mirai,
        onFulfilled = function (value) interruptible(job_done(pool, j)),
        onRejected  = function (error) interruptible(job_done(pool, j)) )

      # The time limit is the pool's own, not mirai's, which interrupts the
      # worker before the pool hears of it. A result that is there, and was
      # only not seen to yet, was in time.
      if (is.finite(j$time_limit))
        j$timer <- later::later(delay = j$time_limit, func = function () interruptible(
          if (mirai::unresolved(j$mirai)) job_timeout(pool, j) ))
    })
  }

  invisible(NULL)
}


#' Make the pool's directories again if they are gone: without them no job
#' could be claimed or marked. A job that has a worker may have had its claim in
#' one, which nobody can tell now, so it counts as started (`job_stop()`).
#' @noRd
pool_dirs <- function (pool) {
  dirs <- c(pool$marker_dir, pool$claim_dir, pool$worker_dir)
  gone <- dirs[!dir.exists(dirs)]
  if (length(gone) == 0) return (invisible(NULL))
  log_event("warn", "pool_dirs_missing", n = length(gone))
  if (pool$claim_dir %in% gone) for (j in pool$held) if (worker_executing(j$worker)) j$claimed <- TRUE
  for (dir in gone) dir.create(dir, showWarnings = FALSE)
  invisible(NULL)
}


#' Look every now and then, for as long as a job has a worker, whether that is
#' still there. mirai says so when a job is lost, but not when the worker went
#' before the job reached it, nor while something that the job started holds the
#' worker's connection open: without this, such a job would keep its place in
#' the pool until its time is up, or for ever where there is no limit.
#' @param gone  Was the worker gone the last time?
#' @noRd
job_watch <- function (pool, j, gone = FALSE) {
  j$watch <- later::later(delay = 2, func = function () interruptible({
    if (isTRUE(pool$stopped) || is.null(pool$held[[j$id]])) return (invisible(NULL))
    dead <- worker_dead(j$worker)
    if (!dead || !gone) return (job_watch(pool, j, dead))
    log_event("error", "worker_lost", fn = j$fn, pid = j$worker$pid)
    job_settle(pool, j, error = worker_lost_error(j))
    worker_gone(pool, j)
  }))
  invisible(NULL)
}

worker_lost_error <- function (j, detail = NULL) structure(
  class = c("atima_worker_error", "atima_worker_lost", "error", "condition"),
  list(message = paste0("The worker process stopped unexpectedly in ", j$fn, "()."), call = NULL, detail = detail) )


#' The worker for the next job: one that has none, and is there; else one that
#' has none and is still starting, or is started now in place of one that died
#' without a job. (There is one: `pool$busy` is less than `pool$workers`.)
#' @return Its place in the pool.
#' @noRd
pool_slot <- function (pool) {
  free  <- Filter(function (w) is.null(w$job), pool$slots)
  for (w in Filter(worker_dead, free)) worker_replace(pool, w)
  ready <- Find(function (w) worker_connected(w) > 0L, free)
  ready %||% free[[1]]
}


#______________________________________________________________________________
#' Add up the cores reserved for the jobs that have a worker, and note the
#' highest total since usage monitoring last looked.
#' @noRd
pool_account <- function (pool) {
  pool$used      <- as.integer(sum(vapply(pool$held, function (j) as.integer(j$cpus), integer(1))))
  pool$peak_used <- max(pool$peak_used, pool$used)
  invisible(NULL)
}


#______________________________________________________________________________
#' A job's mirai has resolved: with a value, an error, or the loss of its
#' worker; or, for a job the pool interrupted, as cancelled.
#' @noRd
job_done <- function (pool, j) {

  if (isTRUE(pool$stopped) || is.null(pool$held[[j$id]])) return (invisible(NULL))

  data <- j$mirai$data

  # An R error in the worker, or an interrupt that was not the pool's.
  threw <- mirai::is_mirai_error(data) || mirai::is_mirai_interrupt(data)
  code  <- if (mirai::is_error_value(data) && !threw) as.integer(data) else 0L
  lost  <- !code %in% c(0L, 20L)   # 19: the worker process died or disconnected

  if (identical(j$state, "settled")) {
    # Stopped (`job_stop()`), and its promise rejected. A worker that
    # answered is free. That mirai calls the job cancelled (20) says nothing
    # of the worker, which `worker_await()` sees to.
    if (lost) worker_gone(pool, j)
    else if (code == 0L) worker_released(pool, j)

  } else if (threw) {
    # An error that was not meant for the user. mirai lists the stack
    # innermost first; it is kept in the order of `sys.calls()`, innermost
    # last, as the error report expects of a stack.
    job_settle(pool, j, error = structure(
      class = c("atima_worker_error", "error", "condition"),
      list(
        message = paste0("Worker error in ", j$fn, "()."),
        call    = NULL,
        detail  = if (mirai::is_mirai_error(data)) paste(as.character(data), collapse = " ") else "It was interrupted.",
        stack   = if (mirai::is_mirai_error(data)) rev(data$stack.trace) )))
    worker_released(pool, j)

  } else if (code == 0L) {
    # How long the job waited for a worker and how long it ran, in
    # milliseconds, for whoever answers the request to pass on.
    data[['timing']] <- c(
      queue = as.numeric(difftime(j$started_at, j$queued_at, units = "secs")) * 1000,
      job   = as.numeric(difftime(Sys.time(), j$started_at, units = "secs")) * 1000 )
    job_settle(pool, j, value = data)
    worker_released(pool, j)

  } else {
    log_event("error", "worker_lost", fn = j$fn, code = code)
    job_settle(pool, j, error = worker_lost_error(j, detail = paste(as.character(data), collapse = " ")))
    worker_gone(pool, j)
  }

  invisible(NULL)
}


#______________________________________________________________________________
#' Resolve or reject a job's promise, once, and forget the job.
#' @noRd
job_settle <- function (pool, j, value = NULL, error = NULL) {

  if (identical(j$state, "settled")) return (invisible(NULL))
  j$state <- "settled"

  pool$jobs[[j$id]] <- NULL

  if (is.null(error)) j$resolve(value) else j$reject(error)

  invisible(NULL)
}


#______________________________________________________________________________
#' The worker that ran a job is free again: give back the cores reserved
#' for the job and start the next queued job. Until then they stay
#' reserved, also for a job that was told to stop and has not stopped yet.
#' Once for a job, however its end was found out. No worker can come to the
#' job any more, so its claim is removed.
#' @noRd
worker_released <- function (pool, j) {
  if (is.null(pool$held[[j$id]])) return (invisible(NULL))
  if (!is.null(j$timer)) j$timer()
  if (!is.null(j$watch)) j$watch()
  unlink(j$claim, recursive = TRUE)
  failed <- paste0(j$marker, ".failed")
  if (file.exists(failed)) {
    log_tree_failed(tryCatch(readLines(failed, warn = FALSE), error = function (e) NULL))
    unlink(failed)
  }
  pool$busy <- max(0L, pool$busy - 1L)
  pool$held[[j$id]] <- NULL
  if (!is.null(j$worker)) j$worker$job <- NULL
  j$cpus    <- 0L
  pool_account(pool)
  pool_dispatch(pool)
}


#______________________________________________________________________________
#' Wait for an interrupted job to stop, then free its worker.
#'
#' The worker has claimed the job, so its marker was there before. The job is
#' over when that is gone and mirai has nothing with the worker any more (the
#' marker alone could have been removed by the job). If it outlives the grace period, end that
#' worker process and start another.
#' @noRd
worker_await <- function (pool, j) {

  deadline <- Sys.time() + pool$grace
  again    <- function (delay) later::later(function () interruptible(check()), delay)

  check <- function () {

    # Seen to already: the worker answered after all, or was lost.
    if (isTRUE(pool$stopped) || is.null(pool$held[[j$id]])) return (invisible(NULL))

    if (!file.exists(j$marker) && !worker_executing(j$worker)) {
      # The worker has ended what the job started, but it was being interrupted
      # as it did: look once more, while it has nothing else to do.
      left <- worker_end_tree(j$worker$mark, j$worker$pid, j$worker$session)
      if (left > 0L) log_event("info", "worker_tree_left", fn = j$fn, ended = as.integer(left))
      log_tree_failed(attr(left, "failed"))
      worker_released(pool, j)

    } else if (Sys.time() < deadline) {
      again(0.1)

    } else {
      # (Its id is not known where the system does not give it. What can be
      # ended is, another takes its place, and it stays until its job is over.)
      pid <- worker_end(j$worker)
      log_event("warn", if (is.na(pid)) "worker_not_ended" else "worker_killed", fn = j$fn, pid = pid)
      worker_gone(pool, j)
    }
  }

  again(0)
}


#______________________________________________________________________________
#' The worker that was running a job has died or been ended. Start another in
#' its place, free the slot.
#' @noRd
worker_gone <- function (pool, j) {

  if (is.null(pool$held[[j$id]])) return (invisible(NULL))

  unlink(j$marker)
  worker_replace(pool, j$worker)
  worker_released(pool, j)
}


#______________________________________________________________________________
#' Start a worker process to take the place of one that is gone, and end what
#' that one had started.
#' @noRd
worker_replace <- function (pool, w) {
  if (isTRUE(pool$stopped)) return (invisible(NULL))
  worker_end(w)
  # (Now, and not in what `worker_look()` puts off for later: who waits here for
  # an answer of the new worker lets nothing run that was put off.)
  tryCatch(
    expr  = worker_launch(pool, w),
    error = function (e) log_event("error", "worker_replace_failed", message = conditionMessage(e)) )
  worker_look(pool, w)
  invisible(NULL)
}


#' Look whether a new worker comes, and say so in the log if it does not. A
#' job that was given to it is then ended by `job_watch()`, and another worker
#' is started for the next (`pool_slot()`): nobody waits for one that is not
#' coming.
#' @noRd
worker_look <- function (pool, w, mark = w$mark) {
  force(mark)
  later::later(delay = 0.1, func = function () interruptible({
    if (isTRUE(pool$stopped) || !identical(w$mark, mark) || worker_known(w)) return (invisible(NULL))
    if (!worker_dead(w)) return (worker_look(pool, w, mark))
    log_event("error", "worker_not_started", seconds = worker_patience)
  }))
}


#______________________________________________________________________________
#' How many worker processes to start for the cores that jobs may use.
#'
#' One per core, so that every core can run a job, but no more than the
#' memory allows: each worker is an R session with mieco and rbiom loaded,
#' and holds the data and results of the pages it ran.
#'
#' @param cores   The cores jobs may use.
#' @param memory  The memory of the computer or container in bytes, or `NA`.
#' @return A whole number, at least 1 and at most `cores`.
#' @noRd
pool_workers <- function (cores, memory = system_memory()) {
  by_memory <- if (is.na(memory)) 4 else memory %/% worker_memory
  as.integer(max(1, min(cores, by_memory)))
}

# Memory to have for each worker process, in bytes.
worker_memory <- 2 * 1024^3


#______________________________________________________________________________
#' The memory this process may count on: the computer's, or the limit of
#' the container it runs in.
#' @return Bytes, or `NA` if it cannot be found out.
#' @noRd
system_memory <- function () {

  bytes <- tryCatch(as.numeric(ps::ps_system_memory()[['total']]), error = function (e) NA_real_)

  # A container's limit (cgroup v2, then v1). "max" means there is none.
  for (file in c("/sys/fs/cgroup/memory.max", "/sys/fs/cgroup/memory/memory.limit_in_bytes")) {
    limit <- tryCatch(suppressWarnings(as.numeric(readLines(file, n = 1L, warn = FALSE))), error = function (e) NA_real_)
    if (length(limit) == 1 && !is.na(limit) && limit > 0) bytes <- min(bytes, limit, na.rm = TRUE)
  }

  if (length(bytes) != 1 || is.na(bytes) || bytes <= 0) NA_real_ else bytes
}


#______________________________________________________________________________
#' The time limit for a job when `run()` is not given one.
#'
#' A local install has one user and the computer is theirs, so their jobs
#' may run as long as they like. On a shared server the limit is what keeps
#' one person's long analysis from holding a worker that others wait for.
#'
#' @param auth  `"none"` or `"accounts"`.
#' @return Seconds; `Inf` for no limit.
#' @noRd
default_time_limit <- function (auth) {
  if (identical(auth, "none")) Inf else 60L
}

# Added to the message of a job that was stopped on a shared server.
timeout_note_shared <- paste(
  "Analyses have no time limit when atima runs on your own computer;",
  "see the documentation for how to install it." )


#______________________________________________________________________________
#' Run a job and wait for its result, keeping the event loop turning.
#' For work the server does for itself, such as first-run seeding, which is
#' why it has a time limit of its own instead of the one set for users.
#'
#' @param pool  The pool, or `NULL` to run the job in this process.
#' @param cpus  The most CPU cores the job can use; see `job()`.
#' @return The job's value. Stops if the job failed.
#' @noRd
pool_call <- function (pool, fn, args, time_limit = NULL, cpus = 1L) {

  if (is.null(pool))
    return (job_value(run_inline(fn, args)))

  # Ten minutes, or no limit where users have none either.
  if (is.null(time_limit))
    time_limit <- max(600, pool$time_limit)

  done    <- FALSE
  outcome <- NULL
  failure <- NULL

  promises::then(
    promise     = pool_submit(pool, fn, args, time_limit = time_limit, cpus = cpus),
    onFulfilled = function (value) { outcome <<- value; done <<- TRUE },
    onRejected  = function (error) { failure <<- error; done <<- TRUE } )

  while (!done) later::run_now(timeoutSecs = 0.1)

  if (!is.null(failure))
    stop(conditionMessage(failure), if (!is.null(failure[['detail']])) paste0(" ", failure[['detail']]), call. = FALSE)

  job_value(outcome)
}


#______________________________________________________________________________
#' Run a job in this process instead of a worker, leaving this process's
#' options as they were. Used when there is no pool, which is how most tests
#' run.
#' @return What `worker_run()` returns.
#' @noRd
run_inline <- function (fn, args) {

  prev <- options(c(
    list(parallelly.availableCores.custom = NULL, mieco.plot_note = NULL),
    h5lite_closed ))
  on.exit(options(prev), add = TRUE)

  worker_run(fn, args)
}
