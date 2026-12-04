# A load test for an atima server: simulated people and AI apps, all at
# once, with every request timed.
#
#   Rscript loadtest/loadtest.R --base http://caddy --users 20 --minutes 3 \
#           --label workers-2 --out loadtest/results
#
# loadtest/README.md says how to run it against the container stack, what
# each phase does and how to read the results. Only use it on a test server:
# it makes guests, signs made-up people in and fills the queue on purpose.
#
# Needs the packages curl and jsonlite, and nothing from atima. One R
# process drives every simulated client through libcurl's multi interface,
# so the test machine needs little; times are those libcurl measures.
#
# Options (all `--name value`):
#   base      address of the server                    http://127.0.0.1:8080
#   mode      "shared" (accounts) or "local" (none)    shared
#   users     simulated people browsing                10
#   minutes   how long they browse                     2
#   think     mean seconds between a person's actions  5
#   flood     requests one person starts at once       40   (0 to skip)
#   agents    AI apps calling tools                    1
#   calls     run_page calls an app makes at once      6
#   rounds    how many times each app does that        5
#   signins   people signing in at once (shared mode)  10   (0 to skip)
#   issuer    address of the mock sign-in provider, as this script reaches
#             it (loadtest/mock-issuer.R)              (none: skip sign-in)
#   label     a name for this run                      run
#   out       directory for the result files           loadtest/results
#   note      free text stored with the results (hardware, settings)
#   seed      random seed                              1

suppressPackageStartupMessages({ library(curl); library(jsonlite) })

`%||%` <- function (x, y) if (is.null(x)) y else x


# Options ----------------------------------------------------------------------

options_from <- function (args, defaults) {
  opts <- defaults
  i <- 1L
  while (i <= length(args)) {
    name <- sub("^--", "", args[[i]])
    if (!startsWith(args[[i]], "--") || !name %in% names(defaults) || i == length(args))
      stop("Unknown or incomplete option: ", args[[i]], call. = FALSE)
    opts[[name]] <- args[[i + 1L]]
    i <- i + 2L
  }
  opts
}

opt <- options_from(commandArgs(trailingOnly = TRUE), list(
  base = "http://127.0.0.1:8080", mode = "shared", users = "10", minutes = "2",
  think = "5", flood = "40", agents = "1", calls = "6", rounds = "5",
  signins = "10", issuer = "", label = "run", out = "loadtest/results",
  note = "", seed = "1" ))

for (name in c("users", "flood", "agents", "calls", "rounds", "signins", "seed"))
  opt[[name]] <- as.integer(opt[[name]])
for (name in c("minutes", "think"))
  opt[[name]] <- as.numeric(opt[[name]])

opt$base   <- sub("/+$", "", opt$base)
opt$issuer <- sub("/+$", "", opt$issuer)
stopifnot(opt$mode %in% c("shared", "local"))

set.seed(opt$seed)


# Requests and the clock -------------------------------------------------------

pool    <- curl::new_pool(total_con = 2000, host_con = 2000)
records <- new.env()
records$rows <- list()
timers  <- list()
phase   <- "setup"
started <- Sys.time()

now <- function () as.numeric(difftime(Sys.time(), started, units = "secs"))

# Call `fn` in `seconds` from now.
after <- function (seconds, fn) {
  timers[[length(timers) + 1L]] <<- list(at = now() + seconds, fn = fn)
  invisible(NULL)
}

header_value <- function (headers, name) {
  lines <- strsplit(rawToChar(headers), "\r\n", fixed = TRUE)[[1]]
  hits  <- lines[startsWith(tolower(lines), paste0(tolower(name), ":"))]
  trimws(sub("^[^:]*:", "", hits))
}

# The server says how long a job waited for a worker and how long it ran:
#   Server-Timing: queue;dur=12.3, job;dur=456.7
server_timing <- function (headers, what) {
  value <- header_value(headers, "server-timing")
  if (length(value) == 0) return (NA_real_)
  found <- regmatches(value[[1]], regexpr(paste0(what, ";dur=[0-9.]+"), value[[1]]))
  if (length(found) == 0) NA_real_ else as.numeric(sub("^.*=", "", found))
}

# Send one request. `done(status, body, headers)` is called when it ends;
# status 0 means no answer at all.
send <- function (kind, method, url, body = NULL, headers = character(0), done = function (...) NULL, who = NA) {

  handle <- curl::new_handle()
  curl::handle_setopt(
    handle, url = url, customrequest = method, followlocation = FALSE, ssl_verifypeer = FALSE,
    ssl_verifyhost = FALSE, timeout = 600, useragent = "atima-loadtest" )

  if (!is.null(body)) {
    if (is.list(body)) {
      body    <- as.character(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null", digits = NA))
      headers <- c(headers, "Content-Type" = "application/json")
    }
    curl::handle_setopt(handle, postfields = body, postfieldsize = nchar(body, "bytes"))
  }

  if (length(headers) > 0)
    curl::handle_setheaders(handle, .list = as.list(headers))

  sent     <- now()
  at_phase <- phase

  note <- function (status, seconds, bytes, queue = NA_real_, job = NA_real_) {
    records$rows[[length(records$rows) + 1L]] <- list(
      phase = at_phase, kind = kind, who = who, sent = round(sent, 3), status = status,
      seconds = round(seconds, 4), queue_ms = queue, job_ms = job, bytes = bytes )
  }

  curl::multi_add(
    handle = handle, pool = pool,
    done   = function (res) {
      note(res$status_code, unname(res$times[["total"]]), length(res$content),
           server_timing(res$headers, "queue"), server_timing(res$headers, "job"))
      done(res$status_code, res$content, res$headers)
    },
    fail   = function (message) {
      if (!isTRUE(records$warned)) { records$warned <- TRUE; message("A request got no answer: ", message) }
      note(0L, now() - sent, 0L)
      done(0L, raw(0), raw(0))
    })

  invisible(NULL)
}

# Keep requests and timers going until `finished()` says so.
run_until <- function (finished) {
  repeat {
    curl::multi_run(timeout = 0.02, poll = TRUE, pool = pool)
    due <- vapply(timers, function (t) t$at <= now(), logical(1))
    if (any(due)) {
      ready    <- timers[due]
      timers <<- timers[!due]
      for (t in ready) t$fn()
    }
    if (finished()) break
  }
}

json_of <- function (content) {
  tryCatch(jsonlite::fromJSON(rawToChar(content), simplifyVector = FALSE), error = function (e) NULL)
}


# What a person looking at a project asks for ----------------------------------

# The analysis pages a person opens, and how often. Each page's settings
# start from its defaults (the project's roles fill them in, so a person
# first confirms the roles the server guessed, as the confirmation screen
# asks); the page's main choice, such as the metric, is then picked at
# random from those the page offers, so that runs differ as real ones do.
# The pages with permutation tests are run on a rarefaction with a new
# random seed every time, so that their steps are always computed (999
# permutations); the others repeat with a few variations, as real ones do,
# and the server's cache of steps may answer them.
page_mix <- c(
  "stacked-bars" = 0.12, "heat-map" = 0.08, "reads" = 0.06, "alpha" = 0.15,
  "richness" = 0.05, "ordination" = 0.15, "distances" = 0.10, "group-tests" = 0.10,
  "da-test" = 0.07, "core" = 0.06, "explains" = 0.06 )

# Half the people work on each example project.
projects <- c("hmp50", "gems")

# Pages whose permutation tests are always computed afresh.
fresh_pages <- c("group-tests", "ordination")

# The pages an AI app runs: those that need no roles, since a tool call
# works on the saved project, whose roles nobody confirmed.
agent_pages <- c("stacked-bars", "ordination", "heat-map", "richness")

# A request for a page, from its schema (`/api/page/schema`): every step
# as the page opens, but the main choice of one step made at random among
# the recommended ones the project can use.
page_request <- function (schema, tree = TRUE, depth = NULL) {
  steps <- list()
  picks <- Filter(function (st) length(st$selector) == 1 && !isTRUE(st$optional), schema$steps)
  if (length(picks) > 0) {
    st     <- picks[[sample.int(length(picks), 1)]]
    param  <- Filter(function (p) identical(p$name, st$selector), st$params)
    if (length(param) == 1) {
      usable <- Filter(function (ch) !isTRUE(ch$blocked) && !isTRUE(ch$disabled) && identical(ch$tier, "recommended") &&
                         (tree || !isTRUE(ch$tree)) && !is.null(ch$id), param[[1]]$choices)
      if (length(usable) > 0) {
        ch <- usable[[sample.int(length(usable), 1)]]
        steps[[st$name]] <- stats::setNames(list(ch$id), st$selector)
      }
    }
  }
  out <- list(steps = if (length(steps)) steps else structure(list(), names = character(0)))
  if (schema$id %in% fresh_pages && identical(depth$route, "rarefy"))
    out$preparation <- list(depth = list(route = "rarefy", depth = depth$depth, seed = sample.int(1e6, 1)))
  out
}

# A person in a browser ---------------------------------------------------------

static_files <- character(0)

# The files a page load fetches: index.html names the style sheet and the
# first script, and each script names the scripts it imports.
discover_static <- function () {

  get <- function (path) {
    res <- curl::curl_fetch_memory(paste0(opt$base, path), handle = curl::new_handle(ssl_verifypeer = FALSE, ssl_verifyhost = FALSE))
    if (res$status_code != 200) stop("GET ", path, " answered ", res$status_code, call. = FALSE)
    rawToChar(res$content)
  }

  html  <- get("/")
  found <- unique(regmatches(html, gregexpr("/www/[A-Za-z0-9_./-]+", html))[[1]])
  todo  <- grep("\\.js$", found, value = TRUE)

  while (length(todo) > 0) {
    path    <- todo[[1]]
    todo    <- todo[-1]
    text    <- get(path)
    imports <- regmatches(text, gregexpr("from\\s+['\"](\\.{1,2}/[A-Za-z0-9_./-]+\\.js)['\"]", text))[[1]]
    imports <- sub("^from\\s+['\"]", "", sub("['\"]$", "", imports))
    for (import in imports) {
      full <- resolve_path(dirname(path), import)
      if (!full %in% found) { found <- c(found, full); todo <- c(todo, full) }
    }
  }

  found
}

# "/www/js/pages" and "../api.js" make "/www/js/api.js".
resolve_path <- function (dir, relative) {
  parts <- character(0)
  for (part in strsplit(paste0(dir, "/", relative), "/", fixed = TRUE)[[1]]) {
    if (part %in% c("", ".")) next
    if (part == "..") parts <- utils::head(parts, -1) else parts <- c(parts, part)
  }
  paste0("/", paste(parts, collapse = "/"))
}

new_person <- function (id, project) {
  person <- new.env()
  person$id      <- id
  person$project <- project
  person$cookie  <- NULL
  person$key     <- NULL
  person$biom    <- NULL   # BIOM from /api/session/init
  person$schemas <- list() # page schemas fetched so far, by page
  person$last    <- NULL   # the last page run: list(page, request, visit_id)
  person$steps   <- list() # the steps of a guided workflow still to run
  person
}

person_headers <- function (person) c(
  if (!is.null(person$cookie)) c(Cookie = paste0("auth_token=", person$cookie)),
  if (!is.null(person$key))    c("x-session-key" = person$key) )

# Start a session, as the page does when it loads. `then()` runs afterwards.
start_session <- function (person, then = function () NULL) {
  send(
    kind = "session init", method = "POST", url = paste0(opt$base, "/api/session/init"), who = person$id,
    body = list(access_key = person$project),
    headers = if (is.null(person$cookie)) character(0) else c(Cookie = paste0("auth_token=", person$cookie)),
    done = function (status, content, headers) {
      if (status == 200L) {
        cookie <- header_value(headers, "set-cookie")
        cookie <- cookie[startsWith(cookie, "auth_token=")]
        if (length(cookie) > 0) person$cookie <- sub("^auth_token=([^;]*).*$", "\\1", cookie[[1]])
        person$key     <- header_value(headers, "x-session-key")[[1]]
        person$biom    <- json_of(content)$BIOM
        person$schemas <- list()
      }
      then()
    })
}

# Load the page: index.html, every static file, the session and the schema.
# The time from the first request to the last answer is one "page load".
load_page <- function (person, then) {

  began   <- now()
  pending <- length(static_files) + 2L

  arrived <- function (...) {
    pending <<- pending - 1L
    if (pending > 0) return (invisible(NULL))
    records$rows[[length(records$rows) + 1L]] <- list(
      phase = phase, kind = "page load (whole)", who = person$id, sent = round(began, 3),
      status = if (is.null(person$key)) 0L else 200L, seconds = round(now() - began, 4),
      queue_ms = NA_real_, job_ms = NA_real_, bytes = NA_integer_ )
    then()
  }

  send("page", "GET", paste0(opt$base, "/", person$project), who = person$id, done = function (...) {
    for (path in static_files)
      send("static file", "GET", paste0(opt$base, path), who = person$id, done = arrived)
    send("schema", "POST", paste0(opt$base, "/api/schema"), body = "{}", headers = c("Content-Type" = "application/json"), who = person$id, done = arrived)
    start_session(person, arrived)
  })
}

# Confirm the roles the server guessed, as the confirmation screen does
# when a project is first opened: they go into the session's working copy.
confirm_roles <- function (person, then) {
  biom  <- person$biom
  state <- list(
    confirmed   = TRUE,
    data_type   = biom$state$data_type %||% "counts",
    roles       = biom$detected$roles %||% structure(list(), names = character(0)),
    preparation = list(depth = biom$state$preparation$depth) )
  send("project state", "POST", paste0(opt$base, "/api/project/state"), who = person$id,
       headers = person_headers(person), body = list(state = state),
       done = function (status, content, ...) {
         if (status == 200L) person$biom <- json_of(content)$BIOM %||% person$biom
         then()
       })
}

# The schema of a page, from the server the first time (as the browser
# asks when the page is opened), then `then(schema)`.
with_schema <- function (person, page, then) {
  if (!is.null(person$schemas[[page]])) return (then(person$schemas[[page]]))
  send("page schema", "POST", paste0(opt$base, "/api/page/schema"), who = person$id,
       headers = person_headers(person), body = list(page = page),
       done = function (status, content, ...) {
         schema <- if (status == 200L) json_of(content)$page
         if (!is.null(schema)) person$schemas[[page]] <- schema
         then(schema)
       })
}

# Run a page, asking every two seconds where the run stands while it is
# waiting or running, as the page does. A run that answers with what it
# still needs is counted with status 298.
run_page <- function (person, page, request, then, workflow = NULL, step = NULL) {

  running <- TRUE
  ask <- function () {
    if (!running) return (invisible(NULL))
    send("page status", "POST", paste0(opt$base, "/api/page/status"), who = person$id,
         headers = c(person_headers(person), "Content-Type" = "application/json"), body = "{}")
    after(2, ask)
  }
  after(2, ask)

  body <- list(page = page, request = request)
  if (!is.null(workflow)) body <- c(body, list(workflow = workflow, workflow_step = step))

  send(paste("run", page), "POST", paste0(opt$base, "/api/page/run"), who = person$id,
       headers = person_headers(person), body = body,
       done = function (status, content, ...) {
         running <<- FALSE
         reply <- if (status == 200L) json_of(content)
         if (length(reply$needs) > 0) {
           records$rows[[length(records$rows)]]$status <- 298L
           reply <- NULL
         }
         if (!is.null(reply)) person$last <- list(page = page, request = request, visit_id = reply$visit_id, workflow = workflow, step = step)
         then(status)
       })
}

# Keep the last result for the Report, then look at the Report's list.
keep_last <- function (person, then) {
  last <- person$last
  if (is.null(last)) return (then(200L))
  body <- list(page = last$page, request = last$request)
  if (!is.null(last$visit_id)) body$visit_id <- last$visit_id
  if (!is.null(last$workflow)) body <- c(body, list(workflow = last$workflow, workflow_step = last$step))
  send("report keep", "POST", paste0(opt$base, "/api/report/keep"), who = person$id,
       headers = person_headers(person), body = body,
       done = function (status, ...) {
         send("report list", "POST", paste0(opt$base, "/api/report/list"), who = person$id,
              headers = c(person_headers(person), "Content-Type" = "application/json"), body = "{}",
              done = function (status, ...) then(status))
       })
}

# Start the guided workflow "Compare groups" with the guessed groups: the
# list of workflows, its questions, then starting it, which gives the
# steps. The person's next actions run those steps.
start_workflow <- function (person, then) {
  group <- unlist(person$biom$detected$roles$group)[1]
  if (is.na(group %||% NA)) return (then(200L))
  hdr <- c(person_headers(person), "Content-Type" = "application/json")
  send("workflow list", "POST", paste0(opt$base, "/api/workflow/list"), who = person$id, headers = hdr, body = "{}", done = function (...) {
    send("workflow questions", "POST", paste0(opt$base, "/api/workflow/questions"), who = person$id,
         headers = person_headers(person), body = list(workflow = "compare-groups"), done = function (...) {
      send("workflow start", "POST", paste0(opt$base, "/api/workflow/start"), who = person$id,
           headers = person_headers(person), body = list(workflow = "compare-groups", answers = list(group = group, taxa = sample(c("yes", "no"), 1))),
           done = function (status, content, ...) {
             reply <- if (status == 200L) json_of(content)
             person$steps <- Filter(function (s) identical(s$status, "ready") || is.null(s$status), reply$steps %||% list())
             if (!is.null(reply$BIOM)) person$biom <- reply$BIOM
             then(status)
           })
    })
  })
}

# The next step of the guided workflow: say where the person is, open the
# step's page and run it with the settings the workflow worked out.
next_step <- function (person, then) {
  s <- person$steps[[1]]
  person$steps <- person$steps[-1]
  send("workflow progress", "POST", paste0(opt$base, "/api/workflow/progress"), who = person$id,
       headers = person_headers(person), body = list(workflow = "compare-groups", step = s$number))
  with_schema(person, s$page, function (schema) {
    run_page(person, s$page, s$request, then, workflow = "compare-groups", step = s$number)
  })
}

# One thing a person does on a project page, then `then()`.
act <- function (person, then) {

  if (is.null(person$key)) return (start_session(person, function () {
    if (is.null(person$key)) then() else confirm_roles(person, then)
  }))

  retry_session <- function (status) {
    # 401: the session is gone (it was replaced at sign-in). Start another.
    if (status == 401L) { person$key <- NULL }
    then()
  }

  if (length(person$steps) > 0) return (next_step(person, retry_session))

  tree <- isTRUE(person$biom$tree)
  r    <- runif(1)

  if (r < 0.70) {
    page <- sample(names(page_mix), 1, prob = page_mix)
    with_schema(person, page, function (schema) {
      if (is.null(schema)) return (then())
      run_page(person, page, page_request(schema, tree, person$biom$state$preparation$depth), retry_session)
    })
  } else if (r < 0.78) {
    keep_last(person, retry_session)
  } else if (r < 0.81) {
    send("report view", "POST", paste0(opt$base, "/api/report/view"), who = person$id,
         headers = person_headers(person), body = list(tried = TRUE),
         done = function (status, ...) retry_session(status))
  } else if (r < 0.85 && !is.null(person$last)) {
    send("page download", "POST", paste0(opt$base, "/api/page/download"), who = person$id,
         headers = person_headers(person), body = list(page = person$last$page, request = person$last$request, what = "tables"),
         done = function (status, ...) retry_session(status))
  } else if (r < 0.92) {
    table <- sample(c("metadata", "taxonomy"), 1)
    send(
      kind = paste("table", table), method = "POST", url = paste0(opt$base, "/api/", table, "/table"), who = person$id,
      headers = person_headers(person),
      body = list(draw = 1, start = sample(0:3, 1) * 25, length = 25),
      done = function (status, ...) retry_session(status) )
  } else {
    start_workflow(person, retry_session)
  }
}

# Browse until `until` (seconds on this script's clock): act, think, repeat.
browse <- function (person, until, left) {
  step <- function () {
    if (now() >= until) return (left())
    act(person, function () after(rexp(1, 1 / opt$think), step))
  }
  step()
}


# Phases -----------------------------------------------------------------------

people <- list()

# Everyone opens the page within ten seconds, then browses.
phase_browse <- function (seconds) {

  phase <<- "browse"
  until <- now() + seconds
  gone  <- 0L

  for (i in seq_len(opt$users)) local({
    person <- new_person(i, projects[[1L + (i %% length(projects))]])
    people[[i]] <<- person
    after(runif(1, 0, min(10, seconds / 4)), function () {
      load_page(person, function () {
        go <- function () browse(person, until, function () gone <<- gone + 1L)
        if (is.null(person$key)) go() else confirm_roles(person, go)
      })
    })
  })

  # Something only this script knows the time of: does the server still
  # answer quickly while its workers are busy? A request no worker is
  # needed for, every half second.
  probe <- new_person(0L, "hmp50")
  start_session(probe, function () {
    beat <- function () {
      if (now() >= until) return (invisible(NULL))
      send("heartbeat (probe)", "POST", paste0(opt$base, "/api/session/heartbeat"), body = "{}",
           headers = c(person_headers(probe), "Content-Type" = "application/json"), who = 0L)
      after(0.5, beat)
    }
    beat()
  })

  # Part-way through, one more person starts many jobs at once: the
  # tables of a page, downloaded, which do not replace each other as a
  # tab's runs do.
  if (opt$flood > 0) after(seconds / 2, function () {
    flooder <- new_person(-1L, "hmp50")
    start_session(flooder, function () {
      for (i in seq_len(opt$flood)) {
        metric <- sample(c("bray", "jaccard", "euclidean", "manhattan"), 1)
        send("flood download", "POST", paste0(opt$base, "/api/page/download"), who = -1L,
             headers = person_headers(flooder),
             body = list(page = "ordination", request = list(steps = list(dist = list(metric = metric))), what = "tables"))
      }
    })
  })

  run_until(function () gone >= opt$users && now() >= until)
  # Let the stragglers finish (a queued plot, the flood).
  run_until(function () length(curl::multi_list(pool)) == 0 || now() >= until + 120)
}


# AI apps: each calls run_page several times at once, waits for all the
# answers, and does it again. They do not sign in: on a server with
# accounts they are callers who have not, as a browser is before it signs
# in, and their jobs count against their address together. Every answer
# carries the figure as a PNG. They speak revision 2026-07-28, which has
# no sessions; running a page keeps nothing, so it needs no guest, and
# its results carry no guest_id to send back (R/mcp-session.R).
phase_agents <- function () {

  phase <<- "agents"
  left  <- opt$agents

  mcp_call <- function (id, agent, done) {
    arguments <- list(
      project = "hmp50",
      page    = sample(agent_pages, 1),
      request = structure(list(), names = character(0)) )
    send(
      kind = "mcp run_page", method = "POST", url = paste0(opt$base, "/mcp"), who = agent,
      headers = c("MCP-Protocol-Version" = "2026-07-28", "Mcp-Method" = "tools/call", "Mcp-Name" = "run_page"),
      body = list(jsonrpc = "2.0", id = id, method = "tools/call", params = list(
        name = "run_page", arguments = arguments,
        `_meta` = list(
          "io.modelcontextprotocol/protocolVersion"    = "2026-07-28",
          "io.modelcontextprotocol/clientInfo"         = list(name = "atima-loadtest", version = "1.0"),
          "io.modelcontextprotocol/clientCapabilities" = structure(list(), names = character(0)) ))),
      done = function (status, content, ...) {
        # A refusal (a full queue, too many at once) is a result that says so.
        result <- json_of(content)$result
        if (status == 200L && isTRUE(result$isError))
          records$rows[[length(records$rows)]]$status <- 299L
        done()
      })
  }

  for (a in seq_len(opt$agents)) local({
    agent <- 1000L + a
    round <- function (r) {
      if (r > opt$rounds) { left <<- left - 1L; return (invisible(NULL)) }
      waiting <- opt$calls
      for (i in seq_len(opt$calls))
        mcp_call(i, agent, function () {
          waiting <<- waiting - 1L
          if (waiting == 0) after(1, function () round(r + 1L))
        })
    }
    round(1L)
  })

  run_until(function () left == 0)
}


# People sign in, all at once, through the mock provider (whose answer can
# be made slow: MOCK_DELAY), while a probe keeps asking the server something
# quick. If sign-in holds the server up, the probe's times show it.
phase_signin <- function () {

  phase <<- "signin"
  left  <- opt$signins
  stop_probe <- FALSE

  probe <- new_person(0L, "hmp50")
  start_session(probe, function () {
    beat <- function () {
      if (stop_probe) return (invisible(NULL))
      send("heartbeat (probe)", "POST", paste0(opt$base, "/api/session/heartbeat"), body = "{}",
           headers = c(person_headers(probe), "Content-Type" = "application/json"), who = 0L)
      after(0.2, beat)
    }
    beat()
  })

  location <- function (headers) header_value(headers, "location")[[1]]
  path_of  <- function (url) sub("^[a-z]+://[^/]+", "", url)

  sign_in <- function (i) {

    person  <- new_person(2000L + i, "hmp50")
    finish  <- function () left <<- left - 1L

    start_session(person, function () {
      send("sign-in: start", "GET", paste0(opt$base, "/auth/login?return_to=/"), who = person$id,
           headers = person_headers(person)["Cookie"], done = function (status, content, headers) {

        if (status != 302L) return (finish())

        login  <- header_value(headers, "set-cookie")
        login  <- sub("^oidc_login=([^;]*).*$", "\\1", login[startsWith(login, "oidc_login=")][[1]])
        target <- paste0(opt$issuer, path_of(location(headers)), "&as=load-test-", i)

        send("sign-in: provider page", "GET", target, who = person$id, done = function (status, content, headers) {

          if (status != 302L) return (finish())

          # Back to atima, which now asks the provider for the token.
          send("sign-in: callback", "GET", paste0(opt$base, path_of(location(headers))), who = person$id,
               headers = c(Cookie = paste0("auth_token=", person$cookie, "; oidc_login=", login)),
               done = function (...) finish() )
        })
      })
    })
  }

  after(3, function () for (i in seq_len(opt$signins)) sign_in(i))

  run_until(function () left == 0)
  after(3, function () stop_probe <<- TRUE)
  run_until(function () stop_probe && length(curl::multi_list(pool)) == 0)
}


# Results ----------------------------------------------------------------------

summarise <- function (rows) {

  table <- do.call(rbind, lapply(rows, function (r) as.data.frame(r, stringsAsFactors = FALSE)))
  parts <- split(table, list(table$phase, table$kind), drop = TRUE, sep = "\r")

  q <- function (x, p) if (all(is.na(x))) NA_real_ else round(unname(stats::quantile(x, p, na.rm = TRUE)), 3)

  summary <- do.call(rbind, lapply(parts, function (part) {
    ok <- part[part$status %in% c(200L, 302L, 304L), ]
    data.frame(
      phase     = part$phase[[1]],
      request   = part$kind[[1]],
      n         = nrow(part),
      ok        = nrow(ok),
      other     = paste(sprintf("%s x%d", names(table(part$status[!part$status %in% c(200L, 302L, 304L)])), as.integer(table(part$status[!part$status %in% c(200L, 302L, 304L)]))), collapse = ", "),
      p50_s     = q(ok$seconds, 0.50),
      p90_s     = q(ok$seconds, 0.90),
      p95_s     = q(ok$seconds, 0.95),
      p99_s     = q(ok$seconds, 0.99),
      max_s     = q(ok$seconds, 1),
      wait_p50_s = round(q(ok$queue_ms, 0.50) / 1000, 3),
      wait_p95_s = round(q(ok$queue_ms, 0.95) / 1000, 3),
      wait_max_s = round(q(ok$queue_ms, 1) / 1000, 3),
      run_p50_s  = round(q(ok$job_ms, 0.50) / 1000, 3),
      run_p95_s  = round(q(ok$job_ms, 0.95) / 1000, 3),
      stringsAsFactors = FALSE )
  }))

  summary <- summary[order(match(summary$phase, c("browse", "agents", "signin")), summary$request), ]
  rownames(summary) <- NULL

  list(table = table, summary = summary)
}


# Run --------------------------------------------------------------------------

message("Load test '", opt$label, "' against ", opt$base, " (", opt$mode, ")")

static_files <- discover_static()
message("A page load is index.html, ", length(static_files), " static files, the session and the schema.")

if (opt$users > 0 && opt$minutes > 0) {
  message("Browsing: ", opt$users, " people for ", opt$minutes, " minutes, about one action every ", opt$think, " s each.")
  phase_browse(opt$minutes * 60)
}

if (opt$agents > 0) {
  message("AI apps: ", opt$agents, " x ", opt$rounds, " rounds of ", opt$calls, " run_page calls at once.")
  phase_agents()
}

if (opt$mode == "shared" && opt$signins > 0 && nzchar(opt$issuer)) {
  message("Signing in: ", opt$signins, " people at once.")
  phase_signin()
}

result  <- summarise(records$rows)
elapsed <- now()

dir.create(opt$out, recursive = TRUE, showWarnings = FALSE)
stem <- file.path(opt$out, paste0(format(started, "%Y%m%dT%H%M%SZ", tz = "UTC"), "-", gsub("[^A-Za-z0-9_-]+", "-", opt$label)))

writeLines(con = paste0(stem, ".json"), jsonlite::toJSON(pretty = TRUE, auto_unbox = TRUE, na = "null", digits = NA, list(
  label        = opt$label,
  started_utc  = format(started, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  seconds      = round(elapsed),
  options      = opt,
  static_files = length(static_files),
  requests     = nrow(result$table),
  summary      = result$summary )))

con <- gzfile(paste0(stem, ".requests.csv.gz"), "w")
utils::write.csv(result$table, con, row.names = FALSE)
close(con)

options(width = 250)
print(result$summary, row.names = FALSE)
message("\nWritten: ", stem, ".json and .requests.csv.gz")
