# Helpers for the tests of guided workflows (`R/workflows.R`).


# hmp50 as a low-biomass study would have it: eight extraction blanks
# (`Sample Type`), the DNA concentration of each sample (`DNA ng/ul`, lower
# for the blanks) and the plate it was extracted on (`Plate`). The blanks'
# counts are a thin mix of two samples' and a few contaminant features.
# Written as a BIOM file; returns its path.
controls_biom_file <- function (env = parent.frame()) {

  biom <- withCallingHandlers(rbiom::hmp50$clone(), warning = function (w) {
    if (grepl("native encoding|translated to UTF-8", conditionMessage(w))) invokeRestart("muffleWarning") })

  md <- as.data.frame(biom$metadata)
  n  <- nrow(md)
  blanks <- seq(3L, n, length.out = 8L) |> round() |> as.integer()
  withr::with_seed(2, {
    md[['Sample Type']] <- ifelse(seq_len(n) %in% blanks, "Blank", "Sample")
    md[['DNA ng/ul']]   <- round(ifelse(seq_len(n) %in% blanks, stats::runif(n, 0.05, 0.4), stats::runif(n, 2, 30)), 2)
    md[['Plate']]       <- rep(c("Plate 1", "Plate 2"), length.out = n)
  })
  biom$metadata <- md

  # The blanks: a few features, shared, at low counts.
  counts <- as.matrix(biom$counts)
  withr::with_seed(3, {
    contam <- sample(rownames(counts), 12L)
    for (j in blanks) {
      counts[, j] <- 0
      counts[contam, j] <- stats::rpois(length(contam), 40)
    }
    # The contaminants turn up in the real samples too, more where there
    # was less DNA.
    for (j in setdiff(seq_len(n), blanks))
      counts[contam, j] <- counts[contam, j] + stats::rpois(length(contam), 300 / md[['DNA ng/ul']][j])
  })
  biom$counts <- counts

  file <- withr::local_tempfile(fileext = ".biom", .local_envir = env)
  rbiom::write_biom(biom, file, format = "json")
  file
}


# A session on that project, with these roles confirmed.
local_controls_project <- function (roles = list(), ..., env = parent.frame()) {
  op   <- local_open_project(env)
  resp <- op$upload(controls_biom_file(env), "controls.biom")
  if (resp$status != 200L) stop("upload answered ", resp$status, ": ", response_json(resp)$error$message)
  r5_set_state(op, list(confirmed = TRUE, roles = roles, ...))
  op
}


# A session on the second demo project, gems.
local_gems_project <- function (env = parent.frame()) {
  op   <- local_open_project(env)
  resp <- handle_request(fake_request("POST", "/api/session/init", list(access_key = "gems")), op$app)
  if (resp$status != 200L) stop("session init answered ", resp$status)
  op$session <- list(
    auth_token  = sub("^auth_token=([A-Za-z0-9]+);.*$", "\\1", resp$headers[['Set-Cookie']]),
    session_key = resp$headers[['x-session-key']] )
  session <- op$session
  app     <- op$app
  op$BIOM <- response_json(resp)$BIOM
  op$post <- function (path, args = list()) handle_request(fake_request("POST", path, args, session), app)
  op
}


# A workflow's response, as the browser has it.
workflow_post <- function (op, path, args = list()) {
  resp <- op$post(path, args)
  body <- response_json(resp)
  if (resp$status != 200L) stop(path, " answered ", resp$status, ": ", body$error$message)
  body
}


# Start a workflow with these answers and run each of its steps as the
# stepper does, keeping each step's result for the Report. Returns the
# started workflow, with each step's `ran`: the page run's body.
workflow_run_through <- function (op, workflow, answers = NULL, run = NULL) {
  started <- workflow_post(op, "/api/workflow/start", c(list(workflow = workflow), if (!is.null(answers)) list(answers = answers)))
  for (i in seq_along(started$steps)) {
    s <- started$steps[[i]]
    workflow_post(op, "/api/workflow/progress", list(workflow = workflow, step = s$number))
    if (!identical(s$status, "ready")) next
    # `run`: only the steps whose numbers are given run (the others are
    # resolved, as the browser would show them, but not computed).
    if (!is.null(run) && !i %in% run) next
    ran <- workflow_post(op, "/api/page/run", list(page = s$page, request = s$request, workflow = workflow, workflow_step = s$number))
    if (!is.null(ran$visit_id))
      workflow_post(op, "/api/report/keep", list(page = s$page, request = s$request, visit_id = ran$visit_id, workflow = workflow, workflow_step = s$number))
    started$steps[[i]]$ran <- ran
  }
  workflow_post(op, "/api/workflow/progress", list(workflow = workflow, step = started$steps[[length(started$steps)]]$number, finished = TRUE))
  started
}


# The open session's project summary and state in force, as the workflow
# handlers see them.
workflow_context_of <- function (op) {
  row <- DBI::dbGetQuery(op$DB, paste(
    "SELECT d.bf_id, d.state FROM sessions s JOIN drafts d ON d.draft_id = s.draft_id",
    "WHERE s.session_key = ?"), params = list(op$session$session_key))
  summary <- memo_get(list(MEMO = op$REQ$MEMO, SESSION = list(bf_id = row$bf_id)))
  if (is.null(summary)) stop("the project's summary is not in memory")
  list(summary = summary, state = state_effective(state_parse(row$state), summary[['detected']]))
}


# A shipped workflow, as read from its file (not checked), to break.
workflow_raw <- function (id) {
  jsonlite::fromJSON(system.file("workflows", paste0(id, ".json"), package = "atima"), simplifyVector = FALSE)
}


# The draft of the open session.
workflow_draft_of <- function (op) {
  DBI::dbGetQuery(op$DB, "SELECT d.draft_id, d.project_id FROM sessions s JOIN drafts d ON d.draft_id = s.draft_id WHERE s.session_key = ?",
                  params = list(op$session$session_key))
}
