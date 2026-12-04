# The analysis tools (R/mcp-pages.R): the pages, the guided workflows and the
# Report, through the MCP endpoint. Each is its browser route under another
# name, so these tests compare a tool's answer with the route's, and check
# that the route's rules (permission, checks, needs, usage, visit log) hold.


# A refusal; returns its message.
expect_tool_refusal <- function (result, pattern = NULL) {
  expect_true(result$isError)
  if (!is.null(pattern)) expect_match(result$content[[1]]$text, pattern)
  invisible(result$content[[1]]$text)
}

# A copy of hmp50 that the local owner edits; returns its key.
own_copy <- function (mcp, title = "My copy of hmp50") {
  result <- mcp$call("copy_project", list(project = "hmp50", title = title))
  expect_false(result$isError)
  result$structuredContent$project
}

project_row <- function (DB, key) {
  db_query(DB, "SELECT * FROM projects WHERE access_key = ? OR public_key = ?", "TPRow", list(key, key))
}

# A value through JSON and back, as a client reads a result.
json_round <- function (x) jsonlite::fromJSON(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA)), simplifyVector = FALSE)

visits_of <- function (DB, project_id) {
  db_query(DB, "SELECT * FROM page_visits WHERE project_id = ? ORDER BY visit_id", "TVis", list(project_id), simplify = FALSE)
}

# A request that makes the Compare page run on hmp50: its test needs groups.
alpha_request <- list(steps = list(test = list(groups = "Body Site")))


test_that("the analysis tools are declared like their routes", {

  tools  <- mcp_tool_table()
  routes <- stats::setNames(route_table(), vapply(route_table(), function (r) r$path, ""))

  # Reading, running and downloading need what their routes need; what
  # changes the saved project needs editing rights and the app's leave to
  # change data, since a tool call has no working copy.
  expected <- list(
    list_pages        = c("session", "read"),
    describe_page     = c("viewer", "read",  "/api/page/schema"),
    run_page          = c("viewer", "read",  "/api/page/run"),
    download_page     = c("viewer", "read",  "/api/page/download"),
    list_workflows    = c("viewer", "read",  "/api/workflow/list"),
    describe_workflow = c("viewer", "read",  "/api/workflow/questions"),
    list_report       = c("viewer", "read",  "/api/report/list"),
    download_report   = c("viewer", "read",  "/api/report/download"),
    set_project_state = c("editor", "write", "/api/project/state"),
    start_workflow    = c("editor", "write", "/api/workflow/start"),
    keep_result       = c("editor", "write", "/api/report/keep"),
    remove_result     = c("editor", "write", "/api/report/remove") )

  for (name in names(expected)) {
    t <- tools[[name]]
    expect_identical(t$permission, expected[[name]][[1]], info = name)
    expect_identical(t$scope, expected[[name]][[2]], info = name)
    expect_identical(t$read_only, expected[[name]][[2]] == "read", info = name)
    if (length(expected[[name]]) == 3) expect_true(expected[[name]][[3]] %in% names(routes), info = name)
  }

  # The same argument checks as the routes: the request, the state, the page.
  for (name in c("run_page", "download_page", "keep_result")) {
    expect_identical(tools[[name]]$args$request$type, routes[["/api/page/run"]]$args$request$type)
    expect_identical(tools[[name]]$args$page$type, "choice")
  }
  expect_identical(tools$set_project_state$args$state$type, routes[["/api/project/state"]]$args$state$type)

  # The usage record is the route's: a run is a plot of its page, a
  # download a download.
  expect_identical(tools$run_page$usage, routes[["/api/page/run"]]$usage)
  expect_identical(tools$run_page$usage_fn, routes[["/api/page/run"]]$usage_fn)
  expect_identical(tools$download_page$usage, routes[["/api/page/download"]]$usage)
  expect_identical(tools$download_report$usage, routes[["/api/report/download"]]$usage)

  # The instructions say in which order to use them.
  expect_match(mcp_instructions, "describe_project.*describe_page.*run_page.*keep_result")
  expect_match(tools$run_page$description, "needs", fixed = TRUE)
  expect_match(tools$start_workflow$description, "roles_set", fixed = TRUE)
})


test_that("describe_page gives exactly what the browser gets from /api/page/schema", {

  mcp <- local_mcp()

  result <- mcp$call("describe_page", list(project = "hmp50", page = "ordination"))
  expect_false(result$isError)
  page <- result$structuredContent$page

  # The browser's answer, made directly from the same summary and state.
  summary  <- mcp$REQ$MEMO[[ls(mcp$REQ$MEMO)[[1]]]]
  state    <- state_effective(list(), summary$detected)
  expected <- json_round(page_schema_json(page_schema("ordination", summary, state)))
  expect_identical(json_round(page), expected)

  # Choices carry mieco's notes on when to use them.
  dist    <- Filter(function (s) s$name == "dist", page$steps)[[1]]
  metric  <- Filter(function (c) c$name == "metric", dist$params)[[1]]
  choices <- metric$choices
  expect_true(any(vapply(choices, function (c) identical(c$tier, "recommended"), logical(1))))
  expect_true(any(vapply(choices, function (c) is.character(c$use_when) && nzchar(c$use_when), logical(1))))

  # For data that are not counts, choices that need counts are disabled,
  # with the reason.
  key   <- own_copy(mcp)
  state <- mcp$call("describe_project", list(project = key))$structuredContent$state
  state$data_type <- "proportions"
  state$preparation$depth <- list(route = "as_is")
  expect_false(mcp$call("set_project_state", list(project = key, state = state))$isError)

  page    <- mcp$call("describe_page", list(project = key, page = "alpha"))$structuredContent$page
  alpha   <- Filter(function (s) s$name == "alpha", page$steps)[[1]]
  metric  <- Filter(function (c) c$name == "metric", alpha$params)[[1]]
  off     <- Filter(function (c) !is.null(c$disabled), metric$choices)
  expect_gt(length(off), 0)
  expect_true(all(vapply(off, function (c) is.character(c$disabled) && nzchar(c$disabled), logical(1))))

  # A page the project cannot use says why.
  unmet <- mcp$call("describe_page", list(project = "hmp50", page = "contaminants"))$structuredContent$page$unmet
  expect_true(is.character(unmet) && nzchar(unmet))
})


test_that("list_pages lists every page, and with a project why it cannot use some", {

  mcp <- local_mcp()

  all <- mcp$call("list_pages")$structuredContent
  ids <- unlist(lapply(all$areas, function (a) vapply(a$pages, function (p) p$id, "")))
  expect_setequal(ids, names(page_registry()))
  expect_null(all$areas[[1]]$pages[[1]]$unmet)

  # Nothing has shown hmp50 yet: its summary is fetched first.
  expect_length(ls(mcp$REQ$MEMO), 0)
  data  <- mcp$call("list_pages", list(project = "hmp50"))$structuredContent
  pages <- stats::setNames(unlist(lapply(data$areas, `[[`, "pages"), recursive = FALSE), ids)

  expect_null(pages$ordination$unmet)
  expect_match(pages$contaminants$unmet, "control", ignore.case = TRUE)
  expect_match(pages$volatility$unmet, "subject|time", ignore.case = TRUE)

  expect_tool_refusal(mcp$call("list_pages", list(project = "nosuchkey")), "no project with that key")
})


test_that("run_page answers a request with missing settings with what to set, not an error", {

  mcp <- local_mcp()

  result <- mcp$call("run_page", list(project = "hmp50", page = "alpha", request = json_empty()))
  expect_false(result$isError)

  data <- result$structuredContent
  expect_length(result$content, 1L)       # no image
  expect_length(data$needs, 1L)
  expect_identical(data$needs[[1]][c("step", "param")], list(step = "test", param = "groups"))
  expect_match(data$needs[[1]]$message, "Groups")
  expect_match(data$note, "Nothing was run")
  expect_match(data$preparation, "rarefied to 1,183")

  # The same answer as the browser's route.
  REQ <- mcp$REQ
  REQ$SESSION <- tool_session(REQ, list(user_id = local_owner(REQ$DB), scope = oauth_scopes), "hmp50", "viewer")
  route <- api_page_run(REQ, "alpha", check_page_request("alpha", list(), memo_get(REQ), state_effective(list(), memo_get(REQ)$detected)))
  expect_identical(json_round(data$needs), json_round(route$needs))

  # A request the checks refuse is refused, in the browser's words.
  bad <- mcp$call("run_page", list(project = "hmp50", page = "alpha", request = list(steps = list(alpha = list(metric = "no_such_metric")))))
  expect_tool_refusal(bad, "^Argument 'request'")
})


test_that("run_page returns the figure, bounded tables, the Methods and the R code", {

  mcp <- local_mcp()

  result <- mcp$call("run_page", list(project = "hmp50", page = "alpha", request = alpha_request, image = list(width = 600)))
  expect_false(result$isError)

  # The figure first, as a PNG of the size asked for (the page's aspect).
  image <- result$content[[1]]
  expect_identical(image[c("type", "mimeType")], list(type = "image", mimeType = "image/png"))
  png <- jsonlite::base64_dec(image$data)
  expect_identical(png[1:4], as.raw(c(0x89, 0x50, 0x4e, 0x47)))
  expect_identical(readBin(png[17:24], "integer", n = 2, size = 4, endian = "big"), c(600L, as.integer(round(600 / page_def("alpha")$aspect))))

  data <- result$structuredContent
  expect_identical(data$page, "alpha")
  expect_identical(data$label, "Compare")
  expect_identical(png, readBin(mcp_file(mcp, data$image_url), "raw", 1e7))
  expect_match(data$methods$text, "Kruskal", fixed = TRUE)
  expect_gt(length(data$methods$references), 0)
  expect_match(data$code, "library(mieco)", fixed = TRUE)
  expect_match(data$code, "http://127.0.0.1:8080/hmp50/full.", fixed = TRUE)
  expect_identical(vapply(data$tables, function (t) t$table, 1L), seq_along(data$tables))

  # A large table is cut, and says how to get the rest.
  dist   <- mcp$call("run_page", list(project = "hmp50", page = "distances", request = json_empty()))$structuredContent
  matrix <- dist$tables[[1]]
  expect_gt(matrix$n_rows, mcp_table_rows)
  expect_length(matrix$rows, mcp_table_rows)
  expect_match(matrix$note, "download_page")
  # (Distances are one row per pair; a table of the samples' proportions is
  # wide.)
  wide <- mcp$call("run_page", list(project = "hmp50", page = "stacked-bars", request = json_empty()))$structuredContent$tables[[1]]
  expect_length(wide$columns, mcp_table_cols)
  expect_length(wide$rows[[1]], mcp_table_cols)
  expect_gt(wide$n_columns, mcp_table_cols)

  # Which the download gives whole, from the cache.
  csv <- mcp$call("download_page", list(project = "hmp50", page = "distances", request = json_empty(), what = "table", table = 1L))$structuredContent
  df  <- utils::read.csv(mcp_file(mcp, csv$download_url), check.names = FALSE)
  expect_identical(nrow(df), matrix$n_rows)
  expect_identical(ncol(df), matrix$n_columns)

  zip <- mcp$call("download_page", list(project = "hmp50", page = "alpha", request = alpha_request, what = "zip"))$structuredContent
  expect_true(all(c("compare.png", "compare.svg", "compare.pdf", "compare.R", "methods.txt", "README.txt") %in%
                  basename(zip::zip_list(mcp_file(mcp, zip$download_url))$filename)))

  # An image too large for a tool result is refused.
  expect_tool_refusal(mcp$call("run_page", list(project = "hmp50", page = "alpha", request = alpha_request, image = list(width = 5000))), "^Argument 'image'")
})


test_that("a page run is in the project's visit log only when the caller could change the project", {

  mcp <- local_mcp()

  # A public example: nothing of the caller's goes into its log.
  mcp$call("run_page", list(project = "hmp50", page = "alpha", request = alpha_request))
  expect_identical(db_query(mcp$DB, "SELECT COUNT(*) FROM page_visits", "TV1"), 0L)

  key <- own_copy(mcp)
  id  <- project_row(mcp$DB, key)$project_id

  ran <- mcp$call("run_page", list(project = key, page = "alpha", request = alpha_request, workflow = "compare-groups", workflow_step = 3L))$structuredContent
  log <- visits_of(mcp$DB, id)
  expect_identical(nrow(log), 1L)
  expect_identical(ran$visit_id, log$visit_id)
  expect_identical(log$outcome, "ran")
  expect_identical(log$workflow, "compare-groups")
  expect_identical(log$workflow_step, 3L)

  # A needs answer is no entry; a failure is one, with its message.
  mcp$call("run_page", list(project = key, page = "alpha", request = json_empty()))
  expect_identical(nrow(visits_of(mcp$DB, id)), 1L)

  local_mocked_bindings(work_page = function (...) stop_user("This method could not be fitted to these data."))
  failed <- mcp$call("run_page", list(project = key, page = "alpha", request = list(steps = list(test = list(groups = "Sex")))))
  expect_tool_refusal(failed, "could not be fitted")
  log <- visits_of(mcp$DB, id)
  expect_identical(log$outcome, c("ran", "failed"))
  expect_match(log$message[[2]], "could not be fitted")

  # The log belongs to the project: a tab that opens it gets a copy.
  draft <- create_draft(mcp$DB, id)
  expect_identical(db_query(mcp$DB, "SELECT COUNT(*) FROM page_visits WHERE draft_id = ?", "TV2", list(draft)), 2L)
})


test_that("describe_project gives the project's state as set_project_state takes it, and what was detected", {

  mcp  <- local_mcp()
  data <- mcp$call("describe_project", list(project = "hmp50"))$structuredContent

  expect_identical(data$state$data_type, "counts")
  expect_false(data$state$confirmed)
  expect_identical(data$state$preparation$depth, list(route = "rarefy", depth = 1183L, seed = 0L))
  expect_identical(data$detected$data_type, "counts")
  expect_identical(data$detected$depth, 1183L)
  expect_identical(data$detected$roles$subject, NULL)
  expect_true("Body Site" %in% unlist(data$detected$roles$group))
  expect_identical(data$detected$columns$Sex, "categorical")
  expect_match(data$note, "Nothing about this project has been confirmed")
})


test_that("set_project_state makes the route's checks and changes only a project the caller edits", {

  mcp <- local_mcp()
  key <- own_copy(mcp)
  id  <- project_row(mcp$DB, key)$project_id

  # Not a project the caller can change.
  state <- mcp$call("describe_project", list(project = "hmp50"))$structuredContent$state
  expect_tool_refusal(mcp$call("set_project_state", list(project = "hmp50", state = state)), "permission to change")

  # The route's check, in the route's words, with nothing changed.
  bad <- state
  bad$roles <- list(group = list("No such column"))
  refused <- expect_tool_refusal(mcp$call("set_project_state", list(project = key, state = bad)))
  expect_identical(refused, tryCatch(check_state(bad, mcp$REQ$MEMO[[ls(mcp$REQ$MEMO)[[1]]]]), error = function (e) {
    paste0("Argument 'state' ", conditionMessage(e), ".") }))
  expect_identical(project_row(mcp$DB, key)$state, "{}")
  expect_identical(nrow(db_query(mcp$DB, "SELECT * FROM app_changes WHERE tool = 'set_project_state'", "TC1", simplify = FALSE)), 0L)

  # The summary is fetched first when the main process does not have it.
  rm(list = ls(mcp$REQ$MEMO), envir = mcp$REQ$MEMO)
  good <- state
  good$confirmed <- TRUE
  good$roles <- list(group = list("Body Site"), covariates = list("Age"))
  good$preparation$rank <- "Genus"
  result <- mcp$call("set_project_state", list(project = key, state = good))
  expect_false(result$isError)

  data <- result$structuredContent
  expect_true(data$changed)
  expect_setequal(vapply(data$roles_set, `[[`, "", "role"), c("group", "covariates"))
  expect_match(data$change, "Genus")

  stored <- jsonlite::fromJSON(project_row(mcp$DB, key)$state)
  expect_identical(stored$roles$group, "Body Site")
  expect_identical(stored$preparation$rank, "Genus")
  expect_identical(nrow(db_query(mcp$DB, "SELECT * FROM app_changes WHERE tool = 'set_project_state'", "TC2", simplify = FALSE)), 1L)

  # Pages now take their defaults from the roles: the test has its groups.
  ran <- mcp$call("run_page", list(project = key, page = "alpha", request = json_empty()))$structuredContent
  expect_null(ran$needs)
  expect_match(ran$preparation, "^Genus")
})


test_that("a workflow can be listed, worked out from answers, started and walked through run_page", {

  mcp <- local_mcp()

  listed <- mcp$call("list_workflows", list(project = "hmp50"))$structuredContent
  flows  <- stats::setNames(listed$workflows, vapply(listed$workflows, `[[`, "", "id"))
  expect_setequal(names(flows), names(workflows()))
  expect_true(flows[["compare-groups"]]$met)
  for (f in flows) expect_identical(f$met, length(f$missing) == 0L, info = f$id)

  # Worked out from answers, without storing anything.
  before <- project_row(mcp$DB, "hmp50")$state
  data   <- mcp$call("describe_workflow", list(project = "hmp50", workflow = "compare-groups",
                     answers = list(group = "Body Site", taxa = "no")))$structuredContent
  expect_identical(project_row(mcp$DB, "hmp50")$state, before)
  expect_identical(db_query(mcp$DB, "SELECT COUNT(*) FROM workflow_runs", "TW1"), 0L)
  expect_identical(vapply(data$roles_to_set, `[[`, "", "said"), "sample groups: Body Site")
  expect_match(data$note, "start_workflow")
  expect_true(all(c("group", "subject", "taxa") %in% vapply(data$asks, `[[`, "", "id")))

  steps <- data$steps
  expect_false("da-test" %in% vapply(steps, `[[`, "", "page"))     # taxa: no
  for (s in steps) {
    expect_true(nzchar(s$say))
    expect_null(s$settings)
    expect_true(is.list(s$request))
  }

  # The same steps the route resolves for those answers.
  summary <- memo_get(local({ R <- mcp$REQ; R$SESSION <- list(bf_id = project_row(mcp$DB, "hmp50")$bf_id); R }))
  got     <- workflow_answers_check(workflow_get("compare-groups"), list(group = "Body Site", taxa = "no"), summary, state_effective(list(), summary$detected))
  route   <- workflow_resolve(workflow_get("compare-groups"), summary, state_effective(got$state, summary$detected), got$answers)
  expect_identical(json_round(lapply(steps, `[[`, "request")), json_round(lapply(lapply(route, workflow_step_json), `[[`, "request")))

  # Starting it stores the roles, so it needs a project the caller edits.
  expect_tool_refusal(mcp$call("start_workflow", list(project = "hmp50", workflow = "compare-groups", answers = list(group = "Body Site"))), "permission to change")

  key     <- own_copy(mcp)
  id      <- project_row(mcp$DB, key)$project_id
  started <- mcp$call("start_workflow", list(project = key, workflow = "compare-groups", answers = list(group = "Body Site", taxa = "no")))
  expect_false(started$isError)
  data <- started$structuredContent

  expect_identical(vapply(data$roles_set, `[[`, "", "said"), "sample groups: Body Site")
  expect_match(data$change, "sample groups: Body Site", fixed = TRUE)
  stored <- jsonlite::fromJSON(project_row(mcp$DB, key)$state)
  expect_true(stored$confirmed)
  expect_identical(stored$roles$group, "Body Site")
  run <- db_query(mcp$DB, "SELECT * FROM workflow_runs WHERE project_id = ?", "TW2", list(id))
  expect_identical(run$workflow, "compare-groups")
  expect_identical(jsonlite::fromJSON(run$answers)$group, "Body Site")

  # Each step runs as it is given, and its run is noted as the step's.
  for (s in data$steps[1:3]) {
    expect_identical(s$status, "ready")
    ran <- mcp$call("run_page", list(project = key, page = s$page, request = s$request, workflow = "compare-groups", workflow_step = s$number))
    expect_false(ran$isError, info = s$page)
    expect_null(ran$structuredContent$needs)
  }
  expect_identical(visits_of(mcp$DB, id)$workflow_step, vapply(data$steps[1:3], `[[`, 1L, "number"))

  # describe_workflow now shows the run, and its steps without answers.
  again <- mcp$call("describe_workflow", list(project = key, workflow = "compare-groups"))$structuredContent
  expect_identical(again$run$answers$group, "Body Site")
  expect_null(again$roles_to_set)
  expect_identical(length(again$steps), length(data$steps))

  # An answer that does not fit is refused, naming the question.
  expect_tool_refusal(mcp$call("start_workflow", list(project = key, workflow = "compare-groups", answers = list(group = "Nope"))), "Which column")

  # A project whose columns are all ignored lacks what the workflows need,
  # and they say what and how to supply it.
  state <- mcp$call("describe_project", list(project = key))$structuredContent$state
  state$columns <- lapply(state$columns, function (x) "ignore")
  state$roles   <- json_empty()
  expect_false(mcp$call("set_project_state", list(project = key, state = state))$isError)
  flows <- mcp$call("list_workflows", list(project = key))$structuredContent$workflows
  expect_false(any(vapply(flows, `[[`, TRUE, "met")))
  for (f in flows) expect_true(all(c("what", "how") %in% names(f$missing[[1]])), info = f$id)
  lacking <- mcp$call("describe_workflow", list(project = key, workflow = "compare-groups"))$structuredContent
  expect_length(lacking$steps, 0L)
  expect_match(lacking$note, "lacks")
  expect_tool_refusal(mcp$call("start_workflow", list(project = key, workflow = "compare-groups", answers = list(group = "Body Site"))), "lacks what the workflow needs")

})


test_that("results can be kept, listed, downloaded as the Report and taken out", {

  mcp <- local_mcp()
  key <- own_copy(mcp)
  id  <- project_row(mcp$DB, key)$project_id

  # Not on a project the caller cannot change, and not a request with needs.
  expect_tool_refusal(mcp$call("keep_result", list(project = "hmp50", page = "alpha", request = alpha_request)), "permission to change")
  expect_tool_refusal(mcp$call("keep_result", list(project = key, page = "alpha", request = json_empty())), "settings are complete")

  ran  <- mcp$call("run_page", list(project = key, page = "alpha", request = alpha_request))$structuredContent
  kept <- mcp$call("keep_result", list(project = key, page = "alpha", request = alpha_request, visit_id = ran$visit_id, caption = "Diversity by body site"))
  expect_false(kept$isError)
  item <- kept$structuredContent$item
  expect_identical(item$caption, "Diversity by body site")
  expect_identical(kept$structuredContent$n_items, 1L)

  row <- db_query(mcp$DB, "SELECT * FROM report_items WHERE item_id = ?", "TR1", list(item$item_id))
  expect_identical(row$project_id, id)
  expect_true(is.na(row$draft_id))

  # The same settings again are the same result; run_page says it is kept.
  again <- mcp$call("keep_result", list(project = key, page = "alpha", request = alpha_request))$structuredContent
  expect_false(again$changed)
  expect_identical(again$item$item_id, item$item_id)
  expect_identical(mcp$call("run_page", list(project = key, page = "alpha", request = alpha_request))$structuredContent$kept, item$item_id)

  mcp$call("keep_result", list(project = key, page = "ordination", request = json_empty()))

  listed <- mcp$call("list_report", list(project = key))$structuredContent
  expect_identical(vapply(listed$items, `[[`, "", "page"), c("alpha", "ordination"))
  expect_true(listed$visits[[length(listed$visits)]]$kept)

  # A viewer of the project reads the same list.
  expect_length(mcp$call("list_report", list(project = "hmp50"))$structuredContent$items, 0L)

  report <- mcp$call("download_report", list(project = key, format = "html"))$structuredContent
  html   <- paste(readLines(mcp_file(mcp, report$download_url), warn = FALSE), collapse = "\n")
  expect_match(html, "Diversity by body site", fixed = TRUE)
  expect_match(html, "Ordination", fixed = TRUE)

  removed <- mcp$call("remove_result", list(project = key, item_id = item$item_id))$structuredContent
  expect_identical(removed$n_items, 1L)
  expect_tool_refusal(mcp$call("remove_result", list(project = key, item_id = item$item_id)), "not in the report")

  # Another project's item is not found through this one.
  other <- own_copy(mcp, "Another copy")
  expect_tool_refusal(mcp$call("remove_result", list(project = other, item_id = row$item_id + 1L)), "not in the report")

  # Every change is in the record the person can read.
  record <- db_query(mcp$DB, "SELECT tool FROM app_changes WHERE project_id = ? ORDER BY change_id", "TR2", list(id))
  expect_identical(record, c("copy_project", "keep_result", "keep_result", "remove_result"))
})


test_that("on a server with accounts, the analysis tools follow the app's scope and are recorded as their routes", {

  REQ <- local_test_req(auth = "oidc")
  db_seed(REQ$DB, REQ$CONFIG)
  app <- test_app(REQ)
  DB  <- REQ$DB

  ada    <- add_test_user(DB, "Ada Lovelace")
  writer <- add_test_grant(DB, ada, scope = "read write", name = "Writer")
  reader <- add_test_grant(DB, ada, scope = "read", name = "Reader")

  key <- call_as(app, writer$access_token, "copy_project", list(project = "hmp50", title = "Ada's copy"))$structuredContent$project
  id  <- project_row(DB, key)$project_id

  # An app connected for reading only can run pages but change nothing,
  # not even the visit log.
  listed <- response_json(handle_request(mcp_as(reader$access_token, "tools/list"), app))$result$tools
  names  <- vapply(listed, `[[`, "", "name")
  expect_true(all(c("describe_page", "run_page", "list_report", "download_report") %in% names))
  expect_false(any(c("set_project_state", "start_workflow", "keep_result", "remove_result") %in% names))

  ran <- call_as(app, reader$access_token, "run_page", list(project = key, page = "alpha", request = alpha_request))
  expect_false(isTRUE(ran$isError))
  expect_null(ran$structuredContent$visit_id)
  expect_identical(nrow(visits_of(DB, id)), 0L)

  resp <- handle_request(mcp_as(reader$access_token, "tools/call", list(name = "keep_result", arguments = list(project = key, page = "alpha", request = alpha_request))), app)
  expect_identical(resp$status, 403L)

  # With leave to change data, the run is in the log.
  ran <- call_as(app, writer$access_token, "run_page", list(project = key, page = "alpha", request = alpha_request))
  expect_false(is.null(ran$structuredContent$visit_id))

  # A needs answer is not a run in the usage record; a run is a plot of
  # its page, a download a download of it.
  call_as(app, writer$access_token, "run_page", list(project = key, page = "alpha", request = json_empty()))
  call_as(app, writer$access_token, "download_page", list(project = key, page = "alpha", request = alpha_request, what = "code"))

  events <- db_query(DB, "SELECT kind, fn, area, interface, app FROM usage_events ORDER BY event_id", "TU1", simplify = FALSE)
  runs   <- events[events$kind %in% c("plot", "download"), ]
  expect_identical(runs$kind, c("plot", "plot", "download"))
  expect_identical(runs$fn, rep("alpha", 3))
  expect_identical(runs$area, rep("alpha", 3))
  expect_identical(runs$interface, rep("mcp", 3))
  expect_identical(runs$app, c("Reader", "Writer", "Writer"))
})
