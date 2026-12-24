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

# The draft of the working copy a user has of a project, or NULL.
copy_draft <- function (DB, project_id, user_id) {
  db_query(DB, paste(
    "SELECT d.draft_id FROM sessions s JOIN drafts d USING (draft_id)",
    "WHERE s.for_tools = 1 AND d.project_id = ? AND s.user_id = ?" ), "TCDr", list(project_id, user_id))
}

copy_visits <- function (DB, draft_id) {
  db_query(DB, "SELECT * FROM page_visits WHERE draft_id = ? ORDER BY visit_id", "TCVi", list(draft_id), simplify = FALSE)
}

# A request that makes the Compare page run on hmp50: its test needs groups.
alpha_request <- list(steps = list(test = list(groups = "Body Site")))

# A project's roles set to none, as "Skip for now" leaves them, through
# `call` (`mcp$call`, or an app's): until the roles are confirmed, a
# project has its guessed sample groups.
no_roles <- function (call, key) {
  state <- call("describe_project", list(project = key))$structuredContent$state
  state$confirmed <- TRUE
  state$roles <- json_empty()
  expect_false(isTRUE(call("set_project_state", list(project = key, state = state))$isError))
}


test_that("the analysis tools are declared like their routes", {

  tools  <- mcp_tool_table()
  routes <- stats::setNames(route_table(), vapply(route_table(), function (r) r$path, ""))

  # Each needs what its route needs. What changes only the caller's own
  # working copy needs no more than reading, as in a tab; saving it into
  # the project needs editing rights and the app's leave to change data.
  # The permission, the scope, the working copy, read only, the route.
  expected <- list(
    list_pages        = list("session", "read",  "use",  TRUE),
    describe_page     = list("viewer",  "read",  "use",  TRUE,  "/api/page/schema"),
    run_page          = list("viewer",  "read",  "make", TRUE,  "/api/page/run"),
    download_page     = list("viewer",  "read",  "use",  TRUE,  "/api/page/download"),
    list_workflows    = list("viewer",  "read",  "use",  TRUE,  "/api/workflow/list"),
    describe_workflow = list("viewer",  "read",  "use",  TRUE,  "/api/workflow/questions"),
    list_report       = list("viewer",  "read",  "use",  TRUE,  "/api/report/list"),
    download_report   = list("viewer",  "read",  "use",  TRUE,  "/api/report/download"),
    set_project_state = list("viewer",  "read",  "make", FALSE, "/api/project/state"),
    start_workflow    = list("viewer",  "read",  "make", FALSE, "/api/workflow/start"),
    keep_result       = list("viewer",  "read",  "make", FALSE, "/api/report/keep"),
    remove_result     = list("viewer",  "read",  "make", FALSE, "/api/report/remove"),
    order_results     = list("viewer",  "read",  "make", FALSE, "/api/report/order"),
    discard_changes   = list("viewer",  "read",  "use",  FALSE),
    save_project      = list("editor",  "write", "use",  FALSE, "/api/project/save"),
    save_project_as   = list("viewer",  "write", "make", FALSE, "/api/project/save_as") )

  for (name in names(expected)) {
    t <- tools[[name]]
    e <- expected[[name]]
    expect_identical(t$permission, e[[1]], info = name)
    expect_identical(t$scope, e[[2]], info = name)
    expect_identical(t$copy, e[[3]], info = name)
    expect_identical(t$read_only, e[[4]], info = name)
    if (length(e) == 5) {
      expect_true(e[[5]] %in% names(routes), info = name)
      expect_identical(t$permission, routes[[e[[5]]]]$permission, info = name)
    }
  }
  # Of the tools that need the write scope, a guest has Save and Save as, as
  # their routes are, and the tools to upload and copy a project, as a guest
  # in a browser can.
  expect_setequal(
    names(Filter(function (t) isTRUE(t$guests), tools)),
    c("save_project", "save_project_as", "copy_project",
      "upload_project", "upload_component", "upload_status") )
  expect_false(routes[["/api/project/save_as"]]$account)
  expect_false(routes[["/api/project/save"]]$account)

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
  no_roles(mcp$call, "hmp50")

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
  route <- api_page_run(REQ, "alpha", check_page_request("alpha", list(), memo_get(REQ), state_effective(list(confirmed = TRUE, roles = list()), memo_get(REQ)$detected)))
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
  # (Distances are one row per pair; a heat map's table, with a column for each
  # sample, is wide.)
  wide <- mcp$call("run_page", list(project = "hmp50", page = "heat-map", request = json_empty()))$structuredContent$tables[[1]]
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


test_that("the dysbiosis score, distance decay and precision-recall curves are tools' pages like the others", {

  mcp <- local_mcp()

  ids <- unlist(lapply(mcp$call("list_pages")$structuredContent$areas, function (a) vapply(a$pages, function (p) p$id, "")))
  expect_true("dysbiosis" %in% ids)

  # The control group is asked for, as in the browser, then the page runs.
  score  <- function (...) list(steps = list(score = list(groups = "Body Site", ...)))
  needs  <- mcp$call("run_page", list(project = "hmp50", page = "dysbiosis", request = score()))$structuredContent$needs
  expect_identical(needs[[1]][c("step", "param")], list(step = "score", param = "control"))
  result <- mcp$call("run_page", list(project = "hmp50", page = "dysbiosis", request = score(control = "Stool")))
  expect_false(result$isError)
  expect_identical(result$content[[1]]$type, "image")
  data <- result$structuredContent
  expect_identical(data$plot, list(step = "score", type = "box"))
  expect_identical(unlist(data$tables[[1]]$columns), c("sample", "group", "control", "dysbiosis_score", "dysbiotic"))
  expect_match(data$code, "<- dysbiosis_score(dist,", fixed = TRUE)
  expect_true(any(grepl("^Lloyd-Price", unlist(data$methods$references))))

  # A random forest's precision-recall curve.
  rf <- mcp$call("run_page", list(project = "hmp50", page = "random-forest", request = list(
    steps = list(rf = list(y = "Sex", n_trees = 50)), plot = list(step = "rf", type = "pr"))))$structuredContent
  expect_identical(rf$plot, list(step = "rf", type = "pr"))
  expect_true("auprc" %in% unlist(rf$tables[[2]]$columns))

  # Distance decay, on a copy whose two numeric columns stand for coordinates.
  key   <- own_copy(mcp)
  state <- mcp$call("describe_project", list(project = key))$structuredContent$state
  state$roles$latitude  <- "Age"
  state$roles$longitude <- "BMI"
  expect_false(mcp$call("set_project_state", list(project = key, state = state))$isError)
  page  <- mcp$call("describe_page", list(project = key, page = "spatial"))$structuredContent$page
  decay <- Filter(function (s) s$name == "decay", page$steps)[[1]]
  fit   <- Filter(function (p) p$name == "fit", decay$params)[[1]]
  expect_identical(fit$when, list(list(param = "model", not = "linear")))
  req <- function (...) list(steps = list(decay = list(permutations = 99, ...)), plot = list(step = "decay"))
  out <- mcp$call("run_page", list(project = key, page = "spatial", request = req()))$structuredContent
  expect_identical(out$plot, list(step = "decay", type = "scatter"))
  expect_true(any(vapply(out$tables, function (t) grepl("^Distance decay", t$title), logical(1))))
  expect_match(out$code, "<- geo_dist(space = c(\"BMI\", \"Age\")", fixed = TRUE)
  expect_match(out$code, "<- distance_decay(dist,", fixed = TRUE)
  expect_match(out$code, "space = geo", fixed = TRUE)
  # What mieco's rules forbid is answered with what to change.
  needs <- mcp$call("run_page", list(project = key, page = "spatial", request = req(model = "linear", fit = "glm")))$structuredContent$needs
  expect_identical(needs[[1]][c("step", "param")], list(step = "decay", param = "fit"))
})


test_that("hierarchical partitioning and percentile normalization are tools' pages like the others", {

  mcp <- local_mcp()

  # Hierarchical partitioning, chosen on What explains it, with its own
  # sets; a Venn diagram of more than four sets says what to change.
  page  <- mcp$call("describe_page", list(project = "hmp50", page = "explains"))$structuredContent$page
  parts <- Filter(function (s) s$name == "parts", page$steps)[[1]]
  expect_true("varpart_hierarchical" %in% vapply(Filter(function (p) p$name == "method", parts$params)[[1]]$choices, `[[`, "", "id"))
  req <- function (sets, type = "bar") list(steps = list(select = FALSE, parts = list(method = "varpart_hierarchical", sets = sets)),
                                            plot = list(step = "parts", type = type))
  out <- mcp$call("run_page", list(project = "hmp50", page = "explains", request = req(list(site = list("Body Site"), host = list("Sex", "Age")))))$structuredContent
  expect_identical(out$plot, list(step = "parts", type = "bar"))
  expect_true(any(vapply(out$tables, function (t) grepl("sets$", t$title), logical(1))))
  expect_match(out$code, "<- varpart_hierarchical(dist,", fixed = TRUE)
  expect_true(any(grepl("^Lai", unlist(out$methods$references))))
  needs <- mcp$call("run_page", list(project = "hmp50", page = "explains",
    request = req(list(all = list("Body Site", "Sex", "Age", "BMI")), "venn")))$structuredContent
  expect_null(needs$needs)                                        # four columns, four sets: a Venn diagram
  expect_identical(needs$plot$type, "venn")

  # Percentile normalization, on a copy with batches and groups.
  key   <- own_copy(mcp)
  state <- mcp$call("describe_project", list(project = key))$structuredContent$state
  state$roles$batch <- "Sex"
  state$roles$group <- list("Body Site")
  expect_false(mcp$call("set_project_state", list(project = key, state = state))$isError)
  page <- mcp$call("describe_page", list(project = key, page = "batch"))$structuredContent$page
  own  <- Filter(function (p) p$name == "control", page$steps[[1]]$methods$percentile_norm)[[1]]
  expect_identical(own$type, "levels")
  pn    <- function (...) list(steps = list(correction = list(method = "percentile_norm", ...)))
  needs <- mcp$call("run_page", list(project = key, page = "batch", request = pn()))$structuredContent$needs
  expect_identical(needs[[1]][c("step", "param")], list(step = "correction", param = "control"))
  out <- mcp$call("run_page", list(project = key, page = "batch", request = pn(control = "Stool", min_controls = 3)))
  expect_false(out$isError)
  out <- out$structuredContent
  expect_identical(out$plot, list(step = "correction", type = "means"))
  expect_match(out$code, "<- percentile_norm(", fixed = TRUE)
  expect_true(any(vapply(out$tables, function (t) grepl("features kept in each batch$", t$title), logical(1))))
  expect_true(any(grepl("^Gibbons", unlist(out$methods$references))))
})


test_that("stochasticity ratios, phylogenetic signal, the abundance-occupancy core and network null models are tools' pages like the others", {

  mcp <- local_mcp()

  # Assembly: the steps are described with their word on time, and run.
  page   <- mcp$call("describe_page", list(project = "hmp50", page = "assembly"))$structuredContent$page
  steps  <- stats::setNames(page$steps, vapply(page$steps, `[[`, "", "name"))
  expect_match(steps$nst$slow, "minutes", fixed = TRUE)
  expect_identical(Filter(function (p) p$name == "formula", steps$signal$params)[[1]]$type, "columns")
  out <- mcp$call("run_page", list(project = "hmp50", page = "assembly", request = list(
    steps = list(nst = list(groups = "Body Site", n_draws = 50, n_bootstraps = 49), signal = list(formula = list("Age"), permutations = 19)),
    plot = list(step = "nst", type = "box"))))
  expect_false(out$isError)
  expect_identical(out$content[[1]]$type, "image")
  data <- out$structuredContent
  expect_identical(data$plot, list(step = "nst", type = "box"))
  expect_true(any(vapply(data$tables, function (t) grepl("comparisons$", t$title), logical(1))))
  expect_true(any(vapply(data$tables, function (t) grepl("optima$", t$title), logical(1))))
  expect_match(data$code, "<- stochasticity_ratio(", fixed = TRUE)
  expect_match(data$code, "<- phylo_signal(biom,", fixed = TRUE)
  # No comparison, no box plot: what to change, as in the browser.
  needs <- mcp$call("run_page", list(project = "hmp50", page = "assembly", request = list(
    steps = list(nst = list(n_draws = 50, compare = FALSE)), plot = list(step = "nst", type = "box"))))$structuredContent$needs
  expect_identical(needs[[1]][c("step", "param")], list(step = "nst", param = "compare"))

  # Core features: the abundance-occupancy core.
  out <- mcp$call("run_page", list(project = "hmp50", page = "core", request = list(
    steps = list(occupancy = list(groups = "Body Site")), plot = list(step = "occupancy", type = "curve"))))$structuredContent
  expect_identical(out$plot, list(step = "occupancy", type = "curve"))
  expect_match(out$code, "<- core_occupancy(", fixed = TRUE)

  # Network: the RMT threshold and its scan; Network properties: random networks.
  out <- mcp$call("run_page", list(project = "hmp50", page = "network", request = list(
    steps = list(net = list(threshold = "rmt"), rmt = list()), plot = list(step = "rmt", type = "histogram"))))$structuredContent
  expect_identical(out$plot, list(step = "rmt", type = "histogram"))
  expect_match(out$code, "threshold = \"rmt\"", fixed = TRUE)
  out <- mcp$call("run_page", list(project = "hmp50", page = "network-properties", request = list(
    steps = list(robust = list(n_draws = 10), random = list(n_random = 10)), plot = list(step = "random"))))$structuredContent
  expect_identical(out$plot, list(step = "random", type = "null"))
  expect_true(any(vapply(out$tables, function (t) grepl("small-world coefficient \\(sigma\\)$", t$title), logical(1))))
  expect_match(out$code, "<- assoc_network_random(net, n_random = 10)", fixed = TRUE)
})


test_that("iCAMP, corncob, HAllA and co-inertia are tools' pages like the others", {

  mcp  <- local_mcp()
  run  <- function (page, request) mcp$call("run_page", list(project = "hmp50", page = page, request = request))
  step <- function (page, name) Filter(function (s) s$name == name, mcp$call("describe_page", list(project = "hmp50", page = page))$structuredContent$page$steps)[[1]]

  expect_match(step("assembly", "bins")$slow, "possibly hours", fixed = TRUE)
  out <- run("assembly", list(steps = list(bins = list(groups = "Body Site", n_draws = 20)), plot = list(step = "bins", type = "heatmap")))
  expect_false(out$isError)
  expect_identical(out$content[[1]]$type, "image")
  expect_match(out$structuredContent$code, "<- icamp(biom,", fixed = TRUE)

  out <- run("da-test", list(steps = list(test = list(test = "corncob", groups = "Body Site", phi_formula = "~ 1"))))$structuredContent
  expect_match(out$code, "phi_formula = \"~1\"", fixed = TRUE)

  # The second table is a list of the metadata's numeric columns.
  expect_identical(Filter(function (p) p$name == "y", step("variables", "coin")$params)[[1]]$type, "columns")
  y   <- list("Age", "BMI")
  out <- run("variables", list(steps = list(cross = list(y = y), blocks = list(y = y), coin = list(y = y, permutations = 19)), plot = list(step = "coin", type = "null")))
  expect_false(out$isError)
  expect_identical(out$structuredContent$plot, list(step = "coin", type = "null"))
  expect_match(out$structuredContent$code, "<- halla(", fixed = TRUE)
  expect_true(any(vapply(out$structuredContent$tables, function (t) grepl("x loadings$", t$title), logical(1))))
  needs <- run("variables", list())$structuredContent$needs
  expect_identical(needs[[1]][c("step", "param")], list(step = "cross", param = "y"))
})


test_that("CTF, CLME, FEAST, DCA, PHATE and LargeVis are tools' pages like the others", {

  mcp <- local_mcp()
  run <- function (page, request) mcp$call("run_page", list(project = "hmp50", page = page, request = request))

  # The page asks for the columns no role gives; the demo project has no
  # subjects, so the sexes stand in for them.
  needs <- run("tensor-factorization", list())$structuredContent$needs
  expect_identical(vapply(needs, `[[`, "", "param"), c("subjects", "states"))
  out <- run("tensor-factorization", list(steps = list(tensor = list(subjects = "Sex", states = "Body Site", n_axes = 2)), plot = list(step = "tensor", type = "curve")))
  expect_false(out$isError)
  expect_identical(out$content[[1]]$type, "image")
  expect_match(out$structuredContent$code, "tensor <- ctf(genera,\n              subjects = \"Sex\",\n              states = \"Body Site\",", fixed = TRUE)

  # The order of the groups is a list of their names.
  o   <- list("Stool", "Saliva", "Buccal mucosa", "Anterior nares", "Mid vagina")
  req <- function (...) list(steps = list(test = c(list(test = "alpha_clme", groups = "Body Site", n_bootstraps = 50), list(...))))
  test <- Filter(function (s) s$name == "test", mcp$call("describe_page", list(project = "hmp50", page = "alpha"))$structuredContent$page$steps)[[1]]
  p    <- Filter(function (p) p$name == "level_order", test$methods$alpha_clme)[[1]]
  expect_match(p$desc, "A list of the names of all the column's levels", fixed = TRUE)
  expect_identical(p$orders$`Body Site`, "sorted")
  out <- run("alpha", req())$structuredContent
  expect_match(unlist(out$warnings), "which nobody has confirmed as their order", fixed = TRUE, all = FALSE)
  out <- run("alpha", req(level_order = o))$structuredContent
  expect_no_match(paste(unlist(out$warnings), collapse = " "), "nobody has confirmed", fixed = TRUE)
  expect_match(out$code, "levels = c(\"Stool\", \"Saliva\"", fixed = TRUE)
  expect_identical(run("alpha", req(level_order = o[1:2]))$structuredContent$needs[[1]]$param, "level_order")

  # What a result says of itself comes with it.
  out <- run("ordination", list(steps = list(ord = list(method = "dca"))))$structuredContent
  expect_match(unlist(out$notes), "^Gradient lengths: ")
  for (method in c("phate", "largevis"))
    expect_match(run("ordination", list(steps = list(ord = list(method = method))))$structuredContent$code, paste0("<- ", method, "(dist"), fixed = TRUE)

  # FEAST needs the role that names the sources, as SourceTracker does.
  expect_match(mcp$call("describe_page", list(project = "hmp50", page = "source-tracking"))$structuredContent$page$unmet, "source samples", fixed = TRUE)
  mcp$call("set_project_state", list(project = "hmp50", state = list(confirmed = TRUE, roles = list(
    source = list(column = "Body Site", levels = list("Saliva", "Buccal mucosa")) ))))
  out <- run("source-tracking", list(steps = list(st = list(method = "feast"))))$structuredContent
  expect_match(unlist(out$notes), "20 source samples (Buccal mucosa: 10, Saliva: 10) and 30 sinks.", fixed = TRUE)
})


test_that("a page run is noted in the caller's working copy, which Save writes into the project", {

  mcp <- local_mcp()
  me  <- local_owner(mcp$DB)

  # A public example: the run is in the caller's own copy, not the project's.
  hmp <- project_row(mcp$DB, "hmp50")$project_id
  mcp$call("run_page", list(project = "hmp50", page = "alpha", request = alpha_request))
  expect_identical(nrow(visits_of(mcp$DB, hmp)), 0L)
  expect_identical(nrow(copy_visits(mcp$DB, copy_draft(mcp$DB, hmp, me))), 1L)

  key <- own_copy(mcp)
  id  <- project_row(mcp$DB, key)$project_id

  ran   <- mcp$call("run_page", list(project = key, page = "alpha", request = alpha_request, workflow = "compare-groups", workflow_step = 3L))$structuredContent
  draft <- copy_draft(mcp$DB, id, me)
  log   <- copy_visits(mcp$DB, draft)
  expect_identical(nrow(log), 1L)
  expect_identical(ran$visit_id, log$visit_id)
  expect_identical(log$outcome, "ran")
  expect_identical(log$workflow, "compare-groups")
  expect_identical(log$workflow_step, 3L)
  expect_true(ran$working_copy$exists)
  expect_true(ran$working_copy$unsaved)
  expect_identical(unlist(ran$working_copy$parts), "visit_log")
  expect_true(ran$working_copy$can_save)

  # A needs answer is no entry; a failure is one, with its message.
  mcp$call("run_page", list(project = key, page = "alpha", request = json_empty()))
  expect_identical(nrow(copy_visits(mcp$DB, draft)), 1L)

  local({
    local_mocked_bindings(work_page = function (...) stop_user("This method could not be fitted to these data."))
    failed <- mcp$call("run_page", list(project = key, page = "alpha", request = list(steps = list(test = list(groups = "Sex")))))
    expect_tool_refusal(failed, "could not be fitted")
  })
  log <- copy_visits(mcp$DB, draft)
  expect_identical(log$outcome, c("ran", "failed"))
  expect_match(log$message[[2]], "could not be fitted")

  # Saved, the log is the project's: a tab that opens it gets a copy.
  expect_identical(nrow(visits_of(mcp$DB, id)), 0L)
  saved <- mcp$call("save_project", list(project = key))$structuredContent
  expect_true(saved$changed)
  expect_false(saved$working_copy$unsaved)
  expect_identical(nrow(visits_of(mcp$DB, id)), 2L)
  tab <- create_draft(mcp$DB, id)
  expect_identical(db_query(mcp$DB, "SELECT COUNT(*) FROM page_visits WHERE draft_id = ?", "TV2", list(tab)), 2L)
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


test_that("set_project_state makes the route's checks and changes the caller's working copy, which only an editor saves", {

  mcp <- local_mcp()
  me  <- local_owner(mcp$DB)
  key <- own_copy(mcp)
  id  <- project_row(mcp$DB, key)$project_id

  # A project the caller cannot change: their own copy of it changes, and
  # cannot be saved into it.
  state <- mcp$call("describe_project", list(project = "hmp50"))$structuredContent$state
  state$confirmed <- TRUE
  set <- mcp$call("set_project_state", list(project = "hmp50", state = state))$structuredContent
  expect_true(set$changed)
  expect_identical(project_row(mcp$DB, "hmp50")$state, "{}")
  expect_identical(unlist(set$working_copy$parts), "state")
  expect_false(set$working_copy$can_save)
  expect_true(set$working_copy$can_save_as)
  expect_tool_refusal(mcp$call("save_project", list(project = "hmp50")), "permission to change")
  expect_true(mcp$call("describe_project", list(project = "hmp50"))$structuredContent$confirmed)

  # The route's check, in the route's words, with nothing changed: not
  # even a working copy is made.
  bad <- state
  bad$roles <- list(group = list("No such column"))
  refused <- expect_tool_refusal(mcp$call("set_project_state", list(project = key, state = bad)))
  expect_identical(refused, tryCatch(check_state(bad, mcp$REQ$MEMO[[ls(mcp$REQ$MEMO)[[1]]]]), error = function (e) {
    paste0("Argument 'state' ", conditionMessage(e), ".") }))
  expect_null(copy_draft(mcp$DB, id, me))

  # The summary is fetched first when the main process does not have it.
  rm(list = ls(mcp$REQ$MEMO), envir = mcp$REQ$MEMO)
  good <- state
  good$roles <- list(group = list("Body Site"), covariates = list("Age"))
  good$preparation$rank <- "Genus"
  result <- mcp$call("set_project_state", list(project = key, state = good))
  expect_false(result$isError)

  data <- result$structuredContent
  expect_true(data$changed)
  expect_setequal(vapply(data$roles_set, `[[`, "", "role"), c("group", "covariates"))
  expect_match(data$change, "Genus")
  expect_match(data$change, "working copy")

  # In the copy, not the project; and not a change to data, so not in the
  # record of changes.
  expect_identical(project_row(mcp$DB, key)$state, "{}")
  stored <- jsonlite::fromJSON(db_query(mcp$DB, "SELECT state FROM drafts WHERE draft_id = ?", "TS1", list(copy_draft(mcp$DB, id, me))))
  expect_identical(stored$roles$group, "Body Site")
  expect_identical(stored$preparation$rank, "Genus")
  expect_identical(nrow(db_query(mcp$DB, "SELECT * FROM app_changes WHERE tool = 'set_project_state'", "TC2", simplify = FALSE)), 0L)

  # Pages now take their defaults from the roles: the test has its groups.
  ran <- mcp$call("run_page", list(project = key, page = "alpha", request = json_empty()))$structuredContent
  expect_null(ran$needs)
  # Alpha diversity: the features, whatever the project's rank; elsewhere, Genus.
  expect_match(ran$preparation, "^Stool and Saliva samples|^All samples")
  expect_no_match(ran$preparation, "Genus|Features as uploaded")
  ran <- mcp$call("run_page", list(project = key, page = "stacked-bars", request = json_empty()))$structuredContent
  expect_match(ran$preparation, "^Genus")

  # Saved, the project has it, and the save is in the record.
  expect_false(mcp$call("save_project", list(project = key))$isError)
  expect_identical(jsonlite::fromJSON(project_row(mcp$DB, key)$state)$preparation$rank, "Genus")
  expect_identical(nrow(db_query(mcp$DB, "SELECT * FROM app_changes WHERE tool = 'save_project'", "TC3", simplify = FALSE)), 1L)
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

  # Starting it stores the roles in the caller's working copy; a public
  # example's saved state is left as it was.
  hmp     <- mcp$call("start_workflow", list(project = "hmp50", workflow = "compare-groups", answers = list(group = "Body Site")))
  expect_false(hmp$isError)
  expect_identical(project_row(mcp$DB, "hmp50")$state, before)

  key     <- own_copy(mcp)
  id      <- project_row(mcp$DB, key)$project_id
  started <- mcp$call("start_workflow", list(project = key, workflow = "compare-groups", answers = list(group = "Body Site", taxa = "no")))
  expect_false(started$isError)
  data  <- started$structuredContent
  draft <- copy_draft(mcp$DB, id, local_owner(mcp$DB))

  expect_identical(vapply(data$roles_set, `[[`, "", "said"), "sample groups: Body Site")
  expect_match(data$change, "sample groups: Body Site", fixed = TRUE)
  stored <- jsonlite::fromJSON(db_query(mcp$DB, "SELECT state FROM drafts WHERE draft_id = ?", "TW3", list(draft)))
  expect_true(stored$confirmed)
  expect_identical(stored$roles$group, "Body Site")
  run <- db_query(mcp$DB, "SELECT * FROM workflow_runs WHERE draft_id = ?", "TW2", list(draft))
  expect_identical(run$workflow, "compare-groups")
  expect_identical(jsonlite::fromJSON(run$answers)$group, "Body Site")
  expect_setequal(unlist(data$working_copy$parts), c("state", "workflows"))

  # Each step runs as it is given, and its run is noted as the step's; the
  # copy then stands at that step, as a tab does.
  for (s in data$steps[1:3]) {
    expect_identical(s$status, "ready")
    ran <- mcp$call("run_page", list(project = key, page = s$page, request = s$request, workflow = "compare-groups", workflow_step = s$number))
    expect_false(ran$isError, info = s$page)
    expect_null(ran$structuredContent$needs)
  }
  expect_identical(copy_visits(mcp$DB, draft)$workflow_step, vapply(data$steps[1:3], `[[`, 1L, "number"))
  expect_identical(db_query(mcp$DB, "SELECT step FROM workflow_runs WHERE draft_id = ?", "TW4", list(draft)), 3L)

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


test_that("results can be kept, listed, ordered, downloaded as the Report, taken out and saved", {

  mcp <- local_mcp()
  me  <- local_owner(mcp$DB)
  key <- own_copy(mcp)
  id  <- project_row(mcp$DB, key)$project_id

  # Not a request with needs.
  no_roles(mcp$call, key)
  expect_tool_refusal(mcp$call("keep_result", list(project = key, page = "alpha", request = json_empty())), "settings are complete")

  ran  <- mcp$call("run_page", list(project = key, page = "alpha", request = alpha_request))$structuredContent
  kept <- mcp$call("keep_result", list(project = key, page = "alpha", request = alpha_request, visit_id = ran$visit_id, caption = "Diversity by body site"))
  expect_false(kept$isError)
  item <- kept$structuredContent$item
  expect_identical(item$caption, "Diversity by body site")
  expect_identical(kept$structuredContent$n_items, 1L)
  expect_setequal(unlist(kept$structuredContent$working_copy$parts), c("state", "visit_log", "report"))   # state: no_roles()

  # In the caller's working copy.
  row <- db_query(mcp$DB, "SELECT * FROM report_items WHERE item_id = ?", "TR1", list(item$item_id))
  expect_identical(row$draft_id, copy_draft(mcp$DB, id, me))
  expect_true(is.na(row$project_id))

  # The same settings again are the same result; run_page says it is kept.
  again <- mcp$call("keep_result", list(project = key, page = "alpha", request = alpha_request))$structuredContent
  expect_false(again$changed)
  expect_identical(again$item$item_id, item$item_id)
  expect_identical(mcp$call("run_page", list(project = key, page = "alpha", request = alpha_request))$structuredContent$kept, item$item_id)

  ord <- mcp$call("keep_result", list(project = key, page = "ordination", request = json_empty()))$structuredContent$item

  listed <- mcp$call("list_report", list(project = key))$structuredContent
  expect_identical(vapply(listed$items, `[[`, "", "page"), c("alpha", "ordination"))
  expect_true(listed$visits[[length(listed$visits)]]$kept)

  # Put in order, as the browser's arrows do; every result once.
  ordered <- mcp$call("order_results", list(project = key, item_ids = list(ord$item_id, item$item_id)))$structuredContent
  expect_identical(vapply(ordered$items, `[[`, "", "page"), c("ordination", "alpha"))
  expect_tool_refusal(mcp$call("order_results", list(project = key, item_ids = list(ord$item_id))), "every result")

  # The saved project has none of it yet; a public example's list is empty.
  expect_identical(db_query(mcp$DB, "SELECT COUNT(*) FROM report_items WHERE project_id = ?", "TR3", list(id)), 0L)
  expect_length(mcp$call("list_report", list(project = "hmp50"))$structuredContent$items, 0L)

  report <- mcp$call("download_report", list(project = key, format = "html"))$structuredContent
  html   <- paste(readLines(mcp_file(mcp, report$download_url), warn = FALSE), collapse = "\n")
  expect_match(html, "Diversity by body site", fixed = TRUE)
  expect_match(html, "Ordination", fixed = TRUE)
  expect_lt(regexpr("Ordination", html), regexpr("Diversity by body site", html))
  expect_true(report$working_copy$unsaved)

  removed <- mcp$call("remove_result", list(project = key, item_id = item$item_id))$structuredContent
  expect_identical(removed$n_items, 1L)
  expect_tool_refusal(mcp$call("remove_result", list(project = key, item_id = item$item_id)), "not in the report")

  # Another project's item is not found through this one.
  other <- own_copy(mcp, "Another copy")
  expect_tool_refusal(mcp$call("remove_result", list(project = other, item_id = ord$item_id)), "not in the report")

  # Saved: the project has the copy's Report.
  mcp$call("save_project", list(project = key))
  expect_identical(db_query(mcp$DB, "SELECT page FROM report_items WHERE project_id = ?", "TR4", list(id)), "ordination")

  # Changes to the working copy are not changes to data; Save is, and it
  # is in the record the person can read.
  record <- db_query(mcp$DB, "SELECT tool FROM app_changes WHERE project_id = ? ORDER BY change_id", "TR2", list(id))
  expect_identical(record, c("copy_project", "save_project"))
})


test_that("on a server with accounts, the analysis tools follow the app's scope and are recorded as their routes", {

  REQ <- local_test_req(auth = "accounts")
  test_seed(REQ$DB, REQ$CONFIG)
  app <- test_app(REQ)
  DB  <- REQ$DB

  ada    <- add_test_user(DB, "Ada Lovelace")
  writer <- add_test_grant(DB, ada, scope = "read write", name = "Writer")
  reader <- add_test_grant(DB, ada, scope = "read", name = "Reader")

  key <- call_as(app, writer$access_token, "copy_project", list(project = "hmp50", title = "Ada's copy"))$structuredContent$project
  id  <- project_row(DB, key)$project_id

  # An app connected for reading only works on Ada's working copy, as a tab
  # would, and cannot save it into the project.
  listed <- response_json(handle_request(mcp_as(reader$access_token, "tools/list"), app))$result$tools
  names  <- vapply(listed, `[[`, "", "name")
  expect_true(all(c("describe_page", "run_page", "list_report", "download_report", "set_project_state",
                    "start_workflow", "keep_result", "remove_result", "order_results", "discard_changes") %in% names))
  expect_false(any(c("save_project", "save_project_as", "copy_project") %in% names))
  expect_false(any(vapply(listed, function (t) "guest_key" %in% names(t$inputSchema$properties), TRUE)))

  ran <- call_as(app, reader$access_token, "run_page", list(project = key, page = "alpha", request = alpha_request))
  expect_false(isTRUE(ran$isError))
  expect_false(is.null(ran$structuredContent$visit_id))
  expect_identical(nrow(visits_of(DB, id)), 0L)
  expect_false(ran$structuredContent$working_copy$can_save)

  kept <- call_as(app, reader$access_token, "keep_result", list(project = key, page = "alpha", request = alpha_request))
  expect_false(isTRUE(kept$isError))

  resp <- handle_request(mcp_as(reader$access_token, "tools/call", list(name = "save_project", arguments = list(project = key))), app)
  expect_identical(resp$status, 403L)

  # The same working copy, from the app with leave to change data, which
  # can save it.
  listed <- call_as(app, writer$access_token, "list_report", list(project = key))$structuredContent
  expect_length(listed$items, 1L)
  expect_true(listed$working_copy$can_save)
  expect_false(isTRUE(call_as(app, writer$access_token, "save_project", list(project = key))$isError))
  expect_identical(nrow(visits_of(DB, id)), 1L)

  # A needs answer is not a run in the usage record; a run is a plot of
  # its page, a download a download of it.
  no_roles(function (tool, args) call_as(app, writer$access_token, tool, args), key)
  call_as(app, writer$access_token, "run_page", list(project = key, page = "alpha", request = alpha_request))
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
