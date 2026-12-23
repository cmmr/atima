# What a page's controls still need before it can make its figure
# (R/needs.R): a 200 with `needs`, found by the request check without a
# worker, naming each control by its label and box; not an error, not a
# failed run.

# A page run that must not start a job.
run_no_job <- function (op, page, request = list()) {
  local_mocked_bindings(job = function (...) stop("a job was started"))
  resp <- op$post("/api/page/run", list(page = page, request = request))
  expect_identical(resp$status, 200L, info = resp$body)
  jsonlite::fromJSON(resp$body, simplifyVector = FALSE)
}

need_of <- function (body, param) Filter(function (n) identical(n$param, param), body$needs)[[1]]

# A server that keeps a usage record, with one person in a public project.
local_usage_setup_needs <- function (env = parent.frame()) {
  REQ <- local_test_req(env, auth = "accounts")
  local_fake_biom(env)
  ada        <- add_test_user(REQ$DB, "Ada Lovelace")
  project_id <- add_test_project(REQ$DB, ada, is_public = TRUE)$project_id
  app        <- test_app(REQ)
  list(DB = REQ$DB, session = add_test_session(REQ$DB, ada, project_id), post = function (path, args, session) {
    request <- fake_request("POST", path, args, session)
    request$HTTP_HOST <- "localhost:8080"
    handle_request(request, app)
  })
}

# `js/schema.js` in V8, as `test-frontend.R` runs it.
local_schema_js <- function () {
  skip_if_not_installed("V8")
  js  <- V8::v8()
  src <- paste(readLines(system.file("www", "js", "schema.js", package = "atima"), encoding = "UTF-8"), collapse = "\n")
  js$eval(gsub("(^|\n)export ", "\\1", src))
  js
}


test_that("Alpha's Compare without a group role asks for the groups, by label and box, without a worker", {

  op   <- local_r5_project()
  body <- run_no_job(op, "alpha", list(steps = list(test = list())))

  expect_named(body, c("needs", "preparation", "preparation_short"))
  expect_length(body$needs, 1L)
  n <- body$needs[[1]]
  expect_identical(n$step, "test")
  expect_identical(n$param, "groups")
  expect_identical(n$label, "Groups")
  expect_identical(n$box, "Diversity test")
  expect_match(n$message, "^Choose a column under 'Groups' in the Diversity test box: the Kruskal-Wallis Test needs it\\.")
  expect_match(n$message, "Marking a column as the project's sample groups fills this in on every page.", fixed = TRUE)
  expect_true(is.character(body$preparation))

  # With the column chosen, it runs.
  body <- r5_run(op, "alpha", list(steps = list(test = list(groups = "Body Site"))))
  expect_null(body$needs)
  expect_match(body$image_url, "\\.png$")
})


test_that("Random forest without an outcome says what to set; Matrix correlation falls back to a numeric column", {

  op <- local_r5_project()

  n <- need_of(run_no_job(op, "random-forest"), "y")
  expect_identical(c(n$step, n$label, n$box), c("rf", "Outcome", "Random forest"))
  expect_match(n$message, "Choose a column under 'Outcome' in the Random forest box.", fixed = TRUE)

  # Matrix correlation's variable is the first numeric covariate, else the
  # project's first numeric column: nothing to set (the owner asked for
  # this fallback back). A covariate that is not a number falls back too.
  expect_null(r5_run(op, "mantel")$needs)
  r5_set_state(op, list(confirmed = TRUE, roles = list(covariates = list("Sex"))))
  expect_null(r5_run(op, "mantel")$needs)
  r5_set_state(op, list(confirmed = TRUE, roles = list(covariates = list("BMI"))))
  expect_null(r5_run(op, "mantel")$needs)
})


test_that("a setting mieco's rules refuse comes back in mieco's words, and several needs come together", {

  op   <- local_r5_project(roles = list(group = list("Body Site")))
  body <- run_no_job(op, "alpha", list(steps = list(test = list(test = "alpha_lm", given = "BMI", formula = "~ Sex"))))
  expect_length(body$needs, 1L)
  expect_match(body$needs[[1]]$message, "Model can't be given when Adjust for is given", fixed = TRUE)
  expect_match(body$needs[[1]]$message, "in the Diversity test box", fixed = TRUE)

  # Two steps, each needing its own.
  op   <- local_r5_project()
  body <- run_no_job(op, "coda-lasso", list(steps = list(pairwise = TRUE)))
  expect_setequal(vapply(body$needs, `[[`, "", "step"), c("lasso", "pairwise"))
})


test_that("mieco's rules that ask for one of several settings, or for so many groups, are needs before a worker", {

  op <- local_r5_project(roles = list(group = list("Body Site"), covariates = list("BMI")))

  # Regression on distances needs its formula (mieco: `...` or `formula`).
  n <- need_of(run_no_job(op, "mantel", list(steps = list(regression = list()))), "formula")
  expect_identical(n$step, "regression")

  # Variation partitioning needs its sets.
  n <- need_of(run_no_job(op, "explains", list(steps = list(parts = list()))), "sets")
  expect_identical(n$step, "parts")

  # MiRKAT compares two groups; the body sites are five.
  n <- need_of(run_no_job(op, "group-tests", list(steps = list(test = list(test = "mirkat")))), "groups")
  expect_identical(n$step, "test")

  # The ternary plot needs a grouping of three, among the samples kept.
  n <- run_no_job(op, "ternary")$needs[[1]]
  expect_match(n$message, "3")
})


test_that("a plot setting mieco refuses is a need in mieco's words, not a problem in the plot", {

  # The check's handler of mieco's input error raised the need inside the
  # same tryCatch() as a handler of any error, which caught it again.
  op   <- local_r5_project(roles = list(group = list("Body Site")))
  body <- run_no_job(op, "ordination", list(plot = list(args = list(groups = "No such column"))))
  expect_length(body$needs, 1L)
  expect_identical(body$needs[[1]]$step, "plot")
  expect_match(body$needs[[1]]$message, "No such column", fixed = TRUE)
  expect_no_match(body$needs[[1]]$message, "problem in the plot", fixed = TRUE)
})


test_that("an error for the user from inside a step is raised, not kept as the step's failure", {

  expect_error(run_captured(function () stop_user("Choose another depth.")), class = "atima_http_error")
  out <- run_captured(function () stop("no luck"))
  expect_identical(out$error, "no luck")
})


test_that("a setting mieco refuses only when it runs is a need too, from the worker", {

  # Log-ratio signature takes two groups; Body Site has five.
  op   <- local_r5_project(roles = list(group = list("Body Site")))
  body <- r5_run(op, "coda-lasso")
  expect_length(body$needs, 1L)
  expect_identical(body$needs[[1]]$step, "lasso")
  expect_null(body$image_url)
})


test_that("a request that needs settings is not a failed run in the usage record", {

  setup <- local_usage_setup_needs()
  local_mocked_bindings(call_handler = function (route, REQ, args)
    needs_response(REQ, list(list(step = "test", param = "groups", label = "Groups", box = "Test", message = "Choose.")), "As uploaded."))

  resp <- setup$post("/api/page/run", list(page = "ordination", request = list()), setup$session)
  expect_identical(resp$status, 200L)
  expect_identical(jsonlite::fromJSON(resp$body, simplifyVector = FALSE)$needs[[1]]$param, "groups", info = resp$body)
  expect_identical(nrow(usage_rows(setup$DB)), 0L)
})


test_that("the browser marks a control the chosen method cannot do without, and shows the needs", {

  op <- local_r5_project()
  js <- local_schema_js()
  js$eval(paste0("const schema = (", op$post("/api/page/schema", list(page = "alpha"))$body, ").page;"))
  js$eval("const test = schema.steps.find(s => s.name === 'test');")
  said <- function (request) {
    resp <- op$post("/api/page/resolve", list(page = "alpha", request = request))
    expect_identical(resp$status, 200L, info = resp$body)
    js$eval(paste0("var answer = Object.assign(", resp$body, ", { fresh: true });"))
    jsonlite::fromJSON(resp$body, simplifyVector = FALSE)
  }

  # mieco says the groups are required under a test of groups, and the
  # browser asks for them; with what mieco said for other settings, until
  # it answers for these, the control is as its `when` says.
  body <- said(list(steps = list(test = list(test = "alpha_kruskal"))))
  expect_true(body$steps$test$params$groups$required)
  expect_identical(body$needs[[1]]$param, "groups")
  expect_true(js$get("stepControls(test, { test: 'alpha_kruskal' }, saidFor(answer, 'test')).find(c => c.p.name === 'groups').p.required"))
  expect_false(js$get("!!stepControls(test, { test: 'alpha_kruskal' }).find(c => c.p.name === 'groups').p.required"))

  # And not under a correlation, where `groups` is a numeric variable.
  body <- said(list(steps = list(test = list(test = "alpha_cor", groups = "BMI"))))
  expect_length(body$needs, 0L)

  src <- paste(readLines(system.file("www", "js", "pages", "analysis.js", package = "atima")), collapse = "\n")
  expect_match(src, "if (resp.needs && resp.needs.length) { showNeeds(resp.needs);", fixed = TRUE)
  expect_match(src, ".control[data-param=", fixed = TRUE)
  expect_match(src, "'Show me'", fixed = TRUE)
  controls <- paste(readLines(system.file("www", "js", "controls.js", package = "atima")), collapse = "\n")
  expect_match(controls, "label: 'Choose a column…'", fixed = TRUE)
  expect_match(controls, "row.el.dataset.param = p.name;", fixed = TRUE)
})


test_that("what the page asks for and why a choice is ruled out are in the controls' words, never an R argument's", {

  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  resolve <- function (page, request) response_json(op$post("/api/page/resolve", list(page = page, request = request)))
  said    <- list()

  # A rule between two controls, a need of the data, a missing control, a
  # need of a plot, and the reasons choices are ruled out.
  body  <- resolve("da-test", list(steps = list(test = list(test = "maaslin2", transform = "log", norm = "clr"))))
  said  <- c(said, lapply(body$needs, `[[`, "message"), unlist(body$steps$test$choices))
  expect_match(body$needs[[1]]$message, "^Normalization can't be Centered Log Ratio when Transform is log\\.$")
  body  <- resolve("alpha", list(steps = list(test = list(test = "alpha_wilcoxon"))))
  said  <- c(said, lapply(body$needs, `[[`, "message"), unlist(body$steps$test$choices))
  expect_match(body$needs[[1]]$message, "^Groups must have exactly 2 levels")
  body  <- run_no_job(op, "stacked-bars", list(steps = list(bars = list(n_features = 0))))
  said  <- c(said, lapply(body$needs, `[[`, "message"))
  # The box is said where the page has several, not where it has one.
  expect_no_match(unlist(lapply(resolve("da-test", list(steps = list(test = list(test = "maaslin2", transform = "log", norm = "clr"))))$needs, `[[`, "message")),
                  "box", fixed = TRUE)
  set_roles(op, list())
  body  <- resolve("da-test", list(steps = list(test = list(test = "deseq2"))))
  said  <- c(said, lapply(body$needs, `[[`, "message"))

  said <- unlist(said)
  expect_gte(length(said), 6L)
  for (text in said) expect_no_match(text, "`", fixed = TRUE, info = text)
})


test_that("a need of the figure points at the figure's own box, with the result's choices to choose from", {
  src <- paste(readLines(system.file("www", "js", "pages", "analysis.js", package = "atima")), collapse = "\n")
  expect_match(src, "n.step === 'plot' ? '.plot' : n.step", fixed = TRUE)
  expect_match(src, "sayChoices(resp.choices); showNeeds(resp.needs)", fixed = TRUE)
  # Said only when there are any.
  REQ <- new.env()
  expect_null(needs_response(REQ, list(), "As uploaded.", choices = list())$choices)
  expect_identical(needs_response(REQ, list(), "As uploaded.", choices = list(test = list(covariate = "Age")))$choices$test$covariate, "Age")
})


test_that("what is the same within each value of a column is known of every project, and quickly of wide ones", {

  md <- data.frame(.sample = letters[1:8], Subject = rep(c("P1", "P2"), each = 4), Day = rep(1:4, 2), Arm = rep(c("a", "b"), each = 4), Weight = 1:8 + 0.5)
  expect_identical(constant_fields(md)$Subject, "Arm")
  expect_identical(constant_fields(md)$Day, character(0))
  expect_null(constant_fields(md)$Weight)   # a measurement
  # Not worked out of every pair of very many columns.
  local_mocked_bindings(constant_most = 10)
  expect_null(constant_fields(md))

  # The worker looks at the columns that the request names, of any kind.
  request <- list(steps = list(test = list(args = list(groups = "Arm", formula = "~ `Body Site` + log(Age)", given = c("Sex", "BMI"), permutations = 99L))),
                  plot = list(args = list(groups = "Day")), split = list(by = "Site"))
  expect_true(all(c("Arm", "Body Site", "Age", "Sex", "BMI", "Day", "Site") %in% request_columns(request)))
  known <- prepared_data(rbiom::hmp50, rbiom::hmp50, request = list(steps = list(test = list(args = list(groups = "Sex")))))
  every <- prepared_data(rbiom::hmp50, rbiom::hmp50)
  expect_setequal(names(known$columns), names(every$columns))
  expect_identical(known$columns$Age[c("class", "n_distinct")], every$columns$Age[c("class", "n_distinct")])
  expect_identical(known[c("n_samples", "features", "tree")], every[c("n_samples", "features", "tree")])
})
