# Guided workflows (`R/workflows.R`, `inst/workflows/*.json`).


#______________________________________________________________________________
# The files

test_that("the five shipped workflows are valid against the page registry and schemas", {

  all <- workflows()
  expect_identical(names(all), c("compare-groups", "repeated-measures", "low-biomass", "gradient", "predict-outcome"))

  for (wf in all) {
    info <- wf$id
    expect_match(wf$question, "\\?$", info = info)
    expect_lte(length(wf$asks), workflow_asks_max)
    for (a in wf$asks) {
      expect_true(nzchar(a$help) && !grepl("\n", a$help), info = paste(info, a$id))
      expect_lte(nchar(a$help), 240L)
    }
    for (s in wf$steps) {
      expect_true(s$page %in% built_pages(), info = paste(info, s$page))
      n <- length(split_sentences(s$say))
      expect_true(n >= 2 && n <= 4, info = paste(info, s$title))
    }
  }

  # Read again from the files: the check is what loading does.
  dir <- system.file("workflows", package = "atima")
  expect_identical(names(workflows_load(dir)), names(all))
})


test_that("a workflow that does not fit the pages is refused, saying where and why", {

  bad <- function (change) {
    wf <- change(workflow_raw("compare-groups"))
    tryCatch({ workflow_check(wf, "compare-groups"); "accepted" }, error = function (e) conditionMessage(e))
  }

  expect_match(bad(function (w) { w$steps[[3]]$page <- "nope"; w }),
               "step 3: names a page, 'nope', that does not exist")
  expect_match(bad(function (w) { w$steps[[3]]$preset$steps$nope <- list(); w }),
               "preset step 'nope': is not a step of the page; it has: alpha, test", fixed = TRUE)
  expect_match(bad(function (w) { w$steps[[3]]$preset$steps$alpha$color <- "red"; w }),
               "control 'color': is not a control of the step", fixed = TRUE)
  expect_match(bad(function (w) { w$steps[[3]]$preset$steps$alpha$metric <- "nonesuch"; w }),
               "names a method, 'nonesuch', that the step does not offer", fixed = TRUE)
  expect_match(bad(function (w) { w$steps[[4]]$preset$steps$dist$metric <- list("euclidean", "bray"); w }),
               "starts with 'euclidean', which mieco does not recommend", fixed = TRUE)
  expect_match(bad(function (w) { w$steps[[3]]$preset$steps$test$formula <- list("~ a", "~ b"); w }),
               "gives several values to a control that takes one", fixed = TRUE)
  expect_match(bad(function (w) { w$steps[[5]]$preset$steps$disp <- list(TRUE, FALSE); w }),
               "preset step 'disp': must give the step's controls by name", fixed = TRUE)
  expect_match(bad(function (w) { w$steps[[3]]$preset$steps$test$formula <- list(model = list(list(answer = "nope"))); w }),
               "takes the answer of 'nope', which is not a question about a column", fixed = TRUE)
  expect_match(bad(function (w) { w$steps[[4]]$preset$steps$dist$metric <- list(model = list("x")); w }),
               "has a candidate with an unknown field 'model'", fixed = TRUE)
  expect_match(bad(function (w) { w$steps[[3]]$preset$steps$alpha <- FALSE; w }),
               "cannot be switched off: the step is not optional", fixed = TRUE)
  expect_match(bad(function (w) { w$steps[[4]]$preset$plot$type <- "pie"; w }),
               "names a plot, 'pie', that the step's results cannot have", fixed = TRUE)
  expect_match(bad(function (w) { w$steps[[4]]$preset$plot$args <- list(nope = 1); w }),
               "has an argument, 'nope', that the plot does not take", fixed = TRUE)
  expect_match(bad(function (w) { w$steps[[2]]$preset$preparation$color <- "x"; w }),
               "may only set samples, rank, depth and filter", fixed = TRUE)
  expect_match(bad(function (w) { w$steps[[6]]$when <- list(answers = list(nope = "yes")); w }),
               "reads a question, 'nope', that the workflow does not ask", fixed = TRUE)
  expect_match(bad(function (w) { w$steps[[6]]$when <- list(answers = list(taxa = "maybe")); w }),
               "reads question 'taxa' for a value it cannot have; it can be: yes, no", fixed = TRUE)
  expect_match(bad(function (w) { w$steps[[3]]$say <- "Too short. Really."; w }), "say: needs a text")
  expect_match(bad(function (w) { w$steps[[3]]$say <- paste(rep("This sentence says something about the figure.", 5), collapse = " "); w }),
               "says 5 sentences, and a step says 2 to 4", fixed = TRUE)
  expect_match(bad(function (w) { w$asks[[1]]$role <- "flavour"; w }),
               "question 'group': names a role that is not one of the project's roles", fixed = TRUE)
  expect_match(bad(function (w) { w$asks <- rep(w$asks, 3); w }), "has more than 6 questions|repeats the id")
  expect_match(bad(function (w) { w$question <- "Compare groups."; w }), "must be a question, ending with '?'", fixed = TRUE)
  expect_match(bad(function (w) { w$id <- "other"; w }), "id: must be the file's name, 'compare-groups'", fixed = TRUE)
  expect_match(bad(function (w) { w$color <- "red"; w }), "has an unknown field 'color'", fixed = TRUE)
  expect_identical(bad(identity), "accepted")

  # A file that is not JSON says so, by its name.
  file <- withr::local_tempfile(fileext = ".json")
  writeLines("{ not json", file)
  expect_error(workflow_read(file), "is not valid JSON")
})


#______________________________________________________________________________
# Requirements, questions and presets

test_that("a workflow the project cannot run lists what is missing and how to supply it", {

  op <- local_open_project()
  x  <- workflow_context_of(op)

  # hmp50 with its numeric columns ignored: no gradient.
  expect_length(workflow_missing(workflows()[["gradient"]], x$summary, x$state), 0L)
  page_check_state(op, columns = list(Age = "ignore", BMI = "ignore"))
  x <- workflow_context_of(op)
  missing <- workflow_missing(workflows()[["gradient"]], x$summary, x$state)
  expect_length(missing, 1L)
  expect_match(missing[[1]]$what, "numeric column")
  expect_match(missing[[1]]$how, "Metadata")
  expect_length(workflow_missing(workflows()[["compare-groups"]], x$summary, x$state), 0L)

  # A requirement of the data type, a tree and a role.
  wf <- workflows()[["compare-groups"]]
  wf$requires <- list(data_type = "proportions", tree = TRUE, roles = list("subject"), columns = list())
  missing <- workflow_missing(wf, x$summary, x$state)
  expect_identical(length(missing), 2L)
  expect_match(missing[[1]]$what, "relative abundances")
  expect_match(missing[[2]]$what, "subject")
  x$summary$tree <- FALSE
  expect_match(workflow_missing(wf, x$summary, x$state)[[2]]$what, "phylogenetic tree")

  # The list says so, through the route; starting it anyway is refused.
  body <- workflow_post(op, "/api/workflow/list")
  listed <- Filter(function (w) w$id == "gradient", body$workflows)[[1]]
  expect_false(listed$met)
  expect_match(listed$missing[[1]]$how, "Metadata")
  expect_true(Filter(function (w) w$id == "compare-groups", body$workflows)[[1]]$met)
  expect_identical(body$project$n_samples, 50L)
  expect_true(body$project$tree)

  resp <- op$post("/api/workflow/start", list(workflow = "gradient"))
  expect_identical(resp$status, 400L)
  expect_match(response_json(resp)$error$message, "lacks what the workflow needs")
  expect_identical(op$post("/api/workflow/steps", list(workflow = "nonesuch"))$status, 400L)
})


test_that("a question's answer sets the project's role, saved in its state", {

  op <- local_open_project()

  q <- workflow_post(op, "/api/workflow/questions", list(workflow = "compare-groups"))
  group <- Filter(function (a) a$id == "group", q$asks)[[1]]
  expect_identical(group$kind, "role")
  expect_true("Body Site" %in% vapply(group$options, `[[`, "", "name"))
  expect_identical(group$value, "Body Site")                          # the guess, until confirmed

  started <- workflow_post(op, "/api/workflow/start", list(workflow = "compare-groups", answers = list(group = "Sex", subject = "", taxa = "no")))
  expect_identical(started$BIOM$state$roles$group, list("Sex"))
  expect_true(started$BIOM$state$confirmed)
  x <- workflow_context_of(op)
  expect_identical(as.character(unlist(x$state$roles$group)), "Sex")

  # "Sex" has two values: the two-group test; no differential abundance.
  alpha <- Filter(function (s) s$page == "alpha", started$steps)[[1]]
  expect_identical(alpha$request$steps$test$test, "alpha_wilcoxon")
  expect_false("da-test" %in% vapply(started$steps, `[[`, "", "page"))

  # The questions now show the answers given.
  q <- workflow_post(op, "/api/workflow/questions", list(workflow = "compare-groups"))
  expect_identical(Filter(function (a) a$id == "group", q$asks)[[1]]$value, "Sex")
  expect_identical(Filter(function (a) a$id == "taxa", q$asks)[[1]]$value, "no")

  # Another answer: Body Site first among the groups, five of them.
  started <- workflow_post(op, "/api/workflow/start", list(workflow = "compare-groups", answers = list(group = "Body Site")))
  expect_identical(started$BIOM$state$roles$group[[1]], "Body Site")
  alpha <- Filter(function (s) s$page == "alpha", started$steps)[[1]]
  expect_identical(alpha$request$steps$test$test, "alpha_kruskal")
  # A test of one grouping takes no model formula, as the page would send it.
  expect_null(alpha$request$steps$test$formula)

  # Answers that do not fit are refused, naming the question.
  bad <- function (answers) {
    resp <- op$post("/api/workflow/start", list(workflow = "compare-groups", answers = answers))
    expect_identical(resp$status, 400L)
    response_json(resp)$error$message
  }
  expect_match(bad(list(group = "Nope")), "'Nope' is not a column it can be answered with")
  expect_match(bad(list(group = "BMI")), "is not a column it can be answered with")
  expect_match(bad(list(taxa = "maybe")), "not one of the choices")
  expect_match(bad(list(flavour = "x")), "asks no question 'flavour'")

  # A role that holds a column and some of its values; and an optional
  # question answered "None" clears its role.
  op2 <- local_controls_project(roles = list(batch = "Plate"))
  started <- workflow_post(op2, "/api/workflow/start", list(workflow = "low-biomass", answers = list(
    control = list(column = "Sample Type", levels = list("Blank")), batch = "", concentration = "DNA ng/ul")))
  expect_identical(started$BIOM$state$roles$control, list(column = "Sample Type", levels = list("Blank")))
  expect_null(started$BIOM$state$roles$batch)
  expect_identical(started$BIOM$state$roles$concentration, "DNA ng/ul")
})


test_that("presets resolve to recommended methods the data can use: counts or proportions, a tree or none", {

  op <- local_open_project()
  page_check_state(op, roles = list(group = list("Body Site")))
  x  <- workflow_context_of(op)

  # A step whose first candidate needs a tree.
  wf <- workflow_raw("compare-groups")
  wf$steps[[4]]$preset$steps$dist$metric <- list("weighted_unifrac", "bray")
  wf$steps[[4]]$preset$steps$ord$method  <- "pcoa"
  wf <- workflow_check(wf, "compare-groups")

  steps <- workflow_resolve(wf, x$summary, x$state)
  ord   <- Filter(function (s) s$page == "ordination", steps)[[1]]
  expect_identical(ord$request$steps$dist$metric, "weighted_unifrac")
  expect_length(ord$notes, 0L)
  expect_identical(ord$status, "ready")

  # gems has no tree: the next candidate, said in a note.
  gems <- local_gems_project()
  page_check_state(gems, roles = list(group = list("diarrhea")))
  g     <- workflow_context_of(gems)
  steps <- workflow_resolve(wf, g$summary, g$state)
  ord   <- Filter(function (s) s$page == "ordination", steps)[[1]]
  expect_identical(ord$request$steps$dist$metric, "bray")
  expect_match(ord$notes[[1]], "cannot use Weighted UniFrac", ignore.case = TRUE)
  expect_match(ord$notes[[1]], "Bray-Curtis", fixed = TRUE)
  # No candidate the data can use: the page's own default, said too.
  wf2 <- workflow_raw("compare-groups")
  wf2$steps[[4]]$preset$steps$dist$metric <- "unweighted_unifrac"
  wf2 <- workflow_check(wf2, "compare-groups")
  ord <- Filter(function (s) s$page == "ordination", workflow_resolve(wf2, g$summary, g$state))[[1]]
  expect_false(identical(ord$request$steps$dist$metric, "unweighted_unifrac"))
  expect_match(ord$notes[[1]], "so .* is suggested instead")

  # Counts: rarefaction curves and LinDA on the counts.
  steps <- workflow_resolve(workflows()[["compare-groups"]], x$summary, x$state)
  pages <- vapply(steps, `[[`, "", "page")
  expect_identical(steps[[which(pages == "reads")]]$status, "ready")
  expect_identical(steps[[which(pages == "da-test")]]$request$steps$test$test, "linda")
  expect_identical(steps[[which(pages == "da-test")]]$request$preparation$rank, "Genus")

  # Proportions: no rarefaction (the step says why), and a test the
  # proportions allow.
  page_check_state(op, data_type = "proportions", roles = list(group = list("Body Site")))
  x     <- workflow_context_of(op)
  steps <- workflow_resolve(workflows()[["compare-groups"]], x$summary, x$state)
  pages <- vapply(steps, `[[`, "", "page")
  expect_identical(steps[[which(pages == "reads")]]$status, "unmet")
  expect_match(steps[[which(pages == "reads")]]$message, "whole-number counts")
  da <- steps[[which(pages == "da-test")]]
  expect_identical(da$status, "ready")
  def  <- page_def("da-test")
  data <- check_data(x$summary, x$state)
  m    <- step_method(def$chain$test, da$request$steps$test$test)
  expect_null(step_disabled(def$chain$test, list(test = m$id, groups = "Body Site"), data)[[m$id]])
  expect_match(step_disabled(def$chain$test, list(test = "deseq2", groups = "Body Site"), data)[["deseq2"]], "whole-number counts")
  expect_identical(m$choice$tier, "recommended")

  # Every step of every workflow, resolved for a project, is what the page
  # takes: checked as the page checks a request.
  for (s in steps) if (s$status == "ready") {
    sent <- json_read(as.character(toJSON(page_schema_json(s$request), null = "null", digits = NA)))
    expect_null(check_page_request(s$page, sent, x$summary, x$state)$needs, info = s$title)
  }
})


test_that("a step's preset carries the answers: columns, model formulas and branches", {

  op <- local_r5_project()
  started <- workflow_post(op, "/api/workflow/start", list(workflow = "repeated-measures",
    answers = list(subject = "Subject", time = "Day", group = "Arm", taxa = "yes")))
  steps <- started$steps
  by    <- function (n) Filter(function (s) s$number == n, steps)[[1]]

  expect_identical(by(3)$request$steps$test$formula, "~ Day + Arm + (1 | Subject)")
  expect_identical(by(4)$request$steps$test$strata, "Subject")
  expect_identical(by(4)$request$plot$args$groups, "Day")
  expect_true(5L %in% vapply(steps, `[[`, 1L, "number"))

  # The settings as the page keeps them: v, o, p, q (and r).
  expect_identical(by(4)$settings$v$test$groups, "Day")
  expect_identical(by(4)$settings$p, list(step = "ord", type = "scatter"))
  expect_identical(by(4)$settings$q$`ord/scatter`$groups, "Day")
  expect_identical(by(2)$settings$o$dists, TRUE)

  # Without the group, no response curves; without taxa, no feature volatility.
  started <- workflow_post(op, "/api/workflow/start", list(workflow = "repeated-measures",
    answers = list(subject = "Subject", time = "Day", group = "", taxa = "no")))
  numbers <- vapply(started$steps, `[[`, 1L, "number")
  expect_identical(numbers, 1:4)
  expect_identical(Filter(function (s) s$number == 3, started$steps)[[1]]$request$steps$test$formula, "~ Day + (1 | Subject)")

  # A name that is not syntactic goes into a formula in backticks.
  expect_identical(formula_name(c("Day", "Body Site")), c("Day", "`Body Site`"))

  # The outcome's kind picks the branch: numbers, categories, two of them.
  gems <- local_gems_project()
  s1 <- workflow_post(gems, "/api/workflow/start", list(workflow = "predict-outcome", answers = list(outcome = "age")))$steps
  expect_identical(vapply(s1, `[[`, "", "page"), c("random-forest", "random-forest", "coda-lasso"))
  expect_identical(s1[[1]]$request$plot$type, "scatter")
  s2 <- workflow_post(gems, "/api/workflow/start", list(workflow = "predict-outcome", answers = list(outcome = "country", signature = "yes")))$steps
  expect_identical(vapply(s2, `[[`, "", "page"), c("stacked-bars", "random-forest", "random-forest", "random-forest"))
  expect_identical(s2[[4]]$request$plot$type, "pr")
  s3 <- workflow_post(gems, "/api/workflow/start", list(workflow = "predict-outcome", answers = list(outcome = "diarrhea", signature = "yes")))$steps
  expect_identical(vapply(s3, `[[`, "", "page"), c("stacked-bars", "random-forest", "random-forest", "coda-lasso", "random-forest"))
  expect_identical(s3[[4]]$request$steps$lasso$y, "diarrhea")
})


#______________________________________________________________________________
# Progress and the visit log

test_that("where a workflow stands is saved with the project, through save, save as and reopening", {

  op <- local_open_project()
  workflow_post(op, "/api/workflow/start", list(workflow = "compare-groups", answers = list(group = "Body Site")))

  mine <- list(v = list(dist = list(metric = "jaccard"), ord = list(method = "pcoa")), o = list(test = FALSE),
               p = list(step = "ord", type = "scatter"), q = list(`ord/scatter` = list(groups = list("Sex"))))
  run <- workflow_post(op, "/api/workflow/progress", list(workflow = "compare-groups", step = 4L,
    settings = as.character(jsonlite::toJSON(mine, auto_unbox = TRUE))))$run
  expect_identical(run$step, 4L)
  expect_identical(run$settings$`4`$v$dist$metric, "jaccard")
  # A list of one stays a list.
  expect_identical(run$settings$`4`$q$`ord/scatter`$groups, list("Sex"))
  expect_false(run$finished)

  # Settings of the wrong shape, or for a step that does not exist.
  resp <- op$post("/api/workflow/progress", list(workflow = "compare-groups", step = 4L, settings = '{"x": 1}'))
  expect_identical(resp$status, 400L)
  expect_identical(op$post("/api/workflow/progress", list(workflow = "compare-groups", step = 40L))$status, 400L)
  expect_identical(op$post("/api/workflow/progress", list(workflow = "gradient", step = 1L))$status, 400L)

  # Reset one step to the suggested settings; the last step finished.
  workflow_post(op, "/api/workflow/progress", list(workflow = "compare-groups", step = 5L, of = 5L,
    settings = '{"v": {"test": {"test": "permanova"}}}'))
  run <- workflow_post(op, "/api/workflow/progress", list(workflow = "compare-groups", step = 6L, of = 5L, reset = TRUE, finished = TRUE))$run
  expect_null(run$settings$`5`)
  expect_identical(run$settings$`4`$v$dist$metric, "jaccard")
  expect_true(run$finished)

  # Save as: the new project has the run; the working copy is now its.
  resp <- op$post("/api/project/save_as", list(title = "Mine", description = "<p>Mine.</p>"))
  expect_identical(resp$status, 200L)
  draft <- workflow_draft_of(op)
  rows  <- DBI::dbGetQuery(op$DB, "SELECT * FROM workflow_runs WHERE project_id = ?", params = list(draft$project_id))
  expect_identical(rows$workflow, "compare-groups")
  expect_identical(rows$step, 6L)
  run <- workflow_post(op, "/api/workflow/steps", list(workflow = "compare-groups"))$run
  expect_identical(run$settings$`4`$v$dist$metric, "jaccard")

  # A change, then Save: the project's row follows the working copy's.
  workflow_post(op, "/api/workflow/progress", list(workflow = "compare-groups", step = 2L))
  expect_identical(op$post("/api/project/save", list(title = "Mine", description = "<p>Mine.</p>"))$status, 200L)
  rows <- DBI::dbGetQuery(op$DB, "SELECT step FROM workflow_runs WHERE project_id = ?", params = list(draft$project_id))
  expect_identical(rows$step, 2L)

  # Reopened in a new session: the run is there. The demo project it came
  # from has none.
  key  <- DBI::dbGetQuery(op$DB, "SELECT access_key FROM projects WHERE project_id = ?", params = list(draft$project_id))$access_key
  resp <- handle_request(fake_request("POST", "/api/session/init", list(access_key = key)), op$app)
  other <- list(auth_token = sub("^auth_token=([A-Za-z0-9]+);.*$", "\\1", resp$headers[['Set-Cookie']]), session_key = resp$headers[['x-session-key']])
  post2 <- function (path, args = list()) response_json(handle_request(fake_request("POST", path, args, other), op$app))
  listed <- post2("/api/workflow/list")$workflows
  cg <- Filter(function (w) w$id == "compare-groups", listed)[[1]]
  expect_identical(cg$run$step, 2L)
  expect_true(cg$run$finished)
  expect_identical(post2("/api/workflow/steps", list(workflow = "compare-groups"))$run$settings$`4`$v$dist$metric, "jaccard")

  # Only with the project: hmp50, opened afresh, has no run.
  fresh  <- handle_request(fake_request("POST", "/api/session/init", list(access_key = "hmp50")), op$app)
  third  <- list(auth_token = sub("^auth_token=([A-Za-z0-9]+);.*$", "\\1", fresh$headers[['Set-Cookie']]), session_key = fresh$headers[['x-session-key']])
  listed <- response_json(handle_request(fake_request("POST", "/api/workflow/list", list(), third), op$app))$workflows
  expect_true(all(vapply(listed, function (w) is.null(w$run), logical(1))))

  # Forgetting a run.
  workflow_post(op, "/api/workflow/forget", list(workflow = "compare-groups"))
  expect_null(workflow_post(op, "/api/workflow/steps", list(workflow = "compare-groups"))$run)
})


test_that("the visit log and the Report say which workflow and step a result came from", {

  op <- local_open_project()
  done <- workflow_run_through(op, "compare-groups", list(group = "Body Site", taxa = "no"))
  numbers <- vapply(done$steps, `[[`, 1L, "number")

  visits <- workflow_post(op, "/api/visits")$visits
  guided <- Filter(function (v) identical(v$workflow, "compare-groups"), visits)
  expect_identical(length(guided), length(numbers))
  expect_setequal(vapply(guided, `[[`, 1L, "workflow_step"), numbers)
  pages <- vapply(guided, `[[`, "", "page")
  expect_identical(vapply(guided[order(vapply(guided, `[[`, 1L, "workflow_step"))], `[[`, "", "page"),
                   vapply(done$steps, `[[`, "", "page"))

  # The Report's items, labelled with the workflow and the step.
  items <- workflow_post(op, "/api/report/list")$items
  expect_identical(length(items), length(numbers))
  expect_true(all(vapply(items, function (it) identical(it$workflow, "compare-groups"), logical(1))))
  expect_identical(items[[3]]$workflow_label, "Guided Analysis: Compare groups of samples, step 3, Do the groups differ in diversity?")
  expect_identical(items[[1]]$workflow_title, "Compare groups of samples")
  expect_identical(workflow_label("compare-groups"), "Guided Analysis: Compare groups of samples")
  expect_null(workflow_label(NA_character_))
  expect_null(workflow_label("gone"))

  # The Report names the workflow, above its results and beside each.
  html <- report_workflows_html(lapply(items, function (it) list(workflow_title = paste("Guided Analysis:", it$workflow_title))))
  expect_match(html, "Compare groups of samples (results 1, 2, 3, 4, 5)", fixed = TRUE)
  run <- workflow_post(op, "/api/workflow/steps", list(workflow = "compare-groups"))$run
  expect_true(run$finished)
})


#______________________________________________________________________________
# Each workflow from start to end

test_that("compare groups runs end to end on hmp50", {
  op   <- local_open_project()
  done <- workflow_run_through(op, "compare-groups", list(group = "Body Site"))
  expect_identical(vapply(done$steps, `[[`, "", "page"), c("reads", "stacked-bars", "alpha", "ordination", "group-tests", "da-test"))
  for (s in done$steps) {
    expect_identical(s$status, "ready", info = s$title)
    expect_match(s$ran$image_url, "\\.png$", info = s$title)
    expect_null(s$ran$needs, info = s$title)
  }
  expect_match(done$steps[[5]]$ran$methods$text, "PERMANOVA|Permutational", ignore.case = TRUE)
  expect_identical(length(workflow_post(op, "/api/report/list")$items), 6L)
})


test_that("repeated measures runs end to end on a project with subjects and days", {
  op   <- local_r5_project()
  done <- workflow_run_through(op, "repeated-measures", list(subject = "Subject", time = "Day", group = "Arm"))
  expect_identical(vapply(done$steps, `[[`, "", "page"),
                   c("volatility", "volatility", "alpha", "ordination", "response-curves", "feature-volatility"))
  for (s in done$steps) {
    expect_identical(s$status, "ready", info = s$title)
    expect_match(s$ran$image_url, "\\.png$", info = s$title)
  }
  expect_match(done$steps[[3]]$ran$code, "(1 | Subject)", fixed = TRUE)
})


test_that("low biomass runs end to end on a project with blanks, DNA concentrations and plates", {
  op   <- local_controls_project()
  done <- workflow_run_through(op, "low-biomass", list(
    control = list(column = "Sample Type", levels = list("Blank")), concentration = "DNA ng/ul",
    batch = "Plate", group = "Body Site", very_low = "yes"))
  expect_identical(vapply(done$steps, `[[`, "", "page"),
                   c("contaminants", "contaminants", "contaminants", "stacked-bars", "alpha", "ordination"))
  for (s in done$steps) {
    expect_identical(s$status, "ready", info = s$title)
    expect_match(s$ran$image_url, "\\.png$", info = s$title)
  }
  # The other pages leave the blanks out.
  expect_match(done$steps[[4]]$ran$methods$text, "control", ignore.case = TRUE)
})


test_that("environmental gradient runs end to end on gems", {
  op   <- local_gems_project()
  done <- workflow_run_through(op, "gradient", list(gradient = "age", block = "country"))
  expect_identical(vapply(done$steps, `[[`, "", "page"), c("alpha", "ordination", "mantel", "explains"))
  for (s in done$steps) {
    expect_identical(s$status, "ready", info = s$title)
    expect_match(s$ran$image_url, "\\.png$", info = s$title)
  }
  expect_match(done$steps[[3]]$ran$code, "strata", fixed = TRUE)
})


test_that("what predicts an outcome resolves on gems, and its first step runs", {
  # Its steps resolve to pages the data can use; only the first is run:
  # the random forest and the log-ratio signature on all of gems took two
  # minutes, and their pages are tested on their own (test-pages-prediction.R).
  op   <- local_gems_project()
  done <- workflow_run_through(op, "predict-outcome", list(outcome = "diarrhea", signature = "yes"), run = 1L)
  expect_identical(vapply(done$steps, `[[`, "", "page"), c("stacked-bars", "random-forest", "random-forest", "coda-lasso", "random-forest"))
  for (s in done$steps) expect_identical(s$status, "ready", info = s$title)
  expect_match(done$steps[[1]]$ran$image_url, "\\.png$")
  # The second step asks for the random forest's ROC curve.
  expect_identical(done$steps[[2]]$request$plot$type, "roc")
  # The last, how many of the samples it flags are right: its
  # precision-recall curve (test-pages-prediction.R runs it).
  expect_identical(done$steps[[5]]$request$plot$type, "pr")
  expect_identical(done$steps[[5]]$number, 6L)
})
