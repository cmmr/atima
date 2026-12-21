# The pages of the area "Longitudinal": Volatility, Feature volatility,
# Response curves and Dysbiosis score, on hmp50 with a made-up subject, day
# and arm (`r5_biom_file()`).

test_that("the longitudinal pages need a subject and a time, or a time and groups", {

  op <- local_r5_project()
  for (page in c("volatility", "feature-volatility", "response-curves")) {
    schema <- response_json(op$post("/api/page/schema", list(page = page)))$page
    expect_match(schema$unmet, "needs to know which column holds", info = page)
    expect_identical(op$post("/api/page/run", list(page = page))$status, 400L)
  }

  # The dysbiosis score needs neither: only groups, one of which is the
  # controls, which the page asks for.
  schema <- response_json(op$post("/api/page/schema", list(page = "dysbiosis")))$page
  expect_null(schema$unmet)
  needs <- r5_run(op, "dysbiosis")$needs
  expect_identical(vapply(needs, `[[`, "", "param"), c("groups", "control"))
})


test_that("Volatility draws alpha diversity over time, and the changes within subjects", {

  op <- local_r5_project(roles = list(subject = "Subject", time = "Day", group = list("Arm")))

  schema <- response_json(op$post("/api/page/schema", list(page = "volatility")))$page
  steps  <- vapply(schema$steps, `[[`, "", "name")
  expect_identical(steps, c("alpha", "vol", "diffs", "dist", "dists"))
  vol <- Filter(function (s) s$name == "vol", schema$steps)[[1]]
  expect_false("x" %in% vapply(vol$params, `[[`, "", "name"))        # the alpha diversity is its input
  subjects <- Filter(function (p) p$name == "subjects", vol$params)[[1]]
  expect_identical(subjects$default, "Subject")
  expect_true(subjects$wired)
  expect_identical(Filter(function (p) p$name == "groups", vol$params)[[1]]$default, "Arm")

  body <- expect_page_works(op, "volatility")
  expect_identical(body$plot$type, "volatility")
  expect_match(body$tables[[1]]$title, "means")
  expect_match(body$code, "<- shannon(genera)", fixed = TRUE)
  expect_match(body$code, "<- volatility(alpha,", fixed = TRUE)
  expect_match(body$code, "subjects = \"Subject\"", fixed = TRUE)
  expect_match(body$methods$text, "Shannon")

  # With the changes within subjects, of alpha diversity and of composition.
  body <- expect_page_works(op, "volatility", list(steps = list(diffs = list(), dists = list())))
  expect_identical(vapply(body$plots, `[[`, "", "step"), c("vol", "diffs", "dists"))
  expect_match(body$code, "<- first_distances(dist", fixed = TRUE)
  expect_match(body$code, "<- first_differences(alpha", fixed = TRUE)
})


test_that("Feature volatility and Response curves run on the subjects' series", {

  op <- local_r5_project(roles = list(subject = "Subject", time = "Day", group = list("Arm")))

  # At Genus, atima's rank: mieco cuts the genera's names short to fit
  # (mieco 51a289e), so it draws at 640 x 480 too.
  body <- expect_page_works(op, "feature-volatility", list(steps = list(fv = list(n_trees = 50, n_bootstraps = 100))))
  expect_match(body$code, "count_rollup(biom, \"Genus\")", fixed = TRUE)
  expect_identical(body$plot$type, "volatility")
  expect_match(body$tables[[1]]$title, "features")

  body <- expect_page_works(op, "response-curves", list(steps = list(prc = list(permutations = 99))))
  expect_identical(body$plot$type, "prc")
  expect_length(body$tables, 2L)
  expect_match(body$code, "<- principal_response_curves(genera,", fixed = TRUE)
  expect_match(body$code, "treatment = \"Arm\"", fixed = TRUE)
})


test_that("Dysbiosis score: each sample's distance to the control group, and a test of the scores", {

  op <- local_r5_project(roles = list(subject = "Subject", group = list("Body Site")))

  schema <- response_json(op$post("/api/page/schema", list(page = "dysbiosis")))$page
  expect_identical(vapply(schema$steps, `[[`, "", "name"), c("dist", "score", "test"))
  score  <- Filter(function (s) s$name == "score", schema$steps)[[1]]
  params <- stats::setNames(score$params, vapply(score$params, `[[`, "", "name"))
  expect_false("dm" %in% names(params))                                   # the distances are its input
  expect_identical(params$groups$default, "Body Site")
  expect_true(params$groups$wired)
  expect_identical(params$subjects$default, "Subject")
  # The control group is one value of the groups, required, with no default.
  expect_identical(params$control[c("type", "of", "max_n", "required", "label")],
                   list(type = "levels", of = "groups", max_n = 1L, required = TRUE, label = "Control group"))
  expect_null(params$control$default)
  expect_false(Filter(function (s) s$name == "test", schema$steps)[[1]]$on)

  # Until it is chosen, the page says what to set, where the figure would be.
  needs <- r5_run(op, "dysbiosis")$needs
  expect_length(needs, 1L)
  expect_identical(needs[[1]][c("step", "param", "box")], list(step = "score", param = "control", box = "Dysbiosis score"))
  expect_identical(needs[[1]]$message, "Choose a value under 'Control group' in the Dysbiosis score box.")
  # A value the groups do not have, in mieco's words, at that control.
  needs <- r5_run(op, "dysbiosis", list(steps = list(score = list(control = "Gut"))))$needs
  expect_identical(needs[[1]]$param, "control")
  expect_match(needs[[1]]$message, "Stool", fixed = TRUE)

  body <- expect_page_works(op, "dysbiosis", list(steps = list(score = list(control = "Stool"))))
  expect_identical(body$plot, list(step = "score", type = "box"))
  expect_identical(unlist(body$tables[[1]]$columns), c("sample", "group", "control", "dysbiosis_score", "dysbiotic"))
  expect_identical(body$tables[[1]]$n_rows, 49L)
  expect_match(body$code, "<- dysbiosis_score(dist,", fixed = TRUE)
  expect_match(body$code, "control = \"Stool\"", fixed = TRUE)
  expect_match(body$code, "subjects = \"Subject\"", fixed = TRUE)
  expect_match(body$methods$text, "dysbiosis score", fixed = TRUE)
  expect_true(any(grepl("^Lloyd-Price", body$methods$references)))

  # The scores tested as alpha diversity is: between the groups, or in a
  # model with the subjects as a random effect.
  body <- expect_page_works(op, "dysbiosis", list(steps = list(score = list(control = "Stool"), test = list())))
  expect_identical(vapply(body$plots, `[[`, "", "step"), c("score", "test"))
  expect_match(body$code, "<- alpha_kruskal(score, groups = \"Body Site\"", fixed = TRUE)
  body <- r5_run(op, "dysbiosis", list(steps = list(score = list(control = "Stool"), test = list(test = "alpha_lm")), plot = list(step = "test")))
  expect_identical(body$plot$step, "test")
  expect_match(body$code, "(1 | Subject)", fixed = TRUE)
  expect_s3_class(r5_eval_code(op, body$code)$test, "mieco")
})
