# The pages of the area "Longitudinal": Volatility, Feature volatility,
# Response curves, Tensor factorization and Dysbiosis score, on hmp50 with a made-up subject, day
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


test_that("Tensor factorization: the subjects as points, and their trajectories", {

  op  <- local_r5_project(roles = list(subject = "Subject", time = "Day", group = list("Arm")))
  sch <- page_schema_of(op, "tensor-factorization")
  expect_null(sch$unmet)
  p   <- stats::setNames(sch$steps[[1]]$params, vapply(sch$steps[[1]]$params, `[[`, "", "name"))
  expect_setequal(names(p), c("subjects", "states", "n_axes", "max_iters", "max_power_iters", "n_starts", "tol",
                              "min_sample_count", "min_feature_count", "min_feature_frequency"))
  expect_identical(c(p$subjects$default, p$states$default), c("Subject", "Day"))
  expect_identical(vapply(p[c("n_axes", "n_starts")], `[[`, "", "tier"), c(n_axes = "main", n_starts = "more"))
  expect_identical(c(p$n_axes$min, p$n_axes$max), c(1L, 10L))
  # What is fitted to an ordination of samples is not offered on one of
  # subjects, nor the scalings mieco refuses it.
  plots <- stats::setNames(sch$plots, vapply(sch$plots, `[[`, "", "type"))
  expect_identical(names(plots), c("scatter", "rank", "curve", "null"))
  expect_identical(vapply(sch$plots, `[[`, "", "step"), c("tensor", "tensor", "tensor", "test"))
  expect_false(any(c("contours", "arrows_rank", "scaling") %in% vapply(plots$scatter$params, `[[`, "", "name")))
  axes <- Filter(function (q) q$name == "axes", Filter(function (q) q$type == "curve", sch$plots)[[1]]$params)[[1]]
  expect_identical(axes[c("label", "default", "tier")], list(label = "Component", default = 1L, tier = "main"))

  body <- expect_page_works(op, "tensor-factorization")
  expect_identical(body$plot, list(step = "tensor", type = "scatter"))
  expect_identical(sub("^.*: ", "", vapply(body$tables, `[[`, "", "title")),
                   c("scores", "axes", "loadings", "state loadings", "trajectories", "feature trajectories"))
  # A row of the scores is a subject, and is called one.
  expect_identical(unlist(body$tables[[1]]$columns), c("subject", "PC1", "PC2", "PC3"))
  expect_identical(body$tables[[1]]$n_rows, 10L)
  expect_identical(unlist(body$tables[[5]]$columns)[1:3], c("sample", "subject", "state"))
  expect_match(body$code, "tensor <- ctf(genera, subjects = \"Subject\", states = \"Day\", data = biom)", fixed = TRUE)
  expect_true(any(grepl("^Martino", body$methods$references)))

  body <- r5_run(op, "tensor-factorization", list(plot = list(step = "tensor", type = "curve", args = list(axes = 2, groups = "Arm"))))
  expect_match(body$code, "plot_curve(tensor, axes = 2, groups = \"Arm\", data = biom)", fixed = TRUE)
  # The two cautions of its help page.
  expect_match(plot_description("tensor-factorization", "tensor", "curve"), "not in order of importance", fixed = TRUE)
  expect_match(plot_description("tensor-factorization", "tensor", "scatter"), "not the first component of the trajectories", fixed = TRUE)

  # Its warnings: samples of one subject at one state, and fewer axes.
  body <- r5_run(op, "tensor-factorization", list(steps = list(tensor = list(subjects = "Arm", n_axes = 5))))
  expect_match(unlist(body$warnings), "share a subject and state with another sample; their counts are averaged", fixed = TRUE, all = FALSE)
  expect_match(unlist(body$warnings), "'Components' reduced from 5 to 1: the other axes show no variation", fixed = TRUE, all = FALSE)

  need <- r5_run(op, "tensor-factorization", list(steps = list(tensor = list(states = "Subject"))))$needs
  expect_identical(need[[1]]$param, "states")
  expect_match(need[[1]]$message, "'Subjects' and 'Time or state' must be different columns", fixed = TRUE)

  # It needs no role: the controls ask for both columns.
  r5_set_state(op, list(confirmed = TRUE, roles = json_empty()))
  expect_identical(vapply(r5_run(op, "tensor-factorization")$needs, `[[`, "", "param"), c("subjects", "states"))
})


test_that("Tensor factorization: a test of groups of subjects exchanges whole subjects, never samples", {

  op <- local_r5_project(roles = list(subject = "Subject", time = "Day", group = list("Arm")))

  # Neither the subjects it exchanges nor another way to permute is a choice.
  test <- page_schema_of(op, "tensor-factorization")$steps[[2]]
  expect_identical(test[c("name", "optional", "on")], list(name = "test", optional = TRUE, on = FALSE))
  expect_identical(vapply(test$params, `[[`, "", "name"), c("groups", "pairwise", "p_adjust", "permutations", "seed"))
  resp <- op$post("/api/page/run", list(page = "tensor-factorization", request = list(steps = list(test = list(plots = "Day")))))
  expect_identical(resp$status, 400L)
  expect_match(response_json(resp)$error$message, "`plots` is not an argument this page offers", fixed = TRUE)

  # Subjects of other sizes than the rest stay where they are, which it says.
  req  <- function (...) list(steps = list(...), plot = list(step = "test"))
  body <- expect_page_works(op, "tensor-factorization", req(test = list(pairwise = TRUE)))
  expect_identical(body$plot, list(step = "test", type = "null"))
  expect_match(body$code, "permanova(attr(tensor, \"dm\"),", fixed = TRUE)
  expect_match(body$code, "plots = \"Subject\"", fixed = TRUE)
  expect_match(unlist(body$warnings), "The 'Subjects' differ in their numbers of samples, and only those with the same number change places (1 of 10 can't)", fixed = TRUE, all = FALSE)
  mine <- Filter(function (t) t$step == "test", body$tables)
  expect_identical(sub("^.*: ", "", vapply(mine, `[[`, "", "title")), c("test", "pairwise"))

  # It is the test of permanova() itself, of the distances the result carries.
  ran <- r5_eval_code(op, body$code)
  expect_identical(ran$test$permutation, "whole plots")
  expect_equal(r5_rows(mine[[1]])$p_value, ran$test$p_value)

  # The subjects are those the model was made of, whatever the role says.
  body <- r5_run(op, "tensor-factorization", req(tensor = list(subjects = "Sex"), test = list(groups = "Arm")))
  expect_match(body$needs[[1]]$message, "changes within", fixed = TRUE)
  r5_set_state(op, list(confirmed = TRUE, roles = json_empty()))
  body <- r5_run(op, "tensor-factorization", req(tensor = list(subjects = "Subject", states = "Day"), test = list(groups = "Arm")))
  expect_null(body$needs)
  expect_match(body$code, "plots = \"Subject\"", fixed = TRUE)
  expect_setequal(vapply(r5_run(op, "tensor-factorization", req(test = list(groups = "Arm")))$needs, `[[`, "", "param"), c("subjects", "states"))

  # What changes within the subjects is not theirs to test: mieco refuses it,
  # at the control, before any worker starts, with what to choose here.
  need <- r5_run(op, "tensor-factorization", req(tensor = list(subjects = "Subject", states = "Day"), test = list(groups = "Day")))$needs[[1]]
  expect_identical(need[c("step", "param")], list(step = "test", param = "groups"))
  expect_match(need$message, "Groups must be the same in all the samples of each of Subjects: \"Day\" changes within \"Subject\". The test exchanges whole subjects, so choose a variable of theirs", fixed = TRUE)
  resolve <- function (page, request) response_json(op$post("/api/page/resolve", list(page = page, request = request)))$needs
  ask <- req(tensor = list(subjects = "Subject", states = "Day"), test = list(groups = "Day"))
  expect_identical(resolve("tensor-factorization", c(ask, list(preparation = list(depth = list(route = "as_is"))))), list(need))
  # Where only the worker knows (samples are left out), it says the same.
  ask <- c(ask, list(preparation = list(samples = list(Sex = list("Female")))))
  expect_length(resolve("tensor-factorization", ask), 0)
  expect_identical(r5_run(op, "tensor-factorization", ask)$needs[[1]], need)
  # Nor is anything run without the subjects.
  step <- page_def("tensor-factorization")$chain$test
  expect_match(plots_need(step, list(groups = "Arm"), data.frame(Arm = "a"))$message, "none are named", fixed = TRUE)
})


test_that("a test that exchanges whole subjects refuses what changes within them, on every page that has one", {

  op  <- local_r5_project(roles = list(subject = "Subject", time = "Day", group = list("Arm")))
  run <- function (...) r5_run(op, "group-tests", list(steps = list(test = list(plots = "Subject", permutations = 99L, ...))))

  # The treatment is the subjects'; the time is allowed for, not tested.
  body <- run()
  expect_null(body$needs)
  expect_match(body$code, "plots = \"Subject\"", fixed = TRUE)
  body <- run(given = "Day")
  expect_null(body$needs)
  expect_identical(r5_eval_code(op, body$code)$test$permutation, "whole plots")
  expect_match(body$methods$text, "exchanged whole plots, keeping together the samples with the same \"Subject\"", fixed = TRUE)

  # Tested, it is refused, with the ways out that this page has.
  need <- run(groups = "Day")$needs[[1]]
  expect_identical(need[c("step", "param")], list(step = "test", param = "groups"))
  expect_match(need$message, "\"Day\" changes within \"Subject\". To test it, choose \"Subject\" under Block by instead of Plots; to only allow for it, put \"Day\" under Adjust for", fixed = TRUE)
  expect_no_match(need$message, "Split by")
  expect_null(r5_run(op, "group-tests", list(steps = list(test = list(groups = "Day", strata = "Subject", permutations = 99L))))$needs)
  need <- run(groups = NA, formula = "~ Arm + Day")$needs[[1]]
  expect_identical(need$param, "formula")
  expect_match(need$message, "must test what is the same in all the samples of each of Plots", fixed = TRUE)
  expect_null(run(groups = NA, formula = "~ Arm + Condition(Day)")$needs)

  # The response curves' own test.
  prc <- function (treatment) r5_run(op, "response-curves", list(steps = list(prc = list(treatment = treatment, plots = "Subject", permutations = 99L)), preparation = list(depth = list(route = "as_is"))))
  expect_null(prc("Arm")$needs)
  need <- prc("Sex")$needs[[1]]
  expect_identical(need$param, "treatment")
  expect_match(need$message, "\"Sex\" changes within \"Subject\". Give all the samples of one the same value", fixed = TRUE)

  # Any other message is left as it is.
  expect_identical(plots_words("`plots` must have at least two levels", page_def("group-tests")$chain$test, "permanova"), "`plots` must have at least two levels")
})
