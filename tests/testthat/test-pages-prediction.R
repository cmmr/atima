# The pages of the area "Prediction": Random forest and Log-ratio
# signature, on the demo project hmp50.

test_that("Random forest predicts the sample groups, or a number", {

  op <- local_open_project()
  r5_set_state(op, list(confirmed = TRUE, roles = list(group = list("Body Site")),
    preparation = list(rank = "Genus", depth = list(route = "rarefy", depth = 1000))))

  schema <- response_json(op$post("/api/page/schema", list(page = "random-forest")))$page
  y <- Filter(function (p) p$name == "y", schema$steps[[1]]$params)[[1]]
  expect_identical(y$default, "Body Site")
  expect_true(y$wired)

  body <- expect_page_works(op, "random-forest", list(steps = list(rf = list(n_trees = 100))))
  expect_identical(body$plot$type, "bar")
  expect_true(all(c("bar", "roc", "pr", "heatmap") %in% unlist(body$plots[[1]]$types)))
  expect_identical(vapply(body$tables, `[[`, "", "title"),
                   paste0("Random Forest: ", c("importance", "performance", "roc", "pr")))
  expect_match(body$code, "<- random_forest(genera,", fixed = TRUE)
  expect_match(body$code, "y = \"Body Site\"", fixed = TRUE)

  # A number: predicted against observed values.
  body <- expect_page_works(op, "random-forest", list(steps = list(rf = list(y = "BMI", n_trees = 100))))
  expect_true("scatter" %in% unlist(body$plots[[1]]$types))
})


test_that("Random forest and the log-ratio signature draw precision-recall curves of groups", {

  op <- local_open_project()
  r5_set_state(op, list(confirmed = TRUE, roles = list(group = list("Sex")),
    preparation = list(rank = "Genus", depth = list(route = "rarefy", depth = 1000))))

  # Two groups: one curve, its table, and the area under it with the AUC.
  body <- r5_run(op, "random-forest", list(steps = list(rf = list(n_trees = 100)), plot = list(step = "rf", type = "pr")))
  expect_identical(body$plot, list(step = "rf", type = "pr"))
  expect_gt(file.size(file.path(op$temp, basename(body$image_url))), 3000)
  expect_true(all(c("auc", "auprc") %in% unlist(body$tables[[2]]$columns)))
  pr <- body$tables[[4]]
  expect_identical(pr$title, "Random Forest: pr")
  expect_identical(unlist(pr$columns), c("class", "recall", "precision", "threshold"))
  expect_identical(unlist(body$tables[[3]]$columns)[1], "class")
  expect_match(body$code, "plot_pr(rf)", fixed = TRUE)
  env <- r5_eval_code(op, body$code)
  expect_equal(as.data.frame(env$rf, part = "pr")$precision, vapply(pr$rows, function (r) as.numeric(r[[3]]), 1), tolerance = 1e-5)

  # More than two groups: the macro and micro averages.
  body <- r5_run(op, "random-forest", list(steps = list(rf = list(y = "Body Site", n_trees = 100)), plot = list(step = "rf", type = "pr")))
  expect_identical(body$plot$type, "pr")
  expect_true(all(c("auprc_macro", "auprc_micro") %in% unlist(body$tables[[2]]$columns)))

  # A number has no curves: asked for by name, the page says what to change
  # rather than draw another figure; left to the page, it draws its own.
  needs <- r5_run(op, "random-forest", list(steps = list(rf = list(y = "BMI", n_trees = 100)), plot = list(step = "rf", type = "pr")))$needs
  expect_length(needs, 1L)
  expect_identical(needs[[1]][c("step", "param", "label", "box")], list(step = "rf", param = "y", label = "Outcome", box = "Random forest"))
  expect_match(needs[[1]]$message, "^Precision-recall curves are drawn for an outcome of groups, and this model predicts a number")
  expect_match(r5_run(op, "random-forest", list(steps = list(rf = list(y = "BMI", n_trees = 100)), plot = list(step = "rf", type = "roc")))$needs[[1]]$message,
               "^ROC curves are drawn")
  body <- r5_run(op, "random-forest", list(steps = list(rf = list(y = "BMI", n_trees = 100))))
  expect_identical(body$plot$type, "bar")
  expect_identical(vapply(body$tables, `[[`, "", "title"), c("Random Forest: importance", "Random Forest: performance"))

  # The lasso of two groups, cross-validated, and of pairs.
  schema <- response_json(op$post("/api/page/schema", list(page = "coda-lasso")))$page
  expect_true(all(c("lasso pr", "pairwise pr") %in% vapply(schema$plots, function (p) paste(p$step, p$type), "")))
  body <- r5_run(op, "coda-lasso", list(steps = list(lasso = list(n_folds = 5)), plot = list(step = "lasso", type = "pr")))
  expect_identical(body$plot, list(step = "lasso", type = "pr"))
  expect_match(body$code, "plot_pr(lasso)", fixed = TRUE)
  body <- r5_run(op, "coda-lasso", list(steps = list(lasso = list(n_folds = 5), pairwise = list(n_folds = 5)), plot = list(step = "pairwise", type = "pr")))
  expect_identical(body$plot, list(step = "pairwise", type = "pr"))
  needs <- r5_run(op, "coda-lasso", list(steps = list(lasso = list(y = "BMI", n_folds = 5)), plot = list(step = "lasso", type = "pr")))$needs
  expect_identical(needs[[1]][c("param", "box")], list(param = "y", box = "Log-ratio signature"))

  # The tab's name.
  skip_if_not_installed("V8")
  js  <- V8::v8()
  src <- paste(readLines(system.file("www", "js", "schema.js", package = "atima"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  js$eval(gsub("(^|\n)export ", "\\1", src))
  expect_identical(js$get("plotLabel('pr')"), "Precision-recall")
  expect_identical(js$get("plotLabel('roc')"), "ROC")
})


test_that("Random forest without groups asks for what to predict", {
  op   <- local_open_project()
  set_roles(op, json_empty())
  resp <- op$post("/api/page/run", list(page = "random-forest", request = list()))
  expect_identical(resp$status, 200L)
  expect_match(response_json(resp)$needs[[1]]$message, "under 'Outcome' in the Random forest box", fixed = TRUE)
})


test_that("Log-ratio signature finds the features whose log-ratios predict two groups", {

  op <- local_open_project()
  r5_set_state(op, list(confirmed = TRUE, roles = list(group = list("Sex")),
    preparation = list(rank = "Genus", depth = list(route = "rarefy", depth = 1000))))

  body <- expect_page_works(op, "coda-lasso", list(steps = list(lasso = list(n_folds = 5), pairwise = list(n_folds = 5))))
  expect_identical(body$plot$type, "signature")
  expect_identical(vapply(body$plots, `[[`, "", "step"), c("lasso", "pairwise"))
  expect_match(body$code, "<- coda_lasso(genera,", fixed = TRUE)
  expect_match(body$code, "<- coda_lasso_pairwise(genera,", fixed = TRUE)

  # A number.
  body <- expect_page_works(op, "coda-lasso", list(steps = list(lasso = list(y = "BMI", n_folds = 5))), plots = FALSE)
  expect_match(body$code, "y = \"BMI\"", fixed = TRUE)
})
