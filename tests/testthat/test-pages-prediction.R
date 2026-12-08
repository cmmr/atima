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
  expect_true(all(c("bar", "roc", "heatmap") %in% unlist(body$plots[[1]]$types)))
  expect_identical(vapply(body$tables, `[[`, "", "title"), c("Random Forest: importance", "Random Forest: performance"))
  expect_match(body$code, "rf       <- random_forest(counts,", fixed = TRUE)
  expect_match(body$code, "y = \"Body Site\"", fixed = TRUE)

  # A number: predicted against observed values.
  body <- expect_page_works(op, "random-forest", list(steps = list(rf = list(y = "BMI", n_trees = 100))))
  expect_true("scatter" %in% unlist(body$plots[[1]]$types))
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
  expect_match(body$code, "lasso    <- coda_lasso(counts,", fixed = TRUE)
  expect_match(body$code, "pairwise <- coda_lasso_pairwise(counts,", fixed = TRUE)

  # A number.
  body <- expect_page_works(op, "coda-lasso", list(steps = list(lasso = list(y = "BMI", n_folds = 5))), plots = FALSE)
  expect_match(body$code, "y = \"BMI\"", fixed = TRUE)
})
