# The pages of the area "Longitudinal": Volatility, Feature volatility and
# Response curves, on hmp50 with a made-up subject, day and arm
# (`r5_biom_file()`).

test_that("the longitudinal pages need a subject and a time, or a time and groups", {

  op <- local_r5_project()
  for (page in c("volatility", "feature-volatility", "response-curves")) {
    schema <- response_json(op$post("/api/page/schema", list(page = page)))$page
    expect_match(schema$unmet, "needs to know which column holds", info = page)
    expect_identical(op$post("/api/page/run", list(page = page))$status, 400L)
  }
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

  # The features themselves: at Genus (atima's rank) mieco's plot of the
  # features' importance runs out of margin for the genera's names at
  # 640 x 480 ("figure margins too large"; it draws at 900 x 700).
  body <- expect_page_works(op, "feature-volatility", list(preparation = list(rank = ".otu"), steps = list(fv = list(n_trees = 50, n_bootstraps = 100))))
  expect_identical(body$plot$type, "volatility")
  expect_match(body$tables[[1]]$title, "features")

  body <- expect_page_works(op, "response-curves", list(steps = list(prc = list(permutations = 99))))
  expect_identical(body$plot$type, "prc")
  expect_length(body$tables, 2L)
  expect_match(body$code, "<- principal_response_curves(genera,", fixed = TRUE)
  expect_match(body$code, "treatment = \"Arm\"", fixed = TRUE)
})
