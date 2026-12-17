# Contours on an ordination (R/contours.R): a numeric column fitted as a
# smooth surface over the finished ordination with mieco's ord_surface(),
# drawn over its samples; the ordination is not made again.

test_that("contours of a numeric column are fitted to the ordination, drawn over it, and in the code and the Methods", {

  op  <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  run <- function (args = list(), ...) {
    r <- op$post("/api/page/run", list(page = "ordination", request = list(plot = list(step = "ord", type = "scatter", args = args), ...)))
    list(status = r$status, json = response_json(r))
  }

  # The control: none, then the numeric columns.
  schema  <- response_json(op$post("/api/page/schema", list(page = "ordination")))$page
  scatter <- Find(function (p) p$step == "ord" && p$type == "scatter", schema$plots)
  ctl     <- Find(function (p) p$name == "contours", scatter$params)
  expect_identical(ctl$label, "Contours")
  expect_identical(ctl$default, "none")
  expect_identical(vapply(ctl$choices, `[[`, "", "id"), c("none", "Age", "BMI"))

  plain <- run()
  expect_identical(plain$status, 200L)
  expect_no_match(plain$json$code, "ord_surface")

  # The ordination is the cached one: no new step.
  steps <- function () length(list.files(file.path(op$REQ$CONFIG$data_dir, "cache", "atima"), pattern = "^step_"))
  n   <- steps()
  got <- run(list(contours = "Age"))
  expect_identical(got$status, 200L)
  expect_identical(steps(), n)
  expect_match(got$json$code, "surface <- ord_surface(ord, \"Age\", data = biom)\n\nplot_scatter(ord, ", fixed = TRUE)
  expect_true(endsWith(got$json$code, "\nplot_contour(surface, add = TRUE, labcex = 0.8)"))
  expect_match(got$json$methods$text, "ord_surface(", fixed = TRUE)
  expect_false(identical(got$json$image_url, plain$json$image_url))
  # The fit, as a table of its own.
  expect_identical(vapply(got$json$tables, function (t) as.character(t$title), "")[length(got$json$tables)], "Contours")

  # Its table downloads, as the others do.
  n_tables <- length(got$json$tables)
  dl <- op$post("/api/page/download", list(page = "ordination", what = "table", table = n_tables,
    request = list(plot = list(step = "ord", type = "scatter", args = list(contours = "Age")))))
  expect_identical(dl$status, 200L)
  expect_match(response_json(dl)$filename, "\\.csv$")

  # The same as R draws it.
  expect_s3_class(r5_eval_code(op, got$json$code)$surface, "mieco")

  # A column that is not numeric, or not the project's, is refused.
  bad <- run(list(contours = "Body Site"))
  expect_identical(bad$status, 400L)
  expect_match(bad$json$error$message, "not a numeric column")
  expect_identical(run(list(contours = "Nope"))$status, 400L)

  # On another ordination, and on What explains it's.
  expect_identical(op$post("/api/page/run", list(page = "ordination", request = list(
    steps = list(ord = list(method = "nmds")), plot = list(step = "ord", type = "scatter", args = list(contours = "BMI")))))$status, 200L)
})
