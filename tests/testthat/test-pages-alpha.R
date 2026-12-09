# The pages of the area "Alpha diversity" (`R/pages-alpha.R`): their
# controls, and what each gives back on the demo data, with its defaults and
# with other methods.


test_that("Compare: a metric of each sample, tested between the groups", {

  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))

  schema <- page_schema_of(op, "alpha")
  expect_page_schema(schema, c("alpha", "test"))
  test <- Filter(function (s) s$name == "test", schema$steps)[[1]]
  expect_identical(Filter(function (p) p$name == "groups", test$params)[[1]]$default, "Body Site")
  expect_identical(test$title, "Diversity test")
  metric <- Filter(function (p) p$name == "metric", schema$steps[[1]]$params)[[1]]
  expect_identical(metric$default, "shannon")
  expect_identical(metric$choices[[1]]$tier, "recommended")

  # Defaults: Shannon, Kruskal-Wallis between the body sites.
  body <- page_run(op, "alpha")
  expect_identical(body$plot$type, "box")
  expect_identical(body$tables[[1]]$title, "Kruskal-Wallis Test of Shannon Diversity Index")
  expect_identical(unlist(body$tables[[2]]$columns), c("sample", "shannon"))
  expect_page_result(op, "alpha", body, c("test", "alpha"),
    words = c("Shannon", "Kruskal", "rarefied"),
    calls = c("shannon(counts", "alpha_kruskal(alpha, groups = \"Body Site\", data = metadata)", "plot_box(test"))
  expect_page_formats(op, "alpha")

  # Another metric and test: observed features, against a number. A
  # correlation test has only a scatter plot; the box plot asked for falls
  # back to it.
  body <- page_run(op, "alpha", list(
    steps = list(alpha = list(metric = "observed"), test = list(test = "alpha_cor", groups = "Age")),
    plot  = list(step = "test", type = "box") ))
  expect_identical(body$plot$type, "scatter")
  expect_page_result(op, "alpha", body, c("test", "alpha"),
    words = c("Observed", "Correlation"), refs = 1,
    calls = c("observed(counts", "alpha_cor(alpha, groups = \"Age\", data = metadata)", "plot_scatter(test"))

  # Two groups, and the forest plot of their difference.
  body <- page_run(op, "alpha", list(
    steps = list(test = list(test = "alpha_wilcoxon", groups = "Sex")),
    plot  = list(step = "test", type = "forest") ))
  expect_identical(body$plot$type, "forest")
  expect_identical(body$tables[[1]]$title, "Wilcoxon Rank-Sum Test of Shannon Diversity Index")
})


test_that("Compare: depth-sensitive metrics warn on counts that are not rarefied, and are not refused", {

  op <- local_open_project()
  resp <- op$post("/api/project/state", list(state = list(
    confirmed = TRUE, roles = list(group = "Body Site"), preparation = list(depth = list(route = "as_is")) )))
  expect_identical(resp$status, 200L)

  schema <- page_schema_of(op, "alpha")
  metric <- Filter(function (p) p$name == "metric", schema$steps[[1]]$params)[[1]]
  find   <- function (id) Filter(function (ch) ch$id == id, metric$choices)[[1]]
  expect_match(find("observed")$warn, "Sensitive to sequencing depth")
  expect_null(find("observed")$disabled)
  expect_null(find("shannon")$warn)

  body <- page_run(op, "alpha", list(steps = list(alpha = list(metric = "observed"))))
  expect_match(body$preparation, "as is", ignore.case = TRUE)
  expect_no_match(body$code, "rarefy(", fixed = TRUE)
})


test_that("Compare without sample groups says what to choose", {

  op   <- local_open_project()
  set_roles(op, json_empty())
  resp <- op$post("/api/page/run", list(page = "alpha", request = list(steps = list(alpha = list(metric = "shannon")))))
  expect_identical(resp$status, 200L)
  expect_match(response_json(resp)$needs[[1]]$message, "Choose a column under 'Groups' in the Diversity test box", fixed = TRUE)
})


test_that("Richness estimates: curves from the counts before rarefying, and the optional estimates", {

  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))

  schema <- page_schema_of(op, "richness")
  expect_page_schema(schema, c("curve", "equal", "accum", "pool"))
  expect_match(schema$preparation, "before rarefying")

  # The groups from the roles are not given where mieco's rules rule them
  # out (without `incidence`), and the browser is told when they apply.
  curve  <- schema$steps[[1]]
  groups <- Filter(function (p) p$name == "groups", curve$params)[[1]]
  expect_true(any(vapply(groups$when, identical, logical(1), list(param = "incidence", is = TRUE))))
  # Nor is the metadata, which mieco's rules rule out with them.
  x       <- workflow_context_of(op)
  checked <- check_page_request("richness", list(), x$summary, x$state)
  expect_null(checked$steps$curve$args$groups)
  expect_identical(checked$steps$curve$withhold, "data")
  checked <- check_page_request("richness", list(steps = list(curve = list(incidence = TRUE))), x$summary, x$state)
  expect_identical(checked$steps$curve$args$groups, "Body Site")
  expect_length(checked$steps$curve$withhold, 0L)

  # Defaults: rarefaction and extrapolation of each sample's Hill numbers.
  body <- page_run(op, "richness")
  expect_identical(body$plot$type, "curve")
  expect_match(body$preparation, "before rarefying")
  expect_identical(body$tables[[1]]$columns[1:3], list("sample", "q", "observed"))
  expect_page_result(op, "richness", body, "curve",
    words = c("Hill numbers were interpolated and extrapolated over sequencing depths", "q = c\\(0, 1, 2\\)"), refs = 3,
    calls = c("hill_extrapolation(counts", "plot_curve(curve"))
  expect_no_match(body$code, "rarefy(", fixed = TRUE)
  expect_page_formats(op, "richness")

  # Everything switched on, by group where it can be: the accumulation
  # curve of each body site is the figure.
  body <- page_run(op, "richness", list(
    steps = list(curve = list(q = list(0)), equal = list(), accum = list(method = "random", permutations = 20), pool = list()),
    plot  = list(step = "accum", type = "curve") ))
  expect_identical(body$plot, list(step = "accum", type = "curve"))
  expect_page_result(op, "richness", body, c("curve", "accum", "equal", "pool"),
    calls = c("species_accumulation(counts", "groups = \"Body Site\"", "species_pool(counts", "hill_standardize(counts"), refs = 1)
  pool <- body$tables[[4]]
  expect_identical(pool$n_rows, 5L)
})


test_that("Richness estimates need whole-number counts", {

  op   <- local_open_project()
  biom <- rbiom::hmp50[1:10]$clone()
  biom$counts <- biom$counts / rep(Matrix::colSums(biom$counts), each = nrow(biom$counts))
  file <- withr::local_tempfile(fileext = ".biom")
  rbiom::write_biom(biom, file, format = "json")
  expect_identical(op$upload(file, "props.biom")$status, 200L)

  schema <- page_schema_of(op, "richness")
  expect_match(schema$unmet, "whole-number counts")
  expect_identical(op$post("/api/page/run", list(page = "richness", request = list(steps = list(curve = list()))))$status, 400L)
})
