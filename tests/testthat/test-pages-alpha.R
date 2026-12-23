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
    calls = c("shannon(biom", "alpha_kruskal(alpha, groups = \"Body Site\", data = biom)", "plot_box(test"))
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
    calls = c("observed(biom", "alpha_cor(alpha, groups = \"Age\", data = biom)", "plot_scatter(test"))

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
    calls = c("hill_extrapolation(biom", "plot_curve(curve"))
  expect_no_match(body$code, "rarefy(", fixed = TRUE)
  expect_page_formats(op, "richness")

  # Everything switched on, by group where it can be: the accumulation
  # curve of each body site is the figure.
  body <- page_run(op, "richness", list(
    steps = list(curve = list(q = list(0)), equal = list(), accum = list(method = "random", permutations = 20), pool = list()),
    plot  = list(step = "accum", type = "curve") ))
  expect_identical(body$plot, list(step = "accum", type = "curve"))
  expect_page_result(op, "richness", body, c("curve", "accum", "equal", "pool"),
    calls = c("species_accumulation(biom", "groups = \"Body Site\"", "species_pool(biom", "hill_standardize(biom"), refs = 1)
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


test_that("Compare: a trend test of ordered groups asks for their order, and says when nobody gave one", {

  op <- local_r5_project(roles = list(group = list("Body Site"), subject = "Subject"))
  on <- function (...) list(steps = list(test = c(list(test = "alpha_clme", n_bootstraps = 100), list(...))))

  # Its controls: the level order after the groups, what is known of each
  # column's order, and mieco's settings.
  schema <- page_schema_of(op, "alpha")
  test   <- Filter(function (s) s$name == "test", schema$steps)[[1]]
  own    <- stats::setNames(test$methods$alpha_clme, vapply(test$methods$alpha_clme, `[[`, "", "name"))
  expect_true(all(c("level_order", "patterns", "nodes", "statistic", "var_equal", "n_bootstraps", "p_adjust", "conf_level", "seed") %in% names(own)))
  expect_identical(own$level_order$orders[c("Body Site", "Age")], list(`Body Site` = "sorted", Age = "numeric"))
  expect_identical(vapply(own[c("level_order", "patterns", "nodes", "statistic", "var_equal")], `[[`, "", "tier"),
                   c(level_order = "main", patterns = "main", nodes = "main", statistic = "main", var_equal = "more"))
  expect_identical(own$nodes[c("type", "of")], list(type = "levels", of = "groups"))
  expect_identical(own$nodes$when, list(list(param = "patterns", some = list("umbrella", "valley", "tree", "tree_decreasing"))))
  expect_identical(own$statistic$default, "williams")
  expect_match(own$statistic$hint, "19% of the time at 24 samples", fixed = TRUE)
  expect_false("level_order" %in% vapply(unlist(test$methods[setdiff(names(test$methods), "alpha_clme")], recursive = FALSE), `[[`, "", "name"))

  # As it opens: the alphabetical order, flagged; the subjects of the roles
  # as a random intercept.
  body <- expect_page_works(op, "alpha", on())
  expect_match(unlist(body$warnings), "tested in alphabetical order (Anterior nares, Buccal mucosa, Mid vagina, Saliva, Stool), which nobody has confirmed", fixed = TRUE, all = FALSE)
  expect_match(body$code, "(1 | Subject)", fixed = TRUE)
  expect_no_match(body$code, "rbiom::mutate", fixed = TRUE)
  titles <- vapply(Filter(function (t) t$step == "test", body$tables), `[[`, "", "title")
  expect_identical(sub("^.*: ", "", titles), c("tests", "means", "constraints"))
  expect_identical(unlist(body$tables[[1]]$columns), c("metric", "pattern", "w", "p_value"))
  # A bootstrap p-value of 0 is below its bound, in every table.
  zero <- r5_run(op, "alpha", on(level_order = list("Mid vagina", "Anterior nares", "Buccal mucosa", "Stool", "Saliva")))$tables
  expect_identical(r5_rows(zero[[1]])$p_value, "< 0.01")
  expect_true(all(c("< 0.01", "1") %in% r5_rows(zero[[3]])$p_value))
  expect_true("< 0.04" %in% r5_rows(zero[[3]])$p_adjusted)
  expect_false(any(grepl("bound", unlist(lapply(zero, `[[`, "columns")))))
  # The subjects are for this test only: a linear model is what it was.
  expect_no_match(r5_run(op, "alpha", list(steps = list(test = list(test = "alpha_lm"))))$code, "Subject", fixed = TRUE)

  step <- page_def("alpha")$chain$test
  once <- list(columns = list(Subject = list(class = "categorical", n = c(1, 1, 1))))
  expect_true(takes_subjects(step, "alpha_clme", "Subject"))
  expect_false(takes_subjects(step, "alpha_clme", "Subject", once))      # one sample each: no intercept to fit
  expect_false(takes_subjects(step, "alpha_lm", "Subject"))
  expect_true(takes_subjects(page_def("dysbiosis")$chain$test, "alpha_lm", "Subject", once))

  # An order given: tested in it, said in the Methods, made in the code.
  o    <- c("Mid vagina", "Anterior nares", "Buccal mucosa", "Stool", "Saliva")
  body <- expect_page_works(op, "alpha", on(level_order = as.list(o)))
  expect_length(unlist(body$warnings), 0L)
  means <- Filter(function (t) endsWith(t$title, ": means"), body$tables)[[1]]
  expect_identical(r5_rows(means)$group, o)
  expect_match(body$methods$text, "with the levels of \"Body Site\" in the order \"Mid vagina\", \"Anterior nares\", \"Buccal mucosa\", \"Stool\" and \"Saliva\"", fixed = TRUE)
  expect_match(body$code, "factor(`Body Site`, levels = c(\"Mid vagina\", \"Anterior nares\"", fixed = TRUE)
  expect_match(body$code, "ordered = TRUE", fixed = TRUE)
  # Confirming the alphabetical order takes the warning away.
  expect_length(unlist(r5_run(op, "alpha", on(level_order = as.list(sort(o))))$warnings), 0L)

  # Samples left out: their level leaves the test, not the order.
  few <- r5_run(op, "alpha", c(on(level_order = as.list(o)), list(preparation = list(samples = list(`Body Site` = list("Saliva", "Stool", "Mid vagina"))))))
  expect_identical(r5_rows(Filter(function (t) endsWith(t$title, ": means"), few$tables)[[1]])$group, c("Mid vagina", "Stool", "Saliva"))

  # Numbers are tested in their order; an umbrella has a node.
  body <- r5_run(op, "alpha", on(groups = "Day"))
  expect_match(body$methods$text, "with the levels of \"Day\" in the order \"0\", \"7\", \"14\", \"21\" and \"28\"", fixed = TRUE)
  expect_length(unlist(body$warnings), 0L)
  body <- r5_run(op, "alpha", on(level_order = as.list(o), patterns = list("umbrella"), nodes = list("Buccal mucosa")))
  expect_match(r5_rows(body$tables[[1]])$pattern, "umbrella (Buccal mucosa)", fixed = TRUE)

  # What is wrong is at its control.
  need <- function (...) r5_run(op, "alpha", on(...))$needs[[1]]
  n <- need(level_order = as.list(o[1:4]))
  expect_identical(n[c("step", "param", "label", "box")], list(step = "test", param = "level_order", label = "Level order", box = "Diversity test"))
  expect_match(n$message, "leaves out 'Saliva'", fixed = TRUE)
  expect_match(need(level_order = as.list(c(o, "Skin")))$message, "names 'Skin', which 'Body Site' does not have", fixed = TRUE)
  expect_identical(need(nodes = list("Stool"))$param, "nodes")
  expect_identical(need(patterns = list("tree"), nodes = list("Skin"))$param, "nodes")

  # For the browser, a node without a pattern that has one is not in force.
  said <- response_json(op$post("/api/page/resolve", list(page = "alpha", request = on(patterns = list("increasing"), nodes = list("Stool")))))
  expect_false(said$steps$test$params$nodes$active)
  expect_match(said$steps$test$params$nodes$why, "Only used when Patterns has umbrella", fixed = TRUE)
  expect_length(said$needs, 0L)
  said <- response_json(op$post("/api/page/resolve", list(page = "alpha", request = on(patterns = list("tree")))))
  expect_true(said$steps$test$params$nodes$active)

  # Two orders of one column are two results in the visit log.
  expect_match(visit_settings("alpha", list(needed = "test", steps = list(test = list(fn = "alpha_test", args = list(), order = list(column = "a", from = "given", levels = c("y", "x"))))), list(preparation = list()))$summary,
               "in the order y, x", fixed = TRUE)
})
