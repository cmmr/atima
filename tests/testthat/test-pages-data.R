# The pages of the area "Data check" (REVAMP.md, "Pages"): each has a chain
# from mieco's own descriptions, runs on the demo project with its defaults
# and with other settings, draws PNG, SVG and PDF, and gives a table, a
# Methods paragraph and R code that runs on its own.

data_summary <- function () {
  biom <- withCallingHandlers(rbiom::hmp50, warning = function (w) {
    if (grepl("native encoding|translated to UTF-8", conditionMessage(w))) invokeRestart("muffleWarning") })
  biom_summary(biom)
}

data_state <- function (summary, ...) {
  utils::modifyList(state_effective(list(), summary$detected), list(...), keep.null = TRUE)
}

data_step <- function (schema, name) Filter(function (s) s$name == name, schema$steps)[[1]]

# hmp50 has no controls: the nostril samples stand in for them, and BMI for
# the DNA concentration.
fake_controls <- list(column = "Body Site", levels = list("Anterior nares"))


test_that("the Data check pages are built, and say what they need", {

  ids <- c("reads", "zeros", "contaminants", "batch")
  expect_true(all(ids %in% built_pages()))

  summary <- data_summary()
  plain   <- data_state(summary)

  # Reads and zeros: any project with counts; they use the counts before
  # rarefying, and say so.
  for (id in c("reads", "zeros")) {
    schema <- page_schema(id, summary, plain)
    expect_null(schema$unmet, info = id)
    expect_match(schema$preparation, "counts as is", info = id)
    expect_match(schema$preparation, "before rarefying", info = id)
  }
  expect_match(page_unmet(page_def("reads"), data_state(summary, data_type = "proportions")), "whole-number counts")

  # Contaminants: the control samples or the DNA concentration.
  expect_match(page_schema("contaminants", summary, plain)$unmet, "negative controls or DNA concentration")
  expect_null(page_unmet(page_def("contaminants"), data_state(summary, roles = list(concentration = "BMI"))))
  expect_null(page_unmet(page_def("contaminants"), data_state(summary, roles = list(control = fake_controls))))
  overview <- unlist(lapply(pages_overview(), `[[`, "pages"), recursive = FALSE)
  contam   <- Filter(function (p) p$id == "contaminants", overview)[[1]]
  expect_identical(unlist(contam$needs$any_roles), c("control", "concentration"))

  # With controls, the page keeps them, says so, and gives decontam the
  # column that marks them; `neg` is not a control of the page.
  state  <- data_state(summary, roles = list(control = fake_controls, concentration = "BMI"))
  schema <- page_schema("contaminants", summary, state)
  expect_match(schema$preparation, "negative controls kept")
  step <- data_step(schema, "contaminants")
  expect_false("neg" %in% vapply(step$params, `[[`, "", "name"))
  expect_identical(Filter(function (p) p$name == "conc", step$params)[[1]]$default, "BMI")
  r <- check_page_request("contaminants", list(steps = list(noncontaminants = list())), summary, state)
  expect_identical(r$steps$contaminants$args$neg, "is_control")
  expect_identical(r$steps$contaminants$args$conc, "BMI")
  expect_identical(r$steps$noncontaminants$args$neg, "is_control")
  expect_error(check_page_request("contaminants", list(steps = list(contaminants = list(neg = "Sex"))), summary, state), "neg")

  # Batch effects: the batch role, wired into batch_correct(); mieco's
  # recommended methods first, and one the data allow by default.
  expect_match(page_schema("batch", summary, plain)$unmet, "batch")
  state  <- data_state(summary, roles = list(batch = "Sex"))
  step   <- data_step(page_schema("batch", summary, state), "correction")
  method <- Filter(function (p) p$name == "method", step$params)[[1]]
  expect_identical(method$default, "conqur")
  expect_identical(vapply(method$choices, `[[`, "", "tier")[1:2], c("recommended", "recommended"))
  expect_identical(Filter(function (p) p$name == "batch", step$params)[[1]]$default, "Sex")
  props <- data_state(summary, data_type = "proportions", roles = list(batch = "Sex"), preparation = list(depth = list(route = "as_is")))
  expect_identical(Filter(function (p) p$name == "method", data_step(page_schema("batch", summary, props), "correction")$params)[[1]]$default, "mmuphin")
  expect_identical(check_page_request("batch", list(), summary, props)$steps$correction$args$method, "mmuphin")
})


test_that("Reads and rarefaction runs, by default and with other settings", {

  op <- local_open_project()
  page_check_state(op, roles = list(group = list("Body Site")))

  body <- page_check(op, "reads", text = "Rarefaction", code = c("rarefaction_curve(biom", "plot_curve(rarefaction"))
  expect_no_match(body$code, "rarefy(", fixed = TRUE)          # the counts before rarefying
  expect_match(body$preparation, "before rarefying")

  page_check(op, "reads", list(steps = list(rarefaction = list(metric = "shannon", n_depths = 10)), plot = list(type = "curve", args = list(by = "coverage"))),
    code = c("metric = \"shannon\"", "by = \"coverage\""), formats = "png")
})


test_that("Zeros runs, by default and at another rank", {

  op <- local_open_project()

  body <- page_check(op, "zeros", text = "Zero", code = c("zero_pattern(genera)", "plot_heatmap(zeros"))
  expect_identical(unlist(body$tables[[1]]$columns), c("feature", "zero_fraction"))
  page_check(op, "zeros", list(preparation = list(rank = "Genus"), plot = list(type = "heatmap", args = list(n_features = 20))),
    code = c("genera <- count_rollup(biom, \"Genus\")", "zero_pattern(genera)", "n_features = 20"), formats = "png")
})


test_that("Contaminants runs with controls, with the DNA concentration, and with both", {

  op <- local_open_project()

  # The prevalence test, with the control samples kept.
  page_check_state(op, roles = list(control = fake_controls), preparation = list(rank = "Genus"))
  body <- page_check(op, "contaminants", text = c("decontam", "Negative controls were the samples whose"),
    code = c("biom <- rbiom::mutate(biom, is_control = `Body Site` %in% \"Anterior nares\")", "decontam(genera,", "neg = \"is_control\"", "data = biom"))
  expect_match(body$preparation, "negative controls kept")
  expect_no_match(body$code, "rarefy(", fixed = TRUE)
  expect_true(any(grepl("prev_neg", unlist(body$tables[[1]]$columns))))

  # And the features that are not contaminants.
  body <- page_check(op, "contaminants", list(steps = list(noncontaminants = list(threshold = 0.3)), plot = list(step = "noncontaminants", type = "histogram")),
    code = c("decontam_not(genera", "threshold = 0.3", "neg = \"is_control\""), formats = "png")
  expect_identical(vapply(body$tables, `[[`, "", "step"), c("contaminants", "noncontaminants"))

  # Both tests, with batches.
  page_check_state(op, roles = list(control = fake_controls, concentration = "BMI", batch = "Sex"), preparation = list(rank = "Genus"))
  page_check(op, "contaminants", list(steps = list(contaminants = list(method = "combined")), plot = list(type = "scatter")),
    code = c("conc = \"BMI\"", "batch = \"Sex\"", "method = \"combined\""), formats = "png")

  # The frequency test alone, without controls.
  page_check_state(op, roles = list(concentration = "BMI"), preparation = list(rank = "Genus"))
  body <- page_check(op, "contaminants", code = c("decontam(genera,", "conc = \"BMI\""), formats = "png")
  expect_no_match(body$code, "is_control", fixed = TRUE)
})


test_that("Batch effects runs, by default and with another method", {

  op <- local_open_project()
  page_check_state(op, roles = list(batch = "Sex"), preparation = list(rank = "Genus"))

  # ConQuR's result has one plot, which is drawn.
  body <- page_check(op, "batch", text = "ConQuR", code = c("conqur(genera, batch = \"Sex\", data = biom)", "plot_means(correction"))
  expect_identical(body$plot$type, "means")
  expect_identical(unlist(body$plots[[1]]$types), "means")
  expect_gte(body$tables[[1]]$n_rows, 40)

  # Another method, and its other plot.
  page_check(op, "batch", list(steps = list(correction = list(method = "combat_seq")), plot = list(type = "shrinkage")),
    code = c("combat_seq(genera", "plot_shrinkage(correction"), formats = "png")

  # A plot asked for that the result does not have: the result's own, with a note.
  body <- page_check_run(op, "batch", list(plot = list(type = "shrinkage")))
  expect_identical(body$plot$type, "means")
  expect_true(any(grepl("no shrinkage plot", unlist(body$warnings))))
})


test_that("Batch effects: percentile normalization of cases against the controls of their batch", {

  op <- local_open_project()
  page_check_state(op, roles = list(batch = "Sex", group = list("Body Site")), preparation = list(rank = "Genus"))

  # Its controls: the sample groups from the roles, the control group asked
  # for among their values; no model of the samples.
  step <- Filter(function (s) s$name == "correction", page_schema_of(op, "batch")$steps)[[1]]
  expect_true("percentile_norm" %in% vapply(Filter(function (p) p$name == "method", step$params)[[1]]$choices, `[[`, "", "id"))
  formula <- Filter(function (p) p$name == "formula", step$params)[[1]]
  expect_identical(formula$when, list(list(param = "method", not = "percentile_norm")))
  own <- stats::setNames(step$methods$percentile_norm, vapply(step$methods$percentile_norm, `[[`, "", "name"))
  expect_true(all(c("groups", "control", "min_prevalence", "min_controls", "seed") %in% names(own)))
  expect_identical(own$groups$default, "Body Site")
  expect_true(own$groups$wired)
  expect_identical(own$control[c("type", "of", "max_n", "required", "label")],
                   list(type = "levels", of = "groups", max_n = 1L, required = TRUE, label = "Control group"))
  expect_null(own$control$default)

  # Until the control group is chosen, the page says so where the figure
  # would be.
  pn    <- function (...) list(steps = list(correction = list(method = "percentile_norm", ...)))
  needs <- page_run(op, "batch", pn())$needs
  expect_length(needs, 1L)
  expect_identical(needs[[1]][c("step", "param")], list(step = "correction", param = "control"))
  expect_match(needs[[1]]$message, "^Choose a value under 'Control group'")

  # Each batch has five stool samples or fewer, under mieco's ten: in
  # mieco's words, which say what to change.
  needs <- page_run(op, "batch", pn(control = "Stool"))$needs
  expect_length(needs, 1L)
  expect_identical(needs[[1]]$param, "batch")
  expect_match(needs[[1]]$message, "lower `min_controls`", fixed = TRUE)

  # Percentiles of each batch's controls: the figure of means, the table,
  # and which features each batch kept.
  body <- page_check(op, "batch", pn(control = "Stool", min_controls = 3),
    text = "Percentile Normalization",
    code = c("percentile_norm(genera,", "batch = \"Sex\"", "groups = \"Body Site\"", "control = \"Stool\"", "min_controls = 3", "plot_means(correction"))
  expect_identical(body$plot$type, "means")
  expect_identical(unlist(body$plots[[1]]$types), "means")
  expect_no_match(body$code, "formula", fixed = TRUE)
  titles <- vapply(body$tables, `[[`, "", "title")
  expect_length(titles, 2L)
  expect_match(titles[[2]], ": features kept in each batch$")
  kept <- body$tables[[2]]
  expect_identical(unlist(kept$columns), c("feature", "Female", "Male"))
  env  <- page_check_eval(op, body$code)
  expect_identical(kept$n_rows, nrow(attr(env$correction, "kept")))

  # Without batches, the samples are one (`batch = NULL`, which the
  # browser's "None" sends, and which is percentile_norm()'s default, so
  # the R code does not write it).
  body <- page_run(op, "batch", pn(control = "Stool", batch = NA, min_controls = 3))
  expect_null(body$needs)
  expect_match(body$code, "percentile_norm(genera,", fixed = TRUE)
  expect_no_match(body$code, "batch =", fixed = TRUE)
  expect_identical(length(body$tables[[2]]$columns), 2L)
})
