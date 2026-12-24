# The pages of the area "Beta diversity" (`R/pages-beta.R`) other than
# Ordination (`test-page-run.R`): their controls, and what each gives back
# on the demo data, with its defaults and with other methods.


test_that("Distances: a heat map of every pair, and the matrix", {

  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))

  schema <- page_schema_of(op, "distances")
  expect_page_schema(schema, "dist")
  heat <- Filter(function (p) p$type == "heatmap", schema$plots)[[1]]
  expect_identical(Filter(function (p) p$name == "groups", heat$params)[[1]]$default, "Body Site")

  body <- page_run(op, "distances")
  expect_identical(body$plot, list(step = "dist", type = "heatmap"))
  dist <- body$tables[[1]]
  # One row per pair of samples (mieco's table of a `dist`).
  expect_identical(unlist(dist$columns), c("item1", "item2", "bray"))
  expect_page_result(op, "distances", body, "dist",
    words = "Bray-Curtis", calls = c("bray(biom)", "plot_heatmap(dist, groups = \"Body Site\", data = biom)"))
  expect_page_formats(op, "distances")

  # Another metric, with a tree.
  body <- page_run(op, "distances", list(steps = list(dist = list(metric = "weighted_unifrac"))))
  expect_page_result(op, "distances", body, "dist", words = "UniFrac", calls = "weighted_unifrac(biom)")
})


test_that("Group tests: PERMANOVA and PERMDISP by default, the other group tests, not the Mantel tests", {

  op <- local_open_project()
  expect_null(page_schema_of(op, "group-tests")$unmet)          # the guessed groups, until confirmed
  set_roles(op, json_empty())
  expect_match(page_schema_of(op, "group-tests")$unmet, "sample groups")
  set_roles(op, list(group = "Body Site"))

  schema <- page_schema_of(op, "group-tests")
  expect_page_schema(schema, c("dist", "test", "disp"))
  test <- Filter(function (s) s$name == "test", schema$steps)[[1]]
  ids  <- vapply(Filter(function (p) p$name == "test", test$params)[[1]]$choices, function (ch) ch$id, "")
  expect_setequal(ids, dist_group_tests)
  disp <- Filter(function (s) s$name == "disp", schema$steps)[[1]]
  expect_true(disp$optional && disp$on)
  expect_true(any(vapply(schema$plots, function (p) p$step == "disp" && p$type == "bar", logical(1))))

  body <- page_run(op, "group-tests")
  expect_identical(body$plot, list(step = "test", type = "null"))
  expect_page_result(op, "group-tests", body, c("test", "disp"),
    words = c("PERMANOVA|permutational", "dispersion"),
    calls = c("permanova(dist, groups = \"Body Site\", data = biom)", "permdisp(dist, groups = \"Body Site\", data = biom)", "plot_null(test)"))
  expect_page_formats(op, "group-tests")

  # ANOSIM on Jaccard distances, and PERMDISP's bar chart.
  body <- page_run(op, "group-tests", list(
    steps = list(dist = list(metric = "jaccard"), test = list(test = "anosim")),
    plot  = list(step = "disp", type = "bar") ))
  expect_identical(body$plot, list(step = "disp", type = "bar"))
  expect_page_result(op, "group-tests", body, c("test", "disp"),
    words = c("Jaccard", "ANOSIM|similarities"), calls = c("anosim(dist", "plot_bar(disp)"))

  # The Mantel tests are the Matrix correlation page's.
  resp <- op$post("/api/page/run", list(page = "group-tests", request = list(steps = list(test = list(test = "mantel", groups = "Age")))))
  expect_identical(resp$status, 400L)
  expect_match(response_json(resp)$error$message, "not one of the choices")
})


test_that("What explains it: variables fitted onto an ordination, forward selection, BIO-ENV, variation partitioning", {

  op <- local_open_project()

  schema <- page_schema_of(op, "explains")
  expect_page_schema(schema, c("dist", "ord", "fit", "select", "subset", "parts"))
  # Variation partitioning by varpart() or varpart_hierarchical(): each
  # takes its own sets, two to four or up to twenty.
  parts <- Filter(function (s) s$name == "parts", schema$steps)[[1]]
  expect_identical(parts$selector, "method")
  sets <- lapply(parts$methods, function (m) Filter(function (p) p$name == "sets", m)[[1]])
  expect_identical(vapply(sets, `[[`, "", "type"), c(varpart = "column_sets", varpart_hierarchical = "column_sets"))
  expect_equal(vapply(sets, `[[`, 1, "max_n"), c(varpart = 4, varpart_hierarchical = 20))

  # Defaults: the metadata fitted onto a PCoA of Bray-Curtis, and forward
  # selection by db-RDA. Only the metadata are fitted, not every feature.
  body <- page_run(op, "explains")
  expect_identical(body$plot, list(step = "fit", type = "envfit"))
  fit <- body$tables[[1]]
  expect_lt(fit$n_rows, 20)
  expect_page_result(op, "explains", body, c("fit", "select"),
    words = c("Bray-Curtis", "Principal Coordinates", "Forward Selection"),
    calls = c("envfit(ord, data = biom)", "forward_select(dist, data = biom)", "plot_envfit(fit"))
  expect_no_match(body$code, "envfit(ord, data = biom, counts", fixed = TRUE)
  expect_page_formats(op, "explains")

  # NMDS, BIO-ENV switched on and drawn, forward selection off.
  body <- page_run(op, "explains", list(
    steps = list(ord = list(method = "nmds"), select = FALSE, subset = list(method = "pearson")),
    plot  = list(step = "subset", type = "curve") ))
  expect_identical(body$plot, list(step = "subset", type = "curve"))
  expect_page_result(op, "explains", body, c("fit", "subset"),
    words = c("Non-metric|NMDS", "BIOENV|BIO-ENV"), calls = c("nmds(dist", "bioenv(dist, method = \"pearson\", data = biom)"))

  # Variation partitioning among sets of columns, named by them; the R code
  # gives the sets as mieco records them.
  body <- page_run(op, "explains", list(
    steps = list(select = FALSE, parts = list(sets = list(`Body Site` = "Body Site", `Sex + Age` = list("Sex", "Age")))),
    plot  = list(step = "parts", type = "venn") ))
  expect_identical(body$plot, list(step = "parts", type = "venn"))
  expect_page_result(op, "explains", body, c("fit", "parts"),
    words = "Variation was partitioned among sets of explanatory variables",
    calls = c("<- varpart(dist,", "sets = list(`Body Site` = \"Body Site\", `Sex + Age` = c(\"Sex\", \"Age\"))", "data = biom", "plot_venn(parts)"))
})


test_that("What explains it fits the columns that can say something, or those chosen", {

  op  <- local_r5_project(roles = list(subject = "Subject", group = list("Arm")))
  fit <- Filter(function (s) s$name == "fit", page_schema_of(op, "explains")$steps)[[1]]
  p   <- Filter(function (p) p$name == "formula", fit$params)[[1]]
  expect_identical(p[c("label", "type", "class", "none", "tier")], list(label = "Variables fitted", type = "columns", class = "any", none = "Automatic", tier = "main"))

  # What it takes by itself, and why not the others, as mieco says before the run.
  said <- function (request) response_json(op$post("/api/page/resolve", list(page = "explains", request = request)))$steps
  takes <- said(json_empty())$fit$params$formula$takes
  expect_true(all(c("Sex", "Age", "Arm") %in% unlist(takes$columns)))
  expect_false(is.null(said(json_empty())$select$params$formula$takes))     # the candidates of the forward selection, too
  # The column it is split by has one value in each level.
  split <- said(list(split = list(by = "Sex")))$fit$params$formula$takes
  expect_false("Sex" %in% unlist(split$columns))
  expect_true("Sex" %in% vapply(split$left_out, `[[`, "", "name"))
  # With a choice there is nothing to say.
  expect_null(said(list(steps = list(fit = list(formula = list("Age")))))$fit$params$formula$takes)

  run  <- function (...) page_run(op, "explains", list(steps = list(select = FALSE, fit = list(...))))
  body <- run(formula = list("Age", "Body Site"))
  expect_match(body$code, "envfit(ord, formula = \"~ Age + `Body Site`\", data = biom)", fixed = TRUE)
  expect_setequal(vapply(body$tables[[1]]$rows, `[[`, "", 1), c("Age", "Body Site"))
  # A formula, as an app may give it, with a transformation.
  expect_match(run(formula = "~ log(Age)")$code, "formula = \"~log(Age)\"", fixed = TRUE)
})


test_that("the columns that a function left out by itself are said: at the control, above the figure and to an app", {

  md   <- data.frame(Tube = paste0("T", 1:20), Kind = "gut", Arm = rep(c("a", "b"), 10), pH = 1:20 / 3)
  set.seed(1)
  m    <- matrix(rpois(20 * 30, 20), 20, dimnames = list(NULL, paste0("f", 1:30)))
  x    <- suppressMessages(mieco::envfit(mieco::pcoa(mieco::bray(m)), md))
  left <- columns_left_out(x)
  expect_setequal(names(left), c("Tube", "Kind"))
  expect_match(left_out_note(left), "Tube (fewer than 2 samples per category)", fixed = TRUE)
  expect_match(result_notes(x), "^Left out: .*Kind \\(one value\\)")
  expect_null(columns_left_out(suppressMessages(mieco::envfit(mieco::pcoa(mieco::bray(m)), md, formula = "pH"))))
  many <- stats::setNames(rep("one value", 9), letters[1:9])
  expect_identical(left_out_note(many), "Left out: a, b, c, d and 5 more (one value).")

  # A split result: what its levels left out, and in how many of them.
  md$Kind <- rep(c("gut", "skin"), each = 10); md$Half <- c(rep("x", 10), rep(c("x", "y"), 5))
  s    <- suppressMessages(mieco::envfit(mieco::pcoa(mieco::bray(m), split = "Kind", data = md), md))
  left <- columns_left_out(s)
  expect_false("Kind" %in% names(left))
  expect_identical(left[["Half"]], "one value, in 1 of 2 levels")
  expect_identical(left[["Tube"]], "fewer than 2 samples per category")
})


test_that("What explains it: each set's individual importance, by hierarchical partitioning", {

  op  <- local_r5_project()   # hmp50, with a made-up day (a fifth column)
  hp  <- function (sets, ...) list(steps = list(select = FALSE, parts = list(method = "varpart_hierarchical", sets = sets, ...)))

  # Only the controls the page's distances can take: no transform, no CCA.
  schema <- page_schema_of(op, "explains")
  parts  <- Filter(function (s) s$name == "parts", schema$steps)[[1]]
  method <- Filter(function (p) p$name == "method", parts$params)[[1]]
  expect_identical(vapply(method$choices, `[[`, "", "id"), c("varpart", "varpart_hierarchical"))
  own <- vapply(parts$methods$varpart_hierarchical, `[[`, "", "name")
  expect_true(all(c("sets", "adjusted", "test_permutations", "seed") %in% c(own, vapply(parts$params, `[[`, "", "name"))))
  expect_false(any(c("norm", "pseudocount", "chisquare", "permutations") %in% c(own, vapply(parts$params, `[[`, "", "name"))))
  expect_identical(Filter(function (p) p$name == "sets", parts$methods$varpart_hierarchical)[[1]]$note, "A single set is split into one set per column.")
  types <- vapply(Filter(function (p) p$step == "parts", schema$plots), `[[`, "", "type")
  expect_setequal(types, c("venn", "bar"))

  # Three sets, tested by permutation: the bars, and three tables.
  sets <- list(`Body Site` = "Body Site", `Sex + Age` = list("Sex", "Age"), BMI = "BMI")
  body <- page_run(op, "explains", c(hp(sets, test_permutations = 99), list(plot = list(step = "parts", type = "bar"))))
  expect_identical(body$plot, list(step = "parts", type = "bar"))
  titles <- vapply(Filter(function (t) t$step == "parts", body$tables), `[[`, "", "title")
  expect_identical(sub(".*: ", "", titles), c("sets", "commonalities", "unions"))
  sets_table <- Filter(function (t) t$step == "parts", body$tables)[[1]]
  expect_true(all(c("set", "unique", "individual", "individual_percent", "p_value") %in% unlist(sets_table$columns)))
  expect_identical(sets_table$n_rows, 3L)
  expect_identical(Filter(function (t) t$step == "parts", body$tables)[[2]]$n_rows, 7L)   # every combination of three sets
  expect_page_result(op, "explains", body, c("fit", "parts", "parts", "parts"),
    words = "partitioned hierarchically",
    calls = c("<- varpart_hierarchical(dist,", "sets = list(`Body Site` = \"Body Site\", `Sex + Age` = c(\"Sex\", \"Age\"), BMI = \"BMI\")",
              "test_permutations = 99", "plot_bar(parts)"))
  expect_true(any(grepl("^Lai", body$methods$references)))

  # Its Venn diagram, for two to four sets.
  body <- page_run(op, "explains", c(hp(sets), list(plot = list(step = "parts", type = "venn"))))
  expect_identical(body$plot, list(step = "parts", type = "venn"))
  expect_match(body$code, "plot_venn(parts)", fixed = TRUE)

  # One set of several columns: each column on its own. Five of them are too
  # many for a Venn diagram, which the page says where it would be.
  one  <- list(all = list("Body Site", "Sex", "Age", "BMI", "Day"))
  body <- page_run(op, "explains", c(hp(one), list(plot = list(step = "parts", type = "bar"))))
  expect_identical(Filter(function (t) t$step == "parts", body$tables)[[1]]$n_rows, 5L)
  needs <- page_run(op, "explains", c(hp(one), list(plot = list(step = "parts", type = "venn"))))$needs
  expect_length(needs, 1L)
  expect_identical(needs[[1]][c("step", "param")], list(step = "parts", param = "sets"))
  expect_match(needs[[1]]$message, "^A Venn diagram is drawn for two to four sets, and these are 5")
  expect_match(needs[[1]]$message, "Choose at most four sets, or the bar chart")

  # varpart() itself, with the same sets, still draws its Venn diagram and
  # has one table.
  body <- page_run(op, "explains", list(steps = list(select = FALSE, parts = list(sets = sets[1:2])), plot = list(step = "parts", type = "venn")))
  expect_identical(vapply(Filter(function (t) t$step == "parts", body$tables), `[[`, "", "title"), "Variation Partitioning")
  expect_match(body$code, "<- varpart(dist,", fixed = TRUE)
})


test_that("Turnover and nestedness: the partition of each pair's dissimilarity", {

  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))

  schema <- page_schema_of(op, "turnover")
  expect_page_schema(schema, "part")

  # The groups from the roles color the pairs within each group, although
  # the plot takes them as values, not a column's name.
  body <- page_run(op, "turnover")
  expect_identical(body$plot, list(step = "part", type = "scatter"))
  part <- body$tables[[1]]
  expect_identical(unlist(part$columns), c("item1", "item2", "turnover", "nestedness", "total"))
  expect_page_result(op, "turnover", body, "part", refs = 1,
    calls = c("beta_partition(biom)", "plot_scatter(part, groups = \"Body Site\", data = biom)"))
  expect_page_formats(op, "turnover")

  # Abundances, by Bray-Curtis.
  body <- page_run(op, "turnover", list(steps = list(part = list(index = "bray"))))
  expect_page_result(op, "turnover", body, "part", refs = 1, calls = "beta_partition(biom, index = \"bray\")")
  expect_identical(unlist(body$tables[[1]]$columns)[3:4], c("balanced", "gradient"))
})


test_that("What drives the difference: SIMPER between each pair of groups", {

  op <- local_open_project()
  set_roles(op, json_empty())
  expect_match(page_schema_of(op, "drivers")$unmet, "sample groups")
  set_roles(op, list(group = "Sex"))

  schema <- page_schema_of(op, "drivers")
  expect_page_schema(schema, "contrib")

  body <- page_run(op, "drivers")
  expect_identical(body$plot, list(step = "contrib", type = "dotchart"))
  # The pairs the plot can show are the result's (mieco's `choices_in`).
  expect_identical(unlist(body$plots[[1]]$choices$pairs), "Female-Male")
  expect_page_result(op, "drivers", body, "contrib", refs = 1,
    words = "SIMPER", calls = c("genera <- count_rollup(biom, \"Genus\")", "simper(genera, groups = \"Sex\", data = biom)", "plot_dotchart(contrib)"))
  expect_page_formats(op, "drivers")

  # Another grouping, fewer permutations, and fewer taxa in the plot.
  body <- page_run(op, "drivers", list(
    steps = list(contrib = list(groups = "Body Site", permutations = 99)),
    plot  = list(args = list(n_taxa = 3)) ))
  expect_page_result(op, "drivers", body, "contrib", refs = 1,
    calls = c("permutations = 99", "plot_dotchart(contrib, n_taxa = 3)"))
})


test_that("Matrix correlation: a Mantel test of a variable, a partial one, and regression on distances", {

  op <- local_open_project()

  schema <- page_schema_of(op, "mantel")
  expect_page_schema(schema, c("dist", "test", "regression"))
  test <- Filter(function (s) s$name == "test", schema$steps)[[1]]
  expect_setequal(vapply(Filter(function (p) p$name == "test", test$params)[[1]]$choices, function (ch) ch$id, ""), dist_mantel_tests)
  expect_identical(Filter(function (p) p$name == "groups", test$params)[[1]]$label, "Variable")
  expect_false("y" %in% vapply(unlist(test$methods, recursive = FALSE), function (p) p$name, ""))

  # The variable defaults to the first numeric covariate; without one, to
  # the project's first numeric column (`role(fallback = TRUE)`), which its
  # tooltip says.
  variable <- Filter(function (p) p$name == "groups", test$params)[[1]]
  expect_identical(variable$default, "Age")
  expect_identical(variable$wired_from$from, "fallback")
  expect_match(variable$tip, "the project's first numeric column", fixed = TRUE)
  expect_null(page_run(op, "mantel")$needs)
  set_roles(op, list(covariates = c("Body Site", "BMI")))
  test <- Filter(function (s) s$name == "test", page_schema_of(op, "mantel")$steps)[[1]]
  variable <- Filter(function (p) p$name == "groups", test$params)[[1]]
  expect_identical(variable$default, "BMI")
  expect_null(variable$wired_from)
  expect_match(variable$tip, "comes from the project's roles", fixed = TRUE)
  set_roles(op, list())

  # Only a role that asks for it falls back, and only to a column of its
  # class that is not ignored.
  fall <- role("covariates", class = "numeric", fallback = TRUE)
  expect_null(role_value(role("covariates", class = "numeric"), list(columns = list(Age = "numeric"))))
  expect_identical(role_value(fall, list(columns = list(.sample = "numeric", Site = "categorical", Age = "numeric", BMI = "numeric"))), "Age")
  expect_null(role_value(fall, list(columns = list(Site = "categorical", Age = "ignore"))))
  expect_error(role("covariates", fallback = TRUE))

  body <- page_run(op, "mantel", list(steps = list(test = list(groups = "Age"))))
  expect_identical(body$plot, list(step = "test", type = "null"))
  expect_page_result(op, "mantel", body, "test",
    words = "Mantel", calls = c("mantel(dist, y = \"Age\", data = biom)", "plot_null(test)"))
  expect_page_formats(op, "mantel", list(steps = list(test = list(groups = "Age"))))

  # A partial Mantel test, Spearman, and a regression on two variables.
  body <- page_run(op, "mantel", list(
    steps = list(
      test       = list(test = "mantel_partial", groups = "Age", given = "BMI", method = "spearman"),
      regression = list(formula = "~ Age + BMI") ),
    plot  = list(step = "regression", type = "dotchart") ))
  expect_identical(body$plot, list(step = "regression", type = "dotchart"))
  expect_page_result(op, "mantel", body, c("test", "regression"),
    words = c("Partial Mantel|partial Mantel", "Regression on Distance"),
    calls = c("mantel_partial(dist", "given = \"BMI\"", "method = \"spearman\"", "mantel_regression(dist, formula = \"~Age + BMI\", data = biom)"))
})


test_that("Ordination starts on two axes, where the method takes them, and says which controls the roles set", {

  op <- local_open_project()

  schema <- page_schema_of(op, "ordination")
  ord    <- Filter(function (s) s$name == "ord", schema$steps)[[1]]
  axes   <- function (id) Filter(function (p) p$name == "n_axes", ord$methods[[id]])
  expect_equal(axes("pcoa")[[1]]$default, 2)

  # A method that takes no number of axes (OPLS-DA, of two groups) is not
  # given one.
  without <- setdiff(names(ord$methods), Filter(function (id) length(axes(id)) > 0, names(ord$methods)))
  usable  <- vapply(Filter(function (p) p$name == "method", ord$params)[[1]]$choices, function (ch) if (is.null(ch$disabled)) ch$id else "", "")
  other   <- intersect(without, usable)
  set_roles(op, list(group = "Sex"))
  ran <- FALSE
  for (id in other) {
    body <- page_run(op, "ordination", list(steps = list(ord = list(method = id))))
    if (!is.null(body$needs)) next
    expect_no_match(body$code, "n_axes", fixed = TRUE)
    ran <- TRUE
    break
  }
  expect_true(ran || length(other) == 0)
  set_roles(op, list())

  # The controls whose default is a role's column, whether the role is set
  # or not, for the browser to offer the column chosen to the role.
  expect_identical(schema$role_args$groups$role, "group")
  expect_false(schema$role_args$groups$all)
  mantel <- page_schema_of(op, "mantel")$role_args$groups
  expect_identical(c(mantel$role, mantel$class), c("covariates", "numeric"))
  expect_length(page_schema_of(op, "explains")$role_args, 0)
  # A role made into a column of its own (the controls) is not offered so.
  expect_false("neg" %in% names(page_schema_of(op, "contaminants")$role_args))
})


test_that("Ordination gives the tree to a method that count_ord() passes it on to", {

  # count_ord() has no `tree` of its own: it passes its `...` on to DPCoA
  # and phylogenetic RPCA, which need one.
  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))

  body <- page_run(op, "ordination", list(steps = list(ord = list(method = "dpcoa"))))
  expect_null(body$needs)
  expect_page_result(op, "ordination", body, "ord", words = "Double Principal Coordinate", calls = "dpcoa(biom, n_axes = 2)")

  body <- page_run(op, "ordination", list(steps = list(ord = list(method = "rpca_phylo"))))
  expect_null(body$needs)
  expect_match(body$code, "rpca_phylo(biom, n_axes = 2)", fixed = TRUE)
})


test_that("a transform a metric refuses is ruled out with mieco's reason, and a refused pair is a need of the control", {
  summary <- withCallingHandlers(biom_summary(rbiom::hmp50), warning = function (w) invokeRestart("muffleWarning"))
  state   <- utils::modifyList(state_effective(list(), summary$detected), list(roles = list(group = "Body Site")), keep.null = TRUE)
  # Bray-Curtis: CLR, RCLR and log ruled out, with why.
  r <- page_resolve("distances", list(steps = list(dist = list(metric = "bray"))), summary, state)
  why <- r$steps$dist$choices$norm
  expect_match(why$clr, "needs non-negative values", fixed = TRUE)
  expect_false(is.null(why$rclr))
  expect_null(why$percent)
  # CLR: the metrics of abundances ruled out; Euclidean not.
  r <- page_resolve("distances", list(steps = list(dist = list(metric = "euclidean", norm = "clr"))), summary, state)
  expect_match(r$steps$dist$choices$metric$bray, "needs non-negative values", fixed = TRUE)
  expect_null(r$steps$dist$choices$metric$euclidean)
  # A stored pair mieco refuses (the owner's: Bray-Curtis with CLR) is a
  # need of Transform, not a figure that fails.
  x <- check_page_request("distances", list(steps = list(dist = list(metric = "bray", norm = "clr"))), summary, state)
  expect_identical(x$needs[[1]]$param, "norm")
  expect_match(x$needs[[1]]$message, "Aitchison", fixed = TRUE)
})


test_that("Ordination: DCA is a gradient-length aid", {

  op  <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  sch <- page_schema_of(op, "ordination")
  ord <- Filter(function (s) s$name == "ord", sch$steps)[[1]]
  sel <- Filter(function (p) p$name == "method", ord$params)[[1]]
  of  <- function (id) Filter(function (ch) ch$id == id, sel$choices)[[1]]
  expect_identical(of("dca")[c("short", "says")], list(short = "DCA", says = "for gradient lengths"))
  expect_match(of("dca")$note, "prefer NMDS", fixed = TRUE)
  expect_null(of("nmds")$note)
  # The biplot scalings are of the methods mieco takes them for.
  scatter <- Filter(function (p) p$type == "scatter" && p$step == "ord", sch$plots)[[1]]
  scaling <- Filter(function (p) p$name == "scaling", scatter$params)[[1]]
  expect_setequal(unlist(scaling$methods), c("pca", "rpca", "rpca_phylo", "rda", "cca", "ca"))
  expect_match(scatter$describe_by$dca, "over 4 SD, use a unimodal method", fixed = TRUE)

  body <- page_run(op, "ordination", list(steps = list(ord = list(method = "dca"))))
  expect_identical(sub("^.*: ", "", vapply(body$tables, `[[`, "", "title")), c("axes", "scores", "loadings"))
  expect_true("length" %in% unlist(body$tables[[1]]$columns))
  expect_match(unlist(body$notes), "^Gradient lengths: DCA1 [0-9.]+ SD and DCA2 [0-9.]+ SD\\. The longest, [0-9.]+ SD, is over 4 SD: .*\\(CCA, CA\\)")
  expect_match(body$code, "<- dca(biom, n_axes = 2)", fixed = TRUE)
  # An ordination of another method keeps its one table, and says nothing.
  body <- page_run(op, "ordination")
  expect_length(body$tables, 1L)
  expect_length(body$notes, 0L)

  # The rule of thumb, of the longest axis.
  expect_match(gradient_note(c(DCA1 = 2.5, DCA2 = 1)), "under 3 SD: .*\\(RDA, PCA\\)")
  expect_match(gradient_note(c(DCA1 = 3.5, DCA2 = 1)), "between 3 and 4 SD")
  expect_match(gradient_note(c(DCA1 = NA, DCA2 = 4.2)), "^Gradient lengths: DCA2 4\\.20 SD\\. .* over 4 SD")
  expect_match(gradient_note(c(DCA1 = 30), 0), "not units of species turnover", fixed = TRUE)
  expect_identical(gradient_note(c(DCA1 = NA)), character(0))
})


test_that("Ordination: PHATE and LargeVis, their settings and what they warn of", {

  op  <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  on  <- function (method, ...) page_run(op, "ordination", list(steps = list(ord = list(method = method, ...))))
  ord <- Filter(function (s) s$name == "ord", page_schema_of(op, "ordination")$steps)[[1]]
  own <- function (id) stats::setNames(ord$methods[[id]], vapply(ord$methods[[id]], `[[`, "", "name"))
  sel <- Filter(function (p) p$name == "method", ord$params)[[1]]
  expect_match(Filter(function (ch) ch$id == "phate", sel$choices)[[1]]$note, "color it by time or another numeric column", fixed = TRUE)
  expect_identical(Filter(function (ch) ch$id == "largevis", sel$choices)[[1]]$says, "superseded by UMAP")

  p <- own("phate")
  expect_false("seed" %in% names(p))
  expect_identical(c(p$t$default, p$n_neighbors$default), c("auto", "auto"))
  expect_identical(p$t$label, "Diffusion time")
  expect_identical(p$n_neighbors$tip, "Which neighbour's distance sets how far each sample's kernel reaches. Auto: uses 5, or n - 2 when that is smaller.")

  body <- on("phate")
  expect_true(all(c("t", "n_neighbors") %in% vapply(body$auto, `[[`, "", "arg")))
  body <- on("phate", n_neighbors = 1, decay = 200)
  expect_match(unlist(body$warnings), "connected components; how far apart they are placed is arbitrary. Increase 'Neighbors'", fixed = TRUE, all = FALSE)

  need <- on("largevis", perplexity = 10, n_neighbors = 8)$needs[[1]]
  expect_identical(need[c("step", "param", "label")], list(step = "ord", param = "n_neighbors", label = "Neighbors"))
  expect_match(need$message, "Neighbors must be more than Perplexity", fixed = TRUE)
  expect_match(on("largevis", n_epochs = 50)$code, "<- largevis(dist, n_epochs = 50", fixed = TRUE)
})
