# How the analysis pages present mieco's controls (`R/controls.R`): labels,
# what is on show and what is folded under "More options", tooltips and the
# short names of choices.


test_that("a control is labelled briefly: the function's own label, the general one, or its name", {

  expect_identical(param_label("norm"), "Transform")
  expect_identical(param_label("n_trees"), "Trees")
  expect_identical(param_label("max_depth"), "Max depth")
  expect_identical(param_label("na.rm"), "Drop missing")
  # A name that means something else in one function.
  expect_identical(param_label("alpha"), "Significance")
  expect_identical(param_label("alpha", "beta_div"), "GUniFrac alpha")
})


test_that("a choice has a short name: atima's, the abbreviation in its name, or its name without its kind", {

  expect_identical(choice_short("pcoa", "Principal Coordinates Analysis"), "PCoA")
  expect_identical(choice_short("permanova", "Permutational Multivariate Analysis of Variance"), "PERMANOVA")
  expect_identical(choice_short("x", "Abundance-based Coverage Estimator (ACE)"), "ACE")
  expect_identical(choice_short("x", "Simpson Dissimilarity (Sorensen Turnover)"), "Simpson")
  expect_identical(choice_short("x", "Kulczynski Dissimilarity"), "Kulczynski")
  expect_identical(choice_short("x", "Kruskal-Wallis Test"), "Kruskal-Wallis")
  expect_identical(choice_short("x", "LinDA"), "LinDA")
})


test_that("a tooltip is mieco's first sentence, without what only an R caller needs", {

  tip <- function (desc, ...) control_tip(list(desc = desc, ...))
  expect_identical(
    tip("Colours the samples by group, with a legend: the name of a column of `data`, or a vector. More."),
    "Colours the samples by group, with a legend.")
  expect_identical(tip("The name of an ordination method: `\"pcoa\"`, ..."), "Which ordination method to use.")
  expect_identical(tip("The number of depths in the default grid, a whole number of at least 2."),
                   "The number of depths in the default grid.")
  expect_identical(tip("Which metric to draw, by ID or name (matched as `alpha_div()` matches them)."),
                   "Which metric to draw, by ID or name.")
  expect_identical(tip("The groups.", wired = TRUE), "The groups. Its default comes from the project's roles.")
  expect_identical(tip(NULL), "")
})


test_that("the step's selector and what picks the samples' variables are on show; the rest is folded", {

  ctx  <- list(data_type = "counts", tree = TRUE, as_is = FALSE)
  def  <- page_def("ordination")
  dist <- step_schema("dist", def$chain$dist, ctx, list())
  ord  <- step_schema("ord", def$chain$ord, ctx, list(groups = "Body Site"))
  by   <- function (s) stats::setNames(s$params, vapply(s$params, `[[`, "", "name"))

  metric <- by(dist)$metric
  expect_identical(c(metric$tier, metric$label), c("main", "Metric"))
  expect_identical(metric$order, 0L)
  expect_identical(by(dist)$norm$tier, "more")
  # Shown only for the one metric it belongs to, and then on show; also
  # where its conditions are several, any of which will do (a pseudocount
  # for a norm or a metric that takes logs).
  expect_identical(by(dist)$power$tier, "main")
  expect_setequal(when_params(by(dist)$pseudocount$when), c("norm", "metric"))
  expect_identical(by(dist)$pseudocount$tier, "main")
  expect_identical(by(dist)$power$label, "Minkowski power")

  method <- by(ord)$method
  pcoa   <- Filter(function (ch) ch$id == "pcoa", method$choices)[[1]]
  expect_identical(pcoa$short, "PCoA")
  expect_identical(pcoa$name, "Principal Coordinates Analysis")
  expect_identical(by(ord)$groups$tier, "main")
  expect_match(by(ord)$groups$tip, "default comes from the project's roles", fixed = TRUE)
  # A method's own controls are folded.
  expect_true(all(vapply(ord$methods$nmds, `[[`, "", "tier") == "more"))

  # Every control has a label, a tier, an order and a tooltip.
  for (p in c(dist$params, ord$params, unlist(ord$methods, recursive = FALSE))) {
    expect_true(nzchar(p$label), info = p$name)
    expect_true(p$tier %in% c("main", "more"), info = p$name)
    expect_true(is.integer(p$order), info = p$name)
    expect_true(is.character(p$tip), info = p$name)
  }
})


test_that("a plot's controls are placed too, and those only some methods' results use say which", {

  plots   <- plot_schemas(page_def("ordination"), list(groups = "Body Site"))
  scatter <- Filter(function (p) p$step == "ord" && p$type == "scatter", plots)[[1]]
  by      <- stats::setNames(scatter$params, vapply(scatter$params, `[[`, "", "name"))

  expect_identical(by$groups$tier, "main")
  expect_identical(by$ellipses$tier, "main")
  expect_identical(by$legend$tier, "more")
  expect_identical(by$axes$tier, "more")
  expect_setequal(unlist(by$biplot$methods), c("dbrda", "capscale", "rda", "cca"))
  expect_setequal(unlist(by$links$methods), c("pca", "rpca", "rpca_phylo"))
  # Drawn for none of these methods' results.
  expect_identical(by$target$methods, list())
})


test_that("arguments that mean nothing in a web page are not offered", {

  expect_false("add" %in% names(offered_params(mieco_entry("plot_envfit")$params %||% list(), fn = "plot_envfit")))
  params <- list(list(name = "keep_forest", type = "logical"), list(name = "digits", type = "integer"),
                 list(name = "seed", type = "integer"))
  expect_identical(names(offered_params(params)), c("digits", "seed"))
  expect_identical(names(offered_params(params, fn = "alpha_div")), "seed")
})
