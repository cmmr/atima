# The pages of the area "Ecology": Assembly, Niche breadth, Nestedness,
# Thresholds, Spatial and Source tracking.

test_that("Assembly fits the neutral model, and the phylogenetic null models with a tree", {

  op   <- local_open_project()
  body <- expect_page_works(op, "assembly", list(steps = list(
    processes = list(n_draws = 49), mpd = list(n_draws = 99), mntd = list(n_draws = 99))))
  expect_identical(vapply(body$plots, `[[`, "", "step"), c("neutral", "processes", "mpd", "mntd"))
  expect_identical(body$plot$type, "neutral")
  expect_match(body$code, "<- neutral_model(biom", fixed = TRUE)
  # The tree is the rbiom object's, which mieco takes from it.
  expect_no_match(body$code, "tree = ", fixed = TRUE)
  expect_match(body$methods$text, "neutral", ignore.case = TRUE)
})


test_that("Assembly: how stochastic each group's assembly is, and the phylogenetic signal the null models rest on", {

  op <- local_open_project()
  r5_set_state(op, list(confirmed = TRUE, roles = list(group = list("Body Site"))))

  schema  <- page_schema_of(op, "assembly")
  expect_identical(vapply(schema$steps, `[[`, "", "name"), c("neutral", "nst", "signal", "processes", "bins", "mpd", "mntd"))
  step_of <- function (name) Filter(function (s) s$name == name, schema$steps)[[1]]
  named   <- function (step) stats::setNames(step$params, vapply(step$params, `[[`, "", "name"))

  # The stochasticity ratios: the groups from the roles, mieco's settings
  # and conditions, and a word on its time.
  nst <- step_of("nst")
  expect_true(nst$optional)
  expect_false(nst$on)
  expect_match(nst$slow, "minutes on a large table", fixed = TRUE)
  params <- named(nst)
  expect_setequal(names(params), c("groups", "metric", "null_model", "abundance_weighted", "n_draws", "compare", "n_bootstraps", "p_adjust", "seed"))
  expect_identical(params$groups$default, "Body Site")
  expect_identical(params$n_bootstraps$when, list(list(param = "compare", is = TRUE)))
  expect_identical(vapply(Filter(function (p) p$step == "nst", schema$plots), `[[`, "", "type"), c("bar", "box"))

  # The phylogenetic signal: the variables are numeric columns, none being
  # every one; the tree is the project's.
  signal <- step_of("signal")
  expect_match(signal$slow, "square of the number of taxa", fixed = TRUE)
  params <- named(signal)
  expect_identical(params$formula[c("type", "class", "label", "none")],
                   list(type = "columns", class = "numeric", label = "Variables", none = "Every numeric column"))
  expect_false(any(c("taxa_dm", "breaks", "tree", "data", "cpus") %in% names(params)))
  expect_true(all(c("scale", "n_classes", "method", "permutations", "p_adjust", "progressive", "seed") %in% names(params)))

  # Each group's ratios, compared by bootstrap: bars first, the bootstrap
  # values as boxes, and every part of the result as a table.
  req  <- list(steps = list(nst = list(n_draws = 50, n_bootstraps = 49)), plot = list(step = "nst"))
  body <- expect_page_works(op, "assembly", req)
  expect_identical(body$plot, list(step = "nst", type = "bar"))
  titles <- vapply(Filter(function (t) t$step == "nst", body$tables), `[[`, "", "title")
  expect_identical(titles, paste0("Stochasticity Ratios: ", c("groups", "pairs", "bootstrap", "comparisons")))
  expect_match(body$code, "<- stochasticity_ratio(genera,", fixed = TRUE)
  expect_match(body$code, "groups = \"Body Site\"", fixed = TRUE)
  expect_match(body$methods$text, "stochasticity ratios", fixed = TRUE)
  expect_true(any(grepl("^Ning", body$methods$references)))
  body <- r5_run(op, "assembly", utils::modifyList(req, list(plot = list(step = "nst", type = "box", args = list(index = "mst")))))
  expect_identical(body$plot, list(step = "nst", type = "box"))
  expect_match(body$code, "plot_box(nst, index = \"mst\")", fixed = TRUE)

  # Without the comparison there are no bootstrap values to draw as boxes:
  # the page says what to change where the figure would be.
  needs <- r5_run(op, "assembly", list(steps = list(nst = list(n_draws = 50, compare = FALSE)), plot = list(step = "nst", type = "box")))$needs
  expect_length(needs, 1L)
  expect_identical(needs[[1]][c("step", "param", "label", "box")], list(step = "nst", param = "compare", label = "Compare", box = "Stochasticity ratio (NST)"))
  expect_match(needs[[1]]$message, "Turn on Compare, or choose the bar chart", fixed = TRUE)
  body <- r5_run(op, "assembly", list(steps = list(nst = list(n_draws = 50, compare = FALSE)), plot = list(step = "nst")))
  expect_identical(unlist(body$plots[[2]]$types), "bar")
  expect_identical(vapply(Filter(function (t) t$step == "nst", body$tables), `[[`, "", "title"), paste0("Stochasticity Ratios: ", c("groups", "pairs")))

  # The signal along the columns chosen, on the features themselves (the
  # tree's tips), whatever rank atima chose for the page.
  req  <- list(steps = list(signal = list(formula = list("Age", "BMI"), permutations = 99)), plot = list(step = "signal"))
  body <- expect_page_works(op, "assembly", req, plots = FALSE)
  expect_identical(body$plot, list(step = "signal", type = "correlogram"))
  expect_match(body$code, "<- phylo_signal(biom,", fixed = TRUE)
  expect_match(body$code, "formula = \"~ Age + BMI\"", fixed = TRUE)
  expect_no_match(body$code, "count_rollup", fixed = TRUE)
  optima <- Filter(function (t) t$step == "signal" && endsWith(t$title, "optima"), body$tables)[[1]]
  expect_identical(unlist(optima$columns), c("feature", "Age", "BMI"))
  expect_true(any(grepl("^Stegen", body$methods$references)))
  # None chosen: every numeric column.
  body <- r5_run(op, "assembly", list(steps = list(signal = list(permutations = 9)), plot = list(step = "signal")))
  expect_null(body$needs)
  expect_match(body$code, "<- phylo_signal(biom, permutations = 9, data = biom)", fixed = TRUE)
})


test_that("steps a project cannot run are shown, disabled, with the reason", {

  biom <- withCallingHandlers(rbiom::hmp50, warning = function (w) {
    if (grepl("native encoding|translated to UTF-8", conditionMessage(w))) invokeRestart("muffleWarning") })
  summary <- biom_summary(biom)
  state   <- state_effective(list(), summary$detected)
  step_of <- function (schema, name) Filter(function (s) s$name == name, schema$steps)[[1]]

  # Without a tree, the phylogenetic steps of Assembly.
  untreed <- summary
  untreed$tree <- FALSE
  schema <- page_schema("assembly", untreed, state)
  expect_null(schema$unmet)
  expect_match(step_of(schema, "processes")$unmet, "phylogenetic tree")
  expect_match(step_of(schema, "mntd")$unmet, "phylogenetic tree")
  expect_null(step_of(schema, "neutral")$unmet)
  expect_error(check_page_request("assembly", list(steps = list(mpd = list())), untreed, state), "cannot be run for this project")
  expect_identical(check_page_request("assembly", list(), untreed, state)$needed, "neutral")

  # Relative abundances: the page that needs counts, and the step that
  # needs them because mieco says its function does.
  props <- utils::modifyList(state, list(data_type = "proportions", preparation = list(depth = list(route = "as_is"))))
  expect_match(page_unmet(page_def("assembly"), props, TRUE), "whole-number counts")
  schema <- page_schema("niche", summary, props)
  expect_null(schema$unmet)
  expect_match(step_of(schema, "test")$unmet, "whole-number counts")
  expect_null(step_of(schema, "breadth")$unmet)
})


test_that("Niche breadth and Nestedness, with their tests against null models", {

  op <- local_open_project()
  r5_set_state(op, list(confirmed = TRUE, roles = list(group = list("Body Site")),
    preparation = list(rank = "Genus", depth = list(route = "rarefy", depth = 1000))))

  body <- expect_page_works(op, "niche", list(steps = list(test = list(n_draws = 99))))
  expect_identical(body$plot$type, "breadth")
  expect_match(body$code, "groups = \"Body Site\"", fixed = TRUE)

  body <- expect_page_works(op, "nestedness", list(steps = list(test = list(n_draws = 99))))
  expect_identical(body$plot$type, "heatmap")
  expect_identical(unlist(body$tables[[1]]$columns), c("nodf", "nodf_samples", "nodf_features"))
  expect_match(body$code, "<- nodf_test(genera, n_draws = 99", fixed = TRUE)
})


test_that("Thresholds finds the change points along a numeric column, in each sample's percentages", {

  op     <- local_open_project()
  schema <- response_json(op$post("/api/page/schema", list(page = "thresholds")))$page
  titan  <- Filter(function (s) s$name == "titan", schema$steps)[[1]]
  params <- stats::setNames(titan$params, vapply(titan$params, `[[`, "", "name"))

  # The variable is the project's first numeric column until one is chosen.
  expect_identical(params$gradient$default, "Age")
  expect_identical(params$gradient$wired_from$from, "fallback")
  expect_identical(params$gradient$tier, "main")
  expect_identical(params$permute$default, "gradient")
  expect_equal(params$n_bootstraps$default, 100)

  quick <- list(titan = list(gradient = "BMI", n_bootstraps = 50))
  body  <- expect_page_works(op, "thresholds", list(steps = quick))
  expect_identical(body$plot, list(step = "titan", type = "forest"))
  expect_identical(vapply(body$plots, `[[`, "", "step"), "titan")
  expect_setequal(unlist(body$plots[[1]]$types), c("forest", "curve"))
  expect_true(all(c("feature", "change_point", "purity", "reliability", "indicator") %in% unlist(body$tables[[1]]$columns)))
  expect_match(body$methods$text, "threshold indicator taxa analysis (TITAN)", fixed = TRUE)
  expect_match(body$code, "gradient = \"BMI\"", fixed = TRUE)
  expect_match(body$code, "normalize(", fixed = TRUE)

  # Without bootstrap resamples, the features are judged by p-value alone.
  body <- r5_run(op, "thresholds", list(steps = list(titan = list(gradient = "BMI", n_bootstraps = 0)), plot = list(step = "titan", type = "curve")))
  expect_null(body$needs)
  expect_match(body$code, "plot_curve(titan", fixed = TRUE)
})


test_that("Thresholds does not depend on how deeply the samples were sequenced", {

  # hmp50 with one sample's counts ten times as many, not rarefied: the
  # same percentages, so the same table.
  biom <- withCallingHandlers(rbiom::hmp50$clone(), warning = function (w) invokeRestart("muffleWarning"))
  deep <- biom$clone()
  counts <- deep$counts
  counts[, 1] <- counts[, 1] * 10
  deep$counts <- counts
  run <- function (biom) {
    file <- withr::local_tempfile(fileext = ".biom")
    rbiom::write_biom(biom, file, format = "json")
    op <- local_open_project()
    expect_identical(op$upload(file, "depth.biom")$status, 200L)
    r5_set_state(op, list(confirmed = TRUE, preparation = list(depth = list(route = "as_is"))))
    body <- r5_run(op, "thresholds", list(steps = list(titan = list(gradient = "BMI", n_bootstraps = 0))))
    r5_rows(body$tables[[1]])
  }
  expect_equal(run(deep), run(biom))
})


test_that("Spatial reads the coordinates from the roles", {

  op <- local_r5_project(roles = list(latitude = "Latitude", longitude = "Longitude"))

  schema <- response_json(op$post("/api/page/schema", list(page = "spatial")))$page
  geo    <- Filter(function (s) s$name == "geo", schema$steps)[[1]]
  expect_identical(vapply(geo$params, `[[`, "", "name"), "method")
  corr   <- Filter(function (s) s$name == "corr", schema$steps)[[1]]
  expect_false("y" %in% vapply(corr$params, `[[`, "", "name"))
  moran  <- Filter(function (s) s$name == "moran", schema$steps)[[1]]
  expect_false(any(c("x", "space") %in% vapply(moran$params, `[[`, "", "name")))

  body <- expect_page_works(op, "spatial", list(steps = list(
    corr = list(permutations = 99), moran = list(permutations = 99), mem = list())))
  expect_identical(vapply(body$plots, `[[`, "", "step"), c("corr", "moran", "mem"))
  expect_match(body$code, "<- moran_i(alpha,", fixed = TRUE)
  # Along the Earth's surface, once, for all three.
  expect_match(body$code, "<- geo_dist(space = c(\"Longitude\", \"Latitude\"), data = biom)", fixed = TRUE)
  expect_match(body$code, "space = geo", fixed = TRUE)
  expect_match(body$methods$text, "geo_dist", fixed = TRUE)

  # The map of the spatial eigenvectors takes the coordinates from the metadata.
  body <- r5_run(op, "spatial", list(steps = list(mem = list()), plot = list(step = "mem", type = "map")))
  expect_match(body$code, "plot_map(mem,", fixed = TRUE)
  expect_match(body$code, "plot_map(mem, coords = biom$metadata[c(\"Longitude\", \"Latitude\")])", fixed = TRUE)
  expect_gt(file.size(file.path(op$temp, basename(body$image_url))), 3000)
  expect_s3_class(r5_eval_code(op, body$code)$mem, "mieco")

  # Without the coordinates' roles, the page says what it needs.
  r5_set_state(op, list(confirmed = TRUE, roles = list(latitude = "Latitude")))
  schema <- response_json(op$post("/api/page/schema", list(page = "spatial")))$page
  expect_match(schema$unmet, "longitude")
})


test_that("Spatial fits the distance decay of similarity, as mieco's rules allow", {

  op <- local_r5_project(roles = list(latitude = "Latitude", longitude = "Longitude"))

  schema <- response_json(op$post("/api/page/schema", list(page = "spatial")))$page
  expect_identical(vapply(schema$steps, `[[`, "", "name"), c("dist", "geo", "corr", "decay", "alpha", "moran", "mem"))
  decay  <- Filter(function (s) s$name == "decay", schema$steps)[[1]]
  expect_true(decay$optional)
  expect_false(decay$on)
  params <- stats::setNames(decay$params, vapply(decay$params, `[[`, "", "name"))
  # The distances between communities and between places are the page's.
  expect_false(any(c("dm", "space", "data", "cpus") %in% names(params)))
  # mieco's conditions, which the browser reads: how to fit only a model
  # that is not linear; log distances and dissimilarities only for the
  # linear one; the comparison of slopes only with groups.
  expect_identical(params$fit$when, list(list(param = "model", not = "linear")))
  expect_identical(params$log_space$when, list(list(param = "model", is = "linear")))
  expect_identical(params$similarity$when, list(list(param = "model", is = "linear")))
  expect_identical(params$compare$when, list(list(param = "groups", not_null = TRUE)))
  expect_identical(params$n_draws$when, list(list(param = "groups", not_null = TRUE), list(param = "compare", is = TRUE)))
  expect_identical(vapply(Filter(function (p) p$step == "decay", schema$plots), `[[`, "", "type"), "scatter")

  # The slope by least squares, tested by permutation.
  req  <- list(steps = list(corr = list(permutations = 99), decay = list(permutations = 99)), plot = list(step = "decay"))
  body <- expect_page_works(op, "spatial", req)
  expect_identical(body$plot, list(step = "decay", type = "scatter"))
  expect_identical(vapply(body$plots, `[[`, "", "step"), c("corr", "decay"))
  titles <- vapply(body$tables, `[[`, "", "title")
  expect_identical(titles[-1], paste0("Distance decay of Bray-Curtis Dissimilarity and Haversine Distance: ", c("fits", "pairs")))   # no groups, no comparisons
  expect_true(all(c("slope", "p_value", "halving_distance") %in% unlist(body$tables[[2]]$columns)))
  expect_identical(body$tables[[3]]$n_rows, 1176L)                   # 49 samples, every pair
  expect_match(body$code, "<- distance_decay(dist,", fixed = TRUE)
  expect_match(body$code, "space = geo, data = biom)", fixed = TRUE)
  expect_match(body$code, "plot_scatter(decay)", fixed = TRUE)
  expect_true(any(grepl("^Nekola", body$methods$references)))

  # The groups' slopes compared; an exponential model fitted as a GLM.
  body <- expect_page_works(op, "spatial", plots = FALSE, list(
    steps = list(corr = list(permutations = 99),
                 decay = list(groups = "Sex", model = "exponential", fit = "glm", permutations = 19, n_draws = 50)),
    plot  = list(step = "decay") ))
  expect_identical(vapply(body$tables, `[[`, "", "title")[3], "Distance decay of Bray-Curtis Dissimilarity and Haversine Distance: comparisons")
  expect_identical(body$tables[[2]]$n_rows, 2L)
  expect_match(body$code, "fit = \"glm\"", fixed = TRUE)

  # Settings mieco's rules do not allow are not run: the page says what to
  # change. A request that fits the linear model as a GLM (the browser does
  # not send `fit` for the linear model)...
  needs <- r5_run(op, "spatial", list(steps = list(decay = list(model = "linear", fit = "glm")), plot = list(step = "decay")))$needs
  expect_identical(needs[[1]][c("step", "param", "label", "box")], list(step = "decay", param = "fit", label = "Fit", box = "Distance decay"))
  # ... log distances for the power model ...
  needs <- r5_run(op, "spatial", list(steps = list(decay = list(model = "power", log_space = TRUE)), plot = list(step = "decay")))$needs
  expect_identical(needs[[1]]$param, "log_space")
  # ... and, found when it runs, the logarithm of zero similarities, at
  # the control to change (mieco's input error about `fit`).
  needs <- r5_run(op, "spatial", list(steps = list(decay = list(model = "power", permutations = 9)), plot = list(step = "decay")))$needs
  expect_identical(needs[[1]][c("step", "param", "label", "box")], list(step = "decay", param = "fit", label = "Fit", box = "Distance decay"))
  expect_match(needs[[1]]$message, "similarity 0.*glm")

  # The distances between places are in kilometres, which mieco's own axis
  # says (`geo_dist()` records its units).
  env <- r5_eval_code(op, body$code)
  expect_identical(attr(env$decay, "units"), "km")
})


test_that("Source tracking takes the sources from the role, and every other sample as a sink", {

  sources <- list("Anterior nares", "Buccal mucosa", "Mid vagina", "Saliva")
  op <- local_r5_project(roles = list(source = list(column = "Env", levels = sources)))

  schema <- response_json(op$post("/api/page/schema", list(page = "source-tracking")))$page
  expect_false("sources" %in% vapply(schema$steps[[1]]$params, `[[`, "", "name"))
  expect_match(schema$preparation, "uses the counts before rarefying")

  body <- expect_page_works(op, "source-tracking", list(steps = list(st = list(depth = 500, sink_depth = 150, n_restarts = 2))))
  expect_identical(body$plot$type, "bar")
  st <- body$tables[[1]]
  expect_identical(unlist(st$columns), c("sample", unlist(sources), "Unknown"))
  expect_identical(st$n_rows, 10L)                   # the stool samples
  expect_match(body$code, "biom <- rbiom::mutate(biom,\n          source_group = factor(ifelse(Env %in% c(", fixed = TRUE)
  expect_match(body$code, "sources = \"source_group\"", fixed = TRUE)
  expect_no_match(body$code, "rarefy(biom", fixed = TRUE)
})


test_that("Source tracking runs on mieco's depths, leaving out the sinks too shallow for them", {

  # mieco rarefies the pooled sources and each sink to 1,000 reads, and
  # leaves out a sink with fewer, with a warning the page shows as it is
  # (HMP36, a stool sample of 182 reads).
  sources <- list("Anterior nares", "Buccal mucosa", "Mid vagina", "Saliva")
  op <- local_r5_project(roles = list(source = list(column = "Env", levels = sources)))
  schema <- response_json(op$post("/api/page/schema", list(page = "source-tracking")))$page
  params <- schema$steps[[1]]$methods$sourcetracker     # FEAST has a depth of its own
  expect_identical(Filter(function (p) p$name == "depth", params)[[1]]$default, 1000L)
  body <- expect_page_works(op, "source-tracking", list(steps = list(st = list(n_restarts = 2))))
  expect_identical(body$tables[[1]]$n_rows, 9L)
  expect_true(any(grepl("HMP36", unlist(body$warnings), fixed = TRUE)))
  expect_no_match(body$code, "sink_depth", fixed = TRUE)
})


test_that("the browser shows the steps a page uses, and the optional steps to turn on", {

  skip_if_not_installed("V8")
  op <- local_r5_project(roles = list(latitude = "Latitude", longitude = "Longitude"))
  js <- V8::v8()
  src <- paste(readLines(system.file("www", "js", "schema.js", package = "atima"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  js$eval(gsub("(^|\n)export ", "\\1", src))
  js$eval(paste0("const schema = (", op$post("/api/page/schema", list(page = "spatial"))$body, ").page;"))
  js$eval("const used = on => schema.steps.filter(s => isUsed(schema, s, on)).map(s => s.name);")

  # Alpha diversity only feeds Moran's I, which is off until turned on.
  expect_identical(js$get("used({})"), c("dist", "geo", "corr"))
  expect_identical(js$get("used({ moran: true })"), c("dist", "geo", "corr", "alpha", "moran"))
  expect_identical(js$get("used({ mem: true })"), c("dist", "geo", "corr", "mem"))
  expect_identical(js$get("used({ decay: true })"), c("dist", "geo", "corr", "decay"))

  # The controls of distance decay that have an effect follow the model.
  js$eval("const decay = schema.steps.find(s => s.name === 'decay');")
  js$eval("const active = v => stepControls(decay, v).filter(c => c.active).map(c => c.p.name);")
  expect_false("fit" %in% js$get("active({})"))
  expect_true(all(c("log_space", "similarity") %in% js$get("active({})")))
  expect_true("fit" %in% js$get("active({ model: 'power' })"))
  expect_false(any(c("log_space", "similarity", "compare", "n_draws") %in% js$get("active({ model: 'power' })")))
  expect_true(all(c("compare", "n_draws", "p_adjust") %in% js$get("active({ groups: 'Sex' })")))
  expect_false("n_draws" %in% js$get("active({ groups: 'Sex', compare: false })"))
  expect_identical(js$get("Object.keys(stepArgs(decay, { model: 'linear', fit: 'glm' }))"), "model")
  expect_identical(js$get("plotLabel('prc')"), "Response curves")
})


test_that("Assembly: iCAMP's processes by phylogenetic bin", {

  op <- local_open_project()
  r5_set_state(op, list(confirmed = TRUE, roles = list(group = list("Body Site"))))

  schema <- page_schema_of(op, "assembly")
  bins   <- Filter(function (s) s$name == "bins", schema$steps)[[1]]
  params <- stats::setNames(bins$params, vapply(bins$params, `[[`, "", "name"))
  expect_true(bins$optional)
  expect_false(bins$on)
  expect_match(bins$slow, "possibly hours", fixed = TRUE)
  expect_setequal(names(params), c("groups", "max_distance", "min_bin_size", "index", "conf_threshold", "nti_threshold", "rc_threshold", "n_draws", "seed"))
  expect_identical(params$groups$default, "Body Site")
  # Which threshold applies to which index is mieco's rule.
  expect_identical(params$conf_threshold$when, list(list(param = "index", is = "confidence")))
  for (arg in c("nti_threshold", "rc_threshold")) expect_identical(params[[arg]]$when, list(list(param = "index", is = "ses_rc")))
  plots <- Filter(function (p) p$step == "bins", schema$plots)
  expect_identical(vapply(plots, `[[`, "", "type"), c("bar", "heatmap"))
  expect_identical(vapply(plots[[2]]$params, `[[`, "", "name")[1:2] %in% c("group", "n_bins"), c(TRUE, TRUE))

  # On the features themselves, whatever rank atima chose: they are the
  # tree's tips.
  req  <- list(steps = list(bins = list(n_draws = 20)), plot = list(step = "bins"))
  body <- expect_page_works(op, "assembly", req)
  expect_identical(body$plot, list(step = "bins", type = "bar"))
  expect_match(body$code, "<- icamp(biom, groups = \"Body Site\", n_draws = 20, data = biom)", fixed = TRUE)
  titles <- vapply(Filter(function (t) t$step == "bins", body$tables), `[[`, "", "title")
  expect_identical(sub("^.*: ", "", titles), c("pairs", "groups", "bins", "contributions", "taxa"))
  expect_true(any(grepl("^Ning", body$methods$references)))

  # The heat map is of one group's bins, chosen from those the result has.
  mine <- Filter(function (p) p$step == "bins", body$plots)[[1]]
  expect_identical(unlist(mine$choices$group), c("all", "Anterior nares", "Buccal mucosa", "Mid vagina", "Saliva", "Stool"))
  body <- r5_run(op, "assembly", utils::modifyList(req, list(plot = list(step = "bins", type = "heatmap", args = list(group = "Stool", n_bins = 5)))))
  expect_match(body$code, "plot_heatmap(bins, group = \"Stool\", n_bins = 5)", fixed = TRUE)
})


test_that("Source tracking by FEAST: pooled sources, the fit, and what stops it in the page's words", {

  roles <- list(source = list(column = "Env", levels = list("Saliva", "Buccal mucosa")))
  op  <- local_r5_project(roles = roles)
  on  <- function (...) list(steps = list(st = c(list(method = "feast"), list(...))))

  # One page for both methods; SourceTracker is still where it opens.
  st  <- page_schema_of(op, "source-tracking")$steps[[1]]
  sel <- st$params[[1]]
  expect_identical(vapply(sel$choices, `[[`, "", "short"), c("SourceTracker", "FEAST"))
  expect_identical(sel$default, "sourcetracker")
  own <- stats::setNames(st$methods$feast, vapply(st$methods$feast, `[[`, "", "name"))
  expect_setequal(names(own), c("environments", "depth", "max_iters", "tol", "seed"))
  expect_true(own$environments$default)
  expect_identical(vapply(own[c("environments", "depth", "max_iters", "tol")], `[[`, "", "tier"),
                   c(environments = "main", depth = "main", max_iters = "more", tol = "more"))
  expect_identical(own$seed$when, list(list(param = "depth", not_null = TRUE)))
  expect_match(st$slow, "can take minutes", fixed = TRUE)

  body <- expect_page_works(op, "source-tracking", on())
  expect_identical(body$plot, list(step = "st", type = "bar"))
  expect_identical(sub("^.*: ", "", vapply(body$tables, `[[`, "", "title")), c("proportions", "fit"))
  expect_identical(unlist(body$tables[[1]]$columns), c("sample", "Saliva", "Buccal mucosa", "Unknown"))
  expect_true("converged" %in% unlist(body$tables[[2]]$columns))
  expect_match(body$code, "<- feast(genera, sources = \"source_group\", environments = TRUE, data = biom)", fixed = TRUE)
  expect_match(body$methods$text, "FEAST", fixed = TRUE)
  expect_true(any(grepl("^Shenhav", body$methods$references)))
  expect_identical(unlist(body$notes), "20 source samples (Buccal mucosa: 10, Saliva: 10) and 30 sinks.")
  expect_match(plot_description("source-tracking", "st", "bar"), "resembles the known ones is underestimated", fixed = TRUE)

  # Each source sample a source; a fit that did not settle is said.
  body <- r5_run(op, "source-tracking", on(environments = FALSE, max_iters = 10))
  expect_identical(length(unlist(body$tables[[1]]$columns)), 22L)
  expect_match(unlist(body$notes)[2], "The estimates of 30 of 30 sinks had not settled", fixed = TRUE)

  # Sinks shallower than the depth are left out, with mieco's warning; a
  # source shallower than it is a need at Depth.
  body <- r5_run(op, "source-tracking", on(depth = 1190))
  expect_match(unlist(body$warnings), "2 sinks have fewer than 'Depth' (1190) reads", fixed = TRUE, all = FALSE)
  expect_match(unlist(body$notes), "and 28 sinks", fixed = TRUE)
  need <- r5_run(op, "source-tracking", on(depth = 2000))$needs[[1]]
  expect_identical(need[c("param", "label")], list(param = "depth", label = "Depth"))
  expect_match(need$message, "source samples have fewer than 'Depth' (2000) reads", fixed = TRUE)

  # With the sinks named too, the other samples are left out.
  r5_set_state(op, list(confirmed = TRUE, roles = c(roles, list(sink = list(column = "Env", levels = list("Sink"))))))
  body <- expect_page_works(op, "source-tracking", on())
  expect_identical(body$tables[[1]]$n_rows, 10L)
  expect_match(body$code, "rbiom::subset_samples(biom,\n          Env %in% c(\"Saliva\", \"Buccal mucosa\", \"Sink\"))", fixed = TRUE)
  expect_match(body$methods$text, "Only 30 of the 50 samples were analysed: those whose Env was 'Saliva', 'Buccal mucosa' or 'Sink'", fixed = TRUE)
  expect_match(body$preparation, "source and sink samples only", fixed = TRUE)
  # Of two columns: a source by one, or a sink by the other.
  r5_set_state(op, list(confirmed = TRUE, roles = c(roles, list(sink = list(column = "Arm", levels = list("treated"))))))
  body <- expect_page_works(op, "source-tracking", on())
  expect_match(body$code, "| Arm %in% \"treated\"", fixed = TRUE)

  # Roles that leave nothing to trace.
  r5_set_state(op, list(confirmed = TRUE, roles = list(source = list(column = "Sex", levels = list("Female", "Male")))))
  expect_match(r5_run(op, "source-tracking", on())$needs[[1]]$message, "Every sample analysed is a source, so there is no sink to trace.", fixed = TRUE)
  step <- page_def("source-tracking")$chain$st
  expect_match(sources_need(step, list(), data.frame(source_group = c("Unknown", NA)))$message, "called 'Unknown'", fixed = TRUE)
  expect_match(sources_need(step, list(), data.frame(source_group = c(NA, NA)))$message, "None of the samples analysed is a source", fixed = TRUE)
  expect_null(sources_need(step, list(), data.frame(source_group = c("a", NA))))
})
