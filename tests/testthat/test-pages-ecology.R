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
  params <- schema$steps[[1]]$params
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
  expect_identical(js$get("plotLabel('prc')"), "Response curves")
})
