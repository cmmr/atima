# The pages of the area "Ecology": Assembly, Niche breadth, Nestedness,
# Spatial and Source tracking.

test_that("Assembly fits the neutral model, and the phylogenetic null models with a tree", {

  op   <- local_open_project()
  body <- expect_page_works(op, "assembly", list(steps = list(
    processes = list(n_draws = 49), mpd = list(n_draws = 99), mntd = list(n_draws = 99))))
  expect_identical(vapply(body$plots, `[[`, "", "step"), c("neutral", "processes", "mpd", "mntd"))
  expect_identical(body$plot$type, "neutral")
  expect_match(body$code, "neutral  <- neutral_model(counts", fixed = TRUE)
  expect_match(body$code, "tree = tree", fixed = TRUE)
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
  expect_match(body$code, "test     <- nodf_test(counts, n_draws = 99)", fixed = TRUE)
})


test_that("Spatial reads the coordinates from the roles", {

  op <- local_r5_project(roles = list(latitude = "Latitude", longitude = "Longitude"))

  schema <- response_json(op$post("/api/page/schema", list(page = "spatial")))$page
  corr   <- Filter(function (s) s$name == "corr", schema$steps)[[1]]
  y      <- Filter(function (p) p$name == "y", corr$params)[[1]]
  expect_identical(unlist(y$default), c("Longitude", "Latitude"))
  moran  <- Filter(function (s) s$name == "moran", schema$steps)[[1]]
  expect_false(any(c("x", "space") %in% vapply(moran$params, `[[`, "", "name")))

  body <- expect_page_works(op, "spatial", list(steps = list(
    corr = list(permutations = 99), moran = list(permutations = 99), mem = list())))
  expect_identical(vapply(body$plots, `[[`, "", "step"), c("corr", "moran", "mem"))
  expect_match(body$code, "moran    <- moran_i(alpha,", fixed = TRUE)
  expect_match(body$code, "space = c(\"Longitude\", \"Latitude\")", fixed = TRUE)
  expect_match(body$code, "mem      <- dbmem(space = c(\"Longitude\", \"Latitude\")", fixed = TRUE)

  # The map of the spatial eigenvectors takes the coordinates from the metadata.
  body <- r5_run(op, "spatial", list(steps = list(mem = list()), plot = list(step = "mem", type = "map")))
  expect_match(body$code, "plot_map(mem,", fixed = TRUE)
  expect_match(body$code, "coords = metadata[, c(\"Longitude\", \"Latitude\"), drop = FALSE])", fixed = TRUE)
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
  expect_match(body$code, "metadata[[\".source\"]] <- factor(ifelse(metadata[[\"Env\"]] %in% c(", fixed = TRUE)
  expect_match(body$code, "sources = \".source\"", fixed = TRUE)
  expect_no_match(body$code, "rarefy(counts", fixed = TRUE)
})


test_that("Source tracking's depths default to what the project's samples allow", {

  # mieco rarefies the pooled sources and each sink to 1,000 reads; a
  # project whose shallowest sink or pooled source has fewer gets less.
  summary <- list(level_reads = list(Env = list(
    min    = list(Skin = 300, Gut = 800, Stool = 420, Saliva = 2000),
    sum    = list(Skin = 900, Gut = 5000, Stool = 3000, Saliva = 9000),
    na_min = 610 )))
  state <- function (levels) list(roles = list(source = list(column = "Env", levels = levels)))
  expect_identical(source_depths(summary, state(list("Gut", "Saliva"))), list(depth = 1000L, sink_depth = 300L))
  expect_identical(source_depths(summary, state(list("Skin", "Gut"))), list(depth = 900L, sink_depth = 420L))
  expect_identical(source_depths(list(), state(list("Skin"))), list())
  expect_identical(source_depths(summary, list()), list())

  # The page shows them as its defaults, and runs on them.
  sources <- list("Anterior nares", "Buccal mucosa", "Mid vagina", "Saliva")
  op <- local_r5_project(roles = list(source = list(column = "Env", levels = sources)))
  schema <- response_json(op$post("/api/page/schema", list(page = "source-tracking")))$page
  params <- schema$steps[[1]]$params
  default <- function (name) Filter(function (p) p$name == name, params)[[1]]$default
  expect_lte(default("depth"), 1000)
  expect_lte(default("sink_depth"), default("depth"))
  body <- expect_page_works(op, "source-tracking", list(steps = list(st = list(n_restarts = 2))))
  expect_match(body$code, sprintf("sink_depth = %i", default("sink_depth")), fixed = TRUE)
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
  expect_identical(js$get("used({})"), c("dist", "corr"))
  expect_identical(js$get("used({ moran: true })"), c("dist", "corr", "alpha", "moran"))
  expect_identical(js$get("used({ mem: true })"), c("dist", "corr", "mem"))
  expect_identical(js$get("plotLabel('prc')"), "Response curves")
})
