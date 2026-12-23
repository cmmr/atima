# The analysis pages (REVAMP.md, "Pages"): the registry, the controls each
# page gets from mieco's own descriptions, and the checks a request goes
# through before a worker is used.

# rbiom 3.1.0 warns about the encoding of its own example file's path when
# it loads `hmp50`; that is rbiom's, and not what these tests are about.
hmp50_summary <- function () {
  biom <- withCallingHandlers(rbiom::hmp50, warning = function (w) {
    if (grepl("native encoding|translated to UTF-8", conditionMessage(w))) invokeRestart("muffleWarning") })
  biom_summary(biom)
}

# A state in force for hmp50: as detected, with the given changes.
hmp50_state <- function (summary, ...) {
  state <- state_effective(list(), summary$detected)
  utils::modifyList(state, list(...), keep.null = TRUE)
}

# The pages built so far in the areas Alpha and Beta diversity, and those
# of any area that are not built yet.
built_alpha_beta <- c("alpha", "richness", "distances", "group-tests", "explains", "turnover", "drivers", "mantel")
unbuilt_pages    <- function () setdiff(names(page_registry()), built_pages())

step_of  <- function (schema, name) Filter(function (s) s$name == name, schema$steps)[[1]]
param_of <- function (step, name) Filter(function (p) p$name == name, step$params)[[1]]


test_that("the registry lists 42 pages in ten areas, with Ordination built", {

  reg <- page_registry()
  expect_length(reg, 42L)
  expect_identical(unique(vapply(reg, `[[`, "", "area")), names(page_areas))
  expect_length(page_areas, 10L)

  # Built pages are those with a chain; every page is built.
  expect_true(all(c("ordination", built_alpha_beta, "da-test") %in% built_pages()))
  expect_identical(built_pages(), names(Filter(function (p) !is.null(p$chain), reg)))
  expect_length(built_pages(), 42L)

  # Every page names the mieco functions it calls, and they exist.
  exported <- getNamespaceExports("mieco")
  for (id in names(reg)) {
    fns <- reg[[id]]$fns
    expect_gt(length(fns), 0, label = id)
    expect_true(all(fns %in% exported), info = paste(id, paste(setdiff(fns, exported), collapse = ", ")))
    expect_true(all(reg[[id]]$needs$roles %in% state_roles), info = id)
  }

  # A built page's chain: a result it shows, steps it draws, and inputs
  # that are steps before them.
  def <- page_def("ordination")
  expect_identical(names(def$chain), c("dist", "ord", "test"))
  expect_identical(def$result, "ord")
  for (name in names(def$chain))
    for (input in def$chain[[name]]$inputs)
      expect_lt(match(input, names(def$chain)), match(name, names(def$chain)))

  # The navigation's view of it.
  areas <- pages_overview()
  expect_identical(vapply(areas, function (a) as.character(a$id), ""), names(page_areas))
  beta <- Filter(function (a) a$id == "beta", areas)[[1]]
  ord  <- Filter(function (p) p$id == "ordination", beta$pages)[[1]]
  expect_true(as.logical(ord$built))
  listed <- unlist(lapply(areas, `[[`, "pages"), recursive = FALSE)
  expect_setequal(vapply(Filter(function (p) isTRUE(as.logical(p$built)), listed), function (p) as.character(p$id), ""), built_pages())

  # The schema route serves it, to anyone.
  REQ  <- local_test_req()
  resp <- handle_request(fake_request("POST", "/api/schema", list()), test_app(REQ))
  expect_identical(resp$status, 200L)
  body <- response_json(resp)
  expect_length(body$areas, 10L)
  expect_identical(body$mieco, as.character(utils::packageVersion("mieco")))
  expect_true(all(unlist(body$exports) %in% export_whats))
})


test_that("a page that is not built, or that a project cannot use, says why", {

  summary <- hmp50_summary()
  state   <- hmp50_state(summary, roles = NULL)

  expect_match(page_unmet(page("beta", "Example", fns = "beta_div"), state), "not built")
  expect_null(page_unmet(page_def("ordination"), state))

  # A page that needs a role, before it is set.
  def <- page("beta", "Example", needs = page_needs(roles = "group"), chain = page_def("ordination")$chain, result = "ord")
  expect_match(page_unmet(def, state), "sample groups")
  expect_null(page_unmet(def, hmp50_state(summary, roles = list(group = "Body Site"))))

  # One that needs counts, or a tree.
  def <- page("beta", "Example", needs = page_needs(data_type = "counts", tree = TRUE), chain = page_def("ordination")$chain, result = "ord")
  expect_match(page_unmet(def, hmp50_state(summary, data_type = "proportions")), "whole-number counts")
  expect_match(page_unmet(def, state, tree = FALSE), "phylogenetic tree")
  expect_null(page_unmet(def, state, tree = TRUE))

  # A page that is listed but not built (every page is built now, so one
  # is added to the registry for this).
  reg <- page_registry()
  local_mocked_bindings(page_registry = function () c(reg, list(unbuilt = page("data", "Not built", fns = "rarefy"))))
  schema <- page_schema(unbuilt_pages()[[1]], summary, state)
  expect_null(schema$steps)
  expect_match(schema$unmet, "not built")
})


test_that("a page's controls are mieco's, without what only R can give", {

  summary <- hmp50_summary()
  schema  <- page_schema("ordination", summary, hmp50_state(summary))

  expect_identical(vapply(schema$steps, `[[`, "", "name"), c("dist", "ord", "test"))
  expect_identical(schema$result, "ord")

  shown <- c("choice", "number", "integer", "logical", "string", "samples", "columns", "features", "model")
  for (step in schema$steps) {
    for (p in c(step$params, unlist(step$methods, recursive = FALSE))) {
      expect_false(isTRUE(p$r_only), info = paste(step$name, p$name))
      expect_false(identical(p$type, "dots"), info = paste(step$name, p$name))
      expect_true(is_scalar_character(p$label) && nzchar(p$label), info = paste(step$name, p$name))
    }
    # Every control the step offers is an argument of its function.
    fn_args <- names(formals(getExportedValue("mieco", step$fns[[1]])))
    for (p in step$params) expect_true(p$name %in% fn_args, info = paste(step$name, p$name))
  }

  # The data arguments are atima's to give: the counts, the tree, the
  # metadata, the distances from the step before.
  for (step in schema$steps)
    expect_false(any(c("counts", "tree", "data", "dm", "x") %in% vapply(step$params, `[[`, "", "name")), info = step$name)

  # The selectors, with atima's defaults.
  expect_identical(step_of(schema, "dist")$selector, "metric")
  expect_identical(param_of(step_of(schema, "dist"), "metric")$default, "bray")
  expect_identical(step_of(schema, "ord")$selector, "method")
  expect_identical(param_of(step_of(schema, "ord"), "method")$default, "pcoa")
  expect_identical(param_of(step_of(schema, "test"), "test")$default, "permanova")
  expect_true(step_of(schema, "test")$optional)

  # Both wrappers' methods are offered by the one step, and each method
  # that takes arguments of its own has them, without the wrapper's.
  ord <- step_of(schema, "ord")
  ids <- vapply(param_of(ord, "method")$choices, `[[`, "", "id")
  expect_true(all(c("pcoa", "nmds", "pca", "rda") %in% ids))
  expect_identical(unique(vapply(param_of(ord, "method")$choices, `[[`, "", "wrapper")), c("dist_ord", "count_ord"))
  expect_true(all(names(ord$methods) %in% ids))
  for (m in names(ord$methods))
    expect_false(any(vapply(ord$methods[[m]], `[[`, "", "name") %in% vapply(ord$params, `[[`, "", "name")), info = m)

  # Which controls a method uses is mieco's to say, for the settings: PCoA
  # has no model of the samples, db-RDA does.
  x <- page_resolve("ordination", list(steps = list(ord = list(method = "pcoa"))), summary, hmp50_state(summary))
  expect_false(x$steps$ord$params$groups$active)
  expect_match(x$steps$ord$params$groups$why, "no model of the samples")
  x <- page_resolve("ordination", list(steps = list(ord = list(method = "dbrda"))), summary, hmp50_state(summary))
  expect_true(x$steps$ord$params$groups$active)

  # Plots: each drawn step's, the result's first.
  plots <- vapply(schema$plots, function (p) paste(p$step, p$type), "")
  expect_identical(plots[[1]], "ord scatter")
  expect_true("test null" %in% plots)
  for (p in schema$plots) expect_identical(p$fn, paste0("plot_", p$type))

  # A plot option that only some methods' results use names them, as
  # mieco's description of it does: the constraints of a constrained
  # ordination, the links of a PCA's features.
  scatter <- Filter(function (p) p$step == "ord" && p$type == "scatter", schema$plots)[[1]]
  option  <- function (name) Filter(function (p) p$name == name, scatter$params)[[1]]
  expect_setequal(unlist(option("biplot")$methods), c("dbrda", "capscale", "rda", "cca"))
  expect_setequal(unlist(option("links")$methods), c("pca", "rpca", "rpca_phylo"))
})


test_that("choices carry their registry columns, mieco's tiers first", {

  summary <- hmp50_summary()
  metric  <- param_of(step_of(page_schema("ordination", summary, hmp50_state(summary)), "dist"), "metric")

  expect_gt(length(metric$choices), 20)
  for (ch in metric$choices) {
    expect_true(all(c("id", "name", "weighted", "input", "tier", "use_when") %in% names(ch)), info = ch$id)
    expect_true(is_scalar_character(ch$use_when) && nzchar(ch$use_when), info = ch$id)
  }

  tiers <- vapply(metric$choices, `[[`, "", "tier")
  expect_identical(tiers, tiers[order(match(tiers, choice_tiers))])
  expect_identical(tiers[[1]], "recommended")

  # The registry's own columns come through unchanged.
  reg <- Filter(function (p) p$name == "metric", mieco_entry("beta_div")$params)[[1]]$choices
  bray <- Filter(function (ch) ch$id == "bray", reg)[[1]]
  mine <- Filter(function (ch) ch$id == "bray", metric$choices)[[1]]
  for (col in names(bray)) expect_identical(mine[[col]], bray[[col]], info = col)
})


test_that("choices the data rule out are disabled with the reason, and depth-sensitive ones warn when not rarefied", {

  summary <- hmp50_summary()
  metric  <- function (state, tree = TRUE) {
    s <- summary; s$tree <- tree
    param_of(step_of(page_schema("ordination", s, state), "dist"), "metric")$choices
  }
  find <- function (choices, id) Filter(function (ch) ch$id == id, choices)[[1]]

  # Rarefied counts with a tree: everything can be chosen, and nothing
  # warns. How many features rarefying leaves is not known before it runs,
  # so no choice is ruled out on them (the worker judges that).
  rarefied <- metric(hmp50_state(summary))
  expect_false(any(vapply(rarefied, function (ch) !is.null(ch$disabled), logical(1))))
  expect_false(any(vapply(rarefied, function (ch) !is.null(ch$warn), logical(1))))

  # Without a tree, the phylogenetic metrics are shown, disabled.
  untreed <- metric(hmp50_state(summary), tree = FALSE)
  expect_match(find(untreed, "unweighted_unifrac")$disabled, "phylogenetic tree")
  expect_null(find(untreed, "bray")$disabled)

  # Counts as they are: unweighted metrics (presence and absence depend on
  # depth) warn; they stay available.
  as_is <- metric(hmp50_state(summary, preparation = list(depth = list(route = "as_is"))))
  expect_match(find(as_is, "jaccard")$warn, "Sensitive to sequencing depth")
  expect_null(find(as_is, "jaccard")$disabled)
  expect_match(find(as_is, "bray")$warn, "Sensitive to sequencing depth")   # reads the counts as they are
  expect_null(find(as_is, "hellinger")$warn)                               # reads proportions
  # As they are, the features are known: more of them (490) than samples
  # (50) rules out a metric that needs fewer.
  expect_match(find(as_is, "mahalanobis_distance")$disabled, "more samples than features")

  # Proportions: what needs counts is disabled.
  props <- metric(hmp50_state(summary, data_type = "proportions", preparation = list(depth = list(route = "as_is"))))
  counts_only <- Filter(function (ch) identical(ch$input, "counts"), props)
  expect_gt(length(counts_only), 0)
  for (ch in counts_only) expect_match(ch$disabled, "Needs whole-number counts", info = ch$id)
  expect_null(find(props, "bray")$disabled)
  expect_null(find(props, "jaccard")$warn)
})


test_that("defaults come from the project's roles", {

  summary <- hmp50_summary()

  # No role: no default.
  schema <- page_schema("ordination", summary, hmp50_state(summary, roles = NULL))
  expect_null(param_of(step_of(schema, "test"), "groups")$default)

  # Nothing confirmed: the guessed sample groups.
  schema <- page_schema("ordination", summary, hmp50_state(summary))
  expect_identical(param_of(step_of(schema, "test"), "groups")$default, "Body Site")

  # The sample groups: the test's groups and the scatter plot's colors.
  schema <- page_schema("ordination", summary, hmp50_state(summary, roles = list(group = "Body Site")))
  groups <- param_of(step_of(schema, "test"), "groups")
  expect_identical(groups$default, "Body Site")
  expect_true(groups$wired)
  scatter <- Filter(function (p) p$type == "scatter", schema$plots)[[1]]
  expect_identical(Filter(function (p) p$name == "groups", scatter$params)[[1]]$default, "Body Site")
})


test_that("a request is checked with mieco_check() before a worker is used", {

  summary <- hmp50_summary()
  state   <- hmp50_state(summary, roles = list(group = "Body Site"))
  check   <- function (request) check_page_request("ordination", request, summary, state)

  # Nothing given: the defaults, from atima and from the roles.
  r <- check(list())
  expect_identical(r$needed, c("dist", "ord"))
  expect_identical(r$steps$dist$fn, "beta_div")
  expect_identical(r$steps$dist$args$metric, "bray")
  expect_identical(r$steps$ord$fn, "dist_ord")
  expect_identical(r$plot[c("step", "type", "fn")], list(step = "ord", type = "scatter", fn = "plot_scatter"))
  expect_identical(r$plot$args$groups, "Body Site")

  # The optional test, with its groups from the roles.
  r <- check(list(steps = list(test = list())))
  expect_identical(r$needed, c("dist", "ord", "test"))
  expect_identical(r$steps$test$args$groups, "Body Site")

  # A method of the other wrapper runs without the distances.
  r <- check(list(steps = list(ord = list(method = "pca"))))
  expect_identical(r$steps$ord$fn, "count_ord")
  expect_identical(r$needed, "ord")

  # A method without a model of the samples is not given the groups from the roles.
  expect_null(check(list(steps = list(ord = list(method = "pcoa"))))$steps$ord$args$groups)

  # Refused, in words that complete "Argument 'request' ...".
  refused <- function (request, pattern) expect_error(check(request), pattern)
  refused(list(steps = list(dist = list(metric = "no_such_metric"))), "metric")
  # A setting mieco refuses is what the controls need, in mieco's words.
  expect_match(check(list(steps = list(test = list(groups = "No Such Column"))))$needs[[1]]$message, "No Such Column")
  refused(list(steps = list(dist = list(r_only_thing = 1))), "r_only_thing")
  refused(list(steps = list(nope = list())), "nope")
  refused(list(plot = list(step = "ord", type = "nope")), "nope")
  refused(list(preparation = list(depth = list(route = "rarefy", depth = 10^9))), "")

  # A page that is not built.
  local({
    reg <- page_registry()
    local_mocked_bindings(page_registry = function () c(reg, list(unbuilt = page("data", "Not built", fns = "rarefy"))))
    expect_error(check_page_request(unbuilt_pages()[[1]], list(), summary, state), "not built")
  })

  # Through the route: 400 with the message, and no job.
  op <- local_open_project()
  resp <- op$post("/api/page/run", list(page = "ordination", request = list(steps = list(dist = list(metric = "no_such_metric")))))
  expect_identical(resp$status, 400L)
  expect_match(response_json(resp)$error$message, "^Argument 'request' ")
  if (length(unbuilt_pages()) > 0)
    expect_identical(op$post("/api/page/run", list(page = unbuilt_pages()[[1]]))$status, 400L)
})


test_that("every page on a project with no metadata either runs or says it needs a metadata table", {

  # A table of counts uploaded alone has no metadata columns. mieco reads
  # the columns from `{}`, never from `[]`: the request checks used to fail
  # with "`data$columns` must be a list named by column".
  biom <- withCallingHandlers(rbiom::hmp50$clone(), warning = function (w) {
    if (grepl("native encoding|translated to UTF-8", conditionMessage(w))) invokeRestart("muffleWarning") })
  biom$metadata <- biom$metadata[, ".sample", drop = FALSE]
  summary <- biom_summary(biom)
  state   <- state_effective(list(), summary$detected)
  expect_length(state$columns, 0L)

  expect_identical(names(check_data(summary, state)$columns), character(0))

  ran <- needs <- refused <- character(0)
  for (id in built_pages()) {
    r <- tryCatch(check_page_request(id, list(), summary, state), error = function (e) e)
    if (inherits(r, "error")) {
      expect_match(conditionMessage(r), "no sample metadata: add a metadata table", info = id)
      refused <- c(refused, id)
    } else if (!is.null(r$needs)) {
      for (n in r$needs) expect_no_match(n$message, "must be a list named by column", info = id)
      if (any(grepl("column|variable", vapply(r$needs, `[[`, "", "message"))))
        expect_true(any(grepl("no sample metadata", vapply(r$needs, `[[`, "", "message"))), info = id)
      needs <- c(needs, id)
    } else {
      expect_false(is.null(r$plot), info = id)
      ran <- c(ran, id)
    }
  }
  expect_true(all(c("ordination", "alpha", "stacked-bars") %in% c(ran, needs)))
  expect_true("ordination" %in% ran)
  expect_true(all(c("group-tests", "da-test") %in% refused))
})


test_that("image settings are checked and completed", {

  expect_equal(check_image(list()), list(format = "png", width = 720, height = 576, ratio = 1, zoom = 1, grow = FALSE))
  expect_equal(check_image(list(format = "svg", width = 300, ratio = 2))[c("format", "width", "height", "ratio")],
    list(format = "svg", width = 300, height = 576, ratio = 2))
  expect_error(check_image(list(format = "gif")), "format")
  expect_error(check_image(list(width = 10)), "between 150 and 4000 pixels")
  expect_error(check_image(list(height = 10^5)), "between 150 and 4000 pixels")
  expect_error(check_image(list(ratio = 9)), "pixel ratio")
  expect_error(check_image(list(width = "wide")), "not a number")
  expect_error(check_image(list(depth = 1)), "unknown image setting")
})


test_that("the columns atima chose for the user are said, to confirm: a guessed role's, a fallback", {

  summary  <- hmp50_summary()
  guessed  <- state_effective(list(), summary$detected)
  group    <- as.character(unlist(summary$detected$roles$group))[[1]]
  chosen   <- function (page, request, state) check_page_request(page, request, summary, state)$chosen
  of       <- function (x, step, param) Filter(function (n) n$step == step && n$param == param, x)

  # A role nobody confirmed (the guessed sample groups): said, as guessed.
  n <- of(chosen("alpha", list(steps = list(test = list())), guessed), "test", "groups")
  expect_length(n, 1L)
  expect_identical(n[[1]][c("label", "columns", "from", "role")], list(label = "Groups", columns = group, from = "guessed", role = "group"))
  # The page schema says so for the page's defaults too.
  expect_true(any(vapply(page_schema("ordination", summary, guessed)$chosen, function (n) n$param == "groups" && n$from == "guessed", logical(1))))

  # A role the user set, or a column the user chose: nothing to say.
  set <- state_effective(list(confirmed = TRUE, roles = list(group = group)), summary$detected)
  expect_length(of(chosen("alpha", list(steps = list(test = list())), set), "test", "groups"), 0L)
  expect_length(of(chosen("alpha", list(steps = list(test = list(groups = "Sex"))), guessed), "test", "groups"), 0L)

  # The project's first numeric column, where a role falls back on it.
  n <- of(chosen("mantel", list(), set), "test", "groups")
  expect_identical(n[[1]][c("label", "columns", "from", "role")], list(label = "Variable", columns = "Age", from = "fallback", role = "covariates"))
  covs <- state_effective(list(confirmed = TRUE, roles = list(covariates = "BMI")), summary$detected)
  expect_length(of(chosen("mantel", list(), covs), "test", "groups"), 0L)
})


test_that("mieco is told only what the main process knows exactly of the preparation in force", {

  summary <- hmp50_summary()
  as_is   <- check_data(summary, hmp50_state(summary, preparation = list(depth = list(route = "as_is"))))
  site    <- as_is$columns[["Body Site"]]

  # Every sample, as it is: the samples, each level's, the features.
  expect_identical(as_is$n_samples, 50L)
  expect_identical(sum(site$n) + site$n_missing, 50)
  # The features at the rank atima chose (Genus), the tree still there for
  # a method that needs it (the run then takes the features themselves).
  expect_identical(as_is$n_features, as.integer(summary$n_taxa[["Genus"]]))
  expect_true(as_is$tree)
  expect_identical(as_is$values, "counts")

  # Rarefied to a depth some samples lack: not how many samples or features
  # are left, nor how many in each level; the levels rarefying keeps.
  depth    <- sort(unlist(summary$depths))[[3]]
  # What is the same within each value of a column: known of every sample,
  # and not when some are left out, among which more may be.
  twice   <- summary
  twice$fields <- lapply(twice$fields, function (f) { if (f$name == "Sex") f$constant <- list("Age"); f })
  expect_identical(check_data(twice, hmp50_state(twice, preparation = list(depth = list(route = "as_is"))))$columns$Sex$constant, "Age")
  expect_identical(check_data(twice, hmp50_state(twice, preparation = list(depth = list(route = "as_is"))), list(is_control = list(made = "flag")))$columns$Sex$constant, c("Age", "is_control"))
  expect_null(check_data(twice, hmp50_state(twice, preparation = list(samples = list(`Body Site` = list("Stool")), depth = list(route = "as_is"))))$columns$Sex$constant)
  expect_false("constant" %in% names(second_data(check_data(twice, hmp50_state(twice)))$columns$Sex))

  rarefied <- check_data(summary, hmp50_state(summary, preparation = list(depth = list(route = "rarefy", depth = depth))))
  expect_null(rarefied$n_samples)
  expect_null(rarefied$features)
  expect_null(rarefied$n_features)
  expect_null(rarefied$columns[["Body Site"]]$n)
  expect_identical(rarefied$columns[["Body Site"]]$levels, site$levels)
  deep <- check_data(summary, hmp50_state(summary, preparation = list(depth = list(route = "rarefy", depth = 1e9))))
  expect_length(deep$columns[["Body Site"]]$levels, 0L)

  # Samples chosen by one column: that column's counts and the samples are
  # known, not another column's, nor the features.
  stool <- check_data(summary, hmp50_state(summary, preparation = list(samples = list(`Body Site` = list("Stool")), depth = list(route = "as_is"))))
  expect_identical(stool$columns[["Body Site"]]$levels, "Stool")
  expect_identical(stool$n_samples, as.integer(site$n[site$levels == "Stool"]))
  expect_null(stool$columns$Sex$n)
  expect_null(stool$n_features)
})
