# The pages of the area "Composition" (REVAMP.md, "Pages"): each has a
# chain from mieco's own descriptions, runs on the demo project with its
# defaults and with other settings, draws PNG, SVG and PDF, and gives a
# table, a Methods paragraph and R code that runs on its own.

comp_summary <- function () {
  biom <- withCallingHandlers(rbiom::hmp50, warning = function (w) {
    if (grepl("native encoding|translated to UTF-8", conditionMessage(w))) invokeRestart("muffleWarning") })
  biom_summary(biom)
}

comp_state <- function (summary, ...) {
  utils::modifyList(state_effective(list(), summary$detected), list(...), keep.null = TRUE)
}

comp_step  <- function (schema, name) Filter(function (s) s$name == name, schema$steps)[[1]]
comp_param <- function (step, name) Filter(function (p) p$name == name, step$params)[[1]]


test_that("the Composition pages are built, with controls from mieco", {

  ids <- c("stacked-bars", "heat-map", "core", "shared", "community-types", "ternary")
  expect_true(all(ids %in% built_pages()))

  summary <- comp_summary()
  state   <- comp_state(summary, roles = list(group = "Body Site"))

  for (id in ids) {
    schema <- page_schema(id, summary, state)
    expect_null(schema$unmet, info = id)
    expect_gt(length(schema$steps), 0)
    expect_gt(length(schema$plots), 0)
    for (step in schema$steps) for (p in c(step$params, unlist(step$methods, recursive = FALSE))) {
      expect_false(isTRUE(p$r_only), info = paste(id, p$name))
      expect_false(p$name %in% c("counts", "data", "tree", "x", "dm", "margin", "cpus"), info = paste(id, p$name))
    }
    # The groups come from the roles wherever a step takes them.
    for (step in schema$steps) {
      g <- Filter(function (p) p$name == "groups", step$params)
      if (length(g)) expect_identical(g[[1]]$default, "Body Site", info = id)
    }
  }

  # Drawing steps: the figure is the plot function's own call, so its
  # controls are the step's and the plot has none of its own.
  bars <- page_schema("stacked-bars", summary, state)
  expect_identical(bars$plots[[1]][c("step", "type", "fn")], list(step = "bars", type = "composition", fn = "plot_composition"))
  expect_length(bars$plots[[1]]$params, 0L)
  expect_true("n_features" %in% vapply(comp_step(bars, "bars")$params, `[[`, "", "name"))

  # The heat map's transformation is a control of the page, and its
  # metric's choices are mieco's, recommended first.
  heat   <- comp_step(page_schema("heat-map", summary, state), "heatmap")
  expect_identical(heat$selector, "metric")
  expect_identical(comp_param(heat, "norm")$default, "percent")
  tiers <- vapply(comp_param(heat, "metric")$choices, `[[`, "", "tier")
  expect_identical(tiers, tiers[order(match(tiers, choice_tiers))])

  # Community types: the step chooses among three functions, each with
  # its own controls, and with mieco's description of each as its help.
  types <- comp_step(page_schema("community-types", summary, state), "types")
  expect_identical(types$selector, fn_selector)
  choices <- comp_param(types, fn_selector)$choices
  expect_identical(vapply(choices, `[[`, "", "id"), c("enterotype", "dmm", "valencia"))
  for (ch in choices) expect_true(nzchar(ch$use_when) && nzchar(ch$name), info = ch$id)
  expect_identical(names(types$methods), c("enterotype", "dmm", "valencia"))
  expect_true("criterion" %in% vapply(types$methods$dmm, `[[`, "", "name"))

  # On proportions, DMM (which needs counts) is offered, disabled.
  props <- comp_state(summary, data_type = "proportions", preparation = list(depth = list(route = "as_is")))
  dmm   <- Filter(function (ch) ch$id == "dmm", comp_param(comp_step(page_schema("community-types", summary, props), "types"), fn_selector)$choices)[[1]]
  expect_match(dmm$disabled, "whole-number counts")

  # Shared features and the ternary plot need groups.
  expect_match(page_schema("shared", summary, comp_state(summary, roles = NULL))$unmet, "sample groups")
})


test_that("a request to a Composition page is checked before a worker is used", {

  summary <- comp_summary()
  state   <- comp_state(summary, roles = list(group = "Body Site"))

  r <- check_page_request("stacked-bars", list(steps = list(bars = list(n_features = 8))), summary, state)
  expect_identical(r$plot[c("step", "type", "fn")], list(step = "bars", type = "composition", fn = "plot_composition"))
  expect_identical(r$plot$args, r$steps$bars$args)
  expect_identical(r$plot$args$groups, "Body Site")
  expect_error(check_page_request("stacked-bars", list(plot = list(type = "scatter")), summary, state), "cannot have")
  expect_match(check_page_request("stacked-bars", list(steps = list(bars = list(n_features = 0))), summary, state)$needs[[1]]$message, "Features must be at least 1")

  # The step's own selector chooses the function, and is not passed on.
  r <- check_page_request("community-types", list(steps = list(types = list(method = "dmm", n_types = 2:3))), summary, state)
  expect_identical(r$steps$types$fn, "dmm")
  expect_null(r$steps$types$args$method)
  expect_identical(r$needed, "types")                      # DMM needs no distances
  r <- check_page_request("community-types", list(), summary, state)
  expect_identical(r$steps$types$fn, "enterotype")
  expect_identical(r$needed, c("dist", "types"))
  expect_error(check_page_request("community-types", list(steps = list(types = list(method = "kmeans"))), summary, state), "method")
  # An argument the chosen method does not take is a malformed request.
  expect_error(check_page_request("community-types", list(steps = list(types = list(method = "dmm", ch = "medoids"))), summary, state), "[Cc]h")
})


test_that("Stacked bars runs, by default and with other settings", {

  op <- local_open_project()
  page_check_state(op, roles = list(group = list("Body Site")), preparation = list(rank = "Genus"))

  body <- page_check(op, "stacked-bars", code = c("plot_composition(genera", "groups = \"Body Site\""),
    text = c("rarefied", "plot_composition"))
  expect_identical(body$plot, list(step = "bars", type = "composition"))
  expect_identical(body$tables[[1]]$title, "Stacked bars")
  # A row for each sample and segment, mieco's own table of what it drew.
  expect_identical(unlist(body$tables[[1]]$columns), c("sample", "group", "feature", "proportion"))
  expect_true("Other" %in% vapply(body$tables[[1]]$rows, function (r) r[[3]], ""))

  body <- page_check(op, "stacked-bars", list(steps = list(bars = list(n_features = 5, clust = "average", heatmap = TRUE, groups = "Sex"))),
    code = c("n_features = 5", "heatmap = TRUE", "groups = \"Sex\""))
  segments <- vapply(body$tables[[1]]$rows, function (r) r[[3]], "")
  expect_length(unique(segments), 6L)                    # five features and "Other"
  expect_identical(body$tables[[1]]$n_rows, 6L * 49L)

  # A figure redrawn at another size is not worked out again, and keeps its table.
  again <- page_check_run(op, "stacked-bars", list(steps = list(bars = list(n_features = 5, clust = "average", heatmap = TRUE, groups = "Sex"))),
    image = list(width = 500, height = 400))
  expect_identical(again$tables, body$tables)
})


test_that("Heat map runs, by default and with other settings", {

  op <- local_open_project()
  page_check_state(op, roles = list(group = list("Body Site")), preparation = list(rank = "Genus"))

  page_check(op, "heat-map", code = "plot_abundance(genera")
  body <- page_check(op, "heat-map", list(steps = list(heatmap = list(n_features = 12, norm = "clr", metric = "aitchison", group_means = TRUE))),
    code = c("norm = \"clr\"", "group_means = TRUE"))
  expect_identical(body$tables[[1]]$n_rows, 12L)
})


test_that("Core features runs, by default and with other settings", {

  op <- local_open_project()
  page_check_state(op, roles = list(group = list("Body Site")), preparation = list(rank = "Genus"))

  body <- page_check(op, "core", text = "Core", code = "core_features(genera, groups = \"Body Site\", data = biom)")
  expect_identical(body$plot$step, "core")
  expect_true("groups" %in% unlist(body$plots[[1]]$types))

  body <- page_check(op, "core", list(steps = list(core = list(groups = "Sex", prevalence = 0.8, detection = 0.001)), plot = list(type = "curve")),
    code = "prevalence = 0.8")
  expect_identical(body$plot$type, "curve")
})


test_that("Shared features runs, by default and with other settings", {

  op <- local_open_project()
  page_check_state(op, roles = list(group = list("Body Site")), preparation = list(rank = "Genus"))

  body <- page_check(op, "shared", text = "The features shared between groups of samples were counted", code = "shared_features(genera, groups = \"Body Site\", data = biom)")
  # Five groups: the result's own first plot, an UpSet plot, is drawn.
  expect_identical(unlist(body$plots[[1]]$types), c("upset", "venn"))
  expect_identical(body$plot$type, "upset")
  page_check(op, "shared", list(plot = list(type = "upset", args = list(n_intersections = 10))), code = "plot_upset(shared, n_intersections = 10)", formats = "png")
  page_check(op, "shared", list(steps = list(shared = list(groups = "Sex", prevalence = 0.5)), plot = list(type = "venn")),
    code = c("groups = \"Sex\"", "plot_venn("))
})


test_that("Community types runs, with each of its functions", {

  op <- local_open_project()
  page_check_state(op, preparation = list(rank = "Genus"))

  body <- page_check(op, "community-types", text = "nterotype", code = c("jensen(genera)", "enterotype(dist, counts = genera)"))
  expect_identical(body$plot$type, "bar")
  page_check(op, "community-types", list(steps = list(types = list(method = "dmm", n_types = 1:3))), code = "dmm(genera, n_types = 1:3)", formats = "png")
  page_check(op, "community-types", list(steps = list(dist = list(metric = "bray"), types = list(method = "enterotype", n_types = 2:4)), plot = list(type = "curve")),
    code = "bray(genera)", formats = "png")

  # VALENCIA's centroids are vaginal species: on other samples it warns.
  body <- page_check_run(op, "community-types", list(steps = list(types = list(method = "valencia"))))
  expect_true(any(grepl("centroids", unlist(body$warnings))))
})


test_that("Ternary runs in features mode and in samples mode", {

  op <- local_open_project()
  sites <- list("Saliva", "Stool", "Anterior nares")
  page_check_state(op, roles = list(group = list("Body Site")), preparation = list(rank = "Genus", samples = list(`Body Site` = sites)))

  # Features mode: three groups are the vertices.
  body <- page_check(op, "ternary", code = "plot_ternary(genera, groups = \"Body Site\", data = biom)")
  expect_identical(body$plot$type, "ternary")

  # Samples mode: three features, with ellipses.
  page_check(op, "ternary", list(steps = list(ternary = list(parts = list("Streptococcus", "Corynebacterium 1", "Bacteroides"), ellipses = "confidence"))),
    code = "parts = c(\"Streptococcus\", \"Corynebacterium 1\", \"Bacteroides\")")

  # A group that does not have three levels says so: what to change, not an
  # error.
  page_check_state(op, roles = list(group = list("Body Site")), preparation = list(rank = "Genus"))
  resp <- op$post("/api/page/run", list(page = "ternary", request = list()))
  expect_identical(resp$status, 200L)
  expect_match(response_json(resp)$needs[[1]]$message, "3")
})


test_that("the Composition and Data check pages run on relative abundances", {

  op   <- local_open_project()
  biom <- withCallingHandlers(rbiom::hmp50$clone(), warning = function (w) invokeRestart("muffleWarning"))
  biom$counts <- biom$counts / rep(Matrix::colSums(biom$counts), each = nrow(biom$counts))
  file <- withr::local_tempfile(fileext = ".biom")
  rbiom::write_biom(biom, file, format = "json")
  expect_identical(op$upload(file, "props.biom")$status, 200L)
  page_check_state(op, data_type = "proportions", roles = list(group = list("Body Site"), batch = "Sex"))

  for (id in c("stacked-bars", "heat-map", "core", "shared", "community-types", "zeros", "batch")) {
    body <- page_check_run(op, id)
    expect_gt(file.size(file.path(op$temp, basename(body$image_url))), 3000)
    expect_no_match(body$code, "rarefy(", fixed = TRUE)
  }

  # What needs counts is answered before a worker is used, saying why.
  resp <- op$post("/api/page/run", list(page = "community-types", request = list(steps = list(types = list(method = "dmm")))))
  expect_identical(resp$status, 200L)
  expect_match(response_json(resp)$needs[[1]]$message, "counts")
  expect_identical(op$post("/api/page/run", list(page = "reads"))$status, 400L)
})


test_that("a composition plot groups its features at a coarser rank of the taxonomy", {

  summary <- comp_summary()
  state   <- comp_state(summary, roles = list(group = "Body Site"))

  # The control offers the ranks coarser than the preparation's.
  bars <- comp_step(page_schema("stacked-bars", summary, state), "bars")
  expect_identical(comp_param(bars, "feature_groups")$type, "rank")
  expect_true("n_feature_groups" %in% vapply(bars$params, `[[`, "", "name"))
  # Coarser than the rank atima chose (Genus); with the features, every rank.
  expect_identical(check_data(summary, state)$ranks, c("Kingdom", "Phylum", "Class", "Order", "Family"))
  expect_identical(check_data(summary, comp_state(summary, preparation = list(rank = ".otu")))$ranks, c("Kingdom", "Phylum", "Class", "Order", "Family", "Genus"))
  expect_identical(check_data(summary, comp_state(summary, preparation = list(rank = "Family")))$ranks, c("Kingdom", "Phylum", "Class", "Order"))

  # The worker is told to give each feature's group at that rank.
  r <- check_page_request("stacked-bars", list(steps = list(bars = list(feature_groups = "Phylum"))), summary, state)
  expect_identical(r$plot$columns$feature_groups, list(rank = "Phylum"))
  r <- check_page_request("heat-map", list(steps = list(heatmap = list(feature_groups = "Phylum"))), summary, state)
  expect_identical(r$plot$columns$feature_groups, list(rank = "Phylum"))
  r <- check_page_request("stacked-bars", list(steps = list(bars = list(feature_groups = "Family"))), summary,
                          comp_state(summary, roles = list(group = "Body Site"), preparation = list(rank = "Family")))
  expect_identical(r$needs[[1]]$param, "feature_groups")

  # A rule of a kind of result (rarefaction curves drawn by coverage take
  # no depth) is a condition of the control.
  curve <- Filter(function (pl) identical(pl$type, "curve"), page_schema("reads", summary, state)$plots)[[1]]
  depth <- comp_param(curve, "depth")
  expect_true(any(vapply(depth$when, identical, NA, list(param = "by", not = "coverage"))))

  # Each feature's group: the rank's name for the rbiom object, whose
  # taxonomy mieco reads; looked up by the features' names for a table
  # (summed to a rank, or another step's), a feature not found being NA.
  biom <- rbiom::hmp50
  expect_identical(feature_groups_value(biom, biom, "Phylum"), "Phylum")
  tab <- matrix(1, 2, 3, dimnames = list(c("s1", "s2"), c("Streptococcus", "Unassigned", "Bacteroides")))
  expect_identical(feature_groups_value(tab, biom, "Phylum", rank = "Genus"), c("Firmicutes", NA, "Bacteroidetes"))
})


test_that("Stacked bars by phylum, and Core features with the core's abundance tested between groups", {

  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))

  page_check(op, "stacked-bars", list(steps = list(bars = list(feature_groups = "Phylum", n_feature_groups = 3))), formats = "png", code = c(
    "plot_composition(genera,", "feature_groups = feature_groups", "n_feature_groups = 3"))

  body <- page_run(op, "core", list(steps = list(test = TRUE), plot = list(step = "test", type = "box")))
  expect_identical(body$plot, list(step = "test", type = "box"))
  expect_identical(vapply(body$plots, `[[`, "", "step"), c("core", "test"))
  expect_page_result(op, "core", body, c("core", "test"), refs = 1,
    words = "total relative abundance of the core features",
    calls = c("<- core_abundance(genera)", "alpha_kruskal(abundance, groups = \"Body Site\", data = biom)"))
})


test_that("Core features: the abundance-occupancy core, ranked within the groups, drawn as mieco draws it", {

  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))

  step   <- Filter(function (s) s$name == "occupancy", page_schema_of(op, "core")$steps)[[1]]
  params <- stats::setNames(step$params, vapply(step$params, `[[`, "", "name"))
  expect_true(step$optional)
  expect_identical(names(params), c("groups", "max_rank", "rule", "increase"))
  expect_identical(params$groups$default, "Body Site")

  # The features ranked by their occupancy within the groups, the core the
  # top ones up to the last 2% increase of the dissimilarity: the figure of
  # occupancy against abundance, and the curve a tab away.
  body <- page_run(op, "core", list(steps = list(occupancy = list()), plot = list(step = "occupancy")))
  expect_identical(body$plot, list(step = "occupancy", type = "occurrence"))
  expect_identical(vapply(body$plots, `[[`, "", "step"), c("core", "occupancy"))
  expect_identical(unlist(body$plots[[2]]$types), c("occurrence", "curve"))
  expect_page_result(op, "core", body, c("core", "occupancy", "occupancy"), refs = 3,
    words = c("Core features were prioritized by their occupancy within and across groups"),
    calls = c("<- core_occupancy(genera, groups = \"Body Site\", data = biom)", "plot_occurrence(occupancy)"))
  titles <- vapply(body$tables, `[[`, "", "title")
  expect_identical(titles[2:3], paste0("Abundance-Occupancy Core: ", c("features", "curve")))
  expect_true(all(c("feature", "occupancy", "index", "rank", "core") %in% unlist(body$tables[[2]]$columns)))

  # Without groups, by occupancy alone; the elbow of the curve, drawn.
  body <- page_run(op, "core", list(steps = list(occupancy = list(groups = NA, rule = "elbow")), plot = list(step = "occupancy", type = "curve")))
  expect_identical(body$plot, list(step = "occupancy", type = "curve"))
  expect_match(body$code, "<- core_occupancy(genera, rule = \"elbow\", data = biom)", fixed = TRUE)
  expect_match(body$code, "plot_curve(occupancy)", fixed = TRUE)
  expect_false("index" %in% unlist(body$tables[[2]]$columns))
})
