# Venn diagrams with areas in proportion to their values (mieco's
# `plot_venn(layout = "proportional")`): offered on every page that draws one
# as any argument of a plot is, with a table of how close the areas are.

venn_plots <- function (page) {
  def <- page_def(page)
  Filter(function (p) p$type == "venn", if (!is.null(def$chain)) plot_schemas(def, wired_defaults(def$wired, list())))
}
named_params <- function (p) stats::setNames(p$params, vapply(p$params, `[[`, "", "name"))
areas_of     <- function (body) Filter(function (t) t$title == "Areas of the regions", body$tables)


test_that("every page with a Venn diagram offers its layout, shapes and fit, in atima's words", {

  has <- Filter(function (id) length(venn_plots(id)) > 0, built_pages())
  expect_setequal(has, c("shared", "explains"))

  for (id in has) {
    p <- named_params(venn_plots(id)[[1]])
    expect_identical(p$layout[c("label", "tier", "default")], list(label = "Region sizes", tier = "main", default = "fixed"), info = id)
    expect_identical(p$layout$word_labels, list(fixed = "equal", proportional = "in proportion"), info = id)
    expect_identical(p$shape[c("label", "tier")], list(label = "Shapes", tier = "main"), info = id)
    expect_lt(p$layout$order, p$shape$order)
    expect_identical(p$loss[c("label", "tier")], list(label = "Fit by", tier = "more"), info = id)
    # Every choice of mieco's has a name, and when it has an effect is mieco's to say.
    for (arg in c("layout", "shape", "loss")) expect_setequal(names(p[[arg]]$word_labels), unlist(p[[arg]]$choices))
    for (arg in c("shape", "loss")) expect_identical(p[[arg]]$when, list(list(param = "layout", is = "proportional")), info = id)
    # What only the UpSet plot draws is not offered here.
    expect_false(any(c("n_intersections", "order_by") %in% names(p)), info = id)
  }
  upset <- Filter(function (p) p$type == "upset", plot_schemas(page_def("shared"), wired_defaults(page_def("shared")$wired, list())))[[1]]
  expect_true(all(c("n_intersections", "order_by") %in% names(named_params(upset))))
  # mieco writes its messages with the same words.
  expect_identical(mieco_labels("plot_venn", params = mieco_entry("plot_venn")$kinds$varpart$args)$shape,
                   list(label = "Shapes", choices = c(circle = "circles", ellipse = "ellipses")))
})


test_that("the description follows the layout, and what the areas are of", {

  testthat::skip_if_not_installed("V8")
  js  <- V8::v8()
  src <- paste(readLines(system.file("www", "js", "plot-about.js", package = "atima"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  js$eval(gsub("(^|\n)export ", "\\1", src))
  say <- function (page, key, ...) {
    js$assign("now", utils::modifyList(list(layout = "fixed", weighted = FALSE), list(...)))
    js$get(sprintf("fillDescription(%s, () => null, n => now[n])", jsonlite::toJSON(plot_descriptions[[page]][[key]], auto_unbox = TRUE)))
  }

  fixed <- say("shared", "shared/venn")
  expect_match(fixed, "The regions are not drawn to scale: read the numbers, not the areas.", fixed = TRUE)
  expect_no_match(fixed, "in proportion")
  areas <- say("shared", "shared/venn", layout = "proportional")
  expect_match(areas, "The areas are in proportion to the numbers of features, as nearly as the shapes can: the caption", fixed = TRUE)
  expect_no_match(areas, "not drawn to scale|abundance")
  weighted <- say("shared", "shared/venn", layout = "proportional", weighted = TRUE)
  expect_match(weighted, "The areas are in proportion to the features' abundance, not to their number, as nearly as", fixed = TRUE)

  # A negative fraction has no area.
  expect_match(say("explains", "parts/venn"), "can be slightly negative, and the areas are not drawn to scale.", fixed = TRUE)
  parts <- say("explains", "parts/venn", layout = "proportional")
  expect_match(parts, "can be slightly negative: an area cannot, so they count as 0, and the caption names those not drawn.", fixed = TRUE)
  expect_no_match(parts, "not drawn to scale")
  for (text in c(fixed, areas, weighted, parts)) expect_no_match(text, "[][{}?]|  ")

  # The conditions by themselves.
  fill <- function (text) js$get(sprintf("fillDescription('%s', () => null, n => ({ a: 'x', b: true })[n])", text))
  expect_identical(fill("One[a=x? two][a!=x? three][a=x&b=true? four][a=x&b!=true? five][c=1? six][c!=1? seven]."), "One two four seven.")
  expect_identical(js$get("fillDescription('One[a=x? two].', () => null)"), "One.")
})


test_that("Shared features in proportion: the figure, its table, the code, and the visit's cache", {

  op <- local_open_project()
  page_check_state(op, roles = list(group = list("Body Site")), preparation = list(rank = "Genus"))
  plot <- function (...) list(plot = list(type = "venn", args = list(...)))

  body <- page_check(op, "shared", plot(layout = "proportional", shape = "ellipse"),
    code = "plot_venn(shared, layout = \"proportional\", shape = \"ellipse\")")
  expect_identical(body$plot$type, "venn")
  areas <- areas_of(body)[[1]]
  expect_identical(unlist(areas$columns), c("region", "size", "area", "residual", "region_error", "drawn"))
  # What the figure's own call returns, rounded.
  fit  <- page_check_eval(op, body$code)$.value
  rows <- areas$rows
  expect_identical(vapply(rows, `[[`, "", 1), fit$region)
  expect_equal(vapply(rows, function (r) as.numeric(r[[3]]), 0), signif(fit$area, 4), tolerance = 1e-6)
  expect_true(all(abs(vapply(rows, function (r) as.numeric(r[[4]]), 0) - fit$residual) < 0.01 * sum(fit$area)))
  # A figure taken from the cache has it too; the fixed one, and another plot, none.
  expect_identical(page_check_run(op, "shared", plot(layout = "proportional", shape = "ellipse"), image = list(format = "png", width = 640, height = 480))$tables, body$tables)
  expect_length(areas_of(page_check_run(op, "shared", plot())), 0L)
  expect_length(areas_of(page_check_run(op, "shared")), 0L)

  # The shapes have no effect while the regions are equal, as mieco says.
  said <- response_json(op$post("/api/page/resolve", list(page = "shared", request = plot())))$plot$params
  expect_false(said$shape$active || said$loss$active)
  expect_true(response_json(op$post("/api/page/resolve", list(page = "shared", request = plot(layout = "proportional"))))$plot$params$loss$active)

  # By abundance, with another fit.
  body <- page_check_run(op, "shared", plot(layout = "proportional", weighted = TRUE, loss = "stress"))
  expect_match(body$code, "weighted = TRUE", fixed = TRUE)
  expect_match(body$code, "loss = \"stress\"", fixed = TRUE)
  expect_equal(sum(vapply(areas_of(body)[[1]]$rows, function (r) as.numeric(r[[2]]), 0)), 1, tolerance = 1e-3)
})


test_that("the partitionings in proportion: a negative fraction has no area, and keeps its value in the table", {

  op  <- local_open_project()
  run <- function (method, ...) page_run(op, "explains", list(
    steps = list(select = FALSE, parts = list(method = method, sets = list(Site = "Body Site", Host = list("Sex", "Age"), BMI = "BMI"))),
    plot  = list(step = "parts", type = "venn", args = list(layout = "proportional", ...)) ))

  for (method in c("varpart", "varpart_hierarchical")) {
    body <- run(method, shape = "ellipse")
    expect_null(body$needs)
    expect_match(body$code, "plot_venn(parts, layout = \"proportional\", shape = \"ellipse\")", fixed = TRUE)
    areas <- areas_of(body)[[1]]
    expect_identical(areas$step, "parts")
    # (The table of the step itself stays first.)
    expect_identical(Filter(function (t) t$step == "parts", body$tables)[[1]]$title == areas$title, FALSE)
    size  <- vapply(areas$rows, function (r) as.numeric(r[[2]]), 0)
    area  <- vapply(areas$rows, function (r) as.numeric(r[[3]]), 0)
    expect_true(any(size < 0))
    expect_true(all(area >= 0))
  }
})


test_that("the table of a figure is its own, rounded, and a plot's input is none", {

  x   <- mieco::shared_features(rbiom::hmp50, "Sex", data = rbiom::hmp50)
  one <- function (value, fn = "plot_venn") figure_frame(list(fn = fn), value)
  expect_null(one(x))              # the fixed layout returns the result
  expect_null(one(NULL))
  expect_null(one(data.frame(area = 1), "plot_bar"))
  df <- one(data.frame(region = c("a", "b"), size = c(1000, 7.1e-5), area = c(1000.00001, 7.12345e-5), residual = c(-1e-5, 2e-9), region_error = c(1e-9, 0.12345678), drawn = TRUE))$df
  expect_identical(df$area, c(1000, 7.123e-5))
  expect_identical(df$residual, c(0, 0))
  expect_identical(df$region_error, c(0, 0.1235))
})


test_that("the Report keeps the layout, and its script draws it again", {

  op   <- local_r5_project(roles = list(group = list("Body Site")))
  req  <- list(steps = list(shared = list(groups = "Sex")), plot = list(step = "shared", type = "venn", args = list(layout = "proportional", shape = "ellipse")))
  expect_identical(op$post("/api/report/keep", list(page = "shared", request = req, image = list(width = 600, height = 500)))$status, 200L)
  z     <- response_json(op$post("/api/report/download", list(format = "zip")))
  dir   <- withr::local_tempdir()
  zip::unzip(file.path(op$temp, basename(z$download_url)), exdir = dir)
  expect_match(paste(readLines(file.path(dir, "report.R")), collapse = "\n"), "plot_venn(shared, layout = \"proportional\", shape = \"ellipse\")", fixed = TRUE)
  expect_true(any(grepl("areas-of-the-regions", list.files(file.path(dir, "tables")), ignore.case = TRUE)))
})


test_that("an app is offered the layout and gets the table", {

  mcp  <- local_mcp()
  page <- mcp$call("describe_page", list(project = "hmp50", page = "shared"))$structuredContent$page
  venn <- named_params(Filter(function (p) p$type == "venn", page$plots)[[1]])
  expect_identical(unlist(venn$layout$choices), c("fixed", "proportional"))
  expect_identical(venn$shape$when[[1]], list(param = "layout", is = "proportional"))
  out  <- mcp$call("run_page", list(project = "hmp50", page = "shared",
    request = list(steps = list(shared = list(groups = "Sex")), plot = list(type = "venn", args = list(layout = "proportional")))))$structuredContent
  expect_match(out$code, "layout = \"proportional\"", fixed = TRUE)
  expect_length(areas_of(out)[[1]]$rows, 3L)
  # A value it does not have is the default, as of any choice (`unoffered()`).
  odd <- mcp$call("run_page", list(project = "hmp50", page = "shared",
    request = list(steps = list(shared = list(groups = "Sex")), plot = list(type = "venn", args = list(layout = "square")))))$structuredContent
  expect_no_match(odd$code, "layout")
})


test_that("what a figure can pick among is listed from the result, wherever mieco says it is", {

  biom <- rbiom::rarefy(rbiom::hmp50, depth = 1183)
  # The groups of a neutral model; its levels, by their place in the table of a split.
  x <- mieco::neutral_model(biom, "Body Site", data = biom)
  expect_setequal(result_choices(x, "neutral")$group, levels(biom$metadata$`Body Site`))
  expect_null(result_choices(mieco::neutral_model(biom), "neutral")$group)
  s <- mieco::neutral_model(biom, split = "Sex", data = biom)
  expect_identical(result_choices(s, "neutral")$panels, c("Female", "Male"))
  expect_null(result_choices(x, "neutral")$panels)
  # The columns of the table but some (`choices_not`).
  b <- mieco::niche_breadth(biom, groups = "Body Site", data = biom)
  expect_identical(result_choices(b, "breadth")$index, setdiff(names(as.data.frame(b)), c("group", "feature", "total")))
  # Features of the result; of very many, the browser offers its own list.
  d <- mieco::da_wilcoxon(biom, "Sex", data = biom)
  expect_setequal(result_choices(d, "rank")$numerator, unique(as.data.frame(d)$feature))
  local_mocked_bindings(choices_most = 10L)
  expect_null(result_choices(d, "rank")$numerator)

  # Nothing chosen, without the word an R caller gives for it.
  expect_identical(null_words("Default: `NULL`, all of them."), "All of them.")
  expect_identical(null_words("`NULL` (the default) is `~ groups`."), "`~ groups`.")
  expect_identical(null_words("`NULL` (the default): the first level."), "The first level.")
  expect_identical(null_words("Default `NULL`, for none."), "None.")
  expect_identical(null_words("The first group."), "The first group.")
  expect_identical(null_words("Default: `NULL` (all)."), "Default: `NULL` (all).")
})
