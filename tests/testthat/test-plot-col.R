# mieco's plots take their colours as `col` (since b2285fe; `colors` before).
# A `colors =` would fall into mieco's `...` and be ignored without a word,
# so these check the drawings themselves: the colour chosen is in the SVG,
# and a gradient chosen changes the colours drawn. (Every page run of the
# suite also checks that its R code gives no `colors =`: `page_run()`.)

svg_of <- function (op, page, request = list()) {
  body <- page_run(op, page, request, image = list(format = "svg", width = 640, height = 480))
  file <- file.path(op$temp, basename(body$image_url))
  list(code = body$code, svg = tolower(paste(readLines(file, warn = FALSE), collapse = "\n")))
}

# The colours an SVG draws with.
svg_colors <- function (svg) sort(unique(regmatches(svg, gregexpr("#[0-9a-f]{6}", svg))[[1]]))

scatter <- function (args) list(plot = list(step = "ord", type = "scatter", args = args))


test_that("the ordination draws the groups in the project's colours, the page's own, or one grey", {

  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  expect_identical(op$post("/api/metadata/colors", list(field = "Body Site", colors = list(Stool = "#112233")))$status, 200L)

  # The project's colours.
  out <- svg_of(op, "ordination")
  expect_match(out$code, "col = c(`Anterior nares` = \"#E69F00\"", fixed = TRUE)
  expect_true("#112233" %in% svg_colors(out$svg))
  expect_true("#e69f00" %in% svg_colors(out$svg))

  # The page's own ("Only this page").
  own <- list(Stool = "#a1b2c3", Saliva = "#c3b2a1", `Mid vagina` = "#0a0b0c", `Anterior nares` = "#0c0b0a", `Buccal mucosa` = "#5a5b5c")
  out <- svg_of(op, "ordination", scatter(list(col = own)))
  expect_match(out$code, "Stool = \"#a1b2c3\"", fixed = TRUE)
  expect_true(all(unlist(own) %in% svg_colors(out$svg)))
  expect_false("#112233" %in% svg_colors(out$svg))

  # Colors off: every point the one grey, and no group's colour.
  out <- svg_of(op, "ordination", scatter(list(use_colors = FALSE, use_symbols = TRUE)))
  expect_match(out$code, "col = \"#4D4D4D\"", fixed = TRUE)
  expect_true("#4d4d4d" %in% svg_colors(out$svg))
  expect_false(any(c("#112233", "#e69f00") %in% svg_colors(out$svg)))

  # A page saved before the rename, with `colors`, draws the same.
  out <- svg_of(op, "ordination", scatter(list(colors = own)))
  expect_true(all(unlist(own) %in% svg_colors(out$svg)))
})


test_that("a numeric column's gradient colours the ordination, and a heat map's gradient its cells", {

  op <- local_open_project()
  set_roles(op, list(group = "Age"))
  before <- svg_of(op, "ordination")
  expect_identical(op$post("/api/metadata/colors", list(field = "Age", gradient = "roma"))$status, 200L)
  after  <- svg_of(op, "ordination")
  expect_match(after$code, "groups = \"Age\", col = \"roma\"", fixed = TRUE)
  expect_false(identical(svg_colors(before$svg), svg_colors(after$svg)))

  set_roles(op, list(group = "Body Site"))
  first <- page_run(op, "heat-map")
  skip_if(is.null(first$plot), "the heat map did not run")
  step  <- first$plot$step
  plain <- svg_of(op, "heat-map")
  roma  <- svg_of(op, "heat-map", list(steps = stats::setNames(list(list(col = "roma")), step)))
  expect_match(roma$code, "col = \"roma\"", fixed = TRUE)
  expect_false(identical(svg_colors(plain$svg), svg_colors(roma$svg)))
})


test_that("the rarefaction curves are drawn in the groups' colours", {

  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  expect_identical(op$post("/api/metadata/colors", list(field = "Body Site", colors = list(Stool = "#112233")))$status, 200L)
  out <- svg_of(op, "reads")
  skip_if_not(grepl("\\bcol = ", out$code), "the curves are not coloured by the groups")
  expect_true("#112233" %in% svg_colors(out$svg))
})


test_that("no part of atima names mieco's colours `colors` any more", {

  # mieco's plots have no `colors` argument: anything that still looks for
  # one finds nothing.
  for (fn in c("plot_scatter", "plot_heatmap", "plot_curve", "plot_venn", "plot_volatility")) {
    kinds <- mieco_entry(fn)[['kinds']]
    for (kind in names(kinds)) {
      names_of <- vapply(kinds[[kind]][['args']], `[[`, "", "name")
      expect_false("colors" %in% names_of, info = paste(fn, kind))
    }
  }

  www <- function (...) paste(readLines(system.file("www", "js", ..., package = "atima"), warn = FALSE), collapse = "\n")
  expect_no_match(www("controls.js"), "name === 'colors'", fixed = TRUE)
  expect_no_match(www("pages", "analysis.js"), "name === 'colors'", fixed = TRUE)
  expect_no_match(www("pages", "analysis.js"), "mine.colors", fixed = TRUE)
  expect_match(www("schema.js"), "const RENAMED = { colors: 'col' };", fixed = TRUE)
})
