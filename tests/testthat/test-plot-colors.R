# A plot's colors (mieco's `colors`, `col` before it): the project's group
# colors, set on the Sample metadata page or from a plot's Colors control,
# color every figure colored by that field; a page can have its own; a
# stored `col` is read as `colors`; the default palette is mieco's.

test_that("the default palette is mieco's: Okabe-Ito, then Dark 3 for nine groups or more", {
  expect_identical(default_group_colors(3), c("#E69F00", "#56B4E9", "#009E73"))
  expect_identical(default_group_colors(8)[8], "#000000")
  expect_identical(default_group_colors(9), grDevices::hcl.colors(9, "Dark 3"))

  # A group's own color, the others the palette's at their place.
  values <- factor(c("a", "b", "c", "a"))
  expect_null(plot_group_colors(list(), "Site", values))
  expect_identical(plot_group_colors(list(Site = c(b = "#123456")), "Site", values), c(a = "#E69F00", b = "#123456", c = "#009E73"))
})


test_that("a stored or bookmarked `col` is read as `colors`", {
  expect_identical(renamed_args(list(col = "red", groups = "x"), c("colors", "groups")), list(groups = "x", colors = "red"))
  expect_identical(renamed_args(list(col = "red"), c("col")), list(col = "red"))
  expect_identical(renamed_args(list(col = "red", colors = "blue"), c("colors")), list(colors = "blue"))

  summary <- biom_summary(withCallingHandlers(rbiom::hmp50, warning = function (w) invokeRestart("muffleWarning")))
  state   <- utils::modifyList(state_effective(list(), summary$detected), list(roles = list(group = "Body Site")), keep.null = TRUE)
  r <- check_page_request("ordination", list(plot = list(step = "ord", type = "scatter", args = list(col = list("red", "blue", "green", "black", "grey")))), summary, state)
  expect_identical(r$plot$args$colors, c("red", "blue", "green", "black", "grey"))
  # A page's own colors, a color by group, reach mieco as a named vector.
  r <- check_page_request("ordination", list(plot = list(step = "ord", type = "scatter", args = list(colors = list(Stool = "#000000", Saliva = "#ffffff")))), summary, state)
  expect_identical(r$plot$args$colors, c(Stool = "#000000", Saliva = "#ffffff"))

  js <- V8::v8()
  js$eval(gsub("(^|\n)export ", "\\1", paste(readLines(system.file("www", "js", "schema.js", package = "atima"), warn = FALSE), collapse = "\n")))
  expect_identical(js$get("JSON.stringify(renamedArgs({ col: ['red'], legend: 'x' }, [{ name: 'colors' }, { name: 'legend' }]))"), '{"colors":["red"],"legend":"x"}')
  expect_identical(js$get("JSON.stringify(renamedArgs({ col: ['red'] }, [{ name: 'col' }]))"), '{"col":["red"]}')
})


test_that("the project's group colors color a plot colored by that field, and the plot's Colors control edits them", {

  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  expect_identical(op$post("/api/metadata/colors", list(field = "Body Site", colors = list(Stool = "#112233")))$status, 200L)
  body <- response_json(op$post("/api/page/run", list(page = "ordination", request = list())))
  expect_match(body$code, "colors = c(`Anterior nares` = \"#E69F00\"", fixed = TRUE)
  expect_match(body$code, "Stool = \"#112233\"", fixed = TRUE)
  # The page's own colors win over the project's.
  body <- response_json(op$post("/api/page/run", list(page = "ordination", request = list(
    plot = list(step = "ord", type = "scatter", args = list(colors = list(Stool = "#000000", Saliva = "#ffffff", `Mid vagina` = "#888888",
      `Anterior nares` = "#111111", `Buccal mucosa` = "#222222")))))))
  expect_match(body$code, "Stool = \"#000000\"", fixed = TRUE)

  # The browser: the Sample metadata page and the plot's control open one
  # editor, which offers "This page only" from a plot.
  www <- function (...) paste(readLines(system.file("www", "js", ..., package = "atima"), warn = FALSE), collapse = "\n")
  expect_match(www("pages", "datatable.js"), "return editGroupColors(f);", fixed = TRUE)
  expect_match(www("pages", "analysis.js"), "edit: page => editGroupColors(f, { allowPage: true, page })", fixed = TRUE)
  expect_match(www("controls.js"), "if (p.name === 'colors' && env.groupColors) return colorsButton(env.groupColors, value, emit, id);", fixed = TRUE)
  expect_match(www("group-colors.js"), "...(allowPage ? [{ label: 'This page only', value: 'page' }] : []),", fixed = TRUE)
  expect_no_match(www("pages", "datatable.js"), "PALETTE", fixed = TRUE)
})


test_that("a plot's control with nothing to choose in the result is left out, as mieco says of the result", {
  op   <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  body <- response_json(op$post("/api/page/run", list(page = "alpha", request = list())))
  expect_false(body$plot_idle$metric$active)
  expect_match(www_text <- paste(readLines(system.file("www", "js", "pages", "analysis.js", package = "atima"), warn = FALSE), collapse = "\n"),
               "resultIdle.key === key && resultIdle.params[it.p.name]", fixed = TRUE)
})
