# A plot's colors (mieco's `col`, `colors` from 2025 to b2285fe): the
# project's group colors, set on the Sample metadata page or from a plot's
# Colors control, color every figure colored by that field; a page can have
# its own; a stored `colors` is read as `col`; the default palette is
# mieco's.

test_that("the default palette is mieco's: Okabe-Ito, then Dark 3 for nine groups or more", {
  expect_identical(default_group_colors(3), c("#E69F00", "#56B4E9", "#009E73"))
  expect_identical(default_group_colors(8)[8], "#000000")
  expect_identical(default_group_colors(9), grDevices::hcl.colors(9, "Dark 3"))

  # A group's own color, the others the palette's at their place.
  values <- factor(c("a", "b", "c", "a"))
  expect_null(plot_group_colors(list(), "Site", values))
  expect_identical(plot_group_colors(list(Site = c(b = "#123456")), "Site", values), c(a = "#E69F00", b = "#123456", c = "#009E73"))
})


test_that("a stored or bookmarked `colors` is read as `col`", {
  expect_identical(renamed_args(list(colors = "red", groups = "x"), c("col", "groups")), list(groups = "x", col = "red"))
  expect_identical(renamed_args(list(colors = "red"), c("colors")), list(colors = "red"))
  expect_identical(renamed_args(list(colors = "red", col = "blue"), c("col")), list(col = "blue"))

  summary <- biom_summary(withCallingHandlers(rbiom::hmp50, warning = function (w) invokeRestart("muffleWarning")))
  state   <- utils::modifyList(state_effective(list(), summary$detected), list(roles = list(group = "Body Site")), keep.null = TRUE)
  r <- check_page_request("ordination", list(plot = list(step = "ord", type = "scatter", args = list(colors = list("red", "blue", "green", "black", "grey")))), summary, state)
  expect_identical(r$plot$args$col, c("red", "blue", "green", "black", "grey"))
  expect_null(r$plot$args$colors)
  # A page's own colors, a color by group, reach mieco as a named vector.
  r <- check_page_request("ordination", list(plot = list(step = "ord", type = "scatter", args = list(col = list(Stool = "#000000", Saliva = "#ffffff")))), summary, state)
  expect_identical(r$plot$args$col, c(Stool = "#000000", Saliva = "#ffffff"))

  js <- V8::v8()
  js$eval(gsub("(^|\n)export ", "\\1", paste(readLines(system.file("www", "js", "schema.js", package = "atima"), warn = FALSE), collapse = "\n")))
  expect_identical(js$get("JSON.stringify(renamedArgs({ colors: ['red'], legend: 'x' }, [{ name: 'col' }, { name: 'legend' }]))"), '{"col":["red"],"legend":"x"}')
  expect_identical(js$get("JSON.stringify(renamedArgs({ colors: ['red'] }, [{ name: 'colors' }]))"), '{"colors":["red"]}')
})


test_that("the project's group colors color a plot colored by that field, and the plot's Colors control edits them", {

  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  expect_identical(op$post("/api/metadata/colors", list(field = "Body Site", colors = list(Stool = "#112233")))$status, 200L)
  body <- response_json(op$post("/api/page/run", list(page = "ordination", request = list())))
  expect_match(body$code, "col = c(`Anterior nares` = \"#E69F00\"", fixed = TRUE)
  expect_match(body$code, "Stool = \"#112233\"", fixed = TRUE)
  # The page's own colors win over the project's.
  body <- response_json(op$post("/api/page/run", list(page = "ordination", request = list(
    plot = list(step = "ord", type = "scatter", args = list(col = list(Stool = "#000000", Saliva = "#ffffff", `Mid vagina` = "#888888",
      `Anterior nares` = "#111111", `Buccal mucosa` = "#222222")))))))
  expect_match(body$code, "Stool = \"#000000\"", fixed = TRUE)

  # The browser: the metadata table, the palette button by a column's
  # control and the plot's Colors control open one dialog, which offers
  # "Only this page" from a plot.
  www <- function (...) paste(readLines(system.file("www", "js", ..., package = "atima"), warn = FALSE), collapse = "\n")
  expect_match(www("pages", "datatable.js"), "onclick: e => { e.stopPropagation(); editPalette(f); } }, icon('palette')));", fixed = TRUE)
  expect_match(www("pages", "analysis.js"), "edit: page => editPalette(f, { allowPage: true, page })", fixed = TRUE)
  # A plot's colors by group are the palette button's: no control of their own.
  expect_match(www("controls.js"), "if (p.name === 'col' && env.groupColors) return null;", fixed = TRUE)
  expect_no_match(www("controls.js"), "colorsButton", fixed = TRUE)
  expect_match(www("palette.js"), "...(allowPage ? [{ label: 'Only this page', value: 'page' }] : []),", fixed = TRUE)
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


test_that("a numeric column's gradient is the project's, and colors a scatter plot colored by it", {

  op <- local_open_project()
  set_roles(op, list(group = "Age"))
  ids <- vapply(gradient_choices(), function (g) g$id, "")
  expect_true(all(c("viridis", "roma") %in% ids))
  expect_true(length(discrete_palettes()) >= 10)
  expect_identical(discrete_palettes()[[1]]$colors[1:2], c("#000000", "#E69F00"))

  r <- op$post("/api/metadata/colors", list(field = "Age", gradient = "roma"))
  expect_identical(r$status, 200L)
  age <- Find(function (f) f$name == "Age", response_json(r)$BIOM$fields)
  expect_identical(age$gradient, "roma")
  body <- response_json(op$post("/api/page/run", list(page = "ordination", request = list())))
  expect_match(body$code, "groups = \"Age\", col = \"roma\"", fixed = TRUE)

  # Not a gradient of mieco's, nor one for a categorical column.
  expect_match(response_json(op$post("/api/metadata/colors", list(field = "Age", gradient = "nope")))$error$message, "no gradient called 'nope'", fixed = TRUE)
  expect_match(response_json(op$post("/api/metadata/colors", list(field = "Sex", gradient = "roma")))$error$message, "is categorical", fixed = TRUE)

  # "" takes it away.
  age <- Find(function (f) f$name == "Age", response_json(op$post("/api/metadata/colors", list(field = "Age", gradient = "")))$BIOM$fields)
  expect_null(age$gradient)

  # Kept beside the colors, which a bad gradient does not spoil.
  expect_identical(check_field_gradients(list(Age = "roma", BMI = 3, X = "Bad Name")), c(Age = "roma"))
  expect_identical(field_gradient(list(.gradients = c(Age = "roma")), "Age"), "roma")
  expect_null(field_gradient(list(), "Age"))
})


test_that("the palette dialog marks groups of one color, and a short palette starts again", {
  js <- V8::v8()
  js$eval(gsub("(^|\n)export ", "\\1", paste(readLines(system.file("www", "js", "group-colors.js", package = "atima"), warn = FALSE), collapse = "\n")))
  expect_identical(js$get("sharedColors(['#112233', '#445566', '#112233ff'])"), c(TRUE, FALSE, TRUE))
  expect_identical(js$get("paletteFor(['#000000', '#ffffff'], 3)"), c("#000000", "#ffffff", "#000000"))

  www <- function (...) paste(readLines(system.file("www", "js", ..., package = "atima"), warn = FALSE), collapse = "\n")
  pal <- www("palette.js")
  # Moved by dragging, or with Alt+Up and Alt+Down on a row (said aloud); no arrows.
  expect_match(pal, "if (e.altKey && (e.key === 'ArrowUp' || e.key === 'ArrowDown'))", fixed = TRUE)
  expect_match(pal, "said.textContent = `${x === '' ? '(empty)' : x}: ${j + 1} of ${order.length}`;", fixed = TRUE)
  expect_no_match(pal, "palette-move", fixed = TRUE)
  # Each palette a striped strip; the dialog as wide as its content.
  expect_match(pal, "gradient: stripes(c.id === 'custom' ? order.map(l => colors[l]) : c.colors) }));", fixed = TRUE)
  expect_match(pal, "title: `Colors and order of \"${f.name}\"`, fit: true,", fixed = TRUE)
  expect_match(www("widgets.js"), "const el = h('dialog', { class: fit ? 'fit' : wide ? 'wide' : '' },", fixed = TRUE)
  expect_match(pal, "{ id: 'custom', name: 'Custom', colors: [] } ];", fixed = TRUE)
  # The button by a column's control does not open its list.
  expect_match(www("controls.js"), "onclick: e => { e.preventDefault(); e.stopPropagation(); if (has) env.palette(col); } }, icon('palette')));", fixed = TRUE)
})


test_that("a group's symbols are kept with the project, or the page's, and a plot that takes them has Colors and Symbols switches", {

  # Kept and read back; bad ones refused.
  expect_identical(check_group_symbols(list(a = 16, b = 2)), c(a = 16L, b = 2L))
  expect_error(check_group_symbols(list(a = 25)), "0 to 18")
  expect_identical(plot_group_symbols(c(b = 0L), factor(c("a", "b", "c"))), c(a = 16L, b = 0L, c = 15L))

  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  r <- op$post("/api/metadata/colors", list(field = "Body Site", symbols = list(Saliva = 0)))
  expect_identical(r$status, 200L)
  expect_identical(Find(function (f) f$name == "Body Site", response_json(r)$BIOM$fields)$symbols, list(Saliva = 0L))
  expect_identical(op$post("/api/metadata/colors", list(field = "Body Site", symbols = list(Saliva = 99)))$status, 400L)

  run <- function (args) {
    b <- response_json(op$post("/api/page/run", list(page = "ordination", request = list(plot = list(step = "ord", type = "scatter", args = args)))))
    sub("(?s)^.*\n(plot_scatter.*)$", "\\1", b$code, perl = TRUE)
  }
  # Symbols on: by group, in the column's order (mieco reads them by position), the project's where it has them.
  expect_match(run(list(use_symbols = TRUE)), "pch = c(`Anterior nares` = 16, `Buccal mucosa` = 17, `Mid vagina` = 15, Saliva = 0, Stool = 1)", fixed = TRUE)
  # The page's own.
  expect_match(run(list(use_symbols = TRUE, pch = list(Stool = 2))), "Stool = 2)", fixed = TRUE)
  # Colours off: one colour; neither: no legend; symbols off: none given.
  expect_match(run(list(use_colors = FALSE, use_symbols = TRUE)), "col = \"#4D4D4D\"", fixed = TRUE)
  expect_match(run(list(use_colors = FALSE)), "legend = FALSE", fixed = TRUE)
  expect_no_match(run(list()), "pch", fixed = TRUE)

  # The switches are the plot's where it takes `pch`; its colors and pch are hidden.
  schema <- response_json(op$post("/api/page/schema", list(page = "ordination")))$page
  ps <- schema$plots[[1]]$params
  by <- function (n) Find(function (p) p$name == n, ps)
  expect_true(by("col")$hidden)
  expect_true(by("pch")$hidden)
  expect_identical(c(by("use_colors")$default, by("use_symbols")$default), c(TRUE, FALSE))
  expect_identical(c(by("use_colors")$label, by("use_symbols")$label), c("Colors", "Symbols"))

  # The palette dialog: symbols by group, drawn.
  pal <- paste(readLines(system.file("www", "js", "palette.js", package = "atima"), warn = FALSE), collapse = "\n")
  expect_match(pal, "export const SYMBOLS = [16, 17, 15, 18, 1, 2, 0, 5, 6, 3, 4, 8];", fixed = TRUE)
  expect_match(pal, "'Symbols by group'", fixed = TRUE)
})
