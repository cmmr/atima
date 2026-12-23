# The order of a column's levels, for a method that tests one
# (`R/level-order.R`): which methods ask for it, what is known of a column's
# order before anyone gives one, and what an order must be. The page it is on
# is in `test-pages-alpha.R`, the browser's control in `test-frontend.R`.

test_that("the functions that test an order are those mieco's rules say need one", {
  expect_identical(ordered_args("alpha_clme"), c("groups", "term"))
  expect_identical(ordered_args("alpha_kruskal"), character(0))
  expect_identical(ordered_args(NA), character(0))
  expect_true(tests_order("alpha_test", "alpha_clme"))
  expect_false(tests_order("alpha_test", "alpha_lm"))
  p <- level_order_control("alpha_clme")
  expect_identical(p[c("name", "type", "of", "label")], list(name = "level_order", type = "level_order", of = "groups", label = "Level order"))
  # Every method that needs one has the control, on every page.
  for (id in built_pages()) for (s in page_def(id)$chain) for (ch in step_choices(s)) {
    fn <- ch$fn
    if (!is_scalar_character(fn) || is.na(fn) || length(ordered_args(fn)) == 0) next
    expect_true("level_order" %in% names(step_params(s, fn)), info = paste(id, fn))
  }
})


test_that("the column whose order is tested is the groups, or the term of a model", {
  expect_identical(ordered_column(list(groups = "Dose", formula = "~ Age + Dose")), "Dose")
  expect_identical(ordered_column(list(term = "Dose", formula = "~ Age + Dose")), "Dose")
  expect_identical(ordered_column(list(formula = "~ `Body Site` + Age")), "Body Site")
  expect_identical(ordered_column(list(formula = list(terms = c("Dose", "Age")))), "Dose")
  expect_null(ordered_column(list()))
})


test_that("an alphabetical order is one nobody chose; numbers have theirs", {
  expect_identical(order_said(c("high", "low", "none"))$from, "sorted")
  expect_identical(order_said(c("none", "low", "high"))$from, "set")

  summary <- list(fields = list(
    list(name = ".sample", class = "categorical"),
    list(name = "Dose", class = "categorical", levels = list("none", "low", "high")),
    list(name = "Site", class = "categorical", levels = list("a", "b")),
    list(name = "Day",  class = "numeric") ))
  got <- level_orders(summary, list(Day = "categorical"))
  expect_identical(vapply(got, `[[`, "", "from"), c(Dose = "set", Site = "sorted", Day = "numeric"))

  data <- structure(list(columns = list(Dose = list(class = "categorical", levels = c("none", "low", "high")))), orders = got)
  expect_identical(step_order(NULL, list(groups = "Dose"), data), list(column = "Dose", from = "set"))
  expect_identical(step_order(list("low", "high", "none"), list(groups = "Dose"), data)$levels, c("low", "high", "none"))
  # An order means nothing for numbers, and is left out.
  expect_identical(step_order(list("7", "0"), list(groups = "Day"), data), list(column = "Day", from = "numeric"))
  expect_null(step_order(list("a"), list(), data))
})


test_that("an order names every level once", {
  expect_null(order_problem(c("b", "a"), "Site", c("a", "b"), c("a", "b")))
  # A level that no sample analysed has may be named, or not.
  expect_null(order_problem(c("b", "a"), "Site", c("a", "b", "c"), c("a", "b")))
  expect_null(order_problem(c("b", "a", "c"), "Site", c("a", "b", "c"), c("a", "b")))
  expect_match(order_problem(c("b", "a", "b"), "Site", c("a", "b")), "names 'b' twice")
  expect_match(order_problem(c("b", "a", "x"), "Site", c("a", "b")), "names 'x', which 'Site' does not have")
  expect_match(order_problem("b", "Site", c("a", "b"), c("a", "b")), "leaves out 'a'")
})
