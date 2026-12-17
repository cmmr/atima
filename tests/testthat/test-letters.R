# Letters over the boxes of an alpha diversity test (mieco's
# pairwise_letters(), drawn by plot_box(letters = TRUE)): boxes that share
# no letter differ. They come from the test's pairwise comparisons, which
# the page turns on with them (`pairsFor()` in js/pages/analysis.js).

test_that("letters over the boxes come from the pairwise comparisons, which the page turns on with them", {

  op  <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  run <- function (test, ...) {
    r <- op$post("/api/page/run", list(page = "alpha", request = list(
      steps = list(test = c(list(test = test), list(...))), plot = list(step = "test", type = "box", args = list(letters = TRUE)))))
    list(status = r$status, json = response_json(r))
  }

  # The control is among the figure's first, not under More options.
  schema <- response_json(op$post("/api/page/schema", list(page = "alpha")))$page
  box    <- Find(function (p) p$step == "test" && p$type == "box", schema$plots)
  ctl    <- Find(function (p) p$name == "letters", box$params)
  expect_identical(ctl$tier, "main")
  expect_false(ctl$default)

  # With the pairs: drawn, in the code; for each test that has them.
  for (test in c("alpha_kruskal", "alpha_lm")) {
    got <- run(test, pairwise = TRUE)
    expect_identical(got$status, 200L, info = test)
    expect_length(got$json$needs, 0L)
    expect_match(got$json$code, "plot_box(test, letters = TRUE)", fixed = TRUE, info = test)
    expect_match(got$json$code, "pairwise = TRUE", fixed = TRUE, info = test)
  }

  # Without them (a tool's request), mieco says what to do.
  bare <- run("alpha_kruskal")
  expect_match(bare$json$needs[[1]]$message, "pairwise", fixed = TRUE)

  # The page asks for them with the letters.
  page <- paste(readLines(system.file("www", "js", "pages", "analysis.js", package = "atima"), warn = FALSE), collapse = "\n")
  expect_match(page, "if (name === 'letters' && value === true) pairsFor(key);", fixed = TRUE)
  expect_match(page, "st = { ...st, values: { ...st.values, [step]: { ...values, pairwise: true } } };", fixed = TRUE)
})
