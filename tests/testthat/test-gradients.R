# Colour gradients (mieco's `from = "gradients"`): a heat map's colours are
# chosen by a gradient's name, from mieco's list, not by the groups'
# colours; the R code says the gradient that ran.

test_that("a heat map's colours are mieco's gradients, by name, with their colours for the browser's strips", {

  summary <- withCallingHandlers(biom_summary(rbiom::hmp50), warning = function (w) invokeRestart("muffleWarning"))
  state   <- utils::modifyList(state_effective(list(), summary$detected), list(roles = list(group = "Body Site")), keep.null = TRUE)
  schema  <- page_schema("heat-map", summary, state)
  # The heat map is a drawing step: its colours are the step's.
  params  <- c(unlist(lapply(schema$plots, function (p) p$params), recursive = FALSE),
               unlist(lapply(schema$steps, function (s) s$params), recursive = FALSE))
  colors  <- Find(function (p) identical(p$name, "col"), params)
  skip_if(is.null(colors) || !identical(colors$from, "gradients"), "this mieco has no colour gradients")

  expect_identical(colors$type, "choice")
  expect_null(colors$default)
  ids <- vapply(colors$choices, `[[`, "", "id")
  expect_true(all(c("viridis", "roma") %in% ids))
  roma <- colors$choices[[match("roma", ids)]]
  expect_identical(roma$kind, "diverging")
  expect_true(all(grepl("^#[0-9A-Fa-f]{6}$", unlist(roma$colors))))
  expect_setequal(unique(vapply(colors$choices, `[[`, "", "kind")), c("sequential", "diverging"))
})


test_that("a heat map drawn in a gradient chosen by name: the code says it, and the groups' colours are not sent", {

  op <- local_open_project()
  resp <- op$post("/api/project/state", list(state = list(confirmed = TRUE, roles = list(group = list("Body Site")))))
  expect_identical(resp$status, 200L)

  first <- page_run(op, "heat-map")
  plot  <- first$plot
  skip_if(is.null(plot), "the heat map did not run")
  # A drawing step: the plot's arguments are the step's own.
  body  <- page_run(op, "heat-map", list(steps = stats::setNames(list(list(col = "roma")), plot$step)))
  expect_match(body$code, 'col = "roma"', fixed = TRUE)
  expect_no_match(body$code, 'colors = ', fixed = TRUE)
  expect_false(identical(body$image_url, first$image_url))

  # A plot whose `col` is a gradient takes no groups' colours.
  kind <- list(args = list(list(name = "col", type = "choice", from = "gradients")))
  local_mocked_bindings(mieco_entry = function (fn) list(kinds = list(k = kind)))
  out <- with_group_colors(list(fn = "plot_x", kind = "k", args = list(groups = "Body Site")), data.frame(`Body Site` = "a", check.names = FALSE), list(), list())
  expect_null(out$args$col)
})
