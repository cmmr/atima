# The page of the area "Planning": Power, with the demo project hmp50 as
# the pilot study.

test_that("Power needs the sample groups of the pilot study", {
  op     <- local_open_project()
  set_roles(op, json_empty())
  schema <- response_json(op$post("/api/page/schema", list(page = "power")))$page
  expect_match(schema$unmet, "sample groups")
})


test_that("Power gives the power of each study size, for alpha diversity, PERMANOVA and composition", {

  op <- local_open_project()
  r5_set_state(op, list(confirmed = TRUE, roles = list(group = list("Sex")),
    preparation = list(rank = "Genus", depth = list(route = "rarefy", depth = 1000))))

  schema <- response_json(op$post("/api/page/schema", list(page = "power")))$page
  ap     <- Filter(function (s) s$name == "power", schema$steps)[[1]]
  expect_identical(ap$selector, "test")
  test   <- Filter(function (p) p$name == "test", ap$params)[[1]]
  expect_identical(test$default, "alpha_lm")
  expect_setequal(vapply(test$choices, `[[`, "", "id"), c("alpha_wilcoxon", "alpha_kruskal", "alpha_ttest", "alpha_lm"))
  expect_identical(Filter(function (p) p$name == "groups", ap$params)[[1]]$default, "Sex")

  body <- expect_page_works(op, "power")
  expect_identical(body$plot$type, "curve")
  expect_match(body$code, "power    <- alpha_power(alpha,", fixed = TRUE)

  body <- expect_page_works(op, "power", list(steps = list(
    power = list(test = "alpha_wilcoxon", n_draws = 100),
    permanova   = list(n_draws = 50, permutations = 99),
    composition = list(n_draws = 100) )))
  expect_identical(vapply(body$plots, `[[`, "", "step"), c("power", "permanova", "composition"))
  expect_match(body$code, "permanova <- permanova_power(dist,", fixed = TRUE)
  expect_match(body$code, "composition <- composition_power(counts,", fixed = TRUE)

  # The test can be left to alpha_power() ("auto", or its synonym NULL),
  # which chooses it from the groups: no method of the registry is chosen.
  expect_false(is.null(test$auto) && is.null(test$null))
  summary <- biom_summary(suppressWarnings(rbiom::hmp50))
  state   <- utils::modifyList(state_effective(list(), summary$detected), list(roles = list(group = list("Sex"))))
  for (left in list("auto", NULL)) {
    r <- check_page_request("power", list(steps = list(power = list(test = left))), summary, state)
    expect_identical(r$steps$power$fn, "alpha_power")
    expect_true(is.null(r$steps$power$args$test) || identical(r$steps$power$args$test, "auto"))
  }
})
