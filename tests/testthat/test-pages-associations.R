# The pages of the area "Associations": Network, Pairs and Network
# properties, on the demo project hmp50.

test_that("the association method is the step's selector, recommended methods first", {

  op     <- local_open_project()
  schema <- response_json(op$post("/api/page/schema", list(page = "network")))$page
  assoc  <- Filter(function (s) s$name == "assoc", schema$steps)[[1]]
  expect_identical(assoc$selector, "method")
  method <- Filter(function (p) p$name == "method", assoc$params)[[1]]
  expect_identical(method$default, "sparcc")
  tiers <- vapply(method$choices, `[[`, "", "tier")
  expect_identical(tiers, tiers[order(match(tiers, choice_tiers))])
  expect_true(all(vapply(method$choices, function (ch) nzchar(ch$use_when), logical(1))))
  expect_identical(assoc$title, "Associations")
})


test_that("a method that gives dissimilarities is shown, disabled, on every page of the area", {

  # The network, the pairs and cohesion read the associations on a
  # correlation scale; the variance of log ratios and phi_s give none.
  op <- local_open_project()
  for (page in c("network", "pairs", "network-properties")) {
    schema  <- response_json(op$post("/api/page/schema", list(page = page)))$page
    assoc   <- Filter(function (s) s$name == "assoc", schema$steps)[[1]]
    choices <- Filter(function (p) p$name == "method", assoc$params)[[1]]$choices
    names(choices) <- vapply(choices, `[[`, "", "id")
    for (id in c("vlr", "phi_s")) {
      expect_identical(choices[[id]]$kind, "dissimilarity")
      expect_match(choices[[id]]$disabled, "not an association on a correlation scale", info = paste(page, id))
    }
    expect_null(choices[["rho_p"]]$disabled)
    expect_null(choices[["sparcc"]]$disabled)
  }

  # Asked for, it is refused before a worker is used.
  resp <- op$post("/api/page/run", list(page = "network", request = list(steps = list(assoc = list(method = "vlr")))))
  expect_identical(resp$status, 400L)
  expect_match(response_json(resp)$error$message, "cannot be used", fixed = TRUE)
})


test_that("Network draws the network of the associations, and tables its features", {

  op   <- local_open_project()
  body <- expect_page_works(op, "network")
  expect_identical(body$plot$type, "network")
  expect_identical(body$tables[[1]]$columns[[1]], "feature")
  expect_match(body$code, "assoc    <- sparcc(counts)", fixed = TRUE)
  # The threshold mieco chose is written, as it ran.
  expect_match(body$code, "net      <- assoc_network(assoc", fixed = TRUE)
  expect_match(body$methods$text, "SparCC")

  # Another method, with an argument of its own.
  body <- expect_page_works(op, "network", list(steps = list(assoc = list(method = "rho_p"), net = list(threshold = 0.5))), plots = FALSE)
  expect_match(body$code, "rho_p(counts", fixed = TRUE)
})


test_that("Pairs tables the pairs that pass, draws the strongest, and the associations a tab away", {

  op   <- local_open_project()
  r5_set_state(op, list(confirmed = TRUE, preparation = list(rank = "Genus", depth = list(route = "rarefy", depth = 1000))))
  body <- expect_page_works(op, "pairs", list(steps = list(pairs = list(threshold = 0.4))))
  expect_identical(body$plot$step, "pairs")
  expect_identical(body$plot$type, "dotchart")
  expect_identical(vapply(body$plots, `[[`, "", "step"), c("pairs", "assoc"))
  expect_length(body$tables, 1L)
  expect_identical(unlist(body$tables[[1]]$columns), c("from", "to", "association"))
  expect_match(body$code, "pairs    <- assoc_pairs(assoc, threshold = 0.4)", fixed = TRUE)
  expect_match(body$code, "plot_dotchart(pairs", fixed = TRUE)

  # The dot chart's own control: how many pairs it draws.
  body <- expect_page_works(op, "pairs", list(steps = list(pairs = list(threshold = 0.4)),
    plot = list(step = "pairs", type = "dotchart", args = list(n_pairs = 10))), plots = FALSE)
  expect_match(body$code, "plot_dotchart(pairs, n_pairs = 10)", fixed = TRUE)

  # The heat map of the associations.
  body <- expect_page_works(op, "pairs", list(steps = list(pairs = list(threshold = 0.4)),
    plot = list(step = "assoc", type = "heatmap")), plots = FALSE)
  expect_identical(body$plot$type, "heatmap")
})


test_that("Network properties: robustness, and optionally vulnerability and cohesion", {

  op   <- local_open_project()
  r5_set_state(op, list(confirmed = TRUE, preparation = list(rank = "Genus", depth = list(route = "rarefy", depth = 1000))))
  body <- expect_page_works(op, "network-properties", list(
    steps = list(robust = list(n_draws = 20), vuln = list(), cohesion = list(n_draws = 20))))
  expect_identical(vapply(body$plots, `[[`, "", "step"), c("robust", "vuln", "cohesion"))
  expect_length(body$tables, 3L)

  # Each step that takes more than one input names the one it does not
  # continue from.
  expect_match(body$code, "robust   <- assoc_network_robustness(net,", fixed = TRUE)
  expect_match(body$code, "counts = counts", fixed = TRUE)
  expect_match(body$code, "cohesion <- assoc_cohesion(counts,", fixed = TRUE)
  expect_match(body$code, "x = assoc", fixed = TRUE)
})
