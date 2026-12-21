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
  expect_match(body$code, "<- sparcc(genera)", fixed = TRUE)
  # The threshold mieco chose is written, as it ran.
  expect_match(body$code, "<- assoc_network(assoc", fixed = TRUE)
  expect_match(body$methods$text, "SparCC")

  # Another method, with an argument of its own.
  body <- expect_page_works(op, "network", list(steps = list(assoc = list(method = "rho_p"), net = list(threshold = 0.5))), plots = FALSE)
  expect_match(body$code, "rho_p(genera", fixed = TRUE)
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
  expect_match(body$code, "<- assoc_pairs(assoc, threshold = 0.4)", fixed = TRUE)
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
  expect_match(body$code, "<- assoc_network_robustness(net,", fixed = TRUE)
  expect_match(body$code, "counts = genera", fixed = TRUE)
  expect_match(body$code, "<- assoc_cohesion(genera,", fixed = TRUE)
  expect_match(body$code, "x = assoc", fixed = TRUE)
})


test_that("Network: the threshold random matrix theory finds, and the scan it comes from as a step of its own", {

  op <- local_open_project()
  r5_set_state(op, list(confirmed = TRUE, preparation = list(rank = "Genus", depth = list(route = "rarefy", depth = 1000))))

  # The threshold takes a number, or "rmt", by its name beside the box.
  schema    <- page_schema_of(op, "network")
  expect_identical(vapply(schema$steps, `[[`, "", "name"), c("assoc", "net", "rmt"))
  net       <- Filter(function (s) s$name == "net", schema$steps)[[1]]
  threshold <- Filter(function (p) p$name == "threshold", net$params)[[1]]
  expect_identical(threshold$type, "number")
  expect_true("rmt" %in% unlist(threshold$choices))
  expect_identical(threshold$word_labels, list(rmt = "RMT"))
  rmt    <- Filter(function (s) s$name == "rmt", schema$steps)[[1]]
  expect_true(rmt$optional)
  expect_identical(vapply(rmt$params, `[[`, "", "name"), c("unfold", "alpha"))       # the cutoffs scanned are mieco's

  # The network at the cutoff it finds, and the scan: the tests' p-values
  # at each cutoff, and the spacings at the one chosen.
  req  <- list(steps = list(net = list(threshold = "rmt"), rmt = list()), plot = list(step = "rmt"))
  body <- expect_page_works(op, "network", req)
  expect_identical(body$plot, list(step = "rmt", type = "curve"))
  expect_identical(vapply(body$plots, `[[`, "", "step"), c("net", "rmt"))
  expect_identical(unlist(body$plots[[2]]$types), c("curve", "histogram"))
  expect_true(all(c("threshold", "p_poisson", "p_goe") %in% unlist(body$tables[[2]]$columns)))
  expect_identical(body$tables[[2]]$n_rows, 70L)
  expect_match(body$code, "<- assoc_network(assoc, threshold = \"rmt\")", fixed = TRUE)
  expect_match(body$code, "<- assoc_rmt(assoc)", fixed = TRUE)
  expect_match(body$methods$text, "random matrix theory", fixed = TRUE)
  expect_true(any(grepl("^Deng", body$methods$references)))

  # Where no cutoff passes (the few phyla, whose proportionalities never
  # leave the GOE), the network's step says so at its threshold, where the
  # figure would be...
  r5_set_state(op, list(confirmed = TRUE, preparation = list(rank = "Phylum", depth = list(route = "rarefy", depth = 1000))))
  rho   <- function (...) list(steps = list(assoc = list(method = "rho_p"), ...))
  needs <- r5_run(op, "network", rho(net = list(threshold = "rmt")))$needs
  expect_length(needs, 1L)
  expect_identical(needs[[1]][c("step", "param", "label", "box")], list(step = "net", param = "threshold", label = "Threshold", box = "Network"))
  expect_match(needs[[1]]$message, "found no cutoff", fixed = TRUE)
  # ... and the scan itself still draws, with mieco's word on why.
  body <- r5_run(op, "network", utils::modifyList(rho(rmt = list()), list(plot = list(step = "rmt", type = "histogram"))))
  expect_null(body$needs)
  expect_identical(body$plot, list(step = "rmt", type = "histogram"))
  expect_true(any(grepl("no cutoff", unlist(body$warnings), ignore.case = TRUE)))
  # A scan that tested no cutoff at all (SparCC links too few phyla) has
  # nothing to draw: what to change instead.
  needs <- r5_run(op, "network", list(steps = list(rmt = list()), plot = list(step = "rmt")))$needs
  expect_length(needs, 1L)
  expect_identical(needs[[1]][c("step", "box")], list(step = "rmt", box = "RMT threshold"))
  expect_match(needs[[1]]$message, "Use more features: a finer rank", fixed = TRUE)
})


test_that("Network properties: the network against random networks, with the small-world coefficient as a table", {

  op <- local_open_project()
  r5_set_state(op, list(confirmed = TRUE, preparation = list(rank = "Genus", depth = list(route = "rarefy", depth = 1000))))

  step   <- Filter(function (s) s$name == "random", page_schema_of(op, "network-properties")$steps)[[1]]
  params <- stats::setNames(step$params, vapply(step$params, `[[`, "", "name"))
  expect_identical(names(params), c("n_random", "model", "n_swaps", "connected", "seed"))
  expect_identical(params$connected$when, list(list(param = "model", is = "rewire")))

  req  <- list(steps = list(robust = list(n_draws = 20), random = list(n_random = 20)), plot = list(step = "random"))
  body <- expect_page_works(op, "network-properties", req)
  expect_identical(body$plot, list(step = "random", type = "null"))
  random <- Filter(function (t) t$step == "random", body$tables)
  expect_length(random, 2L)
  expect_identical(unlist(random[[1]]$columns), c("property", "observed", "random_mean", "random_sd", "z", "p_value"))
  expect_true(endsWith(random[[2]]$title, ": small-world coefficient (sigma)"))
  expect_identical(unlist(random[[2]]$columns), "sigma")
  env <- r5_eval_code(op, body$code)
  expect_equal(r5_rows(random[[2]])$sigma, attr(env$random, "sigma"), tolerance = 1e-5)
  expect_match(body$code, "<- assoc_network_random(net, n_random = 20)", fixed = TRUE)
  expect_true(any(grepl("^Maslov", body$methods$references)))

  # Erdos-Renyi networks: the rewiring's own settings have no effect, and
  # its plot shows the properties asked for.
  body <- r5_run(op, "network-properties", list(steps = list(robust = list(n_draws = 20), random = list(n_random = 20, model = "gnm")),
    plot = list(step = "random", type = "null", args = list(which = list("modularity", "transitivity")))))
  expect_null(body$needs)
  expect_match(body$code, "model = \"gnm\"", fixed = TRUE)
  expect_match(body$code, "plot_null(random, which = c(\"modularity\", \"transitivity\"))", fixed = TRUE)
})
