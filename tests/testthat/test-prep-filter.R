# The preparation's filter of the taxa: those found in enough samples
# (`mieco::filter_features()`), after rarefying and summing to a rank.

filter_summary <- function () withCallingHandlers(biom_summary(rbiom::hmp50), warning = function (w) invokeRestart("muffleWarning"))


test_that("a filter is checked, stored, and said in words", {

  summary <- filter_summary()
  check   <- function (filter) check_preparation(list(filter = filter), summary, "counts")$filter

  expect_identical(check(list(prevalence = 0.1)), list(detection = 0, prevalence = 0.1))
  expect_identical(check(list(detection = 0.001, prevalence = 5L)), list(detection = 0.001, prevalence = 5))
  expect_identical(check(list(prevalence = "all"))$prevalence, "all")
  expect_null(check_preparation(list(rank = "Genus"), summary, "counts")$filter)

  expect_error(check(list(prevalence = -1)), "zero or more")
  expect_error(check(list(prevalence = 2.5)), "not whole")
  expect_error(check(list(prevalence = 51)), "the project has 50")
  expect_error(check(list(prevalence = 5, detection = 1.5)), "reads that is not whole")
  expect_error(check(list(prevalence = 5, detection = "a")), "not a number")
  expect_error(check(list(prevalance = 5)), "other than 'detection' and 'prevalence'")
  expect_error(check(list(0.1)), "other than")

  # Stored and read back, it is in force.
  state <- check_state(list(preparation = list(filter = list(prevalence = "all", detection = 2))), summary)
  back  <- state_effective(state_parse(state_json(state)), summary$detected)
  expect_identical(lapply(back$preparation$filter, identity), list(detection = 2L, prevalence = "all"))
  expect_true(prep_filters(back$preparation))
  expect_false(prep_filters(list(filter = list(detection = 0.1, prevalence = 0))))
  expect_false(prep_filters(list()))

  said <- function (...) prep_filter_text(list(filter = list(...)))
  expect_identical(said(prevalence = 0.1), "in at least 10% of the samples")
  expect_identical(said(prevalence = 1), "in at least 1 sample")
  expect_identical(said(prevalence = 5, detection = 0.001), "in at least 5 samples, each at 0.1% of the sample or more")
  expect_identical(said(prevalence = "all", detection = 1200), "in every sample, each at 1,200 or more")
  expect_match(preparation_text(back), " \u00b7 taxa in every sample at 2 or more$")
  expect_identical(
    preparation_short(list(rank = "Genus", depth = list(route = "as_is"), filter = list(detection = 0, prevalence = 0.1)), list(data_type = "counts"),
                      list(features = 82, kept = 50, unfiltered = 201)),
    "82 of 201 Genera \u00d7 50 Samples\nNot rarefied" )
  expect_true("Taxa kept: those found in at least 10% of the samples (82 of 201)" %in%
    preparation_facts(list(rank = "Genus", filter = list(detection = 0, prevalence = 0.1)), list(data_type = "counts"), list(features = 82, unfiltered = 201)))

  # A file with fewer samples than the filter asks for: it is dropped, and said.
  fewer <- summary; fewer$n_samples <- 4L
  fit   <- state_fit(list(preparation = list(filter = list(detection = 0, prevalence = 5))), fewer)
  expect_null(fit$state$preparation$filter)
  expect_match(fit$notes, "filter of the taxa no longer fits", all = FALSE)
})


test_that("the taxa a page analyses are filtered, at its rank, and the code and the Methods say how", {

  op  <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  run <- function (page, filter = NULL, ...) {
    r <- op$post("/api/page/run", list(page = page, request = list(preparation = c(list(...), if (!is.null(filter)) list(filter = filter)))))
    list(status = r$status, json = response_json(r))
  }

  # At a rank: as mieco filters the table rarefied and summed to it.
  biom  <- rbiom::rarefy(rbiom::hmp50, depth = 1183)
  whole <- mieco::count_rollup(biom, "Genus")
  some  <- mieco::filter_features(whole, detection = 0.01, prevalence = 0.1)
  got   <- run("heat-map", list(detection = 0.01, prevalence = 0.1), rank = "Genus")
  expect_identical(got$status, 200L)
  expect_match(got$json$preparation_short, sprintf("^%i of %i Genera .* 49 Samples\nauto: Rarefied to 1,183 \\(49/50\\)$", ncol(some), ncol(whole)))
  expect_match(got$json$code, "genera <- filter_features(genera, detection = 0.01, prevalence = 0.1)", fixed = TRUE)
  expect_match(got$json$methods$text, sprintf("Only taxa found in at least 10%% of the samples, each at 1%% of the sample or more were kept, %i of %i (filter_features(detection = 0.01, prevalence = 0.1)).", ncol(some), ncol(whole)), fixed = TRUE)

  # The features as uploaded: the project's object, filtered by name, so
  # that UniFrac still has its tree. The distances are those of the code.
  kept <- mieco::filter_features(biom, prevalence = 5, value = "names")
  got  <- run("ordination", list(prevalence = 5))
  expect_identical(got$status, 200L)
  expect_match(got$json$preparation_short, sprintf("^%i of [0-9]+ OTUs ", length(kept)))
  expect_match(got$json$code, "keep <- filter_features(biom, prevalence = 5, value = \"names\")\nbiom <- rbiom::subset_taxa(biom, .otu %in% keep)", fixed = TRUE)
  uni <- op$post("/api/page/run", list(page = "ordination", request = list(steps = list(dist = list(metric = "unweighted_unifrac")), preparation = list(filter = list(prevalence = 5)))))
  expect_identical(uni$status, 200L)

  # None left, or a sample with none: said, not drawn.
  none <- run("heat-map", list(detection = 0.99, prevalence = "all"), rank = "Genus")
  expect_identical(none$status, 400L)
  expect_match(none$json$error$message, "The filter keeps no taxa")
  bare <- run("heat-map", list(detection = 0.2, prevalence = 20), rank = "Phylum")
  expect_identical(bare$status, 400L)
  expect_match(bare$json$error$message, "without any taxa|no taxa|only one taxon")
})


test_that("the home page's count of methods is what the pages offer", {

  # Each choice of a step's method (metrics, ordinations, tests, ...) and
  # each function of a step without a choice, across the built pages.
  summary <- withCallingHandlers(biom_summary(rbiom::hmp50), warning = function (w) invokeRestart("muffleWarning"))
  state   <- state_effective(state_parse(NULL), summary$detected)
  found   <- character(0)
  for (id in built_pages()) {
    schema <- page_schema(id, summary, state)
    for (s in schema$steps) {
      sel <- Find(function (p) identical(as.character(p$name), as.character(s$selector)), s$params)
      found <- c(found, if (!is.null(sel) && length(sel$choices)) vapply(sel$choices, function (c) as.character(c$id %||% c), "") else as.character(unlist(s$fns)))
    }
  }
  n    <- length(unique(found))
  said <- as.integer(sub("(?s).*'Over (\\d+) open-source methods.*", "\\1", paste(readLines(system.file("www", "js", "pages", "home.js", package = "atima")), collapse = "\n"), perl = TRUE))
  expect_gte(n, said)
  expect_lt(n, said + 100)
})


test_that("a model without the project's groups runs without them", {

  op  <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  run <- function (...) response_json(op$post("/api/page/run", list(page = "alpha", request = list(steps = list(test = list(...))))))

  lm <- run(test = "alpha_lm", formula = "~ Age")
  expect_length(lm$needs, 0L)
  expect_match(lm$code, "alpha_lm(alpha, formula = \"~Age\", data = biom)", fixed = TRUE)
  gam <- run(test = "alpha_gam", formula = "~ s(Age)")
  expect_length(gam$needs, 0L)
  expect_match(gam$code, "alpha_gam(alpha, formula = \"~s(Age)\", data = biom)", fixed = TRUE)

  # In the model, they are still its term of interest.
  expect_identical(finish_design(list(groups = "Site", formula = "~ Site + Age"), list(design = "model"), list(groups = "Site"), "groups",
    list(formula = "~ Site + Age"), c("groups", "formula"))$groups, "Site")
  expect_identical(model_columns("~ `Body Site` + s(Age) + (1 | Sex)"), c("Body Site", "Age", "Sex"))
  expect_identical(model_columns(list(terms = c("a", "b"), random = list(group = "s"))), c("a", "b", "s"))
  expect_identical(model_columns("~ ("), character(0))
})


test_that("a page that needs the rare taxa uses every one, and says why", {

  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  op$post("/api/project/state", list(state = list(roles = list(group = "Body Site"), preparation = list(filter = list(prevalence = 0.2)))))

  for (page in c("alpha", "richness", "reads", "zeros")) {
    schema <- response_json(op$post("/api/page/schema", list(page = page)))$page
    expect_match(schema$all_taxa, "\\.$", info = page)
    expect_match(schema$preparation, "The project's filter of the taxa is not used here", fixed = TRUE, info = page)
  }
  expect_null(response_json(op$post("/api/page/schema", list(page = "heat-map")))$page$all_taxa)

  alpha <- response_json(op$post("/api/page/run", list(page = "alpha", request = list(steps = list(alpha = list(metric = "shannon"))))))
  expect_no_match(alpha$code, "filter_features")
  expect_no_match(alpha$methods$text, "Only taxa found")
  heat  <- response_json(op$post("/api/page/run", list(page = "heat-map", request = list(steps = list(heatmap = list(n_features = 20))))))
  expect_match(heat$code, "filter_features(genera, prevalence = 0.2)", fixed = TRUE)

  # A page leaves the project's filter out with one that filters nothing.
  heat  <- response_json(op$post("/api/page/run", list(page = "heat-map", request = list(preparation = list(filter = list(prevalence = 0))))))
  expect_no_match(heat$code, "filter_features")
})
