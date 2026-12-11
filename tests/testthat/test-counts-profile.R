# Settings > Counts: what the values of the table look like.

test_that("the profile tells counts from proportions, from the table's non-zero values", {
  m <- matrix(c(0, 3, 10, 0,  1, 0, 0, 250,  0, 0, 7, 1), nrow = 4, dimnames = list(paste0("f", 1:4), c("S1", "S2", "S3")))
  un <- function (x) rapply(x, function (v) { attr(v, "class") <- NULL; v }, how = "replace")
  p <- un(counts_profile(m))
  expect_identical(c(p$n_samples, p$n_features, p$n_nonzero), c(3L, 4L, 6L))
  expect_true(p$integers)
  expect_false(p$unit)
  expect_identical(p$first$sample, "S1")
  expect_identical(p$first$values, c(3, 10))
  expect_identical(p$first$features, c("f2", "f3"))
  expect_identical(p$hist$scale, "log")
  expect_identical(sum(p$hist$counts), 6L)
  expect_identical(p$totals$min, 8)

  prop <- sweep(m, 2, colSums(m), "/")
  q <- un(counts_profile(prop))
  expect_false(q$integers)
  expect_true(q$unit)
  expect_true(q$totals$ones)
  expect_identical(sum(q$hist$counts), 6L)

  # Negative values (a CLR, say): a linear scale.
  r <- un(counts_profile(matrix(c(-1.5, 0.2, 2, 0), 2)))
  expect_identical(r$n_negative, 1L)
  expect_identical(r$hist$scale, "linear")
  expect_identical(sum(r$hist$counts), 3L)
  expect_length(r$first$values, 2L)

  # A large sparse table is read from its non-zero values only.
  big <- Matrix::rsparsematrix(20000, 500, density = 0.01, rand.x = function (n) sample.int(1000, n, TRUE))
  expect_lt(system.time(b <- un(counts_profile(big)))[["elapsed"]], 5)
  expect_identical(b$n_nonzero, length(Matrix::drop0(big)@x))
  expect_length(b$first$values, 20L)
})


test_that("the profile is a route of the working copy's, cached for its file", {
  op <- local_open_project()
  r  <- op$post("/api/project/counts", list())
  expect_identical(r$status, 200L)
  p  <- response_json(r)$profile
  expect_identical(p$n_samples, 50L)
  expect_true(p$integers)
  expect_length(p$first$values, 20L)
  expect_identical(response_json(op$post("/api/project/counts", list()))$profile, p)
})


test_that("the Counts tab draws the profile, the data type and rarefying, each applied at once", {
  www <- function (...) paste(readLines(system.file("www", "js", ..., package = "atima"), warn = FALSE), collapse = "\n")
  js <- V8::v8()
  js$eval(gsub("(^|\n)export ", "\\1", www("counts-model.js")))
  expect_identical(js$get("[1, 999, 12345, 2500000, 0.25, 0.00002].map(shortNumber)"), c("1", "999", "12.3k", "2.5M", "0.25", "2e-5"))
  expect_identical(js$get("xTicks({ scale: 'log', breaks: [0.5, 1, 10, 100, 316] })"), c(1L, 10L, 100L))
  expect_identical(js$get("xTicks({ scale: 'linear', breaks: [0, 0.5, 1] })"), c(0, 0.2, 0.4, 0.6, 0.8, 1))
  expect_identical(js$get("[barHeight(0, 100, 'log'), barHeight(100, 100, 'log'), barHeight(50, 100, 'linear')]"), c(0, 1, 0.5))
  expect_identical(js$get("valuesKind({ n_nonzero: 3, n_negative: 0, integers: false, totals: { ones: true } }).kind"), "proportions")
  expect_identical(js$get("valuesKind({ n_nonzero: 3, n_negative: 1, integers: false, totals: {} }).why"), "Some are negative")

  settings <- www("settings.js")
  expect_match(settings, "{ id: 'counts',      label: 'Counts',      icon: 'hashtag' },", fixed = TRUE)
  expect_match(settings, "ed.rolesSection, ask));", fixed = TRUE)
  counts <- www("counts.js")
  expect_match(counts, "if (state.data_type !== 'counts') { fill(rareBox); rareBox.hidden = true; return; }", fixed = TRUE)
  expect_match(counts, "el.addEventListener('keydown', e => { if (e.key === 'Enter') { e.preventDefault(); apply(); } });", fixed = TRUE)
  # The seed has a label of its own, apart from "reads".
  expect_match(www("preparation.js"), "suggest ? null : h('span.prep-seed-box', h('label', { for: seedId }, 'Seed'), seed));", fixed = TRUE)
  # The page behind follows the settings once, when they close.
  expect_match(www("main.js"), "if (store.get('pageHold')) { if (!pending) pending = { before }; return; }", fixed = TRUE)
  expect_match(www("modals.js"), "if (id === 'settings') store.set('pageHold', false);", fixed = TRUE)
})
