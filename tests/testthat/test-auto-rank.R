# The rank atima chooses (`auto_rank()`): the one with the most distinct
# taxa, the finer of two as many; the features themselves where a method
# needs the tree's tips; a rank the user chose is kept.

auto_summary <- function () withCallingHandlers(biom_summary(rbiom::hmp50), warning = function (w) invokeRestart("muffleWarning"))

test_that("the rank with the most distinct values is chosen, the finer of two, and none without a taxonomy", {
  tax <- data.frame(.otu = paste0("o", 1:6), Phylum = c("a", "a", "b", "b", NA, ""),
                    Family = c("f", "g", "h", "i", NA, NA), Genus = c("x", "y", "z", "w", NA, "  "), check.names = FALSE)
  # Family and Genus have four each: the finer, Genus; missing and empty ones do not count.
  expect_identical(auto_rank(tax, c(".otu", "Phylum", "Family", "Genus")), "Genus")
  tax$Genus <- c("x", "x", "z", NA, NA, NA)
  expect_identical(auto_rank(tax, c(".otu", "Phylum", "Family", "Genus")), "Family")
  expect_null(auto_rank(tax[".otu"], ".otu"))

  summary <- auto_summary()
  expect_identical(as.character(summary$detected$rank), "Genus")
})


test_that("atima's rank is in force until the user chooses one, '.otu' the features", {
  summary  <- auto_summary()
  detected <- summary$detected
  auto <- state_effective(list(), detected)
  expect_identical(auto$preparation$rank, "Genus")
  expect_true(attr(auto, "rank_auto"))
  expect_match(preparation_text(auto, summary), "^Genus \\(auto\\)")

  chosen <- state_effective(list(preparation = list(rank = "Family")), detected)
  expect_identical(chosen$preparation$rank, "Family")
  expect_false(attr(chosen, "rank_auto"))

  otus <- state_effective(list(preparation = list(rank = ".otu")), detected)
  expect_null(otus$preparation$rank)
  expect_false(attr(otus, "rank_auto"))

  # A preparation sent: a rank, ".otu" (or null, the state in force for
  # the features), or none (atima's).
  expect_null(check_preparation(list(), summary, "counts")$rank)
  expect_false("rank" %in% names(check_preparation(list(), summary, "counts")))
  expect_identical(check_preparation(list(rank = NULL), summary, "counts")$rank, ".otu")
  expect_identical(check_preparation(list(rank = ".otu"), summary, "counts")$rank, ".otu")
})


test_that("a method that needs the tree takes the features in place of atima's rank, and the R code says so", {
  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  run <- function (request) response_json(op$post("/api/page/run", list(page = "ordination", request = request)))

  bray <- run(list(steps = list(dist = list(metric = "bray"))))
  expect_match(bray$code, "genera <- count_rollup(biom, \"Genus\")", fixed = TRUE)
  expect_match(bray$code, "dist <- bray(genera)", fixed = TRUE)
  expect_match(bray$preparation_short, "^auto: [0-9,]+ Genera")

  unifrac <- run(list(steps = list(dist = list(metric = "unweighted_unifrac"))))
  expect_no_match(unifrac$code, "count_rollup", fixed = TRUE)
  expect_match(unifrac$code, "dist <- unweighted_unifrac(biom)", fixed = TRUE)
  expect_match(unifrac$preparation_short, "OTUs")

  # Faith's PD, a choice of the alpha page.
  faith <- response_json(op$post("/api/page/run", list(page = "alpha", request = list(steps = list(alpha = list(metric = "faith"))))))
  expect_no_match(faith$code, "count_rollup", fixed = TRUE)

  # A rank the user chose is kept: no tree, so UniFrac is not run.
  chosen <- run(list(preparation = list(rank = "Genus"), steps = list(dist = list(metric = "unweighted_unifrac"))))
  expect_null(chosen$code)
  expect_gt(length(chosen$needs), 0)
})


test_that("LEfSe tests every clade under atima's rank, from the features", {
  summary <- auto_summary()
  state   <- utils::modifyList(state_effective(list(), summary$detected), list(roles = list(group = "Sex")), keep.null = TRUE)
  r <- check_page_request("da-test", list(steps = list(test = list(test = "lefse"))), summary, state)
  expect_true(r$steps$test$args$taxonomy)
  expect_true(r$tree_rank)
  expect_null(check_page_request("da-test", list(steps = list(test = list(test = "linda"))), summary, state)$tree_rank)
})
