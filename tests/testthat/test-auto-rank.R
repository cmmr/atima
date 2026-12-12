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


test_that("the alpha and beta diversity pages always use the features; other pages take atima's rank or the user's", {
  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  run <- function (page, request = list()) response_json(op$post("/api/page/run", list(page = page, request = request)))

  # Beta diversity (and alpha): the features, with no rank of atima's to say.
  bray <- run("ordination", list(steps = list(dist = list(metric = "bray"))))
  expect_no_match(bray$code, "count_rollup", fixed = TRUE)
  expect_match(bray$code, "dist <- bray(biom)", fixed = TRUE)
  expect_match(bray$preparation_short, "^[0-9,]+ OTUs \u00d7")
  # No word of a rank on such a page: the samples first.
  expect_match(bray$preparation, "^All samples \u00b7")
  expect_no_match(paste(schema_facts <- response_json(op$post("/api/page/schema", list(page = "ordination")))$page$preparation_facts, collapse = " "), "Rank:", fixed = TRUE)
  schema <- response_json(op$post("/api/page/schema", list(page = "ordination")))$page
  expect_identical(schema$auto_rank, ".otu")
  expect_true(schema$rank_fixed)
  expect_no_match(run("alpha")$code, "count_rollup", fixed = TRUE)

  # Elsewhere: the rank with the most taxa.
  bars <- run("stacked-bars")
  expect_match(bars$code, "genera <- count_rollup(biom, \"Genus\")", fixed = TRUE)
  expect_match(bars$preparation_short, "^auto: [0-9,]+ Genera")
  bars_schema <- response_json(op$post("/api/page/schema", list(page = "stacked-bars")))$page
  expect_identical(bars_schema$auto_rank, "Genus")
  expect_false(bars_schema$rank_fixed)

  # A rank named for a diversity page is left out, not refused: the features ran, UniFrac too.
  named <- run("ordination", list(preparation = list(rank = "Genus"), steps = list(dist = list(metric = "bray"))))
  expect_match(named$code, "dist <- bray(biom)", fixed = TRUE)
  expect_no_match(named$preparation, "for this page only", fixed = TRUE)
  expect_match(run("ordination", list(preparation = list(rank = "Genus"), steps = list(dist = list(metric = "unweighted_unifrac"))))$code,
               "unweighted_unifrac(biom)", fixed = TRUE)

  # A rank the project chose: in force elsewhere, not on the diversity pages.
  state <- list(confirmed = TRUE, roles = list(group = list("Body Site")), preparation = list(rank = "Family"))
  expect_identical(op$post("/api/project/state", list(state = state))$status, 200L)
  expect_no_match(run("alpha")$code, "count_rollup", fixed = TRUE)
  expect_no_match(run("distances")$code, "count_rollup", fixed = TRUE)
  expect_match(run("stacked-bars")$code, "families <- count_rollup(biom, \"Family\")", fixed = TRUE)
  # A page outside these areas with a chosen rank: no tree there.
  expect_false(isTRUE(run("stacked-bars")$tree_rank))

  # Which pages: the Alpha and Beta diversity areas; Rarefaction keeps the
  # features only as atima's choice.
  reg <- page_registry()
  # (What drives it, SIMPER, a list of taxa: the project's rank.)
  expect_setequal(names(Filter(function (d) identical(d$rank, "features"), reg)),
                  c(setdiff(names(Filter(function (d) d$area %in% c("alpha", "beta"), reg)), "drivers"), "reads"))
  expect_identical(reg$reads$rank_why, "Rarefaction curves count the features as uploaded.")
  expect_identical(reg$ordination$rank_why, "Diversity is calculated on the features as uploaded.")
})


test_that("a step that needs the tree's tips is known by mieco's needs, of the function or of a choice", {
  expect_true(request_needs_tree(list(list(fn = "beta_div", args = list(metric = "unweighted_unifrac")))))
  expect_false(request_needs_tree(list(list(fn = "beta_div", args = list(metric = "bray")))))
  expect_true(request_needs_tree(list(list(fn = "faith", args = list()))))
  expect_true(request_needs_tree(list(list(fn = "da_test", args = list(taxonomy = TRUE)))))
  expect_false(request_needs_tree(list(NULL)))
})


test_that("LEfSe tests every clade under atima's rank, from the features", {
  summary <- auto_summary()
  state   <- utils::modifyList(state_effective(list(), summary$detected), list(roles = list(group = "Sex")), keep.null = TRUE)
  r <- check_page_request("da-test", list(steps = list(test = list(test = "lefse"))), summary, state)
  expect_true(r$steps$test$args$taxonomy)
  expect_true(r$tree_rank)
  expect_null(check_page_request("da-test", list(steps = list(test = list(test = "linda"))), summary, state)$tree_rank)
})


test_that("SIMPER (What drives it) takes the project's rank: atima's, the user's, or the features", {
  op <- local_open_project()
  set_roles(op, list(group = "Sex"))
  run <- function (page) response_json(op$post("/api/page/run", list(page = page, request = list())))
  state <- function (rank) op$post("/api/project/state", list(state = c(list(confirmed = TRUE, roles = list(group = list("Sex"))),
                                                                    if (!is.null(rank)) list(preparation = list(rank = rank)))))

  # atima's rank (Genus), while a distance on the same area's pages stays on the features.
  simper <- run("drivers")
  expect_match(simper$code, "genera <- count_rollup(biom, \"Genus\")", fixed = TRUE)
  expect_match(simper$code, "simper(genera,", fixed = TRUE)
  expect_match(simper$preparation_short, "^auto: [0-9,]+ Genera")
  expect_no_match(run("distances")$code, "count_rollup", fixed = TRUE)
  schema <- response_json(op$post("/api/page/schema", list(page = "drivers")))$page
  expect_false(schema$rank_fixed)
  expect_identical(schema$auto_rank, "Genus")

  # Family, chosen for the project: SIMPER on families; rarefaction curves on the features.
  expect_identical(state("Family")$status, 200L)
  expect_match(run("drivers")$code, "simper(families,", fixed = TRUE)
  reads <- run("reads")
  expect_no_match(reads$code, "count_rollup", fixed = TRUE)
  expect_match(reads$code, "rarefaction_curve(biom", fixed = TRUE)
  expect_true(response_json(op$post("/api/page/schema", list(page = "reads")))$page$rank_fixed)
  named <- response_json(op$post("/api/page/run", list(page = "reads", request = list(preparation = list(rank = "Genus")))))
  expect_no_match(named$code, "count_rollup", fixed = TRUE)
  expect_no_match(run("distances")$code, "count_rollup", fixed = TRUE)

  # The features, chosen.
  expect_identical(state(".otu")$status, 200L)
  ft <- run("drivers")
  expect_no_match(ft$code, "count_rollup", fixed = TRUE)
  expect_match(ft$code, "simper(biom,", fixed = TRUE)
})
