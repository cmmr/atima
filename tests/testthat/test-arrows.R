# Arrows on an ordination (R/arrows.R): taxa at a rank fitted to the
# finished ordination with mieco's ord_biplot(); the ordination stays on
# the features and is not made again when the arrows change.

test_that("arrows at Genus while the ordination is of the features, and the code is what ran", {
  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  run <- function (req) { r <- op$post("/api/page/run", list(page = "ordination", request = req)); expect_identical(r$status, 200L); response_json(r) }
  arrows <- function (rank, ...) list(plot = list(step = "ord", type = "scatter", args = list(arrows_rank = rank)), ...)

  # PCoA: no arrows unless asked for.
  plain <- run(list())
  expect_no_match(plain$code, "ord_biplot|count_rollup")

  genus <- run(arrows("Genus"))
  lines <- strsplit(genus$code, "\n")[[1]]
  expect_true(any(lines == "dist <- bray(biom)"))
  at <- function (x) which(startsWith(lines, x))[[1]]
  expect_lt(at("ord  <- pcoa(dist"), at("genera <- count_rollup(biom, \"Genus\")"))
  expect_lt(at("genera <- count_rollup"), at("arrows <- ord_biplot(ord, genera, norm = \"percent\")"))
  expect_match(genus$code, "plot_scatter(ord, groups = \"Body Site\", data = biom, arrows = arrows)", fixed = TRUE)
  expect_match(genus$methods$text, "ord_biplot(norm = 'percent')", fixed = TRUE)
  expect_match(genus$preparation_short, "OTUs")

  # Another rank: the ordination is the cached one (no new step in the cache).
  steps <- function () length(list.files(file.path(op$REQ$CONFIG$data_dir, "cache", "atima"), pattern = "^step_"))
  n <- steps()
  family <- run(arrows("Family"))
  expect_match(family$code, "families <- count_rollup(biom, \"Family\")", fixed = TRUE)
  expect_identical(steps(), n)
  expect_false(identical(family$image_url, genus$image_url))

  # The features themselves; none.
  expect_match(run(arrows(".otu"))$code, "arrows <- ord_biplot(ord, biom, norm = \"percent\")", fixed = TRUE)
  expect_no_match(run(arrows("none"))$code, "ord_biplot", fixed = TRUE)
  expect_identical(op$post("/api/page/run", list(page = "ordination", request = arrows("Nonsense")))$status, 400L)
})


test_that("an ordination of the counts draws arrows at the project's rank by default, in the transform it saw", {
  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  run <- function (method, args = list()) response_json(op$post("/api/page/run", list(page = "ordination",
    request = list(steps = list(ord = list(method = method)), plot = list(step = "ord", type = "scatter", args = args)))))

  pca <- run("pca")
  expect_match(pca$code, "arrows <- ord_biplot(ord, genera, norm = \"percent\")", fixed = TRUE)
  said <- Filter(function (a) identical(a$arg, "arrows_rank"), pca$auto)
  expect_identical(said[[1]]$value, "Genus")
  expect_match(run("rpca")$code, "arrows <- ord_biplot(ord, genera, norm = \"rclr\")", fixed = TRUE)
  # None: no loadings either; the features: the decomposition's own.
  expect_match(run("pca", list(arrows_rank = "none"))$code, "loadings = 0", fixed = TRUE)
  expect_no_match(run("pca", list(arrows_rank = ".otu"))$code, "ord_biplot", fixed = TRUE)
  expect_match(run("pca", list(arrows_rank = "Genus", arrows_norm = "clr"))$code, "norm = \"clr\"", fixed = TRUE)
})


test_that("the Arrows control is the plot's where mieco fits arrows, for the methods it names", {
  summary <- withCallingHandlers(biom_summary(rbiom::hmp50), warning = function (w) invokeRestart("muffleWarning"))
  state   <- utils::modifyList(state_effective(list(), summary$detected), list(roles = list(group = "Body Site")), keep.null = TRUE)
  schema  <- page_schema("ordination", summary, state)
  scatter <- Find(function (p) p$step == "ord" && p$type == "scatter", schema$plots)
  ar      <- Find(function (p) p$name == "arrows_rank", scatter$params)
  expect_identical(ar$label, "Arrows")
  expect_identical(ar$default, "auto")
  ids <- vapply(ar$choices, `[[`, "", "id")
  expect_identical(ids[1:3], c("auto", "none", ".otu"))
  expect_true(all(c("Phylum", "Genus") %in% ids))
  methods <- unlist(ar$methods)
  expect_true(all(c("pcoa", "pca", "rpca", "nmds") %in% methods))
  expect_false(any(c("tsne", "umap", "pacmap", "isomap", "diffusion_map") %in% methods))
  expect_identical(Find(function (p) p$name == "arrows_norm", scatter$params)$tier, "more")
  # t-SNE: no arrows whatever is asked.
  r <- check_page_request("ordination", list(steps = list(ord = list(method = "tsne")),
         plot = list(step = "ord", type = "scatter", args = list(arrows_rank = "Genus"))), summary, state)
  expect_null(r$plot$arrows)
})


test_that("arrows mieco cannot fit leave the figure without them, saying why, never a server error", {
  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  for (norm in c("rle", "gmpr")) {
    r <- op$post("/api/page/run", list(page = "ordination", request = list(
      plot = list(step = "ord", type = "scatter", args = list(arrows_rank = "Genus", arrows_norm = norm)))))
    expect_identical(r$status, 200L, info = norm)
    b <- response_json(r)
    expect_true(any(grepl("^The arrows could not be fitted, so none are drawn: ", unlist(b$warnings))), info = norm)
    expect_no_match(b$code, "ord_biplot", fixed = TRUE)
  }
  b <- response_json(op$post("/api/page/run", list(page = "ordination", request = list(
    plot = list(step = "ord", type = "scatter", args = list(arrows_rank = "Genus", arrows_norm = "rle"))))))
  expect_match(paste(unlist(b$warnings), collapse = " "), "RLE normalization is undefined", fixed = TRUE)
})
