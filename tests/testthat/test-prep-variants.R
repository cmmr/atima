# The preparation every page starts from, made by rbiom and handed to mieco
# (`prepare_table()`), in each of the ways the Preparation dialog can set it:
# and the R code that prepares it the same way, which runs to the same
# result (`page_check()`).

test_that("rarefied, summed to a rank, with conditions, inverted ones and ranges: the script is what ran", {

  op <- local_open_project()
  page_check_state(op, roles = list(group = list("Body Site")))

  # Rarefied to the default depth: the object read, rarefied by rbiom, and
  # handed to mieco, with `data = biom`.
  body <- page_check(op, "ordination", list(steps = list(dist = list(metric = "bray"), test = TRUE)), formats = "png",
    code = c("biom <- rbiom::read_biom(", "\nbiom <- rbiom::rarefy(biom, depth = ", "genera <- count_rollup(biom, \"Genus\")", "dist <- bray(genera)",
             "test <- permanova(dist, groups = \"Body Site\", data = biom)", "plot_scatter(ord, groups = \"Body Site\", data = biom)"))
  expect_no_match(body$code, "subset_samples|mutate|metadata|parts|droplevels")
  # The Methods: the rarefying once, its call as mieco writes it.
  expect_identical(lengths(regmatches(body$methods$text, gregexpr("rarefied", body$methods$text))), 1L)
  expect_match(body$methods$text, "rarefied to 1,183 reads (rarefy(depth = 1183))", fixed = TRUE)
  expect_no_match(body$methods$text, "margin")

  # Rarefied first, to another depth and seed, then summed to a rank.
  # (Family: not the rank atima chose, Genus.)
  prep <- list(rank = "Family", depth = list(route = "rarefy", depth = 1000, seed = 3))
  body <- page_check(op, "ordination", list(preparation = prep, steps = list(dist = list(metric = "bray"))), formats = "png",
    code = c("\nbiom <- rbiom::rarefy(biom, depth = 1000, seed = 3)\n\nfamilies <- count_rollup(biom, \"Family\")\n", "dist <- bray(families)"))
  expect_match(body$methods$text, "rarefied to 1,000 reads (rarefy(depth = 1000, seed = 3))", fixed = TRUE)
  expect_match(body$methods$text, "summed by Family, features with none being pooled as 'Unassigned'", fixed = TRUE)
  expect_lt(regexpr("rarefied to", body$methods$text), regexpr("summed by Family", body$methods$text))
  expect_match(body$methods$text, "This preparation was chosen for this analysis alone (the rank and the depth).", fixed = TRUE)
  expect_match(body$preparation_short, "Families", fixed = TRUE)
  expect_no_match(body$preparation_short, "^auto:")

  # Values kept, values left out (inverted), a range kept: the samples kept
  # by rbiom before rarefying, as the dialog counts them.
  samples <- list(`Body Site` = list("Saliva", "Stool", "Buccal mucosa"), Sex = list(values = list("Male"), invert = TRUE), Age = list(min = 20, max = 30))
  body <- page_check(op, "ordination", list(preparation = list(samples = samples), steps = list(dist = list(metric = "bray"))), formats = "png",
    code = c("biom <- rbiom::subset_samples(biom,\n          keep = list(`Body Site` = c(\"Saliva\", \"Stool\", \"Buccal mucosa\"), Age = list(min = 20, max = 30)),\n          drop = list(Sex = \"Male\"))\nbiom <- rbiom::rarefy(biom, depth = "))
  md   <- rbiom::hmp50$metadata
  want <- sum(md$`Body Site` %in% c("Saliva", "Stool", "Buccal mucosa") & md$Sex != "Male" & md$Age >= 20 & md$Age <= 30)
  kept <- response_json(op$post("/api/project/depths", list(samples = samples)))
  expect_identical(kept$n_kept, want)
  expect_match(body$methods$text, sprintf("Only samples whose Body Site was 'Saliva', 'Stool' or 'Buccal mucosa' and whose Sex was not 'Male' and whose Age was between 20 and 30 were analysed (%i of the 50 samples)", want), fixed = TRUE)

  # A range left out (inverted), for this page only, with the counts as
  # they are: no rarefying.
  prep <- list(samples = list(Age = list(min = 20, max = 30, invert = TRUE)), depth = list(route = "as_is"))
  body <- page_check(op, "ordination", list(preparation = prep, steps = list(dist = list(metric = "bray"))), formats = "png",
    code = c("biom <- rbiom::subset_samples(biom, drop = list(Age = list(min = 20, max = 30)))\n", "dist <- bray(genera)"))
  expect_no_match(body$code, "rarefy(", fixed = TRUE)
  expect_match(body$methods$text, "The counts were not rarefied.", fixed = TRUE)
  expect_match(body$preparation_short, "Not rarefied", fixed = TRUE)

  # Conditions that keep fewer than two samples are refused, saying so.
  resp <- op$post("/api/page/run", list(page = "ordination", request = list(preparation = list(samples = list(Age = list(min = 1000))))))
  expect_identical(resp$status, 400L)
  expect_match(response_json(resp)$error$message, "fewer than two samples")
})


test_that("column classes, ignored columns and controls: rbiom's mutate() and subset_samples(drop = )", {

  op <- local_open_project()
  page_check_state(op, roles = list(group = list("Body Site"), control = list(column = "Sex", levels = list("Male"))),
                   columns = list(Age = "categorical", BMI = "ignore"))

  body <- page_check(op, "ordination", list(steps = list(dist = list(metric = "bray"), test = list(groups = "Age"))), formats = "png",
    code = c("biom <- rbiom::select(biom, Age, `Body Site`, Sex)\nbiom <- rbiom::mutate(biom, Age = factor(Age))\nbiom <- rbiom::subset_samples(biom, drop = list(Sex = \"Male\"))\nbiom <- rbiom::rarefy(biom, depth = ",
             "test <- permanova(dist, groups = \"Age\", data = biom)"))
  expect_match(body$methods$text, "Negative controls (Sex 'Male') were left out, leaving 30 of the 50 samples.", fixed = TRUE)

  # A page that does not rarefy (Reads, before rarefying): the same
  # samples, and no rarefying.
  body <- page_check(op, "reads", formats = "png", code = c("biom <- rbiom::subset_samples(biom, drop = list(Sex = \"Male\"))\n\ngenera <- count_rollup(biom, \"Genus\")\n\nrarefaction <- rarefaction_curve(genera)"))
  expect_no_match(body$code, "rarefy(", fixed = TRUE)
})


test_that("each feature's group at a coarser rank: the rank's name for the object, looked up for a table summed to a rank", {

  op <- local_open_project()
  page_check_state(op, roles = list(group = list("Body Site")))

  # The features as uploaded (chosen: ".otu"): the rank's name.
  body <- page_check(op, "stacked-bars", list(preparation = list(rank = ".otu"), steps = list(bars = list(feature_groups = "Phylum", n_feature_groups = 3))), formats = "png",
    code = c("plot_composition(biom,\n                 groups = \"Body Site\",\n                 feature_groups = \"Phylum\",\n                 n_feature_groups = 3,\n                 data = biom)"))
  body <- page_check(op, "stacked-bars", list(preparation = list(rank = "Genus"), steps = list(bars = list(feature_groups = "Phylum", n_feature_groups = 3))), formats = "png",
    code = c("feature_groups <- as.character(biom$taxonomy$Phylum)[match(colnames(genera), biom$taxonomy$Genus)]",
             "plot_composition(genera,\n                 groups = \"Body Site\",\n                 feature_groups = feature_groups,"))
})


test_that("the scatter plot's legend is right or bottom; any other value it was given takes the default", {

  op <- local_open_project()
  page_check_state(op, roles = list(group = list("Body Site")))
  body <- page_check(op, "ordination", list(plot = list(args = list(legend = "bottom"))), formats = "png",
    code = "legend = \"bottom\"")
  # A value saved before the legend went outside the plot ("topright"):
  # left out, so the plot has its default, and the page runs.
  body <- page_check(op, "ordination", list(plot = list(args = list(legend = "topright"))), formats = "png")
  expect_no_match(body$code, "legend", fixed = TRUE)
})


test_that("projects without metadata, taxonomy or a tree prepare and run", {

  biom <- withCallingHandlers(rbiom::hmp50$clone(), warning = function (w) invokeRestart("muffleWarning"))
  variants <- list(
    nometa = function (b) { b$metadata <- b$metadata[".sample"]; b },
    notax  = function (b) { b$taxonomy <- b$taxonomy[".otu"]; b },
    notree = function (b) { b$tree <- NULL; b } )

  for (v in names(variants)) {
    op   <- local_open_project()
    file <- withr::local_tempfile(fileext = ".biom")
    rbiom::write_biom(variants[[v]](biom$clone()), file, format = "json")
    resp <- op$upload(file, paste0(v, ".biom"))
    expect_identical(resp$status, 200L, info = v)
    if (v == "nometa") page_check_state(op) else page_check_state(op, roles = list(group = list("Body Site")))

    body <- page_check(op, "ordination", list(steps = list(dist = list(metric = "bray"))), formats = "png", code = if (v == "notax") "dist <- bray(biom)" else "dist <- bray(genera)")
    # Without metadata there are no groups to compare: the page says what
    # it needs, and does not fail.
    if (v == "nometa") expect_gt(length(page_check_run(op, "alpha")$needs), 0)
    else page_check(op, "alpha", formats = "png", code = "biom <- rbiom::rarefy(biom")
    if (v != "notax")
      page_check(op, "stacked-bars", list(preparation = list(rank = "Phylum")), formats = "png", code = "phyla <- count_rollup(biom, \"Phylum\")")
    if (v == "notree")
      expect_identical(page_check_run(op, "ordination", list(steps = list(dist = list(metric = "unweighted_unifrac"))))$needs[[1]]$param, "metric")
  }
})


test_that("columns to ignore are left out with one rbiom::select() of those kept, names with spaces and odd names in backticks", {

  biom <- withCallingHandlers(rbiom::hmp50$clone(), warning = function (w) invokeRestart("muffleWarning"))
  md <- as.data.frame(biom$metadata)
  md[["Host body product"]] <- ifelse(md$Sex == "Male", "a", "b")
  md[["Host body site"]]    <- as.character(md[["Body Site"]])
  md[["1st visit"]]         <- md$Age + 1
  md[["if"]]                <- md$BMI * 2
  md[["Notes"]]             <- paste("note", seq_len(nrow(md)) %% 3)
  biom$metadata <- md
  file <- withr::local_tempfile(fileext = ".biom")
  rbiom::write_biom(biom, file, format = "json")
  op <- local_open_project()
  expect_identical(op$upload(file, "many.biom")$status, 200L)

  # Several ignored, one retyped: select the rest, in the project's order,
  # never `.sample`; then the class.
  page_check_state(op, roles = list(group = list("Body Site")),
                   columns = list(`Host body product` = "ignore", `Host body site` = "ignore", Notes = "ignore", BMI = "ignore", Age = "categorical"))
  body <- page_check(op, "ordination", list(steps = list(dist = list(metric = "bray"))), formats = "png",
    code = "biom <- rbiom::select(biom, Age, `Body Site`, Sex, `1st visit`, `if`)\nbiom <- rbiom::mutate(biom, Age = factor(Age))\nbiom <- rbiom::rarefy(biom, depth = ")
  expect_no_match(body$code, ".sample", fixed = TRUE)
  expect_no_match(body$code, "= NULL", fixed = TRUE)

  # None ignored: no select().
  page_check_state(op, roles = list(group = list("Body Site")), columns = list(BMI = "numeric"))
  body <- page_check(op, "ordination", list(steps = list(dist = list(metric = "bray"))), formats = "png")
  expect_no_match(body$code, "rbiom::select(", fixed = TRUE)

  # Every column ignored: select() of none leaves the sample names.
  every <- stats::setNames(rep(list("ignore"), 9), c("Age", "BMI", "Body Site", "Sex", "Host body product", "Host body site", "1st visit", "if", "Notes"))
  page_check_state(op, roles = json_empty(), columns = every)
  body <- page_check(op, "ordination", list(steps = list(dist = list(metric = "bray"))), formats = "png",
    code = "biom <- rbiom::read_biom(")
  expect_match(body$code, "\nbiom <- rbiom::select(biom)\n", fixed = TRUE)
})
