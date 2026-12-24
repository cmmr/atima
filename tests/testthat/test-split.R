# "Split by" (`R/split.R`): a page's analyses run within each level of a
# column, drawn as a panel for each. Which pages, steps and figures take it
# is mieco's to say (`mieco_schema(fn)$split`), so the tests read it there.
#
# rbiom's hmp50 has five body sites; "Mid vagina" has women only, so that a
# test between the sexes has nothing to compare there.

by_site <- list(by = "Body Site")

# hmp50 with more columns.
with_columns <- function (...) {
  biom <- rbiom::hmp50$clone()
  biom$metadata <- cbind(biom$metadata, data.frame(...))
  biom
}

split_run <- function (op, page, split = by_site, ..., image = list(width = 900, height = 560, grow = TRUE))
  page_run(op, page, list(split = split, ...), image = image)

table_named <- function (body, pattern) Find(function (t) grepl(pattern, t$title), body$tables)

column_of <- function (t, name) vapply(t$rows, function (r) { v <- r[[match(name, unlist(t$columns))]]; if (is.null(v)) NA_character_ else as.character(v) }, "")


test_that("a page offers a split exactly where mieco's functions take one", {

  summary <- biom_summary(rbiom::hmp50)
  state   <- state_effective(list(), summary$detected)

  for (id in built_pages()) {
    schema <- page_schema(id, summary, state)
    def    <- page_def(id)
    takes  <- vapply(def$chain, function (s) any(vapply(s$fn, function (fn) isTRUE(mieco::mieco_schema(fn)$split$max_columns >= 1), logical(1))), logical(1))
    # A page has the control when its own result can be split, not when only
    # something beside it can (or its result is worked out from what could:
    # `log-ratios`).
    follows <- fn_split(def$chain[[def$result]]$fn[[1]])$follows
    if (!takes[[def$result]] && is.null(follows)) expect_null(schema$split, info = id)
    if (is.null(schema$split)) {
      expect_false(any(vapply(schema$plots, function (p) isTRUE(p$split_only) || !is.null(p$split), logical(1))), info = id)
      expect_true(all(vapply(schema$steps, function (s) is.null(s$split), logical(1))), info = id)
    }
    for (name in unlist(schema$split$steps))
      expect_true(takes[[name]] || !is.null(fn_split(def$chain[[name]]$fn[[1]])$follows), info = paste(id, name))

    # The split is the page's: never a control of a step.
    for (s in schema$steps) {
      all <- c(s$params, unlist(unname(s$methods), recursive = FALSE))
      expect_false(any(split_params %in% vapply(all, `[[`, "", "name")), info = paste(id, s$name))
    }
    # A plot says how it shows a split as mieco does.
    for (p in schema$plots) {
      if (is.null(p$kind)) next
      of <- mieco::mieco_schema(p$fn)$kinds[[p$kind]]$split
      if (is.null(of)) expect_null(p$split, info = paste(id, p$step, p$type))
      if (is.null(p$split)) next
      expect_identical(p$split$shows, of$shows)
      own <- Filter(function (a) isTRUE(a$split), p$params)
      expect_setequal(vapply(own, `[[`, "", "name"), vapply(of$args, `[[`, "", "name"))
      # A figure of every level together says what that figure shows.
      if (identical(p$split$shows, "combined") && p$type != "forest") {
        expect_gt(nchar(p$split$describe_all), 200)
        expect_no_match(p$split$describe_all, "[^ -~]")
      }
    }
  }

  # Those of this mieco, at the least.
  has <- function (id) unlist(page_schema(id, summary, state)$split$steps)
  expect_true("test" %in% has("alpha"))
  expect_true("ord" %in% has("ordination"))
  expect_setequal(has("explains"), c("ord", "fit"))
  expect_identical(has("stacked-bars"), "bars")
  expect_null(has("zeros"))
  # The page's own result is of all the samples: no control, though the
  # co-inertia, the cohesion or the test beside it could be split.
  for (id in c("variables", "network-properties", "tensor-factorization", "log-ratios")) expect_null(has(id), info = id)

  # The columns to split by: the categories, then the numbers with few values.
  alpha <- page_schema("alpha", summary, state)$split
  cols  <- stats::setNames(alpha$columns, vapply(alpha$columns, `[[`, "", "name"))
  expect_identical(names(cols), c("Body Site", "Sex", "Age", "BMI"))
  expect_identical(cols$`Body Site`$n_levels, 5L)
  expect_true("Saliva" %in% unlist(cols$`Body Site`$levels))
  # The adjustment, only where there are p-values.
  expect_identical(vapply(alpha$adjust$choices, `[[`, "", "id"), c("all", "level"))
  expect_null(page_schema("stacked-bars", summary, state)$split$adjust)
})


test_that("columns that cannot be split by are listed with why", {
  biom <- with_columns(Tube = paste0("T", 1:50), Study = "one", Weight = 1:50 + 0.5)
  summary <- biom_summary(biom)
  # (atima ignores the columns of one value, or of one for each sample, until
  # the user says otherwise.)
  listed  <- function (columns) split_columns(summary, check_data(summary, state_effective(list(columns = columns), summary$detected)))
  expect_false(any(c("Tube", "Study") %in% vapply(listed(list()), `[[`, "", "name")))
  cols    <- listed(list(Tube = "categorical", Study = "categorical"))
  names(cols) <- vapply(cols, `[[`, "", "name")
  expect_match(cols$Tube$disabled, "50 different values among 50 samples", fixed = TRUE)
  expect_match(cols$Study$disabled, "one value")
  expect_null(cols$`Body Site`$disabled)
  expect_false("Weight" %in% names(cols))
})


test_that("which steps are split follows what mieco says of their functions, not their names", {

  # A function that gains `split` is split here without a change: said of the
  # rarefaction curve, its page has the control, and its plot the panels.
  real <- fn_split
  summary <- biom_summary(rbiom::hmp50)
  state   <- state_effective(list(), summary$detected)
  expect_null(page_schema("shared", summary, state)$split)
  local_mocked_bindings(fn_split = function (fn)
    if (identical(fn, "shared_features")) list(max_columns = 1L, adjust = FALSE, plots = list(venn = "panels")) else real(fn))
  schema <- page_schema("shared", summary, state)
  expect_identical(unlist(schema$split$steps), "shared")
  expect_null(schema$split$adjust)
  shows <- vapply(schema$plots, function (p) p$split$shows %||% "", "")
  expect_identical(shows[vapply(schema$plots, `[[`, "", "type") == "venn"], "panels")
  expect_true(all(shows[vapply(schema$plots, `[[`, "", "type") != "venn"] == ""))

  # A step whose result another takes without following it is not split; one
  # that is followed is; and one that defaults are worked out from is not.
  local_mocked_bindings(fn_split = function (fn) switch(fn,
    core_abundance = , alpha_test = , da_test = list(max_columns = 1L, adjust = TRUE, plots = list()),
    dist_ord = , count_ord = list(max_columns = 1L, adjust = FALSE, plots = list()),
    envfit = list(max_columns = 0L, adjust = TRUE, follows = "ord", plots = list())))
  core <- page_def("core")
  expect_identical(names(split_steps(core)), "test")
  expect_identical(names(split_steps(core, on = c("core", "abundance"))), "abundance")
  expect_identical(split_steps(page_def("explains")), list(ord = list(follows = NULL), fit = list(follows = "ord")))
  expect_length(split_steps(page_def("log-ratios")), 0)
  expect_error(check_split(page_def("log-ratios"), list(by = "Site")), "cannot be split")
})


test_that("Compare, split by body site: a panel for each, one table, and why one was not tested", {

  op <- local_open_project()
  set_roles(op, list(group = "Sex"))

  body <- split_run(op, "alpha")
  expect_identical(body$plot$type, "box")
  expect_gt(file.size(file.path(op$temp, basename(body$image_url))), 5000)

  # The split column first, `reason` last; one row per level.
  t <- body$tables[[1]]
  expect_match(t$title, "Split by Body Site")
  expect_identical(unlist(t$columns)[[1]], "Body Site")
  expect_identical(utils::tail(unlist(t$columns), 1), "reason")
  expect_identical(t$n_rows, 5L)
  why <- column_of(t, "reason")
  expect_identical(sum(!is.na(why)), 1L)
  expect_identical(why[[which(!is.na(why))]], "'Sex' is 'Female' in all of its samples, so there is nothing to compare.")
  expect_true("p_adjusted" %in% unlist(t$columns))

  # The levels, as a table and for the controls.
  l <- table_named(body, "^Levels of Body Site$")
  expect_identical(unlist(l$columns), c("Body Site", "n_samples", "tested", "reason"))
  expect_identical(body$split$by, "Body Site")
  expect_identical(body$split$adjust, "all")
  expect_match(body$split$note, "does not show that the two differ", fixed = TRUE)
  of <- stats::setNames(body$split$levels, vapply(body$split$levels, `[[`, "", "name"))
  expect_false(of$`Mid vagina`$tested)
  expect_identical(of$`Mid vagina`$reason, why[[which(!is.na(why))]])
  expect_identical(of$Saliva[c("n_samples", "tested")], list(n_samples = 10L, tested = TRUE))
  # The diversity of each sample is a table without a figure: nothing to say.
  expect_null(body$split$not_split)

  # Methods and R code: mieco's, once.
  expect_match(body$methods$text, "separately in each of 5 levels of \"Body Site\" (4 could be tested), with p-values adjusted by Holm's method over all the levels", fixed = TRUE)
  expect_identical(length(gregexpr("Kruskal-Wallis Test", body$methods$text, fixed = TRUE)[[1]]), 1L)
  expect_match(body$code, "alpha_kruskal(alpha, groups = \"Sex\", split = \"Body Site\", data = biom)", fixed = TRUE)
  env <- page_check_eval(op, body$code)
  page_check_same_table(t, page_check_table("test", env$test, title = t$title))

  # Within each level: said to mieco, in the Methods and in the result.
  own <- split_run(op, "alpha", list(by = "Body Site", adjust = "level"), steps = list(test = list(test = "alpha_wilcoxon", groups = "Sex")))
  expect_match(own$code, "split_adjust = \"level\"", fixed = TRUE)
  expect_match(own$methods$text, "within each level", fixed = TRUE)
  expect_identical(own$split$adjust, "level")
  p <- function (name) as.numeric(column_of(own$tables[[1]], name))
  expect_equal(p("p_value"), p("p_adjusted"))

  # The forest has every level in one figure.
  forest <- split_run(op, "alpha", steps = list(test = list(test = "alpha_wilcoxon")), plot = list(step = "test", type = "forest"))
  expect_identical(forest$plot$type, "forest")

  # SVG and PDF too.
  for (fmt in c("svg", "pdf")) {
    other <- split_run(op, "alpha", image = list(format = fmt, width = 700, height = 500, grow = TRUE))
    expect_gt(file.size(file.path(op$temp, basename(other$image_url))), 2000)
  }
})


test_that("no split leaves a page as it is, and its settings' key", {
  op <- local_open_project()
  set_roles(op, list(group = "Sex"))
  plain <- page_run(op, "alpha")
  for (none in list(NULL, json_empty(), list(by = NULL), list(by = ""))) {
    body <- page_run(op, "alpha", list(split = none))
    expect_null(body$split)
    expect_identical(body$visit_id, plain$visit_id)
    expect_identical(body$image_url, plain$image_url)
    expect_identical(body$code, plain$code)
  }
  # An ordination is given the metadata only to split it.
  expect_match(page_run(op, "ordination")$code, "pcoa(dist, n_axes = 2)", fixed = TRUE)
})


test_that("a column the page uses otherwise is refused where the figure would be, at the page's control", {

  op <- local_open_project()
  set_roles(op, list(group = "Sex"))

  body <- split_run(op, "alpha", list(by = "Sex"))
  expect_length(body$needs, 1L)
  need <- body$needs[[1]]
  expect_identical(need[c("step", "param", "label", "box")], list(step = ".split", param = "by", label = "Split by", box = "Split"))
  expect_match(need$message, "Split by and Groups both use \"Sex\"", fixed = TRUE)
  expect_match(need$message, "Choose another column to split by, or none.", fixed = TRUE)
  # mieco says so as the user chooses, too.
  said <- response_json(op$post("/api/page/resolve", list(page = "alpha", request = list(split = list(by = "Sex")))))
  expect_identical(said$needs, body$needs)
  # The subjects of a paired test.
  set_roles(op, list(group = "Sex", subject = "Body Site"))
  sub <- split_run(op, "alpha", steps = list(test = list(test = "alpha_wilcoxon", subjects = "Body Site")))
  expect_identical(sub$needs[[1]]$step, ".split")

  # A column with too many values for its samples is mieco's to refuse.
  tubes <- with_columns(Tube = paste0("T", 1:50))
  file <- withr::local_tempfile(fileext = ".biom")
  rbiom::write_biom(tubes, file, format = "json")
  expect_identical(op$upload(file, "tubes.biom")$status, 200L)
  op$post("/api/project/state", list(state = list(confirmed = TRUE, columns = list(Tube = "categorical"))))
  many <- split_run(op, "alpha", list(by = "Tube"), steps = list(test = list(groups = "Sex")))
  expect_identical(many$needs[[1]]$param, "by")
  expect_match(many$needs[[1]]$message, "must have at least two samples in each level, on average: \"Tube\" has 49 different values among 49 samples", fixed = TRUE)

  # What is no split is an error: of a page that takes none, in a step, or
  # of a shape no app should send.
  bad <- function (page, request) {
    resp <- op$post("/api/page/run", list(page = page, request = request))
    expect_identical(resp$status, 400L)
    response_json(resp)$error$message
  }
  expect_match(bad("zeros", list(split = by_site)), "cannot be split", fixed = TRUE)
  expect_match(bad("alpha", list(steps = list(test = list(split = "Body Site")))), "is split with the page", fixed = TRUE)
  expect_match(bad("alpha", list(split = list(by = "Body Site", adjust = "both"))), "adjust", fixed = TRUE)
  expect_match(bad("alpha", list(split = list(by = list("Body Site", "Sex")))), "one column", fixed = TRUE)
  expect_match(bad("alpha", list(split = "Body Site")), "`by`", fixed = TRUE)
})


test_that("one level's own result, with every figure it has", {

  op <- local_open_project()
  set_roles(op, list(group = "Sex"))
  saliva <- list(by = "Body Site", level = "Saliva")

  body <- split_run(op, "alpha", saliva)
  expect_match(body$tables[[1]]$title, "(Body Site: Saliva)", fixed = TRUE)
  expect_false("Body Site" %in% unlist(body$tables[[1]]$columns))
  expect_identical(body$split$level, "Saliva")
  expect_match(body$code, "\ntest  <- split_level(test, \"Saliva\")\n", fixed = TRUE)
  expect_match(body$methods$text, "in the samples whose \"Body Site\" is \"Saliva\"", fixed = TRUE)
  env <- page_check_eval(op, body$code)
  page_check_same_table(body$tables[[1]], page_check_table("test", env$test, title = body$tables[[1]]$title))
  # As the analysis of those samples alone.
  alone <- page_run(op, "alpha", list(preparation = list(samples = list(`Body Site` = list("Saliva")))))
  expect_identical(table_rows(alone$tables[[1]]$rows), table_rows(body$tables[[1]]$rows))

  # A level that could not be tested, and one that is none.
  not <- split_run(op, "alpha", list(by = "Body Site", level = "Mid vagina"))$needs[[1]]
  expect_identical(not$param, "level")
  expect_match(not$message, "has no result")
  expect_match(split_run(op, "alpha", list(by = "Body Site", level = "Elbow"))$needs[[1]]$message, "^'Show' must be a level of 'Body Site'")

  # Loadings are of one level's axes: asked for with all of them, what to do;
  # of one level, drawn.
  pca  <- list(ord = list(method = "pca"))
  rank <- list(step = "ord", type = "rank")
  all  <- split_run(op, "ordination", steps = pca, plot = rank)$needs[[1]]
  expect_identical(all[c("step", "param")], list(step = ".split", param = "level"))
  expect_match(all$message, "The Loadings figure cannot show every level at once. Choose one level under 'Show', or the Scatter figure.", fixed = TRUE)
  one <- split_run(op, "ordination", saliva, steps = pca, plot = rank)
  expect_identical(one$plot$type, "rank")
  # The run says which figures are of one level at a time: a PCoA has none.
  expect_identical(split_run(op, "ordination", steps = pca)$split$single, list(rank))
  expect_null(split_run(op, "ordination")$split$single)
})


test_that("subjects with one sample in each level are no random effect of a model made from the roles", {

  op   <- local_open_project()
  site <- as.character(rbiom::hmp50$metadata$`Body Site`)
  file <- withr::local_tempfile(fileext = ".biom")
  rbiom::write_biom(with_columns(Person = sprintf("P%02d", stats::ave(seq_along(site), site, FUN = seq_along))), file, format = "json")
  expect_identical(op$upload(file, "people.biom")$status, 200L)
  set_roles(op, list(group = "Sex", subject = "Person"))
  test <- list(test = list(test = "alpha_clme", n_bootstraps = 100L))

  # Split by body site, a person has one sample in each: no level could be fitted.
  body <- split_run(op, "alpha", steps = test)
  expect_no_match(body$code, "Person")
  expect_match(unlist(body$split$remarks), "Each Person has at most one sample in each level", fixed = TRUE)
  # The visit log and the Report say what ran, not what was set aside.
  request <- list(split = by_site, steps = test)
  kept    <- response_json(op$post("/api/report/keep", list(page = "alpha", request = request, visit_id = body$visit_id)))
  item    <- response_json(op$post("/api/report/list", list()))
  expect_no_match(item$items[[1]]$summary, "Person")
  expect_no_match(item$visits[[1]]$summary, "Person")
  expect_true(item$visits[[1]]$kept)
  expect_identical(sum(vapply(body$split$levels, `[[`, TRUE, "tested")), 4L)
  page_check_eval(op, body$code)
  # Where a person has several in a level, the page's model is as it was.
  meta <- list(Person = c("a", "a", "b", "b"), Site = c("x", "y", "x", "y"), Half = c("x", "x", "y", "y"))
  step <- function (by) list(args = list(formula = "with"), alone = list(subject = "Person", args = list(formula = "without")), split = list(by = by))
  expect_identical(split_subjects(step("Site"), meta)$args$formula, "without")
  expect_identical(split_subjects(step("Half"), meta), step("Half"))
  # Not of a model of the user's own.
  own <- split_run(op, "alpha", steps = list(test = list(test = "alpha_clme", formula = "~ Sex + (1 | Person)", n_bootstraps = 100L)))
  expect_match(own$needs[[1]]$message, "None of the 5 levels")

  # A column split by is not adjusted for as well, when the roles say so.
  wired <- structure(list(groups = "Arm", given = c("Age", "Site")), from = list(given = 1), only = list())
  expect_identical(split_wired(wired, list(by = "Site"))$given, "Age")
  expect_identical(attributes(split_wired(wired, list(by = "Site"))), attributes(wired))
  expect_identical(split_wired(wired, list(by = "Arm")), wired)
  expect_identical(split_wired(wired, NULL), wired)
  expect_false("given" %in% names(split_wired(structure(list(given = "Site"), from = list()), list(by = "Site"))))
  expect_null(split_wired(wired, list(by = "Sex"), "groups")$groups)

  # Said, where a model leaves one out.
  set_roles(op, list(group = "Sex", covariates = list("Body Site", "BMI")))
  da <- split_run(op, "da-test", steps = list(test = list(test = "da_lm")))
  expect_match(unlist(da$split$remarks), "Body Site is one of the project's covariates, but it is not adjusted for", fixed = TRUE)
  expect_match(da$code, "BMI", fixed = TRUE)
  expect_null(split_run(op, "da-test", steps = list(test = list(test = "da_wilcoxon")))$split$remarks)
})


test_that("an ordination of each level, constrained or not, with what is fitted to it", {

  op <- local_open_project()
  set_roles(op, list(group = "Sex"))

  body <- split_run(op, "ordination")
  t    <- body$tables[[1]]
  expect_identical(unlist(t$columns)[c(1, 2)], c("Body Site", "sample"))
  expect_match(body$code, "pcoa(dist, n_axes = 2, split = \"Body Site\", data = biom)", fixed = TRUE)
  expect_null(body$split$adjust)
  env <- page_check_eval(op, body$code)
  page_check_same_table(t, page_check_table("ord", env$ord, title = t$title))

  # RDA, whose arrows of the taxa and contours follow the split.
  rda <- split_run(op, "ordination", steps = list(ord = list(method = "rda", groups = "Sex")),
                   plot = list(step = "ord", type = "scatter", args = list(contours = "Age", arrows_rank = "Phylum")))
  expect_no_match(paste(unlist(rda$warnings), collapse = " "), "could not be fitted")
  expect_match(rda$code, "split = \"Body Site\"", fixed = TRUE)
  expect_match(table_named(rda, "^Redundancy")$title, "Split by Body Site")
  expect_identical(unlist(table_named(rda, "^Contours$")$columns)[[1]], "Body Site")
  page_check_eval(op, rda$code)

  # What explains it: the fit follows its ordination, and can adjust over
  # the levels; forward selection is of all the samples, and said so.
  fit <- split_run(op, "explains", list(by = "Body Site", adjust = "level"))
  expect_identical(unlist(fit$tables[[1]]$columns)[[1]], "Body Site")
  expect_match(fit$code, "envfit(ord, split_adjust = \"level\", data = biom)", fixed = TRUE)
  expect_match(unlist(fit$split$not_split), "Forward")
  page_check_eval(op, fit$code)

  # Its `p_adjust` has an effect in a split only.
  on <- function (split) response_json(op$post("/api/page/resolve", list(page = "explains", request = list(split = split))))$steps$fit$params$p_adjust$active
  expect_false(on(NULL))
  expect_true(on(by_site))
  expect_null(page_run(op, "explains", list(steps = list(fit = list(p_adjust = "BH"))))$needs)
})


test_that("the bars of each level, in panels", {

  op <- local_open_project()
  set_roles(op, list(group = "Sex"))

  body <- split_run(op, "stacked-bars")
  expect_match(body$code, "split = \"Body Site\"", fixed = TRUE)
  expect_match(body$methods$text, "plot_composition(groups = 'Sex', split = 'Body Site')", fixed = TRUE)
  expect_identical(table_named(body, "^Levels")$n_rows, 5L)
  expect_match(page_check_eval(op, body$code)$.value$split$by, "Body Site")

  # Some levels, and one: its samples alone in the table.
  some <- split_run(op, "stacked-bars", steps = list(bars = list(panels = list("Saliva", "Stool"))))
  expect_match(some$code, "panels = c(\"Saliva\", \"Stool\")", fixed = TRUE)
  one <- split_run(op, "stacked-bars", list(by = "Body Site", level = "Saliva"))
  meta <- rbiom::hmp50$metadata
  expect_setequal(column_of(one$tables[[1]], "sample"), meta$.sample[meta$`Body Site` == "Saliva"])
  # A row for each sample and segment, the sample's level first.
  expect_identical(unlist(body$tables[[1]]$columns), c("Body Site", "sample", "group", "feature", "proportion"))
  at <- match(column_of(body$tables[[1]], "sample"), meta$.sample)
  expect_identical(column_of(body$tables[[1]], "Body Site"), as.character(meta$`Body Site`)[at])
  first <- column_of(body$tables[[1]], "sample") == column_of(body$tables[[1]], "sample")[[1]]
  expect_equal(sum(as.numeric(column_of(body$tables[[1]], "proportion")[first])), 1, tolerance = 1e-4)
  expect_identical(unique(column_of(one$tables[[1]], "Body Site")), "Saliva")
  # The heat map's blocks have a row for each sample; without a split its
  # table is as it was.
  expect_identical(unlist(split_run(op, "heat-map")$tables[[1]]$columns)[1:2], c("Body Site", "sample"))
  expect_identical(unlist(page_run(op, "heat-map")$tables[[1]]$columns)[[1]], "name")
  # The panels' controls mean nothing without a split, and are left out.
  expect_null(page_run(op, "stacked-bars", list(steps = list(bars = list(max_panels = 3L))))$needs)

  # mieco's error for what cannot be in panels, at its control.
  heat <- split_run(op, "stacked-bars", steps = list(bars = list(heatmap = TRUE)))$needs[[1]]
  expect_identical(heat[c("step", "param")], list(step = "bars", param = "heatmap"))
  expect_match(heat$message, "the heatmap is of one plot, not of panels", fixed = TRUE)
})


test_that("the scores of each level are tested in each level", {

  op <- local_open_project()
  set_roles(op, list(group = "Sex"))
  steps <- function (...) list(score = list(control = "Female"), ...)
  as_is <- list(depth = list(route = "as_is"))
  alone <- split_run(op, "dysbiosis", steps = steps(), preparation = as_is)
  both  <- split_run(op, "dysbiosis", steps = steps(test = TRUE), preparation = as_is, plot = list(step = "test", type = "box"))
  # Turning the test on does not change the scores.
  expect_identical(both$tables[[1]], alone$tables[[1]])
  test <- table_named(both, "Test of Dysbiosis score")
  expect_identical(unlist(test$columns)[[1]], "Body Site")
  env  <- page_check_eval(op, both$code)
  page_check_same_table(test, page_check_table("test", env$test, title = test$title))
  # As the scores of those samples alone.
  one <- page_run(op, "dysbiosis", list(steps = steps(), preparation = c(as_is, list(samples = list(`Body Site` = list("Saliva"))))))
  all <- both$tables[[1]]
  got <- stats::setNames(column_of(all, "dysbiosis_score"), column_of(all, "sample"))
  expect_equal(as.numeric(got[column_of(one$tables[[1]], "sample")]), as.numeric(column_of(one$tables[[1]], "dysbiosis_score")))
})


test_that("the pages of curves, models and chance show their levels as they can", {

  op <- local_open_project()
  set_roles(op, list(group = "Sex"))

  # The study sizes of each level are its own, so their axis is not shared:
  # mieco's default, which the page's words follow.
  power <- split_run(op, "power")
  expect_no_match(power$code, "shared_axes")
  curve <- Find(function (p) p$type == "curve", page_schema_of(op, "power")$plots)
  expect_match(curve$split$describe, "on the same y axis, each with an x axis of its own", fixed = TRUE)

  # The neutral model is of each level's samples; asked for by group too, its
  # figure needs one, which the need points at.
  neutral <- split_run(op, "assembly")
  expect_no_match(neutral$code, "groups")
  expect_match(page_run(op, "assembly")$code, "groups = \"Sex\"", fixed = TRUE)
  groups  <- list(neutral = list(groups = "Sex"))
  need <- split_run(op, "assembly", steps = groups)$needs[[1]]
  expect_identical(need[c("step", "param")], list(step = "plot", param = "group"))
  expect_match(need$message, "Each panel shows one group: choose it in 'Group', one of 'Female', 'Male'", fixed = TRUE)
  # (One level has no men: its panel says so, and the others are drawn.)
  for (group in c("Female", "Male"))
    expect_null(split_run(op, "assembly", steps = groups, plot = list(step = "neutral", type = "neutral", args = list(group = group)))$needs)

  # A forest's curves are one figure; of a number, panels of predictions.
  forest <- list(rf = list(n_trees = 50L))
  rf <- split_run(op, "random-forest", list(by = "Sex"), steps = list(rf = list(y = "Body Site", n_trees = 50L)))
  expect_identical(rf$plot$type, "roc")
  expect_true("bar" %in% vapply(rf$split$single, `[[`, "", "type"))
  expect_identical(split_run(op, "random-forest", steps = list(rf = list(y = "Age", n_trees = 50L)))$plot$type, "scatter")

  # A method that adjusts within each level, whatever is asked, says so.
  signal <- split_run(op, "assembly", steps = list(signal = list(permutations = 99L)), plot = list(step = "signal", type = "correlogram"))
  expect_identical(signal$split$adjust, "level")
  expect_identical(unlist(signal$split$adjust_own), "Phylogenetic signal")
  # mieco's rule says so before the run, for the controls to say.
  own <- function (page, steps, split = by_site) response_json(op$post("/api/page/resolve", list(page = page, request = list(split = split, steps = steps))))$split
  said <- own("assembly", list(signal = list(permutations = 99L)))
  expect_identical(said[c("boxes", "every")], list(boxes = list("Phylogenetic signal"), every = TRUE))
  expect_identical(said$why[[1]], "P-values adjusted can't be across all levels when Split by is given and Progressive is TRUE: each class is then adjusted with the nearer classes of its level.")
  expect_null(own("assembly", list(signal = list(progressive = FALSE))))
  expect_null(own("alpha", list()))
  # ANCOM counts, and has no p-values to adjust over the levels.
  expect_null(own("da-test", list(test = list(test = "ancom"))))
  expect_null(own("da-test", list(test = list(test = "da_lm"))))
  # Without groups, a bar for each level in one figure, and no panels.
  set_roles(op, json_empty())
  nst <- split_run(op, "assembly", steps = list(nst = list(n_draws = 20L)), plot = list(step = "nst", type = "bar"))
  expect_match(nst$split$describe, "together in this figure", fixed = TRUE)
  expect_match(neutral$split$describe %||% "none", "none")
})


test_that("when panels are one figure is mieco's to say", {

  summary <- biom_summary(rbiom::hmp50)
  plot <- function (fn, kind, ...) list(fn = fn, kind = kind, args = list(...))
  s    <- function (...) list(args = list(...), split = list(by = "Cage"))
  one  <- function (kind, fn = "plot_bar", ...) split_one_figure(plot(fn, kind, ...), s())
  # The kinds are those that mieco's schema names, whatever they are.
  for (fn in grep("^plot_", names(mieco::mieco_schema()), value = TRUE)) for (kind in names(k <- mieco::mieco_schema(fn)$kinds)) {
    expect_identical(split_one_figure(plot(fn, kind), s()), !is.null(k[[kind]]$split$one_figure), info = paste(fn, kind))
    expect_false(split_one_figure(plot(fn, kind), s(groups = "Diet")), info = paste(fn, kind))
    expect_false(split_one_figure(plot(fn, kind, shared_axes = "y"), s()))
  }
  expect_true(one("stochasticity_ratio"))
  # With groups there are panels, also where every level has one group.
  expect_false(split_one_figure(plot("plot_bar", "icamp"), s(groups = "Diet")))
  # A condition of a kind it does not read is not taken to hold.
  expect_false(split_condition(list(param = "groups", min_levels = 2), list(groups = "Diet")))
  expect_true(split_condition(list(param = "x", is = "a"), list(x = "a")) && !split_condition(list(param = "x", not = "a"), list(x = "a")))
})


test_that("the split is found by the names other programs give it", {
  schemas <- search_schemas()
  hits <- Filter(function (e) identical(as.character(e$step), ".split"), search_entries(schemas))
  expect_setequal(vapply(hits, function (e) as.character(e$page), ""), names(Filter(function (s) !is.null(s$split), schemas)))
  expect_true(all(c("Facet", "Panels") %in% unlist(hits[[1]]$also)))
  # It leads to the page's box, with nothing chosen (`js/search.js`, `go()`).
  expect_identical(as.character(hits[[1]]$param), "by")
  expect_null(hits[[1]]$value)
})


test_that("mieco's word on a step's split is its method's only where the method runs it", {
  # `alpha_power()`'s test is a setting: its result is a power curve, without
  # p-values, whatever the test's own split is.
  expect_identical(names(split_of("alpha_power", "alpha_lm")$plots), "curve")
  expect_false(split_of("alpha_power", "alpha_lm")$adjust)
  expect_true(split_of("alpha_test", "alpha_lm")$adjust)
  expect_true(split_of("dist_ord", "capda")$adjust)
  expect_false(split_of("dist_ord", "pcoa")$adjust)
})


test_that("a figure with many panels is made taller, unless its size was set", {

  op <- local_open_project()
  set_roles(op, list(group = "Sex"))
  ages <- list(by = "Age")   # 17 ages, of which twelve are drawn

  size <- list(width = 800, height = 500)
  body <- split_run(op, "alpha", ages, image = c(size, grow = TRUE))
  expect_identical(body$image$width, 800L)
  expect_gt(body$image$height, 800)
  file <- file.path(op$temp, basename(body$image_url))
  dims <- readBin(readBin(file, "raw", 24)[17:24], "integer", n = 2, size = 4, endian = "big")
  expect_identical(dims, c(body$image$width, body$image$height))
  expect_identical(body$split$first, 12L)
  # As asked for otherwise; and for a few panels there is room.
  expect_identical(split_run(op, "alpha", ages, image = size)$image$height, 500L)
  expect_identical(split_run(op, "alpha", list(by = "Body Site", level = "Saliva"), image = c(size, grow = TRUE))$image$height, 500L)
  few <- split_run(op, "alpha", ages, image = c(size, grow = TRUE), plot = list(step = "test", type = "box", args = list(panels = list("24", "25"))))
  expect_identical(few$image$height, 500L)
  expect_null(few$split$first)

  # Never past what a figure may be.
  image <- check_image(list(width = 800, height = 500, grow = TRUE))
  expect_identical(split_grow(image, "panels", 400L)$height, image_pixels[[2]])
  # Two to a row at the least, but in a very narrow figure.
  high <- function (width) split_grow(check_image(list(width = width, height = 300, grow = TRUE)), "panels", 12L, shared = FALSE)$height
  expect_lt(high(500), 0.6 * high(400))
  big <- check_image(list(width = 2000, height = 600, ratio = 6.25, grow = TRUE))
  expect_lte(prod(unlist(split_grow(big, "panels", 100L)[c("width", "height")])) * 6.25^2, image_max_pixels)
  expect_gt(split_grow(image, "combined", 40L)$height, 1000)
  expect_error(check_image(list(grow = "yes")), "grow")
})


test_that("the Report keeps a split as any other result, and makes it again", {

  op <- local_open_project()
  set_roles(op, list(group = "Sex"))
  image <- list(width = 700, height = 450, grow = TRUE)

  keep <- function (request) {
    run  <- page_run(op, "alpha", request, image = image)
    kept <- op$post("/api/report/keep", list(page = "alpha", request = request, image = image, visit_id = run$visit_id))
    expect_identical(kept$status, 200L)
    response_json(kept)$item_id
  }
  all <- keep(list(split = by_site))
  one <- keep(list(split = c(by_site, level = "Saliva")))
  expect_false(identical(all, one))   # two results, told apart

  items <- response_json(op$post("/api/report/list", list()))$items
  expect_match(items[[1]]$summary, "split = 'Body Site'", fixed = TRUE)
  expect_match(items[[2]]$summary, "The level 'Saliva' of 'Body Site'", fixed = TRUE)
  expect_true(jsonlite::fromJSON(DBI::dbGetQuery(op$DB, "SELECT image FROM report_items")$image[[1]])$grow)

  view <- response_json(op$post("/api/report/view", list()))
  expect_null(view$items[[1]]$error)
  expect_identical(unlist(view$items[[1]]$tables[[1]]$columns)[[1]], "Body Site")
  expect_match(paste(unlist(view$items[[1]]$notes), collapse = " "), "Each level is tested by itself", fixed = TRUE)
  expect_match(view$methods$text, "separately in each of 5 levels", fixed = TRUE)
  expect_match(view$code, "split_level(test, \"Saliva\")", fixed = TRUE)
  page_check_eval(op, view$code)

  # The page's downloads carry it: every table, the levels among them.
  zip <- response_json(op$post("/api/page/download", list(page = "alpha", request = list(split = by_site), image = image, what = "zip")))
  files <- zip::zip_list(file.path(op$temp, basename(zip$download_url)))$filename
  expect_true(any(grepl("levels-of-body-site.csv", files, fixed = TRUE)))
})


test_that("an app is told what can be split, and its split is run and refused as the browser's", {

  mcp <- local_mcp()
  mcp$call("set_project_state", list(project = "hmp50", state = list(confirmed = TRUE, roles = list(group = list("Sex")))))

  page <- mcp$call("describe_page", list(project = "hmp50", page = "ordination"))$structuredContent$page
  expect_true("Body Site" %in% vapply(page$split$columns, `[[`, "", "name"))
  ord  <- Find(function (s) s$name == "ord", page$steps)
  expect_false(is.null(ord$split))
  expect_null(Find(function (s) s$name == "dist", page$steps)$split)
  expect_identical(Find(function (p) p$type == "scatter", page$plots)$split$shows, "panels")
  expect_null(Find(function (p) p$type == "rank", page$plots)$split)

  tools   <- response_json(mcp$rpc("tools/list"))$result$tools
  request <- Find(function (t) t$name == "run_page", tools)$inputSchema$properties$request
  expect_identical(request$properties$split$type, "object")
  # The tools' descriptions are short; how to ask for one is the page's to say.
  expect_match(request$description, "`split` ({by, adjust, level}), where describe_page gives `split`", fixed = TRUE)
  for (part in c("by", "adjust", "level")) expect_match(page$split$request, sprintf("\"%s\":", part), fixed = TRUE)

  run <- function (split, ...) mcp$call("run_page", list(project = "hmp50", page = "alpha", request = list(split = split), ...))$structuredContent
  out <- run(by_site)
  expect_identical(out$split$by, "Body Site")
  expect_match(out$split$note, "Each level is tested by itself")
  expect_identical(unlist(out$tables[[1]]$columns)[[1]], "Body Site")
  expect_match(run(list(by = "Sex"))$needs[[1]]$message, "both use \"Sex\"", fixed = TRUE)
  # The figure is as tall as its panels need, unless a height is given.
  tall <- function (...) { d <- run(list(by = "Age"), ...); readBin(readBin(mcp_file(mcp, d$image_url), "raw", 24)[21:24], "integer", size = 4, endian = "big") }
  expect_gt(tall(image = list(width = 700)), 800)
  expect_identical(tall(image = list(width = 700, height = 500)), 500L)
})


#______________________________________________________________________________
# The browser's reading of it (`js/schema.js`, `js/address.js`).

split_js <- function (op, pages) {
  skip_if_not_installed("V8")
  js <- V8::v8()
  for (file in c("schema.js", "address.js"))
    js$eval(gsub("(^|\n)export ", "\\1", paste(readLines(system.file("www", "js", file, package = "atima"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")))
  for (id in pages) js$eval(sprintf("const %s = (%s).page;", id, op$post("/api/page/schema", list(page = id))$body))
  js$eval(sprintf("const biom = %s;", jsonlite::toJSON(op$BIOM, auto_unbox = TRUE, null = "null", digits = NA)))
  js
}


test_that("the browser knows what a split splits and which figures can show it, as the server does", {

  op <- local_open_project()
  set_roles(op, list(group = "Sex"))
  js <- split_js(op, c("alpha", "ordination", "explains", "core", "dysbiosis", "assembly"))
  js$eval("const by = { split: { by: 'Body Site' } }, one = { split: { by: 'Body Site', level: 'Saliva' } };")
  steps <- function (page, st) as.character(js$get(sprintf("[...splitSteps(%s, %s)]", page, st)))

  expect_identical(steps("alpha", "by"), "test")
  expect_length(steps("alpha", "{}"), 0)
  expect_setequal(steps("explains", "by"), c("ord", "fit"))
  # An optional step that is off is not one of them.
  expect_identical(steps("core", "by"), "core")
  expect_setequal(steps("core", "{ ...by, on: { test: true } }"), c("core", "test"))
  # The scores of each level are given on to their test as values.
  expect_setequal(steps("dysbiosis", "{ ...by, on: { test: true } }"), c("score", "test"))
  # What is of all the samples, and shown; not what a split step starts from.
  whole <- function (page, st) as.character(js$get(sprintf("wholeSteps(%s, %s).map(s => s.name)", page, st)))
  expect_length(whole("alpha", "by"), 0)
  expect_identical(whole("explains", "by"), "select")
  # Controls show the defaults they have in a split.
  js$eval("const g = (page, step, name, st) => { const s = withSplit(page.steps.find(x => x.name === step), page, st); return valueOf(s.params.find(p => p.name === name), {}); };")
  expect_identical(js$get("g(assembly, 'neutral', 'groups', {})"), "Sex")
  expect_null(js$get("g(assembly, 'neutral', 'groups', by)"))
  js$eval("const fake = { split: {}, result: 't', draw: ['t'], steps: [{ name: 't', split: { adjust: true }, params: [{ name: 'given', wired: true, default: ['Age', 'Body Site'] }] }] };")
  expect_identical(js$get("g(fake, 't', 'given', by)"), "Age")
  expect_length(js$get("g(fake, 't', 'given', {})"), 2)
  # The same as the server's, for the page's defaults.
  for (id in c("alpha", "ordination", "explains")) {
    def <- page_def(id)
    on  <- names(Filter(function (s) !s$optional || s$on, def$chain))
    expect_setequal(steps(id, "by"), names(split_steps(def, on)))
  }

  # P-values to adjust: a test's, and an ordination's method's that has them.
  expect_true(js$get("splitAdjusts(alpha, by)"))
  expect_false(js$get("splitAdjusts(ordination, by)"))
  expect_true(js$get("splitAdjusts(ordination, { ...by, values: { ord: { method: 'capda' } } })"))

  # Figures: of every level, those that say so; of one, all but a split's own.
  can <- function (page, type, method, levels) js$get(sprintf("plotCan(plotFor(%s, '%s', '%s'), '%s', %s)", page, if (page == "alpha") "test" else "ord", type, method, levels))
  expect_true(can("alpha", "box", "alpha_kruskal", "true"))
  expect_true(can("alpha", "box", "alpha_clme", "true"))
  expect_false(can("alpha", "forest", "alpha_clme", "true"))
  expect_false(can("ordination", "rank", "pca", "true"))
  expect_true(can("ordination", "rank", "pca", "false"))
  expect_true(js$get("plotCan({ split_only: true, split: { shows: 'combined' } }, null, true) && !plotCan({ split_only: true, split: {} }, null, false)"))
  expect_true(js$get("showsLevels(alpha, by, 'test') && !showsLevels(alpha, one, 'test') && !showsLevels(alpha, {}, 'test')"))

  # The request: what is not the default, and only where the page can.
  req <- function (page, st) js$get(sprintf("JSON.stringify(request(%s, %s).split)", page, st))
  expect_identical(req("alpha", "by"), '{"by":"Body Site"}')
  expect_identical(req("alpha", "{ split: { by: 'Body Site', adjust: 'level', level: 'Saliva' } }"), '{"by":"Body Site","adjust":"level","level":"Saliva"}')
  expect_identical(req("alpha", "{ split: { by: 'Body Site', adjust: 'all' } }"), '{"by":"Body Site"}')
  expect_identical(js$get("typeof request(alpha, {}).split"), "undefined")
  expect_identical(js$get("typeof request({ ...alpha, split: null }, by).split"), "undefined")

  # The panels' controls, and those that only a split gives an effect.
  js$eval("const box = plotFor(alpha, 'test', 'box'), at = { step: 'test', type: 'box' }, mine = { 'test/box': { panels: ['Saliva'] } };")
  expect_identical(js$get("JSON.stringify(request(alpha, { ...by, plot: at, plotValues: mine }).plot.args)"), '{"panels":["Saliva"]}')
  expect_identical(js$get("JSON.stringify(request(alpha, { plot: at, plotValues: mine }).plot.args)"), "{}")
  expect_identical(js$get("JSON.stringify(request(alpha, { ...one, plot: at, plotValues: mine }).plot.args)"), "{}")
  expect_identical(js$get("JSON.stringify(request(explains, { ...by, values: { fit: { p_adjust: 'BH' } } }).steps.fit)"), '{"p_adjust":"BH"}')
  expect_identical(js$get("JSON.stringify(request(explains, { values: { fit: { p_adjust: 'BH' } } }).steps.fit)"), "{}")

  # A column the project does not have, and a level that is none, are dropped.
  prune <- function (st) js$get(sprintf("JSON.stringify(prune(alpha, %s, biom).split)", st))
  expect_identical(prune("by"), '{"by":"Body Site"}')
  expect_identical(prune("one"), '{"by":"Body Site","level":"Saliva"}')
  expect_identical(prune("{ split: { by: 'Body Site', level: 'Elbow' } }"), '{"by":"Body Site"}')
  expect_identical(prune("{ split: { by: 'Elbow' } }"), "null")
  # The level of a number is the run's to say.
  expect_identical(prune("{ split: { by: 'Age', level: '24' } }"), '{"by":"Age","level":"24"}')

  # The server takes the browser's request as it is.
  resp <- op$post("/api/page/run", list(page = "alpha", request = js$get("request(alpha, { ...by, plot: at, plotValues: mine })", simplifyVector = FALSE)))
  expect_identical(response_json(resp)$split$by, "Body Site")
})


test_that("the address and a workflow's progress keep the split, and drop what is none", {

  skip_if_not_installed("V8")
  js <- V8::v8()
  js$eval(gsub("(^|\n)export ", "\\1", paste(readLines(system.file("www", "js", "address.js", package = "atima"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")))
  round <- function (f) js$get(sprintf("JSON.stringify(cleanState(decodeState(encodeState({ f: %s, v: { a: { b: 1 } } }))).split)", f))
  expect_identical(round("{ by: 'Body Site', adjust: 'level', level: 'Saliva' }"), '{"by":"Body Site","adjust":"level","level":"Saliva"}')
  expect_identical(round("{ by: 'Body Site', adjust: 'all' }"), '{"by":"Body Site"}')
  for (bad in c("'x'", "[1]", "{ by: 3 }", "{ level: 'a' }", "null")) expect_identical(round(bad), "null")
  expect_identical(js$get("JSON.stringify(storedState(cleanState({ f: { by: 'Sex' } })))"), '{"v":{},"o":{},"p":null,"q":{},"r":null,"f":{"by":"Sex"}}')
  expect_false(js$get("sameState(cleanState({ f: { by: 'Sex' } }), cleanState({}))"))
})


test_that("the page has one box for its split, and asks for a figure that can grow", {

  page <- paste(readLines(system.file("www", "js", "pages", "analysis.js", package = "atima"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(page, "prepBox, secondBox(), splitBox(),", fixed = TRUE)
  # Its words are the server's, and its step's name the needs'.
  expect_match(page, "dataset: { step: '.split' }", fixed = TRUE)
  for (key in names(split_box)[3:5]) expect_match(page, sprintf("row('%s', 'split-%s', of.labels.%s", key, key, key), fixed = TRUE)
  expect_match(page, "figureBox.classList.contains('tall') ? { grow: true } : {}", fixed = TRUE)
  # A run stopped at the time limit says what the split costs.
  expect_match(page, "The analysis is run once in each", fixed = TRUE)
  # A figure taller than its box scrolls, and so does one of a size set by hand.
  css <- paste(readLines(system.file("www", "css", "app.css", package = "atima"), warn = FALSE), collapse = "\n")
  expect_match(css, ".figure-box.fitted.tall { overflow: hidden auto; scrollbar-gutter: stable;", fixed = TRUE)
  expect_match(css, ".figure-box.fitted.manual { overflow: auto; }", fixed = TRUE)
})


test_that("the levels that will have no result are said before the run, and a split that no level can do is a need of it", {

  # 24 samples: two sites of ten, one of three and one of one; the arm is of the site.
  biom <- rbiom::hmp50
  ids  <- biom$metadata$.sample[1:24]
  md   <- data.frame(.sample = ids, Site = rep(c("Gut", "Skin", "Nose", "Ear"), c(10, 10, 3, 1)), Arm = rep(c("a", "b"), 12), Clinic = rep(c("p", "q"), c(10, 14)))
  file <- withr::local_tempfile(fileext = ".biom")
  rbiom::write_biom(rbiom::as_rbiom(list(counts = biom$counts[, ids], metadata = tibble::as_tibble(md))), file, format = "json")
  op   <- local_open_project()
  expect_identical(op$upload(file, "sites.biom")$status, 200L)
  op$post("/api/project/state", list(state = list(confirmed = TRUE, roles = list(group = list("Arm")), preparation = list(depth = list(route = "as_is")))))
  say  <- function (page, by, ...) response_json(op$post("/api/page/resolve", list(page = page, request = list(split = list(by = by), steps = list(...)))))

  notes <- say("group-tests", "Site", disp = FALSE)$notes
  expect_length(notes, 1L)
  expect_identical(notes[[1]]$boxes, list("Distance test"))
  expect_true(notes[[1]]$main)
  expect_identical(vapply(notes[[1]]$levels, `[[`, "", "name"), "Ear")
  expect_match(notes[[1]]$levels[[1]]$why, "It has one sample, and at least 3 are needed", fixed = TRUE)
  # Two steps that say the same are one note.
  expect_identical(say("group-tests", "Site")$notes[[1]]$boxes, list("Distance test", "Spread"))
  expect_length(say("group-tests", "Clinic")$notes, 0L)
  expect_length(response_json(op$post("/api/page/resolve", list(page = "group-tests")))$notes, 0L)

  # The groups have one value in each level: no level can be tested.
  need <- say("group-tests", "Site", test = list(groups = "Clinic"), disp = FALSE)$needs[[1]]
  expect_identical(need[c("step", "param", "box")], list(step = ".split", param = "by", box = "Split"))
  expect_match(need$message, "leaves nothing to compare: \"Clinic\" has one value in each level of \"Site\"|leaves no level of \"Site\" that can be analysed")
  expect_no_match(need$message, "`|turn it off")
  # (Said once, when the step beside it says the same.)
  expect_length(say("group-tests", "Site", test = list(groups = "Clinic"), disp = list(groups = "Clinic"))$needs, 1L)
  # Of a step beside the page's own, it says which.
  test <- say("ordination", "Site", test = list(groups = "Clinic"))$needs[[1]]
  expect_match(test$message, "This is of the box 'Distance test': turn it off to split the rest.", fixed = TRUE)
  expect_identical(split_run(op, "group-tests", list(by = "Site"), steps = list(test = list(groups = "Clinic"), disp = FALSE))$needs[[1]]$param, "by")
})
