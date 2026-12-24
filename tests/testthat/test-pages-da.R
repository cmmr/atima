# The pages of the area "Differential abundance" (`R/pages-da.R`): their
# controls from mieco's own descriptions, the design taken from the roles,
# and each page run end to end on the demo data, with the figure on three
# devices, the table, the Methods paragraph and R code that runs on its own.

da_run <- function (op, page, request = list(), image = NULL) {
  args <- list(page = page, request = request)
  if (!is.null(image)) args$image <- image
  resp <- op$post("/api/page/run", args)
  body <- response_json(resp)
  if (resp$status != 200L) stop("page run answered ", resp$status, ": ", body$error$message)
  body
}

# A request refused: a setting to change (`needs`, in mieco's words), or an
# error.
da_refused <- function (op, page, request = list()) {
  resp <- op$post("/api/page/run", list(page = page, request = request))
  body <- response_json(resp)
  if (resp$status == 200L) {
    expect_gt(length(body$needs), 0L)
    return (paste(vapply(body$needs, `[[`, "", "message"), collapse = " "))
  }
  expect_identical(resp$status, 400L)
  body$error$message
}

da_image <- function (op, body) file.path(op$temp, basename(body$image_url))

da_stored_file <- function (op) {
  row <- DBI::dbGetQuery(op$DB, paste(
    "SELECT b.file FROM sessions s JOIN drafts d ON d.draft_id = s.draft_id",
    "JOIN biom_files b ON b.biom_file_id = d.bf_id WHERE s.session_key = ?"), params = list(op$session$session_key))
  file.path(op$REQ$CONFIG$data_dir, "files", row$file)
}

# Run a page's R code on the stored file; the environment it ran in.
da_eval_code <- function (op, code) {
  code <- sub("rbiom::read_biom\\(\"[^\"]+\"\\)", sprintf("rbiom::read_biom(%s)", deparse(da_stored_file(op))), code)
  env  <- new.env()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  withCallingHandlers(eval(parse(text = code), envir = env), warning = function (w) invokeRestart("muffleWarning"))
  env
}

# A result table as a data frame of its columns.
da_table_df <- function (t) {
  cols <- unlist(t$columns)
  as.data.frame(stats::setNames(lapply(seq_along(cols), function (j) vapply(t$rows, function (r) {
    v <- r[[j]]; if (is.null(v)) NA_character_ else as.character(v) }, "")), cols), check.names = FALSE)
}

da_set_state <- function (op, ...) {
  resp <- op$post("/api/project/state", list(state = list(confirmed = TRUE, ...)))
  expect_identical(resp$status, 200L)
  invisible(response_json(resp))
}

da_hmp50 <- function () {
  biom <- withCallingHandlers(rbiom::hmp50, warning = function (w) {
    if (grepl("native encoding|translated to UTF-8", conditionMessage(w))) invokeRestart("muffleWarning") })
  biom_summary(biom)
}

da_state <- function (summary, ...) utils::modifyList(state_effective(list(), summary$detected), list(...), keep.null = TRUE)

da_step  <- function (schema, name) Filter(function (s) s$name == name, schema$steps)[[1]]
da_param <- function (step, name) Filter(function (p) p$name == name, step$params)[[1]]


#______________________________________________________________________________
# Test

test_that("Test: its controls are mieco's, recommended methods first, with the counts before rarefying", {

  summary <- da_hmp50()
  state   <- da_state(summary, roles = list(group = "Body Site", covariates = c("Age", "Sex")))

  expect_true("da-test" %in% built_pages())
  expect_match(page_unmet(page_def("da-test"), da_state(summary, roles = NULL)), "sample groups")

  schema <- page_schema("da-test", summary, state)
  expect_null(schema$unmet)
  expect_match(schema$preparation, "counts before rarefying")
  expect_no_match(schema$preparation, "rarefied to")

  test <- da_step(schema, "test")
  expect_identical(test$selector, "test")
  sel <- da_param(test, "test")
  expect_identical(sel$default, "linda")
  tiers <- vapply(sel$choices, `[[`, "", "tier")
  expect_identical(tiers, tiers[order(match(tiers, choice_tiers))])
  expect_true(all(vapply(sel$choices, function (ch) is_scalar_character(ch$use_when) && nzchar(ch$use_when), logical(1))))
  expect_setequal(vapply(sel$choices, `[[`, "", "id"), mieco::list_da_tests("id"))

  # Counts as they are, here on purpose: no method warns about depth. The
  # five body sites rule out the methods of two groups, in mieco's words.
  expect_false(any(vapply(sel$choices, function (ch) !is.null(ch$warn), logical(1))))
  off <- Filter(function (ch) !is.null(ch$disabled), sel$choices)
  expect_setequal(vapply(off, `[[`, "", "id"), c("edger_exact", "metagenomeseq"))
  for (ch in off) expect_match(ch$disabled, "exactly 2 levels", info = ch$id)

  # The roles: the groups, and the covariates as a model's adjustment.
  expect_identical(da_param(test, "groups")$default, "Body Site")
  expect_identical(da_param(test, "given")$default, c("Age", "Sex"))
  expect_false("term" %in% vapply(test$params, `[[`, "", "name"))

  # A method that compares one grouping takes no covariates, mieco says;
  # a model takes them.
  x <- page_resolve("da-test", list(steps = list(test = list(test = "da_wilcoxon"))), summary, state)
  expect_false(x$steps$test$params$given$active)
  expect_match(x$steps$test$params$given$why, "one variable")
  expect_true(page_resolve("da-test", list(), summary, state)$steps$test$params$given$active)

  # Each method's own controls, without the wrapper's.
  expect_true(all(c("zero_handling", "pseudocount") %in% vapply(test$methods$linda, `[[`, "", "name")))
  expect_true("norm" %in% vapply(test$methods$da_wilcoxon, `[[`, "", "name"))

  # The plots of every method's result: LinDA's volcano first, ANCOM's dot
  # chart and LEfSe's bars too.
  types <- vapply(schema$plots, `[[`, "", "type")
  expect_identical(types[[1]], "volcano")
  expect_true(all(c("effect", "ma", "forest", "rank", "dotchart", "bar") %in% types))
  expect_true(all(vapply(schema$plots, function (p) p$step == "test", logical(1))))

  # An argument that the plots of only some methods' results take says which.
  volcano <- Filter(function (p) p$type == "volcano", schema$plots)[[1]]
  shrunk  <- Filter(function (p) p$name == "shrunk", volcano$params)[[1]]
  expect_setequal(unlist(shrunk$methods), c("deseq2", "deseq2_lrt"))
  expect_null(Filter(function (p) p$name == "labels", volcano$params)[[1]]$methods)
})


test_that("Test: a method's control with one choice reaches the browser as a list (MaAsLin 2's analysis_method)", {

  summary <- da_hmp50()
  state   <- da_state(summary, roles = list(group = "Body Site"))
  sent    <- jsonlite::fromJSON(as.character(jsonlite::toJSON(
    page_schema_json(page_schema("da-test", summary, state)), null = "null")), simplifyVector = FALSE)

  test   <- da_step(sent, "test")
  method <- Filter(function (p) p$name == "analysis_method", test$methods$maaslin2)[[1]]
  expect_identical(method$choices, list("lm"))

  # Every choice control, of every method, has its choices as a list.
  params <- c(test$params, unlist(test$methods, recursive = FALSE))
  for (p in Filter(function (p) identical(p$type, "choice") && !is.null(p$choices), params))
    expect_true(is.list(p$choices), info = p$name)
})


test_that("Test: methods that need counts are unavailable for relative abundances, with the reason", {

  summary <- da_hmp50()
  props   <- da_state(summary, data_type = "proportions", preparation = list(depth = list(route = "as_is")))
  sel     <- da_param(da_step(page_schema("da-test", summary, utils::modifyList(props, list(roles = list(group = "Sex")))), "test"), "test")

  needs <- Filter(function (ch) identical(ch$input, "counts"), sel$choices)
  expect_true(all(c("deseq2", "edger", "dirmult_ttest") %in% vapply(needs, `[[`, "", "id")))
  for (ch in needs) expect_match(ch$disabled, "whole-number counts", info = ch$id)
  for (ch in Filter(function (ch) !identical(ch$input, "counts"), sel$choices)) expect_null(ch$disabled, info = ch$id)

  check <- function (t) check_page_request("da-test", list(steps = list(test = list(test = t))), summary,
    utils::modifyList(props, list(roles = list(group = "Sex"))))
  expect_match(check("deseq2")$needs[[1]]$message, "whole-number counts")
  expect_identical(check("linda")$steps$test$args$test, "linda")
})


test_that("Test: the design follows the method, from the roles", {

  summary <- da_hmp50()
  state   <- da_state(summary, roles = list(group = "Body Site", covariates = c("Age", "Sex")))
  args    <- function (t, given = list(), st = state)
    check_page_request("da-test", list(steps = list(test = c(list(test = t), given))), summary, st)$steps$test$args

  # A model method adjusts for the covariates; a method that compares one
  # grouping takes the groups alone.
  expect_identical(args("linda")[c("groups", "given")], list(groups = "Body Site", given = c("Age", "Sex")))
  expect_null(args("da_wilcoxon")$given)
  expect_identical(args("da_wilcoxon")$groups, "Body Site")

  # The subjects: a random intercept in a model built from parts, for the
  # methods that take one; the others adjust for the covariates.
  subj <- utils::modifyList(state, list(roles = list(subject = "BMI")))
  expect_identical(args("linda", st = subj)$formula, "~ `Body Site` + Age + Sex + (1 | BMI)")
  expect_null(args("linda", st = subj)$given)
  expect_identical(args("da_lm", st = subj)$formula, "~ `Body Site` + Age + Sex + (1 | BMI)")
  expect_identical(args("ancombc2", st = subj)$given, c("Age", "Sex"))
  expect_null(args("ancombc2", st = subj)$formula)
  expect_null(args("da_wilcoxon", st = subj)$formula)

  # The user's own model, or covariates, are kept as given.
  expect_identical(args("linda", list(formula = "~ `Body Site` * Age"), st = subj)$formula, "~`Body Site` * Age")
  expect_identical(args("linda", list(given = list("Age")), st = subj)$given, "Age")
  expect_null(args("linda", list(given = NULL))$given)

  # The plot: the result's own, falling back to its first when the method
  # changed under a plot that its result does not have.
  r <- check_page_request("da-test", list(steps = list(test = list(test = "ancom")), plot = list(step = "test", type = "volcano")), summary, state)
  expect_identical(r$plot[c("type", "fn", "kind")], list(type = "dotchart", fn = "plot_dotchart", kind = "ancom"))
  expect_match(r$plot$note, "no volcano plot")

  # The schema says which methods' results have a plot, so that the browser
  # does not ask for one the chosen method cannot draw.
  plots <- page_schema("da-test", summary, state)$plots
  dot   <- Filter(function (p) p$type == "dotchart", plots)[[1]]
  expect_true("ancom" %in% unlist(dot$methods))
  expect_false("linda" %in% unlist(dot$methods))
  expect_false("ancom" %in% unlist(Filter(function (p) p$type == "volcano", plots)[[1]]$methods))
  r <- check_page_request("da-test", list(steps = list(test = list(test = "da_wilcoxon")), plot = list(step = "test", type = "ma", args = list(covariate = "x", labels = 5))), summary, state)
  expect_identical(r$plot$args$labels, 5L)
  expect_null(r$plot$args$covariate)                                       # not an argument of this result's plot
  expect_error(check_page_request("da-test", list(plot = list(step = "test", type = "scatter")), summary, state), "scatter")
})


test_that("Test: a choice the method does not offer takes the default; one a rule refuses is a need of its control", {

  summary <- da_hmp50()
  state   <- da_state(summary, roles = list(group = "Body Site"))
  check   <- function (given) check_page_request("da-test", list(steps = list(test = given)), summary, state)

  # A `norm` kept from the Wilcoxon test, which offers CLR, when the method
  # is DESeq2, which does not: left out, and DESeq2's default runs.
  r <- check(list(test = "deseq2", norm = "clr"))
  expect_null(r$needs)
  expect_null(r$steps$test$args$norm)
  call <- step_call(page_def("da-test")$chain$test, list(test = "deseq2", norm = "clr"), list(), check_data(summary, state), NULL, state)
  expect_identical(call$dropped, "norm")
  expect_identical(check(list(test = "da_wilcoxon", norm = "clr"))$steps$test$args$norm, "clr")
  # As mieco matches them: by id or name, in any case, or the start of one id.
  p <- list(type = "choice", choices = list(list(id = "percent", name = "Percent"), list(id = "none", name = "None")))
  expect_true(choice_offered(p, "Percent"))
  expect_true(choice_offered(p, "perc"))
  expect_false(choice_offered(p, "clr"))
  expect_true(choice_offered(p, NULL))
  expect_identical(unoffered(list(c(list(name = "norm"), p)), list(norm = "clr", other = "x")), "norm")

  # MaAsLin 2 with a log transform refuses CLR: the need names `norm`, with
  # mieco's reason, once; mieco's answer marks both controls' choices.
  r <- check(list(test = "maaslin2", transform = "log", norm = "clr"))
  expect_identical(vapply(r$needs, `[[`, "", "param"), "norm")
  expect_match(r$needs[[1]]$message, "Normalization can't be Centered Log Ratio when Transform is log", fixed = TRUE)
  expect_identical(r$needs[[1]]$label, "Normalization")                    # MaAsLin 2's own name for it
  said <- page_resolve("da-test", list(steps = list(test = list(test = "maaslin2", transform = "log", norm = "clr"))), summary, state)
  expect_named(said$steps$test$choices$norm, "clr")
  expect_true(all(c("log", "logit", "ast") %in% names(said$steps$test$choices$transform)))
  expect_true("maaslin2" %in% names(said$steps$test$choices$test))
  # A value a rule refuses that no problem names is a need of its control.
  needs <- ruled_needs(list(), list(transform = list(log = "No log with CLR.")), list(transform = "log"), "transform")
  expect_identical(needs, list(list(param = "transform", message = "No log with CLR")))
  expect_identical(ruled_needs(list(list(param = NULL, message = "No log with CLR")), list(transform = list(log = "No log with CLR.")),
                               list(transform = "log"), "transform")[[1]]$param, "transform")
})


test_that("Test runs on the demo data: figures, table, Methods and R code that gives the same result", {

  op <- local_open_project()
  da_set_state(op, roles = list(group = list("Sex"), covariates = list("Age")))

  body <- da_run(op, "da-test")

  # The figure: LinDA's volcano.
  expect_identical(body$plot, list(step = "test", type = "volcano"))
  expect_gt(file.size(da_image(op, body)), 5000)
  expect_true(all(c("volcano", "effect", "ma", "forest", "rank") %in% unlist(body$plots[[1]]$types)))

  # The table: a row per feature and covariate.
  tab <- body$tables[[1]]
  expect_identical(tab$step, "test")
  expect_true(all(c("feature", "p_value", "p_adjusted", "reject") %in% unlist(tab$columns)))
  expect_gt(tab$n_rows, 100)

  # Methods: the counts as they are, LinDA, its references.
  expect_no_match(body$methods$text, "rarefied", ignore.case = TRUE)
  expect_match(body$methods$text, "LinDA")
  expect_true(any(grepl("Zhou", unlist(body$methods$references))))
  expect_identical(anyDuplicated(split_sentences(body$methods$text)), 0L)
  expect_match(body$preparation, "counts before rarefying")

  # The code names the method that ran, with the model from the roles.
  code <- body$code
  # (What mieco chose for an argument left to it, the pseudocount, is
  # written too, so the call may wrap.)
  expect_match(code, "linda\\(genera,\\s+formula = \"~Sex \\+ Age\",\\s+term = \"Sex\"")
  expect_no_match(code, "rarefy(", fixed = TRUE)
  expect_no_match(code, "da_test(", fixed = TRUE)
  expect_match(code, "plot_volcano(test", fixed = TRUE)

  env <- da_eval_code(op, code)
  got <- da_table_df(tab)
  ran <- as.data.frame(env$test)
  expect_identical(nrow(ran), tab$n_rows)
  # (The browser gets the first rows that fit in table_max_cells.)
  ran <- utils::head(ran, nrow(got))
  expect_identical(as.character(ran$feature), got$feature)
  expect_equal(signif(ran$p_value, 6), as.numeric(got$p_value), tolerance = 1e-6)

  # The same result, drawn as SVG and PDF, and its other plots, from the cache.
  n   <- length(list.files(file.path(op$REQ$CONFIG$data_dir, "cache", "atima"), pattern = "^step_"))
  svg <- da_run(op, "da-test", image = list(format = "svg", width = 600, height = 480))
  pdf <- da_run(op, "da-test", image = list(format = "pdf", width = 600, height = 480))
  expect_match(paste(readLines(da_image(op, svg), warn = FALSE), collapse = ""), "<svg")
  expect_identical(rawToChar(readBin(da_image(op, pdf), "raw", 5)), "%PDF-")
  for (type in c("effect", "ma", "forest", "rank")) {
    b <- da_run(op, "da-test", list(plot = list(step = "test", type = type)))
    expect_identical(b$plot$type, type)
    expect_gt(file.size(da_image(op, b)), 3000)
  }
  expect_identical(length(list.files(file.path(op$REQ$CONFIG$data_dir, "cache", "atima"), pattern = "^step_")), n)
})


test_that("Test runs other methods: a group method, ANCOM, ANCOM-BC2 and DESeq2, each with its own plots", {

  op <- local_open_project()
  da_set_state(op, roles = list(group = list("Body Site"), covariates = list("Age")))

  # A Wilcoxon test of two of the body sites, without the covariates.
  da_set_state(op, roles = list(group = list("Sex"), covariates = list("Age")))
  wil <- da_run(op, "da-test", list(steps = list(test = list(test = "da_wilcoxon"))))
  expect_match(wil$code, "da_wilcoxon\\(genera,\\s+groups = \"Sex\"")
  expect_no_match(wil$code, "Age", fixed = TRUE)
  expect_match(wil$methods$text, "Wilcoxon")
  env <- da_eval_code(op, wil$code)
  expect_equal(signif(env$test$p_value, 6), as.numeric(da_table_df(wil$tables[[1]])$p_value), tolerance = 1e-6)

  # ANCOM, whose result is a dot chart, asked for while the volcano was shown.
  anc <- da_run(op, "da-test", list(steps = list(test = list(test = "ancom")), plot = list(step = "test", type = "volcano")))
  expect_identical(anc$plot$type, "dotchart")
  expect_true(any(grepl("no volcano plot", unlist(anc$warnings))))
  expect_identical(unlist(anc$plots[[1]]$types), "dotchart")
  expect_gt(file.size(da_image(op, anc)), 3000)
  expect_match(anc$code, "plot_dotchart(test", fixed = TRUE)

  # ANCOM-BC2 with the covariate, and DESeq2 on the counts.
  bc2 <- da_run(op, "da-test", list(steps = list(test = list(test = "ancombc2"))))
  expect_match(bc2$code, "ancombc2(genera", fixed = TRUE)
  expect_match(bc2$code, "Age", fixed = TRUE)
  expect_true(any(grepl("Lin", unlist(bc2$methods$references))))

  des <- da_run(op, "da-test", list(steps = list(test = list(test = "deseq2"))))
  expect_true("dispersion" %in% unlist(des$plots[[1]]$types))
  disp <- da_run(op, "da-test", list(steps = list(test = list(test = "deseq2")), plot = list(step = "test", type = "dispersion")))
  expect_gt(file.size(da_image(op, disp)), 3000)
  env <- da_eval_code(op, des$code)
  expect_identical(nrow(as.data.frame(env$test)), des$tables[[1]]$n_rows)

  # A method that cannot run on these data says why, in mieco's words,
  # naming the control (mieco c761114: an input error of `norm`).
  msg <- da_refused(op, "da-test", list(steps = list(test = list(test = "da_wilcoxon", norm = "rle"))))
  expect_match(msg, "RLE normalization is undefined", fixed = TRUE)
  expect_match(msg, "('Transform' in the Differential abundance box)", fixed = TRUE)
})


#______________________________________________________________________________
# Sensitivity

test_that("Sensitivity: its controls, each method's settings to vary, and no wall without them", {

  summary <- da_hmp50()
  state   <- da_state(summary, roles = list(group = "Sex", covariates = c("Age")))
  schema  <- page_schema("sensitivity", summary, state)

  expect_true("sensitivity" %in% built_pages())
  expect_match(page_unmet(page_def("sensitivity"), da_state(summary, roles = NULL)), "sample groups")
  expect_match(schema$preparation, "counts before rarefying")

  sens <- da_step(schema, "sensitivity")
  expect_identical(sens$selector, "test")
  expect_identical(da_param(sens, "test")$default, "ancombc2")
  expect_identical(vapply(sens$params, `[[`, "", "name"), c("test", "crossed"))

  # The base run's design is the method's own arguments, from the roles.
  groups <- Filter(function (p) p$name == "groups", sens$methods$linda)[[1]]
  expect_identical(groups$default, "Sex")
  expect_true(groups$wired)

  # mieco offers only the methods with settings to vary (DESeq2 its size
  # factors); none is shown unavailable.
  ids <- vapply(da_param(sens, "test")$choices, `[[`, "", "id")
  expect_true(all(c("ancombc2", "linda", "maaslin2", "lefse", "dirmult_ttest", "deseq2") %in% ids))
  expect_false(any(c("indicator_species", "metagenomeseq_zig") %in% ids))
  for (ch in da_param(sens, "test")$choices) expect_null(ch$disabled, info = ch$id)

  # Each method's settings take several values, on show, and say so; the
  # others are the base run's, one value each.
  setting <- function (id, name) Filter(function (p) p$name == name, sens$methods[[id]])[[1]]
  pc <- setting("ancombc2", "pseudocount")
  expect_true(pc$vary)
  expect_null(pc$max_n)
  expect_identical(pc$tier, "main")
  expect_match(pc$tip, "varied over its usual values")
  expect_null(pc$when)
  expect_match(setting("ancombc2", "zeros")$tip, "Several values vary it[.]$")
  expect_true(setting("maaslin2", "zeros")$vary)
  expect_true(setting("dirmult_ttest", "scale_sd")$vary)
  expect_true(setting("deseq2", "norm")$vary)
  expect_null(setting("ancombc2", "alpha")$vary)
  expect_identical(setting("ancombc2", "alpha")$max_n, 1L)

  # A model method without `given` takes the covariates in a model built from parts.
  args <- check_page_request("sensitivity", list(), summary, state)$steps$sensitivity$args
  expect_identical(args[c("test", "groups", "formula")], list(test = "ancombc2", groups = "Sex", formula = "~ Sex + Age"))
  expect_null(check_page_request("sensitivity", list(steps = list(sensitivity = list(test = "da_wilcoxon"))), summary, state)$steps$sensitivity$args$formula)

  # Nothing to set for any method: with no setting varied, mieco varies its
  # default settings. Several values of a setting are accepted.
  for (id in c("maaslin2", "lefse", "deseq2")) {
    req <- check_page_request("sensitivity", list(steps = list(sensitivity = list(test = id))), summary, state)
    expect_length(req$needs, 0)
    expect_identical(req$steps$sensitivity$args$test, id)
  }
  maas <- check_page_request("sensitivity", list(steps = list(sensitivity = list(test = "maaslin2", zeros = c("mult", "czm")))), summary, state)$steps$sensitivity$args
  expect_identical(maas$zeros, c("mult", "czm"))
})


test_that("Sensitivity runs on the demo data with ANCOM-BC2, a Wilcoxon test and the Dirichlet-multinomial t-test", {

  op <- local_open_project()
  da_set_state(op, roles = list(group = list("Sex")))

  body <- da_run(op, "sensitivity")
  expect_identical(body$plot, list(step = "sensitivity", type = "heatmap"))
  expect_gt(file.size(da_image(op, body)), 5000)
  expect_setequal(unlist(body$plots[[1]]$types), c("heatmap", "curve"))

  tab <- body$tables[[1]]
  expect_true(all(c("feature", "run", "setting", "effect", "reject") %in% unlist(tab$columns)))

  # Methods: the base run's method and references, then the runs.
  expect_match(body$methods$text, "ANCOM-BC2|ANCOMBC2|bias correction", ignore.case = TRUE)
  expect_match(body$methods$text, "Sensitivity", ignore.case = TRUE)
  expect_true(any(grepl("Lin", unlist(body$methods$references))))

  # The code runs on its own, with the base run's groups and data.
  expect_match(body$code, "da_sensitivity\\(genera,\\s+test = \"ancombc2\"")
  expect_match(body$code, "groups = \"Sex\"", fixed = TRUE)
  expect_match(body$code, "data = biom", fixed = TRUE)
  env <- da_eval_code(op, body$code)
  ran <- as.data.frame(env$sensitivity)
  expect_identical(nrow(ran), tab$n_rows)
  shown <- da_table_df(tab)
  expect_identical(as.character(utils::head(ran, nrow(shown))$setting), shown$setting)

  # The curve, and SVG and PDF.
  curve <- da_run(op, "sensitivity", list(plot = list(step = "sensitivity", type = "curve")))
  expect_gt(file.size(da_image(op, curve)), 3000)
  svg <- da_run(op, "sensitivity", image = list(format = "svg", width = 600, height = 480))
  pdf <- da_run(op, "sensitivity", image = list(format = "pdf", width = 600, height = 480))
  expect_match(paste(readLines(da_image(op, svg), warn = FALSE), collapse = ""), "<svg")
  expect_identical(rawToChar(readBin(da_image(op, pdf), "raw", 5)), "%PDF-")

  # Other methods: a Wilcoxon test over pseudocounts, and the
  # Dirichlet-multinomial t-test over scale uncertainties.
  wil <- da_run(op, "sensitivity", list(steps = list(sensitivity = list(test = "da_wilcoxon", pseudocount = c(0.5, 1)))))
  expect_match(wil$code, "da_sensitivity\\(genera,\\s+test = \"da_wilcoxon\"")
  expect_match(wil$methods$text, "Wilcoxon")
  env <- da_eval_code(op, wil$code)
  expect_identical(nrow(as.data.frame(env$sensitivity)), wil$tables[[1]]$n_rows)

  dir <- da_run(op, "sensitivity", list(steps = list(sensitivity = list(test = "dirmult_ttest", scale_sd = c(0, 0.5)))))
  expect_match(dir$code, "scale_sd = c(0, 0.5)", fixed = TRUE)
  expect_no_match(dir$code, "pseudocount", fixed = TRUE)
  expect_gt(file.size(da_image(op, dir)), 3000)

  # MaAsLin 2 takes no pseudocount: its zero replacements are varied
  # instead, chosen in a multiple choice.
  maas <- da_run(op, "sensitivity", list(steps = list(sensitivity = list(test = "maaslin2", zeros = c("mult", "czm")))))
  expect_match(maas$code, "da_sensitivity\\(genera,\\s+test = \"maaslin2\"")
  expect_true(any(grepl("^zeros = ", da_table_df(maas$tables[[1]])$setting)))
})


#______________________________________________________________________________
# Log ratios

test_that("Log ratios: the function is a choice, and the features come from a ranking unless chosen", {

  summary <- da_hmp50()
  state   <- da_state(summary, roles = list(group = "Sex"))
  schema  <- page_schema("log-ratios", summary, state)

  expect_true("log-ratios" %in% built_pages())
  expect_identical(vapply(schema$steps, `[[`, "", "name"), c("ranking", "ratio"))
  expect_identical(schema$result, "ratio")

  # log_ratio() or balance(), named as their help pages name them.
  ratio <- da_step(schema, "ratio")
  expect_identical(ratio$selector, "method")
  method <- da_param(ratio, "method")
  expect_identical(method$default, "log_ratio")
  expect_identical(vapply(method$choices, `[[`, "", "id"), c("log_ratio", "balance"))
  expect_identical(vapply(method$choices, `[[`, "", "name"), c("Log Ratio of Summed Abundances", "Isometric Log-Ratio Balance"))
  for (ch in method$choices) expect_true(nzchar(ch$use_when), info = ch$id)
  expect_match(da_param(ratio, "numerator")$wired_note, "log_ratio_features")

  # The controls both functions describe alike are the step's; each one's
  # own pseudocount is its own, both "auto" (mieco e9f7437: log_ratio()
  # adds none unless a numerator or denominator sums to 0, then half the
  # smallest value above zero to every sample).
  expect_false("pseudocount" %in% vapply(ratio$params, `[[`, "", "name"))
  pc <- lapply(ratio$methods, function (m) Filter(function (p) p$name == "pseudocount", m)[[1]])
  expect_identical(pc$log_ratio$default, "auto")
  expect_identical(pc$balance$default, "auto")

  # A ranking needs effects with a direction.
  sel <- da_param(da_step(schema, "ranking"), "test")$choices
  expect_match(Filter(function (ch) ch$id == "ancom", sel)[[1]]$disabled, "no effect with a direction")
  expect_null(Filter(function (ch) ch$id == "linda", sel)[[1]]$disabled)

  # The plots: the ratio's, then the ranking's.
  expect_identical(paste(schema$plots[[1]]$step, schema$plots[[1]]$type), "ratio log_ratio")
  expect_true("ranking rank" %in% vapply(schema$plots, function (p) paste(p$step, p$type), ""))

  # Left empty, both sides are worked out; a side the user chose (a genus:
  # atima's rank) is kept.
  r <- check_page_request("log-ratios", list(), summary, state)
  expect_identical(r$needed, c("ranking", "ratio"))
  expect_identical(r$steps$ratio$derive, c("numerator", "denominator"))
  expect_identical(r$plot$args$groups, "Sex")
  r <- check_page_request("log-ratios", list(steps = list(ratio = list(method = "balance", numerator = list(as.character(summary$taxa$Genus[[1]]))))), summary, state)
  expect_identical(r$steps$ratio[c("fn", "derive")], list(fn = "balance", derive = "denominator"))
  expect_null(r$steps$ratio$args$method)
  expect_match(check_page_request("log-ratios", list(steps = list(ratio = list(numerator = list("No such feature")))), summary, state)$needs[[1]]$message, "No such feature")
  expect_error(check_page_request("log-ratios", list(steps = list(ratio = list(method = "clr"))), summary, state), "method")
})


test_that("Log ratios: the functions' names come from mieco's man/ when its installed help cannot be read", {

  # mieco loaded from a source checkout with pkgload has no installed help
  # that tools::Rd_db() can read.
  real <- tools::Rd_db
  local_mocked_bindings(.package = "tools", Rd_db = function (package, dir, ...) {
    if (missing(dir)) stop("installed help of package 'mieco' is corrupt")
    real(dir = dir, ...)
  })
  before <- schema_env[['mieco_rd']]
  withr::defer(schema_env[['mieco_rd']] <- before)
  schema_env[['mieco_rd']] <- NULL

  # The page's schema all the same: without a man/ to read either (the
  # installed package has none), each function's name is its title.
  summary <- da_hmp50()
  schema  <- page_schema("log-ratios", summary, da_state(summary, roles = list(group = "Sex")))
  expect_identical(vapply(da_param(da_step(schema, "ratio"), "method")$choices, `[[`, "", "name"), c("log_ratio", "balance"))
  expect_identical(fn_help("balance"), list(title = "balance", use_when = ""))
  expect_length(mieco_rd_db(withr::local_tempdir()), 0L)

  # The checkout's man/: its help pages.
  checkout <- withr::local_tempdir()
  dir.create(file.path(checkout, "man"))
  writeLines(c("Package: mieco", "Version: 0.1.0"), file.path(checkout, "DESCRIPTION"))
  writeLines(c("\\name{log_ratio}", "\\alias{log_ratio}", "\\title{Log Ratio of Summed Abundances}",
               "\\description{The log of one sum over another. More.}"), file.path(checkout, "man", "log_ratio.Rd"))
  expect_length(mieco_rd_db(checkout), 1L)
  schema_env[['mieco_rd']] <- mieco_rd_db(checkout)
  expect_identical(fn_help("log_ratio"), list(title = "Log Ratio of Summed Abundances", use_when = "The log of one sum over another."))
})


test_that("Log ratios of a project of five features take two of each end; of a ranking of one, the page says what to choose", {

  # log_ratio_features() takes five of each end unless asked for fewer, and
  # five features ranked have two.
  counts <- withr::with_seed(1, matrix(stats::rpois(60, 40), nrow = 12, dimnames = list(sprintf("S%02d", 1:12), sprintf("F%d", 1:5))))
  biom   <- rbiom::as_rbiom(list(counts = t(counts), metadata = data.frame(.sample = rownames(counts), Arm = rep(c("a", "b"), 6))))
  file   <- withr::local_tempfile(fileext = ".biom")
  rbiom::write_biom(biom, file, format = "json")
  op <- local_open_project()
  expect_identical(op$upload(file, "five.biom")$status, 200L)
  set_roles(op, list(group = "Arm"))

  body <- page_run(op, "log-ratios")
  expect_null(body$needs)
  expect_match(body$code, "numerator = c\\(\"F[0-9]\", \"F[0-9]\"\\),")
  expect_match(body$code, "denominator = c\\(\"F[0-9]\", \"F[0-9]\"\\),")
  # log_ratio()'s "auto" pseudocount: 0, as no sample's sum is 0; said so.
  expect_match(body$code, "pseudocount = 0)", fixed = TRUE)

  # A ranking that has too few for even one of each end: what to choose,
  # in mieco's words, not a failed run.
  local_mocked_bindings(.package = "mieco", log_ratio_features = function (x, n = 5L, ...)
    mieco:::stop_input(sprintf("`n` must be at most 0: 1 feature is ranked (n = %d)", n), arg = "n"))
  body <- page_run(op, "log-ratios")
  expect_length(body$needs, 1L)
  expect_identical(c(body$needs[[1]]$step, body$needs[[1]]$param), c("ratio", "numerator"))
  # How many of each end is mieco's to choose ("auto"): atima no longer
  # asks again with fewer.
  expect_match(body$needs[[1]]$message, "1 feature is ranked (n = 5). Choose them yourself", fixed = TRUE)
})


test_that("Log ratios run on the demo data: of a ranking's ends, of chosen features, and as a balance", {

  op <- local_open_project()
  da_set_state(op, roles = list(group = list("Body Site")), preparation = list(rank = "Genus"))

  body <- da_run(op, "log-ratios")
  expect_identical(body$plot, list(step = "ratio", type = "log_ratio"))
  expect_gt(file.size(da_image(op, body)), 5000)
  expect_identical(vapply(body$plots, `[[`, "", "step"), c("ratio", "ranking"))

  # A value per sample.
  tab <- body$tables[[1]]
  expect_identical(unlist(tab$columns), c("sample", "log_ratio"))
  expect_identical(tab$n_rows, 50L)

  # The code runs on its own, with the features worked out written out.
  expect_match(body$code, "<- linda(genera", fixed = TRUE)
  expect_match(body$code, "<- log_ratio(genera,", fixed = TRUE)
  expect_match(body$code, "numerator = c(", fixed = TRUE)
  expect_match(body$code, "plot_log_ratio(ratio, groups = \"Body Site\", data = biom)", fixed = TRUE)
  expect_match(body$methods$text, "LinDA")
  expect_match(body$methods$text, "The log ratio of the summed abundances of two sets of features was computed for each sample")
  env <- da_eval_code(op, body$code)
  shown <- suppressWarnings(vapply(tab$rows, function (r) as.numeric(r[[2]] %||% NA), 0))   # NA for a sum of 0
  expect_equal(unname(signif(as.numeric(env$ratio), 6)), shown, tolerance = 1e-6)

  # The features those ends are.
  sel <- mieco::log_ratio_features(env$ranking)
  expect_setequal(attr(env$ratio, "numerator"), sel$numerator)
  expect_setequal(attr(env$ratio, "denominator"), sel$denominator)

  # The ranking, drawn; SVG and PDF.
  rank <- da_run(op, "log-ratios", list(plot = list(step = "ranking", type = "rank")))
  expect_gt(file.size(da_image(op, rank)), 3000)
  svg <- da_run(op, "log-ratios", image = list(format = "svg", width = 600, height = 480))
  pdf <- da_run(op, "log-ratios", image = list(format = "pdf", width = 600, height = 480))
  expect_match(paste(readLines(da_image(op, svg), warn = FALSE), collapse = ""), "<svg")
  expect_identical(rawToChar(readBin(da_image(op, pdf), "raw", 5)), "%PDF-")

  # Chosen features, as a balance, ranked by a Wilcoxon test instead.
  genera <- unlist(op$BIOM$taxa$Genus)
  bal <- da_run(op, "log-ratios", list(steps = list(
    ranking = list(test = "da_wilcoxon"),
    ratio   = list(method = "balance", numerator = list(genera[[1]], genera[[2]]), denominator = list(genera[[3]])))))
  expect_match(bal$code, "balance(genera", fixed = TRUE)
  expect_match(bal$code, "<- da_wilcoxon(genera", fixed = TRUE)
  expect_identical(unlist(bal$tables[[1]]$columns), c("sample", "balance"))
  env <- da_eval_code(op, bal$code)
  expect_identical(attr(env$ratio, "numerator"), c(genera[[1]], genera[[2]]))
  expect_identical(attr(env$ratio, "denominator"), genera[[3]])

  # Only the numerator chosen: the denominator from the ranking's low end, without it.
  one <- da_run(op, "log-ratios", list(steps = list(ratio = list(numerator = list(genera[[1]])))))
  env <- da_eval_code(op, one$code)
  expect_identical(attr(env$ratio, "numerator"), genera[[1]])
  expect_false(genera[[1]] %in% attr(env$ratio, "denominator"))
})


test_that("LEfSe tests every clade of the taxonomy by default, and draws its cladogram first", {

  summary <- da_hmp50()
  state   <- da_state(summary, roles = list(group = "Sex"))
  args    <- function (given = list(), st = state, page = "da-test", step = "test")
    check_page_request(page, list(steps = stats::setNames(list(c(list(test = "lefse"), given)), step)), summary, st)$steps[[step]]$args

  # mieco's `taxonomy`, which only an R caller gives, also takes TRUE (the
  # taxonomy the rbiom object holds): a yes/no on the page, on by default.
  schema <- page_schema("da-test", summary, state)
  sw     <- Find(function (p) p$name == "taxonomy", da_step(schema, "test")$methods$lefse)
  expect_identical(sw[c("type", "default", "switch", "label")], list(type = "logical", default = TRUE, switch = TRUE, label = "Test every clade"))
  expect_null(sw$off)
  expect_match(sw$tip, "cladogram")
  expect_identical(switch_names(), "taxonomy")

  # On: atima passes TRUE itself; off, nothing; other methods never.
  expect_true(args()$taxonomy)
  expect_null(args(list(taxonomy = FALSE))$taxonomy)
  expect_true(args(list(taxonomy = TRUE))$taxonomy)
  expect_null(check_page_request("da-test", list(steps = list(test = list(test = "linda"))), summary, state)$steps$test$args$taxonomy)
  # Not on the Sensitivity page.
  expect_null(Find(function (p) p$name == "taxonomy", da_step(page_schema("sensitivity", summary, state), "sensitivity")$methods$lefse))
  expect_null(args(page = "sensitivity", step = "sensitivity")$taxonomy)

  # The features summed to a rank hold no taxonomy: off, with why; and a
  # project without a taxonomy has none to test.
  # A rank the user chose (not atima's: `rank_auto`).
  genus <- utils::modifyList(state, list(preparation = list(rank = "Genus")), keep.null = TRUE)
  attr(genus, "rank_auto") <- FALSE
  sw    <- Find(function (p) p$name == "taxonomy", da_step(page_schema("da-test", summary, genus), "test")$methods$lefse)
  expect_false(sw$default)
  expect_match(sw$off, "summed to Genus")
  expect_null(args(st = genus)$taxonomy)
  bare <- summary
  bare$ranks <- list(".otu")
  sw <- Find(function (p) p$name == "taxonomy", da_step(page_schema("da-test", bare, da_state(bare, roles = list(group = "Sex"))), "test")$methods$lefse)
  expect_match(sw$off, "no taxonomy")

  # The cladogram is the switch's: the browser does not ask for it with
  # the switch off; the switch is on show, a method's control as it is.
  tree <- Find(function (p) p$type == "tree", schema$plots)
  expect_identical(tree$switch, "taxonomy")
  expect_null(Find(function (p) p$type == "bar", schema$plots)$switch)
  expect_identical(Find(function (p) p$name == "taxonomy", da_step(schema, "test")$methods$lefse)$tier, "main")
})


test_that("LEfSe on every clade runs on the demo data: the cladogram first, its layout, and code that is what ran", {

  op <- local_open_project()
  da_set_state(op, roles = list(group = list("Sex")))

  body <- da_run(op, "da-test", list(steps = list(test = list(test = "lefse"))))
  expect_identical(body$plot, list(step = "test", type = "tree"))
  expect_identical(unlist(body$plots[[1]]$types), c("tree", "bar"))
  expect_gt(file.size(da_image(op, body)), 5000)
  # A row per clade: names joined by "|".
  tab <- body$tables[[1]]
  expect_true(all(c("rank", "clade") %in% unlist(tab$columns)))
  expect_match(body$code, "lefse\\(biom,[^)]*taxonomy = TRUE", perl = TRUE)
  expect_match(body$code, "plot_tree(test", fixed = TRUE)
  env <- da_eval_code(op, body$code)
  expect_identical(nrow(as.data.frame(env$test)), tab$n_rows)

  # Another layout; the bars.
  lay <- da_run(op, "da-test", list(steps = list(test = list(test = "lefse")), plot = list(step = "test", type = "tree", args = list(layout = "rectangular"))))
  expect_identical(lay$plot$type, "tree")
  bar <- da_run(op, "da-test", list(steps = list(test = list(test = "lefse")), plot = list(step = "test", type = "bar")))
  expect_identical(bar$plot$type, "bar")

  # Off: the features, the bars only; a cladogram asked for is drawn as bars.
  off <- da_run(op, "da-test", list(steps = list(test = list(test = "lefse", taxonomy = FALSE)), plot = list(step = "test", type = "tree")))
  expect_identical(off$plot$type, "bar")
  expect_identical(unlist(off$plots[[1]]$types), "bar")
  expect_no_match(off$code, "taxonomy", fixed = TRUE)
})


test_that("Test: corncob's two models, of abundance and of variability", {

  op <- local_open_project()
  da_set_state(op, roles = list(group = list("Body Site")), preparation = list(rank = "Genus"))

  own <- Filter(function (s) s$name == "test", page_schema_of(op, "da-test")$steps)[[1]]$methods$corncob
  own <- stats::setNames(own, vapply(own, `[[`, "", "name"))
  expect_true(all(c("phi_formula", "lrt", "variability", "n_draws", "seed", "alpha", "p_adjust") %in% names(own)))
  # The second model is a choice: the first one, none, or columns.
  expect_identical(own$phi_formula[c("type", "label", "none")], list(type = "columns", label = "Variability model", none = "Same as the abundance model"))
  expect_identical(own$phi_formula$constant, list(value = "~ 1", label = "None: the same in every sample"))
  expect_match(own$n_draws$slow, "Bootstrap draws are slow", fixed = TRUE)

  run  <- function (..., plot = list()) r5_run(op, "da-test", list(steps = list(test = list(test = "corncob", ...)), plot = plot))
  body <- expect_page_works(op, "da-test", list(steps = list(test = list(test = "corncob"))))
  expect_identical(vapply(body$plots[[1]]$types, identity, ""), c("volcano", "ma", "forest", "rank"))
  expect_match(body$code, "corncob(genera, groups = \"Body Site\", data = biom)", fixed = TRUE)
  expect_true("reason" %in% unlist(body$tables[[1]]$columns))
  expect_true(any(grepl("^Martin", body$methods$references)))

  expect_match(run(phi_formula = "~ 1")$code, "phi_formula = \"~1\"", fixed = TRUE)
  body <- run(phi_formula = list("Sex", "Body Site"), variability = TRUE, plot = list(type = "forest", args = list(model = "variability")))
  expect_match(body$code, "phi_formula = \"~ Sex + `Body Site`\"", fixed = TRUE)
  expect_match(body$code, "plot_forest(test, model = \"variability\")", fixed = TRUE)
  expect_true(all(c("estimate", "phi_estimate", "phi_p_adjusted") %in% unlist(body$tables[[1]]$columns)))
  covariates <- unlist(body$plots[[1]]$choices$covariate)
  body <- run(variability = TRUE, plot = list(type = "volcano", args = list(covariate = covariates[[2]])))
  expect_match(body$code, "covariate = ", fixed = TRUE)

  # What to change, in the page's words.
  needs <- run(phi_formula = "~ 1", variability = TRUE)$needs
  expect_identical(needs[[1]]$param, "phi_formula")
  expect_match(needs[[1]]$message, "Variability model can't be \"None: the same in every sample\" when Test variability is TRUE", fixed = TRUE)
  needs <- run(plot = list(type = "volcano", args = list(model = "variability")))$needs
  expect_identical(needs[[1]]$param, "model")
  expect_match(needs[[1]]$message, "no tests of variability to plot", fixed = TRUE)
  # An argument that mieco names in an error of its own has the control's label.
  expect_match(needs[[1]]$message, "'Test variability' turned on", fixed = TRUE)

  # Its effects are log odds ratios: neither the description nor mieco's
  # axis calls them fold changes alone.
  volcano <- Filter(function (p) p$type == "volcano", page_schema_of(op, "da-test")$plots)[[1]]
  expect_match(volcano$describe, "log odds ratio", fixed = TRUE)
  args <- stats::setNames(volcano$params, vapply(volcano$params, `[[`, "", "name"))
  expect_match(args$covariate$tip, "Which covariate's effects to plot", fixed = TRUE)
  # The model drawn is one of corncob's, or one of MaAsLin 3's.
  expect_identical(lapply(args$model$choices_by[c("corncob", "maaslin3")], unlist),
                   list(corncob = c("abundance", "variability"), maaslin3 = c("abundance", "prevalence")))
  expect_setequal(unlist(args$model$choices), c("abundance", "prevalence", "variability"))

  # Sensitivity: whether modelling the variability changes the calls.
  body <- r5_run(op, "sensitivity", list(steps = list(sensitivity = list(test = "corncob"))))
  expect_null(body$needs)
  expect_match(body$code, "test = \"corncob\"", fixed = TRUE)
  col <- match("parameter", unlist(body$tables[[1]]$columns))
  expect_true("phi_formula" %in% unlist(lapply(body$tables[[1]]$rows, function (r) r[[col]])))
})


test_that("Test: radEmu tests the groups, by subject, with the covariates adjusted for", {

  op <- local_r5_project(roles = list(subject = "Subject", group = list("Arm"), covariates = list("Age", "Sex")), preparation = list(rank = "Phylum"))
  test <- Filter(function (s) s$name == "test", page_schema_of(op, "da-test")$steps)[[1]]
  own  <- stats::setNames(test$methods$rademu, vapply(test$methods$rademu, `[[`, "", "name"))

  # Its name, its cost, and what its controls say.
  row <- Filter(function (ch) ch$id == "rademu", Filter(function (p) p$name == "test", test$params)[[1]]$choices)[[1]]
  expect_identical(row$short, "radEmu")
  expect_identical(vapply(own[c("subjects", "score_tests", "penalize", "constraint_param")], `[[`, "", "tier"),
                   c(subjects = "main", score_tests = "main", penalize = "more", constraint_param = "more"))
  expect_match(own$score_tests$slow, "Score tests are slow", fixed = TRUE)
  expect_match(own$score_tests$hint, "Wald tests, which find too many differences in small samples", fixed = TRUE)
  expect_match(own$penalize$tip, "absent from a group finite", fixed = TRUE)
  # The subjects are its own default: they would make a t-test a paired one.
  subjects <- function (id) Filter(function (p) p$name == "subjects", test$methods[[id]])[[1]]$default
  expect_identical(own$subjects$default, "Subject")
  expect_null(subjects("da_ttest"))
  expect_null(subjects("da_wilcoxon"))
  expect_no_match(r5_run(op, "da-test", list(steps = list(test = list(test = "da_ttest"))))$code, "Subject", fixed = TRUE)

  run  <- function (..., plot = list()) r5_run(op, "da-test", list(steps = list(test = list(test = "rademu", ...)), plot = plot))
  body <- expect_page_works(op, "da-test", list(steps = list(test = list(test = "rademu"))))
  expect_identical(unlist(body$plots[[1]]$types), c("forest", "volcano", "ma", "rank"))
  expect_identical(body$plot$type, "forest")
  # Only the groups are tested: a covariate has its estimate and no p-value.
  expect_match(body$code, "score_tests = \"Arm\"", fixed = TRUE)
  expect_match(body$code, "subjects = \"Subject\"", fixed = TRUE)
  rows <- r5_rows(body$tables[[1]])
  expect_true(all(is.na(rows$p_value[rows$covariate == "Age"])))
  expect_true(any(!is.na(rows$p_value[rows$covariate == "Armtreated"])))
  expect_true(all(is.finite(rows$estimate[rows$covariate == "Age"])))
  expect_true(any(grepl("^Clausen", body$methods$references)))
  # The figures of one show its estimates, and say so; a volcano, which needs
  # p-values, is refused by mieco: what to change on this page.
  for (type in c("forest", "ma", "rank")) expect_null(run(plot = list(type = type, args = list(covariate = "Age")))$needs)
  need <- run(plot = list(type = "volcano", args = list(covariate = "Age")))$needs[[1]]
  expect_identical(need[c("step", "param")], list(step = "plot", param = "covariate"))
  expect_match(need$message, "\"Age\" was not tested, so it has no p-values to plot: the score tests were of 'Armtreated' only. To test it, choose its column under Groups", fixed = TRUE)
  expect_no_match(need$message, "rademu()", fixed = TRUE)
  # The answer has the covariates to choose from, though nothing was drawn.
  expect_identical(unlist(run(plot = list(type = "volcano", args = list(covariate = "Age")))$choices$test$covariate), c("Armtreated", "Age", "SexMale"))
  # The covariate drawn when none is chosen is the one tested.
  expect_null(run(plot = list(type = "volcano"))$needs)

  # Off: Wald tests, of every covariate.
  body <- run(score_tests = FALSE, plot = list(type = "volcano", args = list(covariate = "Age")))
  expect_null(body$needs)
  expect_match(body$code, "score_tests = FALSE", fixed = TRUE)
  # A model of the user's own is tested whole; without covariates, so is mieco's default.
  expect_no_match(run(formula = "~ Arm * Age")$code, "score_tests", fixed = TRUE)
  expect_identical(score_tests_groups(list(groups = "Arm"), "score_tests", list()), list(groups = "Arm"))
  expect_identical(score_tests_groups(list(groups = "Arm", given = "Age"), "alpha", list()), list(groups = "Arm", given = "Age"))
  expect_match(run(penalize = FALSE, constraint_param = 1)$code, "penalize = FALSE", fixed = TRUE)

  # What its effects are, in its own descriptions.
  plots <- Filter(function (p) "rademu" %in% names(p$describe_by), page_schema_of(op, "da-test")$plots)
  expect_setequal(vapply(plots, `[[`, "", "type"), c("forest", "volcano", "ma", "rank"))
  for (p in plots) {
    expect_match(p$describe_by$rademu, "natural log fold difference", fixed = TRUE)
    expect_no_match(p$describe_by$rademu, "odds ratio")
  }
  expect_match(Filter(function (p) p$type == "forest", plots)[[1]]$describe_by$rademu, "The intervals are of the Wald test and the p-values, unless Score tests is turned off, of score tests", fixed = TRUE)
  expect_match(plot_descriptions_by("log-ratios", "ranking", "rank")[["rademu"]], "typical feature", fixed = TRUE)

  # Sensitivity: how the typical feature is worked out.
  body <- r5_run(op, "sensitivity", list(steps = list(sensitivity = list(test = "rademu"))))
  expect_null(body$needs)
  expect_match(body$code, "score_tests = \"Arm\"", fixed = TRUE)
  rows <- r5_rows(body$tables[[1]])
  expect_true("constraint_param" %in% rows$parameter)
  # Of a covariate that was adjusted for and not tested: no heat map of its
  # decisions, which mieco refuses and the page words; curves of its estimates.
  of   <- function (type) r5_run(op, "sensitivity", list(steps = list(sensitivity = list(test = "rademu")), plot = list(type = type, args = list(covariate = "Age"))))
  need <- of("heatmap")$needs[[1]]
  expect_identical(need[c("step", "param")], list(step = "plot", param = "covariate"))
  expect_match(need$message, "\"Age\" was not tested, so no run has a decision to show", fixed = TRUE)
  expect_match(need$message, "To test it, choose its column under Groups, turn off Score tests, or give the model under Model", fixed = TRUE)
  expect_no_match(need$message, "da_sensitivity|score_tests")
  expect_null(of("curve")$needs)
})
