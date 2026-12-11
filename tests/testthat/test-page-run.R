# Running an analysis page (REVAMP.md, "Running a page"): the preparation
# shared by every step, the chain of mieco calls, the cache, the figure on
# three devices, and what comes back: the table, the Methods text, the R
# code and the warnings.

# The entries in the worker cache whose keys start with `prefix`.
cache_keys <- function (op, prefix) {
  dir <- file.path(op$REQ$CONFIG$data_dir, "cache", "atima")
  sub("\\.[a-z]+$", "", grep(paste0("^", prefix, "_"), list.files(dir), value = TRUE))
}

run_page <- function (op, request = list(), image = NULL, page = "ordination") {
  args <- list(page = page, request = request)
  if (!is.null(image)) args$image <- image
  resp <- op$post("/api/page/run", args)
  body <- response_json(resp)
  if (resp$status != 200L) stop("page run answered ", resp$status, ": ", body$error$message)
  body
}

image_file <- function (op, body) file.path(op$temp, basename(body$image_url))

# The stored file the open session's draft holds.
stored_file <- function (op) {
  row <- DBI::dbGetQuery(op$DB, paste(
    "SELECT b.file FROM sessions s JOIN drafts d ON d.draft_id = s.draft_id",
    "JOIN biom_files b ON b.biom_file_id = d.bf_id WHERE s.session_key = ?"), params = list(op$session$session_key))
  file.path(op$REQ$CONFIG$data_dir, "files", row$file)
}


test_that("a page runs its chain on counts, and says what it did", {

  op <- local_open_project()

  # hmp50: counts, rarefied to the detected depth until the user says otherwise.
  expect_identical(op$BIOM$state$data_type, "counts")
  expect_identical(op$BIOM$state$preparation$depth$route, "rarefy")

  body <- run_page(op, list(steps = list(dist = list(metric = "jaccard"), test = list(groups = "Body Site"))))

  # The figure: a PNG in the session's directory, as large as was asked.
  expect_identical(body$image$format, "png")
  expect_match(body$image_url, "\\.png$")
  file <- image_file(op, body)
  expect_true(file.exists(file))
  expect_gt(file.size(file), 5000)
  expect_identical(body$plot$step, "ord")
  expect_identical(body$plot$type, "scatter")

  # The plots each drawn result has: the ordination's and the test's.
  steps <- vapply(body$plots, `[[`, "", "step")
  expect_identical(steps, c("ord", "test"))
  expect_true("scatter" %in% unlist(body$plots[[1]]$types))
  expect_true(all(vapply(body$plots, function (p) nzchar(p$title), logical(1))))

  # A table for each drawn step: the coordinates, and the test.
  titles <- vapply(body$tables, `[[`, "", "step")
  expect_identical(titles, c("ord", "test"))
  ord <- body$tables[[1]]
  expect_identical(ord$n_rows, length(ord$rows))
  expect_gte(ord$n_rows, 40)
  expect_identical(ord$columns[[1]], "sample")
  test <- body$tables[[2]]
  expect_true(any(grepl("^p", unlist(test$columns))))

  # Methods: what atima did (kept samples, rarefying), then mieco's
  # sentences, each once, with the references.
  text <- body$methods$text
  expect_match(text, "rarefied", ignore.case = TRUE)
  expect_match(text, "Jaccard")
  expect_match(text, "PERMANOVA|permutational", ignore.case = TRUE)
  sentences <- split_sentences(text)
  expect_identical(anyDuplicated(sentences), 0L)
  expect_gt(length(body$methods$references), 0)

  # The R code: mieco's functions as they ran, from the file at its address.
  code <- body$code
  expect_match(code, "library(mieco)", fixed = TRUE)
  expect_match(code, "rbiom::read_biom(\"http://localhost:8080/", fixed = TRUE)
  # Prepared with rbiom, the rbiom object handed to mieco: the script is
  # what ran (`prepare_table()`).
  expect_match(code, "\nbiom <- rbiom::rarefy(biom, depth = 1183)\n", fixed = TRUE)
  expect_match(code, "genera <- count_rollup(biom, \"Genus\")", fixed = TRUE)   # the rank atima chose
  expect_match(code, "jaccard(genera)", fixed = TRUE)
  expect_match(code, "pcoa(dist, n_axes = 2)", fixed = TRUE)    # the page's two axes
  expect_match(code, "permanova(dist, groups = \"Body Site\", data = biom)", fixed = TRUE)
  expect_match(code, "plot_scatter(ord, groups = \"Body Site\", data = biom)", fixed = TRUE)
  expect_no_match(code, "metadata|parts|keep_samples|feature_rank|droplevels")
  expect_no_match(code, "beta_div|dist_ord|dist_test")       # the methods that ran, not the wrappers
  expect_true(is.list(body$warnings) || is.character(body$warnings))

  # The code runs, on the same file, and gives the same ordination.
  code <- sub("rbiom::read_biom\\(\"[^\"]+\"\\)", sprintf("rbiom::read_biom(%s)", deparse(stored_file(op))), code)
  env  <- new.env()
  pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
  # rbiom 3.1.0 warns about the encoding of the path of an HDF5 file it reads.
  withCallingHandlers(eval(parse(text = code), envir = env), warning = function (w) {
    if (grepl("native encoding|translated to UTF-8", conditionMessage(w))) invokeRestart("muffleWarning") })
  expect_equal(unname(unclass(env$ord)[order(rownames(env$ord)), 1:2]),
    unname(as.matrix(do.call(rbind, lapply(ord$rows, function (r) unlist(r[2:3]))))[order(vapply(ord$rows, `[[`, "", 1)), ]),
    tolerance = 1e-6, ignore_attr = TRUE)

  # The preparation line.
  expect_match(body$preparation, "rarefied to")
})


test_that("a page runs on relative abundances, which are not rarefied", {

  op   <- local_open_project()
  biom <- rbiom::hmp50[1:20]$clone()
  biom$counts <- biom$counts / rep(Matrix::colSums(biom$counts), each = nrow(biom$counts))
  file <- withr::local_tempfile(fileext = ".biom")
  rbiom::write_biom(biom, file, format = "json")

  resp <- op$upload(file, "props.biom")
  expect_identical(resp$status, 200L)
  BIOM <- response_json(resp)$BIOM

  # Detected as proportions: no depth to rarefy to, and nothing confirmed yet.
  expect_identical(BIOM$detected$data_type, "proportions")
  expect_identical(BIOM$state$data_type, "proportions")
  expect_identical(BIOM$state$preparation$depth$route, "as_is")
  expect_length(BIOM$stored, 0L)

  # Metrics that need counts are offered, disabled.
  schema <- response_json(op$post("/api/page/schema", list(page = "ordination")))$page
  metric <- Filter(function (p) p$name == "metric", schema$steps[[1]]$params)[[1]]
  needs  <- Filter(function (ch) identical(ch$input, "counts"), metric$choices)
  expect_true(all(vapply(needs, function (ch) is.character(ch$disabled), logical(1))))

  body <- run_page(op, list(steps = list(dist = list(metric = "bray"))))
  expect_gt(file.size(image_file(op, body)), 5000)
  expect_no_match(body$code, "rarefy(", fixed = TRUE)
  expect_no_match(body$methods$text, "rarefied", ignore.case = TRUE)
  expect_match(body$preparation, "proportions as is", ignore.case = TRUE)

  # Asking for a metric that needs counts is answered, before a worker is
  # used, with what to change: mieco's reason, on the metric's control.
  resp <- op$post("/api/page/run", list(page = "ordination", request = list(steps = list(dist = list(metric = needs[[1]]$id)))))
  expect_identical(resp$status, 200L)
  said <- response_json(resp)$needs[[1]]
  expect_identical(said$param, "metric")
  expect_match(said$message, "whole-number counts")

  # And rarefying them.
  resp <- op$post("/api/page/run", list(page = "ordination", request = list(preparation = list(depth = list(route = "rarefy", depth = 100)))))
  expect_identical(resp$status, 400L)
})


test_that("each step is cached by the file, the preparation and its arguments", {

  op <- local_open_project()

  run_page(op)
  prep  <- cache_keys(op, "prep4")
  steps <- cache_keys(op, "step")
  expect_length(prep, 1L)
  expect_length(steps, 2L)                 # distances and ordination

  # The same request again, or another plot of the same results: nothing
  # new is worked out but the test that was switched on.
  run_page(op)
  expect_setequal(cache_keys(op, "step"), steps)
  run_page(op, list(steps = list(test = list(groups = "Body Site")), plot = list(step = "test", type = "null")))
  expect_length(setdiff(cache_keys(op, "step"), steps), 1L)
  steps <- cache_keys(op, "step")
  expect_setequal(cache_keys(op, "prep4"), prep)

  # Another ordination of the same distances: the distances are reused.
  run_page(op, list(steps = list(ord = list(method = "nmds"))))
  expect_length(setdiff(cache_keys(op, "step"), steps), 1L)
  steps <- cache_keys(op, "step")

  # Another preparation: everything again.
  run_page(op, list(preparation = list(depth = list(route = "rarefy", depth = 1000, seed = 1))))
  expect_length(setdiff(cache_keys(op, "prep4"), prep), 1L)
  expect_length(setdiff(cache_keys(op, "step"), steps), 2L)

  # A figure is drawn once for a result, a plot and an image size.
  files <- list.files(op$temp, pattern = "^fig_")
  run_page(op)
  expect_setequal(list.files(op$temp, pattern = "^fig_"), files)
})


test_that("a figure is drawn as PNG, SVG, PDF and TIFF, at the size the browser asks for, in one font", {

  dir   <- withr::local_tempdir()
  draw  <- function () graphics::plot(1:10, main = "Axis 1 and Axis 2")
  image <- function (format, ...) utils::modifyList(check_image(list(format = format)), list(...))

  png <- draw_figure(file.path(dir, "a.png"), image("png", width = 400, height = 300, ratio = 2), draw)
  svg <- draw_figure(file.path(dir, "a.svg"), image("svg", width = 400, height = 300), draw)
  pdf <- draw_figure(file.path(dir, "a.pdf"), image("pdf", width = 400, height = 300), draw)
  tif <- draw_figure(file.path(dir, "a.tiff"), image("tiff", width = 400, height = 300, ratio = 2), draw)

  for (f in c(png, svg, pdf, tif)) expect_gt(file.size(f), 1000)

  # The TIFF has the PNG's pixels (little-endian, LZW).
  expect_identical(readBin(tif, "raw", 4), as.raw(c(0x49, 0x49, 0x2a, 0x00)))
  img <- ragg_tiff_size(tif)
  expect_identical(img, c(800, 600))

  cairo <- has_cairo()

  # An R without cairo still makes a PDF, with the plain device.
  local_mocked_bindings(has_cairo = function () FALSE)
  plain <- draw_figure(file.path(dir, "b.pdf"), image("pdf", width = 400, height = 300), draw)
  expect_identical(rawToChar(readBin(plain, "raw", 5)), "%PDF-")

  # The PNG has the screen's pixels: twice as many on a screen with a ratio of 2.
  ihdr <- readBin(png, "raw", 24)[17:24]
  size <- function (b) sum(as.integer(b) * 256^(3:0))
  expect_identical(c(size(ihdr[1:4]), size(ihdr[5:8])), c(800, 600))

  # The SVG and PDF are the same size at 96 pixels to the inch, and name the font.
  head <- readLines(svg, n = 5, warn = FALSE)
  expect_match(paste(head, collapse = ""), "width='400(\\.00)?pt'|width='300(\\.00)?pt'")
  expect_match(paste(readLines(svg, warn = FALSE), collapse = ""), figure_font(), fixed = TRUE)
  # Its text is text, to edit.
  expect_match(paste(readLines(svg, warn = FALSE), collapse = ""), "<text", fixed = TRUE)
  expect_identical(rawToChar(readBin(pdf, "raw", 5)), "%PDF-")
  pdf_bytes <- readBin(pdf, "raw", file.size(pdf))
  pdf_text  <- rawToChar(pdf_bytes[pdf_bytes >= as.raw(0x20) & pdf_bytes < as.raw(0x7f)])   # its ASCII, whatever the locale
  expect_match(pdf_text, if (cairo) gsub(" ", "", figure_font()) else "Helvetica", fixed = TRUE)

  # No device is left open.
  expect_identical(grDevices::dev.cur()[[1]], 1L)
})


test_that("a download is the same figure, redrawn from the cache in another format", {

  op   <- local_open_project()
  png  <- run_page(op, image = list(format = "png", width = 600, height = 480))
  n    <- length(cache_keys(op, "step"))

  svg <- run_page(op, image = list(format = "svg", width = 600, height = 480))
  pdf <- run_page(op, image = list(format = "pdf", width = 600, height = 480))
  tif <- run_page(op, image = list(format = "tiff", width = 600, height = 480))
  expect_identical(length(cache_keys(op, "step")), n)
  expect_match(tif$image_url, "\\.tiff$")

  expect_match(svg$image_url, "\\.svg$")
  expect_match(pdf$image_url, "\\.pdf$")
  expect_match(paste(readLines(image_file(op, svg), warn = FALSE), collapse = ""), "<svg")
  expect_identical(rawToChar(readBin(image_file(op, pdf), "raw", 5)), "%PDF-")
  expect_identical(svg$code, png$code)
  expect_identical(svg$methods, png$methods)
})


test_that("rarefying says which samples it left out, and too few left is the user's error", {

  op <- local_open_project()

  depths <- unlist(op$BIOM$depths)
  deep   <- sort(depths, decreasing = TRUE)[[3]]
  body   <- run_page(op, list(preparation = list(depth = list(route = "rarefy", depth = deep, seed = 0))))
  # Said with the preparation, not among the page's own warnings.
  expect_true(any(grepl("samples had fewer than .* reads and were left out by rarefying", unlist(body$prep_warnings))))
  expect_false(any(grepl("left out by rarefying", unlist(body$warnings))))

  # The Preparation dialog counts the samples a depth keeps as the run does:
  # one total per sample, not the project's totals without repeats.
  kept <- response_json(op$post("/api/project/depths", list()))
  expect_identical(kept$n_kept, op$BIOM$n_samples)
  lost <- sum(unlist(kept$depths) < deep)
  expect_true(any(grepl(sprintf("^%i of %i samples had fewer", lost, kept$n_kept), unlist(body$prep_warnings))))
  female <- response_json(op$post("/api/project/depths", list(samples = list(Sex = "Female"))))
  expect_lt(female$n_kept, kept$n_kept)
  expect_length(unlist(female$depths), female$n_kept)
  expect_identical(op$post("/api/project/depths", list(samples = list(Sex = "Nobody")))$status, 400L)

  resp <- op$post("/api/page/run", list(page = "ordination", request = list(
    preparation = list(depth = list(route = "rarefy", depth = max(depths))))))
  expect_identical(resp$status, 400L)
  expect_match(response_json(resp)$error$message, "Fewer than two samples")
})


test_that("a wide table is sent in part, so that its JSON is quick to make", {

  # A distance matrix of 1,000 samples: a million cells. The browser gets
  # as many rows as fit in table_max_cells; the download has them all.
  wide <- as.data.frame(matrix(runif(1000 * 1000), 1000))
  made <- system.time(t <- table_json("dist", "Distances", wide))[["elapsed"]]
  expect_identical(t$n_rows, unbox(1000L))
  rows <- table_row_list(t)
  expect_length(rows, table_max_cells %/% 1000L)
  expect_length(rows[[1]], 1000L)
  # The worker makes the rows' JSON in one go, and the main process only
  # passes it on.
  expect_s3_class(t$rows, "json")
  expect_lt(made, 2)
  expect_lt(system.time(jsonlite::toJSON(t, null = "null", digits = NA, json_verbatim = TRUE))[["elapsed"]], 0.5)

  # A long, narrow table: at most table_max_rows rows, and as many as fit.
  long <- function (n, ...) length(table_row_list(table_json("x", "x", data.frame(a = seq_len(n), ...))))
  expect_identical(long(9000), 9000L)
  expect_identical(long(table_max_rows + 10L), table_max_rows)
  expect_identical(long(table_max_rows + 10L, b = 1, c = "x"), min(table_max_rows, table_max_cells %/% 3L))

  # Numbers to six significant digits, missing values as null, a factor as
  # its labels, a cell of several values as one text.
  odd <- data.frame(n = c(pi, NA), f = factor(c("a", "b")), l = I(list(1:2, "x")))
  expect_identical(as.character(table_rows_json(odd)), '[[3.14159,"a","1, 2"],[null,"b","x"]]')

  # And always one row at least.
  expect_identical(table_rows_sent(as.data.frame(matrix(0, 2, table_max_cells * 2))), 1L)
  expect_identical(table_rows_sent(data.frame(a = 1:3)), table_max_rows)
})


test_that("mieco says, for the settings on screen, which choices the data rule out, and what is needed", {

  op <- local_open_project()
  set_roles(op, list(group = "Body Site"))
  local_mocked_bindings(job = function (...) stop("a job was started"))
  resolve <- function (request) {
    resp <- op$post("/api/page/resolve", list(page = "alpha", request = request))
    expect_identical(resp$status, 200L, info = resp$body)
    response_json(resp)
  }

  # Five body sites rule out a test of two groups, in mieco's words: the
  # page schema says so for the page's defaults, and so does the answer
  # for the settings on screen, with the method kept as chosen.
  schema <- response_json(op$post("/api/page/schema", list(page = "alpha")))$page
  test   <- Filter(function (s) s$name == "test", schema$steps)[[1]]
  sel    <- Filter(function (p) p$name == "test", test$params)[[1]]
  wilcox <- Filter(function (ch) ch$id == "alpha_wilcoxon", sel$choices)[[1]]
  expect_match(wilcox$disabled, "exactly 2 levels.*\"Body Site\" has 5 levels")

  body <- resolve(list(steps = list(test = list(test = "alpha_wilcoxon"))))
  expect_identical(body$steps$test$method, "alpha_wilcoxon")
  expect_match(body$steps$test$choices$test$alpha_wilcoxon, "\"Body Site\" has 5 levels", fixed = TRUE)
  expect_null(body$steps$test$choices$test$alpha_kruskal)
  expect_match(body$steps$test$choices$test$alpha_cor, "numeric")
  expect_identical(body$needs[[1]]$param, "groups")
  expect_match(body$needs[[1]]$message, "5 levels")
  # Its controls: the groups in force, no covariates for a test of one
  # grouping, and why.
  expect_true(body$steps$test$params$groups$active)
  expect_false(body$steps$test$params$given$active)
  expect_match(body$steps$test$params$given$why, "one variable")

  # Two levels allow it; nothing is needed then.
  body <- resolve(list(steps = list(test = list(test = "alpha_wilcoxon", groups = "Sex"))))
  expect_null(body$steps$test$choices$test$alpha_wilcoxon)
  expect_length(body$needs, 0L)
  expect_identical(body$plot$step, "test")

  # A value given where it has no effect is left out, as the browser
  # leaves it out of a run: no need for it.
  body <- resolve(list(steps = list(test = list(test = "alpha_kruskal", given = list("Age")))))
  expect_length(body$needs, 0L)

  # A malformed request is refused, as a run is.
  expect_identical(op$post("/api/page/resolve", list(page = "alpha", request = list(steps = list(nope = list()))))$status, 400L)
})


test_that("a plot's choices that are the names of an attribute of the result come from it", {

  x <- structure(list(), .mieco = list(kind = "da_sensitivity"), settings = list(pseudocount = c(0.5, 1), zeros = c("a", "b")))
  expect_identical(result_choices(x, "heatmap")$parameter, c("pseudocount", "zeros"))
})


# A report of what mieco chose for an argument given "auto", as mieco
# signals it.
auto_said <- function (arg, value, message) {
  message(structure(class = c("mieco_auto", "message", "condition"),
    list(message = paste0(message, "\n"), call = NULL, fn = "alpha_div", arg = arg, value = value)))
}


test_that("what mieco chose for a setting left to it is kept apart from the warnings, once", {

  out <- run_captured(function () {
    auto_said("n_folds", 2L, "n_folds = 2: the smallest class has 2 samples.")
    auto_said("n_folds", 2L, "n_folds = 2: the smallest class has 2 samples.")
    warning("Something to know.")
    "done"
  })
  expect_identical(out$value, "done")
  expect_identical(out$warnings, "Something to know")
  expect_length(out$auto, 1L)
  expect_identical(out$auto[[1]][c("arg", "value")], list(arg = "n_folds", value = 2L))

  # A control left to mieco says what "auto" chooses.
  expect_match(control_tip(list(desc = "The number of folds.", auto = "The size of the smallest class.")),
               "Auto: The size of the smallest class.", fixed = TRUE)

  left <- list(list(fn = "bioenv", arg = "formula", value = c("Age", "BMI"), columns = c("Kind", "Site"),
                    message = "Left out 2 columns with one value or none: Kind, Site"))
  expect_identical(auto_reports(page_def("explains"), "select", "bioenv", left)[[1]]$reason,
                   "Left out 2 columns with one value or none: Kind, Site")

  said <- auto_reports(page_def("alpha"), "alpha", "alpha_div", out$auto)[[1]]
  expect_identical(said[c("step", "arg", "label", "value", "reason")],
                   list(step = "alpha", arg = "n_folds", label = "Folds", value = "2", reason = "the smallest class has 2 samples"))
})


test_that("a run shows what mieco chose, by the control's label, and shows it again from the cache", {

  op   <- local_open_project()
  # alpha_div() as it is, but for its report: with its own arguments, which
  # its description is read from.
  real <- mieco::alpha_div
  fake <- function () {
    auto_said("n_folds", 2L, "n_folds = 2: the smallest class has 2 samples.")
    call <- match.call()
    call[[1]] <- real
    eval(call, parent.frame())
  }
  formals(fake) <- formals(real)
  local_mocked_bindings(.package = "mieco", alpha_div = fake)

  for (i in 1:2) {
    body <- run_page(op, list(steps = list(alpha = list(metric = "mcintosh_evenness"))), page = "alpha")
    expect_length(body$auto, 1L)
    expect_identical(body$auto[[1]]$step, "alpha")
    expect_identical(body$auto[[1]]$label, "Folds")
    expect_identical(body$auto[[1]]$reason, "the smallest class has 2 samples")
    # Not a warning.
    expect_false(any(grepl("n_folds", unlist(body$warnings))))
  }
})



test_that("a depth atima chose is the preparation's \"auto\", and named under the figure", {

  op   <- local_open_project()
  body <- run_page(op)
  # The table the result came from, and the samples rarefying kept of those
  # selected (50, all of them).
  expect_match(body$preparation_short, "^auto: [0-9,]+ Genera \u00d7 [0-9]+ Samples\nauto: Rarefied to [0-9,]+ \\([0-9]+/50\\)$")
  expect_identical(body$auto_prep$label, "Rarefaction depth")

  # A depth the user chose is theirs.
  body <- run_page(op, list(preparation = list(depth = list(route = "rarefy", depth = 1000))))
  expect_no_match(body$preparation_short, "\nauto:", fixed = TRUE)
  expect_match(body$preparation_short, "\nRarefied to 1,000 (", fixed = TRUE)
  expect_null(body$auto_prep)

  # A page that uses the counts as they are says so, as atima's choice, and
  # not the shared preparation.
  body <- run_page(op, page = "richness")
  expect_match(body$preparation_short, "\nauto: Not rarefied$")
})


test_that("a value mieco chose reads compactly in its control", {

  expect_identical(auto_value(2L), "2")
  expect_identical(auto_value(1:7), "1–7")
  expect_identical(auto_value(c(10, 20, 40)), "10, 20, 40")
  expect_identical(auto_value(seq(10, 100, by = 10)), "10, 20, …, 100")
  expect_identical(auto_value(c(rna = 0.5, protein = 1)), "rna: 0.5, protein: 1")
  expect_identical(auto_value("gaussian"), "gaussian")

  # The preparation's depth atima chose can be chosen again in its dialog,
  # which then leaves the depth out (the project's default).
  prep <- paste(readLines(system.file("www", "js", "preparation.js", package = "atima"), warn = FALSE), collapse = "\n")
  expect_match(prep, "`Rarefy to auto: ${Number(autoN).toLocaleString()}`", fixed = TRUE)
  expect_match(prep, "const read = () => (route.value === 'auto' ? undefined", fixed = TRUE)
  expect_match(prep, "...(d ? { depth: d } : {})", fixed = TRUE)
})

