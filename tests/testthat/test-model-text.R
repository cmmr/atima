# What a request may say to mieco (R/model-text.R, R/mieco-calls.R): mieco
# reads a model's text, and any other text with a `~`, as R code, so what
# reaches it was checked. The payloads here only leave a file behind; each
# test asserts that they did not.

models <- function () jsonlite::fromJSON(test_path("fixtures", "models.json"), simplifyVector = FALSE)

# Code that leaves a trace if it is run, and whether it was. It sets an option
# of a name of its own, and has no path in it: a temporary directory's could
# have a `~` ("C:/Users/RUNNER~1/..." on Windows), which is refused for itself.
# (Jobs run in this process here.)
local_canary <- function (env = parent.frame()) {
  name <- paste0("canary_", tolower(random_string(10)))
  off  <- function () options(stats::setNames(list(NULL), name))
  withr::defer(off(), envir = env)
  list(
    code  = sprintf("options(%s = 1)", name),
    fired = function () { on.exit(off()); !is.null(getOption(name)) } )
}

# A page that ran has a figure; one that did not is reported with its answer.
expect_figure <- function (out, info = NULL) {
  said <- if (length(out$needs) > 0) paste("it needs:", paste(vapply(out$needs, function (n) paste0("[", n$step, " ", n$param, "] ", n$message), ""), collapse = " | "))
          else if (!is.null(out$error)) paste("it failed:", out$error$message, out$error$id)
          else paste("it has:", paste(names(out), collapse = ", "))
  ok   <- is.character(out$image_url) && grepl("[.]png$", out$image_url)
  expect(ok, paste0("No figure for ", encodeString(as.character(info %||% "the page"), quote = '"'), "; ", said))
  invisible(ok)
}

# The variants of it that a model could be, or hide in; with a `~` and without.
hostile <- function (code) c(
  sprintf("~ Age + I({ %s; 1 })", code), sprintf("{ %s; ~ Age }", code), sprintf("({ %s; ~ Age })", code),
  sprintf("(%s)", code), sprintf("{ %s }", code), code, sprintf("~ log(Age, base = %s)", code),
  sprintf("~ (1 | %s)", code), sprintf("%s ~ Age", code), sprintf("Age` + %s + `Age", code),
  sprintf("~ `Age` + %s + `Age`", code), sprintf("~ Age; %s", code), sprintf("\"); %s; (\"", code) )

refusal_of <- function (text, columns = NULL)
  tryCatch({ if (is.null(columns)) model_looked(text) else model_text(text, columns); NULL }, atima_model_error = conditionMessage)


test_that("a model that is not on the list is refused, and says why", {

  cases   <- models()
  columns <- unlist(cases$columns)
  canary  <- local_canary()

  for (x in cases$refused) {
    text <- gsub("CANARY", canary$code, x$text, fixed = TRUE)
    said <- refusal_of(text, columns)
    expect_false(is.null(said), info = text)
    if (!is.null(said)) expect_match(said, x$says, fixed = TRUE, info = text)
    expect_false(canary$fired(), info = text)
    # Without the columns, what is wrong for any project still is.
    if (!grepl("column|backticks", x$says)) expect_false(is.null(refusal_of(text)), info = text)
  }

  # What it says is what can be used, too.
  expect_match(refusal_of("~ system('id')", "Age"), "A model can use the project's columns, + - : * / ^ %in%, random effects such as (1 | subject), comparisons inside I() such as I(age > 40), and these functions: Condition(), log(),", fixed = TRUE)

  # And what is no text, or too much of it.
  for (bad in list(NULL, NA_character_, 1, TRUE, c("~ a", "~ b"), list("~ a"), quote(~ a), "~ a\001", rawToChar(as.raw(c(0x7e, 0x20, 0xff, 0xfe)))))
    expect_false(is.null(refusal_of(bad)))
  expect_match(refusal_of(paste("~", strrep("a", 10000))), "longer than 10,000 characters")
  expect_match(refusal_of(paste0("~ ", strrep("(", 100), "Age", strrep(")", 100)), "Age"), "brackets inside each other|not a model that can be read")
  expect_match(refusal_of(paste0("~ ", strrep("-", 9000), "Age"), "Age"), "brackets inside each other")
  expect_match(refusal_of(paste0("~ system(", strrep("-", 9000), "Age)"), "Age"), "system")
  expect_match(refusal_of(paste("~", paste(rep("Age", 2400), collapse = "+")), "Age"), "terms|parts")
  # `a * b * c ...`, which R writes out as every combination.
  many <- paste0("v", 1:12)
  expect_match(refusal_of(paste("~", paste(many, collapse = " * ")), many), "more than 1,000 terms")
  expect_match(refusal_of("~ .^10", many), "more than 1,000 terms")
  expect_match(refusal_of("~ interaction(v1, v2, v3, v4, v5)", many), "at most 4 columns")
})


test_that("a model on the list goes to mieco as it was read", {

  cases   <- models()
  columns <- unlist(cases$columns)

  used <- character(0)
  for (x in cases$accepted) {
    said <- refusal_of(x$text, columns)
    expect_null(said, info = x$text)
    if (!is.null(said)) next
    out  <- model_text(x$text, columns)
    if (!is.null(x$as)) expect_identical(out, x$as, info = x$text)
    # It is what R reads in the text, but for a package's name.
    plain <- function (t) gsub("[a-z]+::", "", gsub("[ ~`]", "", paste(deparse(str2lang(gsub("\r", "", gsub("\\bpi\\b", "3.1415926535897931", t)))), collapse = "")))
    if (grepl("~", x$text, fixed = TRUE)) expect_identical(plain(out), plain(x$text), info = x$text)
    # And is itself taken, unchanged.
    expect_identical(model_text(out, columns), out, info = x$text)
    used <- c(used, all.names(str2lang(out)))
  }

  # Every function a model may use is in the cases, and is a function that
  # R finds where mieco looks for it, not one of a user's.
  expect_setequal(setdiff(names(model_functions), used), character(0))
  for (f in setdiff(names(model_functions), c("Condition", "s", "te", "ti", "t2"))) {
    fun  <- if (is.null(model_packages[[f]])) get(f, envir = globalenv(), mode = "function") else getExportedValue(model_packages[[f]], f)
    expect_true(is.function(fun), info = f)
    takes <- names(formals(args(fun)))
    if (!f %in% c("factor", "ordered", "scale", "poly", "relevel", "interaction", "as.numeric", "as.integer", "as.character", "droplevels")) expect_true(all(names(model_functions[[f]]$args) %in% takes), info = f)
    # The arguments by position are R's own, in its order.
    if (f %in% c("log", "scale", "ns", "bs", "poly")) {
      ours <- names(model_functions[[f]]$args)
      expect_identical(ours, setdiff(takes, "...")[match(ours, setdiff(takes, "..."))], info = f)
    }
  }
  # By position: `poly(x, 2)` is its degree; `log(x, 2)`, its base.
  expect_identical(model_text("~ poly(Age, 2, raw = TRUE)", columns), "~ poly(Age, 2, raw = TRUE)")

  # Names of columns are names, whatever they say.
  odd <- c("system('id')", "a\nb", "a b", "{x}", "1", "if", "TRUE", "a: b", "\u00e9 (%)", "options(x = 1)")
  for (name in odd) {
    out <- model_text(name, odd)
    expect_identical(str2lang(out), call("~", as.name(name)), info = name)
    expect_identical(all.names(str2lang(out)), c("~", name), info = name)
  }
})


test_that("a number goes to mieco as it was checked, on every system", {

  says  <- function (text) tryCatch(model_text(text, "Age"), atima_model_error = function (e) structure(conditionMessage(e), refused = TRUE))
  # The text's own reading is what was checked: it passes the check unchanged.
  holds <- function (text) {
    out <- says(text)
    expect_null(attr(out, "refused"), info = paste(text, out))
    x <- model_read(out)
    expect_identical(model_checked(x, "Age"), x, info = text)
    expect_true(model_alike(x, model_checked(model_parse(text, "Age"), "Age")), info = text)
    out
  }
  taken <- c("0.1234567890123456789", "0.30000000000000004", "0.1", "3.141592653589793238462643", "1e-320", "4.9e-324", "1e308", "1.2345678901234567e-300",
             "9007199254740993", "123456789012345678901234567890", "1e5L", "100000L", "2147483647L", "0x10", "0x1.8p3", "1e-15", "-0", "0", "1/3", ".5", "5.", "1E3", "-1.0000000000000002")
  never <- c("1i", "Inf", "NaN", "NA", "-Inf", "1e400", "NA_real_", "2147483648 * 1i", "0x")

  for (n in taken) holds(sprintf("~ I(Age * %s)", n))
  for (n in never) expect_true(isTRUE(attr(says(sprintf("~ I(Age * %s)", n)), "refused")), info = n)
  expect_identical(holds("~ I(Age * 0.1)"), "~ I(Age * 0.1)")
  expect_identical(holds("~ I(Age * 0x10)"), "~I(Age * 16)")
  expect_identical(holds("~ I(Age * 1e5L)"), "~I(Age * 100000L)")

  # A system whose reading of many digits is not exact: a little off (as on a
  # Mac), or never the same as what was written.
  real  <- model_read
  moved <- function (by) function (text) {
    long <- grepl("[0-9.]{17}", text)
    walk <- function (e) {
      if (is.double(e) && long && nchar(format(e, digits = 17)) > 16) return (by(e))
      if (is.call(e)) for (i in seq_along(e)) e[[i]] <- walk(e[[i]])
      e
    }
    walk(real(text))
  }
  for (by in list(function (v) signif(v, 16), function (v) v * (1 + 2^-51), function (v) v * (1 - 2^-50))) {
    local_mocked_bindings(model_read = moved(by))
    for (n in taken) holds(sprintf("~ I(Age * %s) + log(Age)", n))
    holds(paste("~", paste(rep("I(Age * 0.1234567890123456789)", 150), collapse = " + ")))
  }

  # What is read is another model, or none: then it is not sent.
  for (read in list(function (text) quote(~ system("id")), function (text) quote(~ I(Age * 0.2)), function (text) quote(~ Age), function (text) NULL,
                    function (text) quote(~ I(Age * Inf)), function (text) quote(~ I(Age * 0.123, 2)))) {
    local_mocked_bindings(model_read = read)
    expect_true(isTRUE(attr(says("~ I(Age * 0.1234567890123456789)"), "refused")))
  }
})


test_that("a model gives the same result as it did before it was checked", {

  skip_on_cran()
  cases <- models()

  set.seed(5)
  n    <- 48L
  meta <- data.frame(
    Age = round(runif(n, 20, 60)), BMI = round(rnorm(n, 25, 3), 1), Day = rep(c(1, 8, 15, 22), 12), Dose = rep(c(0, 5, 10), 16),
    Sex = rep(c("F", "M"), each = 4, length.out = n), Site = rep(c("gut", "skin"), n / 2), Subject = rep(paste0("p", 1:12), each = 4),
    `Body Site` = rep(c("a", "b", "c"), n / 3), log = rnorm(n) + 5, c = rnorm(n), I = rnorm(n), check.names = FALSE, stringsAsFactors = TRUE )
  counts <- matrix(rpois(n * 15, rep(c(5, 40, 10), each = n * 5)), n, dimnames = list(paste0("s", 1:n), paste0("t", 1:15)))
  rownames(meta) <- rownames(counts)
  dm     <- mieco::bray(counts)
  alpha  <- mieco::alpha_div(counts, "shannon")

  run <- function (fn, text) suppressMessages(suppressWarnings(switch(fn,
    permanova = mieco::permanova(dm, formula = text, data = meta, permutations = 19, seed = 1),
    alpha_lm  = mieco::alpha_lm(alpha, formula = text, data = meta),
    alpha_gam = mieco::alpha_gam(alpha, formula = text, data = meta) )))
  bare <- function (x) { x <- as.data.frame(x); attributes(x) <- attributes(x)[c("names", "class", "row.names")]; x }

  ran <- 0L
  for (x in cases$accepted) {
    if (is.null(x$run)) next
    # (mieco reads a formula of some of these functions with its `~` alone.)
    text   <- if (grepl("~", x$text, fixed = TRUE)) x$text else paste("~", if (x$text %in% names(meta)) paste0("`", x$text, "`") else x$text)
    before <- tryCatch(bare(run(x$run, text)), error = conditionMessage)
    after  <- tryCatch(bare(run(x$run, model_text(x$text, names(meta)))), error = conditionMessage)
    # (A number of more digits than R can hold may be another in the last.)
    if (grepl("[0-9]{16}", x$text)) expect_equal(after, before, tolerance = 1e-10, info = x$text) else expect_identical(after, before, info = x$text)
    expect_true(is.data.frame(after), info = paste(x$text, if (is.character(after)) after))
    ran <- ran + 1L
  }
  expect_gt(ran, 50L)
})


test_that("the browser's reader of a model knows the same rules", {

  skip_if_not_installed("V8")
  js  <- V8::v8()
  src <- paste(readLines(system.file("www", "js", "model.js", package = "atima"), encoding = "UTF-8"), collapse = "\n")
  js$eval(gsub("(^|\n)export ", "\\1", src))
  said <- function (text) js$get(sprintf("modelProblem(%s)", jsonlite::toJSON(text, auto_unbox = TRUE)))

  # The same functions, their arguments by the same names, and the same words.
  theirs <- js$get("MODEL_FUNCTIONS", simplifyVector = FALSE)
  expect_identical(lapply(theirs, function (x) as.character(unlist(x))), lapply(model_functions, function (f) as.character(names(f$args))))
  expect_identical(js$get("modelRules()"), paste0(model_rules(), "."))
  expect_mapequal(js$get("PACKAGES"), model_prefixed)
  expect_identical(js$get("[LONGEST, DEEPEST]"), as.integer(unlist(model_most[c("chars", "depth")])))

  cases <- models()
  for (x in cases$refused) {
    if (isFALSE(x$js)) next
    expect_type(said(gsub("CANARY", "options(x = 1)", x$text, fixed = TRUE)), "character")
    if (is.null(said(gsub("CANARY", "options(x = 1)", x$text, fixed = TRUE)))) fail(paste("not refused by the browser:", x$text))
  }
  # It never holds back what the server takes.
  for (x in cases$accepted) expect_null(said(x$text), info = x$text)
  # Nor what is still being typed.
  for (text in c("", "~", "~ ", "~ Si", "~ Site +", "~ (1", "~ (1 |", "~ log(", "~ log(Age", "~ `Body", "~ s(Age, k", "~ s(Age, k ="))
    expect_null(said(text), info = text)

  # The control shows what it says, and does not send the model.
  controls <- paste(readLines(system.file("www", "js", "controls.js", package = "atima"), encoding = "UTF-8"), collapse = "\n")
  expect_match(controls, "if (!say(v)) emit(v === '' || v === '~' ? UNSET : v);", fixed = TRUE)
})


test_that("nothing calls mieco with a request's values but through the check", {

  skip_if_not(pkgload::is_dev_package("atima"), "needs the source")
  files <- list.files(pkgload::pkg_path(), pattern = "[.][Rr]$", full.names = TRUE, recursive = TRUE)
  files <- files[basename(dirname(files)) == "R"]
  calls <- list()
  walk  <- function (e, file) {
    if (is.call(e)) {
      head <- paste(deparse(e[[1]]), collapse = "")
      calls[[length(calls) + 1L]] <<- c(file, head, substr(paste(deparse(e), collapse = " "), 1, 160))
    }
    if (is.call(e) || is.expression(e) || is.pairlist(e)) for (i in seq_along(e)) if (!identical(e[[i]], quote(expr = ))) walk(e[[i]], file)
  }
  for (f in files) walk(parse(f, keep.source = FALSE), basename(f))
  calls <- as.data.frame(do.call(rbind, calls))
  names(calls) <- c("file", "head", "text")

  # mieco's judge and its functions by name: in the one file.
  expect_setequal(calls$file[calls$head %in% c("mieco_resolve", "mieco::mieco_resolve", "mieco_check", "mieco::mieco_check")], "mieco-calls.R")
  expect_setequal(calls$file[calls$head == "do.call" & grepl("getExportedValue", calls$text, fixed = TRUE)], "mieco-calls.R")

  # Every other function of mieco's that is called by its own name, and why it
  # needs no check: what it is given is not text of a request.
  direct <- c(
    mieco_schema = "a function's name, of the registry",
    mieco_data   = "the prepared table and its metadata, which are data; no text",
    methods_text = "a result, and the format atima asks for",
    result_parts = "a result",
    plot_contour = "a surface, and a size that is atima's",
    plot_tree    = "a tree, a layout by the route's pattern of letters, and TRUE, FALSE or nothing" )
  theirs <- sub("^mieco::", "", calls$head[grepl("^mieco::", calls$head) | calls$head %in% getNamespaceExports("mieco")])
  own    <- ls(asNamespace("atima"), all.names = TRUE)
  expect_setequal(setdiff(theirs, c(own, "mieco_resolve")), names(direct))
  imported <- getNamespaceImports("atima")
  imported <- unlist(lapply(imported[names(imported) == "mieco"], function (x) if (is.character(x)) x))
  expect_setequal(imported, c("methods_text", "mieco_data", "mieco_resolve", "mieco_schema"))

  # JSON is read by the one function that only reads it: jsonlite's
  # `fromJSON()`, and webutils' `parse_http()` with it, open the file or the
  # address that a text names.
  plain <- sub("^[A-Za-z0-9.]+:::?", "", calls$head)
  expect_setequal(calls$file[plain == "fromJSON"], character(0))
  expect_setequal(calls$file[plain == "parse_http"], character(0))
  expect_setequal(calls$file[plain == "parse_json"], "utils.r")

  # Every call there is of a function that opens what a text names (a file, an
  # address, a command), or that reads data which could name one, and what it
  # is given. A call that is not here needs the same question asked of it: can
  # the text of a request, or of an upload, be what is opened?
  opens <- c(
    "url", "file", "gzfile", "bzfile", "xzfile", "pipe", "fifo", "unz", "gzcon", "socketConnection", "readLines", "readBin", "readRDS", "load", "attach",
    "scan", "source", "sys.source", "dget", "read.table", "read.csv", "read.csv2", "read.delim", "read.delim2", "read.dcf", "read.fwf", "count.fields",
    "download.file", "url.show", "file.show", "fread", "read_csv", "read_tsv", "read_delim", "read_file", "read_lines", "read_excel", "read_xlsx",
    "read_html", "read_xml", "read_html_live", "curl", "curl_download", "curl_fetch_memory", "curl_fetch_disk", "nslookup", "request", "req_perform", "req_perform_promise",
    "GET", "POST", "stream_in", "yaml.load_file", "read_yaml", "as_rbiom", "read_tree", "read_fasta", "import_table", "pandoc_convert", "pandoc_run",
    "h5_read", "h5_attr_names", "h5_open", "h5_ls", "unzip", "untar", "system", "system2", "shell", "shell.exec", "run", "dyn.load", "library.dynam",
    "parse_multipart", "parse_query", "unserialize", "browseURL", "image_read", "readPNG", "readJPEG" )
  met  <- unique(calls[plain %in% opens, c("file", "text")])
  what <- c(
    # The body of a request: these cut text up, and no more.
    'router.R parse_multipart(body, ', 'router.R parse_query(rawToChar(body))', 'router.R parse_query(request[["QUERY_STRING"]])',
    # A file that was uploaded, by the path that atima gave it. What is in it is
    # not opened (the tests of hostile files, `test-import.R`). For HDF5, rbiom and
    # h5lite see to that, from the version below on.
    'import.R as_rbiom(infile)', 'import.R as_rbiom(infile, underscores = TRUE)', 'import.R as_rbiom(infile, tree = NULL)',
    'import.R rbiom::read_tree(infile)', 'import.R rbiom::read_tree(infile, underscores = TRUE)',
    'import.R readBin(infile, "raw", 4L)', 'import.R readBin(infile, "raw", size)', 'import.R gzfile(infile, "rb")', 'import.R readBin(con, "raw", 4L)',
    'import.R readLines(infile, n = 1L, warn = FALSE)', 'import.R readLines(infile, n = 50L, warn = FALSE)',
    'legacy-atima2.R as_rbiom(file)',
    # A file that atima wrote, by its own path; or an upload that rbiom has read.
    # h5lite looks at an attribute here, whose values are always in the file itself.
    'worker.R as_rbiom(biom = file)', 'worker.R as_rbiom(biom = file, underscores = TRUE)',
    'colors.R h5_attr_names(path, "/")', 'worker.R h5_attr_names(path, "/")', 'colors.R h5_read(path, "/", attr = colors_attr)', 'worker.R h5_read(path, "/", attr = levels_attr)',
    'colors.R readBin(path, "raw", 8L)', 'downloads.R readBin(file, what = "raw", n = file.size(file))', 'mcp-pages.R readBin(file, "raw", file.size(file))',
    'worker-report.R readBin(path, "raw", file.size(path))', 'page-downloads.R file(path, open = "w", encoding = "UTF-8")', 'storage.R file(file, open = "rb")',
    'files.r readLines(tips_file, warn = FALSE)', 'worker.R utils::read.delim(f, ', 'cache.R readRDS(file)', 'search.R readRDS(file)', 'jobs.R readLines(failed, warn = FALSE)',
    # HTML that has a tag before what somebody wrote, so that it is no path.
    'html.R xml2::read_html(paste0("<div>", html, "</div>")',
    # Text goes to pandoc in a file. It fetches what an <iframe> of HTML and an
    # <img> of a Word document name, of which cleaned HTML has none, and the
    # report only atima's own figures.
    'worker.R pandoc_convert(text = biom$comment, to = "html", args = "--wrap=none")', 'worker.R pandoc_convert(text = sanitize_html(description), from = "html", ',
    'worker-report.R pandoc_convert(file = src, from = "html", to = "docx", ',
    # An app's metadata document, which is at an address: `R/oauth.R` says which
    # are fetched. (`url()` there is a function of its own.)
    'oauth.R curl::nslookup(host, ', 'oauth.R httr2::request(target[["url"]])', 'oauth.R httr2::req_perform_promise(req)',
    'oauth.R url("/oauth/authorize")', 'oauth.R url("/oauth/token")', 'oauth.R url("/oauth/revoke")',
    # What came with atima, the system's, and what who runs the server names.
    'accounts.R readRDS(system.file(', 'run.r readLines(system.file(', 'workflows.R readLines(file, ', 'db.R readLines(file, ', 'db.R utils::download.file(from, to, ', 'db.R utils::read.delim(index_file, ',
    'geo.R readBin(path, "raw", n = file.size(path))', 'geo.R readBin(chunk, "double", ', 'geo.R readBin(chunk, "numeric", ',
    'jobs.R readLines(file.path("/proc", p, "stat"), ', 'jobs.R readLines(file, n = 1L, warn = FALSE)', 'run.r utils::browseURL(url)', 'usage.R system2("df", ',
    # The old atima's database, which its owner gives.
    'legacy-atima2.R unserialize(' )
  ours <- paste(met$file, met$text)
  expect_identical(ours[!vapply(ours, function (o) any(startsWith(o, what)), NA)], character(0))
  expect_identical(what[!vapply(what, function (w) any(startsWith(ours, w)), NA)], character(0))

  # Why the HDF5 files among them are safe: h5lite opens no file that one names,
  # from 2.2.0.2 on. An older one must not come back, here or in an
  # installation; and nothing says to it that it may.
  expect_true(package_version(h5lite_needed) >= "2.2.0.2")
  expect_true(package_version(getNamespaceVersion("h5lite")[[1]]) >= h5lite_needed)
  desc <- read.dcf(file.path(pkgload::pkg_path(), "DESCRIPTION"))
  expect_match(desc[, "Imports"], sprintf("h5lite (>= %s)", h5lite_needed), fixed = TRUE)
  text <- unlist(lapply(files, readLines, warn = FALSE))
  expect_identical(grep("^[^#]*h5lite[.](external|plugins)", text, value = TRUE), "h5lite_closed <- list(h5lite.external = FALSE, h5lite.plugins = FALSE)")

  # Text is made into code nowhere but in the check itself, which does not
  # evaluate it, and where the text is atima's own.
  reads <- calls[calls$head %in% c("parse", "str2lang", "str2expression", "as.formula", "stats::as.formula", "formula", "stats::formula", "reformulate", "stats::reformulate", "match.fun", "source"), ]
  reads <- reads[!(reads$file == "workflows.R" & grepl("^parse\\(r", reads$text)), ]   # (a function of its own, of JSON)
  expect_setequal(paste(reads$file, reads$text), c(
    "model-text.R parse(text = text, keep.source = FALSE, encoding = \"UTF-8\")",
    "model-text.R str2lang(text)",
    "model-text.R str2lang(paste0(\"`\", name[[i]], \"`\"))",
    "schema-methods.R str2lang(model)",
    "worker-page.R str2lang(split_value_code(\"result\", of[[arg]]))" ))
})


test_that("no text of a request or an upload is a format, or a message that is filled in", {

  # `sprintf()` reads a `%` in its first argument, and cli and glue run what is
  # in braces: the first is a constant here, and atima uses neither of the
  # others.
  skip_if_not(pkgload::is_dev_package("atima"), "needs the source")
  files <- list.files(file.path(pkgload::pkg_path(), "R"), pattern = "[.][Rr]$", full.names = TRUE)
  fixed <- function (e) {
    if (is.character(e) || is.numeric(e)) return (TRUE)
    if (!is.call(e) || !is.symbol(e[[1]])) return (FALSE)
    of <- as.character(e[[1]])
    if (of == "if") return (all(vapply(as.list(e)[-(1:2)], fixed, NA)))
    of %in% c("paste", "paste0", "c", "(") && all(vapply(as.list(e)[-1], fixed, NA))
  }
  loose <- character(0)
  walk  <- function (e) {
    if (is.call(e)) {
      head <- paste(deparse(e[[1]]), collapse = "")
      if (head %in% c("sprintf", "gettextf") && !fixed(e[[2]])) loose <<- c(loose, deparse(e)[[1]])
      if (grepl("^(cli|glue)::|^cli_|^(rlang::)?(abort|inform|warn)$|^glue", head)) loose <<- c(loose, head)
    }
    if (is.call(e) || is.expression(e) || is.pairlist(e)) for (i in seq_along(e)) if (!identical(e[[i]], quote(expr = ))) walk(e[[i]])
  }
  for (f in files) walk(parse(f, keep.source = FALSE))
  # (Of two templates of atima's own, by name.)
  expect_setequal(loose, c("sprintf(sql, table)", "sprintf(what, label, box)"))
})


test_that("no argument of any function atima calls has its text evaluated, in the checks", {

  skip_on_cran()
  canary <- local_canary()

  biom <- rbiom::hmp50$clone()
  data <- mieco::mieco_data(biom, biom$metadata)
  fns  <- unique(unlist(lapply(page_registry(), function (p) lapply(p$chain, function (s) c(unlist(s$fn), unlist(lapply(step_choices(s), `[[`, "fn")))))))
  fns  <- fns[!is.na(fns) & fns %in% names(mieco_schema())]
  expect_gt(length(fns), 150L)

  # The canary is one: mieco itself runs it, in these very checks.
  suppressWarnings(try(mieco::mieco_resolve("envfit", list(formula = hostile(canary$code)[[2]]), data), silent = TRUE))
  expect_true(canary$fired())

  # Read as a model with its `~`, as one without, and as a name in one.
  texts <- hostile(canary$code)[c(2, 4, 10)]
  fired <- character(0)
  n     <- 0L
  for (fn in fns) {
    for (p in mieco_entry(fn)$params) {
      for (text in texts) {
        value <- if (identical(p$type, "column_sets")) list(a = text, b = "Age") else text
        try(mieco_judge(fn, stats::setNames(list(value), p$name), data), silent = TRUE)
        n <- n + 1L
      }
      if (canary$fired()) fired <- c(fired, paste(fn, p$name))
    }
  }
  expect_gt(n, 5000L)
  expect_identical(fired, character(0))

  # The plots' too.
  for (entry in mieco_schema()) for (kind in names(entry$kinds)) {
    args <- entry$kinds[[kind]]$args
    for (text in texts) try(mieco_judge(entry$fn, stats::setNames(rep(list(text), length(args)), vapply(args, `[[`, "", "name")), data, kind), silent = TRUE)
    if (canary$fired()) fired <- c(fired, paste(entry$fn, kind))
  }
  expect_identical(fired, character(0))
})


test_that("no page evaluates the text of any of its controls: checked, resolved or run", {

  skip_on_cran()
  canary <- local_canary()
  op     <- local_open_project()
  # (What a worker does with them is the next tests' question.)
  local_mocked_bindings(work_page = function (...) stop("a worker was given this"))

  texts <- hostile(canary$code)
  for (page in built_pages()) {
    def <- page_def(page)
    for (text in texts[c(2, 4)]) {
      every <- function (params) stats::setNames(rep(list(text), length(params)), params)
      steps <- lapply(def$chain, function (s) {
        params <- unique(unlist(lapply(c(unlist(s$fn), unlist(lapply(step_choices(s), `[[`, "fn"))), function (f)
          if (!is.na(f) && f %in% names(mieco_schema())) vapply(mieco_entry(f)$params, `[[`, "", "name"))))
        every(setdiff(params, c(s$hide, names(s$fixed), page_hidden, step_selector(s), split_params)))
      })
      for (request in list(list(steps = steps), list(plot = list(args = every(c("groups", "col", "formula", "metric")))), list(split = list(by = text)))) {
        op$post("/api/page/resolve", list(page = page, request = request))
        op$post("/api/page/run", list(page = page, request = request))
      }
    }
    expect_false(canary$fired(), info = page)
  }
})


test_that("a run with code in its model is refused at the control, with no worker, and is logged", {

  canary <- local_canary()
  op     <- local_open_project()
  log    <- local_log()
  rm(list = ls(refused_seen), envir = refused_seen)
  local_mocked_bindings(job = function (...) stop("a job was started"))

  for (text in hostile(canary$code)[-c(4:6, 10, 13)]) {
    body <- response_json(op$post("/api/page/run", list(page = "explains", request = list(steps = list(fit = list(formula = text))))))
    expect_length(body$needs, 1L)
    n <- body$needs[[1]]
    expect_identical(c(n$step, n$param), c("fit", "formula"), info = text)
    expect_match(n$message, "in a model here|one expression|comes before the ~|takes one column|no column", info = text)
    # The controls' own question, asked as they change, was answered in the
    # main process, which ran the text.
    said <- response_json(op$post("/api/page/resolve", list(page = "explains", request = list(steps = list(fit = list(formula = text))))))
    expect_match(said$needs[[1]]$message, "in a model here|one expression|comes before the ~|takes one column|no column", info = text)
    expect_true("formula" %in% names(said$steps$fit$params))
    expect_false(canary$fired(), info = text)
  }

  # In another shape: an array in an array is a matrix by the time it is
  # here, and an array of objects a table; and by the start of a name.
  code   <- hostile(canary$code)[[3]]
  shapes <- list(list(list(code)), list(list(list(code))), list(list(code), list(code)), list(list(terms = code)), list(list(terms = list(list(code)))),
                 list(terms = list(list(code))), list(terms = "Age", splines = list(list(var = "Age", df = code))), list(terms = "Age", random = list(group = list(list(code)))))
  for (shape in shapes) for (path in c("/api/page/run", "/api/page/resolve")) for (page in c("explains", "da-test", "alpha")) {
    step <- c(explains = "fit", `da-test` = "test", alpha = "test")[[page]]
    args <- c(list(formula = shape), switch(page, `da-test` = list(test = "linda"), alpha = list(test = "alpha_lm")))
    body <- response_json(op$post(path, list(page = page, request = list(steps = stats::setNames(list(args), step)))))
    expect_gte(length(body$needs), 1L)
    expect_false(canary$fired(), info = paste(path, page, jsonlite::toJSON(shape)))
  }
  for (name in c("formulaX", "formul", "phi_formula2")) {
    for (path in c("/api/page/run", "/api/page/resolve"))
      op$post(path, list(page = "explains", request = list(steps = list(fit = stats::setNames(list(code), name)))))
    expect_false(canary$fired(), info = name)
  }
  # Two of one name: each is looked at.
  expect_error(mieco_args(list(formula = "~ Age", formula = code), "Age"), class = "atima_refused")

  # In words.
  body <- response_json(op$post("/api/page/run", list(page = "explains", request = list(steps = list(fit = list(formula = "~ Age + system('id')"))))))
  expect_match(body$needs[[1]]$message, "^`system\\(\\)` cannot be used in a model here \\('Variables fitted' in the Fitted variables box\\)\\. A model can use the project's columns, \\+ - : \\* / \\^ %in%")

  # Other text with a `~`, in a control that is no model's.
  body <- response_json(op$post("/api/page/run", list(page = "ordination", request = list(steps = list(test = list(groups = hostile(canary$code)[[2]]))))))
  expect_identical(body$needs[[1]]$param, "groups")
  expect_match(body$needs[[1]]$message, "has a ~ in it, which only a model can have", fixed = TRUE)
  expect_false(canary$fired())

  # An administrator finds them, with whose they were; a slip is not among them.
  op$post("/api/page/run", list(page = "explains", request = list(steps = list(fit = list(formula = "~ Agge")))))
  seen <- Filter(function (e) identical(e$event, "model_refused"), log())
  # The first five of one person's in the hour, and every hundredth.
  expect_identical(vapply(seen, `[[`, 1L, "count"), 1:5)
  for (i in 1:120) log_refused(op$REQ, "explains", list(structure(list(step = "fit", param = "formula", message = "x"), refused = TRUE)))
  op$REQ$SESSION <- list(user_id = 77L)
  for (i in 1:220) log_refused(op$REQ, "explains", list(structure(list(step = "fit", param = "formula", message = "x"), refused = TRUE)))
  expect_identical(vapply(Filter(function (e) identical(e$user_id, 77L), log()), `[[`, 1L, "count"), c(1:5, 100L, 200L))
  op$REQ$SESSION <- list()
  # An hour later, they are counted anew.
  expect_identical(refused_count("u77", as.numeric(Sys.time()) + 3700), 1L)
  expect_false(any(grepl("Agge", vapply(seen, `[[`, "", "message"))))
  user <- DBI::dbGetQuery(op$DB, "SELECT user_id FROM sessions WHERE session_key = ?", params = list(op$session$session_key))$user_id
  expect_identical(unique(vapply(seen, function (e) as.integer(e$user_id), 1L)), as.integer(user))
  expect_true(all(vapply(seen, `[[`, TRUE, "is_guest")))
  expect_identical(seen[[1]]$page, "explains")

  # Nor is one started just after a restart, when the project's summary is
  # not in memory and a worker would make the checks.
  op$REQ$MEMO <- NULL
  local_mocked_bindings(known_summary = function (REQ) NULL)
  for (request in list(
    list(steps = list(fit = list(formula = hostile(canary$code)[[1]]))),
    list(plot = list(args = list(groups = hostile(canary$code)[[2]])))))
    expect_length(response_json(op$post("/api/page/run", list(page = "explains", request = request)))$needs, 1L)
  expect_false(canary$fired())
})


test_that("the app's tools refuse it as the page does", {

  canary <- local_canary()
  mcp    <- local_mcp()
  # As an app uses it: the project is looked at first.
  mcp$call("describe_page", list(project = "hmp50", page = "explains"))
  local_mocked_bindings(work_page = function (...) stop("a page was run"))

  for (tool in c("run_page", "download_page")) for (text in hostile(canary$code)[-c(4:6, 10, 13)]) {
    args <- list(project = "hmp50", page = "explains", request = list(steps = list(fit = list(formula = text))))
    if (tool == "download_page") args$what <- "code"
    out  <- mcp$call(tool, args)
    expect_match(paste(unlist(out), collapse = " "), "in a model here|one expression|comes before the ~|takes one column|no column", info = text)
    expect_false(canary$fired(), info = text)
  }
})


test_that("a request stored before there was a check is checked when it is run again", {

  canary <- local_canary()
  op     <- local_open_project()
  page   <- "explains"
  good   <- list(steps = list(fit = list(formula = "~ Age")))
  bad    <- function (text) list(steps = list(fit = list(formula = text)))

  # A result kept for the Report, its stored request then made what an
  # earlier version would have stored.
  run  <- response_json(op$post("/api/page/run", list(page = page, request = good)))
  expect_null(run$needs)
  kept <- response_json(op$post("/api/report/keep", list(page = page, request = good)))
  expect_false(is.null(kept$item_id))
  for (text in hostile(canary$code)[c(1:3, 9)]) {
    json <- as.character(jsonlite::toJSON(bad(text), auto_unbox = TRUE))
    expect_identical(DBI::dbExecute(op$DB, "UPDATE report_items SET request = ? WHERE item_id = ?", params = list(json, kept$item_id)), 1L)
    op$post("/api/report/list")
    out <- op$post("/api/report/download", list(format = "html"))
    expect_identical(out$status, 200L, info = out$body)
    html <- paste(readLines(file.path(op$temp, basename(response_json(out)$download_url)), warn = FALSE), collapse = "\n")
    expect_match(html, "in a model here|comes before the ~", info = text)
    expect_false(canary$fired(), info = text)
  }

  # It cannot be kept today.
  expect_identical(op$post("/api/report/keep", list(page = page, request = bad(hostile(canary$code)[[1]])))$status, 400L)

  # The visit log, from which the page opens its last settings: they come
  # back to the browser, which sends them as any other.
  DBI::dbExecute(op$DB, "UPDATE page_visits SET request = ?", params = list(as.character(jsonlite::toJSON(bad(hostile(canary$code)[[2]]), auto_unbox = TRUE))))
  expect_lt(op$post("/api/page/visits", list(page = page))$status, 500L)
  expect_false(canary$fired())
})


test_that("the names of an upload's columns, values and ranks are never code", {

  canary <- local_canary()
  code   <- canary$code
  biom   <- rbiom::hmp50$clone()
  n      <- biom$n_samples

  # What a name of a column can be made of. Those of the first set are plain
  # names to every reader; those of the second mieco could take for code.
  # (Of the first, too, some that a file on Windows cannot be called.)
  paths <- c("a:*?\"<>|b", "CON", "ends in a dot.", "a/b", "\u00e9t\u00e9")
  fine <- c(code, sprintf("{%s}", code), "log", "c", "I", "Condition", "a b); (c", "1", "if", paths)
  odd  <- c(sprintf("a` + %s + `b", code), sprintf("{%s; ~ Age}", code), "x\\")
  set.seed(3)
  for (name in c(fine, odd)) biom$metadata[[name]] <- if (name %in% c("log", "c")) rnorm(n) + 10 else factor(rep(c("u", "v"), length.out = n))
  # And a value of one: the level of a group.
  evil <- sprintf("({%s; ~ Age})", code)
  biom$metadata[["Kind"]] <- factor(rep(c("plain", evil), length.out = n))

  file <- withr::local_tempfile(fileext = ".biom")
  rbiom::write_biom(biom, file, format = "json")
  op   <- local_open_project()
  resp <- op$upload(file, "names.biom")
  expect_identical(resp$status, 200L)
  BIOM <- response_json(resp)$BIOM
  expect_false(canary$fired())
  expect_true(all(c(fine, odd) %in% field_names(BIOM)))
  expect_identical(unname(unlist(BIOM$state$columns[odd])), rep("ignore", length(odd)))

  # The first set work as names, in a control and in a model, as text and by
  # name alone.
  ask <- function (page, steps, ...) response_json(op$post("/api/page/run", list(page = page, request = list(steps = steps, ...))))
  for (name in c(code, "log", "if", paths)) {
    out <- ask("explains", list(fit = list(formula = list(name, "Age"))))
    expect_figure(out, name)
    out <- ask("explains", list(fit = list(formula = sprintf("~ `%s` + log(Age)", name))))
    expect_figure(out, name)
    expect_match(out$prep_warnings[[1]], "Left out 'a` \\+ ")
    expect_false(canary$fired(), info = name)
    # The R code has it as a name.
    names <- all.names(parse(text = out$code))
    expect_false("options" %in% names)
  }
  out <- ask("ordination", list(dist = list(metric = "bray"), test = list(groups = code)))
  expect_figure(out)
  expect_false("options" %in% all.names(parse(text = out$code)))
  # The model atima makes of them, for a method that takes one.
  op$post("/api/project/state", list(state = list(confirmed = TRUE, roles = list(group = "Body Site", covariates = list(code, "if")))))
  out <- ask("da-test", list(test = list(test = "linda")))
  expect_figure(out)
  expect_false(canary$fired())

  # The second set are left out, and cannot be brought back.
  for (name in odd) {
    for (steps in list(list(fit = list(formula = list(name))), list(fit = list(formula = name))))
      expect_identical(ask("explains", steps)$needs[[1]]$param, "formula", info = name)
    expect_identical(ask("ordination", list(test = list(groups = name)))$needs[[1]]$param, "groups", info = name)
    expect_identical(op$post("/api/project/state", list(state = list(confirmed = TRUE, columns = stats::setNames(list("categorical"), name))))$status, 400L)
    expect_false(canary$fired(), info = name)
  }
  # A state stored before that was so.
  DBI::dbExecute(op$DB, "UPDATE drafts SET state = ?", params = list(as.character(jsonlite::toJSON(auto_unbox = TRUE, list(
    confirmed = TRUE, columns = stats::setNames(rep(list("categorical"), 3), odd), roles = list(group = odd[[2]], covariates = list(odd[[1]])))))))
  for (page in c("ordination", "explains", "da-test", "alpha")) {
    op$post("/api/page/schema", list(page = page))
    ask(page, structure(list(), names = character(0)))
    expect_false(canary$fired(), info = page)
  }

  # A value with a `~` is a value: where one is chosen, it is refused.
  out <- ask("da-test", list(test = list(test = "ancombc2", groups = "Kind", reference = evil)))
  expect_false(canary$fired())
  # And the groups themselves are drawn and tested.
  out <- ask("ordination", list(test = list(groups = "Kind")))
  expect_figure(out)
  expect_false(canary$fired())
})


test_that("a worker checks what it is given again, whatever was said before", {

  canary <- local_canary()
  for (text in hostile(canary$code)[1:3]) {
    expect_error(mieco_call("envfit", list(mieco::pcoa(mieco::bray(rbiom::hmp50)), formula = text, data = rbiom::hmp50), columns_known(rbiom::hmp50$metadata)), class = "atima_refused")
    expect_error(mieco_judge("envfit", list(formula = text), list(columns = list(Age = list(class = "numeric")))), class = "atima_refused")
    expect_error(mieco_call("permanova", list(NULL, groups = text), "Age"), class = "atima_refused")
    expect_error(mieco_args(list(sets = list(a = text, b = "Age")), "Age"), class = "atima_refused")
    expect_error(mieco_args(list(formula = list(terms = c("Age", text))), "Age"), class = "atima_refused")
    expect_error(mieco_args(list(formula = list(terms = "Age", splines = list(list(var = text, df = 3)))), "Age"), class = "atima_refused")
  }
  # Code itself, a function, a table or anything with a class is no value.
  for (odd in list(matrix("~ Age"), data.frame(a = "x"), factor("a"), as.POSIXct(0), new.env(), as.name("Age"), raw(1), 1i))
    for (arg in c("groups", "formula", "given", "sets")) expect_error(mieco_args(stats::setNames(list(odd), arg), "Age"), class = "atima_refused")
  expect_error(mieco_args(list(groups = quote(system("id"))), "Age"), class = "atima_refused")
  expect_error(mieco_args(list(groups = system), "Age"), class = "atima_refused")
  expect_error(mieco_args(list(formula = ~ Age), "Age"), class = "atima_refused")
  expect_false(canary$fired())

  # What mieco's own models of columns look like is taken.
  parts <- list(terms = c("Age", "Body Site"), interactions = list(c("Age", "Sex")), splines = list(list(var = "BMI", df = 3)), random = list(group = "Sex"))
  expect_identical(mieco_args(list(formula = parts), c("Age", "Body Site", "Sex", "BMI")), list(formula = parts))
  expect_identical(mieco_args(list(sets = list(a = c("Age", "BMI"), b = "~ Sex")), c("Age", "BMI", "Sex")), list(sets = list(a = c("Age", "BMI"), b = "~ Sex")))
})


test_that("what somebody typed stays a comment in the Report's script", {

  # A script is run by whoever downloads it, not only by who wrote a caption.
  canary   <- local_canary()
  captions <- c(paste0("Mine\n", canary$code), paste0("Mine\r", canary$code, "\u2028", canary$code), "Plain")
  made     <- list(
    list(sections = list(head = "x <- 1", prep = "x <- x + 1", body = "x", alters = FALSE)),
    list(sections = list(head = "x <- 1", prep = "x <- x + 1", body = "x", alters = FALSE)),
    list(error = paste0("no\n", canary$code)) )
  code <- report_code(made, captions)
  file <- withr::local_tempfile(fileext = ".R")
  writeLines(code, file)
  source(file, local = TRUE)
  expect_false(canary$fired())
  expect_false("options" %in% all.names(parse(file)))
  expect_match(code, "# 1. Mine options(", fixed = TRUE)
  expect_match(code, "# 3. Plain: could not be made again (no options(", fixed = TRUE)
})


test_that("a model given as its parts, or with the line ends of Windows, is taken from a page and from an app", {

  # The project's columns, for a method that takes each of the parts.
  op  <- local_open_project()
  mcp <- local_mcp()
  mcp$call("describe_page", list(project = "hmp50", page = "alpha"))
  cases <- list(
    list('{"terms":["Sex"],"interactions":[["Sex","Age"]]}', "~ Sex + Sex:Age"),
    list('{"terms":["Sex","Age"],"interactions":[["Sex","Age"],["Sex","BMI"]]}', "~ Sex + Age + Sex:Age + Sex:BMI"),
    list('{"terms":["Sex"],"interactions":[["Sex","Age"],["Sex","BMI","Age"]]}', "~ Sex + Sex:Age + Sex:BMI:Age"),
    list('{"terms":["Sex"],"splines":[{"var":"Age","df":3}]}', "~ Sex + splines::ns(Age, 3)"),
    list('{"terms":["Sex"],"splines":[{"var":"Age","df":3},{"var":"BMI","df":2}]}', "~ Sex + splines::ns(Age, 3) + splines::ns(BMI, 2)"),
    list('"~ Sex +\\r\\n  Age"', "~Sex + Age"), list('"~ Sex + Age\\r\\n"', "~Sex + Age"), list('"~ Sex\\r+ Age"', "expression") )

  body <- function (json) charToRaw(sprintf('{"page":"alpha","request":{"steps":{"test":{"test":"alpha_lm","formula":%s}}}}', json))
  for (x in cases) {
    # (As it is sent: the tests' own JSON writer would not make these.)
    request <- fake_request("POST", "/api/page/run", body(x[[1]]), op$session)
    out     <- response_json(handle_request(request, op$app))
    tool    <- mcp$send(mcp_http(sprintf(
      '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"run_page","arguments":{"project":"hmp50","page":"alpha","request":{"steps":{"test":{"test":"alpha_lm","formula":%s}}}},"_meta":%s}}',
      x[[1]], jsonlite::toJSON(mcp_request_meta(), auto_unbox = TRUE)),
      c("mcp-protocol-version" = mcp_version, "mcp-method" = "tools/call", "mcp-name" = "run_page")))
    tool    <- response_json(tool)$result$structuredContent
    if (identical(x[[2]], "expression")) {
      expect_match(out$needs[[1]]$message, "one expression", info = x[[1]])
      next
    }
    expect_match(gsub("\\s+", " ", out$code), sprintf('formula = "%s"', x[[2]]), fixed = TRUE, info = x[[1]])
    expect_match(gsub("\\s+", " ", tool$code), sprintf('formula = "%s"', x[[2]]), fixed = TRUE, info = x[[1]])
  }
})


test_that("JSON from outside is read, and never opened as a file or an address", {

  file <- withr::local_tempfile(fileext = ".json")
  writeLines('{"page":"ordination","request":{}}', file)
  op   <- local_open_project()

  # A body that is a path, or an address, is no JSON.
  asked <- 0L
  local_mocked_bindings(url = function (...) { asked <<- asked + 1L; stop("an address was opened") }, .package = "base")
  for (text in c(file, paste0("file://", file), "http://127.0.0.1:9/x", "https://127.0.0.1:9/x", "~")) {
    expect_error(json_read(text), info = text)
    resp <- handle_request(fake_request("POST", "/api/page/run", charToRaw(text), op$session), op$app)
    expect_identical(resp$status, 400L, info = text)
    expect_match(resp$body, "The request body could not be read", info = text)
    expect_match(handle_request(mcp_http(text), op$app)$body, "Parse error", info = text)
    expect_error(oauth_client_read("https://app.example/x", text), "is not a JSON object", info = text)
  }
  expect_identical(asked, 0L)

  # What a value is does not depend on how long its parts are.
  expect_identical(json_read('[["a","b"],["c","d"]]'), list(c("a", "b"), c("c", "d")))
  expect_identical(json_read('[{"a":1},{"a":2}]'), list(list(a = 1L), list(a = 2L)))
  expect_identical(json_read('[["a"]]'), list("a"))
})


test_that("an argument without a plain name is refused, whichever way it comes", {

  canary <- local_canary()
  code   <- sprintf("(%s)", canary$code)
  bad    <- c("...", "..1", "..12", "", " ", "a b", "1", "_x", "a`b", ".x", "x-y", "formula ", "\u00e9")
  for (name in bad) expect_error(mieco_args(stats::setNames(list(code), name), "Age"), "without a name|not the name of one", info = name)
  expect_error(mieco_args(stats::setNames(list(1, 2), c("groups", NA)), "Age"), "without a name")
  expect_error(mieco_args(list(1), "Age"), "without a name")
  expect_silent(arg_names_checked(list()))

  op  <- local_open_project()
  mcp <- local_mcp()
  mcp$call("describe_page", list(project = "hmp50", page = "ordination"))
  ask <- function (name, where) {
    args <- sprintf('{%s:%s}', jsonlite::toJSON(name, auto_unbox = TRUE), jsonlite::toJSON(code, auto_unbox = TRUE))
    sprintf(if (where == "step") '{"steps":{"test":%s}}' else '{"plot":{"args":%s}}', args)
  }
  both <- function () for (name in c("...", "..1", "", "a b")) for (where in c("step", "plot")) {
    json <- ask(name, where)
    for (path in c("/api/page/run", "/api/page/resolve")) {
      resp <- handle_request(fake_request("POST", path, charToRaw(sprintf('{"page":"ordination","request":%s}', json)), op$session), op$app)
      # (`resolve` with nothing known of the project has nothing to say.)
      if (path == "/api/page/run" || known) if (!(path == "/api/page/resolve" && where == "plot")) {
        expect_identical(resp$status, 400L, info = paste(path, json))
        expect_match(resp$body, "without a name|not the name of one", info = paste(path, json))
      }
    }
    out <- mcp$call("run_page", list(project = "hmp50", page = "ordination", request = json_read(json, vectors = FALSE)))
    expect_true(out$isError, info = json)
    expect_match(out$content[[1]]$text, "without a name|not the name of one", info = json)
    expect_false(canary$fired(), info = json)
  }
  known <- TRUE
  both()
  # And when a worker would make the checks.
  local_mocked_bindings(known_summary = function (REQ) NULL)
  local_mocked_bindings(work_page = function (...) stop("a worker was given this"))
  known <- FALSE
  both()

  # An app's model is refused there too, before a worker.
  for (text in hostile(canary$code)[1:3]) {
    out <- mcp$call("run_page", list(project = "hmp50", page = "explains", request = list(steps = list(fit = list(formula = text)))))
    expect_match(paste(unlist(out), collapse = " "), "in a model here", info = text)
    expect_false(canary$fired())
  }
})


test_that("a name goes into a model only when it is safe there, whatever the list of columns says", {

  bad <- c("~weird", "b`t", "back\\slash", "")
  for (name in setdiff(bad, "")) {
    expect_error(model_text(name, c("Age", bad)), "cannot be used in a model", class = "atima_model_error", info = name)
    expect_error(model_checked(call("~", as.name(name)), c("Age", bad)), "cannot be used in a model", class = "atima_model_error", info = name)
    expect_error(mieco_args(list(formula = list(terms = name)), c("Age", bad)), class = "atima_refused", info = name)
  }
  expect_identical(column_unsafe(c(bad, NA, "Age", "a b", "a\nb", "{x}", "\u00e9", "TRUE")), c(rep(TRUE, 5), rep(FALSE, 6)))

  # The columns must be given; without them there is a look, and nothing to use.
  for (f in list(model_text, model_checked, model_parse, mieco_args, mieco_call)) expect_true(identical(formals(f)$columns, quote(expr = )))
  expect_error(model_checked(quote(~ Age), NULL))
  expect_error(mieco_args(list(formula = "~ Age"), NULL))
  expect_null(model_looked("~ system"))
  expect_null(mieco_looked(list(formula = "~ `a b` + letters", groups = "x")))
  expect_error(mieco_looked(list(formula = "~ I(system('id'))")), class = "atima_refused")
})


test_that("a kept state is checked again when it is used again", {

  summary <- biom_summary(rbiom::hmp50)
  good    <- list(confirmed = TRUE, data_type = "counts", roles = list(group = "Body Site", covariates = "Age"),
                  columns = list(Sex = "categorical"), preparation = list(depth = list(route = "rarefy", depth = 1000L, seed = 0L)))
  expect_identical(state_replayed(good, summary), state_effective(good, summary$detected))
  expect_identical(state_replayed(list(), summary), state_effective(list(), summary$detected))
  # A role of a column that is ignored is let go, as in a state in use.
  expect_null(state_replayed(utils::modifyList(good, list(columns = list(Age = "ignore"))), summary)$roles$covariates)

  canary <- local_canary()
  code   <- canary$code
  bad    <- list(
    list(roles = list(group = code)), list(roles = list(control = list(column = "Sex", levels = code))), list(columns = stats::setNames(list("numeric"), code)),
    list(columns = list(Sex = code)), list(preparation = list(rank = code)), list(preparation = list(samples = stats::setNames(list("a"), code))),
    list(preparation = list(samples = list(Sex = code))), list(preparation = list(filter = list(prevalence = code))),
    list(preparation = list(depth = list(route = "rarefy", depth = code))), list(data_type = code), list(other = code) )
  for (x in bad) expect_error(state_replayed(utils::modifyList(good, x), summary), "no longer suit it", class = "atima_http_error")

  # In a Report, that result says so.
  op   <- local_open_project()
  req  <- list(steps = list(fit = list(formula = "~ Age")))
  item <- response_json(op$post("/api/report/keep", list(page = "explains", request = req)))$item_id
  for (x in bad[c(1, 5, 8)]) {
    json <- as.character(jsonlite::toJSON(utils::modifyList(good, x), auto_unbox = TRUE))
    DBI::dbExecute(op$DB, "UPDATE report_items SET state = ? WHERE item_id = ?", params = list(json, item))
    out  <- response_json(op$post("/api/report/view"))
    expect_match(unlist(out$items[[1]]$error), "no longer suit it", info = json)
    expect_false(canary$fired(), info = json)
  }
})


# mieco is a library that reads formulas, and atima's check rests on knowing
# where. These tests fail when mieco has a new place, for somebody to look at
# before it is on a server.

test_that("mieco takes a model's text where atima thinks it does, and nowhere else", {

  expect_identical(lapply(model_args(), sort), list(model = c("formula", "phi_formula", "reduced"), columns = "given", sets = "sets"))

  # The arguments a request can give whose description speaks of a formula,
  # and that take none: a column, a term's name, a choice, a switch. One that
  # is not here is new: does it take a model's text? Then `model_args()` must
  # have it; else it goes on this list.
  known <- c("split", "groups", "term", "by", "trend", "keep", "variability", "test", "...", "strata_method", "contrast", "standardize",
             "css_offset", "supplies", "parameter")
  found <- list()
  for (entry in mieco_schema()) for (p in c(entry$params, unlist(lapply(entry$kinds, function (k) c(k$args, k$split$args)), recursive = FALSE)))
    if (!isTRUE(p$r_only) && !p$name %in% unlist(model_args()) && any(grepl("formula|~", unlist(p), ignore.case = TRUE))) found[[p$name]] <- c(found[[p$name]], entry$fn)
  expect_identical(setdiff(names(found), known), character(0))
  # None of them is of a type that is a model's.
  types <- unique(unlist(lapply(mieco_schema(), function (entry) vapply(Filter(function (p) p$name %in% known, entry$params), function (p) as.character(p$type), ""))))
  expect_identical(intersect(types, c("model", "formula", "column_sets")), character(0))

  # The functions atima calls that pass arguments on (`...`), and to what:
  # the arguments of the method chosen, which `mieco_args()` knows by name.
  # The others' `...` only R can give.
  fns  <- unique(unlist(lapply(page_registry(), function (p) lapply(p$chain, function (s) unlist(s$fn)))))
  dots <- lapply(stats::setNames(nm = fns), function (f) Filter(function (p) identical(p$type, "dots"), mieco_entry(f)$params)[1][[1]])
  dots <- Filter(Negate(is.null), dots)
  on   <- vapply(dots, function (p) if (isTRUE(p$r_only)) "R only" else as.character(p$to %||% ""), "")
  expect_mapequal(on, c(
    alpha_test = "test", batch_correct = "method", count_ord = "method", da_sensitivity = "test", da_test = "test", dist_ord = "method",
    dist_test = "test", feature_assoc = "method", feature_volatility = "R only", mantel_regression = "R only", plot_abundance = "R only",
    plot_composition = "R only", plot_ternary = "R only", varpart = "R only", varpart_hierarchical = "R only" ))
})


test_that("mieco writes the names of columns into its models as names", {

  skip_on_cran()
  canary <- local_canary()
  # Names that are code when they are not in backticks, and that atima lets by.
  names  <- c(sprintf("(%s)", canary$code), sprintf("a <- %s", canary$code), sprintf("x + %s", canary$code))
  expect_identical(column_unsafe(names), rep(FALSE, 3))

  biom <- rbiom::hmp50$clone()
  n    <- biom$n_samples
  set.seed(9)
  biom$metadata[[names[[1]]]] <- factor(rep(c("u", "v"), length.out = n))
  biom$metadata[[names[[2]]]] <- round(rnorm(n, 50, 9), 1)
  biom$metadata[[names[[3]]]] <- factor(rep(seq_len(n / 2), 2))
  g <- names[[1]]; x <- names[[2]]; s <- names[[3]]
  dm    <- mieco::bray(biom)
  alpha <- mieco::alpha_div(biom, "shannon")
  known <- columns_known(biom$metadata)

  ran   <- character(0)
  try_one <- function (fn, input, ...) {
    args <- list(...)
    out  <- tryCatch(suppressMessages(suppressWarnings(mieco_call(fn, c(list(input), args, list(data = biom)), known))), error = identity)
    expect_false(canary$fired(), info = paste(fn, paste(names(args), collapse = ", ")))
    if (!inherits(out, "error")) ran <<- c(ran, paste(fn, paste(names(args), collapse = " ")))
  }
  model <- sprintf("~ `%s` + `%s`", g, x)
  bars  <- sprintf("~ `%s` + (1 | `%s`)", g, s)
  for (a in list(list(groups = g), list(groups = g, given = x), list(groups = c(g, x)), list(formula = model), list(groups = g, strata = s, permutations = 9)))
    for (t in c("permanova", "dbrda", "mirkat")) do.call(try_one, c(list("dist_test", dm, test = t), a))
  for (a in list(list(groups = g), list(formula = model), list(formula = bars), list(groups = g, given = x), list(formula = model, term = g)))
    for (t in c("alpha_lm", "alpha_gam", "alpha_clme", "alpha_wilcoxon")) do.call(try_one, c(list("alpha_test", alpha, test = t), a))
  try_one("alpha_test", alpha, test = "alpha_gam", formula = sprintf("~ s(`%s`, by = `%s`, k = 4)", x, g))
  try_one("alpha_test", alpha, test = "alpha_wilcoxon", groups = g, subjects = s)
  for (a in list(list(groups = g), list(groups = g, given = x), list(formula = model, term = g), list(formula = bars, term = g)))
    for (t in c("linda", "da_lm", "ancombc2", "maaslin3", "corncob", "limma_voom", "deseq2", "da_wilcoxon"))
      do.call(try_one, c(list("da_test", mieco::count_rollup(biom, "Phylum"), test = t), a))
  for (m in c("dbrda", "capscale")) { try_one("dist_ord", dm, method = m, groups = g, given = x); try_one("dist_ord", dm, method = m, formula = model) }
  for (m in c("rda", "cca")) try_one("count_ord", biom, method = m, groups = g, given = x)
  try_one("envfit", mieco::pcoa(dm), formula = c(g, x))
  try_one("bioenv", dm, formula = x)
  try_one("forward_select", dm, formula = c(g, x), permutations = 9)
  try_one("mantel_regression", dm, formula = sprintf("~ `%s`", x), permutations = 9)
  try_one("varpart", dm, sets = list(a = g, b = x))
  try_one("varpart_hierarchical", dm, sets = list(a = g, b = x))
  try_one("batch_correct", biom, method = "combat", batch = g, formula = sprintf("~ `%s`", x))
  try_one("permanova", dm, groups = g, split = "Sex", permutations = 9)

  # They are what they are for: most of them ran.
  expect_gt(length(ran), 40L)
  for (fn in c("dist_test", "alpha_test", "da_test", "dist_ord", "count_ord", "envfit", "varpart")) expect_true(any(startsWith(ran, fn)), info = fn)
})


test_that("a model that is too large to fit is refused, with what makes it large", {

  meta    <- data.frame(Age = 1:60 + 0.5, BMI = 1:60 + 0, Site = rep(c("a", "b", "c"), 20), Who = sprintf("p%02d", 1:60), Many = sprintf("m%02d", 1:60), Sex = c("F", "M"), stringsAsFactors = TRUE)
  columns <- columns_known(meta)
  size    <- function (text) { x <- model_size(model_checked(model_parse(text, columns), columns)[[2]], columns); unlist(x) }

  # What is known of it, against the columns R makes (a term's reference
  # group, which the count has, is not one).
  expect_equal(size("~ Age"), c(terms = 1, columns = 1, smooths = 0))
  expect_equal(size("~ Site * Age")[["columns"]], 3 + 1 + 3)
  expect_equal(size("~ (Site + Age + BMI)^2")[["terms"]], length(attr(terms(~ (Site + Age + BMI)^2), "term.labels")))
  expect_equal(size("~ .^2")[["terms"]], choose(6, 1) + choose(6, 2))
  expect_equal(size("~ poly(Age, 3) + splines::ns(BMI, 4)")[["columns"]], ncol(model.matrix(~ poly(Age, 3) + splines::ns(BMI, 4), meta)) - 1)
  expect_equal(size("~ s(Age, k = 7)")[["smooths"]], 7)
  expect_equal(size("~ s(Age)")[["smooths"]], 10)
  expect_equal(size("~ s(Age, by = Site, k = 7)")[["smooths"]], 21)
  expect_equal(size("~ te(Age, BMI, k = c(4, 6))")[["smooths"]], 24)
  expect_equal(size("~ te(Age, BMI)")[["smooths"]], 25)
  expect_equal(size("~ s(Who, bs = 're') + Age"), c(terms = 2, columns = 61, smooths = 0))
  expect_equal(size("~ s(Age, Who, bs = 'fs', k = 5)")[["smooths"]], 300)
  expect_equal(size("~ s(Age, Site, bs = 'fs')")[["smooths"]], 30)
  # `k` is less than what the penalty leaves alone, and one smooth made as
  # another is.
  expect_equal(size("~ s(Age, BMI, m = 6, k = 5)")[["smooths"]], choose(7, 2) + 1)
  expect_equal(size("~ s(Age, k = 100, id = 1) + s(BMI, k = 5, id = 1) + s(Age, k = 5, id = 2)")[["smooths"]], 205)
  expect_equal(size("~ s(Who, bs = 're') + s(Site, k = 5, bs = 're')")[["smooths"]], 0)
  # Numbers made groups, and columns that a function makes more of.
  expect_equal(size("~ factor(Age)")[["columns"]], 60)
  expect_equal(size("~ factor(Age > 40)")[["columns"]], 2)
  expect_equal(size("~ I(Site)")[["columns"]], 3)
  expect_equal(size("~ I(cbind(Age, BMI)):poly(Age, 3)")[["columns"]], 6)
  expect_equal(size("~ poly(cbind(Age, BMI), 3)")[["columns"]], ncol(poly(cbind(meta$Age, meta$BMI^2), 3)))
  expect_match(refusal_of("~ factor(Age):factor(BMI):Site", columns), "more than the 10,000", fixed = TRUE)
  known <- columns_known(mieco::mieco_data(rbiom::hmp50)[["columns"]])
  expect_identical(attr(known, "distinct")[["Age"]], length(unique(rbiom::hmp50$metadata$Age)))
  expect_equal(attr(known, "samples"), 50)
  expect_equal(size("~ interaction(Site, Sex)")[["columns"]], 6)
  expect_equal(size("~ Age + (Age | Who)")[["columns"]], 1 + 2 * 60)

  expect_match(refusal_of("~ te(Age, BMI, k = c(200, 200))", columns), "have up to 40,000 coefficients, more than the 400 that can be fitted here: lower k", fixed = TRUE)
  expect_match(refusal_of("~ Site * Who * Many", columns), "columns when it is written out, more than the 10,000", fixed = TRUE)
  expect_match(refusal_of("~ interaction(Site, Who, Many)", columns), "more than the 10,000", fixed = TRUE)
  expect_null(refusal_of("~ Site * Who", columns))
  for (text in c("~ s(Age, bs = c('tp', 're'), k = 200) + s(BMI, bs = c('tp', 're'), k = 200)", "~ s(Age, BMI, m = 20)", "~ s(a, b, c, d, e, m = 50)"))
    expect_false(is.null(refusal_of(text, c(columns, letters))), info = text)
  expect_match(refusal_of("~ s(a, b, c, d, e, m = 9)", letters), "coefficients, more than the 400", fixed = TRUE)
  # A model given as its parts is as large.
  parts <- function (...) tryCatch({ mieco_args(list(formula = list(...)), columns); NULL }, atima_refused = function (e) e$needs[[1]]$message)
  expect_null(parts(terms = "Site", interactions = list(c("Site", "Who"))))
  expect_match(parts(interactions = list(c("Site", "Who", "Many"))), "more than the 10,000", fixed = TRUE)
  # At the control, with no worker.
  op   <- local_open_project()
  local_mocked_bindings(job = function (...) stop("a job was started"))
  body <- response_json(op$post("/api/page/run", list(page = "alpha", request = list(steps = list(test = list(test = "alpha_gam", formula = "~ te(Age, BMI, k = 30)"))))))
  expect_match(body$needs[[1]]$message, "900 coefficients", fixed = TRUE)
})


test_that("no smooth that mgcv makes has more coefficients than were counted", {

  skip_if_not_installed("mgcv")
  # (mieco's, and not a package that atima names.)
  make <- getExportedValue("mgcv", "smoothCon")
  set.seed(1)
  n    <- 400
  data <- data.frame(a = runif(n), b = runif(n), c = runif(n), d = runif(n), e = runif(n), g = factor(rep(letters[1:4], n / 4)), h = factor(rep(letters[1:5], n / 5)))
  cols <- columns_known(data)
  vars <- function (d) paste(letters[seq_len(d)], collapse = ", ")
  orders <- c("", ", m = 1", ", m = 4", ", m = c(4, 1)", ", m = -1")
  made <- c(
    unlist(lapply(c("tp", "ts", "cr", "cs", "cc", "ps", "cp", "bs", "ds", "gp", "ad", "sos"), function (bs) unlist(lapply(1:5, function (d) outer(sprintf('s(%s, bs = "%s"', vars(d), bs), as.vector(outer(c("", ", k = 3", ", k = 15"), orders, paste0)), paste0))))),
    outer(c('s(a, g, bs = "fs"', 's(a, b, g, bs = "fs"', 's(a, g, bs = "sz"', 's(a, g, h, bs = "sz"', "s(a, by = g"), c("", ", k = 5", ", m = 1"), paste0),
    outer(outer(outer(c("te", "ti", "t2"), c("(a, b", "(a, b, c"), paste0), c("", ", k = 2", ", k = 4", ", k = c(2, 6)"), paste0), c("", ', bs = "tp"', ', bs = c("cr", "ts")', ", m = 5", ", m = c(1, 4)"), paste0),
    "te(a, b, c, d = c(2, 1)", "te(a, b, c, d = c(2, 1), m = 5", "te(a, b, c, d = c(2, 1), k = c(10, 4)", 'te(a, g, bs = c("tp", "re"), k = 5', "t2(a, b, full = TRUE" )
  made <- unique(paste0(made, ")"))
  ran  <- 0L
  for (text in made) {
    size <- model_size(model_parse(paste("~", text), cols)[[2]], cols)[["smooths"]]
    if (size > 300) next   # (slow to make)
    real <- tryCatch(sum(vapply(suppressWarnings(make(eval(str2lang(text), asNamespace("mgcv")), data)), function (s) ncol(s$X), 1)), error = function (e) NA)
    if (is.na(real)) next
    ran  <- ran + 1L
    expect_lte(real, size, label = text)
  }
  expect_gt(ran, 300L)
})


test_that("a model's parts are checked for how each is made", {

  columns <- c("Age", "BMI", "Sex", "Site")
  said    <- function (...) tryCatch({ mieco_args(list(formula = list(...)), columns); NULL }, atima_refused = function (e) e$needs[[1]]$message)

  expect_null(said(terms = "Age"))
  expect_null(said(terms = list("Age", "Sex"), condition = "Site"))
  expect_null(said(terms = character(0), interactions = list(c("Age", "Sex"), list("BMI", "Sex")), splines = list(list(var = "BMI", df = 3L), list(var = "Age"))))
  expect_null(said(terms = "Age", random = list(group = "Site", slope = "Age", correlated = FALSE)))
  expect_null(said(terms = "Age", splines = NULL, random = list()))

  for (df in list(c(2, 3), 0, 2.5, 51, 1e6, "3", TRUE, NA, list(3), -1))
    expect_match(said(terms = "Sex", splines = list(list(var = "Age", df = df))), "one whole number from 1 to 50", fixed = TRUE, info = deparse(df))
  expect_match(said(terms = "Sex", splines = list(list(df = 3))), "one column, its var", fixed = TRUE)
  expect_match(said(terms = "Sex", splines = list(list(var = c("Age", "BMI"), df = 3))), "one column, its var", fixed = TRUE)
  expect_match(said(terms = "Sex", splines = list(var = "Age", df = 3)), "splines are a list", fixed = TRUE)
  expect_match(said(terms = "Sex", splines = list(list(var = "Age", knots = 3))), "no part 'knots'", fixed = TRUE)
  expect_match(said(terms = "Sex", splines = "Age"), "splines are a list", fixed = TRUE)
  expect_match(said(terms = "Sex", interactions = c("Age", "Sex")), "lists of two or more", fixed = TRUE)
  expect_match(said(terms = "Sex", interactions = list("Age")), "joins two or more", fixed = TRUE)
  expect_match(said(terms = 5), "terms are the names of columns", fixed = TRUE)
  expect_match(said(terms = list(list("Age"))), "terms are the names of columns", fixed = TRUE)
  expect_match(said(terms = "Age", condition = TRUE), "condition are the names of columns", fixed = TRUE)
  expect_match(said(terms = "Age", random = list(slope = "Age")), "needs one column as its group", fixed = TRUE)
  expect_match(said(terms = "Age", random = list(group = c("Sex", "Site"))), "needs one column as its group", fixed = TRUE)
  expect_match(said(terms = "Age", random = list(group = "Site", slope = 1)), "of one column", fixed = TRUE)
  expect_match(said(terms = "Age", random = list(group = "Site", correlated = "no")), "TRUE or FALSE", fixed = TRUE)
  expect_match(said(terms = "Age", other = "Sex"), "no part 'other'", fixed = TRUE)
  expect_match(said(terms = "Nope"), "no column 'Nope'", fixed = TRUE)

  # What the page says of it, and the app's tool.
  op   <- local_open_project()
  body <- response_json(op$post("/api/page/run", list(page = "alpha", request = list(steps = list(test = list(test = "alpha_lm", formula = list(terms = I("Sex"), splines = list(list(var = "Age", df = c(2, 3))))))))))
  expect_match(body$needs[[1]]$message, "one whole number from 1 to 50", fixed = TRUE)
})


test_that("a worker does only atima's jobs, and an order nobody tests says so", {

  strict <- environment(get("job_function", asNamespace("atima")))$real
  for (bad in list("eval", "system", "stop_user", "store_file", "work_", "work_nothing", "", NA_character_, c("work_page", "eval"), quote(work_page)))
    expect_error(strict(bad), "There is no job")
  expect_identical(strict("work_page"), work_page)

  op   <- local_open_project()
  ask  <- function (test) response_json(op$post("/api/page/run", list(page = "alpha", request = list(steps = list(test = list(
    test = test, groups = "Sex", level_order = list("Male", "Female")))))))
  expect_true(level_order_idle %in% unlist(ask("alpha_wilcoxon")$warnings))
  expect_false(level_order_idle %in% unlist(ask("alpha_clme")$warnings))
})
