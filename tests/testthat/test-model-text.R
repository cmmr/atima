# What a request may say to mieco (R/model-text.R, R/mieco-calls.R): mieco
# reads a model's text, and any other text with a `~`, as R code, so what
# reaches it was checked. The payloads here only leave a file behind; each
# test asserts that they did not.

models <- function () jsonlite::fromJSON(test_path("fixtures", "models.json"), simplifyVector = FALSE)

# Code that leaves a trace if it is run, and whether it was.
local_canary <- function (env = parent.frame()) {
  file <- withr::local_tempfile(pattern = "canary", .local_envir = env)
  file <- gsub("\\", "/", file, fixed = TRUE)
  list(
    code  = sprintf("file.create('%s')", file),
    fired = function () { on.exit(unlink(file)); file.exists(file) } )
}

# The variants of it that a model could be, or hide in; with a `~` and without.
hostile <- function (code) c(
  sprintf("~ Age + I({ %s; 1 })", code), sprintf("{ %s; ~ Age }", code), sprintf("({ %s; ~ Age })", code),
  sprintf("(%s)", code), sprintf("{ %s }", code), code, sprintf("~ log(Age, base = %s)", code),
  sprintf("~ (1 | %s)", code), sprintf("%s ~ Age", code), sprintf("Age` + %s + `Age", code),
  sprintf("~ `Age` + %s + `Age`", code), sprintf("~ Age; %s", code), sprintf("\"); %s; (\"", code) )

refusal_of <- function (text, columns = NULL) tryCatch({ model_text(text, columns); NULL }, atima_model_error = conditionMessage)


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
  expect_match(refusal_of("~ system('id')", "Age"), "A model can use the project's columns, + - : * / ^ %in%, random effects such as (1 | subject), and these functions: Condition(), log(),", fixed = TRUE)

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
    plain <- function (t) gsub("splines::|mgcv::", "", gsub("[ ~`]", "", paste(deparse(str2lang(t)), collapse = "")))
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
    if (!f %in% c("factor", "ordered", "scale", "poly", "relevel", "interaction", "as.numeric")) expect_true(all(names(model_functions[[f]]$args) %in% takes), info = f)
    # The arguments by position are R's own, in its order.
    if (f %in% c("log", "scale", "ns", "bs", "poly")) {
      ours <- names(model_functions[[f]]$args)
      expect_identical(ours, setdiff(takes, "...")[match(ours, setdiff(takes, "..."))], info = f)
    }
  }
  # By position: `poly(x, 2)` is its degree; `log(x, 2)`, its base.
  expect_identical(model_text("~ poly(Age, 2, raw = TRUE)", columns), "~ poly(Age, 2, raw = TRUE)")

  # Names of columns are names, whatever they say.
  odd <- c("system('id')", "a\nb", "a b", "{x}", "1", "if", "TRUE", "a: b", "\u00e9 (%)", "file.create('x')")
  for (name in odd) {
    out <- model_text(name, odd)
    expect_identical(str2lang(out), call("~", as.name(name)), info = name)
    expect_identical(all.names(str2lang(out)), c("~", name), info = name)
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
    expect_identical(after, before, info = x$text)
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
  expect_identical(js$get("PACKAGES"), model_prefixed)
  expect_identical(js$get("[LONGEST, DEEPEST]"), as.integer(unlist(model_most[c("chars", "depth")])))

  cases <- models()
  for (x in cases$refused) {
    if (isFALSE(x$js)) next
    expect_type(said(gsub("CANARY", "file.create('x')", x$text, fixed = TRUE)), "character")
    if (is.null(said(gsub("CANARY", "file.create('x')", x$text, fixed = TRUE)))) fail(paste("not refused by the browser:", x$text))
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

  # Those called by their own name are given no text of a request.
  direct <- unique(calls$head[grepl("^mieco::", calls$head)])
  expect_setequal(direct, c("mieco::mieco_schema", "mieco::plot_contour", "mieco::plot_tree", "mieco::result_parts"))

  # Text is made into code nowhere but in the check itself, which does not
  # evaluate it, and where the text is atima's own.
  reads <- calls[calls$head %in% c("parse", "str2lang", "str2expression", "as.formula", "stats::as.formula", "formula", "stats::formula", "reformulate", "stats::reformulate", "match.fun", "source"), ]
  reads <- reads[!(reads$file == "workflows.R" & grepl("^parse\\(r", reads$text)), ]   # (a function of its own, of JSON)
  expect_setequal(paste(reads$file, reads$text), c(
    "model-text.R parse(text = text, keep.source = FALSE, encoding = \"UTF-8\")",
    "model-text.R str2lang(t)",
    "schema-methods.R str2lang(model)",
    "worker-page.R str2lang(split_value_code(\"result\", of[[arg]]))" ))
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
  expect_gte(length(seen), 7L)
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
  fine <- c(code, sprintf("{%s}", code), "log", "c", "I", "Condition", "a b); (c", "1", "if")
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
  for (name in c(code, "log", "if")) {
    out <- ask("explains", list(fit = list(formula = list(name, "Age"))))
    expect_match(out$image_url, "png$", info = name)
    out <- ask("explains", list(fit = list(formula = sprintf("~ `%s` + log(Age)", name))))
    expect_match(out$image_url, "png$", info = name)
    expect_match(out$prep_warnings[[1]], "Left out 'a` \\+ ")
    expect_false(canary$fired(), info = name)
    # The R code has it as a name.
    names <- all.names(parse(text = out$code))
    expect_false("file.create" %in% names)
  }
  out <- ask("ordination", list(dist = list(metric = "bray"), test = list(groups = code)))
  expect_match(out$image_url, "png$")
  expect_false("file.create" %in% all.names(parse(text = out$code)))
  # The model atima makes of them, for a method that takes one.
  op$post("/api/project/state", list(state = list(confirmed = TRUE, roles = list(group = "Body Site", covariates = list(code, "if")))))
  out <- ask("da-test", list(test = list(test = "linda")))
  expect_match(out$image_url %||% "", "png$")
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
  expect_match(out$image_url, "png$")
  expect_false(canary$fired())
})


test_that("a worker checks what it is given again, whatever was said before", {

  canary <- local_canary()
  for (text in hostile(canary$code)[1:3]) {
    expect_error(mieco_call("envfit", list(mieco::pcoa(mieco::bray(rbiom::hmp50)), formula = text, data = rbiom::hmp50), names(rbiom::hmp50$metadata)), class = "atima_refused")
    expect_error(mieco_judge("envfit", list(formula = text), list(columns = list(Age = list(class = "numeric")))), class = "atima_refused")
    expect_error(mieco_call("permanova", list(NULL, groups = text)), class = "atima_refused")
    expect_error(mieco_args(list(sets = list(a = text, b = "Age")), "Age"), class = "atima_refused")
    expect_error(mieco_args(list(formula = list(terms = c("Age", text))), "Age"), class = "atima_refused")
    expect_error(mieco_args(list(formula = list(terms = "Age", splines = list(list(var = text, df = 3)))), "Age"), class = "atima_refused")
  }
  # Code itself, a function, a table or anything with a class is no value.
  for (odd in list(matrix("~ Age"), data.frame(a = "x"), factor("a"), as.POSIXct(0), new.env(), as.name("Age"), raw(1), 1i))
    for (arg in c("groups", "formula", "given", "sets")) expect_error(mieco_args(stats::setNames(list(odd), arg)), class = "atima_refused")
  expect_error(mieco_args(list(groups = quote(system("id")))), class = "atima_refused")
  expect_error(mieco_args(list(groups = system)), class = "atima_refused")
  expect_error(mieco_args(list(formula = ~ Age)), class = "atima_refused")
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
  expect_false("file.create" %in% all.names(parse(file)))
  expect_match(code, "# 1. Mine file.create", fixed = TRUE)
  expect_match(code, "# 3. Plain: could not be made again (no file.create", fixed = TRUE)
})
