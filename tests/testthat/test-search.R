# The index the search box above the navigation searches (R/search.R): made
# from the pages and mieco's schema; each entry leads to a page, and to a
# control and a choice that page offers.

# Made once for the file: a schema for every page takes a while.
search_fixture <- local({
  made <- NULL
  function () {
    if (is.null(made)) {
      schemas <- search_schemas()
      made <<- list(schemas = schemas, entries = search_entries(schemas))
    }
    made
  }
})

entry_text <- function (e) tolower(paste(e$label, e$id, paste(unlist(e$also), collapse = " "), e$about %||% ""))
find_entries <- function (entries, term) Filter(function (e) grepl(term, entry_text(e), fixed = TRUE), entries)
plain <- function (e) lapply(e, function (v) if (is.list(v)) lapply(v, as.vector) else as.vector(v))


test_that("the owner's examples are found, each where the page offers it", {

  x <- search_fixture()
  entries <- lapply(x$entries, plain)

  # LEfSe: the test of the Differential abundance page.
  lefse <- Find(function (e) e$page == "da-test" && identical(e$id, "lefse"), entries)
  expect_identical(lefse[c("kind", "step", "param", "value", "label")],
                   list(kind = "method", step = "test", param = "test", value = "lefse", label = "LEfSe"))
  expect_identical(lefse$area_label, "Differential abundance")

  # ALDEx2: mieco has no test of that name; its Dirichlet-multinomial t-test
  # says it is "ALDEx2-style", which is searched.
  aldex <- find_entries(entries, "aldex")
  expect_true(any(vapply(aldex, function (e) e$page == "da-test" && identical(e$value, "dirmult_ttest"), logical(1))))
  expect_true(all(vapply(aldex, function (e) grepl("aldex", tolower(e$about %||% "")), logical(1))),
              info = paste(vapply(aldex, function (e) paste(e$page, e$id, e$about %||% ""), ""), collapse = "; "))

  # UpSet: a plot of the Shared features page.
  upset <- Filter(function (e) e$kind == "plot" && identical(e$id, "upset"), entries)
  expect_length(upset, 1L)
  expect_identical(upset[[1]][c("page", "plot")], list(page = "shared", plot = list(step = "shared", type = "upset", kind = "shared_features")))

  # Shannon: a metric on every page whose metric can be Shannon's index.
  # (Other controls can offer it too, such as an index of a plot.)
  shannon <- Filter(function (e) identical(e$id, "shannon") && e$kind == "metric", entries)
  expect_true(all(vapply(shannon, function (e) e$param == "metric", logical(1))))
  expect_true(all(c("alpha", "reads") %in% vapply(shannon, `[[`, "", "page")))
  expect_identical(anyDuplicated(vapply(shannon, function (e) paste(e$page, e$step), "")), 0L)

  # CCA: a method of the Ordination page's ordination.
  cca <- Find(function (e) e$page == "ordination" && identical(e$id, "cca"), entries)
  expect_identical(cca[c("kind", "step", "param", "value")], list(kind = "method", step = "ord", param = "method", value = "cca"))

  # A mieco function by its name: PERMANOVA, in an optional step that the
  # result switches on; a plot function, by the plots it draws.
  perm <- Find(function (e) e$page == "ordination" && identical(e$id, "permanova"), entries)
  expect_identical(perm[c("step", "param", "on")], list(step = "test", param = "test", on = TRUE))
  expect_gte(length(Filter(function (e) e$kind == "plot" && "plot_scatter" %in% unlist(e$also), entries)), 3L)
  expect_true(any(vapply(entries, function (e) e$kind == "function" && identical(e$id, "beta_div"), logical(1))))
})


test_that("every entry leads to a real page, control and choice", {

  # Every entry is checked; what is wrong is collected and compared once
  # (16,000 expectations, one an entry and a rule, took a minute and a half).
  x <- search_fixture()
  bad <- character(0)
  fail <- function (ok, info, rule) if (!isTRUE(ok)) bad <<- c(bad, paste0(info, ": ", rule))
  for (raw in x$entries) {
    e    <- plain(raw)
    page <- x$schemas[[e$page]]
    info <- paste(e$page, e$kind, e$id)
    fail(!is.null(page), info, "no such page")
    fail(e$kind %in% c("page", "method", "metric", "option", "plot", "function"), info, "kind")
    fail(nzchar(e$label) && nzchar(e$page_label) && nzchar(e$area_label), info, "labels")
    if (e$kind == "page" || is.null(page)) next

    # The page's split has a box of its own, no step's.
    if (identical(e$step, ".split")) { fail(!is.null(page$split) && identical(e$param, "by") && is.null(e$value), info, "no split"); next }

    step <- Find(function (s) identical(s$name, e$plot$step %||% e$step), page$steps)
    fail(!is.null(step), info, "no such step")
    if (is.null(step)) next

    if (!is.null(e$plot))
      fail(any(vapply(page$plots, function (p) identical(p$step, e$plot$step) && identical(p$type, e$plot$type), logical(1))), info, "no such plot")
    if (!is.null(e$method)) {
      fail(identical(e$method$param, step$selector), info, "method's control")
      fail(e$method$value %in% vapply(Find(function (p) identical(p$name, step$selector), step$params)$choices, `[[`, "", "id"), info, "method's choice")
    }
    if (!is.null(e$param)) {
      # The control is the step's own, its method's, or its plot's; the
      # value is one of its choices (no fixed or hidden argument is).
      # An option of a method is that method's: the one the entry
      # chooses, else the step's default.
      method <- e$method$value %||% Find(function (p) identical(p$name, step$selector), step$params)$default
      params <- if (!is.null(e$plot)) Find(function (p) identical(p$step, e$plot$step) && identical(p$type, e$plot$type), page$plots)$params
                else c(step$params, if (!is.null(method)) step$methods[[method]])
      control <- Find(function (p) identical(p$name, e$param), params)
      fail(!is.null(control), info, "no such control")
      if (is.null(control)) next
      ids <- vapply(control$choices, function (ch) if (is.list(ch)) as.character(ch$id) else as.character(ch), "")
      fail(e$value %in% ids, info, "not one of the control's choices")
    }
  }
  expect_gt(length(x$entries), 1000)
  expect_identical(bad, character(0))
})


test_that("the index is served once, and kept", {

  s <- local_open_project()
  made <- 0L
  local_mocked_bindings(search_entries = function (schemas) {
    made <<- made + 1L
    list(search_entry(list(page = "ordination", page_label = "Ordination", area_label = "Beta diversity"),
                      kind = "page", label = "Ordination", id = "ordination"))
  }, search_schemas = function () list())
  rm(list = ls(search_env), envir = search_env)

  resp <- s$post("/api/search/index")
  expect_identical(resp$status, 200L)
  body <- response_json(resp)
  expect_identical(body$entries[[1]]$label, "Ordination")
  expect_identical(body$entries[[1]]$also, list())
  expect_identical(response_json(s$post("/api/search/index"))$entries[[1]]$page, "ordination")
  expect_identical(made, 1L)
  rm(list = ls(search_env), envir = search_env)
})


test_that("a method's other names (mieco's aliases) are in the index, matched as names and shown when they matched", {

  x <- search_fixture()
  entries <- lapply(x$entries, plain)

  has <- function (alias, page, value) any(vapply(entries, function (e)
    identical(e$page, page) && identical(e$value, value) && alias %in% unlist(e$aliases), logical(1)))
  expect_true(has("aldex", "da-test", "dirmult_ttest"))
  expect_true(any(vapply(entries, function (e) "adonis" %in% unlist(e$aliases), logical(1))))
  expect_true(any(vapply(entries, function (e) "betadisper" %in% unlist(e$aliases), logical(1))))
  expect_true(any(vapply(entries, function (e) "indval" %in% unlist(e$aliases), logical(1))))
  # An entry without aliases has none; the index's key says it has them.
  expect_null(Find(function (e) identical(e$kind, "page"), entries)$aliases)
  expect_match(search_key(), "^search2")

  # The browser finds "aldex", with the method preselected, and says why.
  ctx <- V8::v8()
  ctx$eval(gsub("(^|\n)export ", "\\1", paste(readLines(system.file("www", "js", "search-match.js", package = "atima"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")))
  ctx$assign("entries", x$entries)
  ctx$eval("const index = prepare(entries);")
  for (q in c("aldex", "adonis", "betadisper", "mann-whitney", "faith pd", "indval")) {
    top <- ctx$get(sprintf("search(index, %s, 3)", deparse(q)), simplifyVector = FALSE)
    expect_gt(length(top), 0L, label = q)
    # ("faith pd" is also Faith's PD's own short name: no alias to show.)
    if (q != "faith pd") expect_false(is.null(top[[1]][["alias"]]), label = q)
    expect_identical(top[[1]]$kind %in% c("method", "metric"), TRUE, label = q)
  }
  top <- ctx$get("search(index, 'aldex', 1)[0]", simplifyVector = FALSE)
  expect_identical(top[["alias"]], "aldex")
  expect_identical(top[["value"]], "dirmult_ttest")
  # A name that matches as well as an alias shows no alias.
  bc <- ctx$get("search(index, 'bray-curtis', 1)[0]", simplifyVector = FALSE)
  expect_null(bc[["alias"]])
})
