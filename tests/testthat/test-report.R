# The visit log, the downloads of a page, and the Report (R/report.R,
# R/page-downloads.R, R/report-items.R, R/worker-report.R).

J <- function (resp) {
  if (resp$status != 200L) stop("answered ", resp$status, ": ", resp$body)
  jsonlite::fromJSON(resp$body, simplifyVector = FALSE)
}

alpha_req <- list(steps = list(test = list(groups = "Body Site")))

visits_of <- function (op) DBI::dbGetQuery(op$DB, "SELECT * FROM page_visits ORDER BY visit_id")


test_that("each page and settings is one entry of the visit log; running it again updates it", {

  op <- local_open_project()

  r1 <- J(op$post("/api/page/run", list(page = "alpha", request = alpha_req)))
  expect_true(is.numeric(r1$visit_id))
  expect_identical(r1$filename, "compare")

  # Another plot or size of the same settings is the same visit.
  r2 <- J(op$post("/api/page/run", list(page = "alpha", request = alpha_req, image = list(width = 400, height = 300))))
  expect_identical(r2$visit_id, r1$visit_id)
  # Other settings are another.
  r3 <- J(op$post("/api/page/run", list(page = "alpha", request = list(steps = list(alpha = list(metric = "simpson"), test = list(groups = "Body Site"))))))
  expect_false(identical(r3$visit_id, r1$visit_id))

  v <- visits_of(op)
  expect_identical(nrow(v), 2L)
  expect_identical(v$n_runs, c(2L, 1L))
  expect_identical(v$outcome, c("ran", "ran"))
  expect_true(all(!is.na(v$draft_id)) && all(is.na(v$project_id)))
  expect_match(v$summary[[1]], "Diversity test: alpha_test(test = 'alpha_kruskal', groups = 'Body Site')", fixed = TRUE)
  expect_true(all(nzchar(v$who)))

  # The workflow and step a run came from, for R7.
  J(op$post("/api/page/run", list(page = "ordination", request = list(), workflow = "beta-basics", workflow_step = 2L)))
  v <- visits_of(op)
  expect_identical(v$workflow[[3]], "beta-basics")
  expect_identical(v$workflow_step[[3]], 2L)

  # The log as the browser reads it, newest first.
  l <- J(op$post("/api/visits", list()))$visits
  expect_identical(l[[1]]$page, "ordination")
  expect_false(l[[1]]$kept)

  # Nothing of it is in the usage record.
  expect_no_match(usage_dump(op$DB), "Body Site", fixed = TRUE)
})


test_that("a run that fails is in the log with its reason; one that needs settings is not", {

  op <- local_open_project()

  # Rarefying deeper than all but one sample fails in the worker.
  deep <- list(preparation = list(depth = list(route = "rarefy", depth = 20000L)))
  resp <- op$post("/api/page/run", list(page = "ordination", request = deep))
  expect_identical(resp$status, 400L)
  v <- visits_of(op)
  expect_identical(v$outcome, "failed")
  expect_match(v$message, "Fewer than two samples have enough reads", fixed = TRUE)

  # Keeping only one body site leaves Compare's groups one value: a need,
  # in mieco's words, and no entry.
  one <- J(op$post("/api/page/run", list(page = "alpha", request = c(alpha_req, list(preparation = list(samples = list(`Body Site` = list("Stool"))))))))
  expect_match(one$needs[[1]]$message, "'Groups' must have at least two different values (in the Diversity test box)", fixed = TRUE)
  expect_identical(nrow(visits_of(op)), 1L)

  # Needs: no entry. (Without the guessed groups, the outcome is not set.)
  set_roles(op, json_empty())
  J(op$post("/api/page/run", list(page = "random-forest", request = list())))
  expect_identical(nrow(visits_of(op)), 1L)
})


test_that("the visit log keeps at most its cap of entries", {

  op <- local_open_project()
  local_mocked_bindings(visit_log_max = 3L)
  for (m in c("shannon", "simpson", "inv_simpson", "observed"))
    J(op$post("/api/page/run", list(page = "alpha", request = list(steps = list(alpha = list(metric = m), test = list(groups = "Body Site"))))))
  v <- visits_of(op)
  expect_identical(nrow(v), 3L)
  expect_false(any(grepl("'shannon'", v$summary)))
})


test_that("the log and the Report travel with Save and Save as, and a new draft starts with the project's", {

  op <- local_open_project()
  DB <- op$DB
  r  <- J(op$post("/api/page/run", list(page = "alpha", request = alpha_req)))
  J(op$post("/api/report/keep", list(page = "alpha", request = alpha_req, visit_id = r$visit_id)))

  draft   <- DBI::dbGetQuery(DB, "SELECT draft_id, project_id FROM drafts")
  count   <- function (table, col, id) DBI::dbGetQuery(DB, sprintf("SELECT COUNT(*) AS n FROM %s WHERE %s = ?", table, col), params = list(id))$n
  copies  <- function (project_id) c(count("page_visits", "project_id", project_id), count("report_items", "project_id", project_id))

  # Save as: the new project gets a copy; the draft keeps its own.
  resp <- op$post("/api/project/save_as", list(title = "Copy", description = ""))
  expect_identical(resp$status, 200L, info = resp$body)
  new_id <- DBI::dbGetQuery(DB, "SELECT project_id FROM drafts WHERE draft_id = ?", params = list(draft$draft_id))$project_id
  expect_false(identical(new_id, draft$project_id))
  expect_identical(copies(new_id), c(1L, 1L))
  expect_identical(copies(draft$project_id), c(0L, 0L))
  expect_identical(c(count("page_visits", "draft_id", draft$draft_id), count("report_items", "draft_id", draft$draft_id)), c(1L, 1L))

  # Save copies the draft's over the project's.
  J(op$post("/api/page/run", list(page = "ordination", request = list())))
  resp <- op$post("/api/project/save", list(title = "Copy", description = ""))
  expect_identical(resp$status, 200L, info = resp$body)
  expect_identical(copies(new_id), c(2L, 1L))

  # A draft made from the project starts with them.
  d2 <- create_draft(DB, new_id)
  expect_identical(c(count("page_visits", "draft_id", d2), count("report_items", "draft_id", d2)), c(2L, 1L))
  expect_identical(DBI::dbGetQuery(DB, "SELECT caption FROM report_items WHERE draft_id = ?", params = list(d2))$caption, "")
})


test_that("a page's downloads: the figure's parts as files, safe names, and a zip with a README", {

  op <- local_open_project()
  dl <- function (what, ...) {
    body <- J(op$post("/api/page/download", list(page = "alpha", request = alpha_req, what = what, ...)))
    list(path = file.path(op$temp, basename(body$download_url)), filename = body$filename)
  }

  t1 <- dl("table", table = 2L)
  expect_identical(t1$filename, "compare-shannon-diversity-index.csv")
  csv <- utils::read.csv(t1$path, check.names = FALSE)
  expect_identical(nrow(csv), 49L)
  expect_true(all(c("sample", "shannon") %in% names(csv)))

  tb <- dl("tables")
  expect_identical(tb$filename, "compare-tables.zip")
  expect_setequal(zip::zip_list(tb$path)$filename, c("tables/01-kruskal-wallis-test-of-shannon-diversity-index.csv", "tables/02-shannon-diversity-index.csv"))

  m <- readLines(dl("methods")$path)
  expect_identical(m[[1]], "Methods")
  expect_true("References" %in% m)
  expect_true(any(grepl("^Kruskal, W. H.", m)))

  code <- dl("code")
  expect_identical(code$filename, "compare.R")
  expect_match(paste(readLines(code$path), collapse = "\n"), "alpha_kruskal(alpha, groups = \"Body Site\", data = biom)", fixed = TRUE)

  z <- dl("zip", image = list(format = "svg", width = 672, height = 480, ratio = 1))
  expect_identical(z$filename, "compare.zip")
  files <- zip::zip_list(z$path)$filename
  expect_true(all(c("compare.png", "compare.svg", "compare.pdf", "compare.R", "methods.txt", "README.txt") %in% files))
  dir <- withr::local_tempdir()
  zip::unzip(z$path, exdir = dir)
  readme <- paste(readLines(file.path(dir, "README.txt")), collapse = "\n")
  expect_match(readme, "Project:     Human Microbiome Project", fixed = TRUE)
  expect_match(readme, "Page:        Compare (Alpha diversity)", fixed = TRUE)
  expect_match(readme, sprintf("ATIMA %s, mieco %s, R %s", packageVersion("atima"), packageVersion("mieco"), getRversion()), fixed = TRUE)
  expect_match(readme, "Diversity test: alpha_test(test = 'alpha_kruskal', groups = 'Body Site')", fixed = TRUE)
  expect_match(readme, "7.00 x 5.00 inches", fixed = TRUE)
  expect_identical(readBin(file.path(dir, "compare.pdf"), "raw", 4), charToRaw("%PDF"))

  # A table the page does not have; a request that needs settings.
  expect_identical(op$post("/api/page/download", list(page = "alpha", request = alpha_req, what = "table", table = 9L))$status, 400L)
  set_roles(op, json_empty())
  body <- J(op$post("/api/page/download", list(page = "alpha", request = list(), what = "zip")))
  expect_identical(body$needs[[1]]$param, "groups")

  expect_identical(safe_filename("Log ratios: été / 2"), "log-ratios-ete-2")
  expect_identical(safe_filename("../..", "alpha"), "alpha")
  for (name in c("CON", "nul.", "Com1", "lpt9 ")) expect_match(safe_filename(name), "^atima-", info = name)
  expect_identical(safe_filename("Contents"), "contents")
})


test_that("the Report: keep, caption, order, remove, and one Methods and R script for them all", {

  op <- local_open_project()

  r1 <- J(op$post("/api/page/run", list(page = "alpha", request = alpha_req)))
  r2 <- J(op$post("/api/page/run", list(page = "ordination", request = list())))
  J(op$post("/api/page/run", list(page = "alpha", request = list(steps = list(alpha = list(metric = "simpson"), test = list(groups = "Body Site"))))))

  k1 <- J(op$post("/api/report/keep", list(page = "alpha", request = alpha_req, visit_id = r1$visit_id)))
  k2 <- J(op$post("/api/report/keep", list(page = "ordination", request = list())))
  expect_identical(k2$n_items, 2L)
  # Kept twice, one item; the page's next run says it is kept.
  expect_identical(J(op$post("/api/report/keep", list(page = "alpha", request = alpha_req)))$item_id, k1$item_id)
  expect_identical(J(op$post("/api/page/run", list(page = "alpha", request = alpha_req)))$kept, k1$item_id)

  J(op$post("/api/report/update", list(item_id = k1$item_id, caption = "Shannon by body site", note = "Differs.")))
  items <- J(op$post("/api/report/order", list(item_ids = list(k2$item_id, k1$item_id))))$items
  expect_identical(vapply(items, `[[`, "", "page"), c("ordination", "alpha"))
  expect_identical(op$post("/api/report/order", list(item_ids = list(k1$item_id)))$status, 400L)

  v <- J(op$post("/api/report/view", list()))
  expect_length(v$items, 2L)
  expect_identical(v$items[[2]]$caption, "Shannon by body site")
  expect_match(v$items[[1]]$image_url, "\\.png$")
  expect_true(file.exists(file.path(op$temp, basename(v$items[[1]]$image_url))))

  # The preparation once, the steps in order, one list of references.
  expect_identical(lengths(regmatches(v$methods$text, gregexpr("rarefied to 1,183", v$methods$text))), 1L)
  expect_lt(regexpr("Principal Coordinates", v$methods$text), regexpr("Kruskal-Wallis", v$methods$text))
  expect_false(anyDuplicated(unlist(v$methods$references)) > 0)
  expect_true(any(grepl("^Gower", unlist(v$methods$references))))

  # One script: the data once, the preparation once, then each result.
  expect_identical(lengths(regmatches(v$code, gregexpr("read_biom", v$code))), 1L)
  expect_identical(lengths(regmatches(v$code, gregexpr("rarefy\\(", v$code))), 1L)
  expect_match(v$code, "# 1. Ordination -", fixed = TRUE)
  expect_match(v$code, "# 2. Shannon by body site -", fixed = TRUE)

  # What else was tried: the run not kept; switched off, nothing.
  expect_length(v$tried, 1L)
  expect_match(v$tried[[1]]$summary, "simpson")
  expect_length(J(op$post("/api/report/view", list(tried = FALSE)))$tried, 0L)

  # Someone else's item is not found.
  expect_identical(op$post("/api/report/remove", list(item_id = 999L))$status, 404L)
  expect_identical(J(op$post("/api/report/remove", list(item_id = k2$item_id)))$n_items, 1L)
})


test_that("the Report downloads: a page that stands alone, a zip of everything, and a Word document", {

  op <- local_open_project()
  J(op$post("/api/page/run", list(page = "alpha", request = alpha_req)))
  J(op$post("/api/report/keep", list(page = "alpha", request = alpha_req)))
  J(op$post("/api/report/keep", list(page = "ordination", request = list())))
  J(op$post("/api/page/run", list(page = "alpha", request = list(steps = list(alpha = list(metric = "simpson"), test = list(groups = "Body Site"))))))

  get <- function (format, ...) {
    body <- J(op$post("/api/report/download", list(format = format, ...)))
    list(path = file.path(op$temp, basename(body$download_url)), filename = body$filename)
  }

  html <- get("html")
  expect_match(html$filename, "^report-human-microbiome-project.*\\.html$")
  page <- paste(readLines(html$path, encoding = "UTF-8"), collapse = "\n")
  expect_identical(lengths(regmatches(page, gregexpr("<img src=\"data:image/png;base64,", page, fixed = TRUE))), 2L)
  expect_no_match(page, "<script", fixed = TRUE)
  expect_match(page, "<h2>Methods</h2>", fixed = TRUE)
  # The calls the paragraph names as code; each citation a link to its
  # reference; numbers in the tables to the right, with their headers.
  expect_match(page, "<code>bray()</code>", fixed = TRUE)
  expect_match(page, '<a class="cite" href="#ref-[0-9]+">Bray &amp; Curtis 1957</a>')
  expect_match(page, '<li id="ref-1">', fixed = TRUE)
  expect_match(page, '<th class="num">', fixed = TRUE)
  expect_match(page, "What else was tried", fixed = TRUE)
  expect_no_match(paste(readLines(get("html", tried = FALSE)$path), collapse = "\n"), "What else was tried", fixed = TRUE)

  z <- get("zip")
  files <- zip::zip_list(z$path)$filename
  expect_true(all(c("report.html", "report.R", "methods.txt", "README.txt",
    "figures/01-compare.png", "figures/01-compare.svg", "figures/01-compare.pdf", "figures/02-ordination.pdf") %in% files))
  expect_true(any(startsWith(files, "tables/02-ordination-")))

  # The R script makes every kept result again, in order.
  dir <- withr::local_tempdir()
  zip::unzip(z$path, exdir = dir)
  env <- r5_eval_code(op, paste(readLines(file.path(dir, "report.R")), collapse = "\n"))
  expect_true(all(c("test", "ord", "alpha") %in% ls(env)))

  skip_if_not(pandoc::pandoc_available(), "no pandoc")
  docx <- get("docx")
  expect_match(docx$filename, "\\.docx$")
  expect_true("word/document.xml" %in% zip::zip_list(docx$path)$filename)
  expect_gte(sum(grepl("^word/media/", zip::zip_list(docx$path)$filename)), 2L)
})


test_that("the names of who ran and kept results go only to people who can edit the project", {

  op   <- local_open_project()
  DB   <- op$DB
  text <- function (resp) { expect_identical(resp$status, 200L); if (is.raw(resp$body)) rawToChar(resp$body) else resp$body }
  ids  <- DBI::dbGetQuery(DB, "SELECT s.user_id, d.project_id FROM sessions s JOIN drafts d USING (draft_id)")

  J(op$post("/api/page/run", list(page = "alpha", request = alpha_req)))
  J(op$post("/api/page/run", list(page = "ordination", request = list())))
  J(op$post("/api/report/keep", list(page = "ordination", request = list())))
  J(op$post("/api/workflow/start", list(workflow = "compare-groups", answers = list(group = "Body Site"))))

  # What someone else ran and kept, as a project's log brings it.
  DBI::dbExecute(DB, "UPDATE page_visits SET who = 'Ada Lovelace', user_id = NULL WHERE page = 'alpha'")
  DBI::dbExecute(DB, "UPDATE report_items SET who = 'Ada Lovelace', user_id = NULL")
  DBI::dbExecute(DB, "UPDATE workflow_runs SET who = 'Ada Lovelace', user_id = NULL")

  html <- function () {
    body <- J(op$post("/api/report/download", list(format = "html")))
    paste(readLines(file.path(op$temp, basename(body$download_url)), encoding = "UTF-8"), collapse = "\n")
  }
  routes <- list(
    list("/api/visits", list()), list("/api/report/list", list()), list("/api/report/view", list()),
    list("/api/workflow/list", list()), list("/api/workflow/steps", list(workflow = "compare-groups")) )

  # A viewer of the public project: no names, and no stand-in for them.
  expect_identical(project_access(DB, ids$project_id, ids$user_id), "viewer")
  for (r in routes) {
    body <- text(op$post(r[[1]], r[[2]]))
    expect_no_match(body, "Ada", info = r[[1]])
    expect_no_match(body, '"who"', info = r[[1]])
  }
  page <- html()
  expect_match(page, "What else was tried", fixed = TRUE)
  expect_no_match(page, "Ada", fixed = TRUE)
  expect_no_match(page, "someone", fixed = TRUE)
  expect_match(page, "\\(\\d{4}-\\d\\d-\\d\\d \\d\\d:\\d\\d\\)")

  # Someone who can edit it sees who.
  DBI::dbExecute(DB, "INSERT INTO permissions (user_id, project_id, is_editor) VALUES (?, ?, 1)", params = list(ids$user_id, ids$project_id))
  for (r in routes[c(1, 2, 4)]) expect_match(text(op$post(r[[1]], r[[2]])), "Ada Lovelace", info = r[[1]])
  expect_match(html(), "Ada Lovelace", fixed = TRUE)

  # A viewer's Save as does not pass the names on to the copy they edit;
  # their own stay.
  DBI::dbExecute(DB, "DELETE FROM permissions WHERE user_id = ? AND project_id = ?", params = list(ids$user_id, ids$project_id))
  expect_identical(op$post("/api/project/save_as", list(title = "Mine", description = ""))$status, 200L)
  for (table in c("page_visits", "report_items", "workflow_runs")) {
    who <- DBI::dbGetQuery(DB, sprintf("SELECT who, user_id FROM %s", table))
    expect_false(any(who$who == "Ada Lovelace"), info = table)
  }
  expect_true(all(nzchar(DBI::dbGetQuery(DB, "SELECT who FROM page_visits WHERE page = 'ordination'")$who)))
})


test_that("a kept result made again from data that changed since says so, everywhere the Report is", {

  op <- local_open_project()
  DB <- op$DB
  J(op$post("/api/page/run", list(page = "alpha", request = alpha_req)))
  k1 <- J(op$post("/api/report/keep", list(page = "alpha", request = alpha_req)))
  k2 <- J(op$post("/api/report/keep", list(page = "ordination", request = list())))

  rows <- DBI::dbGetQuery(DB, "SELECT item_id, made_from FROM report_items ORDER BY item_id")
  expect_match(rows$made_from, "^kept_[0-9a-f]{32}$")
  expect_identical(rows$made_from[[1]], rows$made_from[[2]])     # one file, one state

  # Nothing changed: no note.
  expect_null(J(op$post("/api/report/list"))$items[[1]]$data_changed)
  expect_null(J(op$post("/api/report/view"))$items[[1]]$data_changed)

  # An item kept before fingerprints were kept gets none either.
  DBI::dbExecute(DB, "UPDATE report_items SET made_from = NULL WHERE item_id = ?", params = list(k2$item_id))

  # Changing the data (here, the order of a column's values) changes the
  # stored file.
  body <- J(op$post("/api/metadata/level_order", list(field = "Body Site", levels = list("Stool", "Saliva", "Anterior nares", "Buccal mucosa", "Mid vagina"))))
  date <- format(Sys.time(), "%Y-%m-%d", tz = "UTC")
  note <- sprintf("Made again from the project's current data, which has changed since this result was kept on %s.", date)

  items <- J(op$post("/api/report/list"))$items
  expect_identical(items[[1]]$data_changed, note)
  expect_null(items[[2]]$data_changed)

  # The worker says so, with or without the summary in the main process's
  # memory.
  rm(list = ls(op$REQ$MEMO), envir = op$REQ$MEMO)
  view <- J(op$post("/api/report/view"))
  expect_identical(view$items[[1]]$data_changed, note)
  expect_null(view$items[[2]]$data_changed)

  get <- function (format) file.path(op$temp, basename(J(op$post("/api/report/download", list(format = format)))$download_url))
  page <- paste(readLines(get("html"), encoding = "UTF-8"), collapse = "\n")
  expect_identical(lengths(regmatches(page, gregexpr(html_escape(note), page, fixed = TRUE))), 1L)

  dir <- withr::local_tempdir()
  zip::unzip(get("zip"), exdir = dir)
  readme <- readLines(file.path(dir, "README.txt"))
  expect_true(any(grepl(note, readme, fixed = TRUE)))
  expect_match(readme[grep(note, readme, fixed = TRUE) - 1L], "^  1\\. ")

  skip_if_not(pandoc::pandoc_available(), "no pandoc")
  docx <- get("docx")
  xml  <- withr::local_tempdir()
  zip::unzip(docx, files = "word/document.xml", exdir = xml)
  expect_match(paste(readLines(file.path(xml, "word/document.xml"), warn = FALSE), collapse = ""), "has changed since this result was kept", fixed = TRUE)
})


test_that("Save writes what its copy changed and keeps what another tab saved meanwhile", {

  op <- local_open_project()
  DB <- op$DB
  ids <- DBI::dbGetQuery(DB, "SELECT s.user_id, d.project_id FROM sessions s JOIN drafts d USING (draft_id)")
  DBI::dbExecute(DB, "INSERT INTO permissions (user_id, project_id, is_editor) VALUES (?, ?, 1)", params = list(ids$user_id, ids$project_id))

  # A second tab of the same person, opened now.
  init <- handle_request(fake_request("POST", "/api/session/init", list(), list(auth_token = op$session$auth_token, session_key = "")), op$app)
  tab2 <- session_from(init)
  b    <- function (path, args = list()) J(handle_request(fake_request("POST", path, args, tab2), op$app))
  a    <- function (path, args = list()) J(op$post(path, args))
  save <- function (post) post("/api/project/save", list(title = "Human Microbiome Project", description = ""))
  kept <- function () DBI::dbGetQuery(DB, "SELECT page, caption FROM report_items WHERE project_id = ? ORDER BY position", params = list(ids$project_id))

  # A keeps a result and saves.
  a("/api/report/keep", list(page = "alpha", request = alpha_req))
  save(a)
  expect_identical(kept()$page, "alpha")

  # B, which never saw it, keeps another and saves: both stay.
  b("/api/report/keep", list(page = "ordination", request = list()))
  b("/api/page/run", list(page = "ordination", request = list()))
  save(b)
  expect_identical(kept()$page, c("ordination", "alpha"))
  # B's copy now has what was saved.
  expect_setequal(vapply(b("/api/report/list")$items, `[[`, "", "page"), c("ordination", "alpha"))
  expect_identical(DBI::dbGetQuery(DB, "SELECT COUNT(*) AS n FROM page_visits WHERE project_id = ?", params = list(ids$project_id))$n, 1L)

  # A takes out the result it had, and captions nothing else: the project
  # loses that one only.
  a_items <- a("/api/report/list")$items
  a("/api/report/remove", list(item_id = a_items[[1]]$item_id))
  save(a)
  expect_identical(kept()$page, "ordination")

  # B still has the old result, unchanged: its Save does not bring it back,
  # and its new caption is written.
  b_items <- b("/api/report/list")$items
  ord     <- Filter(function (it) it$page == "ordination", b_items)[[1]]
  b("/api/report/update", list(item_id = ord$item_id, caption = "Bray-Curtis"))
  save(b)
  expect_identical(kept()$page, "ordination")
  expect_identical(kept()$caption, "Bray-Curtis")

  # Keeping the same result again with no caption keeps the saved caption.
  a("/api/report/keep", list(page = "ordination", request = list()))
  DBI::dbExecute(DB, "UPDATE report_items SET changed = 1 WHERE draft_id IS NOT NULL")
  save(a)
  expect_identical(kept()$caption, "Bray-Curtis")

  # Save as gives the new project the whole copy.
  b("/api/report/keep", list(page = "alpha", request = alpha_req))
  resp <- handle_request(fake_request("POST", "/api/project/save_as", list(title = "Mine", description = ""), tab2), op$app)
  expect_identical(resp$status, 200L)
  new_id <- DBI::dbGetQuery(DB, "SELECT MAX(project_id) AS id FROM projects")$id
  expect_setequal(DBI::dbGetQuery(DB, "SELECT page FROM report_items WHERE project_id = ?", params = list(new_id))$page, c("ordination", "alpha"))
  expect_identical(kept()$page, "ordination")
})


test_that("the Report keeps the dysbiosis score, distance decay and precision-recall curves as any other result", {

  op   <- local_r5_project(roles = list(latitude = "Latitude", longitude = "Longitude", subject = "Subject", group = list("Sex")))
  reqs <- list(
    dysbiosis       = list(steps = list(score = list(groups = "Body Site", control = "Stool"))),
    spatial         = list(steps = list(corr = list(permutations = 99), decay = list(permutations = 99)), plot = list(step = "decay")),
    `random-forest` = list(steps = list(rf = list(n_trees = 100)), plot = list(step = "rf", type = "pr")) )
  for (page in names(reqs)) {
    r <- J(op$post("/api/page/run", list(page = page, request = reqs[[page]])))
    J(op$post("/api/report/keep", list(page = page, request = reqs[[page]], visit_id = r$visit_id)))
  }

  v <- J(op$post("/api/report/view", list()))
  expect_identical(vapply(v$items, `[[`, "", "page"), names(reqs))
  for (it in v$items) expect_true(file.exists(file.path(op$temp, basename(it$image_url))), info = it$page)
  refs <- unlist(v$methods$references)
  expect_true(any(grepl("^Lloyd-Price", refs)))
  expect_true(any(grepl("^Nekola", refs)))
  expect_identical(anyDuplicated(refs), 0L)
  expect_match(v$methods$text, "dysbiosis score", fixed = TRUE)
  expect_match(v$methods$text, "distance decay", fixed = TRUE)

  # One script makes them all again.
  for (call in c("dysbiosis_score(", "distance_decay(", "random_forest(", "plot_pr(rf)"))
    expect_match(v$code, call, fixed = TRUE)
  z   <- J(op$post("/api/report/download", list(format = "zip")))
  dir <- withr::local_tempdir()
  zip::unzip(file.path(op$temp, basename(z$download_url)), exdir = dir)
  env <- r5_eval_code(op, paste(readLines(file.path(dir, "report.R")), collapse = "\n"))
  expect_true(all(c("score", "decay", "rf") %in% ls(env)))
  expect_true(any(grepl("^tables/03-random-forest-.*pr", zip::zip_list(file.path(op$temp, basename(z$download_url)))$filename)))
})


test_that("the Report keeps hierarchical partitioning and percentile normalization as any other result", {

  op   <- local_r5_project(roles = list(batch = "Sex", group = list("Body Site")))
  reqs <- list(
    explains = list(steps = list(select = FALSE, parts = list(method = "varpart_hierarchical",
                    sets = list(site = list("Body Site"), host = list("Sex", "Age")))), plot = list(step = "parts", type = "bar")),
    batch    = list(steps = list(correction = list(method = "percentile_norm", control = "Stool", min_controls = 3))) )
  for (page in names(reqs)) {
    r <- J(op$post("/api/page/run", list(page = page, request = reqs[[page]])))
    J(op$post("/api/report/keep", list(page = page, request = reqs[[page]], visit_id = r$visit_id)))
  }

  v <- J(op$post("/api/report/view", list()))
  expect_identical(vapply(v$items, `[[`, "", "page"), names(reqs))
  refs <- unlist(v$methods$references)
  expect_true(any(grepl("^Lai", refs)))
  expect_true(any(grepl("^Gibbons", refs)))
  expect_identical(anyDuplicated(refs), 0L)
  expect_match(v$methods$text, "partitioned hierarchically", fixed = TRUE)
  expect_match(v$methods$text, "Percentile Normalization", fixed = TRUE)

  # One script makes them all again, and the zip has every table.
  for (call in c("varpart_hierarchical(", "percentile_norm(", "plot_bar(parts)", "plot_means(correction)"))
    expect_match(v$code, call, fixed = TRUE)
  z   <- J(op$post("/api/report/download", list(format = "zip")))
  dir <- withr::local_tempdir()
  zip::unzip(file.path(op$temp, basename(z$download_url)), exdir = dir)
  env <- r5_eval_code(op, paste(readLines(file.path(dir, "report.R")), collapse = "\n"))
  expect_true(all(c("parts", "correction") %in% ls(env)))
  files <- zip::zip_list(file.path(op$temp, basename(z$download_url)))$filename
  expect_true(any(grepl("^tables/01-what-explains-it-.*commonalities", files)))
  expect_true(any(grepl("^tables/02-batch-effects-.*kept-in-each-batch", files)))
})


test_that("the Report keeps stochasticity ratios, phylogenetic signal, the abundance-occupancy core and network null models as any other result", {

  op   <- local_r5_project(roles = list(group = list("Body Site")))
  reqs <- list(
    assembly = list(steps = list(nst = list(n_draws = 50, n_bootstraps = 49), signal = list(formula = list("Age", "BMI"), permutations = 19)),
                    plot = list(step = "nst", type = "box")),
    core     = list(steps = list(occupancy = list()), plot = list(step = "occupancy")),
    network  = list(steps = list(net = list(threshold = "rmt"), rmt = list()), plot = list(step = "rmt")),
    `network-properties` = list(steps = list(robust = list(n_draws = 10), random = list(n_random = 10)), plot = list(step = "random")) )
  for (page in names(reqs)) {
    r <- J(op$post("/api/page/run", list(page = page, request = reqs[[page]])))
    expect_null(r$needs, info = page)
    J(op$post("/api/report/keep", list(page = page, request = reqs[[page]], visit_id = r$visit_id)))
  }

  v <- J(op$post("/api/report/view", list()))
  expect_identical(vapply(v$items, `[[`, "", "page"), names(reqs))
  for (it in v$items) expect_true(file.exists(file.path(op$temp, basename(it$image_url))), info = it$page)
  refs <- unlist(v$methods$references)
  for (who in c("^Ning", "^Stegen", "^Shade", "^Deng", "^Maslov")) expect_true(any(grepl(who, refs)), info = who)
  expect_identical(anyDuplicated(refs), 0L)
  expect_match(v$methods$text, "stochasticity ratios", fixed = TRUE)
  expect_match(v$methods$text, "random matrix theory", fixed = TRUE)

  # One script makes them all again, and the zip has every table.
  for (call in c("stochasticity_ratio(", "phylo_signal(", "core_occupancy(", "assoc_rmt(", "assoc_network_random(",
                 "plot_box(nst)", "plot_occurrence(occupancy)", "plot_curve(rmt)", "plot_null(random)"))
    expect_match(v$code, call, fixed = TRUE)
  z   <- J(op$post("/api/report/download", list(format = "zip")))
  dir <- withr::local_tempdir()
  zip::unzip(file.path(op$temp, basename(z$download_url)), exdir = dir)
  env <- r5_eval_code(op, paste(readLines(file.path(dir, "report.R")), collapse = "\n"))
  expect_true(all(c("nst", "signal", "occupancy", "rmt", "random") %in% ls(env)))
  files <- zip::zip_list(file.path(op$temp, basename(z$download_url)))$filename
  expect_true(any(grepl("^tables/01-assembly-.*comparisons", files)))
  expect_true(any(grepl("^tables/01-assembly-.*optima", files)))
  expect_true(any(grepl("^tables/02-core-features-.*curve", files)))
  # Robustness, the random networks and sigma (whose long title the file's
  # name cuts short).
  expect_identical(sum(grepl("^tables/04-network-properties-", files)), 3L)
})


test_that("the Report keeps iCAMP, corncob, HAllA and co-inertia as any other result", {

  op   <- local_r5_project(roles = list(group = list("Body Site")), preparation = list(rank = "Genus"))
  y    <- list("Age", "BMI", "Latitude")
  reqs <- list(
    assembly  = list(steps = list(bins = list(n_draws = 20)), plot = list(step = "bins", type = "heatmap")),
    `da-test` = list(steps = list(test = list(test = "corncob", phi_formula = "~ 1"))),
    variables = list(steps = list(cross = list(y = y), blocks = list(y = y), coin = list(y = y, permutations = 99)), plot = list(step = "coin")) )
  reqs$assembly$preparation <- list(rank = NULL)
  for (page in names(reqs)) {
    r <- J(op$post("/api/page/run", list(page = page, request = reqs[[page]])))
    expect_null(r$needs, info = page)
    J(op$post("/api/report/keep", list(page = page, request = reqs[[page]], visit_id = r$visit_id)))
  }

  v <- J(op$post("/api/report/view", list()))
  expect_identical(vapply(v$items, `[[`, "", "page"), names(reqs))
  for (it in v$items) expect_true(file.exists(file.path(op$temp, basename(it$image_url))), info = it$page)
  refs <- unlist(v$methods$references)
  for (who in c("^Ning", "^Martin", "^Ghazi", "^Dol")) expect_true(any(grepl(who, refs)), info = who)
  expect_identical(anyDuplicated(refs), 0L)

  # One script makes them all again, and the zip has every table.
  for (call in c("icamp(", "corncob(", "halla(", "coinertia(", "plot_heatmap(bins)", "plot_volcano(test)", "plot_scatter(coin, groups = \"Body Site\", data = biom)"))
    expect_match(v$code, call, fixed = TRUE)
  z   <- J(op$post("/api/report/download", list(format = "zip")))
  dir <- withr::local_tempdir()
  zip::unzip(file.path(op$temp, basename(z$download_url)), exdir = dir)
  env <- r5_eval_code(op, paste(readLines(file.path(dir, "report.R")), collapse = "\n"))
  expect_true(all(c("bins", "test", "cross", "blocks", "coin") %in% ls(env)))
  files <- zip::zip_list(file.path(op$temp, basename(z$download_url)))$filename
  expect_true(any(grepl("^tables/03-taxa-and-variables-.*members", files)))
})


test_that("the Report keeps CTF, CLME, FEAST and DCA as any other result", {

  op   <- local_r5_project(roles = list(group = list("Body Site"), subject = "Subject", time = "Day",
                                        source = list(column = "Env", levels = list("Saliva", "Buccal mucosa"))))
  o    <- list("Mid vagina", "Anterior nares", "Buccal mucosa", "Stool", "Saliva")
  reqs <- list(
    alpha                  = list(steps = list(test = list(test = "alpha_clme", n_bootstraps = 50, level_order = o))),
    `tensor-factorization` = list(plot = list(step = "tensor", type = "curve")),
    `source-tracking`      = list(steps = list(st = list(method = "feast"))),
    ordination             = list(steps = list(ord = list(method = "dca"))) )
  for (page in names(reqs)) {
    r <- J(op$post("/api/page/run", list(page = page, request = reqs[[page]])))
    expect_null(r$needs, info = page)
    J(op$post("/api/report/keep", list(page = page, request = reqs[[page]], visit_id = r$visit_id)))
  }

  v <- J(op$post("/api/report/view", list()))
  expect_identical(vapply(v$items, `[[`, "", "page"), names(reqs))
  for (it in v$items) expect_true(file.exists(file.path(op$temp, basename(it$image_url))), info = it$page)
  # The order is among the settings, and what the results say of themselves
  # is with them.
  expect_match(v$items[[1]]$summary, "in the order Mid vagina, Anterior nares", fixed = TRUE)
  expect_match(unlist(v$items[[4]]$notes), "^Gradient lengths: ")
  refs <- unlist(v$methods$references)
  for (who in c("^Jelsema", "^Martino", "^Shenhav", "^Hill, M")) expect_true(any(grepl(who, refs)), info = who)

  # Another order is another result, not the same one kept again.
  other <- list(steps = list(test = list(test = "alpha_clme", n_bootstraps = 50, level_order = rev(o))))
  r <- J(op$post("/api/page/run", list(page = "alpha", request = other)))
  expect_null(r$kept)

  # What follows a result that put a column in another order starts from the
  # file again, though its preparation is the same.
  J(op$post("/api/report/keep", list(page = "alpha", request = other, visit_id = r$visit_id)))
  code <- strsplit(J(op$post("/api/report/view", list()))$code, "\n")[[1]]
  expect_identical(sum(grepl("rbiom::read_biom(", code, fixed = TRUE)), 4L)   # the last two results share one
  two  <- report_code(rep(list(list(sections = list(head = c("library(mieco)", "", "biom <- read()"), prep = "prep()", body = "a()", alters = TRUE))), 2), c("A", "B"))
  expect_identical(lengths(regmatches(two, gregexpr("biom <- read()", two, fixed = TRUE))), 2L)
  same <- report_code(rep(list(list(sections = list(head = c("library(mieco)", "", "biom <- read()"), prep = "prep()", body = "a()", alters = FALSE))), 2), c("A", "B"))
  expect_identical(lengths(regmatches(same, gregexpr("biom <- read()", same, fixed = TRUE))), 1L)

  for (call in c("alpha_clme(", "ctf(", "feast(", "dca(", "plot_curve(tensor, axes = 1, groups", "ordered = TRUE")) expect_match(v$code, call, fixed = TRUE)
  env  <- r5_eval_code(op, v$code)
  expect_true(all(c("test", "tensor", "st", "ord") %in% ls(env)))
  h    <- J(op$post("/api/report/download", list(format = "html")))
  html <- paste(readLines(file.path(op$temp, basename(h$download_url)), warn = FALSE), collapse = "\n")
  expect_match(html, "<p class=\"note\">Gradient lengths: ", fixed = TRUE)
})
