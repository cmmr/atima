# Stars (R/stars.R): the pages and plots a person starred, in every project.

star <- function (s, ...) s$post("/api/stars/set", list(...))
stars <- function (resp) {
  body <- response_json(resp)
  list(pages = sort(unlist(body$pages)), plots = sort(vapply(body$plots, function (p) paste0(p$page, "|", p$plot), "")))
}


test_that("a starred plot stars its page; unstarring a page unstars its plots; an area unstars all of its pages", {

  s <- local_open_project()
  expect_identical(stars(s$post("/api/stars/list")), list(pages = NULL, plots = character(0)))

  # The richness estimates' curve and the rarefaction page's curve are two
  # plots: a star is the page's own.
  expect_true("curve/curve" %in% page_plot_keys("richness"))
  expect_true(any(grepl("/curve$", page_plot_keys("reads"))))
  got <- stars(star(s, page = "richness", plot = "curve/curve", on = TRUE))
  expect_identical(got, list(pages = "richness", plots = "richness|curve/curve"))

  # Again: nothing changes.
  expect_identical(stars(star(s, page = "richness", plot = "curve/curve", on = TRUE)), got)

  # Unstarring the plot leaves the page starred.
  expect_identical(stars(star(s, page = "richness", plot = "curve/curve", on = FALSE)), list(pages = "richness", plots = character(0)))

  # Unstarring the page unstars its plots.
  star(s, page = "richness", plot = "curve/curve", on = TRUE)
  star(s, page = "ternary", on = TRUE)
  expect_identical(stars(star(s, page = "richness", on = FALSE)), list(pages = "ternary", plots = character(0)))

  # An area: every page of it, and their plots.
  star(s, page = "stacked-bars", on = TRUE)
  star(s, page = "shared", plot = "shared/venn", on = TRUE)
  star(s, page = "alpha", on = TRUE)
  expect_identical(stars(star(s, area = "composition", on = FALSE)), list(pages = "alpha", plots = character(0)))
})


test_that("stars are the person's, in every project; what is not a page or plot is refused, and gone pages are pruned", {

  s <- local_open_project()
  star(s, page = "shared", plot = "shared/upset", on = TRUE)

  # Another project: the same stars.
  node <- response_json(s$post("/api/tree/select", list(node_id = paste0("G", db_query(s$DB, "SELECT project_id FROM projects WHERE public_key = 'gems'", "T1")))))
  expect_identical(stars(s$post("/api/stars/list")), list(pages = "shared", plots = "shared|shared/upset"))

  # Another person (a new guest, in another browser): none of them.
  resp  <- handle_request(fake_request("POST", "/api/session/init", list()), s$app)
  other <- list(auth_token = sub("^auth_token=([A-Za-z0-9]+);.*$", "\\1", resp$headers[['Set-Cookie']]), session_key = resp$headers[['x-session-key']])
  post2 <- function (path, args = list()) handle_request(fake_request("POST", path, args, other), s$app)
  expect_identical(stars(post2("/api/stars/list")), list(pages = NULL, plots = character(0)))
  expect_identical(stars(post2("/api/stars/set", list(page = "ternary", on = TRUE))), list(pages = "ternary", plots = character(0)))
  expect_identical(stars(s$post("/api/stars/list")), list(pages = "shared", plots = "shared|shared/upset"))

  # Refused: a page or plot that is not there, an area starred, both or neither.
  expect_identical(star(s, page = "no-such-page", on = TRUE)$status, 400L)
  expect_identical(star(s, page = "shared", plot = "shared/curve", on = TRUE)$status, 400L)
  expect_identical(star(s, page = "richness", plot = "shared/venn", on = TRUE)$status, 400L)
  expect_identical(star(s, area = "composition", on = TRUE)$status, 400L)
  expect_identical(star(s, area = "nowhere", on = FALSE)$status, 400L)
  expect_identical(star(s, page = "shared", area = "composition", on = FALSE)$status, 400L)
  expect_identical(star(s, on = TRUE)$status, 400L)
  expect_identical(star(s, page = "Shared Features!", on = TRUE)$status, 400L)
  expect_identical(handle_request(fake_request("POST", "/api/stars/list", list()), s$app)$status, 401L)

  # A page that is gone (renamed or removed) is not listed, and goes.
  user <- db_query(s$DB, "SELECT DISTINCT user_id FROM stars WHERE page = 'shared'", "T2")
  DBI::dbExecute(s$DB, "INSERT INTO stars (user_id, page, plot) VALUES (?, 'old-page', '')", params = list(user))
  DBI::dbExecute(s$DB, "INSERT INTO stars (user_id, page, plot) VALUES (?, 'shared', 'old/plot')", params = list(user))
  expect_identical(stars(s$post("/api/stars/list")), list(pages = "shared", plots = "shared|shared/upset"))
  star(s, page = "ternary", on = TRUE)
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM stars WHERE page = 'old-page'", "T4"), 0L)
})


test_that("a test, method or metric is starred by its control's name and its id, the person's in every project", {

  s <- local_open_project()
  choices <- function (resp) sort(vapply(response_json(resp)$choices, function (x) paste0(x$param, ":", x$choice), ""))

  expect_identical(choices(s$post("/api/stars/list")), character(0))
  expect_identical(choices(star(s, param = "metric", choice = "bray", on = TRUE)), "metric:bray")
  expect_identical(choices(star(s, param = "metric", choice = "bray", on = TRUE)), "metric:bray")      # again: nothing changes
  expect_identical(choices(star(s, param = "test", choice = "wilcox", on = TRUE)), c("metric:bray", "test:wilcox"))
  # The pages' and plots' stars are not touched.
  got <- response_json(star(s, param = "metric", choice = "bray", on = FALSE))
  expect_identical(vapply(got$choices, function (x) x$choice, ""), "wilcox")
  expect_length(got$pages, 0L)

  # Refused: half a choice, a choice with a page, names that are not ids.
  expect_identical(star(s, param = "metric", on = TRUE)$status, 400L)
  expect_identical(star(s, choice = "bray", on = TRUE)$status, 400L)
  expect_identical(star(s, param = "metric", choice = "bray", page = "ordination", on = TRUE)$status, 400L)
  expect_identical(star(s, param = "metric", choice = "bray curtis!", on = TRUE)$status, 400L)

  # At most so many.
  user <- db_query(s$DB, "SELECT DISTINCT user_id FROM star_choices", "T1")
  for (i in seq_len(max_star_choices))
    DBI::dbExecute(s$DB, "INSERT INTO star_choices (user_id, param, choice) VALUES (?, 'm', ?)", params = list(user, paste0("c", i)))
  expect_identical(star(s, param = "metric", choice = "jaccard", on = TRUE)$status, 400L)
  expect_identical(star(s, param = "m", choice = "c1", on = FALSE)$status, 200L)
})
