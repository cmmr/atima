# The record of ATIMA's own errors on a shared server (`R/errors-record.R`):
# what an internal error and an error in the browser keep, who sees them,
# and how long they are kept.

errors_setup <- function (env = parent.frame(), auth = "accounts") {
  REQ     <- local_test_req(env, auth = auth)
  ada     <- add_test_user(REQ$DB, "Ada Lovelace")
  DBI::dbExecute(REQ$DB, "UPDATE users SET email = 'ada@example.org' WHERE user_id = ?", params = list(ada))
  project <- add_test_project(REQ$DB, ada)$project_id
  DBI::dbExecute(REQ$DB, "UPDATE projects SET title = 'Gut samples' WHERE project_id = ?", params = list(project))
  list(REQ = REQ, app = test_app(REQ), ada = ada, project = project, session = add_test_session(REQ$DB, ada, project))
}

errors_kept <- function (DB) DBI::dbGetQuery(DB, "SELECT * FROM errors ORDER BY at_utc, error_id")

post <- function (s, path, body = list(), session = s$session)
  handle_request(fake_request("POST", path, body, session), s$app)


test_that("an internal error is kept with who it happened to and everything the log has", {

  s <- errors_setup()
  local_log()
  local_mocked_bindings(api_heartbeat = function (REQ) {
    db_query(REQ$DB, "SELECT no_such_column FROM users WHERE email = ?", "Leak1", list("ada@example.org"))
  })

  resp <- post(s, "/api/session/heartbeat")
  body <- response_json(resp)
  expect_identical(resp$status, 500L)
  expect_true(body$error$recorded)

  kept <- errors_kept(s$REQ$DB)
  expect_identical(nrow(kept), 1L)
  expect_identical(kept$error_id, body$error$id)
  expect_identical(kept$source, "server")
  expect_identical(kept$status, 500L)
  expect_identical(kept$route, "POST /api/session/heartbeat")
  expect_identical(kept$email, "ada@example.org")
  expect_identical(kept$full_name, "Ada Lovelace")
  expect_identical(kept$project, "Gut samples")
  expect_identical(as.integer(kept$project_id), as.integer(s$project))

  # The record has what the browser's report leaves out.
  details <- jsonlite::fromJSON(kept$details, simplifyVector = FALSE)
  expect_identical(details$params, list("ada@example.org"))
  expect_identical(details$sql, "SELECT no_such_column FROM users WHERE email = ?")
  expect_match(details$report, body$error$id, fixed = TRUE)
  expect_true(any(grepl("db_query", unlist(details$calls))))
})


test_that("an error in the browser's own code is kept, up to a limit an hour", {

  s <- errors_setup()
  local_log()

  resp <- post(s, "/api/error", list(message = "p.choices.map is not a function",
    stack = "TypeError: ...\n  at choice (/www/js/controls.js:153:36)", page = "#/page/da-test", settings = "eyJ2Ijp7fX0"))
  body <- response_json(resp)
  expect_identical(resp$status, 200L)
  expect_true(body$recorded)
  expect_match(body$id, "^[A-Za-z0-9]{8}$")

  kept <- errors_kept(s$REQ$DB)
  expect_identical(kept$source, "browser")
  expect_identical(kept$page, "#/page/da-test")
  expect_identical(kept$email, "ada@example.org")
  expect_identical(kept$message, "p.choices.map is not a function")
  expect_match(jsonlite::fromJSON(kept$details)$stack, "controls.js:153", fixed = TRUE)

  # A page that fails over and over is kept no more than the limit.
  for (i in seq_len(error_browser_per_hour)) post(s, "/api/error", list(message = "again"))
  expect_identical(nrow(errors_kept(s$REQ$DB)), error_browser_per_hour)
  expect_false(response_json(post(s, "/api/error", list(message = "once more")))$recorded)
})


test_that("only administrators list the errors, found by email, id or project", {

  s <- errors_setup()
  local_log()
  for (m in c("first", "second", "third")) post(s, "/api/error", list(message = m))

  expect_identical(post(s, "/api/errors/list")$status, 403L)

  admin   <- add_test_user(s$REQ$DB, "Grace Hopper", is_admin = TRUE)
  session <- add_test_session(s$REQ$DB, admin, s$project)

  listed <- response_json(post(s, "/api/errors/list", session = session))
  expect_identical(vapply(listed$errors, `[[`, "", "message"), c("third", "second", "first"))
  expect_false(listed$more)

  found <- response_json(post(s, "/api/errors/list", list(search = "ADA@example"), session = session))
  expect_length(found$errors, 3L)
  expect_length(response_json(post(s, "/api/errors/list", list(search = "Gut samp"), session = session))$errors, 3L)
  expect_length(response_json(post(s, "/api/errors/list", list(search = "nobody@"), session = session))$errors, 0L)

  id <- listed$errors[[2]]$error_id
  expect_identical(response_json(post(s, "/api/errors/list", list(search = id), session = session))$errors[[1]]$message, "second")

  # The next page starts after the last error shown.
  older <- response_json(post(s, "/api/errors/list", list(before = listed$errors[[1]]$error_id), session = session))
  expect_identical(vapply(older$errors, `[[`, "", "message"), c("second", "first"))
})


test_that("the errors are deleted after usage_months", {

  s <- errors_setup()
  DBI::dbExecute(s$REQ$DB, "INSERT INTO errors (error_id, at_utc, source, message) VALUES ('Old1', '2020-01-01 00:00:00', 'server', 'old')")
  DBI::dbExecute(s$REQ$DB, "INSERT INTO errors (error_id, source, message) VALUES ('New1', 'server', 'new')")

  expect_identical(cleanup_errors(s$REQ$DB, Sys.time(), 25L), 1L)
  expect_identical(errors_kept(s$REQ$DB)$error_id, "New1")
})


test_that("a local install keeps no record of errors", {

  s <- errors_setup(auth = "none")
  local_log()
  local_mocked_bindings(api_heartbeat = function (REQ) stop("broken"))

  body <- response_json(post(s, "/api/session/heartbeat"))
  expect_null(body$error$recorded)
  expect_match(body$error$report, "broken", fixed = TRUE)
  expect_identical(nrow(errors_kept(s$REQ$DB)), 0L)
})
