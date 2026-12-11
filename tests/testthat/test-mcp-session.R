# Sessions of AI apps (R/mcp-session.R): the `Mcp-Session-Id` header is to
# an app that has not signed in what the auth cookie is to a browser. These
# tests are about who can reach what: a session's guest is reached only
# through its session, a session's id never reaches an account by itself,
# and signing in moves a guest's work to the account that signed in, and
# to no other.


alpha_request <- list(steps = list(test = list(groups = "Body Site")))

# A server with accounts and the two example projects.
local_sessions <- function (env = parent.frame()) {
  testthat::skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")
  REQ <- local_test_req(env, auth = "oidc")
  test_seed(REQ$DB, REQ$CONFIG)
  list(REQ = REQ, DB = REQ$DB, app = test_app(REQ))
}

n_guests   <- function (DB) db_query(DB, "SELECT COUNT(*) FROM users WHERE is_guest = 1", "TSGst")
n_sessions <- function (DB) db_query(DB, "SELECT COUNT(*) FROM mcp_sessions", "TSSes")

session_row <- function (DB, id) {
  db_query(DB, "SELECT * FROM mcp_sessions WHERE session_sha = ?", "TSRow", list(bearer_sha(id)), simplify = FALSE)
}

project_id_of <- function (DB, key) {
  db_query(DB, "SELECT project_id FROM projects WHERE access_key = ? OR public_key = ?", "TSPid", list(key, key))
}

owner_of <- function (DB, key) {
  db_query(DB, "SELECT user_id FROM permissions WHERE project_id = ? AND is_editor = 1", "TSOwn", list(project_id_of(DB, key)))
}

keys_listed <- function (result) vapply(result$structuredContent$projects, `[[`, "", "project")

expect_refusal <- function (result, pattern = NULL) {
  expect_true(result$isError)
  if (!is.null(pattern)) expect_match(result$content[[1]]$text, pattern)
  invisible(result$content[[1]]$text)
}

# A request of the handshake era, sent; returns status and parsed body.
rpc <- function (app, method, params = NULL, session = NULL, token = NULL, id = 1L) {
  resp <- handle_request(mcp_legacy_as(method, params, session, token, id), app)
  list(status = resp$status, body = if (length(resp$body) && nzchar(paste(resp$body, collapse = ""))) tryCatch(response_json(resp), error = function (e) NULL), resp = resp)
}

# The `guest:<code>` scope in a sign-in request.
link_scope <- function (resp) {
  header <- resp$headers[["WWW-Authenticate"]]
  expect_match(header, 'scope="[a-z ]*guest:[A-Za-z0-9]{43}"')
  sub('^.*scope="[a-z ]*(guest:[A-Za-z0-9]{43})".*$', "\\1", header)
}

ticket_of <- function (result) result$structuredContent$fields$ticket

send_file <- function (app, ticket, file, name = basename(file)) {
  form <- multipart_body(list(ticket = ticket, file = list(filename = name, value = read_file_raw(file))))
  req  <- fake_request("POST", "/api/upload", form$body, content_type = form$content_type)
  req$HTTP_HOST <- "localhost:8080"
  handle_request(req, app)
}

local_biom_file <- function (env = parent.frame()) {
  file <- withr::local_tempfile(fileext = ".biom", .local_envir = env)
  rbiom::write_biom(rbiom::rarefy(rbiom::hmp50, depth = 1500), file)
  file
}

# A small table of counts, as text.
small_table <- function () {
  counts <- as.matrix(rbiom::rarefy(rbiom::hmp50, depth = 1500)$counts)[1:30, 1:12]
  lines  <- c(
    paste(c("#OTU ID", colnames(counts)), collapse = "\t"),
    vapply(seq_len(nrow(counts)), function (i) paste(c(rownames(counts)[[i]], counts[i, ]), collapse = "\t"), "") )
  paste(lines, collapse = "\n")
}


# The protocol ------------------------------------------------------------------

test_that("a session is given by initialize, needed after it, and unknown once it ends or runs out", {

  s <- local_sessions()

  # The handshake's answer carries a new random id; the server keeps only
  # its SHA-256, as it does an auth cookie's.
  opened <- mcp_initialize(s$app)
  id     <- opened$headers[["Mcp-Session-Id"]]
  expect_identical(opened$status, 200L)
  expect_match(id, "^[A-Za-z0-9]{64}$")
  row <- session_row(s$DB, id)
  expect_identical(nrow(row), 1L)
  expect_identical(row$session_sha, as.character(openssl::sha256(id)))
  expect_false(any(grepl(id, unlist(DBI::dbReadTable(s$DB, "mcp_sessions")), fixed = TRUE)))
  # No guest until one is needed.
  expect_true(is.na(row$user_id))
  expect_identical(n_guests(s$DB), 0L)
  expect_false(identical(id, mcp_open_session(s$app)))

  # With it, requests are answered; the notification after the handshake
  # needs none.
  expect_identical(rpc(s$app, "tools/list", session = id)$status, 200L)
  expect_identical(rpc(s$app, "notifications/initialized", id = NULL)$status, 202L)
  expect_identical(rpc(s$app, "notifications/initialized", session = id, id = NULL)$status, 202L)

  # Without it: 400.
  missing <- rpc(s$app, "tools/list")
  expect_identical(missing$status, 400L)
  expect_identical(missing$body$error$code, -32600L)
  expect_match(missing$body$error$message, "Mcp-Session-Id header is missing")

  # An id the server does not know, however it came to be, is 404, and the
  # same 404 whatever it is: made up, of the wrong form, a browser's auth
  # cookie, or a guest's.
  ada     <- add_test_user(s$DB, "Ada Lovelace")
  browser <- add_test_session(s$DB, ada, project_id_of(s$DB, "hmp50"))
  answers <- lapply(list(random_string(64), "x", strrep("a", 300), browser$auth_token), function (value) {
    out <- rpc(s$app, "tools/list", session = value)
    expect_identical(out$status, 404L)
    expect_identical(out$body$error$code, -32001L)
    out$body$error$message
  })
  expect_length(unique(answers), 1L)
  expect_match(answers[[1]], "Start a new session with initialize")
  expect_identical(rpc(s$app, "notifications/initialized", session = random_string(64), id = NULL)$status, 404L)

  # A session in use is kept for as long as a browser guest's cookie,
  # counted from its last use.
  db_query(s$DB, "UPDATE mcp_sessions SET expires_utc = ? WHERE session_sha = ?", "TSExp1", list(sql_time(Sys.time() + 60), bearer_sha(id)))
  rpc(s$app, "tools/list", session = id)
  expires <- as.POSIXct(session_row(s$DB, id)$expires_utc, tz = "UTC")
  expect_true(abs(as.numeric(difftime(expires, Sys.time() + s$REQ$CONFIG$guest_ttl, units = "secs"))) < 120)

  # Run out: 404, and the cleanup removes it.
  db_query(s$DB, "UPDATE mcp_sessions SET expires_utc = ? WHERE session_sha = ?", "TSExp2", list(sql_time(Sys.time() - 1), bearer_sha(id)))
  expect_identical(rpc(s$app, "tools/list", session = id)$status, 404L)
  before <- n_sessions(s$DB)
  cleanup_run(s$DB, s$REQ$CONFIG)
  expect_identical(n_sessions(s$DB), before - 1L)

  # An app that brings an old id to a new handshake gets a new session.
  again <- mcp_initialize(s$app, session = id)
  expect_identical(again$status, 200L)
  expect_false(identical(again$headers[["Mcp-Session-Id"]], id))
})


test_that("an app of revision 2026-07-28 has no session: it reads without a guest, and is given a guest id to keep anything", {

  s <- local_sessions()

  # A session header is ignored, and none is given.
  req <- mcp_as(NULL, "tools/call", list(name = "describe_project", arguments = list(project = "hmp50")))
  req$HEADERS[["mcp-session-id"]] <- random_string(64)
  resp <- handle_request(req, s$app)
  expect_identical(resp$status, 200L)
  expect_false(isTRUE(response_json(resp)$result$isError))
  expect_null(resp$headers[["Mcp-Session-Id"]])
  expect_identical(n_sessions(s$DB), 0L)
  expect_null(response_json(resp)$result$structuredContent$guest_id)

  # Reading and running make nobody, and say how to become a guest.
  ran <- call_as(s$app, NULL, "run_page", list(project = "hmp50", page = "alpha", request = alpha_request))
  expect_match(ran$structuredContent$working_copy$guest_note, "its result gives you a guest_id")
  expect_true(ran$structuredContent$working_copy$can_save_as)
  expect_null(ran$structuredContent$guest_id)
  expect_identical(n_guests(s$DB), 0L)

  # Each tool that needs a guest makes one (here, one each, since none
  # sends the id back) and gives its guest id.
  for (name in c("keep_result", "save_project_as", "upload_project", "copy_project")) {
    args <- switch(name,
      keep_result     = list(project = "hmp50", page = "ordination", request = json_empty()),
      save_project_as = list(project = "hmp50", title = "Mine"),
      upload_project  = json_empty(),
      copy_project    = list(project = "hmp50", title = "Mine") )
    out <- call_as(s$app, NULL, name, args)
    expect_false(isTRUE(out$isError), info = name)
    expect_match(out$structuredContent$guest_id, "^[A-Za-z0-9]{64}$", info = name)
    expect_identical(names(out$structuredContent)[1:2], c("guest_id", "guest_id_note"), info = name)
  }
  expect_identical(n_guests(s$DB), 4L)
  expect_identical(n_sessions(s$DB), 4L)
})


test_that("a server without accounts gives no sessions", {

  mcp    <- local_mcp()
  opened <- mcp$send(mcp_http(list(jsonrpc = "2.0", id = 1L, method = "initialize", params = list(protocolVersion = "2025-11-25"))))
  expect_identical(opened$status, 200L)
  expect_null(opened$headers[["Mcp-Session-Id"]])

  request <- fake_request("DELETE", "/mcp")
  request$HEADERS <- c("mcp-session-id" = random_string(64))
  expect_identical(handle_request(request, mcp$app)$status, 405L)
})


test_that("DELETE /mcp ends a guest's session and the guest with it", {

  s  <- local_sessions()
  id <- mcp_open_session(s$app)

  session_result(s$app, id, "keep_result", list(project = "hmp50", page = "ordination", request = json_empty()))
  saved <- session_result(s$app, id, "save_project_as", list(project = "hmp50", title = "Guest work"))$structuredContent$project
  session_result(s$app, id, "keep_result", list(project = "gems", page = "ordination", request = json_empty()))
  expect_identical(n_guests(s$DB), 1L)

  expect_identical(mcp_end_session(s$app, NULL)$status, 400L)
  expect_identical(mcp_end_session(s$app, random_string(64))$status, 404L)

  expect_identical(mcp_end_session(s$app, id)$status, 204L)
  expect_identical(n_sessions(s$DB), 0L)
  expect_identical(n_guests(s$DB), 0L)
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM sessions WHERE for_tools = 1", "TSCop"), 0L)
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM report_items WHERE project_id IS NULL", "TSRi"), 0L)

  # The id is unknown from then on, and what the guest saved is erased by
  # the cleanup, as a forgotten guest's is.
  expect_identical(rpc(s$app, "tools/list", session = id)$status, 404L)
  expect_identical(mcp_end_session(s$app, id)$status, 404L)
  cleanup_run(s$DB, s$REQ$CONFIG)
  expect_null(project_id_of(s$DB, saved))
})


test_that("an expired session's guest is forgotten with it", {

  s  <- local_sessions()
  id <- mcp_open_session(s$app)
  session_result(s$app, id, "save_project_as", list(project = "hmp50", title = "Guest work"))
  expect_identical(n_guests(s$DB), 1L)

  later <- Sys.time() + s$REQ$CONFIG$guest_ttl + 3600
  cleanup_run(s$DB, s$REQ$CONFIG, now = later)
  cleanup_run(s$DB, s$REQ$CONFIG, now = later)
  expect_identical(n_sessions(s$DB), 0L)
  expect_identical(n_guests(s$DB), 0L)
})


# Accounts ------------------------------------------------------------------------

test_that("a session's id alone never reaches a signed-in person's data", {

  s   <- local_sessions()
  ada <- add_test_user(s$DB, "Ada Lovelace")
  bob <- add_test_user(s$DB, "Bob Babbage")
  a   <- add_test_grant(s$DB, ada)
  b   <- add_test_grant(s$DB, bob)
  key <- call_as(s$app, a$access_token, "copy_project", list(project = "hmp50", title = "Ada's own"))$structuredContent$project

  # Ada's app opens a session with its token: it is tied to her.
  id <- mcp_open_session(s$app, a$access_token)
  expect_identical(session_row(s$DB, id)$user_id, ada)
  expect_true(key %in% keys_listed(session_result(s$app, id, "list_projects", token = a$access_token)))

  # The id without the token is asked to sign in, for every request.
  for (method in c("tools/list", "ping")) {
    out <- rpc(s$app, method, session = id)
    expect_identical(out$status, 401L, info = method)
    expect_match(out$resp$headers[["WWW-Authenticate"]], "resource_metadata=", info = method)
  }
  resp <- session_call(s$app, id, "describe_project", list(project = key))
  expect_identical(resp$status, 401L)
  expect_no_match(resp$body, "Ada")

  # With Bob's token it is a session that does not exist, and so is any
  # use of it to end Ada's session.
  out <- rpc(s$app, "tools/list", session = id, token = b$access_token)
  expect_identical(out$status, 404L)
  expect_identical(mcp_end_session(s$app, id)$status, 401L)
  expect_identical(mcp_end_session(s$app, id, b$access_token)$status, 404L)
  expect_identical(n_sessions(s$DB), 1L)

  # A guest's session cannot be made to reach Ada's projects either.
  guest <- mcp_open_session(s$app)
  expect_false(key %in% keys_listed(session_result(s$app, guest, "list_projects")))
  expect_refusal(session_result(s$app, guest, "describe_project", list(project = key)))

  # Ada ends her session; her account and project stay.
  expect_identical(mcp_end_session(s$app, id, a$access_token)$status, 204L)
  expect_false(is.null(project_id_of(s$DB, key)))
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM users WHERE user_id = ?", "TSAda", list(ada)), 1L)
})


test_that("an app that sends its token with its guest's session keeps the guest's work, once", {

  s   <- local_sessions()
  ada <- add_test_user(s$DB, "Ada Lovelace")
  a   <- add_test_grant(s$DB, ada)
  id  <- mcp_open_session(s$app)

  # Ada had a working copy of hmp50 of her own, from before.
  call_as(s$app, a$access_token, "keep_result", list(project = "gems", page = "ordination", request = json_empty()))
  call_as(s$app, a$access_token, "keep_result", list(project = "hmp50", page = "ordination", request = json_empty(), caption = "Ada's old"))

  # As a guest: a saved project with unsaved changes, a copy, and unsaved
  # changes on hmp50. (Save as takes the working copy to the new project.)
  saved  <- session_result(s$app, id, "save_project_as", list(project = "hmp50", title = "Guest work"))$structuredContent$project
  session_result(s$app, id, "keep_result", list(project = saved, page = "ordination", request = json_empty()))
  copied <- session_result(s$app, id, "copy_project", list(project = "gems", title = "Guest copy"))$structuredContent$project
  session_result(s$app, id, "keep_result", list(project = "hmp50", page = "alpha", request = alpha_request, caption = "From the guest"))
  guest <- session_row(s$DB, id)$user_id
  expect_identical(owner_of(s$DB, saved), guest)

  # The first request with both: the guest's work is Ada's, and the result
  # says what came over.
  first <- session_result(s$app, id, "list_report", list(project = "hmp50"), token = a$access_token)
  expect_identical(vapply(first$structuredContent$items, `[[`, "", "caption"), "From the guest")
  told <- first$structuredContent$signed_in
  expect_match(told$note, "signed in, as Ada Lovelace")
  expect_setequal(vapply(told$projects, `[[`, "", "project"), c(saved, copied))
  copies <- told$working_copies
  expect_setequal(vapply(copies, `[[`, "", "project"), c("hmp50", saved))
  expect_identical(unlist(Filter(function (c) c$project == "hmp50", copies)[[1]]$unsaved), "report")

  # Told once.
  expect_null(session_result(s$app, id, "list_report", list(project = "hmp50"), token = a$access_token)$structuredContent$signed_in)

  # The guest is gone; its projects and copies are Ada's; her own copy of
  # gems is kept, and her old copy of hmp50 gave way to the guest's.
  expect_identical(n_guests(s$DB), 0L)
  expect_identical(owner_of(s$DB, saved), ada)
  expect_identical(owner_of(s$DB, copied), ada)
  expect_identical(session_row(s$DB, id)$user_id, ada)
  expect_length(call_as(s$app, a$access_token, "list_report", list(project = "gems"))$items, 0L)
  expect_true(call_as(s$app, a$access_token, "list_report", list(project = "gems"))$structuredContent$working_copy$exists)
  expect_identical(
    vapply(call_as(s$app, a$access_token, "list_report", list(project = "hmp50"))$structuredContent$items, `[[`, "", "caption"),
    "From the guest" )

  # The old id gives no guest access any more: it is Ada's, and needs her
  # token.
  expect_identical(session_call(s$app, id, "list_report", list(project = "hmp50"))$status, 401L)
  expect_identical(session_call(s$app, id, "list_projects")$status, 401L)

  # A session that had not needed a guest yet just becomes the account's.
  fresh <- mcp_open_session(s$app)
  expect_null(session_result(s$app, fresh, "list_projects", token = a$access_token)$structuredContent$signed_in)
  expect_identical(session_row(s$DB, fresh)$user_id, ada)

  # An app that starts its new session with the token and the old id gets
  # the same.
  id2 <- mcp_open_session(s$app)
  session_result(s$app, id2, "save_project_as", list(project = "gems", title = "Second guest"))
  opened <- mcp_initialize(s$app, token = a$access_token, session = id2)
  expect_identical(opened$status, 200L)
  new_id <- opened$headers[["Mcp-Session-Id"]]
  told   <- session_result(s$app, new_id, "list_projects", token = a$access_token)$structuredContent$signed_in
  expect_identical(vapply(told$projects, `[[`, "", "title"), "Second guest")
  expect_identical(n_guests(s$DB), 0L)
})


# Signing in from a new session: the link code ---------------------------------------

test_that("the sign-in request of a guest's session carries a code that moves the guest's work to whoever signs in with it", {

  s      <- local_sessions()
  mock   <- local_mock_issuer()
  client <- local_mock_app(mock)
  id     <- mcp_open_session(s$app)

  saved <- session_result(s$app, id, "save_project_as", list(project = "hmp50", title = "Guest work"))$structuredContent$project
  session_result(s$app, id, "keep_result", list(project = "hmp50", page = "alpha", request = alpha_request, caption = "From the guest"))

  # sign_in, and any tool that needs it, asks for the code's scope too.
  asked <- session_call(s$app, id, "sign_in")
  expect_identical(asked$status, 401L)
  link  <- link_scope(asked)
  expect_match(asked$headers[["WWW-Authenticate"]], sprintf('scope="read %s"', link), fixed = TRUE)
  # A new request replaces it.
  link <- link_scope(session_call(s$app, id, "set_level_order", list(project = "hmp50", field = "Body Site", levels = list("Stool"))))

  # The person signs in with it, and sees that the guest's work will come.
  out <- connect_app(s$app, mock, client, scope = paste("read", link))
  expect_identical(out$page$status, 200L)
  expect_match(out$page$body, "has worked on ATIMA without signing in")
  expect_identical(out$token$status, 200L)
  expect_identical(out$tokens$scope, "read")

  ada <- db_query(s$DB, "SELECT user_id FROM users WHERE full_name = 'Ada Lovelace'", "TSAda1")
  expect_identical(owner_of(s$DB, saved), ada)
  expect_identical(n_guests(s$DB), 0L)

  # The app starts a new session with its token: the first result says
  # what came over, and the working copy is there.
  new_id <- mcp_open_session(s$app, out$tokens$access_token)
  first  <- session_result(s$app, new_id, "list_report", list(project = "hmp50"), token = out$tokens$access_token)
  expect_identical(vapply(first$structuredContent$items, `[[`, "", "caption"), "From the guest")
  expect_identical(vapply(first$structuredContent$signed_in$projects, `[[`, "", "project"), saved)

  # The old id is Ada's now and opens nothing without her token.
  expect_identical(session_call(s$app, id, "list_projects")$status, 401L)

  # The code works once: Bob signing in with it gets nothing of Ada's.
  mock$identity <- list(sub = "sub-bob", name = "Bob Babbage", email = "bob@example.org")
  again <- connect_app(s$app, mock, client, scope = paste("read", link))
  expect_identical(again$token$status, 200L)
  expect_no_match(again$page$body, "without signing in")
  bob <- db_query(s$DB, "SELECT user_id FROM users WHERE full_name = 'Bob Babbage'", "TSBob1")
  expect_false(saved %in% keys_listed(call_as(s$app, again$tokens$access_token, "list_projects")))
  expect_identical(owner_of(s$DB, saved), ada)
  expect_null(call_as(s$app, again$tokens$access_token, "list_projects")$structuredContent$signed_in)
  expect_false(identical(ada, bob))
})


test_that("a link code that ran out, was cancelled, or is held by another app moves nothing", {

  s       <- local_sessions()
  mock    <- local_mock_issuer()
  client  <- local_mock_app(mock)
  other   <- local_mock_app(mock, client_id = "https://other.test/oauth/client.json", name = "Other App", redirect_uri = "https://other.test/callback")
  links   <- s$REQ$AUTH$oauth$links
  id      <- mcp_open_session(s$app)
  saved   <- session_result(s$app, id, "save_project_as", list(project = "hmp50", title = "Guest work"))$structuredContent$project
  guest   <- owner_of(s$DB, saved)

  # Ran out: ten minutes.
  link <- link_scope(session_call(s$app, id, "sign_in"))
  key  <- ls(links)
  expect_length(key, 1L)
  entry <- links[[key]]; entry$created <- Sys.time() - oauth_pending_ttl - 1; links[[key]] <- entry
  out <- connect_app(s$app, mock, client, scope = paste("read", link))
  expect_identical(out$token$status, 200L)
  expect_no_match(out$page$body, "without signing in")
  expect_identical(owner_of(s$DB, saved), guest)

  # A code nobody issued, and one of the wrong form, are no codes.
  for (made_up in c(paste0("guest:", random_string(43)), "guest:short")) {
    out <- connect_app(s$app, mock, client, cookies = out$cookies, scope = paste("read", made_up))
    expect_no_match(out$page$body, "without signing in")
  }
  expect_identical(owner_of(s$DB, saved), guest)

  # Cancelled: nothing moves, and the code can be held again, by the same
  # app only.
  link  <- link_scope(session_call(s$app, id, "sign_in"))
  page  <- settled(handle_request(browser_get("/oauth/authorize", authorize_query(client, scope = paste("read", link)), out$cookies), s$app))
  expect_match(page$body, "without signing in")
  no    <- handle_request(form_post("/oauth/approve", c(approval_fields(page), list(decision = "cancel")), out$cookies), s$app)
  expect_identical(no$status, 303L)
  expect_identical(owner_of(s$DB, saved), guest)
  theirs <- settled(handle_request(browser_get("/oauth/authorize", authorize_query(other, scope = paste("read", link)), out$cookies), s$app))
  expect_no_match(theirs$body, "without signing in")
  again <- settled(handle_request(browser_get("/oauth/authorize", authorize_query(client, scope = paste("read", link)), out$cookies), s$app))
  expect_match(again$body, "without signing in")

  # While one authorization holds it, another of the same app does not;
  # and a code held by one app is not another's, even after.
  expect_no_match(settled(handle_request(browser_get("/oauth/authorize", authorize_query(client, scope = paste("read", link)), out$cookies), s$app))$body, "without signing in")
  link <- link_scope(session_call(s$app, id, "sign_in"))
  held <- settled(handle_request(browser_get("/oauth/authorize", authorize_query(other, scope = paste("read", link)), out$cookies), s$app))
  expect_match(held$body, "without signing in")
  mine <- connect_app(s$app, mock, client, cookies = out$cookies, scope = paste("read", link))
  expect_no_match(mine$page$body, "without signing in")
  expect_identical(owner_of(s$DB, saved), guest)

  # Ending the guest's session ends its code: the other app's sign-in then
  # brings nothing.
  expect_identical(mcp_end_session(s$app, id)$status, 204L)
  late <- handle_request(form_post("/oauth/approve", c(approval_fields(held), list(decision = "connect")), out$cookies), s$app)
  expect_identical(late$status, 303L)
  expect_identical(n_guests(s$DB), 0L)
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM permissions WHERE project_id = ?", "TSPrm", list(project_id_of(s$DB, saved))), 0L)
})


# Uploads and copies -----------------------------------------------------------------

test_that("a guest uploads and copies as a browser guest does, and only their session sees it", {

  s    <- local_sessions()
  sid1 <- mcp_open_session(s$app)
  sid2 <- mcp_open_session(s$app)
  file <- local_biom_file()

  # A ticket: where to send the file, and the fields, and the command.
  started <- session_result(s$app, sid1, "upload_project", list(title = "Guest upload"))
  expect_false(isTRUE(started$isError))
  ticket  <- ticket_of(started)
  expect_match(ticket, "^atu_[A-Za-z0-9]{40}$")
  expect_identical(started$structuredContent$url, "http://localhost:8080/api/upload")
  expect_match(started$structuredContent$command, ticket, fixed = TRUE)
  expect_identical(n_guests(s$DB), 1L)
  guest1 <- session_row(s$DB, sid1)$user_id

  # Another session cannot follow it.
  expect_refusal(session_result(s$app, sid2, "upload_status", list(upload = started$structuredContent$upload)), "no upload with that number")

  # Whoever sends the file, the project is the guest's who asked.
  resp <- send_file(s$app, ticket, file, "guest.biom")
  expect_identical(resp$status, 200L)
  key  <- response_json(resp)$project
  expect_identical(owner_of(s$DB, key), guest1)
  status <- session_result(s$app, sid1, "upload_status", list(upload = started$structuredContent$upload))$structuredContent
  expect_identical(status$state, "done")
  expect_identical(status$project, key)

  # The ticket works once.
  expect_identical(send_file(s$app, ticket, file)$status, 403L)

  # Only the guest's session sees the project.
  expect_true(key %in% keys_listed(session_result(s$app, sid1, "list_projects")))
  expect_false(key %in% keys_listed(session_result(s$app, sid2, "list_projects")))
  expect_identical(
    expect_refusal(session_result(s$app, sid2, "describe_project", list(project = key))),
    expect_refusal(session_result(s$app, sid2, "describe_project", list(project = "abcdefghijkl"))) )

  # A part of it can be replaced, by the guest only; a public example's
  # cannot.
  expect_false(isTRUE(session_result(s$app, sid1, "upload_component", list(project = key, component = "metadata"))$isError))
  expect_refusal(session_result(s$app, sid2, "upload_component", list(project = key, component = "metadata")))
  expect_refusal(session_result(s$app, sid1, "upload_component", list(project = "hmp50", component = "metadata")), "permission")

  # A small table can come as text, and is a project at once.
  inline <- session_result(s$app, sid1, "upload_project", list(content = small_table(), filename = "small.tsv"))
  expect_false(isTRUE(inline$isError))
  small  <- inline$structuredContent$project
  expect_identical(inline$structuredContent$samples, 12L)
  expect_identical(inline$structuredContent$title, "small")
  expect_identical(owner_of(s$DB, small), guest1)
  expect_false(small %in% keys_listed(session_result(s$app, sid2, "list_projects")))

  # Too long, or not a table: refused, and nothing is made.
  before <- db_query(s$DB, "SELECT COUNT(*) FROM projects", "TSPrj1")
  long   <- session_call(s$app, sid1, "upload_project", list(content = strrep("a", upload_inline_max + 1L)))
  expect_true(isTRUE(response_json(long)$result$isError) || !is.null(response_json(long)$error))
  expect_refusal(session_result(s$app, sid1, "upload_project", list(content = "not a table at all")))
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM projects", "TSPrj2"), before)

  # copy_project: a private copy of the guest's.
  copied <- session_result(s$app, sid2, "copy_project", list(project = "hmp50", title = "Guest copy"))$structuredContent$project
  guest2 <- session_row(s$DB, sid2)$user_id
  expect_identical(owner_of(s$DB, copied), guest2)
  expect_false(copied %in% keys_listed(session_result(s$app, sid1, "list_projects")))

  # A signed-in person's app does not see a guest's uploads either.
  ada <- add_test_user(s$DB, "Ada Lovelace")
  a   <- add_test_grant(s$DB, ada)
  expect_refusal(call_as(s$app, a$access_token, "upload_status", list(upload = started$structuredContent$upload)), "no upload with that number")

  # Signing in brings the uploads along.
  told <- session_result(s$app, sid1, "list_projects", token = a$access_token)$structuredContent
  expect_true(all(c(key, small) %in% keys_listed(list(structuredContent = told))))
  expect_identical(
    session_result(s$app, sid1, "upload_status", list(upload = started$structuredContent$upload), token = a$access_token)$structuredContent$state,
    "done" )
})


# The limit on new guests ---------------------------------------------------------------

test_that("one address may start only so many guests an hour, in browsers and apps together", {

  s <- local_sessions()
  s$REQ$CONFIG$guests_per_hour <- 3L
  s$app <- test_app(s$REQ)

  init <- function () handle_request(browser_post_init(list()), s$app)

  # A browser, and two apps' sessions: three guests.
  expect_identical(init()$status, 200L)
  for (i in 1:2) {
    id <- mcp_open_session(s$app)
    expect_false(isTRUE(session_result(s$app, id, "save_project_as", list(project = "hmp50", title = "Mine"))$isError))
  }
  expect_identical(n_guests(s$DB), 3L)

  # The fourth is refused, in a browser and in an app, and says why.
  refused <- init()
  expect_identical(refused$status, 429L)
  expect_match(response_json(refused)$error$message, "without signing in")

  id   <- mcp_open_session(s$app)
  resp <- session_call(s$app, id, "keep_result", list(project = "hmp50", page = "ordination", request = json_empty()))
  expect_refusal(response_json(resp)$result, "without signing in")
  expect_identical(n_guests(s$DB), 3L)

  # Reading needs no guest, and someone signed in needs none.
  expect_false(isTRUE(session_result(s$app, id, "describe_project", list(project = "hmp50"))$isError))
  ada <- add_test_user(s$DB, "Ada Lovelace")
  a   <- add_test_grant(s$DB, ada)
  expect_false(isTRUE(call_as(s$app, a$access_token, "keep_result", list(project = "hmp50", page = "ordination", request = json_empty()))$isError))

  # Another address is not held back, and an hour later this one is not.
  elsewhere <- browser_post_init(list())
  elsewhere$REMOTE_ADDR <- "192.0.2.9"
  expect_identical(handle_request(elsewhere, s$app)$status, 200L)
  expect_identical(init()$status, 429L)
  db_query(s$DB, "UPDATE guest_starts SET made_utc = ?", "TSOld", list(sql_time(Sys.time() - 3601)))
  expect_identical(init()$status, 200L)
  cleanup_run(s$DB, s$REQ$CONFIG)
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM guest_starts WHERE made_utc < ?", "TSStarts", list(sql_time(Sys.time() - 3600))), 0L)
})


test_that("the server lets a DELETE through to /mcp only, without a body", {

  check <- function (method, path = "/mcp", length = NULL) {
    out <- check_request_headers(list(REQUEST_METHOD = method, PATH_INFO = path, CONTENT_LENGTH = length), 1e6)
    if (is.null(out)) 0L else out$status
  }

  expect_identical(check("DELETE"), 0L)
  expect_identical(check("DELETE", length = "0"), 0L)
  expect_identical(check("DELETE", length = "10"), 413L)
  expect_identical(check("DELETE", "/api/project/delete"), 405L)
  expect_identical(check("PUT"), 405L)
  expect_identical(check("GET", "/"), 0L)
  expect_identical(check("POST", length = "100"), 0L)
  expect_identical(check("POST"), 411L)
  expect_identical(check("POST", length = "2000000"), 413L)
})
