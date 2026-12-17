# Guests of apps of revision 2026-07-28 (R/mcp-session.R): that revision
# has no sessions, so the server gives a guest's id in a tool result and
# the app sends it back as the `guest_id` argument of every call. These
# tests are about a whole flow with nothing but the argument, about what a
# model is told, and about who can reach what: a guest is reached only
# through its id, an id never reaches an account, ids of every other kind
# get one answer, and signing in moves a guest's work to the account that
# signed in.


alpha_request <- list(steps = list(test = list(groups = "Body Site")))

local_guests <- function (env = parent.frame()) {
  testthat::skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")
  REQ <- local_test_req(env, auth = "accounts")
  test_seed(REQ$DB, REQ$CONFIG)
  list(REQ = REQ, DB = REQ$DB, app = test_app(REQ))
}

n_guests <- function (DB) db_query(DB, "SELECT COUNT(*) FROM users WHERE is_guest = 1", "TGGst")
n_ids    <- function (DB) db_query(DB, "SELECT COUNT(*) FROM mcp_sessions", "TGIds")

id_row <- function (DB, id) {
  db_query(DB, "SELECT * FROM mcp_sessions WHERE session_sha = ?", "TGRow", list(bearer_sha(id)), simplify = FALSE)
}

owner_of <- function (DB, key) {
  sql <- "SELECT m.user_id FROM permissions m JOIN projects p USING (project_id) WHERE (p.access_key = ? OR p.public_key = ?) AND m.is_editor = 1"
  db_query(DB, sql, "TGOwn", list(key, key))
}

keys_of <- function (result) vapply(result$structuredContent$projects, `[[`, "", "project")

# A tool call of revision 2026-07-28, with a guest id and a token if given;
# returns the response.
guest_call <- function (app, name, arguments = json_empty(), guest_id = NULL, token = NULL) {
  if (!is.null(guest_id)) arguments[["guest_id"]] <- guest_id
  resp <- handle_request(mcp_as(token, "tools/call", list(name = name, arguments = arguments)), app)
  if (promises::is.promise(resp)) resp <- await(resp)$value
  resp
}

# The same; returns the JSON-RPC result.
guest_result <- function (...) {
  resp <- guest_call(...)
  body <- response_json(resp)
  if (is.null(body$result)) stop("tools/call failed: ", resp$status, " ", paste(resp$body, collapse = ""))
  body$result
}

# A request of the handshake era, sent; returns status and parsed body.
rpc <- function (app, method, params = NULL, session = NULL, token = NULL, id = 1L) {
  resp <- handle_request(mcp_legacy_as(method, params, session, token, id), app)
  list(status = resp$status, body = tryCatch(response_json(resp), error = function (e) NULL), resp = resp)
}

# The `guest:<code>` scope in a sign-in request.
link_scope <- function (resp) {
  header <- resp$headers[["WWW-Authenticate"]]
  expect_match(header, 'scope="[a-z ]*guest:[A-Za-z0-9]{43}"')
  sub('^.*scope="[a-z ]*(guest:[A-Za-z0-9]{43})".*$', "\\1", header)
}

refusal_text <- function (result) {
  expect_true(isTRUE(result$isError))
  result$content[[1]]$text
}

small_table <- function () {
  counts <- as.matrix(rbiom::rarefy(rbiom::hmp50, depth = 1500)$counts)[1:30, 1:12]
  lines  <- c(
    paste(c("#OTU ID", colnames(counts)), collapse = "\t"),
    vapply(seq_len(nrow(counts)), function (i) paste(c(rownames(counts)[[i]], counts[i, ]), collapse = "\t"), "") )
  paste(lines, collapse = "\n")
}

# What every result for a guest must carry: its id first, then one sentence
# that says to send it back.
expect_guest_id <- function (result, id, info = NULL) {
  data <- result$structuredContent
  expect_identical(data$guest_id, id, info = info)
  expect_identical(names(data)[1:2], c("guest_id", "guest_id_note"), info = info)
  expect_match(data$guest_id_note, sprintf('^Send "guest_id": "%s" with every later tool call in this conversation', id), info = info)
  # Apps that read only the text see the same, first.
  expect_match(result$content[[length(result$content)]]$text, sprintf('^\\{"guest_id":"%s","guest_id_note":', id), info = info)
}


# What a model is told ------------------------------------------------------------

test_that("a model is told to send guest_id back: in the instructions, in every tool's arguments, in every result", {

  s <- local_guests()

  expect_match(mcp_instructions, "When a result contains `guest_id`, send that value unchanged as the `guest_id` argument of every later tool call in this conversation")
  expect_match(mcp_instructions, "Never make one up; if a call says guest_id is unknown, call again without it")

  # Every tool takes it on a server with accounts, for apps that have not
  # signed in and for those that have (which send it once, to bring the
  # guest along); and none requires it.
  for (token in list(NULL, add_test_grant(s$DB, add_test_user(s$DB, "Ada Lovelace"))$access_token)) {
    tools <- response_json(handle_request(mcp_as(token, "tools/list"), s$app))$result$tools
    for (t in tools) {
      arg <- t$inputSchema$properties$guest_id
      expect_identical(arg$type, "string", info = t$name)
      expect_match(arg$description, "send it with every tool call in this conversation, unchanged", info = t$name)
      expect_match(arg$description, "never make one up", info = t$name)
      expect_false("guest_id" %in% unlist(t$inputSchema$required), info = t$name)
    }
  }

  # A server without accounts has no guests, and says nothing of them; an
  # id sent to it anyway is set aside.
  mcp   <- local_mcp()
  tools <- response_json(mcp$rpc("tools/list"))$result$tools
  for (t in tools) expect_null(t$inputSchema$properties$guest_id, info = t$name)
  out <- mcp$call("describe_project", list(project = "hmp50", guest_id = random_string(64)))
  expect_false(isTRUE(out$isError))
  expect_null(out$structuredContent$guest_id)
})


# A whole flow --------------------------------------------------------------------

test_that("an app of revision 2026-07-28 uploads, runs, keeps and saves as a guest with nothing but guest_id", {

  s <- local_guests()

  # Upload a table of counts with no metadata, as text: the result is the
  # new guest's, and gives its id.
  up <- guest_result(s$app, "upload_project", list(content = small_table(), filename = "small.tsv"))
  expect_false(isTRUE(up$isError))
  gid <- up$structuredContent$guest_id
  expect_match(gid, "^[A-Za-z0-9]{64}$")
  expect_guest_id(up, gid)
  key <- up$structuredContent$project
  expect_identical(n_guests(s$DB), 1L)
  guest <- id_row(s$DB, gid)$user_id
  expect_identical(owner_of(s$DB, key), guest)
  # Kept as SHA-256 only, for as long as a guest's cookie.
  expect_false(any(grepl(gid, unlist(DBI::dbReadTable(s$DB, "mcp_sessions")), fixed = TRUE)))
  expires <- as.POSIXct(id_row(s$DB, gid)$expires_utc, tz = "UTC")
  expect_true(abs(as.numeric(difftime(expires, Sys.time() + s$REQ$CONFIG$guest_ttl, units = "secs"))) < 120)

  # It lists the project, and an Ordination of it runs (no metadata).
  listed <- guest_result(s$app, "list_projects", guest_id = gid)
  expect_true(key %in% keys_of(listed))
  expect_guest_id(listed, gid)
  ran <- guest_result(s$app, "run_page", list(project = key, page = "ordination", request = json_empty()), guest_id = gid)
  expect_false(isTRUE(ran$isError))
  expect_identical(ran$content[[1]]$type, "image")
  expect_guest_id(ran, gid)
  expect_match(ran$structuredContent$working_copy$guest_note, "works as the guest its guest_id names")

  # Keep it, find it again, and save the working copy as a project.
  kept <- guest_result(s$app, "keep_result", list(project = key, page = "ordination", request = json_empty(), caption = "Mine"), guest_id = gid)
  expect_false(isTRUE(kept$isError))
  expect_guest_id(kept, gid)
  report <- guest_result(s$app, "list_report", list(project = key), guest_id = gid)
  expect_identical(vapply(report$structuredContent$items, `[[`, "", "caption"), "Mine")
  expect_true(report$structuredContent$working_copy$unsaved)
  as <- guest_result(s$app, "save_project_as", list(project = key, title = "Saved as"), guest_id = gid)
  expect_false(isTRUE(as$isError))
  expect_guest_id(as, gid)
  expect_identical(owner_of(s$DB, as$structuredContent$project), guest)
  expect_true(as$structuredContent$project %in% keys_of(guest_result(s$app, "list_projects", guest_id = gid)))

  # One guest throughout.
  expect_identical(n_guests(s$DB), 1L)
  expect_identical(n_ids(s$DB), 1L)

  # A failed call of the guest's still gives the id back.
  failed <- guest_result(s$app, "describe_project", list(project = "abcdefghijkl"), guest_id = gid)
  expect_match(refusal_text(failed), sprintf('Send "guest_id": "%s"', gid), fixed = TRUE)

  # Without the id the app is nobody: the guest's projects are not there.
  expect_false(key %in% keys_of(guest_result(s$app, "list_projects")))
})


test_that("a call that makes a guest and then fails makes nobody, and gives no id", {

  s   <- local_guests()
  ada <- add_test_user(s$DB, "Ada Lovelace")
  a   <- add_test_grant(s$DB, ada)
  key <- call_as(s$app, a$access_token, "copy_project", list(project = "hmp50", title = "Ada's own"))$structuredContent$project

  out <- guest_result(s$app, "keep_result", list(project = key, page = "ordination", request = json_empty()))
  text <- refusal_text(out)
  expect_no_match(text, "guest_id")
  expect_identical(n_guests(s$DB), 0L)
  expect_identical(n_ids(s$DB), 0L)
})


# Ids that are not a guest's ------------------------------------------------------

test_that("an unknown, expired, ended or other kind of guest_id gets one answer, which says to call again without it", {

  s   <- local_guests()
  ada <- add_test_user(s$DB, "Ada Lovelace")
  a   <- add_test_grant(s$DB, ada)

  # A live guest, to have ids of every kind next to it.
  live <- guest_result(s$app, "keep_result", list(project = "hmp50", page = "ordination", request = json_empty()))$structuredContent$guest_id

  expired <- guest_result(s$app, "copy_project", list(project = "hmp50", title = "Soon gone"))$structuredContent$guest_id
  db_query(s$DB, "UPDATE mcp_sessions SET expires_utc = ? WHERE session_sha = ?", "TGExp", list(sql_time(Sys.time() - 1), bearer_sha(expired)))

  # Ended: an app's ids are one kind, so the header's DELETE ends one.
  ended <- guest_result(s$app, "copy_project", list(project = "hmp50", title = "Ended"))$structuredContent$guest_id
  expect_identical(mcp_end_session(s$app, ended)$status, 204L)

  # Ids of other kinds: a browser's cookie (a guest's, and a signed-in
  # person's), an access token, a signed-in app's session id.
  guest_cookie <- session_from(handle_request(browser_post_init(list()), s$app))$auth_token
  ada_browser  <- add_test_session(s$DB, ada, db_query(s$DB, "SELECT project_id FROM projects WHERE public_key = 'hmp50'", "TGPid"))
  signed_sid   <- mcp_open_session(s$app, a$access_token)

  guests_before <- n_guests(s$DB)
  others <- list(
    made_up  = random_string(64), short = "x", long = strrep("a", 300), empty = "", spaces = "   ",
    number   = 12345L, list = list(a = 1), null = NULL,
    expired  = expired, ended = ended, guest_cookie = guest_cookie, ada_cookie = ada_browser$auth_token,
    access   = a$access_token, signed_session = signed_sid )

  answers <- vapply(names(others), FUN.VALUE = "", function (name) {
    args <- list(project = "hmp50", page = "ordination", request = json_empty())
    args["guest_id"] <- list(others[[name]])
    resp <- handle_request(mcp_as(NULL, "tools/call", list(name = "keep_result", arguments = args)), s$app)
    expect_identical(resp$status, 200L, info = name)
    result <- response_json(resp)$result
    expect_null(result$structuredContent, info = name)
    refusal_text(result)
  })
  expect_length(unique(answers), 1L)
  expect_match(answers[[1]], "^Unknown guest_id: .*Call the tool again without guest_id")
  expect_match(answers[[1]], "cannot be reached any more")

  # Nothing was made, and nothing of Ada's was reached.
  expect_identical(n_guests(s$DB), guests_before)
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM sessions WHERE for_tools = 1 AND user_id = ?", "TGAda", list(ada)), 0L)

  # Reading tools are refused the same way.
  expect_identical(refusal_text(guest_result(s$app, "list_projects", guest_id = random_string(64))), answers[[1]])
  expect_identical(refusal_text(guest_result(s$app, "list_projects", guest_id = signed_sid)), answers[[1]])

  # Called again without it, as told: a new guest, with a new id.
  again <- guest_result(s$app, "keep_result", list(project = "hmp50", page = "ordination", request = json_empty()))
  expect_false(isTRUE(again$isError))
  expect_false(again$structuredContent$guest_id %in% c(live, expired, ended))

  # The live one still works; the cleanup forgets the expired one.
  expect_false(isTRUE(guest_result(s$app, "list_report", list(project = "hmp50"), guest_id = live)$isError))
  cleanup_run(s$DB, s$REQ$CONFIG)
  expect_identical(nrow(id_row(s$DB, expired)), 0L)
})


test_that("one guest cannot reach another's copies, Report items, uploads or projects, by any carrier", {

  s   <- local_guests()
  one <- guest_result(s$app, "keep_result", list(project = "hmp50", page = "ordination", request = json_empty(), caption = "One's"))
  g1  <- one$structuredContent$guest_id
  item <- one$structuredContent$item$item_id
  saved  <- guest_result(s$app, "save_project_as", list(project = "gems", title = "One's project"), guest_id = g1)$structuredContent$project
  ticket <- guest_result(s$app, "upload_project", list(title = "One's upload"), guest_id = g1)$structuredContent

  # Another guest of the same revision, and one of a 2025 revision.
  g2  <- guest_result(s$app, "keep_result", list(project = "hmp50", page = "alpha", request = alpha_request))$structuredContent$guest_id
  sid <- mcp_open_session(s$app)
  session_result(s$app, sid, "keep_result", list(project = "hmp50", page = "alpha", request = alpha_request))

  for (who in list(list(guest_id = g2), list(session = sid))) {
    call <- function (name, args) {
      if (!is.null(who$guest_id)) guest_result(s$app, name, args, guest_id = who$guest_id)
      else session_result(s$app, who$session, name, args)
    }
    captions <- vapply(call("list_report", list(project = "hmp50"))$structuredContent$items, `[[`, "", "caption")
    expect_false("One's" %in% captions)
    expect_true(isTRUE(call("remove_result", list(project = "hmp50", item_id = item))$isError))
    expect_false(saved %in% keys_of(call("list_projects", json_empty())))
    expect_identical(refusal_text(call("describe_project", list(project = saved))), refusal_text(call("describe_project", list(project = "abcdefghijkl"))))
    expect_true(isTRUE(call("save_project_as", list(project = saved, title = "Taken"))$isError))
    expect_match(refusal_text(call("upload_status", list(upload = ticket$upload))), "no upload with that number")
  }

  # One's item and project are untouched.
  expect_identical(vapply(guest_result(s$app, "list_report", list(project = "hmp50"), guest_id = g1)$structuredContent$items, `[[`, "", "caption"), "One's")
  expect_identical(owner_of(s$DB, saved), id_row(s$DB, g1)$user_id)
})


# More than one carrier -----------------------------------------------------------

test_that("carriers that come together: the session decides on 2025 revisions, the argument on 2026-07-28, and the cookie never counts", {

  s <- local_guests()

  # A 2025 app's session, with a guest.
  s1 <- mcp_open_session(s$app)
  session_result(s$app, s1, "keep_result", list(project = "hmp50", page = "ordination", request = json_empty(), caption = "Session's"))
  guest1 <- id_row(s$DB, s1)$user_id
  # A 2026 app's guest.
  g2 <- guest_result(s$app, "keep_result", list(project = "hmp50", page = "alpha", request = alpha_request, caption = "Argument's"))$structuredContent$guest_id
  guest2 <- id_row(s$DB, g2)$user_id
  captions <- function (result) vapply(result$structuredContent$items, `[[`, "", "caption")

  # 2025: the session's own id as the argument too is the same guest, and
  # results carry no guest id (the header carries it).
  same <- session_result(s$app, s1, "list_report", list(project = "hmp50", guest_id = s1))
  expect_identical(captions(same), "Session's")
  expect_null(same$structuredContent$guest_id)

  # 2025: an argument naming another guest, or nobody, is refused as an
  # unknown id is, and reaches neither.
  unknown <- refusal_text(guest_result(s$app, "list_report", list(project = "hmp50"), guest_id = random_string(64)))
  for (other in list(g2, random_string(64))) {
    out <- session_result(s$app, s1, "list_report", list(project = "hmp50", guest_id = other))
    expect_identical(refusal_text(out), unknown)
  }

  # 2026: the argument decides and a session header is ignored, whoever's
  # it is.
  req <- mcp_as(NULL, "tools/call", list(name = "list_report", arguments = list(project = "hmp50", guest_id = g2)))
  req$HEADERS[["mcp-session-id"]] <- s1
  out <- response_json(handle_request(req, s$app))$result
  expect_identical(captions(out), "Argument's")

  # An app's id works in either app carrier: a 2025 session id sent as the
  # argument, and a 2026 guest id sent as the session header.
  expect_identical(captions(guest_result(s$app, "list_report", list(project = "hmp50"), guest_id = s1)), "Session's")
  expect_identical(captions(session_result(s$app, g2, "list_report", list(project = "hmp50"))), "Argument's")

  # The browser's cookie is another kind of secret: not taken as an app's
  # id (above, and here as a header), and an app's id is not taken as a
  # cookie: the browser is a new guest of its own.
  init   <- handle_request(browser_post_init(list(auth_token = g2)), s$app)
  expect_identical(init$status, 200L)
  cookie <- session_from(init)$auth_token
  expect_false(identical(cookie, g2))
  browser_user <- auth_token_find(s$DB, cookie)$user_id
  expect_false(browser_user %in% c(guest1, guest2))
  expect_identical(rpc(s$app, "tools/list", session = cookie)$status, 404L)

  # A token with a guest's id: the token decides; see the sign-in tests.
  expect_identical(n_guests(s$DB), 3L)
})


# Signing in ----------------------------------------------------------------------

test_that("a token with a guest_id brings the guest's work to the account, once; the old id opens nothing after", {

  s   <- local_guests()
  ada <- add_test_user(s$DB, "Ada Lovelace")
  a   <- add_test_grant(s$DB, ada)

  # Ada has a working copy of hmp50 of her own, with a kept result.
  call_as(s$app, a$access_token, "keep_result", list(project = "hmp50", page = "ordination", request = json_empty(), caption = "Ada's old"))

  # As a guest: unsaved changes on hmp50, a saved project, an upload.
  gid   <- guest_result(s$app, "keep_result", list(project = "hmp50", page = "alpha", request = alpha_request, caption = "From the guest"))$structuredContent$guest_id
  saved <- guest_result(s$app, "save_project_as", list(project = "gems", title = "Guest work"), guest_id = gid)$structuredContent$project
  guest_result(s$app, "keep_result", list(project = saved, page = "ordination", request = json_empty()), guest_id = gid)
  up    <- guest_result(s$app, "upload_project", list(content = small_table(), filename = "small.tsv"), guest_id = gid)$structuredContent$project

  # The first call with both: the work is Ada's, and the result says what
  # came over, what gave way, and to stop sending the id.
  first <- guest_result(s$app, "list_report", list(project = "hmp50"), guest_id = gid, token = a$access_token)
  expect_false(isTRUE(first$isError))
  expect_null(first$structuredContent$guest_id)
  expect_identical(vapply(first$structuredContent$items, `[[`, "", "caption"), "From the guest")
  told <- first$structuredContent$signed_in
  expect_match(told$note, "signed in, as Ada Lovelace")
  expect_match(told$note, "the guest's copy is the one kept, and the account's own was dropped")
  expect_match(told$note, "Leave guest_id out of later calls")
  expect_setequal(vapply(told$projects, `[[`, "", "project"), c(saved, up))
  expect_setequal(vapply(told$working_copies, `[[`, "", "project"), c("hmp50", saved))
  expect_identical(vapply(told$replaced, `[[`, "", "project"), "hmp50")
  expect_identical(unlist(told$replaced[[1]]$unsaved), "report")
  expect_identical(n_guests(s$DB), 0L)
  expect_identical(owner_of(s$DB, saved), ada)
  expect_identical(owner_of(s$DB, up), ada)

  # Told once. Sending the old id with the token after is set aside, with
  # a word to stop; so is one that names nothing.
  later <- guest_result(s$app, "list_report", list(project = "hmp50"), guest_id = gid, token = a$access_token)
  expect_null(later$structuredContent$signed_in)
  expect_match(later$structuredContent$guest_id_note, "leave guest_id out of later calls")
  made_up <- guest_result(s$app, "list_projects", guest_id = random_string(64), token = a$access_token)
  expect_false(isTRUE(made_up$isError))
  expect_true(all(c(saved, up) %in% keys_of(made_up)))

  # The old id alone opens nothing: it is refused as an unknown one is.
  unknown <- refusal_text(guest_result(s$app, "list_projects", guest_id = random_string(64)))
  expect_identical(refusal_text(guest_result(s$app, "list_projects", guest_id = gid)), unknown)
  expect_identical(refusal_text(guest_result(s$app, "describe_project", list(project = saved), guest_id = gid)), unknown)
  # Nor as a session header.
  expect_identical(rpc(s$app, "tools/list", session = gid)$status, 401L)
})


test_that("the sign-in request of a guest named by guest_id carries the code that moves its work", {

  s      <- local_guests()
  mock   <- local_mock_web()
  client <- local_mock_app(mock)

  gid   <- guest_result(s$app, "keep_result", list(project = "hmp50", page = "alpha", request = alpha_request, caption = "From the guest"))$structuredContent$guest_id
  saved <- guest_result(s$app, "save_project_as", list(project = "gems", title = "Guest work"), guest_id = gid)$structuredContent$project

  # Without the id, sign_in has nothing to bring; with it, the code.
  plain <- guest_call(s$app, "sign_in")
  expect_identical(plain$status, 401L)
  expect_no_match(plain$headers[["WWW-Authenticate"]], "guest:")
  asked <- guest_call(s$app, "sign_in", guest_id = gid)
  expect_identical(asked$status, 401L)
  link  <- link_scope(asked)

  out <- connect_app(s$app, mock, client, scope = paste("read", link))
  expect_identical(out$token$status, 200L)
  expect_match(out$page$body, "has worked on ATIMA without signing in")
  ada <- db_query(s$DB, "SELECT user_id FROM users WHERE full_name = 'Ada Lovelace'", "TGAda1")
  expect_identical(owner_of(s$DB, saved), ada)
  expect_identical(n_guests(s$DB), 0L)

  # The app's first call with its token says what came over.
  first <- call_as(s$app, out$tokens$access_token, "list_report", list(project = "hmp50"))
  expect_identical(vapply(first$structuredContent$items, `[[`, "", "caption"), "From the guest")
  expect_identical(vapply(first$structuredContent$signed_in$projects, `[[`, "", "project"), saved)

  # The old id opens nothing.
  expect_true(isTRUE(guest_result(s$app, "list_projects", guest_id = gid)$isError))
})


# The guest cap -------------------------------------------------------------------

test_that("the guests one address may start count browsers, sessions and guest ids together", {

  s <- local_guests()
  s$REQ$CONFIG$guests_per_hour <- 3L
  s$app <- test_app(s$REQ)

  expect_identical(handle_request(browser_post_init(list()), s$app)$status, 200L)
  sid <- mcp_open_session(s$app)
  session_result(s$app, sid, "save_project_as", list(project = "hmp50", title = "Mine"))
  gid <- guest_result(s$app, "save_project_as", list(project = "hmp50", title = "Mine"))$structuredContent$guest_id
  expect_identical(n_guests(s$DB), 3L)

  # The fourth is refused, in each carrier, and no id is given.
  out <- guest_result(s$app, "save_project_as", list(project = "hmp50", title = "Mine"))
  expect_match(refusal_text(out), "without signing in")
  expect_no_match(refusal_text(out), "guest_id")
  expect_identical(handle_request(browser_post_init(list()), s$app)$status, 429L)
  expect_identical(n_guests(s$DB), 3L)
  expect_identical(n_ids(s$DB), 2L)

  # A guest that exists goes on working.
  expect_false(isTRUE(guest_result(s$app, "keep_result", list(project = "hmp50", page = "ordination", request = json_empty()), guest_id = gid)$isError))
})
