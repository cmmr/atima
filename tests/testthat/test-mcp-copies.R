# Working copies for AI apps, and callers who have not signed in
# (R/mcp-copies.R): an app gets what its person gets in a browser tab, at
# the same access level, and nothing of anyone else's.


expect_tool_refusal <- function (result, pattern = NULL) {
  expect_true(result$isError)
  if (!is.null(pattern)) expect_match(result$content[[1]]$text, pattern)
  invisible(result$content[[1]]$text)
}

alpha_request <- list(steps = list(test = list(groups = "Body Site")))

project_id_of <- function (DB, key) {
  db_query(DB, "SELECT project_id FROM projects WHERE access_key = ? OR public_key = ?", "TCPid", list(key, key))
}

tool_copies <- function (DB) {
  db_query(DB, "SELECT s.session_id, s.user_id, s.draft_id, d.project_id FROM sessions s JOIN drafts d USING (draft_id) WHERE s.for_tools = 1",
    "TCCop", simplify = FALSE)
}

n_copies <- function (DB) nrow(tool_copies(DB))

n_guests <- function (DB) db_query(DB, "SELECT COUNT(*) FROM users WHERE is_guest = 1", "TCGst")

# A server with accounts and the two example projects.
local_accounts <- function (env = parent.frame()) {
  testthat::skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")
  REQ <- local_test_req(env, auth = "accounts")
  test_seed(REQ$DB, REQ$CONFIG)
  list(REQ = REQ, DB = REQ$DB, app = test_app(REQ))
}

# A tool call from an app that has not signed in; returns the response.
anonymous_call <- function (app, name, arguments = json_empty()) {
  resp <- handle_request(mcp_as(NULL, "tools/call", list(name = name, arguments = arguments)), app)
  if (promises::is.promise(resp)) resp <- await(resp)$value
  resp
}


test_that("a caller's working copy is found again while it is used, and goes when it is not, or is dropped", {

  mcp <- local_mcp()
  me  <- local_owner(mcp$DB)
  hmp <- project_id_of(mcp$DB, "hmp50")

  # The instructions tell an app how its changes are kept.
  expect_match(mcp_instructions, "working_copy.*save_project.*save_project_as.*discard_changes")
  expect_match(mcp_instructions, "When a result contains `guest_id`, send that value unchanged as the `guest_id` argument of every later tool call.*sign_in")

  # Reading makes no copy, and says so.
  listed <- mcp$call("list_report", list(project = "hmp50"))$structuredContent
  expect_false(listed$working_copy$exists)
  expect_false(listed$working_copy$unsaved)
  expect_identical(n_copies(mcp$DB), 0L)

  # The first change makes one; later calls find the same one.
  kept <- mcp$call("keep_result", list(project = "hmp50", page = "ordination", request = json_empty()))$structuredContent
  copies <- tool_copies(mcp$DB)
  expect_identical(nrow(copies), 1L)
  expect_identical(copies$user_id, me)
  expect_identical(copies$project_id, hmp)

  status <- kept$working_copy
  expect_true(status$exists)
  expect_true(status$unsaved)
  expect_identical(unlist(status$parts), "report")
  # An example is not the local user's to change; Save as is theirs.
  expect_false(status$can_save)
  expect_true(status$can_save_as)
  expect_match(status$expires_utc, "^\\d{4}-\\d\\d-\\d\\dT\\d\\d:\\d\\d:\\d\\dZ$")
  expect_match(status$note, "save_project_as saves them")

  mcp$call("keep_result", list(project = "hmp50", page = "alpha", request = alpha_request))
  expect_identical(nrow(tool_copies(mcp$DB)), 1L)
  expect_length(mcp$call("list_report", list(project = "hmp50"))$structuredContent$items, 2L)

  # The state differs from the project's: that is a change too.
  set <- mcp$call("set_project_state", list(project = "hmp50", state = list(preparation = list(rank = "Genus"))))$structuredContent
  expect_setequal(unlist(set$working_copy$parts), c("state", "report"))
  expect_identical(db_query(mcp$DB, "SELECT state FROM projects WHERE project_id = ?", "TCSt", list(hmp)) == "{}", TRUE)

  # Not used for longer than a tab's draft is kept: gone, as a tab's draft
  # would be, even before the cleanup has run.
  ttl <- mcp$REQ$CONFIG$session_ttl
  db_query(mcp$DB, "UPDATE sessions SET heartbeat_utc = ? WHERE for_tools = 1", "TCOld", list(sql_time(Sys.time() - ttl - 60)))
  listed <- mcp$call("list_report", list(project = "hmp50"))$structuredContent
  expect_false(listed$working_copy$exists)
  expect_length(listed$items, 0L)
  expect_identical(n_copies(mcp$DB), 0L)
  expect_identical(db_query(mcp$DB, "SELECT COUNT(*) FROM drafts WHERE project_id = ?", "TCDr1", list(hmp)), 0L)

  # The cleanup removes a copy that has not been used, as it does a tab.
  mcp$call("keep_result", list(project = "hmp50", page = "ordination", request = json_empty()))
  expect_identical(nrow(tool_copies(mcp$DB)), 1L)
  cleanup_run(mcp$DB, mcp$REQ$CONFIG, now = Sys.time() + ttl + 60)
  expect_identical(n_copies(mcp$DB), 0L)
  expect_identical(db_query(mcp$DB, "SELECT COUNT(*) FROM drafts WHERE project_id = ?", "TCDr2", list(hmp)), 0L)
  expect_identical(db_query(mcp$DB, "SELECT COUNT(*) FROM report_items", "TCRi1"), 0L)

  # Dropped by the caller.
  mcp$call("keep_result", list(project = "hmp50", page = "ordination", request = json_empty()))
  dropped <- mcp$call("discard_changes", list(project = "hmp50"))$structuredContent
  expect_true(dropped$changed)
  expect_false(dropped$working_copy$exists)
  expect_identical(n_copies(mcp$DB), 0L)
  expect_identical(db_query(mcp$DB, "SELECT COUNT(*) FROM report_items", "TCRi2"), 0L)
  again <- mcp$call("discard_changes", list(project = "hmp50"))$structuredContent
  expect_false(again$changed)
  expect_match(again$note, "nothing to drop")
})


test_that("Save from an AI app and Save from a browser tab keep what the other saved", {

  mcp <- local_mcp()
  me  <- local_owner(mcp$DB)
  key <- mcp$call("copy_project", list(project = "hmp50", title = "Shared work"))$structuredContent$project
  id  <- project_id_of(mcp$DB, key)

  # A tab opened before the app saves.
  tab <- create_draft(mcp$DB, id)

  mcp$call("keep_result", list(project = key, page = "ordination", request = json_empty(), caption = "From the app"))
  mcp$call("save_project", list(project = key))

  # The tab keeps a result of its own and saves; what the app saved stays.
  db_insert(mcp$DB, "report_items", "TCTab", draft_id = tab, position = 1L, page = "alpha", settings_key = "tab-only", caption = "From the tab")
  report_merge(mcp$DB, tab, id)
  saved <- db_query(mcp$DB, "SELECT caption FROM report_items WHERE project_id = ? ORDER BY caption", "TCSv1", list(id))
  expect_identical(saved, c("From the app", "From the tab"))

  # The app's copy was not changed by the tab's save, and has nothing
  # unsaved. A further change and save from the app keeps the tab's too.
  listed <- mcp$call("list_report", list(project = key))$structuredContent
  expect_false(listed$working_copy$unsaved)
  mcp$call("keep_result", list(project = key, page = "alpha", request = alpha_request, caption = "Second from the app"))
  mcp$call("save_project", list(project = key))
  saved <- db_query(mcp$DB, "SELECT caption FROM report_items WHERE project_id = ? ORDER BY caption", "TCSv2", list(id))
  expect_identical(saved, c("From the app", "From the tab", "Second from the app"))

  # A result the app had and took out is taken out; the tab's stays. (The
  # ids are new after a save.)
  items <- mcp$call("list_report", list(project = key))$structuredContent$items
  first <- Filter(function (it) identical(it$caption, "From the app"), items)[[1]]
  expect_false(mcp$call("remove_result", list(project = key, item_id = first$item_id))$isError)
  mcp$call("save_project", list(project = key))
  saved <- db_query(mcp$DB, "SELECT caption FROM report_items WHERE project_id = ? ORDER BY caption", "TCSv3", list(id))
  expect_identical(saved, c("From the tab", "Second from the app"))
})


test_that("Save writes the project's file and state only if its copy changed them", {

  mcp <- local_mcp()
  key <- mcp$call("copy_project", list(project = "hmp50", title = "Shared work"))$structuredContent$project
  id  <- project_id_of(mcp$DB, key)
  row <- function () db_query(mcp$DB, "SELECT title, bf_id, state FROM projects WHERE project_id = ?", "TCRow", list(id), req1 = TRUE)

  # A tab opened before the app changes the state and the data.
  first   <- row()$bf_id
  tab     <- create_draft(mcp$DB, id)
  details <- list(n_samples = 50L, n_taxa = 1L, has_tree = 0L, meta_colnames = "[]")
  tab_save <- function (title = "Shared work") {
    draft <- db_query(mcp$DB, "SELECT bf_id, state FROM drafts WHERE draft_id = ?", "TCTab1", list(tab), req1 = TRUE)
    REQ <- mcp$REQ
    REQ$SESSION <- list(project_id = id, draft_id = tab, bf_id = draft$bf_id, state = draft$state)
    save_copy(REQ, title, "", details)
  }

  mcp$call("set_project_state", list(project = key, state = list(preparation = list(rank = "Genus"))))
  mcp$call("save_project", list(project = key))
  fields <- mcp$call("describe_project", list(project = key))$structuredContent$fields
  site   <- Filter(function (f) identical(f$name, "Body Site"), fields)[[1]]
  mcp$call("set_level_order", list(project = key, field = "Body Site", levels = rev(unlist(site$values))))
  after <- row()
  expect_identical(state_parse(after$state)$preparation$rank, "Genus")

  # The tab changed neither: its Save leaves both, and writes its title.
  tab_save("Renamed in the tab")
  expect_identical(row()$bf_id, after$bf_id)
  expect_identical(row()$state, after$state)
  expect_identical(row()$title, "Renamed in the tab")

  # Saved, the tab starts from the project's file and state.
  expect_identical(db_query(mcp$DB, "SELECT bf_id FROM drafts WHERE draft_id = ?", "TCTab4", list(tab)), after$bf_id)

  # A state the tab did change is written.
  db_update(mcp$DB, "drafts", tab, "TCTab2", state = state_json(list(preparation = list(rank = "Phylum"))))
  tab_save()
  expect_identical(state_parse(row()$state)$preparation$rank, "Phylum")
  expect_identical(row()$bf_id, after$bf_id)

  # A draft from before drafts remembered what they started from writes
  # both, as Save always did.
  db_update(mcp$DB, "drafts", tab, "TCTab3", copied = "{}", bf_id = first)
  tab_save()
  expect_identical(row()$bf_id, first)
})


test_that("a working copy takes the project's data again when an editor changes it", {

  mcp <- local_mcp()
  key <- mcp$call("copy_project", list(project = "hmp50", title = "Changing"))$structuredContent$project
  id  <- project_id_of(mcp$DB, key)

  mcp$call("keep_result", list(project = key, page = "ordination", request = json_empty()))
  mcp$call("set_project_state", list(project = key, state = list(preparation = list(rank = "Genus"))))

  fields <- mcp$call("describe_project", list(project = key))$structuredContent$fields
  site   <- Filter(function (f) identical(f$name, "Body Site"), fields)[[1]]
  levels <- rev(unlist(site$values))
  expect_false(mcp$call("set_level_order", list(project = key, field = "Body Site", levels = levels))$isError)

  listed <- mcp$call("list_report", list(project = key))$structuredContent
  expect_match(listed$working_copy$note, "data was changed since your working copy was made")
  # It kept its results, and took the project's state.
  expect_length(listed$items, 1L)
  expect_identical(unlist(listed$working_copy$parts), "report")
  draft <- tool_copies(mcp$DB)$draft_id
  expect_identical(
    db_query(mcp$DB, "SELECT bf_id FROM drafts WHERE draft_id = ?", "TCBf1", list(draft)),
    db_query(mcp$DB, "SELECT bf_id FROM projects WHERE project_id = ?", "TCBf2", list(id)) )

  # Said once.
  expect_no_match(mcp$call("list_report", list(project = key))$structuredContent$working_copy$note, "data was changed")
})


test_that("an app that has not signed in is its session's guest: public projects, its own copies, and what it saves", {

  s    <- local_accounts()
  sid1 <- mcp_open_session(s$app)
  call <- function (name, arguments = json_empty(), session = sid1) session_call(s$app, session, name, arguments)
  res  <- function (...) response_json(call(...))$result

  # Offered what a browser guest has, with nothing to send but the session.
  tools <- response_json(handle_request(mcp_legacy_as("tools/list", session = sid1), s$app))$result$tools
  names <- vapply(tools, `[[`, "", "name")
  expect_true(all(c("list_projects", "run_page", "keep_result", "save_project", "save_project_as", "discard_changes",
                    "upload_project", "upload_status", "copy_project", "sign_in") %in% names))
  expect_false(any(c("edit_project", "set_level_order", "share_project", "delete_project") %in% names))
  for (t in tools) expect_false("guest_key" %in% names(t$inputSchema$properties), info = t$name)

  # Every tool that reads answers someone who has not signed in.
  reading <- list(
    list_projects     = json_empty(),
    describe_project  = list(project = "hmp50"),
    list_pages        = list(project = "hmp50"),
    describe_page     = list(project = "hmp50", page = "ordination"),
    download_page     = list(project = "hmp50", page = "alpha", request = alpha_request, what = "code"),
    list_workflows    = list(project = "hmp50"),
    describe_workflow = list(project = "hmp50", workflow = "compare-groups", answers = list(group = "Body Site")),
    list_report       = list(project = "hmp50"),
    export            = list(project = "hmp50", what = "metadata") )
  for (name in names(reading)) {
    resp <- call(name, reading[[name]])
    expect_identical(resp$status, 200L, info = name)
    expect_false(isTRUE(response_json(resp)$result$isError), info = name)
  }
  expect_tool_refusal(res("download_report", list(project = "hmp50", format = "html")), "no results yet")
  projects <- res("list_projects")$structuredContent$projects
  expect_setequal(vapply(projects, `[[`, "", "project"), c("hmp50", "gems"))

  # Reading and running makes nobody and keeps nothing. The result says
  # plainly how long a guest's work lasts, and how to keep it.
  ran <- res("run_page", list(project = "hmp50", page = "alpha", request = alpha_request))
  expect_false(isTRUE(ran$isError))
  expect_false(ran$structuredContent$working_copy$exists)
  note <- ran$structuredContent$working_copy$guest_note
  expect_match(note, "guest of this MCP session")
  expect_match(note, "when it ends .* they are deleted, and nobody can reach them again")
  expect_match(note, "save_project_as keeps them")
  expect_match(note, "call sign_in")
  expect_identical(n_guests(s$DB), 0L)
  expect_identical(n_copies(s$DB), 0L)
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM page_visits", "TCVis"), 0L)

  # The first change makes the session's guest.
  kept <- res("keep_result", list(project = "hmp50", page = "ordination", request = json_empty()))$structuredContent
  expect_true(kept$working_copy$exists)
  expect_identical(n_guests(s$DB), 1L)
  guest1 <- tool_copies(s$DB)$user_id
  expect_identical(db_query(s$DB, "SELECT user_id FROM mcp_sessions WHERE session_sha = ?", "TCSes", list(bearer_sha(sid1))), guest1)

  # The session finds the same guest and copy again.
  expect_length(res("list_report", list(project = "hmp50"))$structuredContent$items, 1L)
  expect_identical(n_guests(s$DB), 1L)

  # Another session is another guest, with its own copy, and cannot reach
  # the first one's.
  sid2  <- mcp_open_session(s$app)
  other <- res("keep_result", list(project = "hmp50", page = "alpha", request = alpha_request), session = sid2)$structuredContent
  expect_identical(n_guests(s$DB), 2L)
  theirs <- res("list_report", list(project = "hmp50"), session = sid2)$structuredContent
  expect_identical(vapply(theirs$items, `[[`, "", "page"), "alpha")
  expect_tool_refusal(res("remove_result", list(project = "hmp50", item_id = kept$item$item_id), session = sid2), "not in the report")
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM report_items", "TCRi3"), 2L)

  # Tools that need someone signed in are answered with the sign-in request.
  for (name in c("set_level_order", "share_project", "sign_in")) {
    resp <- call(name, list(project = "hmp50"))
    expect_identical(resp$status, 401L, info = name)
    expect_match(resp$headers[["WWW-Authenticate"]], "resource_metadata=", info = name)
  }

  # Save into a public example: not a guest's to change.
  expect_tool_refusal(res("save_project", list(project = "hmp50")))
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM report_items WHERE project_id IS NOT NULL", "TCRi4"), 0L)

  # Save as: a private project of the guest's, which only their session
  # reaches.
  as <- res("save_project_as", list(project = "hmp50", title = "Guest work"))
  expect_false(isTRUE(as$isError))
  new <- as$structuredContent$project
  expect_identical(db_query(s$DB, "SELECT user_id FROM permissions WHERE project_id = ?", "TCPerm", list(project_id_of(s$DB, new))), guest1)
  expect_true(new %in% vapply(res("list_projects")$structuredContent$projects, `[[`, "", "project"))
  expect_true(as$structuredContent$working_copy$can_save)

  # To another session it is no different from a project that does not
  # exist.
  private <- expect_tool_refusal(res("describe_project", list(project = new), session = sid2))
  missing <- expect_tool_refusal(res("describe_project", list(project = "abcdefghijkl"), session = sid2))
  expect_identical(private, missing)
  expect_false(new %in% vapply(res("list_projects", session = sid2)$structuredContent$projects, `[[`, "", "project"))

  # The guest can Save into a project of their own.
  res("keep_result", list(project = new, page = "alpha", request = alpha_request))
  expect_false(isTRUE(res("save_project", list(project = new))$isError))
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM report_items WHERE project_id = ?", "TCRi5", list(project_id_of(s$DB, new))), 2L)

  # The guest is kept after their copy goes, with what they saved, for as
  # long as the session is.
  cleanup_run(s$DB, s$REQ$CONFIG, now = Sys.time() + s$REQ$CONFIG$session_ttl + 60)
  expect_identical(n_guests(s$DB), 2L)
  expect_false(isTRUE(res("describe_project", list(project = new))$isError))
})


test_that("a private project and a key that is no project get the same answer, to a guest and to a session without one", {

  s   <- local_accounts()
  ada <- add_test_user(s$DB, "Ada Lovelace")
  app <- add_test_grant(s$DB, ada)
  key <- call_as(s$app, app$access_token, "copy_project", list(project = "hmp50", title = "Ada's own"))$structuredContent$project
  sid <- mcp_open_session(s$app)
  res <- function (name, arguments) response_json(session_call(s$app, sid, name, arguments))$result

  private <- expect_tool_refusal(res("describe_project", list(project = key)), "call sign_in")
  unknown <- expect_tool_refusal(res("describe_project", list(project = "abcdefghijkl")))
  expect_identical(private, unknown)

  # Nor through any tool that makes a copy, or copies a project.
  expect_tool_refusal(res("keep_result", list(project = key, page = "ordination", request = json_empty())), "call sign_in")
  expect_tool_refusal(res("copy_project", list(project = key, title = "Mine now")), "call sign_in")
  expect_identical(n_copies(s$DB), 0L)
  # The guest a failed call made is undone with it.
  expect_identical(n_guests(s$DB), 0L)

  # Nor once the session has a guest.
  res("keep_result", list(project = "hmp50", page = "ordination", request = json_empty()))
  expect_identical(n_guests(s$DB), 1L)
  expect_identical(expect_tool_refusal(res("describe_project", list(project = key))), expect_tool_refusal(res("describe_project", list(project = "abcdefghijkl"))))

  # A guest's jobs count against them, or before they are one, their address.
  REQ <- list(CLIENT = list(ip_address = "192.0.2.7"))
  expect_identical(tool_job_user(REQ, list(anonymous = TRUE)), "address:192.0.2.7")
  expect_identical(tool_job_user(REQ, list(anonymous = TRUE, user_id = 12L)), 12L)
})


test_that("one person's working copy is theirs alone; a viewer works on a copy and saves only as their own", {

  s   <- local_accounts()
  ada <- add_test_user(s$DB, "Ada Lovelace")
  bob <- add_test_user(s$DB, "Bob Babbage")
  a   <- add_test_grant(s$DB, ada)
  b   <- add_test_grant(s$DB, bob)

  # Two people on the same public project.
  kept <- call_as(s$app, a$access_token, "keep_result", list(project = "hmp50", page = "ordination", request = json_empty()))$structuredContent
  bobs <- call_as(s$app, b$access_token, "list_report", list(project = "hmp50"))$structuredContent
  expect_length(bobs$items, 0L)
  expect_false(bobs$working_copy$exists)
  expect_tool_refusal(call_as(s$app, b$access_token, "remove_result", list(project = "hmp50", item_id = kept$item$item_id)), "not in the report")
  expect_tool_refusal(call_as(s$app, b$access_token, "order_results", list(project = "hmp50", item_ids = list(kept$item$item_id))))
  expect_false(call_as(s$app, b$access_token, "discard_changes", list(project = "hmp50"))$structuredContent$changed)
  expect_length(call_as(s$app, a$access_token, "list_report", list(project = "hmp50"))$structuredContent$items, 1L)

  # Ada's project, with a saved result, shared with Bob to view.
  key <- call_as(s$app, a$access_token, "copy_project", list(project = "hmp50", title = "Ada's study"))$structuredContent$project
  id  <- project_id_of(s$DB, key)
  call_as(s$app, a$access_token, "run_page", list(project = key, page = "alpha", request = alpha_request))
  call_as(s$app, a$access_token, "keep_result", list(project = key, page = "alpha", request = alpha_request))
  expect_false(isTRUE(call_as(s$app, a$access_token, "save_project", list(project = key))$isError))
  db_insert(s$DB, "permissions", "TCShr", user_id = bob, project_id = id, is_editor = 0L, grantor_user_id = ada)

  # Ada, the editor, is told who ran and kept results; Bob, a viewer, not.
  adas <- call_as(s$app, a$access_token, "list_report", list(project = key))$structuredContent
  expect_identical(adas$items[[1]]$who, "Ada Lovelace")
  bobs <- call_as(s$app, b$access_token, "list_report", list(project = key))$structuredContent
  expect_length(bobs$items, 1L)
  expect_null(bobs$items[[1]]$who)
  expect_true(all(vapply(bobs$visits, function (v) is.null(v$who), TRUE)))

  # Bob works on a copy of his own, and cannot save it into Ada's project
  # or change its data.
  kept <- call_as(s$app, b$access_token, "keep_result", list(project = key, page = "ordination", request = json_empty()))
  expect_false(isTRUE(kept$isError))
  expect_false(kept$structuredContent$working_copy$can_save)
  expect_true(kept$structuredContent$working_copy$can_save_as)
  expect_tool_refusal(call_as(s$app, b$access_token, "save_project", list(project = key)), "permission")
  expect_tool_refusal(call_as(s$app, b$access_token, "set_level_order", list(project = key, field = "Body Site", levels = list("Stool"))), "permission")
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM report_items WHERE project_id = ?", "TCRi6", list(id)), 1L)

  # Ada does not see Bob's copy.
  expect_length(call_as(s$app, a$access_token, "list_report", list(project = key))$structuredContent$items, 1L)

  # Save as gives Bob a project of his own, with his copy's results, and
  # without Ada's name.
  as <- call_as(s$app, b$access_token, "save_project_as", list(project = key, title = "Bob's look"))$structuredContent
  new_id <- project_id_of(s$DB, as$project)
  expect_identical(db_query(s$DB, "SELECT user_id FROM permissions WHERE project_id = ? AND is_editor = 1", "TCOwn", list(new_id)), bob)
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM report_items WHERE project_id = ?", "TCRi7", list(new_id)), 2L)
  expect_false("Ada Lovelace" %in% db_query(s$DB, "SELECT who FROM report_items WHERE project_id = ?", "TCWho", list(new_id)))
  expect_identical(db_query(s$DB, "SELECT COUNT(*) FROM report_items WHERE project_id = ?", "TCRi8", list(id)), 1L)
})
