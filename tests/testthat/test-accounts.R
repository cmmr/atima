# Accounts: registering, signing in, changing details, and new passwords.
# (Signing in with an account of an older atima: test-legacy.R.)


# A database with one public project to land on, its app, and what it sends.
local_accounts_app <- function (env = parent.frame()) {
  local_fake_biom(env)
  REQ <- local_test_req(env)
  add_test_project(REQ$DB, is_public = TRUE)
  list(REQ = REQ, DB = REQ$DB, app = test_app(REQ), box = local_mailbox(env))
}

users <- function (DB) db_query(DB, "SELECT * FROM users WHERE is_guest = 0 ORDER BY user_id", "TU", simplify = FALSE)

count <- function (DB, table) db_query(DB, sprintf("SELECT COUNT(*) FROM %s", table), "TC")

error_of <- function (resp) response_json(resp)$error

ada <- list(email = "Ada@Example.org ", full_name = "Lovelace, Ada", affiliation = " Analytical  Engines ", password = test_password)


# Registering -------------------------------------------------------------------

test_that("someone registers, confirms their address, and is signed in with their guest's work", {

  s       <- local_accounts_app()
  log     <- local_log()
  browser <- test_browser(s$app)
  guest   <- browser$data$CONF$user_id
  mine    <- add_test_project(s$DB, guest, "Uploaded as a guest")$project_id
  before  <- browser$session$auth_token

  resp <- browser$post("/api/account/register", ada)
  expect_identical(resp$status, 200L)
  expect_identical(response_json(resp), list(sent = TRUE))

  # Nobody exists yet: the details wait for the link to be opened.
  expect_identical(nrow(users(s$DB)), 0L)
  expect_identical(browser$sign_in("ada@example.org")$status, 400L)

  mail <- s$box$last()
  expect_identical(mail$to, "ada@example.org")
  link <- s$box$link()
  expect_identical(link$page, "verify")
  # What was typed is not in it: anybody can have it sent to anybody.
  expect_no_match(mail$text, "Lovelace|Analytical")

  # The database has the token only as a hash, and the password too.
  row <- db_query(s$DB, "SELECT * FROM account_tokens", "T1")
  expect_false(identical(row$token_sha, link$token))
  expect_match(row$password, "^\\$2[aby]\\$")

  # The page of the link is told what it is for. Looking does not use it up.
  expect_identical(response_json(browser$post("/api/account/link", list(token = link$token))), list(purpose = "register", email = "ada@example.org"))

  # The link alone is not enough: whoever registered knows the password.
  wrong <- browser$post("/api/account/verify", list(token = link$token, password = "something else"))
  expect_identical(wrong$status, 400L)
  expect_identical(error_of(wrong)$code, "wrong_credentials")
  expect_identical(nrow(users(s$DB)), 0L)

  resp <- browser$post("/api/account/verify", list(token = link$token, password = test_password))
  expect_identical(resp$status, 200L)
  expect_identical(response_json(resp), list(signed_in = TRUE, created = TRUE, importing = 0L))
  expect_match(set_cookies(resp)$auth_token, "^auth_token=[A-Za-z0-9]{64}; Max-Age=2592000; Path=/; SameSite=Lax; HttpOnly$")
  expect_false(identical(browser$session$auth_token, before))

  all <- users(s$DB)
  expect_identical(nrow(all), 1L)
  expect_identical(all$email, "ada@example.org")
  expect_identical(all$full_name, "Ada Lovelace")
  expect_identical(all$affiliation, "Analytical Engines")
  expect_false(all$is_admin)

  conf <- browser$conf()
  expect_false(conf$is_guest)
  expect_identical(conf$full_name, "Ada Lovelace")
  expect_identical(project_access(s$DB, mine, conf$user_id), "editor")

  # A link works once.
  expect_identical(error_of(browser$post("/api/account/verify", list(token = link$token, password = test_password)))$code, "link_expired")
  expect_identical(count(s$DB, "account_tokens"), 0L)

  # The password works from another browser.
  expect_identical(test_browser(s$app)$sign_in("ADA@example.org")$status, 200L)

  # Nothing that is secret, or that says who it is, is in the log.
  text <- paste(readLines(getOption("atima.log")), collapse = "\n")
  for (word in c(test_password, link$token, "ada@example.org", "Lovelace"))
    expect_no_match(text, word, fixed = TRUE)
  expect_true(all(c("account_created", "sign_in") %in% vapply(log(), function (e) e$event, "")))
})


test_that("registering an address that has an account looks the same, and changes nothing", {

  s <- local_accounts_app()
  add_test_account(s$DB, "Ada Lovelace", "ada@example.org")
  before  <- users(s$DB)
  browser <- test_browser(s$app)

  resp <- browser$post("/api/account/register", utils::modifyList(ada, list(password = "another password")))
  expect_identical(response_json(resp), list(sent = TRUE))
  expect_match(s$box$last()$subject, "already have")
  expect_identical(s$box$link()$page, "reset")
  expect_identical(users(s$DB), before)
  expect_identical(browser$sign_in("ada@example.org", "another password")$status, 400L)
})


test_that("what is typed to register is checked, in words for the person", {

  s       <- local_accounts_app()
  browser <- test_browser(s$app)
  with    <- function (...) error_of(browser$post("/api/account/register", utils::modifyList(ada, list(...))))$message

  for (email in c("", "ada", "ada@", "@example.org", "ada@example", "a b@example.org", "ada@example.org\r\nBcc: x@evil.test", "ada@example.org,x@evil.test", "ada@exa_mple.org"))
    expect_match(with(email = email), "valid email address", info = email)

  expect_match(with(full_name = " "), "full name")
  expect_match(with(full_name = "[E]"), "full name")
  expect_match(with(full_name = "Guest 12"), "cannot start")
  expect_match(with(affiliation = ""), "institution")

  expect_match(with(password = "short 1"), "at least 8 characters")
  for (password in c("password1", "Password1", "aaaaaaaaaaaa", "ada@example.org", "12345678"))
    expect_match(with(password = password), "too easy", info = password)

  expect_length(s$box$messages(), 0)
  expect_identical(count(s$DB, "account_tokens"), 0L)

  for (email in c("ada@example.org", "a.b+c_d-e@mail.bcm.example.edu", "o'brien@example.org"))
    expect_true(email_valid(email), info = email)
})


test_that("registering twice leaves one link that works, with the later details", {

  s       <- local_accounts_app()
  browser <- test_browser(s$app)

  browser$post("/api/account/register", ada)
  first <- s$box$link()
  browser$post("/api/account/register", utils::modifyList(ada, list(full_name = "Ada King", password = "a second password")))
  second <- s$box$link()

  expect_identical(error_of(browser$post("/api/account/link", list(token = first$token)))$code, "link_expired")
  expect_identical(browser$post("/api/account/verify", list(token = second$token, password = "a second password"))$status, 200L)
  expect_identical(users(s$DB)$full_name, "Ada King")
})


test_that("links expire, and are cleaned up", {

  s       <- local_accounts_app()
  browser <- test_browser(s$app)
  browser$post("/api/account/register", ada)
  link <- s$box$link()

  DBI::dbExecute(s$DB, "UPDATE account_tokens SET expires_utc = datetime('now', '-1 second')")
  expect_identical(error_of(browser$post("/api/account/verify", list(token = link$token, password = test_password)))$code, "link_expired")

  cleanup_run(s$DB, s$REQ$CONFIG)
  expect_identical(count(s$DB, "account_tokens"), 0L)

  # Nor does anything that is no token.
  for (token in c("x", strrep("a", 64), "' OR 1=1"))
    expect_identical(error_of(browser$post("/api/account/link", list(token = token)))$code, "link_expired", info = token)
})


# Signing in --------------------------------------------------------------------

test_that("a wrong password, an unknown address and an account without a password are answered alike", {

  s <- local_accounts_app()
  add_test_account(s$DB, "Ada Lovelace", "ada@example.org")
  # Made by signing in through a provider, before atima had passwords.
  db_update(s$DB, "users", add_test_user(s$DB, "Grace Hopper"), "T1", email = "grace@example.org", password = "!")

  browser <- test_browser(s$app)
  said <- vapply(c("ada@example.org", "nobody@example.org", "grace@example.org"), FUN.VALUE = "", function (email) {
    resp <- browser$sign_in(email, "a guess")
    expect_identical(resp$status, 400L)
    expect_null(set_cookies(resp)$auth_token)
    error_of(resp)$message
  })
  expect_length(unique(said), 1)

  # The mark of "no password yet" is not a password.
  expect_identical(browser$sign_in("grace@example.org", "!")$status, 400L)
  expect_true(browser$conf()$is_guest)
})


test_that("guessing is limited, per account and address, and over all", {

  s <- local_accounts_app()
  add_test_account(s$DB, "Ada Lovelace", "ada@example.org")
  browser <- test_browser(s$app)

  for (i in 1:5) expect_identical(browser$sign_in("ada@example.org", "a guess")$status, 400L)

  # Now even the right one waits, and an unknown address is treated the same.
  resp <- browser$sign_in("ada@example.org")
  expect_identical(resp$status, 429L)
  expect_match(error_of(resp)$message, "wait 1[45] minutes")
  for (i in 1:5) browser$sign_in("nobody@example.org", "a guess")
  expect_identical(browser$sign_in("nobody@example.org", "a guess")$status, 429L)

  # From another address she can still sign in: guessing does not lock her out.
  elsewhere <- function (address) {
    req <- fake_request("POST", "/api/account/sign_in", list(email = "ada@example.org", password = test_password), browser$session)
    req$REMOTE_ADDR <- address
    handle_request(req, s$app)
  }
  tab <- test_browser(s$app)
  browser$session <- tab$session
  expect_identical(elsewhere("192.0.2.7")$status, 200L)

  # A right password was not counted; no address is kept, only its hash.
  subjects <- db_query(s$DB, "SELECT DISTINCT subject FROM attempts", "T1")
  expect_false(any(grepl("192.0.2.7", subjects, fixed = TRUE)))
  expect_false(any(grepl("example.org", subjects, fixed = TRUE)))

  # Guesses from very many addresses do add up.
  account <- paste0("signin:", as.character(sha256("ada@example.org")))
  for (i in 1:30) db_insert(s$DB, "attempts", "T2", subject = account)
  browser$session <- test_browser(s$app)$session
  expect_identical(elsewhere("192.0.2.8")$status, 429L)

  # Fifteen minutes later.
  DBI::dbExecute(s$DB, "UPDATE attempts SET attempt_utc = datetime('now', '-16 minutes')")
  expect_identical(test_browser(s$app)$sign_in("ada@example.org")$status, 200L)
})


test_that("another web site cannot sign a browser in", {

  s <- local_accounts_app()
  add_test_account(s$DB, "Ada Lovelace", "ada@example.org")
  browser <- test_browser(s$app)

  # Without the tab's session key, which only this site's page knows.
  resp <- handle_request(fake_request("POST", "/api/account/sign_in", list(email = "ada@example.org", password = test_password)), s$app)
  expect_identical(resp$status, 401L)

  req <- fake_request("POST", "/api/account/sign_in", list(email = "ada@example.org", password = test_password), browser$session)
  req$HEADERS <- c(req$HEADERS, "sec-fetch-site" = "cross-site")
  expect_identical(handle_request(req, s$app)$status, 403L)
})


test_that("a guest's tabs keep their working copies through sign-in, unsaved changes included", {

  skip_if_not(pandoc::pandoc_available(), "pandoc is not installed")
  op   <- local_open_project()
  mock <- local_mock_web()
  key  <- op$BIOM$project_key
  post <- function (path, args, session) handle_request(fake_request("POST", path, args, session), op$app)
  init <- function (cookie, args = list()) {
    resp <- handle_request(fake_request("POST", "/api/session/init", args, list(auth_token = cookie)), op$app)
    expect_identical(resp$status, 200L)
    list(resp = resp, data = response_json(resp), key = resp$headers[["x-session-key"]])
  }
  guest_cookie <- op$session$auth_token
  tab1 <- op$session
  guest <- auth_token_find(op$DB, guest_cookie)$user_id

  # Ada signed in on another computer, with a tab of her own on the same
  # project, with unsaved changes.
  mock_ada  <- sign_in_through(op$app, mock)
  ada_tab   <- init(mock_ada$cookies$auth_token, list(access_key = key))
  ada       <- ada_tab$data$CONF$user_id
  ada_sess  <- list(auth_token = mock_ada$cookies$auth_token, session_key = ada_tab$key)
  expect_identical(post("/api/project/state", list(state = list(roles = list(group = "Sex"))), ada_sess)$status, 200L)

  # The guest's tab: a role given, a result kept, a workflow started; and
  # a second tab with its own unsaved change.
  expect_identical(post("/api/project/state", list(state = list(confirmed = TRUE, roles = list(group = "Body Site"))), tab1)$status, 200L)
  kept <- post("/api/report/keep", list(page = "ordination", request = list()), tab1)
  expect_identical(kept$status, 200L)
  started <- post("/api/workflow/start", list(workflow = "compare-groups", answers = list(group = "Body Site")), tab1)
  expect_identical(started$status, 200L)
  expect_identical(post("/api/workflow/progress", list(workflow = "compare-groups", step = 2L), tab1)$status, 200L)
  second <- init(guest_cookie, list(access_key = key))
  tab2   <- list(auth_token = guest_cookie, session_key = second$key)
  expect_identical(post("/api/project/state", list(state = list(roles = list(subject = "Sex"))), tab2)$status, 200L)

  report_of   <- function (session) response_json(post("/api/report/list", list(), session))$items
  progress_of <- function (session) response_json(post("/api/workflow/list", list(), session))
  before <- list(report = report_of(tab1), progress = progress_of(tab1))
  expect_length(before$report, 1L)
  run <- Filter(function (w) w$id == "compare-groups", before$progress$workflows)[[1]]$run
  expect_false(is.null(run))

  # Tab 1 signs in, as Ada.
  signed <- post("/api/account/sign_in", list(email = "ada@example.org", password = test_password), tab1)
  expect_identical(signed$status, 200L)
  ada_cookie <- cookie_value(set_cookies(signed)$auth_token)
  expect_false(identical(ada_cookie, guest_cookie))
  expect_identical(db_query(op$DB, "SELECT COUNT(*) FROM users WHERE is_guest = 1", "TOGst"), 0L)

  # The page loads again and takes its session up: the same project, the
  # same unsaved working copy, its kept result and its workflow step.
  back <- init(ada_cookie, list(access_key = key, resume = tab1$session_key))
  expect_true(back$data$resumed)
  expect_identical(back$key, tab1$session_key)
  expect_identical(back$data$CONF$user_id, ada)
  expect_false(back$data$CONF$is_guest)
  expect_identical(back$data$BIOM$project_key, key)
  expect_false(back$data$BIOM$is_saved)
  expect_identical(unlist(back$data$BIOM$state$roles$group), "Body Site")
  moved1 <- list(auth_token = ada_cookie, session_key = tab1$session_key)
  expect_identical(report_of(moved1), before$report)
  expect_identical(progress_of(moved1), before$progress)

  # The other tab goes on with its own unsaved change under the new cookie
  # (the browser sends the new one from the next request on).
  moved2 <- list(auth_token = ada_cookie, session_key = tab2$session_key)
  expect_identical(post("/api/session/heartbeat", list(), moved2)$status, 200L)
  expect_identical(post("/api/project/state", list(state = list(roles = list(subject = "Sex"))), moved2)$status, 200L)
  expect_identical(post("/api/session/heartbeat", list(), tab2)$status, 401L)

  # Ada's own tab elsewhere is a copy of its own, and keeps its change.
  ada_state <- db_query(op$DB, "SELECT d.state FROM sessions s JOIN drafts d USING (draft_id) WHERE s.session_key = ?", "TOAda", list(ada_tab$key))
  expect_identical(state_parse(ada_state)$roles$group, "Sex")
  expect_identical(post("/api/session/heartbeat", list(), ada_sess)$status, 200L)

  # Save writes the guest's tab's work into a project of Ada's.
  saved <- post("/api/project/save_as", list(title = "From the guest's tab", description = ""), moved1)
  expect_identical(saved$status, 200L)
  expect_identical(length(report_of(moved1)), 1L)

  # A session is taken up only by its own browser, under the cookie it
  # moved to, and on its project.
  expect_null(init(ada_cookie, list(resume = random_string(24)))$data$resumed)
  expect_null(init(ada_cookie, list(access_key = "gems", resume = tab2$session_key))$data$resumed)
  other <- init(NULL, list(access_key = key, resume = tab2$session_key))
  expect_null(other$data$resumed)
  expect_false(identical(other$key, tab2$session_key))
  expect_true(other$data$CONF$is_guest)
  expect_null(init(guest_cookie, list(resume = tab2$session_key))$data$resumed)
  # With nothing in the address, its own project.
  again <- init(ada_cookie, list(resume = tab2$session_key))
  expect_true(again$data$resumed)
  expect_identical(unlist(again$data$BIOM$state$roles$subject), "Sex")
})


test_that("signing in as someone else closes the tabs of whoever was signed in", {

  s    <- local_accounts_app()
  mock <- local_mock_web()

  ada     <- sign_in_through(s$app, mock)
  ada_id  <- db_query(s$DB, "SELECT user_id FROM users WHERE email = 'ada@example.org'", "TOAda2")
  project <- db_query(s$DB, "SELECT project_id FROM projects LIMIT 1", "TOPrj")
  token   <- auth_token_find(s$DB, ada$cookies$auth_token)
  sid     <- db_insert(s$DB, "sessions", "TOSes", auth_token_id = token$auth_token_id, user_id = ada_id,
                       draft_id = create_draft(s$DB, project), ip_address = "127.0.0.1", session_key = "1abcdefghijklmnopqrstuvwx")

  mock$person <- list(full_name = "Bob Babbage", email = "bob@example.org")
  bob <- sign_in_through(s$app, mock, cookies = list(auth_token = ada$cookies$auth_token))
  expect_identical(bob$resp$status, 200L)

  # Ada's tab is closed, and is not Bob's to take up.
  expect_false(is.na(db_query(s$DB, "SELECT logout_utc FROM sessions WHERE session_id = ?", "TOOut", list(sid))))
  expect_false(session_resumable(s$DB, auth_token_find(s$DB, bob$cookies$auth_token)$auth_token_id, "1abcdefghijklmnopqrstuvwx"))
})


test_that("administrators are the addresses listed in the configuration", {

  s <- local_accounts_app()
  add_test_account(s$DB, "Ada Lovelace", "ada@example.org")
  signs_in_as_admin <- function () {
    browser <- test_browser(s$app)
    browser$sign_in("ada@example.org")
    browser$conf()$is_admin
  }

  # With no list, the flag in the database stands.
  expect_false(signs_in_as_admin())
  db_query(s$DB, "UPDATE users SET is_admin = 1 WHERE email = 'ada@example.org'", "T1")
  expect_true(signs_in_as_admin())

  # With a list, the list decides, at every sign-in.
  s$REQ$AUTH$admins <- "grace@example.org"
  expect_false(signs_in_as_admin())
  s$REQ$AUTH$admins <- c("grace@example.org", "ada@example.org")
  expect_true(signs_in_as_admin())
})


# A forgotten password ------------------------------------------------------------

test_that("a forgotten password is replaced, and everybody else is signed out", {

  s     <- local_accounts_app()
  id    <- add_test_account(s$DB, "Ada Lovelace", "ada@example.org")
  other <- test_browser(s$app)
  other$sign_in("ada@example.org")
  add_test_grant(s$DB, id)

  browser <- test_browser(s$app)
  for (i in 1:5) browser$sign_in("ada@example.org", "a guess")

  expect_identical(response_json(browser$post("/api/account/forgot", list(email = "ada@example.org"))), list(sent = TRUE))
  link <- s$box$link()
  expect_identical(link$page, "reset")
  expect_identical(response_json(browser$post("/api/account/link", list(token = link$token)))$email, "ada@example.org")

  # Asking for it changes nothing.
  expect_identical(other$post("/api/session/heartbeat")$status, 200L)

  # The new password is checked as any; a refusal does not use up the link.
  expect_match(error_of(browser$post("/api/account/reset", list(token = link$token, password = "password1")))$message, "too easy")
  # A link for one thing does not do another.
  expect_identical(error_of(browser$post("/api/account/verify_email", list(token = link$token)))$code, "link_expired")

  resp <- browser$post("/api/account/reset", list(token = link$token, password = "a brand new one"))
  expect_identical(response_json(resp), list(signed_in = TRUE, created = FALSE, importing = 0L))
  expect_identical(browser$conf()$user_id, id)

  expect_identical(other$post("/api/session/heartbeat")$status, 401L)
  expect_identical(count(s$DB, "app_grants"), 0L)
  expect_identical(error_of(browser$post("/api/account/reset", list(token = link$token, password = "yet another one")))$code, "link_expired")

  # The old one is gone, and the wrong guesses before are forgiven.
  expect_identical(test_browser(s$app)$sign_in("ada@example.org", "a brand new one")$status, 200L)
  expect_identical(test_browser(s$app)$sign_in("ada@example.org")$status, 400L)
})


test_that("a browser that is signed in keeps its tabs when it sets a new password", {

  s       <- local_accounts_app()
  add_test_account(s$DB, "Ada Lovelace", "ada@example.org")
  browser <- test_browser(s$app)
  browser$sign_in("ada@example.org")
  tab <- browser$session$session_key

  browser$post("/api/account/forgot", list(email = "ada@example.org"))
  expect_identical(browser$post("/api/account/reset", list(token = s$box$link()$token, password = "a brand new one"))$status, 200L)
  expect_true(browser$open(list(resume = tab))$resumed)
  expect_identical(count(s$DB, "auth_tokens"), 1L)
})


test_that("an unknown address gets the same answer, and no email", {

  s       <- local_accounts_app()
  browser <- test_browser(s$app)
  resp    <- browser$post("/api/account/forgot", list(email = "nobody@example.org"))
  expect_identical(resp$status, 200L)
  expect_identical(response_json(resp), list(sent = TRUE))
  expect_length(s$box$messages(), 0)
})


test_that("an account from before atima had passwords gets one by email", {

  s  <- local_accounts_app()
  id <- add_test_user(s$DB, "Grace Hopper")
  db_update(s$DB, "users", id, "T1", email = "grace@example.org", password = "!")

  browser <- test_browser(s$app)
  browser$post("/api/account/forgot", list(email = "grace@example.org"))
  resp <- browser$post("/api/account/reset", list(token = s$box$link()$token, password = test_password))
  expect_identical(resp$status, 200L)
  expect_identical(browser$conf()$user_id, id)
  expect_true(response_json(browser$post("/api/account/details"))$has_password)
})


test_that("one address is not sent many emails, nor does one sender send many", {

  s       <- local_accounts_app()
  s$REQ$CONFIG$guests_per_hour <- 8L
  s$app$config <- s$REQ$CONFIG
  browser <- test_browser(s$app)
  forgot  <- function (email) browser$post("/api/account/forgot", list(email = email))

  for (i in 1:5) expect_identical(forgot("nobody@example.org")$status, 200L)
  resp <- forgot("nobody@example.org")
  expect_identical(resp$status, 429L)
  expect_match(error_of(resp)$message, "Too many requests for an email")

  for (i in 1:3) expect_identical(forgot(paste0("p", i, "@example.org"))$status, 200L)
  expect_identical(forgot("p4@example.org")$status, 429L)
})


# One's own account ---------------------------------------------------------------

test_that("someone changes their name, institution and password", {

  s <- local_accounts_app()
  add_test_account(s$DB, "Ada Lovelace", "ada@example.org")
  browser <- test_browser(s$app)
  expect_identical(browser$post("/api/account/update", list(full_name = "X Y", affiliation = "Z Z"))$status, 403L)
  browser$sign_in("ada@example.org")
  other <- test_browser(s$app)
  other$sign_in("ada@example.org")

  resp <- browser$post("/api/account/update", list(full_name = "King, Ada", affiliation = "Elsewhere"))
  expect_identical(response_json(resp), list(full_name = "Ada King", affiliation = "Elsewhere", email = "ada@example.org", has_password = TRUE))
  expect_identical(browser$conf()$full_name, "Ada King")
  expect_match(error_of(browser$post("/api/account/update", list(full_name = "", affiliation = "Elsewhere")))$message, "full name")

  change <- function (password, new) browser$post("/api/account/password", list(password = password, new_password = new))
  expect_match(error_of(change("a guess", "a brand new one"))$message, "not your current password")
  expect_match(error_of(change(test_password, "password1"))$message, "too easy")
  expect_length(s$box$messages(), 0)

  expect_identical(change(test_password, "a brand new one")$status, 200L)
  expect_match(s$box$last()$subject, "password was changed")

  # This browser goes on; the other has to sign in again.
  expect_identical(browser$post("/api/session/heartbeat")$status, 200L)
  expect_identical(other$post("/api/session/heartbeat")$status, 401L)
  expect_identical(test_browser(s$app)$sign_in("ada@example.org")$status, 400L)
  expect_identical(test_browser(s$app)$sign_in("ada@example.org", "a brand new one")$status, 200L)
})


test_that("an email address changes once the new one is confirmed, and the old one is told", {

  s  <- local_accounts_app()
  id <- add_test_account(s$DB, "Ada Lovelace", "ada@example.org")
  add_test_account(s$DB, "Grace Hopper", "grace@example.org")
  browser <- test_browser(s$app)
  browser$sign_in("ada@example.org")
  change <- function (email, password = test_password) browser$post("/api/account/email", list(email = email, password = password))

  expect_match(error_of(change("ada@new.example.org", "a guess"))$message, "not your current password")
  expect_match(error_of(change("ada@example.org"))$message, "has now")

  # One that is taken: the same answer, and its owner is told.
  expect_identical(response_json(change("grace@example.org")), list(sent = TRUE))
  expect_identical(s$box$last()$to, "grace@example.org")
  expect_null(s$box$link())

  expect_identical(response_json(change("ada@new.example.org")), list(sent = TRUE))
  expect_identical(s$box$last()$to, "ada@new.example.org")
  link <- s$box$link()
  expect_identical(response_json(browser$post("/api/account/details"))$email, "ada@example.org")

  # It may be opened in another browser, where nobody is signed in.
  phone <- test_browser(s$app)
  expect_identical(response_json(phone$post("/api/account/link", list(token = link$token)))$purpose, "email")
  expect_identical(response_json(phone$post("/api/account/verify_email", list(token = link$token))), list(email = "ada@new.example.org"))
  expect_true(phone$conf()$is_guest)
  expect_identical(s$box$last()$to, "ada@example.org")

  expect_identical(response_json(browser$post("/api/account/details"))$email, "ada@new.example.org")
  expect_identical(phone$sign_in("ada@example.org")$status, 400L)
  expect_identical(phone$sign_in("ada@new.example.org")$status, 200L)
  expect_identical(phone$conf()$user_id, id)
})


# Passwords and email -------------------------------------------------------------

test_that("a password is stored as a salted bcrypt hash of all of it", {

  one <- password_hash(test_password)
  expect_match(one, "^\\$2[aby]\\$04\\$.{53}$")
  expect_false(identical(one, password_hash(test_password)))
  expect_true(password_matches(test_password, one))

  # bcrypt by itself would stop reading at the 72nd byte.
  long <- strrep("x", 100)
  expect_false(password_matches(paste0(long, "a"), password_hash(paste0(long, "b"))))
  expect_true(password_matches("pässwörter", password_hash("pässwörter")))

  for (none in list(NULL, NA_character_, "!", "", "plain"))
    expect_false(password_matches("!", none))

  expect_identical(get("password_rounds", asNamespace("atima")), 4L)   # the tests'; 12 on a server
})


test_that("a message is well formed, whatever is in it", {

  text <- mail_message("atima@example.org", "ada@example.org", "A subject\r\nBcc: x@evil.test", c("Grüße\nhttps://x.test/#/reset/abc"),
                       now = as.POSIXct("2026-12-06 07:08:09", tz = "UTC"))
  parts <- strsplit(text, "\r\n\r\n", fixed = TRUE)[[1]]
  head  <- strsplit(parts[[1]], "\r\n", fixed = TRUE)[[1]]

  expect_identical(head[[1]], "Date: Sun, 06 Dec 2026 07:08:09 +0000")
  expect_identical(grep("^(From|To|Subject):", head, value = TRUE),
    c("From: ATIMA <atima@example.org>", "To: <ada@example.org>", "Subject: A subject Bcc: x@evil.test"))
  expect_false(any(grepl("^Bcc", head)))
  body <- rawToChar(openssl::base64_decode(gsub("\r\n", "", parts[[2]])))
  Encoding(body) <- "UTF-8"
  expect_identical(body, "Grüße\r\nhttps://x.test/#/reset/abc")
  expect_true(all(nchar(strsplit(text, "\r\n", fixed = TRUE)[[1]]) <= 100))
})


test_that("the mail settings are checked", {

  ok <- mail_settings("smtp.example.org", NULL, "user", "hunter2", "atima@example.org")
  expect_identical(ok$port, 587L)
  expect_true(ok$ssl)
  expect_identical(reveal(ok$password), "hunter2")
  expect_no_match(paste(capture.output(print(ok)), collapse = " "), "hunter2")

  expect_null(mail_settings())
  expect_null(mail_settings(server = " "))
  expect_error(mail_settings("smtp.example.org"), "smtp_fromaddr")
  expect_error(mail_settings("smtp://smtp.example.org", from = "a@example.org"), "smtp_server")
  expect_error(mail_settings("smtp.example.org", 0L, from = "a@example.org"), "smtp_port")
  expect_error(mail_settings("smtp.example.org", username = "user", from = "a@example.org"), "belong together")
  expect_error(mail_settings("smtp.example.org", username = "user", password = "x", from = "a@example.org", ssl = FALSE), "unencrypted")
  expect_no_error(mail_settings("smtp.example.org", 25L, from = "a@example.org", ssl = FALSE))

  # Replies go elsewhere only if that is asked for.
  expect_null(ok$reply_to)
  expect_null(mail_settings("smtp.example.org", from = "a@example.org", reply_to = "")$reply_to)
  expect_identical(mail_settings("smtp.example.org", from = "a@example.org", reply_to = "b@example.org")$reply_to, "b@example.org")
  expect_error(mail_settings("smtp.example.org", from = "a@example.org", reply_to = "b@example.org\r\nBcc: x@evil.test"), "smtp_replyto")
})


test_that("mail goes to the server that was set, encrypted, and a failure is logged without secrets", {

  log      <- local_log()
  settings <- mail_settings("smtp.example.org", NULL, "user", "hunter2", "atima@example.org")
  mail     <- list(to = "ada@example.org", subject = "Hello", text = "Text")
  given    <- NULL

  local_mocked_bindings(.package = "curl", send_mail = function (...) { given <<- list(...); list(status_code = 250L) })
  mail_submit(list(mail = settings), mail)
  expect_identical(given$smtp_server, "smtp://smtp.example.org:587")
  expect_identical(given$use_ssl, "force")
  expect_identical(given$mail_rcpt, "ada@example.org")
  expect_identical(given$password, "hunter2")
  expect_identical(log()[[1]]$event, "mail_sent")
  expect_no_match(rawToChar(given$message), "Reply-To")

  mail_submit(list(mail = c(settings[names(settings) != "reply_to"], list(reply_to = "support@example.org"))), mail)
  expect_match(rawToChar(given$message), "\r\nReply-To: <support@example.org>\r\n", fixed = TRUE)
  expect_identical(given$mail_from, "atima@example.org")

  mail_submit(list(mail = utils::modifyList(settings, list(port = 465L))), mail)
  expect_identical(given$smtp_server, "smtps://smtp.example.org:465")

  # Refused three times: each is logged, and then it is given up.
  local_mocked_bindings(.package = "curl", send_mail = function (...) stop("RCPT failed: 550 <ada@example.org> unknown"))
  local_mocked_bindings(mail_wait = 0)
  mail_submit(list(mail = settings), mail)
  while (!later::loop_empty()) later::run_now(0.1)
  failed <- Filter(function (e) e$event == "mail_failed", log())
  expect_identical(vapply(failed, function (e) e$level, ""), c("warn", "warn", "error"))
  expect_no_match(paste(readLines(getOption("atima.log")), collapse = "\n"), "ada@example.org|hunter2")

  # Without a mail server, the message is shown where the server runs.
  expect_message(mail_submit(list(mail = NULL), mail), "To: ada@example.org")
})


test_that("signing in and sending mail work through worker processes", {

  pool <- local_test_pool(workers = 1L, time_limit = 60)
  local_fake_biom()
  REQ <- local_test_req()
  add_test_project(REQ$DB, is_public = TRUE)
  add_test_account(REQ$DB, "Ada Lovelace", "ada@example.org")
  browser <- test_browser(test_app(REQ, pool))

  expect_identical(browser$sign_in("ada@example.org", "a guess")$status, 400L)
  expect_identical(browser$sign_in("ada@example.org")$status, 200L)
  expect_false(browser$conf()$is_guest)

  # Nothing listens there: the failure comes back from the worker.
  log      <- local_log()
  settings <- mail_settings("127.0.0.1", 1L, from = "atima@example.org")
  local_mocked_bindings(mail_tries = 1L)
  mail_submit(list(mail = settings, pool = pool), list(to = "ada@example.org", subject = "Hello", text = "Text"))
  expect_true(wait_until(function () any(vapply(log(), function (e) e$event == "mail_failed", NA))))
})


test_that("an urgent job goes to the head of the queue", {

  pool <- local_test_pool(workers = 1L, time_limit = 30)
  order <- character(0)
  run  <- function (name, ...) promises::then(
    pool_submit(pool, "eval", list(expr = quote(Sys.sleep(0.2))), ...), onFulfilled = function (value) order <<- c(order, name))

  run("running"); run("first"); run("second"); run("urgent", urgent = TRUE)
  expect_true(wait_until(function () length(order) == 4))
  expect_identical(order, c("running", "urgent", "first", "second"))
})


# Names ---------------------------------------------------------------------------

test_that("person_name gives every name as \"First Middle Last\"", {

  same <- c("Daniel Smith", "Daniel Patrick Smith", "Daniel Smith, PhD", "Daniel van der Berg", "Daniel")
  for (name in same) expect_identical(person_name(name), name)

  expect_identical(person_name("Smith, Daniel Patrick"),         "Daniel Patrick Smith")
  expect_identical(person_name("smith,daniel"),                  "daniel smith")
  expect_identical(person_name("van der Berg, Anna"),            "Anna van der Berg")
  expect_identical(person_name("Garcia  Lopez,  Maria"),         "Maria Garcia Lopez")

  # Suffixes and degrees stay at the end, also ones it does not know.
  expect_identical(person_name("Smith, Daniel, Jr."),            "Daniel Smith, Jr.")
  expect_identical(person_name("Smith, Jr., Daniel"),            "Daniel Smith, Jr.")
  expect_identical(person_name("Smith, Daniel P., M.D., Ph.D."), "Daniel P. Smith, M.D., Ph.D.")
  expect_identical(person_name("Smith, Daniel, XYZ"),            "Daniel Smith, XYZ")
  # After a single word the letters are a given name's.
  expect_identical(person_name("Smith, JD"),                     "JD Smith")

  # What a directory adds in brackets.
  expect_identical(person_name("Smith, Daniel (NIH/NIAID) [E]"), "Daniel Smith")
  expect_identical(person_name("Daniel (Dan) Smith"),            "Daniel Smith")

  expect_identical(person_name("Smith,"),                        "Smith")
  expect_identical(person_name(" , "),                           "")
})
