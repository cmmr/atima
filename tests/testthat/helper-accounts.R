# A "browser" that registers and signs in, the email the server sends, and
# the part of the web that AI apps live on (their client documents).


# The passwords that tests use: the hash is made with bcrypt's least work
# (setup.R), so that they do not take a quarter of a second each.
test_password <- "correct horse battery"


# Collect the messages the server would send, instead of sending them. Each
# is a list(to, subject, text); `$link(i)` is the link in one, as
# list(page, token).
local_mailbox <- function (env = parent.frame()) {

  box      <- new.env()
  box$sent <- list()
  testthat::local_mocked_bindings(
    mail_submit = function (app, mail, try = 1L) { box$sent[[length(box$sent) + 1L]] <- mail; invisible(NULL) },
    .package = "atima", .env = env )

  # What is sent is sent after the request: let that happen first.
  box$messages <- function () { while (!later::loop_empty()) later::run_now(0); box$sent }
  box$last     <- function () { all <- box$messages(); all[[length(all)]] }

  box$link <- function (mail = box$last()) {
    found <- regmatches(mail$text, regexpr("http://localhost:8080/#/[a-z]+/[A-Za-z0-9]+", mail$text))
    if (length(found) == 0) return (NULL)
    parts <- strsplit(sub("^.*/#/", "", found), "/", fixed = TRUE)[[1]]
    list(page = parts[[1]], token = parts[[2]])
  }

  box
}


# Other sites the server may fetch something from, answered through httr2's
# mocking, so nothing goes over the network.
#
#   documents  what the mock answers, by URL: an AI app's Client ID
#              Metadata Document (see local_mock_app())
#   requests   the URLs that were asked for
#   person     who signs in in `sign_in_through()`
local_mock_web <- function (env = parent.frame()) {

  mock <- new.env()

  mock$requests  <- character(0)
  mock$documents <- list()
  mock$person    <- list(full_name = "Ada Lovelace", email = "ada@example.org", affiliation = "Analytical Engines")

  respond <- function (req) {

    url <- httr2::req_get_url(req)
    mock$requests <- c(mock$requests, url)

    # A list is sent as JSON, a string as it is, a number as that status
    # with no body.
    document <- mock$documents[[url]]
    if (is.null(document))    return (httr2::response_json(status_code = 404L, body = list(error = "not_found")))
    if (is.numeric(document)) return (httr2::response(status_code = as.integer(document)))
    if (is.list(document))    return (httr2::response_json(body = document))
    httr2::response(status_code = 200L, body = charToRaw(document))
  }

  httr2::local_mocked_responses(respond, env = env)

  mock
}


# The query parameters of a URL, decoded.
url_query <- function (url) {
  pairs <- strsplit(strsplit(sub("^[^?]*\\?", "", url), "&", fixed = TRUE)[[1]], "=", fixed = TRUE)
  stats::setNames(
    lapply(pairs, function (p) utils::URLdecode(p[[2]])),
    vapply(pairs, function (p) p[[1]], character(1)) )
}

# The cookies a response sets, by name. A removed cookie has Max-Age=0.
set_cookies <- function (resp) {
  headers <- unlist(resp$headers[names(resp$headers) == "Set-Cookie"])
  stats::setNames(as.list(headers), sub("=.*$", "", headers))
}

cookie_value <- function (set_cookie) sub("^[^=]+=([^;]*).*$", "\\1", set_cookie)

# A GET request from a browser that holds the given cookies.
browser_get <- function (path, query = "", cookies = list()) {
  req <- fake_request("GET", path, query = query)
  if (length(cookies) > 0)
    req$HTTP_COOKIE <- paste0(names(cookies), "=", unlist(cookies), collapse = "; ")
  req
}


# The response a request ends in, whether it is one or a promise of one.
settled <- function (resp) {
  if (!promises::is.promise(resp)) return (resp)
  result <- await(resp)
  if (!is.null(result$error)) stop("handle_request() rejected its promise")
  result$value
}


# Add an account with a password; returns its user_id.
add_test_account <- function (DB, full_name, email, password = test_password, affiliation = "Analytical Engines") {
  account_create(DB, email, list(full_name = full_name, affiliation = affiliation), password_hash(password))
}


# A browser with one tab open. Its cookie changes when it signs in or out,
# as a real one's does.
#
#   auth_token  the cookie it holds before, if any
#
# `$post(path, args)` sends a request from the tab and returns the response;
# `$session` is what the tab holds now; `$conf()` is who the server says it
# is; `$sign_in(email, password)` is the sign-in form.
test_browser <- function (app, auth_token = NULL) {

  b <- new.env()

  b$open <- function (args = list()) {
    resp <- settled(handle_request(fake_request("POST", "/api/session/init", args, list(auth_token = b$session$auth_token %||% "")), app))
    if (resp$status != 200L) stop("No session: ", resp$status, " ", resp$body)
    b$session <- session_from(resp)
    response_json(resp)
  }

  b$session <- list(auth_token = auth_token)
  b$data    <- b$open()

  b$post <- function (path, args = list()) {
    resp <- settled(handle_request(fake_request("POST", path, args, b$session), app))
    set  <- set_cookies(resp)[["auth_token"]]
    if (!is.null(set)) b$session$auth_token <- if (grepl("Max-Age=0(;|$)", set)) "" else cookie_value(set)
    resp
  }

  b$sign_in <- function (email, password = test_password) b$post("/api/account/sign_in", list(email = email, password = password))
  b$conf    <- function () b$open(list(resume = b$session$session_key))$CONF

  b
}


# Sign the mock's person in, with the browser that holds these cookies. The
# account is made first if there is none. Returns list(resp, cookies).
sign_in_through <- function (app, mock, cookies = list()) {

  person <- mock$person
  if (is.null(account_find(app$db, person$email)))
    add_test_account(app$db, person$full_name, person$email, affiliation = person$affiliation)

  browser <- test_browser(app, cookies$auth_token)
  resp    <- browser$sign_in(person$email)
  if (resp$status != 200L) stop("Not signed in: ", resp$status, " ", resp$body)

  cookies$auth_token <- browser$session$auth_token
  list(resp = resp, cookies = cookies, browser = browser)
}


# AI apps (R/oauth.R) ----------------------------------------------------------

# An AI app, as the authorization server sees one: a Client ID Metadata
# Document on the mock web, and a host name that resolves to a public
# address. Returns the app's client_id, redirect address and PKCE pair.
local_mock_app <- function (
    mock, client_id = "https://app.test/oauth/client.json", name = "Test App",
    redirect_uri = "https://app.test/callback", env = parent.frame() ) {

  mock$documents[[client_id]] <- list(
    client_id                  = client_id,
    client_name                = name,
    redirect_uris              = list(redirect_uri),
    grant_types                = list("authorization_code", "refresh_token"),
    token_endpoint_auth_method = "none" )

  testthat::local_mocked_bindings(host_addresses = function (host) "93.184.216.34", .env = env)

  verifier <- random_string(64)

  list(
    client_id    = client_id,
    redirect_uri = redirect_uri,
    verifier     = verifier,
    challenge    = base64url(openssl::sha256(charToRaw(verifier))) )
}


# A POST of a form, as a browser or an app sends one.
form_post <- function (path, fields, cookies = list()) {
  body <- paste0(names(fields), "=", vapply(fields, function (v) utils::URLencode(as.character(v), reserved = TRUE), ""), collapse = "&")
  req  <- fake_request("POST", path, charToRaw(body), content_type = "application/x-www-form-urlencoded")
  req$HTTP_HOST <- "localhost:8080"
  if (length(cookies) > 0)
    req$HTTP_COOKIE <- paste0(names(cookies), "=", unlist(cookies), collapse = "; ")
  req
}


# The request with which a browser that holds these cookies opens a tab.
browser_post_init <- function (cookies) {
  req <- fake_request("POST", "/api/session/init", list())
  req$HTTP_HOST <- "localhost:8080"
  if (length(cookies) > 0)
    req$HTTP_COOKIE <- paste0(names(cookies), "=", unlist(cookies), collapse = "; ")
  req
}


# The authorization request an app sends a browser with.
authorize_query <- function (client, ...) {
  query <- utils::modifyList(list(
    response_type         = "code",
    client_id             = client$client_id,
    redirect_uri          = client$redirect_uri,
    code_challenge        = client$challenge,
    code_challenge_method = "S256",
    state                 = "app-state-1",
    resource              = "http://localhost:8080/mcp" ), list(...))
  paste0(names(query), "=", vapply(query, utils::URLencode, "", reserved = TRUE), collapse = "&")
}


# The hidden fields of the approval page.
approval_fields <- function (page) {
  field <- function (name) sub(sprintf('^.*name="%s" value="([^"]*)".*$', name), "\\1", page$body)
  list(request = field("request"), csrf = field("csrf"))
}


# Connect an app the way a person would: the app sends their browser to
# /oauth/authorize, they sign in if they have not, choose what the app may
# do on the approval page, and the app exchanges the code for tokens.
#
#   cookies  the cookies the browser holds before (auth_token of someone
#            signed in, or nothing)
#   access   what the person chooses: "read" or "write"
#
# Returns list(authorize, page, approve, code, token, tokens, cookies): the
# responses on the way, the token endpoint's parsed answer, and the
# browser's cookies at the end.
connect_app <- function (app, mock, client, cookies = list(), access = "read", ...) {

  out <- list(cookies = cookies)

  out$authorize <- settled(handle_request(browser_get("/oauth/authorize", authorize_query(client, ...), cookies), app))
  page <- out$authorize

  # Not signed in: to the app's sign-in page, and back to the approval page.
  if (page$status == 302L && startsWith(page$headers[["Location"]], "/#/signin/")) {
    request     <- sub("^/#/signin/", "", page$headers[["Location"]])
    out$cookies <- sign_in_through(app, mock, cookies)$cookies
    page        <- settled(handle_request(browser_get("/oauth/authorize", paste0("request=", request), out$cookies), app))
  }

  out$page <- page
  if (page$status != 200L) return (out)

  out$approve <- handle_request(form_post("/oauth/approve", c(approval_fields(page), list(decision = "connect", access = access)), out$cookies), app)
  if (out$approve$status != 303L) return (out)

  returned  <- url_query(out$approve$headers[["Location"]])
  out$code  <- returned$code
  out$token <- handle_request(form_post("/oauth/token", list(
    grant_type    = "authorization_code",
    code          = returned$code %||% "",
    client_id     = client$client_id,
    redirect_uri  = client$redirect_uri,
    code_verifier = client$verifier,
    resource      = "http://localhost:8080/mcp" )), app)

  out$tokens <- response_json(out$token)
  out
}


# A connection made directly in the database, for tests that are not about
# connecting. Returns list(grant_id, access_token).
add_test_grant <- function (DB, user_id, scope = "read write", name = "Test App") {

  grant_id <- db_insert(
    DB = DB, table = "app_grants", err_code = "TGrant",
    user_id = user_id, client_id = "https://app.test/oauth/client.json", client_name = name,
    redirect_host = "app.test", scope = scope, resource = "http://localhost:8080/mcp",
    expires_utc = sql_time(Sys.time() + 86400) )

  list(grant_id = as.integer(grant_id), access_token = oauth_token_new(DB, grant_id, "access", 3600))
}


# An MCP request that carries a bearer token, to a server with accounts.
mcp_as <- function (token, method, params = list(), ...) {
  request <- mcp_request(method, params, ...)
  request$HTTP_HOST <- "localhost:8080"
  if (!is.null(token)) request$HEADERS[["authorization"]] <- paste("Bearer", token)
  request
}

# A tool call with a bearer token; returns the JSON-RPC result.
call_as <- function (app, token, name, arguments = json_empty()) {
  resp <- handle_request(mcp_as(token, "tools/call", list(name = name, arguments = arguments)), app)
  if (promises::is.promise(resp)) resp <- await(resp)$value
  body <- response_json(resp)
  if (is.null(body$result)) stop("tools/call failed: ", resp$status, " ", resp$body)
  body$result
}


# The newest revision of MCP with sessions, which apps of the handshake era
# speak (R/mcp-session.R).
mcp_session_version <- "2025-11-25"

# A request of the handshake era to a server with accounts, with a session
# id and an access token if given. `id = NULL` makes a notification.
mcp_legacy_as <- function (method, params = NULL, session = NULL, token = NULL, id = 1L) {
  body <- c(
    list(jsonrpc = "2.0"), if (!is.null(id)) list(id = id),
    list(method = method), if (!is.null(params)) list(params = params) )
  headers <- c("mcp-protocol-version" = mcp_session_version)
  if (!is.null(session)) headers[["mcp-session-id"]] <- session
  if (!is.null(token))   headers[["authorization"]]  <- paste("Bearer", token)
  mcp_http(body, headers, host = "localhost:8080")
}

# The handshake; returns the response, whose `Mcp-Session-Id` header is the
# new session's id.
mcp_initialize <- function (app, token = NULL, session = NULL) {
  params <- list(
    protocolVersion = mcp_session_version, capabilities = json_empty(),
    clientInfo = list(name = "atima-tests", version = "1.0") )
  handle_request(mcp_legacy_as("initialize", params, session, token), app)
}

# A new session's id.
mcp_open_session <- function (app, token = NULL) {
  resp <- mcp_initialize(app, token)
  if (resp$status != 200L) stop("initialize failed: ", resp$status)
  resp$headers[["Mcp-Session-Id"]]
}

# A tool call in a session; returns the response.
session_call <- function (app, session, name, arguments = json_empty(), token = NULL) {
  resp <- handle_request(mcp_legacy_as("tools/call", list(name = name, arguments = arguments), session, token), app)
  if (promises::is.promise(resp)) resp <- await(resp)$value
  resp
}

# A tool call in a session; returns the JSON-RPC result.
session_result <- function (app, session, name, arguments = json_empty(), token = NULL) {
  resp <- session_call(app, session, name, arguments, token)
  body <- response_json(resp)
  if (is.null(body$result)) stop("tools/call failed: ", resp$status, " ", resp$body)
  body$result
}

# `DELETE /mcp` for a session; returns the response.
mcp_end_session <- function (app, session, token = NULL) {
  request <- fake_request("DELETE", "/mcp")
  request$HTTP_HOST <- "localhost:8080"
  request$HEADERS   <- c(if (!is.null(session)) c("mcp-session-id" = session),
                         if (!is.null(token)) c(authorization = paste("Bearer", token)))
  handle_request(request, app)
}
