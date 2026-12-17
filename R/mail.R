#______________________________________________________________________________
# Sending email: the links that confirm an address or set a new password.
#
# A message is plain text and is handed to the mail server named by `run()`'s
# `smtp_*` settings. A worker does that, after the request that asked for it
# has been answered and its transaction committed, so a slow mail server
# holds up nobody, and the time an answer takes does not say whether a
# message was sent.
#
# Without a mail server, which `auth_settings()` only allows on a server at a
# localhost address, messages are written to the console instead: enough to
# try everything out.
#
# The mail server's password lives in the auth state and travels to the
# worker as a `secret()`. Neither it, nor a recipient's address, nor a
# message, is ever logged.
#______________________________________________________________________________


# How often a message is tried, and the seconds between tries: mail servers
# refuse for a moment now and then, and the worker queue may be full.
mail_tries <- 3L
mail_wait  <- 30

# Seconds the mail server gets to take a message.
mail_timeout <- 30


#______________________________________________________________________________
#' Check the mail settings of `run()` and put them in order.
#'
#' The names are those of earlier versions of atima, so that a server's
#' environment (`ATIMA_SMTP_SERVER`, ...) keeps working.
#'
#' @return `list(server, port, username, password, from, ssl, reply_to)`, the
#'         password as a `secret()`; `NULL` if no mail server is named.
#' @noRd
mail_settings <- function (
    server = NULL, port = NULL, username = NULL, password = NULL, from = NULL, ssl = TRUE,
    reply_to = NULL ) {

  given <- function (x) is_scalar_character(x) && !is.na(x) && nzchar(trimws(x))

  if (!given(server)) return (NULL)

  server <- trimws(server)
  if (!grepl("^([A-Za-z0-9.-]+|\\[[0-9A-Fa-f:]+\\])$", server))
    stop('smtp_server must be the name of a mail server, such as "smtp.example.org".', call. = FALSE)

  if (!given(from) || !email_valid(trimws(from)))
    stop('smtp_fromaddr must be the email address that messages come from, such as "atima@example.org".', call. = FALSE)

  if (given(reply_to) && !email_valid(trimws(reply_to)))
    stop('smtp_replyto must be the email address that replies go to, such as "support@example.org".', call. = FALSE)

  if (is.na(ssl))
    stop('smtp_ssl must be TRUE or FALSE.', call. = FALSE)

  port <- as.integer(port %||% 587L)
  if (is.na(port) || port < 1L || port > 65535L)
    stop('smtp_port must be a port number.', call. = FALSE)

  if (given(username) != given(password))
    stop('smtp_username and smtp_password belong together: set both, or neither.', call. = FALSE)

  if (given(username) && !ssl && !is_loopback_host(server))
    stop('smtp_ssl = FALSE would send the mail password unencrypted. Use smtp_ssl = TRUE.', call. = FALSE)

  list(
    server   = server,
    port     = port,
    username = if (given(username)) username,
    password = if (given(password)) secret(password),
    from     = trimws(from),
    ssl      = ssl,
    reply_to = if (given(reply_to)) trimws(reply_to) )
}


#______________________________________________________________________________
#' Send a message once the current request is done.
#'
#' @param to       The recipient, an address that `email_valid()` accepts.
#' @param subject  One line.
#' @param text     The message, a character vector of paragraphs.
#' @noRd
mail_later <- function (REQ, to, subject, text) {

  stopifnot(email_valid(to), is_scalar_character(subject))

  text <- paste(c(text, paste0("--\nATIMA, ", REQ[['CONFIG']][['public_url']])), collapse = "\n\n")
  app  <- list(mail = REQ[['AUTH']][['mail']], pool = REQ[['POOL']])
  mail <- list(to = to, subject = subject, text = text)

  later::later(function () mail_submit(app, mail), 0)

  invisible(NULL)
}


#______________________________________________________________________________
#' Give a message to a worker, and again if it could not be sent.
#' @param app  `list(mail, pool)`: the mail settings and the worker pool.
#' @noRd
mail_submit <- function (app, mail, try = 1L) {

  if (is.null(app[['mail']])) {
    message(
      "\n----- Email (shown here because smtp_server is not set) -----\n",
      "To: ", mail[['to']], "\nSubject: ", mail[['subject']], "\n\n", mail[['text']],
      "\n-------------------------------------------------------------\n" )
    return (invisible(NULL))
  }

  failed <- function (e) {

    # What the mail server said, without the address it was about.
    said <- gsub(mail[['to']], "<address>", conditionMessage(e), fixed = TRUE)
    last <- try >= mail_tries

    log_event(if (last) "error" else "warn", "mail_failed", try = try, message = log_truncate(said, 500L))

    if (!last) later::later(function () mail_submit(app, mail, try + 1L), mail_wait)
    invisible(NULL)
  }

  sent <- function (outcome) {
    tryCatch({ job_value(outcome); log_event("info", "mail_sent") }, error = failed)
    invisible(NULL)
  }

  args <- c(list(settings = app[['mail']]), mail)

  if (is.null(app[['pool']])) {
    sent(run_inline("work_mail", args))
  } else {
    promises::then(
      promise     = pool_submit(app[['pool']], "work_mail", args, time_limit = 2 * mail_timeout),
      onFulfilled = sent,
      onRejected  = failed )
  }

  invisible(NULL)
}


#______________________________________________________________________________
#' Hand one message to the mail server. Runs in a worker.
#' @noRd
work_mail <- function (settings, to, subject, text) {

  # Port 465 speaks TLS from the first byte; any other port is told to
  # switch to it (STARTTLS), and nothing is sent if it does not.
  scheme <- if (settings[['ssl']] && settings[['port']] == 465L) "smtps" else "smtp"

  options <- list(
    mail_from      = settings[['from']],
    mail_rcpt      = to,
    message        = charToRaw(mail_message(settings[['from']], to, subject, text, settings[['reply_to']])),
    smtp_server    = sprintf("%s://%s:%i", scheme, settings[['server']], settings[['port']]),
    use_ssl        = if (settings[['ssl']]) "force" else "no",
    verbose        = FALSE,
    connecttimeout = 10,
    timeout        = mail_timeout )

  if (!is.null(settings[['username']]))
    options <- c(options, list(username = settings[['username']], password = reveal(settings[['password']])))

  # An error must not carry the call, whose arguments hold the password.
  tryCatch(
    expr  = do.call(curl::send_mail, options),
    error = function (e) stop_http(502L, conditionMessage(e)) )

  list(sent = TRUE)
}


#______________________________________________________________________________
#' A message as mail servers take it (RFC 5322), in UTF-8.
#' @noRd
mail_message <- function (from, to, subject, text, reply_to = NULL, now = Sys.time()) {

  now <- as.POSIXlt(now, tz = "UTC")

  # Not strftime(): its names of days and months follow the locale.
  date <- sprintf(
    "%s, %02d %s %d %02d:%02d:%02d +0000",
    c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")[[now$wday + 1L]],
    now$mday, month.abb[[now$mon + 1L]], as.integer(now$year + 1900L), now$hour, now$min, as.integer(now$sec) )

  encode <- function (x) openssl::base64_encode(charToRaw(enc2utf8(x)))
  body   <- encode(gsub("\n", "\r\n", text, fixed = TRUE))
  starts <- seq(1L, nchar(body), by = 76L)

  lines <- c(
    paste0("Date: ", date),
    paste0("From: ATIMA <", from, ">"),
    if (!is.null(reply_to)) paste0("Reply-To: <", reply_to, ">"),
    paste0("To: <", to, ">"),
    paste0("Subject: ", gsub("[[:cntrl:]]+", " ", subject)),
    paste0("Message-ID: <", random_string(32), "@", sub("^.*@", "", from), ">"),
    "MIME-Version: 1.0",
    "Content-Type: text/plain; charset=utf-8",
    "Content-Transfer-Encoding: base64",
    # Keeps out-of-office replies away.
    "Auto-Submitted: auto-generated",
    "",
    substring(body, starts, starts + 75L) )

  paste0(paste(lines, collapse = "\r\n"), "\r\n")
}
