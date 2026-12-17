#______________________________________________________________________________
# Accounts: registering, signing in, changing one's details or password, and
# setting a new password when the old one is forgotten.
#
# Only on a server with `auth = "accounts"`. An account is an email address
# and a password, with a name and an institution.
#
#   register   The details are kept in `account_tokens`, and a link is sent to
#              the address. The account exists once the link was opened and
#              the password typed again (`/api/account/verify`): that way
#              somebody who registers another person's address cannot have
#              that person open the account for them.
#   sign_in    The password is checked. An address that has no account here,
#              but one in an older installation (`R/legacy.R`), is checked
#              there: if that password is right, the account is made here
#              with the old name, institution and password, and its projects
#              are imported in the background.
#   forgot     A link is sent to the address, with which a new password can be
#              set (`/api/account/reset`).
#
# What an answer gives away: `sign_in`, `register` and `forgot` answer alike
# whether or not an address has an account. What differs is in the email,
# which only the owner of the address reads.
#
# Passwords are hashed and compared by a worker (`R/accounts-worker.R`), since
# that is slow by design, and reach it wrapped in `secret()`. Links carry a
# random token of which the database keeps the SHA-256. They put it behind
# the # of the address, which browsers do not send to servers or to other
# sites, and opening one only shows a page: nothing happens until the
# person presses its button, so that a mail scanner that follows links
# does not use them up.
#______________________________________________________________________________


# Seconds a link works, by purpose.
account_token_ttl <- c(register = 86400, reset = 3600, email = 86400)

# The least characters a new password may have.
password_min <- 8L

# Wrong passwords within 15 minutes: for one account from one address, for
# one account from anywhere, and from one address for any account. The
# second keeps someone with many addresses from guessing on; it is higher so
# that it takes effort to lock the owner out with it.
signin_max_pair    <- 5L
signin_max_account <- 30L
signin_max_address <- 50L

# Emails to one address within an hour.
mail_max_address <- 5L


#______________________________________________________________________________
#' Is this an email address, as far as can be told by looking? Nothing that
#' could end a line or start another recipient in an email gets through.
#' @noRd
email_valid <- function (x) {
  is_scalar_character(x) && !is.na(x) && nchar(x) <= 254L &&
    grepl("^[A-Za-z0-9.!#$%&'*+/=?^_`{|}~-]{1,64}@[A-Za-z0-9-]{1,63}(\\.[A-Za-z0-9-]{1,63})+$", x)
}


#______________________________________________________________________________
#' A person's name in the one order atima keeps and shows: "First Middle
#' Last".
#'
#' Some people write, and older directories hold, "Smith, Daniel Patrick".
#' With a comma it is taken to be that, unless what follows is a suffix or a
#' degree ("Daniel Smith, PhD"), which stays at the end; after a single word
#' the same letters are a given name's ("Smith, JD"). What is added in
#' brackets is left out. A name without a comma is taken to be in order.
#' @param name A name, as it was typed.
#' @return The name, `""` if there is none.
#' @noRd
person_name <- function (name) {

  suffixes <- paste0(
    "^(jr|sr|ii|iii|iv|md|phd|dphil|pharmd|dvm|dds|dmd|drph|scd|edd|jd|rn|np|pa",
    "|ms|msc|bsc|mph|mhs|mba|mbbs)$" )

  name  <- gsub("[[:cntrl:]]+", " ", name)
  name  <- gsub("\\([^()]*\\)|\\[[^][]*\\]", " ", name)
  parts <- trimws(strsplit(name, ",", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]
  last  <- grepl(suffixes, gsub("[. ]", "", parts), ignore.case = TRUE)

  if (sum(!last) == 1 && !grepl(" ", parts[!last], fixed = TRUE)) last[] <- FALSE

  names <- parts[!last]
  if (length(names) > 1) names <- c(paste(names[[2]], names[[1]]), names[-(1:2)])

  gsub(" +", " ", paste(c(names, parts[last]), collapse = ", "))
}


#______________________________________________________________________________
#' The name and institution someone typed, as they are stored. Stops with a
#' 400 if they cannot be used.
#' @return `list(full_name, affiliation)`
#' @noRd
account_details <- function (full_name, affiliation) {

  full_name   <- substr(person_name(full_name), 1L, 100L)
  affiliation <- substr(trimws(gsub("[[:space:][:cntrl:]]+", " ", affiliation)), 1L, 100L)

  if (nchar(full_name)   < 2L) stop_user("Please enter your full name.")
  if (nchar(affiliation) < 2L) stop_user("Please enter your institution.")

  # What guests are called, and the site itself.
  if (grepl("^(guest|atima)\\b", full_name, ignore.case = TRUE, perl = TRUE))
    stop_user("A name cannot start with \"Guest\" or \"ATIMA\".")

  list(full_name = full_name, affiliation = affiliation)
}


#______________________________________________________________________________
#' Stop unless a new password may be used. Length is what makes a password
#' strong, so no mix of characters is asked for; those that everybody
#' tries first are refused.
#' @param password  Wrapped in `secret()`.
#' @noRd
password_check_new <- function (password, email) {

  text  <- reveal(password)
  lower <- tolower(text)
  email <- tolower(email)

  if (nchar(text) < password_min)
    stop_user("The password must have at least ", password_min, " characters.")

  if (lower %in% c(email, sub("@.*$", "", email)) || grepl("^(.)\\1*$", lower) || lower %in% common_passwords())
    stop_user("That password is too easy to guess. Please choose another.")

  invisible(TRUE)
}

#' The passwords people use most, in lower case: those long enough to pass
#' the limit on length. Read when first needed.
#' @noRd
common_passwords <- local({
  known <- NULL
  function () {
    if (is.null(known)) known <<- readRDS(system.file(package = "atima", "extdata", "common_passwords.rds", mustWork = TRUE))
    known
  }
})


#______________________________________________________________________________
#' The account with an email address.
#' @return `list(user_id, full_name, password)`, or `NULL`.
#' @noRd
account_find <- function (DB, email) {
  sql <- "SELECT user_id, full_name, password FROM users WHERE email = ? AND is_guest = 0 AND is_local = 0"
  db_query(DB, sql, "AFin1", list(email))
}

#' Can anybody sign in with this stored password? Not with none, nor with
#' the mark that an account has none yet (`inst/sql/020_accounts.sql`).
#' @noRd
password_usable <- function (hash) {
  is_scalar_character(hash) && !is.na(hash) && startsWith(hash, "$2")
}


#______________________________________________________________________________
#' Make an account.
#' @param profile  `list(full_name, affiliation)`
#' @param hash     From `password_hash()`.
#' @return Its user_id.
#' @noRd
account_create <- function (DB, email, profile, hash) {
  as.integer(db_insert(
    DB = DB, table = "users", err_code = "ACre1",
    email       = email,
    full_name   = profile[['full_name']],
    affiliation = profile[['affiliation']],
    password    = hash,
    is_guest    = FALSE ))
}


#______________________________________________________________________________
#' The limits that a password for `email` is checked under.
#' @noRd
signin_limits <- function (REQ, email) {
  account <- as.character(sha256(email))
  address <- REQ[['CLIENT']][['ip_address']] %||% ""
  limits  <- c(signin_max_pair, signin_max_account, signin_max_address)
  names(limits) <- c(
    paste0("signin:", account, ":", address),
    paste0("signin:", account),
    paste0("signin-from:", address) )
  limits
}


#______________________________________________________________________________
#' Count an email before it is sent. One network address may ask for as
#' many as it may start guests: a lecture room registers together.
#' @noRd
mail_charge <- function (REQ, email) {
  limits <- c(mail_max_address, REQ[['CONFIG']][['guests_per_hour']] %||% guests_per_hour_default)
  names(limits) <- c(
    paste0("mail:", as.character(sha256(email))),
    paste0("mail-from:", REQ[['CLIENT']][['ip_address']] %||% "") )
  attempts_charge(REQ[['DB']], limits, minutes = 60L, what = "requests for an email")
}


#______________________________________________________________________________
#' The response to a wrong password, or to a request that cannot be met.
#'
#' Returned, not raised: an error would undo the transaction the response
#' is built in.
#' @noRd
account_refused <- function (REQ, message, code = "wrong_credentials", status = 400L) {
  error_response(REQ = REQ, e = http_condition(status = status, message = message, code = code))
}


#______________________________________________________________________________
#' The name and institution an address had in an older installation, if it
#' had an account there.
#' @return `list(full_name, affiliation, label)`, or `NULL`.
#' @noRd
legacy_profile <- function (REQ, email) {
  for (source in REQ[['CONFIG']][['legacy']]) {
    profile <- legacy_lookup(source, "profile", email)
    if (!is.null(profile)) return (c(profile, list(label = source[['label']])))
  }
  NULL
}


#______________________________________________________________________________
# Links sent by email.
#______________________________________________________________________________


#______________________________________________________________________________
#' Make a link's token. An earlier one for the same purpose and address
#' stops working.
#' @param ...  Further columns of `account_tokens`.
#' @return The token.
#' @noRd
account_token_new <- function (DB, purpose, email, ...) {

  stopifnot(is_one_of(purpose, names(account_token_ttl)))

  account_token_drop(DB, email, purpose)

  token <- bearer_new()

  db_insert(
    DB = DB, table = "account_tokens", err_code = "ATkN1",
    token_sha   = bearer_sha(token),
    purpose     = purpose,
    email       = email,
    expires_utc = sql_time(Sys.time() + account_token_ttl[[purpose]]),
    ... )

  token
}


#______________________________________________________________________________
#' Look up a link's token. Stops with a 400 if it does not work (any more).
#' @param token     Wrapped in `secret()`.
#' @param purposes  What it may be for.
#' @noRd
account_token_find <- function (DB, token, purposes = names(account_token_ttl)) {

  sha   <- bearer_sha(reveal(token))
  sql   <- "SELECT * FROM account_tokens WHERE token_sha = ? AND expires_utc > ?"
  found <- if (!is.null(sha)) db_query(DB, sql, "ATkF1", list(sha, sql_time(Sys.time())))

  if (is.null(found) || !is_one_of(found[['purpose']], purposes))
    stop(http_condition(
      status  = 400L,
      message = "This link has expired, was used already, or was replaced by a newer one.",
      code    = "link_expired" ))

  found
}


#' Forget the links for an address, by purpose.
#' @noRd
account_token_drop <- function (DB, email, purposes) {
  for (purpose in purposes)
    db_query(DB, "DELETE FROM account_tokens WHERE purpose = ? AND email = ?", "ATkD1", list(purpose, email))
  invisible(NULL)
}


#' The address a link opens: a page of the app (`js/pages/signin.js`), with
#' the token.
#' @noRd
account_link <- function (REQ, page, token) {
  sprintf("%s/#/%s/%s", REQ[['CONFIG']][['public_url']], page, token)
}


#______________________________________________________________________________
#' What a link is for, so that its page can say so and name the address.
#' @return `list(purpose, email)`
#' @noRd
api_account_link <- function (REQ, token) {
  found <- account_token_find(REQ[['DB']], token)
  list(purpose = unbox(found[['purpose']]), email = unbox(found[['email']]))
}


#______________________________________________________________________________
# Signing in.
#______________________________________________________________________________


#______________________________________________________________________________
#' The answer when somebody has been signed in: the browser's new cookie.
#' The page then loads again and takes its session up (`js/account.js`).
#' @noRd
signed_in_response <- function (REQ, signed, created = FALSE, importing = 0L) {
  response(
    list(signed_in = unbox(TRUE), created = unbox(created), importing = unbox(as.integer(importing))),
    header('Cache-Control' = "no-store"),
    auth_cookie(REQ, signed[['auth_token']], REQ[['CONFIG']][['signin_ttl']]) )
}


#______________________________________________________________________________
#' Sign in with an email address and a password, of an account here or of
#' one in an older installation.
#'
#' Whoever has an account here can only use the password it has here. The
#' same password is tried on the older installation as well, as long as that
#' has projects of theirs that never came over: if it still opens them, they
#' are imported without asking.
#'
#' @return `list(signed_in, created, importing)` with the auth cookie:
#'         `created` if the account was made just now from an old one, and
#'         `importing` the number of projects on their way.
#' @noRd
api_sign_in <- function (REQ, email, password) {

  DB      <- REQ[['DB']]
  config  <- REQ[['CONFIG']]
  charge  <- attempts_charge(DB, signin_limits(REQ, email))
  user    <- account_find(DB, email)
  usable  <- password_usable(user[['password']])
  sources <- if (usable) legacy_pending(REQ, user[['user_id']], email) else config[['legacy']]

  finish <- function (result) {

    if (!isTRUE(result[['verified']]))
      return (account_refused(REQ, "That email address and password do not match an account."))

    # The account may have changed while the worker was busy.
    now <- account_find(DB, email)
    if (!identical(now[['user_id']], user[['user_id']]) || !identical(now[['password']], user[['password']]))
      return (account_refused(REQ, "This account was changed a moment ago. Please try again.", NULL, 409L))

    attempts_settle(DB, charge)

    created <- is.null(user)
    user_id <- user[['user_id']]

    # An old password that is right becomes the password of the account here.
    if (!usable) {
      if (created) { user_id <- account_create(DB, email, result[['profile']], result[['hash']])
      } else       { db_update(DB, "users", user_id, "ASIn1", password = result[['hash']]) }
      log_event("info", "legacy_account", user_id = user_id, source = result[['source']], created = created)
    }

    signed    <- sign_in(REQ, user_id)
    importing <- 0L

    if (!is.null(result[['source']]))
      importing <- legacy_start_auto(REQ, user_id, email, password, result)

    # Projects that this password does not open are offered instead.
    if (importing == 0L)
      legacy_offer_note(REQ, signed[['auth_token_id']], user_id, email)

    signed_in_response(REQ, signed, created, importing)
  }

  job(
    fn     = "work_sign_in",
    args   = list(
      ctx      = worker_ctx(config),
      hash     = if (usable) secret(user[['password']]),
      sources  = lapply(unname(sources), `[`, c("id", "path", "format")),
      email    = email,
      password = password ),
    finish = finish,
    urgent = TRUE )
}


#______________________________________________________________________________
# Registering.
#______________________________________________________________________________


#______________________________________________________________________________
#' Register: keep the details, and send a link to the address.
#' @return `list(sent = TRUE)`, whether or not the address has an account.
#' @noRd
api_account_register <- function (REQ, email, full_name, affiliation, password) {

  DB      <- REQ[['DB']]
  details <- account_details(full_name, affiliation)

  password_check_new(password, email)
  mail_charge(REQ, email)

  # Hashed in every case, so that the time it takes says nothing.
  job(
    fn     = "work_password_hash",
    args   = list(ctx = worker_ctx(REQ[['CONFIG']]), password = password),
    urgent = TRUE,
    finish = function (result) {

      # What was typed is not repeated in the message: anybody can have it
      # sent to anybody, and must not get to write in it.
      if (!is.null(account_find(DB, email))) {

        token <- account_token_new(DB, "reset", email)
        mail_later(REQ, email, "You already have an ATIMA account", c(
          "Somebody, probably you, asked for an ATIMA account with this email address. There is one already, so nothing was changed.",
          "Sign in with the password it has. If you have forgotten it, choose a new one with this link, which works for one hour:",
          account_link(REQ, "reset", token),
          "If it was not you, you can ignore this message." ))

      } else {

        token <- account_token_new(
          DB, "register", email,
          full_name = details[['full_name']], affiliation = details[['affiliation']], password = result[['hash']] )

        old <- legacy_profile(REQ, email)
        mail_later(REQ, email, "Confirm your ATIMA account", c(
          "Welcome to ATIMA. To finish making your account, open this link and enter the password you chose. It works for one day:",
          account_link(REQ, "verify", token),
          if (!is.null(old)) sprintf(paste(
            "This address also has an account in %s. If you remember its password, you do not need to finish this one: sign in",
            "with the old password, and your account and your projects are brought over."), old[['label']]),
          "If you did not ask for an account, ignore this message and none is made." ))
      }

      list(sent = unbox(TRUE))
    })
}


#______________________________________________________________________________
#' Finish registering: the link was opened, and the password typed again.
#' Signs the person in.
#' @return As `api_sign_in()`.
#' @noRd
api_account_verify <- function (REQ, token, password) {

  DB     <- REQ[['DB']]
  found  <- account_token_find(DB, token, "register")
  email  <- found[['email']]
  charge <- attempts_charge(DB, signin_limits(REQ, email))

  job(
    fn     = "work_password_check",
    args   = list(ctx = worker_ctx(REQ[['CONFIG']]), hash = secret(found[['password']]), password = password),
    urgent = TRUE,
    finish = function (result) {

      if (!isTRUE(result[['verified']]))
        return (account_refused(REQ, "That is not the password you chose when you registered."))

      # It may have been used in another tab meanwhile.
      account_token_find(DB, token, "register")
      attempts_settle(DB, charge)
      account_token_drop(DB, email, "register")

      if (!is.null(account_find(DB, email)))
        return (account_refused(REQ, "This address has an account already. Please sign in.", NULL, 409L))

      user_id <- account_create(DB, email, found, found[['password']])
      log_event("info", "account_created", user_id = user_id)

      signed <- sign_in(REQ, user_id)
      legacy_offer_note(REQ, signed[['auth_token_id']], user_id, email)

      signed_in_response(REQ, signed, created = TRUE)
    })
}


#______________________________________________________________________________
# A forgotten password.
#______________________________________________________________________________


#______________________________________________________________________________
#' Send a link with which a new password can be set.
#'
#' An address that only has an account in an older installation gets one
#' too: the link makes its account here, with the old name and institution.
#' Its projects stay locked, since only the old password opens them, and the
#' message says so.
#' @return `list(sent = TRUE)`, whether or not the address has an account.
#' @noRd
api_account_forgot <- function (REQ, email) {

  DB <- REQ[['DB']]

  mail_charge(REQ, email)

  user <- account_find(DB, email)
  old  <- legacy_profile(REQ, email)

  if (!is.null(user) || !is.null(old)) {

    token  <- account_token_new(DB, "reset", email)
    link   <- account_link(REQ, "reset", token)
    ignore <- "If you did not ask for this, ignore this message: nothing is changed."

    mail_later(REQ, email, "Choose a new ATIMA password", if (!is.null(user)) c(
      "To choose a new password for your ATIMA account, open this link. It works for one hour:", link, ignore
    ) else c(
      sprintf(paste(
        "You have an account in %s, and have not used it here yet. If you remember its password, sign in with it: your",
        "account and your projects are then brought over."), old[['label']]),
      paste(
        "If you do not, you can still have your account, but without its projects for now: they are encrypted with the old",
        "password, and nobody can open them without it. Choose a new password with this link, which works for one hour:"),
      link,
      "Should you remember the old password later, \"Import older projects\" in your account's menu brings the projects over.",
      ignore ))
  }

  list(sent = unbox(TRUE))
}


#______________________________________________________________________________
#' Set a new password with a link from an email. Every browser and AI app
#' that was signed in is signed out, and this browser is signed in.
#' @return As `api_sign_in()`.
#' @noRd
api_account_reset <- function (REQ, token, password) {

  DB    <- REQ[['DB']]
  email <- account_token_find(DB, token, "reset")[['email']]

  password_check_new(password, email)

  job(
    fn     = "work_password_hash",
    args   = list(ctx = worker_ctx(REQ[['CONFIG']]), password = password),
    urgent = TRUE,
    finish = function (result) {

      account_token_find(DB, token, "reset")

      user    <- account_find(DB, email)
      created <- is.null(user)

      if (created) {

        profile <- legacy_profile(REQ, email)
        if (is.null(profile)) stop_not_found("This account no longer exists.")
        user_id <- account_create(DB, email, profile, result[['hash']])

      } else {

        user_id <- user[['user_id']]
        db_update(DB, "users", user_id, "ARes1", password = result[['hash']])
        # This browser's own tabs, if it was signed in, go on (`sign_in()`).
        account_sign_out_all(DB, user_id, except = REQ[['SESSION']][['auth_token_id']])
        db_query(DB, "DELETE FROM app_grants WHERE user_id = ?", "ARes2", list(user_id))
      }

      account_token_drop(DB, email, c("reset", "register"))

      # Whoever was locked out by wrong guesses is let in.
      account <- paste0("signin:", as.character(sha256(email)))
      db_query(DB, "DELETE FROM attempts WHERE subject = ? OR subject LIKE ?", "ARes3", list(account, paste0(account, ":%")))

      log_event("info", "password_reset", user_id = user_id, created = created)

      signed <- sign_in(REQ, user_id)
      legacy_offer_note(REQ, signed[['auth_token_id']], user_id, email)

      signed_in_response(REQ, signed, created = created)
    })
}


#______________________________________________________________________________
#' Sign a person out in every browser, except the one with auth token
#' `except`.
#' @noRd
account_sign_out_all <- function (DB, user_id, except = -1L) {
  sql <- "SELECT auth_token_id FROM auth_tokens WHERE user_id = ? AND auth_token_id <> ?"
  for (auth_token_id in db_query(DB, sql, "ASOA1", list(user_id, except)))
    auth_token_revoke(DB, auth_token_id)
  invisible(NULL)
}


#______________________________________________________________________________
# The signed-in person's own account.
#______________________________________________________________________________


#______________________________________________________________________________
#' The signed-in user's own details, for the account menu and page.
#' @return `list(full_name, affiliation, email, has_password)`.
#'         `has_password` is `FALSE` for an account from before atima kept
#'         passwords, which has yet to be given one by email.
#' @noRd
api_account_details <- function (REQ) {
  sql <- "SELECT full_name, affiliation, email, password FROM users WHERE user_id = ?"
  res <- as.list(db_query(REQ[['DB']], sql, "AADeta1", list(REQ[['SESSION']][['user_id']]), simplify = FALSE))
  c(
    lapply(res[c("full_name", "affiliation", "email")], unbox),
    list(has_password = unbox(password_usable(res[['password']]))) )
}


#______________________________________________________________________________
#' Change one's name and institution.
#' @return As `api_account_details()`.
#' @noRd
api_account_update <- function (REQ, full_name, affiliation) {

  details <- account_details(full_name, affiliation)

  db_update(
    DB = REQ[['DB']], table = "users", id = REQ[['SESSION']][['user_id']], err_code = "AUpd1",
    full_name = details[['full_name']], affiliation = details[['affiliation']] )

  api_account_details(REQ)
}


#______________________________________________________________________________
#' The signed-in user's row, with the check of their password counted, for
#' the two changes that ask for it.
#' @return `list(user, charge)`
#' @noRd
account_own <- function (REQ) {

  DB   <- REQ[['DB']]
  sql  <- "SELECT user_id, email, password FROM users WHERE user_id = ?"
  user <- db_query(DB, sql, "AOwn1", list(REQ[['SESSION']][['user_id']]), req1 = TRUE)

  if (!password_usable(user[['password']]))
    stop_user("This account has no password yet. Have a link sent to you to choose one.")

  list(user = user, charge = attempts_charge(DB, signin_limits(REQ, user[['email']])))
}


#______________________________________________________________________________
#' Change one's password. Other browsers are signed out; AI apps stay
#' connected.
#' @return `list(changed = TRUE)`
#' @noRd
api_account_password <- function (REQ, password, new_password) {

  DB   <- REQ[['DB']]
  own  <- account_own(REQ)
  user <- own[['user']]

  password_check_new(new_password, user[['email']])

  job(
    fn     = "work_password_check",
    args   = list(
      ctx = worker_ctx(REQ[['CONFIG']]), hash = secret(user[['password']]), password = password,
      new_password = new_password ),
    urgent = TRUE,
    finish = function (result) {

      if (!isTRUE(result[['verified']]))
        return (account_refused(REQ, "That is not your current password."))

      attempts_settle(DB, own[['charge']])
      db_update(DB, "users", user[['user_id']], "APwd1", password = result[['hash']])
      account_sign_out_all(DB, user[['user_id']], except = REQ[['SESSION']][['auth_token_id']])
      account_token_drop(DB, user[['email']], "reset")

      log_event("info", "password_changed", user_id = user[['user_id']])

      mail_later(REQ, user[['email']], "Your ATIMA password was changed", c(
        "The password of your ATIMA account was changed just now, and your other browsers were signed out.",
        "If that was not you, choose a new password at once, with \"Forgot your password?\" where you sign in." ))

      list(changed = unbox(TRUE))
    })
}


#______________________________________________________________________________
#' Ask for another email address. The account keeps its present one until
#' the link sent to the new one is opened.
#' @return `list(sent = TRUE)`, whether or not the address is free.
#' @noRd
api_account_email <- function (REQ, email, password) {

  DB   <- REQ[['DB']]
  own  <- account_own(REQ)
  user <- own[['user']]

  if (identical(email, user[['email']]))
    stop_user("That is the address your account has now.")

  mail_charge(REQ, email)

  job(
    fn     = "work_password_check",
    args   = list(ctx = worker_ctx(REQ[['CONFIG']]), hash = secret(user[['password']]), password = password),
    urgent = TRUE,
    finish = function (result) {

      if (!isTRUE(result[['verified']]))
        return (account_refused(REQ, "That is not your current password."))

      attempts_settle(DB, own[['charge']])

      if (is.null(account_find(DB, email))) {
        token <- account_token_new(DB, "email", email, user_id = user[['user_id']])
        mail_later(REQ, email, "Confirm your new email address for ATIMA", c(
          "To use this address for your ATIMA account, open this link. It works for one day:",
          account_link(REQ, "verify", token),
          "If you did not ask for this, ignore this message." ))
      } else {
        mail_later(REQ, email, "Your email address at ATIMA", c(
          paste(
            "Somebody, probably you, asked to use this address for an ATIMA account. It has an account of its own already,",
            "so nothing was changed." ),
          "If it was not you, you can ignore this message." ))
      }

      list(sent = unbox(TRUE))
    })
}


#______________________________________________________________________________
#' Confirm a new email address: the link was opened. The old address is
#' told.
#' @return `list(email)`
#' @noRd
api_account_verify_email <- function (REQ, token) {

  DB    <- REQ[['DB']]
  found <- account_token_find(DB, token, "email")
  email <- found[['email']]
  old   <- db_query(DB, "SELECT email FROM users WHERE user_id = ?", "AVEm1", list(found[['user_id']]))

  if (!is.null(account_find(DB, email)))
    stop_http(409L, "This address has an account of its own already.")

  db_update(DB, "users", found[['user_id']], "AVEm2", email = email)
  account_token_drop(DB, email, c("email", "register", "reset"))

  log_event("info", "email_changed", user_id = found[['user_id']])

  if (email_valid(old)) {

    # A link that went to the old address must not open this account.
    account_token_drop(DB, old, "reset")

    contact <- REQ[['CONFIG']][['contact']]
    mail_later(REQ, old, "Your ATIMA account has a new email address", c(
      "Your ATIMA account now has another email address, which you sign in with from now on. This one is no longer used.",
      paste0("If that was not you, contact whoever runs this server", if (!is.null(contact)) paste0(" (", contact, ")"), " at once.") ))
  }

  list(email = unbox(email))
}
