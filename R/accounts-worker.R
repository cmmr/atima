#______________________________________________________________________________
# The worker's side of accounts (see `R/accounts.R`): hashing and comparing
# passwords, which takes a quarter of a second by design.
#
# The hash is bcrypt's. bcrypt reads no more than 72 bytes, so it is given
# the SHA-256 of the password, with a prefix of atima's own: without that, a
# plain SHA-256 stolen from some other site could be tried here without
# knowing the password. (The hashes of atima 2, which were bcrypt of the
# password itself, are only ever checked by `R/legacy-atima2.R`.)
#
# 'bcrypt' is called by its full name and not imported, so that it is loaded
# only here, after 'openssl' and 'curl': the other way round has crashed R.
#______________________________________________________________________________


# bcrypt's cost: each step up doubles the work. It is part of the hash, so
# raising it later leaves existing passwords working.
password_rounds <- 12L


#' What bcrypt is given for a password.
#' @noRd
password_digest <- function (text) {
  as.character(sha256(paste0("atima\n", enc2utf8(text))))
}

#' Hash a password for storing.
#' @param text  The password itself.
#' @noRd
password_hash <- function (text) {
  bcrypt::hashpw(password_digest(text), bcrypt::gensalt(password_rounds))
}

#' Does a password match a stored hash?
#' @noRd
password_matches <- function (text, hash) {
  password_usable(hash) && isTRUE(bcrypt::checkpw(password_digest(text), hash))
}


#______________________________________________________________________________
#' Hash a new password.
#' @return `list(hash)`
#' @noRd
work_password_hash <- function (ctx, password) {
  worker_init(ctx)
  list(hash = password_hash(reveal(password)))
}


#______________________________________________________________________________
#' Check a password and, if it is right and there is to be a new one, hash
#' that.
#' @param hash,password,new_password  Wrapped in `secret()`.
#' @return `list(verified, hash)`
#' @noRd
work_password_check <- function (ctx, hash, password, new_password = NULL) {
  worker_init(ctx)
  verified <- password_matches(reveal(password), reveal(hash))
  list(
    verified = verified,
    hash     = if (verified && !is.null(new_password)) password_hash(reveal(new_password)) )
}


#______________________________________________________________________________
#' Check an email address and password, here and in older installations.
#'
#' @param hash     The account's stored hash, as a `secret()`; `NULL` if the
#'                 address has no account here that can be signed in to.
#' @param sources  Older installations to try, `list(id, path, format)`
#'                 each. With `hash`, they are only tried once the password
#'                 has proved right here.
#' @return `list(verified)`. If an older installation took the password,
#'         also `source` (its id), `projects` (as `work_legacy_list()`
#'         gives them, empty if they cannot be unlocked) and, where there
#'         was no `hash`, `profile` and the `hash` to store.
#' @noRd
work_sign_in <- function (ctx, hash, sources, email, password) {

  worker_init(ctx)

  text <- reveal(password)
  ours <- !is.null(hash)

  if (ours && !password_matches(text, reveal(hash)))
    return (list(verified = FALSE))

  for (source in sources) {

    # An old database that cannot be read is no reason to keep someone out
    # who has an account here.
    found <- tryCatch(
      expr             = legacy_account(source, email, password),
      atima_http_error = function (e) if (ours) list(verified = FALSE) else stop(e) )

    if (!isTRUE(found[['verified']])) next

    return (c(
      list(verified = TRUE, source = source[['id']], projects = found[['projects']]),
      if (!ours) list(profile = found[['profile']], hash = password_hash(text)) ))
  }

  # The same time for an address nobody has as for a wrong password. (An
  # older installation sees to that itself; see `atima2_verify()`.)
  if (!ours && length(sources) == 0) password_hash(text)

  list(verified = ours)
}
