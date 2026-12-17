#______________________________________________________________________________
# Limits on guessing passwords and on sending email.
#
# Each try is a row of `attempts`, under one or more subjects: the account
# that was tried, the network address it came from, and so on. A subject is
# a kind and an id; an email address appears in it only as a hash. A subject
# that has used up its tries within the window is refused until the oldest
# of them is forgotten.
#______________________________________________________________________________


#______________________________________________________________________________
#' Count a try before it is made.
#'
#' Called by a handler, whose transaction is committed before the worker
#' starts, so the count stands whatever becomes of the job.
#' `attempts_settle()` takes it back once the password has proved right.
#' Counting first also means that many requests sent at once cannot each see
#' a clean record.
#'
#' @param limits   The most tries per subject: `c(<subject> = <number>)`.
#' @param minutes  The length of the window.
#' @param what     What there has been too much of, for the message.
#' @return The ids of the rows that were added. Stops with a 429 if a
#'         subject has used up its tries.
#' @noRd
attempts_charge <- function (DB, limits, minutes = 15L, what = "wrong passwords") {

  db_query(DB, "DELETE FROM attempts WHERE attempt_utc < datetime('now', '-1 day')", "ACha1")

  window <- sprintf("-%i minutes", as.integer(minutes))

  for (subject in names(limits)) {

    sql  <- "SELECT attempt_utc FROM attempts WHERE subject = ? AND attempt_utc > datetime('now', ?) ORDER BY attempt_utc"
    past <- db_query(DB, sql, "ACha2", list(subject, window), simplify = FALSE)
    most <- as.integer(limits[[subject]])

    if (nrow(past) >= most) {
      # Another try is possible once the oldest that counts is forgotten.
      oldest <- past[['attempt_utc']][[nrow(past) - most + 1L]]
      wait   <- minutes - as.numeric(difftime(Sys.time(), oldest, units = "mins"))
      wait   <- max(1L, as.integer(ceiling(wait)))
      stop_http(429L, sprintf(
        "Too many %s. Please wait %i minute%s and try again.", what, wait, if (wait == 1) "" else "s" ))
    }
  }

  vapply(names(limits), FUN.VALUE = numeric(1), function (subject) {
    as.numeric(db_query(DB, "INSERT INTO attempts (subject) VALUES (?)", "ACha3", list(subject))) })
}


#______________________________________________________________________________
#' Take back the count of a try that found the password right.
#' @noRd
attempts_settle <- function (DB, charge) {
  for (id in charge)
    db_query(DB, "DELETE FROM attempts WHERE attempt_id = ?", "ASet1", list(id))
  invisible(NULL)
}


#______________________________________________________________________________
#' How many tries a subject has left.
#' @noRd
attempts_left <- function (DB, subject, most, minutes = 15L) {
  sql  <- "SELECT COUNT(*) FROM attempts WHERE subject = ? AND attempt_utc > datetime('now', ?)"
  used <- db_query(DB, sql, "ALef1", list(subject, sprintf("-%i minutes", as.integer(minutes))))
  max(0L, as.integer(most) - as.integer(used))
}
