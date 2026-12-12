#______________________________________________________________________________
# A person's preferences: how the app behaves for them, kept with their
# account (`user_prefs`, inst/sql/019_user_prefs.sql), a guest's too, and
# sent with the session (`PREFS`), so that the first page drawn uses them.
# The browser keeps a copy, which a person who has none of a preference on
# the server gives it once (js/prefs.js).
#
# Each preference has its rules here: anything else is refused when it is
# written, and left out when it is read.
#______________________________________________________________________________


#' The preferences and the check of each: a function of the value that
#' returns it (as it is kept) or stops with what is wrong.
#' @noRd
pref_rules <- list(

  # The size every plot takes, set by hand (CSS pixels and the text's
  # scale), or none: fitted to its box.
  plot_size = function (x) {
    if (is.null(x) || length(x) == 0) return (NULL)
    if (!is.list(x) || !all(c("w", "h") %in% names(x))) stop("must be a width and a height")
    w <- pref_number(x[['w']], 150, 4000, "width")
    h <- pref_number(x[['h']], 150, 4000, "height")
    z <- if (is.null(x[['z']])) 1 else pref_number(x[['z']], 0.25, 4, "text scale")
    list(w = unbox(round(w)), h = unbox(round(h)), z = unbox(round(z, 2)))
  },

  # A figure's download: its format and, for a raster, its resolution.
  download = function (x) {
    if (!is.list(x) || !is_one_of(x[['format']], c("png", "tiff", "svg", "pdf")))
      stop("must name a format: png, tiff, svg or pdf")
    dpi <- x[['dpi']] %||% 300
    if (!is.numeric(dpi) || length(dpi) != 1 || !dpi %in% c(300, 600)) stop("has a resolution that is not 300 or 600 dpi")
    list(format = unbox(x[['format']]), dpi = unbox(as.integer(dpi)))
  },

  # What a page does when a column chosen there differs from a role's.
  ask_roles = function (x) {
    if (!is_one_of(x, c("ask", "always", "never"))) stop("must be ask, always or never")
    unbox(x)
  },

  # How much of a figure's description shows: 1, a line; 2, all of it.
  plot_about = function (x) {
    if (!is.numeric(x) || length(x) != 1 || !x %in% c(1, 2)) stop("must be 1 or 2")
    unbox(as.integer(x))
  },

  # Whether the Report shows the results tried and not kept.
  report_tried = function (x) {
    if (!is.logical(x) || length(x) != 1 || is.na(x)) stop("must be true or false")
    unbox(x)
  },

  # The export chosen last.
  export = function (x) {
    if (!is_scalar_character(x) || !grepl("^[a-z0-9-]{1,40}$", x)) stop("must be an export's id")
    unbox(x)
  },

  # The plot last viewed on each page: "<step>/<type>", by page.
  last_plot = function (x) {
    if (length(x) == 0) return (structure(list(), names = character(0)))
    if (!is.list(x) || is.null(names(x))) stop("must be a plot by page")
    if (length(x) > 300) stop("has more than 300 pages")
    ok <- vapply(names(x), function (p) grepl("^[a-z0-9-]{1,60}$", p) && is_scalar_character(x[[p]]) &&
                   grepl("^[A-Za-z0-9_.-]{1,60}/[A-Za-z0-9_.-]{1,60}$", x[[p]]), logical(1))
    if (!all(ok)) stop("has a page or a plot that is not one")
    lapply(x, unbox)
  },

  # "Don't ask again" to the import offered at sign-in (`R/legacy.R`).
  legacy_offer = function (x) {
    if (!identical(x, "never")) stop("must be never")
    unbox(x)
  },

  # How many rows of recent pages show under the page.
  recent_rows = function (x) {
    if (!is.numeric(x) || length(x) != 1 || !x %in% 0:6) stop("must be a whole number from 0 to 6")
    unbox(as.integer(x))
  } )


#' A number in a range, or stop.
#' @noRd
pref_number <- function (x, lo, hi, what) {
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x < lo || x > hi)
    stop("has a ", what, " that is not a number from ", lo, " to ", hi)
  as.numeric(x)
}


#' A preference's value as it is kept, or an error that says what is wrong.
#' @noRd
pref_check <- function (key, value) {
  if (!is_one_of(key, names(pref_rules))) stop_user("There is no preference '", log_truncate(key, 40L), "'.")
  tryCatch(pref_rules[[key]](value), error = function (e) stop_user("The preference '", key, "' ", conditionMessage(e), "."))
}


#' A person's preferences, by key: those whose values still pass their
#' rules. A JSON object, `{}` when there are none.
#' @noRd
prefs_of <- function (DB, user_id) {
  out <- structure(list(), names = character(0))
  if (is.null(user_id) || length(user_id) == 0 || is.na(user_id)) return (out)
  rows <- db_query(DB, "SELECT key, value FROM user_prefs WHERE user_id = ? ORDER BY key", "Pref1", list(user_id), simplify = FALSE)
  for (i in seq_len(nrow(rows))) {
    key <- rows[i, 'key']
    v   <- tryCatch(pref_check(key, fromJSON(rows[i, 'value'], simplifyVector = TRUE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)),
                    error = function (e) NULL)
    if (!is.null(v)) out[[key]] <- v
  }
  out
}


#______________________________________________________________________________
#' Keep one of the caller's preferences; `null` (or nothing) takes it away.
#' @param key    A preference (`pref_rules`).
#' @param value  Its value (JSON).
#' @return list(prefs): all of them, as `prefs_of()`.
#' @noRd
api_prefs_set <- function (REQ, key, value = NULL) {

  DB      <- REQ[['DB']]
  user_id <- REQ[['SESSION']][['user_id']]
  if (is.null(user_id) || is.na(user_id)) stop_user("This session has no person to keep preferences for.")

  # Nothing (`null`, or an empty list or object) takes it away.
  kept <- if (length(value) == 0) NULL else pref_check(key, value)
  if (!is_one_of(key, names(pref_rules))) stop_user("There is no preference '", log_truncate(key, 40L), "'.")

  if (is.null(kept))
    db_query(DB, "DELETE FROM user_prefs WHERE user_id = ? AND key = ?", "Pref2", list(user_id, key))
  else
    db_query(DB, paste(
      "INSERT INTO user_prefs (user_id, key, value) VALUES (?, ?, ?)",
      "ON CONFLICT (user_id, key) DO UPDATE SET value = excluded.value, updated_utc = CURRENT_TIMESTAMP" ),
      "Pref3", list(user_id, key, as.character(toJSON(kept, auto_unbox = TRUE, null = "null"))))

  list(prefs = prefs_of(DB, user_id))
}
