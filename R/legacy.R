#______________________________________________________________________________
# Importing projects from an older atima.
#
# An administrator converts the old installation's database to a file
# (`legacy_convert()`) and names that file when starting the server
# (`run(legacy = )`). Projects then come over in two ways:
#
#  * By themselves. Someone who signs in here with the email address and
#    password of their old account gets an account here (`api_sign_in()` in
#    `R/accounts.R`), and their projects are imported in the background
#    (`legacy_start_auto()`).
#  * By hand. Someone who is signed in (or the local user) chooses the old
#    installation, types the email address and password they had there, and
#    picks the projects to bring over.
#
# What happens where:
#
#  * This file is the main process's part: the settings, the routes, the
#    limit on wrong passwords, the batches that import in the background,
#    and the database rows of an imported project.
#  * `R/legacy-worker.R` and the adapters (`R/legacy-atima2.R`) run in a
#    worker. Only there is the password checked and anything decrypted, and
#    only there is the old database read, but for what needs no password
#    (`legacy_lookup()`): the ids of the projects of the signed-in person's
#    own address, to offer an import, and the name and institution of an
#    address, for an account that is made here.
#
# The old password is needed for every project, because atima 2 encrypted
# each one with keys that only the password unlocks. It is held in memory,
# for the length of a request or of a running import, and is never written
# to the database, the log or a file: it travels as a `secret()`, which
# neither prints nor deparses its contents.
#
# Importing twice makes no copy. `legacy_imports` remembers which old
# project became which new one. The first person to import a project gets
# it with the level they had (editor or viewer); anyone else who could open
# the old project and imports it later is added to that same project with
# their old level. That is how sharing carries over, although nobody exists
# here until they have signed in. `legacy_seen` remembers what was brought
# over for a person, so that what they deleted since does not come back the
# next time they sign in; by hand they can still import it again.
#______________________________________________________________________________


# Checks of an old password that may fail within `legacy_window` minutes,
# for one signed-in user and, separately, for one old account.
legacy_max_attempts <- 5L
legacy_window       <- 15L


#______________________________________________________________________________
#' Wrap a value that must not appear in a log, an error or a call stack.
#'
#' The value sits in an environment, which prints and deparses as
#' `<environment>` and still travels to a worker with a job's arguments.
#' @noRd
secret <- function (value) {
  env <- new.env(parent = emptyenv())
  env[['value']] <- value
  structure(env, class = "atima_secret")
}

#' The value inside a `secret()`.
#' @noRd
reveal <- function (x) {
  stopifnot(inherits(x, "atima_secret"))
  get("value", envir = x, inherits = FALSE)
}


#______________________________________________________________________________
#' Read the `legacy` setting of `run()`.
#'
#' @param x  A named character vector `c(<label> = <file>)`, or one string
#'           of `<label>=<file>` entries separated by `;` (the form the
#'           `ATIMA_LEGACY` environment variable takes), or `NULL`.
#' @return A named character vector of file paths.
#' @noRd
legacy_setting <- function (x) {

  if (is.null(x) || length(x) == 0) return (character(0))

  if (!is.character(x) || anyNA(x))
    stop("'legacy' must be a named character vector of files, c(<label> = <file>).")

  if (is.null(names(x)) && length(x) == 1) {
    entries <- trimws(strsplit(x, ";", fixed = TRUE)[[1]])
    entries <- entries[nzchar(entries)]
    cut     <- regexpr("=", entries, fixed = TRUE)
    if (any(cut < 2))
      stop("'legacy' must be '<label>=<file>' entries separated by ';'.")
    x <- stats::setNames(trimws(substring(entries, cut + 1)), trimws(substr(entries, 1, cut - 1)))
  }

  labels <- names(x)

  if (is.null(labels) || any(!nzchar(labels)) || any(nchar(labels) > 60) || anyDuplicated(labels))
    stop("Each 'legacy' file needs a label of its own, of at most 60 characters.")

  x
}


#______________________________________________________________________________
#' Check the files named by the `legacy` setting and describe each one.
#'
#' @param files  What `legacy_setting()` returned.
#' @return A list, named by source id, of `list(id, label, path, format)`.
#'         Stops with a message for the administrator if a file is missing,
#'         was not made by `legacy_convert()`, or needs a package that is
#'         not installed.
#' @noRd
legacy_register <- function (files) {

  sources <- list()

  for (label in names(files)) {

    path <- normalizePath(files[[label]], winslash = "/", mustWork = FALSE)

    if (!file.exists(path) || dir.exists(path))
      stop("The legacy file for '", label, "' does not exist: ", path)

    meta <- tryCatch(legacy_meta(path), error = function (e) NULL)

    adapter <- legacy_adapters()[[meta[['format']] %||% ""]]

    if (is.null(adapter) || !is_scalar_character(meta[['source_id']]))
      stop("The legacy file for '", label, "' was not made by atima::legacy_convert(): ", path)

    if (!has_package(adapter[['needs']]))
      stop(
        "Importing from '", label, "' needs the '", adapter[['needs']], "' package. ",
        "Install it with install.packages(\"", adapter[['needs']], "\") and start the server again." )

    id <- meta[['source_id']]

    if (hasName(sources, id))
      stop("The legacy files for '", sources[[id]][['label']], "' and '", label, "' come from the same installation. Name only the newest.")

    sources[[id]] <- list(id = id, label = label, path = path, format = meta[['format']])
  }

  sources
}


#______________________________________________________________________________
#' What a converted file says about itself.
#' @return A named list: `format`, `source_id`, `converted_utc`.
#' @noRd
legacy_meta <- function (path) {
  con <- legacy_open(path)
  on.exit(dbDisconnect(con), add = TRUE)
  meta <- dbGetQuery(con, "SELECT key, value FROM meta")
  stats::setNames(as.list(meta[['value']]), meta[['key']])
}


#______________________________________________________________________________
#' The legacy source a request names.
#' @noRd
legacy_source <- function (REQ, source) {
  found <- REQ[['CONFIG']][['legacy']][[source]]
  if (is.null(found)) stop_not_found("That older installation is not available on this server.")
  found
}


#______________________________________________________________________________
#' Count a check of an old password before it is made (`attempts_charge()`):
#' against the user who asks, and against the old account.
#' @return What `attempts_settle()` takes.
#' @noRd
legacy_charge <- function (DB, user_id, source, email) {
  account <- as.character(sha256(paste(source[['id']], tolower(trimws(email)), sep = "\n")))
  limits  <- stats::setNames(
    rep(legacy_max_attempts, 2L),
    c(paste0("user:", user_id), paste0("account:", account)) )
  attempts_charge(DB, limits, legacy_window)
}


#______________________________________________________________________________
#' The response to a wrong email address or password.
#'
#' Returned, not raised: an error would undo the transaction the response
#' is built in, and this one has nothing to undo. The same words answer an
#' unknown address and a wrong password.
#' @noRd
legacy_refused <- function (REQ, source) {

  left <- attempts_left(
    REQ[['DB']], paste0("user:", REQ[['SESSION']][['user_id']]), legacy_max_attempts, legacy_window )

  error_response(REQ = REQ, e = http_condition(
    status  = 400L,
    code    = "wrong_credentials",
    message = paste0(
      "That email address and password do not match an account in ", source[['label']], ". ",
      if (left == 0) { sprintf("Please wait %i minutes before trying again.", legacy_window)
      } else         { sprintf("You can try %i more time%s.", left, if (left == 1) "" else "s") } )))
}


#______________________________________________________________________________
#' The project an old project was imported as, if it was. A project that
#' has since been deleted does not count: importing again makes a new one.
#' @return A project_id or `NULL`.
#' @noRd
legacy_imported <- function (DB, source, old_project) {
  sql <- paste0(
    "SELECT project_id FROM legacy_imports JOIN projects USING (project_id)",
    " WHERE source = ? AND old_project = ? AND deleted_utc IS NULL" )
  db_query(DB, sql, "LImp1", list(source[['id']], old_project))
}


#______________________________________________________________________________
#' The older installations this server can import from, and the caller's
#' own email address, to start the form with (it may not be the one they
#' used there, so it can be changed).
#' @return list(sources = list(list(id, label)), email); `email` is left
#'         out when the account has none.
#' @noRd
api_legacy_sources <- function (REQ) {
  sources <- unname(REQ[['CONFIG']][['legacy']])
  email   <- db_query(REQ[['DB']], "SELECT email FROM users WHERE user_id = ?", "ALSrc1", list(REQ[['SESSION']][['user_id']]))
  c(
    list(sources = lapply(sources, function (s) list(id = unbox(s[['id']]), label = unbox(s[['label']])))),
    if (is_scalar_character(email) && !is.na(email) && nzchar(email)) list(email = unbox(email)) )
}


#______________________________________________________________________________
# Offering the import at sign-in.
#
# An old account's projects come over by themselves if its password is the
# one typed at sign-in. If it is not (the person registered here with a new
# one, or the old one is forgotten), they are asked for it.
# `legacy_offer_note()` keeps the address, in memory, for the auth token the
# sign-in made. The first tab of that sign-in that can show a dialog asks
# `/api/legacy/offer`, which takes the note away (one offer per sign-in)
# and says whether that address has projects in an older installation that
# never came over: how many, and nothing else. No password is involved, so
# nothing is counted against the limit on wrong ones, and the route takes
# no address: it can only ever ask about the signed-in person's own.
#______________________________________________________________________________


# How long a sign-in's note waits for a tab to ask about it, in seconds.
legacy_offer_ttl <- 86400


#______________________________________________________________________________
#' The notes of sign-ins waiting to be offered an import, by auth token id.
#' @noRd
legacy_offers <- function (state) {
  if (is.null(state)) return (NULL)
  if (is.null(state[['.offers']])) assign(".offers", new.env(parent = emptyenv()), envir = state)
  state[['.offers']]
}


#______________________________________________________________________________
#' Note a sign-in whose email address may have projects to import.
#'
#' @param auth_token_id  The token the sign-in made.
#' @param user_id        Whose it is.
#' @param email          Their address.
#' @noRd
legacy_offer_note <- function (REQ, auth_token_id, user_id, email) {

  if (length(REQ[['CONFIG']][['legacy']]) == 0) return (invisible(NULL))
  if (!is_scalar_character(email) || is.na(email)) return (invisible(NULL))

  offers <- legacy_offers(REQ[['LEGACY']])
  if (is.null(offers)) return (invisible(NULL))

  # Notes no tab asked about are forgotten.
  for (key in ls(offers))
    if (offers[[key]][['at']] < Sys.time() - legacy_offer_ttl) rm(list = key, envir = offers)

  offers[[as.character(auth_token_id)]] <- list(
    user_id = as.integer(user_id),
    email   = tolower(trimws(email)),
    at      = Sys.time() )

  invisible(NULL)
}


#______________________________________________________________________________
#' The note of the caller's sign-in, if it is still waiting.
#' @param take  Take it away as well.
#' @noRd
legacy_offer_entry <- function (REQ, take = FALSE) {

  offers <- legacy_offers(REQ[['LEGACY']])
  key    <- as.character(REQ[['SESSION']][['auth_token_id']] %||% "")
  if (is.null(offers) || !nzchar(key) || !exists(key, envir = offers, inherits = FALSE)) return (NULL)

  entry <- offers[[key]]
  if (take) rm(list = key, envir = offers)

  if (!identical(entry[['user_id']], as.integer(REQ[['SESSION']][['user_id']]))) return (NULL)
  if (entry[['at']] < Sys.time() - legacy_offer_ttl)                            return (NULL)
  entry
}


#______________________________________________________________________________
#' Should this tab ask `/api/legacy/offer`? For the session's `CONF`.
#' @noRd
legacy_offer_waiting <- function (REQ, prefs = NULL) {
  if (length(REQ[['CONFIG']][['legacy']]) == 0)       return (FALSE)
  if (!isFALSE(REQ[['SESSION']][['is_guest']]))         return (FALSE)
  if (identical(as.character(prefs[['legacy_offer']] %||% ""), "never")) return (FALSE)
  !is.null(legacy_offer_entry(REQ))
}


#______________________________________________________________________________
#' Look something up about an address in an older installation, without a
#' password: one query on the file's unique email column, in this process.
#' @param what  `"owned"`, the ids of the projects it could open, or
#'              `"profile"`, its name and institution.
#' @return What the adapter says; `NULL` if the file cannot be read.
#' @noRd
legacy_lookup <- function (source, what, email) {
  tryCatch(
    error = function (e) NULL,
    expr  = {
      adapter <- legacy_adapters()[[source[['format']]]]
      con     <- legacy_open(source[['path']])
      on.exit(dbDisconnect(con), add = TRUE)
      adapter[[what]](con, email)
    })
}


#______________________________________________________________________________
#' The projects an address had in an older installation that never came over
#' for a user: not here among their projects, and not imported for them
#' before.
#' @param ids  Old project ids to choose from; by default all that
#'             the address could open.
#' @return A character vector of old project ids.
#' @noRd
legacy_unseen <- function (DB, source, user_id, email, ids = legacy_lookup(source, "owned", email)) {

  ids  <- as.character(unlist(ids))
  sql  <- "SELECT old_project FROM legacy_seen WHERE user_id = ? AND source = ?"
  seen <- as.character(db_query(DB, sql, "LUns1", list(user_id, source[['id']])))
  ids  <- setdiff(ids, seen)

  ids[!vapply(ids, function (id) legacy_have(DB, source, id, user_id), logical(1))]
}


#______________________________________________________________________________
#' Remember that old projects were brought over for a user, or that it was
#' tried and cannot be done.
#' @noRd
legacy_saw <- function (DB, source, user_id, ids) {
  sql <- "INSERT INTO legacy_seen (user_id, source, old_project) VALUES (?, ?, ?) ON CONFLICT DO NOTHING"
  for (id in ids) db_query(DB, sql, "LSaw1", list(user_id, source[['id']], id))
  invisible(NULL)
}


#______________________________________________________________________________
#' The older installations that still have projects for someone who signs in
#' and has an account here. None once they said "Don't ask again".
#' @return A list of sources, possibly empty.
#' @noRd
legacy_pending <- function (REQ, user_id, email) {

  DB <- REQ[['DB']]

  if (length(REQ[['CONFIG']][['legacy']]) == 0)                  return (list())
  if (identical(as.character(prefs_of(DB, user_id)[['legacy_offer']] %||% ""), "never")) return (list())
  if (legacy_active(legacy_batch(REQ[['LEGACY']], user_id)))     return (list())

  Filter(function (source) length(legacy_unseen(DB, source, user_id, email)) > 0, REQ[['CONFIG']][['legacy']])
}


#______________________________________________________________________________
#' Does a user have, here, what an old project was imported as?
#' @noRd
legacy_have <- function (DB, source, old_project, user_id) {
  project_id <- legacy_imported(DB, source, old_project)
  if (is.null(project_id)) return (FALSE)
  sql <- "SELECT COUNT(*) FROM permissions WHERE user_id = ? AND project_id = ?"
  db_query(DB, sql, "LHav1", list(user_id, project_id)) > 0
}


#______________________________________________________________________________
#' Is there an import to offer the caller, who has just signed in?
#'
#' Once per sign-in: the sign-in's note is taken away whatever the answer.
#' Nothing is offered when the person said "Don't ask again" (the
#' `legacy_offer` preference), while an import of theirs is running, or
#' when every project their address had has come over.
#'
#' @return `list(sources)`, empty when there is nothing to offer;
#'         otherwise also `email`, the signed-in person's own address, and
#'         for each installation with projects they do not have yet
#'         `list(id, label, count)`.
#' @noRd
api_legacy_offer <- function (REQ) {

  none    <- list(sources = list())
  entry   <- legacy_offer_entry(REQ, take = TRUE)
  DB      <- REQ[['DB']]
  user_id <- REQ[['SESSION']][['user_id']]

  if (is.null(entry)) return (none)
  if (identical(as.character(prefs_of(DB, user_id)[['legacy_offer']] %||% ""), "never")) return (none)
  if (legacy_active(legacy_batch(REQ[['LEGACY']], user_id))) return (none)

  found <- list()

  for (source in REQ[['CONFIG']][['legacy']]) {
    new <- length(legacy_unseen(DB, source, user_id, entry[['email']]))
    if (new > 0) found[[length(found) + 1L]] <- list(
      id = unbox(source[['id']]), label = unbox(source[['label']]), count = unbox(as.integer(new)) )
  }

  if (length(found) == 0) return (none)

  list(email = unbox(entry[['email']]), sources = found)
}


#______________________________________________________________________________
#' Check an old email address and password, and list that account's
#' projects.
#'
#' @return list(projects), each `list(id, title, created, level, status)`.
#'         `status` is `"new"`, `"shared"` (someone else has imported it;
#'         importing adds the caller to that project) or `"have"`.
#' @noRd
api_legacy_list <- function (REQ, source, email, password) {

  DB      <- REQ[['DB']]
  user_id <- REQ[['SESSION']][['user_id']]
  source  <- legacy_source(REQ, source)
  charge  <- legacy_charge(DB, user_id, source, email)

  job(
    fn     = "work_legacy_list",
    args   = list(ctx = worker_ctx(REQ[['CONFIG']]), source = source[c("path", "format")], email = email, password = password),
    finish = function (result) {

      if (!isTRUE(result[['verified']])) return (legacy_refused(REQ, source))

      attempts_settle(DB, charge)

      if (!is.null(result[['error']])) return (legacy_error(REQ, result[['error']]))

      projects <- lapply(result[['projects']], function (p) {

        project_id <- legacy_imported(DB, source, p[['id']])
        status     <- "new"

        if (!is.null(project_id)) {
          sql    <- "SELECT COUNT(*) FROM permissions WHERE user_id = ? AND project_id = ?"
          status <- if (db_query(DB, sql, "ALLst1", list(user_id, project_id)) > 0) "have" else "shared"
        }

        list(
          id      = unbox(p[['id']]),
          title   = unbox(p[['title']]),
          created = unbox(substr(p[['created']] %||% NA_character_, 1, 10)),
          level   = unbox(if (isTRUE(p[['is_editor']])) "editor" else "viewer"),
          status  = unbox(status) )
      })

      log_event("info", "legacy_list", user_id = user_id, source = source[['id']], projects = length(projects))

      list(projects = projects)
    })
}


#______________________________________________________________________________
# Imports run in the background.
#
# Someone with many projects, or large ones, should not have to keep a page
# open, or wait, while they are copied. So "import these" is one request
# that starts a batch and returns. The main process then gives the batch's
# projects to the worker pool one at a time (one per person, so that the
# workers stay free for everyone's figures), records each as it arrives,
# and answers "how far along is it" whenever a browser asks.
#
# A batch lives in the main process's memory only, with the old password
# inside it as a `secret()`, for as long as it has projects left to import.
# When the last one is done, or the batch is cancelled, the password is
# dropped. A restart forgets every batch; what was imported stays, and the
# rest can be started again.
#______________________________________________________________________________


# Longest one project of a batch may take, in seconds. More than a request
# gets, because nobody is waiting on it and old projects can be large.
legacy_time_limit <- 900

# How often a project is offered to the pool again when its queue is full,
# and the seconds between tries.
legacy_retries    <- 120L
legacy_retry_wait <- 5


#______________________________________________________________________________
#' Where the running server keeps its import batches, by user id.
#' @noRd
legacy_state <- function () new.env(parent = emptyenv())


#______________________________________________________________________________
#' A user's batch, or `NULL`.
#' @noRd
legacy_batch <- function (state, user_id) {
  if (is.null(state)) return (NULL)
  state[[as.character(user_id)]]
}

#' Does a batch still have projects to import?
#' @noRd
legacy_active <- function (batch) {
  !is.null(batch) && any(vapply(batch$items, function (item) item$state %in% c("queued", "running"), logical(1)))
}


#______________________________________________________________________________
#' Start importing projects of an old account, in the background.
#'
#' @param projects  The projects' ids in the old database.
#' @return As `api_legacy_status()`.
#' @noRd
api_legacy_start <- function (REQ, source, email, password, projects) {

  DB      <- REQ[['DB']]
  state   <- REQ[['LEGACY']]
  user_id <- REQ[['SESSION']][['user_id']]
  source  <- legacy_source(REQ, source)

  if (legacy_active(legacy_batch(state, user_id)))
    stop_http(409L, "An import is already running. Wait for it to finish, or cancel it.")

  charge <- legacy_charge(DB, user_id, source, email)

  # Checking the password also says which of the projects asked for this
  # account can open, and what they are called.
  job(
    fn     = "work_legacy_list",
    args   = list(ctx = worker_ctx(REQ[['CONFIG']]), source = source[c("path", "format")], email = email, password = password),
    finish = function (result) {

      if (!isTRUE(result[['verified']])) return (legacy_refused(REQ, source))

      attempts_settle(DB, charge)

      if (!is.null(result[['error']])) return (legacy_error(REQ, result[['error']]))

      if (legacy_active(legacy_batch(state, user_id)))
        return (legacy_error(REQ, list(status = 409L, message = "An import is already running.")))

      known  <- result[['projects']]
      names(known) <- vapply(known, function (p) p[['id']], character(1))
      chosen <- known[intersect(projects, names(known))]

      if (length(chosen) == 0)
        return (legacy_error(REQ, list(status = 404L, message = "None of those projects is one this account can open.")))

      legacy_begin(REQ, user_id, source, email, password, chosen)

      api_legacy_status(REQ)
    })
}


#______________________________________________________________________________
#' Begin a batch, for a user who has none running.
#' @param chosen  The projects, as `work_legacy_list()` lists them, named
#'                by id.
#' @noRd
legacy_begin <- function (REQ, user_id, source, email, password, chosen, auto = FALSE) {

  DB    <- REQ[['DB']]
  batch <- new.env(parent = emptyenv())

  batch$user_id   <- user_id
  batch$full_name <- db_query(DB, "SELECT full_name FROM users WHERE user_id = ?", "LBeg1", list(user_id))
  batch$source    <- source
  batch$email     <- email
  batch$password  <- password
  batch$items     <- lapply(chosen, function (p) c(p[c("id", "title")], list(state = "queued", message = NULL, tries = 0L)))

  assign(as.character(user_id), batch, envir = REQ[['LEGACY']])

  log_event("info", "legacy_start", user_id = user_id, source = source[['id']], projects = length(chosen), auto = auto)

  # After this request has been answered and its transaction closed.
  app <- list(db = DB, config = REQ[['CONFIG']], pool = REQ[['POOL']])
  later::later(function () legacy_advance(app, batch), 0)

  invisible(NULL)
}


#______________________________________________________________________________
#' Import the projects of an old account whose password was just used to
#' sign in: those that never came over for this user.
#' @param result  What `work_sign_in()` returned, with `source` and
#'                `projects`.
#' @return The number of projects that are on their way.
#' @noRd
legacy_start_auto <- function (REQ, user_id, email, password, result) {

  source   <- REQ[['CONFIG']][['legacy']][[result[['source']]]]
  projects <- result[['projects']]

  if (is.null(source) || length(projects) == 0)              return (0L)
  if (legacy_active(legacy_batch(REQ[['LEGACY']], user_id))) return (0L)

  names(projects) <- vapply(projects, function (p) p[['id']], character(1))
  projects        <- projects[legacy_unseen(REQ[['DB']], source, user_id, email, names(projects))]

  if (length(projects) > 0)
    legacy_begin(REQ, user_id, source, email, password, projects, auto = TRUE)

  length(projects)
}


#______________________________________________________________________________
#' How the caller's import is getting on.
#'
#' @param tree  Include the caller's project tree? A page asks for it when
#'              a project has arrived since it last looked.
#' @return `list(active, source, projects, tree)`. Each project is
#'         `list(id, title, state, message)` with `state` one of `queued`,
#'         `running`, `imported`, `added` (someone else had imported it; the
#'         caller now has it too), `have`, `failed` or
#'         `cancelled`. With no batch, `projects` is empty.
#' @noRd
api_legacy_status <- function (REQ, tree = FALSE) {

  batch <- legacy_batch(REQ[['LEGACY']], REQ[['SESSION']][['user_id']])

  if (is.null(batch))
    return (list(active = unbox(FALSE), projects = list()))

  list(
    active   = unbox(legacy_active(batch)),
    source   = unbox(batch$source[['label']]),
    projects = lapply(unname(batch$items), function (item) list(
      id      = unbox(item$id),
      title   = unbox(item$title),
      state   = unbox(item$state),
      message = unbox(item$message %||% NA_character_) )),
    tree     = if (isTRUE(tree)) tree_data(REQ) )
}


#______________________________________________________________________________
#' Stop the caller's import. The project being imported at this moment is
#' finished; the ones still waiting are not started.
#' @return As `api_legacy_status()`.
#' @noRd
api_legacy_cancel <- function (REQ) {

  batch <- legacy_batch(REQ[['LEGACY']], REQ[['SESSION']][['user_id']])

  if (!is.null(batch)) {
    for (id in names(batch$items))
      if (batch$items[[id]]$state == "queued") {
        batch$items[[id]]$state <- "cancelled"
        # Not wanted: the next sign-in does not start it again.
        legacy_saw(REQ[['DB']], batch$source, batch$user_id, batch$items[[id]]$id)
      }
    if (!legacy_active(batch)) batch$password <- NULL
  }

  api_legacy_status(REQ)
}


#______________________________________________________________________________
#' Give the next project of a batch to the pool, or end the batch.
#'
#' @param app  `list(db, config, pool)`. Without a pool the project is
#'             imported in this process, which is how most tests run.
#' @noRd
legacy_advance <- function (app, batch) {

  waiting <- Filter(function (item) item$state == "queued", batch$items)

  if (length(waiting) == 0 || is.null(batch$password)) {
    batch$password <- NULL
    log_event("info", "legacy_done", user_id = batch$user_id, source = batch$source[['id']])
    return (invisible(NULL))
  }

  id <- waiting[[1]]$id
  batch$items[[id]]$state <- "running"

  args <- list(
    ctx      = worker_ctx(app[['config']]),
    source   = batch$source[c("path", "format")],
    email    = batch$email,
    password = batch$password,
    project  = id,
    # A project that is already here needs no data, only proof that this
    # old account could open it.
    fetch    = is.null(legacy_imported(app[['db']], batch$source, id)) )

  settle <- function (outcome) {

    # The pool's queue was full, or this person has too many jobs of their
    # own: wait, and offer the project again.
    if (inherits(outcome, "atima_http_error") && outcome[['status']] %in% c(503L, 429L) && batch$items[[id]]$tries < legacy_retries) {
      batch$items[[id]]$tries <- batch$items[[id]]$tries + 1L
      batch$items[[id]]$state <- "queued"
      later::later(function () legacy_advance(app, batch), legacy_retry_wait)
      return (invisible(NULL))
    }

    legacy_record(app, batch, id, outcome)

    # Nothing left to do: the password is not needed a moment longer.
    if (!legacy_active(batch)) batch$password <- NULL

    later::later(function () legacy_advance(app, batch), 0)
    invisible(NULL)
  }

  if (is.null(app[['pool']])) {
    settle(tryCatch(run_inline("work_legacy_import", args), error = function (e) e))

  } else {
    promises::then(
      promise     = pool_submit(app[['pool']], "work_legacy_import", args, time_limit = max(legacy_time_limit, app[['pool']]$time_limit), user_id = batch$user_id),
      onFulfilled = settle,
      onRejected  = settle )
  }

  invisible(NULL)
}


#______________________________________________________________________________
#' Record the outcome of one project of a batch: the rows of the imported
#' project, and the state the browser is shown.
#'
#' @param outcome  What `worker_run()` returned, or the error the job ended
#'                 with.
#' @noRd
legacy_record <- function (app, batch, id, outcome) {

  DB <- app[['db']]

  # Anything that goes wrong becomes this project's state. An error the
  # user can read is shown; any other is logged under an id.
  failed <- function (e) {

    # `final`: trying again would end the same way.
    if (inherits(e, "atima_http_error") && e[['status']] < 500L)
      return (list(state = "failed", message = conditionMessage(e), final = e[['status']] == 400L))

    error_id <- random_string(8)

    log_event(
      level   = "error",
      event   = "legacy_import_failed",
      id      = error_id,
      user_id = batch$user_id,
      source  = batch$source[['id']],
      old_project = id,
      message = log_truncate(conditionMessage(e), 2000L),
      detail  = if (!is.null(e[['detail']])) log_truncate(e[['detail']], 2000L) )

    list(state = "failed", message = paste0(
      if (inherits(e, "atima_http_error")) conditionMessage(e) else "This project could not be imported.",
      " (Error id: ", error_id, ")" ))
  }

  done <- tryCatch(error = failed, expr = {

    if (inherits(outcome, "condition")) stop(outcome)

    result <- job_value(outcome)

    if (!isTRUE(result[['verified']]))
      stop_http(500L, "The old account's password was no longer accepted.")

    if (!is.null(result[['error']]))
      stop(http_condition(
        result[['error']][['status']] %||% 500L, result[['error']][['message']],
        result[['error']][['detail']], result[['error']][['code']] ))

    if (!isTRUE(result[['found']]))
      stop_user("This is not a project the old account can open.")

    db_transaction(DB, legacy_adopt(DB, batch, id, result))
  })

  # Damaged data is no reason to try, and fail, at every sign-in.
  if (isTRUE(done[['final']]))
    tryCatch(legacy_saw(DB, batch$source, batch$user_id, id), error = function (e) NULL)

  batch$items[[id]]$state   <- done[['state']]
  batch$items[[id]]$message <- done[['message']]

  invisible(NULL)
}


#______________________________________________________________________________
#' Make an imported project the user's: create it, or, if someone else
#' imported it first, add the user to that one.
#'
#' @param result  What `work_legacy_import()` returned.
#' @return `list(state)`: `imported`, `added` or `have`.
#' @noRd
legacy_adopt <- function (DB, batch, id, result) {

  user_id    <- batch$user_id
  source     <- batch$source
  level      <- if (isTRUE(result[['is_editor']])) "edit" else "view"
  project_id <- legacy_imported(DB, source, id)

  if (is.null(db_query(DB, "SELECT user_id FROM users WHERE user_id = ?", "LAdo1", list(user_id))))
    stop_user("The account that started this import no longer exists.")

  if (is.null(project_id) && is.null(result[['imported']]))
    stop_http(409L, "This project changed while it was being imported. Please try again.")

  if (is.null(project_id)) {

    owner      <- list(DB = DB, SESSION = list(user_id = user_id, full_name = batch$full_name))
    project_id <- add_project(owner, result[['imported']])
    state      <- "imported"

    # add_project() makes the user an editor. Someone who could only view
    # the old project can only view the new one.
    if (level == "view") {
      db_query(DB, "UPDATE permissions SET is_editor = 0 WHERE user_id = ? AND project_id = ?", "LAdo2", list(user_id, project_id))
      db_query(DB, "UPDATE projects SET editors = '[]' WHERE project_id = ?", "LAdo3", list(project_id))
    }

    created <- result[['created']]
    if (is_scalar_character(created) && grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2}$", created))
      db_query(DB, "UPDATE projects SET created_utc = ? WHERE project_id = ?", "LAdo4", list(created, project_id))

    # An earlier import of it that was deleted keeps its row until it is
    # erased; this import takes its place.
    sql <- "DELETE FROM legacy_imports WHERE source = ? AND old_project = ?"
    db_query(DB, sql, "LAdo8", list(source[['id']], id))

    db_insert(
      DB = DB, table = "legacy_imports", err_code = "LAdo5",
      source = source[['id']], old_project = id, project_id = project_id, user_id = user_id )

  } else {

    sql <- "SELECT is_editor FROM permissions WHERE user_id = ? AND project_id = ?"
    own <- db_query(DB, sql, "LAdo6", list(user_id, project_id))

    if (is.null(own)) {
      update_permissions(DB, user_id, project_id, level)
      state <- "added"
    } else {
      # An old editor who so far only had view access here gets their level back.
      if (level == "edit" && !isTRUE(own)) update_permissions(DB, user_id, project_id, "edit")
      state <- "have"
    }
  }

  legacy_saw(DB, source, user_id, id)

  log_event("info", "legacy_import", user_id = user_id, source = source[['id']], project_id = project_id, status = state)

  list(state = state)
}


#______________________________________________________________________________
#' The response to an error a worker reported after it found the password
#' right, or to a request that cannot be met. Returned, not raised, so that
#' the transaction it is built in (and with it `attempts_settle()`) is kept.
#' @noRd
legacy_error <- function (REQ, error) {
  error_response(REQ = REQ, e = http_condition(
    status  = error[['status']] %||% 500L,
    message = error[['message']],
    detail  = error[['detail']],
    code    = error[['code']] ))
}
