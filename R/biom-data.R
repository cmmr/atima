#______________________________________________________________________________
# The front end's `BIOM` variable: everything the browser knows about the
# project that is open in a session.
#
# Part of it comes from the database (title, keys, permissions) and
# part is derived from the BIOM files by a worker (`biom_summary()`). The
# main process keeps the derived part of recently used projects in memory,
# so that opening or reloading a project it has seen does not need a worker.
#______________________________________________________________________________


# Most summaries kept in memory. One can be a few hundred kilobytes.
memo_max <- 50L


#______________________________________________________________________________
#' The in-memory store of project summaries, keyed by stored file id.
#' @noRd
memo_new <- function () new.env(parent = emptyenv())

#' @noRd
memo_key <- function (REQ) {
  as.character(REQ[['SESSION']][['bf_id']])
}

#' @noRd
memo_get <- function (REQ) {
  memo <- REQ[['MEMO']]
  if (is.null(memo)) return (NULL)
  memo[[memo_key(REQ)]]
}

#' @noRd
memo_set <- function (REQ, data) {
  memo <- REQ[['MEMO']]
  if (is.null(memo)) return (invisible(NULL))
  if (length(memo) >= memo_max) rm(list = ls(memo), envir = memo)
  memo[[memo_key(REQ)]] <- data
  invisible(NULL)
}


#______________________________________________________________________________
#' Values for the front end's `BIOM` variable.
#'
#' Besides the summary of the data, it carries the project's state: what
#' is stored (`stored`, from which the browser knows whether the
#' confirmation screen is due), the state in force (`state`), and the
#' preparation as one line (`preparation`).
#'
#' @param REQ   The request, with its session loaded.
#' @param data  The summary of the session's stored file, from a worker.
#' @return list()
#' @noRd
session_biom <- function (REQ, data) {

  session       <- REQ[['SESSION']]
  permission_id <- session[['permission_id']]

  BIOM <- list(
    title       = unbox(session[['title']]),
    description = unbox(session[['description']]),
    # The private key is a share link, so only people who have the project
    # in their own tree are shown it.
    access_key  = unbox(if (is.na(permission_id)) NA else session[['access_key']]),
    public_key  = unbox(session[['public_key']]),
    project_key = unbox(session[['project_key']]),
    is_saved    = unbox(session[['is_saved']]),
    is_editor   = unbox(session[['is_editor']]),
    is_public   = unbox(session[['is_public']]) )

  # The project's node in the tree: its place in the user's own collections
  # if they have one, else the public tree.
  BIOM[['node_id']] <- unbox(ifelse(
    test = is.na(permission_id),
    yes  = paste0("G", session[['project_id']]),
    no   = paste0("P", permission_id) ))

  stored <- state_parse(session[['state']])
  state  <- state_effective(stored, data[['detected']])

  BIOM[['stored']]      <- state_unboxed(stored)
  BIOM[['state']]       <- state_unboxed(state)
  BIOM[['preparation']] <- unbox(preparation_text(state, data))
  if (length(stored) == 0) BIOM[['stored']] <- structure(list(), names = character(0))

  # The reads by column value are for the server's own defaults.
  data[['level_reads']] <- NULL
  data[['detected']][['depths_by']] <- NULL
  c(BIOM, data)
}


#______________________________________________________________________________
#' Remember a summary a worker just returned for the session's current
#' file, and build `BIOM` from it. For the `finish` part of jobs that
#' already had a reason to go to a worker.
#' @noRd
biom_reply <- function (REQ, data) {
  memo_set(REQ, data)
  session_biom(REQ, data)
}


#______________________________________________________________________________
#' Finish a handler that needs `BIOM` for the session's open project.
#'
#' @param REQ   The request, with its session loaded.
#' @param then  A function of `BIOM` that returns the handler's response.
#' @return What `then` returns if the summary is in memory; otherwise a
#'         `job()` that fetches the summary and then calls `then`.
#' @noRd
with_biom_data <- function (REQ, then) {

  data <- memo_get(REQ)
  if (!is.null(data)) return (then(session_biom(REQ, data)))

  job(
    fn     = "work_summary",
    args   = list(
      ctx  = worker_ctx(REQ[['CONFIG']]),
      file = biom_path(REQ, REQ[['SESSION']][['bf_id']]) ),
    finish = function (result) then(biom_reply(REQ, result[['data']])) )
}


#______________________________________________________________________________
#' Point the session's draft at a new stored file, and reload the session.
#' The draft's state is made to fit the new file (`state_fit()`).
#'
#' @param file  `list(file, hash)` from a worker.
#' @param data  The new file's summary.
#' @return The notes `state_fit()` wrote, invisibly.
#' @noRd
update_draft <- function (REQ, file, data) {

  DB       <- REQ[['DB']]
  draft_id <- REQ[['SESSION']][['draft_id']]
  stored   <- state_parse(REQ[['SESSION']][['state']])
  fitted   <- state_fit(stored, data)

  db_transaction(DB, {
    db_update(DB, "drafts", draft_id, "UDraf1", bf_id = register_biom_file(DB, file))
    if (!identical(fitted[['state']], stored))
      db_update(DB, "drafts", draft_id, "UDraf2", state = state_json(fitted[['state']]))
  })

  resume_session(REQ)

  invisible(fitted[['notes']])
}


#______________________________________________________________________________
#' Change the state of the session's working copy (`R/project-state.R`),
#' its draft, and reload the session. A tool call's session is its
#' caller's working copy (`R/mcp-copies.R`), which has no key to reload it
#' by, so its state is set in place.
#' @param state  A state, as `check_state()` returned it.
#' @noRd
update_state <- function (REQ, state) {

  # A depth that is only the default stays out, so that it follows the roles.
  detected <- known_summary(REQ)[['detected']]
  if (!is.null(detected))
    state <- state_keep_default_depth(state, state_parse(REQ[['SESSION']][['state']]), detected)

  owner <- working_copy(REQ[['SESSION']])
  if (!identical(owner[['col']], "draft_id"))
    stop("A state is only ever set on a working copy, never on a saved project directly.")

  json <- state_json(state)
  db_update(REQ[['DB']], "drafts", owner[['id']], "UStat1", state = json)

  if (is.null(REQ[['SESSION']][['session_key']])) {
    REQ[['SESSION']][['state']]    <- json
    REQ[['SESSION']][['is_saved']] <- identical(state_parse(json), state_parse(REQ[['SESSION']][['proj_state']]))
    return (invisible(NULL))
  }

  resume_session(REQ)
  invisible(NULL)
}
