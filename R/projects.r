#______________________________________________________________________________
#' Change the open project's state: its data type, the roles of its
#' metadata columns and its preparation (`R/project-state.R`). Like a change
#' of its data, it goes into the working copy until the project is saved.
#'
#' @param state  The whole state, as `check_state()` returned it.
#' @return list(BIOM)
#' @noRd
api_project_state <- function (REQ, state) {
  update_state(REQ, state)
  with_biom_data(REQ, function (BIOM) list(BIOM = BIOM))
}


#______________________________________________________________________________
#' The read totals of the samples a preparation would keep: the samples
#' chosen, less the controls (`work_prep_depths()`).
#' @param samples  The values to keep, by column, as checked
#'                 (`arg_prep_samples()`).
#' @return list(n_kept, depths)
#' @noRd
api_project_depths <- function (REQ, samples = list()) {
  summary <- known_summary(REQ)
  state   <- state_parse(REQ[['SESSION']][['state']])
  if (!is.null(summary)) state <- state_effective(state, summary[['detected']])
  job("work_prep_depths", list(
    ctx     = worker_ctx(REQ[['CONFIG']]),
    file    = biom_path(REQ, REQ[['SESSION']][['bf_id']]),
    state   = state,
    samples = samples ))
}


#______________________________________________________________________________
#' The working copy's title and description (Settings > Description): its
#' own until Save writes them into the project. One left out stays; one
#' that is the project's again is no longer the copy's own.
#' @return list(BIOM)
#' @noRd
api_project_details <- function (REQ, title = NULL, description = NULL) {

  session <- REQ[['SESSION']]
  own <- function (now, given, project) {
    v <- given %||% now
    if (is.na(v %||% NA) || identical(v, project)) NA_character_ else v
  }
  title <- own(session[['title']], title, session[['proj_title']])
  desc  <- own(session[['description']], description, session[['proj_description']])

  db_update(REQ[['DB']], "drafts", session[['draft_id']], "UDet1", title = title, description = desc)
  resume_session(REQ)
  with_biom_data(REQ, function (BIOM) list(BIOM = BIOM))
}


#______________________________________________________________________________
#' Overwrites the original project with the working draft.
#' @return list(BIOM)
#' @noRd
api_save <- function (REQ, title, description) {

  # The file the project will have: this copy's if it changed it, else the
  # project's own, which may be newer (`save_copy()`).
  session <- REQ[['SESSION']]
  bf_id   <- if (copy_changed_file(REQ[['DB']], session)) session[['bf_id']] else session[['proj_bf_id']] %||% session[['bf_id']]

  job(
    fn   = "work_details",
    args = list(
      ctx  = worker_ctx(REQ[['CONFIG']]),
      file = biom_path(REQ, bf_id) ),
    finish = function (result) {

      save_copy(REQ, title, description, file_details(result[['details']]))

      # Reload this project on the client side.
      resume_session(REQ)

      list(BIOM = biom_reply(REQ, result[['data']]))
    })
}


#' What the `projects` table keeps about a stored file, from what
#' `work_details()` found in it.
#' @noRd
file_details <- function (details) {
  list(
    n_samples     = details[['n_samples']],
    n_taxa        = details[['n_taxa']],
    has_tree      = details[['has_tree']],
    meta_colnames = as.character(toJSON(details[['meta_colnames']])) )
}


#______________________________________________________________________________
#' Save: the working copy of the session (a tab's, or an AI app's) into
#' its project. The project takes what the copy changed: its file and its
#' state if it changed them, and in the visit log, the Report and the
#' workflow runs the rows it added, changed or removed (`report_merge()`).
#' The caller is an editor of the project (the route's or tool's
#' permission).
#'
#' @param details  `file_details()` of the copy's file.
#' @noRd
save_copy <- function (REQ, title, description, details) {

  DB      <- REQ[['DB']]
  session <- REQ[['SESSION']]

  # The stored file and the state, only if this copy changed them: a copy
  # that did not leaves what another saved meanwhile (`draft_base()`).
  base  <- draft_base(DB, session[['draft_id']])
  file  <- copy_changed_file(DB, session)
  state <- is.null(base[['state']]) || !identical(state_parse(base[['state']]), state_parse(session[['state']]))

  fields <- c(
    list(title = title, description = description),
    if (file)  list(bf_id = session[['bf_id']], n_samples = details[['n_samples']], n_taxa = details[['n_taxa']],
                    has_tree = details[['has_tree']], meta_colnames = details[['meta_colnames']]),
    if (state) list(state = session[['state']]) )

  db_transaction(DB, {
    do.call(db_update, c(list(DB = DB, table = "projects", id = session[['project_id']], err_code = "ASave1"), fields))

    # The visit log and the Report go with the state: what this copy
    # changed, leaving what others saved meanwhile (`report_merge()`).
    report_merge(DB, session[['draft_id']], session[['project_id']])

    # The copy now starts from what was saved, as when it was made.
    sql <- paste(
      "UPDATE drafts SET (bf_id, state, title, description) = (SELECT bf_id, state, NULL, NULL FROM projects WHERE project_id = ?)",
      "WHERE draft_id = ?" )
    db_query(DB, sql, "ASave2", list(session[['project_id']], session[['draft_id']]))
  })

  invisible(NULL)
}


#' Did a working copy change its stored file since it was made or last
#' saved? A copy from before drafts kept what they started from did, as
#' far as anyone can tell (`draft_base()`).
#' @noRd
copy_changed_file <- function (DB, session) {
  base <- draft_base(DB, session[['draft_id']])
  is.null(base[['bf_id']]) || !identical(as.integer(base[['bf_id']]), as.integer(session[['bf_id']]))
}


#______________________________________________________________________________
#' Copy this draft to a new project_id. The copy is private, with a private
#' key of its own, and the caller is its editor.
#'
#' @return list(BIOM, tree_node)
#' @noRd
api_save_as <- function (REQ, title, description) {

  job(
    fn   = "work_details",
    args = list(
      ctx  = worker_ctx(REQ[['CONFIG']]),
      file = biom_path(REQ, REQ[['SESSION']][['bf_id']]) ),
    finish = function (result) {

      row <- save_copy_as(REQ, title, description, file_details(result[['details']]))

      # Reload this project on the client side.
      resume_session(REQ)

      list(
        BIOM        = biom_reply(REQ, result[['data']]),
        tree_node = tree_node(row) )
    })
}


#______________________________________________________________________________
#' Save as: the working copy of the session (a tab's, or an AI app's) as a
#' new private project of the caller's, which the copy then belongs to.
#'
#' @param details  `file_details()` of the copy's file.
#' @return The caller's new `permissions` row, joined with the project.
#' @noRd
save_copy_as <- function (REQ, title, description, details) {

  DB      <- REQ[['DB']]
  session <- REQ[['SESSION']]
  user_id <- session[['user_id']]

  db_transaction(DB, {

    # Fetch the current project values.
    sql     <- "SELECT * FROM projects WHERE project_id = ?"
    project <- db_query(DB, sql, "ASAs2", list(session[['project_id']]), req1 = TRUE)

    # Merge into a new project record. The copy is made now, whenever the
    # original was.
    project_id <- db_insert(
      DB            = DB,
      table         = "projects",
      err_code      = "ASAs3",
      project_id    = NULL,
      defaults      = project[setdiff(names(project), c("created_utc", "deleted_utc"))],
      title         = title,
      bf_id         = session[['bf_id']],
      state         = session[['state']],
      access_key    = new_access_key(DB),
      description   = description,
      n_samples     = details[['n_samples']],
      n_taxa        = details[['n_taxa']],
      has_tree      = details[['has_tree']],
      meta_colnames = details[['meta_colnames']],
      editors       = toJSON(session[['full_name']]),
      n_views       = 1L,
      public_key    = NULL,
      public_collection_id = NULL )

    # Update the draft to point to the new project, which gets the draft's
    # visit log and Report (`R/report.R`); the draft then starts from it.
    sql <- "UPDATE drafts set project_id = ? WHERE draft_id = ?"
    db_query(DB, sql, "ASAs4", list(project_id, session[['draft_id']]))
    report_copy(DB, list(draft_id = session[['draft_id']]), list(project_id = project_id))
    report_copy(DB, list(project_id = project_id), list(draft_id = session[['draft_id']]), replace = TRUE)

    # The copy is the user's own, and its editors see names: the names of
    # others are not passed on to someone who was not shown them.
    if (!shows_names(session))
      report_hide_names(DB, list(project_id = project_id, draft_id = session[['draft_id']]), user_id)

    # Grant editor permissions to this user.
    sql <- "INSERT INTO permissions (user_id, project_id) VALUES (?, ?)"
    permission_id <- db_query(DB, sql, "ASAs5", list(user_id, project_id))

    sql <- "INSERT INTO last_access (user_id, project_id) VALUES (?, ?) ON CONFLICT (user_id, project_id) DO NOTHING"
    db_query(DB, sql, "ASAs6", list(user_id, project_id))

    # Fetch information for displaying in the collections.
    sql <- paste0(
      "SELECT * FROM permissions",
      " LEFT JOIN projects USING (project_id)",
      " WHERE permission_id = ?" )
    db_query(DB, sql, "ASAs7", list(permission_id))
  })
}


#______________________________________________________________________________
#' Changes the project associated with the current session. The router has
#' already checked that the caller may read the project.
#' @return invisible(NULL)
#' @noRd
select_project <- function (REQ, project_id) {

  DB         <- REQ[['DB']]
  session_id <- REQ[['SESSION']][['session_id']]

  # Create a new draft for this project.
  db_update(
    DB       = DB,
    table    = 'sessions',
    id       = session_id,
    err_code = "SProj2",
    draft_id = create_draft(DB, project_id) )

  resume_session(REQ)

  invisible()
}



#______________________________________________________________________________
#' Insert a newly imported project into the SQL tables.
#'
#' The session's user becomes the project's first editor. With no user in
#' the session (first-run seeding) the project has no editors.
#'
#' @param imported    What `work_import()` returned: the stored file and
#'                    the project's details. Its `depth`, if any, becomes
#'                    the depth of the project's preparation; nothing is
#'                    confirmed, so the confirmation screen is shown when
#'                    the project is first opened.
#' @param public_key  Make the project public, under this key.
#' @param public_collection_id  The public collection to list it in, if
#'                    public; `NULL` for the top of the public tree.
#' @return a project_id.
#' @noRd
add_project <- function (REQ, imported, collection_id = NULL, public_key = NULL, public_collection_id = NULL) {

  DB        <- REQ[['DB']]
  user_id   <- REQ[['SESSION']][['user_id']]
  full_name <- REQ[['SESSION']][['full_name']]
  details   <- imported[['details']]

  if (!is.null(public_key)) check_public_key(DB, public_key)

  project_id <- db_insert(
    DB            = DB,
    table         = "projects",
    err_code      = "AProj1",
    title         = details[['title']],
    bf_id         = register_biom_file(DB, imported[['file']]),
    state         = state_json(if (!is.null(imported[['depth']])) list(preparation = list(
      depth = list(route = "rarefy", depth = imported[['depth']], seed = 0L) ))),
    access_key    = new_access_key(DB),
    public_key    = public_key,
    public_collection_id = if (!is.null(public_key)) public_collection_id,
    # The description comes from the uploaded file, by way of pandoc.
    description   = sanitize_html(details[['description']]),
    n_samples     = details[['n_samples']],
    n_taxa        = details[['n_taxa']],
    has_tree      = details[['has_tree']],
    meta_colnames = toJSON(details[['meta_colnames']]),
    editors       = toJSON(full_name) )

  # Put into the user's top level collection by default.
  if (!is.null(user_id))
    db_insert(DB, "permissions", "AProj2", project_id, user_id, collection_id)

  return (project_id)
}


#______________________________________________________________________________
#' Copy an existing project to a working draft, with its visit log and
#' Report.
#'
#' @return draft_id
#' @noRd
create_draft <- function (DB, project_id) {


  #________________________________________________________
  # Increment this project's number of views.
  #________________________________________________________
  sql <- "UPDATE projects SET n_views = n_views + 1 WHERE project_id = ?"
  db_query(DB, sql, "CDraf1", list(project_id))


  #________________________________________________________
  # Get the project data for copying to a draft.
  #________________________________________________________
  sql     <- "SELECT * FROM projects WHERE project_id = ?"
  project <- db_query(DB, sql, "CDraf2", list(project_id), req1 = TRUE)


  #________________________________________________________
  # Duplicate the project to a draft.
  #________________________________________________________
  draft_id <- db_insert(
    DB         = DB,
    table      = "drafts",
    err_code   = "OProj2",
    project_id = project_id,
    bf_id      = project[['bf_id']],
    state      = project[['state']] )

  # With the project's visit log and Report (`R/report.R`).
  report_copy(DB, list(project_id = project_id), list(draft_id = draft_id))

  return (draft_id)
}



#______________________________________________________________________________
# Project keys.
#
# Both kinds of key appear in the same place in URLs (`/<key>`), so no key
# may be in use as either kind by another project.
#______________________________________________________________________________

# Path segments that mean something else to the router or to httpuv.
reserved_keys <- c("api", "auth", "www", "tmp", "unsaved", "mcp", "oauth")

# A public key: 4 to 20 lower-case letters, digits and inner hyphens.
public_key_pattern <- "^[a-z0-9][a-z0-9\\-]{2,18}[a-z0-9]$"

# Characters in a new private key. Twelve of 36 symbols is 62 bits: enough
# that keys cannot be found by guessing over HTTP.
access_key_length <- 12L


#' Is a key already some project's private key, or the public key of a
#' project other than `project_id`?
#' @noRd
key_in_use <- function (DB, key, project_id = NULL) {
  sql <- "SELECT COUNT(*) FROM projects WHERE access_key = ? OR (public_key = ? AND project_id != ?)"
  db_query(DB, sql, "KUse1", list(key, key, project_id %||% -1L)) > 0
}


#______________________________________________________________________________
#' A new random private key that no project uses.
#' @return an access_key
#' @noRd
new_access_key <- function (DB) {

  for (i in 1:10) {
    access_key <- random_key(access_key_length)
    if (!key_in_use(DB, access_key)) return (access_key)
  }

  stop("Unable to generate a unique access key.")
}


#______________________________________________________________________________
#' Give the open project a new private key. Every link made with the old
#' one stops working; people who were granted the project keep it.
#' @return list(access_key)
#' @noRd
api_new_key <- function (REQ) {

  DB         <- REQ[['DB']]
  access_key <- new_access_key(DB)

  db_update(DB, "projects", REQ[['SESSION']][['project_id']], "ANKey1", access_key = access_key)
  resume_session(REQ)

  list(access_key = unbox(access_key))
}


#______________________________________________________________________________
#' Stop unless a public key is well formed and free.
#' @param project_id  The project that is to have the key.
#' @noRd
check_public_key <- function (DB, public_key, project_id = NULL) {

  if (!isTRUE(grepl(public_key_pattern, public_key, perl = TRUE)))
    stop_user("A public key is 4 to 20 lower-case letters, digits and hyphens, and starts and ends with a letter or digit.")

  if (public_key %in% reserved_keys)
    stop_user("That public key is reserved. Please choose another.")

  if (key_in_use(DB, public_key, project_id))
    stop_user("That public key is already in use. Please choose another.")

  invisible(TRUE)
}


#______________________________________________________________________________
#' Make the open project public or private.
#'
#' A project is public while it has a public key. Its private key is not
#' changed by publishing or unpublishing, so share links keep working.
#'
#' @param is_public      Should everyone be able to read the project?
#' @param public_key     The key to publish it under. Needed the first time;
#'                       left out, a public project keeps the key it has.
#' @param collection_id  The public collection to list it under, or `NULL`
#'                       for the top of the public tree.
#' @return list(BIOM, tree)
#' @noRd
api_publish <- function (REQ, is_public, public_key = NULL, collection_id = NULL) {

  set_public(REQ, is_public, public_key, collection_id)

  resume_session(REQ)

  with_biom_data(REQ, function (BIOM) list(
    BIOM        = BIOM,
    tree        = tree_data(REQ) ))
}


#______________________________________________________________________________
#' Make the project of the request's session public or private: the part of
#' publishing that the browser's route and the AI apps' tool share.
#'
#' @param dry_run  Only check that it could be done?
#' @return The project's public key from now on, or `NULL` if it has none.
#'         Stops with a 400 if the key cannot be used.
#' @noRd
set_public <- function (REQ, is_public, public_key = NULL, collection_id = NULL, dry_run = FALSE) {

  DB         <- REQ[['DB']]
  project_id <- REQ[['SESSION']][['project_id']]

  if (is_public) {

    current    <- REQ[['SESSION']][['public_key']]
    public_key <- public_key %||% if (!is.na(current)) current

    if (is.null(public_key))
      stop_user("Choose a public key to publish this project under.")

    check_public_key(DB, public_key, project_id)

    if (!is.null(collection_id)) {
      sql <- "SELECT COUNT(*) FROM collections WHERE collection_id = ? AND user_id IS NULL"
      if (db_query(DB, sql, "APub1", list(collection_id)) == 0)
        stop_user("That is not a public collection.")
    }

  } else {
    public_key    <- NULL
    collection_id <- NULL
  }

  if (!dry_run)
    db_update(
      DB                   = DB,
      table                = "projects",
      id                   = project_id,
      err_code             = "APub2",
      public_key           = public_key,
      public_collection_id = collection_id )

  public_key
}
