#______________________________________________________________________________
# The Report's routes (main process): keeping a page's result, the list of
# what is kept with captions and notes in the user's order, and the Report
# itself, made again by a worker from each item's request and the
# project's state when it was kept (`work_report()` in
# `R/worker-report.R`).
#
# Every item belongs to the session's working copy (`working_copy()`: its
# draft, or the saved project for a tool call); an item id from another
# working copy is not found.
#______________________________________________________________________________


#' Keep a page's result for the Report: its request as the browser sent
#' it, the figure's size, and the project's state now. The same page and
#' settings kept twice are one item.
#'
#' @param visit_id  The visit-log entry of the run, if the page has it.
#' @return `list(item_id, n_items)`.
#' @noRd
api_report_keep <- function (REQ, page, request, image = check_image(list()), visit_id = NULL, workflow = NULL, workflow_step = NULL) {

  DB      <- REQ[['DB']]
  session <- REQ[['SESSION']]
  owner   <- working_copy(session)

  opened <- second_open(REQ, page, attr(request, "sent"))
  if (!is.null(request[['needs']]) || !is.null(opened[['need']]))
    stop_user("This result cannot be kept until its settings are complete.")

  summary <- known_summary(REQ)
  visit   <- if (is.null(summary)) visit_settings_raw(page, request)
             else visit_settings(page, request, state_effective(state_parse(session[['state']]), summary[['detected']]))

  if (!is.null(id <- kept_item(REQ, page, visit[['key']])))
    return (list(item_id = unbox(id), n_items = unbox(report_count(DB, owner))))

  n <- report_count(DB, owner)
  if (n >= report_max)
    stop_user(sprintf("A report holds at most %i results. Take one out before keeping another.", report_max))

  # The visit's workflow, when the page did not say.
  if (!is.null(visit_id) && is.null(workflow)) {
    sql <- owner_sql("SELECT workflow, workflow_step FROM page_visits WHERE visit_id = ? AND {owner} = ?", owner)
    row <- db_query(DB, sql, "RKeep1", list(visit_id, owner[['id']]))
    if (!is.null(row) && !is.na(row[['workflow']])) {
      workflow      <- row[['workflow']]
      workflow_step <- if (!is.na(row[['workflow_step']])) row[['workflow_step']]
    }
  }

  # The run's words for its settings, which say what ran (`log_visit()`).
  sql <- owner_sql("SELECT summary FROM page_visits WHERE {owner} = ? AND page = ? AND settings_key = ? AND outcome = 'ran'", owner)
  ran <- db_query(DB, sql, "RKeep4", list(owner[['id']], page, visit[['key']]))
  if (is_scalar_character(ran) && !is.na(ran) && nzchar(ran)) visit[['summary']] <- ran

  user_id <- session[['user_id']]
  if (length(user_id) != 1 || is.na(user_id)) user_id <- NULL
  pos     <- db_query(DB, owner_sql("SELECT COALESCE(MAX(position), 0) + 1 FROM report_items WHERE {owner} = ?", owner), "RKeep2", list(owner[['id']]))

  id <- do.call(db_insert, c(
    list(DB = DB, table = "report_items", err_code = "RKeep3"),
    stats::setNames(list(owner[['id']]), owner[['col']]),
    list(position = as.integer(pos), page = page, settings_key = visit[['key']],
    summary = visit[['summary']], request = settings_json(attr(request, "sent") %||% list()),
    image = settings_json(image[c("width", "height", "ratio", if (isTRUE(image[['grow']])) "grow")]), state = session[['state']] %||% "{}",
    user_id = user_id, who = as.character(session[['full_name']] %||% ""),
    workflow = workflow, workflow_step = workflow_step,
    made_from = if (!is.null(summary)) kept_fingerprint(DB, session[['bf_id']], session[['state']], summary[['detected']], opened[['second']][['print']]) )))

  list(item_id = unbox(as.integer(id)), n_items = unbox(n + 1L))
}


#______________________________________________________________________________
#' What a kept result is made from: the stored file, by its content's hash,
#' and the state in force for the kept state on it. The Report makes a
#' result again from the same two (`report_make()`), so a result whose
#' fingerprint is not the one it was kept with can differ from what was
#' kept.
#'
#' @param bf_id     The stored file (`biom_files`).
#' @param state     The kept state, as stored (JSON).
#' @param detected  What was detected in that file (`detect_project()`).
#' @param second    For a result that borrows a second project's table: what
#'                  that was made from (`second_print()`), its file and its
#'                  saved state.
#' @noRd
kept_fingerprint <- function (DB, bf_id, state, detected, second = NULL) {
  kept_hash(file_hash(DB, bf_id), state, detected, second)
}

#' @noRd
file_hash <- function (DB, bf_id) {
  as.character(db_query(DB, "SELECT hash FROM biom_files WHERE biom_file_id = ?", "RFing1", list(bf_id)) %||% "")
}

#' The fingerprint itself, from the file's hash; the worker makes it too.
#' @noRd
kept_hash <- function (hash, state, detected, second = NULL) {
  hash_key("kept", c(list(hash, state_effective(state_parse(state %||% "{}"), detected)), if (!is.null(second)) list(second)))
}

#' The note on a kept result made again from data that changed since it was
#' kept, or `""`: none for an item with no fingerprint (kept before
#' fingerprints were), or with the one it has now.
#' @param kept  When it was kept (POSIXct, or text as SQLite writes it).
#' @param second  As for `kept_fingerprint()`. A second project is always
#'              used as it is saved now, its settings too.
#' @noRd
kept_changed_note <- function (made_from, hash, state, detected, kept, second = NULL) {
  if (length(made_from) != 1 || is.na(made_from) || !nzchar(made_from)) return ("")
  if (identical(made_from, kept_hash(hash, state, detected, second))) return ("")
  sprintf(
    if (is.null(second)) "Made again from the project's current data, which has changed since this result was kept on %s."
    else "Made again from the two projects' current data; one of them, or the second project's settings, changed since this result was kept on %s.",
    format(as.POSIXct(kept, tz = "UTC"), "%Y-%m-%d", tz = "UTC") )
}


#' For each Report row, the note that it is made again from data that has
#' changed since it was kept, or `""`. Rows kept before fingerprints were
#' kept (`made_from` is NULL) get none, and so does every row while the
#' project's summary is not in memory.
#' @noRd
report_changed_notes <- function (REQ, rows) {

  out      <- rep("", nrow(rows))
  detected <- known_summary(REQ)[['detected']]
  if (nrow(rows) == 0 || is.null(detected) || is.null(rows[['made_from']])) return (out)

  hash <- file_hash(REQ[['DB']], REQ[['SESSION']][['bf_id']])
  vapply(seq_len(nrow(rows)), FUN.VALUE = "", function (i) {
    # One whose second project the reader cannot open is not made for them
    # at all: whether that project changed is not theirs to know.
    opened <- second_open(REQ, rows[['page']][[i]], report_request(rows[['request']][[i]]))
    if (!is.null(opened[['need']])) return (sprintf("This result cannot be made for you: %s.", second_words[['report']]))
    kept_changed_note(rows[['made_from']][[i]], hash, rows[['state']][[i]], detected, rows[['kept_utc']][[i]], opened[['second']][['print']])
  })
}


#' A kept request, as it was sent.
#' @noRd
report_request <- function (json) {
  tryCatch(jsonlite::fromJSON(json, simplifyVector = FALSE), error = function (e) list())
}


#' How many items a working copy's Report holds (`working_copy()`).
#' @noRd
report_count <- function (DB, owner) {
  as.integer(db_query(DB, owner_sql("SELECT COUNT(*) FROM report_items WHERE {owner} = ?", owner), "RCount1", list(owner[['id']])))
}


#' The items of a working copy's Report, in order.
#' @noRd
report_rows <- function (DB, owner) {
  sql <- owner_sql("SELECT * FROM report_items WHERE {owner} = ? ORDER BY position, item_id", owner)
  db_query(DB, sql, "RRows1", list(owner[['id']]), simplify = FALSE)
}


#' One item of the session's working copy, or a 404.
#' @noRd
report_item <- function (REQ, item_id) {
  owner <- working_copy(REQ[['SESSION']])
  sql   <- owner_sql("SELECT * FROM report_items WHERE item_id = ? AND {owner} = ?", owner)
  row   <- db_query(REQ[['DB']], sql, "RItem1", list(item_id, owner[['id']]))
  if (is.null(row)) stop_not_found("This result is not in the report.")
  row
}


#' Report items for the browser; `who` only with `names` (`shows_names()`),
#' and `data_changed` where `notes` (`report_changed_notes()`) has one.
#' @noRd
report_items_json <- function (rows, names = FALSE, notes = NULL) {
  if (nrow(rows) == 0) return (list())
  lapply(seq_len(nrow(rows)), function (i) {
    r <- rows[i, ]
    out <- list(
      item_id  = unbox(r$item_id),
      position = unbox(r$position),
      page     = unbox(r$page),
      label    = unbox(page_label(r$page)),
      caption  = unbox(r$caption),
      note     = unbox(r$note),
      summary  = unbox(r$summary),
      kept_utc = unbox(format(r$kept_utc, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")),
      who      = unbox(r$who),
      workflow = if (!is.na(r$workflow)) unbox(r$workflow),
      workflow_step  = if (!is.na(r$workflow_step)) unbox(r$workflow_step),
      workflow_label = if (!is.null(w <- workflow_label(r$workflow, r$workflow_step))) unbox(w),
      workflow_title = if (!is.null(w <- workflow_label(r$workflow))) unbox(sub("^Guided Analysis: ", "", w)) )
    if (!names) out[['who']] <- NULL
    if (nzchar(notes[i] %||% "")) out[['data_changed']] <- unbox(notes[[i]])
    out
  })
}


#' A page's label, by its id (an id that is no page any more as it is).
#' @noRd
page_label <- function (page) {
  if (page %in% names(page_registry())) page_registry()[[page]][['label']] else page
}


#______________________________________________________________________________
#' The Report's items, and the visit log it says "what else was tried"
#' from.
#' @return `list(items, visits, max)`.
#' @noRd
api_report_list <- function (REQ) {
  owner <- working_copy(REQ[['SESSION']])
  names <- shows_names(REQ[['SESSION']])
  rows  <- report_rows(REQ[['DB']], owner)
  list(
    items  = report_items_json(rows, names, report_changed_notes(REQ, rows)),
    visits = visits_json(visit_rows(REQ[['DB']], owner), names),
    max    = unbox(report_max) )
}


#' A kept result's caption or note.
#' @return `list(item)`.
#' @noRd
api_report_update <- function (REQ, item_id, caption = NULL, note = NULL) {
  report_item(REQ, item_id)
  if (!is.null(caption)) db_update(REQ[['DB']], "report_items", item_id, "RUpd1", caption = caption, changed = 1L)
  if (!is.null(note))    db_update(REQ[['DB']], "report_items", item_id, "RUpd2", note = note, changed = 1L)
  sql <- "SELECT * FROM report_items WHERE item_id = ?"
  list(item = report_items_json(db_query(REQ[['DB']], sql, "RUpd3", list(item_id), simplify = FALSE), shows_names(REQ[['SESSION']]))[[1]])
}


#' Take a result out of the Report.
#' @return `list(n_items)`.
#' @noRd
api_report_remove <- function (REQ, item_id) {
  report_item(REQ, item_id)
  db_query(REQ[['DB']], "DELETE FROM report_items WHERE item_id = ?", "RRem1", list(item_id))
  list(n_items = unbox(report_count(REQ[['DB']], working_copy(REQ[['SESSION']]))))
}


#' Put the Report's results in a new order.
#' @param item_ids  Every item of the Report, once each, in the new order.
#' @return `list(items)`.
#' @noRd
api_report_order <- function (REQ, item_ids) {

  DB    <- REQ[['DB']]
  owner <- working_copy(REQ[['SESSION']])
  ids   <- suppressWarnings(as.integer(unlist(item_ids)))
  have  <- report_rows(DB, owner)[['item_id']]

  if (anyNA(ids) || anyDuplicated(ids) || !setequal(ids, have))
    stop_user("Argument 'item_ids' must name every result of the report once.")

  for (i in seq_along(ids))
    db_query(DB, "UPDATE report_items SET position = ? WHERE item_id = ?", "ROrd1", list(i, ids[[i]]))

  list(items = report_items_json(report_rows(DB, owner), shows_names(REQ[['SESSION']])))
}


#______________________________________________________________________________
#' The Report, made again by a worker: each kept result's figure, tables,
#' Methods and R code, then one Methods paragraph and one R script for them
#' all, and what else was tried.
#'
#' @param tried  Say what else was tried (the visit log's entries that are
#'               not kept, failures too)?
#' @return `list(items, methods, code, tried)`; each item has `image_url`,
#'         `tables`, `methods` and `warnings`, or `error`.
#' @noRd
api_report_view <- function (REQ, tried = TRUE) {
  report_job(REQ, "view", tried, function (result) {
    client <- REQ[['SESSION']][['client_temp']]
    list(
      items   = lapply(result[['items']], function (it) {
        it[['image_url']] <- if (!is.null(it[['file']])) unbox(paste0(client, "/", it[['file']]))
        it[['file']]      <- NULL
        it
      }),
      methods = list(text = unbox(result[['methods']][['text']]), references = as.character(result[['methods']][['references']])),
      code    = unbox(result[['code']]),
      tried   = result[['tried']] )
  })
}


#' The Report as a file: a self-contained HTML page (`"html"`), a zip of the
#' page with every figure, table, the Methods and the R script (`"zip"`),
#' or a Word document made by pandoc from the page (`"docx"`).
#' @return `list(download_url, filename)`.
#' @noRd
api_report_download <- function (REQ, format, tried = TRUE) {
  report_job(REQ, format, tried, function (result) list(
    download_url = unbox(paste0(REQ[['SESSION']][['client_temp']], "/", result[['file']])),
    filename     = unbox(result[['filename']]) ))
}


#' The worker job behind the Report's view and downloads. The worker says
#' which results are made from data that changed since they were kept
#' (`kept_changed_note()`), from the file's hash.
#' @noRd
report_job <- function (REQ, what, tried, finish) {

  DB       <- REQ[['DB']]
  session  <- REQ[['SESSION']]
  rows     <- report_rows(DB, working_copy(session))
  if (nrow(rows) == 0 && what != "view") stop_user("The report has no results yet. Keep a result on a page first.")

  items <- lapply(seq_len(nrow(rows)), function (i) {
    r <- rows[i, ]
    # A second project is opened for whoever asks for the Report, now: one
    # they cannot open leaves its result out, saying so, whoever kept it.
    opened <- if (r$page %in% built_pages()) second_open(REQ, r$page, report_request(r$request))
    list(
      second = opened[['second']],
      unavailable = if (!is.null(opened[['need']])) second_words[['report']],
      # What the worker needs to say whether the data changed since.
      made_from = r$made_from, kept_utc = format(r$kept_utc, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
      item_id = r$item_id, page = r$page, label = page_label(r$page), caption = r$caption, note = r$note,
      summary = r$summary, request = jsonlite::fromJSON(r$request, simplifyVector = FALSE),
      workflow = workflow_label(r$workflow, r$workflow_step) %||% "",
      workflow_title = workflow_label(r$workflow) %||% "",
      image   = jsonlite::fromJSON(r$image, simplifyVector = TRUE), state = r$state )
  })

  visits <- if (isTRUE(tried)) {
    v <- visit_rows(DB, working_copy(session))
    v <- v[is.na(v$kept), , drop = FALSE]
    lapply(seq_len(nrow(v)), function (i) {
      out <- list(
        page = v$page[[i]], label = page_label(v$page[[i]]), summary = v$summary[[i]], outcome = v$outcome[[i]],
        message = v$message[[i]], n_runs = v$n_runs[[i]], who = v$who[[i]],
        last_utc = format(v$last_utc[[i]], "%Y-%m-%d %H:%M", tz = "UTC") )
      if (!shows_names(session)) out[['who']] <- NULL
      out
    })
  }

  sql     <- "SELECT title FROM projects WHERE project_id = ?"
  project <- db_query(DB, sql, "RJob1", list(session[['project_id']])) %||% ""
  names   <- vapply(known_summary(REQ)[['fields']], function (f) as.character(f[['name']]), character(1))

  job(
    fn   = "work_report",
    args = list(
      ctx       = worker_ctx(REQ[['CONFIG']]),
      file      = biom_path(REQ, session[['bf_id']]),
      out_dir   = session[['server_temp']],
      items     = items,
      file_hash = file_hash(DB, session[['bf_id']]),
      what      = what,
      tried     = visits,
      project   = project,
      versions  = software_versions(),
      code_file = paste0(
        REQ[['CONFIG']][['base_url']], "/", session[['draft_key']],
        "/full.", if (any(grepl("/", names, fixed = TRUE))) "json" else "hdf5" ) ),
    cpus   = Inf,
    finish = function (result) {
      if (!second_kept(REQ, lapply(items, `[[`, "second"))) stop_forbidden(second_words[['ended']])
      finish(result)
    })
}
