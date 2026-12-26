#______________________________________________________________________________
# Uploads and exports for the open project: the main-process parts. The
# file reading and writing is done by `work_import()`, `work_component()`
# and `work_export()` in `R/worker.R`.
#______________________________________________________________________________


#______________________________________________________________________________
#' Save an uploaded file where a worker can read it.
#' @return The path. The handler removes the file when its job ends, and
#'         the cleanup timer does if the server stopped before that.
#' @noRd
save_upload <- function (REQ, upload) {
  infile <- tempfile(pattern = "upload_", tmpdir = REQ[['SESSION']][['server_temp']])
  writeBin(object = upload[['value']], con = infile)
  infile
}


#______________________________________________________________________________
#' What to do when the job that reads an upload fails: remove the file, and
#' let the router answer as it does for any error.
#' @return A function for `job()`'s `failed`.
#' @noRd
upload_failed <- function (infile) {
  function (e) {
    unlink(infile)
    stop(upload_error(e))
  }
}


#' The error to answer a failed upload with. The libraries that read a file are
#' compiled code, which a damaged file, or one made for it, can end together with
#' the worker. That is the file's fault, as far as its sender is concerned. (The
#' log has `worker_lost`.)
#' @noRd
upload_error <- function (e) {
  if (!inherits(e, "atima_worker_lost")) return (e)
  http_condition(
    status  = 400L,
    message = "This file could not be read: the process that was reading it ended. The file may be damaged. Nothing was changed.",
    detail  = conditionMessage(e) )
}


#______________________________________________________________________________
#' The largest upload the server accepts, in megabytes (`run()`'s
#' `max_upload_mb`).
#' @noRd
max_upload_mb <- function (CONFIG) {
  as.integer(CONFIG[['max_upload_mb']] %||% 50L)
}


#______________________________________________________________________________
#' A project title from an uploaded file's name: the name without its
#' directory, its file type and its compression ("gut study.biom.gz" gives
#' "gut study").
#' @noRd
upload_title <- function (filename) {
  title <- upload_name(filename) %||% ""
  title <- sub("\\.(gz|bz2)$", "", title, ignore.case = TRUE)
  title <- sub("\\.(biom|txt|tab|tsv|csv|json|hdf5|h5|qza|shared)$", "", title, ignore.case = TRUE)
  substr(title, 1, 100)
}


#______________________________________________________________________________
#' Accept a file from the user as a new project; switch to that project.
#'
#' The file is a BIOM file or a table of counts in delimited text
#' (`R/import.R`).
#'
#' Counts that are not whole numbers are kept as they are: the project's
#' data type, detected here and confirmed by the user on the screen that
#' follows, says what they are (`R/project-state.R`).
#'
#' @return list(BIOM, tree_node, notes). `notes` is what the user should
#'         know about the file that was read; see `work_import()`.
#' @noRd
api_upload_biom <- function (REQ, biom_file) {

  infile <- save_upload(REQ, biom_file)

  # Use the file's name as the project's title.
  title <- upload_title(biom_file[['filename']])

  job(
    fn     = "work_import",
    args   = list(
      ctx      = worker_ctx(REQ[['CONFIG']]),
      infile   = infile,
      title    = title,
      filename = biom_file[['filename']] ),
    failed = upload_failed(infile),
    finish = function (imported) {

      unlink(infile)

      DB         <- REQ[['DB']]
      user_id    <- REQ[['SESSION']][['user_id']]
      session_id <- REQ[['SESSION']][['session_id']]

      project_id <- add_project(REQ, imported)

      # Create and switch to a new draft for this project.
      db_update(
        DB       = DB,
        table    = 'sessions',
        id       = session_id,
        err_code = "AUBiom1",
        draft_id = create_draft(DB, project_id) )

      resume_session(REQ)

      sql <- paste0(
        "SELECT * FROM permissions",
        " LEFT JOIN projects USING (project_id)",
        " WHERE user_id = ? AND project_id = ?" )
      row <- db_query(DB, sql, "AUBiom2", list(user_id, project_id))

      list(
        BIOM      = biom_reply(REQ, imported[['data']]),
        tree_node = tree_node(row),
        notes     = as.character(imported[['notes']]) )
    })
}


#______________________________________________________________________________
#' Replace the working copy's metadata, taxonomy or tree with a file (or
#' give it a tree): a table for the first two, a Newick tree for the third,
#' read as an import reads them (`replace_component()`, `R/import.R`).
#'
#' @param check  Read the file and say what it would change, without
#'               changing anything: the browser asks before samples,
#'               features or columns leave the project.
#' @return list(BIOM, notes). `notes` says what the new part made the
#'         project lose, such as samples the new metadata does not list.
#'         With `check`: list(changes, had), `work_component()`'s.
#' @noRd
api_upload_component <- function (REQ, component, component_file, check = FALSE) {

  infile <- save_upload(REQ, component_file)

  job(
    fn   = "work_component",
    args = list(
      ctx       = worker_ctx(REQ[['CONFIG']]),
      file      = biom_path(REQ, REQ[['SESSION']][['bf_id']]),
      component = component,
      infile    = infile,
      filename  = component_file[['filename']],
      check     = check ),
    failed = upload_failed(infile),
    finish = function (result) {
      unlink(infile)
      if (check) return (list(changes = result[['changes']], had = unbox(result[['had']])))
      fitted <- update_draft(REQ, result[['file']], result[['data']])
      list(
        BIOM  = biom_reply(REQ, result[['data']]),
        notes = c(as.character(result[['notes']]), fitted) )
    })
}


#______________________________________________________________________________
#' The layouts mieco's `plot_tree()` offers (its schema's choices for
#' `type`), and the one the Tree opens on: atima's, the circular layout,
#' while mieco offers it; else mieco's default.
#' @return list(choices, default)
#' @noRd
tree_types <- function () {
  type    <- schema_once("tree_type_param", Filter(function (p) identical(p[['name']], "type"), mieco::mieco_schema("plot_tree")[['params']])[[1]])
  choices <- as.character(type[['choices']])
  list(choices = choices, default = if (tree_type_default %in% choices) tree_type_default else as.character(type[['default']]))
}

# The layout the Tree opens on, when mieco offers it (`tree_types()`).
tree_type_default <- "circular"


#______________________________________________________________________________
#' Draw the working copy's tree, in a layout mieco offers, to a PNG the
#' browser shows. Each drawing is kept, by the stored file, the layout and
#' the labels, for the session, as exports are.
#'
#' @param type    One of `tree_types()`; its default when not given.
#' @param labels  The tips' names: `auto` (all of them up to 60 tips, as
#'                mieco does), `all` or `none`.
#' @return list(image_url, type, types, n_tips)
#' @noRd
api_tree_plot <- function (REQ, type = NULL, labels = "auto") {

  types <- tree_types()
  type  <- type %||% types[['default']]
  if (!type %in% types[['choices']])
    stop_user("A tree can be drawn as ", paste(types[['choices']], collapse = ", "), "; not as ", type, ".")

  bf_id       <- REQ[['SESSION']][['bf_id']]
  filepath    <- sprintf("%i/tree_%s_%s.png", bf_id, type, labels)
  server_uri  <- paste0(REQ[['SESSION']][['server_temp']], "/", filepath)
  resp        <- function (n_tips) list(
    image_url = unbox(paste0(REQ[['SESSION']][['client_temp']], "/", filepath)),
    type      = unbox(type),
    types     = types[['choices']],
    n_tips    = unbox(as.integer(n_tips)) )

  # Drawn already during this session: its number of tips is kept beside it.
  tips_file <- paste0(server_uri, ".tips")
  if (file.exists(server_uri) && file.exists(tips_file)) {
    Sys.setFileTime(server_uri, Sys.time())
    return (resp(readLines(tips_file, warn = FALSE)[[1]]))
  }

  job(
    fn   = "work_tree_plot",
    args = list(
      ctx    = worker_ctx(REQ[['CONFIG']]),
      src    = biom_path(REQ, bf_id),
      dest   = server_uri,
      type   = type,
      labels = labels ),
    finish = function (result) resp(result[['n_tips']]) )
}


#______________________________________________________________________________
# Everything `api_export()` can be asked for.
export_whats <- c(
  "metadata", "taxonomy", "tree", "biom", "counts", "xlsx", "qiime2", "mothur", "phyloseq", "se", "tse" )

# What the exports that need a package make, as an error message calls it.
export_makes <- list(
  xlsx     = "Excel files",
  qiime2   = "zip files",
  mothur   = "zip files",
  phyloseq = "phyloseq files",
  se       = "SummarizedExperiment files",
  tse      = "TreeSummarizedExperiment files" )


#' The packages an export needs that atima does not import.
#' @return A character vector; empty for most exports.
#' @noRd
export_needs <- function (what) {
  switch(
    EXPR     = what,
    xlsx     = "openxlsx",
    qiime2   = "zip",
    mothur   = "zip",
    phyloseq = "phyloseq",
    se       = c("SummarizedExperiment", "S4Vectors"),
    tse      = c("TreeSummarizedExperiment", "S4Vectors"),
    character(0) )
}


#' The exports this server can make: all of them, less those that need a
#' package it does not have. The browser and the MCP tool offer only these.
#' @noRd
export_choices <- function () {
  schema_once("exports", Filter(x = export_whats, function (what) {
    all(vapply(export_needs(what), has_package, logical(1))) }))
}


#' The file extension of an export.
#' @param format  For `biom`: `json`, `hdf5` or `tab`.
#' @noRd
export_ext <- function (what, format = "json") {
  if (what %in% c("metadata", "taxonomy") && format == "tab") return ("tsv")
  switch(
    EXPR     = what,
    tree     = "tre",
    biom     = format,
    counts   = "tsv",
    xlsx     = "xlsx",
    qiime2   = "zip",
    mothur   = "zip",
    phyloseq = "rds",
    se       = "rds",
    tse      = "rds",
    "csv" )
}


#______________________________________________________________________________
#' Write part of the open project to a file the browser can download.
#'
#' @param what    `metadata`, `taxonomy`, `tree`, `biom`, `counts` (the
#'                counts as tab-separated text, a feature to a row),
#'                `xlsx` (an Excel workbook of the data), `qiime2` or
#'                `mothur` (a zip of the files that program reads), or for
#'                R, as `.rds`: `phyloseq`, `se` (a SummarizedExperiment)
#'                or `tse` (a TreeSummarizedExperiment).
#' @param format  For `biom`: `json`, `hdf5` or `tab`. For `metadata` and
#'                `taxonomy`: `tab` for tab-separated text, else CSV.
#' @param source  `saved`: the saved project; `copy`: the caller's working
#'                copy, with its unsaved changes.
#' @return list(download_url)
#' @noRd
api_export <- function (REQ, what, format = "json", source = "saved") {

  DB          <- REQ[['DB']]
  project_id  <- REQ[['SESSION']][['project_id']]
  client_temp <- REQ[['SESSION']][['client_temp']]
  server_temp <- REQ[['SESSION']][['server_temp']]

  sql     <- "SELECT * FROM projects WHERE project_id = ?"
  project <- db_query(DB, sql, "AExpo1", list(project_id), req1 = TRUE)

  # Some exports are written with a package that is only suggested.
  needs   <- export_needs(what)
  missing <- needs[!vapply(needs, has_package, logical(1))]
  if (length(missing) > 0)
    stop_user(
      "This server cannot make ", export_makes[[what]], ": the ", missing[[1]],
      " package is not installed.")

  biom_file_id <- if (source == "copy") REQ[['SESSION']][['bf_id']] else project[['bf_id']]

  # The workbook's rarefied sheets are at the preparation depth of the
  # project exported: the saved one's, or the working copy's.
  depth <- NULL
  if (what == "xlsx") {
    state <- if (source == "copy") REQ[['SESSION']][['state']] else project[['state']]
    prep  <- state_parse(state)[['preparation']][['depth']]
    depth <- if (identical(prep[['route']], "rarefy")) as.integer(prep[['depth']])
  }

  terms      <- c(what, if (what == "biom" || (what %in% c("metadata", "taxonomy") && format == "tab")) format, if (!is.null(depth)) depth)
  filepath   <- sprintf("%i/%s_%i.%s", biom_file_id, paste(terms, collapse = "_"), biom_file_id, export_ext(what, format))
  server_uri <- paste0(server_temp, "/", filepath)
  resp       <- list('download_url' = unbox(paste0(client_temp, "/", filepath)))

  # Already exported during this session.
  if (file.exists(server_uri)) {
    Sys.setFileTime(server_uri, Sys.time())
    return (resp)
  }

  job(
    fn   = "work_export",
    args = list(
      ctx         = worker_ctx(REQ[['CONFIG']]),
      src         = biom_path(REQ, biom_file_id),
      dest        = server_uri,
      what        = what,
      format      = format,
      title       = project[['title']],
      description = project[['description']],
      depth       = depth ),
    finish = function (result) resp )
}
