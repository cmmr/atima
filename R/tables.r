#______________________________________________________________________________
# The metadata and taxonomy tables of the open project.
#
# The `api_*()` handlers run in the main process and only describe a job.
# `dt_page()`, `metadata_thead()` and `taxonomy_thead()` are the pure parts
# that a worker applies to the data (`work_table_page()`,
# `work_table_head()` in `R/worker.R`). They build HTML from names and
# values that came out of an uploaded file, so they escape all of them.
#______________________________________________________________________________


#' A job on the session's stored file.
#' @noRd
biom_job <- function (REQ, fn, ...) {
  job(fn, list(
    ctx = worker_ctx(REQ[['CONFIG']]),
    src = biom_path(REQ, REQ[['SESSION']][['bf_id']]),
    ... ))
}


#______________________________________________________________________________
#' Provide server side paging of the METADATA DataTable.
#'
#' @return list(draw, recordsTotal, recordsFiltered, data)
#'         as per https://datatables.net/manual/server-side .
#' @noRd
api_metadata_dt <- function (
    REQ, columns=NULL, draw=1L, start=0L, length=10L,
    search=list(value="", regex=FALSE), order=list(column=0L, dir="asc")) {

  biom_job(
    REQ, "work_table_page", what = "metadata",
    draw = draw, start = start, length = length, search = search, order = order )
}


#______________________________________________________________________________
#' Provide server side paging of the TAXONOMY DataTable.
#'
#' @return list(draw, recordsTotal, recordsFiltered, data)
#'         as per https://datatables.net/manual/server-side .
#' @noRd
api_taxonomy_dt <- function (
    REQ, columns=NULL, draw=1L, start=0L, length=10L,
    search=list(value="", regex=FALSE), order=list(column=0L, dir="asc")) {

  biom_job(
    REQ, "work_table_page", what = "taxonomy",
    draw = draw, start = start, length = length, search = search, order = order )
}


#______________________________________________________________________________
#' The double header row of the METADATA DataTable.
#' @return list(html)
#' @noRd
api_metadata_thead <- function (REQ) {
  biom_job(REQ, "work_table_head", what = "metadata")
}


#______________________________________________________________________________
#' The header row of the TAXONOMY DataTable.
#' @return list(html)
#' @noRd
api_taxonomy_thead <- function (REQ) {
  biom_job(REQ, "work_table_head", what = "taxonomy")
}


#______________________________________________________________________________
#' User wants to change numeric <=> categorical.
#' @return list(BIOM)
#' @noRd
api_metadata_change_class <- function (REQ, col_num) {

  job(
    fn   = "work_change_class",
    args = list(
      ctx     = worker_ctx(REQ[['CONFIG']]),
      file    = biom_path(REQ, REQ[['SESSION']][['bf_id']]),
      col_num = col_num ),
    finish = function (result) {
      notes <- update_draft(REQ, result[['file']], result[['data']])
      list(BIOM = biom_reply(REQ, result[['data']]), notes = as.character(notes))
    })
}


#______________________________________________________________________________
#' User wants a categorical field's levels in another order.
#' @param field   The field's name.
#' @param levels  Its levels in the order wanted; see `work_level_order()`.
#' @return list(BIOM)
#' @noRd
api_metadata_level_order <- function (REQ, field, levels) {

  job(
    fn   = "work_level_order",
    args = list(
      ctx    = worker_ctx(REQ[['CONFIG']]),
      file   = biom_path(REQ, REQ[['SESSION']][['bf_id']]),
      field  = field,
      levels = levels ),
    finish = function (result) {
      notes <- update_draft(REQ, result[['file']], result[['data']])
      list(BIOM = biom_reply(REQ, result[['data']]), notes = as.character(notes))
    })
}


#______________________________________________________________________________
#' User wants colors of their own for the groups of a categorical field.
#' @param field   The field's name.
#' @param colors  Group name to color; see `work_group_colors()`.
#' @param reset   Remove the field's colors first.
#' @param gradient  For a numeric field instead: its gradient's id, or ""
#'                  to take it away.
#' @param symbols   Instead: its groups' plotting symbols (group name to
#'                  `pch`); none takes them away.
#' @return list(BIOM)
#' @noRd
api_metadata_colors <- function (REQ, field, colors = character(0), reset = FALSE, gradient = NULL, symbols = NULL) {

  job(
    fn   = "work_group_colors",
    args = list(
      ctx    = worker_ctx(REQ[['CONFIG']]),
      file   = biom_path(REQ, REQ[['SESSION']][['bf_id']]),
      field  = field,
      colors = colors,
      reset  = reset,
      gradient = gradient,
      symbols = symbols ),
    finish = function (result) {
      notes <- update_draft(REQ, result[['file']], result[['data']])
      list(BIOM = biom_reply(REQ, result[['data']]), notes = as.character(notes))
    })
}


#______________________________________________________________________________
#' Construct the HTML to define the double header row for the
#' METADATA DataTable. Two header rows: Column Name and Column Class.
#'
#' @param df  The metadata table.
#' @return A <thead/> html string.
#' @noRd
metadata_thead <- function (df) {

  # A numeric column's header is aligned to the right, as its values are
  # (`class="num"`, which the browser gives the column's cells too).
  num      <- vapply(df, is.numeric, logical(1))
  colnames <- paste0(ifelse(num, "<th class='num'>", "<th>"), html_escape(colnames(df)), "</th>")
  classes  <- sapply(
    X         = seq_len(ncol(df)),
    USE.NAMES = FALSE,
    function (i) {

      vals      <- df[[i]]
      curr_type <- ifelse(is.numeric(vals), "numeric", "categorical")

      td <- if (curr_type == "numeric") "<td class='num'>" else "<td>"

      if (i == ".sample")
        return (paste0(td, curr_type, "</td>"))

      if (!all(is.na(vals) | grepl("^[\\+\\-]{0,1}[0-9]*\\.{0,1}[0-9]*$", vals)))
        return (paste0(td, curr_type, "</td>"))

      return (paste0(
        td, "<select class='numcat' data-colnum='", (i - 1), "'>",
        "<option", ifelse(curr_type == "numeric", " selected", ""), ">numeric</option>",
        "<option", ifelse(curr_type == "numeric", "", " selected"), ">categorical</option>",
        "</select></td>" ))
    })

  sprintf(
    fmt = "<thead><tr>%s</tr><tr>%s</tr></thead>",
    paste(colnames, collapse = ""),
    paste(classes, collapse = "") )
}


#______________________________________________________________________________
#' Construct the HTML to define the header row for the dynamically defined
#' TAXONOMY DataTable.
#'
#' @param df  The taxonomy table.
#' @return A <thead/> html string.
#' @noRd
taxonomy_thead <- function (df) {
  colnames <- paste("<th>", html_escape(colnames(df)), "</th>")
  colnames <- paste(colnames, collapse = "")
  sprintf("<thead><tr>%s</tr></thead>", colnames)
}


#______________________________________________________________________________
#' Handle server-side paging of a table.
#'
#' The browser puts the cell values it is sent into the page as HTML, so
#' they are escaped here, after searching and sorting.
#'
#' @param df      The table: a data frame, or a character matrix.
#' @param draw    A number the browser sends, returned as it is, by which
#'                it tells its requests apart.
#' @param start   The first row of the page, counting from 0.
#' @param length  The number of rows in a page.
#' @param search  `list(value = <text>)`: keep the rows in which any cell
#'                contains the text, ignoring case.
#' @param order   One or more `list(column = <number from 0>, dir = "asc" or
#'                "desc")`. Numeric columns are sorted as numbers.
#'
#' @return list(draw, recordsTotal, recordsFiltered, data). The values in
#'         `data`, a character matrix, are HTML-escaped strings.
#' @noRd
dt_page <- function (
    df, draw=1L, start=0L, length=10L,
    search=list(value="", regex=FALSE), order=list(column=0L, dir="asc")) {

  # Rows are chosen and arranged by number, in the table as it was given,
  # so that a column of numbers is sorted as numbers. The text of the
  # cells is only for searching and for the answer.
  # (`as.matrix()` would pad numbers with spaces to a common width.)
  text <- if (is.matrix(df)) df else matrix(
    data     = unlist(lapply(df, as.character), use.names = FALSE),
    nrow     = nrow(df),
    dimnames = list(NULL, colnames(df)) )
  rows <- seq_len(nrow(text))
  recordsTotal <- nrow(text)

  # Coerce inputs into expected formats
  draw   <- as.integer(draw)
  start  <- as.integer(start) + 1
  length <- as.integer(length)

  # Filter by global search term
  term <- if (is.list(search)) search[['value']]
  if (!is_scalar_character(term) || is.na(term)) stop_user("Argument 'search' must have the text to look for as its 'value'.")
  if (nzchar(term)) {
    pattern <- tolower(term)
    rows    <- rows[apply(tolower(text), 1L, function (row) {
      any(grepl(pattern, row, fixed = TRUE)) })]
  }
  recordsFiltered <- length(rows)

  # Sort by the `order` arguments: one list per sort column. Applied last
  # to first, each keeping ties as they were, so the first decides.
  if (is.list(order) && !is.null(names(order))) order <- list(order)
  for (by in rev(order)) {
    column     <- if (is.list(by) && is_scalar_integerish(by[['column']])) as.integer(by[['column']]) + 1L else NA
    decreasing <- is.list(by) && identical(by[['dir']], "desc")
    if (is.na(column) || column < 1 || column > ncol(text))
      stop_user("There is no column ", column, " to sort by.")
    values <- if (is.matrix(df)) df[rows, column] else df[[column]][rows]
    if (is.factor(values)) values <- as.character(values)
    rows   <- rows[base::order(values, decreasing = decreasing, method = "radix")]
  }

  # Hand back just a page's worth of rows.
  at   <- seq_along(rows)
  rows <- rows[at >= start & at < start + length]
  page <- text[rows,,drop=FALSE]
  page[] <- html_escape(page)
  rownames(page) <- NULL

  return (list(
    draw            = unbox(as.integer(draw)),
    recordsTotal    = unbox(recordsTotal),
    recordsFiltered = unbox(recordsFiltered),
    data            = page ))
}

