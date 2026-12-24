#______________________________________________________________________________
# The Report, made in a worker (`api_report_view()`,
# `api_report_download()` in `R/report-items.R`).
#
# Each kept result is made again from its request as the browser sent it
# and the project's state when it was kept (`work_page()`, which checks the
# request and takes the steps from the cache). Then:
#
#  * one Methods paragraph for them all: the preparation once (what only
#    some share, said of them), the steps in order, one list of references
#    (`methods_compose()`);
#  * one R script that makes every kept result again, in order: the data
#    read once, the preparation written again only where it changes;
#  * "What else was tried": the visit log's entries that are not kept,
#    failures too, unless the user switched it off.
#
# The downloads are a self-contained HTML page (figures embedded as PNG), a
# zip of that page with each figure as PNG, SVG and PDF, each table as CSV,
# the Methods and the R script, and a Word document that pandoc makes from
# the page.
#______________________________________________________________________________


#' Make the Report, or one of its downloads.
#'
#' @param items    The kept results, in order: `list(item_id, page, label,
#'                 caption, note, summary, request, image, state, workflow,
#'                 workflow_title, made_from, kept_utc)`: `workflow` and
#'                 `workflow_title` say which guided workflow and step a
#'                 result was kept from ("" if none); `made_from` and
#'                 `kept_utc` what it was made from and when
#'                 (`kept_changed_note()`); `second`, the second project it
#'                 borrows the table of (`second_open()`), or `unavailable`,
#'                 why the reader cannot have it.
#' @param what     `"view"`, `"html"`, `"zip"` or `"docx"`.
#' @param tried    What else was tried (`report_job()`), or `NULL`.
#' @param project  The project's title.
#' @param versions From `software_versions()`.
#' @param file_hash  The hash of `file`'s content (`biom_files.hash`).
#' @return For `"view"`: `list(items, methods, code, tried)`. Else
#'         `list(file, filename)`.
#' @noRd
work_report <- function (ctx, file, out_dir, items, what, tried = NULL, project = "", versions = list(), code_file = "full.hdf5", file_hash = "") {

  worker_init(ctx)

  # Which results are made from data that changed since they were kept.
  if (any(!is.na(unlist(lapply(items, `[[`, "made_from"))))) {
    detected <- cached_summary(ctx, file)[['detected']]
    for (i in seq_along(items)) if (is.null(items[[i]][['unavailable']]))
      items[[i]][['changed']] <- kept_changed_note(items[[i]][['made_from']], file_hash, items[[i]][['state']], detected, items[[i]][['kept_utc']], items[[i]][['second']][['print']])
  }
  full <- what == "zip"
  made <- lapply(items, function (it) report_make(ctx, file, out_dir, it, code_file, full))
  ok   <- vapply(made, function (m) is.null(m[['error']]), logical(1))

  labels  <- vapply(items, report_label, "")
  methods <- methods_compose(lapply(made[ok], function (m) m[['methods']][['parts']]), labels = labels[ok])
  code    <- report_code(made, labels)

  if (what == "view") {
    return (list(
      items = lapply(seq_along(items), function (i) {
        it <- items[[i]]
        m  <- made[[i]]
        c(
          lapply(it[c("item_id", "page", "label", "caption", "note", "summary")], unbox),
          if (nzchar(it[['workflow']] %||% "")) list(workflow_label = unbox(it[['workflow']])),
          if (nzchar(it[['changed']] %||% "")) list(data_changed = unbox(it[['changed']])),
          if (!is.null(m[['error']])) list(error = unbox(m[['error']]))
          else list(
            file     = m[['file']],
            tables   = m[['tables']],
            methods  = list(text = unbox(m[['methods']][['text']])),
            notes    = as.character(m[['notes']]),
            warnings = as.character(m[['warnings']]) ))
      }),
      methods = methods,
      code    = code,
      tried   = lapply(tried, function (t) lapply(t, unbox)) ))
  }

  base <- paste0("report-", safe_filename(project, "project"))
  tag  <- substr(hash_key("rep", list(vapply(made, function (m) m[['file']] %||% "", ""), what, length(tried))), 5, 14)
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

  html <- report_html(items, made, methods, tried, project, versions, embed = what != "docx", dir = out_dir)

  if (what == "html") {
    name <- paste0(tag, "-", base, ".html")
    write_text(html, file.path(out_dir, name))
    return (list(file = name, filename = paste0(base, ".html")))
  }

  if (what == "docx") {
    if (!pandoc::pandoc_available())
      stop_user("Word documents are made by pandoc, which this server does not have. Download the page (HTML) instead.")
    src  <- file.path(out_dir, paste0(tag, "-", base, "-docx.html"))
    name <- paste0(tag, "-", base, ".docx")
    write_text(html, src)
    on.exit(unlink(src), add = TRUE)
    pandoc_convert(file = src, from = "html", to = "docx", output = file.path(out_dir, name), args = c("--resource-path", out_dir))
    return (list(file = name, filename = paste0(base, ".docx")))
  }

  # The zip.
  dir <- tempfile("report_")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  dir.create(file.path(dir, "figures"), recursive = TRUE)
  dir.create(file.path(dir, "tables"))
  write_text(html, file.path(dir, "report.html"))

  for (i in which(ok)) {
    it   <- items[[i]]
    stem <- sprintf("%02d-%s", i, safe_filename(labels[[i]], it[['page']]))
    for (fmt in zip_formats) {
      fig <- if (fmt == "png") made[[i]] else report_make(ctx, file, out_dir, it, code_file, format = fmt)
      if (is.null(fig[['error']])) file.copy(file.path(out_dir, fig[['file']]), file.path(dir, "figures", paste0(stem, ".", fmt)))
    }
    frames <- made[[i]][['frames']]
    for (j in seq_along(frames))
      write_csv(frames[[j]][['df']], file.path(dir, "tables", sprintf("%s-%02d-%s.csv", stem, j, safe_filename(frames[[j]][['title']], "table"))))
  }
  write_text(methods_plain(methods), file.path(dir, "methods.txt"))
  write_text(code, file.path(dir, "report.R"))
  write_text(report_readme(items, made, project, versions, labels, tried), file.path(dir, "README.txt"))

  name <- paste0(tag, "-", base, ".zip")
  zip::zip(file.path(out_dir, name), list.files(dir, recursive = TRUE), root = dir, mode = "mirror")
  list(file = name, filename = paste0(base, ".zip"))
}


#' What a kept result is called: its caption, else its page's label.
#' @noRd
report_label <- function (item) {
  if (nzchar(item[['caption']] %||% "")) item[['caption']] else item[['label']]
}


#' One kept result made again: what `work_page()` returns, or `list(error)`
#' when it cannot be (its settings no longer suit the project).
#' @noRd
report_make <- function (ctx, file, out_dir, item, code_file, full = FALSE, format = "png") {
  if (!is.null(item[['unavailable']])) return (list(error = item[['unavailable']]))
  image <- tryCatch(check_image(c(list(format = format), item[['image']])), error = function (e) check_image(list(format = format)))
  state <- state_parse(item[['state']] %||% "{}")
  tryCatch(
    expr  = {
      res <- work_page(ctx, file, out_dir, item[['page']], item[['request']], state, image, checked = FALSE, code_file = code_file, full = full, second = item[['second']])
      if (!is.null(res[['needs']])) list(error = paste(vapply(res[['needs']], `[[`, "", "message"), collapse = " "))
      # A report says what the preparation left out with each result.
      # And what separate tests of the levels of a split do not say.
      else c(res[setdiff(names(res), c("warnings", "prep_warnings", "notes"))],
             list(warnings = c(res[['prep_warnings']], res[['warnings']]), notes = c(res[['notes']], res[['split']][['note']])))
    },
    error = function (e) list(error = plain_message(e)) )
}


#______________________________________________________________________________
#' One R script for every kept result, in order: the packages and the data
#' once, the preparation again only where it changes, then each result's
#' steps and figure under its number and caption.
#'
#' A caption is what somebody typed, and somebody else runs the script: each
#' stays on its comment's line (`code_comment()`).
#' @noRd
report_code <- function (made, labels) {

  # The packages and the file come first, whichever is the first result that
  # could be made: one that could not (a second project the reader cannot
  # open) is a comment, and may be the first.
  out  <- (Find(function (m) !is.null(m[['sections']]), made) %||% list())[['sections']][['head']]
  last <- NULL
  read <- FALSE   # has the file been read before?

  for (i in seq_along(made)) {
    sec <- made[[i]][['sections']]
    if (is.null(sec)) {
      out <- c(out, "", code_comment(sprintf("%i. %s: could not be made again (%s)", i, labels[[i]], made[[i]][['error']] %||% "unknown")))
      next
    }
    out <- c(out, "", code_comment(sprintf("%i. %s %s", i, labels[[i]], strrep("-", max(3L, 72L - nchar(labels[[i]]) - nchar(i))))))
    # The preparation changes the object read (`biom <- ...`): another
    # starts from the file again, and so does what follows a result that put
    # a column of it in another order.
    if (!read || !identical(sec[['prep']], last))
      out <- c(out, "", if (read) utils::tail(sec[['head']], 1), sec[['prep']])
    out  <- c(out, "", sec[['body']])
    last <- if (!isTRUE(sec[['alters']])) sec[['prep']]
    read <- TRUE
  }

  paste(c(out, ""), collapse = "\n")
}


#' Text as a comment of an R script: on one line, whatever is in it.
#' @noRd
code_comment <- function (text) paste("#", gsub("[[:cntrl:]\u0085\u2028\u2029]+", " ", text))


#______________________________________________________________________________
#' The Report as one HTML page.
#'
#' @param embed  Figures as data URIs (a page that stands alone), else by
#'               file name in `dir` (for pandoc).
#' @noRd
report_html <- function (items, made, methods, tried, project, versions, embed = TRUE, dir = NULL) {

  e <- html_escape
  title <- if (nzchar(project)) sprintf("Report: %s", project) else "Report"

  figure <- function (m) {
    path <- file.path(dir, m[['file']])
    src  <- if (embed) paste0("data:image/png;base64,", base64_file(path)) else m[['file']]
    sprintf('<img src="%s" alt="">', src)
  }

  # A table as wide as its content; a column of numbers, its header too,
  # aligned to the right (`report_num_columns()`).
  table <- function (t) {
    shown <- utils::head(table_row_list(t), report_table_rows)
    num   <- report_num_columns(shown, length(unlist(t[['columns']])))
    open  <- function (tag) ifelse(num, sprintf('<%s class="num">', tag), sprintf("<%s>", tag))
    head  <- paste0("<tr>", paste0(open("th"), e(as.character(unlist(t[['columns']]))), "</th>", collapse = ""), "</tr>")
    rows  <- vapply(shown, FUN.VALUE = "", function (r)
      paste0("<tr>", paste0(open("td"), e(vapply(r, function (v) if (is.null(v) || (length(v) == 1 && is.na(v))) "" else as.character(v), "")), "</td>", collapse = ""), "</tr>"))
    more <- if (as.integer(t[['n_rows']]) > report_table_rows)
      sprintf('<p class="note">The first %i of %s rows; the zip has every row.</p>', report_table_rows, format(as.integer(t[['n_rows']]), big.mark = ","))
    paste0(sprintf("<h4>%s</h4>", e(t[['title']])), '<div class="table"><table>', head, paste(rows, collapse = ""), "</table></div>", more %||% "")
  }

  sections <- vapply(seq_along(items), FUN.VALUE = "", function (i) {
    it <- items[[i]]
    m  <- made[[i]]
    paste0(
      sprintf('<section><h2>%i. %s</h2>', i, e(report_label(it))),
      if (nzchar(it[['caption']] %||% "")) sprintf('<p class="page">%s</p>', e(it[['label']])) else "",
      if (nzchar(it[['workflow']] %||% "")) sprintf('<p class="page">From %s</p>', e(it[['workflow']])) else "",
      if (nzchar(it[['changed']] %||% "")) sprintf('<p class="changed">%s</p>', e(it[['changed']])) else "",
      if (!is.null(m[['error']])) sprintf('<p class="error">This result could not be made again: %s</p>', e(m[['error']]))
      else paste0(
        figure(m),
        if (length(m[['notes']]) > 0) sprintf('<p class="note">%s</p>', e(paste(m[['notes']], collapse = " "))) else "",
        if (nzchar(it[['note']] %||% "")) paste0("<p>", e(it[['note']]), "</p>") else "",
        paste(vapply(m[['tables']], table, ""), collapse = "") ),
      sprintf('<p class="settings">Settings: %s</p>', e(it[['summary']])),
      "</section>" )
  })

  tried_html <- if (length(tried) > 0) paste0(
    "<section><h2>What else was tried</h2>",
    "<p>Settings that were run on these pages and not kept for this report, the most recent first.</p><ul>",
    paste(vapply(tried, FUN.VALUE = "", function (t) sprintf(
      "<li><b>%s</b>: %s. %s%s</li>", e(t[['label']]), e(if (nzchar(t[['summary']])) t[['summary']] else "the page's defaults"),
      if (identical(t[['outcome']], "failed")) sprintf("Failed: %s ", e(t[['message']])) else "Ran. ",
      e(sprintf("(%s%s%s)", t[['last_utc']], if (nzchar(t[['who']] %||% "")) paste0(", ", t[['who']]) else "", if (t[['n_runs']] > 1) sprintf(", %i runs", as.integer(t[['n_runs']])) else "")) )), collapse = ""),
    "</ul></section>" ) else ""

  refs <- as.character(methods[['references']])
  refs <- paste0(sprintf('<li id="ref-%i">', seq_along(refs)), e(refs), "</li>", collapse = "")

  paste0(
    '<!DOCTYPE html><html lang="en"><head><meta charset="utf-8">',
    '<meta name="viewport" content="width=device-width, initial-scale=1">',
    sprintf("<title>%s</title>", e(title)),
    "<style>", report_css, "</style></head><body><main>",
    sprintf("<h1>%s</h1>", e(title)),
    sprintf('<p class="meta">Made with ATIMA %s, mieco %s and R %s on %s UTC.</p>',
      e(versions[['atima']] %||% ""), e(versions[['mieco']] %||% ""), e(versions[['R']] %||% ""), format(Sys.time(), "%Y-%m-%d %H:%M", tz = "UTC")),
    report_workflows_html(items),
    paste(sections, collapse = ""),
    "<section><h2>Methods</h2><p class=\"methods\">", methods_html(methods[['text']], as.character(methods[['references']])), "</p>",
    "<h3>References</h3><ol class=\"refs\">", refs, "</ol></section>",
    tried_html,
    "</main></body></html>" )
}

#' The Report's word on the guided workflows its results were kept from:
#' each workflow by name, with the numbers of its results.
#' @noRd
report_workflows_html <- function (items) {
  titles <- vapply(items, function (it) it[['workflow_title']] %||% "", "")
  if (!any(nzchar(titles))) return ("")
  said <- vapply(unique(titles[nzchar(titles)]), FUN.VALUE = "", function (t) {
    n <- which(titles == t)
    sprintf("%s (%s %s)", sub("^Guided Analysis: ", "", t), if (length(n) == 1) "result" else "results", paste(n, collapse = ", "))
  })
  sprintf('<p class="meta">Results kept while following the guided workflow%s %s.</p>',
          if (length(said) == 1) "" else "s", html_escape(paste(said, collapse = "; ")))
}


#' Which of a table's columns hold numbers: every value the rows shown
#' have is one (missing values aside), and one at least.
#' @param rows  The rows, each a list of values.
#' @noRd
report_num_columns <- function (rows, n) {
  vapply(seq_len(n), FUN.VALUE = logical(1), function (j) {
    v <- lapply(rows, function (r) if (length(r) >= j) r[[j]])
    v <- Filter(function (x) !is.null(x) && !(length(x) == 1 && is.na(x)), v)
    # (P-values of which some are below a bound are text: `bounds_shown()`.)
    said <- vapply(v, function (x) is_scalar_character(x) && startsWith(x, "< "), logical(1))
    if (any(said)) v <- suppressWarnings(as.numeric(sub("^< ", "", vapply(v, as.character, ""))))
    length(v) > 0 && !anyNA(v) && all(vapply(v, is.numeric, logical(1)))
  })
}


# The most rows of a table the Report's page shows.
report_table_rows <- 20L

report_css <- paste(
  "body{margin:0;background:#f4f6f9;color:#191c1e;font:15px/1.5 system-ui,-apple-system,'Segoe UI',Roboto,Arial,sans-serif}",
  "main{max-width:960px;margin:0 auto;padding:24px 16px 48px}",
  "h1{font-size:26px;margin:0 0 4px}h2{font-size:19px;margin:0 0 8px}h3{font-size:16px}h4{font-size:14px;margin:16px 0 6px}",
  "section{background:#fff;border:1px solid #d5d9e0;border-radius:6px;padding:16px 18px;margin:16px 0}",
  ".meta,.page,.settings,.note{color:#586069;font-size:13px}.error{color:#b3261e}.changed{color:#8a5a00}",
  ".table{overflow-x:auto}table{border-collapse:collapse;font-size:12.5px}th,td{border-bottom:1px solid #e7eaef;padding:3px 8px;text-align:left;white-space:nowrap}",
  "th.num,td.num{text-align:right;font-variant-numeric:tabular-nums}",
  "img{display:block;margin:8px 0;max-width:100%;height:auto}.refs li{margin:4px 0}",
  ".methods{line-height:1.6}.methods code{font:0.86em ui-monospace,Consolas,monospace;background:#f4f6f9;border-radius:3px;padding:1px 0}",
  ".cite{color:#586069}a.cite{text-decoration:underline dotted #c4c9d0;text-underline-offset:2px}" )


#' A file as base64.
#' @noRd
base64_file <- function (path) {
  gsub("[\r\n]", "", openssl::base64_encode(readBin(path, "raw", file.size(path))))
}


#' What the Report's zip holds.
#' @noRd
report_readme <- function (items, made, project, versions, labels, tried) {
  stems <- sprintf("%02d-%s", seq_along(items), vapply(seq_along(items), function (i) safe_filename(labels[[i]], items[[i]][['page']]), ""))
  paste(collapse = "\n", c(
    sprintf("Report of %s, from ATIMA", if (nzchar(project)) project else "an untitled project"),
    "",
    sprintf("Made:     %s UTC", format(Sys.time(), "%Y-%m-%d %H:%M", tz = "UTC")),
    sprintf("Software: ATIMA %s, mieco %s, R %s", versions[['atima']], versions[['mieco']], versions[['R']]),
    "",
    "Results, in order",
    sprintf("  %i. %s (%s)%s%s", seq_along(items), labels, vapply(items, `[[`, "", "label"),
            ifelse(vapply(made, function (m) is.null(m[['error']]), logical(1)), "", ": could not be made again"),
            vapply(items, function (it) if (nzchar(it[['changed']] %||% "")) paste0("\n     ", it[['changed']]) else "", "")),
    "",
    "Files",
    "  report.html: the report, with its figures, tables, Methods and references",
    sprintf("  figures/%s.png, .svg, .pdf", stems),
    "  tables/: each result's tables as CSV, named by the result's number",
    "  methods.txt: one Methods paragraph for every result, and its references",
    "  report.R: one R script that makes every result again, in this order",
    if (length(tried) > 0) "  (report.html also lists what else was tried)" ))
}
