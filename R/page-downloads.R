#______________________________________________________________________________
# Downloads from an analysis page: the figure at a chosen size, each table
# or all of them as CSV, the Methods with their references as text, the R
# script, and a zip of everything with a README.
#
# A worker makes them, from the same request the page runs (the steps come
# from the cache), into the session's temporary directory; the answer is
# where to fetch the file, as for an export. The route has the same
# permission as running the page.
#______________________________________________________________________________


# What a page download can be.
download_kinds <- c("tables", "table", "methods", "code", "zip")


safe_from <- "\u00e0\u00e1\u00e2\u00e3\u00e4\u00e5\u00e7\u00e8\u00e9\u00ea\u00eb\u00ec\u00ed\u00ee\u00ef\u00f1\u00f2\u00f3\u00f4\u00f5\u00f6\u00f8\u00f9\u00fa\u00fb\u00fc\u00fd\u00ff\u00c0\u00c1\u00c2\u00c3\u00c4\u00c5\u00c7\u00c8\u00c9\u00ca\u00cb\u00cc\u00cd\u00ce\u00cf\u00d1\u00d2\u00d3\u00d4\u00d5\u00d6\u00d8\u00d9\u00da\u00db\u00dc\u00dd"
safe_to   <- "aaaaaaceeeeiiiinoooooouuuuyyAAAAAACEEEEIIIINOOOOOOUUUUY"

#' A name for a downloaded file: letters, digits and dashes, from a title,
#' else the page's id.
#' @noRd
safe_filename <- function (title, fallback = "atima") {
  # Accented Latin letters by a table of our own: what iconv makes of them
  # differs between systems ("e" on Linux, "'e" on macOS).
  x <- chartr(safe_from, safe_to, enc2utf8(as.character(title %||% "")))
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
  x <- tolower(gsub("[^A-Za-z0-9]+", "-", x %||% ""))
  x <- gsub("^-+|-+$", "", substr(x, 1, 60))
  x <- gsub("-+$", "", x)
  if (is.na(x) || !nzchar(x)) return (safe_filename(fallback, "atima"))
  # (The names Windows keeps for devices, whatever comes after a dot.)
  if (grepl("^(con|prn|aux|nul|com[0-9]|lpt[0-9])$", x)) paste0("atima-", x) else x
}


#______________________________________________________________________________
#' Make a download of a page's result.
#'
#' @param page, request, image  As `/api/page/run` takes them.
#' @param what   `"tables"` (all, a zip when there are several), `"table"`
#'               (the one at `table`, from 1), `"methods"`, `"code"`, or
#'               `"zip"`.
#' @return `list(download_url, filename)`, or `list(needs, preparation)`
#'         when the controls are not yet enough.
#' @noRd
api_page_download <- function (REQ, page, request, image = check_image(list()), what, table = NULL) {

  run <- page_job_args(REQ, page, request, image)
  if (!is.null(run[['needs']])) return (run[['needs']])

  sql     <- "SELECT title FROM projects WHERE project_id = ?"
  project <- db_query(REQ[['DB']], sql, "PDown1", list(REQ[['SESSION']][['project_id']])) %||% ""

  job(
    fn   = "work_page_download",
    args = c(run[['args']], list(what = what, table = table, project = project, versions = software_versions())),
    cpus = Inf,
    failed = function (e) second_failed(REQ, run[['second']], e),
    finish = function (result) {
      if (!is.null(result[['data']])) memo_set(REQ, result[['data']])
      if (!second_kept(REQ, list(run[['second']]))) return (second_gone(REQ, result))
      if (!is.null(result[['needs']])) return (needs_response(REQ, result[['needs']], result[['preparation']], result[['preparation_short']], page = page))
      list(
        download_url = unbox(paste0(REQ[['SESSION']][['client_temp']], "/", result[['file']])),
        filename     = unbox(result[['filename']]) )
    })
}


#' The versions a README names.
#' @noRd
software_versions <- function () {
  list(
    atima = as.character(utils::packageVersion("atima")),
    mieco = as.character(utils::packageVersion("mieco")),
    R     = paste(R.version$major, R.version$minor, sep = ".") )
}


#______________________________________________________________________________
#' The worker's part of `api_page_download()`: the page's result (from the
#' cache, mostly), written as the file asked for.
#'
#' @param what, table  As `api_page_download()` takes them.
#' @param project      The project's title, for the README.
#' @param versions     From `software_versions()`.
#' @return `list(file, filename)`: the file's name in `out_dir` and the
#'         name to save it as; or what `work_page()` returns for needs.
#' @noRd
work_page_download <- function (ctx, file, out_dir, page, request, state, image, checked = TRUE,
                                code_file = "full.hdf5", second = NULL, what, table = NULL, project = "", versions = list()) {

  res <- work_page(ctx, file, out_dir, page, request, state, image, checked, code_file, full = TRUE, second = second)
  if (!is.null(res[['needs']])) return (res)

  def  <- page_def(page)
  base <- safe_filename(def[['label']], page)
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  out  <- function (name) file.path(out_dir, name)
  tag  <- substr(hash_key("dl", list(res[['file']], res[['code']], what, table)), 4, 15)

  frames <- res[['frames']]
  csv    <- function (i) paste0(sprintf("%02d-", i), safe_filename(frames[[i]][['title']], "table"), ".csv")

  if (what == "table") {
    i <- as.integer(table %||% 1L)
    if (i < 1 || i > length(frames)) stop_user("This page has no table ", i, ".")
    name <- paste0(tag, "-", csv(i))
    write_csv(frames[[i]][['df']], out(name))
    return (list(file = name, filename = paste0(base, "-", sub("^[0-9]+-", "", csv(i))), data = res[['data']]))
  }

  if (what == "tables" && length(frames) == 1) {
    name <- paste0(tag, "-", csv(1))
    write_csv(frames[[1]][['df']], out(name))
    return (list(file = name, filename = paste0(base, "-", sub("^[0-9]+-", "", csv(1))), data = res[['data']]))
  }

  if (what == "methods") {
    name <- paste0(tag, "-methods.txt")
    write_text(methods_plain(res[['methods']]), out(name))
    return (list(file = name, filename = paste0(base, "-methods.txt"), data = res[['data']]))
  }

  if (what == "code") {
    name <- paste0(tag, "-", base, ".R")
    write_text(res[['code']], out(name))
    return (list(file = name, filename = paste0(base, ".R"), data = res[['data']]))
  }

  # A zip: of the tables, or of everything.
  dir <- tempfile("download_")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  dir.create(file.path(dir, "tables"), recursive = TRUE)
  for (i in seq_along(frames)) write_csv(frames[[i]][['df']], file.path(dir, "tables", csv(i)))

  if (what == "zip") {
    for (fmt in zip_formats) {
      fig <- if (fmt == image[['format']]) res
             else work_page(ctx, file, out_dir, page, request, state, utils::modifyList(image, list(format = fmt)), checked, code_file, second = second)
      file.copy(file.path(out_dir, fig[['file']]), file.path(dir, paste0(base, ".", fmt)))
    }
    write_text(methods_plain(res[['methods']]), file.path(dir, "methods.txt"))
    write_text(res[['code']], file.path(dir, paste0(base, ".R")))
    write_text(page_readme(def, project, res, res[['image']], versions, frames, base), file.path(dir, "README.txt"))
  }

  name <- paste0(tag, "-", base, if (what == "zip") "" else "-tables", ".zip")
  zip::zip(out(name), list.files(dir, recursive = TRUE), root = dir, mode = "mirror")
  list(file = name, filename = sub("^[^-]+-", "", name), data = res[['data']])
}


#' A data frame as CSV, in UTF-8, without row names.
#' @noRd
write_csv <- function (df, path) {
  for (k in names(df)) if (is.list(df[[k]])) df[[k]] <- vapply(df[[k]], function (v) paste(format(v), collapse = ", "), "")
  utils::write.csv(df, path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
}


#' Text to a file, in UTF-8, ending with a new line.
#' @noRd
write_text <- function (text, path) {
  con <- file(path, open = "w", encoding = "UTF-8")
  on.exit(close(con))
  writeLines(enc2utf8(as.character(text)), con, useBytes = TRUE)
}


#' The Methods paragraph and its references as plain text, the calls it
#' names in backticks (`methods_backticked()`).
#' @noRd
methods_plain <- function (methods) {
  refs <- as.character(methods[['references']])
  paste0(
    "Methods\n\n", paste(strwrap(methods_backticked(methods[['text']]), 78), collapse = "\n"), "\n",
    if (length(refs) > 0) paste0("\nReferences\n\n", paste(vapply(refs, function (r) paste(strwrap(r, 78, exdent = 4), collapse = "\n"), ""), collapse = "\n\n"), "\n") )
}


#' What a page's zip holds, and where it came from.
#' @noRd
page_readme <- function (def, project, res, image, versions, frames, base) {

  request <- res[['request']]
  steps   <- vapply(request[['needed']] %||% character(0), FUN.VALUE = "", function (name) {
    s <- request[['steps']][[name]]
    sprintf("  %s: %s", step_box_title(name, def[['chain']][[name]]), methods_call(s[['fn']], s[['args']]))
  })
  plot <- res[['plot']]

  lines <- c(
    sprintf("%s, from ATIMA", def[['label']]),
    "",
    sprintf("Project:     %s", if (nzchar(project)) project else "(untitled)"),
    sprintf("Page:        %s (%s)", def[['label']], area_label(def[['area']])),
    sprintf("Made:        %s UTC", format(Sys.time(), "%Y-%m-%d %H:%M", tz = "UTC")),
    sprintf("Software:    ATIMA %s, mieco %s, R %s", versions[['atima']], versions[['mieco']], versions[['R']]),
    "",
    "Settings",
    sprintf("  Preparation: %s", res[['preparation']]),
    if (!is.null(res[['second']])) sprintf("  Second project: '%s'", as.character(res[['second']][['title']])),
    if (!is.null(res[['second']])) paste0("    ", res[['second']][['facts']]),
    steps,
    sprintf("  Figure: the %s plot of %s, %.2f x %.2f inches (the PNG at %i dots per inch), text scale %s",
            plot[['type']], plot[['step']], image[['width']] / 96, image[['height']] / 96,
            as.integer(round(96 * image[['ratio']])), format(image[['zoom']] %||% 1)),
    "",
    "Files",
    sprintf("  %s.png, %s.svg, %s.pdf: the figure", base, base, base),
    if (length(frames) > 0) sprintf("  tables/%s: %s", paste0(sprintf("%02d-", seq_along(frames)), vapply(frames, function (f) safe_filename(f[['title']], "table"), ""), ".csv"),
                                    vapply(frames, `[[`, "", "title")),
    "  methods.txt: the Methods paragraph and its references",
    sprintf("  %s.R: an R script that makes the tables again from the project's data file", base),
    "",
    if (is.null(res[['second']])) "The R script reads the project's data from ATIMA. Run it in R with mieco"
    else "The R script reads both projects' data from ATIMA. Run it in R with mieco",
    "and rbiom installed; it reproduces the tables above." )

  paste(lines, collapse = "\n")
}


#' An area's label, by its id.
#' @noRd
area_label <- function (id) page_areas[[id]][['label']] %||% id
