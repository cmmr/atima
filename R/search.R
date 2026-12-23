#______________________________________________________________________________
# The search box above the navigation: an index of what the analysis pages
# offer, which the browser searches as the user types (`js/search.js`).
#
# The index is made from the pages as data (`R/pages.R`) and mieco's
# schema, as the pages themselves are: each page's controls are its page
# schema (`page_schema()`), so a choice is in the index when, and only
# when, a page offers it, with the label the page shows it with. The
# schema is made for a project that has everything a page can use (rbiom's
# hmp50: counts, groups and numbers, a taxonomy and a tree), so no choice
# is left out for want of data; whether the open project can use a choice
# is for the page to say when the user gets there.
#
# Each entry is one thing at one place: a page, a method or metric (the
# choices of a step's selector, or of a `metric`), another option of a
# control, a plot, or a mieco function a step calls; with where it is (the
# page, the step, the control) and what to choose to get there (the value,
# the method it belongs to, the plot), which the browser puts into the
# page's address as a bookmark does.
#
# Making it takes a page schema for every page (about 20 seconds), so it is
# made in a worker, kept in memory, and kept on disk for the next start of
# the server, under a key that changes with mieco's schema and the pages.
#______________________________________________________________________________


# The results of searches the main process has made, by key.
search_env <- new.env(parent = emptyenv())


#' The key the index is kept under: mieco's schema, atima's version and the
#' pages as the navigation lists them.
#' @noRd
search_key <- function () {
  # ("search2": the entries carry their aliases.)
  hash_key("search2", list(
    mieco_schema_hash(), as.character(utils::packageVersion("atima")),
    as.character(toJSON(pages_overview(), auto_unbox = TRUE)) ))
}


#' The index, for the browser: from memory, else from a worker
#' (`work_search_index()`).
#' @return list(entries)
#' @noRd
api_search_index <- function (REQ) {
  key <- search_key()
  if (!is.null(search_env[[key]])) return (search_env[[key]])
  job(
    fn     = "work_search_index",
    args   = list(ctx = worker_ctx(REQ[['CONFIG']]), key = key),
    finish = function (result) {
      out <- list(entries = result[['entries']])
      search_env[[key]] <- out
      out
    })
}


#' Make the index, or read it from the disk cache.
#' @return list(entries)
#' @noRd
work_search_index <- function (ctx, key) {

  worker_init(ctx)

  file <- file.path(ctx[['cache_dir']], paste0(key, ".rds"))
  if (file.exists(file)) {
    kept <- tryCatch(readRDS(file), error = function (e) NULL)
    if (!is.null(kept)) return (list(entries = kept))
  }

  entries <- search_entries()
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  tryCatch(atomic_write(file, function (tmp) saveRDS(entries, tmp)), error = function (e) NULL)

  list(entries = entries)
}


#' Every entry of the index, for every built page.
#'
#' An entry: `kind` ("page", "method", "metric", "option", "plot" or
#' "function"); `label` and `id` (what is searched first); `also` (other
#' names: the short name, the function that runs); `about` (a line that
#' says what a method is for, searched last: it names the packages a method
#' follows, such as "ALDEx2-style"); where it is: `page`, `page_label`,
#' `area_label`, `step`, `step_title`, `param`, `param_label`; and what to
#' choose there: `value`, `multiple` (the control takes several, so the
#' value goes in a list), `method` (`list(param, value)`: the method the
#' option belongs to), `on` (switch the optional step on), `plot`
#' (`list(step, type, kind)`); and `tier` ("main" or "more").
#' @param schemas  The pages' schemas, from `search_schemas()`.
#' @return A list of entries, unboxed for JSON.
#' @noRd
search_entries <- function (schemas = search_schemas()) {

  areas <- lapply(page_areas, `[[`, "label")

  out <- list()
  add <- function (...) out[[length(out) + 1L]] <<- search_entry(...)

  for (id in names(schemas)) {

    page <- schemas[[id]]

    at <- list(page = id, page_label = page[['label']], area_label = areas[[page[['area']]]] %||% "")
    add(at, kind = "page", label = page[['label']], id = id, also = unique(c(page[['title']], id)))

    # The page's split, by the names other programs have for it.
    if (!is.null(page[['split']]))
      add(at, kind = "option", label = page[['split']][['labels']][['by']], id = "split", also = split_names,
          step = split_box[['step']], step_title = split_box[['box']], param = "by", param_label = split_box[['box']], tier = "main")

    seen <- character(0)   # choices indexed on this page: step/param/value
    for (step in page[['steps']]) {

      st <- c(at, list(step = step[['name']], step_title = step[['title']] %||% step[['name']],
                       on = isTRUE(step[['optional']]) && !isTRUE(step[['on']])))
      selector <- step[['selector']]

      # The step's own controls; the selector's choices are its methods.
      for (p in Filter(function (p) !isTRUE(p[['split']]), step[['params']])) {
        kind <- if (identical(p[['name']], "metric")) "metric" else if (identical(p[['name']], selector)) "method" else "option"
        for (ch in search_choices(p)) {
          key <- paste(step[['name']], p[['name']], ch[['id']])
          if (key %in% seen) next
          seen <- c(seen, key)
          add(st, kind = kind, label = ch[['label']], id = ch[['id']], also = ch[['also']], about = ch[['about']], aliases = ch[['aliases']],
              param = p[['name']], param_label = p[['label']] %||% p[['name']], value = ch[['id']],
              multiple = !identical(as.integer(p[['max_n']] %||% 0L), 1L), tier = p[['tier']] %||% "main")
        }
      }

      # The controls of each method: one entry for each choice, with the
      # first method that has it (the step's default first).
      methods <- step[['methods']] %||% list()
      dflt    <- Find(function (p) identical(p[['name']], selector), step[['params']])[['default']]
      for (m in unique(c(if (!is.null(dflt)) as.character(dflt), names(methods)))) {
        for (p in methods[[m]] %||% list()) {
          for (ch in search_choices(p)) {
            key <- paste(step[['name']], p[['name']], ch[['id']])
            if (key %in% seen) next
            seen <- c(seen, key)
            add(st, kind = "option", label = ch[['label']], id = ch[['id']], also = ch[['also']], about = ch[['about']], aliases = ch[['aliases']],
                param = p[['name']], param_label = p[['label']] %||% p[['name']], value = ch[['id']],
                multiple = !identical(as.integer(p[['max_n']] %||% 0L), 1L), tier = p[['tier']] %||% "more",
                method = if (!is.null(selector) && !identical(m, dflt)) list(param = selector, value = m))
          }
        }
      }

      # The mieco functions the step calls, that are not a method's name.
      for (fn in unlist(step[['fns']])) {
        if (paste(step[['name']], selector, fn) %in% seen) next
        add(st, kind = "function", label = fn, id = fn, also = character(0))
      }
    }

    # The plots, and their own options. A plot of some methods only comes
    # with the first of them, unless the step's default is one.
    for (pl in page[['plots']]) {
      step   <- Find(function (s) identical(s[['name']], pl[['step']]), page[['steps']])
      sel    <- step[['selector']]
      dflt   <- if (!is.null(sel)) Find(function (p) identical(p[['name']], sel), step[['params']])[['default']]
      ms     <- unlist(pl[['methods']])
      method <- if (length(ms) > 0 && !is.null(sel) && !isTRUE(as.character(dflt) %in% ms)) list(param = sel, value = ms[[1]])
      st     <- c(at, list(step = pl[['step']], step_title = step[['title']] %||% pl[['step']],
                           on = isTRUE(step[['optional']]) && !isTRUE(step[['on']])))
      plot   <- list(step = pl[['step']], type = pl[['type']], kind = pl[['kind']])
      add(st, kind = "plot", label = pl[['type']], id = pl[['type']], also = pl[['fn']], plot = plot, method = method)
      # (Not those of a split's panels, which need one first.)
      for (p in Filter(function (p) !isTRUE(p[['split']]), pl[['params']])) {
        for (ch in search_choices(p)) {
          key <- paste("plot", pl[['step']], pl[['type']], p[['name']], ch[['id']])
          if (key %in% seen) next
          seen <- c(seen, key)
          add(st, kind = "option", label = ch[['label']], id = ch[['id']], also = ch[['also']], aliases = ch[['aliases']],
              param = p[['name']], param_label = p[['label']] %||% p[['name']], value = ch[['id']],
              multiple = !identical(as.integer(p[['max_n']] %||% 0L), 1L), tier = "more", plot = plot, method = method)
        }
      }
    }
  }

  out
}


#' Every built page's schema, as the browser gets it (`/api/page/schema`),
#' for a project that has everything a page can use: rbiom's hmp50.
#' @return A list of page schemas, by page id.
#' @noRd
search_schemas <- function () {
  summary <- biom_summary(rbiom::hmp50)
  state   <- state_effective(list(), summary[['detected']])
  out <- lapply(stats::setNames(nm = built_pages()), function (id) tryCatch(
    expr  = fromJSON(as.character(toJSON(page_schema_json(page_schema(id, summary, state)), auto_unbox = TRUE, null = "null")), simplifyVector = FALSE),
    error = function (e) NULL ))
  Filter(Negate(is.null), out)
}


#' A control's choices, as the index wants them: `id`, `label` (the name
#' the page shows), `also` (the short name and the function that runs) and
#' `about` (what the method is for). Choices that are not text (numbers)
#' are left out: nobody searches for them.
#' @noRd
search_choices <- function (p) {
  if (!is.list(p[['choices']])) return (list())
  lapply(Filter(Negate(is.null), lapply(p[['choices']], function (ch) {
    if (is.list(ch)) {
      if (!is_scalar_character(ch[['id']])) return (NULL)
      list(id = ch[['id']], label = ch[['name']] %||% ch[['id']],
           also = unique(as.character(c(ch[['short']], ch[['fn']]))), about = ch[['use_when']],
           # mieco's other names of a method ("aldex", "adonis"), matched as
           # names are, and shown when they are what matched.
           aliases = search_aliases(ch[['aliases']]))
    } else if (is_scalar_character(ch) && nzchar(ch)) {
      list(id = ch, label = ch, also = character(0), about = NULL)
    }
  })), identity)
}


#' A choice's other names (mieco's `aliases`), or NULL for none.
#' @noRd
search_aliases <- function (aliases) {
  a <- setdiff(unique(as.character(unlist(aliases))), c(NA_character_, ""))
  if (length(a) == 0) NULL else I(a)
}


#' One entry, unboxed for JSON; what is not given is left out.
#' @noRd
search_entry <- function (at, kind, label, id, also = character(0), about = NULL, ...) {
  more <- Filter(Negate(is.null), list(...))
  e <- c(at, list(kind = kind, label = as.character(label), id = as.character(id)), more)
  e[['also']] <- I(setdiff(unique(as.character(also)), c(label, id, "")))
  if (is_scalar_character(about) && nzchar(about)) e[['about']] <- about
  if (isFALSE(e[['on']])) e[['on']] <- NULL
  if (isFALSE(e[['multiple']])) e[['multiple']] <- NULL
  one <- function (v) if (is.list(v) || inherits(v, "AsIs") || length(v) != 1) v else unbox(v)
  lapply(e, function (v) if (is.list(v)) lapply(v, one) else one(v))
}
