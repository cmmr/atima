#______________________________________________________________________________
# The analysis pages' routes (main process).
#
# `/api/schema` lists the pages; `/api/page/schema` gives one page's
# controls for the open project; `/api/page/resolve` says, as the user
# changes them, which are in force and required and which choices mieco
# rules out; `/api/page/run` runs it (checked here when the project's
# summary is in memory, by the worker otherwise) and `/api/page/status`
# says where that run stands while the browser waits.
#______________________________________________________________________________


#' The page registry, for the navigation: areas and their pages, with what
#' each needs. The same for every project.
#' @return list(areas, exports, palettes, gradients, mieco)
#' @noRd
api_schema <- function (REQ) {
  list(
    areas   = pages_overview(),
    exports = as.list(export_choices()),
    # The colors a field's groups can take, by palette, and the gradients a
    # numeric field can (the palette dialog, js/palette.js).
    palettes  = discrete_palettes(),
    gradients = gradient_choices(),
    mieco   = unbox(as.character(utils::packageVersion("mieco"))) )
}


#' One page's controls for the open project (`page_schema()`).
#' @return list(page, BIOM)
#' @noRd
api_page_schema <- function (REQ, page) {
  with_biom_data(REQ, function (BIOM) {
    # The summary as the server keeps it: the browser's copy leaves out
    # what only the server's defaults use (`depths_by`).
    summary <- known_summary(REQ) %||% BIOM
    state   <- state_effective(state_parse(REQ[['SESSION']][['state']]), summary[['detected']])
    list(page = page_schema_json(page_schema(page, summary, state)))
  })
}


#' What mieco says of a page's controls for the settings on screen
#' (`page_resolve()`, judged when the arguments are: `arg_page_resolve()`):
#' in the main process, from the project's summary, with no stored file
#' read and no job.
#' @param request  From `arg_page_resolve()`.
#' @return `list(steps, plot, needs, split, notes)`: `steps`, by step that is on, each
#'         `list(method, params, choices)`, `params` by argument each
#'         `list(active, why, required, takes)`, `choices` by argument, then by
#'         choice, the reason it cannot be used or `null`; `plot`,
#'         `list(step, type, params, choices)` or `null`; `needs`, as
#'         `/api/page/run` gives them.
#' @noRd
api_page_resolve <- function (REQ, page, request) {
  # (The browser does not send what it can see the server would refuse.)
  log_refused(REQ, page, request[['needs']])
  named <- function (x) if (length(x) == 0) structure(list(), names = character(0)) else x
  # By control, then by choice, why it cannot be used (`null` if it can).
  choices <- function (x) named(lapply(x, function (by) named(lapply(by, function (why) if (!is.null(why)) unbox(why)))))
  list(
    steps = named(lapply(request[['steps']], function (s) list(
      method  = if (!is.null(s[['method']])) unbox(s[['method']]),
      params  = named(page_schema_json(s[['params']])),
      choices = choices(s[['choices']]) ))),
    plot  = if (!is.null(p <- request[['plot']])) list(
      step = unbox(p[['step']]), type = unbox(p[['type']]), params = named(page_schema_json(p[['params']])),
      choices = choices(p[['choices']]) ),
    needs = needs_json(request[['needs']]),
    split = if (!is.null(o <- request[['split']])) list(boxes = o[['boxes']], every = unbox(o[['every']]), why = o[['why']]),
    # The levels of the split that will have no result (`split_notes()`).
    notes = lapply(request[['notes']], function (n) list(
      boxes = as.character(n[['boxes']]), main = unbox(n[['main']]), levels = lapply(n[['levels']], function (l) lapply(l, unbox)) )) )
}


#' The columns atima chose for the user (`chosen_columns()`), for JSON:
#' `columns` stays a list.
#' @noRd
chosen_json <- function (chosen) {
  lapply(chosen, function (n) c(lapply(n[setdiff(names(n), "columns")], unbox), list(columns = as.list(n[['columns']]))))
}


#' A page schema with single values unboxed, for `toJSON()`. A control's
#' `choices` stay a list even when there is one (MaAsLin 2's
#' `analysis_method` has only "lm").
#' @noRd
page_schema_json <- function (x) {
  if (is.list(x)) {
    if (length(x) == 0) return (if (is.null(names(x))) list() else structure(list(), names = character(0)))
    out <- lapply(x, page_schema_json)
    if (!is.null(names(x)) && !is.null(x[['type']]) && !is.null(x[['choices']]) && is.atomic(x[['choices']]))
      out[['choices']] <- x[['choices']]
    return (out)
  }
  if (length(x) == 1 && !is.null(x)) return (unbox(x))
  x
}


#' Run a page for the open project.
#'
#' @param page     The page's id.
#' @param request  Its steps' arguments, plot and preparation, as checked by
#'                 `arg_page_request()` (or not yet checked, when the
#'                 project's summary was not in memory).
#' @param image    Image settings (`check_image()`).
#' @param workflow,workflow_step  The guided workflow and step the run is
#'                 part of, if any, for the visit log (R7).
#' @return `list(image_url, image, plot, plots, tables, methods, code,
#'         warnings, notes, left_out, split, prep_warnings, preparation, second, filename, visit_id,
#'         kept)` (`second`, of the second project the page borrowed the
#'         table of, `second_json()`; `split`, of the levels the page was
#'         split into, `split_said()`), or
#'         `list(needs, preparation)` when the controls are not yet enough
#'         (`needs_response()`). `visit_id` is the run's entry in the
#'         visit log; `kept`, the Report item made from the same settings,
#'         if there is one.
#' @noRd
api_page_run <- function (REQ, page, request = list(), image = check_image(list()), workflow = NULL, workflow_step = NULL) {

  run <- page_job_args(REQ, page, request, image)

  # Controls that are not yet enough to run the page: what to set, with no
  # job, no entry in the visit log and no run in the usage record
  # (`R/needs.R`).
  if (!is.null(run[['needs']])) return (run[['needs']])

  sent  <- attr(request, "sent") %||% list()
  visit <- if (run[['checked']]) visit_settings(page, request, run[['state']]) else visit_settings_raw(page, request)

  job(
    fn     = "work_page",
    args   = run[['args']],
    cpus   = Inf,
    failed = function (e) {
      why <- visit_failure(e, second = !is.null(run[['second']]))
      if (!is.null(why)) log_visit(REQ, page, visit, sent, "failed", why, workflow, workflow_step)
      second_failed(REQ, run[['second']], e)
    },
    finish = function (result) {

      if (!is.null(result[['data']])) memo_set(REQ, result[['data']])
      if (!second_kept(REQ, list(run[['second']]))) return (second_gone(REQ, result))
      if (!is.null(result[['needs']])) return (needs_response(REQ, result[['needs']], result[['preparation']], result[['preparation_short']], result[['choices']], page))

      # (Under the settings asked for, in the words of what ran.)
      visit    <- result[['visit']] %||% visit
      if (!is.null(result[['visit_summary']])) visit[['summary']] <- result[['visit_summary']]
      visit_id <- log_visit(REQ, page, visit, sent, "ran", workflow = workflow, workflow_step = workflow_step)

      list(
        image_url   = unbox(paste0(REQ[['SESSION']][['client_temp']], "/", result[['file']])),
        image       = lapply(result[['image']], unbox),
        plot        = lapply(result[['plot']], unbox),
        # The plot's controls that have nothing to choose in this result.
        plot_idle   = structure(lapply(result[['plot_idle']] %||% list(), function (p)
          list(active = unbox(FALSE), why = if (!is.null(p[['why']])) unbox(p[['why']]))), names = names(result[['plot_idle']]) %||% character(0)),
        plots       = result[['plots']],
        tables      = result[['tables']],
        methods     = list(text = unbox(result[['methods']][['text']]), references = as.character(result[['methods']][['references']])),
        code        = unbox(result[['code']]),
        warnings    = as.character(result[['warnings']]),
        notes       = as.character(result[['notes']]),
        # The columns that a step left out of those it takes by itself.
        left_out    = lapply(result[['left_out']], function (x) lapply(names(x), function (n) list(name = unbox(n), why = unbox(x[[n]])))),
        split       = result[['split']],
        auto        = lapply(result[['auto']], function (a) lapply(a, unbox)),
        chosen      = chosen_json(result[['chosen']]),
        auto_prep   = if (!is.null(result[['auto_prep']])) lapply(result[['auto_prep']], unbox),
        prep_warnings = as.character(result[['prep_warnings']]),
        preparation = unbox(result[['preparation']]),
        preparation_short = unbox(result[['preparation_short']]),
        preparation_facts = as.character(result[['preparation_facts']]),
        second      = result[['second']],
        filename    = unbox(safe_filename(page_def(page)[['label']], page)),
        visit_id    = if (!is.null(visit_id)) unbox(visit_id),
        kept        = if (!is.null(kept <- kept_item(REQ, page, visit[['key']]))) unbox(kept) )
    })
}


#' What a worker needs to run a page for the open project
#' (`work_page()`): the request checked here when the project's summary
#' is in memory, else as it came, for the worker to check; and the second
#' project it borrows the table of, opened for the caller now
#' (`second_open()`), whatever was run or cached before.
#' @return `list(args, checked, state, second, needs)`; `needs`, the answer
#'         (`needs_response()`) when the controls are not yet enough or the
#'         second project cannot be had, and then there is no job to start.
#' @noRd
page_job_args <- function (REQ, page, request, image) {

  summary <- known_summary(REQ)
  checked <- !is.null(summary)
  stored  <- state_parse(REQ[['SESSION']][['state']])

  # `arg_page_request()` checked the request if it could; it could not
  # without the summary, and then the worker checks it.
  state <- if (checked) state_effective(stored, summary[['detected']]) else stored
  names <- vapply(summary[['fields']], function (f) as.character(f[['name']]), character(1))

  opened <- second_open(REQ, page, attr(request, "sent"))
  needs  <- c(Filter(Negate(is.null), list(opened[['need']])), request[['needs']])
  if (length(needs) > 0)
    return (list(checked = checked, state = state, needs = needs_response(
      REQ, needs,
      page_preparation_text(page_def(page), state_or_default(state, checked), if (checked) request[['preparation']]),
      page_preparation_short(page_def(page), state_or_default(state, checked), if (checked) request[['preparation']]), page = page )))

  list(
    checked = checked,
    state   = state,
    second  = opened[['second']],
    args    = list(
      ctx       = worker_ctx(REQ[['CONFIG']]),
      file      = biom_path(REQ, REQ[['SESSION']][['bf_id']]),
      out_dir   = REQ[['SESSION']][['server_temp']],
      page      = page,
      request   = if (checked) request else request[['raw']],
      state     = state,
      image     = image,
      checked   = checked,
      second    = opened[['second']],
      code_file = paste0(
        REQ[['CONFIG']][['base_url']], "/", REQ[['SESSION']][['draft_key']],
        "/full.", if (any(grepl("/", names, fixed = TRUE))) "json" else "hdf5" ) ) )
}


#' The answer to a page run whose controls are not yet enough to make its
#' figure: `list(needs, preparation, preparation_short, choices)`, a 200,
#' which the usage record does not count as a run. `choices`, by step, is what
#' the figure's controls offer of the results (`result_choices()`), when only
#' the figure could not be made.
#' @noRd
needs_response <- function (REQ, needs, preparation, short = NULL, choices = NULL, page = NULL) {
  REQ[['USAGE']] <- NULL
  log_refused(REQ, page, needs)
  out <- list(needs = needs_json(needs), preparation = unbox(preparation))
  if (!is.null(short)) out[['preparation_short']] <- unbox(short)
  if (length(choices) > 0) out[['choices']] <- choices
  out
}


#' The state to say a preparation from when the project's summary is not
#' in memory: what was stored over plain defaults.
#' @noRd
state_or_default <- function (state, checked) {
  if (checked) state else state_effective(state, list(data_type = state[['data_type']] %||% "counts"))
}


#' The answer when the caller could no longer open the second project once
#' the result was made: nothing of the result, and what to do.
#' @noRd
second_gone <- function (REQ, result) {
  needs_response(REQ, list(second_need(second_words[['gone']])), as.character(result[['preparation']] %||% ""))
}


#' Where the session's page run stands, for the browser to show while it
#' waits for the answer of `/api/page/run`.
#'
#' @return `list(state)`: `"queued"` with `place` (1 is next) and `waiting`
#'         (jobs in the queue), `"running"`, or `"none"`.
#' @noRd
api_page_status <- function (REQ) {
  pool <- REQ[['POOL']]
  if (is.null(pool)) return (list(state = unbox("none")))
  lapply(pool_place(pool, job_key(REQ[['SESSION']][['session_id']], "/api/page/run")), unbox)
}
