#______________________________________________________________________________
# The tools that analyse: the analysis pages, the guided workflows and the
# Report, for an AI app (`R/mcp-tools.R` says what a tool is).
#
# Each is the browser's route under another name. Its handler builds the
# session the route expects (`tool_session()`, `mcp_work_dir()`) and calls
# the route's own handler (`api_page_schema()`, `api_page_run()`,
# `api_page_download()`, `api_workflow_list()`, `api_workflow_start()`,
# `api_report_keep()`, ...), then turns the route's answer into a tool
# result. The arguments are declared with the route's own checks
# (`arg_page_request()`, `arg_state()`), the usage record is the route's
# (`usage_fn`), and a request whose controls are not enough is answered
# with what to set (`needs`), not refused, as the browser is. So there is
# one set of rules for a page, whoever asks.
#
# The working copy is the caller's own, as a tab's draft is
# (`R/mcp-copies.R`). Setting the state, starting a workflow (which stores
# the roles its answers set), keeping, taking out and ordering results
# change that copy, and need only what the browser asks of a tab: the
# right to read the project. Saving the copy into the project needs
# editing rights and the person's leave for the app to make changes
# (`save_project`). Reading, running a page and downloading use the copy
# if the caller has one, else the saved project. A page run is noted in
# the visit log of the caller's copy, which it makes; a caller who has not
# signed in and has no guest yet has none, and their runs are noted
# nowhere.
#
# Figures, tables and downloads are written under `<temp_dir>/mcp/`, each
# call in a directory of its own (`mcp_files()`).
#______________________________________________________________________________


# In a page's result: most rows and columns of each table that are
# returned. The whole table is a download (`download_page`).
mcp_table_rows <- 20L
mcp_table_cols <- 20L

# The figure of a page run, when the call does not give its size: this
# width, and the page's own aspect.
mcp_image_width <- 800

# The most pixels a side of a figure for a tool may have: an image in a
# tool result travels as text inside JSON.
mcp_image_max <- 2000


#______________________________________________________________________________
#' The image settings of a page run for a tool: a PNG, `width` by `height`
#' pixels. What the handler gets is what `check_image()` returns, or `NULL`
#' for the page's default size.
#' @noRd
arg_tool_image <- function (...) {
  arg_spec("image", ..., check = function (x) {
    if (!is.list(x) || is.data.frame(x) || (length(x) > 0 && is.null(names(x))) || !all(names(x) %in% c("width", "height")))
      stop("may only have 'width' and 'height'")
    for (side in c("width", "height"))
      if (!is.null(x[[side]]) && (!is.numeric(x[[side]]) || length(x[[side]]) != 1 || !is.finite(x[[side]]) || x[[side]] > mcp_image_max))
        stop("has a ", side, " that is not a number of pixels up to ", mcp_image_max)
    x
  })
}


#' The image settings of a call (`arg_tool_image()`), completed and checked
#' as a page run's: a PNG at the size given, else `mcp_image_width` wide at
#' the page's aspect.
#' @noRd
tool_image <- function (image, page) {
  aspect <- page_def(page)[['aspect']] %||% 1.25
  width  <- image[['width']]  %||% if (!is.null(image[['height']])) round(image[['height']] * aspect) else mcp_image_width
  height <- image[['height']] %||% round(width / aspect)
  # Without a height of the caller's, the panels of a split may need more.
  grow   <- is.null(image[['height']])
  tryCatch(
    expr  = check_image(list(format = "png", width = width, height = height, ratio = 1, grow = grow)),
    error = function (e) stop_arg("image", e) )
}


#______________________________________________________________________________
#' The declarations of the analysis tools.
#'
#' @param project  The declaration of a project key (`mcp_tool_table()`).
#' @return `list(read, write)`: the tools that only read and compute, and
#'         those that change the caller's working copy.
#' @noRd
mcp_page_tools <- function (project) {

  pages <- built_pages()
  flows <- names(workflows())

  page <- tool_arg(
    spec        = arg_choice(pages),
    description = "The analysis page, by its id as list_pages gives it.",
    json        = list(type = "string", enum = as.list(pages)) )

  request <- tool_arg(
    spec        = arg_page_request("page"),
    description = paste(
      "The page's settings, exactly as the browser sends them: `steps`, an object by step name (as describe_page",
      "lists the steps), each the values of that step's controls by name, including the method (for example",
      "{\"dist\": {\"metric\": \"bray\"}, \"ord\": {\"method\": \"pcoa\"}}), or true/false to switch an optional",
      "step on or off; `plot` ({step, type, args}) to choose one of the result's plots and its controls; and",
      "`preparation` ({samples, rank, depth, filter}) to use another preparation for this page only; and `second`",
      "({project: key}), where describe_page gives `second`: another project you can open, with the same sample names, whose",
      "saved table is analysed with this one's; and `split` ({by, adjust, level}), where describe_page gives `split`: `by`, a",
      "metadata column, to run the page's analyses separately in each of its levels and draw a panel for each; `adjust`,",
      "\"all\" (the default: p-values are corrected over every level) or \"level\" (within each); `level`, one level's name, to",
      "show that level's own result with every plot it has. Anything left out",
      "takes the page's default, which comes from the project's roles where it can: {} runs the page as it opens.",
      "A step of a guided workflow",
      "gives its request ready made (describe_workflow, start_workflow)." ),
    json        = list(
      type       = "object",
      properties = list(
        steps       = list(type = "object"),
        plot        = list(type = "object"),
        preparation = list(type = "object"),
        second      = list(
          type       = "object",
          properties = list(project = list(type = "string")) ),
        split       = list(
          type       = "object",
          properties = list(
            by     = list(type = "string"),
            adjust = list(type = "string", enum = list("all", "level")),
            level  = list(type = "string") ),
          required   = list("by"),
          additionalProperties = FALSE ) ),
      additionalProperties = FALSE ))

  image <- tool_arg(
    spec        = arg_tool_image(optional = TRUE),
    description = sprintf(paste(
      "The figure's size in pixels. Left out, it is %i pixels wide in the page's own proportions; with one side",
      "given, the other follows the page's proportions. Without a height, a figure with many panels (`split`) is made",
      "taller, so that they can be read." ), as.integer(mcp_image_width)),
    json        = list(
      type       = "object",
      properties = list(
        width  = list(type = "integer", minimum = image_pixels[[1]], maximum = mcp_image_max),
        height = list(type = "integer", minimum = image_pixels[[1]], maximum = mcp_image_max) ),
      additionalProperties = FALSE ))

  workflow <- tool_arg(
    spec        = arg_string(min = 1L, max = 64L, pattern = "^[A-Za-z0-9_.-]+$", optional = TRUE),
    description = "When the run is a step of a guided workflow: the workflow's id. The visit log and the Report say so.",
    json        = list(type = "string", maxLength = 64L) )

  workflow_step <- tool_arg(
    spec        = arg_int(min = 0L, max = 1000L, optional = TRUE),
    description = "With `workflow`: the step's number, as the workflow's steps give it.",
    json        = list(type = "integer", minimum = 0L, maximum = 1000L) )

  which_workflow <- tool_arg(
    spec        = arg_choice(flows),
    description = "The workflow, by its id as list_workflows gives it.",
    json        = list(type = "string", enum = as.list(flows)) )

  answers <- tool_arg(
    spec        = arg_json(optional = TRUE),
    description = paste(
      "The answers to the workflow's questions, by question id (describe_workflow lists them): a column's name",
      "for a question about a column or a role (null or \"\" for none, where the question is optional), for a",
      "role that holds a column and some of its values {\"column\": ..., \"levels\": [...]}, or a choice's id.",
      "A question left out keeps its current answer." ),
    json        = list(type = "object") )

  tried <- tool_arg(
    spec        = arg_bool(default = TRUE),
    description = "Say what else was tried with the project (the visit log's runs that were not kept, failures too).",
    json        = list(type = "boolean", default = TRUE) )

  item <- tool_arg(
    spec        = arg_int(min = 1L),
    description = "The kept result's id, as keep_result or list_report gives it.",
    json        = list(type = "integer", minimum = 1L) )

  read <- list(

    tool(
      name        = "list_pages",
      title       = "List the analysis pages",
      description = paste(
        "List the analysis pages, by area (data check, composition, alpha and beta diversity, differential",
        "abundance, longitudinal, associations, prediction, ecology, planning): each page's id, label, the mieco",
        "functions it runs and what it needs of a project. With `project`, each page also says why that project",
        "cannot use it (`unmet`), or null when it can. Next: describe_page for the page you want." ),
      permission  = "session",
      copy        = "use",
      summary     = TRUE,
      args        = list(project = tool_arg(
        spec        = arg_string(min = 4L, max = 40L, pattern = access_key_pattern, optional = TRUE),
        description = "A project's key, to say which pages it can use.",
        json        = list(type = "string") ))),

    tool(
      name        = "describe_page",
      title       = "Describe an analysis page",
      description = paste(
        "Give one analysis page's settings for a project, exactly as the browser gets them: its steps, each with",
        "its controls (type, choices, default, and which choices the project's data rule out with the page's",
        "default settings, with the reason), the notes on when to use each method (`tier`: recommended or not; `use_when`), the plots the result can",
        "draw, the preparation the page uses and why, for a page that can relate two projects' tables, `second`: which",
        "steps take the table of a second project and whether one is required; for a page whose analyses can be split by a",
        "metadata column, `split`: the columns it can be split by, and in each step which methods can (`split`; a step without",
        "it always runs on all the samples), as each plot says whether it can show every level at once (its `split`); and, if the project cannot use the page at all, why",
        "(`unmet`). Defaults already come from the project's roles. Read it before run_page: the controls' names",
        "and values are what run_page's `request` takes." ),
      permission  = "viewer",
      copy        = "use",
      args        = list(project = project, page = page) ),

    tool(
      name        = "run_page",
      title       = "Run an analysis page",
      description = paste(
        "Run one analysis page on a project, as the browser does, and return its figure (a PNG image), its",
        sprintf("tables (the first %i rows and %i columns of each; download_page gives whole tables as CSV),", mcp_table_rows, mcp_table_cols),
        "the Methods paragraph with its references, ready for a manuscript, the R code that reproduces the",
        "result with mieco, any warnings, and the preparation used. If the settings are not yet enough to run",
        "the page (a required column or group not chosen), nothing is run and the answer is `needs`: what to",
        "set, in the browser's words; set it in `request` and call again. To keep the result for the project's",
        "Report, call keep_result with the same page and request." ),
      permission  = "viewer",
      copy        = "make",
      usage_fn    = "page",
      args        = list(
        project       = project,
        page          = page,
        request       = request,
        image         = image,
        workflow      = workflow,
        workflow_step = workflow_step )),

    tool(
      name        = "download_page",
      title       = "Download an analysis page's result",
      description = paste(
        "Make a file of an analysis page's result and return a link to it: `tables` (every table as CSV, a zip",
        "when there are several), `table` (the one numbered `table`, from 1, as run_page numbers them), `methods`",
        "(the Methods paragraph and references as text), `code` (the R script), or `zip` (the figure as PNG,",
        "SVG and PDF, every table, the Methods, the R script and a README). Takes the same page and request as",
        "run_page; the result is mostly taken from the cache. The link works for a day." ),
      permission  = "viewer",
      copy        = "use",
      usage_fn    = "page",
      args        = list(
        project = project,
        page    = page,
        request = request,
        image   = image,
        what    = tool_arg(
          spec        = arg_choice(download_kinds),
          description = "What to download.",
          json        = list(type = "string", enum = as.list(download_kinds)) ),
        table   = tool_arg(
          spec        = arg_int(min = 1L, max = 1000L, optional = TRUE),
          description = "With `what: table`: which table, from 1 (the first when left out).",
          json        = list(type = "integer", minimum = 1L, maximum = 1000L) ))),

    tool(
      name        = "list_workflows",
      title       = "List the guided workflows",
      description = paste(
        "List the guided workflows (Guided Analysis), each a question a researcher may have (compare groups,",
        "follow samples over time, ...) answered by a preset sequence of analysis pages. For the project, each",
        "says whether the project has what it needs (`met`) and, if not, what is missing and how to supply it;",
        "and how far a run of it has come, if one was started. Also the project's data type, roles and",
        "preparation in words, which a workflow takes as given. Next: describe_workflow." ),
      permission  = "viewer",
      copy        = "use",
      summary     = TRUE,
      args        = list(project = project) ),

    tool(
      name        = "describe_workflow",
      title       = "Describe a guided workflow for a project",
      description = paste(
        "Give one guided workflow for a project: its questions (`asks`, each with the columns that may answer it",
        "and its current answer), what the project lacks for it, and its steps worked out for the project. Each",
        "step has a title, `say` (plain text that explains what the step's result shows and how to read it: tell",
        "it to the person beside the result), its status (ready; needs, with what to set; unmet, with why; or",
        "error), notes on methods passed over, and the `request` run_page takes. With `answers`, the steps are",
        "worked out from those answers without storing anything; if the answers give the project roles it does",
        "not have yet, `roles_to_set` lists them, and the steps' requests rely on them: store them first with",
        "start_workflow (or set_project_state), or run_page will ask for them." ),
      permission  = "viewer",
      copy        = "use",
      summary     = TRUE,
      args        = list(project = project, workflow = which_workflow, answers = answers) ),

    tool(
      name        = "list_report",
      title       = "List the results kept for the Report",
      description = paste(
        "List the results kept for a project's Report, in order, each with its page, settings in words,",
        "caption, note and the workflow step it came from; and the project's visit log (every page and",
        "settings run, whether each ran or failed, and whether it is kept), which the Report uses to say what",
        "else was tried. A result whose project data changed since it was kept has `data_changed`, the note the",
        "Report shows on it: the Report makes it again from the current data. Who ran and kept each result",
        "(`who`) is given only to someone who can edit the project." ),
      permission  = "viewer",
      copy        = "use",
      args        = list(project = project) ),

    tool(
      name        = "download_report",
      title       = "Download the Report",
      description = paste(
        "Make a project's Report from its kept results and return a link to it: `html` (one page with every",
        "figure, table, the combined Methods with one reference list, and the R script), `docx` (the same as a",
        "Word document) or `zip` (the page with every figure as PNG, SVG and PDF, every table as CSV, the",
        "Methods and the R script). Each result is made again from its settings. The link works for a day." ),
      permission  = "viewer",
      copy        = "use",
      args        = list(
        project = project,
        format  = tool_arg(
          spec        = arg_choice(c("html", "zip", "docx")),
          description = "The file to make.",
          json        = list(type = "string", enum = list("html", "zip", "docx")) ),
        tried   = tried )) )

  write <- list(

    tool(
      name        = "set_project_state",
      title       = "Set a project's data type, roles and preparation",
      description = paste(
        "Set what a project knows about itself, as its confirmation screen does: `data_type` (counts,",
        "proportions or abundances), the `roles` of its metadata columns (group: one or more columns of sample",
        "groups; subject; time; batch; control: {column, levels}; covariates; concentration; load; latitude;",
        "longitude; source and sink: {column, levels}), the `columns`' classes (categorical, numeric or ignore)",
        "and the `preparation` every page starts from (samples: {column: [values kept]}; rank: a rank or null",
        "for the features as uploaded; depth: {route: rarefy, depth, seed} or {route: as_is}; filter: {prevalence,",
        "detection}, to keep the taxa found in at least `prevalence` samples (a share of them below 1, else how many,",
        "or 'all'), each at `detection` or more (a share of the sample below 1, else in the table's units; 0 for",
        "anything above zero), left out to keep every taxon). The state is",
        "given whole, as describe_project returns it under `state`: what is left out is cleared. Analysis",
        "pages take their defaults from the roles. A depth left out of the preparation is the default, which",
        "follows the data (and, with the negative controls role, leaves them out). This changes your working copy",
        "of the project, which only you see, as the browser's confirmation screen changes a tab's; save_project",
        "saves it into the project." ),
      permission  = "viewer",
      scope       = "read",
      read_only   = FALSE,
      destructive = TRUE,
      idempotent  = TRUE,
      summary     = TRUE,
      copy        = "make",
      args        = list(
        project = project,
        state   = tool_arg(
          spec        = arg_state(),
          description = "The whole state: confirmed, data_type, roles, columns and preparation.",
          json        = list(type = "object") ))),

    tool(
      name        = "start_workflow",
      title       = "Start a guided workflow",
      description = paste(
        "Start a guided workflow for a project with the answers to its questions (describe_workflow lists",
        "them). The roles the answers name are stored in the state of your working copy, without the",
        "confirmation screen a person sees, and the result says which roles were set (`roles_set`): tell the",
        "person, and set_project_state can change them. The result",
        "has the workflow's steps worked out for the project: walk them in order, calling run_page with each",
        "ready step's page and request (and `workflow`, `workflow_step` = the step's number), telling the",
        "person the step's `say` text beside its result, and keep_result for the results worth keeping. This",
        "changes your working copy of the project, which only you see; save_project saves it." ),
      permission  = "viewer",
      scope       = "read",
      read_only   = FALSE,
      destructive = TRUE,
      summary     = TRUE,
      copy        = "make",
      args        = list(project = project, workflow = which_workflow, answers = answers) ),

    tool(
      name        = "keep_result",
      title       = "Keep a result for the Report",
      description = paste(
        "Keep a page's result for the project's Report: the same page, request and image run_page took (the",
        "Report makes the result again from them), with an optional caption and note. The same page and",
        "settings kept twice are one result; keeping it again with a caption or note changes those. download_report",
        "then makes the Report. This changes your working copy of the project, which only you see; save_project",
        "saves it into the project, save_project_as as a new one." ),
      permission  = "viewer",
      scope       = "read",
      read_only   = FALSE,
      idempotent  = TRUE,
      summary     = TRUE,
      copy        = "make",
      args        = list(
        project       = project,
        page          = page,
        request       = request,
        image         = image,
        visit_id      = tool_arg(
          spec        = arg_int(min = 1L, optional = TRUE),
          description = "The run's entry in the visit log, as run_page gave it (`visit_id`), if it gave one.",
          json        = list(type = "integer", minimum = 1L) ),
        workflow      = workflow,
        workflow_step = workflow_step,
        caption       = tool_arg(
          spec        = arg_string(max = 300L, optional = TRUE),
          description = "A caption for the result in the Report.",
          json        = list(type = "string", maxLength = 300L) ),
        note          = tool_arg(
          spec        = arg_string(max = 5000L, optional = TRUE),
          description = "A note shown with the result in the Report.",
          json        = list(type = "string", maxLength = 5000L) ))),

    tool(
      name        = "remove_result",
      title       = "Take a result out of the Report",
      description = "Take a kept result out of the project's Report. This changes your working copy of the project.",
      permission  = "viewer",
      scope       = "read",
      read_only   = FALSE,
      destructive = TRUE,
      idempotent  = TRUE,
      copy        = "make",
      args        = list(project = project, item_id = item) ))

  list(read = read, write = write)
}


#______________________________________________________________________________
#' Give the session of a tool call a directory for the files a route's job
#' writes (`server_temp`) and the address they are served at
#' (`client_temp`), as a tab's session has.
#' @noRd
mcp_work_dir <- function (REQ) {
  files <- mcp_files(REQ)
  dir.create(files[['dir']], recursive = TRUE, showWarnings = FALSE)
  REQ[['SESSION']][['server_temp']] <- files[['dir']]
  REQ[['SESSION']][['client_temp']] <- files[['url']]
  invisible(files)
}


#' Turn what a route's handler returned into a tool's result.
#'
#' @param out   The handler's answer, or a job that leads to it.
#' @param then  A function of that answer, and of the job's own result
#'              (`NULL` when there was no job), that returns the tool's
#'              result.
#' @noRd
via_route <- function (out, then) {
  if (!inherits(out, "job")) return (then(out, NULL))
  job(
    fn     = out[['fn']],
    args   = out[['args']],
    cpus   = out[['cpus']],
    failed = out[['failed']],
    finish = function (result) then(out[['finish']](result), result) )
}


#' The answer to a page request whose controls are not yet enough
#' (`needs_response()`), as a tool's result.
#' @noRd
needs_result <- function (REQ, page, out) {
  list(data = list(
    project     = REQ[['SESSION']][['project_key']],
    page        = page,
    needs       = out[['needs']],
    preparation = out[['preparation']],
    note        = paste(
      "Nothing was run: the page needs more settings. Each entry of `needs` says what to set (`step` and",
      "`param` name the control in `request`). Set them and call again." )))
}


#' The tables of a page's result, cut to what a tool returns, each with its
#' number (for `download_page`'s `table`).
#' @noRd
mcp_tables <- function (tables) {
  lapply(seq_along(tables), function (i) {
    t     <- tables[[i]]
    cols  <- as.character(unlist(t[['columns']]))
    n     <- as.integer(t[['n_rows']])
    nc    <- min(length(cols), mcp_table_cols)
    rows  <- lapply(utils::head(table_row_list(t), mcp_table_rows), function (r) unname(utils::head(r, nc)))
    cut   <- n > length(rows) || length(cols) > nc
    c(
      list(
        table     = i,
        step      = as.character(t[['step']]),
        title     = as.character(t[['title']]),
        columns   = as.list(utils::head(cols, nc)),
        rows      = rows,
        n_rows    = n,
        n_columns = length(cols) ),
      if (cut) list(note = sprintf(
        "The first %i of %s rows and %i of %i columns. download_page with what \"table\" and table %i gives the whole table.",
        length(rows), format(n, big.mark = ","), nc, length(cols), i )))
  })
}


#______________________________________________________________________________
# The handlers.
#______________________________________________________________________________


#______________________________________________________________________________
#' The analysis pages by area; with a project, why it cannot use each.
#' @noRd
tool_list_pages <- function (REQ, project = NULL) {

  areas <- pages_overview()

  if (is.null(project))
    return (list(data = list(areas = areas, note = "Give `project` to learn which pages a project can use.")))

  summary <- known_summary(REQ)
  state   <- state_effective(state_parse(REQ[['SESSION']][['state']]), summary[['detected']])
  tree    <- isTRUE(as.logical(summary[['tree']]))

  areas <- lapply(areas, function (area) {
    area[['pages']] <- lapply(area[['pages']], function (p) {
      id <- as.character(p[['id']])
      c(p, list(unmet = page_unmet(page_def(id), state, tree)))
    })
    area
  })

  list(data = list(project = REQ[['SESSION']][['project_key']], areas = areas))
}


#______________________________________________________________________________
#' One page's controls for a project: `/api/page/schema`.
#' @noRd
tool_describe_page <- function (REQ, project, page) {
  via_route(api_page_schema(REQ, page), function (out, result) list(data = list(
    project = REQ[['SESSION']][['project_key']],
    page    = out[['page']],
    note    = "run_page takes these steps' controls by name in `request`; anything left out takes its default." )))
}


#' What a run says of the second project whose table it borrowed
#' (`second_json()`), for a tool, which names a project by its key.
#' @noRd
second_for_tool <- function (REQ, second) {
  if (is.null(second)) return (NULL)
  sql <- "SELECT COALESCE(public_key, access_key) FROM projects WHERE project_id = ?"
  second[['project']] <- db_query(REQ[['DB']], sql, "TSeco1", list(as.integer(second[['project']])))
  second[['facts']]   <- as.list(second[['facts']])
  second
}


#______________________________________________________________________________
#' Run a page for a project: `/api/page/run`.
#' @noRd
tool_run_page <- function (REQ, project, page, request, image = NULL, workflow = NULL, workflow_step = NULL) {

  mcp_work_dir(REQ)
  session <- REQ[['SESSION']]

  via_route(
    out  = api_page_run(REQ, page, request, tool_image(image, page), workflow, workflow_step),
    then = function (out, result) {

      if (!is.null(out[['needs']])) return (needs_result(REQ, page, out))

      file <- file.path(session[['server_temp']], basename(as.character(out[['image_url']])))

      # A step of a workflow the caller's working copy follows is where
      # they now stand in it, as when a tab moves to that step.
      run <- if (!is.null(workflow) && !is.null(workflow_step) && !is.null(session[['copy']]))
        workflow_run(REQ[['DB']], working_copy(session), workflow)
      if (!is.null(run) && workflow_step >= 1L && workflow_step <= length(workflow_get(workflow)[['steps']]))
        api_workflow_progress(REQ, workflow, as.integer(workflow_step), finished = workflow_step == length(workflow_get(workflow)[['steps']]))

      list(
        image = readBin(file, "raw", file.size(file)),
        data  = list(
          project     = session[['project_key']],
          page        = page,
          label       = page_def(page)[['label']],
          preparation = out[['preparation']],
          second      = second_for_tool(REQ, out[['second']]),
          split       = out[['split']],
          plot        = out[['plot']],
          plots       = out[['plots']],
          image_url   = out[['image_url']],
          warnings    = as.list(c(out[['prep_warnings']], out[['warnings']])),
          notes       = as.list(out[['notes']]),
          auto        = out[['auto']],
          chosen      = out[['chosen']],
          tables      = mcp_tables(out[['tables']]),
          methods     = list(text = out[['methods']][['text']], references = as.list(out[['methods']][['references']])),
          code        = out[['code']],
          visit_id    = out[['visit_id']],
          kept        = out[['kept']],
          note        = "The figure is the image above; image_url links to the same PNG for a day." ))
    })
}


#______________________________________________________________________________
#' A file of a page's result: `/api/page/download`.
#' @noRd
tool_download_page <- function (REQ, project, page, request, image = NULL, what, table = NULL) {

  mcp_work_dir(REQ)

  via_route(
    out  = api_page_download(REQ, page, request, tool_image(image, page), what, table),
    then = function (out, result) {
      if (!is.null(out[['needs']])) return (needs_result(REQ, page, out))
      list(data = list(
        project      = REQ[['SESSION']][['project_key']],
        page         = page,
        what         = what,
        file         = out[['filename']],
        download_url = out[['download_url']],
        note         = "The link stops working after a day." ))
    })
}


#______________________________________________________________________________
#' The workflows, and what the project lacks for each: `/api/workflow/list`.
#' @noRd
tool_list_workflows <- function (REQ, project) {
  via_route(api_workflow_list(REQ), function (out, result) list(data = list(
    project   = REQ[['SESSION']][['project_key']],
    workflows = out[['workflows']],
    facts     = out[['project']],
    note      = "describe_workflow gives a workflow's questions and its steps for this project." )))
}


#______________________________________________________________________________
#' One workflow for a project: its questions (`/api/workflow/questions`)
#' and its steps (`/api/workflow/steps`), or the steps as given answers
#' would make them, without storing anything.
#' @noRd
tool_describe_workflow <- function (REQ, project, workflow, answers = NULL) {

  wf      <- workflow_get(workflow)
  asked   <- api_workflow_questions(REQ, workflow)
  summary <- known_summary(REQ)
  state   <- state_effective(state_parse(REQ[['SESSION']][['state']]), summary[['detected']])
  missing <- workflow_missing(wf, summary, state)
  run     <- workflow_run(REQ[['DB']], working_copy(REQ[['SESSION']]), workflow)

  roles <- list()
  if (is.null(answers)) {
    given <- run[['answers']]
    using <- state
  } else {
    got   <- workflow_answers_check(wf, answers, summary, state)
    given <- got[['answers']]
    using <- if (is.null(got[['state']])) state else state_effective(got[['state']], summary[['detected']])
    roles <- role_changes(state, using)
  }

  steps <- if (length(missing) == 0) workflow_resolve(wf, summary, using, given) else list()

  list(data = c(
    list(
      project  = REQ[['SESSION']][['project_key']],
      workflow = asked[['workflow']],
      asks     = asked[['asks']],
      missing  = asked[['missing']],
      facts    = asked[['project']],
      run      = asked[['run']],
      steps    = lapply(steps, tool_step_json) ),
    if (length(roles) > 0) list(
      roles_to_set = roles,
      note = paste(
        "These answers give the project roles it does not have yet (roles_to_set), and the steps' requests rely",
        "on them. Store them first with start_workflow (or set_project_state); until then run_page asks for them." )),
    if (length(missing) > 0) list(note = "The project lacks what this workflow needs (missing), so it has no steps for it yet.") ))
}


#' A workflow step for a tool: the browser's (`workflow_step_json()`)
#' without the settings it keeps in its address.
#' @noRd
tool_step_json <- function (s) {
  out <- workflow_step_json(s)
  out[['settings']] <- NULL
  out
}


#' The roles that differ between two states, each with what it is now
#' (`NULL` for a role that was cleared) and in words.
#' @return A list of `list(role, label, value, said)`.
#' @noRd
role_changes <- function (before, after) {
  # Roles nobody confirmed (the guessed sample groups) were not set.
  b   <- if (isTRUE(before[['confirmed']])) before[['roles']] %||% list() else list()
  a   <- after[['roles']] %||% list()
  key <- function (x) as.character(toJSON(x, auto_unbox = TRUE, null = "null"))
  out <- list()
  for (role in intersect(state_roles, union(names(b), names(a)))) {
    if (identical(key(b[[role]]), key(a[[role]]))) next
    out[[length(out) + 1L]] <- list(
      role  = role,
      label = state_role_labels[[role]],
      value = a[[role]],
      said  = if (is.null(a[[role]])) sprintf("%s: none", state_role_labels[[role]]) else role_said(role, a[[role]]) )
  }
  out
}


#______________________________________________________________________________
#' Start a workflow: `/api/workflow/start`, on the working copy.
#' @noRd
tool_start_workflow <- function (REQ, project, workflow, answers = NULL) {

  summary <- known_summary(REQ)
  before  <- state_effective(state_parse(REQ[['SESSION']][['state']]), summary[['detected']])

  out <- api_workflow_start(REQ, workflow, answers)

  after <- state_effective(state_parse(REQ[['SESSION']][['state']]), summary[['detected']])
  roles <- role_changes(before, after)
  title <- workflow_get(workflow)[['title']]

  said <- if (length(roles) == 0) "No role was changed."
          else paste0("These roles were set in the state of your working copy: ", paste(vapply(roles, `[[`, "", "said"), collapse = "; "), ".")

  changed(
    REQ, sprintf("The guided workflow \"%s\" was started. %s", title, said),
    workflow  = out[['workflow']],
    roles_set = roles,
    run       = out[['run']],
    steps     = lapply(out[['steps']], tool_step_json) )
}


#______________________________________________________________________________
#' Set the project's state: `/api/project/state`, on the working copy.
#' @noRd
tool_set_project_state <- function (REQ, project, state) {

  summary <- known_summary(REQ)
  before  <- state_effective(state_parse(REQ[['SESSION']][['state']]), summary[['detected']])

  api_project_state(REQ, state)

  after <- state_effective(state_parse(REQ[['SESSION']][['state']]), summary[['detected']])
  roles <- role_changes(before, after)
  prep  <- preparation_text(after, summary)

  changed(
    REQ, paste(c(
      sprintf("The state of your working copy was set: %s; preparation %s.", data_type_words[[after[['data_type']]]], prep),
      if (length(roles)) paste0("Roles changed: ", paste(vapply(roles, `[[`, "", "said"), collapse = "; "), ".") ), collapse = " "),
    state       = state_unboxed(after),
    roles_set   = roles,
    preparation = prep )
}


#______________________________________________________________________________
#' Keep a result for the Report: `/api/report/keep` (and
#' `/api/report/update` for a caption or note), on the working copy.
#' @noRd
tool_keep_result <- function (REQ, project, page, request, image = NULL, visit_id = NULL,
                              workflow = NULL, workflow_step = NULL, caption = NULL, note = NULL) {

  DB     <- REQ[['DB']]
  before <- report_count(DB, working_copy(REQ[['SESSION']]))
  out    <- api_report_keep(REQ, page, request, tool_image(image, page), visit_id, workflow, workflow_step)
  id     <- as.integer(out[['item_id']])
  label  <- page_def(page)[['label']]

  if (!is.null(caption) || !is.null(note)) api_report_update(REQ, id, caption, note)

  item <- report_items_json(db_query(DB, "SELECT * FROM report_items WHERE item_id = ?", "TKeep1", list(id), simplify = FALSE), shows_names(REQ[['SESSION']]))[[1]]
  new  <- as.integer(out[['n_items']]) > before

  if (!new && is.null(caption) && is.null(note))
    return (list(data = list(project = REQ[['SESSION']][['project_key']], changed = FALSE, item = item,
      n_items = out[['n_items']], note = "This result, with these settings, was already kept.")))

  changed(
    REQ, if (new) sprintf("The result of the page \"%s\" was kept for the Report, which now holds %i.", label, as.integer(out[['n_items']]))
         else sprintf("The caption or note of the kept result of the page \"%s\" was changed.", label),
    item    = item,
    n_items = out[['n_items']] )
}


#______________________________________________________________________________
#' Take a result out of the Report: `/api/report/remove`.
#' @noRd
tool_remove_result <- function (REQ, project, item_id) {
  page <- report_item(REQ, item_id)[['page']]
  out  <- api_report_remove(REQ, item_id)
  changed(
    REQ, sprintf("A kept result of the page \"%s\" was taken out of the Report, which now holds %i.", page_label(page), as.integer(out[['n_items']])),
    n_items = out[['n_items']] )
}


#______________________________________________________________________________
#' What is kept for the Report, and the visit log: `/api/report/list`.
#' @noRd
tool_list_report <- function (REQ, project) {
  out <- api_report_list(REQ)
  list(data = list(
    project = REQ[['SESSION']][['project_key']],
    items   = out[['items']],
    visits  = out[['visits']],
    max     = out[['max']] ))
}


#______________________________________________________________________________
#' The Report as a file: `/api/report/download`.
#' @noRd
tool_download_report <- function (REQ, project, format, tried = TRUE) {
  mcp_work_dir(REQ)
  via_route(api_report_download(REQ, format, tried), function (out, result) list(data = list(
    project      = REQ[['SESSION']][['project_key']],
    format       = format,
    file         = out[['filename']],
    download_url = out[['download_url']],
    note         = "The link stops working after a day." )))
}
