#______________________________________________________________________________
# The tools an AI app can call through the MCP endpoint (`R/mcp.R`).
#
# `mcp_tool_table()` is to tools what the route table is to routes: every
# tool, with its name, what it tells a model about itself, the permission it
# needs, and its arguments. `tool_call()` checks a call against that
# declaration the way the router checks a request: who is calling, whether
# they may use the project they name, and whether each argument is valid.
# The handlers (`tool_*()`) check nothing themselves.
#
# A tool call has no browser tab behind it. The caller is a user (with
# `auth = "none"` the local owner, with `auth = "accounts"` the user of the
# request's bearer token), each call names its project by key, and
# the work is done on the saved project, never on a tab's unsaved changes.
# For the length of the call, `REQ$SESSION` holds that user and project in
# the shape a tab's session has, without a session id or key, so that the
# argument checks and the helpers that turn stored files into paths work as
# they do for the browser. Jobs are submitted without a session: a model
# may call several tools at once, and none of them replaces another.
#
# Figures, tables and exports are written under `<temp_dir>/mcp/`, each
# call in a directory of its own with an unguessable name, and are removed
# by the cleanup timer after `session_hours`, like a tab's files.
#
# Everything a tool returns that came out of a user's file (titles,
# descriptions, field names and values, taxa, table cells) is a value in
# the result's data. None of it is ever part of a tool's name, description
# or schema, which are fixed text written here.
#
# The tools in this file only read and compute. Those that change data
# (`R/mcp-write.R`, `R/mcp-upload.R`) declare `read_only = FALSE`, the
# permission they need and, where the browser's route has one, the access
# rule that looks at their arguments. Three things decide whether such a
# tool is offered to a caller at all (`mcp_tools()`): the server's setting
# (`mcp_writes`), the authentication mode (sharing needs accounts), and,
# with accounts, whether the person let this app make changes (the token's
# `write` scope). `tool_call()` then holds every change to two more rules,
# for all such tools alike: one connection may make only so many changes an
# hour, and every change is written to the record the person can read
# (`R/apps.R`). Tools that change only the caller's own working copy
# (`R/mcp-copies.R`), as a browser tab changes its draft, need no more
# than reading, and are neither capped nor recorded; saving the copy is.
#
# The tools that expose data or cannot be undone (sharing, publishing,
# deleting, a new share link) act only when called with `confirm: true`;
# without it they say what would happen and change nothing. That is a
# request to the app to put the consequence to the person first. It is not
# a barrier: what stands between an instruction hidden in a project's text
# and these tools is the read-only choice at approval, the app's own
# prompt before a tool it is told is destructive, the cap, and the record.
#______________________________________________________________________________


# What a tool may ask of its caller. `session`: nothing beyond being a
# caller. `viewer`, `editor`: that access to the project the call names.
tool_levels <- c("session", "viewer", "editor")

# Most projects `list_projects` returns.
mcp_projects_max <- 200L

# In `describe_project`: most values listed for a categorical field, most
# taxa named per rank.
mcp_levels_max <- 50L
mcp_taxa_max   <- 10L


#______________________________________________________________________________
#' Declare one tool.
#'
#' @param name         The tool's name, as the model calls it. The handler
#'                     is the function `tool_<name>`.
#' @param title        A short name for people.
#' @param description  What the tool does and returns, for the model.
#' @param permission   One of `tool_levels`. Whatever the level, a call that
#'                     names a project is refused unless the caller can read
#'                     that project.
#' @param read_only    Does the tool leave all data as it was?
#' @param args         A named list of declarations made with `tool_arg()`.
#'                     An argument called `project` is a project key. The
#'                     handler takes each under its own name, except
#'                     `function`, which it takes as `fn` (`handler_args()`).
#' @param scope        What the person must have let the app do for the
#'                     tool to be offered: `"read"` or `"write"`. A tool
#'                     that changes data needs `"write"`; so do the few
#'                     that only read but exist to serve those.
#' @param rule         The name of an entry of `access_rules` (`R/access.R`)
#'                     that checks the call's arguments, as for a route.
#' @param modes        The authentication modes in which the tool exists.
#' @param destructive  For a tool that changes data: does it replace or
#'                     remove something, or expose it, rather than only add?
#' @param idempotent   For a tool that changes data: does calling it again
#'                     with the same arguments change nothing more?
#' @param open_world   Does the tool reach people other than its caller?
#' @param usage_fn     For the record of the server's use, as for a route:
#'                     the argument that names the page the call runs.
#' @param summary      Does the handler need the project's summary before
#'                     its arguments are checked, as the browser's routes
#'                     have it (`arg_state()`, `arg_page_request()`)? Then
#'                     `tool_call()` fetches it first if the main process
#'                     does not have it, and the handler must answer
#'                     without a job of its own.
#' @param copy         The caller's working copy of the project
#'                     (`R/mcp-copies.R`): `"none"`, the tool works on the
#'                     saved project; `"use"`, on the working copy if the
#'                     caller has one, else on the saved project, read
#'                     only; `"make"`, on the working copy, made first if
#'                     the caller has none. A tool that changes only the
#'                     caller's own working copy needs no more than the
#'                     `read` scope, and is neither capped nor recorded as
#'                     a change: a browser viewer does the same in a tab.
#' @param guests       For a tool that needs the `write` scope: is it
#'                     offered all the same to a caller who has not signed
#'                     in, as the browser offers it to a guest?
#' @param needs_user   Does a call need its caller to be someone: a caller
#'                     who has not signed in is then made a guest first, as
#'                     a browser is (`tool_new_guest()`). By default, a
#'                     tool that changes a working copy.
#' @return A list of class `tool`.
#' @noRd
tool <- function (
    name, title, description, permission, args = list(), read_only = TRUE,
    scope = if (read_only) "read" else "write", rule = NULL, modes = auth_modes,
    destructive = FALSE, idempotent = read_only, open_world = FALSE,
    usage_fn = NULL, summary = FALSE, copy = "none", guests = FALSE,
    needs_user = identical(copy, "make") && !read_only ) {

  stopifnot(
    is_scalar_character(name), grepl("^[a-z][a-z_]{0,63}$", name),
    is_scalar_character(title),
    is_scalar_character(description),
    is_one_of(permission, tool_levels),
    is_bool(read_only),
    is_one_of(scope, oauth_scopes),
    is_one_of(copy, c("none", "use", "make")),
    copy == "none" || "project" %in% names(args),
    read_only || scope == "write" || copy != "none",
    is_bool(guests), !guests || scope == "write",
    is_bool(needs_user),
    is.null(rule) || is_one_of(rule, names(access_rules)),
    is.character(modes), length(modes) > 0, all(modes %in% auth_modes),
    is_bool(destructive), !(read_only && destructive),
    is_bool(idempotent),
    is_bool(open_world),
    is.list(args),
    length(args) == 0 || (!is.null(names(args)) && all(grepl("^[a-z_]+$", names(args)))),
    all(vapply(args, function (a) inherits(a, "arg_spec") && is.list(a[['json']]), logical(1))),
    permission == "session" || "project" %in% names(args),
    is.null(usage_fn) || is_one_of(usage_fn, names(args)),
    is_bool(summary), !summary || "project" %in% names(args) )

  # What kind of action a call is, for the record of the server's use.
  usage <- unname(usage_tool_kinds[name])
  if (length(usage) != 1 || is.na(usage)) usage <- "tool"

  structure(class = "tool", list(
    name        = name,
    title       = title,
    description = description,
    handler     = paste0("tool_", name),
    permission  = permission,
    read_only   = read_only,
    scope       = scope,
    rule        = rule,
    modes       = modes,
    destructive = destructive,
    idempotent  = idempotent,
    open_world  = open_world,
    usage       = usage,
    usage_fn    = usage_fn,
    summary     = summary,
    copy        = copy,
    guests      = guests,
    needs_user  = needs_user,
    strict      = TRUE,
    args        = args ))
}


#' Declare one argument of a tool: how it is checked, and how it is
#' described to the model.
#'
#' @param spec         An argument declaration from an `arg_*()` function
#'                     (`R/router.R`).
#' @param description  What the argument means, for the model.
#' @param json         The argument's JSON Schema, without its description.
#' @noRd
tool_arg <- function (spec, description, json) {
  stopifnot(inherits(spec, "arg_spec"), is_scalar_character(description), is.list(json))
  spec[['json']] <- c(json, list(description = description))
  spec
}


#______________________________________________________________________________
#' The tool table: every tool, in the order clients are shown them.
#' @return A list of `tool` objects, named by tool.
#' @noRd
mcp_tool_table <- function () {

  schema_once("mcp_tools", {

    project <- tool_arg(
      spec        = arg_string(min = 4L, max = 40L, pattern = access_key_pattern),
      description = "The project's key, as list_projects gives it.",
      json        = list(type = "string") )

    samples <- tool_arg(
      spec        = arg_subset_args(optional = TRUE),
      description = paste(
        "Use only some of the samples. `cat` keeps the samples whose value of a categorical field is in the list given",
        "(the list's order is also the order of the groups in a figure). `num` keeps the samples whose value of a numeric",
        "field lies between the two numbers given." ),
      json        = list(
        type       = "object",
        properties = list(
          cat = list(type = "object", additionalProperties = list(type = "array", items = list(type = "string"), minItems = 1L)),
          num = list(type = "object", additionalProperties = list(type = "array", items = list(type = "number"), minItems = 2L, maxItems = 2L)) ),
        additionalProperties = FALSE ))

    # Only what this server can make (`export_choices()`).
    exports <- intersect(export_whats, export_choices())

    tools <- list(

      tool(
        name        = "list_projects",
        title       = "List projects",
        description = paste(
          "List the projects (microbiome datasets) you can open: the caller's own and the public examples; for an",
          "app that has not signed in, the public ones and those it saved, copied or uploaded as a guest.",
          "Each has a key, which the other tools take as `project`, a title, and its numbers of samples and taxa." ),
        permission  = "session" ),

      tool(
        name        = "describe_project",
        title       = "Describe a project",
        description = paste(
          "Describe one project: its title and description, how many samples and taxa it has, whether it has a",
          "phylogenetic tree, and its state: the kind of values its table holds (whole-number counts, proportions",
          "or other abundances), whether that was confirmed, the roles its metadata columns have (sample groups,",
          "subject, time, batch, controls, ...), and the preparation every analysis starts from (samples kept,",
          "rank, rarefying depth, filter of the taxa); `state` is the whole state as set_project_state takes it, and `detected` what",
          "was guessed from the file (data type, column classes, roles, a depth). Also its metadata fields",
          "(categorical with their values, numeric with their range), and its taxonomic ranks with the most",
          "abundant taxa of each. Call this first: the other tools take field names exactly as they are spelled",
          "here, and the analysis pages take their defaults from the roles. If you have a working copy of the",
          "project, the state is the copy's; `working_copy` says whether it has unsaved changes." ),
        permission  = "viewer",
        copy        = "use",
        args        = list(project = project) ),

      tool(
        name        = "export",
        title       = "Export data",
        description = paste(
          "Write part of a project to a file and return a link to download it: `biom` (the whole dataset as a BIOM",
          "file), `xlsx` (an Excel workbook of counts, metadata and taxonomy), `counts` (tab-separated, a feature to a",
          "row), `metadata` or `taxonomy` (CSV), `tree` (Newick), `qiime2` or `mothur` (a zip of the text files that",
          "program reads: counts, and metadata, taxonomy and tree where the project has them), or for R, as an .rds",
          "file, `phyloseq`, `se` (a SummarizedExperiment) or `tse` (a TreeSummarizedExperiment). `what` lists the",
          "ones this server can make.",
          "The link works for a day." ),
        permission  = "viewer",
        args        = list(
          project  = project,
          what     = tool_arg(
            spec        = arg_choice(exports),
            description = "What to export.",
            json        = list(type = "string", enum = as.list(exports)) ),
          format   = tool_arg(
            spec        = arg_choice(c("json", "hdf5", "tab"), default = "json"),
            description = "For `biom`: the file format. `tab` is a plain table of counts.",
            json        = list(type = "string", enum = list("json", "hdf5", "tab"), default = "json") ))) )

    # The analysis pages, the guided workflows and the Report
    # (`R/mcp-pages.R`): those that read go after describe_project, in the
    # order an app uses them; those that change the saved project lead the
    # tools that change data.
    pages <- mcp_page_tools(project)
    tools <- c(tools[1:2], pages[['read']], tools[-(1:2)], pages[['write']], mcp_copy_tools(project), mcp_write_tools(project, samples))

    names(tools) <- vapply(tools, function (t) t[['name']], character(1))
    tools
  })
}


#' The tools a server offers a caller.
#'
#' A tool that needs the `write` scope is offered only if the server's
#' configuration allows changes (`mcp_writes`); a tool exists only in the
#' authentication modes it names.
#'
#' @param caller  Who is asking (`mcp_identify()`): the tools are then
#'                limited to what the person let this app do. `NULL` for
#'                every tool the server has. A caller who has not signed
#'                in gets the tools a browser guest has: those that read,
#'                those that change only their own working copy, and the
#'                few that a guest may use (`guests`); `sign_in` is only
#'                for them.
#' @noRd
mcp_tools <- function (config = list(), caller = NULL) {

  mode      <- config[['auth']] %||% "none"
  anonymous <- isTRUE(caller[['anonymous']])

  Filter(x = mcp_tool_table(), function (t) {
    (t[['scope']] == "read" || isTRUE(config[['mcp_writes']])) &&
      mode %in% t[['modes']] &&
      (is.null(caller) || t[['scope']] %in% caller[['scope']] || (anonymous && t[['guests']])) &&
      (t[['name']] != "sign_in" || is.null(caller) || anonymous)
  })
}


#______________________________________________________________________________
#' The `guest_id` argument every tool takes on a server with accounts
#' (`R/mcp-session.R`). It is not one of a tool's own arguments:
#' `mcp_take_guest_id()` takes it out of a call before they are checked.
#' @noRd
guest_id_arg <- function () list(
  type        = "string",
  description = paste(
    "Your guest id, exactly as an earlier result of this server gave it (`guest_id`). Once a result has given you",
    "one, send it with every tool call in this conversation, unchanged: it is how this server finds the work of an",
    "app that has not signed in. Leave it out if no result has given you one; never make one up." ))


#______________________________________________________________________________
#' A tool as `tools/list` shows it.
#' @param guests  Does the server have guests, so that the tool takes
#'                `guest_id`?
#' @noRd
tool_definition <- function (tool, caller = NULL, guests = FALSE) {

  args     <- tool[['args']]
  required <- names(args)[!vapply(args, function (a) a[['optional']], logical(1))]
  props    <- c(lapply(args, function (a) a[['json']]), if (isTRUE(guests)) list(guest_id = guest_id_arg()))

  list(
    name        = tool[['name']],
    title       = tool[['title']],
    description = tool[['description']],
    inputSchema = c(
      list(type = "object"),
      if (length(props) > 0)    list(properties = props),
      if (length(required) > 0) list(required = as.list(required)),
      list(additionalProperties = FALSE) ),
    # Hints for the app, which may ask its user before a call it is told
    # is destructive. An app is free to ignore them.
    annotations = list(
      readOnlyHint    = tool[['read_only']],
      destructiveHint = tool[['destructive']],
      idempotentHint  = tool[['idempotent']],
      openWorldHint   = tool[['open_world']] ))
}


#______________________________________________________________________________
#' Who is calling the MCP endpoint: what `mcp_post()` found out from the
#' token (`mcp_identify()`) and, for a caller who has not signed in, from
#' their session (`mcp_session_resolve()`).
#' @return `list(user_id, grant_id, scope, app)`, and `anonymous` for a
#'         caller who has not signed in, whose `user_id` is their session's
#'         guest or `NULL`.
#' @noRd
mcp_caller <- function (REQ) {

  caller <- REQ[['CALLER']]

  if (isTRUE(caller[['anonymous']]))
    return (caller)

  if (is.null(caller[['user_id']]))
    stop_unauthorized("Sign in to use this server.")

  caller
}


#______________________________________________________________________________
#' Check a tool call against the tool's declaration, then run its handler.
#'
#' The order is the router's: who is calling, whether they may do this with
#' the project they name, whether the arguments are valid, whether the
#' tool's rule allows it, and only then the handler.
#'
#' A tool that changes data is held to two more things here, so that no
#' handler can leave them out: the cap on changes per connection and hour,
#' checked before anything is done, and the record of changes, written
#' when the handler reports one. A handler reports a change by returning
#' `change`, one sentence saying what changed (and `project_id`, if the
#' project changed is not the one the call named).
#'
#' @param tool  A `tool`.
#' @param args  The call's arguments, as they came.
#' @return What the handler returns: `list(data, image)`, or a job whose
#'         `finish` returns that. Stops with an `atima_http_error` if the
#'         call is refused.
#' @noRd
tool_call <- function (REQ, tool, args) {

  DB     <- REQ[['DB']]

  # What kind of action this is, for the record of the server's use.
  usage_tool(REQ, tool)

  # A working copy, an upload or a saved project is someone's: a caller
  # who has not signed in becomes a guest the first time they need one
  # (`R/mcp-session.R`), their session's or, without a session, one with a
  # new guest id that the result gives back. A page run alone does not
  # make them one; its run is then in no visit log. If the call fails, the
  # guest is undone with everything else it wrote.
  caller <- mcp_caller(REQ)
  if (isTRUE(tool[['needs_user']]) && is.null(caller[['user_id']]) && isTRUE(caller[['anonymous']]))
    caller <- tool_new_guest(REQ, caller)
  REQ[['CALLER']] <- caller

  name <- if (!is.null(caller[['user_id']]))
    db_query(DB, "SELECT full_name FROM users WHERE user_id = ?", "TCall1", list(caller[['user_id']]))

  REQ[['SESSION']] <- list(user_id = caller[['user_id']], job_user = tool_job_user(REQ, caller))

  if (is_scalar_character(args[['project']]) && "project" %in% names(tool[['args']]))
    REQ[['SESSION']] <- tool_session(REQ, caller, args[['project']], tool[['permission']], tool[['copy']])

  REQ[['SESSION']][['full_name']] <- name

  # Changes to data are capped and recorded; changes to one's own working
  # copy are not, as in a browser tab.
  if (tool_changes_data(tool))
    check_change_cap(REQ, caller)

  checked <- function () tool_run(REQ, tool, args, caller)

  # The project's summary first, for the checks that need it: the browser
  # always has it before it sends such a request.
  if (isTRUE(tool[['summary']]) && !is.null(REQ[['SESSION']][['bf_id']]) && is.null(memo_get(REQ)))
    return (job(
      fn     = "work_summary",
      args   = list(
        ctx  = worker_ctx(REQ[['CONFIG']]),
        file = biom_path(REQ, REQ[['SESSION']][['bf_id']]) ),
      finish = function (result) {
        memo_set(REQ, result[['data']])
        out <- checked()
        if (inherits(out, "job")) stop("A tool that asks for the summary first returned a job: ", tool[['name']])
        out
      }))

  checked()
}


#' The rest of `tool_call()`, once the caller and the project are known:
#' the arguments, the tool's rule, the handler and the record of changes.
#' @noRd
tool_run <- function (REQ, tool, args, caller) {

  DB   <- REQ[['DB']]
  args <- validate_args(tool, args, REQ)

  # What the checked arguments say about the call, as for a route.
  usage_args(REQ, tool, args)

  if (!is.null(tool[['rule']]))
    access_rules[[tool[['rule']]]](REQ, args)

  names(args) <- handler_args(names(args))

  record <- function (out) {
    if (!is.null(out[['change']]) && tool_changes_data(tool))
      record_change(DB, caller, tool[['name']], out[['change']], out[['project_id']] %||% REQ[['SESSION']][['project_id']])
    tool_guest_result(REQ, tool_signed_in_result(REQ, tool_copy_result(REQ, tool, out)))
  }

  handler <- get(tool[['handler']], envir = asNamespace("atima"), mode = "function")
  out     <- do.call(handler, c(list(REQ = REQ), args))

  if (!inherits(out, "job")) return (record(out))

  # A route's own handler may say what to do when its job fails (the visit
  # log notes a failed page run); that is done before the failure becomes
  # the tool's answer.
  job(
    fn     = out[['fn']],
    args   = out[['args']],
    cpus   = out[['cpus']],
    failed = out[['failed']],
    finish = function (result) record(out[['finish']](result)) )
}


#______________________________________________________________________________
#' The project a tool call names, in the shape of a tab's session.
#'
#' Without a working copy (`copy = "none"`, or `"use"` when the caller has
#' none) the call reads the saved project (`working_copy()`), so
#' `saved_copy` is set, and changes nothing of it: a page run leaves no
#' entry in its visit log. With one, the session is the copy's, as a tab's
#' is its draft's (`tool_copy_open()`), and the copy's visit log, Report,
#' workflow runs and state are what the call reads and writes. The R code
#' a page gives downloads the project's stored file by its key
#' (`draft_key`): a working copy always has the saved project's file.
#'
#' @param level  The tool's permission (`caller_project()`).
#' @param copy   The tool's `copy`.
#' @noRd
tool_session <- function (REQ, caller, key, level, copy = "none") {

  DB      <- REQ[['DB']]
  user_id <- caller[['user_id']]

  session <- tryCatch(
    expr  = caller_project(DB, user_id, key, level),
    error = function (e) {
      # Someone who has not signed in is told how to reach the projects
      # that are not public, whether or not the key is one.
      if (isTRUE(caller[['anonymous']]) && inherits(e, "atima_http_error") && identical(as.integer(e[['status']]), 404L))
        stop_not_found(paste(
          "There is no project with that key, or you do not have access to it.",
          "This app has not signed in, so it can use public projects and those it saved, copied or uploaded as",
          "a guest; call sign_in to use a person's own projects." ))
      stop(e)
    })

  perm <- if (!is.null(user_id))
    db_query(DB, "SELECT permission_id FROM permissions WHERE project_id = ? AND user_id = ?", "TSess1", list(session[['project_id']], user_id))

  session <- c(session, list(
    saved_copy    = TRUE,
    log_visits    = FALSE,
    draft_key     = session[['project_key']],
    is_saved      = TRUE,
    permission_id = perm %||% NA_integer_,
    job_user      = REQ[['SESSION']][['job_user']] ))

  if (copy == "none" || is.null(user_id)) return (session)

  found <- tool_copy_find(DB, user_id, session[['project_id']], REQ[['CONFIG']][['session_ttl']])
  if (is.null(found) && copy == "make") found <- tool_copy_make(REQ, user_id, session[['project_id']])
  if (is.null(found)) return (session)

  tool_copy_open(REQ, session, found)
}


#' Does a tool change data, so that it is capped and recorded? Not one that
#' only reads, and not one that changes only the caller's working copy.
#' @noRd
tool_changes_data <- function (tool) {
  !tool[['read_only']] && identical(tool[['scope']], "write")
}


#' Who a call's jobs count against (`jobs_per_user`): the caller, or, for
#' one who has not signed in and has no guest yet, their address.
#' @noRd
tool_job_user <- function (REQ, caller) {
  if (!is.null(caller[['user_id']])) return (caller[['user_id']])
  paste0("address:", REQ[['CLIENT']][['ip_address']] %||% "unknown")
}


#' May this caller use the tools that change data? The server allows them
#' (`mcp_writes`) and the person let the app make changes (its scope).
#' @noRd
tool_writes <- function (config, caller) {
  isTRUE(config[['mcp_writes']]) && "write" %in% caller[['scope']]
}


#' The names under which a handler takes a tool's arguments. They are the
#' arguments' own names, but for `function`: that is the natural name for a
#' model to use, and a reserved word in R.
#' @noRd
handler_args <- function (names) {
  names[names == "function"] <- "fn"
  names
}


#______________________________________________________________________________
#' Finish a handler that needs the summary of the call's project.
#'
#' @param then  A function of the summary (`biom_summary()`) that returns
#'              the handler's result.
#' @return What `then` returns if the main process has the summary in
#'         memory; otherwise a job that fetches it first.
#' @noRd
with_summary <- function (REQ, then) {

  data <- memo_get(REQ)
  if (!is.null(data)) return (then(data))

  job(
    fn     = "work_summary",
    args   = list(
      ctx  = worker_ctx(REQ[['CONFIG']]),
      file = biom_path(REQ, REQ[['SESSION']][['bf_id']]) ),
    finish = function (result) {
      memo_set(REQ, result[['data']])
      then(result[['data']])
    })
}


#' A new directory for one call's files, and the address it is served at.
#' The name cannot be guessed, as a session key cannot.
#' @return `list(dir, url)`
#' @noRd
mcp_files <- function (REQ) {
  name <- random_string(24)
  list(
    dir = file.path(REQ[['CONFIG']][['temp_dir']], "mcp", name),
    url = paste0(REQ[['CONFIG']][['base_url']], "/tmp/mcp/", name) )
}


#______________________________________________________________________________
# The tools' handlers. Each is called as `tool_<name>(REQ, <arguments>)`
# after `tool_call()` has checked the call, and returns `list(data)` or
# `list(data, image)`, or a job that ends in one.
#______________________________________________________________________________


#______________________________________________________________________________
#' The projects the caller can open: those in their own tree, then the
#' public ones.
#' @noRd
tool_list_projects <- function (REQ) {

  DB      <- REQ[['DB']]
  user_id <- REQ[['SESSION']][['user_id']] %||% NA_integer_

  sql <- paste0(
    "SELECT p.project_id, p.title, p.access_key, p.public_key, p.n_samples, p.n_taxa, p.has_tree,",
    "       m.permission_id",
    " FROM projects p",
    " LEFT JOIN permissions m ON m.project_id = p.project_id AND m.user_id = ?",
    " WHERE (m.permission_id IS NOT NULL OR p.public_key IS NOT NULL) AND p.deleted_utc IS NULL",
    " ORDER BY (m.permission_id IS NULL), p.title, p.project_id",
    " LIMIT ?" )
  found <- db_query(DB, sql, "TLProj1", list(user_id, mcp_projects_max + 1L), simplify = FALSE)

  more  <- nrow(found) > mcp_projects_max
  found <- utils::head(found, mcp_projects_max)

  projects <- lapply(seq_len(nrow(found)), function (i) {
    row <- found[i, , drop = FALSE]
    list(
      project = if (is.na(row[['public_key']])) row[['access_key']] else row[['public_key']],
      title   = row[['title']],
      access  = project_access(DB, row[['project_id']], user_id),
      public  = !is.na(row[['public_key']]),
      samples = row[['n_samples']],
      taxa    = row[['n_taxa']],
      tree    = isTRUE(as.logical(row[['has_tree']])) )
  })

  list(data = c(
    list(projects = projects),
    if (more) list(note = sprintf("Only the first %i projects are listed.", mcp_projects_max)) ))
}


#______________________________________________________________________________
#' What a project holds.
#' @noRd
tool_describe_project <- function (REQ, project) {

  session <- REQ[['SESSION']]

  with_summary(REQ, function (summary) {

    fields <- lapply(summary[['fields']], function (field) {

      if (identical(as.character(field[['class']]), "numeric"))
        return (list(
          name  = as.character(field[['name']]),
          class = "numeric",
          min   = as.numeric(field[['min']]),
          max   = as.numeric(field[['max']]) ))

      levels <- as.character(unlist(field[['levels']]))

      c(
        list(
          name     = as.character(field[['name']]),
          class    = as.character(field[['class']]),
          n_values = length(levels),
          values   = as.list(utils::head(levels, mcp_levels_max)) ),
        if (length(levels) > mcp_levels_max) list(note = sprintf("Only the first %i values are listed.", mcp_levels_max)),
        if (length(field[['colors']]) > 0) list(colors = lapply(field[['colors']], as.character)) )
    })

    ranks <- as.character(unlist(summary[['ranks']]))

    taxa <- lapply(ranks, function (rank) {
      names <- as.character(unlist(summary[['taxa']][[rank]]))
      list(rank = rank, n_taxa = length(names), most_abundant = as.list(utils::head(names, mcp_taxa_max)))
    })

    state    <- state_effective(state_parse(session[['state']]), summary[['detected']])
    detected <- plain_detected(summary[['detected']])

    list(data = list(
      project     = session[['project_key']],
      title       = session[['title']],
      description = html_text(session[['description']]),
      access      = session[['access']],
      public      = session[['is_public']],
      samples     = session[['n_samples']],
      taxa        = session[['n_taxa']],
      tree        = isTRUE(as.logical(summary[['tree']])),
      data_type   = state[['data_type']],
      confirmed   = isTRUE(state[['confirmed']]),
      roles       = state[['roles']],
      preparation = list(
        text    = preparation_text(state, summary),
        samples = state[['preparation']][['samples']],
        rank    = state[['preparation']][['rank']],
        depth   = state[['preparation']][['depth']],
        filter  = state[['preparation']][['filter']] ),
      depths      = list(lowest = min(as.numeric(unlist(summary[['depths']]))), highest = max(as.numeric(unlist(summary[['depths']])))),
      # The state as set_project_state takes it, and what was detected
      # from the file, which the confirmation screen shows as its guesses.
      state       = state_unboxed(state),
      detected    = list(
        data_type = detected[['data_type']],
        columns   = detected[['columns']],
        roles     = detected[['roles']] %||% json_object(),
        depth     = detected[['depth']] ),
      fields      = fields,
      ranks       = taxa,
      note        = paste(
        if (!isTRUE(state[['confirmed']])) paste(
          "Nothing about this project has been confirmed yet: `detected` holds the guesses, of which only the",
          "sample groups are in force as a role. Pages take their defaults from the roles." ),
        "Next: list_pages or list_workflows, then describe_page and run_page." ) ))
  })
}


#______________________________________________________________________________
#' Write part of a project to a file and return its address.
#' @noRd
tool_export <- function (REQ, project, what, format = "json") {

  session <- REQ[['SESSION']]
  files   <- mcp_files(REQ)
  file    <- sprintf("%s.%s", what, export_ext(what, format))

  # The workbook's rarefied sheet is at the project's preparation depth.
  prep  <- state_parse(session[['state']])[['preparation']][['depth']]
  depth <- if (what == "xlsx" && identical(prep[['route']], "rarefy")) as.integer(prep[['depth']])

  job(
    fn   = "work_export",
    args = list(
      ctx         = worker_ctx(REQ[['CONFIG']]),
      src         = biom_path(REQ, session[['bf_id']]),
      dest        = file.path(files[['dir']], file),
      what        = what,
      format      = format,
      title       = session[['title']],
      description = session[['description']],
      depth       = depth ),
    finish = function (result) list(data = list(
      project      = session[['project_key']],
      what         = what,
      file         = file,
      download_url = paste0(files[['url']], "/", file),
      note         = "The link stops working after a day." )) )
}
