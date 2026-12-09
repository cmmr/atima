#______________________________________________________________________________
# The controls of the analysis pages, and whether a request's arguments are
# valid.
#
# mieco describes its own functions (`mieco::mieco_schema()`: every
# argument's type, choices, limits, default, and when it has any effect;
# the registry rows of each method, metric and test) and checks a set of
# arguments against that description without running anything
# (`mieco::mieco_check()`). The page registry (`R/pages.R`) says which
# functions a page chains. This file puts the two together:
#
#  * `page_schema()`: for one page and one project, each step's controls,
#    the controls of each way of drawing the result, and the choices with
#    their registry columns, disabled with a reason where the project's data
#    rule them out and flagged where the preparation makes them doubtful;
#  * `check_page_request()`: a request's arguments, checked step by step
#    with `mieco_check()` against the project's columns, before a job is
#    queued.
#
# Everything here is a function of a page's id, the arguments, the
# project's summary (`biom_summary()`) and its state (`R/project-state.R`).
# Nothing reads the request or the session, so the same checks serve any
# caller. They run in the main process: they look at a description of a few
# hundred kilobytes and never at a stored file.
#
# The `check_*()` functions stop with a plain error whose message completes
# the sentence "Argument '<name>' ...", which is how the router reports it.
#______________________________________________________________________________


# Computed once per process: mieco's descriptions do not change while it is
# loaded.
schema_env <- new.env(parent = emptyenv())

schema_once <- function (key, code) {
  if (is.null(schema_env[[key]])) schema_env[[key]] <- code
  schema_env[[key]]
}


#' mieco's description of one function.
#' @noRd
mieco_entry <- function (fn) {
  schema_once(paste0("mieco_", fn), mieco_schema(fn))
}


#' A hash of mieco's whole description, which changes when mieco's
#' functions or registries do. Results cached by the worker are keyed by it.
#' @noRd
mieco_schema_hash <- function () {
  schema_once("mieco_hash", substr(as.character(sha256(serialize(
    list(as.character(utils::packageVersion("mieco")), mieco_schema()), NULL ))), 1, 16))
}


# The arguments of a wrapper that describe the samples' design, which only a
# method with a model of the samples (`design` other than "none") reads.
design_params <- c("groups", "given", "formula")

# The arguments that choose a step's method. A step's function has at most
# one of them with registry rows for choices.
selector_names <- c("metric", "method", "test")


#' The argument of a function that chooses its method by name from a
#' registry, if it has one.
#' @noRd
selector_of <- function (fn) {
  for (p in mieco_entry(fn)[['params']])
    if (p[['name']] %in% selector_names && !is.null(p[['from']])) return (p[['name']])
  NULL
}


#______________________________________________________________________________
# A step of several functions none of which chooses a method from a registry
# (`c("enterotype", "dmm", "valencia")`, `c("log_ratio", "balance")`): atima
# offers the functions themselves as the step's methods, named and explained
# as mieco's own help pages name and describe them, in a selector of its own
# (`fn_selector`). It is no argument of any of them (`step()` checks that),
# and is not passed on. A step of several wrappers that do choose from a
# registry (`c("dist_ord", "count_ord")`) offers all their methods in the
# selector they share. Either way, the method chosen decides the function
# that runs.

# The name of atima's selector of a step's function.
fn_selector <- "method"


#' Does atima choose the step's function itself?
#' @noRd
fn_selected <- function (step) {
  length(step[['fn']]) > 1 && all(vapply(step[['fn']], function (fn) is.null(selector_of(fn)), logical(1)))
}


#' The argument that chooses a step's method: its functions' own selector,
#' or atima's choice of function.
#' @noRd
step_selector <- function (step) {
  if (fn_selected(step)) return (fn_selector)
  selector_of(step[['fn']][[1]])
}


#' mieco's help pages, parsed: the installed package's, or, for mieco
#' loaded from a source checkout (pkgload), whose installed help cannot be
#' read, those of the checkout's `man/` (as mieco's own `rd_pages()` reads
#' them). None, if neither can be read.
#' @param path  Where mieco is (`system.file()`: the checkout, under pkgload).
#' @noRd
mieco_rd_db <- function (path = system.file(package = "mieco")) {
  db <- tryCatch(tools::Rd_db("mieco"), error = function (e) list())
  if (length(db) > 0) return (db)
  for (d in c(path, dirname(path)))
    if (nzchar(d) && dir.exists(file.path(d, "man")))
      return (tryCatch(tools::Rd_db(dir = d), error = function (e) list()))
  list()
}


#' The title and the first sentence of the description of a mieco function's
#' help page. A function without one, or help that cannot be read, is no
#' error: the function's name is its title.
#' @noRd
fn_help <- function (fn) {
  db <- schema_once("mieco_rd", mieco_rd_db())
  text <- function (rd, tag) {
    hit <- Filter(function (x) identical(attr(x, "Rd_tag"), tag), rd)
    if (length(hit) == 0) return ("")
    trimws(gsub("[[:space:]]+", " ", paste(unlist(hit[[1]]), collapse = "")))
  }
  for (rd in db) {
    aliases <- vapply(Filter(function (x) identical(attr(x, "Rd_tag"), "\\alias"), rd), function (x) paste(unlist(x), collapse = ""), "")
    if (!fn %in% trimws(aliases)) next
    desc  <- text(rd, "\\description")
    title <- text(rd, "\\title")
    first <- if (nzchar(desc)) split_sentences(desc)[1] else ""
    return (list(title = if (nzchar(title)) title else fn, use_when = if (is.na(first)) "" else first))
  }
  list(title = fn, use_when = "")
}


#' The step's functions as choices, with the columns of a registry row: its
#' name (the title of its help page), `use_when` (the first sentence of the
#' help page's description), the values it reads (`input`, from mieco's
#' `count_values`) and a `tier`.
#' @noRd
fn_choices <- function (step) {
  lapply(step[['fn']], function (fn) {
    help  <- fn_help(fn)
    e     <- mieco_entry(fn)
    input <- as.character(e[['count_values']] %||% e[['input']] %||% NA)[[1]]
    list(
      id = fn, name = help[['title']], input = if (input %in% c("counts", "proportions", "abundances")) input,
      tier = "standard", use_when = help[['use_when']], fn = fn, wrapper = fn )
  })
}


#' atima's selector of a step's function, as a control.
#' @noRd
fn_selector_param <- function (step) {
  list(name = fn_selector, label = param_label(fn_selector), type = "choice",
       desc = "Which of mieco's functions computes the result.", required = TRUE, max_n = 1L,
       default = step[['defaults']][[fn_selector]] %||% step[['fn']][[1]])
}


#' The arguments of a function that a page offers: all but the ones only an
#' R caller can give, the `...`, those no page offers (`page_hidden`,
#' `control_hidden`, the function's `control_fn_hidden`) and those hidden
#' by the page.
#' @param fn  The function (or plot function) whose arguments they are, for
#'            its own labels and hidden arguments (`R/controls.R`).
#' @return A list of mieco's argument descriptions, named by argument, each
#'         with a `label`.
#' @noRd
offered_params <- function (params, hide = character(0), fn = NULL) {
  hidden <- c(page_hidden, control_hidden, if (!is.null(fn)) control_fn_hidden[[fn]], hide)
  params <- Filter(x = params, function (p) {
    !isTRUE(p[['r_only']]) && !identical(p[['type']], "dots") && !(p[['name']] %in% hidden) })
  names(params) <- vapply(params, function (p) p[['name']], character(1))
  lapply(params, function (p) c(list(name = p[['name']], label = param_label(p[['name']], fn)), p[setdiff(names(p), "name")]))
}


#' Does a wrapper pass its `...` on to the method its selector chose? Then
#' the method's own arguments are controls of the step.
#' @noRd
passes_dots <- function (fn) {
  sel <- selector_of(fn)
  any(vapply(mieco_entry(fn)[['params']], function (p) identical(p[['type']], "dots") && identical(p[['to']], sel), logical(1)))
}


#______________________________________________________________________________
#' What a project's data say about the choices a page offers.
#'
#' @param summary  The project's summary.
#' @param state    The project's state in force.
#' @return `list(data_type, tree, as_is)`.
#' @noRd
choice_context <- function (summary, state) {
  list(
    data_type = state[['data_type']],
    tree      = isTRUE(as.logical(summary[['tree']])),
    as_is     = !identical(state[['preparation']][['depth']][['route']], "rarefy") )
}


#' The same, for one page: with the page's own preparation; and a page that
#' uses the counts before rarefying because its methods model sequencing
#' depth themselves (`prep_instead(depth = "as_is")`) does not warn that
#' they are not rarefied.
#' @param override  The user's preparation for this page alone, if any.
#' @noRd
page_choice_context <- function (def, summary, state, override = NULL) {
  prep <- if (is.null(override)) page_preparation(def, state) else state[['preparation']]
  ctx  <- choice_context(summary, utils::modifyList(state, list(preparation = prep), keep.null = TRUE))
  if (!is.null(def[['prep']][['depth']])) ctx[['as_is']] <- FALSE
  ctx
}


#' Why the project cannot use a registry row (a metric, method or test), or
#' `NULL` if it can. Such a choice is shown, disabled, with the reason.
#' @noRd
choice_disabled <- function (choice, ctx) {

  if (identical(choice[['input']], "counts") && !identical(ctx[['data_type']], "counts"))
    return (sprintf("Needs whole-number counts; this project holds %s.", data_type_words[[ctx[['data_type']]]]))

  if ((isTRUE(choice[['tree']]) || isTRUE(choice[['phylo']])) && !isTRUE(ctx[['tree']]))
    return ("Needs a phylogenetic tree, which this project does not have.")

  # What the step's own function cannot do with a method (`step(unavailable)`).
  if (is.function(ctx[['unavailable']])) return (ctx[['unavailable']](choice))

  NULL
}


#' Is a registry row's result sensitive to how deeply each sample was
#' sequenced? It is when it counts features present (an unweighted
#' metric) or reads the values as they are (input `counts` or
#' `abundances`), rather than as proportions.
#' @noRd
depth_sensitive <- function (choice) {
  isFALSE(choice[['weighted']]) || choice[['input']] %in% c("counts", "abundances")
}


#' What a project's data make doubtful about a registry row, or `NULL`.
#' Such a choice is offered with the warning (REVAMP.md: depth-sensitive
#' metrics without rarefying warn; they are not disabled).
#' @noRd
choice_warning <- function (choice, ctx) {

  if (identical(ctx[['data_type']], "counts") && isTRUE(ctx[['as_is']]) && depth_sensitive(choice))
    return ("Sensitive to sequencing depth, and the counts are not rarefied: samples sequenced more deeply can look different for that reason alone.")

  if (identical(ctx[['data_type']], "abundances") && identical(choice[['input']], "abundances"))
    return ("Reads the values as they are, so the result depends on their scale, which for these abundances is not a count of reads.")

  NULL
}


#' A registry row as the browser gets it: its columns, the wrapper that
#' runs it, and why it is disabled or doubtful.
#' @noRd
annotate_choice <- function (choice, wrapper, ctx) {
  c(
    choice,
    list(wrapper = wrapper),
    if (!is.null(why <- choice_disabled(choice, ctx))) list(disabled = why),
    if (!is.null(why <- choice_warning(choice, ctx)))  list(warn = why) )
}


#______________________________________________________________________________
#' The defaults a page takes from the project's roles, by argument.
#' @param wired  The page's `wired`.
#' @param state  The project's state in force.
#' @return A named list; roles that are not set are left out.
#' @noRd
wired_defaults <- function (wired, state) {
  out <- list()
  for (name in names(wired))
    if (!is.null(value <- role_value(wired[[name]], state))) out[[name]] <- value
  out
}


#' The column(s) a `role()` stands for in a project, or `NULL` if one of its
#' roles is not set: the role's column (the first of several, or all of
#' them with `all`), of the class asked for (no other column: atima does not
#' guess one); for several roles, each one's; for a role with `made`,
#' the column atima makes from it (`role_columns()`).
#' @noRd
role_value <- function (r, state) {
  if (!is.null(r[['made']]))
    return (if (length(state[['roles']][[r[['role']]]]) > 0) role_column_name(r[['role']]))
  out <- character(0)
  for (name in r[['role']]) {
    value <- state[['roles']][[name]]
    if (is.list(value)) value <- value[['column']]
    value <- as.character(unlist(value))
    if (!is.null(r[['class']])) {
      of    <- names(Filter(function (k) identical(as.character(k), r[['class']]), state[['columns']] %||% list()))
      value <- intersect(value, of)
    }
    if (length(value) == 0) return (NULL)
    out <- c(out, if (isTRUE(r[['all']])) value else value[[1]])
  }
  out
}


#' The columns a page makes from the project's roles (`role(made = )`), by
#' name: each from a role's column and the values the role holds. The
#' worker adds them to the metadata (`add_role_columns()`), the checks know
#' them (`check_data()`), and the R code says how.
#' @return A named list of `list(column, levels, made)`.
#' @noRd
role_columns <- function (def, state) {
  roles <- def[['wired']]
  for (step in def[['chain']]) roles <- c(roles, unname(step[['fixed']]))
  for (own in def[['plot_defaults']]) roles <- c(roles, unname(own))
  out <- list()
  for (r in roles) {
    if (!inherits(r, "page_role") || is.null(r[['made']])) next
    value <- state[['roles']][[r[['role']]]]
    if (length(value) == 0) next
    out[[role_column_name(r[['role']])]] <- list(column = value[['column']], levels = as.character(unlist(value[['levels']])), made = r[['made']])
  }
  out
}


#' The candidates for a step's method: the registry rows of each of its
#' functions, or the functions themselves (`fn_choices()`), each with the
#' wrapper that runs it, those the step offers (`only`), mieco's
#' recommended ones first (`tier`), in mieco's order within a tier.
#' @noRd
step_choices <- function (step) {
  choices <- if (fn_selected(step)) fn_choices(step) else unlist(recursive = FALSE, lapply(step[['fn']], function (fn) {
    sel <- selector_of(fn)
    if (is.null(sel)) return (list())
    p <- Filter(function (p) identical(p[['name']], sel), mieco_entry(fn)[['params']])[[1]]
    lapply(p[['choices']], function (ch) c(ch, list(wrapper = fn)))
  }))
  if (!is.null(step[['only']]))
    choices <- Filter(function (ch) ch[['id']] %in% step[['only']], choices)
  tier <- vapply(choices, function (ch) ch[['tier']] %||% "standard", character(1))
  choices[order(match(tier, choice_tiers, nomatch = length(choice_tiers)))]
}

# mieco's tiers of methods, in the order a control lists them. Each choice's
# `use_when` is its help.
choice_tiers <- c("recommended", "standard", "specialist")


#' A step's default method, or, when the project's data rule it out, the
#' first of the step's choices they allow (mieco's recommended ones come
#' first): a default the user cannot run is no default.
#' @noRd
usable_default <- function (step, value, ctx) {
  method <- step_method(step, value)
  if (is.null(method[['choice']]) || is.null(choice_disabled(method[['choice']], ctx))) return (value)
  for (ch in step_choices(step))
    if (is.null(choice_disabled(ch, ctx))) return (ch[['id']])
  value
}


#' Which of a step's functions runs a method, given the method's id, name or
#' unambiguous prefix (as mieco matches them).
#' @return `list(fn, id)`, or `NULL` if no function of the step has it.
#' @noRd
step_method <- function (step, value) {

  choices <- step_choices(step)
  if (length(choices) == 0) return (list(fn = step[['fn']][[1]], id = NULL))
  if (!is_scalar_character(value) || is.na(value)) return (NULL)

  v   <- tolower(value)
  ids <- vapply(choices, function (ch) ch[['id']], character(1))
  hit <- which(tolower(ids) == v)
  if (length(hit) == 0) hit <- which(vapply(choices, function (ch) tolower(ch[['name']] %||% "") == v, logical(1)))
  if (length(hit) == 0) hit <- which(startsWith(tolower(ids), v))
  if (length(hit) != 1) return (NULL)

  list(fn = choices[[hit]][['wrapper']], id = ids[[hit]], choice = choices[[hit]])
}


#______________________________________________________________________________
#' One step's controls, for the browser.
#'
#' @param name   The step's name in the chain.
#' @param step   The step (`step()`).
#' @param ctx    From `choice_context()`.
#' @param wired  The page's defaults from roles (`wired_defaults()`).
#' @return `list(name, fns, optional, on, inputs, selector, params,
#'         methods, design, covariates, requires, title)`. `params` are the controls
#'         of the step's function (the first, when several wrappers share
#'         them; with atima's choice of function, the selector and the
#'         controls all the functions share); the selector's `choices` are
#'         the registry rows of all of them, or the functions, annotated
#'         (`annotate_choice()`); `methods` holds, for a wrapper that passes
#'         its `...` on, each method's own controls (those the wrapper does
#'         not have), and with atima's choice of function each function's
#'         own, by the method's id; `design` names the controls that only
#'         apply to a method with a model of the samples (`design` other
#'         than `"none"`), and `covariates` those a method that compares
#'         one grouping does not use; `requires`, by method id, the
#'         controls that method cannot do without (`NULL` if none);
#'         `title`, what the step is called.
#'         Arguments the step fixes are not offered.
#' @noRd
step_schema <- function (name, step, ctx, wired) {

  sel  <- step_selector(step)
  fns  <- fn_selected(step)
  dots <- any(vapply(step[['fn']], passes_dots, logical(1)))
  ctx[['unavailable']] <- step[['unavailable']]

  # The step's own controls: its function's (the first's, when several
  # wrappers share them); with atima's choice of function, the selector and
  # the controls that all the functions share, described alike.
  params <- if (fns) c(stats::setNames(list(fn_selector_param(step)), sel), shared_params(step))
            else step_params(step, step[['fn']][[1]])
  params <- with_defaults(params, step, wired)

  methods <- NULL

  if (!is.null(sel)) {

    choices <- step_choices(step)
    params[[sel]][['choices']] <- lapply(choices, function (ch) annotate_choice(ch[setdiff(names(ch), "wrapper")], ch[['wrapper']], ctx))
    params[[sel]][['default']] <- usable_default(step, params[[sel]][['default']], ctx)

    # Each method's own controls: those of the function a wrapper passes its
    # `...` on to, or, with atima's choice of function, those of each
    # function that the others do not share.
    if (fns || dots) {
      methods <- list()
      for (ch in choices) {
        if (!fns && (!passes_dots(ch[['wrapper']]) || is.na(ch[['fn']] %||% NA))) next
        own <- present_params(with_defaults(step_params(step, ch[['fn']], exclude = names(params)), step, wired), method = !fns)
        if (!fns && varies_dots(ch[['wrapper']])) own <- vary_settings(own, ch)
        methods[[ch[['id']]]] <- unname(own)
      }
    }
  }
  params <- present_params(params, sel)

  # The controls each method cannot do without: a method that compares
  # groups needs the groups, and a method's own required arguments. The
  # browser asks for a value there rather than offering none.
  requires <- NULL
  if (!is.null(sel)) {
    names_shown <- c(names(params), unlist(lapply(methods, function (m) vapply(m, `[[`, "", "name"))))
    for (ch in step_choices(step)) {
      own_fn <- ch[['fn']] %||% NA
      req    <- c(
        if (identical(ch[['design']], "groups")) "groups",
        if (!is.na(own_fn)) vapply(Filter(function (p) isTRUE(p[['required']]) && !isTRUE(p[['r_only']]) && is.null(p[['default']]),
                                          mieco_entry(own_fn)[['params']]), `[[`, "", "name") )
      req <- intersect(req, names_shown)
      if (length(req) > 0) requires[[ch[['id']]]] <- as.list(unique(req))
    }
  }

  out <- list(
    name       = name,
    fns        = as.list(step[['fn']]),
    optional   = step[['optional']],
    on         = step[['on']],
    inputs     = step[['inputs']],
    selector   = sel,
    params     = unname(params),
    methods    = methods,
    design     = as.list(if (dots) intersect(design_params, names(params))),
    covariates = as.list(intersect(c("given", "formula"), names(params))) )
  out[['requires']] <- requires
  out[['title']]    <- step[['title']]
  out
}


#' Does a wrapper vary its method's settings? `da_sensitivity()`'s `...`
#' (mieco's `vary`) takes the settings of its `test` with several values.
#' @noRd
varies_dots <- function (fn) {
  is_scalar_character(fn) && !is.na(fn) &&
    any(vapply(mieco_entry(fn)[['params']], function (p) identical(p[['type']], "dots") && isTRUE(p[['vary']]), logical(1)))
}


#' The settings a wrapper varies of one of its methods (`varies_dots()`):
#' those of the method's choice (its `settings` in mieco's registry). Each
#' takes several values, which vary it, or one, the base run's
#' (`mieco_check()` allows as much), and is on show, being what the page is
#' about. With none given several values, mieco varies the method's default
#' settings (`default_settings`), which their help says. A setting's
#' condition on another setting (`pseudocount` only without `zeros`) is
#' dropped: the two are varied in runs of their own.
#' @param params  The method's controls (`present_params()`).
#' @param choice  The method's row of the registry.
#' @noRd
vary_settings <- function (params, choice) {
  listed <- function (x) if (is.null(x) || is.na(x)) character(0) else trimws(strsplit(x, ",", fixed = TRUE)[[1]])
  sets   <- listed(choice[['settings']])
  dflt   <- listed(choice[['default_settings']])
  for (name in intersect(names(params), sets)) {
    p <- params[[name]]
    p[['max_n']] <- NULL
    p[['vary']]  <- TRUE
    p[['tier']]  <- "main"
    p[['order']] <- 50L
    p[['when']]  <- Filter(function (c) !any(when_params(list(c)) %in% sets), p[['when']] %||% list())
    if (length(p[['when']]) == 0) p[['when']] <- NULL
    p[['tip']]   <- trimws(paste(p[['tip']], if (name %in% dflt)
      "Several values vary it. With no setting given several values, this one is varied over its usual values."
      else "Several values vary it."))
    params[[name]] <- p
  }
  params
}


#' The controls of one function of a step: the arguments it offers, with
#' the labels the step gives them, mieco's rules as conditions (`when`) and
#' where their default comes from another step's result.
#' @param exclude  Arguments shown elsewhere (the wrapper's own).
#' @noRd
step_params <- function (step, fn, exclude = character(0)) {
  params <- offered_params(mieco_entry(fn)[['params']], c(step[['hide']], names(step[['fixed']]), exclude), fn)
  params <- relabel_params(params, step[['labels']])
  params <- rules_as_when(mieco_entry(fn)[['rules']], params)
  derived_params(step, params)
}


#' The controls the functions of a step that atima chooses among share: the
#' arguments every one of them describes alike (`log_ratio()` and
#' `balance()` share their features, not their pseudocount).
#' @noRd
shared_params <- function (step) {
  each <- lapply(step[['fn']], function (fn) step_params(step, fn))
  same <- Filter(function (arg) all(vapply(each[-1], function (p) identical(p[[arg]], each[[1]][[arg]]), logical(1))), names(each[[1]]))
  each[[1]][same]
}


#' Controls with their defaults: atima's for the step, then those from the
#' roles; and the note on a model's control when the page builds a model
#' from the roles for some methods (`design_note()`).
#' @noRd
with_defaults <- function (params, step, wired) {
  for (arg in intersect(names(params), names(step[['defaults']])))
    params[[arg]][['default']] <- step[['defaults']][[arg]]
  for (arg in intersect(names(params), names(wired))) {
    params[[arg]][['default']] <- wired[[arg]]
    params[[arg]][['wired']]   <- TRUE
  }
  if (!is.null(params[['formula']])) params[['formula']][['wired_note']] <- design_note(wired)
  params
}


#' mieco's rules that forbid an argument when another has some value, as
#' the conditions under which the argument has an effect (its `when`),
#' which is what the browser reads (`holds()` in `js/schema.js`). Only a
#' rule of one condition can be turned around, and only a condition the
#' browser can read on a control of the same function: `is` becomes `not`
#' and back (`is` of one logical value, the other), `not_null` becomes
#' `is_null` and back.
#' @param rules  mieco's rules: a function's (`mieco_entry(fn)$rules`), or a
#'               kind of result's plot arguments' (`kinds[[k]]$rules`).
#' @noRd
rules_as_when <- function (rules, params) {
  for (rule in rules) {
    if (is.null(rule[['forbids']]) || length(rule[['when']]) != 1) next
    cond <- rule[['when']][[1]]
    if (is.null(params[[cond[['param']]]])) next
    when <- if (is.logical(cond[['is']]) && length(cond[['is']]) == 1 && !is.na(cond[['is']]))
                                                list(param = cond[['param']], is = !cond[['is']])
      else if (!is.null(cond[['is']]))       list(param = cond[['param']], not = cond[['is']])
      else if (!is.null(cond[['not']]))       list(param = cond[['param']], is = cond[['not']])
      else if (isTRUE(cond[['not_null']]))    list(param = cond[['param']], is_null = TRUE)
      else if (isTRUE(cond[['is_null']]))     list(param = cond[['param']], not_null = TRUE)
    if (is.null(when)) next
    for (arg in intersect(as.character(rule[['forbids']]), names(params)))
      params[[arg]][['when']] <- c(params[[arg]][['when']], list(when))
  }
  # A rule that, when an argument is given, requires others to have some
  # values says when that argument has an effect as it stands.
  for (rule in rules) {
    req <- requires_when_given(rule)
    if (is.null(req) || is.null(params[[req$arg]])) next
    for (cond in req$conds)
      if (!is.null(params[[cond[['param']]]]) && any(c("is", "not", "not_null", "is_null", "min", "max") %in% names(cond)))
        params[[req$arg]][['when']] <- c(params[[req$arg]][['when']], list(cond))
  }
  params
}


#' A rule of mieco's that, when one argument is given, requires others to
#' have some values (an argument of one method only with that method's
#' choice): the argument, and the conditions. `NULL` for
#' a rule of another shape, as one that requires another argument to be
#' given (`term` needs `formula`), which is a need, not a condition.
#' @noRd
requires_when_given <- function (rule) {
  when <- rule[['when']]
  req  <- rule[['requires']]
  if (!is.null(rule[['forbids']]) || length(when) != 1 || !isTRUE(when[[1]][['not_null']]) ||
      length(req) == 0 || !all(vapply(req, function (q) is.list(q) && !is.null(q[['param']]), logical(1))))
    return (NULL)
  list(arg = when[[1]][['param']], conds = req)
}


#' Does a wrapper return the result of the method it chose? mieco describes
#' such a wrapper's result by one of its methods' (`alpha_test()` returns
#' `kind` "alpha_kruskal", `dist_test()` "permanova", `da_test()` "da_lm"),
#' and each method's description says what its result can draw. A wrapper
#' that makes a result of its own (`batch_correct()`, `rarefaction_curve()`,
#' `dist_ord()`, `da_sensitivity()`) has a kind of its own, and its methods'
#' descriptions say nothing of its result.
#' @noRd
returns_method <- function (fn) {
  sel <- selector_of(fn)
  if (is.null(sel)) return (FALSE)
  p   <- Filter(function (p) identical(p[['name']], sel), mieco_entry(fn)[['params']])[[1]]
  fns <- unlist(lapply(p[['choices']], function (ch) ch[['fn']]))
  isTRUE(as.character(unlist(mieco_entry(fn)[['returns']][['kind']]))[1] %in% fns)
}


#' Does mieco describe what a function returns?
#' @noRd
has_returns <- function (fn) {
  is_scalar_character(fn) && !is.na(fn) && fn %in% getNamespaceExports("mieco") &&
    !is.null(tryCatch(mieco_entry(fn)[['returns']], error = function (e) NULL))
}


#' What a step's results can be, for their plots: for each of its
#' functions, its own `returns`; for a wrapper that returns its method's
#' result, the `returns` of each method's function (the default method's
#' first), and its own for the methods mieco does not describe; for
#' atima's choice of function, each function's. Each carries `methods`, the
#' ids of the step's methods whose result it describes (`NULL` for a step
#' without a selector).
#' @return A list of mieco `returns` descriptions.
#' @noRd
step_returns <- function (step) {

  choices <- step_choices(step)
  sel     <- step_selector(step)
  ids     <- function (chs) vapply(chs, function (ch) ch[['id']], character(1))
  first   <- if (!is.null(sel)) step_method(step, step[['defaults']][[sel]] %||% NA_character_)
  out     <- list()

  for (fn in step[['fn']]) {
    mine <- Filter(function (ch) identical(ch[['wrapper']], fn), choices)
    if (!is.null(sel) && length(mine) == 0) next
    if (fn_selected(step) || !returns_method(fn)) {
      out <- c(out, list(c(mieco_entry(fn)[['returns']], list(methods = if (!is.null(sel)) ids(mine)))))
      next
    }
    fns <- unique(unlist(lapply(Filter(function (ch) has_returns(ch[['fn']]), mine), function (ch) ch[['fn']])))
    if (isTRUE(first[['choice']][['fn']] %in% fns)) fns <- unique(c(first[['choice']][['fn']], fns))
    for (f in fns)
      out <- c(out, list(c(mieco_entry(f)[['returns']], list(methods = ids(Filter(function (ch) identical(ch[['fn']], f), mine))))))
    rest <- Filter(function (ch) !has_returns(ch[['fn']]), mine)
    if (length(rest) > 0) out <- c(out, list(c(mieco_entry(fn)[['returns']], list(methods = ids(rest)))))
  }

  out
}


#' What one checked step's result can be: the `returns` of the method that
#' ran, for a wrapper that returns its method's result and atima's choice
#' of function, else of the step's function.
#' @param s  The checked step, `list(fn, own, args)`.
#' @noRd
checked_returns <- function (step, s) {
  own <- s[['own']]
  if (!fn_selected(step) && returns_method(s[['fn']]) && has_returns(own)) return (mieco_entry(own)[['returns']])
  mieco_entry(s[['fn']])[['returns']]
}


#' Arguments' descriptions with the labels a step gives some of them.
#' @noRd
relabel_params <- function (params, labels) {
  for (arg in intersect(names(params), names(labels))) params[[arg]][['label']] <- labels[[arg]]
  params
}


#' The ways a page's results can be drawn, and the controls of each.
#'
#' A result's plots are its own (`attr(x, ".mieco")$plots`), which only the
#' worker sees; here are all the plots each drawn step's results can have
#' (`step_returns()`), so that the browser has the controls of whichever
#' the result has. A plot that only some of the step's methods' results
#' have says which (`methods`), and so does an argument that the plot of
#' only some of them takes; where the methods' results of one type of plot
#' take different arguments, the plot has all of them. A drawing step
#' (`draws_itself()`) has one plot, its own call, whose controls are the
#' step's.
#'
#' @param def    The page's definition.
#' @param wired  The page's defaults from roles.
#' @return A list of `list(step, type, fn, kind, params, methods)`, by drawn
#'         step, each step's default plot first.
#' @noRd
plot_schemas <- function (def, wired) {

  plots  <- list()
  every  <- list()   # by step: the ids of its methods
  offers <- list()   # by plot: the methods whose result has it
  takers <- list()   # by plot and argument: the methods whose result's plot takes it

  for (step in def[['draw']]) {

    s <- def[['chain']][[step]]
    if (draws_itself(s[['fn']])) {
      plots[[length(plots) + 1]] <- list(step = step, type = sub("^plot_", "", s[['fn']][[1]]), fn = s[['fn']][[1]], kind = NULL, params = list())
      next
    }
    every[[step]] <- vapply(step_choices(s), function (ch) ch[['id']], character(1))

    for (returns in step_returns(s)) for (type in unlist(returns[['plots']])) {
      plot_fn <- paste0("plot_", type)
      kinds   <- mieco_entry(plot_fn)[['kinds']]
      kind    <- intersect(unlist(returns[['kind']]), names(kinds))
      if (length(kind) == 0) next
      params <- offered_params(kinds[[kind[[1]]]][['args']], fn = plot_fn)
      params <- rules_as_when(c(mieco_entry(plot_fn)[['rules']], kinds[[kind[[1]]]][['rules']]), params)
      own    <- def[['plot_defaults']][[step]]
      for (arg in intersect(names(params), names(own))) params[[arg]][['default']] <- own[[arg]]
      for (arg in intersect(names(params), names(wired))) {
        params[[arg]][['default']] <- wired[[arg]]
        params[[arg]][['wired']]   <- TRUE
      }
      params <- present_params(params)
      key <- paste(step, type)
      offers[[key]] <- c(offers[[key]], returns[['methods']])
      for (arg in names(params)) takers[[key]][[arg]] <- c(takers[[key]][[arg]], returns[['methods']])
      have <- vapply(plots, function (p) paste(p[['step']], p[['type']]), character(1))
      if (key %in% have) {
        i     <- match(key, have)
        known <- vapply(plots[[i]][['params']], function (p) p[['name']], character(1))
        plots[[i]][['params']] <- c(plots[[i]][['params']], unname(params[setdiff(names(params), known)]))
        next
      }
      plots[[length(plots) + 1]] <- list(step = step, type = type, fn = plot_fn, kind = kind[[1]], params = unname(params))
    }
  }

  for (i in seq_along(plots)) {
    key  <- paste(plots[[i]][['step']], plots[[i]][['type']])
    have <- unique(offers[[key]])
    if (length(have) == 0) next
    if (!setequal(have, every[[plots[[i]][['step']]]])) plots[[i]][['methods']] <- as.list(have)
    for (j in seq_along(plots[[i]][['params']])) {
      name <- plots[[i]][['params']][[j]][['name']]
      some <- unique(takers[[key]][[name]])
      # Only the results of some methods use it, whatever mieco's
      # description of their kind says (`control_plot_methods`).
      only <- control_plot_methods[[plots[[i]][['kind']] %||% ""]][[name]]
      if (!is.null(only)) some <- intersect(some, only)
      if (!setequal(some, have)) plots[[i]][['params']][[j]][['methods']] <- as.list(some)
    }
  }

  plots
}


#______________________________________________________________________________
#' A page's controls for one project: what the browser builds the page from.
#'
#' @param id       The page's id.
#' @param summary  The project's summary.
#' @param state    The project's state in force (`state_effective()`).
#' @return A list for `toJSON(auto_unbox = TRUE)`.
#' @noRd
page_schema <- function (id, summary, state) {

  def   <- page_def(id)
  unmet <- page_unmet(def, state, isTRUE(as.logical(summary[['tree']])))

  base <- list(
    id     = id,
    label  = def[['label']],
    title  = def[['title']] %||% def[['label']],
    area   = def[['area']],
    aspect = def[['aspect']],
    unmet  = unmet )

  if (is.null(def[['chain']])) return (base)

  ctx   <- page_choice_context(def, summary, state)
  wired <- wired_defaults(def[['wired']], state)

  c(base, list(
    result      = def[['result']],
    draw        = as.list(def[['draw']]),
    prep        = def[['prep']],
    preparation = page_preparation_text(def, state),
    preparation_short = page_preparation_short(def, state),
    steps       =unname(lapply(names(def[['chain']]), function (name) c(
      step_schema(name, def[['chain']][[name]], ctx, wired),
      list(unmet = step_unmet(def[['chain']][[name]], state, ctx[['tree']])) ))),
    plots       = plot_schemas(def, wired),
    role_args   = role_args(def[['wired']]) ))
}


#' The arguments whose default is a role's column, whether that role is set
#' or not, by argument: the role, and whether the argument takes all of the
#' role's columns (`all`) and of which class. The browser offers to make a
#' column the user chooses for such an argument the role's (`js/roles.js`).
#' Only a role of one column, or of several, is offered so: not one made into
#' a column of its own (`made`), nor several roles at once (coordinates).
#' @noRd
role_args <- function (wired) {
  out <- list()
  for (arg in names(wired)) {
    r <- wired[[arg]]
    if (!inherits(r, "page_role") || length(r[['role']]) != 1 || !is.null(r[['made']])) next
    if (r[['role']] %in% state_roles_levels) next
    out[[arg]] <- c(list(role = r[['role']], all = isTRUE(r[['all']])), if (!is.null(r[['class']])) list(class = r[['class']]))
  }
  if (length(out) == 0) structure(list(), names = character(0)) else out
}


#' The preparation line of a page: the shared preparation, or what the page
#' uses instead and why, or the user's override for the page.
#' @param override  A preparation the user chose for this page alone.
#' @noRd
page_preparation_text <- function (def, state, override = NULL) {

  prep <- page_preparation(def, state, override)
  text <- preparation_text(utils::modifyList(state, list(preparation = prep), keep.null = TRUE))

  if (!is.null(override)) return (paste0(text, " (for this page only)"))
  if (!is.null(def[['prep']])) return (paste0(text, ". ", def[['prep']][['why']]))
  text
}


#' The same in a few words (`preparation_short()`), with the number of
#' samples it keeps once a run has said (`n`).
#' @noRd
page_preparation_short <- function (def, state, override = NULL, n = NULL) {
  preparation_short(page_preparation(def, state, override), state, n)
}


#' The preparation a page uses: the shared one, with the page's own
#' replacements (`prep_instead()`), or with the parts of it the user chose
#' for this page alone.
#' @noRd
page_preparation <- function (def, state, override = NULL) {
  prep <- state[['preparation']]
  if (!is.null(def[['prep']][['controls']])) prep[['controls']] <- def[['prep']][['controls']]
  if (is.null(override)) {
    if (!is.null(def[['prep']][['depth']])) prep[['depth']] <- def[['prep']][['depth']]
    return (prep)
  }
  for (key in names(override)) prep[key] <- list(override[[key]])
  prep
}


#______________________________________________________________________________
#' What `mieco_check()` needs to know about a project: its columns (with
#' the classes the user confirmed, and without those to ignore; a
#' categorical column's levels among the samples the preparation keeps, so
#' that mieco's rules on a number of levels, such as a ternary plot's three
#' groups, count those), its features at the preparation's rank, the ranks
#' of its taxonomy that can group those features (`taxonomy_ranks()`), and
#' its number of samples.
#' @param made  The columns a page makes from the roles (`role_columns()`):
#'              a flag is a column of `FALSE` and `TRUE`.
#' @noRd
check_data <- function (summary, state, made = list()) {

  fields  <- summary_fields(summary)
  classes <- state[['columns']] %||% list()
  # Named even when empty: a project with no metadata, or none that is
  # not ignored, has no columns, which mieco_check() reads from `{}`.
  columns <- structure(list(), names = character(0))

  for (name in setdiff(names(fields), ".sample")) {
    f     <- fields[[name]]
    class <- classes[[name]] %||% as.character(f[['class']])
    if (identical(class, "ignore")) next
    columns[[name]] <- c(
      list(class = class),
      if (identical(class, "categorical")) list(levels = kept_levels(name, f, state)) )
  }
  for (name in names(made))
    columns[[name]] <- list(class = "categorical", levels = if (identical(made[[name]][['made']], "flag")) c("FALSE", "TRUE") else made[[name]][['levels']])

  rank <- state[['preparation']][['rank']] %||% ".otu"

  list(
    columns   = columns,
    features  = as.character(unlist(summary[['taxa']][[rank]])),
    ranks     = taxonomy_ranks(summary[['ranks']], rank),
    n_samples = as.integer(summary[['n_samples']] %||% NA) )
}


#' A categorical column's levels among the samples a preparation keeps: of
#' those the preparation keeps by this column, and without the control
#' samples' unless it keeps them. (Other columns' choices of samples are
#' not known without the metadata; the worker's own check covers those.)
#' @param field  The column's field of the summary.
#' @noRd
kept_levels <- function (name, field, state) {
  levels <- as.character(unlist(field[['levels']] %||% list()))
  keep   <- state[['preparation']][['samples']][[name]]
  if (length(keep) > 0) levels <- intersect(levels, as.character(unlist(keep)))
  control <- state[['roles']][['control']]
  if (length(control) > 0 && identical(as.character(control[['column']]), name) && !identical(state[['preparation']][['controls']], "keep"))
    levels <- setdiff(levels, as.character(unlist(control[['levels']])))
  levels
}


#' The ranks of a project's taxonomy that group the features of a rank
#' (`".otu"`, the features as uploaded): those coarser than it, in the
#' taxonomy's order. They are what an argument of mieco's type `"rank"`
#' (`feature_groups` of a composition plot) can be; `coarserRanks()` in
#' `js/schema.js` is the browser's copy.
#' @param ranks  The project's ranks (`summary$ranks`), `.otu` among them.
#' @noRd
taxonomy_ranks <- function (ranks, rank = ".otu") {
  ranks <- setdiff(as.character(unlist(ranks)), ".otu")
  if (is.null(rank) || identical(rank, ".otu")) return (ranks)
  at <- match(rank, ranks)
  if (is.na(at)) character(0) else ranks[seq_len(at - 1L)]
}


#' Each feature's group at a coarser rank of the taxonomy (`taxonomy_ranks()`),
#' for an argument of mieco's type `"rank"`: mieco takes a rank's name only
#' with a phyloseq, rbiom or SummarizedExperiment object, and atima gives
#' the counts as a matrix. Features with no name at that rank, or pooled
#' as unclassified at the preparation's rank, are `feature_unclassified`.
#' @param taxonomy  The project's taxonomy (`.otu` and a column per rank).
#' @param features  The features of the table drawn.
#' @param rank      The rank to group them by.
#' @param from      The rank the features are at (`NULL` for the OTUs).
#' @noRd
rank_groups <- function (taxonomy, features, rank, from = NULL) {
  groups <- as.character(taxonomy[[rank]][match(features, as.character(taxonomy[[from %||% ".otu"]]))])
  groups[is.na(groups) | !nzchar(groups)] <- feature_unclassified
  groups
}


#______________________________________________________________________________
#' Check a page request against the registry, mieco's descriptions and the
#' project, before any worker is used.
#'
#' @param id       The page's id.
#' @param request  `list(steps = list(<step> = <args> | NULL), plot =
#'                 list(step, type, args), preparation)`. A step's args name its
#'                 arguments as mieco does, the method among them; an
#'                 optional step that is `NULL`, `FALSE` or left out is not
#'                 run, unless the page switches it on when it opens (its
#'                 `on`) and the request leaves it out. `plot` and `preparation` may be left out: the
#'                 result's default plot, and the shared preparation.
#' @param summary  The project's summary.
#' @param state    The project's state in force.
#' @return `list(steps, needed, plot, preparation)`: for each step that is
#'         on, `list(fn, args)` with the arguments as mieco reads them
#'         (defaults from the registry and from the roles filled in); the
#'         steps to run, in order; the plot `list(step, type, fn, kind,
#'         args)`;
#'         the user's override of the preparation, or `NULL`; and the
#'         columns made from the roles (`role_columns()`). Or, when the
#'         controls are not yet enough to run the page, `list(needs,
#'         preparation, made)`: what to set, as `need_entry()` has it.
#' @noRd
check_page_request <- function (id, request, summary, state) {

  def <- page_def(id)
  if (is.null(def[['chain']])) stop("names a page that is not built yet")

  if (!is.null(why <- page_unmet(def, state, isTRUE(as.logical(summary[['tree']])))))
    stop("cannot be run for this project. ", why)

  if (is.null(request)) request <- list()
  if (!is.list(request) || is.data.frame(request) || (length(request) > 0 && is.null(names(request))))
    stop("must be a set of named parts")
  unknown <- setdiff(names(request), c("steps", "plot", "preparation"))
  if (length(unknown) > 0) stop("has an unknown part '", log_truncate(unknown[[1]], 40L), "'")

  steps <- request[['steps']] %||% list()
  if (!is.list(steps) || (length(steps) > 0 && is.null(names(steps)))) stop("must name each step's arguments")
  unknown <- setdiff(names(steps), names(def[['chain']]))
  if (length(unknown) > 0) stop("names a step, '", log_truncate(unknown[[1]], 40L), "', that this page does not have")

  preparation <- NULL
  if (!is.null(request[['preparation']]))
    preparation <- check_preparation(request[['preparation']], summary, state[['data_type']])

  prep_state <- utils::modifyList(state, list(preparation = page_preparation(def, state, preparation)), keep.null = TRUE)
  ctx        <- page_choice_context(def, summary, prep_state, preparation)
  wired      <- wired_defaults(def[['wired']], state)
  made       <- role_columns(def, state)
  data       <- check_data(summary, prep_state, made)
  tree       <- isTRUE(as.logical(summary[['tree']]))

  # What the controls still need, by step (`R/needs.R`): a step that needs
  # something is not checked further, nor is the plot.
  needs <- list()

  check_one <- function (name, given) {
    if (!is.null(why <- step_unmet(def[['chain']][[name]], state, tree)))
      stop(call. = FALSE, sprintf("has a step, '%s', that cannot be run for this project. %s", name, why))
    tryCatch(
      expr  = check_step(def[['chain']][[name]], given, wired, data, ctx, state),
      atima_needs = function (e) {
        needs <<- c(needs, lapply(e[['needs']], function (n) need_entry(def, name, n)))
        list(fn = def[['chain']][[name]][['fn']][[1]], needs = TRUE)
      },
      error = function (e) stop(call. = FALSE, sprintf("has a problem in step '%s': %s", name, plain_message(e))) )
  }

  out <- list()

  for (name in names(def[['chain']])) {

    step  <- def[['chain']][[name]]
    given <- steps[[name]]

    if (step[['optional']] && ((is.null(given) && !step[['on']]) || isFALSE(given))) next
    if (is.null(given) || isTRUE(given)) given <- list()
    if (!is.list(given) || (length(given) > 0 && is.null(names(given))))
      stop("must give step '", name, "' its arguments by name")

    out[[name]] <- check_one(name, given)
  }

  fns    <- lapply(out, function (s) s[['fn']])
  needed <- page_needed(def, on = intersect(names(out), names(Filter(function (s) s[['optional']], def[['chain']]))), fns = fns)

  for (name in needed)
    if (is.null(out[[name]])) out[[name]] <- check_one(name, list())

  if (length(needs) > 0)
    return (list(needs = needs_no_metadata(needs, data), preparation = preparation, made = made))

  plot <- tryCatch(
    expr = check_plot(def, out[needed], request[['plot']], wired, data, state),
    atima_needs = function (e) {
      needs <<- lapply(e[['needs']], function (n) need_entry(def, "plot", n))
      NULL
    })
  if (length(needs) > 0)
    return (list(needs = needs_no_metadata(needs, data), preparation = preparation, made = made))

  list(
    steps       = out[needed],
    needed      = needed,
    plot        = plot,
    preparation = preparation,
    made        = made )
}


#' One step's part of `check_page_request()`.
#' @return `list(fn, own, args, derive)`: the function that runs, the
#'         function of the method it runs (`NA` or `NULL` where there is
#'         none), the arguments as mieco reads them, and the arguments whose
#'         default the worker works out from another step's result
#'         (`step(defaults_from)`).
#' @noRd
check_step <- function (step, given, wired, data, ctx, state = list()) {

  fn  <- step[['fn']][[1]]
  sel <- step_selector(step)
  fns <- fn_selected(step)
  ctx[['unavailable']] <- step[['unavailable']]

  # With atima's choice of function, the arguments are the chosen one's.
  if (fns) {
    method <- step_method(step, given[[sel]] %||% usable_default(step, step[['defaults']][[sel]] %||% fn, ctx))
    if (is.null(method)) stop(sprintf("`%s` is not one of the choices this page offers", sel))
    fn <- method[['fn']]
  }

  fixed   <- step[['fixed']]
  params  <- mieco_entry(fn)[['params']]
  offered <- c(names(offered_params(params, c(step[['hide']], names(fixed)))), if (fns) sel)

  # A default from the roles applies to an argument the step hides, too:
  # the user sets it with the roles, not on the page.
  takes <- names(offered_params(params))

  args <- step[['defaults']]
  for (arg in intersect(names(wired), takes)) args[[arg]] <- wired[[arg]]
  wired_here <- intersect(names(wired), takes)
  for (arg in names(given)) {
    args[[arg]] <- given[[arg]]
    wired_here  <- setdiff(wired_here, arg)
  }

  hidden <- intersect(names(given), c(page_hidden, step[['hide']], names(fixed)))
  if (length(hidden) > 0) stop("`", hidden[[1]], "` is not an argument this page offers")

  own    <- NULL
  shown  <- offered
  design <- NULL

  # A selector that also takes `NULL` (mieco's `null`), given as `NULL`:
  # the function chooses for itself (`alpha_power()`'s test, from the
  # groups), so no method of the registry is chosen here.
  if (!is.null(sel) && !fns && sel %in% names(given) && is.null(given[[sel]]) &&
      !is.null(Filter(function (p) identical(p[['name']], sel), params)[1][[1]][['null']]))
    sel <- NULL

  if (!is.null(sel)) {
    if (!sel %in% names(given)) {
      mine <- if (!fns) Filter(function (p) identical(p[['name']], sel), params)
      args[[sel]] <- usable_default(step, args[[sel]] %||% (if (fns) fn) %||% mine[[1]][['default']], ctx)
    }
    method <- step_method(step, args[[sel]] %||% (if (fns) fn))
    if (is.null(method))
      stop(sprintf("`%s` is not one of the choices this page offers", sel))
    fn          <- method[['fn']]
    own         <- method[['choice']][['fn']]
    args[[sel]] <- method[['id']]
    if (!is.null(why <- choice_disabled(method[['choice']], ctx)))
      stop(sprintf("`%s = \"%s\"` cannot be used. %s", sel, method[['id']], why))

    # The method's own arguments, passed on by the wrapper, take their
    # defaults from the roles too.
    shown  <- c(offered, method_own_params(step, method[['choice']], offered))
    design <- method[['choice']][['design']]
    # atima's default for an argument only some methods take (`n_axes`)
    # is for those methods.
    args <- args[setdiff(names(args), setdiff(names(step[['defaults']]), c(shown, names(given))))]
    passed <- setdiff(intersect(names(wired), method_own_params(step, method[['choice']], offered)), names(given))
    for (arg in passed) args[[arg]] <- wired[[arg]]
    wired_here <- c(wired_here, passed)

    # A method with no model of the samples takes no groups; a default
    # from the roles does not apply to it. (Only where the wrapper hands its
    # design to the method: a metric's `design` says nothing of a plot's
    # groups.)
    if (identical(method[['choice']][['design']], "none") && passes_dots(fn))
      args <- args[setdiff(names(args), intersect(wired_here, design_params))]

    # The rest of the design follows the method (`finish_design()`).
    args <- finish_design(args, method[['choice']], wired, wired_here, given,
      c(offered, method_own_params(step, method[['choice']], offered)))

    # atima's own selector of the function is no argument of it.
    if (fns) args[[sel]] <- NULL
  }

  # Values atima always passes; those from the roles are the project's
  # columns. mieco_check() does not take the arguments only an R caller
  # can give, so those are passed as they are.
  for (arg in names(fixed))
    if (inherits(fixed[[arg]], "page_role")) {
      value <- role_value(fixed[[arg]], state)
      if (is.null(value)) stop(sprintf("needs the project's %s", paste(state_role_labels[fixed[[arg]][['role']]], collapse = " and ")))
      fixed[[arg]] <- value
    }
  r_only <- vapply(Filter(function (p) isTRUE(p[['r_only']]), mieco_entry(fn)[['params']]), `[[`, "", "name")
  args   <- c(args[setdiff(names(args), names(fixed))], fixed[setdiff(names(fixed), r_only)])

  # Nor does a default from the roles or atima's apply where the other
  # arguments rule it out (`groups` of `hill_extrapolation()` without
  # `incidence`).
  defaulted <- c(wired_here, setdiff(names(step[['defaults']]), names(given)))
  args <- args[setdiff(names(args), intersect(defaulted, rules_forbid(fn, args, data)))]

  # What only the worker knows is checked with stand-ins, which are then
  # left out: arguments whose default is worked out from another step's
  # result (`step(defaults_from)`), and an input from another step that an
  # R caller is not the only one to give (`volatility()`'s `x`, which may
  # also name a column), as a value per sample.
  derive <- derived_pending(step, given)
  inputs <- setdiff(intersect(names(step[['inputs']]), names(formals(getExportedValue("mieco", fn)))), r_only)
  stand  <- c(
    derived_stand_ins(derive, args, data),
    lapply(stats::setNames(nm = inputs), function (arg) numeric(max(2L, data[['n_samples']], na.rm = TRUE))) )

  # An argument the page shows that mieco requires and that has no value,
  # and a setting mieco refuses, are what the controls still need: not an
  # error (`R/needs.R`).
  missing <- setdiff(missing_required(c(fn, own), args, shown, data), c(names(stand), names(derive)))

  # A method that compares groups takes them as the wrapper's `groups`,
  # whatever the method itself calls them (`mantel()`'s `y`).
  if (identical(design, "groups") && "groups" %in% shown &&
      !has_value(args[['groups']]) && !has_value(args[['formula']]))
    missing <- union("groups", missing)

  if (length(missing) > 0) {
    of_own <- if (!is.null(own) && !is.na(own)) vapply(Filter(function (p) isTRUE(p[['required']]), mieco_entry(own)[['params']]), `[[`, "", "name")
    stop(needs_condition(lapply(missing, function (arg) list(
      param = arg, message = NULL, fns = c(fn, own),
      why   = if (arg %in% of_own || (arg == "groups" && identical(design, "groups"))) need_why(step, own) ))))
  }
  checked <- tryCatch(
    expr = mieco_check(fn, c(args[setdiff(names(args), names(stand))], stand), data = data),
    mieco_input_error = function (e) {
      # An argument the page does not show is a malformed request, not a
      # setting to change.
      if (is_scalar_character(e[['arg']]) && !e[['arg']] %in% c(shown, names(fixed))) stop(e)
      stop(needs_condition(list(need_from_input_error(e, shown))))
    })
  checked <- checked[setdiff(names(checked), names(stand))]

  list(fn = fn, own = own, args = c(checked, fixed[intersect(names(fixed), r_only)]), derive = derive)
}


#' The arguments that mieco's rules between arguments forbid, given some
#' arguments (and the defaults of the others): those a rule forbids, and
#' those a rule allows only where others have some values that they do not
#' have (`requires_when_given()`).
#' @noRd
rules_forbid <- function (fn, args, data = list()) {
  entry <- mieco_entry(fn)
  out   <- character(0)
  value <- function (name) arg_value(entry, args, name)
  holds <- function (cond) cond_holds(cond, value(cond[['param']]), data, value)
  for (rule in entry[['rules']]) {
    if (!is.null(rule[['forbids']]) && length(rule[['when']]) > 0 &&
        all(vapply(rule[['when']], holds, logical(1))))
      out <- c(out, as.character(rule[['forbids']][vapply(rule[['forbids']], is.character, logical(1))]))
    req <- requires_when_given(rule)
    if (!is.null(req) && !all(vapply(req$conds, holds, logical(1))))
      out <- c(out, req$arg)
  }
  unique(out)
}


#' An argument's value: the one given, else mieco's default.
#' @param entry  mieco's description of the function.
#' @noRd
arg_value <- function (entry, args, name) {
  if (name %in% names(args)) return (args[[name]])
  for (p in entry[['params']]) if (identical(p[['name']], name)) return (p[['default']])
  NULL
}


#' Does a condition of one of mieco's rules hold for a value? `is` (it is
#' one of these), `not` (none of these), `not_null`, `is_null`, `n_levels`
#' (a column, or values, with exactly that many levels), `max_levels`
#' (numbers, or at most that many levels), or `min` and `max`. A column's
#' levels are those `check_data()` gives; a column it does not describe as
#' categorical is taken to hold, as `mieco_check()` takes it. A condition
#' `any` holds when any of its conditions does, each of its own argument,
#' so it needs `value`, a function of an argument's name.
#' @noRd
cond_holds <- function (cond, v, data = list(), value = NULL) {
  if (!is.null(cond[['any']]))
    return (!is.null(value) && any(vapply(cond[['any']], function (c) cond_holds(c, value(c[['param']]), data, value), logical(1))))
  one    <- length(v) == 1 && !is.list(v)
  n_lev  <- function () {
    if (is_scalar_character(v)) {
      col <- data[['columns']][[v]]
      return (if (identical(col[['class']], "categorical")) length(col[['levels']]) else NA_integer_)
    }
    length(unique(v[!is.na(v)]))
  }
  within <- function (set) one && any(vapply(as.list(set), function (x) identical(as.character(x), as.character(v)), logical(1)))
  if (isTRUE(cond[['is_null']]))  return (is.null(v))
  if (isTRUE(cond[['not_null']])) return (!is.null(v))
  if (!is.null(cond[['n_levels']]))   return (!is.null(v) && (is.na(n <- n_lev()) || n == cond[['n_levels']]))
  if (!is.null(cond[['max_levels']])) return (is.null(v) || is.numeric(v) || is.na(n <- n_lev()) || n <= cond[['max_levels']])
  if (!is.null(cond[['is']]))  return (within(cond[['is']]))
  if (!is.null(cond[['not']])) return (!within(cond[['not']]))
  if (!is.null(cond[['min']]) || !is.null(cond[['max']])) {
    if (!one || !is.numeric(v)) return (FALSE)
    lo <- cond[['min']]; hi <- cond[['max']]
    return ((is.null(lo) || (if (isTRUE(cond[['exclusive_min']])) v > lo else v >= lo)) &&
            (is.null(hi) || (if (isTRUE(cond[['exclusive_max']])) v < hi else v <= hi)))
  }
  TRUE
}


#' The plot's part of `check_page_request()`.
#'
#' The plot asked for must be one that the step's results can have
#' (`step_returns()`). When the method that runs cannot draw it (the plot
#' of another method's result, asked for while it was shown), it is the
#' first plot of this method's result, and a note says so if the plot was
#' asked for by name; the worker does the same for what only the result
#' itself shows (`result_plot()`).
#'
#' @param steps  The checked steps that run, by name.
#' @param plot   `list(step, type, args)`, any of them left out: the
#'               result's default plot.
#' @return `list(step, type, fn, kind, args, columns, chosen, note)`:
#'         `columns`, by argument, what the worker gives it from the
#'         project: metadata columns (`list(of, frame)`: a data frame of
#'         them, or one column's values), or each feature's group at a rank
#'         of the taxonomy (`list(rank)`); `chosen` says whether the request named the type that is
#'         drawn (else the worker draws the result's own first plot,
#'         `result_plot()`); `note`, why another plot than the one named is
#'         drawn.
#' @noRd
check_plot <- function (def, steps, plot, wired, data, state = list()) {

  if (is.null(plot)) plot <- list()
  if (!is.list(plot) || (length(plot) > 0 && is.null(names(plot)))) stop("must give the plot as a step, a type and its arguments")
  unknown <- setdiff(names(plot), c("step", "type", "args"))
  if (length(unknown) > 0) stop("has an unknown part of the plot, '", log_truncate(unknown[[1]], 40L), "'")

  step <- plot[['step']] %||% def[['result']]
  if (!is_one_of(step, intersect(def[['draw']], names(steps))))
    stop("asks for a plot of a step, '", log_truncate(as.character(step), 40L), "', that is not drawn or does not run")

  # A drawing step's plot is the step's own call, with its arguments.
  if (draws_itself(steps[[step]][['fn']])) {
    type <- sub("^plot_", "", steps[[step]][['fn']])
    if (!is.null(plot[['type']]) && !identical(plot[['type']], type))
      stop("asks for a plot, '", log_truncate(as.character(plot[['type']]), 40L), "', that this result cannot have")
    if (length(plot[['args']]) > 0) stop("gives the plot arguments, which a drawing step takes as its own")
    args <- steps[[step]][['args']]
    return (list(step = step, type = type, fn = steps[[step]][['fn']], kind = NULL, args = args,
                 columns = rank_args(mieco_entry(steps[[step]][['fn']])[['params']], args)))
  }

  returns <- checked_returns(def[['chain']][[step]], steps[[step]])
  types   <- unlist(returns[['plots']])
  type    <- plot[['type']] %||% types[[1]]
  chosen  <- !is.null(plot[['type']])
  note    <- NULL
  given   <- plot[['args']] %||% list()
  if (!is.list(given) || (length(given) > 0 && is.null(names(given)))) stop("must give the plot's arguments by name")

  # A plot that another method's result has, but not this one's: this
  # result's first plot.
  others <- unlist(lapply(step_returns(def[['chain']][[step]]), function (r) unlist(r[['plots']])))
  if (!is_one_of(type, types) && is_one_of(type, others)) {
    note   <- sprintf("This result has no %s plot, so it is drawn as %s.", type, types[[1]])
    type   <- types[[1]]
    given  <- list()
    chosen <- FALSE
  }
  if (!is_one_of(type, types)) stop("asks for a plot, '", log_truncate(as.character(type), 40L), "', that this result cannot have")

  plot_fn <- paste0("plot_", type)
  kinds   <- mieco_entry(plot_fn)[['kinds']]
  kind    <- intersect(unlist(returns[['kind']]), names(kinds))[[1]]
  offered <- names(offered_params(kinds[[kind]][['args']]))

  # Arguments the plots of other methods' results take, but not this one.
  shown <- unlist(lapply(Filter(function (p) p[['step']] == step && p[['type']] == type, plot_schemas(def, wired)),
    function (p) vapply(p[['params']], function (q) q[['name']], character(1))))
  given <- given[!names(given) %in% setdiff(shown, offered)]

  own  <- def[['plot_defaults']][[step]]
  args <- list()
  for (arg in intersect(names(own), offered)) args[[arg]] <- own[[arg]]

  # An argument only R can give that the page fills with columns of the
  # metadata, from the roles (a map's `coords`): their names, which the
  # worker turns into those columns.
  frames <- list()
  for (arg in intersect(names(own), vapply(kinds[[kind]][['args']], `[[`, "", "name")))
    if (inherits(own[[arg]], "page_role") && !arg %in% offered)
      if (!is.null(value <- role_value(own[[arg]], state))) frames[[arg]] <- value
  for (arg in intersect(names(wired), offered)) args[[arg]] <- wired[[arg]]
  for (arg in names(given)) args[[arg]] <- given[[arg]]

  # One handler: a condition raised in a handler of `tryCatch()` is caught
  # by the handlers after it, so a need raised by a handler of its own
  # would come out as a problem in the plot.
  args <- tryCatch(
    expr  = mieco_check(plot_fn, args, data = data, kind = kind),
    error = function (e) {
      if (inherits(e, "mieco_input_error")) stop(needs_condition(list(need_from_input_error(e))))
      stop(call. = FALSE, "has a problem in the plot: ", plain_message(e))
    })

  # Arguments the worker gives columns of the metadata: the data frame of
  # the columns a role stands for, for an argument only R can give (a map's
  # `coords`); and the values of a column an argument names, where the plot
  # does not take the metadata (`groups` of the scatter plot of
  # `beta_partition()`, which takes one value per sample).
  columns <- lapply(frames, function (of) list(of = of, frame = TRUE))
  if (!any(vapply(kinds[[kind]][['args']], function (a) identical(a[['name']], "data"), logical(1))))
    for (a in kinds[[kind]][['args']])
      if (identical(a[['type']], "samples") && is_scalar_character(args[[a[['name']]]]))
        columns[[a[['name']]]] <- list(of = args[[a[['name']]]], frame = FALSE)
  columns <- c(columns, rank_args(kinds[[kind]][['args']], args))

  list(step = step, type = type, fn = plot_fn, kind = kind, args = args, columns = columns, chosen = chosen, note = note)
}


#' The arguments of mieco's type `"rank"` that name one (`feature_groups`
#' of a composition plot), as `columns` of a checked plot: the worker gives
#' each feature's group at that rank (`rank_groups()`), and the R code says
#' how.
#' @param params  mieco's descriptions of the plot's arguments.
#' @noRd
rank_args <- function (params, args) {
  out <- list()
  for (p in params)
    if (identical(p[['type']], "rank") && is_scalar_character(args[[p[['name']]]]))
      out[[p[['name']]]] <- list(rank = args[[p[['name']]]])
  out
}


#' An error's message on one line, without terminal colour codes, list
#' bullets or a final full stop.
#' @noRd
plain_message <- function (e) {
  msg <- gsub("\033\\[[0-9;]*[A-Za-z]", "", conditionMessage(e))
  msg <- gsub("[\u2716\u2139\u2022]", "", msg)
  msg <- trimws(gsub("[[:space:]]+", " ", msg))
  log_truncate(sub("\\.$", "", msg), 600L)
}


#______________________________________________________________________________
#' Check the image settings of a page request, and fill in defaults.
#'
#' The browser sends the figure's size in CSS pixels and the screen's
#' pixel ratio; a download is the same size (an SVG or PDF at 96 CSS pixels
#' to the inch), so that it matches the screen.
#'
#' @param args  `list(format, width, height, ratio)`, any of them left out.
#' @return A complete list.
#' @noRd
check_image <- function (args) {

  if (is.null(args)) args <- list()
  if (!is.list(args) || is.data.frame(args) || (length(args) > 0 && is.null(names(args))))
    stop("must be a set of named image settings")

  unknown <- setdiff(names(args), names(image_defaults))
  if (length(unknown) > 0) stop("has an unknown image setting '", log_truncate(unknown[[1]], 40L), "'")

  out <- utils::modifyList(image_defaults, args)

  if (!is_one_of(out[['format']], image_formats))
    stop("has a format that is not one of: ", paste(image_formats, collapse = ", "))

  for (key in c("width", "height", "ratio")) {
    v <- out[[key]]
    if (!is.numeric(v) || length(v) != 1 || !is.finite(v)) stop("has an image setting '", key, "' that is not a number")
    out[[key]] <- as.numeric(v)
  }

  if (any(c(out[['width']], out[['height']]) < image_pixels[[1]] | c(out[['width']], out[['height']]) > image_pixels[[2]]))
    stop("asks for an image that is not between ", image_pixels[[1]], " and ", image_pixels[[2]], " pixels on each side")
  if (out[['ratio']] < 1 || out[['ratio']] > 4) stop("has a pixel ratio outside 1 to 4")

  out
}

image_formats  <- c("png", "svg", "pdf")
image_defaults <- list(format = "png", width = 720, height = 576, ratio = 1)
image_pixels   <- c(150, 4000)
