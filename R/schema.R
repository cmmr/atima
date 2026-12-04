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


# What a control is called, where the argument's name is not plain enough.
# Any other argument is called by its name, with spaces for underscores.
# The argument's description is the control's tooltip.
param_labels <- c(
  metric     = "Metric",
  method     = "Method",
  test       = "Test",
  norm       = "Transformation",
  groups     = "Groups",
  given      = "Adjust for",
  formula    = "Model",
  strata     = "Block by",
  n_axes     = "Axes",
  axes       = "Axes shown",
  p_adjust   = "P adjustment",
  conf_level = "Ellipse level",
  pch        = "Point symbols",
  col        = "Colours" )

#' @noRd
param_label <- function (name) {
  if (name %in% names(param_labels)) return (param_labels[[name]])
  label <- gsub("_", " ", name, fixed = TRUE)
  paste0(toupper(substr(label, 1, 1)), substring(label, 2))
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


#' The selector of a step: its function's (`selector_of()`), or, for a
#' step of several functions none of which has one, the step's own choice
#' of function (`fn_selector`).
#' @noRd
step_selector <- function (step) {
  sel <- selector_of(step[['fn']][[1]])
  if (is.null(sel) && length(step[['fn']]) > 1) sel <- fn_selector
  sel
}

# The name of the selector a step of several functions without a registry
# gets (`step_selector()`): it is not an argument of any of them, and is
# not passed on.
fn_selector <- "fn"


#' A function as a choice of a step's own selector (`fn_selector`), with
#' columns like a registry row's: its name (the title of its help page),
#' `use_when` (the first sentence of the help page's description), the
#' values it reads (`input`, from mieco's `count_values`) and a `tier`.
#' @noRd
fn_choice <- function (fn) {
  rd   <- schema_once("mieco_rd", tools::Rd_db("mieco"))
  page <- Find(function (r) fn %in% tools:::.Rd_get_metadata(r, "alias"), rd)
  meta <- function (what) if (is.null(page)) "" else paste(tools:::.Rd_get_metadata(page, what), collapse = " ")
  desc <- trimws(gsub("[[:space:]]+", " ", meta("description")))
  list(
    id       = fn,
    name     = trimws(meta("title")) %|% fn,
    input    = as.character(mieco_entry(fn)[['count_values']] %||% "abundances")[[1]],
    tier     = "standard",
    use_when = split_sentences(desc)[1] %|% "",
    fn       = fn )
}

`%|%` <- function (a, b) if (length(a) == 1 && !is.na(a) && nzchar(a)) a else b


#' The arguments of a function that a page offers: all but the ones only an
#' R caller can give, the `...` and those hidden by the page.
#' @return A list of mieco's argument descriptions, named by argument, each
#'         with a `label`.
#' @noRd
offered_params <- function (params, hide = character(0)) {
  params <- Filter(x = params, function (p) {
    !isTRUE(p[['r_only']]) && !identical(p[['type']], "dots") && !(p[['name']] %in% c(page_hidden, hide)) })
  names(params) <- vapply(params, function (p) p[['name']], character(1))
  lapply(params, function (p) c(list(name = p[['name']], label = param_label(p[['name']])), p[setdiff(names(p), "name")]))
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


#' Why the project cannot use a registry row (a metric, method or test), or
#' `NULL` if it can. Such a choice is shown, disabled, with the reason.
#' @noRd
choice_disabled <- function (choice, ctx) {

  if (identical(choice[['input']], "counts") && !identical(ctx[['data_type']], "counts"))
    return (sprintf("Needs whole-number counts; this project holds %s.", data_type_words[[ctx[['data_type']]]]))

  if ((isTRUE(choice[['tree']]) || isTRUE(choice[['phylo']])) && !isTRUE(ctx[['tree']]))
    return ("Needs a phylogenetic tree, which this project does not have.")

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
  for (name in names(wired)) {
    value <- state[['roles']][[wired[[name]][['role']]]]
    if (is.list(value) && isTRUE(wired[[name]][['flag']])) value <- flag_column(wired[[name]][['role']])
    if (is.list(value)) value <- value[['column']]
    value <- as.character(value)
    class <- wired[[name]][['class']]
    if (!is.null(class)) {
      of    <- names(Filter(function (k) identical(as.character(k), class), state[['columns']] %||% list()))
      value <- c(intersect(value, of), of)
    }
    if (length(value) > 0) out[[name]] <- value[[1]]
  }
  out
}


#' The candidates for a step's method: the registry rows of each of its
#' functions, each with the wrapper that runs it, mieco's recommended ones
#' first (`tier`), in mieco's order within a tier.
#' @noRd
step_choices <- function (step) {
  if (identical(step_selector(step), fn_selector))
    return (lapply(step[['fn']], function (fn) c(fn_choice(fn), list(wrapper = fn))))
  choices <- unlist(recursive = FALSE, lapply(step[['fn']], function (fn) {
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
#'         methods)`. `params` are the controls of the step's function (the
#'         first, when several share them); the selector's `choices` are
#'         the registry rows of all of them, annotated (`annotate_choice()`);
#'         `methods` holds, for a wrapper that passes its `...` on, each
#'         method's own controls (those the wrapper does not have), by the
#'         method's id; `design` names the controls that only apply to a
#'         method with a model of the samples (`design` other than
#'         `"none"`).
#' @noRd
step_schema <- function (name, step, ctx, wired) {

  fn     <- step[['fn']][[1]]
  sel    <- step_selector(step)
  own    <- identical(sel, fn_selector)
  params <- if (own) list() else relabel_params(offered_params(mieco_entry(fn)[['params']], step[['hide']]), step[['labels']])
  params <- rules_as_when(fn, params)

  # Defaults: atima's for the step, then those from the roles.
  for (arg in intersect(names(params), names(step[['defaults']])))
    params[[arg]][['default']] <- step[['defaults']][[arg]]
  for (arg in intersect(names(params), names(wired))) {
    params[[arg]][['default']] <- wired[[arg]]
    params[[arg]][['wired']]   <- TRUE
  }

  methods <- NULL

  if (!is.null(sel)) {

    choices <- step_choices(step)
    if (own)
      params[[sel]] <- list(
        name = sel, label = "Analysis", type = "choice",
        desc = "Which analysis the step runs.", default = step[['defaults']][[sel]] %||% fn )
    params[[sel]][['choices']] <- lapply(choices, function (ch) annotate_choice(ch[setdiff(names(ch), "wrapper")], ch[['wrapper']], ctx))
    params[[sel]][['default']] <- usable_default(step, params[[sel]][['default']], ctx)

    # The method's own controls: those of the function a wrapper passes its
    # `...` on to, or, with the step's own selector, each function's.
    if (own || any(vapply(step[['fn']], passes_dots, logical(1)))) {
      methods <- list()
      for (ch in choices) {
        if (!own && (!passes_dots(ch[['wrapper']]) || is.na(ch[['fn']] %||% NA))) next
        mine <- relabel_params(offered_params(mieco_entry(ch[['fn']])[['params']], c(step[['hide']], names(params))), step[['labels']])
        mine <- rules_as_when(ch[['fn']], mine)
        for (arg in intersect(names(mine), names(step[['defaults']])))
          mine[[arg]][['default']] <- step[['defaults']][[arg]]
        for (arg in intersect(names(mine), names(wired))) {
          mine[[arg]][['default']] <- wired[[arg]]
          mine[[arg]][['wired']]   <- TRUE
        }
        methods[[ch[['id']]]] <- unname(mine)
      }
    }
  }

  out <- list(
    name     = name,
    fns      = as.list(step[['fn']]),
    optional = step[['optional']],
    on       = step[['on']],
    inputs   = step[['inputs']],
    selector = sel,
    params   = unname(params),
    methods  = methods,
    design   = as.list(if (any(vapply(step[['fn']], passes_dots, logical(1)))) intersect(design_params, names(params))) )
  out[['title']] <- step[['title']]
  out
}


#' mieco's rules that forbid an argument when another has some value, as
#' the conditions under which the argument has an effect (its `when`),
#' which is what the browser reads. Only a rule of one condition can be
#' turned around, and only on an argument whose other values are known: a
#' logical, a choice, or one that is or is not `NULL`.
#' @noRd
rules_as_when <- function (fn, params) {
  for (rule in mieco_entry(fn)[['rules']]) {
    if (is.null(rule[['forbids']]) || length(rule[['when']]) != 1) next
    cond <- rule[['when']][[1]]
    on   <- params[[cond[['param']]]]
    if (is.null(on)) next
    is <- if (isTRUE(cond[['not_null']])) NA
      else if (identical(on[['type']], "logical") && is.logical(cond[['is']]) && length(cond[['is']]) == 1) !cond[['is']]
      else if (!is.null(on[['choices']]) && !is.list(on[['choices']])) setdiff(on[['choices']], cond[['is']])
      else NULL
    if (is.null(is) || length(is) == 0) next
    for (arg in intersect(as.character(rule[['forbids']]), names(params)))
      params[[arg]][['when']] <- c(params[[arg]][['when']], list(list(param = cond[['param']], is = is)))
  }
  params
}


#' Does a wrapper return the result of the method it chose? mieco describes
#' such a wrapper's result by one of its methods' (`alpha_test()` returns
#' `kind` "alpha_kruskal", `dist_test()` "permanova"); a wrapper that makes
#' a result of its own (`batch_correct()`, `rarefaction_curve()`,
#' `dist_ord()`) has a kind of its own, and its methods' descriptions say
#' nothing of its result.
#' @noRd
returns_method <- function (fn) {
  sel <- selector_of(fn)
  if (is.null(sel)) return (FALSE)
  p   <- Filter(function (p) identical(p[['name']], sel), mieco_entry(fn)[['params']])[[1]]
  fns <- unlist(lapply(p[['choices']], function (ch) ch[['fn']]))
  isTRUE(as.character(unlist(mieco_entry(fn)[['returns']][['kind']]))[1] %in% fns)
}


#' The functions whose results a step can give, for their plots: its own,
#' then, for a wrapper that returns its method's result, those of the
#' methods its selector offers, which say more precisely what their results
#' can draw (a wrapper's are those all its methods share).
#' @noRd
step_plot_fns <- function (step) {
  wrappers <- Filter(returns_method, step[['fn']])
  choices  <- Filter(function (ch) ch[['wrapper']] %in% wrappers, step_choices(step))
  methods  <- vapply(choices, function (ch) as.character(ch[['fn']] %||% NA), character(1))
  methods  <- methods[!is.na(methods) & methods %in% getNamespaceExports("mieco")]
  methods  <- Filter(function (fn) !is.null(tryCatch(mieco_entry(fn)[['returns']], error = function (e) NULL)), methods)
  unique(c(step[['fn']], methods))
}


#' What a checked step's result can be: the `returns` of the method that
#' runs, where its wrapper returns the method's result and mieco describes
#' it, else of the step's function.
#' @param s  The checked step, `list(fn, args)`.
#' @noRd
step_returns <- function (step, s) {
  sel <- selector_of(s[['fn']])
  if (!is.null(sel) && returns_method(s[['fn']])) {
    fn <- step_method(step, s[['args']][[sel]])[['choice']][['fn']]
    if (is_scalar_character(fn) && fn %in% step_plot_fns(step)) return (mieco_entry(fn)[['returns']])
  }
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
#' worker sees; here are all the plots the functions of each drawn step can
#' give, so that the browser has the controls of whichever the result has.
#'
#' @param def    The page's definition.
#' @param wired  The page's defaults from roles.
#' @return A list of `list(step, type, fn, kind, params)`, by drawn step,
#'         each step's default plot first.
#' @noRd
plot_schemas <- function (def, wired) {

  plots <- list()

  for (step in def[['draw']]) for (fn in step_plot_fns(def[['chain']][[step]])) {
    if (draws_itself(fn)) {
      # A drawing step: its controls are the step's.
      plots[[length(plots) + 1]] <- list(step = step, type = sub("^plot_", "", fn), fn = fn, kind = NULL, params = list())
      break
    }
    returns <- mieco_entry(fn)[['returns']]
    for (type in unlist(returns[['plots']])) {
      have <- vapply(plots, function (p) paste(p[['step']], p[['type']]), character(1))
      if (paste(step, type) %in% have) next
      plot_fn <- paste0("plot_", type)
      kinds   <- mieco_entry(plot_fn)[['kinds']]
      kind    <- intersect(unlist(returns[['kind']]), names(kinds))
      if (length(kind) == 0) next
      params <- offered_params(kinds[[kind[[1]]]][['args']])
      for (arg in intersect(names(params), names(wired))) {
        params[[arg]][['default']] <- wired[[arg]]
        params[[arg]][['wired']]   <- TRUE
      }
      plots[[length(plots) + 1]] <- list(step = step, type = type, fn = plot_fn, kind = kind[[1]], params = unname(params))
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
    area   = def[['area']],
    aspect = def[['aspect']],
    unmet  = unmet )

  if (is.null(def[['chain']])) return (base)

  ctx   <- choice_context(summary, state)
  wired <- wired_defaults(def[['wired']], state)

  c(base, list(
    result      = def[['result']],
    draw        = as.list(def[['draw']]),
    prep        = def[['prep']],
    preparation = page_preparation_text(def, state),
    steps       = unname(lapply(names(def[['chain']]), function (name) step_schema(name, def[['chain']][[name]], ctx, wired))),
    plots       = plot_schemas(def, wired) ))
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
#' the classes the user confirmed, and without those to ignore), its
#' features at the preparation's rank, and its number of samples.
#' @noRd
check_data <- function (summary, state) {

  fields  <- summary_fields(summary)
  classes <- state[['columns']] %||% list()
  columns <- list()

  for (name in setdiff(names(fields), ".sample")) {
    f     <- fields[[name]]
    class <- classes[[name]] %||% as.character(f[['class']])
    if (identical(class, "ignore")) next
    columns[[name]] <- c(
      list(class = class),
      if (identical(class, "categorical")) list(levels = as.character(unlist(f[['levels']] %||% list()))) )
  }

  # The logical column of the control samples, on a page that keeps them
  # (`flag_column()`).
  control <- state[['roles']][['control']]
  if (identical(state[['preparation']][['controls']], "keep") && !is.null(control))
    columns[[flag_column("control")]] <- list(class = "categorical", levels = c("FALSE", "TRUE"))

  rank <- state[['preparation']][['rank']] %||% ".otu"

  list(
    columns   = columns,
    features  = as.character(unlist(summary[['taxa']][[rank]])),
    n_samples = as.integer(summary[['n_samples']] %||% NA) )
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
#'         and the user's override of the preparation, or `NULL`.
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
  ctx        <- choice_context(summary, prep_state)
  wired      <- wired_defaults(def[['wired']], state)
  data       <- check_data(summary, prep_state)

  out <- list()

  for (name in names(def[['chain']])) {

    step  <- def[['chain']][[name]]
    given <- steps[[name]]

    if (step[['optional']] && ((is.null(given) && !step[['on']]) || isFALSE(given))) next
    if (is.null(given) || isTRUE(given)) given <- list()
    if (!is.list(given) || (length(given) > 0 && is.null(names(given))))
      stop("must give step '", name, "' its arguments by name")

    out[[name]] <- tryCatch(
      expr  = check_step(step, given, wired, data, ctx),
      error = function (e) stop(call. = FALSE, sprintf("has a problem in step '%s': %s", name, plain_message(e))) )
  }

  fns    <- lapply(out, function (s) s[['fn']])
  needed <- page_needed(def, on = intersect(names(out), names(Filter(function (s) s[['optional']], def[['chain']]))), fns = fns)

  for (name in needed)
    if (is.null(out[[name]]))
      out[[name]] <- tryCatch(
        expr  = check_step(def[['chain']][[name]], list(), wired, data, ctx),
        error = function (e) stop(call. = FALSE, sprintf("has a problem in step '%s': %s", name, plain_message(e))) )

  list(
    steps       = out[needed],
    needed      = needed,
    plot        = check_plot(def, out[needed], request[['plot']], wired, data),
    preparation = preparation )
}


#' One step's part of `check_page_request()`.
#' @return `list(fn, args)`.
#' @noRd
check_step <- function (step, given, wired, data, ctx) {

  fn  <- step[['fn']][[1]]
  sel <- step_selector(step)
  own <- identical(sel, fn_selector)

  # With the step's own selector, the arguments are the chosen function's.
  if (own) {
    method <- step_method(step, given[[sel]] %||% usable_default(step, step[['defaults']][[sel]] %||% fn, ctx))
    if (is.null(method)) stop(sprintf("`%s` is not one of the choices this page offers", sel))
    fn <- method[['fn']]
  }

  params  <- mieco_entry(fn)[['params']]
  offered <- names(offered_params(params, step[['hide']]))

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

  hidden <- intersect(names(given), c(page_hidden, step[['hide']]))
  if (length(hidden) > 0) stop("`", hidden[[1]], "` is not an argument this page offers")

  if (!is.null(sel)) {
    if (!sel %in% names(given)) {
      mine <- if (!own) Filter(function (p) identical(p[['name']], sel), params)
      args[[sel]] <- usable_default(step, args[[sel]] %||% (if (own) fn) %||% mine[[1]][['default']], ctx)
    }
    method <- step_method(step, args[[sel]] %||% (if (own) fn))
    if (is.null(method))
      stop(sprintf("`%s` is not one of the choices this page offers", sel))
    fn          <- method[['fn']]
    args[[sel]] <- method[['id']]
    if (!is.null(why <- choice_disabled(method[['choice']], ctx)))
      stop(sprintf("`%s = \"%s\"` cannot be used. %s", sel, method[['id']], why))

    # A method with no model of the samples takes no groups; a default
    # from the roles does not apply to it. (Only where the wrapper hands its
    # design to the method: a metric's `design` says nothing of a plot's
    # groups.)
    if (identical(method[['choice']][['design']], "none") && passes_dots(fn))
      args <- args[setdiff(names(args), intersect(wired_here, design_params))]

    # The step's own selector is not an argument of the function.
    if (own) args[[sel]] <- NULL
  }

  args <- c(args[setdiff(names(args), names(step[['fixed']]))], step[['fixed']])

  # Nor does a default from the roles apply where the other arguments rule
  # it out (`groups` of `hill_extrapolation()` without `incidence`).
  args <- args[setdiff(names(args), intersect(wired_here, rules_forbid(fn, args)))]

  list(fn = fn, args = mieco_check(fn, args, data = data))
}


#' The arguments that mieco's rules between arguments forbid, given some
#' arguments (and the defaults of the others).
#' @noRd
rules_forbid <- function (fn, args) {
  entry   <- mieco_entry(fn)
  value   <- function (name) {
    if (name %in% names(args)) return (args[[name]])
    for (p in entry[['params']]) if (identical(p[['name']], name)) return (p[['default']])
    NULL
  }
  holds <- function (cond) {
    v <- value(cond[['param']])
    if (isTRUE(cond[['not_null']])) return (!is.null(v))
    !is.null(v) && length(v) == 1 && any(vapply(as.list(cond[['is']]), function (x) identical(as.character(x), as.character(v)), logical(1)))
  }
  out <- character(0)
  for (rule in entry[['rules']])
    if (!is.null(rule[['forbids']]) && length(rule[['when']]) > 0 && all(vapply(rule[['when']], holds, logical(1))))
      out <- c(out, as.character(rule[['forbids']]))
  unique(out)
}


#' The plot's part of `check_page_request()`.
#' @param steps  The checked steps that run, by name.
#' @param plot   `list(step, type, args)`, any of them left out: the
#'               result's default plot.
#' @return `list(step, type, fn, kind, args, chosen)`: `chosen` says
#'         whether the request named the type (else the worker draws the
#'         result's own first plot, `result_plot()`).
#' @noRd
check_plot <- function (def, steps, plot, wired, data) {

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
    return (list(step = step, type = type, fn = steps[[step]][['fn']], kind = NULL, args = steps[[step]][['args']]))
  }

  returns <- step_returns(def[['chain']][[step]], steps[[step]])
  types   <- unlist(returns[['plots']])
  type    <- plot[['type']] %||% types[[1]]
  if (!is_one_of(type, types)) stop("asks for a plot, '", log_truncate(as.character(type), 40L), "', that this result cannot have")

  plot_fn <- paste0("plot_", type)
  kinds   <- mieco_entry(plot_fn)[['kinds']]
  kind    <- intersect(unlist(returns[['kind']]), names(kinds))[[1]]
  offered <- names(offered_params(kinds[[kind]][['args']]))

  args <- list()
  for (arg in intersect(names(wired), offered)) args[[arg]] <- wired[[arg]]
  given <- plot[['args']] %||% list()
  if (!is.list(given) || (length(given) > 0 && is.null(names(given)))) stop("must give the plot's arguments by name")
  for (arg in names(given)) args[[arg]] <- given[[arg]]

  args <- tryCatch(
    expr  = mieco_check(plot_fn, args, data = data, kind = kind),
    error = function (e) stop(call. = FALSE, "has a problem in the plot: ", plain_message(e)) )

  list(step = step, type = type, fn = plot_fn, kind = kind, args = args, chosen = !is.null(plot[['type']]))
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
