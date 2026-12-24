#______________________________________________________________________________
# The controls of the analysis pages, and whether a request's arguments are
# valid.
#
# mieco describes its own functions (`mieco::mieco_schema()`: every
# argument's type, choices, limits, default, and when it has any effect;
# the registry rows of each method, metric and test) and judges a set of
# arguments against that description and a summary of the data without
# running anything (`mieco::mieco_resolve()`: every problem, which
# arguments are in force and required, and why the data rule out each
# choice). It is the one judge of what is valid: atima keeps no copy of
# mieco's rules. The page registry (`R/pages.R`) says which functions a
# page chains. This file puts the two together:
#
#  * `page_schema()`: for one page and one project, each step's controls,
#    the controls of each way of drawing the result, and the choices with
#    their registry columns, disabled with mieco's reason where the
#    project's data rule them out with the page's default settings, and
#    flagged where the preparation makes them doubtful;
#  * `page_resolve()`: for some settings, what mieco says of each control
#    and choice, and what the settings still need, as the user changes
#    them;
#  * `check_page_request()`: a request's arguments, judged step by step
#    against the project's data (`check_data()`), before a job is queued;
#    mieco's problems are what the controls still need (`R/needs.R`).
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
  # Which page has each alias, worked out once for the help pages read:
  # a step's choices are asked for often (`step_choices()`), and a pass
  # over every page each time took most of a second.
  at <- attr(db, "aliases")
  if (is.null(at)) {
    at <- list()
    for (i in seq_along(db))
      for (x in Filter(function (x) identical(attr(x, "Rd_tag"), "\\alias"), db[[i]])) {
        alias <- trimws(paste(unlist(x), collapse = ""))
        if (nzchar(alias) && is.null(at[[alias]])) at[[alias]] <- i
      }
    attr(db, "aliases") <- at
    schema_env[["mieco_rd"]] <- db
  }
  text <- function (rd, tag) {
    hit <- Filter(function (x) identical(attr(x, "Rd_tag"), tag), rd)
    if (length(hit) == 0) return ("")
    trimws(gsub("[[:space:]]+", " ", paste(unlist(hit[[1]]), collapse = "")))
  }
  i <- at[[fn]]
  if (is.null(i)) return (list(title = fn, use_when = ""))
  rd    <- db[[i]]
  desc  <- text(rd, "\\description")
  title <- text(rd, "\\title")
  first <- if (nzchar(desc)) split_sentences(desc)[1] else ""
  list(title = if (nzchar(title)) title else fn, use_when = if (is.na(first)) "" else first)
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
#' R caller can give (less the switches, `is_switch()`), the `...`, those no page offers (`page_hidden`,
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
    (!isTRUE(p[['r_only']]) || is_switch(p)) && !identical(p[['type']], "dots") && !(p[['name']] %in% hidden) })
  # An argument only an R caller can give that also takes TRUE is a
  # yes/no that atima passes itself (`R/schema-switches.R`).
  params <- lapply(params, function (p) if (is_switch(p)) as_switch(p) else p)
  names(params) <- vapply(params, function (p) p[['name']], character(1))
  lapply(own_params(params, fn), function (p) c(
    list(name = p[['name']], label = param_label(p[['name']], fn)), p[setdiff(names(p), "name")],
    if (!is.null(fn) && !is.null(control_fn_slow[[fn]][[p[['name']]]])) list(slow = control_fn_slow[[fn]][[p[['name']]]]) ))
}


# Arguments mieco renamed, old name to new: a stored or bookmarked setting
# of the old name is read as the new one (`renamed_args()`). mieco's plots
# took their colours as `colors` until b2285fe, and take them as `col` now.
args_renamed <- c(colors = "col")

#' Settings given by an argument's old name, by its new one, where the
#' function takes the new one and the new one is not given too.
#' @param takes  The names of the arguments the function takes.
#' @noRd
renamed_args <- function (given, takes) {
  for (old in intersect(names(args_renamed), names(given))) {
    new <- args_renamed[[old]]
    if (old %in% takes || !new %in% takes) next
    if (!new %in% names(given)) given[new] <- list(given[[old]])
    given[[old]] <- NULL
  }
  given
}


#' The page's labels of a function's controls, for mieco to write its
#' messages in (`mieco_resolve(labels = )`): "Normalization can't be
#' Centered Log Ratio when Transform is log", not "`norm` can't be ...".
#' A control of plain words keeps its words as they are shown (no quotes);
#' registry choices are named by mieco itself.
#' @param fns     The functions, a method's own after the wrapper's: a
#'                later one's label of an argument wins.
#' @param labels  The step's own labels (`step(labels = )`).
#' @param params  For a plot, the kind's arguments instead of a function's.
#' @noRd
mieco_labels <- function (fns, labels = list(), params = NULL) {
  if (is.null(params)) {
    # Each once, at its last place: a later function's label wins.
    fns <- rev(unique(rev(Filter(function (fn) is_scalar_character(fn) && !is.na(fn), as.list(fns)))))
    key <- paste0("labels_", rlang::hash(list(fns, labels)))
    return (schema_once(key, mieco_labels_of(unlist(fns), labels)))
  }
  mieco_labels_of(fns, labels, params)
}

mieco_labels_of <- function (fns, labels = list(), params = NULL) {
  label_of <- function (p, fn) {
    name  <- p[['name']]
    label <- labels[[name]] %||% param_label(name, fn)
    words <- p[['choices']]
    # (The page's own box: `R/split.R`.)
    if (identical(name, "split_adjust")) return (list(label = label, choices = split_scopes))
    if (identical(p[['type']], "choice") && length(words) > 0 && all(vapply(words, function (w) is_scalar_character(w), logical(1)))) {
      words <- as.character(unlist(words))
      named <- control_fn_words[[fn]][[name]][['word_labels']]
      return (list(label = label, choices = vapply(stats::setNames(nm = words), function (w) named[[w]] %||% w, "")))
    }
    label
  }
  out <- list()
  if (!is.null(params)) {
    for (p in params) if (!identical(p[['name']], "...")) out[[p[['name']]]] <- label_of(p, fns[[1]])
    return (out)
  }
  for (fn in fns) {
    if (!is_scalar_character(fn) || is.na(fn) || !fn %in% schema_once("mieco_names", names(mieco_schema()))) next
    for (p in mieco_entry(fn)[['params']]) if (!identical(p[['name']], "...")) out[[p[['name']]]] <- label_of(p, fn)
  }
  out
}


#' The labels of a step's controls (`mieco_labels()`), with the words the
#' page has for a model of no columns (`step(columns)`'s `constant`).
#' @noRd
step_labels <- function (step, fns) {
  out <- mieco_labels(fns, step[['labels']])
  for (arg in intersect(names(step[['columns']]), names(out))) {
    none <- step[['columns']][[arg]][['constant']]
    if (!is.null(none)) out[[arg]] <- list(label = out[[arg]], choices = c("~1" = sprintf('"%s"', none)))
  }
  out
}


#' Does a wrapper pass its `...` on to the method its selector chose? Then
#' the method's own arguments are controls of the step.
#' @noRd
passes_dots <- function (fn) {
  sel <- selector_of(fn)
  any(vapply(mieco_entry(fn)[['params']], function (p) identical(p[['type']], "dots") && identical(p[['to']], sel), logical(1)))
}


#______________________________________________________________________________
#' What a project's data say about the choices a page offers, beyond what
#' mieco judges of them (`step_disabled()`): the data type and whether the
#' counts are rarefied, for the warnings a choice carries
#' (`choice_warning()`), and whether there is a tree, for the steps that
#' need one (`step_unmet()`).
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
#' runs it, and why it is disabled (`disabled`, from `step_disabled()`) or
#' doubtful.
#' @noRd
annotate_choice <- function (choice, wrapper, ctx, disabled = NULL) {
  c(
    choice,
    list(wrapper = wrapper),
    if (!is.null(disabled)) list(disabled = disabled),
    if (!is.null(why <- choice_warning(choice, ctx))) list(warn = why),
    # What a method is for, where its name would mislead (`choice_notes`).
    choice_notes[[as.character(choice[['id']] %||% "")]] )
}


#______________________________________________________________________________
#' The defaults a page takes from the project's roles, by argument.
#' @param wired  The page's `wired`.
#' @param state  The project's state in force.
#' @return A named list; roles that are not set are left out. Its attribute
#'         `from` says where a default did not come from a role the user
#'         set (`wired_from()`), and `only` which methods' argument has it,
#'         where not every method's (`role(only)`).
#' @noRd
wired_defaults <- function (wired, state) {
  out <- list()
  for (name in names(wired))
    if (!is.null(value <- role_value(wired[[name]], state))) out[[name]] <- value
  attr(out, "from") <- wired_from(wired, state)
  attr(out, "only") <- Filter(Negate(is.null), lapply(wired, function (r) if (inherits(r, "page_role")) r[['only']]))
  out
}


#' The defaults from the roles that a method takes: all but those of other
#' methods (`role(only)`).
#' @param method  The method's id, or `NULL` for a step without one.
#' @noRd
wired_for <- function (wired, method = NULL) {
  only <- attr(wired, "only")
  keep <- Filter(function (arg) is.null(only[[arg]]) || isTRUE(method %in% only[[arg]]), names(wired))
  if (length(keep) == length(wired)) return (wired)
  structure(wired[keep], from = attr(wired, "from"), only = only)
}


#' The defaults from the roles that atima chose itself, by argument:
#' `list(role, from)`, where `from` is `"guessed"` for a role atima guessed
#' that nobody confirmed (the sample groups of a project whose roles are not
#' confirmed: `state_default()`), or `"fallback"` for the project's first
#' column of a class, which a role with `fallback` takes when it has none of
#' its own (`role_fallback()`). A role the user set is not one.
#' @noRd
wired_from <- function (wired, state) {
  out <- list()
  for (arg in names(wired)) {
    r <- wired[[arg]]
    if (!inherits(r, "page_role") || !is.null(r[['made']])) next
    if (!is.null(role_own_value(r, state))) {
      guessed <- intersect(r[['role']], attr(state, "guessed"))
      if (length(guessed) > 0) out[[arg]] <- list(role = guessed[[1]], from = "guessed")
    }
    else if (isTRUE(r[['fallback']]) && !is.null(role_fallback(r, state)))
      out[[arg]] <- list(role = r[['role']][[1]], from = "fallback", class = r[['class']])
  }
  out
}


#' The columns atima chose for the user in a call, as the page says them
#' (above the figure, to confirm): of the arguments that took their value
#' from the roles (`wired_here`), those whose role atima guessed or fell
#' back on (`wired_from()`), and that the call still has.
#' @param box  The step's name, or `"plot"`.
#' @param step  The step, for its labels (`NULL` for the plot).
#' @return A list of `list(step, param, label, columns, from, role)`.
#' @noRd
chosen_columns <- function (box, step, wired, wired_here, args) {
  from <- attr(wired, "from")
  lapply(intersect(intersect(wired_here, names(from)), names(args)), function (arg) list(
    step    = box,
    param   = arg,
    label   = step[['labels']][[arg]] %||% param_label(arg),
    columns = as.character(unlist(args[[arg]])),
    from    = from[[arg]][['from']],
    role    = from[[arg]][['role']] ))
}


#' The column(s) a `role()` stands for in a project, or `NULL` if one of its
#' roles is not set: the role's column (the first of several, or all of
#' them with `all`), of the class asked for (no other column, unless the
#' role asks for its `fallback`: the project's first column of that class);
#' for several roles, each one's; for a role with `made`, the column atima
#' makes from it (`role_columns()`).
#' @noRd
role_value <- function (r, state) {
  value <- role_own_value(r, state)
  if (is.null(value) && isTRUE(r[['fallback']])) value <- role_fallback(r, state)
  value
}


#' The project's first column of a role's class, not one to ignore: a
#' role's `fallback`, or `NULL` when there is none.
#' @noRd
role_fallback <- function (r, state) {
  of <- names(Filter(function (k) identical(as.character(k), r[['class']]), state[['columns']] %||% list()))
  of <- setdiff(of, ".sample")
  if (length(of) > 0) of[[1]]
}


#' `role_value()` from the project's roles alone.
#' @noRd
role_own_value <- function (r, state) {
  if (!is.null(r[['made']]))
    return (if (length(state[['roles']][[r[['role']]]]) > 0) role_column_name(r[['role']], r[['made']]))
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
#' worker adds them to the metadata (`role_edits()`), the checks know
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
    out[[role_column_name(r[['role']], r[['made']])]] <- list(column = value[['column']], levels = as.character(unlist(value[['levels']])), made = r[['made']])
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
#' @param disabled  From `step_disabled()`.
#' @noRd
usable_default <- function (step, value, disabled) {
  method <- step_method(step, value)
  if (is.null(method[['choice']]) || is.null(disabled[[method[['id']]]])) return (value)
  for (ch in step_choices(step))
    if (is.null(disabled[[ch[['id']]]])) return (ch[['id']])
  value
}


#' Why a step cannot use each of its choices, by id, or `NULL` for one it
#' can: what `mieco::mieco_resolve()` says the data and the step's other
#' arguments rule out (its `choices`: a method's needs, such as whole-number
#' counts or a tree, and its rules on the data, such as two groups for a
#' two-group test), and what the step's own function cannot do with it
#' (`step(unavailable)`). With atima's choice of function, a function is
#' ruled out by the first problem mieco has with the data for it.
#'
#' @param args  The step's arguments, the selector's among them.
#' @param have  `mieco_resolve()`'s answers already made with `args`, by
#'              function, so that they are not made again.
#' @return A named list, by the ids of `step_choices()`.
#' @noRd
step_disabled <- function (step, args, data, have = list()) {

  sel <- step_selector(step)
  if (is.null(sel)) return (list())
  out <- list()

  if (fn_selected(step)) {
    for (f in step[['fn']]) {
      takes <- vapply(mieco_entry(f)[['params']], `[[`, "", "name")
      r     <- have[[f]] %||% mieco_judge(f, args[intersect(names(args), setdiff(takes, sel))], data, labels = mieco_labels(f, step[['labels']]))
      about <- Filter(function (p) identical(p[['type']], "data"), r[['problems']])
      out[f] <- list(if (length(about) > 0) about[[1]][['message']])
    }
  } else {
    for (f in step[['fn']]) {
      p   <- Filter(function (p) identical(p[['name']], sel), mieco_entry(f)[['params']])[[1]]
      ids <- vapply(p[['choices']], `[[`, "", "id")
      # A method's reason may name its own arguments: their labels too.
      own <- unique(unlist(lapply(p[['choices']], function (ch) c(ch[['fn']], ch[['id']]))))
      a   <- args
      # Another wrapper's method is no choice of this one: its own default
      # stands in.
      if (!isTRUE(a[[sel]] %in% ids)) a[[sel]] <- NULL
      r <- if (identical(a[[sel]], args[[sel]]) && !is.null(have[[f]])) have[[f]] else mieco_judge(f, a, data, labels = mieco_labels(c(unlist(own), f), step[['labels']]))
      for (id in ids) out[id] <- list(r[['choices']][[sel]][[id]])
    }
  }

  ids <- vapply(step_choices(step), `[[`, "", "id")
  out <- out[ids]
  names(out) <- ids
  if (is.function(step[['unavailable']]))
    for (ch in step_choices(step))
      if (is.null(out[[ch[['id']]]])) out[ch[['id']]] <- list(step[['unavailable']](ch))
  out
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


#' Is a value one that a control of choices offers, as mieco matches them:
#' a choice's id or name in any case, or the start of just one id? "auto",
#' where mieco describes it, is offered too; a value that is not words
#' (`NULL`, a number, a yes or no) is mieco's to judge.
#' @param p  mieco's description of the control.
#' @noRd
choice_offered <- function (p, value) {
  if (!identical(p[['type']], "choice") || length(p[['choices']]) == 0 || !is.character(value)) return (TRUE)
  if (identical(value, "auto") && !is.null(p[['auto']])) return (TRUE)
  ids   <- tolower(vapply(p[['choices']], function (ch) if (is.list(ch)) ch[['id']] else as.character(ch), ""))
  names <- tolower(vapply(p[['choices']], function (ch) if (is.list(ch)) ch[['name']] %||% "" else "", ""))
  all(vapply(tolower(value), function (v) v %in% ids || v %in% names || sum(startsWith(ids, v)) == 1L, logical(1)))
}


#' The controls given a value that mieco does not offer them: one kept from
#' before mieco narrowed a function's choices (a bookmark's `norm = "clr"`
#' for `core_features()`), or from another method of a wrapper, which takes
#' other choices. The control then takes its default, as the browser shows
#' it (`prune()` in `js/schema.js`); the value is not an error.
#' @param params  mieco's descriptions of the controls, the method's own
#'                first: the first of a name is the one judged.
#' @return The names of those controls.
#' @noRd
unoffered <- function (params, given) {
  # A value one of the descriptions of the argument offers is kept (the
  # function's, where the method's own leaves it out because a rule of
  # mieco's refuses it there: mieco then says why, as a need).
  names(Filter(function (arg) {
    p <- Filter(function (q) identical(q[['name']], arg), params)
    length(p) > 0 && !any(vapply(p, function (q) choice_offered(q, given[[arg]]), logical(1)))
  }, stats::setNames(nm = names(given))))
}


#' A control's value that a rule of mieco's refuses with the other settings
#' (`mieco_resolve()`'s `choices`) is a need of that control, with mieco's
#' reason: the value another control's change ruled out is marked, and "Show
#' me" points at it. A need that says it already names the control, if it
#' named none.
#' @param needs     The needs found so far (`step_needs()`).
#' @param ruled     By control, then by choice, why it cannot be used.
#' @param args      The controls' values.
#' @param shown     The controls the page shows.
#' @noRd
ruled_needs <- function (needs, ruled, args, shown) {
  for (arg in intersect(names(ruled), shown)) {
    v <- args[[arg]]
    if (!is.character(v)) next
    for (x in v) {
      why <- ruled[[arg]][[x]]
      if (!is_scalar_character(why)) next
      msg  <- sub("[.]$", "", why)
      same <- which(vapply(needs, function (n) identical(n[['message']], msg), logical(1)))
      if (length(same) == 0) needs[[length(needs) + 1L]] <- list(param = arg, message = msg)
      else if (is.null(needs[[same[[1]]]][['param']])) needs[[same[[1]]]][['param']] <- arg
    }
  }
  needs
}


#______________________________________________________________________________
#' One step's controls, for the browser.
#'
#' @param name   The step's name in the chain.
#' @param step   The step (`step()`).
#' @param ctx    From `choice_context()`.
#' @param wired  The page's defaults from roles (`wired_defaults()`).
#' @param call   The step's call with the page's default settings
#'               (`step_call()`), for the choices mieco rules out
#'               (`disabled`) and the method that runs (`id`); `NULL`
#'               where there is no project to judge them by.
#' @return `list(name, fns, optional, on, inputs, selector, params,
#'         methods, title)`. `params` are the controls
#'         of the step's function (the first, when several wrappers share
#'         them; with atima's choice of function, the selector and the
#'         controls all the functions share); the selector's `choices` are
#'         the registry rows of all of them, or the functions, annotated
#'         (`annotate_choice()`); `methods` holds, for a wrapper that passes
#'         its `...` on, each method's own controls (those the wrapper does
#'         not have), and with atima's choice of function each function's
#'         own, by the method's id; `title`, what the step is called.
#'         Arguments the step fixes are not offered. Which controls are in
#'         force and required for other settings, mieco says
#'         (`page_resolve()`).
#' @noRd
step_schema <- function (name, step, ctx, wired, call = NULL) {

  sel  <- step_selector(step)
  fns  <- fn_selected(step)
  dots <- any(vapply(step[['fn']], passes_dots, logical(1)))
  # The warnings of a choice are about this project's counts.
  if (second_alone(step)) ctx <- utils::modifyList(ctx, list(as_is = FALSE, data_type = "unknown"))

  # The step's own controls: its function's (the first's, when several
  # wrappers share them); with atima's choice of function, the selector and
  # the controls that all the functions share, described alike.
  params <- if (fns) c(stats::setNames(list(fn_selector_param(step)), sel), shared_params(step))
            else step_params(step, step[['fn']][[1]])
  params <- with_defaults(params, step, wired_for(wired))

  methods <- NULL

  if (!is.null(sel)) {

    choices <- step_choices(step)
    params[[sel]][['choices']] <- lapply(choices, function (ch)
      annotate_choice(ch[setdiff(names(ch), "wrapper")], ch[['wrapper']], ctx, call[['disabled']][[ch[['id']]]]))
    params[[sel]][['default']] <- call[['id']] %||% usable_default(step, params[[sel]][['default']], call[['disabled']])

    # Each method's own controls: those of the function a wrapper passes its
    # `...` on to, or, with atima's choice of function, those of each
    # function that the others do not share.
    if (fns || dots) {
      methods <- list()
      for (ch in choices) {
        if (!fns && (!passes_dots(ch[['wrapper']]) || is.na(ch[['fn']] %||% NA))) next
        own <- present_params(with_defaults(step_params(step, ch[['fn']], exclude = names(params)), step, wired_for(wired, ch[['id']])), method = !fns)
        if (!fns && varies_dots(ch[['wrapper']])) own <- vary_settings(own, ch)
        methods[[ch[['id']]]] <- unname(own)
      }
    }
  }
  params <- present_params(params, sel)

  out <- list(
    name     = name,
    fns      = as.list(step[['fn']]),
    optional = step[['optional']],
    on       = step[['on']],
    inputs   = step[['inputs']],
    selector = sel,
    params   = unname(params),
    methods  = methods )
  out[['title']] <- step[['title']]
  out[['slow']]  <- step[['slow']]
  # The step whose result some of its defaults are worked out from.
  out[['defaults_from']] <- step[['defaults_from']][['step']]
  # The controls only a split has: a drawing step's panels (`R/split.R`).
  if (draws_itself(step[['fn']]))
    out[['params']] <- c(out[['params']], unname(present_params(split_controls(split_of(step[['fn']][[1]])[['args']]))))
  # The arguments a second project's table is given as, in place of their
  # controls while one is chosen.
  if (length(step[['second']]) > 0) out[['second']] <- as.list(names(step[['second']]))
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
#' @param choice  The method's row of the registry, whose `settings` and
#'                `default_settings` are character vectors.
#' @noRd
vary_settings <- function (params, choice) {
  listed <- function (x) setdiff(as.character(unlist(x)), NA_character_)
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
#' the labels the step gives them and where their default comes from
#' another step's result. Each argument's `when` is mieco's, which holds
#' the rules that forbid it, turned round.
#' @param exclude  Arguments shown elsewhere (the wrapper's own).
#' @noRd
step_params <- function (step, fn, exclude = character(0)) {
  params <- offered_params(mieco_entry(fn)[['params']], c(step[['hide']], names(step[['fixed']]), exclude), fn)
  params <- relabel_params(params, step[['labels']])
  for (arg in intersect(names(params), names(step[['tips']]))) params[[arg]][['desc']] <- step[['tips']][[arg]]
  params <- column_params(params, step[['columns']])
  # What a function adjusts only over the levels of the split it follows.
  if (!is.null(fn_split(fn)[['follows']]) && !is.null(params[['p_adjust']]))
    params[['p_adjust']][['when']] <- c(params[['p_adjust']][['when']], list(list(param = "split", not_null = TRUE)))
  # The order of the groups, for a function that tests one.
  if (length(ordered_args(fn)) > 0) params[[level_order_param]] <- level_order_control(fn)
  # The choices that nothing the page gives could satisfy.
  for (arg in intersect(names(params), names(step[['without']])))
    params[[arg]][['choices']] <- Filter(function (ch)
      !(if (is.list(ch)) ch[['id']] else ch) %in% step[['without']][[arg]], params[[arg]][['choices']])
  derived_params(step, params)
}


#' Arguments a step offers as a choice of metadata columns
#' (`step(columns = )`): a model, whose variables mieco takes by their
#' names (`phylo_signal(formula = c("pH", "Depth"))`), or an argument that
#' is a choice of columns in mieco too (`halla(y = )`). The control is one
#' of columns of the class given, and says what choosing none does
#' (`none`).
#' @noRd
column_params <- function (params, columns) {
  for (arg in intersect(names(params), names(columns))) {
    p <- params[[arg]]
    stopifnot(p[['type']] %in% c("model", "columns"))
    p[['type']]   <- "columns"
    p[['class']]  <- columns[[arg]][['class']]
    p[['none']]   <- columns[[arg]][['none']]
    # A model of no columns, beside choosing none: `~ 1`.
    if (!is.null(columns[[arg]][['constant']])) p[['constant']] <- list(value = "~ 1", label = columns[[arg]][['constant']])
    p[['model']]  <- NULL
    p[['forms']]  <- NULL
    params[[arg]] <- p
  }
  params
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
    params[[arg]][['wired_from']] <- attr(wired, "from")[[arg]]
  }
  if (!is.null(params[['formula']])) params[['formula']][['wired_note']] <- design_note(wired, step[['random']])
  params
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
#' @return A list of mieco `returns` descriptions, each with `split`: how each
#'         of its plots shows a split result, by type (`split_of()`), which may
#'         name one that only a split result has.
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
      out <- c(out, list(c(mieco_entry(fn)[['returns']], list(methods = if (!is.null(sel)) ids(mine), split = split_of(fn)[['plots']]))))
      next
    }
    fns <- unique(unlist(lapply(Filter(function (ch) has_returns(ch[['fn']]), mine), function (ch) ch[['fn']])))
    if (isTRUE(first[['choice']][['fn']] %in% fns)) fns <- unique(c(first[['choice']][['fn']], fns))
    for (f in fns)
      out <- c(out, list(c(mieco_entry(f)[['returns']], list(methods = ids(Filter(function (ch) identical(ch[['fn']], f), mine)), split = split_of(fn, f)[['plots']]))))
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
  splits <- list()   # by plot: the methods whose split result it can show
  takers <- list()   # by plot and argument: the methods whose result's plot takes it

  splitting <- page_splits(def)

  for (step in def[['draw']]) {

    s <- def[['chain']][[step]]
    if (draws_itself(s[['fn']])) {
      type  <- sub("^plot_", "", s[['fn']][[1]])
      shows <- split_of(s[['fn']][[1]])[['plots']]
      plots[[length(plots) + 1]] <- c(
        list(step = step, type = type, fn = s[['fn']][[1]], kind = NULL, params = list()),
        if (type %in% names(shows)) list(split = c(
          list(shows = shows[[type]], describe = split_describe(shows[[type]], drawn = TRUE)),
          if (!is.null(split_descriptions[[type]])) list(describe_all = split_descriptions[[type]]) )) )
      next
    }
    every[[step]] <- vapply(step_choices(s), function (ch) ch[['id']], character(1))

    for (returns in step_returns(s)) for (type in union(unlist(returns[['plots']]), if (splitting) names(returns[['split']]))) {
      plot_fn <- paste0("plot_", type)
      kinds   <- mieco_entry(plot_fn)[['kinds']]
      kind    <- intersect(unlist(returns[['kind']]), names(kinds))
      if (length(kind) == 0) next
      params <- offered_params(kinds[[kind[[1]]]][['args']], fn = plot_fn)
      # atima's arrows, where the plot takes those `ord_biplot()` makes.
      # (Contours are of the samples: not of an ordination of subjects.)
      if (!is.null(arr <- arrows_arg(kinds[[kind[[1]]]][['args']]))) params <- c(params, arrows_controls(arr), if (!"ctf" %in% s[['fn']]) contours_control())
      # Of the arguments that only some methods' results use, a step of one
      # function has its own function's (no arrows on a Procrustes fit).
      if (is.null(step_selector(s)))
        params <- Filter(function (p) { of <- p[['methods']]; is.null(of) || any(s[['fn']] %in% as.character(unlist(of))) }, params)
      # Colours and symbols by the palette button, and switches of them (`R/aesthetics.R`).
      params <- aesthetic_controls(params, kinds[[kind[[1]]]][['args']])
      own    <- page_plot_defaults(def, step, type)
      for (arg in intersect(names(params), names(own))) params[[arg]][['default']] <- own[[arg]]
      for (arg in intersect(names(params), names(wired))) {
        params[[arg]][['default']] <- wired[[arg]]
        params[[arg]][['wired']]   <- TRUE
        params[[arg]][['wired_from']] <- attr(wired, "from")[[arg]]
      }
      params <- present_params(params)
      # The panels' own controls, where the plot shows a split result
      # (`R/split.R`); some plots are only a split result's.
      of     <- kinds[[kind[[1]]]]
      shared <- own[['shared_axes']] %||% of[['split']][['shared_axes']]
      split  <- if (splitting && type %in% names(returns[['split']])) c(
        list(shows = returns[['split']][[type]], describe = split_describe(returns[['split']][[type]], shared)),
        if (!is.null(split_descriptions[[type]])) list(describe_all = split_descriptions[[type]]) )
      if (!is.null(split)) {
        panels <- present_params(split_controls(of[['split']][['args']], identical(shared, "none")))
        for (arg in intersect(names(panels), names(own))) panels[[arg]][['default']] <- own[[arg]]
        params <- c(params, panels)
      }
      key <- paste(step, type)
      if (type %in% unlist(returns[['plots']])) offers[[key]] <- c(offers[[key]], returns[['methods']])
      if (!is.null(split)) splits[[key]] <- c(splits[[key]], returns[['methods']])
      for (arg in names(params)) takers[[key]][[arg]] <- c(takers[[key]][[arg]], returns[['methods']])
      have <- vapply(plots, function (p) paste(p[['step']], p[['type']]), character(1))
      if (key %in% have) {
        i     <- match(key, have)
        known <- vapply(plots[[i]][['params']], function (p) p[['name']], character(1))
        # A choice whose methods offer different values (the second model of
        # MaAsLin 3, prevalence, and of corncob, variability) offers all of
        # them, and says which are each method's (`choices_by`).
        for (j in seq_along(known)) {
          one <- plots[[i]][['params']][[j]]
          two <- params[[known[[j]]]]
          if (!identical(one[['type']], "choice") || !identical(two[['type']], "choice")) next
          if (is.null(one[['choices_by']]) && setequal(one[['choices']], two[['choices']])) next
          by <- function (p, methods) stats::setNames(rep(list(as.list(p[['choices']])), length(methods)), methods)
          one[['choices_by']] <- c(one[['choices_by']] %||% by(one, setdiff(as.character(takers[[key]][[known[[j]]]]), as.character(returns[['methods']]))),
                                   by(two, as.character(returns[['methods']])))
          one[['choices']]    <- as.list(unique(c(one[['choices']], two[['choices']])))
          one[['tip']]        <- "Which of the method's models the figure shows."
          plots[[i]][['params']][[j]] <- one
        }
        plots[[i]][['params']] <- c(plots[[i]][['params']], unname(params[setdiff(names(params), known)]))
        plots[[i]][['split']]  <- plots[[i]][['split']] %||% split
        next
      }
      plots[[length(plots) + 1]] <- c(
        list(step = step, type = type, fn = plot_fn, kind = kind[[1]], params = unname(params)),
        if (!is.null(split)) list(split = split),
        if (isTRUE(of[['split_only']])) list(split_only = TRUE) )
    }
  }

  for (i in seq_along(plots)) {
    key  <- paste(plots[[i]][['step']], plots[[i]][['type']])
    if (!is.null(plots[[i]][['split']]) && !setequal(splits[[key]], every[[plots[[i]][['step']]]])) plots[[i]][['split']][['methods']] <- as.list(unique(splits[[key]]))
    have <- unique(if (isTRUE(plots[[i]][['split_only']])) splits[[key]] else offers[[key]])
    if (length(have) == 0) next
    if (!setequal(have, every[[plots[[i]][['step']]]])) plots[[i]][['methods']] <- as.list(have)
    for (j in seq_along(plots[[i]][['params']])) {
      name <- plots[[i]][['params']][[j]][['name']]
      some <- unique(takers[[key]][[name]])
      # Only the results of the methods mieco names use it (its `methods`:
      # an ordination's biplot draws the constraints of a constrained one).
      only <- plots[[i]][['params']][[j]][['methods']]
      if (!is.null(only)) some <- intersect(some, as.character(unlist(only)))
      plots[[i]][['params']][[j]][['methods']] <- NULL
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

  def    <- page_def(id)
  second <- page_second(def)
  unmet  <- page_unmet(def, state, isTRUE(as.logical(summary[['tree']])))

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

  # What mieco says of each step with the page's default settings: the
  # choices the project's data rule out, and the method that runs. A step
  # that cannot be called so (a role it fixes is not set) is judged by
  # its choices alone.
  prep_state <- page_state(def, state)
  data       <- check_data(summary, prep_state, role_columns(def, state))
  # As the page opens: with no second project where it can do without one.
  opens      <- same_steps(second_def(def, isTRUE(second[['required']])), list(), wired)
  if (isTRUE(second[['required']])) data <- second_data(data)
  call_of    <- function (step) tryCatch(
    expr  = step_call(step, list(), wired, data, ctx, state),
    error = function (e) list(disabled = step_disabled(step, args_over(step[['defaults']], wired), data)) )
  calls <- lapply(opens[['chain']], call_of)
  plots <- plot_schemas(def, wired)
  # What each figure is for and how to read it, which the page shows above
  # it with the choices on screen put in (`R/plot-descriptions.R`).
  for (i in seq_along(plots)) {
    plots[[i]][['describe']]    <- plot_description(id, plots[[i]][['step']], plots[[i]][['type']])
    plots[[i]][['describe_by']] <- plot_descriptions_by(id, plots[[i]][['step']], plots[[i]][['type']])
  }

  # The columns atima chose for the user with the page's defaults: the
  # steps', and those of the result's first plot.
  first  <- Find(function (p) identical(p[['step']], def[['result']]), plots)
  shown  <- vapply(first[['params']] %||% list(), `[[`, "", "name")
  chosen <- c(
    unlist(recursive = FALSE, lapply(names(calls), function (name)
      chosen_columns(name, def[['chain']][[name]], wired, calls[[name]][['wired_here']], calls[[name]][['args']]))),
    chosen_columns("plot", NULL, wired, intersect(names(wired), shown), wired) )

  c(base, list(
    result      = def[['result']],
    draw        = as.list(def[['draw']]),
    prep        = def[['prep']],
    preparation = page_preparation_text(def, state),
    # What "auto" means for the rank here, and whether the page always uses
    # the features (the Preparation dialog).
    auto_rank   = unbox(page_auto_rank_name(def, summary)),
    rank_fixed  = unbox(identical(def[['rank']], "features")),
    rank_why    = if (!is.null(def[['rank_why']])) unbox(def[['rank_why']]),
    # Why the page does not use the preparation's filter of the taxa.
    all_taxa    = if (!is.null(def[['all_taxa']])) unbox(def[['all_taxa']]),
    preparation_short = page_preparation_short(def, state, sizes = prep_sizes(summary, prep_state)),
    preparation_facts = as.list(page_preparation_facts(def, state, sizes = prep_sizes(summary, prep_state))),
    steps       = said_orders(said_switches(unname(lapply(names(def[['chain']]), function (name) c(
      split_only_out(step_schema(name, def[['chain']][[name]], ctx, wired, calls[[name]]), def),
      list(unmet = step_unmet(def[['chain']][[name]], state, ctx[['tree']]), split = split_step_schema(def, name)) ))), data), data),
    plots       = said_plot_switches(contours_columns_in(arrows_ranks_in(plots, summary), summary, state)),
    chosen      = chosen,
    # What the page can be split by, and how (`R/split.R`).
    split       = split_schema(def, summary, data),
    # Whether a second project's table can, or must, be borrowed
    # (`R/second-project.R`).
    second      = if (!is.null(second)) list(steps = as.list(second[['steps']]), required = second[['required']], help = second_help(second)),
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


#' Is a page's rank atima's choice: none chosen for the project, nor for
#' the page (`override`)?
#' @noRd
page_rank_auto <- function (state, override = NULL) {
  isTRUE(attr(state, "rank_auto")) && length(override[['rank']]) == 0
}


#' The state in force on a page, its preparation the page's, saying
#' whether the rank is atima's (`rank_auto`), for the words about it.
#' @noRd
page_state <- function (def, state, override = NULL) {
  # Put in whole: a part the page does not use is not left over.
  out <- state
  out[['preparation']] <- page_preparation(def, state, override)
  # A page that always uses the features has no rank of atima's choosing.
  attr(out, "rank_auto") <- page_rank_auto(state, override) && !identical(def[['rank']], "features")
  out
}


#' What "auto" means for the rank on a page: the rank atima chose, or
#' ".otu", the features (`def$auto_rank`, `auto_rank()`).
#' @noRd
page_auto_rank_name <- function (def, summary) {
  r <- summary[['detected']][['rank']]
  if (identical(def[['rank']], "features")) return (".otu")
  if (identical(def[['auto_rank']], "features") || length(r) == 0) ".otu" else as.character(r)
}


#' The preparation line of a page: the shared preparation, or what the page
#' uses instead and why, or the user's override for the page.
#' @param override  A preparation the user chose for this page alone.
#' @noRd
page_preparation_text <- function (def, state, override = NULL) {

  text <- preparation_text(page_state(def, state, override), rank = !identical(def[['rank']], "features"))

  # A filter of the project's that the page does not use, and why.
  if (!is.null(def[['all_taxa']]) && prep_filters(state[['preparation']]))
    text <- paste0(text, ". The project's filter of the taxa is not used here. ", def[['all_taxa']])
  if (!is.null(override)) return (paste0(text, " (for this page only)"))
  if (!is.null(def[['prep']])) return (paste0(text, ". ", def[['prep']][['why']]))
  text
}


#' The same in two lines (`preparation_short()`), with the sizes a run
#' says, or those the main process knows exactly (`prep_sizes()`); "auto: "
#' where atima chose the depth (`page_auto_depth()`) or the page uses its
#' own instead of the shared one (`prep_instead()`).
#' @param sizes  `list(features, selected, kept)`, any of them `NULL`.
#' @noRd
page_preparation_short <- function (def, state, override = NULL, sizes = list()) {
  auto <- page_auto_depth(def, state, override) || (is.null(override[['depth']]) && !is.null(def[['prep']][['depth']]))
  ps <- page_state(def, state, override)
  preparation_short(ps[['preparation']], ps, sizes, auto = auto)
}


#' The same as a list of exact facts, for the box's tooltip
#' (`preparation_facts()`).
#' @noRd
page_preparation_facts <- function (def, state, override = NULL, sizes = list()) {
  own <- if (is.null(override[['depth']]) && !is.null(def[['prep']][['depth']])) def[['prep']]
  preparation_facts(page_preparation(def, state, override), state, sizes, auto = page_auto_depth(def, state, override),
                    own = own, shared = state[['preparation']], override = override, rank_shown = !identical(def[['rank']], "features"))
}


#' The sizes of a page's prepared table that the main process knows exactly
#' (`kept_by()`): the samples the preparation selects by their metadata,
#' when it selects them by one column at most; the samples rarefying keeps
#' and the features, when it keeps every sample and none is left out.
#' @noRd
prep_sizes <- function (summary, state) {
  kept <- kept_by(summary, state)
  by   <- kept[['by']]
  sel  <- if (length(by) == 0) summary[['n_samples']]
          else if (length(by) == 1) {
            k <- kept_counts(by, summary_fields(summary)[[by]], state, list(known = TRUE, by = by))
            if (!is.null(k)) sum(k[['n']]) + k[['n_missing']]
          }
  rank <- state[['preparation']][['rank']] %||% ".otu"
  # Without rarefying, the samples are those selected; rarefying that
  # keeps every one leaves them all.
  list(
    start    = as.numeric(summary[['n_samples']]),
    selected = if (length(sel) == 1) as.numeric(sel),
    kept     = if (length(sel) == 1 && (!isTRUE(kept[['rarefied']]) || isTRUE(kept[['known']]))) as.numeric(sel),
    features = if (isTRUE(kept[['known']]) && length(by) == 0 && !isTRUE(kept[['rarefied']]) && !prep_filters(state[['preparation']]))
      as.numeric(summary[['n_taxa']][[rank]]) )
}


#' What stands in for another step's result in `mieco_resolve()`: distances
#' where the argument takes them (`mantel_correlogram()`'s `y`), else a value
#' per sample.
#' @noRd
input_stand_in <- function (fn, arg, n) {
  p <- Find(function (p) identical(p[['name']], arg), mieco_entry(fn)[['params']])
  if ("dist" %in% c(p[['type']], p[['forms']])) structure(0, Size = 2L, class = "dist") else numeric(n)
}


#' Is the rarefying depth a page uses atima's choice: the project's default
#' (a depth that keeps most samples, `state_default_depth()`), which the
#' user did not choose for the project or for the page?
#' @noRd
page_auto_depth <- function (def, state, override = NULL) {
  is.null(override[['depth']]) && is.null(def[['prep']][['depth']]) && isTRUE(attr(state, "depth_auto")) &&
    identical(page_preparation(def, state, override)[['depth']][['route']], "rarefy")
}


#' A preparation without the mark that the user chose its depth
#' (`depth_is_default()`), which the state keeps: the preparation in force
#' is the same either way.
#' @noRd
prep_unmarked <- function (prep) {
  if (is.list(prep[['depth']])) prep[['depth']][['chosen']] <- NULL
  prep
}


#' The preparation a page uses: the shared one, with the page's own
#' replacements (`prep_instead()`), or with the parts of it the user chose
#' for this page alone.
#' @noRd
page_preparation <- function (def, state, override = NULL) {
  prep <- prep_unmarked(state[['preparation']])
  # The rank atima chose gives way to the features on a page whose own
  # choice that is (`def$auto_rank`); a diversity page always uses them
  # (`def$rank`).
  if (identical(def[['rank']], "features") || (page_rank_auto(state, override) && identical(def[['auto_rank']], "features")))
    prep['rank'] <- list(NULL)
  if (!is.null(def[['prep']][['controls']])) prep[['controls']] <- def[['prep']][['controls']]
  # A page about the samples some roles name (`prep_only()`).
  if (!is.null(only <- prep_only(def[['prep']][['only']], state))) prep[['only']] <- only
  # A page that needs the rare taxa never filters them (`def$all_taxa`).
  if (!is.null(def[['all_taxa']])) { prep[['filter']] <- NULL; override[['filter']] <- NULL }
  if (is.null(override)) {
    if (!is.null(def[['prep']][['depth']])) prep[['depth']] <- def[['prep']][['depth']]
    return (prep)
  }
  for (key in names(override)) {
    # A page's rank: ".otu", the features as uploaded; none, the shared one.
    if (identical(key, "rank")) {
      if (length(override[['rank']]) > 0) prep['rank'] <- list(if (identical(override[['rank']], ".otu")) NULL else override[['rank']])
      next
    }
    prep[key] <- list(override[[key]])
  }
  prep
}


#______________________________________________________________________________
#' What `mieco::mieco_resolve()` needs to know about a project
#' (`mieco::mieco_data()` has the fields), as far as the main process knows
#' it exactly for the preparation in force (`kept_by()`): a fact it does
#' not know is left out, and mieco takes a need or a condition about it to
#' hold, so that no choice is ruled out on a guess; the worker judges again
#' with what it prepared (`work_page_run()`). Always: the columns, with the
#' classes the user confirmed and without those to ignore; the ranks of the
#' taxonomy that can group the features (`taxonomy_ranks()`); whether there
#' is a tree; what the table holds, from the data type. Where known:
#'
#'  * a categorical column's levels among the samples kept: when the samples
#'    are chosen by this column alone or by none, and rarefying keeps a
#'    sample of each of them (its deepest sample's reads, `depth_max`);
#'  * the samples of each level and those without a value (`n`,
#'    `n_missing`), and a numeric column's distinct values (`n_distinct`):
#'    when no sample is left out but by this column (`kept_counts()`);
#'  * the columns that are the same in all the samples of each of a column's
#'    values (`constant`: each subject's treatment), when every sample is
#'    kept: among fewer samples, more columns may be;
#'  * the number of samples: when that is known of the column they are
#'    chosen by, or no sample is left out;
#'  * the features and their number: when no sample is left out and the
#'    counts are not rarefied (rarefying and leaving samples out can leave a
#'    feature with no reads) nor the taxa filtered, at the preparation's rank
#'    (`n_taxa`).
#'
#' The project's features at the rank and its number of samples, known or
#' not, are the attributes `features` and `n_samples`, for the stand-ins of
#' what the worker works out or takes from another step; and what is known
#' of the order of each column's levels, `orders` (`level_orders()`).
#' @param made  The columns a page makes from the roles (`role_columns()`):
#'              a flag is a column of `FALSE` and `TRUE`.
#' @noRd
check_data <- function (summary, state, made = list()) {

  fields  <- summary_fields(summary)
  classes <- state[['columns']] %||% list()
  kept    <- kept_by(summary, state)
  # Named even when empty: a project with no metadata, or none that is
  # not ignored, has no columns, which mieco reads from `{}`.
  columns <- structure(list(), names = character(0))

  for (name in setdiff(names(fields), ".sample")) {
    f     <- fields[[name]]
    class <- classes[[name]] %||% as.character(f[['class']])
    if (identical(class, "ignore")) next
    # A numeric column taken as categorical has levels the summary does not
    # list: they are not known.
    lev <- if (identical(class, "categorical") && identical(f[['class']], "categorical")) kept_levels_known(name, f, state, kept)
    columns[[name]] <- c(
      list(class = class),
      if (!is.null(lev)) list(levels = lev),
      if (identical(class, f[['class']])) kept_counts(name, f, state, kept),
      # (Whether a column a page makes is one of them is not known: it is
      # taken for one, as mieco takes what it is not told of to hold.)
      if (isTRUE(kept[['known']]) && length(kept[['by']]) == 0 && !is.null(f[['constant']]))
        list(constant = c(as.character(unlist(f[['constant']])), names(made))) )
  }
  for (name in names(made))
    columns[[name]] <- list(class = "categorical", levels = if (identical(made[[name]][['made']], "flag")) c("FALSE", "TRUE") else made[[name]][['levels']])

  rank     <- state[['preparation']][['rank']] %||% ".otu"
  n        <- kept[['n_samples']]
  values   <- as.character(state[['data_type']] %||% NA)
  features <- as.character(unlist(summary[['taxa']][[rank]]))
  n_feat   <- summary[['n_taxa']][[rank]]
  exact    <- isTRUE(kept[['known']]) && length(kept[['by']]) == 0 && !isTRUE(kept[['rarefied']]) && length(n_feat) == 1 &&
    !prep_filters(state[['preparation']])

  structure(
    c(
      list(
        columns = columns,
        ranks   = taxonomy_ranks(summary[['ranks']], rank),
        # The features summed to a rank are not the tree's tips: that
        # table has no tree (`prepare_table()`). A rank of atima's choosing
        # gives way to the features where a method needs the tree
        # (`request_needs_tree()`), so the tree is there for those.
        tree    = isTRUE(as.logical(summary[['tree']])) && (identical(rank, ".otu") || isTRUE(attr(state, "rank_auto"))) ),
      if (exact) list(features = features, n_features = as.integer(n_feat)),
      if (length(n) == 1 && !is.na(n)) list(n_samples = as.integer(n)),
      if (values %in% c("counts", "proportions", "abundances")) list(values = values) ),
    features = features, n_samples = summary[['n_samples']], rank = rank,
    rank_auto = isTRUE(attr(state, "rank_auto")),
    orders    = level_orders(summary, classes, made) )
}


#' Which samples a preparation keeps, as far as the main process can know
#' without the metadata: it can when they are chosen by one column at most
#' (the samples to keep, the controls left out), and rarefying keeps every
#' sample (each has at least the depth: the summary's `depths`).
#' @return `list(known, by, n_samples, rarefied, depth)`: `known`, whether
#'         the samples of each level can be counted; `by`, the columns the
#'         samples are chosen by; `n_samples`, how many are kept, where
#'         known; `rarefied`, whether the counts are rarefied, to `depth`.
#' @noRd
kept_by <- function (summary, state) {

  prep    <- state[['preparation']]
  by      <- names(Filter(function (v) length(v) > 0, prep[['samples']] %||% list()))
  control <- state[['roles']][['control']]
  if (length(control) > 0 && !identical(prep[['controls']], "keep")) by <- union(by, as.character(control[['column']]))
  # The samples some roles name, of any of their columns: not counted here.
  if (!is.null(prep[['only']])) by <- union(c(".only", names(prep[['only']])), by)

  depth    <- prep[['depth']]
  rarefied <- identical(depth[['route']], "rarefy")
  depths   <- as.numeric(unlist(summary[['depths']]))
  all_in   <- !rarefied || (length(depths) > 0 && min(depths) >= as.numeric(depth[['depth']] %||% Inf))
  base     <- list(by = by, rarefied = rarefied, depth = if (rarefied) as.numeric(depth[['depth']]))

  if (length(by) > 1 || !all_in) return (c(list(known = FALSE), base))
  if (length(by) == 0) return (c(list(known = TRUE, n_samples = summary[['n_samples']]), base))
  # A range of a numeric column: its samples are not counted by value.
  if (identical(prep_condition(prep[['samples']][[by]] %||% list())[['kind']], "range")) return (c(list(known = FALSE), base))

  f <- summary_fields(summary)[[by]]
  k <- kept_counts(by, f, state, c(list(known = TRUE), base))
  c(list(known = TRUE, n_samples = if (!is.null(k)) sum(k[['n']]) + k[['n_missing']]), base)
}


#' A categorical column's levels among the samples a preparation keeps,
#' where the main process knows them exactly: when the samples are chosen
#' by this column alone or by none (`kept_levels()`), and, if rarefying
#' leaves samples out, by the reads of each level's deepest sample. `NULL`
#' otherwise.
#' @param kept  From `kept_by()`.
#' @noRd
kept_levels_known <- function (name, field, state, kept) {
  if (length(kept[['by']]) > 1 || (length(kept[['by']]) == 1 && !identical(kept[['by']], name))) return (NULL)
  levels <- kept_levels(name, field, state)
  if (isTRUE(kept[['known']]) || !isTRUE(kept[['rarefied']])) return (levels)
  deepest <- as.numeric(unlist(field[['depth_max']]))
  all     <- as.character(unlist(field[['levels']]))
  if (length(deepest) != length(all) || anyNA(deepest)) return (NULL)
  intersect(levels, all[deepest >= kept[['depth']]])
}


#' The samples of each of a column's levels among those a preparation
#' keeps (`n`, in the order of `kept_levels()`), and those without a value
#' (`n_missing`), where the main process can know them (`kept_by()`): of
#' the column the samples are chosen by, or of any column when none is; of
#' a numeric column, those without a value and its distinct values
#' (`n_distinct`), when every sample is kept.
#' `NULL` otherwise, and for a summary made before they were counted.
#' @param field  The column's field of the summary.
#' @param kept   From `kept_by()`.
#' @noRd
kept_counts <- function (name, field, state, kept) {

  miss <- field[['n_missing']]
  if (!isTRUE(kept[['known']]) || is.null(miss) || (length(kept[['by']]) == 1 && !identical(kept[['by']], name)))
    return (NULL)
  # A numeric column's distinct values are known only of all the samples.
  if (!identical(as.character(field[['class']]), "categorical"))
    return (c(
      list(n_missing = as.numeric(miss)),
      if (length(kept[['by']]) == 0 && !is.null(field[['n_distinct']])) list(n_distinct = as.numeric(field[['n_distinct']])) ))

  n <- as.numeric(unlist(field[['n']]))
  levels <- as.character(unlist(field[['levels']]))
  if (length(n) != length(levels)) return (NULL)

  keep <- kept_levels(name, field, state)
  # Samples without a value are not among those kept by their value, but
  # are among those an inverted list keeps (`prep_keep_drop()`).
  cond <- state[['preparation']][['samples']][[name]]
  if (length(cond) > 0 && !prep_condition(cond)[['invert']]) miss <- 0
  list(n = n[match(keep, levels)], n_missing = as.numeric(miss))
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
  if (length(keep) > 0) {
    cond   <- prep_condition(keep)
    if (identical(cond[['kind']], "levels"))
      levels <- if (cond[['invert']]) setdiff(levels, cond[['values']]) else intersect(levels, cond[['values']])
  }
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


#______________________________________________________________________________
#' Check a page request against the registry, mieco's descriptions and the
#' project, before any worker is used.
#'
#' @param id       The page's id.
#' @param request  `list(steps = list(<step> = <args> | NULL), plot =
#'                 list(step, type, args), preparation, second, split)`. A step's args name its
#'                 arguments as mieco does, the method among them; an
#'                 optional step that is `NULL`, `FALSE` or left out is not
#'                 run, unless the page switches it on when it opens (its
#'                 `on`) and the request leaves it out. `plot` and `preparation` may be left out: the
#'                 result's default plot, and the shared preparation.
#'                 `second` names a second project to borrow the table of
#'                 (`R/second-project.R`), on a page that takes one; `split`,
#'                 a column to run its analyses within each level of
#'                 (`R/split.R`).
#' @param summary  The project's summary.
#' @param state    The project's state in force.
#' @return `list(steps, needed, plot, preparation, made, chosen)`: for each
#'         step that is on, `list(fn, args)` with the arguments as mieco
#'         reads them (defaults from the registry and from the roles filled
#'         in); the steps to run, in order; the plot `list(step, type, fn,
#'         kind, args)`; the user's override of the preparation, or `NULL`;
#'         the columns made from the roles (`role_columns()`) or put in
#'         order for a step (`order_columns()`); and the
#'         columns atima chose for the user (`chosen_columns()`). Or, when the
#'         controls are not yet enough to run the page, `list(needs,
#'         preparation, made)`: what to set, as `need_entry()` has it.
#' @noRd
check_page_request <- function (id, request, summary, state) {

  x           <- page_request_setup(id, request, summary, state)
  def         <- x[['def']]
  preparation <- x[['preparation']]
  ctx         <- x[['ctx']]
  wired       <- x[['wired']]
  made        <- x[['made']]
  data        <- x[['data']]

  # What the controls still need, by step (`R/needs.R`): a step that needs
  # something is not checked further, nor is the plot.
  needs <- list()

  check_one <- function (name, given) {
    if (!is.null(why <- step_unmet(def[['chain']][[name]], state, x[['tree']])))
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
    given <- request_step_args(def[['chain']][[name]], name, x[['steps']][[name]])
    if (!is.null(given)) out[[name]] <- check_one(name, given)
  }

  fns    <- lapply(out, function (s) s[['fn']])
  needed <- page_needed(def, on = intersect(names(out), names(Filter(function (s) s[['optional']], def[['chain']]))), fns = fns)

  for (name in needed)
    if (is.null(out[[name]])) out[[name]] <- check_one(name, list())

  if (length(needs) == 0 && !is.null(none <- split_none_need(x[['split']], out[needed])))
    needs <- list(need_entry(def, def[['result']], none))
  if (length(needs) > 0)
    return (list(needs = needs_once(needs_no_metadata(needs, data)), preparation = preparation, made = made))

  plot <- tryCatch(
    expr = check_plot(def, out[needed], request[['plot']], wired, data, state),
    atima_needs = function (e) {
      needs <<- lapply(e[['needs']], function (n) need_entry(def, "plot", n))
      NULL
    })
  if (length(needs) > 0)
    return (list(needs = needs_no_metadata(needs, data), preparation = preparation, made = made))

  # The columns atima chose for the user, which the page asks to confirm.
  chosen <- c(
    unlist(recursive = FALSE, lapply(needed, function (name)
      chosen_columns(name, def[['chain']][[name]], wired, out[[name]][['wired_here']], out[[name]][['args']]))),
    chosen_columns("plot", NULL, wired, plot[['wired_here']], plot[['args']]) )

  c(
    list(
      steps       = out[needed],
      needed      = needed,
      plot        = plot,
      preparation = preparation,
      second      = x[['second']],
      split       = x[['split']],
      made        = c(made, order_columns(out[needed])),
      chosen      = chosen ),
    # A rank of atima's choosing gives way to the features themselves where
    # a step needs the tree's tips (UniFrac, Faith's PD, ...): a table summed
    # to a rank has no tree. So does a step the page says needs the tree
    # (`step(needs = page_needs(tree = TRUE))`), where mieco's description
    # does not say so, since another argument could stand for it
    # (`phylo_signal()`'s `taxa_dm`, which no page offers).
    if (isTRUE(attr(x[['prep_state']], "rank_auto")) &&
        (request_needs_tree(c(out[needed], list(plot))) || any(vapply(needed, function (name) isTRUE(def[['chain']][[name]][['needs']][['tree']]), logical(1)))))
      list(tree_rank = TRUE) )
}


#' Does a request need the features as uploaded: a step (or the plot) whose
#' function needs a tree, or that is given a choice that does (mieco's
#' `needs`), or LEfSe testing every clade (its `taxonomy` switch, which
#' sums the features itself)?
#' @param steps  Checked steps (and the plot): `list(fn, args)` each.
#' @noRd
request_needs_tree <- function (steps) {
  needs <- function (x) isTRUE(as.logical(x[['needs']][['tree']] %||% FALSE))
  for (s in steps) {
    fn <- s[['fn']]
    if (!is_scalar_character(fn)) next
    if (isTRUE(s[['args']][['taxonomy']])) return (TRUE)
    entry <- tryCatch(mieco_entry(fn), error = function (e) NULL)
    if (is.null(entry)) next
    if (needs(entry)) return (TRUE)
    params <- c(entry[['params']], unlist(lapply(entry[['kinds']], function (k) k[['args']]), recursive = FALSE))
    for (p in params) {
      v <- s[['args']][[p[['name']]]]
      if (!is.list(p[['choices']]) || length(v) == 0) next
      hit <- Filter(function (ch) is.list(ch) && needs(ch) && as.character(ch[['id']] %||% "") %in% as.character(unlist(v)), p[['choices']])
      if (length(hit) > 0) return (TRUE)
    }
  }
  FALSE
}


#' The parts of a page request that every check of it reads, the request's
#' shape checked: the page, the steps' arguments, the preparation, and what
#' the project's data say (`check_data()`).
#' @return `list(def, second, split, steps, preparation, prep_state, ctx, wired,
#'         made, plot, data, tree)`.
#' @noRd
page_request_setup <- function (id, request, summary, state) {

  def <- page_def(id)
  if (is.null(def[['chain']])) stop("names a page that is not built yet")

  if (!is.null(why <- page_unmet(def, state, isTRUE(as.logical(summary[['tree']])))))
    stop("cannot be run for this project. ", why)

  if (is.null(request)) request <- list()
  if (!is.list(request) || is.data.frame(request) || (length(request) > 0 && is.null(names(request))))
    stop("must be a set of named parts")
  unknown <- setdiff(names(request), c("steps", "plot", "preparation", "second", "split"))
  if (length(unknown) > 0) stop("has an unknown part '", log_truncate(unknown[[1]], 40L), "'")

  # With a second project's table, or where the page needs one, the steps
  # that take it are given nothing else for it. Whether the caller can open
  # the project is `second_open()`'s to say.
  second   <- check_second(def, request[['second']])
  borrowed <- !is.null(second) || isTRUE(page_second(def)[['required']])
  def      <- second_def(def, borrowed)

  steps <- request[['steps']] %||% list()
  if (!is.list(steps) || (length(steps) > 0 && is.null(names(steps)))) stop("must name each step's arguments")
  if (borrowed) steps <- second_steps(def, steps)
  steps   <- shared_columns(def, steps)
  unknown <- setdiff(names(steps), names(def[['chain']]))
  if (length(unknown) > 0) stop("names a step, '", log_truncate(unknown[[1]], 40L), "', that this page does not have")

  preparation <- NULL
  if (!is.null(request[['preparation']]))
    preparation <- check_preparation(request[['preparation']], summary, state[['data_type']])
  # A rank named for a page that always uses the features (older settings,
  # a bookmark, a tool) is left out, not refused: the result says what ran.
  if (identical(def[['rank']], "features") && !is.null(preparation[['rank']])) {
    preparation[['rank']] <- NULL
    if (length(preparation[['depth']]) == 0 && length(preparation[['samples']]) == 0 && length(preparation[['filter']]) == 0) preparation <- NULL
  }
  # So is a filter for a page that uses every taxon.
  if (!is.null(def[['all_taxa']]) && !is.null(preparation[['filter']])) {
    preparation[['filter']] <- NULL
    if (length(preparation[['depth']]) == 0 && length(preparation[['samples']]) == 0 && length(preparation[['rank']]) == 0) preparation <- NULL
  }

  # The rank is atima's (`auto_rank()`) unless the page or the project chose one.
  prep_state <- page_state(def, state, preparation)
  made       <- role_columns(def, state)
  data       <- check_data(summary, prep_state, made)
  if (borrowed) data <- second_data(data)
  wired      <- wired_defaults(def[['wired']], state)
  def        <- same_steps(def, steps, wired)
  # The steps that the page's split splits, of those that are on.
  split      <- check_split(def, request[['split']])
  on         <- Filter(function (name) !is.null(request_step_args(def[['chain']][[name]], name, steps[[name]])), names(def[['chain']]))
  def        <- split_def(def, split, on)

  list(
    def         = def,
    second      = second,
    split       = split,
    steps       = steps,
    preparation = preparation,
    prep_state  = prep_state,
    ctx         = page_choice_context(def, summary, prep_state, preparation),
    wired       = wired,
    made        = made,
    plot        = request[['plot']],
    data        = data,
    tree        = isTRUE(as.logical(summary[['tree']])) )
}


#' Columns a step takes from another step's choice when it is given none of
#' its own (`step(columns = list(y = list(from = "cross")))`).
#' @param steps  A request's steps, as sent.
#' @noRd
shared_columns <- function (def, steps) {
  for (name in intersect(names(steps), names(def[['chain']]))) {
    if (isFALSE(steps[[name]]) || is.null(steps[[name]])) next
    columns <- def[['chain']][[name]][['columns']]
    for (arg in names(columns)) {
      from  <- columns[[arg]][['from']]
      given <- if (is.list(steps[[name]])) steps[[name]] else list()
      if (is.null(from) || length(given[[arg]]) > 0 || !is.list(steps[[from]])) next
      given[[arg]]  <- steps[[from]][[arg]]
      steps[[name]] <- given
    }
  }
  steps
}


#' A step's arguments as a request gives them: `NULL` for an optional step
#' that is off, else a named list.
#' @noRd
request_step_args <- function (step, name, given) {
  if (step[['optional']] && ((is.null(given) && !step[['on']]) || isFALSE(given))) return (NULL)
  if (is.null(given) || isTRUE(given)) given <- list()
  if (!is.list(given) || (length(given) > 0 && is.null(names(given))))
    stop("must give step '", name, "' its arguments by name")
  tryCatch(arg_names_checked(given), error = function (e) stop("has a problem in step '", name, "': it ", conditionMessage(e), call. = FALSE))
}


#______________________________________________________________________________
#' What mieco says of a page's controls for some settings, without running
#' anything: for each step that runs and for the plot, which controls are in
#' force and which are required now, why a control has no effect, why each
#' of a step's choices cannot be used, and what the settings still need.
#' The browser asks for it as the user changes a control
#' (`/api/page/resolve`), and shows it (`js/schema.js`); its own reading of
#' the controls' `when` is only for the moment before the answer comes.
#'
#' A value given to a control that is not in force is left out, as the
#' browser leaves it out of a run (`stepArgs()` in `js/schema.js`).
#'
#' @param id, request, summary, state  As for `check_page_request()`.
#' @return `list(steps, plot, needs, split)`: `steps`, by name, for each step that
#'         is on, `list(method, params, choices)`: the method that runs
#'         (`NULL` without a selector), each control's `list(active, why,
#'         required, takes)` by argument (`takes`, of a model not given that
#'         stands for columns: which, `columns_taken()`), and by control, then by choice, why it
#'         cannot be used: every choice of the selector (`NULL` if it can
#'         be), and of the other controls those a rule refuses with the
#'         other settings (`ruled_choices()`); `plot`, `list(step, type,
#'         params, choices)` for the plot asked for (or the result's
#'         default), or `NULL`; `needs`, what the settings still need, as a run answers
#'         it (`need_entry()`), for the steps the page runs; `split`, of a
#'         page that is split, the tests it shows that adjust within each level
#'         whatever is asked (`split_own_adjust()`), or `NULL`; `notes`, what the
#'         data say of settings that can run (`split_notes()`).
#' @noRd
page_resolve <- function (id, request, summary, state) {

  x     <- page_request_setup(id, request, summary, state)
  def   <- x[['def']]
  out   <- list()
  calls <- list()
  needs <- list()
  state_of <- function (params, by = NULL) lapply(params, function (p) c(
    list(active = isTRUE(p[['active']]), why = p[['why']], required = isTRUE(p[['required']])),
    list(takes = columns_taken(p[['default_columns']], by))))

  for (name in names(def[['chain']])) {

    step  <- def[['chain']][[name]]
    given <- request_step_args(step, name, x[['steps']][[name]])
    if (is.null(given) || !is.null(step_unmet(step, state, x[['tree']]))) next

    call_with <- function (given) tryCatch(
      expr          = step_call(step, given, x[['wired']], x[['data']], x[['ctx']], state),
      atima_refused = identity,
      error         = function (e) stop(call. = FALSE, sprintf("has a problem in step '%s': %s", name, plain_message(e))) )
    call <- call_with(given)

    # What cannot go to mieco (`mieco_args()`) is said at its control, and
    # the rest is judged without it. (One not given is a role's or the
    # page's: there is nothing to judge without it.)
    while (inherits(call, "atima_refused")) {
      needs <- c(needs, lapply(call[['needs']], function (n) need_entry(def, name, n)))
      arg   <- call[['needs']][[1]][['param']]
      if (!arg %in% names(given)) break
      given <- given[setdiff(names(given), arg)]
      call  <- call_with(given)
    }
    if (inherits(call, "atima_refused")) next

    # A value given where it has no effect is left out, as the browser
    # leaves it out of a run.
    idle <- intersect(setdiff(names(given), call[['sel']]), names(Filter(function (p) isFALSE(p[['active']]), call[['resolved']][['params']])))
    if (length(idle) > 0) call <- call_with(given[setdiff(names(given), idle)])
    calls[[name]] <- call

    sel <- step_selector(step)
    out[[name]] <- list(
      method  = call[['id']],
      params  = state_of(call[['resolved']][['params']][intersect(names(call[['resolved']][['params']]), call[['shown']])], call[['split']][['by']]),
      choices = c(
        if (!is.null(sel)) stats::setNames(list(call[['disabled']]), sel),
        ruled_choices(call[['resolved']][['choices']], setdiff(call[['shown']], sel)) ) )
  }

  # What the steps that run still need, then the plot's.
  needed <- page_needed(def, on = intersect(names(calls), names(Filter(function (s) s[['optional']], def[['chain']]))),
                        fns = lapply(calls, function (s) s[['fn']]))
  for (name in intersect(needed, names(calls))) {
    found <- tryCatch(step_needs(def[['chain']][[name]], calls[[name]]), error = function (e) list(list(message = plain_message(e))))
    if (!is.null(why <- calls[[name]][['unavailable']])) found <- c(found, list(list(param = calls[[name]][['sel']], message = why)))
    needs <- c(needs, lapply(found, function (n) need_entry(def, name, n)))
  }

  plot <- NULL
  if (all(needed %in% names(calls))) {
    judged <- tryCatch(
      expr          = check_plot(def, calls[needed], x[['plot']], x[['wired']], x[['data']], state, judged = TRUE),
      atima_refused = function (e) { needs <<- c(needs, lapply(e[['needs']], function (n) need_entry(def, "plot", n))); NULL },
      error         = function (e) NULL )
    if (!is.null(judged)) {
      plot  <- list(step = judged[['step']], type = judged[['type']], params = state_of(judged[['resolved']][['params']]),
                    choices = ruled_choices(judged[['resolved']][['choices']], names(judged[['resolved']][['params']])))
      needs <- c(needs, lapply(judged[['needs']], function (n) need_entry(def, "plot", n)))
    }
  }

  if (length(needs) == 0 && !is.null(none <- split_none_need(x[['split']], calls[intersect(needed, names(calls))])))
    needs <- list(need_entry(def, def[['result']], none))

  list(steps = out, plot = plot, needs = needs_once(needs_no_metadata(needs, x[['data']])),
       split = split_own_adjust(def, calls[intersect(intersect(needed, names(calls)), def[['draw']])]),
       notes = split_notes(def, calls[intersect(needed, names(calls))]))
}


#' The columns that a model stands for when none is given (mieco's
#' `default_columns`: every one that can say something about the samples), and
#' why it leaves the others out, for the control to say.
#' @param x   `list(columns, left_out)`, from `mieco_resolve()`; or `NULL`.
#' @param by  The column the step is split by, which has one value in each level.
#' @return `list(columns, left_out)`, `left_out` a list of `list(name, why)`; or `NULL`.
#' @noRd
columns_taken <- function (x, by = NULL) {
  if (is.null(x)) return (NULL)
  left <- as.list(x[['left_out']])
  if (!is.null(by) && by %in% x[['columns']]) left[[by]] <- "one value in each level"
  list(columns  = as.list(setdiff(as.character(x[['columns']]), names(left))),
       left_out = unname(lapply(names(left), function (n) list(name = n, why = left[[n]]))))
}


#' The choices of controls that mieco rules out with the other settings
#' (`mieco_resolve()`'s `choices`), for the controls the page shows: by
#' control, then by choice, the reason. The choices it allows are left out.
#' @noRd
ruled_choices <- function (choices, shown) {
  out <- lapply(choices[intersect(names(choices), shown)], function (m) Filter(is_scalar_character, m))
  Filter(function (m) length(m) > 0, out)
}


#' Sets of arguments put together, a later set's value of an argument in
#' place of an earlier one's (a value that is itself a list too, unlike
#' `utils::modifyList()`).
#' @noRd
args_over <- function (...) {
  out <- list()
  for (x in list(...)) for (name in names(x)) out[name] <- list(x[[name]])
  out
}


#' The arguments of a step as given, a model offered as a choice of columns
#' (`step(columns)`) as a model of their terms (mieco's parts of a model,
#' which `mieco_resolve()` takes where the names alone are refused, although
#' the function takes them). A model's text (an app's) is left as it is, for
#' `mieco_args()` to check. An argument that mieco takes as columns is their
#' names; none chosen is the argument left out.
#' @noRd
columns_not_model <- function (step, given) {
  named <- unlist(lapply(step[['fn']], function (f)
    vapply(Filter(function (p) identical(p[['type']], "columns"), mieco_entry(f)[['params']]), `[[`, "", "name")))
  for (arg in intersect(names(given), names(step[['columns']]))) {
    v <- given[[arg]]
    if (arg %in% named) {
      given[[arg]] <- if (length(v) > 0) v
      next
    }
    if ((is.list(v) && is.null(names(v))) || (is.character(v) && !any(grepl("~", v, fixed = TRUE))))
      given[arg] <- list(if (length(v) > 0) list(terms = as.character(unlist(v))))
  }
  given
}


#______________________________________________________________________________
#' A step's call as mieco judges it, for the controls' settings: the
#' function that runs and the method it runs, the arguments as the page
#' makes them (atima's defaults, the roles', the user's; the design
#' finished for the method, `finish_design()`; the values the step fixes),
#' and what `mieco::mieco_resolve()` says of them. Both the check of a run
#' (`check_step()`) and the controls' state (`page_resolve()`) read it.
#'
#' A default (atima's or the roles') that mieco says has no effect with
#' the other arguments is left out (the groups of a method with no model of
#' the samples, `groups` of `hill_extrapolation()` without `incidence`): it
#' is the user's to set with the roles, not a setting of this call. When
#' the user did not choose the method and the default is one the data rule
#' out, the first the data allow is the default (`usable_default()`).
#'
#' (An argument that is another step's, `same_as()`, has its value here:
#' `same_steps()`.)
#'
#' @param given  The arguments the user gave.
#' @return `list(fn, own, sel, id, choice, args, given, shown, order, fixed,
#'         r_only, stand, derive, resolved, disabled, withhold, wired_here,
#'         unavailable, dropped, split)`: the
#'         function that runs; the function of the method it runs (`NA` or
#'         `NULL` where there is none); the selector, the method's id and
#'         registry row; the arguments without the stand-ins (`stand`) that
#'         mieco was given for what only the worker knows; the arguments
#'         the page shows as controls; for a method that tests one, the
#'         order of its groups (`step_order()`); the step's fixed values and
#'         those of them only R gives; the arguments worked out from another step
#'         (`derive`); `mieco_resolve()`'s answer; why each of the step's
#'         choices cannot be used (`step_disabled()`); and why the step's
#'         own function cannot run the method chosen (`step(unavailable)`);
#'         and the controls whose value given was not one they offer, left
#'         out (`unoffered()`); and how the page's split splits it
#'         (`split_call()`), or `NULL`.
#' @noRd
step_call <- function (step, given, wired, data, ctx, state = list()) {

  fn  <- step[['fn']][[1]]
  sel <- step_selector(step)
  fns <- fn_selected(step)
  # A step about the second project's table alone: what is known of this
  # project's features says nothing of it.
  if (second_alone(step)) data <- second_data(data, alone = TRUE)

  # A column split by is no covariate from the roles: it has one value in
  # each level (`R/split.R`).
  roles  <- wired[['given']]
  wired  <- split_wired(wired, step[['split']], step[['split_without']])

  given  <- renamed_args(given, unique(unlist(lapply(step[['fn']], function (f) names(formals(getExportedValue("mieco", f)))))))
  # The order of the groups' levels is atima's (`R/level-order.R`).
  order_given <- given[[level_order_param]]
  given[[level_order_param]] <- NULL
  with_order  <- function (given) { if (length(order_given) > 0) given[[level_order_param]] <- order_given; given }
  # A switch is not mieco's to judge: atima passes it (`check_step()`).
  given  <- given[setdiff(names(given), switch_names())]
  # What it may say, before anything reads it: atima's own code does, too
  # (`finish_design()`, `ordered_column()`).
  given  <- mieco_args(columns_not_model(step, given), columns_known(data[['columns']]))
  if (any(split_params %in% names(given))) stop("is split with the page, not in a step: give the request's `split` (`by`, a column's name)")
  hidden <- intersect(names(given), c(page_hidden, step[['hide']], names(step[['fixed']])))
  if (length(hidden) > 0) stop("`", hidden[[1]], "` is not an argument this page offers")

  # With atima's choice of function, the arguments are the chosen one's: the
  # default, unless the data rule it out.
  if (fns) {
    pick <- given[[sel]]
    if (is.null(pick)) {
      base <- args_over(step[['defaults']], wired, given)
      pick <- usable_default(step, step[['defaults']][[sel]] %||% fn, step_disabled(step, base, data))
    }
    method <- step_method(step, pick)
    if (is.null(method)) stop(sprintf("`%s` is not one of the choices this page offers", sel))
    fn <- method[['fn']]
  }

  fixed   <- step[['fixed']]
  params  <- mieco_entry(fn)[['params']]
  offered <- c(names(offered_params(params, c(step[['hide']], names(fixed)))), if (fns) sel)

  # A default from the roles applies to an argument the step hides, too:
  # the user sets it with the roles, not on the page.
  takes <- names(offered_params(params))

  # (Those of one method only once it is known: `role(only)`.)
  all_wired <- wired
  wired     <- wired_for(wired)

  args <- step[['defaults']]
  for (arg in intersect(names(wired), takes)) args[[arg]] <- wired[[arg]]
  wired_here <- intersect(names(wired), takes)
  for (arg in names(given)) {
    args[[arg]] <- given[[arg]]
    wired_here  <- setdiff(wired_here, arg)
  }

  own    <- NULL
  shown  <- offered
  method <- NULL

  # A selector that also takes `NULL` (mieco's `null`), given as `NULL`:
  # the function chooses for itself (`alpha_power()`'s test, from the
  # groups), so no method of the registry is chosen here.
  # So does one left to mieco ("auto", where mieco describes it).
  mine_sel <- if (!is.null(sel) && !fns) Filter(function (p) identical(p[['name']], sel), params)[1][[1]]
  if (!is.null(mine_sel) && sel %in% names(given) &&
      ((is.null(given[[sel]]) && (!is.null(mine_sel[['null']]) || !is.null(mine_sel[['auto']]))) ||
       (identical(given[[sel]], "auto") && !is.null(mine_sel[['auto']]))))
    sel <- NULL

  if (!is.null(sel)) {
    if (!sel %in% names(given)) {
      mine <- if (!fns) Filter(function (p) identical(p[['name']], sel), params)
      args[[sel]] <- if (fns) pick else args[[sel]] %||% mine[[1]][['default']]
    }
    method <- step_method(step, args[[sel]] %||% (if (fns) fn))
    if (is.null(method))
      stop(sprintf("`%s` is not one of the choices this page offers", sel))
    fn          <- method[['fn']]
    own         <- method[['choice']][['fn']]
    args[[sel]] <- method[['id']]
    wired       <- wired_for(all_wired, method[['id']])

    # The method's own arguments, passed on by the wrapper, take their
    # defaults from the roles too.
    shown <- c(offered, method_own_params(step, method[['choice']], offered))
    # atima's default for an argument only some methods take (`n_axes`)
    # is for those methods.
    args <- args[setdiff(names(args), setdiff(names(step[['defaults']]), c(shown, names(given))))]
    passed <- setdiff(intersect(names(wired), method_own_params(step, method[['choice']], offered)), names(given))
    for (arg in passed) args[[arg]] <- wired[[arg]]
    wired_here <- c(wired_here, passed)

    # The rest of the design follows the method (`finish_design()`).
    args <- finish_design(args, method[['choice']], if (takes_subjects(step, method[['id']], wired[['random']], data)) wired else wired[setdiff(names(wired), "random")],
                          wired_here, given, shown)
    args <- score_tests_groups(args, shown, given)

    # atima's own selector of the function is no argument of it.
    if (fns) args[[sel]] <- NULL
  }

  # A value that the control does not offer is left out, and the control
  # takes its default (`unoffered()`): the method's own controls are judged
  # by the method's choices.
  pool  <- c(if (is_scalar_character(own) && !is.na(own)) mieco_entry(own)[['params']], mieco_entry(fn)[['params']])
  stale <- unoffered(pool, given[setdiff(names(given), step_selector(step))])
  if (length(stale) > 0) {
    out <- step_call(step, with_order(given[setdiff(names(given), stale)]), all_wired, data, ctx, state)
    out[['dropped']] <- union(stale, out[['dropped']])
    return (out)
  }

  # The page's split (`R/split.R`): its arguments, as fixed ones; the
  # controls that only a split gives an effect are left out without it.
  split <- split_call(step, fn, own)
  quiet <- split_idle(fn, own, split)
  fixed <- c(fixed, split[['args']])
  shown <- c(shown, setdiff(split_arg_names(split[['panel_args']]), quiet))
  given <- given[setdiff(names(given), quiet)]
  args  <- args[setdiff(names(args), quiet)]

  # Values atima always passes; those from the roles are the project's
  # columns. mieco does not take the arguments only an R caller can give,
  # so those are passed as they are.
  for (arg in names(fixed))
    if (inherits(fixed[[arg]], "page_role")) {
      value <- role_value(fixed[[arg]], state)
      if (is.null(value)) stop(sprintf("needs the project's %s", paste(state_role_labels[fixed[[arg]][['role']]], collapse = " and ")))
      fixed[[arg]] <- value
    }
  r_only <- vapply(Filter(function (p) isTRUE(p[['r_only']]), mieco_entry(fn)[['params']]), `[[`, "", "name")
  args   <- c(args[setdiff(names(args), names(fixed))], fixed[setdiff(names(fixed), r_only)])

  # What only the worker knows is judged with stand-ins, which are then
  # left out: arguments whose default is worked out from another step's
  # result (`step(defaults_from)`), and an input from another step that an
  # R caller is not the only one to give (`volatility()`'s `x`, which may
  # also name a column), as a value per sample, or distances
  # (`input_stand_in()`).
  derive <- derived_pending(step, given)
  inputs <- setdiff(intersect(names(step[['inputs']]), names(formals(getExportedValue("mieco", fn)))), r_only)
  stand  <- c(
    derived_stand_ins(derive, args, data),
    lapply(stats::setNames(nm = inputs), function (arg) input_stand_in(fn, arg, max(2L, attr(data, "n_samples"), data[['n_samples']], na.rm = TRUE))) )
  # And what the worker gives the function itself (`step_supplies()`),
  # less what mieco says is not in force with the other arguments
  # (`hill_extrapolation()`'s `data` without `incidence`): the worker does
  # not give that (`withhold`).
  supplies <- setdiff(step_supplies(step, fn, own, isTRUE(data[['tree']])), names(stand))
  # mieco writes its messages with the page's labels of the controls.
  labels   <- step_labels(step, c(unlist(lapply(step_choices(step), function (ch) c(ch[['fn']], ch[['id']]))), fn, own, method[['id']]))
  withhold <- character(0)
  judge    <- function (args) {
    args <- c(args[setdiff(names(args), names(stand))], stand)
    r    <- mieco_judge(fn, args, data, supplies = supplies, labels = labels)
    idle <- intersect(supplies, names(Filter(function (p) isTRUE(p[['r_only']]) && isFALSE(p[['active']]), r[['params']])))
    withhold <<- idle
    if (length(idle) > 0) r <- mieco_judge(fn, args, data, supplies = setdiff(supplies, idle), labels = labels)
    r
  }

  resolved <- judge(args)
  for (arg in intersect(quiet, names(resolved[['params']]))) resolved[['params']][[arg]] <- list(active = FALSE, why = "Only used with Split by.")

  # A default that has no effect with the other arguments is left out; but
  # not the groups of a model built from them (`finish_design()`), which
  # name its term of interest.
  defaulted <- c(wired_here, setdiff(names(step[['defaults']]), names(given)))
  if (!"formula" %in% names(given) && is.list(args[['formula']])) defaulted <- setdiff(defaulted, "groups")
  idle      <- names(Filter(function (p) isFALSE(p[['active']]), resolved[['params']]))
  drop      <- intersect(intersect(defaulted, idle), names(args))
  if (length(drop) > 0) {
    args     <- args[setdiff(names(args), drop)]
    resolved <- judge(args)
    for (arg in intersect(quiet, names(resolved[['params']]))) resolved[['params']][[arg]] <- list(active = FALSE, why = "Only used with Split by.")
  }

  wired_here <- intersect(wired_here, names(args))
  have       <- stats::setNames(list(resolved), fn)
  disabled <- step_disabled(step, c(args[setdiff(names(args), names(stand))], stand), data, have)

  # A default method the data rule out is no default: the first they allow.
  if (!is.null(method) && !fns && !sel %in% names(given) && !is.null(disabled[[method[['id']]]])) {
    other <- usable_default(step, method[['id']], disabled)
    if (!identical(other, method[['id']]))
      return (step_call(step, with_order(c(given, stats::setNames(list(other), sel))), all_wired, data, ctx, state))
  }

  ordered <- tests_order(fn, own)

  list(
    fn       = fn,
    own      = own,
    sel      = sel,
    id       = method[['id']],
    choice   = method[['choice']],
    args     = args,
    given    = given,
    shown    = unique(c(shown, if (ordered) level_order_param)),
    order    = if (ordered) step_order(order_given, args, data),
    # An order given to a method that tests none does nothing, and the run
    # says so (`check_step()`).
    order_idle = !ordered && length(order_given) > 0,
    fixed    = fixed,
    r_only   = r_only,
    stand    = stand,
    derive   = derive,
    resolved = resolved,
    disabled = disabled,
    withhold = union(withhold, split_only_data(own, split)),
    wired_here = wired_here,
    split    = split_ruled(split_covariate(split, roles, given, method[['choice']][['design']]), resolved),
    unavailable = if (!is.null(method) && is.function(step[['unavailable']])) step[['unavailable']](method[['choice']]) )
}


#' One step's part of `check_page_request()`.
#'
#' Every problem `mieco::mieco_resolve()` finds is what the controls still
#' need (`R/needs.R`), not an error: an argument the page shows that has no
#' value, a setting mieco refuses, a need of the data (two groups for a
#' two-group test, whole-number counts). A problem with an argument the page
#' does not show is a malformed request, and is an error; so is a method
#' that the step's own function cannot run (`step(unavailable)`).
#'
#' @return `list(fn, own, args, derive, withhold, order, wired_here, split, alone)`: the function that runs,
#'         the function of the method it runs (`NA` or `NULL` where there is
#'         none), the arguments as mieco reads them, the arguments whose
#'         default the worker works out from another step's result
#'         (`step(defaults_from)`), and the data arguments the worker does
#'         not give, which mieco says are not in force (`step_call()`).
#' @noRd
check_step <- function (step, given, wired, data, ctx, state = list()) {

  call <- step_call(step, given, wired, data, ctx, state)

  if (!is.null(why <- call[['unavailable']]))
    stop(sprintf("`%s = \"%s\"` cannot be used. %s", call[['sel']], call[['id']], why))

  needs <- step_needs(step, call)
  if (length(needs) > 0) stop(needs_condition(needs))

  r       <- call[['resolved']]
  checked <- r[['args']][setdiff(names(r[['args']]), names(call[['stand']]))]
  fixed   <- call[['fixed']]

  list(
    fn       = call[['fn']],
    own      = call[['own']],
    # With the switches that are on and in force (`R/schema-switches.R`).
    args     = c(checked, fixed[intersect(names(fixed), call[['r_only']])], switch_args(step, call, given, data)),
    derive   = call[['derive']],
    withhold = call[['withhold']],
    order    = call[['order']],
    wired_here = call[['wired_here']],
    split    = call[['split']],
    # Of a split: the call without the subjects from the roles, for levels in
    # which each has one sample (`split_subjects()`).
    alone    = split_alone_args(step, call, given, wired, data, ctx, state),
    note     = if (isTRUE(call[['order_idle']])) level_order_idle )
}


#' `mieco::mieco_resolve()`'s problems with a step's call, as needs
#' (`needs_condition()`): each names its control when the page shows it.
#' A missing argument's need is written from the control's label
#' (`need_entry()`), with the method that needs it; any other is mieco's
#' sentence. A problem with an argument the page does not show stops: the
#' request is malformed, unless it is about the data, which no setting of
#' that argument can change.
#' @param call     From `step_call()`.
#' @return A list of needs, as `needs_condition()` takes them.
#' @noRd
step_needs <- function (step, call) {

  own    <- call[['own']]
  of_own <- if (!is.null(own) && !is.na(own)) vapply(Filter(function (p) isTRUE(p[['required']]), mieco_entry(own)[['params']]), `[[`, "", "name")
  design <- call[['choice']][['design']] %||% "none"
  out    <- list()

  for (p in call[['resolved']][['problems']]) {

    arg <- if (is_scalar_character(p[['arg']])) p[['arg']]
    if (!is.null(arg) && !arg %in% c(call[['shown']], names(call[['fixed']]))) {
      if (!identical(p[['type']], "data")) stop(p[['message']])
      arg <- NULL
    }
    # Where another step's choice of columns stands in (`shared_columns()`),
    # that step asks for them.
    if (identical(p[['type']], "missing") && !is.null(step[['columns']][[arg %||% ""]][['from']])) next

    need <- if (identical(p[['type']], "missing") && !is.null(arg))
      list(param = arg, message = NULL, fns = c(call[['fn']], own),
           why = if (arg %in% of_own || (arg == "groups" && design %in% c("groups", "model"))) need_why(step, own))
    else
      list(param = arg, message = plots_words(sub("[.]$", "", p[['message']]), step, c(call[['fn']], own)))

    if (!any(vapply(out, function (n) identical(n[c("param", "message")], need[c("param", "message")]), logical(1))))
      out[[length(out) + 1L]] <- need
  }

  if (!is.null(call[['order']][['need']])) out[[length(out) + 1L]] <- call[['order']][['need']]

  # A value a rule refuses with the other settings, and a method the data
  # or the settings rule out, are needs of their controls.
  r     <- call[['resolved']]
  ruled <- r[['choices']][setdiff(names(r[['choices']]), call[['sel']])]
  args  <- args_over(call[['args']], r[['args']])
  if (!is.null(call[['sel']]) && !is.null(call[['id']]) && call[['sel']] %in% names(call[['given']])) {
    ruled[[call[['sel']]]] <- call[['disabled']]
    args[[call[['sel']]]]  <- call[['id']]
  }
  out <- ruled_needs(out, ruled, args, c(call[['shown']], call[['sel']]))
  # Each names the functions, for its control's label (`need_entry()`).
  lapply(out, function (n) { n[['fns']] <- n[['fns']] %||% c(call[['fn']], own); n })
}


#' What the worker gives a step's function itself, which only R can give:
#' the results of the steps it takes as inputs, the prepared table, the
#' metadata and the tree, where the function (or the method it passes its
#' `...` on to, `step_takes()`) takes them and the page does not leave them
#' out (`step(omit)`). mieco judges the rules on them by this
#' (`mieco_resolve(supplies = )`): `mantel_regression()` asks for its
#' `formula` when no distances are given in its `...`.
#' @param tree  Has the project a tree?
#' @noRd
step_supplies <- function (step, fn, own, tree = TRUE) {
  takes  <- names(formals(getExportedValue("mieco", fn)))
  passed <- Filter(function (arg) step_takes(list(fn = fn, own = own), arg), c("data", "tree"))
  gives  <- setdiff(c(takes, passed), step[['omit']])
  unique(c(intersect(names(step[['inputs']]), takes), intersect(names(step[['second']]), takes),
           intersect(c(counts_arg(fn), "data", if (tree) "tree"), gives)))
}


#' The argument of a function that takes the prepared table: `counts`, or,
#' for a function that relates two tables, the first (`x` of
#' `cross_assoc()`, `halla()` and `coinertia()`), the one of mieco's type
#' `counts` that only an R caller gives.
#' @noRd
counts_arg <- function (fn) {
  takes <- names(formals(getExportedValue("mieco", fn)))
  if ("counts" %in% takes) return ("counts")
  first <- Find(function (p) identical(p[['type']], "counts") && isTRUE(p[['r_only']]), mieco_entry(fn)[['params']])
  if (is.null(first)) "counts" else first[['name']]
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
#' @param judged  Return what mieco says of the plot's arguments instead
#'               (`page_resolve()`): `list(step, type, fn, kind, resolved,
#'               needs)`, `mieco::mieco_resolve()`'s answer and its
#'               problems as needs, without stopping for them.
#' @return `list(step, type, fn, kind, args, columns, chosen, note)`:
#'         `columns`, by argument, what the worker gives it from the
#'         project: metadata columns (`list(of, frame)`: a data frame of
#'         them, or one column's values), or each feature's group at a rank
#'         of the taxonomy (`list(rank)`); `chosen` says whether the request named the type that is
#'         drawn (else the worker draws the result's own first plot,
#'         `result_plot()`); `note`, why another plot than the one named is
#'         drawn.
#' @noRd
check_plot <- function (def, steps, plot, wired, data, state = list(), judged = FALSE) {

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
    if (judged) return (list(step = step, type = type, fn = steps[[step]][['fn']], needs = list()))
    return (list(step = step, type = type, fn = steps[[step]][['fn']], kind = NULL, args = args,
                 columns = rank_args(mieco_entry(steps[[step]][['fn']])[['params']], args)))
  }

  returns <- checked_returns(def[['chain']][[step]], steps[[step]])
  types   <- unlist(returns[['plots']])
  # Every level of a split at once: the figures that can show it, which take
  # the panels' arguments too (`R/split.R`).
  levels  <- split_shown(steps[[step]])
  if (levels) {
    plain <- types
    types <- names(steps[[step]][['split']][['plots']])
    need  <- split_plot_need(plot[['type']], types, plain, unlist(returns[['kind']]))
    if (!is.null(need)) {
      if (judged) return (list(step = step, type = plot[['type']] %||% plain[[1]], needs = list(need)))
      stop(needs_condition(list(need)))
    }
  }
  type    <- plot[['type']] %||% types[[1]]
  chosen  <- !is.null(plot[['type']])
  note    <- NULL
  given   <- plot[['args']] %||% list()
  if (!is.list(given) || (length(given) > 0 && is.null(names(given)))) stop("must give the plot's arguments by name")
  tryCatch(arg_names_checked(given), error = function (e) stop("has a problem in the plot: it ", conditionMessage(e), call. = FALSE))

  # A plot that another method's result has, but not this one's: this
  # result's first plot.
  others <- unlist(lapply(step_returns(def[['chain']][[step]]), function (r) c(unlist(r[['plots']]), names(r[['split']]))))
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
  offered <- c(names(offered_params(kinds[[kind]][['args']])), if (levels) split_arg_names(kinds[[kind]][['split']][['args']]))
  # mieco knows a split result by its last kind.
  as_kind <- if (levels) c(kind, "split") else kind

  # Arguments the plots of other methods' results take, but not this one.
  shown <- unlist(lapply(Filter(function (p) p[['step']] == step && p[['type']] == type, plot_schemas(def, wired)),
    function (p) vapply(p[['params']], function (q) q[['name']], character(1))))
  given <- renamed_args(given, offered)
  # atima's arrows (`R/arrows.R`), apart from what mieco is given.
  arrows_given <- given[intersect(names(given), c(arrows_params, contours_params))]
  given <- given[setdiff(names(given), c(arrows_params, contours_params))]
  # The switches of colours and symbols (`R/aesthetics.R`), and the page's
  # own symbols, by group (the palette dialog's "Only this page").
  aes_given <- given[intersect(names(given), aesthetic_params)]
  given <- given[setdiff(names(given), aesthetic_params)]
  page_symbols <- NULL
  if (is.list(given[['pch']]) && length(given[['pch']]) > 0 && !is.null(names(given[['pch']]))) {
    page_symbols <- tryCatch(check_group_symbols(given[['pch']]), error = function (e) stop("has the page's own symbols wrong: ", conditionMessage(e)))
    given[['pch']] <- NULL
  }
  # The page's own colors, a color by group ("this page only"), as mieco
  # takes them: a named vector.
  if (is.list(given[['col']]) && length(given[['col']]) > 0 && !is.null(names(given[['col']])))
    given[['col']] <- vapply(given[['col']], function (v) as.character(unlist(v))[[1]], "")
  given <- given[!names(given) %in% setdiff(shown, offered)]
  # A value the control does not offer takes its default (`unoffered()`).
  given <- given[setdiff(names(given), unoffered(kinds[[kind]][['args']], given))]

  own  <- page_plot_defaults(def, step, type)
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
  defaulted <- setdiff(names(args), names(given))
  wired_here <- setdiff(intersect(names(wired), offered), names(given))
  for (arg in names(given)) args[[arg]] <- given[[arg]]

  # A default that has no effect with the other arguments is left out, as
  # for a step (`step_call()`).
  labels   <- mieco_labels(plot_fn, params = c(kinds[[kind]][['args']], if (levels) kinds[[kind]][['split']][['args']]))
  resolved <- mieco_judge(plot_fn, args, data, as_kind, labels = labels)
  idle     <- intersect(defaulted, names(Filter(function (p) isFALSE(p[['active']]), resolved[['params']])))
  if (length(idle) > 0) {
    args     <- args[setdiff(names(args), idle)]
    resolved <- mieco_judge(plot_fn, args, data, as_kind, labels = labels)
  }

  # Each problem is a need; one with an argument the page does not offer
  # makes the request malformed, unless it is about the data.
  needs <- list()
  for (p in resolved[['problems']]) {
    arg <- if (is_scalar_character(p[['arg']])) p[['arg']]
    if (!is.null(arg) && !arg %in% offered) {
      if (!identical(p[['type']], "data")) stop(call. = FALSE, "has a problem in the plot: ", sub("[.]$", "", p[['message']]))
      arg <- NULL
    }
    needs[[length(needs) + 1L]] <- list(param = arg, message = sub("[.]$", "", p[['message']]))
  }
  needs <- ruled_needs(needs, resolved[['choices']], args_over(args, resolved[['args']]), offered)
  # (Each names the function, for its control's label.)
  needs <- lapply(needs, function (n) c(n, list(fns = plot_fn)))
  if (judged) return (list(step = step, type = type, fn = plot_fn, kind = kind, resolved = resolved, needs = needs))
  if (length(needs) > 0) stop(needs_condition(needs))
  args <- resolved[['args']]

  # The arrows, for an ordination mieco fits them to (`arrows_resolve()`).
  arrows <- NULL
  arr    <- arrows_arg(kinds[[kind]][['args']])
  ord    <- steps[[step]]
  method <- as.character(ord[['args']][['method']] %||% "")[1]
  if (!is.null(arr) && method %in% as.character(unlist(arr[['methods']]))) {
    arrows <- arrows_resolve(arrows_given, ord[['fn']], method, state, data[['ranks']])
    if (isTRUE(arrows[['none']])) {
      if (identical(ord[['fn']], "count_ord")) args[['loadings']] <- 0L
      arrows <- NULL
    }
  }
  # The contours, on any ordination's scatter plot (`R/contours.R`).
  contours <- if (!is.null(arr) && contours_params %in% shown) contours_resolve(arrows_given, data)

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

  c(list(step = step, type = type, fn = plot_fn, kind = kind, args = args, columns = columns, chosen = chosen, note = note,
         wired_here = intersect(wired_here, names(args))),
    if (!is.null(arrows)) list(arrows = arrows),
    if (!is.null(contours)) list(contours = contours),
    # How the groups are told apart, where the plot takes symbols too.
    if (all(c("groups", "pch", "col") %in% vapply(kinds[[kind]][['args']], `[[`, "", "name")))
      list(aes = list(colors = !isFALSE(as.logical(aes_given[['use_colors']] %||% TRUE)),
                      symbols = isTRUE(as.logical(aes_given[['use_symbols']] %||% FALSE)), symbols_page = page_symbols)),
    if (length(arrows_given[['arrows_rank']]) == 0) list(arrows_auto = TRUE),
    if (!is.null(arr) && method %in% as.character(unlist(arr[['methods']]))) list(arrows_said = arrows_word(arrows, args, ord[['fn']])))
}


#' The plots of a page schema, the Arrows control's choices the project's
#' ranks.
#' @noRd
arrows_ranks_in <- function (plots, summary) {
  for (i in seq_along(plots)) for (j in seq_along(plots[[i]][['params']]))
    if (identical(plots[[i]][['params']][[j]][['name']], "arrows_rank"))
      plots[[i]][['params']][[j]][['choices']] <- arrows_rank_choices(summary[['ranks']])
  plots
}


#' What "auto" came to for the arrows, for the control: a rank, "features",
#' or "none".
#' @noRd
arrows_word <- function (arrows, args, fn) {
  if (is.null(arrows)) return (if (identical(fn, "count_ord") && !identical(args[['loadings']], 0L)) "features" else "none")
  if (identical(arrows[['rank']], ".otu")) "features" else arrows[['rank']]
}


#' The arguments of mieco's type `"rank"` that name one (`feature_groups`
#' of a composition plot), as `columns` of a checked plot: the worker gives
#' each feature's group at that rank (`feature_groups_value()`), and the R code says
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


#' An error's message on one line, without terminal color codes, list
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

  for (key in c("width", "height", "ratio", "zoom")) {
    v <- out[[key]]
    if (!is.numeric(v) || length(v) != 1 || !is.finite(v)) stop("has an image setting '", key, "' that is not a number")
    out[[key]] <- as.numeric(v)
  }

  if (!isTRUE(out[['grow']]) && !isFALSE(out[['grow']])) stop("has an image setting 'grow' that is not true or false")

  if (any(c(out[['width']], out[['height']]) < image_pixels[[1]] | c(out[['width']], out[['height']]) > image_pixels[[2]]))
    stop("asks for an image that is not between ", image_pixels[[1]], " and ", image_pixels[[2]], " pixels on each side")
  # A ratio of 600 / 96 is a 600 dpi download.
  if (out[['ratio']] < 1 || out[['ratio']] > 6.25) stop("has a pixel ratio outside 1 to 6.25")
  if (out[['format']] %in% c("png", "tiff") && out[['width']] * out[['height']] * out[['ratio']]^2 > image_max_pixels)
    stop("would be ", format(round(out[['width']] * out[['height']] * out[['ratio']]^2 / 1e6), big.mark = ","),
         " million pixels, more than ", image_max_pixels / 1e6, " million: choose a lower resolution or a smaller size")
  if (out[['zoom']] < 0.25 || out[['zoom']] > 4) stop("has a zoom outside 0.25 to 4")

  out
}

image_formats  <- c("png", "svg", "pdf", "tiff")
# The figures a zip of a result or of the Report holds: TIFF is for a
# download of its own.
zip_formats    <- c("png", "svg", "pdf")
# `zoom`: the text's size, the device's dots per inch over 96 (2 doubles
# it against the same pixels: the plot is drawn at half the inches).
# `grow`: may the figure be made taller than asked, for the panels of a
# split to be read (`split_grow()`)?
image_defaults <- list(format = "png", width = 720, height = 576, ratio = 1, zoom = 1, grow = FALSE)
image_pixels   <- c(150, 4000)
# The most pixels a PNG or TIFF may have: 7,000 by 7,000 or so.
image_max_pixels <- 50e6
