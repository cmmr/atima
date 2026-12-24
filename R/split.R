#______________________________________________________________________________
# "Split by": a page's analyses run once within each level of a metadata
# column (each body site, each sex), and drawn as a panel for each level, to
# skim related plots for different trends (mieco's `split`, `?mieco_split`).
#
# The split is the page's, not a step's and not a role: a request's part
# `split`, `list(by, adjust, level)`:
#
#  * `by`, the column;
#  * `adjust`, what the p-values are adjusted over: "all" the levels (the
#    default) or within each "level" (mieco's `split_adjust`);
#  * `level`, one level's name: that level's ordinary result is shown
#    instead of all of them (`mieco::split_level()`), with every figure and
#    table it has, some of which cannot show several levels.
#
# Which steps follow it, and which of their figures can show it, is mieco's
# to say, and nothing here names a function of its:
#
#  * a step is split when its function (and the method it runs) takes
#    `split` (`mieco_schema(fn)$split`), or follows a split input
#    (`split$follows`: `envfit()` of a split ordination);
#  * its result has the figures that `split$plots` names ("panels", or
#    "combined": the levels in one figure), which take the arguments
#    `mieco_schema(plot_fn)$kinds$<kind>$split$args` besides their own. Some
#    are only a split result's (`split_only`).
#
# So a function that gains `split` in mieco is split here without a change.
# A step that is not split runs on all the samples, and the page says so.
#
# `split_def()` marks the steps of a page that a request splits; `step_call()`
# gives each its arguments (`split_call()`), so that mieco judges them with
# the others, and the visit log, the cache keys, the R code and the Report
# have them as any argument. The worker takes the one level out
# (`split_views()`), and makes the figure taller when its panels would be
# too small to read (`split_grow()`).
#______________________________________________________________________________


# The arguments of mieco's functions that the page's split sets: never a
# control of a step (`control_hidden`).
split_params <- c("split", "split_adjust")

# What the p-values of a split are adjusted over: mieco's words and the page's.
split_scopes <- c(all = "across all levels", level = "within each level")

# What the browser's box and the needs call the page's split.
split_box <- list(step = ".split", box = "Split", by = "Split by", level = "Show", adjust = "P-values adjusted")

# What it is searched for as, beside its own name (`R/search.R`).
split_names <- c("Facet", "Facet by", "Panels", "Small multiples", "Stratify", "Subgroups")

# A numeric column is offered to split by only with few values (days,
# doses). mieco takes any that has two samples for each on average.
split_numeric_max <- 30L

# The least room a panel gets, in CSS pixels, and what the title, the caption,
# the axes' titles and the legend take beside them: smaller, and its text
# shrinks until it is hard to read. A panel that has axes of its own, or names
# under it, takes more. And a row of a chart of all the levels.
split_panel <- list(width = 235, height = 215, own_width = 230, own_height = 255, around_w = 90, around_h = 105, narrow = 420, row = 24, around_rows = 170)


#______________________________________________________________________________
# What mieco says of a function.


#' mieco's `split` of a function, or `NULL` for one that has none (or that
#' mieco does not describe).
#' @noRd
fn_split <- function (fn) {
  if (!is_scalar_character(fn) || is.na(fn) || !fn %in% schema_once("mieco_names", names(mieco_schema()))) return (NULL)
  mieco_entry(fn)[["split"]]
}


#' How a step's function can be split, with the method it runs: `NULL` when
#' either cannot.
#' @param own  The function of the method a wrapper runs, `NULL` or `NA` for
#'             none.
#' @return `list(plots, adjust, follows, args)`: how each plot of the result
#'         shows the levels, by type; whether it has p-values to adjust over
#'         them; the argument whose split it follows, if it has none of its
#'         own; and for a drawing step, the arguments of its panels.
#' @noRd
split_of <- function (fn, own = NULL) {
  of <- fn_split(fn)
  if (is.null(of)) return (NULL)
  # (Of a wrapper that hands its split on, or gives its method's own result;
  # not `alpha_power()`, whose test is only a setting.)
  described <- is_scalar_character(own) && !is.na(own) && !identical(own, fn) && own %in% schema_once("mieco_names", names(mieco_schema())) &&
    (passes_dots(fn) || returns_method(fn))
  mine <- if (described) fn_split(own) else of
  if (is.null(mine)) return (NULL)
  list(
    plots   = unlist(mine[['plots']]) %||% character(0),
    # A method can adjust p-values where its wrapper's others have none.
    adjust  = isTRUE(mine[['adjust']]),
    follows = of[['follows']],
    args    = of[['args']] )
}


#' The arguments that a plot of a split result takes besides its own
#' (`panels`, `max_panels`, `shared_axes`), as controls: of the plot, or of a
#' drawing step.
#' @param args  mieco's descriptions (`split$args`).
#' @param free  Have the panels axes of their own by default?
#' @noRd
split_controls <- function (args, free = FALSE) {
  if (length(args) == 0) return (list())
  params <- offered_params(args)
  for (name in names(params)) {
    p <- params[[name]]
    p[['split']] <- TRUE
    if (identical(name, "panels")) {
      # The levels, chosen from a list: what the last run found, or the
      # column's.
      p[['type']] <- "split_levels"
      p[['null']] <- "All"
      p[['desc']] <- "Which levels the figure shows; the tables keep them all."
    }
    if (identical(name, "max_panels"))
      p[['desc']] <- "The most panels to draw, the first levels first; the caption says how many are left out."
    if (identical(name, "shared_axes")) {
      p[['null']] <- if (free) "Each its own" else "Automatic"
      p[['desc']] <- "Which axes the panels share, to be compared directly."
    }
    params[[name]] <- p
  }
  params
}


#' The names of the arguments of a plot kind's panels, or none.
#' @noRd
split_arg_names <- function (args) vapply(args %||% list(), `[[`, "", "name")


#______________________________________________________________________________
# A page's steps.


#' The steps of a page that a split column splits: those of which a function
#' takes `split`, or follows a step that is split. Not a step whose result
#' another step that runs takes without following it (mieco refuses a split
#' result there): that one is split itself, if it can be.
#' @param on  The names of the steps that may run.
#' @return A list by step name: `list(follows)`, the step it follows or
#'         `NULL`.
#' @noRd
split_steps <- function (def, on = names(def[['chain']])) {

  chain <- def[['chain']][intersect(names(def[['chain']]), on)]
  out   <- character(0)   # not split after all

  repeat {
    can <- list()
    for (name in setdiff(names(chain), out)) {
      s  <- chain[[name]]
      of <- Filter(Negate(is.null), lapply(s[['fn']], fn_split))
      from <- NULL
      for (x in of) if (!is.null(x[['follows']])) from <- from %||% s[['inputs']][[x[['follows']]]]
      takes <- any(vapply(of, function (x) isTRUE(x[['max_columns']] >= 1), logical(1)))
      if (takes || (!is.null(from) && from %in% names(can))) can[[name]] <- list(follows = from)
    }
    bad <- character(0)
    for (name in names(chain)) {
      for (arg in names(chain[[name]][['inputs']])) {
        from    <- chain[[name]][['inputs']][[arg]]
        follows <- vapply(chain[[name]][['fn']], function (fn) identical(fn_split(fn)[['follows']], arg), logical(1))
        if (from %in% names(can) && !all(follows) && !arg %in% names(chain[[name]][['split_value']])) bad <- c(bad, from)
      }
      # Defaults worked out from a result are worked out from one of all the
      # samples (`step(defaults_from)`).
      from <- chain[[name]][['defaults_from']][['step']]
      if (!is.null(from) && from %in% names(can)) bad <- c(bad, from)
    }
    if (length(bad) == 0) return (can)
    out <- union(out, bad)
  }
}


#' Has a page a split: can its own result, the one it opens on, be split? A
#' page that could only split something beside it (the co-inertia beside the
#' correlations, the cohesion beside the network's robustness, both of all the
#' samples) has none: its figure would not be what the control says.
#' @noRd
page_splits <- function (def) {
  !is.null(def[['chain']]) && !is.null(split_steps(def, split_alone(def, def[['result']]))[[def[['result']]]])
}


#' A page with the steps that a request splits marked: `split` of each,
#' `list(by, scope, level, follows)`. Unchanged without a split.
#' @param split  From `check_split()`.
#' @param on     The names of the steps that may run.
#' @noRd
split_def <- function (def, split, on = names(def[['chain']])) {
  if (is.null(split)) return (def)
  can <- split_steps(def, on)
  for (name in names(can)) def[['chain']][[name]][['split']] <- c(split, list(follows = can[[name]][['follows']]))
  def
}


#' A request's `split`, its shape checked: `list(by, scope, level)` (`scope`,
#' what the request calls `adjust`; `level` only for one), or `NULL`
#' for none (no column named). Whether the column suits the steps is mieco's
#' to say.
#' @noRd
check_split <- function (def, x) {
  if (is.null(x) || (is.list(x) && length(x) == 0)) return (NULL)
  if (!is.list(x) || is.data.frame(x) || is.null(names(x)) || length(setdiff(names(x), c("by", "adjust", "level"))) > 0)
    stop("must give the split as `by`, a column's name, and perhaps `adjust` and `level`")
  by <- x[['by']]
  if (length(by) == 0 || identical(by, "")) return (NULL)
  if (!is_scalar_character(by) || is.na(by)) stop("must split by one column, given by its name")
  if (!page_splits(def)) stop("asks to split a page whose analyses cannot be split")
  adjust <- x[['adjust']] %||% "all"
  if (!is_one_of(adjust, c("all", "level"))) stop("has a split whose `adjust` is neither \"all\" nor \"level\"")
  level <- x[['level']]
  if (length(level) == 0) level <- NULL
  if (!is.null(level) && (length(level) != 1 || !is.atomic(level) || is.na(level))) stop("has a split whose `level` is not one level's name")
  c(list(by = by, scope = adjust), if (!is.null(level)) list(level = as.character(level)))
}


#' What the page's split gives a step's call: the split, with what it passes
#' to the function (`args`) and how its result's figures show it (`plots`);
#' or `NULL` for a step that is not split, or whose method cannot be.
#' @param step     The step, marked by `split_def()`.
#' @param fn, own  The function that runs and that of the method it runs.
#' @noRd
split_call <- function (step, fn, own) {
  sp <- step[['split']]
  if (is.null(sp)) return (NULL)
  of <- split_of(fn, own)
  if (is.null(of)) return (NULL)
  args <- if (is.null(of[['follows']])) list(split = sp[['by']]) else list()
  # Only the user's choice is given: a few methods cannot adjust over the
  # levels (`split_ruled()`), and choose for themselves when nothing is asked
  # of them.
  if (of[['adjust']] && identical(sp[['scope']], "level")) args[['split_adjust']] <- "level"
  # A drawing step makes no result to take a level out of: it draws the one.
  if (draws_itself(fn) && !is.null(sp[['level']])) args[['panels']] <- sp[['level']]
  c(sp, of[c("plots", "adjust")], list(args = args, panel_args = of[['args']]))
}


#' A step's split, with why its p-values cannot be adjusted over all the
#' levels (`own_adjust`), where mieco's rules say so of the call (ANCOM's
#' count, a correlogram while Progressive is on): it adjusts within each,
#' whatever the page asks.
#' @param split     From `split_call()`.
#' @param resolved  `mieco_resolve()`'s answer.
#' @noRd
split_ruled <- function (split, resolved) {
  if (isTRUE(split[['adjust']])) split[['own_adjust']] <- resolved[['choices']][['split_adjust']][['all']]
  split
}


#' The levels of the page's split that will have no result, though others
#' will, before anything runs: mieco's notes on the steps' calls (too few
#' samples for the method, or one group in the level), as far as the summary
#' of the data says.
#' @param steps  From `step_call()`, by name: those that run.
#' @return A list of `list(boxes, main, levels)`: the boxes of the steps it is
#'         of, whether the page's own result is one, and each level,
#'         `list(name, why)`. Steps that say the same are one.
#' @noRd
split_notes <- function (def, steps) {
  out <- list()
  for (name in names(steps)) for (n in steps[[name]][['resolved']][['notes']]) {
    if (!identical(n[['arg']], "split") || length(n[['levels']]) == 0) next
    levels <- lapply(names(n[['levels']]), function (l) list(name = l, why = as.character(n[['levels']][[l]])))
    box    <- step_box_title(name, def[['chain']][[name]])
    main   <- identical(name, def[['result']])
    same   <- which(vapply(out, function (o) identical(o[['levels']], levels), logical(1)))
    if (length(same) == 0) { out[[length(out) + 1L]] <- list(boxes = box, main = main, levels = levels); next }
    out[[same]][['boxes']] <- c(out[[same]][['boxes']], box)
    out[[same]][['main']]  <- out[[same]][['main']] || main
  }
  out
}


#' The steps whose p-values are adjusted within each level whatever is asked
#' (`split_ruled()`): `list(boxes, every, why)`, what their boxes are called,
#' whether every step with p-values to adjust is one, and mieco's reasons;
#' `NULL` for none.
#' @param steps  The steps to look at, by name: `step_call()`'s or checked.
#' @noRd
split_own_adjust <- function (def, steps) {
  adjusts <- Filter(function (s) isTRUE(s[['split']][['adjust']]), steps)
  own     <- Filter(function (s) !is.null(s[['split']][['own_adjust']]), adjusts)
  if (length(own) == 0) return (NULL)
  list(
    boxes = vapply(names(own), function (name) step_box_title(name, def[['chain']][[name]]), "", USE.NAMES = FALSE),
    every = length(own) == length(adjusts),
    why   = unique(vapply(own, function (s) s[['split']][['own_adjust']], "", USE.NAMES = FALSE)) )
}


#' The defaults from the roles for a step that is split: the column it is
#' split by is not one of the covariates to adjust for, having one value in
#' each level. (As the groups or the subjects it is refused, by mieco.) The
#' browser shows its controls so (`withSplit()` in `js/schema.js`).
#' @param sp       The step's `split` (`split_def()`).
#' @param without  Arguments that take no default then (`step(split_without)`).
#' @noRd
split_wired <- function (wired, sp, without = character(0)) {
  if (is.null(sp)) return (wired)
  if (any(without %in% names(wired))) wired <- wired_without(wired, without)
  if (!sp[['by']] %in% wired[['given']]) return (wired)
  left <- setdiff(wired[['given']], sp[['by']])
  out  <- unclass(wired)
  out['given'] <- list(left)
  structure(if (length(left) > 0) out else out[setdiff(names(out), "given")], from = attr(wired, "from"), only = attr(wired, "only"))
}


#' What the page leaves out of a split step's model because of the split, said
#' in the box: a covariate from the roles that it is split by.
#' @param roles  The covariates from the roles, before `split_wired()`.
#' @param design Its method's design in mieco's registry: only a "model" adjusts.
#' @noRd
split_covariate <- function (split, roles, given, design) {
  if (is.null(split) || !split[['by']] %in% roles || any(c("given", "formula") %in% names(given)) || !identical(design, "model")) return (split)
  split[['remarks']] <- c(split[['remarks']], sprintf("%s is one of the project's covariates, but it is not adjusted for here: it has one value in each level.", split[['by']]))
  split
}


#' A split step's arguments without the random intercept that the page made
#' of the project's subjects (`finish_design()`): `list(subject, args)`, or
#' `NULL` when it made none.
#' @param call  The step's call with it (`step_call()`).
#' @noRd
split_alone_args <- function (step, call, given, wired, data, ctx, state) {
  subject <- if (!is.null(call[['split']]) && !"formula" %in% names(given) && is.list(call[['args']][['formula']])) call[['args']][['formula']][['random']][['group']]
  if (is.null(subject)) return (NULL)
  args <- tryCatch(check_step(step, given, wired_without(wired, "random"), data, ctx, state)[['args']], error = function (e) NULL)
  if (!is.null(args)) list(subject = subject, args = args)
}

wired_without <- function (wired, name) structure(unclass(wired)[setdiff(names(wired), name)], from = attr(wired, "from"), only = attr(wired, "only"))


#' A split step as it runs: when no level of the split has two samples of one
#' subject (the subjects' body sites, split by body site), a random
#' intercept for each subject cannot be fitted, and every level would fail.
#' The samples of a level are then independent, and the step runs without it.
#' Only for the model the page made from the roles: the user's own is theirs.
#' @param s         The checked step.
#' @param metadata  The prepared object's.
#' @return The step, with `split$remarks`, what was left out, in a sentence.
#' @noRd
split_subjects <- function (s, metadata) {
  subject <- s[['alone']][['subject']]
  if (is.null(subject)) return (s)
  x  <- metadata[[subject]]
  by <- metadata[[s[['split']][['by']]]]
  if (is.null(x) || is.null(by) || anyDuplicated(data.frame(x, by)[!is.na(x) & !is.na(by), ]) > 0) return (s)
  s[['args']] <- s[['alone']][['args']]
  s[['split']][['remarks']] <- c(s[['split']][['remarks']], sprintf("Each %s has at most one sample in each level, so the model has no random intercept for it.", subject))
  s
}


#' Does a step's result have every level to show (and not one of them)?
#' @param s  A checked step, or `step_call()`'s.
#' @noRd
split_shown <- function (s) !is.null(s[['split']]) && is.null(s[['split']][['level']])


#' The controls that have an effect only in a split, given while the step is
#' not split, or shows one level: the panels' of a drawing step, and the
#' adjustment of a function that adjusts nothing but over the levels of the
#' split it follows (`envfit()`'s `p_adjust`, of which mieco's `when` cannot
#' say so: the split is its input's).
#' @noRd
split_idle <- function (fn, own, sp) {
  of <- fn_split(fn)
  c(if (is.null(sp) || !is.null(sp[['level']])) split_arg_names(of[['args']]),
    if (is.null(sp) && !is.null(of[['follows']])) "p_adjust")
}


#' The data a step's method takes only to find the column it is split by, when
#' it is not split: the worker does not give it, nor the R code
#' (`pcoa(dist)`, which has no other use for the metadata). mieco says so of the
#' method, whose wrapper takes the same argument for others.
#' @noRd
split_only_data <- function (own, sp) {
  if (!is.null(sp) || is.null(fn_split(own))) return (character(0))
  names(Filter(isTRUE, vapply(stats::setNames(mieco_entry(own)[['params']], split_arg_names(mieco_entry(own)[['params']])), function (p)
    isTRUE(p[['r_only']]) && split_only_param(p), logical(1))))
}


#' What a request to split needs when no step that runs can be, with the
#' methods chosen: `NULL` when one can.
#' @param steps  The checked steps that run.
#' @noRd
split_none_need <- function (split, steps) {
  if (is.null(split) || any(vapply(steps, function (s) !is.null(s[['split']]), logical(1)))) return (NULL)
  list(param = "split", message = "None of the analyses that run on this page can be split with the methods chosen. Choose another method, or no column")
}


#' A need about the split, for the browser: it points at the page's box, not
#' at a step's.
#' @param need  `list(param, message)`, `param` one of mieco's arguments, or
#'              `"level"`.
#' @noRd
split_need_entry <- function (need, message) {
  key   <- c(split = "by", split_adjust = "adjust", level = "level")[[need[['param']]]]
  label <- split_box[[key]]
  # (A level's own error names an argument of mieco's.)
  message <- gsub("`", "", sub("[.]?$", ".", gsub("`level`", sprintf("'%s'", split_box[['level']]), message, fixed = TRUE)), fixed = TRUE)
  if (grepl("both use", message, fixed = TRUE))
    message <- paste(message, "Choose another column to split by, or none.")
  list(step = split_box[['step']], param = key, label = label, box = split_box[['box']], message = message)
}


#' What a figure asked for needs when it cannot show every level of a split:
#' mieco's error, before it is run, in the page's words. `NULL` when it can.
#' @param type   The plot asked for, or `NULL` for the result's own first.
#' @param types  The plots that can show the split result.
#' @param plain  Those of the same result without a split.
#' @param kind   The result's kinds, for the plots' names.
#' @noRd
split_plot_need <- function (type, types, plain, kind = NULL) {
  name <- function (x) plot_type_label(x, if ("ord" %in% kind) "ord")
  if (length(types) == 0)
    return (list(param = "level", message = sprintf("No figure of this result can show every level at once. Choose one level under '%s'", split_box[['level']])))
  if (is.null(type) || type %in% types || !type %in% plain) return (NULL)
  list(param = "level", message = sprintf(
    "The %s figure cannot show every level at once. Choose one level under '%s', or the %s figure",
    name(type), split_box[['level']], words_or(vapply(types, name, "")) ))
}


#' A plot type's name, as its tab has it (`plotLabel()` in `js/schema.js`).
#' @noRd
plot_type_label <- function (type, kind = NULL) {
  ord   <- identical(kind, "ord")
  words <- c(null = "Null distribution", rank = if (ord) "Loadings" else "Ranks", curve = if (ord) "Trajectories" else "Curve", ma = "MA",
             prc = "Response curves", roc = "ROC", pr = "Precision-recall", cv = "Cross-validation")
  if (type %in% names(words)) return (words[[type]])
  gsub("_", " ", paste0(toupper(substr(type, 1, 1)), substring(type, 2)), fixed = TRUE)
}


#' Needs without repeats: two steps can say the same of the split, one beside
#' the page's own with its box named (`need_entry()`), which says nothing more.
#' @noRd
needs_once <- function (needs) {
  needs <- needs[!duplicated(lapply(needs, function (n) n[c("step", "param", "message")]))]
  said  <- vapply(needs, `[[`, "", "message")
  more  <- vapply(seq_along(needs), function (i) identical(needs[[i]][['step']], split_box[['step']]) && any(startsWith(said[[i]], said[-i])), logical(1))
  needs[!more]
}


#______________________________________________________________________________
# For the browser and `describe_page`.


#' What of a step a split needs to know: the methods that can be split (all
#' of them: `NULL`), those with p-values to adjust, and the step it follows.
#' `NULL` for a step that never is.
#' @noRd
split_step_schema <- function (def, name) {
  if (!page_splits(def)) return (NULL)
  more <- function (out) {
    step <- def[['chain']][[name]]
    # The step whose split result is given on as values, and the controls
    # whose default the split takes away.
    c(out, list(values = if (length(step[['split_value']]) > 0) step[['inputs']][[names(step[['split_value']])[[1]]]]),
      if (length(step[['split_without']]) > 0) list(without = as.list(step[['split_without']])))
  }
  can <- split_steps(def, split_alone(def, name))[[name]]
  if (is.null(can)) return (NULL)
  step    <- def[['chain']][[name]]
  choices <- step_choices(step)
  if (length(choices) == 0) {
    of <- split_of(step[['fn']][[1]])
    return (more(list(adjust = of[['adjust']], follows = can[['follows']])))
  }
  ids <- vapply(choices, `[[`, "", "id")
  ofs <- lapply(choices, function (ch) split_of(ch[['wrapper']], ch[['fn']]))
  has <- !vapply(ofs, is.null, logical(1))
  adj <- vapply(ofs, function (of) isTRUE(of[['adjust']]), logical(1))
  more(list(
    methods = if (!all(has)) as.list(ids[has]),
    adjust  = any(adj),
    adjust_methods = if (any(adj) && !all(adj[has])) as.list(ids[adj]),
    follows = can[['follows']] ))
}


#' Is a control one that only a split gives an effect, by mieco's word?
#' @noRd
split_only_param <- function (p) length(p[['when']]) > 0 && all(vapply(p[['when']], function (c) identical(c[['param']], "split"), logical(1)))


#' A step's controls without those (`coinertia()`'s adjustment over the
#' levels), on a page that has no split.
#' @noRd
split_only_out <- function (schema, def) {
  if (page_splits(def)) return (schema)
  keep <- function (params) Filter(function (p) !split_only_param(p), params)
  schema[['params']] <- keep(schema[['params']])
  if (!is.null(schema[['methods']])) schema[['methods']] <- lapply(schema[['methods']], keep)
  schema
}

# A page's steps that always run, a step, and those it takes its input from:
# the page with no other optional step on.
split_alone <- function (def, name) {
  out <- names(Filter(function (s) !s[['optional']], def[['chain']]))
  visit <- function (n) if (!n %in% out) { out <<- c(out, n); for (from in def[['chain']][[n]][['inputs']]) visit(from) }
  visit(name)
  out
}


#' The columns a page can be split by, for its control: the categorical ones,
#' then the numeric ones with few values; each with how many levels it has
#' and, when it cannot make panels of the samples at all, why (`disabled`).
#' A column that the settings use otherwise is mieco's to refuse.
#' @param data  From `check_data()`.
#' @return A list of `list(name, class, n_levels, levels, disabled)`.
#' @noRd
split_columns <- function (summary, data) {
  fields <- summary_fields(summary)
  n      <- as.numeric(summary[['n_samples']])
  out    <- lapply(intersect(names(fields), names(data[['columns']])), function (name) {
    f     <- fields[[name]]
    class <- as.character(data[['columns']][[name]][['class']])
    lev   <- as.character(unlist(f[['levels']]))
    k     <- if (identical(f[['class']], "categorical")) length(lev) else as.numeric(f[['n_distinct']] %||% NA)
    if (identical(class, "numeric") && (is.na(k) || k > split_numeric_max)) return (NULL)
    c(list(name = name, class = class, n_levels = as.integer(k)),
      if (length(lev) > 0 && length(lev) <= split_numeric_max) list(levels = as.list(lev)),
      if (isTRUE(k < 2)) list(disabled = "It has one value only.")
      else if (isTRUE(k > n / 2)) list(disabled = sprintf("It has %s different values among %s samples, fewer than two samples each.", format(k, big.mark = ","), format(n, big.mark = ","))) )
  })
  out <- Filter(Negate(is.null), out)
  out[order(vapply(out, function (x) identical(x[['class']], "numeric"), logical(1)))]
}


#' A page's split, for the browser and for `describe_page`, or `NULL` for a
#' page none of whose steps can be split.
#' @noRd
split_schema <- function (def, summary, data) {
  if (!page_splits(def)) return (NULL)
  own    <- Filter(Negate(is.null), lapply(stats::setNames(nm = names(def[['chain']])), function (name) split_step_schema(def, name)))
  steps  <- names(own)
  adjust <- any(vapply(own, function (o) isTRUE(o[['adjust']]), logical(1)))
  c(list(
    columns = split_columns(summary, data),
    steps   = as.list(steps),
    labels  = split_box[c("by", "level", "adjust")],
    help    = "Runs the analysis separately in each level of a column (each body site, say) and draws a panel for each, to compare them at a glance.",
    level_help = "All the levels side by side, or one level's own result, with every figure it has.",
    # For an app (`describe_page`), whose tools' own descriptions are short.
    request = paste(
      "In a request, `split`: {\"by\": a column's name, \"adjust\": \"all\" (the default: p-values are corrected over every level) or",
      "\"level\" (within each), \"level\": one level's name, for its own result with every plot it has}. The steps with a `split` of their",
      "own run in each level, the others on all the samples; the plots with one can show every level at once.",
      "Leave out the image's height, and it is as tall as its panels need.")),
    if (adjust) list(adjust = list(
      default = "all",
      help    = paste("What the correction for testing many times spans.", split_note),
      choices = list(
        list(id = "all",   name = split_scopes[['all']], says = "Corrects for the tests of every level together: fewer false findings in the figure as a whole."),
        list(id = "level", name = split_scopes[['level']], says = "Corrects each level by itself, as a study of its own: the more levels, the more false findings among them.") ),
      note = split_note)) )
}

# What separate tests do not say (`?mieco_split`): in the tooltip of the choice
# of the adjustment, after the figure's description, in a tool's answer and
# in the Report.
split_note <- paste(
  "Each level is tested by itself: a p-value that is small in one level and not in another does not show that the two differ.",
  "To test that, run a linear model with the interaction of the two columns on all the samples." )


#' How a figure of a split result shows its levels, in a sentence that the
#' page puts before the figure's description (`R/plot-descriptions.R`).
#' @param shows   mieco's `shows`.
#' @param shared  mieco's `shared_axes`.
#' @param drawn   Of a drawing step, which analyses nothing?
#' @noRd
split_describe <- function (shows, shared = NULL, drawn = FALSE) {
  if (drawn && identical(shows, "combined")) return ("The samples are in blocks, one for each level of {.split}.")
  if (identical(shows, "combined")) return ("The levels of {.split} are together in this figure, each analysed by itself.")
  if (is.null(shared)) return ("One panel for each level of {.split}.")
  paste("One panel for each level of {.split}, each analysed by itself,", switch(shared,
    both = "on the same axes, so that they can be compared directly.",
    x    = "on the same x axis, each with a y axis of its own.",
    y    = "on the same y axis, each with an x axis of its own.",
    "with axes of its own: compare the patterns, not the positions." ))
}


#______________________________________________________________________________
# In the worker.


#' mieco's record of a split: of a result, or of what a drawing step's plot
#' function returned. `NULL` for one that is not split.
#' @noRd
split_info_of <- function (x) {
  info <- if (inherits(x, "mieco")) attr(x, "split", exact = TRUE) else if (is.list(x)) x[['split']]
  if (is.list(info) && is.data.frame(info[['levels']])) info
}


#' One level's own results in place of the split ones, where the request asks
#' for a level (`mieco::split_level()`).
#' @param results  The steps' results, by name.
#' @param steps    The checked steps.
#' @return The results, those of split steps the level's.
#' @noRd
split_views <- function (def, results, steps) {
  for (name in names(results)) {
    level <- steps[[name]][['split']][['level']]
    if (is.null(level) || is.null(split_info_of(results[[name]]))) next
    results[[name]] <- tryCatch(
      expr  = mieco_call("split_level", list(results[[name]], level = level), character(0)),
      error = function (e) {
        if (!inherits(e, "mieco_input_error")) stop(e)
        stop(needs_condition(list(need_entry(def, name, list(param = "level", message = plain_message(e))))))
      })
  }
  results
}


#' A result's title, with the one level of a split it is of (mieco's own says
#' ", Split by <column>" when it has them all).
#' @noRd
split_titled <- function (title, sp) {
  if (is.null(sp[['level']])) return (title)
  sprintf("%s (%s: %s)", title, sp[['by']], sp[['level']])
}


#' What a drawing step's plot returned when it was split, its tables as a split
#' result's are: a row for each sample, its level first, of a matrix with a
#' column for each sample, which does not say its level (`plot_abundance()`'s
#' `values`). A data frame is mieco's own table, the level first already
#' (`plot_composition()`'s `table`). Of one level, its samples alone.
#' @param level  The one level drawn, or `NULL`.
#' @param parts  The parts of the value that are tables (`step(table)`).
#' @noRd
split_drawn <- function (value, level, parts) {
  info <- split_info_of(value)
  if (is.null(info)) return (value)
  of <- info[['samples']]
  for (part in as.character(parts)) {
    m <- value[[part]]
    if (is.data.frame(m) && !is.null(level)) {
      m <- m[as.character(m[[1]]) %in% level, , drop = FALSE]
      rownames(m)   <- NULL
      value[[part]] <- m
    }
    if (!is.matrix(m) || is.null(colnames(m)) || !all(colnames(m) %in% names(of))) next
    lev  <- factor(as.character(of[colnames(m)]), levels = as.character(info[['levels']][[1]]))
    keep <- !is.na(lev) & (is.null(level) | as.character(lev) %in% level)
    df   <- data.frame(level = lev[keep], sample = colnames(m)[keep], stringsAsFactors = FALSE)
    names(df)[1] <- info[['column']] %||% info[['by']]
    df   <- cbind(df, as.data.frame(t(m[, keep, drop = FALSE]), stringsAsFactors = FALSE, optional = TRUE))
    df   <- df[order(as.integer(lev[keep])), , drop = FALSE]
    rownames(df)  <- NULL
    value[[part]] <- df
  }
  value
}


#' A column of a split step's table as a value for each sample, as R code: a
#' matrix of one column, whose rows are the samples and whose name is the
#' result's title in short, for a test to call it by. The levels that have no
#' result are left out.
#' @param var     What the split result is called.
#' @param column  The column of its table.
#' @noRd
split_value_code <- function (var, column) {
  name <- gsub("_", " ", column, fixed = TRUE)
  name <- paste0(toupper(substr(name, 1, 1)), substring(name, 2))
  sprintf("with(na.omit(as.data.frame(%s)[c(\"sample\", \"%s\")]), matrix(%s, dimnames = list(sample, \"%s\")))", var, column, column, name)
}


#' The results shown that are of all the samples, on a page that is split: not
#' those that a split step starts from (the diversity of each sample, which
#' is the same either way).
#' @return Their steps' names.
#' @noRd
split_whole <- function (def, drawn, steps) {
  is   <- function (name) !is.null(steps[[name]][['split']])
  used <- unlist(lapply(Filter(is, names(steps)), function (name) def[['chain']][[name]][['inputs']]))
  setdiff(Filter(Negate(is), drawn), used)
}


#' What a run says of its split.
#' @param split  From `check_split()`.
#' @param xs     What was drawn or tabled, as it was made (every level): the
#'               first that is split has the levels.
#' @param drawn, titles, steps  The steps whose results are shown, their
#'               titles, and the checked steps.
#' @param whole   The steps shown that are of all the samples (`split_whole()`).
#' @param first   How many levels the figure draws, the first ones, when it
#'                leaves some out that the user did not (`split_first()`).
#' @param own     The steps shown that adjust within each level whatever is
#'                asked (`split_own_adjust()`), or `NULL`.
#' @param one_figure  Is the figure one with every level in it, where its
#'                description says panels (`split_one_figure()`)?
#' @return `NULL` when nothing was split; else `list(step, title, frame,
#'         json)`: the levels as a table (mieco's part "levels"), and for the
#'         browser and a tool `list(by, adjust, level, levels, not_split)`:
#'         `levels`, a list of `list(name, n_samples, tested, reason)`;
#'         `adjust`, only of p-values; `adjust_own`, the steps that adjust within
#'         each level whatever is asked; `describe`, how the levels are shown when it is not as the
#'         page's schema says; `remarks`, what the split changed in the
#'         models (`split_subjects()`); `single`, the figures of one level at
#'         a time (`split_single()`); `not_split`, the titles of the results
#'         that are of all the samples (`split_whole()`).
#' @noRd
split_said <- function (split, xs, drawn, titles, steps, whole = character(0), first = NULL, own = NULL, one_figure = FALSE) {
  info <- Find(Negate(is.null), lapply(unname(xs), split_info_of))
  if (is.null(info)) return (NULL)
  lev     <- info[['levels']]
  is      <- vapply(drawn, function (name) !is.null(steps[[name]][['split']]), logical(1))
  adjusts <- any(vapply(drawn[is], function (name) isTRUE(steps[[name]][['split']][['adjust']]), logical(1)))
  # (One level's own result is adjusted within it.)
  within  <- !is.null(split[['level']]) || isTRUE(own[['every']])
  list(
    step  = drawn[is][[1]],
    title = sprintf("Levels of %s", split[['by']]),
    frame = lev,
    json  = c(
      list(by = unbox(split[['by']]), label = unbox(if (is.null(split[['level']])) split[['by']] else sprintf("%s: %s", split[['by']], split[['level']]))),
      if (adjusts) list(adjust = unbox(if (within) "level" else split[['scope']])),
      if (is.null(split[['level']]) && identical(split[['scope']], "all") && !is.null(own)) list(adjust_own = own[['boxes']]),
      if (!is.null(split[['level']])) list(level = unbox(split[['level']]))
      else if (adjusts) list(note = unbox(split_note)),
      list(levels = lapply(seq_len(nrow(lev)), function (i) c(
        list(name = unbox(as.character(lev[[1]][[i]])), n_samples = unbox(as.integer(lev[['n_samples']][[i]])), tested = unbox(isTRUE(lev[['tested']][[i]]))),
        if (!is.na(lev[['reason']][[i]])) list(reason = unbox(as.character(lev[['reason']][[i]]))) ))),
      if (length(remarks <- unique(unlist(lapply(drawn[is], function (name) steps[[name]][['split']][['remarks']])))) > 0) list(remarks = as.character(remarks)),
      if (!is.null(first)) list(first = unbox(as.integer(first))),
      if (one_figure) list(describe = unbox(split_describe("combined"))),
      if (is.null(split[['level']]) && length(alone <- split_single(xs)) > 0) list(single = alone),
      if (length(whole) > 0) list(not_split = as.character(unlist(titles[whole]))) ))
}


#' The figures that the results of a split's levels have and that cannot show
#' them all: `list(step, type)` each, for the browser to say that they are
#' of one level at a time.
#' @param xs  The results shown, by step.
#' @noRd
split_single <- function (xs) {
  unlist(recursive = FALSE, unname(lapply(names(xs)[nzchar(names(xs))], function (name) {
    fits <- if (!is.null(split_info_of(xs[[name]]))) attr(xs[[name]], "fits", exact = TRUE)
    lapply(setdiff(unique(unlist(lapply(fits, result_types))), result_types(xs[[name]])), function (type)
      list(step = unbox(name), type = unbox(type)))
  })))
}


#' What mieco chose for arguments left to it, of a split: a choice that is
#' not the same in every level says so, instead of one level's.
#' @param autos  From `auto_reports()`.
#' @noRd
split_autos <- function (autos, sp) {
  if (is.null(sp)) return (autos)
  args <- vapply(autos, `[[`, "", "arg")
  for (i in seq_along(autos)) {
    values <- unique(vapply(autos[args == args[[i]]], `[[`, "", "value"))
    if (length(values) > 1 && nzchar(args[[i]])) autos[[i]][['value']] <- "by level"
  }
  autos
}


#' The figure's size for a page run: `split_grow()` for the panels drawn, or
#' the size asked for when the figure shows no split.
#' @param plot   The checked plot.
#' @param x      The result drawn; for a drawing step (`draws`), nothing yet,
#'               and the levels are those of the column (`known`).
#' @param s      The checked step.
#' @param known  From `prepared_data()`.
#' @noRd
split_image <- function (image, plot, x, s, known, draws = FALSE) {
  if (!split_shown(s)) return (image)
  info <- split_info_of(x)
  if (draws) {
    of   <- known[['columns']][[s[['split']][['by']]]]
    k    <- length(unlist(of[['levels']]))
    info <- list(levels = data.frame(level = seq_len(if (k > 0) k else of[['n_distinct']] %||% 0)))
  }
  shows <- unname(s[['split']][['plots']][plot[['type']]])
  if (split_one_figure(plot, s)) shows <- "combined"
  if (is.null(info) || length(shows) == 0 || is.na(shows)) return (image)
  shared <- plot[['args']][['shared_axes']] %||% (if (!draws) mieco_entry(plot[['fn']])[['kinds']][[plot[['kind']]]][['split']][['shared_axes']])
  split_grow(image, shows, split_count(plot, info, shows, x), identical(shared, "both"))
}


#' The figure's size for a split: taller, where the panels would be smaller
#' than can be read (`split_panel`), as wide as asked. The browser asks for
#' it (`grow`) unless the user set the size by hand, and then scrolls.
#' @param shows  "panels" or "combined".
#' @param n      How many panels, or rows of the combined chart, there are.
#' @param shared Do the panels share both axes?
#' @noRd
split_grow <- function (image, shows, n, shared = TRUE) {
  if (!isTRUE(image[['grow']]) || n < 2) return (image)
  p    <- split_panel
  zoom <- image[['zoom']] %||% 1
  need <- if (identical(shows, "panels")) {
    width <- if (shared) p[['width']] else p[['own_width']]
    cols  <- floor((image[['width']] - p[['around_w']] * zoom) / (width * zoom))
    # In a narrow window two to a row, smaller, are easier to compare than one.
    cols  <- max(1, min(n, if (image[['width']] >= p[['narrow']] * zoom) max(2, cols) else cols))
    ceiling(n / cols) * (if (shared) p[['height']] else p[['own_height']]) + p[['around_h']]
  } else n * p[['row']] + p[['around_rows']]
  # Within what a figure may be, on a side and in all.
  most <- min(image_pixels[[2]], if (image[['format']] %in% c("png", "tiff")) floor(image_max_pixels / (image[['width']] * image[['ratio']]^2)))
  image[['height']] <- max(image[['height']], min(round(need * zoom), most))
  image
}


#' Is a figure of panels one figure all the same, with the levels in it, as
#' its panels would have one bar each? mieco's conditions on the call say when
#' (`one_figure`), unless the user chose which axes the panels share.
#' @noRd
split_one_figure <- function (plot, s) {
  when <- if (!is.null(plot[['kind']])) mieco_entry(plot[['fn']])[['kinds']][[plot[['kind']]]][['split']][['one_figure']]
  if (is.null(when) || !is.null(plot[['args']][['shared_axes']])) return (FALSE)
  all(vapply(when, split_condition, logical(1), args = s[['args']]))
}


# Does one of mieco's conditions on an argument hold for a call? Of the kinds
# that `one_figure` has; of another kind, not as far as is known here.
split_condition <- function (c, args) {
  v <- args[[c[['param']]]]
  if (isTRUE(c[['is_null']]))  return (is.null(v))
  if (isTRUE(c[['not_null']])) return (!is.null(v))
  if (!is.null(c[['is']]))     return (length(v) == 1 && v %in% unlist(c[['is']]))
  if (!is.null(c[['not']]))    return (!(length(v) == 1 && v %in% unlist(c[['not']])))
  FALSE
}


#' The most levels a figure draws: the user's, or mieco's default.
#' @noRd
split_max_panels <- function (plot) {
  given <- plot[['args']][['max_panels']]
  if (!is.null(given)) return (as.integer(given))
  entry <- mieco_entry(plot[['fn']])
  args  <- if (is.null(plot[['kind']])) entry[['split']][['args']] else entry[['kinds']][[plot[['kind']]]][['split']][['args']]
  as.integer(Find(function (p) identical(p[['name']], "max_panels"), args)[['default']] %||% 12L)
}


#' How many levels a figure draws when it leaves some out by itself, else
#' `NULL`.
#' @param s  The checked step it is of.
#' @param x  The split result (or a drawing step's return).
#' @noRd
split_first <- function (plot, s, x) {
  info <- split_info_of(x)
  if (is.null(info) || !split_shown(s) || length(plot[['args']][['panels']]) > 0) return (NULL)
  most <- split_max_panels(plot)
  if (nrow(info[['levels']]) > most) most
}


#' How many panels, or rows, a split figure draws.
#' @param plot  The checked plot.
#' @param x     The split result (or a drawing step's return).
#' @param shows "panels" or "combined".
#' @noRd
split_count <- function (plot, info, shows, x = NULL) {
  n <- length(plot[['args']][['panels']])
  if (n == 0) n <- nrow(info[['levels']])
  n <- min(n, split_max_panels(plot))
  if (identical(shows, "panels")) return (n)
  # A chart of all the levels has a row for each of the result's tests; a
  # forest, for each comparison (of the table with the most p-values), under
  # its level's name. One of curves has none.
  tabs <- c(list(x), if (identical(plot[['type']], "forest")) attributes(x))
  rows <- max(0L, unlist(lapply(tabs, function (tb)
    if (is.data.frame(tb) && all(c(info[['column']], "p_value") %in% names(tb))) nrow(tb))))
  rows + if (rows > nrow(info[['levels']])) nrow(info[['levels']]) else 0L
}
