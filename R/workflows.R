#______________________________________________________________________________
# Guided Analysis (REVAMP.md, "Guided Analysis"): workflows that walk a
# beginner through a preset sequence of the Explore pages, after a short
# questionnaire about what they want to learn.
#
# A workflow is data, one JSON file per workflow in `inst/workflows/`:
#
#   {
#     "id": "compare-groups", "order": 1,
#     "title": "Compare groups of samples",
#     "question": "Do my groups of samples differ, and how?",
#     "description": "One paragraph: the question it answers and what the user ends up with.",
#     "requires": { "data_type": [...], "tree": false, "roles": [...], "any_roles": [...],
#                   "columns": [ { "class": "categorical", "min_levels": 2, "repeated": false,
#                                  "says": "a column that puts the samples into groups",
#                                  "how": "..." } ] },
#     "asks": [
#       { "id": "group", "kind": "role", "role": "group", "text": "...", "help": "..." },
#       { "id": "outcome", "kind": "column", "class": "any", "text": "...", "help": "..." },
#       { "id": "taxa", "kind": "choice", "text": "...", "help": "...",
#         "choices": [ { "id": "yes", "label": "..." }, { "id": "no", "label": "..." } ], "default": "yes" } ],
#     "steps": [
#       { "page": "alpha", "title": "...", "say": "Two to four sentences.",
#         "when": { "answers": { "taxa": "yes" }, "groups": "two" },
#         "preset": {
#           "steps": { "alpha": { "metric": "shannon" },
#                      "test":  { "test": [ { "value": "alpha_lm", "when": { "answers": { "subject": "set" } } },
#                                           { "value": "alpha_wilcoxon", "when": { "groups": "two" } },
#                                           "alpha_kruskal" ],
#                                 "formula": { "model": [ { "answer": "group" } ], "random": { "answer": "subject" } } } },
#           "plot": { "step": "test", "type": "box", "args": {} },
#           "preparation": { "rank": [ "Genus", "Family" ] } } } ] }
#
# A preset is exactly what the page's request takes (`check_page_request()`):
# each step's arguments by name (an optional step `true` or `false` to
# switch it on or off), the plot, and the parts of the preparation the step
# uses instead of the project's. Three kinds of value are worked out for
# the project when the workflow is resolved (`workflow_resolve()`):
#
#  * a list for a step's selector (its `metric`, `method` or `test`) is an
#    ordered list of candidates, each a method or `{value, when}`: the first
#    whose conditions hold and that the project's data can use wins
#    (`step_disabled()`, as the pages disable choices); a list for the
#    preparation's `rank`, the first rank the project has (`.otu`: the
#    features as uploaded);
#  * `{"answer": id}` is the column a question was answered with, and is
#    left out when it was not answered;
#  * `{"model": [terms], "random": term}` is a model formula over the
#    columns, the random intercept left out when its column is not set.
#
# A question (`asks`) is about intent only. It may set one of the project's
# roles (`role`, saved to the project's state as the confirmation screen
# does), choose a column the presets use (`column`), or choose between
# branches (`choice`). A step's `when` and a candidate's `when` read the
# answers (a choice's id; for a column, "set", "unset", "categorical",
# "binary" (two levels) or "numeric") and the number of groups of the
# project's group role ("two" or "more").
#
# Every workflow is checked when it is loaded (`workflow_check()`): a page,
# step, control, method or plot that does not exist is an error, so a
# broken workflow fails the tests, not a user.
#
# Where a workflow stands for a project is in `workflow_runs`
# (`inst/sql/011_workflows.sql`), with the working copy like the visit log.
# Nothing here depends on the browser: the list, a workflow resolved for a
# project, and its progress are plain functions, which the routes (and an
# MCP tool, R8) call.
#______________________________________________________________________________


# The kinds of question a workflow may ask.
workflow_ask_kinds <- c("role", "column", "choice")

# A questionnaire is short.
workflow_asks_max <- 6L

# What a step's `say` may be: two to four sentences.
workflow_say_sentences <- c(2L, 4L)

# The columns a question about a role offers, by the class the role needs.
workflow_role_class <- c(
  group = "categorical", subject = "categorical", time = "any", batch = "categorical",
  control = "categorical", covariates = "any", concentration = "numeric", load = "numeric",
  latitude = "numeric", longitude = "numeric", source = "categorical", sink = "categorical" )

# The most text a step's settings may take in the progress store.
workflow_settings_max <- 20000L


#______________________________________________________________________________
#' The shipped workflows, checked, in their order.
#' @noRd
workflows <- function () {
  schema_once("workflows", workflows_load())
}

#' Read and check every workflow file of a folder.
#' @noRd
workflows_load <- function (dir = system.file("workflows", package = "atima")) {
  files <- list.files(dir, pattern = "\\.json$", full.names = TRUE)
  out   <- lapply(files, workflow_read)
  names(out) <- vapply(out, `[[`, "", "id")
  if (anyDuplicated(names(out))) stop("Two workflows have the id '", names(out)[anyDuplicated(names(out))], "'.", call. = FALSE)
  out[order(vapply(out, function (w) as.numeric(w[['order']]), 0), names(out))]
}

#' One workflow file, read and checked. Its id must be its file's name.
#' @noRd
workflow_read <- function (file) {
  id <- sub("\\.json$", "", basename(file))
  wf <- tryCatch(
    expr  = jsonlite::fromJSON(file, simplifyVector = FALSE),
    error = function (e) stop(sprintf("Workflow file '%s' is not valid JSON: %s", basename(file), conditionMessage(e)), call. = FALSE) )
  workflow_check(wf, id)
}

#' One shipped workflow, by id.
#' @noRd
workflow_get <- function (id) {
  all <- workflows()
  if (!is_one_of(id, names(all))) stop_not_found("There is no workflow '", log_truncate(as.character(id), 64L), "'.")
  all[[id]]
}


#______________________________________________________________________________
#' Check a workflow against the page registry and each page's controls.
#'
#' @param wf       The workflow, as read from JSON (`simplifyVector = FALSE`).
#' @param file_id  The name of its file, which its id must be.
#' @return The workflow, with defaults filled in. Stops with a message that
#'         names the workflow, the place and the problem.
#' @noRd
workflow_check <- function (wf, file_id = NULL) {

  id   <- if (is.list(wf) && is_scalar_character(wf[['id']])) wf[['id']] else file_id %||% "?"
  fail <- function (where, ...) stop(call. = FALSE, sprintf("Workflow '%s'%s: %s", id, if (nzchar(where)) paste0(", ", where) else "", paste0(...)))
  text <- function (x, where, max = 2000L, min = 1L) {
    if (!is_scalar_character(x) || is.na(x) || nchar(trimws(x)) < min) fail(where, "needs a text of at least ", min, " characters")
    if (nchar(x) > max) fail(where, "is longer than ", max, " characters")
    if (grepl("\n", x, fixed = TRUE)) fail(where, "must be one paragraph, without line breaks")
    x
  }

  if (!is.list(wf) || is.null(names(wf))) fail("", "must be a JSON object")
  known <- c("id", "order", "title", "question", "description", "requires", "asks", "steps")
  if (length(bad <- setdiff(names(wf), known))) fail("", "has an unknown field '", bad[[1]], "'")

  if (!is_scalar_character(wf[['id']]) || !grepl("^[a-z][a-z0-9-]{1,40}$", wf[['id']])) fail("id", "must be lower-case letters, digits and hyphens")
  if (!is.null(file_id) && !identical(wf[['id']], file_id)) fail("id", "must be the file's name, '", file_id, "'")
  wf[['order']] <- wf[['order']] %||% 100L
  if (!is.numeric(wf[['order']]) || length(wf[['order']]) != 1) fail("order", "must be a number")
  text(wf[['title']], "title", 60L)
  text(wf[['question']], "question", 120L)
  if (!grepl("\\?$", wf[['question']])) fail("question", "must be a question, ending with '?'")
  text(wf[['description']], "description", 900L, 80L)

  wf[['requires']] <- workflow_check_requires(wf[['requires']] %||% list(), fail)

  # The questions.
  asks <- wf[['asks']] %||% list()
  if (!is.list(asks) || !is.null(names(asks))) fail("asks", "must be a list of questions")
  if (length(asks) > workflow_asks_max) fail("asks", "has more than ", workflow_asks_max, " questions")
  ids <- character(0)
  for (i in seq_along(asks)) {
    a     <- asks[[i]]
    where <- sprintf("question %i", i)
    if (!is.list(a) || is.null(names(a))) fail(where, "must be an object")
    if (length(bad <- setdiff(names(a), c("id", "kind", "role", "class", "text", "help", "optional", "choices", "default"))))
      fail(where, "has an unknown field '", bad[[1]], "'")
    if (!is_scalar_character(a[['id']]) || !grepl("^[a-z][a-z0-9_]{0,30}$", a[['id']])) fail(where, "needs an id of lower-case letters, digits and underscores")
    if (a[['id']] %in% ids) fail(where, "repeats the id '", a[['id']], "'")
    ids   <- c(ids, a[['id']])
    where <- sprintf("question '%s'", a[['id']])
    if (!is_one_of(a[['kind']], workflow_ask_kinds)) fail(where, "has a kind that is not one of: ", paste(workflow_ask_kinds, collapse = ", "))
    text(a[['text']], paste(where, "text"), 160L)
    text(a[['help']], paste(where, "help"), 240L)
    a[['optional']] <- isTRUE(a[['optional']])
    if (a[['kind']] == "role") {
      if (!is_one_of(a[['role']], state_roles)) fail(where, "names a role that is not one of the project's roles")
      a[['class']] <- a[['class']] %||% workflow_role_class[[a[['role']]]]
    }
    if (a[['kind']] %in% c("role", "column")) {
      a[['class']] <- a[['class']] %||% "any"
      if (!is_one_of(a[['class']], c("categorical", "numeric", "any"))) fail(where, "has a class that is not categorical, numeric or any")
    }
    if (a[['kind']] == "choice") {
      ch <- a[['choices']]
      if (!is.list(ch) || length(ch) < 2) fail(where, "needs at least two choices")
      chids <- vapply(ch, function (c) if (is.list(c) && is_scalar_character(c[['id']])) c[['id']] else NA_character_, "")
      if (anyNA(chids) || anyDuplicated(chids)) fail(where, "needs choices with distinct ids")
      for (c in ch) text(c[['label']], paste(where, "choice", c[['id']]), 120L)
      if (!is_one_of(a[['default']], chids)) fail(where, "needs a default that is one of its choices")
    }
    asks[[i]] <- a
  }
  wf[['asks']] <- asks

  # The steps.
  steps <- wf[['steps']]
  if (!is.list(steps) || !is.null(names(steps)) || length(steps) < 2) fail("steps", "must be a list of at least two steps")
  for (i in seq_along(steps)) {
    s     <- steps[[i]]
    where <- sprintf("step %i", i)
    if (!is.list(s) || is.null(names(s))) fail(where, "must be an object")
    if (length(bad <- setdiff(names(s), c("page", "title", "say", "preset", "when")))) fail(where, "has an unknown field '", bad[[1]], "'")
    if (!is_one_of(s[['page']], names(page_registry()))) fail(where, "names a page, '", s[['page']] %||% "", "', that does not exist")
    if (!s[['page']] %in% built_pages()) fail(where, "names a page, '", s[['page']], "', that is not built")
    where <- sprintf("step %i (%s)", i, s[['page']])
    text(s[['title']], paste(where, "title"), 60L)
    text(s[['say']], paste(where, "say"), 900L, 40L)
    n <- length(split_sentences(s[['say']]))
    if (n < workflow_say_sentences[[1]] || n > workflow_say_sentences[[2]])
      fail(where, sprintf("says %i sentences, and a step says %i to %i", n, workflow_say_sentences[[1]], workflow_say_sentences[[2]]))
    workflow_check_when(s[['when']], asks, paste(where, "when"), fail)
    steps[[i]][['preset']] <- workflow_check_preset(s[['preset']] %||% list(), page_def(s[['page']]), asks, where, fail)
  }
  wf[['steps']] <- steps

  wf
}


#' The `requires` part of `workflow_check()`.
#' @noRd
workflow_check_requires <- function (r, fail) {
  where <- "requires"
  if (!is.list(r) || (length(r) > 0 && is.null(names(r)))) fail(where, "must be an object")
  if (length(bad <- setdiff(names(r), c("data_type", "tree", "roles", "any_roles", "columns")))) fail(where, "has an unknown field '", bad[[1]], "'")
  r[['data_type']] <- as.character(unlist(r[['data_type']]))
  if (length(r[['data_type']]) == 0) r['data_type'] <- list(NULL)
  if (!all(r[['data_type']] %in% data_types)) fail(where, "names a data type that is not one of: ", paste(data_types, collapse = ", "))
  r[['tree']] <- isTRUE(r[['tree']])
  for (part in c("roles", "any_roles")) {
    r[[part]] <- as.character(unlist(r[[part]]))
    if (!all(r[[part]] %in% state_roles)) fail(where, "names a role that is not one of the project's roles")
  }
  cols <- r[['columns']] %||% list()
  if (!is.list(cols) || !is.null(names(cols))) fail(where, "has columns that are not a list")
  for (i in seq_along(cols)) {
    c <- cols[[i]]
    if (!is.list(c) || length(bad <- setdiff(names(c), c("class", "min_levels", "repeated", "says", "how"))))
      fail(where, sprintf("column %i has an unknown field", i))
    if (!is_one_of(c[['class']], c("categorical", "numeric", "any"))) fail(where, sprintf("column %i needs a class: categorical, numeric or any", i))
    if (!is_scalar_character(c[['says']]) || !nzchar(c[['says']])) fail(where, sprintf("column %i needs `says`: what the column is, in a few words", i))
    cols[[i]][['min_levels']] <- as.integer(c[['min_levels']] %||% 0L)
    cols[[i]][['repeated']]   <- isTRUE(c[['repeated']])
  }
  r[['columns']] <- cols
  r
}


#' A `when` of a step or a candidate: the answers it reads must be
#' questions of the workflow, with values they can have.
#' @noRd
workflow_check_when <- function (when, asks, where, fail) {
  if (is.null(when)) return (invisible())
  if (!is.list(when) || is.null(names(when))) fail(where, "must be an object")
  if (length(bad <- setdiff(names(when), c("answers", "groups")))) fail(where, "has an unknown condition '", bad[[1]], "'")
  if (!is.null(when[['groups']]) && !is_one_of(when[['groups']], c("two", "more"))) fail(where, "has `groups` that is not \"two\" or \"more\"")
  ans <- when[['answers']] %||% list()
  if (!is.list(ans) || (length(ans) > 0 && is.null(names(ans)))) fail(where, "has answers that are not named by question")
  ids <- vapply(asks, `[[`, "", "id")
  for (q in names(ans)) {
    if (!q %in% ids) fail(where, "reads a question, '", q, "', that the workflow does not ask")
    a      <- asks[[match(q, ids)]]
    values <- as.character(unlist(ans[[q]]))
    can    <- if (a[['kind']] == "choice") vapply(a[['choices']], `[[`, "", "id") else c("set", "unset", "categorical", "binary", "numeric")
    if (length(values) == 0 || !all(values %in% can))
      fail(where, "reads question '", q, "' for a value it cannot have; it can be: ", paste(can, collapse = ", "))
  }
  invisible()
}


#' What each step of a page offers, for checking presets without a
#' project: the step's controls and those of each of its methods, as the
#' page schema has them for a project that could use every choice.
#' @return By step name, `list(selector, params)`, `params` by name.
#' @noRd
page_controls <- function (def) {
  ctx <- list(data_type = "counts", tree = TRUE, as_is = FALSE)
  out <- list()
  for (name in names(def[['chain']])) {
    s      <- step_schema(name, def[['chain']][[name]], ctx, list())
    params <- c(s[['params']], unlist(unname(s[['methods']]), recursive = FALSE))
    params <- params[!duplicated(vapply(params, `[[`, "", "name"))]
    names(params) <- vapply(params, `[[`, "", "name")
    out[[name]] <- list(selector = s[['selector']], params = params)
  }
  out
}


#' The `preset` part of `workflow_check()`.
#' @noRd
workflow_check_preset <- function (preset, def, asks, where, fail) {

  if (!is.list(preset) || (length(preset) > 0 && is.null(names(preset)))) fail(where, "has a preset that is not an object")
  if (length(bad <- setdiff(names(preset), c("steps", "plot", "preparation"))))
    fail(where, "has a preset with an unknown part '", bad[[1]], "': a preset is a page request (steps, plot, preparation)")

  controls <- page_controls(def)
  ask_ids  <- vapply(asks, `[[`, "", "id")
  columns  <- ask_ids[vapply(asks, function (a) a[['kind']] %in% c("role", "column"), logical(1))]

  # A value: a literal, `{answer}`, or `{model, random}`.
  check_value <- function (v, p, here) {
    if (is.list(v) && !is.null(names(v))) {
      if (identical(names(v), "answer")) {
        if (!is_one_of(v[['answer']], columns)) fail(here, "takes the answer of '", v[['answer']] %||% "", "', which is not a question about a column")
        return (invisible())
      }
      if ("model" %in% names(v)) {
        if (!identical(p[['type']], "model")) fail(here, "builds a model for a control that does not take one")
        if (length(bad <- setdiff(names(v), c("model", "random")))) fail(here, "has a model with an unknown part '", bad[[1]], "'")
        for (t in c(v[['model']], list(v[['random']]))) if (!is.null(t)) check_value(t, list(type = "samples"), here)
        return (invisible())
      }
      fail(here, "has an object that is neither {\"answer\": ...} nor {\"model\": ...}")
    }
    if (is.list(v)) {
      one <- p[['type']] %in% c("logical", "samples", "model") || identical(as.integer(p[['max_n']] %||% 0L), 1L)
      if (one) fail(here, "gives several values to a control that takes one (a list is a list of candidates only for a step's method)")
      for (x in v) check_value(x, c(p[setdiff(names(p), "max_n")], list(max_n = 1L, type = if (p[['type']] == "columns") "samples" else p[['type']])), here)
      return (invisible())
    }
    if (identical(p[['type']], "logical") && !is.logical(v)) fail(here, "needs true or false")
    if (p[['type']] %in% c("integer", "number") && !is.numeric(v)) fail(here, "needs a number")
    if (identical(p[['type']], "choice") && !is.null(p[['choices']]) && !is.list(p[['choices']]) && !as.character(v) %in% as.character(unlist(p[['choices']])))
      fail(here, "is not one of the control's choices: ", paste(unlist(p[['choices']]), collapse = ", "))
    invisible()
  }

  steps <- preset[['steps']] %||% list()
  if (!is.list(steps) || (length(steps) > 0 && is.null(names(steps)))) fail(where, "has preset steps that are not named")
  for (name in names(steps)) {
    here <- sprintf("%s, preset step '%s'", where, name)
    if (!name %in% names(def[['chain']])) fail(here, "is not a step of the page; it has: ", paste(names(def[['chain']]), collapse = ", "))
    step <- def[['chain']][[name]]
    v    <- steps[[name]]
    if (is.logical(v)) {
      if (length(v) != 1 || is.na(v)) fail(here, "must be true, false or the step's settings")
      if (!step[['optional']] && isFALSE(v)) fail(here, "cannot be switched off: the step is not optional")
      next
    }
    if (!is.list(v) || (length(v) > 0 && is.null(names(v)))) fail(here, "must give the step's controls by name")
    ctl <- controls[[name]]
    sel <- ctl[['selector']]
    for (arg in names(v)) {
      here2 <- sprintf("%s, control '%s'", here, arg)
      if (!arg %in% names(ctl[['params']])) fail(here2, "is not a control of the step; it has: ", paste(names(ctl[['params']]), collapse = ", "))
      if (identical(arg, sel)) workflow_check_candidates(v[[arg]], step, asks, here2, fail)
      else check_value(v[[arg]], ctl[['params']][[arg]], here2)
    }
  }

  # The plot.
  if (!is.null(pl <- preset[['plot']])) {
    here <- paste(where, "preset plot")
    if (!is.list(pl) || length(bad <- setdiff(names(pl), c("step", "type", "args")))) fail(here, "must be {step, type, args}")
    step  <- pl[['step']] %||% def[['result']]
    plots <- Filter(function (p) identical(p[['step']], step), plot_schemas(def, list()))
    if (!is_one_of(step, def[['draw']])) fail(here, "names a step, '", step, "', that the page does not draw")
    types <- vapply(plots, `[[`, "", "type")
    if (!is.null(pl[['type']]) && !is_one_of(pl[['type']], types)) fail(here, "names a plot, '", pl[['type']], "', that the step's results cannot have; they can have: ", paste(types, collapse = ", "))
    if (step %in% names(steps) && isFALSE(steps[[step]])) fail(here, "draws a step that the preset switches off")
    if (def[['chain']][[step]][['optional']] && !step %in% names(steps) && !def[['chain']][[step]][['on']])
      fail(here, "draws an optional step that the preset does not switch on")
    args <- pl[['args']] %||% list()
    if (length(args) > 0) {
      p      <- plots[[match(pl[['type']] %||% types[[1]], types)]]
      params <- stats::setNames(p[['params']], vapply(p[['params']], `[[`, "", "name"))
      for (arg in names(args)) {
        if (!arg %in% names(params)) fail(here, "has an argument, '", arg, "', that the plot does not take")
        check_value(args[[arg]], params[[arg]], paste0(here, ", argument '", arg, "'"))
      }
    }
  }

  # The preparation.
  if (!is.null(prep <- preset[['preparation']])) {
    here <- paste(where, "preset preparation")
    if (!is.list(prep) || length(bad <- setdiff(names(prep), c("samples", "rank", "depth", "filter")))) fail(here, "may only set samples, rank, depth and filter")
    if (!is.null(prep[['rank']]) && !is.character(unlist(prep[['rank']]))) fail(here, "has a rank that is not a rank's name or a list of them")
    if (!is.null(d <- prep[['depth']]) && !is_one_of(d[['route']], c("rarefy", "as_is"))) fail(here, "has a depth whose route is not rarefy or as_is")
    if (!is.null(def[['prep']][['depth']]) && !is.null(prep[['depth']])) fail(here, "sets the depth of a page that always uses the counts before rarefying")
  }

  preset
}


#' A selector's preset: a method, or a list of candidates (a method, or
#' `{value, when}`), each one the step offers. The first candidate is a
#' method mieco recommends, unless the step offers none.
#' @noRd
workflow_check_candidates <- function (v, step, asks, where, fail) {
  cands <- if (is.list(v) && is.null(names(v))) v else list(v)
  if (length(cands) == 0) fail(where, "has no candidates")
  for (i in seq_along(cands)) {
    c <- cands[[i]]
    if (is.list(c)) {
      if (length(bad <- setdiff(names(c), c("value", "when")))) fail(where, "has a candidate with an unknown field '", bad[[1]], "'")
      workflow_check_when(c[['when']], asks, paste(where, "candidate", i), fail)
      c <- c[['value']]
    }
    if (!is_scalar_character(c) || is.null(m <- step_method(step, c)) || !identical(m[['id']], c))
      fail(where, "names a method, '", if (is_scalar_character(c)) c else "?", "', that the step does not offer")
    if (i == 1) {
      tiers <- vapply(step_choices(step), function (ch) ch[['tier']] %||% "standard", "")
      if ("recommended" %in% tiers && !identical(m[['choice']][['tier']], "recommended"))
        fail(where, "starts with '", c, "', which mieco does not recommend; start with a recommended method")
    }
  }
  invisible()
}


#______________________________________________________________________________
#' What a project lacks for a workflow, and how to supply it.
#'
#' @param wf       The workflow.
#' @param summary  The project's summary.
#' @param state    The project's state in force.
#' @return A list of `list(what, how)`; empty when the project has all it
#'         needs.
#' @noRd
workflow_missing <- function (wf, summary, state) {

  r      <- wf[['requires']]
  out    <- list()
  add    <- function (what, how) out[[length(out) + 1L]] <<- list(what = what, how = how)
  tree   <- isTRUE(as.logical(summary[['tree']]))
  roles  <- "Set it under Settings \u203a Roles (the cog beside the project's title), or answer the question that asks for it."

  if (!is.null(r[['data_type']]) && !state[['data_type']] %in% r[['data_type']])
    add(sprintf("%s: this project holds %s", paste(data_type_words[r[['data_type']]], collapse = " or "), data_type_words[[state[['data_type']]]]),
        "Upload a table of that kind as a new project, or correct the data type under Settings \u203a Counts if it was detected wrongly.")

  if (r[['tree']] && !tree)
    add("a phylogenetic tree", "Add one under Settings \u203a Tree (Add a tree).")

  for (role in r[['roles']]) if (length(state[['roles']][[role]]) == 0)
    add(sprintf("the column that holds the %s", state_role_labels[[role]]), roles)

  if (length(r[['any_roles']]) > 0 && all(vapply(r[['any_roles']], function (x) length(state[['roles']][[x]]) == 0, logical(1))))
    add(sprintf("the column that holds the %s", paste(state_role_labels[r[['any_roles']]], collapse = " or ")), roles)

  for (c in r[['columns']]) if (length(workflow_columns(summary, state, c[['class']], c[['min_levels']], c[['repeated']])) == 0)
    add(sprintf("%s", c[['says']]),
        c[['how']] %||% "Add it to the sample metadata (Settings \u203a Metadata, then Upload replacement), or check under Settings \u203a Roles that the column is not ignored or read as the wrong kind.")

  out
}


#' The project's columns a question or requirement may name: those not
#' ignored, of a class, with at least `min_levels` values (a categorical
#' column), and with values that repeat across samples (`repeated`).
#' @return list of `list(name, class, levels)`.
#' @noRd
workflow_columns <- function (summary, state, class = "any", min_levels = 0L, repeated = FALSE) {
  fields  <- summary_fields(summary)
  classes <- state[['columns']] %||% list()
  n       <- as.integer(summary[['n_samples']] %||% NA)
  out     <- list()
  for (name in setdiff(names(fields), ".sample")) {
    f  <- fields[[name]]
    cl <- as.character(classes[[name]] %||% f[['class']])
    if (identical(cl, "ignore") || (class != "any" && !identical(cl, class))) next
    levels <- as.character(unlist(f[['levels']]))
    if (identical(cl, "categorical") && length(levels) < min_levels) next
    if (repeated && !(identical(cl, "categorical") && length(levels) >= 2 && !is.na(n) && length(levels) < n)) next
    out[[length(out) + 1L]] <- list(name = name, class = cl, levels = if (identical(cl, "categorical")) levels)
  }
  out
}


#______________________________________________________________________________
#' A workflow's questions for a project, as the questionnaire shows them:
#' each with the columns it may be answered with and its current answer
#' (the one given before, else the project's role, else the default).
#' @param answers  Answers given before (a stored run's), or `NULL`.
#' @noRd
workflow_asks <- function (wf, summary, state, answers = NULL) {
  current <- workflow_answers_default(wf, state, answers)
  lapply(wf[['asks']], function (a) {
    out <- a[c("id", "kind", "text", "help", "optional")]
    if (a[['kind']] == "role") out[['role']] <- a[['role']]
    if (a[['kind']] %in% c("role", "column")) {
      out[['class']]   <- a[['class']]
      out[['levels']]  <- a[['kind']] == "role" && a[['role']] %in% state_roles_levels
      out[['options']] <- workflow_columns(summary, state, a[['class']])
    }
    if (a[['kind']] == "choice") {
      out[['choices']] <- a[['choices']]
      out[['default']] <- a[['default']]
    }
    out['value'] <- list(current[[a[['id']]]])
    out
  })
}


#' Each question's answer: the one given, else for a question about a role
#' the project's role, else a choice's default. A question about a column
#' that was not answered has none.
#' @return A list by question id; an unanswered column question is absent.
#' @noRd
workflow_answers_default <- function (wf, state, answers = NULL) {
  answers <- answers %||% list()
  out     <- list()
  for (a in wf[['asks']]) {
    id <- a[['id']]
    if (id %in% names(answers)) { if (!is.null(answers[[id]])) out[[id]] <- answers[[id]]; next }
    if (a[['kind']] == "role") {
      v <- state[['roles']][[a[['role']]]]
      if (length(v) > 0) out[[id]] <- if (a[['role']] %in% state_roles_many) as.character(unlist(v))[[1]] else v
    }
    if (a[['kind']] == "choice") out[[id]] <- a[['default']]
  }
  out
}


#' Check a questionnaire's answers, and the project's state with the roles
#' they set.
#'
#' @param answers  By question id: a column's name (`null` or "" for none,
#'                 where the question is optional), for a role that holds a
#'                 column and some of its values `{column, levels}`, or a
#'                 choice's id. A question left out keeps its current
#'                 answer (`workflow_answers_default()`).
#' @return `list(answers, state)`: the answers, cleaned, and the state to
#'         store (checked by `check_state()`), or `NULL` when no role
#'         changes. Stops with a user error that names the question.
#' @noRd
workflow_answers_check <- function (wf, answers, summary, state) {

  if (is.null(answers)) answers <- list()
  if (!is.list(answers) || (length(answers) > 0 && is.null(names(answers)))) stop_user("The answers must be named by question.")
  ids <- vapply(wf[['asks']], `[[`, "", "id")
  if (length(bad <- setdiff(names(answers), ids))) stop_user("This workflow asks no question '", log_truncate(bad[[1]], 40L), "'.")

  given <- answers
  answers <- workflow_answers_default(wf, state, NULL)
  roles   <- state[['roles']] %||% list()
  # An answer joins the columns a role holds as confirmed; until then the
  # guessed sample groups are only a guess, which an answer replaces.
  kept    <- if (isTRUE(state[['confirmed']])) roles else list()
  changed <- FALSE
  say     <- function (a, ...) stop_user(sprintf("\"%s\": %s", a[['text']], paste0(...)))

  for (a in wf[['asks']]) {

    id <- a[['id']]
    if (!id %in% names(given)) {
      if (!a[['optional']] && is.null(answers[[id]])) say(a, "this question needs an answer.")
      next
    }
    v <- given[[id]]

    if (a[['kind']] == "choice") {
      if (!is_one_of(v, vapply(a[['choices']], `[[`, "", "id"))) say(a, "that is not one of the choices.")
      answers[[id]] <- v
      next
    }

    levels <- a[['kind']] == "role" && a[['role']] %in% state_roles_levels
    col    <- if (levels && is.list(v)) v[['column']] else v
    none   <- length(col) == 0 || (length(col) == 1 && (is.na(col) || identical(col, "")))
    if (none) {
      if (!a[['optional']]) say(a, "this question needs an answer.")
      answers[id] <- list(NULL)
      if (a[['kind']] == "role" && length(roles[[a[['role']]]]) > 0) { roles[[a[['role']]]] <- NULL; changed <- TRUE }
      next
    }
    names_ok <- vapply(workflow_columns(summary, state, a[['class']]), `[[`, "", "name")
    if (!is_one_of(col, names_ok)) say(a, sprintf("'%s' is not a column it can be answered with.", log_truncate(as.character(col)[1], 60L)))

    if (a[['kind']] == "column") { answers[[id]] <- col; next }

    role <- a[['role']]
    if (levels) {
      lv <- as.character(unlist(v[['levels']]))
      if (length(lv) == 0) say(a, sprintf("choose which values of '%s' they are.", col))
      value <- list(column = col, levels = lv)
    } else if (role %in% state_roles_many) {
      value <- unique(c(col, as.character(unlist(kept[[role]]))))
    } else {
      value <- col
    }
    answers[[id]] <- if (levels) value else col
    if (!identical(roles[[role]], value)) { roles[[role]] <- value; changed <- TRUE }
  }

  new_state <- NULL
  if (changed || !isTRUE(state[['confirmed']])) {
    s <- state
    s[['roles']]     <- roles
    s[['confirmed']] <- TRUE
    new_state <- tryCatch(check_state(state_plain(s), summary), error = function (e) stop_user("The roles could not be set: ", plain_message(e), "."))
  }

  list(answers = answers, state = new_state)
}


#' A state as `check_state()` takes it: what the browser would send.
#' @noRd
state_plain <- function (state) {
  fromJSON(state_json(state), simplifyVector = TRUE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)
}


#______________________________________________________________________________
#' A workflow resolved for a project: the steps whose conditions hold,
#' each with its page's settings worked out from the preset (the first
#' usable candidate of each list, the answers in place), and whether the
#' page can run with them.
#'
#' @param wf       The workflow.
#' @param summary  The project's summary.
#' @param state    The project's state in force.
#' @param answers  The questionnaire's answers (`workflow_answers_check()`),
#'                 or `NULL` for the defaults.
#' @return A list of steps, each `list(number, page, label, title, say,
#'         status, message, needs, notes, request, settings)`: `number` is
#'         the step's place in the workflow's file (from 1); `status` is
#'         "ready", "needs" (the page answers with what to set, as it
#'         would in Explore), "unmet" (the project cannot use the page; a
#'         `message` says why) or "error"; `request` is the page's request
#'         and `settings` the same as an analysis page keeps them (`v`, `o`,
#'         `p`, `q`, `r`, as in `js/address.js`).
#' @noRd
workflow_resolve <- function (wf, summary, state, answers = NULL) {

  answers <- workflow_answers_default(wf, state, answers)
  facts   <- workflow_facts(wf, summary, state, answers)
  tree    <- isTRUE(as.logical(summary[['tree']]))
  out     <- list()

  for (i in seq_along(wf[['steps']])) {

    s <- wf[['steps']][[i]]
    if (!workflow_when(s[['when']], facts)) next

    step <- list(
      number = i, page = s[['page']], label = page_def(s[['page']])[['label']],
      title = s[['title']], say = s[['say']], status = "ready", message = NULL,
      needs = NULL, notes = character(0), request = list(), settings = list() )

    def <- page_def(s[['page']])
    if (!is.null(why <- page_unmet(def, state, tree))) {
      step[['status']]  <- "unmet"
      step[['message']] <- why
      out[[length(out) + 1L]] <- step
      next
    }

    made <- workflow_preset(s[['preset']], def, summary, state, facts)
    step[['request']]  <- made[['request']]
    step[['notes']]    <- made[['notes']]
    step[['settings']] <- workflow_settings(made[['request']], def)

    # The request as the page sends it, through JSON as the router reads it.
    sent    <- fromJSON(as.character(toJSON(page_schema_json(made[['request']]), null = "null", digits = NA)))
    checked <- tryCatch(check_page_request(s[['page']], sent, summary, state), error = function (e) e)
    if (inherits(checked, "error")) {
      step[['status']]  <- "error"
      step[['message']] <- plain_message(checked)
    } else if (!is.null(checked[['needs']])) {
      step[['status']] <- "needs"
      step[['needs']]  <- checked[['needs']]
    }

    out[[length(out) + 1L]] <- step
  }

  out
}


#' What the conditions of a workflow read: the answers, the class of each
#' column answered, and the number of groups of the project's group role
#' among the samples the pages use.
#' @noRd
workflow_facts <- function (wf, summary, state, answers) {

  fields  <- summary_fields(summary)
  classes <- state[['columns']] %||% list()
  class_of <- function (col) if (is_scalar_character(col) && col %in% names(fields)) as.character(classes[[col]] %||% fields[[col]][['class']]) else NA_character_

  kinds <- list()
  for (a in wf[['asks']]) {
    v <- answers[[a[['id']]]]
    if (a[['kind']] == "choice") { kinds[[a[['id']]]] <- v; next }
    col <- if (is.list(v)) v[['column']] else v
    kinds[[a[['id']]]] <- if (is.null(col)) "unset" else c("set", class_of(col),
      if (identical(class_of(col), "categorical") && length(unlist(fields[[col]][['levels']])) == 2L) "binary")
  }

  group  <- as.character(unlist(state[['roles']][['group']]))[1]
  groups <- NA_integer_
  if (!is.na(group) && identical(class_of(group), "categorical")) {
    groups <- length(kept_levels(group, fields[[group]], state))
  }

  list(answers = answers, kinds = kinds, groups = groups)
}


#' Do a `when`'s conditions hold?
#' @noRd
workflow_when <- function (when, facts) {
  if (is.null(when)) return (TRUE)
  if (!is.null(g <- when[['groups']])) {
    n <- facts[['groups']]
    if (is.na(n) || (g == "two" && n != 2L) || (g == "more" && n <= 2L)) return (FALSE)
  }
  for (q in names(when[['answers']]))
    if (!any(as.character(unlist(when[['answers']][[q]])) %in% facts[['kinds']][[q]])) return (FALSE)
  TRUE
}


#' A step's preset made into its page's request for a project.
#' @return `list(request, notes)`: `notes` say where a candidate the data
#'         could not use was passed over.
#' @noRd
workflow_preset <- function (preset, def, summary, state, facts) {

  notes   <- character(0)
  request <- list(steps = list())

  # The preparation: the project's, with the parts the preset sets (a rank
  # from a list of candidates: the first the project has).
  prep <- NULL
  if (!is.null(p <- preset[['preparation']])) {
    prep  <- state[['preparation']][c("samples", "rank", "depth")]
    names(prep) <- c("samples", "rank", "depth")
    # The project's rank, as a page's: ".otu" for the features; atima's own
    # choice is left to the page (none given).
    prep['rank'] <- list(if (isTRUE(attr(state, "rank_auto"))) NULL else (prep[['rank']] %||% ".otu"))
    given <- FALSE
    if (!is.null(p[['rank']])) {
      ranks <- as.character(unlist(summary[['ranks']]))
      hit   <- Find(function (r) r %in% ranks, as.character(unlist(p[['rank']])))
      if (!is.null(hit)) { prep['rank'] <- list(hit); given <- TRUE }
    }
    prep[['filter']] <- state[['preparation']][['filter']]
    for (part in intersect(c("samples", "depth", "filter"), names(p))) { prep[[part]] <- p[[part]]; given <- TRUE }
    if (identical(prep[['rank']], state[['preparation']][['rank']] %||% ".otu") && !isTRUE(attr(state, "rank_auto")) && !any(c("samples", "depth", "filter") %in% names(p))) given <- FALSE
    # A page that uses the counts before rarefying keeps doing so: a
    # preparation given for the page replaces the page's own.
    if (!is.null(def[['prep']][['depth']])) prep[['depth']] <- def[['prep']][['depth']]
    if (!given) prep <- NULL
  }
  prep_state <- if (is.null(prep)) state else page_state(def, state, prep)
  # A diversity page's own rank under atima's choice: the features.
  if (is.null(prep) && (identical(def[['rank']], "features") || (page_rank_auto(state) && identical(def[['auto_rank']], "features"))))
    prep_state[['preparation']]['rank'] <- list(NULL)
  ctx        <- page_choice_context(def, summary, prep_state, prep)
  wired      <- wired_defaults(def[['wired']], state)
  data       <- check_data(summary, prep_state, role_columns(def, state))

  for (name in names(preset[['steps']])) {
    v    <- preset[['steps']][[name]]
    step <- def[['chain']][[name]]
    if (is.logical(v)) { request[['steps']][[name]] <- v; next }
    sel  <- step_selector(step)
    args <- list()
    for (arg in setdiff(names(v), sel)) {
      value <- workflow_value(v[[arg]], facts)
      if (!is.null(value)) args[[arg]] <- value
    }
    if (!is.null(sel) && sel %in% names(v)) {
      disabled <- function (value) {
        step_disabled(step, args_over(step[['defaults']], wired, args, stats::setNames(list(value), sel)), data)
      }
      got <- workflow_pick(step, v[[sel]], disabled, facts)
      args[[sel]] <- got[['value']]
      notes <- c(notes, got[['note']])
    }
    # As the page sends it (`stepArgs()` in `js/schema.js`): only the
    # values mieco says have an effect with the others (no design for a
    # method with no model of the samples, no covariates for one that
    # compares one grouping).
    # A preset's model is for the methods that take one: a method of one
    # variable takes the groups from the roles instead.
    if (!is.null(sel) && identical(step_method(step, args[[sel]])[['choice']][['design']], "groups"))
      args <- args[setdiff(names(args), c("given", "formula"))]
    call <- tryCatch(step_call(step, args, wired, data, ctx, state), error = function (e) NULL)
    if (!is.null(call)) {
      idle <- names(Filter(function (p) isFALSE(p[['active']]), call[['resolved']][['params']]))
      args <- args[setdiff(names(args), setdiff(idle, sel))]
    }
    request[['steps']][[name]] <- if (length(args)) args else structure(list(), names = character(0))
  }

  if (!is.null(pl <- preset[['plot']])) {
    plot <- list(step = pl[['step']] %||% def[['result']], type = pl[['type']])
    args <- list()
    for (arg in names(pl[['args']])) if (!is.null(value <- workflow_value(pl[['args']][[arg]], facts))) args[[arg]] <- value
    if (length(args) > 0) plot[['args']] <- args
    request[['plot']] <- Filter(Negate(is.null), plot)
  }

  if (!is.null(prep)) request[['preparation']] <- prep

  list(request = request, notes = notes)
}


#' The first of a selector's candidates whose conditions hold and that the
#' project's data can use; else the page's own default, or the first
#' choice the data allow (`usable_default()`), with a note.
#' @param disabled  A function of a method's id: why each of the step's
#'                  choices cannot be used with it chosen (`step_disabled()`).
#' @return `list(value, note)`.
#' @noRd
workflow_pick <- function (step, v, disabled, facts) {
  cands <- if (is.list(v) && is.null(names(v))) v else list(v)
  tried <- character(0)
  for (c in cands) {
    value <- if (is.list(c)) c[['value']] else c
    if (is.list(c) && !workflow_when(c[['when']], facts)) next
    m <- step_method(step, value)
    if (is.null(m)) next
    if (is.null(disabled(m[['id']])[[m[['id']]]])) return (list(value = m[['id']], note = passed_over(tried, m, value)))
    tried <- c(tried, m[['choice']][['name']] %||% value)
  }
  sel      <- step_selector(step)
  first    <- step[['defaults']][[sel]] %||% step_choices(step)[[1]][['id']]
  fallback <- usable_default(step, first, disabled(first))
  list(value = fallback, note = passed_over(tried, step_method(step, fallback), fallback))
}

#' What a step says of the candidates the project's data could not use.
#' @noRd
passed_over <- function (tried, m, value) {
  if (length(tried) == 0) return (NULL)
  sprintf("This project's data cannot use %s, so %s is suggested instead.",
          paste(tried, collapse = " or "), m[['choice']][['name']] %||% value)
}


#' A preset's value for a project: the column a question was answered with
#' (`NULL` when it was not), a model formula, or the value as it is.
#' @noRd
workflow_value <- function (v, facts) {
  if (is.list(v) && identical(names(v), "answer")) {
    a <- facts[['answers']][[v[['answer']]]]
    if (is.list(a)) a <- a[['column']]
    return (if (is_scalar_character(a) && nzchar(a)) a)
  }
  if (is.list(v) && "model" %in% names(v)) {
    terms  <- unlist(lapply(v[['model']], workflow_value, facts = facts))
    random <- if (!is.null(v[['random']])) workflow_value(v[['random']], facts)
    if (length(terms) == 0) return (NULL)
    return (paste0("~ ", paste(c(formula_name(terms), if (!is.null(random)) sprintf("(1 | %s)", formula_name(random))), collapse = " + ")))
  }
  if (is.list(v) && is.null(names(v))) {
    out <- lapply(v, workflow_value, facts = facts)
    out <- Filter(Negate(is.null), out)
    return (if (length(out) > 0) out)
  }
  v
}


#' Column names as a formula writes them: in backticks unless they are
#' syntactic.
#' @noRd
formula_name <- function (x) {
  ifelse(make.names(x) == x, x, paste0("`", gsub("`", "\\\\`", x), "`"))
}


#' A page request as an analysis page keeps its settings (`js/address.js`):
#' `v` each step's values, `o` the optional steps on or off, `p` the plot,
#' `q` the plot's values, `r` a preparation for this page only.
#' @noRd
workflow_settings <- function (request, def) {
  v <- list(); o <- list()
  for (name in names(request[['steps']])) {
    x <- request[['steps']][[name]]
    if (is.logical(x)) { o[[name]] <- x; next }
    if (def[['chain']][[name]][['optional']]) o[[name]] <- TRUE
    if (length(x) > 0) v[[name]] <- x
  }
  out <- list()
  if (length(v)) out[['v']] <- v
  if (length(o)) out[['o']] <- o
  if (!is.null(pl <- request[['plot']])) {
    out[['p']] <- list(step = pl[['step']], type = pl[['type']])
    if (length(pl[['args']]) > 0) out[['q']] <- stats::setNames(list(pl[['args']]), paste0(pl[['step']], "/", pl[['type']]))
  }
  if (!is.null(request[['preparation']])) out[['r']] <- request[['preparation']]
  out
}


#______________________________________________________________________________
# Progress: where each workflow stands for a working copy.

#' The runs of a working copy's workflows (`working_copy()`), by workflow id.
#' @noRd
workflow_runs <- function (DB, owner) {
  if (is.null(owner)) return (list())
  rows <- db_query(DB, owner_sql("SELECT * FROM workflow_runs WHERE {owner} = ?", owner), "WRuns1", list(owner[['id']]), simplify = FALSE)
  out  <- lapply(seq_len(nrow(rows)), function (i) workflow_run_row(rows[i, ]))
  names(out) <- rows$workflow
  out
}

#' One working copy's run of a workflow, or `NULL`.
#' @noRd
workflow_run <- function (DB, owner, workflow) {
  if (is.null(owner)) return (NULL)
  rows <- db_query(DB, owner_sql("SELECT * FROM workflow_runs WHERE {owner} = ? AND workflow = ?", owner), "WRun1", list(owner[['id']], workflow), simplify = FALSE)
  if (nrow(rows) == 0) return (NULL)
  workflow_run_row(rows[1, ])
}

#' A run's row as a list, its JSON parsed.
#' @noRd
workflow_run_row <- function (r) {
  parse <- function (x) tryCatch(fromJSON(x, simplifyVector = FALSE), error = function (e) list())
  list(
    run_id   = r$run_id, workflow = r$workflow, answers = parse(r$answers), step = as.integer(r$step),
    settings = parse(r$settings), started_utc = r$started_utc, updated_utc = r$updated_utc,
    finished = !is.na(r$finished_utc), who = r$who )
}

#' A run for the browser; `who` only with `names` (`shows_names()`).
#' @noRd
workflow_run_json <- function (run, names = FALSE) {
  if (is.null(run)) return (NULL)
  utc <- function (x) unbox(format(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  out <- list(
    step        = unbox(run[['step']]),
    answers     = page_schema_json(if (length(run[['answers']])) run[['answers']] else structure(list(), names = character(0))),
    settings    = page_schema_json(if (length(run[['settings']])) run[['settings']] else structure(list(), names = character(0))),
    started_utc = utc(run[['started_utc']]),
    updated_utc = utc(run[['updated_utc']]),
    finished    = unbox(run[['finished']]),
    who         = unbox(run[['who']]) )
  if (!names) out[['who']] <- NULL
  out
}

#' Start a workflow for the session's working copy, or start it again: the
#' answers stored, the first step current, no settings changed yet.
#' @noRd
workflow_run_start <- function (REQ, workflow, answers, step) {
  DB      <- REQ[['DB']]
  session <- REQ[['SESSION']]
  user_id <- session[['user_id']]
  if (length(user_id) != 1 || is.na(user_id)) user_id <- NULL
  who     <- as.character(session[['full_name']] %||% "")
  json    <- settings_json(if (length(answers)) answers else structure(list(), names = character(0)))
  owner   <- working_copy(session)
  db_transaction(DB, {
    db_query(DB, owner_sql("DELETE FROM workflow_runs WHERE {owner} = ? AND workflow = ?", owner), "WStart1", list(owner[['id']], workflow))
    do.call(db_insert, c(
      list(DB = DB, table = "workflow_runs", err_code = "WStart2"),
      stats::setNames(list(owner[['id']]), owner[['col']]),
      list(workflow = workflow, answers = json, step = as.integer(step), settings = "{}", user_id = user_id, who = who) ))
  })
  workflow_run(DB, owner, workflow)
}


#______________________________________________________________________________
# Routes (`R/routes.R`).

#' A workflow's description for the browser and for tools.
#' @noRd
workflow_meta_json <- function (wf) {
  list(
    id          = unbox(wf[['id']]),
    title       = unbox(wf[['title']]),
    question    = unbox(wf[['question']]),
    description = unbox(wf[['description']]),
    n_steps     = unbox(length(wf[['steps']])),
    n_asks      = unbox(length(wf[['asks']])) )
}

#' A resolved step for the browser.
#' @noRd
workflow_step_json <- function (s) {
  empty <- structure(list(), names = character(0))
  list(
    number   = unbox(s[['number']]),
    page     = unbox(s[['page']]),
    label    = unbox(s[['label']]),
    title    = unbox(s[['title']]),
    say      = unbox(s[['say']]),
    status   = unbox(s[['status']]),
    message  = if (!is.null(s[['message']])) unbox(s[['message']]),
    needs    = if (!is.null(s[['needs']])) needs_json(s[['needs']]),
    notes    = as.list(s[['notes']]),
    request  = page_schema_json(if (length(s[['request']])) s[['request']] else empty),
    settings = page_schema_json(if (length(s[['settings']])) s[['settings']] else empty) )
}

#' The project's summary and state in force, for a handler that has `BIOM`.
#' @noRd
workflow_context <- function (REQ, BIOM) {
  summary <- known_summary(REQ) %||% BIOM
  list(summary = summary, state = state_effective(state_parse(REQ[['SESSION']][['state']]), summary[['detected']]))
}


#' The workflows, for the open project: each with what the project lacks
#' for it (and how to supply that), and where the user stands in it.
#' @return list(workflows, project)
#' @noRd
api_workflow_list <- function (REQ) {
  with_biom_data(REQ, function (BIOM) {
    x    <- workflow_context(REQ, BIOM)
    runs <- workflow_runs(REQ[['DB']], working_copy(REQ[['SESSION']]))
    list(
      workflows = unname(lapply(workflows(), function (wf) {
        missing <- workflow_missing(wf, x[['summary']], x[['state']])
        c(workflow_meta_json(wf), list(
          met     = unbox(length(missing) == 0),
          missing = lapply(missing, function (m) lapply(m, unbox)),
          run     = workflow_run_json(runs[[wf[['id']]]], shows_names(REQ[['SESSION']])) ))
      })),
      project = workflow_project_json(x[['summary']], x[['state']]) )
  })
}


#' What the questionnaire confirms rather than asks: the data type, the
#' size and the roles, in words.
#' @noRd
workflow_project_json <- function (summary, state) {
  roles <- state[['roles']] %||% list()
  said  <- vapply(names(roles), FUN.VALUE = "", function (r) role_said(r, roles[[r]]))
  list(
    data_type   = unbox(state[['data_type']]),
    data_words  = unbox(data_type_words[[state[['data_type']]]]),
    n_samples   = unbox(as.integer(summary[['n_samples']] %||% NA)),
    tree        = unbox(isTRUE(as.logical(summary[['tree']]))),
    roles       = as.list(unname(said)),
    preparation = unbox(preparation_text(state)) )
}


#' A role and its columns in words: "sample groups: status", "control
#' samples: type (blank, kit)".
#' @noRd
role_said <- function (role, value) {
  what <- if (is.list(value) && !is.null(value[['column']])) sprintf("%s (%s)", value[['column']], paste(unlist(value[['levels']]), collapse = ", "))
          else paste(unlist(value), collapse = ", ")
  sprintf("%s: %s", state_role_labels[[role]], what)
}


#' One workflow's questions for the open project, with their current
#' answers, and what the project lacks for it.
#' @return list(workflow, asks, missing, project, run)
#' @noRd
api_workflow_questions <- function (REQ, workflow) {
  wf <- workflow_get(workflow)
  with_biom_data(REQ, function (BIOM) {
    x   <- workflow_context(REQ, BIOM)
    run <- workflow_run(REQ[['DB']], working_copy(REQ[['SESSION']]), workflow)
    list(
      workflow = workflow_meta_json(wf),
      asks     = page_schema_json(workflow_asks(wf, x[['summary']], x[['state']], run[['answers']])),
      missing  = lapply(workflow_missing(wf, x[['summary']], x[['state']]), function (m) lapply(m, unbox)),
      project  = workflow_project_json(x[['summary']], x[['state']]),
      run      = workflow_run_json(run, shows_names(REQ[['SESSION']])) )
  })
}


#' Start a workflow (or start it again) with the questionnaire's answers:
#' the roles they set go into the project's state (in the working copy, as
#' the confirmation screen's do), the run is stored, and the workflow comes
#' back resolved for the project.
#' @return list(workflow, run, steps, BIOM)
#' @noRd
api_workflow_start <- function (REQ, workflow, answers = NULL) {
  wf <- workflow_get(workflow)
  with_biom_data(REQ, function (BIOM) {
    x <- workflow_context(REQ, BIOM)
    missing <- workflow_missing(wf, x[['summary']], x[['state']])
    if (length(missing) > 0)
      stop_user(sprintf("This project lacks what the workflow needs: %s.", paste(vapply(missing, `[[`, "", "what"), collapse = "; ")))
    got <- workflow_answers_check(wf, answers, x[['summary']], x[['state']])
    if (!is.null(got[['state']])) {
      update_state(REQ, got[['state']])
      x <- workflow_context(REQ, BIOM)
    }
    steps <- workflow_resolve(wf, x[['summary']], x[['state']], got[['answers']])
    if (length(steps) == 0) stop_user("None of this workflow's steps applies to these answers.")
    run <- workflow_run_start(REQ, workflow, got[['answers']], steps[[1]][['number']])
    list(
      workflow = workflow_meta_json(wf),
      run      = workflow_run_json(run, shows_names(REQ[['SESSION']])),
      steps    = lapply(steps, workflow_step_json),
      BIOM     = session_biom(REQ, x[['summary']]) )
  })
}


#' A workflow resolved for the open project, with the answers given (or
#' the defaults, when it was not started), and where the user stands.
#' @return list(workflow, run, steps, missing)
#' @noRd
api_workflow_steps <- function (REQ, workflow) {
  wf <- workflow_get(workflow)
  with_biom_data(REQ, function (BIOM) {
    x   <- workflow_context(REQ, BIOM)
    run <- workflow_run(REQ[['DB']], working_copy(REQ[['SESSION']]), workflow)
    list(
      workflow = workflow_meta_json(wf),
      run      = workflow_run_json(run, shows_names(REQ[['SESSION']])),
      steps    = lapply(workflow_resolve(wf, x[['summary']], x[['state']], run[['answers']]), workflow_step_json),
      missing  = lapply(workflow_missing(wf, x[['summary']], x[['state']]), function (m) lapply(m, unbox)) )
  })
}


#' Save where the user stands in a started workflow: the current step,
#' and the settings they changed on a step (or `reset` it to the
#' suggested settings), and that they left the last step for the Report.
#'
#' @param step      The current step's number.
#' @param settings  The settings of step `of` as the page keeps them, or
#'                  `NULL` to leave them.
#' @param of        Which step `settings` or `reset` are for; the current
#'                  one when left out.
#' @return list(run)
#' @noRd
api_workflow_progress <- function (REQ, workflow, step, settings = NULL, of = NULL, reset = FALSE, finished = FALSE) {

  wf  <- workflow_get(workflow)
  DB  <- REQ[['DB']]
  run <- workflow_run(DB, working_copy(REQ[['SESSION']]), workflow)
  if (is.null(run)) stop_user("This workflow has not been started for this project. Answer its questions first.")

  n <- length(wf[['steps']])
  if (step < 1L || step > n) stop_user(sprintf("Argument 'step' must be a step of this workflow, 1 to %i.", n))
  of <- of %||% step
  if (of < 1L || of > n) stop_user(sprintf("Argument 'of' must be a step of this workflow, 1 to %i.", n))

  all <- run[['settings']]
  if (isTRUE(reset)) all[[as.character(of)]] <- NULL
  if (!is.null(settings)) {
    # As the page keeps them, so that a list of one stays a list.
    settings <- tryCatch(fromJSON(settings, simplifyVector = FALSE), error = function (e) NA)
    if (!is.list(settings) || (length(settings) > 0 && is.null(names(settings))) || length(setdiff(names(settings), c("v", "o", "p", "q", "r", "b", "f"))))
      stop_user("Argument 'settings' must be a page's settings: v, o, p, q, r, b and f, as JSON.")
    all[[as.character(of)]] <- if (length(settings)) settings else structure(list(), names = character(0))
  }
  json <- settings_json(if (length(all)) all else structure(list(), names = character(0)))
  if (nchar(json) > workflow_settings_max * n) stop_user("These settings are too large to keep.")

  sql <- paste(
    "UPDATE workflow_runs SET step = ?, settings = ?, updated_utc = CURRENT_TIMESTAMP, changed = 1,",
    "finished_utc = CASE WHEN ? THEN COALESCE(finished_utc, CURRENT_TIMESTAMP) ELSE finished_utc END",
    "WHERE run_id = ?" )
  db_query(DB, sql, "WProg1", list(as.integer(step), json, isTRUE(finished), run[['run_id']]))

  list(run = workflow_run_json(workflow_run(DB, working_copy(REQ[['SESSION']]), workflow), shows_names(REQ[['SESSION']])))
}


#' Forget where the user stood in a workflow (its answers stay in the
#' project's roles; its kept results stay in the Report).
#' @return list(ok)
#' @noRd
api_workflow_forget <- function (REQ, workflow) {
  workflow_get(workflow)
  owner <- working_copy(REQ[['SESSION']])
  db_query(REQ[['DB']], owner_sql("DELETE FROM workflow_runs WHERE {owner} = ? AND workflow = ?", owner), "WForg1", list(owner[['id']], workflow))
  list(ok = unbox(TRUE))
}


#' What the Report says a kept result came from: the workflow's title and
#' the step's, or `NULL` for a result kept in Explore (or from a workflow
#' that is no longer shipped).
#' @noRd
workflow_label <- function (workflow, step = NULL) {
  if (is.null(workflow) || length(workflow) != 1 || is.na(workflow)) return (NULL)
  wf <- tryCatch(workflows()[[workflow]], error = function (e) NULL)
  if (is.null(wf)) return (NULL)
  s <- if (!is.null(step) && !is.na(step) && step >= 1 && step <= length(wf[['steps']])) wf[['steps']][[step]]
  if (is.null(s)) return (sprintf("Guided Analysis: %s", wf[['title']]))
  sprintf("Guided Analysis: %s, step %i, %s", wf[['title']], as.integer(step), s[['title']])
}
