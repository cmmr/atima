#______________________________________________________________________________
# What a project knows about itself (REVAMP.md, "Project state"): the kind
# of values its table holds, what its metadata columns are, and the
# preparation every analysis page starts from.
#
# The state is JSON, kept with the project's draft and copied to the
# project when it is saved, like its stored file. It is changed through one
# route, `POST /api/project/state`. What is stored is what the user
# confirmed; `{}` means nothing has been confirmed yet. Until then the data
# type and the columns' classes come from the file (`detect_project()`,
# run by a worker when the project's summary is made), the guessed sample
# groups are the groups (no other role is set), and the browser shows the
# confirmation screen. "Skip for now" stores the detected data type and no
# roles, and the screen is not shown again.
#
#   {
#     "confirmed": true,
#     "data_type": "counts",
#     "roles": { "group": ["status"], "subject": "patient", "time": "day",
#                "batch": "run", "control": {"column": "type", "levels": ["blank"]},
#                "covariates": ["age"] },
#     "columns": { "status": "categorical", "age": "numeric", "barcode": "ignore" },
#     "preparation": {
#       "samples": { "type": ["stool"] },
#       "rank":    "Genus",
#       "depth":   { "route": "rarefy", "depth": 5000, "seed": 0 },
#       "filter":  { "detection": 0.001, "prevalence": 0.1 } } }
#
# Everything here is a function of plain lists, so the main process can
# check a state against a project's summary without a worker.
#______________________________________________________________________________


# The data types, and how they are said in a sentence.
data_types <- c("counts", "proportions", "abundances")

data_type_words <- c(
  counts      = "whole-number counts",
  proportions = "relative abundances (proportions)",
  abundances  = "abundances that are not whole numbers" )


# The roles a metadata column can have. `many` roles hold several columns;
# `levels` roles hold a column and some of its values.
state_roles <- c(
  "group", "subject", "time", "batch", "control", "covariates",
  "concentration", "load", "latitude", "longitude", "source", "sink" )

state_roles_many   <- c("group", "covariates")
state_roles_levels <- c("control", "source", "sink")

# What each role is called on the confirmation screen and in messages.
state_role_labels <- c(
  group         = "sample groups",
  subject       = "subject (the individual each sample came from)",
  time          = "time",
  batch         = "batch",
  control       = "negative controls",
  covariates    = "covariates",
  concentration = "DNA concentration",
  load          = "microbial load",
  latitude      = "latitude",
  longitude     = "longitude",
  source        = "source samples",
  sink          = "sink samples" )


#______________________________________________________________________________
#' The state of a project that nothing has been confirmed for, given what
#' was detected from its file. Its sample groups are those guessed, so
#' that a page comparing groups runs before anyone opens the roles; the
#' other guesses (controls leave samples out, a subject or a time changes
#' the model) wait to be confirmed.
#'
#' @param detected  From `detect_project()`: `list(data_type, columns,
#'                  roles, depth)`.
#' @return A complete state.
#' @noRd
state_default <- function (detected) {
  detected <- plain_detected(detected)
  out <- list(
    confirmed   = FALSE,
    data_type   = detected[['data_type']] %||% "counts",
    roles       = guessed_group(detected),
    columns     = detected[['columns']] %||% list(),
    preparation = preparation_default(detected[['data_type']] %||% "counts", detected[['depth']], detected[['rank']]) )
  # The roles nobody chose, which a page that uses them says it chose for
  # the user (`wired_from()`), and whether the depth is atima's choice
  # (`page_auto_depth()`); not part of the state that is stored.
  attr(out, "guessed")    <- names(out[['roles']])
  attr(out, "depth_auto") <- identical(out[['preparation']][['depth']][['route']], "rarefy")
  attr(out, "rank_auto")  <- !is.null(out[['preparation']][['rank']])
  out
}


#' The guessed sample groups as roles: `list(group = <column>)`, or none.
#' A guess that is no longer a categorical column (an older summary) is
#' left out.
#' @param detected  From `plain_detected()`.
#' @noRd
guessed_group <- function (detected) {
  col <- detected[['roles']][['group']]
  col <- if (length(col) > 0) as.character(unlist(col))[[1]]
  if (is.null(col) || !identical(detected[['columns']][[col]], "categorical")) return (list())
  list(group = col)
}


#' What was detected, without the classes `unbox()` gave its single values
#' for JSON, so that it compares with plain strings.
#' @noRd
plain_detected <- function (detected) {
  list(
    data_type = if (!is.null(detected[['data_type']])) as.character(detected[['data_type']]),
    columns   = lapply(detected[['columns']], as.character),
    roles     = detected[['roles']],
    depth     = if (!is.null(detected[['depth']])) as.integer(detected[['depth']]),
    rank      = if (length(detected[['rank']]) == 1) as.character(detected[['rank']]) )
}


#' The preparation a project starts with: all samples, the features as
#' uploaded, and counts rarefied to the default depth (anything else as is,
#' since only whole numbers can be rarefied).
#' @param depth  The default depth (`default_depth()`).
#' @noRd
preparation_default <- function (data_type, depth = NULL, rank = NULL) {
  list(
    samples = list(),
    rank    = rank,
    depth   = if (identical(data_type, "counts") && !is.null(depth))
      list(route = "rarefy", depth = as.integer(depth), seed = 0L)
    else
      list(route = "as_is") )
}


#______________________________________________________________________________
#' The state that is in force: what is stored, with what was never set
#' taken from the defaults.
#'
#' @param stored    The stored state, parsed (a list; empty when nothing was
#'                  confirmed).
#' @param detected  From `detect_project()`.
#' @return A complete state.
#' @noRd
state_effective <- function (stored, detected) {

  out <- state_default(detected)
  if (any(column_unsafe(names(out[['columns']])))) {
    out[['columns']] <- columns_usable(out[['columns']])
    out[['roles']]   <- roles_not_ignored(out[['roles']], out[['columns']])
  }
  if (!is.list(stored) || length(stored) == 0) return (out)

  for (key in c("confirmed", "data_type", "roles"))
    if (!is.null(stored[[key]])) out[[key]] <- stored[[key]]
  if (!is.null(stored[['roles']])) attr(out, "guessed") <- character(0)

  if (!is.null(stored[['columns']]))
    out[['columns']] <- columns_usable(utils::modifyList(out[['columns']], stored[['columns']]))

  # A role whose column is ignored is not set: the pages never see the
  # column (`column_edits()`), as the roles screen never offers it. A
  # state stored before roles on ignored columns were refused may have one.
  out[['roles']] <- roles_not_ignored(out[['roles']], out[['columns']])

  if (!is.null(stored[['preparation']]))
    for (key in c("samples", "depth", "filter"))
      if (key %in% names(stored[['preparation']]))
        out[['preparation']][key] <- list(stored[['preparation']][[key]])

  # The rank: one the user chose (".otu": the features as uploaded), else
  # atima's (`auto_rank()`), which a run that needs the tree's tips takes
  # back to the features (`request_needs_tree()`).
  rank <- stored[['preparation']][['rank']]
  if (is_scalar_character(rank) && nzchar(rank))
    out[['preparation']]['rank'] <- list(if (identical(rank, ".otu")) NULL else rank)
  rank_auto <- !(is_scalar_character(rank) && nzchar(rank)) && !is.null(out[['preparation']][['rank']])

  # A depth the user never chose is the default, and the default leaves the
  # control samples out of its choice (`state_default_depth()`).
  if (identical(out[['data_type']], "counts") && depth_is_default(stored, detected)) {
    depth <- state_default_depth(detected, out[['roles']])
    out[['preparation']][['depth']] <- if (is.null(depth)) list(route = "as_is") else list(route = "rarefy", depth = depth, seed = 0L)
  }

  # Only whole numbers can be rarefied.
  if (!identical(out[['data_type']], "counts"))
    out[['preparation']][['depth']] <- list(route = "as_is")

  attr(out, "depth_auto") <- identical(out[['preparation']][['depth']][['route']], "rarefy") && depth_is_default(stored, detected)
  attr(out, "rank_auto")  <- rank_auto
  out
}


#' A state that was stored, in force again: a kept result's, or the project's
#' own when a worker makes the checks. What is stored was checked when it
#' was given (`check_state()`), but by the rules and against the data of
#' then, so it is checked again. A role of a column that is ignored now is left
#' out, as `state_effective()` does; anything else that does not suit the
#' project stops: another state would give another result under the same
#' name.
#' @param stored  From `state_parse()`.
#' @noRd
state_replayed <- function (stored, summary) {
  if (length(stored) > 0) {
    x <- stored
    if (is.list(x) && is.list(x[['columns']])) x[['columns']] <- columns_usable(x[['columns']])
    if (is.list(x) && is.list(x[['roles']])) x[['roles']] <- roles_not_ignored(
      x[['roles']], utils::modifyList(columns_usable(plain_detected(summary[['detected']])[['columns']] %||% list()), as.list(x[['columns']])))
    tryCatch(check_state(x, summary), error = function (e)
      stop_user("The project's settings that go with this no longer suit it: the state ", plain_message(e), "."))
    stored <- x
  }
  state_effective(stored, summary[['detected']])
}


#' The columns' classes with those that no analysis can be given
#' (`column_unsafe()`) ignored, whatever class the project says they have.
#' @noRd
columns_usable <- function (columns) {
  for (name in names(columns)[column_unsafe(names(columns))]) columns[[name]] <- "ignore"
  columns
}


#' Roles without the columns that are ignored: a role of several columns
#' keeps the others; any other role whose column is ignored is left out.
#' @param columns  The columns' classes in force, by column.
#' @noRd
roles_not_ignored <- function (roles, columns) {
  ignored <- names(Filter(function (k) identical(as.character(unlist(k)), "ignore"), columns %||% list()))
  if (length(ignored) == 0 || length(roles) == 0) return (roles)
  for (role in names(roles)) {
    value <- roles[[role]]
    if (role %in% state_roles_many) {
      value <- setdiff(as.character(unlist(value)), ignored)
      roles[role] <- list(if (length(value) > 0) value)
    } else {
      col <- if (is.list(value)) value[['column']] else value
      if (any(as.character(unlist(col)) %in% ignored)) roles[role] <- list(NULL)
    }
  }
  Filter(Negate(is.null), roles)
}


#______________________________________________________________________________
#' The default rarefying depth of a project with these roles: the rule of
#' `default_depth()`, applied to the samples that are not controls when the
#' control role is set (blanks have few reads, and would pull the default
#' down to theirs). Controls are left out of the pages that rarefy anyway.
#'
#' @param detected  From `detect_project()`, with `depths_by`, the samples'
#'                  totals by value of each categorical column. A summary
#'                  made before it had them gives the default over all
#'                  samples.
#' @param roles     The roles in force.
#' @return A number of reads, or `NULL` when no sample has any.
#' @noRd
state_default_depth <- function (detected, roles = list()) {

  all     <- if (!is.null(detected[['depth']])) as.integer(detected[['depth']])
  control <- roles[['control']]
  by      <- detected[['depths_by']][[as.character(control[['column']] %||% "")]]

  if (is.null(control) || is.null(by)) return (all)

  levels <- as.character(unlist(control[['levels']]))
  sums   <- c(unlist(by[['by']][setdiff(names(by[['by']]), levels)]), unlist(by[['na']]))
  default_depth(as.numeric(sums)) %||% all
}


#' Is the depth of a stored state the default, which follows the roles?
#'
#' A state that leaves the depth out has the default. So does one whose
#' depth is the default over all samples with seed 0: until the default
#' left the controls out, the confirmation screen stored that number for
#' every project it confirmed, though nobody had chosen it. A depth stored
#' as `chosen` (the user confirmed it: the new project's steps, "Rarefy to"
#' in the Preparation dialog) is not, whatever its number.
#' @noRd
depth_is_default <- function (stored, detected) {
  prep <- stored[['preparation']]
  if (!is.list(prep) || !("depth" %in% names(prep)) || is.null(prep[['depth']])) return (TRUE)
  depth <- prep[['depth']]
  if (isTRUE(depth[['chosen']])) return (FALSE)
  !is.null(detected[['depth']]) && identical(depth[['route']], "rarefy") &&
    identical(as.integer(depth[['depth']]), as.integer(detected[['depth']])) &&
    identical(as.integer(depth[['seed']] %||% 0L), 0L)
}


#' A state about to be stored, with its depth left out when it is only the
#' default the user was shown, so that it goes on following the roles (the
#' confirmation screen, the preparation editor and a tool all send the
#' state whole, the default depth with it). A depth the user chose (other
#' than the default, or sent as `chosen`), or a seed other than 0, is kept.
#'
#' @param state   The new state (`check_state()`).
#' @param before  The stored state it replaces (`state_parse()`).
#' @noRd
state_keep_default_depth <- function (state, before, detected) {

  depth <- state[['preparation']][['depth']]
  if (is.null(depth) || !identical(depth[['route']], "rarefy") || !identical(as.integer(depth[['seed']] %||% 0L), 0L) || isTRUE(depth[['chosen']]))
    return (state)

  # The default the user was shown: under the roles stored before (if they
  # had no depth of their own), or under the new roles.
  shown <- c(
    if (depth_is_default(before, detected)) state_default_depth(detected, before[['roles']] %||% list()),
    state_default_depth(detected, state[['roles']] %||% list()),
    if (depth_is_default(before, detected)) detected[['depth']] )

  if (as.integer(depth[['depth']]) %in% as.integer(shown))
    state[['preparation']][['depth']] <- NULL

  state
}


#______________________________________________________________________________
#' Parse a stored state. A state that is not valid JSON counts as empty.
#' @noRd
state_parse <- function (json) {
  if (!is_scalar_character(json) || is.na(json) || !nzchar(json)) return (list())
  tryCatch(
    expr  = json_read(json),
    error = function (e) list() )
}


#' A state as the JSON text that is stored.
#' @noRd
state_json <- function (state) {
  if (length(state) == 0) return ("{}")
  as.character(toJSON(state_unboxed(state), null = "null", digits = NA))
}


#' A state with its single values unboxed, the way it is sent and stored:
#' roles and samples that can hold several values stay arrays.
#' @noRd
state_unboxed <- function (state) {

  one <- function (x) if (is.null(x)) NULL else unbox(x)

  roles <- lapply(names(state[['roles']]), function (role) {
    value <- state[['roles']][[role]]
    if (role %in% state_roles_many)   return (as.character(value))
    if (role %in% state_roles_levels) return (list(column = one(value[['column']]), levels = as.character(value[['levels']])))
    one(value)
  })
  names(roles) <- names(state[['roles']])

  prep <- state[['preparation']]

  c(
    if (!is.null(state[['confirmed']])) list(confirmed = one(isTRUE(state[['confirmed']]))),
    if (!is.null(state[['data_type']])) list(data_type = one(state[['data_type']])),
    if (!is.null(state[['roles']]))     list(roles = if (length(roles)) roles else structure(list(), names = character(0))),
    if (!is.null(state[['columns']]))   list(columns = if (length(state[['columns']])) lapply(state[['columns']], one) else structure(list(), names = character(0))),
    if (!is.null(prep)) list(preparation = c(
      list(
        samples = if (length(prep[['samples']])) lapply(prep[['samples']], prep_condition_json) else structure(list(), names = character(0)),
        rank    = one(prep[['rank']]) ),
      # Left out, the depth is the default (`check_preparation()`).
      if (!is.null(prep[['depth']])) list(depth = lapply(prep[['depth']], one)),
      if (!is.null(prep[['filter']])) list(filter = lapply(prep[['filter']], one)) )) )
}


#______________________________________________________________________________
#' Check a state sent by the browser against the project's summary.
#'
#' The state is given whole: what is left out is not set. A role that is
#' set must name columns the project has and does not ignore; a control's
#' levels must be values of its column; the preparation's samples, rank and
#' depth must be ones the project can have; and proportions and other
#' abundances cannot be rarefied.
#'
#' @param state    The state, as parsed from the request's JSON.
#' @param summary  The project's summary (`biom_summary()`).
#' @return The state, cleaned. Stops with an error whose message completes
#'         "Argument 'state' ...".
#' @noRd
check_state <- function (state, summary) {

  if (!is.list(state) || is.data.frame(state) || (length(state) > 0 && is.null(names(state))))
    stop("must be a set of named parts")

  unknown <- setdiff(names(state), c("confirmed", "data_type", "roles", "columns", "preparation"))
  if (length(unknown) > 0) stop("has an unknown part '", log_truncate(unknown[[1]], 40L), "'")

  fields <- summary_fields(summary)
  cols   <- setdiff(names(fields), ".sample")
  shown  <- function (x) log_truncate(as.character(x), 60L)

  column <- function (x, what, class = NULL) {
    if (!is_scalar_character(x) || is.na(x)) stop("needs one column for ", what)
    if (!x %in% cols) stop("names a column, '", shown(x), "', that this project does not have")
    if (!is.null(class) && !identical(fields[[x]][['class']], class))
      stop("needs a ", class, " column for ", what, ", and '", shown(x), "' is not")
    x
  }

  out <- list(confirmed = isTRUE(state[['confirmed']]))

  # Data type.
  detected <- plain_detected(summary[['detected']])
  type     <- state[['data_type']] %||% detected[['data_type']] %||% "counts"
  if (!is_one_of(type, data_types)) stop("has a data type that is not one of: ", paste(data_types, collapse = ", "))
  if (type == "counts" && !identical(detected[['data_type']], "counts"))
    stop("says the data are whole-number counts, but they are not")
  out[['data_type']] <- type

  # Roles.
  roles <- state[['roles']] %||% list()
  if (!is.list(roles) || (length(roles) > 0 && is.null(names(roles)))) stop("has roles that are not named")
  bad <- setdiff(names(roles), state_roles)
  if (length(bad) > 0) stop("has an unknown role '", shown(bad[[1]]), "'")

  # A role cannot name a column that is ignored, by the classes this state
  # gives or else as detected: the pages never see it.
  ignored <- function (x) {
    kind <- if (is.list(state[['columns']])) state[['columns']][[x]]
    kind <- if (!is.null(kind)) as.character(unlist(kind)) else detected[['columns']][[x]]
    identical(kind, "ignore")
  }
  role_column <- function (x, what, class = NULL) {
    x <- column(x, what, class)
    if (ignored(x)) stop("names a column, '", shown(x), "', for ", what, " that is ignored")
    x
  }

  out[['roles']] <- list()
  for (role in names(roles)) {

    value <- roles[[role]]
    if (is.null(value) || length(value) == 0) next
    what  <- state_role_labels[[role]]

    if (role %in% state_roles_many) {
      value <- unlist(value)
      if (!is.character(value) || anyDuplicated(value)) stop("needs distinct columns for ", what)
      for (v in value) role_column(v, what)
      out[['roles']][[role]] <- unname(value)

    } else if (role %in% state_roles_levels) {
      if (!is.list(value)) stop("needs a column and its values for ", what)
      col    <- role_column(value[['column']], what, "categorical")
      levels <- as.character(unlist(value[['levels']]))
      if (length(levels) == 0) stop("needs at least one value of '", shown(col), "' for ", what)
      unknown <- setdiff(levels, as.character(unlist(fields[[col]][['levels']])))
      if (length(unknown) > 0) stop("names a value, '", shown(unknown[[1]]), "', that '", shown(col), "' does not have")
      out[['roles']][[role]] <- list(column = col, levels = levels)

    } else {
      class <- if (role %in% c("time", "concentration", "load", "latitude", "longitude")) "numeric"
      if (role == "time") class <- NULL
      out[['roles']][[role]] <- role_column(unlist(value), what, class)
    }
  }

  # Columns.
  columns <- state[['columns']] %||% list()
  if (!is.list(columns) || (length(columns) > 0 && is.null(names(columns)))) stop("has column classes that are not named")
  out[['columns']] <- list()
  for (col in names(columns)) {
    column(col, "a class")
    kind <- unlist(columns[[col]])
    if (!is_one_of(kind, c("categorical", "numeric", "ignore")))
      stop("gives '", shown(col), "' a class that is not categorical, numeric or ignore")
    if (kind != "ignore" && column_unsafe(col))
      stop("gives '", shown(col), "' a class, but ", column_unsafe_why)
    if (kind == "numeric" && !identical(fields[[col]][['class']], "numeric"))
      stop("makes '", shown(col), "' numeric, but its values are not numbers")
    out[['columns']][[col]] <- kind
  }

  out[['preparation']] <- check_preparation(state[['preparation']] %||% list(), summary, type, fields, chosen = TRUE)

  out
}


#' The preparation's part of `check_state()`.
#' @param chosen  Keep that the user chose the depth (`chosen = TRUE` in a
#'                depth to rarefy to, `depth_is_default()`): for the state
#'                that is stored; a page's own preparation does not need it.
#' @noRd
check_preparation <- function (prep, summary, type, fields = summary_fields(summary), chosen = FALSE) {

  if (!is.list(prep)) stop("has a preparation that is not a set of named parts")
  unknown <- setdiff(names(prep), c("samples", "rank", "depth", "filter"))
  if (length(unknown) > 0) stop("has an unknown part of the preparation, '", log_truncate(unknown[[1]], 40L), "'")

  shown <- function (x) log_truncate(as.character(x), 60L)
  out   <- list(samples = list())

  # Samples: a condition on each column they are chosen by (values of a
  # categorical column, a range of a numeric one; `R/prep-samples.R`).
  samples <- prep[['samples']] %||% list()
  if (!is.list(samples) || (length(samples) > 0 && is.null(names(samples)))) stop("keeps samples by values that are not named by column")
  for (col in names(samples)) {
    if (!col %in% names(fields) || !as.character(fields[[col]][['class']]) %in% c("categorical", "numeric"))
      stop("keeps samples by a column, '", shown(col), "', that is not a categorical column of this project")
    out[['samples']][col] <- list(check_prep_condition(col, samples[[col]], fields[[col]], shown))
  }

  # Rank: a taxonomic rank, or ".otu" for the features as uploaded (and
  # `null`, as the state in force says it and as older settings did); left
  # out, atima's (`auto_rank()`).
  rank <- prep[['rank']]
  if (length(rank) > 0 && !identical(rank, ".otu")) {
    ranks <- setdiff(as.character(unlist(summary[['ranks']])), ".otu")
    if (!is_one_of(rank, ranks)) stop("has a rank that this project does not have")
  }
  if (length(rank) > 0) out[['rank']] <- rank else if ("rank" %in% names(prep)) out[['rank']] <- ".otu"

  # The filter of the taxa; left out, every taxon is kept.
  if (length(prep[['filter']]) > 0) out[['filter']] <- check_prep_filter(prep[['filter']], summary, type)

  # Depth. Left out, it is the default: rarefied to the detected depth, for
  # counts.
  depth <- prep[['depth']]
  if (is.null(depth)) return (out)
  if (!is.list(depth)) stop("has a depth that is not a route ('rarefy' or 'as_is') with its settings")
  route <- depth[['route']]
  if (!is_one_of(route, c("rarefy", "as_is"))) stop("has a depth that is neither 'rarefy' nor 'as_is'")

  if (route == "rarefy") {
    if (type != "counts") stop("rarefies values that are not whole-number counts")
    n    <- depth[['depth']]
    seed <- depth[['seed']] %||% 0L
    if (!is_scalar_integerish(n) || n < 1) stop("needs a depth of at least one read to rarefy to")
    if (!is_scalar_integerish(seed) || seed < 0) stop("needs a seed that is a whole number, zero or more")
    most <- max(c(0, unlist(summary[['depths']])))
    if (n > most) stop("rarefies to ", as.integer(n), " reads, but no sample has that many")
    if (!is.null(depth[['chosen']]) && !(is.logical(depth[['chosen']]) && length(depth[['chosen']]) == 1 && !is.na(depth[['chosen']])))
      stop("says whether the depth was chosen with something that is not true or false")
    out[['depth']] <- c(list(route = "rarefy", depth = as.integer(n), seed = as.integer(seed)),
                        if (chosen && isTRUE(depth[['chosen']])) list(chosen = TRUE))
  } else {
    out[['depth']] <- list(route = "as_is")
  }

  out
}


#' Check the filter of the taxa: those found in enough samples are kept.
#'
#' Both numbers are `mieco::filter_features()`'s: `prevalence`, the samples a
#' taxon must be found in, a share of them when it is below 1, else how many,
#' and "all" for every one; `detection`, what counts as found, a share of the
#' sample's total when it is below 1, else in the table's units, and 0 for
#' anything above zero. A prevalence of 0 filters nothing, which is how a page
#' leaves out the project's filter.
#' @return `list(detection, prevalence)`.
#' @noRd
check_prep_filter <- function (filter, summary, type) {
  if (!is.list(filter) && !is.numeric(filter)) stop("has a filter that is not a set of named parts")
  filter  <- as.list(filter)
  unknown <- setdiff(names(filter), c("detection", "prevalence"))
  if (is.null(names(filter)) || length(unknown) > 0) stop("has a filter with parts other than 'detection' and 'prevalence'")
  number <- function (x) is.numeric(x) && length(x) == 1 && is.finite(x) && x >= 0
  whole  <- function (x) abs(x - round(x)) < 1e-9
  found  <- filter[['detection']]  %||% 0
  most   <- filter[['prevalence']] %||% 0
  if (!number(found)) stop("filters the taxa by an abundance that is not a number, zero or more")
  if (found >= 1 && type == "counts" && !whole(found)) stop("filters the taxa by a number of reads that is not whole")
  if (!identical(most, "all")) {
    if (!number(most)) stop("filters the taxa by a number of samples that is not a number, zero or more")
    if (most >= 1 && !whole(most)) stop("filters the taxa by a number of samples that is not whole")
    n <- as.numeric(summary[['n_samples']] %||% Inf)
    if (most > n) stop("filters the taxa to those found in ", most, " samples, but the project has ", n)
  }
  list(detection = as.numeric(found), prevalence = if (identical(most, "all")) "all" else as.numeric(most))
}


#' Does a preparation leave out any taxa (`check_prep_filter()`)?
#' @noRd
prep_filters <- function (prep) {
  most <- prep[['filter']][['prevalence']]
  length(most) == 1 && !identical(as.numeric(if (identical(most, "all")) 1 else most), 0)
}


#' The filter of the taxa in words: "found in at least 10% of the samples",
#' with the abundance that counts as found when it is more than none.
#' @noRd
prep_filter_text <- function (prep, short = FALSE) {
  share <- function (x) paste0(format(100 * x, digits = 4, scientific = FALSE, trim = TRUE), "%")
  big   <- function (x) format(x, big.mark = ",", digits = 6, scientific = FALSE, trim = TRUE)
  most  <- prep[['filter']][['prevalence']]
  found <- prep[['filter']][['detection']] %||% 0
  where <- if (identical(most, "all")) "every sample"
           else if (most < 1) paste("at least", share(most), "of the samples")
           else sprintf("at least %s sample%s", big(most), if (most == 1) "" else "s")
  if (short) where <- sub(" of the samples$", " of samples", where)
  paste0(
    "in ", where,
    if (found > 0) paste0(if (short) " at " else ", each at ", if (found < 1) paste0(share(found), if (short) "" else " of the sample") else big(found), " or more") )
}


#______________________________________________________________________________
#' A stored state made to fit the project's file again, after the file
#' changed under it: new metadata or taxonomy can take away columns,
#' values, ranks and the reads a depth needs, and a change of class can
#' make a column unfit for its role. What no longer fits is cleared, part
#' by part, by the rules of `check_state()`; columns a role names that are
#' left keep it, and so do values a preparation keeps that are left. A
#' depth no sample reaches any more becomes the default depth.
#'
#' @param stored   The stored state (`state_parse()`); empty if nothing
#'                 was confirmed, which stays empty.
#' @param summary  The summary of the new file.
#' @return `list(state, notes)`: `notes` says, for the user, what was
#'         cleared or changed.
#' @noRd
state_fit <- function (stored, summary) {

  notes <- character(0)
  if (!is.list(stored) || length(stored) == 0) return (list(state = stored, notes = notes))

  fields <- summary_fields(summary)
  fits   <- function (part) tryCatch({ check_state(part, summary); TRUE }, error = function (e) FALSE)
  out    <- stored

  if (!is.null(out[['data_type']]) && !fits(list(data_type = out[['data_type']])))
    out[['data_type']] <- NULL
  type <- out[['data_type']] %||% plain_detected(summary[['detected']])[['data_type']]

  # Column classes, of columns the project still has, as they still can be.
  if (!is.null(out[['columns']]))
    out[['columns']] <- Filter(Negate(is.null), lapply(stats::setNames(nm = names(out[['columns']])), function (col) {
      part <- stats::setNames(list(out[['columns']][[col]]), col)
      if (fits(list(columns = part))) out[['columns']][[col]] }))

  # Roles, checked with those classes: a column the new file makes one to
  # ignore (the same value everywhere), with no class of the user's, can
  # have no role either.
  classes <- utils::modifyList(plain_detected(summary[['detected']])[['columns']] %||% list(), out[['columns']] %||% list())
  ignored <- names(Filter(function (k) identical(as.character(unlist(k)), "ignore"), classes))
  for (role in names(out[['roles']])) {
    value <- out[['roles']][[role]]
    if (role %in% state_roles_many)
      value <- setdiff(intersect(as.character(unlist(value)), names(fields)), ignored)
    if (role %in% state_roles_levels && is.list(value))
      value[['levels']] <- intersect(as.character(unlist(value[['levels']])), as.character(unlist(fields[[as.character(value[['column']])[1]]][['levels']])))
    part <- stats::setNames(list(value), role)
    if (length(unlist(value)) > 0 && fits(list(data_type = type, roles = part, columns = out[['columns']]))) {
      out[['roles']][[role]] <- value
    } else {
      col <- as.character(unlist(if (is.list(value)) value[['column']] else out[['roles']][[role]]))
      out[['roles']][role] <- list(NULL)
      notes <- c(notes, if (length(col) == 1 && col %in% ignored)
        sprintf("The column the role '%s' named, '%s', is ignored now, so that role was cleared.", state_role_labels[[role]], col)
      else
        sprintf("The project no longer has the column the role '%s' named, so that role was cleared.", state_role_labels[[role]]))
    }
  }
  if (!is.null(out[['roles']])) out[['roles']] <- Filter(Negate(is.null), out[['roles']])

  # The preparation.
  prep <- out[['preparation']]
  if (is.list(prep)) {

    for (col in names(prep[['samples']])) {
      cond <- prep_condition(prep[['samples']][[col]])
      if (identical(cond[['kind']], "levels"))
        cond[['values']] <- intersect(cond[['values']], as.character(unlist(fields[[col]][['levels']])))
      keep <- prep_condition_stored(cond)
      part <- list(samples = stats::setNames(list(keep), col))
      if (length(unlist(keep)) > 0 && fits(list(preparation = part))) {
        prep[['samples']][col] <- list(keep)
      } else {
        prep[['samples']][col] <- list(NULL)
        notes <- c(notes, sprintf("The project no longer has the values of '%s' the preparation kept samples by, so they are all kept.", col))
      }
    }
    if (!is.null(prep[['samples']])) prep[['samples']] <- Filter(Negate(is.null), prep[['samples']])

    if (!is.null(prep[['rank']]) && !fits(list(preparation = list(rank = prep[['rank']])))) {
      notes <- c(notes, sprintf("The project no longer has the rank '%s', so the features are used as uploaded.", prep[['rank']]))
      prep['rank'] <- list(NULL)
    }

    depth <- prep[['depth']]
    if (!is.null(depth) && !fits(list(data_type = type, preparation = list(depth = depth)))) {
      fallback <- state_default_depth(summary[['detected']], out[['roles']] %||% list())
      if (identical(depth[['route']], "rarefy") && identical(type, "counts") && !is.null(fallback)) {
        prep[['depth']] <- list(route = "rarefy", depth = as.integer(fallback), seed = as.integer(depth[['seed']] %||% 0L))
        notes <- c(notes, sprintf(
          "No sample has %s reads any more, so the analyses now rarefy to %s.",
          format(as.integer(depth[['depth']]), big.mark = ","), format(as.integer(fallback), big.mark = ",") ))
      } else {
        prep[['depth']] <- list(route = "as_is")
      }
    }

    if (!is.null(prep[['filter']]) && !fits(list(data_type = type, preparation = list(filter = prep[['filter']])))) {
      prep[['filter']] <- NULL
      notes <- c(notes, "The filter of the taxa no longer fits the project, so every taxon is kept.")
    }

    out[['preparation']] <- prep
  }

  list(state = out, notes = notes)
}


#' A summary's fields as a list named by field, with plain strings for
#' their names and classes.
#' @noRd
summary_fields <- function (summary) {
  fields <- lapply(summary[['fields']] %||% list(), function (f) {
    f[['name']]  <- as.character(f[['name']])
    f[['class']] <- as.character(f[['class']])
    f
  })
  names(fields) <- vapply(fields, function (f) f[['name']], character(1))
  fields
}


#______________________________________________________________________________
#' The preparation as one line: "Genus, stool samples, rarefied to 5,000",
#' with middle dots between the parts.
#'
#' @param state    The state in force (`state_effective()`).
#' @param summary  The project's summary.
#' @return A string.
#' @noRd
preparation_text <- function (state, summary = NULL, rank = TRUE) {

  prep  <- state[['preparation']]
  parts <- character(0)

  # The rank, unless the page has none to choose (`rank = FALSE`).
  auto  <- if (isTRUE(attr(state, "rank_auto"))) " (auto)" else ""
  if (rank) parts <- c(parts, paste0(if (is.null(prep[['rank']])) "Features as uploaded" else prep[['rank']], auto))

  kept <- vapply(names(prep[['samples']]), FUN.VALUE = character(1), function (col) prep_condition_short(col, prep[['samples']][[col]]))
  parts <- c(parts, if (length(kept)) paste(paste(kept, collapse = ", "), "samples") else if (is.null(prep[['only']])) "all samples")
  if (!is.null(prep[['only']])) parts <- c(parts, "source and sink samples only")

  control <- state[['roles']][['control']]
  if (!is.null(control)) parts <- c(parts, if (identical(prep[['controls']], "keep")) "negative controls kept" else "negative controls left out")

  depth <- prep[['depth']]
  parts <- c(parts, if (identical(depth[['route']], "rarefy"))
    paste0("rarefied to ", format(depth[['depth']], big.mark = ",", scientific = FALSE),
      # The default, chosen from the samples that are not controls.
      if (!is.null(control) && !is.null(summary) && identical(as.integer(depth[['seed']] %||% 0L), 0L) &&
          identical(as.integer(depth[['depth']]), state_default_depth(summary[['detected']], state[['roles']]))) " (negative controls not counted)")
  else
    paste(data_type_short(state[['data_type']]), "as is"))
  if (prep_filters(prep)) parts <- c(parts, paste("taxa", prep_filter_text(prep, short = TRUE)))

  out <- paste(parts, collapse = " \u00b7 ")
  # Without the rank, the line starts with the samples: a capital.
  if (!rank) out <- paste0(toupper(substr(out, 1, 1)), substring(out, 2))
  out
}


#' The preparation of a page's results in two lines, for the box above
#' its controls: the table the results came from ("300 Genera x 58
#' Samples": its features at the preparation's rank, by its samples), and
#' what was done to it ("Rarefied to 1,300 (58/100)": the depth, and how
#' many of the samples the preparation selects by their metadata have it).
#' "auto: " says atima chose it: the project's default depth, or what a
#' page uses instead of the shared preparation (`prep_instead()`). A
#' number not known is left out. `preparation_text()` says it in full, as
#' the box's tooltip.
#' @param prep   The preparation in force for the page (`page_preparation()`).
#' @param sizes  What is known of the table: `features` (of `unfiltered`,
#'               with a filter of the taxa) and `kept` (its
#'               samples, those left after rarefying), and `selected` (the
#'               samples the preparation selects); any may be `NULL`. With a
#'               second project's table, which leaves out more samples after
#'               it, `rarefied` is how many rarefying left.
#' @return The two lines, joined by a newline.
#' @noRd
preparation_short <- function (prep, state, sizes = list(), auto = FALSE) {
  depth <- prep[['depth']]
  big   <- prep_number
  nf    <- sizes[['features']]
  nk    <- sizes[['kept']]
  ns    <- sizes[['selected']]
  nr    <- sizes[['rarefied']] %||% nk
  nall  <- sizes[['unfiltered']]
  what  <- rank_plural(prep[['rank']], nf)
  one   <- paste(c(
    if (!is.null(nf)) paste0(big(nf), if (!is.null(nall)) paste(" of", big(nall)), " ", what) else what,
    if (!is.null(nk)) sprintf("\u00d7 %s Sample%s", big(nk), if (nk == 1) "" else "s") ), collapse = " ")
  two   <- if (identical(depth[['route']], "rarefy"))
      paste0("Rarefied to ", big(depth[['depth']]), if (!is.null(nr) && !is.null(ns)) sprintf(" (%s/%s)", big(nr), big(ns)))
    else if (identical(state[['data_type']], "counts")) "Not rarefied"
    else { type <- data_type_short(state[['data_type']]); paste0(toupper(substr(type, 1, 1)), substring(type, 2)) }
  # The filter of the taxa: the first line has how many it was given, once known.
  if (prep_filters(prep) && is.null(nall)) two <- paste0(two, ", filtered")
  # The rank atima chose (`auto_rank()`) says so too.
  rank_auto <- isTRUE(attr(state, "rank_auto"))
  paste0(if (rank_auto) "auto: ", one, "\n", if (auto) "auto: ", two)
}


#' A number for the preparation box: with a thousands separator ("1,300"),
#' or, from a million, in millions to one decimal ("1.3 M"), so that the
#' line fits; the tooltip has it exactly (`preparation_facts()`).
#' @noRd
prep_number <- function (n) {
  n <- as.numeric(n)
  if (abs(n) >= 1e6) return (paste0(sub("\\.0$", "", sprintf("%.1f", n / 1e6)), " M"))
  format(n, big.mark = ",", scientific = FALSE, trim = TRUE)
}


#' The preparation of a page's results as a list of facts, exact, for the
#' box's tooltip: the rank and the features, the samples used, the samples
#' the metadata select and how many it left out, what was done to the
#' counts (the depth, the samples it left out), who chose it, and, where
#' the page uses its own instead of the shared one, what that is and why.
#' Only what is known for the result on screen.
#' @param sizes  As for `preparation_short()`, with `start`: the project's
#'               samples.
#' @param auto   Did atima choose the depth (`page_auto_depth()`)?
#' @param own    The page's own instead of the shared one (`prep_instead()`),
#'               if it is in force.
#' @param shared The shared preparation, when the page uses its own.
#' @noRd
preparation_facts <- function (prep, state, sizes = list(), auto = FALSE, own = NULL, shared = NULL, override = NULL, rank_shown = TRUE) {
  exact <- function (n) format(as.numeric(n), big.mark = ",", scientific = FALSE, trim = TRUE)
  depth <- prep[['depth']]
  nf <- sizes[['features']]; nk <- sizes[['kept']]; ns <- sizes[['selected']]; n0 <- sizes[['start']]
  nr <- sizes[['rarefied']] %||% nk
  rank <- if (is.null(prep[['rank']])) "features as uploaded (OTUs)" else prep[['rank']]
  out  <- c(
    # A page with no rank to choose says how many features, not the rank.
    if (rank_shown) sprintf("Rank: %s%s", rank, if (!is.null(nf)) sprintf(", %s features", exact(nf)) else "")
    else if (!is.null(nf)) sprintf("Features: %s", exact(nf)),
    if (!is.null(nk)) sprintf("Samples used: %s%s", exact(nk), if (!is.null(sizes[['rarefied']])) ", those the second project has too" else ""),
    if (length(prep[['samples']]) > 0) sprintf("Samples kept where %s",
      paste(vapply(names(prep[['samples']]), function (col) prep_condition_fact(col, prep[['samples']][[col]]), ""), collapse = "; ")),
    if (!is.null(prep[['only']])) "Only the source and the sink samples, as the project's roles name them",
    if (!is.null(ns)) sprintf("Samples selected by the metadata: %s", if (!is.null(n0) && n0 == ns) sprintf("all %s", exact(ns))
      else paste0(exact(ns), if (!is.null(n0)) sprintf(" of %s (%s left out)", exact(n0), exact(n0 - ns)))),
    if (identical(depth[['route']], "rarefy"))
      sprintf("Rarefied to %s reads%s", exact(depth[['depth']]),
              if (!is.null(nr) && !is.null(ns)) sprintf(", which left out %s sample%s", exact(ns - nr), if (ns - nr == 1) "" else "s") else "")
    else if (identical(state[['data_type']], "counts")) "Not rarefied: the counts as they are"
    else sprintf("%s, used as they are", paste0(toupper(substr(data_type_short(state[['data_type']]), 1, 1)), substring(data_type_short(state[['data_type']]), 2))),
    if (prep_filters(prep)) sprintf("Taxa kept: those found %s%s", prep_filter_text(prep),
      if (!is.null(nf) && !is.null(sizes[['unfiltered']])) sprintf(" (%s of %s)", exact(nf), exact(sizes[['unfiltered']])) else ""),
    if (!is.null(own)) paste0("Chosen for this page: ", own[['why']])
    else if (!is.null(override)) "Chosen by you, for this page only"
    else if (auto) "Depth chosen automatically: the project's default, from the samples' reads"
    else "Chosen by you, for the project" )
  if (!is.null(own) && !is.null(shared) && identical(shared[['depth']][['route']], "rarefy") && !identical(depth[['route']], "rarefy"))
    out <- c(out, sprintf("The project's preparation rarefies to %s reads, which this page does not use", exact(shared[['depth']][['depth']])))
  out
}


#' What a rank's taxa are called, for the preparation box: "OTUs" for the
#' features as uploaded, else the rank in the plural ("Genera"), or as it
#' is for one.
#' @noRd
rank_plural <- function (rank, n = NULL) {
  if (is.null(rank) || identical(rank, ".otu")) return (if (identical(n, 1L) || identical(n, 1)) "OTU" else "OTUs")
  if (!is.null(n) && n == 1) return (rank)
  known <- c(Kingdom = "Kingdoms", Domain = "Domains", Phylum = "Phyla", Class = "Classes", Order = "Orders",
             Family = "Families", Genus = "Genera", Species = "Species", Strain = "Strains")
  if (rank %in% names(known)) known[[rank]] else paste0(rank, "s")
}


#' A data type in two or three words, for the preparation line.
#' @noRd
data_type_short <- function (type) {
  switch(type, counts = "counts", proportions = "proportions", abundances = "abundances", "values")
}


#______________________________________________________________________________
#' What atima can tell about a project from its data, for the confirmation
#' screen: the data type, each column's class, guesses at the roles, and a
#' default depth. Runs in a worker.
#'
#' @param counts    The counts, samples in rows (a matrix or sparse matrix).
#' @param metadata  The sample metadata, a data frame with `.sample` first.
#' @return `list(data_type, columns, roles, depth)`.
#' @noRd
detect_project <- function (counts, metadata) {

  type <- detect_data_type(counts)

  sums <- Matrix_row_sums(counts)

  list(
    data_type = type,
    columns   = guess_columns(metadata),
    roles     = guess_roles(metadata),
    depth     = if (type == "counts") default_depth(sums),
    depths_by = if (type == "counts") depths_by(metadata, sums) )
}


# More values than this and a column picks no samples for a role.
level_reads_max <- 200L

#' The samples' totals by value of each categorical column, for the default
#' depth of the samples a role does not pick (`state_default_depth()`):
#' `list(<column> = list(by = list(<value> = totals), na = totals))`. A
#' column with more than `level_reads_max` values is left out, as no role
#' picks samples by one. For the server only: `session_biom()` leaves it out
#' of what the browser gets.
#' @noRd
depths_by <- function (metadata, sums) {
  out  <- list()
  sums <- as.numeric(sums)
  for (name in setdiff(colnames(metadata), ".sample")) {
    values <- metadata[[name]]
    if (is.numeric(values)) next
    values <- as.character(values)
    have   <- !is.na(values)
    if (!any(have) || length(unique(values[have])) > level_reads_max) next
    out[[name]] <- list(by = lapply(split(sums[have], values[have]), sort), na = sort(sums[!have]))
  }
  out
}


#' Sums of a count table's rows, for a dense or sparse matrix.
#' @noRd
Matrix_row_sums <- function (counts) {
  if (is.matrix(counts)) return (rowSums(counts))
  as.numeric(Matrix::rowSums(counts))
}


#' The kind of values a count table holds (REVAMP.md, "Data type").
#' @noRd
detect_data_type <- function (counts) {

  values <- if (is.matrix(counts)) as.vector(counts) else counts@x
  values <- values[!is.na(values)]

  if (any(values < 0))
    stop_user("This table has negative values. atima needs counts, or relative or other abundances, none of them below zero.")

  if (all(values == round(values))) return ("counts")

  # Proportions, or percentages, of each sample. Files round them (rbiom
  # writes four decimals in a JSON BIOM file), so a sample's total can be
  # off by a little.
  sums <- Matrix_row_sums(counts)
  sums <- sums[sums > 0]
  if (length(sums) > 0 && (all(abs(sums - 1) < 0.01) || all(abs(sums - 100) < 1)))
    return ("proportions")

  "abundances"
}


#' The depth a project is rarefied to unless the user says otherwise: the
#' smallest library size at which the reads kept (that depth times the
#' samples with at least that many) are at least 10% of all reads. This is
#' the rule `mieco::rarefy()` documents for its own default depth.
#' @param sums  Each sample's total.
#' @noRd
default_depth <- function (sums) {
  sums <- sort(sums[sums > 0])
  if (length(sums) == 0) return (NULL)
  kept <- sums * (length(sums) - seq_along(sums) + 1)
  as.integer(sums[which(kept >= 0.1 * sum(sums))[1]])
}


#______________________________________________________________________________
#' Each metadata column's class, as the confirmation screen first shows it:
#' numbers are numeric, anything else categorical, and a column that cannot
#' tell samples apart in a useful way (every value different, as for a
#' barcode, or the same value everywhere) is ignored.
#' @return A list named by column.
#' @noRd
guess_columns <- function (metadata) {

  cols <- setdiff(colnames(metadata), ".sample")
  out  <- lapply(cols, function (col) {
    values <- metadata[[col]]
    known  <- values[!is.na(values)]
    n      <- length(unique(as.character(known)))
    if (length(known) == 0 || n <= 1) return ("ignore")
    if (is.numeric(values)) return ("numeric")
    if (n == length(known) && n > 2) return ("ignore")
    "categorical"
  })
  names(out) <- cols
  out
}


# Words in column names that suggest a role.
role_patterns <- list(
  subject       = "^(subject|patient|participant|individual|host|donor|mouse|animal|person|pid|study_?id|subject_?id|patient_?id|host_?subject_?id)$",
  time          = "^(time|timepoint|time_?point|day|days|week|weeks|month|months|visit|year|hour|hours|days_since_.*)$",
  batch         = "^(batch|run|run_?id|plate|lane|seq_?run|sequencing_?run|extraction_?batch|library_?batch)$",
  latitude      = "^(lat|latitude)$",
  longitude     = "^(lon|lng|long|longitude)$",
  concentration = "^(dna_?conc|dna_?concentration|concentration|quant_?reading|qubit)$",
  load          = "^(load|microbial_?load|cell_?count|cells|qpcr|copies|16s_?copies|copy_?number)$",
  group         = "^(group|groups|status|condition|treatment|diagnosis|disease|case_?control|arm|cohort|phenotype|body_?site|site|type|sample_?type|env_?material)$" )

# Values that mark negative controls.
control_pattern <- "^(blank|blanks|negative|neg|ntc|water|kit|kitome|extraction_?blank|negative_?control|neg_?control|neg_?ctrl|mock_?blank|pcr_?blank|no_?template)$"


#' Guesses at the roles of a project's metadata columns (REVAMP.md,
#' "Roles"). Each guess is shown on the confirmation screen and can be
#' changed or cleared. Until the roles are confirmed, the guessed sample
#' groups are used (`state_default()`); the others are not.
#' @return A list named by role.
#' @noRd
guess_roles <- function (metadata) {

  cols  <- setdiff(colnames(metadata), ".sample")
  key   <- function (x) gsub("[^a-z0-9]+", "_", tolower(x))
  named <- function (role) cols[grepl(role_patterns[[role]], key(cols))]
  n     <- nrow(metadata)
  out   <- list()
  taken <- character(0)

  levels_of <- function (col) unique(as.character(metadata[[col]][!is.na(metadata[[col]])]))
  is_num    <- function (col) is.numeric(metadata[[col]])

  # Controls: a categorical column with a value such as "blank".
  for (col in cols[!vapply(cols, is_num, logical(1))]) {
    hits <- levels_of(col)[grepl(control_pattern, key(levels_of(col)))]
    if (length(hits) > 0 && length(hits) < length(levels_of(col))) {
      out[['control']] <- list(column = col, levels = hits)
      taken <- c(taken, col)
      break
    }
  }

  # Subject: values that repeat across samples, and a name that says so.
  for (col in setdiff(named("subject"), taken)) {
    k <- length(levels_of(col))
    if (k > 1 && k < n) { out[['subject']] <- col; taken <- c(taken, col); break }
  }

  for (role in c("time", "batch")) {
    for (col in setdiff(named(role), taken)) {
      if (length(levels_of(col)) > 1) { out[[role]] <- col; taken <- c(taken, col); break }
    }
  }

  for (role in c("latitude", "longitude", "concentration", "load")) {
    for (col in setdiff(named(role), taken)) {
      if (is_num(col)) { out[[role]] <- col; taken <- c(taken, col); break }
    }
  }

  # Sample groups: a categorical column with a few groups of more than one
  # sample each, those with a telling name first.
  groupish <- function (col) {
    if (is_num(col)) return (FALSE)
    counts <- table(as.character(metadata[[col]]))
    length(counts) >= 2 && length(counts) <= 10 && all(counts >= 2)
  }
  candidates <- setdiff(c(named("group"), cols), taken)
  candidates <- candidates[vapply(candidates, groupish, logical(1))]
  if (length(candidates) > 0) out[['group']] <- candidates[[1]]

  out
}


#' The state with the features as uploaded in place of the rank atima chose
#' (`auto_rank()`): for a run that needs the tree's tips.
#' @noRd
state_features <- function (state) {
  if (!isTRUE(attr(state, "rank_auto"))) return (state)
  state[['preparation']]['rank'] <- list(NULL)
  attr(state, "rank_auto") <- FALSE
  state
}

