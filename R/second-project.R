#______________________________________________________________________________
# A second project's table, borrowed by a page (REVAMP.md, "A second
# project").
#
# A project has one table. Some analyses relate two tables of the same
# samples (taxa and metabolites, bacteria and fungi), so a page may borrow
# the table of a second project that the user can open. The samples of the
# two are matched by name. Which steps take it is the page's to say
# (`step(second = )`); the user picks one project for the page, and a
# request names it as `second`: `{"project": <project>}`.
#
# Who may borrow: whoever may open the second project, decided by the rule
# that decides who may open it (`project_access()`, `R/access.R`), for the
# user who asks, each time its table would be read:
#
#  * what a request names is only a name. It is looked up by
#    `second_open()`, which asks `project_access()`, in the main process,
#    before every job that reads the table (a page run, a download, a
#    Report, a tool's call), whatever the cache holds; and the access is
#    asked for again when the job is done, before its result is given out
#    (`second_kept()`);
#  * a project that does not exist, one that was deleted and one the user
#    cannot open get the same answer (`second_words$gone`), so a name
#    cannot be used to find out which projects there are;
#  * a private project's key opens nothing here (as for a tool's `project`,
#    `caller_project()`): only a grant, or the project being public, does;
#  * what is kept (the visit log, a Report's items) has the project's number,
#    which opens nothing, never its key, title or anything of its table. The
#    Report makes each result again for whoever looks at it, and shows one
#    that borrows a project only to a reader who can open that project too.
#
# What is borrowed is the second project as it is saved, with its own
# preparation (`second_preparation()`): its samples, rank and filter, not
# the open project's, and never rarefied unless someone chose a depth for
# it. Another tab's unsaved changes to it are not used.
#
# Samples match when their names are the same, letter for letter: names that
# differ only in capital letters or spaces can be different samples ("s1"
# and "S1" of one project), and R code that reads the two files matches
# them the same way. Where more would match if those were ignored, the page
# says so (`second_too_few()`, `second_facts()`).
#______________________________________________________________________________


# The fewest samples two tables must share: a correlation, the least that a
# page makes of them, needs three.
second_min_samples <- 3L

# The most samples named in a list of those left out; the rest are counted.
second_names_max <- 5L

# The name of the second project's box in the controls, and what a need of
# it carries as its step and control.
second_box <- list(step = ".second", param = "project", label = "Second project", box = "Second project")

second_words <- list(
  choose = "Choose the second project, whose table this page analyses together with this one's: one that holds the same samples, under the same names.",
  same   = "The second project is this project. Choose another one that holds the same samples.",
  gone   = "The second project is not available to you: it was deleted, or you do not have access to it (any more). Choose another one, or ask its owner to share it with you.",
  report = "it uses the table of a second project that is not available to you (it was deleted, or you do not have access to it)",
  ended  = "Access to a second project that this uses ended while it was being made. Make it again." )


#______________________________________________________________________________
#' Which steps of a page take a second project's table, or `NULL` when none
#' does.
#' @return `list(steps, required)`: the steps' names; and whether the page
#'         cannot do without one (a step that always runs has no other
#'         table to take, `step(columns)`).
#' @noRd
page_second <- function (def) {
  takes <- Filter(function (s) length(s[['second']]) > 0, def[['chain']])
  if (length(takes) == 0) return (NULL)
  needs <- vapply(takes, function (s) !s[['optional']] && length(setdiff(names(s[['second']]), names(s[['columns']]))) > 0, logical(1))
  list(steps = names(takes), required = any(needs))
}


#' The shape of a request's `second`: `NULL`, or `list(project)`, a
#' project's number (as the browser's project tree has it) or its key (as a
#' tool's `project` is). Nothing here says whether there is such a project.
#' @noRd
check_second <- function (def, second) {
  if (length(second) == 0) return (NULL)
  if (is.null(page_second(def))) stop("names a second project, which this page has no use for")
  if (!is.list(second) || !identical(names(second), "project")) stop("must give the second project as {\"project\": ...}")
  id <- second[['project']]
  # A key that opens nothing is no number (`second_by_number()`).
  if (is.null(id) || (length(id) == 1 && is.atomic(id) && is.na(id))) return (list(project = NA_integer_))
  ok <- (is_scalar_integerish(id) && id >= 1 && id <= .Machine$integer.max) ||
        (is_scalar_character(id) && grepl(access_key_pattern, id) && nchar(id) <= 40)
  if (!ok) stop("does not name the second project by its number or its key")
  list(project = if (is.numeric(id)) as.integer(id) else id)
}


#' A request with its second project named by its number: a key is looked
#' up, and one that is no project's the caller can open is `NA`, whichever
#' it is. What is stored of a request (the visit log, the Report) then never
#' has a key, which for a private project is a link that opens it.
#' @noRd
second_by_number <- function (REQ, request) {
  key <- if (is.list(request) && is.list(request[['second']])) request[['second']][['project']]
  if (!is_scalar_character(key)) return (request)
  found <- key_project(REQ[['DB']], key)
  id    <- if (!is.null(found) && !identical(second_access(REQ, found[['project_id']]), "none")) as.integer(found[['project_id']]) else NA_integer_
  request[['second']] <- list(project = id)
  request
}


#' What the caller may do with a project, by the rule for opening one.
#' @noRd
second_access <- function (REQ, project_id) {
  user_id <- REQ[['SESSION']][['user_id']]
  if (length(user_id) != 1 || is.na(user_id)) user_id <- NULL
  project_access(REQ[['DB']], project_id, user_id)
}


#______________________________________________________________________________
#' The second project of a request, opened for the caller of this request.
#'
#' The one way to a second project's table: it asks `project_access()`
#' every time, and gives the file's place only when the caller can open the
#' project now.
#'
#' @param page     The page's id.
#' @param request  The request as it was sent (`second_by_number()`).
#' @return `list(second, need)`, one of them or neither: `second`, for the
#'         worker, `list(project_id, title, own_title, file, state, code_file, print)`:
#'         the two projects' titles, the second's stored file and its saved
#'         state (JSON), the address its R code reads it at, and
#'         `print`, what tells whether its table changed
#'         (`second_print()`); `need`, what to set, as `need_entry()` has it.
#' @noRd
second_open <- function (REQ, page, request) {

  def   <- page_def(page)
  takes <- page_second(def)
  given <- if (is.list(request)) request[['second']]
  need  <- function (what) list(need = second_need(second_words[[what]]))

  if (is.null(takes)) return (list())
  if (length(given) == 0) return (if (takes[['required']]) need("choose") else list())

  id <- given[['project']]
  if (!is_scalar_integerish(id) || is.na(id)) return (need("gone"))
  if (identical(as.integer(id), as.integer(REQ[['SESSION']][['project_id']]))) return (need("same"))
  if (identical(second_access(REQ, as.integer(id)), "none")) return (need("gone"))

  DB  <- REQ[['DB']]
  sql <- "SELECT title, bf_id, state, access_key, public_key, meta_colnames FROM projects WHERE project_id = ?"
  row <- db_query(DB, sql, "SOpen1", list(as.integer(id)), req1 = TRUE)
  key <- if (is.na(row[['public_key']])) row[['access_key']] else row[['public_key']]
  meta <- as.character(unlist(fromJSON(row[['meta_colnames']])))

  list(second = list(
    project_id = as.integer(id),
    title      = as.character(row[['title']]),
    own_title  = as.character(REQ[['SESSION']][['title']] %||% "This project"),
    file       = biom_path(REQ, row[['bf_id']]),
    state      = row[['state']],
    code_file  = paste0(REQ[['CONFIG']][['base_url']], "/", key, "/full.",
                        if (any(grepl("/", meta, fixed = TRUE))) "json" else "hdf5"),
    print      = second_print(file_hash(DB, row[['bf_id']]), row[['state']]) ))
}


#' A need of the second project's box.
#' @noRd
second_need <- function (message) {
  c(second_box, list(message = message))
}


#' Can the caller still open every second project a job read? Asked when
#' the job is done, before anything of its result is given out.
#' @param seconds  A list of `second_open()`'s `second`s.
#' @noRd
second_kept <- function (REQ, seconds) {
  for (s in seconds)
    if (!is.null(s) && identical(second_access(REQ, s[['project_id']]), "none")) return (FALSE)
  TRUE
}


#' Stop with a job's error, unless the caller can no longer open the second
#' project it read, whose table the error's words could name parts of.
#' @noRd
second_failed <- function (REQ, second, e) {
  if (!second_kept(REQ, list(second))) stop_forbidden(second_words[['ended']])
  stop(e)
}


#' What a second project's table is made from, as a hash: its stored file,
#' by its content, and its saved state. A kept result remembers it
#' (`kept_hash()`), to say when it is made again from other data.
#' @noRd
second_print <- function (hash, state) {
  hash_key("second", list(as.character(hash), state_json(state_parse(state))))
}


#______________________________________________________________________________
# The page's definition and what is known of the data, with a second
# project's table.
#______________________________________________________________________________


#' A page as it is with, or without, a second project's table: the steps
#' that take it are given it, and offer no metadata columns in its place
#' (`step(columns)`); or, without, take no second table.
#' @param borrowed  Is a second project's table used?
#' @noRd
second_def <- function (def, borrowed) {
  def[['chain']] <- lapply(def[['chain']], function (s) {
    if (length(s[['second']]) == 0) return (s)
    if (borrowed) s[['columns']] <- s[['columns']][setdiff(names(s[['columns']]), names(s[['second']]))]
    else s[['second']] <- list()
    s
  })
  def
}


#' A request's steps without values for the arguments a second project's
#' table is given as (columns chosen before the project was).
#' @noRd
second_steps <- function (def, steps) {
  for (name in intersect(names(steps), names(def[['chain']])))
    if (is.list(steps[[name]]))
      steps[[name]] <- steps[[name]][setdiff(names(steps[[name]]), names(def[['chain']][[name]][['second']]))]
  steps
}


#' Is a step about the second project's table alone (`beta_div()` of it),
#' its counts, rather than about both?
#' @noRd
second_alone <- function (step) {
  fn <- step[['fn']][[1]]
  length(step[['second']]) > 0 && identical(step[['second']][[counts_arg(fn)]], "table")
}


#' What is known of the data (`check_data()`) when a second project's table
#' is borrowed: the samples the two do not share are left out, and the main
#' process does not know which those are, so nothing counted by sample or
#' feature is known; mieco takes a need about it to hold, and the worker
#' judges again with the tables themselves (`rejudge_step()`).
#' @param alone  For a step about the second table alone (`second_alone()`):
#'               nor are its values, its tree and its ranks known.
#' @noRd
second_data <- function (data, alone = FALSE) {
  kept <- attributes(data)
  data <- data[setdiff(names(data), c("n_samples", "n_features", "features", if (alone) c("values", "tree", "ranks")))]
  # Named even when empty, as `check_data()` has them.
  data[['columns']] <- structure(
    lapply(data[['columns']], function (col) col[setdiff(names(col), c("levels", "n", "n_missing", "n_distinct"))]),
    names = names(data[['columns']]) %||% character(0) )
  for (a in setdiff(names(kept), "names")) attr(data, a) <- kept[[a]]
  data
}


#' What the second project's box says it is for.
#' @noRd
second_help <- function (takes) {
  paste(
    if (takes[['required']]) "This page analyses two tables of the same samples: this project's, and that of a second project you choose."
    else "The variables can be columns of this project's metadata, or the table of a second project of the same samples (metabolites, another marker gene).",
    "Samples are matched by their names, which must be the same in both, letter for letter. The second project is used as it is saved, with its own preparation." )
}


#______________________________________________________________________________
# The two tables (in a worker).
#______________________________________________________________________________


#' The preparation a second project's table has: its own, as saved, as its
#' own pages of taxa use it (its samples, rank and filter; the negative
#' controls left out), but not rarefied unless someone chose a depth for
#' it: the default depth is a guess that suits counts of reads, and a
#' second table is often no such thing.
#' @param state     The second project's state in force (`state_effective()`).
#' @param features  Take the features as uploaded, not the rank atima
#'                  chose, for a step that needs the tree's tips.
#' @noRd
second_preparation <- function (state, features = FALSE) {
  if (features) state <- state_features(state)
  prep <- prep_unmarked(state[['preparation']])
  if (isTRUE(attr(state, "depth_auto"))) prep[['depth']] <- list(route = "as_is")
  prep
}


#' The page's table and a second project's, of the samples both have.
#'
#' Each is prepared as its own settings say. The samples are chosen and
#' rarefied first (`prepare_rows()`); those the other table does not have,
#' by name, are left out of each; then the features are summed to a rank
#' and filtered (`prepare_features()`), so that what a filter counts is the
#' samples analysed.
#'
#' The key has all that makes either table and both titles, which name the
#' tables: a change of either project gives other tables, and every step's
#' result is kept under a key made from this one.
#'
#' @param prep    The page's preparation.
#' @param second  From `second_open()`, with `in_force`, its state in force,
#'                and `prep`, its preparation (`second_ready()`).
#' @return What `prepare_table()` returns for the page's table, with
#'         `n_rare` (the samples left after rarefying, before matching) and
#'         `other`: the same for the second table, with `match`
#'         (`second_match()`).
#' @noRd
prepare_pair <- function (ctx, file, state, prep, second) {

  key <- hash_key("pair1", list(
    prep_key_parts(file, state, prep), prep_key_parts(second[['file']], second[['in_force']], second[['prep']]),
    second[['title']], second[['own_title']] ))

  with_cache(worker_cache(ctx), key, {

    mine   <- prepare_rows(ctx, file, state, prep)
    theirs <- second_said(second, prepare_rows(ctx, second[['file']], second[['in_force']], second[['prep']]))
    match  <- second_match(mine, theirs)
    if (length(match[['shared']]) < second_min_samples)
      stop(needs_condition(list(second_need(second_too_few(match, second)))))

    n_mine   <- mine[['n_samples']]
    n_theirs <- theirs[['n_samples']]
    mine[['biom']]   <- second_cut(mine[['biom']],   match[['shared']])
    theirs[['biom']] <- second_cut(theirs[['biom']], match[['shared']])

    out   <- c(list(key = key), prepare_features(ctx, mine, prep))
    other <- second_said(second, prepare_features(ctx, theirs, second[['prep']]))
    out[['n_rare']]   <- n_mine
    other[['n_rare']] <- n_theirs
    other[['match']]  <- match
    out[['other']]    <- other
    out
  })
}


#' What the worker works out of a second project: its state in force and
#' its preparation.
#' @param features  As for `second_preparation()`.
#' @noRd
second_ready <- function (ctx, second, features = FALSE) {
  state <- state_effective(state_parse(second[['state']]), cached_summary(ctx, second[['file']])[['detected']])
  if (features) state <- state_features(state)
  second[['in_force']] <- state
  second[['prep']]     <- second_preparation(state)
  second
}


#' Run code that prepares the second project's table; what stops it is a
#' need of the second project's box, said of that project.
#' @noRd
second_said <- function (second, code) {
  tryCatch(code, atima_http_error = function (e)
    stop(needs_condition(list(second_need(sprintf(
      "The table of '%s' cannot be prepared by its own settings: %s Change them in that project and save it, or choose another project.",
      second[['title']], sub("[.]?$", ".", plain_message(e)) ))))))
}


#' An rbiom object without the samples the other table does not have, and
#' without the features none of the others has.
#' @noRd
second_cut <- function (biom, shared) {
  eval(quote(rbiom::subset_samples(biom, .sample %in% shared)))
}


#' Which samples two tables share, by name.
#' @param mine,theirs  From `prepare_rows()`.
#' @return `list(shared, mine, theirs, mine_out, theirs_out, nearly)`: the
#'         names both have, in the first's order; those only one of them
#'         has as prepared; how many of these the other project does have,
#'         but its preparation leaves out; and how many more pairs would
#'         match if capital letters and spaces were ignored.
#' @noRd
second_match <- function (mine, theirs) {
  a <- as.character(mine[['biom']]$samples)
  b <- as.character(theirs[['biom']]$samples)
  only_a <- setdiff(a, b)
  only_b <- setdiff(b, a)
  loose  <- function (x) tolower(gsub("[[:space:]]+", "", x))
  list(
    shared     = a[a %in% b],
    mine       = only_a,
    theirs     = only_b,
    mine_out   = sum(only_a %in% theirs[['all']]),
    theirs_out = sum(only_b %in% mine[['all']]),
    nearly     = length(intersect(loose(only_a), loose(only_b))) )
}


#' Some names, the rest counted: "S1, S2 and 3 more".
#' @noRd
second_names <- function (x) {
  n <- length(x)
  if (n <= second_names_max) return (paste(x, collapse = ", "))
  sprintf("%s and %s more", paste(x[seq_len(second_names_max)], collapse = ", "), format(n - second_names_max, big.mark = ","))
}


#' Why two tables cannot be analysed together: they share too few samples.
#' @noRd
second_too_few <- function (match, second) {
  n   <- length(match[['shared']])
  out <- sprintf(
    "%s of this project %s also in '%s', and at least %i are needed. Samples are matched by name, letter for letter: this project has %s; '%s' has %s.",
    if (n == 0) "No sample" else if (n == 1) "Only 1 sample" else sprintf("Only %i samples", n), if (n > 1) "are" else "is",
    second[['title']], second_min_samples,
    if (length(match[['mine']])   > 0) second_names(match[['mine']])   else "no others",
    second[['title']],
    if (length(match[['theirs']]) > 0) second_names(match[['theirs']]) else "no others" )
  out_by <- match[['mine_out']] + match[['theirs_out']]
  paste(c(out,
    if (match[['nearly']] > 0) second_nearly(match),
    if (out_by > 0) sprintf("%i %s in both projects, but left out by the preparation of one of them.", out_by, if (out_by == 1) "is" else "are"),
    "Choose another project, or upload its table again with this project's sample names."), collapse = " ")
}


#' @noRd
second_nearly <- function (match) {
  n <- match[['nearly']]
  sprintf("%i more would match if capital letters and spaces were ignored: make the names the same in both projects.", n)
}


#' What is said of the two tables under the choice of the second project:
#' how many samples match, which are left out, and how the second table was
#' prepared.
#' @return A character vector, a line each.
#' @noRd
second_facts <- function (match, second) {
  left <- function (names, whose, out, other) {
    if (length(names) == 0) return (NULL)
    paste0(
      sprintf("%i only in %s, left out: %s", length(names), whose, second_names(names)),
      if (out > 0) sprintf(" (%s in %s too, but its preparation leaves %s out)",
        if (out == length(names)) (if (out == 1) "it is" else "they are") else paste(out, if (out == 1) "is" else "are"), other, if (out == 1) "it" else "them") )
  }
  title <- sprintf("'%s'", second[['title']])
  n     <- length(match[['shared']])
  c(
    sprintf("%i samples match by name", n),
    left(match[['mine']],   "this project", match[['mine_out']],   title),
    left(match[['theirs']], title,          match[['theirs_out']], "this project"),
    if (match[['nearly']] > 0) sub("[.]$", "", second_nearly(match)),
    sprintf("%s: %s", title, second_prep_text(second)) )
}


#' The second table's preparation in a line.
#' @noRd
second_prep_text <- function (second) {
  state <- second[['in_force']]
  state[['preparation']] <- second[['prep']]
  preparation_text(state)
}


#' What a run says of the second table, for the browser and the tools:
#' `list(project, title, n_shared, facts)`.
#' @noRd
second_json <- function (match, second) {
  list(
    project  = unbox(second[['project_id']]),
    title    = unbox(second[['title']]),
    n_shared = unbox(length(match[['shared']])),
    facts    = as.character(second_facts(match, second)) )
}


#' The sentences of the Methods paragraph on two tables: which they are,
#' how the second was prepared, and how the samples were matched.
#' @param mine      The sentences on the page's own table (`prep_methods()`).
#' @param prepared  From `prepare_pair()`.
#' @noRd
second_methods <- function (mine, prepared, second) {
  other <- prepared[['other']]
  n     <- list(start = other[['n_start']], kept = other[['n_kept']], rarefied = other[['n_rare']],
                features = other[['n_features']], unfiltered = other[['n_unfiltered']])
  # Its state says its preparation: nothing here is a page's own choice.
  state <- second[['in_force']]
  state[['preparation']] <- second[['prep']]
  theirs <- prep_methods(second[['prep']], state, n)
  own    <- function (which, x) if (length(x) > 0) sprintf("For the %s table, %s", which, lower_first(x))
  c(
    sprintf("Two tables of the same samples were analysed together: the first is that of the project '%s', the second that of the project '%s'.",
            second[['own_title']], second[['title']]),
    own("first", mine),
    own("second", theirs),
    sprintf("Samples were matched by name, and the %i in both tables were used (of %i in the first and %i in the second).",
            length(other[['match']][['shared']]), prepared[['n_rare']], other[['n_rare']]) )
}


#' A second project's prepared table as a matrix, samples in rows, for an
#' argument that takes any table of the samples.
#' @noRd
second_matrix <- function (other) {
  other[['counts']] %||% t(as.matrix(other[['biom']]))
}


#' Both tables, named by their projects, for a function that takes a list
#' of them: features of one name in both get the second project's after
#' theirs, as each name may be used once.
#' @noRd
second_pair <- function (prepared, second) {
  mine   <- prepared[['counts']] %||% prepared[['biom']]
  other  <- prepared[['other']]
  theirs <- other[['counts']] %||% other[['biom']]
  same   <- second_same(prepared)
  if (length(same) > 0) {
    theirs <- second_matrix(other)
    both   <- colnames(theirs) %in% same
    colnames(theirs)[both] <- paste0(colnames(theirs)[both], second_mark(second))
  }
  stats::setNames(list(mine, theirs), second_titles(second))
}

#' The features of one name in both tables.
#' @noRd
second_same <- function (prepared) {
  names_of <- function (p) if (is.null(p[['counts']])) p[['biom']]$otus else colnames(p[['counts']])
  intersect(names_of(prepared), names_of(prepared[['other']]))
}

#' @noRd
second_mark <- function (second) sprintf(" (%s)", second_titles(second)[[2]])

#' What the two tables are called: their projects' titles, told apart.
#' @noRd
second_titles <- function (second) {
  titles <- trimws(c(second[['own_title']], second[['title']]))
  titles <- ifelse(nzchar(titles), titles, c("This project", "Second project"))
  if (titles[[1]] == titles[[2]]) titles[[2]] <- paste(titles[[2]], "(2)")
  titles
}


#' The arguments of a step that a second project's table is given as
#' (`step(second)`), and how the R code writes them.
#' @param vars  What the R code calls the tables: `list(mine, theirs,
#'              pair)`, the page's prepared table, the second's, and the
#'              second's as it is in a pair (`second_pair_code()`).
#' @return `list(args, code)`, both by argument.
#' @noRd
second_args <- function (step, prepared, second, vars) {
  args <- list()
  code <- list()
  for (arg in names(step[['second']])) {
    if (identical(step[['second']][[arg]], "pair")) {
      args[[arg]] <- second_pair(prepared, second)
      code[[arg]] <- sprintf("list(%s)", paste(vapply(second_titles(second), r_name, ""), "=", c(vars[['mine']], vars[['pair']]), collapse = ", "))
    } else if (second_alone(step)) {
      # The step's own counts: an input, as the prepared table is.
      args[[arg]] <- prepared[['other']][['counts']] %||% prepared[['other']][['biom']]
    } else {
      args[[arg]] <- second_matrix(prepared[['other']])
      code[[arg]] <- if (is.null(prepared[['other']][['counts']])) sprintf("t(as.matrix(%s))", vars[['theirs']]) else vars[['theirs']]
    }
  }
  list(args = args, code = code)
}


#' The R code that marks the features both tables have, where a step takes
#' them as a pair: none when there are none.
#' @return `list(lines, name)`: the lines, and what the second table is
#'         called in the pair.
#' @noRd
second_pair_code <- function (def, needed, prepared, second, vars) {
  pairs <- any(vapply(def[['chain']][needed], function (s) "pair" %in% unlist(s[['second']]), logical(1)))
  if (!pairs || length(second_same(prepared)) == 0) return (list(lines = character(0), name = vars[['theirs']]))
  has <- if (identical(vars[['mine']], "biom")) "biom$otus" else sprintf("colnames(%s)", vars[['mine']])
  list(name = "marked", lines = c(
    sprintf("marked <- %s", if (is.null(prepared[['other']][['counts']])) sprintf("t(as.matrix(%s))", vars[['theirs']]) else vars[['theirs']]),
    sprintf("both   <- colnames(marked) %%in%% %s", has),
    sprintf("colnames(marked)[both] <- paste0(colnames(marked)[both], %s)", r_literal(second_mark(second))) ))
}
