#______________________________________________________________________________
# The page registry: every analysis page atima offers, as data.
#
# A page is one kind of result and the ways to draw it, not one mieco
# function (REVAMP.md, "Pages"). Its definition says:
#
#  * `area` and `label`: where it is listed and what it is called;
#  * `needs`: what must be true of the project for the page to be offered
#    (roles that are set, the data type, a tree); a page whose needs are not
#    met is listed, disabled, with the reason;
#  * `chain`: the mieco calls it makes, in order, each a `step()`. A step's
#    input is the prepared table unless it names another step's result;
#  * `result`: the step whose result is drawn first and tabled first;
#  * `draw`: the steps whose results get plot tabs, in order;
#  * `wired`: arguments whose default comes from the project's roles, such
#    as `groups = role("group")`; they apply to every step and plot that has
#    an argument of that name, wherever it has an effect (not where the
#    chosen method has no model of the samples: its `design` is "none");
#  * `plot_defaults`: values atima starts the plot controls of a step's
#    result with, where mieco's defaults do not suit the page;
#  * `prep`: what the page uses instead of the shared preparation, when it
#    can't use that, and why (`prep_instead()`);
#  * `aspect`: the figure's width over its height, by default.
#
# The pages of each area are in a file of their own (`R/pages-<area>.R`),
# each a function `pages_<area>()` that returns a named list of `page()`s.
# A page without a chain is listed, disabled, as not built yet. Everything
# else (controls, checks, the chain runner, the browser's page) is derived
# from these definitions and from `mieco::mieco_schema()` (`R/schema.R`,
# `R/worker-page.R`).
#______________________________________________________________________________


# The areas, in the order of the navigation, with their labels and icons.
# `short` is the label in the navigation, where the full one does not fit
# on one line.
page_areas <- list(
  data         = list(label = "Data check",             icon = "magnifying-glass-chart"),
  composition  = list(label = "Composition",            icon = "chart-column"),
  # Diversity is of the features themselves: these pages always use the
  # features as uploaded, whatever rank the project's preparation has
  # (`rank = "features"`, `page_preparation()`).
  alpha        = list(label = "Alpha diversity",        icon = "seedling",        rank = "features",
                      rank_why = "Diversity is calculated on the features as uploaded."),
  beta         = list(label = "Beta diversity",         icon = "diagram-project", rank = "features",
                      rank_why = "Diversity is calculated on the features as uploaded."),
  da           = list(label = "Differential abundance", icon = "scale-unbalanced", short = "Diff. abundance"),
  longitudinal = list(label = "Longitudinal",           icon = "chart-line"),
  associations = list(label = "Associations",           icon = "circle-nodes"),
  prediction   = list(label = "Prediction",             icon = "bullseye"),
  ecology      = list(label = "Ecology",                icon = "leaf"),
  planning     = list(label = "Planning",               icon = "calculator") )


#______________________________________________________________________________
#' One step of a page's chain.
#'
#' @param fn        The mieco function the step calls, or several of which
#'                  the chosen method decides: wrappers whose selector
#'                  (`method`, `metric` or `test`) offers the methods of all
#'                  of them (`c("dist_ord", "count_ord")`), or functions
#'                  without one, which atima's selector `method` offers
#'                  (`c("log_ratio", "balance")`).
#' @param ...       Inputs taken from other steps, by argument name:
#'                  `dm = "dist"` gives the result of step `dist` as `dm`.
#'                  An argument for a count table that is not named here is
#'                  the prepared table.
#' @param input_attrs  Of those, the ones that are an attribute of the other
#'                  step's result rather than the result itself, by argument:
#'                  the attribute's name (`c(dm = "dm")`, the distances
#'                  between the samples that a `ctf()` carries).
#' @param optional  Can the user leave the step out? Only a step that no
#'                  other step needs may be.
#' @param defaults  Values atima starts the step's controls with, such as
#'                  the method, by argument name.
#' @param fixed     Values atima always passes and does not offer.
#' @param hide      Arguments atima does not offer, by name (besides those
#'                  it never offers, `page_hidden`).
#'                  A value may be a `role()`: the column(s) of the
#'                  project's roles, for an argument only R can give (such
#'                  as `space`); or `same_as()`: another step's argument.
#' @param on        For an optional step: is it switched on when the page
#'                  opens?
#' @param title     What the step is called above its controls, and what its
#'                  result is called when mieco gives it no title.
#' @param needs     What the project must have for the step to run
#'                  (`page_needs()`), besides the whole-number counts its
#'                  function needs when mieco says so (`count_values`). An
#'                  optional step whose needs are not met is shown,
#'                  disabled, with the reason; a page's other steps are
#'                  covered by the page's `needs`.
#' @param only      For a step with a selector: the ids of the methods it
#'                  offers, of all its functions' (a page that offers some
#'                  of a wrapper's methods, and another page the others).
#' @param labels    What some of the step's controls are called on this
#'                  page, by argument, where the general name does not fit
#'                  (`groups` of a Mantel test is the variable it tests).
#' @param tips      What some of the step's controls' tooltips say, by
#'                  argument, where mieco's first sentence on it is written
#'                  for an R caller (`rpca_joint()`'s filters, "[rpca()]'s
#'                  filters, applied to each table").
#' @param omit      Data arguments atima does not give the step, although
#'                  its function takes them (`counts` of `envfit()`, which
#'                  would otherwise fit every feature too).
#' @param table     What of the step's result is shown as a table, when it
#'                  is drawn: by default `as.data.frame()` of it (mieco's
#'                  first part, for a result of several); else the parts of
#'                  it to show, one table each: mieco's parts of the result
#'                  (`result_parts()`, such as `"importance"` of a random
#'                  forest), or for a drawing step the elements of the list
#'                  its plot function returns; or `FALSE` for none.
#' @param attrs     Attributes of the step's result shown as tables of their
#'                  own, after its parts, by attribute name: the words the
#'                  table's title ends with (`c(kept = "features kept")`,
#'                  a matrix of `percentile_norm()`'s). A result without the
#'                  attribute (another method's) has no such table.
#' @param columns   Model arguments offered as a choice of metadata columns
#'                  rather than a formula, by argument name: the class of
#'                  column they take, and what choosing none does
#'                  (`list(formula = list(class = "numeric", none = "Every
#'                  numeric column"))`, `phylo_signal()`'s variables, which
#'                  mieco takes as column names too); or an argument that
#'                  is columns in mieco too, to say what choosing none does
#'                  (`halla()`'s `y`). With `from`, choosing none is the choice of
#'                  another step, by name (`shared_columns()`), which
#'                  always runs. With `constant`, a model may also be of no
#'                  columns, `~ 1`, in the words given (`corncob()`'s
#'                  `phi_formula`, where choosing none is the other model).
#' @param without   Choices a control does not offer, by argument, because
#'                  nothing the page gives the step could satisfy them
#'                  (`coinertia()`'s `"pcoa"`, which needs distances).
#' @param second    Arguments that take the table of a second project, which
#'                  the user picks among those they can open
#'                  (`R/second-project.R`), by argument name: `"table"`, the
#'                  second table alone (`cross_assoc()`'s `y`; `beta_div()`'s
#'                  `counts`, for a step about the second table), or
#'                  `"pair"`, a list of the page's table and the second,
#'                  named by their projects (`rpca_joint()`'s `counts`). An
#'                  argument that `columns` offers too takes the columns
#'                  until the user picks a project.
#' @param slow      A sentence for a step that can take minutes on a large
#'                  table: how its time grows, and what makes it quicker.
#'                  Its box shows it while the step is on, and so does the
#'                  figure's box while the result is calculated.
#' @param random    The methods of the step's selector that take the
#'                  project's subjects (the page's wired `random`) as a random
#'                  intercept when the user gives no model
#'                  (`finish_design()`). By default, every method that can.
#' @param table_by  Which parts are shown as tables (as `table`) for some of
#'                  the step's methods, by the method's id: the axes of a
#'                  `dca()` before its scores.
#' @param unavailable  A function of a method's registry row that says why
#'                  the step's function cannot run that method, or `NULL`
#'                  if it can: such a method is shown, disabled, with the
#'                  reason.
#' @param defaults_from  Arguments whose default is worked out from another
#'                  step's result, when the user leaves them empty
#'                  (`from_result()`, `R/schema-methods.R`).
#' @param split_value  Inputs from a step that is split with this one, by
#'                  argument: the column of its table that is given, as a
#'                  value for each sample (`split_value()`), because the
#'                  function does not take a split result (the dysbiosis
#'                  scores of each level, tested in each level).
#' @param split_without  Arguments whose default from the roles is not used
#'                  while the step is split, since its figure could not show
#'                  both (the groups of `neutral_model()`). The user's own
#'                  choice of them is.
#' @return A list of class `page_step`.
#'
#' A step whose function is one of mieco's plot functions (`plot_*()`)
#' draws its input itself rather than making a result that has plots: it
#' is a *drawing step* (`draws_itself()`). The figure is that call; the
#' step's table is a part of what the call returns (`table`).
#'
#' A step of several functions has one selector, whatever kind they are:
#' several wrappers that each choose a method from a registry
#' (`c("dist_ord", "count_ord")`) offer all their methods in the selector
#' they share; several functions none of which does
#' (`c("enterotype", "dmm", "valencia")`, `c("log_ratio", "balance")`) get
#' atima's own selector, `method` (`fn_selector`), whose choices are the
#' functions, named and explained as their help pages are. Either way the
#' method chosen decides the function that runs, the controls of its own
#' (`methods` in the schema) and the plots its result can have.
#' @noRd
step <- function (fn, ..., input_attrs = character(0), optional = FALSE, defaults = list(), fixed = list(), hide = character(0), on = FALSE,
                  title = NULL, needs = page_needs(), only = NULL, labels = list(), tips = list(), omit = character(0),
                  table = NULL, attrs = NULL, columns = list(), without = list(), second = list(), slow = NULL, random = NULL, table_by = list(),
                  unavailable = NULL, defaults_from = NULL, split_value = list(), split_without = character(0)) {
  stopifnot(is.character(fn), length(fn) >= 1)
  stopifnot(all(fn %in% getNamespaceExports("mieco")))
  stopifnot(is.null(title) || is_scalar_character(title), is.null(only) || is.character(only))
  stopifnot(is.list(labels), is.list(tips), is.character(omit), is.null(table) || isFALSE(table) || (is.character(table) && length(table) >= 1))
  stopifnot(is.null(attrs) || (is.character(attrs) && !is.null(names(attrs)) && all(nzchar(names(attrs)))))
  stopifnot(is.list(columns), all(vapply(columns, function (x) is_scalar_character(x[['class']]) && is_scalar_character(x[['none']]), logical(1))))
  stopifnot(is.list(without), length(without) == 0 || all(nzchar(names(without))))
  stopifnot(is.null(slow) || is_scalar_character(slow), is.null(random) || is.character(random))
  stopifnot(is.list(table_by), all(vapply(table_by, is.character, logical(1))))
  stopifnot(is.list(second), length(second) == 0 || (all(unlist(second) %in% c("table", "pair")) &&
    all(names(second) %in% names(formals(getExportedValue("mieco", fn[[1]]))))))
  stopifnot(all(names(input_attrs) %in% names(list(...))), all(names(split_value) %in% names(list(...))), is.character(split_without))
  stopifnot(is.null(unavailable) || is.function(unavailable), is.null(defaults_from) || inherits(defaults_from, "page_from_result"))
  if (length(fn) > 1) {
    sels <- lapply(fn, selector_of)
    nones <- vapply(sels, is.null, logical(1))
    stopifnot(all(nones) || (!any(nones) && length(unique(unlist(sels))) == 1))
    if (all(nones)) stopifnot(!any(vapply(fn, function (f) fn_selector %in% names(formals(getExportedValue("mieco", f))), logical(1))))
  }
  structure(class = "page_step", list(
    fn       = fn,
    inputs   = list(...),
    input_attrs = input_attrs,
    optional = isTRUE(optional),
    on       = isTRUE(on),
    defaults = defaults,
    fixed    = fixed,
    hide     = hide,
    title    = title,
    needs    = needs,
    only     = only,
    labels   = labels,
    tips     = tips,
    omit     = omit,
    table    = table,
    attrs    = attrs,
    columns  = columns,
    without  = without,
    second   = second,
    slow     = slow,
    random   = random,
    table_by = table_by,
    unavailable   = unavailable,
    defaults_from = defaults_from,
    split_value   = split_value,
    split_without = split_without ))
}


#' Does a step's function draw its input itself (one of mieco's `plot_*()`
#' functions), rather than make a result that has plots?
#' @noRd
draws_itself <- function (fn) {
  startsWith(fn[[1]], "plot_")
}


# Arguments no page offers: atima passes the data with samples in rows,
# mieco's default (`margin = 1`).
page_hidden <- c("margin")


#' A default taken from one of the project's roles (`R/project-state.R`).
#' For a role that holds several columns (`group`), the first, or all of
#' them with `all` (`covariates`, for an argument that takes several
#' columns); for a role that holds a column and some of its values
#' (`control`), the column, or a column atima makes from it (`made`).
#'
#' @param name   The role, or several (`c("longitude", "latitude")`): their
#'               columns, in that order, when all of them are set.
#' @param class  For an argument that takes only columns of one class
#'               (`"numeric"`): the role's first column of that class (with
#'               `all`: the role's columns of that class). Without one, the
#'               argument has no default, unless `fallback`.
#' @param all    For a role that holds several columns: all of them.
#' @param fallback  With `class`: when the role has no column of that class,
#'               the project's first column of it (not one to ignore), until
#'               the user chooses one. Only where a page asks for it (the
#'               Matrix correlation page's variable); the control's tooltip
#'               says where the default came from, and the page shows a
#'               notice to confirm it (`R/schema.R`, `wired_from()`).
#' @param made   For a role that holds a column and some of its values: a
#'               column atima adds to the metadata (`role_columns()`), named
#'               `role_column_name()`. `"flag"`: a logical column, `TRUE`
#'               for the samples whose value is one of the role's
#'               (`is_control`, the negative controls of `decontam()`);
#'               `"values"`: the role's values, and `NA` for every other
#'               sample (`source_group`, the source environments of
#'               `sourcetracker()`).
#' @param only   The methods, by id, whose argument has this default, where
#'               it would change what the others of a step's do (a t-test
#'               given `subjects` is a paired one): `NULL`, every method.
#' @noRd
role <- function (name, class = NULL, all = FALSE, made = NULL, fallback = FALSE, only = NULL) {
  stopifnot(is.character(name), length(name) >= 1, all(name %in% state_roles))
  stopifnot(is.null(class) || is_one_of(class, c("categorical", "numeric")), !(isTRUE(all) && length(name) > 1))
  stopifnot(is.null(made) || (is_one_of(made, c("flag", "values")) && length(name) == 1 &&
    name %in% state_roles_levels && is.null(class) && !isTRUE(all)))
  stopifnot(!isTRUE(fallback) || (!is.null(class) && length(name) == 1 && !isTRUE(all)))
  structure(list(role = name, class = class, all = isTRUE(all), made = made, fallback = isTRUE(fallback), only = only), class = "page_role")
}


#' An argument that is always another step's (`step(fixed)`), as the request
#' gives that one, or its default: the subjects a test permutes are those
#' the ordination it tests was made of.
#' @param step  The other step's name.
#' @param arg   Its argument.
#' @noRd
same_as <- function (step, arg) {
  stopifnot(is_scalar_character(step), is_scalar_character(arg))
  structure(list(step = step, arg = arg), class = "page_same_as")
}


#' A page with the arguments that are other steps' (`same_as()`) as they are
#' for a request.
#' @param steps  The request's steps, as sent.
#' @param wired  The page's defaults from the roles.
#' @noRd
same_steps <- function (def, steps, wired) {
  for (name in names(def[['chain']])) for (arg in names(def[['chain']][[name]][['fixed']])) {
    of <- def[['chain']][[name]][['fixed']][[arg]]
    if (!inherits(of, "page_same_as")) next
    given <- if (is.list(steps[[of[['step']]]])) steps[[of[['step']]]] else list()
    value <- if (of[['arg']] %in% names(given)) given[[of[['arg']]]]
             else args_over(def[['chain']][[of[['step']]]][['defaults']], wired)[[of[['arg']]]]
    def[['chain']][[name]][['fixed']][arg] <- list(value)
  }
  def
}


#' The name of the column a `role(name, made = )` makes: `is_control` (a
#' flag), `source_group` (values). Every page that has one has it in the
#' metadata it gives its steps and plots, which `rbiom::mutate()` adds to
#' the rbiom object (whose fields may not start with a "."), replacing a
#' column of the project's of that name.
#' @noRd
role_column_name <- function (name, made = "flag") if (identical(made, "flag")) paste0("is_", name) else paste0(name, "_group")


#' What a project must have for a page to be offered.
#' @param roles      Roles that must be set.
#' @param data_type  Data types the page can use; `NULL` for any.
#' @param tree       Must the project have a phylogenetic tree?
#' @param any_roles  Roles of which at least one must be set.
#' @noRd
page_needs <- function (roles = character(0), data_type = NULL, tree = FALSE, any_roles = character(0)) {
  list(roles = roles, data_type = data_type, tree = isTRUE(tree), any_roles = any_roles)
}


#' Why a project does not meet some needs (`page_needs()`), or `NULL`.
#' @param what  "page" or "step", for the sentences.
#' @noRd
needs_unmet <- function (n, state, tree = FALSE, what = "page") {

  # A project with no metadata (a table of counts uploaded alone) has no
  # column to give a role to: it needs a metadata table first.
  how <- if ("columns" %in% names(state) && length(state[['columns']]) == 0)
    "This project has no sample metadata: add a metadata table to it first, then set the roles."

  missing <- Filter(function (r) length(state[['roles']][[r]]) == 0, n[['roles']])
  if (length(missing) > 0)
    return (sprintf(
      "This %s needs to know which column holds the %s. %s",
      what, paste(state_role_labels[missing], collapse = " and "), how %||% "Set it with the project's roles." ))

  any_roles <- n[['any_roles']] %||% character(0)
  if (length(any_roles) > 0 && all(vapply(any_roles, function (r) length(state[['roles']][[r]]) == 0, logical(1))))
    return (sprintf(
      "This %s needs to know which column holds the %s. %s",
      what, paste(state_role_labels[any_roles], collapse = " or "), how %||% "Set one with the project's roles." ))

  if (!is.null(n[['data_type']]) && !state[['data_type']] %in% n[['data_type']])
    return (sprintf(
      "This %s needs %s, and this project holds %s.",
      what, paste(data_type_words[n[['data_type']]], collapse = " or "), data_type_words[[state[['data_type']]]] ))

  if (n[['tree']] && !isTRUE(tree))
    return (sprintf("This %s needs a phylogenetic tree, which this project does not have.", what))

  NULL
}


#' Why a project cannot run one step of a page, or `NULL`: the step's own
#' needs, and whole-number counts where mieco says its function needs them
#' (`count_values` is `"counts"`).
#' @noRd
step_unmet <- function (step, state, tree = FALSE) {
  n <- step[['needs']] %||% page_needs()
  if (is.null(n[['data_type']]) && all(vapply(step[['fn']], function (fn) identical(mieco_entry(fn)[['count_values']], "counts"), logical(1))))
    n[['data_type']] <- "counts"
  needs_unmet(n, state, tree, what = "step")
}


#' What a page uses instead of the shared preparation, and why: a sentence
#' the preparation line shows. Only the parts given are replaced.
#' @param depth     `"as_is"` for a page that needs the counts before
#'                  rarefying.
#' @param controls  `"keep"` for a page that needs the control samples,
#'                  which every other page leaves out.
#' @param only      Roles of a column and some of its values (`source`,
#'                  `sink`), when the page analyses only the samples they
#'                  name: once all of them are set (`prep_only()`).
#' @noRd
prep_instead <- function (why, depth = NULL, controls = NULL, only = NULL) {
  stopifnot(is_scalar_character(why), is.null(depth) || identical(depth, "as_is"), is.null(controls) || identical(controls, "keep"))
  stopifnot(is.null(only) || all(only %in% state_roles_levels))
  list(why = why, depth = if (!is.null(depth)) list(route = depth), controls = controls, only = only)
}


#______________________________________________________________________________
#' One page.
#' @param fns  For a page that is not built yet: the mieco functions it will
#'             call, which the navigation names. A built page's functions
#'             are its chain's.
#' @param title  What the page is called above its controls, where `label`
#'               (the navigation's, short) does not say enough on its own.
#' @param plot_defaults  By step, or by step and plot type
#'                (`"tensor/curve"`): values for the controls of its plots
#'                (those of its plot types that have the argument). A
#'                `role()` for an argument only R can give is the data
#'                frame of the role's columns (a map's `coords`).
#' @param all_taxa  For a page whose results depend on the rare taxa: why, in
#'                a sentence. The preparation's filter of the taxa is not used
#'                on it, and the Preparation dialog says so.
#' @noRd
page <- function (area, label, needs = page_needs(), chain = NULL, result = NULL,
                  draw = result, wired = list(), prep = NULL, aspect = 1.25, fns = character(0),
                  plot_defaults = list(), title = label, rank = page_areas[[area]][['rank']],
                  rank_why = if (!is.null(rank)) page_areas[[area]][['rank_why']],
                  auto_rank = if (identical(rank, "features")) "features" else "most", all_taxa = NULL) {

  stopifnot(is_one_of(area, names(page_areas)), is_scalar_character(label), is_scalar_character(title))

  if (!is.null(chain)) {
    stopifnot(
      is.list(chain), length(chain) > 0, !is.null(names(chain)), all(nzchar(names(chain))),
      all(vapply(chain, inherits, logical(1), "page_step")),
      is_one_of(result, names(chain)), all(draw %in% names(chain)),
      is.list(plot_defaults), all(sub("/.*$", "", names(plot_defaults)) %in% draw) )
    fns <- unique(unlist(lapply(chain, `[[`, "fn")))
  }

  list(
    area   = area,
    label  = label,
    title  = title,
    needs  = needs,
    chain  = chain,
    result = result,
    draw   = draw,
    wired  = wired,
    prep   = prep,
    aspect = aspect,
    fns    = fns,
    # The rank the page always uses ("features": the features as uploaded,
    # whatever the preparation says; the diversity pages, as their area
    # says), or NULL: the preparation's.
    rank = if (!is.null(rank)) match.arg(rank, "features"),
    # Why, in a sentence (the Preparation dialog).
    rank_why = rank_why,
    # Why the preparation's filter of the taxa is not used here, if it is not.
    all_taxa = all_taxa,
    # The rank atima chooses on the page, when the user chose none: "most",
    # the rank with the most taxa (`auto_rank()`), or "features".
    auto_rank = match.arg(auto_rank, c("most", "features")),
    plot_defaults = plot_defaults )
}


#' A page's own defaults of one plot's controls (`plot_defaults`): the
#' step's, and the plot type's over them.
#' @noRd
page_plot_defaults <- function (def, step, type) {
  args_over(def[['plot_defaults']][[step]], def[['plot_defaults']][[paste(step, type, sep = "/")]])
}


#______________________________________________________________________________
#' Every page, by id, in the order of the navigation.
#' @noRd
page_registry <- function () {
  schema_once("pages", {
    out <- list()
    for (area in names(page_areas))
      out <- c(out, get(paste0("pages_", area), mode = "function")())
    stopifnot(!anyDuplicated(names(out)))
    out
  })
}


#' The ids of the pages that are built, i.e. have a chain.
#' @noRd
built_pages <- function () {
  names(Filter(function (p) !is.null(p[['chain']]), page_registry()))
}


#' One page's definition.
#' @noRd
page_def <- function (id) {
  stopifnot(is_one_of(id, names(page_registry())))
  page_registry()[[id]]
}


#______________________________________________________________________________
#' Why a project cannot use a page, or `NULL` if it can.
#'
#' @param def    The page's definition.
#' @param state  The project's state in force (`state_effective()`).
#' @param tree   Does the project have a phylogenetic tree?
#' @return A sentence, or `NULL`.
#' @noRd
page_unmet <- function (def, state, tree = FALSE) {

  if (is.null(def[['chain']])) return ("This page is not built yet.")

  needs_unmet(def[['needs']], state, tree)
}


#______________________________________________________________________________
#' The steps a request runs: the result, the steps it draws and the
#' optional steps that are switched on, and every step those take their
#' input from, in chain order.
#'
#' @param def  The page's definition.
#' @param on   The names of the optional steps that are switched on.
#' @param fns  The function each step calls, by step name (a step with
#'             several wrappers calls the one its method belongs to). A step
#'             whose function takes no distances needs nothing from a step
#'             that makes them.
#' @return Step names.
#' @noRd
page_needed <- function (def, on = character(0), fns = list()) {

  chain  <- def[['chain']]
  wanted <- c(def[['result']], intersect(def[['draw']], names(Filter(function (s) !s[['optional']], chain))), on)
  needed <- character(0)

  visit <- function (name) {
    if (name %in% needed) return ()
    needed <<- c(needed, name)
    inputs <- chain[[name]][['inputs']]
    fn     <- fns[[name]] %||% chain[[name]][['fn']][[1]]
    takes  <- names(formals(getExportedValue("mieco", fn)))
    for (arg in names(inputs))
      if (arg %in% takes) visit(inputs[[arg]])
    if (!is.null(chain[[name]][['defaults_from']])) visit(chain[[name]][['defaults_from']][['step']])
  }

  for (name in unique(wanted)) visit(name)

  names(chain)[names(chain) %in% needed]
}


#______________________________________________________________________________
#' The registry as the browser's navigation needs it: the areas and their
#' pages, with no controls. The same for every project: the browser works
#' out from `needs` which pages the open project can use.
#' @noRd
pages_overview <- function () {
  lapply(names(page_areas), function (area) {
    ids <- names(Filter(function (p) p[['area']] == area, page_registry()))
    list(
      id    = unbox(area),
      label = unbox(page_areas[[area]][['short']] %||% page_areas[[area]][['label']]),
      icon  = unbox(page_areas[[area]][['icon']]),
      pages = lapply(ids, function (id) {
        def <- page_registry()[[id]]
        list(
          id    = unbox(id),
          label = unbox(def[['label']]),
          built  = unbox(!is.null(def[['chain']])),
          fns    = as.list(def[['fns']]),
          aspect = unbox(def[['aspect']]),
          needs = list(
            roles     = as.list(def[['needs']][['roles']]),
            any_roles = as.list(def[['needs']][['any_roles']]),
            data_type = as.list(def[['needs']][['data_type']]),
            tree      = unbox(def[['needs']][['tree']]) ))
      }))
  })
}
