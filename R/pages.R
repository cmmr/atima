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
#  * `tables`: which part of a step's result is its table, where
#    `as.data.frame()` of the whole result is not the table to show;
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
page_areas <- list(
  data         = list(label = "Data check",             icon = "magnifying-glass-chart"),
  composition  = list(label = "Composition",            icon = "chart-column"),
  alpha        = list(label = "Alpha diversity",        icon = "seedling"),
  beta         = list(label = "Beta diversity",         icon = "diagram-project"),
  da           = list(label = "Differential abundance", icon = "scale-unbalanced"),
  longitudinal = list(label = "Longitudinal",           icon = "chart-line"),
  associations = list(label = "Associations",           icon = "circle-nodes"),
  prediction   = list(label = "Prediction",             icon = "bullseye"),
  ecology      = list(label = "Ecology",                icon = "leaf"),
  planning     = list(label = "Planning",               icon = "calculator") )


#______________________________________________________________________________
#' One step of a page's chain.
#'
#' @param fn        The mieco function the step calls, or several wrappers
#'                  (`c("dist_ord", "count_ord")`) of which the chosen
#'                  method decides: the step's selector (`method`, `metric`
#'                  or `test`) offers the methods of all of them.
#' @param ...       Inputs taken from other steps, by argument name:
#'                  `dm = "dist"` gives the result of step `dist` as `dm`.
#'                  An argument for a count table that is not named here is
#'                  the prepared table.
#' @param optional  Can the user leave the step out? Only a step that no
#'                  other step needs may be.
#' @param defaults  Values atima starts the step's controls with, such as
#'                  the method, by argument name.
#' @param fixed     Values atima always passes and does not offer.
#' @param hide      Arguments atima does not offer, by name (besides those
#'                  it never offers, `page_hidden`).
#'                  A value may be a `role()`: the column(s) of the
#'                  project's roles, for an argument only R can give (such
#'                  as `space`).
#' @param on        For an optional step: is it switched on when the page
#'                  opens?
#' @param title     What the step is called in the controls, and its
#'                  result where mieco gives it no title.
#' @param needs     What the project must have for the step to run
#'                  (`page_needs()`), besides the whole-number counts its
#'                  function needs when mieco says so (`count_values`). An
#'                  optional step whose needs are not met is shown,
#'                  disabled, with the reason; a page's other steps are
#'                  covered by the page's `needs`.
#' @return A list of class `page_step`.
#' @noRd
step <- function (fn, ..., optional = FALSE, defaults = list(), fixed = list(), hide = character(0), on = FALSE,
                  title = NULL, needs = page_needs()) {
  stopifnot(is.character(fn), length(fn) >= 1)
  stopifnot(all(fn %in% getNamespaceExports("mieco")))
  stopifnot(is.null(title) || is_scalar_character(title))
  structure(class = "page_step", list(
    fn       = fn,
    inputs   = list(...),
    optional = isTRUE(optional),
    on       = isTRUE(on),
    defaults = defaults,
    fixed    = fixed,
    hide     = hide,
    title    = title,
    needs    = needs ))
}


# Arguments no page offers: atima passes the data with samples in rows,
# mieco's default (`margin = 1`).
page_hidden <- c("margin")


#' A default taken from one of the project's roles (`R/project-state.R`).
#' For a role that holds several columns (`group`), the first; for a role
#' that holds a column and some of its values (`control`), the column.
#'
#' @param name    The role, or several (`c("longitude", "latitude")`): their
#'                columns, in that order, when all of them are set.
#' @param values  For a role that holds a column and some of its values
#'                (`source`): a column made from it, with those values and
#'                `NA` for every other sample (`role_columns()`).
#' @noRd
role <- function (name, values = FALSE) {
  stopifnot(is.character(name), length(name) >= 1, all(name %in% state_roles))
  stopifnot(!isTRUE(values) || (length(name) == 1 && name %in% state_roles_levels))
  structure(list(role = name, values = isTRUE(values)), class = "page_role")
}


#' The name of the column `role(name, values = TRUE)` makes.
#' @noRd
role_column_name <- function (name) paste0(".", name)


#' What a project must have for a page to be offered.
#' @param roles      Roles that must be set.
#' @param data_type  Data types the page can use; `NULL` for any.
#' @param tree       Must the project have a phylogenetic tree?
#' @noRd
page_needs <- function (roles = character(0), data_type = NULL, tree = FALSE) {
  list(roles = roles, data_type = data_type, tree = isTRUE(tree))
}


#' Why a project does not meet some needs (`page_needs()`), or `NULL`.
#' @param what  "page" or "step", for the sentences.
#' @noRd
needs_unmet <- function (n, state, tree = FALSE, what = "page") {

  missing <- Filter(function (r) length(state[['roles']][[r]]) == 0, n[['roles']])
  if (length(missing) > 0)
    return (sprintf(
      "This %s needs to know which column holds the %s. Set it with the project's roles.",
      what, paste(state_role_labels[missing], collapse = " and ") ))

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
#' @param depth  `"as_is"` for a page that needs the counts before
#'               rarefying.
#' @noRd
prep_instead <- function (why, depth = NULL) {
  stopifnot(is_scalar_character(why), is.null(depth) || identical(depth, "as_is"))
  list(why = why, depth = if (!is.null(depth)) list(route = depth))
}


#______________________________________________________________________________
#' One page.
#' @param fns  For a page that is not built yet: the mieco functions it will
#'             call, which the navigation names. A built page's functions
#'             are its chain's.
#' @param tables  By step: the part(s) of its result to show as tables
#'                (`"importance"` of a random forest), `".row"` for a
#'                result of a few named values, shown as one row, or
#'                `FALSE` for none; a step not named shows
#'                `as.data.frame()` of its result.
#' @param plot_defaults  By step: values for the controls of its plots
#'                (those of its plot types that have the argument). A
#'                `role()` for an argument only R can give is the data
#'                frame of the role's columns (a map's `coords`).
#' @noRd
page <- function (area, label, needs = page_needs(), chain = NULL, result = NULL,
                  draw = result, wired = list(), prep = NULL, aspect = 1.25, fns = character(0),
                  tables = list(), plot_defaults = list()) {

  stopifnot(is_one_of(area, names(page_areas)), is_scalar_character(label))

  if (!is.null(chain)) {
    stopifnot(
      is.list(chain), length(chain) > 0, !is.null(names(chain)), all(nzchar(names(chain))),
      all(vapply(chain, inherits, logical(1), "page_step")),
      is_one_of(result, names(chain)), all(draw %in% names(chain)),
      is.list(tables), all(names(tables) %in% names(chain)),
      is.list(plot_defaults), all(names(plot_defaults) %in% draw) )
    fns <- unique(unlist(lapply(chain, `[[`, "fn")))
  }

  list(
    area   = area,
    label  = label,
    needs  = needs,
    chain  = chain,
    result = result,
    draw   = draw,
    wired  = wired,
    prep   = prep,
    aspect = aspect,
    fns    = fns,
    tables = tables,
    plot_defaults = plot_defaults )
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
      label = unbox(page_areas[[area]][['label']]),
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
            data_type = as.list(def[['needs']][['data_type']]),
            tree      = unbox(def[['needs']][['tree']]) ))
      }))
  })
}
