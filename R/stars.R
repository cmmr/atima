#______________________________________________________________________________
# Stars: the analysis pages and plots a person keeps at hand. A starred page
# has a star in the navigation (and its area one, while it has a starred
# page); a starred plot has a star on its tab, and its page opens on it.
#
# Stars belong to the person (`users`, a guest too), not to a project, and
# are kept in `stars` (inst/sql/016_stars.sql): one row for a page, with
# `plot` empty, and one for each of its starred plots, named by the page's
# own tab key, "<step>/<type>", so that the same kind of plot on two pages
# is two stars. A starred plot's page is starred too; unstarring a page
# unstars its plots.
#
# A person also stars tests, methods and metrics: a choice of a control
# that picks from mieco's registries, by the control's name and the
# choice's id, kept in `star_choices` (inst/sql/017_star_choices.sql). Its
# control lists it first, on every page; it changes no default.
#______________________________________________________________________________

# The most choices a person keeps starred: more is refused.
max_star_choices <- 500L


#' The plot tabs a page can have, as "<step>/<type>": every plot of every
#' step it draws, whatever the method (`plot_schemas()`).
#' @noRd
page_plot_keys <- function (id) {
  schema_once(paste0("plot_keys_", id), {
    def <- page_def(id)
    if (is.null(def[['chain']])) character(0)
    else vapply(plot_schemas(def, list()), function (p) paste0(p[['step']], "/", p[['type']]), character(1))
  })
}


#' The caller's stars, without those of pages that are no longer built or
#' plots they no longer have.
#' @return list(pages, plots, choices): `pages` the starred pages' ids;
#'         `plots`, `list(page, plot)` each; `choices`, `list(param, choice)`
#'         each.
#' @noRd
stars_of <- function (DB, user_id) {

  rows <- db_query(DB, "SELECT page, plot FROM stars WHERE user_id = ? ORDER BY star_id", "Stars1", list(user_id), simplify = FALSE)
  ok   <- vapply(seq_len(nrow(rows)), function (i) {
    page <- rows[i, 'page']; plot <- rows[i, 'plot']
    page %in% built_pages() && (!nzchar(plot) || plot %in% page_plot_keys(page))
  }, logical(1))
  rows <- rows[ok, , drop = FALSE]

  pages <- rows[!nzchar(rows[['plot']]), 'page']
  plots <- rows[nzchar(rows[['plot']]), , drop = FALSE]

  choices <- db_query(DB, "SELECT param, choice FROM star_choices WHERE user_id = ? ORDER BY star_choice_id", "Stars8", list(user_id), simplify = FALSE)

  list(
    pages   = lapply(unique(pages), unbox),
    plots   = lapply(seq_len(nrow(plots)), function (i) list(page = unbox(plots[i, 'page']), plot = unbox(plots[i, 'plot']))),
    choices = lapply(seq_len(nrow(choices)), function (i) list(param = unbox(choices[i, 'param']), choice = unbox(choices[i, 'choice']))) )
}


#' The caller's stars.
#' @return list(pages, plots), as `stars_of()`.
#' @noRd
api_stars_list <- function (REQ) {
  stars_of(REQ[['DB']], REQ[['SESSION']][['user_id']])
}


#' Star or unstar a page, a plot of a page, (only to unstar) every page
#' of an area, or a control's choice (a test, method or metric). Starring a
#' plot stars its page; unstarring a page unstars its plots. Doing what is
#' done already changes nothing. Rows of pages no longer built are removed
#' on the way.
#'
#' @param page    A built page's id.
#' @param plot    One of the page's plot tabs, "<step>/<type>".
#' @param area    An area's id: with `on = FALSE`, every page of it.
#' @param param, choice  A control's name and one of its choices' ids.
#' @param on      Star (`TRUE`) or unstar.
#' @return list(pages, plots, choices), as `stars_of()`.
#' @noRd
api_stars_set <- function (REQ, on, page = NULL, plot = NULL, area = NULL, param = NULL, choice = NULL) {

  DB      <- REQ[['DB']]
  user_id <- REQ[['SESSION']][['user_id']]

  # A choice: nothing else with it.
  if (!is.null(param) || !is.null(choice)) {
    if (is.null(param) || is.null(choice) || !is.null(page) || !is.null(plot) || !is.null(area))
      stop_user("Say which control's choice to star, and nothing else.")
    if (!on)
      db_query(DB, "DELETE FROM star_choices WHERE user_id = ? AND param = ? AND choice = ?", "Stars9", list(user_id, param, choice))
    else {
      n <- db_query(DB, "SELECT COUNT(*) FROM star_choices WHERE user_id = ?", "Stars10", list(user_id))
      if (n >= max_star_choices) stop_user("You have starred ", max_star_choices, " choices: unstar some first.")
      db_query(DB, "INSERT INTO star_choices (user_id, param, choice) VALUES (?, ?, ?) ON CONFLICT (user_id, param, choice) DO NOTHING",
               "Stars11", list(user_id, param, choice))
    }
    return (stars_of(DB, user_id))
  }

  if (is.null(page) == is.null(area))
    stop_user("Say which page to star, which area to unstar, or which choice to star.")
  if (!is.null(area)) {
    if (!area %in% names(page_areas)) stop_user("There is no area '", area, "'.")
    if (on) stop_user("An area's star only shows that some of its pages are starred: star the pages.")
    if (!is.null(plot)) stop_user("An area has no plots to star.")
  }
  if (!is.null(page) && !page %in% built_pages())
    stop_user("There is no analysis page '", page, "'.")
  if (!is.null(plot) && !plot %in% page_plot_keys(page))
    stop_user("The page '", page, "' has no plot '", plot, "'.")

  db_transaction(DB, {

    # Stars of pages that are not built any more.
    gone <- setdiff(db_query(DB, "SELECT DISTINCT page FROM stars WHERE user_id = ?", "Stars2", list(user_id)), built_pages())
    for (p in gone) db_query(DB, "DELETE FROM stars WHERE user_id = ? AND page = ?", "Stars3", list(user_id, p))

    star <- function (page, plot = "")
      db_query(DB, "INSERT INTO stars (user_id, page, plot) VALUES (?, ?, ?) ON CONFLICT (user_id, page, plot) DO NOTHING",
               "Stars4", list(user_id, page, plot))

    if (!is.null(area)) {
      pages <- names(Filter(function (d) identical(d[['area']], area), page_registry()))
      for (p in pages) db_query(DB, "DELETE FROM stars WHERE user_id = ? AND page = ?", "Stars5", list(user_id, p))
    }
    else if (is.null(plot)) {
      if (on) star(page)
      else db_query(DB, "DELETE FROM stars WHERE user_id = ? AND page = ?", "Stars6", list(user_id, page))
    }
    else if (on) {
      star(page)
      star(page, plot)
    }
    else db_query(DB, "DELETE FROM stars WHERE user_id = ? AND page = ? AND plot = ?", "Stars7", list(user_id, page, plot))
  })

  stars_of(DB, user_id)
}
