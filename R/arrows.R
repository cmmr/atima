#______________________________________________________________________________
# Arrows on an ordination: the taxa that change along its axes, at a rank
# the user chooses (mieco's `ord_biplot()`), drawn by `plot_scatter(arrows
# =)`. The ordination itself is the page's, on the features as uploaded
# (a diversity page's), and never changes with the arrows: they are fitted
# to it afterwards, from a table of their own (the same samples, rarefied
# alike, summed to the rank).
#
# The control ("Arrows", `arrows_rank`) is atima's, on every plot whose
# kind takes an `arrows` result that `ord_biplot()` makes (mieco's
# `made_by`), for the methods mieco names; with it a transform of the
# table ("Arrows' transform", `arrows_norm`). Its choices:
#
#  * "auto": for an ordination of the counts (PCA, RPCA, ..., which draws
#    its own loadings), arrows at the project's rank, its own loadings when
#    that is the features; for one of distances (PCoA, NMDS, ...), none;
#  * "none": no arrows;
#  * ".otu": the features as uploaded (an ordination of the counts: its own
#    loadings);
#  * a rank of the taxonomy.
#______________________________________________________________________________

arrows_params <- c("arrows_rank", "arrows_norm")


#' Does a plot kind take arrows that `ord_biplot()` makes? Its `arrows`
#' argument, or NULL.
#' @noRd
arrows_arg <- function (kind_args) {
  Find(function (a) identical(a[['type']], "result") && "ord_biplot" %in% as.character(unlist(a[['made_by']])), kind_args)
}


#' atima's controls of the arrows, for a plot whose kind takes them: in the
#' form `offered_params()` gives. The ranks are added for the project
#' (`arrows_rank_choices()`).
#' @noRd
arrows_controls <- function (arrows) {
  norms <- Find(function (p) identical(p[['name']], "norm"), mieco_entry("ord_biplot")[['params']])
  list(
    arrows_rank = list(
      name = "arrows_rank", label = "Arrows", type = "choice", atima = TRUE,
      desc = "Taxa fitted to the finished ordination, as arrows: which change along its axes. They do not change the ordination.",
      tip  = "Which taxa change along the axes, at a rank: fitted to the ordination, which they do not change.",
      default = "auto",
      auto = "For an ordination of the counts (PCA, RPCA, ...), the project's rank; for one of distances (PCoA, NMDS, ...), none",
      choices = arrows_rank_choices(), max_n = 1L, tier = "main", order = 40L,
      methods = as.list(as.character(unlist(arrows[['methods']]))) ),
    arrows_norm = list(
      name = "arrows_norm", label = "Arrows' transform", type = "choice", atima = TRUE,
      desc = "How the arrows' table is transformed before it is fitted to the ordination (`ord_biplot()`'s `norm`).",
      tip  = "How the arrows' table is transformed before it is fitted.",
      default = "auto",
      auto = "Robust CLR for RPCA and Phylo-RPCA, which saw the counts so; percentages otherwise",
      choices = c(list(list(id = "auto", name = "auto")),
                  lapply(Filter(is.list, norms[['choices']]), function (ch) list(id = ch[['id']], name = ch[['name']] %||% ch[['id']]))),
      max_n = 1L, tier = "more", order = 101L,
      methods = as.list(as.character(unlist(arrows[['methods']]))) ) )
}


#' The Arrows control's choices, with the project's ranks when known.
#' @param ranks  The taxonomy's ranks (`.otu` among them, left out).
#' @noRd
arrows_rank_choices <- function (ranks = character(0)) {
  c(list(list(id = "auto", name = "auto"), list(id = "none", name = "None"),
         list(id = ".otu", name = "Features as uploaded")),
    lapply(setdiff(as.character(unlist(ranks)), ".otu"), function (r) list(id = r, name = r)))
}


#' The arrows a checked plot draws: `list(rank, norm)` (`rank` ".otu" for
#' the features), or `list(none = TRUE)` for none, or NULL for the
#' ordination's own (or nothing to do). `given` is the plot's arguments as
#' sent, `fn` and `method` the ordination's, `state` the project's.
#' @noRd
arrows_resolve <- function (given, fn, method, state, ranks = character(0)) {
  rank <- given[['arrows_rank']] %||% "auto"
  norm <- given[['arrows_norm']] %||% "auto"
  if (!is_scalar_character(rank) || !rank %in% c("auto", "none", ".otu", setdiff(as.character(unlist(ranks)), ".otu")))
    stop("has an arrows rank that is not one of this project's")
  own <- identical(fn, "count_ord")    # an ordination of the counts draws its own loadings
  if (identical(rank, "auto")) {
    if (!own) return (NULL)
    rank <- state[['preparation']][['rank']] %||% ".otu"
  }
  if (identical(rank, "none")) return (list(none = TRUE))
  if (identical(rank, ".otu") && own) return (NULL)
  if (identical(norm, "auto")) norm <- if (method %in% c("rpca", "rpca_phylo")) "rclr" else "percent"
  list(rank = rank, norm = norm)
}
