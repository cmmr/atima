#______________________________________________________________________________
# The pages of the area "Beta diversity" (`R/pages.R` says what a page is).
#
# Pages without a `chain` are listed, disabled, until they are built.
#______________________________________________________________________________


#' @noRd
pages_beta <- function () list(

  # Distances between samples, then an ordination of them (or of the
  # counts themselves, for the methods of `count_ord()`), and optionally a
  # test of whether the groups differ. The figure is the ordination; the
  # test's result is a table beside the ordination's.
  ordination = page(
    area   = "beta",
    label  = "Ordination",
    chain  = list(
      dist = step("beta_div", defaults = list(metric = "bray"), hide = c("pairs", "clust")),
      ord  = step(c("dist_ord", "count_ord"), dm = "dist", defaults = list(method = "pcoa")),
      test = step("dist_test", dm = "dist", optional = TRUE, defaults = list(test = "permanova")) ),
    result = "ord",
    draw   = c("ord", "test"),
    wired  = list(groups = role("group")),
    aspect = 1.25 ),

  distances = page(area = "beta", label = "Distances", fns = c("beta_div", "plot_heatmap")),

  `group-tests` = page(area = "beta", label = "Group tests", needs = page_needs(roles = "group"), fns = c("dist_test")),

  explains = page(area = "beta", label = "What explains it", fns = c("envfit", "varpart", "forward_select", "bioenv")),

  turnover = page(area = "beta", label = "Turnover and nestedness", fns = c("beta_partition")),

  drivers = page(area = "beta", label = "What drives the difference", needs = page_needs(roles = "group"), fns = c("simper")),

  mantel = page(area = "beta", label = "Matrix correlation", fns = c("mantel", "mantel_partial", "mantel_regression")) )
