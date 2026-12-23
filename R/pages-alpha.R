#______________________________________________________________________________
# The pages of the area "Alpha diversity" (`R/pages.R` says what a page is).
#
# Pages without a `chain` are listed, disabled, until they are built.
#______________________________________________________________________________


# The tables of a trend test of ordered groups: the test, the levels' means,
# and the steps between them (with covariates, their coefficients).
clme_tables <- list(alpha_clme = c("tests", "means", "constraints", "coef"))


#' @noRd
pages_alpha <- function () list(

  # A diversity metric of each sample, then a test of whether it differs
  # between groups (or follows a number, or a model). The figure is the
  # test's; its table comes first, then each sample's value. The trend test
  # of ordered groups (CLME) takes the project's subjects as a random
  # intercept, and its groups in the order the user puts them
  # (`R/level-order.R`); the other tests take a random effect only in a
  # model the user writes, as they always have here.
  alpha = page(
    area   = "alpha",
    label  = "Compare",
    chain  = list(
      alpha = step("alpha_div", title = "Diversity", defaults = list(metric = "shannon")),
      test  = step("alpha_test", x = "alpha", title = "Diversity test", defaults = list(test = "alpha_kruskal"),
                   tips = list(given = "The columns to adjust for beside the groups, with a test that fits a model."),
                   random = "alpha_clme", table_by = clme_tables) ),
    result = "test",
    draw   = c("test", "alpha"),
    wired  = list(groups = role("group"), random = role("subject")),
    all_taxa = "Diversity counts the rare taxa, so it is calculated on every taxon.",
    aspect = 1.25 ),

  # How many features each sample (or group) would have at other depths:
  # rarefaction and extrapolation of Hill numbers, the figure; and, when
  # switched on, the Hill numbers at an equal coverage or depth, a species
  # accumulation curve over samples, and estimates of the whole pool. Each
  # needs whole-number counts, since each counts singletons and doubletons.
  richness = page(
    area   = "alpha",
    label  = "Richness estimates",
    needs  = page_needs(data_type = "counts"),
    chain  = list(
      curve = step("hill_extrapolation", title = "Rarefaction and extrapolation", table = "asymptotic"),
      equal = step("hill_standardize", title = "At equal coverage", optional = TRUE),
      accum = step("species_accumulation", title = "Accumulation over samples", optional = TRUE),
      pool  = step("species_pool", title = "Size of the species pool", optional = TRUE) ),
    result = "curve",
    draw   = c("curve", "accum", "equal", "pool"),
    wired  = list(groups = role("group")),
    prep   = prep_instead(
      "Richness estimates extrapolate from the rare features of each sample's own reads, so they use the counts before rarefying.",
      depth = "as_is" ),
    all_taxa = "Richness estimates extrapolate from the rare taxa, so they use every taxon.",
    aspect = 1.25 ) )
