#______________________________________________________________________________
# The pages of the area "Alpha diversity" (`R/pages.R` says what a page is).
#
# Pages without a `chain` are listed, disabled, until they are built.
#______________________________________________________________________________


#' @noRd
pages_alpha <- function () list(

  # A diversity metric of each sample, then a test of whether it differs
  # between groups (or follows a number, or a model). The figure is the
  # test's; its table comes first, then each sample's value.
  alpha = page(
    area   = "alpha",
    label  = "Compare",
    chain  = list(
      alpha = step("alpha_div", title = "Diversity", defaults = list(metric = "shannon")),
      test  = step("alpha_test", x = "alpha", title = "Test", defaults = list(test = "alpha_kruskal")) ),
    result = "test",
    draw   = c("test", "alpha"),
    wired  = list(groups = role("group")),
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
      curve = step("hill_extrapolation", title = "Rarefaction and extrapolation", table = "asymptotic",
                   labels = list(conf_level = "Confidence level")),
      equal = step("hill_standardize", title = "At equal coverage", optional = TRUE,
                   labels = list(conf_level = "Confidence level")),
      accum = step("species_accumulation", title = "Accumulation over samples", optional = TRUE),
      pool  = step("species_pool", title = "Size of the species pool", optional = TRUE,
                   labels = list(conf_level = "Confidence level")) ),
    result = "curve",
    draw   = c("curve", "accum", "equal", "pool"),
    wired  = list(groups = role("group")),
    prep   = prep_instead(
      "Richness estimates extrapolate from the rare features of each sample's own reads, so they use the counts before rarefying.",
      depth = "as_is" ),
    aspect = 1.25 ) )
