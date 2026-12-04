#______________________________________________________________________________
# The pages of the area "Alpha diversity" (`R/pages.R` says what a page is).
#
# Pages without a `chain` are listed, disabled, until they are built.
#______________________________________________________________________________


#' @noRd
pages_alpha <- function () list(

  alpha = page(area = "alpha", label = "Compare", fns = c("alpha_div", "alpha_test")),

  richness = page(area = "alpha", label = "Richness estimates", needs = page_needs(data_type = "counts"), fns = c("hill_extrapolation", "hill_standardize", "species_accumulation", "species_pool")) )
