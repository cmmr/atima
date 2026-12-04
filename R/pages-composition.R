#______________________________________________________________________________
# The pages of the area "Composition" (`R/pages.R` says what a page is).
#
# Pages without a `chain` are listed, disabled, until they are built.
#______________________________________________________________________________


#' @noRd
pages_composition <- function () list(

  `stacked-bars` = page(area = "composition", label = "Stacked bars", fns = c("plot_composition")),

  `heat-map` = page(area = "composition", label = "Heat map", fns = c("plot_abundance")),

  core = page(area = "composition", label = "Core features", fns = c("core_features", "core_abundance")),

  shared = page(area = "composition", label = "Shared features", needs = page_needs(roles = "group"), fns = c("shared_features")),

  `community-types` = page(area = "composition", label = "Community types", fns = c("enterotype", "dmm", "valencia")),

  ternary = page(area = "composition", label = "Ternary", needs = page_needs(roles = "group"), fns = c("plot_ternary")) )
