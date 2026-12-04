#______________________________________________________________________________
# The pages of the area "Ecology" (`R/pages.R` says what a page is).
#
# Pages without a `chain` are listed, disabled, until they are built.
#______________________________________________________________________________


#' @noRd
pages_ecology <- function () list(

  assembly = page(area = "ecology", label = "Assembly", fns = c("neutral_model", "assembly_processes", "mpd_ses", "mntd_ses")),

  niche = page(area = "ecology", label = "Niche breadth", fns = c("niche_breadth", "niche_breadth_test")),

  nestedness = page(area = "ecology", label = "Nestedness", fns = c("nodf", "nodf_test")),

  spatial = page(area = "ecology", label = "Spatial", needs = page_needs(roles = c("latitude", "longitude")), fns = c("moran_i", "dbmem", "mantel_correlogram")),

  `source-tracking` = page(area = "ecology", label = "Source tracking", needs = page_needs(roles = "source"), fns = c("sourcetracker")) )
