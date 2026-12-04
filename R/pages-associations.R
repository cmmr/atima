#______________________________________________________________________________
# The pages of the area "Associations" (`R/pages.R` says what a page is).
#
# Pages without a `chain` are listed, disabled, until they are built.
#______________________________________________________________________________


#' @noRd
pages_associations <- function () list(

  network = page(area = "associations", label = "Network", fns = c("feature_assoc", "assoc_network")),

  pairs = page(area = "associations", label = "Pairs", fns = c("assoc_pairs")),

  `network-properties` = page(area = "associations", label = "Network properties", fns = c("assoc_network_robustness", "assoc_network_vulnerability", "assoc_cohesion")) )
