#______________________________________________________________________________
# The pages of the area "Associations" (`R/pages.R` says what a page is).
#
# Each starts from the associations between features (`feature_assoc()`,
# whose method is the step's selector), and goes on to the network they
# make, the pairs that pass a threshold, or the network's properties.
#
# Not here: comparing the networks of two groups of samples
# (`assoc_network_compare()`, `assoc_network_diff()`), which needs a network
# made from each group's samples alone; a chain has no step that splits
# the samples.
#______________________________________________________________________________


#' @noRd
pages_associations <- function () {

# The associations every page of the area starts from.
assoc <- function () step("feature_assoc", defaults = list(method = "sparcc"), title = "Associations")

list(

  # The network of the associations that pass a threshold, its clusters
  # and hubs; the table is the features' centralities and roles.
  network = page(
    area   = "associations",
    label  = "Network",
    chain  = list(
      assoc = assoc(),
      net   = step("assoc_network", x = "assoc", title = "Network") ),
    result = "net",
    plot_defaults = list(net = list(isolated = FALSE)),
    aspect = 1.1 ),

  # The pairs of features whose association passes a threshold, as a table;
  # the figure is the associations as a heat map.
  pairs = page(
    area   = "associations",
    label  = "Pairs",
    chain  = list(
      assoc = assoc(),
      pairs = step("assoc_pairs", x = "assoc", title = "Pairs") ),
    result = "assoc",
    draw   = c("pairs", "assoc"),
    tables = list(assoc = FALSE),
    aspect = 1.1 ),

  # How the network stands up to losing features, how much each feature
  # matters to it, and how connected each sample's community is.
  `network-properties` = page(
    area   = "associations",
    label  = "Network properties",
    chain  = list(
      assoc    = assoc(),
      net      = step("assoc_network", x = "assoc", title = "Network"),
      robust   = step("assoc_network_robustness", net = "net", title = "Robustness"),
      vuln     = step("assoc_network_vulnerability", net = "net", optional = TRUE, title = "Vulnerability"),
      cohesion = step("assoc_cohesion", x = "assoc", optional = TRUE, title = "Cohesion") ),
    result = "robust",
    draw   = c("robust", "vuln", "cohesion"),
    aspect = 1.25 ) )
}
