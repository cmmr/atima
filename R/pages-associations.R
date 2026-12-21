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


#' Why the steps after `feature_assoc()` cannot use a method: each of them
#' (a network, the pairs that pass, cohesion) reads the associations on a
#' correlation scale, and a method whose registry row says it gives a
#' dissimilarity (`kind`; the variance of log ratios, phi_s) gives none.
#' @noRd
assoc_dissimilar <- function (choice) {
  if (!identical(choice[['kind']], "dissimilarity")) return (NULL)
  sprintf(
    "%s gives a dissimilarity, not an association on a correlation scale, which the steps after it need.",
    choice[['name']] %||% choice[['id']] )
}


#' @noRd
pages_associations <- function () {

# The associations every page of the area starts from.
assoc <- function (...) step("feature_assoc", defaults = list(method = "sparcc"), title = "Associations", unavailable = assoc_dissimilar, ...)

list(

  # The network of the associations that pass a threshold, its clusters
  # and hubs; the table is the features' centralities and roles. The
  # threshold may be the one random matrix theory finds (`"rmt"`, MENA's);
  # the scan it comes from, the tests of the eigenvalues' spacings at each
  # cutoff, is an optional step of its own (`assoc_rmt()`). Where no
  # cutoff passes, the network's step says so at its threshold.
  network = page(
    area   = "associations",
    label  = "Network",
    chain  = list(
      assoc = assoc(),
      net   = step("assoc_network", x = "assoc", title = "Network"),
      rmt   = step("assoc_rmt", x = "assoc", optional = TRUE, hide = "thresholds", title = "RMT threshold") ),
    result = "net",
    draw   = c("net", "rmt"),
    aspect = 1.1 ),

  # The pairs of features whose association passes a threshold: the
  # figure is a dot chart of the strongest, and the table all of them; the
  # associations as a heat map are a tab away.
  pairs = page(
    area   = "associations",
    label  = "Pairs",
    chain  = list(
      assoc = assoc(table = FALSE),
      pairs = step("assoc_pairs", x = "assoc", title = "Pairs") ),
    result = "pairs",
    draw   = c("pairs", "assoc"),
    aspect = 1.1 ),

  # How the network stands up to losing features, how much each feature
  # matters to it, how connected each sample's community is, and how its
  # modularity, clustering and path lengths compare with those of random
  # networks of as many features and edges (MENA's comparison), with the
  # small-world coefficient (sigma) as a table of its own.
  `network-properties` = page(
    area   = "associations",
    label  = "Network properties",
    chain  = list(
      assoc    = assoc(),
      net      = step("assoc_network", x = "assoc", title = "Network"),
      robust   = step("assoc_network_robustness", net = "net", title = "Robustness"),
      vuln     = step("assoc_network_vulnerability", net = "net", optional = TRUE, title = "Vulnerability"),
      cohesion = step("assoc_cohesion", x = "assoc", optional = TRUE, title = "Cohesion"),
      random   = step("assoc_network_random", net = "net", optional = TRUE, title = "Random networks",
                      attrs = c(sigma = "small-world coefficient (sigma)")) ),
    result = "robust",
    draw   = c("robust", "vuln", "cohesion", "random"),
    aspect = 1.25 ) )
}
