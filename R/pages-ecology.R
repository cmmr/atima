#______________________________________________________________________________
# The pages of the area "Ecology" (`R/pages.R` says what a page is).
#______________________________________________________________________________


#' @noRd
pages_ecology <- function () {

# The coordinates of the samples, from the roles: longitude, then latitude.
coords <- role(c("longitude", "latitude"))

list(

  # What shapes the communities: Sloan's neutral model (which features are
  # more or less frequent than chance dispersal predicts), and, with a
  # tree, the phylogenetic null models (beta NTI and RC Bray, which
  # attribute each pair of samples to a process; NRI and NTI of each
  # sample).
  assembly = page(
    area   = "ecology",
    label  = "Assembly",
    needs  = page_needs(data_type = "counts"),
    chain  = list(
      neutral   = step("neutral_model", title = "Neutral model"),
      processes = step("assembly_processes", optional = TRUE, needs = page_needs(tree = TRUE), title = "Assembly processes"),
      mpd       = step("mpd_ses", optional = TRUE, needs = page_needs(tree = TRUE), title = "Net relatedness (NRI)"),
      mntd      = step("mntd_ses", optional = TRUE, needs = page_needs(tree = TRUE), title = "Nearest taxon (NTI)") ),
    result = "neutral",
    draw   = c("neutral", "processes", "mpd", "mntd"),
    wired  = list(groups = role("group")),
    aspect = 1.25 ),

  # How many samples (or groups of samples, as habitats) each feature
  # spreads over: generalists and specialists, and optionally which of them
  # depart from a null model.
  niche = page(
    area   = "ecology",
    label  = "Niche breadth",
    chain  = list(
      breadth = step("niche_breadth", title = "Niche breadth"),
      test    = step("niche_breadth_test", optional = TRUE, title = "Against a null model") ),
    result = "breadth",
    draw   = c("breadth", "test"),
    wired  = list(groups = role("group")),
    aspect = 1.25 ),

  # Whether poorer communities are subsets of richer ones (NODF), and
  # optionally whether more so than a null model gives.
  nestedness = page(
    area   = "ecology",
    label  = "Nestedness",
    chain  = list(
      nested = step("nodf", title = "Nestedness"),
      test = step("nodf_test", optional = TRUE, title = "Against a null model") ),
    result = "nested",
    draw   = c("nested", "test"),
    aspect = 1.1 ),

  # Whether samples closer together are more alike: a Mantel correlogram of
  # the distances between communities against distance classes of the
  # coordinates; optionally the distance-decay relationship (how fast
  # similarity falls with distance, its slope tested by permutation, and
  # the slopes of groups compared), Moran's I of alpha diversity, and the
  # spatial eigenvectors (dbMEM) of the sampling design. The coordinates
  # are used as they are (Euclidean distances, as mieco does); longitudes
  # and latitudes over a large area would need projecting first. Distance
  # decay may also be over one numeric column (time, depth) in place of the
  # coordinates.
  spatial = page(
    area   = "ecology",
    label  = "Spatial",
    needs  = page_needs(roles = c("latitude", "longitude")),
    chain  = list(
      dist  = step("beta_div", defaults = list(metric = "bray"), hide = c("pairs", "clust"), title = "Distances"),
      corr  = step("mantel_correlogram", dm = "dist", title = "Mantel correlogram"),
      decay = step("distance_decay", dm = "dist", optional = TRUE, title = "Distance decay",
                   table = c("fits", "comparisons", "pairs")),
      alpha = step("alpha_div", defaults = list(metric = "shannon"), title = "Alpha diversity"),
      moran = step("moran_i", x = "alpha", hide = "x", fixed = list(space = coords), optional = TRUE,
                   title = "Moran's I of alpha diversity"),
      mem   = step("dbmem", fixed = list(space = coords), optional = TRUE, title = "Spatial eigenvectors") ),
    result = "corr",
    draw   = c("corr", "decay", "moran", "mem"),
    wired  = list(y = coords, space = coords),
    plot_defaults = list(mem = list(coords = coords)),
    aspect = 1.4 ),

  # What share of each sink sample's community comes from each source
  # environment (SourceTracker). The source samples are those the role
  # `source` names, by their values of its column; every other sample the
  # preparation keeps is a sink.
  `source-tracking` = page(
    area   = "ecology",
    label  = "Source tracking",
    needs  = page_needs(roles = "source", data_type = "counts"),
    chain  = list(
      st = step("sourcetracker", fixed = list(sources = role("source", made = "values")), title = "Source tracking") ),
    result = "st",
    prep   = prep_instead(
      "SourceTracker rarefies the sources and the sinks itself, so it uses the counts before rarefying. The samples that are not source samples are the sinks.",
      depth = "as_is" ),
    aspect = 1.4 ) )
}

