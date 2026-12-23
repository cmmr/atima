#______________________________________________________________________________
# The pages of the area "Ecology" (`R/pages.R` says what a page is).
#______________________________________________________________________________


#' @noRd
pages_ecology <- function () {

# The coordinates of the samples, from the roles: longitude, then latitude.
coords <- role(c("longitude", "latitude"))

list(

  # What shapes the communities: Sloan's neutral model (which features are
  # more or less frequent than chance dispersal predicts); how stochastic
  # each group's assembly is against null tables (NST and MST, Ning et
  # al.), with the groups compared by bootstrap; and, with a tree, the
  # phylogenetic null models (beta NTI and RC Bray, which attribute each
  # pair of samples to a process; NRI and NTI of each sample), after the
  # check they rest on, the phylogenetic signal in the taxa's niche
  # preferences (Stegen et al.: closely related taxa prefer similar
  # environments, along the project's numeric columns). Both of the new
  # steps can take minutes on large tables (`slow`): NST with the number of
  # samples, the signal with the square of the number of taxa. iCAMP
  # (Ning et al. 2020) attributes the processes as the assembly processes
  # do, but within bins of closely related taxa, and weighs each bin by
  # its abundance: what share of the community each process governs, and
  # which bins each governs. Slower still: with the number of pairs of
  # samples, times the draws.
  assembly = page(
    area   = "ecology",
    label  = "Assembly",
    needs  = page_needs(data_type = "counts"),
    chain  = list(
      # (Split, a model of each level's samples: the figure shows one group
      # in each panel, so groups are the user's to ask for.)
      neutral   = step("neutral_model", title = "Neutral model", split_without = "groups"),
      nst       = step("stochasticity_ratio", optional = TRUE, title = "Stochasticity ratio (NST)",
                       table = c("groups", "pairs", "bootstrap", "comparisons"),
                       slow = paste(
                         "This can take minutes on a large table: about a minute for 200 samples and ten for 1,000, with",
                         "1,000 null tables. Fewer null tables (Draws), or no comparison of the groups, make it quicker.")),
      signal    = step("phylo_signal", optional = TRUE, needs = page_needs(tree = TRUE), title = "Phylogenetic signal",
                       hide = c("taxa_dm", "breaks"), labels = list(formula = "Variables", n_classes = "Distance classes"),
                       columns = list(formula = list(class = "numeric", none = "Every numeric column")),
                       table = c("classes", "optima"),
                       slow = paste(
                         "Its time grows with the square of the number of taxa: about a second for 500 taxa and 15 for 2,000.",
                         "On a large table, keep only the taxa found in a share of the samples (the Preparation's filter of the",
                         "taxa), as papers do.")),
      processes = step("assembly_processes", optional = TRUE, needs = page_needs(tree = TRUE), title = "Assembly processes"),
      bins      = step("icamp", optional = TRUE, needs = page_needs(tree = TRUE), title = "Processes by bin (iCAMP)",
                       hide = "taxa_dm", table = c("pairs", "groups", "bins", "contributions", "taxa"),
                       labels = list(max_distance = "Bin distance", min_bin_size = "Smallest bin", conf_threshold = "Confidence threshold"),
                       slow = paste(
                         "This can take minutes on a large table: about 11 seconds for 50 samples and 1,000 taxa, minutes for 200",
                         "samples and possibly hours for 1,000, as every pair of samples is compared in every bin, in each draw.",
                         "Groups (only the pairs within a group are compared), fewer draws (Draws), or keeping only the taxa found",
                         "in a share of the samples (the Preparation's filter of the taxa) make it quicker.")),
      mpd       = step("mpd_ses", optional = TRUE, needs = page_needs(tree = TRUE), title = "Net relatedness (NRI)"),
      mntd      = step("mntd_ses", optional = TRUE, needs = page_needs(tree = TRUE), title = "Nearest taxon (NTI)") ),
    result = "neutral",
    draw   = c("neutral", "nst", "signal", "processes", "bins", "mpd", "mntd"),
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

  # Where along a numeric variable the taxa change, and where many change
  # together (TITAN, threshold indicator taxa analysis). Its indicator
  # values compare abundances between samples, and `titan()` has no
  # transform of its own, so it gets each sample's percentages: the same
  # result as the counts when they are rarefied, and not a result of the
  # sequencing depth when they are not. The variable is chosen as the Matrix
  # correlation page's is. One permutation of the samples serves every split
  # (`permute = "gradient"`): seconds where the default takes a minute on
  # one core, and, for as many permutations, closer to what many would give
  # (mieco's `?titan`, "Permutations"). It starts with 100 bootstrap
  # resamples, not mieco's 500: the example of 1,006 samples (gems) takes
  # 20 seconds on four cores rather than two minutes, which is past a
  # shared server's time limit, and finds nearly the same taxa. A final
  # analysis should use more.
  thresholds = page(
    area   = "ecology",
    label  = "Thresholds",
    title  = "Threshold indicator taxa (TITAN)",
    chain  = list(
      abund = step("normalize", defaults = list(norm = "percent"), title = "Abundances"),
      titan = step("titan", counts = "abund", defaults = list(permute = "gradient", n_bootstraps = 100), title = "Change points",
                   labels = list(gradient = "Variable", min_split = "Min samples per side", index = "Indicator value")) ),
    result = "titan",
    wired  = list(gradient = role("covariates", class = "numeric", fallback = TRUE)),
    aspect = 1.25 ),

  # Whether samples closer together are more alike: a Mantel correlogram of
  # the distances between communities against classes of the distances
  # between their places; optionally the distance-decay relationship (how
  # fast similarity falls with distance, its slope tested by permutation,
  # and the slopes of groups compared), Moran's I of alpha diversity, and
  # the spatial eigenvectors (dbMEM) of the sampling design. The places are
  # longitudes and latitudes, so the distances between them follow the
  # Earth's surface (`geo_dist()`), in kilometres.
  spatial = page(
    area   = "ecology",
    label  = "Spatial",
    needs  = page_needs(roles = c("latitude", "longitude")),
    chain  = list(
      dist  = step("beta_div", defaults = list(metric = "bray"), hide = c("pairs", "clust"), title = "Distances"),
      geo   = step("geo_dist", fixed = list(space = coords), hide = c("space", "radius", "units"), title = "Distances between places"),
      corr  = step("mantel_correlogram", dm = "dist", y = "geo", hide = "y", title = "Mantel correlogram"),
      decay = step("distance_decay", dm = "dist", space = "geo", hide = "space", optional = TRUE, title = "Distance decay",
                   table = c("fits", "comparisons", "pairs")),
      alpha = step("alpha_div", defaults = list(metric = "shannon"), title = "Alpha diversity"),
      moran = step("moran_i", x = "alpha", space = "geo", hide = c("x", "space"), optional = TRUE,
                   title = "Moran's I of alpha diversity"),
      mem   = step("dbmem", space = "geo", hide = "space", optional = TRUE, title = "Spatial eigenvectors") ),
    result = "corr",
    draw   = c("corr", "decay", "moran", "mem"),
    plot_defaults = list(mem = list(coords = coords)),
    aspect = 1.4 ),

  # What share of each sink sample's community comes from each source
  # environment: by SourceTracker (a Gibbs sampler, which rarefies the
  # sources and the sinks), or by FEAST (a maximum-likelihood fit, exact and
  # quick, which need not rarefy). The source samples are those the role
  # `source` names, by their values of its column; the sinks are those the
  # role `sink` names, or, without it, every other sample the preparation
  # keeps. FEAST starts with each environment's samples pooled, as
  # SourceTracker always has them: unpooled, each source sample is a source
  # of its own, with a slice of each bar and a column of the table, and ten
  # times slower.
  `source-tracking` = page(
    area   = "ecology",
    label  = "Source tracking",
    needs  = page_needs(roles = "source", data_type = "counts"),
    chain  = list(
      st = step(c("sourcetracker", "feast"), fixed = list(sources = role("source", made = "values")), title = "Source tracking",
                defaults = list(method = "sourcetracker", environments = TRUE),
                table = c("proportions", "sd", "fit"), tips = feast_tips,
                slow = paste(
                  "A few seconds for 200 samples and about 15 for 1,000. FEAST with Pool each source off, and SourceTracker with",
                  "larger depths or more restarts, can take minutes.")) ),
    result = "st",
    prep   = prep_instead(
      "Source tracking uses the counts before rarefying: SourceTracker rarefies the sources and the sinks itself, and FEAST has no need to. The sinks are the samples the project's roles name as sinks; without that role, every sample that is not a source.",
      depth = "as_is", only = c("source", "sink") ),
    aspect = 1.4 ) )
}


# What `feast()`'s settings are, in a sentence each.
feast_tips <- list(
  environments = "Pool the samples of each source environment into one source, which is much quicker than one source for each sample.",
  max_iters    = "The most times the estimates of each sink are refined.",
  tol          = "The estimates of a sink are settled when refining them raises the log-likelihood by less than this." )
