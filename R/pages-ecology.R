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
      nested = step("nodf", title = "Nestedness", table = ".row"),
      test = step("nodf_test", optional = TRUE, title = "Against a null model") ),
    result = "nested",
    draw   = c("nested", "test"),
    aspect = 1.1 ),

  # Whether samples closer together are more alike: a Mantel correlogram of
  # the distances between communities against distance classes of the
  # coordinates; optionally Moran's I of alpha diversity, and the spatial
  # eigenvectors (dbMEM) of the sampling design. The coordinates are used
  # as they are (Euclidean distances, as mieco does); longitudes and
  # latitudes over a large area would need projecting first.
  spatial = page(
    area   = "ecology",
    label  = "Spatial",
    needs  = page_needs(roles = c("latitude", "longitude")),
    chain  = list(
      dist  = step("beta_div", defaults = list(metric = "bray"), hide = c("pairs", "clust"), title = "Distances"),
      corr  = step("mantel_correlogram", dm = "dist", title = "Mantel correlogram"),
      alpha = step("alpha_div", defaults = list(metric = "shannon"), title = "Alpha diversity"),
      moran = step("moran_i", x = "alpha", hide = "x", fixed = list(space = coords), optional = TRUE,
                   title = "Moran's I of alpha diversity"),
      mem   = step("dbmem", fixed = list(space = coords), optional = TRUE, title = "Spatial eigenvectors") ),
    result = "corr",
    draw   = c("corr", "moran", "mem"),
    wired  = list(y = coords),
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
      st = step("sourcetracker", fixed = list(sources = role("source", made = "values")), title = "Source tracking",
                data_defaults = source_depths) ),
    result = "st",
    prep   = prep_instead(
      "SourceTracker rarefies the sources and the sinks itself, so it uses the counts before rarefying. The samples that are not source samples are the sinks.",
      depth = "as_is" ),
    aspect = 1.4 ) )
}


#' The rarefaction depths of source tracking that the project's samples
#' allow: mieco's (1,000 reads for the pooled sources, and the same for
#' each sink), or less where the shallowest pooled source environment or
#' the shallowest sink has fewer. A sink is any sample whose source column
#' holds none of the source values. The preparation can only leave samples
#' out, so a depth every sink allows is one the sinks it keeps allow.
#' @return `list(depth, sink_depth)`, or an empty list when the summary
#'         does not say (a summary made before it kept `level_reads`).
#' @noRd
source_depths <- function (summary, state) {

  role <- state[['roles']][['source']]
  col  <- role[['column']]
  lv   <- as.character(unlist(role[['levels']]))
  r    <- summary[['level_reads']][[col %||% ""]]
  if (is.null(r) || length(lv) == 0) return (list())

  dflt <- as.integer(formals(mieco::sourcetracker)[['depth']])
  src  <- unlist(r[['sum']][intersect(lv, names(r[['sum']]))])
  sink <- c(unlist(r[['min']][setdiff(names(r[['min']]), lv)]), r[['na_min']])
  if (length(src) == 0 || length(sink) == 0) return (list())

  depth <- as.integer(max(1, min(dflt, floor(min(src)))))
  list(depth = depth, sink_depth = as.integer(max(1, min(depth, floor(min(sink))))))
}
