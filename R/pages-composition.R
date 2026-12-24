#______________________________________________________________________________
# The pages of the area "Composition" (`R/pages.R` says what a page is).
#
# Pages without a `chain` are listed, disabled, until they are built.
#______________________________________________________________________________


#' @noRd
pages_composition <- function () list(

  # Stacked bars of each sample's composition, drawn by mieco's plot
  # function from the prepared table itself (a drawing step). The table is
  # what was drawn: a row for each sample and segment, with its proportion.
  `stacked-bars` = page(
    area   = "composition",
    label  = "Stacked bars",
    chain  = list(bars = step("plot_composition", table = "table")),
    result = "bars",
    wired  = list(groups = role("group")),
    aspect = 1.6 ),

  # A heat map of the most abundant features in each sample, drawn from the
  # prepared table; the transformation (`norm`) is a control of the page.
  `heat-map` = page(
    area   = "composition",
    label  = "Heat map",
    chain  = list(heatmap = step("plot_abundance", table = "values")),
    result = "heatmap",
    wired  = list(groups = role("group")),
    aspect = 1.25 ),

  # The features present in most samples, overall or in each group; and,
  # optionally, how much of each sample the core of all samples makes up
  # (`core_abundance()`, so without its groups), tested between the groups;
  # and, optionally, Shade & Stopnisek's abundance-occupancy core: the
  # features ranked by occupancy (within the groups, with groups), and the
  # core the top ones up to the last that adds enough to the mean
  # Bray-Curtis dissimilarity between samples. mieco's figure can draw a
  # neutral model's fit over it (`plot_occurrence(neutral = )`), but a
  # page's plot takes no other step's result, so it is drawn without.
  core = page(
    area   = "composition",
    label  = "Core features",
    chain  = list(
      core      = step("core_features"),
      abundance = step("core_abundance", title = "Core abundance", fixed = list(groups = NULL), omit = "data"),
      test      = step("alpha_test", x = "abundance", title = "Core abundance between groups", optional = TRUE,
                       defaults = list(test = "alpha_kruskal"), table_by = clme_tables),
      occupancy = step("core_occupancy", optional = TRUE, title = "Abundance-occupancy core", table = c("features", "curve")) ),
    result = "core",
    draw   = c("core", "test", "occupancy"),
    wired  = list(groups = role("group")),
    aspect = 1.4 ),

  # The features each group has, and those the groups share.
  shared = page(
    area   = "composition",
    label  = "Shared features",
    needs  = page_needs(roles = "group"),
    chain  = list(shared = step("shared_features")),
    result = "shared",
    wired  = list(groups = role("group")),
    aspect = 1.4 ),

  # Community types: enterotypes from distances between samples (by
  # default the Jensen-Shannon distances of Arumugam et al.), or
  # Dirichlet-multinomial mixtures and VALENCIA's community state types
  # from the counts themselves, which need no distances.
  `community-types` = page(
    area   = "composition",
    label  = "Community types",
    chain  = list(
      dist  = step("beta_div", defaults = list(metric = "jensen"), hide = c("pairs", "clust")),
      types = step(c("enterotype", "dmm", "valencia"), x = "dist") ),
    result = "types",
    wired  = list(groups = role("group")),
    aspect = 1.4 ),

  # Each sample's proportions of three features (samples mode, `parts`),
  # or each feature's share between three groups (features mode, the
  # default, which needs a group of three levels).
  ternary = page(
    area   = "composition",
    label  = "Ternary",
    needs  = page_needs(roles = "group"),
    chain  = list(ternary = step("plot_ternary")),
    result = "ternary",
    wired  = list(groups = role("group")),
    aspect = 1.15 ) )
