#______________________________________________________________________________
# The pages of the area "Beta diversity" (`R/pages.R` says what a page is).
#
# Pages without a `chain` are listed, disabled, until they are built.
#______________________________________________________________________________


# The tests of `dist_test()` that compare groups of samples (Group tests);
# the others correlate distances with a variable (Matrix correlation).
dist_group_tests <- c("permanova", "permdisp", "anosim", "mrpp", "mirkat")
dist_mantel_tests <- c("mantel", "mantel_partial")


#' @noRd
pages_beta <- function () {

# An ordination starts as a PCoA, drawn on two axes: mieco computes three
# for most methods, which a plot of two does not need.
ord_defaults <- list(method = "pcoa", n_axes = 2L)

# What mieco's first words on a setting leave out.
ord_tips <- list(t = "How many steps the random walk takes. More smooth away more: first noise, then real structure.")

list(

  # Distances between samples, then an ordination of them (or of the
  # counts themselves, for the methods of `count_ord()`), and optionally a
  # test of whether the groups differ. The figure is the ordination; the
  # test's result is a table beside the ordination's. DCA is here for the
  # lengths of its gradients, so the table of its axes comes first (and
  # `result_notes()` says them above the figure).
  ordination = page(
    area   = "beta",
    label  = "Ordination",
    chain  = list(
      dist = step("beta_div", defaults = list(metric = "bray"), hide = c("pairs", "clust")),
      ord  = step(c("dist_ord", "count_ord"), dm = "dist", defaults = ord_defaults, tips = ord_tips, table_by = list(dca = c("axes", "scores", "loadings"))),
      test = step("dist_test", dm = "dist", title = "Distance test", optional = TRUE, defaults = list(test = "permanova")) ),
    result = "ord",
    draw   = c("ord", "test"),
    wired  = list(groups = role("group")),
    aspect = 1.25 ),

  # The distances themselves: a heat map of every pair of samples, ordered
  # by the groups and clustered within them, and the matrix as the table.
  distances = page(
    area   = "beta",
    label  = "Distances",
    chain  = list(
      dist = step("beta_div", defaults = list(metric = "bray"), hide = c("pairs", "clust")) ),
    result = "dist",
    wired  = list(groups = role("group")),
    aspect = 1.25 ),

  # Whether the groups differ: a test of the distances (PERMANOVA by
  # default), and PERMDISP beside it, without which a PERMANOVA cannot be
  # read (groups that differ only in spread also give a small p-value).
  `group-tests` = page(
    area   = "beta",
    label  = "Group tests",
    needs  = page_needs(roles = "group"),
    chain  = list(
      dist = step("beta_div", defaults = list(metric = "bray"), hide = c("pairs", "clust")),
      test = step("dist_test", dm = "dist", title = "Distance test", only = dist_group_tests, defaults = list(test = "permanova")),
      disp = step("dist_test", dm = "dist", title = "Spread", only = "permdisp",
                  defaults = list(test = "permdisp"), optional = TRUE, on = TRUE) ),
    result = "test",
    draw   = c("test", "disp"),
    wired  = list(groups = role("group")),
    aspect = 1.25 ),

  # Which of the samples' variables line up with the differences between
  # them: each variable fitted onto an ordination (`envfit()`), the figure;
  # forward selection of the variables that explain the distances best
  # (db-RDA); and the subset of numeric variables whose distances
  # correlate best with them (BIO-ENV); and how the variation splits among
  # sets of variables, its sets named by their columns (`sets`): into the
  # fractions of a Venn diagram among two to four sets (`varpart()`), or
  # into each set's individual importance, its own fraction and an equal
  # share of those it shares, among any number of sets, or of the columns
  # of one set, each on its own (`varpart_hierarchical()`). Both partition
  # the page's distances (db-RDA), so the controls only a table of counts
  # takes (a transform, CCA's chi-square and its permutations) are not
  # offered.
  explains = page(
    area   = "beta",
    label  = "What explains it",
    chain  = list(
      dist   = step("beta_div", defaults = list(metric = "bray"), hide = c("pairs", "clust")),
      ord    = step(c("dist_ord", "count_ord"), dm = "dist", defaults = ord_defaults, tips = ord_tips),
      # (The variables are chosen as columns, each fitted by itself.)
      fit    = step("envfit", ord = "ord", title = "Fitted variables", omit = "counts",
                    hide = c("norm", "pseudocount"), labels = list(axes = "Axes fitted", formula = "Variables fitted"),
                    tips = list(formula = "Which columns of the metadata to fit onto the ordination. Each one chosen is fitted, whatever it holds."),
                    columns = list(formula = list(class = "any", none = "Automatic"))),
      select = step("forward_select", x = "dist", title = "Forward selection", optional = TRUE, on = TRUE,
                    labels = list(formula = "Candidates")),
      subset = step("bioenv", dm = "dist", title = "Best subset (BIO-ENV)", optional = TRUE,
                    labels = list(formula = "Variables searched")),
      parts  = step(c("varpart", "varpart_hierarchical"), x = "dist", title = "Variation partitioning", optional = TRUE,
                    hide = c("norm", "pseudocount", "chisquare", "permutations"),
                    table = c("sets", "commonalities", "unions")) ),
    result = "fit",
    draw   = c("fit", "select", "subset", "parts"),
    aspect = 1.25 ),

  # How much of the dissimilarity between each pair of samples comes from
  # replacing features (turnover) and how much from one having a subset of
  # the other's (nestedness).
  turnover = page(
    area   = "beta",
    label  = "Turnover",
    title  = "Turnover and nestedness",
    chain  = list(
      part = step("beta_partition", title = "Partition", hide = c("pairs", "clust")) ),
    result = "part",
    wired  = list(groups = role("group")),
    aspect = 1 ),

  # Which features contribute most to the dissimilarity between each pair
  # of groups (SIMPER). A list of taxa, not a diversity: it takes the
  # project's rank (atima's or the user's), not the features the other
  # pages of the area always use (`rank = NULL`).
  drivers = page(
    area   = "beta",
    label  = "What drives it",
    title  = "What drives the difference",
    rank   = NULL,
    needs  = page_needs(roles = "group"),
    chain  = list(
      contrib = step("simper", title = "Contributions") ),
    result = "contrib",
    wired  = list(groups = role("group")),
    aspect = 0.8 ),

  # Whether the distances between samples follow the differences in a
  # variable (a Mantel test, or a partial one that holds another variable
  # constant), and optionally a regression of the distances on several
  # (multiple regression on distance matrices). The variable is the first
  # numeric covariate, else the project's first numeric column, until one
  # is chosen (`role(fallback = TRUE)`): the page says it was chosen for
  # the user, who confirms or changes it.
  mantel = page(
    area   = "beta",
    label  = "Matrix correlation",
    chain  = list(
      dist       = step("beta_div", defaults = list(metric = "bray"), hide = c("pairs", "clust")),
      test       = step("dist_test", dm = "dist", title = "Mantel test", only = dist_mantel_tests,
                        defaults = list(test = "mantel"), hide = c("y", "formula"),
                        labels = list(groups = "Variable", given = "Holding constant")),
      regression = step("mantel_regression", dm = "dist", title = "Regression on distances", optional = TRUE) ),
    result = "test",
    draw   = c("test", "regression"),
    wired  = list(groups = role("covariates", class = "numeric", fallback = TRUE)),
    aspect = 1.25 ),

  # One ordination of this project's table and a second project's, of the
  # same samples (taxa and metabolites): Joint-RPCA, with samples that both
  # tables place together and the features of both as its loadings; a
  # feature that both have takes its project's title after its name. The
  # test samples, held out for the cross-validated error, are chosen by
  # mieco, or named by a column of "train" and "test".
  `joint-ordination` = page(
    area   = "beta",
    label  = "Joint ordination",
    title  = "Joint ordination of two projects",
    chain  = list(
      joint = step("rpca_joint", title = "Joint ordination", second = list(counts = "pair"), fixed = list(shared_names = "suffix"),
                   labels = list(test_samples = "Train/test column", n_test_samples = "Test samples", max_iters = "Iterations",
                                 min_feature_frequency = "Min feature freq."),
                   tips   = list(
                     test_samples          = "A column of this project's metadata that says \"test\" for the samples to hold out and \"train\" for the others. Without one, they are chosen.",
                     n_test_samples        = "How many samples to hold out, to measure how well the model predicts samples it has not seen. They are chosen spread along the first axis.",
                     n_axes                = "How many axes the joint model has.",
                     max_iters             = "How many times the model is refined.",
                     norm                  = "The robust centered log ratio of each table, or none for tables that are transformed already.",
                     min_sample_count      = "Leave out samples whose total is not above this, in either table.",
                     min_feature_count     = "Leave out features whose total is not above this, in each table.",
                     min_feature_frequency = "Leave out features found in no more than this percentage of the samples, in each table.",
                     distances             = "Also make a table of the distances between the samples in the ordination."),
                   table = c("scores", "axes", "loadings", "cv_error"), attrs = c(dm = "distances")) ),
    result = "joint",
    wired  = list(groups = role("group")),
    aspect = 1.25 ),

  # Whether two tables of the same samples tell the same story: the
  # distances between the samples in each, each ordinated (a PCoA), the
  # second project's turned, moved and scaled onto this one's to fit it as
  # well as it can (Procrustes), and a permutation test of the fit
  # (PROTEST).
  procrustes = page(
    area   = "beta",
    label  = "Procrustes",
    title  = "Procrustes comparison of two projects",
    chain  = list(
      dist  = step("beta_div", defaults = list(metric = "bray"), hide = c("pairs", "clust"), title = "Distances: this project"),
      dist2 = step("beta_div", defaults = list(metric = "bray"), hide = c("pairs", "clust"), title = "Distances: second project",
                   second = list(counts = "table")),
      fit   = step("procrustes", ord = "dist2", target = "dist", title = "Procrustes", labels = list(n_axes = "PCoA axes")),
      test  = step("procrustes_test", ord = "dist2", target = "dist", title = "Test (PROTEST)", optional = TRUE, on = TRUE,
                   labels = list(n_axes = "PCoA axes")) ),
    result = "fit",
    draw   = c("fit", "test"),
    wired  = list(groups = role("group")),
    aspect = 1.25 ) )
}
