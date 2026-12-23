#______________________________________________________________________________
# The pages of the area "Longitudinal" (`R/pages.R` says what a page is).
#
# Each needs to know which column holds the subject a sample came from and
# its time point (the roles `subject` and `time`), or, for the response
# curves, the time point and the treatment (`group`). Tensor factorization
# takes both columns from the roles or from its own controls. The dysbiosis score
# needs neither: it compares every sample with the control group of a
# case-control study, over time or not.
#______________________________________________________________________________


#' @noRd
pages_longitudinal <- function () {

# The roles the subjects' series are read from, by mieco's argument names.
series <- list(subjects = role("subject"), states = role("time"), groups = role("group"))

list(

  # One alpha diversity per sample, its means over time with each subject's
  # trajectory (a control chart), and optionally the change within each
  # subject from one time point to the next: of that alpha diversity, or of
  # the whole community (the distance between a subject's two samples).
  volatility = page(
    area   = "longitudinal",
    label  = "Volatility",
    needs  = page_needs(roles = c("subject", "time")),
    chain  = list(
      alpha = step("alpha_div", defaults = list(metric = "shannon"), title = "Alpha diversity"),
      vol   = step("volatility", x = "alpha", hide = "x", title = "Volatility", table = "means"),
      diffs = step("first_differences", x = "alpha", hide = c("x", "norm", "pseudocount"), optional = TRUE,
                   title = "Change in alpha diversity"),
      dist  = step("beta_div", defaults = list(metric = "bray"), hide = c("pairs", "clust"), title = "Distances"),
      dists = step("first_distances", dm = "dist", optional = TRUE, title = "Change in composition") ),
    result = "vol",
    draw   = c("vol", "diffs", "dists"),
    wired  = series,
    aspect = 1.4 ),

  # Which features change most over time within subjects: a random forest
  # predicts the time point from the features, and the most important ones
  # are drawn over time.
  `feature-volatility` = page(
    area   = "longitudinal",
    label  = "Feature volatility",
    needs  = page_needs(roles = c("subject", "time")),
    chain  = list(
      fv = step("feature_volatility", title = "Feature volatility", table = "features") ),
    result = "fv",
    wired  = series,
    aspect = 1.4 ),

  # How each treatment's community departs from the control's over time.
  `response-curves` = page(
    area   = "longitudinal",
    label  = "Response curves",
    needs  = page_needs(roles = c("time", "group")),
    chain  = list(
      prc = step("principal_response_curves", title = "Principal response curves", table = c("coefficients", "test")) ),
    result = "prc",
    wired  = list(treatment = role("group"), time = role("time")),
    aspect = 1.4 ),

  # The subjects themselves as points: compositional tensor factorization
  # (CTF, Martino et al. 2021), which takes the samples as a block of
  # subjects by taxa by states and tells the differences between the
  # subjects from the changes over the states. A state is a time point, or
  # another condition each subject was sampled in (a visit, a body site), so
  # the page needs no role: the controls ask for both columns. Its results'
  # rows are subjects, so what is fitted to an ordination of samples
  # (contours) is not offered. The test is of the distances between the
  # samples' trajectories (its `dm`), of a variable of the subjects, and
  # always exchanges whole subjects (`plots`, the subjects the model was made
  # of): shuffling the samples, as if each were a subject of its own, finds
  # differences that are not there (9 times in 10 in a simulation of mieco's).
  # So neither the subjects nor another way to permute is a choice, and a
  # variable that changes within them is a need, which mieco finds.
  `tensor-factorization` = page(
    area   = "longitudinal",
    label  = "Subjects over time",
    title  = "Compositional tensor factorization (CTF)",
    chain  = list(
      tensor = step("ctf", title = "Tensor factorization",
                    labels = list(subjects = "Subjects", states = "Time or state", n_axes = "Components"),
                    tips   = list(
                      subjects              = "Which subject each sample came from. The points of the scatter plot are the subjects.",
                      states                = "The time point, visit or body site of each sample: another column than the subjects. Numbers are put in order, categories in the project's order.",
                      n_axes                = "How many components the model has, 1 to 10.",
                      max_iters             = "The most times the whole model is refined.",
                      max_power_iters       = "The most times each random start is refined.",
                      n_starts              = "How many random starts each component is looked for from.",
                      tol                   = "The model is settled when its relative error is below this.",
                      min_sample_count      = "Leave out samples whose total is not above this.",
                      min_feature_count     = "Leave out features whose total is not above this.",
                      min_feature_frequency = "Leave out features found in no more than this percentage of the samples."),
                    table  = c("scores", "axes", "loadings", "state_loadings", "trajectories", "feature_trajectories")),
      test   = step("permanova", dm = "tensor", input_attrs = c(dm = "dm"), title = "Group test (PERMANOVA)", optional = TRUE,
                    fixed  = list(plots = same_as("tensor", "subjects")), hide = c("formula", "by", "strata"),
                    table  = c("test", "pairwise"), labels = list(plots = "Subjects"),
                    tips   = list(
                      groups       = "What to compare the subjects by. It must be the same in all of a subject's samples, as their treatment is.",
                      permutations = "How many times whole subjects, each with all of its samples, change places at random.")) ),
    result = "tensor",
    draw   = c("tensor", "test"),
    wired  = series,
    plot_defaults = list(`tensor/curve` = list(axes = 1L)),
    aspect = 1.25 ),

  # How far each sample's community is from those of the control group
  # (Lloyd-Price et al.'s dysbiosis score: the median distance to the
  # controls, leaving out the controls of the sample's own subject), and
  # which samples are further than most controls are (dysbiotic). The
  # scores are a value per sample, as alpha diversity is, so they can be
  # tested between groups, or over time with the subjects as a random
  # effect, by the tests of alpha diversity.
  dysbiosis = page(
    area   = "longitudinal",
    label  = "Dysbiosis score",
    chain  = list(
      dist  = step("beta_div", defaults = list(metric = "bray"), hide = c("pairs", "clust"), title = "Distances"),
      score = step("dysbiosis_score", dm = "dist", title = "Dysbiosis score", labels = list(control = "Control group")),
      # (Split, the scores are those of each level, by its own controls, and
      # so are their tests.)
      test  = step("alpha_test", x = "score", optional = TRUE, title = "Test", defaults = list(test = "alpha_kruskal"),
                   table_by = clme_tables, split_value = list(x = "dysbiosis_score")) ),
    result = "score",
    draw   = c("score", "test"),
    wired  = list(groups = role("group"), subjects = role("subject"), random = role("subject")),
    aspect = 1.25 ) )
}
