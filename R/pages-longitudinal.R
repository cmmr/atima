#______________________________________________________________________________
# The pages of the area "Longitudinal" (`R/pages.R` says what a page is).
#
# Each needs to know which column holds the subject a sample came from and
# its time point (the roles `subject` and `time`), or, for the response
# curves, the time point and the treatment (`group`). The dysbiosis score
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
      test  = step("alpha_test", x = "score", optional = TRUE, title = "Test", defaults = list(test = "alpha_kruskal")) ),
    result = "score",
    draw   = c("score", "test"),
    wired  = list(groups = role("group"), subjects = role("subject"), random = role("subject")),
    aspect = 1.25 ) )
}
