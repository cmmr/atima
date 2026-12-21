#______________________________________________________________________________
# The pages of the area "Prediction" (`R/pages.R` says what a page is).
#
# Each predicts one column of the metadata (`y`, by default the project's
# sample groups) from the features, and says which features matter.
#______________________________________________________________________________


#' @noRd
pages_prediction <- function () list(

  # A random forest, with cross-validated predictions: the features'
  # importance, and how well it predicts (ROC and precision-recall curves
  # and a confusion matrix for groups, predicted against observed values
  # for a number). The curves' tables are those of a forest of groups.
  `random-forest` = page(
    area   = "prediction",
    label  = "Random forest",
    chain  = list(
      rf = step("random_forest", title = "Random forest", table = c("importance", "performance", "roc", "pr"), labels = list(y = "Outcome")) ),
    result = "rf",
    wired  = list(y = role("group")),
    aspect = 1.25 ),

  # A sparse log-contrast model: the features whose log-ratios predict the
  # outcome (two groups, or a number), and optionally the same from the
  # log-ratios of pairs of features.
  `coda-lasso` = page(
    area   = "prediction",
    label  = "Log-ratio signature",
    chain  = list(
      lasso    = step("coda_lasso", title = "Log-ratio signature", labels = list(y = "Outcome")),
      pairwise = step("coda_lasso_pairwise", optional = TRUE, title = "From pairs of features", labels = list(y = "Outcome")) ),
    result = "lasso",
    draw   = c("lasso", "pairwise"),
    wired  = list(y = role("group")),
    aspect = 1.25 ) )
