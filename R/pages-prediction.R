#______________________________________________________________________________
# The pages of the area "Prediction" (`R/pages.R` says what a page is).
#
# Pages without a `chain` are listed, disabled, until they are built.
#______________________________________________________________________________


#' @noRd
pages_prediction <- function () list(

  `random-forest` = page(area = "prediction", label = "Random forest", fns = c("random_forest")),

  `coda-lasso` = page(area = "prediction", label = "Log-ratio signature", fns = c("coda_lasso", "coda_lasso_pairwise")) )
