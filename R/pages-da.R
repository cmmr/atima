#______________________________________________________________________________
# The pages of the area "Differential abundance" (`R/pages.R` says what a page is).
#
# Pages without a `chain` are listed, disabled, until they are built.
#______________________________________________________________________________


#' @noRd
pages_da <- function () list(

  `da-test` = page(area = "da", label = "Test", fns = c("da_test")),

  sensitivity = page(area = "da", label = "Sensitivity", fns = c("da_sensitivity")),

  `log-ratios` = page(area = "da", label = "Log ratios", fns = c("log_ratio", "balance")) )
