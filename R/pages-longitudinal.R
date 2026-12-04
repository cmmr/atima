#______________________________________________________________________________
# The pages of the area "Longitudinal" (`R/pages.R` says what a page is).
#
# Pages without a `chain` are listed, disabled, until they are built.
#______________________________________________________________________________


#' @noRd
pages_longitudinal <- function () list(

  volatility = page(area = "longitudinal", label = "Volatility", needs = page_needs(roles = c("subject", "time")), fns = c("volatility", "first_differences", "first_distances")),

  `feature-volatility` = page(area = "longitudinal", label = "Feature volatility", needs = page_needs(roles = c("subject", "time")), fns = c("feature_volatility")),

  `response-curves` = page(area = "longitudinal", label = "Response curves", needs = page_needs(roles = c("time", "group")), fns = c("principal_response_curves")) )
