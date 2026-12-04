#______________________________________________________________________________
# The pages of the area "Planning" (`R/pages.R` says what a page is).
#
# Pages without a `chain` are listed, disabled, until they are built.
#______________________________________________________________________________


#' @noRd
pages_planning <- function () list(

  power = page(area = "planning", label = "Power", fns = c("alpha_power", "permanova_power", "composition_power")) )
