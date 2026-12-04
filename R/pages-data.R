#______________________________________________________________________________
# The pages of the area "Data check" (`R/pages.R` says what a page is).
#
# Pages without a `chain` are listed, disabled, until they are built.
#______________________________________________________________________________


#' @noRd
pages_data <- function () list(

  reads = page(area = "data", label = "Reads and rarefaction", needs = page_needs(data_type = "counts"), fns = c("rarefaction_curve")),

  zeros = page(area = "data", label = "Zeros", fns = c("zero_pattern")),

  contaminants = page(area = "data", label = "Contaminants", fns = c("decontam", "decontam_not")),

  batch = page(area = "data", label = "Batch effects", needs = page_needs(roles = "batch"), fns = c("batch_correct")) )
