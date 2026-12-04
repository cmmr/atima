#______________________________________________________________________________
# The pages of the area "Differential abundance" (`R/pages.R` says what a page is).
#
# Pages without a `chain` are listed, disabled, until they are built.
#
# The methods model each sample's sequencing depth themselves (size
# factors, log ratios, offsets), and rarefying would throw away the reads
# they use for it, so the pages use the counts before rarefying. The groups
# to compare, the covariates and the subjects come from the roles: a method
# that compares one grouping takes the groups alone; a method with a model
# takes the covariates too, and the subjects as a random intercept where it
# takes random effects (`finish_design()` in `R/schema-methods.R`).
#______________________________________________________________________________


# What the pages use instead of the shared preparation, and why.
da_prep <- function () prep_instead(
  "Differential abundance models sequencing depth itself, so it uses the counts before rarefying.",
  depth = "as_is" )

# The defaults the pages take from the roles. `random` is no argument of any
# function: it is the subjects, a random intercept in a model built from
# parts for the methods that take one.
da_wired <- function () list(
  groups = role("group"),
  given  = role("covariates", all = TRUE),
  random = role("subject") )


#' @noRd
pages_da <- function () list(

  # One method of `da_test()`, chosen from all of them: the figure is the
  # result's own (volcano, effect sizes, MA, forest, ranks; ANCOM's dot
  # chart, LEfSe's bars), the table a row per feature. `term` is not
  # offered: `groups` names the term of interest.
  `da-test` = page(
    area   = "da",
    label  = "Test",
    needs  = page_needs(roles = "group"),
    chain  = list(
      test = step("da_test", defaults = list(test = "linda"), hide = c("term")) ),
    result = "test",
    wired  = da_wired(),
    prep   = da_prep(),
    aspect = 1.25 ),

  sensitivity = page(area = "da", label = "Sensitivity", fns = c("da_sensitivity")),

  `log-ratios` = page(area = "da", label = "Log ratios", fns = c("log_ratio", "balance")) )
