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


#' Why `da_sensitivity()` cannot run a method, from mieco's rules for it:
#' each setting it varies (`pseudocounts`, `zeros`, `scale_sds`) requires
#' one of some tests, and a test none of them allows has nothing to vary.
#' @noRd
da_sensitivity_unavailable <- function (choice) {
  allowed <- unlist(lapply(mieco_entry("da_sensitivity")[['rules']], function (r)
    lapply(r[['requires']], function (q) if (is.list(q) && identical(q[['param']], "test")) q[['is']] )))
  if (length(allowed) == 0 || choice[['id']] %in% allowed) return (NULL)
  sprintf("%s has no pseudocount or scale model, and models the counts, so there is no setting to vary.", choice[['name']] %||% choice[['id']])
}


#' A ranking of the features needs effects with a direction: ANCOM's W and
#' LEfSe's LDA score have none (`signed` in mieco's registry).
#' @noRd
da_unsigned <- function (choice) {
  if (!isFALSE(choice[['signed']])) return (NULL)
  sprintf("%s gives no effect with a direction, so it cannot rank the features from one end to the other.", choice[['name']] %||% choice[['id']])
}


#' @noRd
pages_da <- function () list(

  # One method of `da_test()`, chosen from all of them: the figure is the
  # result's own (volcano, effect sizes, MA, forest, ranks; ANCOM's dot
  # chart, LEfSe's bars), the table a row per feature. `term` is not
  # offered: `groups` names the term of interest.
  `da-test` = page(
    area   = "da",
    label  = "Test",
    title  = "Differential abundance test",
    needs  = page_needs(roles = "group"),
    chain  = list(
      test = step("da_test", title = "Differential abundance", defaults = list(test = "linda"), hide = c("term")) ),
    result = "test",
    wired  = da_wired(),
    prep   = da_prep(),
    aspect = 1.25 ),

  # One method of `da_test()`, run again over the settings that have no
  # right value (pseudocounts, zero replacements, scale uncertainties):
  # which decisions hold in every run. ANCOM-BC2's authors recommend its
  # pseudocount sensitivity analysis, which is the default.
  sensitivity = page(
    area   = "da",
    label  = "Sensitivity",
    needs  = page_needs(roles = "group"),
    chain  = list(
      sensitivity = step("da_sensitivity",
        defaults    = list(test = "ancombc2", pseudocounts = c(0.1, 0.5, 1)),
        hide        = c("term"),
        unavailable = da_sensitivity_unavailable) ),
    result = "sensitivity",
    wired  = da_wired(),
    prep   = da_prep(),
    aspect = 1.25 ),

  # The log ratio of some features to others in each sample, as Qurro
  # draws it: by default, of the features ranked highest over those ranked
  # lowest by a differential abundance method (`log_ratio_features()`),
  # unless the user chooses them. The figure is the ratio by group (nothing
  # is tested: features chosen by how they differ between the groups would
  # differ by construction), and the ranking where they come from.
  `log-ratios` = page(
    area   = "da",
    label  = "Log ratios",
    needs  = page_needs(roles = "group"),
    chain  = list(
      ranking = step("da_test", defaults = list(test = "linda"), hide = c("term"), unavailable = da_unsigned),
      ratio   = step(c("log_ratio", "balance"),
        defaults_from = from_result("ranking", "log_ratio_features", c("numerator", "denominator"))) ),
    result = "ratio",
    draw   = c("ratio", "ranking"),
    wired  = da_wired(),
    prep   = da_prep(),
    aspect = 1.25 ) )
