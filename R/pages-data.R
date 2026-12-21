#______________________________________________________________________________
# The pages of the area "Data check" (`R/pages.R` says what a page is).
#
# Pages without a `chain` are listed, disabled, until they are built.
#______________________________________________________________________________


#' @noRd
pages_data <- function () list(

  # How many features each sample would show at each depth: the curves of
  # the counts before rarefying, which is what they help to choose.
  reads = page(
    area   = "data",
    label  = "Rarefaction",
    title  = "Reads and rarefaction",
    needs  = page_needs(data_type = "counts"),
    chain  = list(rarefaction = step("rarefaction_curve")),
    result = "rarefaction",
    wired  = list(groups = role("group")),
    prep   = prep_instead("Rarefaction curves are drawn from the counts before rarefying.", depth = "as_is"),
    all_taxa = "Rarefaction curves count the rare taxa, so they use every taxon.",
    # Curves of the features each sample shows: always the features as
    # uploaded, whatever rank the project has.
    rank      = "features",
    rank_why  = "Rarefaction curves count the features as uploaded.",
    aspect = 1.4 ),

  # Which features are zero in which samples, and how many samples share
  # each pattern of zeros. The table is the share of samples in which each
  # feature is zero (mieco's part "features").
  zeros = page(
    area   = "data",
    label  = "Zeros",
    chain  = list(zeros = step("zero_pattern", table = "features")),
    result = "zeros",
    wired  = list(groups = role("group")),
    prep   = prep_instead("Zeros are counted before rarefying, which adds zeros of its own.", depth = "as_is"),
    all_taxa = "Most zeros are the rare taxa's, so they are counted over every taxon.",
    aspect = 1.25 ),

  # Contaminants by decontam's frequency test (with the DNA concentration),
  # prevalence test (with negative controls), or both; and, optionally,
  # the features the controls show are not contaminants. Which samples are
  # controls is the control role, so `neg` is not a control of the page.
  contaminants = page(
    area   = "data",
    label  = "Contaminants",
    needs  = page_needs(any_roles = c("control", "concentration")),
    chain  = list(
      contaminants    = step("decontam", hide = "neg"),
      noncontaminants = step("decontam_not", hide = "neg", optional = TRUE) ),
    result = "contaminants",
    draw   = c("contaminants", "noncontaminants"),
    wired  = list(neg = role("control", made = "flag"), conc = role("concentration"), batch = role("batch")),
    prep   = prep_instead(
      "Contaminants are found with the negative controls, which other pages leave out, in the counts before rarefying.",
      depth = "as_is", controls = "keep" ),
    all_taxa = "Contaminants are often rare, so they are looked for among every taxon.",
    aspect = 1.4 ),

  # Batch effects removed from the prepared table, and how much each
  # feature's values moved. Percentile normalization (`percentile_norm`)
  # takes the cases and controls of a case-control study too: the sample
  # groups from the roles, and the control group, which is asked for (the
  # control role is the negative controls, another thing). It keeps a
  # feature in a batch only where enough of the batch's samples have it,
  # which its own table says, a row for each feature and a column for each
  # batch (`kept`).
  batch = page(
    area   = "data",
    label  = "Batch effects",
    needs  = page_needs(roles = "batch"),
    chain  = list(correction = step("batch_correct", defaults = list(method = "conqur"),
                                    labels = list(control = "Control group"), attrs = c(kept = "features kept in each batch"))),
    result = "correction",
    wired  = list(batch = role("batch"), groups = role("group")),
    aspect = 1.4 ) )
