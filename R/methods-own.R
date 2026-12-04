#______________________________________________________________________________
# atima's own sentences for the mieco functions that `methods_text()` can
# only name (in a worker).
#
# mieco names and cites the methods of its registries (`list_methods()`),
# and a few functions it words itself; any other function it describes as
# 'The step "<help page title>" was run (<call>)', without references. For
# the functions the pages call, atima writes the sentence it can from the
# arguments the step was given (`own_methods`), with the references from
# the function's help page that describe the method itself (mieco's keys,
# `list_references()`). The call and the number of permutations stay as
# mieco wrote them.
#
# Each entry is a function of `a`, which gives an argument's value (the one
# given, else the function's default), and of `x`, the result; it returns
# `list(lead, keys)`: the sentence before its parenthesis, and the keys.
#______________________________________________________________________________


own_methods <- list(

  # Data check
  rarefaction_curve = function (a, x) own(
    sprintf("Rarefaction curves (%s) were computed for each sample, from subsamples at %s depths up to its number of reads",
            method_name("alpha_div", a("metric")), a("n_depths")),
    c("hurlbert1971", "heck1975") ),
  zero_pattern = function (a, x) own(
    "The zeros of the table were counted by sample and by feature, and samples and features were clustered by their patterns of zeros"),
  decontam = function (a, x) {
    how <- a("method")
    if (identical(how, "auto"))
      how <- if (!is.null(a("conc")) && !is.null(a("neg"))) "combined" else if (!is.null(a("conc"))) "frequency" else "prevalence"
    by <- c(
      if (!is.null(a("conc"))) sprintf("each feature's frequency against the DNA concentration (%s)", a("conc")),
      if (!is.null(a("neg")))  "its prevalence in the control samples against the other samples" )
    own(sprintf("Contaminant features were identified by the %s method of decontam, from %s%s, a feature with a score below %s being called a contaminant",
                how, words_and(by), if (!is.null(a("batch"))) sprintf(", scored within each level of %s", a("batch")) else "", a("threshold")),
        "davis2018")
  },
  decontam_not = function (a, x) own(
    sprintf("Features that are not contaminants were identified by decontam's test for low-biomass samples (isNotContaminant), against the control samples, with a threshold of %s", a("threshold")),
    "davis2018"),

  # Composition
  core_features = function (a, x) own(
    sprintf("Core features were those %s in at least %s of the samples%s",
            detected(a("detection")), percent(a("prevalence")), of_groups(a("groups"), "of each group of")),
    "shade2012"),
  shared_features = function (a, x) own(
    sprintf("The features %s in %s were compared between the groups of %s",
            detected(a("detection")),
            if (a("prevalence") > 0) sprintf("at least %s of the samples of a group", percent(a("prevalence"))) else "any sample of a group",
            a("groups")),
    "shade2012"),
  enterotype = function (a, x) own(
    sprintf("Samples were clustered into community types (enterotypes) by partitioning around medoids of the dissimilarities, the number of types (%s) chosen by the Calinski-Harabasz index",
            span_of(a("n_types"))),
    c("arumugam2011", "calinski1974") ),
  dmm = function (a, x) own(
    sprintf("Samples were clustered into community types by Dirichlet-multinomial mixtures, the number of components (%s) chosen by %s",
            span_of(a("n_types")), switch(a("criterion"), laplace = "the Laplace approximation of the model evidence", aic = "AIC", bic = "BIC", a("criterion"))),
    "holmes2012"),
  valencia = function (a, x) own(
    "Samples were assigned to vaginal community state types by their similarity to the reference centroids of VALENCIA",
    "france2020"),

  # Alpha diversity
  hill_extrapolation = function (a, x) own(
    sprintf("Hill numbers of order q = %s were interpolated and extrapolated by %s%s, with %s confidence intervals from %s bootstrap replicates",
            words_and(a("q")), if (isTRUE(a("incidence"))) "number of samples" else "sample size",
            of_groups(a("groups"), "for each group of"), percent(a("conf_level")), a("n_bootstraps")),
    c("chao2014b", "hsieh2016") ),
  hill_standardize = function (a, x) own(
    sprintf("Hill numbers of order q = %s were compared at a common %s%s, with %s confidence intervals from %s bootstrap replicates",
            words_and(a("q")), if (!is.null(a("depth"))) sprintf("sample size of %s", a("depth")) else "sample coverage",
            of_groups(a("groups"), "for each group of"), percent(a("conf_level")), a("n_bootstraps")),
    c("chao2012", "chao2014b") ),
  species_accumulation = function (a, x) own(
    sprintf("Species accumulation curves were computed by the %s method%s", a("method"), of_groups(a("groups"), "for each group of")),
    c("gotelli2001b", "colwell2004") ),
  species_pool = function (a, x) own(
    sprintf("The number of features in the species pool was estimated from their incidence across samples (Chao, first- and second-order jackknife and bootstrap estimators)%s",
            of_groups(a("groups"), "for each group of")),
    c("chao1987", "burnham1978", "smith1984") ),

  # Beta diversity
  envfit = function (a, x) own(
    "The metadata variables were fitted onto the ordination, numeric variables as vectors and categorical ones as centroids, and tested by permutation",
    "dargie1984"),
  forward_select = function (a, x) own(
    sprintf("Explanatory variables were chosen by forward selection in distance-based redundancy analysis, with the double stopping criterion (alpha = %s)", a("alpha")),
    "blanchet2008"),
  bioenv = function (a, x) own(
    sprintf("The subset of the variables whose %s distances between samples correlate best (%s) with the dissimilarities was found by BIOENV",
            title_case(a("metric")), title_case(a("method"))),
    "clarke1993b"),
  beta_partition = function (a, x) own(
    sprintf("Beta diversity was partitioned into its turnover and nestedness components, in the %s family of indices",
            switch(a("index"), sorensen = "S\u00f8rensen", jaccard = "Jaccard", a("index"))),
    "baselga2010"),
  simper = function (a, x) own(
    sprintf("The contribution of each feature to the Bray-Curtis dissimilarity between the groups of %s was found by similarity percentages (SIMPER), with p-values from permutations adjusted by %s",
            a("groups"), p_adjust_name(a("p_adjust"))),
    "clarke1993a"),
  mantel_regression = function (a, x) own(
    "The dissimilarities were related to the distances in the variables by multiple regression on distance matrices",
    c("legendre1994", "lichstein2007") ),

  # Differential abundance
  da_sensitivity = function (a, x) own(
    sprintf("The sensitivity of the differential abundance results to %s was found by rerunning the test with each value",
            words_and(c(
              if (!is.null(a("pseudocounts"))) sprintf("the pseudocount (%s)", words_and(if (isTRUE(a("pseudocounts"))) c(0.1, 0.5, 1) else a("pseudocounts"))),
              if (!is.null(a("zeros")))        "the replacement of zeros",
              if (!is.null(a("scale_sds")))    "the assumed variation in total microbial load" ) %||% "its settings")),
    c("lin2024", "nixon2025") ),
  log_ratio = function (a, x) own(
    sprintf("For each sample, the log ratio of the summed abundances of %s (the numerator) over those of %s (the denominator) was computed",
            n_features(a("numerator")), n_features(a("denominator"))),
    "morton2019"),
  balance = function (a, x) own(
    sprintf("For each sample, the isometric log-ratio balance of %s against %s was computed",
            n_features(a("numerator")), n_features(a("denominator"))),
    "egozcue2005"),

  # Longitudinal
  volatility = function (a, x) own(
    sprintf("The values of each subject (%s) were followed over %s%s, with %s bootstrap confidence intervals of the means (%s replicates)",
            a("subjects"), a("states"), of_groups(a("groups"), "for each group of"), percent(a("conf_level")), a("n_bootstraps")),
    "bokulich2018a"),
  first_differences = function (a, x) own(
    sprintf("First differences, the change of each subject's (%s) values between successive times (%s), were computed", a("subjects"), a("states")),
    "bokulich2018a"),
  first_distances = function (a, x) own(
    sprintf("First distances, the dissimilarities between successive samples of each subject (%s) over %s, were computed", a("subjects"), a("states")),
    "bokulich2018a"),
  feature_volatility = function (a, x) own(
    sprintf("The features that best predict time (%s) were found by a random forest regression of %s trees, and the abundance of the %s most important was followed over time in each subject (%s)%s",
            a("states"), a("n_trees"), a("n_features"), a("subjects"), of_groups(a("groups"), ", for each group of")),
    c("bokulich2018a", "breiman2001") ),
  principal_response_curves = function (a, x) own(
    sprintf("The response of the community over %s to %s, against its %s, was described by principal response curves and tested by permutation",
            a("time"), a("treatment"), if (!is.null(a("control"))) sprintf("level '%s'", a("control")) else "first level"),
    "brink1999"),

  # Associations
  assoc_network = function (a, x) own(
    sprintf("A network of the features was built from their associations%s, its clusters found by %s and its hubs by %s centrality",
            if (!is.null(a("threshold"))) sprintf(" of at least %s in absolute value", a("threshold"))
            else if (!is.null(a("alpha"))) sprintf(" significant at %s after adjustment by %s", a("alpha"), p_adjust_name(a("p_adjust"))) else "",
            switch(a("clusters"), greedy = "greedy modularity optimization", a("clusters")), a("hubs")),
    "clauset2004"),
  assoc_pairs = function (a, x) own(
    sprintf("The pairs of features with the strongest associations%s were listed",
            if (!is.null(a("threshold"))) sprintf(" (at least %s in absolute value)", a("threshold")) else "")),
  assoc_network_robustness = function (a, x) own(
    sprintf("The robustness of the network was measured as the loss of its natural connectivity as nodes were removed (%s removal, %s draws)", a("removal"), a("n_draws")),
    c("montesinosnavarro2017", "yuan2021") ),
  assoc_network_vulnerability = function (a, x) own(
    "The vulnerability of the network was measured as the largest loss of its global efficiency when one node is removed",
    c("latora2001", "yuan2021") ),
  assoc_cohesion = function (a, x) own(
    sprintf("The positive and negative cohesion of each sample was computed against a null model (%s, %s draws)", a("null_model"), a("n_draws")),
    "herren2017"),

  # Prediction
  random_forest = function (a, x) own(
    sprintf("A random forest of %s trees was trained to predict %s from the features' relative abundances, its performance estimated by %s-fold cross-validation and the importance of the features by %s",
            a("n_trees"), a("y"), a("n_folds"), switch(a("importance"), impurity = "the mean decrease in impurity", permutation = "permutation", a("importance"))),
    "breiman2001"),
  coda_lasso = function (a, x) own(
    sprintf("A penalized log-contrast regression of %s on the features (the compositional lasso) was fitted, its penalty chosen by %s-fold cross-validation", a("y"), a("n_folds")),
    c("lin2014", "altenbuchinger2017") ),
  coda_lasso_pairwise = function (a, x) own(
    sprintf("A penalized regression of %s on the log ratios of all pairs of features (coda4microbiome) was fitted, its penalty chosen by %s-fold cross-validation", a("y"), a("n_folds")),
    "calle2023"),

  # Ecology
  neutral_model = function (a, x) own(
    sprintf("Sloan's neutral community model was fitted to the frequency and mean relative abundance of the features%s, with %s confidence intervals",
            of_groups(a("groups"), "in each group of"), percent(a("conf_level"))),
    c("sloan2006", "burns2016") ),
  assembly_processes = function (a, x) own(
    sprintf("The processes that assembled the communities were inferred for each pair of samples from the beta nearest taxon index (|betaNTI| > %s) and the Raup-Crick index of Bray-Curtis dissimilarities (|RCbray| > %s), with %s randomizations",
            a("nti_threshold"), a("rc_threshold"), a("n_draws")),
    c("stegen2013", "stegen2015") ),
  mpd_ses = function (a, x) own(
    sprintf("The net relatedness index (the standardized effect size of the %smean pairwise phylogenetic distance) of each sample was computed against a null model (%s, %s randomizations)",
            if (isTRUE(a("weighted"))) "abundance-weighted " else "", a("null_model"), a("n_draws")),
    c("webb2002", "kembel2009") ),
  mntd_ses = function (a, x) own(
    sprintf("The nearest taxon index (the standardized effect size of the %smean nearest taxon distance) of each sample was computed against a null model (%s, %s randomizations)",
            if (isTRUE(a("weighted"))) "abundance-weighted " else "", a("null_model"), a("n_draws")),
    c("webb2002", "kembel2009") ),
  niche_breadth = function (a, x) own(
    sprintf("The niche breadth of each feature across %s was measured by %s", if (!is.null(a("groups"))) sprintf("the groups of %s", a("groups")) else "samples",
            if (startsWith(a("index"), "levins")) "Levins' index" else sprintf("the %s index", a("index"))),
    "levins1968"),
  niche_breadth_test = function (a, x) own(
    sprintf("Features were called generalists or specialists by comparing their niche breadth with a null model (%s, %s draws)", a("null_model"), a("n_draws")),
    c("levins1968", "logares2013") ),
  nodf = function (a, x) own(
    "Nestedness was measured by NODF and its weighted form, WNODF",
    c("almeidaneto2008", "almeidaneto2011") ),
  nodf_test = function (a, x) own(
    sprintf("The %snestedness was compared with that of %s null matrices (%s model)", if (isTRUE(a("weighted"))) "weighted " else "", a("n_draws"), a("null_model")),
    c("ulrich2007", "strona2014") ),
  mantel_correlogram = function (a, x) own(
    sprintf("A Mantel correlogram related the dissimilarities to classes of distance in %s, with p-values adjusted by %s", words_and(a("y")), p_adjust_name(a("p_adjust"))),
    c("oden1986", "legendre2012") ),
  moran_i = function (a, x) own(
    sprintf("Spatial autocorrelation was tested by Moran's I%s", if (identical(a("alternative"), "greater")) "" else sprintf(" (%s alternative)", a("alternative"))),
    c("moran1950", "cliff1981") ),
  dbmem = function (a, x) own(
    "Spatial eigenvectors of the sampling design were computed as distance-based Moran's eigenvector maps",
    c("borcard2002", "dray2006") ),
  sourcetracker = function (a, x) {
    sink <- a("sink_depth") %||% a("depth")   # by default the sources' depth
    own(sprintf("The share of each sink sample's community that came from each source environment was estimated by SourceTracker, with %s and %s",
                depth_words("the pooled sources", a("depth")), depth_words("the sinks", sink)),
        "knights2011")
  },

  # Planning
  alpha_power = function (a, x) own(
    sprintf("The power of a test of alpha diversity%s to tell the groups of %s apart at each number of samples was estimated from the effect size these data show",
            if (!is.null(a("test"))) sprintf(" (%s)", method_name("alpha_test", a("test"))) else "", a("groups")),
    "cohen1988"),
  permanova_power = function (a, x) own(
    sprintf("The power of PERMANOVA to tell the groups of %s apart at each number of samples was estimated by subsampling these data (%s draws)", a("groups"), a("n_draws")),
    "kelly2015"),
  composition_power = function (a, x) own(
    sprintf("The power to detect a difference between the mean compositions of the groups%s at each number of samples was estimated under a Dirichlet-multinomial model (%s draws)",
            of_groups(a("groups"), " of"), a("n_draws")),
    "larosa2012") )


#' An entry of `own_methods`: the lead, and the keys that exist.
#' @noRd
own <- function (lead, keys = character(0)) {
  list(lead = lead, keys = intersect(keys, names_of_references()))
}


#' Every key `list_references()` knows.
#' @noRd
names_of_references <- function () {
  schema_once("reference_keys", mieco::list_references()[['key']])
}


#' atima's sentence for one step of a history, or `NULL` when it has none.
#' @param entry  The history entry: `list(fn, args)`.
#' @return `list(lead, keys)`.
#' @noRd
own_sentence <- function (entry, x = NULL) {
  fn <- entry[['fn']]
  f  <- own_methods[[fn]]
  if (is.null(f)) return (NULL)
  args <- entry[['args']] %||% list()
  a    <- function (name) {
    if (name %in% names(args)) return (args[[name]])
    fn_default(fn, name)
  }
  out <- tryCatch(f(a, x), error = function (e) NULL)
  if (!is_scalar_character(out[['lead']]) || !nzchar(out[['lead']])) return (NULL)
  out
}


#' A function's default for an argument, when it is a value: the first of
#' a vector of choices; `NULL` when it is missing or an expression.
#' @noRd
fn_default <- function (fn, name) {
  f <- formals(getExportedValue("mieco", fn))
  if (!name %in% names(f)) return (NULL)
  v <- f[[name]]
  if (is.symbol(v)) return (NULL)
  v <- tryCatch(eval(v, baseenv()), error = function (e) NULL)
  if (is.character(v) && length(v) > 1) v <- v[[1]]
  v
}


# Words -----------------------------------------------------------------------

#' The name of a method of a wrapper's registry, else its id.
#' @noRd
method_name <- function (wrapper, id) {
  if (is.null(id)) return ("")
  df <- tryCatch(mieco::list_methods(wrapper), error = function (e) NULL)
  hit <- if (!is.null(df)) df[['name']][match(id, df[['id']])] else NA
  if (is.na(hit)) id else hit
}

#' "a", "a and b", "a, b and c".
#' @noRd
words_and <- function (x) {
  x <- as.character(x)
  if (length(x) <= 1) return (paste(x, collapse = ""))
  paste(paste(utils::head(x, -1), collapse = ", "), "and", utils::tail(x, 1))
}

#' A proportion as a percentage: 0.5 is "50%".
#' @noRd
percent <- function (p) paste0(format(signif(100 * as.numeric(p), 3), trim = TRUE), "%")

#' How a feature counts as present, by a relative abundance (in percent).
#' @noRd
detected <- function (detection) {
  if (is.null(detection) || all(detection == 0)) "present"
  else sprintf("above %s%% relative abundance", format(detection, trim = TRUE))
}

#' " of each group of Body Site", or nothing without groups.
#' @noRd
of_groups <- function (groups, words) {
  if (is.null(groups) || length(groups) == 0) return ("")
  paste0(if (!startsWith(words, ",")) " ", words, " ", words_and(groups))
}

#' "2 to 10" for a range of whole numbers.
#' @noRd
span_of <- function (n) {
  n <- as.integer(n)
  if (length(n) <= 1) return (as.character(n))
  if (identical(n, seq(min(n), max(n)))) sprintf("%i to %i", min(n), max(n)) else words_and(n)
}

#' "5 features", or the feature's name.
#' @noRd
n_features <- function (x) {
  if (length(x) == 1) sprintf("'%s'", x) else sprintf("%i features", length(x))
}

#' "the sinks rarefied to 1,000 reads", or "not rarefied".
#' @noRd
depth_words <- function (what, d) {
  if (is.null(d)) paste(what, "not rarefied") else sprintf("%s rarefied to %s reads", what, format(as.integer(d), big.mark = ","))
}

#' "Spearman".
#' @noRd
title_case <- function (x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))

#' A p-value adjustment's name.
#' @noRd
p_adjust_name <- function (x) {
  switch(as.character(x %||% "none"),
    BH = , fdr = "the method of Benjamini and Hochberg", BY = "the method of Benjamini and Yekutieli",
    holm = "Holm's method", hochberg = "Hochberg's method", hommel = "Hommel's method",
    bonferroni = "Bonferroni's method", none = "no method", x)
}
