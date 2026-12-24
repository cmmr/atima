#______________________________________________________________________________
# How the analysis pages present mieco's controls.
#
# mieco says what each argument is and what it accepts (`mieco_schema()`,
# checked by `mieco_check()`). How a control looks on a page is atima's
# business, and is decided here:
#
#  * its label (`control_label()`), short, from the tables below or from
#    the argument's name;
#  * whether it is on show or folded under "More options" (`tier`), and
#    its place in the list (`order`);
#  * its tooltip (`tip`), the first sentence of mieco's description,
#    without what only an R caller needs to know;
#  * the short name of each of its choices (`short`, `choice_short()`):
#    "PCoA" on the control, "Principal Coordinates Analysis" and what it is
#    for in the open drop-down; and what a choice of plain words is called
#    where mieco's word is not plain enough (`word_labels`);
#  * the few arguments no page offers, because they mean nothing in a web
#    page (`control_hidden`).
#
# Nothing here changes what is valid or what is sent. An argument these
# tables do not name still appears: labelled from its name, with mieco's
# first sentence as its tooltip, under "More options" unless it picks
# metadata columns or features. So a new argument of mieco's shows up
# without a change here, and this file only places it better.
#______________________________________________________________________________


# What a control is called, where the argument's name is not plain enough.
# Any other argument is called by its name, with spaces for underscores,
# and "n_trees" reads "Trees". A function's own labels
# (`control_fn_labels`) and a page's (`step(labels = )`) come first.
param_labels <- c(
  metric      = "Metric",
  method      = "Method",
  test        = "Test",
  taxonomy    = "Test every clade",
  norm        = "Transform",
  groups      = "Groups",
  given       = "Adjust for",
  formula     = "Model",
  strata      = "Block by",
  n_axes      = "Axes",
  axes        = "Axes shown",
  p_adjust    = "P adjust",
  conf_level  = "Confidence",
  alpha       = "Significance",
  pch         = "Symbols",
  col         = "Colors",
  x_max       = "X axis up to",
  x_scale     = "X axis scale",
  p_max       = "Brackets for p up to",
  col_scale   = "Color scale",
  y           = "Outcome",
  q           = "Order (q)",
  tol         = "Tolerance",
  max_iters   = "Max iterations",
  n_iters     = "Iterations",
  na.rm       = "Drop missing",
  conc        = "DNA concentration",
  cell_values = "Values in cells",
  bias_corrected   = "Bias-corrected",
  n_feature_groups = "Groups colored",
  n_depths    = "No. of depths",
  folds       = "Fold column",
  lfc_threshold = "LFC threshold",
  nti_threshold = "NTI threshold",
  rc_threshold  = "RC threshold",
  p_max       = "Max p-value",
  ci          = "Band (SD)",
  loo         = "Leave one out",
  horiz       = "Horizontal",
  rfe         = "Feature elimination",
  rfe_step    = "RFE step",
  rfe_folds   = "RFE folds",
  mn_ratio    = "MN ratio",
  fp_ratio    = "FP ratio",
  n_pcoa_axes   = "PCoA axes",
  max_pcoa_axes = "Max PCoA axes",
  mems        = "MEMs",
  wbinary     = "Binary weights",
  fit_type    = "Fit type",
  cooks       = "Cook's cutoff",
  t           = "Diffusion time",
  phi_formula = "Variability model",
  lrt         = "Likelihood ratio tests",
  variability = "Test variability",
  gini_tolerance = "Gini tolerance",
  level_order  = "Level order",
  split        = "Split by",
  split_adjust = "P-values adjusted",
  panels       = "Levels shown",
  max_panels   = "Most panels",
  environments = "Pool each source",
  max_power_iters = "Power iterations",
  min_sample_count      = "Min sample count",
  min_feature_count     = "Min feature count",
  min_feature_frequency = "Min feature freq.",
  negative_sample_rate  = "Negative samples",
  var_equal    = "Equal variances",
  n_x         = "Features shown",
  n_y         = "Variables shown",
  constraint_param = "Median smoothing",
  max_abs_coef     = "Max coefficient" )


# Labels of one function's arguments, where the argument's usual name
# means something else there.
control_fn_labels <- list(
  beta_div              = list(alpha = "GUniFrac alpha", power = "Minkowski power"),
  mantel_correlogram    = list(y = "Variables"),
  diffusion_map         = list(alpha = "Alpha"),
  log_ratio_features    = list(n = "Features from each end"),
  hill_extrapolation    = list(q = "Orders (q)"),
  plot_scatter          = list(target = "Arrows"),
  plot_curve            = list(axes = "Component"),
  plot_venn             = list(layout = "Region sizes", shape = "Shapes", loss = "Fit by"),
  rarefaction_curve     = list(q = "Order (q)") )


#' A control's label: the function's own, else the general one (`norm` is
#' "Transform", or "Normalization" beside a `transform`), else its
#' name ("n_trees" -> "Trees", "max_depth" -> "Max depth").
#' @param fn  The mieco function (or plot function) whose argument it is.
#' @noRd
param_label <- function (name, fn = NULL) {
  own <- if (!is.null(fn)) control_fn_labels[[fn]][[name]]
  if (!is.null(own)) return (own)
  # A function with a transform of its own as well (`maaslin2()`) has
  # its `norm` called what it is there.
  if (identical(name, "norm") && is_scalar_character(fn) && fn %in% getNamespaceExports("mieco") &&
      "transform" %in% names(formals(getExportedValue("mieco", fn))))
    return ("Normalization")
  if (name %in% names(param_labels)) return (param_labels[[name]])
  label <- sub("^n_", "", name)
  label <- gsub("[_.]", " ", label)
  paste0(toupper(substr(label, 1, 1)), substring(label, 2))
}


#______________________________________________________________________________
# On show or under "More options"

# The arguments that are on show wherever they appear, in this order: what
# the analysis is of (the variables), then what shapes the figure most.
# Before them comes the step's selector; after them, under "More options",
# everything else in mieco's order.
control_main <- c(
  "y", "groups", "gradient", "treatment", "time", "control", "subjects", "states", "batch", "conc",
  "given", "taxonomy", "sets", "parts", "numerator", "denominator", "feature_groups", "annotations",
  "method", "metric", "index", "incidence", "detection", "prevalence", "coverage",
  "threshold", "sign", "removal", "effect_size", "sizes", "power",
  "covariate", "parameter", "feature", "group", "which", "importance", "pairs", "by",
  "n_types", "q", "depth", "n_features", "ellipses", "use_colors", "use_symbols", "arrows_rank", "contours", "letters", "panels", "layout", "mems", "x_scale" )

# The arguments that pick metadata columns or features but are seldom
# changed: under "More options" although of a type that is on show.
control_more <- c("strata", "folds", "plots", "links")

# The types of argument that pick metadata columns or features: on show,
# unless `control_more` names them.
control_data_types <- c("samples", "columns", "features", "column_sets", "levels", "rank")

# Arguments no page offers: they mean nothing in a web page (`add` draws
# over a plot that is not there; `keep_forest` keeps a fitted object for
# R). Each keeps mieco's default.
# (`split` and `split_adjust` are the page's, `R/split.R`.)
control_hidden <- c("add", "keep_forest", "split", "split_adjust")

# Arguments whose value can turn a result of seconds into one of minutes or
# more, by function: what the control says while its value is above its
# default (`slow`, as a step's: `step(slow)`), also in the figure's box
# while the result is calculated.
control_fn_slow <- list(
  corncob = list(n_draws = paste(
    "Bootstrap draws are slow: each fits every feature's models again. 200 draws take about 10 seconds for 50 samples and",
    "200 genera, and a large table can take hours. Leave it at 0, or keep fewer taxa (the Preparation's filter), to be",
    "quicker.")),
  rademu = list(score_tests = paste(
    "Score tests are slow: each fits the whole model again, for every feature. Two groups take about 8 seconds with 300 features,",
    "30 with a numeric covariate and 200 samples too, and minutes with 1,000 features; a sensitivity analysis takes that for each",
    "of its runs. Keep fewer taxa (the Preparation's filter) to be quicker, or turn them off: the estimates alone are quick.")) )

# What a control says under itself, always: what a user must know before
# choosing, which a tooltip would hide.
control_fn_hints <- list(
  alpha_clme = list(statistic = paste(
    "Keep 'williams'. The likelihood ratio type ('lrt'), CLME's own default, finds trends that are not there in small",
    "samples: 19% of the time at 24 samples, where 5% is meant. It is here to reproduce a CLME analysis.")),
  rademu = list(score_tests = paste(
    "Only the groups are tested: the covariates are adjusted for. Turned off, the p-values are of Wald tests, which find too many",
    "differences in small samples (19% of the time with 10 samples and 12% with 20, where 5% is meant).")) )

# A method's own arguments that are on show, in this order, where the
# others are under "More options": what the method asks.
control_fn_main <- list(
  ctf        = "n_axes",
  plot_curve = "axes",
  plot_venn  = c("layout", "shape"),
  feast      = "environments",
  alpha_clme = c("patterns", "nodes", "statistic"),
  rademu     = c("subjects", "score_tests") )

# What a control says in place of mieco's words for an R caller: its tooltip
# (`desc`), what leaving it empty is called (`null`), and what its choices are
# (`word_labels`, by choice; the value sent is mieco's).
control_fn_words <- list(
  plot_upset = list(weighted = list(desc = "Bars of the features' share of the abundance, in place of their number.")),
  plot_venn  = list(
    weighted = list(desc = "The percentages, and areas in proportion, follow the features' share of the abundance, in place of their number."),
    layout = list(
      desc        = "Whether every region is drawn about the same size, or with an area in proportion to its value, as nearly as the shapes can.",
      word_labels = list(fixed = "equal", proportional = "in proportion") ),
    shape  = list(
      desc        = "Circles are easier to compare by eye; ellipses come closer to the values, often exactly for three sets.",
      word_labels = list(circle = "circles", ellipse = "ellipses") ),
    loss   = list(
      desc        = "Which differences between the areas and the values the fit keeps as small as it can. Squared ones are decided by the largest regions; logarithms count the small ones for more.",
      word_labels = list(
        sum_squared               = "squared differences",
        sum_absolute              = "absolute differences",
        sum_squared_region_error  = "squared differences of shares",
        sum_absolute_region_error = "absolute differences of shares",
        stress                    = "stress",
        log_sum_absolute          = "differences of logarithms" ))),
  plot_scatter = list(target = list(desc = "Draw an arrow from each sample to its place in the other ordination.")),
  alpha_clme = list(nodes = list(
    null = "Automatic",
    desc = "The level where an umbrella peaks, a valley is lowest or a tree starts; with none, every inner level is tried, and a tree starts at the first.")),
  rademu = list(
    subjects         = list(desc = "The subject each sample came from, so that the tests allow for samples of one subject being alike."),
    score_tests      = list(desc = "Test each feature's difference with a robust score test."),
    penalize         = list(desc = "Keep the estimate of a feature that is absent from a group finite (Firth's bias reduction)."),
    constraint_param = list(desc = "How the typical feature is worked out from all the features' differences, from their median (near 0) to their mean (1000).")) )

# One function's arguments that no page offers: the number of decimal
# places of an alpha diversity value is for printing in R; and what only the
# UpSet plot of the same result draws, which mieco lists for its Venn
# diagram too.
control_fn_hidden <- list(
  plot_venn         = c("n_intersections", "order_by"),
  alpha_div         = "digits",
  rarefaction_curve = "digits" )


#' Where each control goes: `tier` ("main", on show, or "more", under "More
#' options") and `order` (its place among those on show), and its tooltip
#' (`tip`) and its choices' short names.
#'
#' On show: the step's selector, first; what `control_main` names; a
#' control whose default comes from the project's roles; one that picks
#' metadata columns or features (but not `control_more`'s); one that has an
#' effect only for some of the selector's choices (`when` the selector is
#' one of them), since it is shown only then and belongs to that choice;
#' and a step's model (`formula`), when the step has no `given` to show
#' instead. A method's own controls are under "More options", unless the
#' method needs them (the browser shows those mieco says are `required`,
#' `page_resolve()`).
#'
#' (`show`: a method's own that is on show all the same, `control_fn_main`.)
#'
#' @param params  Controls, named by argument (`offered_params()`).
#' @param sel     The step's selector, if any.
#' @param method  Are these a method's own controls (`methods` in the schema)?
#' @noRd
present_params <- function (params, sel = NULL, method = FALSE) {
  for (name in names(params)) {
    p    <- params[[name]]
    when <- when_params(p[['when']])
    # A switch is on show, a method's too: it changes what is tested.
    main <- identical(name, sel) || isTRUE(p[['wired']]) || isTRUE(p[['switch']]) || !is.null(p[['show']]) || (!is.null(sel) && sel %in% when) ||
      (!method && (name %in% control_main ||
                   (p[['type']] %in% control_data_types && !name %in% control_more) ||
                   (identical(name, "formula") && !"given" %in% names(params))))
    p[['tier']]  <- if (main) "main" else "more"
    p[['order']] <- if (identical(name, sel)) 0L else if (!is.null(p[['show']])) as.integer(p[['show']]) else if (main) match(name, control_main, nomatch = length(control_main)) else 100L
    p[['show']]  <- NULL
    p[['tip']]   <- control_tip(p)
    if (is.list(p[['choices']]))
      p[['choices']] <- lapply(p[['choices']], function (ch)
        if (is.list(ch) && !is.null(ch[['id']])) c(ch, list(short = choice_short(ch[['id']], ch[['name']]))) else ch)
    # The words a number also takes, by their names (`choice_word_labels`).
    words <- if (isTRUE(p[['type']] %in% c("number", "integer"))) intersect(as.character(unlist(p[['choices']])), names(choice_word_labels))
    if (length(words) > 0) p[['word_labels']] <- as.list(choice_word_labels[words])
    if (is_scalar_character(p[['null']])) p[['null']] <- null_words(p[['null']])
    params[[name]] <- p
  }
  params
}


#' What leaving a control empty means, without the word an R caller gives for
#' it: "Default: `NULL`, all of them." -> "All of them."
#' @noRd
null_words <- function (text) {
  out <- sub("^(Default:? `NULL`|`NULL` \\(the default\\))(: |, | (?=for |is ))(for |is )?", "", text, perl = TRUE)
  if (identical(out, text) || !nzchar(out)) return (text)
  paste0(toupper(substr(out, 1, 1)), substring(out, 2))
}


#' The arguments a control's conditions (`when`) name, also within a
#' condition `any` (several, any one of which will do).
#' @noRd
when_params <- function (when) {
  unlist(lapply(when %||% list(), function (c)
    if (!is.null(c[['any']])) when_params(c[['any']]) else as.character(c[['param']] %||% character(0))))
}


#' What this file's tables add to a function's arguments: a hint, a place on
#' show, and words of atima's (`control_fn_hints`, `control_fn_main`,
#' `control_fn_words`).
#' @param params  mieco's descriptions, by argument.
#' @noRd
own_params <- function (params, fn) {
  if (is.null(fn)) return (params)
  main <- control_fn_main[[fn]]
  for (name in names(params)) {
    p <- params[[name]]
    p[['hint']] <- control_fn_hints[[fn]][[name]]
    # After the arguments on show wherever they are.
    if (name %in% main) p[['show']] <- length(control_main) + match(name, main)
    for (part in names(control_fn_words[[fn]][[name]])) p[[part]] <- control_fn_words[[fn]][[name]][[part]]
    params[[name]] <- p
  }
  params
}


#______________________________________________________________________________
# Tooltips

#' A control's tooltip: the first sentence of mieco's description, without
#' backticks, and without what an R caller needs to know: what follows a
#' colon, which says how to give the value ("Colors the samples by group:
#' the name of a column of `data`, or a vector ..." -> "Colors the samples
#' by group."); a closing clause of what kind of number it is ("..., a
#' whole number of at least 2"); and remarks in brackets about defaults and
#' matching. A default from the project's roles says so.
#' @noRd
control_tip <- function (p) {
  # A switch says what it does in atima's words (`switch_tips`).
  if (isTRUE(p[['switch']]) && !is.null(p[['tip']])) return (p[['tip']])
  text <- gsub("`", "", p[['desc']] %||% "", fixed = TRUE)
  text <- split_sentences(text)[1]
  if (is.na(text)) text <- ""
  text <- sub("[.]$", "", text)
  text <- sub("^Optional: ", "", text)
  head <- regmatches(text, regexpr("^[^:]{15,}?(?=: )", text, perl = TRUE))
  if (length(head) == 1) text <- head
  text <- gsub(",? as [^,;()]*(::[^,;()]*|\\(\\))[^,;()]*( does)?", "", text, perl = TRUE)
  text <- gsub(" ?\\([^()]*(\\bdefault\\b|\\bmatched\\b|case-insensitive|\\bsee |\\bq2's|'s [a-z_.]+\\b|e[.]g[.]|::)[^()]*\\)", "", text, perl = TRUE)
  text <- sub(" (names or positions)", "", text, fixed = TRUE)
  # Not every method's effects are fold changes (corncob's are log odds
  # ratios), and a plot's control is shared by all of them.
  text <- sub("covariate's log2 fold changes", "covariate's effects", text, fixed = TRUE)
  text <- sub(", (a|an|one|any) [^,]*\\b(number|numbers|integer)\\b[^,]*$", "", text, perl = TRUE)
  text <- sub(",? such as [^,]*[(\"'][^,]*$", "", text, perl = TRUE)
  # An emptied box is the default, not `NULL`.
  text <- sub(",? or NULL( \\([^()]*\\))? not to [^,;]*$", "", text, perl = TRUE)
  text <- trimws(sub("[,;]$", "", text))
  # "The name of an ordination method" -> "Which ordination method to use";
  # "The name of a DA method, that has ..." -> "Which DA method to use, one
  # that has ...".
  text <- sub("^The name of (a|an) ([^,]+), that (.+)$", "Which \\2 to use, one that \\3", text)
  text <- sub("^The name of (a|an) (.+)$", "Which \\2 to use", text)
  if (nzchar(text)) text <- paste0(toupper(substr(text, 1, 1)), substring(text, 2), if (!grepl("[?!]$", text)) ".")
  if (isTRUE(p[['wired']])) text <- trimws(paste(text, wired_tip(p[['wired_from']])))
  # An argument mieco chooses from the data by default ("auto") says how.
  if (!is.null(p[['auto']])) text <- trimws(paste(text, "Auto:", sub("[.]?$", ".", auto_tip(p[['auto']]))))
  if (!is.null(p[['wired_note']])) text <- trimws(paste(text, sub("[.]?$", ".", p[['wired_note']])))
  text
}


#' What mieco says of "auto", without what is for an R caller: the word
#' itself first ('"auto" uses 5'), that a message says the value (the
#' control does), and where to read more.
#' @noRd
auto_tip <- function (text) {
  text <- gsub("`", "", text, fixed = TRUE)
  text <- sub("^\"auto\"( \\(the default\\))? ", "", text)
  text <- gsub(" ?\\(see [^()]*\\)", "", text)
  gsub(",? and says (which|so|how many)\\b", "", text)
}


#' Where a control's default from the roles came from, in a sentence: the
#' project's roles, or, where atima chose the column itself, how.
#' @param from  The control's `wired_from` (`wired_from()`), or `NULL`.
#' @noRd
wired_tip <- function (from) {
  if (identical(from[['from']], "fallback"))
    return (sprintf("Its default is the project's first %s column, as no column is set as the %s; choose another here, or set the role.",
                    from[['class']], state_role_labels[[from[['role']]]]))
  if (identical(from[['from']], "guessed"))
    return (sprintf("Its default is the column atima guessed for the project's %s, which nobody has confirmed yet.",
                    state_role_labels[[from[['role']]]]))
  "Its default comes from the project's roles."
}


#______________________________________________________________________________
# Short names of choices, and what is said of some

# What a method is for, where its name alone would mislead: after its long
# name in the open list, and, in full, under the control while it is chosen
# (`note`).
choice_notes <- list(
  dca = list(
    says = "for gradient lengths",
    note = paste(
      "For the lengths of the gradients (above the figure, and in the table of the axes), which say whether a linear or a",
      "unimodal method suits the counts. To show the samples, prefer NMDS: detrending can hide a gradient and add shapes of its own.")),
  phate = list(
    note = paste(
      "Made for trajectories: color it by time or another numeric column (Groups, under Plot). The coordinates have no",
      "units, and are small numbers.")),
  largevis = list(
    says = "superseded by UMAP",
    note = "UMAP has superseded LargeVis, and is usually preferable. Use this to compare with earlier work.") )


# The short names of mieco's methods, metrics, tests and transforms, by id,
# where the rule of `choice_short()` does not give the one people use.
choice_short_names <- c(
  # Ordination
  capda = "CAP", capscale = "Capscale", dbrda = "db-RDA", diffusion_map = "Diffusion map",
  isomap = "Isomap", mds = "MDS", nmds = "NMDS", pacmap = "PaCMAP", pcoa = "PCoA",
  tsne = "t-SNE", umap = "UMAP", phate = "PHATE", largevis = "LargeVis", dca = "DCA", pca = "PCA", rda = "RDA", rpca = "RPCA", ca = "CA",
  cca = "CCA", lda = "LDA", plsda = "PLS-DA", splsda = "sPLS-DA", dpcoa = "DPCoA",
  oplsda = "OPLS-DA", rpca_phylo = "Phylo-RPCA",
  # Tests of distances
  permanova = "PERMANOVA", permdisp = "PERMDISP", anosim = "ANOSIM", mrpp = "MRPP",
  mirkat = "MiRKAT", mantel = "Mantel", mantel_partial = "Partial Mantel",
  # Tests of alpha diversity, and differential abundance
  alpha_cor = "Correlation", alpha_kruskal = "Kruskal-Wallis", alpha_lm = "Linear model",
  alpha_ttest = "Welch t-test", alpha_wilcoxon = "Wilcoxon", alpha_clme = "Ordered trend (CLME)",
  ancom = "ANCOM", da_lm = "Linear model", da_ttest = "Welch t-test", da_wilcoxon = "Wilcoxon",
  deseq2_lrt = "DESeq2 LRT", dirmult_lm = "DM linear model", dirmult_ttest = "DM t-test",
  edger_exact = "edgeR exact", edger_lrt = "edgeR LRT", indicator_species = "Indicator species",
  metagenomeseq = "metagenomeSeq ZILN", metagenomeseq_zig = "metagenomeSeq ZIG", rademu = "radEmu",
  # Associations
  sparcc = "SparCC", spiec_easi_mb = "SPIEC-EASI MB", spiec_easi_glasso = "SPIEC-EASI glasso",
  secom_pearson = "SECOM Pearson", secom_spearman = "SECOM Spearman", secom_dcor = "SECOM dCor",
  rho_p = "Rho", phi_s = "Phi", vlr = "VLR",
  # Other functions atima chooses among
  dmm = "DMM", enterotype = "Enterotypes", valencia = "VALENCIA", log_ratio = "Log ratio",
  balance = "Balance", mmuphin = "MMUPHin", sourcetracker = "SourceTracker", feast = "FEAST",
  # Transforms
  percent = "Percent", clr = "CLR", rclr = "rCLR", log = "Log", chisq = "Chi-square",
  css = "CSS", tmm = "TMM", rle = "RLE", rle_poscounts = "RLE (poscounts)", gmpr = "GMPR",
  binary = "Presence/absence",
  # Alpha and beta diversity metrics
  shannon = "Shannon", simpson = "Gini-Simpson", inv_simpson = "Inverse Simpson",
  faith = "Faith's PD", observed = "Observed", hill = "Hill", hill_phylo = "Phylogenetic Hill",
  shannon_phylo = "Phylogenetic entropy", weighted_mpd = "Weighted MPD", weighted_mntd = "Weighted MNTD",
  weighted_beta_mpd = "Weighted betaMPD", weighted_beta_mntd = "Weighted betaMNTD",
  bray = "Bray-Curtis", bray_gradient = "Bray-Curtis gradient", bray_balanced = "Bray-Curtis balanced",
  soergel_gradient = "Ruzicka gradient", soergel_balanced = "Ruzicka balanced",
  sorensen_turnover = "Simpson (turnover)", jsd = "JSD", jensen = "Jensen-Shannon",
  generalized_unifrac = "GUniFrac", normalized_unifrac = "Normalized UniFrac",
  variance_adjusted_unifrac = "VAW-UniFrac", psym_chisq = "Prob. symmetric chi-square",
  mahalanobis_distance = "Mahalanobis", chisq_distance = "Chi-square", philr_distance = "PhILR",
  sorensen = "Dice-Sorensen", ochiai = "Ochiai", horn = "Morisita-Horn", clark = "Clark",
  mcintosh_evenness = "McIntosh evenness", simpson_evenness = "Simpson evenness",
  goods_coverage = "Good's coverage", dominance = "Simpson dominance", pielou = "Pielou",
  # Zero replacements
  mult = "Multiplicative", czm = "CZM", gbm = "GBM", sq = "SQ", bl = "Bayes-Laplace" )


# What a word that a number control also takes is called beside its box:
# `assoc_network()`'s threshold "rmt", the cutoff random matrix theory finds.
choice_word_labels <- c(rmt = "RMT")


#' A choice's short name: from `choice_short_names`, else from its name, of
#' which a short abbreviation in brackets is the short name ("Jensen-Shannon
#' Divergence (JSD)" -> "JSD"), else the name without the words that say
#' what kind of thing it is ("Bray-Curtis Dissimilarity" -> "Bray-Curtis",
#' "Kruskal-Wallis Test" -> "Kruskal-Wallis").
#' @noRd
choice_short <- function (id, name = NULL) {
  if (id %in% names(choice_short_names)) return (choice_short_names[[id]])
  name <- name %||% id
  abbr <- regmatches(name, regexec("\\(([^ ()]{2,14})\\)$", name))[[1]]
  if (length(abbr) == 2) return (abbr[[2]])
  name <- sub(" \\([^()]*\\)$", "", name)
  name <- sub(" (Dissimilarity|Distance|Index|Test|Estimator|Correlation)$", "", name)
  name
}
