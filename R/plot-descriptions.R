#______________________________________________________________________________
# What each figure is for, and how to read it: one description for each
# plot of each page (by page id, then "<step>/<type>", as `plot_schemas()`
# names them), written for someone new to the method. The page shows it
# above the figure (`js/plot-about.js`), with the page's current choices
# put in:
#
#  * `{name}` is the value of the control called `name` (the plot's own
#    first, then the steps', in the page's order; `{step.name}` names the
#    step), as the control shows it: a method's or metric's name, a
#    column's name, a value chosen automatically. `{.rank}` is the rank the
#    preparation sums the features to.
#  * `[ ... ]` is a part that is left out, whole, when a value it names has
#    none: "[, colored by {groups}]".
#  * `[name=value? ...]` is a part that is there only while the plot's control
#    `name` has that value (mieco's, not its label), `[name!=value? ...]` one
#    that is left out then; several are joined by "&":
#    "[layout=proportional&weighted=true? by abundance]".
#
# Where one method's figure shows something else than the others' (the line
# of an order-restricted test over the boxes), it has a text of its own, by
# "<step>/<type>@<method>".
#
# Texts are ASCII (R code is, `R/`), so quotes are straight.
#______________________________________________________________________________


# Texts that several pages share.
describe_alpha_test <- list(
  box = paste(
    "Each box shows the diversity[ ({metric})] of the samples in one group[ of {groups}]: the line in the box is the median,",
    "the box holds the middle half of the samples, and the whiskers reach the rest but for outliers, drawn as points.",
    "A bracket joins two groups that were compared, labelled with their p-value[ from the {test}]; a p-value of 0.05 or less",
    "is usually read as a real difference. Boxes that overlap a lot can still differ when there are many samples, so look at",
    "the size of the difference too."),
  forest = paste(
    "Each row is a pair of groups[ of {groups}], with a point at how much their diversity[ ({metric})] differs and a bar over",
    "the range that difference plausibly lies in (its confidence interval). A bar that does not cross zero, drawn filled,",
    "marks a pair that differs at p = 0.05 or less. Points to the right mean the first group named is more diverse."),
  scatter = paste(
    "Each point is a sample, placed by its diversity[ ({metric})] (up) and its value[ of {groups}] (across).",
    "The subtitle gives the correlation and its p-value: a correlation near 0 means no trend, near 1 or -1 a strong one.",
    "A clear slope with a small p-value suggests diversity changes along this variable; a few extreme samples can make",
    "a trend look stronger than it is."),
  curve = paste(
    "Each point is a sample, placed by its diversity[ ({metric})] (up) and its value[ of {groups}] (across). The line is the",
    "trend fitted through the samples, which may bend where they call for it (a generalized additive model); where the model",
    "has groups, each has a line and a color of its own. The shaded band is the range the trend plausibly lies in (its",
    "confidence interval), and the subtitle says how much of the variation the model explains. If a level line would fit",
    "inside the band, there may be no trend at all. The band widens where there are few samples, often at the ends, and a",
    "bend there means least.") )

# The box plot of a trend test of ordered groups (`alpha_clme()`).
describe_alpha_clme <- paste(
  "Each box shows the diversity[ ({metric})] of the samples in one group[ of {groups}], in the order under Level order. The line",
  "joins the groups' means as the pattern named in the subtitle allows them: where the means of the samples go against the",
  "pattern, neighbouring groups are pooled and the line is level. A solid stretch is a step between two groups that is significant",
  "at 0.05, a dashed one is not. The p-value in the subtitle is of the whole pattern: small means that diversity follows it, not",
  "that it follows it in a straight line; read the steps only when it is.")

# radEmu's effects are of another kind: not fold changes against a group's
# abundance, nor log odds ratios.
describe_rademu <- list(
  volcano = paste(
    "Each point is a feature: across, how much more it changes between the groups[ of {groups}] than the typical feature does",
    "(a natural log fold difference: 1 is 2.7 times, and 0 is as the typical feature, a smoothed median of them all); up, how",
    "sure the test is that the difference is real (higher is more significant). Features above the dashed line and highlighted",
    "were found differentially abundant, and the most significant are named. If most features change the same way, 0 is that",
    "change and not no change."),
  ma = paste(
    "Each point is a feature: up, how much more it changes between the groups[ of {groups}] than the typical feature does (a",
    "natural log fold difference: 1 is 2.7 times, and 0 is as the typical feature); across, how abundant it is on average.",
    "Highlighted features were found differentially abundant. Rare features, on the left, vary most from sampling alone, so",
    "large differences among them deserve caution."),
  forest = paste(
    "Each row is one of the most significant features: the point is how much more it changes between the groups[ of {groups}]",
    "than the typical feature does (a natural log fold difference: 1 is 2.7 times, and 0 is as the typical feature, a smoothed",
    "median of them all), and the bar is its confidence interval. The intervals are of the Wald test and the p-values, unless Score",
    "tests is turned off, of score tests, which hold better in small samples, so the two can disagree: go by the p-value. The",
    "intervals are not corrected for testing many features either."),
  rank = paste(
    "Every feature, sorted by how much more it changes between the groups[ of {groups}] than the typical feature does (natural",
    "log fold differences; 0 is as the typical feature), from the lowest to the highest. Highlighted features were found",
    "differentially abundant. The shape shows whether a few features differ a lot or many differ a little.") )

describe_dist_null <- paste(
  "The bars show the test's statistic[ ({test})] when the samples' labels are shuffled at random many times: what it looks",
  "like when there is no real effect. The line marks the statistic of your data. The p-value is the share of shuffles that",
  "reach the line: when the line lies far to the right of the bars, few do, and the groups really differ in their",
  "composition[ by {groups}].")

describe_permdisp <- paste(
  "One bar per group[ of {groups}]: how far its samples lie, on average, from the group's centre[ in {metric}].",
  "A taller bar is a more variable group. Groups that differ in spread can make a test of composition (PERMANOVA) look",
  "significant even when their centres are alike, so check this before reading that test.")

describe_da <- list(
  volcano = paste(
    "Each point is a feature: across, how much it changes between the groups[ of {groups}] (a log fold change, or a log",
    "odds ratio where the method models each feature's proportion, as corncob does; 0 for no change); up, how sure the test[ ({test})] is that the change is real (higher is more significant). Features",
    "above the dashed line and highlighted were found differentially abundant, and the most significant are named.",
    "Points far to the right are more abundant in the group compared, those to the left less. With many samples tiny",
    "changes can be significant, so look at how far from 0 they are too."),
  effect = paste(
    "Each point is a feature: up, how much it differs between the groups[ of {groups}]; across, how much it varies within",
    "them. Features beyond the dashed diagonal lines differ by more than they vary, which makes for a robust difference.",
    "Highlighted features were found differentially abundant[ by {test}]; those near the left edge vary little, so even a",
    "small difference can be significant."),
  ma = paste(
    "Each point is a feature: up, how much it changes between the groups[ of {groups}] (0 for no change); across, how",
    "abundant it is on average. Highlighted features were found differentially abundant[ by {test}]. Rare features, on",
    "the left, vary most from sampling alone, so large changes among them deserve caution."),
  forest = paste(
    "Each row is one of the most significant features: the point is its change between the groups[ of {groups}] and the",
    "bar the range it plausibly lies in (its confidence interval). Bars that do not cross 0 point to a real change; to the",
    "right, the feature is more abundant in the group compared. The intervals are not corrected for testing many features,",
    "so a bar can miss 0 while the feature was not called significant[ by {test}]."),
  rank = paste(
    "Every feature, sorted by how much it changes between the groups[ of {groups}], from the largest decrease to the largest",
    "increase. Highlighted features were found differentially abundant[ by {test}]. The shape shows whether a few features",
    "change a lot or many change a little."),
  dotchart = paste(
    "ANCOM's W statistic for the features with the largest: how many other features each one's ratio with differs between",
    "the groups[ of {groups}]. Features to the right of the dashed cutoff, highlighted, were found differentially abundant.",
    "W says how consistent a difference is, not how large it is or in which direction."),
  dispersion = paste(
    "A check of the model[ behind {test}]: each point is a feature's spread (dispersion) against its average count, with",
    "the trend the method fits through them. The method pulls each feature's spread toward the trend; points far above it",
    "are features more variable than most, which the method treats with care. A cloud that follows the trend means the",
    "model suits the data."),
  voom = paste(
    "A check of limma-voom's model: each point is a feature's variability against its average count, with the curve that",
    "sets how much weight each feature gets. Variability should fall smoothly as counts rise; a curve that bends sharply at",
    "the left often means too many rare features were kept."),
  bar = paste(
    "One bar per feature found by the test[ ({test})], its length the strength of the evidence (LEfSe's LDA score, or the",
    "indicator value), colored by the group[ of {groups}] it is enriched in or indicates. Longer bars are more",
    "characteristic of their group. Only features that passed the test are shown."),
  tree = paste(
    "LEfSe's cladogram: the taxonomy as a tree, from the root at the centre out to the features, with the clades enriched in",
    "each group[ of {groups}] shaded in that group's color. It shows at which level of the taxonomy the differences lie:",
    "a whole family shaded means the family as a whole differs."),
  heatmap = paste(
    "The indicator features (rows) by the groups[ of {groups}] (columns), each cell shaded by the feature's mean abundance",
    "in that group as a share of its largest group mean. Outlined cells are the groups each feature indicates: it is",
    "found mostly, and reliably, there.") )


plot_descriptions <- list(

  reads = list(
    `rarefaction/curve` = paste(
      "Each line is a sample[, colored by {groups}]: how its diversity[ ({metric})] grows as more of its reads are counted",
      "(across). A line that levels off means more sequencing would find few new features, so that sample was sequenced",
      "deeply enough; a line still rising at its end is not. A good rarefying depth is one where most lines have levelled",
      "off and few samples fall short of it.") ),

  zeros = list(
    `zeros/heatmap` = paste(
      "Each row is a pattern of zeros shared by several samples, and each column a feature that is missing from some samples",
      "but not all; dark cells are zeros. The bars above give each feature's share of zeros, those on the right each",
      "pattern's share of the samples. Large patterns that follow your groups may be real absences, or differences in",
      "sequencing depth.") ),

  contaminants = list(
    `contaminants/histogram` = paste(
      "How many features have each score of decontam's test, with the threshold as a dashed line. Low scores look like",
      "contaminants: features that are more common in samples with little DNA, or in the negative controls. A good",
      "threshold sits in the gap between a low hump of contaminants and the rest."),
    `contaminants/scatter` = paste(
      "Each point is a feature, placed by how often it is found in the negative controls (up) and in the true samples",
      "(across). Contaminants sit above the diagonal, more common in the negative controls; highlighted features were called",
      "contaminants. Check that they are taxa you would expect from reagents or the lab."),
    `noncontaminants/histogram` = paste(
      "How many features have each score of decontam's test for features that are not contaminants, with the threshold",
      "as a dashed line. High scores mean a feature is found mostly in the true samples rather than in the negative",
      "controls; features scoring low here are the doubtful ones."),
    `noncontaminants/scatter` = paste(
      "Each point is a feature, placed by how often it is found in the negative controls (up) and in the true samples",
      "(across). Features below the diagonal are more common in the samples, as real members of the community are;",
      "highlighted features were called non-contaminants.") ),

  batch = list(
    `correction/shrinkage` = paste(
      "Each point is a feature in one batch, colored by batch: across, how much the batch shifted it; up, the shift after",
      "the correction[ ({method})] pooled what all features say about that batch. Points off the diagonal were pulled toward",
      "the batch's typical shift. The real check of a correction is an ordination colored by batch, before and after."),
    `correction/means` = paste(
      "For each feature (a column of points), its mean in each batch (up) against its mean over all samples (across), before",
      "the correction (black) and after it[ by {method}] (red). A batch effect spreads a feature's batch means away from",
      "the diagonal; a good correction draws them back together.") ),

  `stacked-bars` = list(
    `bars/composition` = paste(
      "Each bar is a sample[ or a group of {groups}], split into the shares of its reads from the most abundant taxa[ at",
      "the {.rank} level]; the rest are pooled as Other. Compare the colors from bar to bar to see how the communities",
      "differ. Shares are relative: when one taxon grows, the others look smaller even if they did not change.") ),

  `heat-map` = list(
    `heatmap/abundance` = paste(
      "Each row is a taxon[ at the {.rank} level] and each column a sample[, grouped by {groups}]; a cell's color is how",
      "abundant the taxon is in that sample[ ({metric})]. Look for blocks of color that line up with the groups: those",
      "taxa differ between them. Rows and columns are ordered so that similar ones sit together.") ),

  core = list(
    `core/detection` = paste(
      "Each row is one of the most common features[ in {group}], and each column an abundance a feature must reach to count",
      "as present; a cell's color is the share of samples in which the feature reaches it. The outlined column is the",
      "detection limit used, and the core features, named in bold, are present in enough samples there."),
    `core/groups` = paste(
      "The features that are core in any group (rows) by the groups[ of {groups}] (columns), each cell colored by how many",
      "of the group's samples have the feature; a dot marks a feature that is core in that group. Features with dots in",
      "every column are shared by all groups; a dot in one column only marks a core feature particular to that group."),
    `core/curve` = paste(
      "How many features are core (across, the share of samples a feature must be present in; up, the number of core",
      "features), one line per detection limit[ or per group of {groups}]. The lines fall as the rule gets stricter; a",
      "plateau shows a stable core that does not depend much on the threshold chosen."),
    `core/scatter` = paste(
      "Each point is a sample, in a strip for its group[ of {groups}]: how much of the sample the core features make up.",
      "High values mean the sample is dominated by the shared core; low values, by features of its own."),
    `test/box`     = describe_alpha_test[['box']],
    `test/forest`  = describe_alpha_test[['forest']],
    `test/scatter` = describe_alpha_test[['scatter']],
    `test/curve`   = describe_alpha_test[['curve']],
    `test/box@alpha_clme` = describe_alpha_clme,
    `occupancy/occurrence` = paste(
      "Each point is a feature: the share of samples it occurs in (up) against its mean relative abundance (across). The",
      "core, in color, is the features ranked first by occupancy[ (within the groups of {groups})] up to the last that",
      "adds enough to the dissimilarity between samples[ ({rule})]. Core features are usually both widespread and abundant,",
      "top right; a widespread but rare feature can be core too."),
    `occupancy/curve` = paste(
      "How much of the Bray-Curtis dissimilarity between samples (up) the top-ranked features explain, as they are added",
      "one at a time in rank order (across). The dashed line marks the last feature that raised it by the increase asked",
      "for, the dotted one the curve's elbow; the core is the features up to the line[ of {rule}]. A steep start and a long",
      "flat tail mean a few features make most of the differences between samples.") ),

  shared = list(
    `shared/venn` = paste(
      "Each shape is a group[ of {groups}], and each region counts the features found in exactly those groups: where shapes",
      "overlap, features that these groups share; outside the overlaps, those found in one group only.",
      "[layout!=proportional? The regions are not drawn to scale: read the numbers, not the areas.]",
      "[layout=proportional&weighted!=true? The areas are in proportion to the numbers of features]",
      "[layout=proportional&weighted=true? The areas are in proportion to the features' abundance, not to their number]",
      "[layout=proportional?, as nearly as the shapes can: the caption names the largest error and the regions there is no",
      "room for, whose numbers are only there and in the table of the areas.]"),
    `shared/upset` = paste(
      "Each bar counts the features found in exactly one combination of groups[ of {groups}], marked by the dots joined below",
      "it; a single dot is a group's own features. Tall bars over many dots are a large shared core; tall bars over one dot",
      "show groups with many features of their own.") ),

  `community-types` = list(
    `types/bar` = paste(
      "Each bar is a community type[ found by {method}], split into the shares of its most abundant features; its label",
      "gives how many samples belong to it. Types that differ in their dominant colors are distinct kinds of community."),
    `types/curve` = paste(
      "How well each number of community types fits the samples (up) against the number of types (across); the circled",
      "point is the number chosen[ by {method}]. A clear peak or elbow supports that number; a flat curve means the samples",
      "do not fall into clear types."),
    `types/box` = paste(
      "Each box shows how closely the samples of one community state type resemble its reference profile, beside a diamond",
      "for VALENCIA's reference samples. Lower scores mean samples that fit their type less well.") ),

  ternary = list(
    `ternary/ternary` = paste(
      "Each point is a sample placed inside a triangle by its shares of three taxa[ at the {.rank} level]: the closer to a",
      "corner, the more that taxon dominates the sample[; colors show {groups}]. Points in the middle hold the three in",
      "about equal parts. Samples of one group clustering near a corner share a dominant taxon.") ),

  alpha = list(
    `test/box`     = describe_alpha_test[['box']],
    `test/forest`  = describe_alpha_test[['forest']],
    `test/scatter` = describe_alpha_test[['scatter']],
    `test/curve`   = describe_alpha_test[['curve']],
    `test/box@alpha_clme` = describe_alpha_clme ),

  richness = list(
    `curve/curve` = paste(
      "Each curve is a sample: its diversity (up) as reads are added (across), measured up to its real size (solid line, the",
      "point) and estimated beyond it (dashed), with a band for the uncertainty. Curves that flatten have found most of their",
      "features; comparing samples at the same depth or coverage is fairer than comparing their raw counts."),
    `accum/curve` = paste(
      "How many different features are found (up) as more samples are added (across), one line per group[ of {groups}], with",
      "a band for the spread over sample orders. A curve still rising steeply means more samples would find many more",
      "features; one that levels off has found most of them."),
    `accum/box` = paste(
      "The number of features found after each number of samples (across), a box over many random orders of the samples.",
      "Narrow boxes mean the order of sampling matters little; the boxes' rise flattens as the features are exhausted.") ),

  ordination = list(
    `ord/scatter` = paste(
      "A map of the samples[ by {method}] in which samples close together have similar communities[ ({metric})][, colored by",
      "{groups}]. Each axis is a direction along which the samples differ, with the share of the variation it shows in its",
      "label. Groups that sit apart differ in composition; groups that overlap may not. Distances on the map are",
      "approximations, and only a test (such as PERMANOVA) says whether a separation is real.[ The arrows ({arrows_rank})",
      "show which taxa change along the axes; they are fitted afterwards and do not change the ordination.][ The contours",
      "show {contours} as a smooth surface over the map: where its values are high or low. Contours bunched together mark where",
      "it changes fast; widely spaced or few, that it hardly follows the map.]"),
    `ord/scatter@dca` = paste(
      "A map of the samples[, colored by {groups},] on axes stretched to units of species turnover (SD): over about 4 units the",
      "community changes almost completely. How long the axes are is what this method is for: over 4 SD, use a unimodal method (CCA,",
      "CA); under 3 SD, a linear one (RDA, PCA). To show the samples, prefer NMDS: the detrending can flatten a real gradient and",
      "leave a triangle or a diamond that is not in the data."),
    `ord/scatter@phate` = paste(
      "A map of the samples[, colored by {groups},] made to show trajectories, branches and gradients[ in {metric}]: samples from which",
      "a random walk among near neighbours spreads alike are close together. Color it by time or another number to see what a path",
      "follows. The coordinates have no units, and only how far samples are from each other, not where they are, means anything.",
      "Groups that no neighbours link are placed at an arbitrary distance, which the page warns of."),
    `ord/rank` = paste(
      "The features sorted by their loading on one axis of the ordination[ ({method})]: how strongly, and in which direction,",
      "each one pulls the samples along it. Features at either end drive the separation the axis shows; those near the",
      "middle matter little to it."),
    `test/null` = describe_dist_null,
    `test/bar`  = describe_permdisp ),

  `joint-ordination` = list(
    `joint/scatter` = paste(
      "A map of the samples made from two tables at once, this project's and the second project's[, colored by {groups}]:",
      "samples close together are alike in what both tables say. Each axis is a direction along which the samples differ, with",
      "the share of the variation it shows. Triangles are the test samples, held out to check the model and placed afterwards:",
      "they are on a scale of their own, so compare them with each other and by their side of each axis, not by their distance",
      "from the others."),
    `joint/rank` = paste(
      "The features of both tables, sorted by their loading on one axis: how strongly, and in which direction, each one pulls",
      "the samples along it. Features of the two tables at the same end rise together in the samples there; those near the",
      "middle matter little to the axis."),
    `joint/curve` = paste(
      "How well the model predicts the test samples, which it has not seen, after each iteration: the error, averaged over the",
      "two tables, with bars of one standard deviation. Lower is better. A line that levels off means more iterations add",
      "nothing; one that rises means the model fits noise. Compare the error between numbers of axes to choose how many.") ),

  procrustes = list(
    `fit/scatter` = paste(
      "Each arrow is a sample[, colored by {groups}]: from where the second project's table places it, turned and scaled to fit",
      "as well as it can, to where this project's table does. Short arrows mean the two tables agree on the sample, long ones that",
      "they do not. The subtitle's sum of squares is what is left of the difference: smaller is a better fit."),
    `test/scatter` = paste(
      "The fit that was tested, with both ordinations scaled to the same size: each arrow is a sample[, colored by {groups}],",
      "from where the second project's table places it to where this project's does. The shorter the arrows, the better the two",
      "tables agree."),
    `test/null` = paste(
      "The bars show how well the two ordinations agree (the correlation r) when the samples of one are shuffled at random many",
      "times; the line marks your data. The p-value is the share of shuffles that reach the line: a line far to the right of the",
      "bars means the two tables place the samples alike more than chance would.") ),

  distances = list(
    `dist/heatmap` = paste(
      "Each cell is the dissimilarity[ ({metric})] between the samples of its row and its column: the darker, the more",
      "different[, with the samples sorted by {groups}]. Similar samples are placed together, so blocks along the diagonal",
      "are clusters of similar samples. Light blocks that match your groups mean the groups differ in composition.") ),

  `group-tests` = list(
    `test/null` = describe_dist_null,
    `test/bar`  = describe_permdisp,
    `disp/bar`  = describe_permdisp,
    `disp/null` = paste(
      "The bars show the test of spread's statistic when the samples' labels are shuffled at random many times; the line",
      "marks your data's. A line far to the right of the bars, with a small p-value, means the groups[ of {groups}] differ",
      "in how variable their samples are.") ),

  explains = list(
    `fit/envfit` = paste(
      "The variables fitted onto the ordination: an arrow for each numeric variable, pointing the way it increases, its length",
      "showing how well it matches the samples' layout; a label for each category at the centre of its samples. Long arrows",
      "and well-separated labels are the variables that best explain the differences between samples."),
    `select/curve` = paste(
      "How much of the variation between samples is explained (up) as variables are added one at a time, the best first",
      "(across); the dashed line is what all the variables explain together. Variables that add little to the line are",
      "not worth keeping; the open point is the next best variable, which was not added."),
    `subset/curve` = paste(
      "For each number of variables (across), how well the best set of that size matches the samples' differences (up);",
      "the circled point is the best set overall, named in the subtitle. A curve that rises and then falls means more",
      "variables only add noise."),
    `parts/venn` = paste(
      "Each shape is a set of variables, and each region the share of the variation between samples that it explains:",
      "alone, or shared with the other sets where shapes overlap. Residuals, below, is what none of them explains. Shared",
      "fractions can be slightly negative[layout!=proportional?, and the areas are not drawn to scale]",
      "[layout=proportional?: an area cannot, so they count as 0, and the caption names those not drawn. The areas are in",
      "proportion to the shares, as nearly as the shapes can: the caption names the largest error, and the table of the areas",
      "has them all]."),
    `parts/bar` = paste(
      "One bar per set of variables (or per variable, when one set of several columns was given): its individual importance,",
      "the share of the variation between samples it explains alone plus an equal part of each share it explains together",
      "with other sets. The importances add up to what all the sets explain together, so they can be compared as",
      "percentages; the longest bar is the set that matters most. A set whose bar is near 0 adds little once the others are",
      "known.") ),

  turnover = list(
    `part/scatter` = paste(
      "Each point is a pair of samples, placed by the two parts of their dissimilarity: turnover (species replaced by others)",
      "and nestedness (one sample holding a subset of the other's species)[, colored by {groups}]. The dashed lines mark",
      "equal total dissimilarity. Points high on turnover mean communities that swap members; high on nestedness, communities",
      "that lose them.") ),

  drivers = list(
    `contrib/dotchart` = paste(
      "The taxa that contribute most to the difference between each pair of groups[ of {groups}], one panel per pair, the",
      "largest contribution first. Filled points are contributions larger than chance would give. A taxon that dominates",
      "a panel drives most of that difference, though abundant taxa contribute more simply because they are abundant.") ),

  mantel = list(
    `test/null` = paste(
      "The bars show the correlation between the two sets of distances when the samples are shuffled at random many times;",
      "the line marks your data's correlation[ ({test})]. A line far to the right of the bars, with a small p-value, means",
      "samples that are alike in one respect tend to be alike in the other."),
    `regression/dotchart` = paste(
      "Each term of the model is a point at its standardized effect on the community distances, comparable between terms in",
      "different units; filled points are significant. Points far from the dashed line at 0 matter most; to the right, larger",
      "differences in that variable go with more different communities.") ),

  `da-test` = list(
    `test/volcano`    = describe_da[['volcano']],
    `test/effect`     = describe_da[['effect']],
    `test/ma`         = describe_da[['ma']],
    `test/forest`     = describe_da[['forest']],
    `test/rank`       = describe_da[['rank']],
    `test/dotchart`   = describe_da[['dotchart']],
    `test/dispersion` = describe_da[['dispersion']],
    `test/voom`       = describe_da[['voom']],
    `test/bar`        = describe_da[['bar']],
    `test/tree`       = describe_da[['tree']],
    `test/heatmap`    = describe_da[['heatmap']],
    `test/volcano@rademu` = describe_rademu[['volcano']],
    `test/ma@rademu`      = describe_rademu[['ma']],
    `test/forest@rademu`  = describe_rademu[['forest']],
    `test/rank@rademu`    = describe_rademu[['rank']] ),

  sensitivity = list(
    `sensitivity/heatmap` = paste(
      "Each row is a feature found in at least one run[ of {test}], and each column a run with other settings, the base run",
      "first. Red cells are increases and blue decreases that the run found; grey cells are runs that did not find the",
      "feature. A feature found in every column, its name in bold, is a robust result; one found only with some settings",
      "depends on choices that have no right answer."),
    `sensitivity/curve` = paste(
      "One line per feature: how its estimated change[ from {test}] moves as one setting[, {parameter},] takes each of its",
      "values (across). Filled points are runs that found the feature, hollow ones runs that did not. Flat lines are",
      "results that do not depend on the setting.") ),

  `log-ratios` = list(
    `ratio/log_ratio` = paste(
      "Each point is a sample's log ratio: the features on top of the ratio against those below, on a log scale[, by",
      "{groups}]. A higher value means the top features are relatively more abundant in that sample. Groups whose boxes sit",
      "apart differ in the balance of the two sets of features; unlike a single feature's abundance, a ratio is not",
      "distorted by the others."),
    `ranking/volcano`    = describe_da[['volcano']],
    `ranking/effect`     = describe_da[['effect']],
    `ranking/ma`         = describe_da[['ma']],
    `ranking/forest`     = describe_da[['forest']],
    `ranking/rank`       = describe_da[['rank']],
    `ranking/dotchart`   = describe_da[['dotchart']],
    `ranking/dispersion` = describe_da[['dispersion']],
    `ranking/voom`       = describe_da[['voom']],
    `ranking/bar`        = describe_da[['bar']],
    `ranking/tree`       = describe_da[['tree']],
    `ranking/heatmap`    = describe_da[['heatmap']],
    `ranking/volcano@rademu` = describe_rademu[['volcano']],
    `ranking/ma@rademu`      = describe_rademu[['ma']],
    `ranking/forest@rademu`  = describe_rademu[['forest']],
    `ranking/rank@rademu`    = describe_rademu[['rank']] ),

  volatility = list(
    `vol/volatility` = paste(
      "A control chart over time: each group's mean[ of {groups}] at each time point, joined by a line, with error bars; each",
      "subject's own path as a faint line; the overall mean dashed and the control limits dotted. Means that leave the",
      "limits, or paths that swing widely, mark unstable periods or subjects."),
    `diffs/box` = paste(
      "How much each subject changed from one time point to the next[ in {feature}], a box at each time point, with each",
      "subject's changes joined by faint lines; the dashed line is no change. Boxes far from it show times of large change."),
    `dists/box` = paste(
      "How different each subject's community is from its previous sample, a box at each time point, with each subject's",
      "values joined by faint lines. Higher boxes are times when the communities changed more.") ),

  `feature-volatility` = list(
    `fv/volatility` = paste(
      "Left, the features that best predict time, the most important at the top. Right, one of them over time: each group's",
      "mean with its interval, each subject's path as a faint line, and the overall mean and control limits. Features",
      "with steady trends predict time well; erratic ones do not.") ),

  `tensor-factorization` = list(
    `tensor/scatter` = paste(
      "Each point is a subject, not a sample[, one for each value of {subjects}][, colored by {groups} (the value of the subject's",
      "first sample)]: subjects close together have alike communities, whatever they change to over the states[ of {states}].",
      "The arrows are the features that set the subjects apart most. The first axis here is not the first component of the",
      "trajectories: it is the direction in which the subjects differ most, and the components are the model's own."),
    `tensor/rank` = paste(
      "The features sorted by their loading on one axis of the plot of the subjects: how strongly, and in which direction, each",
      "sets the subjects apart along it. Features at opposite ends tend to be abundant in different subjects."),
    `tensor/curve` = paste(
      "Each line is a subject over the states[ of {states}][, colored by {groups}]: how it moves along one component of the",
      "model, chosen under Component. Lines that part ways mean subjects that change differently; a group whose lines rise while",
      "another's stay level is what to look for. Look at every component: they are not in order of importance, and none is the",
      "first axis of the plot of the subjects."),
    `test/null` = paste(
      "The bars show PERMANOVA's pseudo-F of the distances between the samples' trajectories when whole subjects, each with all",
      "of its samples, change places between the groups[ of {groups}] at random many times: what it looks like when there is no",
      "real effect. The line marks the pseudo-F of your data, and the p-value is the share of exchanges that reach it. Few",
      "subjects can change places in few ways, so with a handful no p-value can be small. The samples are never shuffled by",
      "themselves: that finds differences between groups of subjects that are not there.") ),

  `response-curves` = list(
    `prc/prc` = paste(
      "Each treatment's line shows how far its communities moved from the control (the flat line at 0) at each time point.",
      "The ticks on the right are features: multiply a feature's weight by a treatment's value to see how that feature",
      "changed relative to the control. Lines that drift away from 0 over time show a growing effect of treatment.") ),

  dysbiosis = list(
    `score/box` = paste(
      "Each box shows the dysbiosis scores of the samples in one group[ of {groups}], the controls[ ({control})] first: a",
      "sample's score is how far its community is, at the median, from those of the controls[ ({metric})]. The dashed line",
      "is the cut-off, the 90th percentile of the controls' own scores: samples above it are called dysbiotic, and the",
      "subtitle counts them. A group whose box sits above the line has communities unlike any of the controls'."),
    `test/box` = paste(
      "Each box shows the dysbiosis scores of the samples in one group[ of {groups}]: the line in the box is the median,",
      "the box holds the middle half of the samples, and the whiskers reach the rest but for outliers, drawn as points.",
      "A bracket joins two groups that were compared, labelled with their p-value[ from the {test}]; a p-value of 0.05 or",
      "less is usually read as a real difference."),
    `test/forest` = paste(
      "Each row is a pair of groups[ of {groups}], with a point at how much their dysbiosis scores differ and a bar over the",
      "range that difference plausibly lies in (its confidence interval). A bar that does not cross zero, drawn filled,",
      "marks a pair that differs at p = 0.05 or less."),
    `test/scatter` = paste(
      "Each point is a sample, placed by its dysbiosis score (up) and its value[ of {groups}] (across). The subtitle gives",
      "the correlation and its p-value: near 0 means no trend, near 1 or -1 a strong one."),
    `test/curve` = paste(
      "Each point is a sample, placed by its dysbiosis score (up) and its value[ of {groups}] (across). The line is the",
      "trend fitted through the samples, which may bend where they call for it, with a band for the range it plausibly lies",
      "in. If a level line would fit inside the band, there may be no trend at all."),
    `test/box@alpha_clme` = sub("diversity follows it", "the scores follow it", fixed = TRUE,
      sub("shows the diversity[ ({metric})] of", "shows the dysbiosis scores of", describe_alpha_clme, fixed = TRUE)) ),

  network = list(
    `net/network` = paste(
      "Each node is a feature, and each line an association between two of them[ by {method}]: red for positive, blue for",
      "negative, thicker for stronger. Nodes are colored by cluster and sized by importance, with hubs in bold. Associations",
      "are correlations in abundance, not proof that the features interact."),
    `net/scatter` = paste(
      "Each feature is placed by how it connects within its own cluster (up) and across clusters (across); the dashed lines",
      "divide four roles. Module hubs (top left) are central to their cluster, connectors (bottom right) link clusters, and",
      "most features are peripherals (bottom left), with few links."),
    `rmt/curve` = paste(
      "How the network's eigenvalues behave at each cutoff of the associations (across): up, -log10 of the p-value of a test",
      "of their spacings against two limits of random matrix theory, GOE for noise and Poisson for structure; above the dashed",
      "line, that limit is rejected. The red line marks the cutoff chosen, the first after the spacings leave GOE at which",
      "they fit Poisson: below it the network holds mostly noise, above it the structure of the data."),
    `rmt/histogram` = paste(
      "The spacings between neighbouring eigenvalues of the network at the cutoff chosen (or, where none was found, the one",
      "closest to Poisson), as a histogram, with the two limits of random matrix theory: the GOE curve, which rises from 0",
      "(noise), and the Poisson curve, which falls from its top (structure, many small spacings). Bars that follow the Poisson",
      "curve mean the network at this cutoff is more than noise.") ),

  pairs = list(
    `pairs/dotchart` = paste(
      "The most strongly associated pairs of features[ by {method}], one row each, the strongest at the top: to the right of",
      "the dashed line at 0 they rise and fall together, to the left one rises as the other falls. Strong associations can",
      "arise from shared environments as well as interactions."),
    `assoc/heatmap` = paste(
      "Each cell is the association[ ({method})] between the features of its row and its column: the darker, the stronger.",
      "Features that behave alike are placed together, so blocks along the diagonal are groups of features that rise and fall",
      "together.") ),

  `network-properties` = list(
    `robust/curve` = paste(
      "What remains of the network (up) as more and more features are removed (across), with a band for random removals.",
      "A curve that stays high for long describes a robust network; one that drops early depends on a few features."),
    `vuln/dotchart` = paste(
      "The features whose loss would most reduce the network's efficiency, the most vulnerable at the top. These are the",
      "features the network's connectedness depends on most."),
    `cohesion/scatter` = paste(
      "Each point is a sample, placed by its positive cohesion (across: how strongly its features rise and fall together) and",
      "its negative cohesion (up: how strongly they move in opposite ways). Samples with strong negative cohesion are",
      "thought to hold more stable communities."),
    `random/null` = paste(
      "One panel per property of the network: the bars are its values in random networks with as many features and",
      "edges[ ({model})], and the red line is the network's own, with its z-score and p-value above. A line far to the right of",
      "the bars is a property random networks do not have: high modularity and clustering mean clusters of features that",
      "go together. The small-world coefficient (sigma, the subtitle) above 1 means clustered yet short paths.") ),

  variables = list(
    `cross/heatmap` = paste(
      "Each row is a feature and each column a variable of the same samples[ ({cross.y})]; the color is their correlation[",
      "({cross.method})] over the samples, from strongly negative to strongly positive, and stars mark small p-values, adjusted for",
      "all the pairs tested. Rows and columns with similar correlations are side by side. A colored cell without a star may",
      "be chance."),
    `blocks/heatmap` = paste(
      "The correlations[ ({blocks.method})] of the features (rows) with the variables (columns), both in the order of",
      "their clusters. Each outlined and numbered rectangle is a block: a cluster of features associated as a whole with a",
      "cluster of variables, 1 being the strongest; a dot marks a pair that is significant by itself. No blocks means no",
      "association stood out."),
    `coin/scatter` = paste(
      "Each arrow is a sample[, colored by {groups}]: it starts where the features place it and ends where the variables[",
      "({coin.y})] do, on the axes along which the two tables vary together most. Short arrows mean both tables tell the same",
      "story of the sample. RV, in the subtitle, is how alike the tables are overall (0 to 1), with its p-value from permutations."),
    `coin/null` = paste(
      "The bars show the RV coefficient, how alike the two tables are, when the samples of one are shuffled at random many",
      "times; the line marks the RV of your data. The p-value is the share of shuffles that reach the line: a line far to the",
      "right of the bars means the features and the variables really vary together.") ),

  `random-forest` = list(
    `rf/bar` = paste(
      "The features that matter most to the forest's predictions[ ({importance} importance)], the most important at the top,",
      "with whiskers for their spread. A long bar means the prediction gets worse without that feature; importance says",
      "nothing about the direction of the effect."),
    `rf/roc` = paste(
      "How well the forest tells the classes apart: each curve trades true positives (up) against false positives (across) as",
      "the threshold changes. A curve hugging the top left corner is a good classifier; the diagonal is guessing. The AUC in",
      "the legend sums it up: 1 is perfect, 0.5 is chance."),
    `rf/pr` = paste(
      "Of the samples the forest assigns to a class, how many truly belong to it (precision, up), against how many of that",
      "class's samples it finds (recall, across), as the threshold changes. The dashed line is the class's share of the",
      "samples, which is what guessing gives. A curve that stays high to the right finds the class without many false",
      "alarms; this matters most for a rare class, where a ROC curve can look good while most of the samples flagged are",
      "wrong. The area under the curve (average precision) is in the legend."),
    `rf/heatmap` = paste(
      "The confusion matrix: each row is a true class and each column a predicted one, the share of the row's samples in",
      "each cell. A good classifier has a dark diagonal; dark cells off it show the classes it confuses."),
    `rf/scatter` = paste(
      "Each point is a sample's predicted value (up) against its observed value (across), predicted without the sample in",
      "training. Points on the diagonal were predicted exactly; a cloud spread far from it means weak predictions."),
    `rf/curve` = paste(
      "The forest's error (up) for each combination of its settings tried (across): lower is better. The best settings are",
      "at the lowest point; a flat curve means the choice matters little.") ),

  `coda-lasso` = list(
    `lasso/signature` = paste(
      "Left, the features in the signature: positive weights (red) form the top of a log ratio and negative weights (blue)",
      "its bottom. Right, the signature's score for each sample by outcome: scores that separate the outcomes well mean a",
      "useful signature."),
    `lasso/path` = paste(
      "How each feature's weight (up) changes as the penalty eases (across); the marked point is the penalty chosen. Features",
      "that join early and keep large weights are the most robust members of the signature."),
    `lasso/cv` = paste(
      "The cross-validated error (up) for each penalty (across), with error bars; the marked penalty was chosen. A clear",
      "dip shows a penalty that balances fit and simplicity."),
    `lasso/pr` = paste(
      "Of the samples the signature calls the second outcome, how many truly have it (precision, up), against",
      "how many of the samples with that outcome it finds (recall, across), from predictions made without each sample in",
      "training. The dashed line is that outcome's share of the samples, which is what guessing gives; the higher the curve",
      "stays above it, the better. The area under the curve (average precision) is in the legend."),
    `pairwise/signature` = paste(
      "Left, the features in the signature built from pairs of features: positive weights (red) form the top of a log ratio",
      "and negative weights (blue) its bottom. Right, the signature's score for each sample by outcome: scores that separate",
      "the outcomes well mean a useful signature."),
    `pairwise/path` = paste(
      "How each weight (up) changes as the penalty eases (across); the marked point is the penalty chosen. Weights that",
      "appear early and stay large are the most robust parts of the signature."),
    `pairwise/cv` = paste(
      "The cross-validated error (up) for each penalty (across), with error bars; the marked penalty was chosen. A clear",
      "dip shows a penalty that balances fit and simplicity."),
    `pairwise/pr` = paste(
      "Of the samples the signature built from pairs of features calls the second outcome, how many truly have it",
      "(precision, up), against how many of the samples with that outcome it finds (recall, across), from predictions made",
      "without each sample in training. The dashed line is that outcome's share of the samples, which is what guessing",
      "gives; the higher the curve stays above it, the better. The area under the curve (average precision) is in the legend.") ),

  assembly = list(
    `neutral/neutral` = paste(
      "Each point is a feature: how often it occurs across samples (up) against its mean abundance (across), with the curve",
      "a purely neutral community (chance and dispersal alone) would follow, and its band[, for {group}]. Features above the",
      "band are more widespread than chance predicts, those below it less; a good fit suggests neutral processes shape the",
      "community."),
    `neutral/binomial` = paste(
      "As the neutral model's plot, with the curve of pure random sampling dashed. Where the two curves part, dispersal",
      "limits how features spread; features close to the dashed curve are as widespread as random sampling alone gives."),
    `nst/bar` = paste(
      "One bar per group of samples[ of {groups}]: how stochastic the assembly of its communities is[ ({index})], from 0",
      "(deterministic: communities far more or less alike than communities drawn at random are) to 1 (stochastic: as alike",
      "as chance makes them). The dashed line at 0.5 is the usual boundary between more deterministic and more",
      "stochastic assembly."),
    `nst/box` = paste(
      "Each box shows the stochasticity ratio[ ({index})] of one group of samples[ of {groups}] over bootstrap resamples of",
      "its samples: the line is the median and the box the middle half. A bracket joins two groups whose ratios differ,",
      "labelled with the p-value; above the dashed line at 0.5, assembly is more stochastic than deterministic."),
    `signal/correlogram` = paste(
      "Whether closely related taxa prefer similar conditions: each point is the Mantel correlation between the taxa's",
      "differences in niche (their abundance-weighted means of each variable[ of {formula}]) and their phylogenetic distance,",
      "for pairs of taxa in one class of distance (across); filled points are significant. Positive values at short",
      "distances are phylogenetic signal, which beta NTI and the assembly processes rest on; without it they are hard to read."),
    `processes/bar` = paste(
      "The share of pairs of samples whose difference is best explained by each ecological process: selection (homogeneous",
      "or variable), dispersal (homogenizing or limited), or drift. The tallest bars are the processes that shape these",
      "communities most."),
    `processes/scatter` = paste(
      "Each point is a pair of samples, placed by its phylogenetic turnover score (across) and taxonomic turnover score (up),",
      "with lines at the thresholds that assign a process. Points far right or left are driven by selection; the others by",
      "dispersal or drift."),
    `bins/bar` = paste(
      "The share of the community's turnover that each ecological process governs[, in each group of {groups}]: selection",
      "(homogeneous or variable), dispersal (homogenizing or limited), or drift. iCAMP judges the processes within bins of",
      "closely related taxa and weighs each bin by its abundance, so different taxa may be shaped by different processes;",
      "the largest segments are the processes that matter most."),
    `bins/heatmap` = paste(
      "Each row is a bin of closely related taxa, each column an ecological process, shaded by how much of the bin's",
      "turnover the process governs[ in {group}]; the outlined cell is the process that dominates the bin. Bins with different",
      "dominant processes are assembled in different ways; the tables say which taxa each bin holds and how abundant it is."),
    `mpd/dotchart` = paste(
      "Each sample's standardized mean phylogenetic distance[, by {groups}]: below 0, its features are more closely related",
      "than chance (clustered, as when the environment selects similar taxa); above 0, more distantly related (spread out).",
      "Values beyond about 2 from 0 are significant."),
    `mntd/dotchart` = paste(
      "Each sample's standardized nearest-taxon distance[, by {groups}]: below 0, its features have closer relatives in the",
      "sample than chance gives (clustering near the tips of the tree); above 0, fewer. Values beyond about 2 from 0 are",
      "significant.") ),

  niche = list(
    `breadth/breadth` = paste(
      "Each point is a feature: how broad its niche is[ ({index})] (up), against its mean abundance (across). High values are",
      "generalists found across many conditions; low values are specialists of a few."),
    `test/occurrence` = paste(
      "Each point is a feature: the share of samples it occurs in (up) against its mean abundance (across), colored by",
      "whether it is a generalist, a specialist or neither, by a comparison with chance. Generalists are widespread, often",
      "abundant features; specialists are confined to few samples."),
    `test/breadth` = paste(
      "Each point is a feature's niche breadth (up) against its mean abundance (across), colored by the test's call:",
      "generalist, specialist or neither. Generalists are broader than chance gives, specialists narrower.") ),

  nestedness = list(
    `nested/heatmap` = paste(
      "The table of samples (rows) and features (columns), sorted by how many features each sample holds and how many samples",
      "each feature is in; dark cells are features present. In a nested table the dark cells fill the top-left corner: poorer",
      "samples hold subsets of the features of richer ones."),
    `test/null` = paste(
      "The bars show nestedness (NODF) in many random tables with the same totals; the line marks your table's. A line far",
      "to the right of the bars, with a small p-value, means the table is more nested than chance.") ),

  thresholds = list(
    `titan/forest` = paste(
      "Each row is a feature that changes reliably along the gradient[, {gradient}]: the point is the value where it changes most",
      "sharply, and the line the range that value plausibly lies in (from resampling the samples). One color marks features that",
      "decrease past their point (z-), the other those that increase (z+). Points that line up suggest a threshold for the whole",
      "community; no rows at all means that no feature has a change point the data pin down."),
    `titan/curve` = paste(
      "How strongly the features change (up) if the samples are split at each value of the gradient[, {gradient}] (across): one line",
      "sums the features that decrease (z-), the other those that increase (z+). A peak, marked by a dashed line, is where the",
      "community changes most, and the bar at the top is the range it plausibly lies in (from resampling the samples). A sharp",
      "peak with a short bar suggests a threshold; a flat or ragged line, or a long bar, a gradual change or none.") ),

  spatial = list(
    `decay/scatter` = paste(
      "Each point is a pair of samples: how alike their communities are (up) against how far apart they were taken, in",
      "kilometres (across)[, one color and line per group of {groups}]. The line is the fitted decay[ ({model} model)]: the",
      "steeper it falls, the faster communities change with distance, and the subtitle gives its slope and p-value. A flat",
      "line means distance does not matter; many pairs at the same distance (samples from one place) can make a slope look",
      "stronger than it is."),
    `corr/correlogram` = paste(
      "The correlation between community differences and distance (up) for samples at each distance apart, in kilometres (across); filled",
      "squares are significant. Positive values at short distances mean nearby samples are alike; the distance where it falls",
      "to 0 is the scale of spatial patterns."),
    `moran/null` = paste(
      "The bars show Moran's I[ of {metric}] when the samples' places are shuffled many times; the line marks your data's.",
      "A line far to the right of the bars, with a small p-value, means nearby samples have similar values."),
    `mem/bar` = paste(
      "One bar per spatial pattern (Moran's eigenvector map), its height how strongly it groups nearby samples: dark bars,",
      "positive, are broad patterns where neighbours are alike; light bars are fine, alternating ones. The first bars are",
      "the largest-scale patterns."),
    `mem/map` = paste(
      "The spatial patterns mapped over the samples' coordinates, one panel each, with each sample's value shown by its size",
      "and color. They show the shapes, from broad gradients to fine patches, that spatial models can use.") ),

  `source-tracking` = list(
    `st/bar` = paste(
      "Each bar is a sample (a sink), divided into the shares of its community estimated to come from each source;",
      "grey is the share from no known source. Large unknown shares mean the sources listed do not explain the sample well.",
      "An unknown source that resembles the known ones is underestimated: what it shares with them is credited to them, so",
      "read the grey share as the least that came from elsewhere. The method takes each sink to be a mixture of its sources, which a",
      "community that has changed since it arrived is not.") ),

  power = list(
    `power/curve` = paste(
      "The chance of finding a real difference[ in {metric}] (up) for each number of samples (across), with a band of",
      "uncertainty; the dashed line is the false alarm rate when there is no difference. The number of samples where a line",
      "reaches 0.8 is the usual target for a study."),
    `permanova/curve` = paste(
      "The chance that PERMANOVA finds a real difference in composition (up) for each number of samples (across), with a",
      "band of uncertainty; the dashed line is the false alarm rate. Choose the number of samples where the line reaches",
      "the power you need, often 0.8."),
    `composition/curve` = paste(
      "The chance of finding a real difference in the abundance of features (up) for each number of samples (across), with",
      "a band of uncertainty; the dashed line is the false alarm rate. The number of samples where the line reaches 0.8 is",
      "the usual target.") )
)


#' The descriptions of a plot that are one method's own, by the method's id,
#' or `NULL`.
#' @noRd
plot_descriptions_by <- function (page, step, type) {
  texts <- plot_descriptions[[page]]
  own   <- grep(paste0(step, "/", type, "@"), names(texts), fixed = TRUE, value = TRUE)
  if (length(own) > 0) stats::setNames(texts[own], sub("^.*@", "", own))
}


# What a figure shows when it has every level of a split in it, by its type,
# where that is not what the figure of one analysis shows: after the
# sentence on how the levels are shown (`split_describe()`), in place of the
# plot's own text. (`{.split}` is the column. Figures of a panel for each level
# keep their own.)
split_descriptions <- list(
  dotchart = paste(
    "Each row is a level: the dot is how strong the effect is in its samples, in the measure the axis names (for PERMANOVA the",
    "share of the variation explained), and the grey bar is where 95% of the values fall when the samples are shuffled at",
    "random. A dot to the right of its bar, drawn filled, is a level where the effect is significant at 0.05, after the",
    "correction for the levels. Small levels have wide bars, since chance alone gives large values there: compare each dot",
    "with its bar before comparing it with the other dots."),
  roc = paste(
    "Each curve is a level: how well a forest grown on its samples alone tells their classes apart, true positives (up)",
    "against false positives (across) as the threshold changes. A curve hugging the top left corner is a good classifier; the",
    "diagonal is guessing. The AUC in the legend sums each up: 1 is perfect, 0.5 is chance. A curve from few samples is",
    "coarse, and could have come out quite different."),
  pr = paste(
    "Each curve is a level: of the samples that a forest grown on its samples alone assigns to a class, how many belong to it",
    "(precision, up), against how many of the class's samples it finds (recall, across). A curve that stays high to the right is",
    "a good classifier. What guessing gives is the share of the class in each level, so levels with different shares are not",
    "compared by the height of their curves alone."),
  abundance = paste(
    "Each row is a taxon[ at the {.rank} level] and each column a sample; a cell's color is how abundant the taxon is in that",
    "sample. The taxa and their order are the same throughout, so read along a row: a taxon that is dark in one block and pale",
    "in the next is typical of that level.[ Within a block, the samples are grouped by {groups}, as the bar above shows.]") )


#' A plot's description, from `plot_descriptions`, or `NULL`.
#' @noRd
plot_description <- function (page, step, type) {
  plot_descriptions[[page]][[paste(step, type, sep = "/")]]
}
