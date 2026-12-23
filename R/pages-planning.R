#______________________________________________________________________________
# The pages of the area "Planning" (`R/pages.R` says what a page is).
#
# The project is the pilot study: its sample groups (the role `group`) and
# what it shows of their differences give the power of a study of each
# size.
#______________________________________________________________________________


#' @noRd
pages_planning <- function () list(

  # Power at each study size: of a test of alpha diversity (the result), and
  # optionally of PERMANOVA on the distances between samples, and of a test
  # of the groups' mean compositions (Dirichlet-multinomial).
  power = page(
    area   = "planning",
    label  = "Power",
    needs  = page_needs(roles = "group"),
    chain  = list(
      alpha       = step("alpha_div", defaults = list(metric = "shannon"), title = "Alpha diversity"),
      power       = step("alpha_power", x = "alpha", defaults = list(test = "alpha_lm"), title = "Power of an alpha diversity test"),
      dist        = step("beta_div", defaults = list(metric = "bray"), hide = c("pairs", "clust"), title = "Distances"),
      permanova   = step("permanova_power", dm = "dist", optional = TRUE, title = "Power of PERMANOVA"),
      composition = step("composition_power", optional = TRUE, title = "Power of a composition test") ),
    result = "power",
    draw   = c("power", "permanova", "composition"),
    # Split, each level has the study sizes its own effect calls for: tens for
    # one, thousands for another, which on one axis would hide the first.
    plot_defaults = list(`power/curve` = list(shared_axes = "y")),
    wired  = list(groups = role("group")),
    aspect = 1.4 ) )
