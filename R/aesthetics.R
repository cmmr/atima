#______________________________________________________________________________
# How a plot tells its groups apart: by colour and by symbol. Where a plot
# draws the samples by the groups of a column (its `groups`), their colours
# (and a numeric column's gradient) are set with the palette button beside
# that control (js/palette.js), and their symbols too where the plot takes
# `pch`: the plot's own `colors` and `pch` are not offered as controls
# (`hidden`, kept for a page's own). In their place, where the plot takes
# `pch`, two switches: "Colors" (on) and "Symbols" (off), whether the
# groups are told apart by colour and by symbol. Off, every point has one
# colour (or one symbol); neither, no legend.
#______________________________________________________________________________

aesthetic_params <- c("use_colors", "use_symbols")

# The one colour of every point when the groups are not told apart by colour.
one_color <- "#4D4D4D"


#' A plot's controls with its colours and symbols left to the palette
#' button, and the switches in their place (see above). `args` are mieco's
#' descriptions of the plot kind's arguments.
#' @noRd
aesthetic_controls <- function (params, args) {
  names_of <- vapply(args, `[[`, "", "name")
  groups   <- Find(function (a) identical(a[['name']], "groups") && identical(a[['type']], "samples"), args)
  colors   <- Find(function (a) identical(a[['name']], "colors"), args)
  # Colours by group (not a heat map's gradient, which keeps its control).
  if (is.null(groups) || is.null(colors) || !identical(colors[['type']], "string") || identical(colors[['from']], "gradients")) return (params)
  for (n in intersect(c("colors", "pch"), names(params))) params[[n]][['hidden']] <- TRUE
  if (!"pch" %in% names_of) return (params)
  c(params, list(
    use_colors = list(name = "use_colors", label = "Colors", type = "logical", atima = TRUE, default = TRUE,
      desc = "Whether the groups are told apart by colour: their colours are set with the palette button beside Groups.",
      tip = "Tell the groups apart by colour", tier = "main", order = 44L),
    use_symbols = list(name = "use_symbols", label = "Symbols", type = "logical", atima = TRUE, default = FALSE,
      desc = "Whether the groups are told apart by symbol: their symbols are set with the palette button beside Groups.",
      tip = "Tell the groups apart by symbol", tier = "main", order = 45L) ))
}
