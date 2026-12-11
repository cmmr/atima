#______________________________________________________________________________
# Drawing a page's figure to a file (in a worker).
#
# mieco draws with base graphics onto whatever device is open. atima opens
# one of three, all of which find fonts the same way (through fontconfig or
# systemfonts) so that one family is used in all of them:
#
#  * PNG, for the screen: `ragg::agg_png()`;
#  * SVG: `svglite::svglite()`;
#  * PDF: `grDevices::cairo_pdf()`. An R whose cairo does not load (macOS
#    without XQuartz) has only `grDevices::pdf()`, which knows its own short list of
#    families: there a PDF is drawn in Helvetica.
#
# The browser says how large the figure is on the screen, in CSS pixels,
# and the screen's pixel ratio. A PNG is drawn with that many device pixels
# per CSS pixel (and a resolution of 96 per inch times the ratio, so that
# text keeps its size); an SVG or PDF is the same size at 96 CSS pixels to
# the inch, so a download looks like what was on the screen.
#______________________________________________________________________________


# The font families figures are drawn in, in order of preference: the first
# one the system has is used. Liberation Sans and Arimo have the metrics of
# Arial.
figure_fonts <- c("Liberation Sans", "Arimo", "Arial", "Helvetica", "DejaVu Sans")


#' The font family figures are drawn in: the first of `figure_fonts` the
#' system has, else "sans".
#' @noRd
figure_font <- function () {
  schema_once("figure_font", {
    have <- tryCatch(unique(systemfonts::system_fonts()[['family']]), error = function (e) character(0))
    hit  <- intersect(figure_fonts, have)
    if (length(hit) > 0) hit[[1]] else "sans"
  })
}


#' Can this R open a cairo PDF device? Found by opening one, once:
#' `capabilities("cairo")` says yes on a macOS whose cairo library then fails
#' to load, where `cairo_pdf()` warns and opens the plain device instead.
#' @noRd
has_cairo <- function () {
  schema_once("has_cairo", {
    before <- grDevices::dev.list()
    file   <- tempfile(fileext = ".pdf")
    ok     <- tryCatch(
      expr    = { grDevices::cairo_pdf(filename = file, width = 2, height = 2); TRUE },
      warning = function (w) FALSE,
      error   = function (e) FALSE )
    for (device in setdiff(grDevices::dev.list(), before)) grDevices::dev.off(device)
    unlink(file)
    ok
  })
}


#' Draw a figure to a file.
#'
#' @param path   The file to write.
#' @param image  From `check_image()`: `list(format, width, height, ratio,
#'               zoom)`. The figure is drawn `width` / (96 x `zoom`) inches
#'               wide, so a zoom of 2 draws its text twice as large against
#'               the same pixels; a PNG has `ratio` pixels to each.
#' @param draw   A function of no arguments that draws the figure.
#' @return `path`, invisibly.
#' @noRd
draw_figure <- function (path, image, draw) {

  zoom   <- image[['zoom']] %||% 1
  w_in   <- image[['width']]  / (96 * zoom)
  h_in   <- image[['height']] / (96 * zoom)
  family <- figure_font()

  switch(
    EXPR = image[['format']],
    png  = ragg::agg_png(
      filename = path, units = "in", width = w_in, height = h_in,
      res = 96 * zoom * image[['ratio']], background = "white" ),
    svg  = svglite::svglite(
      filename = path, width = w_in, height = h_in, bg = "white",
      system_fonts = list(sans = family) ),
    pdf  = if (has_cairo()) {
      grDevices::cairo_pdf(filename = path, width = w_in, height = h_in, bg = "white", family = family)
    } else {
      family <- "Helvetica"
      grDevices::pdf(file = path, width = w_in, height = h_in, bg = "white", family = family, useDingbats = FALSE)
    })

  device <- grDevices::dev.cur()
  on.exit(if (device %in% grDevices::dev.list()) grDevices::dev.off(device), add = TRUE)

  graphics::par(family = if (image[['format']] == "svg") "sans" else family)
  draw()

  invisible(path)
}
