#______________________________________________________________________________
# Drawing a page's figure to a file (in a worker).
#
# mieco draws with base graphics onto whatever device is open. atima opens
# one of four, all of which find fonts the same way (through fontconfig or
# systemfonts) so that one family is used in all of them:
#
#  * PNG, for the screen: `ragg::agg_png()`;
#  * TIFF: `ragg::agg_tiff()`, LZW-compressed, as the PNG is drawn (the
#    same pixels, resolution and fonts);
#  * SVG: `svglite::svglite()`;
#  * PDF: `grDevices::cairo_pdf()`. An R whose cairo does not load (macOS
#    without XQuartz) has only `grDevices::pdf()`, which knows its own short list of
#    families: there a PDF is drawn in Helvetica.
#
# The browser says how large the figure is on the screen, in CSS pixels,
# which is its physical size at 96 to the inch (`width` / 96 inches), the
# pixels of the screen to each (`ratio`), and the text's scale (`zoom`). So:
#
#   inches      = width / 96 (and height / 96), in every format;
#   pixels      = width x ratio (PNG, TIFF), at res = 96 x ratio dots to the
#                 inch, which the file says (a 300 dpi download has a ratio
#                 of 300 / 96);
#   text        = 12 pt x cex x zoom at that physical size: ragg's and
#                 svglite's `scaling`, cairo_pdf()'s `pointsize` (12 x zoom).
#
# A download is the picture on screen, with as many pixels as asked.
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
#'               zoom)`. The figure is `width` / 96 inches wide; a zoom of 2
#'               draws its text (and symbols) twice as large; a PNG or TIFF
#'               has `ratio` pixels to each of `width`.
#' @param draw   A function of no arguments that draws the figure.
#' @return `path`, invisibly.
#' @noRd
draw_figure <- function (path, image, draw) {

  zoom   <- image[['zoom']] %||% 1
  w_in   <- image[['width']]  / 96
  h_in   <- image[['height']] / 96
  res    <- 96 * image[['ratio']]
  family <- figure_font()

  switch(
    EXPR = image[['format']],
    png  = ragg::agg_png(
      filename = path, units = "in", width = w_in, height = h_in,
      res = res, scaling = zoom, background = "white" ),
    tiff = ragg::agg_tiff(
      filename = path, units = "in", width = w_in, height = h_in,
      res = res, scaling = zoom, background = "white", compression = "lzw" ),
    svg  = svglite::svglite(
      filename = path, width = w_in, height = h_in, bg = "white", scaling = zoom,
      system_fonts = list(sans = family) ),
    pdf  = if (has_cairo()) {
      grDevices::cairo_pdf(filename = path, width = w_in, height = h_in, bg = "white", family = family, pointsize = 12 * zoom)
    } else {
      family <- "Helvetica"
      grDevices::pdf(file = path, width = w_in, height = h_in, bg = "white", family = family, useDingbats = FALSE, pointsize = 12 * zoom)
    })

  device <- grDevices::dev.cur()
  on.exit(if (device %in% grDevices::dev.list()) grDevices::dev.off(device), add = TRUE)

  graphics::par(family = if (image[['format']] == "svg") "sans" else family)
  draw()

  invisible(path)
}
