# Figures as files (R/figures.R): the physical size (CSS pixels / 96 =
# inches), the pixels of a raster (ratio = dpi / 96) and the text's scale.

png_dims <- function (f) { b <- readBin(f, "raw", 24); c(sum(as.integer(b[17:20]) * 256^(3:0)), sum(as.integer(b[21:24]) * 256^(3:0))) }

# A PNG's resolution in dots per inch, from its pHYs chunk.
png_dpi <- function (f) {
  b  <- readBin(f, "raw", file.size(f))
  at <- grepRaw("pHYs", b, fixed = TRUE)
  round(sum(as.integer(b[at + 4:7]) * 256^(3:0)) * 0.0254)
}

test_that("the text scale draws text larger against the same pixels and the same inches", {

  expect_identical(check_image(list())$zoom, 1)
  expect_identical(check_image(list(zoom = 2))$zoom, 2)
  expect_error(check_image(list(zoom = 9)), "zoom")
  expect_error(check_image(list(zoom = 0.1)), "zoom")

  draw <- function () { graphics::par(mar = rep(0, 4)); graphics::plot.new(); graphics::text(0.5, 0.5, "x") }
  one  <- withr::local_tempfile(fileext = ".png")
  two  <- withr::local_tempfile(fileext = ".png")
  draw_figure(one, check_image(list(width = 300, height = 200)), draw)
  draw_figure(two, check_image(list(width = 300, height = 200, zoom = 2)), draw)
  expect_identical(png_dims(one), c(300, 200))
  expect_identical(png_dims(two), c(300, 200))
  expect_false(identical(unname(tools::md5sum(one)), unname(tools::md5sum(two))))

  # A vector file is the same inches; its text twice the points.
  size <- function (zoom) {
    svg <- withr::local_tempfile(fileext = ".svg")
    draw_figure(svg, check_image(list(format = "svg", width = 384, height = 192, zoom = zoom)), draw)
    txt <- paste(readLines(svg, warn = FALSE), collapse = "")
    expect_match(txt, "width='288.00pt' height='144.00pt'", fixed = TRUE)
    as.numeric(sub(".*font-size: ?([0-9.]+)px.*", "\\1", txt))
  }
  expect_equal(size(2) / size(1), 2, tolerance = 0.01)
})


test_that("a PNG or TIFF download has the pixels of its resolution and says it, and too many are refused", {

  draw <- function () graphics::plot(1:10)
  at   <- function (fmt, dpi) check_image(list(format = fmt, width = 384, height = 192, ratio = dpi / 96))
  png  <- withr::local_tempfile(fileext = ".png")
  tif  <- withr::local_tempfile(fileext = ".tiff")
  draw_figure(png, at("png", 300), draw)
  draw_figure(tif, at("tiff", 600), draw)
  expect_identical(png_dims(png), c(1200, 600))
  expect_identical(png_dpi(png), 300)
  expect_identical(ragg_tiff_size(tif), c(2400, 1200))

  # 4,000 by 4,000 at 600 dpi would be 977 million pixels.
  expect_error(check_image(list(format = "png", width = 4000, height = 4000, ratio = 6.25)), "million pixels")
  expect_silent(check_image(list(format = "pdf", width = 4000, height = 4000, ratio = 6.25)))
})
