# Figures as files (R/figures.R): the size, the pixels and the zoom of the text.
test_that("a figure's zoom draws its text larger against the same pixels", {

  expect_identical(check_image(list())$zoom, 1)
  expect_identical(check_image(list(zoom = 2))$zoom, 2)
  expect_error(check_image(list(zoom = 9)), "zoom")
  expect_error(check_image(list(zoom = 0.1)), "zoom")

  draw <- function () { graphics::par(mar = rep(0, 4)); graphics::plot.new(); graphics::text(0.5, 0.5, "x") }
  one  <- withr::local_tempfile(fileext = ".png")
  two  <- withr::local_tempfile(fileext = ".png")
  draw_figure(one, check_image(list(width = 300, height = 200)), draw)
  draw_figure(two, check_image(list(width = 300, height = 200, zoom = 2)), draw)
  dims <- function (f) { b <- readBin(f, "raw", 24); c(sum(as.integer(b[17:20]) * 256^(3:0)), sum(as.integer(b[21:24]) * 256^(3:0))) }
  expect_identical(dims(one), c(300, 200))
  expect_identical(dims(two), c(300, 200))

  # A vector file is the fewer inches: text the same size in points reads larger.
  svg <- withr::local_tempfile(fileext = ".svg")
  draw_figure(svg, check_image(list(format = "svg", width = 384, height = 192, zoom = 2)), draw)
  expect_match(paste(readLines(svg, warn = FALSE), collapse = ""), "width='144.00pt' height='72.00pt'", fixed = TRUE)
})
