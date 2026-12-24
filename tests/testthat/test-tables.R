test_that("dt_page pages, searches and sorts", {

  df <- data.frame(
    sample = sprintf("S%02d", 1:25),
    site   = rep(c("Gut", "Skin", "Oral", "Nose", "Gut"), 5),
    stringsAsFactors = FALSE )

  # Defaults: the first ten rows, in order.
  page <- dt_page(df)
  expect_identical(page$recordsTotal, jsonlite::unbox(25L))
  expect_identical(page$recordsFiltered, jsonlite::unbox(25L))
  expect_identical(page$data[, "sample"], sprintf("S%02d", 1:10))

  # Regression: a page used to come back one row too long.
  expect_identical(dt_page(df, start = 10L, length = 5L)$data[, "sample"], sprintf("S%02d", 11:15))
  expect_identical(dt_page(df, start = 20L, length = 10L)$data[, "sample"], sprintf("S%02d", 21:25))
  expect_identical(nrow(dt_page(df, start = 100L)$data), 0L)

  # Search is case-insensitive and matches any column.
  page <- dt_page(df, length = 100L, search = list(value = "SKIN", regex = FALSE))
  expect_identical(page$recordsFiltered, jsonlite::unbox(5L))
  expect_true(all(page$data[, "site"] == "Skin"))

  # DataTables sends `order` as an array of objects, which arrives as a
  # data frame; a single object arrives as a list.
  page <- dt_page(df, length = 3L, order = list(list(column = 0L, dir = "desc")))
  expect_identical(page$data[, "sample"], c("S25", "S24", "S23"))
  page <- dt_page(df, length = 3L, order = list(column = 0L, dir = "desc"))
  expect_identical(page$data[, "sample"], c("S25", "S24", "S23"))

  expect_error(dt_page(df, order = list(column = 7L, dir = "asc")), class = "atima_http_error")
})


test_that("dt_page sorts a column of numbers as numbers", {

  # Found in the browser (step 7): every column was sorted as text, which
  # puts 100 before 9.
  df <- data.frame(
    sample = c("a", "b", "c", "d", "e"),
    age    = c(9, 100, 25, NA, 9),
    site   = factor(c("Gut", "Skin", "Gut", "Oral", "Skin")),
    stringsAsFactors = FALSE )

  page <- dt_page(df, order = list(column = 1L, dir = "asc"))
  expect_identical(page$data[, "sample"], c("a", "e", "c", "b", "d"))
  expect_identical(page$data[, "age"], c("9", "9", "25", "100", ""))

  page <- dt_page(df, order = list(column = 1L, dir = "desc"))
  expect_identical(page$data[, "sample"], c("b", "c", "a", "e", "d"))

  # Two sort columns: the first decides, the second breaks its ties.
  page <- dt_page(df, order = list(list(column = 2L, dir = "asc"), list(column = 0L, dir = "desc")))
  expect_identical(page$data[, "sample"], c("c", "a", "d", "e", "b"))

  # Searching, then sorting, then paging.
  page <- dt_page(df, start = 1L, length = 1L, search = list(value = "skin"), order = list(column = 1L, dir = "asc"))
  expect_identical(page$recordsFiltered, jsonlite::unbox(2L))
  expect_identical(unname(page$data[, "sample"]), "b")
})


test_that("p-values of 0 that are only below a bound say so, wherever the table goes", {

  df <- data.frame(contrast = c("b - a", "c - b", "d - c"), p_value = c(0, 0.0125, NA), p_value_bound = 0.001, p_adjusted = c(0.002, 0.0125, 1), p_adjusted_bound = 0.002)
  said <- bounds_shown(df)
  expect_identical(names(said), c("contrast", "p_value", "p_adjusted"))
  expect_identical(said$p_value, c("< 0.001", "0.0125", NA))
  expect_identical(said$p_adjusted, df$p_adjusted)                        # none is 0: numbers still
  expect_identical(bounds_shown(data.frame(p_value = 0, p_value_bound = 1e-05))$p_value, "< 0.00001")
  # Without a bound a 0 is a 0; a column that only sounds like one stays.
  expect_identical(bounds_shown(data.frame(p_value = 0)), data.frame(p_value = 0))
  expect_identical(bounds_shown(data.frame(upper_bound = 0)), data.frame(upper_bound = 0))

  # `result_frame()` is what the browser, the downloads and the Report table.
  x <- mieco::alpha_clme(stats::setNames(c(1:4, 11:14, 21:24) + 0.5, letters[1:12]), groups = rep(1:3, each = 4), n_bootstraps = 100)
  expect_identical(result_frame(x)$p_value, "< 0.01")
  counts <- matrix(rep(c(40, 60, 55, 45, 80, 20), 15) + 1:90, 30, dimnames = list(paste0("s", 1:30), c("a", "b", "c")))
  counts[21:30, 1] <- counts[21:30, 1] * 40
  trend  <- suppressWarnings(mieco::ancombc_trend(mieco::ancombc2(counts, groups = rep(c("1", "2", "3"), each = 10)), n_bootstraps = 100))
  expect_true("< 0.01" %in% result_frame(trend)$p_value)
  expect_false(any(grepl("_bound$", names(result_frame(trend)))))
  step <- step("alpha_test", table_by = clme_tables)
  frames <- step_frames(step, x, "CLME")
  expect_match(frames[[3]]$df$p_value, "^< 0.01$")
})
