# A colour for each group of a field, kept in the project's HDF5 files
# (`R/colors.R`). The analysis pages do not use them yet.


test_that("colors are hex codes or R's color names, and are stored as hex codes", {

  expect_identical(
    as_hex_color(c("#f00", "#0072b2", "red", "Dark Red", "steel blue", "#11223380")),
    c("#FF0000", "#0072B2", "#FF0000", "#8B0000", "#4682B4", "#11223380") )

  # Palette positions, "transparent", malformed codes, CSS functions.
  expect_true(all(is.na(as_hex_color(c("1", "0", "transparent", "#12345", "#GGGGGG", "rgb(1,2,3)", "", NA)))))

  expect_identical(
    check_group_colors(list(Male = "#0072b2", Female = "tomato")),
    c(Male = "#0072B2", Female = "#FF6347") )
  expect_identical(check_group_colors(c(`Ménière's` = "navy")), c(`Ménière's` = "#000080"))
  expect_length(check_group_colors(list()), 0L)
  expect_length(check_group_colors(NULL), 0L)

  expect_error(check_group_colors(list(Male = "nope")), "'nope' for 'Male', which is neither a hex code")
  expect_error(check_group_colors(list(Male = 3)), "one color, as a string")
  expect_error(check_group_colors(list(Male = list("red"))), "one color, as a string")
  expect_error(check_group_colors(c("red", "blue")), "name the group")
  expect_error(check_group_colors(stats::setNames(c("red", "blue"), c("A", ""))), "no name")
  expect_error(check_group_colors(c(A = "red", A = "blue")), "names the group 'A' twice")
  expect_error(check_group_colors(stats::setNames(rep("red", 1001), paste0("g", 1:1001))), "at most 1000")
})


test_that("colors are kept in an HDF5 file, where other readers do not see them", {

  file   <- withr::local_tempfile(fileext = ".h5")
  colors <- list(Sex = c(Male = "#0000FF", Female = "#FF0000"), `Body Site` = stats::setNames("#00FF00", "M\u00e9ni\u00e8re"))

  rbiom::write_biom(rbiom::hmp50, file, format = "hdf5")
  expect_identical(read_colors(file), list())
  expect_true(write_colors(file, colors))
  expect_identical(read_colors(file), colors)

  # rbiom reads the file as before.
  biom <- rbiom::as_rbiom(file)
  expect_identical(biom$n_samples, 50L)
  expect_identical(levels(biom$metadata$Sex), c("Female", "Male"))

  # Written again, the colors are replaced; none, and nothing is written.
  write_colors(file, list(Sex = c(Male = "#000000")))
  expect_identical(read_colors(file), list(Sex = c(Male = "#000000")))
  expect_false(write_colors(file, list()))
  expect_false(write_colors(file, list(Sex = character(0))))

  # JSON has no place for them.
  json <- withr::local_tempfile(fileext = ".json")
  rbiom::write_biom(rbiom::hmp50, json, format = "json")
  expect_false(write_colors(json, colors))
  expect_identical(read_colors(json), list())
  expect_identical(read_colors(withr::local_tempfile()), list())

  # A file from elsewhere: what is not a field's colors is left out.
  h5lite::h5_write(I('{"Sex": {"Male": "red", "Female": "nope"}, "Age": {"30": "#123456"}, "": {"a": "red"}, "X": 5}'), file, name = "/", attr = colors_attr)
  expect_identical(read_colors(file), list(Age = c(`30` = "#123456")))
  h5lite::h5_write(I("not JSON"), file, name = "/", attr = colors_attr)
  expect_identical(read_colors(file), list())
})
