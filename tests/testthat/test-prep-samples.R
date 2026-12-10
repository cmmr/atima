# The samples a preparation keeps by their metadata (`R/prep-samples.R`):
# a categorical column's values, kept or left out, and a numeric column's
# range, inside or outside; read from the shape stored preparations and
# bookmarks have, checked, applied by the worker, written as R code and in
# words.

test_that("a condition is read from every shape it is stored in, and stored in the old shape where it can be", {

  expect_identical(prep_condition(list("Stool", "Saliva")), list(kind = "levels", values = c("Stool", "Saliva"), invert = FALSE))
  expect_identical(prep_condition(c("Stool")), list(kind = "levels", values = "Stool", invert = FALSE))
  expect_identical(prep_condition(list(values = list("Stool"), invert = TRUE)), list(kind = "levels", values = "Stool", invert = TRUE))
  expect_identical(prep_condition(list(min = 20, max = 40)), list(kind = "range", min = 20, max = 40, invert = FALSE))
  expect_identical(prep_condition(list(max = 40L, invert = TRUE)), list(kind = "range", min = NULL, max = 40, invert = TRUE))

  # The values to keep are stored as a list of them, as before.
  expect_identical(prep_condition_stored(prep_condition(list("a", "b"))), c("a", "b"))
  expect_identical(prep_condition_stored(prep_condition(list(values = "a", invert = TRUE))), list(values = "a", invert = TRUE))
  expect_identical(prep_condition_stored(prep_condition(list(min = 1, max = 2, invert = FALSE))), list(min = 1, max = 2))
})


test_that("the conditions are checked against the project's columns", {

  op <- local_open_project()
  refused <- function (samples, pattern) {
    resp <- op$post("/api/project/state", list(state = list(preparation = list(samples = samples))))
    expect_identical(resp$status, 400L, info = pattern)
    expect_match(response_json(resp)$error$message, pattern, info = pattern)
  }
  refused(list(Age = list("30")), "categorical column")
  refused(list(Sex = list(min = 1, max = 2)), "not a numeric column")
  refused(list(Age = list(min = 50, max = 20)), "min is above its max")
  refused(list(Age = list(min = "young")), "min is not a number")
  refused(list(Age = list(invert = TRUE)), "a range of 'Age' with no ends|categorical column")
  refused(list(Sex = list(values = list("Nobody"), invert = TRUE)), "'Nobody'")
  refused(list(Sex = list(values = list("Male"), invert = "yes")), "true or false")
  refused(list(Sex = list(values = list("Male"), color = "red")), "does not know")

  # Accepted, and stored in the shapes above.
  state <- list(preparation = list(samples = list(Sex = list(values = list("Male"), invert = TRUE), Age = list(min = 20, max = 40))))
  resp  <- op$post("/api/project/state", list(state = state))
  expect_identical(resp$status, 200L, info = resp$body)
  stored <- response_json(resp)$BIOM$stored$preparation$samples
  expect_identical(stored$Sex, list(values = list("Male"), invert = TRUE))
  expect_identical(stored$Age, list(min = 20L, max = 40L))
})


test_that("the worker, the R code and the words keep the same samples", {

  md <- data.frame(row.names = paste0("S", 1:5), Site = c("gut", "skin", NA, "gut", "oral"), Age = c(10, 30, 50, NA, 35), stringsAsFactors = FALSE)
  keep <- function (samples) which(prep_keep(md, samples))

  expect_identical(keep(list(Site = c("gut", "oral"))), c(1L, 4L, 5L))
  # Inverted, the samples it selects are left out, and those without a
  # value kept, as keep_samples()'s `drop` does.
  expect_identical(keep(list(Site = list(values = "gut", invert = TRUE))), c(2L, 3L, 5L))
  # A range keeps its ends; a sample with no value is outside it.
  expect_identical(keep(list(Age = list(min = 30, max = 50))), c(2L, 3L, 5L))
  expect_identical(keep(list(Age = list(min = 30, max = 50, invert = TRUE))), c(1L, 4L))
  expect_identical(keep(list(Age = list(max = 30))), c(1L, 2L))
  # All of them must hold.
  expect_identical(keep(list(Site = list(values = "gut", invert = TRUE), Age = list(min = 31))), c(3L, 5L))

  # As keep_samples() takes them, the controls among those dropped; it keeps
  # the same samples.
  expect_identical(prep_keep_drop(list(Site = list(values = "gut", invert = TRUE), Age = list(min = 20, max = 40))),
                   list(keep = list(Age = list(min = 20, max = 40)), drop = list(Site = "gut")))
  expect_identical(prep_keep_drop(list(), list(column = "Site", levels = list("oral"))), list(keep = NULL, drop = list(Site = "oral")))
  expect_identical(prep_keep_drop(list(Site = list(values = "gut", invert = TRUE)), list(column = "Site", levels = "oral"))$drop, list(Site = c("gut", "oral")))
  counts <- matrix(1:10, nrow = 5, dimnames = list(rownames(md), c("f1", "f2")))
  for (samples in list(list(Site = list(values = "gut", invert = TRUE)), list(Age = list(min = 30, max = 50, invert = TRUE)),
                       list(Age = list(max = 30), Site = c("gut", "skin")), list(Age = list(min = 30, max = 50)))) {
    kd <- prep_keep_drop(samples)
    k  <- mieco::keep_samples(counts, md, keep = kd$keep, drop = kd$drop, drop_features = FALSE)
    expect_identical(rownames(k), rownames(md)[keep(samples)], info = deparse(samples))
  }

  # In words: the preparation's line and facts, and the Methods.
  expect_identical(prep_condition_short("Site", list(values = "gut", invert = TRUE)), "not gut")
  expect_identical(prep_condition_short("Age", list(min = 20, max = 40.5)), "Age 20 to 40.5")
  expect_identical(prep_condition_short("Age", list(min = 20, invert = TRUE)), "Age not at least 20")
  expect_identical(prep_condition_words("Site", list("gut", "oral")), "whose Site was 'gut' or 'oral'")
  expect_identical(prep_condition_words("Site", list(values = "gut", invert = TRUE)), "whose Site was not 'gut'")
  expect_identical(prep_condition_words("Age", list(min = 20, max = 40)), "whose Age was between 20 and 40")
  state <- list(data_type = "counts", roles = list(), preparation = list(samples = list(Site = list(values = "gut", invert = TRUE), Age = list(min = 20, max = 40))))
  expect_identical(preparation_text(state), "Features as uploaded · not gut, Age 20 to 40 samples · counts as is")
  expect_true("Samples kept where Site is not gut; Age 20 to 40" %in% preparation_facts(state$preparation, state))
  expect_identical(prep_condition_fact("Site", list(values = c("gut", "oral"), invert = TRUE)), "Site is not gut or oral")
  expect_identical(prep_condition_fact("Site", c("gut", "oral", "skin")), "Site is gut, oral or skin")
})


test_that("a page runs with samples chosen by a range and by values left out, and its R code keeps the same samples", {

  op   <- local_open_project()
  prep <- list(samples = list(Age = list(min = 20, max = 30), `Body Site` = list(values = list("Stool"), invert = TRUE)),
               depth = list(route = "as_is"))
  body <- response_json(op$post("/api/page/run", list(page = "alpha", request = list(preparation = prep))))
  expect_null(body$error)
  expect_match(body$code, "counts   <- keep_samples(parts$counts,", fixed = TRUE)
  expect_match(body$code, "keep = list(Age = list(min = 20, max = 30)),", fixed = TRUE)
  expect_match(body$code, "drop = list(`Body Site` = \"Stool\"))", fixed = TRUE)
  expect_match(body$methods$text, "whose Age was between 20 and 30 and whose Body Site was not 'Stool'", fixed = TRUE)

  # The dialog's count of the samples selected is the run's.
  md   <- rbiom::hmp50$metadata
  want <- sum(!is.na(md$Age) & md$Age >= 20 & md$Age <= 30 & md$`Body Site` != "Stool")
  kept <- response_json(op$post("/api/project/depths", list(samples = prep$samples)))
  expect_identical(kept$n_kept, want)
  env <- r5_eval_code(op, body$code)
  expect_identical(nrow(env$counts), want)
})
