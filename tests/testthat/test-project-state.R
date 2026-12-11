# A project's state (REVAMP.md, "Project state"): what is detected and
# guessed from its file at upload, and what the user confirms through
# `POST /api/project/state`.


test_that("the data type is detected from the values", {

  m <- function (x, n = 4) matrix(x, nrow = n)

  expect_identical(detect_data_type(m(c(0, 3, 10, 2, 7, 1, 0, 5))), "counts")
  expect_identical(detect_data_type(Matrix::Matrix(m(c(0, 3, 10, 2, 7, 1, 0, 5)), sparse = TRUE)), "counts")

  # Samples in rows that sum to one, or to a hundred, as files round them.
  p <- matrix(c(0.213, 0.487, 0.3, 0.1155, 0.1045, 0.78), nrow = 2, byrow = TRUE)
  expect_identical(detect_data_type(p), "proportions")
  expect_identical(detect_data_type(round(p * 100, 1)), "proportions")
  expect_identical(detect_data_type(p + c(0.002, -0.002)), "proportions")

  # Anything else that is not whole numbers.
  expect_identical(detect_data_type(p * 7.3), "abundances")
  expect_error(detect_data_type(m(c(1, -1, 2, 3))), "negative values")

  # The default depth: mieco's 10% rule.
  expect_identical(default_depth(c(10, 1000, 1000, 1000)), 1000L)
  expect_identical(default_depth(c(500, 600, 700)), 500L)
  expect_null(default_depth(numeric(0)))
})


test_that("columns' classes and roles are guessed, and only guessed", {

  md <- data.frame(
    check.names = FALSE, stringsAsFactors = FALSE,
    .sample     = paste0("S", 1:12),
    Barcode     = paste0("ACGT", 1:12),
    Run         = rep(c("r1", "r2"), 6),
    Patient     = rep(paste0("P", 1:4), each = 3),
    Day         = rep(c(0, 7, 14), 4),
    Treatment   = rep(c("drug", "placebo", "drug", "placebo"), each = 3),
    `Sample Type` = c(rep("stool", 10), "blank", "blank"),
    Age         = c(30, 41, 52, 63, 30, 41, 52, 63, 30, 41, 52, 63),
    Constant    = "x",
    Lat         = seq(10, 21) )

  cols <- guess_columns(md)
  expect_identical(cols$Barcode, "ignore")        # different in every sample
  expect_identical(cols$Constant, "ignore")       # the same in every sample
  expect_identical(cols$Age, "numeric")
  expect_identical(cols$Treatment, "categorical")
  expect_false(".sample" %in% names(cols))

  roles <- guess_roles(md)
  expect_identical(roles$control, list(column = "Sample Type", levels = "blank"))
  expect_identical(roles$subject, "Patient")
  expect_identical(roles$time, "Day")
  expect_identical(roles$batch, "Run")
  expect_identical(roles$latitude, "Lat")
  expect_identical(roles$group, "Treatment")

  # A column is given one role at most, and nothing is guessed without a reason.
  expect_identical(anyDuplicated(unlist(lapply(roles, function (r) if (is.list(r)) r$column else r))), 0L)
  expect_length(guess_roles(data.frame(.sample = paste0("S", 1:4), x = c(1.5, 2.5, 3.5, 4.5))), 0L)

  # Detected at upload, all four together.
  counts <- matrix(rpois(12 * 5, 50), nrow = 12)
  found  <- detect_project(counts, md)
  expect_identical(found$data_type, "counts")
  expect_identical(found$roles, roles)
  expect_identical(found$columns, cols)
  expect_type(found$depth, "integer")
  expect_null(detect_project(counts / rowSums(counts), md)$depth)
})


test_that("an upload is detected, and waits for the confirmation screen", {

  op <- local_open_project()

  # The seeded example: detected, and nothing confirmed.
  expect_identical(op$BIOM$detected$data_type, "counts")
  expect_identical(unlist(op$BIOM$detected$roles$group), "Body Site")
  expect_length(op$BIOM$stored, 0L)
  expect_false(op$BIOM$state$confirmed)
  # Of the guesses, only the sample groups are in force until confirmed.
  expect_identical(names(op$BIOM$state$roles), "group")
  expect_identical(unlist(op$BIOM$state$roles$group), "Body Site")
  expect_match(op$BIOM$preparation, "rarefied to")

  # The state in force: what was detected, with a default preparation.
  expect_identical(op$BIOM$state$columns$Age, "numeric")
  expect_identical(op$BIOM$state$preparation$depth$depth, op$BIOM$detected$depth)
})


test_that("a project nothing was confirmed for takes the guessed groups, and only them", {

  detected <- list(
    data_type = "counts", depth = 100L,
    columns   = list(Site = "categorical", Patient = "categorical", Age = "numeric"),
    roles     = list(group = "Site", subject = "Patient", control = list(column = "Site", levels = "blank")) )
  expect_identical(state_effective(list(), detected)$roles, list(group = "Site"))

  # An older atima's import, with only its depth stored, is not confirmed either.
  old <- list(preparation = list(depth = list(route = "rarefy", depth = 50L, seed = 0L)))
  expect_identical(state_effective(old, detected)$roles, list(group = "Site"))

  # Confirmed roles, or none ("Skip for now"), are what is in force.
  expect_identical(state_effective(list(confirmed = TRUE, roles = list(group = "Patient")), detected)$roles, list(group = "Patient"))
  expect_length(state_effective(list(confirmed = TRUE, roles = list()), detected)$roles, 0L)

  # No guess, or a guess at a column no longer categorical: no groups.
  expect_length(state_effective(list(), replace(detected, "roles", list(list(subject = "Patient"))))$roles, 0L)
  expect_length(state_effective(list(), utils::modifyList(detected, list(columns = list(Site = "ignore"))))$roles, 0L)
})


test_that("the state route stores what the user confirmed, in the working copy", {

  op <- local_open_project()

  state <- list(
    confirmed = TRUE, data_type = "counts",
    roles = list(group = list("Body Site"), subject = NULL, covariates = list("Age")),
    columns = list(Sex = "ignore", BMI = "categorical"),
    preparation = list(samples = list(`Body Site` = list("Stool", "Saliva")), rank = "Genus",
      depth = list(route = "rarefy", depth = 1000, seed = 3)) )

  resp <- op$post("/api/project/state", list(state = state))
  expect_identical(resp$status, 200L)
  BIOM <- response_json(resp)$BIOM

  expect_true(BIOM$stored$confirmed)
  expect_identical(BIOM$stored$roles$group, list("Body Site"))
  expect_identical(BIOM$stored$roles$covariates, list("Age"))
  expect_null(BIOM$stored$roles$subject)
  expect_identical(BIOM$state$columns$Sex, "ignore")
  expect_identical(BIOM$state$columns$Age, "numeric")             # as detected, where not changed
  expect_identical(BIOM$state$preparation$depth, list(route = "rarefy", depth = 1000L, seed = 3L))
  expect_identical(BIOM$preparation, "Genus \u00b7 Stool and Saliva samples \u00b7 rarefied to 1,000")
  expect_false(BIOM$is_saved)

  # Pages take it from there: the groups' default, the shared preparation.
  # (Ordination: the features, as every beta diversity page; the rest of the shared preparation.)
  schema <- response_json(op$post("/api/page/schema", list(page = "ordination")))$page
  expect_identical(schema$preparation, sub("^Genus", "Features as uploaded", BIOM$preparation))
  expect_identical(response_json(op$post("/api/page/schema", list(page = "stacked-bars")))$page$preparation, BIOM$preparation)
  test <- Filter(function (s) s$name == "test", schema$steps)[[1]]
  expect_identical(Filter(function (p) p$name == "groups", test$params)[[1]]$default, "Body Site")

  # Stored as JSON with the draft.
  draft <- DBI::dbGetQuery(op$DB, "SELECT d.state FROM drafts d JOIN sessions s ON s.draft_id = d.draft_id WHERE s.session_key = ?",
    params = list(op$session$session_key))$state
  expect_identical(jsonlite::fromJSON(draft)$roles$group, "Body Site")

  # "Skip for now": the detected type and no roles, and the screen is not due again.
  resp <- op$post("/api/project/state", list(state = list(confirmed = TRUE, data_type = "counts")))
  BIOM <- response_json(resp)$BIOM
  expect_true(BIOM$stored$confirmed)
  expect_length(BIOM$state$roles, 0L)
  expect_identical(BIOM$state$preparation$depth$route, "rarefy")
})


test_that("a state that does not fit the project is refused, saying why", {

  op <- local_open_project()
  refused <- function (state, pattern) {
    resp <- op$post("/api/project/state", list(state = state))
    expect_identical(resp$status, 400L, info = pattern)
    expect_match(response_json(resp)$error$message, paste0("^Argument 'state' .*", pattern), info = pattern)
  }

  refused(list(color = "red"), "unknown part 'color'")
  refused(list(data_type = "reads"), "data type")
  refused(list(roles = list(mood = "Sex")), "unknown role 'mood'")
  refused(list(roles = list(group = list("Nope"))), "does not have")
  refused(list(roles = list(subject = list("Sex", "Age"))), "one column")
  refused(list(roles = list(control = list(column = "Age", levels = list("1")))), "categorical")
  refused(list(roles = list(control = list(column = "Sex", levels = list("blank")))), "'blank'")
  refused(list(columns = list(Sex = "numeric")), "not numbers")
  refused(list(columns = list(Sex = "color")), "categorical, numeric or ignore")
  refused(list(preparation = list(rank = "Strain")), "rank")
  refused(list(preparation = list(samples = list(Age = list("30")))), "categorical column")
  refused(list(preparation = list(depth = list(route = "rarefy", depth = 10^9))), "no sample has that many")
  refused(list(preparation = list(depth = list(route = "rarefy", depth = 0))), "at least one read")
  refused(list(preparation = list(depth = 1000)), "not a route")
  refused(list(data_type = "proportions", preparation = list(depth = list(route = "rarefy", depth = 100))), "not whole-number counts")

  # Counts are counts only if the values are whole numbers; whole numbers
  # may still be called abundances.
  expect_identical(op$post("/api/project/state", list(state = list(data_type = "abundances")))$status, 200L)
})


test_that("a role cannot name an ignored column, and a role whose column is ignored is not set", {

  # hmp50 with a column of one value, which is detected as one to ignore.
  biom <- withCallingHandlers(rbiom::hmp50$clone(), warning = function (w) {
    if (grepl("native encoding|translated to UTF-8", conditionMessage(w))) invokeRestart("muffleWarning") })
  md <- as.data.frame(biom$metadata)
  md$Cohort <- "Only"
  biom$metadata <- md
  summary <- biom_summary(biom)
  expect_identical(as.character(summary$detected$columns$Cohort), "ignore")

  # Refused when set: on a column ignored as detected, or by the classes
  # the same state gives; a class of the user's that keeps it is enough.
  refused <- function (state, pattern) expect_error(check_state(state, summary), pattern)
  refused(list(roles = list(group = list("Cohort"))), "names a column, 'Cohort', for sample groups that is ignored")
  refused(list(roles = list(group = list("Sex")), columns = list(Sex = "ignore")), "'Sex', for sample groups that is ignored")
  refused(list(roles = list(subject = "Cohort")), "is ignored")
  refused(list(roles = list(control = list(column = "Cohort", levels = list("Only")))), "is ignored")
  expect_identical(check_state(list(roles = list(group = list("Cohort")), columns = list(Cohort = "categorical")), summary)$roles$group, "Cohort")

  # A role stored on a column that is ignored now is not set; a role of
  # several columns keeps the others.
  stored <- list(confirmed = TRUE, roles = list(group = c("Cohort", "Sex"), subject = "Cohort", covariates = "Age"),
                 columns = list(Age = "ignore"))
  state  <- state_effective(stored, summary$detected)
  expect_identical(state$roles, list(group = "Sex"))
  expect_length(state_effective(list(confirmed = TRUE, roles = list(group = "Cohort")), summary$detected)$roles, 0L)
  expect_match(page_unmet(page_def("group-tests"), state_effective(list(confirmed = TRUE, roles = list(group = "Cohort")), summary$detected)), "sample groups")

  # Made to fit a file that makes a role's column one to ignore: cleared,
  # and said so.
  fitted <- state_fit(list(confirmed = TRUE, roles = list(group = list("Cohort", "Sex"), subject = "Cohort")), summary)
  expect_identical(fitted$state$roles, list(group = "Sex"))
  expect_true(any(grepl("'Cohort', is ignored now", fitted$notes, fixed = TRUE)))
  kept <- state_fit(list(confirmed = TRUE, roles = list(subject = "Cohort"), columns = list(Cohort = "categorical")), summary)
  expect_identical(kept$state$roles, list(subject = "Cohort"))
})


test_that("the state is saved with the project, and a copy keeps it", {

  REQ <- local_test_req(auth = "none")
  test_seed(REQ$DB, REQ$CONFIG)
  app <- test_app(REQ)

  resp    <- handle_request(fake_request("POST", "/api/session/init", list()), app)
  session <- session_from(resp)
  post    <- function (path, args = list()) handle_request(fake_request("POST", path, args, session), app)

  post("/api/project/state", list(state = list(confirmed = TRUE, roles = list(group = list("Sex")))))
  resp <- post("/api/project/save_as", list(title = "With roles", description = ""))
  expect_identical(resp$status, 200L)
  BIOM <- response_json(resp)$BIOM
  expect_true(BIOM$is_saved)
  expect_identical(BIOM$state$roles$group, list("Sex"))

  saved <- DBI::dbGetQuery(REQ$DB, "SELECT state FROM projects WHERE title = 'With roles'")$state
  expect_identical(jsonlite::fromJSON(saved)$roles$group, "Sex")
})


test_that("the preparation line says what every result starts from", {

  state <- list(data_type = "counts", roles = list(), preparation = list(samples = list(), rank = NULL, depth = list(route = "as_is")))
  expect_identical(preparation_text(state), "Features as uploaded \u00b7 all samples \u00b7 counts as is")

  state$preparation <- list(samples = list(Site = c("a", "b", "c")), rank = "Phylum", depth = list(route = "rarefy", depth = 12000))
  state$roles$control <- list(column = "Type", levels = "blank")
  expect_identical(preparation_text(state), "Phylum \u00b7 3 values of Site samples \u00b7 negative controls left out \u00b7 rarefied to 12,000")

  state$data_type   <- "proportions"
  state$preparation <- list(depth = list(route = "as_is"))
  expect_match(preparation_text(state), "proportions as is$")
})


test_that("a state is made to fit the file again when the file changes under it", {

  op <- local_open_project()

  state <- list(
    confirmed = TRUE, data_type = "counts",
    roles = list(group = list("Body Site", "Sex"), control = list(column = "Body Site", levels = list("Saliva")), subject = "Sex"),
    columns = list(Age = "categorical", `Body Site` = "categorical"),
    preparation = list(samples = list(`Body Site` = list("Stool", "Saliva")), rank = "Genus",
      depth = list(route = "rarefy", depth = 10000, seed = 2)) )
  expect_identical(op$post("/api/project/state", list(state = state))$status, 200L)

  # New metadata without "Body Site", for the 30 samples with fewest reads.
  md   <- rbiom::hmp50$metadata
  md   <- md[match(names(sort(Matrix::colSums(rbiom::hmp50$counts)))[1:30], md$.sample), c(".sample", "Age", "Sex")]
  csv  <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(md, csv, row.names = FALSE)
  form <- multipart_body(list(component = "metadata", component_file = list(filename = "md.csv", value = read_file_raw(csv))))
  resp <- handle_request(fake_request("POST", "/api/project/upload_component", form$body, op$session, content_type = form$content_type), op$app)
  expect_identical(resp$status, 200L)
  body <- response_json(resp)

  # What named "Body Site" is cleared, and said so; the rest stays.
  stored <- body$BIOM$stored
  expect_identical(stored$roles$group, list("Sex"))
  expect_identical(stored$roles$subject, "Sex")
  expect_null(stored$roles$control)
  expect_length(stored$preparation$samples, 0L)
  expect_identical(stored$preparation$rank, "Genus")
  expect_null(stored$columns$`Body Site`)
  expect_identical(stored$columns$Age, "categorical")
  notes <- unlist(body$notes)
  expect_true(any(grepl("role 'negative controls' named, so that role was cleared", notes, fixed = TRUE)))
  expect_true(any(grepl("values of 'Body Site' the preparation kept samples by", notes, fixed = TRUE)))

  # No sample has 10,000 reads any more: the default depth, with the same seed.
  expect_true(any(grepl("^No sample has 10,000 reads any more, so the analyses now rarefy to ", notes)))
  expect_identical(stored$preparation$depth$depth, body$BIOM$detected$depth)
  expect_identical(stored$preparation$depth$seed, 2L)

  # Pages run with it.
  expect_identical(op$post("/api/page/run", list(page = "ordination", request = list()))$status, 200L)

  # Nothing confirmed stays nothing confirmed.
  expect_identical(state_fit(list(), list())$state, list())
})


test_that("the default depth leaves the control samples out, and follows the control role until a depth is chosen", {

  op   <- local_controls_project()
  file <- controls_biom_file()
  biom <- rbiom::read_biom(file)
  sums <- colSums(as.matrix(biom$counts))
  type <- as.character(biom$metadata[['Sample Type']])[match(names(sums), biom$metadata[['.sample']])]

  # The state in force, to send back as the browser does (a rank of NULL
  # would go out as {}).
  back <- function (BIOM) { s <- BIOM$state; s$preparation$rank <- NULL; s }

  everyone <- default_depth(sums)
  samples  <- default_depth(sums[type != "Blank"])
  expect_gt(samples, everyone)       # the blanks pulled the old default down

  # No control role: the default of every sample.
  BIOM <- r5_set_state(op, list(confirmed = TRUE))
  expect_identical(BIOM$state$preparation$depth$depth, everyone)
  expect_identical(BIOM$detected$depth, everyone)
  expect_null(BIOM$detected$depths_by)                   # the server's own

  # The confirmation screen sends the state in force, the default depth with
  # it; with the control role set, that depth was only shown, so it is not
  # stored, and the default is now the other samples'.
  control <- list(column = "Sample Type", levels = list("Blank"))
  sent    <- back(BIOM)
  sent$roles <- list(control = control)
  BIOM <- r5_set_state(op, sent)
  expect_null(BIOM$stored$preparation$depth)
  expect_identical(BIOM$state$preparation$depth, list(route = "rarefy", depth = samples, seed = 0L))
  expect_match(BIOM$preparation, sprintf("negative controls left out · rarefied to %s (negative controls not counted)", format(samples, big.mark = ",")), fixed = TRUE)

  # Cleared again, it follows back.
  sent <- back(BIOM)
  sent$roles <- json_empty()
  BIOM <- r5_set_state(op, sent)
  expect_identical(BIOM$state$preparation$depth$depth, everyone)
  expect_no_match(BIOM$preparation, "controls")

  # A depth the user chose stays, whatever the roles, and nothing is said.
  sent <- back(BIOM)
  sent$preparation$depth <- list(route = "rarefy", depth = 800L, seed = 0L)
  BIOM <- r5_set_state(op, sent)
  sent <- back(BIOM)
  sent$roles <- list(control = control)
  BIOM <- r5_set_state(op, sent)
  expect_identical(BIOM$state$preparation$depth$depth, 800L)
  expect_match(BIOM$preparation, "rarefied to 800$")

  # A depth stored as the old default (the confirmation screen stored it for
  # every project it confirmed) counts as the default.
  stored <- list(confirmed = TRUE, roles = list(control = list(column = "Sample Type", levels = "Blank")),
                 preparation = list(depth = list(route = "rarefy", depth = everyone, seed = 0L)))
  detected <- memo_get(local({ R <- op$REQ; R$SESSION <- list(bf_id = db_query(op$DB, "SELECT bf_id FROM drafts ORDER BY draft_id DESC LIMIT 1", "TDep1")); R }))$detected
  expect_identical(state_effective(stored, detected)$preparation$depth$depth, samples)
  stored$preparation$depth$seed <- 4L
  expect_identical(state_effective(stored, detected)$preparation$depth$depth, everyone)

  # A depth sent as chosen (the new project's steps, "Rarefy to" in the
  # Preparation dialog) is the user's, even when it is the default: it is
  # stored, is no longer atima's choice, and does not follow the roles.
  stored$preparation$depth <- list(route = "rarefy", depth = everyone, seed = 0L, chosen = TRUE)
  got <- state_effective(stored, detected)
  expect_identical(got$preparation$depth$depth, everyone)
  expect_false(attr(got, "depth_auto"))
  expect_null(page_preparation(page_def("ordination"), got)$depth$chosen)
  sent <- back(BIOM)
  sent$roles <- json_empty()
  sent$preparation$depth <- list(route = "rarefy", depth = everyone, seed = 0L, chosen = TRUE)
  BIOM <- r5_set_state(op, sent)
  expect_identical(BIOM$stored$preparation$depth, list(route = "rarefy", depth = everyone, seed = 0L, chosen = TRUE))
  sent <- back(BIOM)
  sent$roles <- list(control = control)
  BIOM <- r5_set_state(op, sent)
  expect_identical(BIOM$state$preparation$depth$depth, everyone)
  expect_no_match(BIOM$preparation, "negative controls not counted")
  ran <- r5_run(op, "ordination")
  expect_null(ran$auto_prep)                                  # not "selected automatically"

  # The pages that need the controls still have them: Contaminants runs on
  # the counts before rarefying, with the blanks.
  sent <- back(BIOM)
  sent$preparation$depth <- NULL
  BIOM <- r5_set_state(op, sent)
  ran  <- r5_run(op, "contaminants")
  expect_match(ran$preparation, "before rarefying")
  expect_false(any(grepl("left out by rarefying", unlist(c(ran$warnings, ran$prep_warnings)))))
})


test_that("the preparation box: the table the results came from, then what was done to it", {

  counts <- list(data_type = "counts")
  rare   <- list(rank = "Genus", depth = list(route = "rarefy", depth = 1300))
  sizes  <- list(features = 300L, kept = 58L, selected = 100L)

  # Rarefied: its depth, and how many of the samples selected have it.
  expect_identical(preparation_short(rare, counts, sizes), "300 Genera \u00d7 58 Samples\nRarefied to 1,300 (58/100)")
  # The depth atima chose says so.
  expect_identical(preparation_short(rare, counts, sizes, auto = TRUE), "300 Genera \u00d7 58 Samples\nauto: Rarefied to 1,300 (58/100)")
  # Before a run, only what is known exactly.
  expect_identical(preparation_short(rare, counts, list(selected = 100L)), "Genera\nRarefied to 1,300")
  # Not rarefied; other data types; the features as uploaded; one of each.
  expect_identical(preparation_short(list(depth = list(route = "as_is")), counts, list(features = 12345L, kept = 12345L, selected = 12345L)),
                   "12,345 OTUs \u00d7 12,345 Samples\nNot rarefied")
  expect_identical(preparation_short(list(rank = "Phylum"), list(data_type = "proportions"), list(features = 1L, kept = 1L)),
                   "1 Phylum \u00d7 1 Sample\nProportions")
  expect_identical(preparation_short(list(rank = "Order"), list(data_type = "abundances"), list(features = 3L)), "3 Orders\nAbundances")
  expect_identical(rank_plural("Family"), "Families")
  # Huge numbers in millions, so that the lines fit; the tooltip is exact.
  expect_identical(preparation_short(list(depth = list(route = "rarefy", depth = 1300000)), counts,
                                     list(features = 58200L, kept = 2340000, selected = 2500000)),
                   "58,200 OTUs \u00d7 2.3 M Samples\nRarefied to 1.3 M (2.3 M/2.5 M)")
  expect_identical(prep_number(1e6), "1 M")

  # The tooltip: one exact fact a line, who chose it, and what a page uses
  # instead of the project's preparation, and why.
  facts <- preparation_facts(rare, counts, c(sizes, start = 120L), auto = TRUE)
  expect_identical(facts, c("Rank: Genus, 300 features", "Samples used: 58", "Samples selected by the metadata: 100 of 120 (20 left out)",
                            "Rarefied to 1,300 reads, which left out 42 samples",
                            "Depth chosen automatically: the project's default, from the samples' reads"))
  own <- prep_instead("This page models sequencing depth itself", depth = "as_is")
  facts <- preparation_facts(list(depth = list(route = "as_is")), counts, list(kept = 50L), own = own, shared = rare)
  expect_true(all(c("Not rarefied: the counts as they are", "Chosen for this page: This page models sequencing depth itself",
                    "The project's preparation rarefies to 1,300 reads, which this page does not use") %in% facts))
  expect_identical(rank_plural("Subspecies_level_unusually_long"), "Subspecies_level_unusually_longs")
})
