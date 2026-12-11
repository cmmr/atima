# A person's preferences (R/prefs.R): kept with the account, there in a
# new session, nobody else's, and checked.

test_that("a preference set in one session is there in the next of the same person, and nobody else's", {

  op <- local_open_project()
  expect_identical(response_json(op$post("/api/prefs/set", list(key = "plot_size", value = list(w = 336, h = 276, z = 0.6))))$prefs$plot_size,
                   list(w = 336L, h = 276L, z = 0.6))
  expect_identical(op$post("/api/prefs/set", list(key = "download", value = list(format = "tiff", dpi = 600)))$status, 200L)
  expect_identical(op$post("/api/prefs/set", list(key = "ask_roles", value = "never"))$status, 200L)

  # A new session of the same person (the same sign-in token) starts with them.
  user <- db_query(op$DB, "SELECT user_id FROM sessions WHERE session_key = ?", "TP1", list(op$session$session_key))
  resp <- handle_request(fake_request("POST", "/api/session/init", list(), list(auth_token = op$session$auth_token)), op$app)
  prefs <- response_json(resp)$PREFS
  expect_identical(prefs$download, list(format = "tiff", dpi = 600L))
  expect_identical(prefs$ask_roles, "never")
  expect_identical(prefs$plot_size$w, 336L)

  # Another person has none of them.
  other <- add_test_user(op$DB, "Someone else")
  expect_length(prefs_of(op$DB, other), 0)
  expect_identical(as.character(toJSON(prefs_of(op$DB, other))), "{}")
  expect_length(prefs_of(op$DB, user), 3)

  # null takes one away.
  expect_null(response_json(op$post("/api/prefs/set", list(key = "ask_roles", value = NULL)))$prefs$ask_roles)
})


test_that("a preference that is not one, or a value out of its range, is refused; a bad one kept is left out", {

  op <- local_open_project()
  bad <- list(
    list(key = "colour", value = "red"),
    list(key = "plot_size", value = list(w = 20, h = 200)),
    list(key = "plot_size", value = list(w = 400, h = 300, z = 9)),
    list(key = "download", value = list(format = "gif")),
    list(key = "download", value = list(format = "png", dpi = 72)),
    list(key = "ask_roles", value = "sometimes"),
    list(key = "recent_rows", value = 40),
    list(key = "last_plot", value = list(`../x` = "a/b")),
    list(key = "export", value = "<script>") )
  for (b in bad) expect_identical(op$post("/api/prefs/set", b)$status, 400L, info = b$key)

  # A row written past the rules (an older atima, a hand edit) is not sent.
  user <- db_query(op$DB, "SELECT user_id FROM sessions WHERE session_key = ?", "TP2", list(op$session$session_key))
  db_query(op$DB, "INSERT INTO user_prefs (user_id, key, value) VALUES (?, 'recent_rows', '99'), (?, 'nonsense', '1')", "TP3", list(user, user))
  expect_length(prefs_of(op$DB, user), 0)
})
