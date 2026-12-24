# Keep the server log out of the test output. Tests that look at the log
# point `atima.log` at a file of their own.
withr::local_options(atima.log = nullfile(), .local_envir = testthat::teardown_env())


# The least work bcrypt does: tests make and check many passwords.
testthat::local_mocked_bindings(password_rounds = 4L, .package = "atima", .env = testthat::teardown_env())


# Jobs of the tests' own (`test_job_function()`), run in this process.
testthat::local_mocked_bindings(job_function = test_job_function(), .package = "atima", .env = testthat::teardown_env())
