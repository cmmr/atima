library(testthat)
library(atima)

# Besides the result at the end, say which test starts, so that the output of
# a run that was cut short (`R CMD check` shows its last lines) says where.
LocationReporter$set("public", "add_result", function (context, test, result) NULL, overwrite = TRUE)
LocationReporter$set("public", "end_test",   function (context, test) NULL, overwrite = TRUE)

test_check("atima", reporter = MultiReporter$new(reporters = list(CheckReporter$new(), LocationReporter$new())))
