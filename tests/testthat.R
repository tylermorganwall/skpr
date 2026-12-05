Sys.setenv("R_TESTS" = "")

library(testthat)
library(shinytest2)

progress_file = Sys.getenv("SKPR_TEST_PROGRESS")
if (nzchar(progress_file)) {
  # Write directly to a file so the runner can see progress even while R buffers
  # its regular test output. Keep testthat's normal results and failure status.
  write_progress = function(event, detail) {
    timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    cat(paste(timestamp, event, detail), "\n", sep = "", file = progress_file, append = TRUE)
  }
  TimingReporter = R6::R6Class(
    "SkprTimingReporter",
    inherit = testthat::Reporter,
    public = list(
      start_file = function(file) write_progress("start file", file),
      start_test = function(context, test) write_progress("start test", test),
      add_result = function(context, test, result) {
        source = result$srcref
        detail = if (length(source)) paste0(test, ":", source[[1L]]) else test
        write_progress("expectation completed", detail)
      },
      end_test = function(context, test) write_progress("end test", test)
    )
  )
  reporter = testthat::MultiReporter$new(list(testthat::CheckReporter$new(), TimingReporter$new()))
  test_check("skpr", reporter = reporter)
} else {
  test_check("skpr")
}
