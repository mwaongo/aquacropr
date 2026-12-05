# write_sim() builds its output path the way the other writers do.
#
# The default path already ends in "/", so composing it with file.path()
# produced "SIMUL//AggregationResults.SIM". The file landed in the right
# place, but the returned path -- which is documented and meant to be
# reused -- carried the doubled separator.

test_that("write_sim() returns a clean path, slash or no slash", {
  withr::local_dir(withr::local_tempdir())

  expect_identical(write_sim(code = 0), "SIMUL/AggregationResults.SIM")
  expect_identical(
    write_sim(code = 0, path = "SIMUL"),
    "SIMUL/AggregationResults.SIM"
  )
  expect_identical(
    write_sim(code = c(1, 2), what = "DailyResults"),
    "SIMUL/DailyResults.SIM"
  )
  expect_true(file.exists("SIMUL/AggregationResults.SIM"))
  expect_true(file.exists("SIMUL/DailyResults.SIM"))
})

test_that("write_sim() honours eol, including the \"unix\" synonym", {
  withr::local_dir(withr::local_tempdir())

  has_cr <- function(f) {
    any(readBin(f, "raw", file.size(f)) == as.raw(13L))
  }

  expect_true(has_cr(write_sim(code = 0, path = "w/", eol = "windows")))
  expect_false(has_cr(write_sim(code = 0, path = "u/", eol = "unix")))
  expect_false(has_cr(write_sim(code = 0, path = "l/", eol = "linux")))
})
