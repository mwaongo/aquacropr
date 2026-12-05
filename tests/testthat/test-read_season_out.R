# Regression tests for read_season_out().
#
# The documented contract is that the RunNr column is returned, parsed as an
# integer, and that intermediate = TRUE yields NULL (with a warning) when the
# file holds no 10-daily or monthly rows.

season_fixture <- function(intermediate_rows = FALSE, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  file <- file.path(dir, "testPRMSeason.OUT")

  lines <- c(
    "AquaCrop 7.2 - fixture",
    "",
    "    RunNr     Day1   Month1    Year1     Rain   Y(dry) Y(fresh)",
    "                                           mm   ton/ha   ton/ha"
  )
  if (intermediate_rows) {
    lines <- c(
      lines,
      "    Month        1        4     1976     19.1       -9       -9 test.PRM",
      "    Month        1        5     1976     68.6       -9       -9 test.PRM"
    )
  }
  lines <- c(
    lines,
    "   Tot(1)        1        4     1976    300.4    0.154    0.171 test.PRM",
    "   Tot(2)        1        4     1977    506.1    2.409    2.677 test.PRM"
  )

  writeLines(lines, file)
  file
}

test_that("read_season_out() returns RunNr as an integer column", {
  season <- read_season_out(season_fixture())

  expect_true("RunNr" %in% names(season))
  expect_identical(names(season)[1L], "RunNr")
  expect_type(season$RunNr, "integer")
  expect_identical(season$RunNr, 1:2)
})

test_that("read_season_out() keeps the seasonal columns aligned with RunNr", {
  season <- read_season_out(season_fixture())

  expect_identical(season$Year1, c(1976, 1977))
  expect_identical(season$Y_dry, c(0.154, 2.409))
  expect_identical(season$prm_file, rep("test.PRM", 2L))
})

test_that("read_season_out(intermediate = TRUE) returns both frames", {
  out <- read_season_out(season_fixture(intermediate_rows = TRUE),
                         intermediate = TRUE)

  expect_named(out, c("season", "intermediate"))
  expect_identical(nrow(out$season), 2L)
  expect_identical(nrow(out$intermediate), 2L)
  # Intermediate rows carry no run number, but stay column-aligned
  expect_true(all(is.na(out$intermediate$RunNr)))
  expect_identical(out$intermediate$Month1, c(4, 5))
})

test_that("read_season_out(intermediate = TRUE) warns and returns NULL when absent", {
  file <- season_fixture(intermediate_rows = FALSE)

  expect_warning(
    out <- read_season_out(file, intermediate = TRUE),
    "no, daily|returning NULL"
  )
  expect_null(out$intermediate)
  expect_identical(nrow(out$season), 2L)
})
