# Regression tests for the .PPn output location.
#
# AquaCrop only reads program parameters from PARAM/<project>.PPn. A file
# written anywhere else, or named after something other than the project, is
# ignored without error and the FAO defaults silently apply -- so the default
# path is part of the contract, not a cosmetic detail.

test_that("write_ppn() writes to PARAM/ by default", {
  proj <- withr::local_tempdir()
  withr::local_dir(proj)

  out <- write_ppn(site_name = "wakanda")

  expect_identical(out, file.path("PARAM/", "wakanda.PPn"))
  expect_true(file.exists(file.path(proj, "PARAM", "wakanda.PPn")))
  expect_false(dir.exists(file.path(proj, "SIMUL")))
})

test_that("write_ppn() honours an explicit path and creates it", {
  proj <- withr::local_tempdir()

  out <- write_ppn(
    site_name = "wakanda",
    path      = file.path(proj, "elsewhere")
  )

  expect_true(file.exists(out))
  expect_identical(basename(out), "wakanda.PPn")
})

test_that("write_ppn() overrides only the parameters passed in args", {
  proj <- withr::local_tempdir()

  out <- write_ppn(
    site_name = "wakanda",
    path      = proj,
    args      = list(tmin_default = 15.0)
  )
  lines <- readLines(out)

  expect_match(
    grep("Default minimum temperature", lines, value = TRUE),
    "^\\s*15\\.0"
  )
  # untouched default (28.0) is preserved
  expect_match(
    grep("Default maximum temperature", lines, value = TRUE),
    "^\\s*28\\.0"
  )
})
