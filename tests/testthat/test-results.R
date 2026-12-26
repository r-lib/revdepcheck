context("results")

make_rcmdcheck <- function(
  package = "foo",
  version = "1.0.0",
  errors = character(),
  warnings = character(),
  notes = character()
) {
  structure(
    list(
      stdout = "",
      timeout = FALSE,
      status = 0L,
      rversion = "4.6.2",
      platform = "x86_64",
      errors = errors,
      warnings = warnings,
      notes = notes,
      description = paste0("Package: ", package, "\nVersion: ", version),
      package = package,
      version = version,
      cran = TRUE,
      bioc = FALSE,
      checkdir = "",
      test_fail = list(),
      install_out = ""
    ),
    class = "rcmdcheck"
  )
}

test_that("revdep_details prints dependency install errors without failing", {
  tmp <- tempfile("revdepcheck-test-")
  dir.create(file.path(tmp, "revdep"), recursive = TRUE)
  on.exit(
    {
      db_disconnect(tmp)
      unlink(tmp, recursive = TRUE)
    },
    add = TRUE
  )

  writeLines(
    c("Package: mypkg", "Version: 0.1.0"),
    file.path(tmp, "DESCRIPTION")
  )
  db_setup(tmp)

  result <- list(
    stdout = c("Installing dependencies"),
    stderr = c("Missing 1 system package", "pandoc - knitr, rmarkdown"),
    errormsg = "System command R failed"
  )
  for (which in c("old", "new")) {
    db_insert(
      tmp,
      "accessibility",
      version = NULL,
      status = "PREPERROR",
      which = which,
      duration = 1.0,
      starttime = Sys.time(),
      result = unclass(toJSON(result)),
      summary = NULL
    )
  }

  withr::local_options(list(crayon.enabled = FALSE))
  out <- paste(
    capture.output(print(revdep_details(tmp, "accessibility"))),
    collapse = "\n"
  )

  expect_match(out, "accessibility")
  expect_match(out, "Status: ERROR")
  expect_match(out, "<Error before the package check started>")
  expect_match(out, "System command R failed")
  expect_match(out, "pandoc - knitr, rmarkdown")
})

test_that("print.revdepcheck_details handles errors, NULL, mixed checks", {
  withr::local_options(list(crayon.enabled = FALSE))

  err_details <- structure(
    rcmdcheck_error(
      "pkgA",
      old = simpleError("cannot parse check log"),
      new = NULL
    ),
    class = "revdepcheck_details"
  )
  out_err <- paste(capture.output(print(err_details)), collapse = "\n")
  expect_match(out_err, "Status: ERROR")
  expect_match(out_err, "cannot parse check log")
  expect_match(out_err, "<No check results>")

  cloud_err <- rcmdcheck_error(
    "pkgB",
    old = make_rcmdcheck("pkgB", "2.1.0"),
    new = make_rcmdcheck("pkgB", "2.1.0", errors = "checking tests ... ERROR")
  )
  cloud_err$version <- "2.1.0"
  class(cloud_err) <- "revdepcheck_details"
  out_cloud <- paste(capture.output(print(cloud_err)), collapse = "\n")
  expect_match(out_cloud, "pkgB 2.1.0")
  expect_match(out_cloud, "Status: ERROR")
  expect_match(out_cloud, "checking tests ... ERROR")

  na_err <- structure(
    rcmdcheck_error(
      "pkgNA",
      old = list(
        stdout = NA_character_,
        stderr = NA_character_,
        errormsg = NA_character_
      ),
      new = NA_character_
    ),
    class = "revdepcheck_details"
  )
  out_na <- paste(capture.output(print(na_err)), collapse = "\n")
  expect_match(out_na, "Status: ERROR")
  expect_false(grepl("\\bNA\\b", out_na))
  expect_false(grepl("stdout:", out_na, fixed = TRUE))
  expect_false(grepl("stderr:", out_na, fixed = TRUE))
})

test_that("print.revdepcheck_details still prints normal check comparisons", {
  withr::local_options(list(crayon.enabled = FALSE))

  cmp <- try_compare_checks(
    "pkgC",
    make_rcmdcheck("pkgC", "1.0.0"),
    make_rcmdcheck("pkgC", "1.0.0", errors = "checking examples ... ERROR\nBad")
  )
  class(cmp) <- "revdepcheck_details"
  out <- paste(capture.output(print(cmp)), collapse = "\n")

  expect_match(out, "pkgC 1.0.0")
  expect_match(out, "Status: BROKEN")
  expect_match(out, "Newly failing")
})
