# Run all tests with both data.frames and tibbles, without changing test files.
#
# testthat loads this file in the test environment, so the functions below mask
# `data.frame()` and `test_that()` in the tests only. Functions of the package
# still use the original `data.frame()`.

# Create a data.frame or a tibble, depending on the environment variable
# PALAEOVERSE_TEST_DF_TYPE ("data.frame" if unset, or "tibble").
#
# Tibbles are converted from data.frames so that arguments such as `row.names`
# and `check.names` are still accepted. Note that tibbles drop row names.
data.frame <- function(...) {
  type <- Sys.getenv("PALAEOVERSE_TEST_DF_TYPE", unset = "data.frame")
  out <- base::data.frame(...)
  switch(
    type,
    "data.frame" = out,
    "tibble" = tibble::as_tibble(out),
    stop("Unknown value for PALAEOVERSE_TEST_DF_TYPE: ", type, call. = FALSE)
  )
}

# Run `code` twice: `data.frame()` creates data.frames in the first run and
# tibbles in the second one.
test_that <- function(desc, code) {
  code <- substitute(code)
  env <- parent.frame()

  old <- Sys.getenv("PALAEOVERSE_TEST_DF_TYPE", unset = NA)
  on.exit(
    if (is.na(old)) {
      Sys.unsetenv("PALAEOVERSE_TEST_DF_TYPE")
    } else {
      Sys.setenv(PALAEOVERSE_TEST_DF_TYPE = old)
    }
  )

  # The description is unchanged here so that existing snapshots remain valid.
  Sys.setenv(PALAEOVERSE_TEST_DF_TYPE = "data.frame")
  eval(bquote(testthat::test_that(.(desc), .(code))), env)

  if (!requireNamespace("tibble", quietly = TRUE)) {
    return(invisible())
  }

  Sys.setenv(PALAEOVERSE_TEST_DF_TYPE = "tibble")
  tibble_env <- list2env(tibble_expectations, parent = env)
  tibble_desc <- paste(desc, "[tibble]")
  eval(bquote(testthat::test_that(.(tibble_desc), .(code))), tibble_env)
}

# Replacements used in the tibble run only. They run the code but don't compare
# the result to the stored snapshots, which are those of the data.frame run.
tibble_expectations <- list(
  # Compare the content only: some functions return a data.frame when given a
  # tibble (or the package datasets, which are data.frames), and tibbles don't
  # have row names.
  expect_equal = function(object, expected, ...) {
    testthat::expect_equal(as_plain_df(object), as_plain_df(expected), ...)
  },
  expect_snapshot = function(x, ..., error = FALSE) {
    code <- substitute(x)
    env <- parent.frame()
    if (error) {
      testthat::expect_error(eval(code, env))
    } else {
      utils::capture.output(
        suppressWarnings(suppressMessages(
          testthat::expect_no_error(print(eval(code, env)))
        ))
      )
    }
    invisible()
  },
  expect_doppelganger = function(title, fig, ...) {
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())
    testthat::expect_no_error(if (is.function(fig)) fig() else print(fig))
    invisible()
  }
)

# Remove the tibble class and row names of data frames, including those stored
# in lists.
as_plain_df <- function(x) {
  if (is.data.frame(x)) {
    class(x) <- setdiff(class(x), c("tbl_df", "tbl"))
    rownames(x) <- NULL
  } else if (is.list(x) && !is.object(x)) {
    x[] <- lapply(x, as_plain_df)
  }
  x
}
