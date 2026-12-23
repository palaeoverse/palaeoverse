### Prepare two small datasets with several edge cases to ensure that
### there are no logic errors.

test_bins <- data.frame(
  bin = 1:5,
  min_ma = c(0, 10, 20, 30, 40),
  max_ma = c(10, 20, 30, 40, 50)
)

test_data <- rbind(
  # Single-bin cases ------------------------------------

  # Falls entirely within bin 1: all methods should agree.
  c("occ1", 2, 8),
  # Range exactly equals bin 2's boundaries so it lands only in bin 2, not the neighbours.
  c("occ2", 10, 20),

  # Two-bin cases ------------------------------------

  # Spans exactly two bins (1 and 2), 50/50 split. Edge cases:
  # - "majority" hits a tie -> which.max picks the first (bin 1)
  # - "mid": midpoint (10) is a bin boundary, so we assign NA and throw a warning
  c("occ3", 5, 15),
  # Spans two bins but unevenly. "majority" clearly picks bin 2, midpoint (14) is within
  # bin 2, so "mid" also bin 2.
  c("occ4", 9, 19),

  # Multi-bin cases ------------------------------------

  # Spans three bins (1, 2, 3). "all" duplicates this row 3 times; "random"/"point" sample
  # across all three.
  c("occ5", 5, 25),
  # Spans the full set of bins (1-5). Min/max sit exactly on the outer edges of the bin range
  c("occ6", 0, 50),

  # Midpoint warning case (relevant to method "mid") ------------------------------------

  # "mid" both assigns bin 1 and emits the "equivalent to a bin boundary" warning - highlights
  # the warning/assignment mismatch.
  c("occ7", 0, 10),

  # Zero-duration (point) occurrence ------------------------------------

  # min_ma == max_ma (single point in time). Special-cased in "point"/"random" (age is just
  # replicated); lands in bin 2.
  c("occ8", 15, 15)
) |>
  as.data.frame()

colnames(test_data) <- c("name", "min_ma", "max_ma")
test_data$min_ma <- as.numeric(test_data$min_ma)
test_data$max_ma <- as.numeric(test_data$max_ma)


test_that("bin_time_mid() works", {
  # occ3's midpoint (10) equals a bin boundary, which triggers a warning and
  # returns an NA assignment
  expect_warning(
    bin_mid <- bin_time_mid(data = test_data, bins = test_bins),
    "equivalent to a bin boundary"
  )
  expect_equal(
    bin_mid,
    data.frame(
      name = c("occ1", "occ2", "occ3", "occ4", "occ5", "occ6", "occ7", "occ8"),
      min_ma = c(2, 10, 5, 9, 5, 0, 0, 15),
      max_ma = c(8, 20, 15, 19, 25, 50, 10, 15),
      id = 1:8,
      n_bins = c(1, 1, 2, 2, 3, 5, 1, 1),
      bin_assignment = c(1, 2, NA, 2, 2, 3, 1, 2),
      bin_midpoint = c(5, 15, NA, 15, 15, 25, 5, 15)
    )
  )
  # Regression test for https://github.com/palaeoverse/palaeoverse/issues/236
  expect_silent(
    bin_time_mid(test_data[5, ], bins = test_bins)
  )
})

test_that("bin_time_majority() works", {
  bin_majority <- bin_time_majority(data = test_data, bins = test_bins)
  # occ3 is a 50/50 tie, resolved to the first bin (bin 1)
  expect_equal(
    bin_majority,
    data.frame(
      name = c("occ1", "occ2", "occ3", "occ4", "occ5", "occ6", "occ7", "occ8"),
      min_ma = c(2, 10, 5, 9, 5, 0, 0, 15),
      max_ma = c(8, 20, 15, 19, 25, 50, 10, 15),
      id = 1:8,
      n_bins = c(1, 1, 2, 2, 3, 5, 1, 1),
      bin_assignment = c(1, 2, 1, 2, 2, 1, 1, 2),
      bin_midpoint = c(5, 15, 5, 15, 15, 5, 5, 15),
      overlap_percentage = c(100, 100, 50, 90, 50, 20, 100, 100)
    )
  )
})

test_that("piping and not piping the first argument give the same result", {
  expect_equal(
    test_data |> bin_time_majority(bins = test_bins),
    bin_time_majority(data = test_data, bins = test_bins)
  )
})

test_that("bin_time_all() works", {
  bin_all <- bin_time_all(data = test_data, bins = test_bins)
  # Occurrences spanning several bins are duplicated, one row per bin
  # fmt: skip
  expect_equal(
    bin_all,
    data.frame(
      name = c(
        "occ1", "occ2", "occ3", "occ3", "occ4", "occ4", "occ5", "occ5", "occ5",
        "occ6", "occ6", "occ6", "occ6", "occ6", "occ7", "occ8"
      ),
      min_ma = c(2, 10, 5, 5, 9, 9, 5, 5, 5, 0, 0, 0, 0, 0, 0, 15),
      max_ma = c(8, 20, 15, 15, 19, 19, 25, 25, 25, 50, 50, 50, 50, 50, 10, 15),
      id = c(1, 2, 3, 3, 4, 4, 5, 5, 5, 6, 6, 6, 6, 6, 7, 8),
      n_bins = c(1, 1, 2, 2, 2, 2, 3, 3, 3, 5, 5, 5, 5, 5, 1, 1),
      bin_assignment = c(1, 2, 1, 2, 1, 2, 1, 2, 3, 1, 2, 3, 4, 5, 1, 2),
      bin_midpoint = c(5, 15, 5, 15, 5, 15, 5, 15, 25, 5, 15, 25, 35, 45, 5, 15)
    )
  )
})

test_that("bin_time_random() works", {
  set.seed(1234)
  bin_random <- bin_time_random(data = test_data, bins = test_bins, reps = 5)

  # The 5 replications are stacked. occ1, occ2, occ7 and occ8 are contained in a
  # single bin so they don't change across replications.
  # fmt: skip
  expect_equal(
    bin_random,
    data.frame(
      name = rep(c("occ1", "occ2", "occ3", "occ4", "occ5", "occ6", "occ7", "occ8"), 5),
      min_ma = rep(c(2, 10, 5, 9, 5, 0, 0, 15), 5),
      max_ma = rep(c(8, 20, 15, 19, 25, 50, 10, 15), 5),
      id = rep(1:8, 5),
      n_bins = rep(c(1, 1, 2, 2, 3, 5, 1, 1), 5),
      rep = rep(1:5, each = 8),
      bin_assignment = c(
        1, 2, 2, 2, 2, 4, 1, 2,
        1, 2, 2, 1, 3, 4, 1, 2,
        1, 2, 2, 1, 2, 4, 1, 2,
        1, 2, 2, 1, 2, 5, 1, 2,
        1, 2, 1, 2, 2, 4, 1, 2
      ),
      bin_midpoint = c(
        5, 15, 15, 15, 15, 35, 5, 15,
        5, 15, 15, 5, 25, 35, 5, 15,
        5, 15, 15, 5, 15, 35, 5, 15,
        5, 15, 15, 5, 15, 45, 5, 15,
        5, 15, 5, 15, 15, 35, 5, 15
      )
    )
  )
})

test_that("bin_time_point() works", {
  set.seed(1234)
  bin_point <- bin_time_point(data = test_data, bins = test_bins, reps = 5)

  expect_type(bin_point$id, "integer")
  expect_type(bin_point$n_bins, "integer")
  expect_type(bin_point$rep, "integer")
  expect_type(bin_point$bin_assignment, "integer")
  expect_type(bin_point$point_estimates, "double")

  # The 5 replications are stacked. occ8 has min_ma == max_ma, so its point
  # estimate is always exactly 15.
  # fmt: skip
  expect_equal(
    bin_point,
    data.frame(
      name = rep(c("occ1", "occ2", "occ3", "occ4", "occ5", "occ6", "occ7", "occ8"), 5),
      min_ma = rep(c(2, 10, 5, 9, 5, 0, 0, 15), 5),
      max_ma = rep(c(8, 20, 15, 19, 25, 50, 10, 15), 5),
      id = rep(1:8, 5),
      n_bins = rep(c(1, 1, 2, 2, 3, 5, 1, 1), 5),
      rep = rep(1:5, each = 8),
      bin_assignment = c(
        1, 2, 1, 2, 1, 3, 1, 2,
        1, 2, 1, 2, 1, 4, 1, 2,
        1, 2, 1, 1, 3, 1, 1, 2,
        1, 2, 1, 2, 1, 4, 1, 2,
        1, 2, 1, 2, 1, 3, 1, 2
      ),
      point_estimates = c(
        3.003, 12.373, 5.995, 18.594, 5.297, 20.191, 9.346, 15,
        4.692, 14.365, 5.478, 16.983, 5.257, 36.999, 9.737, 15,
        6.495, 12.621, 5.633, 9.13, 21.462, 0.958, 3.989, 15,
        4.145, 13.971, 5.577, 10.013, 7.743, 34.025, 9.58, 15,
        4.773, 15.331, 8.758, 12.911, 5.901, 21.013, 9.858, 15
      )
    )
  )
})

test_that("user can pass custom function to bin_time_point()", {
  set.seed(1234)
  bin_point <- bin_time_point(
    test_data,
    bins = test_bins,
    reps = 5,
    fun = dnorm,
    mean = 0.5,
    sd = 0.25
  )

  # fmt: skip
  expect_equal(
    bin_point,
    data.frame(
      name = rep(c("occ1", "occ2", "occ3", "occ4", "occ5", "occ6", "occ7", "occ8"), 5),
      min_ma = rep(c(2, 10, 5, 9, 5, 0, 0, 15), 5),
      max_ma = rep(c(8, 20, 15, 19, 25, 50, 10, 15), 5),
      id = rep(1:8, 5),
      n_bins = rep(c(1, 1, 2, 2, 3, 5, 1, 1), 5),
      rep = rep(1:5, each = 8),
      bin_assignment = c(
        1, 2, 1, 2, 1, 3, 1, 2,
        1, 2, 1, 2, 2, 4, 1, 2,
        1, 2, 1, 2, 3, 4, 1, 2,
        1, 2, 2, 2, 1, 4, 1, 2,
        1, 2, 1, 2, 1, 3, 1, 2
      ),
      point_estimates = c(
        3.003, 12.373, 5.995, 14.027, 5.297, 20.191, 5.195, 15,
        4.692, 14.365, 5.478, 16.983, 19.812, 36.999, 4.884, 15,
        4.746, 12.621, 5.633, 16.404, 21.462, 36.715, 3.989, 15,
        3.812, 13.971, 11.957, 10.013, 7.743, 34.025, 9.58, 15,
        4.773, 15.331, 8.758, 12.911, 5.901, 21.013, 9.858, 15
      )
    )
  )
})

test_that("wrong input for data", {
  # Snapshots are slightly different in older versions of R
  skip_if(getRversion() < "4.3.0")

  # "data" must be a non-empty dataframe and must be provided
  expect_snapshot(bin_time_mid(data = c(50, 20, 10)), error = TRUE)
  expect_snapshot(bin_time_mid(bins = c(50, 20, 10)), error = TRUE)
  expect_snapshot(
    bin_time_mid(data = data.frame(), bins = time_bins()),
    error = TRUE
  )
  expect_snapshot(
    bin_time_mid(data = data.frame(x = 1), bins = c(50, 20, 10)),
    error = TRUE
  )
  expect_snapshot(
    bin_time_mid(data = data.frame(x = 1), bins = data.frame()),
    error = TRUE
  )
  expect_snapshot(
    bin_time_mid(data = data.frame(x = 1), bins = data.frame(x = 1)),
    error = TRUE
  )
  expect_snapshot(
    bin_time_mid(data = test_data, bins = data.frame()),
    error = TRUE
  )
  expect_snapshot(
    bin_time_mid(data = test_data, bins = data.frame(x = 1)),
    error = TRUE
  )

  # dataframe that doesn't have the expected columns
  expect_snapshot(
    bin_time_mid(bins = mtcars, data = data.frame(x = 1)),
    error = TRUE
  )

  # max must be greater than min in bins and data
  data <- data.frame(
    name = c("occ1", "occ2", "occ3"),
    min_ma = c(0, 10, 5),
    max_ma = c(10, 9, 3)
  )
  bins <- data.frame(
    bin = 1:3,
    min_ma = c(0, 8, 10),
    max_ma = c(10, 9, 15)
  )
  expect_snapshot(bin_time_mid(data = data, bins = bins), error = TRUE)

  data <- data.frame(
    name = c("occ1", "occ2", "occ3"),
    min_ma = c(0, 10, 5),
    max_ma = c(10, 11, 13)
  )
  bins <- data.frame(
    bin = 1:3,
    min_ma = c(0, 10, 5),
    max_ma = c(10, 9, 3)
  )
  expect_snapshot(bin_time_mid(data = data, bins = bins), error = TRUE)
})

test_that("wrong input for reps", {
  data <- tetrapods[1:5, ]
  bins <- data.frame(
    bin = 1:54,
    max_ma = seq(10, 540, 10),
    min_ma = seq(0, 530, 10)
  )

  expect_snapshot(
    bin_time_random(data = data, bins = bins, reps = TRUE),
    error = TRUE
  )
  expect_snapshot(
    bin_time_random(data = data, bins = bins, reps = 0),
    error = TRUE
  )
  expect_snapshot(
    bin_time_random(data = data, bins = bins, reps = 1.5),
    error = TRUE
  )
  expect_snapshot(
    bin_time_random(data = data, bins = bins, reps = NA),
    error = TRUE
  )
  expect_snapshot(
    bin_time_point(data = data, bins = bins, reps = 0),
    error = TRUE
  )
})

test_that("wrong input for fun", {
  data <- tetrapods[1:5, ]
  bins <- data.frame(
    bin = 1:54,
    max_ma = seq(10, 540, 10),
    min_ma = seq(0, 530, 10)
  )

  # "fun" must be a function
  expect_snapshot(
    bin_time_point(data = data, bins = bins, fun = NULL),
    error = TRUE
  )
  expect_snapshot(
    bin_time_point(data = data, bins = bins, fun = 1),
    error = TRUE
  )

  # "x" shouldn't be provided
  expect_snapshot(
    bin_time_point(data = data, bins = bins, fun = dnorm, x = 1),
    error = TRUE
  )

  # "test" is an invalid arg
  expect_snapshot(
    bin_time_point(data = data, bins = bins, fun = dnorm, test = 1),
    error = TRUE
  )

  # multiple invalid args
  expect_snapshot(
    bin_time_point(data = data, bins = bins, fun = dnorm, test1 = 1, test2 = 1),
    error = TRUE
  )
})

test_that("errors in data for min and max age", {
  data <- tetrapods[1:5, ]
  bins <- data.frame(
    bin = 1:54,
    max_ma = seq(10, 540, 10),
    min_ma = seq(0, 530, 10)
  )

  # Min age in data cannot be less than min age of bins
  data$min_ma[1] <- -5000
  expect_snapshot(bin_time_mid(data = data, bins = bins), error = TRUE)

  # Max age in data cannot be less than max age of bins
  data$max_ma[1] <- 5000
  expect_snapshot(bin_time_mid(data = data, bins = bins), error = TRUE)

  # Min or max age cannot have missing values
  data$max_ma[1] <- NA
  expect_snapshot(bin_time_mid(data = data, bins = bins), error = TRUE)
})

test_that("bin_time_*() functions error with unnamed args", {
  expect_snapshot(
    bin_time_majority(data = test_data, test_bins),
    error = TRUE
  )
  expect_snapshot(bin_time_majority(data = test_data, test_bins), error = TRUE)

  # Can't pass extra unnamed args
  expect_snapshot(
    bin_time_point(
      test_data,
      bins = test_bins,
      reps = 5,
      fun = dnorm,
      0.5,
      0.25
    ),
    error = TRUE
  )
})

test_that("bin_time() is deprecated but still works", {
  for (method in c("mid", "majority", "all", "random", "point")) {
    fn <- get(paste0("bin_time_", method))
    set.seed(1234)
    if (method == "mid") {
      expect_warning(
        lifecycle::expect_deprecated(
          old <- bin_time(
            test_data,
            bins = test_bins,
            method = method,
            reps = 5
          )
        )
      )
    } else {
      lifecycle::expect_deprecated(
        old <- bin_time(
          data = test_data,
          bins = test_bins,
          method = method,
          reps = 5
        )
      )
    }
    set.seed(1234)
    new <- suppressWarnings(
      if (method %in% c("random", "point")) {
        fn(data = test_data, bins = test_bins, reps = 5)
      } else {
        fn(data = test_data, bins = test_bins)
      }
    )
    expect_equal(old, new)
  }

  # Arguments of `fun` are passed through
  set.seed(1234)
  old <- suppressWarnings(
    bin_time(
      test_data,
      bins = test_bins,
      method = "point",
      reps = 5,
      fun = dnorm,
      mean = 0.5,
      sd = 0.25
    )
  )
  set.seed(1234)
  new <- bin_time_point(
    test_data,
    bins = test_bins,
    reps = 5,
    fun = dnorm,
    mean = 0.5,
    sd = 0.25
  )
  expect_equal(old, new)

  # Default method is "mid"
  expect_equal(
    suppressWarnings(bin_time(data = test_data, bins = test_bins)),
    suppressWarnings(bin_time_mid(data = test_data, bins = test_bins))
  )

  expect_snapshot(
    suppressWarnings(bin_time(
      data = test_data,
      bins = test_bins,
      method = "foo"
    )),
    error = TRUE
  )

  # Input errors are reported from `bin_time()`, not the method it dispatches to
  test_data[["max_ma"]] <- test_data[["max_ma"]] + 1000
  expect_snapshot(bin_time(data = test_data, bins = test_bins), error = TRUE)
})

test_that("bin_time_*() functions inform about overwritten columns", {
  data <- data.frame(min_ma = 2, max_ma = 8)

  # All columns added by the first call are overwritten by the second one.
  expect_no_message(out <- bin_time_mid(data = data, bins = test_bins))
  expect_snapshot(x <- bin_time_mid(data = out, bins = test_bins))

  expect_no_message(out <- bin_time_majority(data = data, bins = test_bins))
  expect_snapshot(x <- bin_time_majority(data = out, bins = test_bins))

  expect_no_message(out <- bin_time_all(data = data, bins = test_bins))
  expect_snapshot(x <- bin_time_all(data = out, bins = test_bins))

  expect_no_message(
    out <- bin_time_random(data = data, bins = test_bins, reps = 2)
  )
  expect_snapshot(x <- bin_time_random(data = out, bins = test_bins, reps = 2))

  expect_no_message(
    out <- bin_time_point(data = data, bins = test_bins, reps = 2)
  )
  expect_snapshot(x <- bin_time_point(data = out, bins = test_bins, reps = 2))

  # The deprecated function only informs once.
  data$id <- "a"
  expect_snapshot(
    x <- suppressWarnings(bin_time(data = data, bins = test_bins))
  )
})
