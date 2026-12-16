test_that("basic behavior works", {
  data <- data.frame(max_ma = c(70, 80, 190), min_ma = c(68, 75, 40))
  expect_equal(
    map_age_to_interval(data, scale = time_bins(rank = "stage")),
    data.frame(
      max_ma = c(70, 80, 190),
      min_ma = c(68, 75, 40),
      early_interval_mapped = c("Maastrichtian", "Campanian", "Pliensbachian"),
      late_interval_mapped = c("Maastrichtian", "Campanian", "Bartonian")
    )
  )
})

test_that("ages on boundaries stay within the age range of the occurrence", {
  data <- data.frame(max_ma = c(66, 0, 541), min_ma = c(66, 0, 541))
  # A minimum age at the base of the scale has no older interval.
  expect_warning(
    out <- map_age_to_interval(data, scale = time_bins(rank = "stage")),
    "1 row of `data` has ages that could not be mapped"
  )
  expect_equal(
    out,
    data.frame(
      max_ma = c(66, 0, 541),
      min_ma = c(66, 0, 541),
      early_interval_mapped = c("Danian", "Meghalayan", "Fortunian"),
      late_interval_mapped = c("Maastrichtian", "Meghalayan", NA)
    )
  )
})

test_that("works with custom column names and custom scales", {
  data <- data.frame(a = c(5, 25), b = c(1, 15))
  scale <- data.frame(
    interval_name = c("A", "B", "C"),
    max_ma = c(10, 30, 20),
    min_ma = c(0, 20, 10)
  )
  expect_equal(
    map_age_to_interval(data, max_ma = "a", min_ma = "b", scale = scale),
    data.frame(
      a = c(5, 25),
      b = c(1, 15),
      early_interval_mapped = c("A", "B"),
      late_interval_mapped = c("A", "C")
    )
  )
})

test_that("ages outside of scale give NA and a warning", {
  data <- data.frame(max_ma = c(600, NA, 70), min_ma = c(0, 1, 68))
  expect_warning(
    out <- map_age_to_interval(data, scale = time_bins(rank = "stage")),
    "1 row of `data` has ages that could not be mapped"
  )
  expect_equal(
    out,
    data.frame(
      max_ma = c(600, NA, 70),
      min_ma = c(0, 1, 68),
      early_interval_mapped = c(NA, NA, "Maastrichtian"),
      late_interval_mapped = c("Meghalayan", "Calabrian", "Maastrichtian")
    )
  )
})

test_that("missing ages give NA without warning", {
  data <- data.frame(max_ma = c(NA, NA, 70), min_ma = c(NA, 68, NA))
  expect_no_warning(
    out <- map_age_to_interval(data, scale = time_bins(rank = "stage"))
  )
  expect_equal(
    out,
    data.frame(
      max_ma = c(NA, NA, 70),
      min_ma = c(NA, 68, NA),
      early_interval_mapped = c(NA, NA, "Maastrichtian"),
      late_interval_mapped = c(NA, "Maastrichtian", NA)
    )
  )
})

test_that("negative ages outside of scale give NA and a warning", {
  data <- data.frame(max_ma = c(-1, 5), min_ma = c(-5, -1))
  expect_warning(
    out <- map_age_to_interval(data, scale = time_bins(rank = "stage")),
    "2 rows of `data` have ages that could not be mapped"
  )
  expect_equal(
    out,
    data.frame(
      max_ma = c(-1, 5),
      min_ma = c(-5, -1),
      early_interval_mapped = c(NA, "Zanclean"),
      late_interval_mapped = c(NA_character_, NA_character_)
    )
  )
})

test_that("negative ages work with a scale that has negative values", {
  data <- data.frame(max_ma = c(-2, 5, 0), min_ma = c(-8, -3, 0))
  scale <- data.frame(
    interval_name = c("A", "B"),
    max_ma = c(0, 10),
    min_ma = c(-10, 0)
  )
  expect_equal(
    map_age_to_interval(data, scale = scale),
    data.frame(
      max_ma = c(-2, 5, 0),
      min_ma = c(-8, -3, 0),
      early_interval_mapped = c("A", "B", "A"),
      late_interval_mapped = c("A", "A", "B")
    )
  )
})

test_that("map_age_to_interval errors with unnamed args", {
  data <- data.frame(max_ma = 70, min_ma = 68)
  expect_snapshot(map_age_to_interval(data, stages), error = TRUE)
  expect_snapshot(map_age_to_interval(data = data, stages), error = TRUE)
  expect_snapshot(map_age_to_interval(data, stages, "foo"), error = TRUE)
})

test_that("errors on wrong inputs", {
  data <- data.frame(max_ma = 70, min_ma = 68)
  expect_snapshot(map_age_to_interval(data), error = TRUE)
  expect_snapshot(
    map_age_to_interval(1, scale = time_bins(rank = "stage")),
    error = TRUE
  )
  expect_snapshot(
    map_age_to_interval(
      data,
      max_ma = "foo",
      scale = time_bins(rank = "stage")
    ),
    error = TRUE
  )
  expect_snapshot(
    map_age_to_interval(
      data.frame(max_ma = "a", min_ma = 1),
      scale = time_bins(rank = "stage")
    ),
    error = TRUE
  )
  expect_snapshot(
    map_age_to_interval(
      data.frame(max_ma = 1, min_ma = "a"),
      scale = time_bins(rank = "stage")
    ),
    error = TRUE
  )
  expect_snapshot(
    map_age_to_interval(
      data.frame(max_ma = 1, min_ma = 2),
      scale = time_bins(rank = "stage")
    ),
    error = TRUE
  )
  expect_snapshot(map_age_to_interval(data, scale = GTS2020), error = TRUE)
  expect_snapshot(
    map_age_to_interval(
      data,
      scale = data.frame(interval_name = "A", max_ma = NA_real_, min_ma = 0)
    ),
    error = TRUE
  )
  expect_snapshot(
    map_age_to_interval(
      data,
      scale = data.frame(interval_name = "A", max_ma = 100, min_ma = NA_real_)
    ),
    error = TRUE
  )
})
