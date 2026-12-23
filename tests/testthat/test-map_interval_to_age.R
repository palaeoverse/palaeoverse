test_that("basic behavior works", {
  data <- data.frame(
    early_interval = c("Capitanian", "Induan", "Jurassic"),
    late_interval = c("Capitanian", "Olenekian", "Bartonian")
  )
  expect_equal(
    map_interval_to_age(data, scale = GTS2020),
    data.frame(
      early_interval = c("Capitanian", "Induan", "Jurassic"),
      late_interval = c("Capitanian", "Olenekian", "Bartonian"),
      interval_max_ma = c(265.1, 251.902, 201.3),
      interval_mid_ma = c(262.1, 249.551, 119.505),
      interval_min_ma = c(259.1, 247.2, 37.71)
    )
  )
})

test_that("works with custom column names and custom scales", {
  data <- data.frame(a = c("A", "B"), b = c("A", "C"))
  scale <- data.frame(
    interval_name = c("A", "B", "C"),
    max_ma = c(10, 30, 20),
    min_ma = c(0, 20, 10)
  )
  expect_equal(
    map_interval_to_age(
      data,
      early_interval = "a",
      late_interval = "b",
      scale = scale
    ),
    data.frame(
      a = c("A", "B"),
      b = c("A", "C"),
      interval_max_ma = c(10, 30),
      interval_mid_ma = c(5, 20),
      interval_min_ma = c(0, 10)
    )
  )
})

test_that("intervals of several ranks can be used", {
  # "Pridoli" is both a stage and an epoch in GTS2020, with the same ages.
  data <- data.frame(
    early_interval = c("Pridoli", "Cretaceous"),
    late_interval = c("Pridoli", "Danian")
  )
  expect_equal(
    map_interval_to_age(data, scale = GTS2020),
    data.frame(
      early_interval = c("Pridoli", "Cretaceous"),
      late_interval = c("Pridoli", "Danian"),
      interval_max_ma = c(423, 145),
      interval_mid_ma = c(421.1, 103.3),
      interval_min_ma = c(419.2, 61.6)
    )
  )
})

test_that("missing late intervals are filled with early intervals", {
  data <- data.frame(
    early_interval = c("Danian", "Danian", "Danian"),
    late_interval = c(NA, "", " ")
  )
  expect_no_warning(out <- map_interval_to_age(data, scale = GTS2020))
  expect_equal(
    out,
    data.frame(
      early_interval = c("Danian", "Danian", "Danian"),
      late_interval = c(NA, "", " "),
      interval_max_ma = c(66, 66, 66),
      interval_mid_ma = c(63.8, 63.8, 63.8),
      interval_min_ma = c(61.6, 61.6, 61.6)
    )
  )
})

test_that("missing early intervals give NA without warning", {
  data <- data.frame(
    early_interval = c(NA, ""),
    late_interval = c("Danian", NA)
  )
  expect_no_warning(out <- map_interval_to_age(data, scale = GTS2020))
  expect_equal(
    out,
    data.frame(
      early_interval = c(NA, ""),
      late_interval = c("Danian", NA),
      interval_max_ma = c(NA_real_, NA_real_),
      interval_mid_ma = c(NA_real_, NA_real_),
      interval_min_ma = c(61.6, NA)
    )
  )
})

test_that("intervals not in scale give NA and a warning", {
  data <- data.frame(
    early_interval = c("foo", "Danian"),
    late_interval = c("Danian", "bar")
  )
  expect_snapshot(out <- map_interval_to_age(data, scale = GTS2020))
  expect_equal(
    out,
    data.frame(
      early_interval = c("foo", "Danian"),
      late_interval = c("Danian", "bar"),
      interval_max_ma = c(NA, 66),
      interval_mid_ma = c(NA_real_, NA_real_),
      interval_min_ma = c(61.6, NA)
    )
  )

  # Only the first 3 unknown intervals are reported.
  data <- data.frame(
    early_interval = c("a", "b", "c", "d"),
    late_interval = c("a", "b", "c", "d")
  )
  expect_snapshot(out <- map_interval_to_age(data, scale = GTS2020))
})

test_that("negative ages are forbidden in scale", {
  expect_snapshot(
    map_interval_to_age(
      data.frame(early_interval = "A", late_interval = "A"),
      scale = data.frame(interval_name = "A", max_ma = 0, min_ma = -10)
    ),
    error = TRUE
  )
})

test_that("map_interval_to_age errors with unnamed args", {
  data <- data.frame(early_interval = "Danian", late_interval = "Danian")
  expect_snapshot(map_interval_to_age(data, GTS2020), error = TRUE)
  expect_snapshot(map_interval_to_age(data = data, GTS2020), error = TRUE)
  expect_snapshot(map_interval_to_age(data, GTS2020, "foo"), error = TRUE)
})

test_that("errors on wrong inputs", {
  data <- data.frame(early_interval = "Danian", late_interval = "Danian")
  expect_snapshot(map_interval_to_age(data), error = TRUE)
  expect_snapshot(map_interval_to_age(1, scale = GTS2020), error = TRUE)
  expect_snapshot(
    map_interval_to_age(data, early_interval = "foo", scale = GTS2020),
    error = TRUE
  )
  expect_snapshot(
    map_interval_to_age(
      data.frame(early_interval = 1, late_interval = "Danian"),
      scale = GTS2020
    ),
    error = TRUE
  )
  expect_snapshot(
    map_interval_to_age(data, scale = data.frame(interval_name = "Danian")),
    error = TRUE
  )
  expect_snapshot(
    map_interval_to_age(
      data,
      scale = data.frame(interval_name = NA, max_ma = 66, min_ma = 61.6)
    ),
    error = TRUE
  )
  expect_snapshot(
    map_interval_to_age(
      data,
      scale = data.frame(interval_name = "Danian", max_ma = 1, min_ma = 2)
    ),
    error = TRUE
  )
  expect_snapshot(
    map_interval_to_age(
      data,
      scale = data.frame(
        interval_name = c("Danian", "Danian"),
        max_ma = c(66, 67),
        min_ma = c(61.6, 61.6)
      )
    ),
    error = TRUE
  )
  # Only the first 3 ambiguous intervals are reported.
  expect_snapshot(
    map_interval_to_age(
      data,
      scale = data.frame(
        interval_name = rep(c("a", "b", "c", "d"), each = 2),
        max_ma = rep(c(2, 3), 4),
        min_ma = 1
      )
    ),
    error = TRUE
  )
})
