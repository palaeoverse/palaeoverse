test_that("tax_range_space_lat() works", {
  data <- data.frame(
    genus = c("A", "A", "A", "A", "B", "B", "C"),
    lng = c(0, 10, 10, 0, 30, 40, 100),
    lat = c(0, 0, 10, 10, 45, 50, -10)
  )
  out <- tax_range_space_lat(data)

  expect_equal(
    out,
    data.frame(
      taxon = c("A", "B", "C"),
      taxon_id = 1:3,
      max_lat = c(10, 50, -10),
      min_lat = c(0, 45, -10),
      range_lat = c(10, 5, 0)
    )
  )

  # There is one row per unique taxon
  # jarl-ignore expect_length: would be less readable to use expect_length in this case
  expect_equal(
    nrow(out),
    length(unique(data$genus))
  )

  # input checks
  expect_snapshot(tax_range_space_lat(data = data.frame()), error = TRUE)
  expect_snapshot(tax_range_space_lat(data = data.frame(x = 1)), error = TRUE)
  expect_snapshot(tax_range_space_lat(data = NA), error = TRUE)
  expect_snapshot(tax_range_space_lat(data = "a"), error = TRUE)
})

test_that("tax_range_space_con() works", {
  data <- data.frame(
    genus = c("A", "A", "A", "A", "B", "B", "C"),
    lng = c(0, 10, 10, 0, 30, 40, 100),
    lat = c(0, 0, 10, 10, 45, 50, -10)
  )
  expect_equal(
    tax_range_space_con(data),
    data.frame(
      taxon = c("A", "B", "C"),
      taxon_id = 1:3,
      area = c(1227877.192, 0, 0),
      row.names = c(1L, 5L, 7L)
    )
  )

  # input checks
  expect_snapshot(tax_range_space_con(data = data.frame()), error = TRUE)
  expect_snapshot(tax_range_space_con(data = data.frame(x = 1)), error = TRUE)
  expect_snapshot(tax_range_space_con(data = NA), error = TRUE)
  expect_snapshot(tax_range_space_con(data = "a"), error = TRUE)
})

test_that("tax_range_space_gcd() works", {
  data <- data.frame(
    genus = c("A", "A", "A", "A", "B", "B", "C"),
    lng = c(0, 10, 10, 0, 30, 40, 100),
    lat = c(0, 0, 10, 10, 45, 50, -10)
  )
  expect_equal(
    tax_range_space_gcd(data),
    data.frame(
      taxon = c("A", "B", "C"),
      taxon_id = 1:3,
      gcd = c(1570.278, 934.333, 0),
      row.names = c(1L, 3L, 5L)
    )
  )

  # input checks
  expect_snapshot(tax_range_space_gcd(data = data.frame()), error = TRUE)
  expect_snapshot(tax_range_space_gcd(data = data.frame(x = 1)), error = TRUE)
  expect_snapshot(tax_range_space_gcd(data = NA), error = TRUE)
  expect_snapshot(tax_range_space_gcd(data = "a"), error = TRUE)
})

test_that("tax_range_space_occ() works", {
  data <- data.frame(
    genus = c("A", "A", "A", "A", "B", "B", "C"),
    lng = c(0, 10, 10, 0, 30, 40, 100),
    lat = c(0, 0, 10, 10, 45, 50, -10)
  )
  expect_equal(
    tax_range_space_occ(data),
    data.frame(
      taxon = c("A", "B", "C"),
      taxon_id = c(1, 2, 3),
      n_cells = c(4L, 2L, 1L),
      proportional_occ = c(0.571, 0.286, 0.143),
      spacing = 103.595444
    )
  )
  expect_snapshot(tax_range_space_occ(data = data.frame()), error = TRUE)
  expect_snapshot(tax_range_space_occ(data = data.frame(x = 1)), error = TRUE)
  expect_snapshot(tax_range_space_occ(data = NA), error = TRUE)
  expect_snapshot(tax_range_space_occ(data = "a"), error = TRUE)
})

test_that("piping and not piping the first argument give the same result", {
  data <- data.frame(
    genus = c("A", "A", "A", "A", "B", "B", "C"),
    lng = c(0, 10, 10, 0, 30, 40, 100),
    lat = c(0, 0, 10, 10, 45, 50, -10)
  )
  expect_equal(
    data |> tax_range_space_lat(name = "genus"),
    tax_range_space_lat(data, name = "genus")
  )
})

test_that("tax_range_space_*() functions error with unnamed args", {
  data <- data.frame(
    genus = c("A", "A", "B"),
    lng = c(0, 10, 30),
    lat = c(0, 0, 45)
  )
  expect_snapshot(tax_range_space_lat(data, "genus"), error = TRUE)
  expect_snapshot(tax_range_space_lat(data, "genus", "lng"), error = TRUE)
  expect_snapshot(
    tax_range_space_lat(data, "genus", lng = "lng"),
    error = TRUE
  )
})

test_that("argument 'name' works", {
  data <- data.frame(
    species = c("A", "A", "A", "A", "B", "B", "C"),
    lng = c(0, 10, 10, 0, 30, 40, 100),
    lat = c(0, 0, 10, 10, 45, 50, -10)
  )

  expect_equal(
    tax_range_space_lat(data, name = "species"),
    data.frame(
      taxon = c("A", "B", "C"),
      taxon_id = 1:3,
      max_lat = c(10, 50, -10),
      min_lat = c(0, 45, -10),
      range_lat = c(10, 5, 0)
    )
  )

  # input checks
  expect_snapshot(
    tax_range_space_lat(data = data, name = "nonexistent"),
    error = TRUE
  )
  nadf <- data
  nadf$genus[1] <- NA
  expect_snapshot(
    tax_range_space_lat(data = nadf, name = "genus"),
    error = TRUE
  )
  emptydf <- data
  emptydf$genus[1] <- ""
  expect_snapshot(
    tax_range_space(data = emptydf, name = "genus"),
    error = TRUE
  )
  emptydf$genus[1] <- "    "
  expect_snapshot(
    tax_range_space(data = emptydf, name = "genus"),
    error = TRUE
  )
  emptydf$genus <- "    a"
  expect_equal(
    tax_range_space(data = emptydf, name = "genus"),
    data.frame(
      taxon = "    a",
      taxon_id = 1,
      max_lat = 50,
      min_lat = -10,
      range_lat = 60
    )
  )
})

test_that("argument 'lng' works", {
  data <- data.frame(
    genus = c("A", "A", "A", "A", "B", "B", "C"),
    p_lng = c(0, 10, 10, 0, 30, 40, 100),
    lat = c(0, 0, 10, 10, 45, 50, -10)
  )

  expect_equal(
    tax_range_space_lat(data, lng = "p_lng"),
    data.frame(
      taxon = c("A", "B", "C"),
      taxon_id = 1:3,
      max_lat = c(10, 50, -10),
      min_lat = c(0, 45, -10),
      range_lat = c(10, 5, 0)
    )
  )

  # input checks
  expect_snapshot(
    tax_range_space_lat(data, lng = "nonexistent"),
    error = TRUE
  )
  # the "lng" column must be numeric
  chardf <- data.frame(genus = "a", lng = "10", lat = 10)
  expect_snapshot(
    tax_range_space_lat(chardf),
    error = TRUE
  )
  # the "lng" column must not contain NA values
  nadf <- data.frame(genus = c("a", "b"), lng = c(10, NA), lat = 10)
  expect_snapshot(
    tax_range_space_lat(nadf),
    error = TRUE
  )
})

test_that("argument 'lat' works", {
  data <- data.frame(
    genus = c("A", "A", "A", "A", "B", "B", "C"),
    lng = c(0, 10, 10, 0, 30, 40, 100),
    p_lat = c(0, 0, 10, 10, 45, 50, -10)
  )

  expect_equal(
    tax_range_space_lat(data, lat = "p_lat"),
    data.frame(
      taxon = c("A", "B", "C"),
      taxon_id = 1:3,
      max_lat = c(10, 50, -10),
      min_lat = c(0, 45, -10),
      range_lat = c(10, 5, 0)
    )
  )

  # input checks
  expect_snapshot(
    tax_range_space_lat(data, lat = "nonexistent"),
    error = TRUE
  )
  # the "lat" column must be numeric
  chardf <- data.frame(genus = "a", lat = "10", lng = 10)
  expect_snapshot(
    tax_range_space_lat(chardf),
    error = TRUE
  )
  # the "lat" column must not contain NA values
  nadf <- data.frame(genus = c("a", "b"), lat = c(10, NA), lng = 10)
  expect_snapshot(
    tax_range_space_lat(nadf),
    error = TRUE
  )
})

test_that("argument 'spacing' works", {
  data <- data.frame(
    genus = c("A", "A", "A", "A", "B", "B", "C"),
    lng = c(0, 10, 10, 0, 30, 40, 100),
    lat = c(0, 0, 10, 10, 45, 50, -10)
  )

  small <- tax_range_space_occ(data, spacing = 100)
  large <- tax_range_space_occ(data, spacing = 500)

  expect_true(unique(large$spacing) > unique(small$spacing))
  expect_length(unique(small$spacing), 1L)

  # input checks
  expect_snapshot(tax_range_space_occ(data, spacing = "a"), error = TRUE)
  expect_snapshot(
    tax_range_space_occ(data, spacing = numeric(0)),
    error = TRUE
  )
  expect_snapshot(tax_range_space_occ(data, spacing = NA), error = TRUE)
  expect_snapshot(tax_range_space_occ(data, spacing = 1:2), error = TRUE)
})

test_that("argument 'coords' works", {
  data <- data.frame(
    genus = c("A", "A", "A", "A", "B", "B", "C"),
    lng = c(0, 10, 10, 0, 30, 40, 100),
    lat = c(0, 0, 10, 10, 45, 50, -10)
  )
  expect_equal(
    tax_range_space_con(data, coords = TRUE),
    data.frame(
      taxon = rep(c("A", "B", "C"), c(4L, 2L, 1L)),
      taxon_id = rep(1:3, c(4L, 2L, 1L)),
      lng = c(10, 0, 0, 10, 30, 40, 100),
      lat = c(0, 0, 10, 10, 45, 50, -10),
      area = rep(c(1227877.192, 0), 4:3)
    )
  )

  # For tax_range_space_gcd(), coords = TRUE returns the coordinates of the two
  # most distant points
  expect_equal(
    tax_range_space_gcd(data, coords = TRUE),
    data.frame(
      taxon = rep(c("A", "B", "C"), each = 2L),
      taxon_id = rep(1:3, each = 2L),
      lng = c(10, 0, 40, 30, 100, 100),
      lat = c(10, 0, 50, 45, -10, -10),
      gcd = rep(c(1570.278, 934.333, 0), each = 2L)
    )
  )

  # input checks
  expect_snapshot(tax_range_space_gcd(data, coords = "a"), error = TRUE)
  expect_snapshot(
    tax_range_space_gcd(data, coords = logical(0)),
    error = TRUE
  )
  expect_snapshot(tax_range_space_gcd(data, coords = NA), error = TRUE)
})

test_that("'gcd' and 'con' methods work with coords = FALSE and custom coords column names", {
  data <- data.frame(
    genus = c("A", "A", "A", "A", "B", "B", "C"),
    my_lng = c(0, 10, 10, 0, 30, 40, 100),
    my_lat = c(0, 0, 10, 10, 45, 50, -10)
  )
  expect_equal(
    tax_range_space_con(data, lng = "my_lng", lat = "my_lat"),
    data.frame(
      taxon = c("A", "B", "C"),
      taxon_id = 1:3,
      area = c(1227877.192, 0, 0),
      row.names = c(1L, 5L, 7L)
    )
  )
  expect_equal(
    tax_range_space_gcd(data, lng = "my_lng", lat = "my_lat"),
    data.frame(
      taxon = c("A", "B", "C"),
      taxon_id = 1:3,
      gcd = c(1570.278, 934.333, 0),
      row.names = c(1L, 3L, 5L)
    )
  )
})

test_that("tax_range_space() is deprecated but still works", {
  data <- data.frame(
    genus = c("A", "A", "A", "A", "B", "B", "C"),
    lng = c(0, 10, 10, 0, 30, 40, 100),
    lat = c(0, 0, 10, 10, 45, 50, -10)
  )

  for (method in c("con", "lat", "gcd", "occ")) {
    fn <- get(paste0("tax_range_space_", method))
    lifecycle::expect_deprecated(
      old <- tax_range_space(data, method = method)
    )
    expect_equal(old, fn(data))
  }

  # Method-specific arguments are passed through
  expect_equal(
    suppressWarnings(tax_range_space(data, method = "con", coords = TRUE)),
    tax_range_space_con(data, coords = TRUE)
  )
  expect_equal(
    suppressWarnings(tax_range_space(data, method = "gcd", coords = TRUE)),
    tax_range_space_gcd(data, coords = TRUE)
  )
  expect_equal(
    suppressWarnings(tax_range_space(data, method = "occ", spacing = 500)),
    tax_range_space_occ(data, spacing = 500)
  )

  # Default method is "lat"
  expect_equal(
    suppressWarnings(tax_range_space(data)),
    tax_range_space_lat(data)
  )

  # input checks
  expect_snapshot(
    suppressWarnings(tax_range_space(data, method = c("gcd", "occ"))),
    error = TRUE
  )
  expect_snapshot(
    suppressWarnings(tax_range_space(data, method = "test")),
    error = TRUE
  )
  expect_snapshot(
    suppressWarnings(tax_range_space(data, method = character(0))),
    error = TRUE
  )
  expect_snapshot(
    suppressWarnings(tax_range_space(data, method = NA)),
    error = TRUE
  )
  expect_snapshot(
    suppressWarnings(tax_range_space(data, method = 1)),
    error = TRUE
  )

  # Input errors are reported from `tax_range_space()`, not the method it
  # dispatches to
  data$lat[1] <- 100
  expect_snapshot(tax_range_space(data), error = TRUE)
})
