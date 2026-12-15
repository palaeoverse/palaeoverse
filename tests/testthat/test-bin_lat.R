test_that("bin_lat works", {
  # Generate latitudinal bins
  bins <- lat_bins_degrees(size = 10)

  # We don't lose or gain observations
  expect_warning(
    expect_equal(
      nrow(bin_lat(data = tetrapods, bins = bins, lat = "lat")),
      nrow(tetrapods)
    ),
    "Occurrences assigned to upper bin"
  )

  # argument "boundary" works
  bo <- length(which(
    tetrapods[, "lat", drop = TRUE] %in% c(bins$max, bins$min)
  ))
  expect_equal(
    nrow(bin_lat(data = tetrapods, bins = bins, lat = "lat", boundary = TRUE)),
    nrow(tetrapods) + bo
  )
})

test_that("bin_lat errors with unnamed args", {
  bins <- lat_bins_degrees(size = 10)
  expect_snapshot(bin_lat(tetrapods, bins), error = TRUE)
  expect_snapshot(bin_lat(data = tetrapods, bins), error = TRUE)
  expect_snapshot(bin_lat(tetrapods, bins, "lat"), error = TRUE)
  expect_snapshot(bin_lat(tetrapods, bins, lat = "lat"), error = TRUE)
})

test_that("bin_lat error handling", {
  # We modify this data so copy it first
  data <- tetrapods
  # Generate latitudinal bins
  bins <- lat_bins_degrees(size = 10)

  # data and bins should be dataframes
  expect_snapshot(bin_lat(data = 2, bins = bins, lat = "lat"), error = TRUE)
  expect_snapshot(
    bin_lat(data = data, bins = 2, lat = "lat"),
    error = TRUE
  )

  # column "lat" must exist in the data
  expect_snapshot(
    bin_lat(data = data, bins = bins, lat = "plat"),
    error = TRUE
  )

  # columns "bin", "max", and "min" must exist in bins
  for (i in c("bin", "min", "max")) {
    bins2 <- bins
    bins2[[i]] <- NULL
    expect_snapshot(
      bin_lat(data = data, bins = bins2, lat = "lat"),
      error = TRUE
    )
  }

  # lat cannot have missing values
  data$lat[1] <- NA
  expect_snapshot(
    bin_lat(data = data, bins = bins, lat = "lat"),
    error = TRUE
  )

  # lat must be between -90 and 90
  data$lat[1] <- 91
  expect_snapshot(
    bin_lat(data = data, bins = bins, lat = "lat"),
    error = TRUE
  )
})

test_that("bin_lat() works the same with tibbles", {
  skip_if_not_installed("tibble")
  data <- tetrapods[1:100, ]
  bins <- lat_bins_degrees()
  expect_equal(
    bin_lat(
      data = tibble::as_tibble(data),
      bins = tibble::as_tibble(as.data.frame(bins))
    ),
    restore_tibble_class(bin_lat(data = data, bins = bins), was_tibble = TRUE)
  )
})
