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

test_that("bin_lat() uses info set in as_palaeoverse()", {
  bins <- lat_bins_degrees(size = 10)

  dat <- tetrapods
  names(dat)[names(dat) == "lat"] <- "my_lat"

  # before as_palaeoverse(), error because we would need lat = "my_lat"
  expect_snapshot(
    bin_lat(data = dat, bins = bins),
    error = TRUE
  )

  # after as_palaeoverse(), bin_lat() knows that it needs to check whether
  # the data has an attribute for latitude
  dat <- as_palaeoverse(dat, lat = "my_lat", lng = "lng")
  expect_warning(
    expect_no_error(bin_lat(data = dat, bins = bins)),
    "Occurrences assigned to upper bin"
  )

  # even if the attribute is set, we prefer explicitly passed values (leading
  # to an error here)
  expect_snapshot(
    bin_lat(data = dat, bins = bins, lat = "another_lat"),
    error = TRUE
  )

  # If the attribute stored in the data disappeared then bin_lat() cannot
  # recover it
  attr(dat, "palaeoverse_lat") <- NULL
  expect_snapshot(
    bin_lat(data = dat, bins = bins),
    error = TRUE
  )
})

test_that("bin_lat() informs about overwritten columns", {
  bins <- lat_bins_degrees(size = 10)
  data <- data.frame(lat = c(5, 15), lat_bin = "a", lat_mid = "b")

  expect_message(
    out <- bin_lat(data = data, bins = bins),
    'Overwriting columns "lat_bin" and "lat_mid".',
    fixed = TRUE
  )
  expect_equal(out$lat_mid, c(5, 15))
  expect_no_message(bin_lat(data = data["lat"], bins = bins))
})
