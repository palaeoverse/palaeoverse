test_that("as_palaeoverse() works if some arguments are not provided", {
  dat <- data.frame(lat = 1, long = 2)

  out <- as_palaeoverse(dat)
  expect_equal(out, dat, ignore_attr = TRUE)
  expect_s3_class(out, "palaeoverse_data")

  out <- as_palaeoverse(dat, lat = "lat")
  expect_equal(out, dat, ignore_attr = TRUE)
  expect_s3_class(out, "palaeoverse_data")
  expect_equal(attr(out, "palaeoverse_lat"), "lat")
  expect_null(attr(out, "palaeoverse_lng"))
})

test_that("as_palaeoverse() uses provided values", {
  dat <- data.frame(my_lat = 1, my_lng = 2)
  dat2 <- as_palaeoverse(dat, lat = "my_lat", lng = "my_lng")

  expect_equal(attr(dat2, "palaeoverse_lat"), "my_lat")
  expect_equal(attr(dat2, "palaeoverse_lng"), "my_lng")
})

test_that("as_palaeoverse() errors if provided values don't exist in the data", {
  dat <- data.frame(lat = 1, long = 2)
  expect_snapshot(as_palaeoverse(dat, lat = "foo", lng = "long"), error = TRUE)
  expect_snapshot(as_palaeoverse(dat, lat = "lat", lng = "foo"), error = TRUE)
})

test_that("calling as_palaeoverse() several times works", {
  dat <- data.frame(lat = 1, lng = 2)
  dat <- as_palaeoverse(dat, lat = "lat", lng = "lng")

  names(dat) <- c("lat2", "lon2")
  expect_message(
    dat <- as_palaeoverse(dat, lat = "lat2", lng = "lon2"),
    "Overwriting attributes"
  )

  # jarl-ignore expect_s3_class: we want to test that "palaeoverse_data" is not
  # duplicated, which wouldn't be possible with expect_s3_class().
  expect_equal(class(dat), c("palaeoverse_data", "data.frame"))

  expect_equal(attr(dat, "palaeoverse_lat"), "lat2")
  expect_equal(attr(dat, "palaeoverse_lng"), "lon2")
})

test_that("as_palaeoverse() custom print method works", {
  dat <- data.frame(lat = 1, long = 2)
  dat2 <- as_palaeoverse(dat, lat = "lat", lng = "long")
  expect_snapshot(dat2)

  dat <- data.frame(lat = 1, lng = 2)
  dat2 <- as_palaeoverse(dat, lat = "lat", lng = "lng")
  expect_snapshot(dat2)

  # We don't overwrite other printing methods, we just print our attributes on
  # top of them.
  skip_if_not_installed("tibble")

  dat <- tibble::tibble(lat = 1, lng = 2)
  dat2 <- as_palaeoverse(dat, lat = "lat", lng = "lng")
  expect_snapshot(dat2)
})

test_that("consecutive as_palaeoverse() work correctly", {
  dat <- data.frame(lat = 1, long = 2)
  dat <- as_palaeoverse(dat, lat = "lat", lng = "long")
  expect_equal(attr(dat, "palaeoverse_lat"), "lat")
  expect_equal(attr(dat, "palaeoverse_lng"), "long")

  # Can overwrite an attribute previously set
  names(dat)[names(dat) == "lat"] <- "my_lat"
  expect_message(
    dat <- as_palaeoverse(dat, lat = "my_lat", lng = "long"),
    "Overwriting attribute"
  )
  expect_equal(attr(dat, "palaeoverse_lat"), "my_lat")
  expect_equal(attr(dat, "palaeoverse_lng"), "long")
})

test_that("as_palaeoverse() informs about overwritten attributes", {
  dat <- data.frame(lat = 1, lng = 2, lat2 = 3, lng2 = 4)
  dat <- as_palaeoverse(dat, lat = "lat", lng = "lng")

  # Only changed values are reported
  expect_snapshot(dat2 <- as_palaeoverse(dat, lat = "lat2", lng = "lng"))
  expect_equal(attr(dat2, "palaeoverse_lat"), "lat2")
  expect_equal(attr(dat2, "palaeoverse_lng"), "lng")

  expect_snapshot(dat2 <- as_palaeoverse(dat, lat = "lat2", lng = "lng2"))
  expect_equal(attr(dat2, "palaeoverse_lat"), "lat2")
  expect_equal(attr(dat2, "palaeoverse_lng"), "lng2")

  # Attributes not passed in the new call are kept
  expect_silent(dat2 <- as_palaeoverse(dat, lat = "lat"))
  expect_equal(attr(dat2, "palaeoverse_lng"), "lng")

  # Setting an attribute for the first time or with the same value is silent
  dat <- data.frame(lat = 1, lng = 2)
  dat <- as_palaeoverse(dat, lat = "lat")
  expect_silent(as_palaeoverse(dat, lat = "lat", lng = "lng"))
})

test_that("args must be named", {
  dat <- data.frame(lat = 1, long = 2)
  expect_snapshot(as_palaeoverse(dat, "foo"), error = TRUE)
  expect_snapshot(as_palaeoverse(dat, "foo", lat = "bar"), error = TRUE)
  expect_snapshot(as_palaeoverse(data = dat, "foo", lat = "bar"), error = TRUE)
})
