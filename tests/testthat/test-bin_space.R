test_that("bin_space() works", {
  # Reduce data size for faster testing
  data <- head(tetrapods, n = 50)

  # We don't lose or gain observations
  expect_message(
    expect_equal(
      nrow(bin_space(data = data, bins = space_bins(spacing = 250))),
      nrow(data)
    ),
    "H3 resolution: 2"
  )

  # three new columns: cell id, centroid lat, centroid lon
  expect_named(
    bin_space(data = data, bins = space_bins(spacing = 250)) |>
      suppressMessages(),
    c(
      names(data),
      "cell_ID_2",
      "cell_centroid_lng_2",
      "cell_centroid_lat_2"
    )
  )
})

test_that("we can chain several bin_space()", {
  # Reduce data size for faster testing
  data <- head(tetrapods, n = 50)

  expect_message(
    expect_message(
      expect_equal(
        data |>
          bin_space(bins = space_bins(spacing = 1000)) |>
          bin_space(bins = space_bins(spacing = 250)) |>
          nrow(),
        nrow(data)
      ),
      "H3 resolution: 2"
    ),
    "H3 resolution: 1"
  )
  expect_named(
    data |>
      bin_space(bins = space_bins(spacing = 1000)) |>
      bin_space(bins = space_bins(spacing = 250)) |>
      suppressMessages(),
    c(
      names(data),
      "cell_ID_1",
      "cell_centroid_lng_1",
      "cell_centroid_lat_1",
      "cell_ID_2",
      "cell_centroid_lng_2",
      "cell_centroid_lat_2"
    )
  )

  # We can chain from larger to smaller spacing, or from smaller to larger (column ordering
  # is the only thing that changes)
  large_then_small <- data |>
    bin_space(bins = space_bins(spacing = 1000)) |>
    bin_space(bins = space_bins(spacing = 250)) |>
    suppressMessages()
  small_then_large <- data |>
    bin_space(bins = space_bins(spacing = 250)) |>
    bin_space(bins = space_bins(spacing = 1000)) |>
    suppressMessages()

  expect_equal(
    large_then_small,
    small_then_large[, c(
      names(data),
      "cell_ID_1",
      "cell_centroid_lng_1",
      "cell_centroid_lat_1",
      "cell_ID_2",
      "cell_centroid_lng_2",
      "cell_centroid_lat_2"
    )]
  )
})

test_that("bin_space() overwrites existing cell columns", {
  # Reduce data size for faster testing
  data <- head(tetrapods, n = 50)

  expect_snapshot(
    out <- data |>
      bin_space(bins = space_bins(spacing = 1000)) |>
      bin_space(bins = space_bins(spacing = 900))
  )
  expect_named(
    out,
    c(names(data), "cell_ID_1", "cell_centroid_lng_1", "cell_centroid_lat_1")
  )
})

test_that("piping and not piping the first argument give the same result", {
  data <- head(tetrapods, n = 100)

  expect_equal(
    suppressMessages(data |> bin_space(bins = space_bins(spacing = 1000))),
    suppressMessages(bin_space(data, bins = space_bins(spacing = 1000)))
  )
})

test_that("bin_space errors with unnamed args", {
  data <- head(tetrapods, n = 100)

  expect_snapshot(
    bin_space(data, space_bins(spacing = 1000), "lng"),
    error = TRUE
  )
  expect_snapshot(
    bin_space(data = data, space_bins(spacing = 1000), "lng"),
    error = TRUE
  )
  expect_snapshot(
    bin_space(data, space_bins(spacing = 1000), "lng", "lat"),
    error = TRUE
  )
  expect_snapshot(
    bin_space(data, space_bins(spacing = 1000), "lng", lat = "lat"),
    error = TRUE
  )
})

test_that("bin_space error handling", {
  # We modify this data so copy it first
  data <- tetrapods

  # wrong input type
  expect_snapshot(bin_space(data = matrix(tetrapods)), error = TRUE)
  expect_snapshot(bin_space(data = tetrapods, bins = NA), error = TRUE)
  expect_snapshot(bin_space(data = tetrapods, bins = 1:2), error = TRUE)

  # wrong columns
  expect_snapshot(
    bin_space(
      data = tetrapods,
      bins = space_bins(spacing = 1000),
      lng = "long",
      lat = "latit"
    ),
    error = TRUE
  )

  # lat must be a numeric value between -90 and 90
  data$lat[1] <- 94
  expect_snapshot(
    bin_space(data, bins = space_bins(spacing = 1000)),
    error = TRUE
  )
  data$lat[1] <- "94"
  expect_snapshot(
    bin_space(data, bins = space_bins(spacing = 1000)),
    error = TRUE
  )

  # lng must be a numeric value between -180 and 180
  data <- tetrapods
  data$lng[1] <- 184
  expect_snapshot(
    bin_space(data, bins = space_bins(spacing = 1000)),
    error = TRUE
  )
  data$lng[1] <- "184"
  expect_snapshot(
    bin_space(data, bins = space_bins(spacing = 1000)),
    error = TRUE
  )
})

test_that("plot() works", {
  skip_if_not_installed("rnaturalearthdata")
  # There are tiny (invisible) differences on macOS, likely due to floating point differences
  # in S2 output.
  skip_on_os("mac")
  # Reduce data size for faster testing
  data <- head(tetrapods, n = 100)

  out <- suppressMessages(
    bin_space(data = data, bins = space_bins(spacing = 1000))
  )
  expect_doppelganger("bin_space", function() plot(out))
})

test_that("plot() works with several resolutions", {
  skip_if_not_installed("rnaturalearthdata")
  skip_on_os("mac")
  data <- head(tetrapods, n = 100)

  expect_doppelganger("bin_space-two-resolutions", function() {
    data |>
      bin_space(bins = space_bins(resolution = 2)) |>
      bin_space(bins = space_bins(resolution = 1)) |>
      suppressMessages() |>
      plot()
  })
  expect_doppelganger("bin_space-three-resolutions", function() {
    data |>
      bin_space(bins = space_bins(resolution = 1)) |>
      bin_space(bins = space_bins(resolution = 2)) |>
      bin_space(bins = space_bins(resolution = 3)) |>
      suppressMessages() |>
      plot()
  })

  # No cell columns
  out <- suppressMessages(
    bin_space(data = data, bins = space_bins(resolution = 1))
  )
  out$cell_ID_1 <- NULL
  expect_snapshot(plot(out), error = TRUE)
})

test_that("bin_space plotting with extra args works", {
  skip_if_not_installed("rnaturalearthdata")
  skip_on_os("mac")
  data <- head(tetrapods, n = 100)
  out <- suppressMessages(
    bin_space(data = data, bins = space_bins(spacing = 1000))
  )

  # `main` is passed through `...`
  expect_doppelganger("bin_space-dots", function() {
    plot(out, main = "hello there")
  })

  # forbidden args
  expect_snapshot(plot(out, add = TRUE), error = TRUE)
})

test_that("bin_space plotting with custom colours works", {
  skip_if_not_installed("rnaturalearthdata")
  skip_on_os("mac")
  data <- head(tetrapods, n = 100)
  out <- data |>
    bin_space(bins = space_bins(resolution = 1)) |>
    bin_space(bins = space_bins(resolution = 2)) |>
    suppressMessages()

  expect_doppelganger("bin_space-colour", function() {
    plot(out, col = "red")
  })
  expect_doppelganger("bin_space-colour-vector", function() {
    plot(out, col = c("red", "blue"))
  })

  expect_snapshot(plot(out, col = c("red", "blue", "green")), error = TRUE)
  expect_snapshot(plot(out, col = 1), error = TRUE)
})

test_that("bin_space plotting with custom centres works", {
  skip_if_not_installed("rnaturalearthdata")
  skip_on_os("mac")
  data <- head(tetrapods, n = 100)
  out <- bin_space(data = data, bins = space_bins(resolution = 1)) |>
    suppressMessages()

  expect_doppelganger("bin_space-one-centre", function() {
    plot(out, centres = list(c(lat = 45, lon = 10)))
  })
  expect_doppelganger("bin_space-four-centres", function() {
    plot(
      out,
      centres = list(
        c(lat = 0, lon = 0),
        c(lat = 0, lon = 180),
        c(lat = 90, lon = 0),
        c(lat = -90, lon = 0)
      )
    )
  })

  expect_snapshot(plot(out, centres = c(lat = 0, lon = 0)), error = TRUE)
  expect_snapshot(
    plot(out, centres = rep(list(c(lat = 0, lon = 0)), 5)),
    error = TRUE
  )
  expect_snapshot(
    plot(out, centres = list(c(lat = 100, lon = 0))),
    error = TRUE
  )
  expect_snapshot(plot(out, centres = list(c(45, 10))), error = TRUE)
})

test_that("bin_space plotting with bounding boxes works", {
  skip_if_not_installed("rnaturalearthdata")
  skip_on_os("mac")
  data <- head(tetrapods, n = 100)
  out <- data |>
    bin_space(bins = space_bins(resolution = 1)) |>
    bin_space(bins = space_bins(resolution = 2)) |>
    suppressMessages()

  expect_doppelganger("bin_space-bbox", function() {
    plot(
      out,
      centres = list(
        c(lat = 45, lon = 10),
        c(xmin = -10, xmax = 40, ymin = 30, ymax = 60),
        c(xmin = -120, xmax = -60, ymin = 10, ymax = 40)
      )
    )
  })

  expect_doppelganger("bin_space-bbox-single", function() {
    plot(
      out,
      centres = list(c(xmin = -120, xmax = -60, ymin = 10, ymax = 40))
    )
  })

  expect_snapshot(
    plot(out, centres = list(c(xmin = 40, xmax = -10, ymin = 30, ymax = 60))),
    error = TRUE
  )
  expect_snapshot(
    plot(out, centres = list(c(xmin = -10, xmax = 40, ymin = 60, ymax = 30))),
    error = TRUE
  )
  expect_snapshot(
    plot(out, centres = list(c(xmin = -10, xmax = 40, ymin = 30, ymax = 100))),
    error = TRUE
  )
  expect_snapshot(
    plot(out, centres = list(c(foo = -10, xmax = 40, ymin = 30, ymax = 80))),
    error = TRUE
  )
  expect_snapshot(plot(out, centres = list(c(-10, 40, 30, 60))), error = TRUE)

  # Several `centres` elements are wrong
  expect_snapshot(
    plot(
      out,
      centres = list("a", c(foo = -10, xmax = 40, ymin = 30, ymax = 80))
    ),
    error = TRUE
  )
})

test_that("plot() works with custom first layer", {
  skip_if_not_installed("rnaturalearthdata")
  skip_on_os("mac")
  data <- head(tetrapods, n = 100)

  out <- suppressMessages(
    bin_space(data = data, bins = space_bins(spacing = 1000))
  )
  expect_doppelganger("bin_space-no-first-layer", function() {
    plot(out, first_layer = NULL)
  })

  # coastlines <- rgplates::reconstruct("coastlines", age = 65, model = "MERDITH2021")
  # saveRDS(coastlines, file = testthat::test_path("test_dat", "coastlines_test.rds"))
  coastlines <- readRDS(testthat::test_path("test_dat", "coastlines_test.rds"))

  # rgplates returns a POLYGON
  expect_doppelganger("bin_space-custom-first-layer-polygon", function() {
    plot(out, first_layer = coastlines)
  })

  coastlines <- sf::st_cast(sf::st_geometry(coastlines), "MULTILINESTRING")
  expect_doppelganger(
    "bin_space-custom-first-layer-multilinestring",
    function() {
      plot(out, first_layer = coastlines)
    }
  )

  points <- sf::st_as_sf(
    data.frame(lng = c(-120, 0, 30, 150), lat = c(40, -10, 60, -30)),
    coords = c("lng", "lat"),
    crs = "EPSG:4326"
  )
  expect_doppelganger("bin_space-custom-first-layer-points", function() {
    plot(out, first_layer = points)
  })

  expect_snapshot(
    plot(out, first_layer = 1),
    error = TRUE
  )
})

test_that("plot() works with subtitles", {
  skip_if_not_installed("rnaturalearthdata")
  skip_on_os("mac")
  data <- head(tetrapods, n = 100)

  out <- suppressMessages(
    bin_space(data = data, bins = space_bins(spacing = 1000))
  )
  expect_doppelganger("bin_space-subtitles", function() {
    plot(
      out,
      main = "Tetrapods",
      subtitles = c("Africa", "Pacific", "Americas")
    )
  })

  expect_snapshot(plot(out, subtitles = 1:3), error = TRUE)
  # Default `centres` has three elements
  expect_snapshot(plot(out, subtitles = c("a", "b")), error = TRUE)
  expect_snapshot(
    plot(out, centres = list(c(lat = 0, lon = 0)), subtitles = c("a", "b")),
    error = TRUE
  )
})

test_that("plot is deprecated but still works", {
  skip_if_not_installed("rnaturalearthdata")
  skip_on_os("mac")
  data <- head(tetrapods, n = 100)

  expect_doppelganger("bin_space_deprecated", function() {
    expect_warning(
      bin_space(
        data = data,
        bins = space_bins(spacing = 1000),
        plot = TRUE
      ) |>
        suppressMessages(),
      "is deprecated as of palaeoverse 2.0.0",
      fixed = TRUE
    )
  })

  # input checks
  expect_snapshot(
    bin_space(data = data, bins = space_bins(spacing = 1000), plot = "foo"),
    error = TRUE
  )
  expect_snapshot(
    bin_space(
      data = data,
      bins = space_bins(spacing = 1000),
      plot = logical(0)
    ),
    error = TRUE
  )
  expect_snapshot(
    bin_space(data = data, bins = space_bins(spacing = 1000), plot = 1),
    error = TRUE
  )
})

test_that("spacing, sub_grid, and return give good error messages", {
  data <- head(tetrapods, n = 100)

  expect_snapshot(
    bin_space(data = data, spacing = 1000),
    error = TRUE
  )
  expect_snapshot(
    bin_space(data = data, sub_grid = 1000),
    error = TRUE
  )
  expect_snapshot(
    bin_space(data = data, bins = space_bins(spacing = 1000), return = TRUE),
    error = TRUE
  )
})

test_that("bin_space() works the same with tibbles", {
  skip_if_not_installed("tibble")
  data <- tetrapods[1:100, ]
  bins <- suppressMessages(space_bins(spacing = 500))
  expect_equal(
    bin_space(data = tibble::as_tibble(data), bins = bins),
    restore_tibble_class(bin_space(data = data, bins = bins), was_tibble = TRUE)
  )
})
