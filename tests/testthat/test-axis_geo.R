# set up data to test plotting
periods <- subset(GTS2020, rank == "period")
epochs <- subset(GTS2020, rank == "epoch")

reef_df <- palaeoverse::look_up(
  data = reefs,
  early_interval = "interval",
  late_interval = "interval",
  int_key = interval_key
)


test_that("axis_geo() works", {
  expect_doppelganger("axis_geo()", function() {
    plot(
      x = reef_df$interval_mid_ma,
      y = reef_df$lat,
      axes = FALSE,
      type = "p",
      pch = 20,
      xlim = c(542, 0),
      xlab = NA,
      ylab = "Paleolatitude"
    )
    box()

    axis(side = 2)
    axis_geo(side = 1, intervals = "periods", title = "Time (Ma)")
  })
})

test_that("axis_geo() errors with unnamed args", {
  expect_snapshot(
    axis_geo(side = 1, intervals = "periods", "Time (Ma)"),
    error = TRUE
  )
  expect_snapshot(axis_geo(side = 1, "periods", "Time (Ma)"), error = TRUE)
  expect_snapshot(axis_geo(1, "periods", "Time (Ma)"), error = TRUE)

  # `labels` is passed to `...` so it shouldn't be reported
  expect_snapshot(
    axis_geo(side = 1, intervals = "periods", "Time (Ma)", labels = FALSE),
    error = TRUE
  )
})

test_that("axis_geo_phylo() errors with unnamed args", {
  expect_snapshot(axis_geo_phylo("Time (Ma)"), error = TRUE)
})

test_that("axis_geo() works with title", {
  expect_doppelganger("axis_geo() with title", function() {
    plot(
      x = reef_df$interval_mid_ma,
      y = reef_df$lat,
      axes = FALSE,
      type = "p",
      pch = 20,
      xlim = c(542, 0),
      xlab = NA,
      ylab = "Paleolatitude"
    )
    box()

    axis(side = 2)
    axis_geo(side = 1, intervals = "periods", title = "Time (Ma)")
  })
})

test_that("axis_geo() works with negative axis", {
  expect_doppelganger("axis_geo() with negative axis", function() {
    plot(
      x = -reef_df$interval_mid_ma,
      y = reef_df$lat,
      axes = FALSE,
      type = "p",
      pch = 20,
      xlim = c(-542, 0),
      xlab = NA,
      ylab = "Paleolatitude"
    )
    box()

    axis(side = 2)
    axis_geo(side = 1, intervals = "periods", neg = TRUE, title = "Time (Ma)")
  })
})

test_that("axis_geo() works with autofit", {
  expect_doppelganger("axis_geo() with autofit", function() {
    # Slightly increase space on bottom margin
    par(mar = c(6.1, 4.1, 4.1, 2.1))
    plot(
      x = reef_df$interval_mid_ma,
      y = reef_df$lat,
      axes = FALSE,
      type = "p",
      pch = 20,
      xlim = c(542, 0),
      xlab = NA,
      ylab = "Paleolatitude"
    )
    box()

    axis(side = 2)
    axis_geo(
      side = 1,
      intervals = "periods",
      lab_size = 4,
      autofit = TRUE,
      title = "Time (Ma)"
    )
  })
  expect_doppelganger("axis_geo() with autofit2", function() {
    # Slightly increase space on left margin
    par(mar = c(5.1, 6.1, 4.1, 2.1))
    plot(
      y = reef_df$interval_mid_ma,
      x = reef_df$lat,
      axes = FALSE,
      type = "p",
      pch = 20,
      ylim = c(542, 0),
      ylab = NA,
      xlab = "Paleolatitude"
    )
    box()

    axis(side = 1)
    axis_geo(
      side = 2,
      intervals = "periods",
      lab_size = 4,
      autofit = TRUE,
      title = "Time (Ma)"
    )
  })
})

test_that("axis_geo() works with time_bins()", {
  expect_doppelganger("axis_geo() with time_bins() scale", function() {
    # Slightly increase space on bottom margin
    par(mar = c(6.1, 4.1, 4.1, 2.1))
    plot(
      x = reef_df$interval_mid_ma,
      y = reef_df$lat,
      axes = FALSE,
      type = "p",
      pch = 20,
      xlim = c(542, 0),
      xlab = NA,
      ylab = "Paleolatitude"
    )
    box()

    axis(side = 2)
    axis_geo(
      side = 1,
      intervals = time_bins(rank = "period", scale = "GTS2020"),
      title = "Time (Ma)"
    )
  })
})

test_that("axis_geo() works with multiple scales", {
  expect_doppelganger("axis_geo() with multiple scales", function() {
    par(mar = c(7.6, 4.1, 4.1, 2.1))
    plot(
      x = reef_df$interval_mid_ma,
      y = reef_df$lat,
      axes = FALSE,
      type = "p",
      pch = 20,
      xlim = c(542, 0),
      xlab = NA,
      ylab = "Paleolatitude"
    )
    box()

    axis(side = 2)
    axis_geo(
      side = 1,
      intervals = list("stages", "periods"),
      tick_at = seq(0, 500, 50),
      lab = list(FALSE, TRUE),
      abbr = FALSE,
      title = "Time (Ma)"
    )
  })
})

test_that("axis_geo() can be used on multiple sides", {
  periods_sub <- subset(periods, select = -c(font, colour))
  expect_doppelganger("axis_geo() on multiple sides", function() {
    par(mar = c(7, 7, 7, 7))
    plot(
      0:100,
      axes = FALSE,
      xlim = c(100, 0),
      ylim = c(95, 0),
      xlab = NA,
      ylab = NA
    )
    box()

    axis_geo(
      side = 1,
      intervals = list("epochs", "periods"),
      height = list(0.05, 0.03),
      tick_at = seq(0, 100, 25),
      title = "Time (Ma)"
    )
    axis_geo(
      side = 2,
      height = list(0.03, 0.05),
      intervals = list("epoch", "period"),
      bord_col = "purple",
      center_end_labels = list(FALSE, TRUE),
      exact = TRUE,
      title = "Time (Ma)"
    )
    axis_geo(
      side = 3,
      height = list(0.03, 0.05),
      intervals = list(epochs, periods_sub),
      abbr = FALSE,
      skip = c(
        "Paleogene",
        "Holocene",
        "Pleistocene",
        "Pliocene",
        "Quaternary"
      ),
      lab_col = list("blue", NULL),
      title = "Time (Ma)"
    )
    axis_geo(
      side = 4,
      height = list(0.04, 0.03),
      intervals = list("epoch", "North American land mammal ages"),
      fill = list("lightblue", "yellow"),
      lty = list("solid", "dashed"),
      exact = TRUE,
      round = 1,
      title = "Time (Ma)"
    )
  })
})

test_that("axis_geo() works with phylogenies", {
  skip_if_not_installed("phytools")
  library(phytools)
  data(mammal.tree)
  expect_doppelganger("axis_geo() with ultrametric tree", function() {
    plot(mammal.tree)
    axis_geo(intervals = "epoch", phylo = TRUE)
  })
  expect_doppelganger("axis_geo() with backwards ultrametric tree", function() {
    plot(mammal.tree, direction = "l")
    axis_geo_phylo(intervals = "epoch", exact = TRUE)
  })
  skip_if_not_installed("paleotree")
  library(paleotree)
  data(RaiaCopesRule)
  expect_doppelganger("axis_geo() with fossil tree", function() {
    plot(ceratopsianTreeRaia)
    axis_geo_phylo(intervals = "epoch", tick_at = seq(80, 200, 10))
  })
  expect_doppelganger("axis_geo() with downwards fossil tree", function() {
    plot(ceratopsianTreeRaia, direction = "d")
    axis_geo(
      side = 2,
      intervals = "epoch",
      phylo = TRUE,
      tick_at = seq(80, 200, 10),
      tick_labels = seq(-80, -200, -10)
    )
  })
})

test_that("axis_geo() error handling", {
  expect_snapshot(axis_geo(height = c(0.5, 0.5)), error = TRUE)
  expect_snapshot(axis_geo(fill = 5), error = TRUE)
  expect_snapshot(axis_geo(lab = "true"), error = TRUE)
  expect_snapshot(axis_geo(lab_col = 42), error = TRUE)
  expect_snapshot(axis_geo(lab_size = "big"), error = TRUE)
  expect_snapshot(axis_geo(rot = NULL), error = TRUE)
  expect_snapshot(axis_geo(abbr = c("true", 1)), error = TRUE)
  expect_snapshot(axis_geo(skip = c(1, 2, 3)), error = TRUE)
  expect_snapshot(axis_geo(center_end_labels = c(FALSE, TRUE)), error = TRUE)
  expect_snapshot(axis_geo(autofit = c(FALSE, TRUE)), error = TRUE)
  expect_snapshot(axis_geo(bord_col = TRUE), error = TRUE)
  expect_snapshot(axis_geo(lty = 7), error = TRUE)
  expect_snapshot(axis_geo(lwd = "thin"), error = TRUE)
  expect_snapshot(axis_geo(side = 5), error = TRUE)

  skip_if_not_installed("phytools")
  library(phytools)
  data(mammal.tree)

  plot(mammal.tree, type = "unrooted")
  expect_snapshot(axis_geo(phylo = TRUE), error = TRUE)

  plot(mammal.tree, type = "radial")
  expect_snapshot(axis_geo(phylo = TRUE), error = TRUE)

  plot(mammal.tree, type = "fan")
  expect_snapshot(axis_geo(phylo = TRUE), error = TRUE)
})
