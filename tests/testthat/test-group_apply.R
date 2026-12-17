test_that("group_apply() basic behavior", {
  data <- tetrapods[1:50, ]

  expect_equal(
    group_apply(data = data, group = "cc", fun = nrow),
    data.frame(
      cc = c("CA", "RU", "UK", "US", "ZA"),
      nrow = c(1, 5, 6, 35, 3)
    ),
    # TODO: this is necessary because the first column is a named vector but
    # I guess this should be a simple vector instead.
    ignore_attr = TRUE
  )

  # several groups
  # fmt: skip
  expect_equal(
    group_apply(data = data, group = c("collection_no", "cc"), fun = nrow),
    data.frame(
      collection_no = c(
        "13219", "22644", "22725", "22726", "12943", "13044", "13046", "13048", "13049",
        "13080", "13257", "13947", "22635", "22714", "13004", "13043", "13083"
      ),
      cc = c("CA", "RU", "UK", "UK", rep("US", 10), "ZA", "ZA", "ZA"),
      nrow = c(1, 5, 4, 2, 1, 1, 1, 1, 1, 9, 6, 6, 3, 6, 1, 1, 1)
    )
  )
})

test_that("error handling for argument 'data'", {
  # Snapshots are slightly different in older versions of R
  skip_if(getRversion() < "4.3.0")

  expect_snapshot(
    group_apply(group = "cc", fun = nrow),
    error = TRUE
  )
  expect_snapshot(
    group_apply(data = 1, group = "cc", fun = nrow),
    error = TRUE
  )
  expect_snapshot(
    group_apply(data = data.frame(), group = "cc", fun = nrow),
    error = TRUE
  )
})

test_that("piping and not piping the first argument give the same result", {
  data <- tetrapods[1:50, ]

  expect_equal(
    group_apply(data, group = "cc", fun = nrow),
    data |> group_apply(group = "cc", fun = nrow)
  )
})

test_that("group_apply errors with unnamed args", {
  data <- tetrapods[1:50, ]

  expect_snapshot(group_apply(data, group = "cc", nrow), error = TRUE)
  expect_snapshot(group_apply(data, "cc", nrow), error = TRUE)
  expect_snapshot(
    group_apply(data, "cc", fun = tax_range_time, "family"),
    error = TRUE
  )

  # `name` isn't a proper argument of `group_apply()` but we still catch that it is named
  expect_snapshot(
    group_apply(data, "cc", fun = tax_range_time, name = "family"),
    error = TRUE
  )
})

test_that("group_apply() accepts functions that return less or more rows than in the input", {
  data <- tetrapods[1:100, ]
  data <- subset(data, !is.na(genus))
  expect_equal(
    nrow(group_apply(data = data, group = "cc", fun = tax_range_time)),
    48
  )
  expect_equal(
    nrow(
      group_apply(
        data = data,
        group = "cc",
        fun = tax_range_time,
        name = "family"
      )
    ),
    35
  )
  expect_equal(
    nrow(
      group_apply(
        data = data,
        group = c("collection_no", "cc"),
        fun = tax_range_time
      )
    ),
    80
  )

  # can return no rows at all
  expect_null(
    group_apply(
      data = data,
      group = "collection_no",
      fun = tax_check,
      verbose = FALSE
    )
  )
})

test_that("group_apply() puts groups first", {
  data <- tetrapods[1:100, ]
  data <- subset(data, !is.na(genus))

  # Single group
  expect_named(
    group_apply(data = data, group = "cc", fun = nrow),
    c("cc", "nrow")
  )

  # Several groups
  expect_named(
    group_apply(data = data, group = c("cc", "formation"), fun = nrow),
    c("cc", "formation", "nrow")
  )

  # Hits the "list" branch in group_apply()
  expect_named(
    group_apply(
      data = data,
      group = "collection_no",
      fun = tax_unique,
      genus = "genus",
      family = "family",
      order = "order",
      class = "class",
      resolution = "genus"
    ),
    c("collection_no", "class", "order", "family", "genus", "unique_name")
  )
  expect_named(
    group_apply(
      data = data,
      group = c("cc", "formation"),
      fun = tax_range_time
    ),
    c(
      "cc",
      "formation",
      "taxon",
      "taxon_id",
      "max_ma",
      "min_ma",
      "range_myr",
      "n_occ"
    )
  )
})

test_that("error handling for argument 'group'", {
  # Snapshots are slightly different in older versions of R
  skip_if(getRversion() < "4.3.0")

  data <- tetrapods[1:50, ]
  expect_snapshot(group_apply(data = data, fun = nrow), error = TRUE)
  expect_snapshot(
    group_apply(data = data, group = NULL, fun = nrow),
    error = TRUE
  )
  expect_snapshot(
    group_apply(data = data, group = "foo", fun = nrow),
    error = TRUE
  )
  expect_snapshot(
    group_apply(data = data, group = 1, fun = nrow),
    error = TRUE
  )
  expect_snapshot(
    group_apply(data = data, group = c("cc", "foobar"), fun = nrow),
    error = TRUE
  )
  expect_snapshot(
    group_apply(
      data = data,
      group = c("cc", "foobar", "foobar2"),
      fun = nrow
    ),
    error = TRUE
  )

  # Regression test for a corner case that used to give an unhelpful error message.
  # This only occurred when:
  # - "group" contains a character value that has the same name as an existing object
  #   in the environment
  # - and "group" has more than one value.
  #
  # Fixed in https://github.com/palaeoverse/palaeoverse/pull/181
  foo <- mtcars
  expect_snapshot(
    group_apply(data = data, group = c("cc", "foo"), fun = nrow),
    error = TRUE
  )
})

test_that("error handling for argument 'fun'", {
  # Snapshots are slightly different in older versions of R
  skip_if(getRversion() < "4.3.0")

  data <- tetrapods
  data <- subset(data, !is.na(genus))

  # quoted function name isn't accepted
  expect_snapshot(
    group_apply(
      data = data,
      group = "cc",
      fun = "tax_range_time"
    ),
    error = TRUE
  )
  # unknown function
  expect_snapshot(
    group_apply(data = data, group = "cc", fun = foobar),
    error = TRUE
  )
  # one unknown arg
  expect_snapshot(
    group_apply(
      data = data,
      group = "cc",
      fun = tax_range_time,
      not_an_argument = "test"
    ),
    error = TRUE
  )
  # multiple unknown args
  expect_snapshot(
    group_apply(
      data = data,
      group = "cc",
      fun = tax_range_time,
      not_an_argument1 = "test",
      not_an_argument2 = "test"
    ),
    error = TRUE
  )
})

test_that("group_apply() works the same with tibbles", {
  skip_if_not_installed("tibble")
  data <- subset(tetrapods[1:100, ], !is.na(genus))
  expect_equal(
    group_apply(data = tibble::as_tibble(data), group = "cc", fun = nrow),
    restore_tibble_class(
      group_apply(data = data, group = "cc", fun = nrow),
      was_tibble = TRUE
    )
  )
  expect_equal(
    group_apply(
      data = tibble::as_tibble(data),
      group = "collection_no",
      fun = tax_unique,
      genus = "genus",
      family = "family",
      order = "order",
      class = "class",
      resolution = "genus"
    ),
    restore_tibble_class(
      group_apply(
        data = data,
        group = "collection_no",
        fun = tax_unique,
        genus = "genus",
        family = "family",
        order = "order",
        class = "class",
        resolution = "genus"
      ),
      was_tibble = TRUE
    )
  )
})
