test_that("basic behaviour works", {
  dat <- data.frame(
    genus = c(
      "Automaton",
      "Joebloggsia",
      "Facsimilus",
      "Joebloggia",
      "Facsimilu",
      "Facsimilu",
      NA
    )
  )
  expect_equal(
    tax_check(dat),
    data.frame(
      greater = c("Facsimilu", "Joebloggsia"),
      lesser = c("Facsimilus", "Joebloggia"),
      count_greater = c(2, 1),
      count_lesser = 1
    )
  )

  # Capture warning on non-letter characters
  expect_snapshot(
    x <- tax_check(data.frame(genus = c("Automaton", "Automaton2")))
  )
  expect_equal(nrow(x), 1)
  expect_equal(attr(x, "non_letter_name"), "Automaton2")

  # input checks
  expect_snapshot(tax_check(data.frame()), error = TRUE)
  expect_snapshot(tax_check(1), error = TRUE)
  expect_equal(nrow(tax_check(data.frame(genus = c(NA, "")))), 0)
})

test_that("output is sorted alphabetically", {
  dat <- data.frame(
    genus = c(
      "Facsimilus",
      "Facsimilus",
      "Facsimiluz",
      "Facsimilua",
      "Zz2",
      "Aa1"
    )
  )
  expect_warning(x <- tax_check(dat, dis = 0.1), "non-letter")
  expect_equal(
    x[, c("greater", "lesser")],
    data.frame(
      greater = c("Facsimilus", "Facsimilus", "Facsimiluz"),
      lesser = c("Facsimilua", "Facsimiluz", "Facsimilua")
    )
  )
  expect_equal(attr(x, "non_letter_name"), c("Aa1", "Zz2"))
})

test_that("piping and not piping the first argument give the same result", {
  dat <- data.frame(genus = c("Automaton", "Joebloggsia"))

  expect_equal(
    dat |> tax_check(),
    tax_check(dat)
  )
})

test_that("tax_check errors with unnamed args", {
  dat <- data.frame(genus = c("Automaton", "Joebloggsia"))
  expect_snapshot(tax_check(dat, "genus"), error = TRUE)
  expect_snapshot(tax_check(data = dat, "genus"), error = TRUE)
  expect_snapshot(tax_check(dat, "genus", NULL), error = TRUE)
  expect_snapshot(tax_check(dat, "genus", dis = 0.1), error = TRUE)
})

test_that("arg 'name' works", {
  dat <- data.frame(
    foo = c(
      "Automaton",
      "Joebloggsia",
      "Facsimilus",
      "Joebloggia",
      "Facsimilu",
      "Facsimilu",
      NA
    )
  )

  # default name is "genus"
  expect_snapshot(tax_check(dat), error = TRUE)

  expect_equal(
    tax_check(dat, name = "foo"),
    data.frame(
      greater = c("Facsimilu", "Joebloggsia"),
      lesser = c("Facsimilus", "Joebloggia"),
      count_greater = c(2, 1),
      count_lesser = 1
    )
  )

  # input checks
  expect_snapshot(tax_check(dat, name = "nonexistent"), error = TRUE)
  expect_snapshot(tax_check(dat, name = 1), error = TRUE)
  expect_snapshot(tax_check(dat, name = NULL), error = TRUE)
  expect_snapshot(tax_check(dat, name = character(0)), error = TRUE)
  expect_snapshot(tax_check(dat, name = ""), error = TRUE)
})

test_that("works with group_apply()", {
  dat <- data.frame(
    family = c(
      "Foo",
      "Examplidae",
      "Examplidae",
      "Examplidae",
      "Taxonidae"
    ),
    genus = c(
      "Joebloggsia",
      "Joebloggia",
      "Facsimilus",
      "Facsimilu",
      "Facsimilu"
    )
  )

  # Without grouping, "Joebloggsia" and "Joebloggia" would be reported
  expect_equal(
    group_apply(dat, group = "family", fun = tax_check),
    data.frame(
      greater = "Facsimilus",
      lesser = "Facsimilu",
      count_greater = 1L,
      count_lesser = 1L,
      family = "Examplidae"
    )
  )

  # Capture warning on non-letter characters
  expect_snapshot(
    x <- group_apply(
      data.frame(
        genus = c("Automaton", "Automaton2"),
        family = c("Foo", "Examplidae")
      ),
      group = "family",
      fun = tax_check
    )
  )
  expect_null(x)
})

test_that("arg 'dis' works", {
  dat <- data.frame(
    genus = c(
      "Automaton",
      "Joebloggsia",
      "Facsimilus",
      "Joebloggia",
      "Facsimilu",
      "Facstlwe",
      NA
    )
  )

  expect_equal(
    tax_check(dat, dis = 0.5),
    data.frame(
      greater = c("Facsimilu", "Facsimilus", "Facsimilus", "Joebloggsia"),
      lesser = c("Facstlwe", "Facsimilu", "Facstlwe", "Joebloggia"),
      count_greater = 1L,
      count_lesser = 1L
    )
  )

  # input checks
  expect_snapshot(tax_check(dat, dis = 1), error = TRUE)
  expect_snapshot(tax_check(dat, dis = 0), error = TRUE)
  expect_snapshot(tax_check(dat, dis = c(0.5, 0.6)), error = TRUE)
  expect_snapshot(tax_check(dat, dis = "a"), error = TRUE)
  expect_snapshot(tax_check(dat, dis = numeric(0)), error = TRUE)
  expect_snapshot(tax_check(dat, dis = NULL), error = TRUE)
})

test_that("arg 'start' works", {
  dat <- data.frame(
    genus = c(
      "Automaton",
      "Kunlungoides sp",
      "Kunmungoides sp",
      NA
    )
  )

  # "Kunlungoides sp" and "Kunmungoides sp" are reported as synonyms
  expect_equal(
    tax_check(dat),
    data.frame(
      greater = "Kunlungoides sp",
      lesser = "Kunmungoides sp",
      count_greater = 1L,
      count_lesser = 1L
    )
  )

  # The letter that diverges for "Kunlungoides sp" and "Kunmungoides sp" is the 4th one
  # so this synonym isn't reported if start >= 4
  expect_equal(
    tax_check(dat, start = 4),
    data.frame(
      greater = character(0),
      lesser = character(0),
      count_greater = integer(0),
      count_lesser = integer(0)
    )
  )

  # input checks
  expect_snapshot(tax_check(dat, start = -1), error = TRUE)
  expect_snapshot(tax_check(dat, start = numeric(0)), error = TRUE)
  expect_snapshot(tax_check(dat, start = "a"), error = TRUE)
  expect_snapshot(tax_check(dat, start = NULL), error = TRUE)
})
