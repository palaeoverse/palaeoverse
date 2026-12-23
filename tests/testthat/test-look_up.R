test_that("look_up() is defunct", {
  expect_snapshot(look_up(), error = TRUE)
})
