library(popcycle)

test_that("Realtime biology defaults to the calibration quantile and accepts overrides", {
  x <- setUp()
  on.exit(tearDown(x))

  bio <- create_realtime_bio(x$db.full.one)
  expect_gt(nrow(bio), 0)
  expect_equal(bio, create_realtime_bio(x$db.full.one, quantile = 2.5))
  expect_false(identical(bio, create_realtime_bio(x$db.full.one, quantile = 50)))
})
