test_that("readNext() on a stream names the valid values of target", {
  s <- structure(list(isOpened = function() TRUE), class = "Rcpp_Stream")
  expect_snapshot(error = TRUE, readNext(s, target = "x"))
})

test_that("getProp() and setProp() on a stream check their arguments", {
  s <- structure(list(isOpened = function() TRUE), class = "Rcpp_Stream")
  expect_snapshot(error = TRUE, getProp(s, 1))
  expect_snapshot(error = TRUE, setProp(s, "POS_FRAMES", "a"))
})

test_that("dim.Rcpp_Stream() names the invalid argument", {
  expect_snapshot(error = TRUE, dim.Rcpp_Stream(1))
})
