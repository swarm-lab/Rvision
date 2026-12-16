test_that("readNext() on a stream names the valid values of target", {
  s <- structure(list(isOpened = function() TRUE), class = "Rcpp_Stream")
  expect_snapshot(error = TRUE, readNext(s, target = "x"))
})
