test_that("readNext() on a queue names the valid values of target", {
  q <- structure(list(), class = "Rcpp_Queue")
  expect_snapshot(error = TRUE, readNext(q, target = "x"))
})
