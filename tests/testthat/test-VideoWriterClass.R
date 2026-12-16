test_that("writeFrame() names the Image object it needs", {
  w <- structure(list(isOpened = function() TRUE), class = "Rcpp_VideoWriter")
  expect_snapshot(error = TRUE, writeFrame(w, "x"))
})
