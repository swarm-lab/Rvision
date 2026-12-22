test_that("writeFrame() names the Image object it needs", {
  w <- structure(list(isOpened = function() TRUE), class = "Rcpp_VideoWriter")
  expect_snapshot(error = TRUE, writeFrame(w, "x"))
})

test_that("getProp() and setProp() reach a video writer", {
  tmp <- withr::local_tempfile(fileext = ".mp4")
  w <- tryCatch(
    videoWriter(tmp, "avc1", 10, 100, 100, api = "AVFOUNDATION"),
    error = function(e) NULL
  )
  skip_if(is.null(w), "No AVFoundation video writer is available.")

  expect_type(getProp(w, "IS_COLOR"), "double")
  expect_type(setProp(w, "IS_COLOR", 1), "logical")
  invisible(capture.output(release(w)))
})

test_that("getProp() and setProp() on a video writer check their arguments", {
  w <- structure(list(isOpened = function() TRUE), class = "Rcpp_VideoWriter")
  expect_snapshot(error = TRUE, getProp(w, 1))
  expect_snapshot(error = TRUE, setProp(w, "IS_COLOR", "a"))
})

test_that("dim(), nrow() and ncol() of a video writer give the frame size", {
  tmp <- withr::local_tempfile(fileext = ".mp4")
  w <- tryCatch(
    videoWriter(tmp, "avc1", 10, 120, 160, api = "AVFOUNDATION"),
    error = function(e) NULL
  )
  skip_if(is.null(w), "No AVFoundation video writer is available.")

  expect_equal(dim(w), c(120, 160))
  expect_equal(nrow(w), 120)
  expect_equal(ncol(w), 160)
  invisible(capture.output(release(w)))
})

test_that("dim.Rcpp_VideoWriter() names the invalid argument", {
  expect_snapshot(error = TRUE, dim.Rcpp_VideoWriter(1))
})
