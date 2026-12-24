test_that("writeFrame() names the Image object it needs", {
  local_mocked_bindings(`_isOpenedVideoWriter` = function(writer) TRUE)
  w <- structure(list(), class = "Rcpp_VideoWriter")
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
  local_mocked_bindings(`_isOpenedVideoWriter` = function(writer) TRUE)
  w <- structure(list(), class = "Rcpp_VideoWriter")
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

test_that("the functions of a video writer report its settings", {
  tmp <- withr::local_tempfile(fileext = ".mp4")
  w <- tryCatch(
    videoWriter(tmp, "avc1", 10, 100, 100, api = "AVFOUNDATION"),
    error = function(e) NULL
  )
  skip_if(is.null(w), "No AVFoundation video writer is available.")

  expect_true(isVideoWriter(w))
  expect_equal(codec(w), "avc1")
  expect_equal(fps(w), 10)
  expect_equal(api(w), "AVFOUNDATION")
  expect_equal(writerOuput(w), path.expand(tmp))
  w2 <- w
  suppressMessages(release(w))
  expect_false(isVideoWriter(w2))
})

test_that("a video writer made with a numeric fourcc reports codec and api", {
  tmp <- withr::local_tempfile(fileext = ".mp4")
  w <- tryCatch(
    videoWriter(tmp, fourcc("avc1"), 10, 100, 100, api = "AVFOUNDATION"),
    error = function(e) NULL
  )
  skip_if(is.null(w), "No AVFoundation video writer is available.")

  expect_equal(codec(w), "avc1")
  expect_equal(api(w), "AVFOUNDATION")
  suppressMessages(release(w))
})

test_that("a restored video writer does not reach C++", {
  tmp <- withr::local_tempfile(fileext = ".mp4")
  w <- tryCatch(
    videoWriter(tmp, "avc1", 10, 100, 100, api = "AVFOUNDATION"),
    error = function(e) NULL
  )
  skip_if(is.null(w), "No AVFoundation video writer is available.")

  f <- withr::local_tempfile()
  saveRDS(w, f)
  w2 <- readRDS(f)
  expect_false(isVideoWriter(w2))
  expect_snapshot(error = TRUE, dim(w2))
  suppressMessages(release(w))
})

test_that("dim.Rcpp_VideoWriter() names the invalid argument", {
  expect_snapshot(error = TRUE, dim.Rcpp_VideoWriter(1))
})

test_that("videoWriter() names the invalid argument", {
  expect_snapshot(error = TRUE, videoWriter(1, "avc1", 10, 10, 10))
  expect_snapshot(error = TRUE, videoWriter("a.mp4", "ab", 10, 10, 10))
  expect_snapshot(error = TRUE, videoWriter("a.mp4", "avc1", "a", 10, 10))
  expect_snapshot(error = TRUE, videoWriter("a.mp4", "avc1", 10, "a", 10))
  expect_snapshot(error = TRUE, videoWriter("a.mp4", "avc1", 10, 10, "a"))
  expect_snapshot(
    error = TRUE,
    videoWriter("a.mp4", "avc1", 10, 10, 10, isColor = "a")
  )
  expect_snapshot(
    error = TRUE,
    videoWriter("a.mp4", "avc1", 10, 10, 10, api = 1)
  )
})

test_that("getProp() reads the QUALITY property of a video writer", {
  tmp <- withr::local_tempfile(fileext = ".mp4")
  w <- tryCatch(
    videoWriter(tmp, "avc1", 10, 100, 100, api = "AVFOUNDATION"),
    error = function(e) NULL
  )
  skip_if(is.null(w), "No AVFoundation video writer is available.")
  withr::defer(suppressMessages(release(w)))

  expect_type(getProp(w, "QUALITY"), "double")
})

test_that("fourcc(), invertFourcc() and videoWriter() reject bad codes", {
  expect_snapshot(error = TRUE, fourcc("\u00e9264"))
  expect_snapshot(error = TRUE, videoWriter("a.mp4", "\u00e9264", 10, 10, 10))
  expect_snapshot(error = TRUE, invertFourcc(c(1, 2)))
})

test_that("videoWriter() accepts fps = 0 only for an image sequence", {
  pattern <- file.path(withr::local_tempdir(), "img_%03d.png")
  w <- videoWriter(pattern, 0, 0, 100, 100, api = "IMAGES")
  withr::defer(suppressMessages(release(w)))

  writeFrame(w, zeros(100, 100, 3))

  expect_true(file.exists(sprintf(pattern, 0L)))
  expect_snapshot(error = TRUE, videoWriter("a.mp4", "avc1", 0, 10, 10))
})
