test_that("[[<- on a VideoStack names the index that is out of range", {
  path <- system.file("sample_vid/Balloon.mp4", package = "Rvision")
  s <- videoStack(path)
  v <- video(path)
  withr::defer(`_releaseVideo`(v))

  expect_snapshot(error = TRUE, `[[<-.VideoStack`(s, 3, v))
})

test_that("readFrame() and readNext() on a VideoStack name the valid values of target", {
  s <- videoStack(system.file("sample_vid/Balloon.mp4", package = "Rvision"))

  expect_snapshot(error = TRUE, readFrame(s, 1, target = "x"))
  expect_snapshot(error = TRUE, readNext(s, target = "x"))
})

test_that("readFrame() and readNext() on a VideoStack return a frame of the size of the stack", {
  s <- videoStack(system.file("sample_vid/Balloon.mp4", package = "Rvision"))

  expect_equal(dim(readFrame(s, 1)), c(nrow(s), ncol(s), 3))
  expect_equal(dim(readNext(s)), c(nrow(s), ncol(s), 3))
})

test_that("readFrame() on a VideoStack checks pos", {
  s <- videoStack(system.file("sample_vid/Balloon.mp4", package = "Rvision"))

  expect_snapshot(error = TRUE, readFrame(s, "a"))
  expect_snapshot(error = TRUE, readFrame(s, 0))
})

test_that("a rejected target moves no video of a VideoStack", {
  path <- system.file("sample_vid/Balloon.mp4", package = "Rvision")
  s <- videoStack(c(path, path))
  gray <- zeros(nrow(s), ncol(s), 1)
  setProp(s[[2]], "POS_FRAMES", 5)
  before <- sapply(s, frame)
  past_first <- nframes(s[[1]]) + 10

  expect_error(
    readFrame(s, past_first, target = gray),
    "channels and bit depth"
  )
  expect_error(readNext(s, target = gray), "channels and bit depth")
  expect_error(readFrame(s, past_first, target = "x"), "'target' must be")
  expect_error(readNext(s, target = "x"), "'target' must be")
  expect_equal(sapply(s, frame), before)
})

test_that("[<- on a VideoStack assigns a Video, a list of Videos or NULL", {
  path <- system.file("sample_vid/Balloon.mp4", package = "Rvision")
  s <- videoStack(path)
  v1 <- video(path)
  v2 <- video(path)
  withr::defer({
    `_releaseVideo`(v1)
    `_releaseVideo`(v2)
  })
  n <- nframes(v1)

  s[2] <- v1
  expect_length(s, 2)
  expect_equal(s@nframes, c(n, n))

  s[2:3] <- list(v2, v1)
  expect_length(s, 3)
  expect_equal(s@nframes, rep(n, 3))

  s[3] <- NULL
  expect_length(s, 2)
  expect_equal(s@nframes, rep(n, 2))
})

test_that("[<- on a VideoStack rejects a value that is not a Video", {
  s <- videoStack(system.file("sample_vid/Balloon.mp4", package = "Rvision"))

  expect_error(s[1] <- 1, "Video")
})

test_that("[<- on a VideoStack names the index that is out of range", {
  path <- system.file("sample_vid/Balloon.mp4", package = "Rvision")
  s <- videoStack(path)
  v <- video(path)
  withr::defer(`_releaseVideo`(v))

  expect_snapshot(error = TRUE, `[<-.VideoStack`(s, 3, v))
})

test_that("dim(), nrow() and ncol() of a video stack give the frame size", {
  path <- system.file("sample_vid/Balloon.mp4", package = "Rvision")
  s <- videoStack(path, path)
  withr::defer(lapply(s, function(v) `_releaseVideo`(v)))
  v <- video(path)
  withr::defer(`_releaseVideo`(v))

  expect_equal(dim(s), dim(v))
  expect_equal(nrow(s), nrow(v))
  expect_equal(ncol(s), ncol(v))
})

test_that("videoStack() and the assignment methods name videos of different dimensions", {
  tmp <- withr::local_tempfile(fileext = ".mp4")
  w <- tryCatch(
    videoWriter(tmp, "avc1", 10, 100, 100, api = "AVFOUNDATION"),
    error = function(e) NULL
  )
  skip_if(is.null(w), "No AVFoundation video writer is available.")
  img <- zeros(100, 100, 3, "8U")
  writeFrame(w, img)
  writeFrame(w, img)
  invisible(capture.output(release(w)))

  path <- system.file("sample_vid/Balloon.mp4", package = "Rvision")
  s <- videoStack(path)
  v <- video(tmp)
  withr::defer(`_releaseVideo`(v))

  expect_snapshot(error = TRUE, videoStack(path, tmp))
  expect_snapshot(error = TRUE, `[[<-.VideoStack`(s, 2, v))
  expect_snapshot(error = TRUE, `[<-.VideoStack`(s, 2, v))
})

test_that("videoStack() and the assignment methods name videos of different widths", {
  write_clip <- function(path, height, width) {
    w <- tryCatch(
      videoWriter(path, "avc1", 10, height, width, api = "AVFOUNDATION"),
      error = function(e) NULL
    )
    skip_if(is.null(w), "No AVFoundation video writer is available.")
    img <- zeros(height, width, 3, "8U")
    writeFrame(w, img)
    writeFrame(w, img)
    invisible(capture.output(release(w)))
  }

  wide <- withr::local_tempfile(fileext = ".mp4")
  narrow <- withr::local_tempfile(fileext = ".mp4")
  write_clip(wide, 100, 100)
  write_clip(narrow, 100, 50)

  s <- videoStack(wide)
  v <- video(narrow)
  withr::defer(`_releaseVideo`(v))

  expect_snapshot(error = TRUE, videoStack(wide, narrow))
  expect_snapshot(error = TRUE, `[[<-.VideoStack`(s, 2, v))
  expect_snapshot(error = TRUE, `[<-.VideoStack`(s, 2, v))
})

test_that("a released video in a VideoStack can be replaced", {
  path <- system.file("sample_vid/Balloon.mp4", package = "Rvision")
  v <- video(path)
  w <- video(path)
  u <- video(path)
  withr::defer({
    `_releaseVideo`(w)
    `_releaseVideo`(u)
  })
  s <- videoStack(v, w)
  `_releaseVideo`(v)

  s[[1]] <- u
  expect_true(isVideoStack(s))
})

test_that("a rejected target moves no frame position in a VideoStack", {
  path <- system.file("sample_vid/Balloon.mp4", package = "Rvision")
  s <- videoStack(c(path, path))
  withr::defer(release(s))
  small <- zeros(2, 2, 3, "8U")
  invisible(readFrame(s, 5))
  # a later video that moved, which readNext() rewinds
  setProp(s[[2]], "POS_FRAMES", 7)
  before <- sapply(s, frame)

  expect_error(readFrame(s, nframes(s), target = small), "'target'")
  expect_error(readNext(s, target = small), "'target'")
  expect_equal(sapply(s, frame), before)
})
