test_that("readFrame() and readNext() on a video name the valid values of target", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  withr::defer(`_releaseVideo`(v))

  expect_snapshot(error = TRUE, readFrame(v, 1, target = "x"))
  expect_snapshot(error = TRUE, readNext(v, target = "x"))
})

test_that("readFrame() and readNext() return a frame of the size of the video", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  withr::defer(`_releaseVideo`(v))

  expect_equal(dim(readFrame(v, 1)), c(dim(v), 3))
  expect_equal(dim(readNext(v)), c(dim(v), 3))
})

test_that("readFrame() and readNext() write the frame into an Image target", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  withr::defer(`_releaseVideo`(v))

  target <- zeros(nrow(v), ncol(v), 3)
  readFrame(v, 1, target = target)
  expect_gt(sum(as.array(target)), 0)

  target <- zeros(nrow(v), ncol(v), 3)
  readNext(v, target = target)
  expect_gt(sum(as.array(target)), 0)
})

test_that("setProp() and getProp() round-trip POS_FRAMES on a video", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  withr::defer(`_releaseVideo`(v))

  setProp(v, "POS_FRAMES", 5)
  expect_equal(getProp(v, "POS_FRAMES"), 5)
})

test_that("readFrame() keeps the position when it rejects target", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  withr::defer(`_releaseVideo`(v))
  before <- frame(v)

  expect_error(
    readFrame(v, 10, target = zeros(nrow(v), ncol(v), 1)),
    "channels and bit depth"
  )
  expect_equal(frame(v), before)
})

test_that("readFrame(), getProp() and setProp() on a video check their arguments", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  withr::defer(`_releaseVideo`(v))

  expect_snapshot(error = TRUE, readFrame(v, "a"))
  expect_snapshot(error = TRUE, readFrame(v, 0))
  expect_snapshot(error = TRUE, readFrame(v, 1.5))
  expect_snapshot(error = TRUE, getProp(v, 1))
  expect_snapshot(error = TRUE, setProp(v, "POS_FRAMES", "a"))
})

test_that("dim(), nrow() and ncol() of a video give the frame size", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  withr::defer(`_releaseVideo`(v))
  frame_dim <- dim(readNext(v))[1:2]

  expect_equal(dim(v), frame_dim)
  expect_equal(nrow(v), frame_dim[1])
  expect_equal(ncol(v), frame_dim[2])
})

test_that("nframes(), frame(), fps() and codec() read a Video", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  withr::defer(`_releaseVideo`(v))

  expect_gt(nframes(v), 0)
  expect_equal(frame(v), 1)
  expect_equal(fps(v), 30, tolerance = 0.01)
  expect_type(codec(v), "character")
  expect_length(codec(v), 1)
})

test_that("release() releases and removes a Video", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))

  expect_output(release(v), "released successfully")
  expect_false(exists("v", inherits = FALSE))
})

test_that("video() names the invalid argument", {
  f <- system.file("sample_vid/Balloon.mp4", package = "Rvision")

  expect_snapshot(error = TRUE, video(1))
  expect_snapshot(error = TRUE, video("a.mp4", api = 1))
})

test_that("dim.Rcpp_Video() names the invalid argument", {
  expect_snapshot(error = TRUE, dim.Rcpp_Video(1))
})

test_that("video() and getProp() reject an unknown name", {
  path <- system.file("sample_vid/Balloon.mp4", package = "Rvision")
  v <- video(path)
  withr::defer(`_releaseVideo`(v))
  expect_snapshot(error = TRUE, video(path, api = "FOO"))
  expect_snapshot(error = TRUE, getProp(v, "FOO"))
})

test_that("readFrame() and readNext() require a target of the frame shape", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  withr::defer(`_releaseVideo`(v))
  small <- zeros(2, 2, 3, "8U")

  expect_error(readFrame(v, 1, target = small), "'target'")
  expect_error(readNext(v, target = small), "'target'")
})

test_that("getProp() reads the property that its name says", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  withr::defer(`_releaseVideo`(v))

  expect_equal(getProp(v, "FRAME_WIDTH"), ncol(v))
  expect_equal(getProp(v, "FRAME_HEIGHT"), nrow(v))
})

test_that("readNext() accepts a gray target and keeps it past the end", {
  # A random temp name can hold a digit run that OpenCV reads as a frame number.
  f <- file.path(withr::local_tempdir(), "frame.png")
  write.Image(zeros(20, 30, 1) + 7, f)
  v <- video(f, api = "IMAGES")
  withr::defer(`_releaseVideo`(v))
  target <- zeros(20, 30, 1, "8U")

  expect_error(readNext(v, target = zeros(20, 30, 3, "8U")), "'target'")
  readNext(v, target = target)
  expect_equal(range(as.array(target)), c(7, 7))
  expect_error(readNext(v, target = target), "No more frames")
  expect_equal(dim(target), c(20, 30, 1))
})
