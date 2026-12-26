test_that("readNext() on a queue names the valid values of target", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  q <- queue(v, size = 3)
  expect_snapshot(error = TRUE, readNext(q, target = "x"))
})

test_that("readNext() on a queue returns a frame of the size of the video", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  q <- queue(v, size = 3)
  for (i in 1:50) {
    if (!empty(q)) {
      break
    }
    Sys.sleep(0.1)
  }
  skip_if(empty(q), "The queue did not fill.")

  expect_equal(dim(readNext(q)), c(dim(v), 3))
})

test_that("dim(), nrow() and ncol() of a queue give the size of the video", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  q <- queue(v, size = 3)

  expect_equal(dim(q), c(nrow(v), ncol(v)))
  expect_equal(nrow(q), nrow(v))
  expect_equal(ncol(q), ncol(v))
})

test_that("dim.Rcpp_Queue() names the invalid argument", {
  expect_snapshot(error = TRUE, dim.Rcpp_Queue(1))
})

test_that("frame() gives an error when a queue has no unread frame", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  # A long delay keeps the queue thread from reading again
  q <- queue(v, size = 3, delay = 1e9)
  for (i in 1:50) {
    if (!empty(q)) {
      break
    }
    Sys.sleep(0.1)
  }
  skip_if(empty(q), "The queue did not read a frame in time.")

  expect_equal(frame(q), 1)
  reset(q)
  expect_snapshot(error = TRUE, frame(q))
})

test_that("the state functions of a queue follow its content", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  # A long delay keeps the queue thread from reading again
  q <- queue(v, size = 3, delay = 1e9)
  for (i in 1:50) {
    if (!empty(q)) {
      break
    }
    Sys.sleep(0.1)
  }
  skip_if(empty(q), "The queue did not read a frame in time.")

  expect_equal(capacity(q), 3)
  expect_equal(length(q), 1)
  expect_false(full(q))
  reset(q)
  expect_true(empty(q))
  expect_equal(length(q), 0)
})

test_that("frame() and length() of a queue name the invalid argument", {
  expect_snapshot(error = TRUE, frame.Rcpp_Queue(1))
  expect_snapshot(error = TRUE, length.Rcpp_Queue(1))
})

test_that("deleting a queue does not wait for its delay", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  q <- queue(v, size = 3, delay = 1e9)
  Sys.sleep(0.5)
  time <- system.time({
    rm(q)
    gc()
  })

  expect_lt(time[["elapsed"]], 5)
})

test_that("queue() names the invalid argument", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))

  expect_snapshot(error = TRUE, queue(v, size = "a"))
  expect_snapshot(error = TRUE, queue(v, size = NA))
  expect_snapshot(error = TRUE, queue(v, delay = "a"))
})

test_that("a source in a queue cannot be read until the queue is released", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  q <- queue(v, size = 3)

  expect_snapshot(error = TRUE, readNext(v))
  expect_snapshot(error = TRUE, readFrame(v, 1))
  expect_snapshot(error = TRUE, setProp(v, "POS_FRAMES", 1))
  expect_snapshot(error = TRUE, release(v))
  expect_snapshot(error = TRUE, queue(v))
  expect_output(print(v))
  expect_true(is.na(nframes(v)))
  expect_equal(dim(v), dim(q))

  release(q)
  expect_no_error(readNext(v))

  q <- queue(v, size = 3)
  rm(q)
  invisible(gc())
  expect_no_error(readNext(v))
})

test_that("release() closes a queue for every reference to it", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  q <- queue(v, size = 3)
  keep <- q

  expect_output(release(q), "released successfully")
  expect_false(exists("q", inherits = FALSE))
  expect_false(isQueue(keep))
  expect_snapshot(error = TRUE, length(keep))
  expect_snapshot(error = TRUE, dim(keep))
  expect_equal(dim(readNext(v)), c(dim(v), 3))
})

test_that("queue() rejects a wrong overflow", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  withr::defer(`_releaseVideo`(v))
  expect_snapshot(error = TRUE, queue(v, overflow = 2))
  expect_snapshot(error = TRUE, queue(v, overflow = 5))
})

test_that("readNext() on a queue requires a target of the frame shape", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  withr::defer(`_releaseVideo`(v))
  q <- queue(v, size = 3)
  withr::defer(release(q))

  expect_error(readNext(q, target = zeros(2, 2, 3, "8U")), "'target'")
})
