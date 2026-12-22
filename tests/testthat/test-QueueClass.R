test_that("readNext() on a queue names the valid values of target", {
  q <- structure(list(), class = "Rcpp_Queue")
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
