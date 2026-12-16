test_that("readFrame() and readNext() on a video name the valid values of target", {
  v <- video(system.file("sample_vid/Balloon.mp4", package = "Rvision"))
  withr::defer(v$release())

  expect_snapshot(error = TRUE, readFrame(v, 1, target = "x"))
  expect_snapshot(error = TRUE, readNext(v, target = "x"))
})
