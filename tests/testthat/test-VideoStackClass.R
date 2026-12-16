test_that("[[<- on a VideoStack names the index that is out of range", {
  path <- system.file("sample_vid/Balloon.mp4", package = "Rvision")
  s <- videoStack(path)
  v <- video(path)
  withr::defer(v$release())

  expect_snapshot(error = TRUE, `[[<-.VideoStack`(s, 3, v))
})

test_that("readFrame() and readNext() on a VideoStack name the valid values of target", {
  s <- videoStack(system.file("sample_vid/Balloon.mp4", package = "Rvision"))

  expect_snapshot(error = TRUE, readFrame(s, 1, target = "x"))
  expect_snapshot(error = TRUE, readNext(s, target = "x"))
})
