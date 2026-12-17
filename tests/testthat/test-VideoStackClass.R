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

test_that("[<- on a VideoStack assigns a Video, a list of Videos or NULL", {
  path <- system.file("sample_vid/Balloon.mp4", package = "Rvision")
  s <- videoStack(path)
  v1 <- video(path)
  v2 <- video(path)
  withr::defer({
    v1$release()
    v2$release()
  })
  n <- v1$nframes()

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
  withr::defer(v$release())

  expect_snapshot(error = TRUE, `[<-.VideoStack`(s, 3, v))
})
