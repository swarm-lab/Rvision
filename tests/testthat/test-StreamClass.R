test_that("readNext() on a stream names the valid values of target", {
  local_mocked_bindings(`_isOpenedStream` = function(stream) TRUE)
  s <- structure(list(), class = "Rcpp_Stream")
  expect_snapshot(error = TRUE, readNext(s, target = "x"))
})

test_that("getProp() and setProp() on a stream check their arguments", {
  local_mocked_bindings(`_isOpenedStream` = function(stream) TRUE)
  s <- structure(list(), class = "Rcpp_Stream")
  expect_snapshot(error = TRUE, getProp(s, 1))
  expect_snapshot(error = TRUE, setProp(s, "POS_FRAMES", "a"))
})

test_that("dim.Rcpp_Stream() names the invalid argument", {
  expect_snapshot(error = TRUE, dim.Rcpp_Stream(1))
})

test_that("stream() names the invalid argument", {
  expect_snapshot(error = TRUE, stream())
  expect_snapshot(error = TRUE, stream(NA_character_))
  expect_snapshot(error = TRUE, stream("a", api = 1))
})

test_that("stream() keeps a string of class AsIs", {
  expect_no_warning(
    expect_error(
      stream(I(tempfile())),
      "Could not open the stream.",
      fixed = TRUE
    )
  )
})

test_that("readNext() on a stream requires a target of the frame size", {
  reads <- 0
  local_mocked_bindings(
    `_isOpenedStream` = function(stream) TRUE,
    `_dimStream` = function(stream) c(4, 6),
    `_readNextStream` = function(stream, target) reads <<- reads + 1
  )
  s <- structure(list(), class = "Rcpp_Stream")

  expect_error(readNext(s, target = zeros(2, 6, 3, "8U")), "'target'")
  expect_error(readNext(s, target = zeros(4, 2, 3, "8U")), "'target'")
  expect_equal(reads, 0)
  readNext(s, target = zeros(4, 6, 3, "8U"))
  expect_equal(reads, 1)
})
