# A target must have the shape of the result. Each case takes its expected shape
# from the result with target = "new".

set.seed(1)
pixels <- array(sample(0:255, 16 * 20 * 3, replace = TRUE), c(16, 20, 3))
rgb <- changeBitDepth(image(pixels + 0), "8U", 1, "new")
gray <- extractChannel(rgb, 1)
float <- changeBitDepth(gray, "32F", 1, "new")
mask <- zeros(16, 20, 1)
drawCircle(mask, 10, 8, 3, "white", thickness = -1)
k <- matrix(1 / 9, 3, 3)
v3 <- matrix(rep(1 / 3, 3), 1)
camera <- matrix(c(20, 0, 10, 0, 20, 8, 0, 0, 1), 3, byrow = TRUE)

cases <- list(
  blur = function(t) blur(rgb, target = t),
  boxFilter = function(t) boxFilter(rgb, target = t),
  sqrBoxFilter = function(t) sqrBoxFilter(rgb, target = t),
  gaussianBlur = function(t) gaussianBlur(rgb, target = t),
  medianBlur = function(t) medianBlur(rgb, target = t),
  bilateralFilter = function(t) bilateralFilter(rgb, target = t),
  filter2D = function(t) filter2D(rgb, k, target = t),
  sepFilter2D = function(t) sepFilter2D(rgb, v3, v3, target = t),
  scharr = function(t) scharr(rgb, 1, 0, target = t),
  sobel = function(t) sobel(rgb, 1, 0, target = t),
  laplacian = function(t) laplacian(rgb, target = t),
  threshold = function(t) threshold(gray, 100, target = t),
  adaptiveThreshold = function(t) adaptiveThreshold(gray, target = t),
  pyrDown = function(t) pyrDown(rgb, target = t),
  pyrUp = function(t) pyrUp(rgb, target = t),
  morph = function(t) morph(rgb, "erode", target = t),
  morphKernel = function(t) morph(rgb, "dilate", kernel = k * 9, target = t),
  anisotropicDiffusion = function(t) anisotropicDiffusion(rgb, target = t),
  edgePreservingFilter = function(t) edgePreservingFilter(rgb, target = t),
  niBlackThreshold = function(t) {
    niBlackThreshold(gray, 255, "binary", 5, 0.2, target = t)
  },
  thinning = function(t) thinning(mask, target = t),
  flip = function(t) flip(rgb, 0, target = t),
  invert = function(t) invert(rgb, target = t),
  not = function(t) not(rgb, target = t),
  inpaint = function(t) inpaint(rgb, mask, target = t),
  undistort = function(t) undistort(rgb, camera, matrix(0.1, 1, 5), target = t),
  CLAHE = function(t) CLAHE(gray, target = t),
  LUT = function(t) LUT(gray, 255:0, target = t),
  histmatch = function(t) histmatch(gray, gray, target = t),
  histEqGray = function(t) histEq(gray, target = t),
  histEqColor = function(t) histEq(rgb, target = t),
  rotate = function(t) rotate(rgb, "CLOCKWISE", target = t),
  resize = function(t) resize(rgb, fx = 0.5, fy = 0.5, target = t),
  canny = function(t) canny(gray, 50, 100, target = t),
  inRange = function(t) inRange(rgb, 50, 200, target = t),
  distanceTransform = function(t) {
    distanceTransform(mask, distance_type = "L2", target = t)
  },
  changeColorSpace = function(t) {
    changeColorSpace(rgb, "BGR", "HSV", target = t)
  },
  changeBitDepth = function(t) changeBitDepth(rgb, "16U", 256, target = t),
  cloneImage = function(t) cloneImage(rgb, target = t),
  extractChannel = function(t) extractChannel(rgb, 2, target = t),
  border = function(t) border(rgb, 1, target = t),
  tile = function(t) tile(rgb, 2, 3, target = t),
  subImage = function(t) subImage(rgb, 2, 3, 6, 5, target = t),
  pow = function(t) pow(float, 2, target = t),
  sqrt = function(t) sqrt(float, target = t),
  exp = function(t) exp(float, target = t),
  log = function(t) log(float, target = t),
  absdiff = function(t) absdiff(rgb, rgb, target = t),
  bitAnd = function(t) bitAnd(rgb, rgb, target = t),
  bitOr = function(t) bitOr(rgb, rgb, target = t),
  bitNot = function(t) bitNot(rgb, target = t),
  bitMin = function(t) bitMin(rgb, rgb, target = t),
  bitMax = function(t) bitMax(rgb, rgb, target = t),
  compare = function(t) compare(rgb, rgb, "==", target = t),
  compareScalar = function(t) compare(100, rgb, "==", target = t),
  mean = function(t) mean(list(float, float), target = t)
)

# the bit depth of 'target' sets that of the result
free_depth <- list(
  add = function(t) add(rgb, rgb, target = t),
  subtract = function(t) subtract(rgb, rgb, target = t),
  multiply = function(t) multiply(rgb, rgb, target = t),
  divide = function(t) divide(rgb, rgb, target = t),
  addWeighted = function(t) addWeighted(rgb, rgb, target = t),
  sum = function(t) sum(list(float, float), target = t),
  reduce = function(t) reduce(float, 1, "sum", target = t)
)

test_that("every function checks all of the shape of target, and fills it", {
  for (name in c(names(cases), names(free_depth))) {
    fun <- c(cases, free_depth)[[name]]
    ref <- fun("new")
    d <- dim(ref)
    depth <- bitdepth(ref)

    bad <- list(
      rows = zeros(d[1] + 1, d[2], d[3], depth),
      columns = zeros(d[1], d[2] + 1, d[3], depth),
      channels = zeros(d[1], d[2], if (d[3] == 1) 3 else 1, depth)
    )
    if (name %in% names(cases)) {
      bad$depth <- zeros(d[1], d[2], d[3], if (depth == "8U") "16U" else "8U")
    }
    for (what in names(bad)) {
      expect_error(fun(bad[[what]]), "'target'", info = paste(name, what))
    }

    target <- zeros(d[1], d[2], d[3], depth) + 7
    fun(target)
    expect_equal(as.array(target), as.array(ref), info = name)
  }
})

test_that("targets with another accepted bit depth are used", {
  for (fun in free_depth[c("add", "subtract", "multiply", "divide")]) {
    target <- zeros(16, 20, 3, "32F")
    fun(target)
    expect_equal(bitdepth(target), "32F")
  }

  double <- changeBitDepth(gray, "64F", 1, "new")
  target <- zeros(16, 20, 1, "64F")
  sqrBoxFilter(double, target = target)
  expect_equal(bitdepth(target), "64F")

  mean(list(float, float), target = target)
  expect_equal(as.array(target), as.array(double))

  target <- zeros(16, 20, 1, "8U")
  distanceTransform(mask, distance_type = "L1", target = target)
  expect_gt(max(as.array(target)), 0)

  target <- zeros(16, 20, 1, "16U")
  connectedComponents(mask, target = target)
  expect_equal(max(as.array(target)), 1)
})

test_that("connectedComponents() checks all of the shape of target", {
  for (target in list(
    zeros(17, 20, 1, "32S"),
    zeros(16, 21, 1, "32S"),
    zeros(16, 20, 3, "32S"),
    zeros(16, 20, 1, "8U")
  )) {
    expect_error(connectedComponents(mask, target = target), "'target'")
  }
  target <- zeros(16, 20, 1, "32S")
  connectedComponents(mask, target = target)
  expect_equal(max(as.array(target)), 1)
})
