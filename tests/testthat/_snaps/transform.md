# warp functions reject fractional and zero output sizes

    Code
      warpAffine(img, affine, output_size = c(3.5, 4))
    Condition
      Error in `warpAffine()`:
      ! 'output_size' must contain two finite whole numbers between 1 and 2147483647.

---

    Code
      warpAffine(img, affine, output_size = c(0, 4))
    Condition
      Error in `warpAffine()`:
      ! 'output_size' must contain two finite whole numbers between 1 and 2147483647.

---

    Code
      warpAffine(img, affine, output_size = c(NA, 4))
    Condition
      Error in `warpAffine()`:
      ! 'output_size' must contain two finite whole numbers between 1 and 2147483647.

---

    Code
      warpAffine(img, affine, output_size = c(-1, 4))
    Condition
      Error in `warpAffine()`:
      ! 'output_size' must contain two finite whole numbers between 1 and 2147483647.

---

    Code
      warpPerspective(img, diag(3), output_size = c(3.5, 4))
    Condition
      Error in `warpPerspective()`:
      ! 'output_size' must contain two finite whole numbers between 1 and 2147483647.

---

    Code
      warpPerspective(img, diag(3), output_size = c(0, 4))
    Condition
      Error in `warpPerspective()`:
      ! 'output_size' must contain two finite whole numbers between 1 and 2147483647.

---

    Code
      warpPerspective(img, diag(3), output_size = c(NA, 4))
    Condition
      Error in `warpPerspective()`:
      ! 'output_size' must contain two finite whole numbers between 1 and 2147483647.

---

    Code
      warpPerspective(img, diag(3), output_size = c(-1, 4))
    Condition
      Error in `warpPerspective()`:
      ! 'output_size' must contain two finite whole numbers between 1 and 2147483647.

# the warp functions require a target of the expected shape

    Code
      warp(target = zeros(4, 7, 1, "8U"))
    Condition
      Error in `warpAffine()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 1 channel(s) and bit depth 8U.

---

    Code
      warp(target = zeros(4, 6, 3, "8U"))
    Condition
      Error in `warpAffine()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 1 channel(s) and bit depth 8U.

---

    Code
      warp(target = zeros(4, 6, 1, "16U"))
    Condition
      Error in `warpAffine()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 1 channel(s) and bit depth 8U.

---

    Code
      warp(target = zeros(4, 6, 1, "8U"), output_size = size)
    Condition
      Error in `warpAffine()`:
      ! 'output_size' must contain two finite whole numbers between 1 and 2147483647.

---

    Code
      warp(target = zeros(4, 6, 1, "8U"), output_size = size)
    Condition
      Error in `warpAffine()`:
      ! 'output_size' must contain two finite whole numbers between 1 and 2147483647.

---

    Code
      warp(target = zeros(4, 7, 1, "8U"))
    Condition
      Error in `warpPerspective()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 1 channel(s) and bit depth 8U.

---

    Code
      warp(target = zeros(4, 6, 3, "8U"))
    Condition
      Error in `warpPerspective()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 1 channel(s) and bit depth 8U.

---

    Code
      warp(target = zeros(4, 6, 1, "16U"))
    Condition
      Error in `warpPerspective()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 1 channel(s) and bit depth 8U.

---

    Code
      warp(target = zeros(4, 6, 1, "8U"), output_size = size)
    Condition
      Error in `warpPerspective()`:
      ! 'output_size' must contain two finite whole numbers between 1 and 2147483647.

---

    Code
      warp(target = zeros(4, 6, 1, "8U"), output_size = size)
    Condition
      Error in `warpPerspective()`:
      ! 'output_size' must contain two finite whole numbers between 1 and 2147483647.

---

    Code
      warp(target = zeros(4, 7, 1, "8U"))
    Condition
      Error in `warpPolar()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 1 channel(s) and bit depth 8U.

---

    Code
      warp(target = zeros(4, 6, 3, "8U"))
    Condition
      Error in `warpPolar()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 1 channel(s) and bit depth 8U.

---

    Code
      warp(target = zeros(4, 6, 1, "16U"))
    Condition
      Error in `warpPolar()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 1 channel(s) and bit depth 8U.

---

    Code
      warp(target = zeros(4, 6, 1, "8U"), output_size = size)
    Condition
      Error in `warpPolar()`:
      ! 'output_size' must contain two finite whole numbers between 1 and 2147483647.

---

    Code
      warp(target = zeros(4, 6, 1, "8U"), output_size = size)
    Condition
      Error in `warpPolar()`:
      ! 'output_size' must contain two finite whole numbers between 1 and 2147483647.

# warpPolar() validates its arguments

    Code
      warpPolar(disc, mode = "bad")
    Condition
      Error in `warpPolar()`:
      ! mode must be 'linear' or 'log'.

---

    Code
      warpPolar(disc, target = "bad")
    Condition
      Error in `warpPolar()`:
      ! 'target' must be an Image object or "new".

---

    Code
      warpPolar(1)
    Condition
      Error in `warpPolar()`:
      ! 'image' is not an Image object.

# rotate() names the valid values of target

    Code
      rotate(img, target = "x")
    Condition
      Error in `rotate()`:
      ! 'target' must be an Image object or "new".

# warpAffine() names the valid values of border_type and target

    Code
      warpAffine(img, m, border_type = "x")
    Condition
      Error in `warpAffine()`:
      ! 'border_type' must be one of: constant, replicate, reflect, wrap, reflect_101, transparent.

---

    Code
      warpAffine(img, m, target = "x")
    Condition
      Error in `warpAffine()`:
      ! 'target' must be an Image object, "self" or "new".

# warpPerspective() names the valid values of border_type and target

    Code
      warpPerspective(img, m, border_type = "x")
    Condition
      Error in `warpPerspective()`:
      ! 'border_type' must be one of: constant, replicate, reflect, wrap, reflect_101, transparent.

---

    Code
      warpPerspective(img, m, target = "x")
    Condition
      Error in `warpPerspective()`:
      ! 'target' must be an Image object, "self" or "new".

# distanceTransform() names the valid values of target

    Code
      distanceTransform(img, target = "x")
    Condition
      Error in `distanceTransform()`:
      ! 'target' must be an Image object, "self" or "new".

# LUT() names the valid values of target

    Code
      LUT(img, 0:255, target = "x")
    Condition
      Error in `LUT()`:
      ! 'target' must be an Image object, "self" or "new".

# histEq() names the valid values of target

    Code
      histEq(gray, target = "x")
    Condition
      Error in `histEq()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      histEq(color, target = "x")
    Condition
      Error in `histEq()`:
      ! 'target' must be an Image object, "self" or "new".

# concatenate() rejects bad arguments and mixed devices

    Code
      concatenate(a, a, NA_character_)
    Condition
      Error in `concatenate()`:
      ! 'direction' must be "vertical" or "horizontal".

---

    Code
      concatenate(a, a, NULL)
    Condition
      Error in `concatenate()`:
      ! 'direction' must be "vertical" or "horizontal".

---

    Code
      concatenate(a, a, c("vertical", "horizontal"))
    Condition
      Error in `concatenate()`:
      ! 'direction' must be "vertical" or "horizontal".

---

    Code
      concatenate(a, a, target = NULL)
    Condition
      Error in `concatenate()`:
      ! 'target' must be an Image object or "new".

---

    Code
      concatenate(a, gpu)
    Condition
      Error in `concatenate()`:
      ! 'image1', 'image2' and 'target' must all be on the same device (CPU or GPU).

---

    Code
      concatenate(a, a, target = gpu_target)
    Condition
      Error in `concatenate()`:
      ! 'image1', 'image2' and 'target' must all be on the same device (CPU or GPU).

---

    Code
      concatenate(a, a, target = zeros(5, 3, 1))
    Condition
      Error in `concatenate()`:
      ! 'target' must be an Image object with 4 rows, 3 columns, 1 channel(s) and bit depth 8U.

# concatenate() names the valid values of target

    Code
      concatenate(a, a, "vertical", target = "x")
    Condition
      Error in `concatenate()`:
      ! 'target' must be an Image object or "new".

---

    Code
      concatenate(a, a, "horizontal", target = "x")
    Condition
      Error in `concatenate()`:
      ! 'target' must be an Image object or "new".

# reduce() names the valid values of target

    Code
      reduce(img, 1, target = "x")
    Condition
      Error in `reduce()`:
      ! 'target' must be an Image object or "new".

# CLAHE() names the valid values of target

    Code
      CLAHE(img, target = "x")
    Condition
      Error in `CLAHE()`:
      ! 'target' must be an Image object, "self" or "new".

# CLAHE() names the valid bit depths

    Code
      CLAHE(img)
    Condition
      Error in `CLAHE()`:
      ! 'image' must be an 8U or 16U Image object.

# warp borders scale color and alpha for all target forms

    Code
      invisible(warp(one, border_color = "red"))
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

---

    Code
      invisible(warp(two, border_color = "red"))
    Condition
      Warning:
      The color is not gray and has nonzero red. A 2-channel image uses only blue and green.

---

    Code
      invisible(warp(one, border_color = "red"))
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

---

    Code
      invisible(warp(two, border_color = "red"))
    Condition
      Warning:
      The color is not gray and has nonzero red. A 2-channel image uses only blue and green.

# floodFill() scales a float color and reports lost colors

    Code
      invisible(floodFill(one, color = "red"))
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

# the transform functions require a target of the result shape

    Code
      distanceTransform(img, "L2", target = zeros(4, 6, 1, "8U"))
    Condition
      Error in `distanceTransform()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 1 channel(s) and bit depth 32F.

