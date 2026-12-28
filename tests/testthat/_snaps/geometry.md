# resize() names the valid values of target

    Code
      resize(img, height = 5, width = 5, target = "x")
    Condition
      Error in `resize()`:
      ! 'target' must be an Image object or "new".

# resize() rejects invalid sizes

    Code
      resize(img, height = NA, width = 2)
    Condition
      Error in `resize()`:
      ! 'height' must be a single finite number above 0.

---

    Code
      resize(img, height = 2, width = Inf)
    Condition
      Error in `resize()`:
      ! 'width' must be a single finite number above 0.

---

    Code
      resize(img, fx = 0, fy = 1)
    Condition
      Error in `resize()`:
      ! 'fx' must be a single finite number above 0.

---

    Code
      resize(img, fx = 1, fy = c(1, 2))
    Condition
      Error in `resize()`:
      ! 'fy' must be a single finite number above 0.

---

    Code
      resize(img, fx = 0.1, fy = 0.1)
    Condition
      Error in `resize()`:
      ! 'height', 'width', 'fx' and 'fy' must give from 1 to 2147483647 rows and columns.

---

    Code
      resize(img, fx = 1e+10, fy = 1)
    Condition
      Error in `resize()`:
      ! 'height', 'width', 'fx' and 'fy' must give from 1 to 2147483647 rows and columns.

---

    Code
      resize(img, height = 2^30, width = 2^30)
    Condition
      Error in `resize()`:
      ! 'height', 'width', 'fx' and 'fy' set an image size above the memory limit, see mem.maxVSize().

---

    Code
      resize(img, height = 2^30, width = 2^30, target = target)
    Condition
      Error in `resize()`:
      ! 'height', 'width', 'fx' and 'fy' set an image size above the memory limit, see mem.maxVSize().

# flip() names the Image object it needs

    Code
      flip("x")
    Condition
      Error in `flip()`:
      ! 'image' must be an Image object.

# flip() names the valid values of target

    Code
      flip(img, target = "x")
    Condition
      Error in `flip()`:
      ! 'target' must be an Image object, "self" or "new".

# resize() rejects an interpolation, integer64 or target it cannot use

    Code
      resize(img, 2, 2, interpolation = 2)
    Condition
      Error in `resize()`:
      ! 'interpolation' must be one of: nearest, linear, cubic, area, Lanczos, exact
    Code
      resize(img, 2, 2, interpolation = "x")
    Condition
      Error in `resize()`:
      ! 'interpolation' must be one of: nearest, linear, cubic, area, Lanczos, exact
    Code
      resize(img, 2, 2, interpolation = c("linear", "cubic"))
    Condition
      Error in `resize()`:
      ! 'interpolation' must be one of: nearest, linear, cubic, area, Lanczos, exact
    Code
      resize(img, big, 2)
    Condition
      Error in `resize()`:
      ! 'height' must be a single finite number above 0.
    Code
      resize(img, fx = big, fy = 1)
    Condition
      Error in `resize()`:
      ! 'fx' must be a single finite number above 0.
    Code
      resize(img, 2, 2, target = NULL)
    Condition
      Error in `resize()`:
      ! 'target' must be an Image object or "new".

