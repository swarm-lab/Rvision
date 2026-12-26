# undistort() names the valid values of target

    Code
      undistort(img, k, matrix(0, 1, 5), target = "x")
    Condition
      Error in `undistort()`:
      ! 'target' must be an Image object or "new".

# remap() scales border color and alpha for new and Image targets

    Code
      invisible(remap(one, map, map, border_color = "red"))
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

---

    Code
      invisible(remap(two, map, map, border_color = "red"))
    Condition
      Warning:
      The color is not gray and has nonzero red. A 2-channel image uses only blue and green.

# remap() names the valid values of border_type

    Code
      remap(img, map, map, border_type = "x")
    Condition
      Error in `remap()`:
      ! 'border_type' must be one of: constant, replicate, reflect, wrap, reflect_101, transparent.

# remap() names the valid values of target

    Code
      remap(img, map, map, target = "x")
    Condition
      Error in `remap()`:
      ! 'target' must be an Image object or "new".

