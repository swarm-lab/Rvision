# col2bgr() warns only for the specified color-loss cases

    Code
      invisible(col2bgr(c("red", "blue"), image = one))
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

---

    Code
      invisible(col2bgr("red", image = two))
    Condition
      Warning:
      The color is not gray and has nonzero red. A 2-channel image uses only blue and green.

# col2bgr() rejects invalid scaling arguments

    Code
      col2bgr("white", scale = scale)
    Condition
      Error in `col2bgr()`:
      ! 'scale' must be TRUE or FALSE.

---

    Code
      col2bgr("white", scale = scale)
    Condition
      Error in `col2bgr()`:
      ! 'scale' must be TRUE or FALSE.

---

    Code
      col2bgr("white", scale = scale)
    Condition
      Error in `col2bgr()`:
      ! 'scale' must be TRUE or FALSE.

---

    Code
      col2bgr("white", scale = scale)
    Condition
      Error in `col2bgr()`:
      ! 'scale' must be TRUE or FALSE.

---

    Code
      col2bgr("white", scale = scale)
    Condition
      Error in `col2bgr()`:
      ! 'scale' must be TRUE or FALSE.

---

    Code
      col2bgr("white", scale = TRUE)
    Condition
      Error in `col2bgr()`:
      ! 'image' must be an Image object.

---

    Code
      col2bgr("white", image = 1)
    Condition
      Error in `col2bgr()`:
      ! 'image' must be an Image object.

---

    Code
      col2bgr("white", warn = NA)
    Condition
      Error in `col2bgr()`:
      ! 'warn' must be TRUE or FALSE.

