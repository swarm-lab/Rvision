# addWeighted() names the valid values of target

    Code
      addWeighted(img, img, target = "x")
    Condition
      Error in `addWeighted()`:
      ! 'target' must be an Image object, "self" or "new".

# pow() names the valid values of target

    Code
      pow(img, 2, target = "x")
    Condition
      Error in `pow()`:
      ! 'target' must be an Image object, "self" or "new".

# pow(), sqrt(), exp() and log() require a target like x

    Code
      f(zeros(4, 7, 1, "32F"))
    Condition
      Error in `pow()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 1 channel(s) and bit depth 32F.

---

    Code
      f(zeros(4, 7, 1, "32F"))
    Condition
      Error in `sqrt()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 1 channel(s) and bit depth 32F.

---

    Code
      f(zeros(4, 7, 1, "32F"))
    Condition
      Error in `exp()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 1 channel(s) and bit depth 32F.

---

    Code
      f(zeros(4, 7, 1, "32F"))
    Condition
      Error in `log()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 1 channel(s) and bit depth 32F.

---

    Code
      log(img, target = zeros(4, 7, 1, "32F"))
    Condition
      Error in `log()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 1 channel(s) and bit depth 32F.

---

    Code
      log(img, base = 2)
    Condition
      Error in `log()`:
      ! 'log()' on an Image object accepts only 'x' and 'target'.

