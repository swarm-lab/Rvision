# arithmetic and bitwise operators name the valid values of target

    Code
      add(img, img, "x")
    Condition
      Error in `add()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      subtract(img, img, "x")
    Condition
      Error in `subtract()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      multiply(img, img, "x")
    Condition
      Error in `multiply()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      divide(img, img, "x")
    Condition
      Error in `divide()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      absdiff(img, img, "x")
    Condition
      Error in `absdiff()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      bitMin(img, img, "x")
    Condition
      Error in `bitMin()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      bitMax(img, img, "x")
    Condition
      Error in `bitMax()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      bitAnd(img, img, "x")
    Condition
      Error in `bitAnd()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      bitOr(img, img, "x")
    Condition
      Error in `bitOr()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      bitNot(img, "x")
    Condition
      Error in `bitNot()`:
      ! 'target' must be an Image object, "self" or "new".

# compare() names the valid values of target

    Code
      compare(img, img, "==", "x")
    Condition
      Error in `compare()`:
      ! 'target' must be an Image object, "self" or "new".

# exp(), log() and sqrt() name the valid values of target

    Code
      exp(img, target = "x")
    Condition
      Error in `exp()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      log(img, target = "x")
    Condition
      Error in `.local()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      sqrt(img, target = "x")
    Condition
      Error in `sqrt()`:
      ! 'target' must be an Image object, "self" or "new".

# sum() on a list names the valid values of target

    Code
      sum(list(img), target = "x")
    Condition
      Error in `sum()`:
      ! 'target' must be an Image object or "new".

# the operator functions require a target of the result shape

    Code
      add(img, img, wrong)
    Condition
      Error in `add()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 3 channel(s) and bit depth 8U.

---

    Code
      compare(img, 1, "==", zeros(4, 6, 3, "16U"))
    Condition
      Error in `compare()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 3 channel(s) and bit depth 8U.

---

    Code
      absdiff(img, 1, zeros(4, 6, 3, "16U"))
    Condition
      Error in `absdiff()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 3 channel(s) and bit depth 8U.

