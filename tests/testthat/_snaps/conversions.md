# changeColorSpace() names the argument that is not valid

    Code
      changeColorSpace(img, to = "GRAY")
    Condition
      Error in `changeColorSpace()`:
      ! 'from' must be a single string naming the color space of 'image'.

---

    Code
      changeColorSpace(img, "GRAY", gray)
    Condition
      Error in `changeColorSpace()`:
      ! 'to' must be a single string naming the color space to convert to.

---

    Code
      changeColorSpace(img, c("BGR", "RGB"), "GRAY")
    Condition
      Error in `changeColorSpace()`:
      ! 'from' must be a single string naming the color space of 'image'.

---

    Code
      changeColorSpace(1, "BGR", "GRAY")
    Condition
      Error in `changeColorSpace()`:
      ! 'image' must be an Image object.

---

    Code
      changeColorSpace(img, "BGR", "GRAY", target = "bad")
    Condition
      Error in `changeColorSpace()`:
      ! 'target' must be an Image object, "self" or "new".

# changeColorSpace() reports a conversion that does not exist

    Code
      changeColorSpace(img, "BGR", "BGR")
    Condition
      Error:
      ! 'from' and 'to' do not name a conversion (BGR2BGR). See cc_table.

# changeColorSpace() rejects a NULL target

    Code
      changeColorSpace(new_blue(), "BGR", "GRAY", target = NULL)
    Condition
      Error in `changeColorSpace()`:
      ! 'target' must be an Image object, "self" or "new".

# changeBitDepth() names the argument that is not valid

    Code
      changeBitDepth(1, "8U")
    Condition
      Error in `changeBitDepth()`:
      ! 'image' must be an Image object.

---

    Code
      changeBitDepth(img, "8U", target = "bad")
    Condition
      Error in `changeBitDepth()`:
      ! 'target' must be an Image object, "self" or "new".

# changeColorSpace() and changeBitDepth() require a target of the result

    Code
      changeColorSpace(img, "BGR", "GRAY", target = zeros(4, 6, 3, "8U"))
    Condition
      Error in `changeColorSpace()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 1 channel(s) and bit depth 8U.

---

    Code
      changeColorSpace(img, "BGR", "YUV_I420", target = zeros(4, 6, 1, "8U"))
    Condition
      Error in `changeColorSpace()`:
      ! 'target' must be an Image object with 6 rows, 6 columns, 1 channel(s) and bit depth 8U.

---

    Code
      changeColorSpace(zeros(5, 6, 3, "8U"), "BGR", "YUV_I420", target = zeros(6, 6,
        1, "8U"))
    Condition
      Error in `changeColorSpace()`:
      ! 'image' does not have a size that this conversion accepts.

---

    Code
      changeBitDepth(img, "16U", target = zeros(4, 6, 3, "8U"))
    Condition
      Error in `changeBitDepth()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 3 channel(s) and bit depth 16U.

