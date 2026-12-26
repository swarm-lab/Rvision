# filters name the Image object they need

    Code
      filter2D(1, matrix(1, 3, 3))
    Condition
      Error in `filter2D()`:
      ! 'image' must be an Image object.

---

    Code
      sepFilter2D(1, 1, 1)
    Condition
      Error in `sepFilter2D()`:
      ! 'image' must be an Image object.

---

    Code
      gaussianBlur(1)
    Condition
      Error in `gaussianBlur()`:
      ! 'image' must be an Image object.

---

    Code
      boxFilter(1)
    Condition
      Error in `boxFilter()`:
      ! 'image' must be an Image object.

---

    Code
      blur(1)
    Condition
      Error in `blur()`:
      ! 'image' must be an Image object.

---

    Code
      medianBlur(1)
    Condition
      Error in `medianBlur()`:
      ! 'image' must be an Image object.

---

    Code
      sqrBoxFilter(1)
    Condition
      Error in `sqrBoxFilter()`:
      ! 'image' must be an Image object.

---

    Code
      scharr(1)
    Condition
      Error in `scharr()`:
      ! 'image' must be an Image object.

---

    Code
      sobel(1)
    Condition
      Error in `sobel()`:
      ! 'image' must be an Image object.

---

    Code
      laplacian(1)
    Condition
      Error in `laplacian()`:
      ! 'image' must be an Image object.

---

    Code
      spatialGradient(1)
    Condition
      Error in `spatialGradient()`:
      ! 'image' must be an Image object.

---

    Code
      adaptiveThreshold(1)
    Condition
      Error in `adaptiveThreshold()`:
      ! 'image' must be an Image object.

---

    Code
      threshold(1)
    Condition
      Error in `threshold()`:
      ! 'image' must be an Image object.

---

    Code
      autothreshold(1)
    Condition
      Error in `autothreshold()`:
      ! 'image' must be an Image object.

---

    Code
      invert(1)
    Condition
      Error in `invert()`:
      ! 'image' must be an Image object.

---

    Code
      pyrDown(1)
    Condition
      Error in `pyrDown()`:
      ! 'image' must be an Image object.

---

    Code
      pyrUp(1)
    Condition
      Error in `pyrUp()`:
      ! 'image' must be an Image object.

# filters name the valid values of target

    Code
      filter2D(img, k, target = "x")
    Condition
      Error in `filter2D()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      sepFilter2D(img, 1, 1, target = "x")
    Condition
      Error in `sepFilter2D()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      gaussianBlur(img, target = "x")
    Condition
      Error in `gaussianBlur()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      boxFilter(img, target = "x")
    Condition
      Error in `boxFilter()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      blur(img, target = "x")
    Condition
      Error in `blur()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      medianBlur(img, 3, target = "x")
    Condition
      Error in `medianBlur()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      sqrBoxFilter(img, target = "x")
    Condition
      Error in `sqrBoxFilter()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      scharr(img, target = "x")
    Condition
      Error in `scharr()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      sobel(img, target = "x")
    Condition
      Error in `sobel()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      laplacian(img, target = "x")
    Condition
      Error in `laplacian()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      bilateralFilter(img, target = "x")
    Condition
      Error in `bilateralFilter()`:
      ! 'target' must be an Image object or "new".

---

    Code
      adaptiveThreshold(img, target = "x")
    Condition
      Error in `adaptiveThreshold()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      threshold(img, target = "x")
    Condition
      Error in `threshold()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      invert(img, target = "x")
    Condition
      Error in `invert()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      pyrDown(img, target = "x")
    Condition
      Error in `pyrDown()`:
      ! 'target' must be an Image object or "new".

---

    Code
      pyrUp(img, target = "x")
    Condition
      Error in `pyrUp()`:
      ! 'target' must be an Image object or "new".

# pyrUp() returns the size given by output_size

    Code
      pyrUp(small, output_size = c(4, 8))
    Condition
      Error in `pyrUp()`:
      ! 'output_size' must contain two whole numbers, each equal to twice the size of 'image', or 1 less or 1 more than that if it is odd.

