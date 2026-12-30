# a restored Image does not reach C++

    Code
      dim(x)
    Condition
      Error in `dim.Rcpp_Image()`:
      ! 'x' must be an Image object that was not restored from a file.

---

    Code
      onGPU(x)
    Condition
      Error in `onGPU()`:
      ! 'x' must be an Image object that was not restored from a file.

---

    Code
      simpleBlobDetector(x)
    Condition
      Error in `simpleBlobDetector()`:
      ! 'image' must be an Image object.

# functions with a mask reject a restored Image

    Code
      mean(img, mask = mask)
    Condition
      Error in `mean.Rcpp_Image()`:
      ! 'mask' must be an Image object or NA.

---

    Code
      computeECC(img, img, mask)
    Condition
      Error in `computeECC()`:
      ! 'mask' must be an Image object.

---

    Code
      findTransformECC(img, img, mask = mask)
    Condition
      Error in `findTransformECC()`:
      ! 'mask' must be an Image object.

---

    Code
      matchTemplate(img, img, "SQDIFF", mask = mask)
    Condition
      Error in `matchTemplate()`:
      ! 'mask' must be an Image object.

# an invalid window or output argument is not ignored

    Code
      phaseCorrelate(img, img, window = bad)
    Condition
      Error in `phaseCorrelate()`:
      ! 'window' must be an Image object or NULL.

---

    Code
      cartToPolar(img, img, magnitude = bad)
    Condition
      Error in `cartToPolar()`:
      ! 'magnitude' must be an Image object or "new".

---

    Code
      cartToPolar(img, img, angle = bad)
    Condition
      Error in `cartToPolar()`:
      ! 'angle' must be an Image object or "new".

---

    Code
      polarToCart(img, img, x = bad)
    Condition
      Error in `polarToCart()`:
      ! 'x' must be an Image object or "new".

---

    Code
      polarToCart(img, img, y = bad)
    Condition
      Error in `polarToCart()`:
      ! 'y' must be an Image object or "new".

# a restored Image error names the argument and the call

    Code
      add(img, x)
    Condition
      Error in `add()`:
      ! 'e2' must be an Image object that was not restored from a file.

# a restored Video does not reach C++

    Code
      dim(x)
    Condition
      Error in `dim.Rcpp_Video()`:
      ! 'x' must be a Video object that was not restored from a file.

---

    Code
      queue(x)
    Condition
      Error in `queue()`:
      ! 'x' must be a Video or Stream object.

# a restored Queue does not reach C++

    Code
      dim(x)
    Condition
      Error in `dim.Rcpp_Queue()`:
      ! 'x' must be a Queue object that was not restored from a file.

---

    Code
      readNext(x)
    Condition
      Error in `readNext.Rcpp_Queue()`:
      ! 'x' must be a Queue object.

---

    Code
      readNext(x, target = zeros(2, 2))
    Condition
      Error in `readNext.Rcpp_Queue()`:
      ! 'x' must be a Queue object.

# a Stream with a null pointer does not reach C++

    Code
      dim(x)
    Condition
      Error in `dim.Rcpp_Stream()`:
      ! 'x' must be a Stream object that was not restored from a file.

