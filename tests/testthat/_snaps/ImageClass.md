# readMulti() reports a file that is not an image

    Code
      readMulti(file)
    Condition
      Error in `readMulti()`:
      ! Could not read 'x' as a multi-page image. Check that the file is a valid multi-page image such as a TIFF.

# pget() and pset() reject NA and fractional coordinates

    Code
      pget(img, NA, 1)
    Condition
      Error in `pget()`:
      ! 'x' and 'y' must not contain NA.

---

    Code
      pget(img, 1, NA)
    Condition
      Error in `pget()`:
      ! 'x' and 'y' must not contain NA.

---

    Code
      pget(img, 1.5, 1)
    Condition
      Error in `pget()`:
      ! 'x' and 'y' must be whole numbers.

---

    Code
      pget(img, 1, 1.5)
    Condition
      Error in `pget()`:
      ! 'x' and 'y' must be whole numbers.

---

    Code
      pset(img, NA, 1, "white")
    Condition
      Error in `pset()`:
      ! 'x' and 'y' must not contain NA.

---

    Code
      pset(img, 1, NA, "white")
    Condition
      Error in `pset()`:
      ! 'x' and 'y' must not contain NA.

---

    Code
      pset(img, 1.5, 1, "white")
    Condition
      Error in `pset()`:
      ! 'x' and 'y' must be whole numbers.

---

    Code
      pset(img, 1, 1.5, "white")
    Condition
      Error in `pset()`:
      ! 'x' and 'y' must be whole numbers.

# pset() leaves the image unchanged when it rejects coordinates

    Code
      pset(img, c(1, 1.5), c(1, 1), matrix(c(200, 100), nrow = 1))
    Condition
      Error in `pset()`:
      ! 'x' and 'y' must be whole numbers.

# zeros() and ones() reject NA and negative sizes

    Code
      zeros(NA, 3)
    Condition
      Error in `zeros()`:
      ! 'nrow' and 'ncol' must not contain NA.

---

    Code
      zeros(3, NA)
    Condition
      Error in `zeros()`:
      ! 'nrow' and 'ncol' must not contain NA.

---

    Code
      zeros(-1, 3)
    Condition
      Error in `zeros()`:
      ! 'nrow' and 'ncol' must not be negative.

---

    Code
      zeros(3, -1)
    Condition
      Error in `zeros()`:
      ! 'nrow' and 'ncol' must not be negative.

---

    Code
      ones(NA, 3)
    Condition
      Error in `ones()`:
      ! 'nrow' and 'ncol' must not contain NA.

---

    Code
      ones(3, NA)
    Condition
      Error in `ones()`:
      ! 'nrow' and 'ncol' must not contain NA.

---

    Code
      ones(-1, 3)
    Condition
      Error in `ones()`:
      ! 'nrow' and 'ncol' must not be negative.

---

    Code
      ones(3, -1)
    Condition
      Error in `ones()`:
      ! 'nrow' and 'ncol' must not be negative.

# border() rejects NA and negative sizes

    Code
      border(img, NA, 1, 1, 1)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must not contain NA.

---

    Code
      border(img, 1, NA, 1, 1)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must not contain NA.

---

    Code
      border(img, 1, 1, NA, 1)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must not contain NA.

---

    Code
      border(img, 1, 1, 1, NA)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must not contain NA.

---

    Code
      border(img, -1, 1, 1, 1)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must not be negative.

---

    Code
      border(img, 1, -1, 1, 1)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must not be negative.

---

    Code
      border(img, 1, 1, -1, 1)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must not be negative.

---

    Code
      border(img, 1, 1, 1, -1)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must not be negative.

# subImage() rejects NA coordinates and NA or negative sizes

    Code
      subImage(img, NA, 1, 2, 2)
    Condition
      Error in `subImage()`:
      ! 'x', 'y', 'width' and 'height' must not contain NA.

---

    Code
      subImage(img, 1, NA, 2, 2)
    Condition
      Error in `subImage()`:
      ! 'x', 'y', 'width' and 'height' must not contain NA.

---

    Code
      subImage(img, 1, 1, NA, 2)
    Condition
      Error in `subImage()`:
      ! 'x', 'y', 'width' and 'height' must not contain NA.

---

    Code
      subImage(img, 1, 1, 2, NA)
    Condition
      Error in `subImage()`:
      ! 'x', 'y', 'width' and 'height' must not contain NA.

---

    Code
      subImage(img, 1, 1, -1, 2)
    Condition
      Error in `subImage()`:
      ! 'width' and 'height' must not be negative.

---

    Code
      subImage(img, 1, 1, 2, -1)
    Condition
      Error in `subImage()`:
      ! 'width' and 'height' must not be negative.

# functions that take an Image name 'x' in their error

    Code
      plot(new(Image))
    Condition
      Error in `plot.Rcpp_Image()`:
      ! 'x' must be an Image object.

---

    Code
      write.Image(1, "x.png")
    Condition
      Error in `write.Image()`:
      ! 'x' must be an Image object.

---

    Code
      bitdepth(1)
    Condition
      Error in `bitdepth()`:
      ! 'x' must be an Image object.

---

    Code
      cloneImage(1)
    Condition
      Error in `cloneImage()`:
      ! 'x' must be an Image object.

---

    Code
      splitChannels(1)
    Condition
      Error in `splitChannels()`:
      ! 'x' must be an Image object.

---

    Code
      empty <- new(Image)
      empty[1, 1] <- 1
    Condition
      Error in `[<-.Rcpp_Image`:
      ! 'x' must be an Image object.

# functions that take an Image name 'image' in their error

    Code
      extractChannel(1, 1)
    Condition
      Error in `extractChannel()`:
      ! 'image' must be an Image object.

---

    Code
      insertChannel(1, 1, 1)
    Condition
      Error in `insertChannel()`:
      ! 'image' must be an Image object.

---

    Code
      pget(1, 1, 1)
    Condition
      Error in `pget()`:
      ! 'image' must be an Image object.

---

    Code
      pset(1, 1, 1, "red")
    Condition
      Error in `pset()`:
      ! 'image' must be an Image object.

---

    Code
      subImage(1, 1, 1, 1, 1)
    Condition
      Error in `subImage()`:
      ! 'image' must be an Image object.

---

    Code
      randu(1)
    Condition
      Error in `randu()`:
      ! 'image' must be an Image object.

---

    Code
      randn(1)
    Condition
      Error in `randn()`:
      ! 'image' must be an Image object.

# functions with a 'target' argument name it in their error

    Code
      cloneImage(img, target = "bad")
    Condition
      Error in `cloneImage()`:
      ! 'target' must be an Image object or "new".

---

    Code
      mergeChannels(list(img), target = "bad")
    Condition
      Error in `mergeChannels()`:
      ! 'target' must be an Image object or "new".

---

    Code
      extractChannel(img, 1, target = "bad")
    Condition
      Error in `extractChannel()`:
      ! 'target' must be an Image object or "new".

---

    Code
      subImage(img, 1, 1, 1, 1, target = "bad")
    Condition
      Error in `subImage()`:
      ! 'target' must be an Image object or "new".

---

    Code
      tile(img, target = "bad")
    Condition
      Error in `tile()`:
      ! 'target' must be an Image object or "new".

---

    Code
      border(img, 1, target = "bad")
    Condition
      Error in `border()`:
      ! 'target' must be an Image object, "self" or "new".

# extractChannel() and insertChannel() name 'channel' and 'insert'

    Code
      extractChannel(img, 5)
    Condition
      Error in `extractChannel()`:
      ! 'channel' must be an integer between 1 and the number of channels of 'image'.

---

    Code
      insertChannel(img, 5, img)
    Condition
      Error in `insertChannel()`:
      ! 'channel' must be an integer between 1 and the number of channels of 'image'.

---

    Code
      insertChannel(img, 1, "bad")
    Condition
      Error in `insertChannel()`:
      ! 'insert' must be an Image object.

# writeMulti() rejects images on the GPU

    Code
      writeMulti(file, list(img))
    Condition
      Error in `writeMulti()`:
      ! 'img_list' contains an image on the GPU. Call $fromGPU() on each image before writing.

# readHIS() reports a file that does not exist

    Code
      readHIS(file)
    Condition
      Error in `readHIS()`:
      ! 'x' must be the path to an existing file.

