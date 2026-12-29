# plot() names 'xlim' and 'ylim' when it rejects them

    Code
      plot(img, xlim = "a")
    Condition
      Error in `plot.Rcpp_Image()`:
      ! 'xlim' must be 2 finite numbers, the first not above the second.
    Code
      plot(img, xlim = c(1, 2, 3))
    Condition
      Error in `plot.Rcpp_Image()`:
      ! 'xlim' must be 2 finite numbers, the first not above the second.
    Code
      plot(img, xlim = c(NA, 1))
    Condition
      Error in `plot.Rcpp_Image()`:
      ! 'xlim' must be 2 finite numbers, the first not above the second.
    Code
      plot(img, xlim = c(4, 2))
    Condition
      Error in `plot.Rcpp_Image()`:
      ! 'xlim' must be 2 finite numbers, the first not above the second.
    Code
      plot(img, xlim = c(10, 20))
    Condition
      Error in `plot.Rcpp_Image()`:
      ! 'xlim' must overlap the columns of the image.
    Code
      plot(img, ylim = c(3, 1))
    Condition
      Error in `plot.Rcpp_Image()`:
      ! 'ylim' must be 2 finite numbers, the first not above the second.
    Code
      plot(img, ylim = c(10, 20))
    Condition
      Error in `plot.Rcpp_Image()`:
      ! 'ylim' must overlap the rows of the image.

# plot() names 'range' when it rejects it

    Code
      plot(img, range = "x")
    Condition
      Error in `plot.Rcpp_Image()`:
      ! 'range' must be "auto" or a numeric vector of 2 increasing values.

---

    Code
      plot(img, range = c(1, 2, 3))
    Condition
      Error in `plot.Rcpp_Image()`:
      ! 'range' must be "auto" or a numeric vector of 2 increasing values.

---

    Code
      plot(img, range = c(5, 1))
    Condition
      Error in `plot.Rcpp_Image()`:
      ! 'range' must be "auto" or a numeric vector of 2 increasing values.

---

    Code
      plot(img, range = c(1, 1))
    Condition
      Error in `plot.Rcpp_Image()`:
      ! 'range' must be "auto" or a numeric vector of 2 increasing values.

---

    Code
      plot(img, range = c(NA, 1))
    Condition
      Error in `plot.Rcpp_Image()`:
      ! 'range' must be "auto" or a numeric vector of 2 increasing values.

# readMulti() reports a file that is not an image

    Code
      readMulti(file)
    Condition
      Error in `readMulti()`:
      ! Could not read 'x' as a multi-page image. Check that the file is a valid multi-page image such as a TIFF.

# pset() reports color loss without changing the channel rule

    Code
      pset(one, 1, 1, "red")
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

---

    Code
      pset(two, 1, 1, "red", scale = TRUE)
    Condition
      Warning:
      The color is not gray and has nonzero red. A 2-channel image uses only blue and green.

---

    Code
      pset(one, 1, 1, "white", scale = NA)
    Condition
      Error in `pset()`:
      ! 'scale' must be TRUE or FALSE.

---

    Code
      pset(one, 1, 1, matrix(1), scale = NA)
    Condition
      Error in `pset()`:
      ! 'scale' must be TRUE or FALSE.

# border() scales color and alpha for every target and device

    Code
      invisible(border(one, 1, border_color = "red"))
    Condition
      Warning:
      The color is not gray. A 1-channel image uses only blue.

---

    Code
      invisible(border(two, 1, border_color = "red"))
    Condition
      Warning:
      The color is not gray and has nonzero red. A 2-channel image uses only blue and green.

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

# zeros() and ones() require single positive whole dimensions

    Code
      zeros(0, 3)
    Condition
      Error in `zeros()`:
      ! 'nrow' and 'ncol' must be finite whole numbers between 1 and 2147483647.

---

    Code
      zeros(3, 0)
    Condition
      Error in `zeros()`:
      ! 'nrow' and 'ncol' must be finite whole numbers between 1 and 2147483647.

---

    Code
      zeros(1.5, 3)
    Condition
      Error in `zeros()`:
      ! 'nrow' and 'ncol' must be finite whole numbers between 1 and 2147483647.

---

    Code
      zeros(3, 1.5)
    Condition
      Error in `zeros()`:
      ! 'nrow' and 'ncol' must be finite whole numbers between 1 and 2147483647.

---

    Code
      zeros(Inf, 3)
    Condition
      Error in `zeros()`:
      ! 'nrow' and 'ncol' must be finite whole numbers between 1 and 2147483647.

---

    Code
      zeros(.Machine$integer.max + 1, 3)
    Condition
      Error in `zeros()`:
      ! 'nrow' and 'ncol' must be finite whole numbers between 1 and 2147483647.

---

    Code
      zeros(numeric(), 3)
    Condition
      Error in `zeros()`:
      ! 'nrow' and 'ncol' must each be a single real number.

---

    Code
      zeros(c(1, 2), 3)
    Condition
      Error in `zeros()`:
      ! 'nrow' and 'ncol' must each be a single real number.

---

    Code
      zeros("2", 3)
    Condition
      Error in `zeros()`:
      ! 'nrow' and 'ncol' must each be a single real number.

---

    Code
      zeros(1 + 0+1i, 3)
    Condition
      Error in `zeros()`:
      ! 'nrow' and 'ncol' must each be a single real number.

---

    Code
      ones(0, 3)
    Condition
      Error in `ones()`:
      ! 'nrow' and 'ncol' must be finite whole numbers between 1 and 2147483647.

---

    Code
      ones(3, 0)
    Condition
      Error in `ones()`:
      ! 'nrow' and 'ncol' must be finite whole numbers between 1 and 2147483647.

---

    Code
      ones(1.5, 3)
    Condition
      Error in `ones()`:
      ! 'nrow' and 'ncol' must be finite whole numbers between 1 and 2147483647.

---

    Code
      ones(3, 1.5)
    Condition
      Error in `ones()`:
      ! 'nrow' and 'ncol' must be finite whole numbers between 1 and 2147483647.

---

    Code
      ones(Inf, 3)
    Condition
      Error in `ones()`:
      ! 'nrow' and 'ncol' must be finite whole numbers between 1 and 2147483647.

---

    Code
      ones(.Machine$integer.max + 1, 3)
    Condition
      Error in `ones()`:
      ! 'nrow' and 'ncol' must be finite whole numbers between 1 and 2147483647.

---

    Code
      ones(numeric(), 3)
    Condition
      Error in `ones()`:
      ! 'nrow' and 'ncol' must each be a single real number.

---

    Code
      ones(c(1, 2), 3)
    Condition
      Error in `ones()`:
      ! 'nrow' and 'ncol' must each be a single real number.

---

    Code
      ones("2", 3)
    Condition
      Error in `ones()`:
      ! 'nrow' and 'ncol' must each be a single real number.

---

    Code
      ones(1 + 0+1i, 3)
    Condition
      Error in `ones()`:
      ! 'nrow' and 'ncol' must each be a single real number.

# border() rejects NA and negative sizes

    Code
      border(img, NA, 1, 1, 1)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must be finite whole numbers from 0 to 2147483647.

---

    Code
      border(img, 1, NA, 1, 1)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must be finite whole numbers from 0 to 2147483647.

---

    Code
      border(img, 1, 1, NA, 1)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must be finite whole numbers from 0 to 2147483647.

---

    Code
      border(img, 1, 1, 1, NA)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must be finite whole numbers from 0 to 2147483647.

---

    Code
      border(img, -1, 1, 1, 1)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must be finite whole numbers from 0 to 2147483647.

---

    Code
      border(img, 1, -1, 1, 1)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must be finite whole numbers from 0 to 2147483647.

---

    Code
      border(img, 1, 1, -1, 1)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must be finite whole numbers from 0 to 2147483647.

---

    Code
      border(img, 1, 1, 1, -1)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must be finite whole numbers from 0 to 2147483647.

# subImage() rejects NA coordinates and NA or negative sizes

    Code
      subImage(img, NA, 1, 2, 2)
    Condition
      Error in `subImage()`:
      ! 'x' and 'y' must be finite whole numbers.

---

    Code
      subImage(img, 1, NA, 2, 2)
    Condition
      Error in `subImage()`:
      ! 'x' and 'y' must be finite whole numbers.

---

    Code
      subImage(img, 1, 1, NA, 2)
    Condition
      Error in `subImage()`:
      ! 'width' and 'height' must be finite whole numbers between 1 and 2147483647.

---

    Code
      subImage(img, 1, 1, 2, NA)
    Condition
      Error in `subImage()`:
      ! 'width' and 'height' must be finite whole numbers between 1 and 2147483647.

---

    Code
      subImage(img, 1, 1, -1, 2)
    Condition
      Error in `subImage()`:
      ! 'width' and 'height' must be finite whole numbers between 1 and 2147483647.

---

    Code
      subImage(img, 1, 1, 2, -1)
    Condition
      Error in `subImage()`:
      ! 'width' and 'height' must be finite whole numbers between 1 and 2147483647.

# subImage() rejects coordinates that are not finite whole numbers

    Code
      subImage(img, 1.9, 1, 2, 2)
    Condition
      Error in `subImage()`:
      ! 'x' and 'y' must be finite whole numbers.

---

    Code
      subImage(img, 1, 1.9, 2, 2)
    Condition
      Error in `subImage()`:
      ! 'x' and 'y' must be finite whole numbers.

---

    Code
      subImage(img, Inf, 1, 2, 2)
    Condition
      Error in `subImage()`:
      ! 'x' and 'y' must be finite whole numbers.

---

    Code
      subImage(img, 1.9, 1, target = target)
    Condition
      Error in `subImage()`:
      ! 'x' and 'y' must be finite whole numbers.

# border() requires whole sides and representable dimensions

    Code
      border(img, 1.5)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must be finite whole numbers from 0 to 2147483647.

---

    Code
      border(img, Inf)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must be finite whole numbers from 0 to 2147483647.

---

    Code
      border(img, .Machine$integer.max + 1)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must be finite whole numbers from 0 to 2147483647.

---

    Code
      border(img, .Machine$integer.max, 0, 0, 0)
    Condition
      Error in `border()`:
      ! The dimensions of the bordered image must not exceed 2147483647.

# insertChannel() names 'insert' when its dimensions differ from 'image'

    Code
      insertChannel(img, 1, zeros(2, 2, 1, "8U"))
    Condition
      Error in `insertChannel()`:
      ! 'insert' must have the same dimensions as 'image'.

---

    Code
      insertChannel(img, 1, zeros(3, 5, 1, "8U"))
    Condition
      Error in `insertChannel()`:
      ! 'insert' must have the same dimensions as 'image'.

# zeros() and ones() name 'nchan' and 'bitdepth' when they are not valid

    Code
      zeros(2, 2, 5)
    Condition
      Error in `zeros()`:
      ! 'nchan' must be 1, 2, 3 or 4.

---

    Code
      zeros(2, 2, c(1, 3))
    Condition
      Error in `zeros()`:
      ! 'nchan' must be 1, 2, 3 or 4.

---

    Code
      zeros(2, 2, 3, "8u")
    Condition
      Error in `zeros()`:
      ! 'bitdepth' must be one of: 8U, 8S, 16U, 16S, 32S, 32F, 64F.

---

    Code
      ones(2, 2, 0)
    Condition
      Error in `ones()`:
      ! 'nchan' must be 1, 2, 3 or 4.

---

    Code
      ones(2, 2, 3, c("8U", "16U"))
    Condition
      Error in `ones()`:
      ! 'bitdepth' must be one of: 8U, 8S, 16U, 16S, 32S, 32F, 64F.

# subImage() names its arguments when one is not a single value

    Code
      subImage(img, c(1, 2), 1, 2, 2)
    Condition
      Error in `subImage()`:
      ! 'x' and 'y' must be finite whole numbers.

---

    Code
      subImage(img, 1, c(1, 2), 2, 2)
    Condition
      Error in `subImage()`:
      ! 'x' and 'y' must be finite whole numbers.

---

    Code
      subImage(img, 1, 1, c(1, 2), 2)
    Condition
      Error in `subImage()`:
      ! 'width' and 'height' must be finite whole numbers between 1 and 2147483647.

---

    Code
      subImage(img, 1, 1, 2, c(1, 2))
    Condition
      Error in `subImage()`:
      ! 'width' and 'height' must be finite whole numbers between 1 and 2147483647.

---

    Code
      subImage(img, numeric(0), 1, 2, 2)
    Condition
      Error in `subImage()`:
      ! 'x' and 'y' must be finite whole numbers.

# subImage() requires positive whole dimensions

    Code
      subImage(img, 1, 1, 0, 2)
    Condition
      Error in `subImage()`:
      ! 'width' and 'height' must be finite whole numbers between 1 and 2147483647.

---

    Code
      subImage(img, 1, 1, 2, 0)
    Condition
      Error in `subImage()`:
      ! 'width' and 'height' must be finite whole numbers between 1 and 2147483647.

---

    Code
      subImage(img, 1, 1, 1.5, 2)
    Condition
      Error in `subImage()`:
      ! 'width' and 'height' must be finite whole numbers between 1 and 2147483647.

---

    Code
      subImage(img, 1, 1, 2, Inf)
    Condition
      Error in `subImage()`:
      ! 'width' and 'height' must be finite whole numbers between 1 and 2147483647.

---

    Code
      subImage(img, 1, 1, .Machine$integer.max + 1, 2)
    Condition
      Error in `subImage()`:
      ! 'width' and 'height' must be finite whole numbers between 1 and 2147483647.

# functions that take an Image name 'x' in their error

    Code
      plot(`_emptyImage`())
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
      empty <- `_emptyImage`()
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

# randu() and randn() reject invalid values

    Code
      randu(img, NA_real_, 10)
    Condition
      Error in `randu()`:
      ! 'low' must be a numeric vector of finite values.

---

    Code
      randu(img, 0, "a")
    Condition
      Error in `randu()`:
      ! 'high' must be a numeric vector of finite values.

---

    Code
      randu(img, numeric(0), 10)
    Condition
      Error in `randu()`:
      ! 'low' must be a numeric vector of finite values.

---

    Code
      randu(img, 10, 10)
    Condition
      Error in `randu()`:
      ! 'low' must be smaller than 'high' in every channel.

---

    Code
      randn(img, Inf, 1)
    Condition
      Error in `randn()`:
      ! 'mean' must be a numeric vector of finite values.

---

    Code
      randn(img, numeric(0), 1)
    Condition
      Error in `randn()`:
      ! 'mean' must be a numeric vector of finite values.

---

    Code
      randn(img, 0, -1)
    Condition
      Error in `randn()`:
      ! 'sd' must be a numeric vector of finite, non-negative values.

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

---

    Code
      extractChannel(img, c(1, 2))
    Condition
      Error in `extractChannel()`:
      ! 'channel' must be an integer between 1 and the number of channels of 'image'.

---

    Code
      extractChannel(img, integer(0))
    Condition
      Error in `extractChannel()`:
      ! 'channel' must be an integer between 1 and the number of channels of 'image'.

---

    Code
      insertChannel(img, c(1, 2), img)
    Condition
      Error in `insertChannel()`:
      ! 'channel' must be an integer between 1 and the number of channels of 'image'.

# writeMulti() rejects images on the GPU

    Code
      writeMulti(file, list(img))
    Condition
      Error in `writeMulti()`:
      ! 'img_list' contains an image on the GPU. Call fromGPU() on each image before writing.

# readHIS() reports a file with less pixel data than its header says

    Code
      readHIS(path)
    Condition
      Error in `readHIS()`:
      ! 'x' must be the path to a complete HIS file: the file is shorter than its header states.

# readHIS() reports a file that does not exist

    Code
      readHIS(file)
    Condition
      Error in `readHIS()`:
      ! 'x' must be the path to an existing file.

# mergeChannels() rejects images on different devices

    Code
      mergeChannels(list(cpu, gpu))
    Condition
      Error in `mergeChannels()`:
      ! The images in 'x' and 'target' must all be on the same device (CPU or GPU).

---

    Code
      mergeChannels(list(gpu, cpu))
    Condition
      Error in `mergeChannels()`:
      ! The images in 'x' and 'target' must all be on the same device (CPU or GPU).

---

    Code
      mergeChannels(list(cpu, cpu), gpu_target)
    Condition
      Error in `mergeChannels()`:
      ! The images in 'x' and 'target' must all be on the same device (CPU or GPU).

---

    Code
      mergeChannels(list(gpu, gpu), cpu_target)
    Condition
      Error in `mergeChannels()`:
      ! The images in 'x' and 'target' must all be on the same device (CPU or GPU).

# write.Image() and writeMulti() refuse to overwrite a file

    Code
      write.Image(img, png)
    Condition
      Error in `write.Image()`:
      ! 'file' already exists. Set 'overwrite = TRUE' to replace it.

---

    Code
      writeMulti(tif, list(img))
    Condition
      Error in `writeMulti()`:
      ! 'x' already exists. Set 'overwrite = TRUE' to replace it.

# write.Image() keeps links and permissions, and warns on lost alpha

    Code
      write.Image(img, jpg, overwrite = NA)
    Condition
      Error in `write.Image()`:
      ! 'overwrite' must be TRUE or FALSE.

---

    Code
      write.Image(img, jpg, overwrite = 1)
    Condition
      Error in `write.Image()`:
      ! 'overwrite' must be TRUE or FALSE.

# write.Image() and writeMulti() warn when the depth is lost

    Code
      write.Image(img, png)
    Condition
      Warning:
      The file format cannot hold the bit depth of the image. The saved values can differ from the image.
    Message
      Image saved successfully.

---

    Code
      write.Image(img, hdr)
    Condition
      Warning:
      The file format cannot hold the bit depth of the image. The saved values can differ from the image.
    Message
      Image saved successfully.

---

    Code
      writeMulti(multi, list(img16, img16))
    Condition
      Warning:
      The file format cannot hold the bit depth of the image. The saved values can differ from the image.
    Message
      Image saved successfully.

# write.Image() and writeMulti() say why a file was not saved

    Code
      write.Image(img, no_folder)
    Condition
      Error in `write.Image()`:
      ! The folder of 'file' does not exist.

---

    Code
      writeMulti(no_folder, list(img))
    Condition
      Error in `writeMulti()`:
      ! The folder of 'x' does not exist.

---

    Code
      write.Image(img, bad_ext)
    Condition
      Error in `write.Image()`:
      ! The image could not be saved. Check that OpenCV can write the format of 'file' with bit depth 8U and 3 channel(s).

---

    Code
      writeMulti(bad_ext, list(img))
    Condition
      Error in `writeMulti()`:
      ! The images could not be saved. Check that OpenCV can write the format of 'x' with bit depth 8U and 3 channel(s).

# readMulti() and writeMulti() name the argument they reject

    Code
      readMulti(missing_file)
    Condition
      Error in `readMulti()`:
      ! 'x' must be the path to an existing file.

---

    Code
      writeMulti(new_file, list(1))
    Condition
      Error in `writeMulti()`:
      ! All elements of 'img_list' must be Image objects.

# mergeChannels() names 'x' when it rejects its input

    Code
      mergeChannels(1)
    Condition
      Error in `mergeChannels()`:
      ! 'x' must be a list of Image objects.

---

    Code
      mergeChannels(list(gray, 1))
    Condition
      Error in `mergeChannels()`:
      ! All elements of 'x' must be Image objects.

---

    Code
      mergeChannels(list(gray, zeros(3, 5, 1, "8U")))
    Condition
      Error in `mergeChannels()`:
      ! All images in 'x' must have the same dimensions.

---

    Code
      mergeChannels(rep(list(gray), 5))
    Condition
      Error in `mergeChannels()`:
      ! The images in 'x' must have 4 channels or fewer in total.

---

    Code
      mergeChannels(list(gray, zeros(4, 5, 1, "16U")))
    Condition
      Error in `mergeChannels()`:
      ! All images in 'x' must have the same bit depth.

---

    Code
      mergeChannels(list(zeros(4, 5, 3, "8U"), zeros(4, 5, 3, "8U")))
    Condition
      Error in `mergeChannels()`:
      ! The images in 'x' must have 4 channels or fewer in total.

# pget() and pset() reject coordinates outside the image

    Code
      pget(img, 4, 1)
    Condition
      Error in `pget()`:
      ! 'x' must be between 1 and ncol('image'). 'y' must be between 1 and nrow('image').

---

    Code
      pget(img, 1, 0)
    Condition
      Error in `pget()`:
      ! 'x' must be between 1 and ncol('image'). 'y' must be between 1 and nrow('image').

---

    Code
      pset(img, 4, 1, "white")
    Condition
      Error in `pset()`:
      ! 'x' must be between 1 and ncol('image'). 'y' must be between 1 and nrow('image').

---

    Code
      pset(img, 1, 0, "white")
    Condition
      Error in `pset()`:
      ! 'x' must be between 1 and ncol('image'). 'y' must be between 1 and nrow('image').

# [<- rejects an NA or a matrix with several columns as the single index

    Code
      img[NA_integer_] <- 1
    Condition
      Error in `[<-.Rcpp_Image`:
      ! 'i' must not contain NA.

---

    Code
      img[cbind(1, 2)] <- 1
    Condition
      Error in `[<-.Rcpp_Image`:
      ! 'i' must be a vector or a matrix with 1 column of linear indices. Use x[i, j] to give rows and columns.

# [<- rejects indices outside the image

    Code
      img[13] <- 1
    Condition
      Error in `[<-.Rcpp_Image`:
      ! 'i' must be between 1 and nrow('x') * ncol('x').

---

    Code
      img[0] <- 1
    Condition
      Error in `[<-.Rcpp_Image`:
      ! 'i' must be between 1 and nrow('x') * ncol('x').

---

    Code
      img[4, 1] <- 1
    Condition
      Error in `[<-.Rcpp_Image`:
      ! 'i' must be between 1 and nrow('x'). 'j' must be between 1 and ncol('x').

---

    Code
      img[1, 5] <- 1
    Condition
      Error in `[<-.Rcpp_Image`:
      ! 'i' must be between 1 and nrow('x'). 'j' must be between 1 and ncol('x').

# border() rejects an unknown border type

    Code
      border(img, 1, 1, 1, 1, border_type = "nope")
    Condition
      Error in `border()`:
      ! 'border_type' must be one of: constant, replicate, reflect, wrap, reflect_101.

---

    Code
      border(img, 1, 1, 1, 1, border_type = "transparent")
    Condition
      Error in `border()`:
      ! 'border_type' must be one of: constant, replicate, reflect, wrap, reflect_101.

# border() rejects a border_color that is not a single color

    Code
      border(img, 1, border_color = c("red", "blue"))
    Condition
      Error in `border()`:
      ! 'border_color' must be a single color.

---

    Code
      border(img, 1, border_color = character(0))
    Condition
      Error in `border()`:
      ! 'border_color' must be a single color.

# subImage() rejects a region outside the image

    Code
      subImage(img, 4, 1, 3, 2)
    Condition
      Error in `subImage()`:
      ! The region set by 'x', 'y', 'width' and 'height' must be inside 'image'.

---

    Code
      subImage(img, 1, 4, 2, 3)
    Condition
      Error in `subImage()`:
      ! The region set by 'x', 'y', 'width' and 'height' must be inside 'image'.

---

    Code
      subImage(img, 0, 1, 2, 2)
    Condition
      Error in `subImage()`:
      ! The region set by 'x', 'y', 'width' and 'height' must be inside 'image'.

# onGPU() reports the image device and checks its argument

    Code
      onGPU("a")
    Condition
      Error in `onGPU()`:
      ! 'x' must be an Image object that was not restored from a file.

# toGPU() and fromGPU() return the image and check their argument

    Code
      toGPU("a")
    Condition
      Error in `toGPU()`:
      ! 'x' must be an Image object.

---

    Code
      fromGPU("a")
    Condition
      Error in `fromGPU()`:
      ! 'x' must be an Image object.

# pset() and [<- reject a character color

    Code
      pset(img, 1, 1, matrix("a", 1, 1))
    Condition
      Error in `pset()`:
      ! 'color' must be numeric or logical when it is a matrix.

---

    Code
      img[1] <- "a"
    Condition
      Error in `[<-.Rcpp_Image`:
      ! 'value' must be numeric or logical.

# pget(), pset() and [<- name the fix for an image on the GPU

    Code
      pget(img, 1, 1)
    Condition
      Error in `pget()`:
      ! 'pget' is not available when 'image' is on the GPU. Call fromGPU() on 'image' first.

---

    Code
      pset(img, 1, 1, "red")
    Condition
      Error in `pset()`:
      ! 'pset' is not available when 'image' is on the GPU. Call fromGPU() on 'image' first.

---

    Code
      img[1] <- 255
    Condition
      Error in `[<-.Rcpp_Image`:
      ! Setting pixels is not available when 'x' is on the GPU. Call fromGPU() on 'x' first.

# image() rejects a numeric argument without 2 or 3 dimensions

    Code
      image(1:6)
    Condition
      Error in `image()`:
      ! The numeric argument of image() must be a matrix or an array with 3 dimensions. Use dim() or array() to set the dimensions.

---

    Code
      image(array(1:6, 6))
    Condition
      Error in `image()`:
      ! The numeric argument of image() must be a matrix or an array with 3 dimensions. Use dim() or array() to set the dimensions.

---

    Code
      image(array(1L, c(2, 2, 2, 2)))
    Condition
      Error in `image()`:
      ! The numeric argument of image() must be a matrix or an array with 3 dimensions. Use dim() or array() to set the dimensions.

# image() names the problem when the matrix or array is empty

    Code
      image(matrix(numeric(0), 0, 0))
    Condition
      Error in `image()`:
      ! The numeric argument of image() must not be empty. All its dimensions must be greater than 0.

---

    Code
      image(array(1L, c(0, 2, 3)))
    Condition
      Error in `image()`:
      ! The numeric argument of image() must not be empty. All its dimensions must be greater than 0.

---

    Code
      image(array(1L, c(2, 2, 0)))
    Condition
      Error in `image()`:
      ! The numeric argument of image() must not be empty. All its dimensions must be greater than 0.

# image() names the path of a file that it cannot open

    Code
      image("missing.png")
    Condition
      Error:
      ! '...' must be the path to a readable image file. Could not open 'missing.png'.

---

    Code
      image("")
    Condition
      Error:
      ! '...' must be the path to a readable image file. Could not open ''.

# the file functions require one string as the path

    Code
      write.Image(img, path)
    Condition
      Error in `write.Image()`:
      ! 'file' must be one string that is not NA.

---

    Code
      readMulti(path)
    Condition
      Error in `readMulti()`:
      ! 'x' must be one string that is not NA.

---

    Code
      writeMulti(path, list(img))
    Condition
      Error in `writeMulti()`:
      ! 'x' must be one string that is not NA.

---

    Code
      readHIS(path)
    Condition
      Error in `readHIS()`:
      ! 'x' must be one string that is not NA.

---

    Code
      write.Image(img, path)
    Condition
      Error in `write.Image()`:
      ! 'file' must be one string that is not NA.

---

    Code
      readMulti(path)
    Condition
      Error in `readMulti()`:
      ! 'x' must be one string that is not NA.

---

    Code
      writeMulti(path, list(img))
    Condition
      Error in `writeMulti()`:
      ! 'x' must be one string that is not NA.

---

    Code
      readHIS(path)
    Condition
      Error in `readHIS()`:
      ! 'x' must be one string that is not NA.

---

    Code
      write.Image(img, path)
    Condition
      Error in `write.Image()`:
      ! 'file' must be one string that is not NA.

---

    Code
      readMulti(path)
    Condition
      Error in `readMulti()`:
      ! 'x' must be one string that is not NA.

---

    Code
      writeMulti(path, list(img))
    Condition
      Error in `writeMulti()`:
      ! 'x' must be one string that is not NA.

---

    Code
      readHIS(path)
    Condition
      Error in `readHIS()`:
      ! 'x' must be one string that is not NA.

# border() and `[<-` name the argument that is not valid

    Code
      border(img, 1, border_type = c("constant", "wrap"))
    Condition
      Error in `border()`:
      ! 'border_type' must be one of: constant, replicate, reflect, wrap, reflect_101.

---

    Code
      border(img, 1, border_type = NULL)
    Condition
      Error in `border()`:
      ! 'border_type' must be one of: constant, replicate, reflect, wrap, reflect_101.

---

    Code
      border(img, c(1, 2))
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' must be finite whole numbers from 0 to 2147483647.

---

    Code
      img[c(1, NA), 1] <- 1L
    Condition
      Error in `[<-.Rcpp_Image`:
      ! 'i' and 'j' must not contain NA.

---

    Code
      img[1, NA_integer_] <- 1L
    Condition
      Error in `[<-.Rcpp_Image`:
      ! 'i' and 'j' must not contain NA.

# extractChannel(), zeros() and ones() require a number

    Code
      extractChannel(img, "2")
    Condition
      Error in `extractChannel()`:
      ! 'channel' must be an integer between 1 and the number of channels of 'image'.

---

    Code
      extractChannel(img, TRUE)
    Condition
      Error in `extractChannel()`:
      ! 'channel' must be an integer between 1 and the number of channels of 'image'.

---

    Code
      zeros(2, 2, TRUE)
    Condition
      Error in `zeros()`:
      ! 'nchan' must be 1, 2, 3 or 4.

---

    Code
      ones(2, 2, "3")
    Condition
      Error in `ones()`:
      ! 'nchan' must be 1, 2, 3 or 4.

# insertChannel() requires a numeric channel

    Code
      insertChannel(img, "2", insert)
    Condition
      Error in `insertChannel()`:
      ! 'channel' must be an integer between 1 and the number of channels of 'image'.

---

    Code
      insertChannel(img, TRUE, insert)
    Condition
      Error in `insertChannel()`:
      ! 'channel' must be an integer between 1 and the number of channels of 'image'.

# Image functions name the argument in the required form

    Code
      extractChannel(img, 1, target = two)
    Condition
      Error in `extractChannel()`:
      ! 'target' must be an Image object with 2 rows, 2 columns, 1 channel(s) and bit depth 8U.

---

    Code
      extractChannel(img, 1, target = deep)
    Condition
      Error in `extractChannel()`:
      ! 'target' must be an Image object with 2 rows, 2 columns, 1 channel(s) and bit depth 8U.

---

    Code
      insertChannel(img, 1, two)
    Condition
      Error in `insertChannel()`:
      ! 'insert' must be a single-channel Image object.

---

    Code
      insertChannel(img, 1, deep)
    Condition
      Error in `insertChannel()`:
      ! 'insert' must have the same bit depth as 'image'.

---

    Code
      pget(img, 1:2, 1)
    Condition
      Error in `pget()`:
      ! 'x' and 'y' must be vectors of the same length.

---

    Code
      pset(img, 1:2, 1, "red")
    Condition
      Error in `pset()`:
      ! 'x' and 'y' must be vectors of the same length.

---

    Code
      border(1, 1)
    Condition
      Error in `border()`:
      ! 'image' must be an Image object.

---

    Code
      tile(1)
    Condition
      Error in `tile()`:
      ! 'image' must be an Image object.

# Image functions require a target of the expected shape

    Code
      cloneImage(img, target = wrong)
    Condition
      Error in `cloneImage()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 3 channel(s) and bit depth 8U.

---

    Code
      extractChannel(img, 1, target = zeros(2, 2, 1, "8U"))
    Condition
      Error in `extractChannel()`:
      ! 'target' must be an Image object with 4 rows, 6 columns, 1 channel(s) and bit depth 8U.

---

    Code
      border(img, 1, target = wrong)
    Condition
      Error in `border()`:
      ! 'target' must be an Image object with 6 rows, 8 columns, 3 channel(s) and bit depth 8U.

---

    Code
      tile(img, 2, 2, target = wrong)
    Condition
      Error in `tile()`:
      ! 'target' must be an Image object with 8 rows, 12 columns, 3 channel(s) and bit depth 8U.

---

    Code
      subImage(img, 1, 1, 3, 3, target = wrong)
    Condition
      Error in `subImage()`:
      ! 'target' must be an Image object with 3 rows, 3 columns, 3 channel(s) and bit depth 8U.

# tile() names 'ny' and 'nx' when they are not single positive whole numbers

    Code
      tile(img, NA)
    Condition
      Error in `tile()`:
      ! 'ny' and 'nx' must be single, finite, positive whole numbers.

---

    Code
      tile(img, 2, Inf)
    Condition
      Error in `tile()`:
      ! 'ny' and 'nx' must be single, finite, positive whole numbers.

---

    Code
      tile(img, c(1, 2))
    Condition
      Error in `tile()`:
      ! 'ny' and 'nx' must be single, finite, positive whole numbers.

---

    Code
      tile(img, 1.5)
    Condition
      Error in `tile()`:
      ! 'ny' and 'nx' must be single, finite, positive whole numbers.

---

    Code
      tile(img, 0)
    Condition
      Error in `tile()`:
      ! 'ny' and 'nx' must be single, finite, positive whole numbers.

# tile() refuses the image itself as target

    Code
      tile(img, 2, 2, target = img)
    Condition
      Error in `tile()`:
      ! 'image' and 'target' cannot be the same Image object.

# as.array(), as.matrix() and `[` name the fix when the image is on the GPU

    Code
      as.array(img)
    Condition
      Error in `as.array.Rcpp_Image()`:
      ! 'as.array' is not available when 'x' is on the GPU. Call fromGPU() on 'x' first.

---

    Code
      as.matrix(img)
    Condition
      Error in `as.matrix.Rcpp_Image()`:
      ! 'as.matrix' is not available when 'x' is on the GPU. Call fromGPU() on 'x' first.

---

    Code
      img[1]
    Condition
      Error in `[.Rcpp_Image`:
      ! '[' is not available when 'x' is on the GPU. Call fromGPU() on 'x' first.

# image() names the invalid argument

    Code
      image(NA_character_)
    Condition
      Error in `image()`:
      ! '...' must be one string that is not NA, a numeric matrix or a numeric array with 3 dimensions.

# nchan() names the argument when x is not an Image

    Code
      nchan(1)
    Condition
      Error in `nchan()`:
      ! 'x' must be an Image object.

# the functions with a target name 'target' when it is not valid

    Code
      cloneImage(img, target = NULL)
    Condition
      Error in `cloneImage()`:
      ! 'target' must be an Image object or "new".

---

    Code
      cloneImage(img, target = NA)
    Condition
      Error in `cloneImage()`:
      ! 'target' must be an Image object or "new".

---

    Code
      cloneImage(img, target = c("new", "x"))
    Condition
      Error in `cloneImage()`:
      ! 'target' must be an Image object or "new".

---

    Code
      mergeChannels(list(ch, ch, ch), target = NULL)
    Condition
      Error in `mergeChannels()`:
      ! 'target' must be an Image object or "new".

---

    Code
      mergeChannels(list(ch, ch, ch), target = NA)
    Condition
      Error in `mergeChannels()`:
      ! 'target' must be an Image object or "new".

---

    Code
      extractChannel(img, 1, target = NULL)
    Condition
      Error in `extractChannel()`:
      ! 'target' must be an Image object or "new".

---

    Code
      extractChannel(img, 1, target = NA)
    Condition
      Error in `extractChannel()`:
      ! 'target' must be an Image object or "new".

---

    Code
      border(img, 1, target = NULL)
    Condition
      Error in `border()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      border(img, 1, target = NA)
    Condition
      Error in `border()`:
      ! 'target' must be an Image object, "self" or "new".

---

    Code
      subImage(img, 1, 1, 4, 4, target = NULL)
    Condition
      Error in `subImage()`:
      ! 'target' must be an Image object or "new".

---

    Code
      subImage(img, 1, 1, 4, 4, target = NA)
    Condition
      Error in `subImage()`:
      ! 'target' must be an Image object or "new".

---

    Code
      tile(img, 2, 2, target = NULL)
    Condition
      Error in `tile()`:
      ! 'target' must be an Image object or "new".

---

    Code
      tile(img, 2, 2, target = NA)
    Condition
      Error in `tile()`:
      ! 'target' must be an Image object or "new".

# image() rejects an array with more than 4 channels

    Code
      image(array(0L, c(4, 4, 5)))
    Condition
      Error in `image()`:
      ! The numeric argument of image() must have 4 channels or fewer. Its third dimension cannot be greater than 4.

---

    Code
      image(array(0, c(4, 4, 8)))
    Condition
      Error in `image()`:
      ! The numeric argument of image() must have 4 channels or fewer. Its third dimension cannot be greater than 4.

# dim(), nrow() and ncol() give the size of an Image

    Code
      dim.Rcpp_Image(1)
    Condition
      Error in `dim.Rcpp_Image()`:
      ! 'x' must be an Image object that was not restored from a file.

# functions that create an image reject a size above the memory limit

    Code
      zeros(2^30, 2^29, 4, "64F")
    Condition
      Error in `zeros()`:
      ! 'nrow', 'ncol', 'nchan' and 'bitdepth' set an image size above the memory limit, see mem.maxVSize().

---

    Code
      ones(2^30, 2^29, 4, "64F")
    Condition
      Error in `ones()`:
      ! 'nrow', 'ncol', 'nchan' and 'bitdepth' set an image size above the memory limit, see mem.maxVSize().

---

    Code
      border(img, 2^30 - 2)
    Condition
      Error in `border()`:
      ! 'top', 'bottom', 'left' and 'right' set an image size above the memory limit, see mem.maxVSize().

---

    Code
      tile(img, 2^29, 2^29)
    Condition
      Error in `tile()`:
      ! 'ny' and 'nx' set an image size above the memory limit, see mem.maxVSize().

---

    Code
      tile(img, 2^29, 2^29, target = target)
    Condition
      Error in `tile()`:
      ! 'ny' and 'nx' set an image size above the memory limit, see mem.maxVSize().

---

    Code
      tile(img, 2^30, 1, target = target)
    Condition
      Error in `tile()`:
      ! 'ny' and 'nx' must not give more than 2147483647 rows or columns.

# zeros() follows mem.maxVSize()

    Code
      zeros(40000, 40000, 1)
    Condition
      Error in `zeros()`:
      ! 'nrow', 'ncol', 'nchan' and 'bitdepth' set an image size above the memory limit, see mem.maxVSize().

# mergeChannels() rejects an empty list and a mismatched target

    Code
      mergeChannels(list())
    Condition
      Error in `mergeChannels()`:
      ! 'x' must contain at least one Image object.
    Code
      mergeChannels(chs[1:2], zeros(2, 2, 3))
    Condition
      Error in `mergeChannels()`:
      ! 'target' must have the rows and columns of the images in 'x', and their total number of channels.
    Code
      mergeChannels(chs, zeros(3, 2, 3))
    Condition
      Error in `mergeChannels()`:
      ! 'target' must have the rows and columns of the images in 'x', and their total number of channels.
    Code
      mergeChannels(chs, zeros(2, 3, 3))
    Condition
      Error in `mergeChannels()`:
      ! 'target' must have the rows and columns of the images in 'x', and their total number of channels.
    Code
      mergeChannels(chs, zeros(2, 2, 3, "16U"))
    Condition
      Error in `mergeChannels()`:
      ! 'target' must have the same bit depth as the images in 'x'.

# subImage() rejects integer64, logical and overflowing arguments

    Code
      subImage(img, big, 1, 2, 2)
    Condition
      Error in `subImage()`:
      ! 'x' and 'y' must be finite whole numbers.
    Code
      subImage(img, 1, 1, big, 2)
    Condition
      Error in `subImage()`:
      ! 'width' and 'height' must be finite whole numbers between 1 and 2147483647.
    Code
      subImage(img, TRUE, 1, 2, 2)
    Condition
      Error in `subImage()`:
      ! 'x' and 'y' must be finite whole numbers.
    Code
      subImage(img, .Machine$integer.max, 1L, 2L, 2L)
    Condition
      Error in `subImage()`:
      ! The region set by 'x', 'y', 'width' and 'height' must be inside 'image'.

